use std::collections::HashMap;

use log::info;
use parking_lot::Mutex;
use serde::{Deserialize, Serialize};
use smash::app::{self, lua_bind::*, ArticleOperationTarget, Item};
use smash::cpp::l2c_value::LuaConst;
use smash::hash40;
use smash::lib::lua_const::*;
use smash::phx::{Hash40, Vector3f};
use training_mod_consts::{current_profile_with, get_cpu_profile, CharacterItem, SaveDamage, SaveStateSlot};

use SaveState::*;

use crate::common::button_config;
use crate::common::consts::get_random_float;
use crate::common::consts::get_random_int;
use crate::common::consts::{current_profile, OnOff};
use crate::common::consts::PlaybackSlot;
use crate::common::consts::RecordTrigger;
use crate::common::consts::SaveStateMirroring;
//TODO: Cleanup above
use crate::common::consts::SAVE_STATES_TOML_PATH;
use crate::common::is_dead;
use crate::common::MENU;
use crate::is_operation_cpu;
use crate::training::buff;
use crate::training::doubles;
use crate::training::frame_counter;
use crate::training::character_specific::{ptrainer, steve};
use crate::training::charge::{self, ChargeState};
use crate::training::input_record;
use crate::training::items::{apply_item, give_own_item};
use crate::training::reset;
use crate::training::ui::notifications;
use crate::{is_ptrainer, ITEM_MANAGER_ADDR};
use training_mod_sync::*;

// Don't remove Mii hats, Pikmin, Luma, or crafting table
const ARTICLE_ALLOWLIST: [(LuaConst, LuaConst); 9] = [
    (
        FIGHTER_KIND_MIIFIGHTER,
        FIGHTER_MIIFIGHTER_GENERATE_ARTICLE_HAT,
    ),
    (
        FIGHTER_KIND_MIISWORDSMAN,
        FIGHTER_MIISWORDSMAN_GENERATE_ARTICLE_HAT,
    ),
    (
        FIGHTER_KIND_MIIGUNNER,
        FIGHTER_MIIGUNNER_GENERATE_ARTICLE_HAT,
    ),
    (FIGHTER_KIND_ROSETTA, FIGHTER_ROSETTA_GENERATE_ARTICLE_TICO),
    (FIGHTER_KIND_PICKEL, FIGHTER_PICKEL_GENERATE_ARTICLE_TABLE),
    (FIGHTER_KIND_ELIGHT, FIGHTER_ELIGHT_GENERATE_ARTICLE_ESWORD),
    (FIGHTER_KIND_EFLAME, FIGHTER_EFLAME_GENERATE_ARTICLE_ESWORD),
    (FIGHTER_KIND_PIKMIN, FIGHTER_PIKMIN_GENERATE_ARTICLE_PIKMIN),
    (
        FIGHTER_KIND_DUCKHUNT,
        FIGHTER_DUCKHUNT_GENERATE_ARTICLE_RETICLE,
    ),
];

extern "C" {
    #[link_name = "\u{1}_ZN3app14sv_information8stage_idEv"]
    pub fn stage_id() -> i32;
}

#[derive(Serialize, Deserialize, PartialEq, Copy, Clone, Debug)]
pub enum SaveState {
    Save,
    NoAction,
    KillPlayer,
    WaitForAlive,
    PosMove,
    ApplyBuff,
    NanaPosMove,
    WaitForPokemonSwitch,
    WaitForCopyAbility,
}

#[derive(Serialize, Deserialize, Copy, Clone, Debug)]
pub struct SavedState {
    pub x: f32,
    pub y: f32,
    pub percent: f32,
    pub lr: f32,
    pub situation_kind: i32,
    pub state: SaveState,
    pub fighter_kind: i32,
    pub charge: ChargeState,
    pub steve_state: Option<steve::SteveState>,
}

#[macro_export]
macro_rules! default_save_state {
    () => {
        SavedState {
            x: 0.0,
            y: 0.0,
            percent: 0.0,
            lr: 1.0,
            situation_kind: 0,
            state: NoAction,
            fighter_kind: -1,
            charge: ChargeState {
                int_x: None,
                int_y: None,
                int_z: None,
                float_x: None,
                float_y: None,
                float_z: None,
                has_charge: None,
                robin_charges: None,
            },
            steve_state: Some(steve::SteveState {
                mat_g1: 36,
                mat_wood: 18,
                mat_stone: 0,
                mat_iron: 3,
                mat_gold: 0,
                mat_redstone: 2,
                mat_diamond: 0,
                sword_mat: 1 as char,
                sword_durability: 25.0,
                axe_mat: 1 as char,
                axe_durability: 70.0,
                pick_mat: 1 as char,
                pick_durability: 70.0,
                shovel_mat: 1 as char,
                shovel_durability: 70.0,
            }),
        }
    };
}

#[derive(Serialize, Deserialize, Copy, Clone, Debug)]
pub struct SaveStateSlots {
    player: [SavedState; NUM_SAVE_STATE_SLOTS],
    cpu: [SavedState; NUM_SAVE_STATE_SLOTS],
    cpu2: [SavedState; NUM_SAVE_STATE_SLOTS],
    cpu3: [SavedState; NUM_SAVE_STATE_SLOTS],
}

const NUM_SAVE_STATE_SLOTS: usize = 5;
// I actually had to do it this way, a simple load-from-file in main() caused crashes.
lazy_static::lazy_static! {
    static ref SAVE_STATE_SLOTS : Mutex<SaveStateSlots> = Mutex::new({
        info!("Initialized lazy_static: SAVE_STATE_SLOTS");
        load_from_file()
    });
}

pub fn load_from_file() -> SaveStateSlots {
    let defaults = SaveStateSlots {
        player: [default_save_state!(); NUM_SAVE_STATE_SLOTS],
        cpu: [default_save_state!(); NUM_SAVE_STATE_SLOTS],
        cpu2: [default_save_state!(); NUM_SAVE_STATE_SLOTS],
        cpu3: [default_save_state!(); NUM_SAVE_STATE_SLOTS],
    };

    info!("Checking for previous save state settings in {SAVE_STATES_TOML_PATH}...");
    if std::fs::metadata(SAVE_STATES_TOML_PATH).is_err() {
        return defaults;
    }

    info!("Previous save state settings found. Loading...");
    if let Ok(data) = std::fs::read_to_string(SAVE_STATES_TOML_PATH) {
        let input_slots = toml::from_str::<SaveStateSlots>(&data);
        if let Ok(input_slots) = input_slots {
            return input_slots;
        }
    }

    defaults
}

/// Partner test batches (the recomp lane's one boot, many pairs, 2026-11-18): a new match starts the save states as a fresh
/// boot does: the slots as the file has them, no load under way, no target percent left from the last rep.
#[cfg(feature = "partner_test")]
pub unsafe fn new_match() {
    *SAVE_STATE_SLOTS.data_ptr() = load_from_file();
    MIRROR_STATE = 1.0;
    RANDOM_SLOT = 0;
    TEST_TARGET_PERCENT.store(u32::MAX, core::sync::atomic::Ordering::Relaxed);
}

pub unsafe fn save_to_file() {
    let save_states_str = toml::to_string_pretty(&*SAVE_STATE_SLOTS.data_ptr())
        .expect("Error serializing save state information");
    std::fs::write(SAVE_STATES_TOML_PATH, save_states_str)
        .expect("Could not write save state information to file");
}

unsafe fn save_state_player(slot: usize) -> &'static mut SavedState {
    &mut (*SAVE_STATE_SLOTS.data_ptr()).player[slot]
}

unsafe fn save_state_cpu(slot: usize) -> &'static mut SavedState {
    &mut (*SAVE_STATE_SLOTS.data_ptr()).cpu[slot]
}

unsafe fn save_state_cpu2(slot: usize) -> &'static mut SavedState {
    &mut (*SAVE_STATE_SLOTS.data_ptr()).cpu2[slot]
}

unsafe fn save_state_cpu3(slot: usize) -> &'static mut SavedState {
    &mut (*SAVE_STATE_SLOTS.data_ptr()).cpu3[slot]
}

unsafe fn save_state_for_entry(entry_id: i32, slot: usize) -> &'static mut SavedState {
    match entry_id {
        0 => save_state_player(slot),
        1 => save_state_cpu(slot),
        2 => save_state_cpu2(slot),
        3 => save_state_cpu3(slot),
        _ => save_state_player(slot),
    }
}

pub unsafe fn get_state_pokemon(
    ptrainer_module_accessor: *mut app::BattleObjectModuleAccessor,
) -> u32 {
    let selected_slot = get_slot();
    let pokemon_module_accessor = ptrainer::get_pokemon_module_accessor(ptrainer_module_accessor);
    let entry_id = WorkModule::get_int(
        &mut *pokemon_module_accessor,
        *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID,
    );
    let fighter_kind = save_state_for_entry(entry_id, selected_slot).fighter_kind;
    (fighter_kind - *FIGHTER_KIND_PZENIGAME) as u32
}

pub unsafe fn get_charge_state(
    module_accessor: *mut app::BattleObjectModuleAccessor,
) -> ChargeState {
    let selected_slot = get_slot();
    let entry_id = WorkModule::get_int(
        &mut *module_accessor,
        *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID,
    );
    save_state_for_entry(entry_id, selected_slot).charge
}

pub unsafe fn end_copy_ability(module_accessor: *mut app::BattleObjectModuleAccessor) {
    let selected_slot = get_slot();
    let entry_id = WorkModule::get_int(
        &mut *module_accessor,
        *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID,
    );
    let save_state = save_state_for_entry(entry_id, selected_slot);
    if save_state.state == WaitForCopyAbility {
        save_state.state = NoAction;
    }
}

// MIRROR_STATE == 1 -> Do not mirror
// MIRROR_STATE == -1 -> Do Mirror
static mut MIRROR_STATE: f32 = 1.0;

static mut RANDOM_SLOT: usize = 0;

unsafe fn get_slot() -> usize {
    // Whether a random slot is in use, without drawing a random number: get_random() draws from the game's own stream,
    // which in Arena practice both consoles must draw from alike (TAIGA-1-US-181).
    if read_with(&MENU, |m| m.randomize_slots) != SaveStateSlot::empty() {
        RANDOM_SLOT
    } else {
        read_with(&MENU, |m| m.save_state_slot).into_idx().unwrap_or(0)
    }
}

pub unsafe fn is_killing() -> bool {
    let s = get_slot();
    for i in 0..4i32 {
        let ss = save_state_for_entry(i, s);
        if (ss.state == KillPlayer || ss.state == WaitForAlive) && entry_is_active(i) {
            return true;
        }
    }
    false
}

pub unsafe fn is_loading() -> bool {
    let s = get_slot();
    for i in 0..4i32 {
        let ss = save_state_for_entry(i, s);
        if ss.state != NoAction {
            if seen_within(i, LOAD_ABSENT_FRAMES) {
                return true;
            } else {
                // Entry not on screen — clear stuck state
                ss.state = NoAction;
            }
        }
    }
    false
}

/// Asks for a save state load, as the Load State combo does, on P1's next fighter hook.
pub fn request_load() {
    LOAD_REQUESTED.store(true, std::sync::atomic::Ordering::Relaxed);
}

static ITEM_PENDING: [std::sync::atomic::AtomicBool; 4] = [
    std::sync::atomic::AtomicBool::new(false),
    std::sync::atomic::AtomicBool::new(false),
    std::sync::atomic::AtomicBool::new(false),
    std::sync::atomic::AtomicBool::new(false),
];

static LOAD_REQUESTED: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Arena practice (TAIGA-1-US-181): either player's save or load, applied on both consoles on the same frame
/// (arena_menu's SaveState command): 1 save, 2 load, taken by the first fighter this runs for.
static ARENA_REQUEST: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
/// Per entry: frames its part of an Arena load has placed it (at most two).
static ARENA_PLACED: [std::sync::atomic::AtomicU32; 4] = [
    std::sync::atomic::AtomicU32::new(0),
    std::sync::atomic::AtomicU32::new(0),
    std::sync::atomic::AtomicU32::new(0),
    std::sync::atomic::AtomicU32::new(0),
];
/// An Arena load that KOs the fighters is under way: the offline load's hooks (respawn at once, KO silenced, no score
/// effect, Kirby and Pokémon Trainer steps) run in Arena too until every fighter has finished loading.
static ARENA_LOADING: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);
/// The slots saved in this Arena session (bit per slot). A load of any other slot does nothing.
static ARENA_SAVED: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
/// This console's own slots, put aside for the Arena session and put back after it.
static ARENA_STASH: Mutex<Option<SaveStateSlots>> = Mutex::new(None);

fn empty_slots() -> SaveStateSlots {
    SaveStateSlots {
        player: [default_save_state!(); NUM_SAVE_STATE_SLOTS],
        cpu: [default_save_state!(); NUM_SAVE_STATE_SLOTS],
        cpu2: [default_save_state!(); NUM_SAVE_STATE_SLOTS],
        cpu3: [default_save_state!(); NUM_SAVE_STATE_SLOTS],
    }
}

/// Arena practice starts: both consoles get empty slots and the same state (this console's own slots wait in
/// ARENA_STASH). Nothing is written to save_states.toml until the session ends.
pub unsafe fn arena_begin() {
    use std::sync::atomic::Ordering::Relaxed;
    {
        let mut stash = ARENA_STASH.lock();
        if stash.is_none() {
            *stash = Some(*SAVE_STATE_SLOTS.data_ptr());
        }
    }
    *SAVE_STATE_SLOTS.data_ptr() = empty_slots();
    MIRROR_STATE = 1.0;
    RANDOM_SLOT = 0;
    ARENA_REQUEST.store(0, Relaxed);
    ARENA_SAVED.store(0, Relaxed);
    for p in &ARENA_PLACED {
        p.store(0, Relaxed);
    }
    ARENA_LOADING.store(false, Relaxed);
    crate::arena_probe::ko_count::clear_all();
    LOAD_REQUESTED.store(false, Relaxed);
    for p in &ITEM_PENDING {
        p.store(false, Relaxed);
    }
}

/// Arena practice ends: this console's own slots back.
pub unsafe fn arena_end() {
    use std::sync::atomic::Ordering::Relaxed;
    if let Some(own) = ARENA_STASH.lock().take() {
        *SAVE_STATE_SLOTS.data_ptr() = own;
    }
    ARENA_REQUEST.store(0, Relaxed);
    ARENA_LOADING.store(false, Relaxed);
    crate::arena_probe::ko_count::clear_all();
    MIRROR_STATE = 1.0;
    RANDOM_SLOT = 0;
}

/// Whether an Arena load that KOs the fighters is under way (the training-mode hooks then act as offline).
pub fn arena_loading() -> bool {
    ARENA_LOADING.load(std::sync::atomic::Ordering::Relaxed)
}

/// op 134: an entry's falls, stocks, self-destructs and KOs scored at a load's start (phase 0) and end (phase 1).
fn record_counts(entry: i32, phase: u64) {
    let c = crate::arena_probe::ko_count::counts(entry);
    crate::arena_probe::record(134, entry as u32, [phase, c[0], c[1], c[2], c[3], crate::arena_probe::sim() as u64, 0, 0]);
}

/// A save (`load` false) or load, from arena_menu on both consoles on the same frame. Returns the menu's slot (logged).
pub fn arena_request(load: bool) -> usize {
    ARENA_REQUEST.store(if load { 2 } else { 1 }, std::sync::atomic::Ordering::Relaxed);
    read_with(&MENU, |m| m.save_state_slot).into_idx().unwrap_or(0)
}

/// How many saves have been made since the game started.
static SAVES: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);

pub fn saves() -> u32 {
    SAVES.load(std::sync::atomic::Ordering::Relaxed)
}

/// Where a load puts a fighter instead of its saved spot, as (x, facing), until cleared.
static PLACEMENTS: RwLock<[Option<(f32, f32)>; 4]> = RwLock::new([None; 4]);

pub fn set_placement(entry: i32, x: f32, lr: f32) {
    if (0..4).contains(&entry) {
        lock_write(&PLACEMENTS)[entry as usize] = Some((x, lr));
    }
}

pub fn clear_placements() {
    assign(&PLACEMENTS, [None; 4]);
}

fn placement(entry: i32) -> Option<(f32, f32)> {
    if (0..4).contains(&entry) {
        read(&PLACEMENTS)[entry as usize]
    } else {
        None
    }
}

/// Where the selected slot puts a fighter, with mirroring applied.
#[derive(Clone, Copy)]
pub struct SavedSpot {
    pub x: f32,
    pub y: f32,
    pub lr: f32,
    pub grounded: bool,
    pub fighter_kind: i32,
}

pub unsafe fn saved_spot(entry: i32) -> SavedSpot {
    let save_state = save_state_for_entry(entry, get_slot());
    SavedSpot {
        x: mirrored_x(save_state.x),
        y: save_state.y,
        lr: MIRROR_STATE * save_state.lr,
        grounded: save_state.situation_kind == SITUATION_KIND_GROUND,
        fighter_kind: save_state.fighter_kind,
    }
}

/// Whether this entry's part of the load is over (or no load is under way).
#[cfg(feature = "partner_test")]
pub unsafe fn entry_loaded(entry: i32) -> bool {
    (0..4).contains(&entry) && save_state_for_entry(entry, get_slot()).state == NoAction
}

/// The x a load puts this entry at: its placement, else its slot's spot with mirroring applied (as PosMove does).
#[cfg(feature = "partner_test")]
pub unsafe fn load_x(entry: i32) -> f32 {
    placement(entry).map_or_else(|| saved_spot(entry).x, |(x, _)| x)
}

unsafe fn mirrored_x(x: f32) -> f32 {
    if MIRROR_STATE == -1.0 {
        MIRROR_STATE * (x - get_stage_offset(stage_id()))
    } else {
        x
    }
}

/// Last frame each entry had save_states() called.
static ENTRY_LAST_SEEN: [std::sync::atomic::AtomicU32; 4] = [
    std::sync::atomic::AtomicU32::new(0),
    std::sync::atomic::AtomicU32::new(0),
    std::sync::atomic::AtomicU32::new(0),
    std::sync::atomic::AtomicU32::new(0),
];

/// Returns true if save_states() was called for this entry within the last 2 frames.
/// This distinguishes on-screen fighters from "benched" fighters that exist in memory
/// but aren't processed by the game (e.g. entry 3 when CPU count < 3).
/// Frames a loading entry may go unseen before its load is dropped as stuck. A Pokémon Trainer's Pokémon isn't run for 3 or 4
/// frames while it's KO'd at the start of a load: with 2, its load was dropped there, so it was never moved to its place or given
/// its percent, and respawned at 0% (Switch 1 load logs, 2026-11-15: Squirtle began every rep at 0% where the others had 60%, and
/// the partner found no plan where the lighter launch landed too soon).
const LOAD_ABSENT_FRAMES: u32 = 10;

/// Whether this entry's fighter has run within the last `frames` frames.
fn seen_within(entry_id: i32, frames: u32) -> bool {
    if entry_id < 0 || entry_id >= 4 {
        return false;
    }
    let last_seen = ENTRY_LAST_SEEN[entry_id as usize].load(std::sync::atomic::Ordering::Relaxed);
    frame_counter::ingame_frames().wrapping_sub(last_seen) <= frames
}

pub fn entry_is_active(entry_id: i32) -> bool {
    if entry_id < 0 || entry_id >= 4 { return false; }
    // Real frames: save_states() runs 2-3 times a frame for a fighter whose status changes. Counting P1's calls made other
    // fighters look absent when P1 acted just as a load began, and is_loading then cancelled their part of the load.
    let current = frame_counter::ingame_frames();
    let last_seen = ENTRY_LAST_SEEN[entry_id as usize].load(std::sync::atomic::Ordering::Relaxed);
    current.wrapping_sub(last_seen) <= 2
}

pub unsafe fn should_mirror() -> f32 {
    match read_with(&MENU, |m| m.save_state_mirroring) {
        SaveStateMirroring::NONE => 1.0,
        SaveStateMirroring::ALTERNATE => -MIRROR_STATE,
        SaveStateMirroring::RANDOM => ([-1.0, 1.0])[get_random_int(2) as usize],
        _ => panic!(
            "Invalid value in should_mirror: {}",
            read_with(&MENU, |m| m.save_state_mirroring)
        ),
    }
}

pub unsafe fn get_param_int(
    module_accessor: &mut app::BattleObjectModuleAccessor,
    param_type: u64,
    param_hash: u64,
) -> Option<i32> {
    if param_type == hash40("common") {
        if param_hash == hash40("dead_rebirth_wait_frame") {
            let jostle_frame = WorkModule::get_int(
                module_accessor,
                *FIGHTER_INSTANCE_WORK_ID_INT_HIT_STOP_IGNORE_JOSTLE_FRAME,
            );
            if jostle_frame > 1 {
                // Allow jostle to stop being ignored before we respawn
                WorkModule::set_int(
                    module_accessor,
                    1,
                    *FIGHTER_INSTANCE_WORK_ID_INT_HIT_STOP_IGNORE_JOSTLE_FRAME,
                );
            }
            // Remove Shulk Monado Art Damage Effects
            WorkModule::set_int(
                module_accessor,
                0,
                *FIGHTER_INSTANCE_WORK_ID_INT_SHULK_MONAD_ARTS_DAMAGE_FLASH_FRAME,
            );
            EffectModule::remove_common(module_accessor, Hash40::new("monad_arts_damage_buster"));
            EffectModule::remove_common(module_accessor, Hash40::new("monad_arts_damage_smash"));
            // TODO: We should try to remove all effects here
            return Some(1);
        }
        if param_hash == hash40("rebirth_move_frame") {
            return Some(0);
        }
        if param_hash == hash40("rebirth_move_frame_trainer") && is_loading() {
            return Some(0);
        }
        if param_hash == hash40("rebirth_wait_frame") {
            return Some(0);
        }
        if param_hash == hash40("rebirth_invincible_frame") {
            return Some(0);
        }
        if param_hash == hash40("rebirth_invincible_add_frame") {
            return Some(0);
        }
    }
    if param_type == hash40("param_mball")
        && param_hash == hash40("change_fly_frame")
        && is_loading()
    {
        return Some(0);
    }

    None
}

fn get_stage_offset(stage_id: i32) -> f32 {
    let offsets: HashMap<i32, f32> = HashMap::from([
        (*StageID::Animal_Village, 1.195),
        (*StageID::Animal_City, 1.448),
        (*StageID::Yoshi_Island, -1.053),
    ]);

    *offsets.get(&stage_id).unwrap_or(&0.0)
}

/// Partner test, rep lists (2026-11-17): the target's (entry 1's) percent on the next save state loads, as f32 bits, instead of
/// the save state's or a random one; u32::MAX for the profile's own choice. Set per rep by test_script.rs.
#[cfg(feature = "partner_test")]
pub static TEST_TARGET_PERCENT: core::sync::atomic::AtomicU32 = core::sync::atomic::AtomicU32::new(u32::MAX);

/// Applies TEST_TARGET_PERCENT to `module_accessor` if it's entry 1 and one is set; whether it did.
#[cfg(feature = "partner_test")]
unsafe fn test_target_percent(module_accessor: &mut app::BattleObjectModuleAccessor) -> bool {
    let bits = TEST_TARGET_PERCENT.load(core::sync::atomic::Ordering::Relaxed);
    if bits == u32::MAX || WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID) != 1 {
        return false;
    }
    set_damage(module_accessor, f32::from_bits(bits));
    true
}

#[cfg(not(feature = "partner_test"))]
unsafe fn test_target_percent(_module_accessor: &mut app::BattleObjectModuleAccessor) -> bool {
    false
}

fn set_damage(module_accessor: &mut app::BattleObjectModuleAccessor, damage: f32) {
    unsafe {
        DamageModule::heal(
            module_accessor,
            -DamageModule::damage(module_accessor, 0),
            0,
        );
        DamageModule::add_damage(module_accessor, damage, 0);
    }
}

unsafe fn on_ptrainer_death(module_accessor: &mut app::BattleObjectModuleAccessor) {
    if !is_ptrainer(module_accessor) {
        return;
    }
    let ptrainer_module_accessor = ptrainer::get_ptrainer_module_accessor(module_accessor);
    WorkModule::off_flag(
        ptrainer_module_accessor,
        *WEAPON_PTRAINER_PTRAINER_INSTANCE_WORK_ID_FLAG_ENABLE_CHANGE_POKEMON,
    );
    MotionModule::set_rate(ptrainer_module_accessor, 1000.0);
    if let Some(ptrainer_masterball_module_accessor) =
        ptrainer::get_ptrainer_mball_module_accessor(ptrainer_module_accessor)
    {
        MotionModule::set_rate(ptrainer_masterball_module_accessor, 1000.0);
        ArticleModule::set_visibility_whole(
            ptrainer::get_ptrainer_module_accessor(module_accessor),
            *WEAPON_PTRAINER_PTRAINER_GENERATE_ARTICLE_MBALL,
            false,
            ArticleOperationTarget(*ARTICLE_OPE_TARGET_ALL),
        );
    }
}

pub unsafe fn on_death(fighter_kind: i32, module_accessor: &mut app::BattleObjectModuleAccessor) {
    SoundModule::stop_all_sound(module_accessor);
    // All articles have ID <= 0x25
    (0..=0x25)
        .filter(|article_idx| {
            !ARTICLE_ALLOWLIST.iter().any(|article_allowed| {
                article_allowed.0 == fighter_kind && article_allowed.1 == *article_idx
            })
        })
        .for_each(|article_idx| {
            if ArticleModule::is_exist(module_accessor, article_idx) {
                let article: *mut app::Article =
                    ArticleModule::get_article(module_accessor, article_idx);
                let article_object_id = Article::get_battle_object_id(article);
                ArticleModule::remove_exist_object_id(module_accessor, article_object_id as u32);
            }
        });
    let item_mgr = *(read(&ITEM_MANAGER_ADDR) as *mut *mut app::ItemManager);
    (0..ItemManager::get_num_of_active_item_all(item_mgr)).for_each(|item_idx| {
        let item = ItemManager::get_active_item(item_mgr, item_idx);
        if item != 0 {
            let item = item as *mut Item;
            let item_battle_object_id = app::lua_bind::Item::get_battle_object_id(item) as u32;
            ItemManager::remove_item_from_id(item_mgr, item_battle_object_id);
        }
    });
    MotionAnimcmdModule::set_sleep(module_accessor, true);
    SoundModule::pause_se_all(module_accessor, true);
    ControlModule::stop_rumble(module_accessor, true);
    SoundModule::stop_all_sound(module_accessor);
    // Return camera to normal when loading save state
    SlowModule::clear_whole(module_accessor);
    CameraModule::zoom_out(module_accessor, 0);
    // Remove blue effect (but does not remove darkened screen)
    EffectModule::kill_kind(
        module_accessor,
        Hash40::new("sys_bg_criticalhit"),
        false,
        false,
    );
    // Removes the darkened screen from special zooms
    // If there's a crit that doesn't get removed, it's likely bg_criticalhit2.
    EffectModule::remove_screen(module_accessor, Hash40::new("bg_criticalhit"), 0);
    // Remove all quakes to prevent screen shake lingering through load.
    for quake_kind in *CAMERA_QUAKE_KIND_NONE..=*CAMERA_QUAKE_KIND_MAX {
        CameraModule::stop_quake(module_accessor, quake_kind);
    }
}

/// Gives this fighter the item its load set up, once every fighter has finished loading. Each fighter's return removes every
/// item in the match (on_death), so one given while another fighter is still coming back doesn't last. P1 often comes back last.
unsafe fn give_pending_item(module_accessor: &mut app::BattleObjectModuleAccessor, entry_id: i32) {
    use std::sync::atomic::Ordering::Relaxed;
    if !(0..4).contains(&entry_id) || !ITEM_PENDING[entry_id as usize].load(Relaxed) || is_loading() {
        return;
    }
    ITEM_PENDING[entry_id as usize].store(false, Relaxed);
    if entry_id == 0 {
        apply_item(read_with(&MENU, |m| m.character_item));
    } else if let Some(variation) = current_profile_with(|p| p.held_item).variation() {
        give_own_item(module_accessor, variation);
    }
}

pub unsafe fn save_states(module_accessor: &mut app::BattleObjectModuleAccessor) {
    // Arena practice (TAIGA-1-US-181): run from arena.rs once per fighter per simulation frame on both consoles.
    let arena = crate::training::arena::active();
    if read_with(&MENU, |m| m.save_state_enable) == OnOff::OFF {
        if arena {
            ARENA_REQUEST.store(0, std::sync::atomic::Ordering::Relaxed);
        }
        return;
    }

    let selected_slot = get_slot();
    let entry_id = WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    // Arena loads KO the fighters as offline loads do, without counting the KOs, when the count hooks are installed
    // (arena_probe::ko_count); otherwise each fighter is placed at its spot without a KO. Either way the placement below
    // re-grounds or lifts it, forces its status and lasts at most two frames.
    let arena_ko = arena && crate::arena_probe::ko_count::installed();
    if arena_ko && ARENA_LOADING.load(std::sync::atomic::Ordering::Relaxed) && !is_loading() {
        ARENA_LOADING.store(false, std::sync::atomic::Ordering::Relaxed);
    }

    // Track which entries are actively processed by the game
    if entry_id >= 0 && entry_id < 4 {
        ENTRY_LAST_SEEN[entry_id as usize].store(frame_counter::ingame_frames(), std::sync::atomic::Ordering::Relaxed);
    }
    let is_cpu = if arena { entry_id >= 2 } else { !doubles::is_human_entry(entry_id) };
    let save_state = save_state_for_entry(entry_id, selected_slot);
    if arena && save_state.state != NoAction {
        // op 129: a fighter's call while its part of a load or save is under way (its state before this call).
        crate::arena_probe::record(129, entry_id as u32, [save_state.state as u64, StatusModule::status_kind(module_accessor) as u64,
            PostureModule::pos_x(module_accessor).to_bits() as u64, PostureModule::pos_y(module_accessor).to_bits() as u64,
            selected_slot as u64, crate::arena_probe::sim() as u64, is_dead(module_accessor) as u64, 0]);
    }

    let fighter_kind = app::utility::get_kind(module_accessor);
    let fighter_is_nana = fighter_kind == *FIGHTER_KIND_NANA;

    give_pending_item(module_accessor, entry_id);

    // Reset state
    let autoload_reset = read_with(&MENU, |m| m.save_state_autoload) == OnOff::ON
        && save_state.state == NoAction
        && is_dead(module_accessor);
    let mut triggered_reset: bool = false;
    if arena {
        // Online the combos come from arena_menu (either player, the same frame on both consoles), not this pad.
        button_config::combo_passes(button_config::ButtonCombo::LoadState);
        if !fighter_is_nana {
            triggered_reset = ARENA_REQUEST
                .compare_exchange(2, 0, std::sync::atomic::Ordering::Relaxed, std::sync::atomic::Ordering::Relaxed)
                .is_ok();
        }
    } else if !is_operation_cpu(module_accessor) && !fighter_is_nana {
        triggered_reset = button_config::combo_passes(button_config::ButtonCombo::LoadState);
    }
    if entry_id == 0 && !fighter_is_nana && LOAD_REQUESTED.swap(false, std::sync::atomic::Ordering::Relaxed) {
        triggered_reset = true;
    }
    if (autoload_reset || triggered_reset) && !fighter_is_nana {
        if save_state.state == NoAction {
            let random_slot = read_with(&MENU, |m| m.randomize_slots).get_random();
            let slot = if random_slot != SaveStateSlot::empty() {
                RANDOM_SLOT = random_slot.into_idx().unwrap_or(0);
                RANDOM_SLOT
            } else {
                selected_slot
            };

            if arena {
                // Online a load KOs the fighters as offline, and arena_probe::ko_count keeps those KOs out of the
                // count. Without the count hooks a load never KOs a fighter: WaitForAlive clears its projectiles and
                // items (on_death) and moves it to its saved spot at once, or after its respawn if it is KO'd (Auto
                // Save States). Only a slot saved in this session loads; both consoles agree on which.
                if ARENA_SAVED.load(std::sync::atomic::Ordering::Relaxed) & (1 << slot) == 0 {
                    notifications::clear_notification("Save State");
                    notifications::notification("Save State".to_string(), format!("Slot {} is empty", slot + 1), 120);
                    return;
                }
                RANDOM_SLOT = slot;
                let mut mask = 0u64;
                for i in 0..4i32 {
                    if i == entry_id || entry_is_active(i) {
                        save_state_for_entry(i, slot).state = if arena_ko { KillPlayer } else { WaitForAlive };
                        mask |= 1 << i;
                        record_counts(i, 0);
                    }
                }
                if arena_ko {
                    ARENA_LOADING.store(true, std::sync::atomic::Ordering::Relaxed);
                }
                // op 130: a load starts (the fighter that took it, the slot, the fighters taking part).
                crate::arena_probe::record(130, entry_id as u32, [slot as u64, mask, crate::arena_probe::sim() as u64,
                    frame_counter::ingame_frames() as u64, 0, 0, 0, 0]);
            } else {
                save_state_player(slot).state = KillPlayer;
                if entry_is_active(1) { save_state_cpu(slot).state = KillPlayer; }
                if entry_is_active(2) { save_state_cpu2(slot).state = KillPlayer; }
                if entry_is_active(3) { save_state_cpu3(slot).state = KillPlayer; }
            }
        }
        MIRROR_STATE = should_mirror();
        // end input recording playback
        input_record::stop_playback();
        return;
    }

    // Check save combo once — combo_passes is consumptive (resets flag on read).
    let save_combo_pressed = if arena {
        button_config::combo_passes(button_config::ButtonCombo::SaveState);
        !fighter_is_nana
            && ARENA_REQUEST
                .compare_exchange(1, 0, std::sync::atomic::Ordering::Relaxed, std::sync::atomic::Ordering::Relaxed)
                .is_ok()
    } else {
        button_config::combo_passes(button_config::ButtonCombo::SaveState)
    };

    // NoAction fast path: skip expensive state machine setup.
    // Only need to check save trigger; all other states need full context below.
    if save_state.state == NoAction && !save_combo_pressed {
        return;
    }

    // Deferred setup — only computed when state machine is active or save triggered
    let status = StatusModule::status_kind(module_accessor);
    let fighter_is_ptrainer = is_ptrainer(module_accessor);
    let fighter_is_popo = fighter_kind == *FIGHTER_KIND_POPO;
    let fighter_is_buffable = [
        *FIGHTER_KIND_BRAVE,
        *FIGHTER_KIND_CLOUD,
        *FIGHTER_KIND_JACK,
        *FIGHTER_KIND_LITTLEMAC,
        *FIGHTER_KIND_EDGE,
        *FIGHTER_KIND_WIIFIT,
        *FIGHTER_KIND_SHULK,
        *FIGHTER_KIND_TANTAN,
        *FIGHTER_KIND_WARIO,
    ]
    .contains(&fighter_kind);

    // Kill the fighter and move them to camera bounds
    // Note: Nana shouldn't control her state here. Popo will give a signal to have
    // Nana move into NanaPosMove once he moves.
    if save_state.state == KillPlayer && !fighter_is_nana {
        on_ptrainer_death(module_accessor);
        if !is_dead(module_accessor) {
            if arena {
                // This KO isn't counted: no fall, stock, self-destruct or KO credit (arena_probe::ko_count).
                crate::arena_probe::ko_count::set_uncounted(entry_id, true);
            }
            StatusModule::change_status_force(module_accessor, *FIGHTER_STATUS_KIND_DEAD, true);
        }

        save_state.state = WaitForAlive;

        return;
    }

    if save_state.state == WaitForAlive {
        on_ptrainer_death(module_accessor);
        if !is_dead(module_accessor) && !fighter_is_nana {
            if arena {
                // Back after the load's KO: KOs count again.
                crate::arena_probe::ko_count::set_uncounted(entry_id, false);
            }
            on_death(fighter_kind, module_accessor);
            save_state.state = PosMove;
        }
    }

    // move to correct pos
    if save_state.state == PosMove || save_state.state == NanaPosMove {
        let status_kind = StatusModule::status_kind(module_accessor);
        if save_state.state == NanaPosMove
            && (!fighter_is_nana || (status_kind == FIGHTER_STATUS_KIND_STANDBY))
        {
            return;
        }
        SoundModule::stop_all_sound(module_accessor);
        MotionAnimcmdModule::set_sleep(module_accessor, false);
        SoundModule::pause_se_all(module_accessor, false);
        ControlModule::stop_rumble(module_accessor, false);
        KineticModule::clear_speed_all(module_accessor);

        let mut pos = Vector3f {
            x: mirrored_x(save_state.x),
            y: save_state.y,
            z: 0.0,
        };

        // Adjust fighter y position if they won't grab ledge when they should
        adjust_ledge_pos(&mut pos, save_state.fighter_kind, save_state.situation_kind);
        let mut lr = MIRROR_STATE * save_state.lr;
        if let Some((placed_x, placed_lr)) = placement(entry_id) {
            pos.x = placed_x;
            lr = placed_lr;
        }
        PostureModule::set_pos(module_accessor, &pos);
        PostureModule::set_lr(module_accessor, lr);
        if arena {
            // Online, put the fighter on the ground for a ground save (as HewDraw Remix re-grounds a fighter), in the air
            // otherwise. Without the KO it may be anywhere when the load comes; after it, a respawned fighter put on a
            // platform's surface stayed in Fall there on hardware (2026-12-07, build dbbf689), placed again every frame.
            if save_state.situation_kind == SITUATION_KIND_GROUND {
                GroundModule::attach_ground(module_accessor, false);
                StatusModule::set_situation_kind(module_accessor, app::SituationKind(*SITUATION_KIND_GROUND), false);
            } else {
                StatusModule::set_situation_kind(module_accessor, app::SituationKind(*SITUATION_KIND_AIR), false);
                GroundModule::set_correct(module_accessor, app::GroundCorrectKind(*GROUND_CORRECT_KIND_AIR));
            }
        }
        if arena {
            // op 131: a fighter put at its saved spot.
            crate::arena_probe::record(131, entry_id as u32, [pos.x.to_bits() as u64, pos.y.to_bits() as u64,
                status as u64, save_state.situation_kind as u64, crate::arena_probe::sim() as u64, 0, 0, 0]);
        }
        reset::on_reset();

        if save_state.situation_kind == SITUATION_KIND_GROUND {
            if status != FIGHTER_STATUS_KIND_WAIT {
                request_status(
                    arena,
                    module_accessor,
                    *FIGHTER_STATUS_KIND_WAIT,
                    false,
                );
            } else {
                save_state.state = NoAction;
            }
        } else if save_state.situation_kind == SITUATION_KIND_AIR {
            if status != FIGHTER_STATUS_KIND_FALL {
                request_status(
                    arena,
                    module_accessor,
                    *FIGHTER_STATUS_KIND_FALL,
                    false,
                );
            } else {
                save_state.state = NoAction;
            }
        } else if save_state.situation_kind == SITUATION_KIND_CLIFF {
            if status != FIGHTER_STATUS_KIND_FALL
                && status != FIGHTER_STATUS_KIND_CLIFF_CATCH_MOVE
                && status != FIGHTER_STATUS_KIND_CLIFF_CATCH
            {
                request_status(
                    arena,
                    module_accessor,
                    *FIGHTER_STATUS_KIND_FALL,
                    false,
                );
            } else {
                save_state.state = NoAction;
            }
        } else {
            save_state.state = NoAction;
        }
        // Arena practice: placed on two frames at most, and the load goes on. Offline the fighter has just respawned and
        // stands; online it may be in the air, where Wait turns straight into Fall, so waiting for Wait would hold it at
        // its spot in the air for good. The second frame places it again once the forced status has taken over (a
        // placement made during a jump is undone by the status change). Saved on the ground, it then lands there.
        if arena && (0..4).contains(&entry_id) {
            let placed = &ARENA_PLACED[entry_id as usize];
            if save_state.state != NoAction && placed.fetch_add(1, std::sync::atomic::Ordering::Relaxed) >= 1 {
                save_state.state = NoAction;
            }
            if save_state.state == NoAction {
                placed.store(0, std::sync::atomic::Ordering::Relaxed);
            }
        }

        // If we're done moving, reset percent, handle charges, and apply buffs
        if save_state.state == NoAction {
            if arena {
                record_counts(entry_id, 1);
            }
            // Set damage of the save state
            if !is_cpu {
                match read_with(&MENU, |m| m.save_damage_player) {
                    SaveDamage::SAVED => {
                        set_damage(module_accessor, save_state.percent);
                    }
                    SaveDamage::RANDOM => {
                        // Gen random value
                        let pct: f32 = get_random_float(
                            read_with(&MENU, |m| m.save_damage_limits_player).LOWER as f32,
                            read_with(&MENU, |m| m.save_damage_limits_player).UPPER as f32,
                        );
                        set_damage(module_accessor, pct);
                    }
                    SaveDamage::DEFAULT => {
                        if arena {
                            crate::training::arena_native_menu::reset_damage(module_accessor, entry_id as usize);
                        }
                    }
                    _ => panic!(
                        "Invalid value in save_states()::save_damage_player: {}",
                        read_with(&MENU, |m| m.save_damage_player)
                    ),
                }
            } else if !test_target_percent(module_accessor) {
                let profile = if arena { get_cpu_profile(entry_id) } else { current_profile() };
                match profile.save_damage_cpu {
                    SaveDamage::SAVED => {
                        set_damage(module_accessor, save_state.percent);
                    }
                    SaveDamage::RANDOM => {
                        // Gen random value
                        let pct: f32 = get_random_float(
                            profile.save_damage_limits_cpu.UPPER as f32,
                            profile.save_damage_limits_cpu.LOWER as f32,
                        );
                        set_damage(module_accessor, pct);
                    }
                    SaveDamage::DEFAULT => {
                        if arena {
                            crate::training::arena_native_menu::reset_damage(module_accessor, entry_id as usize);
                        }
                    }
                    _ => panic!(
                        "Invalid value in save_states()::save_damage_cpu: {}",
                        profile.save_damage_cpu
                    ),
                }
            }

            // Set to held item
            // Its item, once everyone has finished loading (give_pending_item). The Character Item row is P1's: it used to
            // run once per human, giving P1 the item twice with a human P2. P2 to P4 hold what their own profile says.
            let has_item = if entry_id == 0 {
                read_with(&MENU, |m| m.character_item) != CharacterItem::NONE
            } else {
                current_profile_with(|p| p.held_item).variation().is_some()
            };
            if has_item && !fighter_is_nana && (0..4).contains(&entry_id) {
                ITEM_PENDING[entry_id as usize].store(true, std::sync::atomic::Ordering::Relaxed);
            }

            // The rep matrix's save states were made with another fighter in the partner's slot, so an Olimar partner loads with
            // no Pikmin, and his forward, back, up and down airs are the lead Pikmin's: with none they hit nothing (the user,
            // 2026-11-19; his kit capture had no article on any frame). Test builds give him red, yellow and blue, the game's
            // pluck order, on every load (`charge::handle_charge` removes his Pikmin, then spawns these in order).
            #[cfg(feature = "partner_test")]
            if fighter_kind == FIGHTER_KIND_PIKMIN && save_state.fighter_kind != fighter_kind {
                let pikmin = charge::ChargeState { int_x: Some(0), int_y: Some(1), int_z: Some(2), ..Default::default() };
                charge::handle_charge(module_accessor, fighter_kind, pikmin);
            }
            // Set the charge of special moves if the fighter matches the kind in the save state
            if save_state.fighter_kind == fighter_kind {
                charge::handle_charge(module_accessor, fighter_kind, save_state.charge);
                // If we ever want to buff kirby, we have to move this to after apply buff
                if fighter_kind == FIGHTER_KIND_KIRBY {
                    save_state.state = WaitForCopyAbility;
                }
            }
            // Buff the fighter if they're one of the fighters who can be buffed
            if fighter_is_buffable {
                save_state.state = ApplyBuff;
            }
            // Perform fighter specific loading actions
            if let Some(load_steve) = save_state.steve_state {
                steve::load_steve_state(module_accessor, load_steve);
            }
            // Play Training Reset SFX, since silence is eerie
            // Only play for entry 1 so we don't have overlapping sounds
            if entry_id == 1 {
                SoundModule::play_se_no3d(
                    module_accessor,
                    Hash40::new("se_system_position_reset"),
                    true,
                    true,
                );
            }
            if fighter_is_ptrainer {
                WorkModule::on_flag(
                    ptrainer::get_ptrainer_module_accessor(module_accessor),
                    *WEAPON_PTRAINER_PTRAINER_INSTANCE_WORK_ID_FLAG_ENABLE_CHANGE_POKEMON,
                );
                save_state.state = WaitForPokemonSwitch;
            }
        }

        // if the fighter is Popo, change the state to one where only Nana can move
        // This is needed because for some reason, outside of frame by frame mode,
        // Popo will keep trying to move instead of letting Nana move if you just
        // change the state back to PosMove
        let prev_status_kind = StatusModule::prev_status_kind(module_accessor, 0);
        if prev_status_kind == FIGHTER_STATUS_KIND_REBIRTH && fighter_is_popo {
            save_state.state = NanaPosMove;
        }

        // if we're recording on state load, record
        if read_with(&MENU, |m| m.record_trigger).contains(&RecordTrigger::SAVESTATE)
        {
            if entry_id == input_record::recording_cpu() {
                input_record::lockout_record();
            }
            return;
        }
        // otherwise, begin input recording playback if selected
        // for ledge, don't do this - if you want playback on a ledge, you have to set it as a ledge option,
        // otherwise there too many edge cases here
        else if entry_id == input_record::recording_cpu()
            && read_with(&MENU, |m| m.save_state_playback).get_random() != PlaybackSlot::empty()
            && save_state.situation_kind != SITUATION_KIND_CLIFF
        {
            input_record::playback(read_with(&MENU, |m| m.save_state_playback).get_random().into_idx());
        }

        return;
    }

    if save_state.state == ApplyBuff {
        // needs its own save_state.state since this may take multiple frames, want it to loop
        if buff::handle_buffs(module_accessor, fighter_kind, status) {
            // returns true when done buffing fighter
            buff::restart_buff(module_accessor);
            // set is_buffing back to false when done
            save_state.state = NoAction;
        }
    }

    // If we switched last frame, artifacts and sound should be cleaned up, so transition into NoAction
    if save_state.state == WaitForPokemonSwitch
        && ptrainer::is_switched(ptrainer::get_ptrainer_module_accessor(module_accessor))
    {
        save_state.state = NoAction;
    }

    // Wait for Copy Ability to be applied if needed, exit otherwise
    if save_state.state == WaitForCopyAbility {
        let is_copy_start = WorkModule::is_flag(module_accessor, 0x20000104); // *FIGHTER_KIRBY_INSTANCE_WORK_ID_FLAG_COPY_ON_START
        if !is_copy_start {
            save_state.state = NoAction;
        }
    }

    // Save state
    if save_combo_pressed {
        // Don't begin saving state if Nana's delayed input is captured
        MIRROR_STATE = 1.0;
        let save_slot = read_with(&MENU, |m| m.save_state_slot).into_idx().unwrap_or(0);
        save_state_player(save_slot).state = Save;
        if entry_is_active(1) { save_state_cpu(save_slot).state = Save; }
        if entry_is_active(2) { save_state_cpu2(save_slot).state = Save; }
        if entry_is_active(3) { save_state_cpu3(save_slot).state = Save; }
        notifications::clear_notification("Save State");
        notifications::notification(
            "Save State".to_string(),
            format!("Saved Slot {}", read_with(&MENU, |m| m.save_state_slot)),
            120,
        );
    }

    if save_state.state == Save && !fighter_is_nana {
        // Don't save states with Nana. Should already be fine, just a safety.
        save_state.state = NoAction;
        save_state.x = PostureModule::pos_x(module_accessor);
        save_state.y = PostureModule::pos_y(module_accessor);
        save_state.lr = PostureModule::lr(module_accessor);
        save_state.percent = DamageModule::damage(module_accessor, 0);
        save_state.situation_kind = StatusModule::situation_kind(module_accessor);
        if arena {
            // op 132: a fighter's saved spot.
            crate::arena_probe::record(132, entry_id as u32, [save_state.x.to_bits() as u64, save_state.y.to_bits() as u64,
                save_state.situation_kind as u64, selected_slot as u64, crate::arena_probe::sim() as u64, 0, 0, 0]);
        }
        #[cfg(feature = "partner_test")]
        crate::training::partner::test_script::on_saved(
            entry_id,
            save_state.x,
            save_state.y,
            save_state.lr,
            save_state.percent,
            save_state.situation_kind,
        );

        // Always store fighter kind so that charges are handled properly
        save_state.fighter_kind = app::utility::get_kind(module_accessor);
        save_state.charge = charge::get_charge(module_accessor, fighter_kind);
        // Perform fighter specific saving actions
        save_state.steve_state = steve::save_steve_state(module_accessor);

        let zeros = Vector3f {
            x: 0.0,
            y: 0.0,
            z: 0.0,
        };

        EffectModule::req_on_joint(
            module_accessor,
            Hash40::new("sys_deku_flash"),
            Hash40::new("top"),
            &zeros,
            &zeros,
            0.25,
            &zeros,
            &zeros,
            true,
            *EFFECT_SUB_ATTRIBUTE_NO_JOINT_SCALE as u32
                | *EFFECT_SUB_ATTRIBUTE_FOLLOW as u32
                | *EFFECT_SUB_ATTRIBUTE_CONCLUDE_STATUS as u32,
            0,
            0,
        );

        // If all active fighters finished saving by now
        let all_saved = (0..4i32).all(|i| {
            !entry_is_active(i) || save_state_for_entry(i, selected_slot).state != Save
        });
        if all_saved {
            SAVES.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            if arena {
                // The session's own slots: kept in memory for this Arena session, never written to the file.
                ARENA_SAVED.fetch_or(1 << selected_slot, std::sync::atomic::Ordering::Relaxed);
            } else {
                std::thread::spawn(move || save_to_file());
            }
        }
    }
}

/// The status a load puts a fighter in. Offline it has just respawned, so a request is enough; in Arena practice a load
/// never KOs it (TAIGA-1-US-181), and a fighter in hitstun or a grab refuses a request, so the status is forced.
unsafe fn request_status(arena: bool, module_accessor: &mut app::BattleObjectModuleAccessor, kind: i32, _: bool) {
    if arena {
        StatusModule::change_status_force(module_accessor, kind, false);
    } else {
        StatusModule::change_status_request(module_accessor, kind, false);
    }
}

fn adjust_ledge_pos(pos: &mut Vector3f, fighter_kind: i32, situation_kind: i32) {
    // Adjusts save states for fighters who have grabbed the ledge
    if situation_kind != SITUATION_KIND_CLIFF {
        return;
    }

    let fighter_needs_ledge_adjust_far = [
        *FIGHTER_KIND_DONKEY,
        *FIGHTER_KIND_DEDEDE,
        *FIGHTER_KIND_KROOL,
    ]
    .contains(&fighter_kind);

    let fighter_needs_ledge_adjust_medium = [
        *FIGHTER_KIND_SAMUS,
        *FIGHTER_KIND_SAMUSD,
        *FIGHTER_KIND_MEWTWO,
        *FIGHTER_KIND_DOLLY,
    ]
    .contains(&fighter_kind);

    let fighter_needs_ledge_adjust_slight = [
        *FIGHTER_KIND_KOOPA,
        *FIGHTER_KIND_ELIGHT,
        *FIGHTER_KIND_SNAKE,
    ]
    .contains(&fighter_kind);

    if fighter_needs_ledge_adjust_far {
        pos.y += 6.0;
    } else if fighter_needs_ledge_adjust_medium {
        pos.y += 4.0;
    }
    if fighter_needs_ledge_adjust_slight {
        pos.y += 2.0;
    }
}
