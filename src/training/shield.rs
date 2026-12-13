use smash::app;
use smash::app::lua_bind::*;
use smash::app::sv_system;
use smash::hash40;
use smash::lib::lua_const::*;
use smash::lib::L2CValue;
use smash::lua2cpp::L2CFighterCommon;

use core::sync::atomic::{AtomicBool, AtomicU32, Ordering};

use crate::common::consts::*;
use crate::common::*;
use crate::training::{frame_counter, input_record, mash, save_states};

use training_mod_sync::*;

const NUM_ENTRIES: usize = 4;
fn eidx() -> usize {
    (CURRENT_CPU_ENTRY_ID.load(core::sync::atomic::Ordering::Relaxed) as usize).min(NUM_ENTRIES - 1)
}

// TODO!() We only reset this on save state load or LRA reset
// How many hits to hold shield until picking an Out Of Shield option
static MULTI_HIT_OFFSET: [AtomicU32; NUM_ENTRIES] = [
    AtomicU32::new(0), AtomicU32::new(0),
    AtomicU32::new(0), AtomicU32::new(0),
];

// The current set delay
static SHIELD_DELAY: [AtomicU32; NUM_ENTRIES] = [
    AtomicU32::new(0), AtomicU32::new(0),
    AtomicU32::new(0), AtomicU32::new(0),
];

// Used to only decrease once per shieldstun change
static WAS_IN_SHIELDSTUN: [AtomicBool; NUM_ENTRIES] = [
    AtomicBool::new(false), AtomicBool::new(false),
    AtomicBool::new(false), AtomicBool::new(false),
];
static ARENA_SHIELD_CHECKED: [AtomicBool; 2] = [AtomicBool::new(false), AtomicBool::new(false)];
// Every 30th agreed sim frame, the guard-button decision per Arena CPU (op 125), for Mash Shield + Always (#100).
static ARENA_SHIELD_SAMPLED: [AtomicU32; 2] = [AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX)];
// Targeted hardware audit: capture the exact frame the native out-of-shield
// continuation observes the GuardDamage -> GuardOff transition. This avoids
// relying on the CPU probe's 10-frame fighter samples for short shieldstun.
static ARENA_SHIELDSTUN_LOGGED: [AtomicU32; 2] = [
    AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX),
];

pub fn begin_arena() {
    for checked in &ARENA_SHIELD_CHECKED { checked.store(false, Ordering::Relaxed); }
}

// For how many frames should the shield hold be overwritten
static SUSPEND_SHIELD: [AtomicBool; NUM_ENTRIES] = [
    AtomicBool::new(false), AtomicBool::new(false),
    AtomicBool::new(false), AtomicBool::new(false),
];

// Toggle for shield decay
static SHIELD_DECAY: [AtomicBool; NUM_ENTRIES] = [
    AtomicBool::new(false), AtomicBool::new(false),
    AtomicBool::new(false), AtomicBool::new(false),
];

/// This is the cached shield damage multiplier.
/// Vanilla is 1.19, but mods can change this.
static CACHED_SHIELD_DAMAGE_MUL: RwLock<Option<f32>> = RwLock::new(None);

static REACTION_COUNTER_INDICES: LazyLock<[usize; NUM_ENTRIES]> = LazyLock::new(|| [
    frame_counter::register_counter(frame_counter::FrameCounterType::InGame),
    frame_counter::register_counter(frame_counter::FrameCounterType::InGame),
    frame_counter::register_counter(frame_counter::FrameCounterType::InGame),
    frame_counter::register_counter(frame_counter::FrameCounterType::InGame),
]);

fn set_shield_decay(value: bool) {
    SHIELD_DECAY[eidx()].store(value, Ordering::Relaxed);
}

fn should_pause_shield_decay() -> bool {
    !SHIELD_DECAY[eidx()].load(Ordering::Relaxed)
}

fn reset_oos_offset() {
    /*
     * Need to offset by 1, since we decrease as soon as shield gets hit
     * but only check later if we can OOS
     */
    MULTI_HIT_OFFSET[eidx()].store(
        current_profile_with(|p| p.oos_offset).get_random().into_delay() + 1,
        Ordering::Relaxed,
    );
}

fn handle_oos_offset(module_accessor: &mut app::BattleObjectModuleAccessor) {
    let ei = eidx();
    // Check if we are currently in shield stun
    if !is_in_shieldstun(module_accessor) {
        WAS_IN_SHIELDSTUN[ei].store(false, Ordering::Relaxed);
        return;
    }

    // Make sure we just freshly entered shield stun
    if WAS_IN_SHIELDSTUN[ei].load(Ordering::Relaxed) {
        return;
    }

    // Roll shield delay
    SHIELD_DELAY[ei].store(
        current_profile_with(|p| p.reaction_time).get_random().into_delay(),
        Ordering::Relaxed,
    );

    // Decrease offset once if needed
    let prev = MULTI_HIT_OFFSET[ei].load(Ordering::Relaxed);
    MULTI_HIT_OFFSET[ei].store(prev.saturating_sub(1), Ordering::Relaxed);

    // Mark that we were in shield stun, so we don't decrease again
    WAS_IN_SHIELDSTUN[ei].store(true, Ordering::Relaxed);
}

pub fn allow_oos() -> bool {
    // Delay OOS until offset hits 0
    MULTI_HIT_OFFSET[eidx()].load(Ordering::Relaxed) == 0
}

pub fn get_command_flag_cat(module_accessor: &mut app::BattleObjectModuleAccessor) {
    if !is_operation_cpu(module_accessor) && !arena_cpu(module_accessor) {
        return;
    }

    // Reset oos offset when standing
    if is_idle(module_accessor) || is_in_hitstun(module_accessor) {
        reset_oos_offset();
    }

    // Track shieldstun transitions for OOS timing (once per CPU per frame).
    if current_profile_with(|p| p.shield_state) != Shield::NONE {
        handle_oos_offset(module_accessor);
    }

    // Reset when not shielding
    unsafe {
        let status_kind = StatusModule::status_kind(module_accessor);
        if status_kind != FIGHTER_STATUS_KIND_GUARD {
            set_shield_decay(false);
        }
    }
}

pub fn arena_cpu(module_accessor:&mut app::BattleObjectModuleAccessor)->bool {
    if !crate::arena_probe::arena_active() || crate::arena_probe::training_active() { return false; }
    let entry=unsafe{WorkModule::get_int(module_accessor,*FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID)};
    (2..4).contains(&entry)
}

/// Once per agreed sim frame per Arena CPU (arena_menu::commands): the offline per-frame shield bookkeeping (OOS Offset,
/// Reaction Time, the decay flag), and Infinite (#100, TAIGA-1-US-216). Offline Infinite sets the game's shield damage
/// multiplier to 0, which is global and would also cover the players' shields online; here the CPU's own shield is
/// refilled to its maximum every frame instead, so it never shrinks or breaks from decay or hits.
pub unsafe fn arena_tick(module_accessor:&mut app::BattleObjectModuleAccessor) {
    if !arena_cpu(module_accessor) { return; }
    get_command_flag_cat(module_accessor);
    if current_profile_with(|p| p.shield_state) == Shield::INFINITE {
        let max = WorkModule::get_float(module_accessor, *FIGHTER_INSTANCE_WORK_ID_FLOAT_GUARD_SHIELD_MAX);
        let now = WorkModule::get_float(module_accessor, *FIGHTER_INSTANCE_WORK_ID_FLOAT_GUARD_SHIELD);
        if max > 0.0 && now < max {
            WorkModule::set_float(module_accessor, max, *FIGHTER_INSTANCE_WORK_ID_FLOAT_GUARD_SHIELD);
        }
        let entry = WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
        let sim = crate::arena_probe::sim();
        if sim % 30 == 0 {
            crate::arena_probe::record(124, entry as u32, [sim as u64, now.to_bits() as u64, max.to_bits() as u64,
                StatusModule::status_kind(module_accessor) as u64, 0, 0, 0, 0]);
        }
    }
}

/// Called from dtm_handle_get_param_float ONLY for param_type == hash40("common").
/// The caller already gates on is_training_mode() and param_type, so this
/// only needs to check the shield-specific conditions.
pub unsafe fn get_param_float(
    module_accessor: &mut app::BattleObjectModuleAccessor,
    param_type: u64,
    param_hash: u64,
) -> Option<f32> {
    // Arena practice CPUs too (#100, TAIGA-1-US-216): Infinite and Constant stop shield decay per CPU, as offline.
    let cpu = if arena_cpu(module_accessor) { true } else { is_operation_cpu(module_accessor) };
    if !cpu || input_record::is_playback_for_fighter(module_accessor) {
        return None;
    }

    crate::training::set_current_entry_id(module_accessor);
    handle_shield_decay(param_type, param_hash)
}

// Shield Decay//Recovery
fn handle_shield_decay(param_type: u64, param_hash: u64) -> Option<f32> {
    let menu_state = current_profile_with(|p| p.shield_state);

    if menu_state != Shield::INFINITE
        && menu_state != Shield::CONSTANT
        && !should_pause_shield_decay()
    {
        return None;
    }

    if param_type != hash40("common") {
        return None;
    }

    if param_hash == hash40("shield_dec1") {
        return Some(0.0);
    }

    if param_hash == hash40("shield_recovery1") {
        return Some(999.0);
    }

    None
}

/// sets/resets the shield_damage_mul within
/// the game's internal structure.
///
/// `common_params` is effectively a mutable reference
/// to the game's own internal data structure for params.
pub unsafe fn param_installer() {
    if crate::training::COMMON_PARAMS as usize != 0 {
        let common_params = &mut *crate::training::COMMON_PARAMS;
        let mut cached_shield_damage_mul_lock = lock_write(&CACHED_SHIELD_DAMAGE_MUL);
        // cache the original shield damage multiplier once
        if (*cached_shield_damage_mul_lock).is_none() {
            *cached_shield_damage_mul_lock = Some(common_params.shield_damage_mul);
        }

        if is_training_mode() && (current_profile_with(|p| p.shield_state) == Shield::INFINITE) {
            // if you are in training mode and have infinite shield enabled,
            // set the game's shield_damage_mul to 0.0
            common_params.shield_damage_mul = 0.0;
        } else {
            // reset the game's shield_damage_mul back to what
            // it originally was at game boot.
            common_params.shield_damage_mul = (*cached_shield_damage_mul_lock).expect(
                "Something went wrong with the cached_shield_damage_mul in param_installer",
            );
        }
    }
}

pub unsafe fn should_hold_shield(module_accessor: &mut app::BattleObjectModuleAccessor) -> bool {
    let shield_state = current_profile_with(|p| p.shield_state);
    !input_record::is_playback_for_fighter(module_accessor)
        && !input_record::is_standby_for_fighter(module_accessor)
        && !save_states::is_loading()
        && !was_airborne(module_accessor)
        && (mash::request_shield(module_accessor)
            || [Shield::HOLD, Shield::INFINITE, Shield::CONSTANT].contains(&shield_state))
}

#[skyline::hook(replace = smash::lua2cpp::L2CFighterCommon_sub_guard_cont)]
pub unsafe fn dtm_handle_sub_guard_cont(fighter: &mut L2CFighterCommon) -> L2CValue {
    let ori = original!()(fighter);

    if !is_training_mode() && !arena_cpu(sv_system::battle_object_module_accessor(fighter.lua_state_agent)) {
        return ori;
    }

    mod_handle_sub_guard_cont(fighter);
    ori
}

unsafe fn mod_handle_sub_guard_cont(fighter: &mut L2CFighterCommon) {
    let module_accessor = sv_system::battle_object_module_accessor(fighter.lua_state_agent);
    crate::training::set_current_entry_id(module_accessor);
    if !is_operation_cpu(module_accessor) && !arena_cpu(module_accessor) {
        return;
    }

    let shieldstun = was_in_shieldstun(module_accessor);
    if arena_cpu(module_accessor) && shieldstun {
        let entry = WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
        let sim = crate::arena_probe::sim();
        if (2..4).contains(&entry)
            && ARENA_SHIELDSTUN_LOGGED[(entry - 2) as usize].swap(sim, Ordering::Relaxed) != sim
        {
            crate::arena_probe::record(118, entry as u32, [
                sim as u64,
                StatusModule::status_kind(module_accessor) as u64,
                StatusModule::prev_status_kind(module_accessor, 0) as u64,
                0, 0, 0, 0, 0,
            ]);
        }
    }
    if !shieldstun {
        return;
    }

    // Enable shield decay
    if current_profile_with(|p| p.shield_state) == Shield::HOLD {
        set_shield_decay(true);
    }

    // Check for OOS delay
    if !allow_oos() {
        return;
    }

    if !is_shielding(module_accessor) {
        let ei = eidx();
        frame_counter::full_reset(REACTION_COUNTER_INDICES[ei]);
        return;
    }

    let ei = eidx();
    if frame_counter::should_delay(SHIELD_DELAY[ei].load(Ordering::Relaxed), REACTION_COUNTER_INDICES[ei]) {
        return;
    }

    if is_in_parry(module_accessor) {
        return;
    }

    let prof = current_profile();
    if prof.mash_triggers.contains(&MashTrigger::SHIELDSTUN) {
        if prof.shieldstun_override == Action::empty() {
            mash::external_buffer_menu_mash(prof.mash_state.get_random())
        } else {
            mash::external_buffer_menu_mash(prof.shieldstun_override.get_random())
        }
    }

    let action = mash::get_current_buffer_ext();

    if handle_escape_option(fighter, module_accessor) {
        return;
    }

    if needs_oos_handling_drop_shield() {
        return;
    }

    // Set shield suspension
    suspend_shield(action);
}

/**
 * This is needed to have the CPU put up shield
 */
pub unsafe fn check_button_on(
    module_accessor: &mut app::BattleObjectModuleAccessor,
    button: i32,
) -> Option<bool> {
    if should_return_none_in_check_button(module_accessor, button) {
        return None;
    }
    Some(true)
}

/**
 * This is needed to prevent dropping shield immediately
 */
pub unsafe fn check_button_off(
    module_accessor: &mut app::BattleObjectModuleAccessor,
    button: i32,
) -> Option<bool> {
    if should_return_none_in_check_button(module_accessor, button)
        || needs_oos_handling_drop_shield()
    {
        return None;
    }
    Some(false)
}

/**
 * Roll/Dodge doesn't work oos the normal way
 */
unsafe fn handle_escape_option(
    fighter: &mut L2CFighterCommon,
    module_accessor: &mut app::BattleObjectModuleAccessor,
) -> bool {
    if !WorkModule::is_enable_transition_term(
        module_accessor,
        *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_ESCAPE,
    ) {
        return false;
    }

    match mash::get_current_buffer_ext() {
        Action::SPOT_DODGE => {
            fighter
                .fighter_base
                .change_status(FIGHTER_STATUS_KIND_ESCAPE.as_lua_int(), LUA_TRUE);
            true
        }
        Action::ROLL_F => {
            fighter
                .fighter_base
                .change_status(FIGHTER_STATUS_KIND_ESCAPE_F.as_lua_int(), LUA_TRUE);
            true
        }
        Action::ROLL_B => {
            fighter
                .fighter_base
                .change_status(FIGHTER_STATUS_KIND_ESCAPE_B.as_lua_int(), LUA_TRUE);
            true
        }
        _ => false,
    }
}

/**
 * Needed to allow these attacks to work OOS
 */
fn needs_oos_handling_drop_shield() -> bool {
    let action = mash::get_current_buffer_ext();

    if action == Action::JUMP {
        return true;
    }

    if is_aerial(action) {
        return true;
    }

    if action == Action::UP_B {
        return true;
    }

    if action == Action::U_SMASH {
        return true;
    }
    // Make sure we only flicker shield when Airdodge and Shield mash options are selected
    if action == Action::AIR_DODGE {
        let shield_state = current_profile_with(|p| p.shield_state);
        // If we're supposed to be holding shield, let airdodge make us drop shield
        if [Shield::HOLD, Shield::INFINITE, Shield::CONSTANT].contains(&shield_state) {
            suspend_shield(Action::AIR_DODGE);
        }
        return true;
    }

    // Make sure we only flicker shield when Airdodge and Shield mash options are selected
    if action == Action::AIR_DODGE {
        let shield_state = current_profile_with(|p| p.shield_state);
        // If we're supposed to be holding shield, let airdodge make us drop shield
        if [Shield::HOLD, Shield::INFINITE, Shield::CONSTANT].contains(&shield_state) {
            suspend_shield(Action::AIR_DODGE);
        }
        return true;
    }

    if action == Action::SHIELD {
        let shield_state = current_profile_with(|p| p.shield_state);
        // Don't drop shield on shield hit if we're supposed to be holding shield
        if [Shield::HOLD, Shield::INFINITE, Shield::CONSTANT].contains(&shield_state) {
            return false;
        }
        return true;
    }
    false
}

pub fn is_aerial(action: Action) -> bool {
    matches!(
        action,
        Action::NAIR | Action::FAIR | Action::BAIR | Action::UAIR | Action::DAIR
    )
}

// Needed for shield drop options
pub fn suspend_shield(action: Action) {
    SUSPEND_SHIELD[eidx()].store(need_suspend_shield(action), Ordering::Relaxed);
}

fn need_suspend_shield(action: Action) -> bool {
    if action == Action::empty() {
        return false;
    }

    match action {
        Action::U_SMASH => false,
        Action::GRAB => false,
        Action::SHIELD => false,
        _ => {
            // Force shield drop
            true
        }
    }
}

/**
 * Needed for these options to work OOS
 */
fn shield_is_suspended() -> bool {
    SUSPEND_SHIELD[eidx()].load(Ordering::Relaxed)
}

/**
 * AKA should the cpu hold the shield button
 */
unsafe fn should_return_none_in_check_button(
    module_accessor: &mut app::BattleObjectModuleAccessor,
    button: i32,
) -> bool {
    let arena = arena_cpu(module_accessor);
    if !is_operation_cpu(module_accessor) && !arena {
        return true;
    }

    if ![*CONTROL_PAD_BUTTON_GUARD_HOLD, *CONTROL_PAD_BUTTON_GUARD].contains(&button) {
        return true;
    }

    let hold = should_hold_shield(module_accessor);
    if arena {
        let entry = WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
        if (2..4).contains(&entry) && !ARENA_SHIELD_CHECKED[(entry - 2) as usize].swap(true, Ordering::Relaxed) {
            crate::arena_probe::record(114, entry as u32, [button as u64, hold as u64,
                (current_profile().shield_state == Shield::HOLD) as u64,
                StatusModule::status_kind(module_accessor) as u64, 0, 0, 0, 0]);
        }
        let sim = crate::arena_probe::sim();
        if (2..4).contains(&entry) && sim % 30 == 0
            && ARENA_SHIELD_SAMPLED[(entry - 2) as usize].swap(sim, Ordering::Relaxed) != sim
        {
            crate::arena_probe::record(125, entry as u32, [sim as u64, button as u64, hold as u64,
                mash::request_shield(module_accessor) as u64, current_profile_with(|p| [Shield::INFINITE, Shield::HOLD, Shield::CONSTANT].iter().position(|x| *x == p.shield_state).map_or(0, |i| i + 1)) as u64,
                was_airborne(module_accessor) as u64, shield_is_suspended() as u64,
                StatusModule::status_kind(module_accessor) as u64]);
        }
    }
    if !hold {
        return true;
    }

    if shield_is_suspended() {
        return true;
    }

    false
}

fn was_in_shieldstun(module_accessor: &mut app::BattleObjectModuleAccessor) -> bool {
    unsafe {
        StatusModule::prev_status_kind(module_accessor, 0) == FIGHTER_STATUS_KIND_GUARD_DAMAGE
    }
}
