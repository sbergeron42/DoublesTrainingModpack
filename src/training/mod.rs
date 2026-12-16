use std::ptr::addr_of_mut;

use crate::common::button_config;
use crate::common::consts::{BuffOption, FighterId, MENU, CURRENT_CPU_ENTRY_ID, current_profile_with, refresh_current_profile};
use crate::common::offsets::*;
use crate::common::{
    dev_config, is_fighter, is_operation_cpu, is_training_mode, menu, refresh_is_training_mode,
    refresh_is_operation_cpu, try_get_module_accessor, PauseMenu,
    FIGHTER_MANAGER_ADDR, ITEM_MANAGER_ADDR, STAGE_MANAGER_ADDR, TRAINING_MENU_ADDR,
};
use crate::hitbox_visualizer;
use crate::input::*;
use crate::logging::*;
use crate::training::character_specific::{items, kirby, pikmin, ptrainer};
use skyline::hooks::{getRegionAddress, InlineCtx, Region};
use skyline::nn::ro::LookupSymbol;
use smash::app::{
    enSEType, lua_bind::*, utility, BattleObjectModuleAccessor, FighterSpecializer_Jack,
};
use smash::lib::lua_const::*;
use smash::params::*;
use smash::phx::{Hash40, Vector3f};
use training_mod_sync::*;

pub mod buff;
pub mod charge;
pub mod clatter;
pub mod doubles;
pub mod combo;
pub mod crouch;
pub mod directional_influence;
pub mod frame_counter;
#[cfg(feature = "jostle_probe")]
pub mod jostle_probe;
pub mod ledge;
pub mod partner;
pub mod sdi;
pub mod shield;
pub mod shared_menu;
pub mod tech;
pub mod throw;
pub mod ui;

mod air_dodge_direction;
mod attack_angle;
pub mod character_specific;
mod fast_fall;
mod full_hop;
pub mod input_delay;
mod input_record;
mod mash;
pub(crate) mod arena;
pub(crate) mod arena_lobby;
mod arena_lobby_layout;
pub(crate) mod arena_panel;
pub(crate) mod dlc_owned;
pub(crate) mod arena_pause;
pub(crate) mod arena_session;
pub(crate) mod arena_wire;
mod arena_rows;
pub(crate) mod arena_menu;
mod arena_ui;
mod reset;
pub mod save_states;
mod shield_tilt;

#[cfg(debug_assertions)]
mod debug;

#[skyline::hook(replace = WorkModule::get_param_float)]
pub unsafe fn dtm_handle_get_param_float(
    module_accessor: &mut BattleObjectModuleAccessor,
    param_type: u64,
    param_hash: u64,
) -> f32 {
    let ori = original!()(module_accessor, param_type, param_hash);

    // This hook fires hundreds of times per frame per fighter (physics params).
    // Gate on training mode (atomic load) and param_type (u64 compare) first —
    // shield logic only cares about hash40("common") params, which is ~5% of calls.
    if param_type != smash::hash40("common") || (!is_training_mode() && !shield::arena_cpu(module_accessor)) {
        return ori;
    }

    shield::get_param_float(module_accessor, param_type, param_hash).unwrap_or(ori)
}

#[skyline::hook(replace = WorkModule::get_param_int)]
pub unsafe fn dtm_handle_get_param_int(
    module_accessor: &mut BattleObjectModuleAccessor,
    param_type: u64,
    param_hash: u64,
) -> i32 {
    let ori = original!()(module_accessor, param_type, param_hash);

    if !is_training_mode() && !save_states::arena_loading() {
        return ori;
    }

    save_states::get_param_int(module_accessor, param_type, param_hash).unwrap_or(ori)
}

#[skyline::hook(replace = ControlModule::get_attack_air_kind)]
pub unsafe fn dtm_handle_get_attack_air_kind(module_accessor: &mut BattleObjectModuleAccessor) -> i32 {
    let ori = original!()(module_accessor);
    if crate::arena_probe::arena_active() && !crate::arena_probe::training_active() {
        return arena_menu::aerial_kind(module_accessor, ori);
    }
    if !is_training_mode() {
        return ori;
    }

    set_current_entry_id(module_accessor);
    if let Some(kind) = partner::attack_air_kind(module_accessor) {
        return kind;
    }
    if input_record::is_playback_for_fighter(module_accessor) {
        return ori;
    }
    mash::get_attack_air_kind(module_accessor).unwrap_or(ori)
}

#[skyline::hook(replace = ControlModule::get_command_flag_cat)]
pub unsafe fn dtm_handle_get_command_flag_cat(
    module_accessor: &mut BattleObjectModuleAccessor,
    category: i32,
) -> i32 {
    let mut flag = original!()(module_accessor, category);

    // Refresh cached is_training_mode once per fighter per frame (cat1 only).
    // This single FFI call replaces hundreds of downstream FFI calls.
    if category == FIGHTER_PAD_COMMAND_CATEGORY1 {
        refresh_is_training_mode();
        #[cfg(feature = "jostle_probe")]
        jostle_probe::on_fighter(module_accessor);
        // this must be run even outside of training mode
        // because otherwise it won't reset the shield_damage_mul
        // back to "normal" once you leave training mode.
        shield::param_installer();
        doubles::hold_catchup_off_in_training();
    }

    if crate::arena_probe::arena_active() && !crate::arena_probe::training_active() {
        return arena::commands(module_accessor, category, flag);
    }
    if !is_training_mode() {
        return flag;
    }

    // Set entry ID BEFORE any per-CPU logic so eidx() returns the correct fighter
    set_current_entry_id(module_accessor);

    flag |= mash::get_command_flag_cat(module_accessor, category);
    flag |= throw::get_command_flag_throw_direction(module_accessor);

    once_per_frame_per_fighter(module_accessor, category);

    flag
}

/// Sets CURRENT_CPU_ENTRY_ID from a module_accessor so eidx() returns the correct fighter.
/// Must be called at the top of every hook that uses per-entry state.
pub unsafe fn set_current_entry_id(module_accessor: &mut BattleObjectModuleAccessor) {
    #[cfg(feature = "partner_test")]
    crate::training::partner::test_script::fresh_rng_if_due();
    let entry_id = WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    CURRENT_CPU_ENTRY_ID.store(entry_id, core::sync::atomic::Ordering::Relaxed);
}

fn once_per_frame_per_fighter(module_accessor: &mut BattleObjectModuleAccessor, category: i32) {
    if category != FIGHTER_PAD_COMMAND_CATEGORY1 {
        return;
    }

    unsafe {
        doubles::track_boma_address(module_accessor);
        frame_counter::tick_ingame();
        partner::on_fighter_hook(module_accessor);
        #[cfg(feature = "partner_test")]
        partner::test_script::on_fighter_hook(module_accessor);

        let entry_id = WorkModule::get_int(
            module_accessor,
            *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID,
        );
        CURRENT_CPU_ENTRY_ID.store(entry_id, core::sync::atomic::Ordering::Relaxed);

        // Cache is_operation_cpu for this fighter — one real computation per fighter per frame,
        // all subsequent reads from any hook are a single atomic load.
        refresh_is_operation_cpu(module_accessor);

        // Cache the profile for this entry — one MENU+PROFILES read per fighter per frame,
        // all subsequent current_profile() calls read from a small per-entry cache.
        refresh_current_profile(entry_id);

        if doubles::is_team_mode() {
            if entry_id == 0 {
                doubles::sync_team_battle_flag();
                doubles::apply_kb_mode();
            }
            doubles::set_cpu_hit_team(module_accessor);
            // One CPU chosen with L/R on No. of Players (TAIGA-1-US-196): a parked CPU does nothing else.
            if doubles::solo_park_tick(module_accessor, entry_id) {
                return;
            }
        }

        if doubles::is_team_mode() && menu::menu_condition() {
            menu::spawn_menu(button_config::open_menu_requester());
        }

        if is_operation_cpu(module_accessor) {
            WorkModule::set_flag(
                module_accessor,
                !(current_profile_with(|p| p.stale_dodges).as_bool()),
                *FIGHTER_INSTANCE_WORK_ID_FLAG_DISABLE_ESCAPE_PENALTY,
            );
            input_record::handle_recording();
            tech::hide_tech();
        }

        combo::once_per_frame(module_accessor);
        hitbox_visualizer::get_command_flag_cat(module_accessor);
        save_states::save_states(module_accessor);
        tech::get_command_flag_cat(module_accessor);
        clatter::handle_clatter(module_accessor);
    }

    fast_fall::get_command_flag_cat(module_accessor);
    ledge::get_command_flag_cat(module_accessor);
    shield::get_command_flag_cat(module_accessor);
    directional_influence::get_command_flag_cat(module_accessor);
    reset::check_reset(module_accessor);
}

/**
 * This is called to get the stick position when
 * shielding (shield tilt)
 * 1 is fully right, -1 is fully left
 */
#[skyline::hook(replace = ControlModule::get_stick_x_no_clamp)]
pub unsafe fn dtm_get_stick_x_no_clamp(module_accessor: &mut BattleObjectModuleAccessor) -> f32 {
    let ori = original!()(module_accessor);
    if !is_training_mode() {
        // Arena practice (TAIGA-1-US-223): P3 and P4's shield tilt.
        if let Some(entry) = arena_menu::arena_enter(module_accessor) {
            let v = shield_tilt::mod_get_stick_x(module_accessor);
            arena_rows::override_value(entry, 2, v.map(|v| v.to_bits() as u64));
            return v.unwrap_or(ori);
        }
        return ori;
    }

    shield_tilt::mod_get_stick_x(module_accessor).unwrap_or(ori)
}

/**
 * This is called to get the stick position when
 * shielding (shield tilt)
 * 1 is fully up, -1 is fully down
 */
#[skyline::hook(replace = ControlModule::get_stick_y_no_clamp)]
pub unsafe fn dtm_get_stick_y_no_clamp(module_accessor: &mut BattleObjectModuleAccessor) -> f32 {
    let ori = original!()(module_accessor);
    if !is_training_mode() {
        // Arena practice (TAIGA-1-US-223): P3 and P4's shield tilt.
        if let Some(entry) = arena_menu::arena_enter(module_accessor) {
            let v = shield_tilt::mod_get_stick_y(module_accessor);
            arena_rows::override_value(entry, 3, v.map(|v| v.to_bits() as u64));
            return v.unwrap_or(ori);
        }
        return ori;
    }

    shield_tilt::mod_get_stick_y(module_accessor).unwrap_or(ori)
}

/**
 * Called when:
 * Walking in the facing direction
 * Air Dodging
 */
#[skyline::hook(replace = ControlModule::get_stick_x)]
pub unsafe fn dtm_get_stick_x(module_accessor: &mut BattleObjectModuleAccessor) -> f32 {
    let ori = original!()(module_accessor);
    if !is_training_mode() {
        // Arena practice (TAIGA-1-US-223): P3 and P4's air dodge direction.
        if let Some(entry) = arena_menu::arena_enter(module_accessor) {
            let v = air_dodge_direction::mod_get_stick_x(module_accessor);
            arena_rows::override_value(entry, 0, v.map(|v| v.to_bits() as u64));
            return v.unwrap_or(ori);
        }
        return ori;
    }

    set_current_entry_id(module_accessor);
    air_dodge_direction::mod_get_stick_x(module_accessor).unwrap_or(ori)
}

/**
 * Called when:
 * angled ftilt/fsmash
 */
#[skyline::hook(replace = ControlModule::get_stick_dir)]
pub unsafe fn dtm_get_stick_dir(module_accessor: &mut BattleObjectModuleAccessor) -> f32 {
    let ori = original!()(module_accessor);
    // Arena practice (TAIGA-1-US-223): P3 and P4's attack angle.
    let arena = if is_training_mode() { None } else { arena_menu::arena_enter(module_accessor) };
    if !is_training_mode() && arena.is_none() {
        return ori;
    }

    let situation_kind = StatusModule::situation_kind(module_accessor);
    if situation_kind == *SITUATION_KIND_CLIFF {
        return ori;
    }
    if let Some(entry) = arena {
        let v = attack_angle::mod_get_stick_dir(module_accessor);
        arena_rows::override_value(entry, 4, v.map(|v| v.to_bits() as u64));
        return v.unwrap_or(ori);
    }

    if input_record::is_playback_for_fighter(module_accessor) {
        return ori;
    }

    set_current_entry_id(module_accessor);
    attack_angle::mod_get_stick_dir(module_accessor).unwrap_or(ori)
}

/**
 * Called when:
 * Directional airdodge
 * Crouching
 */
#[skyline::hook(replace = ControlModule::get_stick_y)]
pub unsafe fn dtm_get_stick_y(module_accessor: &mut BattleObjectModuleAccessor) -> f32 {
    let ori = original!()(module_accessor);
    if !is_training_mode() {
        // Arena practice (TAIGA-1-US-223): P3 and P4's air dodge direction, then crouch.
        if let Some(entry) = arena_menu::arena_enter(module_accessor) {
            let v = air_dodge_direction::mod_get_stick_y(module_accessor)
                .or_else(|| crouch::mod_get_stick_y(module_accessor));
            arena_rows::override_value(entry, 1, v.map(|v| v.to_bits() as u64));
            return v.unwrap_or(ori);
        }
        return ori;
    }

    set_current_entry_id(module_accessor);
    air_dodge_direction::mod_get_stick_y(module_accessor)
        .unwrap_or_else(|| crouch::mod_get_stick_y(module_accessor).unwrap_or(ori))
}

#[skyline::hook(replace = ControlModule::check_button_on)]
pub unsafe fn dtm_handle_check_button_on(
    module_accessor: &mut BattleObjectModuleAccessor,
    button: i32,
) -> bool {
    let ori = original!()(module_accessor, button);
    if !is_training_mode() && !shield::arena_cpu(module_accessor) {
        return ori;
    }

    set_current_entry_id(module_accessor);
    let shield = shield::check_button_on(module_accessor, button);
    if !is_training_mode() {
        if shield.is_some() { return shield.unwrap_or(ori); }
        // Arena practice (TAIGA-1-US-223): P3 and P4's full hop (hold jump through jump squat).
        if let Some(entry) = arena_menu::arena_enter(module_accessor) {
            let v = full_hop::check_button_on(module_accessor, button);
            if v.is_some() { arena_rows::override_value(entry, 5, Some(StatusModule::status_kind(module_accessor) as u32 as u64)); }
            return v.unwrap_or(ori);
        }
        return ori;
    }
    shield.unwrap_or_else(|| full_hop::check_button_on(module_accessor, button).unwrap_or(ori))
}

#[skyline::hook(replace = ControlModule::check_button_off)]
pub unsafe fn dtm_handle_check_button_off(
    module_accessor: &mut BattleObjectModuleAccessor,
    button: i32,
) -> bool {
    let ori = original!()(module_accessor, button);
    if !is_training_mode() && !shield::arena_cpu(module_accessor) {
        return ori;
    }

    set_current_entry_id(module_accessor);
    let shield = shield::check_button_off(module_accessor, button);
    if !is_training_mode() {
        if shield.is_some() { return shield.unwrap_or(ori); }
        // Arena practice (TAIGA-1-US-223): P3 and P4's full hop (hold jump through jump squat).
        if let Some(entry) = arena_menu::arena_enter(module_accessor) {
            let v = full_hop::check_button_off(module_accessor, button);
            if v.is_some() { arena_rows::override_value(entry, 5, Some(StatusModule::status_kind(module_accessor) as u32 as u64)); }
            return v.unwrap_or(ori);
        }
        return ori;
    }
    shield.unwrap_or_else(|| full_hop::check_button_off(module_accessor, button).unwrap_or(ori))
}

#[skyline::hook(replace = MotionModule::change_motion)]
pub unsafe fn dtm_handle_change_motion(
    module_accessor: &mut BattleObjectModuleAccessor,
    motion_kind: u64,
    unk1: f32,
    unk2: f32,
    unk3: bool,
    unk4: f32,
    unk5: bool,
    unk6: bool,
) -> u64 {
    let mod_motion_kind = if is_training_mode() {
        set_current_entry_id(module_accessor);
        #[cfg(feature = "partner_test")]
        let motion_kind = partner::test_script::pinned_wait(module_accessor, motion_kind).unwrap_or(motion_kind);
        tech::change_motion(module_accessor, motion_kind).unwrap_or(motion_kind)
    } else if let Some(entry) = arena_menu::arena_enter(module_accessor) {
        // Arena practice (TAIGA-1-US-223): P3 and P4's tech and mistech roll direction.
        let changed = tech::change_motion(module_accessor, motion_kind);
        if let Some(m) = changed { arena_rows::override_value(entry, 6, Some(m)); }
        changed.unwrap_or(motion_kind)
    } else {
        motion_kind
    };

    let ori = original!()(
        module_accessor,
        mod_motion_kind,
        unk1,
        unk2,
        unk3,
        unk4,
        unk5,
        unk6,
    );
    // After we've changed motion, speed up if necessary
    if is_training_mode() || save_states::arena_loading() {
        ptrainer::change_motion(module_accessor, motion_kind);
    }
    ori
}

#[skyline::hook(replace = WorkModule::is_enable_transition_term)]
pub unsafe fn dtm_handle_is_enable_transition_term(
    module_accessor: &mut BattleObjectModuleAccessor,
    transition_term: i32,
) -> bool {
    let ori = original!()(module_accessor, transition_term);

    // Arena practice CPUs too (#100, TAIGA-1-US-216): Ledge Delay and Wait hold the CPU on the ledge, as offline.
    if !is_training_mode() && !ledge::arena_cpu(module_accessor) {
        return ori;
    }

    set_current_entry_id(module_accessor);
    match ledge::is_enable_transition_term(module_accessor, transition_term) {
        Some(r) => r,
        None => ori,
    }
}

extern "C" {
    #[link_name = "\u{1}_ZN3app15sv_fighter_util15set_dead_rumbleEP9lua_State"]
    pub fn set_dead_rumble(lua_state: u64) -> u64;
}

#[skyline::hook(replace = set_dead_rumble)]
pub unsafe fn dtm_handle_set_dead_rumble(lua_state: u64) -> u64 {
    if is_training_mode() || save_states::arena_loading() {
        return 0;
    }

    original!()(lua_state)
}

/// Suppress rumble for CPU entries so connected-but-unassigned controllers
/// don't vibrate when CPUs get hit.
#[skyline::hook(replace = ControlModule::set_rumble)]
pub unsafe fn handle_set_rumble(
    module_accessor: &mut BattleObjectModuleAccessor,
    hash: u64,
    idx: i32,
    flag: bool,
    kind: u32,
) {
    if is_training_mode() && doubles::is_team_mode() && is_fighter(module_accessor) {
        let entry_id =
            WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
        if entry_id > 0 && !doubles::is_human_entry(entry_id) {
            return;
        }
    }
    original!()(module_accessor, hash, idx, flag, kind)
}

/// Suppress hit rumble for CPU entries.
#[skyline::hook(replace = ControlModule::request_rumble_hit)]
pub unsafe fn handle_request_rumble_hit(
    module_accessor: &mut BattleObjectModuleAccessor,
) {
    if is_training_mode() && doubles::is_team_mode() && is_fighter(module_accessor) {
        let entry_id =
            WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
        if entry_id > 0 && !doubles::is_human_entry(entry_id) {
            return;
        }
    }
    original!()(module_accessor)
}

#[skyline::hook(replace = CameraModule::req_quake)]
pub unsafe fn dtm_handle_req_quake(
    module_accessor: &mut BattleObjectModuleAccessor,
    my_int: i32,
) -> u64 {
    if !is_training_mode() && !save_states::arena_loading() {
        return original!()(module_accessor, my_int);
    }
    if save_states::is_killing() {
        return original!()(module_accessor, *CAMERA_QUAKE_KIND_NONE);
    }
    original!()(module_accessor, my_int)
}

pub static mut COMMON_PARAMS: *mut CommonParams = std::ptr::null_mut();

fn params_main(params_info: &ParamsInfo<'_>) {
    if let Ok(common) = params_info.get::<CommonParams>() {
        unsafe {
            COMMON_PARAMS = common as *mut _;
        }
    }
}

// this function is used to add limit to Cloud's limit gauge. Hooking it here so we can call it in buff.rs
#[skyline::hook(offset = *OFFSET_CLOUD_ADD_LIMIT)]
pub unsafe fn dtm_handle_add_limit(
    add_limit: f32,
    module_accessor: &mut BattleObjectModuleAccessor,
    is_special_lw: u64,
) {
    original!()(add_limit, module_accessor, is_special_lw)
}

#[skyline::hook(replace = EffectModule::req_screen)] // hooked to prevent the screen from darkening when loading a save state with One-Winged Angel
pub unsafe fn dtm_handle_req_screen(
    module_accessor: &mut BattleObjectModuleAccessor,
    my_hash: Hash40,
    bool_1: bool,
    bool_2: bool,
    bool_3: bool,
) -> u64 {
    if !is_training_mode() && !save_states::arena_loading() {
        return original!()(module_accessor, my_hash, bool_1, bool_2, bool_3);
    }
    let new_hash = my_hash.hash;
    if new_hash == 72422354958 && buff::is_buffing(module_accessor) {
        // Wing bg hash
        let replace_hash = Hash40::new("bg");
        return original!()(module_accessor, replace_hash, bool_1, bool_2, bool_3);
    }
    original!()(module_accessor, my_hash, bool_1, bool_2, bool_3)
}

#[skyline::hook(replace = FighterSpecializer_Jack::check_doyle_summon_dispatch)] // returns status of summon dispatch if triggered, -1 as u64 otherwise
pub unsafe fn dtm_handle_check_doyle_summon_dispatch(
    module_accessor: &mut BattleObjectModuleAccessor,
    bool_1: bool,
    bool_2: bool,
) -> u64 {
    let ori = original!()(module_accessor, bool_1, bool_2);
    if !is_training_mode() && !save_states::arena_loading() {
        return ori;
    }
    if ori == *FIGHTER_JACK_STATUS_KIND_SUMMON as u64 && buff::is_buffing(module_accessor) {
        return 4294967295;
    }
    ori
}

#[skyline::hook(offset = *OFFSET_ADD_DAMAGE)]
pub unsafe fn dtm_handle_add_damage(
    damage_module: *mut u64, // DamageModule
    mut damage_to_add: f32,
    param_2: i32,
) -> u64 {
    if !is_training_mode() {
        return original!()(damage_module, damage_to_add, param_2);
    }
    let module_accessor =
        &mut **(damage_module.byte_add(0x8) as *mut *mut BattleObjectModuleAccessor);
    // Prevent Wii Fit Deep Breathing from Healing on Save State Load
    if utility::get_kind(module_accessor) == *FIGHTER_KIND_WIIFIT
        && buff::is_buffing(module_accessor)
    {
        damage_to_add = 0.0;
    }
    original!()(damage_module, damage_to_add, param_2)
}

// Control L+R+A Resets
// This function already checks for training mode, so we don't need to check for training mode here
#[skyline::hook(offset = *OFFSET_TRAINING_RESET_CHECK, inline)]
unsafe fn dtm_lra_handle(ctx: &mut InlineCtx) {
    if crate::arena_probe::arena_active() && crate::arena_probe::sim()%60==0 {
        crate::arena_probe::record(34,0,[0;8]);
    }
    if !(read_with(&MENU, |m| m.lra_reset).as_bool()) {
        ctx.registers[8].set_x(0);
    }
}

// Set Stale Moves to On
// One instruction after stale moves toggle register is set to 0
#[skyline::hook(offset = *OFFSET_STALE, inline)]
unsafe fn dtm_stale_handle(ctx: &mut InlineCtx) {
    TRAINING_MENU_ADDR = ctx.registers[22].x() as *mut PauseMenu;
    (*TRAINING_MENU_ADDR).stale_move_toggle = 1;
    crate::training::doubles::reset_cpu_behaviors();
    crate::hitbox_visualizer::reset_effect_sleep();
    // Default "No. of CPUs" in team mode to the CSS slots in use (P4 None = 2 CPUs, 3 fighters);
    // solo keeps the vanilla default (1 CPU).
    if crate::training::doubles::is_team_mode() {
        *((TRAINING_MENU_ADDR as *mut u8).add(0xb40) as *mut u32) =
            crate::training::doubles::team_mode_cpu_count();
    }
}

// Set Stale Moves to On in the menu text
// One instruction after menu text register is set to off
#[skyline::hook(offset = *OFFSET_STALE_MENU, inline)]
unsafe fn dtm_stale_menu_handle(ctx: &mut InlineCtx) {
    // Set the text pointer to where "mel_training_on" is located
    // 13.0.5: the string sits 0x1000 higher
    let on_text_ptr = (getRegionAddress(Region::Text) as u64) + by_version(0x42b315e, 0x42b415e) as u64;
    ctx.registers[1].set_x(on_text_ptr);
}

#[skyline::hook(replace = SoundModule::play_se)] // hooked to prevent death sfx from playing when loading save states
pub unsafe fn dtm_handle_se(
    module_accessor: &mut BattleObjectModuleAccessor,
    my_hash: Hash40,
    bool1: bool,
    bool2: bool,
    bool3: bool,
    bool4: bool,
    se_type: enSEType,
) -> u64 {
    if !is_training_mode() && !save_states::arena_loading() {
        return original!()(
            module_accessor,
            my_hash,
            bool1,
            bool2,
            bool3,
            bool4,
            se_type,
        );
    }
    // Make effects silent while we're killing fighters. Stops death explosion and fighter misfoot.
    if save_states::is_killing() {
        let silent_hash = Hash40::new("se_silent");
        return original!()(
            module_accessor,
            silent_hash,
            bool1,
            bool2,
            bool3,
            bool4,
            se_type,
        );
    }
    original!()(
        module_accessor,
        my_hash,
        bool1,
        bool2,
        bool3,
        bool4,
        se_type,
    )
}

#[repr(C)]
pub struct FighterSoundModule {
    vtable: u64,
    owner: *mut BattleObjectModuleAccessor,
}

// fighters don't use the symbol and go straight through their vtable to this function
#[skyline::hook(offset = *OFFSET_PLAY_SE)]
pub unsafe fn dtm_handle_fighter_play_se(
    sound_module: *mut FighterSoundModule, // pointer to fighter's SoundModule
    mut my_hash: Hash40,
    bool1: bool,
    bool2: bool,
    bool3: bool,
    bool4: bool,
    se_type: enSEType,
) -> u64 {
    if !is_training_mode() && !save_states::arena_loading() {
        return original!()(sound_module, my_hash, bool1, bool2, bool3, bool4, se_type);
    }
    // Supress Buff Sound Effects while buffing
    if buff::is_buffing_any() {
        my_hash = Hash40::new("se_silent");
    }
    // Supress Kirby Copy Ability SFX when loading Save State
    if my_hash.hash == 0x1453dd86e4 || my_hash.hash == 0x14bdd3e7c8 {
        let module_accessor = (*sound_module).owner;
        if StatusModule::status_kind(module_accessor) != FIGHTER_KIRBY_STATUS_KIND_SPECIAL_N_DRINK {
            my_hash = Hash40::new("se_silent");
        }
    }
    // Supress Sora Magic Switch SFX when loading Save State
    if my_hash.hash == 0x156fdf29ba {
        let module_accessor = (*sound_module).owner;
        // Kirby and Sora's Special N statuses are all here or higher
        if StatusModule::status_kind(module_accessor) < *FIGHTER_TRAIL_STATUS_KIND_SPECIAL_N1 {
            my_hash = Hash40::new("se_silent");
        }
    }
    my_hash = ptrainer::handle_pokemon_sound_effect(my_hash);
    original!()(sound_module, my_hash, bool1, bool2, bool3, bool4, se_type)
}

// hooked to prevent score gfx from playing when loading save states
#[skyline::hook(replace = EffectModule::req_follow)]
pub unsafe fn dtm_handle_effect_follow(
    module_accessor: &mut BattleObjectModuleAccessor,
    eff_hash: Hash40,
    joint_hash: Hash40,
    pos: *const Vector3f,
    rot: *const Vector3f,
    mut size: f32,
    arg5: bool,
    arg6: u32,
    arg7: i32,
    arg8: i32,
    arg9: i32,
    arg10: i32,
    arg11: bool,
    arg12: bool,
) -> u64 {
    if !is_training_mode() && !save_states::arena_loading() {
        return original!()(
            module_accessor,
            eff_hash,
            joint_hash,
            pos,
            rot,
            size,
            arg5,
            arg6,
            arg7,
            arg8,
            arg9,
            arg10,
            arg11,
            arg12,
        );
    }
    // Prevent the score GFX from playing on the CPU when loading save state during hitstop
    if eff_hash == Hash40::new("sys_score_aura") && save_states::is_loading() {
        size = 0.0
    }
    original!()(
        module_accessor,
        eff_hash,
        joint_hash,
        pos,
        rot,
        size,
        arg5,
        arg6,
        arg7,
        arg8,
        arg9,
        arg10,
        arg11,
        arg12,
    )
}

#[skyline::hook(replace = EffectModule::req_on_joint)] // hooked to prevent death gfx from playing when loading save states
pub unsafe fn dtm_handle_fighter_joint_effect(
    module_accessor: &mut BattleObjectModuleAccessor,
    eff_hash: Hash40,
    joint_hash: Hash40,
    pos: *const Vector3f,
    rot: *const Vector3f,
    mut size: f32,
    pos2: *const Vector3f, //unk, maybe displacement and not pos/rot
    rot2: *const Vector3f, //unk, ^
    arg5: bool,
    arg6: u32,
    arg7: i32,
    arg9: i32,
) -> u64 {
    if !is_training_mode() && !save_states::arena_loading() {
        return original!()(
            module_accessor,
            eff_hash,
            joint_hash,
            pos,
            rot,
            size,
            pos2,
            rot2,
            arg5,
            arg6,
            arg7,
            arg9,
        );
    }
    size = ptrainer::handle_pokemon_effect(module_accessor, eff_hash, size);
    original!()(
        module_accessor,
        eff_hash,
        joint_hash,
        pos,
        rot,
        size,
        pos2,
        rot2,
        arg5,
        arg6,
        arg7,
        arg9,
    )
}

// The only hook on this function: a second one can crash Smash at boot (see common::hook_stub).
#[skyline::hook(replace = EffectModule::req)] // hooked to prevent death gfx from playing when loading save states
pub unsafe fn dtm_handle_effect(
    module_accessor: &mut BattleObjectModuleAccessor,
    eff_hash: Hash40,
    pos: *const Vector3f,
    rot: *const Vector3f,
    mut size: f32,
    arg6: u32,
    arg7: i32,
    arg8: bool,
    arg9: i32,
) -> u64 {
    if !is_training_mode() && !save_states::arena_loading() {
        return original!()(
            module_accessor,
            eff_hash,
            pos,
            rot,
            size,
            arg6,
            arg7,
            arg8,
            arg9,
        );
    }
    size = ptrainer::handle_pokemon_effect(module_accessor, eff_hash, size);
    if save_states::is_loading() && !buff::is_buffing(module_accessor) {
        // Making the size 0 prevents these effects from being displayed. Fixes throw explosions, ICs squall, etc.
        return original!()(
            module_accessor,
            eff_hash,
            pos,
            rot,
            0.0,
            arg6,
            arg7,
            arg8,
            arg9,
        );
    }
    original!()(
        module_accessor,
        eff_hash,
        pos,
        rot,
        size,
        arg6,
        arg7,
        arg8,
        arg9,
    )
}

// can_futtobi_back, checks if stage allows for star KOs
#[skyline::hook(offset = *OFFSET_CAN_FUTTOBI_BACK)]
pub unsafe fn dtm_handle_star_ko(my_long_ptr: &mut u64) -> bool {
    let ori = original!()(my_long_ptr);
    if !is_training_mode() && !save_states::arena_loading() {
        ori
    } else {
        false
    }
}

// A function reused by many functions to update UI. Called to update at least Little Mac's meter.
#[skyline::hook(offset = *OFFSET_REUSED_UI)]
pub unsafe fn dtm_handle_reused_ui(
    fighter_data: *mut u32, // a pointer to length 4 data in the Fighter's FighterEntry in the FighterManager
    mut param_2: u32,       // In Little Mac's case, the meter value as an integer
) {
    if !is_training_mode() && !save_states::arena_loading() {
        return original!()(fighter_data, param_2);
    }

    if save_states::is_loading() {
        // If Little Mac is in the game and we're buffing him, set the meter to 100
        let has_littlemac = [FighterId::Player, FighterId::CPU, FighterId::CPU2, FighterId::CPU3]
            .iter()
            .filter_map(|id| try_get_module_accessor(*id))
            .any(|ma| utility::get_kind(&mut *ma) == *FIGHTER_KIND_LITTLEMAC);
        if has_littlemac && current_profile_with(|p| p.buff_state).contains(&BuffOption::KO) {
            param_2 = 100;
        }
    }

    original!()(fighter_data, param_2)
}

#[skyline::hook(replace = ArticleModule::get_int)]
pub unsafe fn dtm_handle_article_get_int(
    module_accessor: *mut BattleObjectModuleAccessor,
    generate_article: i32,
    address: i32,
) -> i32 {
    original!()(module_accessor, generate_article, address)
}

// Instruction run on the completion of the CPU Control function
// One instruction after the CPU Control function completes
// #[skyline::hook(offset = *OFFSET_OPCF, inline)]
// unsafe fn handle_once_per_cpu_frame(_ctx: &mut InlineCtx) {
//     input_record::handle_recording();
//     frame_counter::tick_ingame();
//     tech::hide_tech();
// }

#[skyline::hook(offset = *OFFSET_FIM)]
unsafe fn dtm_handle_final_input_mapping(
    mappings: *mut ControllerMapping,
    // Semantics TBD: assumed to be fighter-slot index (0=P1, 1=CPU1, 2=CPU2,
    // 3=CPU3).  Verify by enabling the debug log block below and checking the
    // output for each connected controller.
    player_idx: i32,
    out: *mut MappedInputs,
    controller_struct: &mut SomeControllerStruct,
    arg: bool,
) {
    // Order of hooks here REALLY matters. Tread lightly

    // --- DEBUG: uncomment to verify player_idx semantics at runtime ---
    // if is_training_mode() {
    //     info!("FIM: player_idx={}", player_idx);
    // }

    // For CPU controller slots (player_idx > 0), temporarily replace the
    // Go through the original mapping function
    original!()(mappings, player_idx, out, controller_struct, arg);

    // Track hardware npad for each player_idx. Runs even outside training
    // mode (including CSS) so the mapping is ready for clone_write.
    let npad = controller_struct.controller.npad_number;
    doubles::track_fim_npad(player_idx, npad);

    // Save Controller pointer for this npad (persists across CSS → training).
    // Controllers are NOT contiguous — we must save each one individually.
    let ctrl_addr = controller_struct.controller as *const _ as usize;
    doubles::save_controller_for_npad(npad, ctrl_addr);
    // Also save by player_idx so we can find non-P1 controllers even when
    // we don't know their exact npad (panel offset for npad is unreliable).
    doubles::save_controller_for_player_idx(player_idx, ctrl_addr);

    // Save ControllerMapping indexed by npad (hardware controller ID).
    // This ensures the profile follows the physical controller regardless of
    // which player_idx slot it occupies during CSS vs training.
    doubles::save_ctrl_mapping(npad, mappings.add(player_idx as usize));

    arena::observe_inputs(player_idx, controller_struct);
    arena::encode_mapping(player_idx, controller_struct, &mut *out);

    // Refresh training mode cache early — FIM fires before dtm_handle_get_command_flag_cat.
    if player_idx == 0 {
        refresh_is_training_mode();
    }

    if !is_training_mode() {
        return;
    }

    // Once per frame (player_idx 0 = P1, which always fires first): mark the new frame for the
    // in-game counters, and set up native FIM dispatch for human entries.
    if player_idx == 0 {
        frame_counter::start_frame();
        #[cfg(feature = "partner_test")]
        partner::test_script::on_input_frame(&*controller_struct.controller);

        if doubles::is_team_mode() {
            // Save input manager pointer and set up controller slots + mappings
            // so the FIM dispatch loop fires natively for human entries 2/3.
            // The dispatch loop processes entries sequentially, so writes here
            // (during iteration 0) are visible for iterations 2 and 3.
            let input_mgr = mappings as usize - 0x18;
            doubles::save_input_mgr_ptr(input_mgr);
            doubles::setup_native_fim_for_humans(input_mgr, mappings);
        }
        // Team Training: another human's + opens the vanilla menu for them, and their inputs drive it (TAIGA-1-US-17)
        shared_menu::before_p1_input(controller_struct.controller);
    }

    // Check if we should apply hot reload configs
    // Non-mutable pull
    dev_config::handle_final_input_mapping(player_idx, controller_struct);

    // Grab menu inputs from player
    // MUTATES controller state to kill inputs when in or closing menu
    menu::handle_final_input_mapping(player_idx, controller_struct, out);

    // Grab button input requests from player
    // MUTATES controller state to kill start presses for menu
    button_config::handle_final_input_mapping(player_idx, controller_struct);
    if player_idx == 0 {
        shared_menu::after_p1_input(controller_struct.controller);
    }

    // Potentially apply input delay
    // MUTATES controller state to delay inputs
    input_delay::handle_final_input_mapping(player_idx, out);


    // Arrange mode takes P1's inputs while it's on
    if player_idx == 0 {
        partner::arrange::on_p1_input(&*controller_struct.controller, out);
    }

    // Potentially apply input recording, thus with delay
    // MUTATES controller state to apply recording or playback
    input_record::handle_final_input_mapping(player_idx, out);

    #[cfg(feature = "partner_test")]
    if player_idx == 0 {
        partner::test_script::on_p1_mapped(out);
    }

}


pub fn training_mods() {
    info!("Applying training mods.");
    shared_menu::install();
    dlc_owned::install();

    unsafe {
        let mut fighter_manager_addr_lock = lock_write(&FIGHTER_MANAGER_ADDR);
        LookupSymbol(
            addr_of_mut!(*fighter_manager_addr_lock),
            "_ZN3lib9SingletonIN3app14FighterManagerEE9instance_E\u{0}"
                .as_bytes()
                .as_ptr(),
        );
        drop(fighter_manager_addr_lock);

        // TODO!("This seems unused? Can we remove it?")
        let mut stage_manager_addr_lock = lock_write(&STAGE_MANAGER_ADDR);
        LookupSymbol(
            addr_of_mut!(*stage_manager_addr_lock),
            "_ZN3lib9SingletonIN3app12StageManagerEE9instance_E\u{0}"
                .as_bytes()
                .as_ptr(),
        );
        drop(stage_manager_addr_lock);

        let mut item_manager_addr_lock = lock_write(&ITEM_MANAGER_ADDR);
        LookupSymbol(
            addr_of_mut!(*item_manager_addr_lock),
            "_ZN3lib9SingletonIN3app11ItemManagerEE9instance_E\0"
                .as_bytes()
                .as_ptr(),
        );
        drop(item_manager_addr_lock);

        add_hook(params_main).expect("Could not find the params_hook plugin");
    }

    // Enable Custom Stages for Training Mode
    // Specifically, we prevent a field in StageSelectInfo of the Scene that controls if the Custom Stage tab is loaded
    //  from being set to false when we load the SSS in Training Mode
    skyline::patching::Patch::in_text(*OFFSET_SSS_TRAINING)
        .nop()
        .expect("Failed to nop OFFSET_SSS_TRAINING");

    println!(
        "Searching for STALE_MENU offset first! : {}",
        *OFFSET_STALE_MENU
    );
    println!("Searching for STALE offset second! : {}", *OFFSET_STALE);

    // Plugins may load before or after this one, so cover both hooks on a shared function: theirs
    // before we hook it, and ours after.
    unsafe { doubles::make_shared_hooks_relocatable() };

    skyline::install_hooks!(
        // Mash airdodge/jump
        dtm_handle_get_command_flag_cat,
        // Hold/Infinite shield
        dtm_handle_check_button_on,
        dtm_handle_check_button_off,
        dtm_handle_get_param_float,
        // Save states
        dtm_handle_get_param_int,
        dtm_handle_set_dead_rumble,
        handle_set_rumble,
        handle_request_rumble_hit,
        dtm_handle_req_quake,
        // Mash attack
        dtm_handle_get_attack_air_kind,
        // Attack angle
        dtm_get_stick_dir,
        // Tech options
        dtm_handle_change_motion,
        // Directional AirDodge,
        dtm_get_stick_x,
        dtm_get_stick_y,
        // Shield Tilt
        dtm_get_stick_x_no_clamp,
        dtm_get_stick_y_no_clamp,
        // Combo
        dtm_handle_is_enable_transition_term,
        // SDI
        crate::training::sdi::dtm_check_hit_stop_delay_command,
        // Buffs
        dtm_handle_add_limit,
        dtm_handle_check_doyle_summon_dispatch,
        dtm_handle_reused_ui,
        dtm_handle_req_screen,
        dtm_handle_add_damage,
        // Buff SFX
        dtm_handle_fighter_play_se,
        // Stale Moves
        dtm_stale_menu_handle, // This has to be initialized before dtm_stale_handle otherwise the offset search fails
        dtm_stale_handle,
        // Death SFX
        dtm_handle_se,
        // Death GFX
        dtm_handle_effect,
        dtm_handle_effect_follow,
        // Star KO turn off
        dtm_handle_star_ko,
        // Clatter
        clatter::dtm_hook_start_clatter,
        // Notifications
        // handle_once_per_cpu_frame,
        // Input
        dtm_handle_final_input_mapping,
        // Charge
        dtm_handle_article_get_int,
        dtm_handle_fighter_joint_effect,
        // L+R+A Reset
        dtm_lra_handle,
        // Doubles: CSS 4-slot expansion for training mode
        doubles::css_setup_hook,
        // Doubles: CSS panel layout fix (position P3/P4 panels)
        doubles::css_panel_layout_hook,
        // Doubles: CSS restoration loop — write controller slot for human entries
        doubles::css_restore_loop_hook,
        // Doubles: CSS restoration loop back-edge — override bound from 2 to 4
        doubles::css_restore_loop_bound_hook,
        // Doubles: capture fighter_kind from CSS confirm for P3/P4
        doubles::css_confirm_hook,
        // Doubles: override cloned fighter_kind for entries 2/3 with CSS picks
        doubles::create_fighter_entry_hook,
        // Doubles: safety hooks for Lua AI init (skip for unloaded characters)
        doubles::lua_ai_path_hook,
        doubles::lua_ai_init_hook,
        // Doubles: skip AI think pipeline for human-controlled entries
        doubles::lua_ai_orchestrator_hook,
        // Doubles: AI agent init diagnostic — logs per-entry AI struct state
        doubles::fighter_ai_init_hook,
        // Doubles: fix cloned character hash for entries 2/3 during CSS→training transition
        doubles::clone_write_hook,
        // Doubles: MainThread game tick — executes deferred P2 state toggle
        doubles::game_tick_hook,
        // Doubles: character select scene update — native Team Battle and team flags
        doubles::css_scene_update_hook,
        // Doubles: A on Training's title banner switches Training / Team Training (TAIGA-1-US-16)
        doubles::title_banner_press_hook,
        // Doubles: per-CPU "CPU Behavior" and per-player "Player Damage %" in the game's Training menu
        doubles::cpu_behavior_apply_hook,
        doubles::cpu_behavior_level_hook,
        doubles::cpu_level_setup_hook,
        doubles::player_damage_apply_hook,
        doubles::player_damage_setup_hook,
        // Doubles: Knockback Mode (Doubles/Singles) in Trajectory Guide's row, Trajectory Guide in Other Settings
        doubles::training_row_get_hook,
        doubles::training_row_set_hook,
        // Doubles: CSS team/solo toggle button handler
        doubles::btn_rule_handler_hook,
        // Doubles: prevent footstools between teammates in team mode
        doubles::change_status_req_script_hook,
        // Doubles: CSS medal (token) team color override
        doubles::css_medal_color_hook,
        // Doubles: CSS hand (cursor) team color override
        doubles::css_hand_color_hook,
        // Doubles: prevent P1 from being set to CPU on CSS
        doubles::set_panel_type_hook,
        // Doubles: the Arena select's CPU panel can't be joined or removed (TAIGA-1-US-186)
        doubles::state_toggle_hook,
        doubles::make_panel_human_hook
    );

    unsafe { doubles::make_shared_hooks_relocatable() };

    items::init();
    input_record::init();
    ui::init();
    pikmin::init();
    ptrainer::init();
    kirby::init();
    tech::init();

    #[cfg(debug_assertions)]
    debug::init();
}

pub mod arena_native_menu;
