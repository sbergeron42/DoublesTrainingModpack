/// Doubles training support:
///
/// - CPU↔CPU hitbox interaction: each CPU gets a unique hit-team equal to its
///   entry ID so the game's team-attack filter allows CPU→CPU hits.
/// - 4-slot CSS: hooks CSS setup/layout to show 4 character select panels in
///   training mode, allowing P3/P4 character selection.
/// - Clone-write override: intercepts the training-mode config cloning so
///   entries 2/3 get their CSS-selected character instead of CPU1's clone.
/// - Lua AI safety: skips AI init for override characters whose NSS modules
///   are not loaded, preventing null-pointer crashes.
/// - Clone-write also sets human/CPU status and controller bindings from CSS,
///   so CPU Behavior doesn't need to be forced.
use core::sync::atomic::{AtomicBool, AtomicI32, AtomicU32, AtomicU64, AtomicUsize, Ordering};

use skyline::nn::ui2d::{AnimTransform, AnimTransformNode, Layout, Material, Pane, ResColor, TextBox};
#[cfg(feature = "doubles_ui_diagnostics")]
use skyline::nn::ui2d::{MaterialColorType, MaterialFlags};
use smash::app::{self, lua_bind::*, BattleObjectModuleAccessor};
use smash::lib::lua_const::*;
#[cfg(feature = "doubles_ui_diagnostics")]
use crate::training::ui::pane_guard::SmashPane;
use training_mod_sync::*;

// ---------------------------------------------------------------------------
// nn::hid constants for NpadFullKeyState button bitfield
// ---------------------------------------------------------------------------
const HID_A: u64 = 1 << 0;
const HID_X: u64 = 1 << 2;
const HID_L: u64 = 1 << 6;
const HID_R: u64 = 1 << 7;
/// D-pad right, and the left stick held right.
const HID_RIGHT: u64 = 1 << 14 | 1 << 18;

use crate::common::{FIGHTER_MANAGER_ADDR, MENU, TRAINING_MENU_ADDR};
use crate::common::text_box::SmashTextBox;
use crate::common::offsets::by_version;
use training_mod_consts::OnOff;

// ---------------------------------------------------------------------------
// Native FIM dispatch: BSS offsets and cached input manager pointer
// ---------------------------------------------------------------------------

/// BSS offset: global controller pointer table (10 entries, 8 bytes each).
/// The FIM dispatch loop reads controller ptrs from this table using the slot
/// index stored at input_mgr + 0x298 + player_idx * 4.
/// 13.0.4: 0x5338860, 13.0.5: 0x5339860 (all .bss globals sit 0x1000 higher in 13.0.5).
static CONTROLLER_TABLE_BSS: LazyLock<usize> = LazyLock::new(|| by_version(0x5338860, 0x5339860));

/// BSS offset: controller system flag struct. The byte at +8 controls whether
/// the FIM dispatch loop uses per-slot controller lookup (nonzero) or a single
/// default controller for all entries (zero).
/// 13.0.4: 0x53388b0, 13.0.5: 0x53398b0.
static CONTROLLER_FLAG_BSS: LazyLock<usize> = LazyLock::new(|| by_version(0x53388b0, 0x53398b0));

/// Cached pointer to the input manager struct (computed from FIM mappings arg - 0x18).
/// Used by inject_human_input to read native FIM output from the output array.
static INPUT_MGR_PTR: AtomicUsize = AtomicUsize::new(0);

/// Save the input manager pointer (called from FIM hook at player_idx==0).
pub fn save_input_mgr_ptr(ptr: usize) {
    INPUT_MGR_PTR.store(ptr, Ordering::Relaxed);
}

/// Set up the input manager's controller slot + mappings arrays so the FIM
/// dispatch loop fires natively for human entries 2/3.
///
/// Called once per frame from FIM hook at player_idx==0 (before the dispatch
/// loop reaches entries 2/3, since it processes sequentially).
///
/// Two-pass assignment:
///   Pass 1 — entries with a reliable npad (!= P1's): match to table entry by
///            reading npad_number from each Controller (offset 0xc4).
///   Pass 2 — entries with unreliable npad (== P1's): assign remaining slots.
///
/// This prevents wrong controller-type assignment when GC and Pro controllers
/// are mixed (the table scan order doesn't necessarily match entry order).
pub unsafe fn setup_native_fim_for_humans(
    input_mgr: usize,
    _mappings: *mut ControllerMapping,
) {
    use skyline::hooks::{getRegionAddress, Region};
    let text_base = getRegionAddress(Region::Text) as usize;
    let ctrl_table = (text_base + *CONTROLLER_TABLE_BSS) as *const usize;

    static SETUP_LOG_COUNT: AtomicUsize = AtomicUsize::new(0);

    // Ensure the per-controller lookup flag is enabled (byte at flag_struct + 8).
    // When this is 0, the dispatch loop uses a single default controller for all
    // entries instead of looking up per-slot — we need per-slot mode.
    let flag_ptr = (text_base + *CONTROLLER_FLAG_BSS + 8) as *mut u8;
    if core::ptr::read_volatile(flag_ptr) == 0 {
        core::ptr::write_volatile(flag_ptr, 1);
        debug_log("NATIVE_FIM_SETUP: enabled per-controller flag");
    }

    // --- Identify P1's controller and npad ---
    let p1_slot = core::ptr::read_volatile((input_mgr + 0x298) as *const i32);
    let p1_ctrl: usize = if p1_slot >= 0 && p1_slot < 10 {
        let some_ctrl = core::ptr::read_volatile(ctrl_table.add(p1_slot as usize));
        if some_ctrl != 0 {
            core::ptr::read_volatile((some_ctrl + 0x10) as *const usize)
        } else {
            0
        }
    } else {
        0
    };
    let p1_npad = HUMAN_ENTRY_NPAD[0].load(Ordering::Relaxed); // P1's npad (usually 0)

    // --- Scan table: build list of connected non-P1 controllers with npad_number ---
    // Each entry: (slot, controller_addr, npad_number)
    let mut avail_slot: [i32; 10] = [-1; 10];
    let mut avail_ctrl: [usize; 10] = [0; 10];
    let mut avail_npad: [i32; 10] = [-1; 10];
    let mut avail_used: [bool; 10] = [false; 10]; // tracks assignment
    let mut num_avail: usize = 0;

    for slot in 0..10i32 {
        if slot == p1_slot {
            continue;
        }
        let some_ctrl = core::ptr::read_volatile(ctrl_table.add(slot as usize));
        if some_ctrl == 0 {
            continue;
        }
        let controller = core::ptr::read_volatile((some_ctrl + 0x10) as *const usize);
        if controller == 0 || controller == p1_ctrl {
            continue;
        }
        // Check connected/valid flag at Controller + 0xb8
        let connected = core::ptr::read_volatile((controller + 0xb8) as *const u8);
        if connected == 0 {
            continue;
        }
        // Read npad_number at Controller + 0xc4
        let npad_num = core::ptr::read_volatile((controller + 0xc4) as *const u32) as i32;

        avail_slot[num_avail] = slot;
        avail_ctrl[num_avail] = controller;
        avail_npad[num_avail] = npad_num;
        num_avail += 1;
    }

    // --- Collect human entries ---
    for c in &HUMAN_ENTRY_CTRL {
        c.store(0, Ordering::Relaxed);
    }
    for c in &HUMAN_ENTRY_SLOT {
        c.store(-1, Ordering::Relaxed);
    }
    P1_CONTROLLER_SLOT.store(p1_slot, Ordering::Relaxed);
    let mut human_entries: [i32; 3] = [-1; 3];
    let mut num_humans: usize = 0;
    for entry_id in 1i32..=3 {
        if is_human_entry(entry_id) {
            human_entries[num_humans] = entry_id;
            num_humans += 1;
        }
    }

    // --- Per-entry assignment results ---
    let mut entry_assigned: [i32; 4] = [-1; 4]; // indexed by entry_id

    // --- Pass 1: entries with a RELIABLE npad (different from P1's) ---
    // Match by npad_number from the table. This ensures the correct physical
    // controller (and thus correct controller type for GC vs Pro) is assigned.
    for i in 0..num_humans {
        let entry_id = human_entries[i];
        let npad = HUMAN_ENTRY_NPAD[entry_id as usize].load(Ordering::Relaxed);
        if npad < 0 || npad == p1_npad {
            continue; // unreliable — defer to pass 2
        }
        // Find the table entry whose Controller has npad_number == npad
        for j in 0..num_avail {
            if avail_used[j] {
                continue;
            }
            if avail_npad[j] == npad {
                entry_assigned[entry_id as usize] = avail_slot[j] as i32;
                avail_used[j] = true;
                // Update CONTROLLER_PTRS so downstream code has the right address
                if (npad as usize) < CONTROLLER_PTRS.len() {
                    CONTROLLER_PTRS[npad as usize].store(avail_ctrl[j], Ordering::Relaxed);
                }
                break;
            }
        }
    }

    // --- Pass 2: entries with UNRELIABLE npad (== P1's or unknown) ---
    // Assign from remaining (unused) available slots.
    for i in 0..num_humans {
        let entry_id = human_entries[i];
        if entry_assigned[entry_id as usize] >= 0 {
            continue; // already assigned in pass 1
        }
        // Find next unused available slot
        for j in 0..num_avail {
            if avail_used[j] {
                continue;
            }
            entry_assigned[entry_id as usize] = avail_slot[j] as i32;
            avail_used[j] = true;
            // Self-correct npad to the table entry's npad_number
            let real_npad = avail_npad[j];
            set_human_entry_npad(entry_id, real_npad);
            if real_npad >= 0 && (real_npad as usize) < CONTROLLER_PTRS.len() {
                CONTROLLER_PTRS[real_npad as usize].store(avail_ctrl[j], Ordering::Relaxed);
            }
            break;
        }
    }

    // --- Write slots and mappings for all assigned entries ---
    for i in 0..num_humans {
        let entry_id = human_entries[i];
        let assigned_slot = entry_assigned[entry_id as usize];
        if assigned_slot < 0 {
            let log_count = SETUP_LOG_COUNT.fetch_add(1, Ordering::Relaxed);
            if log_count < 10 {
                let npad = HUMAN_ENTRY_NPAD[entry_id as usize].load(Ordering::Relaxed);
                debug_log(&format!(
                    "NATIVE_FIM_SETUP: entry={} SKIPPED — no available controllers (npad={} p1_npad={} avail={})",
                    entry_id, npad, p1_npad, num_avail
                ));
            }
            continue;
        }

        // Write the controller slot so FIM dispatch fires for this entry
        let slot_addr = (input_mgr + 0x298 + entry_id as usize * 4) as *mut i32;
        core::ptr::write_volatile(slot_addr, assigned_slot);
        for j in 0..num_avail {
            if avail_slot[j] == assigned_slot {
                HUMAN_ENTRY_CTRL[entry_id as usize].store(avail_ctrl[j], Ordering::Relaxed);
                HUMAN_ENTRY_SLOT[entry_id as usize].store(assigned_slot, Ordering::Relaxed);
            }
        }

        // Write only the first 0x2B bytes of ControllerMapping (profile/button data).
        // Bytes 0x2B-0x4F are persistent state used by fim_cstick_handler — writing
        // them every frame resets the c-stick shift register, hold counter, timer,
        // and direction lock, breaking c-stick on non-P1 human entries.
        let dst = (input_mgr + 0x18 + entry_id as usize * 0x50) as *mut u8;
        let mapping = get_cached_profile_mapping(entry_id as usize)
            .unwrap_or(DEFAULT_CONTROLLER_MAPPING);
        core::ptr::copy_nonoverlapping(
            &mapping as *const ControllerMapping as *const u8,
            dst,
            0x2B,
        );

        // Diagnostic logging
        let log_count = SETUP_LOG_COUNT.fetch_add(1, Ordering::Relaxed);
        if log_count < 15 {
            // Find which avail entry was used to get the controller type
            let mut ctrl_type: i32 = -1;
            let mut ctrl_npad: i32 = -1;
            for j in 0..num_avail {
                if avail_slot[j] == assigned_slot {
                    ctrl_npad = avail_npad[j];
                    // Read controller type at Controller + 0x9c
                    ctrl_type = core::ptr::read_volatile(
                        (avail_ctrl[j] + 0x9c) as *const i32,
                    );
                    break;
                }
            }
            let entry_npad = HUMAN_ENTRY_NPAD[entry_id as usize].load(Ordering::Relaxed);
            let tag = HUMAN_ENTRY_TAG[entry_id as usize].load(Ordering::Relaxed);
            debug_log(&format!(
                "NATIVE_FIM_SETUP: entry={} npad={} slot={} ctrl_type={} ctrl_npad={} tag={} p1_slot={} avail={}",
                entry_id, entry_npad, assigned_slot, ctrl_type, ctrl_npad, tag, p1_slot, num_avail
            ));
        }
    }
}

// ---------------------------------------------------------------------------
// SD card debug log
// ---------------------------------------------------------------------------

#[cfg(feature = "doubles_debug_log")]
const DOUBLES_DEBUG_LOG: &str = "sd:/ultimate/TrainingModpack/doubles_debug.log";

/// Appends `msg` with a timestamp to the persistent debug file on the SD card.
/// On the first call each session, the file is truncated (overwritten) so you
/// always get a fresh log without manual cleanup.
/// Errors are silently ignored so this is safe to call from any hook context.
///
/// Gated behind the `doubles_debug_log` feature flag — no-op in release builds
/// to avoid format! allocations and SD card I/O every frame.
/// TAIGA-1-US-48 probe: a few lines per CSS visit to sd:/ultimate/TrainingModpack/css_costume_probe.log (appended).
#[cfg(feature = "css_costume_probe")]
pub fn costume_probe(msg: &str) {
    use std::io::Write;
    if let Ok(mut f) = std::fs::OpenOptions::new().create(true).append(true).open("sd:/ultimate/TrainingModpack/css_costume_probe.log") {
        let _ = writeln!(f, "{}", msg);
    }
}

#[cfg(not(feature = "css_costume_probe"))]
#[inline(always)]
pub fn costume_probe(_msg: &str) {}

#[cfg(feature = "doubles_debug_log")]
pub fn debug_log(msg: &str) {
    use std::io::Write;
    static COUNTER: AtomicU64 = AtomicU64::new(0);
    static FIRST_CALL: AtomicBool = AtomicBool::new(true);
    let tick = COUNTER.fetch_add(1, Ordering::Relaxed);
    let truncate = FIRST_CALL.swap(false, Ordering::Relaxed);
    let mut opts = std::fs::OpenOptions::new();
    opts.create(true);
    if truncate {
        opts.write(true).truncate(true);
    } else {
        opts.append(true);
    }
    if let Ok(mut f) = opts.open(DOUBLES_DEBUG_LOG) {
        let _ = writeln!(f, "[{:06}] {}", tick, msg);
    }
}

#[cfg(not(feature = "doubles_debug_log"))]
#[inline(always)]
pub fn debug_log(_msg: &str) {}

// ---------------------------------------------------------------------------
// CPU↔CPU hit-team assignment
// ---------------------------------------------------------------------------

/// Per-entry flag: true once the jostle team has been applied this session (hit teams are checked every
/// frame). Reset by `invalidate_hit_teams()` on CSS re-entry or team mode toggle.
static HIT_TEAM_APPLIED: [AtomicBool; 4] = [
    AtomicBool::new(false), AtomicBool::new(false),
    AtomicBool::new(false), AtomicBool::new(false),
];

/// One-shot diagnostic flag (can be removed after AI rank investigation).
static AI_RANK_PROBED: AtomicBool = AtomicBool::new(false);

/// Per-entry CSS CPU level (1-9) for runtime AI rank override.
/// Populated by clone_write_hook. Entry 0 = P1 (human, unused).
/// dtm_set_cpu_controls reads rank from self+0xC0C — we override it per-fighter.
pub static RUNTIME_CPU_LEVEL: [AtomicU32; 4] = [
    AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0),
];

/// Call when team assignments may have changed (CSS re-entry, team toggle)
/// so hit-teams get re-applied on next frame.
pub fn invalidate_hit_teams() {
    for flag in &HIT_TEAM_APPLIED {
        flag.store(false, Ordering::Relaxed);
    }
    AI_RANK_PROBED.store(false, Ordering::Relaxed);
}

pub unsafe fn set_cpu_hit_team(module_accessor: &mut BattleObjectModuleAccessor) {
    let entry_id =
        WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);

    // Outline color: write every frame so re-inits (respawn, savestate) pick
    // up the correct value. Gated on the TUI toggle.
    if is_team_mode() && team_outlines_enabled() && (entry_id as usize) < 4 {
        let team_color = TEAM_COLORS[entry_id as usize].load(Ordering::Relaxed);
        set_outline_team_color(entry_id, team_color);
    }

    // Sync fi_data team color and is_operation_cpu flag every frame.
    // The game's smoke trail code (FUN_710068f530) reads fi_data+0x92
    // directly — when non-zero it returns gray (8) instead of the team
    // color at fi_data+0x84.  Our is_operation_cpu() hook returns false
    // for human entries, but the smoke code bypasses it via raw memory.
    // Fix: clear the raw flag for human entries so they get team-colored
    // trails, and ensure fi_data+0x84 holds the team color even when
    // outlines are disabled.
    if is_team_mode() && (entry_id as usize) < 4 {
        let team_color = TEAM_COLORS[entry_id as usize].load(Ordering::Relaxed);
        let is_human = entry_id == 0 || is_human_entry(entry_id);
        sync_fi_data_cpu_flag(entry_id, team_color, is_human);
    }

    // Hit team decides who can hit whom: fighters with the same hit team pass through each other. With Team
    // Attack on, every fighter gets its own (entry_id), so teammates can hit each other; off, teammates share
    // their team color's. The game's team attack rule byte doesn't do this here: the game gives each fighter
    // object hit team = team color when it is created, and only this override changes it.
    //
    // Checked every frame, not once per entry: fighter objects created after the first frame (Ice Climbers'
    // Nana, Mythra after Pyra's swap, each Pokemon Trainer Pokemon) start with the game's team-color hit team,
    // and a once-per-entry flag left them unhittable by teammates (Nana read hit team = team color on 13.0.5
    // hardware while Popo had its entry id).
    let desired_hit_team = if is_team_mode() && !team_attack_enabled() && (entry_id as usize) < 4 {
        TEAM_COLORS[entry_id as usize].load(Ordering::Relaxed) as i32
    } else {
        entry_id
    };
    if TeamModule::hit_team_no(module_accessor) as i32 != desired_hit_team {
        TeamModule::set_hit_team(module_accessor, desired_hit_team);
    }
    // Team number follows the same rule. The game checks it as well as the hit team for some interactions:
    // Training gives P1 0 and every CPU 1, so CPUs couldn't hit each other until each fighter got its own. But
    // with every fighter on its own number, the partner grabbed P1 with Team Attack off while their hit teams
    // matched (16 of 16 on 13.0.5 hardware, 2026-11-06). So teammates share their team color's number when
    // Team Attack is off, as in a real team battle, and everyone has their own otherwise.
    if TeamModule::team_no(module_accessor) as i32 != desired_hit_team {
        TeamModule::set_team(module_accessor, desired_hit_team, false);
    }

    // Jostle only once per entry (a new object keeps the game's jostle team, which only affects pushing).
    if (entry_id as usize) < 4 && HIT_TEAM_APPLIED[entry_id as usize].load(Ordering::Relaxed) {
        return;
    }
    // Jostle: in team mode, same-color teammates share a jostle team.
    if is_team_mode() && (entry_id as usize) < 4 {
        let team_color = TEAM_COLORS[entry_id as usize].load(Ordering::Relaxed) as i32;
        JostleModule::set_team(module_accessor, team_color);
    } else {
        JostleModule::set_team(module_accessor, entry_id);
    }

    if (entry_id as usize) < 4 {
        HIT_TEAM_APPLIED[entry_id as usize].store(true, Ordering::Relaxed);
    }
}

/// Write team color to fi_data+0x2C for a fighter, which controls outline color.
///
/// Navigation: FIGHTER_MANAGER_ADDR → *(ptr) = FM → *(FM) = inner
///   → *(inner + entry_id*8 + 0x20) = FighterEntry
///   → *(FighterEntry + 0xF8) = fi_data → fi_data+0x2C = outline color (u32)
unsafe fn set_outline_team_color(entry_id: i32, team_color: u32) {
    let fm_singleton_ptr = read(&FIGHTER_MANAGER_ADDR);
    if fm_singleton_ptr == 0 {
        return;
    }
    let fm = *(fm_singleton_ptr as *const usize);
    if fm == 0 {
        return;
    }
    let inner = *(fm as *const usize);
    if inner == 0 {
        return;
    }
    let entry_ptr = *((inner + (entry_id as usize) * 8 + 0x20) as *const usize);
    if entry_ptr == 0 {
        return;
    }
    let fi_data = *((entry_ptr + 0xF8) as *const usize);
    if fi_data == 0 {
        return;
    }
    // fi_data+0x2C: outline color read by the renderer each frame.
    *((fi_data + 0x2C) as *mut u32) = team_color;
    // fi_data+0x84: team color read by get_team_color (effects, HUD).
    *((fi_data + 0x84) as *mut u32) = team_color;
    // entry+0x30: source field that the game's init copies to fi_data+0x2C.
    // Writing it ensures any re-initialization picks up the correct color.
    *((entry_ptr + 0x30) as *mut u32) = team_color;
}

/// Sync fi_data fields that control team-colored visuals for a fighter entry:
///   +0x30 (i16): 1-indexed color slot used by training-mode code path in the
///         color determination function. 0 → gray, (color+1) → team color.
///   +0x84 (u32): team color index used by the normal code path (smoke trails).
///   +0x92 (u8):  is_operation_cpu raw flag. Non-zero → gray in normal path.
/// Human entries get all three set so shields, smoke trails, and effects are
/// team-colored. CPU entries keep defaults (gray).
///
/// Navigation: same pointer chain as set_outline_team_color.
unsafe fn sync_fi_data_cpu_flag(entry_id: i32, team_color: u32, is_human: bool) {
    let fm_singleton_ptr = read(&FIGHTER_MANAGER_ADDR);
    if fm_singleton_ptr == 0 {
        return;
    }
    let fm = *(fm_singleton_ptr as *const usize);
    if fm == 0 {
        return;
    }
    let inner = *(fm as *const usize);
    if inner == 0 {
        return;
    }
    let entry_ptr = *((inner + (entry_id as usize) * 8 + 0x20) as *const usize);
    if entry_ptr == 0 {
        return;
    }
    let fi_data = *((entry_ptr + 0xF8) as *const usize);
    if fi_data == 0 {
        return;
    }
    // fi_data+0x84: team color index used by get_team_color → smoke trail, effects.
    *((fi_data + 0x84) as *mut u32) = team_color;
    if is_human {
        // fi_data+0x30 (i16): 1-indexed color slot for the training-mode path.
        // When 0 the game returns gray (8); (team_color + 1) yields team color.
        *((fi_data + 0x30) as *mut i16) = (team_color as i16) + 1;
        // fi_data+0x92: is_operation_cpu raw flag — clear so the normal path
        // also returns team color instead of 8 (gray).
        *((fi_data + 0x92) as *mut u8) = 0;
    }
}

// ---------------------------------------------------------------------------
// Team footstool prevention
// ---------------------------------------------------------------------------
//
// In team mode, teammates must not be able to footstool each other while
// still being able to hit/grab. The game's built-in team system is
// all-or-nothing (team_attack flag controls BOTH hits and footstools),
// so we hook StatusModule::change_status_request_from_script_impl.
//
// Strategy: intercept TREAD_JUMP (attacker) only. Read TREAD_TARGET_ID
// from the attacker to identify the victim. If same team → redirect to
// JUMP_AERIAL (preserves jump input). The detection code then checks the
// attacker's status, doesn't find TREAD_JUMP, and never calls TREAD_DAMAGE
// for the victim. No deferred state needed.

const OFFSET_CHANGE_STATUS_REQ_SCRIPT: usize = 0x20876e0;

/// Given a TREAD_TARGET_ID value from the attacker, resolve the victim's
/// entry_id by comparing against all fighters' battle_object_ids.
unsafe fn resolve_tread_target(target_id: i32) -> Option<usize> {
    let fm_addr = training_mod_sync::read(&FIGHTER_MANAGER_ADDR);
    if fm_addr == 0 {
        return None;
    }
    let fm = *(fm_addr as *mut *mut app::FighterManager);

    for entry in 0..4i32 {
        let entry_id = app::FighterEntryID(entry);
        let fighter_entry =
            FighterManager::get_fighter_entry(fm, entry_id) as *mut app::FighterEntry;
        if fighter_entry.is_null() {
            continue;
        }
        let obj_id = FighterEntry::current_fighter_id(fighter_entry);
        if obj_id as i32 == target_id {
            return Some(entry as usize);
        }
    }
    None
}

/// Whether this is a CPU with a Held Item, still holding one. Its AI throws one within a few frames otherwise, even on Stop (Switch: CPU
/// Peach's turnip, ITEM_THROW 9 frames after it was given).
unsafe fn keeps_held_item(boma: *mut BattleObjectModuleAccessor) -> bool {
    if !crate::common::is_training_mode() || !crate::common::is_fighter(&*boma) {
        return false;
    }
    let entry_id = WorkModule::get_int(&mut *boma, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    entry_id > 0
        && !is_human_entry(entry_id)
        && training_mod_consts::profile_of_with(entry_id, |p| p.held_item.variation()).is_some()
        && ItemModule::is_have_item(&mut *boma, 0)
}

#[skyline::hook(offset = OFFSET_CHANGE_STATUS_REQ_SCRIPT)]
unsafe fn change_status_req_script_hook(
    boma: *mut BattleObjectModuleAccessor,
    status_kind: i32,
    unk: bool,
) -> u64 {
    if (status_kind == *FIGHTER_STATUS_KIND_ITEM_THROW || status_kind == *FIGHTER_STATUS_KIND_ITEM_THROW_DASH)
        && keeps_held_item(boma)
    {
        return 0;
    }

    // Only intercept TREAD_JUMP (attacker) in team mode.
    if !is_team_mode() || status_kind != *FIGHTER_STATUS_KIND_TREAD_JUMP {
        return call_original!(boma, status_kind, unk);
    }

    // Identify the attacker's team.
    let attacker_entry = WorkModule::get_int(
        &mut *boma,
        *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID,
    ) as usize;
    if attacker_entry >= 4 {
        return call_original!(boma, status_kind, unk);
    }
    let attacker_team = TEAM_COLORS[attacker_entry].load(Ordering::Relaxed);

    // Read TREAD_TARGET_ID to find the victim.
    let target_id = WorkModule::get_int(
        &mut *boma,
        *FIGHTER_INSTANCE_WORK_ID_INT_TREAD_TARGET_ID,
    );
    if let Some(victim_entry) = resolve_tread_target(target_id) {
        if victim_entry < 4 {
            let victim_team = TEAM_COLORS[victim_entry].load(Ordering::Relaxed);
            if attacker_team == victim_team {
                // Same team: convert footstool into a normal aerial jump
                // (since the detection code already consumed the jump input).
                // Manually increment JUMP_COUNT so the jump is properly
                // consumed — prevents infinite double jumps.
                let jump_count = WorkModule::get_int(
                    &mut *boma,
                    *FIGHTER_INSTANCE_WORK_ID_INT_JUMP_COUNT,
                );
                let jump_max = WorkModule::get_int(
                    &mut *boma,
                    *FIGHTER_INSTANCE_WORK_ID_INT_JUMP_COUNT_MAX,
                );
                if jump_count < jump_max {
                    WorkModule::set_int(
                        &mut *boma,
                        jump_count + 1,
                        *FIGHTER_INSTANCE_WORK_ID_INT_JUMP_COUNT,
                    );
                    return call_original!(
                        boma,
                        *FIGHTER_STATUS_KIND_JUMP_AERIAL,
                        unk
                    );
                }
                // No jumps remaining: just suppress the footstool.
                return 0;
            }
        }
    }

    // Different teams or unresolvable target: allow footstool.
    call_original!(boma, status_kind, unk)
}

// ---------------------------------------------------------------------------
// Human controller input injection
// ---------------------------------------------------------------------------
//
// Training mode forces all non-P1 entries to CPU. For entries designated as
// human at CSS, we need to inject their hardware controller input.
//
// Approach: patch the input manager's controller slot and mappings arrays so
// the FIM dispatch loop (at offset 0x17547f0) fires natively for human entries.
// The dispatch loop reads controller slots sequentially per iteration, so
// writing valid slots during the player_idx=0 FIM hook makes them visible for
// entries 2/3 later in the same frame.
//
//   1. During CSS: save Controller ptrs per npad and button mappings per npad
//   2. During training FIM (player_idx=0): setup_native_fim_for_humans() writes
//      valid controller slots and saved mappings into the input manager
//   3. FIM dispatch loop fires natively for entries 2/3 (no extra calls needed)
//   4. In dtm_set_cpu_controls: inject_human_input reads native FIM output from the
//      input manager's output array at input_mgr + 0x2B8 + entry * 8

use crate::common::input::{
    Buttons, ControlModuleInternal, Controller, ControllerMapping, ControllerStyle, InputKind,
    MappedInputs,
};

/// Game-default controller mapping: used when no profile is selected (tag == 0).
/// Matches SSBU's factory-default controls for all controller types.
const DEFAULT_CONTROLLER_MAPPING: ControllerMapping = ControllerMapping {
    // GC Controller defaults
    gc_l: InputKind::Guard,
    gc_r: InputKind::Guard,
    gc_z: InputKind::Grab,
    gc_dup: InputKind::AppealHi,
    gc_dlr: InputKind::AppealS,
    gc_ddown: InputKind::AppealLw,
    gc_a: InputKind::Attack,
    gc_b: InputKind::Special,
    gc_cstick: InputKind::SmashAttack,
    gc_y: InputKind::Jump,
    gc_x: InputKind::Jump,
    gc_rumble: true,
    gc_absmash: false,
    gc_tapjump: true,
    gc_sensitivity: 0,
    // Pro Controller defaults
    pro_l: InputKind::Guard,
    pro_r: InputKind::Guard,
    pro_zl: InputKind::Guard,
    pro_zr: InputKind::Grab,
    pro_dup: InputKind::AppealHi,
    pro_dlr: InputKind::AppealS,
    pro_ddown: InputKind::AppealLw,
    pro_a: InputKind::Attack,
    pro_b: InputKind::Special,
    pro_cstick: InputKind::SmashAttack,
    pro_x: InputKind::Jump,
    pro_y: InputKind::Jump,
    pro_rumble: true,
    pro_absmash: false,
    pro_tapjump: true,
    pro_sensitivity: 0,
    // Joycon defaults
    joy_shoulder: InputKind::Guard,
    joy_zshoulder: InputKind::Grab,
    joy_sl: InputKind::Guard,
    joy_sr: InputKind::Guard,
    joy_up: InputKind::AppealHi,
    joy_right: InputKind::AppealS,
    joy_left: InputKind::AppealS,
    joy_down: InputKind::AppealLw,
    joy_rumble: true,
    joy_absmash: false,
    joy_tapjump: true,
    joy_sensitivity: 0,
    // Padding/unknown
    _2b: 0, _2c: 0, _2d: 0, _2e: 0, _2f: 0, _30: 0, _31: 0, _32: 0,
    is_absmash: false,
    _34: [0; 0x1C],
};

/// Tracks which hardware npad each human entry is assigned to.
/// Set during clone_write based on CSS panel data. -1 = not human or unassigned.
static HUMAN_ENTRY_NPAD: [AtomicI32; 4] = [
    AtomicI32::new(-1), // entry 0 = P1, handled by FIM directly
    AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1),
];

/// The Controller each human entry after P1 reads this frame (0: none), as `setup_native_fim_for_humans` assigned it.
static HUMAN_ENTRY_CTRL: [AtomicUsize; 4] = [AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0)];

/// The controller table slot (0-9) of each human entry after P1 (-1: none), and P1's.
static HUMAN_ENTRY_SLOT: [AtomicI32; 4] = [AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1)];
static P1_CONTROLLER_SLOT: AtomicI32 = AtomicI32::new(-1);

/// The controller table slot a human entry plays with (P1's for entry 0; -1: none). Valid from P1's input frame on.
pub fn human_entry_slot(entry_id: i32) -> i32 {
    match entry_id {
        0 => P1_CONTROLLER_SLOT.load(Ordering::Relaxed),
        1..=3 => HUMAN_ENTRY_SLOT[entry_id as usize].load(Ordering::Relaxed),
        _ => -1,
    }
}

/// The Controller a human entry after P1 plays with (0: not human, or no controller this frame). Valid from P1's input
/// frame on (`setup_native_fim_for_humans` runs at its start).
pub fn human_entry_controller(entry_id: i32) -> usize {
    if entry_id >= 1 && (entry_id as usize) < HUMAN_ENTRY_CTRL.len() {
        HUMAN_ENTRY_CTRL[entry_id as usize].load(Ordering::Relaxed)
    } else {
        0
    }
}

/// Returns the assigned npad for a human entry, or -1 if not human/unassigned.
pub fn get_human_entry_npad(entry_id: i32) -> i32 {
    if entry_id >= 0 && (entry_id as usize) < HUMAN_ENTRY_NPAD.len() {
        HUMAN_ENTRY_NPAD[entry_id as usize].load(Ordering::Relaxed)
    } else {
        -1
    }
}

/// Update the npad for a human entry. Used for self-correction when the
/// fallback Controller lookup discovers the real npad differs from panel data.
pub fn set_human_entry_npad(entry_id: i32, npad: i32) {
    if entry_id >= 0 && (entry_id as usize) < HUMAN_ENTRY_NPAD.len() {
        HUMAN_ENTRY_NPAD[entry_id as usize].store(npad, Ordering::Relaxed);
    }
}

/// Tag/profile index per entry, saved during clone_write.
/// Used to read the real ControllerMapping from game memory for button remapping.
/// The tag index maps into the profile array: base + tag * 0xf7d8 + 0x24.
static HUMAN_ENTRY_TAG: [AtomicU32; 4] = [
    AtomicU32::new(0), AtomicU32::new(0),
    AtomicU32::new(0), AtomicU32::new(0),
];

/// Cached ControllerMapping per entry. Populated at CSS (when tag is set) so
/// setup_native_fim_for_humans doesn't walk the 6-pointer profile chain every frame.
/// Uses UnsafeCell because it's only written from clone_write (single-threaded CSS)
/// and read from FIM hook (single-threaded per-frame).
use core::cell::UnsafeCell;
struct SyncMapping(UnsafeCell<Option<ControllerMapping>>);
unsafe impl Sync for SyncMapping {}
impl SyncMapping {
    const fn new() -> Self { SyncMapping(UnsafeCell::new(None)) }
}
static CACHED_PROFILE_MAPPING: [SyncMapping; 4] = [
    SyncMapping::new(), SyncMapping::new(),
    SyncMapping::new(), SyncMapping::new(),
];

/// Cache the profile mapping for an entry. Called at CSS when tag is set.
unsafe fn cache_profile_mapping(entry_id: usize, tag: u32) {
    if entry_id < 4 {
        let mapping = if tag > 0 { get_profile_mapping(tag) } else { None };
        *CACHED_PROFILE_MAPPING[entry_id].0.get() = mapping;
    }
}

/// Get the cached profile mapping for an entry.
fn get_cached_profile_mapping(entry_id: usize) -> Option<ControllerMapping> {
    if entry_id < 4 {
        unsafe { *CACHED_PROFILE_MAPPING[entry_id].0.get() }
    } else {
        None
    }
}

/// Returns the tag/profile index for a given entry, as saved during clone_write.
pub fn get_entry_tag(entry_id: i32) -> u32 {
    if entry_id >= 0 && (entry_id as usize) < HUMAN_ENTRY_TAG.len() {
        HUMAN_ENTRY_TAG[entry_id as usize].load(Ordering::Relaxed)
    } else {
        0
    }
}

/// Read the ControllerMapping from the game's profile memory for a given tag index.
///
/// Pointer chain from disassembly of clone_write (13.0.4, offset 0x178845c):
///   p0 = *(text + 0x5313510)       // global ptr (13.0.5: 0x5314510)
///   p1 = *p0                       // profile manager object
///   flag = *(u8*)p1                // must be 0
///   p2 = *(p1 + 0x58)             // inner ptr
///   p3 = *p2                       // array container
///   array_base = *p3               // actual array base
///   entry = array_base + tag * 0xf7d8
///   ControllerMapping at entry + 0x24 (0x50 bytes)
///
/// Returns None if any pointer in the chain is null or flag is nonzero.
pub unsafe fn get_profile_mapping(tag: u32) -> Option<ControllerMapping> {
    use skyline::hooks::{getRegionAddress, Region};
    let text_base = getRegionAddress(Region::Text) as usize;
    let dat_addr = text_base + by_version(0x5313510, 0x5314510);
    let p0 = *(dat_addr as *const usize);

    // One-shot diagnostic: log every pointer in the chain
    static CHAIN_LOG_DONE: AtomicBool = AtomicBool::new(false);
    let should_log_chain = !CHAIN_LOG_DONE.swap(true, Ordering::Relaxed);

    if p0 == 0 {
        if should_log_chain { debug_log("PROFILE_CHAIN FAIL: p0=0"); }
        return None;
    }
    // Extra deref: p1 = *p0 (profile manager object)
    let p1 = *(p0 as *const usize);
    if p1 == 0 {
        if should_log_chain { debug_log(&format!("PROFILE_CHAIN FAIL: p0={:#x} *p0=0", p0)); }
        return None;
    }
    // Flag byte at p1 must be 0 (game skips profile lookup if nonzero)
    let flag = *(p1 as *const u8);
    if flag != 0 {
        if should_log_chain {
            debug_log(&format!("PROFILE_CHAIN FAIL: flag={} (p0={:#x} p1={:#x})", flag, p0, p1));
        }
        return None;
    }
    let p2 = *((p1 + 0x58) as *const usize);
    if p2 == 0 {
        if should_log_chain { debug_log(&format!("PROFILE_CHAIN FAIL: *(p1+0x58)=0 p1={:#x}", p1)); }
        return None;
    }
    let p3 = *(p2 as *const usize);
    if p3 == 0 {
        if should_log_chain { debug_log(&format!("PROFILE_CHAIN FAIL: *p2=0 p2={:#x}", p2)); }
        return None;
    }
    let array_base = *(p3 as *const usize);
    if array_base == 0 {
        if should_log_chain { debug_log(&format!("PROFILE_CHAIN FAIL: *p3=0 p3={:#x}", p3)); }
        return None;
    }

    if should_log_chain {
        debug_log(&format!(
            "PROFILE_CHAIN OK: p0={:#x} p1={:#x} p2={:#x} p3={:#x} base={:#x} tag={} entry={:#x}",
            p0, p1, p2, p3, array_base, tag,
            array_base + (tag as usize) * 0xf7d8
        ));
    }

    let entry_base = array_base + (tag as usize) * 0xf7d8;
    let mapping_ptr = (entry_base + 0x24) as *const ControllerMapping;
    let mapping = core::ptr::read_volatile(mapping_ptr);

    // One-shot diagnostic: log the profile data on first successful read per tag
    static PROFILE_LOG_DONE: [AtomicBool; 4] = [
        AtomicBool::new(false), AtomicBool::new(false),
        AtomicBool::new(false), AtomicBool::new(false),
    ];
    let log_slot = (tag as usize) % 4;
    if !PROFILE_LOG_DONE[log_slot].swap(true, Ordering::Relaxed) {
        debug_log(&format!(
            "PROFILE: tag={} gc_a={:?} gc_b={:?} gc_tapjump={} pro_a={:?} pro_b={:?} pro_tapjump={}",
            tag,
            mapping.gc_a, mapping.gc_b, mapping.gc_tapjump,
            mapping.pro_a, mapping.pro_b, mapping.pro_tapjump,
        ));
    }

    Some(mapping)
}

/// Saved Controller pointers per npad (0..7). Captured from FIM hook's
/// controller_struct.controller during CSS (when FIM fires for all player_idx).
/// These survive into training mode because Controller objects are persistent.
static CONTROLLER_PTRS: [AtomicUsize; 8] = [
    AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0),
    AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0),
];

/// Called from FIM hook (every call, including CSS) to save the Controller
/// pointer for a given npad. This builds our npad → Controller mapping.
pub fn save_controller_for_npad(npad: u32, controller_addr: usize) {
    if (npad as usize) < CONTROLLER_PTRS.len() {
        let old = CONTROLLER_PTRS[npad as usize].swap(controller_addr, Ordering::Relaxed);
        // One-shot diagnostic: log the first time each npad gets a Controller.
        if old == 0 && controller_addr != 0 {
            debug_log(&format!(
                "CTRL_SAVED: npad={} addr={:#x}",
                npad, controller_addr
            ));
        }
    }
}

/// Also save Controller by FIM player_idx. This lets us find a Controller
/// even when we don't know its npad (e.g., P3 during training mode when
/// the panel npad offset is unreliable).
static CONTROLLER_BY_PIDX: [AtomicUsize; 8] = [
    AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0),
    AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0),
];

/// Save Controller pointer by FIM player_idx.
pub fn save_controller_for_player_idx(player_idx: i32, controller_addr: usize) {
    if player_idx >= 0 && (player_idx as usize) < CONTROLLER_BY_PIDX.len() {
        CONTROLLER_BY_PIDX[player_idx as usize].store(controller_addr, Ordering::Relaxed);
    }
}

/// Returns the saved Controller pointer for a given npad, or 0 if not saved.
pub fn get_controller_for_npad(npad: i32) -> usize {
    if npad >= 0 && (npad as usize) < CONTROLLER_PTRS.len() {
        CONTROLLER_PTRS[npad as usize].load(Ordering::Relaxed)
    } else {
        0
    }
}

/// Fallback: find any saved Controller that isn't P1's (npad 0).
/// Used when CONTROLLER_PTRS[entry_npad] is 0, meaning the panel npad
/// was wrong or FIM never fired for that specific npad.
pub fn find_non_p1_controller() -> usize {
    let p1_addr = CONTROLLER_PTRS[0].load(Ordering::Relaxed);

    // First try CONTROLLER_BY_PIDX — CSS player_idx=1 is the second
    // connected controller, which is P3 in a 2-controller setup.
    for pidx in 1..CONTROLLER_BY_PIDX.len() {
        let addr = CONTROLLER_BY_PIDX[pidx].load(Ordering::Relaxed);
        if addr != 0 && addr != p1_addr {
            return addr;
        }
    }

    // Fallback: search CONTROLLER_PTRS for any non-P1 controller.
    for npad in 1..CONTROLLER_PTRS.len() {
        let addr = CONTROLLER_PTRS[npad].load(Ordering::Relaxed);
        if addr != 0 && addr != p1_addr {
            return addr;
        }
    }

    0
}

/// Saved ControllerMappings per npad (0..7). Indexed by hardware controller ID
/// so the mapping follows the physical controller regardless of which player_idx
/// or entry_id it's associated with. Captured from FIM hook during CSS (and
/// updated each FIM call) so the profile data is available during training mode.
static mut SAVED_CTRL_MAPPINGS: [[u8; 0x50]; 8] = [[0u8; 0x50]; 8];
static SAVED_CTRL_MAPPINGS_VALID: [AtomicBool; 8] = [
    AtomicBool::new(false), AtomicBool::new(false),
    AtomicBool::new(false), AtomicBool::new(false),
    AtomicBool::new(false), AtomicBool::new(false),
    AtomicBool::new(false), AtomicBool::new(false),
];

/// Save a ControllerMapping for a hardware npad from the FIM hook.
/// Called every FIM call (including CSS) so mappings are captured before
/// training mode potentially drops them for non-standard entries.
pub unsafe fn save_ctrl_mapping(npad: u32, mapping: *const ControllerMapping) {
    if (npad as usize) < 8 && !mapping.is_null() {
        core::ptr::copy_nonoverlapping(
            mapping as *const u8,
            SAVED_CTRL_MAPPINGS[npad as usize].as_mut_ptr(),
            0x50,
        );
        SAVED_CTRL_MAPPINGS_VALID[npad as usize].store(true, Ordering::Relaxed);
    }
}

/// Returns a pointer to the saved ControllerMapping for a given npad, or null
/// if not yet captured. Use the entry's npad (from get_human_entry_npad) to
/// look up the correct profile.
pub unsafe fn get_saved_ctrl_mapping(npad: i32) -> *const ControllerMapping {
    if npad >= 0 && (npad as usize) < 8
        && SAVED_CTRL_MAPPINGS_VALID[npad as usize].load(Ordering::Relaxed)
    {
        SAVED_CTRL_MAPPINGS[npad as usize].as_ptr() as *const ControllerMapping
    } else {
        core::ptr::null()
    }
}

/// Called from dtm_set_cpu_controls AFTER call_original!.
/// `entry_id` is the entry this dtm_set_cpu_controls call is for, from its AI object.
/// For human entries: reads native FIM output from the input manager's output
/// array (populated by the dispatch loop after we set up valid controller slots).
/// For CPU entries: no change (AI output is kept).
/// Returns true if this is a human entry (caller should skip input_record).
pub unsafe fn inject_human_input(entry_id: i32, cmi: *mut ControlModuleInternal) -> bool {
    if entry_id < 1 || entry_id > 3 {
        return false;
    }

    if !is_human_entry(entry_id) {
        return false;
    }

    let input_mgr = INPUT_MGR_PTR.load(Ordering::Relaxed);
    if input_mgr == 0 {
        // Input manager not yet captured — zero ALL CMI fields to prevent AI autopilot.
        (*cmi).buttons = Buttons::empty();
        (*cmi).stick_x = 0.0;
        (*cmi).stick_y = 0.0;
        (*cmi).padding = [0.0; 2];
        (*cmi).unk = [0; 8];
        (*cmi).clamped_lstick_x = 0.0;
        (*cmi).clamped_lstick_y = 0.0;
        (*cmi).padding2 = [0.0; 2];
        (*cmi).clamped_rstick_x = 0.0;
        (*cmi).clamped_rstick_y = 0.0;
        return true;
    }

    // Read native FIM output from the input manager's output array.
    // The dispatch loop writes MappedInputs at input_mgr + 0x2B8 + player_idx * 8.
    // If FIM fired for this entry (we set up a valid slot), this contains correct
    // mapped input. If not (slot was invalid), the dispatch loop zeroed it —
    // which is also correct behavior (character stands still).
    let output_ptr = (input_mgr + 0x2B8 + entry_id as usize * 8) as *const MappedInputs;
    let mapped = core::ptr::read_volatile(output_ptr);
    write_mapped_inputs(cmi, mapped);
    true
}

/// Writes inputs to a fighter's control data, as a controller would.
pub unsafe fn write_mapped_inputs(cmi: *mut ControlModuleInternal, mapped: MappedInputs) {
    use crate::training::input_record::{STICK_CLAMP_MULTIPLIER, STICK_NEUTRAL};

    // Convert MappedInputs → CMI format.
    // Zero ALL fields to prevent AI-generated data from call_original! leaking
    // through unwritten fields (padding, unk[8], padding2). The unk field likely
    // contains previous-buttons / just-pressed flags that the game reads.
    (*cmi).buttons = mapped.buttons;
    (*cmi).stick_x = (mapped.lstick_x as f32) / (i8::MAX as f32);
    (*cmi).stick_y = (mapped.lstick_y as f32) / (i8::MAX as f32);
    (*cmi).padding = [0.0; 2];
    (*cmi).unk = [0; 8];

    let clamp_x = ((mapped.lstick_x as f32) * STICK_CLAMP_MULTIPLIER).clamp(-1.0, 1.0);
    let clamp_y = ((mapped.lstick_y as f32) * STICK_CLAMP_MULTIPLIER).clamp(-1.0, 1.0);
    (*cmi).clamped_lstick_x = if clamp_x.abs() >= STICK_NEUTRAL { clamp_x } else { 0.0 };
    (*cmi).clamped_lstick_y = if clamp_y.abs() >= STICK_NEUTRAL { clamp_y } else { 0.0 };
    (*cmi).padding2 = [0.0; 2];

    let rclamp_x = ((mapped.rstick_x as f32) * STICK_CLAMP_MULTIPLIER).clamp(-1.0, 1.0);
    let rclamp_y = ((mapped.rstick_y as f32) * STICK_CLAMP_MULTIPLIER).clamp(-1.0, 1.0);
    (*cmi).clamped_rstick_x = if rclamp_x.abs() >= STICK_NEUTRAL { rclamp_x } else { 0.0 };
    (*cmi).clamped_rstick_y = if rclamp_y.abs() >= STICK_NEUTRAL { rclamp_y } else { 0.0 };
}

// ---------------------------------------------------------------------------
// Profile button remapping for human entries
// ---------------------------------------------------------------------------

/// Converts an InputKind (from profile ControllerMapping) to the corresponding
/// Buttons flags. Includes _RAW variants where applicable so the game's
/// smash-input detection and hold logic work correctly.
fn input_kind_to_buttons(kind: InputKind) -> Buttons {
    match kind {
        InputKind::Attack => Buttons::ATTACK | Buttons::ATTACK_RAW,
        InputKind::Special => Buttons::SPECIAL | Buttons::SPECIAL_RAW | Buttons::SPECIAL_RAW2,
        InputKind::Jump => Buttons::JUMP,
        InputKind::Guard => Buttons::GUARD | Buttons::GUARD_HOLD,
        InputKind::Grab => Buttons::CATCH,
        InputKind::SmashAttack => Buttons::SMASH,
        InputKind::AppealHi => Buttons::APPEAL_HI,
        InputKind::AppealS => Buttons::APPEAL_SL,
        InputKind::AppealLw => Buttons::APPEAL_LW,
        InputKind::Unset => Buttons::empty(),
    }
}

/// Applies profile button remapping to FIM extra output for a human entry.
///
/// FIM's original produces default-mapped buttons (A→Attack, B→Special, etc.)
/// regardless of the player's profile. This function reads the raw hardware
/// button state from the Controller and rebuilds the logical button flags
/// using the entry's ControllerMapping from their profile.
///
/// Stick-derived flags (FLICK_JUMP, CSTICK_ON, JUMP_MINI) are preserved from
/// FIM's output since they don't depend on button remapping.
///
/// Also enforces the profile's tap-jump setting: if disabled, strips FLICK_JUMP.
pub unsafe fn apply_profile_button_remap(
    extra_out: &mut MappedInputs,
    controller: *const Controller,
    mapping: *const ControllerMapping,
) {
    if controller.is_null() || mapping.is_null() {
        return;
    }

    let raw = (*controller).current_buttons;
    let style = (*controller).style;
    let mapping = &*mapping;

    let mut buttons = Buttons::empty();
    let tapjump_enabled: bool;

    match style {
        ControllerStyle::GCController => {
            if raw.a() { buttons |= input_kind_to_buttons(mapping.gc_a); }
            if raw.b() { buttons |= input_kind_to_buttons(mapping.gc_b); }
            if raw.x() { buttons |= input_kind_to_buttons(mapping.gc_x); }
            if raw.y() { buttons |= input_kind_to_buttons(mapping.gc_y); }
            if raw.l() || raw.real_digital_l() {
                buttons |= input_kind_to_buttons(mapping.gc_l);
            }
            if raw.r() || raw.real_digital_r() {
                buttons |= input_kind_to_buttons(mapping.gc_r);
            }
            // GC Z button maps to ZR in the raw ButtonBitfield
            if raw.zl() || raw.zr() {
                buttons |= input_kind_to_buttons(mapping.gc_z);
            }
            if raw.dpad_up() { buttons |= input_kind_to_buttons(mapping.gc_dup); }
            if raw.dpad_down() { buttons |= input_kind_to_buttons(mapping.gc_ddown); }
            if raw.dpad_left() || raw.dpad_right() {
                buttons |= input_kind_to_buttons(mapping.gc_dlr);
            }
            tapjump_enabled = mapping.gc_tapjump;
        }
        _ => {
            // Pro Controller, Handheld, Dual Joycon, etc.
            if raw.a() { buttons |= input_kind_to_buttons(mapping.pro_a); }
            if raw.b() { buttons |= input_kind_to_buttons(mapping.pro_b); }
            if raw.x() { buttons |= input_kind_to_buttons(mapping.pro_x); }
            if raw.y() { buttons |= input_kind_to_buttons(mapping.pro_y); }
            if raw.l() { buttons |= input_kind_to_buttons(mapping.pro_l); }
            if raw.r() { buttons |= input_kind_to_buttons(mapping.pro_r); }
            if raw.zl() { buttons |= input_kind_to_buttons(mapping.pro_zl); }
            if raw.zr() { buttons |= input_kind_to_buttons(mapping.pro_zr); }
            if raw.dpad_up() { buttons |= input_kind_to_buttons(mapping.pro_dup); }
            if raw.dpad_down() { buttons |= input_kind_to_buttons(mapping.pro_ddown); }
            if raw.dpad_left() || raw.dpad_right() {
                buttons |= input_kind_to_buttons(mapping.pro_dlr);
            }
            tapjump_enabled = mapping.pro_tapjump;
        }
    }

    // Strip FLICK_JUMP if profile has tap-jump disabled
    if !tapjump_enabled {
        extra_out.buttons &= !Buttons::FLICK_JUMP;
    }

    // Preserve stick-derived flags from FIM's output (unaffected by button remap)
    let stick_flags = extra_out.buttons
        & (Buttons::FLICK_JUMP | Buttons::CSTICK_ON | Buttons::JUMP_MINI | Buttons::STOCK_SHARE);

    extra_out.buttons = buttons | stick_flags;
}

// ---------------------------------------------------------------------------
// BOMA address tracking (for diagnostic cross-referencing with p_data)
// ---------------------------------------------------------------------------

/// Saved BattleObjectModuleAccessor addresses per entry, for diagnostic
/// cross-referencing against dtm_set_cpu_controls p_data values.
static BOMA_FOR_ENTRY: [AtomicUsize; 4] = [
    AtomicUsize::new(0), AtomicUsize::new(0),
    AtomicUsize::new(0), AtomicUsize::new(0),
];

/// Called from once_per_frame_per_fighter to save each entry's module_accessor
/// address. This lets us match p_data values in dtm_set_cpu_controls against known
/// entry addresses.
pub unsafe fn track_boma_address(module_accessor: &mut BattleObjectModuleAccessor) {
    let entry_id =
        WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    if entry_id >= 0 && (entry_id as usize) < BOMA_FOR_ENTRY.len() {
        let addr = module_accessor as *mut _ as usize;
        let old = BOMA_FOR_ENTRY[entry_id as usize].swap(addr, Ordering::Relaxed);
        // Log once when addresses are first established.
        if old == 0 {
            debug_log(&format!(
                "BOMA: entry={} addr={:#x}",
                entry_id, addr
            ));
        }
    }
}

// ---------------------------------------------------------------------------
// Human/CPU entry tracking (set during clone_write, read by is_operation_cpu)
// ---------------------------------------------------------------------------

/// Tracks which entries were assigned as human at CSS.
/// Index = entry_id (0..3). Set by clone_write_hook, read by input_record's
/// dtm_set_cpu_controls hook to skip AI for human-controlled entries.
static CSS_ENTRY_IS_HUMAN: [AtomicBool; 4] = [
    AtomicBool::new(true),  // entry 0 (P1) always human
    AtomicBool::new(false), // entry 1
    AtomicBool::new(false), // entry 2
    AtomicBool::new(false), // entry 3
];

/// Reverse mapping: hardware npad → entry_id. Allows try_inject_human_input
/// to find the correct entry from the CMI's controller_index (which is the
/// hardware npad, not the entry_id). Index = npad (0..7), value = entry_id.
/// Set in clone_write_hook, -1 = unassigned.
static NPAD_TO_ENTRY: [AtomicI32; 8] = [
    AtomicI32::new(0),  // npad 0 → entry 0 (P1, default)
    AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1),
    AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1),
];

/// Returns true if the given entry was set as human at CSS.
pub fn is_human_entry(entry_id: i32) -> bool {
    if entry_id >= 0 && (entry_id as usize) < CSS_ENTRY_IS_HUMAN.len() {
        CSS_ENTRY_IS_HUMAN[entry_id as usize].load(Ordering::Relaxed)
    } else {
        false
    }
}

// ---------------------------------------------------------------------------
// FIM npad tracking (hardware controller → entry mapping)
// ---------------------------------------------------------------------------

/// Tracks the hardware npad (controller index) that FIM associates with each
/// player_idx/entry. Updated every FIM call so it's available at clone_write
/// time. Index = player_idx (0..3), value = npad_number.
static FIM_NPAD_FOR_ENTRY: [AtomicI32; 4] = [
    AtomicI32::new(0),
    AtomicI32::new(-1),
    AtomicI32::new(-1),
    AtomicI32::new(-1),
];

/// Called from the FIM hook (BEFORE the is_training_mode check) to record
/// which hardware npad is being used for each player_idx. This runs during
/// CSS too, so the mapping is available when clone_write fires.
pub fn track_fim_npad(player_idx: i32, npad: u32) {
    if player_idx >= 0 && (player_idx as usize) < FIM_NPAD_FOR_ENTRY.len() {
        FIM_NPAD_FOR_ENTRY[player_idx as usize].store(npad as i32, Ordering::Relaxed);
    }
}

// ---------------------------------------------------------------------------
// Phase 4: CPU2/CPU3 character selection
// ---------------------------------------------------------------------------
//
// FUN_7100678150 (Ghidra 1304, confirmed via GDB watchpoint 2026-02-25) is the
// FighterEntry factory called once per slot during training mode load:
//
//   FUN_7100678150(inner: *mut u8, entry_id: u32, init_data: *mut u8)
//
//   inner     = FighterManager inner struct (contains entry pointer array)
//   entry_id  = 0=Player, 1=CPU1, 2=CPU2, 3=CPU3
//   init_data = CSS init struct; fighter_kind at +0x18 (i32)
//
// The function allocates a new FighterEntry, copies init_data into it, then
// stores it at inner->entry[entry_id].  By overriding init_data[+0x18] before
// calling original we intercept the kind at creation time — no forced-death,
// no post-hoc patching, no crashes.
//
// The kind write takes effect the next time training mode is loaded.
// Changing the TUI setting mid-session requires exiting and re-entering
// training mode (acceptable "hitch").

/// Offset of the CSS setup function ($main + 0x1A20200).
/// Signature: fn(parent: *const u8, mode_params: *mut u8, data_buf: *const u8)
/// Reads mode_params to populate the CSS scene object:
///   mode_params+0x00  u32  game mode (0xB = Training)
///   mode_params+0x08  u32  min/initial slot count → scene+0x17C
///   mode_params+0x0C  u32  max player count       → scene+0x180
/// Patching +0x0C from 2→4 before the original runs allows P3/P4 to join.
/// Confirmed: 13.0.4 real Switch hardware via GDB watchpoint trace.
const OFFSET_CSS_SETUP: usize = 0x1A20200;

/// Offset of the CSS panel layout function ($main + 0x1A26200).
/// Signature: fn(scene: *mut u8, slot_count: u32, arg2: u32)
/// Called from css_setup to position CSS slot panels via layout animations.
/// Switches on scene+0x16C (game mode):
///   - Mode 0x6: plays `lct_panel_set_N` animations to position N panels
///   - Mode 0xB (Training): sets w22=0, then `cbz w22` SKIPS all panel positioning
/// Training mode panels stay at their default 2-slot positions because the layout
/// code never fires. Fix: temporarily change mode from 0xB→0x6 so panels get positioned.
/// 1301: FUN_7101a25700, 1304: +0xB00 delta.
const OFFSET_CSS_PANEL_LAYOUT: usize = 0x1A26200;

/// Functions the mod hooks that another plugin also hooks. ssbu-online-deluxe hooks the panel layout.
const SHARED_HOOK_OFFSETS: [usize; 1] = [OFFSET_CSS_PANEL_LAYOUT];

/// See `hook_stub::make_relocatable`. Call while plugins load.
pub unsafe fn make_shared_hooks_relocatable() {
    for offset in SHARED_HOOK_OFFSETS {
        crate::common::hook_stub::make_relocatable(offset);
    }
}

/// Offset of the `ldr w19, [x20]` instruction inside the CSS restoration loop.
/// This instruction loads the controller slot from the second BSS array entry.
/// If the value is -1 (0xFFFFFFFF), the loop takes an alternate path that
/// restores the panel as CPU instead of human.
///
/// Our inline hook writes the saved controller slot to [X20] just before
/// this load executes, so human entries get restored correctly.
///
/// Registers at this point:
///   X20 = second BSS array entry pointer (stride 0x240)
///   X21 = loop index (0-based, = entry_index)
///   X25 = scene object
const OFFSET_CSS_RESTORE_LOOP: usize = 0x1843144;

/// Offset of the `cmp x21, x23` instruction at the restoration loop's back-edge.
/// The loop increments X21, then compares to X23 and branches back if not equal.
/// X23 holds the loop bound (normally 2 for training mode). We hook this to
/// override X23 so the loop processes all 4 entries.
///
/// GDB-confirmed register state at this point:
///   X21 = loop counter (already incremented)
///   X23 = loop bound (restored to 2 from stack, clobbering any earlier override)
const OFFSET_CSS_RESTORE_LOOP_BOUND: usize = 0x1843A00;

/// Offset of FUN_7100678150 from the .text base ($main).
/// Confirmed: 13.0.4 real Switch hardware.
const OFFSET_CREATE_FIGHTER_ENTRY: usize = 0x678150;

/// Offset of FUN_710066dcf0 (css_confirm_per_player): per-player character confirmation.
/// Writes fighter_id to PlayerInfo, loads fighter resources via process_player_infos.
/// 1301: 0x66dcd0, 1304: +0x20 delta.
const OFFSET_CSS_CONFIRM: usize = 0x66dcf0;

/// Offset of FUN_710066ded0: CSS char-list resource loader.
/// Signature: fn(css_list_head: *mut LinkedList, sel: *const SelStruct)
/// Allocates a PlayerInfo node, fills it from the 0x20-byte selection struct
/// (fighter_kind at [0..4], rest zeros/costume), calls process_player_infos,
/// and inserts it into the CSS char list with mutex + deduplication.
/// 13.0.4: confirmed offset, called from unanalyzed training-mode CSS callers at
/// 0x710156f8e0 and 0x71015712f0 (in the same 0x7101560000+ address range).
const OFFSET_LOAD_FIGHTER_VIA_CSS: usize = 0x66ded0;

/// Offset of FUN_71017e88d0: builds a resource path string for a given fighter
/// kind and resource type. Called with type_id=0x13 immediately before
/// FUN_71002c9900 (Lua AI init) for each fighter entry in FUN_710064f820.
/// 13.0.5: 0x17e8890 (same code, moved -0x40).
static OFFSET_LUA_AI_PATH_BUILDER: LazyLock<usize> = LazyLock::new(|| by_version(0x17e88d0, 0x17e8890));

/// Offset of FUN_71002c9900: Lua AI agent init (~9 900 LOC switch on fighter_kind).
/// Crashes with PC=0 when the override character's NSS isn't loaded because
/// the character-specific GOT trampoline is null.
const OFFSET_LUA_AI_INIT: usize = 0x2c9900;

/// Offset of FUN_710064f820: Lua AI orchestrator — iterates all fighter entries
/// and runs AI think (path_builder → ai_init → vtable tick) per entry per frame.
/// Hooking here lets us skip the entire AI pipeline for human-controlled entries.
const OFFSET_LUA_AI_ORCHESTRATOR: usize = 0x64f820;

/// Offset of FUN_7100658af0 (fighter_ai_init, 13.0.4): one-shot AI agent creation.
/// Called once per training mode load when struct+0x4150 == 0.
/// Creates Lua AI agents, loads character scripts, sets rank.
/// +0x28 = agent count, +0x18 = fighter_kind array, +0x4178 = agent ptr array.
/// 13.0.1: 0x658ad0, 13.0.4: 0x658af0 (delta +0x20).
const OFFSET_FIGHTER_AI_INIT: usize = 0x658af0;

/// Offset of FUN_7101788260 (clone_write): writes ui_chara hash + fighter_kind to .bss.
/// Training mode transition calls this 3x with the SAME config buffer (from CPU1),
/// cloning CPU1's character to entries 1, 2, 3. Hook: for entries 2/3, replace
/// config[0x88] with the correct hash read from CSS panel objects.
/// 13.0.5: 0x17880c0 (same code except PC-relative targets).
static OFFSET_CLONE_WRITE: LazyLock<usize> = LazyLock::new(|| by_version(0x1788260, 0x17880c0));

/// Offset of set_panel_type ($main + 0x1A028B0).
/// Signature: fn(panel: *mut u8, panel_type: i32)
/// Types: 0=human, 1=CPU, 2/3=disabled.
/// Properly transitions a CSS panel between states: updates is_cpu field (panel+0x1F8),
/// refreshes sub-objects (panel+0x5E8), triggers visual update (panel color/name),
/// and for type=0 (human) handles tag/profile setup via virtual call through panel+0x1B0.
/// Confirmed via GDB hardware watchpoint on panel+0x1F8 during manual CPU→human switch.
const OFFSET_SET_PANEL_TYPE: usize = 0x1A028B0;

/// Offset of make_panel_human ($main + 0x1A1CF90).
/// Signature: fn(scene, panel_vec_entry, vectorA_entry, arg3: u32, arg4: u32)
///   arg3 = 1 during natural join (Start press), arg4 = 0.
/// Full human join flow: calls set_panel_type(panel, 0) internally, plus creates
/// cursor (hand), token (medal), controller binding, and tag/profile setup.
/// GDB-confirmed: this is the function called when pressing Start to join a CPU slot.
const OFFSET_MAKE_PANEL_HUMAN: usize = 0x1A1CF90;

/// Offset of the state_toggle_handler ($main + 0x1A1DBF0).
/// Signature: fn(scene: *mut u8, vec_entry: *mut u8, new_type: u32)
/// Properly transitions a panel between states including hash, token, level, etc.
const OFFSET_STATE_TOGGLE: usize = 0x1A1DBF0;

/// Offset of FUN_71032d0280: CSS medal (token) color setup.
/// Signature: fn(medal_mgr: *mut u8, medal_idx: u32, player_idx: u32,
///               player_type: u32, team_color: i32, display_data: u32)
/// Called during CSS panel init. team_color = -1 for no team, 0-3 for team color.
/// When team_color != -1: applies "team_color_%d" animation (team_color+1).
/// Also checks per-medal type field at +0x14 (stride 0x130): 1 = team medal appearance.
/// 13.0.5: 0x32D0830 (same code, moved +0x5b0).
static OFFSET_CSS_MEDAL_COLOR: LazyLock<usize> = LazyLock::new(|| by_version(0x32D0280, 0x32D0830));

/// Offset of FUN_71032d28cc: CSS hand (cursor) color setup.
/// Signature: fn(hand_struct: *mut u8, player_idx: u32, player_type: u32, team_color: i32)
/// When team_color != -1: applies "team_color_%d" animation (team_color+1).
/// 13.0.5: 0x32D2E7C (same code except PC-relative targets).
static OFFSET_CSS_HAND_COLOR: LazyLock<usize> = LazyLock::new(|| by_version(0x32D28CC, 0x32D2E7C));

/// Offset of FUN_71002c5cf0, called from AI code on MainThread (lua_ai_init and one other caller; on 13.0.5
/// a hardware breakpoint on it never fired on the character select). Signature: fn(param_1: *mut u8).
const OFFSET_GAME_TICK: usize = 0x2C5CF0;

/// Deferred P2 state toggle: set by the draw hook (X to solo), consumed by apply_deferred_p2_toggle on the
/// character select's MainThread update (state_toggle crashes from the draw hook thread).
/// false = nothing pending, true = call state_toggle(scene, vec_entry_p2, 1).
static DEFERRED_P2_TOGGLE: AtomicBool = AtomicBool::new(false);

/// Offset of the game's Team Battle switch (Smash mode's "Solo Battle / Team Battle" banner calls it).
/// Signature: fn(scene: *mut u8, on: u32, reassign: u32)
/// Writes scene+0x169, hands out teams when `reassign` is set, copies scene+0x169 into every panel's
/// flag-visible byte (panel+0x6BB) and redraws the panels. With it on, A on a panel's team flag cycles that
/// panel's team (PANEL_TEAM) red -> blue -> green -> yellow -> red, from any player's hand. Same address and
/// prologue in 13.0.4 and 13.0.5. SSBU Reversing Agent docs/TEAM_BATTLE.md (confirmed on 13.0.5 hardware).
const OFFSET_SET_TEAM_BATTLE: usize = 0x1A2A270;

/// Panel field: the panel's team. -1 none, 0 red, 1 blue, 2 green, 3 yellow (TEAM_COLORS' order).
const PANEL_TEAM: usize = 0x1FC;

/// Deferred native Team Battle switch, consumed by css_scene_update_hook on MainThread (the switch redraws
/// panels and plays animations). -1 = nothing pending, 0 = off, 1 = on.
static DEFERRED_TEAM_BATTLE: AtomicI32 = AtomicI32::new(-1);

/// Offset of the character select scene's per-frame update (MainThread, x0 = scene; called through a
/// member-function thunk at 0x1A2B540 that passes four more integer arguments). Smash mode's banner press calls
/// the Team Battle switch from inside it. game_tick_hook doesn't run on the character select on 13.0.5 (its
/// function is only called from AI code; checked with a hardware breakpoint), so the character select's
/// MainThread work runs here. Same thunk and prologue in 13.0.4 and 13.0.5.
const OFFSET_CSS_SCENE_UPDATE: usize = 0x1A2B570;

/// Scene the native Team Battle is on for. Panel teams are read back into TEAM_COLORS only for this
/// scene: before the switch the panels hold the game's own defaults, not the mod's pairing.
static TEAM_BATTLE_SCENE: AtomicUsize = AtomicUsize::new(0);

/// One-shot flag: set by clone_write_hook (entry 0), consumed by game_tick_hook.
/// Signals that fi_data+0x2C must be written before the first render pass.
static OUTLINE_INIT_PENDING: AtomicBool = AtomicBool::new(false);

/// One-shot flag: set by css_restore_loop_hook, consumed by css_btn_rule_draw.
/// Signals that saved CPU levels should be written to panels after the game's
/// CSS restoration loop finishes (which resets P3/P4 levels to default).
static DEFERRED_CPU_LEVEL_RESTORE: AtomicBool = AtomicBool::new(false);

/// Offset of FUN_7101db1910 (btn_rule handler): manages the Solo/Team toggle
/// button on the CSS. Reads scene_obj+0x44d as a transient "press in progress"
/// flag; returns 1 when the toggle animation completes.
const OFFSET_BTN_RULE_HANDLER: usize = 0x1db1910;

/// Offset of resolve_ui_chara_hash_to_kind (FUN_7103262130): resolves a ui_chara
/// hash to fighter_kind via binary search. Returns kind (i32) or -1/0x77 on failure.
/// 13.0.5: 0x32626e0 (the function changed; all 40 checked callers call it there).
static OFFSET_RESOLVE_HASH_TO_KIND: LazyLock<usize> = LazyLock::new(|| by_version(0x3262130, 0x32626e0));

/// Offset of check_char_availability (FUN_7103262710). Despite the name it reads ui_chara_db's static `fighter_type`
/// (TAIGA-1-US-189, checked against ParamLabels and ui_chara_db.prc): 0 normal, 1 both (has an echo: Samus, Peach,
/// Marth, Roy, Pit, Ryu, Simon), 2 closed (the Mii 'all' entry), 3 opened (an echo), 4 none. Not ownership: that is
/// dlc_owned.rs.
/// 13.0.5: 0x3262cc0 (the function changed; all 7 callers call it there).
static OFFSET_CHECK_CHAR_AVAILABILITY: LazyLock<usize> = LazyLock::new(|| by_version(0x3262710, 0x3262cc0));

/// BSS root for the game's resource/character database manager.
/// DAT_710532e730 → *(+8) → inner; *(inner+0x168) = hash DB struct pointer.
/// 13.0.5: 0x532f730 (the callers of check_char_availability load it there).
static CHAR_DB_ROOT_BSS: LazyLock<usize> = LazyLock::new(|| by_version(0x532e730, 0x532f730));

/// Team mode flag — persists across training resets, toggled at CSS.
/// true = Team Battle, false = Solo Battle (default).
static TEAM_MODE: AtomicBool = AtomicBool::new(false);
pub(crate) mod hook_owner;
// Serialize selection and practice changes through the last instruction swap.
static PRACTICE_HOOKS: std::sync::Mutex<bool> = std::sync::Mutex::new(false);

/// Address of the vanilla team battle flag byte in .bss.
/// DAT_71052c41e8 — read by app::global_parameter::is_team_battle().
/// 13.0.5: 0x52c51e8.
static TEAM_BATTLE_FLAG_BSS: LazyLock<usize> = LazyLock::new(|| by_version(0x52c41e8, 0x52c51e8));

/// Address of the vanilla team attack rule byte in .bss, 0x24 before the team battle byte. Read by
/// app::global_parameter::is_team_battle_and_team_attack() (0x15cfdd0, both versions, the Lua binding) and
/// copied into the match's rule data at match start (main+0x1345324). Training leaves it 0 (read on 13.0.5
/// hardware). It doesn't decide hits here (set_cpu_hit_team's hit teams do: hits landed on teammates with it 0
/// or 1); it is set to match the Team Attack option for the game code and scripts that ask for it.
static TEAM_ATTACK_FLAG_BSS: LazyLock<usize> = LazyLock::new(|| by_version(0x52c41c4, 0x52c51c4));

/// Diagnostic: periodic state_toggle timer for P2. Non-zero = active, counts frames.
static P2_TOGGLE_TIMER: AtomicU32 = AtomicU32::new(0);

pub fn is_team_mode() -> bool {
    TEAM_MODE.load(Ordering::Relaxed) || crate::arena_probe::training_active()
}

// Experimental Arena bridge: CSS never ran the Doubles Training setup.
// Do not invent local hardware mappings for the remote human.
pub fn prepare_arena_training() {
    for i in 0..4 {
        CSS_ENTRY_IS_HUMAN[i].store(i<2, Ordering::Relaxed);
        TEAM_COLORS[i].store(if i<2 {0}else{1}, Ordering::Relaxed);
    }
    invalidate_hit_teams();
}

fn store_team_mode(team: bool) {
    let practice = PRACTICE_HOOKS.lock().unwrap();
    if !*practice {
        TEAM_MODE.store(team, Ordering::Relaxed);
        route_hooks(team);
    }
}

/// Borrow shared hooks without changing the offline Team/Solo selection.
pub(crate) fn practice_hooks(active: bool) {
    if !crate::common::coexist::is_active() {
        return;
    }
    let mut current = PRACTICE_HOOKS.lock().unwrap();
    if active {
        crate::common::coexist::arena_layouts(true);
    }
    if let Some(ours) = hook_owner::transition(&mut current, active, TEAM_MODE.load(Ordering::Relaxed)) {
        route_hooks(ours);
    }
}

/// Solo polls directly once our input hook stops collecting controller pointers.
fn route_hooks(ours: bool) {
    crate::common::coexist::set_ours(ours);
    if !ours && crate::common::coexist::is_active() {
        for ptr in CONTROLLER_PTRS.iter() {
            ptr.store(0, Ordering::Relaxed);
        }
    }
}

/// Whether two entries are on the same team (team mode only; their team colors).
pub fn are_teammates(a: i32, b: i32) -> bool {
    is_team_mode()
        && (0..4).contains(&a)
        && (0..4).contains(&b)
        && TEAM_COLORS[a as usize].load(Ordering::Relaxed) == TEAM_COLORS[b as usize].load(Ordering::Relaxed)
}

fn team_outlines_enabled() -> bool {
    read_with(&MENU, |m| m.team_outlines) == OnOff::ON
}

fn team_attack_enabled() -> bool {
    read_with(&MENU, |m| m.team_attack) == OnOff::ON
}

/// Keep vanilla is_team_battle() in sync with our TEAM_MODE flag.
/// Always set when team mode is active — the flag controls the INT_ARRAY
/// color mapping in get_team_color(), which is needed by smoke trails,
/// HUD elements, and all other effect systems (10+ callers).
/// Outline *colors* are separately controlled by set_outline_team_color
/// writing fi_data+0x2C, gated on team_outlines_enabled().
/// Also sets the team attack rule from the Team Attack menu option: with team battle on, teammates can hit each
/// other only when it is on (competitive doubles). Same-team footstools stay blocked by
/// change_status_req_script_hook either way.
/// Called once per frame from once_per_frame_per_fighter (entry 0).
pub unsafe fn sync_team_battle_flag() {
    let text_base = skyline::hooks::getRegionAddress(
        skyline::hooks::Region::Text,
    ) as usize;
    let team_mode = is_team_mode();
    let flag_ptr = (text_base + *TEAM_BATTLE_FLAG_BSS) as *mut u8;
    let attack_ptr = (text_base + *TEAM_ATTACK_FLAG_BSS) as *mut u8;
    save_game_team_bytes(attack_ptr, flag_ptr);
    core::ptr::write_volatile(flag_ptr, team_mode as u8);
    // Arena practice keeps the room's own team attack rule; only Team Training sets it from the menu.
    if !crate::arena_probe::training_active() {
        core::ptr::write_volatile(attack_ptr, (team_mode && team_attack_enabled()) as u8);
    }
}

// ---------------------------------------------------------------------------
// Background nn::hid polling thread
// ---------------------------------------------------------------------------
//
// nn::hid::GetNpadFullKeyState crashes when called from the draw/render
// thread. To get controller input during CSS (where FIM hasn't fired yet),
// we spawn a background thread that polls nn::hid every ~16ms and stores
// the result in atomics. The draw hook reads these atomics for team toggle
// and color cycling.

/// Current button bitmask from the background hid polling thread.
static HID_POLL_CURRENT: AtomicU64 = AtomicU64::new(0);

/// Whether the hid polling thread has been started.
static HID_POLL_STARTED: AtomicBool = AtomicBool::new(false);

/// The buttons held on any of this console's controllers, from the background hid polling thread (started on the first
/// call). For a select's own controls (the Arena select's CPU panel toggle, TAIGA-1-US-197).
pub(crate) fn hid_buttons() -> u64 {
    ensure_hid_poll_thread();
    HID_POLL_CURRENT.load(Ordering::Relaxed)
}
pub(crate) const HID_BUTTON_X: u64 = HID_X;

/// Start the background hid polling thread (idempotent — only starts once).
fn ensure_hid_poll_thread() {
    if HID_POLL_STARTED.swap(true, Ordering::SeqCst) {
        return; // already running
    }
    std::thread::spawn(|| unsafe {
        // Buffer must be >= 0x100 (matching HDR's approach).
        let mut buf = [0u8; 0x100];
        loop {
            // Poll all NpadIds (0-7) via FullKey, plus handheld via
            // GetNpadHandheldState (FullKey doesn't return data for 0x20).
            let mut combined: u64 = 0;
            for npad_id in 0..8i32 {
                skyline::nn::hid::GetNpadFullKeyState(
                    buf.as_mut_ptr() as _,
                    &npad_id as *const _ as _,
                );
                let buttons = core::ptr::read_volatile(buf.as_ptr().add(0x08) as *const u64);
                combined |= buttons;
            }
            // Handheld (attached Joy-Cons): same struct layout, Buttons at +0x08.
            let handheld_id = 0x20u32;
            skyline::nn::hid::GetNpadHandheldState(
                buf.as_mut_ptr() as _,
                &handheld_id as *const _ as _,
            );
            let buttons = core::ptr::read_volatile(buf.as_ptr().add(0x08) as *const u64);
            combined |= buttons;
            HID_POLL_CURRENT.store(combined, Ordering::Relaxed);
            // ~60fps polling (16ms = 16_000_000 ns)
            std::thread::sleep(std::time::Duration::from_millis(16));
        }
    });
}

/// Read a material's current white or black ResColor, handling both byte and float storage.
#[cfg(feature = "doubles_ui_diagnostics")]
unsafe fn read_material_color(material: &Material, color_type: MaterialColorType) -> ResColor {
    let (flag_bit, idx) = if color_type == MaterialColorType::BlackColor {
        (MaterialFlags::BlackColorFloat as u8, 0usize)
    } else {
        (MaterialFlags::WhiteColorFloat as u8, 1usize)
    };
    if material.m_flag & (1 << flag_bit) != 0 {
        // Float storage — values are in 0..255 range
        let pp = material.m_colors.p_float_color;
        let p = *pp.add(idx);
        ResColor {
            r: (*p.add(0)) as u8,
            g: (*p.add(1)) as u8,
            b: (*p.add(2)) as u8,
            a: (*p.add(3)) as u8,
        }
    } else {
        // Byte storage
        let c = material.m_colors.byte_color[idx];
        ResColor { r: c[0], g: c[1], b: c[2], a: c[3] }
    }
}

/// Get the Material of a Picture pane (Pane+0xD8 via as_picture), or null.
/// Every cached-pane tint goes through this: a null material here crashed
/// Quit Training on 13.0.5 (Data Abort at 0x49, the material's m_flag).
unsafe fn picture_material(pane: *mut Pane) -> *mut Material {
    if pane.is_null() { return core::ptr::null_mut(); }
    (&mut *pane).as_picture().material
}


/// Poll controller for the team mode toggle during CSS.
/// Called from css_btn_rule_draw (draw hook) during CSS only.
///
/// Controls:
///   X              — toggle Team/Solo mode
///   A on a flag    — cycle that panel's team (R→B→G→Y→R). This is the game's own Team Battle flag:
///                    turning team mode on switches the game's Team Battle on (DEFERRED_TEAM_BATTLE), and
///                    sync_team_colors_from_panels copies each panel's team into TEAM_COLORS.
///
/// Reads buttons from the background hid polling thread (works on cold boot).
/// Falls through to Controller.just_down when available (after first training
/// session) for lower-latency input.
unsafe fn poll_css_team_toggle() {
    // Cooldown prevents multi-fire from draw hook calling multiple times per frame.
    static COOLDOWN: AtomicU32 = AtomicU32::new(0);
    let cd = COOLDOWN.load(Ordering::Relaxed);
    if cd > 0 {
        COOLDOWN.store(cd - 1, Ordering::Relaxed);
        return;
    }

    // Previous buttons for edge detection (maintained by draw hook, not bg thread).
    static DRAW_PREV: AtomicU64 = AtomicU64::new(0);

    // Check ALL controllers (any connected controller can toggle).
    let mut just_x = false;
    let mut any_controller = false;

    for npad in 0..CONTROLLER_PTRS.len() {
        let ctrl_addr = CONTROLLER_PTRS[npad].load(Ordering::Relaxed);
        if ctrl_addr != 0 {
            any_controller = true;
            let c = &*(ctrl_addr as *const Controller);
            just_x |= c.just_down.x();
        }
    }

    if !any_controller {
        // Background thread nn::hid polling — works on cold boot.
        ensure_hid_poll_thread();
        let current = HID_POLL_CURRENT.load(Ordering::Relaxed);
        let prev = DRAW_PREV.swap(current, Ordering::Relaxed);
        let just = current & !prev;
        just_x = just & HID_X != 0;
    }

    // A on the title banner (title_banner_press_hook) does what X does.
    if TITLE_BANNER_PRESSED.swap(false, Ordering::Relaxed) {
        just_x = true;
    }

    // X button: toggle team mode + re-layout CSS panels.
    if just_x {
        COOLDOWN.store(10, Ordering::Relaxed);
        css_toggle_team_mode();
    }
}

/// Team/Solo on the Training character select: what X does (poll_css_team_toggle), and the partner test's automatic
/// doubles set-up (auto_doubles_css_step). Runs in the draw hook, as the X press does.
unsafe fn css_toggle_team_mode() {
    css_toggle_team_mode_with(TEAM_DEFAULT_SLOTS)
}

/// `css_toggle_team_mode` opening `team_slots` panels when it switches to Team (the partner test's set-up keeps 4: its fights
/// were planned with player 4 an empty panel).
unsafe fn css_toggle_team_mode_with(team_slots: u32) {
    {
        let new_val = !TEAM_MODE.load(Ordering::Relaxed);
        store_team_mode(new_val);
        let scene = CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed);
        let orig_addr = PANEL_LAYOUT_ORIG_FN.load(Ordering::Relaxed);
        if scene != 0 && orig_addr != 0 {
            let scene_ptr = scene as *mut u8;
            let mode_ptr = scene_ptr.add(0x16C) as *mut u32;
            let arg2 = PANEL_LAYOUT_LAST_ARG2.load(Ordering::Relaxed);
            // Set mode byte and re-invoke the original layout function directly.
            // 0x6 = smash-like (team flags visible), 0xB = training CSS mode.
            let new_mode: u32 = if new_val { 0x6 } else { 0xB };
            let new_slots: u32 = if new_val { team_slots } else { 2 };
            // Read the OLD visible slot count before changing anything.
            // css_panel_layout uses the difference between X1 (old count)
            // and scene+0x160 (new count) to tear down / set up slots.
            let old_slots = core::ptr::read_volatile(
                scene_ptr.add(0x160) as *const u32
            );
            // Write the NEW visible slot count to scene+0x160 first,
            // then pass the OLD count as X1 — matching the game's reduce
            // button behavior (GDB-confirmed).
            type PanelLayoutFn = unsafe extern "C" fn(*mut u8, u32, u32);
            let orig_fn: PanelLayoutFn = core::mem::transmute(orig_addr);
            if new_val {
                // Expanding to teams: 2 -> `team_slots` shown, up to 4 allowed (the game's add button for a 4th).
                core::ptr::write_volatile(scene_ptr.add(0x160) as *mut u32, new_slots);
                core::ptr::write_volatile(scene_ptr.add(0x180) as *mut u32, 4);
                core::ptr::write_volatile(mode_ptr, new_mode);
                orig_fn(scene_ptr, old_slots, 1);
                cache_panel_ptrs(scene_ptr);
                // Mark P2/P3/P4 eligible for controller takeover
                // (panel+0x1C0 = 1, GDB-confirmed gate).
                for i in 1..4 {
                    let panel = CSS_PANEL_PTRS[i].load(Ordering::Relaxed);
                    if panel != 0 {
                        core::ptr::write_volatile((panel as *mut u8).add(0x1C0), 1u8);
                    }
                }
                // The game's Team Battle: its flags, and A on a flag to change team.
                DEFERRED_TEAM_BATTLE.store(1, Ordering::Relaxed);
                if new_slots >= 3 {
                    default_p3_cpu();
                }
            } else {
                // Collapsing to solo: reduce to 1 first so css_panel_layout
                // tears down P2's cursor/token via its built-in cleanup,
                // then expand back to 2 for a fresh P2 CPU slot.
                // Step 1: Reduce 4→1 (tears down P2, P3, P4 with cursor cleanup).
                core::ptr::write_volatile(scene_ptr.add(0x160) as *mut u32, 1);
                core::ptr::write_volatile(mode_ptr, 0x6u32); // keep smash mode for teardown
                orig_fn(scene_ptr, old_slots, 1);
                // Step 2: Expand 1→2 (adds fresh P2 slot).
                core::ptr::write_volatile(scene_ptr.add(0x160) as *mut u32, 2);
                core::ptr::write_volatile(scene_ptr.add(0x180) as *mut u32, 2);
                core::ptr::write_volatile(mode_ptr, new_mode); // now set training mode
                orig_fn(scene_ptr, 1, 1);
                cache_panel_ptrs(scene_ptr);
                // Lock P2 against controller takeover in solo mode.
                let p2 = CSS_PANEL_PTRS[1].load(Ordering::Relaxed);
                if p2 != 0 {
                    core::ptr::write_volatile((p2 as *mut u8).add(0x1C0), 0u8);
                }
                // Defer P2 init to MainThread via game_tick hook.
                // state_toggle must run on MainThread (crashes from TaskWorker).
                DEFERRED_P2_TOGGLE.store(true, Ordering::Relaxed);
                DEFERRED_TEAM_BATTLE.store(0, Ordering::Relaxed);
            }
            debug_log(&format!(
                "CSS team toggle: team_mode={}, mode={:#x}, old_slots={}, new_slots={}",
                new_val, new_mode, old_slots, new_slots
            ));
        } else {
            debug_log(&format!("CSS team toggle: team_mode={} (no scene/orig)", new_val));
        }
    }
}

/// Runs a pending native Team Battle switch (DEFERRED_TEAM_BATTLE) on MainThread. Before switching on it
/// writes TEAM_COLORS into the panels and passes reassign = 0, so the game keeps the mod's pairing instead of
/// handing out its own (P1/P2 red, P3/P4 blue). The game still moves the second of exactly two active players
/// to the next team if both are on the same one, as Smash mode does.
unsafe fn apply_deferred_team_battle() {
    let on = DEFERRED_TEAM_BATTLE.swap(-1, Ordering::Relaxed);
    if on < 0 {
        return;
    }
    let scene = CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed);
    if scene == 0 {
        return;
    }
    if on == 1 {
        for i in 0..4 {
            let panel = CSS_PANEL_PTRS[i].load(Ordering::Relaxed);
            if panel != 0 {
                let team = TEAM_COLORS[i].load(Ordering::Relaxed) as i32;
                core::ptr::write_volatile((panel as *mut u8).add(PANEL_TEAM) as *mut i32, team);
            }
        }
    }
    let text = skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize;
    type SetTeamBattleFn = unsafe extern "C" fn(*mut u8, u32, u32);
    let set_team_battle: SetTeamBattleFn = core::mem::transmute(text + OFFSET_SET_TEAM_BATTLE);
    set_team_battle(scene as *mut u8, on as u32, 0);
    TEAM_BATTLE_SCENE.store(if on == 1 { scene } else { 0 }, Ordering::Relaxed);
    debug_log(&format!("game_tick: native team battle {}", on == 1));
}

/// Copies each panel's team (the game's, changed by A on the panel's flag) into TEAM_COLORS, which the hit
/// teams, outlines, medals and hand colours read. Every frame on the character select once the native Team
/// Battle is on for it.
unsafe fn sync_team_colors_from_panels() {
    let scene = CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed);
    if scene == 0 || TEAM_BATTLE_SCENE.load(Ordering::Relaxed) != scene || !is_team_mode() {
        return;
    }
    let mut changed = 0u32;
    for i in 0..4 {
        let panel = CSS_PANEL_PTRS[i].load(Ordering::Relaxed);
        if panel == 0 {
            continue;
        }
        let team = core::ptr::read_volatile((panel as *const u8).add(PANEL_TEAM) as *const i32);
        if !(0..4).contains(&team) {
            continue;
        }
        if TEAM_COLORS[i].swap(team as u32, Ordering::Relaxed) != team as u32 {
            changed |= 1 << i;
        }
    }
    if changed != 0 {
        invalidate_hit_teams();
        DEFERRED_COLOR_REFRESH.fetch_or(changed, Ordering::Relaxed);
        debug_log(&format!("CSS team colors from panels: {:?}",
            core::array::from_fn::<u32, 4, _>(|i| TEAM_COLORS[i].load(Ordering::Relaxed))));
    }
}

/// Set by lua_ai_path_hook when it detects that the upcoming FUN_71002c9900
/// call is for an override character whose NSS module is not loaded.
/// Consumed (cleared) immediately by lua_ai_init_hook.
static SKIP_NEXT_LUA_AI_INIT: AtomicBool = AtomicBool::new(false);

/// Fighter kind captured from CSS confirm for each player slot.
/// Written by css_confirm_hook, read by create_fighter_entry_hook.
/// -1 = not confirmed (slot unused at CSS).
/// Reset to -1 by css_setup_hook when CSS is entered.
static CSS_CONFIRMED_KINDS: [AtomicI32; 8] = [
    AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1),
    AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1),
];

/// Fighter kind derived from the CSS panel hash during clone_write.
/// For entries 2/3, the game's css_confirm doesn't properly track P3/P4's
/// selections for special characters (Pokemon Trainer returns 0 instead of
/// the correct kind). clone_write fires first and has access to the correct
/// panel hash, so we derive the fighter_kind here and use it as an override
/// in create_fighter_entry_hook.
/// -1 = not set (use CSS_CONFIRMED_KINDS as fallback).
static CLONE_WRITE_KINDS: [AtomicI32; 4] = [
    AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1),
];

fn reset_css_confirmed_kinds() {
    for kind in &CSS_CONFIRMED_KINDS {
        kind.store(-1, Ordering::Relaxed);
    }
    for kind in &CLONE_WRITE_KINDS {
        kind.store(-1, Ordering::Relaxed);
    }
    for kind in &RANDOM_PICKED_KIND {
        kind.store(-1, Ordering::Relaxed);
    }
    // Reset RNG so it reseeds from new panel pointers on next CSS session.
    RNG_STATE.store(0, Ordering::Relaxed);
}

/// Extract the ui_chara db_index from a ui_chara hash.
/// Hash format: (0xC1 << 56) | (db_index << 40) | hash40("ui_chara_xxx")
/// Returns the db_index (typically 0-91), or -1 if the hash is invalid.
fn db_index_from_hash(hash: u64) -> i32 {
    if (hash & 0xFF00000000000000) != 0xC100000000000000 {
        return -1;
    }
    ((hash >> 40) & 0xFFFF) as i32
}

/// Derive the fighter_kind for character creation from a ui_chara db_index.
/// Returns -1 for most characters (css_confirm handles them correctly).
/// Returns -1 for special characters like Pokemon Trainer too — PT requires
/// special factory init_data beyond just the kind field, and writing PZENIGAME
/// into a cloned buffer crashes. PT support for P3/P4 needs a deeper approach.
fn fighter_kind_from_db_index(_db_index: i32) -> i32 {
    // TODO: Pokemon Trainer (db_index 38) can't be created by just setting
    // kind=PZENIGAME in cloned init_data — the factory needs PT-specific fields.
    // For now, return -1 and let css_confirm's value be used (shows as the clone
    // character's model, which is wrong but doesn't crash).
    -1
}

// ---------------------------------------------------------------------------
// Random character resolution for P3/P4
// ---------------------------------------------------------------------------
//
// The game resolves Random to a specific character for P1/P2 before css_confirm,
// but not for mod-added P3/P4 slots. We resolve it ourselves: detect Random via
// panel hash (db_index==0), pick from the valid roster, and override the kind in
// css_confirm so process_player_infos loads the correct resources.

/// Pre-picked random character kind, set by clone_write_hook (which fires first)
/// when it detects Random. css_confirm_hook reads this to override param_1+8
/// so process_player_infos loads the correct resources.
/// -1 = not Random / not picked.
static RANDOM_PICKED_KIND: [AtomicI32; 4] = [
    AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1),
];

/// Construct a full ui_chara hash from db_index and hash40 lower 40 bits.
const fn ui_hash(db: u64, h40: u64) -> u64 {
    0xC100_0000_0000_0000 | (db << 40) | h40
}

/// All characters as (fighter_kind, ui_chara_hash) pairs.
/// fighter_kind = FIGHTER_KIND_* value from lua_const (NOT css_kind! They diverge after IC).
/// ui_hash db_index = portrait table position (shifted from out_xml by Nana/Mii insertions).
/// Each hash40 verified against out.xml dump from data.arc final patch.
/// Excludes: Random, Pokemon Trainer, Mii fighters, PT sub-fighters, bosses.
const VALID_RANDOM_POOL: &[(i32, u64)] = &[
    // fighter_kind 0-15 = css_kind 0-15 (identical)
    ( 0, ui_hash(  1, 0x0edaf3c863)), // Mario          FK=MARIO
    ( 1, ui_hash(  2, 0x0f5421de55)), // Donkey Kong    FK=DONKEY
    ( 2, ui_hash(  3, 0x0d22ccc98e)), // Link           FK=LINK
    ( 3, ui_hash(  4, 0x0ee02f04df)), // Samus          FK=SAMUS
    ( 4, ui_hash(  5, 0x0f8e51aa8d)), // Dark Samus     FK=SAMUSD
    ( 5, ui_hash(  6, 0x0e5ef67051)), // Yoshi          FK=YOSHI
    ( 6, ui_hash(  7, 0x0e872779b6)), // Kirby          FK=KIRBY
    ( 7, ui_hash(  8, 0x0c6eacd0fa)), // Fox            FK=FOX
    ( 8, ui_hash(  9, 0x105cf985ed)), // Pikachu        FK=PIKACHU
    ( 9, ui_hash( 10, 0x0e5f7be531)), // Luigi          FK=LUIGI
    (10, ui_hash( 11, 0x0d6ddf0c2b)), // Ness           FK=NESS
    (11, ui_hash( 12, 0x100691ac2e)), // Captain Falcon FK=CAPTAIN
    (12, ui_hash( 13, 0x0eeaff6b0e)), // Jigglypuff     FK=PURIN
    (13, ui_hash( 14, 0x0eb70a6c07)), // Peach          FK=PEACH
    (14, ui_hash( 15, 0x0e8369a909)), // Daisy          FK=DAISY
    (15, ui_hash( 16, 0x0edd2afecc)), // Bowser         FK=KOOPA
    // IC: css_kind=16, but FK=POPO=75
    (75, ui_hash( 17, 0x14c50faf14)), // Ice Climbers   FK=POPO(0x4B)
    // Post-IC: FK = css_kind - 1 (FIGHTER_KIND skips IC here, CSS doesn't)
    (16, ui_hash( 19, 0x0e662fdfe6)), // Sheik          FK=SHEIK(0x10)
    (17, ui_hash( 20, 0x0ec3ffc996)), // Zelda          FK=ZELDA(0x11)
    (18, ui_hash( 21, 0x0f4cbc89e6)), // Dr. Mario      FK=MARIOD(0x12)
    (19, ui_hash( 22, 0x0e7eaab2c3)), // Pichu          FK=PICHU(0x13)
    (20, ui_hash( 23, 0x0e41749f82)), // Falco          FK=FALCO(0x14)
    (21, ui_hash( 24, 0x0ebbfb31dc)), // Marth          FK=MARTH(0x15)
    (22, ui_hash( 25, 0x0f93549e35)), // Lucina         FK=LUCINA(0x16)
    (23, ui_hash( 26, 0x12d560cbe8)), // Young Link     FK=YOUNGLINK(0x17)
    (24, ui_hash( 27, 0x0ea4221dc6)), // Ganondorf      FK=GANON(0x18)
    (25, ui_hash( 28, 0x0f8fd5aee6)), // Mewtwo         FK=MEWTWO(0x19)
    (26, ui_hash( 29, 0x0c0284ebc0)), // Roy            FK=ROY(0x1A)
    (27, ui_hash( 30, 0x0ea09fff22)), // Chrom          FK=CHROM(0x1B)
    (28, ui_hash( 31, 0x1230cd32d8)), // Mr. Game&Watch FK=GAMEWATCH(0x1C)
    (29, ui_hash( 32, 0x1383197005)), // Meta Knight    FK=METAKNIGHT(0x1D)
    (30, ui_hash( 33, 0x0c29ebe495)), // Pit            FK=PIT(0x1E)
    (31, ui_hash( 34, 0x0df1f263d6)), // Dark Pit       FK=PITB(0x1F)
    (32, ui_hash( 35, 0x1288a0ed39)), // Zero Suit Samus FK=SZEROSUIT(0x20)
    (33, ui_hash( 36, 0x0ef0a34740)), // Wario          FK=WARIO(0x21)
    (34, ui_hash( 37, 0x0e91c36763)), // Snake          FK=SNAKE(0x22)
    (35, ui_hash( 38, 0x0c629a3e1a)), // Ike            FK=IKE(0x23)
    // skip: Pokemon Trainer + sub-fighters (FK 36-38 = PT subs)
    (39, ui_hash( 43, 0x0e4b869623)), // Diddy Kong     FK=DIDDY(0x27)
    (40, ui_hash( 44, 0x0ef9d43e1b)), // Lucas          FK=LUCAS(0x28)
    (41, ui_hash( 45, 0x0ef976808c)), // Sonic          FK=SONIC(0x29)
    (42, ui_hash( 46, 0x0f76a86694)), // King Dedede    FK=DEDEDE(0x2A)
    (43, ui_hash( 47, 0x0f5f132d33)), // Olimar         FK=PIKMIN(0x2B)
    (44, ui_hash( 48, 0x10417efb0a)), // Lucario        FK=LUCARIO(0x2C)
    (45, ui_hash( 49, 0x0e18857219)), // R.O.B.         FK=ROBOT(0x2D)
    (46, ui_hash( 50, 0x11d8496fe1)), // Toon Link      FK=TOONLINK(0x2E)
    (47, ui_hash( 51, 0x0dedde7b9d)), // Wolf           FK=WOLF(0x2F)
    (48, ui_hash( 52, 0x1112944904)), // Villager       FK=MURABITO(0x30)
    (49, ui_hash( 53, 0x1013cb83d3)), // Mega Man       FK=ROCKMAN(0x31)
    (50, ui_hash( 54, 0x0f1928c39b)), // Wii Fit Trainer FK=WIIFIT(0x32)
    (51, ui_hash( 55, 0x1027090018)), // Rosalina       FK=ROSETTA(0x33)
    (52, ui_hash( 56, 0x1275f0ada2)), // Little Mac     FK=LITTLEMAC(0x34)
    (53, ui_hash( 57, 0x11ebe26cac)), // Greninja       FK=GEKKOUGA(0x35)
    // skip: Mii fighters (FK 72-74, css_kind 55-57)
    // Post-Mii: FK = css_kind - 4
    (54, ui_hash( 61, 0x11e1faa171)), // Palutena       FK=PALUTENA(0x36)
    (55, ui_hash( 62, 0x0f620ec415)), // Pac-Man        FK=PACMAN(0x37)
    (56, ui_hash( 63, 0x0f755465a5)), // Robin          FK=REFLET(0x38)
    (57, ui_hash( 64, 0x0e077e88d3)), // Shulk          FK=SHULK(0x39)
    (58, ui_hash( 65, 0x105d8a1bb1)), // Bowser Jr.     FK=KOOPAJR(0x3A)
    (59, ui_hash( 66, 0x11cf2812f7)), // Duck Hunt      FK=DUCKHUNT(0x3B)
    (60, ui_hash( 67, 0x0c17aa123c)), // Ryu            FK=RYU(0x3C)
    (61, ui_hash( 68, 0x0c684f1e72)), // Ken            FK=KEN(0x3D)
    (62, ui_hash( 69, 0x0ef2f21a29)), // Cloud          FK=CLOUD(0x3E)
    (63, ui_hash( 70, 0x0e4ddd21e6)), // Corrin         FK=KAMUI(0x3F)
    (64, ui_hash( 71, 0x12d69db2ba)), // Bayonetta      FK=BAYONETTA(0x40)
    (65, ui_hash( 73, 0x10e9a4e78d)), // Inkling        FK=INKLING(0x41)
    (66, ui_hash( 74, 0x0f641c3c92)), // Ridley         FK=RIDLEY(0x42)
    (67, ui_hash( 76, 0x0ef6b0ba32)), // Simon          FK=SIMON(0x43)
    (68, ui_hash( 72, 0x10b4bdce94)), // Richter        FK=RICHTER(0x44)
    (69, ui_hash( 75, 0x0eccb203ad)), // King K. Rool   FK=KROOL(0x45)
    (70, ui_hash( 77, 0x0f26228f86)), // Isabelle       FK=SHIZUE(0x46)
    (71, ui_hash( 78, 0x10fe773f13)), // Incineroar     FK=GAOGAEN(0x47)
    // DLC: FK = css_kind + 5 (gap for Miis/Popo/Nana/Koopag/MiiEnemy in FIGHTER_KIND)
    (81, ui_hash(109, 0x0f482d6ff2)), // Piranha Plant  FK=PACKUN(0x51)
    (82, ui_hash(110, 0x0dbc1ab9a7)), // Joker          FK=JACK(0x52)
    (83, ui_hash(111, 0x0e29e05d6a)), // Hero           FK=BRAVE(0x53)
    (84, ui_hash(112, 0x0ede098ba4)), // Banjo&Kazooie  FK=BUDDY(0x54)
    (85, ui_hash(113, 0x0ea827124f)), // Terry          FK=DOLLY(0x55)
    (86, ui_hash(114, 0x0feec5837b)), // Byleth         FK=MASTER(0x56)
    (87, ui_hash(115, 0x0f1802c621)), // Min Min        FK=TANTAN(0x57)
    (88, ui_hash(116, 0x0fdc91574e)), // Steve          FK=PICKEL(0x58)
    (89, ui_hash(117, 0x0d61668319)), // Sephiroth      FK=EDGE(0x59)
    (90, ui_hash(119, 0x143829f67e)), // Pyra           FK=EFLAME(0x5A)
    (92, ui_hash(123, 0x0e6ea64e18)), // Kazuya         FK=DEMON(0x5C)
    (93, ui_hash(124, 0x0e72c68972)), // Sora           FK=TRAIL(0x5D)
];

/// Simple LCG state for random fighter selection.
static RNG_STATE: AtomicU64 = AtomicU64::new(0);

/// Get the hash DB pointer used by the game's character database functions.
/// Pointer chain: DAT_710532e730 → *(+8) → *(+0x168) = hash DB struct ptr.
/// Returns 0 on failure (null at any level).
unsafe fn get_hash_db() -> usize {
    let text_base = skyline::hooks::getRegionAddress(
        skyline::hooks::Region::Text,
    ) as usize;
    let root = core::ptr::read_volatile((text_base + *CHAR_DB_ROOT_BSS) as *const usize);
    if root == 0 { return 0; }
    let inner = core::ptr::read_volatile((root + 8) as *const usize);
    if inner == 0 { return 0; }
    core::ptr::read_volatile((inner + 0x168) as *const usize)
}

/// The game's character hash DB (for dlc_owned, TAIGA-1-US-189); 0 while it isn't up.
pub(crate) fn hash_db() -> usize {
    unsafe { get_hash_db() }
}

/// Check character availability via the game's native state function.
/// Returns: 0=available, 1=locked(base), 2=DLC not purchased, 3=DLC available,
/// 4=unknown. Returns -1 on failure (null pointers).
unsafe fn check_char_availability(hash: u64) -> i32 {
    let hash_db = get_hash_db();
    if hash_db == 0 { return -1; }
    let text_base = skyline::hooks::getRegionAddress(
        skyline::hooks::Region::Text,
    ) as usize;
    type CheckFn = unsafe extern "C" fn(usize, u64) -> i64;
    let check: CheckFn = core::mem::transmute(text_base + *OFFSET_CHECK_CHAR_AVAILABILITY);
    check(hash_db, hash) as i32
}

/// Pick a random (fighter_kind, ui_chara_hash) from VALID_RANDOM_POOL using LCG PRNG.
/// Seeded lazily from CSS panel pointer addresses (vary with ASLR/allocation)
/// so different CSS sessions produce different sequences.
///
/// Each pick is validated: the character must be available (state 0 or 3) per the
/// game's native availability check. This gates out locked base-game characters and
/// unpurchased DLC on setups where not everything is unlocked (e.g. Yuzu).
fn pick_random_character() -> (i32, u64) {
    let mut state = RNG_STATE.load(Ordering::Relaxed);
    if state == 0 {
        // Seed from panel pointer addresses — these change every CSS session
        // due to heap allocation + ASLR, giving natural per-session variation.
        let p0 = CSS_PANEL_PTRS[0].load(Ordering::Relaxed) as u64;
        let p1 = CSS_PANEL_PTRS[1].load(Ordering::Relaxed) as u64;
        state = p0.wrapping_mul(2654435761) ^ p1.wrapping_mul(40503) ^ 0xDEAD_BEEF;
        if state == 0 {
            state = 0xCAFE_BABE;
        }
    }

    // Try up to 10 picks, validating availability through the game's native check.
    for _attempt in 0..10 {
        state = state
            .wrapping_mul(6_364_136_223_846_793_005)
            .wrapping_add(1_442_695_040_888_963_407);

        let index = ((state >> 33) as usize) % VALID_RANDOM_POOL.len();
        let (kind, hash) = VALID_RANDOM_POOL[index];

        let avail = unsafe { check_char_availability(hash) };
        // 0 = available (base game), 3 = DLC available. Reject 1 (locked), 2 (not purchased).
        if avail == 0 || avail == 3 {
            RNG_STATE.store(state, Ordering::Relaxed);
            return (kind, hash);
        }
    }

    // Fallback: all 10 attempts were unavailable. Use the last pick anyway.
    RNG_STATE.store(state, Ordering::Relaxed);
    let index = ((state >> 33) as usize) % VALID_RANDOM_POOL.len();
    VALID_RANDOM_POOL[index]
}

/// Check if the CSS panel for `player_index` currently shows Random (db_index 0).
unsafe fn is_panel_random(player_index: usize) -> bool {
    if player_index >= CSS_PANEL_PTRS.len() {
        return false;
    }
    let panel = CSS_PANEL_PTRS[player_index].load(Ordering::Relaxed) as *const u8;
    if panel.is_null() {
        return false;
    }
    let hash = core::ptr::read_volatile(panel.add(0x200) as *const u64);
    db_index_from_hash(hash) == 0
}

/// Recursively search for a pane with the given name within the subtree rooted at `root`.
/// Returns a mutable pointer to the first matching pane, or null.
pub(crate) unsafe fn find_pane_by_name(root: *const Pane, name: &str) -> *mut Pane {
    use skyline::nn::ui2d::PaneNode;
    if root.is_null() {
        return core::ptr::null_mut();
    }
    let pane_name = skyline::from_c_str((*root).name.as_ptr());
    if pane_name == name {
        return root as *mut Pane;
    }
    let sentinel = &(*root).children_list as *const PaneNode as *mut PaneNode;
    let mut current = (*root).children_list.next;
    let mut count = 0u32;
    while current != sentinel && count < 500 {
        let child = (current as *const u8).sub(0x08) as *const Pane;
        let result = find_pane_by_name(child, name);
        if !result.is_null() {
            return result;
        }
        current = (*current).next;
        count += 1;
    }
    core::ptr::null_mut()
}

// Character select panes the draw hook changes, cached once per CSS session by `cache_css_panes`. Only
// written/read from the draw hook (single thread).
/// Cached "Training" title text pane (TextBox) — set to "Team Training" in team mode by update_title.
static mut TRAINING_TEXT_PANE: *mut Pane = core::ptr::null_mut();
/// Cached text box on the title banner (title/set_btn_02_title/.../set_txt_title_00): the same title as
/// TRAINING_TEXT_PANE, on the banner Training shows instead of the plain title (TAIGA-1-US-16).
static mut BANNER_TEXT_PANE: *mut Pane = core::ptr::null_mut();
/// Cached spirit button panes (set_btn_sp) — always hidden in doubles mod.
static mut SPIRIT_BTN_PANES: [*mut Pane; 4] = [core::ptr::null_mut(); 4];
/// Cached nameplate container panes (set_btn_name) for repositioning when spirits hidden.
static mut NAMEPLATE_CONTAINER_PANES: [*mut Pane; 4] = [core::ptr::null_mut(); 4];
/// The character select's controller-join animation (set_parts_inout_00/set_lct_controller_entry). See
/// hide_solo_join_animation.
static mut JOIN_ANIM_PANE: *mut Pane = core::ptr::null_mut();
/// Whether hide_solo_join_animation hid it, so Team Training gets it back.
static JOIN_ANIM_HIDDEN: AtomicBool = AtomicBool::new(false);
/// Cached medal (token) Parts pane pointers — set_medal_00..07.
static mut CSS_MEDAL_PANES: [*mut Pane; 8] = [core::ptr::null_mut(); 8];
/// Cached hand (cursor) Parts pane pointers — set_hand_00..07.
static mut CSS_HAND_PANES: [*mut Pane; 8] = [core::ptr::null_mut(); 8];
static FLAG_CACHE_SCENE: AtomicUsize = AtomicUsize::new(0);
/// Root pane the cache was built from. A new CSS layout can reuse the old
/// scene's address, so the scene alone doesn't tell us the panes are current.
static FLAG_CACHE_ROOT: AtomicUsize = AtomicUsize::new(0);

/// The direct child of `parent` with the given name, or null.
pub(crate) unsafe fn find_child_by_name(parent: *const Pane, name: &str) -> *mut Pane {
    use skyline::nn::ui2d::PaneNode;
    let sentinel = &(*parent).children_list as *const PaneNode as *mut PaneNode;
    let mut current = (*parent).children_list.next;
    let mut count = 0u32;
    while current != sentinel && count < 100 {
        let child = (current as *const u8).sub(0x08) as *mut Pane;
        if skyline::from_c_str((*child).name.as_ptr()) == name {
            return child;
        }
        current = (*current).next;
        count += 1;
    }
    core::ptr::null_mut()
}

/// Title shown on the Training character select in team mode.
const TEAM_TITLE: &str = "Team Training";
/// The title the game set ("Training" in English), so it can be put back when team mode goes off.
static TITLE_ORIGINAL: std::sync::Mutex<Option<String>> = std::sync::Mutex::new(None);

/// The text of a UTF-16 text box, or None when it can't be read safely.
pub(crate) unsafe fn textbox_string(tb: &TextBox) -> Option<String> {
    if tb.text_buf.is_null() || tb.is_utf8 || tb.text_len > tb.text_buf_len {
        return None;
    }
    let chars = core::slice::from_raw_parts(tb.text_buf as *const u16, tb.text_len as usize);
    Some(String::from_utf16_lossy(chars))
}

/// "Team Training" as the character select's title in team mode, the game's own title otherwise. Writes only
/// when the text differs. The game's set_text_string grows the text buffer when the new text is longer (the
/// title's holds 10 characters; it calls the text box's buffer allocation, vtable +232, before setting).
unsafe fn update_title(team_mode: bool) {
    let pane = TRAINING_TEXT_PANE;
    if pane.is_null() {
        return;
    }
    let tb = (*pane).as_textbox();
    let current = match textbox_string(tb) {
        Some(s) => s,
        None => return,
    };
    let mut original = TITLE_ORIGINAL.lock().unwrap();
    if current != TEAM_TITLE {
        *original = Some(current.clone());
    }
    let want = if team_mode {
        TEAM_TITLE
    } else {
        match original.as_deref() {
            Some(s) => s,
            None => return,
        }
    };
    if current != want {
        tb.set_text_string(want);
    }
    // The same text on the banner that stands in for the title (TITLE_BANNER).
    let banner = BANNER_TEXT_PANE;
    if !banner.is_null() {
        let btb = (*banner).as_textbox();
        if textbox_string(btb).map_or(true, |s| s != want) {
            btb.set_text_string(want);
        }
    }
}

// ---------------------------------------------------------------------------
// Training's title as Smash mode's Solo Battle / Team Battle banner (TAIGA-1-US-16)
// ---------------------------------------------------------------------------
//
// Smash mode's character select title is a button: a yellow banner with a drop-down arrow, "Solo Battle" or
// "Team Battle", and A on it switches between them. Training's layout has the same banner (title/set_btn_02_title,
// scene button 1) but its screen setup (FUN_7101a23a80) shows the plain title instead: it plays the title
// animation "scene_title_txt_00" rather than "scene_title_btn" and disables button 1 (button vtable +0x1F8 with 0,
// +0x388 with 1). The mod makes the same two calls Smash mode's setup makes, once per Training character select,
// and writes "Training" / "Team Training" on the banner. A press on it shows up as the scene button group's pressed
// id 1 (*(scene+0xE18) + 0x25C, read by the scene update at 0x1a2cf78); for Training's modes (0xB, and the mod's
// 0x6) the game does nothing with it, so the mod turns it into the same switch as X.

/// FUN_7103778300 (13.0.5) / FUN_7103777d50 (13.0.4): play a layout animation by name. x0 = the layout's
/// animation holder, x1 = the animation's name, s0 = speed (the setup passes 1.0).
static OFFSET_PLAY_LAYOUT_ANIM: LazyLock<usize> = LazyLock::new(|| by_version(0x3777d50, 0x3778300));
/// Scene field: the scene's button group (back, banner, rules, ...), buttons in a map keyed by id at group+0x1B8.
const SCENE_BUTTONS: usize = 0xE18;
const BUTTON_ID_BANNER: i32 = 1;
/// Scene field: pointer to the title layout object; its animation holder is at +0x10.
const SCENE_TITLE_LAYOUT: usize = 0x198;

/// The scene the banner was set up on (once per character select).
static TITLE_BANNER_SCENE: AtomicUsize = AtomicUsize::new(0);
/// The banner was pressed: X's switch runs at the next draw (poll_css_team_toggle), where X's runs.
static TITLE_BANNER_PRESSED: AtomicBool = AtomicBool::new(false);

/// The scene's button with this id (lower_bound in the button map, as the screen setup looks it up), or null.
unsafe fn scene_button(scene: *mut u8, id: i32) -> *mut u64 {
    let group = core::ptr::read_volatile(scene.add(SCENE_BUTTONS) as *const usize);
    if group == 0 {
        return core::ptr::null_mut();
    }
    let header = group + 0x1B8;
    let mut node = core::ptr::read_volatile(header as *const usize);
    let mut found = header;
    let mut steps = 0;
    while node != 0 && steps < 64 {
        let key = core::ptr::read_volatile((node + 0x20) as *const i32);
        if key >= id {
            found = node;
            node = core::ptr::read_volatile(node as *const usize);
        } else {
            node = core::ptr::read_volatile((node + 8) as *const usize);
        }
        steps += 1;
    }
    if found == header || core::ptr::read_volatile((found + 0x20) as *const i32) != id {
        return core::ptr::null_mut();
    }
    core::ptr::read_volatile((found + 0x28) as *const *mut u64)
}

/// Show the banner and make it a live button, as Smash mode's setup does. MainThread, after the scene's update.
unsafe fn setup_title_banner(scene: *mut u8) {
    if TITLE_BANNER_SCENE.load(Ordering::Relaxed) == scene as usize {
        return;
    }
    let button = scene_button(scene, BUTTON_ID_BANNER);
    let title = core::ptr::read_volatile(scene.add(SCENE_TITLE_LAYOUT) as *const *const usize);
    if button.is_null() || title.is_null() || (*title) == 0 {
        return; // not built yet: try again next frame
    }
    let holder = core::ptr::read_volatile(((*title) + 0x10) as *const *mut u8);
    if holder.is_null() {
        return;
    }
    TITLE_BANNER_SCENE.store(scene as usize, Ordering::Relaxed);
    TITLE_BANNER_PRESSED.store(false, Ordering::Relaxed);
    let text = skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize;
    type PlayAnimFn = unsafe extern "C" fn(*mut u8, *const u8, f32);
    let play: PlayAnimFn = core::mem::transmute(text + *OFFSET_PLAY_LAYOUT_ANIM);
    play(holder, b"scene_title_btn\0".as_ptr(), 1.0);
    let vtable = *button as *const usize;
    type SetEnabledFn = unsafe extern "C" fn(*mut u64, u32);
    type SetLockedFn = unsafe extern "C" fn(*mut u64, u32, u32);
    let set_enabled: SetEnabledFn = core::mem::transmute(*vtable.add(0x1F8 / 8));
    let set_locked: SetLockedFn = core::mem::transmute(*vtable.add(0x388 / 8));
    set_enabled(button, 1);
    set_locked(button, 0, 0);
    debug_log(&format!("title banner: shown and enabled on scene {:#x}", scene as usize));
}

/// Right after the scene update loads the pressed button's id (`ldr w26, [x8, #0x25c]` at 0x1a2cf78; x28 = scene),
/// before it switches on it: same offset and registers in 13.0.4 and 13.0.5. The id is set and used inside the update,
/// so it is read here rather than before or after the whole update.
const OFFSET_SCENE_BUTTON_PRESSED: usize = 0x1A2CF7C;

/// A press on the banner (pressed id 1 in Training's modes, where the game does nothing with it) queues X's switch.
/// The load is skipped while the scene ignores its buttons (+0x174 set, or +0xF89): w26 then holds something else.
#[skyline::hook(offset = OFFSET_SCENE_BUTTON_PRESSED, inline)]
pub unsafe fn title_banner_press_hook(ctx: &mut skyline::hooks::InlineCtx) {
    let scene = ctx.registers[28].x() as usize;
    if scene == 0 || scene != CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed)
        || TITLE_BANNER_SCENE.load(Ordering::Relaxed) != scene
    {
        return;
    }
    let scene = scene as *const u8;
    let mode = core::ptr::read_volatile(scene.add(0x16C) as *const u32);
    let busy = core::ptr::read_volatile(scene.add(0x174) as *const u32) != 0
        || core::ptr::read_volatile(scene.add(0xF89) as *const u8) != 0;
    if busy || (mode != CSS_MODE_TRAINING && mode != 0x6) {
        return;
    }
    if ctx.registers[26].w() as i32 == BUTTON_ID_BANNER {
        TITLE_BANNER_PRESSED.store(true, Ordering::Relaxed);
        debug_log("title banner: pressed");
    }
}

// ---------------------------------------------------------------------------
// Per-CPU "CPU Behavior" in the game's Training menu
// ---------------------------------------------------------------------------
//
// The game keeps one CPU Behavior for every CPU (Training menu object +0xB4C; 0/1 Stop, 2 CPU (Lv. n), 3 Walk,
// 4 Escape, 5 Jump, 6 Attack, 7 Side Smash, 8 Control). While the Training menu is open, FUN_710155a000 runs
// every frame and, once per CPU entry (x28 = entry id), compares that value with a cached copy and applies it
// to the fighter if it changed (AI mode, level and the "not under Control" flags). In team mode each CPU gets
// its own value instead: the CPU Behavior row edits one CPU at a time, L/R on the row switch to the previous or
// next CPU (shown in the top key-help bar), and the row title shows which (e.g. "CPU Behavior (P3)"). SSBU
// Reversing Agent docs/TRAINING_MENU.md.

/// The per-CPU compare in FUN_710155a000 (`ldr w8, [sp, #56]`), same offset in 13.0.4 and 13.0.5. Its frame
/// keeps the value at sp+64, the cached value at sp+56 and "not Control" (value != 8) at sp+32, with
/// sp = x29 - 528 (prologue: 112-byte save area, x29 = save area + 96, then sp -= 432).
const OFFSET_CPU_BEHAVIOR_APPLY: usize = 0x155AF24;
/// The CPU Behavior row's label setter: fn(menu, value, label holder = menu + 1256), same in both versions. For
/// "CPU (Lv. n)" it shows menu + MENU_CPU_LEVEL, plus one.
const OFFSET_CPU_BEHAVIOR_LABEL: usize = 0x1BBBF80;
/// Right after the apply loads the level for "CPU (Lv. n)" (`ldr w26, [x25, #416]`: one level for every CPU,
/// the first CPU's), same instructions in 13.0.4 and 13.0.5; x28 = entry id. w26 is the AI level (the CSS level
/// through css_level_to_ai_rank: Lv. 3 = 21), stored to the entry and its AI.
const OFFSET_CPU_BEHAVIOR_LEVEL: usize = 0x155AFB0;
/// FUN_710155c020, which sets the CPUs up (Training start, No. of CPUs), gives them their AI level here, right
/// before the level setter (`mov w1, w20`; w20 = the controller's +416 when the menu's behavior is CPU or Control,
/// else 100; x28 = entry id). Same instructions in 13.0.4 and 13.0.5.
const OFFSET_CPU_LEVEL_SETUP: usize = 0x155CEA8;
/// Training menu object fields.
const MENU_CPU_BEHAVIOR: usize = 0xB4C;
const MENU_CPU_LEVEL: usize = 0xB50; // the "CPU (Lv. n)" label's level, minus one
const MENU_CURSOR_ROW: usize = 0x7F0; // across pages: 0-4 the main rows, 4 = CPU Behavior
const MENU_CPU_BEHAVIOR_LABEL: usize = 1256;
const ROW_CPU_BEHAVIOR: i32 = 4;

/// Each CPU entry's behavior value, -1 until first seen (then it starts from the menu's value).
static CPU_BEHAVIOR: [AtomicI32; 4] = [AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1)];
/// What the game last applied to each entry (its per-entry cache), -1 = nothing yet.
static CPU_BEHAVIOR_APPLIED: [AtomicI32; 4] = [AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1)];
/// The CPU entry the menu row is editing (0 = not chosen yet).
static CPU_BEHAVIOR_EDIT: AtomicI32 = AtomicI32::new(0);
/// Set by the draw hook when L (-1, previous CPU) or R (+1, next) is pressed on the row; the switch itself runs
/// on MainThread in the apply hook.
static CPU_BEHAVIOR_SWITCH: AtomicI32 = AtomicI32::new(0);
/// Previous entry id seen by the apply hook: a smaller or equal one starts a new pass over the CPUs.
static CPU_BEHAVIOR_PREV_ENTRY: AtomicI32 = AtomicI32::new(i32::MAX);
/// The menu's value at the start of this pass (after a switch: the newly shown CPU's value).
static CPU_BEHAVIOR_MENU_VALUE: AtomicI32 = AtomicI32::new(0);
/// This pass is left to the game: it loaded something other than the menu's value (its own forced Stop).
static CPU_BEHAVIOR_PASS_VANILLA: AtomicBool = AtomicBool::new(false);
/// The game's own cached value at the start of this pass (sp+56 before any iteration writes it): what it last
/// applied to every entry. An entry not tracked yet starts from it, so a pass changes only what the game would.
static CPU_BEHAVIOR_GAME_CACHED: AtomicI32 = AtomicI32::new(-1);
/// This pass re-applies every entry (some entry's behavior changed, or the game reset its cache).
static CPU_BEHAVIOR_PASS_APPLY_ALL: AtomicBool = AtomicBool::new(false);
/// What the game's cache (controller +420) holds after our last apply: each apply stores that entry's value.
/// When it holds something else, the game reset it (it zeroes it when the menu closes, then re-applies every
/// CPU, which starts their behavior), so every entry is re-applied, as in vanilla.
static CPU_BEHAVIOR_LAST_STORED: AtomicI32 = AtomicI32::new(-1);
/// The CPU whose level the "CPU (Lv. n)" label shows (0 = none yet).
static CPU_BEHAVIOR_LABEL_ENTRY: AtomicI32 = AtomicI32::new(0);

/// New Training session: every CPU starts from the menu's values again (behavior and damage), and the menu's
/// panes are new.
pub fn reset_cpu_behaviors() {
    for i in 0..4 {
        CPU_BEHAVIOR[i].store(-1, Ordering::Relaxed);
        CPU_BEHAVIOR_APPLIED[i].store(-1, Ordering::Relaxed);
    }
    CPU_BEHAVIOR_EDIT.store(0, Ordering::Relaxed);
    CPU_BEHAVIOR_SWITCH.store(0, Ordering::Relaxed);
    CPU_BEHAVIOR_PREV_ENTRY.store(i32::MAX, Ordering::Relaxed);
    CPU_BEHAVIOR_LAST_STORED.store(-1, Ordering::Relaxed);
    CPU_BEHAVIOR_LABEL_ENTRY.store(0, Ordering::Relaxed);
    CPU_BEHAVIOR_TITLE.reset();
    CPU_BEHAVIOR_KEY_HELP.store(0, Ordering::Relaxed);
    CPU_BEHAVIOR_KEY_HELP_ROOT.store(0, Ordering::Relaxed);
    reset_player_damage();
}

/// Each CPU's own level when its behavior is "CPU (Lv. n)": the vanilla apply gives every CPU the first CPU's.
#[skyline::hook(offset = OFFSET_CPU_BEHAVIOR_LEVEL, inline)]
pub unsafe fn cpu_behavior_level_hook(ctx: &mut skyline::hooks::InlineCtx) {
    if !is_team_mode() {
        return;
    }
    let entry = ctx.registers[28].x() as usize;
    if entry >= RUNTIME_CPU_LEVEL.len() {
        return;
    }
    let level = RUNTIME_CPU_LEVEL[entry].load(Ordering::Relaxed);
    if (1..=9).contains(&level) {
        ctx.registers[26].set_x(css_level_to_ai_rank(level as u8) as u64);
    }
}

/// The same when the CPUs are set up: each gets its own level instead of the first CPU's, when the menu's behavior
/// uses the level (CPU (Lv. n) or Control).
#[skyline::hook(offset = OFFSET_CPU_LEVEL_SETUP, inline)]
pub unsafe fn cpu_level_setup_hook(ctx: &mut skyline::hooks::InlineCtx) {
    if !is_team_mode() || TRAINING_MENU_ADDR.is_null() {
        return;
    }
    let behavior = *((TRAINING_MENU_ADDR as *const u8).add(MENU_CPU_BEHAVIOR) as *const i32);
    if behavior != 2 && behavior != 8 {
        return;
    }
    let entry = ctx.registers[28].x() as usize;
    if entry >= RUNTIME_CPU_LEVEL.len() {
        return;
    }
    let level = RUNTIME_CPU_LEVEL[entry].load(Ordering::Relaxed);
    if (1..=9).contains(&level) {
        ctx.registers[20].set_x(css_level_to_ai_rank(level as u8) as u64);
    }
}

/// An entry's AI mode as its AI uses it, and as the fighter's entry records it, for the test script.
#[cfg(feature = "partner_test")]
pub unsafe fn ai_mode_of(entry: i32) -> Option<(u8, u8)> {
    let fm_singleton_ptr = read(&FIGHTER_MANAGER_ADDR);
    if fm_singleton_ptr == 0 {
        return None;
    }
    let fm = *(fm_singleton_ptr as *const usize);
    if fm == 0 {
        return None;
    }
    let inner = *(fm as *const usize);
    if inner == 0 {
        return None;
    }
    let fighter = *((inner + entry as usize * 8 + 0x20) as *const usize);
    if fighter == 0 {
        return None;
    }
    let stored = *((fighter + 53) as *const u8);
    let holder = *((fighter + 16760) as *const usize);
    if holder == 0 {
        return Some((255, stored));
    }
    let ai = *((holder + 88) as *const usize);
    Some((*((ai + 3080) as *const u8), stored))
}

/// Entries 1-3 that have a fighter in the match, in entry order.
unsafe fn entries_present() -> Vec<i32> {
    let fm_singleton_ptr = read(&FIGHTER_MANAGER_ADDR);
    if fm_singleton_ptr == 0 {
        return Vec::new();
    }
    let fm = *(fm_singleton_ptr as *const usize);
    if fm == 0 {
        return Vec::new();
    }
    let inner = *(fm as *const usize);
    if inner == 0 {
        return Vec::new();
    }
    (1..4i32).filter(|&e| *((inner + e as usize * 8 + 0x20) as *const usize) != 0).collect()
}

/// CPU entries in the match (fighter entry exists, not a human slot), in entry order.
unsafe fn cpu_entries() -> Vec<i32> {
    entries_present().into_iter().filter(|&e| !is_human_entry(e) && !solo_parked(e)).collect()
}

/// Entries 0-3 with a fighter in the match (P1 always), in entry order.
unsafe fn players_present() -> Vec<i32> {
    let mut players = vec![0];
    players.extend(entries_present().into_iter().filter(|&e| !solo_parked(e)));
    players
}

/// An entry's own value for a per-player setting (`values`), starting from `first` the first time it is seen.
fn own_value(values: &[AtomicI32; 4], entry: i32, first: i32) -> i32 {
    let own = values[entry as usize].load(Ordering::Relaxed);
    if own >= 0 {
        own
    } else {
        values[entry as usize].store(first, Ordering::Relaxed);
        first
    }
}

/// The value an entry should have for a per-CPU setting (`values`): a human slot follows the menu (as in
/// vanilla); a CPU keeps its own, starting from the menu's value the first time it is seen.
fn desired_value(values: &[AtomicI32; 4], entry: i32, menu_shown: i32) -> i32 {
    if is_human_entry(entry) {
        return menu_shown;
    }
    own_value(values, entry, menu_shown)
}

/// The entry a row is editing: the chosen one (`chosen`) if it is still in `entries`, else the first.
fn edit_entry(chosen: &AtomicI32, cpus: &[i32]) -> Option<i32> {
    let current = chosen.load(Ordering::Relaxed);
    if cpus.contains(&current) {
        Some(current)
    } else {
        cpus.first().copied()
    }
}

/// The CPU `step` places (-1 previous, +1 next) from `edit`, wrapping around.
fn stepped_entry(cpus: &[i32], edit: i32, step: i32) -> i32 {
    let i = cpus.iter().position(|&e| e == edit).unwrap_or(0) as i32;
    cpus[(i + step).rem_euclid(cpus.len() as i32) as usize]
}

#[skyline::hook(offset = OFFSET_CPU_BEHAVIOR_APPLY, inline)]
pub unsafe fn cpu_behavior_apply_hook(ctx: &mut skyline::hooks::InlineCtx) {
    if !is_team_mode() || TRAINING_MENU_ADDR.is_null() {
        return;
    }
    let entry = ctx.registers[28].x() as i32;
    if !(1..4).contains(&entry) {
        return;
    }
    let sp = (ctx.registers[29].x() - 528) as *mut i32;
    let value_slot = sp.byte_add(64);
    let cached_slot = sp.byte_add(56);
    let not_control_slot = sp.byte_add(32);
    let menu = TRAINING_MENU_ADDR as *mut u8;
    let menu_value = menu.add(MENU_CPU_BEHAVIOR) as *mut i32;

    // First iteration of a pass: remember the menu's value, take the row's edits and run a pending switch.
    if entry <= CPU_BEHAVIOR_PREV_ENTRY.load(Ordering::Relaxed) {
        CPU_BEHAVIOR_GAME_CACHED.store(*cached_slot, Ordering::Relaxed);
        let mut shown = *menu_value;
        let vanilla = *value_slot != shown;
        CPU_BEHAVIOR_PASS_VANILLA.store(vanilla, Ordering::Relaxed);
        let cpus = if vanilla { Vec::new() } else { cpu_entries() };
        if let Some(mut edit) = edit_entry(&CPU_BEHAVIOR_EDIT, &cpus) {
            CPU_BEHAVIOR[edit as usize].store(shown, Ordering::Relaxed);
            let step = CPU_BEHAVIOR_SWITCH.swap(0, Ordering::Relaxed);
            if step != 0 && cpus.len() > 1 {
                edit = stepped_entry(&cpus, edit, step);
                let next_value = CPU_BEHAVIOR[edit as usize].load(Ordering::Relaxed);
                if next_value >= 0 {
                    shown = next_value;
                }
                *menu_value = shown;
            }
            CPU_BEHAVIOR_EDIT.store(edit, Ordering::Relaxed);
            // The row shows the edited CPU's value, and "CPU (Lv. n)" its own level.
            if CPU_BEHAVIOR_LABEL_ENTRY.swap(edit, Ordering::Relaxed) != edit {
                let level = RUNTIME_CPU_LEVEL[edit as usize].load(Ordering::Relaxed);
                if (1..=9).contains(&level) {
                    *(menu.add(MENU_CPU_LEVEL) as *mut i32) = level as i32 - 1;
                }
                type LabelFn = unsafe extern "C" fn(*mut u8, i32, *mut u8);
                let text = skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize;
                let set_label: LabelFn = core::mem::transmute(text + OFFSET_CPU_BEHAVIOR_LABEL);
                set_label(menu, shown, menu.add(MENU_CPU_BEHAVIOR_LABEL));
            }
        } else {
            CPU_BEHAVIOR_SWITCH.store(0, Ordering::Relaxed);
        }
        CPU_BEHAVIOR_MENU_VALUE.store(shown, Ordering::Relaxed);

        // Like vanilla, a pass applies to every entry or to none: all of them are re-applied (each with its own
        // value) if any entry's behavior changes, or if the game reset its cache. Missing the reset left the
        // CPUs standing still after the menu closed (13.0.5 hardware, 2026-11-03).
        if !vanilla {
            let game_cached = CPU_BEHAVIOR_GAME_CACHED.load(Ordering::Relaxed);
            let mut dirty = game_cached != CPU_BEHAVIOR_LAST_STORED.load(Ordering::Relaxed);
            for e in entries_present() {
                if CPU_BEHAVIOR_APPLIED[e as usize].load(Ordering::Relaxed) < 0 {
                    CPU_BEHAVIOR_APPLIED[e as usize].store(game_cached, Ordering::Relaxed);
                }
                dirty |= desired_value(&CPU_BEHAVIOR, e, shown) != CPU_BEHAVIOR_APPLIED[e as usize].load(Ordering::Relaxed);
            }
            CPU_BEHAVIOR_PASS_APPLY_ALL.store(dirty, Ordering::Relaxed);
        }
    }
    CPU_BEHAVIOR_PREV_ENTRY.store(entry, Ordering::Relaxed);
    if CPU_BEHAVIOR_PASS_VANILLA.load(Ordering::Relaxed) {
        // The game applies its own value (when it differs from its cache) to every entry: track it.
        if *value_slot != *cached_slot {
            CPU_BEHAVIOR_APPLIED[entry as usize].store(*value_slot, Ordering::Relaxed);
            CPU_BEHAVIOR_LAST_STORED.store(*value_slot, Ordering::Relaxed);
        }
        return;
    }

    let desired = desired_value(&CPU_BEHAVIOR, entry, CPU_BEHAVIOR_MENU_VALUE.load(Ordering::Relaxed));
    CPU_BEHAVIOR_APPLIED[entry as usize].store(desired, Ordering::Relaxed);
    *value_slot = desired;
    // -1 never matches, so the game applies; the value itself makes it skip.
    if CPU_BEHAVIOR_PASS_APPLY_ALL.load(Ordering::Relaxed) {
        *cached_slot = -1;
        CPU_BEHAVIOR_LAST_STORED.store(desired, Ordering::Relaxed);
    } else {
        *cached_slot = desired;
    }
    *not_control_slot = (desired != 8) as i32;
}

// ---------------------------------------------------------------------------
// Player Damage %: one row for every player's damage
// ---------------------------------------------------------------------------
//
// The game has two damage settings: CPU Damage % (Training menu object +0xB44, main page row 1) for every CPU,
// and P1 Damage % (+0xB64, Other Settings row 12) for P1. Both are applied by FUN_710155a000 while the menu is
// open:
// - CPU Damage %: before its loop over the entries after P1, it compares the value with a cache (Training CPU
//   controller +428) and sets sp+60 when they differ; it also loads the value as an int (sp+36) and a float
//   (s8). For each entry that passes its CPU check (the human P2 does too), if sp+60 is set: the cache takes the
//   int, the fighter's damage is brought to the float (Nana's too), and the float is kept as the entry's
//   respawn damage (main+0x52C5180 + entry * 608 + 1580, read by sub_1508ba0). The cache is set to -1 when the
//   controller is made (sub_1561e40) and nothing resets it when the menu closes.
// - P1 Damage %: after the loop, the same for P1 with its own cache (controller +432), from the value loaded
//   before the loop.
// In team mode the main page's row becomes "Player Damage %": it edits one player at a time (L/R on the row
// switch players, P1 to P4, humans too) and P1 Damage % is hidden. P1's value reaches the game through +0xB64,
// so the game's own P1 path applies it; the others go through the hooks below. SSBU Reversing Agent
// docs/TRAINING_MENU.md.

/// The damage block's first instruction for an entry (`ldr w9, [sp, #60]`), after the CPU check; x28 = entry
/// id, x25 = the Training CPU controller. Same instructions in 13.0.4 and 13.0.5.
const OFFSET_PLAYER_DAMAGE_APPLY: usize = 0x155AB90;
/// FUN_710155c020, which sets the CPUs up, gives each one the menu's damage: s8 = float(+0xB44) at 0x155c6b8,
/// x26 = entry id. Right after the conversion; same in both versions.
const OFFSET_PLAYER_DAMAGE_SETUP: usize = 0x155C6BC;
const MENU_CPU_DAMAGE: usize = 0xB44;
const MENU_P1_DAMAGE: usize = 0xB64;
/// The CPU Damage % row's label holder: the menu writes the number into the text box at holder + 16.
const MENU_CPU_DAMAGE_LABEL: usize = 1024;
const ROW_CPU_DAMAGE: i32 = 1;
const CONTROLLER_DAMAGE_CACHE: usize = 428;
/// PLAYER_DAMAGE_LAST_STORED before a session's first pass: taken from the game's cache then.
const DAMAGE_UNKNOWN: i32 = i32::MIN;
const PLAYER_DAMAGE_TITLE_TEXT: &str = "Player Damage %";
const PLAYER_DAMAGE_HELP_TEXT: &str = "Set each player's damage percent.";

/// Each player's damage (entries 0-3), -1 until first seen. Until the player's value is changed on the row
/// (PLAYER_DAMAGE_SET), it follows the fighter's current damage while the menu is open (TAIGA-1-US-10); without a
/// fighter to read, P1 starts from P1 Damage % and the others from CPU Damage %.
static PLAYER_DAMAGE: [AtomicI32; 4] = [AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1)];
/// The player's value was changed on the row this session. Only then does the menu apply it to the fighter, so
/// opening the menu never touches the damage of a player nobody set.
static PLAYER_DAMAGE_SET: [AtomicBool; 4] =
    [AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false)];
/// The highest damage the row shows.
const DAMAGE_MAX: i32 = 999;
/// The damage last applied to each entry after P1, -1 = nothing yet.
static PLAYER_DAMAGE_APPLIED: [AtomicI32; 4] = [AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1)];
/// The player the row is editing.
static PLAYER_DAMAGE_EDIT: AtomicI32 = AtomicI32::new(0);
/// The player whose damage the row's value (+0xB44) holds, -1 = still the game's CPU Damage %.
static PLAYER_DAMAGE_ROW_ENTRY: AtomicI32 = AtomicI32::new(-1);
/// L (-1) or R (+1) on the row, run by the apply hook (MainThread).
static PLAYER_DAMAGE_SWITCH: AtomicI32 = AtomicI32::new(0);
/// Previous entry id seen by the apply hook: a smaller or equal one starts a new pass.
static PLAYER_DAMAGE_PREV_ENTRY: AtomicI32 = AtomicI32::new(i32::MAX);
/// This pass applies every entry's damage.
static PLAYER_DAMAGE_PASS_APPLY: AtomicBool = AtomicBool::new(false);
/// What the game's cache holds after our last apply. Anything else means the game wrote it.
static PLAYER_DAMAGE_LAST_STORED: AtomicI32 = AtomicI32::new(DAMAGE_UNKNOWN);
/// The value the hook last wrote into the row (+0xB44) itself, on a switch or when following a player's damage;
/// DAMAGE_UNKNOWN before the first. While the row still holds it, nobody pressed Left/Right on it.
static PLAYER_DAMAGE_ROW_WRITTEN: AtomicI32 = AtomicI32::new(DAMAGE_UNKNOWN);

/// New Training session: every player starts from the menu's damage again.
fn reset_player_damage() {
    for i in 0..4 {
        PLAYER_DAMAGE[i].store(-1, Ordering::Relaxed);
        PLAYER_DAMAGE_SET[i].store(false, Ordering::Relaxed);
        PLAYER_DAMAGE_APPLIED[i].store(-1, Ordering::Relaxed);
    }
    PLAYER_DAMAGE_EDIT.store(0, Ordering::Relaxed);
    PLAYER_DAMAGE_ROW_ENTRY.store(-1, Ordering::Relaxed);
    PLAYER_DAMAGE_SWITCH.store(0, Ordering::Relaxed);
    SOLO_PICK.store(0, Ordering::Relaxed);
    SOLO_SWITCH.store(0, Ordering::Relaxed);
    for p in &SOLO_PARKED {
        p.store(false, Ordering::Relaxed);
    }
    PLAYER_DAMAGE_PREV_ENTRY.store(i32::MAX, Ordering::Relaxed);
    PLAYER_DAMAGE_LAST_STORED.store(DAMAGE_UNKNOWN, Ordering::Relaxed);
    PLAYER_DAMAGE_ROW_WRITTEN.store(DAMAGE_UNKNOWN, Ordering::Relaxed);
    PLAYER_DAMAGE_TITLE.reset();
    PLAYER_COUNT_TITLE.reset();
    reset_kb_mode_panes();
    ROW_HELP.store(0, Ordering::Relaxed);
    ROW_HELP_ROOT.store(0, Ordering::Relaxed);
}

/// An entry's damage now, as the whole number the HUD shows (0-999); None without a fighter.
unsafe fn current_damage(entry: i32) -> Option<i32> {
    let fm_addr = training_mod_sync::read(&FIGHTER_MANAGER_ADDR);
    if fm_addr == 0 {
        return None;
    }
    let fm = *(fm_addr as *mut *mut app::FighterManager);
    if fm.is_null() {
        return None;
    }
    let fighter_entry = FighterManager::get_fighter_entry(fm, app::FighterEntryID(entry)) as *mut app::FighterEntry;
    if fighter_entry.is_null() {
        return None;
    }
    let boma = app::sv_battle_object::module_accessor(FighterEntry::current_fighter_id(fighter_entry) as u32);
    if boma.is_null() {
        return None;
    }
    let damage = DamageModule::damage(boma, 0);
    if !damage.is_finite() {
        return None;
    }
    Some((damage as i32).clamp(0, DAMAGE_MAX))
}

/// Redraws the CPU Damage % row's number, as the menu does when the value changes.
unsafe fn set_damage_label(menu: *mut u8, value: i32) {
    let holder = *(menu.add(MENU_CPU_DAMAGE_LABEL) as *const usize);
    if holder == 0 {
        return;
    }
    let tb = *((holder + 16) as *const *mut TextBox);
    if !tb.is_null() {
        (*tb).set_text_string(&value.to_string());
    }
}

#[skyline::hook(offset = OFFSET_PLAYER_DAMAGE_APPLY, inline)]
pub unsafe fn player_damage_apply_hook(ctx: &mut skyline::hooks::InlineCtx) {
    if !is_team_mode() || TRAINING_MENU_ADDR.is_null() {
        return;
    }
    let entry = ctx.registers[28].x() as i32;
    if !(1..4).contains(&entry) {
        return;
    }
    let sp = (ctx.registers[29].x() - 528) as *mut i32;
    let damage_slot = sp.byte_add(36);
    let apply_slot = sp.byte_add(60);
    let cache = (ctx.registers[25].x() as *mut u8).add(CONTROLLER_DAMAGE_CACHE) as *const i32;
    let menu = TRAINING_MENU_ADDR as *mut u8;
    let row_value = menu.add(MENU_CPU_DAMAGE) as *mut i32;
    let p1_value = menu.add(MENU_P1_DAMAGE) as *mut i32;

    // First iteration of a pass: take the row's edit, run a pending switch, and decide whether this pass applies.
    if entry <= PLAYER_DAMAGE_PREV_ENTRY.load(Ordering::Relaxed) {
        let game_cached = *cache;
        let players = players_present();
        // A change on the row is that player's own setting from now on.
        let row_entry = PLAYER_DAMAGE_ROW_ENTRY.load(Ordering::Relaxed);
        if row_entry >= 0 && PLAYER_DAMAGE[row_entry as usize].load(Ordering::Relaxed) != *row_value {
            PLAYER_DAMAGE[row_entry as usize].store(*row_value, Ordering::Relaxed);
            PLAYER_DAMAGE_SET[row_entry as usize].store(true, Ordering::Relaxed);
        }
        // A player nobody set starts from the damage they have now (TAIGA-1-US-10). The game is paused while the
        // menu is open, so this is the damage at the open.
        for &e in &players {
            if !PLAYER_DAMAGE_SET[e as usize].load(Ordering::Relaxed) {
                if let Some(now) = current_damage(e) {
                    PLAYER_DAMAGE[e as usize].store(now, Ordering::Relaxed);
                }
            }
        }
        if row_entry < 0 {
            // No fighter to read: P1 starts from P1 Damage %, everyone else from the row's CPU Damage %.
            own_value(&PLAYER_DAMAGE, 0, *p1_value);
            for &e in &players[1..] {
                own_value(&PLAYER_DAMAGE, e, *row_value);
            }
        }
        if let Some(mut edit) = edit_entry(&PLAYER_DAMAGE_EDIT, &players) {
            let step = PLAYER_DAMAGE_SWITCH.swap(0, Ordering::Relaxed);
            if step != 0 && players.len() > 1 {
                edit = stepped_entry(&players, edit, step);
            }
            PLAYER_DAMAGE_ROW_ENTRY.store(edit, Ordering::Relaxed);
            // Shown when the row switches players, or when the shown player's damage is followed.
            let shown = own_value(&PLAYER_DAMAGE, edit, *row_value);
            if *row_value != shown || row_entry != edit {
                *row_value = shown;
                set_damage_label(menu, shown);
                PLAYER_DAMAGE_ROW_WRITTEN.store(shown, Ordering::Relaxed);
            }
            PLAYER_DAMAGE_EDIT.store(edit, Ordering::Relaxed);
        } else {
            PLAYER_DAMAGE_SWITCH.store(0, Ordering::Relaxed);
        }
        // P1 goes through the game's own P1 Damage % path (its row is hidden), a frame later; only once P1's value
        // was set, so the game's whole-number apply never cuts P1's damage on its own.
        if PLAYER_DAMAGE_SET[0].load(Ordering::Relaxed) {
            *p1_value = own_value(&PLAYER_DAMAGE, 0, *p1_value);
        }

        // Every set entry or none, each with its own damage: when a set entry's damage changed, or the game wrote
        // its cache. The game's own flag still counts when its cache matches the row (it also sets it in a state
        // of its own, not only on a change). A session's first pass starts from the game's cache, so opening the
        // menu doesn't reset damage the fighters took. Entries nobody set are left alone (see below).
        if PLAYER_DAMAGE_LAST_STORED.load(Ordering::Relaxed) == DAMAGE_UNKNOWN {
            PLAYER_DAMAGE_LAST_STORED.store(game_cached, Ordering::Relaxed);
        }
        // The game's own flag is ignored while the row holds a value the hook put there itself: the game raises it
        // when the row's value changes, and a switch (or following a player's damage) changing it must not
        // re-apply a set player's damage. Only Left/Right on the row does (TAIGA-1-US-10; on MORTALITY, R onto P3
        // set at 12 put Falcon back from 18.7% to 12.0%).
        let row_ours = *row_value == PLAYER_DAMAGE_ROW_WRITTEN.load(Ordering::Relaxed);
        let mut dirty = game_cached != PLAYER_DAMAGE_LAST_STORED.load(Ordering::Relaxed)
            || (*apply_slot != 0 && game_cached == *row_value && !row_ours);
        for &e in &players[1..] {
            if !PLAYER_DAMAGE_SET[e as usize].load(Ordering::Relaxed) {
                continue;
            }
            if PLAYER_DAMAGE_APPLIED[e as usize].load(Ordering::Relaxed) < 0 {
                PLAYER_DAMAGE_APPLIED[e as usize].store(game_cached, Ordering::Relaxed);
            }
            dirty |= own_value(&PLAYER_DAMAGE, e, *row_value) != PLAYER_DAMAGE_APPLIED[e as usize].load(Ordering::Relaxed);
        }
        PLAYER_DAMAGE_PASS_APPLY.store(dirty, Ordering::Relaxed);
    }
    PLAYER_DAMAGE_PREV_ENTRY.store(entry, Ordering::Relaxed);

    // A player nobody set keeps the damage they have: the menu applies nothing to them (no whole-number cut, no
    // new respawn damage, Nana untouched).
    if !PLAYER_DAMAGE_SET[entry as usize].load(Ordering::Relaxed) {
        *apply_slot = 0;
        return;
    }
    let desired = own_value(&PLAYER_DAMAGE, entry, *row_value);
    *damage_slot = desired;
    ctx.registers_f[8].set_s(desired as f32);
    let apply = PLAYER_DAMAGE_PASS_APPLY.load(Ordering::Relaxed);
    *apply_slot = apply as i32;
    if apply {
        PLAYER_DAMAGE_APPLIED[entry as usize].store(desired, Ordering::Relaxed);
        PLAYER_DAMAGE_LAST_STORED.store(desired, Ordering::Relaxed);
    }
}

/// A fighter set up again (FUN_710155c020) gets its own damage, not the menu's.
#[skyline::hook(offset = OFFSET_PLAYER_DAMAGE_SETUP, inline)]
pub unsafe fn player_damage_setup_hook(ctx: &mut skyline::hooks::InlineCtx) {
    if !is_team_mode() {
        return;
    }
    let entry = ctx.registers[26].x() as i32;
    if !(1..4).contains(&entry) {
        return;
    }
    let own = PLAYER_DAMAGE[entry as usize].load(Ordering::Relaxed);
    if own >= 0 {
        ctx.registers_f[8].set_s(own as f32);
    }
}

// ---------------------------------------------------------------------------
// Doubles/Singles knockback mode (DTM-7), in the main page's Trajectory Guide row
// ---------------------------------------------------------------------------
//
// What the game does with the number of fighters (13.0.5; SSBU Reversing Agent docs/KB_PLAYER_COUNT.md):
// - FighterManager +0xF0 is a damage multiplier: battle_object.prc's unnamed list 0x1af80fd893 (1.2 for two
//   fighters, 1.0 for three to eight). The game sets it with two 1-on-1 flags, +0xEA (Bayonetta's Witch Time
//   screen effect) and +0xEB (the just-shield hitlag params and the cut-in), in FUN_710155c020 (Training: from
//   No. of CPUs, on a change) and at match setup (FUN_71014d91a0, from the entry count, for some modes).
// - The same Training code picks the hitlag cut (rule 13 of PARTNER_KNOCKBACK.md) from list 0x192e58d48b by
//   min(fighters, 8) - 2 (1, 0.925, 0.862, ...) and stores it as param 0x192e58d48b.
// - Knockback takes the hitbox's own damage (D) and the target's percent after the hit (p); the multiplier only
//   reaches it through p.
// In team mode the main page's Trajectory Guide row becomes this toggle: Doubles uses the four-fighter values,
// Singles the two-fighter ones, whatever the fighter count. Trajectory Guide moves to Other Settings' last row,
// which in team mode is free (Player Damage % covers P1 Damage %).

/// The Training menu's row value getter and setter: fn(adapter, &row) -> value and fn(adapter, &row, &value),
/// with the menu at *(adapter + 8) (sub_1bbab50 / sub_1bbacc0). Both builds' vtables point at the same offsets
/// (13.0.4 0x3cfddd8 / 0x3cfdd30, 13.0.5 0x3cfedd8 / 0x3cfed30); the getter's bytes differ only in its switch's
/// jump-table address.
const OFFSET_TRAINING_ROW_GET: usize = 0x1BBAB50;
const OFFSET_TRAINING_ROW_SET: usize = 0x1BBACC0;
/// fn(param store, hash40) -> *mut f32, a battle param's live value (FUN_71003ca970; same bytes in both builds).
const OFFSET_PARAM_REF: usize = 0x3CA970;
/// The game's battle param holder (DAT_71052b8540): *holder = the battle_object values (the per-count lists at
/// +0x2E0 hitlag cut and +0x2F8 damage multiplier), holder[4] = the live param store.
fn offset_battle_params() -> usize {
    by_version(0x52B7540, 0x52B8540)
}
const PARAM_HITSTOP_CUT: u64 = 0x192E58D48B;
const FM_DAMAGE_MUL: usize = 0xF0;
const FM_ONE_ON_ONE_EA: usize = 0xEA;
const FM_ONE_ON_ONE_EB: usize = 0xEB;
/// Index into the per-count lists: min(fighters, 8) - 2.
const COUNT_INDEX_SINGLES: usize = 0;
const COUNT_INDEX_DOUBLES: usize = 2;

const ROW_TRAJECTORY: u32 = 3;
const ROW_P1_DAMAGE: u32 = 12;
const ROW_KB_MODE: i32 = 3;
const ROW_TRAJECTORY_MOVED: i32 = 12;
const MENU_TRAJECTORY: usize = 0xB49;

const KB_MODE_TITLE: &str = "Knockback Mode";
const KB_MODE_DOUBLES: &str = "Doubles";
const KB_MODE_SINGLES: &str = "Singles";
const KB_MODE_HELP_DOUBLES: &str = "Damage and knockback as in a 4-player match.";
const KB_MODE_HELP_SINGLES: &str = "Damage and knockback as in a 1-on-1 (1.2x damage).";
const TRAJECTORY_TITLE: &str = "Trajectory Guide";
const TRAJECTORY_ON: &str = "On";
const TRAJECTORY_OFF: &str = "Off";
const TRAJECTORY_HELP_ON: &str = "Show the path launched fighters will take.";
const TRAJECTORY_HELP_OFF: &str = "Don't show the path launched fighters will take.";

/// Doubles (true, the default) or Singles knockback mode. Kept for the boot, not saved.
static KB_DOUBLES: AtomicBool = AtomicBool::new(true);

pub fn kb_mode_doubles() -> bool {
    KB_DOUBLES.load(Ordering::Relaxed)
}

/// In team mode row 3 (Trajectory Guide) reads the knockback mode (1 = Doubles) and row 12 (P1 Damage %) reads
/// Trajectory Guide.
#[skyline::hook(offset = OFFSET_TRAINING_ROW_GET)]
pub unsafe fn training_row_get_hook(adapter: *mut u8, row: *const u32) -> u32 {
    // Arena practice shows the native rows as they are (its own menu adapter, arena_native_menu).
    if is_team_mode() && !crate::training::arena_native_menu::owns_row_set() && !adapter.is_null() && !row.is_null() {
        let menu = *(adapter.add(8) as *const *mut u8);
        if !menu.is_null() {
            match *row {
                ROW_TRAJECTORY => return kb_mode_doubles() as u32,
                ROW_P1_DAMAGE => return *menu.add(MENU_TRAJECTORY) as u32,
                _ => {}
            }
        }
    }
    call_original!(adapter, row)
}

/// In team mode row 3 sets the knockback mode through the game's own On/Off path (its switch animation and
/// sound), keeping Trajectory Guide's byte as it was; row 12 flips Trajectory Guide on any change and leaves
/// P1 Damage % (+0xB64, which the mod uses for P1's damage) alone. Labels are drawn in cpu_behavior_menu_draw.
// ---------------------------------------------------------------------------
// One CPU: which one stays (TAIGA-1-US-196)
// ---------------------------------------------------------------------------
// With one CPU on No. of Players, L/R on that row picks which CPU stays. The game keeps the entries up to its count
// (+0xB40) and rebuilds them at every reset (FUN_7101508ba0 runs over count + 1 entries), so a later CPU needs the
// count raised to it: the CPUs before it are parked, as online's No. of CPUs 1 parks CPU 2 (arena_native_menu):
// STANDBY, hidden, no AI, held there every frame (a reset puts them back in play, the next frame parks them again).

/// The CPU entry kept alone with earlier CPUs parked, or 0 when no CPU is parked (the game's own entries).
static SOLO_PICK: AtomicI32 = AtomicI32::new(0);
/// A pending L/R step on the No. of Players row (-1 or 1), from the menu draw.
static SOLO_SWITCH: AtomicI32 = AtomicI32::new(0);
/// The HUD panels p2-p4 as last set for a parked CPU; shown once when it comes back.
static SOLO_PANEL_HIDDEN: [AtomicBool; 3] = [AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false)];
/// Set while the mod itself calls the row setter, so the hook passes it through.
static SOLO_INTERNAL: AtomicBool = AtomicBool::new(false);
/// Each entry's parked state as last applied to its fighter, so bringing one back happens once.
static SOLO_PARKED: [AtomicBool; 4] = [AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false)];

unsafe fn game_cpu_count() -> i32 {
    if TRAINING_MENU_ADDR.is_null() {
        return 0;
    }
    core::ptr::read_volatile((TRAINING_MENU_ADDR as *const u8).add(MENU_CPU_COUNT) as *const u32) as i32
}

/// The entries 1-3 that are CPU slots (not humans picked at CSS).
fn solo_candidates() -> Vec<i32> {
    (1..4).filter(|&e| !is_human_entry(e)).collect()
}

/// The highest human entry within the game's count (0 when P1 is the only human there).
fn highest_human(count: i32) -> i32 {
    (1..=count.min(3)).filter(|&e| is_human_entry(e)).max().unwrap_or(0)
}

/// Whether entry `entry` is a CPU parked because the player chose another CPU to stay alone.
pub unsafe fn solo_parked(entry: i32) -> bool {
    let pick = SOLO_PICK.load(Ordering::Relaxed);
    pick != 0 && is_team_mode() && !crate::training::arena::active() && (1..=game_cpu_count()).contains(&entry) && entry != pick && !is_human_entry(entry)
}

/// CPUs in play: the game's CPU entries less the parked ones.
unsafe fn solo_cpus_in_play() -> usize {
    let count = game_cpu_count();
    solo_candidates().into_iter().filter(|&e| e <= count && !solo_parked(e)).count()
}

/// Calls the game's row setter for the count, past the hook's own handling.
unsafe fn solo_set_count(count: i32) {
    if TRAINING_MENU_ADDR.is_null() {
        return;
    }
    let text = skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize;
    let holder = [0usize, TRAINING_MENU_ADDR as usize];
    let setter: unsafe extern "C" fn(usize, *const u32, *const u32) = core::mem::transmute(text + OFFSET_TRAINING_ROW_SET);
    SOLO_INTERNAL.store(true, Ordering::Relaxed);
    setter(holder.as_ptr() as usize, &(ROW_PLAYER_COUNT as u32), &(count as u32));
    SOLO_INTERNAL.store(false, Ordering::Relaxed);
}

/// Whether L/R on the No. of Players row switches CPU: one CPU in play and another CPU slot to choose.
unsafe fn solo_switchable() -> bool {
    // Online Arena practice has its own (arena_native_menu: No. of CPUs, L/R).
    is_team_mode() && !crate::training::arena::active() && solo_cpus_in_play() == 1 && solo_candidates().len() > 1
}

/// Applies a pending L/R step: the next CPU slot stays, the count is raised or lowered to it, earlier CPUs parked.
unsafe fn solo_apply_switch() {
    let step = SOLO_SWITCH.swap(0, Ordering::Relaxed);
    if step == 0 || !solo_switchable() {
        return;
    }
    let candidates = solo_candidates();
    let count = game_cpu_count();
    let pick = SOLO_PICK.load(Ordering::Relaxed);
    let current = if pick != 0 { pick } else { candidates.iter().copied().find(|&e| e <= count).unwrap_or(candidates[0]) };
    let at = candidates.iter().position(|&e| e == current).unwrap_or(0) as i32;
    let next = candidates[(at + step).rem_euclid(candidates.len() as i32) as usize];
    let new_count = next.max(highest_human(count)).clamp(1, 3);
    // No CPU to park when the chosen one is the first CPU slot: the game's own count does it.
    let parks = candidates.iter().any(|&e| e <= new_count && e != next);
    SOLO_PICK.store(if parks { next } else { 0 }, Ordering::Relaxed);
    if new_count != count {
        solo_set_count(new_count);
    }
}

/// The row setter for No. of Players while a CPU is parked: Right goes to two CPUs (the first two CPU slots), the
/// game's way; Left stays at one. Returns the count to pass on, or None to leave the row as it is.
unsafe fn solo_row_set(asked: i32) -> Option<i32> {
    let count = game_cpu_count();
    if SOLO_PICK.load(Ordering::Relaxed) == 0 || asked == count {
        return Some(asked);
    }
    if asked < count {
        return None;
    }
    SOLO_PICK.store(0, Ordering::Relaxed);
    let candidates = solo_candidates();
    let second = candidates.get(1).copied().unwrap_or(3);
    Some(second.max(highest_human(count)).clamp(1, 3))
}

/// Right on No. of Players while the last CPU slot is the one kept: the game's count is already 3, its highest, so the
/// game never asks for more and `solo_row_set` isn't called with a step. Goes to two CPUs as Right does below 3. Called on
/// release, so the game can't take the same press as a second step.
unsafe fn solo_right_at_max() {
    if SOLO_PICK.load(Ordering::Relaxed) == 0 || crate::training::arena::active() || game_cpu_count() != 3 {
        return;
    }
    if let Some(count) = solo_row_set(4) {
        solo_set_count(count);
    }
}

/// Every frame for each fighter in team mode: holds a parked CPU out of play, or brings it back once. Returns
/// whether the fighter is parked (the caller skips its CPU behavior).
pub unsafe fn solo_park_tick(boma: &mut BattleObjectModuleAccessor, entry: i32) -> bool {
    if !(1..4).contains(&entry) {
        return false;
    }
    let want = solo_parked(entry);
    let was = SOLO_PARKED[entry as usize].swap(want, Ordering::Relaxed);
    if want {
        let status = StatusModule::status_kind(boma);
        if status != *FIGHTER_STATUS_KIND_STANDBY && status != *FIGHTER_STATUS_KIND_DEAD {
            KineticModule::clear_speed_all(boma);
            StatusModule::change_status_request(boma, *FIGHTER_STATUS_KIND_STANDBY, false);
        }
        VisibilityModule::set_whole(boma, false);
        return true;
    }
    if was {
        KineticModule::clear_speed_all(boma);
        let pos = smash::phx::Vector3f { x: -30.0 + 20.0 * entry as f32, y: 12.0, z: 0.0 };
        PostureModule::set_pos(boma, &pos);
        PostureModule::set_lr(boma, -1.0);
        VisibilityModule::set_whole(boma, true);
        StatusModule::change_status_request(boma, *FIGHTER_STATUS_KIND_FALL, false);
    }
    false
}

#[skyline::hook(offset = OFFSET_TRAINING_ROW_SET)]
pub unsafe fn training_row_set_hook(adapter: *mut u8, row: *const u32, value: *const u32) {
    if crate::training::arena_native_menu::owns_row_set() {
        let original = |h: usize, r: *const u32, v: *const u32| call_original!(h as *mut u8, r, v);
        crate::training::arena_native_menu::arena_native_set(adapter as usize, row, value, &original);
        return;
    }
    if is_team_mode() && !adapter.is_null() && !row.is_null() && !value.is_null() {
        let menu = *(adapter.add(8) as *const *mut u8);
        if !menu.is_null() {
            match *row {
                0 if !SOLO_INTERNAL.load(Ordering::Relaxed) => {
                    match solo_row_set(*value as i32) {
                        Some(count) => call_original!(adapter, row, &(count as u32)),
                        None => {}
                    }
                    return;
                }
                ROW_TRAJECTORY => {
                    let doubles = *value != 0;
                    let trajectory = *menu.add(MENU_TRAJECTORY);
                    // The game's own path only redraws (and stores) when the value differs from the byte.
                    *menu.add(MENU_TRAJECTORY) = kb_mode_doubles() as u8;
                    call_original!(adapter, row, value);
                    *menu.add(MENU_TRAJECTORY) = trajectory;
                    KB_DOUBLES.store(doubles, Ordering::Relaxed);
                    return;
                }
                ROW_P1_DAMAGE => {
                    let current = *menu.add(MENU_TRAJECTORY) != 0;
                    let asked = *value as i32;
                    if asked != current as i32 {
                        *menu.add(MENU_TRAJECTORY) = (!current) as u8;
                    }
                    return;
                }
                _ => {}
            }
        }
    }
    call_original!(adapter, row, value)
}

/// The game's live knockback-count values: FighterManager's damage multiplier and 1-on-1 flags, and the hitlag cut
/// param; with the per-count lists they are read from (damage, cut). None until the battle is set up.
unsafe fn kb_targets() -> Option<(*mut f32, *mut bool, *mut bool, *mut f32, *const f32, *const f32)> {
    let text = skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize;
    let holder = *((text + offset_battle_params()) as *const usize);
    if holder == 0 {
        return None;
    }
    let values = *(holder as *const usize);
    let store = *((holder + 0x20) as *const usize);
    if values == 0 || store == 0 {
        return None;
    }
    let damage_list = *((values + 0x2F8) as *const *const f32);
    let cut_list = *((values + 0x2E0) as *const *const f32);
    if damage_list.is_null() || cut_list.is_null() {
        return None;
    }
    let fm_singleton = read(&FIGHTER_MANAGER_ADDR);
    if fm_singleton == 0 {
        return None;
    }
    let fm = *(fm_singleton as *const usize);
    if fm == 0 {
        return None;
    }
    let inner = *(fm as *const usize);
    if inner == 0 {
        return None;
    }
    type ParamRefFn = unsafe extern "C" fn(usize, u64) -> *mut f32;
    let param_ref: ParamRefFn = core::mem::transmute(text + OFFSET_PARAM_REF);
    let cut = param_ref(store, PARAM_HITSTOP_CUT);
    if cut.is_null() {
        return None;
    }
    Some(((inner + FM_DAMAGE_MUL) as *mut f32, (inner + FM_ONE_ON_ONE_EA) as *mut bool,
          (inner + FM_ONE_ON_ONE_EB) as *mut bool, cut, damage_list, cut_list))
}

/// Every frame in team mode: the damage multiplier, the 1-on-1 flags and the hitlag cut the game would use for
/// four fighters (Doubles) or two (Singles), from the game's own lists.
pub unsafe fn apply_kb_mode() {
    apply_kb_values(kb_mode_doubles());
}

/// The four-fighter (Doubles) or two-fighter (Singles) values, whatever the fighter count: offline from this console's
/// Knockback Mode row, in Arena practice from the shared row (TAIGA-1-US-215), on both consoles the same frame.
pub unsafe fn apply_kb_values(doubles: bool) {
    let Some((damage, ea, eb, cut, damage_list, cut_list)) = kb_targets() else {
        return;
    };
    let index = if doubles { COUNT_INDEX_DOUBLES } else { COUNT_INDEX_SINGLES };
    *damage = *damage_list.add(index);
    *ea = !doubles;
    *eb = !doubles;
    *cut = *cut_list.add(index);
}

/// Arena practice (TAIGA-1-US-215): the values the match had before the practice first set them, put back at its end
/// (`arena_kb_end`), so a later match never keeps a Singles practice's values (the hitlag cut is a global param).
static KB_SAVED: std::sync::Mutex<Option<(f32, bool, bool, f32)>> = std::sync::Mutex::new(None);

/// Arena practice: the shared Knockback Mode, saving the match's own values the first time.
pub unsafe fn arena_kb_apply(doubles: bool) {
    let Some((damage, ea, eb, cut, _, _)) = kb_targets() else {
        return;
    };
    if let Ok(mut saved) = KB_SAVED.lock() {
        if saved.is_none() {
            *saved = Some((*damage, *ea, *eb, *cut));
        }
    }
    apply_kb_values(doubles);
}

/// Arena practice is over on this console: the match's own values back (the fighter manager's only while it exists).
pub unsafe fn arena_kb_end() {
    let Some((d, a, b, c)) = KB_SAVED.lock().ok().and_then(|mut s| s.take()) else {
        return;
    };
    if let Some((damage, ea, eb, cut, _, _)) = kb_targets() {
        *damage = d;
        *ea = a;
        *eb = b;
        *cut = c;
    }
}

/// The value text panes (set_txt_val and set_txt_val_old) of a row part, cached for its layout root.
struct RowValue {
    row_name: &'static str,
    row: AtomicUsize,
    root: AtomicUsize,
}

impl RowValue {
    const fn new(row_name: &'static str) -> Self {
        RowValue { row_name, row: AtomicUsize::new(0), root: AtomicUsize::new(0) }
    }

    fn reset(&self) {
        self.row.store(0, Ordering::Relaxed);
        self.root.store(0, Ordering::Relaxed);
    }

    unsafe fn pane(&self, root: &Pane) -> *mut Pane {
        cached_pane(root, &self.row, &self.root, self.row_name)
    }

    /// Shows `now`, with `before` in the old-value pane the switch animation slides out.
    unsafe fn set(&self, root: &Pane, now: &str, before: &str) {
        let row = self.pane(root);
        if row.is_null() {
            return;
        }
        for (name, text) in [("set_txt_val", now), ("set_txt_val_old", before)] {
            let pane = find_pane_by_name(row, name);
            if pane.is_null() {
                continue;
            }
            let tb = (*pane).as_textbox();
            if textbox_string(tb).as_deref() != Some(text) {
                tb.set_text_string(text);
            }
        }
    }
}

static KB_MODE_TITLE_ROW: RowTitle = RowTitle::new("set_main_03");
static KB_MODE_VALUE: RowValue = RowValue::new("set_main_03");
static TRAJECTORY_TITLE_ROW: RowTitle = RowTitle::new("set_others_05");
static TRAJECTORY_VALUE: RowValue = RowValue::new("set_others_05");

fn reset_kb_mode_panes() {
    KB_MODE_TITLE_ROW.reset();
    KB_MODE_VALUE.reset();
    TRAJECTORY_TITLE_ROW.reset();
    TRAJECTORY_VALUE.reset();
}

/// Team mode: Knockback Mode in the main page's third row, Trajectory Guide in Other Settings' last row, each
/// with its own value text and help. Outside team mode the titles go back to the game's.
unsafe fn kb_mode_menu_draw(root: &Pane, menu: *const u8, team: bool, cursor: i32) {
    if !team {
        KB_MODE_TITLE_ROW.update(root, None, None);
        TRAJECTORY_TITLE_ROW.update(root, None, None);
        return;
    }
    let doubles = kb_mode_doubles();
    let trajectory = *menu.add(MENU_TRAJECTORY) != 0;
    KB_MODE_TITLE_ROW.update(root, None, Some(KB_MODE_TITLE));
    // The game's own (localized) Trajectory Guide title, as read off its row before the rename.
    let trajectory_title = KB_MODE_TITLE_ROW.original.lock().unwrap().clone();
    TRAJECTORY_TITLE_ROW.update(root, None, Some(trajectory_title.as_deref().unwrap_or(TRAJECTORY_TITLE)));
    let (now, before) = if doubles { (KB_MODE_DOUBLES, KB_MODE_SINGLES) } else { (KB_MODE_SINGLES, KB_MODE_DOUBLES) };
    KB_MODE_VALUE.set(root, now, before);
    let (now, before) = if trajectory { (TRAJECTORY_ON, TRAJECTORY_OFF) } else { (TRAJECTORY_OFF, TRAJECTORY_ON) };
    TRAJECTORY_VALUE.set(root, now, before);
    let row = TRAJECTORY_VALUE.pane(root);
    if !row.is_null() {
        (*row).set_visible(true);
    }

    let help_text = match cursor {
        ROW_KB_MODE if doubles => KB_MODE_HELP_DOUBLES,
        ROW_KB_MODE => KB_MODE_HELP_SINGLES,
        ROW_TRAJECTORY_MOVED if trajectory => TRAJECTORY_HELP_ON,
        ROW_TRAJECTORY_MOVED => TRAJECTORY_HELP_OFF,
        _ => return,
    };
    let help = cached_pane(root, &ROW_HELP, &ROW_HELP_ROOT, "set_txt_help_00");
    if !help.is_null() {
        let tb = (*help).as_textbox();
        if textbox_string(tb).as_deref() != Some(help_text) {
            tb.set_text_string(help_text);
        }
    }
}

/// The help footer's row text (set_txt_help_00), with the layout root it was found in.
static ROW_HELP: AtomicUsize = AtomicUsize::new(0);
static ROW_HELP_ROOT: AtomicUsize = AtomicUsize::new(0);

/// A pane by name, cached for its layout root and checked by name before use (as RowTitle).
unsafe fn cached_pane(root: &Pane, cache: &AtomicUsize, cache_root: &AtomicUsize, name: &str) -> *mut Pane {
    let root_addr = root as *const Pane as usize;
    let mut pane = cache.load(Ordering::Relaxed) as *mut Pane;
    let new_root = cache_root.swap(root_addr, Ordering::Relaxed) != root_addr;
    if new_root || (!pane.is_null() && !pane_named(pane, name)) {
        pane = find_pane_by_name(root as *const Pane, name);
        cache.store(pane as usize, Ordering::Relaxed);
    }
    pane
}

/// Previous L (bit 0), R (bit 1) and A (bit 2) state for the switch's edge detection.
static CPU_BEHAVIOR_PREV_BUTTONS: AtomicU64 = AtomicU64::new(0);
/// L (bit 0) or R (bit 1) pressed alone and still held: released without the other shoulder or A joining it,
/// it is a switch. Pressed first, L of L+R+A switched CPUs (13.0.5 hardware, 40 ms before R).
static CPU_BEHAVIOR_TAP: AtomicU64 = AtomicU64::new(0);
/// The key help the mod adds to the Training menu's top bar (`btn_keyhelp_cpu`, a com_btn_keyhelp_00 part next
/// to Y Camera, hidden in the layout; SSBU Reversing Agent scripts/layout_add_keyhelp.py adds it to
/// src/static/layout.arc), and the layout root it was found in. Same lifetime rules as the title below.
static CPU_BEHAVIOR_KEY_HELP: AtomicUsize = AtomicUsize::new(0);
static CPU_BEHAVIOR_KEY_HELP_ROOT: AtomicUsize = AtomicUsize::new(0);
/// The icon and text x inside the part (its own are 7 and 53, for one icon). The icon text grows left: at 7,
/// "L/R" ran from 38 px before the part into "Camera". Measured on 13.0.5 hardware: the icon moves about 1.24
/// px per unit (a scaled parent), the text 1:1. At these x, L starts about 41 px after "Camera" (the game's gaps
/// are 42-46) and the text about 11 px after R (the game's Y to "Camera" is 10).
const CPU_BEHAVIOR_KEY_HELP_ICON_X: f32 = 42.0;
const CPU_BEHAVIOR_KEY_HELP_TEXT_X: f32 = 109.0;
/// A main-menu row whose title names the CPU it edits, e.g. "CPU Behavior (P3)": the row pane (`row_name`), its
/// title text pane, the layout root they were found in, and the game's own title. Cleared for each Training
/// session and checked by name before use: a new session's layout can sit at the old one's address, and a stale
/// title pointer then wrote " (P3)" into an unrelated text box every frame (seen on 13.0.5 hardware after Quit
/// Training and back).
struct RowTitle {
    row_name: &'static str,
    row: AtomicUsize,
    title: AtomicUsize,
    root: AtomicUsize,
    original: std::sync::Mutex<Option<String>>,
}

impl RowTitle {
    const fn new(row_name: &'static str) -> Self {
        RowTitle {
            row_name,
            row: AtomicUsize::new(0),
            title: AtomicUsize::new(0),
            root: AtomicUsize::new(0),
            original: std::sync::Mutex::new(None),
        }
    }

    fn reset(&self) {
        self.row.store(0, Ordering::Relaxed);
        self.title.store(0, Ordering::Relaxed);
        self.root.store(0, Ordering::Relaxed);
    }

    /// The game's title (or `name`), plus " (Pn)" while `cpu` is set. Writes only when the text differs.
    unsafe fn update(&self, root: &Pane, cpu: Option<i32>, name: Option<&str>) {
        let root_addr = root as *const Pane as usize;
        let row = self.row.load(Ordering::Relaxed) as *const Pane;
        let title = self.title.load(Ordering::Relaxed) as *mut Pane;
        let cached_ok = !row.is_null()
            && !title.is_null()
            && pane_named(row, self.row_name)
            && pane_named(title, "set_txt_title");
        let new_root = self.root.swap(root_addr, Ordering::Relaxed) != root_addr;
        // Look the panes up again for a new root, or when cached ones no longer carry their names (not every
        // frame when the row is simply missing).
        let title = if cached_ok && !new_root {
            title
        } else if new_root || !row.is_null() || !title.is_null() {
            let row = find_pane_by_name(root as *const Pane, self.row_name);
            let title = if row.is_null() { core::ptr::null_mut() } else { find_pane_by_name(row, "set_txt_title") };
            self.row.store(row as usize, Ordering::Relaxed);
            self.title.store(title as usize, Ordering::Relaxed);
            title
        } else {
            core::ptr::null_mut()
        };
        if title.is_null() {
            return;
        }
        let tb = (*title).as_textbox();
        let current = match textbox_string(tb) {
            Some(s) => s,
            None => return,
        };
        let mut original = self.original.lock().unwrap();
        if (!current.ends_with(')') && Some(current.as_str()) != name) || original.is_none() {
            *original = Some(current.clone());
        }
        let base = match name.or(original.as_deref()) {
            Some(s) => s,
            None => return,
        };
        let want = match cpu {
            Some(e) => format!("{} (P{})", base, e + 1),
            None => base.to_string(),
        };
        if current != want {
            tb.set_text_string(&want);
        }
    }
}

static CPU_BEHAVIOR_TITLE: RowTitle = RowTitle::new("set_main_04");
static PLAYER_DAMAGE_TITLE: RowTitle = RowTitle::new("set_main_01");
/// The main page's first row, the game's "No. of CPUs" (+0xB40, cursor row 0). Team Training lets several humans
/// play and every fighter is a player, so in team mode it reads "No. of Players" and shows the fighter count: the
/// game's value (the entries after P1, clamped to 1-3 by the menu handler, FUN_7101bbacc0 case 0 on 13.0.5) plus
/// P1, so 2-4 on screen. The game keeps reading its own value. Solo keeps the game's title and number (DTM-5).
static PLAYER_COUNT_TITLE: RowTitle = RowTitle::new("set_main_00");
const PLAYER_COUNT_TITLE_TEXT: &str = "No. of Players";
const PLAYER_COUNT_HELP_TEXT: &str = "Increase or decrease the number of players.";
const ROW_PLAYER_COUNT: i32 = 0;
const MENU_CPU_COUNT: usize = 0xB40;
/// The No. of CPUs row's label holder: the menu writes the number into the text box at holder + 16, as with
/// MENU_CPU_DAMAGE_LABEL (FUN_7101bbacc0 case 0, `*(menu + 0x3b0) + 0x10`, on 13.0.5).
const MENU_CPU_COUNT_LABEL: usize = 0x3B0;

/// Team mode: the row's number as players (P1 included), rewritten whenever the menu has drawn its own value.
unsafe fn update_player_count_label(menu: *const u8) {
    let holder = *(menu.add(MENU_CPU_COUNT_LABEL) as *const usize);
    if holder == 0 {
        return;
    }
    let tb = *((holder + 16) as *const *mut TextBox);
    if tb.is_null() {
        return;
    }
    let cpus = core::ptr::read_volatile(menu.add(MENU_CPU_COUNT) as *const u32);
    // Parked CPUs (TAIGA-1-US-196) aren't players.
    let parked = (1..=cpus as i32).filter(|&e| solo_parked(e)).count() as u32;
    let want = (cpus + 1 - parked).to_string();
    if textbox_string(&*tb).as_deref() != Some(want.as_str()) {
        (*tb).set_text_string(&want);
    }
}

/// Whether a pane is named exactly `name`.
unsafe fn pane_named(pane: *const Pane, name: &str) -> bool {
    let stored = &(*pane).name;
    let bytes = name.as_bytes();
    bytes.len() < stored.len()
        && bytes.iter().zip(stored.iter()).all(|(a, b)| *a == *b as u8)
        && stored[bytes.len()] == 0
}

/// L (bit 0), R (bit 1), A (bit 2) and Right (bit 3) held on any controller, from the game's controller state (a GameCube
/// controller's L and R triggers read as l() and r() there too), or from the HID poll before the game has
/// controllers.
unsafe fn switch_buttons_held() -> u64 {
    let mut held = 0;
    let mut any = false;
    for ptr in CONTROLLER_PTRS.iter() {
        let addr = ptr.load(Ordering::Relaxed);
        if addr != 0 {
            any = true;
            let b = (*(addr as *const Controller)).current_buttons;
            held |= (b.l() || b.real_digital_l()) as u64
                | ((b.r() || b.real_digital_r()) as u64) << 1
                | (b.a() as u64) << 2
                | ((b.dpad_right() || b.l_right()) as u64) << 3;
        }
    }
    if !any {
        ensure_hid_poll_thread();
        let buttons = HID_POLL_CURRENT.load(Ordering::Relaxed);
        held = (buttons & HID_L != 0) as u64
            | ((buttons & HID_R != 0) as u64) << 1
            | ((buttons & HID_A != 0) as u64) << 2
            | ((buttons & HID_RIGHT != 0) as u64) << 3;
    }
    held
}

/// The key help shows "L/R" and `text` (e.g. "Switch CPU") while `text` is set, and is hidden otherwise. Its
/// icons are the L and R glyphs for P1's controller, as the mod's own menu picks them.
unsafe fn cpu_behavior_key_help(root: &Pane, text: Option<&str>) {
    let root_addr = root as *const Pane as usize;
    let mut part = CPU_BEHAVIOR_KEY_HELP.load(Ordering::Relaxed) as *mut Pane;
    let new_root = CPU_BEHAVIOR_KEY_HELP_ROOT.swap(root_addr, Ordering::Relaxed) != root_addr;
    if new_root || (!part.is_null() && !pane_named(part, "btn_keyhelp_cpu")) {
        part = find_pane_by_name(root as *const Pane, "btn_keyhelp_cpu");
        CPU_BEHAVIOR_KEY_HELP.store(part as usize, Ordering::Relaxed);
    }
    if part.is_null() {
        return;
    }
    (*part).set_visible(text.is_some());
    let text = match text {
        Some(t) => t,
        None => return,
    };
    let icon = find_pane_by_name(part, "set_txt_icon");
    let help = find_pane_by_name(part, "set_txt_help");
    if icon.is_null() || help.is_null() {
        return;
    }
    let glyphs: [u16; 3] = if read(&crate::common::menu::P1_CONTROLLER_STYLE) == ControllerStyle::GCController {
        [0xE204, b'/' as u16, 0xE205]
    } else {
        [0xE0E4, b'/' as u16, 0xE0E5]
    };
    let icon_tb = (*icon).as_textbox();
    let want = String::from_utf16_lossy(&glyphs);
    if textbox_string(icon_tb).as_deref() != Some(want.as_str()) {
        // A placeholder of the same length sizes the buffer, then the glyphs go in as UTF-16 (as set_icon_text).
        icon_tb.set_text_string("L/R");
        if !icon_tb.text_buf.is_null() && icon_tb.text_len as usize == glyphs.len() {
            let buf = icon_tb.text_buf as *mut u16;
            for (i, g) in glyphs.iter().enumerate() {
                *buf.add(i) = *g;
            }
        }
    }
    let help_tb = (*help).as_textbox();
    if textbox_string(help_tb).as_deref() != Some(text) {
        help_tb.set_text_string(text);
    }
    (*icon).pos_x = CPU_BEHAVIOR_KEY_HELP_ICON_X;
    (*help).pos_x = CPU_BEHAVIOR_KEY_HELP_TEXT_X;
}

/// From the info_training draw, in team mode: L or R on the Player Damage % row switches player, on the CPU
/// Behavior row CPU (when there are two or more), the top key-help bar says so, and each row's title says whom
/// it edits. The Trajectory Guide row is Knockback Mode, and Trajectory Guide sits in Other Settings' P1 Damage %
/// row (Player Damage % covers P1).
pub unsafe fn cpu_behavior_menu_draw(root: &Pane, menu_open: bool) {
    if TRAINING_MENU_ADDR.is_null() {
        return;
    }
    let menu = TRAINING_MENU_ADDR as *const u8;
    let team = is_team_mode();
    let cpus = if team { cpu_entries() } else { Vec::new() };
    let players = if team { players_present() } else { Vec::new() };
    let cursor = if menu_open { core::ptr::read_volatile(menu.add(MENU_CURSOR_ROW) as *const i32) } else { -1 };
    let switch = match cursor {
        ROW_CPU_BEHAVIOR if cpus.len() > 1 => Some((&CPU_BEHAVIOR_SWITCH, "Switch CPU")),
        ROW_CPU_DAMAGE if players.len() > 1 => Some((&PLAYER_DAMAGE_SWITCH, "Switch Player")),
        ROW_PLAYER_COUNT if team && solo_switchable() => Some((&SOLO_SWITCH, "Switch CPU")),
        _ => None,
    };

    // A tap of one shoulder alone, on release: L+R+A is the game's Reset Positions.
    let held = switch_buttons_held();
    let prev = CPU_BEHAVIOR_PREV_BUTTONS.swap(held, Ordering::Relaxed);
    let (pressed, released) = (held & !prev, prev & !held);
    let mut tap = CPU_BEHAVIOR_TAP.load(Ordering::Relaxed);
    for (shoulder, others) in [(0b001, 0b110), (0b010, 0b101)] {
        if pressed & shoulder != 0 && held & others == 0 {
            tap |= shoulder;
        }
        if held & others != 0 {
            tap &= !shoulder;
        }
    }
    let step = if released & tap & 0b001 != 0 {
        -1
    } else if released & tap & 0b010 != 0 {
        1
    } else {
        0
    };
    CPU_BEHAVIOR_TAP.store(tap & held, Ordering::Relaxed);
    if let Some((switch, _)) = switch {
        if step != 0 {
            switch.store(step, Ordering::Relaxed);
        }
    }
    cpu_behavior_key_help(root, switch.map(|(_, text)| text));
    solo_apply_switch();
    if cursor == ROW_PLAYER_COUNT && released & 0b1000 != 0 {
        solo_right_at_max();
    }

    let behavior_cpu = if cpus.len() > 1 { edit_entry(&CPU_BEHAVIOR_EDIT, &cpus) } else { None };
    CPU_BEHAVIOR_TITLE.update(root, behavior_cpu, None);
    if team {
        PLAYER_DAMAGE_TITLE.update(root, edit_entry(&PLAYER_DAMAGE_EDIT, &players), Some(PLAYER_DAMAGE_TITLE_TEXT));
        PLAYER_COUNT_TITLE.update(root, None, Some(PLAYER_COUNT_TITLE_TEXT));
        update_player_count_label(menu);
    } else {
        PLAYER_DAMAGE_TITLE.update(root, None, None);
        PLAYER_COUNT_TITLE.update(root, None, None);
    }

    // Knockback Mode takes Trajectory Guide's row; Trajectory Guide takes P1 Damage %'s (Other Settings), which
    // Player Damage % replaces in team mode. Keep that relocated row visible and navigable.
    kb_mode_menu_draw(root, menu, team, cursor);
    // DTM-5 and DTM-7 share the footer: only replace it for the player count/damage rows here.
    let help_text = match cursor {
        ROW_CPU_DAMAGE if team => Some(PLAYER_DAMAGE_HELP_TEXT),
        ROW_PLAYER_COUNT if team => Some(PLAYER_COUNT_HELP_TEXT),
        _ => None,
    };
    if let Some(text) = help_text {
        let help = cached_pane(root, &ROW_HELP, &ROW_HELP_ROOT, "set_txt_help_00");
        if !help.is_null() {
            let tb = (*help).as_textbox();
            if textbox_string(tb).as_deref() != Some(text) {
                tb.set_text_string(text);
            }
        }
    }
}

/// Log immediate children of a pane (for diagnostics).
unsafe fn dump_children(parent: *const Pane, label: &str) {
    use skyline::nn::ui2d::PaneNode;
    if parent.is_null() { return; }
    let sentinel = &(*parent).children_list as *const PaneNode as *mut PaneNode;
    let mut current = (*parent).children_list.next;
    let mut names = String::new();
    let mut count = 0u32;
    while current != sentinel && count < 100 {
        let child = (current as *const u8).sub(0x08) as *const Pane;
        let name = skyline::from_c_str((*child).name.as_ptr());
        if !names.is_empty() { names.push_str(", "); }
        names.push_str(&name);
        current = (*current).next;
        count += 1;
    }
    debug_log(&format!("{}: [{}]", label, names));
}

/// Log pane tree at depth 0..max_depth (for diagnostics).
unsafe fn dump_pane_tree(pane: *const Pane, depth: u32, max_depth: u32) {
    use skyline::nn::ui2d::PaneNode;
    if pane.is_null() || depth > max_depth { return; }
    let name = skyline::from_c_str((*pane).name.as_ptr());
    let indent = "  ".repeat(depth as usize);
    debug_log(&format!(
        "{}[{}] sz=({:.0},{:.0}) pos=({:.0},{:.0})",
        indent, name, (*pane).size_x, (*pane).size_y, (*pane).pos_x, (*pane).pos_y,
    ));
    let sentinel = &(*pane).children_list as *const PaneNode as *mut PaneNode;
    let mut current = (*pane).children_list.next;
    let mut count = 0u32;
    while current != sentinel && count < 200 {
        let child = (current as *const u8).sub(0x08) as *const Pane;
        dump_pane_tree(child, depth + 1, max_depth);
        current = (*current).next;
        count += 1;
    }
}

/// Cache the character select panes the draw hook changes by searching the pane tree once: the "Training"
/// text pane, and per panel the spirit button and name plate container.
unsafe fn cache_css_panes(root_pane: *const Pane) {
    // Forget the previous session's panes first. The loops below `continue`
    // when a pane isn't found, which would otherwise keep a pointer into the
    // destroyed layout.
    SPIRIT_BTN_PANES = [core::ptr::null_mut(); 4];
    NAMEPLATE_CONTAINER_PANES = [core::ptr::null_mut(); 4];
    JOIN_ANIM_HIDDEN.store(false, Ordering::Relaxed);
    let inout = find_pane_by_name(root_pane, "set_parts_inout_00");
    JOIN_ANIM_PANE = if inout.is_null() { inout } else { find_child_by_name(inout, "set_lct_controller_entry") };
    if JOIN_ANIM_PANE.is_null() {
        debug_log("WARNING: no controller-join animation pane (set_parts_inout_00/set_lct_controller_entry)");
    }

    // The "Training" title: the text box set_txt_title_00 directly under the "title" pane (read on 13.0.5
    // hardware: text "Training", a 10-character buffer). Another set_txt_title_00 sits deeper, inside
    // set_btn_02_title, Smash mode's Solo/Team Battle banner, which is hidden in Training.
    TRAINING_TEXT_PANE = core::ptr::null_mut();
    BANNER_TEXT_PANE = core::ptr::null_mut();
    let title = find_pane_by_name(root_pane, "title");
    if !title.is_null() {
        TRAINING_TEXT_PANE = find_child_by_name(title, "set_txt_title_00");
        let banner = find_child_by_name(title, "set_btn_02_title");
        if !banner.is_null() {
            BANNER_TEXT_PANE = find_pane_by_name(banner, "set_txt_title_00");
        }
    }
    if BANNER_TEXT_PANE.is_null() {
        debug_log("WARNING: no title banner text pane (title/set_btn_02_title/set_txt_title_00)");
    }
    if TRAINING_TEXT_PANE.is_null() {
        debug_log("WARNING: no title text pane (title/set_txt_title_00)");
    }

    // One-shot: dump full pane tree of chara_select_base root to find token/cursor panes.
    debug_log("=== CSS PANE TREE (chara_select_base root, depth 3) ===");
    dump_pane_tree(root_pane, 0, 3);
    debug_log("=== END CSS ROOT TREE ===");

    let panel_names = ["set_panel_1p", "set_panel_2p", "set_panel_3p", "set_panel_4p"];
    for (i, pn) in panel_names.iter().enumerate() {
        let panel = find_pane_by_name(root_pane, pn);
        if panel.is_null() { continue; }

        // Diagnostic: dump set_panel_1p subtree at depth 6 to find token/cursor panes.
        if i == 0 {
            debug_log("=== CSS set_panel_1p SUBTREE (depth 6) ===");
            dump_pane_tree(panel as *const Pane, 0, 6);
            debug_log("=== END set_panel_1p SUBTREE ===");
        }

        // Cache spirit button and nameplate container panes.
        SPIRIT_BTN_PANES[i] = find_pane_by_name(panel as *const Pane, "set_btn_sp");
        NAMEPLATE_CONTAINER_PANES[i] = find_pane_by_name(panel as *const Pane, "set_btn_name");
    }

    // Cache medal (token) and hand (cursor) Parts pane pointers.
    let medal_names = [
        "set_medal_00", "set_medal_01", "set_medal_02", "set_medal_03",
        "set_medal_04", "set_medal_05", "set_medal_06", "set_medal_07",
    ];
    for (i, name) in medal_names.iter().enumerate() {
        CSS_MEDAL_PANES[i] = find_pane_by_name(root_pane, name);
    }
    let hand_names = [
        "set_hand_00", "set_hand_01", "set_hand_02", "set_hand_03",
        "set_hand_04", "set_hand_05", "set_hand_06", "set_hand_07",
    ];
    for (i, name) in hand_names.iter().enumerate() {
        CSS_HAND_PANES[i] = find_pane_by_name(root_pane, name);
    }
    debug_log(&format!(
        "Cached medal/hand panes: medals={}, hands={}",
        CSS_MEDAL_PANES.iter().filter(|p| !p.is_null()).count(),
        CSS_HAND_PANES.iter().filter(|p| !p.is_null()).count(),
    ));
}

/// Per-player team color assignment. 0=red, 1=blue, 2=green, 3=yellow.
/// Default: P1/P3 = red(0), P2/P4 = blue(1).
static TEAM_COLORS: [AtomicU32; 4] = [
    AtomicU32::new(0), AtomicU32::new(1), AtomicU32::new(0), AtomicU32::new(1),
];

/// Set in-game portrait background colors to match team colors.
/// Called from dtm_handle_draw when layout is `info_melee` and team mode is active.
///
/// The vanilla game uses animation frame values on each player's Parts pane
/// sub-layout to select portrait colors. The first AnimTransform in the
/// anim_trans_list targets fp_bg/face_bg panes; its frame value selects the
/// color preset: 9=Red, 10=Blue, 11=Green, 12=Yellow.
pub unsafe fn melee_portrait_team_colors(root_pane: &Pane) {
    // A parked CPU's panel is hidden, as the game drops a removed CPU's (TAIGA-1-US-196).
    for (i, name) in ["p2", "p3", "p4"].iter().enumerate() {
        let parked = solo_parked(i as i32 + 1);
        // Every frame while parked: a position reset makes the game show every panel again.
        if parked || SOLO_PANEL_HIDDEN[i].load(Ordering::Relaxed) != parked {
            if let Some(panel) = crate::training::ui::pane_cache::find(root_pane, *name) {
                panel.set_visible(!parked);
                SOLO_PANEL_HIDDEN[i].store(parked, Ordering::Relaxed);
            }
        }
    }
    for (i, player_name) in ["p1", "p2", "p3", "p4"].iter().enumerate() {
        let color = TEAM_COLORS[i].load(Ordering::Relaxed);
        let target_frame = 9.0 + color as f32;

        if let Some(parent) = crate::training::ui::pane_cache::find(root_pane, *player_name) {
            let layout = &mut *parent.as_parts().layout;
            let anim_root = &mut layout.anim_trans_list as *mut AnimTransformNode;

            // The first real node in the circular list is the portrait color animation.
            let first_node = (*anim_root).next;
            if first_node.is_null() || std::ptr::eq(first_node, anim_root) {
                continue;
            }
            // AnimTransform sits right after the AnimTransformNode (at node + 0x10).
            let anim_transform = (first_node as *mut u64).add(2) as *mut AnimTransform;
            (*anim_transform).frame = target_frame;
        }
    }
}

/// Cursor color frame lookup. Human entries use "light" team color frames,
/// CPU entries use "bold" frames (same as portrait mapping).
///
/// Human: Red=0, Blue=1, Yellow=2, Green=3  (Ghidra param - 1)
/// CPU:   Red=9, Blue=10, Green=11, Yellow=12  (9 + team_color_index)
const CURSOR_FRAME_HUMAN: [f32; 4] = [0.0, 1.0, 3.0, 2.0]; // indexed by team_color

/// Set floating player cursor text colors to match team colors.
/// Called from dtm_handle_draw when layout is `info_playercursor` and team mode is active.
///
/// The pane hierarchy is: root → 720p → set_cursor_p1..p4 (Parts panes).
/// Each Parts pane's sub-layout has an anim_trans_list whose first node targets
/// set_txt_num/set_txt_name/set_pic_fp. The animation frame selects the color.
pub unsafe fn playercursor_team_colors(root_pane: &Pane) {
    for (i, cursor_name) in ["set_cursor_p1", "set_cursor_p2", "set_cursor_p3", "set_cursor_p4"]
        .iter()
        .enumerate()
    {
        if let Some(cursor_pane) = crate::training::ui::pane_cache::find(root_pane, *cursor_name) {
            // set_cursor_p* are Parts panes; read layout pointer at +0xE8
            let layout_ptr = *((cursor_pane as *const Pane as usize + 0xE8) as *const *mut Layout);
            if layout_ptr.is_null() {
                continue;
            }
            let layout = &mut *layout_ptr;
            let anim_root = &mut layout.anim_trans_list as *mut AnimTransformNode;
            let first_node = (*anim_root).next;
            if first_node.is_null() || std::ptr::eq(first_node, anim_root) {
                continue;
            }
            let anim_transform = (first_node as *mut u64).add(2) as *mut AnimTransform;
            let color = TEAM_COLORS[i].load(Ordering::Relaxed).min(3) as usize;
            let frame = if is_human_entry(i as i32) {
                CURSOR_FRAME_HUMAN[color]
            } else {
                9.0 + color as f32
            };
            (*anim_transform).frame = frame;
        }
    }
}

// ---------------------------------------------------------------------------
// CSS layout name logger — one-shot diagnostic to discover all layouts
// drawn during CSS. Captures unique layout names while CSS scene is active.
// ---------------------------------------------------------------------------
static mut CSS_LAYOUT_NAMES_LOGGED: bool = false;
static mut CSS_LAYOUT_NAMES: Option<std::collections::BTreeSet<String>> = None;

/// Called from dtm_handle_draw for every layout. When CSS scene is active,
/// dumps the `chara_select` layout tree and probes hand/medal AnimTransforms.
pub unsafe fn css_layout_name_logger(layout_name: &str) {
    let scene = CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed);
    if scene == 0 {
        CSS_LAYOUT_NAMES_LOGGED = false;
        return;
    }
    if CSS_LAYOUT_NAMES_LOGGED {
        return;
    }

    // Dump the `chara_select` layout pane tree (separate from chara_select_base).
    if layout_name == "chara_select" {
        // Get root pane from the Layout* that dtm_handle_draw receives.
        // We can't access it here directly, so use a flag + do it in css_btn_rule_draw.
        // Instead, just mark that we've seen it. The actual dump happens below.
    }

    // Wait for chara_select_base draw to probe hand/medal panes.
    if layout_name != "chara_select_base" {
        return;
    }

    static CSS_DIAG_FRAME: AtomicU32 = AtomicU32::new(0);
    let frame = CSS_DIAG_FRAME.fetch_add(1, Ordering::Relaxed);
    // Wait 180 frames to ensure CSS is fully initialized.
    if frame != 180 {
        return;
    }
    CSS_LAYOUT_NAMES_LOGGED = true;
}

/// Probe a Parts pane's AnimTransform list and log frame values.
unsafe fn probe_parts_anim(pane: *const Pane, label: &str) {
    if pane.is_null() {
        debug_log(&format!("  {}: NULL pane", label));
        return;
    }
    // Parts pane has layout ptr at +0xE8.
    let layout_ptr = *((pane as usize + 0xE8) as *const *mut Layout);
    if layout_ptr.is_null() {
        debug_log(&format!("  {}: layout ptr at +0xE8 is NULL (not a Parts pane?)", label));
        return;
    }
    let layout = &*layout_ptr;
    let layout_name = skyline::from_c_str(layout.layout_name);
    debug_log(&format!("  {}: sub-layout = '{}'", label, layout_name));

    // Walk anim_trans_list (circular linked list).
    let anim_root = &layout.anim_trans_list as *const AnimTransformNode;
    let mut node = (*anim_root).next;
    let mut idx = 0u32;
    while !node.is_null() && !std::ptr::eq(node, anim_root) && idx < 10 {
        let anim = (node as *const u64).add(2) as *const AnimTransform;
        let frame_val = (*anim).frame;
        // Try to read animation name if available.
        debug_log(&format!("    anim[{}]: frame={:.1}", idx, frame_val));
        node = (*node).next;
        idx += 1;
    }
    if idx == 0 {
        debug_log(&format!("  {}: anim_trans_list is EMPTY", label));
    }
}

/// One-shot diagnostic: probe hand/medal panes for AnimTransform data.
/// Called from css_btn_rule_draw after the logger sets the flag.
pub unsafe fn css_probe_hand_medal(root_pane: &Pane) {
    static PROBED: AtomicBool = AtomicBool::new(false);
    if PROBED.swap(true, Ordering::SeqCst) {
        return;
    }

    debug_log("=== CSS HAND/MEDAL ANIMTRANSFORM PROBE ===");

    // Probe set_hand_00 and set_hand_01 (cursors).
    for name in &["set_hand_00", "set_hand_01", "set_hand_02", "set_hand_03"] {
        let pane = find_pane_by_name(root_pane as *const Pane, name);
        probe_parts_anim(pane, name);
    }

    // Probe set_medal_00 through set_medal_03 (tokens).
    for name in &["set_medal_00", "set_medal_01", "set_medal_02", "set_medal_03"] {
        let pane = find_pane_by_name(root_pane as *const Pane, name);
        probe_parts_anim(pane, name);
    }

    // Probe set_medal_hold_00 through set_medal_hold_03.
    for name in &["set_medal_hold_00", "set_medal_hold_01", "set_medal_hold_02", "set_medal_hold_03"] {
        let pane = find_pane_by_name(root_pane as *const Pane, name);
        probe_parts_anim(pane, name);
    }

    // Probe set_medal_over_00 through set_medal_over_03.
    for name in &["set_medal_over_00", "set_medal_over_01", "set_medal_over_02", "set_medal_over_03"] {
        let pane = find_pane_by_name(root_pane as *const Pane, name);
        probe_parts_anim(pane, name);
    }

    // Also dump deeper into set_hand_00 subtree.
    let hand0 = find_pane_by_name(root_pane as *const Pane, "set_hand_00");
    if !hand0.is_null() {
        debug_log("=== set_hand_00 SUBTREE (depth 4) ===");
        dump_pane_tree(hand0, 0, 4);
    }

    let medal0 = find_pane_by_name(root_pane as *const Pane, "set_medal_00");
    if !medal0.is_null() {
        debug_log("=== set_medal_00 SUBTREE (depth 4) ===");
        dump_pane_tree(medal0, 0, 4);
    }

    debug_log("=== END HAND/MEDAL PROBE ===");
}

/// DTM-2 diagnostic (`dtm2_pane_dump` builds only): player 2's panel on the character select (`set_panel_2p` in
/// chara_select_base), every pane with visibility, alpha, position, size and scale, appended to DTM2_PANES_LOG in one write.
/// Every 1200 draws of a chara_select_base root from its 600th (six dumps, about every 20 s from 10 s), in any mode, so Smash
/// mode's Team Battle and Team Training can be diffed (the CPU Lv. bar). Tab-separated lines starting "PS".
#[cfg(feature = "dtm2_pane_dump")]
const DTM2_PANES_LOG: &str = "sd:/ultimate/TrainingModpack/dtm2_panes.log";
#[cfg(feature = "dtm2_pane_dump")]
pub unsafe fn css_pane_state_dump(root_pane: &Pane, layout_name: &str) {
    if layout_name != "chara_select_base" {
        return;
    }
    static SEEN_ROOT: AtomicUsize = AtomicUsize::new(0);
    static DRAWS: AtomicU32 = AtomicU32::new(0);
    let root = root_pane as *const Pane as usize;
    if SEEN_ROOT.swap(root, Ordering::Relaxed) != root {
        DRAWS.store(0, Ordering::Relaxed);
    }
    let d = DRAWS.fetch_add(1, Ordering::Relaxed);
    if d > 6600 || d % 1200 != 600 {
        return;
    }
    let panel = find_pane_by_name(root_pane as *const Pane, "set_panel_2p");
    if panel.is_null() {
        return;
    }
    let mode = {
        let scene = CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed);
        if scene == 0 { "other".to_string() } else { format!("training scene, team={}", is_team_mode()) }
    };
    unsafe fn walk(pane: *const Pane, path: &str, depth: u32, out: &mut String, n: &mut u32) {
        use core::fmt::Write;
        use skyline::nn::ui2d::PaneNode;
        if pane.is_null() || depth > 14 || *n > 6000 {
            return;
        }
        let name = skyline::from_c_str((*pane).name.as_ptr());
        let here = if path.is_empty() { name.clone() } else { format!("{}/{}", path, name) };
        let p = &*pane;
        let _ = writeln!(
            out,
            "PS\t{}\tvis={}\ta={}\tga={}\tpos={:.1},{:.1}\tsz={:.1},{:.1}\tsc={:.2},{:.2}",
            here, p.flags & 1, p.alpha, p.global_alpha, p.pos_x, p.pos_y, p.size_x, p.size_y, p.scale_x, p.scale_y
        );
        *n += 1;
        let sentinel = &(*pane).children_list as *const PaneNode as *mut PaneNode;
        let mut current = (*pane).children_list.next;
        let mut count = 0u32;
        while current != sentinel && count < 300 {
            let child = (current as *const u8).sub(0x08) as *const Pane;
            walk(child, &here, depth + 1, out, n);
            current = (*current).next;
            count += 1;
        }
    }
    let mut text = String::with_capacity(1 << 18);
    let mut n = 0u32;
    walk(panel as *const Pane, "", 0, &mut text, &mut n);
    use std::io::Write;
    if let Ok(mut f) = std::fs::OpenOptions::new().create(true).append(true).open(DTM2_PANES_LOG) {
        let _ = write!(
            f,
            "PS BEGIN draw={} root={:#x} ({})\n{}PS END panes={}\n",
            d, root, mode, text, n
        );
    }
}

/// One-shot dump of the `chara_select` layout (separate from chara_select_base).
pub unsafe fn css_dump_chara_select_layout(root_pane: &Pane, layout_name: &str) {
    if layout_name != "chara_select" {
        return;
    }
    let scene = CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed);
    if scene == 0 {
        return;
    }
    static DUMPED: AtomicBool = AtomicBool::new(false);
    if DUMPED.swap(true, Ordering::SeqCst) {
        return;
    }
    debug_log("=== CHARA_SELECT LAYOUT PANE TREE (depth 4) ===");
    dump_pane_tree(root_pane as *const Pane, 0, 4);
    debug_log("=== END CHARA_SELECT LAYOUT ===");
}

// ---------------------------------------------------------------------------
// Loupe / Radar diagnostic dump — one-shot pane tree + anim probe
// ---------------------------------------------------------------------------
// Hardware 13.0.4 test35-37 completes this probe; Eden stalls in the arrow
// material reads. Gate the reads themselves, not just their log output.
#[cfg(feature = "doubles_ui_diagnostics")]
pub unsafe fn loupe_radar_diagnostic_dump(root_pane: &Pane, layout_name: &str) {
    match layout_name {
        "info_loupe" => {
            static DUMPED_LOUPE: AtomicBool = AtomicBool::new(false);
            if DUMPED_LOUPE.swap(true, Ordering::SeqCst) { return; }
            debug_log("=== INFO_LOUPE PANE TREE (depth 5) ===");
            dump_pane_tree(root_pane as *const Pane, 0, 5);
            debug_log("=== END INFO_LOUPE ===");

            // Probe per-player loupe Parts panes for AnimTransform data.
            for i in 1..=4 {
                let name = format!("set_parts_loupe_p{}", i);
                let pane = find_pane_by_name(root_pane as *const Pane, &name);
                probe_parts_anim(pane, &name);
            }
            // Probe arrow panes for color animations.
            for i in 0..4 {
                let name_l = format!("set_parts_arrow_l_{:02}", i);
                let name_r = format!("set_parts_arrow_r_{:02}", i);
                let pane_l = find_pane_by_name(root_pane as *const Pane, &name_l);
                let pane_r = find_pane_by_name(root_pane as *const Pane, &name_r);
                probe_parts_anim(pane_l, &name_l);
                probe_parts_anim(pane_r, &name_r);
            }
            // Probe arrow sub-pane materials: arrow_l_a vs arrow_l for two-tone.
            // Only probe P1 left arrow (set_parts_arrow_l_00) for brevity.
            let arrow_parts = find_pane_by_name(root_pane as *const Pane, "set_parts_arrow_l_00");
            if !arrow_parts.is_null() {
                for sub_name in &["arrow_l_a", "arrow_l", "arrow_c_a", "arrow_c", "arrow_r_a", "arrow_r"] {
                    let sub = (*(arrow_parts as *const Pane)).find_pane_by_name_recursive(sub_name);
                    if let Some(p) = sub {
                        // Try as Picture pane (material at as_picture())
                        let picture = p.as_picture();
                        let mat = &*picture.material;
                        let w = read_material_color(mat, MaterialColorType::WhiteColor);
                        let b = read_material_color(mat, MaterialColorType::BlackColor);
                        debug_log(&format!(
                            "  ARROW_MAT {}: white=({},{},{},{}) black=({},{},{},{})",
                            sub_name, w.r, w.g, w.b, w.a, b.r, b.g, b.b, b.a
                        ));
                    } else {
                        debug_log(&format!("  ARROW_MAT {}: pane NOT FOUND", sub_name));
                    }
                }
            }
            debug_log("=== END LOUPE ANIM PROBE ===");
        }
        "info_radar_a" => {
            static DUMPED_RADAR_A: AtomicBool = AtomicBool::new(false);
            if DUMPED_RADAR_A.swap(true, Ordering::SeqCst) { return; }
            debug_log("=== INFO_RADAR_A PANE TREE (depth 5) ===");
            dump_pane_tree(root_pane as *const Pane, 0, 5);
            debug_log("=== END INFO_RADAR_A ===");
            // Probe radar marker panes.
            for i in 1..=4 {
                let name = format!("set_parts_marker_{:02}", i);
                let pane = find_pane_by_name(root_pane as *const Pane, &name);
                probe_parts_anim(pane, &name);
            }
            debug_log("=== END RADAR_A MARKER PROBE ===");
        }
        "info_radar_b" => {
            static DUMPED_RADAR_B: AtomicBool = AtomicBool::new(false);
            if DUMPED_RADAR_B.swap(true, Ordering::SeqCst) { return; }
            debug_log("=== INFO_RADAR_B PANE TREE (depth 5) ===");
            dump_pane_tree(root_pane as *const Pane, 0, 5);
            debug_log("=== END INFO_RADAR_B ===");
        }
        _ => {}
    }
}

// ---------------------------------------------------------------------------
// Loupe (off-screen indicator) team colors
// ---------------------------------------------------------------------------

/// Set loupe bubble and arrow colors to match team colors.
/// Called from dtm_handle_draw when layout is `info_loupe` and team mode is active.
///
/// The `set_parts_loupe_p%d` Parts panes (sub-layout `info_loupe_lct_00`) each
/// have an anim_trans_list where anim[0] (`p_col`) controls the bubble color.
/// Frame mapping: 10=Red, 11=Blue, 12=Yellow(?), 13=Green(?) — base 10.
///
/// The `set_parts_arrow_{l,r}_%02d` Parts panes (sub-layout `info_melee_lct_arrow`)
/// have anim[0]=arrow_anim, anim[1]=arrow_color. Same base 10 mapping.
/// Known issue: Green team (frame 12) shows as dark blue for trio arrows.
pub unsafe fn loupe_team_colors(root_pane: &Pane) {
    // Loupe bubbles: set_parts_loupe_p1 through p4 (1-indexed).
    const LOUPE_NAMES: [&str; 4] =
        ["set_parts_loupe_p1", "set_parts_loupe_p2", "set_parts_loupe_p3", "set_parts_loupe_p4"];
    for i in 0..4usize {
        let color = TEAM_COLORS[i].load(Ordering::Relaxed);
        let target_frame = 10.0 + color as f32;

        if let Some(pane) = crate::training::ui::pane_cache::find(root_pane, LOUPE_NAMES[i]) {
            let layout_ptr = *((pane as *const Pane as usize + 0xE8) as *const *mut Layout);
            if layout_ptr.is_null() { continue; }
            let layout = &mut *layout_ptr;
            let anim_root = &mut layout.anim_trans_list as *mut AnimTransformNode;
            let first_node = (*anim_root).next;
            if first_node.is_null() || std::ptr::eq(first_node, anim_root) { continue; }
            let anim_transform = (first_node as *mut u64).add(2) as *mut AnimTransform;
            (*anim_transform).frame = target_frame;
        }
    }

    // Directional trio arrows: set_parts_arrow_{l,r}_%02d (0-indexed).
    // Two-tone mechanism:
    //   - _a panes (arrow_l_a etc): colored by arrow_color animation (light variant)
    //   - inner panes (arrow_l etc): colored by material black_color (dark variant)
    //   - arrow_anim alternates visibility between them
    // Arrow color paired frames: 9/10=Red, 11/12=Blue, 13/14=Yellow, 15/16=Green.
    const ARROW_COLOR_FRAME: [f32; 4] = [9.0, 11.0, 15.0, 13.0];
    //                       team_color: Red   Blue  Green Yellow
    // Dark variant material colors for inner panes (matching vanilla P1 red = 255,4,4,0).
    const ARROW_DARK_COLOR: [ResColor; 4] = [
        ResColor { r: 255, g: 4, b: 4, a: 0 },     // Red
        ResColor { r: 4, g: 4, b: 255, a: 0 },      // Blue
        ResColor { r: 4, g: 255, b: 4, a: 0 },      // Green
        ResColor { r: 255, g: 255, b: 4, a: 0 },    // Yellow
    ];
    // set_parts_arrow_{l,r}_00 through _03 (0-indexed).
    const ARROW_NAMES: [[&str; 4]; 2] = [
        ["set_parts_arrow_l_00", "set_parts_arrow_l_01", "set_parts_arrow_l_02", "set_parts_arrow_l_03"],
        ["set_parts_arrow_r_00", "set_parts_arrow_r_01", "set_parts_arrow_r_02", "set_parts_arrow_r_03"],
    ];
    for i in 0..4usize {
        let color = TEAM_COLORS[i].load(Ordering::Relaxed).min(3) as usize;
        let target_frame = ARROW_COLOR_FRAME[color];
        let dark_color = &ARROW_DARK_COLOR[color];

        for side in &ARROW_NAMES {
            if let Some(pane) = crate::training::ui::pane_cache::find(root_pane, side[i]) {
                let layout_ptr = *((pane as *const Pane as usize + 0xE8) as *const *mut Layout);
                if layout_ptr.is_null() { continue; }
                let layout = &mut *layout_ptr;
                let anim_root = &mut layout.anim_trans_list as *mut AnimTransformNode;
                let first_node = (*anim_root).next;
                if first_node.is_null() || std::ptr::eq(first_node, anim_root) { continue; }
                // Skip first (arrow_anim), get second (arrow_color).
                let second_node = (*first_node).next;
                if second_node.is_null() || std::ptr::eq(second_node, anim_root) { continue; }
                let anim_transform = (second_node as *mut u64).add(2) as *mut AnimTransform;
                (*anim_transform).frame = target_frame;

                // Also write dark color to inner panes' material black_color.
                for inner_name in &["arrow_l", "arrow_c", "arrow_r"] {
                    if let Some(inner) = crate::training::ui::pane_cache::find(pane, *inner_name) {
                        let mat = picture_material(inner as *mut Pane);
                        if !mat.is_null() {
                            (*mat).set_black_res_color(*dark_color);
                        }
                    }
                }
            }
        }
    }
}

/// Set minimap radar marker colors to match team colors.
/// Called from dtm_handle_draw when layout is `info_radar_a` and team mode is active.
///
/// `set_parts_marker_01`–`08` (1-indexed) each have anim[0] controlling color.
/// Vanilla: P1=frame 9, P2+=frame 10 (cloned default). Base appears to be 9.
pub unsafe fn radar_marker_team_colors(root_pane: &Pane) {
    const MARKER_NAMES: [&str; 4] =
        ["set_parts_marker_01", "set_parts_marker_02", "set_parts_marker_03", "set_parts_marker_04"];
    for i in 0..4usize {
        let color = TEAM_COLORS[i].load(Ordering::Relaxed);
        // Radar markers use base 9 (from probe: P1=9=red, P2=10=blue).
        let target_frame = 9.0 + color as f32;

        if let Some(pane) = crate::training::ui::pane_cache::find(root_pane, MARKER_NAMES[i]) {
            let layout_ptr = *((pane as *const Pane as usize + 0xE8) as *const *mut Layout);
            if layout_ptr.is_null() { continue; }
            let layout = &mut *layout_ptr;
            let anim_root = &mut layout.anim_trans_list as *mut AnimTransformNode;
            let first_node = (*anim_root).next;
            if first_node.is_null() || std::ptr::eq(first_node, anim_root) { continue; }
            let anim_transform = (first_node as *mut u64).add(2) as *mut AnimTransform;
            (*anim_transform).frame = target_frame;
        }
    }
}

/// P3/P4's costumes after the CSS restoration loop (TAIGA-1-US-48): the game keeps a panel's costume (its selection
/// slot's +0x48) only for entries 0/1, so P3/P4 came back in the default costume, the same as a human with that fighter's
/// default, and kept it into the match (Switch 1, 2026-11-28: P3's saved costume 1, its slot's 0; P2's 2 and 2). The
/// saved costume goes on the panel (+0x210, what `clone_write_hook` gives the match) when the panel still has the saved
/// fighter. Not through the slot: the portrait then looks for that costume's art, which P3/P4's panels don't have, and
/// stays blank; set here the portrait shows the default costume, as on the first visit.
unsafe fn restore_panel_costumes(saved_count: usize) {
    for i in 2..saved_count.min(4) {
        let panel = CSS_PANEL_PTRS[i].load(Ordering::Relaxed) as *mut u8;
        if panel.is_null() {
            continue;
        }
        let saved_hash = SAVED_CSS_HASH[i].load(Ordering::Relaxed);
        let panel_hash = core::ptr::read_volatile(panel.add(0x200) as *const u64);
        if saved_hash == 0 || panel_hash != saved_hash {
            continue;
        }
        let saved_costume = SAVED_CSS_COSTUME[i].load(Ordering::Relaxed) as u8;
        core::ptr::write_volatile(panel.add(0x210), saved_costume);
        costume_probe(&format!("restore_panel_costumes entry={} costume={}", i, saved_costume));
    }
}

/// Called from dtm_handle_draw for every layout each frame.
/// During training CSS on `chara_select_base`: polls the team mode toggle, restores saved CPU levels, hides
/// the team flags and restores the panel colours in solo mode (team mode is drawn by the game's Team
/// Battle), and hides the spirit buttons.
pub unsafe fn css_btn_rule_draw(root_pane: &Pane, layout_name: &str) {
    if layout_name != "chara_select_base" {
        return;
    }

    let scene = CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed);
    if scene == 0 {
        return;
    }

    // Poll P1 controller for team mode toggle (X button).
    poll_css_team_toggle();
    #[cfg(feature = "partner_test")]
    auto_doubles_css_step(scene);

    // Deferred CPU level restore: write saved levels to P3/P4 panels after
    // the game's CSS restoration loop has finished resetting them to default.
    if DEFERRED_CPU_LEVEL_RESTORE.swap(false, Ordering::Relaxed) {
        let saved_count = saved_restore_count();
        restore_panel_costumes(saved_count);
        let text_base = skyline::hooks::getRegionAddress(
            skyline::hooks::Region::Text,
        ) as usize;
        // FUN_7103779cd0: format number text (pane, fmt_str, arg_count, value)
        type FmtNumFn = unsafe extern "C" fn(*mut u8, *const u8, i32, i32);
        let fmt_num: FmtNumFn = core::mem::transmute(text_base + by_version(0x3779cd0, 0x377a280));
        // FUN_7103777e80: format string text (pane, fmt_str, value)
        type FmtStrFn = unsafe extern "C" fn(*mut u8, *const u8, i32);
        let fmt_str: FmtStrFn = core::mem::transmute(text_base + by_version(0x3777e80, 0x3778430));

        for i in 1..saved_count.min(4) {
            let saved_level = SAVED_CSS_CPU_LEVEL[i].load(Ordering::Relaxed) as u8;
            if saved_level == 0 {
                continue;
            }
            let panel = CSS_PANEL_PTRS[i].load(Ordering::Relaxed) as *mut u8;
            if panel.is_null() {
                continue;
            }
            // Only restore for CPU panels.
            let panel_type = core::ptr::read_volatile(panel.add(0x1F8) as *const u32);
            if panel_type != 1 {
                continue;
            }
            // Write internal level byte (panel+0x211).
            core::ptr::write_volatile(panel.add(0x211) as *mut u8, saved_level);
            // Write display level int to sub_obj+0x250 and refresh text.
            let sub_obj = core::ptr::read_volatile(panel.add(0x5e8) as *const usize);
            if sub_obj != 0 {
                let sub = sub_obj as *mut u8;
                core::ptr::write_volatile(sub.add(0x250) as *mut i32, saved_level as i32);
                // Update "LV.X" number text at sub_obj+0x88.
                fmt_num(sub.add(0x88), b"mel_chara_select_lv_n\0".as_ptr(), 1, saved_level as i32);
                // Update "cp_level_N" icon at sub_obj+0x68.
                fmt_str(sub.add(0x68), b"cp_level_%d\0".as_ptr(), *(sub.add(0x250) as *const i32));
            }
            debug_log(&format!(
                "css_draw: restored cpu_lv={} for entry={}", saved_level, i
            ));
        }
    }

    // One-shot probe of hand/medal AnimTransform data (DISABLED — crashes on stale pane ptr).
    // css_probe_hand_medal(root_pane);

    // Cache pane pointers once per CSS session. css_setup_hook clears
    // FLAG_CACHE_SCENE on every CSS entry, and the root pane check catches a
    // new layout drawn before that (both can reuse the old addresses).
    let root_addr = root_pane as *const Pane as usize;
    if FLAG_CACHE_SCENE.load(Ordering::Relaxed) != scene
        || FLAG_CACHE_ROOT.load(Ordering::Relaxed) != root_addr
    {
        FLAG_CACHE_SCENE.store(scene, Ordering::Relaxed);
        FLAG_CACHE_ROOT.store(root_addr, Ordering::Relaxed);
        cache_css_panes(root_pane as *const Pane);
        debug_log(&format!("css_draw: cached panes for scene {:#x}", scene));
    }

    // Keep vanilla is_team_battle() in sync during CSS.
    sync_team_battle_flag();

    update_title(TEAM_MODE.load(Ordering::Relaxed));

    // The team flags and team colours aren't touched here: the game's Team Battle (DEFERRED_TEAM_BATTLE) shows
    // and hides the flags and plays team_color_N on the flag, panel, name plate and bar panes, as in Smash
    // mode. The mod used to draw its own (flags scaled 1.33, its own palette over the whole panel): measured
    // on 13.0.5 at 1.3x Smash mode's flag size and up to dE 100 off its colours (SSBU Reversing Agent
    // docs/TEAM_BATTLE.md).
    for i in 0..4 {
        // Always hide spirit button and center nameplate (spirits not relevant to doubles).
        let sp = SPIRIT_BTN_PANES[i];
        if !sp.is_null() {
            (*sp).flags &= !1;
        }
        // Expand nameplate into spirit button space.
        let nc = NAMEPLATE_CONTAINER_PANES[i];
        if !nc.is_null() {
            (*nc).pos_x = 0.0;    // Center (vanilla = -88)
            (*nc).size_x = 500.0;  // Widen container (vanilla = 380)
            // Widen hit area within set_btn_name.
            let hit = find_pane_by_name(nc as *const Pane, "hit");
            if !hit.is_null() { (*hit).size_x = 400.0; }
            // Widen background group + panes (not the text 'name' pane).
            let grp = find_pane_by_name(nc as *const Pane, "btn_select_grp");
            if !grp.is_null() { (*grp).size_x = 320.0; }
            let bco = find_pane_by_name(nc as *const Pane, "btn_color_onoff");
            if !bco.is_null() {
                (*bco).size_x = 320.0;
                // Widen internal Window children (background/outline).
                let sentinel = &(*bco).children_list as *const skyline::nn::ui2d::PaneNode
                    as *mut skyline::nn::ui2d::PaneNode;
                let mut cur = (*bco).children_list.next;
                while cur != sentinel {
                    let child = (cur as *const u8).sub(0x08) as *mut Pane;
                    (*child).size_x = 320.0;
                    cur = (*cur).next;
                }
            }
            fit_cpu_level_bar(nc as *const Pane, 320.0);
        }
    }
    hide_solo_join_animation(TEAM_MODE.load(Ordering::Relaxed));
}

/// TAIGA-1-US-20: the faint Joy-Con picture over player 2's panel after X from Team Training back to Training. It is
/// the character select's controller-join animation (set_parts_inout_00/set_lct_controller_entry, at the right-hand
/// panel): Team Training plays it while a second controller is connected, and the switch to solo stopped it part way
/// (controller_anim alpha 100 of 255) for as long as the character select stayed up. Found by a pane dump of every
/// layout on Switch 1 (13.0.5): the only controller picture drawn there besides player 1's own. Solo Training never
/// takes a second player (player 2 is the CPU), so the animation is hidden there and shown again in Team Training,
/// where the game runs it as in Smash mode.
unsafe fn hide_solo_join_animation(team: bool) {
    let pane = JOIN_ANIM_PANE;
    if pane.is_null() {
        return;
    }
    if !team {
        if (*pane).flags & 1 != 0 {
            (*pane).flags &= !1;
            JOIN_ANIM_HIDDEN.store(true, Ordering::Relaxed);
        }
    } else if JOIN_ANIM_HIDDEN.swap(false, Ordering::Relaxed) {
        (*pane).flags |= 1;
    }
}

/// The CPU Lv. bar (cp_level, a sibling of btn_color_onoff in btn_select_grp) sized to the widened name button, in Smash
/// mode's proportions (DTM-2). The widening above left it at the game's 254 px inside a 320 px button background: a pale
/// strip at its left and the "CPU Lv." text and number moved. Smash mode's Team Battle, same three-panel layout (pane
/// dumps on Switch 1, 13.0.5, 2026-11-23): background 324, bar and its stripes 316, "CPU Lv." text box 284, number text
/// box 211. So the bar is the background less 8, the label box the bar less 32, the number box 211/316 of the bar.
unsafe fn fit_cpu_level_bar(name_button: *const Pane, background_w: f32) {
    let cp = find_pane_by_name(name_button, "cp_level");
    if cp.is_null() {
        return;
    }
    let bar_w = background_w - 8.0;
    for (name, w) in [
        ("btn_color_cp_level", bar_w),
        ("btn_color_cp_level_strip", bar_w),
        ("txt_level", bar_w - 32.0),
        ("set_txt_level", (bar_w * 211.0 / 316.0).round()),
    ] {
        let p = find_pane_by_name(cp as *const Pane, name);
        if !p.is_null() && (*p).size_x != w {
            (*p).size_x = w;
        }
    }
}

// ---------------------------------------------------------------------------
// CSS medal (token) and hand (cursor) team color hooks
// ---------------------------------------------------------------------------

/// Saved medal function params for re-calling on team color change.
/// medal_mgr is the same for all medals; per-medal params saved in arrays.
static SAVED_MEDAL_MGR: AtomicUsize = AtomicUsize::new(0);
static SAVED_MEDAL_PLAYER_IDX: [AtomicU32; 8] = [
    AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0),
    AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0),
];
static SAVED_MEDAL_PLAYER_TYPE: [AtomicU32; 8] = [
    AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0),
    AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0),
];
static SAVED_MEDAL_DISPLAY: [AtomicU32; 8] = [
    AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0),
    AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0),
];

/// Saved hand struct pointers for re-calling on team color change.
static SAVED_HAND_STRUCT: [AtomicUsize; 8] = [
    AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0),
    AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0),
];
static SAVED_HAND_PLAYER_TYPE: [AtomicU32; 8] = [
    AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0),
    AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0),
];

/// Flag: set when a panel's team changes, consumed by game_tick_hook
/// to re-call medal/hand color functions. Bitmask of player indices (bit 0-3).
static DEFERRED_COLOR_REFRESH: AtomicU32 = AtomicU32::new(0);

/// Hook the CSS medal color setup function to inject team colors.
/// The game calls this during CSS panel init/refresh. In training mode,
/// it passes team_color=-1 (no team). We override with TEAM_COLORS[medal_idx]
/// when team mode is active. Does NOT change the medal type field — keeps
/// the default medal appearance (player number text like "P3", "CPU").
#[skyline::hook(offset = *OFFSET_CSS_MEDAL_COLOR)]
pub unsafe fn css_medal_color_hook(
    medal_mgr: *mut u8,
    medal_idx: u32,
    player_idx: u32,
    player_type: u32,
    team_color: i32,
    display_data: u32,
) {
    // Save params for re-calling on color change.
    let idx = medal_idx as usize;
    if idx < 8 {
        SAVED_MEDAL_MGR.store(medal_mgr as usize, Ordering::Relaxed);
        SAVED_MEDAL_PLAYER_IDX[idx].store(player_idx, Ordering::Relaxed);
        SAVED_MEDAL_PLAYER_TYPE[idx].store(player_type, Ordering::Relaxed);
        SAVED_MEDAL_DISPLAY[idx].store(display_data, Ordering::Relaxed);
    }

    if TRAINING_CSS.load(Ordering::Relaxed) && is_team_mode() && idx < 4 {
        let color = TEAM_COLORS[idx].load(Ordering::Relaxed) as i32;
        call_original!(medal_mgr, medal_idx, player_idx, player_type, color, display_data);
    } else {
        call_original!(medal_mgr, medal_idx, player_idx, player_type, team_color, display_data);
    }
}

/// Hook the CSS hand (cursor) color setup function to inject team colors.
#[skyline::hook(offset = *OFFSET_CSS_HAND_COLOR)]
pub unsafe fn css_hand_color_hook(
    hand_struct: *mut u8,
    player_idx: u32,
    player_type: u32,
    team_color: i32,
) {
    // Save params for re-calling on color change.
    let idx = player_idx as usize;
    if idx < 8 {
        SAVED_HAND_STRUCT[idx].store(hand_struct as usize, Ordering::Relaxed);
        SAVED_HAND_PLAYER_TYPE[idx].store(player_type, Ordering::Relaxed);
    }

    if TRAINING_CSS.load(Ordering::Relaxed) && is_team_mode() && idx < 4 {
        let color = TEAM_COLORS[idx].load(Ordering::Relaxed) as i32;
        call_original!(hand_struct, player_idx, player_type, color);
    } else {
        call_original!(hand_struct, player_idx, player_type, team_color);
    }
}

/// Re-call medal and hand color functions for players whose team color changed.
/// Called from game_tick_hook on MainThread.
pub unsafe fn refresh_medal_hand_colors() {
    let mask = DEFERRED_COLOR_REFRESH.swap(0, Ordering::Relaxed);
    if mask == 0 {
        return;
    }
    let scene = CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed);
    if scene == 0 || !is_team_mode() {
        debug_log(&format!("refresh_medal_hand: skip (scene={:#x}, team={})",
            scene, is_team_mode()));
        return;
    }
    let medal_mgr = SAVED_MEDAL_MGR.load(Ordering::Relaxed) as *mut u8;
    if medal_mgr.is_null() {
        debug_log("refresh_medal_hand: skip (medal_mgr NULL)");
        return;
    }

    debug_log(&format!("refresh_medal_hand: mask={:#x}, medal_mgr={:#x}",
        mask, medal_mgr as usize));

    // Get the hooked function entry points — calling these enters our hook,
    // which injects the current TEAM_COLORS and calls the original.
    type MedalFn = unsafe extern "C" fn(*mut u8, u32, u32, u32, i32, u32);
    type HandFn = unsafe extern "C" fn(*mut u8, u32, u32, i32);
    let text_base = skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize;
    let medal_fn: MedalFn = std::mem::transmute(text_base + *OFFSET_CSS_MEDAL_COLOR);
    let hand_fn: HandFn = std::mem::transmute(text_base + *OFFSET_CSS_HAND_COLOR);

    for i in 0..4u32 {
        if mask & (1 << i) == 0 {
            continue;
        }
        let color = TEAM_COLORS[i as usize].load(Ordering::Relaxed) as i32;

        // Re-call medal color.
        let pidx = SAVED_MEDAL_PLAYER_IDX[i as usize].load(Ordering::Relaxed);
        let ptype = SAVED_MEDAL_PLAYER_TYPE[i as usize].load(Ordering::Relaxed);
        let disp = SAVED_MEDAL_DISPLAY[i as usize].load(Ordering::Relaxed);
        debug_log(&format!("  medal[{}]: pidx={}, ptype={}, color={}, disp={}",
            i, pidx, ptype, color, disp));
        medal_fn(medal_mgr, i, pidx, ptype, color, disp);

        // Re-call hand color.
        let hand = SAVED_HAND_STRUCT[i as usize].load(Ordering::Relaxed) as *mut u8;
        if !hand.is_null() {
            let htype = SAVED_HAND_PLAYER_TYPE[i as usize].load(Ordering::Relaxed);
            debug_log(&format!("  hand[{}]: struct={:#x}, ptype={}, color={}",
                i, hand as usize, htype, color));
            hand_fn(hand, i, htype, color);
        } else {
            debug_log(&format!("  hand[{}]: NULL struct, skipping", i));
        }
    }
    debug_log("refresh_medal_hand: done");
}


/// main_loop runs a "catch-up" sim tick after a slow frame (two game frames in one displayed frame, a
/// visible jump) only while this byte is nonzero. Scene setup code sets it per scene: 1 in Training, 0 at
/// the main menu. It is read only by main_loop's two catch-up checks (13.0.4 0x374c640/0x374c754, 13.0.5
/// 0x374cbf0/0x374cd04). Holding it at 0 in Training shows every game frame; a slow frame becomes a brief
/// hold instead. Measured on the Switch: SSBU Reversing Agent docs/FRAME_TIMER.md, "Catch-up off".
const OFFSET_CATCHUP_ENABLE_13_0_4: usize = 0x593a448;
const OFFSET_CATCHUP_ENABLE_13_0_5: usize = 0x593b448;

/// Keeps catch-up ticks off while a Training match runs. Called from the command-flag hook, i.e. inside the
/// sim tick and before main_loop's catch-up check for the same frame (game_tick_hook doesn't run during
/// matches). Outside matches nothing calls it, and the next scene's setup writes its own value.
pub unsafe fn hold_catchup_off_in_training() {
    if !crate::common::is_training_mode_raw() {
        return;
    }
    let text_base = skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize;
    let byte = (text_base + by_version(OFFSET_CATCHUP_ENABLE_13_0_4, OFFSET_CATCHUP_ENABLE_13_0_5)) as *mut u8;
    if core::ptr::read_volatile(byte) != 0 {
        core::ptr::write_volatile(byte, 0);
    }
}

/// Hook the main game update tick to execute deferred state toggles on MainThread.
/// state_toggle_handler crashes from TaskWorker (draw hook) because set_panel_type
/// accesses thread-local state. This hook runs on MainThread every frame.
#[skyline::hook(offset = OFFSET_GAME_TICK)]
pub unsafe fn game_tick_hook(param_1: *mut u8) {
    // One-shot: write team outline colors BEFORE the first render pass.
    // The rendering init at 0x60EB08 reads fi_data+0x2C once to bake the
    // outline color. After that, once_per_frame_per_fighter maintains it.
    if OUTLINE_INIT_PENDING.load(Ordering::Relaxed) {
        OUTLINE_INIT_PENDING.store(false, Ordering::Relaxed);
        if team_outlines_enabled() {
            for entry_id in 0..4i32 {
                let tc = TEAM_COLORS[entry_id as usize].load(Ordering::Relaxed);
                set_outline_team_color(entry_id, tc);
            }
        }
    }
    call_original!(param_1);
    // Refresh medal/hand colors when a panel's team changed.
    refresh_medal_hand_colors();
}

/// Runs a pending "P2 becomes a CPU" (DEFERRED_P2_TOGGLE, set when X switches to solo) on the character
/// select's MainThread update. It used to run in game_tick_hook, which never runs on the character select: P2
/// stayed None, X back to team kept it None, and a match started with P1, P2 None and two CPUs crashed Smash
/// in its first frames (data abort at main+0x156115c, P2's per-player object null; the April beta e28f0f2 too).
/// The toggle also stayed pending until the next match's AI startup ran game_tick_hook, which then called
/// state_toggle on the destroyed character select scene. SSBU Reversing Agent docs/TEAM_BATTLE.md.
///
/// It waits until P2's panel UI is set up (its +0x178, which state_toggle's redraw reads); after 300 frames
/// without that it gives up and P2 stays None.
unsafe fn apply_deferred_p2_toggle(scene_ptr: *mut u8) {
    static WAITED: AtomicU32 = AtomicU32::new(0);
    if !DEFERRED_P2_TOGGLE.load(Ordering::Relaxed) {
        WAITED.store(0, Ordering::Relaxed);
        return;
    }
    // state_toggle(scene, entry, type) works on panel = entry+8 and redraws through the panel's UI at
    // panel+0x5E8. The entry is one of the panel list at scene+0x250 (16 bytes each, as cache_panel_ptrs reads
    // it). This used scene+0x238, whose entries point at small 0x40-byte objects, not panels (read on 13.0.5
    // hardware): state_toggle then crashed in the redraw.
    let vec_a_start = core::ptr::read_volatile(scene_ptr.add(0x250) as *const usize);
    let panel = if vec_a_start == 0 { 0 } else { core::ptr::read_volatile((vec_a_start + 0x18) as *const usize) };
    let ui = if panel == 0 { 0 } else { core::ptr::read_volatile((panel + 0x5E8) as *const usize) };
    let ready = ui != 0 && core::ptr::read_volatile((ui + 0x178) as *const usize) != 0;
    if !ready {
        if WAITED.fetch_add(1, Ordering::Relaxed) >= 300 {
            DEFERRED_P2_TOGGLE.store(false, Ordering::Relaxed);
            debug_log("css_scene_update: P2 panel never got ready; P2 stays None");
        }
        return;
    }
    DEFERRED_P2_TOGGLE.store(false, Ordering::Relaxed);
    let vec_entry_p2 = (vec_a_start + 0x10) as *mut u8;
    let text = skyline::hooks::getRegionAddress(
        skyline::hooks::Region::Text,
    ) as usize;
    type StateToggleFn = unsafe extern "C" fn(*mut u8, *mut u8, u32);
    let state_toggle: StateToggleFn = core::mem::transmute(
        text + OFFSET_STATE_TOGGLE,
    );
    state_toggle(scene_ptr, vec_entry_p2, 1); // None → CPU
    // Lock P2 against controller takeover in solo mode.
    let p2 = CSS_PANEL_PTRS[1].load(Ordering::Relaxed);
    if p2 != 0 {
        core::ptr::write_volatile((p2 as *mut u8).add(0x1C0), 0u8);
    }
    debug_log("css_scene_update: deferred P2 state_toggle → CPU (MainThread)");
}

/// Partner test only (2026-11-17): the doubles set-up the recomp lane's input script made with a press of X and stick holds
/// counted in polls onto player 3's "None" panel. The holds miss under load (two lanes on one machine, frame captures), the
/// partner then never joins and a pair logs nothing. With the file `AUTO_DOUBLES_FILE` on the SD, the Training character
/// select switches to Team itself (css_toggle_team_mode, as X) and player 3 becomes a CPU on player 1's team (the
/// default pairing of TEAM_COLORS), once per character select. SSBU Reversing Agent docs/PARTNER_CAST.md.
#[cfg(feature = "partner_test")]
const AUTO_DOUBLES_FILE: &str = "sd:/ultimate/TrainingModpack/partner/auto_doubles";
#[cfg(feature = "partner_test")]
static AUTO_DOUBLES_SCENE: AtomicUsize = AtomicUsize::new(0);
#[cfg(feature = "partner_test")]
static AUTO_DOUBLES_WAIT: AtomicU32 = AtomicU32::new(0);
/// Player 3 None -> CPU, pending for apply_deferred_p3_toggle (MainThread). Set when Team Training starts
/// (default_p3_cpu, DTM-3) and, in partner test builds, by the automatic doubles set-up.
static DEFERRED_P3_TOGGLE: AtomicBool = AtomicBool::new(false);

/// Team Training starts with player 3 a CPU (Random), not an empty panel (DTM-3): when X turns team mode on, and when a
/// Training character select opens in team mode with nothing saved. Returning from a match restores the saved panels
/// instead, so a player 3 set to None stays None. Partner test builds keep their own set-up (their menu input sequences
/// press player 3's None plate themselves).
fn default_p3_cpu() {
    #[cfg(not(feature = "partner_test"))]
    DEFERRED_P3_TOGGLE.store(true, Ordering::Relaxed);
}
/// Partner test batches (the recomp lane's one boot, many pairs, 2026-11-18): after Quit Training the character select's
/// restore brings player 4 back as a CPU (by design, for the Training menu's No. of CPUs), which would put a fourth
/// fighter into the next pair's match. After player 3's set-up, player 4 goes back to an empty panel.
#[cfg(feature = "partner_test")]
static DEFERRED_P4_NONE: AtomicBool = AtomicBool::new(false);
/// The panel type an empty slot has (panel + 0x1F8), as player 3's panel showed it before becoming a CPU on the first
/// character select; u32::MAX until seen. state_toggle takes it back as the new type.
#[cfg(feature = "partner_test")]
static EMPTY_PANEL_TYPE: AtomicU32 = AtomicU32::new(u32::MAX);

/// Draw hook, once player 2's panel UI is set up and 30 frames have passed: Team on, then player 3 to a CPU on MainThread
/// (apply_deferred_p3_toggle). Nothing without the SD file.
#[cfg(feature = "partner_test")]
unsafe fn auto_doubles_css_step(scene: usize) {
    if AUTO_DOUBLES_SCENE.load(Ordering::Relaxed) == scene {
        return;
    }
    let s = scene as *const u8;
    let vec = core::ptr::read_volatile(s.add(0x250) as *const usize);
    let p2 = if vec == 0 { 0 } else { core::ptr::read_volatile((vec + 0x18) as *const usize) };
    let ui = if p2 == 0 { 0 } else { core::ptr::read_volatile((p2 + 0x5E8) as *const usize) };
    let ready = ui != 0
        && core::ptr::read_volatile((ui + 0x178) as *const usize) != 0
        && PANEL_LAYOUT_ORIG_FN.load(Ordering::Relaxed) != 0;
    if !ready || AUTO_DOUBLES_WAIT.fetch_add(1, Ordering::Relaxed) < 30 {
        return;
    }
    AUTO_DOUBLES_SCENE.store(scene, Ordering::Relaxed);
    AUTO_DOUBLES_WAIT.store(0, Ordering::Relaxed);
    if !std::path::Path::new(AUTO_DOUBLES_FILE).exists() {
        return;
    }
    if !is_team_mode() {
        css_toggle_team_mode_with(4);
    }
    DEFERRED_P3_TOGGLE.store(true, Ordering::Relaxed);
    debug_log("auto doubles: team mode on; player 3 to become a CPU");
}

/// MainThread (state_toggle crashes elsewhere, see apply_deferred_p2_toggle): after the native Team Battle switch has run
/// and player 3's panel UI is set up, player 3 None -> CPU. Gives up after 300 frames. Normal builds turn only an empty
/// panel into a CPU and keep its team from TEAM_COLORS (player 1's by default); the partner test's set-up also puts it on
/// player 1's team and sends player 4 back to empty.
unsafe fn apply_deferred_p3_toggle(scene_ptr: *mut u8) {
    static WAITED: AtomicU32 = AtomicU32::new(0);
    if !DEFERRED_P3_TOGGLE.load(Ordering::Relaxed) {
        WAITED.store(0, Ordering::Relaxed);
        return;
    }
    let vec = core::ptr::read_volatile(scene_ptr.add(0x250) as *const usize);
    let vec_end = core::ptr::read_volatile(scene_ptr.add(0x258) as *const usize);
    let panel = if vec == 0 || vec_end < vec + 0x30 { 0 } else { core::ptr::read_volatile((vec + 0x28) as *const usize) };
    let ui = if panel == 0 { 0 } else { core::ptr::read_volatile((panel + 0x5E8) as *const usize) };
    let ready = ui != 0
        && core::ptr::read_volatile((ui + 0x178) as *const usize) != 0
        && DEFERRED_TEAM_BATTLE.load(Ordering::Relaxed) < 0;
    if !ready {
        if WAITED.fetch_add(1, Ordering::Relaxed) >= 300 {
            DEFERRED_P3_TOGGLE.store(false, Ordering::Relaxed);
            debug_log("P3 default CPU: player 3's panel never got ready; P3 stays None");
        }
        return;
    }
    DEFERRED_P3_TOGGLE.store(false, Ordering::Relaxed);
    #[cfg(feature = "partner_test")]
    DEFERRED_P4_NONE.store(true, Ordering::Relaxed);
    // panel + 0x1F8: 0 human, 1 CPU, 2/3 empty ("None").
    let was = core::ptr::read_volatile((panel as *const u8).add(0x1F8) as *const u32);
    #[cfg(feature = "partner_test")]
    if was != 1 && was != 0 {
        EMPTY_PANEL_TYPE.store(was, Ordering::Relaxed);
    }
    #[cfg(feature = "partner_test")]
    let toggle = was != 1;
    #[cfg(not(feature = "partner_test"))]
    let toggle = was != 1 && was != 0; // a human who joined as player 3 keeps the panel
    if toggle {
        let text = skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize;
        type StateToggleFn = unsafe extern "C" fn(*mut u8, *mut u8, u32);
        let state_toggle: StateToggleFn = core::mem::transmute(text + OFFSET_STATE_TOGGLE);
        state_toggle(scene_ptr, (vec + 0x20) as *mut u8, 1); // None → CPU
    }
    #[cfg(feature = "partner_test")]
    let team = TEAM_COLORS[0].load(Ordering::Relaxed) as i32;
    #[cfg(not(feature = "partner_test"))]
    let team = TEAM_COLORS[2].load(Ordering::Relaxed) as i32;
    core::ptr::write_volatile((panel as *mut u8).add(PANEL_TEAM) as *mut i32, team);
    debug_log(&format!(
        "P3 default CPU: player 3 type {} -> {}, team {}",
        was,
        core::ptr::read_volatile((panel as *const u8).add(0x1F8) as *const u32),
        team
    ));
}

/// MainThread, after apply_deferred_p3_toggle: player 4 a CPU (the restore after Quit Training) goes back to an empty
/// panel of the type player 3 had at the first character select. Waits for player 4's panel UI; gives up after 300 frames.
#[cfg(feature = "partner_test")]
unsafe fn apply_deferred_p4_none(scene_ptr: *mut u8) {
    static WAITED: AtomicU32 = AtomicU32::new(0);
    if !DEFERRED_P4_NONE.load(Ordering::Relaxed) {
        WAITED.store(0, Ordering::Relaxed);
        return;
    }
    let vec = core::ptr::read_volatile(scene_ptr.add(0x250) as *const usize);
    let vec_end = core::ptr::read_volatile(scene_ptr.add(0x258) as *const usize);
    let panel = if vec == 0 || vec_end < vec + 0x40 { 0 } else { core::ptr::read_volatile((vec + 0x38) as *const usize) };
    let ui = if panel == 0 { 0 } else { core::ptr::read_volatile((panel + 0x5E8) as *const usize) };
    let ready = ui != 0 && core::ptr::read_volatile((ui + 0x178) as *const usize) != 0;
    if !ready {
        if WAITED.fetch_add(1, Ordering::Relaxed) >= 300 {
            DEFERRED_P4_NONE.store(false, Ordering::Relaxed);
            debug_log("auto doubles: player 4's panel never got ready");
        }
        return;
    }
    DEFERRED_P4_NONE.store(false, Ordering::Relaxed);
    let was = core::ptr::read_volatile((panel as *const u8).add(0x1F8) as *const u32);
    let empty = EMPTY_PANEL_TYPE.load(Ordering::Relaxed);
    if was == 1 && empty != u32::MAX {
        let text = skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize;
        type StateToggleFn = unsafe extern "C" fn(*mut u8, *mut u8, u32);
        let state_toggle: StateToggleFn = core::mem::transmute(text + OFFSET_STATE_TOGGLE);
        state_toggle(scene_ptr, (vec + 0x30) as *mut u8, empty); // CPU → empty
    }
    debug_log(&format!(
        "auto doubles: player 4 type {} -> {} (empty = {})",
        was,
        core::ptr::read_volatile((panel as *const u8).add(0x1F8) as *const u32),
        empty
    ));
}

/// The Training character select's MainThread work, after the scene's own update each frame: the native
/// Team Battle switch, P2 becoming a CPU after X to solo, then the panels' teams into TEAM_COLORS and the
/// medal/hand colours that follow them.
#[skyline::hook(offset = OFFSET_CSS_SCENE_UPDATE)]
pub unsafe fn css_scene_update_hook(scene: *mut u8, a1: u64, a2: u64, a3: u64, a4: u64) -> u64 {
    let training = scene as usize == CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed);
    // Any other character select (the Arena's): its CPU panel (TAIGA-1-US-186), gated to modded Team Battle Arenas.
    let arena = !training && super::arena_panel::expanding();
    let result = call_original!(scene, a1, a2, a3, a4);
    if arena { super::arena_panel::update(scene as usize); }
    if training {
        setup_title_banner(scene);
        let shown = core::ptr::read_volatile(scene.add(0x160) as *const u32);
        if (1..=8).contains(&shown) {
            CSS_SHOWN_SLOTS.store(shown as usize, Ordering::Relaxed);
        }
        apply_deferred_team_battle();
        apply_deferred_p2_toggle(scene);
        apply_deferred_p3_toggle(scene);
        #[cfg(feature = "partner_test")]
        apply_deferred_p4_none(scene);
        sync_team_colors_from_panels();
        refresh_medal_hand_colors();
    }
    result
}

/// Hook the btn_rule button handler on the CSS. Vanilla manages the Solo/Team
/// toggle animation; we intercept its return value to flip our TEAM_MODE flag.
/// Returns 1 when a toggle completes, 0 otherwise.
#[skyline::hook(offset = OFFSET_BTN_RULE_HANDLER)]
pub unsafe fn btn_rule_handler_hook(scene_obj: *mut u8) -> u64 {
    let result = call_original!(scene_obj);
    if result == 1 {
        let new_val = !TEAM_MODE.load(Ordering::Relaxed);
        store_team_mode(new_val);
        invalidate_hit_teams();
        DEFERRED_TEAM_BATTLE.store(new_val as i32, Ordering::Relaxed);
        debug_log(&format!("btn_rule toggle: team_mode = {}", new_val));
    }
    result
}

/// The select's panel toggle: refused on the Arena select's CPU panel (TAIGA-1-US-186).
#[skyline::hook(offset = OFFSET_STATE_TOGGLE)]
pub unsafe fn state_toggle_hook(scene: *mut u8, entry: *mut u8, new_type: u32) {
    if super::arena_panel::refuse(entry, 0, new_type) { return; }
    call_original!(scene, entry, new_type)
}

/// The select's human join (Start on a panel, Online's "Add Members"): refused on the Arena select's CPU panel.
#[skyline::hook(offset = OFFSET_MAKE_PANEL_HUMAN)]
pub unsafe fn make_panel_human_hook(scene: *mut u8, entry: *mut u8, entry_a: *mut u8, a3: u32, a4: u32) {
    if super::arena_panel::refuse(entry, 1, a3) { return; }
    call_original!(scene, entry, entry_a, a3, a4)
}

/// Hook set_panel_type to prevent P1 (entry 0) from ever being set to CPU.
/// Training mode softlocks if P1 is CPU — no human-controlled fighter exists.
#[skyline::hook(offset = OFFSET_SET_PANEL_TYPE)]
pub unsafe fn set_panel_type_hook(panel: *mut u8, panel_type: i32) {
    let p1_panel = CSS_PANEL_PTRS[0].load(Ordering::Relaxed);
    if p1_panel != 0 && panel as usize == p1_panel && panel_type != 0 {
        // Block: P1 must stay human (type 0).
        return;
    }
    call_original!(panel, panel_type)
}

/// Hook the CSS setup function to expand training mode from 2 to 4 player slots.
/// When on the training CSS, patches the mode_params struct
/// so the CSS allocates UI for 4 players instead of the default 2.
#[skyline::hook(offset = OFFSET_CSS_SETUP)]
pub unsafe fn css_setup_hook(parent: *const u8, mode_params: *mut u8, data_buf: *const u8) {
    // Always clear the training scene pointer at CSS entry. The old scene is
    // destroyed; without this, the draw thread can race ahead and use stale
    // pane pointers from cache_css_panes before css_panel_layout_hook sets
    // the new address. css_panel_layout_hook will re-populate it for training.
    super::arena_panel::reset();
    CSS_TRAINING_SCENE_PTR.store(0, Ordering::Relaxed);
    TEAM_BATTLE_SCENE.store(0, Ordering::Relaxed);
    // A pending P2 toggle belongs to the old scene.
    DEFERRED_P2_TOGGLE.store(false, Ordering::Relaxed);
    // And a pending player 3 default (css_panel_layout_hook queues it again for a new Team Training select).
    DEFERRED_P3_TOGGLE.store(false, Ordering::Relaxed);
    // So does the partner test's automatic doubles set-up (and the new scene can reuse the old one's address).
    #[cfg(feature = "partner_test")]
    {
        DEFERRED_P4_NONE.store(false, Ordering::Relaxed);
        AUTO_DOUBLES_SCENE.store(0, Ordering::Relaxed);
        AUTO_DOUBLES_WAIT.store(0, Ordering::Relaxed);
    }
    // And force the draw hook to re-cache: the new scene can land at the old
    // scene's address, which would leave the cached panes pointing into the
    // destroyed layout.
    FLAG_CACHE_SCENE.store(0, Ordering::Relaxed);
    TRAINING_CSS.store(false, Ordering::Relaxed);

    if !mode_params.is_null() {
        let mode = core::ptr::read_volatile(mode_params.add(0x0) as *const u32);
        if mode == CSS_MODE_TRAINING {
            TRAINING_CSS.store(true, Ordering::Relaxed);
            // Always allocate for 4 players so the toggle can expand mid-CSS.
            // The visible layout (mode + slot_count) is controlled separately
            // by css_panel_layout_hook and the toggle handler.
            core::ptr::write_volatile(mode_params.add(0xC) as *mut u32, 4);
            reset_css_confirmed_kinds();
        } else if crate::arena_probe::online() {
            super::arena_panel::setup(mode_params);
        }
    }
    call_original!(parent, mode_params, data_buf)
}

/// Hook the CSS panel layout function to force panel positioning for training mode.
/// Without this, training mode skips `lct_panel_set_N` animations entirely, so
/// P3/P4 panels exist but are invisible (positioned off-screen or overlapping).
///
/// We set scene+0x16C to 0x6 (smash-like mode) and **leave it there** so that the
/// per-frame CSS panel processing code (at ~$main+0x1A30018) also takes the mode-6
/// path. That per-frame function checks mode==0x6 to process the panel vector at
/// scene+0x250; for mode 0xB it skips this, causing panels to reset to training
/// defaults whenever a portrait renders. The CSS scene object is destroyed when
/// transitioning to training mode, so leaving mode=0x6 has no lasting side-effects.
///
/// CSS_TRAINING_SCENE_PTR tracks the scene address across the two css_panel_layout
/// calls per CSS session (the second call sees mode=0x6 from our first override).
static CSS_TRAINING_SCENE_PTR: AtomicUsize = AtomicUsize::new(0);

/// Whether the latest character select is Training's. Set in css_setup, before its panels are made, and it holds through the
/// match it starts.
static TRAINING_CSS: AtomicBool = AtomicBool::new(false);

/// The game's battle setting (13.0.5 0x71052c5180): mode byte at +0x30 (`smashball::is_training_mode` reads it), team
/// attack at +0x44 and team battle at +0x68 (`TEAM_ATTACK_FLAG_BSS`, `TEAM_BATTLE_FLAG_BSS`), then one 0x260 entry per
/// player, which match setup (`clone_write`'s callers, online's included) reads.
static BATTLE_SETTING_BSS: LazyLock<usize> = LazyLock::new(|| by_version(0x52c4180, 0x52c5180));

/// For the nav service's `dtm` request (TAIGA-1-US-47): what Training's character select left set, the game's own
/// mode, the team bytes the mod writes, and every fighter hash (ui_chara, top byte 0xC1) in the battle setting with its
/// offset. Read only.
pub fn us47_state() -> serde_json::Value {
    let text = unsafe { skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) } as usize;
    let base = text + *BATTLE_SETTING_BSS;
    let byte = |off: usize| unsafe { core::ptr::read_volatile((base + off) as *const u8) };
    let mut hashes = Vec::new();
    for off in (0..0x1000).step_by(8) {
        let v = unsafe { core::ptr::read_volatile((base + off) as *const u64) };
        if v >> 56 == 0xC1 && v != 0xc1ffff0000000000 {
            hashes.push(serde_json::json!([format!("{:#x}", off), format!("{:#018x}", v)]));
        }
    }
    serde_json::json!({
        "ok": true,
        "training_scene": CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed) != 0,
        "training_css": TRAINING_CSS.load(Ordering::Relaxed),
        "team_mode": is_team_mode(),
        "is_training_now": crate::common::is_training_mode_now(),
        "mode": byte(0x30),
        "team_attack": byte(0x44),
        "team_battle": byte(0x68),
        "clone_write_kinds": CLONE_WRITE_KINDS.iter().map(|k| k.load(Ordering::Relaxed)).collect::<Vec<_>>(),
        "hashes": hashes,
    })
}

/// Leaving Training (TAIGA-1-US-47). Training's character select sets `CSS_TRAINING_SCENE_PTR` and `TRAINING_CSS`, and
/// only the next `css_setup` cleared them, but online's select doesn't come through it. `clone_write` is the game's
/// shared "write this player's match config" (online match setup calls it too), so with them still set it gave entries
/// 2 and 3 Team Training's fighters and wrote the team bytes. The mod also left its team attack and team battle bytes
/// in the game's battle setting, which a Smash battle then played with (team attack stayed on, 2026-11-28 on
/// MORTALITY). Every way out of Training passes the main menu, and Training's own match <-> select round trip never
/// does, so the main menu's draw calls this: the state is dropped and the team bytes go back to the game's.
pub fn on_main_menu() {
    let had_scene = CSS_TRAINING_SCENE_PTR.swap(0, Ordering::Relaxed) != 0;
    let had = TRAINING_CSS.swap(false, Ordering::Relaxed) || had_scene;
    TEAM_BATTLE_SCENE.store(0, Ordering::Relaxed);
    FLAG_CACHE_SCENE.store(0, Ordering::Relaxed);
    DEFERRED_P2_TOGGLE.store(false, Ordering::Relaxed);
    DEFERRED_P3_TOGGLE.store(false, Ordering::Relaxed);
    DEFERRED_TEAM_BATTLE.store(-1, Ordering::Relaxed);
    for ptr in &CSS_PANEL_PTRS {
        ptr.store(0, Ordering::Relaxed);
    }
    for kind in CLONE_WRITE_KINDS.iter().chain(RANDOM_PICKED_KIND.iter()) {
        kind.store(-1, Ordering::Relaxed);
    }
    let restored = unsafe { restore_game_team_bytes() };
    // The per-frame "in Training" cache is refreshed only in a match: until the next one's first fighter frame it
    // would still say Training.
    crate::common::forget_training_mode();
    if had || restored {
        debug_log("US-47: main menu: Training's select state dropped, team bytes restored");
    }
}

/// The game's own team attack and team battle bytes from before the mod first wrote them: bit 16 set = saved,
/// bits 0-7 team attack, bits 8-15 team battle.
static GAME_TEAM_BYTES: AtomicU32 = AtomicU32::new(0);

/// Before `sync_team_battle_flag` writes: keep the game's values, once per stay in Training.
unsafe fn save_game_team_bytes(attack_ptr: *const u8, flag_ptr: *const u8) {
    if GAME_TEAM_BYTES.load(Ordering::Relaxed) & 0x1_0000 == 0 {
        let attack = core::ptr::read_volatile(attack_ptr) as u32;
        let battle = core::ptr::read_volatile(flag_ptr) as u32;
        GAME_TEAM_BYTES.store(0x1_0000 | battle << 8 | attack, Ordering::Relaxed);
    }
}

/// Put the saved bytes back; true when there were any.
unsafe fn restore_game_team_bytes() -> bool {
    let saved = GAME_TEAM_BYTES.swap(0, Ordering::Relaxed);
    if saved & 0x1_0000 == 0 {
        return false;
    }
    let text_base = skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize;
    core::ptr::write_volatile((text_base + *TEAM_ATTACK_FLAG_BSS) as *mut u8, saved as u8);
    core::ptr::write_volatile((text_base + *TEAM_BATTLE_FLAG_BSS) as *mut u8, (saved >> 8) as u8);
    true
}

/// Cached panel object pointers, read from scene+0x250 vector during CSS setup.
/// The panel objects outlive the vector (which gets .clear()'d during transition),
/// so clone_write_hook can still read panel+0x200 via these cached pointers.
static CSS_PANEL_PTRS: [AtomicUsize; 8] = [
    AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0),
    AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0), AtomicUsize::new(0),
];

/// Saved CSS state for persistence across training ↔ CSS transitions.
/// Captured during clone_write (training transition), restored on CSS re-entry.
static SAVED_CSS_SLOT_COUNT: AtomicUsize = AtomicUsize::new(0);
/// How many panels the Training character select shows (scene+0x160), kept each frame; and as it was when the match started
/// (2026-11-21, the user: back from a match entered with 3 panels, the character select "always shows a 4th token"). All four
/// panel objects exist whatever is shown, so `SAVED_CSS_SLOT_COUNT` is always 4: the panels shown come from this instead.
static CSS_SHOWN_SLOTS: AtomicUsize = AtomicUsize::new(0);
static SAVED_CSS_SHOWN: AtomicUsize = AtomicUsize::new(0);
/// Panels shown when Team mode opens with none saved (the user, 2026-11-21: "the default should probably be 3": a team of two
/// and one opponent; a 4th can still be added). Test builds keep 4: the lanes' menu input sequences (the recomp's `--seq` files) press
/// on a four-panel layout, and the ground capture stalled at the character select on 3 (2026-11-21).
#[cfg(not(feature = "partner_test"))]
const TEAM_DEFAULT_SLOTS: u32 = 3;
#[cfg(feature = "partner_test")]
const TEAM_DEFAULT_SLOTS: u32 = 4;

/// The entries restored on returning to the character select: those saved, up to the panels shown then.
fn saved_restore_count() -> usize {
    let saved = SAVED_CSS_SLOT_COUNT.load(Ordering::Relaxed);
    match SAVED_CSS_SHOWN.load(Ordering::Relaxed) {
        0 => saved,
        shown => saved.min(shown.max(2)),
    }
}
static SAVED_CSS_HASH: [AtomicU64; 4] = [
    AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0),
];
static SAVED_CSS_IS_CPU: [AtomicI32; 4] = [
    AtomicI32::new(0), AtomicI32::new(0), AtomicI32::new(0), AtomicI32::new(0),
];
static SAVED_CSS_TAG: [AtomicI32; 4] = [
    AtomicI32::new(0), AtomicI32::new(0), AtomicI32::new(0), AtomicI32::new(0),
];
static SAVED_CSS_COSTUME: [AtomicU32; 4] = [
    AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0),
];
static SAVED_CSS_NPAD: [AtomicI32; 4] = [
    AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1),
];
static SAVED_CSS_TEAM_COLOR: [AtomicI32; 4] = [
    AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1),
];
/// Saved secondary hash (panel+0x208) for CSS re-entry.
/// For Pokemon Trainer, this is the active sub-starter's hash (Squirtle/Ivysaur/
/// Charizard). Restored to main_bss+0x40 so the CSS shows the correct sub-starter.
static SAVED_CSS_SECONDARY_HASH: [AtomicU64; 4] = [
    AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0),
];
/// Saved CPU level (panel+0x211, 1-9) for CSS re-entry.
static SAVED_CSS_CPU_LEVEL: [AtomicU32; 4] = [
    AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0),
];

/// Snapshot panel pointers from the scene's panel vector at scene+0x250.
unsafe fn cache_panel_ptrs(scene: *const u8) {
    // Reset all cached pointers first.
    for p in &CSS_PANEL_PTRS {
        p.store(0, Ordering::Relaxed);
    }
    let vec_data = core::ptr::read_volatile(scene.add(0x250) as *const usize) as *const u8;
    let vec_end = core::ptr::read_volatile(scene.add(0x258) as *const usize) as *const u8;
    if vec_data.is_null() || vec_end <= vec_data {
        return;
    }
    let count = (vec_end as usize - vec_data as usize) / 0x10;
    for i in 0..count.min(8) {
        let panel = core::ptr::read_volatile(vec_data.add(i * 0x10 + 0x8) as *const usize);
        CSS_PANEL_PTRS[i].store(panel, Ordering::Relaxed);
    }
}

/// Stored original panel layout fn pointer for re-invocation from toggle.
static PANEL_LAYOUT_ORIG_FN: AtomicUsize = AtomicUsize::new(0);
/// The panel layout's original (0 until the first layout call), for the Arena select's CPU panel (TAIGA-1-US-186).
pub(crate) fn panel_layout_original() -> usize { PANEL_LAYOUT_ORIG_FN.load(Ordering::Relaxed) }
/// Last arg2 seen in panel layout hook (needed for re-invocation).
static PANEL_LAYOUT_LAST_ARG2: AtomicU32 = AtomicU32::new(0);

#[skyline::hook(offset = OFFSET_CSS_PANEL_LAYOUT)]
pub unsafe fn css_panel_layout_hook(scene: *mut u8, slot_count: u32, arg2: u32) {
    // Save original fn pointer on first call for re-invocation from toggle.
    if PANEL_LAYOUT_ORIG_FN.load(Ordering::Relaxed) == 0 {
        let f = original!();
        PANEL_LAYOUT_ORIG_FN.store(f as usize, Ordering::Relaxed);
    }
    PANEL_LAYOUT_LAST_ARG2.store(arg2, Ordering::Relaxed);

    if !scene.is_null() {
        let mode_ptr = scene.add(0x16C) as *mut u32;
        let mode = core::ptr::read_volatile(mode_ptr);
        let visible = core::ptr::read_volatile(scene.add(0x160) as *const u32);
        // Recognize training CSS: either mode is still 0xB (first call) or we
        // already changed it to 0x6 on a previous call for the same scene.
        let is_training = mode == 0xB
            || CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed) == scene as usize;
        if is_training {
            CSS_TRAINING_SCENE_PTR.store(scene as usize, Ordering::Relaxed);

            if TEAM_MODE.load(Ordering::Relaxed) {
                // Team mode: expand to 4 slots with smash-like layout (0x6).
                // Use saved slot count from previous session if available.
                // As many as were shown when the last match started; with none saved, `TEAM_DEFAULT_SLOTS`.
                let _ = visible;
                let saved = saved_restore_count() as u32;
                let actual_slots = match saved {
                    0 => TEAM_DEFAULT_SLOTS,
                    n => n.clamp(2, 4),
                };
                core::ptr::write_volatile(mode_ptr, 0x6);
                call_original!(scene, actual_slots, arg2);
                // A new character select: the game's Team Battle is off on it until switched on again.
                DEFERRED_TEAM_BATTLE.store(1, Ordering::Relaxed);
                // Nothing saved: Team Training starts fresh, with player 3 a CPU.
                if saved == 0 && actual_slots >= 3 {
                    default_p3_cpu();
                }
            } else {
                // Solo mode: vanilla training layout (mode=0xB, 2 slots).
                // Cap max_players to 2 so the join handler won't allow a
                // third controller even though 4 panel objects exist.
                core::ptr::write_volatile(scene.add(0x180) as *mut u32, 2);
                call_original!(scene, slot_count.min(2), arg2);
            }
            // Cache panel pointers after layout is done (panels now exist).
            cache_panel_ptrs(scene);
            return;
        }
    }
    call_original!(scene, slot_count, arg2)
}

/// Mode of Training's character select: scene+0x16C, and the first field of css_setup's mode params.
const CSS_MODE_TRAINING: u32 = 0xB;
/// In the function that launches the character select (FUN_710183be60, the only caller of css_setup): `this` is kept at sp+168, and this+216 is the mode it passes to css_setup. The restoration loop is in
/// the same function, before that call. 13.0.5.
const CSS_LAUNCHER_STACK_SLOT: u64 = 168;
const CSS_LAUNCHER_MODE: usize = 216;

/// Whether the restoration loop is running for Training's character select. Every character select runs this loop, and
/// the state it restores is Training's: without this, a Solo Battle after a Training match took Training's fighters and
/// its P3 and P4 (four fighters in a match set up as a 1v1; Switch, 13.0.5).
unsafe fn is_training_css_launch(ctx: &skyline::hooks::InlineCtx) -> bool {
    let launcher = core::ptr::read_volatile((ctx.sp.x() + CSS_LAUNCHER_STACK_SLOT) as *const usize);
    launcher != 0 && core::ptr::read_volatile((launcher + CSS_LAUNCHER_MODE) as *const u32) == CSS_MODE_TRAINING
}

/// Inline hook on the CSS restoration loop's `ldr w19, [x20]` instruction.
/// The game's CSS init resets the second BSS array to -1 for all entries,
/// which causes the restoration loop to skip human panel restoration.
/// This hook writes our saved controller slot (NpadId) to [X20] just before
/// the load executes, so the loop takes the human restoration path.
///
/// Extended for P3/P4 support:
///   - Caches BSS base addresses at iteration 0 (for write_saved_state_to_bss)
///   - Pre-writes second BSS NpadId for entries 2/3 at iteration 0 (in case
///     the loop reaches them after main BSS pre-population fixed the bound)
///   - Writes main BSS type/hash/team for ALL entry types (human + CPU)
///
/// Registers: X21 = entry index (0-based), X20 = second BSS array entry ptr,
///            X28 = main BSS entry ptr (current entry).
#[skyline::hook(offset = OFFSET_CSS_RESTORE_LOOP, inline)]
pub unsafe fn css_restore_loop_hook(ctx: &mut skyline::hooks::InlineCtx) {
    if !is_training_css_launch(ctx) {
        return;
    }
    let entry_idx = ctx.registers[21].x() as usize;
    let second_bss_ptr = ctx.registers[20].x() as *mut i32;
    let main_bss_ptr = ctx.registers[28].x() as usize;

    if second_bss_ptr.is_null() || entry_idx >= 4 {
        return;
    }

    let saved_count = saved_restore_count();

    // --- Iteration 0: cache BSS base addresses + pre-write entries 2/3 ---
    if entry_idx == 0 {
        // Pre-write second BSS NpadId for entries 2/3. The -1 reset at
        // $main+0x23EBB68 has already fired by this point, so our writes
        // persist. The back-edge hook extends the loop to process entries
        // 2/3, which will find correct NpadId values here.
        for i in 2..saved_count.min(4) {
            let target_ptr = (second_bss_ptr as usize + i * BSS_CSS_SECOND_STRIDE) as *mut i32;
            let saved_is_cpu = SAVED_CSS_IS_CPU[i].load(Ordering::Relaxed);
            if saved_is_cpu == 0 {
                // Human: write saved NpadId so the loop takes the human path.
                let saved_npad = SAVED_CSS_NPAD[i].load(Ordering::Relaxed);
                if saved_npad >= 0 {
                    core::ptr::write_volatile(target_ptr, saved_npad);
                    debug_log(&format!(
                        "restore_loop[0]: pre-wrote second_bss[{}] npad={}",
                        i, saved_npad
                    ));
                }
            }
            // CPU entries: -1 is correct (already reset), no write needed.
        }

        // Schedule deferred CPU level restore — the game's restoration loop
        // resets P3/P4 levels to default, so we write saved levels to panels
        // after the loop finishes (consumed by css_btn_rule_draw).
        if saved_count > 1 {
            DEFERRED_CPU_LEVEL_RESTORE.store(true, Ordering::Relaxed);
        }

        debug_log(&format!(
            "restore_loop[0]: cached main_bss={:#x} second_bss={:#x} saved_count={}",
            main_bss_ptr, second_bss_ptr as usize, saved_count
        ));
    }

    if cfg!(feature = "css_costume_probe") && main_bss_ptr != 0 {
        let b = main_bss_ptr as *const u8;
        let bytes: Vec<String> = (0..0xA0).map(|o| format!("{:02x}", core::ptr::read_volatile(b.add(o)))).collect();
        costume_probe(&format!("restore entry={} saved_count={} saved_costume={} saved_hash={:#018x} bss[0..a0]={}",
            entry_idx, saved_count, SAVED_CSS_COSTUME[entry_idx.min(3)].load(Ordering::Relaxed),
            SAVED_CSS_HASH[entry_idx.min(3)].load(Ordering::Relaxed), bytes.join("")));
    }

    if saved_count == 0 || entry_idx >= saved_count {
        return;
    }

    // --- Per-iteration: write BSS data for the current entry ---
    let saved_is_cpu = SAVED_CSS_IS_CPU[entry_idx].load(Ordering::Relaxed);

    // Second BSS: write NpadId for human entries.
    if saved_is_cpu == 0 {
        let saved_npad = SAVED_CSS_NPAD[entry_idx].load(Ordering::Relaxed);
        if saved_npad >= 0 {
            core::ptr::write_volatile(second_bss_ptr, saved_npad);
        }
    }

    // Main BSS: write type, hash, and team color for ALL entry types.
    // This ensures entries 2/3 have correct data even if write_saved_state_to_bss
    // couldn't run (first visit, cached address was 0).
    if main_bss_ptr != 0 {
        let main_bss = main_bss_ptr as *mut u8;
        // Type: 0=human, 1=CPU (overwrite disabled=3 or training's CPU=1 for P2).
        let target_type: i32 = if saved_is_cpu == 0 { 0 } else { 1 };
        core::ptr::write_volatile(main_bss.add(0x30) as *mut i32, target_type);

        // Primary hash at +0x38, secondary hash at +0x40.
        // +0x40 was previously written as a duplicate of +0x38, but for Pokemon
        // Trainer it must be the sub-starter's hash (Squirtle/Ivysaur/Charizard)
        // so the CSS panel shows the correct sub-starter on re-entry.
        let saved_hash = SAVED_CSS_HASH[entry_idx].load(Ordering::Relaxed);
        let saved_secondary = SAVED_CSS_SECONDARY_HASH[entry_idx].load(Ordering::Relaxed);
        let null_hash: u64 = 0xc1ffff0000000000;
        let random_hash: u64 = 0xc100000fd5f7fa78;
        if saved_hash != 0 && saved_hash != null_hash && saved_hash != random_hash {
            core::ptr::write_volatile(main_bss.add(0x38) as *mut u64, saved_hash);
            // Use secondary hash if saved, otherwise fall back to primary.
            let secondary = if saved_secondary != 0 { saved_secondary } else { saved_hash };
            core::ptr::write_volatile(main_bss.add(0x40) as *mut u64, secondary);
            // Not the costume (+0x48, u8): P3/P4's panels have no portrait art but the default costume's, and a
            // restored costume left the portrait blank (Switch 1, 2026-11-28). `restore_panel_costumes` sets it on
            // the panel after the loop instead (TAIGA-1-US-48).
        }

        // Team color at +0x34.
        let saved_team = SAVED_CSS_TEAM_COLOR[entry_idx].load(Ordering::Relaxed);
        if saved_team >= 0 {
            core::ptr::write_volatile(main_bss.add(0x34) as *mut i32, saved_team);
        }
    }

    debug_log(&format!(
        "restore_loop[{}]: is_cpu={} npad={} hash={:#018x} team={}",
        entry_idx, saved_is_cpu,
        SAVED_CSS_NPAD[entry_idx].load(Ordering::Relaxed),
        SAVED_CSS_HASH[entry_idx].load(Ordering::Relaxed),
        SAVED_CSS_TEAM_COLOR[entry_idx].load(Ordering::Relaxed),
    ));

}

/// Inline hook on the restoration loop's back-edge `cmp x21, x23` instruction.
/// The loop exits when X21 == X23 (counter equals bound). X23 is normally 2
/// for training mode, limiting restoration to entries 0/1. This hook overrides
/// X23 to saved_count so entries 2/3 are also processed by the game's own
/// restoration logic (which correctly handles medals, panel images, etc.).
///
/// GDB-confirmed: X23 gets clobbered by `cset w23` in the loop body but is
/// restored from the stack before reaching this point. Our override at the
/// loop-body hook ($main+0x1843144) was therefore ineffective. This back-edge
/// hook fires right before the `cmp`, after the restore, so our value sticks.
#[skyline::hook(offset = OFFSET_CSS_RESTORE_LOOP_BOUND, inline)]
pub unsafe fn css_restore_loop_bound_hook(ctx: &mut skyline::hooks::InlineCtx) {
    if !is_training_css_launch(ctx) {
        return;
    }
    let saved_count = saved_restore_count();
    if saved_count > 2 {
        ctx.registers[23].set_x(saved_count.min(4) as u64);
    }
}

/// Hook for css_confirm_per_player: captures the fighter_kind each slot confirms at CSS.
/// The kind byte at param_1+8 is the raw character ID passed to prefered_starting_fighter_in_duos.
/// process_player_infos (called by the original) loads all fighter resources for this kind,
/// so by the time create_fighter_entry_hook fires, resources are already loaded.
///
/// For P3/P4 with Random selected: the game doesn't resolve Random for mod-added slots,
/// so css_confirm receives kind=0 (Mario). We detect Random via the CSS panel hash,
/// pick a truly random fighter_kind, and override param_1+8 before calling original.
/// This causes process_player_infos to load the random character's resources.
#[skyline::hook(offset = OFFSET_CSS_CONFIRM)]
pub unsafe fn css_confirm_hook(param_1: *mut u8, param_2: *mut u8) {
    let player_index = core::ptr::read_volatile(param_1.add(0xa7)) as usize;
    let mut fighter_kind = core::ptr::read_volatile(param_1.add(8) as *const i8) as i32;

    // Resolve Random for P3/P4: clone_write fires BEFORE css_confirm and pre-picks
    // the random character (storing kind in RANDOM_PICKED_KIND + writing hash to .bss).
    // Here we just read the pre-picked kind and override param_1+8 so
    // process_player_infos loads the correct character's resources.
    if player_index < 4 && TRAINING_CSS.load(Ordering::Relaxed) {
        let picked = RANDOM_PICKED_KIND[player_index].load(Ordering::Relaxed);
        if picked >= 0 {
            debug_log(&format!(
                "css_confirm: player_index={} RANDOM → using pre-picked kind={}",
                player_index, picked
            ));
            fighter_kind = picked;
            core::ptr::write_volatile(param_1.add(8) as *mut i8, picked as i8);
        }
    }

    debug_log(&format!(
        "css_confirm: player_index={} fighter_kind={} (0x{:x})",
        player_index, fighter_kind, fighter_kind
    ));

    if player_index < 8 {
        CSS_CONFIRMED_KINDS[player_index].store(fighter_kind, Ordering::Relaxed);
    }

    call_original!(param_1, param_2)
}

/// Hook for create_fighter_entry: override fighter_kind for entries 2/3 with CSS picks.
/// Training mode always creates 4 entries (0-3), cloning CPU1's kind for 2/3.
/// This hook replaces the cloned kind with what P3/P4 actually picked at CSS.
///
/// Priority for determining fighter_kind:
///   1. CLONE_WRITE_KINDS — derived from CSS panel hash in clone_write_hook.
///      Handles special chars (Pokemon Trainer) where css_confirm returns wrong data.
///   2. CSS_CONFIRMED_KINDS — from css_confirm_hook. Works for most characters.
///   3. No override — keep the cloned kind from CPU1.
#[skyline::hook(offset = OFFSET_CREATE_FIGHTER_ENTRY)]
pub unsafe fn create_fighter_entry_hook(inner: *mut u8, entry_id: u32, init_data: *mut u8) {
    // Partner test batches (one boot, many pairs, 2026-11-18): each match's partner creation starts the drill afresh.
    #[cfg(feature = "partner_test")]
    if entry_id == 2 && TRAINING_CSS.load(Ordering::Relaxed) {
        crate::training::partner::test_script::new_match();
    }
    if TRAINING_CSS.load(Ordering::Relaxed) && !init_data.is_null() && (entry_id == 2 || entry_id == 3) {
        let original_kind = core::ptr::read_volatile(init_data.add(0x18) as *const i32);

        // Prefer clone_write's derivation (from panel hash) for special characters.
        let cw_kind = CLONE_WRITE_KINDS[entry_id as usize].load(Ordering::Relaxed);
        let css_kind = CSS_CONFIRMED_KINDS[entry_id as usize].load(Ordering::Relaxed);

        let creation_kind = if cw_kind >= 0 {
            cw_kind // Pokemon Trainer etc. — clone_write derived the correct kind
        } else if css_kind >= 0 {
            css_kind // Normal characters — css_confirm is correct
        } else {
            -1
        };

        if creation_kind >= 0 {
            debug_log(&format!(
                "create_fighter_entry: entry={} original={} cw_kind={} css_kind={} → creation={}",
                entry_id, original_kind, cw_kind, css_kind, creation_kind
            ));
            core::ptr::write_volatile(init_data.add(0x18) as *mut i32, creation_kind);
        }
    }

    call_original!(inner, entry_id, init_data)
}

/// Hook for FUN_710066ded0 (css_char_list_load): CSS character resource preloader.
///
/// Called during the CSS phase when a character is selected. Also called from
/// css_preload_random_chars for VS/Smash random character preloading.
///
/// Build 9: observation-only. Log the sel_buf first field (kind_id) passed by
/// the game to understand the format. Do NOT inject extra calls — previous
/// builds proved that adding entries to the CSS list (even during CSS) with our
/// simplified sel_buf format corrupts the spawn pipeline.
#[skyline::hook(offset = OFFSET_LOAD_FIGHTER_VIA_CSS)]
pub unsafe fn load_fighter_via_css_hook(css_list_head: usize, sel: *const u8) {
    call_original!(css_list_head, sel);
}

/// Hook for FUN_71017e88d0: resource-path builder, called immediately before
/// FUN_71002c9900 in FUN_710064f820's per-entry Lua AI init block.
///
/// When type_id == 0x13 (AI param path), this is the last call before Lua AI init.
/// If the fighter kind is not one of the CSS-selected characters, its NSS module is
/// not loaded and FUN_71002c9900 will crash on a null GOT trampoline. We build a
/// whitelist from P1/CPU1 (via FighterManager) plus all CSS-confirmed kinds (P3/P4).
/// Pokemon Trainer selections expand to include all three Pokemon kinds.
///
/// NOTE: TRAINING_MENU_ADDR is null during training mode load (set only by dtm_stale_handle,
/// which fires later). Use FIGHTER_MANAGER_ADDR instead — it is set at mod startup via
/// LookupSymbol and P1/CPU1 FighterEntries are initialized before FUN_710064f820 runs.
#[skyline::hook(offset = *OFFSET_LUA_AI_PATH_BUILDER)]
pub unsafe fn lua_ai_path_hook(out: *mut u8, module_ptr: *mut u8, kind: u32, type_id: u32) {
    if type_id == 0x13 {
        if !is_kind_resource_loaded(kind as i32) {
            SKIP_NEXT_LUA_AI_INIT.store(true, Ordering::Relaxed);
            return;
        }
    }
    call_original!(out, module_ptr, kind, type_id)
}

/// Check whether a fighter kind's resources are loaded (CSS-selected or derived).
/// Returns true if the kind matches any CSS-confirmed character or P1/CPU1,
/// including Pokemon Trainer's three sub-Pokemon kinds.
#[path = "doubles_resource_kinds.rs"]
mod resource_kinds;

unsafe fn is_kind_resource_loaded(kind: i32) -> bool {
    use resource_kinds::selected_kind_includes;
    let (p1_kind, cpu1_kind) = css_kinds_from_fighter_manager();
    if selected_kind_includes(p1_kind, kind) || selected_kind_includes(cpu1_kind, kind) {
        return true;
    }
    for slot_kind in &CSS_CONFIRMED_KINDS {
        if selected_kind_includes(slot_kind.load(Ordering::Relaxed), kind) {
            return true;
        }
    }
    for clone_kind in &CLONE_WRITE_KINDS {
        if selected_kind_includes(clone_kind.load(Ordering::Relaxed), kind) {
            return true;
        }
    }
    false
}

/// Navigate FighterManager → FighterManagerInner → FighterEntry[0/1] to read the
/// CSS-selected fighter kinds for P1 (entry 0) and CPU1 (entry 1).
///
/// Layout (confirmed via GDB):
///   FIGHTER_MANAGER_ADDR (usize) = addr of singleton ptr variable
///   *(FIGHTER_MANAGER_ADDR) = FighterManager*
///   *(FighterManager*) = FighterManagerInner*
///   FighterManagerInner* + entry_id * 8 + 0x20 = &FighterEntry*
///   FighterEntry* + 0x18 = fighter_kind (i32)
///
/// Returns (-1, -1) if navigation fails (FighterManager not yet set up).
unsafe fn css_kinds_from_fighter_manager() -> (i32, i32) {
    let fm_singleton_ptr = read(&FIGHTER_MANAGER_ADDR);
    if fm_singleton_ptr == 0 {
        return (-1, -1);
    }
    let fm = *(fm_singleton_ptr as *const usize);
    if fm == 0 {
        return (-1, -1);
    }
    let inner = *(fm as *const usize);
    if inner == 0 {
        return (-1, -1);
    }
    let slot0 = *((inner + 0 * 8 + 0x20) as *const usize); // P1  FighterEntry*
    let slot1 = *((inner + 1 * 8 + 0x20) as *const usize); // CPU1 FighterEntry*
    let p1_kind = if slot0 != 0 {
        *((slot0 + 0x18) as *const i32)
    } else {
        -1
    };
    let cpu1_kind = if slot1 != 0 {
        *((slot1 + 0x18) as *const i32)
    } else {
        -1
    };
    (p1_kind, cpu1_kind)
}

/// Hook for FUN_71002c9900: Lua AI agent init.
/// Returns early (without crashing) when lua_ai_path_hook flagged that this
/// invocation is for an override character whose NSS module is not loaded.
#[skyline::hook(offset = OFFSET_LUA_AI_INIT)]
pub unsafe fn lua_ai_init_hook(lua_obj: *mut u8, resource: *mut u8) {
    if SKIP_NEXT_LUA_AI_INIT.swap(false, Ordering::Relaxed) {
        return;
    }
    call_original!(lua_obj, resource)
}

/// Hook for FUN_710064f820 (lua_ai_orchestrator): skip the entire AI think
/// pipeline for human-controlled entries by temporarily NULLing their agent
/// pointers. The orchestrator naturally skips NULL entries.
///
/// Layout:
///   ai_mgr + 0x28:   entry count (i32)
///   ai_mgr + 0x4178: array of AI agent pointers (one per entry, 8 bytes each)
///
/// Entry 0 (P1) is left untouched — the post-loop section dereferences it
/// unconditionally for button-mapping and training-mode command processing.
#[skyline::hook(offset = OFFSET_LUA_AI_ORCHESTRATOR)]
pub unsafe fn lua_ai_orchestrator_hook(ai_mgr: *mut u8) {
    let entry_base = ai_mgr.add(0x4178) as *mut usize;
    let count = *(ai_mgr.add(0x28) as *const i32);
    let max = (count as usize).min(4);

    // Diagnostic: log first N orchestrator calls to see if it's per-entry or global.
    static ORCH_LOG_COUNT: AtomicU32 = AtomicU32::new(0);
    let log_n = ORCH_LOG_COUNT.fetch_add(1, Ordering::Relaxed);
    if is_team_mode() && log_n < 8 {
        let mut msg = format!("AI_ORCH[{}]: ptr=0x{:x} count={}", log_n, ai_mgr as usize, count);
        for i in 0..4 {
            let ptr = core::ptr::read_volatile(entry_base.add(i));
            if ptr != 0 {
                let eid = core::ptr::read_volatile((ptr + 0x6C) as *const i32);
                msg.push_str(&format!(" [{}]=eid{}", i, eid));
            } else {
                msg.push_str(&format!(" [{}]=NULL", i));
            }
        }
        debug_log(&msg);
    }

    // Save and NULL human entries (skip index 0 — post-loop dereferences it)
    let mut saved: [(usize, usize); 3] = [(0, 0); 3];
    let mut n = 0usize;
    for i in 1..max {
        let ptr = core::ptr::read_volatile(entry_base.add(i));
        if ptr != 0 && is_human_entry(i as i32) {
            saved[n] = (i, ptr);
            n += 1;
            core::ptr::write_volatile(entry_base.add(i), 0usize);
        }
    }

    call_original!(ai_mgr);

    // Restore pointers so other systems can still read them
    for j in 0..n {
        let (idx, val) = saved[j];
        core::ptr::write_volatile(entry_base.add(idx), val);
    }
}

/// Hook for FUN_7100658ad0 (fighter_ai_init): one-shot per-entry AI agent creation.
/// Diagnostic: log the struct state to understand the per-entry AI init flow.
#[skyline::hook(offset = OFFSET_FIGHTER_AI_INIT)]
pub unsafe fn fighter_ai_init_hook(ai_data: *mut u8) {
    let entry_id = core::ptr::read_volatile(ai_data.add(0xE0) as *const i32);
    let count = core::ptr::read_volatile(ai_data.add(0x28) as *const i32);
    let obj_count = core::ptr::read_volatile(ai_data.add(0x4150) as *const u64);
    let kind0 = core::ptr::read_volatile(ai_data.add(0x18) as *const i32);
    let kind1 = core::ptr::read_volatile(ai_data.add(0x1C) as *const i32);
    let kind2 = core::ptr::read_volatile(ai_data.add(0x20) as *const i32);
    let kind3 = core::ptr::read_volatile(ai_data.add(0x24) as *const i32);
    debug_log(&format!(
        "FIGHTER_AI_INIT: ptr=0x{:x} entry_id={} count={} obj_count={} kinds=[{},{},{},{}]",
        ai_data as usize, entry_id, count, obj_count, kind0, kind1, kind2, kind3
    ));

    call_original!(ai_data);

    // Log agent array after creation
    let new_count = core::ptr::read_volatile(ai_data.add(0x28) as *const i32);
    let mut msg = format!("FIGHTER_AI_INIT_POST: count={}", new_count);
    for i in 0..4usize {
        let agent = core::ptr::read_volatile(ai_data.add(0x4178 + i * 8) as *const usize);
        if agent != 0 {
            let eid = core::ptr::read_volatile((agent + 0x6C) as *const i32);
            let fk = core::ptr::read_volatile((agent + 0x74) as *const i32);
            msg.push_str(&format!(" [{}]=eid={},kind={}", i, eid, fk));
        } else {
            msg.push_str(&format!(" [{}]=NULL", i));
        }
    }
    debug_log(&msg);
}

/// Hook for FUN_7101788260 (clone_write): override config fields for entries 2/3
/// so they get the correct character, player type, and controller binding instead
/// of CPU1's cloned values.
///
/// The training mode transition builds ONE config buffer from CPU1's data and calls
/// clone_write 4× for entries 0, 1, 2, 3. We override:
///   - config[0x88] (ui_chara hash)  — from CSS panel+0x200
///   - config[0x78] (player type)    — 0=human, 1=CPU; from CSS panel+0x1F8
///   - config[0x7C] (npad/controller)— hardware npad for human, -1 for CPU
///
/// Panel access: scene+0x250 is a std::vector of (vtable, panel_ptr) pairs (0x10 each).
#[skyline::hook(offset = *OFFSET_CLONE_WRITE)]
pub unsafe fn clone_write_hook(config: *mut u8, entry_index: u32, byte_flag: u8, bss_out: *mut u8) {
    // Only apply training-specific overrides when transitioning from the
    // training CSS. In other modes (Smash, etc.) just call through.
    if CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed) == 0 {
        call_original!(config, entry_index, byte_flag, bss_out);
        return;
    }

    // On the first clone_write call (entry 0), snapshot all panel state so we
    // can restore it when the user returns to CSS from training mode.
    if entry_index == 0 {
        save_css_state_for_reentry();
        invalidate_hit_teams();
        // Set the vanilla team battle flag early so the renderer's init
        // picks up team mode before the first render frame.
        sync_team_battle_flag();
        // Signal game_tick to write fi_data+0x2C before the first render pass.
        OUTLINE_INIT_PENDING.store(is_team_mode(), Ordering::Relaxed);
        // Reset npad→entry mapping. Entry 0 always uses npad 0.
        for i in 0..8 {
            NPAD_TO_ENTRY[i].store(-1, Ordering::Relaxed);
        }
        NPAD_TO_ENTRY[0].store(0, Ordering::Relaxed);
        // Reset human entry npad tracking.
        for slot in &HUMAN_ENTRY_NPAD {
            slot.store(-1, Ordering::Relaxed);
        }
        // Reset tag/profile tracking and cached mappings.
        for slot in &HUMAN_ENTRY_TAG {
            slot.store(0, Ordering::Relaxed);
        }
        for i in 0..4 {
            *CACHED_PROFILE_MAPPING[i].0.get() = None;
        }
    }

    // Track human/CPU status for entry 1 from config[0x78].
    // Entry 0 is always human (default). Entries 2/3 are tracked inside
    // their override block below (config has CPU1's data here, not theirs).
    if entry_index == 1 && !config.is_null() {
        let config_type = core::ptr::read_volatile(config.add(0x78) as *const i32);
        let is_entry1_human = config_type == 0;
        CSS_ENTRY_IS_HUMAN[1].store(is_entry1_human, Ordering::Relaxed);
        // Save entry 1's CSS level for runtime self+0xC0C rank override.
        let entry1_level = core::ptr::read_volatile(config.add(0x91) as *const u8);
        RUNTIME_CPU_LEVEL[1].store(entry1_level as u32, Ordering::Relaxed);
        // Read tag/profile index — prefer CSS panel (config may have P1's tag
        // from the shared buffer), fall back to config[0x214].
        let config_tag = core::ptr::read_volatile(config.add(0x214) as *const u32);
        let panel_tag = read_css_panel_tag(1);
        let entry1_tag = if panel_tag > 0 || is_entry1_human { panel_tag } else { config_tag };
        HUMAN_ENTRY_TAG[1].store(entry1_tag, Ordering::Relaxed);
        cache_profile_mapping(1, entry1_tag);

        if is_entry1_human {
            // config[0x7C] is NOT reliable for entry 1 — the game reuses a
            // shared config buffer and may leave P1's npad (0) here instead of
            // P2's actual npad. Read from CSS panel like entries 2/3.
            let config_npad = core::ptr::read_volatile(config.add(0x7C) as *const i32);
            let panel_npad = read_css_panel_npad(1);
            let fim_npad = FIM_NPAD_FOR_ENTRY[1].load(Ordering::Relaxed);
            let entry1_npad = if panel_npad >= 0 {
                panel_npad
            } else if fim_npad >= 0 {
                fim_npad
            } else if config_npad >= 0 {
                config_npad // last resort: trust config
            } else {
                1 // fallback
            };
            // Write corrected npad back to config so the game's clone_write
            // original uses the right controller binding.
            core::ptr::write_volatile(config.add(0x7C) as *mut i32, entry1_npad);
            HUMAN_ENTRY_NPAD[1].store(entry1_npad, Ordering::Relaxed);
            if entry1_npad >= 0 && entry1_npad < 8 {
                NPAD_TO_ENTRY[entry1_npad as usize].store(1, Ordering::Relaxed);
            }
            debug_log(&format!(
                "clone_write: entry=1 HUMAN npad={} (panel={} fim={} config={})",
                entry1_npad, panel_npad, fim_npad, config_npad
            ));
        } else {
            // CPU P2: force npad to -1 so its CMI controller_index won't
            // collide with a human entry that uses the same hardware npad.
            HUMAN_ENTRY_NPAD[1].store(-1, Ordering::Relaxed);
            core::ptr::write_volatile(config.add(0x7C) as *mut i32, -1);
        }
    }

    // Diagnostic: log P2's native hash so we can see what db the game uses
    if entry_index == 1 && !config.is_null() {
        let native_hash = core::ptr::read_volatile(config.add(0x88) as *const u64);
        let native_db = (native_hash >> 40) & 0xFFFF;
        debug_log(&format!(
            "clone_write: entry=1 NATIVE hash={:#018x} db={}",
            native_hash, native_db
        ));
    }

    if (entry_index == 2 || entry_index == 3) && !config.is_null() {
        // Save original values so subsequent calls see CPU1's data.
        let saved_hash = core::ptr::read_volatile(config.add(0x88) as *const u64);
        let saved_type = core::ptr::read_volatile(config.add(0x78) as *const i32);
        let saved_npad = core::ptr::read_volatile(config.add(0x7C) as *const i32);

        // Read CSS panel hash to determine the selected character.
        let panel_hash = read_css_panel_hash(entry_index);
        let db_idx = if panel_hash != 0 { db_index_from_hash(panel_hash) } else { -1 };

        // Random (db_index 0): pick a random character and write its hash to config
        // so the HUD portrait loads correctly. Also store the kind for css_confirm.
        let is_random = db_idx == 0;
        if is_random {
            let (kind, hash) = pick_random_character();
            RANDOM_PICKED_KIND[entry_index as usize].store(kind, Ordering::Relaxed);
            core::ptr::write_volatile(config.add(0x88) as *mut u64, hash);
            let written_db = (hash >> 40) & 0xFFFF;
            debug_log(&format!(
                "clone_write: entry={} RANDOM(v5) → fk={} db={} hash={:#018x}",
                entry_index, kind, written_db, hash
            ));
        } else if panel_hash != 0 {
            // Pokemon Trainer (db_index 38): the trainer itself has no fighter_kind
            // in the game's hash resolver — it returns -1, causing clone_write to
            // default to kind 0 (Mario). The native CSS resolves PT to a sub-starter
            // (Squirtle/Ivysaur/Charizard) before the config is built, but our
            // mod-added P3/P4 panels don't go through that resolution.
            // Fix: read the panel's secondary hash (panel+0x208) which stores the
            // active sub-starter. css_panel_set_chara_hash writes it there, and the
            // CSS cycling (A button) updates it. Falls back to Squirtle if unset.
            let write_hash = if db_idx == 38 {
                const SQUIRTLE_HASH: u64 = ui_hash(39, 0x1280f1c82e);
                const IVYSAUR_HASH: u64 = ui_hash(40, 0x14ef73f367);
                const CHARIZARD_HASH: u64 = ui_hash(41, 0x12915a4ff6);

                let sub_hash = read_css_panel_secondary_hash(entry_index);
                let sub_db = if sub_hash != 0 { db_index_from_hash(sub_hash) } else { -1 };
                let resolved = match sub_db {
                    39 => SQUIRTLE_HASH,
                    40 => IVYSAUR_HASH,
                    41 => CHARIZARD_HASH,
                    _ => SQUIRTLE_HASH, // default if secondary hash is unset/invalid
                };
                debug_log(&format!(
                    "clone_write: entry={} PT detected, sub_hash={:#018x} sub_db={} → {:#018x}",
                    entry_index, sub_hash, sub_db, resolved
                ));
                resolved
            } else {
                panel_hash
            };

            // Normal character (or PT→sub-starter substitution): override config hash.
            core::ptr::write_volatile(config.add(0x88) as *mut u64, write_hash);
            // Derive fighter_kind from the hash for special characters where
            // css_confirm returns the wrong value (e.g. Pokemon Trainer → 0).
            let derived_kind = fighter_kind_from_db_index(db_idx);
            if derived_kind >= 0 {
                CLONE_WRITE_KINDS[entry_index as usize].store(derived_kind, Ordering::Relaxed);
            }
        }

        // Override player type and npad from the CSS panel's human/CPU flag.
        let is_cpu = read_css_panel_is_cpu(entry_index);
        CSS_ENTRY_IS_HUMAN[entry_index as usize].store(!is_cpu, Ordering::Relaxed);
        if is_cpu {
            core::ptr::write_volatile(config.add(0x78) as *mut i32, 1); // CPU
            core::ptr::write_volatile(config.add(0x7C) as *mut i32, -1); // no controller
            HUMAN_ENTRY_NPAD[entry_index as usize].store(-1, Ordering::Relaxed);
        } else {
            core::ptr::write_volatile(config.add(0x78) as *mut i32, 0); // human
            // Read the hardware npad from CSS panel or fall back to FIM-tracked npad.
            let panel_npad = read_css_panel_npad(entry_index);
            let fim_npad = FIM_NPAD_FOR_ENTRY[entry_index as usize].load(Ordering::Relaxed);
            let npad = if panel_npad >= 0 {
                panel_npad
            } else if fim_npad >= 0 {
                fim_npad
            } else {
                entry_index as i32 // last resort fallback
            };
            core::ptr::write_volatile(config.add(0x7C) as *mut i32, npad);
            HUMAN_ENTRY_NPAD[entry_index as usize].store(npad, Ordering::Relaxed);
            if npad >= 0 && npad < 8 {
                NPAD_TO_ENTRY[npad as usize].store(entry_index as i32, Ordering::Relaxed);
            }
            debug_log(&format!(
                "clone_write: entry={} HUMAN npad={} (panel={} fim={})",
                entry_index, npad, panel_npad, fim_npad
            ));
        }

        // Override costume index so entries 2/3 get their CSS-selected costume
        // instead of CPU1's. config[0x90] = costume index (u8, 0-7 typically).
        // Panel+0x210 stores the costume index set by css_panel_set_chara_hash.
        //
        // Only override when a character was selected from CSS (panel_hash != 0).
        // When deactivated (panel_hash == 0), vanilla clones from P2 with
        // deduplicated costumes — overriding would break that.
        let saved_costume = core::ptr::read_volatile(config.add(0x90) as *const u8);
        if panel_hash != 0 {
            let panel_costume = read_css_panel_costume(entry_index);
            core::ptr::write_volatile(config.add(0x90) as *mut u8, panel_costume);
        }
        costume_probe(&format!("clone entry={} config_costume_before={} panel_hash={:#018x} panel_costume={}",
            entry_index, saved_costume, panel_hash, read_css_panel_costume(entry_index)));

        // Override CPU level so entries 2/3 get their CSS-selected level
        // instead of CPU1's. Two config fields matter:
        //   config[0x224] (u32) = AI rank (0-100), used FIRST by clone_write.
        //   config[0x91]  (u8)  = CSS level (1-9), fallback when [0x224] > 100.
        // Both must be overridden because clone_write takes config[0x224]
        // directly when it's ≤100, bypassing the config[0x91] lookup entirely.
        let saved_cpu_level = core::ptr::read_volatile(config.add(0x91) as *const u8);
        let saved_ai_rank = core::ptr::read_volatile(config.add(0x224) as *const u32);
        if is_cpu {
            let panel_cpu_level = read_css_panel_cpu_level(entry_index);
            if panel_cpu_level > 0 {
                core::ptr::write_volatile(config.add(0x91) as *mut u8, panel_cpu_level);
                let rank = css_level_to_ai_rank(panel_cpu_level) as u32;
                core::ptr::write_volatile(config.add(0x224) as *mut u32, rank);
                // Save for runtime self+0xC0C rank override in dtm_set_cpu_controls.
                RUNTIME_CPU_LEVEL[entry_index as usize].store(panel_cpu_level as u32, Ordering::Relaxed);
            }
        }

        // Override tag/profile index so clone_write loads the correct button
        // mappings from the player's tag instead of CPU1's.
        // config[0x214] = tag index (used to look up profile at base + idx * 0xf7d8).
        let saved_tag = core::ptr::read_volatile(config.add(0x214) as *const u32);
        let panel_tag = read_css_panel_tag(entry_index);
        if !is_cpu {
            core::ptr::write_volatile(config.add(0x214) as *mut u32, panel_tag);
            // Save tag for later profile lookup in FIM extra calls.
            HUMAN_ENTRY_TAG[entry_index as usize].store(panel_tag, Ordering::Relaxed);
            cache_profile_mapping(entry_index as usize, panel_tag);
        }

        debug_log(&format!(
            "clone_write: entry={} is_cpu={} hash={:#018x} costume={} tag={} cpu_lv={} ai_rank={}",
            entry_index, is_cpu,
            if panel_hash != 0 { panel_hash } else { saved_hash },
            core::ptr::read_volatile(config.add(0x90) as *const u8), panel_tag,
            core::ptr::read_volatile(config.add(0x91) as *const u8),
            core::ptr::read_volatile(config.add(0x224) as *const u32)
        ));

        call_original!(config, entry_index, byte_flag, bss_out);

        // Verify: read the AI rank that clone_write actually wrote to bss_out+0x79.
        if !bss_out.is_null() {
            let actual_rank = core::ptr::read_volatile(bss_out.add(0x79) as *const u8);
            debug_log(&format!(
                "clone_write: entry={} bss_out_rank={} (expected from config[0x224])",
                entry_index, actual_rank
            ));
        }

        // Restore so the next call sees the original CPU1 values.
        core::ptr::write_volatile(config.add(0x88) as *mut u64, saved_hash);
        core::ptr::write_volatile(config.add(0x78) as *mut i32, saved_type);
        core::ptr::write_volatile(config.add(0x7C) as *mut i32, saved_npad);
        core::ptr::write_volatile(config.add(0x90) as *mut u8, saved_costume);
        core::ptr::write_volatile(config.add(0x91) as *mut u8, saved_cpu_level);
        core::ptr::write_volatile(config.add(0x224) as *mut u32, saved_ai_rank);
        core::ptr::write_volatile(config.add(0x214) as *mut u32, saved_tag);

        // Write team outline color to bss_out so fighter init picks it up.
        if is_team_mode() && !bss_out.is_null() {
            let team_color = TEAM_COLORS[entry_index as usize].load(Ordering::Relaxed);
            // bss_out+0x84: known team color field (u16), consumed by fighter init → fi_data+0x84
            core::ptr::write_volatile(bss_out.add(0x84) as *mut u16, team_color as u16);
        }
        return;
    }
    call_original!(config, entry_index, byte_flag, bss_out);

    // Write team outline color for entries 0/1 too.
    if is_team_mode() && (entry_index as usize) < 4 && !bss_out.is_null() {
        let team_color = TEAM_COLORS[entry_index as usize].load(Ordering::Relaxed);
        core::ptr::write_volatile(bss_out.add(0x84) as *mut u16, team_color as u16);
    }
}

/// Read the ui_chara hash from the cached CSS panel pointer for `entry_index`.
/// Panel pointers are cached by `cache_panel_ptrs` during CSS setup; the panel
/// objects survive the vector .clear() that happens before clone_write fires.
/// Returns 0 on any failure.
unsafe fn read_css_panel_hash(entry_index: u32) -> u64 {
    if entry_index as usize >= CSS_PANEL_PTRS.len() {
        return 0;
    }
    let panel = CSS_PANEL_PTRS[entry_index as usize].load(Ordering::Relaxed) as *const u8;
    if panel.is_null() {
        debug_log(&format!("read_css_panel_hash: entry={} FAIL panel=null", entry_index));
        return 0;
    }
    // panel+0x200: ui_chara hash (64-bit, 0xC1... format)
    let hash = core::ptr::read_volatile(panel.add(0x200) as *const u64);
    if (hash & 0xFF00000000000000) == 0xC100000000000000 && (hash & 0xFFFFFFFFFF) != 0 {
        hash
    } else {
        debug_log(&format!(
            "read_css_panel_hash: entry={} FAIL bad_hash={:#018x} panel={:#x}",
            entry_index, hash, panel as usize
        ));
        0
    }
}

/// Read the secondary ui_chara hash from the cached CSS panel for `entry_index`.
/// panel+0x208: u64, set by css_panel_set_chara_hash alongside the primary hash.
/// For Pokemon Trainer, this stores the active sub-starter's hash (Squirtle/
/// Ivysaur/Charizard), updated when the player cycles with A on the CSS.
/// Returns 0 on failure.
unsafe fn read_css_panel_secondary_hash(entry_index: u32) -> u64 {
    if entry_index as usize >= CSS_PANEL_PTRS.len() {
        return 0;
    }
    let panel = CSS_PANEL_PTRS[entry_index as usize].load(Ordering::Relaxed) as *const u8;
    if panel.is_null() {
        return 0;
    }
    let hash = core::ptr::read_volatile(panel.add(0x208) as *const u64);
    if (hash & 0xFF00000000000000) == 0xC100000000000000 && (hash & 0xFFFFFFFFFF) != 0 {
        hash
    } else {
        0
    }
}

/// Read the human/CPU flag from the cached CSS panel for `entry_index`.
/// panel+0x1F8: u32, 0 = human, 1 = CPU (confirmed via GDB).
/// Returns true if CPU, false if human or on any failure (default to human).
unsafe fn read_css_panel_is_cpu(entry_index: u32) -> bool {
    if entry_index as usize >= CSS_PANEL_PTRS.len() {
        return false;
    }
    let panel = CSS_PANEL_PTRS[entry_index as usize].load(Ordering::Relaxed) as *const u8;
    if panel.is_null() {
        return false;
    }
    let flag = core::ptr::read_volatile(panel.add(0x1F8) as *const u32);
    flag != 0
}

/// Read the tag/profile index from the cached CSS panel for `entry_index`.
/// panel+0x394: u32 tag index (0-60). Used by clone_write to look up button
/// mappings from the profile at DAT_7105313510 → base + tag * 0xf7d8.
/// Returns 0 (default tag) on failure.
unsafe fn read_css_panel_tag(entry_index: u32) -> u32 {
    if entry_index as usize >= CSS_PANEL_PTRS.len() {
        return 0;
    }
    let panel = CSS_PANEL_PTRS[entry_index as usize].load(Ordering::Relaxed) as *const u8;
    if panel.is_null() {
        return 0;
    }
    let tag = core::ptr::read_volatile(panel.add(0x394) as *const u32);
    // Sanity check: tag index should be < 61 (0x3D).
    if tag < 0x3D {
        tag
    } else {
        0
    }
}

/// Read the costume index from the cached CSS panel for `entry_index`.
/// panel+0x210: u8 costume index (0-7), set by css_panel_set_chara_hash.
/// Returns 0 (default costume) on failure.
unsafe fn read_css_panel_costume(entry_index: u32) -> u8 {
    if entry_index as usize >= CSS_PANEL_PTRS.len() {
        return 0;
    }
    let panel = CSS_PANEL_PTRS[entry_index as usize].load(Ordering::Relaxed) as *const u8;
    if panel.is_null() {
        return 0;
    }
    core::ptr::read_volatile(panel.add(0x210))
}

/// Read the CPU level from the cached CSS panel for `entry_index`.
/// panel+0x211: u8 CPU level (1-9), set by the CSS level picker.
/// clone_write reads config[0x91] as the CSS level and converts it to an
/// AI rank (0-100) via a lookup table. Without this override, entries 2/3
/// always inherit CPU1's level from the shared config buffer.
/// Returns 0 on failure (clone_write treats 0 as rank 0 = weakest).
unsafe fn read_css_panel_cpu_level(entry_index: u32) -> u8 {
    if entry_index as usize >= CSS_PANEL_PTRS.len() {
        return 0;
    }
    let panel = CSS_PANEL_PTRS[entry_index as usize].load(Ordering::Relaxed) as *const u8;
    if panel.is_null() {
        return 0;
    }
    core::ptr::read_volatile(panel.add(0x211))
}

/// Convert a CSS CPU level (1-9) to the AI rank value (0-100) that
/// clone_write stores at bss_out+0x79. Uses the same lookup table as
/// the game's clone_write_entry_to_bss (constant 0x644b3c302a1f150f).
pub fn css_level_to_ai_rank(css_level: u8) -> u8 {
    const RANK_TABLE: [u8; 10] = [0, 0, 15, 21, 31, 42, 48, 60, 75, 100];
    if (css_level as usize) < RANK_TABLE.len() {
        RANK_TABLE[css_level as usize]
    } else {
        0
    }
}

/// Read the hardware npad (NpadId) of the controller driving a CSS panel: panel+0x390, -1 for none (CPU and
/// empty panels). Returns -1 on failure.
///
/// This used to read panel+0x1FC, which is the panel's team (0 red, 1 blue, 2 green, 3 yellow), not its
/// controller. A human P2 was bound to the controller numbered like its team: with blue (1) that is often
/// the second controller, so it usually worked, but on 13.0.5 hardware P2's controller was npad 3, P2 was
/// bound to npad 1 and couldn't move. +0x390 read 2 for P1 (P1's controller in the match: npad 2) and 3 for
/// P2. Valid NpadIds are 0-7 and 0x20 (handheld).
unsafe fn read_css_panel_npad(entry_index: u32) -> i32 {
    if entry_index as usize >= CSS_PANEL_PTRS.len() {
        return -1;
    }
    let panel = CSS_PANEL_PTRS[entry_index as usize].load(Ordering::Relaxed) as *const u8;
    if panel.is_null() {
        return -1;
    }
    let npad = core::ptr::read_volatile(panel.add(0x390) as *const i32);
    if (0..8).contains(&npad) || npad == 0x20 {
        npad
    } else {
        -1
    }
}

/// Save all 4 panels' state so css_panel_layout_hook can restore it on re-entry.
/// Called once per training transition (from clone_write_hook, entry 0).
unsafe fn save_css_state_for_reentry() {
    let mut count = 0usize;
    for i in 0..4usize {
        let panel = CSS_PANEL_PTRS[i].load(Ordering::Relaxed) as *const u8;
        if panel.is_null() {
            continue;
        }
        count = i + 1;
        SAVED_CSS_HASH[i].store(
            core::ptr::read_volatile(panel.add(0x200) as *const u64),
            Ordering::Relaxed,
        );
        SAVED_CSS_IS_CPU[i].store(
            core::ptr::read_volatile(panel.add(0x1F8) as *const i32),
            Ordering::Relaxed,
        );
        SAVED_CSS_TAG[i].store(
            core::ptr::read_volatile(panel.add(0x394) as *const i32),
            Ordering::Relaxed,
        );
        SAVED_CSS_COSTUME[i].store(
            core::ptr::read_volatile(panel.add(0x210) as *const u8) as u32,
            Ordering::Relaxed,
        );
        // Save NpadId (controller slot) from panel+0x390, the panel's controller (read_css_panel_npad).
        SAVED_CSS_NPAD[i].store(
            core::ptr::read_volatile(panel.add(0x390) as *const i32),
            Ordering::Relaxed,
        );
        // Save team color from our TEAM_COLORS global (persists across frames).
        SAVED_CSS_TEAM_COLOR[i].store(
            TEAM_COLORS[i].load(Ordering::Relaxed) as i32,
            Ordering::Relaxed,
        );
        // Save secondary hash (panel+0x208) for PT sub-starter restoration.
        SAVED_CSS_SECONDARY_HASH[i].store(
            core::ptr::read_volatile(panel.add(0x208) as *const u64),
            Ordering::Relaxed,
        );
        // Save CPU level (panel+0x211) for per-CPU level restoration.
        SAVED_CSS_CPU_LEVEL[i].store(
            core::ptr::read_volatile(panel.add(0x211) as *const u8) as u32,
            Ordering::Relaxed,
        );
    }
    SAVED_CSS_SLOT_COUNT.store(count, Ordering::Relaxed);
    costume_probe(&format!("save count={} costumes={:?} hashes={:#x?}", count,
        (0..4).map(|i| SAVED_CSS_COSTUME[i].load(Ordering::Relaxed)).collect::<Vec<_>>(),
        (0..4).map(|i| SAVED_CSS_HASH[i].load(Ordering::Relaxed)).collect::<Vec<_>>()));
    let shown = if TEAM_MODE.load(Ordering::Relaxed) { CSS_SHOWN_SLOTS.load(Ordering::Relaxed) } else { 0 };
    SAVED_CSS_SHOWN.store(shown, Ordering::Relaxed);
    debug_log(&format!("save_css_state: {} slots saved, {} shown", count, shown));
}

/// "No. of CPUs" for the training menu in team mode, from the CSS slots saved at
/// the training transition: the highest of P2..P4 whose panel is in use
/// (panel+0x1F8: 0 = human, 1 = CPU; 2/3 = disabled, i.e. "None"). P2 always
/// counts. Entries are positional, so P3 None with P4 in use still gives 3 and
/// P3 is then a clone of P2. Without saved CSS state, keeps the old default of 3.
pub fn team_mode_cpu_count() -> u32 {
    if crate::arena_probe::training_active() {return 3;}
    let saved = SAVED_CSS_SLOT_COUNT.load(Ordering::Relaxed).min(4);
    if saved < 2 {
        return 3;
    }
    let mut count = 1u32;
    for i in 2..saved {
        let panel_type = SAVED_CSS_IS_CPU[i].load(Ordering::Relaxed);
        if panel_type == 0 || panel_type == 1 {
            count = i as u32;
        }
    }
    count
}

/// Second BSS array stride (used by inline hook for pre-writing NpadId).
const BSS_CSS_SECOND_STRIDE: usize = 0x240;

/// One-shot restore of CSS panel states from saved data (LEGACY).
/// Kept for reference — the BSS-write approach in write_saved_state_to_bss
/// is preferred as it lets the game's own restoration loop handle everything.
///
/// For each entry with saved state:
///   - P1: always human, character preserved by vanilla — skip.
///   - P2: if saved as human, call set_panel_type(panel, 0).
///   - P3/P4: write character hash + costume to panel, then call
///     set_panel_type for the saved type (human=0 or CPU=1).
///
/// set_panel_type handles all internal bookkeeping: sub-objects, visual
/// refresh, tag/profile setup (human path), cursor creation, etc.
unsafe fn restore_css_panels_on_reentry() {
    use skyline::hooks::{getRegionAddress, Region};
    let text_base = getRegionAddress(Region::Text) as usize;

    let scene_addr = CSS_TRAINING_SCENE_PTR.load(Ordering::Relaxed);
    if scene_addr == 0 {
        return;
    }
    let scene = scene_addr as *mut u8;

    // Re-cache panel pointers from the (new) scene — panels are recreated
    // at new addresses on each CSS entry.
    cache_panel_ptrs(scene);

    let saved_count = SAVED_CSS_SLOT_COUNT.load(Ordering::Relaxed);

    // Read vector base pointers for make_panel_human args.
    let panel_vec_base = core::ptr::read_volatile(scene.add(0x250) as *const usize);
    let vec_a_base = core::ptr::read_volatile(scene.add(0x238) as *const usize);
    if panel_vec_base == 0 || vec_a_base == 0 {
        debug_log("css_restore: vector bases are null, aborting");
        return;
    }

    let make_panel_human: extern "C" fn(*mut u8, *mut u8, *mut u8, u32, u32) =
        core::mem::transmute(text_base + OFFSET_MAKE_PANEL_HUMAN);
    let set_panel_type: extern "C" fn(*mut u8, i32) =
        core::mem::transmute(text_base + OFFSET_SET_PANEL_TYPE);

    for i in 0..saved_count.min(4) {
        let panel = CSS_PANEL_PTRS[i].load(Ordering::Relaxed) as *mut u8;
        if panel.is_null() {
            continue;
        }

        let saved_is_cpu = SAVED_CSS_IS_CPU[i].load(Ordering::Relaxed);
        let saved_hash = SAVED_CSS_HASH[i].load(Ordering::Relaxed);
        let saved_costume = SAVED_CSS_COSTUME[i].load(Ordering::Relaxed) as u8;
        let current_type = core::ptr::read_volatile(panel.add(0x1F8) as *const i32);

        // P1 (entry 0): vanilla handles it correctly — always human, char preserved.
        if i == 0 {
            continue;
        }

        // Compute vector entry pointers for this index.
        let panel_vec_entry = (panel_vec_base + i * 0x10) as *mut u8;
        let vec_a_entry = (vec_a_base + i * 0x10) as *mut u8;

        // Ensure takeover-eligible byte is set for non-P1 panels so
        // controller join/state cycling works in team mode.
        core::ptr::write_volatile(panel.add(0x1C0) as *mut u8, 1);

        if saved_is_cpu == 0 {
            // Human entry: use make_panel_human for full join flow
            // (cursor, token, controller binding, set_panel_type internally).
            if current_type != 0 {
                // Write tag before — the human init path reads panel+0x394.
                let saved_tag = SAVED_CSS_TAG[i].load(Ordering::Relaxed);
                if saved_tag >= 0 {
                    core::ptr::write_volatile(panel.add(0x394) as *mut i32, saved_tag);
                }
                // Save current hash/costume — make_panel_human clears them
                // as part of its cursor cleanup sequence.
                let current_hash = core::ptr::read_volatile(panel.add(0x200) as *const u64);
                let current_costume = core::ptr::read_volatile(panel.add(0x210) as *const u8);
                debug_log(&format!(
                    "css_restore: entry={} → HUMAN via make_panel_human (was type={})",
                    i, current_type
                ));
                make_panel_human(scene, panel_vec_entry, vec_a_entry, 1, 0);
                // Restore character hash + costume after make_panel_human wiped them.
                let null_hash: u64 = 0xc1ffff0000000000;
                let restore_hash = if saved_hash != 0 && saved_hash != null_hash {
                    saved_hash
                } else {
                    current_hash
                };
                if restore_hash != 0 && restore_hash != null_hash {
                    core::ptr::write_volatile(panel.add(0x200) as *mut u64, restore_hash);
                    let restore_costume = if saved_hash != 0 && saved_hash != null_hash {
                        saved_costume
                    } else {
                        current_costume
                    };
                    core::ptr::write_volatile(panel.add(0x210) as *mut u8, restore_costume);
                }
            }
        } else {
            // CPU entry: write character hash + costume + CPU level, then activate as CPU.
            let null_hash: u64 = 0xc100000fd5f7fa78;
            if saved_hash != 0 && saved_hash != null_hash {
                core::ptr::write_volatile(panel.add(0x200) as *mut u64, saved_hash);
                core::ptr::write_volatile(panel.add(0x210) as *mut u8, saved_costume);
            }
            // Restore CPU level to panel+0x211.
            let saved_cpu_level = SAVED_CSS_CPU_LEVEL[i].load(Ordering::Relaxed) as u8;
            if saved_cpu_level > 0 {
                core::ptr::write_volatile(panel.add(0x211) as *mut u8, saved_cpu_level);
            }
            if current_type != 1 {
                debug_log(&format!(
                    "css_restore: entry={} hash={:#018x} costume={} cpu_lv={} → CPU",
                    i, saved_hash, saved_costume, saved_cpu_level
                ));
                set_panel_type(panel, 1);
            }
        }
    }

    debug_log(&format!("css_restore: done ({} entries processed)", saved_count.min(4)));
}

