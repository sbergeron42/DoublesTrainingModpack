use core::f64::consts::PI;
use core::sync::atomic::{AtomicBool, AtomicU32, Ordering};

use smash::app::{self, lua_bind::*};
use smash::Vector2f;

use crate::common::consts::*;
use crate::common::*;
use crate::training::directional_influence;
use training_mod_sync::*;

const NUM_ENTRIES: usize = 4;
fn eidx() -> usize {
    (CURRENT_CPU_ENTRY_ID.load(Ordering::Relaxed) as usize).min(NUM_ENTRIES - 1)
}

static COUNTER: [AtomicU32; NUM_ENTRIES] = [
    AtomicU32::new(0), AtomicU32::new(0),
    AtomicU32::new(0), AtomicU32::new(0),
];
static DIRECTION: [RwLock<Direction>; NUM_ENTRIES] = [
    RwLock::new(Direction::NEUTRAL), RwLock::new(Direction::NEUTRAL),
    RwLock::new(Direction::NEUTRAL), RwLock::new(Direction::NEUTRAL),
];

pub fn roll_direction() {
    if crate::training::arena::active() {
        // Arena practice (TAIGA-1-US-185): a save state load or reset rolls every CPU's SDI Direction again, at its next
        // hitlag, from the shared random stream (`arena_sdi`); never here, on whichever thread runs the load.
        for due in &ROLL_DUE {
            due.store(true, Ordering::Relaxed);
        }
        return;
    }
    let ei = eidx();
    COUNTER[ei].store(0, Ordering::Relaxed);
    assign(&DIRECTION[ei], current_profile_with(|p| p.sdi_state).get_random());
}

unsafe fn get_sdi_direction(module_accessor: &mut app::BattleObjectModuleAccessor) -> Option<f64> {
    let direction = read(&DIRECTION[eidx()]);
    direction.into_angle().map(|angle| {
        if directional_influence::should_reverse_angle(module_accessor, direction) {
            PI - angle
        } else {
            angle
        }
    })
}

/// Arena practice: each CPU's SDI Direction is to be rolled again at its next hitlag (a new session, a load, a reset).
static ROLL_DUE: [AtomicBool; NUM_ENTRIES] = [
    AtomicBool::new(true), AtomicBool::new(true),
    AtomicBool::new(true), AtomicBool::new(true),
];
/// Arena practice: the SDI Direction setting each CPU's direction was rolled from; a change rolls it again.
static ROLLED_FROM: [RwLock<Direction>; NUM_ENTRIES] = [
    RwLock::new(Direction::empty()), RwLock::new(Direction::empty()),
    RwLock::new(Direction::empty()), RwLock::new(Direction::empty()),
];

/// A new Arena session, on both consoles: counters from zero, and every CPU's direction rolled at its first hitlag.
pub fn arena_begin() {
    for i in 0..NUM_ENTRIES {
        COUNTER[i].store(0, Ordering::Relaxed);
        assign(&DIRECTION[i], Direction::NEUTRAL);
        assign(&ROLLED_FROM[i], Direction::empty());
        ROLL_DUE[i].store(true, Ordering::Relaxed);
    }
}

/// Arena practice (TAIGA-1-US-185): SDI Direction and SDI Strength for P3 and P4, as offline, from the shared session's
/// profile. Offline rolls the direction on a reset or load; here the roll is made at the CPU's next hitlag from the shared
/// random stream (`arena_menu::arena_cpu`), after a new session, a load or reset, or a change of the row, so both
/// consoles hold the same direction. None for a fighter this doesn't run for (the game's own result then). Op 221 logs
/// each SDI input given.
unsafe fn arena_sdi(module_accessor: &mut app::BattleObjectModuleAccessor, sdi_direction: *mut Vector2f) -> Option<u64> {
    let (entry, profile) = crate::training::arena_menu::arena_cpu(module_accessor)?;
    let ei = entry as usize;
    let rolled = ROLL_DUE[ei].swap(false, Ordering::Relaxed) || read(&ROLLED_FROM[ei]) != profile.sdi_state;
    if rolled {
        COUNTER[ei].store(0, Ordering::Relaxed);
        assign(&ROLLED_FROM[ei], profile.sdi_state);
        crate::training::arena_menu::ensure_rng(entry);
        assign(&DIRECTION[ei], profile.sdi_state.get_random());
    }
    let repeat = profile.sdi_strength.into_u32();
    let counter_val = (COUNTER[ei].load(Ordering::Relaxed) + 1) % repeat;
    COUNTER[ei].store(counter_val, Ordering::Relaxed);
    if counter_val != repeat - 1 {
        return Some(0);
    }
    let direction = read(&DIRECTION[ei]);
    let Some(angle) = direction.into_angle().map(|angle| {
        if directional_influence::should_reverse_angle(module_accessor, direction) { PI - angle } else { angle }
    }) else {
        return Some(0);
    };
    let (x, y) = (angle.cos() as f32, angle.sin() as f32);
    (*sdi_direction).x = x;
    (*sdi_direction).y = y;
    crate::arena_probe::record(221, entry as u32, [directional_influence::dir_bits(direction), rolled as u64, repeat as u64,
        x.to_bits() as u64, y.to_bits() as u64, crate::arena_probe::sim() as u64, StatusModule::status_kind(module_accessor) as u64, 0]);
    Some(1)
}

#[skyline::hook(replace = FighterControlModuleImpl::check_hit_stop_delay_command)]
pub unsafe fn dtm_check_hit_stop_delay_command(
    module_accessor: &mut app::BattleObjectModuleAccessor,
    sdi_direction: *mut Vector2f,
) -> u64 {
    // Function returns 1 if there is an SDI input, 0 is there is not

    if !is_training_mode() {
        if crate::training::arena::active() {
            if let Some(r) = arena_sdi(module_accessor, sdi_direction) {
                return r;
            }
        }
        return original!()(module_accessor, sdi_direction);
    }
    if !is_operation_cpu(module_accessor) {
        return original!()(module_accessor, sdi_direction);
    }
    crate::training::set_current_entry_id(module_accessor);
    let repeat = current_profile_with(|p| p.sdi_strength).into_u32();
    let ei = eidx();
    let counter_val = (COUNTER[ei].load(Ordering::Relaxed) + 1) % repeat;
    COUNTER[ei].store(counter_val, Ordering::Relaxed);
    if counter_val == repeat - 1 {
        if let Some(angle) = get_sdi_direction(module_accessor) {
            // If there is a non-neutral direction picked,
            // modify the SDI angle Vector2f as a side-effect
            // and return 1 so the CPU knows that an SDI input occurred
            (*sdi_direction).x = angle.cos() as f32;
            (*sdi_direction).y = angle.sin() as f32;
            return 1;
        }
    }
    0
}
