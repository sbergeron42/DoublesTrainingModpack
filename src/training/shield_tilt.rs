use smash::app::{self};

use crate::common::consts::*;
use crate::common::*;
use core::sync::atomic::{AtomicBool, Ordering};
use training_mod_sync::*;

static SHIELD_STICK_DIRECTION: RwLock<Direction> = RwLock::new(Direction::OUT);

/// Arena practice (TAIGA-1-US-223): each CPU's own direction (offline has one for all), rolled at its next shield-stick
/// read after a new session, a save state load or reset, or a change of the row, from the shared random stream.
const NUM_ENTRIES: usize = 4;
static ARENA_DIRECTION: [RwLock<Direction>; NUM_ENTRIES] = [
    RwLock::new(Direction::empty()), RwLock::new(Direction::empty()),
    RwLock::new(Direction::empty()), RwLock::new(Direction::empty()),
];
static ARENA_DUE: [AtomicBool; NUM_ENTRIES] = [
    AtomicBool::new(true), AtomicBool::new(true), AtomicBool::new(true), AtomicBool::new(true),
];
static ARENA_ROLLED_FROM: [RwLock<Direction>; NUM_ENTRIES] = [
    RwLock::new(Direction::empty()), RwLock::new(Direction::empty()),
    RwLock::new(Direction::empty()), RwLock::new(Direction::empty()),
];

pub fn arena_begin() {
    for ei in 0..NUM_ENTRIES {
        assign(&ARENA_DIRECTION[ei], Direction::empty());
        assign(&ARENA_ROLLED_FROM[ei], Direction::empty());
        ARENA_DUE[ei].store(true, Ordering::Relaxed);
    }
}

pub fn roll_direction() {
    if crate::training::arena::active() {
        // Never here, on whichever thread runs the load: at each CPU's next read (`get_angle`).
        for due in &ARENA_DUE {
            due.store(true, Ordering::Relaxed);
        }
        return;
    }
    assign(
        &SHIELD_STICK_DIRECTION,
        current_profile_with(|p| p.shield_tilt).get_random(),
    );
}

pub fn mod_get_stick_x(module_accessor: &mut app::BattleObjectModuleAccessor) -> Option<f32> {
    get_angle(module_accessor).map(|a| a.cos() as f32)
}

pub fn mod_get_stick_y(module_accessor: &mut app::BattleObjectModuleAccessor) -> Option<f32> {
    get_angle(module_accessor).map(|a| a.sin() as f32)
}

fn get_angle(module_accessor: &mut app::BattleObjectModuleAccessor) -> Option<f64> {
    if !is_operation_cpu(module_accessor) {
        return None;
    }
    if crate::training::arena::active() {
        // The caller (`arena_menu::arena_enter`) made this CPU current and seeded this thread.
        let ei = (CURRENT_CPU_ENTRY_ID.load(Ordering::Relaxed) as usize).min(NUM_ENTRIES - 1);
        let setting = current_profile_with(|p| p.shield_tilt);
        if ARENA_DUE[ei].swap(false, Ordering::Relaxed) || read(&ARENA_ROLLED_FROM[ei]) != setting {
            assign(&ARENA_ROLLED_FROM[ei], setting);
            assign(&ARENA_DIRECTION[ei], setting.get_random());
        }
        return read(&ARENA_DIRECTION[ei]).into_angle();
    }
    let stick_direction = read(&SHIELD_STICK_DIRECTION);
    stick_direction.into_angle()
}
