use core::f64::consts::PI;

use smash::app::{self, lua_bind::*};
use smash::lib::lua_const::*;

use crate::common::consts::*;
use crate::common::*;
use crate::training::directional_influence::should_reverse_angle;
use training_mod_sync::*;

const NUM_ENTRIES: usize = 4;
fn eidx() -> usize {
    (CURRENT_CPU_ENTRY_ID.load(core::sync::atomic::Ordering::Relaxed) as usize).min(NUM_ENTRIES - 1)
}

static AIRDODGE_STICK_DIRECTION: [RwLock<Direction>; NUM_ENTRIES] = [
    RwLock::new(Direction::empty()), RwLock::new(Direction::empty()),
    RwLock::new(Direction::empty()), RwLock::new(Direction::empty()),
];

/// Arena practice (TAIGA-1-US-223): a new session starts every CPU with no direction picked.
pub fn arena_begin() {
    for d in &AIRDODGE_STICK_DIRECTION {
        assign(d, Direction::empty());
    }
}

pub unsafe fn mod_get_stick_x(
    module_accessor: &mut app::BattleObjectModuleAccessor,
) -> Option<f32> {
    get_angle(module_accessor).map(|a| a.cos() as f32)
}

pub unsafe fn mod_get_stick_y(
    module_accessor: &mut app::BattleObjectModuleAccessor,
) -> Option<f32> {
    get_angle(module_accessor).map(|a| a.sin() as f32)
}

unsafe fn get_angle(module_accessor: &mut app::BattleObjectModuleAccessor) -> Option<f64> {
    if !is_operation_cpu(module_accessor) {
        return None;
    }

    // Currently used for air dodge//Drift only
    if !is_correct_status(module_accessor) {
        return None;
    }

    assign(
        &AIRDODGE_STICK_DIRECTION[eidx()],
        current_profile_with(|p| p.air_dodge_dir).get_random(),
    );
    let direction = read(&AIRDODGE_STICK_DIRECTION[eidx()]);
    direction.into_angle().map(|angle| {
        // In/Out follow the launch (LEFT/RIGHT are never mirrored)
        if should_reverse_angle(module_accessor, direction) {
            PI - angle
        } else {
            angle
        }
    })
}

fn is_correct_status(module_accessor: &mut app::BattleObjectModuleAccessor) -> bool {
    is_airborne(module_accessor) && is_in_hitstun(module_accessor)
}
