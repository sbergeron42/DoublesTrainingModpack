//! Arena practice (TAIGA-1-US-223): the CPU rows #83 left offline only, ported to the Arena path. The rows' own code is
//! offline's; this module holds what only Arena needs: clearing their state when a session begins, and the probe ops a
//! hardware run compares between the two consoles.
//! - op 222, from the command path (`arena_menu::commands`), when a CPU's row signature changes: status (row statuses
//!   only), Throw Options' command (category 2) while grabbing, fast fall reserved, dodge staling off.
//! - op 223, from the CPU hooks (`arena_menu::arena_enter`), when an override changes: which hook, the value.
use core::sync::atomic::{AtomicU64, Ordering};
use smash::app::{lua_bind::*, BattleObjectModuleAccessor};
use smash::lib::lua_const::*;

/// The statuses these rows choose or cause: techs and mistech getups, slips, grabs and throws, air dodge, jump squat
/// (full hop), squat (crouch), shield (tilt).
fn row_status(status: i32) -> bool {
    [
        *FIGHTER_STATUS_KIND_PASSIVE, *FIGHTER_STATUS_KIND_PASSIVE_FB, *FIGHTER_STATUS_KIND_PASSIVE_WALL,
        *FIGHTER_STATUS_KIND_PASSIVE_CEIL, *FIGHTER_STATUS_KIND_DOWN, *FIGHTER_STATUS_KIND_DOWN_STAND,
        *FIGHTER_STATUS_KIND_DOWN_STAND_FB, *FIGHTER_STATUS_KIND_DOWN_STAND_ATTACK, *FIGHTER_STATUS_KIND_SLIP_STAND,
        *FIGHTER_STATUS_KIND_SLIP_STAND_ATTACK, *FIGHTER_STATUS_KIND_SLIP_STAND_F, *FIGHTER_STATUS_KIND_SLIP_STAND_B,
        *FIGHTER_STATUS_KIND_CATCH_WAIT, *FIGHTER_STATUS_KIND_CATCH_ATTACK, *FIGHTER_STATUS_KIND_THROW,
        *FIGHTER_STATUS_KIND_ESCAPE_AIR, *FIGHTER_STATUS_KIND_JUMP_SQUAT, *FIGHTER_STATUS_KIND_SQUAT_WAIT,
        *FIGHTER_STATUS_KIND_GUARD, *FIGHTER_STATUS_KIND_CAPTURE_PULLED, *FIGHTER_STATUS_KIND_CAPTURE_WAIT,
    ]
    .contains(&status)
}

static SIGNATURE: [AtomicU64; 2] = [AtomicU64::new(u64::MAX), AtomicU64::new(u64::MAX)];
/// Per CPU and hook (0 air dodge x, 1 air dodge/crouch y, 2 shield tilt x, 3 shield tilt y, 4 attack angle, 5 full hop,
/// 6 tech motion): the last override logged, u64::MAX for none.
static OVERRIDE: [[AtomicU64; 8]; 2] = [
    [AtomicU64::new(u64::MAX), AtomicU64::new(u64::MAX), AtomicU64::new(u64::MAX), AtomicU64::new(u64::MAX),
     AtomicU64::new(u64::MAX), AtomicU64::new(u64::MAX), AtomicU64::new(u64::MAX), AtomicU64::new(u64::MAX)],
    [AtomicU64::new(u64::MAX), AtomicU64::new(u64::MAX), AtomicU64::new(u64::MAX), AtomicU64::new(u64::MAX),
     AtomicU64::new(u64::MAX), AtomicU64::new(u64::MAX), AtomicU64::new(u64::MAX), AtomicU64::new(u64::MAX)],
];

/// A new Arena session: no state of these rows left from offline or the last match.
pub fn begin() {
    super::throw::arena_begin();
    super::fast_fall::arena_begin();
    super::clatter::arena_begin();
    super::tech::arena_begin();
    super::shield_tilt::arena_begin();
    super::air_dodge_direction::arena_begin();
    for s in &SIGNATURE {
        s.store(u64::MAX, Ordering::Relaxed);
    }
    for o in OVERRIDE.iter().flatten() {
        o.store(u64::MAX, Ordering::Relaxed);
    }
}

/// op 222 when this CPU's row signature changes (after the command path ran its rows this frame).
pub unsafe fn audit(b: &mut BattleObjectModuleAccessor, entry: i32, sim: u32, flag: i32) {
    let i = (entry - 2) as usize;
    if i > 1 {
        return;
    }
    let status = StatusModule::status_kind(b);
    let grabbing = [*FIGHTER_STATUS_KIND_CATCH_WAIT, *FIGHTER_STATUS_KIND_CATCH_PULL, *FIGHTER_STATUS_KIND_CATCH_ATTACK]
        .contains(&status);
    let shown = if row_status(status) { status } else { 0 };
    let cmd = if grabbing { flag } else { 0 };
    let dive = WorkModule::is_flag(b, *FIGHTER_STATUS_WORK_ID_FLAG_RESERVE_DIVE) as u64;
    let unstaled = WorkModule::is_flag(b, *FIGHTER_INSTANCE_WORK_ID_FLAG_DISABLE_ESCAPE_PENALTY) as u64;
    let sig = ((shown as u32 as u64) << 32) ^ ((cmd as u32 as u64) << 2) ^ (dive << 1) ^ unstaled;
    if SIGNATURE[i].swap(sig, Ordering::Relaxed) != sig {
        crate::arena_probe::record(222, entry as u32, [sim as u64, shown as u32 as u64, cmd as u32 as u64, dive, unstaled,
            status as u32 as u64, MotionModule::motion_kind(b), 0]);
    }
}

/// op 223 when a CPU hook's override changes (`hook` as in OVERRIDE; the value's bits, u64::MAX for none).
pub fn override_value(entry: i32, hook: usize, value: Option<u64>) {
    let i = (entry - 2) as usize;
    if i > 1 || hook > 7 {
        return;
    }
    let v = value.unwrap_or(u64::MAX);
    if OVERRIDE[i][hook].swap(v, Ordering::Relaxed) != v {
        crate::arena_probe::record(223, entry as u32, [crate::arena_probe::sim() as u64, hook as u64, v, 0, 0, 0, 0, 0]);
    }
}
