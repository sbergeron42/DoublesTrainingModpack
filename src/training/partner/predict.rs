//! Predicts each launched fighter's flight once its launch is final, from what the game holds then (step 4 of SSBU
//! Reversing Agent docs/DOUBLES_PRACTICE_PARTNER.md). The simulation is `training_mod_partner::predict`; this reads
//! the game for it and checks predicted moves against the stage. For now the prediction only goes into the drill log
//! (a `P` line), to compare with where the fighter really went.
//!
//! A launch is final on the second frame out of hitlag with a launch speed: DI turns it on the first (13.0.5 hardware).

use core::sync::atomic::{AtomicBool, AtomicU32, Ordering::Relaxed};

use smash::app::{self, lua_bind::*, BattleObjectModuleAccessor};
use smash::hash40;
use smash::lib::lua_const::*;
use smash::phx::Hash40;
use training_mod_partner::knockback::{launch_motion_frames, launch_motion_rate};
use training_mod_partner::predict::{predict, Contact, JostleParts, Launch, Point};

use crate::training::frame_counter;
use crate::training::partner::rep;
use crate::training::partner::vector::GameVector;

const NUM_ENTRIES: usize = 4;
/// Longest flight predicted. An up throw at high percent on the Training stage landed on frame 180, the limit before.
const MAX_FRAMES: usize = 300;
// The gravity energy's acceleration, cap and easing, as found in its object on 13.0.5 (docs/PARTNER_PREDICT.md).
const GRAVITY_ACCEL: usize = 0x38;
const GRAVITY_CAP: usize = 0x3c;
const GRAVITY_EASE: usize = 0x40;
// The jostle energy's two parts on 13.0.5 (Switch 1, 2026-11-15, its object's words): the normal speed (x, y) and its brake, the
// pushed speed and its brake.
const JOSTLE_NORMAL: usize = 0x40;
const JOSTLE_NORMAL_BRAKE: usize = 0x50;
const JOSTLE_PUSHED: usize = 0x60;
const JOSTLE_PUSHED_BRAKE: usize = 0x70;

/// The jostle energy's parts now, if they add up to its speed. A spent part keeps what it last held, so the parts that make up
/// the speed are found by their sums. None if no combination does (then the flight falls back to the fitted rule).
unsafe fn jostle_parts(jostle: *const u8, total_x: f32, total_y: f32) -> Option<JostleParts> {
    if jostle.is_null() {
        return None;
    }
    let (nx, ny, nb) = (read_f32(jostle, JOSTLE_NORMAL), read_f32(jostle, JOSTLE_NORMAL + 4), read_f32(jostle, JOSTLE_NORMAL_BRAKE));
    let (px, py, pb) = (read_f32(jostle, JOSTLE_PUSHED), read_f32(jostle, JOSTLE_PUSHED + 4), read_f32(jostle, JOSTLE_PUSHED_BRAKE));
    if !(0.0..1.0).contains(&nb) || !(0.0..1.0).contains(&pb) {
        return None;
    }
    let near = |x: f32, y: f32| (x - total_x).abs() < 1e-3 && (y - total_y).abs() < 1e-3;
    let (normal_on, pushed_on) = if near(nx + px, ny + py) {
        (true, true)
    } else if near(nx, ny) {
        (true, false)
    } else if near(px, py) {
        (false, true)
    } else if near(0.0, 0.0) {
        (false, false)
    } else {
        return None;
    };
    let on = |on: bool, v: f32| if on { v } else { 0.0 };
    Some(JostleParts {
        normal_x: on(normal_on, nx),
        normal_y: on(normal_on, ny),
        normal_brake: nb,
        pushed_x: on(pushed_on, px),
        pushed_y: on(pushed_on, py),
        pushed_brake: pb,
    })
}

/// The jostle energy's parts as its object holds them, whatever its speed reads: during the hitlag it reads 0 while the parts it
/// will move the target with from the first frame out of it are already there (the two-calculation return, TAIGA-1-US-21; with them
/// the flight predicted in the hitlag matched the launch-final one to 0.0026 over 138 logged reps). None if its brakes aren't brakes.
pub unsafe fn held_jostle(boma: &mut BattleObjectModuleAccessor) -> Option<JostleParts> {
    let jostle = KineticModule::get_energy(boma, *FIGHTER_KINETIC_ENERGY_ID_JOSTLE) as *const u8;
    if jostle.is_null() {
        return None;
    }
    let (nb, pb) = (read_f32(jostle, JOSTLE_NORMAL_BRAKE), read_f32(jostle, JOSTLE_PUSHED_BRAKE));
    if !(0.0..1.0).contains(&nb) || !(0.0..1.0).contains(&pb) {
        return None;
    }
    Some(JostleParts {
        normal_x: read_f32(jostle, JOSTLE_NORMAL),
        normal_y: read_f32(jostle, JOSTLE_NORMAL + 4),
        normal_brake: nb,
        pushed_x: read_f32(jostle, JOSTLE_PUSHED),
        pushed_y: read_f32(jostle, JOSTLE_PUSHED + 4),
        pushed_brake: pb,
    })
}

static LAST_FRAME: [AtomicU32; NUM_ENTRIES] = [AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0)];
static WAS_LAUNCHED: [AtomicBool; NUM_ENTRIES] =
    [AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false)];
static PREDICTED: [AtomicBool; NUM_ENTRIES] =
    [AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false)];

unsafe fn read_f32(base: *const u8, offset: usize) -> f32 {
    core::ptr::read_volatile(base.add(offset) as *const f32)
}

extern "C" {
    // In the game (13.0.5 at 0x7102089250) but not in skyline-smash. It returns an integer: the game's own
    // `FighterStopModuleImpl::get_damage_stop_frame` returns either a work int or this call's result.
    #[link_name = "\u{1}_ZN3app8lua_bind40StopModule__get_hit_stop_real_frame_implEPNS_26BattleObjectModuleAccessorE"]
    fn get_hit_stop_real_frame(module_accessor: *mut BattleObjectModuleAccessor) -> u64;
}

/// The hitlag (hit stop) frames the game holds for this fighter now.
pub unsafe fn hitlag_left(boma: &mut BattleObjectModuleAccessor) -> u32 {
    get_hit_stop_real_frame(boma) as u32
}

/// What the game holds for this fighter's launch now.
pub unsafe fn read_launch(boma: &mut BattleObjectModuleAccessor) -> Launch {
    let damage = KineticModule::get_energy(boma, *FIGHTER_KINETIC_ENERGY_ID_DAMAGE) as *mut app::KineticEnergy;
    let gravity = KineticModule::get_energy(boma, *FIGHTER_KINETIC_ENERGY_ID_GRAVITY) as *mut app::KineticEnergy;
    let raw = gravity as *const u8;
    let jostle = KineticModule::get_energy(boma, *FIGHTER_KINETIC_ENERGY_ID_JOSTLE) as *mut app::KineticEnergy;
    let (jostle_x, jostle_y) = (KineticEnergy::get_speed_x(jostle), KineticEnergy::get_speed_y(jostle));
    Launch {
        x: PostureModule::pos_x(boma),
        y: PostureModule::pos_y(boma),
        launch_x: KineticEnergy::get_speed_x(damage),
        launch_y: KineticEnergy::get_speed_y(damage),
        fall: KineticEnergy::get_speed_y(gravity),
        gravity: -read_f32(raw, GRAVITY_ACCEL),
        fall_cap: read_f32(raw, GRAVITY_CAP),
        ease: read_f32(raw, GRAVITY_EASE),
        gravity_after: WorkModule::get_param_float(boma, hash40("air_accel_y"), 0),
        fall_cap_after: WorkModule::get_param_float(boma, hash40("air_speed_y_stable"), 0),
        speed_up: WorkModule::get_float(boma, *FIGHTER_INSTANCE_WORK_ID_FLOAT_DAMAGE_SPEED_UP_MAG),
        speed_up_max: WorkModule::get_float(boma, *FIGHTER_INSTANCE_WORK_ID_FLOAT_DAMAGE_SPEED_UP_MAX_MAG),
        hitstun: WorkModule::get_float(boma, *FIGHTER_INSTANCE_WORK_ID_FLOAT_DAMAGE_REACTION_FRAME_LAST),
        hitstun_left: WorkModule::get_float(boma, *FIGHTER_INSTANCE_WORK_ID_FLOAT_DAMAGE_REACTION_FRAME),
        jostle_x,
        jostle_y,
        jostle_parts: jostle_parts(jostle as *const u8, jostle_x, jostle_y),
    }
}

/// The animation a target in hitlag will play from the hitlag's end, and how (TAIGA-1-US-21). Its hurtboxes on the flight come from
/// this animation, not the one it holds through the hitlag (a grounded `damage_n_3` or the like, then `wall_damage` in the air).
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct LaunchMotion {
    pub motion: u64,
    /// The animation's frame on the hitlag's last frame, when the game switches to it.
    pub start: f32,
    pub rate: f32,
    /// The facing it flies with.
    pub lr: f32,
}

/// `FIGHTER_STATUS_DAMAGE_WORK_INT_MOTION_KIND` holds it as a 64-bit work value (the const-table slot read from a running 13.0.5).
const DAMAGE_MOTION_KIND: i32 = 0x1100000F;
/// The status float `leave_stop` turns the target to when it isn't 0 (`lr x it < 0` is what picks `wall_damage`).
const DAMAGE_LR: i32 = 0x1000006;
/// The flag `leave_stop` passes to `calc_damage_motion_rate` for another, fixed rate (skyline-smash names 0x20000087 TO_PIERCE).
const DAMAGE_RATE_FIXED: i32 = 0x20000087;
/// With it, a `damage_fly_roll` choice plays as `damage_fly_n` (skyline-smash names 0x2000009B FINISH_CAMERA_TARGET).
const DAMAGE_ROLL_AS_N: i32 = 0x2000009B;

/// In a launched target's hitlag: the animation the game switches it to on the hitlag's last frame, as 13.0.5 lua2cpp_common's
/// `FighterStatusUniqProcessDamage_leave_stop` does it. The animation was chosen when the hit landed
/// (`sub_ftStatusUniqProcessDamageFly_getMotionKind`: `damage_fly_top` in a launch-angle range, `wall_damage` when the target faces
/// against the launch, else `damage_fly_lw`/`_n`/`_hi` by the hit's height) and kept as a work value. It starts on
/// `common.wall_damage_start_frame` (one less for an animation that starts on frame 1) for `wall_damage`, else on 0; its rate is
/// `knockback::launch_motion_rate`. It keeps the facing for `wall_damage` and otherwise turns to the stored one. None: no stored
/// animation (it keeps the one it holds), a status this doesn't cover (only the air damage statuses take this rate: `DAMAGE_AIR`,
/// `DAMAGE_FLY`, `DAMAGE_FLY_METEOR`), or the fixed-rate flag. Checked on logs: start 3.0 on all 1,477 logged `wall_damage` launches,
/// the rate on every distinct hitstun and speed-up case (`training_mod_partner::knockback` tests).
pub unsafe fn launch_motion(boma: &mut BattleObjectModuleAccessor, on_hit: &Launch) -> Option<LaunchMotion> {
    let status = StatusModule::status_kind(boma);
    if ![*FIGHTER_STATUS_KIND_DAMAGE_AIR, *FIGHTER_STATUS_KIND_DAMAGE_FLY, *FIGHTER_STATUS_KIND_DAMAGE_FLY_METEOR].contains(&status) {
        return None;
    }
    let mut motion = WorkModule::get_int64(boma, DAMAGE_MOTION_KIND);
    if motion == 0 || motion == hash40("invalid") || WorkModule::is_flag(boma, DAMAGE_RATE_FIXED) {
        return None;
    }
    if motion == hash40("damage_fly_roll") && WorkModule::is_flag(boma, DAMAGE_ROLL_AS_N) {
        motion = hash40("damage_fly_n");
    }
    let hash = Hash40::new_raw(motion);
    let wall = motion == hash40("wall_damage");
    let mut start = 0.0;
    if wall {
        start = WorkModule::get_param_float(boma, hash40("common"), hash40("wall_damage_start_frame"));
        if MotionModule::is_flag_start_1_frame_from_motion_kind(boma, hash) {
            start -= 1.0;
        }
    }
    let cancel = FighterMotionModuleImpl::get_cancel_frame(boma, hash, true);
    let length = if 0.0 < cancel { cancel } else { MotionModule::end_frame_from_hash(boma, hash) };
    let speed_up = WorkModule::is_flag(boma, *FIGHTER_INSTANCE_WORK_ID_FLAG_DAMAGE_SPEED_UP);
    let frames = launch_motion_frames(on_hit.hitstun_left, on_hit.hitstun, on_hit.speed_up_max, speed_up);
    let rate = launch_motion_rate(length, frames, start, WorkModule::get_param_float(boma, hash40("common"), hash40("damage_motion_rate")));
    let stored = WorkModule::get_float(boma, DAMAGE_LR);
    let lr = if !wall && stored != 0.0 { stored.signum() } else { PostureModule::lr(boma) };
    Some(LaunchMotion { motion, start, rate, lr })
}

/// Whether moving between two points meets the stage: the game's own ground ray, floor if the surface faces up. Its vectors are
/// the game's 16 bytes: it writes all 16 of the normal (see `vector`).
pub unsafe fn ground(boma: &mut BattleObjectModuleAccessor, from: Point, to: Point) -> Option<Contact> {
    let start = GameVector::xy(from.x, from.y);
    let along = GameVector::xy(to.x - from.x, to.y - from.y);
    let mut normal = GameVector::default();
    if GroundModule::ray_check_hit_normal(boma, start.as_2f(), along.as_2f(), normal.as_2f_mut(), true) == 0 {
        return None;
    }
    Some(if normal.y > 0.5 { Contact::Floor } else { Contact::Wall })
}

/// From the fighter hook. Predicts once per launch, while the drill log is on.
pub unsafe fn on_fighter_hook(boma: &mut BattleObjectModuleAccessor) {
    if !rep::logging() || app::utility::get_kind(boma) == *FIGHTER_KIND_NANA {
        return;
    }
    let entry = WorkModule::get_int(boma, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    if !(0..NUM_ENTRIES as i32).contains(&entry) {
        return;
    }
    let e = entry as usize;
    // The hook repeats when a status changes: the first call each frame counts.
    let frame = frame_counter::ingame_frames();
    if LAST_FRAME[e].swap(frame, Relaxed) == frame {
        return;
    }
    let damage = KineticModule::get_energy(boma, *FIGHTER_KINETIC_ENERGY_ID_DAMAGE) as *mut app::KineticEnergy;
    let moving = KineticEnergy::get_speed_x(damage) != 0.0 || KineticEnergy::get_speed_y(damage) != 0.0;
    let stopped = StopModule::is_stop(boma);
    let launched = moving && !stopped;
    if !launched {
        PREDICTED[e].store(false, Relaxed);
    }
    if launched && WAS_LAUNCHED[e].load(Relaxed) && !PREDICTED[e].swap(true, Relaxed) {
        let launch = read_launch(boma);
        let flight = predict(&launch, MAX_FRAMES, |from, to| ground(boma, from, to));
        let mut text = format!(
            "P f={} e={} x={:.4} y={:.4} lx={:.4} ly={:.4} fall={:.4} g={:.5} cap={:.4} ease={:.4} ga={:.5} ca={:.4} su={:.5} sumax={:.5} hs={:.3} left={:.3} jx={:.4} jy={:.4}",
            frame,
            entry,
            launch.x,
            launch.y,
            launch.launch_x,
            launch.launch_y,
            launch.fall,
            launch.gravity,
            launch.fall_cap,
            launch.ease,
            launch.gravity_after,
            launch.fall_cap_after,
            launch.speed_up,
            launch.speed_up_max,
            launch.hitstun,
            launch.hitstun_left,
            launch.jostle_x,
            launch.jostle_y,
        );
        if let Some(p) = &launch.jostle_parts {
            text.push_str(&format!(" jn={:.4},{:.4} jnb={:.4} jp={:.4},{:.4} jpb={:.4}", p.normal_x, p.normal_y, p.normal_brake, p.pushed_x,
                                   p.pushed_y, p.pushed_brake));
        }
        match flight.contact {
            Some((n, Contact::Floor)) => text.push_str(&format!(" contact={} kind=floor", n)),
            Some((n, Contact::Wall)) => text.push_str(&format!(" contact={} kind=wall", n)),
            None => text.push_str(" contact=-1 kind=none"),
        }
        text.push_str(" pts=");
        for (i, f) in flight.frames.iter().enumerate() {
            if i > 0 {
                text.push(';');
            }
            text.push_str(&format!("{:.3},{:.3}", f.x, f.y));
        }
        rep::note(text);
    }
    WAS_LAUNCHED[e].store(launched, Relaxed);
}
