//! A launch from the game's files, before it happens: the knockback a hitbox gives, the launch speed and angle, hitstun, the
//! gravity the target falls with, the launch speed-up, and DI. Every value comes from the files (`knockback_data`, generated
//! from `battle_object.prc`, `common.prc` and `fighter_param.prc`), with the hit's own values from the attacker's script
//! (`ATTACK` / `ATTACK_ABS`). Checked against 1,778 launches logged on Switch 1, 13.0.5 (SSBU Reversing Agent
//! docs/PARTNER_KNOCKBACK.md, `tests/test_knockback.rs`): Zelda's forward tilt, throws and aerials on Mario, Fox, Bowser and
//! Kirby, exact to 0.0002 a frame, with DI and hitstun exact.
//!
//! Written in code rather than files (marked CODE): the knockback formula's 10, 20, 200 and 100, staling's 0.3, and DI's
//! 25-degree band around straight up and down where the stick doesn't lengthen a launch.
//!
//! Not covered: a weak hit on a fighter already launched (the game keeps the old hitstun and turns the old launch toward the
//! new one; `damage_speed_composition_*` in common.prc), the ground's 0-degree rule (`damage_angle_ground_zero_speed_mul`),
//! the 1-on-1 multiplier, and the speed-up's angle scaling (`damage_fly_speed_up_angle_rate` is 100, so it changes nothing).

pub use crate::knockback_data::{Common, Target, COMMON, TARGETS};
use crate::predict::{JostleParts, Launch};

/// A fighter's values by the name in its `fighter_kind` (`mario`, `koopa` for Bowser).
pub fn target(name: &str) -> Option<Target> {
    TARGETS.iter().find(|(n, _)| *n == name).map(|(_, t)| *t)
}

/// Which way along x a hitbox launches (`ATTACK_LR_CHECK_*`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Lr {
    /// The attacker's facing.
    Forward,
    /// The other way.
    Back,
    /// Away from the attacker.
    Position,
}

/// A hitbox's knockback values, as its script gives them.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct HitBox {
    pub damage: f32,
    /// Degrees; 361 is the knockback-dependent angle.
    pub angle: u32,
    pub kbg: f32,
    /// Set knockback: knockback that doesn't grow with percent, 0 for none.
    pub fkb: f32,
    pub bkb: f32,
    pub lr: Lr,
}

impl HitBox {
    /// -1 or 1: which way along x the launch goes.
    pub fn direction(&self, attacker_lr: f32, target_dx: f32) -> f32 {
        match self.lr {
            Lr::Back => -attacker_lr,
            Lr::Position if target_dx != 0.0 => target_dx.signum(),
            _ => attacker_lr,
        }
    }
}

/// The game state a hit needs.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct HitState {
    /// The target's percent once the hit's damage is in.
    pub percent_after: f32,
    /// The hit's staling: 1.05 for a fresh move, less as it stales. A short hop's aerial deals `mini_jump_attack_mul` of its damage
    /// on top, but that doesn't change knockback beyond the percent it adds.
    pub stale: f32,
    pub attacker_percent: f32,
    /// The target was on the ground when hit (for the 361 angle).
    pub grounded: bool,
}

/// Rage: the attacker's knockback multiplier from its own percent.
pub fn rage(attacker_percent: f32) -> f32 {
    let (lo, hi) = (COMMON.damage_reaction_mul_min_damage, COMMON.damage_reaction_mul_max_damage);
    let t = ((attacker_percent - lo) / (hi - lo)).clamp(0.0, 1.0);
    1.0 + t * (COMMON.damage_reaction_mul_max - 1.0)
}

/// Knockback units.
pub fn knockback(b: &HitBox, s: &HitState, t: &Target) -> f32 {
    let w = 200.0 / (t.weight + 100.0); // CODE
    let inner = if b.fkb > 0.0 {
        (1.0 + b.fkb / 2.0) * w * COMMON.reaction_damage_mul + COMMON.reaction_damage_add // CODE: /2
    } else {
        let p = s.percent_after;
        (p / 10.0 + p * b.damage * (1.0 - (1.0 - s.stale) * 0.3) / 20.0) * COMMON.reaction_damage_mul * w + COMMON.reaction_damage_add
        // CODE: 10, 20, 0.3
    };
    ((inner * b.kbg / 100.0 + b.bkb) * rage(s.attacker_percent)).min(COMMON.reaction_max)
}

/// The game's 361 code (13.0.5 `0x7100405f10`) takes a lowest angle and an angle added to the line; the fighters' paths pass 0
/// and 1.0 (`fmov s5,wzr` and `fmov s7,1.0` in the virtual method `0x7100406570`). Only Adventure enemies use a table of their
/// own.
const GROUND_361_MIN: f32 = 0.0;
const GROUND_361_ADD: f32 = 1.0;

/// Degrees, before the launch's direction along x. 361: in the air `damage_angle_air`. On the ground 0 below
/// `damage_angle_ground_reaction_min`, else 1 degree plus the straight line from 0 there to `damage_angle_ground_max` at
/// `_reaction_max`, capped at `damage_angle_ground_max` (from knockback 87.26 on). 0: `damage_angle_zero_damage_angle_max` (32)
/// from `damage_angle_zero_reaction_min` (120) on, in the air or on the ground (the same game code; not yet seen in a log).
pub fn launch_angle(b: &HitBox, kb: f32, grounded: bool) -> f32 {
    if b.angle == 0 && kb >= COMMON.damage_angle_zero_reaction_min {
        return COMMON.damage_angle_zero_damage_angle_max;
    }
    if b.angle != 361 {
        return b.angle as f32;
    }
    if !grounded {
        return COMMON.damage_angle_air.to_degrees();
    }
    let (lo, hi, top) = (
        COMMON.damage_angle_ground_reaction_min,
        COMMON.damage_angle_ground_reaction_max,
        COMMON.damage_angle_ground_max,
    );
    if kb < lo {
        GROUND_361_MIN
    } else {
        ((kb - lo) / (hi - lo) * (top - GROUND_361_MIN) + GROUND_361_MIN + GROUND_361_ADD).min(top)
    }
}

/// A launch as the game sets it on the hit, before DI.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct LaunchStart {
    pub knockback: f32,
    /// Degrees, before the direction along x.
    pub angle: f32,
    /// The damage energy's speed: x along the world, y up.
    pub vx: f32,
    pub vy: f32,
    /// Hitstun in whole frames (the game's `DAMAGE_REACTION_FRAME_LAST`).
    pub hitstun: f32,
    /// Tumble: hitstun of at least `damage_level3`. Only a tumbling launch takes DI and the gravity boost.
    pub tumble: bool,
    /// The gravity energy's accel and cap until hitstun ends.
    pub gravity: f32,
    pub fall_cap: f32,
    /// The speed-up's largest factor, 0 for none.
    pub speed_up_max: f32,
}

/// The launch a hit gives. `direction` is `HitBox::direction`.
pub fn launch(b: &HitBox, s: &HitState, t: &Target, direction: f32) -> LaunchStart {
    let kb = knockback(b, s, t);
    let angle = launch_angle(b, kb, s.grounded);
    let mut speed = kb * COMMON.damage_speed_mul;
    // A 361 hit on the ground too weak to lift (angle 0) slides the target at damage_angle_ground_zero_speed_mul (0.8) of the
    // speed (the Phantom's kick, Switch 1). Hitstun keeps the full knockback.
    if b.angle == 361 && s.grounded && angle == 0.0 {
        speed *= COMMON.damage_angle_ground_zero_speed_mul;
    }
    let (sin, cos) = angle.to_radians().sin_cos();
    let mut vy = speed * sin;
    let hitstun = (kb * COMMON.damage_frame_mul).floor();
    let tumble = kb * COMMON.damage_frame_mul >= COMMON.damage_level3;
    let rad = angle.to_radians();
    // Near-vertical launches fall with damage_fly_top's gravity, tumbling or not; the rest get the boost if they tumble.
    let top = (COMMON.fly_top_angle_lw..=COMMON.fly_top_angle_hi).contains(&rad);
    if tumble && !top {
        vy += COMMON.damage_fly_speed_y_mul * (t.air_accel_y - COMMON.damage_fly_speed_y_mul_base_accel);
    }
    let (gravity, fall_cap) =
        if top { (t.damage_fly_top_air_accel_y, t.damage_fly_top_speed_y_stable) } else { (t.air_accel_y, t.air_speed_y_stable) };
    let (lo, hi) = (COMMON.damage_fly_speed_up_reaction_frame_min, COMMON.damage_fly_speed_up_reaction_frame_max);
    let speed_up_max = if hitstun > lo {
        1.0 + ((hitstun - lo) / (hi - lo)).clamp(0.0, 1.0) * (COMMON.damage_fly_speed_up_max_mag - 1.0)
    } else {
        0.0
    };
    LaunchStart { knockback: kb, angle, vx: speed * cos * direction, vy, hitstun, tumble, gravity, fall_cap, speed_up_max }
}

/// `battle_object.prc`'s unnamed list `0x192e58d48b`: how much of a 30-frame hitlag stays, by an entry the game fixes when the
/// fighter count changes (13.0.5 `0x710155c020`): entry min(fighters, 8) - 2, at least 0. So 1-on-1 keeps it all, the drills
/// (three fighters) use 0.925 and doubles 0.862.
pub const HITLAG_KEEP: [f32; 7] = [1.0, 0.925, 0.862, 0.8116, 0.77464, 0.752464, 0.75];
/// The entry for a match of `fighters`.
pub fn hitlag_keep(fighters: usize) -> f32 {
    HITLAG_KEEP[fighters.min(8).saturating_sub(2)]
}
/// The entry the drills use (three fighters).
pub const HITLAG_KEEP_DRILL: f32 = HITLAG_KEEP[1];
/// `battle_object.prc`'s unnamed `0x23d2d966eb`: hitlag from this many frames on is cut by `HITLAG_KEEP`.
pub const HITLAG_CUT_FROM: i32 = 10;

/// Hitlag in frames (13.0.5 `0x71004067a0`, a normal hit): `damage` as dealt (staled, times the short hop's 0.85), `mul` the
/// hitbox's hitlag multiplier, `keep` an entry of `HITLAG_KEEP`. On the hit frame one is already spent: the stop flag shows on one
/// fewer frames from the hit, `StopModule::get_hit_stop_real_frame` reads one fewer there (`predict::hitlag_left`), and the first
/// frame out of hitlag is the hit frame + this - 1. Electric hits (x 1.5), paralysis and a crouching target's cut are left out.
pub fn hitlag(damage: f32, mul: f32, keep: f32) -> u32 {
    if damage <= 0.0 {
        return 0;
    }
    let max = COMMON.hitstop_frame_max;
    let mut frames = (mul * (COMMON.hitstop_frame_mul * damage + COMMON.hitstop_frame_add)).min(max) as i32;
    if frames >= HITLAG_CUT_FROM {
        let f = ((max - frames as f32) / (max - HITLAG_CUT_FROM as f32)).min(1.0).max(0.0);
        // As the game writes it.
        frames = (((1.0 - (1.0 - f)) + keep * (1.0 - f)) * frames as f32) as i32;
    }
    frames.max(0) as u32
}

/// A hit on a target already flying (13.0.5 `0x71006c5ab0`). `now` is the damage energy's speed as the hit lands (the frame
/// before's, less one frame's `damage_air_brake`). When it's at least `damage_speed_composition_speed` (2) and the new launch's
/// knockback is at most `_rate_max` (0.9) of the flight's (`|now| / damage_speed_mul`), the target keeps its speed and only turns:
/// toward `now x kb_now + new x kb_new`, or not at all when the new knockback is under `_rate_min` (0.5) of the flight's. The
/// hitstun left stays too. `None`: the new launch replaces the flight as usual. The game also checks two fields of the hit (an id
/// against the target's, and a flag) that every logged case passed.
pub fn compose(now: (f32, f32), new: &LaunchStart) -> Option<(f32, f32)> {
    let speed = (now.0 * now.0 + now.1 * now.1).sqrt();
    if speed < COMMON.damage_speed_composition_speed {
        return None;
    }
    let kb_now = speed / COMMON.damage_speed_mul;
    let rate = new.knockback / kb_now;
    if rate > COMMON.damage_speed_composition_rate_max {
        return None;
    }
    let w = if rate < COMMON.damage_speed_composition_rate_min { 0.0 } else { new.knockback };
    let (x, y) = (now.0 * kb_now + new.vx * w, now.1 * kb_now + new.vy * w);
    let len = (x * x + y * y).sqrt();
    if len <= 1e-5 {
        return None;
    }
    Some((x / len * speed, y / len * speed))
}

/// The launch after DI, from the stick (each axis -1 to 1): turned toward the stick by up to `damage_fly_correction_max` degrees,
/// as much as the stick lies across the launch, and lengthened or shortened by the stick's up or down (`damage_fly_length_mul_max`
/// / `_min`) unless the new angle is within 25 degrees of straight up or down. Only a tumbling launch takes DI.
pub fn di(vx: f32, vy: f32, stick_x: f32, stick_y: f32) -> (f32, f32) {
    let speed = (vx * vx + vy * vy).sqrt();
    if speed < 1e-5 {
        return (vx, vy);
    }
    let turn = COMMON.damage_fly_correction_max.to_radians() * (stick_x * vy - stick_y * vx).abs() / speed;
    let a = vy.atan2(vx);
    let a = if stick_y * vx - stick_x * vy < 0.0 { a - turn } else { a + turn };
    let deg = a.to_degrees().rem_euclid(360.0);
    let vertical = (65.0..=115.0).contains(&deg) || (245.0..=295.0).contains(&deg); // CODE
    let length = if vertical {
        1.0
    } else if stick_y >= 0.0 {
        1.0 + (COMMON.damage_fly_length_mul_max - 1.0) * stick_y
    } else {
        1.0 - (1.0 - COMMON.damage_fly_length_mul_min) * -stick_y
    };
    let (sin, cos) = a.sin_cos();
    (speed * length * cos, speed * length * sin)
}

/// The predictor's start for a launch computed before it happens: the target at (x, y) on its first frame out of hitlag, the
/// launch turned by DI (`stick`, or none), no fall speed yet, the speed-up at its largest. `predict` then gives where it is from
/// the next frame on. Jostle (a push off an overlapping attacker) isn't known from the files and is left out.
pub fn launch_at_hitlag_end(start: &LaunchStart, x: f32, y: f32, stick: Option<(f32, f32)>, t: &Target) -> Launch {
    let on_hit = Launch {
        x,
        y,
        launch_x: start.vx,
        launch_y: start.vy,
        fall: 0.0,
        gravity: start.gravity,
        fall_cap: start.fall_cap,
        ease: t.air_brake_y,
        gravity_after: t.air_accel_y,
        fall_cap_after: t.air_speed_y_stable,
        speed_up: 0.0,
        speed_up_max: start.speed_up_max,
        hitstun: start.hitstun,
        hitstun_left: start.hitstun,
        jostle_x: 0.0,
        jostle_y: 0.0,
        jostle_parts: None,
    };
    hitlag_end_from_hit(&on_hit, stick.unwrap_or((0.0, 0.0)))
}

/// The DI sticks a launch is predicted for before its DI shows: none, then full stick every 45 degrees from straight ahead
/// (+x) round through up. Between them they bound where DI can send it: the turn is largest with the stick across the launch,
/// and the length changes most with it up or down.
pub const DI_FAN: [(f32, f32); 9] = [
    (0.0, 0.0),
    (1.0, 0.0),
    (core::f32::consts::FRAC_1_SQRT_2, core::f32::consts::FRAC_1_SQRT_2),
    (0.0, 1.0),
    (-core::f32::consts::FRAC_1_SQRT_2, core::f32::consts::FRAC_1_SQRT_2),
    (-1.0, 0.0),
    (-core::f32::consts::FRAC_1_SQRT_2, -core::f32::consts::FRAC_1_SQRT_2),
    (0.0, -1.0),
    (core::f32::consts::FRAC_1_SQRT_2, -core::f32::consts::FRAC_1_SQRT_2),
];

/// The predictor's start on the first frame out of hitlag, from what the game holds on any frame of the hitlag (`on_hit`: the
/// launch before DI, its hitstun, speed-up, gravity and cap are all set on the hit, 13.0.5), with DI from `stick`. A launch that
/// doesn't tumble (hitstun under `damage_level3`) takes no DI. The first frame out of hitlag counts hitstun down by the speed-up
/// factor (or 1) without moving, and DI turns the launch before the next.
pub fn hitlag_end_from_hit(on_hit: &Launch, stick: (f32, f32)) -> Launch {
    let tumble = on_hit.hitstun >= COMMON.damage_level3;
    let (vx, vy) = if tumble { di(on_hit.launch_x, on_hit.launch_y, stick.0, stick.1) } else { (on_hit.launch_x, on_hit.launch_y) };
    let first = if on_hit.speed_up_max > 0.0 { on_hit.speed_up_max } else { 1.0 };
    Launch {
        launch_x: vx,
        launch_y: vy,
        fall: 0.0,
        speed_up: on_hit.speed_up_max,
        hitstun_left: on_hit.hitstun - first,
        ..*on_hit
    }
}

/// The hitlag slide's length, from common.prc's `damage_knock_back_hitstop_frame_rate`: the slide takes this percentage of the
/// hit's stop frames.
pub const SLIDE_FRAME_RATE: f32 = 70.0;
/// From common.prc's `damage_knock_back_speed_x_rate`: the first slide frame moves this percentage of the whole distance, and the
/// curve's first control value is that share.
pub const SLIDE_FIRST_RATE: f32 = 10.0;

/// The hitlag slide (13.0.5 main, the stop energy's reset type 5 `FUN_71006d8560` and its update `FUN_71006d6650`; SSBU Reversing
/// Agent `.lab/dtm/US-21`, "The hitlag slide's rule"). A target hit on the ground is pushed out of the attacker's body during the
/// hitlag while its reported speed stays 0: by D, from where it was to the far side of the attacker's jostle area (or of two of the
/// attacker's joints, if they reach further), over `slide_frames` frames along a cubic Bezier with control values 0.1, 0.6, 0.79 and
/// 1. This is the share of D it has moved after slide frame `t` of `n` (t from 0). Exact on all 20,537 slides in the PC's 732 drill
/// logs.
pub fn slide_share(t: u32, n: u32) -> f32 {
    let s = t as f32 / n as f32;
    let u = 1.0 - s;
    // The game's own order of operations.
    SLIDE_FIRST_RATE * 0.01 * u * u * u + u * s * 3.0 * u * 0.6 + s * s * s + u * s * s * 3.0 * 0.79
}

/// Frames a slide takes for a hit of `stop_frames` hitlag frames (the drill log's `hitlag_read` + 1): 9 or 10 give 7, 11 gives 8,
/// 16 gives 11. At least 1.
pub fn slide_frames(stop_frames: u32) -> u32 {
    ((SLIDE_FRAME_RATE as f64 * 0.01 * stop_frames as f64 + 1e-6).floor() as u32).max(1)
}

/// Where the slide leaves the target, from its x on the first two frames after the hit: `x1` on contact + 1 (after slide frame 0)
/// and `x2` on contact + 2 (after slide frame 1). No move between them means no slide (D is 0, or it isn't on the ground) or one
/// already over, so it stays at `x2`.
pub fn slide_end(x1: f32, x2: f32, stop_frames: u32) -> f32 {
    let n = slide_frames(stop_frames);
    if x2 == x1 || n < 2 {
        return x2;
    }
    let d = (x2 - x1) / (slide_share(1, n) - slide_share(0, n));
    x1 + d * (slide_share(n - 1, n) - slide_share(0, n))
}

/// The predictor's start on the first frame out of hitlag, worked out during the hitlag (the two-calculation return, TAIGA-1-US-21):
/// `hitlag_end_from_hit` with the target where its slide ends (`slide_end`) and the jostle energy it holds through the hitlag
/// (`held`, read from the jostle energy object: frozen in the hitlag, it moves the target again from the first frame out of it).
/// With the DI the target gets, the flight from here matched the one predicted once the launch was final to 0.0026 in all 138 logged
/// reps that had one (`.lab/dtm/US-21/slide-rule-flights.txt`); without these two it was up to 3.73 off.
pub fn hitlag_flight_start(on_hit: &Launch, x_end: f32, stick: (f32, f32), held: Option<JostleParts>) -> Launch {
    let mut start = hitlag_end_from_hit(&Launch { x: x_end, ..*on_hit }, stick);
    if let Some(j) = held {
        start.jostle_parts = Some(j);
        start.jostle_x = j.normal_x + j.pushed_x;
        start.jostle_y = j.normal_y + j.pushed_y;
    }
    start
}

/// The hitstun frames a launched target's tumble animation is timed to, as the game works them out on the hitlag's last frame (13.0.5
/// lua2cpp_common `L2CFighterCommon::reaction_frame_mul_speed_up`, called from `FighterStatusUniqProcessDamage_leave_stop` through
/// `calc_damage_motion_rate`; TAIGA-1-US-21). With the speed-up on (`FIGHTER_INSTANCE_WORK_ID_FLAG_DAMAGE_SPEED_UP`), a frame takes
/// the multiplier's worth of hitstun while the multiplier is 1 or more, the multiplier falling off linearly from `speed_up_max` to 0
/// as the hitstun left goes from the whole (`reaction_last`) to `damage_fly_speed_up_end_rate` of it less; the rest counts up to whole
/// frames. Without the speed-up, the hitstun left as it is. This is the game's estimate for the animation only: the flight's own
/// speed-up steps another way (`predict`).
pub fn launch_motion_frames(reaction: f32, reaction_last: f32, speed_up_max: f32, speed_up_on: bool) -> f32 {
    if !speed_up_on || reaction_last <= 0.0 {
        return reaction;
    }
    let keep = 1.0 - COMMON.damage_fly_speed_up_end_rate / 100.0;
    let (mut left, mut mag, mut frames) = (reaction, speed_up_max, 0u32);
    while 1.0 < mag && frames < 1000 {
        let d = ((reaction_last * keep - left) / (reaction_last * keep - reaction_last)).clamp(0.0, 1.0);
        mag = speed_up_max * d;
        left -= if mag < 1.0 { 1.0 } else { mag };
        frames += 1;
    }
    frames as f32 + left.ceil()
}

/// A launched target's tumble animation rate from the hitlag's end (lua2cpp_common `calc_damage_motion_rate`): the animation's length
/// (its cancel frame, else its end frame) over the frames it's timed to (`launch_motion_frames`) plus the frame it starts on, times
/// `common.damage_motion_rate`; 1 when those frames are 0. `wall_damage` (cancel frame 40, starts on 3): 40 / (frames + 3).
pub fn launch_motion_rate(length: f32, frames: f32, start: f32, motion_rate: f32) -> f32 {
    let n = frames + start;
    if 0.0 < n {
        length / n * motion_rate
    } else {
        1.0
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn launch_motion_rate_is_the_logged_wall_damage_rate() {
        // (hitstun, speed-up max, the rate logged on the launch's final frame): every distinct case among 1,477 wall_damage launches in
        // 301 drill logs (Switch and recomp), all starting on frame 3 (`.lab/dtm/US-21/launch_motions.py`).
        let cases = [(32.0, 1.2, 1.14286), (40.0, 2.0, 1.02564), (41.0, 2.1, 1.02564), (42.0, 2.2, 1.0), (44.0, 2.4, 1.0),
                     (47.0, 2.7, 0.97561), (49.0, 2.9, 0.95238), (51.0, 3.1, 0.93023), (54.0, 3.4, 0.90909)];
        for (hitstun, max, logged) in cases {
            let frames = launch_motion_frames(hitstun, hitstun, max, true);
            let rate = launch_motion_rate(40.0, frames, 3.0, 1.0);
            assert!((rate - logged).abs() < 1e-4, "hitstun {hitstun} max {max}: frames {frames} rate {rate} logged {logged}");
        }
        assert_eq!(launch_motion_frames(20.5, 20.5, 2.0, false), 20.5);
        assert_eq!(launch_motion_rate(40.0, 0.0, 0.0, 1.0), 1.0);
    }

    #[test]
    fn the_first_logged_forward_tilt_by_hand() {
        // Switch 1, step 4 run p2, rep 81: Mario 134.70% -> 146.78%, Zelda at 49.39%, a fresh 11.5% hitbox, Mario on the ground.
        let b = HitBox { damage: 11.5, angle: 361, kbg: 68.0, fkb: 0.0, bkb: 72.0, lr: Lr::Forward };
        let s = HitState { percent_after: 146.78, stale: 1.05, attacker_percent: 49.39, grounded: true };
        let mario = target("mario").unwrap();
        let l = launch(&b, &s, &mario, 1.0);
        assert!((l.knockback - 182.99).abs() < 0.01, "{l:?}");
        assert!((l.vx - 4.3259).abs() < 2e-4 && (l.vy - 3.4398).abs() < 2e-4, "{l:?}");
        assert_eq!(l.hitstun, 73.0);
        assert!((l.speed_up_max - 5.3).abs() < 1e-4);
    }

    #[test]
    fn ground_361_is_one_degree_over_the_line() {
        // Switch 1, run h2-phantom (2026-11-13): the Phantom's S slash (361) on Mario standing, logged launch (2.1129, 1.3035),
        // hitstun 32, so tumbling. Taking off the tumble's added y speed leaves the launch along the angle.
        let mario = target("mario").unwrap();
        let vx = 2.1129f32;
        let vy = 1.3035 - COMMON.damage_fly_speed_y_mul * (mario.air_accel_y - COMMON.damage_fly_speed_y_mul_base_accel);
        let kb = (vx * vx + vy * vy).sqrt() / COMMON.damage_speed_mul;
        let logged = vy.atan2(vx).to_degrees();
        let b = HitBox { damage: 0.0, angle: 361, kbg: 0.0, fkb: 0.0, bkb: 0.0, lr: Lr::Forward };
        assert!((60.0..88.0).contains(&kb), "{kb}");
        assert!((launch_angle(&b, kb, true) - logged).abs() < 0.02, "kb {kb}, logged {logged}");
        // Below 60 it's flat; from 87.26 on, capped.
        assert_eq!(launch_angle(&b, 59.9, true), 0.0);
        assert_eq!(launch_angle(&b, 87.5, true), COMMON.damage_angle_ground_max);
    }

    #[test]
    fn hitlag_matches_every_logged_hit() {
        // Switch 1, the return runs (1,195 launches of Zelda's aerials on Mario, Fox, Bowser and Kirby): the hit's damage, staling
        // 1.05, short hop, the hitbox's hitlag multiplier, and the frames the target's stop flag stayed on (one fewer than hitlag).
        for (damage, short_hop, mul, stop) in [
            (20.0f32, false, 1.5f32, 25u32), // forward air sweet spot, 693 hits
            (16.0, false, 1.0, 14),         // down air, 275
            (5.0, false, 1.0, 8),           // down air sour, 137
            (20.0, true, 1.5, 23),          // 41
            (16.0, true, 1.0, 13),          // 13
            (4.0, false, 1.0, 7),           // forward air sour, 12
            (17.0, true, 1.0, 13),          // up air, 10
            (17.0, false, 1.0, 15),         // 10
            (12.0, true, 1.0, 10),          // 4
        ] {
            let dealt = damage * 1.05 * if short_hop { COMMON.mini_jump_attack_mul } else { 1.0 };
            assert_eq!(hitlag(dealt, mul, HITLAG_KEEP_DRILL), stop + 1, "{damage} {short_hop} {mul}");
        }
        // The cut starts at 10 frames and keeps 0.925 of a 30-frame hitlag.
        assert_eq!(hitlag(5.0, 1.0, HITLAG_KEEP_DRILL), 9);
        assert_eq!(hitlag(100.0, 1.0, HITLAG_KEEP_DRILL), 27);
        assert_eq!(hitlag(100.0, 1.0, HITLAG_KEEP[0]), 30);
        assert_eq!((hitlag_keep(2), hitlag_keep(3), hitlag_keep(4), hitlag_keep(12)), (1.0, 0.925, 0.862, 0.75));
    }

    #[test]
    fn a_weak_hit_on_a_flying_target_turns_it() {
        // Switch 1, return runs km-fsweet and fx-fox-fsweet (2026-11-11, 12): Zelda's forward air box 3 (4%, 361, kbg 96, bkb 5)
        // landing on Mario and Fox mid-flight, sent her way (left). The speed the frame before, and the game's on the hit.
        let b = HitBox { damage: 4.0, angle: 361, kbg: 96.0, fkb: 0.0, bkb: 5.0, lr: Lr::Forward };
        let s = HitState { percent_after: 72.60, stale: 1.05, attacker_percent: 0.0, grounded: false };
        for (name, before, game) in [
            ("mario", (1.6381f32, 1.3219f32), (0.6366f32, 1.9528f32)),
            ("fox", (1.6602, 1.8297), (0.6666, 2.3260)),
            ("fox", (1.3861, 1.5276), (0.2206, 1.9995)),
        ] {
            let new = launch(&b, &s, &target(name).unwrap(), -1.0);
            let m = (before.0 * before.0 + before.1 * before.1).sqrt();
            let k = (m - COMMON.damage_air_brake) / m;
            let (x, y) = compose((before.0 * k, before.1 * k), &new).expect("composes");
            assert!((x - game.0).abs() < 2e-4 && (y - game.1).abs() < 2e-4, "{name}: ({x}, {y}) against {game:?}");
        }
        // Too slow to compose, or a hit as strong as the flight (her sweet spot, 20%): the new launch replaces it.
        let mario = target("mario").unwrap();
        assert_eq!(compose((1.0, 1.0), &launch(&b, &s, &mario, -1.0)), None);
        let sweet = HitBox { damage: 20.0, angle: 361, kbg: 95.0, fkb: 0.0, bkb: 24.0, lr: Lr::Forward };
        assert_eq!(compose((1.6381, 1.3219), &launch(&sweet, &s, &mario, -1.0)), None);
        // Under half the flight's knockback: no turn at all.
        let (x, y) = compose((3.0, 2.4), &launch(&b, &s, &mario, -1.0)).unwrap();
        assert!((y / x - 0.8).abs() < 1e-5);
    }

    #[test]
    fn predictor_constants_are_the_files_values() {
        assert_eq!(crate::predict::LAUNCH_DECAY, COMMON.damage_air_brake);
        assert_eq!(crate::predict::SPEED_UP_FLOOR, COMMON.damage_fly_speed_up_reaction_frame_min);
    }

    #[test]
    fn slide_lengths_from_the_stop_frames() {
        // The drill logs' hitlag_read + 1: 9 and 10 slide 7 frames, 11 slides 8, 16 slides 11 (and 10 is exactly 7, not 6).
        assert_eq!([10, 11, 12, 17, 20, 1].map(slide_frames), [7, 7, 8, 11, 14, 1]);
        assert!((slide_share(0, 7) - 0.1).abs() < 1e-7);
    }

    #[test]
    fn logged_slides_end_where_the_rule_says() {
        // Switch 1 drill logs (the target's x on contact + 1, contact + 2, and once the slide is over), each to the log's 4 decimals:
        // sw1-hc out-away rep 1 (a forward smash, hitlag 16) and rep 2 (a forward tilt, hitlag 9), MORTALITY 2026-11-21 rep 21
        // (hitlag 11, sliding the other way).
        for (x1, x2, hitlag, end) in [
            (-27.5646f32, -26.9936f32, 16u32, -23.8313f32),
            (-27.3848, -27.2001, 9, -26.6225),
            (16.6483, 16.6912, 11, 16.8514),
        ] {
            let got = slide_end(x1, x2, hitlag + 1);
            assert!((got - end).abs() < 1e-3, "hitlag {hitlag}: {got} against {end}");
        }
        // No move between the two frames: no slide.
        assert_eq!(slide_end(3.0, 3.0, 10), 3.0);
    }

    #[test]
    fn a_forward_tilt_flight_from_its_hitlag() {
        // sw1-hc out-away rep 2 (Mario's forward tilt on a grounded target, hitlag 9, no DI): the target's state on contact + 2
        // (launch, the jostle energy's words), and where it really was from the launch's final frame on, until the partner's hit.
        let on_hit = Launch {
            x: -27.2001,
            y: 0.0103,
            launch_x: 2.3854,
            launch_y: 1.9237,
            fall: 0.0,
            gravity: 0.087,
            fall_cap: 1.5,
            ease: 0.015,
            gravity_after: 0.087,
            fall_cap_after: 1.5,
            speed_up: 0.0,
            speed_up_max: 2.0,
            hitstun: 40.0,
            hitstun_left: 40.0,
            jostle_x: 0.0,
            jostle_y: 0.0,
            jostle_parts: None,
        };
        let held = JostleParts {
            normal_x: f32::from_bits(0x3e8e4b2c),
            normal_y: 0.0,
            normal_brake: f32::from_bits(0x3d3851ec),
            pushed_x: f32::from_bits(0x3e7d1836),
            pushed_y: 0.0,
            pushed_brake: f32::from_bits(0x3dcccccd),
        };
        let x_end = slide_end(-27.3848, -27.2001, 10);
        let start = hitlag_flight_start(&on_hit, x_end, (0.0, 0.0), Some(held));
        let flown = crate::predict::predict(&start, 13, |_, _| None);
        let real = [
            (-21.5908f32, 3.5005f32),
            (-17.1810, 6.3079),
            (-13.2858, 8.5422),
            (-9.8104, 10.2966),
            (-6.7130, 11.6509),
            (-3.9567, 12.6726),
            (-2.0100, 13.2811),
            (-0.1031, 13.7705),
            (1.7642, 14.1410),
            (3.5918, 14.3924),
            (5.3797, 14.5248),
            (7.1278, 14.5382),
            (8.8363, 14.4326),
        ];
        for (k, (p, r)) in flown.frames.iter().zip(real).enumerate() {
            let d = ((p.x - r.0).powi(2) + (p.y - r.1).powi(2)).sqrt();
            assert!(d < 3e-3, "frame {k} after the launch's final frame - 0: ({}, {}) against {r:?}, {d}", p.x, p.y);
        }
        // Without the slide and the held jostle, the frames the fan used before this were 0.76 off.
        let plain = crate::predict::predict(&hitlag_end_from_hit(&on_hit, (0.0, 0.0)), 13, |_, _| None);
        assert!((plain.frames[12].x - real[12].0).abs() > 0.5);
    }
}
