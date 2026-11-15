//! Where a launched fighter will be, frame by frame, from the moment its launch is final (the frame after DI).
//!
//! A forward simulation of Ultimate's launch, every part of it read from the game at the start or measured on 13.0.5
//! hardware (SSBU Reversing Agent docs/PARTNER_PREDICT.md):
//! - **Launch speed** (the damage energy) loses 0.051 a frame along its direction.
//! - **Fall speed** (the gravity energy) gains the gravity each frame up to its cap. A launch can raise the cap
//!   (near-vertical launches fall with 0.0749 and 1.8 on Mario, not 0.087 and 1.5). Once hitstun is over the
//!   fighter's own gravity and cap apply, and a speed past the cap eases back to it.
//! - **Position** moves by both speeds.
//! - **The launch speed-up:** with more than 30 frames of hitstun H, the start of a launch runs faster. Each frame
//!   counts as `factor` frames. The factor starts at M = min(1 + 0.1 (H - 30), 6), shrinks by r = 1 - M / (0.7 H)
//!   each frame, and stops once hitstun left is 30 or less or it would drop below 1. Hitstun runs down by the factor
//!   too. A sped-up frame moves as whole frames, each at the speeds of its own end, then the fractional rest: by the rest times
//!   the speeds a whole frame would give, keeping only the rest of that change.
//! - **Jostle:** a hit at close range leaves its target overlapping the attacker, and the jostle energy pushes it (1.05
//!   a frame after Zelda's forward tilt). The energy has two parts (`JostleParts`): a normal speed that loses 0.045 a frame
//!   and a pushed speed that loses 0.1 a frame; a part holding no more than its brake is spent. Its speed is their sum. It
//!   isn't sped up, and each frame moves by its new value (Switch 1, 2026-11-15: 1,398 frames to 0.00005). Without the
//!   parts (old logs), the fitted rule: down by 0.145 a frame to 0.1944, then by 0.045 (from one hit geometry; the floor
//!   really depends on how much of the speed is pushed).

/// Launch speed lost per frame.
pub const LAUNCH_DECAY: f32 = 0.051;
/// The speed-up ends once this much hitstun is left.
pub const SPEED_UP_FLOOR: f32 = 30.0;
/// The jostle speed's drop per frame above JOSTLE_LIMIT, and below it.
pub const JOSTLE_FAST_BRAKE: f32 = 0.145;
pub const JOSTLE_LIMIT: f32 = 0.1944;
pub const JOSTLE_SLOW_BRAKE: f32 = 0.045;

/// What the game holds for a launched fighter on the frame its launch became final.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Launch {
    pub x: f32,
    pub y: f32,
    /// The damage energy's speed.
    pub launch_x: f32,
    pub launch_y: f32,
    /// The gravity energy's speed: negative is down.
    pub fall: f32,
    /// The gravity energy's acceleration (positive, per frame), cap and easing, for this launch.
    pub gravity: f32,
    pub fall_cap: f32,
    pub ease: f32,
    /// The fighter's own gravity and fall speed, which apply once hitstun is over.
    pub gravity_after: f32,
    pub fall_cap_after: f32,
    /// The launch speed-up: the factor now (0 for none) and the largest it was.
    pub speed_up: f32,
    pub speed_up_max: f32,
    /// Hitstun for this launch (H) and how much is left.
    pub hitstun: f32,
    pub hitstun_left: f32,
    /// The jostle energy's speed: a push away from an overlapping fighter.
    pub jostle_x: f32,
    pub jostle_y: f32,
    /// Its two parts, when read from the game; `jostle_x`/`jostle_y` are then their sum.
    pub jostle_parts: Option<JostleParts>,
}

/// The jostle energy's two parts as the game holds them (13.0.5: the jostle kinetic energy object, the normal speed (x, y) at
/// +0x40 and its brake at +0x50, the pushed speed at +0x60 and its brake at +0x70). Each frame each part loses its brake while it
/// holds more than that, else it's spent; the speed is their sum.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct JostleParts {
    pub normal_x: f32,
    pub normal_y: f32,
    pub normal_brake: f32,
    pub pushed_x: f32,
    pub pushed_y: f32,
    pub pushed_brake: f32,
}

impl JostleParts {
    /// One frame on: each part loses its brake, or is spent.
    pub fn step(&mut self) {
        self.normal_x = part_step(self.normal_x, self.normal_brake);
        self.normal_y = part_step(self.normal_y, self.normal_brake);
        self.pushed_x = part_step(self.pushed_x, self.pushed_brake);
        self.pushed_y = part_step(self.pushed_y, self.pushed_brake);
    }

    pub fn speed(&self) -> (f32, f32) {
        (self.normal_x + self.pushed_x, self.normal_y + self.pushed_y)
    }
}

/// One frame of one part of the jostle speed, for one axis: it loses `brake`, or is spent if it holds no more than that.
pub fn part_step(v: f32, brake: f32) -> f32 {
    if v.abs() <= brake {
        0.0
    } else {
        v - brake.copysign(v)
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Point {
    pub x: f32,
    pub y: f32,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Contact {
    Floor,
    Wall,
}

/// One predicted frame: where the fighter is at its end.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Frame {
    pub x: f32,
    pub y: f32,
    pub hitstun_left: f32,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Flight {
    /// Frame 1 is the frame after the launch was read.
    pub frames: Vec<Frame>,
    /// The first frame (1-based) whose movement meets the stage, and what it met. The flight stops there.
    pub contact: Option<(usize, Contact)>,
}

/// The speed-up's per-frame ratio.
pub fn speed_up_ratio(max: f32, hitstun: f32) -> f32 {
    if max <= 0.0 || hitstun <= 0.0 {
        0.0
    } else {
        1.0 - max / (0.7 * hitstun)
    }
}

/// `t` frames of the launch speed's decay along its direction and the fall speed's gravity (or easing back to the cap).
fn step_speeds(lx: f32, ly: f32, fall: f32, t: f32, gravity: f32, cap: f32, ease: f32) -> (f32, f32, f32) {
    let speed = (lx * lx + ly * ly).sqrt();
    let kept = if speed > 0.0 { (speed - LAUNCH_DECAY * t).max(0.0) / speed } else { 1.0 };
    let fall = if fall < -cap { (fall + ease * t).min(-cap) } else { (fall - gravity * t).max(-cap) };
    (lx * kept, ly * kept, fall)
}

/// One frame of the jostle speed's drop, for one axis.
pub fn jostle_step(v: f32) -> f32 {
    let a = v.abs();
    let a = if a > JOSTLE_LIMIT { (a - JOSTLE_FAST_BRAKE).max(JOSTLE_LIMIT) } else { (a - JOSTLE_SLOW_BRAKE).max(0.0) };
    a.copysign(v)
}

/// Simulates up to `max_frames`. `ground(from, to)` says whether moving between two points meets the stage.
pub fn predict(launch: &Launch, max_frames: usize, mut ground: impl FnMut(Point, Point) -> Option<Contact>) -> Flight {
    let (mut x, mut y) = (launch.x, launch.y);
    let (mut lx, mut ly) = (launch.launch_x, launch.launch_y);
    let mut fall = launch.fall;
    let mut factor = launch.speed_up;
    let mut left = launch.hitstun_left;
    let (mut jx, mut jy) = (launch.jostle_x, launch.jostle_y);
    let mut parts = launch.jostle_parts;
    let ratio = speed_up_ratio(launch.speed_up_max, launch.hitstun);
    let mut frames = Vec::with_capacity(max_frames);
    for i in 1..=max_frames {
        let k = if factor > 0.0 { factor } else { 1.0 };
        let (gravity, cap) = if left > 0.0 {
            (launch.gravity, launch.fall_cap)
        } else {
            (launch.gravity_after, launch.fall_cap_after)
        };
        let from = Point { x, y };
        let whole = k as u32;
        let rest = k - whole as f32;
        for _ in 0..whole {
            (lx, ly, fall) = step_speeds(lx, ly, fall, 1.0, gravity, cap, launch.ease);
            x += lx;
            y += ly + fall;
        }
        // The rest of a sped-up frame moves by `rest` times the speeds a whole frame's change would give, and keeps only `rest` of
        // that change (box, 2026-11-15: to 0.0002 a frame against the game over 26 runs' flights, factors 1.3 to 2.04; sub-steps
        // of the rest were off by up to 0.064 a frame).
        if rest > 1e-6 {
            let (whole_x, whole_y, whole_fall) = step_speeds(lx, ly, fall, 1.0, gravity, cap, launch.ease);
            x += rest * whole_x;
            y += rest * (whole_y + whole_fall);
            (lx, ly, fall) = step_speeds(lx, ly, fall, rest, gravity, cap, launch.ease);
        }
        if let Some(p) = parts.as_mut() {
            p.step();
            (jx, jy) = p.speed();
        } else {
            jx = jostle_step(jx);
            jy = jostle_step(jy);
        }
        x += jx;
        y += jy;
        frames.push(Frame { x, y, hitstun_left: left });
        if let Some(contact) = ground(from, Point { x, y }) {
            return Flight { frames, contact: Some((i, contact)) };
        }
        factor = if factor > 0.0 && left > SPEED_UP_FLOOR && factor * ratio >= 1.0 { factor * ratio } else { 0.0 };
        left -= if factor > 0.0 { factor } else { 1.0 };
    }
    Flight { frames, contact: None }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The jostle energy's two parts against the game: Switch 1 run `p-mario` (2026-11-15), Mario launched by Captain Falcon, its
    /// parts on the first frame out of hitlag and the energy's speed on the frames after.
    #[test]
    fn jostle_parts_match_the_game() {
        let mut p =
            JostleParts { normal_x: 0.2779, normal_y: 0.0, normal_brake: 0.045, pushed_x: 0.2472, pushed_y: 0.0, pushed_brake: 0.1 };
        for (i, want) in [0.3801, 0.2351, 0.1429, 0.0979, 0.0529, 0.0079, 0.0, 0.0].into_iter().enumerate() {
            p.step();
            assert!((p.speed().0 - want).abs() < 2e-4, "frame {}: {:.4} against {want}", i + 1, p.speed().0);
        }
        let mut left = JostleParts { normal_x: -0.2779, normal_y: 0.0, normal_brake: 0.045, pushed_x: -0.2472, pushed_y: 0.0, pushed_brake: 0.1 };
        left.step();
        assert!((left.speed().0 + 0.3801).abs() < 2e-4);
    }

    /// A sped-up flight against the game: box run `push3-krool` (2026-11-15), K. Rool, no jostle, its plan's P line at f=1315.
    /// Every frame to 0.001 (sub-stepping the rest of a sped-up frame was 0.034 off in y on the first).
    #[test]
    fn sped_up_frames_match_the_game() {
        let launch = Launch {
            x: 17.5886,
            y: 2.9030,
            launch_x: 2.1694,
            launch_y: 1.8405,
            fall: -0.1785,
            gravity: 0.105,
            fall_cap: 1.7,
            ease: 0.008,
            gravity_after: 0.105,
            fall_cap_after: 1.7,
            speed_up: 1.58842,
            speed_up_max: 1.7,
            hitstun: 37.0,
            hitstun_left: 33.712,
            jostle_x: 0.0,
            jostle_y: 0.0,
            jostle_parts: None,
        };
        let game = [(20.9499, 5.2425), (24.0014, 7.1122), (26.7751, 8.5843), (29.2994, 9.7208), (31.2061, 10.4506), (33.0739, 11.0424),
                    (34.9028, 11.4963), (36.6928, 11.8121)];
        let flight = predict(&launch, game.len(), |_, _| None);
        for (i, (f, (gx, gy))) in flight.frames.iter().zip(game).enumerate() {
            assert!((f.x - gx).abs() < 1e-3 && (f.y - gy).abs() < 1e-3, "frame {}: {:.4},{:.4} against {gx},{gy}", i + 1, f.x, f.y);
        }
    }

    fn still(x: f32, y: f32) -> Launch {
        Launch {
            x,
            y,
            launch_x: 0.0,
            launch_y: 0.0,
            fall: 0.0,
            gravity: 0.087,
            fall_cap: 1.5,
            ease: 0.015,
            gravity_after: 0.087,
            fall_cap_after: 1.5,
            speed_up: 0.0,
            speed_up_max: 0.0,
            hitstun: 0.0,
            hitstun_left: 0.0,
            jostle_x: 0.0,
            jostle_y: 0.0,
            jostle_parts: None,
        }
    }

    #[test]
    fn jostle_drops_fast_to_its_limit_then_slowly() {
        // Logged after Zelda's forward tilt on 13.0.5: 0.9096, 0.7646, ..., 0.3296, 0.1944, 0.1494, ..., 0.0144, 0.
        let mut v = 0.9096;
        let mut seq = vec![];
        for _ in 0..10 {
            v = jostle_step(v);
            seq.push(v);
        }
        let want = [0.7646, 0.6196, 0.4746, 0.3296, 0.1944, 0.1494, 0.1044, 0.0594, 0.0144, 0.0];
        for (got, want) in seq.iter().zip(want) {
            assert!((got - want).abs() < 1e-3, "{seq:?}");
        }
        assert!(jostle_step(-0.3) < 0.0);
    }

    #[test]
    fn falls_with_gravity_to_its_cap() {
        let f = predict(&still(0.0, 100.0), 30, |_, _| None);
        assert!((f.frames[0].y - (100.0 - 0.087)).abs() < 1e-4);
        assert!((f.frames[1].y - (100.0 - 0.087 - 0.174)).abs() < 1e-4);
        let last = f.frames[29].y - f.frames[28].y;
        assert!((last + 1.5).abs() < 1e-4);
    }

    #[test]
    fn launch_speed_loses_the_decay_along_its_direction() {
        let mut l = still(0.0, 0.0);
        l.launch_x = 3.0;
        l.gravity = 0.0;
        let f = predict(&l, 2, |_, _| None);
        assert!((f.frames[0].x - (3.0 - 0.051)).abs() < 1e-5);
        assert!((f.frames[1].x - f.frames[0].x - (3.0 - 0.102)).abs() < 1e-5);
    }

    #[test]
    fn speed_up_ratio_matches_the_logged_flights() {
        // Logged on 13.0.5: M 2.9, H 49 -> 0.915452; M 6.0, H 88 -> 0.902597.
        assert!((speed_up_ratio(2.9, 49.0) - 0.915452).abs() < 1e-5);
        assert!((speed_up_ratio(6.0, 88.0) - 0.902597).abs() < 1e-5);
    }

    #[test]
    fn stops_at_the_first_contact() {
        let mut l = still(0.0, 1.0);
        l.fall = -1.5;
        let f = predict(&l, 30, |_, to| if to.y <= 0.0 { Some(Contact::Floor) } else { None });
        assert_eq!(f.contact, Some((1, Contact::Floor)));
        assert_eq!(f.frames.len(), 1);
    }
}
