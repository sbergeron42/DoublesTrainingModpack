//! The return's plan: when the partner jumps, which way it drifts and when it attacks, so a wanted hitbox meets a launched
//! target before any other box can, and sends it the way the move sends: ahead for a forward air, behind for a back air, away
//! from the partner for the neutral air's last hit, up or down for the up and down airs (step 6 of SSBU Reversing Agent
//! docs/DOUBLES_PRACTICE_PARTNER.md).
//!
//! Frames are counted from now, the frame the plan is made on, as the fighter hook sees them: offset d is frame now + d.
//! An input published now is applied (by the control call) on now + 1, and what it changes shows from the frame after
//! that: an input applied on offset t takes effect from offset t + 1. So:
//! - a jump applied on offset j shows its jump squat on j + 1..j + squat, and airborne frame n is offset j + squat + n;
//! - an attack applied on a frame starts (shows its frame 1) on the next, and its frame k is k - 1 frames later;
//! - a stick applied on a frame changes the speed the partner moves with from the next.
//!
//! Measured on 13.0.5 (Switch): a jump published on frame P shows in the squat on P + 2 and airborne on P + 5, an attack
//! published on P shows on P + 2.
//!
//! The target is a vertical capsule over its position (`Hurt`); a hitbox meets it when they overlap. The first attack frame
//! that meets the target decides the hit, and of the boxes meeting it then, the lowest id wins (the game's rule). The plan
//! is good if that box is a wanted one, the target is past its centre the way the move sends (ahead of it along the partner's
//! facing for a forward air, behind it for a back air; for a move that sends away from the partner, on your side of the partner),
//! and the hit replaces the target's launch. A move that sends up or down has no side to check.
//!
//! A hit during hitstun replaces the launch only if the hitstun it gives is more than what's left; otherwise the old launch
//! keeps its speed and is only bent a little (Switch, 13.0.5: 100 late hits with 21 frames of hitstun left, against 17 given,
//! kept going the way they were; 32 with 15 left, against 15.1 given, were sent back). The hitstun a hit gives is the
//! game's knockback formula times 0.4 (`hitstun`).

use crate::knockback::{self, Lr};

/// `probe::now()` with the feature `probe`, else 0 (TAIGA-1-US-21: host benches of the attack trial).
macro_rules! probe_now {
    () => {{
        #[cfg(feature = "probe")]
        {
            probe::now()
        }
        #[cfg(not(feature = "probe"))]
        {
            0u64
        }
    }};
}
/// Cycles since `t` into slot `i` (feature `probe`; nothing without it).
macro_rules! probe_since {
    ($i:expr, $t:expr) => {
        #[cfg(feature = "probe")]
        probe::add($i, probe::now().wrapping_sub($t));
        #[cfg(not(feature = "probe"))]
        let _ = $t;
    };
}
/// `n` into slot `i` (feature `probe`; nothing without it).
macro_rules! probe_count {
    ($i:expr, $n:expr) => {
        #[cfg(feature = "probe")]
        probe::add($i, $n as u64);
    };
}

/// One hitbox of an attack on one attack frame, as an offset from the attacker (forward along its facing, up).
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Hitbox {
    pub frame: u32,
    pub id: u32,
    pub forward: f32,
    pub up: f32,
    pub radius: f32,
    pub damage: f32,
    /// Knockback growth and base knockback.
    pub kbg: f32,
    pub bkb: f32,
    /// A capsule's other end, from (`forward`, `up`) the same way: (0, 0) for a circle.
    pub to: (f32, f32),
    /// Its depth (the world's z, relative to the fighter's), of (`forward`, `up`) and of the other end: the game's hits are 3D.
    /// Depth is minus the model's x facing right. Facing left, the game mirrors most fighters (depth stays) but turns some round
    /// (depth the other way: `Kit::depth_turns`, `box_depth`). A box with no depth sits in the fighter's own plane. (Switch 1,
    /// 2026-11-14: SSBU Reversing Agent docs/PARTNER_MOVE.md, "Depth"; the turned ones from the box's and PC's logs, 2026-11-17,
    /// docs/PARTNER_CAST.md.)
    pub depth: (f32, f32),
}

/// Air drift at full stick: speed builds by `accel` a frame up to `max`; with the stick let go it falls by `brake` a frame.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Drift {
    pub accel: f32,
    pub max: f32,
    pub brake: f32,
}

/// The target's hurtbox: a vertical capsule from `low` to `high` above its position, `radius` around.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Hurt {
    pub low: f32,
    pub high: f32,
    pub radius: f32,
}

/// A guess for a mid-weight like Mario tumbling, until hurtboxes are read from the game: between a core that measured 3-7
/// above his position at radius 2.5, and `HURT_ENVELOPE`.
pub const DEFAULT_HURT: Hurt = Hurt { low: 2.0, high: 9.0, radius: 4.0 };

/// One of a fighter's hurtboxes, relative to its position: a capsule from (ax, ay, az) to (bx, by, bz), radius r. The depths
/// (z) are the world's, relative to the fighter's own: minus its model's x, whichever way it faces. The game's hits are 3D: a
/// hurtbox reaching out in depth is further from a box than it looks side on (Switch 1, 2026-11-14: SSBU Reversing Agent
/// docs/PARTNER_MOVE.md, "Depth").
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Capsule {
    pub ax: f32,
    pub ay: f32,
    pub bx: f32,
    pub by: f32,
    pub r: f32,
    pub az: f32,
    pub bz: f32,
}

/// The launched target, as predicted from now.
#[derive(Clone, Copy, Debug)]
pub struct Target<'a> {
    /// Where it is on each offset from 1: `path[i]` on offset i + 1.
    pub path: &'a [(f32, f32)],
    /// The index in `path` it lands on, if it does.
    pub lands: Option<usize>,
    /// Where you are across: a move that sends away from the partner (`Sends::Away`) has to send it toward here.
    pub you_x: f32,
    /// Its hitstun left on each frame of `path`. Empty: not checked.
    pub stun: &'a [f32],
    /// Its percent now, and its weight.
    pub percent: f32,
    pub weight: f32,
    /// Its gravity (`air_accel_y`): how it falls between a multi-hit's holds (`held`). 0: not modelled.
    pub gravity: f32,
    /// Its real hurtboxes on each frame of `path`, where known. Elsewhere (and if empty) `hurt` stands in.
    pub shapes: &'a [Option<Vec<Capsule>>],
    pub hurt: Hurt,
    /// Added to each known hurtbox's radius: positive for a larger one, negative for a smaller one.
    pub grow: f32,
    /// Its jostle box on each frame of `path`, where known: (left, right, bottom, top) from its position, in the world. Empty: the
    /// push between it and the partner isn't modelled (`Jostle`).
    pub jostle: &'a [Option<[f32; 4]>],
}

/// The push between the partner and the target (jostle). The game pushes two fighters in the air apart while their jostle boxes
/// overlap: each its collision box widened by jostle_front ahead and jostle_back behind (13.0.5 `FUN_71006b4e80`), the collision box
/// being its six jostle bones' box but never less than `JOSTLE_MIN_HALF` either side of its position, from its position up. Both move
/// the same amount (`push_speed`). Not modelled, it left big targets 3.6 units further from Zelda at the hit than planned, and her
/// forward air's sweet spot took the hit planned for its late hit (Switch 1, 13.0.5, 2026-11-15: Donkey Kong 54 of 70). Exact against
/// the game's own boxes on the box (2026-11-15): SSBU Reversing Agent docs/PARTNER_JOSTLE.md.
///
/// The partner's boxes are (back, front, low, high) from its position along its facing, by frame: its jump motion's from the frame
/// it leaves the ground (`jump`), then its fall's (`fall`, which loops), its double jump's from the frame it shows (`double`), and
/// its attack's by game frame from 1 (`attack`). Empty tables: no push.
#[derive(Clone, Copy, Debug)]
pub struct Jostle<'a> {
    pub jump: &'a [[f32; 4]],
    pub fall: &'a [[f32; 4]],
    pub double: &'a [[f32; 4]],
    pub attack: &'a [[f32; 4]],
    /// The jump motion's frame on airborne frame 1: 0 from the ground; for a plan made in the air, the frame its motion was on then
    /// less the airborne frames since.
    pub jump_from: f32,
    /// The push speed each fighter already has when the plan is made, and which way it moves the partner (-1 or 1; 0 for none).
    pub speed_now: f32,
    pub way_now: f32,
    /// The arc's double jump (set by the planner for each arc it tries).
    pub double_on: u32,
}

pub const NO_JOSTLE: Jostle<'static> =
    Jostle { jump: &[], fall: &[], double: &[], attack: &[], jump_from: 0.0, speed_now: 0.0, way_now: 0.0, double_on: 0 };

/// The most each fighter is pushed in a frame (battle_object.prc jostle_weight_min_speed; both in the air, jostle_weight_mul_aa is 0,
/// so their weights don't share it out).
pub const JOSTLE_MAX_SPEED: f32 = 0.4;
/// common.prc jostle_brake: what a push loses each frame once the boxes stop overlapping, and what sets its speed (`push_speed`).
pub const JOSTLE_BRAKE: f32 = 0.045;
/// A collision box is never narrower than this either side of the fighter's position.
pub const JOSTLE_MIN_HALF: f32 = 2.0;
/// The most attack frames the push is followed through.
const PUSH_FRAMES: usize = 64;

/// The speed each fighter is pushed with into the next frame, from how much their jostle boxes overlap this frame (across, up) and
/// its push this frame: while they overlap, the speed that braking at `JOSTLE_BRAKE` a frame carries each half the overlap across,
/// sqrt(brake x overlap), up to `JOSTLE_MAX_SPEED`; otherwise the push less `JOSTLE_BRAKE`. On the box against the game's own boxes
/// (Donkey Kong, Jigglypuff, 2026-11-15): 122 of 140 pushed frames to 0.002; the rest a hit's frames, or one of the two on the ground
/// (no push).
pub fn push_speed(across: f32, up: f32, last: f32) -> f32 {
    if across > 0.0 && up > 0.0 {
        (JOSTLE_BRAKE * across).sqrt().min(JOSTLE_MAX_SPEED)
    } else {
        (last - JOSTLE_BRAKE).max(0.0)
    }
}

impl Jostle<'_> {
    fn on(&self) -> bool {
        !self.jump.is_empty() && !self.attack.is_empty()
    }

    /// The partner's box on airborne frame `n` before its attack, with its double jump showing on `double_on` (0 for none).
    fn air(&self, n: u32, double_on: u32) -> [f32; 4] {
        if double_on > 0 && n >= double_on && !self.double.is_empty() {
            return self.double[((n - double_on) as usize).min(self.double.len() - 1)];
        }
        let i = (self.jump_from + (n as f32 - 1.0)).max(0.0) as usize;
        if i < self.jump.len() || self.fall.is_empty() {
            self.jump[i.min(self.jump.len() - 1)]
        } else {
            self.fall[(i - self.jump.len()) % self.fall.len()]
        }
    }

    /// The partner's box on game frame `k` (from 1) of its attack.
    fn attack_box(&self, k: u32) -> [f32; 4] {
        self.attack[(k.max(1) as usize - 1).min(self.attack.len() - 1)]
    }
}

/// How far the push has moved the partner along x by a frame (signed; the target as far the other way), its speed coming into the
/// frame, and which way it pushes the partner now (-1 or 1; 0 before any push). The way is the side the partner's box is on, each
/// frame the boxes overlap: fighters that pass each other are pushed back the other way (box, 2026-11-21, the Tipman A/B on the
/// version 2 hurt files: in reps 1010 and 1014 the push went from -0.4 to +0.4 in a frame as Captain Falcon passed Cloud). Until
/// then it was the first contact's way for good, and both reps missed.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct Push {
    pub moved: f32,
    pub speed: f32,
    pub way: f32,
}

impl Push {
    /// How much further along x the partner sits from the target than the paths say: both fighters moved, opposite ways.
    fn shift(&self) -> f32 {
        2.0 * self.moved
    }

    /// The next frame's push, from this frame's boxes overlapping (the push on a frame comes from the frame before's boxes): the
    /// partner at (px, py) on its path, facing `lr`, with box `b`, and the target on frame `ti` of its path.
    fn step(self, b: [f32; 4], px: f32, py: f32, lr: f32, target: &Target, ti: usize) -> Push {
        let (Some(Some(t)), Some(&(tx, ty))) = (target.jostle.get(ti), target.path.get(ti)) else {
            let speed = push_speed(0.0, 0.0, self.speed);
            return Push { moved: self.moved + self.way * speed, speed, ..self };
        };
        let (zx, tx) = (px + self.moved, tx - self.moved);
        let (z0, z1) = if lr > 0.0 { (zx - b[0], zx + b[1]) } else { (zx - b[1], zx + b[0]) };
        let (t0, t1) = (tx + t[0], tx + t[1]);
        let (across, up) = (z1.min(t1) - z0.max(t0), (py + b[3]).min(ty + t[3]) - (py + b[2]).max(ty + t[2]));
        let speed = push_speed(across, up, self.speed);
        if speed <= 0.0 {
            return Push { speed: 0.0, ..self };
        }
        // Overlapping, the side it's on now; drifting apart after, the way it was going.
        let way = if across > 0.0 && up > 0.0 { if z0 + z1 >= t0 + t1 { 1.0 } else { -1.0 } } else if self.way != 0.0 { self.way } else { 1.0 };
        Push { moved: self.moved + way * speed, speed, way }
    }
}

/// The push before the attack, along an arc from airborne frame `path_from`: `out[i]` is the push coming into airborne frame
/// `path_from + i`. Empty if the push isn't modelled.
fn push_before(kit: &Kit, lr: f32, path: &[(f32, f32)], path_from: u32, path_offset: u32, double_on: u32, target: &Target, out: &mut Vec<Push>) {
    out.clear();
    if !kit.jostle.on() || target.jostle.is_empty() {
        return;
    }
    let mut p = Push { moved: kit.jostle.way_now * kit.jostle.speed_now, speed: kit.jostle.speed_now, way: kit.jostle.way_now };
    for (i, &(px, py)) in path.iter().enumerate() {
        out.push(p);
        let n = path_from + i as u32;
        let ti = (path_offset + i as u32) as usize - 1;
        p = p.step(kit.jostle.air(n, double_on), px, py, lr, target, ti);
    }
}

/// The hitstun a hitbox gives a target at this percent and weight: Ultimate's knockback formula, with the hit's damage
/// added first, times 0.4.
pub fn hitstun(b: &Hitbox, percent: f32, weight: f32) -> f32 {
    let p = percent + b.damage;
    let kb = ((p / 10.0 + p * b.damage / 20.0) * 200.0 / (weight + 100.0) * 1.4 + 18.0) * b.kbg / 100.0 + b.bkb;
    kb * 0.4
}

/// `hitstun` for a hold: with fixed knockback, the game's formula takes 1 + fkb / 2 in place of the percent's part
/// (`knockback::knockback`).
pub fn hold_stun(b: &Hitbox, h: &Hold, percent: f32, weight: f32) -> f32 {
    if h.fkb <= 0.0 {
        return hitstun(b, percent, weight);
    }
    let kb = ((1.0 + h.fkb / 2.0) * 200.0 / (weight + 100.0) * 1.4 + 18.0) * b.kbg / 100.0 + b.bkb;
    kb * 0.4
}

/// A plan whose wanted hit comes through a hold (`held`) is never more than this sure: the held target's flight between the hits is
/// modelled only roughly. Less than `THIN_MARGIN`, so Auto takes an aerial that lands without a hold first, and a plan without one
/// beats it from this up. On the box (test batch mh1, 2026-11-19), planned surer than plans without one, they took Captain Falcon's
/// neutral air from 6 hits of 10 to 1 and Zelda's from 4 to 2, while Pit's went from 1 to 9 and Lucas's from 0 to 10.
pub const HELD_MARGIN: f32 = 0.25;

/// A plan through a hold's margin, `m` its depth: under `HELD_MARGIN`, in the same order. Capped flat instead (test batch mh2), every
/// such plan tied and the soonest won over the deepest: Lucas's neutral air went from 10 hits of 10 to 7, Pit's from 9 to 7.
fn held_margin(m: f32) -> f32 {
    if m <= 0.0 {
        m
    } else {
        HELD_MARGIN * m / (m + 1.0)
    }
}

/// The speed a hold launches the target at, world x and y, for a partner facing `lr` with the target `side` of it (-1 or 1); None
/// for an autolink angle (365 to 368), which carries the target along with the partner.
fn hold_launch(b: &Hitbox, h: &Hold, lr: f32, side: f32, percent: f32, weight: f32) -> Option<(f32, f32)> {
    if (363..=368).contains(&h.angle) {
        return None;
    }
    let kb = hold_stun(b, h, percent, weight) / 0.4;
    let kh = knockback::HitBox { damage: b.damage, angle: h.angle, kbg: b.kbg, fkb: h.fkb, bkb: b.bkb, lr: h.lr };
    let (sin, cos) = knockback::launch_angle(&kh, kb, false).to_radians().sin_cos();
    let speed = kb * crate::knockback_data::COMMON.damage_speed_mul;
    Some((speed * cos * kh.direction(lr, side), speed * sin))
}

/// Recover an ordinary, unaccelerated launch from three future horizontal steps. Target paths
/// contain total velocity, not damage energy: horizontal decay identifies the launch direction;
/// the vertical difference then identifies the gravity energy. Reject speed-up/ambiguous paths.
fn hold_incoming(target: &Target, ti: usize) -> Option<((f32, f32), f32, f32)> {
    let p = target.path.get(ti..ti + 4)?;
    let x = [p[1].0 - p[0].0, p[2].0 - p[1].0, p[3].0 - p[2].0];
    let decay = crate::predict::LAUNCH_DECAY;
    let ux = (x[0] - x[1]) / decay;
    if ux.abs() < 0.05 || ux.abs() > 1.001 || ((x[1] - x[2]) / decay - ux).abs() > 0.01 {
        return None;
    }
    let speed = x[0] / ux;
    if speed <= 0.0 { return None; }
    let uy = (1.0 - ux * ux).max(0.0).sqrt();
    // Both signs are possible. Use only paths whose downward gravity energy disambiguates them.
    let dy = p[1].1 - p[0].1;
    let fall = speed * uy - dy;
    if fall < -0.01 || fall > FALL_FROM_HOLD_CAP || -speed * uy - dy >= 0.0 { return None; }
    let next_fall = (speed - decay) * uy - (p[2].1 - p[1].1);
    let capped = (next_fall - fall).abs() < 0.01;
    Some(((ux * (speed + decay), uy * (speed + decay)),
        if capped { fall.max(0.0) } else { (fall - target.gravity).max(0.0) },
        if capped { fall.max(0.0) } else { FALL_FROM_HOLD_CAP }))
}

fn hold_composed(now: (f32, f32), new: (f32, f32), given: f32) -> Option<(f32, f32)> {
    knockback::compose(now, &knockback::LaunchStart {
        knockback: given / 0.4, angle: 0.0, vx: new.0, vy: new.1, hitstun: given.floor(),
        tumble: false, gravity: 0.0, fall_cap: 0.0, speed_up_max: 0.0,
    })
}

/// A hit must give at least this many frames more hitstun than the target has left, so the prediction's error can't make it
/// fall short. Checked against the weakest wanted box on the frame: with real hurtboxes on the Switch, 31 hits with 18.41
/// frames left all kept the target's launch and 67 with 6.41 to 17.41 left all replaced it. That's the 17.94 frames boxes 1
/// and 2 give there, not box 3's 21.1.
pub const STUN_MARGIN: f32 = 0.5;
/// No hit is planned this close to the target's predicted landing (`Target::lands`, a path index): a hit on path frame `ti` is
/// planned only if `ti + LAND_MARGIN < lands`. It was 2 while the landing was predicted to within 2 frames (step 4; on the Switch
/// 8 of 12 hits planned within that missed, the target down first). With the flight from the game files the landing is exact: on
/// the PC lane (2026-11-23, every rep log, targets not hit) Fox came down on path frame `lands` in 481 of 483 reps and Donkey Kong
/// on `lands - 1` in 165 of 226 (on `lands` in the rest), so `lands - 2` is still in the air for every target. The game hits there:
/// 84 logged hits on `lands - 2`, 36 of them down tilts, and the margin of 2 kept the planner from 7 of Toon Link's down tilts
/// (PC lane dpC: the swept frame-10 hit on Fox at 15%, 2 frames before he lands), which it had only planned while its depth was
/// wrong. The outliers (Ganondorf's older m3n reps, landing 2 to 7 early; Zelda's multi-hit holds) were out of any margin's reach.
pub const LAND_MARGIN: usize = 1;

/// Which jumps the return may use (the Return Jump row).
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Jumps {
    /// A full hop from where it is, as before. Only if none reaches: a short hop, then a running start, then a full hop with a
    /// double jump, each tried only while nothing before it reaches, or only thinly (`THIN_MARGIN`).
    Auto,
    /// Full hops only, with a running start if one is needed.
    Full,
    Short,
    /// A full hop with a double jump, always.
    Double,
}

/// Whether the return fast falls (the Fast Fall row, apart from the Return Jump row: the user, 2026-11-21, "fast fall should be
/// separate entirely, like it's own setting"). Each jump the plan tries (full or short hop, a run or a dash back first, a slingshot,
/// a double jump) is tried with its fast falls as well, by this.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum FastFall {
    /// With and without: the plan's ranking picks.
    Auto,
    /// Only with a fast fall, where its jump can fast fall before it lands (the mod plans without one only if none lands well).
    Only,
    /// Never.
    Never,
}

/// Which way a hit sends the target, as the game decides it for the move's boxes.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Sends {
    /// The way the partner faces (`ATTACK_LR_CHECK_F`: the forward air).
    Ahead,
    /// Behind it (`ATTACK_LR_CHECK_B`: the back air).
    Behind,
    /// Away from the partner, to whichever side of it the target is (`ATTACK_LR_CHECK_POS` at angle 361: the neutral air's last
    /// hit). So the target has to be on your side of the partner.
    Away,
    /// Straight up, or down, whichever side it's on (the up air at 90, the down air at 270 and 275): no side to check.
    Up,
    Down,
    /// A grab: no launch of its own (the throw decides the way), but it takes the target only with the target's centre in front of
    /// the partner. On the PC lane (gr2, 2026-11-22) every missed grab of Captain Falcon's had the target 0.3 to 7 units behind his
    /// centre on the grab's frames, its hurtbox over the grab box, and every grab that took it had it 1 to 13 in front.
    Front,
}

/// The attack the partner returns with: its hitboxes, which of them are wanted, and which way a hit sends the target.
#[derive(Clone, Copy, Debug)]
pub struct Move<'a> {
    pub boxes: &'a [Hitbox],
    /// The wanted boxes do at least `wanted_from` and less than `wanted_below`: for the forward and back airs, the 4% late hit (0 to
    /// 10) or the 20% sweet spot (10 and up).
    pub wanted_from: f32,
    pub wanted_below: f32,
    pub sends: Sends,
    /// An aerial whose motion moves the fighter by its root bone (the motion's move flag in motion_list.bin): k frames after it
    /// shows, the partner is `root_up[k - 1]` higher and `root_along[k - 1]` further along its facing than its jump has it (the last
    /// for any later; nothing on its first frame). Empty for the rest. Snake's back air lifts him 6.1 by its 7th frame; Peach's moves
    /// her 8.9 back on its 7th, Pikachu's 6.7, Mario's 4.0 (box kit captures, exact; SSBU Reversing Agent docs/PARTNER_DI.md).
    pub root_up: &'a [f32],
    pub root_along: &'a [f32],
    /// Its boxes that hold the target in rather than launch it (`kit::KitBox::holds`): a multi-hit aerial's drag before its last
    /// hit, Pit's neutral air's 0.7% loop before the 4.5% on frame 25. Empty for a move without (Zelda's own data). A hold the
    /// planner doesn't want that meets the target first doesn't miss: it catches the target if it gives more hitstun than is
    /// left, and the last hit has to reach it where it's held; else the target flies on and the last hit has to meet it there
    /// (`attack_at`). 79 aerials of the cast have holds before their first launching box (SSBU Reversing Agent
    /// `.lab/partner/airs/runs/multi/survey.py`, 2026-11-19).
    pub holds: &'a [Hold],
    /// The boxes it chooses, by frame and id, sorted: of the boxes in its damage range, only these are wanted. Empty, every box in
    /// the range is. A meteor and a box that sends up can do the same damage (Captain Falcon's down air: 14% at 270 degrees on his
    /// foot, 14% at 361 on his leg), so the range can't tell them apart (`kit::Hit::split`). The hit-choice plan's choice of boxes
    /// (SSBU Reversing Agent docs/PARTNER_HIT_CHOICE.md, "The planner").
    pub chosen: &'a [(u32, u32)],
    /// Its wanted hit counts only after one of its holds met the target (`attack_at`'s `passed_hold`, or `held`): a "Full" hit
    /// of a separate-hit multi-hit (Captain Falcon's neutral air: the 4% kick, then the 6% hit), chosen in the hit-choice menu,
    /// where the 6% alone would land more easily (the user, 2026-11-20: "When I select Full Nair it only does the finished nair").
    pub through: bool,
    /// Require later hit windows to miss after the chosen hit. Its launch metadata must be in `holds`
    /// (wanted boxes there are not treated as unwanted holds). Off for ordinary move selection.
    pub then_clear: bool,
    /// Its boxes' depth facing left goes the other way from the fighter's (`Kit::depth_turns`): the moves a fighter's rule doesn't
    /// hold for (the kit's move line `depth_flip`: King K. Rool's neutral air turns, his ground moves don't; Peach's down smash).
    pub depth_flips: bool,
    /// An air special's own physics (TAIGA-1-US-31): its path is simulated from the partner's speed on the frame before it shows
    /// (`AirPhys::path`), its root added, in place of the jump's. None for an aerial.
    pub phys: Option<AirPhys>,
    /// An air special's B-reverse (`[0]`) and wavebounce (`[1]`) (TAIGA-1-US-31), each empty if the kit has none: the special's frame
    /// its momentum turns on, then the drift (along the facing it started with) the stick puts on from there, by frame (`AirPhys::
    /// path_flipped`). B-reversed it faces the other way from that frame; wavebounced it faces as it started.
    pub flips: [&'a [f32]; 2],
}

/// An air special's motion, fitted to the air specials capture (sp11: pressed rising in a short and a full hop, falling, and
/// drifting; SSBU Reversing Agent .lab/dtm/US-31/air_fit.py). From the speed it comes in at (along its facing `vx`, up `vy`): on
/// its frame 1 its vertical speed is max(m vy, lo), then each frame `g` less, falling no faster than `cap`; its speed along is mx vx,
/// `brake` less each frame (not below 0). Its root (`Move::root_up`, `root_along`, the special's frame k at index k - 1) is added
/// on. From frame `from` on (0: never) it moves by its own motion: frame k is where frame `from` - 1 was, plus the root at k.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct AirPhys {
    pub m: f32,
    pub lo: f32,
    pub g: f32,
    pub cap: f32,
    pub mx: f32,
    pub brake: f32,
    pub from: u32,
    /// It leaves the partner helpless (the capture saw FALL_SPECIAL, status 0x10): the planner takes it only where its path ends
    /// over the stage (`STAGE_X`), not off stage (TAIGA-1-US-31).
    pub helpless: bool,
}

/// The stage's floor either side of the partner, `[left, right]` as f32 bits, set by the mod at each takeoff (`set_stage_x`):
/// a helpless air special (`AirPhys::helpless`) whose path ends outside it isn't planned. Unbounded until set.
static STAGE_X: [core::sync::atomic::AtomicU32; 2] =
    [core::sync::atomic::AtomicU32::new(0xff80_0000), core::sync::atomic::AtomicU32::new(0x7f80_0000)];

pub fn set_stage_x(left: f32, right: f32) {
    STAGE_X[0].store(left.to_bits(), core::sync::atomic::Ordering::Relaxed);
    STAGE_X[1].store(right.to_bits(), core::sync::atomic::Ordering::Relaxed);
}

/// Whether `x` is over the stage's floor (`STAGE_X`).
pub fn over_stage(x: f32) -> bool {
    let at = |i: usize| f32::from_bits(STAGE_X[i].load(core::sync::atomic::Ordering::Relaxed));
    x >= at(0) && x <= at(1)
}

/// The most frames of an air special's path worked out (`AirPhys::path`).
pub const AIR_PHYS_FRAMES: usize = 64;

impl AirPhys {
    /// Its offsets (along its facing, up) on frames 1..=AIR_PHYS_FRAMES from where it was on the frame before frame 1, coming in at
    /// (vx, vy), with the move's root.
    pub fn path(&self, vx: f32, vy: f32, up: &[f32], along: &[f32]) -> [(f32, f32); AIR_PHYS_FRAMES] {
        self.path_flipped(vx, vy, up, along, 0, &[])
    }

    /// `path`, B-reversed (`flip` 1) or wavebounced (2) by `Move::flips` (`spec`: the frame it turns on, then the drift), the offsets
    /// still along the facing it started with. B-reversed, from that frame its momentum and its own motion go the other way;
    /// wavebounced, its momentum turns there and its own motion went the other way before it (the turnaround press). 0: as `path`.
    pub fn path_flipped(&self, vx: f32, vy: f32, up: &[f32], along: &[f32], flip: u8, spec: &[f32]) -> [(f32, f32); AIR_PHYS_FRAMES] {
        let root = |v: &[f32], k: usize| if v.is_empty() || k == 0 { 0.0 } else { v[(k - 1).min(v.len() - 1)] };
        let turn = if flip > 0 { spec.first().map_or(0, |&t| t as usize) } else { 0 };
        // The drift by frame from `turn` (`spec`: turn, vref, then the drift coming in at no speed across, then, if vref > 0, at
        // vref): in between in proportion to `vx` over vref (the stick's drift depends on the speed it turns with: sp11/sp12).
        let (vref, rest) = (spec.get(1).copied().unwrap_or(0.0), spec.get(2..).unwrap_or(&[]));
        let n = if vref > 0.0 { rest.len() / 2 } else { rest.len() };
        let drift = |k: usize| {
            if turn == 0 || n == 0 || k < turn {
                return 0.0;
            }
            let i = (k - turn).min(n - 1);
            if vref > 0.0 {
                rest[i] + (rest[n + i] - rest[i]) * vx / vref
            } else {
                rest[i]
            }
        };
        let mut out = [(0.0f32, 0.0f32); AIR_PHYS_FRAMES];
        let (mut x, mut y, mut sx, mut sy) = (0.0f32, 0.0f32, self.mx * vx, (self.m * vy).max(self.lo));
        let from = self.from as usize;
        for k in 1..=AIR_PHYS_FRAMES {
            sy = (sy - self.g).max(-self.cap);
            sx = sx.signum() * (sx.abs() - self.brake).max(0.0);
            let turned = turn > 0 && k >= turn;
            let own_sign = match flip {
                1 if turned => -1.0,
                2 if !turned => -1.0,
                _ => 1.0,
            };
            let momentum_sign = if turned { -1.0 } else { 1.0 };
            let (ix, iy) = if from > 0 && k >= from {
                // Its own motion: from frame `from` - 1's place, the root (frame `from` on, relative to that frame).
                let (pa, pu) = if k > from { (root(along, k - 1), root(up, k - 1)) } else { (0.0, 0.0) };
                (own_sign * (root(along, k) - pa), root(up, k) - pu)
            } else {
                (momentum_sign * sx + own_sign * (root(along, k) - root(along, k - 1)), sy + root(up, k) - root(up, k - 1))
            };
            x += ix;
            y += iy;
            out[k - 1] = (x + drift(k), y);
        }
        out
    }
}

/// Set for a test rep that asks for the up special jump-canceled out of a run (`jc=1`, TAIGA-1-US-31): `plan_ground` takes only
/// jump-cancel plans. Off in play.
pub static ONLY_JC: core::sync::atomic::AtomicBool = core::sync::atomic::AtomicBool::new(false);

/// Dealt over a box's damage in Training's doubles (the 1.05 the box reps read: Mario's air up special's 5% hold dealt 5.25).
pub const HOLD_DEALT: f32 = 1.05;

/// A box that holds the target (`Move::holds`), by its frame and id, with what its launch needs besides the box: its fixed
/// knockback (0 for none), angle and send mode.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Hold {
    pub frame: u32,
    pub id: u32,
    pub fkb: f32,
    pub angle: u32,
    pub lr: Lr,
}

impl Move<'_> {
    pub fn wants(&self, b: &Hitbox) -> bool {
        b.damage >= self.wanted_from
            && b.damage < self.wanted_below
            && (self.chosen.is_empty() || self.chosen.binary_search(&(b.frame, b.id)).is_ok())
    }

    /// The hold `b` is, if it's one the move doesn't want.
    pub fn unwanted_hold(&self, b: &Hitbox) -> Option<&Hold> {
        if self.wants(b) {
            return None;
        }
        self.holds.iter().find(|h| h.frame == b.frame && h.id == b.id)
    }

    /// The damage a hold deals and isn't the hit: below the wanted range, from a move that has holds. The mod waits past it for
    /// the last hit (`returns.rs`). Or above it, when it is one of the holds' own damage (TAIGA-1-US-31: Mario's air up special
    /// opens with a 5% fixed-knockback hold before its 3% launch, 5.25 dealt in 14 of 14 box reps).
    pub fn holds_with(&self, dealt: f32) -> bool {
        if self.holds.is_empty() {
            return false;
        }
        dealt < self.wanted_from
            || (dealt >= self.wanted_below
                && self.holds.iter().any(|h| {
                    self.boxes.iter().any(|b| b.frame == h.frame && b.id == h.id && b.damage > 0.0 && (dealt / b.damage - HOLD_DEALT).abs() < 0.2)
                }))
    }

    /// How far along its facing and how much higher its root has moved the partner `k` frames after the aerial showed.
    pub fn root_at(&self, k: u32) -> (f32, f32) {
        let at = |v: &[f32]| if k == 0 || v.is_empty() { 0.0 } else { v[(k as usize).min(v.len()) - 1] };
        (at(self.root_along), at(self.root_up))
    }

    /// The furthest its root moves the partner, any way.
    fn root_reach(&self) -> f32 {
        (1..=self.root_up.len().max(self.root_along.len()) as u32)
            .map(|k| {
                let (a, u) = self.root_at(k);
                (a * a + u * u).sqrt()
            })
            .fold(0.0, f32::max)
    }
}

/// The move and jump the partner returns with.
#[derive(Clone, Copy, Debug)]
pub struct Kit<'a> {
    /// The stage's floors an arc can land on (`land_on`), in the stage's coordinates: (y, x0, x1). Empty: it lands where its hop
    /// ends, back at its takeoff height (the Training stage). With floors, the hop goes on falling past its takeoff height (the
    /// mod adds the frames: `extend_fall`) until it meets one coming down (docs/PARTNER_PLATFORMS.md).
    pub floors: &'a [(f32, f32, f32)],
    pub jump_squat: u32,
    /// Height above takeoff on each airborne frame, from frame 1. It lands on the frame after the last.
    pub hop: &'a [f32],
    /// The same for a short hop.
    pub short_hop: &'a [f32],
    /// A double jump: on the frame it shows the partner still moves as before; from the next it rises `double_rise`, then
    /// `air_gravity` less each frame, falling no faster than `fall_cap`. On its first frame its speed across is set to
    /// `double_speed` along the stick, and drift goes on from the next.
    pub double_rise: f32,
    pub air_gravity: f32,
    pub double_speed: f32,
    /// The drift's acceleration once the double jump shows (the stick held all the way): the fighter's usual one, except for those
    /// with several midair jumps (`fighter_jump_aerial_type_fly`), whose is air_accel_x_mul x 0.8 + air_accel_x_add (Switch 1,
    /// 13.0.5, 2026-11-12: Kirby, Jigglypuff, Meta Knight, Ridley).
    pub double_accel: f32,
    /// The earliest airborne frame of a full hop, and of a short hop, its double jump may show on: the jump button has to be let
    /// go of for a frame first.
    pub double_after_full: u32,
    pub double_after_short: u32,
    pub allow: Jumps,
    pub attack: Move<'a>,
    /// The partner's jostle boxes, for the push between it and the target (`NO_JOSTLE`: not modelled).
    pub jostle: Jostle<'a>,
    pub drift: Drift,
    /// An attack starting early in the jump cuts its rise short: `(a, v)` means an attack showing on airborne frame a
    /// rises v on the next frame, then `gravity` less each frame, falling no faster than `fall_cap`. An attack starting
    /// after every `a` here leaves `hop` as it is.
    pub cut_rise: &'a [(u32, f32)],
    pub gravity: f32,
    pub fall_cap: f32,
    /// The slingshot (`Step::Sling`, `sling_takeoff`): how far she can run the way she faces before turning around to the plan's facing
    /// (0: no slingshot, the default; the mod sets it). Her run's turn: the speed it loses on its first frame (`run_turn_brake`), and
    /// its speed on its second, when her facing flips (`run_turn_speed`); 0 for a fighter not measured. The fewest frames of run
    /// before the stick goes back, so the run's turn is a run's and not a dash's (`sling_min_run`).
    pub sling_room: f32,
    pub run_turn_brake: f32,
    pub run_turn_speed: f32,
    pub sling_min_run: u32,
    /// The earliest airborne frame an attack may show on, and in a short hop.
    pub first_attack: u32,
    pub short_first_attack: u32,
    /// On the ground with the stick let go, speed falls by this much a frame.
    pub ground_brake: f32,
    /// How much of its speed along the ground a jump with the stick neutral keeps as it leaves the ground.
    pub jump_keeps: f32,
    /// How much more speed the first frame of a turn around loses.
    pub turn_brake: f32,
    /// A dash: the speed it starts at and how many frames it keeps it, then it goes to `run_speed`: down by `ground_brake` a frame,
    /// or, for a fighter whose run is faster than its dash, up by `run_accel` a frame (with the stick held all the way; Switch,
    /// 13.0.5: Fox's dash went 2.09, then 2.256 and 2.402, his run_accel_add + run_accel_mul being 0.1662).
    pub dash_speed: f32,
    pub dash_holds: u32,
    pub run_speed: f32,
    pub run_accel: f32,
    /// How many frames later a dash the other way gets moving: it turns the partner around, from the same frame.
    pub turn_dash_lag: u32,
    /// Milestone 3's ground movement (`ground_path`, `ground_starts`), each from the fighter's own files (the agent repo's
    /// `.lab/partner/hurtfiles/cast_ground_move.py`; checked frame for frame on 12 fighters' ground captures, 2026-11-18): how many
    /// frames a held dash lasts before the run (its game_dash enables DASH_TO_RUN on the next), the same for a dash back from
    /// standing (game_turndash), how many frames a dash let go stays a dash (its motion's length less 1) and a dash back (the
    /// turn_dash motion's), how many a standing turn lasts (the turn motion's less 1), and a let-go dash's brake a frame from its
    /// frame `dash_brake_from` (ground_brake before it): ground_brake, or Sonic's twice it (his param_private dash_brake_mul) from
    /// the frame after his game_dash turns on FIGHTER_SONIC_STATUS_DASH_FLAG_BRAKE_INCREASE, 15.
    pub dash_run: u32,
    pub turn_dash_run: u32,
    pub dash_len: u32,
    pub turn_dash_len: u32,
    pub turn_len: u32,
    /// Whether ground plans may start with a dash dance or a fox trot (`ground_leads`).
    pub lead_dashes: bool,
    /// The part of `run_accel` the stick scales (fighter_param run_accel_mul; the rest is run_accel_add): a dash held at part stick
    /// s accelerates by run_accel - run_accel_stick x (1 - s) toward run_speed x s (`with_stick`). 0: unknown, no part-stick plans.
    pub run_accel_stick: f32,
    pub dash_brake: f32,
    pub dash_brake_from: u32,
    /// A run that isn't `held_run_step`'s (milestone 3, from the fighter's ground capture: `ground_path`): its speeds on its first
    /// frames (empty: the step's), then the speed it holds (`run_hold`; 0: the table's last), or Sonic's climb from there, the share
    /// of the way to `run_speed` it closes each frame (`run_lerp`; 0: none).
    pub run_start: &'a [f32],
    pub run_hold: f32,
    pub run_lerp: f32,
    /// The run's turnaround (TURN_RUN, `plan_ground`'s run-turn tilts): the captured run's speed, then how far each of the turn's
    /// `TURN_RUN_FRAMES` frames moves along the run's way (the tilt pressed on its second frame, so turned), then optionally how far
    /// the up tilt's first frame moves and the down tilt's (without them, the last turn frame less `ground_brake`). Empty: none planned.
    pub turn_run: &'a [f32],
    /// The same for the forward tilt (`GroundMotion::reverses`), whose stick points ahead through the turnaround: on the frame after
    /// the press it slows Captain Falcon 0.041 more than the neutral stick of the up and down tilts (Mario 0.0025, Fox none). Its
    /// optional value after the frames is the forward tilt's first frame.
    pub turn_run_f: &'a [f32],
    /// The walk (milestone 3, `ground_walk_path`): its speed on each frame it moves, from the walk's second, with the stick just under
    /// the dash's for 2 frames and then full (`WALK_FIRST_STICK`; the ground capture's gm_walk_opt3, 2026-11-20); empty: no walk
    /// planned. A captured table: Mario's follows his walk animations, past his walk_speed_max (1.41 against 1.155).
    pub walk: &'a [f32],
    /// Fast fall (`with_fast_fall`): the speed it falls at once it fast falls, its fighter_param dive_speed_y (1.6 times its fall
    /// speed), or 0 for none: not planned, or already fast falling.
    pub dive_speed: f32,
    /// Whether its plans fast fall (`FastFall`).
    pub fast_fall: FastFall,
    /// How much higher the partner is from an aerial's first frame on than its jump would have it, by the airborne frame the aerial
    /// shows on (from 1; the last value for any later): empty for none. The fighters whose jump runs with the ground correct kind
    /// AIR_TRANS: Captain Falcon (3.1 from airborne frame 3 on, for every aerial), Richter, Simon, Link and Kazuya, each from its jump
    /// animation's root height (box and Switch 1 captures, 2026-11-16/17: SSBU Reversing Agent docs/PARTNER_DI.md). Not modelled,
    /// Falcon's up air passed over Cloud DI'd in, 0.5 to 0.9 units clear, where the plan had 1.4 to 1.9 to spare. Only before a
    /// double jump: after one, `double_anim.root` stands in for it (`double_shown`).
    pub aerial_rise: &'a [f32],
    /// A double jump its animation moves, or one that keeps AIR_TRANS (`DoubleAnim`; `NO_DOUBLE_ANIM` for neither).
    pub double_anim: DoubleAnim<'a>,
    /// The airborne frame the double jump these heights (`hop`) have showed on, 0 for none, and whether it was the back one (the
    /// stick held against the facing): set by the planner for a plan with a double jump, and by the mod once one is pressed.
    pub double_shown: u32,
    pub double_back: bool,
    /// Whether the game turns this fighter round when it faces left, rather than mirroring it, so its boxes' depth is the other way
    /// then (`box_depth`). Facing left in the milestone 2 sweep, the logged box depth of Fox, Falco, Ike, Lucario, Link, Young
    /// Link, Zero Suit Samus, Marth, Roy, Chrom, Lucina, Ganondorf and Sheik was minus the kit's (mean error 0.04 to 0.36 that way),
    /// and Ganondorf's forward air missed Fox 22 times in 30 for it (2026-11-17, SSBU Reversing Agent docs/PARTNER_CAST.md).
    pub depth_turns: bool,
    /// Where to note what this plan compared your position and its run room against (`Track`, TAIGA-1-US-42); None: nowhere.
    pub track: Option<&'a Track>,
}

/// TAIGA-1-US-42: what plans compared two inputs against that drift a little every frame of the hitlag, so a plan made with one
/// value of them is known to be the same plan with another.
/// - Your position (`Target::you_x`) is read only as which side of a target x you are (`signum(you_x - tx)`: `attack_at`,
///   `held`). The same side of every x compared: the same plan.
/// - The run room (`Partner::Moving` / `Running`'s `run_room`) is read only as `run_room > 0` (`steps`) and, for each run tried,
///   whether the run goes further than it (`plan_with_at`). The same answer to each: the same plan.
///
/// Each run room is kept by its value (a search's places have their own rooms). Zeros and values that aren't finite are left
/// `unsure` (no other value is taken). Specials' `first_contact` reads `you_x` without a kit: special plans aren't noted, so a
/// track is only for plans that make none (the early return and pre-positioning searches).
#[derive(Debug, Default)]
pub struct Track {
    you: std::sync::Mutex<Option<Span>>,
    rooms: std::sync::Mutex<Vec<(u32, Span)>>,
    unsure: std::sync::atomic::AtomicBool,
}

/// A value's allowed range: at least `lo`, below `hi`.
#[derive(Clone, Copy, Debug)]
struct Span {
    lo: f32,
    hi: f32,
}

impl Span {
    const ANY: Span = Span { lo: f32::NEG_INFINITY, hi: f32::INFINITY };
    fn holds(&self, v: f32) -> bool {
        v.is_finite() && v >= self.lo && v < self.hi
    }
}

/// The least positive f32: `v >= TINY` is `v > 0`, `v < TINY` is `v <= 0`.
const TINY: f32 = f32::from_bits(1);

impl Track {
    fn unsure(&self) {
        self.unsure.store(true, std::sync::atomic::Ordering::Relaxed);
    }

    /// A plan read `signum(you_x - tx)`: +1 is `you_x >= tx` for finite values that aren't both zero.
    pub fn you(&self, you_x: f32, tx: f32) {
        if !you_x.is_finite() || !tx.is_finite() || tx == 0.0 || you_x == 0.0 {
            return self.unsure();
        }
        let Ok(mut b) = self.you.lock() else { return self.unsure() };
        let b = b.get_or_insert(Span::ANY);
        if you_x - tx >= 0.0 {
            b.lo = b.lo.max(tx);
        } else {
            b.hi = b.hi.min(tx);
        }
    }

    fn room_bound(&self, room: f32, f: impl FnOnce(&mut Span)) {
        if !room.is_finite() {
            return self.unsure();
        }
        let Ok(mut rooms) = self.rooms.lock() else { return self.unsure() };
        let bits = room.to_bits();
        match rooms.iter_mut().find(|(b, _)| *b == bits) {
            Some((_, b)) => f(b),
            None => {
                let mut b = Span::ANY;
                f(&mut b);
                rooms.push((bits, b));
            }
        }
    }

    /// A plan read `room > 0`.
    pub fn room_positive(&self, room: f32) {
        self.room_bound(room, |b| if room > 0.0 { b.lo = b.lo.max(TINY) } else { b.hi = b.hi.min(TINY) });
    }

    /// A plan read whether a run of `d` goes further than `room` (`d > room`).
    pub fn room_run(&self, room: f32, d: f32) {
        if !d.is_finite() {
            return self.unsure();
        }
        self.room_bound(room, |b| if d > room { b.hi = b.hi.min(d) } else { b.lo = b.lo.max(d) });
    }

    /// Whether every comparison noted comes out the same with your position `you_now` and each run room's value now (`rooms`: the
    /// value the plans were made with, and now). A room the plans read that isn't in `rooms`, or is there with two different values
    /// now, fails.
    pub fn holds(&self, you_now: f32, rooms: &[(f32, f32)]) -> bool {
        if self.unsure.load(std::sync::atomic::Ordering::Relaxed) {
            return false;
        }
        let (Ok(you), Ok(noted)) = (self.you.lock(), self.rooms.lock()) else { return false };
        if let Some(b) = *you {
            if !b.holds(you_now) {
                return false;
            }
        }
        noted.iter().all(|&(bits, b)| {
            let mut now = rooms.iter().filter(|(then, _)| then.to_bits() == bits).map(|&(_, now)| now.to_bits());
            match now.next() {
                Some(v) => now.all(|w| w == v) && b.holds(f32::from_bits(v)),
                None => false,
            }
        })
    }

    /// How many bounds were noted (your position's, rooms'), for the log.
    pub fn size(&self) -> (usize, usize) {
        (self.you.lock().map_or(0, |y| y.is_some() as usize), self.rooms.lock().map_or(0, |r| r.len()))
    }
}

/// What a fighter's double jump animation does that its params don't (box captures, build djcap, 2026-11-17: SSBU Reversing Agent
/// docs/PARTNER_DI.md). Each list is forward, then back (`[f]`, `[b]`, by `Kit::double_back`), from the kit's move line.
#[derive(Clone, Copy, Debug)]
pub struct DoubleAnim<'a> {
    /// Moved by its animation (Kazuya, Ness, Lucas, Mewtwo, Sora): on the frame it shows the partner still moves as its jump had it;
    /// k frames later it's `up[k - 1]` above that, and `along[k - 1]` further along its facing on top of its drift (empty: none).
    /// After the list it falls from the last frame's speed. Exact to 0.0006 against the captures.
    pub up: [&'a [f32]; 2],
    pub along: [&'a [f32]; 2],
    /// Kazuya: his jump is AIR_TRANS and his double jump isn't, so on the frame it shows it lifts him by `Kit::aerial_rise` for that
    /// frame, as an aerial would.
    pub lift: bool,
    /// Kazuya: an aerial during his double jump stops the animation's rise and sets his speed up to this, gravity less from the next
    /// frame (2.1325 however far into it). 0: an aerial leaves the double jump going, as everyone else's does.
    pub air_vy: f32,
    /// Keeps AIR_TRANS (Captain Falcon's back one, Richter's, Simon's, Link's forward one): an aerial showing k frames after the double
    /// jump does lifts the partner by `root[k]` (the last for any later) from its first frame, and the jump's `aerial_rise` doesn't
    /// apply. Empty: an aerial after it doesn't lift.
    pub root: [&'a [f32]; 2],
}

pub const NO_DOUBLE_ANIM: DoubleAnim<'static> = DoubleAnim { up: [&[], &[]], along: [&[], &[]], lift: false, air_vy: 0.0, root: [&[], &[]] };

impl<'a> DoubleAnim<'a> {
    fn pick(lists: [&'a [f32]; 2], back: bool) -> &'a [f32] {
        lists[back as usize]
    }
}

/// The rises an aerial may have from the partner's jump (`aerial_rise`), or after its double jump (`DoubleAnim::root`).
fn rises<'a>(kit: &Kit<'a>) -> &'a [f32] {
    if kit.double_shown > 0 {
        DoubleAnim::pick(kit.double_anim.root, kit.double_back)
    } else {
        kit.aerial_rise
    }
}

/// How far along its facing the double jump's animation has carried the partner by airborne frame `n` (0 before it shows).
fn double_along(kit: &Kit, n: u32) -> f32 {
    let along = DoubleAnim::pick(kit.double_anim.along, kit.double_back);
    let k = n.saturating_sub(kit.double_shown) as usize;
    if kit.double_shown == 0 || k == 0 || along.is_empty() {
        0.0
    } else {
        along[k.min(along.len()) - 1]
    }
}

/// Moves `path` (airborne frame `from` first) by how far the double jump's animation carries the partner past where it was on
/// frame `from - 1` (`DoubleAnim::along`).
fn add_double_along(kit: &Kit, lr: f32, from: u32, path: &mut [(f32, f32)]) {
    if kit.double_shown == 0 || DoubleAnim::pick(kit.double_anim.along, kit.double_back).is_empty() {
        return;
    }
    let was = double_along(kit, from.saturating_sub(1));
    for (i, p) in path.iter_mut().enumerate() {
        p.0 += lr * (double_along(kit, from + i as u32) - was);
    }
}

/// How far a fighter rises in `m` frames from a speed up of `v0` (the first of them moving `v0 - gravity`), falling no faster than
/// `fall_cap`.
fn rise_in(v0: f32, gravity: f32, fall_cap: f32, m: u32) -> f32 {
    let (mut y, mut v) = (0.0, v0);
    for _ in 0..m {
        v = fall_step(v, gravity, fall_cap);
        y += v;
    }
    y
}

/// `Kit::aerial_rise` for an aerial showing on airborne frame `attack_on`; after a double jump, `DoubleAnim::root`.
fn aerial_rise(kit: &Kit, attack_on: u32) -> f32 {
    if kit.double_shown > 0 {
        let root = DoubleAnim::pick(kit.double_anim.root, kit.double_back);
        return match root.len() {
            0 => 0.0,
            n => root[(attack_on.saturating_sub(kit.double_shown) as usize).min(n - 1)],
        };
    }
    match kit.aerial_rise.len() {
        0 => 0.0,
        n => kit.aerial_rise[(attack_on.max(1) as usize - 1).min(n - 1)],
    }
}

/// Where the partner is when the plan is made.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Partner {
    /// On the ground and not jumping yet.
    Standing { x: f32, y: f32 },
    /// The same, moving along the ground at `vx`: walking, turning, or sliding to a stop. The stick goes neutral with the first
    /// input, so it slows down from then on. `turning` is that it turns around first, which the plan's facing already allows for.
    /// `run_room` is how far along its facing it can run from here (see `run_takeoff`): 0 if it can't dash, and short of any fighter
    /// on the ground in the way.
    Moving { x: f32, y: f32, vx: f32, turning: bool, run_room: f32 },
    /// In the jump: `airborne` is the airborne frame shown now, `x` and `vx` as of it, `base_y` where it left the ground.
    /// `stick_now` is the stick already applied for the next frame. `attacking_since` is the airborne frame its attack
    /// started on, if it has. `double_from` is the earliest airborne frame a double jump could show on, or 0 if it has none left.
    /// `double_near` is the one planned before, if any: planning again, only double jumps within `DOUBLE_NEAR` of it are tried.
    Airborne { x: f32, vx: f32, airborne: u32, base_y: f32, stick_now: i8, attacking_since: Option<u32>, double_from: u32, double_near: u32 },
    /// Dashing or running along its facing with the stick held (2026-11-21, the user: the planner "should most definitely be able to
    /// act out of starting positions more than standing or walking, especially since dashing is so ubiquitous"): `t` frames into
    /// `run_takeoff`'s run as a dash from standing would be (`run_frame_for`, by its speed now). It runs on `k` more frames and
    /// jumps (`Step::Run`, full or short hop), as far as `run_room` lets it.
    Running { x: f32, y: f32, t: u32, run_room: f32 },
}

/// Where a run held from standing (`run_takeoff`'s frames, no dash back) has taken the partner by frame `t`, and its speed then.
pub fn run_held(kit: &Kit, t: u32) -> (f32, f32) {
    let (mut x, mut speed) = (0.0f32, 0.0f32);
    for f in 0..=t as i64 {
        if f < 2 {
            continue;
        }
        if f == 2 {
            speed = kit.dash_speed;
            continue;
        }
        if f > 2 + kit.dash_holds as i64 {
            speed = held_run_step(kit, speed);
        }
        x += speed;
    }
    (x, speed)
}

/// Where a partner dashing or running is in a run held from standing (`run_held`, `Partner::Running`): in its dash, frame `n` of the
/// dash (from 1, the frame it shows) is the run's frame n + 1 (a dash shows on t = 2); in its run, the frame past the dash whose speed is
/// nearest `speed` (the dash holds one speed for its first frames, so speed alone can't place it there).
pub fn run_frame_for(kit: &Kit, speed: f32, dash_frame: Option<u32>) -> u32 {
    if let Some(n) = dash_frame {
        return n.max(1) + 1;
    }
    let first = 3 + kit.dash_holds;
    (first..=MAX_RUN + 40).min_by(|&a, &b| (run_held(kit, a).1 - speed).abs().total_cmp(&(run_held(kit, b).1 - speed).abs())).unwrap_or(first)
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Plan {
    /// Offset the jump's input is applied on (0 when already airborne).
    pub jump_on: u32,
    /// Frames of full stick along the facing just before the jump, or 0 to jump from where it is.
    pub run: u32,
    /// A short hop, not a full hop.
    pub short: bool,
    /// The airborne frame its double jump shows on, or 0 for none.
    pub double_on: u32,
    /// The airborne frame its fast fall shows on (`with_fast_fall`), or 0 for none.
    pub fast_fall_on: u32,
    /// Stick held through the jump, in world x: -1, 0 or 1. Standing, it's neutral until airborne frame `STICK_FROM`.
    pub stick: i8,
    /// Airborne frame the attack's frame 1 shows on.
    pub attack_on: u32,
    /// Offset of the planned hit, and its attack frame.
    pub hit_on: u32,
    pub hit_frame: u32,
    /// How safe the hit is, in units: the least of how deep the box reaches in, how far the target is ahead of its centre,
    /// and how far a stronger box stays clear. Negative for a predicted miss: how far it stays out.
    pub margin: f32,
    /// Whether it's still a good hit with the target's hurtbox as large as `HURT_ENVELOPE`, and as small as `HURT_CORE`.
    /// Only worked out for the plan chosen and those it was compared with: elsewhere they may read false.
    pub robust: bool,
    pub deep: bool,
    /// A slingshot (`Step::Sling`): the jump this many frames after the stick goes back (1 to `SLING_MAX_FLICK`), from a run of `run`
    /// frames the other way from her facing in the plan; 0 for none.
    pub sling: u32,
    /// An air special B-reversed (1) or wavebounced (2) (`Move::flips`, TAIGA-1-US-31); 0 for none.
    pub flip: u8,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Miss {
    /// The target lands before the attack could reach it, by this many frames at best.
    TooLate(u32),
    /// The target stays out of reach, by this many units at best.
    OutOfReach(f32),
    /// Only an unwanted (stronger) hitbox can meet it first.
    WrongHitbox,
    /// A wanted box can meet it, but it wouldn't send the target back: the target is behind the box's centre, or has more
    /// hitstun left than the hit gives, so it keeps its launch.
    WrongWay,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Planned {
    pub plan: Plan,
    /// None when the plan reaches; otherwise the closest attempt and why it misses.
    pub miss: Option<Miss>,
}

/// Plans that still make a good hit with the target's hurtbox as large as this are preferred (`robust`): its first contact
/// is still a wanted box, ahead, that replaces the launch. A tumbling fighter's hurtbox turns as it spins. Mario tumbling on
/// the Switch, each pair at the same spot within 0.05 units, so the difference is how he was turned:
/// - box 3 missed him with its edge 10.9 above his position, and the sweet spot hit him with its edge 13.6 above;
/// - the sweet spot hit him with its centre 7.55 to the side at the height of his position: he reached 5.3 sideways.
///
/// Requiring a hit on a small core as well (3-7 above, radius 2.5) left almost no plans; `HURT_CORE` is between that and
/// `DEFAULT_HURT`. Plans good with both are preferred (`deep`), then with the envelope only.
pub const HURT_ENVELOPE: Hurt = Hurt { low: 0.0, high: 10.0, radius: 6.5 };
/// Switch: with a plan good for `DEFAULT_HURT` but not this, 14 of 100 reps missed Mario by a hair (2026-11-07, s7).
pub const HURT_CORE: Hurt = Hurt { low: 2.5, high: 8.0, radius: 3.0 };
/// Where the target's real hurtboxes are known, the robustness checks grow and shrink each by this much instead: the
/// error in its predicted position, about 0.15 units at +20 frames (step 4), with room to spare.
pub const SHAPE_SLACK: f32 = 0.4;
/// Plans with at least this much margin are preferred to sooner ones: on the Switch the same return with 0.07 units of
/// margin missed 15 of 100 times, with 0.64 none of 100 (both good with `HURT_ENVELOPE`, not with `HURT_CORE`).
pub const WANTED_MARGIN: f32 = 1.0;
/// A chosen hit's earlier unwanted boxes (`attack_at`): their clearance counts at this much, so a plan whose earlier sweep passes
/// within twice the preferred margin of the target ranks below one that keeps it clear.
pub const CHOSEN_EARLY_WEIGHT: f32 = 0.5;
/// A chosen hit's plan is the surest one, not the soonest that clears `WANTED_MARGIN` (`plan_with`'s rank), and the search goes on
/// through the later steps until one has this much margin. PC audit hc6 (2026-11-21, Captain Falcon's Tipman on Cloud, rep 3): a
/// forward short hop with a fast fall at 1.24 stopped the search before the dash back's turned short hop (2.95 on hc5), and missed.
pub const CHOSEN_ENOUGH: f32 = 2.0;
/// A plan with less margin than this is thin: the later steps (a run first, a double jump) are still tried, and one with more margin
/// wins. On the box under DI (2026-11-16, Captain Falcon on Cloud, DI Out: SSBU Reversing Agent docs/PARTNER_DI.md) the starts left
/// 0.03 to 0.21 units all missed and those with 0.40 or more hit; on the Switch 0.07 missed 15 of 100 (`WANTED_MARGIN`). Not
/// `WANTED_MARGIN` itself: a full hop with 0.57 would give way to a double jump hitting 40 frames later.
pub const THIN_MARGIN: f32 = 0.3;
/// Past a thin plan, the later steps are only started while the search has made fewer arcs than this: a bound on the planning frame
/// that's the same on the Switch as on the box. With none, Captain Falcon's thin plans against Cloud DI'd out took 16 ms on the box
/// going through every step, and none bettered them (2026-11-16, SSBU Reversing Agent docs/PARTNER_DI.md). A plain hop's search makes
/// about 140 (46 jump frames, 3 sticks).
pub const THIN_ARCS: u32 = 300;
/// How many frames past the earliest one a standing partner may wait before jumping.
pub const MAX_WAIT: u32 = 45;
/// Standing, the stick stays neutral through the jump squat and the first airborne frame: a jump takes speed from the
/// stick as it starts, which the hop table doesn't have. Drift starts on this airborne frame.
pub const STICK_FROM: u32 = 2;
const STICKS: [i8; 3] = [0, -1, 1];
/// The most frames of running planned. A run is only looked for when jumping from where it is can't reach, or only thinly.
pub const MAX_RUN: u32 = 30;
/// How many frames past `plan_steps_after`'s `not_before` its run's jump may come.
pub const AFTER_WAIT: u32 = 6;
/// Below this speed along the ground it counts as standing, and can dash.
const STANDING_SPEED: f32 = 0.05;
/// A double jump from the ground is only planned with the jump straight away: it can wait in the air instead, and each frame of
/// waiting on the ground would cost as much again as the rest of the plan.
const DOUBLE_WAIT: u32 = 0;
/// Planning again in the air with a double jump already planned, only double jumps this many frames either side of it are tried:
/// trying every one cost 0.7 to 0.9 ms a frame on the Switch (2026-11-10), over the 0.2 ms a frame the mod may add.
pub const DOUBLE_NEAR: u32 = 3;

/// Fast fall: frames after the top of the jump (its highest frame) the earliest one moves at the dive speed. The flick down has to
/// show on a frame it's falling on, the first one after the top at the soonest, and the dive moves it from the frame after the flick
/// shows (box kit move pass, 2026-11-16, items ff_*: Captain Falcon, Mario, Fox, Zelda, Jigglypuff, Bowser, Meta Knight, Pikachu; a
/// flick before the top is ignored, and so is the stick held down from before it unless the top comes within two frames: SSBU
/// Reversing Agent docs/PARTNER_DI.md).
pub const FF_AFTER_TOP: u32 = 2;
/// The fast falls tried, as frames after the first one possible, each only with a jump within `FF_WAIT` frames of the earliest: a
/// later jump comes down later anyway. With every jump frame and 4 fast falls, Captain Falcon's plans against Cloud DI'd out took 20
/// ms on the box, the fast falls 3/4 of it (2026-11-16, SSBU Reversing Agent docs/PARTNER_DI.md).
const FF_TRIES: [u32; 3] = [0, 3, 6];
const FF_WAIT: u32 = 8;

/// The first airborne frame a fast fall may show on in a jump with these heights (one a frame, from airborne frame 1), or 0 if it
/// never falls before it lands.
pub fn fast_fall_from(heights: &[f32]) -> u32 {
    match heights.windows(2).position(|w| w[1] < w[0]) {
        Some(i) => i as u32 + 1 + FF_AFTER_TOP,
        None => 0,
    }
}

/// The heights of a jump that fast falls from airborne frame `d`: `base` up to `d`, then down `dive_speed` a frame until below
/// where it left the ground (or, for a fall that began in the air, below the lowest of `base`), as `with_double`.
pub fn with_fast_fall(kit: &Kit, base: &[f32], d: u32, out: &mut Vec<f32>) {
    out.clear();
    let d = d as usize;
    if d < 2 || d > base.len() || kit.dive_speed <= 0.0 {
        out.extend_from_slice(base);
        return;
    }
    out.extend_from_slice(&base[..d - 1]);
    let floor = base.last().copied().unwrap_or(0.0).min(0.0);
    let mut y = base[d - 2];
    while out.len() < 400 {
        y -= kit.dive_speed;
        if y < floor {
            break;
        }
        out.push(y);
    }
}

/// The heights of a jump whose double jump shows on airborne frame `d` of it: `base` up to `d`, then the double jump, until it's
/// below where it left the ground (or, for a fall that began in the air, below the lowest of `base`).
///
/// Switch, 13.0.5, Zelda: a double jump published on frame P shows on P + 2 still at the full hop's height for that frame, and
/// rises 2.0811 on P + 3, then 0.071 less each frame (her `air_accel_y`) down to falling at 1.35.
///
/// A double jump its animation moves (`DoubleAnim::up`; the back one's with `back`) follows the animation, lifted first for Kazuya
/// (`DoubleAnim::lift`), then falls from its last frame's speed.
pub fn with_double(kit: &Kit, base: &[f32], d: u32, back: bool, out: &mut Vec<f32>) {
    out.clear();
    let du = d as usize;
    if du == 0 || du > base.len() {
        out.extend_from_slice(base);
        return;
    }
    out.extend_from_slice(&base[..du]);
    let floor = base.last().copied().unwrap_or(0.0).min(0.0);
    let up = DoubleAnim::pick(kit.double_anim.up, back);
    if !up.is_empty() {
        if kit.double_anim.lift {
            out[du - 1] += aerial_rise(&Kit { double_shown: 0, ..*kit }, d);
        }
        let from = out[du - 1];
        for &h in up {
            if from + h < floor {
                return;
            }
            out.push(from + h);
        }
        let n = up.len();
        let mut vy = if n > 1 { up[n - 1] - up[n - 2] } else { up[0] };
        let mut y = from + up[n - 1];
        while out.len() < 400 {
            vy = fall_step(vy, kit.air_gravity, kit.fall_cap);
            y += vy;
            if y < floor {
                break;
            }
            out.push(y);
        }
        return;
    }
    let d = du;
    let (mut y, mut vy) = (base[d - 1], kit.double_rise + kit.air_gravity);
    while out.len() < 400 {
        vy = fall_step(vy, kit.air_gravity, kit.fall_cap);
        y += vy;
        if y < floor {
            break;
        }
        out.push(y);
    }
}

fn step_vx(vx: f32, stick: i8, d: &Drift) -> f32 {
    if stick == 0 {
        if vx > 0.0 {
            (vx - d.brake).max(0.0)
        } else {
            (vx + d.brake).min(0.0)
        }
    } else {
        let s = stick as f32;
        (vx + s * d.accel).clamp(-d.max, d.max)
    }
}

/// The partner's position on each airborne frame from `from` to the end of the hop: moving with `before` until airborne
/// frame `stick_from`, then with `stick`. A double jump showing on airborne frame `double_on` (0 for none) still moves as
/// before on that frame, then sets the speed across (Switch: drifting at 1.092, it moved 1.092 on that frame, then 0.965, 1.03 and
/// 1.092 with the stick held). Returns the speed across it had on that frame.
fn arc(kit: &Kit, x: f32, vx: f32, from: u32, base_y: f32, before: i8, stick: i8, stick_from: u32, double_on: u32,
       out: &mut Vec<(f32, f32)>) -> f32 {
    out.clear();
    let (mut x, mut vx, mut at_double) = (x, vx, 0.0);
    let after_double = Drift { accel: kit.double_accel, ..kit.drift };
    for n in from..=kit.hop.len() as u32 {
        let s = if n >= stick_from { stick } else { before };
        vx = step_vx(vx, s, if double_on > 0 && n > double_on { &after_double } else { &kit.drift });
        x += vx;
        out.push((x, base_y + kit.hop[n as usize - 1]));
        if n == double_on {
            at_double = vx;
            vx = kit.double_speed * s as f32;
        }
    }
    at_double
}

/// Arcs shared across a search's plans (TAIGA-1-US-21): the searches before the hit plan the same partner, from the same place,
/// against every DI's flight and for every move, and each plan built the same arcs again (17% of their time on Switch 1). An arc
/// (`arc`, `add_double_along`, `land_on`) depends only on the partner's movement, never on the target or the move, so one built
/// once is the same arc bit for bit. Kept while an `ArcShare` lasts; keyed by every input the three read: the kit's movement
/// (`motion_bits`, compared in full, not hashed) and the arc's own numbers by their bits.
#[derive(Default)]
struct ArcCache {
    /// The `ArcShare` it belongs to (`SHARE_LIVE`).
    share: u32,
    motions: Vec<Vec<u32>>,
    arcs: std::collections::HashMap<ArcKey, (Vec<(f32, f32)>, Option<u32>)>,
    hits: u32,
    misses: u32,
    /// Each flight seen, as everything the reach map reads of it (`target_bits`), compared in full, and its frames' kinds
    /// (`target_kinds`).
    targets: Vec<(Vec<u32>, Vec<RawGap>)>,
    /// Reach maps without the move's numbers (`reach_raw`), by arc, flight and where on the flight the arc starts.
    maps: std::collections::HashMap<MapKey, Vec<f32>>,
    map_hits: u32,
    map_misses: u32,
}

#[derive(Clone, Copy, Hash, PartialEq, Eq)]
struct MapKey {
    arc: ArcKey,
    target: u16,
    path_offset: u32,
}

/// The most reach maps one share keeps (each a number for each of the arc's frames, about 80: some 2 MB in all). A search's first
/// move makes them; its next moves, against the same flights from the same arcs, take them.
const MAP_SHARE_MAX: usize = 6144;

#[derive(Clone, Copy, Hash, PartialEq, Eq)]
struct ArcKey {
    motion: u16,
    short: bool,
    double_on: u32,
    double_back: bool,
    fast_fall_on: u32,
    x: u32,
    vx: u32,
    from: u32,
    base_y: u32,
    before: i8,
    stick: i8,
    stick_from: u32,
    lr: u32,
}

/// The most arcs one share keeps (each is its path, about 50 frames): past it, arcs are built as before.
const ARC_SHARE_MAX: usize = 4096;

/// One cache for each plan that may run at once (the game thread, the plan worker, the search helpers: TAIGA-1-US-42). A plan takes
/// a free one: first one already holding arcs, else an empty slot gets a new cache. Any cache gives the same arcs, so which one a
/// plan gets changes only how many it builds.
const SHARE_SLOTS: usize = 4;

#[derive(Default)]
enum Slot {
    #[default]
    Empty,
    /// Taken by a plan, with the take's number (`gen`): only that take puts it back.
    Out,
    Held(ArcCache),
}

#[derive(Default)]
struct SlotState {
    gen: u32,
    slot: Slot,
}

static ARC_SHARE: [std::sync::Mutex<SlotState>; SHARE_SLOTS] =
    [const { std::sync::Mutex::new(SlotState { gen: 0, slot: Slot::Empty }) }; SHARE_SLOTS];
/// The live `ArcShare`'s number (0: none), and the last one given.
static SHARE_LIVE: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
static SHARE_LAST: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
/// This crate's unit tests only: the thread whose test began the share. The tests run on parallel threads and the share is one
/// cache for the process, so the other tests' plans took it out mid-plan and the share tests' counts read 0 (2026-11-28). Plans
/// on other threads don't take it here. The plugin and the integration tests are built without this.
#[cfg(test)]
static SHARE_OWNER: std::sync::Mutex<Option<std::thread::ThreadId>> = std::sync::Mutex::new(None);

/// While this lasts, plans share their arcs (`ArcCache`). Plans on another thread at the same time share them too or, when the
/// cache is in use, build their own: either way the same arcs. A plan still holding the cache when the share ends drops it.
pub struct ArcShare(());

impl ArcShare {
    pub fn begin() -> ArcShare {
        use std::sync::atomic::Ordering::SeqCst;
        // try_lock only (the game thread never waits on the plan worker): if the worker has the old cache, no share this time.
        let n = SHARE_LAST.fetch_add(1, SeqCst).wrapping_add(1).max(1);
        #[cfg(test)]
        {
            *SHARE_OWNER.lock().unwrap_or_else(|e| e.into_inner()) = Some(std::thread::current().id());
        }
        for (i, slot) in ARC_SHARE.iter().enumerate() {
            if let Ok(mut s) = slot.try_lock() {
                s.gen = s.gen.wrapping_add(1);
                s.slot = if i == 0 { Slot::Held(ArcCache { share: n, ..ArcCache::default() }) } else { Slot::Empty };
            }
        }
        SHARE_LIVE.store(n, SeqCst);
        ArcShare(())
    }

    /// [arcs taken from the share, arcs built, reach maps taken, reach maps made] so far, over the caches not out with a plan.
    pub fn stats(&self) -> [u32; 4] {
        let mut t = [0u32; 4];
        for slot in &ARC_SHARE {
            if let Ok(s) = slot.try_lock() {
                if let Slot::Held(c) = &s.slot {
                    for (a, b) in t.iter_mut().zip([c.hits, c.misses, c.map_hits, c.map_misses]) {
                        *a += b;
                    }
                }
            }
        }
        t
    }
}

impl Drop for ArcShare {
    fn drop(&mut self) {
        // A cache still out (another thread's plan) is dropped when that plan ends (`TakenShare`).
        SHARE_LIVE.store(0, std::sync::atomic::Ordering::SeqCst);
        for slot in &ARC_SHARE {
            if let Ok(mut s) = slot.try_lock() {
                if !matches!(s.slot, Slot::Out) {
                    s.slot = Slot::Empty;
                }
            }
        }
    }
}

/// The share taken for one plan (its slot and take number), put back when it ends (any return) if its `ArcShare` still lasts.
struct TakenShare(Option<ArcCache>, usize, u32);

impl Drop for TakenShare {
    fn drop(&mut self) {
        if let Some(c) = self.0.take() {
            if let Ok(mut s) = ARC_SHARE[self.1].lock() {
                if matches!(s.slot, Slot::Out) && s.gen == self.2 {
                    s.slot = if c.share == SHARE_LIVE.load(std::sync::atomic::Ordering::SeqCst) { Slot::Held(c) } else { Slot::Empty };
                }
            }
        }
    }
}

/// A cache for one plan: a free one holding the live share's arcs, else a new one in an empty slot (None: every slot is out).
fn take_slot(live: u32) -> Option<TakenShare> {
    for want_held in [true, false] {
        for (i, slot) in ARC_SHARE.iter().enumerate() {
            let Ok(mut s) = slot.try_lock() else { continue };
            let held_live = matches!(&s.slot, Slot::Held(c) if c.share == live);
            if matches!(&s.slot, Slot::Held(c) if c.share != live) {
                s.slot = Slot::Empty; // left over from a share that ended
            }
            if want_held && !held_live || !want_held && !matches!(s.slot, Slot::Empty) {
                continue;
            }
            s.gen = s.gen.wrapping_add(1);
            let gen = s.gen;
            let c = match core::mem::replace(&mut s.slot, Slot::Out) {
                Slot::Held(c) => c,
                _ => ArcCache { share: live, ..ArcCache::default() },
            };
            return Some(TakenShare(Some(c), i, gen));
        }
    }
    None
}

/// Every number of the kit that `arc`, `add_double_along`, `land_on` and the heights they're given (`with_double`,
/// `with_fast_fall`) read, by its bits.
fn motion_bits(kit: &Kit) -> Vec<u32> {
    let mut v = Vec::with_capacity(kit.hop.len() + kit.short_hop.len() + 3 * kit.floors.len() + 64);
    let list = |v: &mut Vec<u32>, l: &[f32]| {
        v.push(l.len() as u32);
        v.extend(l.iter().map(|f| f.to_bits()));
    };
    list(&mut v, kit.hop);
    list(&mut v, kit.short_hop);
    v.push(kit.floors.len() as u32);
    for &(y, x0, x1) in kit.floors {
        v.extend([y.to_bits(), x0.to_bits(), x1.to_bits()]);
    }
    for f in [kit.drift.accel, kit.drift.max, kit.drift.brake, kit.double_accel, kit.double_speed, kit.double_rise, kit.air_gravity,
              kit.fall_cap, kit.dive_speed, kit.gravity, kit.double_anim.air_vy] {
        v.push(f.to_bits());
    }
    for l in kit.double_anim.up.iter().chain(kit.double_anim.along.iter()).chain(kit.double_anim.root.iter()) {
        list(&mut v, l);
    }
    // The reach map's rises (`SortedRises`): an arc's map is shared only between kits with these too.
    list(&mut v, kit.aerial_rise);
    v.extend([kit.double_anim.lift as u32, kit.double_shown, kit.double_back as u32]);
    v
}

/// Everything `reach_raw` reads of a flight, by its bits: its path, where it lands, each frame's shape (none, empty, or the circle
/// around it: `bound`), its hurt capsule and growth.
fn target_bits(target: &Target, bounds: &[Option<Bound>]) -> Vec<u32> {
    let mut v = Vec::with_capacity(6 * target.path.len() + 8);
    v.push(target.path.len() as u32);
    v.push(target.lands.map_or(u32::MAX, |l| l as u32));
    for (ti, &(x, y)) in target.path.iter().enumerate() {
        v.extend([x.to_bits(), y.to_bits()]);
        match (target.shapes.get(ti), bounds.get(ti).copied().flatten()) {
            (None, _) => v.push(0),
            (Some(None), _) => v.push(1),
            (Some(Some(s)), _) if s.is_empty() => v.push(2),
            (Some(Some(_)), None) => v.push(3),
            (Some(Some(_)), Some((cx, cy, r))) => v.extend([4, cx.to_bits(), cy.to_bits(), r.to_bits()]),
        }
    }
    let h = &target.hurt;
    v.extend([h.low.to_bits(), h.high.to_bits(), h.radius.to_bits(), target.grow.to_bits()]);
    v
}

/// The flight's place in the share (None: its maps aren't shared).
fn share_target(share: &mut TakenShare, target: &Target, bounds: &[Option<Bound>]) -> Option<u16> {
    let c = share.0.as_mut()?;
    let bits = target_bits(target, bounds);
    match c.targets.iter().position(|t| t.0 == bits) {
        Some(i) => Some(i as u16),
        None if c.targets.len() < 256 => {
            c.targets.push((bits, target_kinds(target, bounds)));
            Some(c.targets.len() as u16 - 1)
        }
        None => None,
    }
}

/// The share for one plan, and the kit's movement's place in it (None: this plan builds its own arcs).
fn take_share(kit: &Kit) -> (TakenShare, Option<u16>) {
    #[cfg(test)]
    if *SHARE_OWNER.lock().unwrap_or_else(|e| e.into_inner()) != Some(std::thread::current().id()) {
        return (TakenShare(None, 0, 0), None);
    }
    let live = SHARE_LIVE.load(std::sync::atomic::Ordering::SeqCst);
    if live == 0 {
        return (TakenShare(None, 0, 0), None);
    }
    let Some(mut taken) = take_slot(live) else { return (TakenShare(None, 0, 0), None) };
    let c = taken.0.as_mut().expect("a taken slot holds its cache");
    let bits = motion_bits(kit);
    let motion = match c.motions.iter().position(|m| *m == bits) {
        Some(i) => Some(i as u16),
        None if c.motions.len() < 64 => {
            c.motions.push(bits);
            Some(c.motions.len() as u16 - 1)
        }
        None => None,
    };
    (taken, motion)
}

/// `arc`, `add_double_along` and `land_on` for one try (the path into `path`, and where it lands), or the same taken from the share.
fn built_arc(share: &mut TakenShare, key: Option<ArcKey>, kit: &Kit, x: f32, vx: f32, from: u32, base_y: f32, before: i8, stick: i8,
             stick_from: u32, double_on: u32, lr: f32, path: &mut Vec<(f32, f32)>) -> Option<u32> {
    if let (Some(k), Some(c)) = (key, share.0.as_mut()) {
        if let Some((p, landing)) = c.arcs.get(&k) {
            path.clear();
            path.extend_from_slice(p);
            c.hits += 1;
            return *landing;
        }
    }
    arc(kit, x, vx, from, base_y, before, stick, stick_from, double_on, path);
    add_double_along(kit, lr, from, path);
    let landing = land_on(kit, base_y, from, path);
    if let (Some(k), Some(c)) = (key, share.0.as_mut()) {
        c.misses += 1;
        if c.arcs.len() < ARC_SHARE_MAX {
            c.arcs.insert(k, (path.clone(), landing));
        }
    }
    landing
}

/// A floor within this of the takeoff height is the takeoff floor: its height is the takeoff's (the ray and the fighter's
/// position differ by a little).
pub const SAME_FLOOR: f32 = 0.05;

/// The last airborne frame of an arc (`arc`'s `path`, from airborne frame `from`) before it meets one of the kit's floors coming
/// down: the frame before the first whose height is at or under a floor's while the frame before it was above, with its x over
/// that floor. None if it meets none before its hop ends.
pub fn land_on(kit: &Kit, base_y: f32, from: u32, path: &[(f32, f32)]) -> Option<u32> {
    if kit.floors.is_empty() {
        return None;
    }
    let mut prev = base_y + if from >= 2 { kit.hop.get(from as usize - 2).copied().unwrap_or(0.0) } else { 0.0 };
    for (i, &(x, y)) in path.iter().enumerate() {
        for &(fy, x0, x1) in kit.floors {
            let fy = if (fy - base_y).abs() < SAME_FLOOR { base_y } else { fy };
            if prev > fy && y <= fy && x >= x0 && x <= x1 {
                return Some(from + i as u32 - 1);
            }
        }
        prev = y;
    }
    None
}

/// `hop` falling on past its last frame (its speed then, `gravity` more a frame, no faster than `fall_cap`) until it is `depth`
/// under its takeoff height: for an arc that can leave its takeoff floor (`Kit::floors`).
pub fn extend_fall(hop: &[f32], gravity: f32, fall_cap: f32, depth: f32, out: &mut Vec<f32>) {
    out.clear();
    out.extend_from_slice(hop);
    let n = hop.len();
    let mut speed = if n >= 2 { hop[n - 1] - hop[n - 2] } else { -gravity };
    let mut h = hop.last().copied().unwrap_or(0.0);
    while h > -depth && out.len() < 600 {
        speed = (speed - gravity).max(-fall_cap);
        h += speed;
        out.push(h);
    }
}

/// Where a partner moving along the ground at `vx` is on the last frame of its jump squat, and the speed it takes into the air,
/// if the jump is applied on offset `jump_on`. The input published now reaches the stick on offset 1, so speed holds through
/// that frame and falls from the next.
///
/// Switch, 13.0.5: walking at 0.909, a jump published on frame P shows speeds 0.794, 0.678 and 0.562 in the squat on P + 2 to
/// P + 4, and 0.3875 on the first airborne frame, which is 0.562 x 0.7 less the air brake.
///
/// Turning around, the turn shows from offset 2, and that frame loses `turn_brake` as well: walking at 0.910, 0.706 on it, against
/// 0.794 without the turn.
pub fn takeoff(kit: &Kit, x: f32, vx: f32, jump_on: u32, turning: bool) -> (f32, f32) {
    let (mut x, mut speed, way) = (x, vx.abs(), vx.signum());
    for offset in 1..=jump_on + kit.jump_squat {
        if offset >= 2 {
            let extra = if turning && offset == 2 { kit.turn_brake } else { 0.0 };
            speed = (speed - kit.ground_brake - extra).max(0.0);
        }
        x += way * speed;
    }
    (x, way * speed * kit.jump_keeps)
}

/// Where a partner standing at `x` is on the last frame of its jump squat, and the speed it takes into the air, after full stick along
/// `way` for `run` frames with the jump straight after. `back` is a dash the other way, which turns it around. `hold` keeps the stick on
/// through the jump.
///
/// Frame t counts from the first stick input being published, and the jump is published on t = run. Switch, 13.0.5, Zelda:
/// - a dash shows on t = 2 at 1.958, moves from t = 3, and keeps that speed through t = 7. Then it falls 0.116 a frame, to 1.43 while the
///   stick is held;
/// - a dash back is the same from two frames later, and has its new facing from t = 2;
/// - in the jump squat (t = run + 2 to run + 4) its first frame keeps moving as the dash does, and each later one loses 0.116. With the stick
///   let go the first frame loses that too, unless the dash is still at its full speed, and only a held stick keeps the 1.43 floor;
/// - it leaves the ground with 0.7 of its speed, capped at 1.092. With the stick held, at 1.092.
pub fn run_takeoff(kit: &Kit, x: f32, way: f32, run: u32, back: bool, hold: bool) -> (f32, f32) {
    let lag = if back { kit.turn_dash_lag as i64 } else { 0 };
    let (first_squat, last_squat) = (run as i64 + 2, run as i64 + 1 + kit.jump_squat as i64);
    let (mut x, mut speed) = (x, 0.0f32);
    for t in 0..=last_squat {
        let dash = t - lag;
        if dash < 2 {
            continue;
        }
        if dash == 2 {
            speed = kit.dash_speed;
            continue;
        }
        let held = t <= run as i64 + 1 || (hold && t == first_squat);
        speed = if t > first_squat {
            (speed - kit.ground_brake).max(0.0)
        } else if dash <= 2 + kit.dash_holds as i64 {
            speed
        } else if held {
            held_run_step(kit, speed)
        } else {
            (speed - kit.ground_brake).max(0.0)
        };
        x += way * speed;
    }
    let takes = if hold { kit.drift.max } else { (speed * kit.jump_keeps).min(kit.drift.max) };
    (x, way * takes)
}

/// The slingshot's flick: the most frames from the stick going back to the jump. Each frame later leaves the ground 0.081 slower.
pub const SLING_MAX_FLICK: u32 = 5;

/// A slingshot: where the partner is on the last frame of its jump squat, and the speed it takes into the air (along `way`, facing
/// the other way), after full stick along `way` (the way it faces) for `run` frames from standing, the stick back on t = run for 2
/// frames, and the jump published on t = run + `flick`. Frames count as `run_takeoff`'s.
///
/// Switch 1, 13.0.5, Zelda (2026-11-14, SSBU Reversing Agent docs/PARTNER_SLINGSHOT.md): in the run at 1.43, the turn shows on t = run
/// + 2 losing `run_turn_brake` (0.1732), flips her facing on run + 3 at `run_turn_speed` (1.7847), then with the stick let go loses her
/// ground brake a frame, in the turn and the jump's squat alike. She leaves the ground with `jump_keeps` of the squat's last frame:
/// at 1.0809, 0.9185 and 0.7561 after her air brake, flicked 1, 3 and 5 frames before the jump, to 0.0001.
pub fn sling_takeoff(kit: &Kit, x: f32, way: f32, run: u32, flick: u32) -> (f32, f32) {
    let (mut x, mut speed) = (x, 0.0f32);
    // The run, as `run_takeoff` with the stick held, through t = run + 1.
    for t in 0..=run as i64 + 1 {
        if t < 2 {
            continue;
        }
        if t == 2 {
            speed = kit.dash_speed;
            continue;
        }
        if t > 2 + kit.dash_holds as i64 {
            speed = held_run_step(kit, speed);
        }
        x += way * speed;
    }
    // The turn's first frame, then its flip, then the brake to the squat's last frame (run + flick + 1 + the squat).
    speed = (speed - kit.run_turn_brake).max(0.0);
    x += way * speed;
    speed = kit.run_turn_speed;
    x += way * speed;
    for _ in run + 4..=run + flick + 1 + kit.jump_squat {
        speed = (speed - kit.ground_brake).max(0.0);
        x += way * speed;
    }
    (x, way * (speed * kit.jump_keeps).min(kit.drift.max))
}

/// A held dash's or run's speed on the next frame, once the dash has kept its first speed for `dash_holds` frames: toward
/// `run_speed`, down by `ground_brake` or up by `run_accel`.
pub fn held_run_step(kit: &Kit, speed: f32) -> f32 {
    if speed > kit.run_speed {
        (speed - kit.ground_brake).max(kit.run_speed)
    } else {
        (speed + kit.run_accel).min(kit.run_speed)
    }
}

/// A run under its speed closes on it by this share of `run_accel` times its shortfall's share of `run_speed` a frame (common.prc
/// run_accel_mul 0.4; PC lane dd1, 2026-11-23, after a dance's turn dash: Captain Falcon 2.3105 + 0.0067, + 0.0065 ...; Inkling
/// 1.6718 + 0.0081, + 0.0079 ...; Mario 1.6118 + 0.0056, + 0.0046 ...). Its first frame takes the full `held_run_step`.
pub const RUN_CLOSE: f32 = 0.4;

/// The stick held at `s` (0.85 to 1, `dash_stick_x` up) through a dash and run: the dash's speed is the same, the run's top speed
/// and the acceleration toward it scale (PC lane dd1, 2026-11-23: Captain Falcon at 110 of 127, 0.866, ran 2.2104 = 2.552 x 0.866,
/// and his first accelerating frame at 0.85 rose 0.1661 = 0.11 + 0.066 x 0.85; Mario and Donkey Kong braked to 1.5244 and 1.6223).
pub fn with_stick<'a>(kit: &Kit<'a>, s: f32) -> Kit<'a> {
    Kit { run_speed: kit.run_speed * s, run_accel: kit.run_accel - kit.run_accel_stick * (1.0 - s), ..*kit }
}

/// The run's turnaround as a rule (PC lane dd9, 2026-11-23: runs of 18 frames, short of the others, for Captain Falcon, Mario,
/// Inkling, Donkey Kong and Fox; the kits' tables came from 30-frame runs that pushed into the other fighter, Captain Falcon's and
/// Fox's 0.35 a frame short): the moves of its 4 frames and of the attack's first, out of a run at `run` (`kit` the full stick's).
/// Its first frame moves `run` less run_accel (the flick is full); its speed shows dash_speed, and each later frame's loses, by the
/// stick toward the new facing on the input before it (`sticks`, 0 to 1): let go, ground_brake; full, run_accel (the first time
/// at least ground_brake); part, at least ground_brake, else run_accel at it (`with_stick`); the attack's first frame loses
/// ground_brake. Exact to 0.0001 for all five's up, down and forward tilts (Donkey Kong's first frame 0.002: his run is 1.8716).
pub fn turn_run_moves(kit: &Kit, run: f32, sticks: [f32; 3]) -> [f32; 5] {
    let b = kit.ground_brake;
    let acc = |s: f32| kit.run_accel - kit.run_accel_stick * (1.0 - s);
    let mut out = [(run - kit.run_accel).max(0.0), 0.0, 0.0, 0.0, 0.0];
    let mut v = kit.dash_speed;
    for (n, &s) in sticks.iter().enumerate() {
        let loss = if s <= 0.0 {
            b
        } else if s >= 1.0 {
            if n == 0 { acc(1.0).max(b) } else { acc(1.0) }
        } else {
            acc(s).max(b)
        };
        v = (v - loss).max(0.0);
        out[n + 1] = v;
    }
    out[4] = (v - b).max(0.0);
    out
}

/// The run's speed the turnaround's first frame starts from (`turn_run_moves`' `run`): the speed the run would have had on that frame,
/// held on (`path`'s frame `i + 1` while it is still a run), else its last frame's. The same for a run at a steady speed; Little Mac's
/// run moves 2.464, 2.5242, then 2.4983 a frame (`Kit::run_start`), and his turnaround after one run frame moved 2.3102 = 2.5242 less
/// his run_accel and 0.003 (PC lane tr6C rep 41; out of the steady run 2.2843 = 2.4983 less the same, rep 33).
pub fn run_on(path: &[GroundFrame], i: usize) -> f32 {
    match path.get(i + 1) {
        Some(n) if n.state == Ground::Run => n.speed,
        _ => path[i].speed,
    }
}

/// The forward tilt's stick out of the run's turnaround (returns.rs GROUND_TILT_STICK, 70 of 127).
pub const TURN_TILT_STICK: f32 = 70.0 / 127.0;

/// Part sticks tried for a held dash (`GroundPlan::stick`, of 127): 117 (0.92) and 108 (0.85, just over the dash's 0.85).
pub const PART_STICKS: [i8; 2] = [117, 108];

/// A held dash's speed stops climbing here: Sonic's went 2.31, then 2.519, 2.728, 2.937 and 3.0 (his run_accel 0.209), the only
/// fighter whose run is faster (his 3.85; ground captures, 2026-11-18).
pub const DASH_SPEED_CAP: f32 = 3.0;

/// What a partner moving along the ground is doing on one frame of a `ground_path` (milestone 3).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Ground {
    /// Standing, before its dash shows.
    Wait,
    /// In its dash (or its dash back), on the dash's frame n from 1 (the frame it shows), and whether the stick is let go by then.
    Dash { n: u32, let_go: bool },
    /// Running.
    Run,
    /// Braking out of a run, on the brake's frame n from 1.
    RunBrake(u32),
    /// Standing again after a dash let go: it slides on by its speed, less `ground_brake` a frame.
    Stopped,
    /// Walking (`ground_walk_path`), the stick held.
    Walk,
}

/// One frame of a `ground_path`: where the partner is, its speed along the way it moves, and what it's doing.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct GroundFrame {
    pub x: f32,
    pub speed: f32,
    pub state: Ground,
}

/// The partner's path along the ground from standing at `x`: full stick along `way` for `hold` frames from frame 0, then let go,
/// for `frames` frames. `back`: the dash goes against its facing (a dash back: it turns round on the dash's first frame and gets
/// moving `turn_dash_lag` frames later). Frames count as `run_takeoff`'s, from the first stick input being published: the dash
/// shows on t = 2 (its frame 1) and moves from t = 3; the stick counts as held through t = hold + 1.
///
/// Recomp ground captures of 12 fighters (mod 8002a946, `gm_*` items, 2026-11-18; the agent repo's docs/PARTNER_GROUND.md,
/// `hurtfiles/gm_check.py --rules`), frame for frame for all 12 unless said:
/// - the dash holds `dash_speed` for `dash_holds` + 1 frames from the one it shows on (common.prc dash_speed_keep_frame 6), then
///   goes toward `run_speed` (`held_run_step`) while the stick is held;
/// - held, it runs from its frame `dash_run` + 1 (`turn_dash_run` + 1 for a dash back);
/// - let go, it keeps the held curve until the hold is over, then loses `ground_brake` a frame (`dash_brake` from its frame
///   `dash_brake_from`: Sonic's), and stays a dash for `dash_len`
///   frames (`turn_dash_len` for a dash back), then stands, sliding on by `ground_brake` a frame;
/// - a run let go brakes (`Ground::RunBrake`): `ground_brake` a frame (common.prc run_brake_brake_mul 1) down to 0, its first frame
///   moving the run's speed less the brake and leaving it no faster than `dash_speed` (Captain Falcon's and Fox's runs are faster
///   than their dashes). It stays in its brake for 20 to 35 frames in all, which isn't modelled: the path keeps it braking.
/// - not modelled: Little Mac's dash let go loses 0.2018 on the first frame after it (0.0858 over his ground_brake), still moving.
/// - a held dash's speed stops climbing at `DASH_SPEED_CAP`;
/// - a run whose speeds aren't the step's has them in `run_start` (its captured run, then `run_hold`: Jigglypuff's moves 0.62 less,
///   then 0.29 more than her run speed, the same in all over 5 frames; Luigi starts at 2.068, then runs at 1.6256 against his
///   run_speed_max of 1.65; Little Mac at 2.4983 against 2.464), and Sonic's climbs from 3.0 toward his 3.85 by `run_lerp`
///   (0.0217) a frame after a bump on its first frames, to 0.0002. Luigi's brake starts from 1.627, 0.0014 over the run's speed:
///   not modelled.
pub fn ground_path(kit: &Kit, x: f32, way: f32, back: bool, hold: u32, frames: u32) -> Vec<GroundFrame> {
    ground_path_led(kit, x, way, back, hold, frames, None)
}

/// Dash dances and fox trots (the user, 2026-11-23: "the planner doesnt know how to dash dance ... one where you cancel an initial
/// dash into a backdash, roughly a 6f window ... and one where you dash back out of initial dash on around frame 15", "the planner
/// doesnt know how to fox trot, where they cancel an initial dash into another initial dash"). PC lane captures dd1 of Captain
/// Falcon, Mario, Inkling and Donkey Kong (mod test_script.rs kit_dash_dance; the agent repo's docs/PARTNER_GROUND.md "Dash dances
/// and fox trots"), the same for all four, as common.prc has them (turn_dash_frame 5, retry_turn_dash_frame 13, re_dash_frame 15):
/// - the stick back on the dash's frame 1 to `TURN_DASH_NOW`: the turn dash shows on the next frame;
/// - the stick back (held) on its frame 6 to 14: the turn dash shows on frame `TURN_DASH_RETRY`; on frame 15 (a fighter still in its
///   dash then: Captain Falcon's and Donkey Kong's dash_run 15) on 16. Only if the dash hasn't become a run: by then the stick must
///   have left forward on its frame `dash_run` at the latest (Mario's and Inkling's 10);
/// - the turn dash's frame 1 moves the dash's speed that frame v (let go: braked), its next two `TURN_DASH_KEEP` v less
///   `ground_brake` once and twice, still along the first dash's way, then it moves the dash speed less that last slide the other
///   way, keeps it `dash_holds` + 1 frames and goes on as a dash back from standing does (`ground_path`'s back);
/// - a fox trot: the stick let go one frame, on the dash's frame `TROT_FROM` to 14 (and its `dash_run` at the latest), and full
///   along again from the next: a new dash shows on frame `RE_DASH` (let go on 15: on 17), moving that frame as the first did, then
///   as a dash from standing. Let go on frame 6 (the stick back along on 7) the dash went on and ended in a walk: no new dash.
pub const TURN_DASH_NOW: u32 = 5;
pub const TURN_DASH_RETRY: u32 = 15;
pub const RE_DASH: u32 = 16;
pub const TROT_FROM: u32 = 10;
/// common.prc dash_end_speed_mul.
pub const TURN_DASH_KEEP: f32 = 0.67;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Default)]
pub enum LeadKind {
    #[default]
    None,
    Dance,
    Trot,
}

/// A first dash before the plan's own (`GroundPlan::lead`): a dash dance or a fox trot into it.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Lead {
    pub kind: LeadKind,
    /// The first dash's stick, from `pre` frames before the plan's dash: along its way for `k` frames, then against it (a dance, on
    /// into the plan's dash), or let go one frame and along again (a trot).
    pub k: u32,
    pub pre: u32,
    /// The first dash is a dash back from standing.
    pub back: bool,
    /// Where the partner is the frame before the plan's dash's frame 0.
    pub x: f32,
    /// The first dash's moves (world x) on the plan's dash's frames 0 to 4.
    pub carry: [f32; 5],
    /// The plan's dash's speed: a dance's, `dash_speed` less the slide.
    pub dash_speed: f32,
    /// How far the first dash goes along its way, from where it started.
    pub reach: f32,
}

/// The dash dances and fox trots out of standing at `x` facing `facing` (`TURN_DASH_NOW` ...): each with the way the plan's dash
/// goes and whether it turns (a dash back's lag: a dance).
pub fn ground_leads(kit: &Kit, x: f32, facing: f32) -> Vec<(f32, bool, Lead)> {
    let mut out = Vec::new();
    let b = kit.ground_brake;
    for back1 in [false, true] {
        let way1 = if back1 { -facing } else { facing };
        let run1 = if back1 { kit.turn_dash_run } else { kit.dash_run };
        // Dances: the stick back on frame k (published on ground_path's k: the dash's frame k reads it).
        let ks = (2..=TURN_DASH_NOW).chain([6, 10, 14, 15].into_iter().filter(|&k| k <= run1));
        for k in ks {
            let start = if k <= TURN_DASH_NOW { k } else { k.max(TURN_DASH_RETRY - 1) };
            let first = ground_path(kit, x, way1, back1, k, start + 3);
            let v = first[start as usize + 2].speed;
            let (s1, s2) = ((TURN_DASH_KEEP * v - b).max(0.0), (TURN_DASH_KEEP * v - 2.0 * b).max(0.0));
            let mv = |t: u32| first[t as usize].x - first[t as usize - 1].x;
            let carry = [mv(start), mv(start + 1), mv(start + 2), way1 * s1, way1 * s2];
            let reach = (first[start as usize + 2].x - x) * way1 + s1 + s2;
            let lead = Lead { kind: LeadKind::Dance, k, pre: start, back: back1, x: first[start as usize - 1].x, carry, dash_speed: kit.dash_speed - s2, reach };
            out.push((-way1, true, lead));
        }
        // Trots: let go on frame k, the stick along again from k + 1.
        for k in (TROT_FROM..=15).filter(|&k| k <= run1 && (k == TROT_FROM || k == 14 || k == 15)) {
            let start = (k + 1).max(RE_DASH - 1);
            let mut path = ground_path(kit, x, way1, back1, k, k + 3);
            while path.len() < start as usize + 3 {
                let last = *path.last().unwrap();
                let speed = held_run_step(kit, last.speed).min(DASH_SPEED_CAP);
                path.push(GroundFrame { x: last.x + way1 * speed, speed, state: last.state });
            }
            let mv = |t: u32| path[t as usize].x - path[t as usize - 1].x;
            let carry = [mv(start), mv(start + 1), mv(start + 2), 0.0, 0.0];
            let reach = (path[start as usize + 2].x - x) * way1;
            let lead = Lead { kind: LeadKind::Trot, k, pre: start, back: back1, x: path[start as usize - 1].x, carry, dash_speed: kit.dash_speed, reach };
            out.push((way1, false, lead));
        }
    }
    out
}

/// `ground_path` after a first dash (`Lead`): from its `x`, the first dash's moves added on frames 0 to 4, at its `dash_speed`.
pub fn ground_path_led(kit: &Kit, x: f32, way: f32, back: bool, hold: u32, frames: u32, lead: Option<&Lead>) -> Vec<GroundFrame> {
    let ds = lead.map_or(kit.dash_speed, |l| l.dash_speed);
    let lag = if back { kit.turn_dash_lag as i64 } else { 0 };
    let (run_from, dash_len) = if back { (kit.turn_dash_run, kit.turn_dash_len) } else { (kit.dash_run, kit.dash_len) };
    let (mut x, mut speed, mut state, mut ran) = (x, 0.0f32, Ground::Wait, 0usize);
    let mut out = Vec::with_capacity(frames as usize);
    for t in 0..frames as i64 {
        let held = t <= hold as i64 + 1;
        state = match state {
            Ground::Wait if t >= 2 => Ground::Dash { n: 1, let_go: !held },
            Ground::Dash { n, .. } if held && n >= run_from => Ground::Run,
            Ground::Dash { n, .. } if !held && n >= dash_len => Ground::Stopped,
            Ground::Dash { n, let_go } => Ground::Dash { n: n + 1, let_go: let_go || !held },
            Ground::Run if !held => Ground::RunBrake(1),
            Ground::RunBrake(n) => Ground::RunBrake(n + 1),
            s => s,
        };
        // The dash's speed counts from the frame it gets moving (a dash back's `lag` frames later).
        let moving = t - lag;
        speed = match state {
            Ground::Wait => 0.0,
            Ground::Dash { .. } if moving < 2 => 0.0,
            Ground::Dash { .. } if moving == 2 => ds,
            Ground::Dash { .. } if moving <= 2 + kit.dash_holds as i64 => speed,
            Ground::Dash { let_go: false, .. } => held_run_step(kit, speed).min(DASH_SPEED_CAP),
            Ground::Run => {
                ran += 1;
                match kit.run_start.get(ran - 1) {
                    Some(&v) => v,
                    None if kit.run_lerp > 0.0 => speed + (kit.run_speed - speed) * kit.run_lerp,
                    None if kit.run_hold > 0.0 => kit.run_hold,
                    None if !kit.run_start.is_empty() => speed,
                    // A run under its speed (out of a dance's turn dash, or a part stick) closes on it slowly after its first frame:
                    // RUN_CLOSE x run_accel x (1 - speed / run_speed) a frame (`RUN_CLOSE`).
                    None if ran > 1 && speed < kit.run_speed => speed + RUN_CLOSE * kit.run_accel * (1.0 - speed / kit.run_speed),
                    None => held_run_step(kit, speed),
                }
            }
            Ground::Dash { n, let_go: true } => {
                (speed - if n >= kit.dash_brake_from { kit.dash_brake } else { kit.ground_brake }).max(0.0)
            }
            Ground::RunBrake(1) => {
                // The brake's first frame moves the run's speed less the brake, and leaves it no faster than the dash: Captain Falcon
                // moved 2.447 (2.552 less 0.105) logging 1.98, then 1.875; Fox 2.287 logging 2.09 (ground captures, 2026-11-18).
                let first = (speed - kit.ground_brake).max(0.0);
                x += way * first;
                out.push(GroundFrame { x, speed: first.min(kit.dash_speed), state });
                speed = first.min(kit.dash_speed);
                continue;
            }
            Ground::RunBrake(_) | Ground::Stopped | Ground::Walk => (speed - kit.ground_brake).max(0.0),
        };
        // The frame the dash gets moving shows its speed; the partner moves from the next.
        if !matches!(state, Ground::Dash { .. } if moving <= 2) {
            x += way * speed;
        }
        if let Some(l) = lead.filter(|_| t < 5) {
            x += l.carry[t as usize];
        }
        out.push(GroundFrame { x, speed, state });
    }
    out
}

/// Which ground attacks an input on a frame in this state brings out (milestone 3): the same 12 captures as `ground_path`.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct GroundStarts {
    pub jab: bool,
    pub tilt: bool,
    pub forward_smash: bool,
    pub up_smash: bool,
    pub down_smash: bool,
    pub dash_attack: bool,
    pub jump: bool,
    /// A side or up special (`GroundKind::Special`); `special_run`: a neutral or down special (`GroundKind::SpecialRun`).
    pub special: bool,
    pub special_run: bool,
}

impl GroundStarts {
    pub fn allows(&self, kind: GroundKind) -> bool {
        match kind {
            GroundKind::Jab => self.jab,
            GroundKind::Tilt => self.tilt,
            GroundKind::ForwardSmash => self.forward_smash,
            GroundKind::UpSmash => self.up_smash,
            GroundKind::DownSmash => self.down_smash,
            GroundKind::DashAttack => self.dash_attack,
            // A grab comes out where a jab does; the pivot grab only from its own search (`plan_ground`).
            GroundKind::Grab => self.jab,
            GroundKind::PivotGrab => false,
            // Specials (TAIGA-1-US-6, TAIGA-1-US-7): standing, walking, stopped, out of the brake as a jab; out of a dash only the side
            // and up specials, out of a run all four (the dash and run capture sp2, 2026-11-25: a neutral or down special pressed on
            // the dash's frame 4 didn't come out, Captain Falcon and Ryu alike).
            GroundKind::Special => self.special,
            GroundKind::SpecialRun => self.special_run,
        }
    }
}

/// A ground attack as the planner sees it (milestone 3): which states an input brings it out of (`ground_starts`), and how the stick
/// goes with its input.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum GroundKind {
    Jab,
    /// The forward, up and down tilts.
    Tilt,
    ForwardSmash,
    UpSmash,
    DownSmash,
    DashAttack,
    /// The standing grab (as a jab, and turned round out of a standing turn: `GroundPlan::stand_turn`).
    Grab,
    /// The pivot grab (CATCH_TURN): out of a dash, the stick back with the grab.
    PivotGrab,
    /// A side or up special (TAIGA-1-US-6, -7): the special button with the stick forward or up. Also out of a dash.
    Special,
    /// A neutral or down special: the special button with the stick neutral or down. Not out of a dash (a run's is fine).
    SpecialRun,
}

impl GroundKind {
    /// Its input keeps the stick along the dash (the forward smash's flick, a dash attack pressed with the stick held), so the frame it
    /// shows on moves as a held dash does; the rest let it go. A dash attack is only planned this way (`plan_ground`).
    fn holds_stick(self) -> bool {
        matches!(self, GroundKind::ForwardSmash | GroundKind::DashAttack)
    }
}

/// How a ground attack moves the partner (`ground_attack_path`), from its kit (`kit::FighterKit::ground_motion`).
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct GroundMotion {
    pub kind: GroundKind,
    /// Its motion moves the fighter (motion_list.bin's move flag): from its second frame on the root motion (`Move::root_along`,
    /// `root_up`) replaces the speed. Else the speed slides on, less `ground_brake` a frame.
    pub moves: bool,
    /// An up or down smash's start (ATTACK_HI4_START, ATTACK_LW4_START), in frames: from its second frame through the attack's first
    /// after it, the speed loses `start_brake` times `ground_brake` a frame. 0 for the other moves.
    pub start: u32,
    /// How many times `ground_brake` that start loses a frame: `SMASH_START_BRAKE` pressed in a dash or a run; 1 out of a walk, the
    /// run's brake or a stop (the second ground capture and the box's first new-build lane runs, 2026-11-20).
    pub start_brake: f32,
    /// Frames its stick goes on before the press, which must come after the reaction and after the dash's stick: the down tilt
    /// crouches 2 first (the ground capture's input). 0 for the rest.
    pub lead: u32,
    /// Its input points the stick along the facing it's done in (the forward tilt's), so out of a dash let go it can face back,
    /// against the dash: a turnaround. The user's "dash back ftilt ... facing the [player]" (2026-11-20); the second ground capture
    /// (Mario: a dash back with a tilt toward where it started, pressed on its frame 8 or 9) brought the forward tilt out on the
    /// dash's frame 15 facing back, its first frame moving the dash's speed less the brake the way it dashed, then its own root.
    pub reverses: bool,
    /// Its first frame's step along its facing when the move sets its own speed (the dash grab: Falcon 1.567 out of any dash or run,
    /// PC lane gr1), in place of the speed it came out of. 0: none.
    pub first_step: f32,
    /// A special's speed carried from what it was pressed out of (`gcarry`, TAIGA-1-US-7): its second frame moves `carry.0` times
    /// the speed it came out of, each later one `carry.1` less, down to none, on top of its root. None: the move's own rule
    /// (`moves`, the brake). The dash and run capture (sp2): Ryu's up special out of a dash 0.48, 0.37, 0.26 ... from 1.76;
    /// Captain Falcon's specials none.
    pub carry: Option<(f32, f32)>,
    /// A special reversed (B-reversed) with the stick held back after its press (`grev`, TAIGA-1-US-7): where it takes the partner
    /// from standing, out of a dash and out of a run, measured. None: not reversed.
    pub rev: Option<RevSpecial>,
    /// The same special pressed as a turnaround (`gturn`, TAIGA-1-US-27): the stick against the facing at `TURN_PRESS_X` on the
    /// press, so it turns as it starts.
    pub turn: Option<RevSpecial>,
    /// A wavebounce (`gwave`, TAIGA-1-US-27): the turnaround press, then the stick back `REV_HOLD` frames; it ends facing the way
    /// it had, its paths read as a reversed special's.
    pub wave: Option<RevSpecial>,
    /// The reversed path this plan moves by (`plan_ground` sets it from `rev` and the speed it came in at): `ground_attack_path`
    /// takes the partner along it in place of the root and the carried speed.
    pub rev_on: Option<RevPath>,
    /// Motion frames its status skips at its start: its boxes come that many frames sooner after the press. A pivot grab j frames
    /// into the run's turnaround starts its catch_turn motion on frame j + 1 (PC lane dd5, the four fighters: Mario's box on the
    /// grab's frame 10, 9, 8, 7 for j = 0 to 3, Donkey Kong's 12 to 9). 0 for the rest.
    pub skip: u32,
    /// A projectile special (`gdetach`, TAIGA-1-US-28): from this attack frame on its boxes are a projectile's, out on its own from
    /// where the partner was on that frame, so they stay there however the partner slides on (out of a dash or a run). 0: the boxes
    /// are the partner's own and move with it.
    pub detach: u32,
    /// The up special jump-canceled out of a run (`gjc`, TAIGA-1-US-31): the jump on the run's frame, the up special on the next (its
    /// jump squat's second frame). Its first frame moves `.0` times the speed the squat moved, then `.1` times that, `.2` less each
    /// frame (as `carry`), on top of its root. None: not planned.
    pub jc_carry: Option<(f32, f32, f32)>,
}

impl GroundMotion {
    /// Where boxes out on attack frame `n` are measured from, given the partner's place on each attack frame (`ground_attack_path`):
    /// the partner's place then, or, for a projectile's boxes (`detach`), its place on the frame the projectile left it.
    pub fn box_origin(&self, pos: &[(f32, f32)], n: u32) -> (f32, f32) {
        let k = if self.detach > 0 && n >= self.detach { self.detach } else { n };
        pos[(k as usize).max(1).min(pos.len()) - 1]
    }
}

/// An up or down smash's start brakes this many times the ground brake (Mario's up smash out of a dash: 1.658, 1.454, 1.25, his
/// ground_brake 0.102; the cast's ground captures, 2026-11-19).
pub const SMASH_START_BRAKE: f32 = 2.0;

/// The frames a reversed special's path is kept for (`RevPath`).
pub const REV_FRAMES: usize = 64;
/// After the press, the stick is held toward the reversed facing this many frames (the capture's, sp3: `test_script`'s
/// `SP_REV_FRAMES`).
pub const REV_HOLD: u32 = 8;
/// A turnaround press's stick (`GroundPlan::tpress`): this far against the facing with the special, short of the side special
/// (the turnaround trials sp8 and sp8b, TAIGA-1-US-27: the neutral special turned on its frame 1 at 40 to 76, not at 32 or less;
/// 88 and more was the side special; on 7 of 12 fighters, the others' neutral specials never turn this way).
pub const TURN_PRESS_X: i8 = 52;
/// A neutral special pressed in a dash waits for the dash's end: pressed on its frame 8 it came out on its frame 14 or 15, with the
/// stick as it was then (the cast capture sp9, 44 fighters; on frame 4 the press was lost, as story 11's sp3 found). So a turnaround
/// or wavebounce out of a dash is the run's (`gturn`/`gwave` r=): no kit has a d= path, and one pressed before this frame would be lost.
pub const SPECIAL_N_DASH_FROM: u32 = 8;

/// A reversed special's measured path (the sp3 capture, TAIGA-1-US-7, 2026-11-26): `dx[k - 1]` is how far along the facing it had
/// before the press the partner is on the special's frame k, from where it was the frame before frame 1; `vin` the speed it came in
/// at (0 standing). `n` 0: none.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct RevPath {
    pub dx: [f32; REV_FRAMES],
    pub n: u8,
    pub vin: f32,
}

impl RevPath {
    pub const NONE: RevPath = RevPath { dx: [0.0; REV_FRAMES], n: 0, vin: 0.0 };

    /// On frame k (from 1); past its end, its last.
    pub fn at(&self, k: u32) -> f32 {
        if self.n == 0 {
            return 0.0;
        }
        self.dx[(k.max(1) as usize - 1).min(self.n as usize - 1)]
    }

    /// The path for coming in at `v` (along the old facing): the standing path `g` plus this one's difference from it in
    /// proportion to v over this one's speed in (as `gcarry`, the carried part scales with the speed).
    pub fn blend(&self, g: &RevPath, v: f32) -> RevPath {
        let mut out = RevPath { n: self.n, vin: v, ..RevPath::NONE };
        let share = if self.vin > 0.0 { (v / self.vin).max(0.0) } else { 1.0 };
        for k in 0..self.n as usize {
            let base = if g.n > 0 { g.at(k as u32 + 1) } else { 0.0 };
            out.dx[k] = base + (self.dx[k] - base) * share;
        }
        out
    }
}

/// A special's reversed paths (`grev`): from standing (`g`), out of a dash (`d`) and out of a run (`r`); `turn` the special's frame its
/// facing flips on (its boxes come no sooner: the kit leaves out one whose box comes before it).
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct RevSpecial {
    pub turn: u8,
    pub g: RevPath,
    pub d: RevPath,
    pub r: RevPath,
}

/// Where a ground attack has the partner on each of its frames from 1 (the first): its position along the ground and its root's
/// height. Frame 1 is the ground path's own frame (at `x1`, moving `v1`, signed: the dash, run or brake it came out of, with the stick
/// as its input leaves it); after it, per `GroundMotion`. The partner faces `lr`.
///
/// Against the ground capture pass of all 77 partners (the agent repo's `.lab/partner/hurtfiles/gm_attack.py`, 2026-11-19): 557 of the
/// 610 captured moves within 0.05 units on every frame up to their last box (standing, and out of a dash, a run, its brake, a turn and
/// a dash back). The rest are mostly moves the generator already has trouble with (Bayonetta's, Hero's, Terry's, Sora's, Villager's,
/// Isabelle's, Inkling's, Sephiroth's), left out by the kit (`kit::FighterKit::ground_planned`).
pub fn ground_attack_path(kit: &Kit, m: &GroundMotion, lr: f32, x1: f32, v1: f32, frames: u32) -> Vec<(f32, f32)> {
    let root = |v: &[f32], k: u32| if k == 0 || v.is_empty() { 0.0 } else { v[(k as usize).min(v.len()) - 1] };
    let (along, up) = (kit.attack.root_along, kit.attack.root_up);
    let mut out = Vec::with_capacity(frames as usize);
    // Motion frames skipped (`GroundMotion::skip`): before the status starts, where its first frame is (no boxes come out there).
    for _ in 0..m.skip.min(frames) {
        out.push((x1, 0.0));
    }
    let frames = frames - m.skip.min(frames);
    // A reversed special (`GroundMotion::rev_on`): measured along the facing it had before (against `lr`), from the frame before.
    if let Some(p) = &m.rev_on {
        let x0 = x1 - v1;
        for k in 1..=frames {
            out.push((x0 - lr * p.at(k), root(up, k.saturating_sub(1))));
        }
        return out;
    }
    let (mut x, mut v) = (x1, v1);
    for k in 1..=frames {
        if k > 1 {
            let slows = |v: f32, by: f32| v.signum() * (v.abs() - by).max(0.0);
            v = if let Some((mul, brake)) = m.carry {
                v1.signum() * (mul * v1.abs() - brake * (k - 2) as f32).max(0.0)
            } else if m.start > 0 && k <= m.start + 1 {
                slows(v, m.start_brake * kit.ground_brake)
            } else if m.moves {
                0.0
            } else {
                slows(v, kit.ground_brake)
            };
            // The root's motion frame k - 1 shows on attack frame k.
            x += v + lr * (root(along, k - 1) - root(along, k - 2));
        }
        out.push((x, root(up, k.saturating_sub(1))));
    }
    out
}

/// A jump-canceled up smash: the jump published on ground_path's frame t shows the jump squat on t + 2 and t + 3, the up smash (the
/// C-stick up, published on t + 1) on t + 4: the press counted as `JC_SQUAT` after the jump (attack frame k on start_on + press + k).
/// Two jump squat frames for Fox, Captain Falcon and Mario alike (jump squats of 3 and 4); the up smash on the jump squat's third
/// frame was too late: Fox jumped (the jump-cancel capture, PC lane jc4, 2026-11-22).
pub const JC_SQUAT: u32 = 2;
/// Out of a dash (not a dash back), the jump turned against it keeps this share of the dash's speed: Fox 2.09 -> 1.400, Captain Falcon
/// 1.98 -> 1.327, Mario 1.936 -> 1.297 (jc4).
pub const JC_TURN_KEEP: f32 = 0.67;
/// A jump-canceled up smash out of a run's turnaround moves by the turnaround's table (`Kit::turn_run`) for this many frames: the
/// turnaround's one, the jump squat's two and the up smash's first.
pub const JC_RUN_FRAMES: usize = 4;

/// Where a jump-canceled up smash turned against its dash has the partner on the up smash's first frame, and how it moves on
/// (`ground_attack_path`'s x1, v1 along `way`, and motion), from the dash's last frame at `x0` moving `v0` (jc4, Fox, Captain Falcon,
/// Mario):
/// - the two jump squat frames lose `ground_brake` each, from the dash's speed (a dash back) or `JC_TURN_KEEP` of it (a dash);
/// - out of a dash back the up smash's start then brakes as out of a dash (`SMASH_START_BRAKE`, its first frame included: Fox 1.975,
///   1.860, then 1.630, 1.400, then 1.285); out of a dash, once (Fox 1.285, 1.170, 1.055, 0.940; Mario alike; Captain Falcon braked
///   twice there, 0.907, 0.697: open).
pub fn jc_slide(kit: &Kit, m: &GroundMotion, x0: f32, v0: f32, way: f32, back: bool) -> (f32, f32, GroundMotion) {
    let b = kit.ground_brake;
    let slows = |v: f32, by: f32| (v - by).max(0.0);
    let s1 = slows(if back { v0 } else { v0 * JC_TURN_KEEP }, b);
    let s2 = slows(s1, b);
    let start_brake = if back { SMASH_START_BRAKE } else { 1.0 };
    let v1 = slows(s2, start_brake * b);
    let x1 = x0 + way * (s1 + s2 + v1);
    // Its first frame braked here, so the start has one frame less to brake in `ground_attack_path`.
    (x1, v1, GroundMotion { start: m.start.saturating_sub(1), start_brake, ..*m })
}

/// The dash frame from which a tilt input in a dash let go brings out the tilt: common.prc dash_enable_attack_frame (13) + 1.
pub const DASH_TILT_FROM: u32 = 14;
/// The last dash frame a smash input brings out the forward smash on (common.prc dash_s4_frame 6). The ground captures pressed it on
/// the input frames t = 2 and 6 (dash frames 1 and 5): a forward smash, then a dash attack. The PC lane's audit pair (m3audit,
/// 2026-11-19) pressed it on dash frame 5 for a planned forward smash and got the dash attack (status 41), and a dash attack pressed
/// with the stick held on dash frame 1 came out a forward smash (status 45). The sample batch (m3e) settled it: forward smashes
/// pressed on t = 2 to 4 (dash frames 1 to 3) came out, 7 of 7; on t = 5 (dash frame 4) a dash attack, 9 of 9. In the window a held
/// stick with A is the smash (`plan_ground` keeps a held dash attack out of it).
pub const DASH_SMASH_TO: u32 = 3;

/// The run's turnaround (TURN_RUN) lasts this many frames, and a tilt pressed on any of its first three comes out on the frame after
/// it (the third ground capture, 2026-11-21: Mario and Fox, the up, down and forward tilts pressed on turn frames 1, 2 and 3). Pressed
/// on its second or third, the tilt faces the turn's way; an up or down tilt on its first keeps the run's facing. The flick and the
/// tilt on one frame gave a dash attack. Each frame moves as the fighter's own table (`Kit::turn_run`: Fox's animation carries him
/// 0.35 a frame less than his speed); the tilt's first frame moves the last of them less `ground_brake`, or for 20 of the cast its
/// own measured value, which the table carries after its frames (the cast capture, 2026-11-22: Little Mac's animation holds him 0.7 a
/// frame back, so his tilt's first frame is 0.7 past the rule; Diddy's, Palutena's and Dedede's 0.15 to 0.22 short).
pub const TURN_RUN_FRAMES: u32 = 4;
/// The turnaround's frame the plan presses its tilt on (`TURN_RUN_FRAMES`): the second, so it faces the turn's way.
pub const TURN_RUN_PRESS: u32 = 2;

/// What an attack input on a frame in `state` brings out. In the captures, for all 12 fighters:
/// - standing: everything;
/// - in a dash: the dash attack on any frame (a tilt input too, until `DASH_TILT_FROM` in a dash let go), the up smash on any frame,
///   the forward smash up to `DASH_SMASH_TO`;
/// - in a run: the dash attack and the up smash. Any other attack input there is the dash attack: tilts, the jab, and the forward
///   and down smashes, pressed with the run's stick let go on the same frame (Mario, the second ground capture, 2026-11-20);
/// - braking out of a run: the tilt at once (Mario, Fox, Kirby, Peach, Zelda and the rest: a forward tilt 4 frames in), and the jab,
///   the down tilt and the smashes (Mario, the second capture: each pressed 3 frames after the stick was let go);
/// - walking (the second capture, Mario): the jab, the tilts and the smashes, each at once.
pub fn ground_starts(state: Ground) -> GroundStarts {
    let all = GroundStarts { jab: true, tilt: true, forward_smash: true, up_smash: true, down_smash: true, dash_attack: false, jump: true, special: true, special_run: true };
    match state {
        Ground::Wait | Ground::Stopped | Ground::Walk => all,
        // An attack input on the brake's first two frames comes out on its fifth anyway (BRAKE_ATTACK_FROM): left out, so the press
        // a plan makes is the frame the attack shows two frames after.
        Ground::RunBrake(n) if n >= BRAKE_ATTACK_FROM => all,
        Ground::RunBrake(_) => GroundStarts { jump: true, ..Default::default() },
        Ground::Dash { n, let_go } => GroundStarts {
            jab: false,
            tilt: let_go && n >= DASH_TILT_FROM,
            forward_smash: n <= DASH_SMASH_TO,
            up_smash: true,
            down_smash: false,
            dash_attack: true,
            jump: true,
            special: true,
            special_run: false,
        },
        Ground::Run => GroundStarts { up_smash: true, dash_attack: true, jump: true, special: true, special_run: true, ..Default::default() },
    }
}

/// The run's brake frame (from 1) an attack input may come on and show two frames later, on the brake's frame 5. The box's
/// new-build lane runs (2026-11-20, 10 Cloud pairs): pressed on the brake's first frame, 98 of 103 attacks came out 4 frames later
/// (on its fifth); on its second, 11 of 13 three frames later (its fifth); from its third, every one two frames later.
pub const BRAKE_ATTACK_FROM: u32 = 3;

/// A jab or tilt pressed in a dash (let go, or a dash back's) keeps this share of the dash's speed from its first frame (that frame
/// itself moves the dash's speed): Donkey Kong's up tilt 1.26 to 0.84, Yoshi's 1.03 to 0.69, the down tilt and forward tilt alike
/// where they don't move by their own motion; then `ground_brake` a frame as ever (the box's new-build lane runs, 2026-11-20). A
/// dash attack keeps it all, a smash loses its start brake (`SMASH_START_BRAKE`).
pub const DASH_TILT_KEEP: f32 = 2.0 / 3.0;

/// The walk's stick for its first `WALK_FULL_ON` frames: just under the dash's (common.prc dash_stick_x 0.85 is 107.95 of 127).
/// Full stick on the walk's second frame dashed; on its third it walks, faster than 107 throughout or 100 then full (the user,
/// 2026-11-20: "full stick is safe on third frame pretty sure but verify with capture"; Mario's second ground capture).
pub const WALK_FIRST_STICK: i8 = 107;
pub const WALK_FULL_ON: u32 = 2;
/// The most frames of walking planned (the capture's walk is 24).
pub const MAX_WALK: u32 = 24;

/// The partner's path along the ground walking from standing at `x` along `way` (its facing): the walk's stick (`WALK_FIRST_STICK`
/// then full) for `hold` frames from frame 0, then let go, for `frames` frames. Frames count as `ground_path`'s: the walk shows on
/// t = 2 without moving, moves `kit.walk[t - 3]` on t = 3 to hold + 1 (the last value past the table's end), then slides, less
/// `ground_brake` a frame (`Ground::Stopped`). An attack whose input is published on t = hold (or a crouch's, the down tilt's lead)
/// shows on hold + 2, having moved the walk's last speed less the brake: Mario's second ground capture, 2026-11-20, the forward and
/// down tilts and the smashes out of a 12-frame walk, frame for frame.
pub fn ground_walk_path(kit: &Kit, x: f32, way: f32, hold: u32, frames: u32) -> Vec<GroundFrame> {
    let (mut x, mut speed) = (x, 0.0f32);
    let mut out = Vec::with_capacity(frames as usize);
    for t in 0..frames as i64 {
        let held = t <= hold as i64 + 1;
        let state = if t < 2 {
            Ground::Wait
        } else if held {
            Ground::Walk
        } else {
            Ground::Stopped
        };
        speed = match state {
            Ground::Walk if t >= 3 => kit.walk.get(t as usize - 3).or(kit.walk.last()).copied().unwrap_or(0.0),
            Ground::Stopped => (speed - kit.ground_brake).max(0.0),
            _ => 0.0,
        };
        x += way * speed;
        out.push(GroundFrame { x, speed, state });
    }
    out
}

/// A return on the ground (milestone 3): a ground attack where the partner stands, or out of a dash (forward, or back, which turns
/// it round). Offsets as `Plan`'s: an input applied on offset p shows on p + 1. The dash's stick is applied on `start_on` (ground_path's
/// frame t is on offset start_on - 1 + t), and the attack's input on `start_on + press`; standing, the attack's on `start_on`
/// (`press` 0). Either way the attack's frame k shows on offset start_on + press + k.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct GroundPlan {
    pub start_on: u32,
    /// A dash first, held `hold` frames (`ground_path`'s hold), and whether it's a dash back.
    pub dash: bool,
    /// A walk first (`ground_walk_path`), held `hold` frames along its facing.
    pub walk: bool,
    /// Out of the dash, the attack faces against it (`GroundMotion::reverses`): the dash goes the other way from `lr`.
    pub turns: bool,
    pub back: bool,
    /// Out of the run's turnaround (`TURN_RUN_FRAMES`): the stick flicked against the run on ground_path's frame `hold`, and the tilt
    /// pressed on `press` - 2 (the turnaround's `TURN_RUN_PRESS`th frame). `press` is still the frame its timing counts from: the
    /// attack's frame k shows on start_on + press + k as ever. `lr` is the turned facing, so `turns` is set too.
    pub turn_run: bool,
    /// A jump-canceled up smash (`JC_SQUAT`): the dash's stick held to ground_path's frame `hold`, the jump published on `press` - 2
    /// with the stick against the dash (the jump squat turns the partner round), the up smash (the C-stick up) on `press` - 1. `lr`
    /// is the turned facing; `turns` is set too.
    pub jc: bool,
    /// A standing grab turned round (the user, 2026-11-22: "you can standing grab out of turnaround"): the stick back at turn range
    /// (`STAND_TURN_STICK`) on `start_on`, the grab on `start_on + press` (1 frame later); `lr` the turned facing.
    pub stand_turn: bool,
    /// A reversed special (`GroundMotion::rev`, TAIGA-1-US-7): pressed as ever for the facing it had (`-lr`; the side special with the
    /// stick toward `lr`), then the stick toward `lr` for `REV_HOLD` frames. `lr` is the reversed facing; `turns` is set too.
    pub brev: bool,
    /// A turnaround press (`GroundMotion::turn`, `wave`, TAIGA-1-US-27): the special pressed with the stick at `TURN_PRESS_X`
    /// against the facing it had. Alone, `lr` is the turned facing (`turns` set); with `brev` (a wavebounce), `lr` is the facing it
    /// had and keeps, the stick toward it for `REV_HOLD` frames after the press.
    pub tpress: bool,
    /// A first dash before this one (`Lead`, `ground_leads`): a dash dance (its stick along the first dash's way for `lead_k`
    /// frames from `start_on - lead_pre`, then against it into this dash's) or a fox trot (along `lead_k` frames, let go one, along
    /// again into this dash's). `lead_back`: the first dash is a dash back from standing; `back` is then whether this one goes against
    /// the facing the partner started with.
    pub lead: LeadKind,
    pub lead_k: u32,
    pub lead_pre: u32,
    pub lead_back: bool,
    /// The dash's stick, of 127: part sticks (`PART_STICKS`) run slower (`with_stick`).
    pub stick: i8,
    pub hold: u32,
    /// The attack's input, published on ground_path's frame `press`.
    pub press: u32,
    /// The facing the attack has: the partner's, or after a dash back the other way.
    pub lr: f32,
    /// As `Plan`'s.
    pub hit_on: u32,
    pub hit_frame: u32,
    pub margin: f32,
    pub robust: bool,
    pub deep: bool,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct GroundPlanned {
    pub plan: GroundPlan,
    pub miss: Option<Miss>,
}

/// The best of several ground plans that land (`miss` none), for one return with more than one way to do it (TAIGA-1-US-9: Grab
/// with a facing, planned as the standing, dash and pivot grab that have it): one that lands by `THIN_MARGIN` or more first; then
/// robust and deep; then the soonest hit; then the widest margin. Each candidate is tagged (`T`: its hit) and comes back with its
/// plan. None: none lands.
pub fn best_ground<T: Copy>(cands: &[(T, Option<GroundPlanned>)]) -> Option<(T, GroundPlanned)> {
    let key = |p: &GroundPlan| (p.margin < THIN_MARGIN, !(p.robust && p.deep), p.hit_on, -p.margin);
    cands
        .iter()
        .filter_map(|(t, p)| p.filter(|p| p.miss.is_none()).map(|p| (*t, p)))
        .min_by(|(_, a), (_, b)| key(&a.plan).partial_cmp(&key(&b.plan)).unwrap_or(core::cmp::Ordering::Equal))
}

/// A dash held this long at most before a ground attack, as a run before a jump (`MAX_RUN`).
pub const GROUND_MAX_HOLD: u32 = MAX_RUN;
/// After letting a dash go, an attack's input up to this many frames after the first it may come on (`ground_starts`).
pub const GROUND_LET_GO_WAIT: u32 = 16;

/// Heights for `attack_at` on the ground: it ends a move on its last airborne frame, and a ground attack has none.
static GROUND_HOP: [f32; 256] = [0.0; 256];

/// Plans a return on the ground with `kit.attack` (a ground hit's `Move`: `kit::FighterKit::ground_attack`) moving as `m`, from a partner
/// standing at `x` (on the ground at `y`) facing `facing`, against `target`. `earliest`: the first offset an input may be applied on, as
/// `plan`'s. `room`: how far it may go along its facing and against it, (ahead, behind), short of the stage's edge, through the
/// attack. `run_room`: how far its dash may take it before the attack, short of the other fighters on the ground as well; the attack
/// itself slides through them (Donkey Kong's dash attack carries him 58 units, so with the run's room cut short of P1 none ever fit:
/// the box sweep's 24 "busy" dash attack reps against Cloud, 2026-11-20). `faces`: the
/// facing the attack must have, if it must (a move that sends ahead or behind returns the target only facing one way). Tries the attack
/// standing, applied on `earliest` to `MAX_WAIT` later; out of a dash held (the forward smash and dash attack, the stick on through
/// it) pressed on each of its frames; and out of a dash let go after 1 to `GROUND_MAX_HOLD` frames, pressed from the first frame
/// `ground_starts` allows it for `GROUND_LET_GO_WAIT` more. Ranks plans as `plan` does.
pub fn plan_ground(kit: &Kit, m: &GroundMotion, x: f32, y: f32, facing: f32, room: (f32, f32), run_room: (f32, f32), faces: Option<f32>,
                   target: &Target, earliest: u32) -> Option<GroundPlanned> {
    let earliest = earliest.max(1);
    let gk = Kit { hop: &GROUND_HOP, jostle: NO_JOSTLE, ..*kit };
    let kit = &gk;
    let boxes = Boxes::new(kit);
    let frames = boxes.frames.len() as u32;
    if frames < 2 {
        return None;
    }
    let bounds: Vec<Option<Bound>> = target.shapes.iter().map(|s| s.as_deref().map(bound)).collect();
    let first_box = kit.attack.boxes.iter().map(|b| b.frame).min().unwrap_or(1);
    let horizon = target.lands.unwrap_or(target.path.len()) as u32;
    let mut best: Option<GroundPlan> = None;
    let mut closest: Option<(GroundPlan, f32)> = None;
    let mut soonest: Option<GroundPlan> = None;
    let (mut wrong_box, mut wrong_way, mut earliest_window) = (false, false, u32::MAX);
    let rank = |q: &GroundPlan| (2 - q.robust as u8 - q.deep as u8, !q.robust as u8, -q.margin.min(WANTED_MARGIN), q.hit_on, -q.margin);
    // One attack: applied on offset `applied`, its first frame at x1 moving v1, facing lr.
    // Whether `best` is robust and deep yet (`best` itself is borrowed by `attack`).
    let good = core::cell::Cell::new(false);
    let mut attack = |p: GroundPlan, x1: f32, v1: f32, mm: &GroundMotion| {
        // A test rep that asks for the jump-cancel (`jc=1`, TAIGA-1-US-31) takes only those plans.
        if ONLY_JC.load(core::sync::atomic::Ordering::Relaxed) && !p.jc {
            return;
        }
        // Its motion's frame k shows on applied + k: a status that skips motion frames (`GroundMotion::skip`) is pressed later.
        let applied = p.start_on + p.press - mm.skip;
        if applied + first_box > horizon && earliest_window != u32::MAX {
            return;
        }
        // A plan robust, deep and at the preferred margin is only beaten by one that hits sooner (`rank`): an attack whose first box
        // comes after it can't. Zelda's up smash (a multi-hit followed through its holds, `held`) took up to 100 ms a plan on the
        // PC lane's recomp before this (sample batch m3d, 2026-11-19).
        if best.map_or(false, |b| b.robust && b.deep && b.margin >= WANTED_MARGIN && applied + first_box > b.hit_on) {
            return;
        }
        let pos = ground_attack_path(kit, mm, p.lr, x1, v1, frames);
        // Not past the stage's edge, through the attack (a dash attack's root carries Mario 28 units on).
        if pos.iter().any(|&(px, _)| (px - x) * facing > room.0 || (x - px) * facing > room.1) {
            return;
        }
        let at = |n: u32| {
            let (px, up) = mm.box_origin(&pos, n);
            (px, y + up)
        };
        let trial = |t: &Target| attack_at(kit, &boxes, p.lr, 1, applied + 1, 1, t, &bounds, &[], at);
        let t = trial(target);
        if t.window_on < earliest_window {
            earliest_window = t.window_on;
            soonest = Some(GroundPlan { hit_on: t.window_on, margin: f32::NEG_INFINITY, ..p });
        }
        match t.hit {
            Some((hit_on, hit_frame, margin, Hit::Good)) => {
                let q = GroundPlan { hit_on, hit_frame, margin, ..p };
                let beats = |q: &GroundPlan| best.map_or(true, |b| rank(q).partial_cmp(&rank(&b)) == Some(core::cmp::Ordering::Less));
                let good_with = |hurt: Hurt, grow: f32| matches!(trial(&Target { hurt, grow, ..*target }).hit, Some((_, _, _, Hit::Good)));
                let robust = beats(&GroundPlan { robust: true, deep: true, ..q }) && good_with(HURT_ENVELOPE, SHAPE_SLACK);
                let deep = beats(&GroundPlan { robust, deep: true, ..q }) && good_with(HURT_CORE, -SHAPE_SLACK);
                let q = GroundPlan { robust, deep, ..q };
                if beats(&q) {
                    best = Some(q);
                    good.set(good.get() || (q.robust && q.deep));
                }
            }
            Some((_, _, _, Hit::WrongHitbox)) => wrong_box = true,
            Some((_, _, _, Hit::WrongWay)) => wrong_way = true,
            None => {
                if closest.map_or(true, |(_, g)| t.closest < g) && t.closest < f32::MAX {
                    closest = Some((GroundPlan { hit_on: t.window_on, margin: -t.closest, ..p }, t.closest));
                }
            }
        }
    };
    let plain = GroundPlan {
        start_on: earliest,
        dash: false,
        walk: false,
        turns: false,
        back: false,
        turn_run: false,
        jc: false,
        stand_turn: false,
        brev: false,
        tpress: false,
        lead: LeadKind::None,
        lead_k: 0,
        lead_pre: 0,
        lead_back: false,
        stick: 127,
        hold: 0,
        press: 0,
        lr: facing,
        hit_on: 0,
        hit_frame: 0,
        margin: 0.0,
        robust: false,
        deep: false,
    };
    let faces_ok = |lr: f32| faces.map_or(true, |f| f * lr > 0.0);
    // Standing. The plan's first input is the lead's (`GroundMotion::lead`), the press `lead` frames later.
    if ground_starts(Ground::Wait).allows(m.kind) && faces_ok(facing) {
        for a in earliest + m.lead..=earliest + m.lead + MAX_WAIT {
            attack(GroundPlan { start_on: a, ..plain }, x, 0.0, m);
        }
    }
    // A special reversed from standing (the user, 2026-11-26: "teach the planner how to B Reverse"): facing back, along its measured
    // path (`grev`).
    if let Some(r) = m.rev.filter(|r| r.g.n > 0) {
        if ground_starts(Ground::Wait).allows(m.kind) && faces_ok(-facing) {
            let rm = GroundMotion { rev_on: Some(r.g), ..*m };
            for a in earliest..=earliest + MAX_WAIT {
                attack(GroundPlan { start_on: a, lr: -facing, turns: true, brev: true, ..plain }, x, 0.0, &rm);
            }
        }
    }
    // Turnaround and wavebounce from standing (TAIGA-1-US-27): the turnaround faces back along its measured path (`gturn`); the
    // standing wavebounce (`gwave`) keeps the facing, along its own.
    if ground_starts(Ground::Wait).allows(m.kind) {
        if let Some(t) = m.turn.filter(|t| t.g.n > 0 && faces_ok(-facing)) {
            let tm = GroundMotion { rev_on: Some(t.g), ..*m };
            for a in earliest..=earliest + MAX_WAIT {
                attack(GroundPlan { start_on: a, lr: -facing, turns: true, tpress: true, ..plain }, x, 0.0, &tm);
            }
        }
        if let Some(w) = m.wave.filter(|w| w.g.n > 0 && faces_ok(facing)) {
            let wm = GroundMotion { rev_on: Some(w.g), ..*m };
            for a in earliest..=earliest + MAX_WAIT {
                attack(GroundPlan { start_on: a, brev: true, tpress: true, ..plain }, x, 0.0, &wm);
            }
        }
    }
    // A standing grab turned round: the stick back at turn range, the grab on the next frame; the turn hardly moves the partner
    // (Captain Falcon and Mario: under 0.3 units through the grab's boxes, pg2, 2026-11-22).
    if m.kind == GroundKind::Grab && faces_ok(-facing) {
        for a in earliest..=earliest + MAX_WAIT {
            attack(GroundPlan { start_on: a, press: 1, lr: -facing, turns: true, stand_turn: true, ..plain }, x, 0.0, m);
        }
    }
    // Out of a walk along its facing, for 2 to `MAX_WALK` frames (the user's audit, 2026-11-20: from standing Mario's down tilt and
    // down smash missed by 0.24, 0.12 and 5.5 units, where a dash takes too long to let a tilt or a down smash out): the attack's
    // input on the walk's last frame, or as late as `MAX_WAIT` after it, standing. The walk's room is the dash's (short of the others).
    // Out of the walk (the second capture: Mario, Zelda, Fox), a smash's start loses `ground_brake` a frame, not
    // `SMASH_START_BRAKE` times it as out of a dash; and a forward smash pressed on the walk's last frame moves its first frame at the
    // walk's next speed (its input holds the stick full), where the other attacks move the walk's last less the brake.
    if !kit.walk.is_empty() && faces_ok(facing) {
        let walk_room = run_room.0.min(room.0);
        let frames = MAX_WALK + m.lead + MAX_WAIT + 4;
        let walk_m = GroundMotion { start_brake: 1.0, ..*m };
        for hold in 2..=MAX_WALK {
            let path = ground_walk_path(kit, x, facing, hold, frames);
            if (path[hold as usize + 1].x - x) * facing > walk_room {
                break;
            }
            let on = (m.kind == GroundKind::ForwardSmash).then(|| ground_walk_path(kit, x, facing, hold + 1, hold + 3));
            let walked = GroundPlan { walk: true, hold, ..plain };
            for press in hold + m.lead..=hold + m.lead + MAX_WAIT {
                let f = match &on {
                    Some(on) if press == hold => on[press as usize + 2],
                    _ => path[press as usize + 2],
                };
                if ground_starts(path[press as usize].state).allows(m.kind) && (f.x - x) * facing <= walk_room {
                    attack(GroundPlan { press, ..walked }, f.x, facing * f.speed, &walk_m);
                }
            }
        }
    }
    // Out of a dash: ground_path's frame t + 2 is the attack's first (its input published on t shows two frames later).
    let tail = GROUND_MAX_HOLD + GROUND_LET_GO_WAIT + DASH_TILT_FROM + 3;
    let ways = |w: f32| if w * facing > 0.0 { run_room.0.min(room.0) } else { run_room.1.min(room.1) };
    let mut legs: Vec<(f32, bool, Option<Lead>, i8)> = vec![(facing, false, None, 127), (-facing, true, None, 127)];
    if kit.lead_dashes {
        for (w, b, l) in ground_leads(kit, x, facing) {
            let way1 = if l.kind == LeadKind::Dance { -w } else { w };
            if l.reach <= ways(way1) && earliest + l.pre + 4 < horizon + 30 {
                legs.push((w, b, Some(l), 127));
            }
        }
    }
    // A run at part stick (the user, 2026-11-23: "you can actually control the distance of the initial dash by controlling the X
    // value of the L stick"), only where the run is the rule's (no captured run table) and the kit knows its run_accel_mul.
    if kit.run_accel_stick > 0.0 && kit.run_start.is_empty() && kit.run_lerp == 0.0 {
        for s in PART_STICKS {
            legs.push((facing, false, None, s));
            legs.push((-facing, true, None, s));
        }
    }
    let full_kit = *kit;
    for (way, back, lead, stick) in legs {
        let stick_kit = if stick < 127 { with_stick(&full_kit, stick as f32 / 127.0) } else { full_kit };
        let kit = &stick_kit;
        // A dance or trot only where nothing without one is robust and deep: they take 3 to 7 times as long to plan (Captain
        // Falcon's kit on the PC, 2026-11-23: an up smash's worst 0.65 ms without, 2.6 ms with).
        if (lead.is_some() || stick < 127) && good.get() {
            break;
        }
        let lead = lead.as_ref();
        let x0 = lead.map_or(x, |l| l.x);
        let gp = |hold: u32, frames: u32| ground_path_led(kit, x0, way, back, hold, frames, lead);
        let room = ways(way);
        // A dance's or trot's first presses are on the first dash's moves: not modelled, so none before the plan's dash's frame 5.
        let min_press = if lead.is_some() { 5 } else { 0 };
        let mut attack = |p: GroundPlan, x1: f32, v1: f32, mm: &GroundMotion| {
            if p.press >= min_press {
                attack(p, x1, v1, mm)
            }
        };
        // Facing the dash's way, or (a move whose input points its facing, the forward tilt) turned round against it once a tilt
        // comes out of the dash let go (`Ground::Dash { n >= DASH_TILT_FROM }`).
        let along = faces_ok(way);
        let turned = m.reverses && faces_ok(-way);
        let dashed = match lead {
            Some(l) => GroundPlan { dash: true, back: way * facing < 0.0, lr: way, start_on: earliest + l.pre, lead: l.kind, lead_k: l.k, lead_pre: l.pre, lead_back: l.back, stick, ..plain },
            None => GroundPlan { dash: true, back, lr: way, stick, ..plain },
        };
        let inside = |gx: f32| (gx - x) * way <= room;
        // Out of the run's turnaround (the user, 2026-11-21: "on frame 1 of running turnaround you can utilt", and the down and
        // forward tilts): the stick held `hold` frames into the run, flicked back on frame `hold`, the tilt on the turnaround's
        // `TURN_RUN_PRESS`th frame. The run's last frame is ground_path's hold + 1, the turnaround's hold + 2 to hold + 5, the tilt's
        // first hold + 6 (Mario's and Fox's captures): facing against the run, sliding on the run's way. Any tilt, the up and down
        // ones too: they face back after it, which no other dash plan gives them.
        // Only for a fighter whose turnaround was captured (a kit with `turn_run`): its moves are `turn_run_moves`' rule.
        let table = if m.reverses && !kit.turn_run_f.is_empty() { kit.turn_run_f } else { kit.turn_run };
        let frames = 1 + TURN_RUN_FRAMES as usize;
        if m.kind == GroundKind::Tilt && table.len() >= frames && faces_ok(-way) {
            let path = gp(GROUND_MAX_HOLD + 2, GROUND_MAX_HOLD + 3);
            for hold in 1..=GROUND_MAX_HOLD {
                let last = path[hold as usize + 1];
                if last.state != Ground::Run || !inside(last.x) {
                    continue;
                }
                // The rule (`turn_run_moves`): the flick, then the stick toward the new facing on the turnaround's 2nd frame, the
                // tilt's on its 3rd (the forward tilt's at `TURN_TILT_STICK`). The tables' measured tilt starts aren't used: Little
                // Mac's (0.7 past his table's rule) and Diddy's (0.24 short) were the rule's in the game (PC lane tr6B).
                let sticks = if m.reverses { [1.0, TURN_TILT_STICK, 0.0] } else { [1.0, 0.0, 0.0] };
                let r = turn_run_moves(&full_kit, run_on(&path, hold as usize + 1), sticks);
                let gx = last.x + way * (r[0] + r[1] + r[2] + r[3]);
                let v1 = r[4];
                let x1 = gx + way * v1;
                // A forward tilt (straight or angled) out of the turnaround keeps its slide under its root: the slide brakes by
                // `ground_brake` a frame until the hit, and the root moves it as well (PC lane tr6C/tr8E, every such rep exact: Little
                // Mac 1.675, 1.559, ...; Diddy 1.467, 1.374, ...; Mario 1.372, 1.270, ...; Captain Falcon 1.343, 1.238, ...). Out of a
                // dash or standing, and the down tilt out of the turnaround, the move flag stops it (root only, exact).
                let slides = GroundMotion { moves: false, ..*m };
                let mm = if m.reverses { &slides } else { m };
                attack(GroundPlan { hold, press: hold + TURN_RUN_FRAMES, lr: -way, turns: true, turn_run: true, ..dashed }, x1, way * v1, mm);
            }
        }
        // A jump-canceled up smash turned against the dash (the user, 2026-11-22: "teach the planner about jump cancel upsmash ...
        // useful for moving backwards to space a forward-facing Usmash"): the jump on the dash's frame `t` with the stick against it,
        // the up smash on the next. Out of a dash back the partner faces you again sliding on away at the dash's speed; out of a dash
        // it faces back sliding on at `JC_TURN_KEEP` of it (`jc_slide`). Not out of a run: there the jump doesn't turn (the stick
        // must flick a frame before it, a run's turnaround, not modelled yet).
        if m.kind == GroundKind::UpSmash && faces_ok(-way) {
            let path = gp(GROUND_MAX_HOLD + 1, GROUND_MAX_HOLD + 3);
            for t in 1..=GROUND_MAX_HOLD {
                let Some(last) = path.get(t as usize + 1) else { break };
                if !matches!(last.state, Ground::Dash { .. }) {
                    break;
                }
                let held = gp(t, t + 2)[t as usize + 1];
                let (x1, v1, mm) = jc_slide(kit, m, held.x, held.speed, way, back);
                if inside(x1) {
                    attack(GroundPlan { hold: t, press: t + JC_SQUAT, lr: -way, turns: true, jc: true, ..dashed }, x1, way * v1, &mm);
                }
            }
        }
        // A pivot grab out of the dash (the user, 2026-11-22): the stick back with the grab on its frame `press` turns the partner
        // round (facing against the dash) with its grab boxes behind it, along the dash. It slides on: its first frame the dash's
        // speed less `ground_brake`, then `JC_TURN_KEEP` of that less the brake, then the brake a frame (Captain Falcon 2.16, 2.05,
        // 1.27, 1.16 ...; Mario 1.83, 1.73, 1.06, 0.96 ...: pg1).
        if m.kind == GroundKind::PivotGrab && faces_ok(-way) {
            let path = gp(u32::MAX / 2, GROUND_MAX_HOLD + 3);
            for press in 2..=GROUND_MAX_HOLD {
                let Some(&f) = path.get(press as usize + 1) else { break };
                if !matches!(f.state, Ground::Dash { .. } | Ground::Run) || f.speed <= 0.0 {
                    continue;
                }
                // Out of a run (the user, 2026-11-23: "fix ... pivot grab out of a run"): its first frame moves the run's speed less
                // the full stick's `run_accel` (at a part stick too), no faster than the dash, then it brakes by `ground_brake` a
                // frame, without the dash's `JC_TURN_KEEP` (PC lane dd5: Mario 1.6062 = 1.76 - 0.1538, at stick 108 1.3429 = 1.4967
                // - 0.1538; Donkey Kong 1.7543 = 1.8716 - 0.1173; Captain Falcon 1.98 out of 2.552 and 2.1702; then less the brake).
                let (v1, keep) = if f.state == Ground::Run {
                    ((run_on(&path, press as usize + 1) - full_kit.run_accel).min(kit.dash_speed).max(0.0), 1.0)
                } else {
                    ((f.speed - kit.ground_brake).max(0.0), JC_TURN_KEEP)
                };
                let x1 = f.x + way * v1;
                if inside(x1) {
                    attack(GroundPlan { hold: press, press, lr: -way, turns: true, ..dashed }, x1, way * v1 * keep, m);
                }
            }
            // A frame or more into the run's turnaround (`Kit::turn_run`): the stick flicked against the run on its frame `hold`, the
            // grab on `hold + j`. The partner moves the turnaround's first j frames; the turnaround's speed starts
            // at `dash_speed` and loses `run_accel` a frame (the first time no less than `ground_brake`), and the grab's first frame
            // moves the next such step, then brakes (PC lane dd5, the four fighters alike, at stick 108 too: Mario 1.936, 1.7822,
            // 1.6284, the grab 1.4747 three frames in; Donkey Kong 2.09, 1.967 (his brake 0.123 over his 0.1174), 1.8496).
            {
                let path = gp(GROUND_MAX_HOLD + 2, GROUND_MAX_HOLD + 3);
                for hold in 1..=GROUND_MAX_HOLD {
                    let last = path[hold as usize + 1];
                    if last.state != Ground::Run || !inside(last.x) {
                        continue;
                    }
                    // Its first frame moves the run's speed less `run_accel`, each later one its speed (Captain Falcon 2.376, 1.804,
                    // 1.628, the grab 1.452: the dd6 lane's rep 3 against Mario; the kit's turnaround table, 2.026, 1.454, 1.349, is
                    // short of that and isn't used here).
                    let (mut gx, mut v) = (last.x + way * (run_on(&path, hold as usize + 1) - full_kit.run_accel).max(0.0), kit.dash_speed);
                    for j in 1..TURN_RUN_FRAMES {
                        if j > 1 {
                            gx += way * v;
                        }
                        let step = if j == 1 { full_kit.run_accel.max(kit.ground_brake) } else { full_kit.run_accel };
                        v = (v - step).max(0.0);
                        let v1 = v;
                        let x1 = gx + way * v1;
                        if inside(x1) {
                            let skipped = GroundMotion { skip: j, ..*m };
                            attack(GroundPlan { hold, press: hold + j, lr: -way, turns: true, turn_run: true, ..dashed }, x1, way * v1, &skipped);
                        }
                    }
                }
            }
        }
        // Out of a run (`turn_run` and `jc` both): the stick flicked against the run on its frame `hold` (one frame of the run's
        // turnaround), the jump on `hold` + 1, the up smash on `hold` + 2. Until the up smash's first frame the partner moves as the
        // run's turnaround does (`Kit::turn_run`): Mario's capture 1.6062, 1.7822, 1.6802, 1.5782 (his table's frames 1 to 4), then the
        // start's double brake (jc4; Captain Falcon's alike where nothing pushed him).
        let jc_table = kit.turn_run;
        if m.kind == GroundKind::UpSmash && jc_table.len() > JC_RUN_FRAMES && faces_ok(-way) {
            let path = gp(GROUND_MAX_HOLD + 2, GROUND_MAX_HOLD + 3);
            for hold in 1..=GROUND_MAX_HOLD {
                let last = path[hold as usize + 1];
                if last.state != Ground::Run || !inside(last.x) {
                    continue;
                }
                // The turnaround's rule (`turn_run_moves`): the flick, the jump with the stick full toward the new facing, then the
                // C-stick up (the main stick let go).
                let r = turn_run_moves(&full_kit, run_on(&path, hold as usize + 1), [1.0, 0.0, 0.0]);
                let gx = last.x + way * (r[0] + r[1] + r[2] + r[3]);
                let v1 = r[3];
                if inside(gx) {
                    attack(GroundPlan { hold, press: hold + JC_SQUAT + 1, lr: -way, turns: true, turn_run: true, jc: true, ..dashed }, gx, way * v1, m);
                }
            }
        }
        // The up special jump-canceled out of a run (`GroundMotion::jc_carry`, TAIGA-1-US-31): the run's stick on through the jump on
        // frame `press` - 1 (the squat shows on `press` + 1, moving on at the run's speed), the up special on `press`. Its first frame
        // moves `first` times the squat's speed, then the carried part (`carry`) on its root.
        if let Some((first, mul, brake)) = m.jc_carry.filter(|_| along && lead.is_none() && stick == 127) {
            let path = gp(u32::MAX / 2, GROUND_MAX_HOLD + 3);
            for press in 3..=GROUND_MAX_HOLD {
                let Some(&sq) = path.get(press as usize + 1) else { break };
                if path[press as usize - 1].state != Ground::Run || sq.speed <= 0.0 {
                    continue;
                }
                let v1 = first * sq.speed;
                let x1 = sq.x + way * v1;
                let jm = GroundMotion { carry: Some((mul, brake)), ..*m };
                if inside(x1) {
                    attack(GroundPlan { hold: press + 1, press, jc: true, ..dashed }, x1, way * v1, &jm);
                }
            }
        }
        // A special reversed out of a dash or a run (`grev`): the stick on to the press, the special pressed for the dash's facing,
        // then the stick back; it faces against the dash, along its measured path out of a dash (`d`) or a run (`r`), the moving part
        // in proportion to the speed it comes in at.
        if let Some(r) = m.rev.filter(|_| faces_ok(-way) && lead.is_none() && stick == 127) {
            let path = gp(u32::MAX / 2, GROUND_MAX_HOLD + 3);
            for press in 2..=GROUND_MAX_HOLD {
                let Some(&f) = path.get(press as usize + 2) else { break };
                let rp = match path[press as usize].state {
                    Ground::Dash { .. } if r.d.n > 0 => r.d,
                    Ground::Run if r.r.n > 0 => r.r,
                    _ => continue,
                };
                let before = path[press as usize + 1];
                let rm = GroundMotion { rev_on: Some(rp.blend(&r.g, before.speed)), ..*m };
                if inside(f.x) {
                    attack(GroundPlan { hold: press + 1, press, lr: -way, turns: true, brev: true, ..dashed }, f.x, way * f.speed, &rm);
                }
            }
        }
        // A turnaround (`gturn`) or a wavebounce (`gwave`) out of a dash or a run (TAIGA-1-US-27), as the reversed special above:
        // the turnaround faces against the dash; the wavebounce keeps the dash's facing, its momentum turned back.
        for (sp, wave) in [(m.turn, false), (m.wave, true)] {
            let Some(r) = sp.filter(|_| faces_ok(if wave { way } else { -way }) && lead.is_none() && stick == 127) else { continue };
            let path = gp(u32::MAX / 2, GROUND_MAX_HOLD + 3);
            for press in 2..=GROUND_MAX_HOLD {
                let Some(&f) = path.get(press as usize + 2) else { break };
                let rp = match path[press as usize].state {
                    Ground::Dash { n, .. } if r.d.n > 0 && n >= SPECIAL_N_DASH_FROM => r.d,
                    Ground::Run if r.r.n > 0 => r.r,
                    _ => continue,
                };
                let before = path[press as usize + 1];
                let rm = GroundMotion { rev_on: Some(rp.blend(&r.g, before.speed)), ..*m };
                if inside(f.x) {
                    let p = if wave {
                        GroundPlan { hold: press + 1, press, lr: way, brev: true, tpress: true, ..dashed }
                    } else {
                        GroundPlan { hold: press + 1, press, lr: -way, turns: true, tpress: true, ..dashed }
                    };
                    attack(p, f.x, way * f.speed, &rm);
                }
            }
        }
        if !along && !turned {
            continue;
        }
        // Also a special out of a dash or a run held into its press (TAIGA-1-US-7): the stick on to the press, the special's own
        // stick on it (`GroundPlan::hold` past the press: the press's input wins).
        let special = matches!(m.kind, GroundKind::Special | GroundKind::SpecialRun);
        // A special only out of what its speed was measured from (`GroundMotion::carry`): a fighter left out of the dash and run
        // capture keeps its specials to standing, stopped and walking starts.
        let starts = |state: Ground| {
            ground_starts(state).allows(m.kind) && !(special && m.carry.is_none() && matches!(state, Ground::Dash { .. } | Ground::Run))
        };
        if (m.kind.holds_stick() || special) && along {
            let path = gp(u32::MAX / 2, GROUND_MAX_HOLD + 3);
            for press in 2..=GROUND_MAX_HOLD {
                let Some(&f) = path.get(press as usize + 2) else { break };
                // A move that sets its own first step (`GroundMotion::first_step`) moves that from the frame before.
                let f = if m.first_step > 0.0 { GroundFrame { x: path[press as usize + 1].x + way * m.first_step, speed: m.first_step, ..f } } else { f };
                // A held stick with A in the forward smash's window is the smash, not the dash attack.
                let smash_window = matches!(path[press as usize].state, Ground::Dash { n, .. } if n <= DASH_SMASH_TO);
                if m.kind == GroundKind::DashAttack && smash_window {
                    continue;
                }
                if starts(path[press as usize].state) && inside(f.x) {
                    attack(GroundPlan { hold: press + 1, press, ..dashed }, f.x, way * f.speed, m);
                }
            }
        }
        // A dash attack only with the stick held through its press: pressed after the stick was let go, the PC lane's sample batch
        // (m3d, 2026-11-19) got a jab (36) or no attack (33) of 69, against 22 dash attacks of 22 held.
        // A smash pressed out of the run's brake or once the dash has stopped loses `ground_brake` a frame through its start, as out
        // of a walk: the doubled brake is a dash's and a run's (the box's first new-build lane runs, 2026-11-20: down smashes out of
        // the brake went 1.2 to 2.3 units further than the doubled brake had them; the ground captures, Mario, Zelda and Fox: 1.250,
        // 1.148, 1.046 out of Mario's brake, 1.658, 1.454, 1.250 out of his dash).
        let slid_m = GroundMotion { start_brake: 1.0, ..*m };
        for hold in (1..=GROUND_MAX_HOLD).filter(|_| m.kind != GroundKind::DashAttack) {
            let path = gp(hold, tail);
            // After the dash's stick, and its lead (published from press - lead on, after the dash's last at hold - 1).
            let Some(from) = (hold + m.lead.max(1)..tail - 2).find(|&t| starts(path[t as usize].state)) else { continue };
            for press in from..=(from + GROUND_LET_GO_WAIT).min(tail - 3) {
                let f = path[press as usize + 2];
                if starts(path[press as usize].state) && inside(f.x) {
                    let mm = if matches!(path[press as usize].state, Ground::RunBrake(_) | Ground::Stopped) { &slid_m } else { m };
                    let keep = match (path[press as usize].state, m.kind) {
                        (Ground::Dash { .. }, GroundKind::Jab | GroundKind::Tilt) => DASH_TILT_KEEP,
                        _ => 1.0,
                    };
                    if along {
                        attack(GroundPlan { hold, press, ..dashed }, f.x, way * f.speed * keep, mm);
                    }
                    // Not a special: the stick back with it is a reversed special, not a turned dash.
                    if turned && !special && matches!(path[press as usize].state, Ground::Dash { let_go: true, n } if n >= DASH_TILT_FROM) {
                        attack(GroundPlan { hold, press, lr: -way, turns: true, ..dashed }, f.x, way * f.speed * keep, mm);
                    }
                }
            }
        }
    }
    if let Some(plan) = best {
        return Some(GroundPlanned { plan, miss: None });
    }
    if let Some(l) = target.lands {
        if earliest_window as usize > l {
            let plan = soonest?;
            return Some(GroundPlanned { plan, miss: Some(Miss::TooLate(earliest_window - l as u32)) });
        }
    }
    let (plan, by) = closest.or(soonest.map(|p| (p, f32::INFINITY)))?;
    let miss = if wrong_way {
        Miss::WrongWay
    } else if wrong_box {
        Miss::WrongHitbox
    } else {
        Miss::OutOfReach(by)
    };
    Some(GroundPlanned { plan, miss: Some(miss) })
}

type V3 = [f32; 3];

fn sub3(a: V3, b: V3) -> V3 {
    [a[0] - b[0], a[1] - b[1], a[2] - b[2]]
}

fn dot3(a: V3, b: V3) -> f32 {
    a[0] * b[0] + a[1] * b[1] + a[2] * b[2]
}

/// How far point p is from the segment a to b, in 3D.
#[inline(always)]
fn to_segment(p: V3, a: V3, b: V3) -> f32 {
    let (sx, sy, sz) = (b[0] - a[0], b[1] - a[1], b[2] - a[2]);
    let (qx, qy, qz) = (p[0] - a[0], p[1] - a[1], p[2] - a[2]);
    let len = sx * sx + sy * sy + sz * sz;
    let t = if len > 0.0 { ((qx * sx + qy * sy + qz * sz) / len).clamp(0.0, 1.0) } else { 0.0 };
    let (dx, dy, dz) = (qx - t * sx, qy - t * sy, qz - t * sz);
    (dx * dx + dy * dy + dz * dz).sqrt()
}

/// How far apart two segments are in 3D: 0 where they meet. The closest points of the two (Ericson, Real-Time Collision
/// Detection, 5.1.9).
fn segments(p1: V3, q1: V3, p2: V3, q2: V3) -> f32 {
    let (d1, d2, r) = (sub3(q1, p1), sub3(q2, p2), sub3(p1, p2));
    let (a, e, f) = (dot3(d1, d1), dot3(d2, d2), dot3(d2, r));
    const EPS: f32 = 1e-9;
    if a <= EPS {
        return to_segment(p1, p2, q2);
    }
    if e <= EPS {
        return to_segment(p2, p1, q1);
    }
    let (b, c) = (dot3(d1, d2), dot3(d1, r));
    let den = a * e - b * b;
    let mut s = if den > EPS { ((b * f - c * e) / den).clamp(0.0, 1.0) } else { 0.0 };
    let mut t = (b * s + f) / e;
    if t < 0.0 {
        t = 0.0;
        s = (-c / a).clamp(0.0, 1.0);
    } else if t > 1.0 {
        t = 1.0;
        s = ((b - c) / a).clamp(0.0, 1.0);
    }
    let x = [p1[0] + d1[0] * s - p2[0] - d2[0] * t, p1[1] + d1[1] * s - p2[1] - d2[1] * t, p1[2] + d1[2] * s - p2[2] - d2[2] * t];
    dot3(x, x).sqrt()
}

/// How far a hitbox (a circle at (hx, hy, hz), or a capsule on to (hx, hy, hz) + `to`) is from the target's guessed capsule, which
/// sits at depth 0: negative when they overlap.
fn gap(hx: f32, hy: f32, hz: f32, to: (f32, f32, f32), radius: f32, tx: f32, ty: f32, hurt: &Hurt) -> f32 {
    if to == (0.0, 0.0, 0.0) {
        // The capsule is upright at depth 0: its nearest point is straight across at the box's height, clamped to it. (The reach
        // check runs this for every frame of every timing.)
        return upright_dist(hx, hy, hz, tx, ty, hurt) - (radius + hurt.radius);
    }
    let (low, high) = ([tx, ty + hurt.low, 0.0], [tx, ty + hurt.high, 0.0]);
    segments([hx, hy, hz], [hx + to.0, hy + to.1, hz + to.2], low, high) - (radius + hurt.radius)
}

/// `gap`'s distance to an upright capsule, before the radii come off: shared with the reach map's sharing (`reach_raw`), so both
/// work it out with the same steps.
#[inline(always)]
fn upright_dist(hx: f32, hy: f32, hz: f32, tx: f32, ty: f32, hurt: &Hurt) -> f32 {
    let nearest = hy.clamp(ty + hurt.low, ty + hurt.high);
    let (dx, dy) = (hx - tx, hy - nearest);
    (dx * dx + dy * dy + hz * hz).sqrt()
}

/// `far_gap`'s distance to the circle around a shape (centre `cx`, `cy` from the target at `tx`, `ty`, radius `r`), before the
/// reach and the growth come off.
#[inline(always)]
fn circle_dist(px: f32, py: f32, tx: f32, ty: f32, (cx, cy, r): Bound) -> f32 {
    ((px - tx - cx).powi(2) + (py - ty - cy).powi(2)).sqrt() - r
}

/// The target's hurt capsule as `far_gap` takes it without shapes: widened to `HURT_ENVELOPE`, grown by `Target::grow`.
#[inline(always)]
fn wide_hurt(target: &Target) -> Hurt {
    let hurt = &target.hurt;
    Hurt {
        low: hurt.low.min(HURT_ENVELOPE.low),
        high: hurt.high.max(HURT_ENVELOPE.high),
        radius: hurt.radius.max(HURT_ENVELOPE.radius) + target.grow.max(0.0),
    }
}

/// A circle around a whole shape: its centre and radius, relative to the fighter's position.
pub type Bound = (f32, f32, f32);

pub fn bound(shape: &[Capsule]) -> Bound {
    let (mut lo_x, mut lo_y, mut hi_x, mut hi_y, mut r) = (f32::MAX, f32::MAX, f32::MIN, f32::MIN, 0f32);
    for c in shape {
        lo_x = lo_x.min(c.ax).min(c.bx);
        hi_x = hi_x.max(c.ax).max(c.bx);
        lo_y = lo_y.min(c.ay).min(c.by);
        hi_y = hi_y.max(c.ay).max(c.by);
        r = r.max(c.r);
    }
    ((lo_x + hi_x) / 2.0, (lo_y + hi_y) / 2.0, ((hi_x - lo_x).powi(2) + (hi_y - lo_y).powi(2)).sqrt() / 2.0 + r)
}

/// How far a hitbox (a circle, or a capsule along `to`) is from the nearest of the target's real hurtboxes (each grown by `grow`),
/// in 3D: negative when they overlap.
fn gap_shape(hx: f32, hy: f32, hz: f32, to: (f32, f32, f32), radius: f32, tx: f32, ty: f32, shape: &[Capsule], grow: f32, around: Option<Bound>) -> f32 {
    let (px, py) = (hx - tx, hy - ty);
    // The circle around the whole shape first: most boxes checked are nowhere near. A capsule counts as a circle around its middle.
    // Side on (no depth), it's never further than in 3D, so it only skips boxes that are out of reach anyway.
    if let Some((cx, cy, r)) = around {
        let (mx, my) = (px + to.0 / 2.0, py + to.1 / 2.0);
        let half = (to.0 * to.0 + to.1 * to.1).sqrt() / 2.0;
        let far = ((mx - cx).powi(2) + (my - cy).powi(2)).sqrt() - (radius + half + r + grow);
        if far > 0.0 {
            return far;
        }
    }
    let circle = to == (0.0, 0.0, 0.0);
    let p = [px, py, hz];
    shape
        .iter()
        .map(|c| {
            let (a, b) = ([c.ax, c.ay, c.az], [c.bx, c.by, c.bz]);
            let d = if circle { to_segment(p, a, b) } else { segments(p, [px + to.0, py + to.1, hz + to.2], a, b) };
            d - (radius + c.r + grow)
        })
        .fold(f32::MAX, f32::min)
}

impl Target<'_> {
    /// How far a hitbox is from the target on frame `ti` of its path: from its real hurtboxes when known. `bounds` are their
    /// shapes' circles, frame by frame.
    pub fn gap(&self, ti: usize, hx: f32, hy: f32, hz: f32, to: (f32, f32, f32), radius: f32, bounds: &[Option<Bound>]) -> f32 {
        let (tx, ty) = self.path[ti];
        match self.shapes.get(ti) {
            Some(Some(shape)) => gap_shape(hx, hy, hz, to, radius, tx, ty, shape, self.grow, bounds.get(ti).copied().flatten()),
            _ => gap(hx, hy, hz, to, radius, tx, ty, &self.hurt),
        }
    }
}

#[derive(Clone, Copy, PartialEq)]
enum Hit {
    Good,
    WrongHitbox,
    WrongWay,
}

struct Trial {
    hit: Option<(u32, u32, f32, Hit)>, // offset, attack frame, margin, kind
    closest: f32,
    window_on: u32,
}

/// The kit's boxes grouped by attack frame (`frames[k]` for frame k), how far from the partner any of them reaches, which frames
/// have a wanted box and how far those reach, and the hop's heights for attacks that cut its rise short.
struct Boxes {
    frames: Vec<Vec<Hitbox>>,
    reach: f32,
    wanted: Vec<bool>,
    wanted_reach: f32,
    cut_hops: Vec<(u32, Vec<f32>)>,
    /// `Move::wants` for each box of `frames`, in the same places.
    wants: Vec<Vec<bool>>,
    /// For each box of `frames[k]`, where in `frames[k - 1]` the round box with its id is (the first such), for the sweep.
    prev_round: Vec<Vec<Option<u16>>>,
    /// The attack frames with boxes out, in order (from 1).
    active: Vec<u32>,
}

impl Boxes {
    fn new(kit: &Kit) -> Boxes {
        let last = kit.attack.boxes.iter().map(|b| b.frame).max().unwrap_or(0) as usize;
        let mut frames = vec![Vec::new(); last + 1];
        for b in kit.attack.boxes {
            frames[b.frame as usize].push(*b);
        }
        let far = |b: &Hitbox| (b.forward * b.forward + b.up * b.up).sqrt().max(((b.forward + b.to.0).powi(2) + (b.up + b.to.1).powi(2)).sqrt()) + b.radius;
        let reach = kit.attack.boxes.iter().map(far).fold(0.0, f32::max);
        // A hold that meets the target first can still end in the wanted hit (`attack_at`): for the map, holds count as wanted.
        let counts = |b: &Hitbox| kit.attack.wants(b) || kit.attack.unwanted_hold(b).is_some();
        let wanted_reach = kit.attack.boxes.iter().filter(|b| counts(b)).map(far).fold(0.0, f32::max);
        let wanted = frames.iter().map(|f| f.iter().any(|b| counts(b))).collect();
        // Per box, worked out once a plan, not again for every attack timing (TAIGA-1-US-21): whether the move wants it (`wants`:
        // a binary search over the chosen boxes), and the same round box on the frame before, which the sweep starts from.
        let wants = frames.iter().map(|f| f.iter().map(|b| kit.attack.wants(b)).collect()).collect();
        let prev_round = frames
            .iter()
            .enumerate()
            .map(|(k, f)| {
                f.iter()
                    .map(|b| {
                        let before = if k >= 1 { &frames[k - 1] } else { &frames[0][..0] };
                        before.iter().position(|p| p.id == b.id && p.to == (0.0, 0.0)).map(|j| j as u16)
                    })
                    .collect()
            })
            .collect();
        let cut_hops = kit
            .cut_rise
            .iter()
            .map(|&(a, v)| {
                let mut hop = kit.hop.to_vec();
                let mut rise = v;
                for n in a as usize + 1..=hop.len() {
                    hop[n - 1] = hop[n - 2] + rise;
                    rise = (rise - kit.gravity).max(-kit.fall_cap);
                }
                (a, hop)
            })
            .collect();
        let active = (1..frames.len() as u32).filter(|&k| !frames[k as usize].is_empty()).collect();
        Boxes { frames, reach, wanted, wanted_reach, cut_hops, wants, prev_round, active }
    }

    /// The hop's height on each airborne frame with an attack showing on airborne frame `attack_on`. Only the full hop's rise is
    /// cut short: a kit with no `cut_rise` (a short hop, a double jump, a fall) keeps its heights.
    fn hop<'a>(&'a self, kit: &'a Kit, attack_on: u32) -> &'a [f32] {
        if kit.cut_rise.is_empty() {
            return kit.hop;
        }
        self.cut_hops.iter().find(|(a, _)| *a == attack_on).map_or(kit.hop, |(_, hop)| hop.as_slice())
    }
}

/// For each airborne frame of `path` (from `path_from`, on offset `path_offset`), how far the partner is from the target for any of
/// its boxes: what `try_attack` works out first on each frame, before looking at single boxes. NaN where the target isn't there to
/// hit (past its predicted flight, or landing). With the hop's own heights: not for an attack that cuts a full hop's rise short.
/// How far the furthest a box reaches (`reach`, from the partner at (px, py)) stays from the target on frame `ti`, at least: from the
/// circle around its real hurtboxes where they're known (`bounds`), else from the guess grown to `HURT_ENVELOPE`. Never more than the
/// real gap, so a frame it calls out of reach is. The envelope alone missed big fighters: Donkey Kong's hurtboxes reach well past it,
/// so his frame 6 was skipped as out of reach, and the forward air's sweet spot hit him there, a frame before the late hit planned on
/// frame 7 with 4.8 to spare (box, 2026-11-15: SSBU Reversing Agent docs/PARTNER_JOSTLE.md).
fn far_gap(px: f32, py: f32, reach: f32, target: &Target, ti: usize, bounds: &[Option<Bound>]) -> f32 {
    let (tx, ty) = target.path[ti];
    match (target.shapes.get(ti), bounds.get(ti).copied().flatten()) {
        (Some(Some(shape)), _) if shape.is_empty() => f32::MAX,
        (Some(Some(_)), Some(b)) => circle_dist(px, py, tx, ty, b) - reach - target.grow.max(0.0),
        _ => gap(px, py, 0.0, (0.0, 0.0, 0.0), reach, tx, ty, &wide_hurt(target)),
    }
}

/// The rises `reach_map` tries (`rises`: none, and each of the kit's), sorted, for the aerial's own and each double jump's
/// (forward, back). Made once a plan.
struct SortedRises {
    aerial: Vec<f32>,
    double: [Vec<f32>; 2],
}

impl SortedRises {
    fn new(kit: &Kit) -> SortedRises {
        let sorted = |t: &[f32]| {
            let mut v: Vec<f32> = core::iter::once(0.0).chain(t.iter().copied()).collect();
            v.sort_by(f32::total_cmp);
            v.dedup_by(|a, b| a.to_bits() == b.to_bits());
            v
        };
        SortedRises {
            aerial: sorted(kit.aerial_rise),
            double: [sorted(DoubleAnim::pick(kit.double_anim.root, false)), sorted(DoubleAnim::pick(kit.double_anim.root, true))],
        }
    }

    /// `rises(kit)`, sorted, with no rise first among them.
    fn of(&self, kit: &Kit) -> &[f32] {
        if kit.double_shown > 0 {
            &self.double[kit.double_back as usize]
        } else {
            &self.aerial
        }
    }
}

/// The rise in `sorted` (ascending) that makes `g(r)` nearest 0, for a `g` that never falls as r grows: where a gap grows with
/// how far it is from 0, the rise with the least gap (DTM #12: the reach map tried every rise, 40% of a plan's time).
fn nearest_rise(sorted: &[f32], g: impl Fn(f32) -> f32) -> f32 {
    let i = sorted.partition_point(|&r| g(r) < 0.0);
    match (i.checked_sub(1).map(|j| sorted[j]), sorted.get(i).copied()) {
        (Some(a), Some(b)) => {
            if g(a).abs() <= g(b).abs() {
                a
            } else {
                b
            }
        }
        (Some(a), None) => a,
        (None, Some(b)) => b,
        (None, None) => 0.0,
    }
}

fn reach_map(kit: &Kit, boxes: &Boxes, path: &[(f32, f32)], path_from: u32, path_offset: u32, target: &Target, bounds: &[Option<Bound>],
             sorted: &SortedRises, out: &mut Vec<f32>) {
    out.clear();
    // An aerial its root moves can be up to `root_reach` from the path: nearer by as much at most.
    let root_reach = kit.attack.root_reach();
    let rises = rises(kit);
    let sorted = sorted.of(kit);
    for n in path_from..=kit.hop.len() as u32 {
        let ti = (path_offset + (n - path_from)) as usize - 1;
        if ti >= target.path.len() || target.lands.map_or(false, |l| ti + LAND_MARGIN >= l) {
            out.push(f32::NAN);
            continue;
        }
        let (px, py) = path[(n - path_from) as usize];
        // Under an aerial the partner may be higher (`Kit::aerial_rise`): the map is never more than the real gap either way.
        let far = match (target.shapes.get(ti), bounds.get(ti).copied().flatten()) {
            // Against the circle around its real hurtboxes (`far_gap`) the gap only grows with how far the partner's height is
            // from the circle's: one rise, the nearest, gives the least, the same number as trying every one.
            (Some(Some(shape)), Some((_, cy, _))) if !shape.is_empty() => {
                let ty = target.path[ti].1;
                let r = nearest_rise(sorted, |r| py + r - ty - cy);
                far_gap(px, py + r, boxes.reach, target, ti, bounds)
            }
            // Against the hurt capsule (no shapes: `far_gap`'s last arm) likewise: the height nearest the capsule's gives the least
            // (`wide_least`). TAIGA-1-US-21: with Captain Falcon's 37 rises this arm was 38 gaps a frame, most of the reach map's
            // time in the searches before the hit, which plan against flights without shapes.
            (shape, _) if !matches!(shape, Some(Some(s)) if s.is_empty()) => wide_least(px, py, boxes.reach, target, ti, bounds, sorted),
            _ => {
                let far = far_gap(px, py, boxes.reach, target, ti, bounds);
                rises.iter().fold(far, |g, &r| g.min(far_gap(px, py + r, boxes.reach, target, ti, bounds)))
            }
        };
        out.push(far - root_reach);
    }
}

/// `far_gap`'s last arm (the target's hurt capsule, upright, widened to `HURT_ENVELOPE`) at the least gap over the partner at `py`
/// plus each of `sorted` (the rises ascending, 0 among them: `SortedRises::of`): the same number as folding `far_gap` over all of
/// them, bit for bit (`wide_best`). Anything not a number falls back to the fold.
fn wide_least(px: f32, py: f32, reach: f32, target: &Target, ti: usize, bounds: &[Option<Bound>], sorted: &[f32]) -> f32 {
    match wide_best(py, target, ti, sorted) {
        Some(hy) => far_gap(px, hy, reach, target, ti, bounds),
        None => {
            let far = far_gap(px, py, reach, target, ti, bounds);
            sorted.iter().fold(far, |g, &r| g.min(far_gap(px, py + r, reach, target, ti, bounds)))
        }
    }
}

/// The height, `py` plus one of `sorted` (ascending, 0 among them), with the least gap to the target's widened hurt capsule (None
/// if anything isn't a number). The gap is the square root of dx² + dy² less a constant, with dx the same for every height and dy
/// how far the height is outside the capsule's ends; each step only grows with dy², so the least dy² gives the least gap. Along
/// `sorted` the heights only grow: below the capsule dy² falls, inside it's 0, above it grows. So the least is at the first height
/// not below the capsule or the one before it, found by halving (TAIGA-1-US-21: Captain Falcon has 37 rises).
fn wide_best(py: f32, target: &Target, ti: usize, sorted: &[f32]) -> Option<f32> {
    let ty = target.path[ti].1;
    let hurt = &target.hurt;
    // As `gap` takes the capsule's ends (`wide_hurt`).
    let (low, high) = (ty + hurt.low.min(HURT_ENVELOPE.low), ty + hurt.high.max(HURT_ENVELOPE.high));
    if py.is_nan() || !(low <= high) {
        return None;
    }
    let off = |hy: f32| {
        let dy = hy - hy.clamp(low, high);
        dy * dy
    };
    let i = sorted.partition_point(|&r| py + r < low);
    let mut best: Option<(f32, f32)> = None;
    for j in [i.wrapping_sub(1), i] {
        if let Some(&r) = sorted.get(j) {
            let hy = py + r;
            let d = off(hy);
            if d.is_nan() {
                return None;
            }
            if best.map_or(true, |(_, b)| d < b) {
                best = Some((hy, d));
            }
        }
    }
    best.map(|(hy, _)| hy)
}

/// What a reach map frame measures to, by the flight's frame (`target_kinds`): `reach_raw` keeps the distance, without the move's
/// numbers (`Boxes::reach`, `Move::root_reach`), and `finish_reach` takes them off with the same steps `far_gap` and `reach_map`
/// do. So a map made this way is `reach_map`'s bit for bit for every move, and a search's plans share it (`ArcShare`) for the same
/// arc against the same flight.
#[derive(Clone, Copy, Debug, PartialEq)]
enum RawGap {
    /// Past the flight, or the target down by then: not a number.
    Off,
    /// An empty shape: nothing to meet.
    Max,
    /// The circle around the target's shape (`circle_dist`).
    Circle,
    /// Its widened hurt capsule (`upright_dist`, `wide_hurt`).
    Wide,
}

/// Each frame of the flight's `RawGap`, as `reach_map` tells them apart.
fn target_kinds(target: &Target, bounds: &[Option<Bound>]) -> Vec<RawGap> {
    (0..target.path.len())
        .map(|ti| {
            if target.lands.map_or(false, |l| ti + LAND_MARGIN >= l) {
                return RawGap::Off;
            }
            match (target.shapes.get(ti), bounds.get(ti).copied().flatten()) {
                (Some(Some(shape)), Some(_)) if !shape.is_empty() => RawGap::Circle,
                (Some(Some(shape)), _) if shape.is_empty() => RawGap::Max,
                _ => RawGap::Wide,
            }
        })
        .collect()
}

/// `reach_map`'s frames without the move's numbers (each frame's distance; 0 where its kind has none), into `out`; false (and
/// `out` incomplete) where a height isn't a number, which `reach_map` itself works out by its fold.
fn reach_raw(kit: &Kit, path: &[(f32, f32)], path_from: u32, path_offset: u32, target: &Target, bounds: &[Option<Bound>], sorted: &[f32],
             kinds: &[RawGap], out: &mut Vec<f32>) -> bool {
    out.clear();
    for n in path_from..=kit.hop.len() as u32 {
        let ti = (path_offset + (n - path_from)) as usize - 1;
        let (px, py) = path[(n - path_from) as usize];
        out.push(match kinds.get(ti).copied().unwrap_or(RawGap::Off) {
            RawGap::Off | RawGap::Max => 0.0,
            RawGap::Circle => {
                let (tx, ty) = target.path[ti];
                let Some(b) = bounds.get(ti).copied().flatten() else { return false };
                let r = nearest_rise(sorted, |r| py + r - ty - b.1);
                circle_dist(px, py + r, tx, ty, b)
            }
            RawGap::Wide => {
                let (tx, ty) = target.path[ti];
                let Some(hy) = wide_best(py, target, ti, sorted) else { return false };
                upright_dist(px, hy, 0.0, tx, ty, &wide_hurt(target))
            }
        });
    }
    true
}

/// `reach_map` from its frames without the move's numbers (`reach_raw`, the flight's `kinds`), for a move reaching `reach`
/// (`Boxes::reach`) whose root moves it up to `root_reach`.
fn finish_reach(raw: &[f32], kinds: &[RawGap], path_offset: u32, reach: f32, root_reach: f32, target: &Target, out: &mut Vec<f32>) {
    out.clear();
    let grow = target.grow.max(0.0);
    let wide_r = wide_hurt(target).radius;
    out.extend(raw.iter().enumerate().map(|(i, &d)| match kinds.get(path_offset as usize + i - 1).copied().unwrap_or(RawGap::Off) {
        RawGap::Off => f32::NAN,
        RawGap::Max => f32::MAX - root_reach,
        RawGap::Circle => (d - reach - grow) - root_reach,
        RawGap::Wide => (d - (reach + wide_r)) - root_reach,
    }));
}

/// The reach map for one arc: shared through the search's `ArcShare` when the arc and the flight are known to it (`key`), else
/// `reach_map`.
#[allow(clippy::too_many_arguments)]
fn reach_into(share: &mut TakenShare, key: Option<MapKey>, kit: &Kit, boxes: &Boxes, path: &[(f32, f32)], path_from: u32, path_offset: u32,
              target: &Target, bounds: &[Option<Bound>], sorted: &SortedRises, raw: &mut Vec<f32>, out: &mut Vec<f32>) {
    let (Some(k), Some(c)) = (key, share.0.as_mut()) else {
        return reach_map(kit, boxes, path, path_from, path_offset, target, bounds, sorted, out);
    };
    let Some((_, kinds)) = c.targets.get(k.target as usize) else {
        return reach_map(kit, boxes, path, path_from, path_offset, target, bounds, sorted, out);
    };
    let root_reach = kit.attack.root_reach();
    if let Some(m) = c.maps.get(&k) {
        finish_reach(m, kinds, path_offset, boxes.reach, root_reach, target, out);
        c.map_hits += 1;
        return;
    }
    if !reach_raw(kit, path, path_from, path_offset, target, bounds, sorted.of(kit), kinds, raw) {
        return reach_map(kit, boxes, path, path_from, path_offset, target, bounds, sorted, out);
    }
    finish_reach(raw, kinds, path_offset, boxes.reach, root_reach, target, out);
    c.map_misses += 1;
    if c.maps.len() < MAP_SHARE_MAX {
        c.maps.insert(k, raw.clone());
    }
}

/// `try_attack`'s answer for an attack whose wanted boxes are out of reach on every frame they're out, by `reach_map`, worked out
/// from the map alone: no good hit, the closest the wanted boxes get, and its first active frame. None when a wanted box may be in
/// reach, and `try_attack` has to look. Where every box is wanted (a late hit) that's every box on every frame; for the neutral
/// air's last hit it skips the attacks whose multi-hits alone come near, which can't return the target.
fn out_of_reach(kit: &Kit, boxes: &Boxes, map: &[f32], path_from: u32, path_offset: u32, attack_on: u32) -> Option<Trial> {
    let (mut closest, mut window_on) = (f32::MAX, u32::MAX);
    // The map is for the furthest box: this much more for the furthest wanted one.
    let spare = boxes.reach - boxes.wanted_reach;
    for k in 1..boxes.frames.len() as u32 {
        if boxes.frames[k as usize].is_empty() {
            continue;
        }
        let n = attack_on + k - 1;
        if n >= kit.hop.len() as u32 {
            break; // not on its last airborne frame, as in try_attack
        }
        let offset = path_offset + (n - path_from);
        window_on = window_on.min(offset);
        if !boxes.wanted[k as usize] {
            continue;
        }
        let g = map[(n - path_from) as usize] + spare;
        if g <= 0.0 {
            return None;
        }
        if !g.is_nan() {
            closest = closest.min(g);
        }
    }
    Some(Trial { hit: None, closest, window_on })
}

/// Whether an attack showing on airborne frame `attack_on` changes the heights after it by `DoubleAnim::air_vy`: Kazuya's, during
/// his double jump. The reach map has the heights without it.
/// A box's depth in the world for a partner facing `lr`, and its other end's depth from it: `Hitbox::depth`, the other way for a
/// fighter the game turns round when it faces left (`Kit::depth_turns`).
fn box_depth(kit: &Kit, lr: f32, b: &Hitbox) -> (f32, f32) {
    let s = if (kit.depth_turns != kit.attack.depth_flips) && lr < 0.0 { -1.0 } else { 1.0 };
    (s * b.depth.0, s * (b.depth.1 - b.depth.0))
}

fn air_vy_cuts(kit: &Kit, attack_on: u32) -> bool {
    kit.double_anim.air_vy > 0.0 && kit.double_shown > 0 && attack_on > kit.double_shown
}

/// One attack starting on airborne frame `attack_on`, with the partner on `path` (airborne frame `path_from` first, on
/// offset `path_offset`).
fn try_attack(kit: &Kit, boxes: &Boxes, lr: f32, path: &[(f32, f32)], path_from: u32, path_offset: u32, attack_on: u32,
              target: &Target, bounds: &[Option<Bound>], push: &[Push], flip: u8) -> Trial {
    let t_trial = probe_now!();
    let t = try_attack_in(kit, boxes, lr, path, path_from, path_offset, attack_on, target, bounds, push, flip);
    probe_since!(4, t_trial);
    t
}

fn try_attack_in(kit: &Kit, boxes: &Boxes, lr: f32, path: &[(f32, f32)], path_from: u32, path_offset: u32, attack_on: u32,
                 target: &Target, bounds: &[Option<Bound>], push: &[Push], flip: u8) -> Trial {
    // The path has the uncut hop's heights: an early attack changes them.
    let hop = boxes.hop(kit, attack_on);
    let rise = aerial_rise(kit, attack_on);
    // Kazuya's aerial in his double jump sets his speed up (`DoubleAnim::air_vy`) from the frame after it shows.
    let air_vy = if air_vy_cuts(kit, attack_on) { kit.double_anim.air_vy } else { 0.0 };
    // Most aerials have neither that nor a root that moves the partner (`Move::root_up`, `root_along`), and get the plain
    // position: the attack loop is most of a plan's time, and one position for both cost every plan 16% (Zelda against Falcon's
    // forward tilt, `test_returns`, 0.53 to 0.62 ms on the PC; box sweep di10, 2026-11-17).
    if kit.attack.phys.is_none() && air_vy == 0.0 && kit.attack.root_up.is_empty() && kit.attack.root_along.is_empty() {
        return attack_at(kit, boxes, lr, path_from, path_offset, attack_on, target, bounds, push, |n: u32| {
            let (x, y) = path[(n - path_from) as usize];
            (x, y - kit.hop[n as usize - 1] + hop[n as usize - 1] + rise)
        });
    }
    // An air special (`Move::phys`): its own path from where the partner was on the frame before it showed, coming in at the jump's
    // speed then. B-reversed (`flip` 1) its boxes face the other way (`Move::flips`).
    if let Some(ph) = kit.attack.phys {
        let plain = |n: u32| {
            let (x, y) = path[(n - path_from) as usize];
            (x, y - kit.hop[n as usize - 1] + hop[n as usize - 1] + rise)
        };
        let s = attack_on.max(path_from + 1) - 1;
        let (x0, y0) = plain(s);
        let (vx, vy) = if s > path_from {
            let (xp, yp) = plain(s - 1);
            (lr * (x0 - xp), y0 - yp)
        } else if s >= 2 {
            (0.0, hop[s as usize - 1] - hop[s as usize - 2])
        } else {
            (0.0, hop.first().copied().unwrap_or(0.0))
        };
        let spec = if flip > 0 { kit.attack.flips[flip as usize - 1] } else { &[] };
        let way = ph.path_flipped(vx, vy, kit.attack.root_up, kit.attack.root_along, flip, spec);
        // One that leaves it helpless is taken only where its path's end (`AIR_PHYS_FRAMES` frames on) is over the stage.
        if ph.helpless && way.last().map_or(false, |&(along, _)| !over_stage(x0 + lr * along)) {
            return Trial { hit: None, closest: f32::MAX, window_on: 0 };
        }
        let faces = if flip == 1 { -lr } else { lr };
        return attack_at(kit, boxes, faces, path_from, path_offset, attack_on, target, bounds, push, |n: u32| {
            let (along, up) = way[((n - s) as usize).clamp(1, AIR_PHYS_FRAMES) - 1];
            (x0 + lr * along, y0 + up)
        });
    }
    attack_at(kit, boxes, lr, path_from, path_offset, attack_on, target, bounds, push, |n: u32| {
        let (x, y) = path[(n - path_from) as usize];
        let h = if air_vy > 0.0 && n > attack_on {
            hop[attack_on as usize - 1] + rise_in(air_vy, kit.air_gravity, kit.fall_cap, n - attack_on)
        } else {
            hop[n as usize - 1]
        };
        let (along, up) = kit.attack.root_at(n - attack_on);
        (x + lr * along, y - kit.hop[n as usize - 1] + h + rise + up)
    })
}

/// `try_attack` with the partner's position on airborne frame `n` under the attack (`at`).
fn attack_at(kit: &Kit, boxes: &Boxes, lr: f32, path_from: u32, path_offset: u32, attack_on: u32, target: &Target,
             bounds: &[Option<Bound>], push: &[Push], at: impl Fn(u32) -> (f32, f32)) -> Trial {
    let lands = target.lands;
    let mut closest = f32::MAX;
    let mut window_on = u32::MAX;
    // The push between the fighters on each attack frame (`Jostle`): carried on from the push coming into the attack, with the
    // attack's own boxes.
    let mut shifts = [0.0f32; PUSH_FRAMES];
    probe_count!(8, 1);
    let t_push = probe_now!();
    if let Some(&start) = push.get((attack_on - path_from) as usize) {
        let mut p = start;
        for k in 1..(boxes.frames.len() as u32).min(PUSH_FRAMES as u32) {
            let n = attack_on + k - 1;
            if n >= kit.hop.len() as u32 {
                break;
            }
            shifts[k as usize] = p.shift();
            let (px, py) = at(n);
            // A new motion's first frame keeps the pose before it (as the game's collision box does, on the box: 2026-11-15).
            let b = if k == 1 { kit.jostle.air(n, kit.jostle.double_on) } else { kit.jostle.attack_box(k) };
            p = p.step(b, px, py, lr, target, (path_offset + (n - path_from)) as usize - 1);
        }
    }
    probe_since!(0, t_push);
    // Past the frames the push is followed through it stays where it got to: an attack can outlast them (Young Link's down air
    // from high up, against Donkey Kong: the index ran to 64 and the mod panicked; box, 2026-11-18).
    let shift_on = |k: u32| shifts[(k as usize).min(PUSH_FRAMES - 1)];
    // How far the unwanted boxes stayed clear on the frames before the one that hits: a near miss there counts against the margin
    // as one on the hit's frame does. Mario's neutral air (box, 2026-11-15, SSBU Reversing Agent docs/PARTNER_CAST.md): its clean
    // hit on frames 3 to 5 met Donkey Kong before the planned late hit in 4 of 30 reps, every plan at the preferred margin.
    let mut early_unwanted = f32::MAX;
    // A chosen hit (the hit-choice menu): the move's earlier unwanted boxes count at half their clearance, worked out to twice the
    // preferred margin (`CHOSEN_EARLY_WEIGHT`). Captain Falcon's Tipman facing Cloud (PC audit hca, 2026-11-21, rep 3): planned at
    // 0.61 on attack frame 12, his clean up air sweep met Cloud on frame 7; the plan facing away keeps the sweep off him.
    let chosen_hit = !kit.attack.chosen.is_empty();
    let early_reach = if chosen_hit { WANTED_MARGIN / CHOSEN_EARLY_WEIGHT } else { WANTED_MARGIN };
    let early_gap = |g: f32| if chosen_hit && g > 0.0 { g * CHOSEN_EARLY_WEIGHT } else { g };
    // The game's interpolation: a round box out the frame before too sweeps from where it was then to where it is (the hit can come
    // from between). SSBU Reversing Agent memory/docs: found on Switch 1, 2026-11-14 (a meteor-run hit 0.89 "away"); left out of the
    // planner until 2026-11-23, when Toon Link's down tilt (PC lane dpA/dpB) hit 8 reps the boxes' own spots stayed 0.02 to 0.66 clear
    // of: with the sweep the logged boxes and the hurt files agree on 161 of 163 reps.
    let swept = |k: u32, i: usize, b: &Hitbox, hx: f32, hy: f32, z: f32, g: f32| -> f32 {
        if k < 2 || b.to != (0.0, 0.0) {
            return g;
        }
        let Some(j) = boxes.prev_round[k as usize][i] else { return g };
        let p = &boxes.frames[k as usize - 1][j as usize];
        let n = attack_on + k - 1;
        let ti = (path_offset + (n - path_from)) as usize - 1;
        let (qx, qy) = at(n - 1);
        let qx = qx + shift_on(k - 1);
        let (fx, fy) = (qx + lr * p.forward, qy + p.up);
        let (pz, _) = box_depth(kit, lr, p);
        // Every point of the sweep is within its length of where the box is now: no nearer than `g` less that (most boxes).
        let (dx, dy, dz) = (hx - fx, hy - fy, z - pz);
        if g > (dx * dx + dy * dy + dz * dz).sqrt() {
            return g;
        }
        g.min(target.gap(ti, fx, fy, pz, (dx, dy, dz), b.radius, bounds))
    };
    // A hold met the target before the hit and was too weak to change its launch: a plan through a hold (`held_margin`).
    let mut passed_hold = false;
    // Only the frames with boxes out (`Boxes::active`): one without changes nothing below, no gap to take, no window to open, no
    // hit (TAIGA-1-US-21: most of an aerial's frames have none, and on the PC they were about a third of a trial's time). Past the
    // hop's end on one of them, every later one is past it too, as it was stopping on the first frame past it.
    for &k in &boxes.active {
        let on_frame = &boxes.frames[k as usize];
        let wants = &boxes.wants[k as usize];
        let n = attack_on + k - 1;
        // Nothing hits on its last airborne frame, the one before it's down: on the Switch, 4 of 4 up airs planned there missed,
        // with 0.5 to 0.9 to spare, and every return planned before it connected (SSBU Reversing Agent docs/PARTNER_AIRS.md).
        if n >= kit.hop.len() as u32 {
            break;
        }
        let offset = path_offset + (n - path_from);
        let ti = offset as usize - 1;
        let landed = |ti: usize| lands.map_or(false, |l| ti + LAND_MARGIN >= l);
        if ti < target.path.len() && !landed(ti) {
            // Too far for any box: skip checking each (most of the search).
            let t_far = probe_now!();
            let (px, py) = at(n);
            let px = px + shift_on(k);
            let far = far_gap(px, py, boxes.reach, target, ti, bounds);
            if far > 0.0 {
                window_on = window_on.min(offset);
                closest = closest.min(far);
                // The reach bound is coarse: only within the preferred margin is an unwanted box's own gap worth working out.
                if far < early_reach {
                    let t_unwanted = probe_now!();
                    for (i, b) in on_frame.iter().enumerate().filter(|&(i, _)| !wants[i]) {
                        let hx = px + lr * b.forward;
                        let (z, dz) = box_depth(kit, lr, b);
                        let to = (lr * b.to.0, b.to.1, dz);
                        let g = swept(k, i, b, hx, py + b.up, z, target.gap(ti, hx, py + b.up, z, to, b.radius, bounds));
                        early_unwanted = early_unwanted.min(early_gap(g));
                    }
                    probe_since!(2, t_unwanted);
                }
                probe_since!(1, t_far);
                probe_count!(5, 1);
                continue;
            }
            probe_since!(1, t_far);
        }
        let t_near = probe_now!();
        let mut any = false;
        // The lowest-id box meeting the target, and how far the boxes that would win over every wanted one stay clear: an unwanted
        // box with a lower id than they have (the forward air's sweet spot, against its late hit). For the sweet spot, the late
        // boxes have higher ids and can't take the hit from it.
        // the box, gap, how far the target is past it the way it sends, index, whether the move wants it
        let mut first: Option<(&Hitbox, f32, f32, usize, bool)> = None;
        let (px, py) = at(n);
        let px = px + shift_on(k);
        let mut unwanted_gap = f32::MAX;
        let mut frame_unwanted = f32::MAX;
        let first_wanted = on_frame.iter().zip(wants).filter(|&(_, &w)| w).map(|(w, _)| w.id).min();
        for (i, b) in on_frame.iter().enumerate() {
            any = true;
            window_on = window_on.min(offset);
            let ti = offset as usize - 1;
            if ti >= target.path.len() || landed(ti) {
                continue;
            }
            let (tx, _) = target.path[ti];
            let hx = px + lr * b.forward;
            let (z, dz) = box_depth(kit, lr, b);
            let t_gap = probe_now!();
            let raw = target.gap(ti, hx, py + b.up, z, (lr * b.to.0, b.to.1, dz), b.radius, bounds);
            probe_since!(9, t_gap);
            probe_count!(10, (b.to != (0.0, 0.0)) as u64);
            probe_count!(11, matches!(target.shapes.get(ti), Some(Some(_))) as u64);
            let g = swept(k, i, b, hx, py + b.up, z, raw);
            if !wants[i] {
                frame_unwanted = frame_unwanted.min(g);
                if first_wanted.map_or(true, |w| b.id < w) {
                    unwanted_gap = unwanted_gap.min(g);
                }
            }
            closest = closest.min(g);
            if g <= 0.0 && first.map_or(true, |f| b.id < f.0.id) {
                let past = match kit.attack.sends {
                    Sends::Ahead => (tx - hx) * lr,
                    Sends::Behind => (hx - tx) * lr,
                    // Sent away from her, which is toward you only from between the two of you.
                    Sends::Away => {
                        if let Some(t) = kit.track {
                            t.you(target.you_x, tx);
                        }
                        (tx - px) * (target.you_x - tx).signum()
                    }
                    Sends::Up | Sends::Down => f32::MAX,
                    // Toward the grab box's own side: the pivot grab's reach behind its facing.
                    Sends::Front => (tx - px) * lr * (b.forward + b.to.0 / 2.0).signum(),
                };
                first = Some((b, g, past, ti, wants[i]));
            }
        }
        probe_since!(3, t_near);
        if !any {
            continue;
        }
        probe_count!(6, 1);
        probe_count!(7, on_frame.len());
        if first.is_none() {
            early_unwanted = early_unwanted.min(early_gap(frame_unwanted));
        }
        if let Some((b, g, _, ti, _)) = first {
            if let Some(h) = kit.attack.unwanted_hold(b) {
                let stun_left = if target.stun.is_empty() { 0.0 } else { target.stun.get(ti).copied().unwrap_or(0.0) };
                let given = hold_stun(b, h, target.percent, target.weight);
                if hold_launch(b, h, lr, 1.0, target.percent, target.weight).is_some() || given > stun_left + STUN_MARGIN {
                    // It catches the target: the last hit has to reach it where the holds take it.
                    let (offset_on, k_on) = (offset, k);
                    let pos = |k: u32| {
                        let (x, y) = at(attack_on + k - 1);
                        (x + shift_on(k), y)
                    };
                    return held(kit, boxes, lr, &pos, ti, attack_on, k, (b, h), given, target, bounds)
                        .map(|(dk, margin, kind)| {
                            let margin = if kind == Hit::Good { held_margin(margin.min(-g)) } else { margin.min(-g) };
                            Trial { hit: Some((offset_on + dk, k_on + dk, margin, kind)), closest, window_on }
                        })
                        .unwrap_or(Trial { hit: Some((offset, k, -g, Hit::WrongHitbox)), closest, window_on });
                }
                if given < stun_left - STUN_MARGIN {
                    // Too weak to change its launch: the target flies on, and the last hit has to meet it there. Ranked as a plan
                    // through a hold: at full margin they beat plans that kept clear of the hold, and in the game the hold changed
                    // the flight more than that (test batch mh4, 2026-11-19: Link's back air 7 hits of 10 to 5, Young Link's 5 to
                    // 2, each a hold landing and the last hit missing).
                    passed_hold = true;
                    continue;
                }
                return Trial { hit: Some((offset, k, -g, Hit::WrongHitbox)), closest, window_on };
            }
        }
        if let Some((b, g, ahead, ti, _)) = first {
            let stun_left = target.stun.get(ti).copied().unwrap_or(0.0);
            // A short hop's aerial deals 0.85 of its damage, but its knockback still uses the move's own damage (only the percent it
            // adds is less: `knockback::HitState`), so the check is the same in a short hop. On Switch 1 (2026-11-14, `sh-without`
            // and `sh-with`) a check at 0.85 moved 58 forced short hops a frame later, and the hits it called too weak had all
            // replaced the launch.
            let weakest = on_frame
                .iter()
                .filter(|w| kit.attack.wants(w))
                .map(|w| hitstun(w, target.percent, target.weight))
                .fold(hitstun(b, target.percent, target.weight), f32::min);
            let keeps_launch = !target.stun.is_empty() && weakest < stun_left + STUN_MARGIN;
            let (kind, margin) = if !kit.attack.wants(b) {
                (Hit::WrongHitbox, -unwanted_gap)
            } else if ahead <= 0.0 || keeps_launch {
                (Hit::WrongWay, ahead.min(0.0))
            } else if kit.attack.then_clear && !kit.attack.holds.iter().find(|h| h.frame == b.frame && h.id == b.id).map_or(false, |h| {
                let pos = |k: u32| { let (x, y) = at(attack_on + k - 1); (x + shift_on(k), y) };
                held(kit, boxes, lr, &pos, ti, attack_on, k, (b, h), hold_stun(b, h, target.percent, target.weight), target, bounds)
                    .map_or(false, |(_, _, kind)| kind == Hit::Good)
            }) {
                (Hit::WrongHitbox, 0.0)
            } else if kit.attack.through && !passed_hold {
                // A "Full" hit met without its first hit: not the move asked for.
                (Hit::WrongHitbox, 0.0)
            } else {
                let m = (-g).min(ahead).min(unwanted_gap).min(early_unwanted);
                (Hit::Good, if passed_hold { held_margin(m) } else { m })
            };
            return Trial { hit: Some((offset, k, margin, kind)), closest, window_on };
        }
    }
    Trial { hit: None, closest, window_on }
}

/// After a hold caught the target on attack frame `k0` (`attack_at`), with the target on frame `ti` of its path and `given` frames
/// of hitstun: the boxes after meet it where the holds take it. Ordinary launches use the speed-based
/// composition rule, not remaining hitstun. A spent active window cannot hit again until a blank frame.
/// With then_clear, the caught box is the chosen hit and every subsequent window must miss. Each hold that meets it launches it anew (`hold_launch`: its speed
/// losing `predict::LAUNCH_DECAY` a frame, and falling from rest by its `Target::gravity`), and an autolink hold pulls its middle
/// to the box's middle, then carries it along with the partner (held where it was caught instead, test batch mh3, 2026-11-19:
/// Falco's, Banjo's and Piranha Plant's neutral airs dropped the target more than without the hold model); hitlag freezes both, so frames are counted in the attack's own. A hold gives its hitstun anew if that's more
/// than is left. The first other box to meet it decides: a wanted one is the hit, if it gives more hitstun than is left and, for one
/// that sends away from the partner, the target is on your side of it. One that sends ahead or behind sends it the way the partner
/// faces, wherever it's held (`knockback::HitBox::direction`). The attack frames after `k0` it hits on, the margin (how deep the
/// wanted box meets it; `attack_at` squeezes it under `HELD_MARGIN`), and the kind; None if its hitstun runs out first, or the move ends. `at` is the
/// partner's position on attack frame k; `caught` the hold that caught it.
fn held(kit: &Kit, boxes: &Boxes, lr: f32, at: &dyn Fn(u32) -> (f32, f32), ti: usize, attack_on: u32, k0: u32, caught: (&Hitbox, &Hold),
        given: f32, target: &Target, bounds: &[Option<Bound>]) -> Option<(u32, f32, Hit)> {
    let (tx0, ty0) = target.path[ti];
    // The target's way from where it was caught (its path's frame `ti`), its launch speed, and its fall speed.
    let (mut dx, mut dy) = (0.0f32, 0.0f32);
    let launch = |b: &Hitbox, h: &Hold, k: u32, dx: f32| {
        let side = if tx0 + dx >= at(k).0 { 1.0 } else { -1.0 };
        hold_launch(b, h, lr, side, target.percent, target.weight)
    };
    // An autolink hold pulls the target in: its middle (its hurtboxes' circle, or the guess's middle) to the box's.
    let middle = bounds.get(ti).copied().flatten().map_or((0.0, (target.hurt.low + target.hurt.high) / 2.0), |(cx, cy, _)| (cx, cy));
    let pull = |b: &Hitbox, k: u32| {
        let (px, py) = at(k);
        (px + lr * (b.forward + b.to.0 / 2.0) - tx0 - middle.0, py + b.up + b.to.1 / 2.0 - ty0 - middle.1)
    };
    let mut speed = launch(caught.0, caught.1, k0, 0.0);
    if speed.is_none() {
        if kit.attack.then_clear { return None; }
        (dx, dy) = pull(caught.0, k0);
    }
    let mut fall = 0.0f32;
    let mut fall_cap = FALL_FROM_HOLD_CAP;
    let (mut stun, mut since) = (given, k0);
    if let Some(new) = speed {
        if target.stun.get(ti).copied().unwrap_or(0.0) > 0.0 {
            let (incoming, old_fall, old_cap) = hold_incoming(target, ti)?;
            if let Some(composed) = hold_composed(incoming, new, given) {
                speed = Some(composed);
                fall = old_fall;
                fall_cap = old_cap;
                stun = target.stun[ti];
            }
        }
    }
    let mut spent_window = true;
    let mut percent = target.percent + caught.0.damage;
    let mut clearance = f32::MAX;
    for k in k0 + 1..boxes.frames.len() as u32 {
        if attack_on + k - 1 >= kit.hop.len() as u32 {
            return if kit.attack.then_clear { Some((k - k0, clearance, Hit::Good)) } else { None }; // attack ends on landing
        }
        let left = stun - (k - since) as f32;
        if left <= 0.0 {
            return None;
        }
        let (px, py) = at(k);
        match speed {
            None => {
                let (qx, qy) = at(k - 1);
                (dx, dy) = (dx + px - qx, dy + py - qy);
            }
            Some((vx, vy)) => {
                fall = (fall + target.gravity).min(fall_cap);
                let v = (vx * vx + vy * vy).sqrt();
                let slower = (v - crate::predict::LAUNCH_DECAY).max(0.0);
                let next = if v > 0.0 { (vx * slower / v, vy * slower / v) } else { (0.0, 0.0) };
                speed = Some(next);
                (dx, dy) = (dx + next.0, dy + next.1 - fall);
            }
        }
        let on_frame = &boxes.frames[k as usize];
        if on_frame.is_empty() { spent_window = false; }
        let mut first: Option<(&Hitbox, f32)> = None;
        for b in on_frame.iter() {
            if spent_window && (if kit.attack.then_clear { kit.attack.wants(b) } else { kit.attack.unwanted_hold(b).is_some() }) { continue; }
            let (z, dz) = box_depth(kit, lr, b);
            let g = target.gap(ti, px + lr * b.forward - dx, py + b.up - dy, z, (lr * b.to.0, b.to.1, dz), b.radius, bounds);
            clearance = clearance.min(g);
            if g <= 0.0 && first.map_or(true, |f| b.id < f.0.id) {
                first = Some((b, g));
            }
        }
        let Some((b, g)) = first else { continue };
        if kit.attack.then_clear { return Some((k - k0, g, Hit::WrongHitbox)); }
        if let Some(h) = kit.attack.unwanted_hold(b) {
            spent_window = true;
            let s = hold_stun(b, h, percent, target.weight);
            let new = hold_launch(b, h, lr, (tx0 + dx - px).signum(), percent, target.weight);
            percent += b.damage;
            if let (Some(old), Some(new)) = (speed, new) {
                if let Some(composed) = hold_composed(old, new, s) { speed = Some(composed); continue; }
            }
            if new.is_some() || s > left {
                (stun, since) = (s, k);
                speed = new;
                fall = 0.0;
                fall_cap = FALL_FROM_HOLD_CAP;
                if speed.is_none() {
                    (dx, dy) = pull(b, k);
                }
            }
            continue;
        }
        if !kit.attack.wants(b) {
            return Some((k - k0, g, Hit::WrongHitbox));
        }
        let weakest = on_frame
            .iter()
            .filter(|w| kit.attack.wants(w))
            .map(|w| hitstun(w, percent, target.weight))
            .fold(hitstun(b, percent, target.weight), f32::min);
        if weakest < left + STUN_MARGIN {
            return Some((k - k0, 0.0, Hit::WrongWay));
        }
        let side = match kit.attack.sends {
            Sends::Away => {
                if let Some(t) = kit.track {
                    t.you(target.you_x, tx0 + dx);
                }
                (tx0 + dx - px) * (target.you_x - tx0 - dx).signum()
            }
            _ => f32::MAX,
        };
        if side <= 0.0 {
            return Some((k - k0, side, Hit::WrongWay));
        }
        return Some((k - k0, (-g).min(side), Hit::Good));
    }
    if kit.attack.then_clear { Some((0, clearance, Hit::Good)) } else { None }
}

/// The fastest a held target falls between holds: a fall speed of its own would cap it lower, but the holds come too close
/// together for that to matter.
const FALL_FROM_HOLD_CAP: f32 = 3.0;

/// Where a plan's time went, for the drill log: each pass's microseconds (full hop, short hop, running start, double jump, in
/// that order), the setup before them, and what each did: arcs worked out, attacks tried in full, attacks the reach map answered,
/// and robustness checks (trials against `HURT_ENVELOPE` and `HURT_CORE`).
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct Cost {
    pub us: [u32; 4],
    pub setup_us: u32,
    pub arcs: [u32; 4],
    pub trials: [u32; 4],
    pub skipped: [u32; 4],
    pub checks: [u32; 4],
    /// Plans searched (`plan_with_at` calls) into this cost.
    pub calls: u32,
    /// Ticks (`tick`) spent in each part of the search's inner loop, across every pass: building the arc (heights, path,
    /// landing), the jostle push before it (`push_before`), the reach map (`reach_map`), and the attacks tried on it
    /// (TAIGA-1-US-21: where the pre-hit searches' time goes).
    pub part_ticks: [u64; 4],
    /// The attacks part's ticks split: attacks the reach map answered (`out_of_reach`), attacks tried in full (`try_attack`), and
    /// the robustness checks.
    pub attack_ticks: [u64; 3],
}

impl Cost {
    /// Adds another cost's counts and times (one plan's, made apart: TAIGA-1-US-42's helpers).
    pub fn add(&mut self, o: &Cost) {
        for i in 0..4 {
            self.us[i] += o.us[i];
            self.arcs[i] += o.arcs[i];
            self.trials[i] += o.trials[i];
            self.skipped[i] += o.skipped[i];
            self.checks[i] += o.checks[i];
            self.part_ticks[i] += o.part_ticks[i];
        }
        for i in 0..3 {
            self.attack_ticks[i] += o.attack_ticks[i];
        }
        self.setup_us += o.setup_us;
        self.calls += o.calls;
    }

    /// `part_ticks` in microseconds.
    pub fn part_us(&self) -> [u32; 4] {
        self.part_ticks.map(|t| (t as f64 / TICKS_PER_US) as u32)
    }

    /// `attack_ticks` in microseconds.
    pub fn attack_us(&self) -> [u32; 3] {
        self.attack_ticks.map(|t| (t as f64 / TICKS_PER_US) as u32)
    }
}

/// A cheap clock for the search's inner loop, with the feature `costs` (the drill log's builds): on the Switch the system counter
/// itself (19.2 MHz, read in user mode as libnx's armGetSystemTick does), a few nanoseconds a read; elsewhere nanoseconds since
/// the first call (an OS call on Windows: it made the PC's plans about twice as slow, TAIGA-1-US-21). Without the feature it's 0,
/// and the counters' reads and sums compile away.
#[cfg(all(feature = "costs", target_arch = "aarch64"))]
#[inline(always)]
pub fn tick() -> u64 {
    let t: u64;
    unsafe { core::arch::asm!("mrs {}, cntpct_el0", out(reg) t, options(nostack)) };
    t
}
#[cfg(all(feature = "costs", not(target_arch = "aarch64")))]
pub fn tick() -> u64 {
    static START: std::sync::OnceLock<std::time::Instant> = std::sync::OnceLock::new();
    START.get_or_init(std::time::Instant::now).elapsed().as_nanos() as u64
}
#[cfg(not(feature = "costs"))]
#[inline(always)]
pub fn tick() -> u64 {
    0
}
#[cfg(target_arch = "aarch64")]
pub const TICKS_PER_US: f64 = 19.2;
#[cfg(not(target_arch = "aarch64"))]
pub const TICKS_PER_US: f64 = 1000.0;

/// Where an attack trial's time goes (feature `probe`: host benches only, TAIGA-1-US-21). `SECTIONS` name the slots; the first
/// five are cycles (the CPU's own counter on the PC, `tick` elsewhere), the rest counts.
#[cfg(feature = "probe")]
pub mod probe {
    use std::sync::atomic::{AtomicU64, Ordering::Relaxed};
    pub const SECTIONS: [&str; 12] = [
        "push",
        "far frames (with their unwanted boxes)",
        "far: unwanted boxes",
        "near frames: boxes",
        "whole trials",
        "far frames",
        "near frames",
        "boxes measured near",
        "trials",
        "near: in Target::gap (cycles)",
        "near: capsule hitboxes measured",
        "near: gaps against shapes",
    ];
    static SLOTS: [AtomicU64; 12] = [
        AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0),
        AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0),
    ];
    #[inline(always)]
    pub fn now() -> u64 {
        #[cfg(target_arch = "x86_64")]
        unsafe {
            core::arch::x86_64::_rdtsc()
        }
        #[cfg(not(target_arch = "x86_64"))]
        super::tick()
    }
    #[inline(always)]
    pub fn add(i: usize, v: u64) {
        SLOTS[i].fetch_add(v, Relaxed);
    }
    /// The slots so far, and zero them.
    pub fn take() -> [u64; 12] {
        core::array::from_fn(|i| SLOTS[i].swap(0, Relaxed))
    }
}

fn us_since(t: std::time::Instant) -> u32 {
    t.elapsed().as_micros().min(u32::MAX as u128) as u32
}

/// Plans the return. `earliest` is the first offset an input may be applied on (the reaction rule). `lr` is the partner's
/// facing.
pub fn plan(kit: &Kit, partner: Partner, lr: f32, target: &Target, earliest: u32) -> Option<Planned> {
    plan_with(kit, partner, lr, target, earliest, MAX_WAIT, false, 0, 0, None, &mut Cost::default())
}

/// `plan` with the first input on offset `on` and no later: the jump then, or a run starting then. From the ground only (in the
/// air there's no jump to time). Whether going now still reaches, which before the target's DI shows is asked of each DI's flight.
pub fn plan_on(kit: &Kit, partner: Partner, lr: f32, target: &Target, on: u32, cost: &mut Cost) -> Option<Planned> {
    plan_with(kit, partner, lr, target, on, 0, false, 0, 0, None, cost)
}

/// One part of a plan's search. Each is only tried while none before it reached, or only thinly (`steps` gives them in order), so a plan can be made one
/// step a frame with `plan_step`, and no frame pays for them all: on Switch 2 (2026-11-10) a plan that tried every one took up to 6 ms.
/// The return doesn't use it: planned that way it took fewer returns, and planning all at once dropped no frames on Switch 2. The double
/// jump is split by the hop it's on, the short hop's first: with her AI free, it was the one used.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Step {
    Full,
    Short,
    Run,
    Sling,
    DoubleShort,
    Double,
}

/// The steps a plan from here goes through, in order. In the air `Full` carries on with the jump it's in (the kit's), and `Double`
/// adds a double jump to it.
pub fn steps(kit: &Kit, partner: Partner) -> Vec<Step> {
    if let (Some(t), Partner::Moving { run_room, .. }) = (kit.track, partner) {
        t.room_positive(run_room);
    }
    let (grounded, double_left, may_run) = match partner {
        Partner::Airborne { double_from, .. } => (false, double_from > 0, false),
        Partner::Moving { vx, run_room, .. } => (true, false, run_room > 0.0 && vx.abs() < STANDING_SPEED),
        Partner::Standing { .. } => (true, false, false),
        Partner::Running { .. } => return vec![Step::Run],
    };
    // A slingshot: turning around anyway (the plan's facing is the other way), it can run the way it faces first.
    let may_sling = match partner {
        Partner::Moving { vx, turning: true, .. } => kit.sling_room > 0.0 && kit.run_turn_speed > 0.0 && vx.abs() < STANDING_SPEED,
        _ => false,
    };
    let mut out = Vec::new();
    match (grounded, kit.allow) {
        (true, Jumps::Auto) => {
            out.extend([Step::Full, Step::Short]);
            if may_run {
                out.push(Step::Run);
            }
            out.extend([Step::DoubleShort, Step::Double]);
            if may_sling {
                out.push(Step::Sling);
            }
        }
        (true, Jumps::Full) => {
            out.push(Step::Full);
            if may_run {
                out.push(Step::Run);
            }
            if may_sling {
                out.push(Step::Sling);
            }
        }
        (true, Jumps::Short) => out.push(Step::Short),
        (true, Jumps::Double) => out.extend([Step::DoubleShort, Step::Double]),
        (false, Jumps::Double) if double_left => out.push(Step::Double),
        (false, Jumps::Auto | Jumps::Double) => {
            out.push(Step::Full);
            if double_left {
                out.push(Step::Double);
            }
        }
        (false, _) => out.push(Step::Full),
    }
    out
}

/// `plan` for one of its steps alone, adding where its time went to `cost`. A step that doesn't reach still says why, as `plan` does.
pub fn plan_step(kit: &Kit, partner: Partner, lr: f32, target: &Target, earliest: u32, step: Step, cost: &mut Cost) -> Option<Planned> {
    plan_with(kit, partner, lr, target, earliest, MAX_WAIT, false, 0, 0, Some(&[step]), cost)
}

/// The steps every plan tries first: jumping from where it is, with or without a fast fall, a run first, a slingshot. A fast fall
/// is tried even after a plain jump reached well (`plan_with`), and wins where it hits sooner as well (`rank`): a player fast
/// falls into an aerial that a plain fall would only reach later (the user, 2026-11-20: "CPUs dont know how to [fast fall]"; before,
/// fast falls were among `EXTRA_STEPS`, planned only where no plain jump reached well, so the partner almost never fast fell).
/// Double jumps too since 2026-11-20 (the user: CPUs don't "manipulate jump speeds by using techniques such as short hop IDJ and
/// fullhop IDJ"): a short hop's double jump from its second airborne frame is the short-hop instant double jump; a full hop's
/// can't come before its fifth (the jump button let go of for a frame first, `Kit::double_after_full`).
/// Fast falls aren't steps of their own since 2026-11-21: every step tries them (`Kit::fast_fall`).
pub const PLAIN_STEPS: [Step; 6] = [Step::Full, Step::Short, Step::Run, Step::DoubleShort, Step::Double, Step::Sling];
/// The steps tried only where those don't reach well: double jumps. Auto tries its moves through `PLAIN_STEPS` first, and these
/// only if none of them reached well: on the box (2026-11-16) Captain Falcon's moves that couldn't reach Cloud DI'd out each went
/// through every step before his back air reached from a plain short hop, 16 ms (SSBU Reversing Agent docs/PARTNER_DI.md).
pub const EXTRA_STEPS: [Step; 0] = [];

/// `plan` with only these of its steps (`steps` in their order), adding where its time went to `cost`.
/// `plan_steps` with no jump before offset `not_before` (the early whole return's run first, 2026-11-21: the user's "yes, try it"
/// to every DI's plan waiting for the launch, then to waiting and then running): a run then starts when it must to jump on
/// `not_before` to `AFTER_WAIT` frames later.
pub fn plan_steps_after(kit: &Kit, partner: Partner, lr: f32, target: &Target, earliest: u32, not_before: u32, only: &[Step],
                        cost: &mut Cost) -> Option<Planned> {
    plan_with(kit, partner, lr, target, earliest, MAX_WAIT + not_before, false, not_before, 0, Some(only), cost)
}

/// `plan_steps_after`'s run, its stick from offset `start` exactly: one run start for every DI (the early whole return).
pub fn plan_run_at(kit: &Kit, partner: Partner, lr: f32, target: &Target, earliest: u32, not_before: u32, start: u32, cost: &mut Cost)
                   -> Option<Planned> {
    plan_with(kit, partner, lr, target, earliest, MAX_WAIT + not_before, false, not_before, start, Some(&[Step::Run]), cost)
}

pub fn plan_steps(kit: &Kit, partner: Partner, lr: f32, target: &Target, earliest: u32, only: &[Step], cost: &mut Cost) -> Option<Planned> {
    plan_with(kit, partner, lr, target, earliest, MAX_WAIT, false, 0, 0, Some(only), cost)
}

/// `plan`, adding where its time went to `cost`.
pub fn plan_costed(kit: &Kit, partner: Partner, lr: f32, target: &Target, earliest: u32, cost: &mut Cost) -> Option<Planned> {
    plan_with(kit, partner, lr, target, earliest, MAX_WAIT, false, 0, 0, None, cost)
}

/// `plan` without the reach map's shortcut: every attack is tried in full. The same plan, slower; for tests to check that by.
#[doc(hidden)]
pub fn plan_exhaustive(kit: &Kit, partner: Partner, lr: f32, target: &Target, earliest: u32) -> Option<Planned> {
    plan_with(kit, partner, lr, target, earliest, MAX_WAIT, true, 0, 0, None, &mut Cost::default())
}

/// `plan_steps`' search kept to the tries whose jump is applied on offset `jump_on`: the same steps in the same order from the same
/// `earliest`, so what one step found still decides how the next searches, as it did in the whole search. The two-calculation
/// return (TAIGA-1-US-21) tries a plan made during the target's hitlag on its predicted flight again on the real flight this way
/// (`two_calc::confirm`): with the same flight it gives back the same plan, and it costs one jump frame's tries, not 46.
pub fn plan_steps_at(kit: &Kit, partner: Partner, lr: f32, target: &Target, earliest: u32, jump_on: u32, only: &[Step], cost: &mut Cost)
                     -> Option<Planned> {
    plan_with_at(kit, partner, lr, target, earliest, MAX_WAIT, false, 0, 0, Some(only), cost, Some(jump_on))
}

/// `wait`: how many frames past `earliest` a jump from the ground may come (`MAX_WAIT`, or 0 to go on `earliest`).
fn plan_with(kit: &Kit, partner: Partner, lr: f32, target: &Target, earliest: u32, wait: u32, exhaustive: bool, not_before: u32, run_start: u32, only: Option<&[Step]>,
             cost: &mut Cost) -> Option<Planned> {
    plan_with_at(kit, partner, lr, target, earliest, wait, exhaustive, not_before, run_start, only, cost, None)
}

/// `plan_with`, and with `jump_at` only the tries whose jump is applied on that offset.
fn plan_with_at(kit: &Kit, partner: Partner, lr: f32, target: &Target, earliest: u32, wait: u32, exhaustive: bool, not_before: u32, run_start: u32,
                only: Option<&[Step]>, cost: &mut Cost, jump_at: Option<u32>) -> Option<Planned> {
    let started = std::time::Instant::now();
    cost.calls += 1;
    let (mut share, motion) = take_share(kit);
    let lands = target.lands;
    // Switch 2, 2026-11-10: 95% of exchanges' slowest plan took 2.2 ms with the short hop and double jump passes, most of it trying
    // attacks with every frame out of reach. The map works that out once a frame of the arc instead of once an attack.
    let mut reach = Vec::new();
    let mut raw_reach = Vec::new();
    let mut push = Vec::new();
    let boxes = Boxes::new(kit);
    let sorted_rises = SortedRises::new(kit);
    let bounds: Vec<Option<Bound>> = target.shapes.iter().map(|s| s.as_deref().map(bound)).collect();
    let target_id = if motion.is_some() { share_target(&mut share, target, &bounds) } else { None };
    let earliest = earliest.max(1);
    let last_attack = kit.hop.len() as u32;
    let mut best: Option<(Plan, bool)> = None; // (plan, robust and deep)
    let mut closest: Option<(Plan, f32)> = None;
    let (mut wrong_box, mut wrong_way) = (false, false);
    let mut earliest_window = u32::MAX;
    // The attempt whose attack comes soonest: what's tried when the target lands before any attack could be measured.
    let mut soonest: Option<Plan> = None;
    let mut path = Vec::with_capacity(kit.hop.len());
    let (jumps, from, x, vx, base_y, attack_from, before, stick_from, double_from, double_near) = match partner {
        Partner::Standing { x, y } => (earliest..=earliest + wait, 1, x, 0.0, y, 1, 0, STICK_FROM, 0, 0),
        Partner::Moving { x, y, vx, .. } => (earliest..=earliest + wait, 1, x, vx, y, 1, 0, STICK_FROM, 0, 0),
        Partner::Running { x, y, .. } => (earliest..=earliest + wait, 1, x, 0.0, y, 1, 0, STICK_FROM, 0, 0),
        Partner::Airborne { x, vx, airborne, base_y, stick_now, attacking_since, double_from, double_near } => {
            if attacking_since.is_some() || airborne + 1 >= last_attack {
                return None; // committed: nothing left to choose
            }
            // The next frame moves with the stick already applied; an input applied on `earliest` shows a frame later. So does a
            // double jump.
            let next = airborne + 1;
            let attack_from = airborne + 1 + earliest;
            let double_from = if double_from == 0 { 0 } else { double_from.max(attack_from) };
            (0..=0, next, x, vx, base_y, attack_from, stick_now, (next + 1).max(STICK_FROM), double_from, double_near)
        }
    };
    let first_hit_frame = kit.attack.boxes.iter().map(|b| b.frame).min().unwrap_or(1);
    // The last offset the target can be hit on: the frame before it lands, or the end of its predicted flight.
    let horizon = lands.unwrap_or(target.path.len()) as u32;
    // A run comes after every jump from where it is, so one is only planned when those can't reach well. Dashing the other way needs no turn first.
    let (_may_run, back, run_from, run_room) = match partner {
        Partner::Moving { vx, turning, run_room, .. } => {
            (run_room > 0.0 && vx.abs() < STANDING_SPEED, turning, if turning { 1 } else { earliest }, run_room)
        }
        Partner::Running { run_room, .. } => (true, false, 0, run_room),
        _ => (false, false, 0, 0.0),
    };
    // Already running (`Partner::Running`): the run so far, from where a run from standing would have started.
    let running = match partner {
        Partner::Running { x, t, .. } => Some((t, x - run_held(kit, t).0)),
        _ => None,
    };
    let grounded = !matches!(partner, Partner::Airborne { .. });
    let list: Vec<Step> = steps(kit, partner).into_iter().filter(|s| only.map_or(true, |o| o.contains(s))).collect();
    let mut heights = Vec::new();
    let mut doubled = Vec::new();
    let mut arcs_here = 0u32;
    let ff_on = kit.fast_fall != FastFall::Never && kit.dive_speed > 0.0;
    let chosen_hit = !kit.attack.chosen.is_empty();
    // Enough to stop looking: a chosen hit's needs `CHOSEN_ENOUGH`.
    let enough = |b: &Plan| !chosen_hit || b.margin >= CHOSEN_ENOUGH;
    let margin_cap = if chosen_hit { f32::MAX } else { WANTED_MARGIN };
    cost.setup_us += us_since(started);
    for (i, &step) in list.iter().enumerate() {
    // A later step is only tried while nothing before it reaches, or only thinly (`THIN_MARGIN`): for a thin plan, only while the
    // search has made fewer than `THIN_ARCS` arcs.
    // A double jump is tried all the same, and a short hop's fast falls: they can hit sooner than the plain jump that reached
    // (`PLAIN_STEPS`).
    let fast = matches!(step, Step::DoubleShort | Step::Double);
    let done = i > 0 && best.map_or(false, |(b, _)| (b.margin >= THIN_MARGIN && enough(&b)) || arcs_here >= THIN_ARCS);
    if done && !fast && !(ff_on && step == Step::Short) {
        break;
    }
    // Past a plan that reached well, a short hop only with its fast falls; with Fast Fall on Yes, every jump.
    let ff_only = kit.fast_fall == FastFall::Only || (done && !fast);
    let pass_started = std::time::Instant::now();
    let pi = match step {
        Step::Full => 0,
        Step::Short => 1,
        Step::Run | Step::Sling => 2,
        Step::Double | Step::DoubleShort => 3,
    };
    // (jump applied on, frames of run, frames from the stick back to the jump for a slingshot), soonest jump first.
    let mut tries: Vec<(u32, u32, u32)> = match step {
        Step::Run if running.is_some() => (earliest..=earliest + MAX_RUN).map(|k| (k, k, 0)).collect(),
        // No jump before `not_before` (`plan_steps_after`): standing or walking first, then a run of up to `MAX_RUN` frames into a
        // jump within `AFTER_WAIT` frames of it (2026-11-21, the user's "yes, try it" to waiting, then running).
        Step::Run if not_before > 0 => (not_before..=not_before + AFTER_WAIT)
            .flat_map(|j| (1..=MAX_RUN.min(j.saturating_sub(run_from))).map(move |run| (j, run, 0)))
            .collect(),
        Step::Run => (1..=MAX_RUN).map(|run| (run_from + run, run, 0)).collect(),
        Step::Sling => (kit.sling_min_run..=MAX_RUN)
            .flat_map(|run| (1..=SLING_MAX_FLICK).map(move |flick| (1 + run + flick, run, flick)))
            .collect(),
        Step::Double | Step::DoubleShort if grounded => (earliest..=earliest + DOUBLE_WAIT.min(wait)).map(|jump_on| (jump_on, 0, 0)).collect(),
        _ => jumps.clone().map(|jump_on| (jump_on, 0, 0)).collect(),
    };
    tries.retain(|t| t.0 >= not_before && (run_start == 0 || t.0 - t.1 == run_start) && jump_at.map_or(true, |j| t.0 == j));
    tries.sort_by_key(|t| t.0);
    // The jumps each try is made with: whether a short hop, its heights, and the airborne frames a double jump may show on (0 for
    // none). From the ground a double jump goes on a full hop or a short hop: a short hop's is low and quick, which a full hop's
    // can't be (Switch 2, 2026-11-10: forced to full hop double jumps, none of 89 ground starts had a plan).
    // The fast falls a hop's search tries (`FF_TRIES`): from the first frame it's falling on, and in the air no sooner than an input
    // now could show.
    // Heights `h` (after any double jump on `double_on`): from the first frame it's falling on after the double jump, and in the
    // air no sooner than an input now could show. After a double jump only the soonest (the double jumps' own search is the big one).
    let fast_falls = |h: &[f32], double_on: u32| -> Vec<u32> {
        let skip = double_on.saturating_sub(1) as usize;
        if skip >= h.len() {
            return Vec::new();
        }
        let first = fast_fall_from(&h[skip..]);
        if first == 0 {
            return Vec::new();
        }
        let first = first + skip as u32;
        // In the air the flick shows the frame before the dive moves it, and goes out a frame before it shows: planned again on
        // airborne frame a, the soonest it can still be played is a + 3, a frame after an attack pressed now (`attack_from`, a + 2).
        // Allowed on a + 2, the plans made again each frame took a fast fall there that could no longer be played, then the next
        // frame's, and the aerial slid with it (PC lane, Battlefield, 2026-11-24: planned on frame 28, out on 31 and 32; across
        // every run, fast falls on or before the aerial hit 1 time in 6). After the aerial the plan stops changing.
        let first = if grounded { first } else { first.max(attack_from + 1) };
        let tries: &[u32] = if double_on > 0 || !matches!(step, Step::Full | Step::Short) { &FF_TRIES[..1] } else { &FF_TRIES };
        tries.iter().map(|t| first + t).filter(|&d| d >= from.max(2) && d > double_on + 1 && (d as usize) <= h.len()).collect()
    };
    // (short, heights, the airborne frames a double jump may show on (0 for none)).
    let variants: Vec<(bool, &[f32], Vec<u32>)> = match step {
        Step::DoubleShort => vec![(true, kit.short_hop, (kit.double_after_short..=kit.short_hop.len() as u32).collect())],
        Step::Double if grounded => vec![(false, kit.hop, (kit.double_after_full..=kit.hop.len() as u32).collect())],
        Step::Double if double_near > 0 => vec![(
            false,
            kit.hop,
            (double_from.max(double_near.saturating_sub(DOUBLE_NEAR))..=(double_near + DOUBLE_NEAR).min(kit.hop.len() as u32)).collect(),
        )],
        Step::Double => vec![(false, kit.hop, (double_from..=kit.hop.len() as u32).collect())],
        Step::Short => vec![(true, kit.short_hop, vec![0])],
        // A dash back's jump as a short hop too: the turned jump from the dash's first frame (the user, 2026-11-21: "you can input
        // jump during frame 1 of dashback to get a turned jump"), with no room to run, short of the target.
        Step::Run if back || running.is_some() => vec![(false, kit.hop, vec![0]), (true, kit.short_hop, vec![0])],
        _ => vec![(false, kit.hop, vec![0])],
    };
    // The kit's own cut rise, for fast falls (which keep the hop's own heights before they show).
    let own_cuts = kit.cut_rise;
    for (jump_on, run, sling) in tries {
        // Offset of the first airborne frame on the path.
        let path_offset = if jump_on == 0 { 1 } else { jump_on + kit.jump_squat + 1 };
        // Offset of the first active frame of an attack starting on airborne frame `a`.
        let first_box_on = |a: u32| path_offset + (a + first_hit_frame - 1) - from;
        if first_box_on(attack_from.max(from).max(kit.first_attack)) > horizon && earliest_window != u32::MAX {
            break; // this jump and every later one can only attack after the target has landed
        }
        // A later jump can't hit sooner than its attack's first active frame: once a robust, deep plan hits by then, stop
        // looking.
        if jump_on > 0 {
            if let Some((b, true)) = best.filter(|(b, _)| enough(b)) {
                if b.hit_on <= path_offset - 1 + first_hit_frame {
                    break;
                }
            }
        }
        // From the ground, the arc starts wherever the walk has carried it by the time it leaves.
        let (arc_x, arc_vx) = match partner {
            Partner::Moving { turning, .. } => takeoff(kit, x, vx, jump_on, turning),
            _ => (x, vx),
        };
        for &stick in STICKS.iter() {
            // With the stick held along the run through the jump, it leaves the ground faster and steers from the first frame.
            let hold = sling == 0 && run > 0 && stick as f32 == lr;
            let (arc_x, arc_vx) = if sling > 0 {
                sling_takeoff(kit, x, -lr, run, sling)
            } else if let (Some((t, x0)), true) = (running, run > 0) {
                // The jump published on offset `run` - 1 from now: frame t + run - 1 of the run from standing.
                run_takeoff(kit, x0, lr, t + run - 1, false, hold)
            } else if run > 0 {
                run_takeoff(kit, x, lr, run, back, hold)
            } else {
                (arc_x, arc_vx)
            };
            let room = if sling > 0 { kit.sling_room } else { run_room };
            if let (Some(t), true, 0) = (kit.track, run > 0, sling) {
                t.room_run(run_room, (arc_x - x).abs());
            }
            if run > 0 && (arc_x - x).abs() > room {
                continue;
            }
            let (before, stick_from) = if hold { (stick, 1) } else { (before, stick_from) };
            // A fast fall from the ground only with a jump within `FF_WAIT` frames of the earliest: a later one comes down later anyway.
            let ff_here = ff_on && (!grounded || run > 0 || sling > 0 || jump_on <= earliest + FF_WAIT);
            for (short, base, frames) in variants.iter().cloned() {
            for double_on in frames {
            // A later double jump can only attack later: once its first attack would come after the target has landed, or after a
            // robust, deep plan already hits, no later one can do better.
            if double_on > 0 {
                let first = first_box_on(double_on + 1);
                if first > horizon && earliest_window != u32::MAX {
                    break;
                }
                if let Some((b, true)) = best.filter(|(b, _)| enough(b)) {
                    if b.hit_on <= first {
                        break;
                    }
                }
            }
            // A double jump's heights, and its attack: only once it's showing, from the frame after its first. Only the full hop's
            // own rise is cut short by an early attack. With the stick against the facing as it shows, it's the back one.
            let double_back = double_on > 0 && (if double_on >= stick_from { stick } else { before }) as f32 * lr < 0.0;
            if double_on > 0 {
                with_double(kit, base, double_on, double_back, &mut doubled);
            }
            let jumped: &[f32] = if double_on > 0 { &doubled } else { base };
            let mut falls = if ff_here { fast_falls(jumped, double_on) } else { Vec::new() };
            if !ff_only {
                falls.insert(0, 0);
            }
            for fast_fall_on in falls {
            let t_arc = tick();
            if fast_fall_on > 0 {
                with_fast_fall(kit, jumped, fast_fall_on, &mut heights);
            }
            let first_attack = if double_on > 0 {
                double_on + 1
            } else if short {
                kit.short_first_attack
            } else {
                kit.first_attack
            };
            let vk = Kit {
                hop: if fast_fall_on > 0 { &heights } else { jumped },
                cut_rise: if short || double_on > 0 || fast_fall_on > 0 { &[] } else { kit.cut_rise },
                first_attack,
                jostle: Jostle { double_on, ..kit.jostle },
                double_shown: if double_on > 0 { double_on } else { kit.double_shown },
                double_back: if double_on > 0 { double_back } else { kit.double_back },
                ..*kit
            };
            let kit = &vk;
            let key = motion.map(|m| ArcKey {
                motion: m,
                short,
                double_on,
                double_back,
                fast_fall_on,
                x: arc_x.to_bits(),
                vx: arc_vx.to_bits(),
                from,
                base_y: base_y.to_bits(),
                before,
                stick,
                stick_from,
                lr: lr.to_bits(),
            });
            let landing = built_arc(&mut share, key, kit, arc_x, arc_vx, from, base_y, before, stick, stick_from, double_on, lr, &mut path);
            // On a stage with floors: it lands on the first it meets coming down, its arc and its attack's frames cut there.
            let landed;
            let kit = match landing {
                Some(m) if m >= from && (m as usize) < kit.hop.len() => {
                    path.truncate((m + 1 - from) as usize);
                    landed = Kit { hop: &kit.hop[..m as usize], ..*kit };
                    &landed
                }
                Some(m) if m < from => continue,
                _ => kit,
            };
            cost.arcs[pi] += 1;
            arcs_here += 1;
            let t_push = tick();
            push_before(kit, lr, &path, from, path_offset, double_on, target, &mut push);
            let t_reach = tick();
            if !exhaustive {
                let map_key = key.zip(target_id).map(|(arc, target)| MapKey { arc, target, path_offset });
                reach_into(&mut share, map_key, kit, &boxes, &path, from, path_offset, target, &bounds, &sorted_rises, &mut raw_reach, &mut reach);
            }
            let t_attack = tick();
            cost.part_ticks[0] += t_push - t_arc;
            cost.part_ticks[1] += t_reach - t_push;
            cost.part_ticks[2] += t_attack - t_reach;
            for attack_on in attack_from.max(from).max(kit.first_attack)..=kit.hop.len() as u32 {
                if first_box_on(attack_on) > horizon && earliest_window != u32::MAX {
                    break; // this attack and every later one come out after the target has landed
                }
                // A fast fall keeps the hop's own heights before it, so not an attack early enough to cut its rise.
                if fast_fall_on > 0 && double_on == 0 && !short && own_cuts.iter().any(|&(a, _)| a == attack_on) {
                    continue;
                }
                // A fast fall only once the aerial is out: its flick (showing on `fast_fall_on` - 1) after the aerial's first frame.
                // Flicked before it or on that frame, the aerial's start puts the fall back at the fall cap and keeps it there (PC lane,
                // Battlefield, 2026-11-24: Captain Falcon diving at 2.984 in his jump, then 1.865 from the aerial's first frame on;
                // the flick showing on that frame, 1.865 too), so it falls slower than the dive these heights have. Flicked later, it
                // dives at 2.984 as planned. Across every PC-lane run, plans with the fast fall on or before the aerial hit 1 time in
                // 6, after it 155 in 169.
                if fast_fall_on > 0 && fast_fall_on < attack_on + 2 {
                    continue;
                }
                // The map has the hop's own heights, which an attack early in a full hop changes, and Kazuya's in his double jump.
                // An air special's own path (`Move::phys`) isn't the hop's either.
                let cuts = kit.cut_rise.iter().any(|&(a, _)| a == attack_on) || air_vy_cuts(kit, attack_on) || kit.attack.phys.is_some();
                let t_short = tick();
                let mut shortcut = if exhaustive || cuts { None } else { out_of_reach(kit, &boxes, &reach, from, path_offset, attack_on) };
                let t_try = tick();
                cost.attack_ticks[0] += t_try - t_short;
                if shortcut.is_some() {
                    cost.skipped[pi] += 1;
                } else {
                    cost.trials[pi] += 1;
                }
                // An air special also B-reversed and wavebounced, where the kit has them (`Move::flips`).
                for flip in 0..=2u8 {
                if flip > 0 && kit.attack.flips[flip as usize - 1].is_empty() {
                    continue;
                }
                // The shortcut (`out_of_reach`) is the plain special's: flip 0 comes first and takes it.
                let t_one = tick();
                let t = match shortcut.take().filter(|_| flip == 0) {
                    Some(s) => s,
                    None => try_attack(kit, &boxes, lr, &path, from, path_offset, attack_on, target, &bounds, &push, flip),
                };
                cost.attack_ticks[1] += tick() - t_one;
                let candidate = |hit_on, hit_frame, margin| Plan {
                    jump_on, run, short, double_on, fast_fall_on, stick, attack_on, hit_on, hit_frame, margin, robust: false, deep: false,
                    sling, flip,
                };
                if t.window_on < earliest_window {
                    earliest_window = t.window_on;
                    soonest = Some(candidate(t.window_on, 0, f32::NEG_INFINITY));
                }
                match t.hit {
                    Some((hit_on, hit_frame, margin, Hit::Good)) => {
                        // Good with both other hurtboxes first, then with the envelope, then with the core; then the most
                        // margin up to WANTED_MARGIN, then the soonest hit, then the most margin.
                        let rank = |q: &Plan| {
                            (2 - q.robust as u8 - q.deep as u8, !q.robust as u8, -q.margin.min(margin_cap), q.hit_on, -q.margin)
                        };
                        let beats = |q: &Plan| match best {
                            None => true,
                            Some((b, _)) => rank(q).partial_cmp(&rank(&b)) == Some(core::cmp::Ordering::Less),
                        };
                        let good_with = |hurt: Hurt, grow: f32| {
                            let t = try_attack(kit, &boxes, lr, &path, from, path_offset, attack_on, &Target { hurt, grow, ..*target }, &bounds, &push, flip);
                            matches!(t.hit, Some((_, _, _, Hit::Good)))
                        };
                        let p = candidate(hit_on, hit_frame, margin);
                        // Each check costs another trial: only for a plan that could still win with it.
                        let t_checks = tick();
                        let robust = beats(&Plan { robust: true, deep: true, ..p }) && {
                            cost.checks[pi] += 1;
                            good_with(HURT_ENVELOPE, SHAPE_SLACK)
                        };
                        let deep = beats(&Plan { robust, deep: true, ..p }) && {
                            cost.checks[pi] += 1;
                            good_with(HURT_CORE, -SHAPE_SLACK)
                        };
                        cost.attack_ticks[2] += tick() - t_checks;
                        let p = Plan { robust, deep, ..p };
                        if beats(&p) {
                            best = Some((p, robust && deep));
                        }
                    }
                    Some((_, _, _, Hit::WrongHitbox)) => wrong_box = true,
                    Some((_, _, _, Hit::WrongWay)) => wrong_way = true,
                    None => {
                        if closest.map_or(true, |(_, g)| t.closest < g) && t.closest < f32::MAX {
                            closest = Some((candidate(t.window_on, 0, -t.closest), t.closest));
                        }
                    }
                }
                }
            }
            cost.part_ticks[3] += tick() - t_attack;
            }
            }
            }
        }
    }
    cost.us[pi] += us_since(pass_started);
    }
    if let Some((plan, _)) = best {
        return Some(Planned { plan, miss: None });
    }
    if let Some(l) = lands {
        if earliest_window as usize > l {
            let plan = soonest?;
            return Some(Planned { plan, miss: Some(Miss::TooLate(earliest_window - l as u32)) });
        }
    }
    let (plan, by) = closest.or(soonest.map(|p| (p, f32::INFINITY)))?;
    let miss = if wrong_way {
        Miss::WrongWay
    } else if wrong_box {
        Miss::WrongHitbox
    } else {
        Miss::OutOfReach(by)
    };
    Some(Planned { plan, miss: Some(miss) })
}

/// A ground plan's predicted path, for the offline replay to set against a log: per airborne frame from 1, (its offset from the
/// planning frame, the partner's x and y as the attack frames see them, the push's shift between the fighters). As `plan_with`
/// builds the arc and the push (not for a slingshot).
#[doc(hidden)]
pub fn trace(kit: &Kit, partner: Partner, lr: f32, target: &Target, p: &Plan) -> Vec<(u32, f32, f32, f32)> {
    let Partner::Moving { x, y, vx, turning, .. } = partner else { return Vec::new() };
    let path_offset = p.jump_on + kit.jump_squat + 1;
    let hold = p.sling == 0 && p.run > 0 && p.stick as f32 == lr;
    let (arc_x, arc_vx) = if p.run > 0 { run_takeoff(kit, x, lr, p.run, turning, hold) } else { takeoff(kit, x, vx, p.jump_on, turning) };
    let (before, stick_from) = if hold { (p.stick, 1) } else { (0, STICK_FROM) };
    let base = if p.short { kit.short_hop } else { kit.hop };
    let mut doubled = Vec::new();
    let double_back = p.double_on > 0 && (if p.double_on >= stick_from { p.stick } else { before }) as f32 * lr < 0.0;
    if p.double_on > 0 {
        with_double(kit, base, p.double_on, double_back, &mut doubled);
    }
    let jumped: &[f32] = if p.double_on > 0 { &doubled } else { base };
    let mut heights = Vec::new();
    if p.fast_fall_on > 0 {
        with_fast_fall(kit, jumped, p.fast_fall_on, &mut heights);
    }
    let first_attack = if p.double_on > 0 { p.double_on + 1 } else if p.short { kit.short_first_attack } else { kit.first_attack };
    let vk = Kit {
        hop: if p.fast_fall_on > 0 { &heights } else { jumped },
        cut_rise: if p.short || p.double_on > 0 || p.fast_fall_on > 0 { &[] } else { kit.cut_rise },
        first_attack,
        jostle: Jostle { double_on: p.double_on, ..kit.jostle },
        double_shown: if p.double_on > 0 { p.double_on } else { kit.double_shown },
        double_back: if p.double_on > 0 { double_back } else { kit.double_back },
        ..*kit
    };
    let kit = &vk;
    let mut path = Vec::new();
    arc(kit, arc_x, arc_vx, 1, y, before, p.stick, stick_from, p.double_on, &mut path);
    add_double_along(kit, lr, 1, &mut path);
    let mut push = Vec::new();
    push_before(kit, lr, &path, 1, path_offset, p.double_on, target, &mut push);
    let boxes = Boxes::new(kit);
    let hop = boxes.hop(kit, p.attack_on);
    let rise = aerial_rise(kit, p.attack_on);
    let plain = |n: u32| {
        let (x, y) = path[(n - 1) as usize];
        if n >= p.attack_on { (x, y - kit.hop[n as usize - 1] + hop[n as usize - 1] + rise) } else { (x, y) }
    };
    // An air special (`Move::phys`): its own path from the frame before it showed.
    let s = p.attack_on.max(2) - 1;
    let way = kit.attack.phys.map(|ph| {
        let ((x0, y0), (xp, yp)) = (plain(s), plain(s.max(2) - 1));
        let spec = if p.flip > 0 { kit.attack.flips[p.flip as usize - 1] } else { &[] };
        ph.path_flipped(lr * (x0 - xp), y0 - yp, kit.attack.root_up, kit.attack.root_along, p.flip, spec)
    });
    let at = |n: u32| match &way {
        Some(w) if n >= p.attack_on => {
            let (x0, y0) = plain(s);
            let (along, up) = w[((n - s) as usize).clamp(1, AIR_PHYS_FRAMES) - 1];
            (x0 + lr * along, y0 + up)
        }
        _ => plain(n),
    };
    let mut out = Vec::new();
    let mut under = push.get((p.attack_on.max(1) - 1) as usize).copied();
    for n in 1..=path.len() as u32 {
        let (px, py) = at(n);
        let offset = path_offset + n - 1;
        let shift = if n < p.attack_on {
            push.get((n - 1) as usize).map_or(0.0, |q| q.shift())
        } else {
            let k = n - p.attack_on + 1;
            let q = under.unwrap_or_default();
            let b = if k == 1 { kit.jostle.air(n, kit.jostle.double_on) } else { kit.jostle.attack_box(k) };
            if kit.jostle.on() && !target.jostle.is_empty() {
                under = Some(q.step(b, px, py, lr, target, offset as usize - 1));
            }
            q.shift()
        };
        out.push((offset, px, py, shift));
    }
    out
}

/// A fighter's vertical speed on the next frame of free fall. At or past the cap it's fast falling, or at its fall speed, and
/// keeps that speed.
pub fn fall_step(vy: f32, gravity: f32, fall_cap: f32) -> f32 {
    if vy <= -fall_cap {
        vy
    } else {
        (vy - gravity).max(-fall_cap)
    }
}

/// Where a partner already in the air goes on each airborne frame from `from`, holding `stick` (for the mod to steer by and
/// tests to check).
pub fn path(kit: &Kit, x: f32, vx: f32, from: u32, base_y: f32, stick: i8) -> Vec<(f32, f32)> {
    let mut out = Vec::new();
    arc(kit, x, vx, from, base_y, stick, stick, from, 0, &mut out);
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::zelda::*;

    fn kit() -> Kit<'static> {
        ZELDA_KIT
    }

    /// `wide_least` gives the number the fold over every rise did, bit for bit (TAIGA-1-US-21): Captain Falcon's 37 rises (his
    /// kit's aerial_rise, 13.0.5), Link's, and random tables, against hurt capsules and partners all around, with grown and
    /// shrunk hurtboxes and reaches from none to Ganondorf's.
    #[test]
    fn the_nearest_height_gives_the_folds_least_gap() {
        let falcon: &[f32] = &[
            0.0, 2.328, 3.104, 3.104, 3.103, 3.101, 3.098, 3.093, 3.085, 3.075, 3.061, 3.038, 3.004, 2.958, 2.901, 2.833, 2.755, 2.667,
            2.569, 2.463, 2.347, 2.224, 2.092, 1.953, 1.808, 1.655, 1.497, 1.324, 1.134, 0.936, 0.737, 0.547, 0.372, 0.222, 0.104, 0.027,
            0.0,
        ];
        let link: &[f32] = &[0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.452, 1.196, 1.64, 1.828, 1.8, 1.628, 1.38, 1.086, 0.777, 0.483];
        let mut s = 0x2545_f491u32;
        let mut rnd = move |lo: f32, hi: f32| {
            s ^= s << 13;
            s ^= s >> 17;
            s ^= s << 5;
            lo + (hi - lo) * (s >> 8) as f32 / (1u32 << 24) as f32
        };
        let (mut cases, mut nearer) = (0u32, 0u32);
        for round in 0..200_000 {
            let random: Vec<f32> = (0..(round % 12)).map(|_| rnd(-4.0, 6.0)).collect();
            let rises: &[f32] = match round % 3 {
                0 => falcon,
                1 => link,
                _ => &random,
            };
            let path = [(rnd(-60.0, 60.0), rnd(-10.0, 80.0))];
            let hurt = Hurt { low: rnd(-3.0, 4.0), high: rnd(4.0, 20.0), radius: rnd(1.0, 9.0) };
            let target = Target {
                path: &path,
                lands: None,
                you_x: 0.0,
                stun: &[],
                percent: 0.0,
                weight: 100.0,
                gravity: 0.1,
                shapes: &[],
                hurt,
                grow: if round % 4 == 0 { rnd(-0.5, 1.0) } else { 0.0 },
                jostle: &[],
            };
            // Partners near the capsule's height most of the time, where the choice of rise matters.
            let py = path[0].1 + rnd(-25.0, 30.0);
            let px = path[0].0 + rnd(-30.0, 30.0);
            let reach = rnd(0.0, 25.0);
            let fold = rises.iter().fold(far_gap(px, py, reach, &target, 0, &[]), |g, &r| g.min(far_gap(px, py + r, reach, &target, 0, &[])));
            // As `SortedRises` keeps them: ascending, no rise among them, each once.
            let mut sorted: Vec<f32> = core::iter::once(0.0).chain(rises.iter().copied()).collect();
            sorted.sort_by(f32::total_cmp);
            sorted.dedup_by(|a, b| a.to_bits() == b.to_bits());
            let least = wide_least(px, py, reach, &target, 0, &[], &sorted);
            assert_eq!(least.to_bits(), fold.to_bits(), "round {round}: {least} against the fold's {fold} (px {px} py {py} rises {rises:?})");
            cases += 1;
            nearer += (fold < far_gap(px, py, reach, &target, 0, &[])) as u32;
        }
        // The rises mattered in a good share of them: the test isn't only partners level with the capsule.
        assert!(nearer > cases / 10, "{nearer} of {cases}");
    }

    #[test]
    fn an_early_attack_cuts_the_rise_as_on_the_switch() {
        // Zelda on 13.0.5 with her forward air showing on airborne frame 2, then 3: heights on airborne frames 3 to 7.
        let zelda = kit();
        let boxes = Boxes::new(&zelda);
        for (a, logged) in [(2, [12.66, 14.26, 15.79, 17.25, 18.64]), (3, [14.74, 16.25, 17.69, 19.06, 20.36])] {
            let hop = boxes.hop(&zelda, a);
            for (i, y) in logged.iter().enumerate() {
                assert!((hop[2 + i] - y).abs() < 0.03, "attack on {a}, airborne {}: {} against {y}", 3 + i, hop[2 + i]);
            }
        }
        assert_eq!(boxes.hop(&zelda, 4), &ZELDA_FULL_HOP[..]);
    }

    fn at(path: &[(f32, f32)], lands: Option<usize>) -> Target<'_> {
        Target { path, lands, you_x: -1000.0, stun: &[], percent: 40.0, weight: 98.0, gravity: 0.0, shapes: &[], hurt: DEFAULT_HURT, grow: 0.0, jostle: &[] }
    }

    /// The share is one cache for the whole process, and the tests run on parallel threads: a test's share ending (or a new one
    /// beginning) clears the other's cache mid-run. Its plans stay right (a plan without the cache builds its own arcs), but the
    /// counts of arcs taken don't (2026-11-28: `no_kit_field_gets_past_the_share` saw none taken). The tests that begin a share
    /// take turns.
    fn share_test_turn() -> std::sync::MutexGuard<'static, ()> {
        static TURN: std::sync::Mutex<()> = std::sync::Mutex::new(());
        TURN.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// Plans made while an `ArcShare` lasts are the plans made without one, bit for bit (TAIGA-1-US-21): partners standing and
    /// walking, facing either way, each against nine flights as a search plans every DI's, on the Training stage and on
    /// Battlefield's floors (arcs landing on platforms), every move step. Most of the arcs come from the share.
    #[test]
    fn plans_sharing_arcs_are_the_plans_without() {
        let _turn = share_test_turn();
        let floors: &[(f32, f32, f32)] = &[(0.0, -70.0, 70.0), (27.2, -46.4, -17.6), (27.2, 17.6, 46.4), (54.4, -14.4, 14.4)];
        let kits = [kit(), Kit { floors, ..kit() }];
        let mut cases = Vec::new();
        for k in 0..kits.len() {
            for start in 0..5 {
                let x = -24.0 + 12.0 * start as f32;
                for partner in [Partner::Standing { x, y: 0.0 }, Partner::Moving { x, y: 0.0, vx: 0.9, turning: false, run_room: 40.0 }] {
                    for lr in [-1.0f32, 1.0] {
                        for di in 0..9 {
                            let (angle, speed) = ((40.0 + 5.0 * di as f32).to_radians(), 1.6 + 0.1 * (di % 4) as f32);
                            let (x0, y0) = (x + 14.0 * lr, 12.0);
                            let path: Vec<(f32, f32)> = (0..70)
                                .map(|i| {
                                    let t = i as f32;
                                    (x0 + lr * speed * angle.cos() * t, y0 + speed * angle.sin() * t - 0.03 * t * t)
                                })
                                .collect();
                            cases.push((k, partner, lr, path));
                        }
                    }
                }
            }
        }
        // Each flight planned for two moves, as a search plans each of the row's moves: their reach maps come from one shared map.
        let moves = [FAIR_LATE, BAIR_LATE];
        let run = |kits: &[Kit], share: bool| -> (Vec<String>, [u32; 4]) {
            let mut stats = [0u32; 4];
            let mut out = Vec::new();
            // One share per partner start and facing, its nine flights in it: a search's.
            for group in cases.chunks(9) {
                let s = share.then(ArcShare::begin);
                for attack in moves {
                    for (k, partner, lr, path) in group {
                        let kit = Kit { attack, ..kits[*k] };
                        out.push(format!("{:?}", plan_steps(&kit, *partner, *lr, &at(path, None), 1, &PLAIN_STEPS, &mut Cost::default())));
                    }
                }
                if let Some(s) = s {
                    for (t, v) in stats.iter_mut().zip(s.stats()) {
                        *t += v;
                    }
                }
            }
            (out, stats)
        };
        let (alone, _) = run(&kits, false);
        let (shared, [taken, built, maps_taken, maps_made]) = run(&kits, true);
        println!("{taken} arcs taken from the share, {built} built; {maps_taken} reach maps taken, {maps_made} made");
        for (i, (a, b)) in alone.iter().zip(&shared).enumerate() {
            assert_eq!(a, b, "case {i}");
        }
        assert!(alone.iter().filter(|p| p.contains("miss: None")).count() > 20, "too few plans reach to tell");
        assert!(taken > built, "{taken} arcs taken from the share, {built} built");
        assert!(maps_taken > maps_made / 2, "{maps_taken} reach maps taken, {maps_made} made");
    }

    /// The reach map as it was before TAIGA-1-US-21 (every rise folded for targets without shapes; `far_gap` and `gap` with their
    /// steps written out): what `reach_map` and the shared maps (`reach_raw`, `finish_reach`) must give bit for bit.
    fn reach_map_before(kit: &Kit, boxes: &Boxes, path: &[(f32, f32)], path_from: u32, path_offset: u32, target: &Target,
                        bounds: &[Option<Bound>], sorted: &SortedRises, out: &mut Vec<f32>) {
        let far_gap_before = |px: f32, py: f32, reach: f32, ti: usize| -> f32 {
            let (tx, ty) = target.path[ti];
            match (target.shapes.get(ti), bounds.get(ti).copied().flatten()) {
                (Some(Some(shape)), _) if shape.is_empty() => f32::MAX,
                (Some(Some(_)), Some((cx, cy, r))) => ((px - tx - cx).powi(2) + (py - ty - cy).powi(2)).sqrt() - r - reach - target.grow.max(0.0),
                _ => {
                    let hurt = &target.hurt;
                    let wide = Hurt {
                        low: hurt.low.min(HURT_ENVELOPE.low),
                        high: hurt.high.max(HURT_ENVELOPE.high),
                        radius: hurt.radius.max(HURT_ENVELOPE.radius) + target.grow.max(0.0),
                    };
                    let (hz, radius) = (0.0f32, reach);
                    let nearest = py.clamp(ty + wide.low, ty + wide.high);
                    let (dx, dy) = (px - tx, py - nearest);
                    (dx * dx + dy * dy + hz * hz).sqrt() - (radius + wide.radius)
                }
            }
        };
        out.clear();
        let root_reach = kit.attack.root_reach();
        let rises = rises(kit);
        let sorted = sorted.of(kit);
        for n in path_from..=kit.hop.len() as u32 {
            let ti = (path_offset + (n - path_from)) as usize - 1;
            if ti >= target.path.len() || target.lands.map_or(false, |l| ti + LAND_MARGIN >= l) {
                out.push(f32::NAN);
                continue;
            }
            let (px, py) = path[(n - path_from) as usize];
            let far = match (target.shapes.get(ti), bounds.get(ti).copied().flatten()) {
                (Some(Some(shape)), Some((_, cy, _))) if !shape.is_empty() => {
                    let ty = target.path[ti].1;
                    let r = nearest_rise(sorted, |r| py + r - ty - cy);
                    far_gap_before(px, py + r, boxes.reach, ti)
                }
                _ => {
                    let far = far_gap_before(px, py, boxes.reach, ti);
                    rises.iter().fold(far, |g, &r| g.min(far_gap_before(px, py + r, boxes.reach, ti)))
                }
            };
            out.push(far - root_reach);
        }
    }

    /// No kit number gets past the share's keys (TAIGA-1-US-21): for each of `Kit`'s fields, a kit with only it changed plans
    /// the same cases right after the unchanged kit in one `ArcShare` (so every arc and reach map it could take is there), and the
    /// plans are the ones it makes alone. A field the arcs or maps read but the keys don't would give it the other kit's arcs.
    /// The cases: standing, walking and turning, running, and in the air with a double jump to come, facing either way, on
    /// Battlefield's platforms, against flights with and without shapes and jostle boxes, every move step (slingshot on).
    #[test]
    fn no_kit_field_gets_past_the_share() {
        let _turn = share_test_turn();
        static FALCON_RISE: [f32; 8] = [0.0, 2.328, 3.104, 3.104, 3.1, 3.09, 3.06, 3.0];
        static ALONG: [f32; 5] = [0.3, 0.8, 1.2, 1.4, 1.5];
        static UP: [f32; 5] = [0.5, 1.4, 2.2, 2.6, 2.7];
        static ROOT: [f32; 5] = [0.0, 0.4, 0.9, 1.1, 1.0];
        static FLOORS: [(f32, f32, f32); 4] = [(0.0, -70.0, 70.0), (27.2, -46.4, -17.6), (27.2, 17.6, 46.4), (54.4, -14.4, 14.4)];
        static JOSTLE_BOX: [[f32; 4]; 1] = [[-3.0, 3.0, 0.0, 12.0]];
        let mut long_hop = Vec::new();
        extend_fall(&ZELDA_FULL_HOP, ZELDA_KIT.gravity, ZELDA_KIT.fall_cap, 30.0, &mut long_hop);
        let long_hop: &'static [f32] = Box::leak(long_hop.into_boxed_slice());
        let other_hop: &'static [f32] = Box::leak(long_hop.iter().map(|h| h * 0.97 + 0.1).collect::<Vec<_>>().into_boxed_slice());
        let other_short: &'static [f32] = Box::leak(ZELDA_SHORT_HOP.iter().map(|h| h * 1.03).collect::<Vec<_>>().into_boxed_slice());
        let anim = DoubleAnim { up: [&UP, &UP[..3]], along: [&ALONG, &ALONG[..3]], lift: false, air_vy: 0.0, root: [&ROOT, &ROOT[..4]] };
        let jostle = Jostle { jump: &JOSTLE_BOX, fall: &JOSTLE_BOX, double: &JOSTLE_BOX, attack: &JOSTLE_BOX, jump_from: 0.0, speed_now: 0.2, way_now: 1.0, double_on: 0 };
        let base = Kit {
            floors: &FLOORS,
            hop: long_hop,
            aerial_rise: &FALCON_RISE,
            double_anim: anim,
            jostle,
            sling_room: 30.0,
            sling_min_run: 3,
            run_turn_brake: 0.2,
            run_turn_speed: 0.8,
            dive_speed: 2.8,
            fast_fall: FastFall::Auto,
            ..kit()
        };
        let f = |v: f32| v * 1.07 + 0.01;
        let shift = |s: &'static [f32]| -> &'static [f32] { Box::leak(s.iter().map(|v| f(*v)).collect::<Vec<_>>().into_boxed_slice()) };
        let variants: Vec<(&str, Kit)> = vec![
            ("floors", Kit { floors: &FLOORS[..1], ..base }),
            ("jump_squat", Kit { jump_squat: base.jump_squat + 1, ..base }),
            ("hop", Kit { hop: other_hop, ..base }),
            ("short_hop", Kit { short_hop: other_short, ..base }),
            ("double_rise", Kit { double_rise: f(base.double_rise), ..base }),
            ("air_gravity", Kit { air_gravity: f(base.air_gravity), ..base }),
            ("double_speed", Kit { double_speed: f(base.double_speed), ..base }),
            ("double_accel", Kit { double_accel: f(base.double_accel), ..base }),
            ("double_after_full", Kit { double_after_full: base.double_after_full + 1, ..base }),
            ("double_after_short", Kit { double_after_short: base.double_after_short + 1, ..base }),
            ("allow", Kit { allow: Jumps::Short, ..base }),
            ("attack", Kit { attack: BAIR_LATE, ..base }),
            ("jostle", Kit { jostle: Jostle { speed_now: 0.0, way_now: -1.0, ..jostle }, ..base }),
            ("drift.accel", Kit { drift: Drift { accel: f(base.drift.accel), ..base.drift }, ..base }),
            ("drift.max", Kit { drift: Drift { max: f(base.drift.max), ..base.drift }, ..base }),
            ("drift.brake", Kit { drift: Drift { brake: f(base.drift.brake), ..base.drift }, ..base }),
            ("cut_rise", Kit { cut_rise: &[], ..base }),
            ("gravity", Kit { gravity: f(base.gravity), ..base }),
            ("fall_cap", Kit { fall_cap: f(base.fall_cap), ..base }),
            ("sling_room", Kit { sling_room: 45.0, ..base }),
            ("run_turn_brake", Kit { run_turn_brake: 0.35, ..base }),
            ("run_turn_speed", Kit { run_turn_speed: 0.6, ..base }),
            ("sling_min_run", Kit { sling_min_run: 5, ..base }),
            ("first_attack", Kit { first_attack: base.first_attack + 2, ..base }),
            ("short_first_attack", Kit { short_first_attack: base.short_first_attack + 2, ..base }),
            ("ground_brake", Kit { ground_brake: f(base.ground_brake), ..base }),
            ("jump_keeps", Kit { jump_keeps: f(base.jump_keeps) * 0.9, ..base }),
            ("turn_brake", Kit { turn_brake: f(base.turn_brake), ..base }),
            ("dash_speed", Kit { dash_speed: f(base.dash_speed), ..base }),
            ("dash_holds", Kit { dash_holds: base.dash_holds + 2, ..base }),
            ("run_speed", Kit { run_speed: f(base.run_speed), ..base }),
            ("run_accel", Kit { run_accel: f(base.run_accel), ..base }),
            ("turn_dash_lag", Kit { turn_dash_lag: base.turn_dash_lag + 1, ..base }),
            ("dash_run", Kit { dash_run: base.dash_run + 2, ..base }),
            ("turn_dash_run", Kit { turn_dash_run: base.turn_dash_run + 2, ..base }),
            ("dash_len", Kit { dash_len: base.dash_len + 2, ..base }),
            ("turn_dash_len", Kit { turn_dash_len: base.turn_dash_len + 2, ..base }),
            ("turn_len", Kit { turn_len: base.turn_len + 2, ..base }),
            ("lead_dashes", Kit { lead_dashes: !base.lead_dashes, ..base }),
            ("run_accel_stick", Kit { run_accel_stick: f(base.run_accel_stick), ..base }),
            ("dash_brake", Kit { dash_brake: f(base.dash_brake), ..base }),
            ("dash_brake_from", Kit { dash_brake_from: base.dash_brake_from + 3, ..base }),
            ("run_start", Kit { run_start: shift(&[1.2, 1.5, 1.7]), ..base }),
            ("run_hold", Kit { run_hold: f(base.run_hold) + 0.2, ..base }),
            ("run_lerp", Kit { run_lerp: 0.3, ..base }),
            ("turn_run", Kit { turn_run: shift(&[1.5, 1.0, 0.5, 0.1]), ..base }),
            ("turn_run_f", Kit { turn_run_f: shift(&[1.5, 1.0, 0.5, 0.1]), ..base }),
            ("walk", Kit { walk: shift(&[0.6, 0.9, 1.1, 1.2]), ..base }),
            ("dive_speed", Kit { dive_speed: f(base.dive_speed), ..base }),
            ("fast_fall", Kit { fast_fall: FastFall::Only, ..base }),
            ("aerial_rise", Kit { aerial_rise: &FALCON_RISE[..5], ..base }),
            ("double_anim.up", Kit { double_anim: DoubleAnim { up: [&UP[..4], &UP[..3]], ..anim }, ..base }),
            ("double_anim.along", Kit { double_anim: DoubleAnim { along: [&ALONG[..4], &ALONG[..3]], ..anim }, ..base }),
            ("double_anim.lift", Kit { double_anim: DoubleAnim { lift: true, ..anim }, ..base }),
            ("double_anim.air_vy", Kit { double_anim: DoubleAnim { air_vy: 1.5, ..anim }, ..base }),
            ("double_anim.root", Kit { double_anim: DoubleAnim { root: [&ROOT[..3], &ROOT[..4]], ..anim }, ..base }),
            ("double_shown", Kit { double_shown: 6, ..base }),
            ("double_back", Kit { double_back: !base.double_back, ..base }),
            ("depth_turns", Kit { depth_turns: !base.depth_turns, ..base }),
        ];
        let partners = [
            Partner::Standing { x: 0.0, y: 0.0 },
            Partner::Standing { x: 30.0, y: 27.2 },
            Partner::Moving { x: -5.0, y: 0.0, vx: 0.8, turning: true, run_room: 40.0 },
            Partner::Running { x: 4.0, y: 0.0, t: 6, run_room: 50.0 },
            Partner::Airborne { x: 3.0, vx: 0.5, airborne: 5, base_y: 0.0, stick_now: 1, attacking_since: None, double_from: 4, double_near: 0 },
        ];
        let shapes: Vec<Option<Vec<Capsule>>> = (0..90)
            .map(|i| (i % 6 != 0).then(|| vec![Capsule { ax: -1.0, ay: 2.0, bx: 1.0, by: 9.0, r: 2.5, az: 0.0, bz: 0.3 }]))
            .collect();
        let boxes: Vec<Option<[f32; 4]>> = (0..90).map(|i| (i % 5 != 2).then_some([-3.0, 3.0, 0.0, 11.0])).collect();
        let flight = |x0: f32, y0: f32, vx: f32, vy: f32| -> Vec<(f32, f32)> {
            (0..90).map(|i| (x0 + vx * i as f32, y0 + vy * i as f32 - 0.045 * (i * i) as f32)).collect()
        };
        let paths = [flight(14.0, 10.0, 0.9, 2.4), flight(-12.0, 25.0, -0.7, 1.8), flight(20.0, 4.0, 1.4, 2.9)];
        let run = |k: &Kit| -> Vec<String> {
            let mut out = Vec::new();
            for &p in &partners {
                for lr in [1.0f32, -1.0] {
                    for (i, path) in paths.iter().enumerate() {
                        let t = Target {
                            shapes: if i == 1 { &shapes } else { &[] },
                            jostle: if i != 0 { &boxes } else { &[] },
                            stun: &[],
                            ..at(path, None)
                        };
                        out.push(format!("{:?}", plan_steps(k, p, lr, &t, 1, &PLAIN_STEPS, &mut Cost::default())));
                    }
                }
            }
            out
        };
        let base_plans = run(&base);
        let mut changed = 0;
        for (name, v) in &variants {
            let alone = run(v);
            let share = ArcShare::begin();
            let primed = run(&base);
            let shared = run(v);
            let [taken, ..] = share.stats();
            drop(share);
            assert_eq!(primed, base_plans, "{name}: the unchanged kit's plans in the share");
            assert_eq!(shared, alone, "{name}: planned after the unchanged kit in one share, its plans aren't its own");
            assert!(taken > 0, "{name}: nothing taken from the share");
            changed += (alone != base_plans) as u32;
        }
        // Most changes move the plans, so a field the keys missed would show.
        assert!(changed as usize > variants.len() / 2, "{changed} of {} changes moved a plan", variants.len());
        println!("{changed} of {} field changes moved a plan; every kit's plans the same shared and alone", variants.len());
    }

    /// `reach_map`, and a map made once without the move's numbers then finished for each move (`reach_raw`, `finish_reach`), give
    /// the map as it was before, bit for bit (TAIGA-1-US-21): Captain Falcon's 37 rises, Link's, none; flights with no shapes,
    /// shapes (the circle around them), empty shapes, a mix; landing, grown and shrunk hurtboxes; moves reaching from none to far,
    /// with and without a root that moves them.
    #[test]
    fn reach_maps_made_once_are_the_maps_as_before() {
        let falcon: &[f32] = &[
            0.0, 2.328, 3.104, 3.104, 3.103, 3.101, 3.098, 3.093, 3.085, 3.075, 3.061, 3.038, 3.004, 2.958, 2.901, 2.833, 2.755, 2.667,
            2.569, 2.463, 2.347, 2.224, 2.092, 1.953, 1.808, 1.655, 1.497, 1.324, 1.134, 0.936, 0.737, 0.547, 0.372, 0.222, 0.104, 0.027,
            0.0,
        ];
        let link: &[f32] = &[0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.452, 1.196, 1.64, 1.828, 1.8, 1.628, 1.38, 1.086, 0.777, 0.483];
        let root_up: &[f32] = &[0.0, 0.8, 1.6, 2.1];
        let root_along: &[f32] = &[0.3, 0.9, 1.2, 1.0];
        let mut s = 0x6a09_e667u32;
        let mut rnd = move |lo: f32, hi: f32| {
            s ^= s << 13;
            s ^= s >> 17;
            s ^= s << 5;
            lo + (hi - lo) * (s >> 8) as f32 / (1u32 << 24) as f32
        };
        let (mut maps, mut frames, mut raw_skipped) = (0u32, 0u32, 0u32);
        let (mut raw, mut a, mut b, mut c) = (Vec::new(), Vec::new(), Vec::new(), Vec::new());
        for round in 0..3000 {
            let rises: &[f32] = [falcon, link, &[][..]][round % 3];
            let attack = if round % 4 == 0 { Move { root_up, root_along, ..FAIR_LATE } } else { [FAIR_LATE, BAIR_LATE, NAIR, UAIR][round % 4] };
            let k = Kit { aerial_rise: rises, attack, ..kit() };
            let mut boxes = Boxes::new(&k);
            let sorted = SortedRises::new(&k);
            let path_from = 1 + (round as u32 % 4);
            let path_offset = 1 + (round as u32 * 7 % 23);
            let (x0, y0, vx) = (rnd(-40.0, 40.0), rnd(-5.0, 30.0), rnd(-1.2, 1.2));
            let path: Vec<(f32, f32)> =
                (path_from..=k.hop.len() as u32).map(|n| (x0 + vx * n as f32, y0 + k.hop[n as usize - 1])).collect();
            let len = (rnd(10.0, 90.0)) as usize;
            let (tx0, ty0, tvx, tvy) = (x0 + rnd(-25.0, 25.0), y0 + rnd(-15.0, 35.0), rnd(-2.0, 2.0), rnd(-1.0, 2.5));
            let tpath: Vec<(f32, f32)> = (0..len).map(|i| (tx0 + tvx * i as f32, ty0 + tvy * i as f32 - 0.04 * (i * i) as f32)).collect();
            let shapes: Vec<Option<Vec<Capsule>>> = match round % 5 {
                0 | 1 => Vec::new(),
                _ => (0..len - (round % 3))
                    .map(|i| match (round + i) % 7 {
                        0 => None,
                        1 => Some(Vec::new()),
                        _ => Some(
                            (0..1 + (i % 4))
                                .map(|_| {
                                    let (ax, ay) = (rnd(-4.0, 4.0), rnd(0.0, 14.0));
                                    Capsule { ax, ay, bx: ax + rnd(-3.0, 3.0), by: ay + rnd(-3.0, 3.0), r: rnd(0.5, 3.0), az: 0.0, bz: 0.0 }
                                })
                                .collect(),
                        ),
                    })
                    .collect(),
            };
            let bounds: Vec<Option<Bound>> = shapes.iter().map(|s| s.as_deref().map(bound)).collect();
            let target = Target {
                path: &tpath,
                lands: if round % 3 == 0 { Some((rnd(5.0, len as f32 + 5.0)) as usize) } else { None },
                you_x: 0.0,
                stun: &[],
                percent: 0.0,
                weight: 100.0,
                gravity: 0.1,
                shapes: &shapes,
                hurt: Hurt { low: rnd(-3.0, 3.0), high: rnd(4.0, 18.0), radius: rnd(1.0, 8.0) },
                grow: [0.0, rnd(-0.6, 1.2)][round % 2],
                jostle: &[],
            };
            let kinds = target_kinds(&target, &bounds);
            let made = reach_raw(&k, &path, path_from, path_offset, &target, &bounds, sorted.of(&k), &kinds, &mut raw);
            // Each map for several reaches, from one raw map.
            for reach in [boxes.reach, 0.0, rnd(0.0, 30.0)] {
                boxes.reach = reach;
                reach_map_before(&k, &boxes, &path, path_from, path_offset, &target, &bounds, &sorted, &mut a);
                reach_map(&k, &boxes, &path, path_from, path_offset, &target, &bounds, &sorted, &mut b);
                let bits = |v: &[f32]| v.iter().map(|f| f.to_bits()).collect::<Vec<_>>();
                assert_eq!(bits(&a), bits(&b), "round {round}, reach {reach}: reach_map");
                if made {
                    finish_reach(&raw, &kinds, path_offset, reach, k.attack.root_reach(), &target, &mut c);
                    assert_eq!(bits(&a), bits(&c), "round {round}, reach {reach}: the shared map");
                } else {
                    raw_skipped += 1;
                }
                maps += 1;
                frames += a.iter().filter(|g| !g.is_nan()).count() as u32;
            }
        }
        assert!(frames > maps * 5, "{frames} frames in {maps} maps");
        assert!(raw_skipped == 0, "{raw_skipped} maps not made once");
    }

    #[test]
    fn an_attack_longer_than_the_push_is_followed_is_planned() {
        // Young Link's down air from high up against Donkey Kong (box, 2026-11-18): the attack's boxes went on past PUSH_FRAMES,
        // the push's index reached 64 and the mod panicked. One box on attack frame 70, and a hop long enough to get there.
        let hop: &'static [f32] = Box::leak(vec![30.0f32; 160].into_boxed_slice());
        let late: &'static [Hitbox] = Box::leak(Box::new([Hitbox {
            frame: 70, id: 0, forward: 0.0, up: 0.0, radius: 6.0, damage: 10.0, kbg: 100.0, bkb: 20.0, to: (0.0, 0.0), depth: (0.0, 0.0),
        }]));
        let kit = Kit { hop, attack: Move { boxes: late, wanted_from: 0.0, wanted_below: f32::MAX, ..FAIR_LATE }, ..kit() };
        assert!(Boxes::new(&kit).frames.len() > PUSH_FRAMES);
        let path = vec![(-3.0, 30.0); 200];
        let _ = plan(&kit, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&path, None), 1);
    }

    #[test]
    fn real_hurtboxes_are_used_where_known() {
        // A target 14 in front at the height of airborne frame 13. The guess has it hittable; the real hurtbox is one small
        // capsule far above its position, out of reach.
        let path = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let guessed = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&path, None), 1).unwrap();
        assert!(guessed.miss.is_none(), "{guessed:?}");
        let far = Capsule { ax: 0.0, ay: 60.0, bx: 0.0, by: 61.0, r: 0.5, az: 0.0, bz: 0.0 };
        let shapes = vec![Some(vec![far]); 80];
        let known = Target { shapes: &shapes, ..at(&path, None) };
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &known, 1).unwrap();
        assert!(matches!(p.miss, Some(Miss::OutOfReach(_))), "{p:?}");
    }

    #[test]
    fn an_empty_shape_is_out_of_reach() {
        // As `real_hurtboxes_are_used_where_known`, but past the frames known the shape is empty: the mod's mark for a frame past a
        // hurtbox file's animation (SSBU Reversing Agent docs/PARTNER_SLINGSHOT.md). The guess would reach there; nothing does now.
        let path = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let far = Capsule { ax: 0.0, ay: 60.0, bx: 0.0, by: 61.0, r: 0.5, az: 0.0, bz: 0.0 };
        let mut shapes = vec![Some(vec![far]); 5];
        shapes.resize(80, None);
        let guessed = Target { shapes: &shapes, ..at(&path, None) };
        assert!(plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &guessed, 1).unwrap().miss.is_none());
        shapes[5..].iter_mut().for_each(|s| *s = Some(Vec::new()));
        let marked = Target { shapes: &shapes, ..at(&path, None) };
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &marked, 1).unwrap();
        assert!(matches!(p.miss, Some(Miss::OutOfReach(_))), "{p:?}");
    }

    #[test]
    fn the_distance_to_a_capsule_is_to_its_nearest_point() {
        let c = Capsule { ax: 0.0, ay: 0.0, bx: 0.0, by: 10.0, r: 1.0, az: 0.0, bz: 0.0 };
        const NONE: (f32, f32, f32) = (0.0, 0.0, 0.0);
        for around in [None, Some(bound(&[c]))] {
            assert!((gap_shape(3.0, 5.0, 0.0, NONE, 1.0, 0.0, 0.0, &[c], 0.0, around) - 1.0).abs() < 1e-5);
            assert!((gap_shape(0.0, 13.0, 0.0, NONE, 1.0, 0.0, 0.0, &[c], 0.0, around) - 1.0).abs() < 1e-5);
            assert!((gap_shape(3.0, 5.0, 0.0, NONE, 1.0, 0.0, 0.0, &[c], 0.5, around) - 0.5).abs() < 1e-5);
        }
        // Far away, the circle answers: never more than the true distance.
        assert!(gap_shape(40.0, 5.0, 0.0, NONE, 1.0, 0.0, 0.0, &[c], 0.0, Some(bound(&[c])))
            <= gap_shape(40.0, 5.0, 0.0, NONE, 1.0, 0.0, 0.0, &[c], 0.0, None));
    }

    /// The game's hits on Switch 1 against the planner's 3D distance, on every frame of two runs where a box came within 1.5 of a
    /// hurtbox (13.0.5, 2026-11-14, test build `hurt3d-test-2d18d377`: Whole Drill with the back air forced, `h3-wbair`, and the
    /// meteor's starts sweep, `h3-meteor`). Each frame: the boxes where the bones put them and the hurtboxes as the hit module
    /// held them, relative to the target, and whether the game hit. Side on (no depth), 29 back airs overlapped by 0.51 and missed.
    #[test]
    fn the_switchs_hits_follow_the_3d_distance() {
        let (mut frames, mut flat_wrong) = (0, 0);
        for line in include_str!("../tests/data/contacts3d.txt").lines().filter(|l| !l.trim().is_empty()) {
            let field = |k: &str| line.split_whitespace().find_map(|w| w.strip_prefix(k)).unwrap();
            let nums = |s: &str| s.split(',').map(|v| v.parse::<f32>().unwrap()).collect::<Vec<_>>();
            let hit = field("hit=") == "1";
            let shape: Vec<Capsule> = field("parts=")
                .split(';')
                .map(nums)
                .map(|p| Capsule { ax: p[0], ay: p[1], az: p[2], bx: p[3], by: p[4], bz: p[5], r: p[6] })
                .collect();
            let flat: Vec<Capsule> = shape.iter().map(|c| Capsule { az: 0.0, bz: 0.0, ..*c }).collect();
            let boxes: Vec<Vec<f32>> = field("boxes=").split(';').map(nums).collect();
            // A box out the frame before too sweeps from where it was (the game's interpolation): a hit there can come from further.
            let swept = boxes.iter().any(|b| b[7] > 0.0);
            let near = |shape: &[Capsule], depth: bool| {
                boxes
                    .iter()
                    .map(|b| {
                        let (z, tz) = if depth { (b[2], b[5]) } else { (0.0, 0.0) };
                        gap_shape(b[0], b[1], z, (b[3], b[4], tz), b[6], 0.0, 0.0, shape, 0.0, None)
                    })
                    .fold(f32::MAX, f32::min)
            };
            let (g, g_flat) = (near(&shape, true), near(&flat, false));
            if hit && !swept {
                assert!(g < 0.0, "a hit {g:.3} away: {line}");
            }
            if !hit {
                // The meteor's first frame twice overlapped by 0.05 without hitting: within how far the logged positions can be off.
                assert!(g > -0.06, "no hit at {g:.3}: {line}");
            }
            flat_wrong += ((!hit && g_flat < -0.06) || (hit && !swept && g_flat > 0.0)) as u32;
            frames += 1;
        }
        println!("{frames} frames; side on, {flat_wrong} would be wrong");
        assert!(frames >= 30 && flat_wrong >= 3, "{frames} {flat_wrong}");
    }

    #[test]
    fn a_fighter_turned_round_facing_left_has_its_boxes_depth_the_other_way() {
        // Ganondorf's forward air, frame 17, box 1: the kit's depth 1.075; facing left the game logged -1.206 (box, 2026-11-17).
        let b = Hitbox { frame: 17, id: 1, forward: 13.4, up: 4.6, radius: 5.5, damage: 18.0, kbg: 93.0, bkb: 20.0, to: (0.0, 0.0),
                         depth: (1.075, 1.5) };
        let turned = Kit { depth_turns: true, ..kit() };
        let close = |(z, dz): (f32, f32), (wz, wdz): (f32, f32)| (z - wz).abs() < 1e-5 && (dz - wdz).abs() < 1e-5;
        assert!(close(box_depth(&turned, -1.0, &b), (-1.075, -0.425)));
        assert!(close(box_depth(&turned, 1.0, &b), (1.075, 0.425)));
        // Mirrored (the rest): the same depth either way.
        assert!(close(box_depth(&kit(), -1.0, &b), (1.075, 0.425)));
        assert!(close(box_depth(&kit(), 1.0, &b), (1.075, 0.425)));
    }

    #[test]
    fn depth_counts() {
        // 3 to the side and 4 deep: 5 away, less the radii.
        let c = Capsule { ax: 0.0, ay: 0.0, bx: 0.0, by: 10.0, r: 1.0, az: 4.0, bz: 4.0 };
        const NONE: (f32, f32, f32) = (0.0, 0.0, 0.0);
        assert!((gap_shape(3.0, 5.0, 0.0, NONE, 1.0, 0.0, 0.0, &[c], 0.0, None) - 3.0).abs() < 1e-5);
        // A box at the hurtbox's own depth: side on again.
        assert!((gap_shape(3.0, 5.0, 4.0, NONE, 1.0, 0.0, 0.0, &[c], 0.0, None) - 1.0).abs() < 1e-5);
        // A box drawn out in depth through the hurtbox's: side on again too.
        assert!((gap_shape(3.0, 5.0, 0.0, (0.0, 0.0, 8.0), 1.0, 0.0, 0.0, &[c], 0.0, None) - 1.0).abs() < 1e-5);
        // Segments that cross side on but pass 2 apart in depth.
        let flat = Capsule { ax: -5.0, ay: 5.0, bx: 5.0, by: 5.0, r: 0.5, az: 2.0, bz: 2.0 };
        assert!((gap_shape(0.0, 0.0, 0.0, (0.0, 10.0, 0.0), 0.5, 0.0, 0.0, &[flat], 0.0, None) - 1.0).abs() < 1e-5);
        // The guessed hurtbox sits at depth 0.
        assert!((gap(3.0, 5.0, 4.0, NONE, 1.0, 0.0, 0.0, &Hurt { low: 0.0, high: 10.0, radius: 1.0 }) - 3.0).abs() < 1e-5);
    }

    #[test]
    fn hitstun_matches_the_switch() {
        // Mario (weight 98) at 48.4% hit by box 1 for 4.2% launched at 1.123 a frame, kb about 37.4: hitstun about 15.
        // Box 3 at 48.4% kept a launch with 20.95 frames left.
        let b1 = ZELDA_FAIR.iter().find(|b| b.id == 1).unwrap();
        let b3 = ZELDA_FAIR.iter().find(|b| b.id == 3).unwrap();
        assert!((hitstun(b1, 48.4, 98.0) - 15.0).abs() < 0.5, "{}", hitstun(b1, 48.4, 98.0));
        assert!(hitstun(b3, 48.4, 98.0) < 20.95);
    }

    #[test]
    fn a_hit_that_gives_less_hitstun_than_is_left_goes_the_wrong_way() {
        let path = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let stun = vec![40.0; 80];
        let target = Target { stun: &stun, ..at(&path, None) };
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &target, 1).unwrap();
        assert!(matches!(p.miss, Some(Miss::WrongWay)), "{p:?}");
    }

    #[test]
    fn a_walking_start_takes_off_as_on_the_switch() {
        // Zelda walking left at 0.909 from 44.528, the jump published now. Switch, 13.0.5.
        let zelda = kit();
        let (x, vx) = takeoff(&zelda, 44.528, -0.9093, 1, false);
        assert!((x - 41.583).abs() < 0.01, "{x}");
        let first = arc_first(&zelda, x, vx);
        assert!((first - -0.3875).abs() < 0.002, "{first}");
        // A frame's wait first.
        let (x, vx) = takeoff(&zelda, 44.528, -0.9093, 2, false);
        assert!((x - 41.137).abs() < 0.01, "{x}");
        assert!((arc_first(&zelda, x, vx) - -0.3063).abs() < 0.002);
        // A slow walk has stopped by the time it leaves.
        let (x, vx) = takeoff(&zelda, 0.0, -0.2879, 1, false);
        assert!((x - -0.5157).abs() < 0.01, "{x}");
        assert_eq!(vx.abs(), 0.0);
    }

    #[test]
    fn turning_around_from_a_walk_takes_off_as_on_the_switch() {
        // Walking left at 0.909 from 44.528: the stick back for two frames, the jump published the frame after. Switch, 13.0.5.
        let zelda = kit();
        let (x, vx) = takeoff(&zelda, 44.528, -0.9093, 3, true);
        assert!((x - 41.248).abs() < 0.01, "{x}");
        let first = arc_first(&zelda, x, vx);
        assert!((first - -0.1634).abs() < 0.002, "{first}");
    }

    #[test]
    fn turning_around_waits_for_the_turn() {
        // Facing right with the target to the left: planned facing left, the jump can't be applied before offset 3.
        let target = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let p = plan(&kit(), Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: true, run_room: 0.0 }, -1.0, &at(&target, None), 3).unwrap();
        assert!(p.miss.is_none(), "{p:?}");
        assert!(p.plan.jump_on >= 3, "{p:?}");
    }

    fn arc_first(kit: &Kit, x: f32, vx: f32) -> f32 {
        let mut out = Vec::new();
        arc(kit, x, vx, 1, 0.0, 0, 0, STICK_FROM, 0, &mut out);
        out[0].0 - x
    }

    #[test]
    fn standing_still_and_moving_at_no_speed_plan_alike() {
        let target = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let a = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, None), 1).unwrap();
        let b = plan(&kit(), Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: false, run_room: 0.0 }, -1.0, &at(&target, None), 1).unwrap();
        assert_eq!(a, b);
    }

    #[test]
    fn a_walking_start_finds_a_good_hit() {
        let target = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let moving = plan(&kit(), Partner::Moving { x: 0.0, y: 0.0, vx: -0.9, turning: false, run_room: 0.0 }, -1.0, &at(&target, None), 1).unwrap();
        assert!(moving.miss.is_none(), "{moving:?}");
    }

    #[test]
    fn a_run_takes_off_as_on_the_switch() {
        // Zelda from 70 facing left, full stick for this many frames, then the jump. Distance covered by the last squat frame. Switch, 13.0.5.
        let zelda = kit();
        for (run, released, held) in [(1, 5.526, 5.526), (5, 13.358, 13.358), (6, 14.968, 14.968), (8, 17.840, 17.840), (10, 20.248, 20.404),
                                      (12, 22.916, 23.264), (15, 27.206, 27.554), (20, 34.356, 34.704), (25, 41.506, 41.854)] {
            let (x, _) = run_takeoff(&zelda, 70.0, -1.0, run, false, false);
            assert!((70.0 - x - released).abs() < 0.01, "run {run}: {} against {released}", 70.0 - x);
            let (x, _) = run_takeoff(&zelda, 70.0, -1.0, run, false, true);
            assert!((70.0 - x - held).abs() < 0.01, "run {run} held: {} against {held}", 70.0 - x);
        }
        // Speed on the first airborne frame.
        for (run, speed) in [(1, 1.086), (5, 1.086), (8, 0.959), (10, 0.796), (15, 0.7514), (25, 0.7514)] {
            let (x, vx) = run_takeoff(&zelda, 70.0, -1.0, run, false, false);
            let first = arc_first(&zelda, x, vx);
            assert!((first + speed).abs() < 0.002, "run {run}: {first} against {speed}");
        }
        // With the stick held it leaves at full air speed.
        assert_eq!(run_takeoff(&zelda, 70.0, -1.0, 15, false, true).1, -zelda.drift.max);
    }

    #[test]
    fn a_dash_back_takes_off_as_on_the_switch() {
        // The same from 70, the stick the other way: she turns around as she dashes. Switch, 13.0.5.
        let zelda = kit();
        for (run, released) in [(4, 7.484), (6, 11.400), (8, 14.968), (10, 17.840), (15, 24.346)] {
            let (x, _) = run_takeoff(&zelda, 70.0, 1.0, run, true, false);
            assert!((x - 70.0 - released).abs() < 0.01, "run {run}: {} against {released}", x - 70.0);
        }
        let (x, _) = run_takeoff(&zelda, 70.0, 1.0, 15, true, true);
        assert!((x - 70.0 - 24.694).abs() < 0.01, "{x}");
        let (x, vx) = run_takeoff(&zelda, 70.0, 1.0, 15, true, false);
        assert!((arc_first(&zelda, x, vx) - 0.7514).abs() < 0.002);
    }

    #[test]
    fn it_runs_only_when_jumping_from_where_it_is_cannot_reach() {
        // Within reach of a jump: no run.
        let near = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let standing = Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: false, run_room: f32::MAX };
        let p = plan(&kit(), standing, -1.0, &at(&near, None), 1).unwrap();
        assert!(p.miss.is_none() && p.plan.run == 0, "{p:?}");
        // Well beyond it, with time to get there.
        let far = vec![(-55.0, 20.0); 40];
        let p = plan(&kit(), standing, -1.0, &at(&far, None), 1).unwrap();
        assert!(p.miss.is_none(), "{p:?}");
        assert!(p.plan.run > 0 && p.plan.jump_on == 1 + p.plan.run, "{p:?}");
    }

    #[test]
    fn a_running_partner_plans_the_run_on_from_where_it_is() {
        // A target far along: from standing it runs, then jumps. Five frames into that run, it plans the same run on.
        let far = vec![(-80.0, 20.0); 90];
        let standing = Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: false, run_room: f32::MAX };
        let p = plan(&kit(), standing, -1.0, &at(&far, None), 1).unwrap();
        assert!(p.miss.is_none() && p.plan.run > 5, "{p:?}");
        let t = 5;
        let running = Partner::Running { x: -run_held(&kit(), t).0, y: 0.0, t, run_room: f32::MAX };
        let shifted: Vec<(f32, f32)> = far.iter().skip(t as usize).copied().collect();
        let q = plan(&kit(), running, -1.0, &at(&shifted, None), 1).unwrap();
        assert!(q.miss.is_none(), "{q:?}");
        // As soon as the run from standing would hit, or sooner: running on it reaches as far, and further.
        assert!(q.plan.hit_on + t <= p.plan.hit_on, "{p:?} {q:?}");
        // Its speed puts it at that frame of the run.
        assert_eq!(run_frame_for(&kit(), 0.0, Some(t - 1)), t);
    }

    #[test]
    fn a_partner_that_cannot_dash_does_not_run() {
        let far = vec![(-55.0, 20.0); 40];
        let partner = Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: false, run_room: 0.0 };
        // (Since 2026-11-21 a short hop's double jump that fast falls after it may reach it all the same: not with a run.)
        let p = plan(&kit(), partner, -1.0, &at(&far, None), 1).unwrap();
        assert!(p.plan.run == 0 && (p.miss.is_some() || p.plan.fast_fall_on > 0), "{p:?}");
        // Nor does one planned from a Whole Drill's standing start.
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&far, None), 1).unwrap();
        assert!(p.plan.run == 0 && (p.miss.is_some() || p.plan.fast_fall_on > 0), "{p:?}");
    }

    #[test]
    fn it_stops_short_of_a_fighter_in_the_way() {
        let far = vec![(-55.0, 20.0); 40];
        let open = plan(&kit(), Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: false, run_room: f32::MAX }, -1.0, &at(&far, None), 1).unwrap();
        let (x, _) = run_takeoff(&kit(), 0.0, -1.0, open.plan.run, false, open.plan.stick == -1);
        assert!(open.miss.is_none() && x < -5.0, "{open:?}");
        // With less room than that run needs, it can't get there.
        let partner = Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: false, run_room: x.abs() - 2.0 };
        let p = plan(&kit(), partner, -1.0, &at(&far, None), 1).unwrap();
        if p.miss.is_none() {
            assert!(run_takeoff(&kit(), 0.0, -1.0, p.plan.run, false, p.plan.stick == -1).0.abs() <= x.abs() - 2.0, "{p:?}");
        }
    }

    #[test]
    fn a_dash_back_needs_no_turn_first() {
        // Facing away and needing to face left: the run starts on the first frame, though a plain jump would have to wait for the turn.
        let far = vec![(-55.0, 20.0); 40];
        let partner = Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: true, run_room: f32::MAX };
        let p = plan(&kit(), partner, -1.0, &at(&far, None), 3).unwrap();
        assert!(p.miss.is_none(), "{p:?}");
        assert_eq!(p.plan.jump_on, 1 + p.plan.run, "{p:?}");
    }

    #[test]
    fn free_fall_matches_the_logged_hop() {
        // From airborne frame 6 on, her hop is plain free fall: gravity 0.071 a frame, capped at 1.35.
        let mut vy = ZELDA_FULL_HOP[5] - ZELDA_FULL_HOP[4];
        let mut y = ZELDA_FULL_HOP[5];
        for (n, logged) in ZELDA_FULL_HOP.iter().enumerate().skip(6) {
            vy = fall_step(vy, 0.071, 1.35);
            y += vy;
            assert!((y - logged).abs() < 0.04, "airborne {}: {y} against {logged}", n + 1);
        }
        // Fast falling keeps its speed.
        assert_eq!(fall_step(-2.2, 0.071, 1.35), -2.2);
    }

    #[test]
    fn a_partner_already_falling_plans_from_its_own_fall() {
        // Falling from 30 up, with room for 40 frames: a target ahead of her and a bit below is reachable.
        let mut hop = vec![0.0f32];
        let (mut vy, mut y) = (-0.2f32, 0.0f32);
        for _ in 0..40 {
            vy = fall_step(vy, 0.071, 1.35);
            y += vy;
            hop.push(y);
        }
        let zelda = Kit { hop: &hop, cut_rise: &[], first_attack: 1, ..kit() };
        let partner = Partner::Airborne { x: 0.0, vx: 0.0, airborne: 1, base_y: 30.0, stick_now: 0, attacking_since: None, double_from: 0, double_near: 0 };
        let target = vec![(-14.0, 20.0); 80];
        let p = plan(&zelda, partner, -1.0, &at(&target, None), 1).unwrap();
        assert!(p.miss.is_none(), "{p:?}");
        assert_eq!(p.plan.jump_on, 0);
        assert!(p.plan.attack_on >= 3, "an attack can't show before the frame after next: {p:?}");
    }

    #[test]
    fn full_drift_matches_the_logged_hop() {
        // Logged: speed 0.065, 0.13, ... from the first drifting frame, capped at 1.092 from the 17th.
        let p = path(&kit(), 0.0, 0.0, 1, 0.0, 1);
        assert!((p[0].0 - 0.065).abs() < 1e-4);
        assert!((p[1].0 - (0.065 + 0.13)).abs() < 1e-4);
        assert!((p[20].0 - p[19].0 - 1.092).abs() < 1e-4);
        assert!((p[23].1 - 31.55).abs() < 0.01, "apex {}", p[23].1);
    }

    #[test]
    fn a_target_hanging_where_the_late_hit_goes_is_hit_by_it() {
        // Standing at 0 facing left; the target hangs well in front at the height of airborne frame 13, low enough that the
        // late boxes reach it on her way up, from behind it.
        let n = 13usize;
        let target = vec![(-14.0, ZELDA_FULL_HOP[n - 1] - 6.0); 80];
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, None), 1).unwrap();
        assert!(p.miss.is_none(), "{p:?}");
        assert!(p.plan.hit_frame >= 6 && p.plan.margin > 0.0, "{p:?}");
    }

    #[test]
    fn a_target_right_on_top_of_her_would_go_the_wrong_way() {
        // Hanging just behind her middle, with no drift to get in front of it: every box meeting it has its centre ahead
        // of the target.
        let still = Kit { drift: Drift { accel: 0.0, max: 0.0, brake: 0.0 }, ..kit() };
        let target = vec![(0.5, 20.0); 80];
        let p = plan(&still, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, None), 1).unwrap();
        assert!(matches!(p.miss, Some(Miss::WrongWay)), "{p:?}");
    }

    #[test]
    fn the_reaction_rule_holds() {
        let target = vec![(-14.0, 20.0); 120];
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, None), 15).unwrap();
        assert!(p.plan.jump_on >= 15, "{p:?}");
    }

    #[test]
    fn airborne_attacks_wait_for_the_reaction_and_the_frame_already_set() {
        let target = vec![(-14.0, 20.0); 120];
        let partner = Partner::Airborne { x: 0.0, vx: 0.0, airborne: 5, base_y: 0.0, stick_now: 0, attacking_since: None, double_from: 0, double_near: 0 };
        let p = plan(&kit(), partner, -1.0, &at(&target, None), 1).unwrap();
        assert!(p.plan.attack_on >= 7, "{p:?}");
    }

    #[test]
    fn a_target_that_lands_first_is_too_late() {
        let mut target = vec![(-14.0, 3.0); 6];
        target.extend(vec![(-14.0, 0.0); 40]);
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, Some(6)), 1).unwrap();
        assert!(matches!(p.miss, Some(Miss::TooLate(_))), "{p:?}");
    }

    #[test]
    fn the_short_hop_is_free_fall_as_on_the_switch() {
        // Logged: 1.4356 up on airborne frame 1, then 0.071 less each frame, falling at most 1.35.
        let (mut y, mut vy) = (0.0f32, 1.4356f32 + 0.071);
        for (n, logged) in ZELDA_SHORT_HOP.iter().enumerate() {
            vy = fall_step(vy, 0.071, 1.35);
            y += vy;
            assert!((y - logged).abs() < 0.002, "airborne {}: {y} against {logged}", n + 1);
        }
    }

    #[test]
    fn a_double_jump_rises_as_on_the_switch() {
        // Switch, runs/c1 case 32: a full hop, a double jump published on its airborne frame 21, showing on 23.
        let mut heights = Vec::new();
        with_double(&kit(), &ZELDA_FULL_HOP, 23, false, &mut heights);
        assert_eq!(&heights[..23], &ZELDA_FULL_HOP[..23]);
        for (n, logged) in [(24, 33.5958), (25, 35.6059), (26, 37.5450), (40, 57.2378), (53, 63.0634), (72, 49.9938), (73, 48.6438), (80, 39.1938)] {
            assert!((heights[n - 1] - logged).abs() < 0.003, "airborne {n}: {} against {logged}", heights[n - 1]);
        }
        assert!(*heights.last().unwrap() >= 0.0 && heights.last().unwrap() - 1.35 < 0.0, "it lands on the frame after the last");
    }

    #[test]
    fn a_double_jump_sets_the_speed_across_as_on_the_switch() {
        // runs/c1 case 35: from x 70 facing left, drift forward from airborne frame 6, the double jump showing on 23.
        let zelda = kit();
        let mut heights = Vec::new();
        with_double(&zelda, &ZELDA_FULL_HOP, 23, false, &mut heights);
        let dj = Kit { hop: &heights, ..zelda };
        let mut out = Vec::new();
        let before = arc(&dj, 70.0, 0.0, 1, 0.0, 0, -1, 6, 23, &mut out);
        assert!((before + 1.092).abs() < 1e-4, "{before}");
        for (n, logged) in [(15, 66.425), (22, 60.068), (23, 58.976), (24, 58.011), (25, 56.981), (26, 55.889), (27, 54.797)] {
            assert!((out[n - 1].0 - logged).abs() < 0.002, "airborne {n}: {} against {logged}", out[n - 1].0);
        }
    }

    fn landing_low(height: f32, frames: usize) -> Vec<(f32, f32)> {
        let mut target = vec![(-14.0, height); frames];
        target.extend(vec![(-14.0, 0.0); 40]);
        target
    }

    #[test]
    fn a_fast_fall_keeps_the_heights_before_it_then_falls_at_its_speed() {
        let zelda = kit();
        let top = ZELDA_FULL_HOP.windows(2).position(|w| w[1] < w[0]).unwrap() + 1;
        assert_eq!(fast_fall_from(&ZELDA_FULL_HOP), top as u32 + FF_AFTER_TOP);
        let d = fast_fall_from(&ZELDA_FULL_HOP);
        let mut out = Vec::new();
        with_fast_fall(&zelda, &ZELDA_FULL_HOP, d, &mut out);
        assert_eq!(&out[..d as usize - 1], &ZELDA_FULL_HOP[..d as usize - 1]);
        for n in d as usize..out.len() {
            assert!((out[n - 2] - out[n - 1] - zelda.dive_speed).abs() < 1e-4, "frame {n}");
        }
        assert!(out.len() < ZELDA_FULL_HOP.len(), "it lands sooner");
        assert!(*out.last().unwrap() >= 0.0 && out.last().unwrap() - zelda.dive_speed < 0.0);
        // None planned: the hop as it is.
        with_fast_fall(&Kit { dive_speed: 0.0, ..zelda }, &ZELDA_FULL_HOP, d, &mut out);
        assert_eq!(&out[..], &ZELDA_FULL_HOP[..]);
    }

    #[test]
    fn a_fast_fall_reaches_low_targets_a_hop_comes_down_too_late_for() {
        // Low targets landing soon, at a range of distances: a full hop comes down too late for some a fast fall still hits.
        let mut found = 0;
        for height in [1.0, 2.0, 4.0, 6.0, 9.0, 12.0] {
            for frames in (14..70).step_by(2) {
                for ahead in [5.0, 10.0, 15.0, 20.0, 25.0, 30.0, 35.0, 40.0] {
                    let mut target: Vec<(f32, f32)> = vec![(-ahead, height); frames];
                    target.extend(vec![(-ahead, 0.0); 40]);
                    let t = at(&target, Some(frames));
                    let without = plan(&Kit { dive_speed: 0.0, ..kit() }, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &t, 1).unwrap();
                    let with = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &t, 1).unwrap();
                    if without.miss.is_some() && with.miss.is_none() {
                        assert!(with.plan.fast_fall_on > 0, "{with:?}");
                        found += 1;
                    }
                    // Nothing a plain jump reached is lost.
                    if without.miss.is_none() {
                        assert!(with.miss.is_none(), "{height} {frames} {ahead}: {with:?} against {without:?}");
                    }
                }
            }
        }
        assert!(found > 0);
    }

    #[test]
    fn an_aerial_that_lifts_the_partner_is_planned_from_where_it_lifts_it_to() {
        // Full hops only: a double jump would reach it anyway.
        let zelda = Kit { allow: Jumps::Full, dive_speed: 0.0, ..kit() };
        assert_eq!(aerial_rise(&zelda, 5), 0.0);
        let rise = [2.0, 2.0, 12.0];
        let lifted = Kit { aerial_rise: &rise, ..zelda };
        assert_eq!((aerial_rise(&lifted, 1), aerial_rise(&lifted, 2), aerial_rise(&lifted, 3), aerial_rise(&lifted, 9)), (2.0, 2.0, 12.0, 12.0));
        // Hovering this high over a full hop's top, it's out of reach unless the aerial lifts the partner.
        let top = ZELDA_FULL_HOP.iter().cloned().fold(0.0, f32::max);
        let high = vec![(-14.0, top + 16.0); 80];
        let without = plan(&zelda, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&high, None), 1).unwrap();
        let with = plan(&lifted, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&high, None), 1).unwrap();
        assert!(without.miss.is_some(), "{without:?}");
        assert!(with.miss.is_none(), "{with:?}");
    }

    #[test]
    fn an_aerial_its_root_moves_is_planned_from_where_the_root_takes_the_partner() {
        // Snake's back air: 1.21, 2.40, 3.70 higher on the frames after it shows, nothing on its first (box kit capture, exact).
        let up = [1.209, 2.4003, 3.6983, 6.1];
        let along = [0.0, -2.25, -4.0];
        let m = Move { root_up: &up, root_along: &along, ..kit().attack };
        assert_eq!((m.root_at(0), m.root_at(1), m.root_at(3), m.root_at(9)), ((0.0, 0.0), (0.0, 1.209), (-4.0, 3.6983), (-4.0, 6.1)));
        assert!((m.root_reach() - (16.0f32 + 6.1 * 6.1).sqrt()).abs() < 1e-4);
        assert_eq!(kit().attack.root_reach(), 0.0);
        // Hovering above a full hop's top: out of reach unless the aerial lifts the partner, as with `aerial_rise`.
        let zelda = Kit { allow: Jumps::Full, dive_speed: 0.0, ..kit() };
        let up = [6.0, 12.0];
        let lifted = Kit { attack: Move { root_up: &up, ..zelda.attack }, ..zelda };
        let top = ZELDA_FULL_HOP.iter().cloned().fold(0.0, f32::max);
        let high = vec![(-14.0, top + 16.0); 80];
        let without = plan(&zelda, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&high, None), 1).unwrap();
        let with = plan(&lifted, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&high, None), 1).unwrap();
        assert!(without.miss.is_some(), "{without:?}");
        assert!(with.miss.is_none(), "{with:?}");
    }

    #[test]
    fn a_double_jump_its_animation_moves_follows_it_then_falls() {
        // Ness's forward one starts 1.88, 2.14, 2.44 above where it showed (box, djcap, 2026-11-17); the back one is another list.
        let up = [1.8825, 2.1386, 2.4428, 2.0];
        let back = [0.5, 1.0];
        let anim = DoubleAnim { up: [&up, &back], ..NO_DOUBLE_ANIM };
        let k = Kit { double_anim: anim, ..kit() };
        let mut heights = Vec::new();
        with_double(&k, &ZELDA_FULL_HOP, 23, false, &mut heights);
        let shown = ZELDA_FULL_HOP[22];
        assert_eq!(&heights[..23], &ZELDA_FULL_HOP[..23], "it moves as its jump did up to the frame it shows");
        for (i, h) in up.iter().enumerate() {
            assert!((heights[23 + i] - (shown + h)).abs() < 1e-4, "frame {}: {} against {}", 24 + i, heights[23 + i], shown + h);
        }
        // After the list, it falls from the last frame's speed (-0.4428), gravity more each frame.
        let next = shown + 2.0 + fall_step(2.0 - 2.4428, k.air_gravity, k.fall_cap);
        assert!((heights[27] - next).abs() < 1e-4, "{} against {next}", heights[27]);
        with_double(&k, &ZELDA_FULL_HOP, 23, true, &mut heights);
        assert!((heights[23] - (shown + 0.5)).abs() < 1e-4 && (heights[24] - (shown + 1.0)).abs() < 1e-4);
        // Kazuya's lifts him on the frame it shows by his jump's rise for it (his AIR_TRANS jump leaving to AIR).
        let rise = [0.0, 1.0, 3.0];
        let kazuya = Kit { aerial_rise: &rise, double_anim: DoubleAnim { lift: true, ..anim }, ..kit() };
        with_double(&kazuya, &ZELDA_FULL_HOP, 23, false, &mut heights);
        assert!((heights[22] - (shown + 3.0)).abs() < 1e-4 && (heights[23] - (shown + 3.0 + up[0])).abs() < 1e-4);
        // A double jump of params only is as before.
        let mut plain = Vec::new();
        with_double(&kit(), &ZELDA_FULL_HOP, 23, true, &mut plain);
        with_double(&kit(), &ZELDA_FULL_HOP, 23, false, &mut heights);
        assert_eq!(plain, heights);
    }

    #[test]
    fn after_a_double_jump_an_aerial_rises_by_its_root_not_the_jump() {
        // Captain Falcon: his jump lifts an aerial 3.1; after his forward double jump (no root) nothing does, and after his back
        // one by its root on the motion frame the aerial shows on (1.075 ten frames in: box, djcap, 2026-11-17).
        let jump = [0.0, 2.33, 3.1];
        let root_back = [0.0, 1.6, 2.35, 1.075];
        let anim = DoubleAnim { root: [&[], &root_back], ..NO_DOUBLE_ANIM };
        let falcon = Kit { aerial_rise: &jump, double_anim: anim, ..kit() };
        assert_eq!(aerial_rise(&falcon, 12), 3.1);
        let forward = Kit { double_shown: 18, ..falcon };
        assert_eq!((aerial_rise(&forward, 19), aerial_rise(&forward, 28)), (0.0, 0.0));
        let back = Kit { double_shown: 18, double_back: true, ..falcon };
        assert_eq!((aerial_rise(&back, 19), aerial_rise(&back, 20), aerial_rise(&back, 21), aerial_rise(&back, 40)), (1.6, 2.35, 1.075, 1.075));
        assert_eq!(rises(&back), &root_back[..]);
        assert_eq!(rises(&forward), &[] as &[f32]);
        assert_eq!(rises(&falcon), &jump[..]);
    }

    #[test]
    fn kazuyas_aerial_in_his_double_jump_rises_from_its_own_speed() {
        // Box, djcap: an aerial on airborne frame 24 of a double jump showing on 14 rose 2.0245, 1.9165, 1.8085 on the frames
        // after, his gravity 0.108 a frame less, however far into the double jump it was pressed.
        assert!((rise_in(2.1325, 0.108, 1.7, 3) - (2.0245 + 1.9165 + 1.8085)).abs() < 1e-3);
        assert!((rise_in(0.0, 0.108, 1.7, 30) - (-(0.108 + 1.62) * 15.0 / 2.0 - 15.0 * 1.7)).abs() < 1e-2);
        let anim = DoubleAnim { air_vy: 2.1325, ..NO_DOUBLE_ANIM };
        let k = Kit { double_anim: anim, double_shown: 14, ..kit() };
        assert!(!air_vy_cuts(&k, 14) && air_vy_cuts(&k, 15) && air_vy_cuts(&k, 40));
        assert!(!air_vy_cuts(&Kit { double_shown: 0, ..k }, 20) && !air_vy_cuts(&Kit { double_anim: NO_DOUBLE_ANIM, ..k }, 20));
    }

    #[test]
    fn a_double_jump_its_animation_carries_along_moves_the_path() {
        // Ness's forward one carries him 0.6, 0.88, 1.16 along his facing on the frames after it shows, on top of his drift.
        let along = [0.6, 0.8846, 1.157];
        let k = Kit { double_anim: DoubleAnim { along: [&along, &[]], ..NO_DOUBLE_ANIM }, double_shown: 18, ..kit() };
        let mut path = vec![(10.0, 0.0); 6];
        add_double_along(&k, -1.0, 17, &mut path);
        let xs: Vec<f32> = path.iter().map(|p| (p.0 * 1e4).round() / 1e4).collect();
        assert_eq!(xs, vec![10.0, 10.0, 9.4, 9.1154, 8.843, 8.843]);
        // Planned again later in it, from where it is: only what's still to come.
        let mut later = vec![(0.0, 0.0); 3];
        add_double_along(&k, 1.0, 20, &mut later);
        assert!((later[0].0 - (0.8846 - 0.6)).abs() < 1e-4 && (later[1].0 - (1.157 - 0.6)).abs() < 1e-4 && later[2].0 == later[1].0);
        // The back one has none here.
        let mut back = vec![(0.0, 0.0); 3];
        add_double_along(&Kit { double_back: true, ..k }, 1.0, 17, &mut back);
        assert!(back.iter().all(|p| p.0 == 0.0));
    }

    #[test]
    fn it_short_hops_only_when_no_full_hop_reaches() {
        // Low and landing soon: a full hop rises past it, and comes down too late.
        let target = landing_low(2.0, 25);
        let full = plan(&Kit { allow: Jumps::Full, ..kit() }, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, Some(25)), 1).unwrap();
        assert!(full.miss.is_some(), "{full:?}");
        // (A short hop, its double jump and a fast fall after it may come sooner since 2026-11-21: still a short hop.)
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, Some(25)), 1).unwrap();
        assert!(p.miss.is_none() && p.plan.short && (p.plan.double_on == 0 || p.plan.fast_fall_on > 0), "{p:?}");
        // Within a full hop's reach, it full hops as before.
        let near = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&near, None), 1).unwrap();
        let full = plan(&Kit { allow: Jumps::Full, ..kit() }, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&near, None), 1).unwrap();
        // (Or, since 2026-11-21, a jump that fast falls onto it, where that ranks better: `rank`.)
        assert!(p.miss.is_none() && ((!p.plan.short && p.plan.double_on == 0) || p.plan.fast_fall_on > 0), "{p:?} full {full:?}");
        assert!(full.miss.is_none(), "{full:?}");
    }

    #[test]
    fn it_double_jumps_to_a_target_too_high_for_a_full_hop() {
        let high = vec![(-14.0, 45.0); 120];
        let full = plan(&Kit { allow: Jumps::Full, ..kit() }, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&high, None), 1).unwrap();
        assert!(matches!(full.miss, Some(Miss::OutOfReach(_))), "{full:?}");
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&high, None), 1).unwrap();
        // The short hop's double jump is tried first, and reaches.
        assert!(p.miss.is_none() && p.plan.double_on >= ZELDA_KIT.double_after_short, "{p:?}");
        assert!(p.plan.attack_on > p.plan.double_on, "{p:?}");
        assert_eq!(p.plan.jump_on, 1, "a double jump from the ground jumps straight away: {p:?}");
    }

    #[test]
    fn a_double_jump_against_the_stick_turns_its_speed_as_on_the_switch() {
        // Switch 2, runs h1 case 107: drifting forward at 1.092 facing left, the stick back at the double jump (on 23). That frame
        // moves 1.027 forward, then 0.965, 1.03 and 1.092 back; she keeps facing left. With the stick neutral (case 106): 1.086, then 0.
        let zelda = kit();
        let mut heights = Vec::new();
        with_double(&zelda, &ZELDA_FULL_HOP, 23, false, &mut heights);
        let dj = Kit { hop: &heights, ..zelda };
        let mut out = Vec::new();
        // Airborne 22 still forward (left), the stick back (right) from 23.
        let moved = |out: &Vec<(f32, f32)>| out.windows(2).map(|w| w[1].0 - w[0].0).take(5).collect::<Vec<f32>>();
        arc(&dj, 70.0, -1.092, 22, 0.0, -1, 1, 23, 23, &mut out);
        let got = moved(&out);
        for (got, logged) in got.iter().zip([-1.027, 0.965, 1.03, 1.092, 1.092]) {
            assert!((got - logged).abs() < 0.002, "back: {got} against {logged}");
        }
        arc(&dj, 70.0, -1.092, 22, 0.0, -1, 0, 23, 23, &mut out);
        let got = moved(&out);
        for (got, logged) in got.iter().zip([-1.086, 0.0, 0.0, 0.0, 0.0]) {
            assert!((got - logged).abs() < 0.002, "neutral: {got} against {logged}");
        }
    }

    #[test]
    fn a_forced_double_jump_reaches_a_low_target_from_a_short_hop() {
        // Low and soon: a full hop's double jump is already far above it, a short hop's isn't.
        let target = landing_low(8.0, 30);
        let p = plan(&Kit { allow: Jumps::Double, ..kit() }, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, Some(30)), 1).unwrap();
        assert!(p.miss.is_none() && p.plan.short && p.plan.double_on >= ZELDA_KIT.double_after_short, "{p:?}");
    }

    #[test]
    fn the_jump_row_forces_its_jump() {
        let near = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let short = plan(&Kit { allow: Jumps::Short, ..kit() }, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&near, None), 1).unwrap();
        assert!(short.plan.short && short.plan.double_on == 0, "{short:?}");
        let double = plan(&Kit { allow: Jumps::Double, ..kit() }, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&near, None), 1).unwrap();
        assert!(double.miss.is_none() && double.plan.double_on > 0, "{double:?}");
    }

    #[test]
    fn in_the_air_it_adds_a_double_jump_only_if_it_has_one() {
        let high = vec![(-14.0, 45.0); 120];
        let partner = |double_from| Partner::Airborne { x: 0.0, vx: 0.0, airborne: 6, base_y: 0.0, stick_now: 0, attacking_since: None, double_from, double_near: 0 };
        let p = plan(&kit(), partner(ZELDA_KIT.double_after_full), -1.0, &at(&high, None), 1).unwrap();
        assert!(p.miss.is_none() && p.plan.double_on >= 8, "{p:?}");
        let used = plan(&kit(), partner(0), -1.0, &at(&high, None), 1).unwrap();
        assert!(used.miss.is_some() && used.plan.double_on == 0, "{used:?}");
        // Once it's under way, the plan goes on from the double jump's own heights.
        let mut heights = Vec::new();
        with_double(&kit(), &ZELDA_FULL_HOP, p.plan.double_on, false, &mut heights);
        let dj = Kit { hop: &heights, cut_rise: &[], ..kit() };
        let after = Partner::Airborne { x: 0.0, vx: 0.0, airborne: p.plan.double_on + 1, base_y: 0.0, stick_now: 0, attacking_since: None, double_from: 0, double_near: 0 };
        let q = plan(&dj, after, -1.0, &at(&high, None), 1).unwrap();
        assert!(q.miss.is_none() && q.plan.double_on == 0, "{q:?}");
    }

    #[test]
    fn planning_again_keeps_to_the_double_jump_planned() {
        // The same high target, planned again a frame later with the double jump already planned: only frames near it are tried,
        // and one is found.
        let high = vec![(-14.0, 45.0); 120];
        let at_frame = |airborne, double_near| Partner::Airborne {
            x: 0.0, vx: 0.0, airborne, base_y: 0.0, stick_now: 0, attacking_since: None, double_from: 5, double_near,
        };
        let p = plan(&kit(), at_frame(6, 0), -1.0, &at(&high, None), 1).unwrap();
        let again = at_frame(7, p.plan.double_on);
        let q = plan(&kit(), again, -1.0, &at(&high[1..], None), 1).unwrap();
        assert!(q.miss.is_none() && q.plan.double_on.abs_diff(p.plan.double_on) <= DOUBLE_NEAR, "{p:?} then {q:?}");
    }

    #[test]
    fn a_target_far_above_is_out_of_reach() {
        let target = vec![(-14.0, 120.0); 120];
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, None), 1).unwrap();
        assert!(matches!(p.miss, Some(Miss::OutOfReach(_))), "{p:?}");
    }
    fn with(attack: Move<'static>) -> Kit<'static> {
        Kit { attack, ..kit() }
    }

    #[test]
    fn a_back_air_hits_a_target_behind_her_and_sends_it_further_back() {
        // Facing right, the target hangs 14 behind her at the height of airborne frame 13: the forward air's case, mirrored.
        let target = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let p = plan(&with(BAIR_LATE), Partner::Standing { x: 0.0, y: 0.0 }, 1.0, &at(&target, None), 1).unwrap();
        assert!(p.miss.is_none() && (6..=10).contains(&p.plan.hit_frame) && p.plan.margin > 0.0, "{p:?}");
    }

    #[test]
    fn a_back_air_facing_the_target_does_not_return_it() {
        let target = vec![(14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let still = Kit { drift: Drift { accel: 0.0, max: 0.0, brake: 0.0 }, ..with(BAIR_LATE) };
        let p = plan(&still, Partner::Standing { x: 0.0, y: 0.0 }, 1.0, &at(&target, None), 1).unwrap();
        assert!(p.miss.is_some(), "{p:?}");
    }

    #[test]
    fn the_sweet_spot_is_planned_on_its_one_frame() {
        // Targets hanging in front at a few heights and distances: every sweet spot plan hits on frame 6, and its margin isn't held
        // down by the late boxes around it, which can't take the hit from it.
        let mut planned = 0;
        for n in [10usize, 13, 16, 20] {
            for ahead in [10.0f32, 12.0, 14.0, 16.0] {
                let target = vec![(-ahead, ZELDA_FULL_HOP[n - 1] + 2.0); 80];
                for attack in [FAIR_SWEET, FAIR_LATE] {
                    let lr = -1.0;
                    let Some(p) = plan(&with(attack), Partner::Standing { x: 0.0, y: 0.0 }, lr, &at(&target, None), 1) else { continue };
                    if p.miss.is_none() && attack.wanted_from > 0.0 {
                        planned += 1;
                        assert_eq!(p.plan.hit_frame, 6, "{p:?}");
                        assert!(p.plan.margin > 0.0, "{p:?}");
                    }
                }
            }
        }
        assert!(planned > 0);
    }

    #[test]
    fn the_late_hit_still_keeps_clear_of_the_sweet_spot() {
        // The sweet spot has the lowest id: a late hit planned on frame 6 has to keep it clear.
        let target = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, None), 1).unwrap();
        assert!(p.miss.is_none() && p.plan.hit_frame >= 6, "{p:?}");
        let b0 = ZELDA_FAIR.iter().find(|b| b.id == 0).unwrap();
        assert!(!FAIR_LATE.wants(b0) && FAIR_SWEET.wants(b0));
        assert!(ZELDA_FAIR.iter().filter(|b| b.id != 0).all(|b| FAIR_LATE.wants(b) && !FAIR_SWEET.wants(b)));
    }

    /// One big box around her on frames 6 and 7, sending the given way: a stand-in for the neutral air's last hit or the up air.
    const AROUND: [Hitbox; 2] = [
        Hitbox { frame: 6, id: 0, forward: 0.0, up: 8.0, radius: 7.0, damage: 5.0, kbg: 130.0, bkb: 35.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
        Hitbox { frame: 7, id: 0, forward: 0.0, up: 8.0, radius: 7.0, damage: 5.0, kbg: 130.0, bkb: 35.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
    ];

    fn around(sends: Sends) -> Kit<'static> {
        let attack = Move { boxes: &AROUND, wanted_from: 0.0, wanted_below: f32::MAX, sends, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
        Kit { drift: Drift { accel: 0.0, max: 0.0, brake: 0.0 }, ..with(attack) }
    }

    #[test]
    fn a_hit_sending_away_from_her_returns_only_from_your_side() {
        // The target hangs 6 to her left at the height of airborne frame 13; she can't drift. With you further left, sending it
        // away from her sends it to you, whichever way she faces; with you to her right, it would go the wrong way.
        let target = vec![(-6.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        for lr in [1.0, -1.0] {
            let left = Target { you_x: -100.0, ..at(&target, None) };
            let p = plan(&around(Sends::Away), Partner::Standing { x: 0.0, y: 0.0 }, lr, &left, 1).unwrap();
            assert!(p.miss.is_none() && p.plan.margin > 0.0, "{p:?}");
            let right = Target { you_x: 100.0, ..at(&target, None) };
            let p = plan(&around(Sends::Away), Partner::Standing { x: 0.0, y: 0.0 }, lr, &right, 1).unwrap();
            assert!(p.miss.is_some(), "{p:?}");
        }
    }

    #[test]
    fn a_hit_sending_up_or_down_has_no_side() {
        let target = vec![(-6.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        for sends in [Sends::Up, Sends::Down] {
            for you_x in [-100.0, 100.0] {
                let t = Target { you_x, ..at(&target, None) };
                let p = plan(&around(sends), Partner::Standing { x: 0.0, y: 0.0 }, 1.0, &t, 1).unwrap();
                assert!(p.miss.is_none(), "{sends:?} {you_x} {p:?}");
            }
        }
    }

    #[test]
    fn an_earlier_unwanted_box_spoils_the_hit() {
        // A multi-hit's box, three frames before the last hit, wide enough to meet the target wherever the last hit could: no plan.
        const BOXES: [Hitbox; 2] = [
            Hitbox { frame: 6, id: 1, forward: 0.0, up: 8.0, radius: 30.0, damage: 2.5, kbg: 10.0, bkb: 30.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
            Hitbox { frame: 9, id: 0, forward: 0.0, up: 8.0, radius: 7.0, damage: 5.0, kbg: 130.0, bkb: 35.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
        ];
        let attack = Move { boxes: &BOXES, wanted_from: 4.0, wanted_below: 10.0, sends: Sends::Away, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
        let still = Kit { drift: Drift { accel: 0.0, max: 0.0, brake: 0.0 }, ..with(attack) };
        let target = vec![(-6.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let t = Target { you_x: -100.0, ..at(&target, None) };
        let p = plan(&still, Partner::Standing { x: 0.0, y: 0.0 }, 1.0, &t, 1).unwrap();
        assert!(p.miss.is_some(), "{p:?}");
    }

    /// The multi-hit of `an_earlier_unwanted_box_spoils_the_hit` as a hold (`Move::holds`), its last hit on attack frame `last`:
    /// planned against a target hanging 6 behind her, you further that way, with `stun` frames of hitstun left on every frame.
    fn held_plan(last: u32, stun: f32) -> Planned {
        let boxes: &'static [Hitbox] = Box::leak(Box::new([
            // 4 behind her, your way: an autolink hold pulls the target there, and the last hit sends it on your side.
            Hitbox { frame: 6, id: 1, forward: -4.0, up: 8.0, radius: 30.0, damage: 2.5, kbg: 10.0, bkb: 30.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
            Hitbox { frame: last, id: 0, forward: 0.0, up: 8.0, radius: 7.0, damage: 5.0, kbg: 130.0, bkb: 35.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
        ]));
        const HOLDS: [Hold; 1] = [Hold { frame: 6, id: 1, fkb: 0.0, angle: 367, lr: Lr::Position }];
        let attack = Move { boxes, wanted_from: 4.0, wanted_below: 10.0, sends: Sends::Away, root_up: &[], root_along: &[], holds: &HOLDS, chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
        let still = Kit { drift: Drift { accel: 0.0, max: 0.0, brake: 0.0 }, allow: Jumps::Full, ..with(attack) };
        let target: &'static [(f32, f32)] = Box::leak(vec![(-6.0, ZELDA_FULL_HOP[12] - 6.0); 80].into_boxed_slice());
        let stun: &'static [f32] = Box::leak(vec![stun; 80].into_boxed_slice());
        let t = Target { you_x: -100.0, stun: if stun[0] > 0.0 { stun } else { &[] }, ..at(target, None) };
        plan(&still, Partner::Standing { x: 0.0, y: 0.0 }, 1.0, &t, 1).unwrap()
    }

    #[test]
    fn a_hold_that_meets_the_target_first_carries_it_to_the_last_hit() {
        // Its hitstun (13.3 frames at 40%) holds a target with none left until the last hit, three frames on.
        let b = Hitbox { frame: 6, id: 1, forward: 0.0, up: 8.0, radius: 30.0, damage: 2.5, kbg: 10.0, bkb: 30.0, to: (0.0, 0.0), depth: (0.0, 0.0) };
        assert!((hold_stun(&b, &Hold { frame: 6, id: 1, fkb: 0.0, angle: 367, lr: Lr::Position }, 40.0, 98.0) - 13.26).abs() < 0.01);
        let p = held_plan(9, 0.0);
        assert!(p.miss.is_none() && p.plan.hit_frame == 9 && p.plan.margin > 0.0, "{p:?}");
    }

    #[test]
    fn a_hold_too_weak_to_change_the_launch_lets_the_target_fly_on_to_the_last_hit() {
        // 20 frames left: the hold's 13.3 doesn't change its launch, and the last hit's 34.9 does.
        let p = held_plan(9, 20.0);
        assert!(p.miss.is_none() && p.plan.hit_frame == 9, "{p:?}");
        // A plan through a hold all the same: under a plan that keeps clear of it.
        assert!(p.plan.margin <= HELD_MARGIN, "{p:?}");
        // 13.5 left: too near the hold's own to say which.
        assert!(matches!(held_plan(9, 13.5).miss, Some(Miss::WrongHitbox)));
    }

    /// `held_plan`'s move with its hold `hold_forward` ahead of her at radius `hold_radius`, as a "Full" hit (`Move::through`) or
    /// not, against a target hanging 6 behind her with no hitstun left.
    fn through_plan(hold_forward: f32, hold_radius: f32, through: bool) -> Planned {
        let boxes: &'static [Hitbox] = Box::leak(Box::new([
            Hitbox { frame: 6, id: 1, forward: hold_forward, up: 8.0, radius: hold_radius, damage: 2.5, kbg: 10.0, bkb: 30.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
            Hitbox { frame: 9, id: 0, forward: 0.0, up: 8.0, radius: 7.0, damage: 5.0, kbg: 130.0, bkb: 35.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
        ]));
        const HOLDS: [Hold; 1] = [Hold { frame: 6, id: 1, fkb: 0.0, angle: 367, lr: Lr::Position }];
        let attack = Move { boxes, wanted_from: 4.0, wanted_below: 10.0, sends: Sends::Away, root_up: &[], root_along: &[], holds: &HOLDS, chosen: &[], through, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
        let still = Kit { drift: Drift { accel: 0.0, max: 0.0, brake: 0.0 }, allow: Jumps::Full, ..with(attack) };
        let target: &'static [(f32, f32)] = Box::leak(vec![(-6.0, ZELDA_FULL_HOP[12] - 6.0); 80].into_boxed_slice());
        let t = Target { you_x: -100.0, ..at(target, None) };
        plan(&still, Partner::Standing { x: 0.0, y: 0.0 }, 1.0, &t, 1).unwrap()
    }

    #[test]
    fn chosen_early_hit_requires_later_window_to_clear() {
        let first = Hitbox { frame: 1, id: 0, forward: 0.0, up: 0.0, radius: 2.0,
            damage: 4.0, kbg: 25.0, bkb: 50.0, to: (0.0, 0.0), depth: (0.0, 0.0) };
        let h = Hold { frame: 1, id: 0, fkb: 0.0, angle: 74, lr: Lr::Forward };
        let run = |later_x: f32, clear: bool| {
            let bs = [first, Hitbox { frame: 2, ..first }, Hitbox { frame: 7, forward: later_x, radius: 20.0, damage: 6.0, ..first }];
            let hs = [h];
            let attack = Move { boxes: &bs, wanted_from: 0.0, wanted_below: 5.0, sends: Sends::Up,
                root_up: &[], root_along: &[], holds: &hs, chosen: &[], through: false, then_clear: clear, phys: None, flips: [&[], &[]], depth_flips: false };
            let kit = Kit { attack, ..kit() };
            let path = [(0.0, 0.0); 40];
            let t = at(&path, None);
            let boxes = Boxes::new(&kit);
            attack_at(&kit, &boxes, 1.0, 0, 0, 1, &t, &[], &[], |_| (0.0, 0.0)).hit.unwrap().3
        };
        assert!(run(0.0, false) == Hit::Good);
        assert!(run(0.0, true) == Hit::WrongHitbox);
        assert!(run(100.0, true) == Hit::Good);
    }

    #[test]
    fn hold_incoming_recovers_logged_launch_and_capped_gravity() {
        // fnB/13 PT samples at hit 1 and the next three predicted frames.
        let path = [(67.72692, 19.170532), (69.60941, 19.03819), (71.45251, 18.873463), (73.2562, 18.676346)];
        let target = Target { gravity: 0.098, ..at(&path, None) };
        let (speed, fall, cap) = hold_incoming(&target, 0).unwrap();
        assert!((speed.0 - 1.9219).abs() < 0.002 && (speed.1 - 1.5800).abs() < 0.002);
        assert!((fall - 1.68).abs() < 0.002 && (cap - 1.68).abs() < 0.002);
        assert!(hold_incoming(&target, 1).is_none());
        let ambiguous = [(0.0, 0.0); 4];
        assert!(hold_incoming(&at(&ambiguous, None), 0).is_none());
    }

    #[test]
    fn falcon_launch_composes_by_speed_even_when_given_exceeds_stun_left() {
        // fnB rep 13: the frame preceding contact, decayed once. Old stun was 24.323,
        // below given 26.94, but the game retains it and turns the launch.
        let before = (1.9613f32, 1.6124f32);
        let v = before.0.hypot(before.1);
        let now = (before.0 * (v - 0.051) / v, before.1 * (v - 0.051) / v);
        let kb = ((121.97 / 10.0 + 121.97 * 4.0 * 1.015 / 20.0) * 1.4 + 18.0) * 0.25 + 50.0;
        let a = 74f32.to_radians();
        let out = hold_composed(now, (-kb * 0.03 * a.cos(), kb * 0.03 * a.sin()), kb * 0.4).unwrap();
        assert!((out.0 - 1.0482).abs() < 0.0002 && (out.1 - 2.2565).abs() < 0.0002);
        assert!(hold_composed((1.3, 1.3), (-0.4844, 1.6895), 23.4359).is_none());
    }

    #[test]
    fn a_full_hit_lands_only_through_its_first_hit() {
        // The first hit far out of reach: the last hit alone meets the target. Fine for the move, not for its "Full" hit.
        assert!(through_plan(40.0, 3.0, false).miss.is_none());
        assert!(matches!(through_plan(40.0, 3.0, true).miss, Some(Miss::WrongHitbox)), "{:?}", through_plan(40.0, 3.0, true));
        // The first hit over the target: planned through it, as a "Full" hit as well.
        let p = through_plan(-4.0, 30.0, true);
        assert!(p.miss.is_none() && p.plan.hit_frame == 9, "{p:?}");
    }

    #[test]
    fn a_held_target_gets_away_if_the_last_hit_comes_after_its_hitstun() {
        // The hold's 13.3 frames are over by attack frame 20.
        assert!(held_plan(19, 0.0).miss.is_none());
        assert!(held_plan(21, 0.0).miss.is_some());
    }

    #[test]
    fn a_hold_launches_the_target_at_its_knockbacks_speed_and_an_autolink_carries_it() {
        // Fixed knockback 30 at 48 degrees: knockback 40.63, so 1.219 a frame.
        let b = Hitbox { frame: 4, id: 0, forward: 0.0, up: 0.0, radius: 3.0, damage: 0.7, kbg: 100.0, bkb: 0.0, to: (0.0, 0.0), depth: (0.0, 0.0) };
        let h = Hold { frame: 4, id: 0, fkb: 30.0, angle: 48, lr: Lr::Forward };
        let (vx, vy) = hold_launch(&b, &h, 1.0, -1.0, 50.0, 98.0).unwrap();
        assert!((vx - 1.2189 * 48f32.to_radians().cos()).abs() < 1e-3 && (vy - 1.2189 * 48f32.to_radians().sin()).abs() < 1e-3, "{vx} {vy}");
        // Facing left it goes left; by position, to the target's side.
        assert!(hold_launch(&b, &h, -1.0, 1.0, 50.0, 98.0).unwrap().0 < 0.0);
        assert!(hold_launch(&b, &Hold { lr: Lr::Position, ..h }, 1.0, -1.0, 50.0, 98.0).unwrap().0 < 0.0);
        assert!(hold_launch(&b, &Hold { angle: 367, ..h }, 1.0, 1.0, 50.0, 98.0).is_none());
    }

    #[test]
    fn a_hold_that_launches_the_target_away_drops_it_before_the_last_hit() {
        // A hold over the last hit's box, six frames before it. As an autolink it carries the target into the last hit. Sending it
        // straight away from her at fixed knockback 100 (2.7 a frame) takes it 15 units across first, out of the box's reach (7 and
        // the hurtbox's 4): with no air drift she can't follow.
        let plan_with = |angle: u32, fkb: f32| {
            let boxes: &'static [Hitbox] = Box::leak(Box::new([
                Hitbox { frame: 6, id: 1, forward: 0.0, up: 8.0, radius: 7.0, damage: 1.0, kbg: 100.0, bkb: 0.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
                Hitbox { frame: 12, id: 0, forward: 0.0, up: 8.0, radius: 7.0, damage: 5.0, kbg: 130.0, bkb: 35.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
            ]));
            let holds: &'static [Hold] = Box::leak(Box::new([Hold { frame: 6, id: 1, fkb, angle, lr: Lr::Position }]));
            let attack = Move { boxes, wanted_from: 4.0, wanted_below: 10.0, sends: Sends::Up, root_up: &[], root_along: &[], holds, chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
            let still = Kit { drift: Drift { accel: 0.0, max: 0.0, brake: 0.0 }, allow: Jumps::Full, ..with(attack) };
            let target = vec![(-4.0, ZELDA_FULL_HOP[12] - 6.0); 80];
            plan(&still, Partner::Standing { x: 0.0, y: 0.0 }, 1.0, &at(&target, None), 1).unwrap()
        };
        let carried = plan_with(367, 30.0);
        assert!(carried.miss.is_none() && carried.plan.hit_frame == 12 && carried.plan.margin <= HELD_MARGIN, "{carried:?}");
        let pushed = plan_with(0, 100.0);
        assert!(pushed.miss.is_some(), "{carried:?} {pushed:?}");
    }

    #[test]
    fn an_autolink_hold_pulls_the_target_into_its_box() {
        // A wide autolink hold 10 ahead of her meets the target 6 behind her; the last hit, small, is at the hold's middle,
        // 16 from where the target was caught: it lands only if the hold pulls the target in.
        let boxes: &'static [Hitbox] = Box::leak(Box::new([
            Hitbox { frame: 6, id: 1, forward: 10.0, up: 8.0, radius: 30.0, damage: 1.0, kbg: 100.0, bkb: 0.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
            Hitbox { frame: 9, id: 0, forward: 10.0, up: 8.0, radius: 3.0, damage: 5.0, kbg: 130.0, bkb: 35.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
        ]));
        const HOLDS: [Hold; 1] = [Hold { frame: 6, id: 1, fkb: 30.0, angle: 367, lr: Lr::Forward }];
        let attack = Move { boxes, wanted_from: 4.0, wanted_below: 10.0, sends: Sends::Up, root_up: &[], root_along: &[], holds: &HOLDS, chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
        let still = Kit { drift: Drift { accel: 0.0, max: 0.0, brake: 0.0 }, allow: Jumps::Full, ..with(attack) };
        let target = vec![(-6.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let p = plan(&still, Partner::Standing { x: 0.0, y: 0.0 }, 1.0, &at(&target, None), 1).unwrap();
        assert!(p.miss.is_none() && p.plan.hit_frame == 9, "{p:?}");
    }

    #[test]
    fn plans_through_a_hold_keep_their_order_under_the_cap() {
        let ms = [0.05, 0.4, 1.2, 5.9, 50.0];
        let held: Vec<f32> = ms.iter().map(|&m| held_margin(m)).collect();
        assert!(held.windows(2).all(|w| w[0] < w[1]) && held.iter().all(|&h| h > 0.0 && h < HELD_MARGIN && h < THIN_MARGIN), "{held:?}");
        assert_eq!(held_margin(-0.5), -0.5);
    }

    #[test]
    fn a_fixed_knockback_hold_gives_the_same_hitstun_at_any_percent() {
        let b = Hitbox { frame: 4, id: 0, forward: 0.0, up: 0.0, radius: 3.0, damage: 0.7, kbg: 100.0, bkb: 0.0, to: (0.0, 0.0), depth: (0.0, 0.0) };
        let h = Hold { frame: 4, id: 0, fkb: 30.0, angle: 48, lr: Lr::Forward };
        assert_eq!(hold_stun(&b, &h, 0.0, 98.0), hold_stun(&b, &h, 150.0, 98.0));
        // (1 + 15) x 200 / 198 x 1.4 + 18 = 40.6 knockback.
        assert!((hold_stun(&b, &h, 0.0, 98.0) - 40.63 * 0.4).abs() < 0.01);
    }

    #[test]
    fn no_hit_is_planned_on_its_last_airborne_frame() {
        // A box 10 below her, against a target that only a full hop's last airborne frame (1.18 up) brings it to. A unit higher,
        // the frame before (2.53 up) reaches too, and that's planned. (A double jump falls to other heights.)
        const BELOW: [Hitbox; 2] = [
            Hitbox { frame: 6, id: 0, forward: 0.0, up: -10.0, radius: 1.0, damage: 5.0, kbg: 130.0, bkb: 35.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
            Hitbox { frame: 7, id: 0, forward: 0.0, up: -10.0, radius: 1.0, damage: 5.0, kbg: 130.0, bkb: 35.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
        ];
        let attack = Move { boxes: &BELOW, wanted_from: 0.0, wanted_below: f32::MAX, sends: Sends::Down, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
        let still = Kit { drift: Drift { accel: 0.0, max: 0.0, brake: 0.0 }, allow: Jumps::Full, ..with(attack) };
        let low = vec![(0.0, -22.5); 120];
        let p = plan(&still, Partner::Standing { x: 0.0, y: 0.0 }, 1.0, &at(&low, None), 1).unwrap();
        assert!(p.miss.is_some(), "{p:?}");
        let higher = vec![(0.0, -21.4); 120];
        let p = plan(&still, Partner::Standing { x: 0.0, y: 0.0 }, 1.0, &at(&higher, None), 1).unwrap();
        assert!(p.miss.is_none(), "{p:?}");
    }

    /// Mario's kit as his params and files have it (fighter_param.prc, cast_ground_move.py), for the ground path's tests.
    fn mario_ground() -> Kit<'static> {
        Kit {
            dash_speed: 1.936,
            run_speed: 1.76,
            run_accel: 0.1538,
            ground_brake: 0.102,
            dash_brake: 0.102,
            dash_run: 10,
            turn_dash_run: 12,
            dash_len: 29,
            turn_dash_len: 31,
            turn_len: 15,
            lead_dashes: true,
            run_accel_stick: 0.0,
            ..kit()
        }
    }

    /// Speeds and states from the dash's first frame (t = 2), as the captures log them.
    fn from_dash(path: &[GroundFrame]) -> (Vec<f32>, Vec<Ground>) {
        (path[2..].iter().map(|f| f.speed).collect(), path[2..].iter().map(|f| f.state).collect())
    }

    fn close(got: &[f32], want: &[f32]) {
        for (k, (g, w)) in got.iter().zip(want).enumerate() {
            assert!((g - w).abs() < 6e-4, "frame {}: {g} against {w}
{got:?}", k + 1);
        }
    }

    /// Runs of equal states, as `gm_check.py` prints them: (dashes, runs, brakes, stopped).
    fn counts(states: &[Ground]) -> (usize, usize, usize, usize) {
        let dash = states.iter().filter(|s| matches!(s, Ground::Dash { .. })).count();
        let run = states.iter().filter(|s| matches!(s, Ground::Run)).count();
        let brake = states.iter().filter(|s| matches!(s, Ground::RunBrake(_))).count();
        let stopped = states.iter().filter(|s| matches!(s, Ground::Stopped)).count();
        (dash, run, brake, stopped)
    }

    #[test]
    fn the_ground_path_moves_as_marios_captured_dashes() {
        // Recomp ground capture, mod 8002a946 (2026-11-18): items gm_dash_3, gm_dash_9 and gm_dash_20, each speed from the dash's
        // first frame, 36 frames.
        let dash_3 = [1.936, 1.936, 1.936, 1.936, 1.936, 1.936, 1.834, 1.732, 1.63, 1.528, 1.426, 1.324, 1.222, 1.12, 1.018, 0.916,
                      0.814, 0.712, 0.61, 0.508, 0.406, 0.304, 0.202, 0.1, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0];
        let dash_9 = [1.936, 1.936, 1.936, 1.936, 1.936, 1.936, 1.834, 1.76, 1.76, 1.658, 1.556, 1.454, 1.352, 1.25, 1.148, 1.046,
                      0.944, 0.842, 0.74, 0.638, 0.536, 0.434, 0.332, 0.23, 0.128, 0.026, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0];
        let dash_20 = [1.936, 1.936, 1.936, 1.936, 1.936, 1.936, 1.834, 1.76, 1.76, 1.76, 1.76, 1.7604, 1.76, 1.76, 1.76, 1.76,
                       1.76, 1.76, 1.76, 1.76, 1.658, 1.556, 1.454, 1.352, 1.25, 1.148, 1.046, 0.944, 0.842, 0.74, 0.638, 0.536,
                       0.434, 0.332, 0.23, 0.128];
        let kit = mario_ground();
        for (hold, want, (dash, run)) in [(3, &dash_3, (29, 0)), (9, &dash_9, (29, 0)), (20, &dash_20, (10, 10))] {
            let path = ground_path(&kit, 0.0, 1.0, false, hold, 38);
            let (speeds, states) = from_dash(&path);
            close(&speeds, want);
            let (d, r, _, _) = counts(&states);
            assert_eq!((d, r), (dash, run), "hold {hold}: {states:?}");
        }
        // A run let go brakes from its next frame; a dash let go stands after its 29 frames.
        let path = ground_path(&kit, 0.0, 1.0, false, 20, 60);
        assert_eq!(path[22].state, Ground::RunBrake(1));
        let path = ground_path(&kit, 0.0, 1.0, false, 3, 40);
        assert_eq!(path[31].state, Ground::Stopped);
        assert_eq!(path[30].state, Ground::Dash { n: 29, let_go: true });
    }

    #[test]
    fn the_ground_path_moves_as_zeldas_captured_dash_back_and_dash() {
        // The same capture, Zelda: gm_run_back_40 (a dash back held 40 frames: still for 2 frames, then her dash; 17 frames of it,
        // then the run) and gm_dash_9.
        let back = [0.0, 0.0, 1.958, 1.958, 1.958, 1.958, 1.958, 1.958, 1.842, 1.726, 1.61, 1.494, 1.43, 1.43, 1.43, 1.43, 1.43,
                    1.43, 1.43, 1.43];
        let dash_9 = [1.958, 1.958, 1.958, 1.958, 1.958, 1.958, 1.842, 1.726, 1.61, 1.494, 1.378, 1.262, 1.146, 1.03, 0.914, 0.798,
                      0.682, 0.566, 0.45, 0.334, 0.218, 0.102, 0.0, 0.0];
        let path = ground_path(&kit(), 0.0, -1.0, true, 40, 40);
        let (speeds, states) = from_dash(&path);
        close(&speeds, &back);
        assert_eq!(counts(&states).0, 17);
        assert_eq!(states[17], Ground::Run);
        let (speeds, states) = from_dash(&ground_path(&kit(), 0.0, 1.0, false, 9, 40));
        close(&speeds, &dash_9);
        // A let-go dash of hers lasts 37 frames.
        assert!(states.iter().take(37).all(|s| matches!(s, Ground::Dash { .. })), "{states:?}");
        // It moves her along `way`: the dash back's distance is the sum of its speeds, the other way.
        let path = ground_path(&kit(), 10.0, -1.0, true, 40, 40);
        let moved: f32 = path.iter().skip(5).map(|f| f.speed).sum();
        assert!((path.last().unwrap().x - (10.0 - moved)).abs() < 1e-3, "{:?}", path.last());
    }

    #[test]
    fn sonics_let_go_dash_brakes_twice_as_hard_from_its_frame_15() {
        // The capture's gm_dash_3: 0.138 a frame (his ground_brake) through dash frame 14, then 0.276.
        let want = [2.31, 2.31, 2.31, 2.31, 2.31, 2.31, 2.172, 2.034, 1.896, 1.758, 1.62, 1.482, 1.344, 1.206, 0.93, 0.654, 0.378,
                    0.102, 0.0, 0.0];
        let sonic = Kit {
            dash_speed: 2.31,
            run_speed: 3.85,
            run_accel: 0.209,
            ground_brake: 0.138,
            dash_brake: 0.276,
            dash_brake_from: 15,
            dash_run: 10,
            dash_len: 37,
            ..kit()
        };
        close(&from_dash(&ground_path(&sonic, 0.0, 1.0, false, 3, 22)).0, &want);
    }

    #[test]
    fn a_run_follows_its_captured_start_and_sonics_climbs() {
        // Luigi's gm_dash_20 (ground capture, 2026-11-18): his dash, then the run at 2.068 and 1.6256 a frame.
        let luigi = Kit {
            dash_speed: 1.815,
            run_speed: 1.65,
            run_accel: 0.1305,
            ground_brake: 0.096,
            dash_brake: 0.096,
            dash_run: 10,
            run_start: &[2.068, 1.6256],
            ..kit()
        };
        let want = [1.815, 1.815, 1.815, 1.815, 1.815, 1.815, 1.719, 1.65, 1.65, 1.65, 2.068, 1.6256, 1.6256, 1.6256, 1.6256, 1.6256,
                    1.6256, 1.6256, 1.6256, 1.6256];
        let (speeds, _) = from_dash(&ground_path(&luigi, 0.0, 1.0, false, 20, 24));
        close(&speeds, &want);
        // His brake then loses 0.096 a frame, from 1.627 in the capture (1.531, 1.435): 0.0014 more than the run's 1.6256.
        assert!((speeds[20] - 1.531).abs() < 2e-3 && (speeds[20] - speeds[21] - 0.096).abs() < 1e-4, "{speeds:?}");
        // Sonic's gm_run_back_40: his dash stops at 3.0, his run bumps, then closes 0.0217 of the way to 3.85 a frame.
        let sonic = Kit {
            dash_speed: 2.31,
            run_speed: 3.85,
            run_accel: 0.209,
            ground_brake: 0.138,
            dash_run: 10,
            turn_dash_run: 12,
            run_start: &[3.0185, 3.0365, 3.065, 3.0606, 3.0884],
            run_lerp: 0.0217,
            walk: &[],
            ..kit()
        };
        let path = ground_path(&sonic, 0.0, 1.0, true, 40, 37);
        let run: Vec<f32> = path.iter().filter(|f| f.state == Ground::Run).map(|f| f.speed).collect();
        let want = [3.0185, 3.0365, 3.065, 3.0606, 3.0884, 3.1049, 3.1211, 3.1369, 3.1524, 3.1675, 3.1824, 3.1969, 3.211, 3.2249,
                    3.2385, 3.2518, 3.2648, 3.2775, 3.2899, 3.3021];
        close(&run, &want);
        let dash: Vec<f32> = path.iter().filter(|f| matches!(f.state, Ground::Dash { .. })).map(|f| f.speed).collect();
        assert_eq!(dash.last(), Some(&3.0), "{dash:?}");
    }

    #[test]
    fn a_run_faster_than_its_dash_brakes_from_the_dash_speed() {
        // Captain Falcon's gm_dash_20 (ground capture, 2026-11-18): the run at 2.552; the brake's first frame moves 2.447 and logs
        // 1.98, then it moves 1.875, 1.77 and 1.665.
        let falcon = Kit {
            dash_speed: 1.98,
            run_speed: 2.552,
            run_accel: 0.176,
            ground_brake: 0.105,
            dash_brake: 0.105,
            dash_run: 15,
            ..kit()
        };
        let path = ground_path(&falcon, 0.0, 1.0, false, 20, 26);
        let brake = path.iter().position(|f| f.state == Ground::RunBrake(1)).unwrap();
        let moved: Vec<f32> = (brake..brake + 4).map(|i| path[i].x - path[i - 1].x).collect();
        close(&moved, &[2.447, 1.875, 1.77, 1.665]);
        assert!((path[brake].speed - 1.98).abs() < 1e-4);
    }

    #[test]
    fn ground_attacks_come_out_of_each_state_as_in_the_captures() {
        // A tilt input in a held dash is a dash attack; let go, a tilt from its frame 14.
        assert!(!ground_starts(Ground::Dash { n: 20, let_go: false }).tilt);
        assert!(!ground_starts(Ground::Dash { n: 13, let_go: true }).tilt);
        assert!(ground_starts(Ground::Dash { n: 14, let_go: true }).tilt);
        // The forward smash only early in the dash; the up smash and the dash attack any time.
        assert!(ground_starts(Ground::Dash { n: 2, let_go: false }).forward_smash);
        assert!(!ground_starts(Ground::Dash { n: 6, let_go: false }).forward_smash);
        assert!(ground_starts(Ground::Dash { n: 8, let_go: false }).up_smash);
        // From a run, the dash attack and the up smash; braking, the tilt.
        let run = ground_starts(Ground::Run);
        assert!(run.dash_attack && run.up_smash && !run.tilt && !run.forward_smash);
        assert!(ground_starts(Ground::RunBrake(3)).tilt);
        assert!(ground_starts(Ground::Wait).jab && !ground_starts(Ground::Wait).dash_attack);
    }
}
