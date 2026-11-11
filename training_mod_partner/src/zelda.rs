//! Zelda's measured kit for the return: her full hop, her forward and back airs' hitboxes and her air drift. All of it is from
//! 13.0.5 hardware (SSBU Reversing Agent docs/PARTNER_CAPTURE.md and docs/PARTNER_MOVE.md); the mod reads her drift from her
//! fighter params instead.

use crate::plan::{Drift, Hitbox, Kit, Move};

/// Jump squat frames before a jump leaves the ground.
pub const ZELDA_JUMP_SQUAT: u32 = 3;

/// Her air drift at full stick: speed builds 0.065 a frame up to 1.092. With the stick let go it falls by 0.006 a frame (her
/// `air_brake_x`; Switch, jumps from a walk).
pub const ZELDA_DRIFT: Drift = Drift { accel: 0.065, max: 1.092, brake: 0.006 };

/// Zelda's full hop: height above where she left the ground on each airborne frame (1 to 56), measured on 13.0.5.
pub const ZELDA_FULL_HOP: [f32; 56] = [
    6.0678, 10.9825, 14.7440, 17.3525, 18.7369, 20.0503, 21.2926, 22.4640,
    23.5644, 24.5938, 25.5521, 26.4395, 27.2559, 28.0013, 28.6756, 29.2790,
    29.8114, 30.2728, 30.6631, 30.9825, 31.2309, 31.4083, 31.5146, 31.5500,
    31.5144, 31.4078, 31.2301, 30.9815, 30.6619, 30.2713, 29.8096, 29.2770,
    28.6734, 27.9988, 27.2531, 26.4365, 25.5489, 24.5903, 23.5606, 22.4600,
    21.2884, 20.0458, 18.7321, 17.3821, 16.0321, 14.6821, 13.3321, 11.9821,
    10.6321, 9.2821, 7.9321, 6.5821, 5.2321, 3.8821, 2.5321, 1.1821,
];

/// Zelda's short hop the same way (1 to 41): the jump button pressed for one frame. Unlike the full hop it's free fall from the
/// first frame: 1.4356 up, then 0.071 less each frame. Switch, 13.0.5 (`.lab/partner/starts/runs/c1`, case 30, 3 repeats alike).
pub const ZELDA_SHORT_HOP: [f32; 41] = [
    1.4356, 2.8002, 4.0937, 5.3163, 6.4679, 7.5485, 8.5581, 9.4967,
    10.3642, 11.1608, 11.8864, 12.5410, 13.1246, 13.6371, 14.0787, 14.4493,
    14.7489, 14.9775, 15.1350, 15.2216, 15.2372, 15.1818, 15.0554, 14.8580,
    14.5895, 14.2501, 13.8397, 13.3583, 12.8059, 12.1824, 11.4880, 10.7226,
    9.8862, 8.9788, 8.0004, 6.9509, 5.8305, 4.6391, 3.3767, 2.0433,
    0.6933,
];

/// Zelda's forward air on 13.0.5: each hitbox by attack frame (the attack's first frame is 1), with its offset from her
/// position (forward, up), radius, damage, and knockback growth and base. Id 0 is the 20% sweet spot, on frame 6 only.
pub const ZELDA_FAIR: [Hitbox; 16] = [
    Hitbox { frame: 6, id: 0, forward: 11.252, up: 4.268, radius: 2.20, damage: 20.0, kbg: 95.0, bkb: 24.0 },
    Hitbox { frame: 6, id: 1, forward: 5.599, up: 3.992, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 6, id: 2, forward: 1.257, up: 3.570, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 6, id: 3, forward: 11.741, up: 4.326, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0 },
    Hitbox { frame: 7, id: 1, forward: 5.646, up: 4.213, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 7, id: 2, forward: 1.324, up: 3.642, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 7, id: 3, forward: 11.776, up: 4.716, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0 },
    Hitbox { frame: 8, id: 1, forward: 5.502, up: 4.250, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 8, id: 2, forward: 1.194, up: 3.691, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 8, id: 3, forward: 11.638, up: 4.708, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0 },
    Hitbox { frame: 9, id: 1, forward: 5.525, up: 4.175, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 9, id: 2, forward: 1.215, up: 3.733, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 9, id: 3, forward: 11.679, up: 4.441, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0 },
    Hitbox { frame: 10, id: 1, forward: 5.575, up: 4.098, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 10, id: 2, forward: 1.253, up: 3.776, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 10, id: 3, forward: 11.735, up: 4.196, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0 },
];

/// Zelda's back air on 13.0.5, the same way: frames from the attack's first (its motion's frame 5 is attack frame 6), offsets
/// with + toward where she faces, so its boxes are behind her. Id 0 is the 20% sweet spot, on frame 6 only. Switch 1, 2026-11-11:
/// 62 of 62 reps alike (SSBU Reversing Agent docs/PARTNER_MOVE.md).
pub const ZELDA_BAIR: [Hitbox; 16] = [
    Hitbox { frame: 6, id: 0, forward: -10.767, up: 4.268, radius: 2.20, damage: 20.0, kbg: 96.0, bkb: 30.0 },
    Hitbox { frame: 6, id: 1, forward: -4.523, up: 4.989, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 6, id: 2, forward: -0.282, up: 4.706, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 6, id: 3, forward: -10.544, up: 4.442, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0 },
    Hitbox { frame: 7, id: 1, forward: -4.616, up: 4.920, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 7, id: 2, forward: -0.430, up: 4.720, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 7, id: 3, forward: -10.642, up: 4.583, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0 },
    Hitbox { frame: 8, id: 1, forward: -4.646, up: 4.860, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 8, id: 2, forward: -0.555, up: 4.733, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 8, id: 3, forward: -10.640, up: 4.697, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0 },
    Hitbox { frame: 9, id: 1, forward: -4.670, up: 4.844, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 9, id: 2, forward: -0.640, up: 4.745, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 9, id: 3, forward: -10.639, up: 4.779, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0 },
    Hitbox { frame: 10, id: 1, forward: -4.678, up: 4.855, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 10, id: 2, forward: -0.669, up: 4.756, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0 },
    Hitbox { frame: 10, id: 3, forward: -10.638, up: 4.834, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0 },
];

/// A sweet spot does this much or more; the late hits do less.
pub const SWEET_DAMAGE: f32 = 10.0;

/// The forward air's late hit: the 4% boxes, on frames 7 to 10, and on 6 where the sweet spot doesn't meet the target. It sends the
/// way she faces.
pub const FAIR_LATE: Move<'static> = Move { boxes: &ZELDA_FAIR, wanted_from: 0.0, wanted_below: SWEET_DAMAGE, sends: 1.0 };
/// The forward air's 20% sweet spot, frame 6 only.
pub const FAIR_SWEET: Move<'static> = Move { boxes: &ZELDA_FAIR, wanted_from: SWEET_DAMAGE, wanted_below: f32::MAX, sends: 1.0 };
/// The back air's late hit. It sends behind her.
pub const BAIR_LATE: Move<'static> = Move { boxes: &ZELDA_BAIR, wanted_from: 0.0, wanted_below: SWEET_DAMAGE, sends: -1.0 };
/// The back air's sweet spot.
pub const BAIR_SWEET: Move<'static> = Move { boxes: &ZELDA_BAIR, wanted_from: SWEET_DAMAGE, wanted_below: f32::MAX, sends: -1.0 };

/// Her forward air from a full hop, for the return. An attack showing on airborne frame 2 or 3 cuts the hop's rise short; from
/// 4 on it doesn't (Switch, 13.0.5: heights to within 0.02). One on frame 1 wasn't measured, so it isn't planned.
///
/// The short hop and the double jump (Switch, 13.0.5: `runs/c1` cases 30 to 35 on Switch 1, `runs/h1` cases 93 to 110 on Switch 2,
/// each three times alike):
/// - a forward air leaves a short hop's heights as they are from its first airborne frame on, and a double jump's from the frame
///   after the double jump shows;
/// - the double jump rises 2.0811 on the frame after it shows, losing her `air_accel_y`, 0.071, each frame, within 0.0013 to
///   landing. It shows two frames after its press, from airborne frame 5 of a full hop and 2 of a short hop;
/// - on the frame it shows her speed across is set to 0.9 along the stick (her `jump_aerial_speed_x_mul`), 0 with it neutral and
///   0.9 the other way with it back, without turning her round; drift goes on from the next;
/// - a short hop from a walk leaves with the full hop's speed.
pub const ZELDA_KIT: Kit<'static> = Kit {
    jump_squat: ZELDA_JUMP_SQUAT,
    hop: &ZELDA_FULL_HOP,
    short_hop: &ZELDA_SHORT_HOP,
    double_rise: 2.0811,
    air_gravity: 0.071,
    double_speed: 0.9,
    double_after_full: 5,
    double_after_short: 2,
    allow: crate::plan::Jumps::Auto,
    attack: FAIR_LATE,
    drift: ZELDA_DRIFT,
    cut_rise: &[(2, 1.68), (3, 1.51)],
    gravity: 0.0725,
    fall_cap: 1.35,
    first_attack: 2,
    short_first_attack: 1,
    ground_brake: 0.116,
    jump_keeps: 0.7,
    turn_brake: 0.088,
    dash_speed: 1.958,
    dash_holds: 5,
    run_speed: 1.43,
    turn_dash_lag: 2,
};
