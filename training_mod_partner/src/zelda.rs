//! Zelda's measured kit for the return: her full hop, her aerials' hitboxes and her air drift. All of it is from 13.0.5 hardware
//! (SSBU Reversing Agent docs/PARTNER_CAPTURE.md, docs/PARTNER_MOVE.md and docs/PARTNER_AIRS.md); the mod reads her drift from her
//! fighter params instead.

use crate::kit::Aerial;
use crate::knockback::Lr;
use crate::plan::{Drift, Hitbox, Hold, Jostle, Kit, Move, Sends, NO_DOUBLE_ANIM};
use crate::zelda_jostle_data::*;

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
    Hitbox { frame: 6, id: 0, forward: 11.252, up: 4.268, radius: 2.20, damage: 20.0, kbg: 95.0, bkb: 24.0, to: (0.0, 0.0), depth: (0.97, -0.97) },
    Hitbox { frame: 6, id: 1, forward: 5.599, up: 3.992, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (0.545, 0.545) },
    Hitbox { frame: 6, id: 2, forward: 1.257, up: 3.570, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.236, -0.236) },
    Hitbox { frame: 6, id: 3, forward: 11.741, up: 4.326, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0, to: (0.0, 0.0), depth: (0.072, 0.072) },
    Hitbox { frame: 7, id: 1, forward: 5.646, up: 4.213, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (0.56, 0.56) },
    Hitbox { frame: 7, id: 2, forward: 1.324, up: 3.642, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.228, -0.228) },
    Hitbox { frame: 7, id: 3, forward: 11.776, up: 4.716, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0, to: (0.0, 0.0), depth: (0.124, 0.124) },
    Hitbox { frame: 8, id: 1, forward: 5.502, up: 4.250, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (0.594, 0.594) },
    Hitbox { frame: 8, id: 2, forward: 1.194, up: 3.691, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.196, -0.196) },
    Hitbox { frame: 8, id: 3, forward: 11.638, up: 4.708, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0, to: (0.0, 0.0), depth: (0.198, 0.198) },
    Hitbox { frame: 9, id: 1, forward: 5.525, up: 4.175, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (0.571, 0.571) },
    Hitbox { frame: 9, id: 2, forward: 1.215, up: 3.733, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.176, -0.176) },
    Hitbox { frame: 9, id: 3, forward: 11.679, up: 4.441, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0, to: (0.0, 0.0), depth: (0.311, 0.311) },
    Hitbox { frame: 10, id: 1, forward: 5.575, up: 4.098, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (0.719, 0.719) },
    Hitbox { frame: 10, id: 2, forward: 1.253, up: 3.776, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.202, -0.202) },
    Hitbox { frame: 10, id: 3, forward: 11.735, up: 4.196, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0, to: (0.0, 0.0), depth: (0.426, 0.426) },
];

/// Zelda's back air on 13.0.5, the same way: frames from the attack's first (its motion's frame 5 is attack frame 6), offsets
/// with + toward where she faces, so its boxes are behind her. Id 0 is the 20% sweet spot, on frame 6 only. Switch 1, 2026-11-11:
/// 62 of 62 reps alike (SSBU Reversing Agent docs/PARTNER_MOVE.md).
pub const ZELDA_BAIR: [Hitbox; 16] = [
    Hitbox { frame: 6, id: 0, forward: -10.767, up: 4.268, radius: 2.20, damage: 20.0, kbg: 96.0, bkb: 30.0, to: (0.0, 0.0), depth: (0.97, -0.97) },
    Hitbox { frame: 6, id: 1, forward: -4.523, up: 4.989, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.005, -0.005) },
    Hitbox { frame: 6, id: 2, forward: -0.282, up: 4.706, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.376, -0.376) },
    Hitbox { frame: 6, id: 3, forward: -10.544, up: 4.442, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.446, -0.446) },
    Hitbox { frame: 7, id: 1, forward: -4.616, up: 4.920, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (0.445, 0.445) },
    Hitbox { frame: 7, id: 2, forward: -0.430, up: 4.720, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.422, -0.422) },
    Hitbox { frame: 7, id: 3, forward: -10.642, up: 4.583, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.452, -0.452) },
    Hitbox { frame: 8, id: 1, forward: -4.646, up: 4.860, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (0.807, 0.807) },
    Hitbox { frame: 8, id: 2, forward: -0.555, up: 4.733, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.451, -0.451) },
    Hitbox { frame: 8, id: 3, forward: -10.640, up: 4.697, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.459, -0.459) },
    Hitbox { frame: 9, id: 1, forward: -4.670, up: 4.844, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (0.967, 0.967) },
    Hitbox { frame: 9, id: 2, forward: -0.640, up: 4.745, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.477, -0.477) },
    Hitbox { frame: 9, id: 3, forward: -10.639, up: 4.779, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.465, -0.465) },
    Hitbox { frame: 10, id: 1, forward: -4.678, up: 4.855, radius: 4.00, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (1.009, 1.009) },
    Hitbox { frame: 10, id: 2, forward: -0.669, up: 4.756, radius: 4.50, damage: 4.0, kbg: 80.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.496, -0.496) },
    Hitbox { frame: 10, id: 3, forward: -10.638, up: 4.834, radius: 5.00, damage: 4.0, kbg: 96.0, bkb: 5.0, to: (0.0, 0.0), depth: (-0.467, -0.467) },
];

/// A sweet spot does this much or more; the late hits do less.
pub const SWEET_DAMAGE: f32 = 10.0;

/// The forward air's late hit: the 4% boxes, on frames 7 to 10, and on 6 where the sweet spot doesn't meet the target. It sends the
/// way she faces.
pub const FAIR_LATE: Move<'static> = Move { boxes: &ZELDA_FAIR, wanted_from: 0.0, wanted_below: SWEET_DAMAGE, sends: Sends::Ahead, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
/// The forward air's 20% sweet spot, frame 6 only.
pub const FAIR_SWEET: Move<'static> = Move { boxes: &ZELDA_FAIR, wanted_from: SWEET_DAMAGE, wanted_below: f32::MAX, sends: Sends::Ahead, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
/// The back air's late hit. It sends behind her.
pub const BAIR_LATE: Move<'static> = Move { boxes: &ZELDA_BAIR, wanted_from: 0.0, wanted_below: SWEET_DAMAGE, sends: Sends::Behind, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
/// The back air's sweet spot.
pub const BAIR_SWEET: Move<'static> = Move { boxes: &ZELDA_BAIR, wanted_from: SWEET_DAMAGE, wanted_below: f32::MAX, sends: Sends::Behind, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };

/// Zelda's neutral air on 13.0.5, the boxes that can hit a target in the air: four multi-hits (frames 6-7, 10-11, 14-15, 18-19;
/// 2.5% in front, 1.5% behind, low knockback that holds the target in), then the last hit (frames 22-23, 5%, 361, ids 0 to 3),
/// which sends away from her on whichever side the target is (`ATTACK_LR_CHECK_POS` in the game's script). The multi-hits' boxes
/// for a target in the air are thin capsules; their ground-only boxes (ids 0 and 3) can't hit a launched target and are left out.
/// Switch 1, 2026-11-11: 41 of 41 reps alike (SSBU Reversing Agent docs/PARTNER_AIRS.md).
pub const ZELDA_NAIR: [Hitbox; 40] = [
    Hitbox { frame: 6, id: 1, forward: 4.850, up: 6.305, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 30.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 6, id: 2, forward: 4.850, up: 12.610, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 15.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 6, id: 4, forward: -2.910, up: 9.215, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 30.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 6, id: 5, forward: -2.910, up: 15.520, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 15.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 7, id: 1, forward: 4.850, up: 6.305, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 30.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 7, id: 2, forward: 4.850, up: 12.610, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 15.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 7, id: 4, forward: -2.910, up: 9.215, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 30.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 7, id: 5, forward: -2.910, up: 15.520, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 15.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 10, id: 1, forward: 4.850, up: 6.305, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 30.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 10, id: 2, forward: 4.850, up: 12.610, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 15.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 10, id: 4, forward: -2.910, up: 9.215, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 30.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 10, id: 5, forward: -2.910, up: 15.520, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 15.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 11, id: 1, forward: 4.850, up: 6.305, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 30.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 11, id: 2, forward: 4.850, up: 12.610, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 15.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 11, id: 4, forward: -2.910, up: 9.215, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 30.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 11, id: 5, forward: -2.910, up: 15.520, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 15.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 14, id: 1, forward: 4.850, up: 6.305, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 30.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 14, id: 2, forward: 4.850, up: 12.610, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 15.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 14, id: 4, forward: -2.910, up: 9.215, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 30.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 14, id: 5, forward: -2.910, up: 15.520, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 15.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 15, id: 1, forward: 4.850, up: 6.305, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 30.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 15, id: 2, forward: 4.850, up: 12.610, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 15.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 15, id: 4, forward: -2.910, up: 9.215, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 30.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 15, id: 5, forward: -2.910, up: 15.520, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 15.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 18, id: 1, forward: 4.850, up: 6.305, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 30.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 18, id: 2, forward: 4.850, up: 12.610, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 15.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 18, id: 4, forward: -2.910, up: 9.215, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 30.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 18, id: 5, forward: -2.910, up: 15.520, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 15.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 19, id: 1, forward: 4.850, up: 6.305, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 30.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 19, id: 2, forward: 4.850, up: 12.610, radius: 1.50, damage: 2.5, kbg: 10.0, bkb: 15.0, to: (4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 19, id: 4, forward: -2.910, up: 9.215, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 30.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 19, id: 5, forward: -2.910, up: 15.520, radius: 1.50, damage: 1.5, kbg: 10.0, bkb: 15.0, to: (-4.850, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 22, id: 0, forward: -6.790, up: 13.095, radius: 5.00, damage: 5.0, kbg: 130.0, bkb: 35.0, to: (0.000, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 22, id: 1, forward: 8.245, up: 8.730, radius: 5.00, damage: 5.0, kbg: 130.0, bkb: 35.0, to: (0.000, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 22, id: 2, forward: 0.000, up: 6.790, radius: 6.00, damage: 5.0, kbg: 110.0, bkb: 35.0, to: (0.000, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 22, id: 3, forward: 1.764, up: 13.777, radius: 6.00, damage: 5.0, kbg: 110.0, bkb: 35.0, to: (0.000, 0.000), depth: (0.624, 0.624) },
    Hitbox { frame: 23, id: 0, forward: -6.790, up: 13.095, radius: 5.00, damage: 5.0, kbg: 130.0, bkb: 35.0, to: (0.000, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 23, id: 1, forward: 8.245, up: 8.730, radius: 5.00, damage: 5.0, kbg: 130.0, bkb: 35.0, to: (0.000, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 23, id: 2, forward: 0.000, up: 6.790, radius: 6.00, damage: 5.0, kbg: 110.0, bkb: 35.0, to: (0.000, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 23, id: 3, forward: 1.883, up: 13.712, radius: 6.00, damage: 5.0, kbg: 110.0, bkb: 35.0, to: (0.000, 0.000), depth: (0.69, 0.69) },
];

/// Zelda's up air: one box above her head, 17% on frames 14 to 16, then 12% to 19, angle 90. Switch 1: 41 of 41 reps alike.
pub const ZELDA_UAIR: [Hitbox; 6] = [
    Hitbox { frame: 14, id: 0, forward: 0.485, up: 25.705, radius: 9.00, damage: 17.0, kbg: 73.0, bkb: 55.0, to: (0.000, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 15, id: 0, forward: 0.485, up: 25.705, radius: 9.00, damage: 17.0, kbg: 73.0, bkb: 55.0, to: (0.000, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 16, id: 0, forward: 0.485, up: 25.705, radius: 9.00, damage: 17.0, kbg: 73.0, bkb: 55.0, to: (0.000, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 17, id: 0, forward: 0.485, up: 25.705, radius: 9.00, damage: 12.0, kbg: 70.0, bkb: 55.0, to: (0.000, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 18, id: 0, forward: 0.485, up: 25.705, radius: 9.00, damage: 12.0, kbg: 70.0, bkb: 55.0, to: (0.000, 0.000), depth: (0.0, 0.0) },
    Hitbox { frame: 19, id: 0, forward: 0.485, up: 25.705, radius: 9.00, damage: 12.0, kbg: 70.0, bkb: 55.0, to: (0.000, 0.000), depth: (0.0, 0.0) },
];

/// Zelda's down air: the meteor on frame 14 only (16%, angle 270, ids 0 and 1 at her foot), then the late hit on 15 to 24 (5% at
/// her knee, 4% at her foot, angle 275). Switch 1: 40 of 40 reps alike.
pub const ZELDA_DAIR: [Hitbox; 22] = [
    Hitbox { frame: 14, id: 0, forward: 0.332, up: -2.755, radius: 4.20, damage: 16.0, kbg: 65.0, bkb: 30.0, to: (0.000, 0.000), depth: (1.078, 1.078) },
    Hitbox { frame: 14, id: 1, forward: 0.207, up: 0.189, radius: 4.00, damage: 16.0, kbg: 65.0, bkb: 30.0, to: (0.000, 0.000), depth: (0.932, 0.932) },
    Hitbox { frame: 15, id: 0, forward: 0.070, up: 2.731, radius: 5.00, damage: 5.0, kbg: 90.0, bkb: 5.0, to: (0.000, 0.000), depth: (1.083, 1.083) },
    Hitbox { frame: 15, id: 1, forward: -0.116, up: -1.708, radius: 5.00, damage: 4.0, kbg: 70.0, bkb: 0.0, to: (0.000, 0.000), depth: (0.667, 0.667) },
    Hitbox { frame: 16, id: 0, forward: 0.097, up: 2.945, radius: 5.00, damage: 5.0, kbg: 90.0, bkb: 5.0, to: (0.000, 0.000), depth: (0.968, 0.968) },
    Hitbox { frame: 16, id: 1, forward: -0.099, up: -1.490, radius: 5.00, damage: 4.0, kbg: 70.0, bkb: 0.0, to: (0.000, 0.000), depth: (0.522, 0.522) },
    Hitbox { frame: 17, id: 0, forward: 0.172, up: 3.231, radius: 5.00, damage: 5.0, kbg: 90.0, bkb: 5.0, to: (0.000, 0.000), depth: (0.886, 0.886) },
    Hitbox { frame: 17, id: 1, forward: -0.034, up: -1.197, radius: 5.00, damage: 4.0, kbg: 70.0, bkb: 0.0, to: (0.000, 0.000), depth: (0.377, 0.377) },
    Hitbox { frame: 18, id: 0, forward: 0.239, up: 3.429, radius: 5.00, damage: 5.0, kbg: 90.0, bkb: 5.0, to: (0.000, 0.000), depth: (0.858, 0.858) },
    Hitbox { frame: 18, id: 1, forward: -0.015, up: -0.979, radius: 5.00, damage: 4.0, kbg: 70.0, bkb: 0.0, to: (0.000, 0.000), depth: (0.21, 0.21) },
    Hitbox { frame: 19, id: 0, forward: 0.186, up: 3.595, radius: 5.00, damage: 5.0, kbg: 90.0, bkb: 5.0, to: (0.000, 0.000), depth: (0.787, 0.787) },
    Hitbox { frame: 19, id: 1, forward: -0.074, up: -0.806, radius: 5.00, damage: 4.0, kbg: 70.0, bkb: 0.0, to: (0.000, 0.000), depth: (0.102, 0.102) },
    Hitbox { frame: 20, id: 0, forward: 0.072, up: 3.728, radius: 5.00, damage: 5.0, kbg: 90.0, bkb: 5.0, to: (0.000, 0.000), depth: (0.694, 0.694) },
    Hitbox { frame: 20, id: 1, forward: -0.141, up: -0.688, radius: 5.00, damage: 4.0, kbg: 70.0, bkb: 0.0, to: (0.000, 0.000), depth: (0.088, 0.088) },
    Hitbox { frame: 21, id: 0, forward: -0.133, up: 3.825, radius: 5.00, damage: 5.0, kbg: 90.0, bkb: 5.0, to: (0.000, 0.000), depth: (0.506, 0.506) },
    Hitbox { frame: 21, id: 1, forward: -0.173, up: -0.614, radius: 5.00, damage: 4.0, kbg: 70.0, bkb: 0.0, to: (0.000, 0.000), depth: (0.05, 0.05) },
    Hitbox { frame: 22, id: 0, forward: -0.335, up: 3.897, radius: 5.00, damage: 5.0, kbg: 90.0, bkb: 5.0, to: (0.000, 0.000), depth: (0.292, 0.292) },
    Hitbox { frame: 22, id: 1, forward: -0.201, up: -0.553, radius: 5.00, damage: 4.0, kbg: 70.0, bkb: 0.0, to: (0.000, 0.000), depth: (-0.004, -0.004) },
    Hitbox { frame: 23, id: 0, forward: -0.159, up: 3.939, radius: 5.00, damage: 5.0, kbg: 90.0, bkb: 5.0, to: (0.000, 0.000), depth: (0.3, 0.3) },
    Hitbox { frame: 23, id: 1, forward: -0.215, up: -0.508, radius: 5.00, damage: 4.0, kbg: 70.0, bkb: 0.0, to: (0.000, 0.000), depth: (-0.063, -0.063) },
    Hitbox { frame: 24, id: 0, forward: -0.313, up: 3.982, radius: 5.00, damage: 5.0, kbg: 90.0, bkb: 5.0, to: (0.000, 0.000), depth: (0.096, 0.096) },
    Hitbox { frame: 24, id: 1, forward: -0.232, up: -0.474, radius: 5.00, damage: 4.0, kbg: 70.0, bkb: 0.0, to: (0.000, 0.000), depth: (-0.123, -0.123) },
];

/// The neutral air's last hit does 5%, the multi-hits 2.5% and 1.5%; dealt, even from a short hop (0.85 times), they stay either side.
pub const NAIR_LAST_FROM: f32 = 4.0;

/// The neutral air's multi-hits, every box before the last hit: they hold the target in (knockback growth 10), so one meeting it
/// first catches it for the last hit, or leaves its launch alone (`plan::Move::holds`). Her kit file's holds (2026-11-19).
pub const NAIR_HOLDS: [Hold; 32] = [
    Hold { frame: 6, id: 1, fkb: 0.0, angle: 132, lr: Lr::Position },
    Hold { frame: 6, id: 2, fkb: 0.0, angle: 230, lr: Lr::Position },
    Hold { frame: 6, id: 4, fkb: 0.0, angle: 152, lr: Lr::Position },
    Hold { frame: 6, id: 5, fkb: 0.0, angle: 210, lr: Lr::Position },
    Hold { frame: 7, id: 1, fkb: 0.0, angle: 132, lr: Lr::Position },
    Hold { frame: 7, id: 2, fkb: 0.0, angle: 230, lr: Lr::Position },
    Hold { frame: 7, id: 4, fkb: 0.0, angle: 152, lr: Lr::Position },
    Hold { frame: 7, id: 5, fkb: 0.0, angle: 210, lr: Lr::Position },
    Hold { frame: 10, id: 1, fkb: 0.0, angle: 132, lr: Lr::Position },
    Hold { frame: 10, id: 2, fkb: 0.0, angle: 230, lr: Lr::Position },
    Hold { frame: 10, id: 4, fkb: 0.0, angle: 152, lr: Lr::Position },
    Hold { frame: 10, id: 5, fkb: 0.0, angle: 210, lr: Lr::Position },
    Hold { frame: 11, id: 1, fkb: 0.0, angle: 132, lr: Lr::Position },
    Hold { frame: 11, id: 2, fkb: 0.0, angle: 230, lr: Lr::Position },
    Hold { frame: 11, id: 4, fkb: 0.0, angle: 152, lr: Lr::Position },
    Hold { frame: 11, id: 5, fkb: 0.0, angle: 210, lr: Lr::Position },
    Hold { frame: 14, id: 1, fkb: 0.0, angle: 132, lr: Lr::Position },
    Hold { frame: 14, id: 2, fkb: 0.0, angle: 230, lr: Lr::Position },
    Hold { frame: 14, id: 4, fkb: 0.0, angle: 152, lr: Lr::Position },
    Hold { frame: 14, id: 5, fkb: 0.0, angle: 210, lr: Lr::Position },
    Hold { frame: 15, id: 1, fkb: 0.0, angle: 132, lr: Lr::Position },
    Hold { frame: 15, id: 2, fkb: 0.0, angle: 230, lr: Lr::Position },
    Hold { frame: 15, id: 4, fkb: 0.0, angle: 152, lr: Lr::Position },
    Hold { frame: 15, id: 5, fkb: 0.0, angle: 210, lr: Lr::Position },
    Hold { frame: 18, id: 1, fkb: 0.0, angle: 132, lr: Lr::Position },
    Hold { frame: 18, id: 2, fkb: 0.0, angle: 230, lr: Lr::Position },
    Hold { frame: 18, id: 4, fkb: 0.0, angle: 152, lr: Lr::Position },
    Hold { frame: 18, id: 5, fkb: 0.0, angle: 210, lr: Lr::Position },
    Hold { frame: 19, id: 1, fkb: 0.0, angle: 132, lr: Lr::Position },
    Hold { frame: 19, id: 2, fkb: 0.0, angle: 230, lr: Lr::Position },
    Hold { frame: 19, id: 4, fkb: 0.0, angle: 152, lr: Lr::Position },
    Hold { frame: 19, id: 5, fkb: 0.0, angle: 210, lr: Lr::Position },
];

/// The neutral air, its last hit wanted, its multi-hits holds. It sends away from her.
pub const NAIR: Move<'static> = Move { boxes: &ZELDA_NAIR, wanted_from: NAIR_LAST_FROM, wanted_below: SWEET_DAMAGE, sends: Sends::Away, root_up: &[], root_along: &[], holds: &NAIR_HOLDS, chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
/// The up air, either hit: it sends straight up.
pub const UAIR: Move<'static> = Move { boxes: &ZELDA_UAIR, wanted_from: 0.0, wanted_below: f32::MAX, sends: Sends::Up, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
/// The down air's late hit, frames 15 to 24: it sends down, a little away from her.
pub const DAIR_LATE: Move<'static> = Move { boxes: &ZELDA_DAIR, wanted_from: 0.0, wanted_below: SWEET_DAMAGE, sends: Sends::Down, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
/// The down air's meteor, frame 14 only.
pub const DAIR_METEOR: Move<'static> = Move { boxes: &ZELDA_DAIR, wanted_from: SWEET_DAMAGE, wanted_below: f32::MAX, sends: Sends::Down, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };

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
/// Her run's turn, for the slingshot (`plan::sling_takeoff`; Switch 1, 2026-11-14): the speed its first frame loses, its speed on the
/// second as her facing flips, and the fewest frames of run before the stick goes back for it to be a run's turn (in the capture she
/// was in the run from frame 17, and turned on 20).
pub const ZELDA_RUN_TURN_BRAKE: f32 = 0.1732;
pub const ZELDA_RUN_TURN_SPEED: f32 = 1.7847;
pub const ZELDA_SLING_MIN_RUN: u32 = 18;

/// The slingshot is off in the kit, as in one from her kit file: the mod turns it on with these and the room it has (`plan::Kit`).
/// Her jostle boxes (the push between fighters, `Jostle`) for a forward jump from the ground and her forward air: the mod sets the
/// attack's to the move's (`attack_jostle`), and the jump's to the motion she's in when it plans in the air.
pub const ZELDA_JOSTLE: Jostle<'static> = Jostle {
    jump: &ZELDA_JOSTLE_JUMP_F,
    fall: &ZELDA_JOSTLE_FALL,
    double: &ZELDA_JOSTLE_DOUBLE_F,
    attack: &ZELDA_JOSTLE_FAIR,
    jump_from: 0.0,
    speed_now: 0.0,
    way_now: 0.0,
    double_on: 0,
};

/// Her jostle box on each frame of an aerial.
pub fn attack_jostle(aerial: Aerial) -> &'static [[f32; 4]] {
    match aerial {
        Aerial::Nair => &ZELDA_JOSTLE_NAIR,
        Aerial::Fair => &ZELDA_JOSTLE_FAIR,
        Aerial::Bair => &ZELDA_JOSTLE_BAIR,
        Aerial::Uair => &ZELDA_JOSTLE_UAIR,
        Aerial::Dair => &ZELDA_JOSTLE_DAIR,
        // Her specials have their own planner (specials.rs): no jostle table for them as air moves (TAIGA-1-US-31).
        Aerial::SpN | Aerial::SpS | Aerial::SpHi | Aerial::SpLw => &[],
    }
}

/// Zelda's walk (`plan::Kit::walk`): her speed on each frame from the walk's second, the stick at 107 of 127 for 2 frames and then
/// full (the second ground capture, PC lane, 2026-11-20; SSBU Reversing Agent .lab/partner/hurtfiles/gm_walk.py).
pub const ZELDA_WALK: [f32; 23] = [0.2819, 0.3909, 0.481, 0.5556, 0.6174, 0.6685, 0.7108, 0.7458, 0.7748, 0.7988, 0.8186, 0.8351, 0.8487, 0.8599, 0.8729, 0.8733, 0.8833, 0.8886, 0.893, 0.8966, 0.8996, 0.9021, 0.9041];

pub const ZELDA_KIT: Kit<'static> = Kit {
    floors: &[],
    sling_room: 0.0,
    run_turn_brake: 0.0,
    run_turn_speed: 0.0,
    sling_min_run: 0,
    jump_squat: ZELDA_JUMP_SQUAT,
    hop: &ZELDA_FULL_HOP,
    short_hop: &ZELDA_SHORT_HOP,
    double_rise: 2.0811,
    air_gravity: 0.071,
    double_speed: 0.9,
    double_accel: 0.065,
    double_after_full: 5,
    double_after_short: 2,
    allow: crate::plan::Jumps::Auto,
    attack: FAIR_LATE,
    jostle: ZELDA_JOSTLE,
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
    // Her run_accel_add + run_accel_mul. Her run is slower than her dash, so a run never speeds up to it.
    run_accel: 0.1733,
    turn_dash_lag: 2,
    // Her Dash and TurnDash scripts enable DASH_TO_RUN on frames 16 and 18; her dash motion is 38 frames, her turn_dash 40, her turn
    // 12 (cast_ground_move.py).
    dash_run: 15,
    turn_dash_run: 17,
    dash_len: 37,
    turn_dash_len: 39,
    turn_len: 11,
    lead_dashes: true,
    run_accel_stick: 0.0,
    dash_brake: 0.116,
    dash_brake_from: 0,
    run_start: &[],
    run_hold: 0.0,
    run_lerp: 0.0,
    turn_run: &[],
    turn_run_f: &[],
    walk: &ZELDA_WALK,
    // Her fighter_param dive_speed_y: 1.6 times her fall speed.
    dive_speed: 2.16,
    fast_fall: crate::plan::FastFall::Auto,
    aerial_rise: &[],
    // Her double jump is her params' (no animation moves it, no AIR_TRANS).
    double_anim: NO_DOUBLE_ANIM,
    double_shown: 0,
    double_back: false,
    // Mirrored facing left, as the depth rule was measured on her (`Kit::depth_turns`).
    depth_turns: false,
    track: None,
};
