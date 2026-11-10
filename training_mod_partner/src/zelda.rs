//! Zelda's measured kit for the return: her full hop, her forward air's hitboxes and her air drift. All of it is from 13.0.5
//! hardware (SSBU Reversing Agent docs/PARTNER_CAPTURE.md); the mod reads her drift from her fighter params instead.

use crate::plan::{Drift, Hitbox, Kit};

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

/// Her forward air from a full hop, for the return. An attack showing on airborne frame 2 or 3 cuts the hop's rise short; from
/// 4 on it doesn't (Switch, 13.0.5: heights to within 0.02). One on frame 1 wasn't measured, so it isn't planned.
pub const ZELDA_KIT: Kit<'static> = Kit {
    jump_squat: ZELDA_JUMP_SQUAT,
    hop: &ZELDA_FULL_HOP,
    boxes: &ZELDA_FAIR,
    drift: ZELDA_DRIFT,
    wanted_below: 10.0,
    cut_rise: &[(2, 1.68), (3, 1.51)],
    gravity: 0.0725,
    fall_cap: 1.35,
    first_attack: 2,
    ground_brake: 0.116,
    jump_keeps: 0.7,
    turn_brake: 0.088,
    dash_speed: 1.958,
    dash_holds: 5,
    run_speed: 1.43,
    turn_dash_lag: 2,
};
