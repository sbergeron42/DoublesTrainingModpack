//! Pre-positioning (2026-11-21, the user: "a real player would have planned by recognizing the move that is starting up on what
//! heaviness character and what percent ... and preemptively positioning to give the best chances of connecting the desired
//! followup"): the launch your ground attack will give, worked out as it starts, before it connects. The mod then walks the
//! partner to where its chosen hit is surest (`returns.rs` `preposition`).
//!
//! The hit: the first attack frame on which a box of the move reaches the target standing where it is, the lowest id among the
//! boxes reaching it then (the game's priority). Its launch is `knockback::launch`, fresh (Training deals every hit fresh), with
//! the hitlag that follows it (`knockback::hitlag`).

use crate::kit::{BoxData, GroundBox, GroundMove};
use crate::knockback::{self, HitBox, HitState, LaunchStart, Target};

/// The target's body, for which box reaches it: a vertical capsule from `HURT_LOW` to `HURT_HIGH` above its position, `HURT_RADIUS`
/// around. Rough: which box connects only picks a sweet spot from a sour one; the flight is planned again once the hit lands.
pub const HURT_LOW: f32 = 3.0;
pub const HURT_HIGH: f32 = 12.0;
pub const HURT_RADIUS: f32 = 3.5;

/// A fresh hit's multiplier (`kit::FRESH_DAMAGE`).
pub const FRESH: f32 = 1.05;

/// The hit your move will make, worked out as it starts.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct PredictedHit {
    /// The move's attack frame it connects on (from 1).
    pub frame: u32,
    pub id: u32,
    /// Damage as dealt (fresh).
    pub damage: f32,
    pub start: LaunchStart,
    /// Hitlag in frames (`knockback::hitlag`).
    pub hitlag: u32,
}

/// Where you are, which way you face and your percent; where the target stands, its percent before the hit and its values.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Scene {
    pub p1_x: f32,
    pub p1_y: f32,
    pub p1_lr: f32,
    pub p1_percent: f32,
    pub target_x: f32,
    pub target_y: f32,
    pub target_percent: f32,
    pub target_grounded: bool,
    pub target: Target,
    /// `knockback::HITLAG_KEEP`'s entry for the fighters in the match.
    pub hitlag_keep: f32,
}

/// How far a box of yours at its spot misses the target's body (negative: it reaches in).
fn gap(b: &BoxData, s: &Scene) -> f32 {
    let (bx, by) = (s.p1_x + s.p1_lr * b.hitbox.forward, s.p1_y + b.hitbox.up);
    let (lo, hi) = (s.target_y + HURT_LOW, s.target_y + HURT_HIGH);
    let cy = by.clamp(lo, hi);
    ((bx - s.target_x).powi(2) + (by - cy).powi(2)).sqrt() - b.hitbox.radius - HURT_RADIUS
}

/// The hit `mv` makes on the target, if a box of it reaches the target where it stands.
pub fn predict_hit(boxes: &[GroundBox], mv: GroundMove, s: &Scene) -> Option<PredictedHit> {
    let sit = if s.target_grounded { 0x1 } else { 0x2 };
    let mine: Vec<&GroundBox> = boxes.iter().filter(|b| b.mv == mv && b.sit & sit != 0).collect();
    let mut frames: Vec<u32> = mine.iter().map(|b| b.hitbox.frame).collect();
    frames.sort_unstable();
    frames.dedup();
    for f in frames {
        let reaching = mine.iter().filter(|b| b.hitbox.frame == f && gap(b, s) <= 0.0).min_by_key(|b| b.hitbox.id);
        let Some(b) = reaching else { continue };
        let damage = b.hitbox.damage * FRESH;
        let hb = HitBox { damage: b.hitbox.damage, angle: b.angle, kbg: b.hitbox.kbg, fkb: b.fkb, bkb: b.hitbox.bkb, lr: b.lr() };
        let state = HitState { percent_after: s.target_percent + damage, stale: FRESH, attacker_percent: s.p1_percent, grounded: s.target_grounded };
        let direction = hb.direction(s.p1_lr, s.target_x - s.p1_x);
        let start = knockback::launch(&hb, &state, &s.target, direction);
        let hitlag = knockback::hitlag(damage, 1.0, s.hitlag_keep);
        return Some(PredictedHit { frame: f, id: b.hitbox.id, damage, start, hitlag });
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::kit::FighterKit;

    fn falcon() -> FighterKit {
        let text = std::fs::read_to_string(concat!(env!("CARGO_MANIFEST_DIR"), "/tests/data/kits/11.kit"));
        FighterKit::parse(&text.expect("tests/data/kits/11.kit")).unwrap()
    }

    #[test]
    fn falcons_forward_smash_on_cloud_at_40_launches_up_and_away() {
        let kit = falcon();
        let cloud = knockback::target("cloud").unwrap();
        let s = Scene {
            p1_x: 9.7, p1_y: 0.0, p1_lr: 1.0, p1_percent: 0.0, target_x: 12.0, target_y: 0.0, target_percent: 40.0,
            target_grounded: true, target: cloud, hitlag_keep: knockback::HITLAG_KEEP_DRILL,
        };
        let h = predict_hit(&kit.ground_boxes, GroundMove::Fsmash, &s).expect("a forward smash hit");
        assert!(h.start.vx > 0.0 && h.start.vy > 0.0, "{h:?}");
        assert!(h.hitlag > 10, "{h:?}");
        // Rep 3 of the forward tilt miss video (box, 2026-11-21): the move started on 949, hit on 967 (attack frame 19) and the
        // launch was final on 984.
        println!("{h:?}");
    }
}
