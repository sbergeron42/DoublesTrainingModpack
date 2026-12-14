//! TAIGA-1-US-28: projectile specials and fixed-knockback specials as Return moves, from the ground (SSBU Reversing Agent
//! `.lab/dtm/US-28`).

use training_mod_partner::kit::*;
use training_mod_partner::plan::*;
use training_mod_partner::zelda::ZELDA_KIT;

fn kit_of(kind: i32) -> FighterKit {
    FighterKit::parse(&generated_kit_file(kind).unwrap()).unwrap()
}

fn target(path: &[(f32, f32)], you_x: f32) -> Target<'_> {
    Target {
        path,
        lands: None,
        you_x,
        stun: &[],
        percent: 60.0,
        weight: 98.0,
        gravity: 0.0,
        shapes: &[],
        hurt: DEFAULT_HURT,
        grow: 0.0,
        jostle: &[],
    }
}

/// The soonest landing plan of `g`'s hits on a target on `path`, with P1 at `you_x` (where a Return sends it). Each hit faces as
/// the mod has it (returns.rs `ground_options`): one that sends ahead faces you, one that sends behind faces away.
fn plan(k: &FighterKit, g: GroundMove, path: &[(f32, f32)], you_x: f32) -> Option<GroundPlanned> {
    let toward = (you_x - 10.0).signum();
    k.ground_hits_of(g)
        .filter_map(|hit| {
            let kit = k.kit(k.ground_attack(hit), &ZELDA_KIT);
            let faces = match hit.sends {
                Sends::Ahead => Some(toward),
                Sends::Behind => Some(-toward),
                _ => None,
            };
            plan_ground(&kit, &k.ground_motion(g), 10.0, 0.0, 1.0, (300.0, 300.0), (300.0, 300.0), faces, &target(path, you_x), 1)
        })
        .filter(|p| p.miss.is_none())
        .min_by_key(|p| p.plan.hit_on)
}

#[test]
fn marios_fireball_is_a_projectile_that_launches() {
    let k = kit_of(0);
    assert!(k.ground_planned(GroundMove::SpecialN), "Fireball not planned");
    let m = k.ground_motion(GroundMove::SpecialN);
    assert_eq!(m.detach, 17, "{m:?}");
    // Its boxes launch however little the Fireball grows (5%, kbg 20, bkb 35): none of them is a hold.
    assert!(k.ground_boxes.iter().filter(|b| b.mv == GroundMove::SpecialN).all(|b| !b.holds() && b.launches));
}

#[test]
fn marios_fireball_reaches_far_ahead_and_the_cape_up_close() {
    let k = kit_of(0);
    // A target hovering low, 60 units ahead, with P1 beyond it (a Return sends it on, ahead): out of reach of anything but the
    // Fireball, which bounces along the floor there.
    let far: Vec<(f32, f32)> = vec![(70.0, 3.0); 90];
    let p = plan(&k, GroundMove::SpecialN, &far, 150.0).expect("a Fireball plan on a target 60 ahead");
    assert!(p.plan.hit_on > 17, "{p:?}");
    // 40 ahead, it reaches without a dash first (a step or two to time it at most).
    let mid: Vec<(f32, f32)> = vec![(50.0, 3.0); 90];
    let p = plan(&k, GroundMove::SpecialN, &mid, 150.0).expect("a Fireball plan on a target 40 ahead");
    assert!(!p.plan.dash, "{p:?}");
    // With P1 behind the partner, a Fireball thrown ahead would send it the wrong way: a plan, if any, throws it back (from past
    // the target, facing P1).
    if let Some(p) = plan(&k, GroundMove::SpecialN, &far, -100.0) {
        assert!(p.plan.lr < 0.0, "{p:?}");
    }
    // Close in front, with P1 behind: the Cape (7%, set knockback 80 at 110 degrees: up and back, about 75 knockback) is
    // planned as a launch.
    let near: Vec<(f32, f32)> = vec![(20.0, 6.0); 60];
    let c = plan(&k, GroundMove::SpecialS, &near, -100.0).expect("a Cape plan up close");
    assert!(c.miss.is_none(), "{c:?}");
}

#[test]
fn the_capes_set_knockback_is_a_launch_of_75() {
    let k = kit_of(0);
    let capes: Vec<_> = k.ground_boxes.iter().filter(|b| b.mv == GroundMove::SpecialS && b.hits_air()).collect();
    assert!(!capes.is_empty());
    for b in capes {
        assert_eq!((b.fkb, b.hitbox.kbg), (0.0, 0.0), "{b:?}");
        assert!((b.hitbox.bkb - 75.4).abs() < 0.1, "{b:?}");
        assert!(!b.holds(), "{b:?}");
    }
    // Its hitstun is the same at any percent: about 30 frames.
    let b = k.ground_air_boxes(GroundMove::SpecialS)[0];
    assert!((hitstun(&b, 0.0, 98.0) - hitstun(&b, 150.0, 98.0)).abs() < 1e-3);
    assert!((hitstun(&b, 60.0, 98.0) - 30.2).abs() < 0.2, "{}", hitstun(&b, 60.0, 98.0));
}

#[test]
fn a_detached_box_stays_where_the_projectile_left_the_partner() {
    // Out of a dash the partner slides on: frames from `detach` on are measured from where it was on that frame.
    let m = GroundMotion { kind: GroundKind::Special, moves: false, start: 0, start_brake: 1.0, lead: 0, reverses: false, first_step: 0.0,
                           skip: 0, carry: None, rev: None, turn: None, wave: None, rev_on: None, detach: 3, jc_carry: None };
    let pos = [(0.0, 0.0), (1.0, 0.0), (2.0, 0.0), (3.0, 0.0), (4.0, 0.0)];
    assert_eq!(m.box_origin(&pos, 1), (0.0, 0.0));
    assert_eq!(m.box_origin(&pos, 2), (1.0, 0.0));
    assert_eq!(m.box_origin(&pos, 3), (2.0, 0.0));
    assert_eq!(m.box_origin(&pos, 5), (2.0, 0.0));
    assert_eq!(GroundMotion { detach: 0, ..m }.box_origin(&pos, 5), (4.0, 0.0));
}


/// Why a kit's specials give no hit: each special's skipped boxes. Run with
/// `KIT_FILE=<kit> cargo test --release --test test_projectile_specials why_skipped -- --ignored --nocapture`.
#[test]
#[ignore]
fn why_skipped() {
    let k = FighterKit::parse(&std::fs::read_to_string(std::env::var("KIT_FILE").expect("KIT_FILE")).unwrap()).unwrap();
    for g in [GroundMove::SpecialN, GroundMove::SpecialS, GroundMove::SpecialHi, GroundMove::SpecialLw] {
        for (m, why) in k.ground_skipped.iter().filter(|(m, _)| *m == g) {
            println!("{} skipped: {why}", m.name());
        }
    }
}
