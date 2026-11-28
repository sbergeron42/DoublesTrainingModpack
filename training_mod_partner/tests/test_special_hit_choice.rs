//! TAIGA-1-US-41: Zelda's specials are her four Specials, and the Return Moves page can choose their hits (`specials::with_wanted`).
//! Its own test binary: `with_wanted`'s mask is one for the process, and the other specials tests plan without one.

use training_mod_partner::kit::GroundMove;
use training_mod_partner::plan::{Target, DEFAULT_HURT};
use training_mod_partner::specials::*;

fn still_target(x: f32, y: f32, frames: usize) -> Vec<(f32, f32)> {
    vec![(x, y); frames]
}

fn target(path: &[(f32, f32)]) -> Target<'_> {
    Target { path, lands: None, you_x: 200.0, stun: &[], percent: 50.0, weight: 98.0, gravity: 0.0, shapes: &[], hurt: DEFAULT_HURT, grow: 0.0, jostle: &[] }
}

#[test]
fn zelda_specials_are_her_four_specials() {
    assert_eq!(Special::of_slot(GroundMove::SpecialN), Some(Special::NayrusLove));
    assert_eq!(Special::of_slot(GroundMove::SpecialS), Some(Special::DinsFire));
    assert_eq!(Special::of_slot(GroundMove::SpecialHi), Some(Special::FaroresWind));
    assert_eq!(Special::of_slot(GroundMove::SpecialLw), Some(Special::Phantom));
    assert_eq!(Special::of_slot(GroundMove::Jab), None);
    for s in [Special::NayrusLove, Special::DinsFire, Special::FaroresWind, Special::Phantom] {
        assert_eq!(Special::of_slot(s.slot()), Some(s));
    }
}

#[test]
fn each_special_lists_its_hits() {
    assert_eq!(hit_names(Special::DinsFire), ["Sweet Spot", "Sour Spot"]);
    assert_eq!(hit_names(Special::Phantom).len(), PHANTOM_FORMS.len());
    assert_eq!(hit_names(Special::FaroresWind), ["Center", "Edge"]);
    assert_eq!(hit_names(Special::NayrusLove), ["Center", "Edge"]);
    // Din's Fire's damage grows with the fireball's age: no one number.
    assert_eq!(hit_damage(Special::DinsFire, 0), None);
    assert_eq!(hit_damage(Special::FaroresWind, 0), Some(12.0));
    assert_eq!(hit_damage(Special::FaroresWind, 1), Some(8.0));
    assert_eq!(hit_damage(Special::NayrusLove, 0), Some(5.0));
    assert_eq!(hit_damage(Special::NayrusLove, 1), Some(4.0));
    assert_eq!(hit_damage(Special::Phantom, 0), Some(PHANTOM_FORMS[0][0].damage));
}

/// A plan keeps to the chosen hits: the same plan when its own hit is chosen, and with only another chosen, a plan landing that one
/// or a miss by the wrong box. The mask is let go after the search.
#[test]
fn a_plan_keeps_to_the_chosen_hits() {
    // Din's Fire: a target hanging 70 ahead and 20 up.
    let path = still_target(70.0, 20.0, 150);
    let t = target(&path);
    let any = plan_dins(0.0, 0.0, 1.0, &t, 1).expect("a plan");
    assert!(any.miss.is_none(), "{:?}", any);
    let i = hit_index(&any.plan);
    assert_eq!(with_wanted(1 << i, || plan_dins(0.0, 0.0, 1.0, &t, 1)), Some(any));
    let other = with_wanted(1 << (1 - i), || plan_dins(0.0, 0.0, 1.0, &t, 1)).expect("an attempt");
    assert_ne!(other, any);
    if other.miss.is_none() {
        assert_eq!(hit_index(&other.plan), 1 - i, "{:?}", other);
    }
    assert_eq!(plan_dins(0.0, 0.0, 1.0, &t, 1), Some(any));

    // The Phantom: a target standing 25 ahead, the kick or the punch soonest. Only the full slash chosen: it, or nothing.
    let path = still_target(25.0, 0.0, 150);
    let t = target(&path);
    let any = plan_phantom(0.0, 0.0, 1.0, &t, 1).expect("a plan");
    assert!(any.miss.is_none() && hit_index(&any.plan) < 2, "{:?}", any);
    let full = with_wanted(1 << 4, || plan_phantom(0.0, 0.0, 1.0, &t, 1)).expect("an attempt");
    if full.miss.is_none() {
        assert_eq!(hit_index(&full.plan), 4, "{:?}", full);
    }
    assert_ne!(full, any);
}
