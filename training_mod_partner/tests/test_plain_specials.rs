//! TAIGA-1-US-6: plain hitbox specials as Return moves, from the ground (SSBU Reversing Agent `.lab/dtm/US-6`).

use training_mod_partner::kit::*;
use training_mod_partner::plan::*;
use training_mod_partner::zelda::ZELDA_KIT;

fn kit_of(kind: i32) -> FighterKit {
    FighterKit::parse(&generated_kit_file(kind).unwrap()).unwrap()
}

fn target(path: &[(f32, f32)]) -> Target<'_> {
    Target {
        path,
        lands: None,
        you_x: -100.0,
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

#[test]
fn the_built_in_kits_plan_their_plain_specials() {
    // Kirby's Hammer Flip, Fox's Reflector; since TAIGA-1-US-7 the movement specials too: Fox's Fire Fox and Mario's Super Jump
    // Punch; since TAIGA-1-US-28 Mario's Fireball and Fox Illusion (projectiles; Fox's Blaster doesn't flinch: left out), and Mario's Cape (its set knockback
    // launches: `gfixed`). Peach's parasol
    // rise is left out (Daisy's twin missed every planned rep).
    for (kind, specials) in [
        (6, &[GroundMove::SpecialS][..]),
        (7, &[GroundMove::SpecialS, GroundMove::SpecialLw, GroundMove::SpecialHi][..]),
        (0, &[GroundMove::SpecialN, GroundMove::SpecialS, GroundMove::SpecialHi][..]),
    ] {
        let k = kit_of(kind);
        for &special in specials {
            assert!(k.ground_hits_of(special).count() > 0, "{} {}", k.name, special.name());
        }
        for g in [GroundMove::SpecialN, GroundMove::SpecialS, GroundMove::SpecialHi, GroundMove::SpecialLw] {
            assert_eq!(k.ground_planned(g), specials.contains(&g), "{} {}", k.name, g.name());
        }
    }
    for kind in [13] {
        let k = kit_of(kind);
        assert!(![GroundMove::SpecialN, GroundMove::SpecialS, GroundMove::SpecialHi, GroundMove::SpecialLw].iter().any(|g| k.ground_planned(*g)), "{}", k.name);
    }
}

#[test]
fn kirbys_hammer_steps_as_captured() {
    // Kirby's Hammer Flip from standing moves him by its root (the capture's steps), not by a slide.
    let k = kit_of(6);
    let m = k.ground_motion(GroundMove::SpecialS);
    assert!(m.moves && m.kind == GroundKind::Special, "{m:?}");
    let hit = k.ground_hits_of(GroundMove::SpecialS).next().unwrap();
    let kit = k.kit(k.ground_attack(hit), &ZELDA_KIT);
    let path = ground_attack_path(&kit, &m, 1.0, 10.0, 0.0, 40);
    let moved = path.iter().map(|(x, _)| x - 10.0).fold(0.0f32, f32::max);
    assert!(moved > 1.0 && moved < 3.0, "{path:?}");
}

#[test]
fn foxs_reflector_plans_against_a_target_in_reach() {
    // The Reflector's box is round him (7.5 across, 7 up) on its frame 3: a target hovering just ahead of him at that height.
    let k = kit_of(7);
    let hovering = vec![(14.0, 5.0); 60];
    let mut hit_one = false;
    for hit in k.ground_hits_of(GroundMove::SpecialLw) {
        let kit = k.kit(k.ground_attack(hit), &ZELDA_KIT);
        if let Some(p) = plan_ground(&kit, &k.ground_motion(GroundMove::SpecialLw), 10.0, 0.0, 1.0, (200.0, 200.0), (200.0, 200.0), None, &target(&hovering), 1) {
            hit_one |= p.miss.is_none();
        }
    }
    assert!(hit_one);
    // Mario's Cape: a hit to plan since TAIGA-1-US-28 (its set knockback launches, `gfixed`).
    assert!(kit_of(0).ground_hits_of(GroundMove::SpecialS).count() > 0);
}

/// The cast's SD kits with the specials' lines (`.lab/dtm/US-6/lane/kit`): which specials each plans.
///     KIT_DIR=<kits> cargo test --release --test test_plain_specials sd_kits -- --ignored --nocapture
#[test]
#[ignore]
fn sd_kits_plan_their_specials() {
    let dir = std::env::var("KIT_DIR").expect("KIT_DIR");
    let mut total = 0;
    let mut paths: Vec<_> = std::fs::read_dir(&dir).unwrap().map(|e| e.unwrap().path()).filter(|p| p.extension().map_or(false, |x| x == "kit")).collect();
    paths.sort();
    for p in paths {
        let k = FighterKit::parse(&std::fs::read_to_string(&p).unwrap()).unwrap_or_else(|e| panic!("{}: {e}", p.display()));
        let specials: Vec<String> = [GroundMove::SpecialN, GroundMove::SpecialS, GroundMove::SpecialHi, GroundMove::SpecialLw]
            .iter()
            .filter(|g| k.ground_boxes.iter().any(|b| b.mv == **g))
            .map(|g| format!("{} planned={} hits={}", g.name(), k.ground_planned(*g), k.ground_hits_of(*g).count()))
            .collect();
        if !specials.is_empty() {
            total += specials.iter().filter(|s| s.contains("planned=true")).count();
            println!("{} {}", k.name, specials.join("; "));
        }
    }
    println!("{total} specials planned");
}
