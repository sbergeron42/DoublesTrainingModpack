//! TAIGA-1-US-31: an air special's path (`plan::AirPhys`).
use training_mod_partner::kit::{FighterKit, AIR_SPECIALS};
use training_mod_partner::plan::AirPhys;

/// The lane kits with the fitted air specials (SSBU Reversing Agent .lab/dtm/US-31/merge_kits.py) all parse, and say which air
/// specials they plan: `AIR_KITS=<dir> cargo test --test test_air_specials -- --nocapture`. Skipped without it.
#[test]
fn air_kits_load() {
    let Ok(dir) = std::env::var("AIR_KITS") else { return };
    let (mut ok, mut specials) = (0, 0);
    for e in std::fs::read_dir(&dir).unwrap() {
        let path = e.unwrap().path();
        let text = std::fs::read_to_string(&path).unwrap();
        let kit = FighterKit::parse(&text).unwrap_or_else(|why| panic!("{}: {why}", path.display()));
        ok += 1;
        let have: Vec<_> = AIR_SPECIALS
            .iter()
            .filter(|a| kit.air_phys[a.index()].is_some())
            .map(|a| format!("{}:{}hits/{}boxes", a.name(), kit.hits_of(*a).count(), kit.air_boxes(*a).len()))
            .collect();
        specials += have.len();
        if !have.is_empty() {
            println!("{} {:?}", path.file_name().unwrap().to_string_lossy(), have);
            for (a, why) in kit.skipped.iter().filter(|(a, _)| a.is_special()) {
                println!("  skipped {}: {why}", a.name());
            }
        }
    }
    println!("parsed {ok}, air specials with a path {specials}");
}

#[test]
fn a_hold_stronger_than_the_wanted_hit_is_still_a_hold() {
    use training_mod_partner::knockback::Lr;
    use training_mod_partner::plan::{Hitbox, Hold, Move, Sends};
    // Mario's air up special: a 5% fixed-knockback hold (frame 3), 0.6% holds (frame 7), its 3% launch (frame 17), wanted 1.8-4.
    let b = |frame, damage| Hitbox { frame, id: 0, forward: 0.0, up: 6.5, radius: 3.0, damage, kbg: 100.0, bkb: 0.0, to: (0.0, 0.0), depth: (0.0, 0.0) };
    let boxes = [b(3, 5.0), b(7, 0.6), b(17, 3.0)];
    let holds = [Hold { frame: 3, id: 0, fkb: 160.0, angle: 60, lr: Lr::Forward }, Hold { frame: 7, id: 0, fkb: 180.0, angle: 60, lr: Lr::Forward }];
    let mv = Move { boxes: &boxes, wanted_from: 1.8, wanted_below: 4.0, sends: Sends::Away, root_up: &[], root_along: &[], holds: &holds, chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
    assert!(mv.holds_with(5.25) && mv.holds_with(0.63));
    assert!(!mv.holds_with(3.15), "the launch is the hit");
    assert!(!mv.holds_with(8.0), "a stronger box that isn't a hold is a wrong hitbox");
}

#[test]
fn the_built_in_mario_kit_marks_his_air_up_special_helpless_and_the_stage_bounds_it() {
    use training_mod_partner::kit::{generated_kit_file, Aerial};
    let kit = FighterKit::parse(&generated_kit_file(0).expect("built-in Mario kit")).unwrap();
    assert!(kit.air_phys[Aerial::SpHi.index()].map_or(false, |p| p.helpless));
    assert!(kit.air_phys[Aerial::SpS.index()].map_or(true, |p| !p.helpless));
    // Unbounded until the mod sets the floor either side; then only over it.
    assert!(training_mod_partner::plan::over_stage(1.0e6));
    training_mod_partner::plan::set_stage_x(-60.0, 60.0);
    assert!(training_mod_partner::plan::over_stage(59.0) && !training_mod_partner::plan::over_stage(61.0));
    training_mod_partner::plan::set_stage_x(f32::NEG_INFINITY, f32::INFINITY);
}

#[test]
fn a_kit_phys_takes_an_optional_helpless_and_earliest_frame() {
    // TAIGA-1-US-44: Greninja's air side special shows on airborne frame 6 at the soonest (9th value); 7 or 8 values: any frame.
    use training_mod_partner::kit::Aerial;
    let text = training_mod_partner::kit::generated_kit_file(0).unwrap();
    let base = FighterKit::parse(&text).unwrap();
    assert_eq!(base.air_phys[Aerial::SpHi.index()].map(|p| p.press_from), Some(0));
    // Mario's own phys_sp_air_hi value, swapped for each case.
    let at = text.find("phys_sp_air_hi=").expect("Mario's kit has an air up special") + "phys_sp_air_hi=".len();
    let end = at + text[at..].find(char::is_whitespace).unwrap();
    for (phys, helpless, from) in [("1,-9,0.18,1.85,1,0,2", false, 0), ("1,-9,0.18,1.85,1,0,2,1", true, 0), ("1,-9,0.18,1.85,1,0,2,0,6", false, 6)] {
        let kit = FighterKit::parse(&format!("{}{}{}", &text[..at], phys, &text[end..])).unwrap();
        let p = kit.air_phys[Aerial::SpHi.index()].expect(phys);
        assert_eq!((p.helpless, p.press_from), (helpless, from), "{phys}");
    }
}

#[test]
fn an_air_special_that_keeps_the_jump_moves_as_the_jump() {
    // Mario's air Fireball (capture sp10): it keeps his jump, gravity 0.087, fall cap 1.5. From 1.03 up its 10th frame is 5.51 up
    // (captured 5.56); falling at the cap it drops 1.5 a frame.
    let fireball = AirPhys { m: 1.0, lo: -9.0, g: 0.087, cap: 1.5, mx: 1.0, brake: 0.0, from: 0, helpless: false, press_from: 0 };
    let p = fireball.path(0.0, 1.03, &[], &[]);
    assert!((p[9].1 - 5.515).abs() < 0.01, "{:?}", p[9]);
    let fall = fireball.path(0.5, -1.5, &[], &[]);
    assert!((fall[2].1 + 4.5).abs() < 1e-4 && (fall[2].0 - 1.5).abs() < 1e-4, "{:?}", fall[2]);
}

#[test]
fn a_b_reverse_turns_its_momentum_and_own_motion_and_a_wavebounce_only_its_momentum() {
    // Coming in at 1.0 along the facing, no gravity, no brake, a root of 2 a frame along: on frame 4 it turns.
    let along: Vec<f32> = (1..=10).map(|k| 2.0 * k as f32).collect();
    let ph = AirPhys { m: 1.0, lo: -9.0, g: 0.0, cap: 9.0, mx: 1.0, brake: 0.0, from: 0, helpless: false, press_from: 0 };
    let plain = ph.path(1.0, 0.0, &[], &along);
    assert!((plain[5].0 - 18.0).abs() < 1e-4, "{:?}", plain[5]);
    // B-reversed: frames 1-3 as plain (3 each: 9), then -3 each (frame 6: 9 - 9 = 0), plus the drift from frame 4 on.
    let b = ph.path_flipped(1.0, 0.0, &[], &along, 1, &[4.0, 0.0, -0.5, -1.0]);
    assert!((b[2].0 - 9.0).abs() < 1e-4 && (b[3].0 - (6.0 - 0.5)).abs() < 1e-4 && (b[5].0 - (0.0 - 1.0)).abs() < 1e-4, "{:?}", &b[..6]);
    // Drift measured at 0 and at 2.0 across: coming in at 1.0, halfway.
    let h = ph.path_flipped(1.0, 0.0, &[], &along, 1, &[4.0, 2.0, 0.0, 0.0, -1.0, -1.0]);
    assert!((h[5].0 - (0.0 - 0.5)).abs() < 1e-4, "{:?}", &h[..6]);
    // Wavebounced: frames 1-3 its own motion back (1 - 2 = -1 each: -3), then the momentum back and its motion forward (-1 + 2).
    let w = ph.path_flipped(1.0, 0.0, &[], &along, 2, &[4.0, 0.0]);
    assert!((w[2].0 + 3.0).abs() < 1e-4 && (w[5].0 - 0.0).abs() < 1e-4, "{:?}", &w[..6]);
}

#[test]
fn from_its_own_motion_frame_on_it_follows_its_root_whatever_it_came_in_at() {
    // A special whose own motion takes over on frame 3: frames 1-2 by the jump, then frame 2's place plus the root.
    let up = [0.0, 0.0, 5.0, 12.0];
    let ph = AirPhys { m: 1.0, lo: -9.0, g: 0.1, cap: 2.0, mx: 0.0, brake: 0.0, from: 3, helpless: false, press_from: 0 };
    for vy in [1.0f32, -1.0] {
        let p = ph.path(0.0, vy, &up, &[]);
        let at2 = (vy - 0.1) + (vy - 0.2);
        assert!((p[1].1 - at2).abs() < 1e-4, "{vy}: {:?}", p[1]);
        assert!((p[2].1 - (at2 + 5.0)).abs() < 1e-4 && (p[3].1 - (at2 + 12.0)).abs() < 1e-4, "{vy}: {:?}", &p[..4]);
    }
}
