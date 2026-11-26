//! TAIGA-1-US-7: movement specials as Return moves, from the ground (SSBU Reversing Agent `.lab/dtm/US-7`).

use training_mod_partner::kit::*;

const SPECIALS: [GroundMove; 4] = [GroundMove::SpecialN, GroundMove::SpecialS, GroundMove::SpecialHi, GroundMove::SpecialLw];

/// Every kit in `KIT_DIR` parses, and prints which specials it plans and with how many hits. Run with
/// `KIT_DIR=<dir> cargo test --release --test test_movement_specials -- --ignored --nocapture`.
#[test]
#[ignore]
fn the_lane_kits_parse() {
    let dir = std::env::var("KIT_DIR").expect("KIT_DIR");
    let mut bad = Vec::new();
    for e in std::fs::read_dir(&dir).unwrap() {
        let p = e.unwrap().path();
        let text = std::fs::read_to_string(&p).unwrap();
        match FighterKit::parse(&text) {
            Ok(k) => {
                let s: Vec<String> = SPECIALS
                    .iter()
                    .filter(|g| text.contains(&format!("gbox {} ", g.name())))
                    .map(|g| format!("{} planned={} hits={} skipped={}", g.name(), k.ground_planned(*g), k.ground_hits_of(*g).count(),
                                     k.ground_skipped.iter().filter(|(m, _)| m == g).count()))
                    .collect();
                println!("{:<14} {}", k.name, s.join("; "));
            }
            Err(e) => bad.push(format!("{}: {e}", p.display())),
        }
    }
    assert!(bad.is_empty(), "{bad:#?}");
}

use training_mod_partner::plan::{ground_starts, Ground, GroundKind};

#[test]
fn side_and_up_specials_come_out_of_a_dash_neutral_and_down_only_out_of_a_run() {
    // The dash and run capture (sp2, 2026-11-25): a neutral or down special pressed on the dash's frame 4 didn't come out.
    assert_eq!(GroundMove::SpecialS.kind(), GroundKind::Special);
    assert_eq!(GroundMove::SpecialHi.kind(), GroundKind::Special);
    assert_eq!(GroundMove::SpecialN.kind(), GroundKind::SpecialRun);
    assert_eq!(GroundMove::SpecialLw.kind(), GroundKind::SpecialRun);
    for let_go in [false, true] {
        let dash = ground_starts(Ground::Dash { n: 4, let_go });
        assert!(dash.allows(GroundKind::Special) && !dash.allows(GroundKind::SpecialRun));
    }
    for state in [Ground::Run, Ground::Wait, Ground::Walk, Ground::Stopped] {
        let s = ground_starts(state);
        assert!(s.allows(GroundKind::Special) && s.allows(GroundKind::SpecialRun), "{state:?}");
    }
}

#[test]
fn a_gcarry_line_sets_the_specials_carried_speed() {
    let kit = FighterKit::parse(&format!("{}gcarry special_hi mul=0.272 brake=0.096\n", generated_kit_file(0).unwrap())).unwrap();
    assert_eq!(kit.ground_motion(GroundMove::SpecialHi).carry, Some((0.272, 0.096)));
    assert_eq!(kit.ground_motion(GroundMove::SpecialLw).carry, None);
}

#[test]
fn a_grev_line_sets_the_specials_reversed_paths() {
    let kit = FighterKit::parse(&format!("{}grev special_s turn=1 g=0,-1,-2,-3 d=1.76:1.76,0.76,-0.24,-1.24\n", generated_kit_file(0).unwrap())).unwrap();
    let r = kit.ground_motion(GroundMove::SpecialS).rev.unwrap();
    assert_eq!((r.turn, r.g.n, r.d.n, r.r.n), (1, 4, 4, 0));
    assert_eq!((r.d.vin, r.d.at(2), r.d.at(9)), (1.76, 0.76, -1.24));
    assert!(kit.ground_motion(GroundMove::SpecialHi).rev.is_none());
    // Half the dash's speed in: half the dash's difference from standing.
    let half = r.d.blend(&r.g, 0.88);
    assert!((half.at(1) - 0.88).abs() < 1e-5 && (half.at(3) - (-2.0 + 0.5 * 1.76)).abs() < 1e-5);
}

