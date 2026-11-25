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
