//! How long `plan_ground` takes with and without dash dances and fox trots (`Kit::lead_dashes`, 2026-11-23), per ground move, for
//! a kit file's fighter against targets falling at several distances either side.
//!
//!     KIT=<SD partner/kit/<kind>.kit> cargo test --release --test time_leads -- --ignored --nocapture
use std::time::Instant;

use training_mod_partner::kit::{FighterKit, GROUND_MOVES};
use training_mod_partner::plan::*;
use training_mod_partner::zelda::ZELDA_KIT;

#[test]
#[ignore]
fn time_leads() {
    let text = std::fs::read_to_string(std::env::var("KIT").expect("KIT")).unwrap();
    let fk: &'static FighterKit = Box::leak(Box::new(FighterKit::parse(&text).unwrap()));
    let paths: Vec<Vec<(f32, f32)>> = [-60.0f32, -35.0, -15.0, 15.0, 35.0, 60.0]
        .iter()
        .flat_map(|&dx| [20.0f32, 35.0, 50.0].map(move |n| (dx, n)))
        .map(|(dx, n)| (0..n as usize).map(|t| (10.0 + dx + 0.3 * t as f32, 30.0 * (1.0 - t as f32 / n))).collect())
        .collect();
    for g in GROUND_MOVES {
        let Some(&hit) = fk.ground_hits_of(g).last() else { continue };
        let m = fk.ground_motion(g);
        let mut line = format!("{:>12}", g.name());
        let mut found = [0u32; 2];
        for (j, lead) in [false, true].into_iter().enumerate() {
            let rest = Kit { lead_dashes: lead, ..ZELDA_KIT };
            let kit = fk.kit(fk.ground_attack(&hit), &rest);
            let t0 = Instant::now();
            let mut worst = 0u128;
            for p in &paths {
                let target = Target {
                    path: p,
                    lands: Some(p.len()),
                    you_x: -100.0,
                    stun: &[],
                    percent: 60.0,
                    weight: 98.0,
                    gravity: 0.0,
                    shapes: &[],
                    hurt: DEFAULT_HURT,
                    grow: 0.0,
                    jostle: &[],
                };
                let t1 = Instant::now();
                let r = plan_ground(&kit, &m, 10.0, 0.0, 1.0, (200.0, 200.0), (200.0, 200.0), None, &target, 1);
                worst = worst.max(t1.elapsed().as_micros());
                if std::env::var("SHOW").is_ok() && g.name() == "pivot_grab" {
                    println!("lead {} {:?}", lead as u8, r.map(|r| (r.miss, r.plan.lead, r.plan.start_on, r.plan.robust, r.plan.deep, r.plan.margin, r.plan.hit_on)));
                }
                if r.map_or(false, |r| r.miss.is_none()) {
                    found[j] += 1;
                }
            }
            line.push_str(&format!("  lead {}: {:>7} us all, worst {:>6} us, {:>2}/{} planned", lead as u8, t0.elapsed().as_micros(), worst, found[j], paths.len()));
        }
        println!("{line}");
    }
}
