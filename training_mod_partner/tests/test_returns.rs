//! Plans Zelda's return against Mario's real flights after Captain Falcon's forward tilt, logged on 13.0.5 (step 5's Falcon run,
//! `tests/data/falcon_flights.txt`, written by SSBU Reversing Agent `.lab/partner/tools/return_fixtures.py`). Zelda stands
//! ZELDA_AHEAD units ahead of Falcon facing him and may act 15 frames after his tilt starts. This tests the planner against
//! real paths; whether the plans land is for the Switch.
//!
//! Step 5's checkpoint put her 38 ahead and said yes from about 20%, but it didn't ask which way the hit sends or how
//! reliably it lands. From 38 she meets Mario early in his hitstun, and no hit would send him back. Hits that do send him
//! back come late in his flight, and at low percents her full hop is then above him: only the tips of her boxes reach the
//! top of him, which a tumbling Mario doesn't reliably have there. Plans that stay good with his hurtbox as large as
//! `HURT_ENVELOPE` are rare at 20-39% (after the tilt), possible for most flights at 40-59%, and nearly all at 60-79%, with
//! her 78-82 ahead (`where_to_stand`). On the Switch, 68% with her at 78 went 100 of 100.

use std::collections::BTreeMap;
use std::time::Instant;

use training_mod_partner::plan::{plan, Partner, Target, DEFAULT_HURT};
use training_mod_partner::zelda::*;

const ZELDA_AHEAD: f32 = 78.0;
const MARIO_WEIGHT: f32 = 98.0;

struct Flight {
    damage: f32,
    move_start: u32,
    final_frame: u32,
    falcon_x: f32,
    lands: Option<usize>,
    pts: Vec<(f32, f32)>,
    stun: Vec<f32>,
}

impl Flight {
    fn target(&self) -> Target<'_> {
        Target {
            path: &self.pts,
            lands: self.lands,
            stun: &self.stun,
            percent: self.damage,
            weight: MARIO_WEIGHT,
            shapes: &[],
            hurt: DEFAULT_HURT,
            grow: 0.0,
        }
    }
}

fn load() -> Vec<Flight> {
    include_str!("data/falcon_flights.txt")
        .lines()
        .filter(|l| !l.trim().is_empty())
        .map(|line| {
            let f: BTreeMap<&str, &str> = line.split_whitespace().filter_map(|kv| kv.split_once('=')).collect();
            let lands: i64 = f["lands"].parse().unwrap();
            Flight {
                damage: f["damage"].parse().unwrap(),
                move_start: f["move_start"].parse().unwrap(),
                final_frame: f["final"].parse().unwrap(),
                falcon_x: f["falcon_x"].parse().unwrap(),
                lands: if lands < 0 { None } else { Some(lands as usize) },
                pts: f["pts"]
                    .split(';')
                    .map(|p| {
                        let (x, y) = p.split_once(',').unwrap();
                        (x.parse().unwrap(), y.parse().unwrap())
                    })
                    .collect(),
                stun: f["stun"].split(';').map(|h| h.parse().unwrap()).collect(),
            }
        })
        .collect()
}

#[test]
fn zelda_can_return_falcons_forward_tilt_from_about_60_percent() {
    let kit = ZELDA_KIT;
    let flights = load();
    let mut by_band: BTreeMap<u32, (u32, u32)> = BTreeMap::new();
    let mut slowest = 0f64;
    let mut total = 0f64;
    let mut robust_60 = 0;
    for fl in &flights {
        let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
        let start = Instant::now();
        let p = plan(&kit, Partner::Standing { x: fl.falcon_x + ZELDA_AHEAD, y: 0.01 }, -1.0, &fl.target(), earliest)
            .expect("a plan or a closest attempt");
        slowest = slowest.max(start.elapsed().as_secs_f64());
        total += start.elapsed().as_secs_f64();
        assert!(p.plan.jump_on >= earliest, "reaction rule: {p:?}");
        let band = (fl.damage / 20.0) as u32 * 20;
        let e = by_band.entry(band).or_default();
        e.0 += 1;
        if p.miss.is_none() {
            e.1 += 1;
            if band == 60 && p.plan.robust {
                robust_60 += 1;
            }
        }
        println!("{:5.1}%: {:?}", fl.damage, p);
    }
    for (band, (n, ok)) in &by_band {
        println!("{band}-{}%: {ok} of {n} planned to reach", band + 19);
    }
    println!("slowest plan {:.2} ms on this PC, mean {:.3} ms", slowest * 1000.0, total * 1000.0 / flights.len() as f64);
    let (n, ok) = by_band.iter().filter(|(b, _)| **b == 60).fold((0, 0), |a, (_, v)| (a.0 + v.0, a.1 + v.1));
    assert!(ok * 10 >= n * 8, "60-79%: {ok} of {n}");
    println!("60-79%: {robust_60} of {n} robust");
}

/// Where Zelda should stand: for each distance ahead of Falcon, how many flights at 20-59% have a plan that reaches and
/// sends Mario back toward him. Run with --ignored --nocapture.
#[test]
#[ignore]
fn where_to_stand() {
    let kit = ZELDA_KIT;
    let flights = load();
    for ahead in (30..=90).step_by(4) {
        let mut row = String::new();
        for (lo, hi) in [(10.0, 20.0), (20.0, 40.0), (40.0, 60.0), (60.0, 80.0), (80.0, 160.0)] {
            let (mut n, mut ok, mut robust, mut deep) = (0, 0, 0, 0);
            for fl in flights.iter().filter(|f| f.damage >= lo && f.damage < hi) {
                let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
                let p = plan(&kit, Partner::Standing { x: fl.falcon_x + ahead as f32, y: 0.01 }, -1.0, &fl.target(), earliest);
                n += 1;
                if p.map_or(false, |p| p.miss.is_none()) {
                    ok += 1;
                }
                if p.map_or(false, |p| p.miss.is_none() && p.plan.robust) {
                    robust += 1;
                }
                if p.map_or(false, |p| p.miss.is_none() && p.plan.robust && p.plan.deep) {
                    deep += 1;
                }
            }
            row.push_str(&format!("  {lo:>3}-{hi:<3}% {ok:>2}/{n:<2} robust {robust:>2} deep {deep:>2}"));
        }
        println!("{ahead:>3} ahead:{row}");
    }
}

/// What the short hop and double jump add: every flight from several distances, planned with full hops only (as before they
/// were added) and with Auto, which tries them only when no full hop reaches. Run with --ignored --nocapture.
#[test]
#[ignore]
fn cost_of_short_hops_and_double_jumps() {
    use training_mod_partner::plan::{Jumps, Kit};
    let flights = load();
    for (name, allow) in [("full hops only", Jumps::Full), ("auto", Jumps::Auto), ("double jumps only", Jumps::Double)] {
        let kit = Kit { allow, ..ZELDA_KIT };
        let (mut total, mut slowest, mut n, mut ok, mut short, mut double) = (0f64, 0f64, 0, 0, 0, 0);
        for ahead in [20.0, 38.0, 58.0, 78.0] {
            for fl in &flights {
                let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
                let start = Instant::now();
                let p = plan(&kit, Partner::Standing { x: fl.falcon_x + ahead, y: 0.01 }, -1.0, &fl.target(), earliest);
                let t = start.elapsed().as_secs_f64();
                total += t;
                slowest = slowest.max(t);
                n += 1;
                if let Some(p) = p.filter(|p| p.miss.is_none()) {
                    ok += 1;
                    short += p.plan.short as u32;
                    double += (p.plan.double_on > 0) as u32;
                }
            }
        }
        println!("{name}: {ok} of {n} reach ({short} short hops, {double} double jumps); mean {:.3} ms, slowest {:.3} ms on this PC",
                 total * 1000.0 / n as f64, slowest * 1000.0);
    }
}

/// What planning against real hurtboxes costs: every flight with Mario's 10 tumbling capsules (Switch, 13.0.5, one frame of
/// his roll) on every frame. Run with --ignored --nocapture.
#[test]
#[ignore]
fn cost_with_real_hurtboxes() {
    use training_mod_partner::plan::Capsule;
    let mario = [
        (0.38, 6.14, 0.87, 5.38, 2.5),
        (-2.09, 9.17, -1.82, 8.44, 3.1),
        (0.40, 3.12, -1.09, 1.94, 1.4),
        (-0.85, 4.66, -2.66, 3.83, 1.4),
        (1.97, 4.35, 0.47, 3.18, 1.4),
        (1.23, 4.90, -0.75, 4.67, 1.4),
        (0.88, 7.26, 1.06, 7.07, 0.9),
        (-0.93, 7.75, -1.44, 8.03, 0.9),
        (1.08, 7.01, -0.36, 6.70, 1.1),
        (-2.01, 8.01, -3.75, 7.78, 1.1),
    ];
    let shape: Vec<Capsule> = mario.iter().map(|&(ax, ay, bx, by, r)| Capsule { ax, ay, bx, by, r }).collect();
    let kit = ZELDA_KIT;
    let (mut total, mut slowest, mut n) = (0f64, 0f64, 0);
    for fl in load() {
        let shapes = vec![Some(shape.clone()); fl.pts.len()];
        let target = Target { shapes: &shapes, ..fl.target() };
        let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
        let start = Instant::now();
        let _ = plan(&kit, Partner::Standing { x: fl.falcon_x + ZELDA_AHEAD, y: 0.01 }, -1.0, &target, earliest);
        let t = start.elapsed().as_secs_f64();
        total += t;
        slowest = slowest.max(t);
        n += 1;
    }
    println!("with real hurtboxes: mean {:.3} ms, slowest {:.3} ms on this PC", total * 1000.0 / n as f64, slowest * 1000.0);
}
