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
            you_x: self.falcon_x,
            stun: &self.stun,
            percent: self.damage,
            weight: MARIO_WEIGHT, gravity: 0.0,
            shapes: &[],
            hurt: DEFAULT_HURT,
            grow: 0.0,
            jostle: &[],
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

/// The reach map's shortcut gives the same plan, miss reports included, as trying every attack in full: every flight, from the
/// ground and from the air, with each Return Jump setting.
#[test]
fn the_reach_map_plans_the_same_as_trying_every_attack() {
    use training_mod_partner::plan::{plan_exhaustive, Jumps, Kit};
    let flights = load();
    let mut compared = 0;
    for allow in [Jumps::Auto, Jumps::Full, Jumps::Short, Jumps::Double] {
        let kit = Kit { allow, ..ZELDA_KIT };
        for ahead in [38.0, 78.0] {
            for fl in &flights {
                let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
                let x = fl.falcon_x + ahead;
                let starts = [
                    Partner::Standing { x, y: 0.01 },
                    Partner::Moving { x, y: 0.01, vx: -0.6, turning: false, run_room: f32::MAX },
                    Partner::Airborne { x, vx: -0.4, airborne: 6, base_y: 0.01, stick_now: 0, attacking_since: None, double_from: 6, double_near: 0 },
                ];
                for start in starts {
                    let fast = plan(&kit, start, -1.0, &fl.target(), earliest);
                    let full = plan_exhaustive(&kit, start, -1.0, &fl.target(), earliest);
                    assert_eq!(fast, full, "{allow:?} {ahead} ahead, {:.1}%, {start:?}", fl.damage);
                    compared += 1;
                }
            }
        }
    }
    println!("{compared} plans compared");
}

/// A plan made in the air and tried again as it is (`check_plan`, DTM #12) gives that plan back, hit, margin and checks included:
/// what the air replan keeps when a plan is still sure.
#[test]
fn a_plan_tried_again_as_it_is_gives_the_same_plan() {
    use training_mod_partner::plan::{check_plan, plan_costed, Cost, Jumps, Kit};
    let flights = load();
    let mut compared = 0;
    for allow in [Jumps::Auto, Jumps::Full, Jumps::Double] {
        let kit = Kit { allow, ..ZELDA_KIT };
        for ahead in [38.0, 78.0] {
            for fl in &flights {
                let start =
                    Partner::Airborne { x: fl.falcon_x + ahead, vx: -0.4, airborne: 6, base_y: 0.01, stick_now: 0, attacking_since: None, double_from: 6, double_near: 0 };
                let Some(made) = plan_costed(&kit, start, -1.0, &fl.target(), 1, &mut Cost::default()).filter(|p| p.miss.is_none()) else {
                    continue;
                };
                let again = check_plan(&kit, start, -1.0, &fl.target(), 1, &made.plan, &mut Cost::default());
                assert_eq!(again, Some(made), "{allow:?} {ahead} ahead, {:.1}%", fl.damage);
                compared += 1;
            }
        }
    }
    assert!(compared > 0);
    println!("{compared} plans tried again");
}

/// For the moves whose wanted boxes are only some of them (the sweet spots, the neutral air's last hit, the down air's meteor), the
/// shortcut also skips attacks only the other boxes reach: it still finds the same plan as trying every attack in full, and no plan
/// where that finds none. Only the reason given for no plan may differ.
#[test]
fn the_reach_map_finds_the_same_plans_for_every_move() {
    use training_mod_partner::plan::{plan_exhaustive, Kit};
    let flights = load();
    let mut compared = 0;
    for attack in [FAIR_SWEET, NAIR, UAIR, DAIR_LATE, DAIR_METEOR] {
        let kit = Kit { attack, ..ZELDA_KIT };
        for ahead in [50.0, 78.0] {
            for fl in &flights {
                let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
                let x = fl.falcon_x + ahead;
                let starts = [
                    Partner::Standing { x, y: 0.01 },
                    Partner::Moving { x, y: 0.01, vx: -0.6, turning: false, run_room: f32::MAX },
                    Partner::Airborne { x, vx: -0.4, airborne: 6, base_y: 0.01, stick_now: 0, attacking_since: None, double_from: 6, double_near: 0 },
                ];
                for start in starts {
                    let good = |p: Option<training_mod_partner::plan::Planned>| p.filter(|p| p.miss.is_none()).map(|p| p.plan);
                    let fast = good(plan(&kit, start, -1.0, &fl.target(), earliest));
                    let full = good(plan_exhaustive(&kit, start, -1.0, &fl.target(), earliest));
                    assert_eq!(fast, full, "{attack:?} {ahead} ahead, {:.1}%, {start:?}", fl.damage);
                    compared += 1;
                }
            }
        }
    }
    println!("{compared} plans compared");
}

/// Planning one step a frame finds the plan the whole search does: the first step that reaches gives exactly `plan`'s plan, unless its
/// plan is thin (`THIN_MARGIN`): then the whole search goes on to later steps, and its plan ranks no worse (good with more of the
/// other hurtboxes, or as many and at least the margin up to `WANTED_MARGIN`). When `plan` doesn't reach, no step does. Each step is timed too, against the whole: what one frame pays at worst.
#[test]
fn one_step_a_frame_plans_as_the_whole_search_does() {
    use training_mod_partner::plan::{plan_step, steps, Cost, Jumps, Kit, Plan, THIN_MARGIN, WANTED_MARGIN};
    let rank = |p: &Plan| (2 - p.robust as u8 - p.deep as u8, !p.robust as u8, -p.margin.min(WANTED_MARGIN));
    let flights = load();
    let (mut compared, mut reached, mut whole_worst, mut step_worst) = (0, 0, 0f64, 0f64);
    for allow in [Jumps::Auto, Jumps::Full, Jumps::Short, Jumps::Double] {
        let kit = Kit { allow, ..ZELDA_KIT };
        for ahead in [20.0, 38.0, 58.0, 78.0] {
            for fl in &flights {
                let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
                let x = fl.falcon_x + ahead;
                let starts = [
                    Partner::Standing { x, y: 0.01 },
                    Partner::Moving { x, y: 0.01, vx: 0.0, turning: false, run_room: f32::MAX },
                    Partner::Airborne { x, vx: -0.4, airborne: 6, base_y: 0.01, stick_now: 0, attacking_since: None, double_from: 6, double_near: 0 },
                ];
                for start in starts {
                    let t = Instant::now();
                    let whole = plan(&kit, start, -1.0, &fl.target(), earliest);
                    whole_worst = whole_worst.max(t.elapsed().as_secs_f64());
                    let mut stepped = None;
                    for step in steps(&kit, start) {
                        let t = Instant::now();
                        let p = plan_step(&kit, start, -1.0, &fl.target(), earliest, step, &mut Cost::default());
                        step_worst = step_worst.max(t.elapsed().as_secs_f64());
                        if let Some(p) = p.filter(|p| p.miss.is_none()) {
                            stepped = Some(p);
                            break;
                        }
                    }
                    match whole.filter(|p| p.miss.is_none()) {
                        Some(w) => {
                            match stepped {
                                // Since 2026-11-20 the whole search tries the fast falls even after a step reached well
                                // (`PLAIN_STEPS`): its plan ranks no worse, and a fast fall that differs hits no later.
                                Some(s) if s.plan.margin < THIN_MARGIN || ((w.plan.fast_fall_on > 0 || w.plan.double_on > 0 || s.plan.double_on > 0) && s != w) => assert!(
                                    rank(&w.plan).partial_cmp(&rank(&s.plan)) != Some(core::cmp::Ordering::Greater)
                                        && (s.plan.margin < THIN_MARGIN || w.plan.hit_on <= s.plan.hit_on
                                            || rank(&w.plan).partial_cmp(&rank(&s.plan)) == Some(core::cmp::Ordering::Less)),
                                    "{allow:?} {ahead} ahead, {:.1}%, {start:?}: {w:?} against the first step's {s:?}",
                                    fl.damage
                                ),
                                _ => assert_eq!(stepped, Some(w), "{allow:?} {ahead} ahead, {:.1}%, {start:?}", fl.damage),
                            }
                            reached += 1;
                        }
                        None => assert!(stepped.is_none(), "{allow:?} {ahead} ahead, {:.1}%, {start:?}: {stepped:?}", fl.damage),
                    }
                    compared += 1;
                }
            }
        }
    }
    println!("{compared} compared, {reached} reaching; slowest whole plan {:.3} ms, slowest single step {:.3} ms on this PC",
             whole_worst * 1000.0, step_worst * 1000.0);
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

/// What the reach map saves: every flight from four distances, with and without it, for each Return Jump setting. Run with
/// --ignored --nocapture.
#[test]
#[ignore]
fn cost_of_the_reach_map() {
    use training_mod_partner::plan::{plan_exhaustive, Jumps, Kit};
    let flights = load();
    for (allow, moving) in [(Jumps::Full, false), (Jumps::Auto, false), (Jumps::Double, false), (Jumps::Full, true), (Jumps::Auto, true)] {
        let kit = Kit { allow, ..ZELDA_KIT };
        let mut line = format!("{allow:?}{}:", if moving { ", may run" } else { "" });
        for (name, exhaustive) in [("every attack", true), ("reach map", false)] {
            let (mut total, mut slowest, mut times) = (0f64, 0f64, Vec::new());
            for ahead in [20.0, 38.0, 58.0, 78.0] {
                for fl in &flights {
                    let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
                    let start = Instant::now();
                    let partner = if moving {
                        Partner::Moving { x: fl.falcon_x + ahead, y: 0.01, vx: 0.0, turning: false, run_room: f32::MAX }
                    } else {
                        Partner::Standing { x: fl.falcon_x + ahead, y: 0.01 }
                    };
                    let _ = if exhaustive { plan_exhaustive(&kit, partner, -1.0, &fl.target(), earliest) } else { plan(&kit, partner, -1.0, &fl.target(), earliest) };
                    let t = start.elapsed().as_secs_f64();
                    total += t;
                    slowest = slowest.max(t);
                    times.push(t);
                }
            }
            times.sort_by(|a, b| a.partial_cmp(b).unwrap());
            line.push_str(&format!("  {name}: mean {:.3}, 95% {:.3}, slowest {:.3} ms", total * 1000.0 / times.len() as f64,
                                   times[times.len() * 95 / 100] * 1000.0, slowest * 1000.0));
        }
        println!("{line}");
    }
}

/// The same with Mario's real tumbling hurtboxes on every frame, as the mod plans against on the Switch. Run with --ignored --nocapture.
#[test]
#[ignore]
fn cost_of_the_reach_map_with_real_hurtboxes() {
    use training_mod_partner::plan::{plan_exhaustive, Capsule, Jumps, Kit};
    let mario = [
        (0.38, 6.14, 0.87, 5.38, 2.5), (-2.09, 9.17, -1.82, 8.44, 3.1), (0.40, 3.12, -1.09, 1.94, 1.4), (-0.85, 4.66, -2.66, 3.83, 1.4),
        (1.97, 4.35, 0.47, 3.18, 1.4), (1.23, 4.90, -0.75, 4.67, 1.4), (0.88, 7.26, 1.06, 7.07, 0.9), (-0.93, 7.75, -1.44, 8.03, 0.9),
        (1.08, 7.01, -0.36, 6.70, 1.1), (-2.01, 8.01, -3.75, 7.78, 1.1),
    ];
    let shape: Vec<Capsule> = mario.iter().map(|&(ax, ay, bx, by, r)| Capsule { ax, ay, bx, by, r, az: 0.0, bz: 0.0 }).collect();
    let flights = load();
    for allow in [Jumps::Full, Jumps::Auto] {
        let kit = Kit { allow, ..ZELDA_KIT };
        let mut line = format!("{allow:?}, may run, real hurtboxes:");
        for (name, exhaustive) in [("every attack", true), ("reach map", false)] {
            let mut times = Vec::new();
            for ahead in [20.0, 38.0, 58.0, 78.0] {
                for fl in &flights {
                    let shapes = vec![Some(shape.clone()); fl.pts.len()];
                    let target = Target { shapes: &shapes, ..fl.target() };
                    let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
                    let partner = Partner::Moving { x: fl.falcon_x + ahead, y: 0.01, vx: 0.0, turning: false, run_room: f32::MAX };
                    let start = Instant::now();
                    let _ = if exhaustive { plan_exhaustive(&kit, partner, -1.0, &target, earliest) } else { plan(&kit, partner, -1.0, &target, earliest) };
                    times.push(start.elapsed().as_secs_f64());
                }
            }
            times.sort_by(|a, b| a.partial_cmp(b).unwrap());
            line.push_str(&format!("  {name}: mean {:.3}, 95% {:.3}, slowest {:.3} ms", times.iter().sum::<f64>() * 1000.0 / times.len() as f64,
                                   times[times.len() * 95 / 100] * 1000.0, times[times.len() - 1] * 1000.0));
        }
        println!("{line}");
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
    let shape: Vec<Capsule> = mario.iter().map(|&(ax, ay, bx, by, r)| Capsule { ax, ay, bx, by, r, az: 0.0, bz: 0.0 }).collect();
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

/// Each of Zelda's return moves against the same recorded flights, from a few distances ahead, facing Falcon: how many it plans to
/// land, why the rest don't, and the slowest plan on this PC. Run with --ignored --nocapture.
#[test]
#[ignore]
fn each_move_against_falcons_forward_tilt() {
    use training_mod_partner::plan::{Kit, Miss};
    let flights = load();
    let moves = [("fair", FAIR_LATE), ("nair", NAIR), ("uair", UAIR), ("dair", DAIR_LATE), ("dair_meteor", DAIR_METEOR)];
    for (name, attack) in moves {
        let kit = Kit { attack, ..ZELDA_KIT };
        for ahead in [30.0f32, 50.0, ZELDA_AHEAD] {
            let (mut ok, mut why, mut slowest) = (0, BTreeMap::<&str, u32>::new(), 0f64);
            for fl in &flights {
                let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
                let partner = Partner::Moving { x: fl.falcon_x + ahead, y: 0.01, vx: 0.0, turning: false, run_room: f32::MAX };
                let start = Instant::now();
                let p = plan(&kit, partner, -1.0, &fl.target(), earliest);
                slowest = slowest.max(start.elapsed().as_secs_f64());
                let kind = match p.map(|p| p.miss) {
                    None => "no_plan",
                    Some(None) => "planned",
                    Some(Some(Miss::TooLate(_))) => "too_late",
                    Some(Some(Miss::OutOfReach(_))) => "out_of_reach",
                    Some(Some(Miss::WrongHitbox)) => "wrong_hitbox",
                    Some(Some(Miss::WrongWay)) => "wrong_way",
                };
                if kind == "planned" {
                    ok += 1;
                } else {
                    *why.entry(kind).or_default() += 1;
                }
            }
            println!("{name:12} {ahead:5.0} ahead: {ok:3} of {} planned; {why:?}; slowest {:.2} ms", flights.len(), slowest * 1000.0);
        }
    }
}

/// Every aerial plan on the logged flights, from 20 to 100 ahead, standing and walking toward you, with each Return Jump setting
/// and every move of Zelda's kit: `AIRSAME` lines, to compare two builds' plans. Ignored: it prints.
#[test]
#[ignore]
fn aerial_plans_on_logged_flights() {
    use training_mod_partner::plan::{Jumps, Kit};
    let flights = load();
    let attacks = [("fair", FAIR_LATE), ("bair", BAIR_LATE), ("fsweet", FAIR_SWEET)];
    for (name, attack) in attacks {
        for allow in [Jumps::Auto, Jumps::Full, Jumps::Short, Jumps::Double] {
            let kit = Kit { allow, attack, ..ZELDA_KIT };
            for ahead in [20.0f32, 38.0, 58.0, 78.0, 100.0] {
                for (i, fl) in flights.iter().enumerate() {
                    let x = fl.falcon_x + ahead;
                    let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
                    for (start, partner) in [("stand", Partner::Standing { x, y: 0.01 }),
                                             ("walk", Partner::Moving { x, y: 0.01, vx: -0.9, turning: false, run_room: f32::MAX })] {
                        let p = plan(&kit, partner, -1.0, &fl.target(), earliest);
                        let shown = match p {
                            Some(p) if p.miss.is_none() => format!("{:?}", p.plan),
                            Some(p) => format!("miss {:?}", core::mem::discriminant(p.miss.as_ref().unwrap())),
                            None => "none".to_string(),
                        };
                        println!("AIRSAME {name} {allow:?} {ahead} {i} {start} {shown}");
                    }
                }
            }
        }
    }
}

/// The slingshot's takeoff against the slingshot pass (Switch 1, 2026-11-14, `sl-zelda`): from a 20-frame run, the stick flicked back
/// and the jump 1, 3 and 5 frames later, she leaves the ground at 1.0809, 0.9185 and 0.7561 along the run (after her air brake),
/// facing back.
#[test]
fn the_slingshot_leaves_the_ground_as_logged() {
    use training_mod_partner::plan::{sling_takeoff, Kit};
    let kit = Kit { run_turn_brake: ZELDA_RUN_TURN_BRAKE, run_turn_speed: ZELDA_RUN_TURN_SPEED, sling_min_run: ZELDA_SLING_MIN_RUN, ..ZELDA_KIT };
    for (flick, logged) in [(1, 1.0809f32), (3, 0.9185), (5, 0.7561)] {
        let (_, vx) = sling_takeoff(&kit, 0.0, 1.0, 20, flick);
        let first = vx - kit.drift.brake;
        assert!((first - logged).abs() < 0.0002, "flick {flick}: {first} against {logged}");
    }
}

/// A target behind her back, 60 along her facing now, with you beyond it, landing 40 frames on: a back air can reach it only by
/// running toward it and turning around into the jump (the slingshot). Off (no room for it), nothing reaches.
#[test]
fn only_a_slingshot_reaches_a_target_far_behind_her_back() {
    use training_mod_partner::plan::{Kit, Partner};
    let path: Vec<(f32, f32)> = vec![(60.0, 10.0); 150];
    let target = Target { path: &path, lands: Some(40), you_x: 300.0, stun: &[], percent: 50.0, weight: 98.0, gravity: 0.0, shapes: &[], hurt: DEFAULT_HURT, grow: 0.0, jostle: &[] };
    // Facing +x now; the back air needs her facing -x (`turning`), sending +x, toward you.
    let partner = Partner::Moving { x: 0.0, y: 0.01, vx: 0.0, turning: true, run_room: f32::MAX };
    let off = Kit { attack: BAIR_LATE, ..ZELDA_KIT };
    assert!(plan(&off, partner, -1.0, &target, 1).map_or(true, |p| p.miss.is_some()), "{:?}", plan(&off, partner, -1.0, &target, 1));
    let on = Kit {
        sling_room: f32::MAX,
        run_turn_brake: ZELDA_RUN_TURN_BRAKE,
        run_turn_speed: ZELDA_RUN_TURN_SPEED,
        sling_min_run: ZELDA_SLING_MIN_RUN,
        ..off
    };
    let p = plan(&on, partner, -1.0, &target, 1).expect("a plan");
    assert!(p.miss.is_none() && p.plan.sling > 0 && p.plan.run >= ZELDA_SLING_MIN_RUN, "{:?}", p);
}

/// How far a back air reaches behind her back with the slingshot and without, by when the target lands: `A` some other jump reaches,
/// `S` only the slingshot. Ignored: it prints. (2026-11-14: landing 40 frames on, the others reach to 45 and the slingshot to 70;
/// landing at 45, to 50 and 75.)
#[test]
#[ignore]
fn slingshot_reach() {
    use training_mod_partner::plan::{Kit, Partner};
    let partner = Partner::Moving { x: 0.0, y: 0.01, vx: 0.0, turning: true, run_room: f32::MAX };
    let off = Kit { attack: BAIR_LATE, ..ZELDA_KIT };
    let on = Kit { sling_room: f32::MAX, run_turn_brake: ZELDA_RUN_TURN_BRAKE, run_turn_speed: ZELDA_RUN_TURN_SPEED, sling_min_run: ZELDA_SLING_MIN_RUN, ..off };
    for lands in [35usize, 40, 45, 50, 60] {
        let mut line = format!("PROBE lands {lands}:");
        for d in (30..=110).step_by(5) {
            let path: Vec<(f32, f32)> = vec![(d as f32, 10.0); 150];
            let t = Target { path: &path, lands: Some(lands), you_x: 300.0, stun: &[], percent: 50.0, weight: 98.0, gravity: 0.0, shapes: &[], hurt: DEFAULT_HURT, grow: 0.0, jostle: &[] };
            let a = plan(&off, partner, -1.0, &t, 1).map_or(false, |p| p.miss.is_none());
            let b = plan(&on, partner, -1.0, &t, 1).map(|p| (p.miss.is_none(), p.plan.sling));
            line += &format!(" {d}:{}{}", if a { "A" } else { "-" }, match b { Some((true, s)) if s > 0 => "S", Some((true, _)) => "a", _ => "-" });
        }
        println!("{line}");
    }
}

/// On the logged flights: a back air from standing facing you (so she has to turn around: the target is between you and her), from
/// 20 to 100 ahead, with the slingshot and without. Ignored: it prints.
#[test]
#[ignore]
fn slingshot_on_logged_flights() {
    use training_mod_partner::plan::{Kit, Partner};
    let flights = load();
    let off = Kit { attack: BAIR_LATE, ..ZELDA_KIT };
    let on = Kit { sling_room: f32::MAX, run_turn_brake: ZELDA_RUN_TURN_BRAKE, run_turn_speed: ZELDA_RUN_TURN_SPEED, sling_min_run: ZELDA_SLING_MIN_RUN, ..off };
    for ahead in [20.0f32, 38.0, 58.0, 78.0, 100.0, 120.0, 150.0, 180.0] {
        let (mut without, mut with, mut slung) = (0, 0, 0);
        for fl in &flights {
            let x = fl.falcon_x + ahead;
            let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
            let partner = Partner::Moving { x, y: 0.01, vx: 0.0, turning: true, run_room: f32::MAX };
            // Facing you is -x here (you're at falcon_x, behind): turned around she faces +x, and the back air sends -x, toward you.
            if plan(&off, partner, 1.0, &fl.target(), earliest + 2).map_or(false, |p| p.miss.is_none()) {
                without += 1;
            }
            if let Some(p) = plan(&on, partner, 1.0, &fl.target(), earliest + 2).filter(|p| p.miss.is_none()) {
                with += 1;
                slung += (p.plan.sling > 0) as u32;
                if p.plan.sling > 0 {
                    println!("SLUNG {ahead} ahead: {:.0}%, lands {:?}, run {} flick {}, hit on {}, margin {:.2}", fl.damage, fl.lands, p.plan.run, p.plan.sling, p.plan.hit_on, p.plan.margin);
                }
            }
        }
        println!("SLING {ahead} ahead: back air reaches {without} of {} without, {with} with ({slung} by a slingshot)", flights.len());
    }
}
