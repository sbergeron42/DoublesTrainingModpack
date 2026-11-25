//! Zelda's specials for the return (`specials`), against what Switch 1 logged (13.0.5, 2026-11-12 and 13; SSBU Reversing Agent
//! docs/PARTNER_SPECIALS.md): where Din's Fire's blast goes off, and where the Phantom's boxes are, measured from where she stood.

use std::collections::BTreeMap;

use training_mod_partner::plan::{Miss, Target, DEFAULT_HURT};
use training_mod_partner::specials::*;

fn near(a: f32, b: f32, tol: f32) -> bool {
    (a - b).abs() <= tol
}

#[test]
fn dins_blast_goes_off_where_the_switch_put_it() {
    // (age, steer, forward, up) of the blast's first frame from where she stood: the hit passes (h1-dins, holds 34 to 43) and the
    // Din's Fire pass (d4-zelda: tapped, held 37, held through, steered up and down).
    let logged = [
        (19, 0, 42.7442, 14.7366),
        (24, 0, 54.7942, 14.7366),
        (25, 0, 57.3691, 14.7366),
        (26, 0, 59.9991, 14.7366),
        (27, 0, 62.6841, 14.7366),
        (28, 0, 65.4241, 14.7366),
        (29, 0, 68.2191, 14.7366),
        (30, 0, 71.0691, 14.7366),
        (31, 0, 73.9741, 14.7366),
        (32, 0, 76.9341, 14.7366),
        (33, 0, 79.9491, 14.7366),
        (45, 0, 120.4191, 14.7366),
        (45, 1, 84.0864, 87.2215),
        (21, -1, 44.6082, 2.0),
    ];
    for (age, steer, fwd, up) in logged {
        let (f, u) = dein_blast(age, steer).expect("reachable");
        assert!(near(f, fwd, 0.01) && near(u, up, 0.01), "age {} steer {}: ({}, {}) against ({}, {})", age, steer, f, u, fwd, up);
    }
    // Steered down, it met the floor at 21 frames old: no older blast.
    assert!(dein_blast(22, -1).is_none());
}

#[test]
fn dins_blast_scales_with_age() {
    // The blast's scale and damage at 24 and 31 frames old: 2.4933 logged, and 8.82% / 5.39% dealt (2% and 1% x 1.05).
    let (scale, mul) = dein_scale(24);
    assert!(near(scale, 2.4933, 0.001) && near(2.0 * mul * 1.05, 8.82, 0.005));
    let (_, mul) = dein_scale(31);
    assert!(near(1.0 * mul * 1.05, 5.39, 0.005));
}

#[test]
fn phantom_attack_comes_from_the_second_press() {
    // The second press's frame (it attacks on that frame of its own; 120 with none) against the attack and charge logged.
    for (a, form, charge) in [(15, 0, 3), (16, 0, 3), (19, 0, 3), (22, 1, 4), (25, 1, 4), (28, 2, 5), (31, 2, 5), (34, 2, 6), (38, 3, 7),
                              (42, 3, 7), (46, 3, 8), (50, 4, 9), (64, 4, 9), (120, 4, 9)] {
        let (_, f, c) = phantom_form(a);
        assert_eq!((f, c), (form, charge), "attacking on its frame {}", a);
    }
}

#[test]
fn phantom_boxes_are_where_the_switch_put_them() {
    // (attacks on its frame, attack frame j, box id, forward, up) from where she stood, before any hitlag (p3-zelda).
    let logged = [
        (16, 10, 0, 21.0, 6.0),
        (16, 11, 0, 21.55, 6.0),
        (22, 7, 0, 18.2, 10.0),
        (22, 8, 0, 20.1, 10.0),
        (22, 11, 0, 24.0, 10.0),
        (28, 7, 0, 21.6799, 10.1772),
        (28, 7, 2, 31.7509, 4.8505),
        (28, 10, 2, 32.8198, 16.6283),
        (46, 7, 0, 30.7859, 15.1902),
        (46, 7, 2, 23.1076, 27.4904),
        (50, 6, 0, 31.5548, 9.4652),
        (50, 6, 2, 34.0946, 3.6617),
    ];
    for (a, j, id, fwd, up) in logged {
        let (_, form, charge) = phantom_form(a);
        let b = PHANTOM_FORMS[form].iter().find(|b| b.frame == j && b.id == id).expect("box out then");
        let f = -15.0 + phantom_travel(charge, j) + b.forward;
        assert!(near(f, fwd, 0.002) && near(b.up, up, 0.002), "frame {} attack frame {} box {}: ({}, {}) against ({}, {})", a, j, id, f,
                b.up, fwd, up);
    }
}

fn still_target(x: f32, y: f32, frames: usize) -> Vec<(f32, f32)> {
    vec![(x, y); frames]
}

fn target(path: &[(f32, f32)]) -> Target<'_> {
    Target { path, lands: None, you_x: 200.0, stun: &[], percent: 50.0, weight: 98.0, gravity: 0.0, shapes: &[], hurt: DEFAULT_HURT, grow: 0.0, jostle: &[] }
}

#[test]
fn dins_plan_reaches_a_target_in_the_air_ahead() {
    // A target hanging 70 ahead and 20 up: the blast reaches it, and the plan's hit is on a frame its boxes are out.
    let path = still_target(70.0, 20.0, 150);
    let p = plan_dins(0.0, 0.0, 1.0, &target(&path), 1).expect("a plan");
    assert!(p.miss.is_none(), "{:?}", p);
    let q = p.plan;
    let first_box = q.press_on + q.age_or_charge + 25;
    assert!((first_box..first_box + 6).contains(&q.hit_on), "{:?}", q);
    assert_eq!(q.second_on, q.press_on + 11 + q.age_or_charge);
    // Out past where any fireball goes off: no plan reaches.
    let far = still_target(400.0, 20.0, 150);
    let p = plan_dins(0.0, 0.0, 1.0, &target(&far), 1).expect("an attempt");
    assert!(matches!(p.miss, Some(Miss::OutOfReach(_))), "{:?}", p);
}

#[test]
fn phantom_plan_reaches_a_target_on_the_ground_ahead() {
    // A target standing 25 ahead: the kick or the punch reaches it soonest.
    let path = still_target(25.0, 0.0, 150);
    let p = plan_phantom(0.0, 0.0, 1.0, &target(&path), 1).expect("a plan");
    assert!(p.miss.is_none(), "{:?}", p);
    let q = p.plan;
    assert!(q.second_on > q.press_on && q.age_or_charge <= 4, "{:?}", q);
    // Facing away from it: the Phantom goes the other way and nothing reaches.
    let p = plan_phantom(0.0, 0.0, -1.0, &target(&path), 1).expect("an attempt");
    assert!(p.miss.is_some(), "{:?}", p);
}

/// Mario's hurtboxes, tumbling (as `test_kits.rs` has them).
fn mario_shape() -> Vec<training_mod_partner::plan::Capsule> {
    [
        (0.38, 6.14, 0.87, 5.38, 2.5), (-2.09, 9.17, -1.82, 8.44, 3.1), (0.40, 3.12, -1.09, 1.94, 1.4), (-0.85, 4.66, -2.66, 3.83, 1.4),
        (1.97, 4.35, 0.47, 3.18, 1.4), (1.23, 4.90, -0.75, 4.67, 1.4), (0.88, 7.26, 1.06, 7.07, 0.9), (-0.93, 7.75, -1.44, 8.03, 0.9),
        (1.08, 7.01, -0.36, 6.70, 1.1), (-2.01, 8.01, -3.75, 7.78, 1.1),
    ]
    .iter()
    .map(|&(ax, ay, bx, by, r)| training_mod_partner::plan::Capsule { ax, ay, bx, by, r, az: 0.0, bz: 0.0 })
    .collect()
}

mod falcon {
    //! Mario's real flights after Captain Falcon's forward tilt (`tests/data/falcon_flights.txt`, as `test_returns` loads them).
    use std::collections::BTreeMap;

    use training_mod_partner::plan::{Target, DEFAULT_HURT};

    pub struct Flight {
        pub damage: f32,
        pub move_start: u32,
        pub final_frame: u32,
        pub falcon_x: f32,
        pub lands: Option<usize>,
        pub pts: Vec<(f32, f32)>,
        pub stun: Vec<f32>,
    }

    impl Flight {
        pub fn target(&self) -> Target<'_> {
            Target {
                path: &self.pts,
                lands: self.lands,
                you_x: self.falcon_x,
                stun: &self.stun,
                percent: self.damage,
                weight: 98.0, gravity: 0.0,
                shapes: &[],
                hurt: DEFAULT_HURT,
                grow: 0.0,
                jostle: &[],
            }
        }
    }

    pub fn load() -> Vec<Flight> {
        include_str!("data/falcon_flights.txt")
            .lines()
            .filter(|l| !l.trim().is_empty())
            .map(|line| {
                let f: BTreeMap<&str, &str> = line.split_whitespace().filter_map(|kv| kv.split_once('=')).collect();
                let lands: i64 = f["lands"].parse().unwrap();
                let pair = |p: &str| {
                    let (x, y) = p.split_once(',').unwrap();
                    (x.parse().unwrap(), y.parse().unwrap())
                };
                Flight {
                    damage: f["damage"].parse().unwrap(),
                    move_start: f["move_start"].parse().unwrap(),
                    final_frame: f["final"].parse().unwrap(),
                    falcon_x: f["falcon_x"].parse().unwrap(),
                    lands: if lands < 0 { None } else { Some(lands as usize) },
                    pts: f["pts"].split(';').map(pair).collect(),
                    stun: f["stun"].split(';').map(|h| h.parse().unwrap()).collect(),
                }
            })
            .collect()
    }
}

/// How often each move plans a return that reaches, on Mario's logged flights, with Zelda standing 38 or 78 ahead of Falcon and
/// facing him: the aerials (`plan`, Auto's forward air late hit), Din's Fire and the Phantom. Reported, not asserted, except that
/// each plan is quick enough to make once on the Switch.
#[test]
fn specials_on_logged_flights() {
    use std::time::Instant;
    use training_mod_partner::plan::{plan, Partner};
    use training_mod_partner::zelda::ZELDA_KIT;
    let flights = falcon::load();
    for ahead in [38.0f32, 78.0] {
        let mut bands: BTreeMap<u32, [u32; 6]> = BTreeMap::new();
        let (mut slowest_dins, mut slowest_phantom, mut slowest_fw) = (0f64, 0f64, 0f64);
        for fl in &flights {
            let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
            let x = fl.falcon_x + ahead;
            let t = fl.target();
            let air = plan(&ZELDA_KIT, Partner::Standing { x, y: 0.01 }, -1.0, &t, earliest).map_or(false, |p| p.miss.is_none());
            let start = Instant::now();
            let dins = plan_dins(x, 0.01, -1.0, &t, earliest).map_or(false, |p| p.miss.is_none());
            slowest_dins = slowest_dins.max(start.elapsed().as_secs_f64());
            let start = Instant::now();
            let phantom = plan_phantom(x, 0.01, -1.0, &t, earliest).map_or(false, |p| p.miss.is_none());
            slowest_phantom = slowest_phantom.max(start.elapsed().as_secs_f64());
            let start = Instant::now();
            let fw = plan_farores(x, 0.01, -1.0, &t, earliest, (x - 250.0, x + 100.0)).map_or(false, |p| p.miss.is_none());
            slowest_fw = slowest_fw.max(start.elapsed().as_secs_f64());
            let nayru = plan_nayru(x, 0.01, -1.0, &t, earliest).map_or(false, |p| p.miss.is_none());
            let e = bands.entry((fl.damage / 20.0) as u32 * 20).or_default();
            e[0] += 1;
            e[1] += air as u32;
            e[2] += dins as u32;
            e[3] += phantom as u32;
            e[4] += fw as u32;
            e[5] += nayru as u32;
        }
        for (band, [n, air, dins, phantom, fw, nayru]) in &bands {
            println!("{ahead} ahead, {band}-{}%: {n} flights; forward air {air}, Din's Fire {dins}, Phantom {phantom}, Farore's Wind {fw}, Nayru's Love {nayru}", band + 19);
        }
        println!("{ahead} ahead: slowest plans on this PC: Din's Fire {:.2} ms, Phantom {:.2} ms, Farore's Wind {:.2} ms", slowest_dins * 1e3,
                 slowest_phantom * 1e3, slowest_fw * 1e3);
        assert!(slowest_dins < 0.05 && slowest_phantom < 0.05 && slowest_fw < 0.05);
    }
}

#[test]
#[ignore]
fn why_dins_misses_logged_flights() {
    let flights = falcon::load();
    for fl in flights.iter().step_by(5) {
        let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
        let x = fl.falcon_x + 78.0;
        let p = plan_dins(x, 0.01, -1.0, &fl.target(), earliest);
        println!("{:5.1}%: {} path frames, lands {:?}, stun at 40 {:?}; from x {:.1}: {:?}", fl.damage, fl.pts.len(), fl.lands,
                 fl.stun.get(40), x, p);
    }
}

/// Where Zelda can stand for Din's Fire to reach the logged flights, by percent: reported, for choosing a Switch test's setup.
#[test]
#[ignore]
fn where_dins_reaches() {
    let flights = falcon::load();
    for ahead in [60.0f32, 78.0, 100.0, 125.0, 150.0, 175.0, 200.0] {
        let mut bands: BTreeMap<u32, (u32, u32)> = BTreeMap::new();
        for fl in &flights {
            let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
            let p = plan_dins(fl.falcon_x + ahead, 0.01, -1.0, &fl.target(), earliest);
            let e = bands.entry((fl.damage / 20.0) as u32 * 20).or_default();
            e.0 += 1;
            e.1 += p.map_or(false, |p| p.miss.is_none()) as u32;
        }
        println!("{ahead} ahead: {}", bands.iter().map(|(b, (n, ok))| format!("{b}%: {ok}/{n}")).collect::<Vec<_>>().join(", "));
    }
}

/// Mario's logged flights from the Din's Fire Return runs (sp-dins-high, Switch 1, 2026-11-13: Zelda 150 ahead, facing him), up to
/// the blast's hit, with the plan that was made and the box that landed: the sweet spot at 118%, and at 133% the sour spot where
/// the plan counted on the sweet spot with 1.14 units to spare. Replayed with Mario's hurtbox as the planner guesses it.
#[test]
fn dins_box_choice_on_logged_flights() {
    for line in include_str!("data/dins_flights.txt").lines().filter(|l| !l.trim().is_empty()) {
        let f: BTreeMap<&str, &str> = line.split_whitespace().filter_map(|kv| kv.split_once('=')).collect();
        let plan: BTreeMap<&str, i64> =
            f["plan"].split(',').filter_map(|kv| kv.split_once(':')).map(|(k, v)| (k, v.parse::<f32>().unwrap() as i64)).collect();
        let hit_on = plan["hit_on"] as usize;
        let pts: Vec<(f32, f32)> = f["pts"]
            .split(';')
            .take(hit_on)
            .map(|p| {
                let (x, y) = p.split_once(',').unwrap();
                (x.parse().unwrap(), y.parse().unwrap())
            })
            .collect();
        let target = Target { percent: f["percent"].parse().unwrap(), ..target(&pts) };
        let x: f32 = f["zelda_x"].parse().unwrap();
        let old = try_dins(x, 0.01, -1.0, &target, plan["press"] as u32, plan["age"] as u32, plan["steer"] as i8).expect("in time");
        let new = plan_dins(x, 0.01, -1.0, &target, 1).expect("a plan");
        println!("{}%: landed {}; the plan made then: {:?}", f["percent"], f["landed"], old);
        println!("   planned now: {:?}", new);
        // Where the sweet spot landed, its plan holds with the hurtbox smaller too; where it didn't, it doesn't, and the plan expects
        // the box that landed.
        assert_eq!(old.plan.deep, f["landed"] == "dins_sweet", "{}%", f["percent"]);
        assert_eq!(old.plan.id, if f["landed"] == "dins_sweet" { 0 } else { 1 }, "{}%: {:?}", f["percent"], old);
        // The plan chosen now is robust and deep whenever any timing is (cut at the hit, the replay leaves few).
        let any_deep = (1..=1 + SPECIAL_MAX_WAIT).any(|press| {
            (DEIN_YOUNGEST..=45).any(|age| {
                [0i8, 1, -1].iter().any(|&steer| {
                    try_dins(x, 0.01, -1.0, &target, press, age, steer).map_or(false, |p| p.miss.is_none() && p.plan.robust && p.plan.deep)
                })
            })
        });
        assert_eq!(new.miss.is_none() && new.plan.robust && new.plan.deep, any_deep, "{:?}", new);
    }
}

/// Two ways to hit a target with Din's Fire: one only good while the target's hurtbox is as large as guessed, one good either way.
/// The plan takes the one good either way, sooner or not.
#[test]
fn dins_prefers_a_box_that_holds() {
    // Hanging still where the blast of a 19-frame-old fireball, unsteered, has the target just inside its sweet spot as guessed.
    let (fwd, up) = dein_blast(19, 0).unwrap();
    let (scale, _) = dein_scale(19);
    let sweet = 3.5 * scale;
    // The target's guessed hurtbox (radius 4) reaches 0.5 inside the sweet spot; the core's (radius 3) doesn't.
    let path = still_target(fwd + sweet + 4.0 - 0.5, up - 5.5, 150);
    let t = target(&path);
    let first = try_dins(0.0, 0.0, 1.0, &t, 1, 19, 0).unwrap();
    assert!(first.miss.is_none() && !first.plan.deep, "{:?}", first);
    let p = plan_dins(0.0, 0.0, 1.0, &t, 1).unwrap();
    assert!(p.miss.is_none() && p.plan.robust && p.plan.deep, "{:?}", p);
}

#[test]
fn farores_warp_goes_where_the_switch_put_it() {
    // Each frame's move, logged (scenario 35): straight up 4.2, a full diagonal 2.97 each way, half tilt forward 3.109.
    let up = fw_warp((0, 127));
    assert!(near(up.0, 0.0, 1e-3) && near(up.1, 4.2, 1e-3), "{:?}", up);
    let diag = fw_warp((90, 90));
    assert!(near(diag.0, 2.97, 0.002) && near(diag.1, 2.97, 0.002), "{:?}", diag);
    let half = fw_warp((64, 0));
    assert!(near(half.0, 3.109, 0.002) && near(half.1, 0.0, 1e-3), "{:?}", half);
    // Under the stick's threshold it goes straight up at full speed.
    assert_eq!(fw_warp((0, 0)), (0.0, 4.2));
}

#[test]
fn farores_plan_reappears_beyond_a_target_above() {
    // You far to the right; the target hangs 30 ahead and 55 up. Farore's Wind has to reappear on its far side from you, near enough
    // for its boxes: the plan's warp goes up and back.
    let path = still_target(30.0, 55.0, 150);
    let t = Target { you_x: 300.0, ..target(&path) };
    let p = plan_farores(0.0, 0.0, 1.0, &t, 1, (-200.0, 200.0)).expect("a plan");
    assert!(p.miss.is_none(), "{:?}", p);
    let v = fw_warp(p.plan.stick);
    assert!(v.1 > 0.0 && 18.0 * v.0 < 30.0, "{:?} {:?}", p, v);
    assert!((p.plan.press_on + 35..=p.plan.press_on + 36).contains(&p.plan.hit_on), "{:?}", p);
    // With the floor ending just past her, no warp that far is planned.
    let p = plan_farores(0.0, 0.0, 1.0, &t, 1, (-15.0, 15.0)).expect("an attempt");
    assert!(p.miss.is_some(), "{:?}", p);
}

#[test]
fn nayru_plan_takes_a_target_next_to_her() {
    // The target hangs 6 ahead, 5 up, with you beyond it, from the start: the multi-hit would take it first, which the plan doesn't
    // want (it pulls the target in to her middle, so which way the last hit sends it isn't known).
    let path = still_target(6.0, 5.0, 150);
    let t = Target { you_x: 300.0, ..target(&path) };
    let p = plan_nayru(0.0, 0.0, 1.0, &t, 1).expect("an attempt");
    assert_eq!(p.miss, Some(Miss::WrongHitbox), "{:?}", p);
    // Getting there only once the multi-hit is over (far above it through offset 23): the last hit takes it, 5%, on its frame.
    let mut path = still_target(6.0, 5.0, 150);
    for p in path.iter_mut().take(23) {
        p.1 += 60.0;
    }
    let t = Target { you_x: 300.0, ..target(&path) };
    let p = plan_nayru(0.0, 0.0, 1.0, &t, 1).expect("a plan");
    assert!(p.miss.is_none() && p.plan.damage == 5.0, "{:?}", p);
    assert_eq!(p.plan.hit_on, p.plan.press_on + 26);
    // With you on the other side it would go the wrong way.
    let t = Target { you_x: -300.0, ..target(&path) };
    let p = plan_nayru(0.0, 0.0, 1.0, &t, 1).expect("an attempt");
    assert!(p.miss.is_some(), "{:?}", p);
}

/// Auto's reach on the logged flights: the forward air where it reaches, else the best special (`plan_best`), from 38 and 78 ahead.
/// Where the forward air reaches, Auto also weighs it against the specials (`auto_weighs_specials_against_a_reaching_aerial`).
#[test]
fn auto_with_specials_on_logged_flights() {
    use training_mod_partner::plan::{plan, Partner};
    use training_mod_partner::zelda::ZELDA_KIT;
    let flights = falcon::load();
    for ahead in [38.0f32, 78.0] {
        let (mut n, mut air, mut auto) = (0, 0, 0);
        let mut by: BTreeMap<String, u32> = BTreeMap::new();
        for fl in &flights {
            let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
            let x = fl.falcon_x + ahead;
            let t = fl.target();
            n += 1;
            if plan(&ZELDA_KIT, Partner::Standing { x, y: 0.01 }, -1.0, &t, earliest).map_or(false, |p| p.miss.is_none()) {
                air += 1;
                auto += 1;
                *by.entry("forward air".into()).or_default() += 1;
            } else if let Some(p) = plan_best(x, 0.01, -1.0, &t, earliest, (x - 250.0, x + 100.0), true).filter(|p| p.miss.is_none()) {
                auto += 1;
                *by.entry(format!("{:?}", p.plan.special)).or_default() += 1;
            }
        }
        println!("{ahead} ahead: {n} flights, the forward air reaches {air}, Auto with specials {auto}: {:?}", by);
        assert!(auto >= air);
    }
}

/// Auto's specials search on the logged flights, timed, and every plan it gives printed (`PLAN` lines), so a faster search can be
/// checked to give the same plans: `cargo test --release --test test_specials plan_best_cost -- --ignored --nocapture`.
#[test]
#[ignore]
fn plan_best_cost_on_logged_flights() {
    use std::time::Instant;
    let flights = falcon::load();
    let (mut total, mut slowest, mut runs) = (0f64, 0f64, 0u32);
    for ahead in [38.0f32, 78.0, 120.0] {
        for facing_you in [true, false] {
            for (i, fl) in flights.iter().enumerate() {
                let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
                let x = fl.falcon_x + ahead;
                let t = fl.target();
                let start = Instant::now();
                let p = plan_best(x, 0.01, -1.0, &t, earliest, (x - 250.0, x + 100.0), facing_you);
                let took = start.elapsed().as_secs_f64();
                total += took;
                slowest = slowest.max(took);
                runs += 1;
                println!("PLAN {ahead} {facing_you} {i} {:?}", p);
                println!("COST {:.3} ms {ahead} {facing_you} {i} {:?} {:?} hit_on={} robust={} deep={} margin={:.2} earliest={earliest} path={}",
                         took * 1e3, p.map(|p| p.plan.special), p.and_then(|p| p.miss), p.map_or(0, |p| p.plan.hit_on),
                         p.map_or(false, |p| p.plan.robust), p.map_or(false, |p| p.plan.deep), p.map_or(0.0, |p| p.plan.margin), t.path.len());
            }
        }
    }
    println!("TIME plan_best: {runs} searches, mean {:.3} ms, slowest {:.3} ms", total / runs as f64 * 1e3, slowest * 1e3);
}

/// Auto's most costly plan: the aerial search and every special's whole search, where nothing reaches (docs/PARTNER_SPECIALS.md,
/// "Planning time when nothing reaches"). From 38 to 200 ahead, facing you (all four specials searched): per logged flight,
/// whether anything reaches, and the time of both searches (the best of 5, to keep the PC's noise out). Per distance, the slowest
/// where nothing reaches against the slowest where the aerial misses and a special reaches. Ignored: it prints timings.
#[test]
#[ignore]
fn nothing_reaches_cost_on_logged_flights() {
    use std::time::Instant;
    use training_mod_partner::plan::{plan, Partner};
    use training_mod_partner::zelda::ZELDA_KIT;
    let flights = falcon::load();
    let best_of = |f: &mut dyn FnMut()| (0..5).map(|_| { let s = Instant::now(); f(); s.elapsed().as_secs_f64() }).fold(f64::MAX, f64::min);
    for ahead in [38.0f32, 58.0, 78.0, 100.0, 120.0, 150.0, 200.0] {
        let (mut none, mut slowest, mut slowest_air, mut slowest_sp) = (0, 0f64, 0f64, 0f64);
        let (mut special_only, mut slowest_special_only) = (0, 0f64);
        let mut worst = String::new();
        for (i, fl) in flights.iter().enumerate() {
            let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
            let x = fl.falcon_x + ahead;
            let t = fl.target();
            let air = plan(&ZELDA_KIT, Partner::Standing { x, y: 0.01 }, -1.0, &t, earliest);
            let air_s = best_of(&mut || { plan(&ZELDA_KIT, Partner::Standing { x, y: 0.01 }, -1.0, &t, earliest); });
            let sp = plan_best(x, 0.01, -1.0, &t, earliest, (x - 250.0, x + 100.0), true);
            let sp_s = best_of(&mut || { plan_best(x, 0.01, -1.0, &t, earliest, (x - 250.0, x + 100.0), true); });
            let air_reaches = air.map_or(false, |p| p.miss.is_none());
            let sp_reaches = sp.map_or(false, |p| p.miss.is_none());
            println!("NR {ahead} {i} {:.0}% air {} ({:.3} ms) special {:?} {} ({:.3} ms) lands {}",
                     fl.damage, if air_reaches { "reaches" } else { "misses" }, air_s * 1e3, sp.map(|p| p.plan.special),
                     if sp_reaches { "reaches" } else { "misses" }, sp_s * 1e3, t.path.len());
            if !air_reaches && !sp_reaches {
                none += 1;
                if air_s + sp_s > slowest {
                    worst = format!("flight {i} ({:.0}%, lands {}, miss {:?})", fl.damage, t.path.len(), air.and_then(|p| p.miss));
                }
                slowest = slowest.max(air_s + sp_s);
                slowest_air = slowest_air.max(air_s);
                slowest_sp = slowest_sp.max(sp_s);
            } else if !air_reaches {
                special_only += 1;
                slowest_special_only = slowest_special_only.max(air_s + sp_s);
            }
        }
        println!("{ahead} ahead: nothing reaches {none} of {}; slowest both {:.3} ms (aerial {:.3}, specials {:.3}), {worst}; \
                  aerial misses and a special reaches {special_only}, slowest {:.3} ms",
                 flights.len(), slowest * 1e3, slowest_air * 1e3, slowest_sp * 1e3, slowest_special_only * 1e3);
    }
}

/// A flight that never lands (Town and City, Switch 1, 2026-11-14: Mario flew off past the edge, so the predicted flight ran to the
/// prediction's 150 frames). Each logged flight from 100% up, its landing removed and its path carried on with its last speed
/// across and Mario's gravity to 150 frames, its hitstun counting down. For each: when its hitstun ends against when it lands
/// (as logged); and the time of the aerial and specials searches, as logged, never landing, and never landing cut at the end of
/// its hitstun. Ignored: it prints timings.
#[test]
#[ignore]
fn off_stage_flights_cost() {
    use std::time::Instant;
    use training_mod_partner::plan::{plan, Partner};
    use training_mod_partner::zelda::ZELDA_KIT;
    let flights = falcon::load();
    let best_of = |f: &mut dyn FnMut()| (0..5).map(|_| { let s = Instant::now(); f(); s.elapsed().as_secs_f64() }).fold(f64::MAX, f64::min);
    let stun_end = |stun: &[f32]| stun.iter().position(|&s| s <= 0.0);
    let mut after = 0;
    for fl in &flights {
        if let (Some(l), Some(e)) = (fl.lands, stun_end(&fl.stun)) {
            if e < l {
                after += 1;
            }
        }
    }
    println!("logged flights whose hitstun ends before they land: {} of {}", after, flights.len());
    for ahead in [38.0f32, 78.0] {
        let (mut t_land, mut t_off, mut t_cut) = ((0f64, 0f64), (0f64, 0f64), (0f64, 0f64));
        let mut n = 0;
        for (i, fl) in flights.iter().enumerate().filter(|(_, f)| f.damage >= 100.0) {
            let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
            let x = fl.falcon_x + ahead;
            // Never landing: carried on to 150 frames.
            let mut pts = fl.pts.clone();
            let mut stun = fl.stun.clone();
            let k = pts.len();
            let (mut vx, mut vy) = (pts[k - 1].0 - pts[k - 2].0, pts[k - 1].1 - pts[k - 2].1);
            while pts.len() < 150 {
                vy = (vy - 0.087).max(-1.5);
                vx *= 0.99;
                let (px, py) = *pts.last().unwrap();
                pts.push((px + vx, py + vy));
            }
            while stun.len() < 150 {
                let last = *stun.last().unwrap_or(&0.0);
                stun.push((last - 1.0).max(0.0));
            }
            let end = stun_end(&stun).unwrap_or(150).max(1);
            let landed = fl.target();
            let mut off = fl.target();
            off.path = &pts;
            off.stun = &stun;
            off.lands = None;
            let mut cut = off;
            cut.path = &pts[..end];
            cut.stun = &stun[..end];
            let shapes = vec![Some(mario_shape()); 150];
            let off_real = training_mod_partner::plan::Target { shapes: &shapes, ..off };
            let time = |t: &training_mod_partner::plan::Target| {
                let a = best_of(&mut || { plan(&ZELDA_KIT, Partner::Standing { x, y: 0.01 }, -1.0, t, earliest); });
                let s = best_of(&mut || { plan_best(x, 0.01, -1.0, t, earliest, (x - 250.0, x + 100.0), true); });
                (a, s)
            };
            let (a, b, c) = (time(&landed), time(&off), time(&cut));
            if i == 2 || i == 37 {
                // Each special alone, never landing: which search the time goes to.
                let f = (x - 250.0, x + 100.0);
                let each = [
                    ("farores", best_of(&mut || { plan_farores(x, 0.01, -1.0, &off, earliest, f); })),
                    ("nayru", best_of(&mut || { plan_nayru(x, 0.01, -1.0, &off, earliest); })),
                    ("dins", best_of(&mut || { plan_dins(x, 0.01, -1.0, &off, earliest); })),
                    ("phantom", best_of(&mut || { plan_phantom(x, 0.01, -1.0, &off, earliest); })),
                ];
                println!("EACH {ahead} {i}: {}", each.iter().map(|(n, t)| format!("{n} {:.3} ms", t * 1e3)).collect::<Vec<_>>().join(", "));
                let each = [
                    ("farores", best_of(&mut || { plan_farores(x, 0.01, -1.0, &off_real, earliest, f); })),
                    ("nayru", best_of(&mut || { plan_nayru(x, 0.01, -1.0, &off_real, earliest); })),
                    ("dins", best_of(&mut || { plan_dins(x, 0.01, -1.0, &off_real, earliest); })),
                    ("phantom", best_of(&mut || { plan_phantom(x, 0.01, -1.0, &off_real, earliest); })),
                ];
                println!("EACH-REAL {ahead} {i}: {}", each.iter().map(|(n, t)| format!("{n} {:.3} ms", t * 1e3)).collect::<Vec<_>>().join(", "));
                let a = best_of(&mut || { plan(&ZELDA_KIT, Partner::Standing { x, y: 0.01 }, -1.0, &off_real, earliest); });
                let sp = best_of(&mut || { plan_best(x, 0.01, -1.0, &off_real, earliest, f, true); });
                println!("REAL {ahead} {i}: aerial {:.3} ms, specials {:.3} ms", a * 1e3, sp * 1e3);
            }
            let reach = |t: &training_mod_partner::plan::Target| {
                let a = plan(&ZELDA_KIT, Partner::Standing { x, y: 0.01 }, -1.0, t, earliest).map_or(false, |p| p.miss.is_none());
                let s = plan_best(x, 0.01, -1.0, t, earliest, (x - 250.0, x + 100.0), true).map_or(false, |p| p.miss.is_none());
                (a, s)
            };
            println!("OFF {ahead} {i} {:.0}% lands {:?} stun ends {} | landed {:.3}+{:.3} ms {:?} | off {:.3}+{:.3} ms {:?} | cut {:.3}+{:.3} ms {:?}",
                     fl.damage, fl.lands, end, a.0 * 1e3, a.1 * 1e3, reach(&landed), b.0 * 1e3, b.1 * 1e3, reach(&off), c.0 * 1e3, c.1 * 1e3, reach(&cut));
            for (acc, v) in [(&mut t_land, a), (&mut t_off, b), (&mut t_cut, c)] {
                acc.0 = acc.0.max(v.0 + v.1);
                acc.1 += v.0 + v.1;
            }
            n += 1;
        }
        println!("{ahead} ahead, {n} flights from 100%: slowest (aerial + specials) landed {:.3} ms, never landing {:.3} ms, cut at hitstun {:.3} ms; \
                  mean {:.3}, {:.3}, {:.3}", t_land.0 * 1e3, t_off.0 * 1e3, t_cut.0 * 1e3, t_land.1 / n as f64 * 1e3, t_off.1 / n as f64 * 1e3, t_cut.1 / n as f64 * 1e3);
    }
}

/// Every special's plan on every logged flight, as logged and never landing (carried on to 150 frames as in
/// `off_stage_flights_cost`), from 38, 78, 120 and 150 ahead, facing you or not: `SAME` lines to compare two builds' searches
/// (a faster search must give the same plans). Ignored: it prints.
#[test]
#[ignore]
fn specials_plans_on_logged_and_off_stage_flights() {
    let flights = falcon::load();
    for fl in &flights {
        let mut pts = fl.pts.clone();
        let mut stun = fl.stun.clone();
        let k = pts.len();
        let (mut vx, mut vy) = (pts[k - 1].0 - pts[k - 2].0, pts[k - 1].1 - pts[k - 2].1);
        while pts.len() < 150 {
            vy = (vy - 0.087).max(-1.5);
            vx *= 0.99;
            let (px, py) = *pts.last().unwrap();
            pts.push((px + vx, py + vy));
        }
        while stun.len() < 150 {
            let last = *stun.last().unwrap_or(&0.0);
            stun.push((last - 1.0).max(0.0));
        }
        let mut off = fl.target();
        off.path = &pts;
        off.stun = &stun;
        off.lands = None;
        let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
        let shapes = vec![Some(mario_shape()); 150.max(fl.pts.len())];
        let logged_real = training_mod_partner::plan::Target { shapes: &shapes, ..fl.target() };
        let off_real = training_mod_partner::plan::Target { shapes: &shapes, ..off };
        for (kind, t) in [("logged", fl.target()), ("off", off), ("logged-real", logged_real), ("off-real", off_real)] {
            for ahead in [38.0f32, 78.0, 120.0, 150.0] {
                for facing_you in [true, false] {
                    let x = fl.falcon_x + ahead;
                    let f = (x - 250.0, x + 100.0);
                    let each = [
                        plan_farores(x, 0.01, -1.0, &t, earliest, f),
                        plan_nayru(x, 0.01, -1.0, &t, earliest),
                        plan_dins(x, 0.01, -1.0, &t, earliest),
                        plan_phantom(x, 0.01, -1.0, &t, earliest),
                        plan_best(x, 0.01, -1.0, &t, earliest, f, facing_you),
                    ];
                    for (n, p) in each.iter().enumerate() {
                        // A reaching plan in full; a miss by its kind only (how near a far miss came may differ).
                        let shown = match p {
                            Some(p) if p.miss.is_none() => format!("{:?}", p.plan),
                            Some(p) => format!("miss {:?}", core::mem::discriminant(p.miss.as_ref().unwrap())),
                            None => "none".to_string(),
                        };
                        println!("SAME {kind} {:.0}% {ahead} {facing_you} {n} {shown}", fl.damage);
                    }
                }
            }
        }
    }
}

/// Auto weighing every move on the logged flights: where the forward air reaches, how often a special is taken over it
/// (`plan_best_over`), which, and why (surer, or as sure and sooner); and how long the weighing takes.
#[test]
fn auto_weighs_specials_against_a_reaching_aerial() {
    use std::time::Instant;
    use training_mod_partner::plan::{plan, Partner};
    use training_mod_partner::zelda::ZELDA_KIT;
    let flights = falcon::load();
    let mut slowest = 0f64;
    for ahead in [38.0f32, 78.0] {
        let (mut reached, mut over) = (0, 0);
        let mut by: BTreeMap<String, u32> = BTreeMap::new();
        for (i, fl) in flights.iter().enumerate() {
            let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
            let x = fl.falcon_x + ahead;
            let t = fl.target();
            let Some(air) = plan(&ZELDA_KIT, Partner::Standing { x, y: 0.01 }, -1.0, &t, earliest).filter(|p| p.miss.is_none()) else {
                continue;
            };
            reached += 1;
            let start = Instant::now();
            let sp = plan_best_over(x, 0.01, -1.0, &t, earliest, (x - 250.0, x + 100.0), true, &air.plan);
            slowest = slowest.max(start.elapsed().as_secs_f64());
            if let Some(sp) = sp {
                over += 1;
                let (a, s) = (&air.plan, &sp.plan);
                assert!(over_air(s, a));
                let sure = |r: bool, d: bool| (r as u8 + d as u8, r as u8);
                let why = if sure(s.robust, s.deep) > sure(a.robust, a.deep) { "surer" } else { "sooner" };
                *by.entry(format!("{:?} {why}", s.special)).or_default() += 1;
                println!("  {ahead} ahead, flight {i} ({:.0}%): air hits on {} (robust {} deep {} margin {:.2}), {:?} on {} (robust {} deep {} margin {:.2})",
                         fl.damage, a.hit_on, a.robust, a.deep, a.margin, s.special, s.hit_on, s.robust, s.deep, s.margin);
            }
        }
        println!("{ahead} ahead: the forward air reaches {reached} of {}; a special is taken over it in {over}: {:?}", flights.len(), by);
    }
    println!("slowest weighing on this PC: {:.3} ms", slowest * 1e3);
}

/// A fall from 20 up, rising 0.8874 on offset 1 then falling with Zelda's gravity: as the specials pass's air items were (Switch 1,
/// 2026-11-12, scenario 35), their rise on the frame before the special 0.8874.
fn logged_fall() -> Vec<(f32, f32)> {
    let mut path = vec![(10.0, 20.0)];
    let (mut y, mut vy) = (20.0f32, 0.8874f32);
    while y > 0.0 && path.len() < 200 {
        y += vy;
        path.push((10.0, y));
        vy = (vy - 0.071).max(-1.35);
    }
    path.pop();
    path
}

/// Her moves in each special from the air, against the specials passes' logged moves (Switch 1, 13.0.5; rise before 0.8874): the
/// first frame as she'd have moved, then the special's own rise.
#[test]
fn specials_from_the_air_move_her_as_logged() {
    let path = logged_fall();
    let al = Aloft { path: &path, floor_y: 0.01 };
    let logged: [(Special, &[f32]); 3] = [
        (Special::NayrusLove, &[0.8164, 0.5234, 0.4755, 0.4275, 0.3794, 0.3315]),
        (Special::Phantom, &[0.8164, 0.4188, 0.3478, 0.2769, 0.2058, 0.1348]),
        (Special::DinsFire, &[0.8164, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, -0.012, -0.024, -0.036]),
    ];
    // Across, still: none, but Din's Fire's forward stick drifts her 0.065 on the first frame, then x 0.8 less 0.01 a frame
    // (dins_air.py, d-zelda to d4-zelda: 0.065, 0.042, 0.032, 0.022, 0.012, 0.002).
    let dins_across = [0.065, 0.042, 0.032, 0.022, 0.012, 0.002, 0.0];
    for (special, rises) in logged {
        let moves = air_moves(&al, special, 1, rises.len() as u32);
        assert_eq!(moves.len(), rises.len(), "{special:?}");
        for (k, (m, want)) in moves.iter().zip(rises.iter()).enumerate() {
            assert!((m.1 - want).abs() < 0.0002, "{special:?} frame {k}: {} against {want}", m.1);
            let across = if special == Special::DinsFire { dins_across.get(k).copied().unwrap_or(0.0) } else { 0.0 };
            assert!((m.0 - across).abs() < 0.0002, "{special:?} frame {k}: across {} against {across}", m.0);
        }
    }
    // Din's Fire through its status change on frame 24: -0.156, then her gravity (d2-zelda, dins_air_hold).
    let moves = air_moves(&al, Special::DinsFire, 1, 27);
    for (k, want) in [(24, -0.156), (25, -0.227), (26, -0.298)] {
        assert!((moves[k].1 - want).abs() < 0.0002, "Din's frame {k}: {}", moves[k].1);
    }
    // Farore's Wind's start: the first frame's rise halved, less 0.03 a frame (farores.py, exact on every air rep).
    let moves = air_moves(&al, Special::FaroresWind, 1, 17);
    for k in 1..17 {
        let want = 0.8164 / 2.0 - 0.03 * k as f32;
        assert!((moves[k].1 - want).abs() < 0.0002, "Farore's frame {k}: {}", moves[k].1);
    }
}

/// From the air, on the logged flights: Zelda at airborne frames 20 (rising), 30 (near the top) and 40 (falling) of a full hop from 38
/// and 78 ahead, facing you, still across. What each special reaches, against the same from standing, and the slowest search.
/// Ignored: it prints.
#[test]
#[ignore]
fn specials_from_the_air_on_logged_flights() {
    use std::time::Instant;
    use training_mod_partner::zelda::ZELDA_FULL_HOP;
    let flights = falcon::load();
    for ahead in [38.0f32, 78.0] {
        for from in [20usize, 30, 40] {
            let (mut reached, mut ground, mut slowest) = (BTreeMap::new(), 0, 0f64);
            for fl in &flights {
                let x = fl.falcon_x + ahead;
                let path: Vec<(f32, f32)> = ZELDA_FULL_HOP[from - 1..].iter().map(|&h| (x, 0.01 + h)).collect();
                let al = Aloft { path: &path, floor_y: 0.01 };
                let t = fl.target();
                let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
                let f = (x - 250.0, x + 100.0);
                let start = Instant::now();
                let p = plan_best_air(&al, -1.0, &t, earliest, f, true);
                slowest = slowest.max(start.elapsed().as_secs_f64());
                if let Some(p) = p.filter(|p| p.miss.is_none()) {
                    *reached.entry(format!("{:?}", p.plan.special)).or_insert(0) += 1;
                }
                if plan_best(x, 0.01, -1.0, &t, earliest, f, true).map_or(false, |p| p.miss.is_none()) {
                    ground += 1;
                }
            }
            println!("AIR {ahead} ahead, airborne frame {from}: reaches {:?} of {}; standing reaches {ground}; slowest {:.3} ms",
                     reached, flights.len(), slowest * 1e3);
        }
    }
}

/// Experiment: the aerial search on never-landing flights (as `off_stage_flights_cost`), whole, and cut where the target has fallen
/// below 30 under the floor (out of any jump's reach). Same plan? How much faster? Ignored: it prints.
#[test]
#[ignore]
fn aerial_cost_cut_below_the_stage() {
    use std::time::Instant;
    use training_mod_partner::plan::{plan, Partner};
    use training_mod_partner::zelda::ZELDA_KIT;
    let flights = falcon::load();
    let best_of = |f: &mut dyn FnMut()| (0..5).map(|_| { let s = Instant::now(); f(); s.elapsed().as_secs_f64() }).fold(f64::MAX, f64::min);
    for ahead in [38.0f32, 78.0] {
        for (i, fl) in flights.iter().enumerate().filter(|(_, f)| f.damage >= 100.0) {
            let earliest = (fl.move_start + 15).saturating_sub(fl.final_frame).max(1);
            let x = fl.falcon_x + ahead;
            let mut pts = fl.pts.clone();
            let mut stun = fl.stun.clone();
            let k = pts.len();
            let (mut vx, mut vy) = (pts[k - 1].0 - pts[k - 2].0, pts[k - 1].1 - pts[k - 2].1);
            while pts.len() < 150 {
                vy = (vy - 0.087).max(-1.5);
                vx *= 0.99;
                let (px, py) = *pts.last().unwrap();
                pts.push((px + vx, py + vy));
            }
            while stun.len() < 150 {
                let last = *stun.last().unwrap_or(&0.0);
                stun.push((last - 1.0).max(0.0));
            }
            let cut_at = pts.iter().position(|p| p.1 < -30.0).unwrap_or(pts.len());
            let mut off = fl.target();
            off.path = &pts;
            off.stun = &stun;
            off.lands = None;
            let mut cut = off;
            cut.path = &pts[..cut_at];
            cut.stun = &stun[..cut_at];
            let a = plan(&ZELDA_KIT, Partner::Standing { x, y: 0.01 }, -1.0, &off, earliest);
            let b = plan(&ZELDA_KIT, Partner::Standing { x, y: 0.01 }, -1.0, &cut, earliest);
            let same = format!("{:?}", a.map(|p| (p.plan, p.miss.is_none()))) == format!("{:?}", b.map(|p| (p.plan, p.miss.is_none())));
            let ta = best_of(&mut || { plan(&ZELDA_KIT, Partner::Standing { x, y: 0.01 }, -1.0, &off, earliest); });
            let tb = best_of(&mut || { plan(&ZELDA_KIT, Partner::Standing { x, y: 0.01 }, -1.0, &cut, earliest); });
            println!("CUT {ahead} {i} {:.0}%: below -30 from {cut_at}; whole {:.3} ms, cut {:.3} ms; same plan {same}; reaches {}",
                     fl.damage, ta * 1e3, tb * 1e3, a.map_or(false, |p| p.miss.is_none()));
        }
    }
}

/// A full hop drifting across at `speed` on the press frame (offset 1), then the stick let go (her air brake, 0.006 a frame), as the
/// moving specials pass's drifts were (Switch 1, 2026-11-14, scenario 43, `sm-zelda`).
fn drifting_fall(speed: f32) -> Vec<(f32, f32)> {
    let mut path = vec![(10.0, 20.0)];
    let (mut x, mut y, mut vx, mut vy) = (10.0f32, 20.0f32, speed, 0.8874f32);
    while y > 0.0 && path.len() < 200 {
        x += vx;
        y += vy;
        path.push((x, y));
        vx = (vx - 0.006).max(0.0);
        vy = (vy - 0.071).max(-1.35);
    }
    path.pop();
    path
}

/// Her moves across in each special with speed across, against `sm-zelda`'s logged ones: from a full hop drifting at 0.585 (Din's Fire
/// at 1.092, the air's top speed), and from a walk at 0.5004 (`moving_specials.py`).
#[test]
fn specials_with_speed_across_move_her_as_logged() {
    let air: [(Special, f32, &[f32]); 4] = [
        (Special::FaroresWind, 0.585, &[0.579, 0.3414, 0.3354, 0.3294, 0.3234]),
        (Special::NayrusLove, 0.585, &[0.579, 0.1387, 0.1328, 0.1267, 0.1208]),
        (Special::Phantom, 0.585, &[0.579, 0.4572, 0.4512, 0.4452, 0.4392]),
        (Special::DinsFire, 1.092, &[1.092, 0.8636, 0.8536, 0.8436, 0.8336]),
    ];
    for (special, speed, logged) in air {
        let path = drifting_fall(speed);
        let al = Aloft { path: &path, floor_y: 0.01 };
        let moves = air_moves(&al, special, 1, logged.len() as u32);
        for (k, (m, want)) in moves.iter().zip(logged.iter()).enumerate() {
            assert!((m.0 - want).abs() < 0.0002, "{special:?} from the air, frame {k}: {} against {want}", m.0);
        }
    }
    let walk: [(Special, &[f32]); 4] = [
        (Special::FaroresWind, &[0.3845, 0.2685, 0.1525, 0.0364, 0.0]),
        (Special::NayrusLove, &[0.3845, 0.2685, 0.1525, 0.0364, 0.0]),
        (Special::Phantom, &[0.3845, 0.1916, 0.0756, 0.0, 0.0]),
        (Special::DinsFire, &[0.5718, 0.4557, 0.3397, 0.2238]),
    ];
    for (special, logged) in walk {
        let moves = ground_moves(special, 0.5004, 1, logged.len() as u32);
        for (k, (m, want)) in moves.iter().zip(logged.iter()).enumerate() {
            assert!((m - want).abs() < 0.0002, "{special:?} from a walk, frame {k}: {m} against {want}");
        }
    }
    // Standing, nothing moves her.
    assert!(ground_moves(Special::DinsFire, 0.0, 1, 10).iter().all(|&m| m == 0.0));
}
