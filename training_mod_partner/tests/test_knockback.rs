//! Launches logged on Switch 1 (13.0.5) against `knockback`, which computes them from the game's files before they happen.
//! `tests/data/launches.txt` is written by SSBU Reversing Agent `.lab/partner/hurtfiles/kb_cast.py --out` from the drill logs:
//! each line is a hit's values (from the attacker's script), the game state it needs, and what the game set.

use std::collections::BTreeMap;

use training_mod_partner::knockback::{self, di, hitlag_end_from_hit, launch, launch_at_hitlag_end, HitBox, HitState, Lr, DI_FAN};
use training_mod_partner::predict::{predict, Launch, JOSTLE_FAST_BRAKE, JOSTLE_LIMIT};

struct Logged {
    n: usize,
    fields: BTreeMap<String, String>,
}

impl Logged {
    fn f(&self, k: &str) -> f32 {
        self.fields[k].parse().unwrap_or_else(|_| panic!("{k}: {}", self.fields[k]))
    }
    fn get(&self, k: &str) -> Option<f32> {
        self.fields.get(k).map(|v| v.parse().unwrap())
    }
    fn hit_box(&self) -> HitBox {
        let lr = match self.fields["lr"].as_str() {
            "B" => Lr::Back,
            "POS" => Lr::Position,
            _ => Lr::Forward,
        };
        HitBox { damage: self.f("damage"), angle: self.f("angle") as u32, kbg: self.f("kbg"), fkb: self.f("fkb"), bkb: self.f("bkb"), lr }
    }
    fn state(&self) -> HitState {
        HitState {
            percent_after: self.f("after"),
            stale: self.f("stale"),
            attacker_percent: self.f("attacker"),
            grounded: self.fields["grounded"] == "1",
        }
    }
    fn target(&self) -> knockback::Target {
        knockback::target(&self.fields["target"]).unwrap()
    }
    fn start(&self) -> knockback::LaunchStart {
        let b = self.hit_box();
        launch(&b, &self.state(), &self.target(), b.direction(self.f("attacker_lr"), self.f("dx")))
    }
    /// The DI the turn showed, as a stick: out and in are along the launch's x.
    fn stick(&self) -> Option<(f32, f32)> {
        let out = if self.f("vx") > 0.0 { 1.0 } else { -1.0 };
        Some(match self.fields.get("di")?.as_str() {
            "out" => (out, 0.0),
            "in" => (-out, 0.0),
            "up" => (0.0, 1.0),
            "down" => (0.0, -1.0),
            _ => (0.0, 0.0),
        })
    }
    fn points(&self) -> Vec<(f32, f32)> {
        self.fields.get("pts").map_or(vec![], |p| {
            p.split(';')
                .filter(|s| !s.is_empty())
                .map(|s| {
                    let (x, y) = s.split_once(',').unwrap();
                    (x.parse().unwrap(), y.parse().unwrap())
                })
                .collect()
        })
    }
}

fn load() -> Vec<Logged> {
    include_str!("data/launches.txt")
        .lines()
        .filter(|l| !l.trim().is_empty() && !l.starts_with('#'))
        .map(|line| {
            let fields: BTreeMap<String, String> =
                line.split_whitespace().filter_map(|kv| kv.split_once('=')).map(|(k, v)| (k.to_string(), v.to_string())).collect();
            Logged { n: fields["n"].parse().unwrap(), fields }
        })
        .collect()
}

#[test]
fn every_logged_launch_comes_from_the_files() {
    let all = load();
    let total: usize = all.iter().map(|l| l.n).sum();
    assert!(total >= 1700, "{total} launches");
    let mut worst = BTreeMap::<&str, f32>::new();
    let mut by_target = BTreeMap::<String, usize>::new();
    let mut di_checked = 0;
    for l in &all {
        let s = l.start();
        let mut note = |k: &'static str, v: f32| {
            let w = worst.entry(k).or_insert(0.0);
            *w = w.max(v);
        };
        note("launch", (s.vx - l.f("vx")).abs().max((s.vy - l.f("vy")).abs()));
        note("hitstun", (s.hitstun - l.f("hitstun")).abs());
        note("speed_up", (s.speed_up_max - l.f("speed_up")).abs());
        if let (Some(g), Some(cap)) = (l.get("gravity"), l.get("cap")) {
            note("gravity", (s.gravity - g).abs());
            note("cap", (s.fall_cap - cap).abs());
        }
        if let (Some((sx, sy)), Some(mag)) = (l.stick(), l.get("di_mag")) {
            // DI turns the launch between the first and second frame out of hitlag, which also loses the decay x the speed-up factor.
            let (dx, dy) = di(s.vx, s.vy, sx, sy);
            let sp = (dx * dx + dy * dy).sqrt();
            let k = (sp - knockback::COMMON.damage_air_brake * mag) / sp;
            note("di", (dx * k - l.f("di_vx")).abs().max((dy * k - l.f("di_vy")).abs()));
            di_checked += l.n;
        }
        *by_target.entry(l.fields["target"].clone()).or_default() += l.n;
    }
    println!("{total} launches ({by_target:?}), {di_checked} with DI; worst: {worst:?}");
    assert!(worst["launch"] < 1e-3, "{worst:?}");
    assert!(worst["di"] < 1e-3, "{worst:?}");
    assert_eq!(worst["hitstun"], 0.0, "{worst:?}");
    assert!(worst["speed_up"] < 1e-4 && worst["gravity"] < 1e-5 && worst["cap"] < 1e-5, "{worst:?}");
}

fn percentile(mut v: Vec<f32>, p: f32) -> f32 {
    v.sort_by(|a, b| a.partial_cmp(b).unwrap());
    v[((v.len() - 1) as f32 * p) as usize]
}

#[test]
fn flights_predicted_from_the_hit_follow_the_logged_ones() {
    // From the first frame out of hitlag, with the launch, hitstun, gravity and speed-up all computed from the files and the DI
    // the turn showed: where the target is 20 frames on, against the log. Only flights logged that long (the step 4 runs; the
    // return runs end soon after the hit).
    //
    // Jostle (the push off an overlapping attacker) isn't from the files yet, so each flight is also run with the jostle the mod
    // read on the frame the launch was final, carried back one frame (jostle_step's fast drop), to show what's left without it.
    let mut at20 = BTreeMap::<String, (Vec<f32>, Vec<f32>)>::new();
    for l in load() {
        let pts = l.points();
        if pts.len() < 20 {
            continue;
        }
        let t = l.target();
        let start = launch_at_hitlag_end(&l.start(), l.f("x"), l.f("y"), l.stick(), &t);
        let back = |v: f32| if v.abs() >= JOSTLE_LIMIT { (v.abs() + JOSTLE_FAST_BRAKE).copysign(v) } else { v };
        let jostled = Launch {
            jostle_x: back(l.get("jostle_x").unwrap_or(0.0)),
            jostle_y: back(l.get("jostle_y").unwrap_or(0.0)),
            jostle_parts: None,
            ..start
        };
        let (x, y) = pts[19];
        let err = |launch: &Launch| {
            let p = predict(launch, 20, |_, _| None).frames[19];
            ((p.x - x).powi(2) + (p.y - y).powi(2)).sqrt()
        };
        let (without, with) = (err(&start), err(&jostled));
        let e = at20.entry(l.fields["move"].clone()).or_default();
        for _ in 0..l.n {
            e.0.push(without);
            e.1.push(with);
        }
    }
    assert!(!at20.is_empty());
    for (kind, (without, with)) in &at20 {
        let stats = |v: &Vec<f32>| (percentile(v.clone(), 0.5), percentile(v.clone(), 0.95), percentile(v.clone(), 1.0));
        let (m0, p0, w0) = stats(without);
        let (m1, p1, w1) = stats(with);
        println!(
            "{kind}: {} flights, +20 median / p95 / worst: from the files {m0:.3} / {p0:.3} / {w0:.3}, with the logged jostle \
             {m1:.3} / {p1:.3} / {w1:.3}",
            without.len()
        );
        // The step 4 pass rules (median at most 1, 95th percentile at most 3), with the jostle given.
        assert!(m1 <= 1.0 && p1 <= 3.0, "{kind}: {m1} {p1}");
    }
}

#[test]
fn the_di_fan_from_the_hit_holds_the_logged_flight() {
    // What the mod does on the hit: start from the game's own values then (the launch before DI, hitstun, speed-up, gravity and
    // cap, here the logged ones), predict a flight for each stick of DI_FAN, and wait for the DI to show which. The logged DI is
    // always one of the fan's, so its flight should be as close as a flight predicted after DI; the fan's width is how far apart
    // the DI choices end up.
    let back = |v: f32| if v.abs() >= JOSTLE_LIMIT { (v.abs() + JOSTLE_FAST_BRAKE).copysign(v) } else { v };
    let (mut best, mut width) = (BTreeMap::<String, Vec<f32>>::new(), BTreeMap::<String, Vec<f32>>::new());
    for l in load() {
        let pts = l.points();
        if pts.len() < 20 {
            continue;
        }
        let t = l.target();
        let computed = l.start();
        let on_hit = Launch {
            x: l.f("x"),
            y: l.f("y"),
            launch_x: l.f("vx"),
            launch_y: l.f("vy"),
            fall: 0.0,
            gravity: l.get("gravity").unwrap_or(computed.gravity),
            fall_cap: l.get("cap").unwrap_or(computed.fall_cap),
            ease: t.air_brake_y,
            gravity_after: t.air_accel_y,
            fall_cap_after: t.air_speed_y_stable,
            speed_up: 0.0,
            speed_up_max: l.f("speed_up"),
            hitstun: l.f("hitstun"),
            hitstun_left: l.f("hitstun"),
            jostle_x: back(l.get("jostle_x").unwrap_or(0.0)),
            jostle_y: back(l.get("jostle_y").unwrap_or(0.0)),
            jostle_parts: None,
        };
        let at20: Vec<(f32, f32)> = DI_FAN
            .iter()
            .map(|&stick| {
                let p = predict(&hitlag_end_from_hit(&on_hit, stick), 20, |_, _| None).frames[19];
                (p.x, p.y)
            })
            .collect();
        let (x, y) = pts[19];
        let nearest = at20.iter().map(|p| ((p.0 - x).powi(2) + (p.1 - y).powi(2)).sqrt()).fold(f32::MAX, f32::min);
        let wide = at20.iter().flat_map(|a| at20.iter().map(move |b| ((a.0 - b.0).powi(2) + (a.1 - b.1).powi(2)).sqrt())).fold(0.0, f32::max);
        let kind = l.fields["move"].clone();
        for _ in 0..l.n {
            best.entry(kind.clone()).or_default().push(nearest);
            width.entry(kind.clone()).or_default().push(wide);
        }
    }
    for (kind, errs) in &best {
        let (m, p95) = (percentile(errs.clone(), 0.5), percentile(errs.clone(), 0.95));
        let w = &width[kind];
        println!(
            "{kind}: {} flights; the fan's nearest at +20: median {m:.3}, p95 {p95:.3}; its width at +20: median {:.1}, largest {:.1}",
            errs.len(),
            percentile(w.clone(), 0.5),
            percentile(w.clone(), 1.0)
        );
        assert!(m <= 1.0 && p95 <= 3.0, "{kind}: {m} {p95}");
    }
}
