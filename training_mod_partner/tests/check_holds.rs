//! Offline hold audit. LOGS (or REPLAY_DIR), KINDS, KIT_DIR required; TRACE=1 prints every integrated frame.
//! Uses the supplied kits, never built-in replacements. Box IDs are inverse-inferred by
//! damage, attack frame and closest launch angle, NOT proven collision winners. Ambiguity is printed.
use std::{collections::BTreeMap, fs};
use training_mod_partner::{
    kit::{FighterKit, GroundMove},
    plan::{hold_launch, hold_stun},
    predict::LAUNCH_DECAY,
};
fn kv(s: &str) -> BTreeMap<&str, &str> {
    s.split_whitespace()
        .filter_map(|w| w.split_once('='))
        .collect()
}
fn n(m: &BTreeMap<&str, &str>, k: &str) -> f32 {
    m.get(k).and_then(|v| v.parse().ok()).unwrap_or(0.)
}
#[derive(Clone, Copy, Default)]
struct F {
    f: u32,
    x: f32,
    y: f32,
    lx: f32,
    ly: f32,
    d: f32,
    lr: f32,
    stop: bool,
    s: i32,
    rf: f32,
    g: f32,
    gy: f32,
    mask: u64,
}
fn frame(l: &str) -> F {
    let m = kv(l);
    F {
        f: n(&m, "f") as u32,
        x: n(&m, "x"),
        y: n(&m, "y"),
        lx: n(&m, "lx"),
        ly: n(&m, "ly"),
        d: n(&m, "d"),
        lr: n(&m, "lr"),
        stop: n(&m, "stop") != 0.,
        s: n(&m, "s") as i32,
        rf: n(&m, "rfl"),
        g: n(&m, "g"),
        gy: n(&m, "gy"),
        mask: u64::from_str_radix(m.get("h").unwrap_or(&"0").trim_start_matches("0x"), 16)
            .unwrap_or(0),
    }
}
#[derive(Default)]
struct Stat {
    n: usize,
    sum: f32,
    max: f32,
}
impl Stat {
    fn add(&mut self, v: f32) {
        self.n += 1;
        self.sum += v;
        self.max = self.max.max(v)
    }
    fn show(&self) -> String {
        if self.n == 0 {
            "NA".into()
        } else {
            format!(
                "{:.3}/{:.3}({})",
                self.sum / self.n as f32,
                self.max,
                self.n
            )
        }
    }
}
#[derive(Default)]
struct Group {
    reps: usize,
    speed: Stat,
    angle: Stat,
    stun: Stat,
    pos: Stat,
    end: Stat,
    decay: Stat,
    grav: Stat,
    censored: usize,
    auto: usize,
    unmatched: usize,
}
fn angle(a: (f32, f32), b: (f32, f32)) -> f32 {
    ((a.1.atan2(a.0) - b.1.atan2(b.0)).to_degrees() + 180.)
        .rem_euclid(360.)
        .sub(180.)
        .abs()
}
use std::ops::Sub;
#[test]
#[ignore]
fn check_holds() {
    let root = std::env::var("LOGS")
        .or_else(|_| std::env::var("REPLAY_DIR"))
        .expect("LOGS or REPLAY_DIR");
    let kits = std::env::var("KIT_DIR").expect("KIT_DIR");
    let kinds: BTreeMap<String, i32> = fs::read_to_string(std::env::var("KINDS").expect("KINDS"))
        .unwrap()
        .lines()
        .filter_map(|s| {
            let mut w = s.split_whitespace();
            Some((w.nth(1)?.into(), s.split_whitespace().next()?.parse().ok()?))
        })
        .collect();
    let mut groups: BTreeMap<String, Group> = BTreeMap::new();
    let mut runs: Vec<_> = fs::read_dir(root)
        .unwrap()
        .map(|e| e.unwrap().path())
        .collect();
    runs.sort();
    let mut total = 0;
    let mut found = 0;
    for run in runs {
        let name = run.file_name().unwrap().to_string_lossy();
        let names: Vec<_> = name.split('-').collect();
        if names.len() != 3 {
            continue;
        }
        let Some(kind) = kinds.get(names[1]) else {
            continue;
        };
        let fk =
            FighterKit::parse(&fs::read_to_string(format!("{kits}/{kind}.kit")).unwrap()).unwrap();
        let Ok(log) = fs::read_to_string(run.join("out/partner_reps.log")) else {
            continue;
        };
        for block in log.split("REP ").skip(1) {
            let r = kv(block.lines().next().unwrap());
            if n(&r, "multi_hits") <= 0. || r.get("ground_plan") == Some(&"none") {
                continue;
            }
            let Some(mv) = r.get("ground").and_then(|s| GroundMove::parse(s)) else {
                continue;
            };
            total += 1;
            let p: Vec<f32> = r["ground_plan"]
                .split(',')
                .map(|s| s.parse().unwrap())
                .collect();
            let start = n(&r, "attack_seen") as u32;
            if start == 0 {
                continue;
            }
            let wanted = p[7] as u32;
            let ts: BTreeMap<u32, F> = block
                .lines()
                .filter(|l| l.starts_with("f=") && l.contains(" e=1 "))
                .map(|l| {
                    let f = frame(l);
                    (f.f, f)
                })
                .collect();
            let ps: BTreeMap<u32, F> = block
                .lines()
                .filter(|l| l.starts_with("f=") && l.contains(" e=2 "))
                .map(|l| {
                    let f = frame(l);
                    (f.f, f)
                })
                .collect();
            let attack = fk.ground_attack(
                fk.ground_hits_of(mv)
                    .max_by(|a, b| a.wanted_from.total_cmp(&b.wanted_from))
                    .unwrap(),
            );
            // Attacker stop is always zero here, and electric hits can freeze only the
            // attacker. Recover its pause from the observed end of each active window
            // against the kit's end, assigning that excess to the hit's hitlag.
            let mut clock = BTreeMap::new();
            let mut frozen = 0;
            let mut pause_until = 0;
            for (&f, t) in ts.range(start..) {
                if f <= pause_until {
                    frozen += 1;
                }
                let k = f - start + 1 - frozen;
                clock.insert(f, k);
                if ts.get(&(f - 1)).map_or(false, |p| t.d > p.d + 0.05) {
                    let mut last = k;
                    while attack.boxes.iter().any(|b| b.frame == last + 1) {
                        last += 1;
                    }
                    if let Some((&clear, _)) = ps.range(f..).find(|(_, p)| p.mask == 0) {
                        let pause = clear.saturating_sub(f + last.saturating_sub(k) + 1);
                        pause_until = f + pause;
                    }
                }
            }
            let endpoint = clock.iter().find(|(_, k)| **k >= wanted).map(|(f, _)| *f);
            let hit = n(&r, "hit") as i64;
            let events: Vec<_> = ts
                .values()
                .filter(|t| {
                    t.f >= start
                        && (hit < 0 || (t.f as i64) < hit)
                        && ts.get(&(t.f - 1)).map_or(false, |prev| t.d > prev.d + 0.05)
                })
                .copied()
                .collect();
            let key = format!(
                "{} {} {}",
                names[1],
                mv.name(),
                if r["reason"] == "hit" { "hit" } else { "miss" }
            );
            let g = groups.entry(key.clone()).or_default();
            g.reps += 1;
            for (ei, t) in events.iter().enumerate() {
                found += 1;
                let prev = ts[&(t.f - 1)];
                let Some(part) = ps.get(&t.f) else {
                    g.unmatched += 1;
                    continue;
                };
                let k = clock[&t.f];
                let damage = t.d - prev.d;
                let mut candidates = Vec::new();
                for b in attack
                    .boxes
                    .iter()
                    .filter(|b| b.frame == k && (b.damage * 1.05 - damage).abs() < 0.08)
                {
                    if let Some(h) = attack
                        .holds
                        .iter()
                        .find(|h| h.frame == b.frame && h.id == b.id)
                    {
                        candidates.push((b, h));
                    }
                }
                if candidates.is_empty() {
                    g.unmatched += 1;
                    println!(
                        "UNMATCHED {name} rep={} f={} k={k} dmg={damage:.2}",
                        r["rep"], t.f
                    );
                    continue;
                }
                // Inverse angle identification is deliberately separate from speed: never fit speed to the measurement.
                candidates.sort_by(|(a, ha), (b, hb)| {
                    let score = |b, h| {
                        hold_launch(b, h, part.lr, t.x - part.x, prev.d, n(&r, "weight"))
                            .map_or(999., |v| angle(v, (t.lx, t.ly)))
                    };
                    score(a, ha).total_cmp(&score(b, hb))
                });
                let (mut b, mut h) = candidates[0];
                // An ordinary angle that disagrees with the measured direction
                // does not rule out the autolink box on the same frame.
                if hold_launch(b, h, part.lr, t.x - part.x, prev.d, n(&r, "weight"))
                    .map_or(false, |v| angle(v, (t.lx, t.ly)) > 3.)
                {
                    if let Some(&(ab, ah)) = candidates
                        .iter()
                        .find(|(_, h)| (363..=368).contains(&h.angle))
                    {
                        b = ab;
                        h = ah;
                    }
                }
                let stun = hold_stun(b, h, prev.d, n(&r, "weight"));
                g.stun.add((stun.floor() - t.rf).abs());
                let release = ts
                    .range(t.f..)
                    .find(|(_, f)| !f.stop)
                    .map(|(f, _)| *f)
                    .unwrap_or(t.f);
                let until = events.get(ei + 1).map(|f| f.f - 1).unwrap_or_else(|| {
                    endpoint
                        .unwrap_or(*ts.keys().last().unwrap())
                        .min(if hit > 0 { hit as u32 } else { u32::MAX })
                });
                let observed = ts
                    .range(release..=until.max(release))
                    .take_while(|(_, f)| f.s == t.s)
                    .filter(|(_, f)| !f.stop)
                    .count();
                let speed = hold_launch(b, h, part.lr, t.x - part.x, prev.d, n(&r, "weight"));
                println!("HOLD {name} rep={} f={} k={k} id={} candidates={} angle={} fkb={} damage={damage:.2} stop={} stun={stun:.2}/{} status_span={}{} launch={:?}/{:.4},{:.4}",r["rep"],t.f,b.id,candidates.len(),h.angle,h.fkb,release-t.f,t.rf,observed,if ts.get(&until).map_or(true,|f|f.s==t.s){"+censored"}else{""},speed,t.lx,t.ly);
                let launched = ts.get(&release).unwrap_or(t);
                println!(
                    "RELEASE {name} rep={} f={release} launch={:.4},{:.4}",
                    r["rep"], launched.lx, launched.ly
                );
                let (mut vx, mut vy) = speed.unwrap_or((0., 0.));
                if speed.is_some() {
                    g.speed
                        .add((vx.hypot(vy) - launched.lx.hypot(launched.ly)).abs());
                    g.angle.add(angle((vx, vy), (launched.lx, launched.ly)));
                } else {
                    g.auto += 1;
                }
                let (mut x, mut y, mut fall) = (t.x, t.y, 0f32);
                if speed.is_none() {
                    let hurt = training_mod_partner::plan::DEFAULT_HURT;
                    x = part.x + part.lr * (b.forward + b.to.0 / 2.);
                    y = part.y + b.up + b.to.1 / 2. - (hurt.low + hurt.high) / 2.;
                }
                // Integration is the held scalar recurrence, with observed hold resets (not a collision replay).
                // OLD_ORDER selects the original move-before-decay implementation.
                let old = std::env::var_os("OLD_ORDER").is_some();
                for f in release + 1..=until {
                    let Some(now) = ts.get(&f) else { continue };
                    // On the damage-jump frame movement has already occurred;
                    // the subsequent stopped frames do not move.
                    if now.stop && ts.get(&(f - 1)).map_or(true, |p| p.d == now.d) {
                        if std::env::var_os("TRACE").is_some() {
                            println!("FRAME {name} rep={} hold={} f={f} hitlag model={x:.3},{y:.3} actual={:.3},{:.3}",r["rep"],t.f,now.x,now.y);
                        }
                        continue;
                    }
                    let decay = |vx: &mut f32, vy: &mut f32| {
                        let v = vx.hypot(*vy);
                        let scale = if v > 0. {
                            (v - LAUNCH_DECAY).max(0.) / v
                        } else {
                            0.
                        };
                        *vx *= scale;
                        *vy *= scale;
                    };
                    if speed.is_none() {
                        if let (Some(a), Some(b)) = (ps.get(&(f - 1)), ps.get(&f)) {
                            x += b.x - a.x;
                            y += b.y - a.y;
                        }
                    } else {
                        if !old {
                            decay(&mut vx, &mut vy)
                        }
                        fall = (fall + t.g).min(3.);
                        x += vx;
                        y += vy - fall;
                        if old {
                            decay(&mut vx, &mut vy)
                        }
                    }
                    let err = (x - now.x).hypot(y - now.y);
                    g.pos.add(err);
                    if Some(f) == endpoint {
                        g.end.add(err)
                    }
                    if let Some(before) = ts.get(&(f - 1)).filter(|before| before.d == now.d) {
                        g.decay.add(
                            (before.lx.hypot(before.ly) - now.lx.hypot(now.ly) - LAUNCH_DECAY)
                                .abs(),
                        );
                        g.grav.add(((now.gy - before.gy) + t.g).abs());
                    }
                    if std::env::var_os("TRACE").is_some() {
                        println!("FRAME {name} rep={} hold={} f={f} k={} model={x:.3},{y:.3} actual={:.3},{:.3} err={err:.3}",r["rep"],t.f,clock.get(&f).unwrap_or(&0),now.x,now.y)
                    }
                }
                if endpoint.is_none() {
                    g.censored += 1
                }
            }
        }
    }
    println!(
        "SUMMARY mean/worst(n); speed units/frame; angle degrees; stun frames; position units"
    );
    for (key, g) in groups {
        println!("{key}: reps={} speed={} angle={} stun={} path={} endpoint={} decay={} gravity={} endpoint_censored={} autolink={} unmatched={}",g.reps,g.speed.show(),g.angle.show(),g.stun.show(),g.pos.show(),g.end.show(),g.decay.show(),g.grav.show(),g.censored,g.auto,g.unmatched)
    }
    println!("COVERAGE planned reps={total} damage events={found}");
    assert!(total > 0 && found > 0, "no qualifying data");
}

#[test]
fn a_persistent_hold_does_not_reset_the_launch_each_frame() {
    use training_mod_partner::{
        knockback::Lr,
        plan::*,
        zelda::{ZELDA_FULL_HOP, ZELDA_KIT},
    };
    let b = Hitbox {
        frame: 6,
        id: 1,
        forward: -4.,
        up: 8.,
        radius: 30.,
        damage: 1.,
        kbg: 100.,
        bkb: 0.,
        to: (0., 0.),
        depth: (0., 0.),
    };
    let last = Hitbox {
        frame: 12,
        id: 0,
        forward: 0.,
        up: 8.,
        radius: 7.,
        damage: 5.,
        kbg: 130.,
        bkb: 35.,
        ..b
    };
    let h = Hold {
        frame: 6,
        id: 1,
        fkb: 30.,
        angle: 90,
        lr: Lr::Forward,
    };
    let short = [b, last];
    let long = [b, Hitbox { frame: 7, ..b }, Hitbox { frame: 8, ..b }, last];
    let hs = [h];
    let hl = [h, Hold { frame: 7, ..h }, Hold { frame: 8, ..h }];
    let separate = [b, Hitbox { frame: 8, ..b }, last];
    let separate_holds = [h, Hold { frame: 8, ..h }];
    let mut rearmed = false;
    for x in [-6., 0., 6.] {
        for y in [-12., -6., 0., 6., 12.] {
            let path = vec![(x, ZELDA_FULL_HOP[12] + y); 80];
            let t = Target {
                path: &path,
                lands: None,
                you_x: -100.,
                stun: &[],
                percent: 40.,
                weight: 98.,
                gravity: 0.08,
                shapes: &[],
                hurt: DEFAULT_HURT,
                grow: 0.,
                jostle: &[],
            };
            let run = |boxes, holds| {
                let attack = Move {
                    boxes,
                    holds,
                    wanted_from: 4.,
                    wanted_below: 10.,
                    sends: Sends::Up,
                    root_up: &[],
                    root_along: &[],
                    chosen: &[],
                    through: false,
                };
                let kit = Kit {
                    attack,
                    drift: Drift {
                        accel: 0.,
                        max: 0.,
                        brake: 0.,
                    },
                    allow: Jumps::Full,
                    ..ZELDA_KIT
                };
                plan(&kit, Partner::Standing { x: 0., y: 0. }, 1., &t, 1).unwrap()
            };
            let a = run(&short, &hs);
            let b = run(&long, &hl);
            let c = run(&separate, &separate_holds);
            rearmed |= c.miss != a.miss
                || c.plan.attack_on != a.plan.attack_on
                || (c.plan.margin - a.plan.margin).abs() > 1e-6;

            assert_eq!(a.miss, b.miss);
            assert_eq!(a.plan.hit_frame, b.plan.hit_frame);
            assert_eq!(a.plan.attack_on, b.plan.attack_on);
            assert!(
                (a.plan.margin - b.plan.margin).abs() < 1e-6,
                "single={a:?} persistent={b:?}"
            );
        }
    }
    assert!(rearmed, "a new window must still be able to launch again");
}
