//! LOGS=<run directory> HURT_DIR=<hurt directory> KIT_DIR=<kit directory>
//! KINDS=<kinds.txt> [PAIR=<name substring>]
//! cargo test --offline --release -j 4 --test check_boxes -- --include-ignored --nocapture
use std::collections::BTreeMap;
use training_mod_partner::hurtdata::FighterHurt;
use training_mod_partner::kit::{FighterKit, GroundMove, FRESH_DAMAGE};
use training_mod_partner::plan::{bound, Capsule, Target, DEFAULT_HURT};
fn kv(line: &str) -> BTreeMap<&str, &str> {
    line.split_whitespace()
        .filter_map(|t| t.split_once('='))
        .collect()
}

struct Flight {
    path: Vec<(f32, f32)>,
    stun: Vec<f32>,
    lands: Option<usize>,
    percent: f32,
    weight: f32,
    gravity: f32,
    shapes: Vec<Option<Vec<Capsule>>>,
    jostle: Vec<Option<[f32; 4]>>,
}

fn flight(
    pt: &str,
    hurt_dir: &str,
    files: &mut BTreeMap<i32, Option<FighterHurt>>,
) -> Option<Flight> {
    let m = kv(pt);
    if m.get("file") != Some(&"1") {
        return None;
    }
    let kind: i32 = m["kind"].parse().ok()?;
    let file = files
        .entry(kind)
        .or_insert_with(|| {
            FighterHurt::built_in(kind).or_else(|| {
                FighterHurt::parse(&std::fs::read(format!("{hurt_dir}/{kind}.bin")).ok()?)
                    .filter(|f| f.kind == kind)
            })
        })
        .as_ref()?;
    let motion = u64::from_str_radix(m["motion"].trim_start_matches("0x"), 16).ok()?;
    let off = u64::from_str_radix(m["off"].trim_start_matches("0x"), 16).ok()?;
    let n = |k: &str| m[k].parse::<f32>().unwrap();
    let (frame, rate, end, lr, scale) = (n("frame"), n("rate"), n("end"), n("lr"), n("scale"));
    let path: Vec<(f32, f32)> = m["path"]
        .split(';')
        .filter(|p| !p.is_empty())
        .map(|p| {
            let (x, y) = p.split_once(',').unwrap();
            (x.parse().unwrap(), y.parse().unwrap())
        })
        .collect();
    let stun: Vec<f32> = m["stun"]
        .split(',')
        .filter(|v| !v.is_empty())
        .map(|v| v.parse().unwrap())
        .collect();
    let lands: i64 = m["lands"].parse().ok()?;
    let (mut shapes, mut jostle) = (Vec::new(), Vec::new());
    for k in 1..=path.len() {
        let later = frame + rate * k as f32;
        let (mut caps, mut box_) = (Vec::new(), None);
        let known =
            later <= end && file.pose(motion, later, lr, scale, &mut caps, Some(&mut box_), off);
        shapes.push(known.then_some(caps));
        jostle.push(box_);
    }
    if let Some(last) = shapes.iter().rposition(|s| s.is_some()) {
        for s in shapes.iter_mut().skip(last + 1) {
            *s = Some(Vec::new());
        }
    }
    Some(Flight {
        path,
        stun,
        lands: (lands >= 0).then_some(lands as usize),
        percent: n("pct"),
        weight: n("w"),
        gravity: n("g"),
        shapes,
        jostle,
    })
}

#[derive(Clone, Debug)]
struct BoxRead {
    id: u32,
    damage: f32,
    r: f32,
    a: [f32; 3],
    b: [f32; 3],
    px: f32,
    py: f32,
    lr: f32,
    mf: f32,
}
fn xyz(s: &str) -> [f32; 3] {
    let v: Vec<f32> = s.split(',').map(|s| s.parse().unwrap()).collect();
    [v[0], v[1], v[2]]
}

#[test]
#[ignore]
fn check_boxes() {
    let dir = std::env::var("LOGS").expect("LOGS");
    let hurt_dir = std::env::var("HURT_DIR").expect("HURT_DIR");
    let filter = std::env::var("PAIR").unwrap_or_default();
    let kit_dir = std::env::var("KIT_DIR").expect("KIT_DIR");
    let kinds: BTreeMap<String, i32> =
        std::fs::read_to_string(std::env::var("KINDS").expect("KINDS"))
            .unwrap()
            .lines()
            .filter_map(|l| {
                let mut w = l.split_whitespace();
                Some((w.clone().nth(1)?.to_string(), w.next()?.parse().ok()?))
            })
            .collect();
    let mut files = BTreeMap::new();
    let mut totals = BTreeMap::<String, [usize; 4]>::new();
    let mut coverage = BTreeMap::<String, [usize; 5]>::new();
    let mut runs: Vec<_> = std::fs::read_dir(dir)
        .unwrap()
        .map(|e| e.unwrap().path())
        .collect();
    runs.sort();
    for run in runs {
        let name = run.file_name().unwrap().to_string_lossy();
        if !name.contains(&filter) {
            continue;
        }
        let Ok(log) = std::fs::read_to_string(run.join("out/partner_reps.log")) else {
            continue;
        };
        let kind = kinds[name.split('-').nth(1).unwrap()];
        let fk =
            FighterKit::parse(&std::fs::read_to_string(format!("{kit_dir}/{kind}.kit")).unwrap())
                .unwrap();
        let mut boxes = BTreeMap::<u32, Vec<BoxRead>>::new();
        let mut positions = BTreeMap::new();
        let mut pts = BTreeMap::new();
        for l in log.lines() {
            let m = kv(l);
            if l.starts_with("H ") && m.get("e") == Some(&"2") {
                boxes
                    .entry(m["f"].parse().unwrap())
                    .or_default()
                    .push(BoxRead {
                        id: m["id"].parse().unwrap(),
                        damage: m["dmg"].parse().unwrap(),
                        r: m["size"].parse().unwrap(),
                        a: xyz(m["w"]),
                        b: xyz(m.get("w2").unwrap_or(&m["w"])),
                        px: m["px"].parse().unwrap(),
                        py: m["py"].parse().unwrap(),
                        lr: m["lr"].parse().unwrap(),
                        mf: m["mf"].parse().unwrap(),
                    });
            } else if l.starts_with("f=") && m.get("e") == Some(&"1") {
                positions.insert(
                    m["f"].parse::<u32>().unwrap(),
                    (
                        m["x"].parse::<f32>().unwrap(),
                        m["y"].parse::<f32>().unwrap(),
                    ),
                );
            } else if l.starts_with("PT ") {
                pts.insert(m["f"].parse::<u32>().unwrap(), l);
            }
        }
        for v in boxes.values_mut() {
            v.sort_by_key(|b| b.id);
        }
        for l in log.lines().filter(|l| l.starts_with("REP ")) {
            let r = kv(l);
            let Some(p) = r.get("ground_plan").filter(|p| **p != "none") else {
                continue;
            };
            let p: Vec<&str> = p.split(',').collect();
            let reason = r["reason"];
            if reason != "wrong_hitbox" && !(reason == "hit" && p[8].parse::<f32>().unwrap() < 2.0)
            {
                continue;
            }
            let hit: u32 = r["hit"].parse().unwrap();
            let launch: u32 = r["launch_final"].parse().unwrap();
            let pt = pts.get(&launch).expect("PT at launch_final");
            let fl = flight(pt, &hurt_dir, &mut files).expect("flight file");
            let ti = (hit - launch - 1) as usize;
            let pos = positions[&hit];
            let predicted = fl.path.get(ti).copied();
            // A hit after the original flight ended has no file pose in this prediction.
            // Still print it using Target's explicit fallback, and account for it separately.
            let mut path = fl.path.clone();
            path.resize(path.len().max(ti + 1), pos);
            path[ti] = pos;
            let t = Target {
                path: &path,
                lands: fl.lands,
                you_x: 0.0,
                stun: &fl.stun,
                percent: fl.percent,
                weight: fl.weight,
                gravity: fl.gravity,
                shapes: &fl.shapes,
                hurt: DEFAULT_HURT,
                grow: 0.0,
                jostle: &fl.jostle,
            };
            let bounds: Vec<_> = fl.shapes.iter().map(|s| s.as_deref().map(bound)).collect();
            let bs = boxes.get(&hit).expect("H at hit");
            let dealt: f32 = r["dealt"].parse().unwrap();
            // Damage alone cannot distinguish equal-damage boxes, and cumulative multi-hit damage may match none.
            let game: Vec<_> = bs
                .iter()
                .filter(|b| (b.damage * FRESH_DAMAGE - dealt).abs() < 0.06)
                .map(|b| b.id)
                .collect();
            let mut first = [None; 3];
            let wanted: Vec<f32> = r["wanted"]
                .split('-')
                .map(|v| {
                    if v == "up" {
                        f32::MAX
                    } else {
                        v.parse().unwrap()
                    }
                })
                .collect();
            let raw_ok = dealt >= wanted[0] && dealt < wanted[1];
            let fresh_ok = dealt / FRESH_DAMAGE >= wanted[0] && dealt / FRESH_DAMAGE < wanted[1];
            let c = coverage.entry(reason.to_string()).or_default();
            c[0] += usize::from(predicted.is_none());
            c[1] += usize::from(!fl.shapes.get(ti).map_or(false, |s| s.is_some()));
            c[2] += usize::from(game.is_empty());
            c[3] += usize::from(!raw_ok && fresh_ok);
            c[4] += usize::from(raw_ok && !fresh_ok);
            let mv = GroundMove::parse(r["ground"]).unwrap();
            let gh = fk
                .ground_hits_of(mv)
                .find(|h| format!("{:?}", h.sends) == r["ground_sends"])
                .unwrap();
            let mut attack = fk.ground_attack(gh);
            attack.wanted_from = wanted[0];
            attack.wanted_below = wanted[1];
            println!("REP {name} rep={} reason={reason} hit={hit} margin={} game={game:?} dealt={dealt} wanted={} raw_ok={raw_ok} fresh_ok={fresh_ok} pos_error={:?} shape_known={}",r["rep"],p[8],r["wanted"],predicted.map(|p|(pos.0-p.0,pos.1-p.1)),fl.shapes.get(ti).map_or(false, |s| s.is_some()));
            println!(
                "  ground={} planned_hit={} actual_hit={} planned_frame={} actual_age={} mf={}",
                r["ground"],
                r["taken"].parse::<u32>().unwrap() + p[6].parse::<u32>().unwrap(),
                hit,
                p[7],
                hit - r["attack_seen"].parse::<u32>().unwrap() + 1,
                bs[0].mf
            );
            for b in bs {
                let to = (b.b[0] - b.a[0], b.b[1] - b.a[1], b.b[2] - b.a[2]);
                let gap = t.gap(ti, b.a[0], b.a[1], b.a[2], to, b.r, &bounds);
                let exact = t.gap(ti, b.a[0], b.a[1], b.a[2], to, b.r, &[]);
                let flat = t.gap(ti, b.a[0], b.a[1], 0.0, (to.0, to.1, 0.0), b.r, &bounds);
                let prev = boxes
                    .get(&(hit - 1))
                    .and_then(|v| v.iter().find(|old| old.id == b.id));
                // Spheres sweep exactly as capsules. For extended boxes, sample their moving segment.
                let mut sweep = gap;
                if let Some(old) = prev {
                    if b.a == b.b && old.a == old.b {
                        sweep = t.gap(
                            ti,
                            old.a[0],
                            old.a[1],
                            old.a[2],
                            (b.a[0] - old.a[0], b.a[1] - old.a[1], b.a[2] - old.a[2]),
                            b.r,
                            &bounds,
                        );
                    } else {
                        for k in 0..=100 {
                            let u = k as f32 / 100.0;
                            let a = std::array::from_fn::<_, 3, _>(|i| {
                                old.a[i] + u * (b.a[i] - old.a[i])
                            });
                            let z = std::array::from_fn::<_, 3, _>(|i| {
                                old.b[i] + u * (b.b[i] - old.b[i])
                            });
                            sweep = sweep.min(t.gap(
                                ti,
                                a[0],
                                a[1],
                                a[2],
                                (z[0] - a[0], z[1] - a[1], z[2] - a[2]),
                                b.r,
                                &bounds,
                            ));
                        }
                    }
                }
                for (i, g) in [gap, flat, sweep].iter().enumerate() {
                    if *g <= 0.0 && first[i].is_none() {
                        first[i] = Some(b.id)
                    }
                }
                println!("  box={} dmg={} gap={gap:.4} exact={exact:.4} depth0={flat:.4} sweep={sweep:.4} prev={}",b.id,b.damage,prev.is_some());
                if let Some(k) = attack
                    .boxes
                    .iter()
                    .find(|k| k.frame == p[7].parse::<u32>().unwrap() && k.id == b.id)
                {
                    let depth_sign = if fk.depth_turns && b.lr < 0.0 {
                        -1.0
                    } else {
                        1.0
                    };
                    let kg = t.gap(
                        ti,
                        b.px + b.lr * k.forward,
                        b.py + k.up,
                        depth_sign * k.depth.0,
                        (b.lr * k.to.0, k.to.1, depth_sign * (k.depth.1 - k.depth.0)),
                        k.radius,
                        &bounds,
                    );
                    println!("    kit_planned_frame wanted={} gap_at_logged_attacker={kg:.4} xyz_error={:.4},{:.4},{:.4}",attack.wants(k),b.a[0]-b.px-b.lr*k.forward,b.a[1]-b.py-k.up,b.a[2]-depth_sign*k.depth.0);
                    if name == "m3n-donkey-purin" && r["rep"] == "66" && b.id == 0 {
                        assert!(
                            attack.wants(k),
                            "17 damage is inside the logged wanted range"
                        );
                    }
                }
                if name == "m3n-donkey-purin" && r["rep"] == "66" {
                    if b.id == 0 {
                        assert!((gap + 1.1937).abs() < 0.002);
                        assert!(!raw_ok && fresh_ok);
                    }
                    if b.id == 2 {
                        assert!((gap - 1.4484).abs() < 0.002);
                    }
                }
            }
            println!(
                "  first model={:?} depth0={:?} sweep={:?}",
                first[0], first[1], first[2]
            );
            let count = totals.entry(reason.to_string()).or_default();
            count[0] += 1;
            for i in 0..3 {
                if first[i].map_or(false, |id| game.contains(&id)) {
                    count[i + 1] += 1
                }
            }
        }
    }
    println!("TOTAL [reps, damage-compatible model, depth0, sweep] {totals:?}");
    println!("COVERAGE [past path, unknown shape, no damage candidate, raw reject/fresh accept, raw accept/fresh reject] {coverage:?}");
    assert!(!totals.is_empty(), "no selected reps found");
}
