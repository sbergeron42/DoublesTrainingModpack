//! The ground replay (milestone 3, 2026-11-20): every ground rep of a rep-matrix run planned again on the host with this tree's
//! planner and kits, from what the run logged: the target's flight (`PT`) and each planning frame's partner (`PG`: where it stood,
//! its facing and room). As `returns.rs` `watch_ground` does it: each of the move's hits in turn (`ground_options`), every planning
//! frame until one lands. It says how many reps the new planner finds a plan for against what the logged build planned, by move and
//! by how (standing, walk, dash, dash back, turned), in seconds instead of a box sweep. Hits aren't replayed: a plan the game then
//! misses still counts.
//!
//!     REPLAY_DIR=<dir of <prefix>-<partner>-<target>.log> KINDS=<kinds.txt> KIT_DIR=<SD partner/kit> HURT_DIR=<SD partner/hurt> \
//!         cargo test --release --test replay_ground -- --ignored --nocapture
//!
//! The logs need only their REP, PT and PG lines (grep -E '^(REP|PT|PG) '). The room: the logged one (`PG room`, short of the other
//! fighters and the stage's edges, as the logging build had it) bounds the run-up, and the stage's edges are taken 150 out (the
//! floor probe's reach) for the attack's own path. Mirrors returns.rs `ground_options`, `ground_with_tiers_above` and `Rep::target_from`.
use std::collections::BTreeMap;

use training_mod_partner::hurtdata::FighterHurt;
use training_mod_partner::kit::{generated_kit_file, FighterKit, GroundHit, GroundMove};
use training_mod_partner::plan::{plan_ground, Capsule, GroundPlanned, Jostle, Kit, Move, Sends, Target, DEFAULT_HURT, THIN_MARGIN};
use training_mod_partner::zelda::ZELDA_KIT;

const ZELDA_KIND: i32 = 17;
const EDGE: f32 = 150.0;
const NO_JOSTLE: Jostle<'static> = Jostle { jump: &[], fall: &[], double: &[], attack: &[], jump_from: 0.0, speed_now: 0.0, way_now: 0.0, double_on: 0 };
const NO_MOVE: Move<'static> =
    Move { boxes: &[], wanted_from: 0.0, wanted_below: f32::MAX, sends: Sends::Ahead, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };

fn kv(line: &str) -> BTreeMap<&str, &str> {
    line.split_whitespace().filter_map(|t| t.split_once('=')).collect()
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

fn flight(pt: &str, hurt_dir: &str, files: &mut BTreeMap<i32, Option<FighterHurt>>) -> Option<Flight> {
    let m = kv(pt);
    if m.get("file") != Some(&"1") {
        return None;
    }
    let kind: i32 = m["kind"].parse().ok()?;
    let file = files
        .entry(kind)
        .or_insert_with(|| {
            FighterHurt::built_in(kind).or_else(|| FighterHurt::parse(&std::fs::read(format!("{hurt_dir}/{kind}.bin")).ok()?).filter(|f| f.kind == kind))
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
    let stun: Vec<f32> = m["stun"].split(',').filter(|v| !v.is_empty()).map(|v| v.parse().unwrap()).collect();
    let lands: i64 = m["lands"].parse().ok()?;
    let (mut shapes, mut jostle) = (Vec::new(), Vec::new());
    for k in 1..=path.len() {
        let later = frame + rate * k as f32;
        let (mut caps, mut box_) = (Vec::new(), None);
        let known = later <= end && file.pose(motion, later, lr, scale, &mut caps, Some(&mut box_), off);
        shapes.push(known.then_some(caps));
        jostle.push(box_);
    }
    if let Some(last) = shapes.iter().rposition(|s| s.is_some()) {
        for s in shapes.iter_mut().skip(last + 1) {
            *s = Some(Vec::new());
        }
    }
    Some(Flight { path, stun, lands: (lands >= 0).then_some(lands as usize), percent: n("pct"), weight: n("w"), gravity: n("g"), shapes, jostle })
}

fn with_tiers_above(fk: &FighterKit, hit: GroundHit) -> GroundHit {
    let mut tiers: Vec<GroundHit> = fk.ground_hits_of(hit.mv).copied().filter(|h| h.sends == hit.sends).collect();
    tiers.sort_by(|x, y| x.wanted_from.total_cmp(&y.wanted_from));
    let mut out = hit;
    for t in tiers.iter().filter(|t| t.wanted_from >= hit.wanted_below) {
        if (t.wanted_from - out.wanted_below).abs() > 1e-3 || t.split != out.split {
            break;
        }
        out.wanted_below = t.wanted_below;
        out.damage.1 = t.damage.1;
        out.dealt_clear = out.dealt_clear && t.dealt_clear;
    }
    out
}

/// returns.rs `ground_options`: per way it sends, its weakest hit with the tiers above, with the facing it must have; toward you
/// first, then up and down; then the soonest.
fn ground_options(fk: &FighterKit, mv: GroundMove, toward: f32) -> Vec<(GroundHit, Option<f32>)> {
    if !fk.ground_planned(mv) {
        return Vec::new();
    }
    let mut ways: Vec<Sends> = Vec::new();
    for h in fk.ground_hits_of(mv) {
        if !ways.contains(&h.sends) {
            ways.push(h.sends);
        }
    }
    let mut found: Vec<(GroundHit, Option<f32>, bool, u32)> = ways
        .into_iter()
        .filter_map(|way| {
            let weakest = fk.ground_hits_of(mv).copied().filter(|h| h.sends == way).min_by(|x, y| x.damage.0.total_cmp(&y.damage.0))?;
            let hit = with_tiers_above(fk, weakest);
            let attack = fk.ground_attack(&hit);
            let first = fk.ground_air_boxes(mv).iter().filter(|b| attack.wants(b)).map(|b| b.frame).min()?;
            let faces = match way {
                Sends::Ahead => Some(toward),
                Sends::Behind => Some(-toward),
                _ => None,
            };
            Some((hit, faces, !matches!(way, Sends::Ahead | Sends::Behind | Sends::Away), first))
        })
        .collect();
    found.sort_by_key(|&(_, _, vertical, first)| (vertical, first));
    found.into_iter().map(|(h, f, _, _)| (h, f)).collect()
}

fn how(p: &GroundPlanned) -> &'static str {
    let q = p.plan;
    match (q.walk, q.dash, q.back, q.turns) {
        (true, _, _, _) => "walk",
        (_, true, false, false) => "dash",
        (_, true, true, false) => "dash back",
        (_, true, false, true) => "dash, turned",
        (_, true, true, true) => "dash back, turned",
        _ => "standing",
    }
}

#[test]
#[ignore]
fn replay_ground_reps() {
    let dir = std::env::var("REPLAY_DIR").expect("REPLAY_DIR");
    let kit_dir = std::env::var("KIT_DIR").unwrap_or_default();
    let hurt_dir = std::env::var("HURT_DIR").unwrap_or_default();
    let kinds: BTreeMap<String, i32> = std::fs::read_to_string(std::env::var("KINDS").expect("KINDS"))
        .unwrap()
        .lines()
        .filter_map(|l| {
            let mut w = l.split_whitespace();
            let k = w.next()?.parse().ok()?;
            Some((w.next()?.to_string(), k))
        })
        .collect();
    let other_rest = Kit { jostle: NO_JOSTLE, ..ZELDA_KIT };
    let mut files = BTreeMap::new();
    // move -> (reps, logged planned, now planned, logged planned and now not)
    let mut by_move: BTreeMap<String, (u32, u32, u32, u32)> = BTreeMap::new();
    let mut by_how: BTreeMap<String, u32> = BTreeMap::new();
    let mut lost: Vec<String> = Vec::new();
    let mut entries: Vec<_> = std::fs::read_dir(&dir).unwrap().filter_map(|e| e.ok()).map(|e| e.path()).collect();
    entries.sort();
    let started = std::time::Instant::now();
    let mut frames = 0u32;
    for path in entries {
        let name = path.file_stem().unwrap().to_string_lossy().to_string();
        let parts: Vec<&str> = name.splitn(3, '-').collect();
        if parts.len() < 3 {
            continue;
        }
        let Some(&kind) = kinds.get(parts[1]) else { continue };
        let text = generated_kit_file(kind).or_else(|| std::fs::read_to_string(format!("{kit_dir}/{kind}.kit")).ok());
        let Some(fk) = text.and_then(|t| FighterKit::parse(&t).ok()) else { continue };
        let fk: &'static FighterKit = Box::leak(Box::new(fk));
        let rest = if kind == ZELDA_KIND { ZELDA_KIT } else { other_rest };
        let base = fk.kit(NO_MOVE, &rest);
        let log = std::fs::read_to_string(&path).unwrap();
        let lines: Vec<&str> = log.lines().collect();
        let pts: Vec<&str> = lines.iter().copied().filter(|l| l.starts_with("PT ")).collect();
        let pgs: Vec<BTreeMap<&str, &str>> = lines.iter().copied().filter(|l| l.starts_with("PG ")).map(kv).collect();
        for rep in lines.iter().filter(|l| l.starts_with("REP ") && l.contains(" tag=1")) {
            let r = kv(rep);
            let Some(mv) = r.get("ground").and_then(|g| GroundMove::parse(g)) else { continue };
            let logged = r.get("ground_plan").map_or(false, |p| *p != "none");
            let e = by_move.entry(mv.name().to_string()).or_default();
            e.0 += 1;
            e.1 += logged as u32;
            let (Ok(lf), Ok(end)) = (r.get("launch_final").unwrap_or(&"-1").parse::<u32>(), r["end"].parse::<u32>()) else { continue };
            let Some(pt) = pts.iter().find(|p| kv(p)["f"].parse::<u32>().ok() == Some(lf)) else { continue };
            let Some(f) = flight(pt, &hurt_dir, &mut files) else { continue };
            let p1: f32 = r["p1_x"].parse().unwrap_or(0.0);
            let mut planned: Option<GroundPlanned> = None;
            for pg in pgs.iter().filter(|p| p["f"].parse::<u32>().map_or(false, |g| g >= lf && g <= end)) {
                frames += 1;
                let now: u32 = pg["f"].parse().unwrap();
                let (x, lr): (f32, f32) = (pg["x"].parse().unwrap(), pg["lr"].parse().unwrap());
                let (ra, rb) = pg["room"].split_once(',').unwrap();
                let runs = (ra.parse::<f32>().unwrap(), rb.parse::<f32>().unwrap());
                let shift = (now.saturating_sub(lf) as usize).min(f.path.len());
                let target = Target {
                    path: &f.path[shift..],
                    lands: f.lands.map(|l| l.saturating_sub(shift)),
                    you_x: p1,
                    stun: &f.stun[shift.min(f.stun.len())..],
                    percent: f.percent,
                    weight: f.weight,
                    gravity: f.gravity,
                    shapes: &f.shapes[shift.min(f.shapes.len())..],
                    hurt: DEFAULT_HURT,
                    grow: 0.0,
                    jostle: &f.jostle[shift.min(f.jostle.len())..],
                };
                let toward = if p1 >= x { 1.0 } else { -1.0 };
                let motion = fk.ground_motion(mv);
                let lands = |p: &Option<GroundPlanned>| p.as_ref().filter(|p| p.miss.is_none()).map(|p| p.plan.margin);
                let mut tried: Vec<Option<GroundPlanned>> = Vec::new();
                let mut chosen = None;
                for (hit, faces) in ground_options(fk, mv, toward) {
                    let kit = Kit { attack: fk.ground_attack(&hit), jostle: NO_JOSTLE, ..base };
                    let p = plan_ground(&kit, &motion, x, 0.01, lr, (EDGE, EDGE), runs, faces, &target, 1);
                    if lands(&p).map_or(false, |m| m >= THIN_MARGIN) {
                        chosen = p;
                        break;
                    }
                    tried.push(p);
                }
                if chosen.is_none() {
                    chosen = tried.into_iter().flatten().find(|p| p.miss.is_none());
                }
                if chosen.is_some() {
                    planned = chosen;
                    break;
                }
            }
            if let Some(p) = planned {
                e.2 += 1;
                *by_how.entry(format!("{} {}", mv.name(), how(&p))).or_default() += 1;
            } else if logged {
                e.3 += 1;
                lost.push(format!("{name} rep {} {}", r["rep"], mv.name()));
            }
        }
    }
    println!("{frames} planning frames in {:.1} s", started.elapsed().as_secs_f32());
    println!("{:<12} {:>6} {:>8} {:>8} {:>6}", "move", "reps", "logged", "now", "lost");
    let mut tot = (0, 0, 0, 0);
    for (m, (n, a, b, c)) in &by_move {
        println!("{m:<12} {n:>6} {a:>8} {b:>8} {c:>6}");
        tot = (tot.0 + n, tot.1 + a, tot.2 + b, tot.3 + c);
    }
    println!("{:<12} {:>6} {:>8} {:>8} {:>6}", "all", tot.0, tot.1, tot.2, tot.3);
    for (h, n) in &by_how {
        println!("  {h}: {n}");
    }
    for l in lost.iter().take(40) {
        println!("  lost: {l}");
    }
}
