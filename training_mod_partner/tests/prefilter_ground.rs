//! The replay pre-filter (milestone 3, 2026-11-20, the user: "if you can reliably make sure we arent filtering out anything
//! important, i approve the replay pre-filter"): before a ground sweep runs a target, which list reps can't plan for any partner,
//! from what's already known, so the game only runs the rest.
//!
//! - The target's flight in each rep cell (start, phase, percent, P1's hit, DI) from one probe run of that target: within a cell,
//!   every partner's flight is the same to the bit (220 per cell over the old sweep's 77 Cloud pairs, SSBU Reversing Agent
//!   `.lab/partner/airs/box/stage/m3n-in/check_flights.py`), except the random-DI cell's.
//! - The partner's spot, facing, room and first planning frame in the cell from its own run of another target (Cloud): the start
//!   sweep's walk and P1's hit put it there whatever the target (the M2 sweep: the same start_x and frames against Cloud, Pichu,
//!   Donkey Kong, Bowser for the same cell).
//! - Planned as `returns.rs` `watch_ground` does, every 3 frames from that first planning frame until the target's hitstun ends or
//!   it lands, at the spot and 2 units either side.
//!
//! A rep is kept when any of that plans, when the nearest miss is under MARGIN units (default 3) or MARGIN_FRAMES frames late
//! (default 3), when its cell or the partner's spot is unknown, or when it's a random-DI rep; of the rest, a share (CANARY, default
//! 0.15, picked by a hash of partner, target and rep) is kept as a canary, marked so a run says whether dropping was right.
//!
//!     PROBE=<log of a run of the target> PROBE_LIST=<its list> POS_DIR=<dir of <prefix>-<partner>-<pos target>.log>
//!     POS_PREFIX=m3n POS_TARGET=cloud LISTS=<dir of <partner>-<target>.txt> TARGET=<target> KINDS=<kinds.txt> KIT_DIR=<SD kits>
//!     HURT_DIR=<SD hurt> OUT=<dir for the filtered lists and their .map> \
//!         cargo test --release --test prefilter_ground -- --ignored --nocapture
//!
//! VALIDATE=<dir of full runs of the target, <prefix>-<partner>-<target>.log> VAL_PREFIX=m3n: counts, among the reps it would drop
//! (canaries left out), those the game planned and those it hit: what the filter would have lost.
//! Each filtered list keeps the original's comment lines; each rep line carries `# orig=<index> keep=<why>`, and `<pair>.map`
//! lists them all, dropped ones too.
use std::collections::BTreeMap;

use training_mod_partner::hurtdata::FighterHurt;
use training_mod_partner::kit::{generated_kit_file, FighterKit, GroundHit, GroundMove};
use training_mod_partner::plan::{plan_ground, Capsule, GroundPlanned, Jostle, Kit, Miss, Move, Sends, Target, DEFAULT_HURT, THIN_MARGIN};
use training_mod_partner::zelda::ZELDA_KIT;

const ZELDA_KIND: i32 = 17;
const EDGE: f32 = 150.0;
const NO_JOSTLE: Jostle<'static> = Jostle { jump: &[], fall: &[], double: &[], attack: &[], jump_from: 0.0, speed_now: 0.0, way_now: 0.0, double_on: 0 };
const NO_MOVE: Move<'static> =
    Move { boxes: &[], wanted_from: 0.0, wanted_below: f32::MAX, sends: Sends::Ahead, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };

fn kv(line: &str) -> BTreeMap<&str, &str> {
    line.split_whitespace().filter_map(|t| t.split_once('=')).collect()
}

type Cell = (String, String, String, String, String);

/// A list's rep lines: (cell, move name, the line).
fn list_reps(path: &str) -> Option<(Vec<String>, Vec<(Cell, String, String)>)> {
    let text = std::fs::read_to_string(path).ok()?;
    let (mut comments, mut reps) = (Vec::new(), Vec::new());
    for line in text.lines() {
        let body = line.split('#').next().unwrap_or("").trim();
        if body.is_empty() {
            if line.trim_start().starts_with('#') {
                comments.push(line.to_string());
            }
            continue;
        }
        let d = kv(body);
        let g = |k: &str, def: &str| d.get(k).copied().unwrap_or(def).to_string();
        reps.push(((g("start", "0"), g("phase", "0"), g("pct", "-"), g("p1", "-"), g("di", "none")), g("move", "auto"), body.to_string()));
    }
    Some((comments, reps))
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

/// The partner in a cell, from its run of another target: spot, facing, run room, P1's x, and the first planning frame after the
/// launch is final.
#[derive(Clone, Copy)]
struct Spot {
    x: f32,
    lr: f32,
    runs: (f32, f32),
    p1: f32,
    first: u32,
}

fn spots(log: &str, list: &[(Cell, String, String)]) -> BTreeMap<Cell, Spot> {
    let lines: Vec<&str> = log.lines().collect();
    let pgs: Vec<BTreeMap<&str, &str>> = lines.iter().copied().filter(|l| l.starts_with("PG ")).map(kv).collect();
    let mut out = BTreeMap::new();
    for rep in lines.iter().filter(|l| l.starts_with("REP ") && l.contains(" tag=1")) {
        let r = kv(rep);
        let Ok(i) = r["tag"].parse::<usize>() else { continue };
        let Some((cell, _, _)) = list.get(i.wrapping_sub(1000)) else { continue };
        if out.contains_key(cell) {
            continue;
        }
        let (Ok(lf), Ok(end)) = (r.get("launch_final").unwrap_or(&"-1").parse::<u32>(), r["end"].parse::<u32>()) else { continue };
        let Some(pg) = pgs.iter().find(|p| p["f"].parse::<u32>().map_or(false, |f| f >= lf && f <= end)) else { continue };
        let (ra, rb) = pg["room"].split_once(',').unwrap();
        out.insert(
            cell.clone(),
            Spot {
                x: pg["x"].parse().unwrap(),
                lr: pg["lr"].parse().unwrap(),
                runs: (ra.parse().unwrap(), rb.parse().unwrap()),
                p1: r["p1_x"].parse().unwrap_or(0.0),
                first: pg["f"].parse::<u32>().unwrap() - lf,
            },
        );
    }
    out
}

/// What the replay makes of a rep: planned, or the nearest miss (units out of reach, frames too late).
fn predict(fk: &FighterKit, base: Kit, mv: GroundMove, f: &Flight, s: Spot) -> (bool, f32, u32) {
    let (mut by, mut late) = (f32::MAX, u32::MAX);
    let horizon = f.lands.unwrap_or(f.path.len()).min(f.path.len());
    let stun_end = f.stun.iter().position(|&v| v <= 0.0).unwrap_or(f.stun.len());
    let mut shift = s.first as usize;
    while shift < horizon.min(stun_end.max(1)) {
        let target = Target {
            path: &f.path[shift..],
            lands: f.lands.map(|l| l.saturating_sub(shift)),
            you_x: s.p1,
            stun: &f.stun[shift.min(f.stun.len())..],
            percent: f.percent,
            weight: f.weight,
            gravity: f.gravity,
            shapes: &f.shapes[shift.min(f.shapes.len())..],
            hurt: DEFAULT_HURT,
            grow: 0.0,
            jostle: &f.jostle[shift.min(f.jostle.len())..],
        };
        for dx in [0.0f32, -2.0, 2.0] {
            let x = s.x + dx;
            let toward = if s.p1 >= x { 1.0 } else { -1.0 };
            let motion = fk.ground_motion(mv);
            let mut first_ok = false;
            let mut tried: Vec<Option<GroundPlanned>> = Vec::new();
            for (hit, faces) in ground_options(fk, mv, toward) {
                let kit = Kit { attack: fk.ground_attack(&hit), jostle: NO_JOSTLE, ..base };
                let p = plan_ground(&kit, &motion, x, 0.01, s.lr, (EDGE, EDGE), s.runs, faces, &target, 1);
                if p.as_ref().map_or(false, |p| p.miss.is_none() && p.plan.margin >= THIN_MARGIN) {
                    first_ok = true;
                    break;
                }
                tried.push(p);
            }
            if first_ok || tried.iter().flatten().any(|p| p.miss.is_none()) {
                return (true, 0.0, 0);
            }
            for p in tried.iter().flatten() {
                match p.miss {
                    Some(Miss::OutOfReach(b)) => by = by.min(b),
                    Some(Miss::TooLate(k)) => late = late.min(k),
                    _ => {}
                }
            }
        }
        shift += 3;
    }
    (false, by, late)
}

fn hash(s: &str) -> u64 {
    // FNV-1a: the same picks on every machine and run.
    s.bytes().fold(0xcbf29ce484222325u64, |h, b| (h ^ b as u64).wrapping_mul(0x100000001b3))
}

#[test]
#[ignore]
fn prefilter_ground_lists() {
    let env = |k: &str| std::env::var(k).unwrap_or_default();
    let target = env("TARGET");
    let (lists, kit_dir, hurt_dir, out) = (env("LISTS"), env("KIT_DIR"), env("HURT_DIR"), env("OUT"));
    let pos_prefix = std::env::var("POS_PREFIX").unwrap_or("m3n".into());
    let pos_target = std::env::var("POS_TARGET").unwrap_or("cloud".into());
    let margin: f32 = env("MARGIN").parse().unwrap_or(3.0);
    let margin_frames: u32 = env("MARGIN_FRAMES").parse().unwrap_or(3);
    let canary: f32 = env("CANARY").parse().unwrap_or(0.15);
    let kinds: BTreeMap<String, i32> = std::fs::read_to_string(env("KINDS"))
        .unwrap()
        .lines()
        .filter_map(|l| {
            let mut w = l.split_whitespace();
            let k = w.next()?.parse().ok()?;
            Some((w.next()?.to_string(), k))
        })
        .collect();
    let mut files = BTreeMap::new();
    // The probe's flights by cell.
    let (_, probe_list) = list_reps(&env("PROBE_LIST")).expect("PROBE_LIST");
    let probe = std::fs::read_to_string(env("PROBE")).expect("PROBE");
    let pts: BTreeMap<&str, &str> = probe.lines().filter(|l| l.starts_with("PT ")).map(|l| (kv(l)["f"], l)).collect();
    let mut flights: BTreeMap<Cell, Flight> = BTreeMap::new();
    for rep in probe.lines().filter(|l| l.starts_with("REP ") && l.contains(" tag=1")) {
        let r = kv(rep);
        let Ok(i) = r["tag"].parse::<usize>() else { continue };
        let Some((cell, _, _)) = probe_list.get(i.wrapping_sub(1000)) else { continue };
        if cell.4 != "none" || flights.contains_key(cell) {
            continue;
        }
        if let Some(f) = r.get("launch_final").and_then(|lf| pts.get(lf)).and_then(|pt| flight(pt, &hurt_dir, &mut files)) {
            flights.insert(cell.clone(), f);
        }
    }
    println!("{} cells with the probe's flight", flights.len());
    let other_rest = Kit { jostle: NO_JOSTLE, ..ZELDA_KIT };
    if !out.is_empty() {
        std::fs::create_dir_all(&out).unwrap();
    }
    // (kept, dropped, canaries, kept by why); validation: dropped reps the game planned, and hit.
    let (mut kept, mut dropped, mut canaries) = (0u32, 0u32, 0u32);
    let mut why_n: BTreeMap<&str, u32> = BTreeMap::new();
    let (mut val_reps, mut lost_planned, mut lost_hit, mut can_planned, mut can_hit) = (0u32, 0u32, 0u32, 0u32, 0u32);
    let mut lost: Vec<String> = Vec::new();
    for (partner, &kind) in &kinds {
        let lp = format!("{lists}/{partner}-{target}.txt");
        let Some((comments, reps)) = list_reps(&lp) else { continue };
        let text = generated_kit_file(kind).or_else(|| std::fs::read_to_string(format!("{kit_dir}/{kind}.kit")).ok());
        let Some(fk) = text.and_then(|t| FighterKit::parse(&t).ok()) else { continue };
        let fk: &'static FighterKit = Box::leak(Box::new(fk));
        let rest = if kind == ZELDA_KIND { ZELDA_KIT } else { other_rest };
        let base = fk.kit(NO_MOVE, &rest);
        let pos_spots = match (list_reps(&format!("{lists}/{partner}-{pos_target}.txt")),
                               std::fs::read_to_string(format!("{}/{pos_prefix}-{partner}-{pos_target}.log", env("POS_DIR")))) {
            (Some((_, pl)), Ok(log)) => spots(&log, &pl),
            _ => BTreeMap::new(),
        };
        // The validation run's outcomes by list index: (planned, hit).
        let outcomes: BTreeMap<usize, (bool, bool)> = std::env::var("VALIDATE")
            .ok()
            .and_then(|d| std::fs::read_to_string(format!("{d}/{}-{partner}-{target}.log", std::env::var("VAL_PREFIX").unwrap_or("m3n".into()))).ok())
            .map(|log| {
                log.lines()
                    .filter(|l| l.starts_with("REP ") && l.contains(" tag=1"))
                    .filter_map(|l| {
                        let r = kv(l);
                        let i = r["tag"].parse::<usize>().ok()?.checked_sub(1000)?;
                        Some((i, (r.get("ground_plan").map_or(false, |p| *p != "none"), r.get("reason") == Some(&"hit"))))
                    })
                    .collect()
            })
            .unwrap_or_default();
        let mut body = comments.clone();
        body.push(format!("# replay pre-filter for {target}: kept reps carry orig=<their index in the full list> and keep=<why>"));
        let mut map = Vec::new();
        for (i, (cell, mvname, line)) in reps.iter().enumerate() {
            let why: &str = if cell.4 != "none" {
                "di"
            } else if let (Some(mv), Some(f), Some(&s)) = (GroundMove::parse(mvname), flights.get(cell), pos_spots.get(cell)) {
                let (ok, by, late) = predict(fk, base, mv, f, s);
                if ok {
                    "plan"
                } else if by < margin || late <= margin_frames {
                    "near"
                } else if (hash(&format!("{partner}-{target}-{i}")) % 1000) < (canary * 1000.0) as u64 {
                    "canary"
                } else {
                    "drop"
                }
            } else {
                "nodata"
            };
            *why_n.entry(why).or_default() += 1;
            match why {
                "drop" => dropped += 1,
                "canary" => {
                    canaries += 1;
                    kept += 1;
                }
                _ => kept += 1,
            }
            if let Some(&(planned, hit)) = outcomes.get(&i) {
                val_reps += 1;
                if why == "drop" {
                    lost_planned += planned as u32;
                    lost_hit += hit as u32;
                    if planned {
                        lost.push(format!("{partner} rep {i} {line} -> {}", if hit { "hit" } else { "planned, missed" }));
                    }
                }
                if why == "canary" {
                    can_planned += planned as u32;
                    can_hit += hit as u32;
                }
            }
            map.push(format!("{i} {why} {line}"));
            if why != "drop" {
                body.push(format!("{line} # orig={i} keep={why}"));
            }
        }
        if !out.is_empty() {
            std::fs::write(format!("{out}/{partner}-{target}.txt"), body.join("\n") + "\n").unwrap();
            std::fs::write(format!("{out}/{partner}-{target}.map"), map.join("\n") + "\n").unwrap();
        }
    }
    let all = kept + dropped;
    println!("{target}: {all} list reps, {kept} kept ({:.0}%), {dropped} dropped; kept because: {why_n:?}", 100.0 * kept as f32 / all.max(1) as f32);
    println!("canaries (dropped but kept to check): {canaries}");
    if val_reps > 0 {
        println!(
            "validation against {val_reps} reps the game ran: of the dropped, {lost_planned} planned in the game and {lost_hit} hit; of the canaries, {can_planned} planned and {can_hit} hit"
        );
        for l in lost.iter().take(30) {
            println!("  lost: {l}");
        }
    }
}
