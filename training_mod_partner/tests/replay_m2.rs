//! The offline replay (the agent repo, 2026-11-19): every logged planning frame of a rep-matrix run, planned again on the host
//! with this tree's planner, against what the game's run chose. A run from a test build logs, per rep, its target (`PT`: the
//! flight, its hitstun and the pose its hurtboxes come from) and, per planning frame, the partner and its move options (`PI`) and
//! what it chose (`PO`). Replayed with the same code, every frame should come out the same; replayed after a planner change, the
//! frames that differ are the reps the change touches, found in seconds instead of a box batch.
//!
//!     REPLAY_LOGS=<partner_reps.log>[,...] KIT_DIR=<SD partner/kit> HURT_DIR=<SD partner/hurt> \
//!         cargo test --release --test replay_m2 -- --ignored --nocapture
//!
//! (Windows paths, `C:/...`: from Git Bash, `cygpath -m`.) Checked 2026-11-19 on homelab3's run of the logging build 10582581 (5
//! pairs, 300 reps: Kirby, Ness, Falco, Pit and Marth): all 316 planning frames replayed the same as logged, in 0.5 s.
//!
//! Mirrors the mod's `returns.rs` (the planning frame's move loop, `Rep::kit`, `Rep::jostle_kit`, `partner_jostle`,
//! `Rep::target_from`) and `hurt.rs` (`ahead`): what it doesn't replay yet is counted and skipped (Zelda, a start in the air, a
//! re-plan after the jump, hurtboxes not from a file).
use std::collections::BTreeMap;

use training_mod_partner::hurtdata::FighterHurt;
use training_mod_partner::kit::{generated_kit_file, Aerial, FighterKit, Hit};
use training_mod_partner::plan::{
    plan_steps, Capsule, Cost, Jostle, Jumps, Kit, Move, Partner, Planned, Sends, Target, DEFAULT_HURT, EXTRA_STEPS, PLAIN_STEPS, THIN_MARGIN,
};
use training_mod_partner::zelda::ZELDA_KIT;

/// `returns.rs` FRAME_ARCS.
const FRAME_ARCS: u32 = 800;
const ZELDA_KIND: i32 = 17;
const NO_JOSTLE: Jostle<'static> = Jostle { jump: &[], fall: &[], double: &[], attack: &[], jump_from: 0.0, speed_now: 0.0, way_now: 0.0, double_on: 0 };
const NO_MOVE: Move<'static> =
    Move { boxes: &[], wanted_from: 0.0, wanted_below: f32::MAX, sends: Sends::Ahead, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false };

fn kv(line: &str) -> BTreeMap<&str, &str> {
    line.split_whitespace().filter_map(|w| w.split_once('=')).collect()
}

fn num<T: std::str::FromStr>(m: &BTreeMap<&str, &str>, k: &str) -> T {
    m.get(k).unwrap_or_else(|| panic!("no {k}=")).parse().unwrap_or_else(|_| panic!("{k}={} isn't a number", m[k]))
}

fn sends(s: &str) -> Sends {
    match s {
        "Ahead" => Sends::Ahead,
        "Behind" => Sends::Behind,
        "Away" => Sends::Away,
        "Up" => Sends::Up,
        _ => Sends::Down,
    }
}

fn jumps(s: &str) -> Jumps {
    match s {
        "Full" => Jumps::Full,
        "Short" => Jumps::Short,
        "Double" => Jumps::Double,
        _ => Jumps::Auto,
    }
}

/// A rep's logged target and planning frames.
struct RepLog {
    tag: String,
    pt: Option<String>,
    frames: Vec<(String, String)>,
}

fn reps(text: &str) -> Vec<RepLog> {
    let mut out: Vec<RepLog> = Vec::new();
    let mut pi: Option<String> = None;
    for line in text.lines() {
        if line.starts_with("REP ") {
            let tag = kv(line).get("tag").copied().unwrap_or("?").to_string();
            out.push(RepLog { tag, pt: None, frames: Vec::new() });
            pi = None;
        } else if let Some(r) = out.last_mut() {
            if line.starts_with("PT ") {
                r.pt = Some(line.to_string());
            } else if line.starts_with("PI ") {
                pi = Some(line.to_string());
            } else if line.starts_with("PO ") {
                if let Some(p) = pi.take() {
                    r.frames.push((p, line.to_string()));
                }
            }
        }
    }
    out
}

/// The target's flight and hurtboxes from its `PT` line, as `hurt::ahead` works them out on the launch's final frame.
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

fn flight(pt: &str, hurt_dir: &str, files: &mut BTreeMap<i32, Option<FighterHurt>>) -> Result<Flight, &'static str> {
    let m = kv(pt);
    if m["file"] != "1" {
        return Err("hurtboxes not from a file");
    }
    let kind: i32 = num(&m, "kind");
    let file = files.entry(kind).or_insert_with(|| {
        FighterHurt::built_in(kind).or_else(|| {
            let data = std::fs::read(format!("{hurt_dir}/{kind}.bin")).ok()?;
            FighterHurt::parse(&data).filter(|f| f.kind == kind)
        })
    });
    let Some(file) = file.as_ref() else { return Err("no hurtbox file") };
    let motion = u64::from_str_radix(m["motion"].trim_start_matches("0x"), 16).unwrap();
    let off = u64::from_str_radix(m["off"].trim_start_matches("0x"), 16).unwrap();
    let (frame, rate, end, lr, scale): (f32, f32, f32, f32, f32) = (num(&m, "frame"), num(&m, "rate"), num(&m, "end"), num(&m, "lr"), num(&m, "scale"));
    let path: Vec<(f32, f32)> = m["path"]
        .split(';')
        .filter(|p| !p.is_empty())
        .map(|p| {
            let (x, y) = p.split_once(',').unwrap();
            (x.parse().unwrap(), y.parse().unwrap())
        })
        .collect();
    let stun: Vec<f32> = m["stun"].split(',').filter(|v| !v.is_empty()).map(|v| v.parse().unwrap()).collect();
    let lands: i64 = num(&m, "lands");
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
    Ok(Flight {
        path,
        stun,
        lands: (lands >= 0).then_some(lands as usize),
        percent: num(&m, "pct"),
        weight: num(&m, "w"),
        gravity: num(&m, "g"),
        shapes,
        jostle,
    })
}

fn kit_for(kind: i32, kit_dir: &str, kits: &mut BTreeMap<i32, Option<&'static FighterKit>>) -> Option<&'static FighterKit> {
    *kits.entry(kind).or_insert_with(|| {
        let text = generated_kit_file(kind).or_else(|| std::fs::read_to_string(format!("{kit_dir}/{kind}.kit")).ok())?;
        let kit = FighterKit::parse(&text).ok().filter(|k| k.kind == kind && !k.hits.is_empty())?;
        Some(Box::leak(Box::new(kit)))
    })
}

/// The planning frame again, as `returns.rs` runs it: each option in turn with the plain jumps, then the extra ones, until one
/// lands with `THIN_MARGIN`; else the first that lands at all, else the first option's answer. The chosen option (index), turn,
/// and plan.
fn replay(pi: &str, fk: &'static FighterKit, f: &Flight) -> Option<(usize, u32, Option<Planned>)> {
    let m = kv(pi);
    let (now, lf): (u32, u32) = (num(&m, "f"), num(&m, "lf"));
    let (x, y, vx, lr): (f32, f32, f32, f32) = (num(&m, "x"), num(&m, "y"), num(&m, "vx"), num(&m, "lr"));
    let (turn, room, room_back): (u32, f32, f32) = (num(&m, "turn"), num(&m, "room"), num(&m, "room_back"));
    let (speed_now, way_now) = m["push"].split_once(',').map(|(a, b)| (a.parse::<f32>().unwrap(), b.parse::<f32>().unwrap())).unwrap();
    let p1: f32 = num(&m, "p1");
    let extra_none = m["extra_none"] == "1";
    let allow = jumps(m["allow"]);
    let options: Vec<(Hit, bool)> = m["opts"]
        .split(';')
        .filter(|o| !o.is_empty())
        .map(|o| {
            let p: Vec<&str> = o.split(':').collect();
            let aerial = Aerial::parse(p[0]).unwrap();
            let way = sends(p[1]);
            let (wf, wb): (f32, f32) = (p[2].parse().unwrap(), p[3].parse().unwrap());
            let base = fk.hits_of(aerial).copied().find(|h| h.sends == way).unwrap();
            (Hit { wanted_from: wf, wanted_below: wb, ..base }, p[4] == "1")
        })
        .collect();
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
    let other_rest = Kit { jostle: NO_JOSTLE, ..ZELDA_KIT };
    let base = fk.kit(NO_MOVE, &other_rest);
    let partner_jostle = Jostle {
        jump: fk.jostle_table("jump_f"),
        fall: fk.jostle_table("fall"),
        double: fk.jostle_table("double_f"),
        attack: fk.jostle_table("fair"),
        ..NO_JOSTLE
    };
    let lands = |p: &Option<Planned>| p.as_ref().filter(|p| p.miss.is_none()).map(|p| p.plan.margin);
    let mut cost = Cost::default();
    let mut so_far: Vec<Option<Planned>> = vec![None; options.len()];
    let mut chosen: Option<(usize, Planned)> = None;
    let mut first_try: Option<(usize, Option<Planned>)> = None;
    'passes: for (pass_i, pass) in [&PLAIN_STEPS[..], &EXTRA_STEPS[..]].into_iter().enumerate() {
        if pass_i == 1 && extra_none {
            break;
        }
        for (i, &(hit, turns)) in options.iter().enumerate() {
            if pass_i == 1 && cost.arcs.iter().sum::<u32>() >= FRAME_ARCS {
                break 'passes;
            }
            let turn_here = if turns { turn } else { 0 };
            let facing_here = if turns { -lr } else { lr };
            let from = Partner::Moving { x, y, vx, turning: turn_here > 0, run_room: if turns { room_back } else { room } };
            let attack = fk.attack(&hit);
            let jostle = Jostle { attack: fk.jostle_table(hit.aerial.name()), speed_now, way_now, ..partner_jostle };
            let kit = Kit { allow, attack, jostle, ..base };
            let p = plan_steps(&kit, from, facing_here, &target, turn_here + 1, pass, &mut cost);
            let best = match (lands(&so_far[i]), lands(&p)) {
                (Some(a), Some(b)) if a >= b => so_far[i],
                (Some(_), None) => so_far[i],
                (None, None) if so_far[i].is_some() => so_far[i],
                _ => p,
            };
            so_far[i] = best;
            if lands(&best).map_or(false, |m| m >= THIN_MARGIN) {
                chosen = Some((i, best.unwrap()));
                break 'passes;
            }
            if first_try.is_none() {
                first_try = Some((i, best));
            }
        }
    }
    if chosen.is_none() {
        chosen = so_far.iter().enumerate().find_map(|(i, p)| p.filter(|p| p.miss.is_none()).map(|p| (i, p)));
    }
    match chosen {
        Some((i, p)) => Some((i, if options[i].1 { turn } else { 0 }, Some(p))),
        None => first_try.map(|(i, p)| (i, if options[i].1 { turn } else { 0 }, p)),
    }
}

/// The `PO` line this replay would write, to compare with the logged one (`arcs=` left out).
fn po(now: u32, options: &str, r: &Option<(usize, u32, Option<Planned>)>) -> String {
    let opts: Vec<&str> = options.split(';').collect();
    match r {
        Some((i, turn, Some(p))) => {
            let o: Vec<&str> = opts[*i].split(':').collect();
            format!(
                "PO f={} hit={}:{}:{} turn={} plan={},{},{},{},{},{},{},{},{},{},{} miss={:?}",
                now, o[0], o[2], o[3], turn, p.plan.jump_on, p.plan.run, p.plan.short as u8, p.plan.double_on, p.plan.fast_fall_on,
                p.plan.stick, p.plan.attack_on, p.plan.hit_on, p.plan.hit_frame, p.plan.margin, p.plan.sling, p.miss
            )
        }
        _ => format!("PO f={} none", now),
    }
}

#[test]
#[ignore]
fn replay_logged_planning_frames() {
    let logs = std::env::var("REPLAY_LOGS").expect("REPLAY_LOGS");
    let kit_dir = std::env::var("KIT_DIR").unwrap_or_default();
    let hurt_dir = std::env::var("HURT_DIR").unwrap_or_default();
    let (mut kits, mut files) = (BTreeMap::new(), BTreeMap::new());
    let mut skipped: BTreeMap<&str, u32> = BTreeMap::new();
    let (mut frames, mut same, mut shown) = (0, 0, 0);
    let t = std::time::Instant::now();
    for path in logs.split(',') {
        let text = std::fs::read_to_string(path).unwrap_or_else(|e| panic!("{path}: {e}"));
        for rep in reps(&text) {
            let Some(pt) = &rep.pt else {
                *skipped.entry("no PT line").or_default() += rep.frames.len() as u32;
                continue;
            };
            let flight = match flight(pt, &hurt_dir, &mut files) {
                Ok(f) => f,
                Err(why) => {
                    *skipped.entry(why).or_default() += rep.frames.len() as u32;
                    continue;
                }
            };
            for (pi, logged) in &rep.frames {
                let m = kv(pi);
                let kind: i32 = num(&m, "pk");
                let why = if kind == ZELDA_KIND {
                    Some("Zelda (her own kit and slingshot)")
                } else if m["start"] != "ground" {
                    Some("a start in the air")
                } else if m["short"] != "0" || m["double_on"] != "0" || m["ff"] != "0" {
                    Some("a re-plan after the jump")
                } else {
                    None
                };
                if let Some(why) = why {
                    *skipped.entry(why).or_default() += 1;
                    continue;
                }
                let Some(fk) = kit_for(kind, &kit_dir, &mut kits) else {
                    *skipped.entry("no kit").or_default() += 1;
                    continue;
                };
                let r = replay(pi, fk, &flight);
                let mine = po(num(&m, "f"), m["opts"], &r);
                let theirs = logged.split(" arcs=").next().unwrap();
                frames += 1;
                if mine == theirs {
                    same += 1;
                } else if shown < 10 {
                    shown += 1;
                    println!("{} rep {}:\n  logged   {theirs}\n  replayed {mine}", path, rep.tag);
                }
            }
        }
    }
    println!("{frames} planning frames replayed in {:.1} s: {same} the same as logged; skipped {skipped:?}", t.elapsed().as_secs_f64());
}
