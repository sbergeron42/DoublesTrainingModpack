//! The offline replay (the agent repo, 2026-11-19): every logged planning frame of a rep-matrix run, planned again on the host
//! with this tree's planner, against what the game's run chose. A run from a test build logs, per rep, its target (`PT`: the
//! flight, its hitstun and the pose its hurtboxes come from) and, per planning frame, the partner and its move options (`PI`) and
//! what it chose (`PO`). Replayed with the same code, every frame should come out the same; replayed after a planner change, the
//! frames that differ are the reps the change touches, found in seconds instead of a box batch.
//!
//!     REPLAY_LOGS=<partner_reps.log>[,...] KIT_DIR=<SD partner/kit> HURT_DIR=<SD partner/hurt> \
//!         cargo test --release --test replay_m2 -- --ignored --nocapture
//!
//! With a hit choice (2026-11-21): `HITS_DIR=<SD partner/hits>` and `CHOICE_FILE=<SD partner/hit_choice.txt>` plan each option
//! with the menu's chosen boxes as the mod does (`returns.rs` `with_choice`), every option planned and the best margin taken
//! (`choice_mode`); `FAST_FALL=yes|no` for the Fast Fall row (Auto by default; not logged).
//!
//! (Windows paths, `C:/...`: from Git Bash, `cygpath -m`.) Checked 2026-11-19 on homelab3's run of the logging build 10582581 (5
//! pairs, 300 reps: Kirby, Ness, Falco, Pit and Marth): all 316 planning frames replayed the same as logged, in 0.5 s.
//!
//! Mirrors the mod's `returns.rs` (the planning frame's move loop, `Rep::kit`, `Rep::jostle_kit`, `partner_jostle`,
//! `Rep::target_from`) and `hurt.rs` (`ahead`): what it doesn't replay yet is counted and skipped (Zelda, a start in the air, a
//! re-plan after the jump, hurtboxes not from a file).
use std::collections::BTreeMap;

use training_mod_partner::hit_choice::HitChoices;
use training_mod_partner::hits::{HitMove, Hits, How};
use training_mod_partner::hurtdata::FighterHurt;
use training_mod_partner::kit::{generated_kit_file, Aerial, FighterKit, Hit};
use training_mod_partner::plan::{
    plan_steps, Capsule, Cost, FastFall, Hold, Jostle, Jumps, Kit, Move, Partner, Planned, Sends, Target, DEFAULT_HURT, EXTRA_STEPS, PLAIN_STEPS,
    THIN_MARGIN,
};
use training_mod_partner::zelda::ZELDA_KIT;

/// `returns.rs` FRAME_ARCS.
const FRAME_ARCS: u32 = 800;
const ZELDA_KIND: i32 = 17;
const NO_JOSTLE: Jostle<'static> = Jostle { jump: &[], fall: &[], double: &[], attack: &[], jump_from: 0.0, speed_now: 0.0, way_now: 0.0, double_on: 0 };
const NO_MOVE: Move<'static> =
    Move { boxes: &[], wanted_from: 0.0, wanted_below: f32::MAX, sends: Sends::Ahead, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };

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

/// The menu's hit choices and the fighters' hits files (`HITS_DIR`, `CHOICE_FILE`).
struct Choice {
    dir: String,
    choices: HitChoices,
    hits: BTreeMap<i32, &'static Hits>,
}

impl Choice {
    fn hits(&mut self, kind: i32) -> &'static Hits {
        let dir = self.dir.clone();
        *self.hits.entry(kind).or_insert_with(|| {
            let mut hits = Hits::default();
            for ext in ["hits", "ghits"] {
                if let Ok(text) = std::fs::read_to_string(format!("{dir}/{kind}.{ext}")) {
                    if let Ok(part) = Hits::parse(&text) {
                        hits.windows.extend(part.windows);
                        hits.hits.extend(part.hits);
                        hits.unreachable.extend(part.unreachable);
                    }
                }
            }
            Box::leak(Box::new(hits))
        })
    }
}

/// `returns.rs` `with_choice` (and `full_holds`), for the replay: the option's move with the chosen boxes; `None` for Auto.
fn with_choice(fk: &'static FighterKit, attack: Move<'static>, aerial: Aerial, kind: i32, choice: &mut Choice) -> Option<Move<'static>> {
    let mv = HitMove::Air(aerial);
    let hits = choice.hits(kind);
    let named = choice.choices.resolve(kind, mv, hits);
    if named.is_empty() {
        return None;
    }
    let mut pairs: Vec<(u32, u32)> = named.iter().flat_map(|h| h.chosen(hits)).collect();
    pairs.sort_unstable();
    pairs.dedup();
    if pairs.is_empty() {
        return None;
    }
    let early: Vec<(u32, u32)> = named
        .iter()
        .filter(|h| h.how == How::Full)
        .flat_map(|h| {
            let last = hits.windows.iter().filter(|w| w.mv == h.mv && h.windows.contains(&w.index)).map(|w| w.from).max().unwrap_or(0);
            h.chosen(hits).into_iter().filter(move |&(f, _)| f < last)
        })
        .collect();
    let mut keep: Vec<(u32, u32)> = attack
        .boxes
        .iter()
        .filter(|b| attack.wants(b) && pairs.binary_search(&(b.frame, b.id)).is_ok() && !early.contains(&(b.frame, b.id)))
        .map(|b| (b.frame, b.id))
        .collect();
    keep.sort_unstable();
    keep.dedup();
    if keep.is_empty() {
        return Some(Move { wanted_from: f32::MAX, wanted_below: f32::MAX, chosen: &[], ..attack });
    }
    let holds_with = |own: &'static [Hold], extra: &[(u32, u32)]| -> &'static [Hold] {
        let mut holds: Vec<Hold> = own.to_vec();
        for b in fk.boxes.iter().filter(|b| b.aerial == aerial && b.in_air()) {
            let (frame, id) = (b.hitbox.frame, b.hitbox.id);
            if extra.contains(&(frame, id)) && !holds.iter().any(|h| h.frame == frame && h.id == id) {
                holds.push(Hold { frame, id, fkb: b.fkb, angle: b.angle, lr: b.lr() });
            }
        }
        holds.sort_by_key(|h| (h.frame, h.id));
        Box::leak(holds.into_boxed_slice())
    };
    let full = !early.is_empty();
    let chosen: &'static [(u32, u32)] = Box::leak(keep.clone().into_boxed_slice());
    if !full {
        let last = keep.iter().map(|p| p.0).max().unwrap_or(0);
        let then_clear = attack.holds.is_empty() && attack.boxes.iter().any(|b| b.frame > last);
        let holds = if then_clear { holds_with(attack.holds, &keep) } else { attack.holds };
        return Some(Move { chosen, holds, then_clear, ..attack });
    }
    Some(Move { chosen, holds: holds_with(attack.holds, &early), through: true, ..attack })
}

/// The planning frame again, as `returns.rs` runs it: each option in turn with the plain jumps, then the extra ones, until one
/// lands with `THIN_MARGIN`; else the first that lands at all, else the first option's answer. The chosen option (index), turn,
/// and plan.
fn replay(pi: &str, fk: &'static FighterKit, f: &Flight, mut choice: Option<&mut Choice>, ff_row: &str) -> Option<(usize, u32, Option<Planned>)> {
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
            // A chosen hit's own option (`returns.rs` `chosen_extra`) may send a way none of the kit's hits does.
            let base = fk.hits_of(aerial).copied().find(|h| h.sends == way).unwrap_or_else(|| Hit { sends: way, ..*fk.hits_of(aerial).next().unwrap() });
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
    let kind: i32 = num(&m, "pk");
    // Each option's move, with the menu's choice where there is one.
    let attacks: Vec<(Move<'static>, bool)> = options
        .iter()
        .map(|(hit, _)| {
            let attack = fk.attack(hit);
            match choice.as_deref_mut().and_then(|c| with_choice(fk, attack, hit.aerial, kind, c)) {
                Some(a) => (a, true),
                None => (attack, false),
            }
        })
        .collect();
    let choice_mode = attacks.iter().any(|(_, c)| *c);
    let ff_auto = if ff_row == "no" { FastFall::Never } else { FastFall::Auto };
    let passes: Vec<(&[_], FastFall)> = if ff_row == "yes" {
        vec![(&PLAIN_STEPS[..], FastFall::Only), (&PLAIN_STEPS[..], FastFall::Never), (&EXTRA_STEPS[..], FastFall::Never)]
    } else {
        vec![(&PLAIN_STEPS[..], ff_auto), (&EXTRA_STEPS[..], ff_auto)]
    };
    let last_pass = passes.len() - 1;
    let mut cost = Cost::default();
    let mut so_far: Vec<Option<Planned>> = vec![None; options.len()];
    let mut chosen: Option<(usize, Planned)> = None;
    let mut first_try: Option<(usize, Option<Planned>)> = None;
    'passes: for (pass_n, (pass, ff_mode)) in passes.into_iter().enumerate() {
        let pass_i = if pass_n == last_pass { 1 } else { 0 };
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
            let attack = attacks[i].0;
            let jostle = Jostle { attack: fk.jostle_table(hit.aerial.name()), speed_now, way_now, ..partner_jostle };
            let kit = Kit { allow, attack, jostle, fast_fall: ff_mode, ..base };
            let p = plan_steps(&kit, from, facing_here, &target, turn_here + 1, pass, &mut cost);
            let best = match (lands(&so_far[i]), lands(&p)) {
                (Some(a), Some(b)) if a >= b => so_far[i],
                (Some(_), None) => so_far[i],
                (None, None) if so_far[i].is_some() => so_far[i],
                _ => p,
            };
            so_far[i] = best;
            if !choice_mode && lands(&best).map_or(false, |m| m >= THIN_MARGIN) {
                chosen = Some((i, best.unwrap()));
                break 'passes;
            }
            if first_try.is_none() {
                first_try = Some((i, best));
            }
        }
        if choice_mode && so_far.iter().any(|p| lands(p).map_or(false, |m| m >= THIN_MARGIN)) {
            break 'passes;
        }
    }
    // `DETAIL=<frame>`: each option's best plan on that planning frame.
    if std::env::var("DETAIL").ok().and_then(|d| d.parse::<u32>().ok()) == Some(now) {
        for (i, p) in so_far.iter().enumerate() {
            println!("  option {i} ({}, turned {}): {:?}", m["opts"].split(';').nth(i).unwrap_or("?"), options[i].1, p);
            // `TRACE=1`: its path, the push's shift and the target's predicted spot, per frame (offset from the planning frame).
            // `TRACE_PLAN=<the PO line's plan=...>` traces that plan (the one the game ran) in place of the replayed one.
            let p: Option<Planned> = match (*p, std::env::var("TRACE_PLAN")) {
                (Some(pp), Ok(t)) => {
                    let v: Vec<f32> = t.split(',').map(|w| w.parse().unwrap()).collect();
                    let mut q = pp.plan;
                    (q.jump_on, q.run, q.short, q.double_on, q.fast_fall_on, q.stick, q.attack_on, q.hit_on, q.hit_frame) =
                        (v[0] as u32, v[1] as u32, v[2] != 0.0, v[3] as u32, v[4] as u32, v[5] as i8, v[6] as u32, v[7] as u32, v[8] as u32);
                    Some(Planned { plan: q, ..pp })
                }
                (p, _) => p,
            };
            if let (Some(pl), true) = (p, std::env::var("TRACE").is_ok()) {
                let (hit, turns) = options[i];
                let turn_here = if turns { turn } else { 0 };
                let facing_here = if turns { -lr } else { lr };
                let from = Partner::Moving { x, y, vx, turning: turn_here > 0, run_room: if turns { room_back } else { room } };
                let jostle = Jostle { attack: fk.jostle_table(hit.aerial.name()), speed_now, way_now, ..partner_jostle };
                let kit = Kit { allow, attack: attacks[i].0, jostle, ..base };
                for (off, px, py, sh) in training_mod_partner::plan::trace(&kit, from, facing_here, &target, &pl.plan) {
                    let (tx, ty) = target.path.get(off as usize - 1).copied().unwrap_or((f32::NAN, f32::NAN));
                    let tj = target.jostle.get(off as usize - 1).copied().flatten();
                    println!("    f={} partner {px:.2},{py:.2} shift {sh:.2} -> {:.2} target {tx:.2},{ty:.2} tbox {tj:?} on {}", now + off, px + sh, kit.jostle.jump.len() > 0 && kit.jostle.attack.len() > 0);
                }
            }
        }
    }
    if choice_mode && chosen.is_none() {
        let mut best_m = f32::MIN;
        for (i, p) in so_far.iter().enumerate() {
            if let Some(m) = lands(p).filter(|&m| m >= THIN_MARGIN && m > best_m) {
                best_m = m;
                chosen = Some((i, p.unwrap()));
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
    let mut choice = match (std::env::var("HITS_DIR"), std::env::var("CHOICE_FILE")) {
        (Ok(dir), Ok(file)) => Some(Choice { dir, choices: HitChoices::parse(&std::fs::read_to_string(&file).unwrap_or_else(|e| panic!("{file}: {e}"))), hits: BTreeMap::new() }),
        _ => None,
    };
    let ff_row = std::env::var("FAST_FALL").unwrap_or_default();
    let (mut kits, mut files) = (BTreeMap::new(), BTreeMap::new());
    let mut skipped: BTreeMap<&str, u32> = BTreeMap::new();
    let (mut frames, mut same, mut shown) = (0, 0, 0);
    // `REPLAY_OUT=<file>`: every replayed frame's PO line and its time, to diff one planner against another (DTM #12).
    let mut out = std::env::var("REPLAY_OUT").ok().map(|f| std::fs::File::create(&f).unwrap_or_else(|e| panic!("{f}: {e}")));
    let bench: u32 = std::env::var("BENCH").ok().and_then(|b| b.parse().ok()).unwrap_or(1).max(1);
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
                // `BENCH=<n>`: plan the frame n times and keep the fastest, for before/after timing (DTM #12).
                let mut fastest = u128::MAX;
                let mut r = None;
                for _ in 0..bench {
                    let t0 = std::time::Instant::now();
                    r = replay(pi, fk, &flight, choice.as_mut(), &ff_row);
                    fastest = fastest.min(t0.elapsed().as_micros());
                }
                let mine = po(num(&m, "f"), m["opts"], &r);
                if let Some(out) = out.as_mut() {
                    use std::io::Write;
                    writeln!(out, "{} rep {} us={} | {}", path.rsplit(['/', '\\']).nth(2).unwrap_or(path), rep.tag, fastest, mine).unwrap();
                }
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
