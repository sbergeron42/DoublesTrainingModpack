//! The ground path against a run's logged frames (milestone 3, 2026-11-20, the user: "fix the dash back model"): for every rep of
//! a rep-matrix run whose ground plan dashed, `plan::ground_path` from where the partner stood, against the partner's logged x on
//! each frame (`f=... e=2` lines) up to the attack's first frame (ground_path's t = press + 2), then `ground_attack_path` from
//! there to the hit. Frames line up on the dash's first frame (status DASH 3 or TURN_DASH 7: ground_path's t = 2).
//!
//!     LOGS=<dir of <prefix>-<partner>-<target>/out/partner_reps.log> KINDS=<kinds.txt> KIT_DIR=<SD partner/kit> \
//!         cargo test --release --test check_ground_paths -- --ignored --nocapture
//!
//! Prints, per dash kind (forward, back, back turned), the mean and worst error along the dash's way at the attack's first frame and
//! at the hit, then the reps with the worst, each with its frame-by-frame error, status and speed.
use std::collections::BTreeMap;

use training_mod_partner::kit::{generated_kit_file, FighterKit, GroundMove};
use training_mod_partner::plan::{ground_attack_path, ground_path, Jostle, Kit, Move, Sends};
use training_mod_partner::zelda::ZELDA_KIT;

const ZELDA_KIND: i32 = 17;
const NO_JOSTLE: Jostle<'static> = Jostle { jump: &[], fall: &[], double: &[], attack: &[], jump_from: 0.0, speed_now: 0.0, way_now: 0.0, double_on: 0 };
const NO_MOVE: Move<'static> =
    Move { boxes: &[], wanted_from: 0.0, wanted_below: f32::MAX, sends: Sends::Ahead, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };

fn kv(line: &str) -> BTreeMap<&str, &str> {
    line.split_whitespace().filter_map(|t| t.split_once('=')).collect()
}

#[test]
#[ignore]
fn check_ground_paths() {
    let dir = std::env::var("LOGS").expect("LOGS");
    let kit_dir = std::env::var("KIT_DIR").unwrap_or_default();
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
    // kind of dash -> (count, sum of |err| at the attack's first frame, worst, sum at the hit, worst)
    let mut stats: BTreeMap<String, (u32, f32, f32, f32, f32)> = BTreeMap::new();
    let mut worst: Vec<(f32, String)> = Vec::new();
    // group -> (count, sum of signed err at the hit, sum of |err|)
    let mut groups: BTreeMap<String, (u32, f32, f32)> = BTreeMap::new();
    let mut runs: Vec<_> = std::fs::read_dir(&dir).unwrap().filter_map(|e| e.ok()).map(|e| e.path()).collect();
    runs.sort();
    for run in runs {
        let name = run.file_name().unwrap().to_string_lossy().to_string();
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
        let Ok(log) = std::fs::read_to_string(run.join("out/partner_reps.log")) else { continue };
        // The partner's frames: frame -> (status, x, vx, lr).
        let mut frames: BTreeMap<u32, (i32, f32, f32, f32)> = BTreeMap::new();
        for l in log.lines().filter(|l| l.starts_with("f=") && l.contains(" e=2 ")) {
            let m = kv(l);
            let (Ok(f), Ok(s), Ok(x), Ok(vx), Ok(lr)) =
                (m["f"].parse::<u32>(), m["s"].parse::<i32>(), m["x"].parse::<f32>(), m["vx"].parse::<f32>(), m["lr"].parse::<f32>())
            else {
                continue;
            };
            frames.insert(f, (s, x, vx, lr));
        }
        for rep in log.lines().filter(|l| l.starts_with("REP ") && l.contains(" tag=1")) {
            let r = kv(rep);
            let Some(mv) = r.get("ground").and_then(|g| GroundMove::parse(g)) else { continue };
            let Some(plan) = r.get("ground_plan").filter(|p| **p != "none") else { continue };
            let p: Vec<&str> = plan.split(',').collect();
            if p.len() < 11 || p[1] != "1" {
                continue;
            }
            let back = p[2] == "1";
            let turned = p.get(12) == Some(&"1");
            let (hold, press): (u32, u32) = (p[3].parse().unwrap(), p[4].parse().unwrap());
            let plan_lr: f32 = p[5].parse().unwrap();
            let way = if turned { -plan_lr } else { plan_lr };
            let Ok(taken) = r.get("taken").unwrap_or(&"-1").parse::<u32>() else { continue };
            // The dash's first frame: ground_path's t = 2.
            let Some((&f2, _)) = frames.range(taken..taken + 12).find(|(_, v)| v.0 == 3 || v.0 == 7) else { continue };
            let at = |t: u32| frames.get(&(f2 + t - 2)).copied();
            let Some((_, x0, _, _)) = at(0) else { continue };
            let path = ground_path(&base, x0, way, back, hold, press + 3);
            let kind_name = format!("{} {}", if back { "dash back" } else { "dash" }, if turned { "turned" } else { "" }).trim().to_string();
            let mut trace = Vec::new();
            for t in 0..=press + 2 {
                if let Some((s, x, vx, _)) = at(t) {
                    let e = (x - path[t as usize].x) * way;
                    trace.push(format!("t{t}:{e:+.2}/s{s}/v{:.2}~{:.2}", vx.abs(), path[t as usize].speed));
                }
            }
            // A press on the brake's first two frames came out late (plan::BRAKE_ATTACK_FROM): the planner no longer makes it.
            if at(press).map(|v| v.0) == Some(5) && press <= hold + 3 && std::env::var("ALL_PRESSES").is_err() {
                continue;
            }
            let Some((_, xa, _, _)) = at(press + 2) else { continue };
            let ea = (xa - path[press as usize + 2].x) * way;
            // The attack from its first frame to the hit (or 20 frames).
            let motion = fk.ground_motion(mv);
            // plan_ground's rule: out of the run's brake (5) or standing (0), a smash's start loses the brake once a frame.
            let motion = if matches!(at(press).map(|v| v.0), Some(5) | Some(0)) && std::env::var("OLD_BRAKE").is_err() {
                training_mod_partner::plan::GroundMotion { start_brake: 1.0, ..motion }
            } else {
                motion
            };
            let f1 = path[press as usize + 2];
            let attack_lr = plan_lr;
            let hit_frame: u32 = p[7].parse().unwrap_or(0);
            // Up to the attack frame before the logged hit: from the hit on, the hitlag holds the partner where it is.
            let first_attack_frame = f2 - 1 + press; // attack frame k shows on first_attack_frame + k
            let before_hit = r.get("hit").and_then(|h| h.parse::<i64>().ok()).filter(|&h| h > first_attack_frame as i64 + 1).map(|h| (h - first_attack_frame as i64 - 1) as u32);
            let n = before_hit.map_or(hit_frame, |b| b.min(hit_frame.max(1))).max(1).min(40);
            let kit = Kit { attack: fk.ground_attack(fk.ground_hits_of(mv).next().unwrap()), ..base };
            // plan_ground's DASH_TILT_KEEP: a jab or tilt pressed in a dash (3) or a dash back (7) keeps 2/3 of the speed.
            let keep = match (at(press).map(|v| v.0), motion.kind) {
                (Some(3) | Some(7), training_mod_partner::plan::GroundKind::Jab | training_mod_partner::plan::GroundKind::Tilt)
                    if std::env::var("OLD_KEEP").is_err() =>
                {
                    training_mod_partner::plan::DASH_TILT_KEEP
                }
                _ => 1.0,
            };
            let apath = ground_attack_path(&kit, &motion, attack_lr, f1.x, way * f1.speed * keep, n);
            let eh = match at(press + 1 + n) {
                Some((_, xh, _, _)) => (xh - apath[n as usize - 1].0) * way,
                None => f32::NAN,
            };
            // By the move and what the partner was doing on the press's frame (the logged status: 3 dash, 4 run, 5 brake, 0 wait).
            let st = at(press).map_or(-1, |v| v.0);
            if eh.is_finite() {
                let who = if std::env::var("BY_FIGHTER").is_ok() { format!(" | {}", parts[1]) } else { String::new() };
                let g = groups.entry(format!("{kind_name} | {} | status {st}{who}", mv.name())).or_default();
                g.0 += 1;
                g.1 += eh;
                g.2 += eh.abs();
            }
            // FILTER=<text>: print the matching reps' attack frames, logged move against the model's, frame by frame.
            if let Ok(fl) = std::env::var("FILTER") {
                let label = format!("{} {} {kind_name} status {st}", parts[1], mv.name());
                if fl.split(',').all(|w| label.contains(w)) {
                    let mut moves = Vec::new();
                    for k in 1..=n.min(16) {
                        let (Some(a), Some(b)) = (at(press + k), at(press + 1 + k)) else { break };
                        let model = if k == 1 { (apath[0].0 - path[press as usize + 1].x) * way } else { (apath[k as usize - 1].0 - apath[k as usize - 2].0) * way };
                        moves.push(format!("f{k}:{:+.2}~{:+.2}/s{}", (b.1 - a.1) * way, model, b.0));
                    }
                    println!("{label} rep {} hold {hold} press {press} lr {attack_lr} way {way}: path {}\n    attack {}", r["rep"], trace.join(" "), moves.join(" "));
                }
            }
            let e = stats.entry(kind_name.clone()).or_default();
            e.0 += 1;
            e.1 += ea.abs();
            e.2 = e.2.max(ea.abs());
            if eh.is_finite() {
                e.3 += eh.abs();
                e.4 = e.4.max(eh.abs());
            }
            worst.push((
                ea.abs().max(if eh.is_finite() { eh.abs() } else { 0.0 }),
                format!(
                    "{name} rep {} {} {kind_name} hold {hold} press {press} -> {} | first frame {ea:+.2}, hit (attack frame {n}) {eh:+.2}\n    {}",
                    r["rep"],
                    mv.name(),
                    r["reason"],
                    trace.join(" ")
                ),
            ));
        }
    }
    println!("{:<18} {:>5} {:>12} {:>8} {:>12} {:>8}", "dash", "reps", "mean@attack", "worst", "mean@hit", "worst");
    for (k, (n, s1, w1, s2, w2)) in &stats {
        println!("{k:<18} {n:>5} {:>12.3} {w1:>8.2} {:>12.3} {w2:>8.2}", s1 / *n as f32, s2 / *n as f32);
    }
    println!("by move and the status on the press (mean signed error at the hit; negative: short of the model):");
    for (k, (n, s, a)) in &groups {
        if *n >= 2 {
            println!("  {k:<48} {n:>4} reps, mean {:+.2}, mean |err| {:.2}", s / *n as f32, a / *n as f32);
        }
    }
    worst.sort_by(|a, b| b.0.total_cmp(&a.0));
    for (_, w) in worst.iter().take(std::env::var("SHOW").ok().and_then(|v| v.parse().ok()).unwrap_or(12)) {
        println!("{w}");
    }
}
