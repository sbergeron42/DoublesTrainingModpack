//! Dash dances and fox trots (`plan::ground_leads`, `ground_path_led`) against the PC lane's dd captures (mod test_script.rs
//! kit_dash_dance, 2026-11-23): for each gm_dd_back_<k> / gm_dd_trot_<k> / gm_dd_bb_<k> / gm_dd_btrot_<k> item, the modelled lead
//! of that kind and k, then its second dash held, against the partner's logged x from its first stick input, frame for frame.
//!
//!     LOGS=<pc-lane runs dir> PREFIX=dd1 KINDS=<kinds.txt> KIT_DIR=<SD partner/kit> \
//!         cargo test --release --test check_leads -- --ignored --nocapture
use std::collections::BTreeMap;

use training_mod_partner::kit::{generated_kit_file, FighterKit};
use training_mod_partner::plan::{ground_leads, ground_path, ground_path_led, with_stick, Jostle, Kit, LeadKind, Move, Sends};
use training_mod_partner::zelda::ZELDA_KIT;

const NO_JOSTLE: Jostle<'static> = Jostle { jump: &[], fall: &[], double: &[], attack: &[], jump_from: 0.0, speed_now: 0.0, way_now: 0.0, double_on: 0 };
const NO_MOVE: Move<'static> =
    Move { boxes: &[], wanted_from: 0.0, wanted_below: f32::MAX, sends: Sends::Ahead, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };

fn kv(line: &str) -> BTreeMap<&str, &str> {
    line.split_whitespace().filter_map(|t| t.split_once('=')).collect()
}

#[test]
#[ignore]
fn check_leads() {
    let dir = std::env::var("LOGS").expect("LOGS");
    let prefix = std::env::var("PREFIX").unwrap_or("dd1".into());
    let kit_dir = std::env::var("KIT_DIR").unwrap_or_default();
    let frames: usize = std::env::var("FRAMES").ok().and_then(|v| v.parse().ok()).unwrap_or(22);
    let kinds: BTreeMap<String, i32> = std::fs::read_to_string(std::env::var("KINDS").expect("KINDS"))
        .unwrap()
        .lines()
        .filter_map(|l| {
            let mut w = l.split_whitespace();
            let k = w.next()?.parse().ok()?;
            Some((w.next()?.to_string(), k))
        })
        .collect();
    let rest = Kit { jostle: NO_JOSTLE, ..ZELDA_KIT };
    for fighter in ["captain", "mario", "inkling", "donkey"] {
        let Some(&kind) = kinds.get(fighter) else { continue };
        let text = generated_kit_file(kind).or_else(|| std::fs::read_to_string(format!("{kit_dir}/{kind}.kit")).ok());
        let Some(fk) = text.and_then(|t| FighterKit::parse(&t).ok()) else { println!("{fighter}: no kit"); continue };
        let fk: &'static FighterKit = Box::leak(Box::new(fk));
        let kit = fk.kit(NO_MOVE, &rest);
        let Ok(log) = std::fs::read_to_string(format!("{dir}/{prefix}-{fighter}/out/partner_reps.log")) else { continue };
        // item -> the partner's (x, stick x, status) from its first stick input
        let mut items: BTreeMap<String, Vec<(f32, f32, i32)>> = BTreeMap::new();
        let mut cur: Option<String> = None;
        for line in log.lines() {
            if let Some(rest) = line.strip_prefix("KIT item=") {
                let name = rest.split_whitespace().next().unwrap_or("").to_string();
                cur = (name.starts_with("gm_dd_") && !items.contains_key(&name)).then_some(name);
                if let Some(n) = &cur {
                    items.insert(n.clone(), Vec::new());
                }
                continue;
            }
            let Some(n) = &cur else { continue };
            if !line.starts_with("f=") || !line.contains(" e=2 ") {
                continue;
            }
            let m = kv(line);
            let (Some(x), Some(sx), Some(st)) = (m.get("x"), m.get("sx"), m.get("s")) else { continue };
            let v = items.get_mut(n).unwrap();
            let sx: f32 = sx.parse().unwrap();
            if v.is_empty() && sx == 0.0 {
                continue;
            }
            v.push((x.parse().unwrap(), sx, st.parse().unwrap()));
        }
        let mut worst_all = 0.0f32;
        for (name, rows) in &items {
            // A dash held at part stick from standing: `with_stick`, against every frame the stick is held (50).
            if let Some(v) = name.strip_prefix("gm_dd_hold_") {
                let Ok(v) = v.parse::<f32>() else { continue };
                let lr = if rows[0].1 > 0.0 { 1.0 } else { -1.0 };
                let path = ground_path(&with_stick(&kit, v / 127.0), rows[0].0, lr, false, 60, 60);
                let mut worst = 0.0f32;
                for t in 1..50usize.min(rows.len()) {
                    if (rows[t - 1].0 - rows[0].0).abs() > 45.0 {
                        break;
                    }
                    worst = worst.max((rows[t - 1].0 - path[t].x).abs());
                }
                worst_all = worst_all.max(worst);
                println!("{fighter} {name}: part stick, worst {:.3}", worst);
                continue;
            }
            let (kindl, back1, k) = if let Some(k) = name.strip_prefix("gm_dd_back_") {
                (LeadKind::Dance, false, k)
            } else if let Some(k) = name.strip_prefix("gm_dd_trot_") {
                (LeadKind::Trot, false, k)
            } else if let Some(k) = name.strip_prefix("gm_dd_bb_") {
                (LeadKind::Dance, true, k)
            } else if let Some(k) = name.strip_prefix("gm_dd_btrot_") {
                (LeadKind::Trot, true, k)
            } else {
                continue;
            };
            let Ok(k) = k.parse::<u32>() else { continue };
            if rows.len() < 3 {
                continue;
            }
            let lr = if rows[0].1 > 0.0 { 1.0 } else { -1.0 };
            let facing = if back1 { -lr } else { lr };
            let x0 = rows[0].0;
            let Some((way, back, lead)) = ground_leads(&kit, x0, facing).into_iter().find(|(_, _, l)| l.kind == kindl && l.k == k && l.back == back1) else {
                println!("{fighter} {name}: no lead modelled");
                continue;
            };
            // The model's x on ground_path's frame t (the first stick published on t = 0 shows in the log's row t - 1).
            let first = ground_path(&kit, x0, if back1 { -facing } else { facing }, back1, k, lead.pre + 1);
            let second = ground_path_led(&kit, lead.x, way, back, 40, 60, Some(&lead));
            let model = |t: usize| if t < lead.pre as usize { first[t].x } else { second[t - lead.pre as usize].x };
            let mut worst = 0.0f32;
            let mut line = String::new();
            // Up to the second dash's stick let go (the capture holds it 25 frames from k or k + 1), and short of the others.
            let held_to = rows.iter().enumerate().skip(k as usize + 2).find(|(_, r)| r.1 == 0.0).map_or(rows.len(), |(i, _)| i + 1);
            for t in (lead.pre as usize).max(1)..(lead.pre as usize + frames).min(rows.len()).min(held_to) {
                if (rows[t - 1].0 - x0).abs() > 50.0 {
                    break;
                }
                let e = rows[t - 1].0 - model(t);
                worst = worst.max(e.abs());
                if t >= lead.pre as usize && t < lead.pre as usize + 30 {
                    line.push_str(&format!(" {:+.2}", e));
                }
            }
            worst_all = worst_all.max(worst);
            println!("{fighter} {name}: pre {} worst {:.3}  second-dash errors{}", lead.pre, worst, line);
        }
        println!("{fighter}: worst {:.3}", worst_all);
    }
}
