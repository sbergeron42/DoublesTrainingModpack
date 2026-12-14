//! Milestone 3: ground attacks in the kits and the planner (SSBU Reversing Agent docs/PARTNER_GROUND.md).

use training_mod_partner::kit::*;
use training_mod_partner::plan::*;
use training_mod_partner::zelda::ZELDA_KIT;

fn kit_of(kind: i32) -> FighterKit {
    FighterKit::parse(&generated_kit_file(kind).unwrap()).unwrap()
}

fn close(got: &[(f32, f32)], want: &[f32]) {
    assert_eq!(got.len(), want.len(), "{got:?}");
    for (k, ((x, _), w)) in got.iter().zip(want).enumerate() {
        assert!((x - w).abs() < 0.001, "frame {}: {x} against {w} ({got:?})", k + 1);
    }
}

#[test]
fn the_built_in_kits_read_their_ground_moves() {
    for kind in [0, 6, 7, 13] {
        let k = kit_of(kind);
        for g in GROUND_MOVES {
            // Every straight move of these five was captured, and the movement rule had all of them exactly. An angled one is
            // planned wherever the fighter has it (Fox's forward smash doesn't angle: no boxes).
            let has = k.ground_boxes.iter().any(|b| b.mv == g);
            let grab = matches!(g, GroundMove::Grab | GroundMove::DashGrab | GroundMove::PivotGrab);
            // Plain specials (TAIGA-1-US-6), like the grabs, only where the kit has their lines.
            let special = matches!(g.kind(), training_mod_partner::plan::GroundKind::Special | training_mod_partner::plan::GroundKind::SpecialRun);
            assert!(k.ground_planned(g) == ((g.angle() == 0 && !grab && !special) || has), "{} {}: {:?} {:?}", k.name, g.name(), k.ground_check, k.ground_moves);
        }
        // Mario's and Kirby's forward tilts angle (Fox's and Peach's don't).
        assert!(matches!(kind, 7 | 13) || k.ground_planned(GroundMove::FtiltHi), "{}", k.name);
        assert!(k.ground_hits_of(GroundMove::Ftilt).count() > 0, "{}", k.name);
    }
    // Zelda's go with her captured kit.
    let zelda = FighterKit::parse(&format!("{}{}", kit_file("zelda").unwrap(), ground_kit_file(17))).unwrap();
    assert!(zelda.ground_planned(GroundMove::Usmash));
    assert!(zelda.ground_hits_of(GroundMove::Dtilt).count() > 0);
}

#[test]
fn a_ground_attack_moves_the_partner_as_the_captures_have_it() {
    let k = kit_of(0);
    let path = |g: GroundMove, x1: f32, v1: f32, n: u32| {
        let hit = k.ground_hits_of(g).next().unwrap();
        let kit = k.kit(k.ground_attack(hit), &ZELDA_KIT);
        ground_attack_path(&kit, &k.ground_motion(g), 1.0, x1, v1, n)
    };
    // Mario's forward tilt from standing at 10 (its motion moves him: his root, 6 units out and back).
    close(&path(GroundMove::Ftilt, 10.0, 0.0, 6), &[10.0, 11.25, 13.311, 15.1136, 16.0, 16.0]);
    // Out of a dash let go (gm_dash_stop_ftilt): the root from where its first frame is.
    close(&path(GroundMove::Ftilt, 32.514, 0.6821, 5), &[32.514, 33.764, 35.825, 37.6276, 38.514]);
    // His up smash pressed on the dash's second frame (gm_dash_usmash_2): its 6-frame start and the smash's first frame slide at
    // twice his ground brake (0.102), then its root.
    close(
        &path(GroundMove::Usmash, 13.872, 1.936, 9),
        &[13.872, 15.604, 17.132, 18.456, 19.576, 20.492, 21.204, 19.785, 18.4345],
    );
    // A move whose motion doesn't move the fighter slides on, less the brake: Fox's up smash (gm_dash_usmash_2, his 0.115).
    let fox = kit_of(7);
    let hit = fox.ground_hits_of(GroundMove::Usmash).next().unwrap();
    let kit = fox.kit(fox.ground_attack(hit), &ZELDA_KIT);
    let m = fox.ground_motion(GroundMove::Usmash);
    assert!(!m.moves && m.start == 2, "{m:?}");
    close(&ground_attack_path(&kit, &m, 1.0, 14.18, 2.09, 5), &[14.18, 16.04, 17.67, 19.185, 20.585]);
}

/// A target hovering at (x, y) for 60 frames: it doesn't land.
fn hovering(x: f32, y: f32) -> Vec<(f32, f32)> {
    vec![(x, y); 60]
}

fn target(path: &[(f32, f32)]) -> Target<'_> {
    Target {
        path,
        lands: None,
        you_x: -100.0,
        stun: &[],
        percent: 60.0,
        weight: 98.0,
        gravity: 0.0,
        shapes: &[],
        hurt: DEFAULT_HURT,
        grow: 0.0,
        jostle: &[],
    }
}

#[test]
fn the_partner_attacks_where_it_stands_or_dashes_there_first() {
    let k = kit_of(0);
    let plan = |g: GroundMove, path: &[(f32, f32)]| {
        let hit = *k.ground_hits_of(g).last().unwrap();
        let kit = k.kit(k.ground_attack(&hit), &ZELDA_KIT);
        plan_ground(&kit, &k.ground_motion(g), 10.0, 0.0, 1.0, (200.0, 200.0), (200.0, 200.0), None, &target(path), 1)
    };
    // In reach of his forward tilt where he stands: no dash.
    let p = plan(GroundMove::Ftilt, &hovering(28.0, 3.0)).unwrap();
    assert_eq!(p.miss, None, "{p:?}");
    assert!(!p.plan.dash, "{p:?}");
    // 40 ahead: a dash first; a dash attack can come out of it.
    let p = plan(GroundMove::DashAttack, &hovering(50.0, 4.0)).unwrap();
    assert_eq!(p.miss, None, "{p:?}");
    assert!(p.plan.dash && !p.plan.back && p.plan.lr == 1.0, "{p:?}");
    // 40 behind: a dash back, which turns him round.
    let p = plan(GroundMove::Ftilt, &hovering(-30.0, 3.0)).unwrap();
    assert_eq!(p.miss, None, "{p:?}");
    assert!(p.plan.dash && p.plan.back && p.plan.lr == -1.0, "{p:?}");
    // Asked to face right (it sends ahead, toward you there): no dash back, but a run back past it and the run's turnaround
    // (2026-11-22, Mario's turn_run): the forward tilt facing right, out of the turn.
    let hit = *k.ground_hits_of(GroundMove::Ftilt).last().unwrap();
    let kit = k.kit(k.ground_attack(&hit), &ZELDA_KIT);
    let behind = hovering(-30.0, 3.0);
    let p = plan_ground(&kit, &k.ground_motion(GroundMove::Ftilt), 10.0, 0.0, 1.0, (200.0, 200.0), (200.0, 200.0), Some(1.0), &target(&behind), 1);
    let p = p.unwrap();
    assert!(p.miss.is_none() && p.plan.turn_run && p.plan.back && p.plan.lr == 1.0, "{p:?}");
    // The table's values don't move the plan (2026-11-23: the turnaround is `turn_run_moves`' rule; Little Mac's measured tilt start,
    // 0.7 past his table's rule, was the rule's in the game, PC lane tr6B): only whether there is one.
    let rule = format!("{:?}", p.plan);
    let mut far = kit.turn_run_f.to_vec();
    far.truncate(5);
    far.push(far[4] - kit.ground_brake + 0.7);
    let slid = training_mod_partner::plan::Kit { turn_run_f: &far, ..kit };
    let p = plan_ground(&slid, &k.ground_motion(GroundMove::Ftilt), 10.0, 0.0, 1.0, (200.0, 200.0), (200.0, 200.0), Some(1.0), &target(&behind), 1);
    let p = p.unwrap();
    assert!(p.miss.is_none() && p.plan.turn_run && format!("{:?}", p.plan) == rule, "{p:?} vs {rule}");
    // Without the turnaround table: nothing reaches, as before.
    let plain = training_mod_partner::plan::Kit { turn_run: &[], turn_run_f: &[], ..kit };
    let p = plan_ground(&plain, &k.ground_motion(GroundMove::Ftilt), 10.0, 0.0, 1.0, (200.0, 200.0), (200.0, 200.0), Some(1.0), &target(&behind), 1);
    assert!(p.map_or(true, |p| p.miss.is_some() && p.plan.lr == 1.0), "{p:?}");
    // Out of the stage's room: no dash that far.
    let hit = *k.ground_hits_of(GroundMove::DashAttack).last().unwrap();
    let kit = k.kit(k.ground_attack(&hit), &ZELDA_KIT);
    let far = hovering(50.0, 4.0);
    // (Every dash that reaches runs past it: nothing to try.)
    let p = plan_ground(&kit, &k.ground_motion(GroundMove::DashAttack), 10.0, 0.0, 1.0, (10.0, 10.0), (10.0, 10.0), None, &target(&far), 1);
    assert!(p.map_or(true, |p| p.miss.is_some()), "{p:?}");
}

#[test]
fn a_ground_plan_takes_little_time() {
    let k = kit_of(0);
    let far = hovering(40.0, 6.0);
    let t = std::time::Instant::now();
    let mut n = 0;
    for hit in k.ground_hits.iter().filter(|h| k.ground_planned(h.mv)) {
        let kit = k.kit(k.ground_attack(hit), &ZELDA_KIT);
        let _ = plan_ground(&kit, &k.ground_motion(hit.mv), 10.0, 0.0, 1.0, (200.0, 200.0), (200.0, 200.0), None, &target(&far), 1);
        n += 1;
    }
    let us = t.elapsed().as_micros();
    println!("{n} ground hits planned in {us} us against a target hovering 30 ahead");
    // Falling from 25 up, 30 ahead, landing on offset 25: the search stops at what lands first.
    let falling: Vec<(f32, f32)> = (1..=25).map(|i| (40.0, 25.0 - i as f32)).collect();
    let t = std::time::Instant::now();
    for hit in k.ground_hits.iter().filter(|h| k.ground_planned(h.mv)) {
        let kit = k.kit(k.ground_attack(hit), &ZELDA_KIT);
        let _ = plan_ground(&kit, &k.ground_motion(hit.mv), 10.0, 0.0, 1.0, (200.0, 200.0), (200.0, 200.0), None, &Target { lands: Some(24), ..target(&falling) }, 1);
    }
    println!("{n} ground hits planned in {} us against one falling, landing on offset 25", t.elapsed().as_micros());
}

#[test]
#[ignore]
fn show_marios_ground_hits() {
    let kind: i32 = std::env::var("KIND").ok().and_then(|v| v.parse().ok()).unwrap_or(0);
    let k = match std::env::var("KIT") {
        Ok(path) => FighterKit::parse(&std::fs::read_to_string(path).unwrap()).unwrap(),
        Err(_) => kit_of(kind),
    };
    for h in &k.ground_hits {
        println!("{:?}", h);
    }
    for (g, why) in &k.ground_skipped {
        println!("skipped {} {why}", g.name());
    }
    for b in k.ground_air_boxes(GroundMove::Ftilt) {
        println!("ftilt f={} id={} x={} y={} r={} dmg={}", b.frame, b.id, b.forward, b.up, b.radius, b.damage);
    }
}

/// The SD card's kits with their ground lines (the agent repo's `hurtfiles/ground_kit_sd.py`) read, and their aerial hits are the
/// same as without them:
///     KIT_DIR=<m3 kits> KIT_DIR_M2=<the same kits without> cargo test --release --test test_ground sd_kits -- --ignored --nocapture
#[test]
#[ignore]
fn sd_kits_read_with_their_ground_lines() {
    let dir = std::env::var("KIT_DIR").expect("KIT_DIR");
    let m2 = std::env::var("KIT_DIR_M2").ok();
    let (mut kits, mut planned, mut hits) = (0, 0, 0);
    let mut none: Vec<String> = Vec::new();
    let mut no_hit: std::collections::BTreeMap<&str, u32> = std::collections::BTreeMap::new();
    for e in std::fs::read_dir(&dir).unwrap() {
        let p = e.unwrap().path();
        if p.extension().map_or(true, |x| x != "kit") {
            continue;
        }
        let k = FighterKit::parse(&std::fs::read_to_string(&p).unwrap()).unwrap_or_else(|e| panic!("{}: {e}", p.display()));
        if let Some(m2) = &m2 {
            let old = FighterKit::parse(&std::fs::read_to_string(std::path::Path::new(m2).join(p.file_name().unwrap())).unwrap()).unwrap();
            assert_eq!(old.hits, k.hits, "{}", k.name);
        }
        kits += 1;
        let n = GROUND_MOVES.iter().filter(|g| k.ground_planned(**g)).count();
        planned += n;
        hits += k.ground_hits.iter().filter(|h| k.ground_planned(h.mv)).count();
        if n == 0 {
            none.push(k.name.clone());
        }
        for g in GROUND_MOVES.iter().filter(|g| k.ground_planned(**g)) {
            if k.ground_hits_of(*g).count() == 0 {
                let why = k.ground_skipped.iter().filter(|(m, _)| m == g).map(|(_, w)| w.as_str()).collect::<Vec<_>>();
                let kind = if why.iter().any(|w| w.contains("does as much")) {
                    "same damage"
                } else if why.iter().any(|w| w.contains("not planned yet")) {
                    "a way not planned"
                } else {
                    "only holds"
                };
                *no_hit.entry(kind).or_insert(0) += 1;
                if std::env::var("SHOW").is_ok() {
                    println!("{} {}: {kind}: {:?}", k.name, g.name(), why);
                }
            }
        }
    }
    println!("{kits} kits: {planned} ground moves planned ({hits} hits); none planned for {none:?}; planned moves with no hit: {no_hit:?}");
}

#[test]
fn zeldas_up_smash_plans_in_little_time() {
    // Her up smash follows its holds (a multi-hit): the slowest ground plan on the PC lane's recomp (100 ms, m3d).
    let k = FighterKit::parse(&format!("{}{}", kit_file("zelda").unwrap(), ground_kit_file(17))).unwrap();
    let falling: Vec<(f32, f32)> = (1..=30).map(|i| (30.0 - i as f32 * 0.3, 30.0 - i as f32)).collect();
    let t = std::time::Instant::now();
    let mut found = 0;
    for hit in k.ground_hits.iter().filter(|h| h.mv == GroundMove::Usmash) {
        let kit = k.kit(k.ground_attack(hit), &ZELDA_KIT);
        let p = plan_ground(&kit, &k.ground_motion(hit.mv), 10.0, 0.0, 1.0, (200.0, 200.0), (200.0, 200.0), None, &Target { lands: Some(29), ..target(&falling) }, 1);
        found += p.map_or(0, |p| p.miss.is_none() as u32);
    }
    println!("Zelda's up smash: {found} plans in {} us", t.elapsed().as_micros());
}

/// Mario's walk from the second ground capture (2026-11-20, gm_walk_opt3: 107 of 127 for 2 frames, then full).
const MARIO_WALK: [f32; 23] = [
    0.2289, 0.3359, 0.4393, 0.5311, 0.4982, 0.558, 0.6122, 0.6616, 0.7064, 0.7472, 0.7843, 0.818, 0.8486, 0.86, 0.9756, 1.164, 1.2881,
    1.3708, 1.4103, 1.3918, 1.2952, 1.1331, 1.0113,
];

#[test]
fn a_walk_moves_as_the_capture_has_it() {
    let k = kit_of(0);
    let hit = *k.ground_hits_of(GroundMove::Dsmash).next().unwrap();
    let kit = Kit { walk: &MARIO_WALK, ..k.kit(k.ground_attack(&hit), &ZELDA_KIT) };
    // Walked 12 frames (the stick on t = 0 to 11), an attack's input on t = 12: the capture's gm_walk_dsmash, frame for frame.
    let path = ground_walk_path(&kit, 0.0, 1.0, 12, 20);
    let moves: Vec<f32> = path.windows(2).map(|w| w[1].x - w[0].x).collect();
    let want = [0.0, 0.0, 0.2289, 0.3359, 0.4393, 0.5311, 0.4982, 0.558, 0.6122, 0.6616, 0.7064, 0.7472, 0.7843, 0.6823, 0.5803, 0.4783];
    for (t, w) in want.iter().enumerate() {
        assert!((moves[t] - w).abs() < 0.001, "t {}: {} against {w} ({moves:?})", t + 1, moves[t]);
    }
    assert_eq!(path[2].state, Ground::Walk);
    assert_eq!(path[13].state, Ground::Walk);
    assert_eq!(path[14].state, Ground::Stopped);
    assert!(ground_starts(Ground::Walk).allows(GroundKind::DownSmash) && !ground_starts(Ground::Walk).allows(GroundKind::DashAttack));
}

#[test]
fn a_walk_reaches_a_down_smash_that_standing_cannot() {
    let k = kit_of(0);
    let hit = *k.ground_hits_of(GroundMove::Dsmash).next().unwrap();
    let with = |walk: &'static [f32]| {
        let kit = Kit { walk, ..k.kit(k.ground_attack(&hit), &ZELDA_KIT) };
        // Hovering low beyond the down smash's reach from standing for 24 frames, then gone: too soon for a dash to run, brake and
        // smash (a run's brake lets the down smash out since the second ground capture).
        let mut near = vec![(24.0, 2.0); 24];
        near.extend(vec![(500.0, 500.0); 16]);
        // You beyond it: the down smash sends it away from the partner, toward you.
        let t = Target { you_x: 300.0, ..target(&near) };
        plan_ground(&kit, &k.ground_motion(GroundMove::Dsmash), 0.0, 0.0, 1.0, (200.0, 200.0), (200.0, 200.0), None, &t, 1)
    };
    let without = with(&[]);
    assert!(without.map_or(true, |p| p.miss.is_some()), "{without:?}");
    let walked = with(&MARIO_WALK).unwrap();
    assert_eq!(walked.miss, None, "{walked:?}");
    assert!(walked.plan.walk && !walked.plan.dash, "{walked:?}");
}

/// Captain Falcon's up smash: Hit 1's 12% boxes (one launching, one of set knockback 10) used to leave its up tier skipped. Hit 2
/// (frames 28-29) is now a hit of its own, through Hit 1's boxes as holds (`kit::late_hit`).
#[test]
fn falcons_up_smash_plans_hit_2_through_hit_1() {
    let dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../SSBU Reversing Agent/.lab/partner/airs/box/stage/m3t-in/kit-ft2/11.kit");
    let Ok(text) = std::fs::read_to_string(&dir) else { return };
    let k = FighterKit::parse(&text).unwrap();
    let late: Vec<_> = k.ground_hits_of(GroundMove::Usmash).filter(|h| h.late).collect();
    assert_eq!(late.len(), 1, "{:?}", k.ground_hits_of(GroundMove::Usmash).collect::<Vec<_>>());
    let h = late[0];
    assert_eq!((h.damage, h.wanted_from), ((13.0, 14.0), 12.5));
    let m = k.ground_attack(h);
    assert!(m.chosen.iter().all(|&(f, _)| f >= 28) && m.holds.iter().all(|h| h.frame < 28) && m.holds.len() == 7, "{:?} {:?}", m.chosen, m.holds);
}

/// A jump-canceled up smash turned against a dash back and a dash (`plan::jc_slide`) moves as Fox's capture has it (jc4, 2026-11-22):
/// out of a dash back at 2.09, 1.975 and 1.860 in the jump squat, then 1.630 on the up smash's first frame; out of a dash, 1.285,
/// 1.170, then 1.055.
#[test]
fn a_jump_canceled_up_smash_slides_as_foxs_capture() {
    use training_mod_partner::plan::{jc_slide, GroundKind, GroundMotion};
    let fox = kit_of(7);
    let hit = fox.ground_hits_of(GroundMove::Usmash).next().unwrap();
    let k = fox.kit(fox.ground_attack(hit), &ZELDA_KIT);
    assert!((k.ground_brake - 0.115).abs() < 1e-4, "{}", k.ground_brake);
    let m = GroundMotion { kind: GroundKind::UpSmash, moves: false, start: 2, start_brake: 2.0, lead: 0, reverses: false, first_step: 0.0, skip: 0, carry: None, rev: None, turn: None, wave: None, rev_on: None, detach: 0, jc_carry: None };
    let (x1, v1, mm) = jc_slide(&k, &m, 0.0, 2.09, 1.0, true);
    assert!((v1 - 1.630).abs() < 0.002 && (x1 - (1.975 + 1.860 + 1.630)).abs() < 0.005, "{x1} {v1}");
    assert_eq!((mm.start, mm.start_brake), (1, 2.0));
    let (x1, v1, mm) = jc_slide(&k, &m, 0.0, 2.09, 1.0, false);
    assert!((v1 - 1.055).abs() < 0.003 && (x1 - (1.285 + 1.170 + 1.055)).abs() < 0.008, "{x1} {v1}");
    assert_eq!(mm.start_brake, 1.0);
}

/// Grab returns (2026-11-22): Captain Falcon's kit with his `.ggrab` lines (SSBU Reversing Agent `hurtfiles/cast_grab.py`) plans the
/// standing and the dash grab, one hit each from the airborne capsule.
#[test]
fn falcons_grabs_read_as_ground_moves() {
    let base = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../SSBU Reversing Agent/.lab/partner");
    let (Ok(kit), Ok(grab)) = (std::fs::read_to_string(base.join("airs/box/stage/m3t-in/kit-ft2/11.kit")),
                               std::fs::read_to_string(base.join("hurtfiles/cast_kit/ground/captain.ggrab"))) else { return };
    let k = FighterKit::parse(&format!("{kit}{grab}")).unwrap();
    for g in [GroundMove::Grab, GroundMove::DashGrab, GroundMove::PivotGrab] {
        assert!(k.ground_planned(g), "{}", g.name());
        let hits: Vec<_> = k.ground_hits_of(g).collect();
        assert_eq!(hits.len(), 1, "{} {:?}", g.name(), hits);
        // Only the airborne capsule (id 1) can meet a launched target.
        assert!(k.ground_air_boxes(g).iter().all(|b| b.id == 1), "{:?}", k.ground_air_boxes(g));
    }
}

#[test]
fn dash_dances_and_fox_trots_move_as_captured() {
    // Mario (PC lane dd1, 2026-11-23): the stick back on his dash's frame 3, then a fox trot let go on frame 10.
    let k = kit_of(0);
    let hit = *k.ground_hits_of(GroundMove::Ftilt).last().unwrap();
    let kit = k.kit(k.ground_attack(&hit), &ZELDA_KIT);
    let leads = ground_leads(&kit, 0.0, 1.0);
    let (way, back, d) = *leads.iter().find(|(_, _, l)| l.kind == LeadKind::Dance && l.k == 3 && !l.back).unwrap();
    assert!(way == -1.0 && back && d.pre == 3, "{d:?}");
    // The turn dash's frame moves the dash's 1.936, then 0.67 of it less his brake (0.102) once and twice, then 1.936 less that
    // last slide the other way.
    let path = ground_path_led(&kit, d.x, way, back, 20, 10, Some(&d));
    let moves: Vec<f32> = (2..7).map(|t| path[t].x - path[t - 1].x).collect();
    for (got, want) in moves.iter().zip([1.936, 1.1951, 1.0931, -0.8429, -0.8429]) {
        assert!((got - want).abs() < 0.001, "{moves:?}");
    }
    // Back on frame 6: the turn waits for frame 15 (the plan's dash starts 14 frames in).
    assert!(leads.iter().any(|(_, _, l)| l.kind == LeadKind::Dance && l.k == 6 && l.pre == 14));
    // His dash is a run from frame 11: no dance from frame 14 and no trot let go after 10.
    assert!(!leads.iter().any(|(_, _, l)| l.kind == LeadKind::Dance && l.k == 14 && !l.back));
    let trots: Vec<u32> = leads.iter().filter(|(_, _, l)| l.kind == LeadKind::Trot && !l.back).map(|(_, _, l)| l.k).collect();
    assert_eq!(trots, vec![10]);
    let (_, _, t) = *leads.iter().find(|(_, _, l)| l.kind == LeadKind::Trot && !l.back).unwrap();
    assert_eq!(t.pre, 15);
}

#[test]
fn the_run_turnaround_moves_as_captured() {
    // Mario out of his 1.76 run (PC lane dd9, 2026-11-23): an up tilt on the turnaround's 2nd frame, and on its 1st.
    let k = kit_of(0);
    let hit = *k.ground_hits_of(GroundMove::Ftilt).last().unwrap();
    let kit = k.kit(k.ground_attack(&hit), &ZELDA_KIT);
    for (sticks, want) in [([1.0, 0.0, 0.0], [1.6062, 1.7822, 1.6802, 1.5782, 1.4762]), ([0.0, 0.0, 0.0], [1.6062, 1.834, 1.732, 1.63, 1.528])] {
        let got = turn_run_moves(&kit, 1.76, sticks);
        for (g, w) in got.iter().zip(want) {
            assert!((g - w).abs() < 0.001, "{got:?} against {want:?}");
        }
    }
}

#[test]
fn a_forward_tilt_out_of_the_turnaround_slides_under_its_root() {
    // Mario's forward tilt facing left out of the run's turnaround, its first frame moving 1.474 back along the run (PC lane tr5C
    // rep 3, 2026-11-23): each later frame moved its root and the slide, 1.372, 1.270, 1.168, 1.066 (ground_brake 0.102 a frame).
    let k = kit_of(0);
    let hit = *k.ground_hits_of(GroundMove::Ftilt).last().unwrap();
    let kit = k.kit(k.ground_attack(&hit), &ZELDA_KIT);
    let m = k.ground_motion(GroundMove::Ftilt);
    assert!(m.moves && m.reverses);
    let slides = ground_attack_path(&kit, &GroundMotion { moves: false, ..m }, -1.0, 0.0, 1.474, 6);
    let root = ground_attack_path(&kit, &m, -1.0, 0.0, 1.474, 6);
    for (n, want) in [1.372, 1.270, 1.168, 1.066].iter().enumerate() {
        let got = (slides[n + 1].0 - slides[n].0) - (root[n + 1].0 - root[n].0);
        assert!((got - want).abs() < 0.002, "frame {}: {got} against {want}", n + 2);
    }
}

#[test]
fn the_turnaround_starts_from_the_runs_next_speed() {
    // Little Mac's run (run_start 2.464, 2.5242, then 2.4983) and turnarounds out of its first frame (2.3102, then 2.1541, 2.038,
    // 1.922, the down tilt 1.806) and out of the steady run (2.2843): PC lane tr6C reps 41 and 33, 2026-11-23. Within 0.004 (the
    // game's first frame loses 0.003 more than his run_accel).
    let k = kit_of(0);
    let hit = *k.ground_hits_of(GroundMove::Ftilt).last().unwrap();
    let base = k.kit(k.ground_attack(&hit), &ZELDA_KIT);
    let kit = Kit {
        dash_speed: 2.365,
        run_speed: 2.464,
        run_accel: 0.211,
        run_accel_stick: 0.178,
        ground_brake: 0.116,
        run_start: &[2.464, 2.5242, 2.4983],
        run_hold: 0.0,
        run_lerp: 0.0,
        ..base
    };
    let path = ground_path(&kit, 0.0, 1.0, false, 40, 40);
    let first = path.iter().position(|f| f.state == Ground::Run).unwrap();
    for (i, want) in [(first, [2.3102, 2.1541, 2.038, 1.922, 1.806]), (first + 4, [2.2843, 2.1541, 2.038, 1.922, 1.806])] {
        let got = turn_run_moves(&kit, run_on(&path, i), [1.0, 0.0, 0.0]);
        for (g, w) in got.iter().zip(want) {
            assert!((g - w).abs() < 0.004, "{got:?} against {want:?}");
        }
    }
}

#[test]
fn a_reversed_special_moves_along_its_path_and_hits_behind() {
    // TAIGA-1-US-7 (the user, 2026-11-26: "teach the planner how to B Reverse"): Mario's up special reversed from standing, facing
    // back (his built-in kit has no side special boxes).
    let k = kit_of(0);
    let hit = *k.ground_hits_of(GroundMove::SpecialHi).last().unwrap();
    let kit = k.kit(k.ground_attack(&hit), &ZELDA_KIT);
    let m = k.ground_motion(GroundMove::SpecialHi);
    // The path: its -1, -2 along the facing it had (right) take it left, facing left.
    let mut p = RevPath { n: 3, ..RevPath::NONE };
    p.dx[..3].copy_from_slice(&[0.0, -1.0, -2.0]);
    let xs: Vec<f32> = ground_attack_path(&kit, &GroundMotion { rev_on: Some(p), ..m }, -1.0, 10.0, 0.0, 4).iter().map(|q| q.0).collect();
    assert_eq!(xs, vec![10.0, 9.0, 8.0, 8.0]);
    // A target just behind, facing left asked for, no room behind him at all: nothing without the reversed special (a standing turn
    // isn't planned for specials); with it (standing still, as Mario's Cape is: sp3b), a reversed plan where he stands, whose first
    // box (frame 3) is on the target behind him: on frame 4. (Mario's up special is a multi-hit whose launch is its frame 17 box, so
    // touching with the first ones is `WrongHitbox`.)
    let behind = hovering(6.0, 8.0);
    let still = training_mod_partner::plan::Kit { lead_dashes: false, ..kit };
    let plan = |m: &GroundMotion| plan_ground(&still, m, 10.0, 0.0, 1.0, (200.0, 0.0), (200.0, 0.0), Some(-1.0), &target(&behind), 1);
    assert!(plan(&m).map_or(true, |p| !p.plan.brev && p.plan.lr == -1.0 || p.plan.lr == 1.0), "{:?}", plan(&m));
    let rev = RevSpecial { turn: 1, g: RevPath { n: 1, ..RevPath::NONE }, d: RevPath::NONE, r: RevPath::NONE };
    let p = plan(&GroundMotion { rev: Some(rev), ..m }).unwrap();
    assert!(p.plan.brev && p.plan.turns && p.plan.lr == -1.0 && !p.plan.dash && p.plan.hit_on == 4, "{p:?}");
}

#[test]
fn a_turnaround_special_faces_back_and_a_wavebounce_keeps_its_facing() {
    // TAIGA-1-US-27: the same set-up with the special as a turnaround (`gturn`): pressed with the stick back, it faces back with
    // no B-reverse hold (`tpress` alone).
    let k = kit_of(0);
    let hit = *k.ground_hits_of(GroundMove::SpecialHi).last().unwrap();
    let kit = training_mod_partner::plan::Kit { lead_dashes: false, ..k.kit(k.ground_attack(&hit), &ZELDA_KIT) };
    let m = k.ground_motion(GroundMove::SpecialHi);
    let still = RevSpecial { turn: 1, g: RevPath { n: 1, ..RevPath::NONE }, d: RevPath::NONE, r: RevPath::NONE };
    let behind = hovering(6.0, 8.0);
    let p = plan_ground(&kit, &GroundMotion { turn: Some(still), ..m }, 10.0, 0.0, 1.0, (200.0, 0.0), (200.0, 0.0), Some(-1.0), &target(&behind), 1)
        .unwrap();
    assert!(p.plan.tpress && !p.plan.brev && p.plan.turns && p.plan.lr == -1.0 && p.plan.hit_on == 4, "{p:?}");
    // A wavebounce keeps the facing it had: asked to face right with the target ahead, it's planned facing right, `brev` with
    // `tpress` (its path read as a reversed special's against `lr`: dx along the facing against the final one).
    let ahead = hovering(14.0, 8.0);
    let w = plan_ground(&kit, &GroundMotion { wave: Some(still), ..m }, 10.0, 0.0, 1.0, (200.0, 0.0), (200.0, 0.0), Some(1.0), &target(&ahead), 1);
    assert!(w.map_or(true, |p| p.plan.lr == 1.0 && (!p.plan.tpress || p.plan.brev)), "{w:?}");
    let mut back = RevPath { n: 3, ..RevPath::NONE };
    back.dx[..3].copy_from_slice(&[1.0, 2.0, 3.0]);
    let xs: Vec<f32> = ground_attack_path(&kit, &GroundMotion { rev_on: Some(back), ..m }, 1.0, 10.0, 0.0, 3).iter().map(|q| q.0).collect();
    assert_eq!(xs, vec![9.0, 8.0, 7.0], "a wavebounce facing right with its momentum turned back slides left");
}
