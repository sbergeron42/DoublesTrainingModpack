//! The kit files (`kits/`, one capture pass a fighter on 13.0.5) against what was written for Zelda by hand (`zelda.rs`): the same
//! tables, the same moves, and the same plans against Mario's real flights after Captain Falcon's forward tilt
//! (`tests/data/falcon_flights.txt`, as in `test_returns.rs`). Then the other fighters' kits, planned the same way.

use std::collections::BTreeMap;
use std::time::Instant;

use training_mod_partner::kit::{kit_file, Aerial, FighterKit, AERIALS, KIT_FILES as KITS};
use training_mod_partner::plan::{plan, with_double, Capsule, Jumps, Kit, Miss, Move, Partner, Target, DEFAULT_HURT};
use training_mod_partner::zelda::*;

const MARIO_WEIGHT: f32 = 98.0;

fn zelda() -> FighterKit {
    FighterKit::parse(kit_file("zelda").unwrap()).expect("zelda.kit reads")
}

struct Flight {
    damage: f32,
    move_start: u32,
    final_frame: u32,
    falcon_x: f32,
    lands: Option<usize>,
    pts: Vec<(f32, f32)>,
    stun: Vec<f32>,
}

impl Flight {
    fn target(&self) -> Target<'_> {
        Target {
            path: &self.pts,
            lands: self.lands,
            you_x: self.falcon_x,
            stun: &self.stun,
            percent: self.damage,
            weight: MARIO_WEIGHT, gravity: 0.0,
            shapes: &[],
            hurt: DEFAULT_HURT,
            grow: 0.0,
            jostle: &[],
        }
    }

    fn earliest(&self) -> u32 {
        (self.move_start + 15).saturating_sub(self.final_frame).max(1)
    }
}

fn load() -> Vec<Flight> {
    include_str!("data/falcon_flights.txt")
        .lines()
        .filter(|l| !l.trim().is_empty())
        .map(|line| {
            let f: BTreeMap<&str, &str> = line.split_whitespace().filter_map(|kv| kv.split_once('=')).collect();
            let lands: i64 = f["lands"].parse().unwrap();
            Flight {
                damage: f["damage"].parse().unwrap(),
                move_start: f["move_start"].parse().unwrap(),
                final_frame: f["final"].parse().unwrap(),
                falcon_x: f["falcon_x"].parse().unwrap(),
                lands: if lands < 0 { None } else { Some(lands as usize) },
                pts: f["pts"]
                    .split(';')
                    .map(|p| {
                        let (x, y) = p.split_once(',').unwrap();
                        (x.parse().unwrap(), y.parse().unwrap())
                    })
                    .collect(),
                stun: f["stun"].split(';').map(|h| h.parse().unwrap()).collect(),
            }
        })
        .collect()
}

/// Mario's 10 tumbling hurtboxes on one frame of his roll (Switch, 13.0.5), as in `test_returns.rs`.
fn mario_shape() -> Vec<Capsule> {
    [
        (0.38, 6.14, 0.87, 5.38, 2.5), (-2.09, 9.17, -1.82, 8.44, 3.1), (0.40, 3.12, -1.09, 1.94, 1.4), (-0.85, 4.66, -2.66, 3.83, 1.4),
        (1.97, 4.35, 0.47, 3.18, 1.4), (1.23, 4.90, -0.75, 4.67, 1.4), (0.88, 7.26, 1.06, 7.07, 0.9), (-0.93, 7.75, -1.44, 8.03, 0.9),
        (1.08, 7.01, -0.36, 6.70, 1.1), (-2.01, 8.01, -3.75, 7.78, 1.1),
    ]
    .iter()
    .map(|&(ax, ay, bx, by, r)| Capsule { ax, ay, bx, by, r, az: 0.0, bz: 0.0 })
    .collect()
}

/// Zelda's hand-written moves and the hit of her kit file each should be: (aerial, tier).
fn zelda_moves() -> [(&'static str, Move<'static>, Aerial, u32); 8] {
    [
        ("fair", FAIR_LATE, Aerial::Fair, 0),
        ("fair_sweet", FAIR_SWEET, Aerial::Fair, 1),
        ("bair", BAIR_LATE, Aerial::Bair, 0),
        ("bair_sweet", BAIR_SWEET, Aerial::Bair, 1),
        ("nair", NAIR, Aerial::Nair, 0),
        ("uair", UAIR, Aerial::Uair, 0),
        ("dair", DAIR_LATE, Aerial::Dair, 0),
        ("dair_meteor", DAIR_METEOR, Aerial::Dair, 1),
    ]
}

#[test]
fn zeldas_kit_file_has_her_tables() {
    let k = zelda();
    assert_eq!(k.kind, 17);
    assert_eq!(k.full_hop, ZELDA_FULL_HOP);
    assert_eq!(k.short_hop, ZELDA_SHORT_HOP);
    assert_eq!((k.double_rise, k.air_gravity, k.fall_cap), (ZELDA_KIT.double_rise, ZELDA_KIT.air_gravity, ZELDA_KIT.fall_cap));
    assert_eq!(k.double_shows, 18);
    for (aerial, table) in [
        (Aerial::Fair, &ZELDA_FAIR[..]),
        (Aerial::Bair, &ZELDA_BAIR[..]),
        (Aerial::Nair, &ZELDA_NAIR[..]),
        (Aerial::Uair, &ZELDA_UAIR[..]),
        (Aerial::Dair, &ZELDA_DAIR[..]),
    ] {
        assert_eq!(k.air_boxes(aerial), table, "{aerial:?}");
    }
}

#[test]
fn zeldas_kit_file_gives_her_moves() {
    let k = zelda();
    assert!(k.skipped.is_empty(), "{:?}", k.skipped);
    assert_eq!(k.hits.len(), 8, "{:#?}", k.hits);
    for (name, hand, aerial, tier) in zelda_moves() {
        let hit = k.hits_of(aerial).find(|h| h.tier == tier).unwrap_or_else(|| panic!("{name}: no tier {tier}"));
        let derived = k.attack(hit);
        assert_eq!(derived.sends, hand.sends, "{name}");
        assert_eq!(derived.boxes, hand.boxes, "{name}");
        for b in hand.boxes {
            assert_eq!(derived.wants(b), hand.wants(b), "{name}: frame {} box {}", b.frame, b.id);
        }
        assert!(hit.dealt_clear, "{name}: {hit:?}");
        let below = if hit.wanted_below == f32::MAX { "up".to_string() } else { format!("below {}", hit.wanted_below) };
        println!("{name:12} {:?}, tier {} of {}, does {:?}%: wanted from {} {below}", hit.sends, hit.tier + 1, hit.tiers, hit.damage,
                 hit.wanted_from);
    }
}

/// The plan from her kit file is the plan from her hand-written tables, for each of her moves: every flight, from three distances, from
/// the ground, moving and in the air, with each Return Jump setting, and once more against Mario's real hurtboxes.
#[test]
fn zelda_plans_the_same_from_her_kit_file() {
    let k = zelda();
    let flights = load();
    let shape = mario_shape();
    let (mut compared, mut reached) = (0, 0);
    let t = Instant::now();
    for (name, hand, aerial, tier) in zelda_moves() {
        let hit = k.hits_of(aerial).find(|h| h.tier == tier).unwrap();
        for allow in [Jumps::Auto, Jumps::Full, Jumps::Short, Jumps::Double] {
            let by_hand = Kit { allow, attack: hand, ..ZELDA_KIT };
            let from_file = k.kit(k.attack(hit), &by_hand);
            for (ahead, real) in [(38.0, false), (50.0, false), (78.0, false), (78.0, true)] {
                for fl in &flights {
                    let shapes = if real { vec![Some(shape.clone()); fl.pts.len()] } else { Vec::new() };
                    let target = Target { shapes: &shapes, ..fl.target() };
                    let x = fl.falcon_x + ahead;
                    let starts = [
                        Partner::Standing { x, y: 0.01 },
                        Partner::Moving { x, y: 0.01, vx: -0.6, turning: false, run_room: f32::MAX },
                        Partner::Airborne { x, vx: -0.4, airborne: 6, base_y: 0.01, stick_now: 0, attacking_since: None, double_from: 6, double_near: 0 },
                    ];
                    for start in starts {
                        let a = plan(&by_hand, start, -1.0, &target, fl.earliest());
                        let b = plan(&from_file, start, -1.0, &target, fl.earliest());
                        assert_eq!(a, b, "{name} {allow:?} {ahead} ahead (real hurtboxes {real}), {:.1}%, {start:?}", fl.damage);
                        compared += 1;
                        reached += a.map_or(false, |p| p.miss.is_none()) as u32;
                    }
                }
            }
        }
    }
    println!("{compared} plans compared, {reached} reaching, alike; {:.1} s", t.elapsed().as_secs_f64());
}

/// Every kit file reads, and the planner's double jump (rise, then gravity down to the fall cap, all worked out from the file) follows
/// the double jump the capture saw.
#[test]
fn every_kit_file_reads_and_its_double_jump_follows_the_capture() {
    for (name, text) in KITS {
        let k = FighterKit::parse(text).unwrap_or_else(|e| panic!("{name}: {e}"));
        let kit = k.kit(k.attack(&k.hits[0]), &ZELDA_KIT);
        let mut model = Vec::new();
        with_double(&kit, &k.full_hop, k.double_shows, false, &mut model);
        let n = model.len().min(k.double_jump.len());
        let worst = model[..n].iter().zip(&k.double_jump[..n]).map(|(a, b)| (a - b).abs()).fold(0.0, f32::max);
        println!("{name:6} kind {:2}: {} hits; double jump {} frames captured, {} modelled, within {worst:.4}; rise {}, gravity {}, fall {}",
                 k.kind, k.hits.len(), k.double_jump.len(), model.len(), k.double_rise, k.air_gravity, k.fall_cap);
        assert!(worst < 0.01, "{name}: the double jump's heights are {worst} off");
        assert!(model.len().abs_diff(k.double_jump.len()) <= 1, "{name}: lands {} frames, captured {}", model.len(), k.double_jump.len());
    }
}

/// Each fighter's moves, worked out from its kit file, planned against the same flights from a few distances ahead, facing Falcon: how
/// many it plans to land and why the rest don't. What the capture pass doesn't measure (ground movement, drift, the jump squat, the
/// double jump's speed across) is Zelda's for now; for the others an attack is planned from airborne frame 4 on, after which Zelda's
/// doesn't change her hop, since how theirs is cut short wasn't measured. Run with --ignored --nocapture.
#[test]
#[ignore]
fn each_fighters_moves_against_falcons_forward_tilt() {
    let flights = load();
    for (name, text) in KITS {
        let k = FighterKit::parse(text).unwrap();
        let rest = if name == "zelda" { ZELDA_KIT } else { Kit { cut_rise: &[], first_attack: 4, ..ZELDA_KIT } };
        println!("== {name}");
        for (a, why) in &k.skipped {
            println!("  {} not planned: {why}", a.name());
        }
        for aerial in AERIALS {
            for hit in k.hits_of(aerial) {
                let kit = k.kit(k.attack(hit), &rest);
                let mut line = format!("  {:5} {:6} {:>11} {}/{}{}:", aerial.name(), format!("{:?}", hit.sends), format!("{:?}%", hit.damage),
                                       hit.tier + 1, hit.tiers, if hit.dealt_clear { "" } else { " (short hop unclear)" });
                for ahead in [30.0f32, 50.0, 78.0] {
                    let (mut ok, mut why, mut slowest) = (0, BTreeMap::<&str, u32>::new(), 0f64);
                    for fl in &flights {
                        let partner = Partner::Moving { x: fl.falcon_x + ahead, y: 0.01, vx: 0.0, turning: false, run_room: f32::MAX };
                        let t = Instant::now();
                        let p = plan(&kit, partner, -1.0, &fl.target(), fl.earliest());
                        slowest = slowest.max(t.elapsed().as_secs_f64());
                        let kind = match p.map(|p| p.miss) {
                            None => "none",
                            Some(None) => "ok",
                            Some(Some(Miss::TooLate(_))) => "late",
                            Some(Some(Miss::OutOfReach(_))) => "far",
                            Some(Some(Miss::WrongHitbox)) => "box",
                            Some(Some(Miss::WrongWay)) => "way",
                        };
                        if kind == "ok" {
                            ok += 1;
                        } else {
                            *why.entry(kind).or_default() += 1;
                        }
                    }
                    let why: Vec<String> = why.iter().map(|(k, v)| format!("{k} {v}")).collect();
                    line.push_str(&format!("  {ahead:.0}: {ok:2}/{} ({}) {:.2} ms", flights.len(), why.join(", "), slowest * 1000.0));
                }
                println!("{line}");
            }
        }
    }
}

/// The kit the mod plans with from her kit file is `ZELDA_KIT`, field for field, with the same move.
#[test]
fn zeldas_planner_kit_from_her_file_is_her_hand_written_one() {
    let k = zelda();
    for (name, hand, aerial, tier) in zelda_moves() {
        let hit = k.hits_of(aerial).find(|h| h.tier == tier).unwrap();
        let by_hand = Kit { attack: hand, ..ZELDA_KIT };
        let from_file = k.kit(Move { wanted_from: hand.wanted_from, wanted_below: hand.wanted_below, ..k.attack(hit) }, &ZELDA_KIT);
        assert_eq!(format!("{by_hand:?}"), format!("{from_file:?}"), "{name}");
    }
}

/// Each kit file worked out wholly from the game's files instead of captured (`kits/generated/`, written by the agent
/// repo's `.lab/partner/hurtfiles/gen_kit.py`: jumps from fighter params, aerial boxes from the scripts and animations): the same
/// moves, and the same plans. Positions there are to 0.001 like the capture's, so a margin may differ in its third decimal: where no
/// attempt lands, which near miss is reported as the closest can then differ (76 of 22,464 here; with the captured jumps, 34).
///
/// The capture pass logs a box where `ModelModule::joint_global_position_with_offset` puts it, which scales the offset by the bone's
/// own scale; the game's hit doesn't (2026-11-17: Piranha Plant's forward air, on a bone at 3.48 times, missed Fox in 26 reps that
/// the scaled boxes put 4 deep). So the generator now leaves the bone's scale out, and the kits built in move where a bone is
/// scaled (Mario's forward, back and up air, Fox's forward and back air, Kirby's up air). This compares the captures with the same
/// generator under the capture's rule (`GEN_BONE_SCALE=keep`, `tests/kits_scale_kept/`); Zelda has no scaled bone in an aerial.
#[test]
fn generated_boxes_give_the_captured_moves_and_plans() {
    const GENERATED: [(&str, &str); 5] = [
        ("zelda", include_str!("../kits/generated/zelda.kit")),
        ("mario", include_str!("kits_scale_kept/mario.kit")),
        ("kirby", include_str!("kits_scale_kept/kirby.kit")),
        ("peach", include_str!("kits_scale_kept/peach.kit")),
        ("fox", include_str!("kits_scale_kept/fox.kit")),
    ];
    let flights = load();
    let shape = mario_shape();
    let t = Instant::now();
    let (mut compared, mut reached, mut decided_apart, mut closest_apart, mut worst_margin) = (0, 0, 0, 0, 0f32);
    let mut both_land_apart = 0;
    for (name, text) in GENERATED {
        let captured = FighterKit::parse(kit_file(name).unwrap()).unwrap();
        let mut generated = FighterKit::parse(text).unwrap_or_else(|e| panic!("{name}: {e}"));
        // The jumps and boxes compared here; movement the same both sides (the captured kits have no move line), and no root motion
        // (the move line's root_up_/root_along_ lists: Mario's back air, Peach's forward and back air; the capture has none).
        generated.movement = None;
        generated.air_root = Default::default();
        let moves = |k: &FighterKit| k.hits.iter().map(|h| format!("{:?}", h)).collect::<Vec<_>>();
        assert_eq!(moves(&captured), moves(&generated), "{name}: the moves worked out from the boxes");
        for (hc, hg) in captured.hits.iter().zip(&generated.hits) {
            for allow in [Jumps::Auto, Jumps::Full] {
                // No fast fall: the jumps and boxes are what's compared, and a fast fall's choice between near ties follows the heights'
                // third decimal.
                let base = Kit { allow, dive_speed: 0.0, ..ZELDA_KIT };
                let (kc, kg) = (captured.kit(captured.attack(hc), &base), generated.kit(generated.attack(hg), &base));
                for (ahead, real) in [(50.0, false), (78.0, false), (78.0, true)] {
                    for fl in &flights {
                        let shapes = if real { vec![Some(shape.clone()); fl.pts.len()] } else { Vec::new() };
                        let target = Target { shapes: &shapes, ..fl.target() };
                        let x = fl.falcon_x + ahead;
                        for start in [
                            Partner::Standing { x, y: 0.01 },
                            Partner::Airborne { x, vx: -0.4, airborne: 6, base_y: 0.01, stick_now: 0, attacking_since: None, double_from: 6, double_near: 0 },
                        ] {
                            let a = plan(&kc, start, -1.0, &target, fl.earliest());
                            let b = plan(&kg, start, -1.0, &target, fl.earliest());
                            compared += 1;
                            reached += a.map_or(false, |p| p.miss.is_none()) as u32;
                            let decision = |p: Option<training_mod_partner::plan::Planned>| p.map(|p| {
                                (p.plan.jump_on, p.plan.short, p.plan.double_on, p.plan.stick, p.plan.attack_on, p.plan.hit_on, p.miss.is_none())
                            });
                            let lands = |p: Option<training_mod_partner::plan::Planned>| p.map_or(false, |p| p.miss.is_none());
                            if decision(a) != decision(b) && !lands(a) && !lands(b) {
                                closest_apart += 1;
                            } else if decision(a) != decision(b) && lands(a) && lands(b) {
                                // Both land, a frame apart: a near tie. Since holds can carry the target to the last hit
                                // (`plan::Move::holds`, 2026-11-19) Fox's forward air lands from more starts, and 2 of them pick another frame.
                                both_land_apart += 1;
                                println!("{name} {:?} {allow:?} {ahead} (real {real}) {:.1}% {start:?}, both land: {a:?} against {b:?}", hc.aerial, fl.damage);
                            } else if decision(a) != decision(b) {
                                decided_apart += 1;
                                println!("{name} {:?} {allow:?} {ahead} (real {real}) {:.1}% {start:?}: {a:?} against {b:?}", hc.aerial, fl.damage);
                            } else if let (Some(a), Some(b)) = (a, b) {
                                if a.plan.margin.is_finite() && b.plan.margin.is_finite() {
                                    worst_margin = worst_margin.max((a.plan.margin - b.plan.margin).abs());
                                }
                            }
                        }
                    }
                }
            }
        }
    }
    println!("{compared} plans compared ({reached} reaching): {decided_apart} decided apart where one lands; {both_land_apart} where both land; {closest_apart} only on the closest near miss; margins within {worst_margin:.4}; {:.1} s", t.elapsed().as_secs_f64());
    assert_eq!(decided_apart, 0);
    assert!(both_land_apart * 2000 < compared, "{both_land_apart}");
    assert!(closest_apart * 200 < compared, "{closest_apart}");
    assert!(worst_margin < 0.005, "{worst_margin}");
}

/// A kit file's `move` line gives the planner the fighter's own movement values, from its params. Zelda's, from her params, are what
/// was measured for her by hand (`ZELDA_KIT`).
#[test]
fn zeldas_movement_from_her_params_is_what_was_measured() {
    let k = FighterKit::parse(include_str!("../kits/generated/zelda.kit")).unwrap();
    let m = k.movement.expect("a move line");
    let kit = k.kit(NO_ATTACK, &ZELDA_KIT);
    let fields = |k: &Kit| (k.jump_squat, k.double_speed, k.drift, k.ground_brake, k.jump_keeps, k.dash_speed, k.run_speed, k.run_accel);
    assert_eq!(fields(&kit), fields(&ZELDA_KIT), "{m:?}");
    // Without a move line, the rest's.
    let captured = FighterKit::parse(kit_file("zelda").unwrap()).unwrap();
    assert!(captured.movement.is_none());
}

const NO_ATTACK: Move<'static> = Move { boxes: &[], wanted_from: 0.0, wanted_below: f32::MAX, sends: training_mod_partner::plan::Sends::Ahead, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };

/// A held dash, from each generated kit's movement values, against the dashes the ground pass saw (Switch 1, 13.0.5, 2026-11-12,
/// `.lab/partner/kit/runs/g-*`): its speed on each frame it moved, the stick held all the way. Five frames at the dash speed, then
/// toward the run: down for four of them, up for Fox, whose run is faster.
#[test]
fn dashes_follow_the_movement_values() {
    use training_mod_partner::plan::held_run_step;
    let seen: [(&str, &str, [f32; 7]); 5] = [
        ("zelda", include_str!("../kits/generated/zelda.kit"), [1.958, 1.958, 1.958, 1.958, 1.958, 1.842, 1.726]),
        ("mario", include_str!("../kits/generated/mario.kit"), [1.936, 1.936, 1.936, 1.936, 1.936, 1.834, 1.76]),
        ("fox", include_str!("../kits/generated/fox.kit"), [2.09, 2.09, 2.09, 2.09, 2.09, 2.256, 2.402]),
        ("kirby", include_str!("../kits/generated/kirby.kit"), [1.9, 1.9, 1.9, 1.9, 1.9, 1.784, 1.727]),
        ("peach", include_str!("../kits/generated/peach.kit"), [1.826, 1.826, 1.826, 1.826, 1.826, 1.715, 1.604]),
    ];
    for (name, text, want) in seen {
        let k = FighterKit::parse(text).unwrap();
        let kit = k.kit(NO_ATTACK, &ZELDA_KIT);
        let mut speed = kit.dash_speed;
        let mut got = Vec::new();
        for frame in 0..want.len() {
            if frame >= kit.dash_holds as usize {
                speed = held_run_step(&kit, speed);
            }
            got.push(speed);
        }
        let worst = got.iter().zip(want).map(|(a, b)| (a - b).abs()).fold(0.0, f32::max);
        println!("{name:6} {got:?}: within {worst:.4}");
        assert!(worst < 0.001, "{name}: {got:?} against {want:?}");
    }
}

/// Each fighter's cut rise, worked out from its generated kit, against the movement pass (Switch 1, 13.0.5, 2026-11-12,
/// `.lab/partner/kit/runs/m-*`): a neutral air showing on airborne frame 2 or 3 of a full hop, the rise on the next frame.
#[test]
fn early_aerials_cut_the_rise_as_worked_out() {
    let seen: [(&str, &str, f32, f32); 5] = [
        ("zelda", include_str!("../kits/generated/zelda.kit"), 1.6734, 1.5093),
        ("mario", include_str!("../kits/generated/mario.kit"), 1.9883, 1.793),
        ("fox", include_str!("../kits/generated/fox.kit"), 3.1917, 2.8692),
        ("kirby", include_str!("../kits/generated/kirby.kit"), 1.4254, 1.2853),
        ("peach", include_str!("../kits/generated/peach.kit"), 1.6213, 1.4622),
    ];
    for (name, text, on2, on3) in seen {
        let k = FighterKit::parse(text).unwrap();
        let kit = k.kit(NO_ATTACK, &ZELDA_KIT);
        println!("{name:6} cut rise {:?}, then {} a frame", kit.cut_rise, kit.gravity);
        assert_eq!(kit.cut_rise.len(), 2);
        assert!((kit.cut_rise[0].1 - on2).abs() < 0.001 && (kit.cut_rise[1].1 - on3).abs() < 0.001, "{name}: {:?}", kit.cut_rise);
        assert_eq!(kit.gravity, k.air_gravity);
    }
}

/// Fighters with several midair jumps, from their params (`kits/generated/kirby.kit`, and kit files with only jumps and movement in
/// `tests/data/fly/`), against the movement pass (Switch 1, 13.0.5, 2026-11-12, `.lab/partner/kit/runs/f-*`): the double jump's first
/// rise, and its speed across on the two frames after it shows, the stick held all the way. Let go at the press, it was 0 for all four.
#[test]
fn fly_type_double_jumps_follow_their_params() {
    let seen: [(&str, &str, f32, [f32; 2]); 4] = [
        ("kirby", include_str!("../kits/generated/kirby.kit"), 1.61, [0.754, 0.836]),
        ("purin", include_str!("data/fly/purin.kit"), 1.597, [0.914, 1.028]),
        ("metaknight", include_str!("data/fly/metaknight.kit"), 2.09, [0.862, 0.924]),
        ("ridley", include_str!("data/fly/ridley.kit"), 2.11, [0.858, 0.916]),
    ];
    for (name, text, rise, across) in seen {
        let k = FighterKit::parse(text).unwrap_or_else(|e| panic!("{name}: {e}"));
        let kit = k.kit(NO_ATTACK, &ZELDA_KIT);
        let first = kit.double_speed + kit.double_accel;
        let second = (first + kit.double_accel).min(kit.drift.max);
        println!("{name:10} rise {} across {first:.4}, {second:.4} (set {}, then {} a frame)", kit.double_rise, kit.double_speed, kit.double_accel);
        assert!((kit.double_rise - rise).abs() < 0.001, "{name}: rise {}", kit.double_rise);
        assert!((first - across[0]).abs() < 0.001 && (second - across[1]).abs() < 0.001, "{name}: {first} {second}");
    }
}
