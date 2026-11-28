//! TAIGA-1-US-21: an old-against-new check of the planner, plan by plan, bit for bit. Every fighter kit in `KIT_DIR` (each
//! `<kind>.kit`), each in several scenes: Training's floor or Battlefield's platforms, the partner standing, walking, running or in
//! the air (double jumps, fast falls), against nine flights like a search's DIs (with and without hurtbox shapes, landing, jostle
//! boxes), for each of its moves (some with chosen boxes), with the kit's other numbers varied (fast fall mode, jumps allowed,
//! jostle on or off) and a drop's kit (another hop) among them. Every plan's `Debug` goes to `PLAN_CORPUS_OUT`, one a line.
//!
//!     KIT_DIR=<dir> PLAN_CORPUS_OUT=<file> [SCENES=4] [SEED=0] [ARC_SHARE=1] cargo test --release --test plan_corpus -- --ignored --nocapture
//!
//! The inputs come from a fixed generator that never looks at a plan, so two versions of the crate get the same calls. Lines
//! marked SHARE are taken out for a version without `ArcShare`; with `ARC_SHARE=1` each scene's plans share their arcs and reach
//! maps, as a search's do.
use std::io::Write;

use training_mod_partner::kit::FighterKit;
use training_mod_partner::plan::{
    extend_fall, plan, plan_run_at, plan_steps, plan_steps_at, Capsule, Cost, FastFall, Jostle, Jumps, Kit, Move, Partner, Sends, Target,
    DEFAULT_HURT, PLAIN_STEPS,
};
use training_mod_partner::zelda::ZELDA_KIT;

const NO_JOSTLE: Jostle<'static> = Jostle { jump: &[], fall: &[], double: &[], attack: &[], jump_from: 0.0, speed_now: 0.0, way_now: 0.0, double_on: 0 };
const NO_MOVE: Move<'static> =
    Move { boxes: &[], wanted_from: 0.0, wanted_below: f32::MAX, sends: Sends::Ahead, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
const BATTLEFIELD: [(f32, f32, f32); 4] = [(0.0, -70.0, 70.0), (27.2, -46.4, -17.6), (27.2, 17.6, 46.4), (54.4, -14.4, 14.4)];

struct Rng(u32);

impl Rng {
    fn next(&mut self) -> u32 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 17;
        self.0 ^= self.0 << 5;
        self.0
    }
    fn f(&mut self, lo: f32, hi: f32) -> f32 {
        lo + (hi - lo) * (self.next() >> 8) as f32 / (1u32 << 24) as f32
    }
    fn n(&mut self, k: u32) -> u32 {
        self.next() % k.max(1)
    }
    fn chance(&mut self, p: f32) -> bool {
        self.f(0.0, 1.0) < p
    }
}

type Flight = (Vec<(f32, f32)>, Vec<f32>, Option<usize>, Vec<Option<Vec<Capsule>>>, Vec<Option<[f32; 4]>>);

fn flights(rng: &mut Rng, x: f32, lr: f32) -> Vec<Flight> {
    let (x0, y0) = (x + lr * rng.f(4.0, 32.0), rng.f(0.0, 40.0));
    let (angle, speed, gravity) = (rng.f(20.0, 80.0), rng.f(1.0, 3.2), rng.f(0.04, 0.12));
    let len = 40 + rng.n(70) as usize;
    let shaped = rng.chance(0.4);
    let jostled = rng.chance(0.4);
    let lands = rng.chance(0.4).then(|| len - rng.n(12) as usize);
    (0..9)
        .map(|di| {
            let a = (angle + 6.0 * (di as f32 - 4.0)).to_radians();
            let path: Vec<(f32, f32)> = (0..len)
                .map(|i| {
                    let t = i as f32;
                    (x0 + lr * speed * a.cos() * t, y0 + speed * a.sin() * t - gravity * t * t / 2.0)
                })
                .collect();
            let stun: Vec<f32> = (0..len).map(|i| (40.0 - i as f32).max(0.0)).collect();
            let shapes: Vec<Option<Vec<Capsule>>> = if shaped {
                (0..len)
                    .map(|i| match (i + di) % 9 {
                        0 => None,
                        1 => Some(Vec::new()),
                        _ => Some(
                            (0..1 + (i % 5))
                                .map(|k| {
                                    let (ax, ay) = (((k * 7 + i) % 5) as f32 - 2.0, 2.0 + ((k * 3 + i) % 9) as f32);
                                    Capsule { ax, ay, bx: ax + 1.5, by: ay + 2.0, r: 1.2 + (k % 3) as f32 * 0.6, az: 0.0, bz: 0.4 }
                                })
                                .collect(),
                        ),
                    })
                    .collect()
            } else {
                Vec::new()
            };
            let jostle: Vec<Option<[f32; 4]>> = if jostled { (0..len).map(|i| (i % 7 != 3).then_some([-3.5, 3.5, 0.0, 11.0])).collect() } else { Vec::new() };
            (path, stun, lands, shapes, jostle)
        })
        .collect()
}

#[test]
#[ignore]
fn plan_corpus() {
    let kit_dir = std::env::var("KIT_DIR").expect("KIT_DIR");
    let out_path = std::env::var("PLAN_CORPUS_OUT").expect("PLAN_CORPUS_OUT");
    let scenes: u32 = std::env::var("SCENES").ok().and_then(|s| s.parse().ok()).unwrap_or(4);
    let share = std::env::var("ARC_SHARE").is_ok();
    let seed: u32 = std::env::var("SEED").ok().and_then(|s| s.parse().ok()).unwrap_or(0);
    let mut kinds: Vec<i32> = std::fs::read_dir(&kit_dir)
        .unwrap()
        .filter_map(|e| e.ok()?.file_name().to_str()?.strip_suffix(".kit")?.parse().ok())
        .collect();
    kinds.sort();
    let mut out = std::io::BufWriter::new(std::fs::File::create(&out_path).unwrap());
    let (mut plans, mut fighters) = (0u64, 0u32);
    let t = std::time::Instant::now();
    for kind in kinds {
        let Ok(text) = std::fs::read_to_string(format!("{kit_dir}/{kind}.kit")) else { continue };
        let Ok(fk) = FighterKit::parse(&text) else { continue };
        if fk.hits.is_empty() {
            continue;
        }
        let fk: &'static FighterKit = Box::leak(Box::new(fk));
        fighters += 1;
        let rest = Kit { jostle: NO_JOSTLE, ..ZELDA_KIT };
        let base = fk.kit(NO_MOVE, &rest);
        let jostle_on = Jostle { jump: fk.jostle_table("jump_f"), fall: fk.jostle_table("fall"), double: fk.jostle_table("double_f"), attack: fk.jostle_table("fair"), ..NO_JOSTLE };
        let mut rng = Rng(0x9e37_79b9 ^ (kind as u32).wrapping_mul(2_654_435_761) ^ seed.wrapping_mul(0x85eb_ca6b));
        for scene in 0..scenes {
            let platforms = scene % 2 == 1;
            let floors: &'static [(f32, f32, f32)] = if platforms { &BATTLEFIELD } else { &[] };
            let (mut hop, mut short) = (Vec::new(), Vec::new());
            extend_fall(base.hop, base.gravity, base.fall_cap, if platforms { 30.0 } else { 0.0 }, &mut hop);
            extend_fall(base.short_hop, base.gravity, base.fall_cap, if platforms { 30.0 } else { 0.0 }, &mut short);
            // A drop through the platform: falling from the start, another hop the same share sees.
            let drop: Vec<f32> = (1..=50).map(|n| -(0.5 * base.gravity * (n * n) as f32).min(base.fall_cap * n as f32)).collect();
            let (hop, short, drop): (&'static [f32], &'static [f32], &'static [f32]) =
                (Box::leak(hop.into_boxed_slice()), Box::leak(short.into_boxed_slice()), Box::leak(drop.into_boxed_slice()));
            let x = rng.f(-40.0, 40.0);
            let y = if platforms && rng.chance(0.3) { 27.2 } else { 0.0 };
            let lr = if rng.chance(0.5) { 1.0 } else { -1.0 };
            let partner = match rng.n(4) {
                0 => Partner::Standing { x, y },
                1 => Partner::Moving { x, y, vx: rng.f(-1.6, 1.6), turning: rng.chance(0.3), run_room: rng.f(0.0, 60.0) },
                2 => Partner::Running { x, y, t: 2 + rng.n(18), run_room: rng.f(10.0, 70.0) },
                _ => Partner::Airborne {
                    x,
                    vx: rng.f(-1.2, 1.2),
                    airborne: 1 + rng.n(14),
                    base_y: y,
                    stick_now: rng.n(3) as i8 - 1,
                    attacking_since: None,
                    double_from: if rng.chance(0.5) { 0 } else { 2 + rng.n(10) },
                    double_near: if rng.chance(0.3) { 5 + rng.n(15) } else { 0 },
                },
            };
            let grounded = !matches!(partner, Partner::Airborne { .. });
            let fl = flights(&mut rng, x, lr);
            let moves: Vec<Move<'static>> = fk
                .hits
                .iter()
                .take(8)
                .map(|h| {
                    let attack = fk.attack(h);
                    if rng.chance(0.4) && !attack.boxes.is_empty() {
                        let mut chosen: Vec<(u32, u32)> = attack.boxes.iter().filter(|_| rng.chance(0.5)).map(|b| (b.frame, b.id)).collect();
                        chosen.sort();
                        chosen.dedup();
                        Move { chosen: Box::leak(chosen.into_boxed_slice()), ..attack }
                    } else {
                        attack
                    }
                })
                .collect();
            let _share = share.then(training_mod_partner::plan::ArcShare::begin); // SHARE
            for (mi, &attack) in moves.iter().enumerate() {
                for variant in 0..3 {
                    // Within one share, kits that differ in everything but their movement, and one with a drop's hop.
                    let ff = [FastFall::Auto, FastFall::Only, FastFall::Never][rng.n(3) as usize];
                    let allow = [Jumps::Auto, Jumps::Full, Jumps::Short, Jumps::Double][rng.n(4) as usize];
                    let jostle = if rng.chance(0.5) {
                        Jostle { speed_now: rng.f(0.0, 0.4), way_now: if rng.chance(0.5) { 1.0 } else { -1.0 }, ..jostle_on }
                    } else {
                        NO_JOSTLE
                    };
                    let dropping = variant == 2 && platforms && y > 0.0;
                    let kit = Kit {
                        attack,
                        floors,
                        hop: if dropping { drop } else { hop },
                        short_hop: short,
                        fast_fall: ff,
                        allow,
                        jostle,
                        ..base
                    };
                    for (fi, (path, stun, lands, shapes, jostle)) in fl.iter().enumerate() {
                        let target = Target {
                            path,
                            lands: *lands,
                            you_x: x - 20.0 * lr,
                            stun,
                            percent: 30.0 + 10.0 * fi as f32,
                            weight: 98.0,
                            gravity: 0.1,
                            shapes,
                            hurt: DEFAULT_HURT,
                            grow: if fi % 4 == 3 { 0.6 } else { 0.0 },
                            jostle,
                        };
                        let earliest = 1 + rng.n(3);
                        let r = plan_steps(&kit, partner, lr, &target, earliest, &PLAIN_STEPS, &mut Cost::default());
                        writeln!(out, "{kind} {scene} {mi} {variant} {fi} steps {r:?}").unwrap();
                        plans += 1;
                        if fi % 3 == 0 {
                            let r = plan(&kit, partner, lr, &target, earliest);
                            writeln!(out, "{kind} {scene} {mi} {variant} {fi} plan {r:?}").unwrap();
                            plans += 1;
                        }
                        if fi % 4 == 1 {
                            let jump_on = earliest + rng.n(6);
                            let r = plan_steps_at(&kit, partner, lr, &target, earliest, jump_on, &PLAIN_STEPS, &mut Cost::default());
                            writeln!(out, "{kind} {scene} {mi} {variant} {fi} at {jump_on} {r:?}").unwrap();
                            plans += 1;
                        }
                        if fi % 5 == 2 && grounded {
                            let (not_before, start) = (earliest + rng.n(10), rng.n(6));
                            let r = plan_run_at(&kit, partner, lr, &target, earliest, not_before, start, &mut Cost::default());
                            writeln!(out, "{kind} {scene} {mi} {variant} {fi} run {not_before} {start} {r:?}").unwrap();
                            plans += 1;
                        }
                    }
                }
            }
        }
    }
    out.flush().unwrap();
    println!("CORPUS {fighters} fighters, {plans} plans in {:.1} s{}", t.elapsed().as_secs_f64(), if share { ", arcs shared" } else { "" });
}
