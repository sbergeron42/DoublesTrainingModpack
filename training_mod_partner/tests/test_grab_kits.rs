//! Grab lines in the kits (2026-11-24): the built-in five plan all three grabs; GRAB_KITS=<dir> (ignored test) checks an SD kit set.
use training_mod_partner::kit::{FighterKit, GroundMove};
#[test]
#[ignore]
fn grab_kits_load() {
    let dir = std::env::var("GRAB_KITS").unwrap();
    let (mut ok, mut bad) = (0, 0);
    let mut planned = [0u32; 3];
    for e in std::fs::read_dir(&dir).unwrap() {
        let p = e.unwrap().path();
        let text = std::fs::read_to_string(&p).unwrap();
        match FighterKit::parse(&text) {
            Ok(k) => {
                ok += 1;
                for (i, g) in [GroundMove::Grab, GroundMove::DashGrab, GroundMove::PivotGrab].iter().enumerate() {
                    if k.ground_planned(*g) { planned[i] += 1; }
                    if i == 0 && k.ground_hits_of(*g).count() == 0 { println!("no grab hits: {}", p.display()); }
                }
            }
            Err(err) => { bad += 1; println!("{}: {}", p.display(), err); }
        }
    }
    println!("parsed {ok}, failed {bad}, planned grab/dash/pivot {:?}", planned);
    assert_eq!(bad, 0);
}

#[test]
fn builtin_kits_plan_grabs() {
    use training_mod_partner::kit::{generated_kit_file, ground_kit_file, kit_file};
    let zelda = FighterKit::parse(&format!("{}{}", kit_file("zelda").unwrap(), ground_kit_file(17))).unwrap();
    let mut kits = vec![("zelda", zelda)];
    for (n, k) in [("mario", 0), ("kirby", 6), ("fox", 7), ("peach", 13)] {
        kits.push((n, FighterKit::parse(&generated_kit_file(k).unwrap()).unwrap()));
    }
    for (n, k) in &kits {
        for g in [GroundMove::Grab, GroundMove::DashGrab, GroundMove::PivotGrab] {
            assert!(k.ground_planned(g) && k.ground_hits_of(g).count() > 0, "{n} {g:?}");
        }
    }
}

/// TAIGA-1-US-9: Grab by facing. The standing, dash and pivot grab, each planned with the facing asked for, and the best that
/// lands (`best_ground`) has that facing, the target ahead of the partner or behind it.
#[test]
fn grab_by_facing_plans_the_facing_asked() {
    use training_mod_partner::kit::generated_kit_file;
    use training_mod_partner::plan::{best_ground, plan_ground, Target, DEFAULT_HURT};
    use training_mod_partner::zelda::ZELDA_KIT;
    for kind in [0, 6, 7, 13] {
        let k = FighterKit::parse(&generated_kit_file(kind).unwrap()).unwrap();
        for target_x in [40.0f32, 22.0, -20.0, -45.0] {
            let path = vec![(target_x, 4.0f32); 60];
            let target = Target {
                path: &path, lands: None, you_x: -100.0, stun: &[], percent: 60.0, weight: 98.0, gravity: 0.0, shapes: &[],
                hurt: DEFAULT_HURT, grow: 0.0, jostle: &[],
            };
            let mut landed = 0;
            for face in [1.0f32, -1.0] {
                let tried: Vec<_> = [GroundMove::Grab, GroundMove::DashGrab, GroundMove::PivotGrab]
                    .iter()
                    .flat_map(|&g| k.ground_hits_of(g).copied().collect::<Vec<_>>())
                    .map(|hit| {
                        let kit = k.kit(k.ground_attack(&hit), &ZELDA_KIT);
                        (hit, plan_ground(&kit, &k.ground_motion(hit.mv), 10.0, 0.0, 1.0, (300.0, 300.0), (300.0, 300.0), Some(face), &target, 1))
                    })
                    .collect();
                // Every plan tried, landing or not, has the facing.
                for (h, p) in &tried {
                    if let Some(p) = p {
                        assert!(p.plan.lr * face > 0.0, "kind {kind} x {target_x} face {face} {:?} {:?}", h.mv, p.plan);
                    }
                }
                if let Some((h, p)) = best_ground(&tried) {
                    landed += 1;
                    assert!(p.plan.lr * face > 0.0 && p.miss.is_none(), "kind {kind} x {target_x} face {face} {:?} {:?}", h.mv, p.plan);
                    println!("kind {kind} target {target_x} face {face}: {} turns={} dash={} back={} hit_on={} margin={:.2}",
                             h.mv.name(), p.plan.turns, p.plan.dash, p.plan.back, p.plan.hit_on, p.plan.margin);
                }
            }
            // Both facings reach a target this close and this low, with 60 frames to do it.
            assert_eq!(landed, 2, "kind {kind} target {target_x}");
        }
    }
}

#[test]
fn best_ground_prefers_a_safe_margin_then_the_soonest() {
    use training_mod_partner::plan::{best_ground, GroundPlan, GroundPlanned, LeadKind, Miss};
    let p = |hit_on: u32, margin: f32, miss: Option<Miss>| {
        Some(GroundPlanned {
            plan: GroundPlan {
                start_on: 1, dash: false, walk: false, turns: false, back: false, turn_run: false, jc: false, stand_turn: false,
                lead: LeadKind::None, lead_k: 0, lead_pre: 0, lead_back: false, stick: 127, hold: 0, press: 0, lr: 1.0, hit_on,
                hit_frame: 0, margin, robust: true, deep: true, brev: false, tpress: false,
            },
            miss,
        })
    };
    // The soonest that lands with a safe margin, not a sooner thin one or one that misses.
    let tried = [(0, p(10, 0.1, None)), (1, p(12, 2.0, None)), (2, p(14, 3.0, None)), (3, p(5, 3.0, Some(Miss::WrongWay))), (4, None)];
    assert_eq!(best_ground(&tried).map(|(t, _)| t), Some(1));
    // Only thin ones: the soonest of them.
    let tried = [(0, p(10, 0.1, None)), (1, p(8, 0.2, None))];
    assert_eq!(best_ground(&tried).map(|(t, _)| t), Some(1));
    assert!(best_ground::<u8>(&[(0, None), (1, p(3, 1.0, Some(Miss::WrongHitbox)))]).is_none());
}
