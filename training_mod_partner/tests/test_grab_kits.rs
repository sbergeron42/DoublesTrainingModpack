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
