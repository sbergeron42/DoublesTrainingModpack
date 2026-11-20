//! Host-only audit of the supplied hit files and kits; external-data tests need HITS_DIR and KIT_DIR.
use training_mod_partner::hits::{HitMove, How, Hits};
use training_mod_partner::kit::{Aerial, FighterKit, GroundMove, ATTACK_AIR_STATUS};
use std::{fs, path::PathBuf};

fn dir(name: &str) -> PathBuf { std::env::var(name).expect(name).into() }
fn read_hits(name: &str, ext: &str) -> Hits {
    let p = dir("HITS_DIR").join(format!("{name}.{ext}"));
    Hits::parse(&fs::read_to_string(&p).unwrap()).unwrap_or_else(|e| panic!("{}: {e}", p.display()))
}

#[test]
#[ignore]
fn every_cast_hits_file_reads() {
    let (mut air, mut ground, mut hits, mut full) = (0, 0, 0, 0);
    for e in fs::read_dir(dir("HITS_DIR")).unwrap() {
        let p = e.unwrap().path();
        match p.extension().and_then(|e| e.to_str()) {
            Some("hits") => air += 1,
            Some("ghits") => ground += 1,
            _ => continue,
        }
        let h = Hits::parse(&fs::read_to_string(&p).unwrap()).unwrap_or_else(|e| panic!("{}: {e}", p.display()));
        hits += h.hits.len();
        full += h.hits.iter().filter(|n| n.how == How::Full).count();
        for n in &h.hits {
            for w in &n.windows {
                assert!(h.windows.iter().any(|x| x.mv == n.mv && x.index == *w), "{}: {:?}", p.display(), n);
            }
        }
    }
    println!("parse: {air} aerial files, {ground} ground files, {hits} named hits, {full} full");
    assert_eq!((air, ground), (77, 77));
}

#[test]
#[ignore]
fn every_chosen_pair_exists_in_its_kit() {
    let (mut fighters, mut named, mut pairs, mut missing, mut ambiguous, mut angled, mut empty) = (0, 0, 0, 0, 0, 0, 0);
    for line in fs::read_to_string(dir("KIT_DIR").join("kinds.txt")).unwrap().lines() {
        let mut words = line.split_whitespace();
        let Some(kind) = words.next() else { continue };
        let name = words.next().expect("fighter name");
        let text = fs::read_to_string(dir("KIT_DIR").join(format!("{kind}.kit"))).unwrap();
        let kit = FighterKit::parse(&text).unwrap();
        // The kit parser intentionally drops angled variants. Retain their raw
        // gbox keys for the data audit, without pretending they are plannable.
        let raw_ground: Vec<_> = text.lines().filter_map(|line| {
            let w: Vec<_> = line.split_whitespace().collect();
            if w.first() != Some(&"gbox") { return None; }
            let mv = HitMove::parse(w[1])?;
            let field = |key: &str| w.iter().find_map(|s| s.strip_prefix(key)).unwrap().parse::<u32>().unwrap();
            Some((mv, field("f="), field("id=")))
        }).collect();
        fighters += 1;
        for ext in ["hits", "ghits"] {
            let h = read_hits(name, ext);
            for n in &h.hits {
                named += 1;
                if !n.damage_range(&h).damage_clear { ambiguous += 1; }
                let chosen = n.chosen(&h);
                if chosen.is_empty() { empty += 1; println!("EMPTY {name} {:?} {}", n.mv, n.name); }
                let variant = matches!(n.mv, HitMove::GroundHigh(_) | HitMove::GroundLow(_));
                if variant { angled += 1; }
                for (f, id) in chosen {
                    pairs += 1;
                    let exists = match n.mv {
                        HitMove::Air(a) => kit.boxes.iter().any(|b| b.aerial == a && b.status == ATTACK_AIR_STATUS && (b.hitbox.frame, b.hitbox.id) == (f, id)),
                        HitMove::Ground(g) => kit.ground_boxes.iter().any(|b| b.mv == g && (b.hitbox.frame, b.hitbox.id) == (f, id)),
                        _ => raw_ground.contains(&(n.mv, f, id)),
                    };
                    if !exists { missing += 1; println!("MISSING {name} {:?} {} frame={f} id={id}", n.mv, n.name); }
                }
            }
        }
    }
    println!("audit: {fighters} fighters, {named} named hits, {pairs} chosen pairs, {missing} missing, {ambiguous} ambiguous nominal damages, {angled} angled named hits, {empty} empty selections");
    assert_eq!(fighters, 77);
    assert_eq!(missing, 0);
    assert_eq!(empty, 0);
}

#[test]
#[ignore]
fn falcons_named_hits_by_hand() {
    let h = read_hits("captain", "hits");
    let named = |a, name| h.of(a).find(|n| n.name == name).unwrap();
    let knee = named(Aerial::Fair, "Knee");
    assert_eq!(knee.chosen(&h), [(14, 0)]);
    let r = knee.damage_range(&h);
    assert_eq!((r.wanted_from, r.wanted_below, r.damage_clear), (14.0, f32::MAX, true));
    let late = named(Aerial::Fair, "Late").damage_range(&h);
    assert_eq!((late.wanted_from, late.wanted_below), (0.0, 4.5));
    assert_eq!(named(Aerial::Uair, "Tipman").chosen(&h), [(11, 0), (11, 1), (12, 0), (12, 1)]);
    assert!(!named(Aerial::Uair, "Tipman").damage_range(&h).damage_clear);
    assert!(!named(Aerial::Uair, "Clean").damage_range(&h).damage_clear);
    for (name, id) in [("Meteor", 0), ("Close", 1)] {
        let n = named(Aerial::Dair, name);
        assert_eq!(n.chosen(&h), [(16, id), (17, id), (18, id)]);
        assert!(!n.damage_range(&h).damage_clear);
    }
}

#[test]
fn chosen_intersects_windows_excludes_unreachable_and_sorts() {
    let h = Hits::parse("window jab 1 f=5-6 boxes=2,0\nwindow jab 0 f=3 boxes=1,0\nwindow fair 0 f=99 boxes=0\nhit jab windows=1,0,1 boxes=2,1,0,0 dmg=4 does=x how=alone name=A\nunreachable jab window=1 box=0").unwrap();
    let n = h.ground_of(GroundMove::Jab).next().unwrap();
    assert_eq!(n.chosen(&h), [(3, 0), (3, 1), (5, 2), (6, 2)]);
    assert_eq!(h.ground_window_at(GroundMove::Jab, 6).unwrap().index, 1);
    assert!(h.ground_window_at(GroundMove::Jab, 4).is_none());
    assert_eq!(h.window_at(Aerial::Fair, 99).unwrap().index, 0);
    let r = n.damage_range(&h);
    assert_eq!((r.wanted_from, r.wanted_below, r.damage_clear), (0.0, f32::MAX, true));
    assert_eq!(HitMove::parse("ftilt_hi"), Some(HitMove::GroundHigh(GroundMove::Ftilt)));
    assert_eq!(HitMove::parse("fsmash_lw"), Some(HitMove::GroundLow(GroundMove::Fsmash)));
    assert!(Hits::parse("window unknown 0 f=1 boxes=0").is_err());
}

#[test]
#[ignore]
fn falcon_knee_planner_smoke() {
    use training_mod_partner::plan::{plan, Partner, Target, DEFAULT_HURT};
    use training_mod_partner::zelda::ZELDA_KIT;
    let text = fs::read_to_string(dir("KIT_DIR").join("11.kit")).unwrap();
    let fighter = FighterKit::parse(&text).unwrap();
    let h = read_hits("captain", "hits");
    let knee = h.of(Aerial::Fair).find(|n| n.name == "Knee").unwrap();
    let chosen = knee.chosen(&h);
    let range = knee.damage_range(&h);
    let hit = fighter.hits_of(Aerial::Fair).find(|n| n.damage.1 == 22.0).unwrap();
    let mut attack = fighter.attack(hit);
    attack.chosen = &chosen;
    // Broad damage range makes this exercise chosen, rather than just the 22% tier.
    attack.wanted_from = 0.0;
    attack.wanted_below = f32::MAX;
    assert_eq!(attack.boxes.iter().filter(|b| attack.wants(b)).map(|b| (b.frame, b.id)).collect::<Vec<_>>(), [(14, 0)]);
    let kit = fighter.kit(attack, &ZELDA_KIT);
    let path = vec![(18.0, 30.0); 90];
    let stun = vec![0.0; 90];
    let target = Target { path: &path, lands: None, you_x: 100.0, stun: &stun, percent: 60.0, weight: 98.0, gravity: 0.0, shapes: &[], hurt: DEFAULT_HURT, grow: 0.0, jostle: &[] };
    let p = plan(&kit, Partner::Standing { x: 0.0, y: 0.0 }, 1.0, &target, 1).unwrap();
    assert_eq!(p.miss, None, "{p:?}");
    assert_eq!(p.plan.hit_frame, 14);
    // Plan exposes the contact frame, not the box ID. A successful plan must
    // use a wanted box; the only wanted box on that frame is ID 0 above.
    assert!(range.damage_clear);
    println!("Knee smoke: successful contact frame {}, unique wanted box 0", p.plan.hit_frame);
}

#[test]
fn damage_midpoints_use_nearest_endpoints_and_keep_overlaps() {
    let h = Hits::parse("hit jab windows=0 boxes=0 dmg=2 does=x how=alone name=Low\nhit jab windows=0 boxes=1 dmg=6-8 does=x how=alone name=Middle\nhit jab windows=0 boxes=2 dmg=12 does=x how=alone name=High\nhit fair windows=0 boxes=0 dmg=7 does=x how=alone name=Other_move").unwrap();
    let r = h.hits[1].damage_range(&h);
    assert_eq!((r.wanted_from, r.wanted_below, r.damage_clear), (4.0, 10.0, true));
    let h = Hits::parse("hit jab windows=0 boxes=0 dmg=6-8 does=x how=alone name=A\nhit jab windows=0 boxes=1 dmg=7-9 does=x how=alone name=B\nhit jab windows=0 boxes=2 dmg=6-8 does=x how=alone name=Duplicate").unwrap();
    let r = h.hits[0].damage_range(&h);
    assert_eq!((r.wanted_from, r.wanted_below, r.damage_clear), (0.0, 8.5, false));
    let h = Hits::parse("window jab 0 f=1 boxes=0\nhit jab windows=0 boxes=0 dmg=1 does=x how=alone name=A\nunreachable jab window=0 box=0").unwrap();
    assert!(h.hits[0].chosen(&h).is_empty());
}
