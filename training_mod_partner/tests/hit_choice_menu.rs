use training_mod_partner::{
    hit_choice::{HitChoices, HIT_MENU_MOVES},
    hits::Hits,
};

#[test]
#[ignore = "requires local HITS_DIR and KINDS data copies"]
fn every_cast_name_round_trips_and_every_menu_fits() {
    let dir = std::path::PathBuf::from(std::env::var("HITS_DIR").expect("HITS_DIR"));
    let kinds = std::fs::read_to_string(std::env::var("KINDS").expect("KINDS")).unwrap();
    let mut fighters = 0;
    let mut count = 0;
    for line in kinds.lines().filter(|l| !l.trim().is_empty()) {
        let words: Vec<_> = line.split_whitespace().collect();
        let kind: i32 = words[0].parse().unwrap();
        let mut text = String::new();
        for ext in ["hits", "ghits"] {
            text.push_str(
                &std::fs::read_to_string(dir.join(format!("{}.{ext}", words[1]))).unwrap(),
            );
            text.push('\n');
        }
        let hits = Hits::parse(&text).unwrap();
        let mut choices = HitChoices::default();
        for cell in HIT_MENU_MOVES {
            let names: Vec<_> = hits.of_move(cell.mv).map(|h| h.name.clone()).collect();
            assert!(
                names.len() <= 32,
                "{} {} overflows grid",
                words[1],
                cell.title
            );
            count += names.len();
            choices.set(kind, cell.mv, names.clone());
            let reloaded = HitChoices::parse(&choices.to_string());
            assert_eq!(
                reloaded.get(kind, cell.mv),
                names,
                "{} {}",
                words[1],
                cell.title
            );
            let resolved = reloaded.resolve(kind, cell.mv, &hits);
            assert_eq!(
                resolved.len(),
                hits.of_move(cell.mv)
                    .filter(|h| !h.chosen(&hits).is_empty())
                    .count()
            );
            assert!(reloaded.resolve(999, cell.mv, &hits).is_empty());
        }
        fighters += 1;
    }
    assert_eq!(fighters, 77);
    println!(
        "{fighters} fighters, {count} menu hit names round-tripped; all moves fit the 8x4 grid"
    );
}
