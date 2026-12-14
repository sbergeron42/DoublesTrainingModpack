//! TAIGA-1-US-45: Fair Sweet Spot, Bair Sweet Spot and Dair Meteor left the Return Move lists (the sweet spot or meteor is a hit
//! chosen on the aerial's page, X). A settings file's rows with them (Hit 1: 26 entries, Hits 2 to 5: 27) load under the new keys
//! without them, one of them chosen as its plain aerial, and `migrate_menu` returns it for the plugin to choose that hit.
use training_mod_tui::*;

fn one(len: usize, on: usize) -> Vec<u8> {
    let mut row = vec![0u8; len];
    row[on] = 1;
    row
}

fn pick(step: u8, aerial: &'static str, pick: OldPick) -> CarriedPick {
    CarriedPick { step, aerial, pick }
}

#[test]
fn hit_one_loses_the_sweet_spot_and_meteor_entries() {
    // Before Fair Sweet Spot, the same place; between it and Dair Meteor, two places sooner; after, three. The three become their
    // aerials (Forward Air 1, Back Air 2, Down Air 6), and come back as picks.
    for (old, new, carried) in [
        (0, 0, None),                                     // Auto
        (1, 1, None),                                     // Forward Air
        (2, 2, None),                                     // Back Air
        (3, 1, Some(pick(1, "fair", OldPick::Sweet))),    // Fair Sweet Spot: Forward Air
        (4, 2, Some(pick(1, "bair", OldPick::Sweet))),    // Bair Sweet Spot: Back Air
        (5, 3, None),                                     // Neutral Air
        (7, 5, None),                                     // Down Air
        (8, 5, Some(pick(1, "dair", OldPick::Meteor))),   // Dair Meteor: Down Air
        (9, 6, None),                                     // Jab
        (21, 18, None),                                   // Grab
        (25, 22, None),                                   // Down Special
    ] {
        let mut m = serde_json::json!({ MENU_RETURN_MOVE_ROW: one(MENU_RETURN_MOVE_LEN, old), "partner_after_last_hit": [0, 1, 0, 0] });
        let picks = migrate_menu(m.as_object_mut().unwrap());
        assert_eq!(m[RETURN_MOVE_ROW], serde_json::json!(one(RETURN_MOVE_LEN, new)), "old entry {old}");
        assert!(m.get(MENU_RETURN_MOVE_ROW).is_none());
        assert_eq!(m["partner_after_last_hit"], serde_json::json!([0, 1, 0, 0]));
        assert_eq!(picks, carried.into_iter().collect::<Vec<_>>(), "old entry {old}");
    }
}

#[test]
fn hits_two_to_five_lose_them_too() {
    for (i, (old_key, new_key)) in MENU_STEP_ROWS.iter().zip(&RETURN_STEP_ROWS[1..]).enumerate() {
        let step = i as u8 + 2;
        // None first: one place later than Hit 1's. Dair Meteor (9) is Down Air (6).
        let mut m = serde_json::Map::new();
        m.insert(old_key.to_string(), one(MENU_RETURN_MOVE_LEN + 1, 9).into());
        let picks = migrate_menu(&mut m);
        assert_eq!(m.get(*new_key).cloned(), Some(serde_json::json!(one(RETURN_MOVE_LEN + 1, 6))), "{old_key}");
        assert!(m.get(*old_key).is_none());
        assert_eq!(picks, [pick(step, "dair", OldPick::Meteor)]);
        // None stays None, Bair Sweet Spot (5) is Back Air (3).
        for (old, new, carried) in [(0, 0, vec![]), (5, 3, vec![pick(step, "bair", OldPick::Sweet)])] {
            let mut m = serde_json::Map::new();
            m.insert(old_key.to_string(), one(MENU_RETURN_MOVE_LEN + 1, old).into());
            assert_eq!(migrate_menu(&mut m), carried);
            assert_eq!(m.get(*new_key).cloned(), Some(serde_json::json!(one(RETURN_MOVE_LEN + 1, new))));
        }
    }
}

#[test]
fn older_rows_go_all_the_way() {
    // Playtest Build 2's row of 30 with Fair Sweet Spot: through TAIGA-1-US-41's row to the new one, Forward Air carried.
    let mut m = serde_json::json!({ LIST_RETURN_MOVE_ROW: one(LIST_RETURN_MOVE_LEN, 3) });
    assert_eq!(migrate_menu(m.as_object_mut().unwrap()), [pick(1, "fair", OldPick::Sweet)]);
    assert_eq!(m[RETURN_MOVE_ROW], serde_json::json!(one(RETURN_MOVE_LEN, 1)));
    assert_eq!(m.as_object().unwrap().len(), 1);
    // A row of 31 for Hit 3 with Dair Meteor (9): Down Air (6) under partner_hit_3_attack.
    let mut m = serde_json::json!({ "partner_hit_3": one(LIST_RETURN_MOVE_LEN + 1, 9) });
    assert_eq!(migrate_menu(m.as_object_mut().unwrap()), [pick(3, "dair", OldPick::Meteor)]);
    assert_eq!(m["partner_hit_3_attack"], serde_json::json!(one(RETURN_MOVE_LEN + 1, 6)));
    assert_eq!(m.as_object().unwrap().len(), 1);
    // TAIGA-1-US-6's row of 32 with Bair Sweet Spot (4).
    let mut m = serde_json::json!({ SPECIALS_RETURN_MOVE_ROW: one(SPECIALS_RETURN_MOVE_LEN, 4) });
    assert_eq!(migrate_menu(m.as_object_mut().unwrap()), [pick(1, "bair", OldPick::Sweet)]);
    assert_eq!(m[RETURN_MOVE_ROW], serde_json::json!(one(RETURN_MOVE_LEN, 2)));
}

#[test]
fn odd_rows_and_rows_saved_already() {
    // Another length: dropped (it loads as its default), nothing carried.
    let mut m = serde_json::json!({ MENU_RETURN_MOVE_ROW: [0, 0, 0, 1], "partner_hit_2_move": [1, 0] });
    assert!(migrate_menu(m.as_object_mut().unwrap()).is_empty());
    assert!(m.as_object().unwrap().is_empty());
    // A row under the new key wins: the old one still goes, and its pick isn't carried.
    let mut m = serde_json::json!({ MENU_RETURN_MOVE_ROW: one(26, 3), RETURN_MOVE_ROW: one(23, 4) });
    assert!(migrate_menu(m.as_object_mut().unwrap()).is_empty());
    assert_eq!(m[RETURN_MOVE_ROW], serde_json::json!(one(23, 4)));
    assert!(m.get(MENU_RETURN_MOVE_ROW).is_none());
    // A file converted already: nothing to do.
    let mut m = serde_json::json!({ RETURN_MOVE_ROW: one(23, 1), "partner_hit_2_attack": one(24, 0) });
    let before = m.clone();
    assert!(migrate_menu(m.as_object_mut().unwrap()).is_empty());
    assert_eq!(m, before);
}

#[test]
fn several_chosen_at_once() {
    // A row with more than one entry on (a hand-edited file): each becomes its aerial, each carried.
    let mut row = vec![0u8; MENU_RETURN_MOVE_LEN];
    row[3] = 1;
    row[8] = 1;
    let (row, picked) = drop_pick_entries(&row, 0);
    assert_eq!(row, { let mut w = vec![0u8; RETURN_MOVE_LEN]; w[1] = 1; w[5] = 1; w });
    assert_eq!(picked, [("fair", OldPick::Sweet), ("dair", OldPick::Meteor)]);
}
