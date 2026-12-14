//! TAIGA-1-US-41: Din's Fire, Phantom Slash, Farore's Wind and Nayru's Love left the Return Move lists (Zelda's specials are her
//! four Specials). A settings file's rows with them (Hit 1: 30 entries, Hits 2 to 5: 31) load under the new keys without them, a
//! Zelda entry chosen as her Special. Since TAIGA-1-US-45 they go on to lose the Sweet Spot and Meteor entries too
//! (`drop_pick_entries`, test_sweet_spot_migration.rs): `after_us41` is a row of US-41's as it loads now.
use training_mod_tui::*;

/// A row of TAIGA-1-US-41's (26 entries, Hits 2 to 5: 27) after TAIGA-1-US-45's conversion.
fn after_us41(row: Vec<u8>) -> serde_json::Value {
    let shift = row.len() - MENU_RETURN_MOVE_LEN;
    serde_json::json!(drop_pick_entries(&row, shift).0)
}

fn one(len: usize, on: usize) -> Vec<u8> {
    let mut row = vec![0u8; len];
    row[on] = 1;
    row
}

/// Hit 1's row of 30 after `migrate_menu`, with entry `on` chosen: the row under the new key, and whether the old key went.
fn hit1(on: usize) -> (Option<serde_json::Value>, bool) {
    let mut m = serde_json::json!({ LIST_RETURN_MOVE_ROW: one(LIST_RETURN_MOVE_LEN, on), "partner_after_last_hit": [0, 1, 0, 0] });
    migrate_menu(m.as_object_mut().unwrap());
    assert_eq!(m["partner_after_last_hit"], serde_json::json!([0, 1, 0, 0]));
    (m.get(RETURN_MOVE_ROW).cloned(), m.get(LIST_RETURN_MOVE_ROW).is_none() && m.get(MENU_RETURN_MOVE_ROW).is_none())
}

#[test]
fn hit_one_loses_zeldas_entries() {
    // Before Zelda's entries, the same place; after them, four places sooner; hers become her Specials (Neutral 22, Side 23,
    // Up 24, Down 25).
    for (old, new) in [
        (0, 0),   // Auto
        (8, 8),   // Dair Meteor (then Down Air)
        (9, 23),  // Din's Fire: Side Special
        (10, 25), // Phantom Slash: Down Special
        (11, 24), // Farore's Wind: Up Special
        (12, 22), // Nayru's Love: Neutral Special
        (13, 9),  // Jab
        (25, 21), // Grab
        (26, 22), // Neutral Special
        (29, 25), // Down Special
    ] {
        let (row, gone) = hit1(old);
        assert_eq!(row, Some(after_us41(one(MENU_RETURN_MOVE_LEN, new))), "old entry {old}");
        assert!(gone);
    }
}

#[test]
fn hits_two_to_five_lose_zeldas_entries() {
    for (i, (old_key, new_key)) in OLD_STEP_ROWS.iter().zip(&RETURN_STEP_ROWS[1..]).enumerate() {
        let mid_key = MENU_STEP_ROWS[i];
        // None first: one place later than Hit 1's. Hit 2 had Din's Fire, Hit 3 Phantom Slash, and so on.
        let (old, new) = [(10, 24), (11, 26), (12, 25), (13, 23)][i];
        let mut m = serde_json::Map::new();
        m.insert(old_key.to_string(), one(LIST_RETURN_MOVE_LEN + 1, old).into());
        migrate_menu(&mut m);
        assert_eq!(m.get(*new_key).cloned(), Some(after_us41(one(MENU_RETURN_MOVE_LEN + 1, new))), "{old_key}");
        assert!(m.get(*old_key).is_none() && m.get(mid_key).is_none());
        // None stays None.
        let mut m = serde_json::Map::new();
        m.insert(old_key.to_string(), one(LIST_RETURN_MOVE_LEN + 1, 0).into());
        migrate_menu(&mut m);
        assert_eq!(m.get(*new_key).cloned(), Some(serde_json::json!(one(RETURN_MOVE_LEN + 1, 0))));
    }
}

#[test]
fn odd_rows_and_rows_saved_already() {
    // Another length: dropped (it loads as its default), never kept to fail the file.
    let mut m = serde_json::json!({ LIST_RETURN_MOVE_ROW: [1, 0, 0], "partner_hit_2": [1, 0] });
    migrate_menu(m.as_object_mut().unwrap());
    assert!(m.get(RETURN_MOVE_ROW).is_none() && m.get("partner_hit_2_attack").is_none() && m.get("partner_hit_2_move").is_none());
    assert!(m.get(LIST_RETURN_MOVE_ROW).is_none() && m.get("partner_hit_2").is_none());
    // A row under the new key wins; the old one still goes.
    let mut m = serde_json::json!({ LIST_RETURN_MOVE_ROW: one(30, 9), RETURN_MOVE_ROW: one(23, 1) });
    migrate_menu(m.as_object_mut().unwrap());
    assert_eq!(m[RETURN_MOVE_ROW], serde_json::json!(one(23, 1)));
    assert!(m.get(LIST_RETURN_MOVE_ROW).is_none());
    // A file from before Playtest Build 2 goes all the way: TAIGA-1-US-6's row of 32 with Nayru's Love (12) chosen.
    let mut m = serde_json::json!({ SPECIALS_RETURN_MOVE_ROW: one(SPECIALS_RETURN_MOVE_LEN, 12) });
    migrate_menu(m.as_object_mut().unwrap());
    assert_eq!(m[RETURN_MOVE_ROW], after_us41(one(26, 22)));
    assert_eq!(m.as_object().unwrap().len(), 1);
}
