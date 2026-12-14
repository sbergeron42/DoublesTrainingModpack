//! Each hit's Jump and Fast Fall on the Return Moves page (TAIGA-1-US-39, story #44): one line per hit (move, Jump, Fast Fall), the
//! Partner tab's Return Jump and Fast Fall carried into every hit by the settings migration.
use serde_json::json;
use training_mod_tui::*;

fn submenu(id: &'static str, titles: &[&'static str], on: usize) -> SubMenu<'static> {
    SubMenu {
        hidden_tail: 0,
        id,
        title: id,
        help_text: "",
        submenu_type: SubMenuType::ToggleSingle,
        toggles: StatefulTable::with_items(
            8,
            4,
            titles.iter().enumerate().map(|(i, title)| Toggle { title, value: (i == on) as u8, max: 1 }).collect(),
        ),
        slider: None,
    }
}

const JUMPS: [&str; 4] = ["Auto", "Full Hop", "Short Hop", "Double Jump"];
const FAST_FALLS: [&str; 3] = ["Auto", "Yes", "No"];

/// The page as training_mod_consts builds it: Hit, Jump, Fast Fall per line, then After Last Hit.
fn app() -> App<'static> {
    let mut app = App::new();
    app.editing_profile_idx = None;
    app.tabs.push(Tab {
        id: "partner",
        title: "Partner",
        submenus: StatefulTable::with_items(8, 4, vec![submenu("partner", &["None", "P2"], 0), submenu(RETURN_MOVES_GROUP, &[], 9)]),
    });
    app.tabs.state.select(Some(0));
    let mut rows = Vec::new();
    for i in 0..5 {
        rows.push(submenu(RETURN_STEP_ROWS[i], &["None", "Auto", "Back Air"], 0));
        rows.push(submenu(HIT_JUMP_ROWS[i], &JUMPS, 0));
        rows.push(submenu(HIT_FAST_FALL_ROWS[i], &FAST_FALLS, 0));
    }
    rows.push(submenu("partner_after_last_hit", &["End Exchange", "Repeat Last", "Auto", "Loop"], 0));
    app.groups.insert(
        RETURN_MOVES_GROUP,
        Tab { id: RETURN_MOVES_GROUP, title: "Return Moves", submenus: StatefulTable::with_items(8, RETURN_MOVES_COLUMNS, rows) },
    );
    app
}

#[test]
fn old_return_jump_and_fast_fall_go_to_every_hit() {
    let mut m = json!({ "partner_jump": [0, 0, 1, 0], "partner_ff_use": [0, 1, 0], "partner_hit_3_ff": [0, 0, 1] });
    let menu = m.as_object_mut().unwrap();
    migrate_menu(menu);
    assert!(menu.get(OLD_JUMP_ROW).is_none() && menu.get(OLD_FAST_FALL_ROW).is_none());
    for row in HIT_JUMP_ROWS {
        assert_eq!(menu[row], json!([0, 0, 1, 0]), "{row}");
    }
    for row in HIT_FAST_FALL_ROWS {
        let want = if row == "partner_hit_3_ff" { json!([0, 0, 1]) } else { json!([0, 1, 0]) };
        assert_eq!(menu[row], want, "{row}: a row saved already is kept");
    }
}

#[test]
fn a_file_without_the_old_rows_gets_nothing_added() {
    let mut m = json!({ "partner_return": [1, 0] });
    let menu = m.as_object_mut().unwrap();
    migrate_menu(menu);
    assert!(HIT_JUMP_ROWS.iter().chain(HIT_FAST_FALL_ROWS.iter()).all(|r| menu.get(*r).is_none()));
}

#[test]
fn rows_know_their_hit() {
    assert_eq!(hit_movement_of("partner_hit_1_jump"), Some(1));
    assert_eq!(hit_movement_of("partner_hit_5_ff"), Some(5));
    assert_eq!(hit_movement_of(RETURN_MOVE_ROW), None);
    assert_eq!(return_step_of("partner_hit_2_jump"), None);
}

#[test]
fn ground_moves_and_none_have_no_jump() {
    for m in ["None", "Jab", "Forward Smash Down", "Grab", "Up Special", "Dash Attack"] {
        assert!(move_has_no_jump(m), "{m}");
    }
    for m in ["Auto", "Back Air", "Dair Meteor", "Din's Fire", "Fair Sweet Spot"] {
        assert!(!move_has_no_jump(m), "{m}");
    }
}

#[test]
fn one_line_per_hit_and_each_row_saves_under_its_key() {
    let mut app = app();
    app.tabs.get_selected().unwrap().submenus.select(0, 1);
    app.on_a(); // Return Moves
    let tab = app.selected_tab();
    for i in 0..5 {
        assert_eq!(tab.submenus.get(i, 0).unwrap().id, RETURN_STEP_ROWS[i]);
        assert_eq!(tab.submenus.get(i, 1).unwrap().id, HIT_JUMP_ROWS[i]);
        assert_eq!(tab.submenus.get(i, 2).unwrap().id, HIT_FAST_FALL_ROWS[i]);
        assert!(tab.submenus.get(i, 3).is_none());
    }
    assert_eq!(tab.submenus.get(5, 0).unwrap().id, "partner_after_last_hit");
    let json: serde_json::Value = serde_json::from_str(&app.current_settings_to_json()).unwrap();
    for key in HIT_JUMP_ROWS.iter().chain(HIT_FAST_FALL_ROWS.iter()) {
        assert!(json.get(*key).is_some(), "{key} saved");
    }
}

#[test]
fn right_from_hit_two_reaches_its_jump_and_a_choice_sticks() {
    let mut app = app();
    app.tabs.get_selected().unwrap().submenus.select(0, 1);
    app.on_a(); // Return Moves
    app.selected_tab().submenus.select(1, 0); // Hit 2
    app.on_right();
    assert_eq!(app.selected_tab().submenus.get_selected().unwrap().id, "partner_hit_2_jump");
    app.on_a(); // its choices
    app.selected_submenu().toggles.select(0, 2); // Short Hop
    app.on_a();
    let json: serde_json::Value = serde_json::from_str(&app.current_settings_to_json()).unwrap();
    assert_eq!(json["partner_hit_2_jump"], json!([0, 0, 1, 0]));
    assert_eq!(json["partner_hit_1_jump"], json!([1, 0, 0, 0]));
}
