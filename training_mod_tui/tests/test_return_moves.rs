//! The Partner tab's Return Moves page (TAIGA-1-US-24, story #29): Hit 1 (the Return Move row, its saved key) to Hit 5 and After Last
//! Hit, a group like Grab & Throw. X on a move in any hit's list opens the move's own page, and the plugin loads that hit's choices
//! into it (`App::hit_step`, `App::open_return_step`).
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

const MOVES: [&str; 3] = ["Auto", "Back Air", "Grab"];
const STEPS: [&str; 4] = ["None", "Auto", "Back Air", "Grab"];

fn app() -> App<'static> {
    let mut app = App::new();
    app.editing_profile_idx = None;
    app.tabs.push(Tab {
        id: "partner",
        title: "Partner",
        submenus: StatefulTable::with_items(
            8,
            4,
            vec![submenu("partner", &["None", "P2"], 0), submenu(RETURN_MOVES_GROUP, &[], 9), submenu("partner_return", &["On", "Off"], 0)],
        ),
    });
    app.tabs.state.select(Some(0));
    let mut rows = vec![submenu(RETURN_MOVE_ROW, &MOVES, 0)];
    for id in &RETURN_STEP_ROWS[1..] {
        rows.push(submenu(id, &STEPS, 0));
    }
    rows.push(submenu("partner_after_last_hit", &["End Exchange", "Repeat Last", "Auto", "Loop"], 0));
    app.groups.insert(
        RETURN_MOVES_GROUP,
        Tab { id: RETURN_MOVES_GROUP, title: "Return Moves", submenus: StatefulTable::with_items(8, 4, rows) },
    );
    let mut bair = submenu("hit_bair", &["", ""], 9);
    bair.submenu_type = SubMenuType::ToggleMultiple;
    app.hit_children.insert("hit_bair", bair);
    app.runtime_submenus.insert("hit_bair", RuntimeSubMenu::default());
    app
}

#[test]
fn hit_rows_are_steps_one_to_five() {
    assert_eq!(return_step_of(RETURN_MOVE_ROW), Some(1));
    assert_eq!(return_step_of("partner_hit_2_attack"), Some(2));
    assert_eq!(return_step_of("partner_hit_5_attack"), Some(5));
    assert_eq!(return_step_of("partner_after_last_hit"), None);
    assert_eq!(return_step_of(RETURN_MOVES_GROUP), None);
}

#[test]
fn rows_save_under_their_own_keys_and_hit_one_keeps_the_return_move_key() {
    let app = app();
    let json: serde_json::Value = serde_json::from_str(&app.current_settings_to_json()).unwrap();
    for key in RETURN_STEP_ROWS.iter().chain(["partner_after_last_hit"].iter()) {
        assert!(json.get(*key).is_some(), "{key} saved");
    }
    assert_eq!(json[RETURN_MOVE_ROW].as_array().unwrap().len(), MOVES.len());
    assert!(json.get(RETURN_MOVES_GROUP).is_none());
}

#[test]
fn x_on_a_move_in_hit_three_opens_its_page_for_hit_three() {
    let mut app = app();
    app.tabs.get_selected().unwrap().submenus.select(0, 1);
    app.on_a(); // Return Moves
    assert_eq!(app.group_title(), Some("Return Moves"));
    assert_eq!(app.open_return_step(), None); // its buttons, no list open
    app.selected_tab().submenus.select(0, 2); // Hit 3
    app.on_a();
    assert_eq!(app.page, AppPage::TOGGLE);
    assert_eq!(app.open_return_step(), Some(3));
    assert!(app.is_return_move_page());
    app.selected_submenu().toggles.select(0, 2); // Back Air
    app.on_a();
    app.on_x();
    assert_eq!(app.active_hit_child, Some("hit_bair"));
    // The move's own page is over Hit 3's list: still Hit 3, and X there does nothing more.
    assert_eq!(app.open_return_step(), Some(3));
    assert!(!app.is_return_move_page());
    app.on_b();
    assert!(app.active_hit_child.is_none());
    app.on_b();
    assert_eq!(app.page, AppPage::SUBMENU);
    assert_eq!(app.open_return_step(), None);
    let json: serde_json::Value = serde_json::from_str(&app.current_settings_to_json()).unwrap();
    assert_eq!(json["partner_hit_3_attack"], serde_json::json!([0, 0, 1, 0]));
    assert!(json.get("hit_bair").is_none());
}

#[test]
fn none_clears_the_hits_after_it() {
    let mut app = app();
    let json = |app: &App| -> serde_json::Value { serde_json::from_str(&app.current_settings_to_json()).unwrap() };
    app.tabs.get_selected().unwrap().submenus.select(0, 1);
    app.on_a();
    for col in 1..4 {
        // Hits 2, 3 and 4: Back Air
        app.selected_tab().submenus.select(0, col);
        app.on_a();
        app.selected_submenu().toggles.select(0, 2);
        app.on_a();
        app.on_b();
    }
    assert_eq!(json(&app)["partner_hit_4_attack"], serde_json::json!([0, 0, 1, 0]));
    // Hit 3 back to None: Hit 4 goes too; Hit 2 stays.
    app.selected_tab().submenus.select(0, 2);
    app.on_a();
    app.selected_submenu().toggles.select(0, 0);
    app.on_a();
    let j = json(&app);
    assert_eq!(j["partner_hit_2_attack"], serde_json::json!([0, 0, 1, 0]));
    assert_eq!(j["partner_hit_3_attack"], serde_json::json!([1, 0, 0, 0]));
    assert_eq!(j["partner_hit_4_attack"], serde_json::json!([1, 0, 0, 0]));
    assert_eq!(j["partner_hit_5_attack"], serde_json::json!([1, 0, 0, 0]));
    // Hit 1's list has no None: picking a move there clears nothing.
    app.on_b();
    app.selected_tab().submenus.select(0, 1);
    app.on_a();
    app.selected_submenu().toggles.select(0, 2);
    app.on_a();
    app.on_b();
    app.selected_tab().submenus.select(0, 0);
    app.on_a();
    app.selected_submenu().toggles.select(0, 0);
    app.on_a();
    assert_eq!(json(&app)["partner_hit_2_attack"], serde_json::json!([0, 0, 1, 0]));
}

#[test]
fn x_on_none_opens_nothing() {
    let mut app = app();
    app.tabs.get_selected().unwrap().submenus.select(0, 1);
    app.on_a();
    app.selected_tab().submenus.select(0, 1); // Hit 2
    app.on_a();
    app.on_x(); // on None
    assert!(app.active_hit_child.is_none());
    assert_eq!(app.open_return_step(), Some(2));
}
