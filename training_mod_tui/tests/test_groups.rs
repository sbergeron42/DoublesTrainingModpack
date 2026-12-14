//! A group button (Partner tab's Grab & Throw, TAIGA-1-US-14): a page of buttons, saved under the buttons' own keys, with
//! On/Off checkboxes flipped by A on the button.
use training_mod_tui::*;

fn toggles(titles: &[&'static str], first_on: bool) -> StatefulTable<Toggle<'static>> {
    StatefulTable::with_items(
        8,
        4,
        titles
            .iter()
            .enumerate()
            .map(|(i, title)| Toggle {
                title,
                value: (i == 0 && first_on) as u8,
                max: 1,
            })
            .collect(),
    )
}

fn submenu(id: &'static str, titles: &[&'static str], first_on: bool) -> SubMenu<'static> {
    SubMenu {
        hidden_tail: 0,
        id,
        title: id,
        help_text: "",
        submenu_type: SubMenuType::ToggleSingle,
        toggles: toggles(titles, first_on),
        slider: None,
    }
}

fn app() -> App<'static> {
    let mut app = App::new();
    app.editing_profile_idx = None;
    app.tabs.push(Tab {
        id: "partner",
        title: "Partner",
        submenus: StatefulTable::with_items(
            8,
            4,
            vec![
                submenu("partner", &["None", "P2"], true),
                submenu(GRAB_THROW_GROUP, &[], false),
                submenu("partner_return", &["On", "Off"], false),
            ],
        ),
    });
    app.tabs.push(Tab {
        id: "misc",
        title: "Misc",
        submenus: StatefulTable::with_items(8, 4, vec![submenu("misc_row", &["A", "B"], true)]),
    });
    app.tabs.state.select(Some(0));
    app.groups.insert(
        GRAB_THROW_GROUP,
        Tab {
            id: GRAB_THROW_GROUP,
            title: "Grab & Throw",
            submenus: StatefulTable::with_items(
                8,
                4,
                vec![
                    submenu(GRAB_ON_RESET_ROW, &["On", "Off"], true),
                    submenu("partner_throws", &["Forward", "Back"], true),
                ],
            ),
        },
    );
    app.checkboxes.push(GRAB_ON_RESET_ROW);
    app
}

fn saved(app: &App) -> serde_json::Map<String, serde_json::Value> {
    serde_json::from_str(&app.current_settings_to_json()).unwrap()
}

/// Select the Grab & Throw button (second on the Partner tab) and open it.
fn open_group(app: &mut App) {
    app.on_right();
    assert_eq!(app.selected_submenu().id, GRAB_THROW_GROUP);
    app.on_a();
}

#[test]
fn the_group_opens_its_page_and_b_comes_back() {
    let mut app = app();
    open_group(&mut app);
    assert_eq!(app.active_group, Some(GRAB_THROW_GROUP));
    assert_eq!(app.page, AppPage::SUBMENU);
    assert_eq!(app.group_title(), Some("Grab & Throw"));
    assert_eq!(app.selected_submenu().id, GRAB_ON_RESET_ROW);
    // Throw: its own page, and B back to the group's page
    app.on_right();
    assert_eq!(app.selected_submenu().id, "partner_throws");
    app.on_a();
    assert_eq!(app.page, AppPage::TOGGLE);
    app.on_right();
    app.on_a();
    assert_eq!(app.selected_submenu().toggles.get(0, 1).unwrap().value, 1);
    app.on_b();
    assert_eq!((app.page, app.active_group), (AppPage::SUBMENU, Some(GRAB_THROW_GROUP)));
    // B on the group's page: the tab, on the group's button; B again closes
    app.on_b();
    assert_eq!((app.page, app.active_group), (AppPage::SUBMENU, None));
    assert_eq!(app.selected_submenu().id, GRAB_THROW_GROUP);
    app.on_b();
    assert_eq!(app.page, AppPage::CLOSE);
}

#[test]
fn a_flips_the_checkbox_on_its_button() {
    let mut app = app();
    open_group(&mut app);
    assert!(App::checkbox_on(app.selected_submenu()));
    app.on_a();
    assert_eq!(app.page, AppPage::SUBMENU, "a checkbox has no page of its own");
    assert!(!App::checkbox_on(app.selected_submenu()));
    assert_eq!(saved(&app)[GRAB_ON_RESET_ROW], serde_json::json!([0, 1]));
    app.on_a();
    assert_eq!(saved(&app)[GRAB_ON_RESET_ROW], serde_json::json!([1, 0]));
}

#[test]
fn saved_under_the_rows_own_keys_and_loaded_back() {
    let mut app = app();
    let m = saved(&app);
    assert!(!m.contains_key(GRAB_THROW_GROUP), "the group's button holds no setting");
    for key in ["partner", "partner_return", "misc_row", GRAB_ON_RESET_ROW, "partner_throws"] {
        assert!(m.contains_key(key), "{key} saved");
    }
    // A settings file from before the group loads into the group's rows, one row or all
    app.update_all_from_json(r#"{"partner_grab_on_reset":[0,1],"partner_throws":[0,1]}"#);
    let m = saved(&app);
    assert_eq!(m[GRAB_ON_RESET_ROW], serde_json::json!([0, 1]));
    assert_eq!(m["partner_throws"], serde_json::json!([0, 1]));
    app.update_one_from_json(r#"{"partner_throws":[1,0]}"#, "partner_throws");
    assert_eq!(saved(&app)["partner_throws"], serde_json::json!([1, 0]));
}

#[test]
fn reset_current_on_a_group_row_uses_its_default() {
    let mut app = app();
    app.save_default_settings();
    open_group(&mut app);
    app.on_right();
    app.on_a();
    app.on_right();
    app.on_a();
    assert_eq!(saved(&app)["partner_throws"], serde_json::json!([0, 1]));
    app.on_r();
    app.on_left();
    assert!(app.confirm());
    app.on_a();
    assert_eq!(saved(&app)["partner_throws"], serde_json::json!([1, 0]));
    assert_eq!(app.active_group, Some(GRAB_THROW_GROUP));
}

#[test]
fn changing_tab_or_reopening_leaves_the_group() {
    let mut app = app();
    open_group(&mut app);
    app.on_zr();
    assert_eq!(app.active_group, None);
    assert_eq!(app.selected_submenu().id, "misc_row");
    app.on_zl();
    assert_eq!(app.selected_submenu().id, GRAB_THROW_GROUP);
    app.on_a();
    assert_eq!(app.active_group, Some(GRAB_THROW_GROUP));
    app.open();
    assert_eq!(app.active_group, None);
}
