use training_mod_tui::*;

fn submenu(id: &'static str, titles: &[&'static str]) -> SubMenu<'static> {
    SubMenu {
        hidden_tail: 0,
        id,
        title: id,
        help_text: "",
        submenu_type: SubMenuType::ToggleMultiple,
        toggles: StatefulTable::with_items(
            8,
            4,
            titles
                .iter()
                .map(|title| Toggle {
                    title,
                    value: 0,
                    max: 1,
                })
                .collect(),
        ),
        slider: None,
    }
}

fn app() -> App<'static> {
    let mut app = App::new();
    app.editing_profile_idx = None;
    let mut row = submenu(
        RETURN_MOVE_ROW,
        &["Auto", "Forward Air", "Back Air", "Neutral Special"],
    );
    row.submenu_type = SubMenuType::ToggleSingle;
    row.toggles.get_mut(0, 0).unwrap().value = 1;
    app.tabs.push(Tab {
        id: "partner",
        title: "Partner",
        submenus: StatefulTable::with_items(8, 4, vec![row]),
    });
    app.tabs.state.select(Some(0));
    app.hit_children
        .insert("hit_fair", submenu("hit_fair", &["Knee", "Late"]));
    app.runtime_submenus
        .insert("hit_fair", RuntimeSubMenu::default());
    app
}

#[test]
fn child_multiselect_back_alias_and_json_isolation() {
    let mut app = app();
    let json = app.current_settings_to_json();
    app.on_a();
    app.on_right();
    app.on_x();
    assert_eq!(app.active_hit_child, Some("hit_fair"));
    app.on_a();
    app.on_right();
    app.on_a();
    assert_eq!(
        app.selected_submenu()
            .toggles
            .iter()
            .map(|t| t.value)
            .collect::<Vec<_>>(),
        [1, 1]
    );
    app.on_x(); // never saves defaults in a child
    assert!(app.serialized_default_settings.is_empty());
    assert_eq!(app.current_settings_to_json(), json);
    app.on_b();
    assert_eq!(app.page, AppPage::TOGGLE);
    assert_eq!(
        app.selected_submenu().selected_toggle().title,
        "Forward Air"
    );
    app.on_x(); // opened again, the same choices (Fair Sweet Spot shared them until TAIGA-1-US-45)
    assert_eq!(
        app.selected_submenu()
            .toggles
            .iter()
            .map(|t| t.value)
            .collect::<Vec<_>>(),
        [1, 1]
    );
    app.on_r();
    app.on_right(); // confirm reset
    app.on_a();
    assert_eq!(
        app.selected_submenu()
            .toggles
            .iter()
            .map(|t| t.value)
            .collect::<Vec<_>>(),
        [0, 0]
    );
    assert_eq!(app.current_settings_to_json(), json);
    app.on_b();
    app.on_b();
    assert_eq!(app.page, AppPage::SUBMENU);
    app.on_x();
    assert_eq!(app.serialized_default_settings, json);
}

#[test]
fn unsupported_moves_and_empty_child_are_safe() {
    let mut app = app();
    app.on_a();
    app.on_x(); // Auto
    assert!(app.active_hit_child.is_none());
    app.selected_submenu().toggles.select(0, 3);
    app.on_x(); // a special whose page the plugin did not load (no partner)
    assert!(app.active_hit_child.is_none());
    assert!(app.serialized_default_settings.is_empty());
    app.hit_children
        .insert("hit_fair", submenu("hit_fair", &[]));
    app.selected_submenu().toggles.select(0, 1);
    app.on_x();
    app.on_a();
    app.on_y();
    app.on_up();
    app.on_down();
    app.on_left();
    app.on_right();
    assert!(!app.should_show_clear_keyhelp());
    app.on_b();
    assert!(app.active_hit_child.is_none());
    app.on_x();
    app.on_start();
    assert_eq!(app.page, AppPage::CLOSE);
    app.open();
    assert!(app.active_hit_child.is_none());
}

#[test]
fn all_return_move_mappings() {
    for (title, id) in [
        ("Forward Air", "hit_fair"),
        ("Back Air", "hit_bair"),
        ("Neutral Air", "hit_nair"),
        ("Up Air", "hit_uair"),
        ("Down Air", "hit_dair"),
        ("Jab", "hit_jab"),
        ("Dash Attack", "hit_dash_attack"),
        ("Forward Tilt", "hit_ftilt"),
        ("Up Tilt", "hit_utilt"),
        ("Down Tilt", "hit_dtilt"),
        ("Forward Smash", "hit_fsmash"),
        ("Up Smash", "hit_usmash"),
        ("Down Smash", "hit_dsmash"),
        ("Grab", GRAB_FACING_ID),
        // TAIGA-1-US-41: the four Specials have hit pages (Zelda's list her specials' hits).
        ("Neutral Special", "hit_special_n"),
        ("Side Special", "hit_special_s"),
        ("Up Special", "hit_special_hi"),
        ("Down Special", "hit_special_lw"),
    ] {
        assert_eq!(return_hit_id(title), Some(id));
    }
    for title in [
        "Auto",
        "Din's Fire",
        "Phantom Slash",
        "Farore's Wind",
        "Nayru's Love",
        // TAIGA-1-US-45: the aerial's page holds its sweet spot and meteor.
        "Fair Sweet Spot",
        "Bair Sweet Spot",
        "Dair Meteor",
    ] {
        assert_eq!(return_hit_id(title), None);
    }
}

/// TAIGA-1-US-9: X on Grab opens its facing page, one of two, and the choice stays out of the saved rows.
#[test]
fn grab_opens_its_facing_page() {
    let mut app = App::new();
    app.editing_profile_idx = None;
    let mut row = submenu(RETURN_MOVE_ROW, &["Auto", "Forward Air", "Grab"]);
    row.submenu_type = SubMenuType::ToggleSingle;
    row.toggles.get_mut(0, 0).unwrap().value = 1;
    app.tabs.push(Tab { id: "partner", title: "Partner", submenus: StatefulTable::with_items(8, 4, vec![row]) });
    app.tabs.state.select(Some(0));
    let mut page = submenu(GRAB_FACING_ID, &["", ""]);
    page.submenu_type = SubMenuType::ToggleSingle;
    page.toggles.get_mut(0, 0).unwrap().value = 1;
    app.hit_children.insert(GRAB_FACING_ID, page);
    app.runtime_submenus.insert(GRAB_FACING_ID, RuntimeSubMenu::default());
    let json = app.current_settings_to_json();
    assert!(!json.contains(GRAB_FACING_ID));
    app.on_a();
    app.selected_submenu().toggles.select(0, 2);
    app.on_x();
    assert_eq!(app.active_hit_child, Some(GRAB_FACING_ID));
    app.on_right();
    app.on_a();
    let values: Vec<u8> = app.selected_submenu().toggles.iter().map(|t| t.value).collect();
    assert_eq!(values, [0, 1]);
    app.on_left();
    app.on_a();
    let values: Vec<u8> = app.selected_submenu().toggles.iter().map(|t| t.value).collect();
    assert_eq!(values, [1, 0]);
    assert_eq!(app.current_settings_to_json(), json);
    app.on_b();
    assert!(app.active_hit_child.is_none());
    assert_eq!(app.selected_submenu().selected_toggle().title, "Grab");
}

/// TAIGA-1-US-9: a settings file's old Return Move row (28 entries, Dash Grab and Pivot Grab last) loads as the new row.
#[test]
fn the_old_return_move_row_migrates() {
    let row = |old: Vec<u8>| {
        let mut m = serde_json::json!({ OLD_RETURN_MOVE_ROW: old, "partner_jump": [1, 0, 0, 0] });
        migrate_return_move_row(m.as_object_mut().unwrap());
        assert!(m.get(OLD_RETURN_MOVE_ROW).is_none());
        assert_eq!(m["partner_jump"], serde_json::json!([1, 0, 0, 0]));
        m.get(RETURN_MOVE_ROW).cloned()
    };
    for (old_on, new_on) in [(0, 0), (1, 1), (24, 24), (25, 25), (26, 25), (27, 25)] {
        let mut old = vec![0u8; OLD_RETURN_MOVE_LEN];
        old[old_on] = 1;
        let mut want = vec![0u8; LIST_RETURN_MOVE_LEN];
        want[new_on] = 1;
        // Then TAIGA-1-US-41's row without Zelda's four entries, and TAIGA-1-US-45's without the Sweet Spot and Meteor entries.
        let want = drop_pick_entries(&drop_zelda_entries(&want, ZELDA_ENTRIES_AT), 0).0;
        assert_eq!(row(old), Some(serde_json::json!(want)), "old entry {old_on}");
    }
    // Another length is left out (Auto), never kept to fail the file.
    assert_eq!(row(vec![1, 0, 0]), None);
    // A file that already has the new row keeps it.
    let mut m = serde_json::json!({ OLD_RETURN_MOVE_ROW: vec![0u8; 28], RETURN_MOVE_ROW: [0, 1] });
    migrate_return_move_row(m.as_object_mut().unwrap());
    assert_eq!(m[RETURN_MOVE_ROW], serde_json::json!([0, 1]));
}

/// TAIGA-1-US-13 (Playtest Build 2): rows saved by TAIGA-1-US-9's builds (26, one Grab) and TAIGA-1-US-6's builds (32, Dash and
/// Pivot Grab then the four specials) load as the merged row of 30 (one Grab, then the four specials).
#[test]
fn the_facing_and_specials_rows_migrate() {
    let row = |key: &str, old: Vec<u8>| {
        let mut m = serde_json::Map::new();
        m.insert(key.to_string(), old.into());
        migrate_menu(&mut m);
        assert!(m.get(key).is_none(), "{key} left behind");
        m.get(RETURN_MOVE_ROW).cloned()
    };
    let want = |on: usize| {
        let mut w = vec![0u8; LIST_RETURN_MOVE_LEN];
        w[on] = 1;
        Some(serde_json::json!(drop_pick_entries(&drop_zelda_entries(&w, ZELDA_ENTRIES_AT), 0).0))
    };
    // TAIGA-1-US-9's row: the same entries, specials off.
    for on in [0, 24, 25] {
        let mut old = vec![0u8; FACING_RETURN_MOVE_LEN];
        old[on] = 1;
        assert_eq!(row(FACING_RETURN_MOVE_ROW, old), want(on), "facing row entry {on}");
    }
    // TAIGA-1-US-6's row: Dash and Pivot Grab become Grab, specials move up two.
    for (old_on, new_on) in [(0, 0), (25, 25), (26, 25), (27, 25), (28, 26), (29, 27), (30, 28), (31, 29)] {
        let mut old = vec![0u8; SPECIALS_RETURN_MOVE_LEN];
        old[old_on] = 1;
        assert_eq!(row(SPECIALS_RETURN_MOVE_ROW, old), want(new_on), "specials row entry {old_on}");
    }
    // Wrong lengths load as Auto.
    assert_eq!(row(FACING_RETURN_MOVE_ROW, vec![1; 28]), None);
    assert_eq!(row(SPECIALS_RETURN_MOVE_ROW, vec![1; 26]), None);
    // Several old keys in one file: the newest (specials) wins and all old keys go.
    let mut a = vec![0u8; SPECIALS_RETURN_MOVE_LEN];
    a[31] = 1;
    let mut m = serde_json::json!({ OLD_RETURN_MOVE_ROW: vec![1u8; 28], FACING_RETURN_MOVE_ROW: vec![0u8; 26], SPECIALS_RETURN_MOVE_ROW: a });
    migrate_menu(m.as_object_mut().unwrap());
    assert_eq!(m.get(RETURN_MOVE_ROW).cloned(), want(29));
    for k in [OLD_RETURN_MOVE_ROW, FACING_RETURN_MOVE_ROW, SPECIALS_RETURN_MOVE_ROW] {
        assert!(m.get(k).is_none());
    }
}

/// TAIGA-1-US-11: the Mode row (Throw Feeder / Return) became Grab on Reset and Return, in both saved menus; since TAIGA-1-US-50
/// those are the Drill (Return / Feed, then Return / Feed Only: rows of 3).
#[test]
fn the_old_mode_row_migrates() {
    let drill = |old: serde_json::Value| {
        let mut m = serde_json::json!({ OLD_MODE_ROW: old, "partner_takeover": [1, 0] });
        migrate_menu(m.as_object_mut().unwrap());
        assert!(m.get(OLD_MODE_ROW).is_none() && m.get(GRAB_ON_RESET_ROW).is_none() && m.get(RETURN_ROW).is_none());
        assert_eq!(m["partner_takeover"], serde_json::json!([1, 0]));
        m.get(DRILL_ROW).cloned()
    };
    // Throw Feeder: grab on, return off: Feed Only. Return: grab off, return on: Return.
    assert_eq!(drill(serde_json::json!([1, 0])), Some(serde_json::json!([0, 0, 1])));
    assert_eq!(drill(serde_json::json!([0, 1])), Some(serde_json::json!([1, 0, 0])));
    // Anything else: dropped, the Drill's default loads.
    assert_eq!(drill(serde_json::json!([1, 1])), None);
    assert_eq!(drill(serde_json::json!("x")), None);
    // Grab on Reset and Return saved already win over the Mode row: both on is Feed, then Return.
    let mut m = serde_json::json!({ OLD_MODE_ROW: [0, 1], GRAB_ON_RESET_ROW: [1, 0], RETURN_ROW: [1, 0] });
    migrate_menu(m.as_object_mut().unwrap());
    assert_eq!(m[DRILL_ROW], serde_json::json!([0, 1, 0]));
    // Both migrations in one file (a settings file from before TAIGA-1-US-9).
    let mut old = vec![0u8; OLD_RETURN_MOVE_LEN];
    old[27] = 1;
    let mut m = serde_json::json!({ OLD_MODE_ROW: [0, 1], OLD_RETURN_MOVE_ROW: old });
    migrate_menu(m.as_object_mut().unwrap());
    assert_eq!(m[DRILL_ROW], serde_json::json!([1, 0, 0]));
    // Pivot Grab became Grab, the 22nd entry once Zelda's four went (TAIGA-1-US-41), the 19th once the Sweet Spot and Meteor
    // entries went (TAIGA-1-US-45).
    assert_eq!(m[RETURN_MOVE_ROW].as_array().unwrap()[RETURN_MOVE_GRAB - 7], serde_json::json!(1));
}
