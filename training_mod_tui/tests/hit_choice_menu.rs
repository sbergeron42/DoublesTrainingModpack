use training_mod_tui::*;

#[test]
fn sparse_cross_iterates_all_cells_and_navigates_without_corners() {
    let mut t = StatefulTable::new(8, 4);
    for (r, c, n) in [(0, 1, 1u8), (1, 0, 2), (1, 1, 3), (1, 2, 4), (2, 1, 5)] {
        t.items[r][c] = Some(n);
    }
    assert_eq!(t.iter().copied().collect::<Vec<_>>(), vec![1, 2, 3, 4, 5]);
    t.select(1, 1);
    t.next_col_checked();
    assert_eq!(t.get_selected(), Some(&mut 4));
    t.prev_col_checked();
    assert_eq!(t.get_selected(), Some(&mut 3));
    t.prev_row_checked();
    assert_eq!(t.get_selected(), Some(&mut 1));
    t.next_row_checked();
    assert_eq!(t.get_selected(), Some(&mut 3));
    t.next_row_checked();
    assert_eq!(t.get_selected(), Some(&mut 5));
    t.next_row_checked();
    assert_eq!(t.get_selected(), Some(&mut 1));
    // Sparse/empty tables no longer recurse indefinitely.
    let mut empty: StatefulTable<u8> = StatefulTable::new(8, 4);
    empty.next_row_checked();
    empty.prev_row_checked();
    empty.next_col_checked();
    empty.prev_col_checked();
}

#[test]
fn runtime_tabs_never_enter_settings_and_disabled_buttons_do_not_open() {
    let mut app = App::new();
    app.editing_profile_idx = None;
    app.tabs.push(runtime_placeholder_tab(
        "partner_hits_aerials",
        "Partner Aerials",
    ));
    app.tabs.state.select(Some(0));
    assert_eq!(app.current_settings_to_json(), "{}");
    app.on_a();
    assert_eq!(app.page, AppPage::SUBMENU);
    app.update_all_from_json("{\"hit_no_partner\":[1]}");
    assert_eq!(app.current_settings_to_json(), "{}");

    let mut ordinary = runtime_placeholder_tab("ordinary", "Existing tab");
    let submenu = ordinary.submenus.get_mut(0, 0).unwrap();
    submenu.id = "legacy_setting";
    submenu.toggles = StatefulTable::with_items(
        8,
        4,
        vec![Toggle {
            title: "On",
            value: 1,
            max: 1,
        }],
    );
    app.tabs.push(ordinary);
    assert_eq!(app.current_settings_to_json(), "{\"legacy_setting\":[1]}");
    app.update_all_from_json("{\"legacy_setting\":[0]}");
    assert_eq!(app.current_settings_to_json(), "{\"legacy_setting\":[0]}");
}

#[test]
fn runtime_multiselect_reset_and_json_isolation() {
    let mut app = App::new();
    app.editing_profile_idx = None;
    let mut tab = runtime_placeholder_tab("partner_hits_aerials", "Partner Aerials");
    let s = tab.submenus.get_mut(0, 0).unwrap();
    s.toggles = StatefulTable::with_items(
        8,
        4,
        vec![
            Toggle {
                title: "",
                value: 0,
                max: 1,
            },
            Toggle {
                title: "",
                value: 0,
                max: 1,
            },
        ],
    );
    app.runtime_submenus.insert(
        s.id,
        RuntimeSubMenu {
            labels: vec!["Knee 22% sends forward".into(), "Late 3%".into()],
            names: vec!["Knee".into(), "Late".into()],
            ..Default::default()
        },
    );
    app.tabs.push(tab);
    app.tabs.state.select(Some(0));
    assert!(app.jump_runtime_move(0, 0));
    assert!(app.jump_runtime_move(2, 2)); // Empty cells never become selected.
    assert_eq!(app.selected_tab().submenus.state.selected_row(), Some(0));
    app.on_a();
    assert_eq!(app.page, AppPage::TOGGLE);
    assert!(!app.jump_runtime_move(0, 0));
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
    app.update_all_from_json("{\"hit_no_partner\":[0,0]}");
    assert_eq!(
        app.selected_submenu()
            .toggles
            .iter()
            .map(|t| t.value)
            .collect::<Vec<_>>(),
        [1, 1]
    );
    app.load_defaults_for_current_submenu();
    assert_eq!(
        app.selected_submenu()
            .toggles
            .iter()
            .map(|t| t.value)
            .collect::<Vec<_>>(),
        [0, 0]
    );
    assert_eq!(app.current_settings_to_json(), "{}");
}
