use training_mod_tui::*;

fn submenu(id: &'static str, titles: &[&'static str]) -> SubMenu<'static> {
    SubMenu {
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
        "partner_return_move_set",
        &["Auto", "Forward Air", "Fair Sweet Spot", "Din's Fire"],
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
    app.on_right();
    app.on_x(); // alias sees the same choices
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
    app.on_x(); // special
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
        ("Fair Sweet Spot", "hit_fair"),
        ("Back Air", "hit_bair"),
        ("Bair Sweet Spot", "hit_bair"),
        ("Neutral Air", "hit_nair"),
        ("Up Air", "hit_uair"),
        ("Down Air", "hit_dair"),
        ("Dair Meteor", "hit_dair"),
        ("Jab", "hit_jab"),
        ("Dash Attack", "hit_dash_attack"),
        ("Forward Tilt", "hit_ftilt"),
        ("Up Tilt", "hit_utilt"),
        ("Down Tilt", "hit_dtilt"),
        ("Forward Smash", "hit_fsmash"),
        ("Up Smash", "hit_usmash"),
        ("Down Smash", "hit_dsmash"),
    ] {
        assert_eq!(return_hit_id(title), Some(id));
    }
    for title in [
        "Auto",
        "Din's Fire",
        "Phantom Slash",
        "Farore's Wind",
        "Nayru's Love",
    ] {
        assert_eq!(return_hit_id(title), None);
    }
}
