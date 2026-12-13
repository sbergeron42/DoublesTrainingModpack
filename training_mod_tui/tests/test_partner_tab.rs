//! TAIGA-1-US-50 (the Partner menu audit, story #55): the Partner tab's buttons show their values and grey out where they do
//! nothing, the Reaction presets, Jab without Strings, the first opening on the Partner tab, and the saved rows it replaced.
use training_mod_tui::*;

fn row(id: &'static str, titles: &[&'static str], on: &[usize], multiple: bool) -> SubMenu<'static> {
    SubMenu {
        hidden_tail: 0,
        id,
        title: match id {
            PARTNER_ROW => "Partner",
            DRILL_ROW => "Drill",
            RETURN_MOVES_GROUP => "Return Moves",
            REACTION_GROUP => "Reaction",
            GRAB_THROW_GROUP => "Grab & Throw",
            REPS_GROUP => "Reps",
            THROW_ROW => "Throw Direction",
            "partner_pummels" => "Pummels",
            PRESET_ROW => "Preset",
            STIMULUS_ROW => "Reacts To",
            FRAMES_ROW => "After",
            STRINGS_ROW => "Strings",
            "partner_takeover" => "Style",
            _ => id,
        },
        help_text: "",
        submenu_type: if multiple { SubMenuType::ToggleMultiple } else { SubMenuType::ToggleSingle },
        toggles: StatefulTable::with_items(
            8,
            4,
            titles.iter().enumerate().map(|(i, title)| Toggle { title, value: u8::from(on.contains(&i)), max: 1 }).collect(),
        ),
        slider: None,
    }
}

fn group(app: &mut App<'static>, id: &'static str, title: &'static str, rows: Vec<SubMenu<'static>>) {
    app.groups.insert(id, Tab { id, title, submenus: StatefulTable::with_items(8, 4, rows) });
}

const HIT_MOVES: [&str; 5] = ["None", "Auto", "Forward Air", "Up Air", "Grab"];

/// The Partner tab as playtest builds it since TAIGA-1-US-50 (defaults: Auto, Return, Hit 1 Forward Air, Human, Forward throw).
fn app() -> App<'static> {
    let mut app = App::new();
    app.tabs.push(Tab {
        id: "misc",
        title: "Misc",
        submenus: StatefulTable::with_items(8, 4, vec![row("misc_row", &["A", "B"], &[0], false)]),
    });
    app.tabs.push(Tab {
        id: "partner",
        title: "Partner",
        submenus: StatefulTable::with_items(
            8,
            4,
            vec![
                row(PARTNER_ROW, &["Off", "Auto", "P2", "P3", "P4"], &[1], false),
                row(DRILL_ROW, &["Return", "Feed, then Return", "Feed Only"], &[0], false),
                row(RETURN_MOVES_GROUP, &[], &[], false),
                row(REACTION_GROUP, &[], &[], false),
                row(GRAB_THROW_GROUP, &[], &[], false),
                row(REPS_GROUP, &[], &[], false),
            ],
        ),
    });
    app.tabs.state.select(Some(0));
    let mut hits = vec![row(RETURN_STEP_ROWS[0], &["Auto", "Forward Air", "Up Air", "Jab", "Grab"], &[1], false)];
    for id in &RETURN_STEP_ROWS[1..] {
        hits.push(row(id, &HIT_MOVES, &[0], false));
    }
    group(&mut app, RETURN_MOVES_GROUP, "Return Moves", hits);
    group(&mut app, REACTION_GROUP, "Reaction", vec![
        row(PRESET_ROW, &["Custom", "Instant", "Human", "Slow"], &[2], false),
        row(STIMULUS_ROW, &["Move Start", "First Hitbox", "Contact"], &[0], true),
        row(FRAMES_ROW, &["0", "15", "25"], &[1], true),
    ]);
    group(&mut app, GRAB_THROW_GROUP, "Grab & Throw", vec![
        row(THROW_ROW, &["Forward", "Back", "Up", "Down", "Smart"], &[0], true),
        row("partner_pummels", &["0", "1"], &[0], true),
        row("partner_target_escape", &["Never", "Use Profile"], &[0], false),
        row(LINE_UP_ROW, &["As Saved", "Throw Toward You"], &[0], false),
    ]);
    group(&mut app, REPS_GROUP, "Reps", vec![
        row("partner_takeover", &["Save State", "Live"], &[0], false),
        row("partner_auto_reset", &["On", "Off"], &[0], false),
        row(START_POSITION_ROW, &["As Saved", "Random"], &[0], false),
        row(STRINGS_ROW, &["Off", "On"], &[0], false),
    ]);
    app
}

/// Choose `title` (alone) in a setting, wherever it is.
fn set(app: &mut App<'static>, id: &str, title: &str) {
    for tab in app.tabs.iter_mut().chain(app.groups.values_mut()) {
        for s in tab.submenus.iter_mut().flatten().filter(|s| s.id == id) {
            for t in s.toggles.iter_mut().flatten() {
                t.value = u8::from(t.title == title);
            }
        }
    }
}

fn text(app: &App, id: &str) -> (String, bool) {
    let s = app.setting(id).cloned().or_else(|| {
        app.tabs.iter().flat_map(|t| t.submenus.iter()).find(|s| s.id == id).cloned()
    });
    app.button_text(&s.unwrap()).unwrap()
}

fn chosen(app: &App<'static>, id: &str) -> Vec<&'static str> {
    app.setting(id).unwrap().toggles.iter().filter(|t| t.value != 0).map(|t| t.title).collect()
}

#[test]
fn buttons_show_their_values() {
    let mut app = app();
    assert_eq!(text(&app, PARTNER_ROW), ("Partner: Auto".to_string(), false));
    assert_eq!(text(&app, DRILL_ROW), ("Drill: Return".to_string(), false));
    assert_eq!(text(&app, RETURN_MOVES_GROUP).0, "Return Moves: Forward Air");
    assert_eq!(text(&app, REACTION_GROUP).0, "Reaction: Human");
    assert_eq!(text(&app, GRAB_THROW_GROUP).0, "Grab & Throw: Forward");
    assert_eq!(text(&app, REPS_GROUP).0, "Reps: Save State");
    assert_eq!(text(&app, "partner_takeover").0, "Style: Save State");
    // A second and third hit: the first and how many more.
    set(&mut app, RETURN_STEP_ROWS[1], "Up Air");
    set(&mut app, RETURN_STEP_ROWS[2], "Grab");
    assert_eq!(text(&app, RETURN_MOVES_GROUP).0, "Return Moves: Forward Air +2");
    // Reaction set by hand: frames and stimulus; several of either: Mixed.
    set(&mut app, PRESET_ROW, "Custom");
    set(&mut app, FRAMES_ROW, "25");
    assert_eq!(text(&app, REACTION_GROUP).0, "Reaction: 25f, Move Start");
    app.groups.get_mut(REACTION_GROUP).unwrap().submenus.iter_mut().flatten().find(|s| s.id == STIMULUS_ROW).unwrap()
        .toggles.get_mut(0, 2).unwrap().value = 1;
    assert_eq!(text(&app, REACTION_GROUP).0, "Reaction: Mixed");
    assert_eq!(text(&app, STIMULUS_ROW).0, "Reacts To: 2 picks");
    // Throws.
    set(&mut app, THROW_ROW, "Up");
    assert_eq!(text(&app, GRAB_THROW_GROUP).0, "Grab & Throw: Up");
    // Nothing ticked throws Forward, and says so.
    set(&mut app, THROW_ROW, "none of them");
    assert_eq!(text(&app, THROW_ROW).0, "Throw Direction: Forward");
    assert_eq!(text(&app, GRAB_THROW_GROUP).0, "Grab & Throw: Forward");
    // Other tabs' buttons are left as they were.
    let misc = app.tabs.iter().find(|t| t.id == "misc").unwrap().submenus.get(0, 0).unwrap().clone();
    assert!(app.button_text(&misc).is_none());
}

#[test]
fn rows_that_do_nothing_are_greyed() {
    let mut app = app();
    // Drill Return, no Grab hit: the feed's rows and Throw Direction do nothing, nor does the Grab & Throw button.
    for id in [GRAB_THROW_GROUP, THROW_ROW, "partner_pummels", "partner_target_escape", LINE_UP_ROW] {
        assert!(text(&app, id).1, "{id} greyed with Drill = Return");
    }
    for id in [RETURN_MOVES_GROUP, REACTION_GROUP, REPS_GROUP, PRESET_ROW, STRINGS_ROW] {
        assert!(!text(&app, id).1, "{id} live with Drill = Return");
    }
    // A Grab return (TAIGA-1-US-46: it throws by Throw Direction): Throw Direction and its button come back; the feed's stay.
    set(&mut app, RETURN_STEP_ROWS[1], "Grab");
    assert!(!text(&app, GRAB_THROW_GROUP).1 && !text(&app, THROW_ROW).1);
    assert!(text(&app, "partner_pummels").1);
    // A Grab after a None doesn't play.
    set(&mut app, RETURN_STEP_ROWS[1], "None");
    set(&mut app, RETURN_STEP_ROWS[2], "Grab");
    assert!(text(&app, THROW_ROW).1);
    // Feed Only: the feed's rows live, the returns' greyed.
    set(&mut app, DRILL_ROW, "Feed Only");
    for id in [GRAB_THROW_GROUP, THROW_ROW, "partner_pummels", LINE_UP_ROW] {
        assert!(!text(&app, id).1, "{id} live with Feed Only");
    }
    for id in [RETURN_MOVES_GROUP, REACTION_GROUP, PRESET_ROW, FRAMES_ROW, STRINGS_ROW] {
        assert!(text(&app, id).1, "{id} greyed with Feed Only");
    }
    // Partner Off: everything but Partner.
    set(&mut app, PARTNER_ROW, "Off");
    assert!(!text(&app, PARTNER_ROW).1);
    for id in [DRILL_ROW, RETURN_MOVES_GROUP, REACTION_GROUP, GRAB_THROW_GROUP, REPS_GROUP] {
        assert!(text(&app, id).1, "{id} greyed with Partner Off");
    }
}

#[test]
fn a_preset_sets_both_rows_and_a_hand_change_picks_custom() {
    let mut app = app();
    app.open();
    app.on_right(); // Drill
    app.on_right(); // Return Moves
    app.on_right(); // Reaction
    assert_eq!(app.selected_submenu().id, REACTION_GROUP);
    app.on_a();
    assert_eq!(app.selected_submenu().id, PRESET_ROW);
    app.on_a(); // its page
    app.on_right(); // the page opens on its first choice (Custom): Instant
    app.on_a();
    assert_eq!(chosen(&app, PRESET_ROW), ["Instant"]);
    assert_eq!((chosen(&app, STIMULUS_ROW), chosen(&app, FRAMES_ROW)), (vec!["Contact"], vec!["0"]));
    app.on_b();
    app.on_right();
    app.on_right(); // After
    assert_eq!(app.selected_submenu().id, FRAMES_ROW);
    app.on_a();
    app.on_right(); // 15
    app.on_a();
    assert_eq!(chosen(&app, PRESET_ROW), ["Custom"]);
    assert_eq!(chosen(&app, FRAMES_ROW), ["0", "15"]);
}

#[test]
fn jab_needs_strings_and_slots_say_who_is_there() {
    let mut app = app();
    assert!(app.toggle_unused(RETURN_STEP_ROWS[0], "Jab"));
    assert!(!app.toggle_unused(RETURN_STEP_ROWS[0], "Forward Air"));
    set(&mut app, STRINGS_ROW, "On");
    assert!(!app.toggle_unused(RETURN_STEP_ROWS[0], "Jab"));
    // The plugin fills in who is in P2 to P4.
    assert_eq!(app.toggle_label(PARTNER_ROW, "P3"), None);
    app.partner_slots = [("opponent".to_string(), false), ("your team".to_string(), true), ("empty".to_string(), false)];
    app.partner_auto = Some("P3".to_string());
    assert_eq!(app.toggle_label(PARTNER_ROW, "P3").as_deref(), Some("P3 \u{b7} your team"));
    assert_eq!(app.toggle_label(PARTNER_ROW, "Auto").as_deref(), Some("Auto: P3"));
    assert!(app.toggle_unused(PARTNER_ROW, "P2") && !app.toggle_unused(PARTNER_ROW, "P3") && app.toggle_unused(PARTNER_ROW, "P4"));
    assert!(!app.toggle_unused(PARTNER_ROW, "Off") && !app.toggle_unused(PARTNER_ROW, "Auto"));
}

#[test]
fn the_first_opening_is_on_the_partner_tab() {
    let mut app = app();
    assert!(app.editing_profile_idx.is_some(), "a new App starts on the profile tabs (Mash Settings)");
    app.open();
    assert_eq!(app.editing_profile_idx, None);
    assert_eq!(app.selected_tab().id, "partner");
    // Later openings: wherever it was left.
    app.tabs.state.select(Some(0));
    app.open();
    assert_eq!(app.selected_tab().id, "misc");
    // With Partner Off, the first opening is as before.
    let mut app = self::app();
    set(&mut app, PARTNER_ROW, "Off");
    app.open();
    assert!(app.editing_profile_idx.is_some());
}

#[test]
fn old_partner_rows_convert() {
    let conv = |m: serde_json::Value| {
        let mut m = m;
        migrate_menu(m.as_object_mut().unwrap());
        m
    };
    // Partner P3 (Off, P2, P3, P4): P3 in Off, Auto, P2, P3, P4.
    let m = conv(serde_json::json!({ "partner": [0, 0, 1, 0] }));
    assert_eq!(m[PARTNER_ROW], serde_json::json!([0, 0, 0, 1, 0]));
    assert!(m.get("partner").is_none());
    // With neither Grab on Reset nor Return saved, theirs were the defaults (Grab on, Return off): Feed Only (Switch 1's file).
    assert_eq!(m[DRILL_ROW], serde_json::json!([0, 0, 1]));
    // Grab on Reset and Return ([on, off]) to the Drill; a missing one takes its default (Grab on, Return off).
    for (grab, ret, drill) in [
        (Some([1, 0]), Some([1, 0]), [0, 1, 0]),
        (Some([1, 0]), Some([0, 1]), [0, 0, 1]),
        (Some([0, 1]), Some([1, 0]), [1, 0, 0]),
        (None, Some([1, 0]), [0, 1, 0]),
        (Some([0, 1]), None, [1, 0, 0]),
    ] {
        let mut m = serde_json::json!({ "partner": [0, 1, 0, 0] });
        if let Some(g) = grab {
            m[GRAB_ON_RESET_ROW] = serde_json::json!(g);
        }
        if let Some(r) = ret {
            m[RETURN_ROW] = serde_json::json!(r);
        }
        let m = conv(m);
        assert_eq!(m[DRILL_ROW], serde_json::json!(drill), "grab {grab:?} return {ret:?}");
        assert!(m.get(GRAB_ON_RESET_ROW).is_none() && m.get(RETURN_ROW).is_none());
        // The partner (grab off and return off aside) keeps its slot.
        if drill != [1, 0, 0] || ret.is_some() {
            assert_eq!(m[PARTNER_ROW], serde_json::json!([0, 0, 1, 0, 0]));
        }
    }
    // Both off: the partner did nothing, so Partner Off.
    let m = conv(serde_json::json!({ "partner": [0, 1, 0, 0], GRAB_ON_RESET_ROW: [0, 1], RETURN_ROW: [0, 1] }));
    assert_eq!((m[PARTNER_ROW].clone(), m[DRILL_ROW].clone()), (serde_json::json!([1, 0, 0, 0, 0]), serde_json::json!([1, 0, 0])));
    // Positioning: Saved, Throw Side, Free Random to Line Up and Start Position.
    for (old, line_up, start) in [([1, 0, 0], [1, 0], [1, 0]), ([0, 1, 0], [0, 1], [1, 0]), ([0, 0, 1], [1, 0], [0, 1])] {
        let m = conv(serde_json::json!({ OLD_POSITIONING_ROW: old }));
        assert_eq!((m[LINE_UP_ROW].clone(), m[START_POSITION_ROW].clone()), (serde_json::json!(line_up), serde_json::json!(start)));
        assert!(m.get(OLD_POSITIONING_ROW).is_none());
    }
    // Rows saved already under the new keys win; a file converted already is left alone.
    let m = conv(serde_json::json!({ "partner": [0, 1, 0, 0], PARTNER_ROW: [0, 1, 0, 0, 0], DRILL_ROW: [0, 0, 1], RETURN_ROW: [1, 0] }));
    assert_eq!((m[PARTNER_ROW].clone(), m[DRILL_ROW].clone()), (serde_json::json!([0, 1, 0, 0, 0]), serde_json::json!([0, 0, 1])));
    let done = serde_json::json!({ PARTNER_ROW: [0, 1, 0, 0, 0], DRILL_ROW: [1, 0, 0], LINE_UP_ROW: [1, 0], START_POSITION_ROW: [1, 0] });
    assert_eq!(conv(done.clone()), done);
    // An old row of another length is dropped (it loads as its default); the file is still from before the Drill: Feed Only.
    let m = conv(serde_json::json!({ "partner": [0, 1, 0], OLD_POSITIONING_ROW: [1, 0] }));
    assert_eq!(m, serde_json::json!({ DRILL_ROW: [0, 0, 1] }));
}

/// A file from before the presets gets the one its Reacts To and After match, else Custom (Switch 1: After 0 read "Human").
#[test]
fn the_reaction_preset_comes_from_the_saved_rows() {
    let frames = |n: usize| (0..31).map(|i| u8::from(i == n)).collect::<Vec<u8>>();
    for (stim, after, preset) in [
        ([1, 0, 0], frames(15), [0, 0, 1, 0]),
        ([0, 0, 1], frames(0), [0, 1, 0, 0]),
        ([1, 0, 0], frames(25), [0, 0, 0, 1]),
        ([1, 0, 0], frames(0), [1, 0, 0, 0]),
        ([1, 1, 0], frames(15), [1, 0, 0, 0]),
    ] {
        let mut m = serde_json::json!({ STIMULUS_ROW: stim, FRAMES_ROW: after });
        migrate_menu(m.as_object_mut().unwrap());
        assert_eq!(m[PRESET_ROW], serde_json::json!(preset), "{stim:?}");
        assert_eq!(m[STIMULUS_ROW], serde_json::json!(stim));
    }
    // A preset saved already is kept.
    let mut m = serde_json::json!({ STIMULUS_ROW: [1, 0, 0], FRAMES_ROW: frames(0), PRESET_ROW: [0, 0, 0, 1] });
    migrate_menu(m.as_object_mut().unwrap());
    assert_eq!(m[PRESET_ROW], serde_json::json!([0, 0, 0, 1]));
}
