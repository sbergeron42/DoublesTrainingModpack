use std::collections::HashMap;
use std::fs;
use std::sync::atomic::{AtomicI32, Ordering};

use skyline::nn::hid::GetNpadStyleSet;

use crate::common::button_config;
use crate::common::{ButtonConfig, DEFAULTS_MENU, MENU};
use crate::input::{ButtonBitfield, ControllerStyle, MappedInputs, SomeControllerStruct};
use crate::logging::*;
use crate::training::frame_counter;

use training_mod_consts::{
    create_app, profile_from_menu, CpuProfile, InputControl, MenuJsonStruct,
    DEFAULT_PROFILES, MAX_PROFILES, MENU_OPTIONS_PATH, PROFILES,
};
use training_mod_sync::*;
use training_mod_tui::AppPage;

use DirectionButton::*;

pub const MENU_CLOSE_WAIT_FRAMES: u32 = 15;
pub static QUICK_MENU_ACTIVE: RwLock<bool> = RwLock::new(false);
/// The player (input-mapping player_idx, which is the entry id) who opened the mod menu. Only their inputs drive it
/// until it closes; the others keep playing. Kept after closing for the close-wait input blanking.
pub static MENU_OWNER: AtomicI32 = AtomicI32::new(0);

/// A player who may open and drive the mod menu: P1 always, and in Team Training any human P2-P4.
pub fn is_menu_player(player_idx: i32) -> bool {
    player_idx == 0
        || ((1..4).contains(&player_idx)
            && crate::training::doubles::is_team_mode()
            && crate::training::doubles::is_human_entry(player_idx))
}

pub fn menu_owner() -> i32 {
    MENU_OWNER.load(Ordering::Relaxed)
}

pub unsafe fn menu_condition() -> bool {
    button_config::combo_passes(button_config::ButtonCombo::OpenMenu)
}

/// Staged deserialization from file to avoid stack overflow.
/// Parses via serde_json::Value (heap-allocated) so only one struct is
/// deserialized at a time, limiting peak stack usage.
/// Marked #[inline(never)] so its stack frame is freed before create_app() runs.
#[inline(never)]
fn deserialize_menu_file() -> bool {
    info!("Checking for previous menu in {MENU_OPTIONS_PATH}...");
    if fs::metadata(MENU_OPTIONS_PATH).is_err() {
        info!("No previous menu file found.");
        return false;
    }

    let json_str = match fs::read_to_string(MENU_OPTIONS_PATH) {
        Ok(s) => s,
        Err(_) => {
            warn!("Could not read {MENU_OPTIONS_PATH}");
            return false;
        }
    };

    let mut v: serde_json::Value = match serde_json::from_str(&json_str) {
        Ok(v) => v,
        Err(_) => {
            warn!("Previous menu found but is invalid. Deleting...");
            let _ = fs::remove_file(MENU_OPTIONS_PATH);
            return false;
        }
    };
    // The old Sweet Spot and Meteor entries the menu's rows had chosen (TAIGA-1-US-45), to choose on the aerials' pages.
    let mut carried = Vec::new();
    for part in ["menu", "defaults_menu"] {
        if let Some(m) = v.get_mut(part).and_then(|m| m.as_object_mut()) {
            // The Return Move row from before TAIGA-1-US-9 (Dash Grab and Pivot Grab) and the Mode row from before TAIGA-1-US-11
            // (Throw Feeder / Return) load as their new rows.
            let picks = training_mod_tui::migrate_menu(m);
            if part == "menu" {
                carried = picks;
            }
        }
    }

    // Deserialize menu parts separately to limit stack depth
    let menu: training_mod_consts::TrainingModpackMenu =
        match serde_json::from_value(v.get("menu").cloned().unwrap_or_default()) {
            Ok(m) => m,
            Err(_) => {
                warn!("Could not parse menu field. Deleting config...");
                let _ = fs::remove_file(MENU_OPTIONS_PATH);
                return false;
            }
        };
    let defaults_menu: training_mod_consts::TrainingModpackMenu =
        serde_json::from_value(v.get("defaults_menu").cloned().unwrap_or_default())
            .unwrap_or(menu);

    assign(&MENU, menu);
    crate::training::partner::hit_choice::carry_old_picks(&carried);
    assign(&DEFAULTS_MENU, defaults_menu);

    // Deserialize profiles one at a time to minimize stack usage
    let mut profiles = [CpuProfile::default(); MAX_PROFILES];
    let mut has_profiles = false;
    if let Some(arr) = v.get("profiles").and_then(|v| v.as_array()) {
        for (i, val) in arr.iter().enumerate().take(MAX_PROFILES) {
            if let Ok(p) = serde_json::from_value::<CpuProfile>(val.clone()) {
                profiles[i] = p;
                has_profiles = true;
            }
        }
    }

    let mut default_profiles = [CpuProfile::default(); MAX_PROFILES];
    if let Some(arr) = v.get("default_profiles").and_then(|v| v.as_array()) {
        for (i, val) in arr.iter().enumerate().take(MAX_PROFILES) {
            if let Ok(p) = serde_json::from_value::<CpuProfile>(val.clone()) {
                default_profiles[i] = p;
            }
        }
    }

    if !has_profiles {
        // Migration: old format didn't have profiles.
        // Copy per-CPU fields from MENU into profile 0 so nothing is lost.
        info!("Migrating old menu format: copying per-CPU settings to Profile 0...");
        let migrated = profile_from_menu();
        profiles[0] = migrated;
        default_profiles[0] = migrated;
    }

    assign(&PROFILES, profiles);
    assign(&DEFAULT_PROFILES, default_profiles);
    info!("Previous menu found. Loading...");
    true
}

pub fn load_from_file() {
    // Phase 1: deserialize from file (stack freed after this returns)
    deserialize_menu_file();

    // Phase 2: initialize app (triggers create_app() via lazy init)
    info!("Setting initial menu selections...");
    let mut app = lock_write(&QUICK_MENU_APP);
    // Load root tab settings from MENU
    app.serialized_default_settings =
        serde_json::to_string(&read(&DEFAULTS_MENU)).expect("Could not serialize DEFAULTS_MENU");
    app.update_all_from_json(
        &serde_json::to_string(&read(&MENU)).expect("Could not serialize MENU"),
    );
    // Load profile default settings for reset functionality
    let default_profile = read(&DEFAULT_PROFILES)[0];
    app.serialized_default_profile_settings =
        serde_json::to_string(&default_profile).expect("Could not serialize default profile");
    // Load cpu_profile_assign from MENU
    app.cpu_profile_assign = read_with(&MENU, |m| m.cpu_profile_assign);
}

pub fn set_menu_from_json(message: &str) {
    let response = serde_json::from_str::<MenuJsonStruct>(message);
    info!("Received menu message ({} bytes)", message.len());
    if let Ok(message_json) = response {
        assign(&MENU, message_json.menu);
        assign(&DEFAULTS_MENU, message_json.defaults_menu);
        assign(&PROFILES, message_json.profiles);
        assign(&DEFAULT_PROFILES, message_json.default_profiles);
        // On the io worker (TAIGA-1-US-25): no thread created per close (Smash aborts at about the 60th of a boot), and the
        // serializing and the SD card write stay off the game's main thread.
        crate::common::io_worker::run(move || {
            fs::write(
                MENU_OPTIONS_PATH,
                serde_json::to_string_pretty(&message_json)
                    .expect("Could not serialize menu settings"),
            )
            .expect("Failed to write menu settings file");
        });
    } else {
        skyline::error::show_error(
            0x70,
            "Could not parse the menu response!\nPlease send a screenshot of the details page to the developers.\n\0",
            &format!("{message:#?}\0"),
        );
    };
}

/// The Arena CPU picks (arena_cpu1_* / arena_cpu2_*) of `from` into `to`. Since TAIGA-1-US-197 they aren't rows of the
/// TUI, so the menu the TUI serializes has them at their defaults; the saved picks come from MENU (the select writes
/// them there, `arena::set_cpu_pick`).
fn keep_arena_picks(to: &mut training_mod_consts::TrainingModpackMenu, from: &training_mod_consts::TrainingModpackMenu) {
    to.arena_cpu1_fighter_a = from.arena_cpu1_fighter_a;
    to.arena_cpu1_fighter_b = from.arena_cpu1_fighter_b;
    to.arena_cpu1_fighter_c = from.arena_cpu1_fighter_c;
    to.arena_cpu1_fighter_d = from.arena_cpu1_fighter_d;
    to.arena_cpu1_costume = from.arena_cpu1_costume;
    to.arena_cpu2_fighter_a = from.arena_cpu2_fighter_a;
    to.arena_cpu2_fighter_b = from.arena_cpu2_fighter_b;
    to.arena_cpu2_fighter_c = from.arena_cpu2_fighter_c;
    to.arena_cpu2_fighter_d = from.arena_cpu2_fighter_d;
    to.arena_cpu2_costume = from.arena_cpu2_costume;
}

/// Build the full MenuJsonStruct from current app state and PROFILES
fn build_menu_json(app: &training_mod_tui::App<'static>) -> String {
    let menu_json_str = app.current_settings_to_json();
    let mut menu: training_mod_consts::TrainingModpackMenu =
        serde_json::from_str(&menu_json_str).expect("Could not parse root tab settings");
    menu.cpu_profile_assign = app.cpu_profile_assign;
    // Grab's facing is set on Grab's own page, not a row of the tabs (`hit_choice::grab_facing`).
    menu.partner_grab_facing = crate::training::partner::hit_choice::grab_facing();
    // The Arena CPU picks are set on the Arena character select, not rows of the tabs (TAIGA-1-US-197).
    keep_arena_picks(&mut menu, &read(&MENU));

    let defaults_json_str = &app.serialized_default_settings;
    let mut defaults_menu: training_mod_consts::TrainingModpackMenu =
        serde_json::from_str(defaults_json_str).expect("Could not parse default settings");
    defaults_menu.partner_grab_facing = read_with(&DEFAULTS_MENU, |m| m.partner_grab_facing);
    keep_arena_picks(&mut defaults_menu, &read(&DEFAULTS_MENU));

    let profiles = read(&PROFILES);
    let default_profiles = read(&DEFAULT_PROFILES);

    let full = MenuJsonStruct {
        menu,
        defaults_menu,
        profiles,
        default_profiles,
    };
    serde_json::to_string(&full).expect("Could not serialize full menu JSON")
}

fn close_menu(app: &training_mod_tui::App<'static>) {
    // TAIGA-1-US-25: each step of a close timed, written by the io worker.
    use crate::common::io_worker::us;
    let t0 = std::time::Instant::now();
    crate::training::partner::hit_choice::save();
    let hit_save = us(t0);
    frame_counter::start_counting(*MENU_CLOSE_FRAME_COUNTER);
    assign(&QUICK_MENU_ACTIVE, false);
    let t = std::time::Instant::now();
    let menu_json = build_menu_json(app);
    let json = us(t);
    let json_len = menu_json.len();
    let t = std::time::Instant::now();
    set_menu_from_json(&menu_json);
    let set = us(t);

    crate::common::io_worker::log_line(format!(
        "CLOSE frame={} total_us={} hit_save_us={} json_us={} set_menu_us={} json_bytes={}",
        crate::training::frame_counter::ingame_frames(), us(t0), hit_save, json, set, json_len
    ));
}

/// Arena practice's shared TUI (TAIGA-1-US-174): both consoles start the session from the same menu, Build 5's defaults
/// with each CPU's profile choice fixed (`assign`), its navigation fresh. The settings then arrive over arena_wire.
pub fn arena_reset_app(assign: [u8; training_mod_tui::MAX_CPU_SLOTS]) {
    let mut app = lock_write(&QUICK_MENU_APP);
    *app = arena_default_app(assign);
}

/// The TUI an Arena session starts from (Build 5's defaults), as a value: `arena_reset_app` puts it in QUICK_MENU_APP,
/// and the start rows (TAIGA-1-US-198) are computed against a private one.
pub fn arena_default_app(assign: [u8; training_mod_tui::MAX_CPU_SLOTS]) -> training_mod_tui::App<'static> {
    let mut app = unsafe { create_app() };
    let defaults = serde_json::to_string(&training_mod_consts::BASE_MENU).expect("Could not serialize BASE_MENU");
    app.update_all_from_json(&defaults);
    app.serialized_default_settings = defaults;
    app.serialized_default_profile_settings =
        serde_json::to_string(&CpuProfile::default()).expect("Could not serialize the default profile");
    app.cpu_profile_assign = assign;
    app.cpu_is_active = [false, true, true];
    app
}

/// Arena practice (TAIGA-1-US-181): take the rows `hidden` names out of the session's TUI, so the menu shows only rows
/// that work online. Each tab keeps its other rows in order (packed into the same table size); a root tab left empty
/// goes (Partner, Input Recording, Buttons, Save States). Run after the session's setting catalogue is built from the
/// full menu, so the wire's Row ids don't change; both consoles filter alike. `arena_restore_app` rebuilds the full menu.
pub fn arena_hide_rows(hidden: fn(&str) -> bool) {
    hide_rows_in(&mut lock_write(&QUICK_MENU_APP), hidden);
}

/// An option Arena practice hides: Playback Slot 1-5 (TAIGA-1-US-223).
pub fn is_playback_option(title: &str) -> bool {
    title.starts_with("Playback Slot")
}

/// `arena_hide_rows` on a given TUI (TAIGA-1-US-198: also the private one the start rows are computed against).
pub fn hide_rows_in(app: &mut training_mod_tui::App<'static>, hidden: fn(&str) -> bool) {
    fn filter<'a>(tab: &mut training_mod_tui::Tab<'a>, hidden: fn(&str) -> bool) {
        let mut kept: Vec<_> = tab.submenus.as_vec().into_iter().filter(|s| !hidden(s.id)).collect();
        // Playback Slot 1-5 (Mash Toggles, Followup Toggles, the overrides, Ledge Options) are offline only: input
        // playback on one console would desync the match (TAIGA-1-US-223). They're the last options, so hiding them
        // moves no other option's index; they serialize as 0.
        let mut cut = 0;
        for s in kept.iter_mut() {
            cut += s.hide_tail(is_playback_option);
        }
        if kept.len() != tab.submenus.len() || cut > 0 {
            let (rows, cols) = (tab.submenus.rows, tab.submenus.cols);
            tab.submenus = training_mod_tui::StatefulTable::with_items(rows, cols, kept);
        }
    }
    let tabs: Vec<_> = app
        .tabs
        .items
        .drain(..)
        .filter_map(|mut tab| {
            filter(&mut tab, hidden);
            (tab.submenus.len() > 0).then_some(tab)
        })
        .collect();
    app.tabs = training_mod_tui::StatefulList::with_items(tabs);
    for tab in app.profile_tabs.items.iter_mut() {
        filter(tab, hidden);
    }
    app.profile_tabs.state.select(Some(0));
}

/// After Arena: the TUI as `load_from_file` leaves it, from this console's MENU, DEFAULTS_MENU and DEFAULT_PROFILES.
pub fn arena_restore_app() {
    let mut app = lock_write(&QUICK_MENU_APP);
    *app = unsafe { create_app() };
    app.serialized_default_settings =
        serde_json::to_string(&read(&DEFAULTS_MENU)).expect("Could not serialize DEFAULTS_MENU");
    app.update_all_from_json(&serde_json::to_string(&read(&MENU)).expect("Could not serialize MENU"));
    app.serialized_default_profile_settings =
        serde_json::to_string(&read(&DEFAULT_PROFILES)[0]).expect("Could not serialize default profile");
    app.cpu_profile_assign = read_with(&MENU, |m| m.cpu_profile_assign);
}

/// Save MENU, PROFILES and the defaults to the settings file, as closing the TUI offline does.
pub fn arena_save() {
    let app = lock_read(&QUICK_MENU_APP);
    let json = build_menu_json(&app);
    drop(app);
    set_menu_from_json(&json);
}

/// Open the mod menu for `owner` (the player whose combo opened it).
pub fn spawn_menu(owner: i32) {
    MENU_OWNER.store(if is_menu_player(owner) { owner } else { 0 }, Ordering::Relaxed);
    assign(&QUICK_MENU_ACTIVE, true);
    let mut app = lock_write(&QUICK_MENU_APP);
    app.cpu_profile_assign = read_with(&MENU, |m| m.cpu_profile_assign);

    // Detect which entries are CPUs vs human/nonexistent
    unsafe {
        let num_entries = crate::common::entry_count();
        for i in 0..training_mod_tui::MAX_CPU_SLOTS {
            let entry_id = i as i32 + 1;
            // Entry exists AND is not human-controlled, and not parked because one CPU was chosen to stay alone
            // (TAIGA-1-US-217): the settings go to the CPU in play.
            app.cpu_is_active[i] = entry_id < num_entries
                && !crate::training::doubles::is_human_entry(entry_id)
                && !crate::training::doubles::solo_parked(entry_id);
        }
    }
    app.open();
    crate::training::partner::hit_choice::refresh(&mut app, true);
    sync_profile_tabs(&mut app);
    assign(&Y_CHORDED, true);

    assign(&MENU_RECEIVED_INPUT, true);
}

/// Make the profile tabs hold the profile of the CPU being edited: save the profile they held, load the new one.
pub(crate) fn sync_profile_tabs(app: &mut training_mod_tui::App<'static>) {
    let want = app.has_active_cpu().then(|| app.edit_profile());
    if app.loaded_profile != want {
        if let Some(old) = app.loaded_profile {
            save_profile_from_tabs(app, old);
        }
        if let Some(new) = want {
            load_profile_into_tabs(app, new);
        }
        app.loaded_profile = want;
    }
}

#[derive(Eq, PartialEq, Hash, Copy, Clone)]
enum DirectionButton {
    LLeft,
    RLeft,
    LDown,
    RDown,
    LRight,
    RRight,
    LUp,
    RUp,
}

pub static QUICK_MENU_APP: LazyLock<RwLock<training_mod_tui::App<'static>>> = LazyLock::new(|| {
    RwLock::new({
        info!("Initialized lazy_static: QUICK_MENU_APP");
        unsafe { create_app() }
    })
});
pub static P1_CONTROLLER_STYLE: LazyLock<RwLock<ControllerStyle>> =
    LazyLock::new(|| RwLock::new(ControllerStyle::default()));
/// The menu owner's controller style: the menu's button glyphs follow the controller driving it.
pub static MENU_CONTROLLER_STYLE: LazyLock<RwLock<ControllerStyle>> =
    LazyLock::new(|| RwLock::new(ControllerStyle::default()));
static DIRECTION_HOLD_FRAMES: LazyLock<RwLock<HashMap<DirectionButton, u32>>> =
    LazyLock::new(|| {
        RwLock::new(HashMap::from([
            (LLeft, 0),
            (RLeft, 0),
            (LDown, 0),
            (RDown, 0),
            (LRight, 0),
            (RRight, 0),
            (LUp, 0),
            (RUp, 0),
        ]))
    });
pub static MENU_RECEIVED_INPUT: RwLock<bool> = RwLock::new(true);
/// Y was held together with a shoulder button (a chord), so its own action is skipped when it is released.
/// Starts true so a Y already held when the menu opens does nothing.
static Y_CHORDED: RwLock<bool> = RwLock::new(true);

pub static MENU_CLOSE_FRAME_COUNTER: LazyLock<usize> =
    LazyLock::new(|| frame_counter::register_counter(frame_counter::FrameCounterType::Real));

/// Load a profile's data into the app's profile tabs
pub(crate) fn load_profile_into_tabs(app: &mut training_mod_tui::App<'static>, profile_idx: usize) {
    let profiles = read(&PROFILES);
    let profile = if profile_idx < MAX_PROFILES {
        profiles[profile_idx]
    } else {
        CpuProfile::default()
    };
    let json = serde_json::to_string(&profile).expect("Could not serialize profile");
    app.update_profile_from_json(&json);
}

/// Save the app's profile tabs data back into PROFILES
pub(crate) fn save_profile_from_tabs(app: &training_mod_tui::App<'static>, profile_idx: usize) {
    if profile_idx >= MAX_PROFILES {
        return;
    }
    let json = app.profile_settings_to_json();
    if let Ok(profile) = serde_json::from_str::<CpuProfile>(&json) {
        let mut profiles = lock_write(&PROFILES);
        profiles[profile_idx] = profile;
    } else {
        warn!("Could not deserialize profile from tabs!");
    }
}

/// The TUI's buttons, as offline (A, B, X, Y, the tab and CPU buttons, the directions): shared with Arena practice
/// (TAIGA-1-US-174), which samples its own edges. `hold` is Left, Right, Up, Down held long enough to repeat.
/// Returns whether any button acted.
pub fn drive_menu(
    app: &mut training_mod_tui::App<'static>,
    style: ControllerStyle,
    button_presses: ButtonBitfield,
    button_current_held: ButtonBitfield,
    just_release: ButtonBitfield,
    hold: [bool; 4],
) -> bool {
    let mut received_input = false;
    button_config::button_mapping(ButtonConfig::A, style, button_presses).then(|| {
        app.on_a();
        received_input = true;
    });
    button_config::button_mapping(ButtonConfig::B, style, button_presses).then(|| {
        received_input = true;
        app.on_b();
    });
    button_config::button_mapping(ButtonConfig::X, style, button_presses).then(|| {
        app.on_x();
        received_input = true;
    });

    // Y clears a weighted option when released, unless it was held for a chord (Y+R reset on a Pro
    // Controller, Y+L/R switch CPU on a GameCube controller).
    let y_held = button_config::button_mapping(ButtonConfig::Y, style, button_current_held);
    if button_config::button_mapping(ButtonConfig::Y, style, button_presses) {
        assign(&Y_CHORDED, false);
    }
    let mut chord = false;
    if style == ControllerStyle::GCController {
        // L/R switch tabs, Y+L/R switch CPU, Z resets
        button_config::button_mapping(ButtonConfig::ZL, style, button_presses).then(|| {
            if y_held {
                chord = true;
                app.switch_cpu(-1);
            } else {
                app.on_zl();
            }
            received_input = true;
        });
        button_config::button_mapping(ButtonConfig::ZR, style, button_presses).then(|| {
            if y_held {
                chord = true;
                app.switch_cpu(1);
            } else {
                app.on_zr();
            }
            received_input = true;
        });
        button_config::button_mapping(ButtonConfig::R, style, button_presses).then(|| {
            app.on_r();
            received_input = true;
        });
    } else {
        // ZL/ZR switch tabs, L/R switch CPU, Y+R resets
        button_config::button_mapping(ButtonConfig::ZL, style, button_presses).then(|| {
            app.on_zl();
            received_input = true;
        });
        button_config::button_mapping(ButtonConfig::ZR, style, button_presses).then(|| {
            app.on_zr();
            received_input = true;
        });
        button_config::button_mapping(ButtonConfig::L, style, button_presses).then(|| {
            chord |= y_held;
            app.on_l();
            received_input = true;
        });
        button_config::button_mapping(ButtonConfig::R, style, button_presses).then(|| {
            if y_held {
                chord = true;
                app.on_r();
            } else {
                app.switch_cpu(1);
            }
            received_input = true;
        });
    }
    if chord {
        assign(&Y_CHORDED, true);
    }
    if button_config::button_mapping(ButtonConfig::Y, style, just_release) {
        if !read(&Y_CHORDED) {
            app.on_y();
            received_input = true;
        }
        assign(&Y_CHORDED, true);
    }

    (button_presses.dpad_left()
        || button_presses.l_left()
        || button_presses.r_left()
        || hold[0])
    .then(|| {
        received_input = true;
        app.on_left();
    });
    (button_presses.dpad_right()
        || button_presses.l_right()
        || button_presses.r_right()
        || hold[1])
    .then(|| {
        received_input = true;
        app.on_right();
    });
    (button_presses.dpad_up()
        || button_presses.l_up()
        || button_presses.r_up()
        || hold[2])
    .then(|| {
        received_input = true;
        app.on_up();
    });
    (button_presses.dpad_down()
        || button_presses.l_down()
        || button_presses.r_down()
        || hold[3])
    .then(|| {
        received_input = true;
        app.on_down();
    });
    received_input
}

pub unsafe fn handle_final_input_mapping(
    player_idx: i32,
    controller_struct: &mut SomeControllerStruct,
    out: *mut MappedInputs,
) {
    if player_idx == 0 {
        assign(&P1_CONTROLLER_STYLE, (*controller_struct.controller).style);
        // The owner left (their entry is no longer a human player): hand the menu, and its close wait, back to P1.
        if !is_menu_player(menu_owner()) {
            MENU_OWNER.store(0, Ordering::Relaxed);
        }
    }
    if player_idx == menu_owner() {
        let controller = &mut *controller_struct.controller;
        assign(&MENU_CONTROLLER_STYLE, controller.style);
        let visual_frame_count = frame_counter::get_frame_count(*MENU_CLOSE_FRAME_COUNTER);
        if visual_frame_count > 0 && visual_frame_count < MENU_CLOSE_WAIT_FRAMES {
            *out = MappedInputs::empty();
            controller.current_buttons = ButtonBitfield::default();
            controller.previous_buttons = ButtonBitfield::default();
            controller.just_down = ButtonBitfield::default();
            controller.just_release = ButtonBitfield::default();
        } else if visual_frame_count >= MENU_CLOSE_WAIT_FRAMES {
            frame_counter::stop_counting(*MENU_CLOSE_FRAME_COUNTER);
            frame_counter::reset_frame_count(*MENU_CLOSE_FRAME_COUNTER);
        }

        if read(&QUICK_MENU_ACTIVE) {
            *out = MappedInputs::empty();

            let mut received_input = false;

            const DIRECTION_HOLD_REPEAT_FRAMES: u32 = 20;
            use DirectionButton::*;
            let mut direction_hold_frames = read_clone(&DIRECTION_HOLD_FRAMES);

            let mut potential_controller_ids = (0..8).collect::<Vec<u32>>();
            potential_controller_ids.push(0x20);
            if potential_controller_ids
                .iter()
                .all(|i| GetNpadStyleSet(i as *const _).flags == 0)
            {
                assign(&QUICK_MENU_ACTIVE, false);
                return;
            }

            let style = controller.style;
            let button_presses = controller.just_down;

            let button_current_held = controller.current_buttons;
            direction_hold_frames
                .iter_mut()
                .for_each(|(direction, frames)| {
                    let still_held = match direction {
                        LLeft => button_current_held.l_left(),
                        RLeft => button_current_held.r_left(),
                        LDown => button_current_held.l_down(),
                        RDown => button_current_held.r_down(),
                        LRight => button_current_held.l_right(),
                        RRight => button_current_held.r_right(),
                        LUp => button_current_held.l_up(),
                        RUp => button_current_held.r_up(),
                    };
                    if still_held {
                        *frames += 1;
                    } else {
                        *frames = 0;
                    }
                });

            let hold_condition = |direction_button| {
                direction_hold_frames[direction_button] > DIRECTION_HOLD_REPEAT_FRAMES
            };
            let hold = [
                [LLeft, RLeft].iter().any(hold_condition),
                [LRight, RRight].iter().any(hold_condition),
                [LUp, RUp].iter().any(hold_condition),
                [LDown, RDown].iter().any(hold_condition),
            ];
            let mut app = lock_write(&QUICK_MENU_APP);
            received_input |= drive_menu(&mut app, style, button_presses, button_current_held, controller.just_release, hold);

            if received_input {
                crate::training::partner::hit_choice::capture(&mut app);
                crate::training::partner::hit_choice::refresh(&mut app, false);
                sync_profile_tabs(&mut app);
                if app.page == AppPage::CLOSE {
                    // Save the profile being edited and each CPU's profile choice, then close
                    let t_profile = std::time::Instant::now();
                    if let Some(idx) = app.loaded_profile {
                        save_profile_from_tabs(&app, idx);
                    }
                    crate::common::io_worker::log_line(format!(
                        "PROFILE_SAVE us={}", crate::common::io_worker::us(t_profile)
                    ));
                    {
                        let mut menu = lock_write(&MENU);
                        menu.cpu_profile_assign = app.cpu_profile_assign;
                    }
                    close_menu(&app);
                }
                direction_hold_frames.iter_mut().for_each(|(_, f)| *f = 0);
                assign(&MENU_RECEIVED_INPUT, true);
            }
        }
    }
}
