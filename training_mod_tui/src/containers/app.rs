use serde::ser::{SerializeMap, Serializer};
use serde::Serialize;
use std::collections::HashMap;

use crate::{InputControl, StatefulList, SubMenu, SubMenuType, Tab};

/// Owned presentation data for menus populated at runtime. Never serialized.
#[derive(Clone, Debug, Default)]
pub struct RuntimeSubMenu {
    pub labels: Vec<String>,
    pub names: Vec<String>,
    pub summary: String,
    pub disabled: bool,
}

pub const MAX_CPU_SLOTS: usize = 3;
pub const MAX_PROFILES: usize = 8;

/// Return Move labels are stable menu identifiers; aliases share one child.
pub fn return_hit_id(title: &str) -> Option<&'static str> {
    Some(match title {
        "Forward Air" => "hit_fair",
        "Back Air" => "hit_bair",
        "Neutral Air" => "hit_nair",
        "Up Air" => "hit_uair",
        "Down Air" => "hit_dair",
        "Jab" => "hit_jab",
        "Dash Attack" => "hit_dash_attack",
        "Forward Tilt" => "hit_ftilt",
        "Up Tilt" => "hit_utilt",
        "Down Tilt" => "hit_dtilt",
        "Forward Smash" => "hit_fsmash",
        "Up Smash" => "hit_usmash",
        "Down Smash" => "hit_dsmash",
        // Zelda's are her own specials, with their hits (TAIGA-1-US-41); another fighter's from its hits files, as a tilt's.
        "Neutral Special" => "hit_special_n",
        "Side Special" => "hit_special_s",
        "Up Special" => "hit_special_hi",
        "Down Special" => "hit_special_lw",
        // Not a hit choice: the way the partner faces as its grab takes the target (TAIGA-1-US-9).
        "Grab" => GRAB_FACING_ID,
        _ => return None,
    })
}

/// Grab's own page (X on Grab in the Return Move row): Facing Toward or Facing Away, one of them (TAIGA-1-US-9).
pub const GRAB_FACING_ID: &str = "grab_facing";

/// The Return Move row's (Hit 1's) saved key since TAIGA-1-US-45: Fair Sweet Spot, Bair Sweet Spot and Dair Meteor gone (the hit
/// is chosen on the aerial's page, X), 23 entries.
pub const RETURN_MOVE_ROW: &str = "partner_hit_1_attack";
pub const RETURN_MOVE_LEN: usize = 23;
/// The row from TAIGA-1-US-41 to TAIGA-1-US-45: Zelda's four entries (Din's Fire to Nayru's Love) gone, her specials being the four
/// Specials, 26 entries. Hits 2 to 5 had `MENU_STEP_ROWS`, 27 (None first).
pub const MENU_RETURN_MOVE_ROW: &str = "partner_return_move_menu";
pub const MENU_RETURN_MOVE_LEN: usize = 26;
pub const MENU_STEP_ROWS: [&str; 4] = ["partner_hit_2_move", "partner_hit_3_move", "partner_hit_4_move", "partner_hit_5_move"];
/// Where Fair Sweet Spot, Bair Sweet Spot and Dair Meteor were in every Return Move row before TAIGA-1-US-45 (the 4th, 5th and 9th
/// entries), each with the plain aerial's entry it becomes (Forward Air, Back Air, Down Air) and its word. Hits 2 to 5 have None
/// first, so one later.
pub const OLD_PICK_ENTRIES: [(usize, usize, &str, OldPick); 3] =
    [(3, 1, "fair", OldPick::Sweet), (4, 2, "bair", OldPick::Sweet), (8, 7, "dair", OldPick::Meteor)];

/// What one of the three old entries asked for: the aerial's strongest hit (a Sweet Spot entry) or its strongest meteor (Dair
/// Meteor), as `returns.rs` planned them.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OldPick {
    Sweet,
    Meteor,
}

/// An old entry a migrated row had chosen (TAIGA-1-US-45): the hit of the Return Moves page (1 to 5), the aerial's word (fair,
/// bair, dair) and what it asked for. The plugin turns it into a hit chosen on that aerial's page, for each fighter, where none
/// is chosen there yet (`hit_choice::carry_old_picks`), so the partner plans the same hit as before.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct CarriedPick {
    pub step: u8,
    pub aerial: &'static str,
    pub pick: OldPick,
}
/// The row from Playtest Build 2 (TAIGA-1-US-13) to TAIGA-1-US-41: one Grab by facing (TAIGA-1-US-9), Zelda's four entries after
/// Dair Meteor and the four plain ground specials last (TAIGA-1-US-6), 30 entries.
pub const LIST_RETURN_MOVE_ROW: &str = "partner_return_move_list";
pub const LIST_RETURN_MOVE_LEN: usize = 30;
/// Where Zelda's four entries were in every row before TAIGA-1-US-41 (Din's Fire, Phantom Slash, Farore's Wind, Nayru's Love): the
/// 10th to 13th entries of a Return Move row. Hits 2 to 5 have None first, so one later.
pub const ZELDA_ENTRIES_AT: usize = 9;
/// Grab's index in every Return Move row before TAIGA-1-US-41: the 26th entry.
pub const RETURN_MOVE_GRAB: usize = 25;
/// The row before TAIGA-1-US-9 and TAIGA-1-US-6: Grab, then Dash Grab and Pivot Grab (28 entries).
pub const OLD_RETURN_MOVE_ROW: &str = "partner_return_moves";
pub const OLD_RETURN_MOVE_LEN: usize = 28;
/// TAIGA-1-US-9's builds: the one Grab last (26 entries).
pub const FACING_RETURN_MOVE_ROW: &str = "partner_return_move_row";
pub const FACING_RETURN_MOVE_LEN: usize = 26;
/// TAIGA-1-US-6's builds: the old row with the four specials after Pivot Grab (32 entries).
pub const SPECIALS_RETURN_MOVE_ROW: &str = "partner_return_move_set";
pub const SPECIALS_RETURN_MOVE_LEN: usize = 32;

/// A saved menu (a settings file's "menu" or "defaults_menu") from before Playtest Build 2: a Return Move row under any of the
/// three older keys becomes the current row with the same choices. Dash Grab or Pivot Grab becomes Grab (its facing defaults to
/// Toward), and specials saved by TAIGA-1-US-6's builds are kept. The old keys always go: a row of an unexpected length is dropped,
/// to load as Auto, never failing the whole settings file (a row's saved length must match). The newest saved row wins.
///
/// Then (TAIGA-1-US-41) the row of 30 and Hits 2 to 5's rows of 31 lose Zelda's four entries (`drop_zelda_entries`) under their new
/// keys: one of them chosen becomes the Special it is for her.
///
/// Then (TAIGA-1-US-45) those rows lose Fair Sweet Spot, Bair Sweet Spot and Dair Meteor (`drop_pick_entries`) under their new
/// keys: one of them chosen becomes the plain aerial, and is returned, for the plugin to choose that hit on the aerial's page.
pub fn migrate_return_move_row(menu: &mut serde_json::Map<String, serde_json::Value>) -> Vec<CarriedPick> {
    migrate_to_list_row(menu);
    migrate_zelda_entries(menu, LIST_RETURN_MOVE_ROW, LIST_RETURN_MOVE_LEN, MENU_RETURN_MOVE_ROW, ZELDA_ENTRIES_AT);
    for (old, new) in OLD_STEP_ROWS.iter().zip(&MENU_STEP_ROWS) {
        migrate_zelda_entries(menu, old, LIST_RETURN_MOVE_LEN + 1, new, ZELDA_ENTRIES_AT + 1);
    }
    let mut picks = Vec::new();
    migrate_pick_entries(menu, MENU_RETURN_MOVE_ROW, MENU_RETURN_MOVE_LEN, RETURN_MOVE_ROW, 0, 1, &mut picks);
    for (i, (old, new)) in MENU_STEP_ROWS.iter().zip(&RETURN_STEP_ROWS[1..]).enumerate() {
        migrate_pick_entries(menu, old, MENU_RETURN_MOVE_LEN + 1, new, 1, i as u8 + 2, &mut picks);
    }
    picks
}

/// A row with Fair Sweet Spot, Bair Sweet Spot and Dair Meteor (`OLD_PICK_ENTRIES`, `shift` later: 1 for Hits 2 to 5) without
/// them: one of them chosen is chosen as its plain aerial. With what each chosen one asked for.
pub fn drop_pick_entries(old: &[u8], shift: usize) -> (Vec<u8>, Vec<(&'static str, OldPick)>) {
    let mut row = old.to_vec();
    let mut picked = Vec::new();
    for &(at, plain, word, pick) in &OLD_PICK_ENTRIES {
        if old[at + shift] != 0 {
            row[plain + shift] |= old[at + shift];
            picked.push((word, pick));
        }
    }
    // Highest first, so the others keep their places.
    for &(at, ..) in OLD_PICK_ENTRIES.iter().rev() {
        row.remove(at + shift);
    }
    (row, picked)
}

/// `old` (a row of `len`) becomes `new` without the Sweet Spot and Meteor entries, Hit `step`. The old key always goes; a row saved
/// already under `new` wins (nothing carried), and a row of another length is dropped (it loads as its default).
fn migrate_pick_entries(
    menu: &mut serde_json::Map<String, serde_json::Value>,
    old: &str,
    len: usize,
    new: &str,
    shift: usize,
    step: u8,
    picks: &mut Vec<CarriedPick>,
) {
    let Some(row) = menu.remove(old) else { return };
    if menu.contains_key(new) {
        return;
    }
    if let Ok(row) = serde_json::from_value::<Vec<u8>>(row) {
        if row.len() == len {
            let (row, picked) = drop_pick_entries(&row, shift);
            menu.insert(new.to_string(), row.into());
            picks.extend(picked.into_iter().map(|(aerial, pick)| CarriedPick { step, aerial, pick }));
        }
    }
}

/// Hits 2 to 5's saved keys before TAIGA-1-US-41 (rows of 31: None, then the row of 30).
pub const OLD_STEP_ROWS: [&str; 4] = ["partner_hit_2", "partner_hit_3", "partner_hit_4", "partner_hit_5"];

/// A row with Zelda's four entries at `at` (Din's Fire, Phantom Slash, Farore's Wind, Nayru's Love), the four Specials last
/// (Neutral, Side, Up, Down), without them: one of them chosen is chosen as her Special (Nayru's Love is her Neutral Special, Din's
/// Fire her Side, Farore's Wind her Up, Phantom Slash her Down).
pub fn drop_zelda_entries(old: &[u8], at: usize) -> Vec<u8> {
    let mut row = old[..at].to_vec();
    row.extend_from_slice(&old[at + 4..]);
    let specials = row.len() - 4;
    for (zelda, special) in [(3, 0), (0, 1), (2, 2), (1, 3)] {
        row[specials + special] |= old[at + zelda];
    }
    row
}

/// `old` (a row of `len`) becomes `new` without Zelda's entries. The old key always goes; a row saved already under `new` wins, and
/// a row of another length is dropped (it loads as its default).
fn migrate_zelda_entries(menu: &mut serde_json::Map<String, serde_json::Value>, old: &str, len: usize, new: &str, at: usize) {
    let Some(row) = menu.remove(old) else { return };
    if menu.contains_key(new) {
        return;
    }
    if let Ok(row) = serde_json::from_value::<Vec<u8>>(row) {
        if row.len() == len {
            menu.insert(new.to_string(), drop_zelda_entries(&row, at).into());
        }
    }
}

/// The three rows before Playtest Build 2 to its row of 30 (`LIST_RETURN_MOVE_ROW`), as `migrate_return_move_row` says.
fn migrate_to_list_row(menu: &mut serde_json::Map<String, serde_json::Value>) {
    let olds: Vec<(&str, Option<serde_json::Value>)> = [SPECIALS_RETURN_MOVE_ROW, FACING_RETURN_MOVE_ROW, OLD_RETURN_MOVE_ROW]
        .into_iter()
        .map(|k| (k, menu.remove(k)))
        .collect();
    if [LIST_RETURN_MOVE_ROW, MENU_RETURN_MOVE_ROW, RETURN_MOVE_ROW].iter().any(|k| menu.contains_key(*k)) {
        return;
    }
    let g = RETURN_MOVE_GRAB;
    for (key, old) in olds {
        let Some(Ok(old)) = old.map(serde_json::from_value::<Vec<u8>>) else { continue };
        let row: Vec<u8> = match (key, old.len()) {
            (SPECIALS_RETURN_MOVE_ROW, SPECIALS_RETURN_MOVE_LEN) => {
                let mut row = old[..=g].to_vec();
                row[g] |= old[g + 1] | old[g + 2];
                row.extend_from_slice(&old[g + 3..]);
                row
            }
            (FACING_RETURN_MOVE_ROW, FACING_RETURN_MOVE_LEN) => [&old[..], &[0; 4]].concat(),
            (OLD_RETURN_MOVE_ROW, OLD_RETURN_MOVE_LEN) => {
                let mut row = old[..=g].to_vec();
                row[g] |= old[g + 1] | old[g + 2];
                row.extend_from_slice(&[0; 4]);
                row
            }
            _ => continue,
        };
        menu.insert(LIST_RETURN_MOVE_ROW.to_string(), row.into());
        return;
    }
}

/// The Partner tab's Mode row (Throw Feeder / Return) before TAIGA-1-US-11, and the two On/Off rows that replaced it.
pub const OLD_MODE_ROW: &str = "partner_mode";
pub const GRAB_ON_RESET_ROW: &str = "partner_grab_on_reset";
pub const RETURN_ROW: &str = "partner_return";

/// A saved menu from before TAIGA-1-US-11: Mode = Throw Feeder becomes Grab on Reset On and Return Off; Mode = Return becomes
/// Grab on Reset Off and Return On. The old key always goes; anything else in it is dropped (the rows' defaults), and rows saved
/// already are kept.
pub fn migrate_mode_row(menu: &mut serde_json::Map<String, serde_json::Value>) {
    let Some(old) = menu.remove(OLD_MODE_ROW) else { return };
    if menu.contains_key(GRAB_ON_RESET_ROW) || menu.contains_key(RETURN_ROW) || menu.contains_key(crate::DRILL_ROW) {
        return;
    }
    // On/Off rows are saved as [on, off].
    let (grab, ret): ([u8; 2], [u8; 2]) = match serde_json::from_value::<Vec<u8>>(old).as_deref() {
        Ok([1, 0]) => ([1, 0], [0, 1]),
        Ok([0, 1]) => ([0, 1], [1, 0]),
        _ => return,
    };
    menu.insert(GRAB_ON_RESET_ROW.to_string(), grab.to_vec().into());
    menu.insert(RETURN_ROW.to_string(), ret.to_vec().into());
}

/// The Partner tab's Return Jump and Fast Fall rows before TAIGA-1-US-39: one setting for every return.
pub const OLD_JUMP_ROW: &str = "partner_jump";
pub const OLD_FAST_FALL_ROW: &str = "partner_ff_use";
/// Each hit's Jump and Fast Fall on the Return Moves page since TAIGA-1-US-39, Hit 1 to Hit 5.
pub const HIT_JUMP_ROWS: [&str; 5] =
    ["partner_hit_1_jump", "partner_hit_2_jump", "partner_hit_3_jump", "partner_hit_4_jump", "partner_hit_5_jump"];
pub const HIT_FAST_FALL_ROWS: [&str; 5] =
    ["partner_hit_1_ff", "partner_hit_2_ff", "partner_hit_3_ff", "partner_hit_4_ff", "partner_hit_5_ff"];

/// A saved menu from before TAIGA-1-US-39: its Return Jump and Fast Fall become every hit's Jump and Fast Fall, so the partner
/// moves as it did. The old keys always go; a hit's row saved already is kept. The rows have the same choices (and length) as before.
pub fn migrate_hit_movement(menu: &mut serde_json::Map<String, serde_json::Value>) {
    for (old, rows) in [(OLD_JUMP_ROW, HIT_JUMP_ROWS), (OLD_FAST_FALL_ROW, HIT_FAST_FALL_ROWS)] {
        let Some(value) = menu.remove(old) else { continue };
        for row in rows {
            if !menu.contains_key(row) {
                menu.insert(row.to_string(), value.clone());
            }
        }
    }
}

/// Every migration a saved menu ("menu" or "defaults_menu") needs, oldest first. Returns the Sweet Spot and Meteor entries its
/// rows had chosen (`migrate_return_move_row`).
pub fn migrate_menu(menu: &mut serde_json::Map<String, serde_json::Value>) -> Vec<CarriedPick> {
    let picks = migrate_return_move_row(menu);
    migrate_mode_row(menu);
    migrate_hit_movement(menu);
    crate::migrate_partner_rows(menu);
    picks
}

/// Whether this console may choose an option (TAIGA-1-US-189): `gate(row id, option title)`, set by the mod (a DLC fighter
/// only on a console that owns it). None allows everything. A refused choice leaves the row as it was.
pub static CHOICE_GATE: std::sync::RwLock<Option<fn(&str, &str) -> bool>> = std::sync::RwLock::new(None);
/// Set while a shared command (Arena practice) is applied: both consoles apply the same command, so the gate is checked
/// by the console that sends it, never where it's applied.
pub static GATE_BYPASS: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Each Arena practice CPU's four fighter rows (TAIGA-1-US-183; row D since TAIGA-1-US-189): one choice among them.
pub const ARENA_FIGHTER_ROWS: [[&str; 4]; 2] = [
    ["arena_cpu1_fighter_a", "arena_cpu1_fighter_b", "arena_cpu1_fighter_c", "arena_cpu1_fighter_d"],
    ["arena_cpu2_fighter_a", "arena_cpu2_fighter_b", "arena_cpu2_fighter_c", "arena_cpu2_fighter_d"],
];

/// The Partner tab's Grab & Throw button: its own page of the grab settings (TAIGA-1-US-14). The rows keep their saved keys.
pub const GRAB_THROW_GROUP: &str = "partner_grab_throw";

/// The Partner tab's Return Moves button: its own page of Hit 1 to Hit 5 and After Last Hit (TAIGA-1-US-24). Hit 1 is the Return Move
/// row, under its saved key.
pub const RETURN_MOVES_GROUP: &str = "partner_return_moves_group";
/// The Return Moves page's hit rows, in order: Hit 1 (the Return Move row) to Hit 5.
pub const RETURN_STEP_ROWS: [&str; 5] =
    [RETURN_MOVE_ROW, "partner_hit_2_attack", "partner_hit_3_attack", "partner_hit_4_attack", "partner_hit_5_attack"];

/// Which hit (1 to 5) a Return Moves row is, if it is one.
pub fn return_step_of(id: &str) -> Option<u8> {
    RETURN_STEP_ROWS.iter().position(|r| *r == id).map(|i| i as u8 + 1)
}

/// The Return Moves page's columns since TAIGA-1-US-39: each hit's move, Jump and Fast Fall on one line.
pub const RETURN_MOVES_COLUMNS: usize = 3;

/// Which hit (1 to 5) a Jump or Fast Fall row of the Return Moves page belongs to, if it is one (TAIGA-1-US-39).
pub fn hit_movement_of(id: &str) -> Option<u8> {
    HIT_JUMP_ROWS
        .iter()
        .position(|r| *r == id)
        .or_else(|| HIT_FAST_FALL_ROWS.iter().position(|r| *r == id))
        .map(|i| i as u8 + 1)
}

/// Whether a hit's move leaves its Jump and Fast Fall nothing to do: None (Hits 2 to 5), or a move from the ground (jab, dash
/// attack, tilts, smashes, Grab, the plain specials). By the Return Move names, as the rows show them (TAIGA-1-US-39).
pub fn move_has_no_jump(name: &str) -> bool {
    matches!(
        name,
        "None"
            | "Jab"
            | "Dash Attack"
            | "Forward Tilt"
            | "Up Tilt"
            | "Down Tilt"
            | "Forward Smash"
            | "Up Smash"
            | "Down Smash"
            | "Forward Tilt Up"
            | "Forward Tilt Down"
            | "Forward Smash Up"
            | "Forward Smash Down"
            | "Grab"
            | "Neutral Special"
            | "Side Special"
            | "Up Special"
            | "Down Special"
    )
}

#[derive(PartialEq, Debug, Serialize, Clone, Copy)]
pub enum AppPage {
    /// The profile header on the CPU profile tabs: Left/Right choose the edited CPU's profile.
    PROFILE,
    SUBMENU,
    TOGGLE,
    SLIDER,
    CONFIRMATION,
    CLOSE,
}

#[derive(PartialEq, Clone, Copy)]
pub enum ConfirmationState {
    HoverNo,
    HoverYes,
}

impl ConfirmationState {
    pub fn switch(&self) -> ConfirmationState {
        match self {
            ConfirmationState::HoverNo => ConfirmationState::HoverYes,
            ConfirmationState::HoverYes => ConfirmationState::HoverNo,
        }
    }
}

// Menu structure is one cycle of tabs (ZL/ZR):
// App
// │
// ├─ Profile Tabs (per-CPU: Mash, Override, Defensive), showing the profile of the CPU being edited
// │  ├─ PROFILE: the header above the buttons, Left/Right choose that CPU's profile. Up from the top row of
// │  │  the buttons, or of an open setting, selects it; Down, A or B go back where it was opened from.
// │  └─ Tab <StatefulTable<Submenu>>
// │     └─ Submenu → Toggle/Slider
// │
// └─ Root Tabs (global settings: Input Recording, Button Config, Save States, Misc, Doubles)
//    └─ Tab <StatefulTable<Submenu>>
//       └─ Submenu → Toggle/Slider
//
// The CPU being edited is switched from anywhere with `switch_cpu` (L/R on a Pro Controller, Y+L/R on a
// GameCube controller), keeping the open tab, button and setting.
#[derive(Clone)]
pub struct App<'a> {
    /// Child pages live outside the serialized root settings.
    pub hit_children: HashMap<&'a str, SubMenu<'a>>,
    pub active_hit_child: Option<&'a str>,
    pub runtime_submenus: HashMap<&'a str, RuntimeSubMenu>,
    pub runtime_partner_kind: Option<i32>,
    /// The hit (1 to 5) whose named-hit choices `hit_children` hold (TAIGA-1-US-24): the plugin loads them for the Hit page that's open.
    pub hit_step: u8,
    /// Buttons on a root tab that open a page of more buttons (a group), by the button's id. The button itself holds no
    /// setting and isn't saved; the group's settings are saved under their own ids, like a tab's.
    pub groups: HashMap<&'a str, Tab<'a>>,
    /// The group whose page is open (its buttons replace the tab's).
    pub active_group: Option<&'a str>,
    /// On/Off settings shown as a checkbox on their button: A flips them, with no page of their own.
    pub checkboxes: Vec<&'a str>,
    /// Root-level tabs (global settings)
    pub tabs: StatefulList<Tab<'a>>,
    /// Per-CPU profile tabs (Mash, Override, Defensive)
    pub profile_tabs: StatefulList<Tab<'a>>,
    /// The profile shown on the profile tabs while they are the active tabs (None = a root tab is active)
    pub editing_profile_idx: Option<usize>,
    /// The profile whose values `profile_tabs` currently hold (the plugin loads and saves it)
    pub loaded_profile: Option<usize>,
    /// Which profile each CPU slot uses (indices into profile pool)
    pub cpu_profile_assign: [u8; MAX_CPU_SLOTS],
    /// The menu has opened once this boot: the first opening goes to the Partner tab with a partner on (TAIGA-1-US-50).
    pub opened_once: bool,
    /// Who is in P2 to P4, for the Partner page (TAIGA-1-US-50): a label ("Zelda, your team") and whether the slot can be the
    /// partner (a CPU on your team). The plugin fills them when the menu opens; empty labels show the plain titles.
    pub partner_slots: [(String, bool); MAX_CPU_SLOTS],
    /// The CPU Auto plays now ("P3, Zelda"), if there's one.
    pub partner_auto: Option<String>,
    /// The CPU slot being edited (0..MAX_CPU_SLOTS-1, maps to entry_id+1)
    pub edit_cpu: usize,
    /// Which entries 1-3 are CPUs (vs human/nonexistent)
    pub cpu_is_active: [bool; MAX_CPU_SLOTS],
    pub page: AppPage,
    pub serialized_settings: String,
    pub serialized_default_settings: String,
    pub serialized_default_profile_settings: String,
    pub confirmation_state: ConfirmationState,
    pub confirmation_return_page: AppPage,
    /// Where the profile header was selected from (the buttons, or an open toggle or slider setting)
    pub profile_return_page: AppPage,
}

impl<'a> App<'a> {
    /// A Return Move list is open (Hit 1 to Hit 5's page of moves, not a move's own page): X there chooses the move's hits.
    pub fn is_return_move_page(&mut self) -> bool {
        self.active_hit_child.is_none() && self.open_return_step().is_some()
    }

    /// None on Hit 2 to Hit 5 ends the sequence there: the hits after it go back to None too (TAIGA-1-US-24), so the page never
    /// shows hits that won't play. None is the first entry of those rows.
    /// A choice in one of a CPU's Arena fighter rows clears its other two (TAIGA-1-US-183). Runs from on_a, so in Arena
    /// practice it runs on both consoles from the same Menu command.
    fn clear_other_fighter_rows(&mut self, id: &str) {
        let Some(rows) = ARENA_FIGHTER_ROWS.iter().find(|rows| rows.contains(&id)) else { return };
        for row in self.root_settings_mut().filter(|s| s.id != id && rows.contains(&s.id)) {
            for t in row.toggles.iter_mut().flatten() {
                t.value = 0;
            }
        }
    }

    fn clear_steps_after_none(&mut self) {
        let Some(step) = self.open_return_step().filter(|_| self.active_hit_child.is_none()) else { return };
        if step < 2 || self.selected_submenu().toggles.get(0, 0).map_or(true, |t| t.value == 0) {
            return;
        }
        let tab = self.selected_tab();
        for id in &RETURN_STEP_ROWS[step as usize..] {
            if let Some(row) = tab.submenus.iter_mut().flatten().find(|s| s.id == *id) {
                for (i, t) in row.toggles.iter_mut().flatten().enumerate() {
                    t.value = u8::from(i == 0);
                }
            }
        }
    }

    /// The hit (1 to 5) whose list of moves is open, or whose move's own page (X) is open over it (TAIGA-1-US-24).
    pub fn open_return_step(&mut self) -> Option<u8> {
        if self.page != AppPage::TOGGLE {
            return None;
        }
        let id = self.selected_tab().submenus.get_selected()?.id;
        return_step_of(id)
    }

    pub fn new() -> App<'a> {
        App {
            hit_children: HashMap::new(),
            active_hit_child: None,
            runtime_submenus: HashMap::new(),
            runtime_partner_kind: None,
            hit_step: 1,
            groups: HashMap::new(),
            active_group: None,
            checkboxes: Vec::new(),
            tabs: StatefulList::new(),
            profile_tabs: StatefulList::new(),
            editing_profile_idx: Some(0),
            loaded_profile: None,
            cpu_profile_assign: [0; MAX_CPU_SLOTS],
            opened_once: false,
            partner_slots: [(String::new(), true), (String::new(), true), (String::new(), true)],
            partner_auto: None,
            edit_cpu: 0,
            cpu_is_active: [true; MAX_CPU_SLOTS],
            page: AppPage::SUBMENU,
            serialized_settings: String::new(),
            serialized_default_settings: String::new(),
            serialized_default_profile_settings: String::new(),
            confirmation_state: ConfirmationState::HoverNo,
            confirmation_return_page: AppPage::SUBMENU,
            profile_return_page: AppPage::SUBMENU,
        }
    }

    /// Get the currently active tab list (profile tabs when editing, root tabs otherwise)
    pub fn active_tabs(&self) -> &StatefulList<Tab<'a>> {
        if self.editing_profile_idx.is_some() {
            &self.profile_tabs
        } else {
            &self.tabs
        }
    }

    /// Get the currently active tab list mutably
    pub fn active_tabs_mut(&mut self) -> &mut StatefulList<Tab<'a>> {
        if self.editing_profile_idx.is_some() {
            &mut self.profile_tabs
        } else {
            &mut self.tabs
        }
    }

    /// Serialize root tabs (global settings) to JSON
    pub fn current_settings_to_json(&self) -> String {
        serde_json::to_string(&self).expect("Could not serialize the menu to JSON!")
    }

    pub fn get_serialized_settings_with_defaults(&self) -> String {
        format!(
            "{{\"menu\":{}, \"defaults_menu\":{}}}",
            self.serialized_settings, self.serialized_default_settings
        )
    }

    pub fn save_settings(&mut self) {
        self.serialized_settings = self.current_settings_to_json();
    }

    pub fn save_default_settings(&mut self) {
        self.serialized_default_settings = self.current_settings_to_json();
    }

    pub fn load_defaults(&mut self) {
        if self.editing_profile_idx.is_some() {
            let json = self.serialized_default_profile_settings.clone();
            self.update_profile_from_json(&json);
        } else {
            let json = self.serialized_default_settings.clone();
            self.update_all_from_json(&json);
        }
    }

    pub fn load_defaults_for_current_submenu(&mut self) {
        let submenu_id = self.selected_submenu().id;
        if self.runtime_submenus.contains_key(submenu_id) {
            for toggle in self
                .selected_submenu()
                .toggles
                .items
                .iter_mut()
                .flatten()
                .flatten()
            {
                toggle.value = 0;
            }
            return;
        }
        if self.editing_profile_idx.is_some() {
            let json = self.serialized_default_profile_settings.clone();
            self.update_profile_one_from_json(&json, submenu_id);
        } else {
            let json = self.serialized_default_settings.clone();
            self.update_one_from_json(&json, submenu_id);
        }
    }

    /// Update root tabs from JSON
    pub fn update_all_from_json(&mut self, json: &str) {
        let all_settings: HashMap<String, Vec<u8>> =
            serde_json::from_str(json).expect("Could not parse the json!");
        for submenu in self.root_settings_mut() {
            if let Some(val) = all_settings.get(submenu.id) {
                submenu.update_from_vec(val.clone());
            }
        }
        self.save_settings();
    }

    pub fn update_one_from_json(&mut self, json: &str, submenu_id: &str) {
        let all_settings: HashMap<String, Vec<u8>> =
            serde_json::from_str(json).expect("Could not parse the json!");
        if let Some(val) = all_settings.get(submenu_id) {
            if let Some(submenu) = self.root_settings_mut().find(|s| s.id == submenu_id) {
                submenu.update_from_vec(val.clone());
            }
        }
        self.save_settings();
    }

    /// Every saved root setting: the root tabs' buttons, and the buttons on their groups' pages (a group's own button isn't one).
    pub fn root_settings(&self) -> impl Iterator<Item = &SubMenu<'a>> {
        let groups = &self.groups;
        self.tabs
            .iter()
            .flat_map(|tab| tab.submenus.iter())
            .filter(move |s| !groups.contains_key(s.id))
            .chain(self.groups.values().flat_map(|tab| tab.submenus.iter()))
    }

    fn root_settings_mut(&mut self) -> impl Iterator<Item = &mut SubMenu<'a>> {
        let Self { tabs, groups, .. } = self;
        let ids: Vec<&'a str> = groups.keys().copied().collect();
        tabs.iter_mut()
            .flat_map(|tab| tab.submenus.iter_mut().flatten())
            .filter(move |s| !ids.contains(&s.id))
            .chain(groups.values_mut().flat_map(|tab| tab.submenus.iter_mut().flatten()))
    }

    /// Whether `id` is an On/Off setting shown as a checkbox (A flips it on its button).
    pub fn is_checkbox(&self, id: &str) -> bool {
        self.checkboxes.contains(&id)
    }

    /// Whether a checkbox setting is on: its first toggle (On) is selected.
    pub fn checkbox_on(submenu: &SubMenu) -> bool {
        submenu.toggles.get(0, 0).map_or(false, |t| t.value > 0)
    }

    /// Flip a checkbox setting: On and Off swap.
    fn flip_checkbox(submenu: &mut SubMenu) {
        let on = !Self::checkbox_on(submenu);
        if let Some(t) = submenu.toggles.get_mut(0, 0) {
            t.value = on as u8;
        }
        if let Some(t) = submenu.toggles.get_mut(0, 1) {
            t.value = !on as u8;
        }
    }

    /// The open group's title, for the menu's title line.
    pub fn group_title(&self) -> Option<&'a str> {
        self.active_group.and_then(|id| self.groups.get(id)).map(|g| g.title)
    }

    // --- Profile tab serialization ---

    /// Serialize profile tabs to JSON (flat map of submenu_id → values)
    pub fn profile_settings_to_json(&self) -> String {
        let mut map: HashMap<&str, serde_json::Value> = HashMap::new();
        for tab in self.profile_tabs.iter() {
            for submenu in tab.submenus.iter() {
                let value =
                    serde_json::to_value(submenu).expect("Could not serialize profile submenu!");
                map.insert(submenu.id, value);
            }
        }
        serde_json::to_string(&map).expect("Could not serialize profile to JSON!")
    }

    /// Update profile tabs from JSON
    pub fn update_profile_from_json(&mut self, json: &str) {
        let all_settings: HashMap<String, Vec<u8>> =
            serde_json::from_str(json).expect("Could not parse profile json!");
        for tab in self.profile_tabs.iter_mut() {
            for submenu_opt in tab.submenus.iter_mut() {
                if let Some(submenu) = submenu_opt {
                    if let Some(val) = all_settings.get(submenu.id) {
                        submenu.update_from_vec(val.clone());
                    }
                }
            }
        }
    }

    /// Update a single profile submenu from JSON
    #[allow(unused_labels)]
    pub fn update_profile_one_from_json(&mut self, json: &str, submenu_id: &str) {
        let all_settings: HashMap<String, Vec<u8>> =
            serde_json::from_str(json).expect("Could not parse profile json!");
        if let Some(val) = all_settings.get(submenu_id) {
            'tabs_scope: for tab in self.profile_tabs.iter_mut() {
                'submenus_scope: for submenu_opt in tab.submenus.iter_mut() {
                    if let Some(submenu) = submenu_opt {
                        if submenu.id == submenu_id {
                            submenu.update_from_vec(val.clone());
                            break 'tabs_scope;
                        }
                    }
                }
            }
        }
    }

    pub fn confirm(&mut self) -> bool {
        self.confirmation_state == ConfirmationState::HoverYes
    }

    pub fn return_from_confirmation(&mut self) {
        self.confirmation_state = ConfirmationState::HoverNo;
        self.page = self.confirmation_return_page;
    }

    pub fn selected_tab(&mut self) -> &mut Tab<'a> {
        if let Some(id) = self.active_group {
            return self.groups.get_mut(id).expect("Missing group");
        }
        self.active_tabs_mut()
            .get_selected()
            .expect("No tab selected!")
    }

    pub fn selected_submenu(&mut self) -> &mut SubMenu<'a> {
        if let Some(id) = self.active_hit_child {
            return self.hit_children.get_mut(id).expect("Missing hit child");
        }
        self.selected_tab()
            .submenus
            .get_selected()
            .expect("No submenu selected!")
    }

    /// Move edit_cpu to the next active CPU entry (wrapping)
    fn next_active_cpu(&mut self) {
        for _ in 0..MAX_CPU_SLOTS {
            self.edit_cpu = (self.edit_cpu + 1) % MAX_CPU_SLOTS;
            if self.cpu_is_active[self.edit_cpu] {
                return;
            }
        }
    }

    /// Move edit_cpu to the previous active CPU entry (wrapping)
    fn prev_active_cpu(&mut self) {
        for _ in 0..MAX_CPU_SLOTS {
            if self.edit_cpu == 0 {
                self.edit_cpu = MAX_CPU_SLOTS - 1;
            } else {
                self.edit_cpu -= 1;
            }
            if self.cpu_is_active[self.edit_cpu] {
                return;
            }
        }
    }

    /// Ensure edit_cpu points to an active entry
    pub fn snap_to_active_cpu(&mut self) {
        if !self.cpu_is_active[self.edit_cpu] {
            self.next_active_cpu();
        }
    }

    pub fn has_active_cpu(&self) -> bool {
        self.cpu_is_active.iter().any(|&a| a)
    }

    pub fn active_cpu_count(&self) -> usize {
        self.cpu_is_active.iter().filter(|&&a| a).count()
    }

    /// The profile the CPU being edited uses.
    pub fn edit_profile(&self) -> usize {
        self.cpu_profile_assign[self.edit_cpu] as usize
    }

    /// The other active CPU slots that use the same profile as the CPU being edited.
    pub fn profile_shared_with(&self) -> Vec<usize> {
        (0..MAX_CPU_SLOTS)
            .filter(|&i| {
                i != self.edit_cpu
                    && self.cpu_is_active[i]
                    && self.cpu_profile_assign[i] == self.cpu_profile_assign[self.edit_cpu]
            })
            .collect()
    }

    /// Show the profile tabs, at tab `tab`.
    fn enter_profile_tabs(&mut self, tab: usize) {
        self.editing_profile_idx = Some(self.edit_profile());
        self.profile_tabs.state.select(Some(tab));
    }

    /// Show the root tabs, at tab `tab`.
    fn enter_root_tabs(&mut self, tab: usize) {
        self.editing_profile_idx = None;
        self.tabs.state.select(Some(tab));
    }

    /// The menu is opening: back on the tab it was left on, editing an active CPU. With no CPU in the match,
    /// only the root tabs are shown. The plugin reloads the profile tabs (`loaded_profile` is cleared).
    pub fn open(&mut self) {
        self.active_hit_child = None;
        self.active_group = None;
        self.page = AppPage::SUBMENU;
        self.profile_return_page = AppPage::SUBMENU;
        self.snap_to_active_cpu();
        if self.profile_tabs.state.selected().is_none() && !self.profile_tabs.items.is_empty() {
            self.profile_tabs.state.select(Some(0));
        }
        if self.tabs.state.selected().is_none() && !self.tabs.items.is_empty() {
            self.tabs.state.select(Some(0));
        }
        if self.editing_profile_idx.is_some() {
            if self.has_active_cpu() {
                self.editing_profile_idx = Some(self.edit_profile());
            } else {
                self.enter_root_tabs(0);
            }
        }
        self.open_on_partner_tab();
        self.loaded_profile = None;
    }

    /// On the profile tabs, edit the previous (`step` < 0) or next active CPU. The open tab, button and setting
    /// stay as they are; the plugin then loads the new CPU's profile into them. Returns whether the CPU changed.
    pub fn switch_cpu(&mut self, step: i32) -> bool {
        match self.page {
            AppPage::SUBMENU | AppPage::TOGGLE | AppPage::SLIDER | AppPage::PROFILE => {}
            AppPage::CONFIRMATION | AppPage::CLOSE => return false,
        }
        if self.editing_profile_idx.is_none() {
            return false;
        }
        let before = self.edit_cpu;
        if step < 0 {
            self.prev_active_cpu();
        } else {
            self.next_active_cpu();
        }
        if self.editing_profile_idx.is_some() {
            self.editing_profile_idx = Some(self.edit_profile());
        }
        self.edit_cpu != before
    }

    /// Select the profile header from the current page, to come back to it with Down, A or B.
    fn open_profile_header(&mut self) {
        self.profile_return_page = self.page;
        self.page = AppPage::PROFILE;
    }

    /// Change the profile the CPU being edited uses by `step`, wrapping.
    fn cycle_edit_profile(&mut self, step: i32) {
        let val = &mut self.cpu_profile_assign[self.edit_cpu];
        *val = (*val as i32 + step).rem_euclid(MAX_PROFILES as i32) as u8;
        self.editing_profile_idx = Some(self.edit_profile());
    }

    pub fn should_show_clear_keyhelp(&mut self) -> bool {
        if self.page != AppPage::TOGGLE {
            return false;
        }
        let submenu = self.selected_submenu();
        match submenu.submenu_type {
            SubMenuType::ToggleMultiple => {
                submenu.toggles.get_selected().map_or(false, |t| t.max > 1)
            }
            _ => false,
        }
    }
}

/// Serialize always serializes root tabs (for TrainingModpackMenu compatibility)
impl<'a> Serialize for App<'a> {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        // Always serialize root tabs for the main menu JSON, with their groups' settings
        let settings: Vec<&SubMenu> = self.root_settings().collect();
        let mut map = serializer.serialize_map(Some(settings.len()))?;
        for submenu in settings {
            map.serialize_entry(submenu.id, submenu)?;
        }
        map.end()
    }
}

impl<'a> App<'a> {
    /// Whether A here would choose an option this console may not choose (`CHOICE_GATE`, TAIGA-1-US-189).
    pub fn choice_refused(&mut self) -> bool {
        if self.page != AppPage::TOGGLE {
            return false;
        }
        let Some(gate) = *CHOICE_GATE.read().unwrap() else { return false };
        let sub = self.selected_submenu();
        let id = sub.id;
        match sub.toggles.get_selected() {
            Some(t) => !gate(id, t.title),
            None => false,
        }
    }
}

impl<'a> InputControl for App<'a> {
    fn on_a(&mut self) {
        if !GATE_BYPASS.load(std::sync::atomic::Ordering::Relaxed) && self.choice_refused() {
            return;
        }
        if self.page == AppPage::SUBMENU {
            let id = self.selected_submenu().id;
            if self.active_group.is_none() && self.groups.contains_key(id) {
                // A group's button: its page of buttons, from the first
                self.active_group = Some(id);
                self.selected_tab().submenus.select(0, 0);
                return;
            }
            if self.is_checkbox(id) {
                Self::flip_checkbox(self.selected_submenu());
                self.save_settings();
                return;
            }
        }
        match self.page {
            AppPage::PROFILE => self.page = self.profile_return_page,
            AppPage::SUBMENU => {
                self.page = match self.selected_submenu().submenu_type {
                    SubMenuType::ToggleSingle => AppPage::TOGGLE,
                    SubMenuType::ToggleMultiple => AppPage::TOGGLE,
                    SubMenuType::Slider => AppPage::SLIDER,
                };
                self.selected_tab().on_a()
            }
            AppPage::TOGGLE => {
                if self.selected_submenu().toggles.len() > 0 {
                    self.selected_submenu().on_a();
                    self.clear_steps_after_none();
                    let id = self.selected_submenu().id;
                    self.clear_other_fighter_rows(id);
                    if self.active_hit_child.is_none() {
                        let id = self.selected_submenu().id;
                        self.after_reaction_choice(id);
                    }
                }
            }
            AppPage::SLIDER => self.selected_submenu().on_a(),
            AppPage::CONFIRMATION => {
                if self.confirm() {
                    match self.confirmation_return_page {
                        AppPage::SUBMENU => {
                            self.load_defaults();
                        }
                        AppPage::TOGGLE | AppPage::SLIDER => {
                            self.load_defaults_for_current_submenu();
                        }
                        _ => {}
                    }
                }
                self.return_from_confirmation();
            }
            AppPage::CLOSE => {}
        }
        self.save_settings();
    }
    fn on_b(&mut self) {
        match self.page {
            AppPage::PROFILE => self.page = self.profile_return_page,
            AppPage::SUBMENU => {
                // Back from a group's page to its tab, with the group's button selected; from a tab, close the menu (the
                // plugin saves the profile being edited)
                if self.active_group.take().is_none() {
                    self.page = AppPage::CLOSE;
                }
            }
            AppPage::TOGGLE => {
                if self.active_hit_child.take().is_none() {
                    self.page = AppPage::SUBMENU;
                }
            }
            AppPage::SLIDER => {
                let slider = self
                    .selected_submenu()
                    .slider
                    .as_mut()
                    .expect("No slider selected!");
                if !slider.is_handle_selected() {
                    self.page = AppPage::SUBMENU;
                } else {
                    self.selected_submenu().on_b();
                }
            }
            AppPage::CONFIRMATION => {
                self.return_from_confirmation();
            }
            AppPage::CLOSE => {}
        }
        self.save_settings();
    }
    fn on_x(&mut self) {
        if self.active_hit_child.is_some() {
            return;
        }
        if self.is_return_move_page() {
            let title = self.selected_submenu().selected_toggle().title;
            if let Some(id) = return_hit_id(title) {
                if self.hit_children.contains_key(id) {
                    self.active_hit_child = Some(id);
                }
            }
            return;
        }
        // Save defaults applies to root settings only
        if self.editing_profile_idx.is_none() {
            self.save_default_settings();
        }
    }
    fn on_y(&mut self) {
        match self.page {
            AppPage::TOGGLE => {
                if self.selected_submenu().toggles.len() > 0 {
                    self.selected_submenu().on_y();
                }
            }
            _ => {}
        }
    }
    fn on_up(&mut self) {
        match self.page {
            AppPage::SUBMENU => {
                // Up from the top row of a profile tab selects the profile header
                let on_top_row = self.selected_tab().submenus.state.selected_row() == Some(0);
                if self.editing_profile_idx.is_some() && on_top_row {
                    self.open_profile_header();
                } else {
                    self.selected_tab().on_up();
                }
            }
            AppPage::TOGGLE => {
                // Up from the top row of an open setting selects the header too
                let on_top_row = self.selected_submenu().toggles.state.selected_row() == Some(0);
                if self.editing_profile_idx.is_some() && on_top_row {
                    self.open_profile_header();
                } else {
                    self.selected_submenu().on_up();
                }
            }
            AppPage::SLIDER => {
                // Up moves a selected slider handle; with none selected it selects the header
                let handle_selected = self
                    .selected_submenu()
                    .slider
                    .as_mut()
                    .map_or(false, |s| s.is_handle_selected());
                if self.editing_profile_idx.is_some() && !handle_selected {
                    self.open_profile_header();
                } else {
                    self.selected_submenu().on_up();
                }
            }
            AppPage::PROFILE | AppPage::CONFIRMATION | AppPage::CLOSE => {}
        }
    }
    fn on_down(&mut self) {
        match self.page {
            AppPage::PROFILE => self.page = self.profile_return_page,
            AppPage::SUBMENU => {
                self.selected_tab().on_down();
            }
            AppPage::TOGGLE | AppPage::SLIDER => {
                self.selected_submenu().on_down();
            }
            AppPage::CONFIRMATION | AppPage::CLOSE => {}
        }
    }
    fn on_left(&mut self) {
        match self.page {
            AppPage::PROFILE => self.cycle_edit_profile(-1),
            AppPage::SUBMENU => {
                self.selected_tab().on_left();
            }
            AppPage::TOGGLE | AppPage::SLIDER => {
                self.selected_submenu().on_left();
            }
            AppPage::CONFIRMATION => self.confirmation_state = self.confirmation_state.switch(),
            AppPage::CLOSE => {}
        }
    }
    fn on_right(&mut self) {
        match self.page {
            AppPage::PROFILE => self.cycle_edit_profile(1),
            AppPage::SUBMENU => {
                self.selected_tab().on_right();
            }
            AppPage::TOGGLE | AppPage::SLIDER => {
                self.selected_submenu().on_right();
            }
            AppPage::CONFIRMATION => self.confirmation_state = self.confirmation_state.switch(),
            AppPage::CLOSE => {}
        }
    }
    fn on_start(&mut self) {
        // Close menu from anywhere (the plugin saves the profile being edited)
        self.page = AppPage::CLOSE;
    }
    fn on_l(&mut self) {
        self.switch_cpu(-1);
    }
    fn on_r(&mut self) {
        // Reset (Y+R on a Pro Controller, Z on a GameCube controller)
        match self.page {
            AppPage::SUBMENU | AppPage::TOGGLE | AppPage::SLIDER => {
                self.confirmation_return_page = self.page;
                self.page = AppPage::CONFIRMATION;
            }
            AppPage::PROFILE | AppPage::CONFIRMATION | AppPage::CLOSE => {}
        }
    }
    fn on_zl(&mut self) {
        if self.page == AppPage::PROFILE && self.profile_return_page != AppPage::SUBMENU {
            return;
        }
        match self.page {
            AppPage::SUBMENU | AppPage::PROFILE => {
                self.page = AppPage::SUBMENU;
                self.active_group = None;
                if self.editing_profile_idx.is_some() {
                    if self.profile_tabs.state.selected() == Some(0) && !self.tabs.items.is_empty()
                    {
                        self.enter_root_tabs(self.tabs.items.len() - 1);
                    } else {
                        self.profile_tabs.previous();
                    }
                } else if self.tabs.state.selected() == Some(0)
                    && self.has_active_cpu()
                    && !self.profile_tabs.items.is_empty()
                {
                    self.enter_profile_tabs(self.profile_tabs.items.len() - 1);
                } else {
                    self.tabs.previous();
                }
            }
            _ => {}
        }
    }
    fn on_zr(&mut self) {
        if self.page == AppPage::PROFILE && self.profile_return_page != AppPage::SUBMENU {
            return;
        }
        match self.page {
            AppPage::SUBMENU | AppPage::PROFILE => {
                self.page = AppPage::SUBMENU;
                self.active_group = None;
                if self.editing_profile_idx.is_some() {
                    let last = self.profile_tabs.items.len().saturating_sub(1);
                    if self.profile_tabs.state.selected() == Some(last)
                        && !self.tabs.items.is_empty()
                    {
                        self.enter_root_tabs(0);
                    } else {
                        self.profile_tabs.next();
                    }
                } else {
                    let last = self.tabs.items.len().saturating_sub(1);
                    if self.tabs.state.selected() == Some(last)
                        && self.has_active_cpu()
                        && !self.profile_tabs.items.is_empty()
                    {
                        self.enter_profile_tabs(0);
                    } else {
                        self.tabs.next();
                    }
                }
            }
            _ => {}
        }
    }
}

impl<'a> App<'a> {
    /// Titles of the tabs before, at and after the active one in the single tab cycle: profile tabs (when a
    /// CPU is in the match), then root tabs.
    pub fn tab_titles(&self) -> [&'a str; 3] {
        let mut titles: Vec<&'a str> = Vec::new();
        if self.has_active_cpu() {
            titles.extend(self.profile_tabs.items.iter().map(|t| t.title));
        }
        let root_start = titles.len();
        titles.extend(self.tabs.items.iter().map(|t| t.title));
        if titles.is_empty() {
            return ["", "", ""];
        }
        let current = match self.editing_profile_idx {
            Some(_) => self.profile_tabs.state.selected().unwrap_or(0),
            None => root_start + self.tabs.state.selected().unwrap_or(0),
        }
        .min(titles.len() - 1);
        let n = titles.len();
        [
            titles[(current + n - 1) % n],
            titles[current],
            titles[(current + 1) % n],
        ]
    }
}
