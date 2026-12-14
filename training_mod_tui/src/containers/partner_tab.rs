//! The Partner tab since TAIGA-1-US-50 (2026-11-28, the user's audit, story #55): what each button and choice shows, which ones
//! have nothing to do with the current setup (greyed, still editable), the Reaction presets, and the saved rows it replaced.
use crate::{return_step_of, App, SubMenu, GRAB_THROW_GROUP, RETURN_MOVES_GROUP, RETURN_STEP_ROWS};

/// The Reaction page's button (Preset, Reacts To, After) and the Reps page's (Style, Auto Reset, Start Position, Strings).
pub const REACTION_GROUP: &str = "partner_reaction_group";
pub const REPS_GROUP: &str = "partner_reps_group";

/// The Partner row's saved key: Off, Auto, P2, P3, P4. `OLD_PARTNER_ROW` before (Off, P2, P3, P4).
pub const PARTNER_ROW: &str = "partner_slot";
pub const OLD_PARTNER_ROW: &str = "partner";
pub const DRILL_ROW: &str = "partner_drill";
pub const OLD_POSITIONING_ROW: &str = "partner_positioning";
pub const LINE_UP_ROW: &str = "partner_line_up";
pub const START_POSITION_ROW: &str = "partner_start_position";
pub const PRESET_ROW: &str = "partner_reaction_preset";
pub const STIMULUS_ROW: &str = "partner_stimulus";
pub const FRAMES_ROW: &str = "partner_reaction";
pub const STRINGS_ROW: &str = "partner_follow_through";
pub const THROW_ROW: &str = "partner_throws";

/// What a Reaction preset sets: (Reacts To, After). Instant, Human, Slow; Custom sets nothing.
pub const PRESETS: [(&str, &str, &str); 3] = [("Instant", "Contact", "0"), ("Human", "Move Start", "15"), ("Slow", "Move Start", "25")];

/// Since TAIGA-1-US-50: the Partner row of 4 gains Auto (a row of 5 under `PARTNER_ROW`); Grab on Reset and Return become the
/// Drill; Positioning becomes Line Up and Start Position. Old keys always go; rows saved already under the new keys win.
/// Runs after `migrate_mode_row` (which makes Grab on Reset and Return from the older Mode row).
pub fn migrate_partner_rows(menu: &mut serde_json::Map<String, serde_json::Value>) {
    let row = |v: Option<serde_json::Value>| v.and_then(|v| serde_json::from_value::<Vec<u8>>(v).ok());
    let mut partner_off = false;
    // Grab on Reset and Return ([on, off] each; defaults: Grab on, Return off) to Return / Feed, then Return / Feed Only. A file
    // from before the Drill with neither row saved (an old Partner row only) had their defaults: Feed Only, not the Drill's
    // new default (Return). Switch 1's settings were such a file (2026-11-28).
    let grab = row(menu.remove(crate::GRAB_ON_RESET_ROW));
    let ret = row(menu.remove(crate::RETURN_ROW));
    let before_drill = grab.is_some() || ret.is_some() || menu.contains_key(OLD_PARTNER_ROW);
    if before_drill && !menu.contains_key(DRILL_ROW) {
        let on = |r: &Option<Vec<u8>>, default: bool| r.as_deref().map_or(default, |r| r.first() == Some(&1));
        let drill = match (on(&ret, false), on(&grab, true)) {
            (true, true) => [0, 1, 0],
            (false, true) => [0, 0, 1],
            (true, false) => [1, 0, 0],
            // Neither: the partner did nothing, as with Partner Off.
            (false, false) => {
                partner_off = true;
                [1, 0, 0]
            }
        };
        menu.insert(DRILL_ROW.to_string(), drill.to_vec().into());
    }
    // Off, P2, P3, P4 to Off, Auto, P2, P3, P4.
    if let Some(old) = row(menu.remove(OLD_PARTNER_ROW)) {
        if old.len() == 4 && !menu.contains_key(PARTNER_ROW) {
            let new = if partner_off { vec![1, 0, 0, 0, 0] } else { vec![old[0], 0, old[1], old[2], old[3]] };
            menu.insert(PARTNER_ROW.to_string(), new.into());
        }
    } else if partner_off && !menu.contains_key(PARTNER_ROW) {
        menu.insert(PARTNER_ROW.to_string(), vec![1u8, 0, 0, 0, 0].into());
    }
    // The Reaction preset, new: the preset that Reacts To and After match, else Custom (Switch 1, 2026-11-28: a file with After 0
    // showed "Preset: Human"). Rows [Custom, Instant, Human, Slow]; Reacts To [Move Start, First Hitbox, Contact]; After 0 to 30.
    if !menu.contains_key(PRESET_ROW) && (menu.contains_key(STIMULUS_ROW) || menu.contains_key(FRAMES_ROW)) {
        let stim = row(menu.get(STIMULUS_ROW).cloned()).unwrap_or_else(|| vec![1, 0, 0]);
        let frames = row(menu.get(FRAMES_ROW).cloned()).unwrap_or_else(|| (0..31).map(|i| u8::from(i == 15)).collect());
        let one = |r: &[u8], i: usize| r.iter().enumerate().all(|(j, &v)| (v != 0) == (j == i));
        let preset = if one(&stim, 2) && one(&frames, 0) {
            1
        } else if one(&stim, 0) && one(&frames, 15) {
            2
        } else if one(&stim, 0) && one(&frames, 25) {
            3
        } else {
            0
        };
        menu.insert(PRESET_ROW.to_string(), (0..4).map(|i| u8::from(i == preset)).collect::<Vec<u8>>().into());
    }
    // Saved, Throw Side, Free Random to Line Up (As Saved, Throw Toward You) and Start Position (As Saved, Random).
    if let Some(old) = row(menu.remove(OLD_POSITIONING_ROW)) {
        if old.len() == 3 {
            if !menu.contains_key(LINE_UP_ROW) {
                menu.insert(LINE_UP_ROW.to_string(), vec![u8::from(old[1] == 0), old[1]].into());
            }
            if !menu.contains_key(START_POSITION_ROW) {
                menu.insert(START_POSITION_ROW.to_string(), vec![u8::from(old[2] == 0), old[2]].into());
            }
        }
    }
}

/// A setting's chosen entries' titles, in order.
fn chosen<'b>(s: &SubMenu<'b>) -> Vec<&'b str> {
    s.toggles.iter().filter(|t| t.value != 0).map(|t| t.title).collect()
}

/// A setting's value as a button shows it: its one choice, or how many with several.
fn value_text(s: &SubMenu) -> String {
    match chosen(s).as_slice() {
        [] => "None".to_string(),
        [one] => one.to_string(),
        many => format!("{} picks", many.len()),
    }
}

impl<'a> App<'a> {
    /// A root setting (a tab's button or a group page's), by id.
    pub fn setting(&self, id: &str) -> Option<&SubMenu<'a>> {
        self.root_settings().find(|s| s.id == id)
    }

    fn first_choice(&self, id: &str) -> Option<&'a str> {
        self.setting(id).and_then(|s| chosen(s).first().copied())
    }

    fn partner_off(&self) -> bool {
        self.first_choice(PARTNER_ROW) == Some("Off")
    }

    fn drill(&self) -> &'a str {
        self.first_choice(DRILL_ROW).unwrap_or("Return")
    }

    fn feeds(&self) -> bool {
        self.drill() != "Return"
    }

    fn returns(&self) -> bool {
        self.drill() != "Feed Only"
    }

    /// A hit of the Return Moves page that plays (up to the first None) is a Grab: Throw Direction is its throw (TAIGA-1-US-46).
    fn grab_returns(&self) -> bool {
        self.returns()
            && RETURN_STEP_ROWS
                .iter()
                .map(|id| self.first_choice(id).unwrap_or("None"))
                .take_while(|m| *m != "None")
                .any(|m| m == "Grab")
    }

    /// A button of the Partner tab or of its pages: its title with its value ("Drill: Return"), and whether it has nothing to
    /// do in the current setup (drawn greyed, still opens). None for any other button: it shows its title as before.
    pub fn button_text(&self, s: &SubMenu) -> Option<(String, bool)> {
        let off = self.partner_off();
        let (value, unused) = match s.id {
            PARTNER_ROW => (value_text(s), false),
            DRILL_ROW => (value_text(s), off),
            RETURN_MOVES_GROUP => {
                let hits: Vec<&str> = RETURN_STEP_ROWS
                    .iter()
                    .map(|id| self.first_choice(id).unwrap_or("None"))
                    .take_while(|m| *m != "None")
                    .collect();
                let text = match hits.as_slice() {
                    [] => "None".to_string(),
                    [one] => one.to_string(),
                    [first, rest @ ..] => format!("{} +{}", first, rest.len()),
                };
                (text, off || !self.returns())
            }
            REACTION_GROUP => {
                let preset = self.first_choice(PRESET_ROW).unwrap_or("Custom");
                let text = if preset != "Custom" {
                    preset.to_string()
                } else {
                    let stim = self.setting(STIMULUS_ROW).map(chosen).unwrap_or_default();
                    let frames = self.setting(FRAMES_ROW).map(chosen).unwrap_or_default();
                    match (stim.as_slice(), frames.as_slice()) {
                        ([s], [f]) => format!("{}f, {}", f, s),
                        _ => "Mixed".to_string(),
                    }
                };
                (text, off || !self.returns())
            }
            GRAB_THROW_GROUP => {
                let throws = self.setting(THROW_ROW).map(chosen).unwrap_or_default();
                // Short: the button's text shrinks to fit (Switch 1: "Grab & Throw: Forward throw" was barely readable).
                let text = match throws.as_slice() {
                    [] => "Forward".to_string(),
                    [one] => one.to_string(),
                    many => format!("{} throws", many.len()),
                };
                (text, off || !(self.feeds() || self.grab_returns()))
            }
            REPS_GROUP => (self.first_choice("partner_takeover").unwrap_or("Save State").to_string(), off),
            // Nothing ticked throws Forward (`feeder`, `returns`): say so rather than "None" (Switch 1, 2026-11-28).
            THROW_ROW => {
                let text = if chosen(s).is_empty() { "Forward".to_string() } else { value_text(s) };
                (text, !(self.feeds() || self.grab_returns()))
            }
            "partner_pummels" | "partner_target_escape" | LINE_UP_ROW => (value_text(s), !self.feeds()),
            PRESET_ROW | STIMULUS_ROW | FRAMES_ROW | STRINGS_ROW => (value_text(s), !self.returns()),
            "partner_takeover" | "partner_auto_reset" | START_POSITION_ROW => (value_text(s), false),
            _ => return None,
        };
        Some((format!("{}: {}", s.title, value), unused))
    }

    /// A choice on a setting's page that can't do anything now (drawn greyed, still choosable): Jab in a Return Move list with
    /// Strings off (a jab return needs its string), or a Partner slot that isn't a CPU on your team (`partner_slots`).
    pub fn toggle_unused(&self, setting: &str, title: &str) -> bool {
        if return_step_of(setting).is_some() && title == "Jab" {
            return self.first_choice(STRINGS_ROW) != Some("On");
        }
        if setting == PARTNER_ROW {
            return match title {
                "P2" => !self.partner_slots[0].1,
                "P3" => !self.partner_slots[1].1,
                "P4" => !self.partner_slots[2].1,
                _ => false,
            };
        }
        false
    }

    /// A choice's label on its page, where it says more than its title: the Partner slots with who is there
    /// ("P3 · Zelda, your team"), and Auto with the one it plays. Filled in by the plugin (`partner_slots`, `partner_auto`).
    pub fn toggle_label(&self, setting: &str, title: &str) -> Option<String> {
        if setting != PARTNER_ROW {
            return None;
        }
        let slot = match title {
            "Auto" => return self.partner_auto.clone().map(|who| format!("Auto: {}", who)),
            "P2" => 0,
            "P3" => 1,
            "P4" => 2,
            _ => return None,
        };
        let text = &self.partner_slots[slot].0;
        (!text.is_empty()).then(|| format!("{} \u{b7} {}", title, text))
    }

    /// After a choice on the Reaction page: a preset sets Reacts To and After; changing either by hand picks Custom.
    pub(crate) fn after_reaction_choice(&mut self, setting: &str) {
        let Some(page) = self.groups.get_mut(REACTION_GROUP) else { return };
        match setting {
            PRESET_ROW => {
                let Some(preset) = page.submenus.iter().find(|s| s.id == PRESET_ROW).and_then(|s| chosen(s).first().copied())
                else {
                    return;
                };
                let Some(&(_, stim, frames)) = PRESETS.iter().find(|(name, ..)| *name == preset) else { return };
                for s in page.submenus.iter_mut().flatten() {
                    let want = match s.id {
                        STIMULUS_ROW => stim,
                        FRAMES_ROW => frames,
                        _ => continue,
                    };
                    for t in s.toggles.iter_mut().flatten() {
                        t.value = u8::from(t.title == want);
                    }
                }
            }
            STIMULUS_ROW | FRAMES_ROW => {
                if let Some(s) = page.submenus.iter_mut().flatten().find(|s| s.id == PRESET_ROW) {
                    for t in s.toggles.iter_mut().flatten() {
                        t.value = u8::from(t.title == "Custom");
                    }
                }
            }
            _ => {}
        }
    }

    /// The first time the menu opens in a boot, with a partner chosen (not Off): the Partner tab rather than the first
    /// profile tab (Mash Settings), as the audit found it opened every time.
    pub(crate) fn open_on_partner_tab(&mut self) {
        if self.opened_once {
            return;
        }
        self.opened_once = true;
        if self.partner_off() || self.setting(PARTNER_ROW).is_none() {
            return;
        }
        if let Some(i) = self.tabs.items.iter().position(|t| t.id == "partner") {
            self.editing_profile_idx = None;
            self.tabs.state.select(Some(i));
        }
    }
}
