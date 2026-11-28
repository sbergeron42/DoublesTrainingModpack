//! Runtime UI and SD persistence; the planner only needs `chosen_hits`.
use std::{collections::HashMap, fs, sync::Arc};
use training_mod_partner::{
    hit_choice::{button_summary, HitChoices, HIT_MENU_MOVES},
    hits::{HitMove, Hits, NamedHit},
    specials::{self, Special},
};
use training_mod_consts::{PartnerGrabFacing, MENU};
use training_mod_sync::*;
use training_mod_tui::{
    App, RuntimeSubMenu, StatefulTable, SubMenu, SubMenuType, Toggle, GRAB_FACING_ID,
    NX_SUBMENU_COLUMNS, NX_SUBMENU_ROWS,
};

const ROOT: &str = "sd:/ultimate/TrainingModpack/partner";
const CHOICES: &str = "sd:/ultimate/TrainingModpack/partner/hit_choice.txt";
static CHOSEN: LazyLock<RwLock<HitChoices>> = LazyLock::new(|| {
    RwLock::new(HitChoices::parse(
        &fs::read_to_string(CHOICES).unwrap_or_default(),
    ))
});
static HITS: LazyLock<RwLock<HashMap<i32, Arc<Hits>>>> =
    LazyLock::new(|| RwLock::new(HashMap::new()));

fn loaded_hits(kind: i32) -> Arc<Hits> {
    if let Some(hits) = lock_read(&HITS).get(&kind) {
        return hits.clone();
    }
    let mut cache = lock_write(&HITS);
    cache.entry(kind).or_insert_with(|| Arc::new(read_hits(kind))).clone()
}

/// A fighter's hits files (air and ground), uncached.
fn read_hits(kind: i32) -> Hits {
    let mut hits = Hits::default();
    for ext in ["hits", "ghits"] {
        if let Ok(text) = fs::read_to_string(format!("{ROOT}/hits/{kind}.{ext}")) {
            if let Ok(part) = Hits::parse(&text) {
                hits.windows.extend(part.windows);
                hits.hits.extend(part.hits);
                hits.unreachable.extend(part.unreachable);
            }
        }
    }
    hits
}

/// The old Fair / Bair Sweet Spot and Dair Meteor entries a settings file had chosen, as its rows were converted
/// (`training_mod_tui::migrate_menu`, TAIGA-1-US-45): for every fighter with a hits file, that hit chosen on the aerial's page for
/// that hit of Return Moves (`hit_choice::old_entry_hit`), where nothing is chosen there yet. So the partner plans the hit it did.
/// Saves the choices if any changed. Runs once, on the boot that converts the file (the hits files are read then, not kept).
pub fn carry_old_picks(picks: &[training_mod_tui::CarriedPick]) {
    if picks.is_empty() {
        return;
    }
    let mut changed = false;
    {
        let mut choices = lock_write(&CHOSEN);
        for kind in (0..=93).filter(|&k| training_mod_partner::hit_choice::known_kind(k)) {
            let hits = read_hits(kind);
            if hits.hits.is_empty() {
                continue;
            }
            for p in picks {
                let Some(mv) = HitMove::parse(p.aerial) else { continue };
                if !choices.get_at(kind, p.step, mv).is_empty() {
                    continue;
                }
                let meteor = p.pick == training_mod_tui::OldPick::Meteor;
                if let Some(name) = training_mod_partner::hit_choice::old_entry_hit(&hits, mv, meteor) {
                    choices.set_at(kind, p.step, mv, vec![name]);
                    changed = true;
                }
            }
        }
    }
    if changed {
        save();
    }
}

/// Empty means Auto. Stale names and hits with no reachable boxes are ignored. The choices of the hit of the Return Moves page the
/// next return is on (TAIGA-1-US-24, `sequence::choice_step`); none past the last hit with After Last Hit on Auto.
pub fn chosen_hits(kind: i32, mv: HitMove) -> Vec<NamedHit> {
    let step = super::sequence::choice_step();
    if step == 0 {
        return Vec::new();
    }
    let hits = loaded_hits(kind);
    let choices = lock_read(&CHOSEN);
    choices.resolve_at(kind, step, mv, &hits)
}

/// Zelda's fighter kind: her Specials are her own specials (TAIGA-1-US-41).
const ZELDA: i32 = 17;

/// The special Zelda plays for this move of the hit pages, if the partner is Zelda and the move is one of the four Specials.
fn zelda_special(kind: Option<i32>, mv: HitMove) -> Option<Special> {
    match (kind, mv) {
        (Some(ZELDA), HitMove::Ground(g)) => Special::of_slot(g),
        _ => None,
    }
}

/// The hits chosen on a Zelda Special's page for the hit of the Return Moves page the next return is on, as a bit per
/// `specials::hit_index` (`specials::with_wanted`): 0 for any (nothing chosen, Auto, or another fighter).
pub fn special_mask(kind: i32, special: Special) -> u32 {
    let step = super::sequence::choice_step();
    if kind != ZELDA || step == 0 {
        return 0;
    }
    let choices = lock_read(&CHOSEN);
    let chosen = choices.get_at(kind, step, HitMove::Ground(special.slot()));
    specials::hit_names(special)
        .iter()
        .enumerate()
        .filter(|(_, n)| chosen.iter().any(|c| c == *n))
        .fold(0, |mask, (i, _)| mask | 1 << i)
}

/// A chosen hit as the drill's result tells it: by its damage and the attack frames of its windows.
#[derive(Clone, Debug)]
pub struct Chosen {
    pub name: String,
    pub damage: (f32, f32),
    /// Its windows' first and last attack frames. Empty for a hit through holds or a "Full" one, whose last hit's frame moves
    /// with the hitlag before it: told by its damage alone.
    pub windows: Vec<(u32, u32)>,
    /// No other hit of the move deals damage it could be told from (`NamedHit::damage_range`'s `damage_clear`): the drill's result
    /// tells it by its damage alone, not its windows' attack frames (TAIGA-1-US-45). Zelda's Lightning Kick's window is its one
    /// frame 6: on MORTALITY (2026-11-28) all 8 of its hits (17.85% and 21%) were logged "Wrong hitbox: the late hit", the attack
    /// frame read at the hit outside that frame give or take one. The windows tell hits of one damage apart (Captain Falcon's up
    /// air: the knee and the Tipman's leg, both 9%).
    pub by_damage: bool,
    /// Its boxes, sorted (frame, id).
    pub pairs: Vec<(u32, u32)>,
    /// A "Full" hit's boxes before its last window (Captain Falcon's neutral air: the 4% kick): the planner plans through them as
    /// holds (`returns.rs` `with_choice`), and it lands only if one of them met the target first. Empty for the rest.
    pub full_early: Vec<(u32, u32)>,
}

/// The menu's choice for a move, for the planner (`returns.rs` `with_choice`): the chosen hits' boxes, sorted (frame, id) as
/// `plan::Move::chosen` wants them, and each chosen hit for the drill's result. A "Full" hit's damage is both hits' together,
/// so only its most counts. None: nothing chosen (Auto), or no chosen name is in the fighter's hits files.
pub fn chosen_boxes(kind: i32, mv: HitMove) -> Option<(Vec<(u32, u32)>, Vec<Chosen>)> {
    use training_mod_partner::hits::How;
    let named = chosen_hits(kind, mv);
    if named.is_empty() {
        return None;
    }
    let hits = loaded_hits(kind);
    let mut pairs: Vec<(u32, u32)> = named.iter().flat_map(|h| h.chosen(&hits)).collect();
    pairs.sort_unstable();
    pairs.dedup();
    if pairs.is_empty() {
        return None;
    }
    let chosen = named
        .iter()
        .map(|h| {
            let pairs = h.chosen(&hits);
            let last = hits.windows.iter().filter(|w| w.mv == h.mv && h.windows.contains(&w.index)).map(|w| w.from).max().unwrap_or(0);
            let by_damage = hits.of_move(h.mv).find(|x| x.name == h.name).map_or(false, |x| x.damage_range(&hits).damage_clear);
            Chosen {
                name: h.name.clone(),
                damage: (if h.how == How::Full { 0.0 } else { h.damage.0 }, h.damage.1),
                by_damage,
                windows: if h.how == How::Alone {
                    hits.windows.iter().filter(|w| w.mv == h.mv && h.windows.contains(&w.index)).map(|w| (w.from, w.to)).collect()
                } else {
                    Vec::new()
                },
                full_early: if h.how == How::Full { pairs.iter().copied().filter(|&(f, _)| f < last).collect() } else { Vec::new() },
                pairs,
            }
        })
        .collect();
    Some((pairs, chosen))
}

/// The current Partner row, including edits made before the menu closes.
fn partner_kind(app: &App) -> Option<i32> {
    let row = app
        .tabs
        .iter()
        .find(|t| t.id == "partner")?
        .submenus
        .iter()
        .find(|s| s.id == "partner")?;
    let entry = row.toggles.iter().position(|t| t.value != 0)?;
    if !(1..=3).contains(&entry) || !app.cpu_is_active[entry - 1] {
        return None;
    }
    use training_mod_consts::FighterId;
    let id = [
        FighterId::Player,
        FighterId::CPU,
        FighterId::CPU2,
        FighterId::CPU3,
    ][entry];
    let boma = crate::common::try_get_module_accessor(id)?;
    if boma.is_null() {
        return None;
    }
    Some(unsafe { smash::app::utility::get_kind(&mut *boma) })
}

/// Grab's facing (TAIGA-1-US-9), as set on Grab's own page: the planner's (`returns.rs` `watch_ground`) and the saved menu's
/// (`common::menu`). Neither on the page (a reset clears both) is Facing Toward.
pub fn grab_facing() -> PartnerGrabFacing {
    match read_with(&MENU, |m| m.partner_grab_facing) {
        PartnerGrabFacing::AWAY => PartnerGrabFacing::AWAY,
        _ => PartnerGrabFacing::TOWARD,
    }
}

const GRAB_FACINGS: [(PartnerGrabFacing, &str); 2] =
    [(PartnerGrabFacing::TOWARD, "Facing Toward"), (PartnerGrabFacing::AWAY, "Facing Away")];

/// Grab's own page (X on Grab in the Return Move row): one of Facing Toward and Facing Away. Not per fighter, so it's there
/// without a partner too.
fn grab_facing_page(app: &mut App<'static>) {
    let facing = grab_facing();
    let mut data = RuntimeSubMenu::default();
    let toggles = GRAB_FACINGS
        .iter()
        .map(|&(f, name)| {
            data.names.push(name.to_string());
            data.labels.push(name.to_string());
            Toggle { title: "", value: u8::from(f == facing), max: 1 }
        })
        .collect();
    data.summary = GRAB_FACINGS.iter().find(|(f, _)| *f == facing).map_or("Facing Toward", |(_, n)| n).to_string();
    app.hit_children.insert(GRAB_FACING_ID, SubMenu {
        title: "Grab",
        id: GRAB_FACING_ID,
        help_text: "Grab: which way the partner faces you as it grabs. Facing Toward: it throws forward to you. Facing Away: it\n\
                    throws backward to you. It stands, dashes or pivots to grab facing that way. A: choose. B: return to Return Move.",
        submenu_type: SubMenuType::ToggleSingle,
        toggles: StatefulTable::with_items(NX_SUBMENU_ROWS, NX_SUBMENU_COLUMNS, toggles),
        slider: None,
    });
    app.runtime_submenus.insert(GRAB_FACING_ID, data);
}

/// Grab's page into the menu: the planner reads it at once, and closing the menu saves it.
fn capture_grab_facing(app: &mut App<'static>) {
    let Some(page) = app.hit_children.get(GRAB_FACING_ID) else { return };
    let on = page.toggles.iter().position(|t| t.value != 0);
    let facing = on.and_then(|i| GRAB_FACINGS.get(i)).map_or(PartnerGrabFacing::TOWARD, |(f, _)| *f);
    lock_write(&MENU).partner_grab_facing = facing;
    if let Some(data) = app.runtime_submenus.get_mut(GRAB_FACING_ID) {
        data.summary = GRAB_FACINGS.iter().find(|(f, _)| *f == facing).map_or("Facing Toward", |(_, n)| n).to_string();
    }
}

/// Called on opening and after inputs. Rebuild only if the partner fighter changes, or another hit of the Return Moves page opens its
/// list of moves (TAIGA-1-US-24): the moves' own pages then hold that hit's choices (`App::hit_step`).
pub fn refresh(app: &mut App<'static>, force: bool) {
    let kind = partner_kind(app);
    let step = app.open_return_step().unwrap_or(app.hit_step);
    if !force && kind == app.runtime_partner_kind && step == app.hit_step {
        return;
    }
    app.hit_step = step;
    if app.active_hit_child.take().is_some() && app.page != training_mod_tui::AppPage::CLOSE {
        app.page = training_mod_tui::AppPage::TOGGLE;
    }
    app.runtime_partner_kind = kind;
    app.runtime_submenus.clear();
    app.hit_children.clear();
    grab_facing_page(app);
    let hits = kind.map(loaded_hits).unwrap_or_default();
    let choices = lock_read(&CHOSEN);
    for cell in HIT_MENU_MOVES {
        // (name, label) of each hit the page lists: Zelda's Specials list her special's (TAIGA-1-US-41), the rest the hits files'.
        let named: Vec<(String, String)> = match zelda_special(kind, cell.mv) {
            Some(sp) => specials::hit_names(sp)
                .iter()
                .enumerate()
                .map(|(i, n)| {
                    let label = specials::hit_damage(sp, i).map_or(n.to_string(), |d| format!("{} {}%", n, d));
                    (n.to_string(), label)
                })
                .collect(),
            None => hits
                .of_move(cell.mv)
                .filter(|h| !h.chosen(&hits).is_empty())
                .map(|h| {
                    let damage = if h.damage.0 == h.damage.1 {
                        format!("{}%", h.damage.0)
                    } else {
                        format!("{}-{}%", h.damage.0, h.damage.1)
                    };
                    let detailed = format!("{} {} {}", h.name, damage, h.does);
                    let label = if detailed.chars().count() <= 38 {
                        detailed
                    } else {
                        format!("{} {}", h.name, damage)
                    };
                    (h.name.clone(), label)
                })
                .collect(),
        };
        let selected = kind.map(|k| choices.get_at(k, step, cell.mv)).unwrap_or(&[]);
        let mut data = RuntimeSubMenu::default();
        let toggles: Vec<_> = named
            .iter()
            .map(|(name, label)| {
                data.names.push(name.clone());
                data.labels.push(label.clone());
                Toggle {
                    title: "",
                    value: u8::from(selected.contains(name)),
                    max: 1,
                }
            })
            .collect();
        // Never silently truncate a move's choices to the grid size.
        data.disabled =
            toggles.is_empty() || toggles.len() > NX_SUBMENU_ROWS * NX_SUBMENU_COLUMNS;
        let selected: Vec<_> = named
            .iter()
            .filter(|(name, _)| selected.contains(name))
            .map(|(name, _)| name.clone())
            .collect();
        data.summary = if data.disabled {
            "-".into()
        } else {
            button_summary(&selected)
        };
        app.hit_children.insert(cell.id, SubMenu {
            title: cell.title, id: cell.id,
            help_text: if kind.is_none() {
                "Start a match with a partner first. B: return to Return Move."
            } else if data.disabled {
                "No selectable hits available for this move. B: return to Return Move."
            } else {
                "A: toggle a hit. Nothing selected = Auto (all hits). B: return to the moves. For this hit of Return Moves, per fighter."
            },
            submenu_type: SubMenuType::ToggleMultiple,
            toggles: if data.disabled { StatefulTable::new(NX_SUBMENU_ROWS, NX_SUBMENU_COLUMNS) }
                else { StatefulTable::with_items(NX_SUBMENU_ROWS, NX_SUBMENU_COLUMNS, toggles) },
            slider: None,
        });
        app.runtime_submenus.insert(cell.id, data);

    }
}

/// Keep the planner's in-memory choices and summaries current; no SD write per input.
pub fn capture(app: &mut App<'static>) {
    capture_grab_facing(app);
    let kind = match app.runtime_partner_kind {
        Some(k) => k,
        None => return,
    };
    let step = app.hit_step;
    let mut choices = lock_write(&CHOSEN);

    for submenu in app.hit_children.values() {
        let data = match app.runtime_submenus.get_mut(submenu.id) {
            Some(d) if !d.disabled => d,
            _ => continue,
        };
        let cell = match HIT_MENU_MOVES.iter().find(|c| c.id == submenu.id) {
            Some(c) => c,
            None => continue,
        };
        let names: Vec<_> = submenu
            .toggles
            .iter()
            .zip(&data.names)
            .filter(|(t, _)| t.value != 0)
            .map(|(_, n)| n.clone())
            .collect();
        data.summary = button_summary(&names);
        choices.set_at(kind, step, cell.mv, names);
    }
}

pub fn save() {
    // The choices as they are now; the SD card writes on the io worker, off the game's main thread (TAIGA-1-US-25: four or five
    // file operations at every mod menu close).
    let text = lock_read(&CHOSEN).to_string();
    crate::common::io_worker::run(move || write_choices(text));
}

fn write_choices(text: String) {
    // Best effort, with a temporary file so an interrupted write preserves the old file. The Switch's file system doesn't let a
    // rename replace an existing file (Switch 1, 2026-11-20: the second save left hit_choice.txt.tmp beside the old choices),
    // so the old file goes first, and a direct write is the last resort.
    let _ = fs::create_dir_all(ROOT);
    let temp = format!("{CHOICES}.tmp");
    if fs::write(&temp, &text).is_err() {
        return;
    }
    if fs::rename(&temp, CHOICES).is_ok() {
        return;
    }
    let _ = fs::remove_file(CHOICES);
    if fs::rename(&temp, CHOICES).is_err() {
        let _ = fs::write(CHOICES, &text);
        let _ = fs::remove_file(&temp);
    }
}
