//! The Battle Arena lobby's Team Training line (TAIGA-1-US-286): a small label over the ring that says whether this Arena can
//! start Team Training now, or the first thing missing. The answer is `arena_probe::room_status`, the same one the
//! character select's CPU panel and the match gate use.
//!
//! It is drawn by the game, as one of the lobby's own labels: `inject` adds the panes to the lobby's layout archive as it
//! loads (arena_lobby_layout), and `draw` sets the text when the answer changes. No imgui. The lobby's layout is drawn only
//! in an Arena's lobby, so the line can't show in a match or anywhere else. Off with Doubles Settings > Arena Lobby Status.
//!
//! With jugeeya's Training Modpack on the same card his layout hook runs in the lobby instead of ours, so there are no
//! panes and no line (TAIGA-1-US-273 is about the two together online).
use core::sync::atomic::{AtomicU32, AtomicUsize, Ordering};
use skyline::nn::ui2d::Pane;
use super::arena_lobby_layout as layout;
use crate::arena_probe::{record, room_status, status::Room};
use crate::common::text_box::SmashTextBox;
use crate::common::MENU;
use crate::training::ui::pane_guard::SmashPane;
use training_mod_consts::OnOff;
use training_mod_sync::*;

/// The layout root whose panes are known, its line and the line's text (0 none), and what the text says now.
static ROOT: AtomicUsize = AtomicUsize::new(0);
static LINE: AtomicUsize = AtomicUsize::new(0);
static TEXT: AtomicUsize = AtomicUsize::new(0);
static SHOWN: AtomicU32 = AtomicU32::new(u32::MAX);

/// A layout archive is about to be loaded: adds the line's panes if it's the lobby's. True when it was the lobby's.
/// Logs op 230 (slot: patched).
pub unsafe fn inject(ctx: &mut skyline::hooks::InlineCtx) -> bool {
    let (data, size) = (ctx.registers[21].x() as *mut u8, ctx.registers[1].x() as usize);
    if data.is_null() || size < 0x20 { return false; }
    let archive = core::slice::from_raw_parts_mut(data, size);
    if !layout::is_lobby(archive) { return false; }
    ROOT.store(0, Ordering::Relaxed);
    let done = layout::patch(archive);
    record(230, done as u32, [size as u64, 0, 0, 0, 0, 0, 0, 0]);
    true
}

/// What the line says, and its color.
fn line(room: Room) -> (String, [u8; 4]) {
    const READY: [u8; 4] = [120, 255, 130, 255];
    const WAIT: [u8; 4] = [255, 255, 255, 255];
    const MISSING: [u8; 4] = [255, 205, 90, 255];
    let (text, color) = match room {
        Room::Ready { .. } => ("\u{2713} Team Training ready: pick the same color", READY),
        Room::Connecting => ("Team Training: connecting...", WAIT),
        Room::Alone => ("Team Training: waiting for a second player", WAIT),
        Room::TooMany(n) => return (format!("Team Training: {} players here (needs 2)", n), MISSING),
        Room::NotTeamBattle => ("Team Training: Arena format isn't Team Battle", MISSING),
        Room::NoMod => ("Team Training: other player doesn't have the mod", MISSING),
        Room::OtherVersion => ("Team Training: other player's mod version differs", MISSING),
        Room::OldSeats => ("Other player must update the mod (or use a new Arena)", MISSING),
        Room::NoManager => ("Team Training: pia-manager 2.0.0 is missing", MISSING),
        Room::WrongManager => ("Team Training: needs pia-manager 2.0.0", MISSING),
        Room::NoChannel => ("Team Training: pia-manager is in use", MISSING),
    };
    (text.to_string(), color)
}
/// One number per answer, for the log and to see a change.
fn code(room: Room) -> u32 {
    match room {
        Room::Ready { own_cpu } => 1 + own_cpu as u32,
        Room::Connecting => 3,
        Room::Alone => 4,
        Room::NotTeamBattle => 5,
        Room::NoMod => 6,
        Room::OtherVersion => 7,
        Room::OldSeats => 8,
        Room::NoManager => 9,
        Room::WrongManager => 10,
        Room::NoChannel => 11,
        Room::TooMany(n) => 0x100 | n,
    }
}

/// Draw hook, for the lobby's layout ("online_buddy"). Logs op 231 (slot: the answer's `code`).
pub unsafe fn draw(root: &mut Pane) {
    let at = root as *mut Pane as usize;
    if ROOT.swap(at, Ordering::Relaxed) != at {
        let pane = |p: Option<&mut Pane>| p.map_or(0, |p| p as *mut Pane as usize);
        let line = pane(root.find_pane_by_name_recursive(layout::ROOT));
        TEXT.store(pane(root.find_pane_by_name_recursive(layout::TEXT)), Ordering::Relaxed);
        LINE.store(line, Ordering::Relaxed);
        SHOWN.store(u32::MAX, Ordering::Relaxed);
    }
    let (pane, text) = (LINE.load(Ordering::Relaxed), TEXT.load(Ordering::Relaxed));
    if pane == 0 || text == 0 { return; }
    let on = read_with(&MENU, |m| m.arena_lobby_status) == OnOff::ON;
    (*(pane as *mut Pane)).set_visible(on);
    if !on { return; }
    let room = room_status();
    let code = code(room);
    if SHOWN.swap(code, Ordering::Relaxed) == code { return; }
    let (words, [r, g, b, a]) = line(room);
    let text = (*(text as *mut Pane)).as_textbox();
    text.set_text_string(&words);
    text.set_color(r, g, b, a);
    record(231, code, [0; 8]);
}
