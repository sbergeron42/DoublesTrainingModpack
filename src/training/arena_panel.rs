//! The Arena character select's CPU panel (TAIGA-1-US-186, #84; replaces #82's ZR "CPU pick" mode).
//!
//! Only in a Team Battle Arena where both consoles run the mod and the handshake has agreed, with exactly two consoles
//! (`arena_probe::arena_select_own_cpu`); everywhere else the select is vanilla and nothing here runs.
//!
//! There the select gets a second panel the game's own way, as offline Team Training does: the setup is asked for two
//! slots (mode_params +0x0C), the second panel is turned into a CPU with the game's panel toggle (state_toggle), and the
//! layout runs once with two panels shown, in Smash's layout mode (online's mode 0x13 skips the positioning, as
//! Training's 0xB does). The game then draws the CPU panel and the CPU token, and the player's hand picks the CPU token
//! up and places it as offline. Measured on 13.0.5 hardware (ticket research, 2026-12-08): the CPU panel's choice stays in
//! the panel object (+0x200 ui_chara hash40, +0x210 costume); the game writes nothing of it into match-setup slots,
//! `main+0x5309648`, `0x5307190` or the room records, and + (Ready to Fight) confirms only the player's own fighter.
//!
//! The fighter on the CPU panel is this console's own CPU (CPU 1 for the console with the lower mesh index, CPU 2 for
//! the other, as in #82): it goes into the mod menu's CPU rows (#81's rows) and from there into the handshake hello,
//! which is how it reaches the other console. Fighters #81 doesn't offer (Pokemon Trainer, the Miis) show "Not for CPUs"
//! in the select's title. DLC fighters are offered since TAIGA-1-US-189: this grid shows only fighters this console owns.
//!
//! The CPU panel is locked against a controller (panel+0x1C0 = 0), and the game's join and toggle on it are refused
//! (`refuse`): with two slots the online select offers "Add Members" (a second local player), which must never turn the
//! CPU panel into a second member of the room.
//!
//! Team Training select (TAIGA-1-US-197): the CPU panel shows only after X turns it on, so by default the select looks like
//! the plain one. X again hides it. It only hides: the CPUs play with their last picks either way. The choice is this
//! console's own and lasts until the game closes (each console shows only its own CPU panel, so the other console's
//! screen never changes with it). The title reads "Team Training" while the panel shows. The second panel is guarded
//! (`refuse`) from the first frame either way.
use core::sync::atomic::{AtomicBool, AtomicU32, AtomicU64, AtomicUsize, Ordering};
use std::sync::Mutex;
use skyline::nn::ui2d::Pane;
use crate::common::text_box::SmashTextBox;
use crate::arena_probe::record;

const OFFSET_STATE_TOGGLE: usize = 0x1A1DBF0;
/// The panel's fighter setter (13.0.5 main+0x1A029B0: panel, ui_chara hash40, shown hash40, costume): writes +0x200,
/// +0x208 and +0x210 and redraws the panel's render, name and costume. The toggle calls it only when +0x200 is empty.
const OFFSET_SET_CHARA: usize = 0x1A029B0;
/// hash40 values in the select carry this tag in the top byte.
const HASH_TAG: u64 = 0xc1 << 56;
const HASH: u64 = 0xff_ffff_ffff;
/// Online's select mode (scene+0x16C) and Smash's, whose layout positions the panels.
const MODE_ONLINE: u32 = 0x13;
const MODE_SMASH: u32 = 0x6;
/// Frames the CPU panel's fighter must hold before it counts: the hand carrying the CPU token previews every fighter it
/// passes over.
const STABLE: u32 = 20;

/// The select was set up with two slots (the gate held at setup).
static EXPAND: AtomicBool = AtomicBool::new(false);
/// This console's own CPU (0 = CPU 1, 1 = CPU 2), as the gate gave it at setup.
static OWN: AtomicU32 = AtomicU32::new(0);
static SCENE: AtomicUsize = AtomicUsize::new(0);
/// 0 waiting for the panels, 1 CPU panel shown, 2 hidden (Team Training select off).
static STEP: AtomicU32 = AtomicU32::new(0);
static WAITED: AtomicU32 = AtomicU32::new(0);
/// The CPU panel while it shows (0 none) and whether the mod's own toggle is running.
static CPU_PANEL: AtomicUsize = AtomicUsize::new(0);
/// The second panel, guarded against the game's join and toggle whether the CPU panel shows or not (0 none).
static GUARDED: AtomicUsize = AtomicUsize::new(0);
/// Team Training select: the CPU panel shows (X switches it; off when the game starts). TAIGA-1-US-197.
static TEAM_SELECT: AtomicBool = AtomicBool::new(false);
/// X as last read, for its press.
static X_HELD: AtomicBool = AtomicBool::new(true);
static OWN_TOGGLE: AtomicBool = AtomicBool::new(false);
/// The CPU panel's fighter and costume (hash | costume << 40): as last seen, how long it has held, and as last taken.
static SEEN: AtomicU64 = AtomicU64::new(0);
static HELD: AtomicU32 = AtomicU32::new(0);
static TAKEN: AtomicU64 = AtomicU64::new(0);
/// What the title shows: 0 the game's own text ("Team Training" while the CPU panel shows), 2 "Not for CPUs".
static STATUS: AtomicU32 = AtomicU32::new(0);
/// The menu has a pick not saved to the file yet.
static UNSAVED: AtomicBool = AtomicBool::new(false);
/// The game's pick copies as last logged (op 159).
static COPIES: [AtomicU64; 6] = [AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0),
    AtomicU64::new(0), AtomicU64::new(0)];

fn text() -> usize { unsafe { skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize } }
unsafe fn r64(a: usize) -> u64 { core::ptr::read_volatile(a as *const u64) }
unsafe fn r32(a: usize) -> u32 { core::ptr::read_volatile(a as *const u32) }
unsafe fn r8(a: usize) -> u8 { core::ptr::read_volatile(a as *const u8) }

/// The fighter number (1 + index into ARENA_CPU_FIGHTERS) for a ui_chara hash40; None when it's not offered.
fn fighter_of(ui: u64) -> Option<u8> {
    static HASHES: std::sync::OnceLock<Vec<u64>> = std::sync::OnceLock::new();
    let hashes = HASHES.get_or_init(|| training_mod_consts::ARENA_CPU_FIGHTERS.iter()
        .map(|n| smash::hash40(&format!("ui_chara_{}", n)) & HASH).collect());
    hashes.iter().position(|h| *h == ui & HASH).map(|i| i as u8 + 1)
}
/// No fighter on the panel: none (token over nothing) or Random.
fn no_fighter(ui: u64) -> bool {
    static RANDOM: std::sync::OnceLock<u64> = std::sync::OnceLock::new();
    let ui = ui & HASH;
    ui == 0 || ui == HASH || ui == *RANDOM.get_or_init(|| smash::hash40("ui_chara_random") & HASH)
}

/// Any select's setup (css_setup_hook, first thing): the old CPU panel is gone; saves a pick the last select left.
pub fn reset() {
    CPU_PANEL.store(0, Ordering::Relaxed);
    GUARDED.store(0, Ordering::Relaxed);
    EXPAND.store(false, Ordering::Relaxed);
    end(1);
}

/// css_setup of a select that isn't Training's, before the game runs it, while a modded peer is connected: asks for two
/// slots when the gate holds. Logs op 156 (slot: own CPU or 0xff; v0..: mode_params).
pub unsafe fn setup(mode_params: *mut u8) {
    SCENE.store(0, Ordering::Relaxed);
    STEP.store(0, Ordering::Relaxed);
    WAITED.store(0, Ordering::Relaxed);
    X_HELD.store(true, Ordering::Relaxed);
    let p = mode_params as usize;
    let gate = crate::arena_probe::arena_select_own_cpu();
    record(156, gate.map_or(0xff, |c| c as u32), [r64(p), r64(p + 8), 0, 0, 0, 0, 0, 0]);
    let Some(own) = gate else { return };
    if r32(p) != MODE_ONLINE || r32(p + 0xC) != 1 { return; }
    OWN.store(own as u32, Ordering::Relaxed);
    EXPAND.store(true, Ordering::Relaxed);
    core::ptr::write_volatile((p + 0xC) as *mut u32, 2);
}
pub fn expanding() -> bool { EXPAND.load(Ordering::Relaxed) }

unsafe fn panels(scene: usize) -> (usize, usize) {
    let start = r64(scene + 0x250) as usize;
    let end = r64(scene + 0x258) as usize;
    if start == 0 || end <= start { (0, 0) } else { (start, (end - start) / 0x10) }
}
unsafe fn ready(panel: usize) -> bool {
    let ui = if panel == 0 { 0 } else { r64(panel + 0x5E8) as usize };
    ui != 0 && r64(ui + 0x178) != 0
}

/// Each update of a non-Training select (css_scene_update_hook, MainThread), after the game's update.
pub unsafe fn update(scene: usize) {
    if !EXPAND.load(Ordering::Relaxed) { return; }
    if SCENE.swap(scene, Ordering::Relaxed) != scene { STEP.store(0, Ordering::Relaxed); WAITED.store(0, Ordering::Relaxed); }
    let (vec, n) = panels(scene);
    if n < 2 { return; }
    let p1 = r64(vec + 0x18) as usize;
    // X's press (any of this console's controllers): read every frame so a press held into the select doesn't count.
    let x = super::doubles::hid_buttons() & super::doubles::HID_BUTTON_X != 0;
    let pressed = x && !X_HELD.swap(x, Ordering::Relaxed);
    if !x { X_HELD.store(false, Ordering::Relaxed); }
    let step = STEP.load(Ordering::Relaxed);
    if step == 0 {
        if !ready(p1) {
            if WAITED.fetch_add(1, Ordering::Relaxed) == 300 { record(157, 0, [n as u64, p1 as u64, 0, 0, 0, 0, 0, 0]); }
            return;
        }
        GUARDED.store(p1, Ordering::Relaxed);
        let empty = r32(p1 + 0x1F8);
        if TEAM_SELECT.load(Ordering::Relaxed) { show(scene, vec, p1); STEP.store(1, Ordering::Relaxed); }
        else { STEP.store(2, Ordering::Relaxed); }
        record(164, 0, [TEAM_SELECT.load(Ordering::Relaxed) as u64, empty as u64, r32(scene + 0x160) as u64, r32(scene + 0x180) as u64, 0, 0, 0, 0]);
        return;
    }
    if pressed {
        let on = !TEAM_SELECT.load(Ordering::Relaxed);
        TEAM_SELECT.store(on, Ordering::Relaxed);
        if on { show(scene, vec, p1); STEP.store(1, Ordering::Relaxed); }
        else { hide(scene, p1); STEP.store(2, Ordering::Relaxed); }
        record(164, 1, [on as u64, r32(scene + 0x160) as u64, r32(p1 + 0x1F8) as u64, r8(p1 + 0x1C0) as u64, 0, 0, 0, 0]);
        return;
    }
    if step != 1 || CPU_PANEL.load(Ordering::Relaxed) != p1 { return; }
    // The CPU panel's level (panel +0x211, 1-9, as offline's CSS panels; TAIGA-1-US-214): the match would otherwise give
    // the CPU level 1 (the user's VTM6: Lv. 3 picked, Lv. 1 in practice).
    let level = r8(p1 + 0x211);
    let own = OWN.load(Ordering::Relaxed) as usize;
    if (1..=9).contains(&level) && super::arena_menu::cpu_level(own) != level {
        super::arena::set_cpu_level(own, level);
        record(178, own as u32, [level as u64, 0, 0, 0, 0, 0, 0, 0]);
    }
    // The CPU panel's fighter: taken once it has held STABLE frames.
    let now = (r64(p1 + 0x200) & HASH) | ((r8(p1 + 0x210) & 7) as u64) << 40;
    if SEEN.swap(now, Ordering::Relaxed) != now { HELD.store(0, Ordering::Relaxed); }
    let held = HELD.fetch_add(1, Ordering::Relaxed) + 1;
    if held == STABLE && TAKEN.swap(now, Ordering::Relaxed) != now {
        let cpu = OWN.load(Ordering::Relaxed) as usize;
        let costume = (now >> 40) as u8;
        if no_fighter(now) {
            STATUS.store(0, Ordering::Relaxed);
            record(153, cpu as u32, [now, 0, costume as u64, 2, 0, 0, 0, 0]);
        } else if let Some(fighter) = fighter_of(now) {
            super::arena::set_cpu_pick(cpu, fighter, costume);
            UNSAVED.store(true, Ordering::Relaxed);
            STATUS.store(0, Ordering::Relaxed);
            record(153, cpu as u32, [now, fighter as u64, costume as u64, 1, 0, 0, 0, 0]);
        } else {
            STATUS.store(2, Ordering::Relaxed);
            record(153, cpu as u32, [now, 0, costume as u64, 0, 0, 0, 0, 0]);
        }
    }
    // The game's own pick copies, logged on change (op 159): slot 0 and slot 1 (hash | costume << 40), the select's
    // 0x5309648, the own pick 0x5306f68 and its 0x5307190 copy. The CPU panel's fighter must never show up here.
    let t = text();
    let slot = |s: usize| (r64(t + 0x5308770 + s * 0x1c8 + 0x38) & HASH) | (r8(t + 0x5308770 + s * 0x1c8 + 0x48) as u64) << 40;
    let copies = [slot(0), slot(1), r64(t + 0x5309648) & HASH, r64(t + 0x5306f68) & HASH, r64(t + 0x5307190) & HASH, now];
    let mut changed = false;
    for i in 0..6 { if COPIES[i].swap(copies[i], Ordering::Relaxed) != copies[i] { changed = true; } }
    if changed { record(159, 0, [copies[0], copies[1], copies[2], copies[3], copies[4], copies[5], 0, 0]); }
}

/// Turns the second panel into a CPU and shows it. Logs op 161 (slot: layout found; v0 shown, v1 mode, v2 panel type,
/// v3 panel fighter, v4 controller lock byte).
unsafe fn show(scene: usize, vec: usize, p1: usize) {
    type StateToggleFn = unsafe extern "C" fn(*mut u8, *mut u8, u32);
    let toggle: StateToggleFn = core::mem::transmute(text() + OFFSET_STATE_TOGGLE);
    // The saved pick onto the panel before it becomes a CPU (TAIGA-1-US-212): the toggle places the CPU token from
    // +0x200/+0x210, so it opens on the remembered fighter instead of None. The toggle loads the panel's render only for
    // an empty +0x200, so the game's fighter setter runs right after it (13.0.5 hardware, 583d896: token on the fighter,
    // panel grey and nameless without it).
    let picks = super::arena::cpu_picks();
    let own = OWN.load(Ordering::Relaxed) as usize & 1;
    let (fighter, costume) = (picks[own * 2], picks[own * 2 + 1] & 7);
    let names = &training_mod_consts::ARENA_CPU_FIGHTERS;
    let ui = if fighter >= 1 && (fighter as usize) <= names.len() {
        let ui = HASH_TAG | (smash::hash40(&format!("ui_chara_{}", names[fighter as usize - 1])) & HASH);
        core::ptr::write_volatile((p1 + 0x200) as *mut u64, ui);
        core::ptr::write_volatile((p1 + 0x210) as *mut u8, costume);
        ui
    } else { 0 };
    let restored = ui != 0;
    OWN_TOGGLE.store(true, Ordering::Relaxed);
    toggle(scene as *mut u8, (vec + 0x10) as *mut u8, 1);
    OWN_TOGGLE.store(false, Ordering::Relaxed);
    if restored && r32(p1 + 0x1F8) == 1 {
        type SetCharaFn = unsafe extern "C" fn(*mut u8, u64, u64, i32);
        let set_chara: SetCharaFn = core::mem::transmute(text() + OFFSET_SET_CHARA);
        set_chara(p1 as *mut u8, ui, ui, costume as i32);
    }
    CPU_PANEL.store(p1, Ordering::Relaxed);
    SEEN.store(0, Ordering::Relaxed);
    TAKEN.store(r64(p1 + 0x200) & HASH, Ordering::Relaxed);
    HELD.store(0, Ordering::Relaxed);
    let orig = super::doubles::panel_layout_original();
    if orig != 0 {
        type LayoutFn = unsafe extern "C" fn(*mut u8, u32, u32);
        let layout: LayoutFn = core::mem::transmute(orig);
        core::ptr::write_volatile((scene + 0x160) as *mut u32, 2);
        core::ptr::write_volatile((scene + 0x16C) as *mut u32, MODE_SMASH);
        layout(scene as *mut u8, 1, 1);
        core::ptr::write_volatile((scene + 0x16C) as *mut u32, MODE_ONLINE);
    }
    core::ptr::write_volatile((p1 + 0x1C0) as *mut u8, 0);
    record(161, (orig != 0) as u32, [r32(scene + 0x160) as u64, r32(scene + 0x16C) as u64, r32(p1 + 0x1F8) as u64,
        r64(p1 + 0x200) & HASH, r8(p1 + 0x1C0) as u64, OWN.load(Ordering::Relaxed) as u64, restored as u64,
        fighter as u64 | (costume as u64) << 8]);
}

/// Hides the CPU panel (Team Training select off): the layout shows one panel again, in Smash's layout mode, which tears
/// the CPU panel's hand and token down as offline Training's Team-to-Solo does. The panel stays guarded.
///
/// TAIGA-1-US-212: the layout runs with the select's max player count (scene+0x180) at 1. In Smash's layout mode, one
/// panel shown and a max of 2 (the two slots `setup` asked for) makes the layout play "controller_entry_on" (a Joy-Con
/// "press to join" icon) and "headcount_on" (online's add-member tab): that was the ghost left after Team Training was
/// turned off. With a max under 2 it plays "controller_entry_off" and "headcount_off", the select's state before the
/// first show (online's mode skips both). The count goes back to 2 right after.
/// Logs op 165 (slot: max players before; v0 panel type before, v1 after, v2 panels shown, v3 max after).
unsafe fn hide(scene: usize, p1: usize) {
    CPU_PANEL.store(0, Ordering::Relaxed);
    STATUS.store(0, Ordering::Relaxed);
    let before = r32(p1 + 0x1F8);
    let max = r32(scene + 0x180);
    let orig = super::doubles::panel_layout_original();
    if orig != 0 {
        type LayoutFn = unsafe extern "C" fn(*mut u8, u32, u32);
        let layout: LayoutFn = core::mem::transmute(orig);
        let old = r32(scene + 0x160);
        OWN_TOGGLE.store(true, Ordering::Relaxed);
        core::ptr::write_volatile((scene + 0x160) as *mut u32, 1);
        core::ptr::write_volatile((scene + 0x180) as *mut u32, 1);
        core::ptr::write_volatile((scene + 0x16C) as *mut u32, MODE_SMASH);
        layout(scene as *mut u8, old, 1);
        core::ptr::write_volatile((scene + 0x16C) as *mut u32, MODE_ONLINE);
        core::ptr::write_volatile((scene + 0x180) as *mut u32, max);
        OWN_TOGGLE.store(false, Ordering::Relaxed);
    }
    core::ptr::write_volatile((p1 + 0x1C0) as *mut u8, 0);
    record(165, max, [before as u64, r32(p1 + 0x1F8) as u64, r32(scene + 0x160) as u64, r32(scene + 0x180) as u64, 0, 0, 0, 0]);
}

/// The select's panel toggle (state_toggle) and human join (make_panel_human): refused on the second panel, except the
/// mod's own toggle. Logs op 163 (slot: refused; v0 0 toggle / 1 join, v1 new type or join argument).
pub unsafe fn refuse(entry: *const u8, what: u32, kind: u32) -> bool {
    let cpu = GUARDED.load(Ordering::Relaxed);
    if cpu == 0 || entry.is_null() || OWN_TOGGLE.load(Ordering::Relaxed) { return false; }
    let hit = r64(entry as usize + 8) as usize == cpu;
    record(163, hit as u32, [what as u64, kind as u64, 0, 0, 0, 0, 0, 0]);
    hit
}

/// The select is over (a new select, or the lobby's layout drawn): saves the pick. Logs op 154 (v0 why: 1 new select,
/// 3 lobby; v1 saved).
fn end(why: u32) {
    if STEP.swap(0, Ordering::Relaxed) == 0 && !UNSAVED.load(Ordering::Relaxed) { return; }
    CPU_PANEL.store(0, Ordering::Relaxed);
    GUARDED.store(0, Ordering::Relaxed);
    STATUS.store(0, Ordering::Relaxed);
    let saved = UNSAVED.swap(false, Ordering::Relaxed);
    if saved { super::arena::save_menu(); }
    record(154, OWN.load(Ordering::Relaxed), [why as u64, saved as u64, TAKEN.load(Ordering::Relaxed), 0, 0, 0, 0, 0]);
}

/// The title while the CPU panel shows, as offline Training's Team select.
const TEAM_TITLE: &str = "Team Training";
/// The select's title text box and its own text, per layout root.
struct Title { root: usize, pane: usize, original: Option<String> }
static TITLE: Mutex<Title> = Mutex::new(Title { root: 0, pane: 0, original: None });

/// Draw hook: "Not for CPUs" in the select's title ("chara_select_base") while the CPU panel holds a fighter #81 can't
/// insert, "Team Training" while the CPU panel shows; the lobby ends the select.
pub unsafe fn draw(root: &Pane, layout: &str) {
    if layout == "online_buddy" { end(3); return; }
    if layout != "chara_select_base" { return; }
    let mut t = TITLE.lock().unwrap();
    let root_addr = root as *const Pane as usize;
    if t.root != root_addr {
        let title = super::doubles::find_pane_by_name(root, "title");
        let text = if title.is_null() { core::ptr::null_mut() } else { super::doubles::find_child_by_name(title, "set_txt_title_00") };
        *t = Title { root: root_addr, pane: text as usize, original: None };
        record(155, 0, [!title.is_null() as u64, !text.is_null() as u64, 0, 0, 0, 0, 0, 0]);
    }
    if t.pane == 0 { return; }
    let tb = (*(t.pane as *mut Pane)).as_textbox();
    let Some(current) = super::doubles::textbox_string(tb) else { return };
    let ours = if STATUS.load(Ordering::Relaxed) == 2 { Some("Not for CPUs") }
        else if CPU_PANEL.load(Ordering::Relaxed) != 0 { Some(TEAM_TITLE) } else { None };
    let want: String = match ours {
        Some(s) => {
            if t.original.is_none() && current != "Not for CPUs" && current != TEAM_TITLE { t.original = Some(current.clone()); }
            s.to_string()
        }
        None => match t.original.take() { Some(s) => s, None => return },
    };
    if current != want { tb.set_text_string(&want); }
}
/// The draw hook needs `draw` while the select runs or a pick is unsaved.
pub fn active() -> bool { EXPAND.load(Ordering::Relaxed) || UNSAVED.load(Ordering::Relaxed) }
