//! The Arena character select picks this player's own CPU (TAIGA-1-US-184, phase 2 of #81's mod menu pick).
//!
//! Only in a Team Battle Arena where both consoles run the mod and the handshake has agreed, with exactly two consoles
//! (`arena_probe::arena_select_own_cpu`); everywhere else the select is vanilla and nothing here runs. ZR on the select
//! starts "CPU pick": the title says so, + (Ready to Fight) is held back from the game so the choice can't become the
//! player's own fighter, and the fighter and costume the player then chooses are this console's own CPU (CPU 1 for the
//! console with the lower mesh index, CPU 2 for the other). Holding B leaves the select the game's way, without changing
//! the player's own fighter, and ends CPU pick; the pick is saved to the settings file then.
//!
//! The game writes a choice on its select into match-setup slot 0 (`main+0x53087a8`, the select's P1) and keeps it on
//! the console until the match-setup exchange (agent repo knowledge/arena-fighter-pick.md). This module only reads that
//! slot; the pick goes into the mod menu's own CPU rows (#81's rows) and from there into the handshake hello, which is
//! how it reaches the other console. Nothing new goes to Nintendo's servers or to a vanilla console.
use core::sync::atomic::{AtomicBool, AtomicU32, AtomicU64, AtomicUsize, Ordering};
use std::sync::Mutex;
use skyline::nn::ui2d::Pane;
use crate::common::text_box::SmashTextBox;
use crate::arena_probe::record;

/// Match-setup slot 0's ui_chara hash40 (+0x38; low 40 bits) and costume (+0x48).
const SLOT0_UI: usize = 0x53087a8;
const SLOT0_COSTUME: usize = 0x53087b8;
const HASH: u64 = 0xff_ffff_ffff;
/// ButtonBitfield bits (common::input).
const ZR: u32 = 1 << 11;
const PLUS: u32 = 1 << 18;

/// 0 off; else 1 + this console's own CPU (0 = CPU 1, 1 = CPU 2).
static MODE: AtomicU32 = AtomicU32::new(0);
/// Slot 0 when CPU pick started, and as last seen (hash | costume << 40).
static START: AtomicU64 = AtomicU64::new(0);
static LAST: AtomicU64 = AtomicU64::new(0);
/// What the title shows in CPU pick: 0 choose, 1 picked, 2 not offered.
static STATUS: AtomicU32 = AtomicU32::new(0);
/// The menu has a pick not saved to the file yet.
static UNSAVED: AtomicBool = AtomicBool::new(false);
/// The select scene seen last (one op 151 per scene).
static SCENE: AtomicUsize = AtomicUsize::new(0);

fn text() -> usize { unsafe { skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize } }
unsafe fn slot0() -> u64 {
    let ui = core::ptr::read_volatile((text() + SLOT0_UI) as *const u64) & HASH;
    ui | (core::ptr::read_volatile((text() + SLOT0_COSTUME) as *const u8) as u64) << 40
}

/// The fighter number (1 + index into ARENA_CPU_FIGHTERS) for a ui_chara hash40; None when it's not offered.
fn fighter_of(ui: u64) -> Option<u8> {
    static HASHES: std::sync::OnceLock<Vec<u64>> = std::sync::OnceLock::new();
    let hashes = HASHES.get_or_init(|| training_mod_consts::ARENA_CPU_FIGHTERS.iter()
        .map(|n| smash::hash40(&format!("ui_chara_{}", n)) & HASH).collect());
    hashes.iter().position(|h| *h == ui & HASH).map(|i| i as u8 + 1)
}

/// CPU pick is on (the title and the masking still need their hooks after the gate drops, to end it).
pub fn active() -> bool { MODE.load(Ordering::Relaxed) != 0 }

/// Ends CPU pick: saves the pick if there is one.
fn end(why: u32) {
    let mode = MODE.swap(0, Ordering::Relaxed);
    if mode == 0 { return; }
    let saved = UNSAVED.swap(false, Ordering::Relaxed);
    if saved { super::arena::save_menu(); }
    record(154, mode - 1, [why as u64, saved as u64, LAST.load(Ordering::Relaxed), 0, 0, 0, 0, 0]);
}

/// The buttons each controller had before `before` masked them.
pub struct Masked([(usize, u32, u32, u32, u32); 8]);

/// Runs before the game's update of a character select that isn't Training's (css_scene_update_hook). Starts CPU pick
/// on ZR, and while it runs takes ZR and + out of every controller for this update. `controllers`: the game's
/// Controller objects (doubles::game_controllers), 0 where none.
pub unsafe fn before(scene: usize, controllers: [usize; 8]) -> Option<Masked> {
    let own = crate::arena_probe::arena_select_own_cpu();
    if SCENE.swap(scene, Ordering::Relaxed) != scene {
        end(1);
        record(151, own.map_or(0xff, |c| c as u32), [scene as u64, slot0(), controllers.iter().filter(|c| **c != 0).count() as u64,
            0, 0, 0, 0, 0]);
    }
    let Some(cpu) = own else { end(2); return None };
    use crate::common::input::Controller;
    if MODE.load(Ordering::Relaxed) == 0 {
        let zr = controllers.iter().any(|&c| c != 0 && (*(c as *const Controller)).just_down.zr());
        if !zr { return None; }
        let now = slot0();
        START.store(now, Ordering::Relaxed);
        LAST.store(now, Ordering::Relaxed);
        STATUS.store(0, Ordering::Relaxed);
        MODE.store(cpu as u32 + 1, Ordering::Relaxed);
        record(152, cpu as u32, [now, 0, 0, 0, 0, 0, 0, 0]);
    }
    let mut saved = [(0usize, 0u32, 0u32, 0u32, 0u32); 8];
    for (i, &c) in controllers.iter().enumerate() {
        if c == 0 { continue; }
        let ctl = &mut *(c as *mut Controller);
        let word = |b: crate::common::input::ButtonBitfield| u32::from_le_bytes(b.into_bytes());
        let put = |v: u32| crate::common::input::ButtonBitfield::from_bytes(v.to_le_bytes());
        let (cur, prev, down) = (word(ctl.current_buttons), word(ctl.previous_buttons), word(ctl.just_down));
        saved[i] = (c, cur, prev, down, ctl.autorepeat_keys);
        let mask = !(ZR | PLUS);
        ctl.current_buttons = put(cur & mask);
        ctl.previous_buttons = put(prev & mask);
        ctl.just_down = put(down & mask);
        ctl.autorepeat_keys &= mask;
    }
    Some(Masked(saved))
}

/// Runs after that update: gives the controllers their buttons back, then takes slot 0's change as the CPU pick.
pub unsafe fn after(masked: Option<Masked>) {
    use crate::common::input::{ButtonBitfield, Controller};
    if let Some(Masked(saved)) = masked {
        for (c, cur, prev, down, repeat) in saved {
            if c == 0 { continue; }
            let ctl = &mut *(c as *mut Controller);
            ctl.current_buttons = ButtonBitfield::from_bytes(cur.to_le_bytes());
            ctl.previous_buttons = ButtonBitfield::from_bytes(prev.to_le_bytes());
            // The select's Ready to Fight reads + after this update (hardware, 2026-12-08: masking it only during the
            // update let + through), so its press stays out for the rest of the frame. The held state is given back:
            // clearing current/previous too would make the next frame's update see a new press.
            ctl.just_down = ButtonBitfield::from_bytes((down & !(ZR | PLUS)).to_le_bytes());
            ctl.autorepeat_keys = repeat & !(ZR | PLUS);
        }
    }
    let mode = MODE.load(Ordering::Relaxed);
    if mode == 0 { return; }
    let now = slot0();
    if LAST.swap(now, Ordering::Relaxed) == now || now == START.load(Ordering::Relaxed) || now & HASH == 0 { return; }
    let cpu = (mode - 1) as usize;
    let costume = (now >> 40) as u8 & 7;
    match fighter_of(now) {
        Some(fighter) => {
            super::arena::set_cpu_pick(cpu, fighter, costume);
            UNSAVED.store(true, Ordering::Relaxed);
            STATUS.store(1, Ordering::Relaxed);
            record(153, cpu as u32, [now, fighter as u64, costume as u64, 1, 0, 0, 0, 0]);
        }
        None => {
            STATUS.store(2, Ordering::Relaxed);
            record(153, cpu as u32, [now, 0, costume as u64, 0, 0, 0, 0, 0]);
        }
    }
}

/// The select's title text box and its own text, per layout root.
struct Title { root: usize, pane: usize, original: Option<String> }
static TITLE: Mutex<Title> = Mutex::new(Title { root: 0, pane: 0, original: None });

/// Draw hook: the title of the select ("chara_select_base") tells the player CPU pick is on; the lobby ends it.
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
    let mode = MODE.load(Ordering::Relaxed);
    let want: String = if mode == 0 {
        match t.original.take() { Some(s) => s, None => return }
    } else {
        if t.original.is_none() { t.original = Some(current.clone()); }
        let n = mode;
        match STATUS.load(Ordering::Relaxed) {
            1 => format!("CPU {} set: hold B", n),
            2 => "Not for CPUs".to_string(),
            _ => format!("Pick CPU {}", n),
        }
    };
    if current != want { tb.set_text_string(&want); }
}
