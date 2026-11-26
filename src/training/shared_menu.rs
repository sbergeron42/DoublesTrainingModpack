//! Shared access to the vanilla Training menu in Team Training (TAIGA-1-US-17).
//!
//! The game's Training menu (the one + opens) reads P1's controller only. In team mode, any human can open it with a tap
//! of +, and whoever opened it is the only one who can use it until it closes:
//! - P1 opens it as before (`button_config`), and the others' inputs never reach it.
//! - Another human's tap of + (pressed and let go within `TAP_FRAMES`, with no menu open) opens it the way the mod opens it
//!   for P1: a + press put into P1's controller.
//! - Who drives it: the Training pause sequence keeps one controller slot (its object +0x214, loaded from the scene's params
//!   as P1's). When the menu opens, its handler (0x13e4de0, the same in 13.0.4 and 13.0.5) binds the menu's UI input to that
//!   slot (`FUN_7101bb8b20`: the UI input object's +0x488/+0x48C, and the button glyphs from that controller's type). The
//!   hook at its load of the slot (0x13e4e08) puts the opener's slot there, and P1's back when P1 opens it. Copying the
//!   opener's state into P1's controller in the input mapping hook was too late for the cursor (TAIGA-1-US-17 run 1: P1's
//!   D-pad still moved it): the UI reads its controller earlier in the frame.
//! - The + that closes it: P1's + bits are replaced with the opener's while they have it, so P1's + can't close it and the
//!   opener's does, whichever controller the close check reads.
//! - Outside team mode nothing changes.

use core::sync::atomic::{AtomicBool, AtomicI32, AtomicU32, AtomicUsize, Ordering::Relaxed};

use skyline::hooks::{getRegionAddress, InlineCtx, Region};

use crate::common::input::Controller;
use crate::common::menu::{MENU_CLOSE_FRAME_COUNTER, QUICK_MENU_ACTIVE};
use crate::logging::*;
use crate::training::doubles;
use crate::training::frame_counter;
use crate::training::ui::menu::VANILLA_MENU_ACTIVE;
use training_mod_sync::*;

/// A + held this long or longer is not a tap (P1's hold opens the mod's own menu at 10 frames).
const TAP_FRAMES: u32 = 10;
/// Frames the menu may read as closed after a non-P1 open before it is taken as closed: the mod sees the menu by its help
/// footer moving, which starts a frame or two after the press.
const OPEN_GRACE_FRAMES: u32 = 20;

/// The entry that opened the menu (1-3), or -1: P1 or nobody.
static OWNER: AtomicI32 = AtomicI32::new(-1);
/// Frames since the owner's open, until the menu is first seen open.
static SINCE_OPEN: AtomicU32 = AtomicU32::new(0);
static SEEN_OPEN: AtomicBool = AtomicBool::new(false);
/// Per entry: frames + has been held in a press that started with no menu open (0: not pressed, or it started in a menu).
static PLUS_HELD: [AtomicU32; 4] = [AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0)];
/// Per entry: + was held last frame (so a press that began while a menu was open is never counted).
static PLUS_WAS: [AtomicBool; 4] = [AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false)];
/// An open to put into P1's controller after the mod's own + handling (`after_p1_input`).
static OPEN_REQUEST: AtomicBool = AtomicBool::new(false);

/// The entry using the vanilla menu other than P1, or -1.
pub fn owner() -> i32 {
    OWNER.load(Relaxed)
}

fn any_menu_open() -> bool {
    read(&VANILLA_MENU_ACTIVE) || read(&QUICK_MENU_ACTIVE)
}

/// P1's input frame, before the mod's menu and + handling read P1's controller: hands the menu to its owner, and watches
/// the other humans' + for a tap.
pub unsafe fn before_p1_input(p1: &mut Controller) {
    if !doubles::is_team_mode() {
        OWNER.store(-1, Relaxed);
        return;
    }
    let owner = OWNER.load(Relaxed);
    if owner > 0 {
        let open = read(&VANILLA_MENU_ACTIVE);
        let seen = SEEN_OPEN.load(Relaxed) || open;
        SEEN_OPEN.store(seen, Relaxed);
        let since = SINCE_OPEN.fetch_add(1, Relaxed) + 1;
        let ctrl = doubles::human_entry_controller(owner) as *const Controller;
        if (seen && !open) || (!seen && since > OPEN_GRACE_FRAMES) || ctrl.is_null() {
            OWNER.store(-1, Relaxed); // closed (or the owner's controller went away)
            give_back_slot();
        } else {
            give_plus(&*ctrl, p1);
        }
    }

    // A tap of + by another human, begun and ended with no menu open.
    let menus = any_menu_open() || frame_counter::get_frame_count(*MENU_CLOSE_FRAME_COUNTER) != 0;
    for entry in 1..4i32 {
        let ctrl = doubles::human_entry_controller(entry) as *const Controller;
        let i = entry as usize;
        if ctrl.is_null() {
            PLUS_HELD[i].store(0, Relaxed);
            PLUS_WAS[i].store(false, Relaxed);
            continue;
        }
        let plus = (*ctrl).current_buttons.plus();
        let was = PLUS_WAS[i].swap(plus, Relaxed);
        let held = PLUS_HELD[i].load(Relaxed);
        if plus {
            if !was && !menus {
                PLUS_HELD[i].store(1, Relaxed); // a new press, no menu open
            } else if held > 0 {
                PLUS_HELD[i].store(held + 1, Relaxed);
            }
        } else {
            if held > 0 && held < TAP_FRAMES && !menus && OWNER.load(Relaxed) < 0 && !OPEN_REQUEST.load(Relaxed) {
                OWNER.store(entry, Relaxed);
                SINCE_OPEN.store(0, Relaxed);
                SEEN_OPEN.store(false, Relaxed);
                OPEN_REQUEST.store(true, Relaxed);
            }
            PLUS_HELD[i].store(0, Relaxed);
        }
    }
}

/// P1's input frame, after the mod's + handling: a requested open goes in as P1's + press, as the mod does for P1's tap.
pub unsafe fn after_p1_input(p1: &mut Controller) {
    if !OPEN_REQUEST.swap(false, Relaxed) {
        return;
    }
    if any_menu_open() {
        OWNER.store(-1, Relaxed); // P1 opened one in the same frame: theirs
        return;
    }
    p1.current_buttons.set_plus(true);
    p1.just_down.set_plus(true);
    assign(&VANILLA_MENU_ACTIVE, true);
}

/// The owner's + in place of P1's: P1's + can't close the menu, and the owner's closes it through P1's controller.
fn give_plus(from: &Controller, to: &mut Controller) {
    to.current_buttons.set_plus(from.current_buttons.plus());
    to.previous_buttons.set_plus(from.previous_buttons.plus());
    to.just_down.set_plus(from.just_down.plus());
    to.just_release.set_plus(from.just_release.plus());
}

/// The pause sequence object whose slot was changed, and the slot it had (P1's), to put back.
static PAUSE_SEQ: AtomicUsize = AtomicUsize::new(0);
static PAUSE_SLOT_WAS: AtomicI32 = AtomicI32::new(-1);
const SLOT_OFFSET: usize = 0x214;
/// In the pause sequence's menu-open handler (0x13e4de0), its load of the controller slot: `ldrsw x1, [x19, #0x214]`.
const OFFSET_PAUSE_SLOT_LOAD: usize = 0x13e4e08;
const INSN_PAUSE_SLOT_LOAD: u32 = 0xB982_1661;
/// Four instructions in: `ldr w8, [x0, #0x204]`, checked as well.
const INSN_PAUSE_STATE_LOAD: u32 = 0xB942_0408;

unsafe fn give_back_slot() {
    let seq = PAUSE_SEQ.swap(0, Relaxed);
    let was = PAUSE_SLOT_WAS.load(Relaxed);
    if seq != 0 && was >= 0 {
        core::ptr::write_volatile((seq + SLOT_OFFSET) as *mut i32, was);
    }
}

#[skyline::hook(offset = OFFSET_PAUSE_SLOT_LOAD, inline)]
unsafe fn pause_slot_load(ctx: &mut InlineCtx) {
    let seq = ctx.registers[19].x() as usize;
    if seq == 0 {
        return;
    }
    let slot_ptr = (seq + SLOT_OFFSET) as *mut i32;
    let owner = OWNER.load(Relaxed);
    let slot = if owner > 0 && doubles::is_team_mode() { doubles::human_entry_slot(owner) } else { -1 };
    if slot >= 0 {
        if PAUSE_SEQ.load(Relaxed) != seq {
            PAUSE_SLOT_WAS.store(core::ptr::read_volatile(slot_ptr), Relaxed);
            PAUSE_SEQ.store(seq, Relaxed);
        }
        core::ptr::write_volatile(slot_ptr, slot);
    } else if PAUSE_SEQ.load(Relaxed) == seq {
        give_back_slot(); // P1 opens it: P1's slot
    }
}

/// Installs the slot hook if the game's instructions are the ones it was written for (13.0.4 and 13.0.5 alike).
pub fn install() {
    unsafe {
        let text = getRegionAddress(Region::Text) as usize;
        let load = core::ptr::read_volatile((text + OFFSET_PAUSE_SLOT_LOAD) as *const u32);
        let state = core::ptr::read_volatile((text + OFFSET_PAUSE_SLOT_LOAD - 0x14) as *const u32);
        if load == INSN_PAUSE_SLOT_LOAD && state == INSN_PAUSE_STATE_LOAD {
            skyline::install_hook!(pause_slot_load);
        } else {
            warn!("shared menu: unexpected code at {:#x} ({:#x}, {:#x}): slot hook not installed", OFFSET_PAUSE_SLOT_LOAD, load, state);
        }
    }
}
