//! Shared access to the vanilla Training menu in Team Training (TAIGA-1-US-17).
//!
//! The game's Training menu (the one + opens) reads P1's controller only. In team mode, any human can open it with a tap
//! of +, and whoever opened it is the only one who can use it until it closes:
//! - P1 opens it as before (`button_config`), and the others' inputs never reach it.
//! - Another human's tap of + (pressed and let go within `TAP_FRAMES`, with no menu open) opens it the way the mod opens it
//!   for P1: a + press put into P1's controller. From then on, every frame the menu is open, that player's controller state
//!   (buttons, sticks, triggers, edges and autorepeat) replaces P1's in P1's controller struct, which the menu reads. P1's own
//!   inputs are dropped until it closes. Their + closes it, through P1's controller, the same as P1's would.
//! - Outside team mode nothing changes.

use core::sync::atomic::{AtomicBool, AtomicI32, AtomicU32, Ordering::Relaxed};

use crate::common::input::Controller;
use crate::common::menu::{MENU_CLOSE_FRAME_COUNTER, QUICK_MENU_ACTIVE};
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
        } else {
            give_inputs(&*ctrl, p1);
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

/// The owner's controller state in place of P1's: everything the game reads as input, not the controller's identity.
unsafe fn give_inputs(from: &Controller, to: &mut Controller) {
    to.current_buttons = from.current_buttons;
    to.previous_buttons = from.previous_buttons;
    to.left_stick_x = from.left_stick_x;
    to.left_stick_y = from.left_stick_y;
    to.left_trigger = from.left_trigger;
    to.right_stick_x = from.right_stick_x;
    to.right_stick_y = from.right_stick_y;
    to.right_trigger = from.right_trigger;
    core::ptr::copy_nonoverlapping(&from.button_timespan, &mut to.button_timespan, 1);
    core::ptr::copy_nonoverlapping(&from.lstick_timespan, &mut to.lstick_timespan, 1);
    core::ptr::copy_nonoverlapping(&from.rstick_timespan, &mut to.rstick_timespan, 1);
    to.just_down = from.just_down;
    to.just_release = from.just_release;
    to.autorepeat_keys = from.autorepeat_keys;
    to.button_autorepeat_initial_press = from.button_autorepeat_initial_press;
    to.lstick_autorepeat_initial_press = from.lstick_autorepeat_initial_press;
    to.rstick_autorepeat_initial_press = from.rstick_autorepeat_initial_press;
}
