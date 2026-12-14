//! Arrange mode: place fighters with one controller, so one person can set up a doubles scene.
//!
//! The Arrange Fighters combo enters it. L and R pick a fighter, the left stick moves it directly, Y turns it around, and A
//! drops everything and leaves. The selected fighter is the cursor, so this needs no projection or new panes. While it's
//! on, CPUs stand still and P1's inputs don't reach P1's fighter. Saving a layout uses the existing save state slot.

use core::sync::atomic::{AtomicBool, AtomicI32, AtomicU32, Ordering::Relaxed};

use skyline::nn::ui2d::ResColor;
use smash::app::{self, lua_bind::*, BattleObjectModuleAccessor};
use smash::lib::lua_const::*;
use smash::phx::Vector3f;
use training_mod_sync::*;

use crate::common::button_config::{self, ButtonCombo};
use crate::common::input::{Controller, MappedInputs};
use crate::common::is_ready_go;
use crate::common::menu::QUICK_MENU_ACTIVE;
use crate::training::ui::menu::VANILLA_MENU_ACTIVE;
use crate::training::ui::notifications::{clear_notification, color_notification};
use crate::training::{frame_counter, input_record, save_states};

const NUM_ENTRIES: i32 = 4;
const SPEED: f32 = 1.2; // units per frame at full tilt: about a run
const STICK_DEADZONE: i32 = 24;
const HEADER: &str = "Arrange Fighters";
const NOTIFICATION_FRAMES: u32 = 36000;

static ACTIVE: AtomicBool = AtomicBool::new(false);
static WAIT_A_RELEASE: AtomicBool = AtomicBool::new(false);
static SELECTED: AtomicI32 = AtomicI32::new(0);
static STICK_X: AtomicI32 = AtomicI32::new(0);
static STICK_Y: AtomicI32 = AtomicI32::new(0);
static TURN: AtomicBool = AtomicBool::new(false);
static LAST_MOVE_FRAME: AtomicU32 = AtomicU32::new(0);
// Where the selected fighter was put this frame, for Nana to follow Popo.
static PLACED_X: AtomicU32 = AtomicU32::new(0);
static PLACED_Y: AtomicU32 = AtomicU32::new(0);

pub fn active() -> bool {
    ACTIVE.load(Relaxed)
}

fn show_selected() {
    clear_notification(HEADER);
    color_notification(
        HEADER.to_string(),
        format!("P{}", SELECTED.load(Relaxed) + 1),
        NOTIFICATION_FRAMES,
        ResColor {
            r: 200,
            g: 160,
            b: 0,
            a: 255,
        },
    );
}

/// The next fighter in the match after `from`, going `step` ways round.
fn next_present(from: i32, step: i32) -> i32 {
    let mut entry = from;
    for _ in 0..NUM_ENTRIES {
        entry = (entry + step + NUM_ENTRIES) % NUM_ENTRIES;
        if save_states::entry_is_active(entry) {
            return entry;
        }
    }
    from
}

fn leave() {
    ACTIVE.store(false, Relaxed);
    WAIT_A_RELEASE.store(true, Relaxed);
    clear_notification(HEADER);
}

/// From the input mapping hook for P1, before input recording sees it.
pub unsafe fn on_p1_input(p1: &Controller, out: *mut MappedInputs) {
    // A match ending takes Arrange with it, or the next match would start with P1's controls gone and no notice saying why.
    if active() && !is_ready_go() {
        leave();
        WAIT_A_RELEASE.store(false, Relaxed);
    }
    if button_config::combo_passes(ButtonCombo::ArrangeFighters) {
        if active() {
            leave();
        } else {
            ACTIVE.store(true, Relaxed);
            // The fighter selected last time may not be in this match.
            if !save_states::entry_is_active(SELECTED.load(Relaxed)) {
                SELECTED.store(0, Relaxed);
            }
            // Recordings and playback stop, as they do for a save state load.
            input_record::stop_playback();
            show_selected();
        }
    }
    if WAIT_A_RELEASE.load(Relaxed) {
        // A would otherwise become P1's attack as Arrange ends.
        if p1.current_buttons.a() {
            *out = MappedInputs::empty();
            return;
        }
        WAIT_A_RELEASE.store(false, Relaxed);
    }
    if !active() {
        return;
    }
    let (x, y) = ((*out).lstick_x as i32, (*out).lstick_y as i32);
    STICK_X.store(if x.abs() >= STICK_DEADZONE { x } else { 0 }, Relaxed);
    STICK_Y.store(if y.abs() >= STICK_DEADZONE { y } else { 0 }, Relaxed);
    *out = MappedInputs::empty();

    if read(&VANILLA_MENU_ACTIVE) || read(&QUICK_MENU_ACTIVE) {
        STICK_X.store(0, Relaxed);
        STICK_Y.store(0, Relaxed);
        return;
    }
    let selected = SELECTED.load(Relaxed);
    if p1.just_down.r() {
        SELECTED.store(next_present(selected, 1), Relaxed);
        show_selected();
    } else if p1.just_down.l() {
        SELECTED.store(next_present(selected, -1), Relaxed);
        show_selected();
    }
    if p1.just_down.y() {
        TURN.store(true, Relaxed);
    }
    if p1.just_down.a() {
        leave();
    }
}

/// From the fighter hook: moves the selected fighter. Other fighters aren't touched.
pub unsafe fn on_fighter_hook(module_accessor: &mut BattleObjectModuleAccessor) {
    if !active() {
        return;
    }
    let entry = WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    if entry != SELECTED.load(Relaxed) {
        return;
    }
    if app::utility::get_kind(module_accessor) == *FIGHTER_KIND_NANA {
        let pos = Vector3f {
            x: f32::from_bits(PLACED_X.load(Relaxed)),
            y: f32::from_bits(PLACED_Y.load(Relaxed)),
            z: 0.0,
        };
        PostureModule::set_pos(module_accessor, &pos);
        KineticModule::clear_speed_all(module_accessor);
        return;
    }
    input_record::set_color_rgb_2(module_accessor, 1.0, 0.8, 0.0, *MODEL_COLOR_TYPE_COLOR_BLEND);
    // The hook repeats when a status changes: move once a frame.
    let frame = frame_counter::ingame_frames();
    if LAST_MOVE_FRAME.swap(frame, Relaxed) == frame {
        return;
    }
    if TURN.swap(false, Relaxed) {
        PostureModule::set_lr(module_accessor, -PostureModule::lr(module_accessor));
        PostureModule::update_rot_y_lr(module_accessor);
    }
    let dx = STICK_X.load(Relaxed) as f32 / 127.0 * SPEED;
    let mut dy = STICK_Y.load(Relaxed) as f32 / 127.0 * SPEED;
    if StatusModule::situation_kind(module_accessor) == *SITUATION_KIND_GROUND {
        if dy < 0.0 {
            dy = 0.0; // down has nowhere to go
        } else if dy > 0.0 {
            // The ground holds a grounded fighter: lifting one means making it fall from where it's put.
            StatusModule::change_status_force(module_accessor, *FIGHTER_STATUS_KIND_FALL, false);
        }
    }
    let pos = Vector3f {
        x: PostureModule::pos_x(module_accessor) + dx,
        y: PostureModule::pos_y(module_accessor) + dy,
        z: 0.0,
    };
    PostureModule::set_pos(module_accessor, &pos);
    // The fighter hangs where it's put until it's dropped.
    KineticModule::clear_speed_all(module_accessor);
    PLACED_X.store(pos.x.to_bits(), Relaxed);
    PLACED_Y.store(pos.y.to_bits(), Relaxed);
}
