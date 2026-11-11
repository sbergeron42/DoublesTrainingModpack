//! Test script for the partner's input channel (feature `partner_test`). Never in a release build.
//!
//! P1's D-pad drives it, when ZL and ZR aren't held: Left hands P3 to the partner or gives it back, Down selects the next
//! scenario, Right starts a run of the selected scenario, Up selects what triggers an automatic save state load. Runs on
//! the Training stage so positions repeat.
//!
//! The last scenarios are for the Return drill (step 6). A scripted P1: while it's on, P1 forward tilts a fixed number of
//! frames into every rep, the same way each time. A sweep of the Return rows and save state slots with it. And turning the
//! return's planning off and on, to measure what it costs. A sweep with two opponents. And At The Hit: the scene reset before
//! each scripted forward tilt, with the partner a normal CPU. Then the starts: measuring how each one moves (A and G lines), and
//! At The Hit again with the partner walking, crouching, turning or jumping as the hit lands.
//!
//! A log goes to `sd:/ultimate/TrainingModpack/partner_test_log.txt`. Line kinds:
//! - T: the owner changed. S: a fighter's status changed.
//! - R and E: a run started and ended. W: a control call the partner wrote.
//! - F: the owned fighter, per frame during a run. O: another fighter, per frame during a run.
//! - V: a fighter's saved values. L: a save state load began or ended. P: a fighter, per frame around a load.
//! - C: an automatic load fired. Q: the automatic load trigger changed. Z: a rep loop ended, with the reps so far.
//!
//! The script runs in the fighter hook and publishes one input per frame, so an input published on frame N is written by
//! the control call on frame N + 1. That's the path the partner's planner will use.

use core::sync::atomic::{AtomicBool, AtomicI32, AtomicU32, Ordering::Relaxed};
use std::io::Write;
use std::sync::Mutex;

use smash::app::{self, lua_bind::*, BattleObjectModuleAccessor};
use smash::hash40;
use smash::lib::lua_const::*;

use training_mod_sync::*;

use crate::common::consts::{
    Delay, PartnerFighter, PartnerJump, PartnerMove, PartnerPositioning, PartnerPummels, PartnerStimulus, PartnerTakeover, PartnerThrow, SaveStateSlot,
};
use crate::common::input::{Buttons, Controller, MappedInputs};
use crate::common::menu::QUICK_MENU_ACTIVE;
use crate::common::MENU;
use crate::training::partner::{feeder, rep, returns};
use crate::training::{frame_counter, partner, save_states};
use crate::training::ui::menu::VANILLA_MENU_ACTIVE;

const ENTRY: i32 = 2; // P3
const PATH: &str = "sd:/ultimate/TrainingModpack/partner_test_log.txt";
const FLUSH_BYTES: usize = 200_000;
const SETTLE_FRAMES: u32 = 30;

// These match what a controller produces, read from a recording (`buttons=0x8000`, `0x8004`, `0x8201`).
const NEUTRAL: Buttons = Buttons::FLICK_JUMP;
const JUMP: Buttons = Buttons::from_bits_truncate(Buttons::FLICK_JUMP.bits() | Buttons::JUMP.bits());
const ATTACK: Buttons =
    Buttons::from_bits_truncate(Buttons::FLICK_JUMP.bits() | Buttons::ATTACK.bits() | Buttons::ATTACK_RAW.bits());

const SPECIAL: Buttons =
    Buttons::from_bits_truncate(Buttons::FLICK_JUMP.bits() | Buttons::SPECIAL.bits() | Buttons::SPECIAL_RAW.bits());

const SHIELD: Buttons =
    Buttons::from_bits_truncate(Buttons::FLICK_JUMP.bits() | Buttons::GUARD.bits() | Buttons::GUARD_HOLD.bits());

const STICK: i32 = 127;
const JUMP_HOLD_FRAMES: u32 = 6; // through Zelda's jump squat: a full hop
const ATTACK_FRAME: u32 = 10;
const DRIFT_FROM: u32 = 5; // once airborne, so the jump itself goes straight up
const AIR_RUN_FRAMES: u32 = 110;
const PRESS_EVERY: u32 = 70;
const PRESSES: u32 = 50;
const FTILT_FRAME: u32 = 2;
// Below the smash threshold, so A with it is a tilt; long enough for a high-percent flight to land.
const TILT_STICK: i32 = 70;
const FTILT_RUN_FRAMES: u32 = 200;

/// In order, as Down selects them.
const SCENARIOS: u32 = 28;
const PRESS: u32 = 0; // one-frame jump presses, for the input delay
const FAIR: u32 = 1; // full hop, forward air, drift forward
const DRIFT_BACK_KIND: u32 = 2; // full hop, stick held back, forward air chosen by air_kind
const DRIFT_BACK_PLAIN: u32 = 3; // the same with no air_kind: the stick makes it a back air
const DRIFT_BACK_AFTER: u32 = 4; // full hop, forward air on the stick, then stick held back through it
const PHANTOM: u32 = 5; // Zelda's down special, held: an article on stage
const DINS_FIRE: u32 = 6; // Zelda's side special, held: an article on stage
const RUN_OFF: u32 = 7; // run forward off the stage, to a KO
const REP_LOOP_LOGGED: u32 = 8; // reps of the forward air, one after another, with the drill log on
const REP_LOOP_UNLOGGED: u32 = 9; // the same with the drill log off, to compare frame times
const FEEDER_SWEEP: u32 = 10; // the Partner rows set to each throw and pummel setting in turn, SWEEP_REPS reps each
const FTILT: u32 = 11; // one forward tilt, then standing: a hit with hitlag, for the flight prediction (step 4)
const REP_LOOP_FTILT: u32 = 12; // reps of the forward tilt, one after another, with the drill log on
const FAIR_STILL: u32 = 13; // full hop and forward air with the stick neutral throughout: no drift (step 5)
const REP_LOOP_FAIR_STILL: u32 = 14; // reps of that, with the drill log on
const SCRIPTED_P1: u32 = 15; // Right turns the scripted P1 on or off: a forward tilt P1_TILT_AFTER frames into each rep
const RETURN_SWEEP: u32 = 16; // Right: the scripted P1 on, through each step of return_step, then quiet (no drill log)
const PLANNING: u32 = 17; // Right turns the return's planning off or on
const WATCH_SWEEP: u32 = 18; // Right: At The Hit, the scripted P1 through each step of watch_step, then quiet (no drill log)
const TAKEOVER: u32 = 19; // Right switches the Takeover row
const TWO_OPPONENT_SWEEP: u32 = 20; // Right: the return sweep's second table, for a match with two opponents
const START_CALIBRATION: u32 = 21; // Right: the walking, crouching, turning and in-air starts, each from a load (A lines)
const STARTS_SWEEP: u32 = 22; // Right: At The Hit, the scripted P1, and the partner driven into each start until it's taken
const BEHAVIOR_PROBE: u32 = 23; // Right turns on B lines: each CPU's status and AI mode, whenever they change
const JUMP_ROW: u32 = 24; // Right steps the Return Jump row: Auto, Full Hop, Short Hop, Double Jump, Auto...
const BAIR_STILL: u32 = 25; // full hop and back air with the stick neutral throughout: no drift (capturing it for the return)
const REP_LOOP_BAIR_STILL: u32 = 26; // reps of that, with the drill log on
const MOVE_ROW: u32 = 27; // Right steps the Return Move row: Auto, Forward Air, Back Air, Fair Sweet Spot, Bair Sweet Spot, Auto...

// At The Hit has no reps to time the scripted P1 by: each cycle loads the save state, and P1 tilts this far in.
const WATCH_CYCLE_FRAMES: u32 = 270;
const WATCH_TILT_AT: u32 = 80;

// Frames from a rep starting to run to the scripted P1's forward tilt, counted in the input mapping hook.
const P1_TILT_AFTER: u32 = 20;

const SWEEP_REPS: u32 = 10;
const SWEEP_STEPS: u32 = 20;

// What triggers an automatic save state load, as Up selects them.
const TRIGGERS: u32 = 7;
const NO_TRIGGER: u32 = 0;
const SCRIPT_FRAME_30: u32 = 1; // for a script's article to be out
const P2_HITLAG: u32 = 2;
const P2_LAUNCHED: u32 = 3;
const P2_THROWN: u32 = 4;
const P3_KO: u32 = 5;
const P1_KO: u32 = 6;

const LOAD_WINDOW_AFTER: u32 = 30;

static FRAME: AtomicU32 = AtomicU32::new(0);
static SCENARIO: AtomicU32 = AtomicU32::new(FAIR);
static RUNNING: AtomicBool = AtomicBool::new(false);
static RUN: AtomicU32 = AtomicU32::new(0);
static SCRIPT_FRAME: AtomicU32 = AtomicU32::new(0);
static RUN_LR: AtomicI32 = AtomicI32::new(1);
static SETTLE: AtomicU32 = AtomicU32::new(0);
static LOOPING: AtomicBool = AtomicBool::new(false);
// What a rep loop repeats: the forward air, or the forward tilt.
static LOOP_SCENARIO: AtomicU32 = AtomicU32::new(FAIR);
static REP_SCRIPT_STARTED: AtomicBool = AtomicBool::new(false);
static TRIGGER: AtomicU32 = AtomicU32::new(NO_TRIGGER);
static TRIGGER_READY: AtomicBool = AtomicBool::new(true);
static WAS_LOADING: AtomicBool = AtomicBool::new(false);
static LOAD_WINDOW: AtomicU32 = AtomicU32::new(0);
static LOADS: AtomicU32 = AtomicU32::new(0);
static LAST_FRAME: [AtomicU32; 4] = [AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0)];
static LAST_STATUS: [AtomicI32; 4] = [AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1), AtomicI32::new(-1)];
static SWEEPING: AtomicBool = AtomicBool::new(false);
static SWEEP_BASE: AtomicU32 = AtomicU32::new(0);
static SWEEP_STEP: AtomicU32 = AtomicU32::new(u32::MAX);
static LINES: Mutex<String> = Mutex::new(String::new());
static P1_SCRIPTED: AtomicBool = AtomicBool::new(false);
static RETURN_SWEEPING: AtomicBool = AtomicBool::new(false);
// Set once the return sweep is over: the drill log stays off, for frame timing.
static QUIET: AtomicBool = AtomicBool::new(false);
static PLANNING_ON: AtomicBool = AtomicBool::new(true);
static P1_LR: AtomicI32 = AtomicI32::new(1);
// Which table the return sweep runs: 0 the step 6 one, 1 two opponents.
static SWEEP_TABLE: AtomicU32 = AtomicU32::new(0);
static WATCH_SWEEPING: AtomicBool = AtomicBool::new(false);
static WATCH_FRAME: AtomicU32 = AtomicU32::new(0);
static WATCH_CYCLES: AtomicU32 = AtomicU32::new(0);
static CALIBRATING: AtomicBool = AtomicBool::new(false);
static STARTS_SWEEPING: AtomicBool = AtomicBool::new(false);
static PROBING: AtomicBool = AtomicBool::new(false);
static LAST_PROBE: [AtomicU32; 4] = [AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX)];
static CALIB_FRAME: AtomicU32 = AtomicU32::new(0);

fn line(text: String) {
    // During rep loops and the feeder, the drill log is what's being measured.
    if LOOPING.load(Relaxed) || feeder::active() {
        return;
    }
    keep_line(text);
}

fn keep_line(text: String) {
    if let Ok(mut lines) = LINES.lock() {
        lines.push_str(&text);
        lines.push('\n');
    }
}

fn flush() {
    if let Ok(mut lines) = LINES.lock() {
        if lines.is_empty() {
            return;
        }
        if let Ok(mut f) = std::fs::OpenOptions::new().create(true).append(true).open(PATH) {
            let _ = f.write_all(lines.as_bytes());
        }
        lines.clear();
    }
}

fn inputs(buttons: Buttons, stick_x: i32) -> MappedInputs {
    let mut input = MappedInputs::empty();
    input.buttons = buttons;
    input.lstick_x = stick_x as i8;
    input
}

fn inputs_xy(buttons: Buttons, stick_x: i32, stick_y: i32) -> MappedInputs {
    let mut input = inputs(buttons, stick_x);
    input.lstick_y = stick_y as i8;
    input
}

/// A scenario's input on a script frame, with the facing it started with. None when the run is over.
fn script(scenario: u32, f: u32, lr: i32) -> Option<(MappedInputs, Option<i32>)> {
    let forward = STICK * lr;
    let back = -forward;
    let jump_or_neutral = if f < JUMP_HOLD_FRAMES { JUMP } else { NEUTRAL };
    let fair = unsafe { *FIGHTER_COMMAND_ATTACK_AIR_KIND_F };
    let bair = unsafe { *FIGHTER_COMMAND_ATTACK_AIR_KIND_B };
    match scenario {
        PRESS => {
            if f >= PRESS_EVERY * PRESSES {
                return None;
            }
            Some((inputs(if f % PRESS_EVERY == 0 { JUMP } else { NEUTRAL }, 0), None))
        }
        RUN_OFF => {
            if f >= 500 {
                return None;
            }
            Some((inputs(NEUTRAL, forward), None))
        }
        FTILT => {
            if f >= FTILT_RUN_FRAMES {
                return None;
            }
            Some((if f == FTILT_FRAME { inputs(ATTACK, TILT_STICK * lr) } else { inputs(NEUTRAL, 0) }, None))
        }
        _ if f >= AIR_RUN_FRAMES => None,
        PHANTOM => Some((inputs_xy(if f < 60 { SPECIAL } else { NEUTRAL }, 0, if f < 60 { -STICK } else { 0 }), None)),
        DINS_FIRE => Some((inputs(if f < 60 { SPECIAL } else { NEUTRAL }, if f < 60 { forward } else { 0 }), None)),
        FAIR => Some(match f {
            ATTACK_FRAME => (inputs(ATTACK, forward), None),
            f if f > ATTACK_FRAME => (inputs(NEUTRAL, forward), None),
            _ => (inputs(jump_or_neutral, 0), None),
        }),
        // A with the stick neutral is a neutral air: air_kind makes it the forward air.
        FAIR_STILL => Some(if f == ATTACK_FRAME {
            (inputs(ATTACK, 0), Some(fair))
        } else {
            (inputs(jump_or_neutral, 0), Some(fair))
        }),
        // The same with air_kind making it the back air.
        BAIR_STILL => Some(if f == ATTACK_FRAME {
            (inputs(ATTACK, 0), Some(bair))
        } else {
            (inputs(jump_or_neutral, 0), Some(bair))
        }),
        DRIFT_BACK_KIND | DRIFT_BACK_PLAIN => {
            let stick = if f >= DRIFT_FROM { back } else { 0 };
            let kind = if scenario == DRIFT_BACK_KIND { Some(fair) } else { None };
            Some(if f == ATTACK_FRAME {
                (inputs(ATTACK, stick), kind)
            } else {
                (inputs(jump_or_neutral, stick), kind)
            })
        }
        DRIFT_BACK_AFTER => Some(match f {
            ATTACK_FRAME => (inputs(ATTACK, forward), None),
            f if f > ATTACK_FRAME => (inputs(NEUTRAL, back), None),
            _ => (inputs(jump_or_neutral, 0), None),
        }),
        _ => None,
    }
}

fn set_owned(owned: bool) {
    partner::set_owner(if owned { Some(ENTRY) } else { None });
    line(format!("T f={} owner={}", FRAME.load(Relaxed), if partner::owns(ENTRY) { ENTRY } else { -1 }));
    if !owned {
        RUNNING.store(false, Relaxed);
        if LOOPING.swap(false, Relaxed) {
            line(format!("Z f={} reps={}", FRAME.load(Relaxed), rep::count()));
            flush();
        }
        rep::end("stopped");
    }
}

/// A step of the return sweep: the rows and slot, for this many reps. The conf's slots: 1, Mario at 60% 12 ahead of you and
/// Zelda 78 ahead facing you; 2, the same with Mario at 8%; 3, Zelda 150 ahead; 4, Mario 100 ahead, out of your tilt's
/// reach and behind Zelda (`.lab/partner/conf-return`).
fn return_step(step: u32) -> Option<(PartnerStimulus, Delay, PartnerPositioning, SaveStateSlot, u32)> {
    use PartnerPositioning as Pos;
    use PartnerStimulus as Stim;
    use SaveStateSlot as Slot;
    if SWEEP_TABLE.load(Relaxed) == 1 {
        // conf-return4's slots: 1, P4 behind Zelda, nearer her than P2 is; 2, P4 between P2 and Zelda; 3, you're next to P4.
        return Some(match step {
            0 => (Stim::MOVE_START, Delay::D15, Pos::SAVED, Slot::S1, 50),
            1 => (Stim::MOVE_START, Delay::D15, Pos::SAVED, Slot::S2, 50),
            2 => (Stim::MOVE_START, Delay::D15, Pos::SAVED, Slot::S3, 30),
            _ => return None,
        });
    }
    Some(match step {
        0 => (Stim::MOVE_START, Delay::D15, Pos::SAVED, Slot::S1, 100), // the fixed setup
        1 => (Stim::FIRST_HITBOX, Delay::D15, Pos::SAVED, Slot::S1, 20),
        2 => (Stim::CONTACT, Delay::D15, Pos::SAVED, Slot::S1, 20),
        3 => (Stim::all(), Delay::all(), Pos::SAVED, Slot::S1, 40), // any stimulus, any reaction from 0 to 30
        4 => (Stim::MOVE_START, Delay::D15, Pos::FREE_RANDOM, Slot::S1, 100), // the partner moved up to 10 units
        5 => (Stim::MOVE_START, Delay::D30, Pos::SAVED, Slot::S2, 20), // too low, and a slow reaction: too late
        6 => (Stim::MOVE_START, Delay::D15, Pos::SAVED, Slot::S3, 20), // the partner too far
        7 => (Stim::MOVE_START, Delay::D15, Pos::SAVED, Slot::S4, 20), // your pass misses
        _ => return None,
    })
}

/// Sets the Return rows and slot for this point in the return sweep. At the end: the fixed setup, with the drill log off.
fn return_sweep() {
    // The rep under way when the sweep started doesn't count: its P1 may not have tilted.
    let (finished, base) = (feeder::reps_finished(), SWEEP_BASE.load(Relaxed));
    if finished < base {
        return;
    }
    let mut done = finished - base;
    let mut step = 0;
    while let Some((.., reps)) = return_step(step) {
        if done < reps {
            break;
        }
        done -= reps;
        step += 1;
    }
    if SWEEP_STEP.swap(step, Relaxed) == step {
        return;
    }
    keep_line(format!("Y f={} step={}", FRAME.load(Relaxed), step));
    let (stimulus, reaction, positioning, slot) = match return_step(step) {
        Some((stimulus, reaction, positioning, slot, _)) => (stimulus, reaction, positioning, slot),
        None => {
            RETURN_SWEEPING.store(false, Relaxed);
            QUIET.store(true, Relaxed);
            rep::set_logging(false);
            (PartnerStimulus::MOVE_START, Delay::D15, PartnerPositioning::SAVED, SaveStateSlot::S1)
        }
    };
    rep::set_tag(step + 1 + 20 * SWEEP_TABLE.load(Relaxed));
    let mut menu = lock_write(&MENU);
    menu.partner_stimulus = stimulus;
    menu.partner_reaction = reaction;
    menu.partner_positioning = positioning;
    menu.save_state_slot = slot;
}

/// How the partner gets into a start, for measuring what the planner has to know about it.
#[derive(Clone, Copy)]
enum Start {
    /// Walk forward with the stick ramped up to `stick` (a ramp, so it isn't a dash), let go for `wait` frames, then full hop.
    Walk { stick: i32, wait: u32 },
    /// Hold down for `frames`, let go for `wait`, then full hop.
    Crouch { frames: u32, wait: u32 },
    /// From standing, the stick back at `stick` for `frames`, then full hop.
    Turn { stick: i32, frames: u32 },
    /// A jump, the stick held forward for frames 8 to `drift_until` of it, then an optional double jump and forward air.
    Air { short: bool, drift_until: u32, double_at: Option<u32>, fair_at: Option<u32> },
    /// Walk forward as `Walk` does, the stick back at `back` for `frames`, let go for `wait`, then full hop.
    WalkTurn { stick: i32, back: i32, frames: u32, wait: u32 },
    /// From standing, the stick back at `back` for `frames`, let go for `wait`, then full hop.
    StandTurn { back: i32, frames: u32, wait: u32 },
    /// Crouch for 30 frames, the stick back at `back` for `frames`, then full hop.
    CrouchTurn { back: i32, frames: u32 },
    /// Turn around (the stick back for 3 frames), `after` frames later the stick forward at 60 for 2 frames, then full hop.
    TurnBack { after: u32 },
    /// From standing, the stick at full for `run` frames, forward or `back`, then full hop, with the stick held on from then if `hold`.
    RunJump { back: bool, run: u32, hold: bool },
    /// A full hop (or a short hop), drifting forward from frame 8 until `drift_until`, then a double jump pressed on `double_at` with the
    /// stick from then on at `stick` along the facing (1 forward, 0 neutral, -1 back), and an optional forward air.
    Double { short: bool, drift_until: u32, double_at: u32, stick: i32, fair_at: Option<u32> },
    /// Walk forward as `Walk` does, then a short hop.
    WalkShort { stick: i32 },
}

const CALIB_WALK_FRAMES: u32 = 45;
const CALIB_CASE_FRAMES: u32 = 190;
const CALIB_SETTLE: u32 = 40;
const CALIB_REPEATS: u32 = 3;
const CALIB_RAMP: i32 = 5;
const CALIB_CASES: [Start; 111] = [
    Start::Walk { stick: 40, wait: 0 },
    Start::Walk { stick: 70, wait: 0 },
    Start::Walk { stick: 100, wait: 0 },
    Start::Walk { stick: 127, wait: 0 },
    Start::Walk { stick: 127, wait: 1 },
    Start::Walk { stick: 127, wait: 2 },
    Start::Walk { stick: 127, wait: 3 },
    Start::Walk { stick: 127, wait: 6 },
    Start::Walk { stick: 127, wait: 12 },
    Start::Walk { stick: 70, wait: 3 },
    Start::Crouch { frames: 30, wait: 0 },
    Start::Crouch { frames: 2, wait: 0 },
    Start::Crouch { frames: 4, wait: 0 },
    Start::Crouch { frames: 30, wait: 1 },
    Start::Crouch { frames: 30, wait: 3 },
    Start::Turn { stick: 60, frames: 1 },
    Start::Turn { stick: 60, frames: 2 },
    Start::Turn { stick: 60, frames: 3 },
    Start::Turn { stick: 60, frames: 4 },
    Start::Turn { stick: 60, frames: 5 },
    Start::Turn { stick: 60, frames: 6 },
    Start::Turn { stick: 60, frames: 7 },
    Start::Turn { stick: 60, frames: 8 },
    Start::Turn { stick: 60, frames: 10 },
    Start::Turn { stick: 60, frames: 12 },
    Start::Turn { stick: 60, frames: 14 },
    Start::Air { short: false, drift_until: 0, double_at: None, fair_at: None },
    Start::Air { short: false, drift_until: 0, double_at: None, fair_at: Some(40) },
    Start::Air { short: false, drift_until: 25, double_at: None, fair_at: None },
    Start::Air { short: false, drift_until: 25, double_at: None, fair_at: Some(40) },
    Start::Air { short: true, drift_until: 0, double_at: None, fair_at: None },
    Start::Air { short: true, drift_until: 0, double_at: None, fair_at: Some(22) },
    Start::Air { short: false, drift_until: 0, double_at: Some(25), fair_at: None },
    Start::Air { short: false, drift_until: 0, double_at: Some(25), fair_at: Some(40) },
    Start::Air { short: false, drift_until: 0, double_at: Some(25), fair_at: Some(70) },
    Start::Air { short: false, drift_until: 45, double_at: Some(25), fair_at: None },
    Start::WalkTurn { stick: 40, back: 60, frames: 2, wait: 0 },
    Start::WalkTurn { stick: 70, back: 60, frames: 2, wait: 0 },
    Start::WalkTurn { stick: 127, back: 60, frames: 2, wait: 0 },
    Start::WalkTurn { stick: 127, back: 60, frames: 2, wait: 3 },
    Start::WalkTurn { stick: 127, back: 60, frames: 3, wait: 0 },
    Start::WalkTurn { stick: 127, back: 127, frames: 2, wait: 0 },
    Start::StandTurn { back: 60, frames: 2, wait: 1 },
    Start::StandTurn { back: 60, frames: 2, wait: 2 },
    Start::StandTurn { back: 60, frames: 2, wait: 3 },
    Start::StandTurn { back: 60, frames: 2, wait: 6 },
    Start::StandTurn { back: 60, frames: 2, wait: 12 },
    Start::StandTurn { back: 127, frames: 2, wait: 0 },
    Start::CrouchTurn { back: 60, frames: 2 },
    Start::CrouchTurn { back: 60, frames: 3 },
    Start::CrouchTurn { back: 60, frames: 4 },
    Start::CrouchTurn { back: 60, frames: 8 },
    Start::TurnBack { after: 0 },
    Start::TurnBack { after: 2 },
    Start::TurnBack { after: 4 },
    Start::TurnBack { after: 8 },
    Start::TurnBack { after: 12 },
    Start::RunJump { back: false, run: 1, hold: false },
    Start::RunJump { back: false, run: 2, hold: false },
    Start::RunJump { back: false, run: 3, hold: false },
    Start::RunJump { back: false, run: 4, hold: false },
    Start::RunJump { back: false, run: 5, hold: false },
    Start::RunJump { back: false, run: 6, hold: false },
    Start::RunJump { back: false, run: 8, hold: false },
    Start::RunJump { back: false, run: 10, hold: false },
    Start::RunJump { back: false, run: 12, hold: false },
    Start::RunJump { back: false, run: 15, hold: false },
    Start::RunJump { back: false, run: 20, hold: false },
    Start::RunJump { back: false, run: 25, hold: false },
    Start::RunJump { back: false, run: 1, hold: true },
    Start::RunJump { back: false, run: 2, hold: true },
    Start::RunJump { back: false, run: 3, hold: true },
    Start::RunJump { back: false, run: 4, hold: true },
    Start::RunJump { back: false, run: 5, hold: true },
    Start::RunJump { back: false, run: 6, hold: true },
    Start::RunJump { back: false, run: 8, hold: true },
    Start::RunJump { back: false, run: 10, hold: true },
    Start::RunJump { back: false, run: 12, hold: true },
    Start::RunJump { back: false, run: 15, hold: true },
    Start::RunJump { back: false, run: 20, hold: true },
    Start::RunJump { back: false, run: 25, hold: true },
    Start::RunJump { back: true, run: 2, hold: false },
    Start::RunJump { back: true, run: 4, hold: false },
    Start::RunJump { back: true, run: 6, hold: false },
    Start::RunJump { back: true, run: 8, hold: false },
    Start::RunJump { back: true, run: 10, hold: false },
    Start::RunJump { back: true, run: 15, hold: false },
    Start::RunJump { back: true, run: 2, hold: true },
    Start::RunJump { back: true, run: 4, hold: true },
    Start::RunJump { back: true, run: 6, hold: true },
    Start::RunJump { back: true, run: 8, hold: true },
    Start::RunJump { back: true, run: 10, hold: true },
    Start::RunJump { back: true, run: 15, hold: true },
    // For the return's short hop and double jump: what runs/c1 left unmeasured. A press on t shows on t + 2, airborne frame t - 2.
    // How early a double jump can come: after a full hop (its jump held through t = 5), showing on airborne 5, 7, 10.
    Start::Double { short: false, drift_until: 0, double_at: 7, stick: 0, fair_at: None },
    Start::Double { short: false, drift_until: 0, double_at: 9, stick: 0, fair_at: None },
    Start::Double { short: false, drift_until: 0, double_at: 12, stick: 0, fair_at: None },
    // After a short hop, showing on airborne 2, 4, 8.
    Start::Double { short: true, drift_until: 0, double_at: 4, stick: 0, fair_at: None },
    Start::Double { short: true, drift_until: 0, double_at: 6, stick: 0, fair_at: None },
    Start::Double { short: true, drift_until: 0, double_at: 10, stick: 0, fair_at: None },
    // A forward air 1, 2 and 4 frames after the double jump shows (on 23): does it change the rise?
    Start::Double { short: false, drift_until: 0, double_at: 25, stick: 0, fair_at: Some(26) },
    Start::Double { short: false, drift_until: 0, double_at: 25, stick: 0, fair_at: Some(27) },
    Start::Double { short: false, drift_until: 0, double_at: 25, stick: 0, fair_at: Some(29) },
    // A forward air showing on a short hop's airborne frames 1 to 4.
    Start::Air { short: true, drift_until: 0, double_at: None, fair_at: Some(3) },
    Start::Air { short: true, drift_until: 0, double_at: None, fair_at: Some(4) },
    Start::Air { short: true, drift_until: 0, double_at: None, fair_at: Some(5) },
    Start::Air { short: true, drift_until: 0, double_at: None, fair_at: Some(6) },
    // The double jump's speed across: neutral while drifting forward, back while drifting forward (and the facing after), forward
    // and back from still.
    Start::Double { short: false, drift_until: 25, double_at: 25, stick: 0, fair_at: None },
    Start::Double { short: false, drift_until: 25, double_at: 25, stick: -1, fair_at: None },
    Start::Double { short: false, drift_until: 0, double_at: 25, stick: 1, fair_at: None },
    Start::Double { short: false, drift_until: 0, double_at: 25, stick: -1, fair_at: None },
    // A short hop's takeoff from a walk: does it keep the speed a full hop does?
    Start::WalkShort { stick: 127 },
];
// The cases run: the ones before this were measured by runs c1 to c3.
const CALIB_FROM: u32 = 93;

/// A case's input `t` frames after it settled, with the facing it started with.
fn calib_input(case: Start, t: u32, lr: i32) -> (MappedInputs, Option<i32>) {
    let fair = unsafe { *FIGHTER_COMMAND_ATTACK_AIR_KIND_F };
    let hold = |from: u32| if t >= from && t < from + JUMP_HOLD_FRAMES { JUMP } else { NEUTRAL };
    match case {
        Start::Walk { stick, wait } => {
            if t < CALIB_WALK_FRAMES {
                (inputs(NEUTRAL, lr * stick.min((t as i32 + 1) * CALIB_RAMP)), None)
            } else {
                (inputs(hold(CALIB_WALK_FRAMES + wait), 0), None)
            }
        }
        Start::Crouch { frames, wait } => {
            if t < frames {
                (inputs_xy(NEUTRAL, 0, -STICK), None)
            } else {
                (inputs(hold(frames + wait), 0), None)
            }
        }
        Start::Turn { stick, frames } => {
            if t < frames {
                (inputs(NEUTRAL, -lr * stick), None)
            } else {
                (inputs(hold(frames), 0), None)
            }
        }
        Start::WalkTurn { stick, back, frames, wait } => {
            if t < CALIB_WALK_FRAMES {
                (inputs(NEUTRAL, lr * stick.min((t as i32 + 1) * CALIB_RAMP)), None)
            } else if t < CALIB_WALK_FRAMES + frames {
                (inputs(NEUTRAL, -lr * back), None)
            } else {
                (inputs(hold(CALIB_WALK_FRAMES + frames + wait), 0), None)
            }
        }
        Start::StandTurn { back, frames, wait } => {
            if t < frames {
                (inputs(NEUTRAL, -lr * back), None)
            } else {
                (inputs(hold(frames + wait), 0), None)
            }
        }
        Start::CrouchTurn { back, frames } => {
            if t < 30 {
                (inputs_xy(NEUTRAL, 0, -STICK), None)
            } else if t < 30 + frames {
                (inputs(NEUTRAL, -lr * back), None)
            } else {
                (inputs(hold(30 + frames), 0), None)
            }
        }
        Start::TurnBack { after } => {
            if t < 3 {
                (inputs(NEUTRAL, -lr * 60), None)
            } else if t < 3 + after {
                (inputs(NEUTRAL, 0), None)
            } else if t < 5 + after {
                (inputs(NEUTRAL, lr * 60), None)
            } else {
                (inputs(hold(5 + after), 0), None)
            }
        }
        Start::RunJump { back, run, hold: keep } => {
            let way = if back { -lr * STICK } else { lr * STICK };
            if t < run {
                (inputs(NEUTRAL, way), None)
            } else {
                (inputs(hold(run), if keep { way } else { 0 }), None)
            }
        }
        Start::Air { short, drift_until, double_at, fair_at } => {
            let stick = if t >= 8 && t < drift_until { lr * STICK } else { 0 };
            let mut buttons = if short {
                if t == 0 {
                    JUMP
                } else {
                    NEUTRAL
                }
            } else {
                hold(0)
            };
            if double_at == Some(t) {
                buttons = JUMP;
            }
            if fair_at == Some(t) {
                buttons = Buttons::from_bits_truncate(ATTACK.bits() | buttons.bits());
            }
            (inputs(buttons, stick), fair_at.map(|_| fair))
        }
        Start::Double { short, drift_until, double_at, stick, fair_at } => {
            let x = if t >= double_at { lr * STICK * stick } else if t >= 8 && t < drift_until { lr * STICK } else { 0 };
            let mut buttons = if short {
                if t == 0 {
                    JUMP
                } else {
                    NEUTRAL
                }
            } else {
                hold(0)
            };
            if t == double_at {
                buttons = JUMP;
            }
            if fair_at == Some(t) {
                buttons = Buttons::from_bits_truncate(ATTACK.bits() | buttons.bits());
            }
            (inputs(buttons, x), fair_at.map(|_| fair))
        }
        Start::WalkShort { stick } => {
            if t < CALIB_WALK_FRAMES {
                (inputs(NEUTRAL, lr * stick.min((t as i32 + 1) * CALIB_RAMP)), None)
            } else if t == CALIB_WALK_FRAMES {
                (inputs(JUMP, 0), None)
            } else {
                (inputs(NEUTRAL, 0), None)
            }
        }
    }
}

/// The fighter params the starts depend on.
unsafe fn calib_params(boma: &mut BattleObjectModuleAccessor) -> String {
    let mut text = String::from("G");
    for (name, hash) in [
        ("walk_speed_max", hash40("walk_speed_max")),
        ("ground_brake", hash40("ground_brake")),
        ("jump_speed_x", hash40("jump_speed_x")),
        ("jump_speed_x_mul", hash40("jump_speed_x_mul")),
        ("jump_speed_x_max", hash40("jump_speed_x_max")),
        ("jump_aerial_speed_x_mul", hash40("jump_aerial_speed_x_mul")),
        ("air_speed_x_stable", hash40("air_speed_x_stable")),
        ("air_accel_x_mul", hash40("air_accel_x_mul")),
        ("air_accel_x_add", hash40("air_accel_x_add")),
        ("air_brake_x", hash40("air_brake_x")),
        ("air_accel_y", hash40("air_accel_y")),
        ("air_speed_y_stable", hash40("air_speed_y_stable")),
        ("dive_speed_y", hash40("dive_speed_y")),
        ("dash_speed", hash40("dash_speed")),
        ("run_speed_max", hash40("run_speed_max")),
        ("run_accel_mul", hash40("run_accel_mul")),
        ("run_accel_add", hash40("run_accel_add")),
    ] {
        text.push_str(&format!(" {}={:.5}", name, WorkModule::get_param_float(boma, hash, 0)));
    }
    text
}

/// One frame of the calibration, from the partner's fighter hook.
unsafe fn calibrate(boma: &mut BattleObjectModuleAccessor, frame: u32, x: f32, y: f32, status: i32, motion: u64) {
    let n = CALIB_FRAME.fetch_add(1, Relaxed);
    let cases = CALIB_CASES.len() as u32 - CALIB_FROM;
    let index = n / CALIB_CASE_FRAMES;
    if index >= cases * CALIB_REPEATS {
        CALIBRATING.store(false, Relaxed);
        partner::set_owner(None);
        keep_line(format!("K f={} calibration=0", frame));
        flush();
        return;
    }
    let t = n % CALIB_CASE_FRAMES;
    let case = (CALIB_FROM + index % cases) as usize;
    if t == 0 {
        save_states::request_load();
    }
    if t < CALIB_SETTLE {
        partner::publish(inputs(NEUTRAL, 0), None);
        return;
    }
    if t == CALIB_SETTLE {
        RUN_LR.store(if PostureModule::lr(boma) < 0.0 { -1 } else { 1 }, Relaxed);
    }
    let (input, kind) = calib_input(CALIB_CASES[case], t - CALIB_SETTLE, RUN_LR.load(Relaxed));
    partner::publish(input, kind);
    keep_line(format!(
        "A c={} r={} t={} x={:.4} y={:.4} s={} sit={} m={:#x} mf={:.2} lr={} vx={:.4} vy={:.4} sx={:.3} jump={} air={} in={} iy={} b={:#x}",
        case,
        index / cases,
        t - CALIB_SETTLE,
        x,
        y,
        status,
        StatusModule::situation_kind(boma),
        motion,
        MotionModule::frame(boma),
        PostureModule::lr(boma),
        KineticModule::get_sum_speed_x(boma, *KINETIC_ENERGY_RESERVE_ATTRIBUTE_MAIN),
        KineticModule::get_sum_speed_y(boma, *KINETIC_ENERGY_RESERVE_ATTRIBUTE_MAIN),
        ControlModule::get_stick_x(boma),
        WorkModule::is_enable_transition_term(boma, *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_JUMP_SQUAT) as i32,
        WorkModule::is_enable_transition_term(boma, *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_ATTACK_AIR) as i32,
        input.lstick_x,
        input.lstick_y,
        input.buttons.bits(),
    ));
}

/// What the partner is doing as P1's hit lands, until the mod takes it. Frames are counted from the start of a cycle.
#[derive(Clone, Copy)]
enum PreRoll {
    /// Standing where the slot put it.
    Idle,
    /// Walking in world direction `stick`'s sign, ramped up to it, from frame `from`.
    Walk { stick: i32, from: u32 },
    Crouch { from: u32 },
    /// The stick at `stick` for three frames from `at`: a turn.
    Turn { at: u32, stick: i32 },
    /// A jump on `at`, held for a full hop unless `short`, drifting at `drift` from 8 frames on, and a double jump `double_after` later.
    Jump { at: u32, short: bool, drift: i32, double_after: Option<u32> },
    /// One frame of `buttons` and the stick at (`x`, `y`) on `at`: a jab or a tilt.
    Press { at: u32, buttons: Buttons, x: i32, y: i32 },
    /// Shield from `from` on.
    Shield { from: u32 },
    /// Shield for two frames from `at`, then the stick flicked to (`x`, `y`): a spot dodge or a roll.
    Dodge { at: u32, x: i32, y: i32 },
    /// A jump on `at`, held for a full hop unless `short`, and a neutral air `after` frames later.
    JumpAttack { at: u32, short: bool, after: u32 },
    /// Walking at `stick` for `frames` from `from`, then standing still.
    WalkFor { stick: i32, from: u32, frames: u32 },
}

// In a cycle, the scripted P1's launch is final 18 frames after its input (Switch: the fixed setup). The partner lets go this
// long after, if it wasn't taken.
const LAUNCH_AT: u32 = WATCH_TILT_AT + 18;
const PRE_ROLL_FROM: u32 = 40;
const PRE_ROLL_TO: u32 = LAUNCH_AT + 45;
// The first step to run: the earlier ones were run by an earlier sweep, when this is above 0.
const STARTS_FROM: u32 = 0;
// Or only these steps, in this order (their numbers in `start_case`, which their reps are tagged by), when not empty.
// For the short hop and double jump: walking, crouching, turning, in the air (after a full hop, a short hop and a double jump), and
// too far for a jump from where she stands. 146 cycles.
const STARTS_PICK: &[u32] = &[0, 3, 4, 10, 5, 6, 7, 25, 26, 27, 28];

fn start_id(step: u32) -> Option<u32> {
    if STARTS_PICK.is_empty() {
        Some(step + STARTS_FROM)
    } else {
        STARTS_PICK.get(step as usize).copied()
    }
}

/// A step of the starts sweep at cycle `phase` of it: what the partner does, the slot, and how many cycles the step is.
/// Slot 1 has Zelda facing you; slot 2 facing away, for her to turn around.
fn start_case(step: u32, phase: u32) -> Option<(PreRoll, SaveStateSlot, u32)> {
    use SaveStateSlot as Slot;
    let toward = -STICK; // the slots have you to her left
    let p = phase % 10;
    Some(match start_id(step)? {
        0 => (PreRoll::Walk { stick: toward, from: LAUNCH_AT - 15 - p * 3 }, Slot::S1, 20),
        1 => (PreRoll::Walk { stick: -70, from: LAUNCH_AT - 15 - p * 3 }, Slot::S1, 20),
        2 => (PreRoll::Walk { stick: STICK, from: LAUNCH_AT - 30 }, Slot::S1, 5),
        3 => (PreRoll::Crouch { from: LAUNCH_AT - 12 - p }, Slot::S1, 10),
        4 => (PreRoll::Turn { at: LAUNCH_AT - 10 + p, stick: -60 }, Slot::S2, 20),
        5 => (PreRoll::Jump { at: LAUNCH_AT - 55 + p * 5, short: false, drift: 0, double_after: None }, Slot::S1, 20),
        6 => (PreRoll::Jump { at: LAUNCH_AT - 40 + p * 3, short: true, drift: 0, double_after: None }, Slot::S1, 20),
        7 => (PreRoll::Jump { at: LAUNCH_AT - 45 + p * 3, short: false, drift: 0, double_after: Some(18) }, Slot::S1, 20),
        8 => (PreRoll::Jump { at: LAUNCH_AT - 50 + p * 4, short: false, drift: toward, double_after: None }, Slot::S1, 20),
        9 => (PreRoll::Jump { at: LAUNCH_AT - 50 + p * 4, short: false, drift: STICK, double_after: None }, Slot::S1, 20),
        // Facing away from you, so she has to turn around first.
        10 => (PreRoll::Idle, Slot::S2, 10),
        11 => (PreRoll::Walk { stick: STICK, from: LAUNCH_AT - 15 - p * 3 }, Slot::S2, 20),
        12 => (PreRoll::Walk { stick: 70, from: LAUNCH_AT - 15 - p * 3 }, Slot::S2, 20),
        13 => (PreRoll::Crouch { from: LAUNCH_AT - 12 - p }, Slot::S2, 10),
        // Busy when the hit connects, ten frames before the launch is final. Each ends at a spread of times around it.
        14 => (PreRoll::Press { at: LAUNCH_AT - 30 + p * 2, buttons: ATTACK, x: 0, y: 0 }, Slot::S1, 10),
        15 => (PreRoll::Press { at: LAUNCH_AT - 50 + p * 3, buttons: ATTACK, x: -TILT_STICK, y: 0 }, Slot::S1, 10),
        16 => (PreRoll::Press { at: LAUNCH_AT - 50 + p * 3, buttons: ATTACK, x: 0, y: TILT_STICK }, Slot::S1, 10),
        17 => (PreRoll::Press { at: LAUNCH_AT - 36 + p * 3, buttons: ATTACK, x: 0, y: -TILT_STICK }, Slot::S1, 10),
        18 => (PreRoll::Shield { from: LAUNCH_AT - 20 - p * 2 }, Slot::S1, 10),
        19 => (PreRoll::Dodge { at: LAUNCH_AT - 30 + p * 2, x: 0, y: -STICK }, Slot::S1, 10),
        20 => (PreRoll::Dodge { at: LAUNCH_AT - 36 + p * 3, x: STICK, y: 0 }, Slot::S1, 10),
        21 => (PreRoll::Jump { at: LAUNCH_AT - 44 + p * 2, short: true, drift: 0, double_after: None }, Slot::S1, 10),
        22 => (PreRoll::JumpAttack { at: LAUNCH_AT - 50 + p * 2, short: true, after: 8 }, Slot::S1, 10),
        23 => (PreRoll::JumpAttack { at: LAUNCH_AT - 50 + p * 2, short: false, after: 20 }, Slot::S1, 10),
        24 => (PreRoll::Dodge { at: LAUNCH_AT - 36 + p * 3, x: toward, y: 0 }, Slot::S1, 10),
        // Too far to reach with a jump from where she is. Slots 3 and 5 have her 30 and 50 further from you than slot 1, facing you.
        25 => (PreRoll::Idle, Slot::S3, 3),
        26 => (PreRoll::Idle, Slot::S5, 3),
        27 => (PreRoll::WalkFor { stick: -70, from: PRE_ROLL_FROM, frames: 4 + p * 3 }, Slot::S5, 10),
        28 => (PreRoll::WalkFor { stick: 70, from: PRE_ROLL_FROM, frames: 4 + p * 2 }, Slot::S3, 10),
        _ => return None,
    })
}

fn current_start() -> Option<(PreRoll, SaveStateSlot, u32)> {
    let mut done = WATCH_CYCLES.load(Relaxed);
    let mut step = 0;
    while let Some((.., cycles)) = start_case(step, 0) {
        if done < cycles {
            return start_case(step, done);
        }
        done -= cycles;
        step += 1;
    }
    None
}

fn pre_roll_input(case: PreRoll, t: u32) -> MappedInputs {
    match case {
        PreRoll::Walk { stick, from } if t >= from => {
            inputs(NEUTRAL, stick.signum() * stick.abs().min(((t - from) as i32 + 1) * CALIB_RAMP))
        }
        PreRoll::Crouch { from } if t >= from => inputs_xy(NEUTRAL, 0, -STICK),
        PreRoll::Turn { at, stick } if t >= at && t < at + 3 => inputs(NEUTRAL, stick),
        PreRoll::Jump { at, short, drift, double_after } => {
            let since = t.wrapping_sub(at);
            let mut buttons = if t >= at && since < (if short { 1 } else { JUMP_HOLD_FRAMES }) { JUMP } else { NEUTRAL };
            if t >= at && double_after == Some(since) {
                buttons = JUMP;
            }
            inputs(buttons, if t >= at && since >= 8 { drift } else { 0 })
        }
        PreRoll::WalkFor { stick, from, frames } if t >= from && t < from + frames => inputs(NEUTRAL, stick),
        PreRoll::Press { at, buttons, x, y } if t == at => inputs_xy(buttons, x, y),
        PreRoll::Shield { from } if t >= from => inputs(SHIELD, 0),
        PreRoll::Dodge { at, .. } if t >= at && t < at + 2 => inputs(SHIELD, 0),
        PreRoll::Dodge { at, x, y } if t >= at + 2 && t < at + 5 => inputs_xy(SHIELD, x, y),
        PreRoll::JumpAttack { at, short, after } if t >= at => {
            let since = t - at;
            if since == after {
                inputs(ATTACK, 0)
            } else if since < (if short { 1 } else { JUMP_HOLD_FRAMES }) {
                inputs(JUMP, 0)
            } else {
                inputs(NEUTRAL, 0)
            }
        }
        _ => inputs(NEUTRAL, 0),
    }
}

/// Once a frame, from the partner's fighter hook, during the starts sweep. The return takes over when it stops or takes the partner.
fn pre_roll() {
    if returns::is_taken() || returns::is_held() {
        return;
    }
    let t = WATCH_FRAME.load(Relaxed);
    let Some((case, ..)) = current_start() else {
        STARTS_SWEEPING.store(false, Relaxed);
        partner::set_owner(None);
        return;
    };
    if !(PRE_ROLL_FROM..PRE_ROLL_TO).contains(&t) {
        if partner::owns(ENTRY) {
            partner::set_owner(None);
        }
        return;
    }
    if !partner::owns(ENTRY) {
        partner::set_owner(Some(ENTRY));
    }
    partner::publish(pre_roll_input(case, t), None);
}

/// A step of the At The Hit sweep: the rows and slot, for this many cycles.
fn watch_step(step: u32) -> Option<(PartnerStimulus, Delay, SaveStateSlot, u32)> {
    use PartnerStimulus as Stim;
    use SaveStateSlot as Slot;
    if STARTS_SWEEPING.load(Relaxed) {
        return start_case(step, 0).map(|(_, slot, cycles)| (Stim::MOVE_START, Delay::D15, slot, cycles));
    }
    Some(match step {
        0 => (Stim::MOVE_START, Delay::D15, Slot::S1, 100),
        1 => (Stim::CONTACT, Delay::D0, Slot::S1, 20),
        2 => (Stim::all(), Delay::all(), Slot::S1, 30),
        3 => (Stim::MOVE_START, Delay::D15, Slot::S4, 20), // your pass misses
        _ => return None,
    })
}

/// Once a frame during the At The Hit sweep: loads the save state at the start of each cycle, and sets the rows for its step.
fn watch_sweep() {
    if read_with(&MENU, |m| m.partner_takeover) != PartnerTakeover::AT_THE_HIT {
        return;
    }
    let t = WATCH_FRAME.fetch_add(1, Relaxed);
    if t == 0 {
        let mut done = WATCH_CYCLES.load(Relaxed);
        let mut step = 0;
        while let Some((.., cycles)) = watch_step(step) {
            if done < cycles {
                break;
            }
            done -= cycles;
            step += 1;
        }
        if SWEEP_STEP.swap(step, Relaxed) != step {
            keep_line(format!("Y f={} watch_step={}", FRAME.load(Relaxed), step));
            let (stimulus, reaction, slot) = match watch_step(step) {
                Some((stimulus, reaction, slot, _)) => (stimulus, reaction, slot),
                None => {
                    QUIET.store(true, Relaxed);
                    rep::set_logging(false);
                    (PartnerStimulus::MOVE_START, Delay::D15, SaveStateSlot::S1)
                }
            };
            rep::set_tag(if STARTS_SWEEPING.load(Relaxed) { start_id(step).map_or(51, |id| id + 51) } else { step + 41 });
            let mut menu = lock_write(&MENU);
            menu.partner_stimulus = stimulus;
            menu.partner_reaction = reaction;
            menu.save_state_slot = slot;
        }
        save_states::request_load();
    }
    if t + 1 >= WATCH_CYCLE_FRAMES {
        WATCH_FRAME.store(0, Relaxed);
        WATCH_CYCLES.fetch_add(1, Relaxed);
    }
}

/// Sets the Partner rows for this point in the sweep, and turns the Partner row off at the end.
fn sweep() {
    let step = (feeder::reps_finished() - SWEEP_BASE.load(Relaxed)) / SWEEP_REPS;
    if SWEEP_STEP.swap(step, Relaxed) == step {
        return;
    }
    let mut menu = lock_write(&MENU);
    if step >= SWEEP_STEPS {
        menu.partner = PartnerFighter::OFF;
        SWEEPING.store(false, Relaxed);
        return;
    }
    menu.partner = PartnerFighter::P3;
    menu.partner_throws =
        [PartnerThrow::FORWARD, PartnerThrow::BACK, PartnerThrow::UP, PartnerThrow::DOWN][(step / 5) as usize];
    menu.partner_pummels = [
        PartnerPummels::ZERO,
        PartnerPummels::ONE,
        PartnerPummels::TWO,
        PartnerPummels::THREE,
        PartnerPummels::all(),
    ][(step % 5) as usize];
}

/// Once per frame, from the input mapping hook for P1.
pub fn on_input_frame(p1: &Controller) {
    let frame = FRAME.fetch_add(1, Relaxed) + 1;
    if read_with(&MENU, |m| m.partner) != PartnerFighter::OFF && !rep::logging() && !QUIET.load(Relaxed) {
        rep::set_logging(true);
    }
    if SWEEPING.load(Relaxed) {
        sweep();
    }
    if RETURN_SWEEPING.load(Relaxed) {
        return_sweep();
    }
    if WATCH_SWEEPING.load(Relaxed) {
        watch_sweep();
    }
    // The D-pad also moves the menus: it only drives the script while neither is open.
    let menu_open = read(&VANILLA_MENU_ACTIVE) || read(&QUICK_MENU_ACTIVE);
    if !menu_open {
        handle_dpad(p1, frame);
    }
    let settle = SETTLE.load(Relaxed);
    if settle > 0 {
        SETTLE.store(settle - 1, Relaxed);
        if settle == 1 {
            flush();
        }
    }
    let big = LINES.lock().map_or(false, |l| l.len() > FLUSH_BYTES);
    if big || frame % 1800 == 0 {
        flush();
    }
}

fn handle_dpad(p1: &Controller, frame: u32) {
    if p1.current_buttons.zl() || p1.current_buttons.zr() {
        return; // the mod's combos
    }
    if p1.just_down.dpad_up() {
        let next = (TRIGGER.load(Relaxed) + 1) % TRIGGERS;
        TRIGGER.store(next, Relaxed);
        line(format!("Q f={} trigger={}", frame, next));
    }
    if p1.just_down.dpad_left() {
        set_owned(!partner::owns(ENTRY));
    }
    if p1.just_down.dpad_down() {
        let next = (SCENARIO.load(Relaxed) + 1) % SCENARIOS;
        SCENARIO.store(next, Relaxed);
        line(format!("N f={} scenario={}", frame, next));
    }
    if p1.just_down.dpad_right() && SCENARIO.load(Relaxed) == SCRIPTED_P1 {
        let on = !P1_SCRIPTED.load(Relaxed);
        P1_SCRIPTED.store(on, Relaxed);
        keep_line(format!("K f={} scripted_p1={}", frame, on as i32));
    } else if p1.just_down.dpad_right() && [WATCH_SWEEP, STARTS_SWEEP].contains(&SCENARIO.load(Relaxed)) {
        STARTS_SWEEPING.store(SCENARIO.load(Relaxed) == STARTS_SWEEP, Relaxed);
        P1_SCRIPTED.store(true, Relaxed);
        QUIET.store(false, Relaxed);
        SWEEP_STEP.store(u32::MAX, Relaxed);
        WATCH_FRAME.store(0, Relaxed);
        WATCH_CYCLES.store(0, Relaxed);
        rep::set_tag(0);
        lock_write(&MENU).partner_takeover = PartnerTakeover::AT_THE_HIT;
        WATCH_SWEEPING.store(true, Relaxed);
        keep_line(format!("K f={} watch_sweep=1", frame));
    } else if p1.just_down.dpad_right() && SCENARIO.load(Relaxed) == TAKEOVER {
        let mut menu = lock_write(&MENU);
        menu.partner_takeover = if menu.partner_takeover == PartnerTakeover::AT_THE_HIT {
            PartnerTakeover::WHOLE_DRILL
        } else {
            PartnerTakeover::AT_THE_HIT
        };
        keep_line(format!("K f={} takeover={}", frame, menu.partner_takeover));
    } else if p1.just_down.dpad_right() && SCENARIO.load(Relaxed) == JUMP_ROW {
        let mut menu = lock_write(&MENU);
        menu.partner_jump = match menu.partner_jump {
            PartnerJump::AUTO => PartnerJump::FULL_HOP,
            PartnerJump::FULL_HOP => PartnerJump::SHORT_HOP,
            PartnerJump::SHORT_HOP => PartnerJump::DOUBLE_JUMP,
            _ => PartnerJump::AUTO,
        };
        keep_line(format!("K f={} jump={}", frame, menu.partner_jump));
    } else if p1.just_down.dpad_right() && SCENARIO.load(Relaxed) == MOVE_ROW {
        let mut menu = lock_write(&MENU);
        menu.partner_move = match menu.partner_move {
            PartnerMove::AUTO => PartnerMove::FORWARD_AIR,
            PartnerMove::FORWARD_AIR => PartnerMove::BACK_AIR,
            PartnerMove::BACK_AIR => PartnerMove::FAIR_SWEET_SPOT,
            PartnerMove::FAIR_SWEET_SPOT => PartnerMove::BAIR_SWEET_SPOT,
            _ => PartnerMove::AUTO,
        };
        keep_line(format!("K f={} move={}", frame, menu.partner_move));
    } else if p1.just_down.dpad_right() && [RETURN_SWEEP, TWO_OPPONENT_SWEEP].contains(&SCENARIO.load(Relaxed)) {
        SWEEP_TABLE.store((SCENARIO.load(Relaxed) == TWO_OPPONENT_SWEEP) as u32, Relaxed);
        P1_SCRIPTED.store(true, Relaxed);
        QUIET.store(false, Relaxed);
        SWEEP_BASE.store(feeder::reps_finished() + 1, Relaxed);
        SWEEP_STEP.store(u32::MAX, Relaxed);
        rep::set_tag(0);
        RETURN_SWEEPING.store(true, Relaxed);
        keep_line(format!("K f={} return_sweep=1", frame));
    } else if p1.just_down.dpad_right() && SCENARIO.load(Relaxed) == PLANNING {
        let on = !PLANNING_ON.load(Relaxed);
        PLANNING_ON.store(on, Relaxed);
        returns::set_planning(on);
        keep_line(format!("K f={} planning={}", frame, on as i32));
    } else if p1.just_down.dpad_right() && SCENARIO.load(Relaxed) == BEHAVIOR_PROBE {
        PROBING.store(true, Relaxed);
        keep_line(format!("K f={} probe=1", frame));
    } else if p1.just_down.dpad_right() && SCENARIO.load(Relaxed) == START_CALIBRATION {
        partner::set_owner(Some(ENTRY));
        CALIB_FRAME.store(0, Relaxed);
        CALIBRATING.store(true, Relaxed);
        keep_line(format!("K f={} calibration=1", frame));
    } else if p1.just_down.dpad_right() && SCENARIO.load(Relaxed) == FEEDER_SWEEP {
        SWEEP_BASE.store(feeder::reps_finished(), Relaxed);
        SWEEP_STEP.store(u32::MAX, Relaxed);
        SWEEPING.store(true, Relaxed);
    } else if p1.just_down.dpad_right() {
        if !partner::owns(ENTRY) {
            set_owned(true);
        }
        let scenario = SCENARIO.load(Relaxed);
        if [REP_LOOP_LOGGED, REP_LOOP_UNLOGGED, REP_LOOP_FTILT, REP_LOOP_FAIR_STILL, REP_LOOP_BAIR_STILL].contains(&scenario) {
            // A load trigger would cut every rep short. Opening the mod menu (D-pad Up + B) steps the trigger too.
            TRIGGER.store(NO_TRIGGER, Relaxed);
            rep::set_logging(scenario != REP_LOOP_UNLOGGED);
            let looped = match scenario {
                REP_LOOP_FTILT => FTILT,
                REP_LOOP_FAIR_STILL => FAIR_STILL,
                REP_LOOP_BAIR_STILL => BAIR_STILL,
                _ => FAIR,
            };
            LOOP_SCENARIO.store(looped, Relaxed);
            LOOPING.store(true, Relaxed);
            return;
        }
        SCRIPT_FRAME.store(0, Relaxed);
        RUN.fetch_add(1, Relaxed);
        RUNNING.store(true, Relaxed);
    }
}

/// From the input mapping hook for P1, last: the scripted P1 replaces P1's input on the frame of its forward tilt.
pub fn on_p1_mapped(out: *mut MappedInputs) {
    if !P1_SCRIPTED.load(Relaxed) {
        return;
    }
    if WATCH_SWEEPING.load(Relaxed) && read_with(&MENU, |m| m.partner_takeover) == PartnerTakeover::AT_THE_HIT {
        if WATCH_FRAME.load(Relaxed) == WATCH_TILT_AT {
            unsafe {
                *out = inputs(ATTACK, TILT_STICK * P1_LR.load(Relaxed));
            }
        }
        return;
    }
    if rep::state() != rep::RepState::Running {
        return;
    }
    // The counter ticks in the first fighter hook of a frame, so here it's still the frame before's: the same each rep.
    if frame_counter::ingame_frames().wrapping_sub(rep::ready_frame()) == P1_TILT_AFTER {
        unsafe {
            *out = inputs(ATTACK, TILT_STICK * P1_LR.load(Relaxed));
        }
    }
}

/// A fighter's values were just saved in a save state.
pub fn on_saved(entry: i32, x: f32, y: f32, lr: f32, percent: f32, situation: i32) {
    SETTLE.store(SETTLE_FRAMES, Relaxed);
    keep_line(format!(
        "V f={} entry={} x={:.4} y={:.4} lr={} dmg={:.4} situation={}",
        FRAME.load(Relaxed),
        entry,
        x,
        y,
        lr,
        percent,
        situation
    ));
}

/// Whether the selected trigger has happened, for a fighter's hook.
unsafe fn trigger_fired(trigger: u32, entry: i32, module_accessor: &mut BattleObjectModuleAccessor) -> bool {
    match trigger {
        SCRIPT_FRAME_30 => RUNNING.load(Relaxed) && SCRIPT_FRAME.load(Relaxed) == 30 && entry == ENTRY,
        P2_HITLAG => entry == 1 && StopModule::is_stop(module_accessor),
        P2_LAUNCHED => {
            entry == 1
                && crate::common::is_in_hitstun(module_accessor)
                && StatusModule::situation_kind(module_accessor) == *SITUATION_KIND_AIR
                && !StopModule::is_stop(module_accessor)
        }
        P2_THROWN => entry == 1 && StatusModule::status_kind(module_accessor) == *FIGHTER_STATUS_KIND_THROWN,
        P3_KO => entry == ENTRY && crate::common::is_dead(module_accessor),
        P1_KO => entry == 0 && crate::common::is_dead(module_accessor),
        _ => false,
    }
}

unsafe fn article_mask(module_accessor: &mut BattleObjectModuleAccessor) -> u64 {
    let mut mask = 0u64;
    for id in 0..=0x25 {
        if ArticleModule::is_exist(module_accessor, id) {
            mask |= 1 << id;
        }
    }
    mask
}

/// The control hook wrote the partner's input.
pub fn on_write(input: MappedInputs) {
    if RUNNING.load(Relaxed) {
        line(format!("W f={} buttons={:#x} lx={}", FRAME.load(Relaxed), input.buttons.bits(), input.lstick_x));
    }
}

/// From the fighter hook, which can run several times a frame: the first call per fighter per frame does the work.
pub unsafe fn on_fighter_hook(module_accessor: &mut BattleObjectModuleAccessor) {
    let entry = WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    if !(0..4).contains(&entry) || app::utility::get_kind(module_accessor) == *FIGHTER_KIND_NANA {
        return;
    }
    let frame = FRAME.load(Relaxed);
    let status = StatusModule::status_kind(module_accessor);
    let motion = MotionModule::motion_kind(module_accessor);
    if LAST_STATUS[entry as usize].swap(status, Relaxed) != status {
        line(format!("S f={} entry={} status={} motion={:#x}", frame, entry, status, motion));
    }
    if LAST_FRAME[entry as usize].swap(frame, Relaxed) == frame {
        return;
    }
    let (x, y) = (PostureModule::pos_x(module_accessor), PostureModule::pos_y(module_accessor));
    if entry == 0 {
        P1_LR.store(if PostureModule::lr(module_accessor) < 0.0 { -1 } else { 1 }, Relaxed);
    }
    if entry > 0 && PROBING.load(Relaxed) {
        if let Some((mode, stored)) = crate::training::doubles::ai_mode_of(entry) {
            let key = ((status as u32 & 0xffff) << 16) | ((mode as u32) << 8) | stored as u32;
            if LAST_PROBE[entry as usize].swap(key, Relaxed) != key {
                keep_line(format!("B f={} e={} s={} mode={} stored={} x={:.2} y={:.2}", frame, entry, status, mode, stored, x, y));
            }
        }
    }
    if entry == ENTRY && STARTS_SWEEPING.load(Relaxed) {
        pre_roll();
    }
    if entry == ENTRY && CALIBRATING.load(Relaxed) {
        if CALIB_FRAME.load(Relaxed) == 0 {
            let params = calib_params(module_accessor);
            keep_line(params);
        }
        calibrate(module_accessor, frame, x, y, status, motion);
    }

    // Save state loads: when one began and ended, and every fighter per frame around it.
    let loading = save_states::is_loading();
    if entry == 0 {
        if loading != WAS_LOADING.swap(loading, Relaxed) {
            if loading {
                LOADS.fetch_add(1, Relaxed);
                // The partner lets go during a reset, as a rep does.
                if !LOOPING.load(Relaxed) {
                    RUNNING.store(false, Relaxed);
                    partner::publish(MappedInputs::empty(), None);
                }
            }
            line(format!("L f={} loading={} n={}", frame, loading as i32, LOADS.load(Relaxed)));
            if !loading {
                TRIGGER_READY.store(true, Relaxed);
            }
        }
        if loading {
            LOAD_WINDOW.store(LOAD_WINDOW_AFTER, Relaxed);
        } else {
            let window = LOAD_WINDOW.load(Relaxed);
            if window > 0 {
                LOAD_WINDOW.store(window - 1, Relaxed);
                if window == 1 {
                    SETTLE.store(1, Relaxed);
                }
            }
        }
    }
    if LOAD_WINDOW.load(Relaxed) > 0 {
        line(format!(
            "P f={} n={} entry={} x={:.4} y={:.4} lr={} dmg={:.4} status={} situation={} vx={:.4} vy={:.4} arts={:#x}",
            frame,
            LOADS.load(Relaxed),
            entry,
            x,
            y,
            PostureModule::lr(module_accessor),
            DamageModule::damage(module_accessor, 0),
            status,
            StatusModule::situation_kind(module_accessor),
            KineticModule::get_sum_speed_x(module_accessor, *KINETIC_ENERGY_RESERVE_ATTRIBUTE_MAIN),
            KineticModule::get_sum_speed_y(module_accessor, *KINETIC_ENERGY_RESERVE_ATTRIBUTE_MAIN),
            article_mask(module_accessor),
        ));
    }
    let trigger = TRIGGER.load(Relaxed);
    if trigger != NO_TRIGGER && !loading && TRIGGER_READY.load(Relaxed) && trigger_fired(trigger, entry, module_accessor) {
        TRIGGER_READY.store(false, Relaxed);
        line(format!(
            "C f={} trigger={} entry={} status={} arts={:#x} stop={}",
            frame,
            trigger,
            entry,
            status,
            article_mask(module_accessor),
            StopModule::is_stop(module_accessor) as i32
        ));
        save_states::request_load();
    }

    if entry == ENTRY && LOOPING.load(Relaxed) {
        match rep::state() {
            rep::RepState::Idle => rep::begin(),
            rep::RepState::Running => {
                if !RUNNING.load(Relaxed) && !REP_SCRIPT_STARTED.swap(true, Relaxed) {
                    SCRIPT_FRAME.store(0, Relaxed);
                    RUNNING.store(true, Relaxed);
                } else if !RUNNING.load(Relaxed) {
                    REP_SCRIPT_STARTED.store(false, Relaxed);
                    rep::end("script");
                }
            }
            _ => {}
        }
    }
    let running = RUNNING.load(Relaxed);
    if running && entry != ENTRY {
        line(format!("O f={} entry={} x={:.4} y={:.4} status={}", frame, entry, x, y, status));
    }
    if entry != ENTRY || !partner::owns(ENTRY) || !running {
        return;
    }

    let f = SCRIPT_FRAME.fetch_add(1, Relaxed);
    let scenario = if LOOPING.load(Relaxed) { LOOP_SCENARIO.load(Relaxed) } else { SCENARIO.load(Relaxed) };
    if f == 0 {
        RUN_LR.store(if PostureModule::lr(module_accessor) < 0.0 { -1 } else { 1 }, Relaxed);
        line(format!("R f={} run={} scenario={} lr={}", frame, RUN.load(Relaxed), scenario, RUN_LR.load(Relaxed)));
    }
    let mut mask = 0u32;
    for id in 0..8 {
        if AttackModule::is_attack(module_accessor, id, false) {
            mask |= 1 << id;
        }
    }
    line(format!(
        "F f={} run={} sf={} x={:.4} y={:.4} status={} motion={:#x} lr={} mask={:#x}",
        frame,
        RUN.load(Relaxed),
        f,
        x,
        y,
        status,
        motion,
        PostureModule::lr(module_accessor),
        mask,
    ));
    match script(scenario, f, RUN_LR.load(Relaxed)) {
        Some((input, kind)) => partner::publish(input, kind),
        None => {
            partner::publish(inputs(NEUTRAL, 0), None);
            RUNNING.store(false, Relaxed);
            line(format!("E f={} run={}", frame, RUN.load(Relaxed)));
            SETTLE.store(SETTLE_FRAMES, Relaxed);
        }
    }
}
