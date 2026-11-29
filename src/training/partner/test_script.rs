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
//! - CY: a rep list's cycle: its load ended (and the frames skipped), every fighter at the pre-roll's start and at P1's input,
//!   and the cycle ended early.
//!
//! The script runs in the fighter hook and publishes one input per frame, so an input published on frame N is written by
//! the control call on frame N + 1. That's the path the partner's planner will use.

use core::sync::atomic::{AtomicBool, AtomicI32, AtomicU32, AtomicU64, AtomicUsize, Ordering::Relaxed};
use std::io::Write;
use std::sync::Mutex;

use smash::app::{self, lua_bind::*, BattleObjectModuleAccessor};
use smash::hash40;
use smash::phx::{Hash40, Vector3f};
use smash::lib::lua_const::*;

use training_mod_sync::*;

use crate::common::consts::{
    Delay, Direction, PartnerDrill, PartnerFighter, PartnerLineUp, PartnerStartPosition, PartnerGrabFacing, PartnerJump, PartnerMove, PartnerPositioning, PartnerPummels, PartnerStimulus, PartnerTakeover, PartnerThrow,
    SaveStateSlot,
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
/// Frames a full hop's jump is held from its press: through the partner's squat (returns::jump_hold_frames_of: 6, Kazuya 9), set
/// from its fighter kind when each run starts.
static JUMP_HOLD: AtomicU32 = AtomicU32::new(6);
fn jump_hold() -> u32 {
    JUMP_HOLD.load(Relaxed)
}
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
const SCENARIOS: u32 = 47;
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
const MOVE_ROW: u32 = 27; // Right steps the Return Move row: Auto, Forward Air, Back Air, Fair Sweet Spot, Bair Sweet Spot,
// Neutral Air, Up Air, Down Air, Dair Meteor, Auto...
const NAIR_STILL: u32 = 28; // full hop and neutral air with the stick neutral throughout: no drift (capturing it for the return)
const UAIR_STILL: u32 = 29; // the same, up air
const DAIR_STILL: u32 = 30; // the same, down air
const REP_LOOP_AIRS_STILL: u32 = 31; // reps of those three in turn, with the drill log on
const KIT_CAPTURE: u32 = 32; // reps of KIT_ITEMS in turn, with the drill log on: one pass captures a fighter's jumps and aerials
const KIT_GROUND: u32 = 33; // reps of KIT_GROUND_ITEMS in turn, the drill log on: the same for jab, tilts, smashes, dash attack, grab
const KIT_MOVE: u32 = 34; // reps of KIT_MOVE_ITEMS in turn, the drill log on: drift, running jumps, double jump drift, early aerials
const KIT_SPECIAL: u32 = 35; // reps of KIT_SPECIAL_ITEMS in turn, the drill log on: Zelda's specials, how they move her and their boxes
const KIT_DINS: u32 = 36; // reps of KIT_DINS_ITEMS in turn, the drill log on: Din's Fire, the fireball's path and blast (A lines)
const KIT_PHANTOM: u32 = 37; // reps of KIT_PHANTOM_ITEMS in turn, the drill log on: the Phantom by charge, its attack and path (A lines)
const KIT_DINS_AGES: u32 = 38; // reps of KIT_DINS_AGE_ITEMS: Din's Fire let go at each age that lands it on a CPU 60 ahead (its damage)
const KIT_PHANTOM_FORMS: u32 = 39; // reps of KIT_PHANTOM_FORM_ITEMS: each Phantom attack and charge, for a CPU close in front (damage)
const SPECIAL_SWEEP: u32 = 40; // Right: the return sweep's third table, for Zelda's specials (set the Return Move row first)
const SPECIAL_WATCH_SWEEP: u32 = 41; // Right: At The Hit, the scripted P1, with the specials table (Zelda on Stop: she stands still)
const AIR_SPECIAL_SWEEP: u32 = 42; // Right: the starts sweep's jumps (AIR_PICK), for her specials from the air (the Return Move row on Auto)
const KIT_SPECIAL_MOVING: u32 = 43; // reps of KIT_SPECIAL_MOVING_ITEMS in turn, the drill log on: her specials with speed across
const MOVING_SPECIAL_SWEEP: u32 = 44; // Right: the starts sweep's moving starts (MOVING_PICK), for her specials with speed across
const KIT_SLINGSHOT: u32 = 45; // reps of KIT_SLING_ITEMS in turn, the drill log on: a run turned around into a jump (the slingshot)
const KIT_PLATFORM: u32 = 46; // reps of KIT_PLAT_ITEMS in turn, the drill log on: drops through a platform (a platform stage)
// Not on the D-pad, only in KIT_CAPTURE's cycle: a full hop, a short hop, and a full hop with a double jump, no attack, no drift.
const KIT_FULL_HOP: u32 = 100;
const KIT_SHORT_HOP: u32 = 101;
const KIT_DOUBLE: u32 = 102;
const KIT_DOUBLE_AT: u32 = 20; // the double jump's press, by script frame: airborne frame 16 of the full hop
const KIT_DOUBLE_RUN_FRAMES: u32 = 200;
const AIRS_ITEMS: [u32; 3] = [NAIR_STILL, UAIR_STILL, DAIR_STILL];
const KIT_ITEMS: [u32; 8] = [KIT_FULL_HOP, KIT_SHORT_HOP, KIT_DOUBLE, NAIR_STILL, FAIR_STILL, BAIR_STILL, UAIR_STILL, DAIR_STILL];
// Only in KIT_GROUND's cycle. Each presses on script frame KIT_PRESS_AT from standing. The dash attacks go forward then back, so the
// pass stays where it started.
const KIT_JAB: u32 = 103;
const KIT_FTILT: u32 = 104;
const KIT_UTILT: u32 = 105;
const KIT_DTILT: u32 = 106;
const KIT_FSMASH: u32 = 107;
const KIT_USMASH: u32 = 108;
const KIT_DSMASH: u32 = 109;
const KIT_DASH_ATTACK: u32 = 110;
const KIT_DASH_ATTACK_BACK: u32 = 111;
const KIT_GRAB: u32 = 112;
const KIT_GROUND_ITEMS: [u32; 10] =
    [KIT_JAB, KIT_FTILT, KIT_UTILT, KIT_DTILT, KIT_FSMASH, KIT_USMASH, KIT_DSMASH, KIT_DASH_ATTACK, KIT_DASH_ATTACK_BACK, KIT_GRAB];
// Milestone 3 groundwork (2026-11-18), in KIT_GROUND's cycle after its attacks (kit_ground_move): ground movement from standing.
// Walks at three sticks (40, 80, and ramped to 100 of 127, all under the dash's 0.85); dashes let go after 3, 9 and 20 script
// frames; a dash back held into a run, then its brake; a dash turned back after 5 (the turn dash); a pivot (5 forward, 1 back,
// let go) into a forward tilt; a standing turn, alone and into a forward tilt; up and forward smashes pressed 2 and 8 (up) or 2
// and 6 (forward) frames into the dash; a dash attack on its second frame; a dash attack and an up smash from a run back; a tilt
// pressed in the dash, after the dash is let go, and in a run's brake. Long runs go back, away from the target 60 units ahead.
const KIT_GM_WALK_SLOW: u32 = 250;
const KIT_GM_WALK_MID: u32 = 251;
const KIT_GM_WALK_RAMP: u32 = 252;
const KIT_GM_DASH_3: u32 = 253;
const KIT_GM_DASH_9: u32 = 254;
const KIT_GM_DASH_20: u32 = 255;
const KIT_GM_RUN_BACK: u32 = 256;
const KIT_GM_DASH_BACK_5: u32 = 257;
const KIT_GM_PIVOT_FTILT: u32 = 258;
const KIT_GM_TURN: u32 = 259;
const KIT_GM_TURN_FTILT: u32 = 260;
const KIT_GM_DASH_USMASH_2: u32 = 261;
const KIT_GM_DASH_USMASH_8: u32 = 262;
const KIT_GM_DASH_FSMASH_2: u32 = 263;
const KIT_GM_DASH_FSMASH_6: u32 = 264;
const KIT_GM_DASH_ATTACK_1: u32 = 265;
const KIT_GM_RUN_ATTACK_BACK: u32 = 266;
const KIT_GM_RUN_USMASH_BACK: u32 = 267;
const KIT_GM_DASH_FTILT: u32 = 268;
const KIT_GM_DASH_STOP_FTILT: u32 = 269;
const KIT_GM_BRAKE_FTILT_BACK: u32 = 270;
// Milestone 3, walk starts and more (2026-11-20, the user: "there is an optimal way to accel into a walk without triggering a
// dash"; "full stick is safe on third frame pretty sure but verify with capture"). Walks with the stick just under the dash's 0.85
// (107 of 127) for 1, 2 or 3 frames and then full, 107 throughout, and 100 then full on the 3rd; out of that walk (12 frames, full on
// the 3rd) each attack; a dash back held 8 frames, then the stick flicked toward the target with A at once (0) or a tilt 1 to 3
// frames after the flick (the turn dash's first frames: SmashWiki says they cancel into any ground move, keeping some momentum),
// and a down smash 1 after; a dash back from standing with a tilt back on the next frame; and the jab, the down tilt and the
// smashes out of a run's brake (the forward tilt's is KIT_GM_BRAKE_FTILT_BACK). Walks go toward the target, the rest away first.
const KIT_GM_WALK_OPT2: u32 = 271;
const KIT_GM_WALK_OPT3: u32 = 272;
const KIT_GM_WALK_OPT4: u32 = 273;
const KIT_GM_WALK_107: u32 = 274;
const KIT_GM_WALK_OPT3_100: u32 = 275;
const KIT_GM_WALK_JAB: u32 = 276;
const KIT_GM_WALK_FTILT: u32 = 277;
const KIT_GM_WALK_UTILT: u32 = 278;
const KIT_GM_WALK_DTILT: u32 = 279;
const KIT_GM_WALK_FSMASH: u32 = 280;
const KIT_GM_WALK_USMASH: u32 = 281;
const KIT_GM_WALK_DSMASH: u32 = 282;
const KIT_GM_DBACK_TURN_SMASHIN_0: u32 = 283;
const KIT_GM_DBACK_TURN_FTILT_1: u32 = 284;
const KIT_GM_DBACK_TURN_FTILT_2: u32 = 285;
const KIT_GM_DBACK_TURN_FTILT_3: u32 = 286;
const KIT_GM_DBACK_TURN_DSMASH_1: u32 = 287;
const KIT_GM_SBACK_FTILT_1: u32 = 288;
const KIT_GM_BRAKE_JAB_BACK: u32 = 289;
const KIT_GM_BRAKE_DSMASH_BACK: u32 = 290;
const KIT_GM_BRAKE_FSMASH_BACK: u32 = 291;
const KIT_GM_BRAKE_USMASH_BACK: u32 = 292;
const KIT_GM_BRAKE_DTILT_BACK: u32 = 293;
// Straight out of a run (the user, 2026-11-20: "you can do a tilt or smash attack directly out of run without a brake first"):
// a run back for 30 script frames, then on the next each tilt, the jab, the down tilt after a 2-frame crouch, and the forward
// smash both ways and the down smash (KIT_GM_RUN_ATTACK_BACK and KIT_GM_RUN_USMASH_BACK have the dash attack and the up smash).
const KIT_GM_RUN_FTILT_BACK: u32 = 294;
const KIT_GM_RUN_UTILT_BACK: u32 = 295;
const KIT_GM_RUN_DTILT_BACK: u32 = 296;
const KIT_GM_RUN_CROUCH_DTILT_BACK: u32 = 297;
const KIT_GM_RUN_FSMASH_BACK: u32 = 298;
const KIT_GM_RUN_DSMASH_BACK: u32 = 299;
const KIT_GM_RUN_JAB_BACK: u32 = 300;
const KIT_GM_RUN_FSMASH_TURN: u32 = 301;
// The user's inputs (2026-11-20): "try c-stick out of run in a capture. if you do cstick up out of an initial dash you can get an
// instant dash attack. if you are looking for smash attack or tilt out of running, you just have to angle the stick the right way
// and press A ... when you do dashback ftilt, the intention is dash back but ftilting backwards, facing the [player]". After a run
// back of 30 script frames: the C-stick down (alone with CSTICK_ON, and with A and Smash), back, forward and up, the run's stick
// still held; A with the stick flicked down (no Smash); the stick let go (or down) one frame before the tilt, down tilt or down
// smash; A with the stick angled down and back at tilt range. Three frames into a dash: the C-stick up and down. A dash back from
// standing with a forward tilt toward the facing it started with (the target's, the partner's own way) 1, 2, 4 or 8 frames in, and
// the C-stick forward on its second frame.
const KIT_GM_RUN_C_DOWN: u32 = 302;
const KIT_GM_RUN_C_DOWN_ATK: u32 = 303;
const KIT_GM_RUN_C_BACK: u32 = 304;
const KIT_GM_RUN_C_FWD: u32 = 305;
const KIT_GM_RUN_C_UP: u32 = 306;
const KIT_GM_RUN_FLICK_DSMASH: u32 = 307;
const KIT_GM_RUN_GAP1_FTILT: u32 = 308;
const KIT_GM_RUN_GAP1_DTILT: u32 = 309;
const KIT_GM_RUN_GAP1_DSMASH: u32 = 310;
const KIT_GM_RUN_DIAG_DTILT: u32 = 311;
const KIT_GM_DASH_C_UP_3: u32 = 312;
const KIT_GM_DASH_C_DOWN_3: u32 = 313;
const KIT_GM_DBACK_FTILT_FWD_1: u32 = 314;
const KIT_GM_DBACK_FTILT_FWD_2: u32 = 315;
const KIT_GM_DBACK_FTILT_FWD_4: u32 = 316;
const KIT_GM_DBACK_FTILT_FWD_8: u32 = 317;
const KIT_GM_DBACK_C_FWD_1: u32 = 318;
// The C-stick as the game's input mapping makes it (13.0.5 FUN_7101752870, its caller FUN_7101750dd0 at OFFSET_FIM): in Smash
// mode a C-stick press gives Attack | Smash | CStickOn (0xa1) with the MAIN stick set to the C-stick's direction; in Tilt mode
// Attack | CStickOn (0x81), the main stick the C-stick's direction scaled down (here 60 of 127). The first C-stick items above set
// only CStickOn and the right stick, and the main stick kept the run's. After a run back of 30: Smash down, back, forward, up; Tilt
// down and back. Three frames into a dash: Smash up (the user: "if you do cstick up out of an initial dash you can get an instant
// dash attack") and down. A dash back's second frame: Smash forward. Twelve frames into a walk: Smash down.
const KIT_GM_RUN_CS_DOWN: u32 = 319;
const KIT_GM_RUN_CS_BACK: u32 = 320;
const KIT_GM_RUN_CS_FWD: u32 = 321;
const KIT_GM_RUN_CS_UP: u32 = 322;
const KIT_GM_RUN_CT_DOWN: u32 = 323;
const KIT_GM_RUN_CT_BACK: u32 = 324;
const KIT_GM_DASH_CS_UP_3: u32 = 325;
const KIT_GM_DASH_CS_DOWN_3: u32 = 326;
const KIT_GM_DBACK_CS_FWD_1: u32 = 327;
const KIT_GM_WALK_CS_DOWN: u32 = 328;
// The dash attack in the dash's first frames (the user: "if you do cstick up out of an initial dash you can get an instant dash
// attack"; the C-stick up in Smash mode gave the up smash, gm_dash_cs_up_3): a dash forward, then on script frame 1, 2 or 3 A with
// the stick at tilt range forward (70, no smash input), or the C-stick up in Tilt mode (Attack | CStickOn, the main stick up at 60) on
// 1 or 3, or A with the stick straight up at 60 on 1. A full stick with A there is the forward smash (KIT_GM_DASH_ATTACK_1).
const KIT_GM_DASH_TILTA_1: u32 = 329;
const KIT_GM_DASH_TILTA_2: u32 = 330;
const KIT_GM_DASH_TILTA_3: u32 = 331;
const KIT_GM_DASH_CT_UP_1: u32 = 332;
const KIT_GM_DASH_CT_UP_3: u32 = 333;
const KIT_GM_DASH_A_UP_1: u32 = 334;
// A run's turnaround (TURN_RUN) into a tilt (2026-11-21, the user: "on frame 1 of running turnaround you can utilt", and the down
// and forward tilts too): a run back of 30 frames, the stick flicked forward on script frame 30, then on frame 30 + k the up tilt
// (A, stick up 50), the down tilt (A, stick down 50) or the forward tilt (A, stick forward at tilt range), the stick held forward
// between; the forward tilt's k = 0 is the flick itself at tilt range with A.
const KIT_GM_RUN_TURN_UTILT_1: u32 = 335;
const KIT_GM_RUN_TURN_UTILT_2: u32 = 336;
const KIT_GM_RUN_TURN_UTILT_3: u32 = 337;
const KIT_GM_RUN_TURN_DTILT_1: u32 = 338;
const KIT_GM_RUN_TURN_DTILT_2: u32 = 339;
const KIT_GM_RUN_TURN_DTILT_3: u32 = 340;
const KIT_GM_RUN_TURN_FTILT_0: u32 = 341;
const KIT_GM_RUN_TURN_FTILT_1: u32 = 342;
const KIT_GM_RUN_TURN_FTILT_2: u32 = 343;
const KIT_GM_RUN_TURN_FTILT_3: u32 = 344;
// A standing jab string (follow-through, SSBU Reversing Agent docs/PARTNER_FOLLOW_THROUGH.md, 2026-11-22): A on script frame 0,
// d and 2d, the stick neutral: which press brings out the next jab (or the rapid jab), and how many frames after it.
const KIT_GM_JAB_STRING_3: u32 = 345;
const KIT_GM_JAB_STRING_4: u32 = 346;
const KIT_GM_JAB_STRING_5: u32 = 347;
const KIT_GM_JAB_STRING_6: u32 = 348;
const KIT_GM_JAB_STRING_8: u32 = 349;
const KIT_GM_JAB_STRING_10: u32 = 350;
// Jump-canceled up smashes (the user, 2026-11-22: "teach the planner about jump cancel upsmash ... useful for moving backwards to space
// a forward-facing Usmash ... you can input a turnaround jumpsquat almost immediately out of any grounded movement, including
// dashback, initial dash, and running"): the jump pressed, then the up smash in the jump squat (the C-stick up in Smash mode, or
// Smash with the stick up). Standing; three frames into a dash with the stick forward, back or up-back at the jump; a dash back's
// second frame with the stick back, forward or neutral; a run back's 31st frame, the stick back or forward; and the up smash on the
// jump squat's second frame.
const KIT_GM_JC_STAND: u32 = 351;
const KIT_GM_JC_STAND_A: u32 = 352;
const KIT_GM_JC_DASH_3: u32 = 353;
const KIT_GM_JC_DASH_3_BACK: u32 = 354;
const KIT_GM_JC_DASH_3_UPBACK: u32 = 355;
const KIT_GM_JC_DBACK_1: u32 = 356;
const KIT_GM_JC_DBACK_1_FWD: u32 = 357;
const KIT_GM_JC_RUN_BACK: u32 = 358;
const KIT_GM_JC_RUN_BACK_FWD: u32 = 359;
const KIT_GM_JC_DASH_3_LATE: u32 = 360;
const KIT_GM_JC_DBACK_1_NEUTRAL: u32 = 361;
// Out of a run and a moving dash back (jc1: a run's jump with the stick forward on the jump's frame only didn't turn Fox): the stick
// forward a frame before the jump; held forward through the jump squat (the up smash with the C-stick only, the main stick forward);
// a run turned (the stick forward 2 frames, then the jump); a dash back held 6 frames then the jump forward, back, or forward held;
// a walk back for 12 frames then the jump forward.
const KIT_GM_JC_RUN_FLICK_FWD: u32 = 362;
const KIT_GM_JC_RUN_HOLD_FWD: u32 = 363;
const KIT_GM_JC_RUN_TURN_FWD: u32 = 364;
const KIT_GM_JC_DBACK_6_FWD: u32 = 365;
const KIT_GM_JC_DBACK_6_BACK: u32 = 366;
const KIT_GM_JC_DBACK_6_HOLD_FWD: u32 = 367;
const KIT_GM_JC_WALK_BACK_FWD: u32 = 368;
const KIT_GM_JC_ITEMS: [u32; 18] = [KIT_GM_JC_RUN_FLICK_FWD, KIT_GM_JC_RUN_HOLD_FWD, KIT_GM_JC_RUN_TURN_FWD, KIT_GM_JC_DBACK_6_FWD, KIT_GM_JC_DBACK_6_BACK, KIT_GM_JC_DBACK_6_HOLD_FWD, KIT_GM_JC_WALK_BACK_FWD, KIT_GM_JC_STAND, KIT_GM_JC_STAND_A, KIT_GM_JC_DASH_3, KIT_GM_JC_DASH_3_BACK, KIT_GM_JC_DASH_3_UPBACK, KIT_GM_JC_DBACK_1, KIT_GM_JC_DBACK_1_FWD, KIT_GM_JC_RUN_BACK, KIT_GM_JC_RUN_BACK_FWD, KIT_GM_JC_DASH_3_LATE, KIT_GM_JC_DBACK_1_NEUTRAL];
// Grabs out of movement (the user, 2026-11-22: "you can standing grab out of walk and you can standing grab out of turnaround", and
// pivot grabs): the grab (Guard | Catch, the throw feeder's) on a standing turn's frames 1 to 6 (the stick back held), or on its frame
// 8 with the stick let go; a dash's frame 7 flicked back with the grab on it or 1 to 3 frames later; a dash back's frames 1 to 4;
// a run back's turnaround with the grab on its frames 0 to 3; a walk's 13th frame, the stick held or let go.
const KIT_GM_PG_TURN_1: u32 = 369;
const KIT_GM_PG_TURN_2: u32 = 370;
const KIT_GM_PG_TURN_3: u32 = 371;
const KIT_GM_PG_TURN_4: u32 = 372;
const KIT_GM_PG_TURN_5: u32 = 373;
const KIT_GM_PG_TURN_6: u32 = 374;
const KIT_GM_PG_TURN_NEUTRAL_8: u32 = 375;
const KIT_GM_PG_DASH_FLICK_0: u32 = 376;
const KIT_GM_PG_DASH_FLICK_1: u32 = 377;
const KIT_GM_PG_DASH_FLICK_2: u32 = 378;
const KIT_GM_PG_DASH_FLICK_3: u32 = 379;
const KIT_GM_PG_DBACK_1: u32 = 380;
const KIT_GM_PG_DBACK_2: u32 = 381;
const KIT_GM_PG_DBACK_3: u32 = 382;
const KIT_GM_PG_DBACK_4: u32 = 383;
const KIT_GM_PG_RUN_TURN_0: u32 = 384;
const KIT_GM_PG_RUN_TURN_1: u32 = 385;
const KIT_GM_PG_RUN_TURN_2: u32 = 386;
const KIT_GM_PG_RUN_TURN_3: u32 = 387;
const KIT_GM_PG_WALK_GRAB: u32 = 388;
const KIT_GM_PG_WALK_GRAB_NEUTRAL: u32 = 389;
const KIT_GM_PG_ITEMS: [u32; 21] = [KIT_GM_PG_TURN_1, KIT_GM_PG_TURN_2, KIT_GM_PG_TURN_3, KIT_GM_PG_TURN_4, KIT_GM_PG_TURN_5, KIT_GM_PG_TURN_6, KIT_GM_PG_TURN_NEUTRAL_8, KIT_GM_PG_DASH_FLICK_0, KIT_GM_PG_DASH_FLICK_1, KIT_GM_PG_DASH_FLICK_2, KIT_GM_PG_DASH_FLICK_3, KIT_GM_PG_DBACK_1, KIT_GM_PG_DBACK_2, KIT_GM_PG_DBACK_3, KIT_GM_PG_DBACK_4, KIT_GM_PG_RUN_TURN_0, KIT_GM_PG_RUN_TURN_1, KIT_GM_PG_RUN_TURN_2, KIT_GM_PG_RUN_TURN_3, KIT_GM_PG_WALK_GRAB, KIT_GM_PG_WALK_GRAB_NEUTRAL];
// Dash dances and fox trots (the user, 2026-11-23: "the planner doesnt know how to dash dance ... one where you cancel an initial
// dash into a backdash, roughly a 6f window ... and one where you dash back out of initial dash on around frame 15", "fox trot,
// where they cancel an initial dash into another initial dash", "control the distance of the initial dash by controlling the X
// value of the L stick"). A dash (stick full forward from frame 0), the stick full back from frame k held 25 frames; the stick
// let go on frame k (two frames for trot2) and full forward again held 25; the stick flicked straight to x and held 50 frames
// (flick_hold: full for 3 frames, then 110; trot_hold: 110 throughout with a let-go on frame 15). common.prc: turn_dash_frame 5,
// retry_turn_dash_frame 13, re_dash_frame 15, dash_stick_x 0.85 (107.95 of 127).
const KIT_GM_DD_BACK_3: u32 = 390;
const KIT_GM_DD_BACK_5: u32 = 391;
const KIT_GM_DD_BACK_6: u32 = 392;
const KIT_GM_DD_BACK_7: u32 = 393;
const KIT_GM_DD_BACK_8: u32 = 394;
const KIT_GM_DD_BACK_10: u32 = 395;
const KIT_GM_DD_BACK_12: u32 = 396;
const KIT_GM_DD_BACK_13: u32 = 397;
const KIT_GM_DD_BACK_14: u32 = 398;
const KIT_GM_DD_BACK_15: u32 = 399;
const KIT_GM_DD_BACK_16: u32 = 400;
const KIT_GM_DD_BACK_18: u32 = 401;
const KIT_GM_DD_BACK_22: u32 = 402;
const KIT_GM_DD_TROT_6: u32 = 403;
const KIT_GM_DD_TROT_10: u32 = 404;
const KIT_GM_DD_TROT_12: u32 = 405;
const KIT_GM_DD_TROT_13: u32 = 406;
const KIT_GM_DD_TROT_14: u32 = 407;
const KIT_GM_DD_TROT_15: u32 = 408;
const KIT_GM_DD_TROT_16: u32 = 409;
const KIT_GM_DD_TROT_18: u32 = 410;
const KIT_GM_DD_TROT_24: u32 = 411;
const KIT_GM_DD_TROT2_15: u32 = 412;
const KIT_GM_DD_HOLD_127: u32 = 413;
const KIT_GM_DD_HOLD_120: u32 = 414;
const KIT_GM_DD_HOLD_114: u32 = 415;
const KIT_GM_DD_HOLD_110: u32 = 416;
const KIT_GM_DD_HOLD_108: u32 = 417;
const KIT_GM_DD_FLICK_HOLD_110: u32 = 418;
const KIT_GM_DD_TROT_HOLD_110_15: u32 = 419;
const KIT_GM_DD_BB_3: u32 = 420;
const KIT_GM_DD_BB_5: u32 = 421;
const KIT_GM_DD_BB_6: u32 = 422;
const KIT_GM_DD_BB_10: u32 = 423;
const KIT_GM_DD_BB_12: u32 = 424;
const KIT_GM_DD_BB_14: u32 = 425;
const KIT_GM_DD_BB_15: u32 = 426;
const KIT_GM_DD_BB_17: u32 = 427;
const KIT_GM_DD_BB_18: u32 = 428;
const KIT_GM_DD_BTROT_10: u32 = 429;
const KIT_GM_DD_BTROT_12: u32 = 430;
const KIT_GM_DD_BTROT_14: u32 = 431;
const KIT_GM_DD_BTROT_15: u32 = 432;
const KIT_GM_DD_BTROT_17: u32 = 433;
const KIT_GM_DD_RUN108_PIVOT: u32 = 434;
const KIT_GM_DD_RUN108_TURN_PIVOT: u32 = 435;
const KIT_GM_DD_SRT_UTILT_2: u32 = 436;
const KIT_GM_DD_SRT_DTILT_2: u32 = 437;
const KIT_GM_DD_SRT_FTILT_2: u32 = 438;
const KIT_GM_DD_SRT_FTILT_1: u32 = 439;
const KIT_GM_DD_SRT_UTILT_1: u32 = 440;
const KIT_GM_DD_SRT_JC_FWD: u32 = 441;
const KIT_GM_DD_SRT_PG_1: u32 = 442;
const KIT_GM_DD_SRT_PG_3: u32 = 443;
const KIT_GM_DD_ITEMS: [u32; 54] = [KIT_GM_DD_BACK_3, KIT_GM_DD_BACK_5, KIT_GM_DD_BACK_6, KIT_GM_DD_BACK_7, KIT_GM_DD_BACK_8, KIT_GM_DD_BACK_10, KIT_GM_DD_BACK_12, KIT_GM_DD_BACK_13, KIT_GM_DD_BACK_14, KIT_GM_DD_BACK_15, KIT_GM_DD_BACK_16, KIT_GM_DD_BACK_18, KIT_GM_DD_BACK_22, KIT_GM_DD_TROT_6, KIT_GM_DD_TROT_10, KIT_GM_DD_TROT_12, KIT_GM_DD_TROT_13, KIT_GM_DD_TROT_14, KIT_GM_DD_TROT_15, KIT_GM_DD_TROT_16, KIT_GM_DD_TROT_18, KIT_GM_DD_TROT_24, KIT_GM_DD_TROT2_15, KIT_GM_DD_HOLD_127, KIT_GM_DD_HOLD_120, KIT_GM_DD_HOLD_114, KIT_GM_DD_HOLD_110, KIT_GM_DD_HOLD_108, KIT_GM_DD_FLICK_HOLD_110, KIT_GM_DD_TROT_HOLD_110_15, KIT_GM_DD_BB_3, KIT_GM_DD_BB_5, KIT_GM_DD_BB_6, KIT_GM_DD_BB_10, KIT_GM_DD_BB_12, KIT_GM_DD_BB_14, KIT_GM_DD_BB_15, KIT_GM_DD_BB_17, KIT_GM_DD_BB_18, KIT_GM_DD_BTROT_10, KIT_GM_DD_BTROT_12, KIT_GM_DD_BTROT_14, KIT_GM_DD_BTROT_15, KIT_GM_DD_BTROT_17, KIT_GM_DD_RUN108_PIVOT, KIT_GM_DD_RUN108_TURN_PIVOT, KIT_GM_DD_SRT_UTILT_2, KIT_GM_DD_SRT_DTILT_2, KIT_GM_DD_SRT_FTILT_2, KIT_GM_DD_SRT_FTILT_1, KIT_GM_DD_SRT_UTILT_1, KIT_GM_DD_SRT_JC_FWD, KIT_GM_DD_SRT_PG_1, KIT_GM_DD_SRT_PG_3];
const KIT_GM2_ITEMS: [u32; 119] = [KIT_GM_PG_TURN_1, KIT_GM_PG_TURN_2, KIT_GM_PG_TURN_3, KIT_GM_PG_TURN_4, KIT_GM_PG_TURN_5, KIT_GM_PG_TURN_6, KIT_GM_PG_TURN_NEUTRAL_8, KIT_GM_PG_DASH_FLICK_0, KIT_GM_PG_DASH_FLICK_1, KIT_GM_PG_DASH_FLICK_2, KIT_GM_PG_DASH_FLICK_3, KIT_GM_PG_DBACK_1, KIT_GM_PG_DBACK_2, KIT_GM_PG_DBACK_3, KIT_GM_PG_DBACK_4, KIT_GM_PG_RUN_TURN_0, KIT_GM_PG_RUN_TURN_1, KIT_GM_PG_RUN_TURN_2, KIT_GM_PG_RUN_TURN_3, KIT_GM_PG_WALK_GRAB, KIT_GM_PG_WALK_GRAB_NEUTRAL, KIT_GM_JC_RUN_FLICK_FWD, KIT_GM_JC_RUN_HOLD_FWD, KIT_GM_JC_RUN_TURN_FWD, KIT_GM_JC_DBACK_6_FWD, KIT_GM_JC_DBACK_6_BACK, KIT_GM_JC_DBACK_6_HOLD_FWD, KIT_GM_JC_WALK_BACK_FWD, KIT_GM_JC_STAND, KIT_GM_JC_STAND_A, KIT_GM_JC_DASH_3, KIT_GM_JC_DASH_3_BACK, KIT_GM_JC_DASH_3_UPBACK, KIT_GM_JC_DBACK_1, KIT_GM_JC_DBACK_1_FWD, KIT_GM_JC_RUN_BACK, KIT_GM_JC_RUN_BACK_FWD, KIT_GM_JC_DASH_3_LATE, KIT_GM_JC_DBACK_1_NEUTRAL, KIT_GM_JAB_STRING_3, KIT_GM_JAB_STRING_4, KIT_GM_JAB_STRING_5, KIT_GM_JAB_STRING_6, KIT_GM_JAB_STRING_8, KIT_GM_JAB_STRING_10, KIT_GM_RUN_TURN_UTILT_1, KIT_GM_RUN_TURN_UTILT_2, KIT_GM_RUN_TURN_UTILT_3, KIT_GM_RUN_TURN_DTILT_1, KIT_GM_RUN_TURN_DTILT_2, KIT_GM_RUN_TURN_DTILT_3, KIT_GM_RUN_TURN_FTILT_0, KIT_GM_RUN_TURN_FTILT_1, KIT_GM_RUN_TURN_FTILT_2, KIT_GM_RUN_TURN_FTILT_3, KIT_GM_WALK_OPT2, KIT_GM_WALK_OPT3, KIT_GM_WALK_OPT4, KIT_GM_WALK_107, KIT_GM_WALK_OPT3_100, KIT_GM_WALK_JAB, KIT_GM_WALK_FTILT, KIT_GM_WALK_UTILT, KIT_GM_WALK_DTILT, KIT_GM_WALK_FSMASH, KIT_GM_WALK_USMASH, KIT_GM_WALK_DSMASH, KIT_GM_DBACK_TURN_SMASHIN_0, KIT_GM_DBACK_TURN_FTILT_1, KIT_GM_DBACK_TURN_FTILT_2, KIT_GM_DBACK_TURN_FTILT_3, KIT_GM_DBACK_TURN_DSMASH_1, KIT_GM_SBACK_FTILT_1, KIT_GM_BRAKE_JAB_BACK, KIT_GM_BRAKE_DSMASH_BACK, KIT_GM_BRAKE_FSMASH_BACK, KIT_GM_BRAKE_USMASH_BACK, KIT_GM_BRAKE_DTILT_BACK, KIT_GM_RUN_FTILT_BACK, KIT_GM_RUN_UTILT_BACK, KIT_GM_RUN_DTILT_BACK, KIT_GM_RUN_CROUCH_DTILT_BACK, KIT_GM_RUN_FSMASH_BACK, KIT_GM_RUN_DSMASH_BACK, KIT_GM_RUN_JAB_BACK, KIT_GM_RUN_FSMASH_TURN, KIT_GM_RUN_C_DOWN, KIT_GM_RUN_C_DOWN_ATK, KIT_GM_RUN_C_BACK, KIT_GM_RUN_C_FWD, KIT_GM_RUN_C_UP, KIT_GM_RUN_FLICK_DSMASH, KIT_GM_RUN_GAP1_FTILT, KIT_GM_RUN_GAP1_DTILT, KIT_GM_RUN_GAP1_DSMASH, KIT_GM_RUN_DIAG_DTILT, KIT_GM_DASH_C_UP_3, KIT_GM_DASH_C_DOWN_3, KIT_GM_DBACK_FTILT_FWD_1, KIT_GM_DBACK_FTILT_FWD_2, KIT_GM_DBACK_FTILT_FWD_4, KIT_GM_DBACK_FTILT_FWD_8, KIT_GM_DBACK_C_FWD_1, KIT_GM_RUN_CS_DOWN, KIT_GM_RUN_CS_BACK, KIT_GM_RUN_CS_FWD, KIT_GM_RUN_CS_UP, KIT_GM_RUN_CT_DOWN, KIT_GM_RUN_CT_BACK, KIT_GM_DASH_CS_UP_3, KIT_GM_DASH_CS_DOWN_3, KIT_GM_DBACK_CS_FWD_1, KIT_GM_WALK_CS_DOWN, KIT_GM_DASH_TILTA_1, KIT_GM_DASH_TILTA_2, KIT_GM_DASH_TILTA_3, KIT_GM_DASH_CT_UP_1, KIT_GM_DASH_CT_UP_3, KIT_GM_DASH_A_UP_1];
const KIT_GM_ITEMS: [u32; 21] = [
    KIT_GM_WALK_SLOW, KIT_GM_WALK_MID, KIT_GM_WALK_RAMP, KIT_GM_DASH_3, KIT_GM_DASH_9, KIT_GM_DASH_20, KIT_GM_RUN_BACK,
    KIT_GM_DASH_BACK_5, KIT_GM_PIVOT_FTILT, KIT_GM_TURN, KIT_GM_TURN_FTILT, KIT_GM_DASH_USMASH_2, KIT_GM_DASH_USMASH_8,
    KIT_GM_DASH_FSMASH_2, KIT_GM_DASH_FSMASH_6, KIT_GM_DASH_ATTACK_1, KIT_GM_RUN_ATTACK_BACK, KIT_GM_RUN_USMASH_BACK,
    KIT_GM_DASH_FTILT, KIT_GM_DASH_STOP_FTILT, KIT_GM_BRAKE_FTILT_BACK,
];
// KIT_GROUND's cycle: the attacks, then the ground movement.
// The walk first (each fighter's walk table, hurtfiles/gm_walk.py), then its attacks, so a short capture of the cast has them.
const KIT_GROUND_CYCLE: [u32; 278] = [
    // The turnaround and wavebounce capture first (TAIGA-1-US-27, KIT_TURN_TRIAL).
    549, 554, 558, 559, 561, 562,
    // The air specials (TAIGA-1-US-31, KIT_AIR_SPECIALS): the wavebounce and drifting B-reverse items (sp12) first.
    586, 587, 588, 589, 590, 591,
    564, 565, 566, 567, 568, 569, 570, 571, 572, 573, 574, 575, 576, 577, 578, 579, 580, 581, 582, 583, 584, 585,
    // Then the standing and reversed standing specials (the projectile capture, sp7: PROJ_CLEAR_ITEMS), then the run
    // items (the run recapture, sp4: SP_RUN_PRESS 22).
    KIT_SP_G_N, KIT_SP_G_S, KIT_SP_G_HI, KIT_SP_G_LW, KIT_SP_BG_N, KIT_SP_BG_S, KIT_SP_BG_HI, KIT_SP_BG_LW,
    KIT_SP_BR_N, KIT_SP_BR_S, KIT_SP_BR_HI, KIT_SP_BR_LW, KIT_SP_R_N, KIT_SP_R_S, KIT_SP_R_HI, KIT_SP_R_LW,
    KIT_SP_BD_N, KIT_SP_BD_S, KIT_SP_BD_HI, KIT_SP_BD_LW,
    KIT_SP_D_N, KIT_SP_D_S, KIT_SP_D_HI, KIT_SP_D_LW,
    KIT_SP_A_N, KIT_SP_A_S, KIT_SP_A_HI, KIT_SP_A_LW,
    KIT_GM_JC_STAND, KIT_GM_DD_SRT_UTILT_2, KIT_GM_DD_SRT_DTILT_2, KIT_GM_DD_SRT_FTILT_2, KIT_GM_DD_SRT_FTILT_1, KIT_GM_DD_SRT_UTILT_1, KIT_GM_DD_SRT_JC_FWD, KIT_GM_DD_SRT_PG_1, KIT_GM_DD_SRT_PG_3, KIT_GM_PG_RUN_TURN_0, KIT_GM_PG_RUN_TURN_1, KIT_GM_PG_RUN_TURN_2, KIT_GM_PG_RUN_TURN_3, KIT_GM_DD_RUN108_PIVOT, KIT_GM_DD_RUN108_TURN_PIVOT, KIT_GM_DD_BB_3, KIT_GM_DD_BB_5, KIT_GM_DD_BB_6, KIT_GM_DD_BB_10, KIT_GM_DD_BB_12, KIT_GM_DD_BB_14, KIT_GM_DD_BB_15, KIT_GM_DD_BB_17, KIT_GM_DD_BB_18, KIT_GM_DD_BTROT_10, KIT_GM_DD_BTROT_12, KIT_GM_DD_BTROT_14, KIT_GM_DD_BTROT_15, KIT_GM_DD_BTROT_17, KIT_GM_DD_BACK_3, KIT_GM_DD_BACK_5, KIT_GM_DD_BACK_6, KIT_GM_DD_BACK_7, KIT_GM_DD_BACK_8, KIT_GM_DD_BACK_10, KIT_GM_DD_BACK_12, KIT_GM_DD_BACK_13, KIT_GM_DD_BACK_14, KIT_GM_DD_BACK_15, KIT_GM_DD_BACK_16, KIT_GM_DD_BACK_18, KIT_GM_DD_BACK_22, KIT_GM_DD_TROT_6, KIT_GM_DD_TROT_10, KIT_GM_DD_TROT_12, KIT_GM_DD_TROT_13, KIT_GM_DD_TROT_14, KIT_GM_DD_TROT_15, KIT_GM_DD_TROT_16, KIT_GM_DD_TROT_18, KIT_GM_DD_TROT_24, KIT_GM_DD_TROT2_15, KIT_GM_DD_HOLD_127, KIT_GM_DD_HOLD_120, KIT_GM_DD_HOLD_114, KIT_GM_DD_HOLD_110, KIT_GM_DD_HOLD_108, KIT_GM_DD_FLICK_HOLD_110, KIT_GM_DD_TROT_HOLD_110_15,
    KIT_GM_PG_TURN_1, KIT_GM_PG_TURN_2, KIT_GM_PG_TURN_3, KIT_GM_PG_TURN_4, KIT_GM_PG_TURN_5, KIT_GM_PG_TURN_6, KIT_GM_PG_TURN_NEUTRAL_8, KIT_GM_PG_DASH_FLICK_0, KIT_GM_PG_DASH_FLICK_1, KIT_GM_PG_DASH_FLICK_2, KIT_GM_PG_DASH_FLICK_3, KIT_GM_PG_DBACK_1, KIT_GM_PG_DBACK_2, KIT_GM_PG_DBACK_3, KIT_GM_PG_DBACK_4, KIT_GM_PG_RUN_TURN_0, KIT_GM_PG_RUN_TURN_1, KIT_GM_PG_RUN_TURN_2, KIT_GM_PG_RUN_TURN_3, KIT_GM_PG_WALK_GRAB, KIT_GM_PG_WALK_GRAB_NEUTRAL, KIT_GM_JC_STAND_A, KIT_GM_JC_DASH_3, KIT_GM_JC_DASH_3_BACK, KIT_GM_JC_DASH_3_UPBACK, KIT_GM_JC_DBACK_1, KIT_GM_JC_DBACK_1_FWD, KIT_GM_JC_RUN_BACK, KIT_GM_JC_RUN_BACK_FWD, KIT_GM_JC_DASH_3_LATE, KIT_GM_JC_DBACK_1_NEUTRAL,
    KIT_GM_JC_RUN_FLICK_FWD, KIT_GM_JC_RUN_HOLD_FWD, KIT_GM_JC_RUN_TURN_FWD, KIT_GM_JC_DBACK_6_FWD, KIT_GM_JC_DBACK_6_BACK, KIT_GM_JC_DBACK_6_HOLD_FWD, KIT_GM_JC_WALK_BACK_FWD,
    KIT_GM_JAB_STRING_3, KIT_GM_JAB_STRING_4, KIT_GM_JAB_STRING_5, KIT_GM_JAB_STRING_6, KIT_GM_JAB_STRING_8, KIT_GM_JAB_STRING_10,
    KIT_GM_RUN_TURN_UTILT_1, KIT_GM_RUN_TURN_UTILT_2, KIT_GM_RUN_TURN_UTILT_3, KIT_GM_RUN_TURN_DTILT_1, KIT_GM_RUN_TURN_DTILT_2, KIT_GM_RUN_TURN_DTILT_3, KIT_GM_RUN_TURN_FTILT_0, KIT_GM_RUN_TURN_FTILT_1, KIT_GM_RUN_TURN_FTILT_2, KIT_GM_RUN_TURN_FTILT_3,
    KIT_GM_DASH_TILTA_1, KIT_GM_DASH_TILTA_2, KIT_GM_DASH_TILTA_3, KIT_GM_DASH_CT_UP_1, KIT_GM_DASH_CT_UP_3, KIT_GM_DASH_A_UP_1,
    KIT_GM_RUN_CS_DOWN, KIT_GM_RUN_CS_BACK, KIT_GM_RUN_CS_FWD, KIT_GM_RUN_CS_UP, KIT_GM_RUN_CT_DOWN, KIT_GM_RUN_CT_BACK, KIT_GM_DASH_CS_UP_3, KIT_GM_DASH_CS_DOWN_3, KIT_GM_DBACK_CS_FWD_1, KIT_GM_WALK_CS_DOWN,
    KIT_GM_RUN_C_DOWN, KIT_GM_RUN_C_DOWN_ATK, KIT_GM_RUN_C_BACK, KIT_GM_RUN_C_FWD, KIT_GM_RUN_C_UP, KIT_GM_RUN_FLICK_DSMASH, KIT_GM_RUN_GAP1_FTILT, KIT_GM_RUN_GAP1_DTILT, KIT_GM_RUN_GAP1_DSMASH, KIT_GM_RUN_DIAG_DTILT, KIT_GM_DASH_C_UP_3, KIT_GM_DASH_C_DOWN_3, KIT_GM_DBACK_FTILT_FWD_1, KIT_GM_DBACK_FTILT_FWD_2, KIT_GM_DBACK_FTILT_FWD_4, KIT_GM_DBACK_FTILT_FWD_8, KIT_GM_DBACK_C_FWD_1,
    KIT_GM_WALK_OPT3, KIT_GM_WALK_JAB, KIT_GM_WALK_FTILT, KIT_GM_WALK_UTILT, KIT_GM_WALK_DTILT, KIT_GM_WALK_FSMASH, KIT_GM_WALK_USMASH,
    KIT_GM_WALK_DSMASH, KIT_GM_RUN_FTILT_BACK, KIT_GM_RUN_UTILT_BACK, KIT_GM_RUN_DTILT_BACK, KIT_GM_RUN_CROUCH_DTILT_BACK, KIT_GM_RUN_FSMASH_BACK, KIT_GM_RUN_DSMASH_BACK, KIT_GM_RUN_JAB_BACK, KIT_GM_RUN_FSMASH_TURN, KIT_GM_WALK_OPT2, KIT_GM_WALK_OPT3, KIT_GM_WALK_OPT4, KIT_GM_WALK_107, KIT_GM_WALK_OPT3_100, KIT_GM_WALK_JAB, KIT_GM_WALK_FTILT, KIT_GM_WALK_UTILT, KIT_GM_WALK_DTILT, KIT_GM_WALK_FSMASH, KIT_GM_WALK_USMASH, KIT_GM_WALK_DSMASH, KIT_GM_DBACK_TURN_SMASHIN_0, KIT_GM_DBACK_TURN_FTILT_1, KIT_GM_DBACK_TURN_FTILT_2, KIT_GM_DBACK_TURN_FTILT_3, KIT_GM_DBACK_TURN_DSMASH_1, KIT_GM_SBACK_FTILT_1, KIT_GM_BRAKE_JAB_BACK, KIT_GM_BRAKE_DSMASH_BACK, KIT_GM_BRAKE_FSMASH_BACK, KIT_GM_BRAKE_USMASH_BACK, KIT_GM_BRAKE_DTILT_BACK,
    KIT_JAB, KIT_FTILT, KIT_UTILT, KIT_DTILT, KIT_FSMASH, KIT_USMASH, KIT_DSMASH, KIT_DASH_ATTACK, KIT_DASH_ATTACK_BACK, KIT_GRAB,
    KIT_GM_WALK_SLOW, KIT_GM_WALK_MID, KIT_GM_WALK_RAMP, KIT_GM_DASH_3, KIT_GM_DASH_9, KIT_GM_DASH_20, KIT_GM_RUN_BACK,
    KIT_GM_DASH_BACK_5, KIT_GM_PIVOT_FTILT, KIT_GM_TURN, KIT_GM_TURN_FTILT, KIT_GM_DASH_USMASH_2, KIT_GM_DASH_USMASH_8,
    KIT_GM_DASH_FSMASH_2, KIT_GM_DASH_FSMASH_6, KIT_GM_DASH_ATTACK_1, KIT_GM_RUN_ATTACK_BACK, KIT_GM_RUN_USMASH_BACK,
    KIT_GM_DASH_FTILT, KIT_GM_DASH_STOP_FTILT, KIT_GM_BRAKE_FTILT_BACK,
];
const KIT_PRESS_AT: u32 = 2;
// Only in KIT_MOVE's cycle, each from standing, in forward and back pairs so the pass stays put:
// - a full hop with the stick held all the way from KIT_DRIFT_FROM for KIT_DRIFT_FRAMES, then let go: air drift's accel, max, brake;
// - a dash for KIT_RUN_FRAMES, then a full hop with the stick let go: how much of the dash the jump keeps;
// - a full hop and a double jump (pressed on KIT_DOUBLE_AT) with the stick held from just before: the double jump's speed across;
// - a full hop with a neutral air pressed on script frame 3, 4 or 5: how an early attack cuts the rise.
const KIT_DRIFT_F: u32 = 113;
const KIT_DRIFT_B: u32 = 114;
const KIT_RUN_JUMP_F: u32 = 115;
const KIT_RUN_JUMP_B: u32 = 116;
const KIT_DOUBLE_F: u32 = 117;
const KIT_DOUBLE_B: u32 = 118;
const KIT_EARLY_3: u32 = 119;
const KIT_EARLY_4: u32 = 120;
const KIT_EARLY_5: u32 = 121;
// A full hop drifting forward, the stick let go two frames before the double jump's press: what the double jump does with the speed.
const KIT_DOUBLE_N: u32 = 122;
// Only in KIT_SPECIAL's cycle. Farore's Wind: up special (the stick up) pressed on KIT_PRESS_AT from standing, or on
// KIT_AIR_PRESS_AT in a full hop, then the stick held one way for KIT_FW_STICK_FRAMES. Nayru's Love and Phantom Slash pressed the
// same way, the stick neutral and down.
const KIT_FW_G_UP: u32 = 123;
const KIT_FW_G_FWD_UP: u32 = 124;
const KIT_FW_G_FWD: u32 = 125;
const KIT_FW_G_BACK: u32 = 126;
const KIT_FW_G_NEUTRAL: u32 = 127;
const KIT_FW_G_FWD_HALF: u32 = 128;
const KIT_FW_A_UP: u32 = 129;
const KIT_FW_A_FWD: u32 = 130;
const KIT_FW_A_DOWN_FWD: u32 = 131;
const KIT_FW_A_DOWN: u32 = 132;
const KIT_NAYRU_G: u32 = 133;
const KIT_NAYRU_A: u32 = 134;
const KIT_PHANTOM_A: u32 = 135;
const KIT_SPECIAL_ITEMS: [u32; 13] = [
    KIT_FW_G_UP, KIT_FW_G_FWD_UP, KIT_FW_G_FWD, KIT_FW_G_BACK, KIT_FW_G_NEUTRAL, KIT_FW_G_FWD_HALF, KIT_FW_A_UP, KIT_FW_A_FWD,
    KIT_FW_A_DOWN_FWD, KIT_FW_A_DOWN, KIT_NAYRU_G, KIT_NAYRU_A, KIT_PHANTOM_A,
];
// Only in KIT_DINS's cycle. Din's Fire: side special (the stick forward) pressed on KIT_PRESS_AT from standing, or on
// KIT_AIR_PRESS_AT in a full hop, the button held for KIT_DINS_HOLD frames (past the fireball's life: it goes off by itself), 37 or
// 47 (it goes off at about 25 and 35 frames old: it appears 12 frames in), with the stick neutral, up or down while held; or let go
// straight away.
const KIT_DF_G_TAP: u32 = 136;
const KIT_DF_G_HOLD: u32 = 137;
const KIT_DF_G_HOLD_20: u32 = 138;
const KIT_DF_G_UP: u32 = 139;
const KIT_DF_G_DOWN: u32 = 140;
const KIT_DF_A_HOLD: u32 = 141;
const KIT_DF_A_HOLD_20: u32 = 142;
const KIT_DINS_ITEMS: [u32; 7] = [KIT_DF_G_TAP, KIT_DF_G_HOLD, KIT_DF_G_HOLD_20, KIT_DF_G_UP, KIT_DF_G_DOWN, KIT_DF_A_HOLD, KIT_DF_A_HOLD_20];
// Only in KIT_PHANTOM's cycle. Phantom Slash: down special (the stick down) tapped on KIT_PRESS_AT from standing, or on
// KIT_AIR_PRESS_AT in a full hop, then the special tapped again (the stick neutral) the item's frames later (KIT_PHANTOM_PRESSES; 0
// for no second press), then nothing until the Phantom has gone. Zelda's down special doesn't read a hold or a release: a new
// press while she's in it sends the Phantom, from param_special_lw's attack_frame on (lua2cpp_zelda, the status's main). With
// none, she ends it and the Phantom builds to full by itself (2026-11-12 captures).
const KIT_PHANTOM_ITEMS: [u32; 18] = [143, 144, 145, 146, 147, 148, 149, 150, 151, 152, 153, 154, 155, 156, 157, 158, 159, 160];
const KIT_PHANTOM_PRESSES: [(u32, bool); 18] = [
    (0, false),
    (8, false),
    (16, false),
    (19, false),
    (22, false),
    (25, false),
    (28, false),
    (31, false),
    (34, false),
    (38, false),
    (42, false),
    (46, false),
    (50, false),
    (55, false),
    (60, false),
    (64, false),
    (25, true),
    (45, true),
];
const KIT_PHANTOM_RUN_FRAMES: u32 = 340;
// Only in KIT_PHANTOM_FORMS's cycle: the second press for each attack and charge (kick 3, punch 4, S 5 and 6, L 7 and 8, max 9),
// from the ground, as KIT_PHANTOM's items press it. Meant for a save state with the CPU about 22 ahead of Zelda.
const KIT_PHANTOM_FORM_ITEMS: [u32; 7] = [171, 172, 173, 174, 175, 176, 177];
const KIT_PHANTOM_FORM_PRESSES: [u32; 7] = [16, 22, 28, 34, 38, 46, 50];
/// A Phantom item's second press (frames after the first; 0 for none) and whether it's from a full hop.
fn phantom_item(scenario: u32) -> Option<(u32, bool)> {
    KIT_PHANTOM_ITEMS.iter().position(|&i| i == scenario).map(|n| KIT_PHANTOM_PRESSES[n]).or_else(|| {
        KIT_PHANTOM_FORM_ITEMS.iter().position(|&i| i == scenario).map(|n| (KIT_PHANTOM_FORM_PRESSES[n], false))
    })
}
// Only in KIT_DINS_AGES's cycle: Din's Fire from standing, the stick neutral, held 34 to 43 frames, so the fireball goes off at 24
// to 33 frames old (measured: the hold less 10): the blast lands across a CPU 60 ahead of Zelda (the capture's save state), the
// sweet box hitting it at 24 to 30, the sour at 31 and 32, nothing at 33 (Switch 1, 2026-11-13).
const KIT_DINS_AGE_ITEMS: [u32; 10] = [161, 162, 163, 164, 165, 166, 167, 168, 169, 170];
const KIT_DINS_AGE_FIRST_HOLD: u32 = 34;
const KIT_DINS_AGE_RUN_FRAMES: u32 = 200;
/// A Din's Fire age item's hold.
fn dins_age_hold(scenario: u32) -> Option<u32> {
    KIT_DINS_AGE_ITEMS.iter().position(|&i| i == scenario).map(|n| KIT_DINS_AGE_FIRST_HOLD + n as u32)
}
// Only in KIT_SPECIAL_MOVING's cycle: her specials with speed across, to model what each does with it. From a full hop with the
// stick held forward or back from KIT_DRIFT_FROM until the press on KIT_AIR_PRESS_AT (then let go, or held forward through
// Nayru's Love, which steers), or from a walk (the stick at KIT_WALK_STICK from the start) pressed on KIT_WALK_PRESS_AT. Farore's
// Wind warps straight up; Din's Fire is held 47 frames (from a walk, 37); the Phantom gets no second press.
const KIT_SM_FW_DRIFT_F: u32 = 178;
const KIT_SM_FW_DRIFT_B: u32 = 179;
const KIT_SM_NAYRU_DRIFT_F: u32 = 180;
const KIT_SM_NAYRU_HOLD_F: u32 = 181;
const KIT_SM_PHANTOM_DRIFT_F: u32 = 182;
const KIT_SM_DINS_DRIFT_F: u32 = 183;
const KIT_SM_DINS_DRIFT_B: u32 = 184;
const KIT_SM_FW_WALK: u32 = 185;
const KIT_SM_NAYRU_WALK: u32 = 186;
const KIT_SM_PHANTOM_WALK: u32 = 187;
const KIT_SM_DINS_WALK: u32 = 188;
const KIT_SPECIAL_MOVING_ITEMS: [u32; 11] = [
    KIT_SM_FW_DRIFT_F, KIT_SM_FW_DRIFT_B, KIT_SM_NAYRU_DRIFT_F, KIT_SM_NAYRU_HOLD_F, KIT_SM_PHANTOM_DRIFT_F, KIT_SM_DINS_DRIFT_F,
    KIT_SM_DINS_DRIFT_B, KIT_SM_FW_WALK, KIT_SM_NAYRU_WALK, KIT_SM_PHANTOM_WALK, KIT_SM_DINS_WALK,
];
// Only in KIT_SLINGSHOT's cycle: a run (the stick all the way forward from the start) for KIT_SLING_RUN frames, then the stick all
// the way back: held (a holdshot), or for 2 frames and let go (a flickshot); the jump pressed the item's frames after the stick
// went back and held through the squat (a full hop), or none (the run's turn alone). What the turn does to her speed and facing,
// and what a jump out of it keeps (SSBWiki has the inputs but no frame data).
const KIT_SLING_ITEMS: [u32; 10] = [189, 190, 191, 192, 193, 194, 195, 196, 197, 198];
// Platform drops (the user, 2026-11-23: "start with dropping through platform -- learn the frame data first"). Each item puts the
// fighter on the stage's left platform (found by the floor probe, PL lines), lets it land and settle, then plays its input from
// script frame PLAT_ACT. PF lines: the fighter's y speed, situation, whether it stands on a passable floor, its stick and flick.
// 488..=494 (2026-11-24, the user: the partner jumps where a drop would do; facing away it can't drop yet): a turn, then the drop.
const KIT_PLAT_ITEMS: [u32; 35] = [460, 461, 462, 463, 464, 465, 466, 467, 468, 469, 470, 471, 472, 473, 474, 475, 476, 477, 478, 479, 480,
    481, 482, 483, 484, 485, 486, 487, 488, 489, 490, 491, 492, 493, 494];
const PLAT_ACT: u32 = 50;
const PLAT_RUN_FRAMES: u32 = 150;
// Items that start in the air above the platform (falling onto it), not standing on it.
const PLAT_FALLS: [u32; 3] = [480, 481, 482];
// Items that start 2 in from the platform's left edge (a dash across it), not at its middle.
const PLAT_EDGE: [u32; 3] = [466, 484, 485];

fn plat_name(item: u32) -> Option<&'static str> {
    Some(match item {
        460 => "pl_flick",
        461 => "pl_hold",
        462 => "pl_squat_85",
        463 => "pl_ramp_3",
        464 => "pl_ramp_8",
        465 => "pl_walk",
        466 => "pl_dash",
        467 => "pl_shield_down",
        468 => "pl_shield_drop",
        469 => "pl_jump_1",
        470 => "pl_jump_2",
        471 => "pl_jump_3",
        472 => "pl_jump_4",
        473 => "pl_nair_2",
        474 => "pl_nair_3",
        475 => "pl_nair_4",
        476 => "pl_nair_6",
        477 => "pl_ff",
        478 => "pl_dsmash_1",
        479 => "pl_airdodge_3",
        480 => "pl_fall_hold",
        481 => "pl_fall_80",
        482 => "pl_fall_neutral",
        483 => "pl_flick_1",
        484 => "pl_dash_8",
        485 => "pl_dash_12",
        486 => "pl_flick_2",
        487 => "pl_flick_3",
        488 => "pl_turn_down_1",
        489 => "pl_turn_down_2",
        490 => "pl_turn_down_3",
        491 => "pl_turn_down_5",
        492 => "pl_turn_down_8",
        493 => "pl_dashback_down_1",
        494 => "pl_downback",
        _ => return None,
    })
}

/// KIT_PLAT_ITEMS' input on script frame `f` (PLAT_ACT: the drop's first frame).
fn kit_platform(item: u32, f: u32, forward: i32) -> Option<(MappedInputs, Option<i32>)> {
    if f >= PLAT_RUN_FRAMES {
        return None;
    }
    let a = PLAT_ACT;
    let down = |b: Buttons| inputs_xy(b, 0, -STICK);
    let still = inputs(NEUTRAL, 0);
    // The flick down held for 10 frames, then let go; with `then` pressed on frame a + k (k > 0).
    let flick_then = |k: u32, then: MappedInputs| {
        if f == a + k {
            then
        } else if f >= a && f < a + 10 && f < a + k {
            down(NEUTRAL)
        } else {
            still
        }
    };
    let nair = (inputs(ATTACK, 0), Some(unsafe { *FIGHTER_COMMAND_ATTACK_AIR_KIND_N }));
    Some(match item {
        460 => (if f >= a && f < a + 10 { down(NEUTRAL) } else { still }, None),
        483 => (if f == a { down(NEUTRAL) } else { still }, None),
        461 => (if f >= a { down(NEUTRAL) } else { still }, None),
        // Into the crouch just short of the drop's stick (-85 is -0.669: under squat_stick_y -0.66, over pass_stick_y -0.6875),
        // then full down 20 frames later.
        462 => (if f >= a + 20 { down(NEUTRAL) } else if f >= a { inputs_xy(NEUTRAL, 0, -85) } else { still }, None),
        // Halfway down, then full down 3 or 8 frames later (the flick window, pass_flick_y 6).
        463 | 464 => {
            let k = if item == 463 { 3 } else { 8 };
            (if f >= a + k && f < a + k + 10 { down(NEUTRAL) } else if f >= a && f < a + k { inputs_xy(NEUTRAL, 0, -60) } else { still }, None)
        }
        // A walk (stick 60) from a - 20, then the stick straight down.
        465 => (if f >= a && f < a + 10 { down(NEUTRAL) } else if f >= a - 20 && f < a { inputs(NEUTRAL, 60 * forward.signum()) } else { still }, None),
        // A dash (full stick, right) from a - 4, 8 or 12, from the platform's left edge.
        466 | 484 | 485 => {
            let k = match item {
                466 => 4,
                484 => 8,
                _ => 12,
            };
            (if f >= a && f < a + 10 { down(NEUTRAL) } else if f >= a - k && f < a { inputs(NEUTRAL, STICK) } else { still }, None)
        }
        // The stick down for 2 or 3 frames only.
        486 | 487 => (if f >= a && f < a + (item - 484) { down(NEUTRAL) } else { still }, None),
        // Shield from a - 20; on a, the stick down with the shield held (467) or let go (468).
        467 => (if f >= a && f < a + 10 { down(SHIELD) } else if f >= a - 20 && f < a { inputs(SHIELD, 0) } else { still }, None),
        468 => (if f >= a && f < a + 10 { down(NEUTRAL) } else if f >= a - 20 && f < a { inputs(SHIELD, 0) } else { still }, None),
        469..=472 => (flick_then(item - 468, inputs(JUMP, 0)), None),
        473..=476 => {
            let k = [2, 3, 4, 6][(item - 473) as usize];
            if f == a + k {
                nair
            } else {
                (flick_then(k, still), None)
            }
        }
        // The flick, let go, then down again (the fast fall) from a + 8.
        477 => (if (f >= a && f < a + 3) || (f >= a + 8 && f < a + 20) { down(NEUTRAL) } else { still }, None),
        // A down smash on the drop's second frame (PASS's grounded window).
        478 => (flick_then(1, inputs_xy(ATTACK, 0, -STICK)), None),
        479 => (flick_then(3, inputs(SHIELD, 0)), None),
        // A turn (the stick back at 50 for one frame: under the dash's stick), then the stick down from a + k, held 10 frames.
        488..=492 => {
            let k = [1, 2, 3, 5, 8][(item - 488) as usize];
            (if f >= a + k && f < a + k + 10 { down(NEUTRAL) } else if f == a { inputs(NEUTRAL, -50 * forward.signum()) } else { still }, None)
        }
        // The stick back in full for one frame (a dash back), then down from a + 1.
        493 => (if f >= a + 1 && f < a + 11 { down(NEUTRAL) } else if f == a { inputs(NEUTRAL, -STICK * forward.signum()) } else { still }, None),
        // Down-back together for 10 frames (x -60, y full down).
        494 => (if f >= a && f < a + 10 { inputs_xy(NEUTRAL, -60 * forward.signum(), -STICK) } else { still }, None),
        // Falling onto the platform from above: the stick down throughout, at -80 (-0.63: under through_passable_ground_stick_y
        // 0.56, over the dive's -0.66), or neutral.
        480 => (down(NEUTRAL), None),
        481 => (inputs_xy(NEUTRAL, 0, -80), None),
        _ => (still, None),
    })
}

/// The stage's floors under each x (-120..120, step 1): rays down from y 150, each restarting under the last hit; PL lines
/// with each run of the same height, for the ray's flag true and false. Returns the left platform (x0, x1, y): a floor 10 to 45
/// up whose middle is left of 0.
unsafe fn probe_floors(boma: &mut BattleObjectModuleAccessor) -> Option<(f32, f32, f32)> {
    use crate::training::partner::vector::GameVector;
    let mut left = None;
    for flag in [true, false] {
        // (y, x0, x1) runs
        let mut runs: Vec<(f32, f32, f32)> = Vec::new();
        for xi in -120..=120 {
            let x = xi as f32;
            let mut y = 150.0f32;
            for _ in 0..4 {
                let start = GameVector::xy(x, y);
                let along = GameVector::xy(0.0, -(y + 100.0));
                let mut hit = GameVector::default();
                if !GroundModule::ray_check_hit_pos(boma, start.as_2f(), along.as_2f(), hit.as_2f_mut(), flag) {
                    break;
                }
                let hy = (hit.y * 100.0).round() / 100.0;
                match runs.iter_mut().find(|r| (r.0 - hy).abs() < 0.05 && (r.2 - (x - 1.0)).abs() < 0.01) {
                    Some(r) => r.2 = x,
                    None => runs.push((hy, x, x)),
                }
                y = hit.y - 0.5;
            }
        }
        for r in &runs {
            rep::note(format!("PL ray_flag={} y={:.2} x0={} x1={}", flag as i32, r.0, r.1, r.2));
            if flag && r.0 > 10.0 && r.0 < 45.0 && (r.1 + r.2) < 0.0 && r.2 - r.1 > 10.0 {
                left = Some((r.1, r.2, r.0));
            }
        }
    }
    left
}
const KIT_SLING_PLAN: [(u32, bool); 10] = [(1, true), (3, true), (5, true), (7, true), (9, true), (12, true), (1, false), (3, false), (5, false), (0, true)];
const KIT_SLING_RUN: u32 = 20;
/// A slingshot item's jump (frames after the stick went back; 0 for none) and whether the stick stays back.
fn sling_item(scenario: u32) -> Option<(u32, bool)> {
    KIT_SLING_ITEMS.iter().position(|&i| i == scenario).map(|n| KIT_SLING_PLAN[n])
}
const KIT_WALK_STICK: i32 = 70;
const KIT_WALK_PRESS_AT: u32 = 20;
const KIT_DINS_HOLD: u32 = 70;
const KIT_DINS_RUN_FRAMES: u32 = 160;
const KIT_AIR_PRESS_AT: u32 = 15;
const KIT_FW_STICK_FRAMES: u32 = 40;
const KIT_SPECIAL_RUN_FRAMES: u32 = 200;
// The specials capture (TAIGA-1-US-6, 2026-11-25): any fighter's four specials, each tapped once with its stick (neutral, forward,
// up, down), from standing on KIT_PRESS_AT and from a full hop on KIT_AIR_PRESS_AT, then the stick let go. The drill log's
// statuses, positions, boxes (H) and objects (A) show which are plain hitbox specials: boxes on the fighter, no object, no travel.
// They open KIT_GROUND_CYCLE, so the ground capture lane runs them first.
const KIT_SP_G_N: u32 = 520;
const KIT_SP_G_S: u32 = 521;
const KIT_SP_G_HI: u32 = 522;
const KIT_SP_G_LW: u32 = 523;
const KIT_SP_A_N: u32 = 524;
const KIT_SP_A_S: u32 = 525;
const KIT_SP_A_HI: u32 = 526;
const KIT_SP_A_LW: u32 = 527;
// The specials out of a dash and a run (TAIGA-1-US-7, 2026-11-25, the user: the planner never uses a special out of a dash or a
// run): each special pressed with its stick on the dash's frame SP_DASH_PRESS (the stick forward from KIT_PRESS_AT), and after
// SP_RUN_PRESS frames of the stick held forward (a run), then the stick let go. They open KIT_GROUND_CYCLE.
const KIT_SP_D_N: u32 = 528;
const KIT_SP_D_S: u32 = 529;
const KIT_SP_D_HI: u32 = 530;
const KIT_SP_D_LW: u32 = 531;
const KIT_SP_R_N: u32 = 532;
const KIT_SP_R_S: u32 = 533;
const KIT_SP_R_HI: u32 = 534;
const KIT_SP_R_LW: u32 = 535;
const KIT_MOVING_SPECIAL_ITEMS: [u32; 8] = [KIT_SP_D_N, KIT_SP_D_S, KIT_SP_D_HI, KIT_SP_D_LW, KIT_SP_R_N, KIT_SP_R_S, KIT_SP_R_HI, KIT_SP_R_LW];
const SP_DASH_PRESS: u32 = 4;
// 22, not 30: after 30 frames the runner reached the target standing at x=70 and pushed it (86 of the cast's reversed-special run
// captures and most neutral and down specials' carried speed, sp2/sp3), spoiling the measured paths. A run by frame 22 still
// (status 4 from the dash's frame ~11).
const SP_RUN_PRESS: u32 = 22;
// B-reversed specials (TAIGA-1-US-7, second reopen, 2026-11-26, the user: "teach the planner how to B Reverse"): each special
// pressed as in the items above, from standing (bg), on the dash's frame SP_DASH_PRESS (bd) and after SP_RUN_PRESS frames of
// running (br), then the stick held back for SP_REV_FRAMES frames from the frame after the press (a flick on the first two
// frames turned none of Captain Falcon's or Ryu's ground specials: trial sp3-186d3fff). The side special is pressed with the stick
// back, the up special on the back diagonal, the down special down and a little back. They open KIT_GROUND_CYCLE.
const KIT_SP_BG_N: u32 = 536;
const KIT_SP_BG_S: u32 = 537;
const KIT_SP_BG_HI: u32 = 538;
const KIT_SP_BG_LW: u32 = 539;
const KIT_SP_BD_N: u32 = 540;
const KIT_SP_BD_S: u32 = 541;
const KIT_SP_BD_HI: u32 = 542;
const KIT_SP_BD_LW: u32 = 543;
const KIT_SP_BR_N: u32 = 544;
const KIT_SP_BR_S: u32 = 545;
const KIT_SP_BR_HI: u32 = 546;
const KIT_SP_BR_LW: u32 = 547;
const KIT_REVERSE_SPECIAL_ITEMS: [u32; 12] = [
    KIT_SP_BG_N, KIT_SP_BG_S, KIT_SP_BG_HI, KIT_SP_BG_LW, KIT_SP_BD_N, KIT_SP_BD_S, KIT_SP_BD_HI, KIT_SP_BD_LW, KIT_SP_BR_N,
    KIT_SP_BR_S, KIT_SP_BR_HI, KIT_SP_BR_LW,
];
const SP_REV_FRAMES: u32 = 8;
// Turnaround and wavebounce trial (TAIGA-1-US-27, 2026-11-27): which neutral special presses turn the fighter on 13.0.5. Each
// item: (name, start, back, pre, after). start 0 standing (pressed on SP_TURN_AT), 1 on the dash's frame SP_DASH_PRESS, 2 after
// SP_RUN_PRESS frames of running; the special pressed with the stick `back` (0..127) against the facing; `pre` frames of the
// stick fully back before the press (the stick then neutral on the press, unless `back`); after the press, `after` -1 holds the
// stick fully back SP_REV_FRAMES frames, 1 fully forward (a wavebounce: the turnaround, then a B-reverse back), 0 lets it go.
// The first trial (sp8, Mario): standing, 40 and more turned the special on its frame 1, 32 and less didn't; 1-3 frames of the
// stick back first made a dash back; on the dash's frame 4 no special came out; out of a run 32 didn't turn it. The second trial
// (sp8b): where the side special starts, the wavebounce at 52, later dash frames (start 3: frame 8, 4: frame 12, 5: frame 16) and
// the run at 40 to 76. 40 to 76 turned it (88 and more: the side special); out of a dash it came out from frame 8 (12, 16 too);
// the wavebounce turned it on frames 1-3 and back on 4, its momentum turned back. The cast capture (sp9): the plan's presses, 52.
const SP_TURN_AT: u32 = 6;
const KIT_TURN_TRIAL: [(u32, &str, u8, i32, u32, i32); 6] = [
    (549, "ta_n_52", 0, 52, 0, 0),
    (554, "ta_n_52w", 0, 52, 0, 1),
    (558, "td8_n_52", 3, 52, 0, 0),
    (559, "td8_n_52w", 3, 52, 0, 1),
    (561, "tr_n_52", 2, 52, 0, 0),
    (562, "tr_n_52w", 2, 52, 0, 1),
];
fn turn_trial(scenario: u32) -> Option<(&'static str, u8, i32, u32, i32)> {
    KIT_TURN_TRIAL.iter().find(|t| t.0 == scenario).map(|t| (t.1, t.2, t.3, t.4, t.5))
}
// The projectile capture (TAIGA-1-US-28, sp7): the standing and reversed standing specials with the other fighters intangible
// (their entries' bits in CLEARED while it lasts), so a projectile's boxes are logged over its whole flight.
const PROJ_CLEAR_ITEMS: [u32; 8] =
    [KIT_SP_G_N, KIT_SP_G_S, KIT_SP_G_HI, KIT_SP_G_LW, KIT_SP_BG_N, KIT_SP_BG_S, KIT_SP_BG_HI, KIT_SP_BG_LW];
const NUM_OTHERS_MAX: i32 = 8;
static CLEARED: AtomicU32 = AtomicU32::new(0);
// Air specials (TAIGA-1-US-31, 2026-11-27): each special pressed in the air, its stick as story 10's (neutral, forward, up, down),
// then let go, so its path can be modelled from the speeds it comes in at. Each item: (id, name, kind, slot, press frame). kind:
// 0 short hop; 1 full hop; 2 full hop with the stick forward from KIT_DRIFT_FROM to the press (speed across); 3 full hop, then
// the stick back SP_REV_FRAMES frames after the press (air B-reverse); 4 out of a run (SP_RUN_PRESS frames), the jump on the
// run's last frame and the up special pressed `press` frames after it (jump-cancelled: in the jump squat or just after); 5 full
// hop, the special pressed with the stick back (the neutral special at AIR_TURN_PRESS_X, a turnaround; the side special full back),
// then the stick forward SP_REV_FRAMES frames (air wavebounce: it faces as it started, its momentum reversed); 6 as 2 (drifting
// forward), then the stick back as 3 (a B-reverse with speed across, for its momentum).
// slot 0 n, 1 s, 2 hi, 3 lw. The full hop's rising press is story 10's frame (KIT_AIR_PRESS_AT), its falling one AIR_FALL_AT.
const AIR_FALL_AT: u32 = 36; // 48 was after Fox landed (trial sp10, 2026-11-27)
// The neutral special's turnaround press in the air (story 32's ground TURN_PRESS_X: 40 to 76 turns it, 88 on is the side special).
const AIR_TURN_PRESS_X: i32 = 52;
const KIT_AIR_SPECIALS: [(u32, &str, u8, u8, u32); 28] = [
    (564, "as_sh_n", 0, 0, 7), (565, "as_sh_s", 0, 1, 7), (566, "as_sh_hi", 0, 2, 7), (567, "as_sh_lw", 0, 3, 7),
    (568, "as_fh_n", 1, 0, KIT_AIR_PRESS_AT), (569, "as_fh_s", 1, 1, KIT_AIR_PRESS_AT), (570, "as_fh_hi", 1, 2, KIT_AIR_PRESS_AT),
    (571, "as_fh_lw", 1, 3, KIT_AIR_PRESS_AT),
    (572, "as_fl_n", 1, 0, AIR_FALL_AT), (573, "as_fl_s", 1, 1, AIR_FALL_AT), (574, "as_fl_hi", 1, 2, AIR_FALL_AT),
    (575, "as_fl_lw", 1, 3, AIR_FALL_AT),
    (576, "as_fd_n", 2, 0, KIT_AIR_PRESS_AT), (577, "as_fd_s", 2, 1, KIT_AIR_PRESS_AT), (578, "as_fd_hi", 2, 2, KIT_AIR_PRESS_AT),
    (579, "as_fd_lw", 2, 3, KIT_AIR_PRESS_AT),
    (580, "as_br_n", 3, 0, KIT_AIR_PRESS_AT), (581, "as_br_s", 3, 1, KIT_AIR_PRESS_AT), (582, "as_br_hi", 3, 2, KIT_AIR_PRESS_AT),
    (583, "as_br_lw", 3, 3, KIT_AIR_PRESS_AT),
    (584, "as_jc_hi1", 4, 2, 1), (585, "as_jc_hi4", 4, 2, 4),
    (586, "as_wb_n", 5, 0, KIT_AIR_PRESS_AT), (587, "as_wb_s", 5, 1, KIT_AIR_PRESS_AT),
    (588, "as_bd_n", 6, 0, KIT_AIR_PRESS_AT), (589, "as_bd_s", 6, 1, KIT_AIR_PRESS_AT), (590, "as_bd_hi", 6, 2, KIT_AIR_PRESS_AT),
    (591, "as_bd_lw", 6, 3, KIT_AIR_PRESS_AT),
];
fn air_special(scenario: u32) -> Option<(&'static str, u8, u8, u32)> {
    KIT_AIR_SPECIALS.iter().find(|t| t.0 == scenario).map(|t| (t.1, t.2, t.3, t.4))
}
const SP_RUN_ITEMS: [u32; 8] =
    [KIT_SP_R_N, KIT_SP_R_S, KIT_SP_R_HI, KIT_SP_R_LW, KIT_SP_BR_N, KIT_SP_BR_S, KIT_SP_BR_HI, KIT_SP_BR_LW];
const SP_RUN_BACK: f32 = 35.0;
const SP_REV_STAND_ITEMS: [u32; 8] =
    [KIT_SP_BG_N, KIT_SP_BG_S, KIT_SP_BG_HI, KIT_SP_BG_LW, KIT_SP_BD_N, KIT_SP_BD_S, KIT_SP_BD_HI, KIT_SP_BD_LW];
const SP_REV_FORWARD: f32 = 30.0;
const KIT_PLAIN_SPECIAL_ITEMS: [u32; 8] =
    [KIT_SP_G_N, KIT_SP_G_S, KIT_SP_G_HI, KIT_SP_G_LW, KIT_SP_A_N, KIT_SP_A_S, KIT_SP_A_HI, KIT_SP_A_LW];
// The stick on a diagonal (127 / sqrt 2), and half way.
const DIAG: i32 = 90;
const HALF: i32 = 64;
const KIT_MOVE_ITEMS: [u32; 20] = [
    KIT_DRIFT_F, KIT_DRIFT_B, KIT_RUN_JUMP_F, KIT_RUN_JUMP_B, KIT_DOUBLE_F, KIT_DOUBLE_B, KIT_EARLY_3, KIT_EARLY_4, KIT_EARLY_5,
    KIT_DOUBLE_N, KIT_FF_EARLY, KIT_FF_TOP, KIT_FF_MID, KIT_FF_LATE, KIT_FF_HELD, KIT_FF_DRIFT, KIT_DJ_AIR_4, KIT_DJ_AIR_10,
    KIT_DJ_AIR_18, KIT_DJ_BACK_AIR_10,
];
// Only in KIT_MOVE's cycle: a full hop and a double jump (pressed on KIT_DOUBLE_AT, the stick neutral, or held back around the press
// for KIT_DJ_BACK_AIR_10), then a neutral air pressed 4, 10 or 18 frames after the double jump's press: what an aerial does to a
// double jump whose animation lifts the fighter (Kazuya, Ness, Lucas, Yoshi, Mewtwo, Sora) or whose root height only carries into
// an aerial (Captain Falcon's back double jump, Richter's, Link's): SSBU Reversing Agent docs/PARTNER_DI.md.
const KIT_DJ_AIR_4: u32 = 237;
const KIT_DJ_AIR_10: u32 = 238;
const KIT_DJ_AIR_18: u32 = 239;
const KIT_DJ_BACK_AIR_10: u32 = 240;
const KIT_DJ_ITEMS: [u32; 4] = [KIT_DJ_AIR_4, KIT_DJ_AIR_10, KIT_DJ_AIR_18, KIT_DJ_BACK_AIR_10];
// Only in KIT_MOVE's cycle: fast falls (SSBU Reversing Agent docs/PARTNER_DI.md). A full hop with the stick neutral, then down for
// one frame (a flick) on script frame `kit_ff_at`, then neutral: before the top of the hop (nothing, if the game only takes it once
// falling), and on three frames after. Then the stick held down from before the top (whether holding gets it at the top), and
// drifting forward with the flick on the diagonal of forward and down (what the flick does to the drift).
// Not 189 to 198: KIT_SLING_ITEMS.
const KIT_FF_EARLY: u32 = 231;
const KIT_FF_TOP: u32 = 232;
const KIT_FF_MID: u32 = 233;
const KIT_FF_LATE: u32 = 234;
const KIT_FF_HELD: u32 = 235;
const KIT_FF_DRIFT: u32 = 236;

fn kit_ff_at(scenario: u32) -> u32 {
    match scenario {
        KIT_FF_EARLY | KIT_FF_HELD => 18,
        KIT_FF_TOP => 28,
        KIT_FF_LATE => 42,
        _ => 34,
    }
}
const KIT_DRIFT_FROM: u32 = 6;
const KIT_DRIFT_FRAMES: u32 = 30;
const KIT_RUN_FRAMES: u32 = 10;
const KIT_MOVE_RUN_FRAMES: u32 = 130;
// Long enough for the slowest smash to end.
const KIT_GROUND_RUN_FRAMES: u32 = 90;
// A dash this long, then the attack.
const KIT_DASH_FRAMES: u32 = 8;
// Up and down tilts: below the tap jump's reach and the smash threshold.
const KIT_TILT_Y: i32 = 50;

// At The Hit has no reps to time the scripted P1 by: each cycle loads the save state, and P1 tilts this far in.
const WATCH_CYCLE_FRAMES: u32 = 270;
// A rep list's cycle: 4,350 starts sweep reps (milestone 2, PC, 2026-11-17) all had their outcome by frame 152 of the cycle, a
// forward smash launches about 9 frames later than the tilt: 180 leaves some 20 frames over. A rep still running at the next
// load ends `paused`, which a sweep's stats show.
const LIST_CYCLE_FRAMES: u32 = 180;
// With end= (the cycle ends once its rep's outcome is in) the longest a cycle runs is longer: a multi-hit aerial's holds put its
// last hit later by their hitlag, and its rep then waits up to 30 frames for the launch (box, test batch mh1, 2026-11-19: 5 of
// Mewtwo's 59 reps against Samus ended `paused`; the one looked at had its last hit on cycle frame 153, after 4 holds). Only a
// rep still running reaches it.
const LIST_CYCLE_MAX_FRAMES: u32 = 260;

/// The longest a rep list's cycle runs: `LIST_CYCLE_MAX_FRAMES` with end=, else `LIST_CYCLE_FRAMES`.
fn list_cycle_frames() -> u32 {
    if CYCLE_END.load(Relaxed) > 0 {
        LIST_CYCLE_MAX_FRAMES
    } else {
        LIST_CYCLE_FRAMES
    }
}
const WATCH_TILT_AT: u32 = 80;
// A rep list's cycle can be shorter (milestone 2, 2026-11-18), as CYCLE_FILE on the SD says when the list starts:
//   skip=<n>  the pre-roll starts n frames after this cycle's save state load has ended with every fighter standing still on
//             the ground (the frames between are skipped), instead of on frame PRE_ROLL_FROM whatever the load took. If the
//             load is still going by then, the cycle's clock waits for it (at most CYCLE_HOLD_MAX frames).
//   end=<n>   the next rep's load comes n frames after this rep's outcome, once no fighter has a hitbox out, is in hitlag or has
//             an article it didn't have at the pre-roll's start, instead of on frame LIST_CYCLE_FRAMES (still the longest a
//             cycle runs: a rep running past it ends `paused`).
//   pin=1     each rep's set-up the same whatever the rep before it left (2026-11-19, cycle_pin): every fighter standing in
//             WAIT is held in its `wait` motion's frame 0, and until the pre-roll's start each fighter whose load is done is
//             held at the load's spot.
//   trace=1   a CF line per fighter per frame from the load to P1's input (what the set-up does frame by frame).
// Either 0 or left out: the fixed cycle. Every list rep logs CY lines either way (the fighters at the pre-roll's start and
// at P1's input), to check a shorter cycle sets each rep up as the fixed one does.
const CYCLE_FILE: &str = "sd:/ultimate/TrainingModpack/partner/cycle.txt";
const CYCLE_HOLD_MAX: u32 = 120;
// A line is added as a rep list ends. A test run's input script waits for it (the recomp lane's SSBU_SEQ_DONE_FILE), so the
// match is quit as soon as the list is done, however long its cycles took.
const LIST_DONE_FILE: &str = "sd:/ultimate/TrainingModpack/partner/list_done.txt";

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
// A loop that takes a list of scenarios in turn, one a rep: 0 none, 1 AIRS_ITEMS, 2 KIT_ITEMS; and how many reps it has started.
static LOOP_CYCLE: AtomicU32 = AtomicU32::new(0);
static LOOP_CYCLE_N: AtomicU32 = AtomicU32::new(0);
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
// The At The Hit sweep's table: 0 the usual one (watch_step), 1 the specials one (SPECIAL_WATCH_SWEEP).
static WATCH_TABLE: AtomicU32 = AtomicU32::new(0);
// The starts sweep's steps: STARTS_PICK (false), or AIR_PICK (true, AIR_SPECIAL_SWEEP).
static AIR_STARTS: AtomicBool = AtomicBool::new(false);
// Or MOVING_PICK (true, MOVING_SPECIAL_SWEEP).
static MOVING_STARTS: AtomicBool = AtomicBool::new(false);
static PROBING: AtomicBool = AtomicBool::new(false);
static LAST_PROBE: [AtomicU32; 4] = [AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX)];
static CALIB_FRAME: AtomicU32 = AtomicU32::new(0);
// CYCLE_FILE's skip= and end= for this list (0: off).
static CYCLE_SKIP: AtomicU32 = AtomicU32::new(0);
static CYCLE_END: AtomicU32 = AtomicU32::new(0);
// CYCLE_FILE's pin=1 and trace=1 for this list.
static CYCLE_PIN: AtomicBool = AtomicBool::new(false);
static CYCLE_TRACE: AtomicBool = AtomicBool::new(false);
// Per fighter under pin=1: the frame it was last set to its held wait pose (u32::MAX: not held).
static HELD_FROM: [AtomicU32; 4] = [AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX)];
// Frames a fighter has to have been held before it counts as still under pin=1: the push between fighters fades out in
// under 10 (jostle_brake 0.045 a frame from at most 0.4), so its speed is the same each rep by then.
const HELD_SETTLE: u32 = 12;
// This cycle: its load seen under way; over with every fighter still (or given up on); the frames the clock waited for it.
static CYCLE_LOAD_SEEN: AtomicBool = AtomicBool::new(false);
static CYCLE_ANCHORED: AtomicBool = AtomicBool::new(false);
static CYCLE_HELD: AtomicU32 = AtomicU32::new(0);
// The reps finished as P1's input came, and the cycle frame this cycle's rep finished on (u32::MAX: not yet).
static CYCLE_FINISH_BASE: AtomicU32 = AtomicU32::new(0);
static CYCLE_FINISHED_AT: AtomicU32 = AtomicU32::new(u32::MAX);
// Per fighter, from its hook: standing still on the ground (WAIT, no speed, no hitlag); calm (no hitbox out, no hitlag, its
// articles as at the pre-roll's start); its articles at the pre-roll's start.
static STILL: [AtomicBool; 4] = [AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false)];
static CALM: [AtomicBool; 4] = [AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false)];
static SETUP_ARTS: [AtomicU64; 4] = [AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0)];

/// Partner test batches (the recomp lane's one boot, many pairs, 2026-11-18): called when a new match creates the partner
/// (doubles.rs create_fighter_entry_hook, entry 2). Everything the drill and the Right press change goes back to how a fresh
/// boot has it before its first Right press: this script's run state (the scenario stays: the rep list's), the menu (as it
/// was at the first match), the save states (slots reloaded from the file, no load under way, no target percent) and the rep
/// log, so a pair's reps don't depend on the pair before it in the same process. Without this the last pair's drill keeps
/// cycling into the next match (its first save state load kills the target on frame 1).
/// Batch runs (the recomp lane's one boot, many pairs, 2026-11-18): the menu options' random picks (byteflags' get_random,
/// e.g. the tech option) come from rand's thread_rng, not the game's streams. A run of its own seeds the battle thread's
/// generator at the match's first pick, from nn::os::GenerateRandomBytes (the runtime's fixed stream, which batch mode puts
/// back where match 1 had it). So from match 2 on, that generator is swapped for its clone at the first hook on the battle
/// thread that reads a CPU profile: rand's clone has nothing buffered and reseeds at its first use, as a new one does.
/// The battle thread is P1's input-mapping hook's (the game's main thread); the loading thread that runs the first fighter
/// hooks of a match has a thread_rng of its own (bt12: the swap made there seeded a new one and left the battle one going).
static MATCHES: AtomicU32 = AtomicU32::new(0);
static FRESH_RNG_DUE: AtomicBool = AtomicBool::new(false);
static BATTLE_THREAD: AtomicUsize = AtomicUsize::new(0);

pub fn fresh_rng_if_due() {
    if !FRESH_RNG_DUE.load(Relaxed) {
        return;
    }
    let me = unsafe { skyline::nn::os::GetCurrentThread() } as usize;
    if me == 0 || me != BATTLE_THREAD.load(Relaxed) || !FRESH_RNG_DUE.swap(false, Relaxed) {
        return;
    }
    // rand 0.7.4 (the skyline-rs fork, src/rngs/thread.rs): ThreadRng is one Rc<UnsafeCell<ReseedingRng<Core, OsRng>>>,
    // with Core = ChaCha12Core (src/rngs/std.rs) on every target but emscripten.
    type Inner = rand::rngs::adapter::ReseedingRng<rand_chacha::ChaCha12Core, rand::rngs::OsRng>;
    let rc: std::rc::Rc<core::cell::UnsafeCell<Inner>> = unsafe { core::mem::transmute(rand::thread_rng()) };
    unsafe {
        let r = &mut *rc.get();
        *r = r.clone();
    }
    keep_line(format!("N f={} random picks: generator emptied, reseeds at its first pick", FRAME.load(Relaxed)));
}

pub fn new_match() {
    static BOOT_MENU: Mutex<Option<crate::common::consts::TrainingModpackMenu>> = Mutex::new(None);
    if let Ok(mut boot) = BOOT_MENU.lock() {
        match *boot {
            None => *boot = Some(read_with(&MENU, |m| *m)),
            Some(m) => *lock_write(&MENU) = m,
        }
    }
    JUMP_HOLD.store(6, Relaxed);
    RUNNING.store(false, Relaxed);
    RUN.store(0, Relaxed);
    SCRIPT_FRAME.store(0, Relaxed);
    RUN_LR.store(1, Relaxed);
    SETTLE.store(0, Relaxed);
    LOOPING.store(false, Relaxed);
    LOOP_SCENARIO.store(FAIR, Relaxed);
    REP_SCRIPT_STARTED.store(false, Relaxed);
    LOOP_CYCLE.store(0, Relaxed);
    LOOP_CYCLE_N.store(0, Relaxed);
    TRIGGER.store(NO_TRIGGER, Relaxed);
    TRIGGER_READY.store(true, Relaxed);
    WAS_LOADING.store(false, Relaxed);
    LOAD_WINDOW.store(0, Relaxed);
    LOADS.store(0, Relaxed);
    for f in &LAST_FRAME {
        f.store(0, Relaxed);
    }
    for s in &LAST_STATUS {
        s.store(-1, Relaxed);
    }
    SWEEPING.store(false, Relaxed);
    SWEEP_BASE.store(0, Relaxed);
    SWEEP_STEP.store(u32::MAX, Relaxed);
    P1_SCRIPTED.store(false, Relaxed);
    RETURN_SWEEPING.store(false, Relaxed);
    QUIET.store(false, Relaxed);
    PLANNING_ON.store(true, Relaxed);
    P1_LR.store(1, Relaxed);
    SWEEP_TABLE.store(0, Relaxed);
    WATCH_SWEEPING.store(false, Relaxed);
    WATCH_FRAME.store(0, Relaxed);
    WATCH_CYCLES.store(0, Relaxed);
    CALIBRATING.store(false, Relaxed);
    STARTS_SWEEPING.store(false, Relaxed);
    WATCH_TABLE.store(0, Relaxed);
    AIR_STARTS.store(false, Relaxed);
    MOVING_STARTS.store(false, Relaxed);
    PROBING.store(false, Relaxed);
    for p in &LAST_PROBE {
        p.store(u32::MAX, Relaxed);
    }
    CALIB_FRAME.store(0, Relaxed);
    CYCLE_SKIP.store(0, Relaxed);
    CYCLE_END.store(0, Relaxed);
    CYCLE_PIN.store(false, Relaxed);
    CYCLE_TRACE.store(false, Relaxed);
    CYCLE_LOAD_SEEN.store(false, Relaxed);
    CYCLE_ANCHORED.store(false, Relaxed);
    CYCLE_HELD.store(0, Relaxed);
    CYCLE_FINISH_BASE.store(0, Relaxed);
    CYCLE_FINISHED_AT.store(u32::MAX, Relaxed);
    for e in 0..4 {
        STILL[e].store(false, Relaxed);
        CALM[e].store(false, Relaxed);
        SETUP_ARTS[e].store(0, Relaxed);
        HELD_FROM[e].store(u32::MAX, Relaxed);
    }
    LIST_ON.store(false, Relaxed);
    P1_SMASH.store(false, Relaxed);
    P1_UP.store(false, Relaxed);
    if let Ok(mut list) = REP_LIST.lock() {
        list.clear();
    }
    unsafe {
        crate::training::save_states::new_match();
    }
    rep::new_match();
    crate::training::partner::hurt::clear_memory();
    crate::training::frame_counter::new_match();
    if MATCHES.fetch_add(1, Relaxed) > 0 {
        FRESH_RNG_DUE.store(true, Relaxed);
    }
    keep_line(format!("N f={} new match: drill state as at boot", FRAME.load(Relaxed)));
}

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

/// KIT_GM_DD_ITEMS' input on script frame `f`: dash dances, fox trots and dashes at a stick strength.
fn kit_dash_dance(scenario: u32, f: u32, forward: i32, back: i32) -> Option<(MappedInputs, Option<i32>)> {
    if f >= KIT_GROUND_RUN_FRAMES {
        return None;
    }
    let stick = |x: i32| inputs(NEUTRAL, x);
    let grab = |x: i32| inputs(Buttons::from_bits_truncate(NEUTRAL.bits() | Buttons::GUARD.bits() | Buttons::CATCH.bits()), x);
    let fw = forward.signum();
    let i = KIT_GM_DD_ITEMS.iter().position(|&i| i == scenario).unwrap();
    const BACK: [u32; 13] = [3, 5, 6, 7, 8, 10, 12, 13, 14, 15, 16, 18, 22];
    const TROT: [u32; 9] = [6, 10, 12, 13, 14, 15, 16, 18, 24];
    const HOLD: [i32; 5] = [127, 120, 114, 110, 108];
    const BB: [u32; 9] = [3, 5, 6, 10, 12, 14, 15, 17, 18];
    const BT: [u32; 5] = [10, 12, 14, 15, 17];
    let input = match i {
        0..=12 => { let k = BACK[i]; if f < k { stick(forward) } else if f < k + 25 { stick(back) } else { stick(0) } }
        13..=21 => { let k = TROT[i - 13]; if f < k { stick(forward) } else if f == k { stick(0) } else if f < k + 26 { stick(forward) } else { stick(0) } }
        22 => { let k = 15; if f < k { stick(forward) } else if f <= k + 1 { stick(0) } else if f < k + 27 { stick(forward) } else { stick(0) } }
        23..=27 => stick(if f < 50 { HOLD[i - 23] * fw } else { 0 }),
        28 => stick(if f < 3 { forward } else if f < 50 { 110 * fw } else { 0 }),
        29 => { let k = 15; if f < k { stick(110 * fw) } else if f == k { stick(0) } else if f < k + 26 { stick(110 * fw) } else { stick(0) } }
        // Out of a dash back from standing: the stick forward again from frame k (a dance), or let go on k and back again (a trot).
        30..=38 => { let k = BB[i - 30]; if f < k { stick(back) } else if f < k + 25 { stick(forward) } else { stick(0) } }
        39..=43 => { let k = BT[i - 39]; if f < k { stick(back) } else if f == k { stick(0) } else if f < k + 26 { stick(back) } else { stick(0) } }
        // A run back at 108 (just over the dash's 0.85) for 30 frames, then a pivot grab: the stick full forward with the grab on
        // frame 30, or the stick forward on 30 (the run's turnaround) and the grab on 31.
        44 => { let b = back.signum() * 108; if f < 30 { stick(b) } else if f == 30 { grab(forward) } else { stick(0) } }
        45 => { let b = back.signum() * 108; if f < 30 { stick(b) } else if f == 30 { stick(forward) } else if f == 31 { grab(forward) } else { stick(0) } }
        // The run's turnaround out of a run back of 18 frames (short of the other fighters, who pushed the 30-frame captures' runs):
        // the stick flicked forward on 18 and held, then a tilt on the turnaround's frame k (18 + k), a jump with the C-stick up,
        // or a grab.
        46..=50 => {
            let (k, attack) = match i { 46 => (2, inputs_xy(ATTACK, 0, 50)), 47 => (2, inputs_xy(ATTACK, 0, -50)), 48 => (2, inputs(ATTACK, TILT_STICK * fw)), 49 => (1, inputs(ATTACK, TILT_STICK * fw)), _ => (1, inputs_xy(ATTACK, 0, 50)) };
            if f < 18 { stick(back) } else if f == 18 + k { attack } else if f < 18 + k { stick(forward) } else { stick(0) }
        }
        51 => match f { 0..=17 => stick(back), 18 => inputs(JUMP, forward), 19 => { let mut c = inputs_xy(Buttons::from_bits_truncate(Buttons::ATTACK.bits() | Buttons::SMASH.bits() | Buttons::CSTICK_ON.bits()), 0, STICK); c.rstick_y = STICK as i8; c } _ => stick(0) },
        _ => { let k = if i == 52 { 1 } else { 3 }; if f < 18 { stick(back) } else if f == 18 + k { grab(forward) } else if f < 18 + k { stick(forward) } else { stick(0) } }
    };
    Some((input, None))
}

/// KIT_GM_ITEMS' input on script frame `f` (KIT_GROUND_RUN_FRAMES each), `forward` and `back` the full stick each way.
fn kit_ground_move(scenario: u32, f: u32, forward: i32, back: i32) -> Option<(MappedInputs, Option<i32>)> {
    if f >= KIT_GROUND_RUN_FRAMES {
        return None;
    }
    let smash = Buttons::from_bits_truncate(ATTACK.bits() | Buttons::SMASH.bits());
    let tilt = |way: i32| inputs(ATTACK, TILT_STICK * way.signum());
    let stick = |x: i32| inputs(NEUTRAL, x);
    let input = match scenario {
        KIT_GM_WALK_SLOW => stick(if f < 40 { 40 * forward.signum() } else { 0 }),
        KIT_GM_WALK_MID => stick(if f < 40 { 80 * forward.signum() } else { 0 }),
        KIT_GM_WALK_RAMP => stick(if f < 40 { (20 * (f as i32 + 1)).min(100) * forward.signum() } else { 0 }),
        KIT_GM_DASH_3 => stick(if f < 3 { forward } else { 0 }),
        KIT_GM_DASH_9 => stick(if f < 9 { forward } else { 0 }),
        KIT_GM_DASH_20 => stick(if f < 20 { forward } else { 0 }),
        KIT_GM_RUN_BACK => stick(if f < 40 { back } else { 0 }),
        KIT_GM_DASH_BACK_5 => stick(if f < 5 { forward } else if f < 17 { back } else { 0 }),
        KIT_GM_PIVOT_FTILT => match f {
            0..=4 => stick(forward),
            5 => stick(back),
            10 => tilt(back),
            _ => stick(0),
        },
        KIT_GM_TURN => stick(if f == 0 { 40 * back.signum() } else { 0 }),
        KIT_GM_TURN_FTILT => match f {
            0 => stick(40 * back.signum()),
            2 => tilt(back),
            _ => stick(0),
        },
        KIT_GM_DASH_USMASH_2 | KIT_GM_DASH_USMASH_8 | KIT_GM_DASH_FSMASH_2 | KIT_GM_DASH_FSMASH_6 => {
            let at = match scenario {
                KIT_GM_DASH_USMASH_2 | KIT_GM_DASH_FSMASH_2 => 2,
                KIT_GM_DASH_FSMASH_6 => 6,
                _ => 8,
            };
            let up = matches!(scenario, KIT_GM_DASH_USMASH_2 | KIT_GM_DASH_USMASH_8);
            if f < at {
                stick(forward)
            } else if f == at {
                if up { inputs_xy(smash, 0, STICK) } else { inputs_xy(smash, forward, 0) }
            } else {
                stick(0)
            }
        }
        KIT_GM_DASH_ATTACK_1 => match f {
            0 => stick(forward),
            1 => inputs(ATTACK, forward),
            _ => stick(0),
        },
        KIT_GM_RUN_ATTACK_BACK | KIT_GM_RUN_USMASH_BACK => match f {
            0..=29 => stick(back),
            30 if scenario == KIT_GM_RUN_ATTACK_BACK => inputs(ATTACK, back),
            30 => inputs_xy(smash, 0, STICK),
            _ => stick(0),
        },
        KIT_GM_DASH_FTILT => match f {
            0..=3 => stick(forward),
            4 => tilt(forward),
            _ => stick(0),
        },
        KIT_GM_DASH_STOP_FTILT => match f {
            0..=3 => stick(forward),
            6 => tilt(forward),
            _ => stick(0),
        },
        KIT_GM_BRAKE_FTILT_BACK => match f {
            0..=29 => stick(back),
            33 => tilt(back),
            _ => stick(0),
        },
        _ => return None,
    };
    Some((input, None))
}

/// KIT_GM2_ITEMS' input on script frame `f` (KIT_GROUND_RUN_FRAMES each).
fn kit_ground_move2(scenario: u32, f: u32, forward: i32, back: i32) -> Option<(MappedInputs, Option<i32>)> {
    if f >= KIT_GROUND_RUN_FRAMES {
        return None;
    }
    let smash = Buttons::from_bits_truncate(ATTACK.bits() | Buttons::SMASH.bits());
    let tilt = |way: i32| inputs(ATTACK, TILT_STICK * way.signum());
    let stick = |x: i32| inputs(NEUTRAL, x);
    let fw = forward.signum();
    // Just under the dash's stick (0.85 of 127 is 107.95), then full from script frame `full_on` (0-based) to `until`.
    let walk = |f: u32, first: i32, full_on: u32, until: u32| {
        if f >= until {
            stick(0)
        } else if f < full_on {
            stick(first * fw)
        } else {
            stick(forward)
        }
    };
    const WALK_ATTACK_AT: u32 = 12;
    // The C-stick: the right stick with CSTICK_ON (the flag the game's input mapping sets for it), the left stick as given.
    // The C-stick as the game's mapping makes it: Smash mode (Attack | Smash | CStickOn, the main stick on the C-stick's way) and Tilt
    // mode (Attack | CStickOn, the main stick on its way at 60).
    let cs = |x: i32, y: i32| {
        let mut i = inputs_xy(Buttons::from_bits_truncate(Buttons::ATTACK.bits() | Buttons::SMASH.bits() | Buttons::CSTICK_ON.bits()), x, y);
        i.rstick_x = x as i8;
        i.rstick_y = y as i8;
        i
    };
    let ct = |x: i32, y: i32| {
        let s = |v: i32| v.signum() * 60;
        let mut i = inputs_xy(Buttons::from_bits_truncate(Buttons::ATTACK.bits() | Buttons::CSTICK_ON.bits()), s(x), s(y));
        i.rstick_x = x as i8;
        i.rstick_y = y as i8;
        i
    };
    let cstick = |b: Buttons, lx: i32, ly: i32, rx: i32, ry: i32| {
        let mut i = inputs_xy(Buttons::from_bits_truncate(b.bits() | Buttons::CSTICK_ON.bits()), lx, ly);
        i.rstick_x = rx as i8;
        i.rstick_y = ry as i8;
        i
    };
    let input = match scenario {
        KIT_GM_WALK_OPT2 => walk(f, 107, 1, 24),
        KIT_GM_WALK_OPT3 => walk(f, 107, 2, 24),
        KIT_GM_WALK_OPT4 => walk(f, 107, 3, 24),
        KIT_GM_WALK_107 => walk(f, 107, 99, 24),
        KIT_GM_WALK_OPT3_100 => walk(f, 100, 2, 24),
        KIT_GM_WALK_JAB | KIT_GM_WALK_FTILT | KIT_GM_WALK_UTILT | KIT_GM_WALK_DTILT | KIT_GM_WALK_FSMASH | KIT_GM_WALK_USMASH
        | KIT_GM_WALK_DSMASH => {
            let a = WALK_ATTACK_AT;
            if f < a {
                walk(f, 107, 2, a)
            } else {
                match (scenario, f - a) {
                    (KIT_GM_WALK_JAB, 0) => inputs(ATTACK, 0),
                    (KIT_GM_WALK_FTILT, 0) => tilt(forward),
                    (KIT_GM_WALK_UTILT, 0) => inputs_xy(ATTACK, 0, 50),
                    (KIT_GM_WALK_DTILT, 0..=1) => inputs_xy(NEUTRAL, 0, -50),
                    (KIT_GM_WALK_DTILT, 2) => inputs_xy(ATTACK, 0, -50),
                    (KIT_GM_WALK_FSMASH, 0) => inputs_xy(smash, forward, 0),
                    (KIT_GM_WALK_USMASH, 0) => inputs_xy(smash, 0, STICK),
                    (KIT_GM_WALK_DSMASH, 0) => inputs_xy(smash, 0, -STICK),
                    _ => stick(0),
                }
            }
        }
        KIT_GM_DBACK_TURN_SMASHIN_0 | KIT_GM_DBACK_TURN_FTILT_1 | KIT_GM_DBACK_TURN_FTILT_2 | KIT_GM_DBACK_TURN_FTILT_3
        | KIT_GM_DBACK_TURN_DSMASH_1 => match (scenario, f) {
            (_, 0..=7) => stick(back),
            (KIT_GM_DBACK_TURN_SMASHIN_0, 8) => inputs(ATTACK, forward),
            (_, 8) => stick(forward),
            (KIT_GM_DBACK_TURN_FTILT_1, 9) | (KIT_GM_DBACK_TURN_FTILT_2, 10) | (KIT_GM_DBACK_TURN_FTILT_3, 11) => tilt(forward),
            (KIT_GM_DBACK_TURN_DSMASH_1, 9) => inputs_xy(smash, 0, -STICK),
            _ => stick(0),
        },
        KIT_GM_SBACK_FTILT_1 => match f {
            0 => stick(back),
            1 => tilt(back),
            _ => stick(0),
        },
        KIT_GM_BRAKE_JAB_BACK | KIT_GM_BRAKE_DSMASH_BACK | KIT_GM_BRAKE_FSMASH_BACK | KIT_GM_BRAKE_USMASH_BACK
        | KIT_GM_BRAKE_DTILT_BACK => match (scenario, f) {
            (_, 0..=29) => stick(back),
            (KIT_GM_BRAKE_JAB_BACK, 33) => inputs(ATTACK, 0),
            (KIT_GM_BRAKE_DSMASH_BACK, 33) => inputs_xy(smash, 0, -STICK),
            (KIT_GM_BRAKE_FSMASH_BACK, 33) => inputs_xy(smash, back, 0),
            (KIT_GM_BRAKE_USMASH_BACK, 33) => inputs_xy(smash, 0, STICK),
            (KIT_GM_BRAKE_DTILT_BACK, 33..=34) => inputs_xy(NEUTRAL, 0, -50),
            (KIT_GM_BRAKE_DTILT_BACK, 35) => inputs_xy(ATTACK, 0, -50),
            _ => stick(0),
        },
        KIT_GM_JAB_STRING_3 | KIT_GM_JAB_STRING_4 | KIT_GM_JAB_STRING_5 | KIT_GM_JAB_STRING_6 | KIT_GM_JAB_STRING_8
        | KIT_GM_JAB_STRING_10 => {
            let d = match scenario {
                KIT_GM_JAB_STRING_3 => 3,
                KIT_GM_JAB_STRING_4 => 4,
                KIT_GM_JAB_STRING_5 => 5,
                KIT_GM_JAB_STRING_6 => 6,
                KIT_GM_JAB_STRING_8 => 8,
                _ => 10,
            };
            if f == 0 || f == d || f == 2 * d { inputs(ATTACK, 0) } else { stick(0) }
        }
        KIT_GM_RUN_TURN_UTILT_1 | KIT_GM_RUN_TURN_UTILT_2 | KIT_GM_RUN_TURN_UTILT_3 | KIT_GM_RUN_TURN_DTILT_1 | KIT_GM_RUN_TURN_DTILT_2 | KIT_GM_RUN_TURN_DTILT_3 | KIT_GM_RUN_TURN_FTILT_0 | KIT_GM_RUN_TURN_FTILT_1 | KIT_GM_RUN_TURN_FTILT_2 | KIT_GM_RUN_TURN_FTILT_3 => {
            let (k, attack) = match scenario {
                KIT_GM_RUN_TURN_UTILT_1 => (1, inputs_xy(ATTACK, 0, 50)),
                KIT_GM_RUN_TURN_UTILT_2 => (2, inputs_xy(ATTACK, 0, 50)),
                KIT_GM_RUN_TURN_UTILT_3 => (3, inputs_xy(ATTACK, 0, 50)),
                KIT_GM_RUN_TURN_DTILT_1 => (1, inputs_xy(ATTACK, 0, -50)),
                KIT_GM_RUN_TURN_DTILT_2 => (2, inputs_xy(ATTACK, 0, -50)),
                KIT_GM_RUN_TURN_DTILT_3 => (3, inputs_xy(ATTACK, 0, -50)),
                KIT_GM_RUN_TURN_FTILT_0 => (0, tilt(forward)),
                KIT_GM_RUN_TURN_FTILT_1 => (1, tilt(forward)),
                KIT_GM_RUN_TURN_FTILT_2 => (2, tilt(forward)),
                _ => (3, tilt(forward)),
            };
            match f {
                0..=29 => stick(back),
                _ if f == 30 + k => attack,
                30..=33 if f < 30 + k => stick(forward),
                _ => stick(0),
            }
        }
        KIT_GM_RUN_FTILT_BACK | KIT_GM_RUN_UTILT_BACK | KIT_GM_RUN_DTILT_BACK | KIT_GM_RUN_CROUCH_DTILT_BACK | KIT_GM_RUN_FSMASH_BACK
        | KIT_GM_RUN_DSMASH_BACK | KIT_GM_RUN_JAB_BACK | KIT_GM_RUN_FSMASH_TURN => match (scenario, f) {
            (_, 0..=29) => stick(back),
            (KIT_GM_RUN_FTILT_BACK, 30) => tilt(back),
            (KIT_GM_RUN_UTILT_BACK, 30) => inputs_xy(ATTACK, 0, 50),
            (KIT_GM_RUN_DTILT_BACK, 30) => inputs_xy(ATTACK, 0, -50),
            (KIT_GM_RUN_CROUCH_DTILT_BACK, 30..=31) => inputs_xy(NEUTRAL, 0, -50),
            (KIT_GM_RUN_CROUCH_DTILT_BACK, 32) => inputs_xy(ATTACK, 0, -50),
            (KIT_GM_RUN_FSMASH_BACK, 30) => inputs_xy(smash, back, 0),
            (KIT_GM_RUN_DSMASH_BACK, 30) => inputs_xy(smash, 0, -STICK),
            (KIT_GM_RUN_JAB_BACK, 30) => inputs(ATTACK, 0),
            (KIT_GM_RUN_FSMASH_TURN, 30) => inputs_xy(smash, forward, 0),
            _ => stick(0),
        },
        KIT_GM_RUN_C_DOWN | KIT_GM_RUN_C_DOWN_ATK | KIT_GM_RUN_C_BACK | KIT_GM_RUN_C_FWD | KIT_GM_RUN_C_UP | KIT_GM_RUN_FLICK_DSMASH
        | KIT_GM_RUN_GAP1_FTILT | KIT_GM_RUN_GAP1_DTILT | KIT_GM_RUN_GAP1_DSMASH | KIT_GM_RUN_DIAG_DTILT => match (scenario, f) {
            (_, 0..=29) => stick(back),
            (KIT_GM_RUN_C_DOWN, 30) => cstick(NEUTRAL, back, 0, 0, -STICK),
            (KIT_GM_RUN_C_DOWN_ATK, 30) => cstick(smash, back, 0, 0, -STICK),
            (KIT_GM_RUN_C_BACK, 30) => cstick(NEUTRAL, back, 0, back, 0),
            (KIT_GM_RUN_C_FWD, 30) => cstick(NEUTRAL, back, 0, forward, 0),
            (KIT_GM_RUN_C_UP, 30) => cstick(NEUTRAL, back, 0, 0, STICK),
            (KIT_GM_RUN_FLICK_DSMASH, 30) => inputs_xy(ATTACK, 0, -STICK),
            (KIT_GM_RUN_GAP1_FTILT, 31) => tilt(back),
            (KIT_GM_RUN_GAP1_DTILT, 30) => inputs_xy(NEUTRAL, 0, -50),
            (KIT_GM_RUN_GAP1_DTILT, 31) => inputs_xy(ATTACK, 0, -50),
            (KIT_GM_RUN_GAP1_DSMASH, 31) => inputs_xy(smash, 0, -STICK),
            (KIT_GM_RUN_DIAG_DTILT, 30) => inputs_xy(ATTACK, 45 * back.signum(), -45),
            _ => stick(0),
        },
        KIT_GM_RUN_CS_DOWN | KIT_GM_RUN_CS_BACK | KIT_GM_RUN_CS_FWD | KIT_GM_RUN_CS_UP | KIT_GM_RUN_CT_DOWN | KIT_GM_RUN_CT_BACK => {
            match (scenario, f) {
                (_, 0..=29) => stick(back),
                (KIT_GM_RUN_CS_DOWN, 30) => cs(0, -STICK),
                (KIT_GM_RUN_CS_BACK, 30) => cs(back, 0),
                (KIT_GM_RUN_CS_FWD, 30) => cs(forward, 0),
                (KIT_GM_RUN_CS_UP, 30) => cs(0, STICK),
                (KIT_GM_RUN_CT_DOWN, 30) => ct(0, -STICK),
                (KIT_GM_RUN_CT_BACK, 30) => ct(back, 0),
                _ => stick(0),
            }
        }
        _ if KIT_GM_PG_ITEMS.contains(&scenario) => {
            let grab = |x: i32| inputs(Buttons::from_bits_truncate(NEUTRAL.bits() | Buttons::GUARD.bits() | Buttons::CATCH.bits()), x);
            let at = |base: u32| KIT_GM_PG_ITEMS.iter().position(|&i| i == scenario).unwrap() as u32 - base;
            let i = KIT_GM_PG_ITEMS.iter().position(|&i| i == scenario).unwrap() as u32;
            match i {
                // The standing turn: the stick back at 60 (past turn_stick_x, under the dash's 0.85: a full stick gave a dash back, pg1)
                // from frame 0, the grab on frame k (1 to 6) with it held; or on frame 8 with it let go after frame 1.
                0..=5 => { let k = at(0) + 1; let b = back.signum() * 60; if f < k { stick(b) } else if f == k { grab(b) } else { stick(0) } }
                6 => match f { 0..=1 => stick(back.signum() * 60), 8 => grab(0), _ => stick(0) },
                // A dash (frames 0 to 6), the stick back from frame 7, the grab on 7 + k.
                7..=10 => { let k = at(7); if f < 7 { stick(forward) } else if f == 7 + k { grab(back) } else if f < 7 + k { stick(back) } else { stick(0) } }
                // A dash back from standing, the grab on its frame k (1 to 4).
                11..=14 => { let k = at(11) + 1; if f < k { stick(back) } else if f == k { grab(back) } else { stick(0) } }
                // A run back (frames 0 to 29), the stick forward from 30 (the run's turnaround), the grab on 30 + k.
                15..=18 => { let k = at(15); if f < 30 { stick(back) } else if f == 30 + k { grab(forward) } else if f < 30 + k { stick(forward) } else { stick(0) } }
                // A walk forward for 12 frames (107, then full from its 3rd), the grab on the 13th, the stick held or let go.
                19 => if f < 12 { walk(f, 107, 2, 12) } else if f == 12 { grab(forward) } else { stick(0) },
                _ => if f < 12 { walk(f, 107, 2, 12) } else if f == 12 { grab(0) } else { stick(0) },
            }
        }
        _ if KIT_GM_JC_ITEMS.contains(&scenario) => {
            let jump = |x: i32| inputs(JUMP, x);
            let up = cs(0, STICK);
            match (scenario, f) {
                (KIT_GM_JC_STAND, 0) | (KIT_GM_JC_STAND_A, 0) => jump(0),
                (KIT_GM_JC_STAND, 1) => up,
                (KIT_GM_JC_STAND_A, 1) => inputs_xy(smash, 0, STICK),
                (KIT_GM_JC_DASH_3 | KIT_GM_JC_DASH_3_BACK | KIT_GM_JC_DASH_3_UPBACK | KIT_GM_JC_DASH_3_LATE, 0..=2) => stick(forward),
                (KIT_GM_JC_DASH_3 | KIT_GM_JC_DASH_3_LATE, 3) => jump(forward),
                (KIT_GM_JC_DASH_3_BACK | KIT_GM_JC_DASH_3_UPBACK, 3) => jump(back),
                (KIT_GM_JC_DASH_3 | KIT_GM_JC_DASH_3_BACK, 4) => up,
                (KIT_GM_JC_DASH_3_UPBACK, 4) => cs(back, STICK),
                (KIT_GM_JC_DASH_3_LATE, 5) => up,
                (KIT_GM_JC_DBACK_1 | KIT_GM_JC_DBACK_1_FWD | KIT_GM_JC_DBACK_1_NEUTRAL, 0) => stick(back),
                (KIT_GM_JC_DBACK_1, 1) => jump(back),
                (KIT_GM_JC_DBACK_1_FWD, 1) => jump(forward),
                (KIT_GM_JC_DBACK_1_NEUTRAL, 1) => jump(0),
                (KIT_GM_JC_DBACK_1 | KIT_GM_JC_DBACK_1_FWD | KIT_GM_JC_DBACK_1_NEUTRAL, 2) => up,
                (KIT_GM_JC_RUN_BACK | KIT_GM_JC_RUN_BACK_FWD, 0..=29) => stick(back),
                (KIT_GM_JC_RUN_BACK, 30) => jump(back),
                (KIT_GM_JC_RUN_BACK_FWD, 30) => jump(forward),
                (KIT_GM_JC_RUN_BACK | KIT_GM_JC_RUN_BACK_FWD, 31) => up,
                // The C-stick up with the main stick held forward (the game's mapping sets the main stick to the C-stick's way; here
                // the main stick is left forward, the right stick up).
                (KIT_GM_JC_RUN_FLICK_FWD | KIT_GM_JC_RUN_HOLD_FWD | KIT_GM_JC_RUN_TURN_FWD, 0..=28) => stick(back),
                (KIT_GM_JC_RUN_FLICK_FWD, 29) => stick(forward),
                (KIT_GM_JC_RUN_FLICK_FWD, 30) => jump(forward),
                (KIT_GM_JC_RUN_FLICK_FWD, 31) => up,
                (KIT_GM_JC_RUN_HOLD_FWD, 29) => stick(back),
                (KIT_GM_JC_RUN_HOLD_FWD, 30) => jump(forward),
                (KIT_GM_JC_RUN_HOLD_FWD, 31) => { let mut i = cs(0, STICK); i.lstick_x = forward as i8; i.lstick_y = 0; i }
                (KIT_GM_JC_RUN_HOLD_FWD, 32..=34) => stick(forward),
                (KIT_GM_JC_RUN_TURN_FWD, 29..=30) => stick(forward),
                (KIT_GM_JC_RUN_TURN_FWD, 31) => jump(forward),
                (KIT_GM_JC_RUN_TURN_FWD, 32) => up,
                (KIT_GM_JC_DBACK_6_FWD | KIT_GM_JC_DBACK_6_BACK | KIT_GM_JC_DBACK_6_HOLD_FWD, 0..=5) => stick(back),
                (KIT_GM_JC_DBACK_6_FWD | KIT_GM_JC_DBACK_6_HOLD_FWD, 6) => jump(forward),
                (KIT_GM_JC_DBACK_6_BACK, 6) => jump(back),
                (KIT_GM_JC_DBACK_6_FWD | KIT_GM_JC_DBACK_6_BACK, 7) => up,
                (KIT_GM_JC_DBACK_6_HOLD_FWD, 7) => { let mut i = cs(0, STICK); i.lstick_x = forward as i8; i.lstick_y = 0; i }
                (KIT_GM_JC_DBACK_6_HOLD_FWD, 8..=10) => stick(forward),
                (KIT_GM_JC_WALK_BACK_FWD, 0..=1) => stick(-107 * fw),
                (KIT_GM_JC_WALK_BACK_FWD, 2..=11) => stick(back),
                (KIT_GM_JC_WALK_BACK_FWD, 12) => jump(forward),
                (KIT_GM_JC_WALK_BACK_FWD, 13) => up,
                _ => stick(0),
            }
        }
        KIT_GM_DASH_CS_UP_3 | KIT_GM_DASH_CS_DOWN_3 => match (scenario, f) {
            (_, 0..=2) => stick(forward),
            (KIT_GM_DASH_CS_UP_3, 3) => cs(0, STICK),
            (KIT_GM_DASH_CS_DOWN_3, 3) => cs(0, -STICK),
            _ => stick(0),
        },
        KIT_GM_DASH_TILTA_1 | KIT_GM_DASH_TILTA_2 | KIT_GM_DASH_TILTA_3 | KIT_GM_DASH_CT_UP_1 | KIT_GM_DASH_CT_UP_3
        | KIT_GM_DASH_A_UP_1 => {
            let at = match scenario {
                KIT_GM_DASH_TILTA_1 | KIT_GM_DASH_CT_UP_1 | KIT_GM_DASH_A_UP_1 => 1,
                KIT_GM_DASH_TILTA_2 => 2,
                _ => 3,
            };
            if f < at {
                stick(forward)
            } else if f == at {
                match scenario {
                    KIT_GM_DASH_CT_UP_1 | KIT_GM_DASH_CT_UP_3 => ct(0, STICK),
                    KIT_GM_DASH_A_UP_1 => inputs_xy(ATTACK, 0, 60),
                    _ => tilt(forward),
                }
            } else {
                stick(0)
            }
        }
        KIT_GM_DBACK_CS_FWD_1 => match f {
            0 => stick(back),
            1 => cs(forward, 0),
            _ => stick(0),
        },
        KIT_GM_WALK_CS_DOWN => {
            if f < WALK_ATTACK_AT {
                walk(f, 107, 2, WALK_ATTACK_AT)
            } else if f == WALK_ATTACK_AT {
                cs(0, -STICK)
            } else {
                stick(0)
            }
        }
        KIT_GM_DASH_C_UP_3 | KIT_GM_DASH_C_DOWN_3 => match (scenario, f) {
            (_, 0..=2) => stick(forward),
            (KIT_GM_DASH_C_UP_3, 3) => cstick(NEUTRAL, forward, 0, 0, STICK),
            (KIT_GM_DASH_C_DOWN_3, 3) => cstick(NEUTRAL, forward, 0, 0, -STICK),
            _ => stick(0),
        },
        KIT_GM_DBACK_FTILT_FWD_1 | KIT_GM_DBACK_FTILT_FWD_2 | KIT_GM_DBACK_FTILT_FWD_4 | KIT_GM_DBACK_FTILT_FWD_8
        | KIT_GM_DBACK_C_FWD_1 => {
            let at = match scenario {
                KIT_GM_DBACK_FTILT_FWD_1 | KIT_GM_DBACK_C_FWD_1 => 1,
                KIT_GM_DBACK_FTILT_FWD_2 => 2,
                KIT_GM_DBACK_FTILT_FWD_4 => 4,
                _ => 8,
            };
            if f < at {
                stick(back)
            } else if f == at {
                if scenario == KIT_GM_DBACK_C_FWD_1 { cstick(NEUTRAL, 0, 0, forward, 0) } else { tilt(forward) }
            } else {
                stick(0)
            }
        }
        _ => return None,
    };
    Some((input, None))
}

/// A scenario's input on a script frame, with the facing it started with. None when the run is over.
fn script(scenario: u32, f: u32, lr: i32) -> Option<(MappedInputs, Option<i32>)> {
    let forward = STICK * lr;
    let back = -forward;
    let jump_or_neutral = if f < jump_hold() { JUMP } else { NEUTRAL };
    let fair = unsafe { *FIGHTER_COMMAND_ATTACK_AIR_KIND_F };
    let bair = unsafe { *FIGHTER_COMMAND_ATTACK_AIR_KIND_B };
    let still = |kind: i32| Some(if f == ATTACK_FRAME { (inputs(ATTACK, 0), Some(kind)) } else { (inputs(jump_or_neutral, 0), Some(kind)) });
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
        _ if KIT_GM_ITEMS.contains(&scenario) => kit_ground_move(scenario, f, forward, back),
        _ if KIT_GM_DD_ITEMS.contains(&scenario) => kit_dash_dance(scenario, f, forward, back),
        _ if KIT_GM2_ITEMS.contains(&scenario) => kit_ground_move2(scenario, f, forward, back),
        _ if KIT_PLAT_ITEMS.contains(&scenario) => kit_platform(scenario, f, forward),
        _ if KIT_GROUND_ITEMS.contains(&scenario) && f >= KIT_GROUND_RUN_FRAMES => None,
        _ if KIT_SPECIAL_ITEMS.contains(&scenario) && f >= KIT_SPECIAL_RUN_FRAMES => None,
        _ if KIT_DINS_ITEMS.contains(&scenario) && f >= KIT_DINS_RUN_FRAMES => None,
        _ if dins_age_hold(scenario).is_some() && f >= KIT_DINS_AGE_RUN_FRAMES => None,
        _ if dins_age_hold(scenario).is_some() => {
            let held = dins_age_hold(scenario).unwrap_or(0);
            Some(if f == KIT_PRESS_AT {
                (inputs(SPECIAL, forward), None)
            } else if f > KIT_PRESS_AT && f <= KIT_PRESS_AT + held {
                (inputs(SPECIAL, 0), None)
            } else {
                (inputs(NEUTRAL, 0), None)
            })
        }
        _ if phantom_item(scenario).is_some() && f >= KIT_PHANTOM_RUN_FRAMES => None,
        _ if phantom_item(scenario).is_some() => {
            let (again, air) = phantom_item(scenario).unwrap_or((0, false));
            let at = if air { KIT_AIR_PRESS_AT } else { KIT_PRESS_AT };
            let base = if air { jump_or_neutral } else { NEUTRAL };
            let special = Buttons::from_bits_truncate(SPECIAL.bits() | base.bits());
            Some(if f == at {
                (inputs_xy(special, 0, -STICK), None)
            } else if again > 0 && f == at + again {
                (inputs(special, 0), None)
            } else {
                (inputs(base, 0), None)
            })
        }
        KIT_DF_G_TAP | KIT_DF_G_HOLD | KIT_DF_G_HOLD_20 | KIT_DF_G_UP | KIT_DF_G_DOWN | KIT_DF_A_HOLD | KIT_DF_A_HOLD_20 => {
            let air = scenario == KIT_DF_A_HOLD || scenario == KIT_DF_A_HOLD_20;
            let at = if air { KIT_AIR_PRESS_AT } else { KIT_PRESS_AT };
            let base = if air { jump_or_neutral } else { NEUTRAL };
            let held = match scenario {
                KIT_DF_G_TAP => 0,
                KIT_DF_G_HOLD_20 => 37,
                KIT_DF_A_HOLD_20 => 47,
                _ => KIT_DINS_HOLD,
            };
            let y = match scenario {
                KIT_DF_G_UP => STICK,
                KIT_DF_G_DOWN => -STICK,
                _ => 0,
            };
            let special = Buttons::from_bits_truncate(SPECIAL.bits() | base.bits());
            Some(if f == at {
                (inputs(special, forward), None)
            } else if f > at && f <= at + held {
                (inputs_xy(special, 0, y), None)
            } else {
                (inputs(base, 0), None)
            })
        }
        _ if sling_item(scenario).is_some() && f >= KIT_MOVE_RUN_FRAMES => None,
        _ if sling_item(scenario).is_some() => {
            let (t, hold) = sling_item(scenario).unwrap_or((0, true));
            let stick = if f < KIT_SLING_RUN {
                forward
            } else if hold || f < KIT_SLING_RUN + 2 {
                back
            } else {
                0
            };
            let jump = t > 0 && (KIT_SLING_RUN + t..KIT_SLING_RUN + t + jump_hold()).contains(&f);
            Some((inputs(if jump { JUMP } else { NEUTRAL }, stick), None))
        }
        _ if KIT_SPECIAL_MOVING_ITEMS.contains(&scenario) && f >= KIT_SPECIAL_RUN_FRAMES => None,
        _ if KIT_SPECIAL_MOVING_ITEMS.contains(&scenario) => {
            let walk = scenario >= KIT_SM_FW_WALK;
            let at = if walk { KIT_WALK_PRESS_AT } else { KIT_AIR_PRESS_AT };
            let base = if walk { NEUTRAL } else { jump_or_neutral };
            // The speed across before the press: walking forward, or drifting forward or back.
            let lead = if walk {
                KIT_WALK_STICK * lr
            } else if [KIT_SM_FW_DRIFT_B, KIT_SM_DINS_DRIFT_B].contains(&scenario) {
                back
            } else {
                forward
            };
            let before = if walk { f < at } else { (KIT_DRIFT_FROM..at).contains(&f) };
            let special = Buttons::from_bits_truncate(SPECIAL.bits() | base.bits());
            let dins = [KIT_SM_DINS_DRIFT_F, KIT_SM_DINS_DRIFT_B, KIT_SM_DINS_WALK].contains(&scenario);
            let held = if scenario == KIT_SM_DINS_WALK { 37 } else { 47 };
            Some(if before {
                (inputs(base, lead), None)
            } else if f == at {
                match scenario {
                    KIT_SM_FW_DRIFT_F | KIT_SM_FW_DRIFT_B | KIT_SM_FW_WALK => (inputs_xy(special, 0, STICK), None),
                    KIT_SM_PHANTOM_DRIFT_F | KIT_SM_PHANTOM_WALK => (inputs_xy(special, 0, -STICK), None),
                    KIT_SM_NAYRU_HOLD_F => (inputs(special, forward), None),
                    _ if dins => (inputs(special, forward), None),
                    _ => (inputs(special, 0), None),
                }
            } else if [KIT_SM_FW_DRIFT_F, KIT_SM_FW_DRIFT_B, KIT_SM_FW_WALK].contains(&scenario) && f <= at + KIT_FW_STICK_FRAMES {
                (inputs_xy(base, 0, STICK), None)
            } else if scenario == KIT_SM_NAYRU_HOLD_F && f <= at + 40 {
                (inputs(base, forward), None)
            } else if dins && f <= at + held {
                (inputs(special, 0), None)
            } else {
                (inputs(base, 0), None)
            })
        }
        KIT_FW_G_UP | KIT_FW_G_FWD_UP | KIT_FW_G_FWD | KIT_FW_G_BACK | KIT_FW_G_NEUTRAL | KIT_FW_G_FWD_HALF | KIT_FW_A_UP | KIT_FW_A_FWD
        | KIT_FW_A_DOWN_FWD | KIT_FW_A_DOWN => {
            let air = scenario >= KIT_FW_A_UP;
            let at = if air { KIT_AIR_PRESS_AT } else { KIT_PRESS_AT };
            let (sx, sy) = match scenario {
                KIT_FW_G_UP | KIT_FW_A_UP => (0, STICK),
                KIT_FW_G_FWD_UP => (DIAG * lr, DIAG),
                KIT_FW_G_FWD | KIT_FW_A_FWD => (forward, 0),
                KIT_FW_G_BACK => (back, 0),
                KIT_FW_G_FWD_HALF => (HALF * lr, 0),
                KIT_FW_A_DOWN_FWD => (DIAG * lr, -DIAG),
                KIT_FW_A_DOWN => (0, -STICK),
                _ => (0, 0),
            };
            let base = if air { jump_or_neutral } else { NEUTRAL };
            Some(if f == at {
                (inputs_xy(SPECIAL, 0, STICK), None)
            } else if f > at && f <= at + KIT_FW_STICK_FRAMES {
                (inputs_xy(base, sx, sy), None)
            } else {
                (inputs(base, 0), None)
            })
        }
        _ if turn_trial(scenario).is_some() && f >= KIT_SPECIAL_RUN_FRAMES => None,
        _ if turn_trial(scenario).is_some() => {
            let (_, start, bx, pre, after) = turn_trial(scenario).unwrap_or(("", 0, 0, 0, 0));
            let at = match start {
                0 => SP_TURN_AT,
                1 => KIT_PRESS_AT + SP_DASH_PRESS - 1,
                3 => KIT_PRESS_AT + 7,
                4 => KIT_PRESS_AT + 11,
                5 => KIT_PRESS_AT + 15,
                _ => KIT_PRESS_AT + SP_RUN_PRESS,
            };
            let bx = bx * -lr;
            Some(if start > 0 && f >= KIT_PRESS_AT && f + pre < at {
                (inputs_xy(NEUTRAL, forward, 0), None)
            } else if f < at && f + pre >= at {
                (inputs_xy(NEUTRAL, back, 0), None)
            } else if f == at {
                (inputs_xy(SPECIAL, bx, 0), None)
            } else if f > at && f <= at + SP_REV_FRAMES && after != 0 {
                (inputs_xy(NEUTRAL, if after > 0 { forward } else { back }, 0), None)
            } else {
                (inputs(NEUTRAL, 0), None)
            })
        }
        _ if air_special(scenario).is_some() && f >= KIT_SPECIAL_RUN_FRAMES => None,
        _ if air_special(scenario).is_some() => {
            let (_, kind, slot, press) = air_special(scenario).unwrap_or(("", 1, 0, KIT_AIR_PRESS_AT));
            let (sx, sy) = match slot { 1 => (forward, 0), 2 => (0, STICK), 3 => (0, -STICK), _ => (0, 0) };
            if kind == 4 {
                // Out of a run: the stick forward from KIT_PRESS_AT, the jump on the run's last frame (forward held), the up special
                // `press` frames after.
                let jump_at = KIT_PRESS_AT + SP_RUN_PRESS;
                return Some(if f >= KIT_PRESS_AT && f < jump_at {
                    (inputs_xy(NEUTRAL, forward, 0), None)
                } else if f == jump_at {
                    (inputs_xy(JUMP, forward, 0), None)
                } else if f == jump_at + press {
                    (inputs_xy(SPECIAL, sx, sy), None)
                } else {
                    (inputs(NEUTRAL, 0), None)
                });
            }
            let jump = if kind == 0 { f == 0 } else { f < jump_hold() };
            let base = if jump { JUMP } else { NEUTRAL };
            Some(if f == press && kind == 5 {
                let x = if slot == 0 { back.signum() * AIR_TURN_PRESS_X } else { back };
                (inputs_xy(SPECIAL, x, 0), None)
            } else if f == press {
                (inputs_xy(SPECIAL, sx, sy), None)
            } else if (kind == 2 || kind == 6) && f >= KIT_DRIFT_FROM && f < press {
                (inputs_xy(base, forward, 0), None)
            } else if (kind == 3 || kind == 6) && f > press && f <= press + SP_REV_FRAMES {
                (inputs_xy(base, back, 0), None)
            } else if kind == 5 && f > press && f <= press + SP_REV_FRAMES {
                (inputs_xy(base, forward, 0), None)
            } else {
                (inputs(base, 0), None)
            })
        }
        _ if KIT_REVERSE_SPECIAL_ITEMS.contains(&scenario) && f >= KIT_SPECIAL_RUN_FRAMES => None,
        _ if KIT_REVERSE_SPECIAL_ITEMS.contains(&scenario) => {
            let i = KIT_REVERSE_SPECIAL_ITEMS.iter().position(|&s| s == scenario).unwrap_or(0) as u32;
            let at = KIT_PRESS_AT + match i / 4 { 0 => 0, 1 => SP_DASH_PRESS - 1, _ => SP_RUN_PRESS };
            let (sx, sy) = match i % 4 {
                1 => (back, 0),
                2 => (back * DIAG / STICK, DIAG),
                // The back diagonal down read as the side special (trial sp3b): steeper.
                3 => (back * 45 / STICK, -STICK),
                _ => (0, 0),
            };
            Some(if i >= 4 && f >= KIT_PRESS_AT && f < at {
                (inputs_xy(NEUTRAL, forward, 0), None)
            } else if f == at {
                (inputs_xy(SPECIAL, sx, sy), None)
            } else if f > at && f <= at + SP_REV_FRAMES {
                (inputs_xy(NEUTRAL, back, 0), None)
            } else {
                (inputs(NEUTRAL, 0), None)
            })
        }
        _ if KIT_MOVING_SPECIAL_ITEMS.contains(&scenario) && f >= KIT_SPECIAL_RUN_FRAMES => None,
        _ if KIT_MOVING_SPECIAL_ITEMS.contains(&scenario) => {
            let run = scenario >= KIT_SP_R_N;
            let at = KIT_PRESS_AT + if run { SP_RUN_PRESS } else { SP_DASH_PRESS - 1 };
            let (sx, sy) = match scenario {
                KIT_SP_D_S | KIT_SP_R_S => (forward, 0),
                KIT_SP_D_HI | KIT_SP_R_HI => (0, STICK),
                KIT_SP_D_LW | KIT_SP_R_LW => (0, -STICK),
                _ => (0, 0),
            };
            Some(if f >= KIT_PRESS_AT && f < at {
                (inputs_xy(NEUTRAL, forward, 0), None)
            } else if f == at {
                (inputs_xy(SPECIAL, sx, sy), None)
            } else {
                (inputs(NEUTRAL, 0), None)
            })
        }
        _ if KIT_PLAIN_SPECIAL_ITEMS.contains(&scenario) && f >= KIT_SPECIAL_RUN_FRAMES => None,
        _ if KIT_PLAIN_SPECIAL_ITEMS.contains(&scenario) => {
            let air = scenario >= KIT_SP_A_N;
            let at = if air { KIT_AIR_PRESS_AT } else { KIT_PRESS_AT };
            let base = if air { jump_or_neutral } else { NEUTRAL };
            let (sx, sy) = match scenario {
                KIT_SP_G_S | KIT_SP_A_S => (forward, 0),
                KIT_SP_G_HI | KIT_SP_A_HI => (0, STICK),
                KIT_SP_G_LW | KIT_SP_A_LW => (0, -STICK),
                _ => (0, 0),
            };
            Some(if f == at { (inputs_xy(SPECIAL, sx, sy), None) } else { (inputs(base, 0), None) })
        }
        KIT_NAYRU_G | KIT_NAYRU_A | KIT_PHANTOM_A => {
            let air = scenario != KIT_NAYRU_G;
            let at = if air { KIT_AIR_PRESS_AT } else { KIT_PRESS_AT };
            let base = if air { jump_or_neutral } else { NEUTRAL };
            let y = if scenario == KIT_PHANTOM_A { -STICK } else { 0 };
            Some(if f == at { (inputs_xy(SPECIAL, 0, y), None) } else { (inputs(base, 0), None) })
        }
        _ if KIT_MOVE_ITEMS.contains(&scenario) && f >= if [KIT_DOUBLE_F, KIT_DOUBLE_B, KIT_DOUBLE_N].contains(&scenario) || KIT_DJ_ITEMS.contains(&scenario) { KIT_DOUBLE_RUN_FRAMES } else { KIT_MOVE_RUN_FRAMES } => None,
        KIT_DOUBLE_N => {
            let stick = if (KIT_DRIFT_FROM..KIT_DOUBLE_AT - 2).contains(&f) { forward } else { 0 };
            Some((inputs(if f < jump_hold() || f == KIT_DOUBLE_AT { JUMP } else { NEUTRAL }, stick), None))
        }
        KIT_FF_EARLY | KIT_FF_TOP | KIT_FF_MID | KIT_FF_LATE | KIT_FF_HELD | KIT_FF_DRIFT => {
            let at = kit_ff_at(scenario);
            let down = if scenario == KIT_FF_HELD { f >= at } else { f == at };
            let x = if scenario == KIT_FF_DRIFT && f >= KIT_DRIFT_FROM { forward } else { 0 };
            Some((inputs_xy(jump_or_neutral, x, if down { -STICK } else { 0 }), None))
        }
        KIT_DRIFT_F | KIT_DRIFT_B => {
            let way = if scenario == KIT_DRIFT_F { forward } else { back };
            let stick = if (KIT_DRIFT_FROM..KIT_DRIFT_FROM + KIT_DRIFT_FRAMES).contains(&f) { way } else { 0 };
            Some((inputs(jump_or_neutral, stick), None))
        }
        KIT_RUN_JUMP_F | KIT_RUN_JUMP_B => {
            let way = if scenario == KIT_RUN_JUMP_F { forward } else { back };
            Some(if f < KIT_RUN_FRAMES {
                (inputs(NEUTRAL, way), None)
            } else {
                (inputs(if f < KIT_RUN_FRAMES + jump_hold() { JUMP } else { NEUTRAL }, 0), None)
            })
        }
        KIT_DOUBLE_F | KIT_DOUBLE_B => {
            let way = if scenario == KIT_DOUBLE_F { forward } else { back };
            let stick = if (KIT_DOUBLE_AT - 1..KIT_DOUBLE_AT + 4).contains(&f) { way } else { 0 };
            Some((inputs(if f < jump_hold() || f == KIT_DOUBLE_AT { JUMP } else { NEUTRAL }, stick), None))
        }
        KIT_DJ_AIR_4 | KIT_DJ_AIR_10 | KIT_DJ_AIR_18 | KIT_DJ_BACK_AIR_10 => {
            let after = match scenario {
                KIT_DJ_AIR_4 => 4,
                KIT_DJ_AIR_18 => 18,
                _ => 10,
            };
            let stick = if scenario == KIT_DJ_BACK_AIR_10 && (KIT_DOUBLE_AT - 1..KIT_DOUBLE_AT + 4).contains(&f) { back } else { 0 };
            let nair = unsafe { *FIGHTER_COMMAND_ATTACK_AIR_KIND_N };
            let jump = if f < jump_hold() || f == KIT_DOUBLE_AT { JUMP } else { NEUTRAL };
            let buttons = if f == KIT_DOUBLE_AT + after { Buttons::from_bits_truncate(ATTACK.bits() | jump.bits()) } else { jump };
            Some((inputs(buttons, stick), Some(nair)))
        }
        KIT_EARLY_3 | KIT_EARLY_4 | KIT_EARLY_5 => {
            let at = 3 + scenario - KIT_EARLY_3;
            let nair = unsafe { *FIGHTER_COMMAND_ATTACK_AIR_KIND_N };
            Some((inputs(if f == at { Buttons::from_bits_truncate(ATTACK.bits() | jump_or_neutral.bits()) } else { jump_or_neutral }, 0), Some(nair)))
        }
        KIT_JAB => Some((inputs(if f == KIT_PRESS_AT { ATTACK } else { NEUTRAL }, 0), None)),
        KIT_FTILT => Some((if f == KIT_PRESS_AT { inputs(ATTACK, TILT_STICK * lr) } else { inputs(NEUTRAL, 0) }, None)),
        KIT_UTILT => Some((if f == KIT_PRESS_AT { inputs_xy(ATTACK, 0, KIT_TILT_Y) } else { inputs(NEUTRAL, 0) }, None)),
        // Crouch first, then A with the stick still down.
        KIT_DTILT => Some((inputs_xy(if f == KIT_PRESS_AT { ATTACK } else { NEUTRAL }, 0, if f <= KIT_PRESS_AT { -KIT_TILT_Y } else { 0 }), None)),
        // The Smash Attack button with the stick: what a controller mapped to it sends.
        KIT_FSMASH | KIT_USMASH | KIT_DSMASH => {
            let smash = Buttons::from_bits_truncate(ATTACK.bits() | Buttons::SMASH.bits());
            let (x, y) = match scenario {
                KIT_FSMASH => (forward, 0),
                KIT_USMASH => (0, STICK),
                _ => (0, -STICK),
            };
            Some((if f == KIT_PRESS_AT { inputs_xy(smash, x, y) } else { inputs(NEUTRAL, 0) }, None))
        }
        KIT_DASH_ATTACK | KIT_DASH_ATTACK_BACK => {
            let way = if scenario == KIT_DASH_ATTACK { forward } else { back };
            Some(match f {
                f if f < KIT_DASH_FRAMES => (inputs(NEUTRAL, way), None),
                KIT_DASH_FRAMES => (inputs(ATTACK, way), None),
                _ => (inputs(NEUTRAL, 0), None),
            })
        }
        KIT_GRAB => {
            // Shield and A on one frame: the grab button alone gave a jab from the partner channel (Switch 1, 2026-11-12).
            let grab = Buttons::from_bits_truncate(SHIELD.bits() | ATTACK.bits());
            Some((inputs(if f == KIT_PRESS_AT { grab } else { NEUTRAL }, 0), None))
        }
        // Long enough for the double jump to land.
        KIT_DOUBLE => {
            if f >= KIT_DOUBLE_RUN_FRAMES {
                return None;
            }
            Some((inputs(if f < jump_hold() || f == KIT_DOUBLE_AT { JUMP } else { NEUTRAL }, 0), None))
        }
        _ if f >= AIR_RUN_FRAMES => None,
        KIT_FULL_HOP => Some((inputs(jump_or_neutral, 0), None)),
        // Jump for one frame: a short hop.
        KIT_SHORT_HOP => Some((inputs(if f == 0 { JUMP } else { NEUTRAL }, 0), None)),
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
        // The other aerials the same way, each chosen by air_kind.
        NAIR_STILL => still(unsafe { *FIGHTER_COMMAND_ATTACK_AIR_KIND_N }),
        UAIR_STILL => still(unsafe { *FIGHTER_COMMAND_ATTACK_AIR_KIND_HI }),
        DAIR_STILL => still(unsafe { *FIGHTER_COMMAND_ATTACK_AIR_KIND_LW }),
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
    if SWEEP_TABLE.load(Relaxed) == 2 {
        // For Zelda's specials, from conf-return's slots: 1, Zelda 78 ahead (the Phantom's reach at low percents); 3, 150 ahead
        // (out of the aerials' reach: the flight is long enough for Din's Fire's 44 frames).
        return Some(match step {
            0 => (Stim::MOVE_START, Delay::D15, Pos::SAVED, Slot::S1, 30),
            1 => (Stim::MOVE_START, Delay::D15, Pos::SAVED, Slot::S3, 30),
            _ => return None,
        });
    }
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
    // Positioning is two rows since TAIGA-1-US-50: Throw Side is Line Up's Throw Toward You, Free Random is Start Position's Random.
    menu.partner_line_up =
        if positioning == PartnerPositioning::THROW_SIDE { PartnerLineUp::TOWARD_YOU } else { PartnerLineUp::AS_SAVED };
    menu.partner_start_position =
        if positioning == PartnerPositioning::FREE_RANDOM { PartnerStartPosition::RANDOM } else { PartnerStartPosition::AS_SAVED };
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
    let hold = |from: u32| if t >= from && t < from + jump_hold() { JUMP } else { NEUTRAL };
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

// Specials from the air: in the air at the hit after a full hop, a short hop and a double jump on slot 1, then a full hop and a short
// hop on slot 3 (the specials confs: conf-return-fw has Zelda 38 ahead in slot 1 and 78 ahead in slot 3). 100 cycles.
const AIR_PICK: &[u32] = &[5, 6, 7, 29, 30];
// Specials with speed across: walking toward you, and a full hop drifting toward you and away, on slot 1, then the same on slot 3.
// 120 cycles.
const MOVING_PICK: &[u32] = &[1, 8, 9, 31, 32, 33];

/// A rep list (milestone 2, 2026-11-17): with `REP_LIST_FILE` on the SD, the starts sweep runs one rep a cycle from it instead of
/// STARTS_PICK, each rep with its own start, Return move, target percent, P1 launch and target DI, so a pair can cover every
/// aerial at several distances and percents (SSBU Reversing Agent docs/PARTNER_CAST.md, "Rep lists"). One rep a line, `#` for
/// comments, keys in any order, any left out taking the default:
///   start=<start_case id, default 0> phase=<0..9, default 0> move=auto|nair|fair|bair|uair|dair pct=<target percent, default the
///   save state's> p1=tilt|smash di=none|all|inout
/// The list is read when the starts sweep starts. Each rep is tagged 1000 + its line's index in the list.
const REP_LIST_FILE: &str = "sd:/ultimate/TrainingModpack/partner/reps.txt";

#[derive(Clone, Copy)]
struct ListRep {
    start: u32,
    phase: u32,
    moves: PartnerMove,
    percent: Option<f32>,
    smash: bool,
    /// P1's up tilt instead of the forward tilt (`p1=utilt`, 2026-11-21: "try it with it being passed from Falcon Ftilt and from
    /// Falcon Utilt").
    up: bool,
    /// The partner's reaction (frames after your move starts), `react=0` or `react=15` (default 15; 2026-11-21: "test it against a
    /// frame 0 reaction time").
    react: Delay,
    di: Direction,
    di_name: &'static str,
    /// A grab rep (TAIGA-1-US-9): `returns::TEST_GRAB` (0 the menu's facing; `dash_grab` 2, `pivot_grab` 3, `grab_any` 4: facing
    /// either way, as before), and the facing `grab_toward` or `grab_away` sets.
    grab_test: u8,
    grab_facing: Option<PartnerGrabFacing>,
    /// `move=fair_sweet`, `bair_sweet` or `dair_meteor`: the plain aerial with `returns::TEST_PICK` (the menu entries those were
    /// until TAIGA-1-US-45).
    pick: u8,
    /// `air=1` (TAIGA-1-US-31): the special asked goes to its air version at once (`returns::TEST_AIR`).
    air: bool,
    /// `jc=1` (TAIGA-1-US-31): the up special only jump-canceled out of a run (`plan::ONLY_JC`).
    jc: bool,
}

static REP_LIST: Mutex<Vec<ListRep>> = Mutex::new(Vec::new());
static LIST_ON: AtomicBool = AtomicBool::new(false);
/// This cycle's P1 launch: a forward smash (full stick with A on one frame) instead of the forward tilt.
static P1_SMASH: AtomicBool = AtomicBool::new(false);
/// This cycle's P1 launch: the up tilt (`ListRep::up`).
static P1_UP: AtomicBool = AtomicBool::new(false);

fn parse_rep(line: &str) -> Option<ListRep> {
    let line = line.split('#').next().unwrap_or("").trim();
    if line.is_empty() {
        return None;
    }
    let mut rep =
        ListRep { start: 0, phase: 0, moves: PartnerMove::AUTO, percent: None, smash: false, up: false, react: Delay::D15, di: Direction::empty(), di_name: "none",
                  grab_test: 0, grab_facing: None, pick: 0, air: false, jc: false };
    for kv in line.split_whitespace() {
        let (k, v) = kv.split_once('=')?;
        match k {
            "start" => rep.start = v.parse().ok()?,
            "phase" => rep.phase = v.parse().ok()?,
            "move" => {
                rep.moves = match v {
                    "auto" => PartnerMove::AUTO,
                    "nair" => PartnerMove::NEUTRAL_AIR,
                    "fair" => PartnerMove::FORWARD_AIR,
                    "bair" => PartnerMove::BACK_AIR,
                    "uair" => PartnerMove::UP_AIR,
                    "dair" => PartnerMove::DOWN_AIR,
                    "dair_meteor" => {
                        rep.pick = super::returns::PICK_METEOR;
                        PartnerMove::DOWN_AIR
                    }
                    "fair_sweet" => {
                        rep.pick = super::returns::PICK_SWEET;
                        PartnerMove::FORWARD_AIR
                    }
                    "bair_sweet" => {
                        rep.pick = super::returns::PICK_SWEET;
                        PartnerMove::BACK_AIR
                    }
                    // Milestone 3's ground attacks.
                    "jab" => PartnerMove::JAB,
                    "dash_attack" => PartnerMove::DASH_ATTACK,
                    "ftilt" => PartnerMove::FORWARD_TILT,
                    "utilt" => PartnerMove::UP_TILT,
                    "dtilt" => PartnerMove::DOWN_TILT,
                    "fsmash" => PartnerMove::FORWARD_SMASH,
                    "usmash" => PartnerMove::UP_SMASH,
                    "dsmash" => PartnerMove::DOWN_SMASH,
                    "ftilt_hi" => PartnerMove::FTILT_UP,
                    "ftilt_lw" => PartnerMove::FTILT_DOWN,
                    "fsmash_hi" => PartnerMove::FSMASH_UP,
                    "fsmash_lw" => PartnerMove::FSMASH_DOWN,
                    // Grab by facing (TAIGA-1-US-9): the menu's, or as named; one grab facing either way for the old words.
                    "grab" => PartnerMove::GRAB,
                    "grab_toward" | "grab_away" => {
                        rep.grab_facing = Some(if v == "grab_away" { PartnerGrabFacing::AWAY } else { PartnerGrabFacing::TOWARD });
                        PartnerMove::GRAB
                    }
                    "stand_grab" | "dash_grab" | "pivot_grab" | "grab_any" => {
                        rep.grab_test = match v { "stand_grab" => 1, "dash_grab" => 2, "pivot_grab" => 3, _ => 4 };
                        PartnerMove::GRAB
                    }
                    // Plain hitbox specials from the ground (TAIGA-1-US-6).
                    "special_n" => PartnerMove::NEUTRAL_SPECIAL,
                    "special_s" => PartnerMove::SIDE_SPECIAL,
                    "special_hi" => PartnerMove::UP_SPECIAL,
                    "special_lw" => PartnerMove::DOWN_SPECIAL,
                    _ => return None,
                }
            }
            "pct" => rep.percent = Some(v.parse().ok()?),
            "react" => {
                rep.react = match v {
                    "0" => Delay::D0,
                    "5" => Delay::D5,
                    "10" => Delay::D10,
                    "15" => Delay::D15,
                    _ => return None,
                }
            }
            "air" => rep.air = v == "1",
            "jc" => rep.jc = v == "1",
            "p1" => {
                rep.smash = v == "smash";
                rep.up = v == "utilt";
            }
            "di" => {
                rep.di_name = match v {
                    "none" => "none",
                    "inout" => "inout",
                    "all" => "all",
                    _ => return None,
                };
                rep.di = match v {
                    "none" => Direction::empty(),
                    "inout" => Direction::IN.union(Direction::OUT),
                    "all" => [
                        Direction::UP_OUT,
                        Direction::UP,
                        Direction::UP_IN,
                        Direction::IN,
                        Direction::DOWN_IN,
                        Direction::DOWN,
                        Direction::DOWN_OUT,
                        Direction::NEUTRAL,
                    ]
                    .iter()
                    .fold(Direction::OUT, |all, d| all.union(*d)),
                    _ => return None,
                }
            }
            _ => return None,
        }
    }
    Some(rep)
}

/// Reads REP_LIST_FILE into REP_LIST: how many reps (0 with no file). A line that doesn't read is skipped and logged.
fn load_rep_list() -> usize {
    let Ok(text) = std::fs::read_to_string(REP_LIST_FILE) else {
        lock_write_list(Vec::new());
        return 0;
    };
    let mut list = Vec::new();
    for (n, line) in text.lines().enumerate() {
        match parse_rep(line) {
            Some(rep) => list.push(rep),
            None if !line.split('#').next().unwrap_or("").trim().is_empty() => {
                keep_line(format!("X rep_list line {} unread: {}", n + 1, line.trim()));
            }
            None => {}
        }
    }
    let count = list.len();
    lock_write_list(list);
    count
}

/// CYCLE_FILE's skip=, end=, pin= and trace= (0 for one left out, or with no file).
fn read_cycle_file() -> (u32, u32, bool, bool) {
    let Ok(text) = std::fs::read_to_string(CYCLE_FILE) else {
        return (0, 0, false, false);
    };
    let (mut skip, mut end, mut pin, mut trace) = (0, 0, false, false);
    for kv in text.split('#').next().unwrap_or("").split_whitespace() {
        match kv.split_once('=') {
            Some(("skip", v)) if v.parse::<u32>().is_ok() => skip = v.parse().unwrap_or(0),
            Some(("end", v)) if v.parse::<u32>().is_ok() => end = v.parse().unwrap_or(0),
            Some(("pin", v)) if v.parse::<u32>().is_ok() => pin = v != "0",
            Some(("trace", v)) if v.parse::<u32>().is_ok() => trace = v != "0",
            _ => keep_line(format!("X cycle file: {} unread", kv)),
        }
    }
    (skip, end, pin, trace)
}

/// The list is done: a line in LIST_DONE_FILE, once this log and the reps' are on the SD.
fn mark_list_done() {
    rep::write_now();
    flush();
    if let Ok(mut f) = std::fs::OpenOptions::new().create(true).append(true).open(LIST_DONE_FILE) {
        let _ = f.write_all(format!("done f={}\n", FRAME.load(Relaxed)).as_bytes());
    }
}

/// Whether every fighter in the match has the flag (from its hook).
fn every_entry(flags: &[AtomicBool; 4]) -> bool {
    (0..4).all(|e| !save_states::entry_is_active(e) || flags[e as usize].load(Relaxed))
}

fn lock_write_list(list: Vec<ListRep>) {
    if let Ok(mut l) = REP_LIST.lock() {
        *l = list;
    }
}

fn list_rep(cycle: u32) -> Option<ListRep> {
    REP_LIST.lock().ok()?.get(cycle as usize).copied()
}

fn start_id(step: u32) -> Option<u32> {
    if AIR_STARTS.load(Relaxed) {
        return AIR_PICK.get(step as usize).copied();
    }
    if MOVING_STARTS.load(Relaxed) {
        return MOVING_PICK.get(step as usize).copied();
    }
    if STARTS_PICK.is_empty() {
        Some(step + STARTS_FROM)
    } else {
        STARTS_PICK.get(step as usize).copied()
    }
}

/// A step of the starts sweep at cycle `phase` of it: what the partner does, the slot, and how many cycles the step is.
/// Slot 1 has Zelda facing you; slot 2 facing away, for her to turn around.
fn start_case(step: u32, phase: u32) -> Option<(PreRoll, SaveStateSlot, u32)> {
    start_case_id(start_id(step)?, phase)
}

/// `start_case` by the start's own number (a rep list names it directly).
fn start_case_id(id: u32, phase: u32) -> Option<(PreRoll, SaveStateSlot, u32)> {
    use SaveStateSlot as Slot;
    let toward = -STICK; // the slots have you to her left
    let p = phase % 10;
    Some(match id {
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
        // Specials from the air (AIR_PICK): 5 and 6 on slot 3.
        29 => (PreRoll::Jump { at: LAUNCH_AT - 55 + p * 5, short: false, drift: 0, double_after: None }, Slot::S3, 20),
        30 => (PreRoll::Jump { at: LAUNCH_AT - 40 + p * 3, short: true, drift: 0, double_after: None }, Slot::S3, 20),
        // Specials with speed across (MOVING_PICK): 1, 8 and 9 on slot 3.
        31 => (PreRoll::Walk { stick: -70, from: LAUNCH_AT - 15 - p * 3 }, Slot::S3, 20),
        32 => (PreRoll::Jump { at: LAUNCH_AT - 50 + p * 4, short: false, drift: toward, double_after: None }, Slot::S3, 20),
        33 => (PreRoll::Jump { at: LAUNCH_AT - 50 + p * 4, short: false, drift: STICK, double_after: None }, Slot::S3, 20),
        // Near you, for a launch that goes up (P1's up tilt; 2026-11-21): the hit-choice test's own save states have her 28 units
        // past the target on slot 4 facing you, walking toward you for 4 to 22 frames (a walk to the launch, as 0, took her into
        // P1's up tilt: team attack, 11.55%), and 20 past it on slot 5 facing away (as 10). Not other suites' slot 5.
        34 => (PreRoll::WalkFor { stick: toward, from: PRE_ROLL_FROM, frames: 4 + p * 2 }, Slot::S4, 20),
        35 => (PreRoll::Idle, Slot::S5, 10),
        _ => return None,
    })
}

fn current_start() -> Option<(PreRoll, SaveStateSlot, u32)> {
    if LIST_ON.load(Relaxed) {
        let rep = list_rep(WATCH_CYCLES.load(Relaxed))?;
        return start_case_id(rep.start, rep.phase);
    }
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
            let mut buttons = if t >= at && since < (if short { 1 } else { jump_hold() }) { JUMP } else { NEUTRAL };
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
            } else if since < (if short { 1 } else { jump_hold() }) {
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
    // Whole Drill: the rep's plan is the partner's input from then on (the pre-roll runs to LAUNCH_AT + 45, past the jump).
    if returns::is_taken() || returns::is_held() || (sweep_takeover() == PartnerTakeover::WHOLE_DRILL && returns::is_planned()) {
        return;
    }
    let t = WATCH_FRAME.load(Relaxed);
    let Some((case, ..)) = current_start() else {
        STARTS_SWEEPING.store(false, Relaxed);
        partner::set_owner(None);
        return;
    };
    if !(PRE_ROLL_FROM..PRE_ROLL_TO).contains(&t) {
        // Whole Drill (`sweep_takeover`): the rep owns the partner from its start, and isn't `taken`; letting go here dropped
        // every input it planned (PC lane wdA, 2026-11-25: 16 of 24 reps "interrupted" on the jump's squat).
        if sweep_takeover() == PartnerTakeover::WHOLE_DRILL && t >= PRE_ROLL_TO {
            return;
        }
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
    if STARTS_SWEEPING.load(Relaxed) && LIST_ON.load(Relaxed) {
        // A rep list: one step a cycle, so the step is the list's index.
        let rep = list_rep(step)?;
        return start_case_id(rep.start, rep.phase).map(|(_, slot, _)| (Stim::MOVE_START, rep.react, slot, 1));
    }
    if STARTS_SWEEPING.load(Relaxed) {
        return start_case(step, 0).map(|(_, slot, cycles)| (Stim::MOVE_START, Delay::D15, slot, cycles));
    }
    if WATCH_TABLE.load(Relaxed) == 1 {
        // Zelda's specials at the hit: the specials confs' slots 1 and 3, as the specials sweep (her AI on Stop, so she stands
        // where the slot puts her and the takeover finds her still).
        return Some(match step {
            0 => (Stim::MOVE_START, Delay::D15, Slot::S1, 30),
            1 => (Stim::MOVE_START, Delay::D15, Slot::S3, 30),
            _ => return None,
        });
    }
    Some(match step {
        0 => (Stim::MOVE_START, Delay::D15, Slot::S1, 100),
        1 => (Stim::CONTACT, Delay::D0, Slot::S1, 20),
        2 => (Stim::all(), Delay::all(), Slot::S1, 30),
        3 => (Stim::MOVE_START, Delay::D15, Slot::S4, 20), // your pass misses
        _ => return None,
    })
}

/// A rep list's rep `index`, before its cycle's load: the target's percent on the load, P1's launch, and the target's DI (every
/// CPU profile's, so whichever the target uses). Past the list's end, the save state's percent and the forward tilt again.
fn apply_list_rep(index: u32) {
    let rep = list_rep(index);
    save_states::TEST_TARGET_PERCENT.store(rep.and_then(|r| r.percent).map_or(u32::MAX, f32::to_bits), Relaxed);
    P1_SMASH.store(rep.map_or(false, |r| r.smash), Relaxed);
    P1_UP.store(rep.map_or(false, |r| r.up), Relaxed);
    super::returns::TEST_GRAB.store(rep.map_or(0, |r| r.grab_test), Relaxed);
    super::returns::TEST_PICK.store(rep.map_or(0, |r| r.pick), Relaxed);
    super::returns::TEST_AIR.store(rep.map_or(false, |r| r.air), Relaxed);
    training_mod_partner::plan::ONLY_JC.store(rep.map_or(false, |r| r.jc), Relaxed);
    if let Some(rep) = rep {
        let mut profiles = lock_write(&training_mod_consts::PROFILES);
        for p in profiles.iter_mut() {
            p.di_state = rep.di;
        }
        keep_line(format!(
            "Y f={} list_rep={} start={} phase={} move={} pct={} p1={} di={}",
            FRAME.load(Relaxed),
            index,
            rep.start,
            rep.phase,
            rep.moves,
            rep.percent.map_or(-1.0, |p| p),
            if rep.smash { "smash" } else if rep.up { "utilt" } else { "tilt" },
            rep.di_name
        ));
    }
}

/// The takeover a sweep runs in: At The Hit, or Whole Drill with `partner/whole_drill` on the SD (2026-11-25, the user: drops
/// worked At The Hit but not in Whole Drill, which no lane had run).
fn sweep_takeover() -> PartnerTakeover {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    if *ON.get_or_init(|| std::path::Path::new("sd:/ultimate/TrainingModpack/partner/whole_drill").exists()) {
        PartnerTakeover::WHOLE_DRILL
    } else {
        PartnerTakeover::AT_THE_HIT
    }
}

/// Once a frame during the At The Hit sweep: loads the save state at the start of each cycle, and sets the rows for its step.
fn watch_sweep() {
    if read_with(&MENU, |m| m.partner_takeover) != sweep_takeover() {
        return;
    }
    let t = WATCH_FRAME.fetch_add(1, Relaxed);
    if t == 0 {
        // A rep list runs once (partner test batches, the recomp lane's one boot, many pairs, 2026-11-18): after its last
        // cycle the drill stops instead of starting the list again. Training's menu doesn't stop this timer, so a match quit
        // after the list could otherwise land in the next cycle's save state load, which carries a dead target into the
        // next match. (Not STARTS_SWEEPING: pre_roll clears it as soon as the list has no next rep, and the default table
        // then started again at step 0.)
        if LIST_ON.load(Relaxed) {
            let listed = REP_LIST.lock().map_or(0, |l| l.len()) as u32;
            if listed > 0 && WATCH_CYCLES.load(Relaxed) >= listed {
                WATCH_SWEEPING.store(false, Relaxed);
                QUIET.store(true, Relaxed);
                rep::set_logging(false);
                keep_line(format!("K f={} rep_list done", FRAME.load(Relaxed)));
                mark_list_done();
                return;
            }
        }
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
            rep::set_tag(if STARTS_SWEEPING.load(Relaxed) && LIST_ON.load(Relaxed) {
                1000 + step
            } else if STARTS_SWEEPING.load(Relaxed) {
                start_id(step).map_or(51, |id| id + 51)
            } else if WATCH_TABLE.load(Relaxed) == 1 {
                step + 71
            } else {
                step + 41
            });
            {
                let mut menu = lock_write(&MENU);
                menu.partner_stimulus = stimulus;
                menu.partner_reaction = reaction;
                menu.save_state_slot = slot;
                if STARTS_SWEEPING.load(Relaxed) && LIST_ON.load(Relaxed) {
                    menu.partner_hit_1_attack = list_rep(step).map_or(PartnerMove::AUTO, |r| r.moves);
                    if let Some(f) = list_rep(step).and_then(|r| r.grab_facing) {
                        menu.partner_grab_facing = f;
                    }
                }
            }
            if STARTS_SWEEPING.load(Relaxed) && LIST_ON.load(Relaxed) {
                apply_list_rep(step);
            }
        }
        save_states::request_load();
        CYCLE_LOAD_SEEN.store(false, Relaxed);
        CYCLE_ANCHORED.store(false, Relaxed);
        CYCLE_HELD.store(0, Relaxed);
        CYCLE_FINISHED_AT.store(u32::MAX, Relaxed);
    }
    if STARTS_SWEEPING.load(Relaxed) && LIST_ON.load(Relaxed) && list_cycle_shortcuts(t) {
        return;
    }
    let cycle = if STARTS_SWEEPING.load(Relaxed) && LIST_ON.load(Relaxed) { list_cycle_frames() } else { WATCH_CYCLE_FRAMES };
    if t + 1 >= cycle {
        WATCH_FRAME.store(0, Relaxed);
        WATCH_CYCLES.fetch_add(1, Relaxed);
    }
}

/// A rep list's cycle at frame `t` (before this frame's step), with CYCLE_FILE's shortcuts: the frames between the load's end
/// and the pre-roll skipped (skip=), and the cycle ended once its rep's outcome is in and every fighter is calm (end=).
/// Whether it ended the cycle.
fn list_cycle_shortcuts(t: u32) -> bool {
    let frame = FRAME.load(Relaxed);
    let cycle = WATCH_CYCLES.load(Relaxed);
    let skip = CYCLE_SKIP.load(Relaxed);
    if skip > 0 && !CYCLE_ANCHORED.load(Relaxed) {
        let to = PRE_ROLL_FROM.saturating_sub(skip);
        let loading = unsafe { save_states::is_loading() };
        if loading {
            CYCLE_LOAD_SEEN.store(true, Relaxed);
        }
        let ready = CYCLE_LOAD_SEEN.load(Relaxed) && !loading && every_entry(&STILL);
        let held = CYCLE_HELD.load(Relaxed);
        if ready || held >= CYCLE_HOLD_MAX {
            CYCLE_ANCHORED.store(true, Relaxed);
            let next = (t + 1).max(to);
            keep_line(format!(
                "CY f={} cycle={} load_end t={} held={} next={}{}",
                frame,
                cycle,
                t,
                held,
                next,
                if ready { "" } else { " gave_up" }
            ));
            WATCH_FRAME.store(next, Relaxed);
        } else if t + 1 > to {
            // Still loading at the pre-roll's set-up: the clock waits.
            WATCH_FRAME.store(to, Relaxed);
            CYCLE_HELD.fetch_add(1, Relaxed);
        }
    }
    let end = CYCLE_END.load(Relaxed);
    if end == 0 {
        return false;
    }
    if t == WATCH_TILT_AT {
        CYCLE_FINISH_BASE.store(feeder::reps_finished(), Relaxed);
        return false;
    }
    if t < WATCH_TILT_AT {
        return false;
    }
    if CYCLE_FINISHED_AT.load(Relaxed) == u32::MAX && feeder::reps_finished() != CYCLE_FINISH_BASE.load(Relaxed) {
        CYCLE_FINISHED_AT.store(t, Relaxed);
    }
    let at = CYCLE_FINISHED_AT.load(Relaxed);
    if at == u32::MAX || t < at + end || t + 1 >= list_cycle_frames() || !every_entry(&CALM) {
        return false;
    }
    keep_line(format!("CY f={} cycle={} end t={} outcome_t={}", frame, cycle, t, at));
    WATCH_FRAME.store(0, Relaxed);
    WATCH_CYCLES.fetch_add(1, Relaxed);
    true
}

/// Sets the Partner rows for this point in the sweep, and turns the Partner row off at the end.
fn sweep() {
    let step = (feeder::reps_finished() - SWEEP_BASE.load(Relaxed)) / SWEEP_REPS;
    if SWEEP_STEP.swap(step, Relaxed) == step {
        return;
    }
    let mut menu = lock_write(&MENU);
    if step >= SWEEP_STEPS {
        menu.partner_slot = PartnerFighter::OFF;
        SWEEPING.store(false, Relaxed);
        return;
    }
    menu.partner_slot = PartnerFighter::P3;
    // The throw sweep feeds (Grab on Reset before TAIGA-1-US-50, on by default, with Return off by default).
    menu.partner_drill = PartnerDrill::FEED_ONLY;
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
    if BATTLE_THREAD.load(Relaxed) == 0 {
        BATTLE_THREAD.store(unsafe { skyline::nn::os::GetCurrentThread() } as usize, Relaxed);
    }
    if read_with(&MENU, |m| m.partner_slot) != PartnerFighter::OFF && !rep::logging() && !QUIET.load(Relaxed) {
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
    // With a rep list on the SD, start on the starts sweep: Right alone runs it (no Down presses, which P1 also taunts with).
    static LIST_CHECKED: AtomicBool = AtomicBool::new(false);
    if !LIST_CHECKED.swap(true, Relaxed) && std::path::Path::new(REP_LIST_FILE).exists() {
        SCENARIO.store(STARTS_SWEEP, Relaxed);
        keep_line(format!("N f={} scenario={} (rep list on the SD)", frame, STARTS_SWEEP));
    }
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
    } else if p1.just_down.dpad_right()
        && [WATCH_SWEEP, STARTS_SWEEP, SPECIAL_WATCH_SWEEP, AIR_SPECIAL_SWEEP, MOVING_SPECIAL_SWEEP].contains(&SCENARIO.load(Relaxed))
    {
        STARTS_SWEEPING.store([STARTS_SWEEP, AIR_SPECIAL_SWEEP, MOVING_SPECIAL_SWEEP].contains(&SCENARIO.load(Relaxed)), Relaxed);
        let listed = if SCENARIO.load(Relaxed) == STARTS_SWEEP { load_rep_list() } else { 0 };
        LIST_ON.store(listed > 0, Relaxed);
        let (skip, end, pin, trace) = if listed > 0 { read_cycle_file() } else { (0, 0, false, false) };
        CYCLE_SKIP.store(skip, Relaxed);
        CYCLE_END.store(end, Relaxed);
        CYCLE_PIN.store(pin, Relaxed);
        CYCLE_TRACE.store(trace, Relaxed);
        save_states::TEST_TARGET_PERCENT.store(u32::MAX, Relaxed);
        P1_SMASH.store(false, Relaxed);
        P1_UP.store(false, Relaxed);
        if listed > 0 {
            keep_line(format!("K f={} rep_list={}", frame, listed));
            keep_line(format!("K f={} cycle skip={} end={} pin={} trace={}", frame, skip, end, pin as i32, trace as i32));
        }
        AIR_STARTS.store(SCENARIO.load(Relaxed) == AIR_SPECIAL_SWEEP, Relaxed);
        MOVING_STARTS.store(SCENARIO.load(Relaxed) == MOVING_SPECIAL_SWEEP, Relaxed);
        WATCH_TABLE.store((SCENARIO.load(Relaxed) == SPECIAL_WATCH_SWEEP) as u32, Relaxed);
        P1_SCRIPTED.store(true, Relaxed);
        QUIET.store(false, Relaxed);
        SWEEP_STEP.store(u32::MAX, Relaxed);
        WATCH_FRAME.store(0, Relaxed);
        WATCH_CYCLES.store(0, Relaxed);
        rep::set_tag(0);
        lock_write(&MENU).partner_takeover = sweep_takeover();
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
        // Every hit's Jump together (TAIGA-1-US-39: the Partner tab's one Return Jump became one per hit).
        let next = match menu.partner_hit_1_jump {
            PartnerJump::AUTO => PartnerJump::FULL_HOP,
            PartnerJump::FULL_HOP => PartnerJump::SHORT_HOP,
            PartnerJump::SHORT_HOP => PartnerJump::DOUBLE_JUMP,
            _ => PartnerJump::AUTO,
        };
        menu.partner_hit_1_jump = next;
        menu.partner_hit_2_jump = next;
        menu.partner_hit_3_jump = next;
        menu.partner_hit_4_jump = next;
        menu.partner_hit_5_jump = next;
        keep_line(format!("K f={} jump={}", frame, next));
    } else if p1.just_down.dpad_right() && SCENARIO.load(Relaxed) == MOVE_ROW {
        let mut menu = lock_write(&MENU);
        menu.partner_hit_1_attack = match menu.partner_hit_1_attack {
            PartnerMove::AUTO => PartnerMove::FORWARD_AIR,
            PartnerMove::FORWARD_AIR => PartnerMove::BACK_AIR,
            // Fair Sweet Spot and Bair Sweet Spot came here, and Dair Meteor after Down Air, until TAIGA-1-US-45: the hit is chosen on
            // the aerial's page now.
            PartnerMove::BACK_AIR => PartnerMove::NEUTRAL_AIR,
            PartnerMove::NEUTRAL_AIR => PartnerMove::UP_AIR,
            PartnerMove::UP_AIR => PartnerMove::DOWN_AIR,
            // Zelda's specials are her four Specials since TAIGA-1-US-41: Side (Din's Fire), Down (Phantom Slash), Up (Farore's
            // Wind), Neutral (Nayru's Love), in the order the four entries had.
            PartnerMove::DOWN_AIR => PartnerMove::SIDE_SPECIAL,
            PartnerMove::SIDE_SPECIAL => PartnerMove::DOWN_SPECIAL,
            PartnerMove::DOWN_SPECIAL => PartnerMove::UP_SPECIAL,
            PartnerMove::UP_SPECIAL => PartnerMove::NEUTRAL_SPECIAL,
            _ => PartnerMove::AUTO,
        };
        keep_line(format!("K f={} move={}", frame, menu.partner_hit_1_attack));
    } else if p1.just_down.dpad_right() && [RETURN_SWEEP, TWO_OPPONENT_SWEEP, SPECIAL_SWEEP].contains(&SCENARIO.load(Relaxed)) {
        SWEEP_TABLE.store(
            match SCENARIO.load(Relaxed) {
                TWO_OPPONENT_SWEEP => 1,
                SPECIAL_SWEEP => 2,
                _ => 0,
            },
            Relaxed,
        );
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
        if [REP_LOOP_LOGGED, REP_LOOP_UNLOGGED, REP_LOOP_FTILT, REP_LOOP_FAIR_STILL, REP_LOOP_BAIR_STILL, REP_LOOP_AIRS_STILL, KIT_CAPTURE, KIT_GROUND, KIT_MOVE,
            KIT_SPECIAL, KIT_DINS, KIT_PHANTOM, KIT_DINS_AGES, KIT_PHANTOM_FORMS, KIT_SPECIAL_MOVING, KIT_SLINGSHOT, KIT_PLATFORM]
            .contains(&scenario)
        {
            // A load trigger would cut every rep short. Opening the mod menu (D-pad Up + B) steps the trigger too.
            TRIGGER.store(NO_TRIGGER, Relaxed);
            rep::set_logging(scenario != REP_LOOP_UNLOGGED);
            let looped = match scenario {
                REP_LOOP_FTILT => FTILT,
                REP_LOOP_FAIR_STILL => FAIR_STILL,
                REP_LOOP_BAIR_STILL => BAIR_STILL,
                REP_LOOP_AIRS_STILL => DAIR_STILL,
                _ => FAIR,
            };
            LOOP_CYCLE.store(
                match scenario {
                    REP_LOOP_AIRS_STILL => 1,
                    KIT_CAPTURE => 2,
                    KIT_GROUND => 3,
                    KIT_MOVE => 4,
                    KIT_SPECIAL => 5,
                    KIT_DINS => 6,
                    KIT_PHANTOM => 7,
                    KIT_DINS_AGES => 8,
                    KIT_PHANTOM_FORMS => 9,
                    KIT_SPECIAL_MOVING => 10,
                    KIT_SLINGSHOT => 11,
                    KIT_PLATFORM => 12,
                    _ => 0,
                },
                Relaxed,
            );
            LOOP_CYCLE_N.store(0, Relaxed);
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
    if WATCH_SWEEPING.load(Relaxed) && read_with(&MENU, |m| m.partner_takeover) == sweep_takeover() {
        if WATCH_FRAME.load(Relaxed) == WATCH_TILT_AT {
            // A rep list's rep may ask for the forward smash: the full stick on the frame A is pressed reads as a smash input.
            let stick = if P1_SMASH.load(Relaxed) { STICK } else { TILT_STICK };
            unsafe {
                *out = if P1_UP.load(Relaxed) { inputs_xy(ATTACK, 0, TILT_STICK) } else { inputs(ATTACK, stick * P1_LR.load(Relaxed)) };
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

/// A rep list's cycle, once a frame per fighter: its flags for the cycle's shortcuts (STILL, CALM), and a CY line at the
/// pre-roll's start and at P1's input (Nana's too, `e=<entry>n`, with no flags: the load moves her with Popo).
unsafe fn cycle_snapshot(boma: &mut BattleObjectModuleAccessor, entry: i32, nana: bool, frame: u32, status: i32, motion: u64) {
    let w = WATCH_FRAME.load(Relaxed);
    let (x, y) = (PostureModule::pos_x(boma), PostureModule::pos_y(boma));
    let vx = KineticModule::get_sum_speed_x(boma, *KINETIC_ENERGY_RESERVE_ATTRIBUTE_MAIN);
    let vy = KineticModule::get_sum_speed_y(boma, *KINETIC_ENERGY_RESERVE_ATTRIBUTE_MAIN);
    let stop = StopModule::is_stop(boma);
    let arts = article_mask(boma);
    let attacking = (0..8).any(|id| AttackModule::is_attack(boma, id, false));
    let situation = StatusModule::situation_kind(boma);
    if !nana {
        let e = entry as usize;
        let still = status == *FIGHTER_STATUS_KIND_WAIT && situation == *SITUATION_KIND_GROUND && vx.abs() < 0.001 && vy.abs() < 0.001;
        // Under pin=1, held in its wait pose long enough that the push between fighters is the same each rep.
        let held = HELD_FROM[e].load(Relaxed);
        let settled = !CYCLE_PIN.load(Relaxed) || (held != u32::MAX && frame.wrapping_sub(held) >= HELD_SETTLE);
        STILL[e].store(still && !stop && settled, Relaxed);
        if w == PRE_ROLL_FROM {
            SETUP_ARTS[e].store(arts, Relaxed);
        }
        CALM[e].store(!attacking && !stop && arts == SETUP_ARTS[e].load(Relaxed), Relaxed);
    }
    if w != PRE_ROLL_FROM && w != WATCH_TILT_AT {
        return;
    }
    let held = if entry == ENTRY && !nana {
        format!(" owned={} taken={} held={}", partner::owns(ENTRY) as i32, returns::is_taken() as i32, returns::is_held() as i32)
    } else {
        String::new()
    };
    keep_line(format!(
        "CY f={} cycle={} at={} e={}{} x={:.4} y={:.4} lr={} dmg={:.4} status={} motion={:#x} mf={:.3} sit={} vx={:.4} vy={:.4} stop={} arts={:#x} atk={} rep={}{}",
        frame,
        WATCH_CYCLES.load(Relaxed),
        w,
        entry,
        if nana { "n" } else { "" },
        x,
        y,
        PostureModule::lr(boma),
        DamageModule::damage(boma, 0),
        status,
        motion,
        MotionModule::frame(boma),
        situation,
        vx,
        vy,
        stop as i32,
        arts,
        attacking as i32,
        rep::state() as u8,
        held
    ));
}

fn list_sweeping() -> bool {
    WATCH_SWEEPING.load(Relaxed) && STARTS_SWEEPING.load(Relaxed) && LIST_ON.load(Relaxed)
}

/// CYCLE_FILE's pin=1, once a frame per fighter (Nana too): each rep's set-up the same whatever the rep before it left
/// (2026-11-19). With the fixed cycle, reps listed alike began with P1 at up to 16 different spots (0 to 1.75 units back): a
/// load's WAIT starts each fighter in one of its wait motions as the game's random draw falls (wait, wait_2, wait_3; again
/// each time one ends), and the first frames after the load keep the last rep's pose, so the push between P1's and the
/// target's jostle boxes differed, and the target met P1's move in whichever pose it drew. So: a fighter standing in WAIT is
/// held in `wait` frame 0 (rate 0: the motion never ends, so it never draws again; pinned_wait turns the draw itself into
/// `wait`), and until the pre-roll's start a fighter whose load is done is held at the load's spot.
unsafe fn cycle_pin(boma: &mut BattleObjectModuleAccessor, entry: i32, nana: bool, frame: u32, status: i32, motion: u64) {
    let e = entry as usize;
    let grounded = StatusModule::situation_kind(boma) == *SITUATION_KIND_GROUND;
    let wait = status == *FIGHTER_STATUS_KIND_WAIT && grounded;
    if wait {
        if motion != hash40("wait") || MotionModule::frame(boma) != 0.0 || MotionModule::rate(boma) != 0.0 {
            MotionModule::change_motion(boma, Hash40::new("wait"), 0.0, 0.0, false, 0.0, false, false);
            if !nana {
                HELD_FROM[e].store(frame, Relaxed);
            }
        }
    } else if !nana {
        HELD_FROM[e].store(u32::MAX, Relaxed);
    }
    if nana || !wait || WATCH_FRAME.load(Relaxed) >= PRE_ROLL_FROM || !save_states::entry_loaded(entry) {
        return;
    }
    let x = save_states::load_x(entry);
    let pos = *PostureModule::pos(boma);
    if pos.x != x {
        PostureModule::set_pos(boma, &Vector3f { x, y: pos.y, z: pos.z });
    }
}

/// From the change_motion hook (training/mod.rs), under pin=1: a fighter's WAIT asking for one of its other wait motions
/// (the game's random draw) gets `wait` instead.
pub unsafe fn pinned_wait(boma: &mut BattleObjectModuleAccessor, motion_kind: u64) -> Option<u64> {
    if !CYCLE_PIN.load(Relaxed) || !list_sweeping() || !crate::common::is_fighter(boma) {
        return None;
    }
    if ![hash40("wait_2"), hash40("wait_3"), hash40("wait_4")].contains(&motion_kind) {
        return None;
    }
    if StatusModule::status_kind(boma) != *FIGHTER_STATUS_KIND_WAIT {
        return None;
    }
    Some(hash40("wait"))
}

/// CYCLE_FILE's trace=1: a CF line per fighter per frame from the load to P1's input, the fighter as its hook finds it (before
/// cycle_pin).
unsafe fn cycle_trace(boma: &mut BattleObjectModuleAccessor, entry: i32, nana: bool, frame: u32, status: i32, motion: u64) {
    let w = WATCH_FRAME.load(Relaxed);
    if !CYCLE_TRACE.load(Relaxed) || w > WATCH_TILT_AT + 2 {
        return;
    }
    keep_line(format!(
        "CF f={} c={} t={} e={}{} x={:.4} y={:.4} s={} m={:#x} mf={:.2} rate={:.2} sit={} ld={}",
        frame,
        WATCH_CYCLES.load(Relaxed),
        w,
        entry,
        if nana { "n" } else { "" },
        PostureModule::pos_x(boma),
        PostureModule::pos_y(boma),
        status,
        motion,
        MotionModule::frame(boma),
        MotionModule::rate(boma),
        StatusModule::situation_kind(boma),
        save_states::entry_loaded(entry) as i32
    ));
}

/// From the fighter hook, which can run several times a frame: the first call per fighter per frame does the work.
pub unsafe fn on_fighter_hook(module_accessor: &mut BattleObjectModuleAccessor) {
    static LAST_NANA_FRAME: AtomicU32 = AtomicU32::new(u32::MAX);
    let entry = WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    if !(0..4).contains(&entry) {
        return;
    }
    let frame = FRAME.load(Relaxed);
    let status = StatusModule::status_kind(module_accessor);
    let motion = MotionModule::motion_kind(module_accessor);
    if app::utility::get_kind(module_accessor) == *FIGHTER_KIND_NANA {
        if list_sweeping() && LAST_NANA_FRAME.swap(frame, Relaxed) != frame {
            cycle_trace(module_accessor, entry, true, frame, status, motion);
            if CYCLE_PIN.load(Relaxed) {
                cycle_pin(module_accessor, entry, true, frame, status, motion);
            }
            let motion = MotionModule::motion_kind(module_accessor);
            cycle_snapshot(module_accessor, entry, true, frame, status, motion);
        }
        return;
    }
    if LAST_STATUS[entry as usize].swap(status, Relaxed) != status {
        line(format!("S f={} entry={} status={} motion={:#x}", frame, entry, status, motion));
    }
    if LAST_FRAME[entry as usize].swap(frame, Relaxed) == frame {
        return;
    }
    if list_sweeping() {
        cycle_trace(module_accessor, entry, false, frame, status, motion);
        if CYCLE_PIN.load(Relaxed) {
            cycle_pin(module_accessor, entry, false, frame, status, motion);
        }
        let motion = MotionModule::motion_kind(module_accessor);
        cycle_snapshot(module_accessor, entry, false, frame, status, motion);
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
                    let items: &[u32] = match LOOP_CYCLE.load(Relaxed) {
                        1 => &AIRS_ITEMS,
                        2 => &KIT_ITEMS,
                        3 => &KIT_GROUND_CYCLE,
                        4 => &KIT_MOVE_ITEMS,
                        5 => &KIT_SPECIAL_ITEMS,
                        6 => &KIT_DINS_ITEMS,
                        7 => &KIT_PHANTOM_ITEMS,
                        8 => &KIT_DINS_AGE_ITEMS,
                        9 => &KIT_PHANTOM_FORM_ITEMS,
                        10 => &KIT_SPECIAL_MOVING_ITEMS,
                        11 => &KIT_SLING_ITEMS,
                        12 => &KIT_PLAT_ITEMS,
                        _ => &[],
                    };
                    if !items.is_empty() {
                        let n = LOOP_CYCLE_N.fetch_add(1, Relaxed);
                        let next = items[n as usize % items.len()];
                        LOOP_SCENARIO.store(next, Relaxed);
                        // Which item this rep is, in the drill log.
                        let name = match next {
                            KIT_FULL_HOP => "full_hop",
                            KIT_SHORT_HOP => "short_hop",
                            KIT_DOUBLE => "double_jump",
                            NAIR_STILL => "nair",
                            FAIR_STILL => "fair",
                            BAIR_STILL => "bair",
                            UAIR_STILL => "uair",
                            KIT_SP_G_N => "sp_g_n",
                            KIT_SP_G_S => "sp_g_s",
                            KIT_SP_G_HI => "sp_g_hi",
                            KIT_SP_G_LW => "sp_g_lw",
                            KIT_SP_A_N => "sp_a_n",
                            KIT_SP_A_S => "sp_a_s",
                            KIT_SP_A_HI => "sp_a_hi",
                            KIT_SP_A_LW => "sp_a_lw",
                            KIT_SP_D_N => "sp_d_n",
                            KIT_SP_D_S => "sp_d_s",
                            KIT_SP_D_HI => "sp_d_hi",
                            KIT_SP_D_LW => "sp_d_lw",
                            KIT_SP_R_N => "sp_r_n",
                            KIT_SP_R_S => "sp_r_s",
                            KIT_SP_R_HI => "sp_r_hi",
                            KIT_SP_R_LW => "sp_r_lw",
                            KIT_SP_BG_N => "sp_bg_n",
                            KIT_SP_BG_S => "sp_bg_s",
                            KIT_SP_BG_HI => "sp_bg_hi",
                            KIT_SP_BG_LW => "sp_bg_lw",
                            KIT_SP_BD_N => "sp_bd_n",
                            KIT_SP_BD_S => "sp_bd_s",
                            KIT_SP_BD_HI => "sp_bd_hi",
                            KIT_SP_BD_LW => "sp_bd_lw",
                            KIT_SP_BR_N => "sp_br_n",
                            KIT_SP_BR_S => "sp_br_s",
                            KIT_SP_BR_HI => "sp_br_hi",
                            KIT_SP_BR_LW => "sp_br_lw",
                            _ if turn_trial(next).is_some() => turn_trial(next).map(|t| t.0).unwrap_or(""),
                            _ if air_special(next).is_some() => air_special(next).map(|t| t.0).unwrap_or(""),
                            KIT_JAB => "jab",
                            KIT_FTILT => "ftilt",
                            KIT_UTILT => "utilt",
                            KIT_DTILT => "dtilt",
                            KIT_FSMASH => "fsmash",
                            KIT_USMASH => "usmash",
                            KIT_DSMASH => "dsmash",
                            KIT_DASH_ATTACK => "dash_attack",
                            KIT_DASH_ATTACK_BACK => "dash_attack_back",
                            KIT_GRAB => "grab",
                            KIT_GM_WALK_SLOW => "gm_walk_40",
                            KIT_GM_WALK_MID => "gm_walk_80",
                            KIT_GM_WALK_RAMP => "gm_walk_ramp_100",
                            KIT_GM_DASH_3 => "gm_dash_3",
                            KIT_GM_DASH_9 => "gm_dash_9",
                            KIT_GM_DASH_20 => "gm_dash_20",
                            KIT_GM_RUN_BACK => "gm_run_back_40",
                            KIT_GM_DASH_BACK_5 => "gm_dash_back_5",
                            KIT_GM_PIVOT_FTILT => "gm_pivot_ftilt",
                            KIT_GM_TURN => "gm_turn",
                            KIT_GM_TURN_FTILT => "gm_turn_ftilt",
                            KIT_GM_DASH_USMASH_2 => "gm_dash_usmash_2",
                            KIT_GM_DASH_USMASH_8 => "gm_dash_usmash_8",
                            KIT_GM_DASH_FSMASH_2 => "gm_dash_fsmash_2",
                            KIT_GM_DASH_FSMASH_6 => "gm_dash_fsmash_6",
                            KIT_GM_DASH_ATTACK_1 => "gm_dash_attack_1",
                            KIT_GM_RUN_ATTACK_BACK => "gm_run_attack_back",
                            KIT_GM_RUN_USMASH_BACK => "gm_run_usmash_back",
                            KIT_GM_DASH_FTILT => "gm_dash_ftilt",
                            KIT_GM_DASH_STOP_FTILT => "gm_dash_stop_ftilt",
                            KIT_GM_BRAKE_FTILT_BACK => "gm_brake_ftilt_back",
                            KIT_GM_WALK_OPT2 => "gm_walk_opt2",
                            KIT_GM_WALK_OPT3 => "gm_walk_opt3",
                            KIT_GM_WALK_OPT4 => "gm_walk_opt4",
                            KIT_GM_WALK_107 => "gm_walk_107",
                            KIT_GM_WALK_OPT3_100 => "gm_walk_opt3_100",
                            KIT_GM_WALK_JAB => "gm_walk_jab",
                            KIT_GM_WALK_FTILT => "gm_walk_ftilt",
                            KIT_GM_WALK_UTILT => "gm_walk_utilt",
                            KIT_GM_WALK_DTILT => "gm_walk_dtilt",
                            KIT_GM_WALK_FSMASH => "gm_walk_fsmash",
                            KIT_GM_WALK_USMASH => "gm_walk_usmash",
                            KIT_GM_WALK_DSMASH => "gm_walk_dsmash",
                            KIT_GM_DBACK_TURN_SMASHIN_0 => "gm_dback_turn_a_0",
                            KIT_GM_DBACK_TURN_FTILT_1 => "gm_dback_turn_ftilt_1",
                            KIT_GM_DBACK_TURN_FTILT_2 => "gm_dback_turn_ftilt_2",
                            KIT_GM_DBACK_TURN_FTILT_3 => "gm_dback_turn_ftilt_3",
                            KIT_GM_DBACK_TURN_DSMASH_1 => "gm_dback_turn_dsmash_1",
                            KIT_GM_SBACK_FTILT_1 => "gm_sback_ftilt_1",
                            KIT_GM_BRAKE_JAB_BACK => "gm_brake_jab_back",
                            KIT_GM_BRAKE_DSMASH_BACK => "gm_brake_dsmash_back",
                            KIT_GM_BRAKE_FSMASH_BACK => "gm_brake_fsmash_back",
                            KIT_GM_BRAKE_USMASH_BACK => "gm_brake_usmash_back",
                            KIT_GM_BRAKE_DTILT_BACK => "gm_brake_dtilt_back",
                            KIT_GM_JC_STAND => "gm_jc_stand",
                            KIT_GM_JC_STAND_A => "gm_jc_stand_a",
                            KIT_GM_JC_DASH_3 => "gm_jc_dash_3",
                            KIT_GM_JC_DASH_3_BACK => "gm_jc_dash_3_back",
                            KIT_GM_JC_DASH_3_UPBACK => "gm_jc_dash_3_upback",
                            KIT_GM_JC_DBACK_1 => "gm_jc_dback_1",
                            KIT_GM_JC_DBACK_1_FWD => "gm_jc_dback_1_fwd",
                            KIT_GM_JC_RUN_BACK => "gm_jc_run_back",
                            KIT_GM_JC_RUN_BACK_FWD => "gm_jc_run_back_fwd",
                            KIT_GM_JC_DASH_3_LATE => "gm_jc_dash_3_late",
                            KIT_GM_JC_DBACK_1_NEUTRAL => "gm_jc_dback_1_neutral",
                            KIT_GM_JC_RUN_FLICK_FWD => "gm_jc_run_flick_fwd",
                            KIT_GM_JC_RUN_HOLD_FWD => "gm_jc_run_hold_fwd",
                            KIT_GM_JC_RUN_TURN_FWD => "gm_jc_run_turn_fwd",
                            KIT_GM_JC_DBACK_6_FWD => "gm_jc_dback_6_fwd",
                            KIT_GM_JC_DBACK_6_BACK => "gm_jc_dback_6_back",
                            KIT_GM_JC_DBACK_6_HOLD_FWD => "gm_jc_dback_6_hold_fwd",
                            KIT_GM_JC_WALK_BACK_FWD => "gm_jc_walk_back_fwd",
                            KIT_GM_PG_TURN_1 => "gm_pg_turn_1",
                            KIT_GM_PG_TURN_2 => "gm_pg_turn_2",
                            KIT_GM_PG_TURN_3 => "gm_pg_turn_3",
                            KIT_GM_PG_TURN_4 => "gm_pg_turn_4",
                            KIT_GM_PG_TURN_5 => "gm_pg_turn_5",
                            KIT_GM_PG_TURN_6 => "gm_pg_turn_6",
                            KIT_GM_PG_TURN_NEUTRAL_8 => "gm_pg_turn_neutral_8",
                            KIT_GM_PG_DASH_FLICK_0 => "gm_pg_dash_flick_0",
                            KIT_GM_PG_DASH_FLICK_1 => "gm_pg_dash_flick_1",
                            KIT_GM_PG_DASH_FLICK_2 => "gm_pg_dash_flick_2",
                            KIT_GM_PG_DASH_FLICK_3 => "gm_pg_dash_flick_3",
                            KIT_GM_PG_DBACK_1 => "gm_pg_dback_1",
                            KIT_GM_PG_DBACK_2 => "gm_pg_dback_2",
                            KIT_GM_PG_DBACK_3 => "gm_pg_dback_3",
                            KIT_GM_PG_DBACK_4 => "gm_pg_dback_4",
                            KIT_GM_PG_RUN_TURN_0 => "gm_pg_run_turn_0",
                            KIT_GM_PG_RUN_TURN_1 => "gm_pg_run_turn_1",
                            KIT_GM_PG_RUN_TURN_2 => "gm_pg_run_turn_2",
                            KIT_GM_PG_RUN_TURN_3 => "gm_pg_run_turn_3",
                            KIT_GM_DD_BACK_3 => "gm_dd_back_3",
                            KIT_GM_DD_BACK_5 => "gm_dd_back_5",
                            KIT_GM_DD_BACK_6 => "gm_dd_back_6",
                            KIT_GM_DD_BACK_7 => "gm_dd_back_7",
                            KIT_GM_DD_BACK_8 => "gm_dd_back_8",
                            KIT_GM_DD_BACK_10 => "gm_dd_back_10",
                            KIT_GM_DD_BACK_12 => "gm_dd_back_12",
                            KIT_GM_DD_BACK_13 => "gm_dd_back_13",
                            KIT_GM_DD_BACK_14 => "gm_dd_back_14",
                            KIT_GM_DD_BACK_15 => "gm_dd_back_15",
                            KIT_GM_DD_BACK_16 => "gm_dd_back_16",
                            KIT_GM_DD_BACK_18 => "gm_dd_back_18",
                            KIT_GM_DD_BACK_22 => "gm_dd_back_22",
                            KIT_GM_DD_TROT_6 => "gm_dd_trot_6",
                            KIT_GM_DD_TROT_10 => "gm_dd_trot_10",
                            KIT_GM_DD_TROT_12 => "gm_dd_trot_12",
                            KIT_GM_DD_TROT_13 => "gm_dd_trot_13",
                            KIT_GM_DD_TROT_14 => "gm_dd_trot_14",
                            KIT_GM_DD_TROT_15 => "gm_dd_trot_15",
                            KIT_GM_DD_TROT_16 => "gm_dd_trot_16",
                            KIT_GM_DD_TROT_18 => "gm_dd_trot_18",
                            KIT_GM_DD_TROT_24 => "gm_dd_trot_24",
                            KIT_GM_DD_TROT2_15 => "gm_dd_trot2_15",
                            KIT_GM_DD_HOLD_127 => "gm_dd_hold_127",
                            KIT_GM_DD_HOLD_120 => "gm_dd_hold_120",
                            KIT_GM_DD_HOLD_114 => "gm_dd_hold_114",
                            KIT_GM_DD_HOLD_110 => "gm_dd_hold_110",
                            KIT_GM_DD_HOLD_108 => "gm_dd_hold_108",
                            KIT_GM_DD_FLICK_HOLD_110 => "gm_dd_flick_hold_110",
                            KIT_GM_DD_TROT_HOLD_110_15 => "gm_dd_trot_hold_110_15",
                            KIT_GM_DD_BB_3 => "gm_dd_bb_3",
                            KIT_GM_DD_BB_5 => "gm_dd_bb_5",
                            KIT_GM_DD_BB_6 => "gm_dd_bb_6",
                            KIT_GM_DD_BB_10 => "gm_dd_bb_10",
                            KIT_GM_DD_BB_12 => "gm_dd_bb_12",
                            KIT_GM_DD_BB_14 => "gm_dd_bb_14",
                            KIT_GM_DD_BB_15 => "gm_dd_bb_15",
                            KIT_GM_DD_BB_17 => "gm_dd_bb_17",
                            KIT_GM_DD_BB_18 => "gm_dd_bb_18",
                            KIT_GM_DD_BTROT_10 => "gm_dd_btrot_10",
                            KIT_GM_DD_BTROT_12 => "gm_dd_btrot_12",
                            KIT_GM_DD_BTROT_14 => "gm_dd_btrot_14",
                            KIT_GM_DD_BTROT_15 => "gm_dd_btrot_15",
                            KIT_GM_DD_BTROT_17 => "gm_dd_btrot_17",
                            KIT_GM_DD_RUN108_PIVOT => "gm_dd_run108_pivot",
                            KIT_GM_DD_RUN108_TURN_PIVOT => "gm_dd_run108_turn_pivot",
                            KIT_GM_DD_SRT_UTILT_2 => "gm_dd_srt_utilt_2",
                            KIT_GM_DD_SRT_DTILT_2 => "gm_dd_srt_dtilt_2",
                            KIT_GM_DD_SRT_FTILT_2 => "gm_dd_srt_ftilt_2",
                            KIT_GM_DD_SRT_FTILT_1 => "gm_dd_srt_ftilt_1",
                            KIT_GM_DD_SRT_UTILT_1 => "gm_dd_srt_utilt_1",
                            KIT_GM_DD_SRT_JC_FWD => "gm_dd_srt_jc_fwd",
                            KIT_GM_DD_SRT_PG_1 => "gm_dd_srt_pg_1",
                            KIT_GM_DD_SRT_PG_3 => "gm_dd_srt_pg_3",
                            KIT_GM_PG_WALK_GRAB => "gm_pg_walk_grab",
                            KIT_GM_PG_WALK_GRAB_NEUTRAL => "gm_pg_walk_grab_neutral",
                            KIT_GM_JAB_STRING_3 => "gm_jab_string_3",
                            KIT_GM_JAB_STRING_4 => "gm_jab_string_4",
                            KIT_GM_JAB_STRING_5 => "gm_jab_string_5",
                            KIT_GM_JAB_STRING_6 => "gm_jab_string_6",
                            KIT_GM_JAB_STRING_8 => "gm_jab_string_8",
                            KIT_GM_JAB_STRING_10 => "gm_jab_string_10",
                            KIT_GM_RUN_TURN_UTILT_1 => "gm_run_turn_utilt_1",
                            KIT_GM_RUN_TURN_UTILT_2 => "gm_run_turn_utilt_2",
                            KIT_GM_RUN_TURN_UTILT_3 => "gm_run_turn_utilt_3",
                            KIT_GM_RUN_TURN_DTILT_1 => "gm_run_turn_dtilt_1",
                            KIT_GM_RUN_TURN_DTILT_2 => "gm_run_turn_dtilt_2",
                            KIT_GM_RUN_TURN_DTILT_3 => "gm_run_turn_dtilt_3",
                            KIT_GM_RUN_TURN_FTILT_0 => "gm_run_turn_ftilt_0",
                            KIT_GM_RUN_TURN_FTILT_1 => "gm_run_turn_ftilt_1",
                            KIT_GM_RUN_TURN_FTILT_2 => "gm_run_turn_ftilt_2",
                            KIT_GM_RUN_TURN_FTILT_3 => "gm_run_turn_ftilt_3",
                            KIT_GM_RUN_FTILT_BACK => "gm_run_ftilt_back",
                            KIT_GM_RUN_UTILT_BACK => "gm_run_utilt_back",
                            KIT_GM_RUN_DTILT_BACK => "gm_run_dtilt_back",
                            KIT_GM_RUN_CROUCH_DTILT_BACK => "gm_run_crouch_dtilt_back",
                            KIT_GM_RUN_FSMASH_BACK => "gm_run_fsmash_back",
                            KIT_GM_RUN_DSMASH_BACK => "gm_run_dsmash_back",
                            KIT_GM_RUN_JAB_BACK => "gm_run_jab_back",
                            KIT_GM_RUN_FSMASH_TURN => "gm_run_fsmash_turn",
                            KIT_GM_RUN_C_DOWN => "gm_run_c_down",
                            KIT_GM_RUN_C_DOWN_ATK => "gm_run_c_down_atk",
                            KIT_GM_RUN_C_BACK => "gm_run_c_back",
                            KIT_GM_RUN_C_FWD => "gm_run_c_fwd",
                            KIT_GM_RUN_C_UP => "gm_run_c_up",
                            KIT_GM_RUN_FLICK_DSMASH => "gm_run_flick_dsmash",
                            KIT_GM_RUN_GAP1_FTILT => "gm_run_gap1_ftilt",
                            KIT_GM_RUN_GAP1_DTILT => "gm_run_gap1_dtilt",
                            KIT_GM_RUN_GAP1_DSMASH => "gm_run_gap1_dsmash",
                            KIT_GM_RUN_DIAG_DTILT => "gm_run_diag_dtilt",
                            KIT_GM_DASH_C_UP_3 => "gm_dash_c_up_3",
                            KIT_GM_DASH_C_DOWN_3 => "gm_dash_c_down_3",
                            KIT_GM_DBACK_FTILT_FWD_1 => "gm_dback_ftilt_fwd_1",
                            KIT_GM_DBACK_FTILT_FWD_2 => "gm_dback_ftilt_fwd_2",
                            KIT_GM_DBACK_FTILT_FWD_4 => "gm_dback_ftilt_fwd_4",
                            KIT_GM_DBACK_FTILT_FWD_8 => "gm_dback_ftilt_fwd_8",
                            KIT_GM_DBACK_C_FWD_1 => "gm_dback_c_fwd_1",
                            KIT_GM_RUN_CS_DOWN => "gm_run_cs_down",
                            KIT_GM_RUN_CS_BACK => "gm_run_cs_back",
                            KIT_GM_RUN_CS_FWD => "gm_run_cs_fwd",
                            KIT_GM_RUN_CS_UP => "gm_run_cs_up",
                            KIT_GM_RUN_CT_DOWN => "gm_run_ct_down",
                            KIT_GM_RUN_CT_BACK => "gm_run_ct_back",
                            KIT_GM_DASH_CS_UP_3 => "gm_dash_cs_up_3",
                            KIT_GM_DASH_CS_DOWN_3 => "gm_dash_cs_down_3",
                            KIT_GM_DBACK_CS_FWD_1 => "gm_dback_cs_fwd_1",
                            KIT_GM_WALK_CS_DOWN => "gm_walk_cs_down",
                            KIT_GM_DASH_TILTA_1 => "gm_dash_tilta_1",
                            KIT_GM_DASH_TILTA_2 => "gm_dash_tilta_2",
                            KIT_GM_DASH_TILTA_3 => "gm_dash_tilta_3",
                            KIT_GM_DASH_CT_UP_1 => "gm_dash_ct_up_1",
                            KIT_GM_DASH_CT_UP_3 => "gm_dash_ct_up_3",
                            KIT_GM_DASH_A_UP_1 => "gm_dash_a_up_1",
                            KIT_DRIFT_F => "drift_forward",
                            KIT_DRIFT_B => "drift_back",
                            KIT_RUN_JUMP_F => "run_jump_forward",
                            KIT_RUN_JUMP_B => "run_jump_back",
                            KIT_DOUBLE_F => "double_forward",
                            KIT_DOUBLE_B => "double_back",
                            KIT_EARLY_3 => "early_nair_3",
                            KIT_EARLY_4 => "early_nair_4",
                            KIT_EARLY_5 => "early_nair_5",
                            KIT_DOUBLE_N => "double_neutral",
                            KIT_FF_EARLY => "ff_early",
                            KIT_FF_TOP => "ff_top",
                            KIT_FF_MID => "ff_mid",
                            KIT_FF_LATE => "ff_late",
                            KIT_FF_HELD => "ff_held",
                            KIT_FF_DRIFT => "ff_drift",
                            KIT_DJ_AIR_4 => "dj_air_4",
                            KIT_DJ_AIR_10 => "dj_air_10",
                            KIT_DJ_AIR_18 => "dj_air_18",
                            KIT_DJ_BACK_AIR_10 => "dj_back_air_10",
                            KIT_FW_G_UP => "fw_ground_up",
                            KIT_FW_G_FWD_UP => "fw_ground_forward_up",
                            KIT_FW_G_FWD => "fw_ground_forward",
                            KIT_FW_G_BACK => "fw_ground_back",
                            KIT_FW_G_NEUTRAL => "fw_ground_neutral",
                            KIT_FW_G_FWD_HALF => "fw_ground_forward_half",
                            KIT_FW_A_UP => "fw_air_up",
                            KIT_FW_A_FWD => "fw_air_forward",
                            KIT_FW_A_DOWN_FWD => "fw_air_down_forward",
                            KIT_FW_A_DOWN => "fw_air_down",
                            KIT_NAYRU_G => "nayru_ground",
                            KIT_NAYRU_A => "nayru_air",
                            KIT_PHANTOM_A => "phantom_air",
                            KIT_DF_G_TAP => "dins_ground_tap",
                            KIT_DF_G_HOLD => "dins_ground_hold",
                            KIT_DF_G_HOLD_20 => "dins_ground_hold_37",
                            KIT_DF_G_UP => "dins_ground_up",
                            KIT_DF_G_DOWN => "dins_ground_down",
                            KIT_DF_A_HOLD => "dins_air_hold",
                            KIT_DF_A_HOLD_20 => "dins_air_hold_47",
                            KIT_SM_FW_DRIFT_F => "fw_drift_forward",
                            KIT_SM_FW_DRIFT_B => "fw_drift_back",
                            KIT_SM_NAYRU_DRIFT_F => "nayru_drift_forward",
                            KIT_SM_NAYRU_HOLD_F => "nayru_drift_forward_held",
                            KIT_SM_PHANTOM_DRIFT_F => "phantom_drift_forward",
                            KIT_SM_DINS_DRIFT_F => "dins_drift_forward",
                            KIT_SM_DINS_DRIFT_B => "dins_drift_back",
                            KIT_SM_FW_WALK => "fw_walk",
                            KIT_SM_NAYRU_WALK => "nayru_walk",
                            KIT_SM_PHANTOM_WALK => "phantom_walk",
                            KIT_SM_DINS_WALK => "dins_walk",
                            _ => "dair",
                        };
                        let name = match (phantom_item(next), dins_age_hold(next), sling_item(next)) {
                            (Some((again, air)), ..) => format!("phantom_{}_{}", if air { "air" } else { "ground" }, again),
                            (_, Some(held), _) => format!("dins_hold_{}", held),
                            (.., Some((0, _))) => "sling_turn".to_string(),
                            (.., Some((t, hold))) => format!("sling_{}_{}", if hold { "hold" } else { "flick" }, t),
                            _ => name.to_string(),
                        };
                        let name = plat_name(next).map(str::to_string).unwrap_or(name);
                        rep::note(format!("KIT item={} n={} kind={}", name, n, app::utility::get_kind(module_accessor)));
                    }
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
    // Projectiles fly their whole path in the projectile captures (TAIGA-1-US-28): the other fighters are intangible for the
    // standing items, so a fireball isn't stopped by the target or P1 it passes. Back to normal once after.
    if entry != ENTRY && (0..NUM_OTHERS_MAX).contains(&entry) {
        let scenario = if LOOPING.load(Relaxed) { LOOP_SCENARIO.load(Relaxed) } else { SCENARIO.load(Relaxed) };
        let bit = 1u32 << entry;
        if running && PROJ_CLEAR_ITEMS.contains(&scenario) {
            HitModule::set_whole(module_accessor, app::HitStatus(*HIT_STATUS_XLU), 0);
            CLEARED.fetch_or(bit, Relaxed);
        } else if CLEARED.fetch_and(!bit, Relaxed) & bit != 0 {
            HitModule::set_whole(module_accessor, app::HitStatus(*HIT_STATUS_NORMAL), 0);
        }
    }
    if entry != ENTRY || !partner::owns(ENTRY) || !running {
        return;
    }

    let f = SCRIPT_FRAME.fetch_add(1, Relaxed);
    let scenario = if LOOPING.load(Relaxed) { LOOP_SCENARIO.load(Relaxed) } else { SCENARIO.load(Relaxed) };
    if f == 0 {
        RUN_LR.store(if PostureModule::lr(module_accessor) < 0.0 { -1 } else { 1 }, Relaxed);
        JUMP_HOLD.store(returns::jump_hold_frames_of(app::utility::get_kind(module_accessor)), Relaxed);
        line(format!(
            "R f={} run={} scenario={} lr={} jump_hold={}",
            frame,
            RUN.load(Relaxed),
            scenario,
            RUN_LR.load(Relaxed),
            jump_hold()
        ));
    }
    // The run items start SP_RUN_BACK units further from the target (sp5): pressed 22 frames into the run, the fast runners
    // (Falcon, Fox, Little Mac, Sonic, ZSS, Sheik) were still within ~8 of it, and long specials (Ganondorf's, Ridley's) reached it.
    if f == 0 && (SP_RUN_ITEMS.contains(&scenario) || matches!(turn_trial(scenario), Some((_, 2, ..))) || matches!(air_special(scenario), Some((_, 4, ..)))) {
        let pos = *PostureModule::pos(module_accessor);
        let x = pos.x - SP_RUN_BACK * RUN_LR.load(Relaxed) as f32;
        PostureModule::set_pos(module_accessor, &Vector3f { x, y: pos.y, z: pos.z });
        rep::note(format!("RB f={} x={:.2} from={:.2}", frame, x, pos.x));
    }
    // The reversed standing and dash items start SP_REV_FORWARD units nearer the target (sp6): the long reversed specials (Raptor
    // Boost, Sonic's side special, ~70 units back) reached P1 behind on frames 35-60, before their last boxes.
    if f == 0 && SP_REV_STAND_ITEMS.contains(&scenario) {
        let pos = *PostureModule::pos(module_accessor);
        let x = pos.x + SP_REV_FORWARD * RUN_LR.load(Relaxed) as f32;
        PostureModule::set_pos(module_accessor, &Vector3f { x, y: pos.y, z: pos.z });
        rep::note(format!("RF f={} x={:.2} from={:.2}", frame, x, pos.x));
    }
    if KIT_PLAT_ITEMS.contains(&scenario) {
        static LEFT: Mutex<Option<(f32, f32, f32)>> = Mutex::new(None);
        static PROBED: AtomicBool = AtomicBool::new(false);
        if f == 0 {
            if !PROBED.swap(true, Relaxed) {
                let left = probe_floors(module_accessor);
                if let Ok(mut l) = LEFT.lock() {
                    *l = left;
                }
            }
            if let Some((x0, x1, py)) = LEFT.lock().ok().and_then(|l| *l) {
                let up = if PLAT_FALLS.contains(&scenario) { 25.0 } else { 2.0 };
                let px = if PLAT_EDGE.contains(&scenario) { x0 + 2.0 } else { (x0 + x1) / 2.0 };
                PostureModule::set_pos(module_accessor, &Vector3f { x: px, y: py + up, z: 0.0 });
                PostureModule::set_lr(module_accessor, 1.0);
                PostureModule::update_rot_y_lr(module_accessor);
                KineticModule::clear_speed_all(module_accessor);
                StatusModule::change_status_request(module_accessor, *FIGHTER_STATUS_KIND_FALL, false);
                rep::note(format!(
                    "PP f={} x={:.2} y={:.2} platform={:.2},{:.2},{:.2} passable_below={}",
                    frame,
                    px,
                    py + up,
                    x0,
                    x1,
                    py,
                    GroundModule::is_passable_ground(module_accessor) as i32
                ));
            }
        }
    }
    let mut mask = 0u32;
    for id in 0..8 {
        if AttackModule::is_attack(module_accessor, id, false) {
            mask |= 1 << id;
        }
    }
    line(format!(
        "F f={} run={} sf={} x={:.4} y={:.4} status={} motion={:#x} mf={:.3} lr={} mask={:#x}",
        frame,
        RUN.load(Relaxed),
        f,
        x,
        y,
        status,
        motion,
        MotionModule::frame(module_accessor),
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
