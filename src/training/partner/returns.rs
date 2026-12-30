//! The return (step 6 of SSBU Reversing Agent docs/DOUBLES_PRACTICE_PARTNER.md): you hit the opponent, and the partner
//! jumps and lands an aerial, sending the opponent back toward you. Zelda only, for now: her jumps and her moves come from her kit
//! file (`training_mod_partner/kits/zelda.kit`, read by `training_mod_partner::kit`). The Return Move row picks the aerial and
//! the hit: the late hit or the sweet spot, of the forward air (facing you) or the back air (facing away); Auto takes the late hit
//! of whichever needs no turn. The neutral air's last hit sends the opponent away from her, so it returns from between you; the up
//! and down airs send it up or down, wherever it is. Din's Fire, Phantom Slash, Farore's Wind and Nayru's Love are planned once, from
//! where she stands, by `training_mod_partner::specials`, and played by `special_frame` (Whole Drill only: At The Hit keeps to the
//! aerials). Auto takes the best of them where its aerial doesn't reach (`plan_best`).
//!
//! Each rep:
//! 1. Wait for the stimulus the Reaction Stimulus row chose, on frame S. The partner's first input that isn't neutral is
//!    applied on S + R or later, R being Reaction Frames.
//! 2. Once the opponent's launch is final (its second frame out of hitlag with a launch speed), predict its flight and plan
//!    the return (`training_mod_partner::plan`): when to jump, which way to drift, when to attack. If no plan reaches, the
//!    partner goes with the closest attempt and the result says the miss was predicted.
//!    Before that, from the hit itself: its flight for each DI it may get (`DI_FAN`). From the gate until the DI shows, each frame:
//!    if going on the next frame reaches every DI's flight with the margin plans are wanted with, the same way, the partner goes
//!    then (in the `partner_shadow_early` build it only logs that it would have). The DI turns the launch by up to 9.74 degrees, which 20 frames on is tens of units: only
//!    the jump is taken before it shows, and the plan is made again once it does.
//! 3. Jump when the plan says. Once airborne, plan again every frame from where the partner really is, against the same
//!    predicted flight, until the attack starts.
//! 4. Report which hit landed, told by the damage it did (each move's range, worked out from the kit file: under 12% is the forward
//!    air's late hit, 12% and up its sweet spot), and which way the opponent went.
//!
//! The target is whichever opponent the pass hits, found when it's hit: with two opponents, the nearest needn't be the one
//! you're hitting.
//!
//! The Takeover row's At The Hit plays the same return in the middle of normal play. The partner stays a normal CPU, with no
//! resets, until your hit connects. From then its AI is stopped and it gets no input, so what it's doing runs out and nothing
//! new starts. Once the launch is final and the reaction time has passed, if it's standing, walking, turning, crouching or
//! falling freely, it's facing you (on the ground it can turn around first) and the plan lands, the mod takes it for the return
//! and gives it back after. Standing, it can run first if jumping from where it is can't reach (`training_mod_partner::plan`). If it's in something that won't end in time, or the plan says no, its AI gets it back straight away.
//! An exchange's log starts at the hit.
//!
//! The feeder (`feeder.rs`) runs the rep around this: the partner, resets, the notice and auto reset. Its hooks call these in
//! frame order: P1's first, then the CPUs'. With their AI on, the CPUs' order changes from frame to frame, so the partner can
//! see a launch a frame after it's final. The plan works from the frame it's made on, so that only costs the frame.

use core::sync::atomic::{AtomicBool, AtomicI32, AtomicPtr, AtomicU64, Ordering::Relaxed};
use std::collections::BTreeMap;
use std::sync::Mutex;
use std::time::Instant;

use once_cell::sync::Lazy;

use smash::app::{self, lua_bind::*, BattleObjectModuleAccessor};
use smash::hash40;
use smash::lib::lua_const::*;
use training_mod_partner::plan::{plan_run_at, ArcShare, MAX_RUN, FastFall, Track, 
    extend_fall, fall_step, plan_costed, plan_ground, WALK_FIRST_STICK, WALK_FULL_ON, plan_on, plan_steps, with_double, with_fast_fall, Capsule, Hold, Step, EXTRA_STEPS, PLAIN_STEPS, THIN_MARGIN, Cost, GroundPlan, GroundPlanned, Jostle, Jumps, Kit, Miss, Move, Partner, Plan, Planned, Sends, Target,
    DEFAULT_HURT, STICK_FROM, WANTED_MARGIN,
};
use training_mod_partner::kit::{generated_kit_file, ground_kit_file, kit_file, Aerial, FighterKit, GroundHit, GroundMove, Hit, AERIALS, FRESH_DAMAGE, GROUND_MOVES, KIT_SD, SHORT_HOP_DAMAGE};
use training_mod_partner::hits::HitMove;
use training_mod_partner::knockback::{hitlag_keep, launch_at_hitlag_end, Target as KbTarget};
use training_mod_partner::plan::{ground_path, ground_walk_path, run_frame_for, Ground, LeadKind, JC_SQUAT, TURN_RUN_FRAMES, TURN_RUN_PRESS};
use training_mod_partner::prepos::{predict_hit, Scene as PreScene};
use training_mod_partner::knockback::{hitlag_end_from_hit, hitlag_flight_start, slide_end, DI_FAN};
use training_mod_partner::predict::{predict, Contact, Point};
use training_mod_partner::two_calc::{decide, same_flight, Decision, Made, Stored};
use training_mod_partner::specials::{plan_best_air, plan_best_moving, plan_best_over, plan_best_over_air, plan_best_over_moving, plan_one,
    plan_one_air, with_wanted, Aloft, 
    hit_name, last_box_on, plan_best, plan_dins, plan_farores, plan_nayru, plan_phantom, Special, SpecialPlan, FW_STICK_UNTIL,
};
use training_mod_partner::zelda::*;
use training_mod_partner::zelda_jostle_data::*;
use training_mod_sync::*;

use crate::common::consts::*;
use crate::common::input::{Buttons, MappedInputs};
use crate::common::{is_in_hitstun, try_get_module_accessor, MENU};
use crate::training::frame_counter;
use crate::training::partner::{self, hurt, predict as flight, rep};
use crate::training::save_states;

const NEUTRAL: Buttons = Buttons::FLICK_JUMP;
const JUMP: Buttons = Buttons::from_bits_truncate(Buttons::FLICK_JUMP.bits() | Buttons::JUMP.bits());
const ATTACK: Buttons =
    Buttons::from_bits_truncate(Buttons::FLICK_JUMP.bits() | Buttons::ATTACK.bits() | Buttons::ATTACK_RAW.bits());
// As the capture passes pressed it for Zelda's specials (Switch 1, 2026-11-12 and 13).
const SPECIAL: Buttons =
    Buttons::from_bits_truncate(Buttons::FLICK_JUMP.bits() | Buttons::SPECIAL.bits() | Buttons::SPECIAL_RAW.bits());
const STICK: i8 = 127;
/// A reversed special's press (`GroundPlan::brev`): the up special's back diagonal and the down special's x (the sp3 capture's).
const REV_DIAG: i8 = 90;
const REV_DOWN_X: i8 = 45;
/// A ground attack's inputs, as the ground capture pass pressed them (test_script.rs, KIT_GROUND): a forward tilt with the stick at
/// 70 of 127 along the facing, the up and down tilts at 50 (below the tap jump and the smash), the smashes with the Smash Attack
/// button and the stick full.
const GROUND_TILT_STICK: i8 = 70;
const GROUND_TILT_Y: i8 = 50;
/// An angled forward tilt's or smash's stick (`ground_frame`), x along the facing and y up or down, about 30 degrees off level:
/// past common.prc's `attack_s3_stick_dir_hi` / `attack_s4_stick_dir_hi` (0.28, and `_lw` -0.28) however it's read (the stick's
/// y 0.30 and 0.50, its sine 0.48 and 0.50), and nearer level than the up and down tilts' and smashes'.
const ANGLED_TILT_XY: (i8, i8) = (70, 38);
const ANGLED_SMASH_XY: (i8, i8) = (110, 64);
/// An angled move's stick stays held from its press to its first box frame: the forward smash reads its angle as it leaves its
/// start (Mario's and Captain Falcon's, held 4 frames, came out straight; Kirby's, whose start is shorter, angled: PC lane ang1,
/// 2026-11-22).
const SMASH: Buttons = Buttons::from_bits_truncate(ATTACK.bits() | Buttons::SMASH.bits());
/// What a controller's grab button gives (the throw feeder's `GRAB`: the grab bit alone comes out a jab).
const GRAB: Buttons = Buttons::from_bits_truncate(Buttons::FLICK_JUMP.bits() | Buttons::GUARD.bits() | Buttons::CATCH.bits());
/// A standing turn's stick (`GroundPlan::stand_turn`): past common.prc's turn_stick_x (0.2), under its dash_stick_x (0.85): 60 of 127
/// turned Captain Falcon and Mario (pg2, 2026-11-22).
const STAND_TURN_STICK: i8 = 60;
/// A grab return's hold ends if it hasn't thrown by then (`ground_frame`).
const GRAB_HOLD_MAX: u32 = 90;
/// A command grab special's catch to its throw's launch, at most (TAIGA-1-US-7): Falcon Dive holds about 20 frames before the throw.
const COMMAND_GRAB_MAX: u32 = 150;
/// Frames after a command grab's throw hit to wait for its launch to read (`sent_x`) before scoring without it.
const COMMAND_THROW_READ: u32 = 20;
// Held through the jump squat, for a full hop: its jump_squat_frame + 3 (6 for the 3 of every fighter but one), at least
// JUMP_HOLD_FRAMES. Kazuya's squat is 6: let go after 6 frames, he short hops (Switch 1, 2026-11-17).
const JUMP_HOLD_FRAMES: u32 = 6;

/// How many frames from the jump's press it's held, for a full hop: through the partner's squat (see JUMP_HOLD_FRAMES).
pub(super) fn jump_hold_frames() -> u32 {
    JUMP_HOLD_FRAMES.max(base_kit().jump_squat + 3)
}

/// The same for a fighter kind's kit, for the capture pass: the partner kit is only set when a rep begins.
pub(super) fn jump_hold_frames_of(kind: i32) -> u32 {
    JUMP_HOLD_FRAMES.max(kit_of(kind).and_then(|k| k.movement).map_or(0, |m| m.jump_squat) + 3)
}
// The forward air's late hit does 4%, its sweet spot 20%.
// Enough of the flight for the plan: its longest wait and the hop.
const PREDICT_FRAMES: usize = 150;
// A pass that hasn't connected this long after the stimulus has missed: the partner goes anyway.
const NO_PASS_FRAMES: u32 = 20;
// A hit that hasn't launched the opponent this long after contact gives nothing to plan on: the partner goes anyway.
const NO_LAUNCH_FRAMES: u32 = 30;
// With nothing to react to, the rep ends after this long.
const NO_STIMULUS_FRAMES: u32 = 240;
// After a hit, how long to wait to see which way the opponent went.
const SENT_WAIT_FRAMES: u32 = 30;
// After the move's last active frame (the forward air's 10th, the down air's 24th), room for the hit to show.
const ATTACK_DONE_AFTER: u32 = 3;
/// How close a dealt damage, unscaled, may come to a ground hit's range edge and count as in it (`ground_outcome`).
const DEALT_WITHIN: f32 = 0.01;
/// Frames between taps for a jab string's next part while it hasn't come out (`jab_string_press`).
const JAB_STRING_RETAP: u32 = 5;
/// Frames more a jab string's rep runs before its outcome (`ground_frame`).
const JAB_STRING_SLACK: u32 = 8;
const MAX_FRAMES: u32 = 420;
// At The Hit, a plan that says no is tried again this many frames later: the partner's AI may have moved it into reach.
const PLAN_EVERY: u32 = 3;
// The stick that turns it around: a harder one starts a dash (Switch: 127 did, 60 didn't, from standing and from a walk).
const TURN_STICK: i8 = 60;
/// A turn before a drop (2026-11-24, PC lane capture pt1, Captain Falcon, KIT_PLATFORM items 488-492): the stick back under the
/// dash's stick for one frame turns it round at once (TURN, facing flipped that frame), and the stick down from the next frame is a
/// crouch on the one after: the drop comes one frame later than from standing, whichever frame after the turn it's pressed on.
const DROP_TURN: u32 = 1;
// How far ahead the partner's fall is worked out, at most.
const MAX_FALL_FRAMES: usize = 120;
// A change in its vertical speed this close to gravity is free fall. Switch, 13.0.5: a jump's first five airborne frames are
// 1.15 off, and a double jump's first 2.05 off.
const FREE_FALL_TOLERANCE: f32 = 0.01;
// How long after a hit its AI stays stopped waiting for a launch, for hits that never launch: longer than the hitlag of a hit that does.
const HOLD_FOR_LAUNCH_FRAMES: u32 = 20;
// With fewer frames than this left to hit the target in, there's no return to wait for. The fastest return on the Switch took 11.
const MIN_RETURN_FRAMES: u32 = 11;
/// At The Hit: slower than this along x (units a frame), she counts as standing still. A walk is 0.3 or more.
const STANDING_SPEED: f32 = 0.05;
/// At The Hit: a special from the ground is planned from a walk up to this fast (her `walk_speed_max`, 0.914), slowing to a stop
/// (`specials::plan_best_moving`); not from a dash or a run, which no capture has had.
const SPECIAL_WALK_MAX: f32 = 0.92;
/// Her air brake across (`air_brake_x`): her fall ahead for a special (`specials::Aloft`) is with the stick let go.
const AIR_BRAKE_X: f32 = 0.006;
// Another fighter on the ground this close ahead stops a run: the two shove each other. Switch, 13.0.5: Zelda's dash fell from 1.958 to
// under 1 a frame within about 7.5 of Mario, and missed twice in 5 runs. A wider fighter reaches further, so this has room to spare.
const RUN_CLEARANCE: f32 = 10.0;
// Taken already in the air, the earliest airborne frame (counting the frame it's taken as 1) a double jump may show on: its AI
// may have held the jump button, so the first input is the button let go of, and the press comes after.
const DOUBLE_FROM_AIR: u32 = 4;
// The game's record of who last hit a fighter: P1 is 0 and a CPU 8. On the Switch it told 104 of P1's hits from 34 of the
// partner's AI, every one right.
const P1_ATTACKER_COLOR: i32 = 0;
// Nayru's Love: a rise in the target's damage under this is a multi-hit, not its last hit.
const NAYRU_MULTI_BELOW: f32 = 3.0;
// Farore's Wind: how far either side the floor is probed for, every this many units, by a ray this far above and below.
const FLOOR_REACH: f32 = 150.0;
const FLOOR_STEP: f32 = 5.0;
const FLOOR_PROBE: f32 = 6.0;

// Zelda's kit, read once from her kit file (one capture pass on the Switch): her jumps, her aerials' boxes and the moves worked out
// from them. What a pass doesn't measure (the jump squat, ground movement, the double jump's earliest frames and speed across, how
// an early attack cuts the hop's rise) is hers from `zelda.rs`.
static ZELDA_FILE_KIT: Lazy<FighterKit> = Lazy::new(|| {
    // Her ground attacks (milestone 3) from the game's files, after her captured aerials.
    let text = format!("{}{}", kit_file("zelda").unwrap_or_default(), ground_kit_file(17));
    FighterKit::parse(&text).expect("the partner's kit file reads")
});
/// Each other fighter kind's kit, read the first time it's asked for (None: no kit file, or one with no moves). Built in for Mario,
/// Kirby, Fox and Peach, or else on the SD card (`KIT_SD`), worked out from the game's files with their movement (`move` line).
static KITS: Mutex<BTreeMap<i32, Option<&'static FighterKit>>> = Mutex::new(BTreeMap::new());
/// The partner's kit while a rep runs (null: Zelda's), and the fighter kind it's for.
static PARTNER_KIT: AtomicPtr<FighterKit> = AtomicPtr::new(core::ptr::null_mut());
static PARTNER_KIND: AtomicI32 = AtomicI32::new(-1);

/// A fighter kind's kit, Zelda's from her captured file, any other's from its generated one.
fn kit_of(kind: i32) -> Option<&'static FighterKit> {
    if kind == *FIGHTER_KIND_ZELDA {
        let zelda: &'static FighterKit = &ZELDA_FILE_KIT;
        return Some(zelda);
    }
    let mut kits = KITS.lock().ok()?;
    *kits.entry(kind).or_insert_with(|| load_kit(kind))
}

// This lookup runs even during L+R+A with little main-thread stack left.
// Keep parsing and its temporaries out of both positive and negative cache hits,
// including in the release build with link-time optimization.
#[inline(never)]
fn load_kit(kind: i32) -> Option<&'static FighterKit> {
    let text = generated_kit_file(kind)
        .or_else(|| std::fs::read_to_string(format!("{}/{}.kit", KIT_SD, kind)).ok())?;
    let kit = FighterKit::parse(&text).ok()?;
    if kit.kind != kind || kit.hits.is_empty() {
        return None;
    }
    Some(Box::leak(Box::new(kit)))
}

/// From the fighter hook: reads a fighter's kit file the first time the fighter is seen (at the start of a match), so a rep doesn't
/// read the SD card in a frame it plans in.
pub unsafe fn warm_kit(boma: &mut BattleObjectModuleAccessor) {
    let _ = kit_of(app::utility::get_kind(boma));
}

/// Makes the partner's fighter kind's kit the one planned with. None: no kit for it. Some(true): it changed.
fn set_partner_kit(kind: i32) -> Option<bool> {
    if PARTNER_KIND.load(Relaxed) == kind {
        return Some(false);
    }
    let kit = kit_of(kind)?;
    PARTNER_KIT.store(kit as *const FighterKit as *mut FighterKit, Relaxed);
    PARTNER_KIND.store(kind, Relaxed);
    Some(true)
}

/// The kit planned with: the partner's, or Zelda's before any partner was seen.
fn partner_kit() -> &'static FighterKit {
    let p = PARTNER_KIT.load(Relaxed);
    if p.is_null() {
        &ZELDA_FILE_KIT
    } else {
        // Leaked or static: never freed.
        unsafe { &*p }
    }
}

/// Whether the partner is Zelda: her specials and her slingshot are hers only.
fn partner_is_zelda() -> bool {
    core::ptr::eq(partner_kit(), &*ZELDA_FILE_KIT)
}

/// No push modelled (`plan::Jostle` with no boxes).
const NO_JOSTLE: Jostle<'static> =
    Jostle { jump: &[], fall: &[], double: &[], attack: &[], jump_from: 0.0, speed_now: 0.0, way_now: 0.0, double_on: 0 };
/// What another fighter's kit file doesn't give: Zelda's (the double jump's earliest frames, the dash's timing, how a turn brakes,
/// the earliest attack frames). Its jostle boxes are set per plan (`Rep::jostle_kit`).
/// No walk table: a kit without one makes no walk plans (2026-11-20, a Codex review of milestone 3: Zelda's walk speeds stood in
/// for the fighter's own, a few units off at a 24-frame walk). Every kit of the sweep has its own `walk=`.
const OTHER_REST: Kit<'static> = Kit { jostle: NO_JOSTLE, walk: &[], ..ZELDA_KIT };

/// The partner's jostle boxes for a forward jump from the ground and its forward air: Zelda's tables, or another fighter's from its
/// kit file's `jostle` lines (none: no push modelled).
fn partner_jostle() -> Jostle<'static> {
    if partner_is_zelda() {
        return ZELDA_JOSTLE;
    }
    let k = partner_kit();
    Jostle {
        jump: k.jostle_table("jump_f"),
        fall: k.jostle_table("fall"),
        double: k.jostle_table("double_f"),
        attack: k.jostle_table("fair"),
        ..NO_JOSTLE
    }
}

/// The partner's jostle box on each frame of an aerial.
fn partner_attack_jostle(aerial: Aerial) -> &'static [[f32; 4]] {
    if partner_is_zelda() {
        attack_jostle(aerial)
    } else {
        partner_kit().jostle_table(aerial.name())
    }
}

/// The partner's jostle box table for the motion it's in, if it's a jump, a double jump or a fall (empty otherwise).
fn partner_air_jostle(motion: u64) -> &'static [[f32; 4]] {
    if partner_is_zelda() {
        return air_jostle_table(motion);
    }
    let k = partner_kit();
    [("jump_f", "jump_f"), ("jump_b", "jump_b"), ("jump_aerial_f", "double_f"), ("jump_aerial_b", "double_b"), ("fall", "fall"),
     ("fall_aerial", "fall_aerial")]
        .iter()
        .find(|(m, _)| hash40(m) == motion)
        .map_or(&[], |(_, t)| k.jostle_table(t))
}
// Before a rep's move is chosen.
const NO_MOVE: Move<'static> = Move { boxes: &[], wanted_from: 0.0, wanted_below: f32::MAX, sends: Sends::Ahead, root_up: &[], root_along: &[], holds: &[], chosen: &[], through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: false };
const NO_HIT: Hit = Hit {
    aerial: Aerial::Fair,
    sends: Sends::Ahead,
    tier: 0,
    tiers: 1,
    damage: (0.0, 0.0),
    wanted_from: 0.0,
    wanted_below: f32::MAX,
    dealt_clear: true,
    split: false,
    string: false,
};

/// The planner's kit from the partner's kit file, before the rep's move and jumps are set.
/// Zelda's jostle box table for the motion she's in, if it's a jump, a double jump or a fall (empty otherwise: no push modelled).
fn air_jostle_table(motion: u64) -> &'static [[f32; 4]] {
    if motion == hash40("jump_f") {
        &ZELDA_JOSTLE_JUMP_F
    } else if motion == hash40("jump_b") {
        &ZELDA_JOSTLE_JUMP_B
    } else if motion == hash40("jump_aerial_f") {
        &ZELDA_JOSTLE_DOUBLE_F
    } else if motion == hash40("jump_aerial_b") {
        &ZELDA_JOSTLE_DOUBLE_B
    } else if motion == hash40("fall") {
        &ZELDA_JOSTLE_FALL
    } else if motion == hash40("fall_aerial") {
        &ZELDA_JOSTLE_FALL_AERIAL
    } else {
        &[]
    }
}

/// A move against her speed smaller than this isn't a push (rounding).
const PUSH_SEEN: f32 = 0.02;

fn base_kit() -> Kit<'static> {
    let kit = partner_kit();
    if partner_is_zelda() {
        kit.kit(NO_MOVE, &ZELDA_KIT)
    } else {
        kit.kit(NO_MOVE, &OTHER_REST)
    }
}
const NO_COST: Cost = Cost { us: [0; 4], setup_us: 0, arcs: [0; 4], trials: [0; 4], skipped: [0; 4], checks: [0; 4], calls: 0, part_ticks: [0; 4], attack_ticks: [0; 3] };

/// One DI's flight, from the frame after the hit: the target where it was through the rest of the hitlag, then flying. Hitstun
/// left on the same frames, and the index it lands on.
#[derive(Clone)]
struct FanFlight {
    path: Vec<(f32, f32)>,
    stun: Vec<f32>,
    lands: Option<usize>,
}

/// The plan, if it reaches.
fn reaches(p: Option<Planned>) -> Option<Plan> {
    p.filter(|p| p.miss.is_none()).map(|p| p.plan)
}

/// Cloned whole for the head start's copy (`hs_send`): the search ahead of its frame reads a copy, never the rep the game thread
/// goes on with.
#[derive(Clone)]
struct Rep {
    stimulus: PartnerStimulus,
    reaction: u32,
    // Frames, all from the frame counter. `began` is the frame the rep started running.
    began: Option<u32>,
    move_start: Option<u32>,
    first_hitbox: Option<u32>,
    contact: Option<u32>,
    p1_x: f32,
    /// Pre-positioning (`preposition`): your move as it started (your fighter kind, which ground attack, facing, height,
    /// percent), each opponent as last seen before the hit, and the walk chosen, once tried.
    p1_kind: i32,
    p1_move: Option<GroundMove>,
    p1_lr: f32,
    p1_y: f32,
    p1_percent: f32,
    opps: [Option<Opp>; 8],
    prepos: Option<Prepos>,
    prepos_tried: bool,
    /// The walk chosen (turn, hold, way), for the log: kept after `prepos` ends at the launch.
    prepos_log: Option<(char, u32, f32)>,
    /// Pre-positioning was decided again at the hit (`prepos_at_hit`).
    pp_hit_done: bool,
    /// The early whole return (`early_return`) was tried before the hit, and at the hit; planned again once the launch was final
    /// while still on the ground (`early_replan`).
    early_pre_tried: bool,
    early_hit_tried: bool,
    early_replanned: bool,
    /// The early return taken only for its first movement (`early_return`: every DI's plan runs the same way, the jump left to the
    /// launch): planned again every frame from the launch on until a plan lands (`early_replan`).
    early_move_only: bool,
    /// The launch's final frame as `early_flights` predicted it before the hit.
    early_until: Option<u32>,
    /// What pre-positioning worked out, or why it didn't (the log's `pp=`).
    pp_note: String,
    target_x: f32,
    /// The frame `target_x` was read on.
    target_x_at: u32,
    /// How far the predicted flight has been moved across to where the target really was (`path`), for planning again in the air.
    path_shifted: f32,
    target_grounded: bool,
    // The first frame the target was on the ground after the pass launched it.
    target_landed_at: Option<u32>,
    // Who the pass hit, and each fighter's damage on the last frame.
    target: Option<i32>,
    damage: [Option<f32>; 4],
    target_was_launched: bool,
    // At The Hit: the partner is a CPU until `taken`, the frame the mod took it.
    watch: bool,
    // Whole Drill after the partner's own throw (Grab on Reset and Return both on, TAIGA-1-US-11): only your hit is the pass, as At
    // The Hit tells it (the attacker colour), not the throw's damage; a whiffed attack starts over.
    p1_only: bool,
    // The next return of an exchange that goes on (TAIGA-1-US-24): a pass of yours that whiffs doesn't end it (no blind jump); the
    // feeder ends it once the opponent is free (`feeder::CONTINUED_FREE_FRAMES`).
    continued: bool,
    partner: i32,
    taken: Option<u32>,
    // At The Hit: whether its AI is stopped, waiting for the return; the frames that started and ended; whether it's over for this
    // exchange; and its status when the hit connected.
    held: bool,
    held_at: Option<u32>,
    let_go_at: Option<u32>,
    hold_over: bool,
    status_at_hit: i32,
    // Frames it couldn't be taken after the launch was final, why, and its status when last checked.
    busy_frames: u32,
    busy_why: &'static str,
    status_decided: i32,
    // The plans tried, the frame the next may be, and why the last said no.
    tries: u32,
    // At The Hit: a whole second planning pass (fast falls, double jumps) found nothing at all this rep, so tries after it skip it.
    extra_found_none: bool,
    next_try: u32,
    refused: Option<Miss>,
    // Where the mod took it from: the speed along the ground or through the air, and the facing the plan was made for.
    start_vx: f32,
    taken_lr: f32,
    // Facing away when taken: how many frames the stick turns it around for, from the frame it was taken, and which way.
    turn_frames: u32,
    turn_stick: i8,
    // A run before the jump: the way it goes, and whether the stick stays on through the jump.
    run_way: f32,
    run_hold: bool,
    // Already in the air when taken: its own fall from there, as heights above where it was, in place of the hop.
    from_air: bool,
    air_hop: Vec<f32>,
    // A drop through the platform it stands on (docs/PARTNER_PLATFORMS.md): planned and played as a jump whose press is the stick
    // down, whose squat is the drop's ground frames (`DROP_SQUAT`) and whose hop is its fall to the floor below (`drop_fall`).
    drop: bool,
    drop_hop: Vec<f32>,
    // Whole Drill: whether this rep's floors and drop fall are read (`whole_drill_drop_ready`), once, from where it stands.
    wd_floors: bool,
    // The stage's floors (`stage_floors`; empty on a stage without platforms), the same less the platform a drop goes through, and
    // the full and short hop falling on past their takeoff height to the lowest floor (`plan::extend_fall`), for arcs that land
    // on a platform or leave one (`plan::land_on`).
    floors: Vec<(f32, f32, f32)>,
    floors_drop: Vec<(f32, f32, f32)>,
    hop_ext: Vec<f32>,
    short_ext: Vec<f32>,
    // At The Hit, a special from the air: her fall ahead as places (`specials::Aloft`), and that the special was taken from the air.
    air_path: Vec<(f32, f32)>,
    special_air: bool,
    // The jumps the Return Jump row allows. Once the jump is under way: whether it's a short hop, the airborne frame its double
    // jump shows on (0 for none yet) and the stick it had, and the heights it's following when they aren't the full hop's.
    jumps: Jumps,
    // The hit's Fast Fall (TAIGA-1-US-39: each hit of the Return Moves page has its own; it was the Partner tab's Fast Fall).
    fast_fall_use: PartnerFastFall,
    // The Return Move row, and the move this exchange plans with: the one it was taken for, or the last tried. `attack` is the
    // planner's move for it.
    moves: PartnerMove,
    chosen: Hit,
    attack: Move<'static>,
    short: bool,
    double_on: u32,
    double_stick: i8,
    // Its double jump was the back one (the stick against its facing as it was pressed): `plan::Kit::double_back`.
    double_back: bool,
    // The airborne frame its fast fall showed on, once pressed (0 before): from then `hop_table` has its heights.
    fast_fall_on: u32,
    hop_table: Vec<f32>,
    // Its vertical speed on the last frame, to tell free fall from a jump's rise.
    last_vy: f32,
    // Whether P1 is throwing, as of this frame.
    p1_throwing: bool,
    // Who the game says last hit the target, when the pass connected.
    attacker_color: i32,
    // The pass's launch was final on this frame; `path[i]` is where the flight puts the target on that frame + 1 + i.
    launch_final: Option<u32>,
    path: Vec<(f32, f32)>,
    // Hitstun left on the same frames, and the target's percent and weight when its launch was read.
    stun: Vec<f32>,
    // Its real hurtboxes on the same frames, where remembered for the animation it's in (`hurt`), and that animation.
    shapes: Vec<Option<Vec<Capsule>>>,
    // Its jostle box on the same frames, from its hurtbox file (the push between it and the partner: `plan::Jostle`).
    jostle: Vec<Option<[f32; 4]>>,
    // Zelda's jostle box table for the motion she's in when she plans in the air, and that motion's frame then.
    air_jostle: &'static [[f32; 4]],
    air_jostle_frame: f32,
    // Her position last frame, and the push she got coming into this frame (how far she moved against her speed) and which way:
    // what the plan starts the push from.
    push_x: Option<f32>,
    push_now: (f32, f32),
    // Where they came from: "file", "memory", or "" before the launch is final.
    shapes_from: &'static str,
    target_motion: u64,
    scratch: Vec<Capsule>,
    target_percent: f32,
    target_weight: f32,
    // Its gravity (air_accel_y): how a multi-hit's hold lets it fall between hits (`plan::Target::gravity`).
    target_gravity: f32,
    lands: Option<usize>,
    // The plan made at the launch, and the one being followed (made on `plan_frame`; the latest when airborne).
    first: Option<(Plan, Option<Miss>)>,
    plan: Option<Plan>,
    plan_miss: Option<Miss>,
    plan_frame: u32,
    blind: bool,
    planning: bool,
    start_x: f32,
    jump_frame: Option<u32>,
    // The stick last published, in world x: applied for the next frame.
    last_stick: i8,
    base_y: f32,
    last_x: f32,
    attack_frame: Option<u32>,
    // The first frame the partner was in its aerial: the attack's first frame, if it came out when planned.
    attack_seen: Option<u32>,
    // The partner's facing when an air special was pressed (TAIGA-1-US-31): a B-reverse's or wavebounce's stick is set from it.
    press_lr: f32,
    first_input: Option<u32>,
    replans: u32,
    /// Plans again in the air that missed and were left out (the plan under way kept).
    replans_missed: u32,
    /// A forced plan (`forced_plan`, test builds): no planning again in the air.
    forced_plan: bool,
    hit: Option<(u32, f32)>,
    stopped_since_hit: bool,
    sent_x: Option<f32>,
    sent_y: Option<f32>,
    /// The return's launch as the hit set it, read in its hitlag: before the DI and before the target meets the floor. A meteor
    /// on a target near the floor bounces it straight up within a frame or two of the hitlag, so `sent_x`/`sent_y` read then
    /// gave 140 of Captain Falcon's 141 down-air meteors on the PC as sending up (split test, 2026-11-19).
    hit_sent: Option<(f32, f32)>,
    predict_us: u32,
    plan_us: u32,
    replan_us: u32,
    // Where the slowest plan's time went, what was timed around it (the start's state, a fall from the air), and the slowest
    // replan's: for the drill log.
    plan_cost: Cost,
    plan_outside_us: u32,
    replan_cost: Cost,
    // The system clock (19.2 MHz, the frame timer's) when the slowest plan and replan started: to find their frames in the frame
    // timer's stream.
    plan_tick: u64,
    replan_tick: u64,
    // From the hit, before its DI shows: the frame it connected (`fan[k].path[i]` is on that frame + 1 + i) and the flight for each
    // stick of `DI_FAN`; the hitlag frames the game held on the hit, and the first frame out of it as seen; how many frames it checked
    // going straight away and the last check, a letter a DI (y: reaches, t: with less than the wanted margin, n: doesn't, -: not
    // checked); whether that's over; and the frame the partner's first input was applied before the DI showed (in the shadow build,
    // would have been).
    fan_hit: u32,
    fan: Vec<FanFlight>,
    // The target's hurtboxes and jostle boxes on the fan's frames, from its hurtbox file (its pose doesn't depend on the DI).
    fan_shapes: Vec<Option<Vec<Capsule>>>,
    fan_jostle: Vec<Option<[f32; 4]>>,
    hitlag_read: i64,
    hitlag_end: Option<u32>,
    fan_checks: u32,
    fan_last: [u8; 9],
    fan_decided: bool,
    early: Option<u32>,
    fan_us: u32,
    fan_plan_us: u32,
    // Once the launch is final: how far the nearest of the fan's flights is from the flight read then, 20 frames on, and which.
    fan_err20: f32,
    fan_di: i64,
    result: &'static str,
    // The Return Move row's special, if it chose one (not At The Hit), and its plan, made once.
    special: Option<Special>,
    special_plan: Option<SpecialPlan>,
    // Nayru's Love's multi-hits, or an aerial's holds (`Move::holds`), that landed before the last hit (`hit` is the last hit's),
    // and where the floor ran for Farore's Wind's plan.
    multi_hits: u32,
    // Frames the partner spent in hitlag since her aerial started: a multi-hit's holds put its last hit that much later.
    attack_stopped: u32,
    // A ground attack's or air special's motion frame on the frame before (`ground_frame`; an air special's in `on_partner_frame`): a frame it didn't
    // move on is hitlag.
    ground_last_mf: f32,
    // Its Return Move special was handed to its air version (`hand_to_air`): `sync_forced_special` leaves it so.
    handed_air: bool,
    // A grab return (`GroundMove::Grab`, `DashGrab`): the frame the partner first held the target, and the way the throw sent it in
    // world x (+1 / -1, from the throw's motion and the partner's facing; 0 before a throw).
    grabbed: Option<u32>,
    // A command grab special (TAIGA-1-US-7: Falcon Dive, Flame Choke ...): the frame the target was first held by it
    // (`is_held_target`). Its launch is a throw that comes after the catch's boxes, so the rep waits for it (`ground_frame`).
    target_held: Option<u32>,
    throw_dir: i8,
    // Where you were from the partner as the throw started (+1 / -1): the way a throw toward you goes. The target's place at the
    // rep's end can't tell: a strong throw (Bowser's, Wario's) carries it past you (PC lane gc1, 2026-11-24: 28 of Bowser's 48
    // grabs scored wrong_way, thrown toward you and landing beyond).
    throw_toward: i8,
    // A grab return's throw (TAIGA-1-US-46): the one the Throw Direction row asked for this rep (Smart: whichever of forward and back
    // goes toward you, as before), and the one that came out (from the throw's motion; empty before a throw).
    throw_want: PartnerThrow,
    thrown: PartnerThrow,
    // Grab's facing (TAIGA-1-US-9): the one asked for (+1 facing you, -1 facing away, 0 either: a test rep's forced grab), and the
    // one the partner had as it first held the target (0 before).
    grab_want: i8,
    grab_faced: i8,
    /// The jab string's parts pressed for so far (follow-through, `jab_string_press`): the last part pressed from.
    string_pressed: u32,
    /// Frames `jab_string_press` has run in a window (it taps on every other one), and each tap's part and the part's frame, for
    /// the log (`string_taps`).
    string_last_tap: u32,
    string_taps: Vec<(u32, u32)>,
    floor: (f32, f32),
    // Auto: how long planning its specials took.
    special_us: u32,
    // Zelda's specials' last search (Auto, or a Special she plays, TAIGA-1-US-41), for the log: why it gave no plan, or why it
    // wasn't made. Empty: none was due.
    special_search: String,
    // Its first search, and its closest (the most margin): a search runs every few frames, the last one after the target passed.
    special_first: String,
    special_best: String,
    special_best_margin: f32,
    special_searches: u32,
    // Auto took a special over an aerial that reached (`plan_best_over`): the aerial's plan is still `first`.
    over_air: bool,
    // The target's x on the frame a special's hit landed: which way it went, if its launch isn't read in time (Nayru's Love's last
    // hit, on the Switch: 0 of 60 read, while the target flew 27 toward you in 12 frames).
    hit_target_x: f32,
    // The target's FIGHTER_INSTANCE_WORK_ID_INT_SUCCEED_ATTACKER_ENTRY_ID (a bit per entry that hit it) on the last frame its damage
    // rose after the return's attack started.
    hit_attackers: i32,
    // The actual aerial frame at contact, before later hitlag advances the wall clock.
    hit_motion: Option<u32>,
    // Milestone 3: the Return Move row's ground attack, if it's one, and once taken (At The Hit) the hit it plans with and its plan.
    ground_move: Option<GroundMove>,
    ground_hit: Option<GroundHit>,
    ground_plan: Option<GroundPlan>,
    ground_us: u32,
    // The attack status the partner showed after the press (FIGHTER_STATUS_KIND_ATTACK .. ATTACK_HI4), and `attack_seen` its first
    // frame: that the input brought out the planned move, when planned.
    ground_status: i32,
    // Its motion on that frame (`ground_move_motion`): the angled forward tilts and smashes come out in their own.
    ground_motion: u64,
    // The menu's hit choice for the move planned with (`with_choice`): each chosen hit's name and damage, for the result. Empty:
    // Auto.
    choice: Vec<super::hit_choice::Chosen>,
    // Hits of the partner's on the target after its first (`hit`): a chosen hit that isn't its move's last landed alone only if
    // none followed (the user, 2026-11-20: a full neutral air was scored as the chosen "Hit 1").
    after_hits: u32,
    /// The Fast Fall row as read when a copy of the rep was made for the plan worker (`tc_send`): the worker doesn't read the menu.
    /// None on the rep itself, which reads it.
    ff_menu: Option<PartnerFastFall>,
    /// The two-calculation return (`two_calc`, TAIGA-1-US-21): the target's x on contact + 1, the flight predicted on contact + 2,
    /// whether a first-plan search was sent to the worker (and its job's number), and what happened, for the log.
    tc_x1: Option<f32>,
    tc_flight: Option<TcFlight>,
    tc_tried: bool,
    tc_job: Option<u64>,
    tc_note: String,
    /// The head start (TAIGA-1-US-21, `hs_send`): its job on the plan worker, whether one was tried this rep, and the inputs each of
    /// its searches read, as text (`early_key`, `pre_key`), to hold against the searches' own on their frame.
    hs_job: Option<u64>,
    hs_sent: bool,
    hs_key_pre: Option<String>,
    hs_key_g: Option<String>,
    /// TAIGA-1-US-42: where this rep's plans note what they compared your position and the run room against (`Track`, on a copy
    /// for the head start at the hit); None: nowhere.
    track: Option<std::sync::Arc<Track>>,
    /// The head start at the hit (`ah_send`): whether tried this rep, its job, E_hit's inputs as text without your position and the
    /// run rooms (`early_key_masked`), and those as gathered (your position; room, room back, room standing, room standing back).
    ah_sent: bool,
    ah_job: Option<u64>,
    ah_key: Option<String>,
    ah_you: f32,
    ah_rooms: [f32; 4],
    /// The target's x on contact + 1, for where its slide will end (`ah_send`).
    ah_x1: Option<f32>,
    /// The hitlag check made a frame ahead (`pc_send`), for the frame it's for.
    pc: Option<std::sync::Arc<PcAhead>>,
}

/// The flight predicted during the target's hitlag (the two-calculation return, `tc_predict`): `path[i]` on `lf` + 1 + i, as
/// `Rep::path` will be once the launch is final on `lf`.
#[derive(Clone)]
struct TcFlight {
    lf: u32,
    path: Vec<(f32, f32)>,
    stun: Vec<f32>,
    lands: Option<usize>,
    shapes: Vec<Option<Vec<Capsule>>>,
    jostle: Vec<Option<[f32; 4]>>,
    /// In an air damage status: in the air from the launch, so out of the partner's room to run then (`run_room`).
    airborne: bool,
}

impl Rep {
    const fn new() -> Rep {
        Rep {
            stimulus: PartnerStimulus::MOVE_START,
            reaction: 0,
            began: None,
            move_start: None,
            first_hitbox: None,
            contact: None,
            p1_x: 0.0,
            p1_kind: -1,
            p1_move: None,
            p1_lr: 1.0,
            p1_y: 0.0,
            p1_percent: 0.0,
            opps: [None; 8],
            prepos: None,
            prepos_tried: false,
            prepos_log: None,
            pp_hit_done: false,
            early_pre_tried: false,
            early_hit_tried: false,
            early_replanned: false,
            early_move_only: false,
            early_until: None,
            pp_note: String::new(),
            target_x: 0.0,
            target_x_at: 0,
            path_shifted: 0.0,
            target_grounded: true,
            target_landed_at: None,
            target: None,
            damage: [None; 4],
            target_was_launched: false,
            watch: false,
            p1_only: false,
            continued: false,
            partner: -1,
            taken: None,
            held: false,
            held_at: None,
            let_go_at: None,
            hold_over: false,
            status_at_hit: -1,
            busy_frames: 0,
            busy_why: "",
            status_decided: -1,
            tries: 0,
            extra_found_none: false,
            next_try: 0,
            refused: None,
            start_vx: 0.0,
            taken_lr: 0.0,
            turn_frames: 0,
            turn_stick: 0,
            run_way: 0.0,
            run_hold: false,
            from_air: false,
            air_hop: Vec::new(),
            drop: false,
            drop_hop: Vec::new(),
            wd_floors: false,
            floors: Vec::new(),
            floors_drop: Vec::new(),
            hop_ext: Vec::new(),
            short_ext: Vec::new(),
            air_path: Vec::new(),
            special_air: false,
            jumps: Jumps::Auto,
            fast_fall_use: PartnerFastFall::AUTO,
            moves: PartnerMove::AUTO,
            attack: NO_MOVE,
            chosen: NO_HIT,
            short: false,
            double_on: 0,
            double_stick: 0,
            double_back: false,
            fast_fall_on: 0,
            hop_table: Vec::new(),
            last_vy: 0.0,
            p1_throwing: false,
            attacker_color: -1,
            launch_final: None,
            path: Vec::new(),
            stun: Vec::new(),
            shapes: Vec::new(),
            jostle: Vec::new(),
            air_jostle: &[],
            air_jostle_frame: 0.0,
            push_x: None,
            push_now: (0.0, 0.0),
            shapes_from: "",
            target_motion: 0,
            scratch: Vec::new(),
            target_percent: 0.0,
            target_weight: 0.0,
            target_gravity: 0.0,
            lands: None,
            first: None,
            plan: None,
            plan_miss: None,
            plan_frame: 0,
            blind: false,
            planning: true,
            start_x: 0.0,
            jump_frame: None,
            last_stick: 0,
            base_y: 0.0,
            last_x: 0.0,
            attack_frame: None,
            attack_seen: None,
            press_lr: 0.0,
            first_input: None,
            replans: 0,
            replans_missed: 0,
            forced_plan: false,
            hit: None,
            stopped_since_hit: false,
            sent_x: None,
            sent_y: None,
            hit_sent: None,
            predict_us: 0,
            plan_us: 0,
            replan_us: 0,
            plan_cost: NO_COST,
            plan_outside_us: 0,
            replan_cost: NO_COST,
            plan_tick: 0,
            replan_tick: 0,
            fan_hit: 0,
            fan: Vec::new(),
            fan_shapes: Vec::new(),
            fan_jostle: Vec::new(),
            hitlag_read: -1,
            hitlag_end: None,
            fan_checks: 0,
            fan_last: [b'-'; 9],
            fan_decided: false,
            early: None,
            fan_us: 0,
            fan_plan_us: 0,
            fan_err20: -1.0,
            fan_di: -1,
            result: "",
            special: None,
            special_plan: None,
            multi_hits: 0,
            attack_stopped: 0,
            ground_last_mf: -1.0,
            handed_air: false,
            grabbed: None,
            target_held: None,
            throw_dir: 0,
            throw_toward: 0,
            throw_want: PartnerThrow::SMART,
            thrown: PartnerThrow::empty(),
            grab_want: 0,
            grab_faced: 0,
            string_pressed: 0,
            string_last_tap: 0,
            string_taps: Vec::new(),
            floor: (0.0, 0.0),
            special_us: 0,
            special_search: String::new(),
            special_first: String::new(),
            special_best: String::new(),
            special_best_margin: f32::MIN,
            special_searches: 0,
            over_air: false,
            hit_target_x: 0.0,
            hit_attackers: 0,
            hit_motion: None,
            ground_move: None,
            ground_hit: None,
            ground_plan: None,
            ground_us: 0,
            ground_status: -1,
            ground_motion: 0,
            choice: Vec::new(),
            after_hits: 0,
            ff_menu: None,
            tc_x1: None,
            tc_flight: None,
            tc_tried: false,
            tc_job: None,
            tc_note: String::new(),
            hs_job: None,
            hs_sent: false,
            hs_key_pre: None,
            hs_key_g: None,
            track: None,
            ah_sent: false,
            ah_job: None,
            ah_key: None,
            ah_you: 0.0,
            ah_rooms: [0.0; 4],
            ah_x1: None,
            pc: None,
        }
    }

    /// The stimulus frame S, if it's happened. When the chosen one never shows (a pass the mod doesn't count as an attack),
    /// contact stands in.
    fn stimulus_frame(&self) -> Option<u32> {
        let chosen = match self.stimulus {
            PartnerStimulus::FIRST_HITBOX => self.first_hitbox,
            PartnerStimulus::CONTACT => self.contact,
            _ => self.move_start,
        };
        chosen.or(self.contact)
    }

    fn gate(&self) -> Option<u32> {
        self.stimulus_frame().map(|s| s + self.reaction)
    }

    /// The kit it's returning with, and the jumps the Return Jump row allows. In a short hop, or once its double jump or fast fall
    /// is under way, the heights it's following replace the hop; already in the air when taken, its own fall does. Nothing cuts
    /// those short, after a double jump the attack comes after it, and once fast falling there's no other fast fall to plan.
    fn kit(&self) -> Kit<'_> {
        self.kit_as(self.drop)
    }

    /// `kit`, as a drop through the platform (`drop`) or not, whatever `self.drop` says; noting what its plans compare where the
    /// rep's `track` says.
    fn kit_as(&self, drop: bool) -> Kit<'_> {
        Kit { track: self.track.as_deref(), ..self.kit_as_untracked(drop) }
    }

    fn kit_as_untracked(&self, drop: bool) -> Kit<'_> {
        let kit = self.kit_plain();
        let kit = if self.floors.is_empty() {
            kit
        } else {
            // The hop itself (not a short hop's, double jump's or fast fall's heights, which `hop_table` has from these already).
            let plain = !(self.short || self.double_on > 0 || self.fast_fall_on > 0 || self.from_air);
            Kit {
                floors: if drop { &self.floors_drop } else { &self.floors },
                hop: if plain && !self.hop_ext.is_empty() { &self.hop_ext } else { kit.hop },
                short_hop: if self.short_ext.is_empty() { kit.short_hop } else { &self.short_ext },
                ..kit
            }
        };
        if !drop {
            return kit;
        }
        // A drop: the stick down on the "jump", in the air DROP_SQUAT frames later at the platform's height, falling from there. No
        // short hop, run or double jump planned with it yet; an aerial from its first airborne frame (pressed in PASS's ground frames,
        // it comes out then).
        let followed = self.double_on > 0 || self.fast_fall_on > 0;
        Kit {
            hop: if followed { &self.hop_table } else { &self.drop_hop },
            short_hop: &self.drop_hop,
            cut_rise: &[],
            jump_squat: DROP_SQUAT,
            first_attack: 1,
            short_first_attack: 1,
            allow: Jumps::Full,
            sling_room: 0.0,
            ..kit
        }
    }

    /// The frames from a jump's press to its first airborne frame: the jump squat, or a drop's ground frames.
    fn squat(&self) -> u32 {
        if self.drop {
            DROP_SQUAT
        } else {
            base_kit().jump_squat
        }
    }

    fn kit_plain(&self) -> Kit<'_> {
        let (allow, attack, base) = (self.jumps, self.attack, base_kit());
        // The hit's Fast Fall (TAIGA-1-US-39); the plan worker's copy carries it as `ff_menu` (TAIGA-1-US-21).
        let ff_row = self.ff_menu.unwrap_or(self.fast_fall_use);
        let fast_fall = if ff_row == PartnerFastFall::NO { FastFall::Never } else { FastFall::Auto };
        let base = Kit { fast_fall, ..base };
        let jostle = self.jostle_kit();
        if self.short || self.double_on > 0 || self.fast_fall_on > 0 {
            let first_attack = if self.from_air { 1 } else if self.short { base.short_first_attack } else { base.first_attack };
            let dive_speed = if self.fast_fall_on > 0 { 0.0 } else { base.dive_speed };
            Kit {
                hop: &self.hop_table,
                cut_rise: &[],
                first_attack: first_attack.max(self.double_on + 1),
                allow,
                attack,
                jostle,
                dive_speed,
                // After the double jump, an aerial's rise and Kazuya's rise speed come from it (`plan::DoubleAnim`).
                double_shown: self.double_on,
                double_back: self.double_back,
                ..base
            }
        } else if self.from_air {
            Kit { hop: &self.air_hop, cut_rise: &[], first_attack: 1, allow, attack, jostle, ..base }
        } else {
            Kit { allow, attack, jostle, ..base }
        }
    }

    /// Her jostle boxes for this plan (the push between her and the target, `plan::Jostle`): the chosen aerial's, and her jump's
    /// from the frame she leaves the ground; once her double jump has been pressed, its own from the frame it shows; planning in the
    /// air, the motion she was in then, from its frame then.
    fn jostle_kit(&self) -> Jostle<'static> {
        let (speed_now, way_now) = self.push_now;
        let jostle = partner_jostle();
        let base = Jostle { attack: partner_attack_jostle(self.chosen.aerial), speed_now, way_now, ..jostle };
        if self.double_on > 0 {
            Jostle { jump: jostle.double, jump_from: 1.0 - self.double_on as f32, ..base }
        } else if self.from_air {
            Jostle { jump: self.air_jostle, jump_from: self.air_jostle_frame, ..base }
        } else {
            base
        }
    }

    /// `set_hit`, with the move worked out already (`SearchIn::attacks`; None: work it out).
    fn set_hit_as(&mut self, hit: Hit, made: &Option<(Move<'static>, Vec<super::hit_choice::Chosen>)>) {
        match made {
            Some((attack, choice)) => {
                self.chosen = hit;
                self.attack = *attack;
                self.choice = choice.clone();
            }
            None => self.set_hit(hit),
        }
    }

    /// A copy of what `search_first` reads of the rep, with the flight predicted in the target's hitlag (`tc_flight`) as the flight
    /// and the Fast Fall row as read now: for the plan worker (`tc_send`).
    fn tc_snapshot(&self) -> Rep {
        let mut c = Rep::new();
        c.partner = self.partner;
        c.p1_x = self.p1_x;
        c.moves = self.moves;
        c.jumps = self.jumps;
        c.short = self.short;
        c.double_on = self.double_on;
        c.double_stick = self.double_stick;
        c.double_back = self.double_back;
        c.fast_fall_on = self.fast_fall_on;
        c.from_air = self.from_air;
        c.hop_table = self.hop_table.clone();
        c.air_hop = self.air_hop.clone();
        c.drop_hop = self.drop_hop.clone();
        c.floors = self.floors.clone();
        c.floors_drop = self.floors_drop.clone();
        c.hop_ext = self.hop_ext.clone();
        c.short_ext = self.short_ext.clone();
        c.push_now = self.push_now;
        c.air_jostle = self.air_jostle;
        c.air_jostle_frame = self.air_jostle_frame;
        c.chosen = self.chosen;
        c.attack = self.attack;
        c.choice = self.choice.clone();
        c.extra_found_none = self.extra_found_none;
        c.target_percent = self.target_percent;
        c.target_weight = self.target_weight;
        c.target_gravity = self.target_gravity;
        c.fast_fall_use = self.fast_fall_use;
        c.ff_menu = Some(self.ff_menu.unwrap_or(self.fast_fall_use));
        if let Some(f) = &self.tc_flight {
            c.launch_final = Some(f.lf);
            c.path = f.path.clone();
            c.stun = f.stun.clone();
            c.lands = f.lands;
            c.shapes = f.shapes.clone();
            c.jostle = f.jostle.clone();
        }
        c
    }

    /// `set_hit`, with the move worked out already (`made_for`): what `set_hit` would set.
    fn set_made(&mut self, hit: Hit, made: &MoveMade) {
        self.chosen = hit;
        self.attack = made.0;
        self.choice = made.1.clone();
    }

    /// Plans with this move from now on.
    fn set_hit(&mut self, hit: Hit) {
        let kit = partner_kit();
        self.chosen = hit;
        let (attack, choice) = air_with_choice(&hit);
        self.attack = attack;
        self.choice = choice;
    }

    /// The earliest airborne frame its double jump could show on, if it has one left (0 if not).
    unsafe fn double_from(&self, boma: &mut BattleObjectModuleAccessor) -> u32 {
        let jumps_left = WorkModule::get_int(boma, *FIGHTER_INSTANCE_WORK_ID_INT_JUMP_COUNT)
            < WorkModule::get_int(boma, *FIGHTER_INSTANCE_WORK_ID_INT_JUMP_COUNT_MAX);
        if self.double_on > 0 || !jumps_left {
            0
        } else if self.from_air {
            DOUBLE_FROM_AIR
        } else if self.short {
            base_kit().double_after_short
        } else {
            base_kit().double_after_full
        }
    }

    /// How many frames are left to hit the target in: until its hitstun ends or it lands.
    fn frames_left(&self, now: u32) -> u32 {
        let shift = self.launch_final.map_or(0, |f| now.saturating_sub(f) as usize);
        let in_stun = self.stun.iter().skip(shift).take_while(|left| **left > 0.0).count();
        let until_landing = self.lands.map_or(usize::MAX, |l| l.saturating_sub(shift));
        in_stun.min(until_landing) as u32
    }

    /// DI flight `k` from `now` on, as `target_from`: before the launch is final, with the hurtboxes from the target's file (none
    /// remembered ones: those are only for the flight it really takes).
    fn fan_target(&self, k: usize, now: u32) -> Target<'_> {
        let f = &self.fan[k];
        let shift = (now.saturating_sub(self.fan_hit) as usize).min(f.path.len());
        let (shapes, jostle) = (&self.fan_shapes[shift.min(self.fan_shapes.len())..], &self.fan_jostle[shift.min(self.fan_jostle.len())..]);
        Target {
            path: &f.path[shift..],
            lands: f.lands.map(|l| l.saturating_sub(shift)),
            you_x: self.p1_x,
            stun: &f.stun[shift..],
            percent: self.target_percent,
            weight: self.target_weight, gravity: self.target_gravity,
            shapes,
            hurt: DEFAULT_HURT,
            grow: 0.0,
            jostle,
        }
    }

    /// The predicted flight from `now` on: `target[i]` on now + 1 + i, and the index it lands on.
    /// The pre-positioning walk for the log: `turn:hold:way`, or `-`.
    fn prepos_note(&self) -> String {
        self.prepos_log.map_or("-".to_string(), |(mode, hold, way)| format!("{mode}:{hold}:{way}"))
    }

    fn target_from(&self, now: u32) -> Target<'_> {
        let shift = self.launch_final.map_or(0, |f| now.saturating_sub(f) as usize).min(self.path.len());
        Target {
            path: &self.path[shift..],
            lands: self.lands.map(|l| l.saturating_sub(shift)),
            you_x: self.p1_x,
            stun: &self.stun[shift.min(self.stun.len())..],
            percent: self.target_percent,
            weight: self.target_weight, gravity: self.target_gravity,
            shapes: &self.shapes[shift.min(self.shapes.len())..],
            hurt: DEFAULT_HURT,
            grow: 0.0,
            jostle: &self.jostle[shift.min(self.jostle.len())..],
        }
    }
}

static REP: Mutex<Rep> = Mutex::new(Rep::new());
// Off only in a test, to measure what predicting and planning cost: the partner then goes straight up at the gate.
static PLANNING: AtomicBool = AtomicBool::new(true);

pub fn set_planning(on: bool) {
    PLANNING.store(on, Relaxed);
}

/// Which throw a throw motion is (TAIGA-1-US-46): empty for any other motion.
fn throw_of_motion(motion: u64) -> PartnerThrow {
    match motion {
        m if m == hash40("throw_f") => PartnerThrow::FORWARD,
        m if m == hash40("throw_b") => PartnerThrow::BACK,
        m if m == hash40("throw_hi") => PartnerThrow::UP,
        m if m == hash40("throw_lw") => PartnerThrow::DOWN,
        _ => PartnerThrow::empty(),
    }
}

/// A throw as a grab return's notice names it.
fn throw_name(t: PartnerThrow) -> &'static str {
    match t {
        PartnerThrow::FORWARD => "forward",
        PartnerThrow::BACK => "back",
        PartnerThrow::UP => "up",
        PartnerThrow::DOWN => "down",
        _ => "no",
    }
}

fn pad(buttons: Buttons, stick_x: i8) -> MappedInputs {
    let mut input = MappedInputs::empty();
    input.buttons = buttons;
    input.lstick_x = stick_x;
    input
}

fn pad_xy(buttons: Buttons, stick_x: i8, stick_y: i8) -> MappedInputs {
    let mut input = pad(buttons, stick_x);
    input.lstick_y = stick_y;
    input
}

/// The system clock, 19.2 MHz: what the frame timer stamps each frame with.
fn system_tick() -> u64 {
    #[cfg(target_arch = "aarch64")]
    {
        let t: u64;
        unsafe { core::arch::asm!("mrs {}, cntpct_el0", out(reg) t) };
        t
    }
    #[cfg(not(target_arch = "aarch64"))]
    0
}

fn us_since(start: Instant) -> u32 {
    start.elapsed().as_micros().min(u32::MAX as u128) as u32
}

/// A pre-hit search's cost for its drill-log note (TAIGA-1-US-21, where their time goes), in microseconds:
/// `cost=` plans searched / their setup / the four parts of the passes' inner loop (building arcs, the jostle push, the reach map,
/// the attacks tried) / the rest of the passes / the search's time outside the planner (flights, kits, floors); then `work=` arcs,
/// attacks tried in full, attacks the reach map answered and robustness checks, summed over the passes; then `share=` the arcs taken
/// from the search's `ArcShare`, the arcs built, the reach maps taken and the reach maps made; then `attack=` the attacks part
/// split, in microseconds: attacks the reach map answered, attacks tried in full, robustness checks.
fn cost_note(c: &Cost, total_us: u32, share: [u32; 4]) -> String {
    let parts = c.part_us();
    let passes: u32 = c.us.iter().sum();
    let in_parts: u32 = parts.iter().sum();
    let [taken, built, maps_taken, maps_made] = share;
    let [answered, tried, checked] = c.attack_us();
    format!(
        "cost={}/{}/{}/{}/{}/{}/{}/{}:work={}/{}/{}/{}:share={taken}/{built}/{maps_taken}/{maps_made}:attack={answered}/{tried}/{checked}",
        c.calls,
        c.setup_us,
        parts[0],
        parts[1],
        parts[2],
        parts[3],
        passes.saturating_sub(in_parts),
        total_us.saturating_sub(passes + c.setup_us),
        c.arcs.iter().sum::<u32>(),
        c.trials.iter().sum::<u32>(),
        c.skipped.iter().sum::<u32>(),
        c.checks.iter().sum::<u32>()
    )
}

fn opt(v: Option<u32>) -> i64 {
    v.map_or(-1, |v| v as i64)
}

/// Whether a status is an attack, for Move Start: the ground and air attacks, specials and throws.
/// An opponent as last seen before your hit: where, its percent, whether on the ground, and its values for a launch.
#[derive(Clone, Copy)]
struct Opp {
    x: f32,
    y: f32,
    percent: f32,
    grounded: bool,
    t: KbTarget,
}

/// The movement chosen before the launch (`preposition`, `prepos_at_hit`): from `start`, a turn first (`turn`, toward `way`) then
/// `hold` frames of walking along `way`; or (`dash`) `hold` frames of full stick along `way`, a dash or a dash back against the
/// facing. Played until the launch is final (`until`).
#[derive(Clone, Copy)]
struct Prepos {
    start: u32,
    way: f32,
    turn: bool,
    dash: bool,
    hold: u32,
    until: u32,
}

impl Prepos {
    /// Its stick is let go by `now`: the partner stands, or slides to a stand.
    fn done(&self, now: u32) -> bool {
        now >= self.start + self.hold + if self.turn { PREPOS_TURN } else { 0 }
    }
}

/// A place to wait for the launch in: how the partner gets there, and how it is there at the launch.
#[derive(Clone, Copy, Debug)]
struct PreCand {
    turn: bool,
    dash: bool,
    hold: u32,
    x: f32,
    vx: f32,
    facing: f32,
}

/// Frames of stick a standing or walking partner turns around in (`frames_to_turn`).
const PREPOS_TURN: u32 = 2;
/// Moved only when a place's surest plan beats waiting where it is by this much margin.
const PREPOS_GAIN: f32 = 0.2;
/// A move that wasn't followed by your hit (a whiff) lets the partner go this many frames after the launch it waited for.
const PREPOS_GIVE_UP: u32 = 10;
/// The walks and dashes tried (frames of stick), each way: few, for the planning's cost (each place is planned as the launch frame
/// would be; 21 places took the PC's recomp 6.7 s on one frame, hc13, 2026-11-21).
const PREPOS_WALKS: [u32; 3] = [4, 8, 14];
const PREPOS_DASHES: [u32; 3] = [1, 5, 9];

/// Your ground attack, by your status as it starts (`on_p1_frame`).
fn p1_ground_move(status: i32) -> Option<GroundMove> {
    Some(if status == *FIGHTER_STATUS_KIND_ATTACK {
        GroundMove::Jab
    } else if status == *FIGHTER_STATUS_KIND_ATTACK_DASH {
        GroundMove::DashAttack
    } else if status == *FIGHTER_STATUS_KIND_ATTACK_S3 {
        GroundMove::Ftilt
    } else if status == *FIGHTER_STATUS_KIND_ATTACK_HI3 {
        GroundMove::Utilt
    } else if status == *FIGHTER_STATUS_KIND_ATTACK_LW3 {
        GroundMove::Dtilt
    } else if status == *FIGHTER_STATUS_KIND_ATTACK_S4_START || status == *FIGHTER_STATUS_KIND_ATTACK_S4 {
        GroundMove::Fsmash
    } else if status == *FIGHTER_STATUS_KIND_ATTACK_HI4_START || status == *FIGHTER_STATUS_KIND_ATTACK_HI4 {
        GroundMove::Usmash
    } else if status == *FIGHTER_STATUS_KIND_ATTACK_LW4_START || status == *FIGHTER_STATUS_KIND_ATTACK_LW4 {
        GroundMove::Dsmash
    } else {
        return None;
    })
}

/// The places the partner can wait for the launch in, `n` frames from now, standing at `x` facing `lr`: where it is; turned round;
/// walked either way (`plan::ground_walk_path`, a turn first the other way); dashed either way (a dash back the other way,
/// `plan::ground_path`), only where the dash is over and it stands by the launch (a return can't start from a dash or a run).
fn prepos_cands(kit: &Kit, x: f32, lr: f32, n: u32) -> Vec<PreCand> {
    let mut c = vec![
        PreCand { turn: false, dash: false, hold: 0, x, vx: 0.0, facing: lr },
        PreCand { turn: true, dash: false, hold: 0, x, vx: 0.0, facing: -lr },
    ];
    for hold in PREPOS_WALKS.iter().copied().filter(|&h| h < n) {
        if let Some(e) = ground_walk_path(kit, x, lr, hold, n).last() {
            c.push(PreCand { turn: false, dash: false, hold, x: e.x, vx: lr * e.speed, facing: lr });
        }
        if n > PREPOS_TURN + hold {
            if let Some(e) = ground_walk_path(kit, x, -lr, hold, n - PREPOS_TURN).last() {
                c.push(PreCand { turn: true, dash: false, hold, x: e.x, vx: -lr * e.speed, facing: -lr });
            }
        }
    }
    for hold in PREPOS_DASHES.iter().copied().filter(|&h| h < n) {
        for (way, back) in [(lr, false), (-lr, true)] {
            if let Some(e) = ground_path(kit, x, way, back, hold, n).last() {
                if matches!(e.state, Ground::Wait | Ground::Stopped) {
                    c.push(PreCand { turn: false, dash: true, hold, x: e.x, vx: way * e.speed, facing: way });
                }
            }
        }
    }
    c
}

/// A move as the search plans with it (`Rep::set_hit`'s attack and the hit-choice menu's choices), worked out on the game thread
/// when the search's inputs are gathered (TAIGA-1-US-21): the search itself (`early_compute`, `prepos_pick_with`) only assigns it,
/// so on the plan worker it reads no menu.
type MoveMade = (Move<'static>, Vec<super::hit_choice::Chosen>);

/// Each option's move (`air_with_choice`), in the options' order.
fn made_for(options: &[(Hit, bool)]) -> Vec<MoveMade> {
    options.iter().map(|(hit, _)| air_with_choice(hit)).collect()
}

/// What scoring the places (`prepos_pick_with`) reads of the game, gathered first so the scoring reads none (TAIGA-1-US-21, the head
/// start): from each place, the room to run toward its facing and away (`run_room` as standing), and where it stands on a platform
/// it can drop through, the drop's fall (`drop_fall`).
#[derive(Clone, Debug)]
struct PickIn {
    rooms: Vec<[f32; 2]>,
    drop_hops: Vec<Option<Vec<f32>>>,
}

unsafe fn pick_gather(r: &Rep, boma: &mut BattleObjectModuleAccessor, cands: &[PreCand], y: f32, platform: Option<(f32, f32)>) -> PickIn {
    let wait = *FIGHTER_STATUS_KIND_WAIT;
    let mut pick = PickIn { rooms: Vec::with_capacity(cands.len()), drop_hops: Vec::with_capacity(cands.len()) };
    for c in cands {
        pick.rooms.push([run_room(r.partner, c.x, c.facing, wait), run_room(r.partner, c.x, -c.facing, wait)]);
        let first = c.hold == 0 && !c.turn && !c.dash;
        let on = first && platform.map_or(false, |(x0, x1)| c.x >= x0 && c.x <= x1);
        pick.drop_hops.push(if on { Some(drop_fall(boma, c.x, y)) } else { None });
    }
    pick
}

/// What scoring the places found: the score where it is and the best other place, the note on the plan where it is (`stay_plan`),
/// and what it leaves on the rep (the last move set, the drop's fall), for a search made on a copy (the head start).
#[derive(Clone, Debug)]
struct PickOut {
    stay: Option<f32>,
    chosen: Option<(PreCand, f32)>,
    stay_note: Option<String>,
    last_hit: Option<(Hit, usize)>,
    drop_hop: Option<Vec<f32>>,
}

/// Each place planned from as the launch frame would plan it, on the rep (`prepos_pick_with`) with the game's part read first
/// (`pick_gather`). Where it is, and the best of the rest.
unsafe fn prepos_pick(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, options: &[(Hit, bool)], cands: &[PreCand], y: f32, target: &Target,
                      platform: Option<(f32, f32)>, cost: &mut Cost) -> (Option<f32>, Option<(PreCand, f32)>) {
    let pick = pick_gather(r, boma, cands, y, platform);
    let made = made_for(options);
    let out = prepos_pick_with(r, options, &made, cands, y, target, platform, &pick, cost);
    if let Some(note) = out.stay_note {
        r.pp_note = format!("{}{}{note}", r.pp_note, if r.pp_note.is_empty() { "" } else { "|" });
    }
    (out.stay, out.chosen)
}

/// Each place planned from as the launch frame would plan it (`options`: the row's moves and whether each turns; `made`: their
/// moves): the surest chosen hit there. Reads nothing of the game: what it needs of it is in `pick`.
#[allow(clippy::too_many_arguments)]
fn prepos_pick_with(rr: &mut Rep, options: &[(Hit, bool)], made: &[MoveMade], cands: &[PreCand], y: f32, target: &Target, platform: Option<(f32, f32)>,
                    pick: &PickIn, cost: &mut Cost) -> PickOut {
    let mode = *PAR_MODE;
    if mode == PAR_OFF || rr.drop {
        return prepos_pick_run(rr, options, made, cands, y, target, platform, pick, cost, None);
    }
    let timer = Instant::now();
    let memo = pick_memo(rr, options, made, cands, y, target, platform, pick);
    let memo_us = us_since(timer);
    if mode == PAR_LIVE {
        return prepos_pick_run(rr, options, made, cands, y, target, platform, pick, cost, Some(&memo));
    }
    // Shadow: the search with the plans made ahead, on a copy, then as it was; the answers and work compared.
    let (mut copy, mut copy_cost) = (rr.clone(), *cost);
    let timer = Instant::now();
    let par = prepos_pick_run(&mut copy, options, made, cands, y, target, platform, pick, &mut copy_cost, Some(&memo));
    let par_us = us_since(timer);
    let timer = Instant::now();
    let seq = prepos_pick_run(rr, options, made, cands, y, target, platform, pick, cost, None);
    let seq_us = us_since(timer);
    let same = format!("{par:?}") == format!("{seq:?}") && work_of(&copy_cost) == work_of(cost) && copy.drop_hop == rr.drop_hop;
    par_log(format!("PS pick same={} tasks={} seq_us={seq_us} memo_us={memo_us} replay_us={par_us} helped={}", same as u8, memo.plain.len() + memo.drop.len(),
                    super::plan_pool::stats().1));
    seq
}

/// TAIGA-1-US-42: a search's plans made ahead on the helper threads (`plan_pool`), each a task of its own, and then taken by the
/// search in its own order instead of planning there. Planning reads only its inputs (the kit, where it starts, the flight), so the
/// search makes the same plans in the same order, adds the same work and gives the same answer. Test builds:
/// `partner/parallel.txt` says off, shadow (both ways each search, compared in `PS` lines) or live; other builds: live since
/// Playtest Build 5 (TAIGA-1-US-54, the user, 2026-11-29: on for the playtest; the cast check had every plan the same both ways).
const PAR_OFF: u8 = 0;
#[cfg_attr(not(feature = "partner_test"), allow(dead_code))]
const PAR_SHADOW: u8 = 1;
const PAR_LIVE: u8 = 2;
static PAR_MODE: Lazy<u8> = Lazy::new(|| {
    #[cfg(feature = "partner_test")]
    {
        match std::fs::read_to_string("sd:/ultimate/TrainingModpack/partner/parallel.txt").unwrap_or_default().trim() {
            "shadow" => PAR_SHADOW,
            "live" => PAR_LIVE,
            _ => PAR_OFF,
        }
    }
    #[cfg(not(feature = "partner_test"))]
    {
        PAR_LIVE
    }
});

fn par_log(line: String) {
    #[cfg(feature = "partner_test")]
    rep::note_early(line);
    #[cfg(not(feature = "partner_test"))]
    let _ = line;
}

/// A cost's counts (not its times): what has to be the same however the search was run.
fn work_of(c: &Cost) -> ([u32; 4], [u32; 4], [u32; 4], [u32; 4], u32) {
    (c.arcs, c.trials, c.skipped, c.checks, c.calls)
}

/// One task's plan and what it cost.
type Made1 = (Option<Planned>, Cost);

/// The pre-positioning search's plans, made ahead (`pick_memo`): for each place `i` and option `k` the plan from there
/// (`plain[i * n + k]`), and for the places where a drop is scored, the drop's (`drop`, by (i, k)).
struct PickMemo {
    n: usize,
    plain: Vec<Made1>,
    drop: Vec<((usize, usize), Made1)>,
}

impl PickMemo {
    fn plain(&self, i: usize, k: usize) -> Option<Made1> {
        self.plain.get(i * self.n + k).copied()
    }
    fn drop(&self, i: usize, k: usize) -> Option<Made1> {
        self.drop.iter().find(|(ik, _)| *ik == (i, k)).map(|(_, m)| *m)
    }
}

/// Every plan `prepos_pick_run` makes, made on the helpers: each option's kit from a copy of the rep with that option's move set
/// (`set_made`, which only assigns), each drop's with its place's fall, as the search sets them. Only for a rep not already set to
/// drop (`prepos_pick_with`): then nothing a plan reads depends on the places before it.
#[allow(clippy::too_many_arguments)]
fn pick_memo(rr: &Rep, options: &[(Hit, bool)], made: &[MoveMade], cands: &[PreCand], y: f32, target: &Target, platform: Option<(f32, f32)>,
             pick: &PickIn) -> PickMemo {
    let n = options.len();
    let reps: Vec<Rep> = options
        .iter()
        .enumerate()
        .map(|(k, &(hit, _))| {
            let mut r = rr.clone();
            r.set_made(hit, &made[k]);
            r
        })
        .collect();
    let drops: Vec<(usize, usize)> = cands
        .iter()
        .enumerate()
        .filter(|(_, c)| c.hold == 0 && !c.turn && !c.dash && platform.map_or(false, |(x0, x1)| c.x >= x0 && c.x <= x1))
        .flat_map(|(i, _)| (0..n).map(move |k| (i, k)))
        .collect();
    let drop_reps: Vec<Rep> = drops
        .iter()
        .map(|&(i, k)| {
            let mut r = reps[k].clone();
            r.drop_hop = pick.drop_hops[i].clone().unwrap_or_default();
            r.drop = true;
            r
        })
        .collect();
    let kits: Vec<Kit> = reps.iter().map(|r| r.kit()).collect();
    let drop_kits: Vec<Kit> = drop_reps.iter().map(|r| r.kit()).collect();
    let plain_n = cands.len() * n;
    let total = plain_n + drops.len();
    let slots: Vec<Mutex<Option<Made1>>> = (0..total).map(|_| Mutex::new(None)).collect();
    super::plan_pool::run(total, &|t| {
        let mut c = NO_COST;
        let p = if t < plain_n {
            let (i, k) = (t / n, t % n);
            let (cand, turns) = (&cands[i], options[k].1);
            let turn_here = if turns { PREPOS_TURN } else { 0 };
            let f = if turns { -cand.facing } else { cand.facing };
            let from = Partner::Moving { x: cand.x, y, vx: cand.vx, turning: turn_here > 0, run_room: pick.rooms[i][turns as usize] };
            plan_steps(&kits[k], from, f, target, turn_here + 1, &PLAIN_STEPS, &mut c)
        } else {
            let d = t - plain_n;
            let (i, k) = drops[d];
            let (cand, turns) = (&cands[i], options[k].1);
            let f = if turns { -cand.facing } else { cand.facing };
            plan_steps(&drop_kits[d], Partner::Standing { x: cand.x, y }, f, target, if turns { DROP_TURN + 1 } else { 1 }, &[Step::Full], &mut c)
        };
        if let Ok(mut slot) = slots[t].lock() {
            *slot = Some((p, c));
        }
    });
    let mut got = slots.into_iter().map(|m| m.into_inner().ok().flatten());
    let plain: Vec<Made1> = (&mut got).take(plain_n).map(|m| m.expect("every task ran")).collect();
    let drop = drops.into_iter().zip(got).map(|(ik, m)| (ik, m.expect("every task ran"))).collect();
    PickMemo { n, plain, drop }
}

/// `prepos_pick_with`'s search; with `memo`, each plan taken from it (`pick_memo`) instead of made here.
#[allow(clippy::too_many_arguments)]
fn prepos_pick_run(rr: &mut Rep, options: &[(Hit, bool)], made: &[MoveMade], cands: &[PreCand], y: f32, target: &Target, platform: Option<(f32, f32)>,
                   pick: &PickIn, cost: &mut Cost, memo: Option<&PickMemo>) -> PickOut {
    let stay_plan: core::cell::Cell<Option<(bool, Plan)>> = core::cell::Cell::new(None);
    let mut last_hit: Option<(Hit, usize)> = None;
    let mut drop_hop: Option<Vec<f32>> = None;
    let mut score = |rr: &mut Rep, i: usize, c: &PreCand| -> Option<f32> {
        let mut best: Option<f32> = None;
        let first = c.hold == 0 && !c.turn && !c.dash;
        for (k, &(hit, turns)) in options.iter().enumerate() {
            rr.set_made(hit, &made[k]);
            last_hit = Some((hit, k));
            let p = match memo.and_then(|m| m.plain(i, k)) {
                Some((p, c)) => {
                    cost.add(&c);
                    p
                }
                None => {
                    let kit = rr.kit();
                    let turn_here = if turns { PREPOS_TURN } else { 0 };
                    let f = if turns { -c.facing } else { c.facing };
                    let room = pick.rooms[i][turns as usize];
                    let from = Partner::Moving { x: c.x, y, vx: c.vx, turning: turn_here > 0, run_room: room };
                    plan_steps(&kit, from, f, target, turn_here + 1, &PLAIN_STEPS, &mut *cost)
                }
            };
            if let Some(m) = p.filter(|p| p.miss.is_none()).map(|p| p.plan.margin) {
                if first && best.map_or(true, |b| m > b) {
                    stay_plan.set(p.map(|p| (turns, p.plan)));
                }
                best = Some(best.map_or(m, |b: f32| b.max(m)));
            }
        }
        // On a platform: the same moves as a drop through it from this place (2026-11-24, the user: "platform movement is a staple
        // of lining up attacks"). Only where it stands now: a partner still turning, walking or braking at the launch can't drop
        // (`can_drop`), so a drop scored for a place it moves to wasn't the return it got (PC lane edC, 2026-11-24: a turn in place
        // two frames before the launch, then no plan). Scored here, a good drop keeps the partner where it is.
        if first && platform.map_or(false, |(x0, x1)| c.x >= x0 && c.x <= x1) {
            rr.drop_hop = pick.drop_hops[i].clone().unwrap_or_default();
            drop_hop = Some(rr.drop_hop.clone());
            for (k, &(hit, turns)) in options.iter().enumerate() {
                rr.set_made(hit, &made[k]);
                last_hit = Some((hit, k));
                rr.drop = true;
                let p = match memo.and_then(|m| m.drop(i, k)) {
                    Some((p, c)) => {
                        cost.add(&c);
                        p
                    }
                    None => {
                        let kit = rr.kit();
                        let f = if turns { -c.facing } else { c.facing };
                        plan_steps(&kit, Partner::Standing { x: c.x, y }, f, target, if turns { DROP_TURN + 1 } else { 1 }, &[Step::Full], &mut *cost)
                    }
                };
                rr.drop = false;
                if let Some(m) = p.filter(|p| p.miss.is_none()).map(|p| p.plan.margin) {
                    best = Some(best.map_or(m, |b: f32| b.max(m)));
                }
            }
        }
        best
    };
    let stay = score(rr, 0, &cands[0]);
    let stay_note = stay_plan.get().map(|(turns, p)| {
        format!(
            "stay_plan:turn={}:{},{},{},{},{},{},{},{},{}",
            turns as u8,
            p.jump_on,
            p.run,
            p.short as u8,
            p.double_on,
            p.fast_fall_on,
            p.stick,
            p.attack_on,
            p.hit_on,
            p.hit_frame
        )
    });
    let mut chosen: Option<(PreCand, f32)> = None;
    for (i, c) in cands.iter().enumerate().skip(1) {
        if let Some(m) = score(rr, i, c) {
            if chosen.map_or(true, |(_, b)| m > b) {
                chosen = Some((*c, m));
            }
        }
    }
    PickOut { stay, chosen, stay_note, last_hit, drop_hop }
}

/// Takes the chosen place if it beats waiting where it is (`PREPOS_GAIN`), and notes either way. `tag`: which decision.
#[allow(clippy::too_many_arguments)]
fn prepos_take(r: &mut Rep, now: u32, until: u32, stay: Option<f32>, chosen: Option<(PreCand, f32)>, n_cands: usize, took: u32, tag: &str, more: String,
               cost: &Cost, share: [u32; 4]) {
    let note = format!(
        "{tag}:f={now}:until={until}:{more}:stay={}:best={}:cands={n_cands}:us={took}:{}",
        stay.map_or("none".to_string(), |m| format!("{m:.2}")),
        chosen.map_or("none".to_string(), |(c, m)| format!("{}/{}/{}/{}/{:.2}", c.turn as u8, c.dash as u8, c.hold, c.facing, m)),
        cost_note(cost, took, share),
    );
    r.pp_note = if r.pp_note.is_empty() { note } else { format!("{}|{note}", r.pp_note) };
    let Some((c, m)) = chosen else { return };
    if stay.map_or(false, |s| m < s + PREPOS_GAIN) {
        return;
    }
    r.prepos = Some(Prepos { start: now, way: c.facing, turn: c.turn, dash: c.dash, hold: c.hold, until });
    r.prepos_log = Some((if c.dash { 'd' } else if c.turn { 't' } else { 'w' }, c.hold, c.facing));
    prepos_input(r, now);
}

/// The row's moves (`choices`), if a hit is chosen for any of them in the menu.
fn prepos_options(r: &Rep, x: f32, lr: f32) -> Option<Vec<(Hit, bool)>> {
    let away = (r.p1_x - x) * lr <= 0.0;
    let options: Vec<(Hit, bool)> = choices(r.moves, away).into_iter().flatten().copied().collect();
    let kind = PARTNER_KIND.load(Relaxed);
    options.iter().any(|(h, _)| super::hit_choice::chosen_boxes(kind, HitMove::Air(h.aerial)).is_some()).then_some(options)
}

/// The platform the partner stands on, as (x0, x1) kept `PLATFORM_EDGE` off its edges, if it stands on one it can drop through
/// (`can_drop`'s test without the speed) and the rep allows a full hop. `r.floors` must be this takeoff's (`set_floors`).
const PLATFORM_EDGE: f32 = 2.0;
unsafe fn on_platform(r: &Rep, boma: &mut BattleObjectModuleAccessor, x: f32, y: f32) -> Option<(f32, f32)> {
    if r.jumps == Jumps::Short || r.jumps == Jumps::Double || StatusModule::situation_kind(boma) != *SITUATION_KIND_GROUND
        || !GroundModule::is_passable_ground(boma)
    {
        return None;
    }
    r.floors
        .iter()
        .find(|&&(fy, x0, x1)| (fy - y).abs() < 0.1 && x >= x0 - 1.0 && x <= x1 + 1.0)
        .map(|&(_, x0, x1)| (x0 + PLATFORM_EDGE, x1 - PLATFORM_EDGE))
}

/// Whether the partner can move to a place now: on the ground, standing or walking.
unsafe fn prepos_free(boma: &mut BattleObjectModuleAccessor, status: i32) -> bool {
    StatusModule::situation_kind(boma) == *SITUATION_KIND_GROUND && (status == *FIGHTER_STATUS_KIND_WAIT || status == *FIGHTER_STATUS_KIND_WALK)
}

/// Pre-positioning (2026-11-21, the user: a real player "preemptively position[s] to give the best chances of connecting the
/// desired followup", "could have preemptively started dashing back as soon as they saw the first frame of fsmash"): from your
/// move's start plus the partner's reaction (`Rep::gate`), with a hit chosen in the menu, the launch your ground attack will give
/// is worked out before it connects (`prepos::predict_hit`: which box reaches the opponent in front of you, its knockback at its
/// percent and weight, the hitlag), and its flight predicted. Each place the partner can wait in by the launch (`prepos_cands`) is
/// planned from as the launch frame would plan it, and the surest is moved to (`prepos_take`). At the hit it's decided again on
/// the launch the game holds (`prepos_at_hit`). Once the launch is final the return is planned as before, from where it got to.
unsafe fn preposition(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, lr: f32, status: i32) {
    let Some(gate) = r.gate() else { return };
    if now + 1 < gate {
        return;
    }
    r.prepos_tried = true;
    let timer = Instant::now();
    let p = match pre_gather(r, boma, now, x, lr, status) {
        Ok(p) => p,
        Err(note) => {
            if let Some(note) = note {
                r.pp_note = note;
            }
            return;
        }
    };
    let ahead = hs_g_take(r, now, &p);
    if let Some(part) = ahead.as_ref().filter(|_| *HS_MODE == HS_LIVE) {
        let (out, cost) = part.out.clone();
        pre_leave(r, &p, &out);
        pre_finish(r, now, &p, out, &cost, us_since(timer), part.share, ":hs=live");
        return;
    }
    let share = ArcShare::begin();
    let mut cost = NO_COST;
    let out = pre_compute(r, &p, &mut cost);
    let stats = share.stats();
    hs_g_check(r, now, ahead, &out, &cost);
    pre_finish(r, now, &p, out, &cost, us_since(timer), stats, "");
}

/// What pre-positioning (`preposition`) reads, gathered (`pre_gather`) on its frame, or ahead of it for the plan worker (`hs_send`):
/// the flight your ground attack will give, the places to wait in, the game's part of scoring them (`PickIn`) and the options'
/// moves. With the kits the moves are planned with, everything its search (`pre_compute`) reads (`pre_key`).
#[derive(Clone, Debug)]
struct PreIn {
    now: u32,
    until: u32,
    options: Vec<(Hit, bool)>,
    made: Vec<MoveMade>,
    path: Vec<(f32, f32)>,
    stun: Vec<f32>,
    lands: Option<usize>,
    you_x: f32,
    percent: f32,
    weight: f32,
    gravity: f32,
    y: f32,
    platform: Option<(f32, f32)>,
    cands: Vec<PreCand>,
    pick: PickIn,
    more: String,
}

/// Pre-positioning's inputs for frame `now`, read from the game and the rep (`rr`: the rep, or a copy of it). Err: no search, with
/// the note it leaves (it replaces the rep's), if any.
unsafe fn pre_gather(rr: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, lr: f32, status: i32) -> Result<PreIn, Option<String>> {
    let (Some(start), Some(mv)) = (rr.move_start, rr.p1_move) else {
        return Err(Some("g:not_ground_attack".to_string()));
    };
    if !prepos_free(boma, status) {
        return Err(Some(format!("g:status_{status}")));
    }
    let Some(options) = prepos_options(rr, x, lr) else {
        return Err(Some("g:no_choice".to_string()));
    };
    let Some(p1_kit) = kit_of(rr.p1_kind) else {
        return Err(Some("g:no_p1_kit".to_string()));
    };
    let (p1_x, p1_lr) = (rr.p1_x, rr.p1_lr);
    let Some(o) = rr
        .opps
        .iter()
        .flatten()
        .filter(|o| (o.x - p1_x) * p1_lr > -3.0)
        .min_by(|a, b| (a.x - p1_x).abs().total_cmp(&(b.x - p1_x).abs()))
        .copied()
    else {
        return Err(Some("g:no_opponent".to_string()));
    };
    let fighters = (0..4).filter(|&e| save_states::entry_is_active(e)).count();
    let scene = PreScene {
        p1_x,
        p1_y: rr.p1_y,
        p1_lr,
        p1_percent: rr.p1_percent,
        target_x: o.x,
        target_y: o.y,
        target_percent: o.percent,
        target_grounded: o.grounded,
        target: o.t,
        hitlag_keep: hitlag_keep(fighters),
    };
    let Some(h) = predict_hit(&p1_kit.ground_boxes, mv, &scene) else {
        return Err(Some(format!("g:no_hit:{mv:?}:dx={:.1}", o.x - p1_x)));
    };
    let until = start + h.frame - 1 + h.hitlag;
    if until <= now + 1 {
        return Err(Some(format!("g:late:{mv:?}:until={until}")));
    }
    let launch = launch_at_hitlag_end(&h.start, o.x, o.y, None, &o.t);
    let predicted = predict(&launch, PREDICT_FRAMES, |from, to| flight::ground(boma, from, to));
    let path: Vec<(f32, f32)> = predicted.frames.iter().skip(1).map(|f| (f.x, f.y)).collect();
    let stun: Vec<f32> = predicted.frames.iter().skip(1).map(|f| f.hitstun_left).collect();
    let lands = match predicted.contact {
        Some((n, Contact::Floor)) => Some(n.saturating_sub(2)),
        _ => None,
    };
    let y = PostureModule::pos_y(boma);
    set_floors(rr, boma, x, y);
    let platform = on_platform(rr, boma, x, y);
    let mut cands = prepos_cands(&rr.kit(), x, lr, until - now);
    if let Some((x0, x1)) = platform {
        // Places off the platform's edge would walk it off: kept to the platform (the first, where it stands, always).
        let first = cands[0];
        cands.retain(|c| c.x >= x0 && c.x <= x1);
        if cands.is_empty() || cands[0].hold != 0 || cands[0].turn || cands[0].dash {
            cands.insert(0, first);
        }
    }
    let pick = pick_gather(rr, boma, &cands, y, platform);
    let made = made_for(&options);
    let more = format!("{mv:?}:frame={}:id={}:dmg={:.2}:lag={}:tx={:.2}", h.frame, h.id, h.damage, h.hitlag, o.x);
    Ok(PreIn {
        now,
        until,
        options,
        made,
        path,
        stun,
        lands,
        you_x: p1_x,
        percent: o.percent + h.damage,
        weight: o.t.weight,
        gravity: o.t.air_accel_y,
        y,
        platform,
        cands,
        pick,
        more,
    })
}

/// Pre-positioning's search on what `pre_gather` read: on the rep on its frame, or on a copy on the plan worker.
fn pre_compute(rr: &mut Rep, p: &PreIn, cost: &mut Cost) -> PickOut {
    let target = Target {
        path: &p.path,
        lands: p.lands,
        you_x: p.you_x,
        stun: &p.stun,
        percent: p.percent,
        weight: p.weight,
        gravity: p.gravity,
        shapes: &[],
        hurt: DEFAULT_HURT,
        grow: 0.0,
        jostle: &[],
    };
    prepos_pick_with(rr, &p.options, &p.made, &p.cands, p.y, &target, p.platform, &p.pick, cost)
}

/// What pre-positioning's search leaves on the rep (the last move set, no drop, the drop's fall), when the search ran on a copy.
fn pre_leave(r: &mut Rep, p: &PreIn, out: &PickOut) {
    if let Some((hit, k)) = out.last_hit {
        r.set_made(hit, &p.made[k]);
    }
    r.drop = false;
    if let Some(d) = &out.drop_hop {
        r.drop_hop = d.clone();
    }
}

/// Pre-positioning's notes and decision (`prepos_take`), from its search's answer.
#[allow(clippy::too_many_arguments)]
fn pre_finish(r: &mut Rep, now: u32, p: &PreIn, out: PickOut, cost: &Cost, took: u32, share: [u32; 4], extra: &str) {
    if let Some(note) = out.stay_note {
        r.pp_note = format!("{}{}{note}", r.pp_note, if r.pp_note.is_empty() { "" } else { "|" });
    }
    prepos_take(r, now, p.until, out.stay, out.chosen, p.cands.len(), took, "g", format!("{}{extra}", p.more), cost, share);
}

/// Everything pre-positioning's search reads, as text (`Debug`: every field, floats exactly): its inputs, and for each option the
/// kit it plans with, as a drop too where it scores one. The rep is left as it was. Equal texts: the same search (TAIGA-1-US-21).
fn pre_key(rr: &mut Rep, p: &PreIn) -> String {
    let saved = (rr.chosen, rr.attack, rr.choice.clone(), rr.drop, rr.drop_hop.clone());
    let mut k = format!("{p:?}");
    for (i, &(hit, _)) in p.options.iter().enumerate() {
        rr.set_made(hit, &p.made[i]);
        rr.drop = false;
        k.push_str(&format!("|{:?}", rr.kit()));
    }
    for d in p.pick.drop_hops.iter().flatten() {
        rr.drop_hop = d.clone();
        for (i, &(hit, _)) in p.options.iter().enumerate() {
            rr.set_made(hit, &p.made[i]);
            rr.drop = true;
            k.push_str(&format!("|{:?}", rr.kit()));
        }
    }
    let (chosen, attack, choice, drop, drop_hop) = saved;
    rr.chosen = chosen;
    rr.attack = attack;
    rr.choice = choice;
    rr.drop = drop;
    rr.drop_hop = drop_hop;
    k
}

/// Pre-positioning decided again at the hit (`preposition`), on the launch the game holds during the hitlag (`r.fan`, read on the
/// frame after the hit: its flight without DI, with the target's hurtboxes and jostle box from its file). Not while a move chosen
/// before the hit is still under way. The launch is final `hitlag_read` frames after the read (rep 3, hc13: hit 695, final 712).
unsafe fn prepos_at_hit(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, lr: f32, status: i32) {
    r.pp_hit_done = true;
    if r.prepos.map_or(false, |p| !p.done(now)) {
        r.pp_note = format!("{}|h:moving", r.pp_note);
        return;
    }
    if !prepos_free(boma, status) {
        r.pp_note = format!("{}|h:status_{status}", r.pp_note);
        return;
    }
    let Some(options) = prepos_options(r, x, lr) else { return };
    let Some(f) = r.fan.first() else { return };
    let until = r.fan_hit + r.hitlag_read.max(0) as u32 + 1;
    if until <= now + 1 {
        r.pp_note = format!("{}|h:late:until={until}", r.pp_note);
        return;
    }
    let off = (until - r.fan_hit) as usize;
    let from = |v: usize| v.min(f.path.len());
    let path: Vec<(f32, f32)> = f.path[from(off)..].to_vec();
    let stun: Vec<f32> = f.stun[off.min(f.stun.len())..].to_vec();
    let lands = f.lands.map(|l| l.saturating_sub(off));
    let shapes: Vec<Option<Vec<Capsule>>> = r.fan_shapes.iter().skip(off).cloned().collect();
    let jostle: Vec<Option<[f32; 4]>> = r.fan_jostle.iter().skip(off).copied().collect();
    let target = Target {
        path: &path,
        lands,
        you_x: r.p1_x,
        stun: &stun,
        percent: r.target_percent,
        weight: r.target_weight,
        gravity: r.target_gravity,
        shapes: &shapes,
        hurt: DEFAULT_HURT,
        grow: 0.0,
        jostle: &jostle,
    };
    let timer = Instant::now();
    let share = ArcShare::begin();
    let y = PostureModule::pos_y(boma);
    set_floors(r, boma, x, y);
    let platform = on_platform(r, boma, x, y);
    let mut cands = prepos_cands(&r.kit(), x, lr, until - now);
    if let Some((x0, x1)) = platform {
        let first = cands[0];
        cands.retain(|c| c.x >= x0 && c.x <= x1);
        if cands.is_empty() || cands[0].hold != 0 || cands[0].turn || cands[0].dash {
            cands.insert(0, first);
        }
    }
    let mut cost = NO_COST;
    let (stay, chosen) = prepos_pick(r, boma, &options, &cands, y, &target, platform, &mut cost);
    prepos_take(r, now, until, stay, chosen, cands.len(), us_since(timer), "h", format!("tx={:.2}", path.first().map_or(0.0, |p| p.0)), &cost, share.stats());
}

/// Each DI's flight from now on as the planner takes it (`Target`'s path, hitstun, landing index, hurtboxes, jostle boxes), for the
/// early whole return: before the hit, worked out from your move (`prepos::predict_hit`, the target standing where it is until the
/// launch is final, `until`); at the hit, the launch the game holds (`r.fan`).
type EarlyFlight = (Vec<(f32, f32)>, Vec<f32>, Option<usize>, Vec<Option<Vec<Capsule>>>, Vec<Option<[f32; 4]>>);

unsafe fn early_flights(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32) -> Option<(Vec<EarlyFlight>, f32, String)> {
    if !r.fan.is_empty() {
        let flights = (0..r.fan.len())
            .map(|k| {
                let t = r.fan_target(k, now);
                (t.path.to_vec(), t.stun.to_vec(), t.lands, t.shapes.to_vec(), t.jostle.to_vec())
            })
            .collect();
        return Some((flights, r.target_percent, "hit".to_string()));
    }
    let (Some(start), Some(mv)) = (r.move_start, r.p1_move) else { return None };
    let p1_kit = kit_of(r.p1_kind)?;
    let (p1_x, p1_lr) = (r.p1_x, r.p1_lr);
    let o = r
        .opps
        .iter()
        .flatten()
        .filter(|o| (o.x - p1_x) * p1_lr > -3.0)
        .min_by(|a, b| (a.x - p1_x).abs().total_cmp(&(b.x - p1_x).abs()))
        .copied()?;
    let fighters = (0..4).filter(|&e| save_states::entry_is_active(e)).count();
    let scene = PreScene {
        p1_x,
        p1_y: r.p1_y,
        p1_lr,
        p1_percent: r.p1_percent,
        target_x: o.x,
        target_y: o.y,
        target_percent: o.percent,
        target_grounded: o.grounded,
        target: o.t,
        hitlag_keep: hitlag_keep(fighters),
    };
    let h = predict_hit(&p1_kit.ground_boxes, mv, &scene)?;
    let until = start + h.frame - 1 + h.hitlag;
    if until <= now + 1 {
        return None;
    }
    r.early_until = Some(until);
    let wait = (until - now - 1) as usize;
    let mut flights = Vec::new();
    for stick in DI_FAN {
        let launch = launch_at_hitlag_end(&h.start, o.x, o.y, Some(stick), &o.t);
        let predicted = predict(&launch, PREDICT_FRAMES, |from, to| flight::ground(boma, from, to));
        let mut path = vec![(o.x, o.y); wait];
        path.extend(predicted.frames.iter().map(|f| (f.x, f.y)));
        let mut stun = vec![h.start.hitstun; wait];
        stun.extend(predicted.frames.iter().map(|f| f.hitstun_left));
        let lands = match predicted.contact {
            Some((n, Contact::Floor)) => Some(wait + n - 1),
            _ => None,
        };
        flights.push((path, stun, lands, Vec::new(), Vec::new()));
    }
    Some((flights, o.percent + h.damage, format!("pre:{mv:?}:until={until}")))
}

/// The frame the launch is final (the hitlag's end) as predicted before the hit (`early_flights`), or None.
unsafe fn early_until(r: &Rep, _now: u32) -> Option<u32> {
    if !r.fan.is_empty() {
        return r.launch_final;
    }
    r.early_until
}

/// How far apart the jumps of different DIs' plans may be for one early whole return to cover them all (planned again in the air).
const EARLY_JUMP_SLACK: u32 = 3;

/// The early whole return (2026-11-21, the user: "fsmash is a clear example where there is little variance in the possible launch
/// angles, compared to something like Falcon Dair"; the partner "could have preemptively started dashing back as soon as they saw
/// the first frame of fsmash"): with a hit chosen in the menu, from your move's start plus the reaction (and again at the hit, on the
/// launch the game holds), the whole return is planned from where the partner is now (standing, walking, or dashing or running:
/// `Start::Run`) against every DI's flight (`early_flights`). Taken now only if every DI's plan lands with `WANTED_MARGIN`, the same
/// jump (full or short hop) within `EARLY_JUMP_SLACK` frames of the others, for one of the row's moves (turned too): the run, the
/// turn and the jump then start at once, and it's planned again once the launch is final while still on the ground
/// (`early_replan`) and in the air as before. A launch that varies with the hit (a down air's meteor or its sends-up box) won't pass.
unsafe fn early_return(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, vx: f32, lr: f32, status: i32) -> Option<Watched> {
    let at_hit = !r.fan.is_empty();
    if at_hit {
        if r.early_hit_tried {
            return None;
        }
        r.early_hit_tried = true;
    } else {
        if r.early_pre_tried {
            return None;
        }
        r.early_pre_tried = true;
    }
    let tag = if at_hit { "E_hit" } else { "E_pre" };
    let timer = Instant::now();
    let e = match early_gather(r, boma, now, x, vx, lr, status) {
        Ok(e) => e,
        Err(note) => {
            if let Some(note) = note {
                r.pp_note = format!("{}{}{note}", r.pp_note, if r.pp_note.is_empty() { "" } else { "|" });
            }
            return None;
        }
    };
    let ahead = if at_hit { ah_take(r, now, &e) } else { hs_pre_take(r, now, &e) };
    if let Some(part) = ahead.as_ref().filter(|_| *HS_MODE == HS_LIVE) {
        let out = part.out.clone();
        early_leave(r, &e, &out);
        return early_finish(r, now, vx, status, tag, &e, out, us_since(timer), part.share, ":hs=live");
    }
    let share = ArcShare::begin();
    let out = early_compute(r, &e);
    let stats = share.stats();
    hs_pre_check(r, now, ahead, &out);
    early_finish(r, now, vx, status, tag, &e, out, us_since(timer), stats, "")
}

/// What the early whole return reads, gathered (`early_gather`) on its frame, or ahead of it for the plan worker (`hs_send`): where
/// the partner is and how it can start, every DI's flight, the options and their moves, the drop, and the game's part of the room
/// to run (`run_room`) and of a run's frame (`running_partner`). With the kits the moves are planned with, everything its search
/// (`early_compute`) reads (`early_key`).
#[derive(Clone, Debug)]
struct EarlyIn {
    now: u32,
    at_hit: bool,
    options: Vec<(Hit, bool)>,
    made: Vec<MoveMade>,
    start: Start,
    status: i32,
    x: f32,
    y: f32,
    vx: f32,
    lr: f32,
    flights: Vec<EarlyFlight>,
    percent: f32,
    what: String,
    drop_ok: bool,
    launch_in: Option<u32>,
    /// `running_partner`'s dash frame (dashing or dashing back), as it reads it.
    dash: Option<u32>,
    /// `run_room` as the partner is (its status), toward `lr` and away.
    room: [f32; 2],
    /// `run_room` as standing, toward `lr` and away (a run's room, and a walk's once stopped).
    room_wait: [f32; 2],
    you_x: f32,
    weight: f32,
    gravity: f32,
}

/// The early whole return's inputs for frame `now`, read from the game and the rep (`rr`: the rep, or a copy of it). Err: no search,
/// with the note it adds, if any.
#[allow(clippy::too_many_arguments)]
unsafe fn early_gather(rr: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, vx: f32, lr: f32, status: i32)
                       -> Result<EarlyIn, Option<String>> {
    let at_hit = !rr.fan.is_empty();
    let tag = if at_hit { "E_hit" } else { "E_pre" };
    let options = prepos_options(rr, x, lr).ok_or(None)?;
    let start = can_start(boma, status, 0.0, 0.0).filter(|s| *s != Start::Air).ok_or(None)?;
    let Some((flights, percent, what)) = early_flights(rr, boma, now) else {
        return Err(Some(format!("{tag}:no_flight")));
    };
    let y = PostureModule::pos_y(boma);
    // The stage's floors for this takeoff, and the drop through the platform the partner stands on (2026-11-24, the user: "the
    // partner keeps trying to jump when the angle of the attack clearly isnt going to send above the platform"). Until now only the
    // planning at the launch tried a drop; with a hit chosen in the menu this early return took a jump first, and planned it
    // without the stage's floors.
    set_floors(rr, boma, x, y);
    rr.drop = false;
    let drop_ok = start == Start::Ground && rr.jumps != Jumps::Short && rr.jumps != Jumps::Double && can_drop(boma, status, vx);
    if drop_ok {
        rr.drop_hop = drop_fall(boma, x, y);
    }
    let launch_in = early_until(rr, now).map(|u| u.saturating_sub(now));
    let wait = *FIGHTER_STATUS_KIND_WAIT;
    let dash = (status == *FIGHTER_STATUS_KIND_DASH || status == *FIGHTER_STATUS_KIND_TURN_DASH).then(|| MotionModule::frame(boma).max(0.0) as u32 + 1);
    let made = made_for(&options);
    Ok(EarlyIn {
        now,
        at_hit,
        options,
        made,
        start,
        status,
        x,
        y,
        vx,
        lr,
        flights,
        percent,
        what,
        drop_ok,
        launch_in,
        dash,
        room: [run_room(rr.partner, x, lr, status), run_room(rr.partner, x, -lr, status)],
        room_wait: [run_room(rr.partner, x, lr, wait), run_room(rr.partner, x, -lr, wait)],
        you_x: rr.p1_x,
        weight: rr.target_weight,
        gravity: rr.target_gravity,
    })
}

/// What the early whole return's search found: the best option (hit, turns, turn frames, facing, plan for no DI, least margin), whether
/// as a drop, whether only its movement is taken, the marks for the note, its cost, and the last move it set on the rep.
#[derive(Clone, Debug)]
struct EarlyOut {
    best: Option<(Hit, bool, u32, f32, Plan, f32)>,
    best_drop: bool,
    move_only: bool,
    marks: String,
    cost: Cost,
    last_hit: Option<(Hit, usize)>,
}

/// The early whole return's search on what `early_gather` read: on the rep on its frame, or on a copy on the plan worker. Reads
/// nothing of the game.
fn early_compute(rr: &mut Rep, e: &EarlyIn) -> EarlyOut {
    let mode = *PAR_MODE;
    if mode == PAR_OFF || rr.drop {
        return early_run(rr, e, None);
    }
    let timer = Instant::now();
    let memo = early_memo(rr, e);
    let memo_us = us_since(timer);
    if mode == PAR_LIVE {
        return early_run(rr, e, Some(&memo));
    }
    let mut copy = rr.clone();
    let timer = Instant::now();
    let par = early_run(&mut copy, e, Some(&memo));
    let par_us = us_since(timer);
    let timer = Instant::now();
    let seq = early_run(rr, e, None);
    let seq_us = us_since(timer);
    let shown = |o: &EarlyOut| format!("{:?} {:?} {} {} {:?} {:?}", o.best, o.best_drop, o.move_only, o.marks, o.last_hit, work_of(&o.cost));
    let same = shown(&par) == shown(&seq);
    par_log(format!("PS early at_hit={} same={} tasks={} made={} seq_us={seq_us} memo_us={memo_us} replay_us={par_us} helped={}", e.at_hit as u8,
                    same as u8, memo.tasks, memo.made(), super::plan_pool::stats().1));
    seq
}

/// The early whole return's plans for each option and DI flight (`k * flights + j`), made ahead on the helpers (`early_memo`):
/// the drop's (`drop`) and the jump's (`plain`), None where the helpers skipped it.
struct EarlyMemo {
    flights: usize,
    tasks: usize,
    plain: Vec<Option<Made1>>,
    drop: Vec<Option<Made1>>,
    /// The run started before the launch (`plan_run_at`), by (option, start, DI): each start's first DI (`hard` starts at 0 and
    /// stays there while starts fail on it, as they did in every E_pre on Switch 1).
    run: Vec<((usize, u32, usize), Made1)>,
}

impl EarlyMemo {
    fn plain(&self, k: usize, j: usize) -> Option<Made1> {
        self.plain.get(k * self.flights + j).copied().flatten()
    }
    fn drop(&self, k: usize, j: usize) -> Option<Made1> {
        self.drop.get(k * self.flights + j).copied().flatten()
    }
    fn run(&self, k: usize, at: u32, di: usize) -> Option<Made1> {
        self.run.iter().find(|(key, _)| *key == (k, at, di)).map(|(_, m)| *m)
    }
    fn made(&self) -> usize {
        self.plain.iter().chain(self.drop.iter()).filter(|m| m.is_some()).count() + self.run.len()
    }
}

/// The plans `early_run` makes against each DI's flight, made on the helpers: each option's kits from a copy of the rep with its
/// move set (and as a drop), as the search sets them. The search stops an option's flights at the first that fails (no plan; for
/// the drop, also one short of `WANTED_MARGIN`), so the tasks go flight by flight across the options, and a flight after one that
/// failed is skipped (the search plans any it still needs itself). The run started before the launch (`plan_run_at`) isn't made
/// here.
fn early_memo(rr: &Rep, e: &EarlyIn) -> EarlyMemo {
    use core::sync::atomic::AtomicUsize;
    let (start, status, x, y, vx, lr) = (e.start, e.status, e.x, e.y, e.vx, e.lr);
    let (n_o, n_f) = (e.options.len(), e.flights.len());
    let turn_of = |turns: bool| if turns { frames_to_turn(start, status) } else { 0 };
    let usable: Vec<bool> = e.options.iter().map(|&(_, turns)| !(turns && turn_of(turns) == 0)).collect();
    let reps: Vec<Rep> = e
        .options
        .iter()
        .enumerate()
        .map(|(k, &(hit, _))| {
            let mut r = rr.clone();
            r.set_made(hit, &e.made[k]);
            r
        })
        .collect();
    let drop_reps: Vec<Rep> = reps
        .iter()
        .map(|r| {
            let mut r = r.clone();
            r.drop = true;
            r
        })
        .collect();
    let kits: Vec<Kit> = reps.iter().map(|r| r.kit()).collect();
    let drop_kits: Vec<Kit> = drop_reps.iter().map(|r| r.kit()).collect();
    // (drop?, option, flight), flight by flight.
    let mut tasks: Vec<(bool, usize, usize)> = Vec::new();
    for j in 0..n_f {
        for k in (0..n_o).filter(|&k| usable[k]) {
            if e.drop_ok {
                tasks.push((true, k, j));
            }
            tasks.push((false, k, j));
        }
    }
    // Then the run started before the launch, each start's first DI (`early_run`'s order: the latest start first), for every
    // option: wasted for an option whose jumps all agree (the search doesn't get there).
    let mut runs: Vec<(usize, u32)> = Vec::new();
    if let (false, Some(l)) = (e.at_hit, e.launch_in) {
        for k in (0..n_o).filter(|&k| usable[k]) {
            let turn_here = turn_of(e.options[k].1);
            for at in (l.saturating_sub(MAX_RUN).max(turn_here + 1)..l).rev() {
                runs.push((k, at));
            }
        }
    }
    let n_dis = tasks.len();
    let failed: Vec<AtomicUsize> = (0..2 * n_o).map(|_| AtomicUsize::new(usize::MAX)).collect();
    let slots: Vec<Mutex<Option<Made1>>> = (0..n_dis + runs.len()).map(|_| Mutex::new(None)).collect();
    let target_of = |j: usize| {
        let (path, stun, lands, shapes, jostle) = &e.flights[j];
        Target {
            path,
            lands: *lands,
            you_x: e.you_x,
            stun,
            percent: e.percent,
            weight: e.weight.max(1.0),
            gravity: e.gravity,
            shapes,
            hurt: DEFAULT_HURT,
            grow: 0.0,
            jostle,
        }
    };
    super::plan_pool::run(n_dis + runs.len(), &|t| {
        if t >= n_dis {
            let (k, at) = runs[t - n_dis];
            let turns = e.options[k].1;
            let turn_here = turn_of(turns);
            let facing = if turns { -lr } else { lr };
            let kit = &kits[k];
            let from = if start == Start::Run {
                Partner::Running { x, y, t: run_frame_for(kit, vx.abs(), e.dash), run_room: e.room_wait[turns as usize] }
            } else {
                Partner::Moving { x, y, vx, turning: turn_here > 0, run_room: e.room[turns as usize] }
            };
            let run_from = match from {
                Partner::Moving { x, y, turning, .. } if status == *FIGHTER_STATUS_KIND_WALK => {
                    Partner::Moving { x, y, vx: 0.0, turning, run_room: e.room_wait[turns as usize] }
                }
                other => other,
            };
            let Some(l) = e.launch_in else { return };
            let mut c = NO_COST;
            let p = plan_run_at(kit, run_from, facing, &target_of(0), turn_here + 1, l, at, &mut c);
            if let Ok(mut slot) = slots[t].lock() {
                *slot = Some((p, c));
            }
            return;
        }
        let (drop, k, j) = tasks[t];
        let fail = &failed[2 * k + drop as usize];
        if fail.load(core::sync::atomic::Ordering::SeqCst) < j {
            return;
        }
        let turns = e.options[k].1;
        let turn_here = turn_of(turns);
        let facing = if turns { -lr } else { lr };
        let target = target_of(j);
        let mut c = NO_COST;
        let p = if drop {
            plan_steps(&drop_kits[k], Partner::Standing { x, y }, facing, &target, if turns { DROP_TURN + 1 } else { 1 }, &[Step::Full], &mut c)
        } else {
            let kit = &kits[k];
            let from = if start == Start::Run {
                Partner::Running { x, y, t: run_frame_for(kit, vx.abs(), e.dash), run_room: e.room_wait[turns as usize] }
            } else {
                Partner::Moving { x, y, vx, turning: turn_here > 0, run_room: e.room[turns as usize] }
            };
            plan_steps(kit, from, facing, &target, turn_here + 1, &PLAIN_STEPS, &mut c)
        };
        let got = p.filter(|p| p.miss.is_none()).map(|p| p.plan);
        if got.map_or(true, |g| drop && g.margin < WANTED_MARGIN) {
            fail.fetch_min(j, core::sync::atomic::Ordering::SeqCst);
        }
        if let Ok(mut slot) = slots[t].lock() {
            *slot = Some((p, c));
        }
    });
    let mut plain = vec![None; n_o * n_f];
    let mut dropped = vec![None; n_o * n_f];
    let mut slots = slots.into_iter().map(|m| m.into_inner().ok().flatten());
    for &(drop, k, j) in &tasks {
        let m = slots.next().flatten();
        if drop {
            dropped[k * n_f + j] = m;
        } else {
            plain[k * n_f + j] = m;
        }
    }
    let run = runs.iter().zip(slots).filter_map(|(&(k, at), m)| m.map(|m| ((k, at, 0), m))).collect();
    EarlyMemo { flights: n_f, tasks: n_dis + runs.len(), plain, drop: dropped, run }
}

/// `early_compute`'s search; with `memo`, each plan against a DI's flight taken from it where it has one (`early_memo`).
fn early_run(rr: &mut Rep, e: &EarlyIn, memo: Option<&EarlyMemo>) -> EarlyOut {
    let (start, status, x, y, vx, lr) = (e.start, e.status, e.x, e.y, e.vx, e.lr);
    let (at_hit, launch_in, percent) = (e.at_hit, e.launch_in, e.percent);
    let flights = &e.flights;
    let mut best_drop = false;
    let mut cost = NO_COST;
    let mut last_hit: Option<(Hit, usize)> = None;
    let mut best: Option<(Hit, bool, u32, f32, Plan, f32)> = None; // (hit, turns, turn frames, facing, plan for no DI, least margin)
    // Only the first movement agreed (2026-11-21, the user: "yes, commit to the first movement"): every DI's plan lands, runs from the
    // same frame (within `EARLY_JUMP_SLACK`) the same way, and jumps after the launch is final, so the run starts now and the jump is
    // planned at the launch (`early_replan`, from the run). The plan kept is the one that lands best, jumped on if no plan then lands.
    let mut moving: Option<(Hit, bool, u32, f32, Plan, f32)> = None;
    let mut marks = String::new();
    for (k, &(hit, turns)) in e.options.iter().enumerate() {
        let turn_here = if turns { frames_to_turn(start, status) } else { 0 };
        if turns && turn_here == 0 {
            marks.push('x');
            continue;
        }
        let facing = if turns { -lr } else { lr };
        rr.set_made(hit, &e.made[k]);
        last_hit = Some((hit, k));
        // The same move as a drop through the platform, against every DI's flight: each plan lands with `WANTED_MARGIN`, pressed
        // within `EARLY_JUMP_SLACK` of the others. Taken over the jumps where they don't all land, or where it hits sooner (as at the
        // launch, `plan_return`).
        let mut dropped: Option<(Plan, f32)> = None;
        if e.drop_ok {
            rr.drop = true;
            let dkit = rr.kit();
            let (mut dfirst, mut dleast, mut dall): (Option<Plan>, f32, bool) = (None, f32::MAX, true);
            for (j, (path, stun, lands, shapes, jostle)) in flights.iter().enumerate() {
                let target = Target {
                    path,
                    lands: *lands,
                    you_x: e.you_x,
                    stun,
                    percent,
                    weight: e.weight.max(1.0),
                    gravity: e.gravity,
                    shapes,
                    hurt: DEFAULT_HURT,
                    grow: 0.0,
                    jostle,
                };
                let planned = match memo.and_then(|m| m.drop(k, j)) {
                    Some((p, c)) => {
                        cost.add(&c);
                        p
                    }
                    None => plan_steps(&dkit, Partner::Standing { x, y }, facing, &target, if turns { DROP_TURN + 1 } else { 1 }, &[Step::Full], &mut cost),
                };
                let got = planned.filter(|p| p.miss.is_none()).map(|p| p.plan);
                let ok = match (dfirst, got) {
                    (_, None) => false,
                    (None, Some(p)) => p.margin >= WANTED_MARGIN,
                    (Some(a), Some(b)) => b.margin >= WANTED_MARGIN && a.jump_on.abs_diff(b.jump_on) <= EARLY_JUMP_SLACK,
                };
                marks.push(if ok { 'Y' } else if got.is_some() { 'T' } else { 'N' });
                match got {
                    Some(g) if ok => {
                        dleast = dleast.min(g.margin);
                        dfirst = dfirst.or(Some(g));
                    }
                    _ => {
                        dall = false;
                        break;
                    }
                }
            }
            rr.drop = false;
            marks.push('/');
            if let (true, Some(d)) = (dall, dfirst) {
                dropped = Some((d, dleast));
            }
        }
        let kit = rr.kit();
        let from = if start == Start::Run {
            // `running_partner`, with the game's part read already (`early_gather`).
            Partner::Running { x, y, t: run_frame_for(&kit, vx.abs(), e.dash), run_room: e.room_wait[turns as usize] }
        } else {
            Partner::Moving { x, y, vx, turning: turn_here > 0, run_room: e.room[turns as usize] }
        };
        let mut first: Option<Plan> = None;
        let mut least = f32::MAX;
        let mut all = true;
        let mut plans: Vec<Plan> = Vec::new();
        for (j, (path, stun, lands, shapes, jostle)) in flights.iter().enumerate() {
            let target = Target {
                path,
                lands: *lands,
                you_x: e.you_x,
                stun,
                percent,
                weight: e.weight.max(1.0),
                gravity: e.gravity,
                shapes,
                hurt: DEFAULT_HURT,
                grow: 0.0,
                jostle,
            };
            let planned = match memo.and_then(|m| m.plain(k, j)) {
                Some((p, c)) => {
                    cost.add(&c);
                    p
                }
                None => plan_steps(&kit, from, facing, &target, turn_here + 1, &PLAIN_STEPS, &mut cost),
            };
            let got = planned.filter(|p| p.miss.is_none()).map(|p| p.plan);
            let ok = match (first, got) {
                (_, None) => false,
                (None, Some(p)) => p.margin >= WANTED_MARGIN,
                (Some(a), Some(b)) => b.margin >= WANTED_MARGIN && a.short == b.short && a.jump_on.abs_diff(b.jump_on) <= EARLY_JUMP_SLACK,
            };
            marks.push(if ok { 'y' } else if got.is_some() { 't' } else { 'n' });
            let Some(got) = got else {
                all = false;
                break;
            };
            plans.push(got);
            if !ok {
                all = false;
            }
            least = least.min(got.margin);
            first = first.or(Some(got));
        }
        marks.push('/');
        let mut drop_plan: Option<(Plan, f32)> = None;
        if let Some((d, dleast)) = dropped {
            let jump_lands = all && first.is_some();
            let sooner = first.map_or(true, |j| d.hit_on < j.hit_on);
            if !jump_lands || (dleast >= THIN_MARGIN && sooner) {
                drop_plan = Some((d, dleast));
            }
        }
        if let Some((d, dleast)) = drop_plan {
            if best.map_or(true, |b| dleast > b.5) {
                best = Some((hit, turns, if turns { DROP_TURN } else { 0 }, facing, d, dleast));
                best_drop = true;
            }
        } else if let (true, Some(p)) = (all, first) {
            if best.map_or(true, |b| least > b.5) {
                best = Some((hit, turns, turn_here, facing, p, least));
                best_drop = false;
            }
        } else if let (false, Some(l)) = (at_hit, launch_in) {
            // Not all agreed: every DI planned again with its jump no sooner than the launch, the frames before spent running (run
            // first, `plan_steps_after`); taken for the run if every DI's plan lands and runs from the same frame.
            // Walking, the run's model starts it from standing: the frames before the run stop the walk (the stick let go), and a
            // dash from there is what a dash from standing is.
            let run_from = match from {
                Partner::Moving { x, y, turning, .. } if status == *FIGHTER_STATUS_KIND_WALK => {
                    Partner::Moving { x, y, vx: 0.0, turning, run_room: e.room_wait[turns as usize] }
                }
                other => other,
            };
            // One run start for every DI, before the launch (`plan_run_at`): each start from the latest down, every DI planned with
            // its run from there; the start whose least margin is best. Cheap (2026-11-21, the user: "yes, cut it", 11 s on the PC for
            // rep 3): a start is dropped at the first DI that can't beat the best so far, and the DI that held the last start back
            // goes first.
            let mut found: Option<(u32, Plan, f32)> = None;
            let (mut hard, mut tried) = (0usize, 0u32);
            let n = flights.len();
            let option = k;
            for at in (l.saturating_sub(MAX_RUN).max(turn_here + 1)..l).rev() {
                let mut least = f32::MAX;
                let mut keep: Option<Plan> = None;
                let mut all = true;
                for k in 0..n {
                    let di = (hard + k) % n;
                    let (path, stun, lands, shapes, jostle) = &flights[di];
                    let target = Target {
                        path,
                        lands: *lands,
                        you_x: e.you_x,
                        stun,
                        percent,
                        weight: e.weight.max(1.0),
                        gravity: e.gravity,
                        shapes,
                        hurt: DEFAULT_HURT,
                        grow: 0.0,
                        jostle,
                    };
                    tried += 1;
                    let planned = match memo.and_then(|m| m.run(option, at, di)) {
                        Some((p, c)) => {
                            cost.add(&c);
                            p
                        }
                        None => plan_run_at(&kit, run_from, facing, &target, turn_here + 1, l, at, &mut cost),
                    };
                    let got = planned.filter(|p| p.miss.is_none()).map(|p| p.plan);
                    let Some(p) = got.filter(|p| found.map_or(true, |f| p.margin > f.2)) else {
                        hard = di;
                        all = false;
                        break;
                    };
                    if p.margin < least {
                        least = p.margin;
                        hard = di;
                    }
                    if keep.map_or(true, |k| p.margin > k.margin) {
                        keep = Some(p);
                    }
                }
                if let (true, Some(k)) = (all, keep) {
                    found = Some((at, k, least));
                }
            }
            marks.push_str(&found.map_or(format!("[none:{tried}]/"), |f| format!("[at={}:least={:.2}:{tried}]/", f.0, f.2)));
            if let Some((_, k, least)) = found {
                if moving.map_or(true, |m| least > m.5) {
                    moving = Some((hit, turns, turn_here, facing, k, least));
                }
            }
        }
    }
    let move_only = best.is_none() && moving.is_some();
    if move_only {
        best = moving;
        best_drop = false;
    }
    EarlyOut { best, best_drop, move_only, marks, cost, last_hit }
}

/// What the early whole return's search leaves on the rep (the last move set, no drop), when the search ran on a copy.
fn early_leave(r: &mut Rep, e: &EarlyIn, out: &EarlyOut) {
    if let Some((hit, k)) = out.last_hit {
        r.set_made(hit, &e.made[k]);
    }
    r.drop = false;
}

/// Everything the early whole return's search reads, as text (`Debug`: every field, floats exactly): its inputs, and for each option
/// the kit it plans with, as a drop too where it may drop. The rep is left as it was. Equal texts: the same search (TAIGA-1-US-21).
fn early_key(rr: &mut Rep, e: &EarlyIn) -> String {
    let saved = (rr.chosen, rr.attack, rr.choice.clone(), rr.drop);
    let mut k = format!("{e:?}");
    for (i, &(hit, _)) in e.options.iter().enumerate() {
        rr.set_made(hit, &e.made[i]);
        rr.drop = false;
        k.push_str(&format!("|{:?}", rr.kit()));
        if e.drop_ok {
            rr.drop = true;
            k.push_str(&format!("|{:?}", rr.kit()));
        }
    }
    let (chosen, attack, choice, drop) = saved;
    rr.chosen = chosen;
    rr.attack = attack;
    rr.choice = choice;
    rr.drop = drop;
    k
}

/// The early whole return's note, and the return taken if its search found one (`Watched::Take`).
#[allow(clippy::too_many_arguments)]
fn early_finish(r: &mut Rep, now: u32, vx: f32, status: i32, tag: &str, e: &EarlyIn, out: EarlyOut, took: u32, share: [u32; 4], extra: &str)
                -> Option<Watched> {
    let EarlyOut { best, best_drop, move_only, marks, cost, .. } = out;
    let note = format!(
        "{tag}:{}:f={now}:{}{}:{marks}:us={took}:{}{extra}",
        e.what,
        if move_only { "move:" } else { "" },
        best.map_or("none".to_string(), |b| format!("turn={}:jump={}:run={}:short={}:drop={}:least={:.2}", b.1 as u8, b.4.jump_on, b.4.run, b.4.short as u8, best_drop as u8, b.5)),
        cost_note(&cost, took, share)
    );
    r.pp_note = if r.pp_note.is_empty() { note } else { format!("{}|{note}", r.pp_note) };
    let (hit, _, turn_here, facing, plan, _) = best?;
    r.set_hit(hit);
    r.drop = best_drop;
    r.prepos = None;
    r.first = Some((plan, None));
    r.plan_miss = None;
    r.plan = Some(plan);
    r.plan_frame = now;
    r.status_decided = status;
    r.start_vx = vx;
    r.run_way = facing;
    r.taken_lr = facing;
    r.turn_frames = turn_here;
    r.turn_stick = if turn_here > 0 { facing.signum() as i8 * TURN_STICK } else { 0 };
    r.tries += 1;
    r.taken = Some(now);
    r.early = Some(now + 1);
    r.early_move_only = move_only;
    r.fan_decided = true;
    partner::set_owner(Some(r.partner));
    Some(Watched::Take)
}

/// An early whole return still on the ground when the launch is final: planned once more from where the partner is (dashing or
/// running included), against the flight the game now holds; taken if it lands.
unsafe fn early_replan(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, vx: f32, lr: f32) {
    if r.early.is_none() || r.early_replanned || r.launch_final.is_none() || r.jump_frame.is_some() {
        return;
    }
    r.early_replanned = true;
    if r.drop && r.turn_frames > 0 {
        return;
    }
    let status = StatusModule::status_kind(boma);
    let Some(start) = can_start(boma, status, 0.0, 0.0).filter(|s| *s != Start::Air) else { return };
    let y = PostureModule::pos_y(boma);
    let kit = r.kit();
    let mut cost = NO_COST;
    // A drop (`early_return`) is planned again as a drop, from standing on the platform.
    let got = if r.drop {
        plan_steps(&kit, Partner::Standing { x, y }, lr, &r.target_from(now), 1, &[Step::Full], &mut cost).filter(|p| p.miss.is_none())
    } else {
        let from = if start == Start::Run {
            running_partner(boma, &kit, x, y, vx, lr, r.partner)
        } else {
            Partner::Moving { x, y, vx, turning: false, run_room: run_room(r.partner, x, lr, status) }
        };
        plan_steps(&kit, from, lr, &r.target_from(now), 1, &PLAIN_STEPS, &mut cost).filter(|p| p.miss.is_none())
    };
    r.pp_note = format!(
        "{}|R:f={now}:{}:{}",
        r.pp_note,
        if r.drop { "drop" } else if start == Start::Run { "run" } else { "ground" },
        got.map_or("none".to_string(), |p| format!("jump={}:run={}:margin={:.2}", p.plan.jump_on, p.plan.run, p.plan.margin))
    );
    if got.is_none() && r.early_move_only {
        r.early_replanned = false;
    }
    if let Some(p) = got {
        r.early_move_only = false;
        r.plan = Some(p.plan);
        r.plan_miss = None;
        r.plan_frame = now;
        r.run_way = lr;
        r.taken_lr = lr;
        r.turn_frames = 0;
        r.turn_stick = 0;
    }
}

/// The chosen movement's input this frame (`prepos_take`), the partner held from its AI.
fn prepos_input(r: &mut Rep, now: u32) {
    let Some(p) = r.prepos else { return };
    if !r.held {
        partner::set_owner(Some(r.partner));
        r.held = true;
        r.held_at = Some(now);
    }
    let t = now.saturating_sub(p.start);
    let way = p.way.signum() as i8;
    let stick = if p.dash {
        if t < p.hold { way * STICK } else { 0 }
    } else if p.turn && t < PREPOS_TURN {
        way * TURN_STICK
    } else {
        let tw = t - if p.turn { PREPOS_TURN } else { 0 };
        if tw < p.hold {
            way * if tw < WALK_FULL_ON { WALK_FIRST_STICK } else { STICK }
        } else {
            0
        }
    };
    partner::publish(pad(NEUTRAL, stick), None);
}

fn is_attack_status(status: i32) -> bool {
    (*FIGHTER_STATUS_KIND_ATTACK..=*FIGHTER_STATUS_KIND_ATTACK_AIR).contains(&status)
        || [
            *FIGHTER_STATUS_KIND_SPECIAL_N,
            *FIGHTER_STATUS_KIND_SPECIAL_S,
            *FIGHTER_STATUS_KIND_SPECIAL_HI,
            *FIGHTER_STATUS_KIND_SPECIAL_LW,
            *FIGHTER_STATUS_KIND_THROW,
        ]
        .contains(&status)
}

/// A new rep: rolls its stimulus and reaction from the menu. Nothing is watched until it runs.
pub fn begin() {
    let stimulus = read_with(&MENU, |m| m.partner_stimulus).get_random();
    let reaction = read_with(&MENU, |m| m.partner_reaction).get_random();
    // A grab return's throw (TAIGA-1-US-46): the Throw Direction row, as Grab on Reset's (several: one at random each rep). A test
    // rep's forced grab (`TEST_GRAB`) keeps the throw toward you its captures score.
    let throw_want = match read_with(&MENU, |m| m.partner_throws).get_random() {
        _ if TEST_GRAB.load(Relaxed) != 0 => PartnerThrow::SMART,
        t if t == PartnerThrow::empty() => PartnerThrow::SMART,
        t => t,
    };
    // The hit of the Return Moves page this return is on (TAIGA-1-US-24): Hit 1, the Return Move row, unless an exchange goes on.
    // Its own Jump and Fast Fall since TAIGA-1-US-39.
    let moves = super::sequence::current_move();
    let (jump, fast_fall_use) = super::sequence::current_movement();
    let jumps = match jump {
        PartnerJump::FULL_HOP => Jumps::Full,
        PartnerJump::SHORT_HOP => Jumps::Short,
        PartnerJump::DOUBLE_JUMP => Jumps::Double,
        _ => Jumps::Auto,
    };
    if let Ok(mut r) = REP.lock() {
        let (mut path, mut stun) = (core::mem::take(&mut r.path), core::mem::take(&mut r.stun));
        let (mut shapes, scratch) = (core::mem::take(&mut r.shapes), core::mem::take(&mut r.scratch));
        let mut jostle = core::mem::take(&mut r.jostle);
        jostle.clear();
        let (air_hop, hop_table) = (core::mem::take(&mut r.air_hop), core::mem::take(&mut r.hop_table));
        shapes.clear();
        path.clear();
        stun.clear();
        *r = Rep::new();
        r.path = path;
        r.stun = stun;
        r.shapes = shapes;
        r.jostle = jostle;
        r.scratch = scratch;
        r.air_hop = air_hop;
        r.hop_table = hop_table;
        r.jumps = jumps;
        r.fast_fall_use = fast_fall_use;
        r.moves = moves;
        r.set_hit(fallback_hit());
        r.stimulus = if stimulus == PartnerStimulus::empty() { PartnerStimulus::MOVE_START } else { stimulus };
        r.reaction = reaction.into_delay();
        r.throw_want = throw_want;
        r.planning = PLANNING.load(Relaxed);
        // Zelda's Specials as the fighter seen last; `sync_forced_special` checks once the partner's frames run.
        r.special = forced_special(moves);
        r.ground_move = if r.special.is_some() { None } else { ground_move_of(moves) };
    }
}

/// The ground attack the Return Move row asks for, if it's one (milestone 3).
fn ground_move_of(moves: PartnerMove) -> Option<GroundMove> {
    match moves {
        PartnerMove::JAB => Some(GroundMove::Jab),
        PartnerMove::DASH_ATTACK => Some(GroundMove::DashAttack),
        PartnerMove::FORWARD_TILT => Some(GroundMove::Ftilt),
        PartnerMove::UP_TILT => Some(GroundMove::Utilt),
        PartnerMove::DOWN_TILT => Some(GroundMove::Dtilt),
        PartnerMove::FORWARD_SMASH => Some(GroundMove::Fsmash),
        PartnerMove::UP_SMASH => Some(GroundMove::Usmash),
        PartnerMove::DOWN_SMASH => Some(GroundMove::Dsmash),
        PartnerMove::FTILT_UP => Some(GroundMove::FtiltHi),
        PartnerMove::FTILT_DOWN => Some(GroundMove::FtiltLw),
        PartnerMove::FSMASH_UP => Some(GroundMove::FsmashHi),
        PartnerMove::FSMASH_DOWN => Some(GroundMove::FsmashLw),
        // One Grab, by facing (TAIGA-1-US-9): `watch_ground` plans the standing, dash and pivot grab that have it.
        PartnerMove::GRAB => Some(GroundMove::Grab),
        // Plain hitbox specials from the ground (TAIGA-1-US-6).
        PartnerMove::NEUTRAL_SPECIAL => Some(GroundMove::SpecialN),
        PartnerMove::SIDE_SPECIAL => Some(GroundMove::SpecialS),
        PartnerMove::UP_SPECIAL => Some(GroundMove::SpecialHi),
        PartnerMove::DOWN_SPECIAL => Some(GroundMove::SpecialLw),
        _ => None,
    }
}

/// The grabs Grab plans with (TAIGA-1-US-9): standing (or turned round where it stands), out of a dash, and the pivot grab.
const GRAB_MOTIONS: [GroundMove; 3] = [GroundMove::Grab, GroundMove::DashGrab, GroundMove::PivotGrab];

/// A test rep's grab (`test_script`'s `dash_grab`, `pivot_grab`, `grab_any`): 0 none (the menu's facing, all three grabs), else
/// 1 + the one grab of `GRAB_MOTIONS` (or 4 for all three) planned facing either way, as before TAIGA-1-US-9.
pub static TEST_GRAB: core::sync::atomic::AtomicU8 = core::sync::atomic::AtomicU8::new(0);

/// A test rep's `move=fair_sweet`, `bair_sweet` or `dair_meteor` (`test_script`): the menu entries those were until TAIGA-1-US-45,
/// kept for the lab's rep lists. 0 none (the row's aerial as the menu plans it), `PICK_SWEET` its strongest hit, `PICK_METEOR` its
/// strongest meteor. A test build's list rep sets it; nothing else does.
pub static TEST_PICK: core::sync::atomic::AtomicU8 = core::sync::atomic::AtomicU8::new(0);
pub const PICK_SWEET: u8 = 1;
pub const PICK_METEOR: u8 = 2;
/// A test rep's `air=1` (`test_script`, TAIGA-1-US-31): a special on the Return Move row goes to its air version at once
/// (`hand_to_air`), not only when its ground version has no plan, so the lane measures the air specials themselves.
pub static TEST_AIR: core::sync::atomic::AtomicBool = core::sync::atomic::AtomicBool::new(false);

/// The grabs to plan and the facing they must have (+1 facing you, -1 away, 0 either) for a Grab return.
fn grab_plan_set() -> (&'static [GroundMove], i8) {
    match TEST_GRAB.load(Relaxed) {
        1 => (&GRAB_MOTIONS[0..1], 0),
        2 => (&GRAB_MOTIONS[1..2], 0),
        3 => (&GRAB_MOTIONS[2..3], 0),
        4 => (&GRAB_MOTIONS, 0),
        _ => {
            let away = crate::training::partner::hit_choice::grab_facing() == training_mod_consts::PartnerGrabFacing::AWAY;
            (&GRAB_MOTIONS, if away { -1 } else { 1 })
        }
    }
}

/// The special the Return Move row forces, if it's one: with Zelda as the partner, her Neutral, Side, Up or Down Special is her own
/// (TAIGA-1-US-41: Nayru's Love, Din's Fire, Farore's Wind, Phantom Slash), planned by `training_mod_partner::specials`. Another
/// fighter's are plain ground moves (`ground_move_of`).
fn forced_special(moves: PartnerMove) -> Option<Special> {
    if !partner_is_zelda() {
        return None;
    }
    ground_move_of(moves).and_then(Special::of_slot)
}

/// Once the partner's fighter is known (`on_partner_frame`, before anything is planned): Zelda's Specials are her specials, and
/// another fighter's plain ground moves, whichever fighter `begin` saw last.
fn sync_forced_special(r: &mut Rep) {
    // A special handed to its air version (`hand_to_air`) stays an air move: put back each frame, it went back to the ground
    // watcher, which handed it on again, and no air plan was ever made (every air row `paused` in box lane us44h, TAIGA-1-US-44).
    if r.taken.is_some() || r.special_plan.is_some() || r.ground_plan.is_some() || r.handed_air {
        return;
    }
    let forced = forced_special(r.moves);
    // At The Hit keeps `special` unset until it takes one (`watch`).
    if !r.watch {
        r.special = forced;
    }
    r.ground_move = if forced.is_some() { None } else { ground_move_of(r.moves) };
}

/// The menu's hit choice for a forced special (X on the Special, TAIGA-1-US-41), for `specials::with_wanted`: 0 for any.
fn special_mask(special: Special) -> u32 {
    super::hit_choice::special_mask(PARTNER_KIND.load(Relaxed), special)
}

/// The scene is reset and everyone is at rest: the rep is on.
pub fn on_running() {
    if let Ok(mut r) = REP.lock() {
        r.began = Some(frame_counter::ingame_frames());
    }
}

/// At The Hit: from a new `begin`, the partner `partner` plays as a CPU and the next pass of yours is watched for.
pub fn watch(partner: i32) {
    if let Ok(mut r) = REP.lock() {
        r.watch = true;
        r.special = None;
        r.partner = partner;
        r.began = Some(frame_counter::ingame_frames());
    }
}

/// Whole Drill, from a new `begin`, the next return of an exchange that goes on (TAIGA-1-US-24, `sequence`): the rep is on at once,
/// with no reset, and only your hit counts as the pass (`Rep::p1_only`), not the partner's own return still hitting.
pub fn next_in_exchange() {
    if let Ok(mut r) = REP.lock() {
        r.p1_only = true;
        r.continued = true;
        r.began = Some(frame_counter::ingame_frames());
    }
}

/// At The Hit, from a new `begin` and `watch`: the next return of an exchange that goes on (TAIGA-1-US-24): a whiffed pass of
/// yours doesn't end it.
pub fn continue_watch() {
    if let Ok(mut r) = REP.lock() {
        r.continued = true;
    }
}

/// Whole Drill, from a new `begin`, after the partner's throw (Grab on Reset and Return both on): the rep is on, and only your hit
/// counts as the pass (`Rep::p1_only`).
pub fn after_throw() {
    if let Ok(mut r) = REP.lock() {
        r.p1_only = true;
        r.began = Some(frame_counter::ingame_frames());
    }
}

/// Whether your pass has hit the opponent this exchange: from then the return is under way.
pub fn has_contact() -> bool {
    REP.lock().map_or(false, |r| r.contact.is_some())
}

/// Whether the mod has taken the partner for this exchange.
#[cfg(feature = "partner_test")]
pub fn is_taken() -> bool {
    REP.lock().map_or(false, |r| r.taken.is_some())
}

/// Whether this rep has a plan (or a special, or has jumped): Whole Drill's test sweep stops its pre-roll there.
#[cfg(feature = "partner_test")]
pub fn is_planned() -> bool {
    REP.lock().map_or(false, |r| r.plan.is_some() || r.jump_frame.is_some() || r.special_plan.is_some() || r.ground_plan.is_some())
}

/// Whether the mod has stopped the partner's AI for this exchange, waiting for the return.
#[cfg(feature = "partner_test")]
pub fn is_held() -> bool {
    REP.lock().map_or(false, |r| r.held)
}

/// The opponent the pass hit, or -1.
pub fn target_entry() -> i32 {
    REP.lock().map_or(-1, |r| r.target.unwrap_or(-1))
}

/// From P1's fighter hook, once a frame: Move Start, First Hitbox, and whether P1 is throwing.
pub unsafe fn on_p1_frame(boma: *mut BattleObjectModuleAccessor) {
    let now = frame_counter::ingame_frames();
    let Ok(mut r) = REP.lock() else { return };
    if r.began.is_none() {
        return;
    }
    #[cfg(feature = "partner_core_probe")]
    let _frame_timer = super::core_probe::FrameTimer::other();
    r.p1_x = PostureModule::pos_x(boma);
    let status = StatusModule::status_kind(boma);
    let attacking = is_attack_status(status);
    r.p1_throwing = status == *FIGHTER_STATUS_KIND_THROW;
    if (r.watch || r.p1_only) && r.contact.is_none() && !attacking {
        // An attack that whiffed isn't a pass: the next one starts over.
        r.move_start = None;
        r.first_hitbox = None;
    }
    if r.move_start.is_none() && attacking {
        r.move_start = Some(now);
        r.p1_kind = app::utility::get_kind(&mut *boma);
        r.p1_move = p1_ground_move(status);
        r.p1_lr = PostureModule::lr(boma);
        r.p1_y = PostureModule::pos_y(boma);
        r.p1_percent = DamageModule::damage(boma, 0);
    }
    if r.first_hitbox.is_none() && (0..8).any(|id| AttackModule::is_attack(boma, id, false)) {
        r.first_hitbox = Some(now);
    }
}

/// From each opponent's fighter hook, once a frame: which of them the pass hit, then for that one the launch to plan on and
/// what the return did. `partner_hit` is whether the partner's current move has connected.
pub unsafe fn on_opponent_frame(boma: &mut BattleObjectModuleAccessor, entry: i32, partner_hit: bool) {
    let now = frame_counter::ingame_frames();
    let Ok(mut r) = REP.lock() else { return };
    if r.began.is_none() {
        return;
    }
    #[cfg(feature = "partner_core_probe")]
    let _frame_timer = super::core_probe::FrameTimer::other();
    let damage = DamageModule::damage(boma, 0);
    let rose_by = r.damage[entry as usize].replace(damage).map_or(0.0, |before| damage - before);
    let rose = rose_by > 0.01;
    // A hit before the return's attack is the pass. In Whole Drill only you can hit them, and the first hit counts. At The
    // Hit, the partner's AI can hit them too, so it has to be your move, and the latest hit counts until it's taken over.
    let open = r.contact.is_none() || (r.watch && r.taken.is_none());
    let color = WorkModule::get_int(boma, *FIGHTER_INSTANCE_WORK_ID_INT_ATTACKER_COLOR);
    if rose && r.attack_frame.is_none() && open && (!(r.watch || r.p1_only) || color == P1_ATTACKER_COLOR || r.p1_throwing) {
        r.target = Some(entry);
        r.contact = Some(now);
        r.launch_final = None;
        r.fan.clear();
        r.fan_shapes.clear();
        r.fan_jostle.clear();
        r.fan_checks = 0;
        r.fan_last = [b'-'; 9];
        r.hitlag_end = None;
        r.fan_decided = false;
        r.early = None;
        r.tc_x1 = None;
        r.tc_flight = None;
        r.tc_tried = false;
        r.tc_job = None;
        r.target_was_launched = false;
        r.target_landed_at = None;
        r.busy_frames = 0;
        r.attacker_color = color;
        if r.watch && rep::state() == rep::RepState::Idle {
            rep::begin_watched();
        }
    }
    if r.contact.is_none() && (entry as usize) < r.opps.len() {
        let mut param = |name: &str| WorkModule::get_param_float(boma, hash40(name), 0);
        let t = KbTarget {
            weight: param("weight"),
            air_accel_y: param("air_accel_y"),
            air_speed_y_stable: param("air_speed_y_stable"),
            air_brake_y: param("air_brake_y"),
            damage_fly_top_air_accel_y: param("damage_fly_top_air_accel_y"),
            damage_fly_top_speed_y_stable: param("damage_fly_top_speed_y_stable"),
        };
        r.opps[entry as usize] = Some(Opp {
            x: PostureModule::pos_x(boma),
            y: PostureModule::pos_y(boma),
            percent: damage,
            grounded: StatusModule::situation_kind(boma) == *SITUATION_KIND_GROUND,
            t,
        });
    }
    if r.target != Some(entry) {
        return;
    }
    r.target_x = PostureModule::pos_x(boma);
    r.target_x_at = now;
    r.target_grounded = StatusModule::situation_kind(boma) == *SITUATION_KIND_GROUND;
    if r.target_grounded && r.launch_final.is_some() && r.target_landed_at.is_none() {
        r.target_landed_at = Some(now);
    }
    if r.attack_frame.is_some() && r.target_held.is_none() && is_held_target(StatusModule::status_kind(boma)) {
        r.target_held = Some(now);
    }
    let energy = KineticModule::get_energy(boma, *FIGHTER_KINETIC_ENERGY_ID_DAMAGE) as *mut app::KineticEnergy;
    let (launch_x, launch_y) = (KineticEnergy::get_speed_x(energy), KineticEnergy::get_speed_y(energy));
    let stopped = StopModule::is_stop(boma);
    let launched = (launch_x != 0.0 || launch_y != 0.0) && !stopped;
    let was_launched = core::mem::replace(&mut r.target_was_launched, launched);

    // On the hit (hitlag, with the launch already set): the flight for each DI it may get, to plan on before the DI shows.
    if r.planning && r.contact.is_some() && r.launch_final.is_none() && r.fan.is_empty() && stopped && (launch_x != 0.0 || launch_y != 0.0) {
        let start = Instant::now();
        let on_hit = flight::read_launch(boma);
        let hold = flight::hitlag_left(boma);
        r.hitlag_read = hold as i64;
        r.fan_hit = now;
        r.target_percent = damage;
        r.target_weight = WorkModule::get_param_float(boma, hash40("weight"), 0);
        r.target_gravity = WorkModule::get_param_float(boma, hash40("air_accel_y"), 0);
        for stick in DI_FAN {
            let flown = predict(&hitlag_end_from_hit(&on_hit, stick), PREDICT_FRAMES, |from, to| flight::ground(boma, from, to));
            let mut f = FanFlight { path: Vec::with_capacity(hold as usize + flown.frames.len()), stun: Vec::new(), lands: None };
            for _ in 0..hold {
                f.path.push((on_hit.x, on_hit.y));
                f.stun.push(on_hit.hitstun);
            }
            f.path.extend(flown.frames.iter().map(|p| (p.x, p.y)));
            f.stun.extend(flown.frames.iter().map(|p| p.hitstun_left));
            f.lands = match flown.contact {
                Some((n, Contact::Floor)) => Some(hold as usize + n - 1),
                _ => None,
            };
            r.fan.push(f);
        }
        // Its hurtboxes on those frames from its hurtbox file: the guess stood in before, and against a small target (Squirtle on the
        // box, 2026-11-15) the early jump it chose couldn't reach once the real hurtboxes were planned against (12 of 30 out of reach).
        let len = r.fan.iter().map(|f| f.path.len()).max().unwrap_or(0);
        let rr: &mut Rep = &mut r;
        if hurt::ahead_from(boma, len, hold as usize, &mut rr.fan_shapes, &mut rr.fan_jostle) == hurt::Source::File {
            if let Some(last) = rr.fan_shapes.iter().rposition(|s| s.is_some()) {
                for s in rr.fan_shapes.iter_mut().skip(last + 1) {
                    *s = Some(Vec::new());
                }
            }
        } else {
            rr.fan_shapes.clear();
            rr.fan_jostle.clear();
        }
        r.fan_us = us_since(start);
    }
    if !r.fan.is_empty() && r.hitlag_end.is_none() && !stopped {
        r.hitlag_end = Some(now);
    }
    // The two-calculation return (`two_calc`): the flight the target will take, worked out in its hitlag once its slide shows, for the
    // first plan's search to run on before the launch is final.
    if r.planning && !r.fan.is_empty() && r.launch_final.is_none() && stopped && two_calc_on() {
        if let Some(c) = r.contact {
            if now == c + 1 {
                r.tc_x1 = Some(PostureModule::pos_x(boma));
            } else if now == c + 2 && r.tc_flight.is_none() {
                if let Some(x1) = r.tc_x1 {
                    tc_predict(&mut r, boma, x1, now);
                }
            }
        }
    }

    // At The Hit, a hit is the return's only if the partner made it: her own attack connected, or (the Phantom, Din's Fire: a
    // weapon's hit isn't hers) the game credits it to her entry. On the Switch the Phantom's kick landed on its planned frame in 19
    // of 19 reps that counted none of them (`ath-nayru`, 2026-11-14).
    let attackers = WorkModule::get_int(boma, *FIGHTER_INSTANCE_WORK_ID_INT_SUCCEED_ATTACKER_ENTRY_ID);
    // Olimar's forward, back, up and down airs hit with the lead Pikmin, an article of his: its hit is credited to his entry too.
    let pikmin_air = r.special.is_none() && PARTNER_KIND.load(Relaxed) == *FIGHTER_KIND_PIKMIN && r.chosen.aerial != Aerial::Nair;
    // A ground special that throws a projectile (`gdetach`, TAIGA-1-US-28): its hit is the projectile's, credited to her entry. The
    // PC lane's first run (us28a, 2026-11-27) had Mario's Fireball land on the target in all 5 planned reps, counted in none.
    let projectile = r.ground_hit.map_or(false, |h| partner_kit().ground_motion(h.mv).detach > 0);
    let weapon = pikmin_air || projectile || matches!(r.special, Some(Special::Phantom) | Some(Special::DinsFire));
    let by_partner = partner_hit || (weapon && (0..8).contains(&r.partner) && attackers & (1 << r.partner) != 0);
    if rose && r.attack_frame.is_some() {
        r.hit_attackers = attackers;
    }
    if rose && r.attack_frame.is_some() && r.hit.is_none() && (!r.watch || by_partner) {
        // Nayru's Love's multi-hits (2%, 2.1 fresh) come before its last hit (5% or 4%): the last is the return's. So do an
        // aerial's holds (Pit's neutral air's 0.7% loop before its 4.5%: `Move::holds`): the hit is the one after them.
        let held = r.special.is_none() && r.attack.holds_with(rose_by);
        if held || (r.special == Some(Special::NayrusLove) && rose_by < NAYRU_MULTI_BELOW) {
            r.multi_hits += 1;
        } else {
            r.hit = Some((now, rose_by));
            r.hit_target_x = PostureModule::pos_x(boma);
            if let Some(&fighter) = [FighterId::Player, FighterId::CPU, FighterId::CPU2, FighterId::CPU3].get(r.partner as usize) {
                if let Some(partner) = try_get_module_accessor(fighter) {
                    if StatusModule::status_kind(partner) == *FIGHTER_STATUS_KIND_ATTACK_AIR {
                        r.hit_motion = Some(MotionModule::frame(partner).floor().max(0.0) as u32 + 1);
                    }
                }
            }
        }
    } else if rose && by_partner && r.hit.map_or(false, |(f, _)| now > f) {
        r.after_hits += 1;
    }
    // Its hurtboxes for each animation frame of its flight, to plan against next time it's in this animation.
    let in_hitstun = WorkModule::get_float(boma, *FIGHTER_INSTANCE_WORK_ID_FLOAT_DAMAGE_REACTION_FRAME) > 0.0;
    if !stopped && (launched || in_hitstun) {
        hurt::remember(boma, &mut r.scratch);
    }
    if let Some((hit_frame, _)) = r.hit {
        // The launch the hit set, in its hitlag (`hit_sent`).
        if r.hit_sent.is_none() && stopped && now > hit_frame && (launch_x != 0.0 || launch_y != 0.0) {
            r.hit_sent = Some((launch_x, launch_y));
        }
        // Which way the return sent it: its launch once final, after the hitlag.
        r.stopped_since_hit |= stopped && now > hit_frame;
        if r.sent_x.is_none() && r.stopped_since_hit && launched && was_launched {
            r.sent_x = Some(launch_x);
            r.sent_y = Some(launch_y);
        }
        return;
    }
    if r.planning && r.contact.is_some() && r.launch_final.is_none() && launched && was_launched {
        let start = Instant::now();
        let launch = flight::read_launch(boma);
        let predicted = predict(&launch, PREDICT_FRAMES, |from, to| flight::ground(boma, from, to));
        r.path.clear();
        r.path.extend(predicted.frames.iter().map(|f| (f.x, f.y)));
        r.stun.clear();
        r.stun.extend(predicted.frames.iter().map(|f| f.hitstun_left));
        r.target_percent = damage;
        r.target_weight = WorkModule::get_param_float(boma, hash40("weight"), 0);
        r.target_gravity = WorkModule::get_param_float(boma, hash40("air_accel_y"), 0);
        r.lands = match predicted.contact {
            Some((n, Contact::Floor)) => Some(n - 1),
            _ => None,
        };
        // Its tumble plays on past its hitstun, to the animation's end, and the hurtboxes worked out for those frames are the game's
        // (Switch 1, 2026-11-14: 5 frames past hitstun, to 0.0000; SSBU Reversing Agent docs/PARTNER_SLINGSHOT.md). `ahead` stops
        // at the animation's end. Past it the target changes animation into one the file doesn't have: with hurtboxes from a file,
        // those frames count as out of reach (an empty shape) instead of the guess, which reached 4 above a real Mario there and
        // planned 30 slingshots that all missed. Remembered hurtboxes keep the guess where none was seen, as before.
        let rr: &mut Rep = &mut r;
        let source = hurt::ahead(boma, rr.path.len(), &mut rr.shapes, &mut rr.jostle);
        r.shapes_from = source.name();
        if source == hurt::Source::File {
            if let Some(last) = r.shapes.iter().rposition(|s| s.is_some()) {
                for s in r.shapes.iter_mut().skip(last + 1) {
                    *s = Some(Vec::new());
                }
            }
        }
        r.target_motion = MotionModule::motion_kind(boma);
        r.launch_final = Some(now);
        // The offline replay's target (the agent repo, 2026-11-19): the flight, its hitstun and the pose its hurtboxes come from.
        #[cfg(feature = "partner_test")]
        {
            let path: Vec<String> = r.path.iter().map(|(x, y)| format!("{x},{y}")).collect();
            let stun: Vec<String> = r.stun.iter().map(|v| v.to_string()).collect();
            rep::note(format!(
                "PT f={} {} lands={} pct={} w={} g={} path={} stun={}",
                now,
                hurt::pose_state(boma),
                r.lands.map_or(-1, |l| l as i64),
                r.target_percent,
                r.target_weight,
                r.target_gravity,
                path.join(";"),
                stun.join(",")
            ));
        }
        r.predict_us = us_since(start);
        // How well the fan held the flight: its nearest member 20 frames on (path[19] is on now + 20).
        if let Some(&(x, y)) = r.path.get(19) {
            let i = (now + 20).wrapping_sub(r.fan_hit + 1) as usize;
            let nearest = r.fan.iter().enumerate().filter_map(|(k, f)| f.path.get(i).map(|p| (((p.0 - x).powi(2) + (p.1 - y).powi(2)).sqrt(), k)));
            if let Some((d, k)) = nearest.fold(None, |best: Option<(f32, usize)>, c| if best.map_or(true, |b| c.0 < b.0) { Some(c) } else { best }) {
                r.fan_err20 = d;
                r.fan_di = k as i64;
            }
        }
    }
}

fn publish(input: MappedInputs, air_kind: Option<i32>, r: &mut Rep, now: u32) {
    if r.first_input.is_none() && (input.buttons != NEUTRAL || input.lstick_x != 0 || input.lstick_y != 0) {
        r.first_input = Some(now + 1);
    }
    partner::publish(input, air_kind);
}

fn miss_message(miss: Miss, hit: &Hit) -> (&'static str, String) {
    match miss {
        Miss::TooLate(frames) => ("too_late", format!("Missed: too late by {}f (predicted)", frames)),
        Miss::OutOfReach(units) => ("out_of_reach", format!("Missed: out of reach by {:.0} (predicted)", units.max(1.0))),
        Miss::WrongHitbox => ("wrong_hitbox", format!("Missed: only {} reached (predicted)", other_boxes(hit))),
        Miss::WrongWay => ("wrong_way", "Missed: it would have gone the wrong way (predicted)".to_string()),
    }
}

/// How a rep that's over ended: the result for the log and the notice.
fn outcome(r: &mut Rep) -> (&'static str, String) {
    if let Some(p) = r.special_plan {
        return special_outcome(r, p);
    }
    if let Some(gh) = r.ground_hit {
        return ground_outcome(r, gh);
    }
    let reacted = match (r.first_input, r.stimulus_frame()) {
        (Some(input), Some(s)) => format!(" (+{}f)", input as i64 - s as i64),
        _ => String::new(),
    };
    // A split hit's damage is another way's too: which landed is the way the hit launched the target (`Hit::split`), down for one
    // that sends down: in its hitlag (`hit_sent`), else after it. Its launch unread (the rep over first), it goes by the damage alone.
    let sent_y = r.hit_sent.map(|(_, y)| y).or(r.sent_y);
    let wrong_way_sent = r.chosen.split && sent_y.map_or(false, |sy| (sy < 0.0) != (r.chosen.sends == Sends::Down));
    let (result, message) = if let Some((frame, dealt)) = r.hit {
        let named = chosen_landed(&r.choice, dealt, true, hit_attack_frame(r, frame), r.multi_hits);
        // A chosen hit with a window of its own (not "Full") counts only if nothing of the move hit after it.
        let followed = r.after_hits > 0 && r.choice.iter().any(|c| Some(&c.name) == named.as_ref() && !c.windows.is_empty());
        let off = if r.choice.is_empty() { dealt < r.attack.wanted_from || dealt >= r.attack.wanted_below } else { named.is_none() };
        if followed {
            ("wrong_hitbox", format!("Wrong hitbox: {} landed, then a later hit too", named.clone().unwrap_or_default()))
        } else if off || wrong_way_sent {
            ("wrong_hitbox", format!("Wrong hitbox: {}", other_boxes(&r.chosen)))
        } else {
            let way = match r.attack.sends {
                Sends::Up | Sends::Down => match sent_y {
                    Some(sy) if sy > 0.0 => ", up",
                    Some(_) => ", down",
                    None => "",
                },
                _ => match r.sent_x.map(|sx| (sx > 0.0) == (r.p1_x > r.target_x)) {
                    Some(true) => ", toward you",
                    Some(false) => ", away from you",
                    None => "",
                },
            };
            let name = named.map_or_else(|| move_name(&r.chosen).1.to_string(), |n| format!("{} {}", move_name(&r.chosen).1, n));
            ("hit", format!("{}{}{}", name, way, reacted))
        }
    } else if r.multi_hits > 0 {
        // Its holds met the target and the last hit didn't: dropped, or never caught.
        ("multi_only", format!("Missed: only {} of the multi-hit", r.multi_hits))
    } else if r.blind && !r.planning {
        ("unplanned", "Missed (planning off)".to_string())
    } else if r.blind {
        ("no_pass", "No pass landed".to_string())
    } else if let Some(miss) = r.plan_miss {
        miss_message(miss, &r.chosen)
    } else if landed_first(r) {
        ("target_landed", "Missed: the target landed".to_string())
    } else {
        ("out_of_reach", "Missed: out of reach".to_string())
    };
    r.result = result;
    (result, message)
}

/// Whether the target was down before the attack's last active frame showed. A target that lands after a miss is out of
/// reach: on the Switch, Mario landed 7 frames after hits planned with 0.15 units to spare that missed.
fn landed_first(r: &Rep) -> bool {
    let last_box = r.attack.boxes.iter().map(|b| b.frame).max().unwrap_or(0);
    match (r.target_landed_at, r.attack_frame) {
        (Some(landed), Some(attack)) => landed <= attack + last_box,
        (Some(_), None) => true,
        _ => false,
    }
}

fn end(r: &mut Rep, result: &'static str, message: &str) -> Option<(&'static str, String)> {
    r.result = result;
    partner::publish(MappedInputs::empty(), None);
    Some((result, message.to_string()))
}

enum Watched {
    Wait,
    Over(&'static str, String),
    Take,
}

fn no_return(miss: Option<Miss>, hit: &Hit) -> String {
    match miss {
        Some(Miss::TooLate(_)) => "No return: too late".to_string(),
        Some(Miss::OutOfReach(_)) => "No return: out of reach".to_string(),
        Some(Miss::WrongHitbox) => format!("No return: only {} reached", other_boxes(hit)),
        Some(Miss::WrongWay) => "No return: it wouldn't have gone your way".to_string(),
        None => "No return".to_string(),
    }
}

/// The head start (TAIGA-1-US-21): E_pre and pre-positioning (g:) searched on the plan worker from your move's start, with what they
/// will read on their frame (the gate's), so that frame only checks. Measured first (`HS` lines, 2026-11-28): before the hit nothing
/// they read moved, 14 frames ahead. Live in every build since 2026-11-28 (the user: "put it on a human build"), after a shadow run
/// and a live run on Switch 1 with the same plans. Test builds can set it off, shadow or live with
/// sd:/ultimate/TrainingModpack/partner/headstart.txt ("off", "shadow"; anything else or none: live), read once a boot.
/// - Shadow: the frame waits for the worker's answers, searches as before, and notes whether the inputs and the answers were the same
///   and how long it waited (`HT` lines, test builds).
/// - Live: the worker's answer is taken when the inputs are the same, text for text (`early_key`, `pre_key`); otherwise the search
///   runs here as before. The same inputs, the same code: the same answer.
const HS_OFF: u8 = 0;
const HS_SHADOW: u8 = 1;
const HS_LIVE: u8 = 2;
static HS_MODE: Lazy<u8> = Lazy::new(|| {
    #[cfg(feature = "partner_test")]
    {
        match std::fs::read_to_string("sd:/ultimate/TrainingModpack/partner/headstart.txt").unwrap_or_default().trim() {
            "off" => HS_OFF,
            "shadow" => HS_SHADOW,
            _ => HS_LIVE,
        }
    }
    #[cfg(not(feature = "partner_test"))]
    {
        HS_LIVE
    }
});

/// One search's answer from the worker: its job, the answer, the arcs' share counts, how long it took there and when it was done.
struct HsPart<T> {
    id: u64,
    out: T,
    share: [u32; 4],
    us: u32,
    done: Instant,
    /// What its plans compared your position and the run rooms against (the head start at the hit).
    track: Option<std::sync::Arc<Track>>,
}

static HS_PRE: Mutex<Option<HsPart<EarlyOut>>> = Mutex::new(None);
static HS_G: Mutex<Option<HsPart<(PickOut, Cost)>>> = Mutex::new(None);
/// The job the worker is on (0: none), the next job's number, and when the job it's on began.
static HS_RUNNING: AtomicU64 = AtomicU64::new(0);
static HS_NEXT: AtomicU64 = AtomicU64::new(1);
static HS_BEGUN: Mutex<Option<(u64, Instant)>> = Mutex::new(None);
/// The head start's inputs as text, made on the worker first thing in its job (`hs_send`): (job, E_pre's, pre-positioning's).
static HS_KEYS: Mutex<Option<(u64, Option<String>, Option<String>)>> = Mutex::new(None);

/// The text of job `job`'s inputs (`pre`: E_pre's, else pre-positioning's), waited for while the worker is on that job (raised
/// meanwhile). None: the job hasn't begun (its answer couldn't be ready either), or no such search in it.
fn hs_sent_key(job: u64, pre: bool) -> Option<String> {
    let get = || {
        HS_KEYS.try_lock().ok().and_then(|k| k.as_ref().filter(|k| k.0 == job).map(|k| if pre { k.1.clone() } else { k.2.clone() }))
    };
    let begun = Instant::now();
    let mut boosted = false;
    let got = loop {
        if let Some(k) = get() {
            break k;
        }
        if HS_RUNNING.load(Relaxed) != job {
            break get().flatten();
        }
        if begun.elapsed() > std::time::Duration::from_secs(3) {
            break None;
        }
        if !boosted {
            super::plan_worker::boost(true);
            boosted = true;
        }
        std::thread::sleep(std::time::Duration::from_micros(200));
    };
    if boosted {
        super::plan_worker::boost(false);
    }
    got
}

/// An `HT` line in the drill log (test builds; nothing otherwise).
fn hs_log(now: u32, what: String) {
    #[cfg(feature = "partner_test")]
    rep::note_early(format!("HT f={now} {what}"));
    #[cfg(not(feature = "partner_test"))]
    let _ = (now, what);
}

/// `t` from `from`, in microseconds (negative: before).
fn rel_us(t: Instant, from: Instant) -> i64 {
    if t >= from {
        t.duration_since(from).as_micros() as i64
    } else {
        -(from.duration_since(t).as_micros() as i64)
    }
}

/// Where two texts first differ, with a little of each there (spaces as `_`), for the log.
fn text_diff(a: &str, b: &str) -> String {
    let i = a.bytes().zip(b.bytes()).position(|(x, y)| x != y).unwrap_or(a.len().min(b.len()));
    let cut = |s: &str| s.get(i.saturating_sub(30)..(i + 50).min(s.len())).unwrap_or("?").replace(' ', "_");
    format!("at={i} now={} sent={}", cut(a), cut(b))
}

/// From your move's start, before the gate (`Rep::gate`): E_pre's and pre-positioning's inputs as they will be on the gate's frame
/// (`for_f`), gathered now on a copy of the rep, and their searches handed to the plan worker (E_pre's first). Once a rep.
#[allow(clippy::too_many_arguments)]
unsafe fn hs_send(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, vx: f32, lr: f32, status: i32) {
    if *HS_MODE == HS_OFF || r.hs_sent || r.ground_move.is_some() || r.early_pre_tried || r.contact.is_some() {
        return;
    }
    let (Some(_), Some(_), Some(gate)) = (r.move_start, r.p1_move, r.gate()) else { return };
    if now + 1 >= gate {
        return;
    }
    r.hs_sent = true;
    let for_f = gate - 1;
    // A hit predicted on or before the gate's frame: there E_pre doesn't run (the hit's own early return does) and pre-positioning
    // reads what the hit changed (where you are, the target as last seen), so a search started now would be thrown away (Switch
    // 1, 2026-11-28: 12 of 18 jobs, the fast moves).
    if let Some(hit_f) = hit_frame_ahead(r).filter(|&f| f <= for_f) {
        hs_log(now, format!("skip hit_f={hit_f} for_f={for_f}"));
        return;
    }
    let started = Instant::now();
    let mut snap = Box::new(r.clone());
    let pre = early_gather(&mut snap, boma, for_f, x, vx, lr, status).ok();
    let g = if r.prepos_tried { None } else { pre_gather(&mut snap, boma, for_f, x, lr, status).ok() };
    let gather_us = us_since(started);
    if pre.is_none() && g.is_none() {
        hs_log(now, format!("none for_f={for_f} gather_us={gather_us}"));
        return;
    }
    let id = HS_NEXT.fetch_add(1, Relaxed);
    let (has_pre, has_g) = (pre.is_some(), g.is_some());
    let keys = "worker".to_string();
    let sent = super::plan_worker::submit(Box::new(move || {
        HS_RUNNING.store(id, Relaxed);
        if let Ok(mut b) = HS_BEGUN.lock() {
            *b = Some((id, Instant::now()));
        }
        let mut snap = snap;
        // TAIGA-1-US-42: the inputs' text made here, not on your move's first frame (9-20 ms there on Switch 1, a dropped frame): on
        // the copy as gathered, before either search changes it.
        let pre_k = pre.as_ref().map(|e| early_key(&mut snap, e));
        let g_k = g.as_ref().map(|p| pre_key(&mut snap, p));
        if let Ok(mut k) = HS_KEYS.lock() {
            *k = Some((id, pre_k, g_k));
        }
        if let Some(e) = pre {
            let t = Instant::now();
            let share = ArcShare::begin();
            let out = early_compute(&mut snap, &e);
            let stats = share.stats();
            drop(share);
            let part = HsPart { id, out, share: stats, us: us_since(t), done: Instant::now(), track: None };
            if let Ok(mut s) = HS_PRE.lock() {
                *s = Some(part);
            }
        }
        if let Some(p) = g {
            let t = Instant::now();
            let share = ArcShare::begin();
            let mut cost = NO_COST;
            let out = pre_compute(&mut snap, &p, &mut cost);
            let stats = share.stats();
            drop(share);
            let part = HsPart { id, out: (out, cost), share: stats, us: us_since(t), done: Instant::now(), track: None };
            if let Ok(mut s) = HS_G.lock() {
                *s = Some(part);
            }
        }
        HS_RUNNING.store(0, Relaxed);
    }));
    if sent {
        r.hs_job = Some(id);
    }
    let (was, prio) = super::plan_worker::priorities();
    hs_log(now, format!("sent job={id} for_f={for_f} pre={} g={} gather_us={gather_us} keys={keys} ok={} mode={} prio={was}->{prio}",
                        has_pre as u8, has_g as u8, sent as u8, *HS_MODE));
}

/// TAIGA-1-US-42, the head start at the hit: when your hit comes before the gate (the fast moves: contact 8 frames before it on
/// Switch 1), E_hit's search runs on the gate's frame. Its inputs exist from the hit: the fan is fixed, the partner is held. Two
/// drift in the hitlag: your position (you creep by the jostle push) and the run room (the target slides out of your body). So from
/// the hit, E_hit's inputs as they will be on its frame (`for_f`) are gathered on a copy of the rep and its search handed to the
/// plan worker, noting what its plans compare those two against (`Track`). On E_hit's frame it's taken (`ah_take`) if the other
/// inputs are the same text and your position and each room now fall on the same side of everything compared. Once a rep.
#[allow(clippy::too_many_arguments)]
unsafe fn ah_send(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, vx: f32, lr: f32, status: i32) {
    // With the helpers only (`PAR_MODE`: live in every build since Playtest Build 5; a test build's parallel.txt can set it off):
    // it was measured with them.
    if *HS_MODE == HS_OFF || *PAR_MODE == PAR_OFF || r.ah_sent || r.ground_move.is_some() || r.early_hit_tried || r.fan.is_empty()
        || r.launch_final.is_some()
    {
        return;
    }
    let Some(gate) = r.gate() else { return };
    if now + 1 >= gate {
        return;
    }
    // The target slides out of your body in the hitlag (Switch 1: 0.76 units, the run room with it, and the plans differed). Where
    // the slide ends comes from its x on contact + 1 and + 2 (`knockback::slide_end`): the rooms are gathered with it there. The
    // `Track` still checks them against the rooms on E_hit's frame, so a wrong guess only loses the head start.
    let (Some(c), Some(t)) = (r.contact, r.target) else { return };
    let Some(tx) = entry_x(t) else { return };
    if now <= c + 1 {
        r.ah_x1 = Some(tx);
        return;
    }
    let Some(x1) = r.ah_x1 else { return };
    r.ah_sent = true;
    let for_f = gate - 1;
    let started = Instant::now();
    let mut snap = Box::new(r.clone());
    let mut e = match early_gather(&mut snap, boma, for_f, x, vx, lr, status) {
        Ok(e) => e,
        Err(_) => {
            hs_log(now, format!("AH none for_f={for_f}"));
            return;
        }
    };
    let x_end = slide_end(x1, tx, r.hitlag_read.max(0) as u32 + 1);
    let grounded = entry_grounded(t);
    let room_at = |facing: f32, st: i32| {
        let room = run_room_skipping(r.partner, Some(t), x, facing, st);
        let ahead = (x_end - x) * facing;
        if st == *FIGHTER_STATUS_KIND_WAIT && grounded && ahead > 0.0 {
            room.min((ahead - RUN_CLEARANCE).max(0.0))
        } else {
            room
        }
    };
    let wait = *FIGHTER_STATUS_KIND_WAIT;
    e.room = [room_at(lr, status), room_at(-lr, status)];
    e.room_wait = [room_at(lr, wait), room_at(-lr, wait)];
    let gather_us = us_since(started);
    let id = HS_NEXT.fetch_add(1, Relaxed);
    let keylen = "worker";
    r.ah_you = e.you_x;
    r.ah_rooms = [e.room[0], e.room[1], e.room_wait[0], e.room_wait[1]];
    // On the helpers (a background batch of one task, whose search the other helpers help with), not the plan worker: there the
    // two-calculation return's job, sent on the same frame, replaced it before it began (Switch 1: 6 of 12).
    let state = Mutex::new(Some((snap, e)));
    let sent = super::plan_pool::spawn(1, Box::new(move |_| {
        let Some((snap, e)) = state.lock().ok().and_then(|mut s| s.take()) else { return };
        HS_RUNNING.store(id, Relaxed);
        if let Ok(mut b) = HS_BEGUN.lock() {
            *b = Some((id, Instant::now()));
        }
        let mut snap = snap;
        // The inputs' text here, not on the game's thread (as `hs_send`'s), before the search changes the copy.
        let key = early_key_masked(&mut snap, &e);
        if let Ok(mut k) = HS_KEYS.lock() {
            *k = Some((id, Some(key), None));
        }
        let track = std::sync::Arc::new(Track::default());
        snap.track = Some(track.clone());
        let t = Instant::now();
        let share = ArcShare::begin();
        let out = early_compute(&mut snap, &e);
        let stats = share.stats();
        drop(share);
        let part = HsPart { id, out, share: stats, us: us_since(t), done: Instant::now(), track: Some(track) };
        if let Ok(mut s) = HS_PRE.lock() {
            *s = Some(part);
        }
        HS_RUNNING.store(0, Relaxed);
    }))
    .is_some();
    if sent {
        r.ah_job = Some(id);
    }
    hs_log(now, format!("AH sent job={id} for_f={for_f} gather_us={gather_us} keylen={keylen} ok={} you={} rooms={:?} slide={x1}->{tx}->{x_end}",
                        sent as u8, r.ah_you, r.ah_rooms));
}

/// A fighter's x by its entry, if it's in the match.
unsafe fn entry_x(entry: i32) -> Option<f32> {
    let fighter = [FighterId::Player, FighterId::CPU, FighterId::CPU2, FighterId::CPU3].get(entry as usize)?;
    try_get_module_accessor(*fighter).map(|b| PostureModule::pos_x(b))
}

/// Whether a fighter is on the ground, by its entry.
unsafe fn entry_grounded(entry: i32) -> bool {
    let Some(fighter) = [FighterId::Player, FighterId::CPU, FighterId::CPU2, FighterId::CPU3].get(entry as usize) else { return false };
    try_get_module_accessor(*fighter).map_or(false, |b| StatusModule::situation_kind(b) == *SITUATION_KIND_GROUND)
}

/// E_hit's inputs as text (`early_key`) with your position and the run rooms left out: the head start at the hit checks those by
/// what its plans compared them against (`Track`).
fn early_key_masked(rr: &mut Rep, e: &EarlyIn) -> String {
    let mut m = e.clone();
    m.you_x = 0.0;
    m.room = [0.0; 2];
    m.room_wait = [0.0; 2];
    early_key(rr, &m)
}

/// On E_hit's frame: the head start's answer if its inputs were the same (`early_key_masked`) and its plans' comparisons hold for
/// your position and the rooms now (`Track::holds`). Live: only then. Shadow: given back whenever the text was the same (`holds`
/// logged), for `hs_pre_check` to hold against this frame's answer.
fn ah_take(r: &mut Rep, now: u32, e: &EarlyIn) -> Option<HsPart<EarlyOut>> {
    let job = r.ah_job.take()?;
    let sent = hs_sent_key(job, true)?;
    let t0 = Instant::now();
    let key = early_key_masked(r, e);
    let key_us = us_since(t0);
    if key != sent {
        hs_log(now, format!("AH E_hit job={job} same=0 key_us={key_us} keylen={} {}", key.len(), text_diff(&key, &sent)));
        return None;
    }
    let waited = Instant::now();
    let part = hs_wait(&HS_PRE, job);
    let wait_us = us_since(waited);
    let rooms_now = [e.room[0], e.room[1], e.room_wait[0], e.room_wait[1]];
    let pairs: Vec<(f32, f32)> = r.ah_rooms.iter().copied().zip(rooms_now).collect();
    let t1 = Instant::now();
    let track = part.as_ref().and_then(|p| p.track.clone());
    let holds = track.as_ref().map_or(false, |t| t.holds(e.you_x, &pairs));
    let holds_us = us_since(t1);
    let began = HS_BEGUN.try_lock().ok().and_then(|b| (*b).filter(|b| b.0 == job)).map(|b| rel_us(b.1, waited));
    hs_log(now, format!(
        "AH E_hit job={job} same=1 holds={} key_us={key_us} holds_us={holds_us} wait_us={wait_us} began={} done={} us={} you={}->{} rooms={:?}->{:?} \
         track={:?}",
        holds as u8,
        began.map_or("none".to_string(), |v| v.to_string()),
        part.as_ref().map_or("none".to_string(), |p| rel_us(p.done, waited).to_string()),
        part.as_ref().map_or(0, |p| p.us),
        r.ah_you,
        e.you_x,
        r.ah_rooms,
        rooms_now,
        track.as_ref().map(|t| t.size()),
    ));
    if holds || *HS_MODE == HS_SHADOW {
        part
    } else {
        None
    }
}

/// The frame your ground attack is predicted to hit on (`prepos::predict_hit`, as `pre_gather` predicts it): its start plus the
/// hitting box's frame, less one (Switch 1: Fsmash from 848, frame 19, contact 866; Ftilt from 1005, frame 7, contact 1011).
fn hit_frame_ahead(r: &Rep) -> Option<u32> {
    let (Some(start), Some(mv)) = (r.move_start, r.p1_move) else { return None };
    let p1_kit = kit_of(r.p1_kind)?;
    let (p1_x, p1_lr) = (r.p1_x, r.p1_lr);
    let o = r
        .opps
        .iter()
        .flatten()
        .filter(|o| (o.x - p1_x) * p1_lr > -3.0)
        .min_by(|a, b| (a.x - p1_x).abs().total_cmp(&(b.x - p1_x).abs()))
        .copied()?;
    let fighters = (0..4).filter(|&e| save_states::entry_is_active(e)).count();
    let scene = PreScene {
        p1_x,
        p1_y: r.p1_y,
        p1_lr,
        p1_percent: r.p1_percent,
        target_x: o.x,
        target_y: o.y,
        target_percent: o.percent,
        target_grounded: o.grounded,
        target: o.t,
        hitlag_keep: hitlag_keep(fighters),
    };
    let h = predict_hit(&p1_kit.ground_boxes, mv, &scene)?;
    Some(start + h.frame - 1)
}

/// The worker's answer for `job` from `slot`: waited for while the worker is on that job (raised to its first priority meanwhile).
/// None: the job hasn't begun (a newer one replaced it), ended without it, or took over 3 s.
fn hs_wait<T>(slot: &Mutex<Option<HsPart<T>>>, job: u64) -> Option<HsPart<T>> {
    let take = || slot.try_lock().ok().and_then(|mut s| if s.as_ref().map_or(false, |p| p.id == job) { s.take() } else { None });
    let begun = Instant::now();
    let mut boosted = false;
    let got = loop {
        if let Some(p) = take() {
            break Some(p);
        }
        if HS_RUNNING.load(Relaxed) != job {
            break take();
        }
        if !boosted {
            super::plan_worker::boost(true);
            boosted = true;
        }
        if begun.elapsed() > std::time::Duration::from_secs(3) {
            break None;
        }
        std::thread::sleep(std::time::Duration::from_micros(200));
    };
    if boosted {
        super::plan_worker::boost(false);
    }
    got
}

/// On E_pre's frame: the head start's answer, if its job searched what this frame's search reads (`early_key`: the same text). Live:
/// that answer, waited for if the worker's still on it. Shadow: the whole job waited for (so the search here doesn't share the arcs'
/// cache with the worker's), noted, and the answer given back to hold against this frame's (`hs_pre_check`).
fn hs_pre_take(r: &mut Rep, now: u32, e: &EarlyIn) -> Option<HsPart<EarlyOut>> {
    let job = r.hs_job?;
    let sent = hs_sent_key(job, true)?;
    let t0 = Instant::now();
    let key = early_key(r, e);
    let key_us = us_since(t0);
    let same = key == sent;
    let why = if same { String::new() } else { format!(" {}", text_diff(&key, &sent)) };
    if *HS_MODE == HS_LIVE && !same {
        hs_log(now, format!("E_pre job={job} same=0 key_us={key_us} keylen={}{why}", key.len()));
        return None;
    }
    let waited = Instant::now();
    let part = hs_wait(&HS_PRE, job);
    let pre_wait_us = us_since(waited);
    if *HS_MODE == HS_SHADOW && HS_RUNNING.load(Relaxed) == job {
        super::plan_worker::boost(true);
        while HS_RUNNING.load(Relaxed) == job && waited.elapsed() < std::time::Duration::from_secs(3) {
            std::thread::sleep(std::time::Duration::from_micros(200));
        }
        super::plan_worker::boost(false);
    }
    let began = HS_BEGUN.try_lock().ok().and_then(|b| (*b).filter(|b| b.0 == job)).map(|b| rel_us(b.1, waited));
    let g_done = HS_G.try_lock().ok().and_then(|g| g.as_ref().filter(|p| p.id == job).map(|p| (rel_us(p.done, waited), p.us)));
    hs_log(now, format!(
        "E_pre job={job} same={} key_us={key_us} keylen={} pre_wait_us={pre_wait_us} wait_us={} began={} pre_done={} pre_us={} g_done={} g_us={}{why}",
        same as u8,
        key.len(),
        us_since(waited),
        began.map_or("none".to_string(), |v| v.to_string()),
        part.as_ref().map_or("none".to_string(), |p| rel_us(p.done, waited).to_string()),
        part.as_ref().map_or(0, |p| p.us),
        g_done.map_or("none".to_string(), |v| v.0.to_string()),
        g_done.map_or(0, |v| v.1),
    ));
    if same {
        part
    } else {
        None
    }
}

/// E_pre's answer, as text: what it chose and what it searched (the work counts), not how long it took.
fn early_answer(o: &EarlyOut) -> String {
    format!("{:?}", (o.best, o.best_drop, o.move_only, &o.marks, o.last_hit, o.cost.calls, o.cost.arcs, o.cost.trials, o.cost.skipped, o.cost.checks))
}

/// Shadow: the worker's E_pre answer against this frame's.
fn hs_pre_check(_r: &mut Rep, now: u32, ahead: Option<HsPart<EarlyOut>>, out: &EarlyOut) {
    let Some(part) = ahead.filter(|_| *HS_MODE == HS_SHADOW) else { return };
    let (worker, here) = (early_answer(&part.out), early_answer(out));
    let diff = if worker == here { String::new() } else { format!(" {}", text_diff(&here, &worker)) };
    hs_log(now, format!("E job={} answer={}{diff}", part.id, if diff.is_empty() { "same" } else { "DIFF" }));
}

/// On pre-positioning's frame: as `hs_pre_take`, for its search (`pre_key`).
fn hs_g_take(r: &mut Rep, now: u32, p: &PreIn) -> Option<HsPart<(PickOut, Cost)>> {
    let job = r.hs_job?;
    let sent = hs_sent_key(job, false)?;
    let t0 = Instant::now();
    let key = pre_key(r, p);
    let key_us = us_since(t0);
    let same = key == sent;
    let why = if same { String::new() } else { format!(" {}", text_diff(&key, &sent)) };
    if *HS_MODE == HS_LIVE && !same {
        hs_log(now, format!("g job={job} same=0 key_us={key_us} keylen={}{why}", key.len()));
        return None;
    }
    let waited = Instant::now();
    let part = hs_wait(&HS_G, job);
    hs_log(now, format!(
        "g job={job} same={} key_us={key_us} keylen={} wait_us={} done={} g_us={}{why}",
        same as u8,
        key.len(),
        us_since(waited),
        part.as_ref().map_or("none".to_string(), |p| rel_us(p.done, waited).to_string()),
        part.as_ref().map_or(0, |p| p.us),
    ));
    if same {
        part
    } else {
        None
    }
}

/// Pre-positioning's answer, as text (`early_answer`'s way).
fn pick_answer(o: &PickOut, c: &Cost) -> String {
    format!("{:?}", (o.stay, o.chosen, &o.stay_note, o.last_hit, &o.drop_hop, c.calls, c.arcs, c.trials, c.skipped, c.checks))
}

/// Shadow: the worker's pre-positioning answer against this frame's.
fn hs_g_check(_r: &mut Rep, now: u32, ahead: Option<HsPart<(PickOut, Cost)>>, out: &PickOut, cost: &Cost) {
    let Some(part) = ahead.filter(|_| *HS_MODE == HS_SHADOW) else { return };
    let (worker, here) = (pick_answer(&part.out.0, &part.out.1), pick_answer(out, cost));
    let diff = if worker == here { String::new() } else { format!(" {}", text_diff(&here, &worker)) };
    hs_log(now, format!("g job={} answer={}{diff}", part.id, if diff.is_empty() { "same" } else { "DIFF" }));
}

/// TAIGA-1-US-21, measuring a head start for the searches before the launch (E_pre, g:, E_hit, h:): would a search started frames
/// early on the plan worker, with its trigger frame's number, have read what it reads at its trigger frame? Each frame from your
/// move's start until the launch is final, an `HS` line with a hash of each part those searches read:
/// - P, the partner: where, its speed along, facing, status, on the ground or not, in hitstun, whether it can jump, a passable floor
///   under it, and its dash's frame while dashing;
/// - O, the other fighters: on the ground or not and where along (`run_room`);
/// - A, your move: where you are, facing, percent, fighter, move, its start, first box and contact;
/// - T, the opponents as last seen (`opps`) and the target's percent, weight and gravity;
/// - F, the hit's DI fan (`fan`, shapes, jostle boxes), its hit frame, hitlag and the launch's final frame;
/// - R, the rep's state the kit and the moves come from (jumps, moves, short hop, double jump and fast fall frames, the hop's
///   table, the jostle push, the stimulus and reaction, a move chosen before the hit);
/// - S, the stage's floors.
/// The frame's number itself is left out: a head start would plan with the trigger frame's. Not covered: the hit-choice file and the
/// fighter kinds (the same for a session), and walls (`flight::ground` rays; the stage doesn't move on Battlefield). Feature
/// `partner_hs_probe` (test builds only).
#[cfg(feature = "partner_hs_probe")]
unsafe fn hs_line(r: &Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, vx: f32, lr: f32, status: i32) {
    struct H(u64);
    impl H {
        fn new() -> H {
            H(0xcbf2_9ce4_8422_2325)
        }
        fn w(&mut self, v: u32) {
            for b in v.to_le_bytes() {
                self.0 ^= b as u64;
                self.0 = self.0.wrapping_mul(0x0000_0100_0000_01b3);
            }
        }
        fn f(&mut self, v: f32) {
            self.w(v.to_bits());
        }
        fn o(&mut self, v: Option<u32>) {
            match v {
                Some(v) => {
                    self.w(1);
                    self.w(v);
                }
                None => self.w(0),
            }
        }
        fn s(&mut self, t: &str) {
            self.w(t.len() as u32);
            for b in t.bytes() {
                self.w(b as u32);
            }
        }
        fn fs(&mut self, l: &[f32]) {
            self.w(l.len() as u32);
            for &v in l {
                self.f(v);
            }
        }
    }
    let y = PostureModule::pos_y(boma);
    let dashing = status == *FIGHTER_STATUS_KIND_DASH || status == *FIGHTER_STATUS_KIND_TURN_DASH;
    let mut p = H::new();
    p.f(x);
    p.f(y);
    p.f(vx);
    p.f(lr);
    p.w(status as u32);
    p.w(StatusModule::situation_kind(boma) as u32);
    p.w(is_in_hitstun(boma) as u32);
    p.w(WorkModule::is_enable_transition_term(boma, *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_JUMP_SQUAT) as u32);
    p.w(GroundModule::is_passable_ground(boma) as u32);
    if dashing {
        p.f(MotionModule::frame(boma));
    }
    let mut o = H::new();
    for (entry, fighter) in [FighterId::Player, FighterId::CPU, FighterId::CPU2, FighterId::CPU3].into_iter().enumerate() {
        if entry as i32 == r.partner || !save_states::entry_is_active(entry as i32) {
            continue;
        }
        let Some(other) = try_get_module_accessor(*fighter) else { continue };
        o.w(entry as u32);
        o.w(StatusModule::situation_kind(other) as u32);
        o.f(PostureModule::pos_x(other));
    }
    let mut a = H::new();
    a.f(r.p1_x);
    a.f(r.p1_y);
    a.f(r.p1_lr);
    a.f(r.p1_percent);
    a.w(r.p1_kind as u32);
    a.s(&format!("{:?}", r.p1_move));
    a.o(r.move_start);
    a.o(r.first_hitbox);
    a.o(r.contact);
    a.o(r.gate());
    let mut t = H::new();
    for opp in &r.opps {
        match opp {
            Some(op) => {
                t.w(1);
                t.f(op.x);
                t.f(op.y);
                t.f(op.percent);
                t.w(op.grounded as u32);
                t.s(&format!("{:?}", op.t));
            }
            None => t.w(0),
        }
    }
    t.f(r.target_percent);
    t.f(r.target_weight);
    t.f(r.target_gravity);
    let mut f = H::new();
    f.w(r.fan.len() as u32);
    for fl in &r.fan {
        f.w(fl.path.len() as u32);
        for &(px, py) in &fl.path {
            f.f(px);
            f.f(py);
        }
        f.fs(&fl.stun);
        f.o(fl.lands.map(|l| l as u32));
    }
    f.w(r.fan_shapes.len() as u32);
    for sh in &r.fan_shapes {
        match sh {
            Some(caps) => {
                f.w(caps.len() as u32 + 1);
                for c in caps {
                    for v in [c.ax, c.ay, c.bx, c.by, c.r, c.az, c.bz] {
                        f.f(v);
                    }
                }
            }
            None => f.w(0),
        }
    }
    f.w(r.fan_jostle.len() as u32);
    for j in &r.fan_jostle {
        match j {
            Some(b) => {
                f.w(1);
                f.fs(b);
            }
            None => f.w(0),
        }
    }
    f.w(r.fan_hit);
    f.w(r.hitlag_read as u32);
    f.w((r.hitlag_read >> 32) as u32);
    f.o(r.launch_final);
    let mut s = H::new();
    s.s(&format!("{:?}", r.jumps));
    s.s(&format!("{:?}", r.moves));
    s.s(&format!("{:?}", r.stimulus));
    s.w(r.reaction);
    s.w(r.partner as u32);
    s.w(r.short as u32);
    s.w(r.double_on);
    s.w(r.fast_fall_on);
    s.w(r.from_air as u32);
    s.w(r.double_back as u32);
    s.w(r.p1_only as u32);
    s.w(r.special.is_some() as u32);
    s.s(&format!("{:?}", r.ground_move));
    match r.prepos {
        Some(pp) => {
            s.w(1);
            s.w(pp.start);
            s.f(pp.way);
            s.w(pp.turn as u32);
            s.w(pp.dash as u32);
            s.w(pp.hold);
            s.w(pp.until);
        }
        None => s.w(0),
    }
    s.fs(&r.hop_table);
    s.fs(&r.air_hop);
    s.f(r.push_now.0);
    s.f(r.push_now.1);
    s.f(r.air_jostle_frame);
    s.w(r.air_jostle.len() as u32);
    let mut g = H::new();
    for (fy, x0, x1) in stage_floors(boma) {
        g.f(fy);
        g.f(x0);
        g.f(x1);
    }
    rep::note_early(format!(
        "HS f={now} P={:016x} O={:016x} A={:016x} T={:016x} F={:016x} R={:016x} S={:016x} px={x:.3} pvx={vx:.3} ps={status} ax={:.3} fan={}",
        p.0, o.0, a.0, t.0, f.0, s.0, g.0, r.p1_x, r.fan.len()
    ));
}

/// At The Hit, while the partner is still a CPU: whether this is the moment to take it for the return.
unsafe fn watch_step(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, vx: f32, lr: f32, vy: f32, vy_was: f32) -> Watched {
    let status = StatusModule::status_kind(boma);
    #[cfg(feature = "partner_hs_probe")]
    if r.move_start.is_some() && r.launch_final.is_none() {
        hs_line(r, boma, now, x, vx, lr, status);
    }
    // TAIGA-1-US-42: each core's idle time, every frame from your move's start (`core_probe`).
    #[cfg(feature = "partner_core_probe")]
    {
        super::core_probe::start();
        if r.move_start.is_some() {
            rep::note_early(super::core_probe::cp_line(now));
        }
    }
    let Some(contact) = r.contact else {
        hs_send(r, boma, now, x, vx, lr, status);
        if r.ground_move.is_none() && !r.early_pre_tried && r.gate().map_or(false, |g| now + 1 >= g) {
            if let Some(w) = early_return(r, boma, now, x, vx, lr, status) {
                return w;
            }
        }
        if r.ground_move.is_some() && r.move_start.is_some() {
            // A ground return plans from standing only: its AI is stopped as your move starts, so it's standing by the hit (on
            // MORTALITY a running or jumping CPU was still busy when the launch was final, 2026-11-22).
            hold(r, boma, now, status, false, true);
        } else if !r.prepos_tried && r.ground_move.is_none() {
            preposition(r, boma, now, x, lr, status);
        } else if let Some(p) = r.prepos {
            if now > p.until + PREPOS_GIVE_UP {
                // Your move didn't connect: the partner goes back to its AI.
                r.prepos = None;
                partner::set_owner(None);
                r.held = false;
            } else {
                prepos_input(r, now);
            }
        }
        return Watched::Wait;
    };
    if r.status_at_hit < 0 {
        r.status_at_hit = status;
    }
    let away = (r.p1_x - x) * lr <= 0.0;
    if let Some(mv) = r.ground_move {
        return watch_ground(r, boma, now, x, vx, lr, status, mv);
    }
    let options = choices(r.moves, away);
    // A special the Return Move row forces: only it is planned (no aerial, no going before the DI shows). From the row: At The Hit
    // keeps `special` unset until it takes one (`watch`).
    let forced = forced_special(r.moves).filter(|_| partner_is_zelda());
    // The row's aerial (for Auto, every aerial) has no hit the planner can plan with: the kit leaves it out (`FighterKit::skipped`:
    // boxes of one damage that send different ways can't be told apart by what they deal, as most down airs' meteor and Sakurai
    // boxes, or none of its boxes launches). There's nothing to wait for, so the partner isn't held and its AI goes on. Before, the
    // rep waited as if facing the wrong way, was let go near the end and logged busy once the AI ran: 511 of the box's first 7,471
    // rep-matrix reps (2026-11-18, SSBU Reversing Agent docs/PARTNER_CAST.md).
    if forced.is_none() && options.iter().all(Option::is_none) {
        let one_aerial = matches!(
            r.moves,
            PartnerMove::FORWARD_AIR | PartnerMove::BACK_AIR | PartnerMove::NEUTRAL_AIR | PartnerMove::UP_AIR | PartnerMove::DOWN_AIR
        );
        let message = if one_aerial { "No return: that move isn't in its kit" } else { "No return: no move in its kit sends your way" };
        return Watched::Over("no_move", message.to_string());
    }
    // Every move the row allows needs a turn from here: in the air that won't change.
    let wrong_round = options.iter().flatten().all(|&(_, turn)| turn);
    let Some(launched) = r.launch_final else {
        if !r.fan.is_empty() && forced.is_none() {
            if let Some(w) = watch_before_di(r, boma, now, x, vx, lr, status, options) {
                return w;
            }
        }
        // TAIGA-1-US-42: E_hit's search on the plan worker from now, for the gate's frame.
        ah_send(r, boma, now, x, vx, lr, status);
        // A hit that doesn't launch gives nothing to plan on.
        let waited = now.wrapping_sub(contact);
        if waited > NO_LAUNCH_FRAMES {
            return Watched::Over("no_launch", String::new());
        }
        // Walking to the spot chosen before the hit (`preposition`): on through the hitlag. A hit that came before the partner's
        // reaction (a tilt's, on its 9th or 10th frame, against 15 frames' reaction) is pre-positioned for from the reaction on.
        if !r.fan.is_empty() && !r.early_hit_tried && r.ground_move.is_none() && r.gate().map_or(false, |g| now + 1 >= g) {
            if let Some(w) = early_return(r, boma, now, x, vx, lr, status) {
                return w;
            }
        }
        if !r.prepos_tried && r.ground_move.is_none() {
            preposition(r, boma, now, x, lr, status);
        }
        if !r.fan.is_empty() && !r.pp_hit_done && r.ground_move.is_none() && r.gate().map_or(false, |g| now + 1 >= g) {
            prepos_at_hit(r, boma, now, x, lr, status);
        }
        if r.prepos.is_some() {
            prepos_input(r, now);
        } else {
            hold(r, boma, now, status, wrong_round, waited <= HOLD_FOR_LAUNCH_FRAMES);
        }
        // The first plan's search on the flight predicted in the hitlag, on the plan worker (`two_calc`).
        if r.tc_flight.is_some() && !r.tc_tried && forced.is_none() && r.prepos.is_none() {
            tc_send(r, boma, now, x, vx, lr, vy, vy_was, status, options);
        }
        return Watched::Wait;
    };
    r.prepos = None;
    // Once hitstun is over the target can do anything, so the flight stops being worth planning on.
    let stun_left = r.stun.get(now.saturating_sub(launched) as usize).copied().unwrap_or(0.0);
    if stun_left <= 0.0 || r.target_landed_at.is_some() {
        let (result, message) = match r.busy_why {
            // Facing the wrong way for every move the row allows: away from you for a forward air, toward you for a back air.
            "facing" if away => ("facing_away", "No return: facing away".to_string()),
            "facing" => ("facing_away", "No return: facing you".to_string()),
            "status" => ("busy", "No return: busy".to_string()),
            "plan" => ("no_plan", no_return(r.refused, &r.chosen)),
            _ => ("no_window", "No return: too late".to_string()),
        };
        return Watched::Over(result, message);
    }
    let until_gate = r.gate().map_or(0, |gate| gate.saturating_sub(now + 1));
    let in_time = r.frames_left(now) >= MIN_RETURN_FRAMES + until_gate;
    if until_gate > 0 {
        hold(r, boma, now, status, wrong_round, in_time);
        return Watched::Wait;
    }
    r.status_decided = status;
    let Some(start) = can_start(boma, status, vy, vy_was) else {
        r.busy_frames += 1;
        r.busy_why = "status";
        hold(r, boma, now, status, wrong_round, in_time);
        return Watched::Wait;
    };
    // A forward air sends the way it faces, a back air behind it: either way, toward you. On the ground, it can turn around first.
    let turn_frames = frames_to_turn(start, status);
    let usable = options.map(|o| o.filter(|&(_, turn)| !turn || turn_frames > 0));
    if usable.iter().all(Option::is_none) {
        r.busy_frames += 1;
        r.busy_why = "facing";
        // On the ground, what stops it turning ends soon, and then it can.
        hold(r, boma, now, status, wrong_round, in_time);
        return Watched::Wait;
    }
    if now < r.next_try {
        if r.held && !r.hold_over {
            partner::publish(pad(NEUTRAL, 0), None);
        }
        return Watched::Wait;
    }
    let timer = Instant::now();
    let tick = system_tick();
    let y = PostureModule::pos_y(boma);
    let air_from = if start == Start::Air {
        fall_ahead(r, boma, x, y, vx, vy);
        r.from_air = true;
        // Full Hop or Short Hop with the partner already in the air (a hit after an aerial one): it can't hop, so the hit plans as
        // Auto, its double jump included (TAIGA-1-US-39, the user's choice 2026-11-28). Before, it only fell.
        if r.jumps == Jumps::Full || r.jumps == Jumps::Short {
            r.jumps = Jumps::Auto;
        }
        r.air_jostle = partner_air_jostle(MotionModule::motion_kind(boma));
        r.air_jostle_frame = MotionModule::frame(boma);
        let double_from = r.double_from(boma);
        Some(Partner::Airborne { x, vx, airborne: 1, base_y: y, stick_now: stick_sign(boma), attacking_since: None, double_from, double_near: 0 })
    } else {
        None
    };
    // The whole plan on this frame, for each move in turn until one lands well (`THIN_MARGIN`): first every move with its plain
    // jumps (`PLAIN_STEPS`), then, where none landed well, with fast falls and double jumps (`EXTRA_STEPS`); where still none did, the
    // first move that landed at all. Planning it a step a frame cost returns and saved no frames: a plan's slowest frames, 2.6 to 2.8
    // ms, missed no vsync on the Training stage or Town and City (Switch 2, 2026-11-10; the agent repo's docs/PARTNER_HOPS.md,
    // "Frames").
    // The offline replay's inputs for this frame's plan (the agent repo, 2026-11-19): the partner, its options in order and the
    // rep's state the kit takes; the target is the rep's `PT` line, shifted to now.
    #[cfg(feature = "partner_test")]
    {
        let opts: Vec<String> = usable
            .iter()
            .flatten()
            .map(|(h, t)| format!("{}:{:?}:{}:{}:{}", h.aerial.name(), h.sends, h.wanted_from, h.wanted_below, *t as u8))
            .collect();
        // Olimar's Pikmin in order, the lead first (colours 0 red, 1 yellow, 2 blue, 3 white, 4 violet; - for none): his forward,
        // back, up and down airs are the lead's.
        let pik = if PARTNER_KIND.load(Relaxed) == *FIGHTER_KIND_PIKMIN {
            let order = crate::training::character_specific::pikmin::get_current_pikmin(boma);
            let order: Vec<String> = order.iter().map(|p| p.map_or("-".to_string(), |v| v.to_string())).collect();
            format!(" pik={}", order.join(","))
        } else {
            String::new()
        };
        rep::note(format!(
            "PI f={} lf={} pk={} start={} x={} y={} vx={} vy={} lr={} turn={} room={} room_back={} allow={:?} short={} double_on={} ff={} push={},{} p1={} extra_none={} opts={}{}",
            now,
            launched,
            PARTNER_KIND.load(Relaxed),
            if air_from.is_some() { "air" } else if start == Start::Run { "run" } else { "ground" },
            x,
            y,
            vx,
            vy,
            lr,
            turn_frames,
            run_room(r.partner, x, lr, status),
            run_room(r.partner, x, -lr, status),
            r.jumps,
            r.short as u8,
            r.double_on,
            r.fast_fall_on,
            r.push_now.0,
            r.push_now.1,
            r.p1_x,
            r.extra_found_none as u8,
            opts.join(";"),
            pik
        ));
    }
    if air_from.is_none() {
        set_floors(r, boma, x, y);
    }
    let drop_ok = air_from.is_none() && start == Start::Ground && r.jumps != Jumps::Short && r.jumps != Jumps::Double && can_drop(boma, status, vx);
    if drop_ok {
        r.drop_hop = drop_fall(boma, x, y);
    }
    #[cfg(feature = "partner_test")]
    if r.tries == 0 {
        rep::note(format!(
            "PD f={} ok={} passable={} status={} vx={} sit={} jumps={:?} fall={} low={:.2}",
            now,
            drop_ok as u8,
            GroundModule::is_passable_ground(boma) as u8,
            status,
            vx,
            StatusModule::situation_kind(boma),
            r.jumps,
            r.drop_hop.len(),
            r.drop_hop.last().copied().unwrap_or(0.0)
        ));
    }
    let choice_mode = usable
        .iter()
        .flatten()
        .any(|(h, _)| super::hit_choice::chosen_boxes(PARTNER_KIND.load(Relaxed), HitMove::Air(h.aerial)).is_some());
    // Fast Fall = Yes (the user, 2026-11-20, "add always fast fall as a style option"; its own row since 2026-11-21): a pass with
    // only fast falls first (with every jump Return Jump allows), then one without where none landed well. No: never (`Rep::kit`).
    let ff_yes = r.fast_fall_use == PartnerFastFall::YES;
    // The search (`search_first`). The two-calculation return (`two_calc`) made it already on the plan worker, during the target's
    // hitlag on its predicted flight: then this frame only tries those answers again on the real flight (`tc_take`).
    let s = search_in(r, boma, now, start, air_from, x, y, vx, lr, status, turn_frames, &usable, forced.is_some(), drop_ok, choice_mode, ff_yes);
    let out = match tc_take(r, &s, now) {
        Some(out) => out,
        None => search_first(r, &s),
    };
    let cost = out.cost;
    // A forced plan (test builds) changes them.
    #[allow(unused_mut)]
    let (mut planned, mut turn, mut facing) = apply_search(r, &s, &out);
    // A forced plan (test builds, 2026-11-21: "test the 65% Tipman with a forced plan"): `partner/force_plans.txt` lines
    // `<rep tag> <turned 0|1> jump_on,run,short,double_on,fast_fall_on,stick,attack_on`, played as planned whatever the planner says,
    // with no planning again in the air.
    #[cfg(feature = "partner_test")]
    if let Some((turns, fp)) = forced_plan(rep::tag()) {
        if let Some((hit, _)) = usable.iter().flatten().find(|(_, t)| *t == turns) {
            r.set_hit(*hit);
            planned = Some(Planned { plan: fp, miss: None });
            turn = if turns { turn_frames } else { 0 };
            facing = if turns { -lr } else { lr };
            r.forced_plan = true;
        }
    }
    #[cfg(feature = "partner_test")]
    rep::note(match &planned {
        Some(p) => format!(
            "PO f={} hit={}:{}:{} turn={} plan={},{},{},{},{},{},{},{},{},{},{} miss={:?} arcs={} drop={}",
            now,
            r.chosen.aerial.name(),
            r.chosen.wanted_from,
            r.chosen.wanted_below,
            turn,
            p.plan.jump_on,
            p.plan.run,
            p.plan.short as u8,
            p.plan.double_on,
            p.plan.fast_fall_on,
            p.plan.stick,
            p.plan.attack_on,
            p.plan.hit_on,
            p.plan.hit_frame,
            p.plan.margin,
            p.plan.sling,
            p.miss,
            cost.arcs.iter().sum::<u32>(),
            r.drop as u8
        ),
        None => format!("PO f={} none arcs={}", now, cost.arcs.iter().sum::<u32>()),
    });
    r.tries += 1;
    let took = us_since(timer);
    if took > r.plan_us {
        r.plan_us = took;
        r.plan_tick = tick;
        r.plan_cost = cost;
        r.plan_outside_us = took.saturating_sub(cost.setup_us + cost.us.iter().sum::<u32>());
    }
    // Auto: her specials too, as in Whole Drill: on the ground standing or from a walk (her slide modelled: `plan_best_moving`), or
    // falling in the air at any speed across (`Aloft`). From the air only over the floor: her fall ahead has to meet it
    // (`fall_ahead`), so a special there never leaves her off the stage. Not from a turn (its brake isn't modelled for a special).
    // Taken where no aerial reaches (`plan_best`), or over one that does when surer, or as sure and sooner (`plan_best_over`). No
    // turn for one: Din's Fire and the Phantom only if she faces you, and in the air she can't turn anyway.
    let aloft = start == Start::Air && r.air_hop.len() < MAX_FALL_FRAMES;
    let walking = start == Start::Ground && vx.abs() <= SPECIAL_WALK_MAX && (vx.abs() < STANDING_SPEED || status != *FIGHTER_STATUS_KIND_TURN);
    let special_due = (r.moves == PartnerMove::AUTO || forced.is_some()) && partner_is_zelda();
    let special_term =
        special_due && WorkModule::is_enable_transition_term(boma, *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_SPECIAL_N);
    if special_due && !(special_term && (walking || aloft)) {
        // Why her specials weren't searched this time (TAIGA-1-US-41's log).
        r.special_search = format!("skipped:walking={},aloft={},term={},start={:?}", walking as u8, aloft as u8, special_term as u8, start);
    }
    if special_due && special_term && (walking || aloft) {
        let facing_you = (r.p1_x - x) * lr > 0.0;
        let floor_y = if aloft {
            // Her fall ahead with the stick let go: across, her speed loses the air brake each frame.
            r.air_path.clear();
            let (way, mut speed, mut px) = (vx.signum(), vx.abs(), x);
            for (i, &h) in r.air_hop.iter().enumerate() {
                if i > 0 {
                    speed = (speed - AIR_BRAKE_X).max(0.0);
                    px += way * speed;
                }
                r.air_path.push((px, y + h));
            }
            floor_height(boma, x, y + r.air_hop.last().copied().unwrap_or(0.0))
        } else {
            y
        };
        r.floor = floor_span(boma, x, floor_y);
        let air = planned.as_ref().filter(|p| p.miss.is_none()).map(|p| p.plan);
        let started = Instant::now();
        let special = {
            let target = r.target_from(now);
            if aloft {
                let al = Aloft { path: &r.air_path, floor_y };
                match (forced, air) {
                    (Some(f), _) => with_wanted(special_mask(f), || plan_one_air(f, &al, lr, &target, 1, r.floor, facing_you)),
                    (None, Some(a)) => plan_best_over_air(&al, lr, &target, 1, r.floor, facing_you, &a),
                    (None, None) => plan_best_air(&al, lr, &target, 1, r.floor, facing_you),
                }
            } else {
                // The slide's speed holds through offset 1 (the stick let go now reaches it then), unless it was let go already: held,
                // her AI stopped, it brakes from offset 1.
                let vx = if r.held { vx.signum() * (vx.abs() - base_kit().ground_brake).max(0.0) } else { vx };
                match (forced, air) {
                    (Some(f), _) => with_wanted(special_mask(f), || plan_one(f, x, y, vx, lr, &target, 1, r.floor, facing_you)),
                    (None, Some(a)) => plan_best_over_moving(x, y, vx, lr, &target, 1, r.floor, facing_you, &a),
                    (None, None) => plan_best_moving(x, y, vx, lr, &target, 1, r.floor, facing_you),
                }
            }
        };
        r.special_us = r.special_us.max(us_since(started));
        let search = match &special {
            None => format!("none:facing_you={}", facing_you as u8),
            Some(sp) => format!(
                "{}:margin={:.2},hit_on={},id={},hit={}",
                miss_word(sp.miss),
                sp.plan.margin,
                sp.plan.hit_on,
                sp.plan.id,
                training_mod_partner::specials::hit_index(&sp.plan)
            ),
        };
        let margin = special.as_ref().map_or(f32::MIN, |sp| sp.plan.margin);
        r.special_searches += 1;
        if r.special_first.is_empty() {
            r.special_first = format!("{}@{}", search, now);
        }
        if margin > r.special_best_margin || r.special_best.is_empty() {
            r.special_best_margin = margin;
            r.special_best = format!("{}@{}", search, now);
        }
        r.special_search = format!("{}@{}", search, now);
        if let Some(sp) = special.filter(|sp| sp.miss.is_none()) {
            // The aerial's answer stays in the log (`first`), as in Whole Drill.
            r.first = planned.as_ref().map(|p| (p.plan, p.miss));
            r.over_air = air.is_some();
            r.special_air = aloft;
            r.special = Some(sp.plan.special);
            r.special_plan = Some(sp.plan);
            r.plan = None;
            r.plan_miss = None;
            r.plan_frame = now;
            r.start_vx = vx;
            r.run_way = lr;
            r.taken_lr = lr;
            r.turn_frames = 0;
            r.turn_stick = 0;
            r.start_x = x;
            r.taken = Some(now);
            partner::set_owner(Some(r.partner));
            return Watched::Take;
        }
    }
    match planned {
        Some(p) if p.miss.is_none() => {
            r.first = Some((p.plan, None));
            r.plan_miss = None;
            r.plan = Some(p.plan);
            r.plan_frame = now;
        }
        // Falling, it may land in time to jump again. Otherwise its AI may yet move it into reach.
        // With a hit choice on the ground, held still instead: its AI walked Captain Falcon off the spot his turned Tipman had just
        // missed from by 0.0007, and off the dash back a standing start has (PC audit hca, 2026-11-21, rep 2: walking, no plan
        // on any frame).
        not_yet => {
            if choice_mode && start != Start::Air {
                hold(r, boma, now, status, wrong_round, in_time);
            } else if start != Start::Air || r.air_hop.len() as u32 + MIN_RETURN_FRAMES > r.frames_left(now) {
                let_go(r, now);
            }
            r.from_air = false;
            r.refused = not_yet.and_then(|p| p.miss);
            r.first = not_yet.map(|p| (p.plan, p.miss));
            r.plan_miss = r.refused;
            r.next_try = now + PLAN_EVERY;
            r.busy_why = "plan";
            return Watched::Wait;
        }
    }
    r.start_vx = vx;
    r.run_way = facing;
    r.taken_lr = facing;
    r.turn_frames = turn;
    r.turn_stick = if turn > 0 { facing.signum() as i8 * TURN_STICK } else { 0 };
    if let Some(p) = r.plan.filter(|p| p.sling > 0) {
        // A slingshot runs the way she faces now; the run's own turn faces her the plan's way once airborne (until then she faces
        // the other way, which isn't her AI turning her).
        r.run_way = -facing;
        r.turn_frames = p.jump_on + base_kit().jump_squat + 1;
        r.turn_stick = 0;
    }
    if start == Start::Air {
        // The airborne code counts from a jump: this makes the frame it's taken on airborne frame 1 of its own fall.
        r.jump_frame = Some(now - base_kit().jump_squat - 1);
        r.base_y = y;
        r.start_x = x;
        r.last_stick = stick_sign(boma);
    }
    r.taken = Some(now);
    partner::set_owner(Some(r.partner));
    Watched::Take
}

/// What the first plan's search reads besides the rep (`search_first`), worked out on the game's thread: on the frame the plan is
/// made, from the partner's state then (`watch_step`), or during the target's hitlag for the plan worker (`tc_send`). Each usable
/// option's move with the menu's hit choice (`air_with_choice`) and the partner's start for it are read here, so the search itself
/// reads nothing of the game's and can run off its thread.
#[derive(Clone)]
struct SearchIn {
    now: u32,
    start: Start,
    air: bool,
    x: f32,
    y: f32,
    vx: f32,
    lr: f32,
    status: i32,
    turn_frames: u32,
    usable: [Option<(Hit, bool)>; CHOICES],
    attacks: [Option<(Move<'static>, Vec<super::hit_choice::Chosen>)>; CHOICES],
    froms: [Option<Partner>; CHOICES],
    sling_room: f32,
    drop_ok: bool,
    drop_only: bool,
    choice_mode: bool,
    ff_yes: bool,
    zelda: bool,
    forced: bool,
}

#[allow(clippy::too_many_arguments)]
unsafe fn search_in(r: &Rep, boma: &mut BattleObjectModuleAccessor, now: u32, start: Start, air_from: Option<Partner>, x: f32, y: f32, vx: f32,
                    lr: f32, status: i32, turn_frames: u32, usable: &[Option<(Hit, bool)>; CHOICES], forced: bool, drop_ok: bool,
                    choice_mode: bool, ff_yes: bool) -> SearchIn {
    let attacks = core::array::from_fn(|i| usable[i].map(|(hit, _)| air_with_choice(&hit)));
    let mut froms = [None; CHOICES];
    for (i, u) in usable.iter().enumerate() {
        let Some((_, turns)) = *u else { continue };
        // The jump can't be applied until the turn is showing.
        let turn_here = if turns { turn_frames } else { 0 };
        let facing_here = if turns { -lr } else { lr };
        froms[i] = Some(match (air_from, start) {
            (Some(a), _) => a,
            (None, Start::Run) => running_partner(boma, &r.kit(), x, y, vx, facing_here, r.partner),
            _ => Partner::Moving { x, y, vx, turning: turn_here > 0, run_room: run_room(r.partner, x, facing_here, status) },
        });
    }
    SearchIn {
        now,
        start,
        air: air_from.is_some(),
        x,
        y,
        vx,
        lr,
        status,
        turn_frames,
        usable: *usable,
        attacks,
        froms,
        sling_room: run_room(r.partner, x, -lr, status),
        drop_ok,
        drop_only: drop_only(),
        choice_mode,
        ff_yes,
        zelda: partner_is_zelda(),
        forced,
    }
}

/// How `search_first` found an option's best answer: in which pass, whether as a drop through the platform, and whether past the
/// frame's arc budget (its double jumps left out). To try it again (`tc_take`).
#[derive(Clone, Copy)]
struct Found {
    pass: usize,
    dropped: bool,
    no_doubles: bool,
}

/// `search_first`'s answers: each option's best so far, how it was found, whether it's a drop; the option played (it landed), the
/// first option's answer; whether a whole pass of the extra jumps found nothing (`Rep::extra_found_none`); and where the time went.
struct SearchOut {
    so_far: [Option<Planned>; CHOICES],
    found: [Option<Found>; CHOICES],
    so_far_drop: [bool; CHOICES],
    chosen: Option<(usize, Planned)>,
    first_try: Option<(usize, Option<Planned>)>,
    extra_none: bool,
    cost: Cost,
}

/// Past this frame's arc budget, the rest of the moves leave out the double jumps (the costliest steps, in the first pass since
/// 2026-11-20).
const NO_DOUBLES: [Step; 4] = [Step::Full, Step::Short, Step::Run, Step::Sling];

/// The search's passes: each move with its plain jumps (`PLAIN_STEPS`), then where none landed well, the extra ones (`EXTRA_STEPS`).
/// Fast Fall = Yes (the user, 2026-11-20, "add always fast fall as a style option"; its own row since 2026-11-21): a pass with only
/// fast falls first (with every jump Return Jump allows), then one without where none landed well. No: never (`Rep::kit`).
fn search_passes(ff_yes: bool, ff: FastFall) -> Vec<(&'static [Step], FastFall)> {
    let (plain, extra): (&'static [Step], &'static [Step]) = (&PLAIN_STEPS, &EXTRA_STEPS);
    if ff_yes {
        vec![(plain, FastFall::Only), (plain, FastFall::Never), (extra, FastFall::Never)]
    } else {
        vec![(plain, ff), (extra, ff)]
    }
}

/// The partner's kit for option `i` as the search plans it: the option's move and its jostle boxes, the pass's fast fall, a drop's
/// fall (`Rep::kit_as`), and turning around from the ground, a slingshot: a run the way she faces now, turned around into the jump
/// (`plan::Step::Sling`), as far as her lane that way is clear (Zelda's).
fn option_kit<'a>(r: &'a Rep, s: &SearchIn, i: usize, ff_mode: FastFall, drop: bool) -> Kit<'a> {
    let (hit, turns) = s.usable[i].expect("a usable option");
    let kit = r.kit_as(drop);
    let attack = s.attacks[i].as_ref().map_or(kit.attack, |a| a.0);
    let kit = Kit { attack, jostle: Jostle { attack: partner_attack_jostle(hit.aerial), ..kit.jostle }, ..kit };
    let kit = if !drop && turns && !s.air && s.zelda {
        Kit {
            sling_room: s.sling_room,
            run_turn_brake: ZELDA_RUN_TURN_BRAKE,
            run_turn_speed: ZELDA_RUN_TURN_SPEED,
            sling_min_run: ZELDA_SLING_MIN_RUN,
            ..kit
        }
    } else {
        kit
    };
    Kit { fast_fall: ff_mode, ..kit }
}

/// The whole first plan, for each move in turn until one lands well (`THIN_MARGIN`): first every move with its plain jumps
/// (`PLAIN_STEPS`), then, where none landed well, with fast falls and double jumps (`EXTRA_STEPS`); where still none did, the first
/// move that landed at all. Planning it a step a frame cost returns and saved no frames: a plan's slowest frames, 2.6 to 2.8 ms,
/// missed no vsync on the Training stage or Town and City (Switch 2, 2026-11-10; the agent repo's docs/PARTNER_HOPS.md, "Frames").
/// Since TAIGA-1-US-21 it reads only the rep and `s`, so the plan worker can run it on a copy of the rep (`tc_send`).
fn search_first(r: &mut Rep, s: &SearchIn) -> SearchOut {
    let mut cost = NO_COST;
    let lands = |p: &Option<Planned>| p.as_ref().filter(|p| p.miss.is_none()).map(|p| p.plan.margin);
    // Each move's best so far (by margin), for the second pass to better; how it was found; whether it's a drop (`Rep::drop`).
    let mut so_far: [Option<Planned>; CHOICES] = [None; CHOICES];
    let mut found: [Option<Found>; CHOICES] = [None; CHOICES];
    let mut so_far_drop = [false; CHOICES];
    let mut chosen: Option<(usize, Planned)> = None;
    let mut first_try: Option<(usize, Option<Planned>)> = None;
    // The second pass: not again once a whole one found nothing at all this rep (the planning is tried again each frame until a plan
    // lands), and no new move once this frame has made `FRAME_ARCS` arcs.
    let mut extra_whole = false;
    let passes = search_passes(s.ff_yes, r.kit_plain().fast_fall);
    let last_pass = passes.len() - 1;
    'passes: for (pass_n, &(pass, ff_mode)) in passes.iter().enumerate() {
        // The double jumps' pass (`EXTRA_STEPS`) is the last.
        let pass_i = if pass_n == last_pass { 1 } else { 0 };
        if pass_i == 1 && r.extra_found_none {
            break;
        }
        extra_whole = pass_i == 1;
        for (i, (hit, turns)) in s.usable.iter().enumerate().filter_map(|(i, u)| u.map(|u| (i, u))).filter(|_| !s.forced) {
            if pass_i == 1 && cost.arcs.iter().sum::<u32>() >= FRAME_ARCS {
                extra_whole = false;
                break 'passes;
            }
            let turn_here = if turns { s.turn_frames } else { 0 };
            let facing_here = if turns { -s.lr } else { s.lr };
            let from = s.froms[i].expect("a usable option's start");
            r.set_hit_as(hit, &s.attacks[i]);
            let no_doubles = cost.arcs.iter().sum::<u32>() >= FRAME_ARCS && pass.contains(&Step::Double);
            let p = {
                let kit = option_kit(r, s, i, ff_mode, false);
                let steps_here: &[Step] = if no_doubles { &NO_DOUBLES } else { pass };
                plan_steps(&kit, from, facing_here, &r.target_from(s.now), turn_here + 1, steps_here, &mut cost)
            };
            // The same move as a drop through the platform: taken where the jumps don't reach, or where it hits sooner.
            let mut dropped = false;
            let p = if s.drop_ok {
                let pd = {
                    let kit = option_kit(r, s, i, ff_mode, true);
                    let from_offset = if turns { DROP_TURN + 1 } else { 1 };
                    plan_steps(&kit, Partner::Standing { x: s.x, y: s.y }, facing_here, &r.target_from(s.now), from_offset, &[Step::Full], &mut cost)
                };
                let better = s.drop_only
                    || match (lands(&pd), lands(&p)) {
                        (Some(_), None) => true,
                        (Some(m), Some(_)) => m >= THIN_MARGIN && pd.map_or(u32::MAX, |d| d.plan.hit_on) < p.map_or(u32::MAX, |j| j.plan.hit_on),
                        _ => false,
                    };
                if better {
                    dropped = true;
                    pd
                } else {
                    p
                }
            } else {
                p
            };
            // This move's best of both passes.
            let best = match (lands(&so_far[i]), lands(&p)) {
                (Some(a), Some(b)) if a >= b => so_far[i],
                (Some(_), None) => so_far[i],
                (None, None) if so_far[i].is_some() => so_far[i],
                _ => p,
            };
            let kept = match (lands(&so_far[i]), lands(&p)) {
                (Some(a), Some(b)) => a >= b,
                (Some(_), None) => true,
                (None, None) => so_far[i].is_some(),
                _ => false,
            };
            if !kept {
                so_far_drop[i] = dropped;
                found[i] = Some(Found { pass: pass_n, dropped, no_doubles: no_doubles && !dropped });
            }
            so_far[i] = best;
            if !s.choice_mode && lands(&best).map_or(false, |m| m >= THIN_MARGIN) {
                chosen = Some((i, best.unwrap()));
                break 'passes;
            }
            if first_try.is_none() {
                first_try = Some((i, best));
            }
        }
        if s.choice_mode && so_far.iter().any(|p| lands(p).map_or(false, |m| m >= THIN_MARGIN)) {
            break 'passes;
        }
    }
    // With a hit choice: every option planned, the best margin taken (`any_of` puts each chosen hit in both facings).
    if s.choice_mode && chosen.is_none() {
        let mut best_m = f32::MIN;
        for (i, _) in s.usable.iter().enumerate().filter_map(|(i, u)| u.map(|u| (i, u))) {
            if let Some(m) = lands(&so_far[i]).filter(|&m| m >= THIN_MARGIN && m > best_m) {
                best_m = m;
                chosen = Some((i, so_far[i].unwrap()));
            }
        }
    }
    let extra_none = extra_whole && so_far.iter().all(|p| lands(p).is_none());
    // None landed well: the first move that landed at all, else the first move's answer.
    if chosen.is_none() {
        for (i, _) in s.usable.iter().enumerate().filter_map(|(i, u)| u.map(|u| (i, u))).filter(|_| !s.forced) {
            if let Some(p) = so_far[i].filter(|p| p.miss.is_none()) {
                chosen = Some((i, p));
                break;
            }
        }
    }
    SearchOut { so_far, found, so_far_drop, chosen, first_try, extra_none, cost }
}

/// Plays the search's answer into the rep: the move planned with, a drop or not, and the plan with its turn and facing.
fn apply_search(r: &mut Rep, s: &SearchIn, out: &SearchOut) -> (Option<Planned>, u32, f32) {
    if out.extra_none {
        r.extra_found_none = true;
    }
    r.drop = false;
    match out.chosen {
        Some((i, p)) => {
            let (hit, turns) = s.usable[i].expect("a usable option");
            r.set_hit_as(hit, &s.attacks[i]);
            r.drop = s.usable.iter().position(|u| u.map(|(h, _)| h) == Some(hit)).map_or(false, |k| out.so_far_drop[k]);
            let turn = if !turns { 0 } else if r.drop { DROP_TURN } else { s.turn_frames };
            (Some(p), turn, if turns { -s.lr } else { s.lr })
        }
        None => match out.first_try {
            Some((i, p)) => {
                let (hit, _) = s.usable[i].expect("a usable option");
                r.set_hit_as(hit, &s.attacks[i]);
                let turns = s.usable.iter().flatten().find(|(h, _)| *h == hit).map_or(false, |(_, t)| *t);
                (p, if turns { s.turn_frames } else { 0 }, if turns { -s.lr } else { s.lr })
            }
            None => (None, 0, s.lr),
        },
    }
}

// The two-calculation return (TAIGA-1-US-21, `training_mod_partner::two_calc`): the first plan's search runs during the target's
// hitlag on the plan worker (`plan_worker`), on the flight predicted then (`tc_predict`), from a copy of the rep (`tc_send`); on the
// plan's frame its answers are tried again on the real flight (`tc_take`).

/// Whether the two-calculation return is on. Test builds turn it off with `partner/two_calc_off` on the SD card (for A/B runs).
fn two_calc_on() -> bool {
    #[cfg(feature = "partner_test")]
    {
        static OFF: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
        if *OFF.get_or_init(|| std::path::Path::new("sd:/ultimate/TrainingModpack/partner/two_calc_off").exists()) {
            return false;
        }
    }
    true
}

/// A finished search from the plan worker: its job's number, what it searched with (`SearchIn`, `TcKey`), its answers, how long it
/// took on the worker (us) and the frame it was done on.
struct TcDone {
    id: u64,
    s: SearchIn,
    key: TcKey,
    out: SearchOut,
    us: u32,
    at: u32,
}

static TC_DONE: Mutex<Option<TcDone>> = Mutex::new(None);
static TC_NEXT_ID: AtomicU64 = AtomicU64::new(1);

/// What the rep's kit is made of besides the move (`Rep::kit_plain`, `Rep::kit_as`), and the target's values the search reads: the
/// copy the worker searched with, against the rep on the plan's frame.
#[derive(Clone)]
struct TcKey {
    jumps: Jumps,
    short: bool,
    double_on: u32,
    double_back: bool,
    fast_fall_on: u32,
    from_air: bool,
    floors: Vec<(f32, f32, f32)>,
    floors_drop: Vec<(f32, f32, f32)>,
    hop_ext: Vec<f32>,
    short_ext: Vec<f32>,
    drop_hop: Vec<f32>,
    extra_found_none: bool,
    ff_row: PartnerFastFall,
    percent: f32,
    weight: f32,
    gravity: f32,
    push_now: (f32, f32),
    p1_x: f32,
}

impl TcKey {
    fn of(r: &Rep) -> TcKey {
        TcKey {
            jumps: r.jumps,
            short: r.short,
            double_on: r.double_on,
            double_back: r.double_back,
            fast_fall_on: r.fast_fall_on,
            from_air: r.from_air,
            floors: r.floors.clone(),
            floors_drop: r.floors_drop.clone(),
            hop_ext: r.hop_ext.clone(),
            short_ext: r.short_ext.clone(),
            drop_hop: r.drop_hop.clone(),
            extra_found_none: r.extra_found_none,
            ff_row: r.ff_menu.unwrap_or(r.fast_fall_use),
            percent: r.target_percent,
            weight: r.target_weight,
            gravity: r.target_gravity,
            push_now: r.push_now,
            p1_x: r.p1_x,
        }
    }

    /// Why the rep on the plan's frame isn't the copy the worker searched (None: it is). The push on the partner and where you are
    /// may have moved a little (the trial on the real state checks the plan); the rest must be the same.
    fn differs(&self, now: &TcKey) -> Option<&'static str> {
        let near = |a: f32, b: f32, d: f32| (a - b).abs() <= d;
        if (self.jumps, self.short, self.double_on, self.double_back, self.fast_fall_on, self.from_air, self.extra_found_none, self.ff_row)
            != (now.jumps, now.short, now.double_on, now.double_back, now.fast_fall_on, now.from_air, now.extra_found_none, now.ff_row)
        {
            return Some("kit");
        }
        if self.floors != now.floors || self.floors_drop != now.floors_drop || self.hop_ext != now.hop_ext || self.short_ext != now.short_ext
            || self.drop_hop != now.drop_hop
        {
            return Some("floors");
        }
        if (self.percent, self.weight, self.gravity) != (now.percent, now.weight, now.gravity) {
            return Some("target");
        }
        if !near(self.push_now.0, now.push_now.0, 0.01) || self.push_now.1 != now.push_now.1 {
            return Some("push");
        }
        // Where you are (`p1_x`) is checked against the flight on the plan's frame (`tc_take`): only your side of it counts.
        None
    }
}

/// Why the search's inputs on the plan's frame aren't the ones the worker searched with (None: they are, near enough). The partner's
/// place, speed and room may differ by a hair (it's held still; the trial on the real state checks the plan).
fn search_in_differs(a: &SearchIn, b: &SearchIn) -> Option<&'static str> {
    let near = |x: f32, y: f32, d: f32| x == y || (x - y).abs() <= d;
    if a.now != b.now {
        return Some("frame");
    }
    if a.start != b.start || a.air != b.air || a.status != b.status || a.lr != b.lr || a.turn_frames != b.turn_frames {
        return Some("state");
    }
    if a.usable != b.usable {
        return Some("options");
    }
    let same_move = |m: &Move, n: &Move| {
        core::ptr::eq(m.boxes, n.boxes)
            && core::ptr::eq(m.holds, n.holds)
            && core::ptr::eq(m.chosen, n.chosen)
            && (m.wanted_from, m.wanted_below, m.through, m.then_clear) == (n.wanted_from, n.wanted_below, n.through, n.then_clear)
    };
    let same_attacks = a.attacks.iter().zip(&b.attacks).all(|(m, n)| match (m, n) {
        (Some(m), Some(n)) => same_move(&m.0, &n.0),
        (None, None) => true,
        _ => false,
    });
    if !same_attacks {
        return Some("moves");
    }
    if (a.drop_ok, a.drop_only, a.choice_mode, a.ff_yes, a.zelda, a.forced) != (b.drop_ok, b.drop_only, b.choice_mode, b.ff_yes, b.zelda, b.forced) {
        return Some("flags");
    }
    if !near(a.x, b.x, 0.05) || !near(a.y, b.y, 0.05) || !near(a.vx, b.vx, 0.01) {
        return Some("place");
    }
    // Room to run: more on the plan's frame than the worker had could allow a plan it couldn't find; less only rules out some of
    // its own, which the trial on the real state catches, and keeps its "no plan" true (the room behind shrinks as P1 walks up
    // during the hitlag: Switch 1, 2026-11-27, 4 of 20 jobs thrown away when both ways counted).
    let room_ok = |worker: f32, real: f32| real <= worker || real - worker <= 1.0;
    let same_from = |p: &Option<Partner>, q: &Option<Partner>| match (p, q) {
        (Some(Partner::Moving { turning: t, run_room: r, .. }), Some(Partner::Moving { turning: u, run_room: s, .. })) => t == u && room_ok(*r, *s),
        (None, None) => true,
        _ => false,
    };
    if !a.froms.iter().zip(&b.froms).all(|(p, q)| same_from(p, q)) || !room_ok(a.sling_room, b.sling_room) {
        return Some("room");
    }
    None
}

/// Notes what the two-calculation return did, for the drill log (`TC` lines, test builds) and the rep's `tc=`.
/// Whether the hurtboxes predicted in the hitlag are the ones read once the launch is final: on its first 30 frames, the same frames
/// known, the same capsules to 0.001 (the rate is worked out the game's way, but not with its float steps).
fn shapes_close(predicted: &[Option<Vec<Capsule>>], real: &[Option<Vec<Capsule>>]) -> bool {
    predicted.iter().zip(real).take(30).all(|(a, b)| match (a, b) {
        (None, None) => true,
        (Some(a), Some(b)) => {
            a.len() == b.len()
                && a.iter().zip(b).all(|(a, b)| {
                    [a.ax - b.ax, a.ay - b.ay, a.bx - b.bx, a.by - b.by, a.r - b.r, a.az - b.az, a.bz - b.bz].iter().all(|d| d.abs() < 1e-3)
                })
        }
        _ => false,
    })
}

fn tc_log(r: &mut Rep, now: u32, what: String) {
    #[cfg(feature = "partner_test")]
    rep::note(format!("TC f={now} {what}"));
    #[cfg(not(feature = "partner_test"))]
    let _ = now;
    r.tc_note = what;
}

/// On contact + 2, in the target's hitlag: the flight it will take (`knockback::hitlag_flight_start`): its launch as the game holds
/// it now, from where its slide will end (`knockback::slide_end`, from its x on contact + 1 and now), with the jostle energy it holds
/// through the hitlag and the DI rolled for it now (`directional_influence::di_stick_at_hit`). Its hurtboxes on the flight are those
/// of the animation the game will switch it to at the hitlag's end (`flight::launch_motion`, posed from its hurtbox file by
/// `hurt::ahead_in`): through the hitlag a tumbling target holds a grounded damage animation, so the fan's hurtboxes (that one carried
/// on) had none to give (MORTALITY, 2026-11-27: 24 of 24 reps skipped). When the game keeps the animation it holds, the fan's (the
/// fan's frames are on `fan_hit` + 1 + i). Not without a file: its hurtboxes would come from memory once the launch is final, and the
/// search would plan against other shapes.
unsafe fn tc_predict(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, x1: f32, now: u32) {
    let started = Instant::now();
    let on_hit = flight::read_launch(boma);
    let held = flight::held_jostle(boma);
    let stick = crate::training::directional_influence::di_stick_at_hit(boma);
    let hold = r.hitlag_read.max(0) as u32;
    let x_end = slide_end(x1, on_hit.x, hold + 1);
    let begin = hitlag_flight_start(&on_hit, x_end, stick.unwrap_or((0.0, 0.0)), held);
    let flown = predict(&begin, PREDICT_FRAMES + 1, |from, to| flight::ground(boma, from, to));
    if flown.frames.len() < 2 {
        tc_log(r, now, "skip lands".to_string());
        r.tc_tried = true;
        return;
    }
    // `flown.frames[0]` is on the launch's final frame; `path[i]` on that frame + 1 + i (`Rep::path`'s convention).
    let n = flown.frames.len() - 1;
    let fly = flight::launch_motion(boma, &on_hit);
    let (mut shapes, mut jostle): (Vec<Option<Vec<Capsule>>>, Vec<Option<[f32; 4]>>) = (Vec::new(), Vec::new());
    let from = match fly {
        // On the launch's final frame the animation is on `start + rate`: where `hurt::ahead` reads it once the launch is final.
        Some(m) if hurt::ahead_in(boma, m.motion, m.start + m.rate, m.rate, m.lr, n, &mut shapes, &mut jostle) => "motion",
        Some(m) => {
            tc_log(r, now, format!("skip shapes motion={:#x}", m.motion));
            r.tc_tried = true;
            return;
        }
        None if !r.fan_shapes.is_empty() => {
            let off = hold as usize + 1;
            shapes = r.fan_shapes.iter().skip(off).take(n).cloned().collect();
            jostle = r.fan_jostle.iter().skip(off).take(n).copied().collect();
            "fan"
        }
        None => {
            tc_log(r, now, "skip shapes".to_string());
            r.tc_tried = true;
            return;
        }
    };
    // Past the animation's end it changes into one the file doesn't have: out of reach (an empty shape), as `hurt::ahead`'s are.
    if let Some(last) = shapes.iter().rposition(|s| s.is_some()) {
        for s in shapes.iter_mut().skip(last + 1) {
            *s = Some(Vec::new());
        }
    }
    shapes.resize(n, Some(Vec::new()));
    jostle.resize(n, None);
    let lf = r.fan_hit + 1 + hold;
    r.tc_flight = Some(TcFlight {
        lf,
        path: flown.frames[1..].iter().map(|f| (f.x, f.y)).collect(),
        stun: flown.frames[1..].iter().map(|f| f.hitstun_left).collect(),
        // Landing on contact c of the flight from the hitlag's end: index c - 2 of the path from the launch's final frame + 1.
        lands: match flown.contact {
            Some((c, Contact::Floor)) => Some(c.saturating_sub(2)),
            _ => None,
        },
        shapes,
        jostle,
        airborne: [*FIGHTER_STATUS_KIND_DAMAGE_AIR, *FIGHTER_STATUS_KIND_DAMAGE_FLY, *FIGHTER_STATUS_KIND_DAMAGE_FLY_ROLL,
                   *FIGHTER_STATUS_KIND_DAMAGE_FLY_METEOR]
            .contains(&StatusModule::status_kind(boma)),
    });
    let held_x = held.map_or(0.0, |h| h.normal_x + h.pushed_x);
    let motion = fly.map_or(String::new(), |m| format!(" motion={:#x} start={} rate={:.5} lr={}", m.motion, m.start, m.rate, m.lr));
    tc_log(r, now, format!("predicted lf={lf} shapes={from}{motion} di={:?} slide={:+.4} held={held_x:.4} us={}", stick, x_end - on_hit.x,
                           us_since(started)));
}

/// In the target's hitlag, from the partner's frame: the first plan's search, sent to the plan worker on a copy of the rep with the
/// predicted flight (`Rep::tc_snapshot`), for the frame the plan will be made on (the launch's final frame, or the reaction's gate if
/// later). Only from standing (`Start::Ground`, still): the plan's frame must find the partner as it is now.
#[allow(clippy::too_many_arguments)]
unsafe fn tc_send(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, vx: f32, lr: f32, vy: f32, vy_was: f32, status: i32,
                  options: [Option<(Hit, bool)>; CHOICES]) {
    r.tc_tried = true;
    let Some(lf) = r.tc_flight.as_ref().map(|f| f.lf) else { return };
    if vx.abs() >= STANDING_SPEED {
        tc_log(r, now, "skip moving".to_string());
        return;
    }
    if can_start(boma, status, vy, vy_was) != Some(Start::Ground) {
        tc_log(r, now, format!("skip status={status}"));
        return;
    }
    let turn_frames = frames_to_turn(Start::Ground, status);
    let usable = options.map(|o| o.filter(|&(_, turn)| !turn || turn_frames > 0));
    if usable.iter().all(Option::is_none) {
        tc_log(r, now, "skip facing".to_string());
        return;
    }
    let job_frame = lf.max(r.gate().map_or(0, |g| g.saturating_sub(1))).max(r.next_try);
    let y = PostureModule::pos_y(boma);
    let mut snap = Box::new(r.tc_snapshot());
    set_floors(&mut snap, boma, x, y);
    let drop_ok = snap.jumps != Jumps::Short && snap.jumps != Jumps::Double && can_drop(boma, status, vx);
    if drop_ok {
        snap.drop_hop = drop_fall(boma, x, y);
    }
    let choice_mode = usable
        .iter()
        .flatten()
        .any(|(h, _)| super::hit_choice::chosen_boxes(PARTNER_KIND.load(Relaxed), HitMove::Air(h.aerial)).is_some());
    let ff_yes = snap.ff_menu == Some(PartnerFastFall::YES);
    let mut s = search_in(&snap, boma, job_frame, Start::Ground, None, x, y, vx, lr, status, turn_frames, &usable, false, drop_ok, choice_mode,
                          ff_yes);
    // The room to run counts grounded fighters ahead: the target is one now, in its hitlag, but in the air on the plan's frame (Switch
    // 1, 2026-11-27: 4 of 20 jobs thrown away for it). Worked out as the plan's frame will see it.
    if let Some(t) = r.target.filter(|_| r.tc_flight.as_ref().map_or(false, |f| f.airborne)) {
        for (i, u) in usable.iter().enumerate() {
            if let (Some((_, turns)), Some(Partner::Moving { run_room: room, .. })) = (u, s.froms[i].as_mut()) {
                *room = run_room_skipping(r.partner, Some(t), x, if *turns { -lr } else { lr }, status);
            }
        }
        s.sling_room = run_room_skipping(r.partner, Some(t), x, -lr, status);
    }
    let key = TcKey::of(&snap);
    let id = TC_NEXT_ID.fetch_add(1, Relaxed);
    let sent = super::plan_worker::submit(Box::new(move || {
        let started = Instant::now();
        let mut snap = snap;
        let out = search_first(&mut snap, &s);
        let us = us_since(started);
        let at = frame_counter::ingame_frames();
        if let Ok(mut done) = TC_DONE.lock() {
            *done = Some(TcDone { id, s, key, out, us, at });
        }
    }));
    if sent {
        r.tc_job = Some(id);
    }
    let (was, prio) = super::plan_worker::priorities();
    let (mask, core) = super::plan_worker::cores();
    tc_log(r, now, format!("sent job={id} for_f={job_frame} lf={lf} ok={} prio={was}->{prio} cores={mask:#x} last_core={core}", sent as u8));
}

/// On the plan's frame, the worker's answers, if it has them for this frame and this state and the real flight is the predicted one
/// (`two_calc::same_flight`): each option's answer tried again on the real flight (`two_calc::decide`), as `SearchOut`. None: search
/// here as before (not done in time, the partner or its options changed, another flight, or the answers don't hold).
unsafe fn tc_take(r: &mut Rep, s: &SearchIn, now: u32) -> Option<SearchOut> {
    let job = r.tc_job.take()?;
    let started = Instant::now();
    let done = TC_DONE.try_lock().ok().and_then(|mut d| if d.as_ref().map_or(false, |d| d.id == job) { d.take() } else { None });
    let Some(done) = done else {
        tc_log(r, now, format!("searched not_ready job={job}"));
        return None;
    };
    let late = |r: &mut Rep, why: String| tc_log(r, now, format!("searched {why} worker_us={} done_f={}", done.us, done.at));
    if let Some(why) = search_in_differs(&done.s, s).or_else(|| done.key.differs(&TcKey::of(r))) {
        late(r, format!("inputs:{why}"));
        return None;
    }
    let Some(fl) = r.tc_flight.as_ref() else { return None };
    if r.launch_final != Some(fl.lf) {
        late(r, format!("lf:{:?}", r.launch_final));
        return None;
    }
    if !same_flight(&fl.path, fl.lands, &r.path, r.lands) {
        let d = fl.path.iter().zip(&r.path).take(30).map(|(a, b)| (a.0 - b.0).abs().max((a.1 - b.1).abs())).fold(0.0f32, f32::max);
        late(r, format!("flight:{d:.4}:lands={:?}/{:?}", fl.lands, r.lands));
        return None;
    }
    // Where you are enters a plan only as your side of the target (`Target::you_x`, by its sign against the target's x: `Sends::Away`).
    // You may move in the hitlag (after a smash you step on: Switch 1, 2026-11-27, about 2.5) as long as no point of the flight is
    // between where you were and where you are, with 1 to spare.
    let (was, at) = (done.key.p1_x, r.p1_x);
    if was != at {
        let (lo, hi) = (was.min(at) - 1.0, was.max(at) + 1.0);
        if fl.path.iter().chain(&r.path).any(|&(tx, _)| lo <= tx && tx <= hi) {
            late(r, format!("p1_side:{was:.2}->{at:.2}"));
            return None;
        }
    }
    let shapes_same = shapes_close(&fl.shapes, &r.shapes);
    let mut cost = NO_COST;
    let decision = {
        let passes = search_passes(s.ff_yes, r.kit_plain().fast_fall);
        let kits: Vec<Option<Kit<'_>>> = (0..CHOICES)
            .map(|i| match (done.out.found[i], s.usable[i]) {
                (Some(f), Some(_)) => passes.get(f.pass).map(|&(_, ff)| option_kit(r, s, i, ff, f.dropped)),
                _ => None,
            })
            .collect();
        let stored: Vec<Stored> = (0..CHOICES)
            .map(|i| {
                let (p, f, kit) = (done.out.so_far[i]?, done.out.found[i]?, kits[i].as_ref()?);
                let (_, turns) = s.usable[i]?;
                let facing = if turns { -s.lr } else { s.lr };
                let made = if f.dropped {
                    Made { kit, from: Partner::Standing { x: s.x, y: s.y }, facing, earliest: if turns { DROP_TURN + 1 } else { 1 }, steps: &[Step::Full] }
                } else {
                    let steps: &[Step] = if f.no_doubles { &NO_DOUBLES } else { passes[f.pass].0 };
                    Made { kit, from: s.froms[i]?, facing, earliest: (if turns { s.turn_frames } else { 0 }) + 1, steps }
                };
                Some((p, made))
            })
            .collect();
        decide(done.out.chosen.map(|(i, _)| i), &stored, &r.target_from(now), s.choice_mode, &mut cost)
    };
    let took = us_since(started);
    let what = |kind: &str| format!("{kind} worker_us={} done_f={} trial_us={took} shapes_same={}", done.us, done.at, shapes_same as u8);
    let out = match decision {
        Decision::Use(i, p) => {
            tc_log(r, now, what(if done.out.chosen.is_some() { "used" } else { "used_after_no_plan" }));
            SearchOut { chosen: Some((i, p)), extra_none: false, cost, ..done.out }
        }
        // The worker searched with the predicted hurtboxes: its "no plan" holds only if they are the real ones (a near miss turns on
        // them). A plan it found was tried again on the real ones (`decide`).
        Decision::NoPlan if !shapes_same => {
            tc_log(r, now, what("searched no_plan_shapes"));
            return None;
        }
        Decision::NoPlan => {
            tc_log(r, now, what("no_plan_kept"));
            SearchOut { chosen: None, cost, ..done.out }
        }
        Decision::Search => {
            tc_log(r, now, what("searched retry_failed"));
            return None;
        }
    };
    Some(out)
}

/// Stops its AI while the return waits, if that can help, so what it's doing runs out and nothing new starts. Once it's been let go,
/// it's a CPU for the rest of the exchange.
unsafe fn hold(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, status: i32, wrong_round: bool, in_time: bool) {
    if r.hold_over {
        return;
    }
    let airborne = StatusModule::situation_kind(boma) != *SITUATION_KIND_GROUND;
    // In the air it can't turn around, so facing the wrong way for every move allowed won't change there.
    if !in_time
        || is_in_hitstun(boma)
        || (airborne && wrong_round)
        || !(free_on_ground(status) || free_in_air(status) || ends_soon(status) || winds_down(status))
    {
        let_go(r, now);
        return;
    }
    if !r.held {
        partner::set_owner(Some(r.partner));
        r.held = true;
        r.held_at = Some(now);
    }
    partner::publish(pad(NEUTRAL, 0), None);
}

/// Gives its AI back, for the rest of the exchange.
fn let_go(r: &mut Rep, now: u32) {
    if r.held {
        partner::set_owner(None);
        r.held = false;
        r.let_go_at = Some(now);
    }
    r.hold_over = true;
}

#[derive(Clone, Copy, PartialEq, Debug)]
enum Start {
    Ground,
    Air,
    /// Dashing (or dashing back) or running, the stick held: it can jump out of it (`plan::Partner::Running`).
    Run,
}

/// A dash, a dash back or a run, which a return can start from (`Start::Run`).
fn running_status(status: i32) -> bool {
    status == *FIGHTER_STATUS_KIND_DASH || status == *FIGHTER_STATUS_KIND_TURN_DASH || status == *FIGHTER_STATUS_KIND_RUN
}

/// The partner as `plan::Partner::Running`: where it is in a run held from standing, by its dash's frame (in a dash) or its speed.
unsafe fn running_partner(boma: &mut BattleObjectModuleAccessor, kit: &Kit, x: f32, y: f32, vx: f32, facing: f32, partner: i32) -> Partner {
    let status = StatusModule::status_kind(boma);
    let dash = (status == *FIGHTER_STATUS_KIND_DASH || status == *FIGHTER_STATUS_KIND_TURN_DASH)
        .then(|| MotionModule::frame(boma).max(0.0) as u32 + 1);
    let t = run_frame_for(kit, vx.abs(), dash);
    Partner::Running { x, y, t, run_room: run_room(partner, x, facing, *FIGHTER_STATUS_KIND_WAIT) }
}

fn free_on_ground(status: i32) -> bool {
    [
        *FIGHTER_STATUS_KIND_WAIT,
        *FIGHTER_STATUS_KIND_WALK,
        *FIGHTER_STATUS_KIND_TURN,
        *FIGHTER_STATUS_KIND_SQUAT,
        *FIGHTER_STATUS_KIND_SQUAT_WAIT,
        *FIGHTER_STATUS_KIND_SQUAT_RV,
    ]
    .contains(&status)
}

fn free_in_air(status: i32) -> bool {
    [
        *FIGHTER_STATUS_KIND_JUMP,
        *FIGHTER_STATUS_KIND_JUMP_AERIAL,
        // A midair jump of a fighter with several (Kirby, Jigglypuff, Meta Knight, ...: the kit's `double_jump` status).
        *FIGHTER_STATUS_KIND_FLY,
        *FIGHTER_STATUS_KIND_FALL,
        *FIGHTER_STATUS_KIND_FALL_AERIAL,
    ]
    .contains(&status)
}

/// Whether a status ends by itself soon enough to wait out: normal attacks, landings, dodges, shield and a jump's squat. Not specials,
/// which can run long and change with what it holds, and not grabs, where stopping its AI would leave it holding someone.
/// A dash or a run: held with the stick let go, it brakes to a stand, and the return starts from there (not from the run itself,
/// whose brake isn't modelled). Its CPU AI had Mario running at the hit in 48 of 240 box reps, where it used to be let go for the
/// whole exchange (SSBU Reversing Agent docs/PARTNER_CAST.md).
fn winds_down(status: i32) -> bool {
    [
        *FIGHTER_STATUS_KIND_DASH,
        *FIGHTER_STATUS_KIND_RUN,
        *FIGHTER_STATUS_KIND_RUN_BRAKE,
        *FIGHTER_STATUS_KIND_TURN_DASH,
        *FIGHTER_STATUS_KIND_TURN_RUN,
        *FIGHTER_STATUS_KIND_TURN_RUN_BRAKE,
    ]
    .contains(&status)
}

fn ends_soon(status: i32) -> bool {
    (*FIGHTER_STATUS_KIND_ATTACK..=*FIGHTER_STATUS_KIND_ATTACK_AIR).contains(&status)
        || [
            *FIGHTER_STATUS_KIND_WALK_BRAKE,
            *FIGHTER_STATUS_KIND_JUMP_SQUAT,
            *FIGHTER_STATUS_KIND_LANDING,
            *FIGHTER_STATUS_KIND_LANDING_LIGHT,
            *FIGHTER_STATUS_KIND_LANDING_ATTACK_AIR,
            *FIGHTER_STATUS_KIND_GUARD_ON,
            *FIGHTER_STATUS_KIND_GUARD,
            *FIGHTER_STATUS_KIND_GUARD_OFF,
            *FIGHTER_STATUS_KIND_ESCAPE,
            *FIGHTER_STATUS_KIND_ESCAPE_F,
            *FIGHTER_STATUS_KIND_ESCAPE_B,
            *FIGHTER_STATUS_KIND_ESCAPE_AIR,
        ]
        .contains(&status)
}

/// Where a return can start from right now, if it can. Measured on 13.0.5: a jump comes straight out of all the free ground statuses
/// and keeps the facing it shows, and a forward air doesn't change a free fall. Something that ends by itself counts as over once the
/// game would let it jump or attack, which is usually well before its animation finishes.
unsafe fn can_start(boma: &mut BattleObjectModuleAccessor, status: i32, vy: f32, vy_was: f32) -> Option<Start> {
    if is_in_hitstun(boma) {
        return None;
    }
    if StatusModule::situation_kind(boma) == *SITUATION_KIND_GROUND {
        let free = free_on_ground(status) || ends_soon(status);
        let can_jump = WorkModule::is_enable_transition_term(boma, *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_JUMP_SQUAT);
        if running_status(status) && can_jump {
            return Some(Start::Run);
        }
        return (free && can_jump).then_some(Start::Ground);
    }
    let free = free_in_air(status) || ends_soon(status);
    let can_attack = WorkModule::is_enable_transition_term(boma, *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_ATTACK_AIR);
    // A jump's first frames rise by the animation, which the fall ahead doesn't know.
    let gravity = WorkModule::get_param_float(boma, hash40("air_accel_y"), 0);
    let cap = WorkModule::get_param_float(boma, hash40("air_speed_y_stable"), 0);
    let change = vy - vy_was;
    let falling = (change + gravity).abs() < FREE_FALL_TOLERANCE || (vy <= -cap + FREE_FALL_TOLERANCE && change.abs() < FREE_FALL_TOLERANCE);
    (free && can_attack && falling).then_some(Start::Air)
}

/// Less than this between the predicted flight and the target across isn't moved for (`path_shifted`).
const PATH_SHIFT_MIN: f32 = 0.05;

/// The forced plan for a rep tag, if `partner/force_plans.txt` has one (test builds): whether it turns, and the plan.
#[cfg(feature = "partner_test")]
fn forced_plan(tag: u32) -> Option<(bool, Plan)> {
    static PLANS: Lazy<Vec<(u32, bool, Plan)>> = Lazy::new(|| {
        let text = std::fs::read_to_string("sd:/ultimate/TrainingModpack/partner/force_plans.txt").unwrap_or_default();
        text.lines()
            .filter_map(|l| {
                let w: Vec<&str> = l.split_whitespace().collect();
                let v: Vec<i32> = w.get(2)?.split(',').filter_map(|x| x.parse().ok()).collect();
                if v.len() < 7 {
                    return None;
                }
                let plan = Plan {
                    jump_on: v[0] as u32, run: v[1] as u32, short: v[2] != 0, double_on: v[3] as u32, fast_fall_on: v[4] as u32,
                    stick: v[5] as i8, attack_on: v[6] as u32, hit_on: 0, hit_frame: 0, margin: 0.0, robust: false, deep: false, sling: 0, flip: 0,
                };
                Some((w.first()?.parse().ok()?, *w.get(1)? == "1", plan))
            })
            .collect()
    });
    PLANS.iter().find(|p| p.0 == tag).map(|p| (p.1, p.2))
}

/// How many frames of stick turn it around from here, or 0 if it can't. From standing or a walk, two: the turn shows, with its new
/// facing, on the frame after the second. A crouch has to stand up first, which takes eight. A turn already under way can't be
/// reversed in time, and it can't turn in the air. Switch, 13.0.5.
fn frames_to_turn(start: Start, status: i32) -> u32 {
    if start != Start::Ground {
        0
    } else if status == *FIGHTER_STATUS_KIND_WAIT || status == *FIGHTER_STATUS_KIND_WALK {
        2
    } else if status == *FIGHTER_STATUS_KIND_SQUAT_WAIT {
        8
    } else {
        0
    }
}

/// The weakest of an aerial's moves, by damage: its late hit, or its only one.
fn weakest(aerial: Aerial) -> Option<Hit> {
    partner_kit().hits_of(aerial).copied().min_by(|a, b| a.damage.0.total_cmp(&b.damage.0))
}

/// The strongest of an aerial's moves, if it has more than one: its sweet spot or meteor.
fn strongest(aerial: Aerial) -> Option<Hit> {
    partner_kit().hits_of(aerial).nth(1)?;
    partner_kit().hits_of(aerial).copied().max_by(|a, b| a.damage.1.total_cmp(&b.damage.1))
}

/// The strongest of an aerial's moves that sends down: Zelda's down-air meteor, or a split one (`Hit::split`: Captain Falcon's, as
/// much as his leg box). Before, its strongest move by damage: Zelda's meteor, but a tie with a split one's other boxes.
fn meteor(aerial: Aerial) -> Option<Hit> {
    partner_kit().hits_of(aerial).copied().filter(|h| h.sends == Sends::Down).max_by(|a, b| a.damage.1.total_cmp(&b.damage.1))
}

/// The move a rep starts with, until the row's is chosen: the forward air's late hit (a kit with no moves is never used).
fn fallback_hit() -> Hit {
    weakest(Aerial::Fair).unwrap_or(partner_kit().hits[0])
}

/// Whether a move has to turn around first. One that sends ahead has to face you, and one that sends behind has to face away. One
/// that sends away from the partner, up or down needn't.
fn turns(hit: Hit, away: bool) -> bool {
    match hit.sends {
        Sends::Ahead => away,
        Sends::Behind => !away,
        _ => false,
    }
}

/// How many moves a rep can plan with, in order (one for each aerial).
const CHOICES: usize = 5;
/// At The Hit's planning frame starts no new move in its second pass (`EXTRA_STEPS`) once it has made this many arcs: on Switch 1
/// (2026-11-16) Captain Falcon's frames that went through every move twice took up to 22.5 ms at about 1,200 arcs (SSBU Reversing
/// Agent docs/PARTNER_DI.md).
const FRAME_ARCS: u32 = 800;

/// The moves to plan with, in order, each with whether it has to turn around first. `away` is that it faces away from you. Each
/// aerial's weakest move is its late hit, and its strongest its sweet spot or meteor. Auto takes the late hit of the forward or
/// back air that needs no turn, and facing away on the ground, if the back air has no plan, the forward air after a turn (the
/// return before back airs). For a partner other than Zelda, Auto tries every aerial (`auto_any`).
fn choices(moves: PartnerMove, away: bool) -> [Option<(Hit, bool)>; CHOICES] {
    let with_turn = |hit: Option<Hit>| hit.map(|h| (h, turns(h, away)));
    let two = |a: Option<(Hit, bool)>, b: Option<(Hit, bool)>| {
        let mut out = [None; CHOICES];
        out[0] = a;
        out[1] = b;
        out
    };
    // A partner other than Zelda asked for an aerial lands any of its hits (`any_of`): hers her late hit, or the hits chosen on its
    // page (`zelda_asked`). A test rep's old Sweet Spot or Meteor entry (`TEST_PICK`) plans that hit as the entry did.
    let asked = |a: Aerial| match (TEST_PICK.load(Relaxed), air_string_hit(a)) {
        (PICK_SWEET, _) => two(with_turn(strongest(a)), None),
        (PICK_METEOR, _) => two(with_turn(meteor(a)), None),
        (_, Some(h)) => two(with_turn(Some(h)), None),
        (_, None) if partner_is_zelda() => zelda_asked(a, away),
        (_, None) => any_of(a, away),
    };
    match moves {
        PartnerMove::FORWARD_AIR => asked(Aerial::Fair),
        PartnerMove::BACK_AIR => asked(Aerial::Bair),
        PartnerMove::NEUTRAL_AIR => asked(Aerial::Nair),
        PartnerMove::UP_AIR => asked(Aerial::Uair),
        PartnerMove::DOWN_AIR => asked(Aerial::Dair),
        // A special on the Return Move row whose ground version made no plan (`watch_ground` hands it on, TAIGA-1-US-31): its air
        // version, any of its hits.
        PartnerMove::NEUTRAL_SPECIAL if !partner_is_zelda() => any_of(Aerial::SpN, away),
        PartnerMove::SIDE_SPECIAL if !partner_is_zelda() => any_of(Aerial::SpS, away),
        PartnerMove::UP_SPECIAL if !partner_is_zelda() => any_of(Aerial::SpHi, away),
        PartnerMove::DOWN_SPECIAL if !partner_is_zelda() => any_of(Aerial::SpLw, away),
        _ if !partner_is_zelda() => auto_any(away),
        _ if away => two(with_turn(weakest(Aerial::Bair)), with_turn(weakest(Aerial::Fair))),
        _ => two(with_turn(weakest(Aerial::Fair)), None),
    }
}

/// Zelda asked for an aerial (TAIGA-1-US-45): her kit's moves of it that have a box chosen on its page (X), in the kit's order (the
/// late hit, then the sweet spot or meteor), or with nothing chosen her late hit, as before. Her forward and back air's Lightning
/// Kick is the sweet spot Fair / Bair Sweet Spot planned, and her down air's Clean the meteor Dair Meteor planned: those entries are
/// these choices now. Before, her plain aerial planned the late hit whatever was chosen, and a chosen sweet spot had no plan.
fn zelda_asked(aerial: Aerial, away: bool) -> [Option<(Hit, bool)>; CHOICES] {
    let kit = partner_kit();
    let mut out = [None; CHOICES];
    if let Some((pairs, _)) = super::hit_choice::chosen_boxes(PARTNER_KIND.load(Relaxed), HitMove::Air(aerial)) {
        let held = |h: &Hit| {
            let attack = kit.attack(h);
            attack.boxes.iter().any(|b| attack.wants(b) && pairs.binary_search(&(b.frame, b.id)).is_ok())
        };
        for (slot, hit) in out.iter_mut().zip(kit.hits_of(aerial).copied().filter(held)) {
            *slot = Some((hit, turns(hit, away)));
        }
        if out[0].is_some() {
            return out;
        }
    }
    out[0] = weakest(aerial).map(|h| (h, turns(h, away)));
    out
}

/// Auto for a partner other than Zelda, whose forward and back air may be slow or send down (Mario's forward air starts on frame 16
/// and spikes): of each aerial, its weakest move that sends the target toward you (ahead or behind it, after a turn if it must, or
/// away from the partner), with the stronger tiers above it that send the same way (`with_tiers_above`), those that need no turn
/// first, then the soonest first (the first frame its boxes are up).
fn auto_any(away: bool) -> [Option<(Hit, bool)>; CHOICES] {
    let kit = partner_kit();
    let mut found: Vec<(Hit, bool, u32)> = AERIALS
        .iter()
        .filter_map(|&a| {
            let hit = kit
                .hits_of(a)
                .copied()
                .filter(|h| matches!(h.sends, Sends::Ahead | Sends::Behind | Sends::Away))
                .min_by(|x, y| x.damage.0.total_cmp(&y.damage.0))?;
            let hit = with_tiers_above(hit);
            let first = first_frame(&hit)?;
            Some((hit, turns(hit, away), first))
        })
        .collect();
    found.sort_by_key(|&(_, turn, first)| (turn, first));
    let mut out = [None; CHOICES];
    for (slot, (hit, turn, _)) in out.iter_mut().zip(found) {
        *slot = Some((hit, turn));
    }
    out
}

/// An aerial asked for, for a partner other than Zelda: any of its hits (the hit-choice plan, SSBU Reversing Agent
/// docs/PARTNER_HIT_CHOICE.md). For each way it sends, its weakest hit with the stronger tiers above it that send the same way
/// (`with_tiers_above`): those that send toward you (ahead, behind, away) first, then up and down; those that need no turn
/// first; then the soonest. Before, it was the weakest hit only (Zelda's rule for her late forward and back air), and a stronger
/// box with a lower id met the target first: Pit's back air wants its 8% box, mostly under the 12% one, and landed 15% of its
/// reps; Falco's 29% (M2, 2026-11-19, docs/PARTNER_CAST.md "The weakest partners", cause 3).
fn any_of(aerial: Aerial, away: bool) -> [Option<(Hit, bool)>; CHOICES] {
    let kit = partner_kit();
    let mut ways: Vec<Sends> = Vec::new();
    for h in kit.hits_of(aerial) {
        if !ways.contains(&h.sends) {
            ways.push(h.sends);
        }
    }
    let mut found: Vec<(Hit, bool, bool, u32)> = ways
        .into_iter()
        .filter_map(|way| {
            let hit = kit.hits_of(aerial).copied().filter(|h| h.sends == way).min_by(|x, y| x.damage.0.total_cmp(&y.damage.0))?;
            let hit = with_tiers_above(hit);
            let first = first_frame(&hit)?;
            let toward = matches!(way, Sends::Ahead | Sends::Behind | Sends::Away);
            Some((hit, turns(hit, away), toward, first))
        })
        .collect();
    found.sort_by_key(|&(_, turn, toward, first)| (!toward, turn, first));
    let own: Vec<Hit> = found.iter().map(|f| f.0).collect();
    let extra = chosen_extra(aerial, away, &own);
    let mut list: Vec<(Hit, bool)> = found.into_iter().map(|(h, t, _, _)| (h, t)).chain(extra).collect();
    // A chosen hit in both facings (the user, 2026-11-20: Captain Falcon's Tipman "keeps trying to go for the reverse hit ... when
    // it's just more consistent to turn your back"): the planning frame keeps the best of them (`choice_mode`).
    if super::hit_choice::chosen_boxes(PARTNER_KIND.load(Relaxed), HitMove::Air(aerial)).is_some() {
        let n = list.len();
        for k in 0..n {
            let (h, t) = list[k];
            if !list.contains(&(h, !t)) {
                list.push((h, !t));
            }
        }
    }
    let mut out = [None; CHOICES];
    for (slot, (hit, turn)) in out.iter_mut().zip(list) {
        *slot = Some((hit, turn));
    }
    out
}

/// A move widened to the stronger tiers of its aerial that send the same way, as long as their wanted damages run on with no other
/// box's between (a move has one range): for Auto, any of them returns the target, and threading the weakest between the others is
/// what missed. Box, 2026-11-15 (SSBU Reversing Agent docs/PARTNER_CAST.md): Kirby's neutral air, its late 4% wanted, was met first
/// by its 6% in 23 of 30 reps against Jigglypuff; Mario's clean 8% met Donkey Kong before the late 5% in 4 of 30.
fn with_tiers_above(hit: Hit) -> Hit {
    let mut tiers: Vec<Hit> = partner_kit().hits_of(hit.aerial).copied().filter(|h| h.sends == hit.sends).collect();
    tiers.sort_by(|x, y| x.wanted_from.total_cmp(&y.wanted_from));
    let mut out = hit;
    for t in tiers.iter().filter(|t| t.wanted_from >= hit.wanted_below) {
        // A split tier is told by the way the target goes, which only holds for its own boxes (`Hit::split`).
        if (t.wanted_from - out.wanted_below).abs() > 1e-3 || t.split != out.split {
            break;
        }
        out.wanted_below = t.wanted_below;
        out.damage.1 = t.damage.1;
        out.dealt_clear = out.dealt_clear && t.dealt_clear;
    }
    out
}

/// The chosen boxes of every planned move (`with_choice`), kept for the planner's `Move<'static>`: one copy of each set.
static CHOSEN_BOXES: Lazy<Mutex<Vec<&'static [(u32, u32)]>>> = Lazy::new(|| Mutex::new(Vec::new()));

fn chosen_slice(pairs: Vec<(u32, u32)>) -> &'static [(u32, u32)] {
    let mut all = CHOSEN_BOXES.lock().unwrap();
    if let Some(&s) = all.iter().find(|s| s[..] == pairs[..]) {
        return s;
    }
    let s: &'static [(u32, u32)] = Box::leak(pairs.into_boxed_slice());
    all.push(s);
    s
}

/// The menu's hit choice for a move (the hit-choice plan's step 2, SSBU Reversing Agent docs/PARTNER_HIT_CHOICE.md): of the
/// option's wanted boxes (its way and damage tiers), only the chosen hits' (`hit_choice::chosen_boxes`). An option with none of
/// them wants nothing: it makes no plan, and the options leave it out (`first_frame`). Nothing chosen (Auto): the option as it
/// was. Also each chosen hit's name and damage, for the result.
/// A ground hit's attack with the hit-choice menu's choices, except the jab string's (follow-through): the menu's jab choices are
/// jab 1's boxes, which the string plans through as holds.
fn ground_with_choice(hit: &GroundHit) -> (Move<'static>, Vec<super::hit_choice::Chosen>) {
    let attack = partner_kit().ground_attack(hit);
    if hit.string { (attack, Vec::new()) } else { with_choice(attack, HitMove::Ground(hit.mv)) }
}

fn with_choice(attack: Move<'static>, mv: HitMove) -> (Move<'static>, Vec<super::hit_choice::Chosen>) {
    let Some((pairs, named)) = super::hit_choice::chosen_boxes(PARTNER_KIND.load(Relaxed), mv) else {
        return (attack, Vec::new());
    };
    // A "Full" hit's first hit is planned through, as holds (`plan::Move::through`): not a box the plan wants.
    let early: Vec<(u32, u32)> = named.iter().flat_map(|c| c.full_early.iter().copied()).collect();
    let mut keep: Vec<(u32, u32)> = attack
        .boxes
        .iter()
        .filter(|b| attack.wants(b) && pairs.binary_search(&(b.frame, b.id)).is_ok() && !early.contains(&(b.frame, b.id)))
        .map(|b| (b.frame, b.id))
        .collect();
    keep.sort_unstable();
    keep.dedup();
    if keep.is_empty() {
        // A ground move's Hit 1 (Captain Falcon's up smash: its early boxes, which its late hit plans through as holds, `kit::late_hit`):
        // those boxes wanted, any damage, no holds; whatever lands after it no longer matters (the user, 2026-11-22: "the hit1/2/full").
        if matches!(mv, HitMove::Ground(_)) {
            let mut own: Vec<(u32, u32)> =
                attack.boxes.iter().map(|b| (b.frame, b.id)).filter(|p| pairs.binary_search(p).is_ok() && !early.contains(p)).collect();
            own.sort_unstable();
            own.dedup();
            if !own.is_empty() {
                return (Move { wanted_from: 0.0, wanted_below: f32::MAX, chosen: chosen_slice(own), holds: &[], through: false, then_clear: false, ..attack }, named);
            }
        }
        return (Move { wanted_from: f32::MAX, wanted_below: f32::MAX, chosen: &[], ..attack }, named);
    }
    let full = named.iter().any(|c| !c.full_early.is_empty() && c.pairs.iter().any(|p| keep.contains(p)));
    if !full {
        let last = keep.iter().map(|p| p.0).max().unwrap_or(0);
        let then_clear = attack.holds.is_empty() && attack.boxes.iter().any(|b| b.frame > last);
        let holds = if then_clear { full_holds(mv, attack.holds, &keep) } else { attack.holds };
        // A ground hit chosen to land alone (Captain Falcon's up smash Hit 2): its earlier boxes are other hits to keep clear of, not
        // holds to come through (planned through them, Hit 1 landed first in 20 of 32 reps: PC lane us5, 2026-11-22).
        let alone = matches!(mv, HitMove::Ground(_)) && named.iter().all(|c| !c.windows.is_empty());
        let holds = if alone { &[][..] } else { holds };
        return (Move { chosen: chosen_slice(keep), holds, then_clear, ..attack }, named);
    }
    let holds = full_holds(mv, attack.holds, &early);
    (Move { chosen: chosen_slice(keep), holds, through: true, ..attack }, named)
}

/// The holds of a move planned through a "Full" hit's first hit (`with_choice`): its own holds, and the first hit's boxes as
/// holds too, each with what its launch needs (the kit's box data). Kept as `chosen_slice` keeps the chosen boxes.
fn full_holds(mv: HitMove, own: &'static [Hold], early: &[(u32, u32)]) -> &'static [Hold] {
    let HitMove::Air(aerial) = mv else { return own };
    let mut holds: Vec<Hold> = own.to_vec();
    for b in partner_kit().boxes.iter().filter(|b| b.aerial == aerial && b.in_air()) {
        let (frame, id) = (b.hitbox.frame, b.hitbox.id);
        if early.contains(&(frame, id)) && !holds.iter().any(|h| h.frame == frame && h.id == id) {
            holds.push(Hold { frame, id, fkb: b.fkb, angle: b.angle, lr: b.lr() });
        }
    }
    holds.sort_by_key(|h| (h.frame, h.id));
    let mut all = FULL_HOLDS.lock().unwrap();
    if let Some(&s) = all.iter().find(|s| s.len() == holds.len() && s.iter().zip(&holds).all(|(a, b)| a.frame == b.frame && a.id == b.id)) {
        return s;
    }
    let s: &'static [Hold] = Box::leak(holds.into_boxed_slice());
    all.push(s);
    s
}

static FULL_HOLDS: Lazy<Mutex<Vec<&'static [Hold]>>> = Lazy::new(|| Mutex::new(Vec::new()));

/// Options for chosen hits that none of the move's own options holds (`with_choice` leaves each of those wanting nothing): a
/// separate early hit (Captain Falcon's neutral air Hit 1, the 4% kick that sends up; the user, 2026-11-20: the build "didn't know
/// that Nair 1 existed"). Each plans its own boxes, any damage, sending the way its first box does; the planner then times the
/// jump and the attack so it meets the target (and any later hit no longer matters).
fn chosen_extra(aerial: Aerial, away: bool, options: &[Hit]) -> Vec<(Hit, bool)> {
    let Some((_, named)) = super::hit_choice::chosen_boxes(PARTNER_KIND.load(Relaxed), HitMove::Air(aerial)) else { return Vec::new() };
    let kit = partner_kit();
    let held = |pairs: &[(u32, u32)]| {
        options.iter().any(|h| {
            let a = with_choice(kit.attack(h), HitMove::Air(aerial)).0;
            kit.air_boxes(aerial).iter().any(|b| a.wants(b) && pairs.contains(&(b.frame, b.id)))
        })
    };
    named
        .iter()
        .filter(|c| c.full_early.is_empty() && !held(&c.pairs))
        .map(|c| {
            let sends = kit
                .boxes
                .iter()
                .find(|b| b.aerial == aerial && b.in_air() && c.pairs.contains(&(b.hitbox.frame, b.hitbox.id)))
                .and_then(|b| b.sends())
                .unwrap_or(Sends::Ahead);
            let hit = Hit { aerial, sends, tier: 0, tiers: 1, damage: c.damage, wanted_from: 0.0, wanted_below: f32::MAX, dealt_clear: false, split: false, string: false };
            (hit, turns(hit, away))
        })
        .collect()
}

/// The chosen hit that landed, if any: its damage (dealt fresh, `kit::FRESH_DAMAGE`, as Training deals every hit, and for an
/// aerial from a short hop too, `kit::SHORT_HOP_DAMAGE`), on an attack frame `k` of its windows, give or take one. Damage alone
/// can't tell some: Captain Falcon's up air has a 9% box in its clean window (the knee) and its late one (the Tipman's leg). On
/// the box (2026-11-20, test hc), 3 of 6 "Tipman" reps dealt the clean leg's 10% from a short hop (8.93), on attack frame 7.
fn chosen_landed(choice: &[super::hit_choice::Chosen], dealt: f32, air: bool, k: Option<u32>, holds_landed: u32) -> Option<String> {
    let factors: &[f32] = if air { &[FRESH_DAMAGE, SHORT_HOP_DAMAGE * FRESH_DAMAGE] } else { &[FRESH_DAMAGE] };
    choice
        .iter()
        .find(|c| {
            (c.full_early.is_empty() || holds_landed > 0)
                && factors.iter().any(|f| dealt / f >= c.damage.0 - 0.03 && dealt / f <= c.damage.1 + 0.03)
                && (c.by_damage || c.windows.is_empty() || k.map_or(true, |k| c.windows.iter().any(|&(a, b)| k + 1 >= a && k <= b + 1)))
        })
        .map(|c| c.name.clone())
}

/// The attack frame a hit on `frame` landed on (1 = the attack's first), from its first attack status (`Rep::attack_seen`).
fn hit_attack_frame(r: &Rep, frame: u32) -> Option<u32> {
    if r.hit.map_or(false, |(f, _)| f == frame) && r.hit_motion.is_some() {
        return r.hit_motion;
    }
    r.attack_seen.filter(|&s| frame >= s).map(|s| frame - s + 1)
}

/// The first frame a move's wanted boxes are up.
fn first_frame(hit: &Hit) -> Option<u32> {
    let kit = partner_kit();
    let attack = air_with_choice(hit).0;
    let boxes = if hit.string { attack.boxes } else { kit.air_boxes(hit.aerial) };
    boxes.iter().filter(|b| attack.wants(b)).map(|b| b.frame as u32).min()
}

/// An aerial hit's attack with the hit-choice menu's choices, except an aerial string's (follow-through): the menu's choices are the
/// first part's boxes, which the string plans through as holds.
fn air_with_choice(hit: &Hit) -> (Move<'static>, Vec<super::hit_choice::Chosen>) {
    let attack = partner_kit().attack(hit);
    if hit.string { (attack, Vec::new()) } else { with_choice(attack, HitMove::Air(hit.aerial)) }
}

/// Follow-through on (the Partner tab): an aerial with a string (Sora's neutral and forward air) is its whole string.
fn air_string_hit(a: Aerial) -> Option<Hit> {
    if read_with(&MENU, |m| m.partner_follow_through) != PartnerFollowThrough::ON {
        return None;
    }
    partner_kit().air_string(a).map(|s| s.hit)
}

/// Whether to press for an aerial string's next part now (`kit::AirString`): once the part's own motion frame reaches its window,
/// again `JAB_STRING_RETAP` frames later while the part hasn't changed.
fn air_string_press(boma: *mut BattleObjectModuleAccessor, r: &mut Rep) -> bool {
    if !r.chosen.string {
        return false;
    }
    let Some(s) = partner_kit().air_string(r.chosen.aerial) else { return false };
    let motion = unsafe { MotionModule::motion_kind(boma) };
    let Some((i, press)) = s.parts.iter().enumerate().find_map(|(i, (m, p))| (hash40(m) == motion).then_some((i as u32 + 1, *p))) else {
        return false;
    };
    let Some(press) = press else { return false };
    let frame = unsafe { MotionModule::frame(boma) } as u32 + 1;
    if frame < press {
        return false;
    }
    let since = if r.string_pressed == i { r.string_last_tap.wrapping_add(1) } else { JAB_STRING_RETAP };
    r.string_pressed = i;
    r.string_last_tap = since;
    if since >= JAB_STRING_RETAP {
        r.string_last_tap = 0;
        r.string_taps.push((i, frame));
        true
    } else {
        false
    }
}

/// The aerial the move is, for the attack input. None for an air special (TAIGA-1-US-31): it's pressed with the special button and
/// its stick (`air_special_press`), no aerial command.
unsafe fn air_kind(hit: &Hit) -> Option<i32> {
    Some(match hit.aerial {
        Aerial::Fair => *FIGHTER_COMMAND_ATTACK_AIR_KIND_F,
        Aerial::Bair => *FIGHTER_COMMAND_ATTACK_AIR_KIND_B,
        Aerial::Nair => *FIGHTER_COMMAND_ATTACK_AIR_KIND_N,
        Aerial::Uair => *FIGHTER_COMMAND_ATTACK_AIR_KIND_HI,
        Aerial::Dair => *FIGHTER_COMMAND_ATTACK_AIR_KIND_LW,
        Aerial::SpN | Aerial::SpS | Aerial::SpHi | Aerial::SpLw => return None,
    })
}

/// An air special's press (TAIGA-1-US-31): the special button, the stick as the capture pressed it (sp10: neutral, toward the facing
/// `lr`, up, down). Wavebounced (`Plan::flip` 2), as sp12 pressed it: the stick back (the neutral special at `AIR_TURN_PRESS_X`, a
/// turnaround; the side special full back).
fn air_special_press(hit: &Hit, held: Buttons, lr: f32, flip: u8) -> MappedInputs {
    let buttons = Buttons::from_bits_truncate(SPECIAL.bits() | held.bits());
    let back = -(lr.signum() as i8);
    match hit.aerial {
        Aerial::SpN if flip == 2 => pad_xy(buttons, back * AIR_TURN_PRESS_X, 0),
        Aerial::SpS if flip == 2 => pad_xy(buttons, back * STICK, 0),
        Aerial::SpS => pad_xy(buttons, lr.signum() as i8 * STICK, 0),
        Aerial::SpHi => pad_xy(buttons, 0, STICK),
        Aerial::SpLw => pad_xy(buttons, 0, -STICK),
        _ => pad_xy(buttons, 0, 0),
    }
}

/// The stick under an air move once it's out: the plan's drift, except under an air special, whose path (`Move::phys`) the capture
/// measured with the stick let go; B-reversed (`Plan::flip` 1) the stick back, wavebounced (2) forward, for `REV_HOLD` frames after
/// its press (`since`: frames since it), against or along the facing it was pressed with (`press_lr`), as sp11 and sp12 held it.
fn under_attack_stick(hit: &Hit, stick: i8, flip: u8, since: u32, press_lr: f32) -> i8 {
    if !hit.aerial.is_special() {
        return stick;
    }
    let way = press_lr.signum() as i8;
    match flip {
        1 if since >= 1 && since <= training_mod_partner::plan::REV_HOLD => -way * STICK,
        2 if since >= 1 && since <= training_mod_partner::plan::REV_HOLD => way * STICK,
        _ => 0,
    }
}

/// The neutral special's turnaround press in the air (sp12; story 32's ground `TURN_PRESS_X`: 40 to 76 turns it, 88 on is the side
/// special).
const AIR_TURN_PRESS_X: i8 = 52;

/// Whether the partner shows the air move it pressed: the aerial's status, or for an air special any status but a jump's or a fall's
/// (the specials' own, each fighter's).
fn in_air_move(hit: &Hit, status: i32) -> bool {
    if hit.aerial.is_special() { !free_in_air(status) && status != *FIGHTER_STATUS_KIND_JUMP_SQUAT } else { status == *FIGHTER_STATUS_KIND_ATTACK_AIR }
}

/// Where a move stands among its aerial's.
#[derive(Clone, Copy, PartialEq)]
enum Rank {
    Only,
    Late,
    Strong,
    Between,
}

fn rank(hit: &Hit) -> Rank {
    match strongest(hit.aerial) {
        None => Rank::Only,
        Some(s) if s == *hit => Rank::Strong,
        _ if weakest(hit.aerial) == Some(*hit) => Rank::Late,
        _ => Rank::Between,
    }
}

/// The move's name, for the log and the notice. An aerial with one move goes by the aerial's name. With more, its weakest is the late
/// hit (the bare name in the log) and its strongest the sweet spot, or the meteor if it sends down.
fn move_name(hit: &Hit) -> (&'static str, &'static str) {
    let names = match hit.aerial {
        Aerial::Nair => [("nair", "Neutral air"), ("nair", "Late neutral air"), ("nair_sweet", "Neutral air sweet spot"), ("nair_meteor", "Neutral air meteor")],
        Aerial::Fair => [("fair", "Forward air"), ("fair", "Late forward air"), ("fair_sweet", "Forward air sweet spot"), ("fair_meteor", "Forward air meteor")],
        Aerial::Bair => [("bair", "Back air"), ("bair", "Late back air"), ("bair_sweet", "Back air sweet spot"), ("bair_meteor", "Back air meteor")],
        Aerial::Uair => [("uair", "Up air"), ("uair", "Late up air"), ("uair_sweet", "Up air sweet spot"), ("uair_meteor", "Up air meteor")],
        Aerial::Dair => [("dair", "Down air"), ("dair", "Late down air"), ("dair_sweet", "Down air sweet spot"), ("dair_meteor", "Down air meteor")],
        Aerial::SpN => [("sp_air_n", "Air neutral special"); 4],
        Aerial::SpS => [("sp_air_s", "Air side special"); 4],
        Aerial::SpHi => [("sp_air_hi", "Air up special"); 4],
        Aerial::SpLw => [("sp_air_lw", "Air down special"); 4],
    };
    // A split hit (`Hit::split`): the meteor, or the aerial's other boxes, doing as much.
    if hit.split {
        return if hit.sends == Sends::Down { names[3] } else { names[0] };
    }
    match rank(hit) {
        Rank::Only | Rank::Between => names[0],
        Rank::Late => names[1],
        Rank::Strong if hit.sends == Sends::Down => names[3],
        Rank::Strong => names[2],
    }
}

/// The boxes of the aerial it doesn't want, for the notice: what reached instead.
fn other_boxes(hit: &Hit) -> &'static str {
    let holds = partner_kit().boxes.iter().any(|b| b.aerial == hit.aerial && b.in_air() && b.holds());
    if hit.split {
        return if hit.sends == Sends::Down { "a box that sends up" } else { "the meteor" };
    }
    match rank(hit) {
        Rank::Strong => "the late hit",
        Rank::Late if strongest(hit.aerial).map_or(false, |s| s.sends == Sends::Down) => "the meteor",
        Rank::Late => "the sweet spot",
        Rank::Only if holds => "a multi-hit",
        _ => "another hit",
    }
}

/// A wanted damage range, for the log.
fn wanted_range(from: f32, below: f32) -> String {
    if below == f32::MAX {
        format!("{}-up", from)
    } else {
        format!("{}-{}", from, below)
    }
}

/// The move's wanted damage range, for the log.
fn wanted(hit: &Hit) -> String {
    if hit.wanted_below == f32::MAX {
        format!("{}-up", hit.wanted_from)
    } else {
        format!("{}-{}", hit.wanted_from, hit.wanted_below)
    }
}

/// How far it can run along `facing` from here: none unless it's standing, and short of any other fighter on the ground.
unsafe fn run_room(partner: i32, x: f32, facing: f32, status: i32) -> f32 {
    run_room_skipping(partner, None, x, facing, status)
}

/// `run_room` leaving out one more fighter (`skip`, an entry id): one on the ground now that won't be on the frame planned for.
unsafe fn run_room_skipping(partner: i32, skip: Option<i32>, x: f32, facing: f32, status: i32) -> f32 {
    if status != *FIGHTER_STATUS_KIND_WAIT {
        return 0.0;
    }
    let mut room = f32::MAX;
    for (entry, fighter) in [FighterId::Player, FighterId::CPU, FighterId::CPU2, FighterId::CPU3].into_iter().enumerate() {
        if entry as i32 == partner || Some(entry as i32) == skip || !save_states::entry_is_active(entry as i32) {
            continue;
        }
        let Some(other) = try_get_module_accessor(*fighter) else { continue };
        if StatusModule::situation_kind(other) != *SITUATION_KIND_GROUND {
            continue;
        }
        let ahead = (PostureModule::pos_x(other) - x) * facing;
        if ahead > 0.0 {
            room = room.min((ahead - RUN_CLEARANCE).max(0.0));
        }
    }
    room
}

/// Which way the stick already applied pushes it: for the frame the first input is too late to change.
unsafe fn stick_sign(boma: &mut BattleObjectModuleAccessor) -> i8 {
    let stick = ControlModule::get_stick_x(boma);
    if stick.abs() < 0.2 {
        0
    } else {
        stick.signum() as i8
    }
}

/// Works out its fall from here until it reaches the ground, for the planner to use instead of the hop: the height above here on
/// each frame, starting with now.
unsafe fn fall_ahead(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, x: f32, y: f32, vx: f32, vy: f32) {
    let gravity = WorkModule::get_param_float(boma, hash40("air_accel_y"), 0);
    let cap = WorkModule::get_param_float(boma, hash40("air_speed_y_stable"), 0);
    r.air_hop.clear();
    r.air_hop.push(0.0);
    let (mut at_x, mut at_y, mut speed) = (x, y, vy);
    for _ in 1..MAX_FALL_FRAMES {
        speed = fall_step(speed, gravity, cap);
        let next = Point { x: at_x + vx, y: at_y + speed };
        if speed < 0.0 && matches!(flight::ground(boma, Point { x: at_x, y: at_y }, next), Some(Contact::Floor)) {
            break;
        }
        at_x = next.x;
        at_y = next.y;
        r.air_hop.push(at_y - y);
    }
}

/// A platform drop (docs/PARTNER_PLATFORMS.md, the PC lane's Battlefield capture 2026-11-23): the stick down on frame A (held 2
/// frames or more) shows SQUAT on A + 1 and A + 2, PASS on the ground on A + 3 and A + 4, and the fighter in the air on A + 5 at the
/// platform's height with a y speed of -`PASS_SPEED_Y`; from there it falls by its gravity to its fall cap. Exact for Captain Falcon
/// and Mario over 33 frames.
const DROP_SQUAT: u32 = 4;
const PASS_SPEED_Y: f32 = 0.5;
/// The stick held down this many frames from the press (2 is the least that drops; one frame crouches and stands again).
const DROP_HOLD: u32 = 3;
/// The ray's first step starts this far under the platform, so it doesn't meet the platform it drops through.
const DROP_BELOW: f32 = 0.05;

/// The drop's fall from a platform at `y`: the height under it on each airborne frame, from its first (0), until the frame before
/// it reaches the floor below (the hop's convention).
unsafe fn drop_fall(boma: &mut BattleObjectModuleAccessor, x: f32, y: f32) -> Vec<f32> {
    let gravity = WorkModule::get_param_float(boma, hash40("air_accel_y"), 0);
    let cap = WorkModule::get_param_float(boma, hash40("air_speed_y_stable"), 0);
    let mut out = vec![0.0];
    let (mut at_y, mut speed) = (y, -PASS_SPEED_Y);
    for k in 1..MAX_FALL_FRAMES {
        speed = fall_step(speed, gravity, cap);
        let from_y = if k == 1 { at_y - DROP_BELOW } else { at_y };
        if matches!(flight::ground(boma, Point { x, y: from_y }, Point { x, y: at_y + speed }), Some(Contact::Floor)) {
            break;
        }
        at_y += speed;
        out.push(at_y - y);
    }
    out
}

/// The stage's floors as the ground ray sees them from above, (y, x0, x1), once per stage: rays down every unit across, each
/// restarting under its last hit. Every floor also shows a line 1 to 2.5 above where fighters stand on it (Battlefield: 26.38 or 25.38
/// over 24.13, 2.50 over 0.02, by where the ray starts); of hits within `FLOOR_PAIR` of each other the lower is kept. Empty where no floor is above the lowest (no platforms:
/// arcs land where their hop ends, as before).
static STAGE_FLOORS: Mutex<(i32, Vec<(f32, f32, f32)>)> = Mutex::new((i32::MIN, Vec::new()));
const FLOOR_PAIR: f32 = 3.0;
const FLOOR_PROBE_X: i32 = 260;

unsafe fn stage_floors(boma: &mut BattleObjectModuleAccessor) -> Vec<(f32, f32, f32)> {
    use crate::training::partner::vector::GameVector;
    let stage = smash::app::stage::get_stage_id();
    if let Ok(cached) = STAGE_FLOORS.lock() {
        if cached.0 == stage {
            return cached.1.clone();
        }
    }
    let mut runs: Vec<(f32, f32, f32)> = Vec::new();
    for xi in -FLOOR_PROBE_X..=FLOOR_PROBE_X {
        let x = xi as f32;
        let mut hits: Vec<f32> = Vec::new();
        let mut y = 250.0f32;
        for _ in 0..6 {
            let start = GameVector::xy(x, y);
            let along = GameVector::xy(0.0, -(y + 150.0));
            let mut hit = GameVector::default();
            if !GroundModule::ray_check_hit_pos(boma, start.as_2f(), along.as_2f(), hit.as_2f_mut(), true) {
                break;
            }
            hits.push(hit.y);
            y = hit.y - 0.5;
        }
        // Of a pair of lines close together, the lower is where fighters stand.
        let kept: Vec<f32> = hits.iter().copied().filter(|&h| !hits.iter().any(|&o| o < h && h - o < FLOOR_PAIR)).collect();
        for hy in kept {
            match runs.iter_mut().find(|r| (r.0 - hy).abs() < 0.05 && (r.2 - (x - 1.0)).abs() < 0.01) {
                Some(r) => r.2 = x,
                None => runs.push((hy, x, x)),
            }
        }
    }
    let low = runs.iter().map(|r| r.0).fold(f32::MAX, f32::min);
    if !runs.iter().any(|r| r.0 > low + FLOOR_PAIR) {
        runs.clear();
    }
    #[cfg(feature = "partner_test")]
    rep::note(format!(
        "FL stage={} floors={}",
        stage,
        runs.iter().map(|r| format!("{:.2}:{}:{}", r.0, r.1, r.2)).collect::<Vec<_>>().join(";")
    ));
    if let Ok(mut cached) = STAGE_FLOORS.lock() {
        *cached = (stage, runs.clone());
    }
    runs
}

/// Sets the rep's floors and its hops falling on to the lowest of them, for a jump from `y` (its takeoff height) at `x`.
unsafe fn set_floors(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, x: f32, y: f32) {
    // The floor either side for a helpless air special (`plan::set_stage_x`, TAIGA-1-US-31): unbounded where it runs past the
    // probe's reach.
    let (lo, hi) = floor_span(boma, x, y);
    training_mod_partner::plan::set_stage_x(
        if lo - FLOOR_STEP < x - FLOOR_REACH { f32::NEG_INFINITY } else { lo },
        if hi + FLOOR_STEP > x + FLOOR_REACH { f32::INFINITY } else { hi },
    );
    r.floors = stage_floors(boma);
    r.hop_ext.clear();
    r.short_ext.clear();
    r.floors_drop.clear();
    if r.floors.is_empty() {
        return;
    }
    let base = base_kit();
    let low = r.floors.iter().map(|f| f.0).fold(f32::MAX, f32::min);
    let depth = (y - low).max(0.0) + 1.0;
    extend_fall(base.hop, base.air_gravity, base.fall_cap, depth, &mut r.hop_ext);
    extend_fall(base.short_hop, base.air_gravity, base.fall_cap, depth, &mut r.short_ext);
    r.floors_drop = r.floors.iter().copied().filter(|&(fy, x0, x1)| !((fy - y).abs() < 0.1 && x >= x0 - 1.0 && x <= x1 + 1.0)).collect();
}

/// Test builds: with `partner/drop_only` on the SD, a move is planned as a drop wherever one can be (the drop's own lane test).
fn drop_only() -> bool {
    #[cfg(feature = "partner_test")]
    {
        static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
        *ON.get_or_init(|| std::path::Path::new("sd:/ultimate/TrainingModpack/partner/drop_only").exists())
    }
    #[cfg(not(feature = "partner_test"))]
    false
}

/// Whether it can drop through the floor it's on: standing still on a platform.
/// Whole Drill: whether the partner can drop through what it stands on now (`can_drop`, a full hop allowed), reading the stage's
/// floors and the drop's fall the first time it can (At The Hit's planning reads them at the launch).
unsafe fn whole_drill_drop_ready(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, x: f32, y: f32, vx: f32) -> bool {
    if r.jumps == Jumps::Short || r.jumps == Jumps::Double || r.special.is_some() || r.ground_move.is_some() {
        return false;
    }
    let status = StatusModule::status_kind(boma);
    if !can_drop(boma, status, vx) {
        return false;
    }
    if !r.wd_floors {
        r.wd_floors = true;
        set_floors(r, boma, x, y);
        r.drop_hop = drop_fall(boma, x, y);
    }
    !r.drop_hop.is_empty()
}

/// The rep's move as a drop from standing at `x`, against the target's flight now.
fn drop_plan(r: &mut Rep, now: u32, x: f32, y: f32, facing: f32, earliest: u32, cost: &mut Cost) -> Option<Planned> {
    r.drop = true;
    let pd = {
        let kit = r.kit();
        plan_steps(&kit, Partner::Standing { x, y }, facing, &r.target_from(now), earliest, &[Step::Full], cost)
    };
    r.drop = false;
    pd
}

/// At The Hit's rule for a drop over a jump: the drop reaches, and the jump doesn't, or the drop hits sooner with a thin margin.
fn drop_better(drop: &Option<Planned>, jump: &Option<Planned>) -> bool {
    match (reaches(*drop), reaches(*jump)) {
        (Some(_), None) => true,
        (Some(d), Some(j)) => d.margin >= THIN_MARGIN && d.hit_on < j.hit_on,
        _ => false,
    }
}

/// Whole Drill before the DI shows: the drop from standing against every DI's flight (`check_going_now`'s fan), each reached with
/// the wanted margin. The first DI's plan and the least margin.
fn drop_going_now(r: &mut Rep, now: u32, x: f32, y: f32, lr: f32, hit: Hit) -> Option<(Plan, f32)> {
    let start = Instant::now();
    r.set_hit(hit);
    let mut cost = NO_COST;
    let mut first: Option<Plan> = None;
    let mut least = f32::MAX;
    r.drop = true;
    for k in 0..r.fan.len() {
        let planned = {
            let kit = r.kit();
            plan_steps(&kit, Partner::Standing { x, y }, lr, &r.fan_target(k, now), 1, &[Step::Full], &mut cost)
        };
        match reaches(planned) {
            Some(p) if p.margin >= WANTED_MARGIN => {
                least = least.min(p.margin);
                first = first.or(Some(p));
            }
            _ => {
                first = None;
                break;
            }
        }
    }
    r.drop = false;
    r.fan_plan_us = r.fan_plan_us.max(us_since(start));
    first.map(|p| (p, least))
}

unsafe fn can_drop(boma: &mut BattleObjectModuleAccessor, status: i32, vx: f32) -> bool {
    (status == *FIGHTER_STATUS_KIND_WAIT || status == *FIGHTER_STATUS_KIND_WALK || status == *FIGHTER_STATUS_KIND_WALK_BRAKE)
        && vx.abs() < STANDING_SPEED
        && StatusModule::situation_kind(boma) == *SITUATION_KIND_GROUND
        && GroundModule::is_passable_ground(boma)
}

/// The floor's height under `x`, found between `last_y` (her fall ahead's last place in the air, `fall_ahead`) and a fall cap's
/// step below, to 0.03: the height of the places a special from the air must stay above.
unsafe fn floor_height(boma: &mut BattleObjectModuleAccessor, x: f32, last_y: f32) -> f32 {
    let meets = |boma: &mut BattleObjectModuleAccessor, hi: f32, lo: f32| {
        matches!(flight::ground(boma, Point { x, y: hi }, Point { x, y: lo }), Some(Contact::Floor))
    };
    let (mut hi, mut lo) = (last_y, last_y - 1.5);
    if !meets(boma, hi, lo) {
        return last_y;
    }
    for _ in 0..6 {
        let mid = (hi + lo) / 2.0;
        if meets(boma, hi, mid) {
            lo = mid;
        } else {
            hi = mid;
        }
    }
    hi
}

/// From the partner's fighter hook, once a frame: plans, then plays the return. Returns how the rep ended, once it has.
pub unsafe fn on_partner_frame(boma: &mut BattleObjectModuleAccessor) -> Option<(&'static str, String)> {
    let now = frame_counter::ingame_frames();
    let Ok(mut guard) = REP.lock() else { return None };
    let r = &mut *guard;
    let began = r.began?;
    // TAIGA-1-US-42: each frame's start and the partner's time in it (`FT` lines).
    #[cfg(feature = "partner_core_probe")]
    let _frame_timer = super::core_probe::FrameTimer::partner(now);
    // Whole Drill never set it (only At The Hit's `watch` does): taking the partner with -1 let it go instead, so every ground
    // return's inputs went nowhere (MORTALITY's reps_human.log, 2026-11-22: planned, pressed, never in an attack status).
    if r.partner < 0 {
        r.partner = WorkModule::get_int(boma, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    }
    let x = PostureModule::pos_x(boma);
    let vx = x - r.last_x;
    r.last_x = x;
    let lr = PostureModule::lr(boma);
    let vy = KineticModule::get_sum_speed_y(boma, *KINETIC_ENERGY_RESERVE_ATTRIBUTE_MAIN);
    let vy_was = core::mem::replace(&mut r.last_vy, vy);
    // The partner's kit, by its fighter kind: Zelda's, or one worked out from the game's files (aerials only).
    match set_partner_kit(app::utility::get_kind(boma)) {
        None => return end(r, "no_kit", "No kit file for the partner's fighter"),
        Some(true) if r.taken.is_none() => r.set_hit(fallback_hit()),
        Some(_) => {}
    }
    sync_forced_special(r);
    if r.watch && r.taken.is_none() {
        match watch_step(r, boma, now, x, vx, lr, vy, vy_was) {
            Watched::Wait => return None,
            Watched::Over(result, message) => {
                r.result = result;
                return Some((result, message));
            }
            Watched::Take => {}
        }
    }
    if now.wrapping_sub(r.taken.unwrap_or(began)) > MAX_FRAMES {
        return end(r, "timeout", "Timed out");
    }
    // After its own throw (`p1_only`), the partner can't act until the throw is over: nothing is planned until then, so a quick
    // followup isn't planned from a partner still in its throw (Whole Drill's plans start from it standing). Later plans just have
    // less time, and say so ("too late") if there isn't enough.
    if r.p1_only && r.plan.is_none() && r.jump_frame.is_none() && r.ground_plan.is_none() && r.special_plan.is_none() {
        let status = StatusModule::status_kind(boma);
        if status == *FIGHTER_STATUS_KIND_THROW || is_holding(status) || is_catching(status) {
            return None;
        }
    }

    if let Some((hit_frame, _)) = r.hit {
        partner::publish(MappedInputs::empty(), None);
        // A chosen hit before its move's last: watched on through the move's later boxes (with the hitlag), for a hit after it.
        let last_box = r.attack.boxes.iter().map(|b| b.frame).max().unwrap_or(0);
        let later = !r.choice.is_empty()
            && r.after_hits == 0
            && r.attack_seen.is_some()
            && StatusModule::status_kind(boma) == *FIGHTER_STATUS_KIND_ATTACK_AIR
            && MotionModule::frame(boma) + 1.0 < (last_box + ATTACK_DONE_AFTER) as f32
            && hit_attack_frame(r, hit_frame).map_or(false, |k| k < last_box);
        if later && r.attack.then_clear {
            // `held` checks later windows along the planned drift. Releasing the stick on
            // Hit 1 instead changes that path and can bring hit 2 back into the target.
            let stick = r.plan.map_or(0, |p| p.stick) * STICK;
            let airborne = r.plan.map_or(0, |p| p.attack_on) + MotionModule::frame(boma).floor() as u32;
            let down = fast_fall_flick(r, airborne + 2);
            publish(pad_xy(NEUTRAL, under_attack_stick(&r.chosen, stick, 0, 0, r.press_lr), down), air_kind(&r.chosen), r, now);
        }
        if !later && (r.sent_x.is_some() || now.wrapping_sub(hit_frame) > SENT_WAIT_FRAMES) {
            return Some(outcome(r));
        }
        return None;
    }

    if r.special.is_some() {
        return special_frame(r, boma, now, x, lr);
    }

    if r.ground_plan.is_some() {
        return ground_frame(r, boma, now);
    }
    // A ground row in Whole Drill: planned as At The Hit plans it (`watch_ground`: from standing, once the launch is final), the
    // partner held standing until then. Before, Whole Drill ended every ground rep "At The Hit only for now" (the user on MORTALITY,
    // 2026-11-22).
    if let Some(mv) = r.ground_move.filter(|_| !r.watch) {
        let status = StatusModule::status_kind(boma);
        match watch_ground(r, boma, now, x, vx, lr, status, mv) {
            Watched::Wait => {
                if !r.hold_over {
                    partner::set_owner(Some(r.partner));
                    partner::publish(pad(NEUTRAL, 0), None);
                }
                return None;
            }
            Watched::Over(result, message) => return end(r, result, &message),
            Watched::Take => return ground_frame(r, boma, now),
        }
    }

    let Some(jumped) = r.jump_frame else {
        early_replan(r, boma, now, x, vx, lr);
        if r.plan.is_none() {
            let gate = r.gate().unwrap_or(now);
            let away = (r.p1_x - x) * lr <= 0.0;
            // The row's first move. One that has to turn around first is planned at the gate: the turn is its first input.
            let (hit, turns) = choices(r.moves, away)[0].unwrap_or((fallback_hit(), false));
            let turn = if turns { frames_to_turn(Start::Ground, StatusModule::status_kind(boma)) } else { 0 };
            if r.launch_final.is_none() && !r.fan.is_empty() && !turns && !r.fan_decided {
                let y = PostureModule::pos_y(boma);
                let drop = now + 1 >= gate && whole_drill_drop_ready(r, boma, x, y, vx);
                plan_before_di(r, now, x, y, lr, gate, hit, drop);
            }
            if r.plan.is_none() && r.launch_final.is_some() && (!turns || (turn > 0 && now + 1 >= gate)) {
                // The launch is final: plan the whole return from here.
                let earliest = if turns { turn + 1 } else { gate.saturating_sub(now).max(1) };
                let facing = if turns { -lr } else { lr };
                let y = PostureModule::pos_y(boma);
                // Standing, it may run first, as far as its lane is clear (At The Hit's start does the same): Whole Drill planned as
                // `Standing` never ran, and under DI the far starts were left a thin jump instead (SSBU Reversing Agent
                // docs/PARTNER_DI.md).
                let from = if turns {
                    Partner::Moving { x, y, vx: 0.0, turning: true, run_room: 0.0 }
                } else {
                    Partner::Moving { x, y, vx: 0.0, turning: false, run_room: run_room(r.partner, x, facing, StatusModule::status_kind(boma)) }
                };
                r.set_hit(hit);
                let start = Instant::now();
                let tick = system_tick();
                let mut cost = NO_COST;
                let planned = {
                    let kit = r.kit();
                    plan_costed(&kit, from, facing, &r.target_from(now), earliest, &mut cost)
                };
                // The same move as a drop through the platform it stands on (2026-11-25, the user: drops worked At The Hit but
                // not in Whole Drill, whose planning had none): At The Hit's rule at the launch, taken where the jump doesn't
                // reach, or where the drop hits sooner with at least a thin margin.
                let (planned, turn) = if whole_drill_drop_ready(r, boma, x, y, vx) {
                    let drop_from = if turns { DROP_TURN + 1 } else { earliest };
                    let pd = drop_plan(r, now, x, y, facing, drop_from, &mut cost);
                    if drop_better(&pd, &planned) {
                        r.drop = true;
                        (pd, if turns { DROP_TURN } else { 0 })
                    } else {
                        (planned, turn)
                    }
                } else {
                    (planned, turn)
                };
                let took = us_since(start);
                if took > r.plan_us {
                    r.plan_us = took;
                    r.plan_tick = tick;
                    r.plan_cost = cost;
                    r.plan_outside_us = took.saturating_sub(cost.setup_us + cost.us.iter().sum::<u32>());
                }
                if let Some(p) = planned {
                    r.first = Some((p.plan, p.miss));
                    r.plan = Some(p.plan);
                    r.plan_miss = p.miss;
                    r.plan_frame = now;
                    r.run_way = facing;
                    r.taken_lr = facing;
                    r.turn_frames = turn;
                    r.turn_stick = if turn > 0 { facing.signum() as i8 * TURN_STICK } else { 0 };
                }
                // Auto (Whole Drill): the best of her specials takes over where no aerial reaches (`plan_best`), or where it
                // ranks above the aerial that does (`plan_best_over`: more surely, or as surely and sooner). No turn for one: Din's
                // Fire and the Phantom only if she faces you.
                if r.moves == PartnerMove::AUTO && !r.watch && !turns && r.plan.is_some() && partner_is_zelda() {
                    let facing_you = (r.p1_x - x) * lr > 0.0;
                    r.floor = floor_span(boma, x, y);
                    let air = r.plan.filter(|_| r.plan_miss.is_none());
                    let start = Instant::now();
                    let special = {
                        let target = r.target_from(now);
                        match air {
                            Some(a) => plan_best_over(x, y, lr, &target, earliest, r.floor, facing_you, &a),
                            None => plan_best(x, y, lr, &target, earliest, r.floor, facing_you),
                        }
                    };
                    r.special_us = us_since(start);
                    if let Some(sp) = special.filter(|sp| sp.miss.is_none()) {
                        r.over_air = air.is_some();
                        r.special = Some(sp.plan.special);
                        r.special_plan = Some(sp.plan);
                        r.plan = None;
                        r.plan_miss = None;
                        r.plan_frame = now;
                        r.taken_lr = lr;
                        r.turn_frames = 0;
                        r.start_x = x;
                        // Its first input goes out now, as it would have with the special chosen: a press planned for the next
                        // frame is published on this one (on the Switch, returning here instead lost every press, 49 of 49).
                        return special_frame(r, boma, now, x, lr);
                    }
                }
            }
            let stimulus = r.stimulus_frame();
            let waited = |since: Option<u32>, frames: u32| since.map_or(false, |s| now.wrapping_sub(s) > frames);
            let gate_open = r.gate().map_or(false, |g| now + 1 >= g);
            let straight_up = Some(Plan {
                jump_on: 1, run: 0, short: false, double_on: 0, fast_fall_on: 0, stick: 0, attack_on: base_kit().first_attack, hit_on: 0, hit_frame: 0, margin: 0.0,
                robust: false, deep: false, sling: 0, flip: 0,
            });
            // In an exchange that goes on (`continued`), a swing of yours that whiffs isn't the end: the opponent is still in play
            // and the next swing may be the pass (the feeder ends the exchange once it's free).
            if r.plan.is_none() && gate_open && (!r.planning || (r.contact.is_none() && !r.continued && waited(stimulus, NO_PASS_FRAMES))) {
                // The pass missed (or planning is off). The partner goes anyway, straight up, as soon as it may.
                r.blind = true;
                r.plan = straight_up;
                r.plan_frame = now;
            } else if r.plan.is_none() && gate_open && waited(r.contact, NO_LAUNCH_FRAMES) {
                // It connected but didn't launch: too late from the start.
                r.plan = straight_up;
                r.plan_miss = Some(Miss::TooLate(0));
                r.first = Some((straight_up.unwrap(), r.plan_miss));
                r.plan_frame = now;
            } else if r.plan.is_none() && stimulus.is_none() && now.wrapping_sub(began) > NO_STIMULUS_FRAMES {
                return end(r, "no_pass", "No pass landed");
            }
        }
        // Its AI's last stick can still turn it, the frame after it was taken: a forward air would then go the wrong way.
        // A turn shows the frame after its stick is published: a one-frame turn (a drop's, `DROP_TURN`) is still unturned on
        // plan_frame + 1 (PC lane edE, 2026-11-24: 5 of 24 reps ended here before the turn showed).
        let turn_shows = if r.turn_frames > 0 { r.turn_frames + 1 } else { 0 };
        if r.watch && lr != r.taken_lr && now >= r.plan_frame + turn_shows {
            return end(r, "turned", "No return: turned around");
        }
        if let Some(p) = r.plan {
            if r.drop && now + 1 >= r.plan_frame + p.jump_on {
                r.jump_frame = Some(now + 1);
                r.base_y = PostureModule::pos_y(boma);
                r.start_x = x;
                r.short = false;
                r.run_hold = false;
                r.last_stick = 0;
                publish(pad_xy(NEUTRAL, 0, -STICK), None, r, now);
                return None;
            }
            if now + 1 >= r.plan_frame + p.jump_on {
                r.jump_frame = Some(now + 1);
                r.base_y = PostureModule::pos_y(boma);
                r.start_x = x;
                // A short hop: the jump button for this one frame only, and its own heights from here on.
                r.short = p.short;
                if p.short {
                    r.hop_table.clear();
                    let short = if r.short_ext.is_empty() { base_kit().short_hop.to_vec() } else { r.short_ext.clone() };
                    r.hop_table.extend_from_slice(&short);
                }
                r.run_hold = p.sling == 0 && p.run > 0 && p.stick as f32 == r.run_way;
                // A slingshot jumping the frame after the flick still has the stick back then (its second frame).
                let stick = if p.sling == 1 { -(r.run_way as i8) * STICK } else if r.run_hold { p.stick * STICK } else { 0 };
                r.last_stick = stick.signum();
                publish(pad(JUMP, stick), None, r, now);
                return None;
            }
            // A slingshot: full stick along the run for `run` frames, then back for 2 (the flick), then let go until the jump.
            if p.sling > 0 {
                let flick = r.plan_frame + p.jump_on - p.sling;
                let on = now + 1;
                if on + p.run >= flick {
                    let way = if on >= flick + 2 { 0 } else if on >= flick { -(r.run_way as i8) } else { r.run_way as i8 };
                    publish(pad(NEUTRAL, way * STICK), None, r, now);
                    return None;
                }
            } else if p.run > 0 && now + 1 >= r.plan_frame + p.jump_on - p.run {
                // A run: full stick right up to the jump. Facing away, this dashes the other way and turns it around as it goes.
                publish(pad(NEUTRAL, r.run_way as i8 * STICK), None, r, now);
                return None;
            }
        }
        let stick = if now < r.plan_frame + r.turn_frames { r.turn_stick } else { 0 };
        publish(pad(NEUTRAL, stick), None, r, now);
        return None;
    };

    // The airborne frame shown now: 1 is the first, 0 and below are the jump squat. A jump applied on frame A shows in its
    // squat from A + 1 (see `training_mod_partner::plan`).
    let airborne = now as i64 - (jumped as i64 + r.squat() as i64);
    let in_air = StatusModule::situation_kind(boma) == *SITUATION_KIND_AIR;
    if is_in_hitstun(boma) || (airborne >= 1 && !in_air && r.attack_frame.is_none()) {
        return end(r, "interrupted", "Interrupted");
    }
    let held = if !r.from_air && !r.short && !r.drop && now + 1 < jumped + jump_hold_frames() { JUMP } else { NEUTRAL };

    if let Some(attacked) = r.attack_frame {
        if r.attack_seen.is_none() && in_air_move(&r.chosen, StatusModule::status_kind(boma)) {
            r.attack_seen = Some(now);
        }
        // An air special's statuses (each fighter's own after the first) restart its motion: its frames are counted from the press,
        // less its hitlag, as a string's.
        let special = r.chosen.aerial.is_special();
        let stick = r.plan.map_or(0, |p| p.stick) * STICK;
        let kind = air_kind(&r.chosen);
        // Motion time also accounts for the attacker's hitlag slowdown, which need not
        // set StopModule::is_stop (h3full: motion 6.0..6.2 over eight real frames).
        let attack_age = if special {
            r.attack_seen.map_or(0, |s| now.saturating_sub(s + r.attack_stopped))
        } else {
            MotionModule::frame(boma).floor().max(0.0) as u32
        };
        let planned_airborne = if r.attack_seen.is_some() {
            r.plan.map_or(airborne.max(0) as u32, |p| p.attack_on + attack_age)
        } else { airborne.max(0) as u32 };
        let down = fast_fall_flick(r, planned_airborne + 2);
        // An aerial string's next part (follow-through): attack again in the part's window.
        let buttons = if air_string_press(boma, r) { Buttons::from_bits_truncate(ATTACK.bits() | held.bits()) } else { held };
        let flip = r.plan.map_or(0, |p| p.flip);
        publish(pad_xy(buttons, under_attack_stick(&r.chosen, stick, flip, now + 1 - attacked, r.press_lr), down), kind, r, now);
        r.last_stick = stick.signum();
        let last_box = r.attack.boxes.iter().map(|b| b.frame).max().unwrap_or(0);
        // An air special's hitlag doesn't always set is_stop either: its motion creeps, as a ground attack's (`ground_frame`). Mario's
        // air up special held 2.0-2.2 over 9 frames on its 5% hit and 6.0-6.2 on its 0.6% hits, so the watcher counted it past its
        // last box (17) on frame 21 and ended the rep before the 3% launch (box lane us31h: 14 planned, 0 hit, all `multi_only`;
        // TAIGA-1-US-44). A frame its motion moved on less than half a frame counts as hitlag. A drop (a new status restarting its
        // motion) doesn't.
        let mf = MotionModule::frame(boma);
        let crept = special && r.attack_seen.is_some() && r.ground_last_mf >= 0.0 && mf >= r.ground_last_mf && mf - r.ground_last_mf < 0.5;
        if StopModule::is_stop(boma) || crept {
            r.attack_stopped += 1;
        }
        if special && r.attack_seen.is_some() {
            r.ground_last_mf = mf;
        }
        // Counted in the aerial's own frames: each hit's hitlag holds it (Pit's neutral air's holds put its last hit some 30
        // frames later).
        // A string's parts each start their motion over: its frames are counted from the attack's press, less its hitlag.
        // A special from the frame before it came out: the press's frame, unless it came out late (Greninja's air side special came
        // out 6 frames after its press, and the rep ended before its boxes; box lane us31h, TAIGA-1-US-44).
        let shown = if special {
            let from = r.attack_seen.map_or(attacked, |s| s.saturating_sub(1).max(attacked));
            (now + 1).saturating_sub(from + r.attack_stopped) as f32
        } else if r.chosen.string {
            (now + 1).saturating_sub(attacked + r.attack_stopped) as f32
        } else if r.attack_seen.is_some() {
            MotionModule::frame(boma) + 1.0
        } else {
            0.0
        };
        let in_string = r.chosen.string
            && partner_kit().air_string(r.chosen.aerial).map_or(false, |s| s.parts.iter().any(|(m, _)| hash40(m) == MotionModule::motion_kind(boma)));
        let left_attack = r.attack_seen.is_some() && !special && StatusModule::status_kind(boma) != *FIGHTER_STATUS_KIND_ATTACK_AIR && !in_string;
        if shown >= (last_box + ATTACK_DONE_AFTER) as f32 || left_attack || (!in_air && now > attacked + 1) {
            partner::publish(MappedInputs::empty(), None);
            return Some(outcome(r));
        }
        return None;
    }

    // The push she got coming into this frame: how far she moved against her speed (the push between fighters, `plan::Jostle`;
    // the drill log's vx is this speed, and moving by it is exact out of a push).
    let speed = KineticModule::get_sum_speed_x(boma, *KINETIC_ENERGY_RESERVE_ATTRIBUTE_MAIN);
    let pushed = r.push_x.map_or(0.0, |was| x - was - speed);
    r.push_now = if pushed.abs() > PUSH_SEEN { (pushed.abs(), pushed.signum()) } else { (0.0, 0.0) };
    r.push_x = Some(x);

    // Between the double jump's press and its first frame the plan stays as it is: planned again from here, the next frame would
    // be the double jump's, which sets the speed across, and a plan from the air doesn't know of one already pressed.
    let double_pending = r.double_on > 0 && airborne + 1 == r.double_on as i64;
    // Jumped before the DI showed: the plan holds until it does.
    if airborne >= 1 && !r.blind && !double_pending && r.launch_final.is_some() && !r.forced_plan {
        // Plan again from where the partner really is, against the same predicted flight. On the frame its double jump shows, it
        // moved with its old speed across, and the double jump has just set the new one: that's what the next frame moves with.
        let start = Instant::now();
        let tick = system_tick();
        let vx = if r.double_on > 0 && airborne as u32 == r.double_on { base_kit().double_speed * r.double_stick as f32 } else { vx };
        let partner = Partner::Airborne {
            x,
            vx,
            airborne: airborne as u32,
            base_y: r.base_y,
            stick_now: r.last_stick,
            attacking_since: None,
            double_from: r.double_from(boma),
            // A double jump planned and not pressed yet: planning again only looks near it (the cost of looking at every one).
            double_near: if r.double_on == 0 { r.plan.map_or(0, |p| p.double_on) } else { 0 },
        };
        // The flight as predicted at the launch, moved across to where the target is now: a push between the two (or anything
        // else since) moved it off that path, and planning again kept aiming at the old one (box, 2026-11-21, Tipman from P1's up
        // tilt at 110%, rep 1019: Cloud pushed 4.1 across, 33 plans again in the air at the predicted spot, out of reach).
        if let Some(lf) = r.launch_final {
            if let Some(i) = r.target_x_at.checked_sub(lf + 1) {
                if let Some(&(px, _)) = r.path.get(i as usize) {
                    let dx = r.target_x - px;
                    if dx.abs() > PATH_SHIFT_MIN && r.target_landed_at.is_none() {
                        for p in r.path.iter_mut() {
                            p.0 += dx;
                        }
                        r.path_shifted += dx;
                    }
                }
            }
        }
        let mut cost = NO_COST;
        let replanned = {
            let kit = r.kit();
            plan_costed(&kit, partner, lr, &r.target_from(now), 1, &mut cost)
        };
        // Only a plan that still lands replaces the one under way. A miss's closest try (often a double jump away) took over before,
        // and threw away a plan still on course: box, 2026-11-21, the Tipman A/B, every return in the air that missed (reps 1010,
        // 1012, 1013, 1029 of hc8) had last planned a miss, Captain Falcon double jumping out of reach in two of them; every hit, none.
        if let Some(p) = replanned.filter(|p| p.miss.is_none() || r.plan.is_none()) {
            r.plan = Some(p.plan);
            r.plan_miss = p.miss;
            r.plan_frame = now;
            r.replans += 1;
        } else if replanned.is_some() {
            r.replans_missed += 1;
        }
        let took = us_since(start);
        if took > r.replan_us {
            r.replan_us = took;
            r.replan_tick = tick;
            r.replan_cost = cost;
        }
    }
    let Some(p) = r.plan else {
        return end(r, "interrupted", "Interrupted");
    };
    // What's published now is applied next frame and shows the frame after: on airborne frame `airborne + 2`. Jump stays
    // held through the squat, attack or not, or the jump would be a short hop.
    let shows_on = (airborne + 2).max(0) as u32;
    let stick = if r.run_hold || shows_on >= STICK_FROM { p.stick * STICK } else { 0 };
    r.last_stick = stick.signum();
    // The double jump: the jump button for one frame, timed to show when planned. From then on the plan follows its heights.
    if p.double_on > 0 && r.double_on == 0 && shows_on == p.double_on && p.attack_on > p.double_on {
        let base = r.kit().hop.to_vec();
        // The back double jump with the stick against the facing, as the planner has it.
        let back = (stick.signum() as f32) * lr < 0.0;
        with_double(&base_kit(), &base, p.double_on, back, &mut r.hop_table);
        r.double_on = p.double_on;
        r.double_stick = stick.signum();
        r.double_back = back;
        publish(pad(JUMP, stick), None, r, now);
        return None;
    }
    let down = fast_fall_flick(r, shows_on);
    // A drop: the stick stays down for DROP_HOLD frames from the press.
    let down = if r.drop && now + 1 < jumped + DROP_HOLD { -STICK } else { down };
    let stick = if r.drop && now + 1 < jumped + DROP_HOLD { 0 } else { stick };
    if shows_on >= p.attack_on {
        r.attack_frame = Some(now + 1);
        if r.chosen.aerial.is_special() {
            r.press_lr = lr;
            publish(air_special_press(&r.chosen, held, lr, p.flip), None, r, now);
            return None;
        }
        let buttons = Buttons::from_bits_truncate(ATTACK.bits() | held.bits());
        let kind = air_kind(&r.chosen);
        publish(pad_xy(buttons, stick, down), kind, r, now);
    } else {
        publish(pad_xy(held, stick, down), None, r, now);
    }
    None
}

/// The fast fall: the stick down for one frame (a flick), the drift's stick kept across, showing (on airborne frame `shows_on`) the
/// frame before the dive moves it (`plan::FF_AFTER_TOP`). From then on the plan follows its heights. The same once the aerial is
/// out: the planner puts nearly every fast fall after the attack (its first frame is two after the top), and until 2026-11-17 the
/// attack's branch never flicked, so none was played (Bayonetta's 16 `out_of_reach` against Cloud, Wii Fit's 3, Game & Watch's 2:
/// SSBU Reversing Agent docs/PARTNER_DI.md).
fn fast_fall_flick(r: &mut Rep, shows_on: u32) -> i8 {
    match r.plan {
        Some(p) if p.fast_fall_on > 0 && r.fast_fall_on == 0 && shows_on + 1 == p.fast_fall_on => {
            let base = r.kit().hop.to_vec();
            with_fast_fall(&base_kit(), &base, p.fast_fall_on, &mut r.hop_table);
            r.fast_fall_on = p.fast_fall_on;
            -STICK
        }
        _ => 0,
    }
}

/// Before the target's DI shows, from the gate on: whether going on the next frame (the jump, or a run's first frame) reaches every
/// DI's flight with the margin plans are wanted with, the same way (full or short hop, a run or not), which is all going commits to
/// before the DI shows. If so, the no-DI plan, and it's decided (`early`). It stops at the first DI that fails. One quick plan a DI
/// (`plan_on`: one jump frame), each frame until the DI shows.
fn check_going_now(r: &mut Rep, now: u32, from: Partner, lr: f32, hit: Hit) -> Option<Plan> {
    let start = Instant::now();
    r.set_hit(hit);
    r.fan_checks += 1;
    r.fan_last = [b'-'; 9];
    // TAIGA-1-US-42: this frame's plans made on the helpers during the last frame, where they hold (`pc_take`).
    let ahead = r.pc.take().filter(|p| p.now == now).and_then(|p| pc_take(r, &p, now, from, lr, hit));
    let shadow = *HS_MODE == HS_SHADOW;
    let (mut used, mut diffs) = (0u32, 0u32);
    let mut cost = NO_COST;
    let mut first: Option<Plan> = None;
    let mut all = true;
    for k in 0..r.fan.len() {
        let made = ahead.as_ref().and_then(|a| a.get(k).copied().flatten());
        let planned = match made {
            Some((p, c)) if !shadow => {
                cost.add(&c);
                used += 1;
                p
            }
            _ => {
                let kit = r.kit();
                let p = plan_on(&kit, from, lr, &r.fan_target(k, now), 1, &mut cost);
                if let Some((ap, _)) = made {
                    used += 1;
                    if format!("{ap:?}") != format!("{p:?}") {
                        diffs += 1;
                    }
                }
                p
            }
        };
        let got = reaches(planned);
        let same = match (first, got) {
            (Some(a), Some(b)) => a.short == b.short && (a.run > 0) == (b.run > 0),
            _ => true,
        };
        r.fan_last[k] = match got {
            Some(p) if p.margin >= WANTED_MARGIN && same => b'y',
            Some(_) => b't',
            None => b'n',
        };
        if r.fan_last[k] != b'y' {
            all = false;
            break;
        }
        first = first.or(got);
    }
    r.fan_plan_us = r.fan_plan_us.max(us_since(start));
    if ahead.is_some() {
        hs_log(now, format!("PC used={used} diffs={diffs} all={} us={}", all as u8, us_since(start)));
    }
    if !all {
        return None;
    }
    r.fan_decided = true;
    r.early = Some(now + 1);
    first
}

/// TAIGA-1-US-42, the hitlag check a frame ahead: `check_going_now` runs each frame from the gate until the DI shows (up to 16
/// frames in the Fsmash reps, 16-23 ms each on Switch 1). Its inputs hardly change from one frame to the next: the partner is held,
/// the fan is fixed. So once a frame's check doesn't decide, the next frame's plans (one a DI, `plan_on`) go to the helpers on a
/// copy of the rep (`pc_send`), and the next frame takes them (`pc_take`) if the hit, where the partner is and its facing are the
/// same, the rest of what the plans read is the same text (`going_key`), and your position and the run room fall on the same side
/// of everything the plans compared (`Track`).
struct PcAhead {
    now: u32,
    hit: Hit,
    from: Partner,
    lr: f32,
    key: String,
    room: f32,
    track: std::sync::Arc<Track>,
    job: super::plan_pool::Job,
    slots: std::sync::Arc<Vec<Mutex<Option<Made1>>>>,
}

/// Everything of the rep the check's plans read besides your position (`Target::you_x`, held by the `Track`), as text: the kit's
/// fields (`kit_as`, `kit_plain`, `jostle_kit`) and the move `set_hit` sets, and the fan (`fan_target`). The fan is written only
/// at a hit (cleared, `contact`) and once after it (built, `fan_hit`, with the target's percent, weight and gravity), so those
/// frames stand for it.
fn going_key(r: &Rep) -> String {
    format!(
        "{:?}",
        (
            (r.jumps, r.attack, r.ff_menu, r.fast_fall_use, r.push_now, r.chosen, &r.choice),
            (r.short, r.double_on, r.double_back, r.from_air, r.air_jostle, r.air_jostle_frame, r.fast_fall_on, r.drop),
            (&r.hop_table, &r.air_hop, &r.floors, &r.floors_drop, &r.hop_ext, &r.short_ext, &r.drop_hop),
            (r.contact, r.fan_hit, r.fan.len(), r.target_percent, r.target_weight, r.target_gravity),
        )
    )
}

/// Whether the hitlag check is made a frame ahead: off unless `partner/pipelined.txt` says on (test builds). On Switch 1 it gave
/// the same answers (68 of 68 frames, 0 differences) but no time: in 63 of 68 frames the helpers hadn't finished by the next frame
/// (the hitlag leaves 1.1-1.6 cores idle, two-calc's job takes some, and a check is about 13 ms of work a frame), so the game's
/// thread did the rest, and copying the rep and writing the key each frame made hitlag frames longer (median 24 -> 30 ms).
static PC_ON: Lazy<bool> = Lazy::new(|| {
    #[cfg(feature = "partner_test")]
    {
        std::fs::read_to_string("sd:/ultimate/TrainingModpack/partner/pipelined.txt").map_or(false, |t| t.trim() == "on")
    }
    #[cfg(not(feature = "partner_test"))]
    {
        false
    }
});

/// After a check that didn't decide (`watch_before_di`): frame `now`'s check's plans to the helpers, on a copy of the rep.
fn pc_send(r: &mut Rep, now: u32, from: Partner, lr: f32, hit: Hit) {
    if *HS_MODE == HS_OFF || !*PC_ON {
        return;
    }
    let Partner::Moving { run_room, .. } = from else { return };
    let mut snap = r.clone();
    snap.pc = None;
    snap.track = None;
    let key = going_key(&snap);
    let track = std::sync::Arc::new(Track::default());
    snap.track = Some(track.clone());
    let snap = std::sync::Arc::new(snap);
    let n = snap.fan.len();
    let slots: std::sync::Arc<Vec<Mutex<Option<Made1>>>> = std::sync::Arc::new((0..n).map(|_| Mutex::new(None)).collect());
    let stop = std::sync::Arc::new(core::sync::atomic::AtomicUsize::new(usize::MAX));
    let (snap2, slots2) = (snap.clone(), slots.clone());
    let task = Box::new(move |k: usize| {
        // The check stops at the first DI that fails: later ones are skipped once one surely does (`pc_take` plans any it needs).
        if stop.load(core::sync::atomic::Ordering::SeqCst) < k {
            return;
        }
        let mut c = NO_COST;
        let planned = {
            let kit = snap2.kit();
            plan_on(&kit, from, lr, &snap2.fan_target(k, now), 1, &mut c)
        };
        if reaches(planned).map_or(true, |p| p.margin < WANTED_MARGIN) {
            stop.fetch_min(k, core::sync::atomic::Ordering::SeqCst);
        }
        if let Ok(mut slot) = slots2[k].lock() {
            *slot = Some((planned, c));
        }
    });
    let Some(job) = super::plan_pool::spawn(n, task) else {
        hs_log(now, "PC busy".to_string());
        return;
    };
    r.pc = Some(std::sync::Arc::new(PcAhead { now, hit, from, lr, key, room: run_room, track, job, slots }));
}

/// On the frame it was made for: the check's plans made ahead, by DI (None: skipped there), if they hold for this frame (live), or
/// whenever the rest matched (shadow, which plans each DI again and counts differences).
fn pc_take(r: &mut Rep, p: &PcAhead, now: u32, from: Partner, lr: f32, hit: Hit) -> Option<Vec<Option<Made1>>> {
    let t0 = Instant::now();
    let same_from = match (p.from, from) {
        (Partner::Moving { x, y, vx, turning, .. }, Partner::Moving { x: x2, y: y2, vx: vx2, turning: t2, .. }) => {
            x.to_bits() == x2.to_bits() && y.to_bits() == y2.to_bits() && vx.to_bits() == vx2.to_bits() && turning == t2
        }
        _ => false,
    };
    let room_now = match from {
        Partner::Moving { run_room, .. } => run_room,
        _ => f32::NAN,
    };
    let same = same_from && p.lr.to_bits() == lr.to_bits() && format!("{:?}", p.hit) == format!("{hit:?}") && going_key(r) == p.key;
    if !same {
        hs_log(now, format!("PC f={now} same=0 from={} key={}", same_from as u8, (going_key(r) == p.key) as u8));
        return None;
    }
    let waited = Instant::now();
    let was_done = p.job.done();
    p.job.finish();
    let wait_us = us_since(waited);
    let holds = p.track.holds(r.p1_x, &[(p.room, room_now)]);
    hs_log(now, format!("PC f={now} same=1 holds={} done_before={} wait_us={wait_us} check_us={} room={}->{} track={:?}", holds as u8,
                        was_done as u8, us_since(t0), p.room, room_now, p.track.size()));
    if !holds && *HS_MODE != HS_SHADOW {
        return None;
    }
    Some(p.slots.iter().map(|m| m.lock().ok().and_then(|m| *m)).collect())
}

/// Whole Drill, before the target's DI shows: goes now if `check_going_now` says so. The plan is made again once the DI shows, in the
/// air. `drop`: it stands where it can drop through (`whole_drill_drop_ready`); the drop is checked against every DI's flight too,
/// and taken as `early_return` takes it: where the jump doesn't reach them all, or where it hits sooner with a thin margin.
fn plan_before_di(r: &mut Rep, now: u32, x: f32, y: f32, lr: f32, gate: u32, hit: Hit, drop: bool) {
    if now + 1 < gate {
        return;
    }
    let jumped = check_going_now(r, now, Partner::Standing { x, y }, lr, hit);
    let dropped = if drop { drop_going_now(r, now, x, y, lr, hit) } else { None };
    let (plan, is_drop) = match (jumped, dropped) {
        (j, Some((d, least))) if j.map_or(true, |j| least >= THIN_MARGIN && d.hit_on < j.hit_on) => (d, true),
        (Some(j), _) => (j, false),
        _ => return,
    };
    if is_drop {
        r.fan_decided = true;
        r.early = Some(now + 1);
    }
    if cfg!(feature = "partner_shadow_early") {
        return;
    }
    r.drop = is_drop;
    r.first = Some((plan, None));
    r.plan = Some(plan);
    r.plan_miss = None;
    r.plan_frame = now;
    r.run_way = lr;
    r.taken_lr = lr;
    r.turn_frames = 0;
    r.turn_stick = 0;
}

/// At The Hit, before the target's DI shows: from a ground start, with the row's first move that needs no turn, its AI held, takes it
/// now if `check_going_now` says so. None: hold and wait, as before.
unsafe fn watch_before_di(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, vx: f32, lr: f32, status: i32,
                          usable: [Option<(Hit, bool)>; CHOICES]) -> Option<Watched> {
    // Any partner, as Whole Drill's `plan_before_di` already was: it goes early only where every DI's flight is reached with the
    // wanted margin the same way, from its own kit (SSBU Reversing Agent docs/PARTNER_KNOCKBACK.md, docs/PARTNER_DI.md).
    if r.hold_over || r.fan_decided {
        return None;
    }
    let gate = r.gate()?;
    if now + 1 < gate || can_start(boma, status, 0.0, 0.0) != Some(Start::Ground) {
        return None;
    }
    let Some(&(hit, _)) = usable.iter().flatten().find(|(_, turns)| !turns) else {
        r.fan_decided = true;
        return None;
    };
    let y = PostureModule::pos_y(boma);
    let from = Partner::Moving { x, y, vx, turning: false, run_room: run_room(r.partner, x, lr, status) };
    let plan = check_going_now(r, now, from, lr, hit);
    // TAIGA-1-US-42: not decided, so the next frame checks again: its plans to the helpers now.
    if plan.is_none() && !r.fan_decided {
        pc_send(r, now + 1, from, lr, hit);
    }
    let plan = plan?;
    if cfg!(feature = "partner_shadow_early") {
        return None;
    }
    r.first = Some((plan, None));
    r.plan_miss = None;
    r.plan = Some(plan);
    r.plan_frame = now;
    r.status_decided = status;
    r.start_vx = vx;
    r.run_way = lr;
    r.taken_lr = lr;
    r.turn_frames = 0;
    r.turn_stick = 0;
    r.tries += 1;
    r.taken = Some(now);
    partner::set_owner(Some(r.partner));
    Some(Watched::Take)
}

/// A pass-by-pass figure for the drill log: full hop/short hop/running start/double jump.
fn quad(a: [u32; 4]) -> String {
    format!("{}/{}/{}/{}", a[0], a[1], a[2], a[3])
}

/// What this rep chose and did, for the drill log's header.
/// A miss for the log: `too_late:<frames>`, `out_of_reach:<units>`, `wrong_hitbox`, `wrong_way`, or `none` for a hit.
fn miss_word(miss: Option<Miss>) -> String {
    match miss {
        None => "none".to_string(),
        Some(Miss::TooLate(f)) => format!("too_late:{}", f),
        Some(Miss::OutOfReach(u)) => format!("out_of_reach:{:.2}", u),
        Some(Miss::WrongHitbox) => "wrong_hitbox".to_string(),
        Some(Miss::WrongWay) => "wrong_way".to_string(),
    }
}

pub fn detail() -> String {
    let Ok(r) = REP.lock() else { return String::new() };
    let (plan, miss) = match r.first {
        Some((p, m)) => (Some(p), m),
        None => (None, None),
    };
    let miss = match miss {
        None => "none".to_string(),
        Some(Miss::TooLate(f)) => format!("too_late:{}", f),
        Some(Miss::OutOfReach(u)) => format!("out_of_reach:{:.2}", u),
        Some(Miss::WrongHitbox) => "wrong_hitbox".to_string(),
        Some(Miss::WrongWay) => "wrong_way".to_string(),
    };
    let last_miss = match r.plan_miss {
        None => "none",
        Some(Miss::TooLate(_)) => "too_late",
        Some(Miss::OutOfReach(_)) => "out_of_reach",
        Some(Miss::WrongHitbox) => "wrong_hitbox",
        Some(Miss::WrongWay) => "wrong_way",
    };
    format!(
        "mode=return planning={} start_x={:.3} stim={} react={} began={} move_start={} first_hitbox={} contact={} gate={} launch_final={} lands={} \
         first_input={} jump={} attack={} attack_seen={} jump_on={} run={} sling={} run_hold={} short={} double_on={} fast_fall_on={} jumps={} short_done={} double_done={} ff_done={} \
         stick={} attack_on={} hit_on={} hit_frame={} margin={:.3} robust={} deep={} miss={} \
         last_miss={} last_stick={} last_attack_on={} replans={} replans_missed={} forced={} path_shifted={:.2} prepos={} pp={} blind={} hit={} dealt={:.2} sent_x={:.4} sent_y={:.4} hit_sent={:.4},{:.4} p1_x={:.3} \
         target_x={:.3} landed={} target_percent={:.2} weight={:.2} stun0={:.3} motion={:#x} shapes={}/{} shapes_from={} hit_shape={} \
         remembered={} predict_us={} plan_us={} replan_us={} cost_us={} cost_setup={} cost_outside={} cost_arcs={} cost_trials={} cost_skipped={} cost_checks={} \
         recost_us={} recost_arcs={} recost_trials={} recost_skipped={} recost_checks={} plan_tick={} replan_tick={} watch={} target_entry={} taken={} busy={} why={} decided_status={} \
         attacker_color={} from_air={} start_vx={:.4} tries={} turn={} held_at={} let_go_at={} status_at_hit={} move={} wanted={} moves={} \
         fan_hit={} hitlag_read={} hitlag_end={} fan_checks={} fan_last={} early={} early_mode={} fan_us={} fan_plan_us={} fan_err20={:.3} fan_di={} \
         special={} press_on={} second_on={} steer={} age_charge={} special_hit_on={} special_id={} special_damage={:.2} \
         special_margin={:.3} special_robust={} special_deep={} special_stick={},{} multi_hits={} floor={:.1},{:.1} special_us={} special_search={} special_first={} special_best={} special_searches={} over_air={} special_air={} hit_target_x={:.3} hit_attackers={:#x} \
         ground={} ground_sends={} ground_tier={} ground_plan={} ground_us={} ground_status={} ground_motion={} grabbed={} throw_dir={} throw_toward={} grab_facing={},{} string_taps={} choice={} after_hits={} result={}",
        r.planning as i32,
        r.start_x,
        match r.stimulus {
            PartnerStimulus::FIRST_HITBOX => "first_hitbox",
            PartnerStimulus::CONTACT => "contact",
            _ => "move_start",
        },
        r.reaction,
        opt(r.began),
        opt(r.move_start),
        opt(r.first_hitbox),
        opt(r.contact),
        opt(r.gate()),
        opt(r.launch_final),
        r.lands.map_or(-1, |l| l as i64),
        opt(r.first_input),
        opt(r.jump_frame),
        opt(r.attack_frame),
        opt(r.attack_seen),
        plan.map_or(-1, |p| p.jump_on as i64),
        plan.map_or(0, |p| p.run),
        plan.map_or(0, |p| p.sling),
        r.run_hold as i32,
        plan.map_or(0, |p| p.short as i32),
        plan.map_or(0, |p| p.double_on),
        plan.map_or(0, |p| p.fast_fall_on),
        match r.jumps {
            Jumps::Auto => "auto",
            Jumps::Full => "full",
            Jumps::Short => "short",
            Jumps::Double => "double",
        },
        r.short as i32,
        r.double_on,
        r.fast_fall_on,
        plan.map_or(0, |p| p.stick),
        plan.map_or(-1, |p| p.attack_on as i64),
        plan.map_or(-1, |p| p.hit_on as i64),
        plan.map_or(-1, |p| p.hit_frame as i64),
        plan.map_or(0.0, |p| p.margin),
        plan.map_or(0, |p| p.robust as i32),
        plan.map_or(0, |p| p.deep as i32),
        miss,
        last_miss,
        r.plan.map_or(0, |p| p.stick),
        r.plan.map_or(-1, |p| p.attack_on as i64),
        r.replans,
        r.replans_missed,
        r.forced_plan as u8,
        r.path_shifted,
        r.prepos_note(),
        if r.pp_note.is_empty() { "-" } else { r.pp_note.as_str() },
        r.blind as i32,
        opt(r.hit.map(|h| h.0)),
        r.hit.map_or(0.0, |h| h.1),
        r.sent_x.unwrap_or(0.0),
        r.sent_y.unwrap_or(0.0),
        r.hit_sent.map_or(0.0, |s| s.0),
        r.hit_sent.map_or(0.0, |s| s.1),
        r.p1_x,
        r.target_x,
        opt(r.target_landed_at),
        r.target_percent,
        r.target_weight,
        r.stun.first().copied().unwrap_or(-1.0),
        r.target_motion,
        // Known hurtboxes: not the empty ones past a file's animation (out of reach).
        r.shapes.iter().filter(|s| s.as_ref().map_or(false, |v| !v.is_empty())).count(),
        r.shapes.len(),
        if r.shapes_from.is_empty() { "none" } else { r.shapes_from },
        plan.map_or(-1, |p| {
            let i = (p.hit_on as usize + r.plan_frame.saturating_sub(r.launch_final.unwrap_or(0)) as usize).saturating_sub(1);
            r.shapes.get(i).map_or(-1, |s| s.as_ref().map_or(false, |v| !v.is_empty()) as i64)
        }),
        hurt::remembered(),
        r.predict_us,
        r.plan_us,
        r.replan_us,
        quad(r.plan_cost.us),
        r.plan_cost.setup_us,
        r.plan_outside_us,
        quad(r.plan_cost.arcs),
        quad(r.plan_cost.trials),
        quad(r.plan_cost.skipped),
        quad(r.plan_cost.checks),
        quad(r.replan_cost.us),
        quad(r.replan_cost.arcs),
        quad(r.replan_cost.trials),
        quad(r.replan_cost.skipped),
        quad(r.replan_cost.checks),
        r.plan_tick,
        r.replan_tick,
        r.watch as i32,
        r.target.unwrap_or(-1),
        opt(r.taken),
        r.busy_frames,
        if r.busy_why.is_empty() { "none" } else { r.busy_why },
        r.status_decided,
        r.attacker_color,
        r.from_air as i32,
        r.start_vx,
        r.tries,
        r.turn_frames,
        opt(r.held_at),
        opt(r.let_go_at),
        r.status_at_hit,
        match (r.special_plan, r.ground_hit) {
            (Some(p), _) => hit_name(&p, r.hit.map_or(0.0, |h| h.1)).0,
            (None, Some(gh)) => gh.mv.name(),
            (None, None) => move_name(&r.chosen).0,
        }
        .to_string()
            + match r.plan.map_or(0, |p| p.flip) {
                1 if r.ground_hit.is_none() && r.special_plan.is_none() => "_brev",
                2 if r.ground_hit.is_none() && r.special_plan.is_none() => "_wave",
                _ => "",
            },
        if r.ground_hit.is_some() { wanted_range(r.attack.wanted_from, r.attack.wanted_below) } else { wanted(&r.chosen) },
        match r.moves {
            // A test rep's old entry (`TEST_PICK`) by its old word, as the lab's logs have it.
            PartnerMove::FORWARD_AIR if TEST_PICK.load(Relaxed) == PICK_SWEET => "fair_sweet",
            PartnerMove::BACK_AIR if TEST_PICK.load(Relaxed) == PICK_SWEET => "bair_sweet",
            PartnerMove::DOWN_AIR if TEST_PICK.load(Relaxed) == PICK_METEOR => "dair_meteor",
            PartnerMove::FORWARD_AIR => "fair",
            PartnerMove::BACK_AIR => "bair",
            PartnerMove::NEUTRAL_AIR => "nair",
            PartnerMove::UP_AIR => "uair",
            PartnerMove::DOWN_AIR => "dair",
            // Zelda's Specials by her special's name, as the four entries were logged before TAIGA-1-US-41.
            m if forced_special(m).is_some() => match forced_special(m) {
                Some(Special::DinsFire) => "dins_fire",
                Some(Special::Phantom) => "phantom_slash",
                Some(Special::FaroresWind) => "farores_wind",
                _ => "nayrus_love",
            },
            m => ground_move_of(m).map_or("auto", |g| g.name()),
        },
        if r.fan.is_empty() { -1 } else { r.fan_hit as i64 },
        r.hitlag_read,
        opt(r.hitlag_end),
        r.fan_checks,
        String::from_utf8_lossy(&r.fan_last[..r.fan.len().max(1).min(9)]),
        opt(r.early),
        if cfg!(feature = "partner_shadow_early") { "shadow" } else { "live" },
        r.fan_us,
        r.fan_plan_us,
        r.fan_err20,
        r.fan_di,
        match r.special {
            Some(Special::DinsFire) => "dins_fire",
            Some(Special::Phantom) => "phantom_slash",
            Some(Special::FaroresWind) => "farores_wind",
            Some(Special::NayrusLove) => "nayrus_love",
            None => "none",
        },
        r.special_plan.map_or(-1, |p| p.press_on as i64),
        r.special_plan.map_or(-1, |p| p.second_on as i64),
        r.special_plan.map_or(0, |p| p.steer),
        r.special_plan.map_or(-1, |p| p.age_or_charge as i64),
        r.special_plan.map_or(-1, |p| p.hit_on as i64),
        r.special_plan.map_or(-1, |p| p.id as i64),
        r.special_plan.map_or(0.0, |p| p.damage),
        r.special_plan.map_or(0.0, |p| p.margin),
        r.special_plan.map_or(0, |p| p.robust as i32),
        r.special_plan.map_or(0, |p| p.deep as i32),
        r.special_plan.map_or(0, |p| p.stick.0),
        r.special_plan.map_or(0, |p| p.stick.1),
        r.multi_hits,
        r.floor.0,
        r.floor.1,
        r.special_us,
        if r.special_search.is_empty() { "none" } else { r.special_search.as_str() },
        if r.special_first.is_empty() { "none" } else { r.special_first.as_str() },
        if r.special_best.is_empty() { "none" } else { r.special_best.as_str() },
        r.special_searches,
        r.over_air as i32,
        r.special_air as i32,
        r.hit_target_x,
        r.hit_attackers,
        r.ground_move.map_or("none", |g| g.name()),
        r.ground_hit.map_or("none".to_string(), |h| format!("{:?}", h.sends)),
        r.ground_hit.map_or("none".to_string(), |h| format!("{}/{}", h.tier, h.tiers)),
        r.ground_plan.map_or("none".to_string(), |p| ground_plan_text(&p)),
        r.ground_us,
        r.ground_status,
        ground_motion_name(r.ground_motion),
        r.grabbed.map_or(-1, |f| f as i64),
        r.throw_dir,
        r.throw_toward,
        r.grab_want,
        r.grab_faced,
        if r.string_taps.is_empty() { "-".to_string() } else { r.string_taps.iter().map(|(p, f)| format!("{p}:{f}")).collect::<Vec<_>>().join(",") },
        if r.choice.is_empty() { "-".to_string() } else { r.choice.iter().map(|c| c.name.replace(' ', "_")).collect::<Vec<_>>().join("|") },
        r.after_hits,
        r.result,
    )
}

/// A ground plan for the log: start_on,dash,back,hold,press,lr,hit_on,hit_frame,margin,robust,deep,walk,turns,turn_run,jc,stand_turn,
/// lead (0 none, 1 dance, 2 trot),lead_k,lead_pre,lead_back,stick,brev,tpress.
fn ground_plan_text(p: &GroundPlan) -> String {
    format!(
        "{},{},{},{},{},{},{},{},{:.3},{},{},{},{},{},{},{},{},{},{},{},{},{},{}",
        p.start_on, p.dash as u8, p.back as u8, p.hold, p.press, p.lr, p.hit_on, p.hit_frame, p.margin, p.robust as u8, p.deep as u8,
        p.walk as u8, p.turns as u8, p.turn_run as u8, p.jc as u8, p.stand_turn as u8, p.lead as u8, p.lead_k, p.lead_pre, p.lead_back as u8, p.stick, p.brev as u8,
        p.tpress as u8
    )
}

/// A ground move's hits to plan with (milestone 3), in order, each with the facing its attack must have, if it must: for each way it
/// sends, its weakest hit with the stronger tiers above it that send the same way (as `any_of` does for an aerial), those that send
/// toward you first (ahead or behind it, facing you or away, or away from the partner), then up and down; then the soonest.
fn ground_options(mv: GroundMove, toward: f32) -> Vec<(GroundHit, Option<f32>)> {
    let kit = partner_kit();
    if !kit.ground_planned(mv) {
        return Vec::new();
    }
    // Follow-through on (the Partner tab's row, SSBU Reversing Agent docs/PARTNER_FOLLOW_THROUGH.md): the jab is its whole string,
    // launching with its last part (`kit::JabString`).
    if mv == GroundMove::Jab && read_with(&MENU, |m| m.partner_follow_through) == PartnerFollowThrough::ON {
        let Some(s) = &kit.jab_string else { return Vec::new() };
        let faces = match s.hit.sends {
            Sends::Ahead => Some(toward),
            Sends::Behind => Some(-toward),
            _ => None,
        };
        return vec![(s.hit, faces)];
    }
    let mut ways: Vec<Sends> = Vec::new();
    for h in kit.ground_hits_of(mv) {
        if !ways.contains(&h.sends) {
            ways.push(h.sends);
        }
    }
    let mut found: Vec<(GroundHit, Option<f32>, bool, u32)> = ways
        .into_iter()
        .filter_map(|way| {
            let weakest = kit.ground_hits_of(mv).copied().filter(|h| h.sends == way).min_by(|x, y| x.damage.0.total_cmp(&y.damage.0))?;
            let hit = ground_with_tiers_above(weakest);
            let attack = with_choice(kit.ground_attack(&hit), HitMove::Ground(mv)).0;
            let first = kit.ground_air_boxes(mv).iter().filter(|b| attack.wants(b)).map(|b| b.frame).min()?;
            // An up or down hit that leans across faces so the lean is toward you (`FighterKit::ground_lean`: Captain Falcon's up
            // tilt out of a dash back sent the target away, 2026-11-22).
            let lean = kit.ground_lean(mv, way);
            let faces = match way {
                Sends::Ahead => Some(toward),
                Sends::Behind => Some(-toward),
                Sends::Up | Sends::Down if lean != 0.0 => Some(toward * lean),
                _ => None,
            };
            Some((hit, faces, !matches!(way, Sends::Ahead | Sends::Behind | Sends::Away), first))
        })
        .collect();
    found.sort_by_key(|&(_, _, vertical, first)| (vertical, first));
    found.into_iter().map(|(h, f, _, _)| (h, f)).collect()
}

/// Why a ground move makes no plan at all, for the drill's message (the user, 2026-11-20, on MORTALITY: Captain Falcon's jab and
/// forward tilt said "that move isn't in its kit": they are, the planner leaves them out).
fn ground_no_move(mv: GroundMove) -> String {
    // Short, plain lines: the drill's notice squeezes a long one until it can't be read (the user, 2026-11-22, on MORTALITY: Captain
    // Falcon's up smash showed the planner's own reason, "Up 12-14%: box 3 on frame 22 does as much and isn't one of them"). The
    // reason in full is in the rep logs (`kit.ground_skipped`).
    let kit = partner_kit();
    let i = GROUND_MOVES.iter().position(|&g| g == mv).unwrap_or(0);
    let name = ground_move_title(mv);
    if mv == GroundMove::Jab {
        return if read_with(&MENU, |m| m.partner_follow_through) != PartnerFollowThrough::ON {
            "No return: jab needs Strings On (Reps)".to_string()
        } else if kit.jab_string.is_none() {
            "No return: this jab has no string".to_string()
        } else {
            "No return: jab string can't reach".to_string()
        };
    }
    if kit.ground_skipped.iter().any(|(g, _)| *g == mv) {
        return format!("No return: {name} not supported yet");
    }
    // No boxes in the kit at all (a kit made before the move was generated: the user, 2026-11-24, on MORTALITY, every grab but
    // Falcon's, Mario's and Zelda's said "can't hit in the air"): the move isn't supported for this fighter, not air-proof.
    if !kit.ground_boxes.iter().any(|b| b.mv == mv) {
        return format!("No return: {name} not supported yet");
    }
    if kit.ground_air_boxes(mv).is_empty() {
        return format!("No return: {name} can't hit in the air");
    }
    match (kit.ground_moves[i], kit.ground_check[i]) {
        (None, _) | (_, None) => format!("No return: {name} not supported yet"),
        (_, Some(e)) if e > training_mod_partner::kit::GROUND_CHECK_WITHIN => format!("No return: {name} not supported yet"),
        _ => format!("No return: chosen {name} hits can't land"),
    }
}

/// A ground move's name as the menu has it, in lower case, for the drill's notices.
fn ground_move_title(mv: GroundMove) -> &'static str {
    match mv {
        GroundMove::Jab => "jab",
        GroundMove::DashAttack => "dash attack",
        GroundMove::Ftilt => "forward tilt",
        GroundMove::Utilt => "up tilt",
        GroundMove::Dtilt => "down tilt",
        GroundMove::Fsmash => "forward smash",
        GroundMove::Usmash => "up smash",
        GroundMove::Dsmash => "down smash",
        GroundMove::FtiltHi => "forward tilt up",
        GroundMove::FtiltLw => "forward tilt down",
        GroundMove::FsmashHi => "forward smash up",
        GroundMove::FsmashLw => "forward smash down",
        GroundMove::Grab => "grab",
        GroundMove::DashGrab => "dash grab",
        GroundMove::PivotGrab => "pivot grab",
        GroundMove::SpecialN => "neutral special",
        GroundMove::SpecialS => "side special",
        GroundMove::SpecialHi => "up special",
        GroundMove::SpecialLw => "down special",
    }
}

/// `with_tiers_above` for a ground move.
fn ground_with_tiers_above(hit: GroundHit) -> GroundHit {
    if hit.late {
        return hit; // its own window and holds (`kit::late_hit`): not one of the way's tiers
    }
    let mut tiers: Vec<GroundHit> = partner_kit().ground_hits_of(hit.mv).copied().filter(|h| h.sends == hit.sends).collect();
    tiers.sort_by(|x, y| x.wanted_from.total_cmp(&y.wanted_from));
    let mut out = hit;
    for t in tiers.iter().filter(|t| t.wanted_from >= hit.wanted_below) {
        if (t.wanted_from - out.wanted_below).abs() > 1e-3 || t.split != out.split {
            break;
        }
        out.wanted_below = t.wanted_below;
        out.damage.1 = t.damage.1;
        out.dealt_clear = out.dealt_clear && t.dealt_clear;
    }
    out
}

/// A special on the Return Move row whose ground version has no plan (or no hit) now: if the kit has hits for its air version, the
/// rep goes on as an air move (`choices` gives the air special), its jump and press planned by the aerial planner. True if handed on.
fn hand_to_air(r: &mut Rep, mv: GroundMove) -> bool {
    let air = match mv {
        GroundMove::SpecialN => Aerial::SpN,
        GroundMove::SpecialS => Aerial::SpS,
        GroundMove::SpecialHi => Aerial::SpHi,
        GroundMove::SpecialLw => Aerial::SpLw,
        _ => return false,
    };
    if partner_is_zelda() || partner_kit().hits_of(air).next().is_none() || partner_kit().air_phys[air.index()].is_none() {
        return false;
    }
    r.ground_move = None;
    r.handed_air = true;
    #[cfg(feature = "partner_test")]
    rep::note(format!("AIRSP handed {} to {}", mv.name(), air.name()));
    true
}

/// At The Hit with a ground attack on the Return Move row (milestone 3): once the launch is final and the reaction time has passed,
/// with the partner standing (its AI held until it is), plans the attack where it stands or out of a dash (`plan_ground`), within the
/// floor either side and short of the other fighters on the ground. The first of its hits (`ground_options`) that lands well is taken;
/// else the first that lands at all; else it tries again `PLAN_EVERY` frames later, its AI let go, as an aerial's does from the ground.
unsafe fn watch_ground(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, vx: f32, lr: f32, status: i32, mv: GroundMove)
                       -> Watched {
    let Some(contact) = r.contact else { return Watched::Wait };
    if TEST_AIR.load(core::sync::atomic::Ordering::Relaxed) && hand_to_air(r, mv) {
        return Watched::Wait;
    }
    let toward = if r.p1_x >= x { 1.0 } else { -1.0 };
    // Grab (TAIGA-1-US-9): the standing, dash and pivot grab, each facing the way the menu asks (toward you or away), the best that
    // lands taken (`best_ground`). The throw is Throw Direction's (`ground_frame`, TAIGA-1-US-46); Smart goes toward you either way:
    // forward facing you, back facing away.
    let grab = mv == GroundMove::Grab;
    let options: Vec<(GroundHit, Option<f32>)> = if grab {
        let (motions, want) = grab_plan_set();
        r.grab_want = want;
        let faces = (want != 0).then(|| toward * want as f32);
        motions.iter().flat_map(|&g| ground_options(g, toward)).map(|(h, _)| (h, faces)).collect()
    } else {
        ground_options(mv, toward)
    };
    if options.is_empty() {
        if hand_to_air(r, mv) {
            return Watched::Wait;
        }
        return Watched::Over("no_move", ground_no_move(mv));
    }
    let Some(launched) = r.launch_final else {
        let waited = now.wrapping_sub(contact);
        if waited > NO_LAUNCH_FRAMES {
            return Watched::Over("no_launch", String::new());
        }
        hold(r, boma, now, status, false, waited <= HOLD_FOR_LAUNCH_FRAMES);
        return Watched::Wait;
    };
    let stun_left = r.stun.get(now.saturating_sub(launched) as usize).copied().unwrap_or(0.0);
    if stun_left <= 0.0 || r.target_landed_at.is_some() {
        // Planned and refused, it's no_plan even if its AI, let go near the end, then moved it: the plans said why.
        let (result, message) = match r.busy_why {
            _ if r.refused.is_some() => ("no_plan", ground_no_return(r.refused)),
            "status" => ("busy", "No return: busy".to_string()),
            "plan" => ("no_plan", ground_no_return(r.refused)),
            _ => ("no_window", "No return: too late".to_string()),
        };
        return Watched::Over(result, message);
    }
    let until_gate = r.gate().map_or(0, |gate| gate.saturating_sub(now + 1));
    let in_time = r.frames_left(now) >= MIN_RETURN_FRAMES + until_gate;
    if until_gate > 0 {
        hold(r, boma, now, status, false, in_time);
        return Watched::Wait;
    }
    r.status_decided = status;
    // From standing only: held, its AI's movement runs out.
    let standing = !is_in_hitstun(boma)
        && StatusModule::situation_kind(boma) == *SITUATION_KIND_GROUND
        && status == *FIGHTER_STATUS_KIND_WAIT
        && vx.abs() < STANDING_SPEED;
    if !standing {
        r.busy_frames += 1;
        r.busy_why = "status";
        hold(r, boma, now, status, false, in_time);
        return Watched::Wait;
    }
    if now < r.next_try {
        return Watched::Wait;
    }
    let timer = Instant::now();
    let y = PostureModule::pos_y(boma);
    // How far it may go: the floor either side (its last 5-unit probe with floor), and short of the others on the ground.
    let (lo, hi) = floor_span(boma, x, y);
    let edge = |way: f32| if way > 0.0 { hi - x } else { x - lo };
    // The stage's edges bound the attack's whole path; the others on the ground only the dash before it (`plan_ground`).
    let room = (edge(lr), edge(-lr));
    let runs = (run_room(r.partner, x, lr, status).min(edge(lr)), run_room(r.partner, x, -lr, status).min(edge(-lr)));
    let lands = |p: &Option<GroundPlanned>| p.as_ref().filter(|p| p.miss.is_none()).map(|p| p.plan.margin);
    let mut tried: Vec<(GroundHit, Option<GroundPlanned>)> = Vec::new();
    let mut chosen: Option<(GroundHit, GroundPlanned)> = None;
    for &(hit, faces) in &options {
        // The hit's own move: for Grab, the standing, dash or pivot grab it is.
        let motion = partner_kit().ground_motion(hit.mv);
        let p = {
            let kit = Kit { attack: ground_with_choice(&hit).0, jostle: NO_JOSTLE, ..base_kit() };
            plan_ground(&kit, &motion, x, y, lr, room, runs, faces, &r.target_from(now), 1)
        };
        if !grab && lands(&p).map_or(false, |m| m >= THIN_MARGIN) {
            chosen = Some((hit, p.unwrap()));
            break;
        }
        tried.push((hit, p));
    }
    if grab {
        chosen = training_mod_partner::plan::best_ground(&tried);
    } else if chosen.is_none() {
        chosen = tried.iter().find_map(|(h, p)| p.filter(|p| p.miss.is_none()).map(|p| (*h, p)));
    }
    r.ground_us = r.ground_us.max(us_since(timer));
    r.tries += 1;
    #[cfg(feature = "partner_test")]
    rep::note(format!(
        "PG f={} x={} y={} lr={} room={:.1},{:.1} opts={} chose={} plan={} miss={:?}",
        now,
        x,
        y,
        lr,
        room.0.min(999.0),
        room.1.min(999.0),
        options.len(),
        chosen.map_or("none".to_string(), |(h, _)| format!("{}:{:?}:{}-{}", h.mv.name(), h.sends, h.wanted_from, h.wanted_below)),
        chosen.map_or("none".to_string(), |(_, p)| ground_plan_text(&p.plan)),
        chosen.map(|(_, p)| p.miss).or(tried.first().and_then(|(_, p)| p.map(|p| p.miss))).flatten()
    ));
    let Some((hit, planned)) = chosen else {
        // A special whose air version is in the kit: planned from here on as an air move, a jump and the special (TAIGA-1-US-31).
        if hand_to_air(r, mv) {
            return Watched::Wait;
        }
        // Kept held, standing, to plan again as the target comes down: let go, its AI walked it off and it never stood again in
        // time (PC lane m3a, Mario vs Fox, 2026-11-19: 44 of 80 reps "busy", each after one plan out of reach).
        hold(r, boma, now, status, false, in_time);
        // No plan tried at all (nothing fits the room) is out of reach too, not "busy" once its AI is let go and dashes.
        r.refused = tried.first().and_then(|(_, p)| p.map_or(Some(Miss::OutOfReach(f32::INFINITY)), |p| p.miss));
        r.plan_miss = r.refused;
        r.ground_hit = tried.first().map(|(h, _)| *h);
        r.next_try = now + PLAN_EVERY;
        r.busy_why = "plan";
        return Watched::Wait;
    };
    r.ground_hit = Some(hit);
    r.ground_plan = Some(planned.plan);
    (r.attack, r.choice) = ground_with_choice(&hit);
    r.plan_miss = None;
    r.plan_frame = now;
    r.start_vx = vx;
    r.taken_lr = planned.plan.lr;
    r.turn_frames = 0;
    r.start_x = x;
    r.taken = Some(now);
    partner::set_owner(Some(r.partner));
    Watched::Take
}

fn ground_no_return(miss: Option<Miss>) -> String {
    match miss {
        Some(Miss::TooLate(_)) => "No return: too late".to_string(),
        Some(Miss::OutOfReach(_)) => "No return: out of reach".to_string(),
        Some(Miss::WrongHitbox) => "No return: only another box reached".to_string(),
        Some(Miss::WrongWay) => "No return: it wouldn't have gone your way".to_string(),
        None => "No return".to_string(),
    }
}

/// Plays a ground plan (`watch_ground`): the dash's stick, then the attack's input on its frame, as the ground capture pass pressed
/// them. What's published now is applied on offset `on` of the plan. Over once its last box is past (with any hitlag it took).
unsafe fn ground_frame(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32) -> Option<(&'static str, String)> {
    let (Some(p), Some(hit)) = (r.ground_plan, r.ground_hit) else { return None };
    let on = (now + 1).wrapping_sub(r.plan_frame);
    let press_on = p.start_on + p.press;
    let last_box = r.attack.boxes.iter().map(|b| b.frame).max().unwrap_or(0);
    let status = StatusModule::status_kind(boma);
    // The attack's hitlag, so its later boxes still count: a frame its motion moved less than half a frame on. StopModule::is_stop
    // stays false for a ground attacker in hitlag, and its motion creeps (21.0, 21.0, 21.0, 21.1 ...: Captain Falcon's up smash Hit
    // 1, 9 frames, PC lane us1/us2, 2026-11-22: the watcher ended the rep at frame 745, before Hit 2's frames at about 750, and filed
    // every such rep `multi_only`).
    // A special counts its hitlag in whatever status it has moved on to (a fighter's own statuses after the common one): its
    // multi-hits ended before their last hit without it (Luigi's and Dr. Mario's down specials, DK's up special: PC lane us6b,
    // 2026-11-25, `multi_only`).
    let special = matches!(hit.mv, GroundMove::SpecialN | GroundMove::SpecialS | GroundMove::SpecialHi | GroundMove::SpecialLw);
    if r.attack_seen.is_some() && (special || (*FIGHTER_STATUS_KIND_ATTACK..=*FIGHTER_STATUS_KIND_ATTACK_HI4).contains(&status)) {
        let mf = MotionModule::frame(boma);
        if StopModule::is_stop(boma) || (r.ground_last_mf >= 0.0 && mf >= r.ground_last_mf && mf - r.ground_last_mf < 0.5) {
            r.attack_stopped += 1;
        }
        r.ground_last_mf = mf;
    }
    if r.attack_frame.is_some() && r.attack_seen.is_none()
        && ((*FIGHTER_STATUS_KIND_ATTACK..=*FIGHTER_STATUS_KIND_ATTACK_HI4).contains(&status)
            || is_catching(status)
            || (special && status == ground_move_status(hit.mv)))
    {
        r.attack_seen = Some(now);
        r.ground_status = status;
    }
    // A grab that took the target: hold it, then throw as soon as the throw is allowed (the throw feeder's input) the way Throw
    // Direction asks (TAIGA-1-US-46; Smart: toward you), and end once the throw is over. The hold and the throw outlast the grab's boxes.
    if matches!(hit.mv, GroundMove::Grab | GroundMove::DashGrab | GroundMove::PivotGrab) && r.attack_seen.is_some() {
        if is_holding(status) || status == *FIGHTER_STATUS_KIND_THROW {
            if r.grabbed.is_none() {
                // The way it faces you as it first holds the target (TAIGA-1-US-9): +1 facing you, -1 away.
                let to_you = r.p1_x - PostureModule::pos_x(boma);
                r.grab_faced = if to_you * PostureModule::lr(boma) >= 0.0 { 1 } else { -1 };
            }
            let since = *r.grabbed.get_or_insert(now);
            if status == *FIGHTER_STATUS_KIND_THROW {
                if r.throw_dir == 0 {
                    let lr = PostureModule::lr(boma);
                    let motion = MotionModule::motion_kind(boma);
                    r.throw_dir = if motion == hash40("throw_b") { -lr.signum() as i8 } else if motion == hash40("throw_f") { lr.signum() as i8 } else { 0 };
                    r.throw_toward = if r.p1_x >= PostureModule::pos_x(boma) { 1 } else { -1 };
                }
                if r.thrown == PartnerThrow::empty() {
                    r.thrown = throw_of_motion(MotionModule::motion_kind(boma));
                }
                partner::publish(MappedInputs::empty(), None);
            } else if now.wrapping_sub(since) > GRAB_HOLD_MAX {
                partner::publish(MappedInputs::empty(), None);
                return Some(("no_throw", "Grabbed, couldn't throw".to_string()));
            } else if WorkModule::is_enable_transition_term(boma, *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_THROW_HI) {
                // Forward and back by the way it faces; Smart toward you in world x, as the feeder's Smart throw.
                let forward = if PostureModule::lr(boma) >= 0.0 { STICK } else { -STICK };
                let input = match r.throw_want {
                    PartnerThrow::FORWARD => pad(NEUTRAL, forward),
                    PartnerThrow::BACK => pad(NEUTRAL, -forward),
                    PartnerThrow::UP => pad_xy(NEUTRAL, 0, STICK),
                    PartnerThrow::DOWN => pad_xy(NEUTRAL, 0, -STICK),
                    _ => pad(NEUTRAL, if r.p1_x >= PostureModule::pos_x(boma) { STICK } else { -STICK }),
                };
                publish(input, None, r, now);
            } else {
                publish(pad(NEUTRAL, 0), None, r, now);
            }
            return None;
        }
        if r.grabbed.is_some() {
            partner::publish(MappedInputs::empty(), None);
            return Some(outcome(r));
        }
    }
    // Its motion, read through the attack: a forward smash's start shows the straight motion whatever the angle (Kirby's angled
    // smashes logged attack_s4_s on their first frame, PC lane ang1).
    if r.attack_seen.is_some() && r.hit.is_none() && (*FIGHTER_STATUS_KIND_ATTACK..=*FIGHTER_STATUS_KIND_ATTACK_HI4).contains(&status) {
        r.ground_motion = MotionModule::motion_kind(boma);
    }
    // A command grab special that caught the target (TAIGA-1-US-7): its launch is the throw after the catch, past its boxes. Wait
    // for the throw's hit and the launch it sets (`sent_x`), up to `COMMAND_GRAB_MAX` frames from the catch.
    if special {
        if let Some(held) = r.target_held {
            let read = r.hit.map_or(false, |(f, _)| r.sent_x.is_some() || now > f + COMMAND_THROW_READ);
            partner::publish(MappedInputs::empty(), None);
            if read {
                return Some(outcome(r));
            }
            if now.wrapping_sub(held) > COMMAND_GRAB_MAX {
                return if r.hit.is_some() { Some(outcome(r)) } else { end(r, "no_throw", "Caught, no launch") };
            }
            return None;
        }
    }
    // The jab string's parts can each start a frame or two after the plan has them (`jab_string_press`'s taps): a little slack.
    let slack = if hit.string { JAB_STRING_SLACK } else { 0 };
    if on > press_on + last_box + ATTACK_DONE_AFTER + r.attack_stopped + slack {
        partner::publish(MappedInputs::empty(), None);
        return Some(outcome(r));
    }
    if is_in_hitstun(boma) {
        return end(r, "interrupted", "Interrupted");
    }
    let lr = p.lr.signum() as i8;
    let lead = partner_kit().ground_motion(hit.mv).lead;
    // The dash's stick: published from offset start_on (ground_path's frame 0) for `hold` frames.
    let t = on as i64 - p.start_on as i64;
    let dashing = p.dash && t >= 0 && t < p.hold as i64;
    // A walk's stick: just under the dash's for its first frames, then full (`plan::WALK_FIRST_STICK`).
    let walking = p.walk && t >= 0 && t < p.hold as i64;
    // Out of the run's turnaround (`GroundPlan::turn_run`): the stick flicked to the attack's facing for the 2 frames before the
    // tilt, which is pressed on `press` - 2 (`plan::TURN_RUN_PRESS`).
    // A pivot grab in the turnaround (plan.rs: the grab on `hold + j`) is pressed on its own `press`, the stick flicked till then.
    let turn_pressed = if hit.mv == GroundMove::PivotGrab {
        p.start_on + p.press
    } else {
        p.start_on + p.press + TURN_RUN_PRESS - TURN_RUN_FRAMES
    };
    let flicked = p.turn_run && t >= p.hold as i64 && on < turn_pressed;
    let press_on = if p.turn_run && !p.jc { turn_pressed } else { press_on };
    // A dash dance or fox trot first (`GroundPlan::lead`, the user, 2026-11-23): from `start_on - lead_pre`, the first dash's stick
    // for `lead_k` frames, then against it into this dash's (a dance), or let go one frame and along again (a trot).
    let way2 = if p.turns { -lr } else { lr };
    let lt = on as i64 - (p.start_on as i64 - p.lead_pre as i64);
    let lead_stick = if p.lead != LeadKind::None && lt >= 0 && t < 0 {
        let way1 = if p.lead == LeadKind::Dance { -way2 } else { way2 };
        Some(if lt < p.lead_k as i64 {
            way1 * STICK
        } else if p.lead == LeadKind::Dance {
            way2 * STICK
        } else if lt == p.lead_k as i64 {
            0
        } else {
            way1 * STICK
        })
    } else {
        None
    };
    // A turned plan (`GroundPlan::turns`) dashes against the facing its attack has.
    let stick_x = if let Some(x) = lead_stick {
        x
    } else if flicked {
        lr * STICK
    } else if dashing {
        // At the plan's stick (`GroundPlan::stick`: a part stick runs slower).
        if p.turns { -lr * p.stick } else { lr * p.stick }
    } else if walking {
        lr * if t < WALK_FULL_ON as i64 { WALK_FIRST_STICK } else { STICK }
    } else if p.stand_turn && t == 0 {
        // A standing turn: the stick at turn range, toward the turned facing (a full stick is a dash back, pg1).
        lr * STAND_TURN_STICK
    } else {
        0
    };
    // A jump-canceled up smash (`GroundPlan::jc`): the jump with the stick against the dash, then the C-stick up in the jump squat (the
    // game's mapping of it: Attack | Smash | CStickOn with the main stick up; the main stick held sideways read as a jump, jc4).
    let jc_special = p.jc && hit.mv == GroundMove::SpecialHi;
    let input = if jc_special && on + 1 == press_on {
        // The jump-canceled up special (`GroundMotion::jc_carry`): the jump with the run's stick on, the up special next (sp11).
        pad(JUMP, lr * STICK)
    } else if jc_special && on == press_on {
        r.attack_frame = Some(now + 1);
        pad_xy(SPECIAL, 0, STICK)
    } else if !jc_special && p.jc && on == press_on - JC_SQUAT {
        pad(JUMP, lr * STICK)
    } else if !jc_special && p.jc && on == press_on - JC_SQUAT + 1 {
        r.attack_frame = Some(now + 1);
        let mut i = pad_xy(Buttons::from_bits_truncate(SMASH.bits() | Buttons::CSTICK_ON.bits()), 0, STICK);
        i.rstick_y = STICK;
        i
    } else if !jc_special && p.jc && on >= press_on - JC_SQUAT && on <= press_on {
        pad(NEUTRAL, 0)
    } else if on == press_on {
        r.attack_frame = Some(now + 1);
        match hit.mv {
            GroundMove::Jab => pad(ATTACK, 0),
            GroundMove::DashAttack => pad(ATTACK, stick_x),
            GroundMove::Ftilt => pad(ATTACK, lr * GROUND_TILT_STICK),
            GroundMove::Utilt => pad_xy(ATTACK, 0, GROUND_TILT_Y),
            GroundMove::Dtilt => pad_xy(ATTACK, 0, -GROUND_TILT_Y),
            GroundMove::Fsmash => pad_xy(SMASH, lr * STICK, 0),
            GroundMove::Usmash => pad_xy(SMASH, 0, STICK),
            GroundMove::Dsmash => pad_xy(SMASH, 0, -STICK),
            GroundMove::FtiltHi | GroundMove::FtiltLw => {
                pad_xy(ATTACK, lr * ANGLED_TILT_XY.0, hit.mv.angle() * ANGLED_TILT_XY.1)
            }
            GroundMove::Grab => pad(GRAB, 0),
            // With the dash's stick still held, as a dash attack's.
            GroundMove::DashGrab => pad(GRAB, stick_x),
            // The stick back against the dash with the grab: its turned facing (`lr`).
            GroundMove::PivotGrab => pad(GRAB, lr * STICK),
            GroundMove::FsmashHi | GroundMove::FsmashLw => {
                pad_xy(SMASH, lr * ANGLED_SMASH_XY.0, hit.mv.angle() * ANGLED_SMASH_XY.1)
            }
            // Plain specials (TAIGA-1-US-6): the special button with the stick neutral, toward the facing, up or down.
            // A turnaround press (`GroundPlan::tpress`, TAIGA-1-US-27): the stick short of the side special, toward the turned
            // facing (`lr`), or for a wavebounce against the facing it keeps.
            GroundMove::SpecialN if p.tpress => {
                pad(SPECIAL, if p.brev { -lr } else { lr } * training_mod_partner::plan::TURN_PRESS_X)
            }
            GroundMove::SpecialN => pad(SPECIAL, 0),
            GroundMove::SpecialS => pad(SPECIAL, lr * STICK),
            // Reversed (`GroundPlan::brev`, TAIGA-1-US-7): as the capture pressed them (sp3), the up special on the back diagonal,
            // the down special down and a little back; the side special's stick is already toward the reversed facing.
            GroundMove::SpecialHi if p.brev => pad_xy(SPECIAL, lr * REV_DIAG, REV_DIAG),
            GroundMove::SpecialLw if p.brev => pad_xy(SPECIAL, lr * REV_DOWN_X, -STICK),
            GroundMove::SpecialHi => pad_xy(SPECIAL, 0, STICK),
            GroundMove::SpecialLw => pad_xy(SPECIAL, 0, -STICK),
        }
    } else if p.brev && on > press_on && on <= press_on + training_mod_partner::plan::REV_HOLD {
        // A reversed special: the stick toward its reversed facing for `REV_HOLD` frames after the press.
        pad(NEUTRAL, lr * STICK)
    } else if hit.mv.angle() != 0 && on > press_on && on <= press_on + r.attack.boxes.iter().map(|b| b.frame).min().unwrap_or(0) {
        let (x, y) = if hit.mv.kind() == training_mod_partner::plan::GroundKind::Tilt { ANGLED_TILT_XY } else { ANGLED_SMASH_XY };
        pad_xy(NEUTRAL, lr * x, hit.mv.angle() * y)
    } else if hit.string && on > press_on && jab_string_press(boma, r) {
        // The jab string's next part (follow-through, `kit::JabString::press_on`).
        pad(ATTACK, 0)
    } else if lead > 0 && !p.turn_run && on + lead >= press_on && on < press_on {
        // The down tilt's crouch (not out of the run's turnaround: the stick is flicked there, and the capture's down tilt pressed on
        // the turnaround's frame 2 came out with no crouch first).
        pad_xy(NEUTRAL, 0, -GROUND_TILT_Y)
    } else {
        pad(NEUTRAL, stick_x)
    };
    publish(input, None, r, now);
    None
}

/// Whether to press for the jab string's next part now: once per part, when the part's own frame (its motion's, which stops in
/// hitstop as the plan's clock doesn't: pressed by the plan's clock, Captain Falcon's jab 3 never came out on the PC lane, ft1,
/// 2026-11-22) reaches its window (`kit::JabString::press_on`).
fn jab_string_press(boma: *mut BattleObjectModuleAccessor, r: &mut Rep) -> bool {
    let Some(s) = &partner_kit().jab_string else { return false };
    let motion = unsafe { MotionModule::motion_kind(boma) };
    let part = if motion == hash40("attack_11") { 1 } else if motion == hash40("attack_12") { 2 } else { return false };
    let Some(w) = s.windows.iter().find(|w| w.part == part) else { return false };
    let frame = unsafe { MotionModule::frame(boma) } as u32 + 1;
    if frame < training_mod_partner::kit::JabString::press_on(w) {
        return false;
    }
    // Tapped once, and again every `JAB_STRING_RETAP` frames while the part hasn't changed (one press didn't always take: Mario's
    // jab 3 came out in 1 of 6 reps on the PC lane, ft2; a tap every other frame put a second one into Captain Falcon's jab 2,
    // which brought out the rapid jab, ft3, 2026-11-22).
    let since = if r.string_pressed == part { r.string_last_tap.wrapping_add(1) } else { JAB_STRING_RETAP };
    r.string_pressed = part;
    r.string_last_tap = since;
    if since >= JAB_STRING_RETAP {
        r.string_last_tap = 0;
        r.string_taps.push((part, frame));
        true
    } else {
        false
    }
}

fn is_catching(status: i32) -> bool {
    status == *FIGHTER_STATUS_KIND_CATCH || status == *FIGHTER_STATUS_KIND_CATCH_DASH || status == *FIGHTER_STATUS_KIND_CATCH_TURN
}

/// The target held by a command grab special (TAIGA-1-US-7): the status its CATCH boxes put it in (Falcon Dive's CLUNG_CAPTAIN,
/// Bowser's Flying Slam's KOOPA_DIVED, Flame Choke's CATCHED_GANON and its air forms, Dark Dive's CLUNG_GANON) or a grab's.
fn is_held_target(status: i32) -> bool {
    [
        *FIGHTER_STATUS_KIND_CLUNG_CAPTAIN,
        *FIGHTER_STATUS_KIND_KOOPA_DIVED,
        *FIGHTER_STATUS_KIND_CATCHED_GANON,
        *FIGHTER_STATUS_KIND_CATCHED_AIR_GANON,
        *FIGHTER_STATUS_KIND_CATCHED_AIR_FALL_GANON,
        *FIGHTER_STATUS_KIND_CLUNG_GANON,
        *FIGHTER_STATUS_KIND_CAPTURE_PULLED,
        *FIGHTER_STATUS_KIND_CAPTURE_WAIT,
        *FIGHTER_STATUS_KIND_CAPTURE_DAMAGE,
    ]
    .contains(&status)
}

fn is_holding(status: i32) -> bool {
    status == *FIGHTER_STATUS_KIND_CATCH_PULL
        || status == *FIGHTER_STATUS_KIND_CATCH_DASH_PULL
        || status == *FIGHTER_STATUS_KIND_CATCH_WAIT
        || status == *FIGHTER_STATUS_KIND_CATCH_ATTACK
}

/// The status a ground move's attack starts in: the first attack status `ground_frame` sees (`Rep::ground_status`). The sweep's
/// hit reps (3,059, 2026-11-20): dash attack 41, forward tilt 42, up tilt 43, down tilt 44, forward smash 45, down smash 48, up
/// smash 51, each move only its own.
fn ground_move_status(mv: GroundMove) -> i32 {
    match mv {
        GroundMove::Jab => *FIGHTER_STATUS_KIND_ATTACK,
        GroundMove::DashAttack => *FIGHTER_STATUS_KIND_ATTACK_DASH,
        GroundMove::Ftilt => *FIGHTER_STATUS_KIND_ATTACK_S3,
        GroundMove::Utilt => *FIGHTER_STATUS_KIND_ATTACK_HI3,
        GroundMove::Dtilt => *FIGHTER_STATUS_KIND_ATTACK_LW3,
        GroundMove::Fsmash | GroundMove::FsmashHi | GroundMove::FsmashLw => *FIGHTER_STATUS_KIND_ATTACK_S4_START,
        GroundMove::Usmash => *FIGHTER_STATUS_KIND_ATTACK_HI4_START,
        GroundMove::Dsmash => *FIGHTER_STATUS_KIND_ATTACK_LW4_START,
        GroundMove::FtiltHi | GroundMove::FtiltLw => *FIGHTER_STATUS_KIND_ATTACK_S3,
        GroundMove::Grab => *FIGHTER_STATUS_KIND_CATCH,
        GroundMove::DashGrab => *FIGHTER_STATUS_KIND_CATCH_DASH,
        GroundMove::PivotGrab => *FIGHTER_STATUS_KIND_CATCH_TURN,
        // A special's first status is the common one; many fighters move on to their own statuses after it.
        GroundMove::SpecialN => *FIGHTER_STATUS_KIND_SPECIAL_N,
        GroundMove::SpecialS => *FIGHTER_STATUS_KIND_SPECIAL_S,
        GroundMove::SpecialHi => *FIGHTER_STATUS_KIND_SPECIAL_HI,
        GroundMove::SpecialLw => *FIGHTER_STATUS_KIND_SPECIAL_LW,
    }
}

/// The motion a forward tilt or smash should come out in, by its angle (the others: none checked). A fighter whose move doesn't
/// angle has no angled boxes, so it's never planned angled.
fn ground_move_motion(mv: GroundMove) -> Option<u64> {
    Some(hash40(match mv {
        GroundMove::Ftilt => "attack_s3_s",
        GroundMove::FtiltHi => "attack_s3_hi",
        GroundMove::FtiltLw => "attack_s3_lw",
        GroundMove::Fsmash => "attack_s4_s",
        GroundMove::FsmashHi => "attack_s4_hi",
        GroundMove::FsmashLw => "attack_s4_lw",
        _ => return None,
    }))
}

/// The angled motion's name for the REP line (`ground_motion`): s, hi, lw, or the hash for another.
fn ground_motion_name(motion: u64) -> String {
    for (name, word) in [("attack_s3_s", "s3_s"), ("attack_s3_hi", "s3_hi"), ("attack_s3_lw", "s3_lw"), ("attack_s4_s", "s4_s"),
        ("attack_s4_hi", "s4_hi"), ("attack_s4_lw", "s4_lw")] {
        if motion == hash40(name) {
            return word.to_string();
        }
    }
    if motion == 0 { "-".to_string() } else { format!("{motion:#x}") }
}

/// How a ground return ended: as an aerial's (`outcome`), by the damage it dealt and, for a split hit, the way the target went.
/// Another attack than the planned one (a dash attack for a forward smash) is `wrong_move`, not a hit: a move with one damage
/// tier takes any damage (`wanted_from` 0, `wanted_below` MAX), so the damage alone can't tell (the same review).
/// The damage dealt is the fresh move's (`kit::FRESH_DAMAGE`, 1.05): the range is in the boxes' own damage, so it's compared
/// divided by that (a Codex audit, 2026-11-20: Donkey Kong's 17% down smash box dealt 17.85 against its range 0 to 17.5, 13 of
/// the sweep's wrong_hitbox reps a hit). A ground hit's range, unlike an aerial's, isn't chosen to keep dealt damage inside it.
fn ground_outcome(r: &mut Rep, hit: GroundHit) -> (&'static str, String) {
    let reacted = match (r.first_input, r.stimulus_frame()) {
        (Some(input), Some(s)) => format!(" (+{}f)", input as i64 - s as i64),
        _ => String::new(),
    };
    // A grab return: the grab took the target, and threw the way Throw Direction asked (TAIGA-1-US-46): the throw itself, or for
    // Smart toward you (`Rep::throw_dir` against where you are).
    if matches!(hit.mv, GroundMove::Grab | GroundMove::DashGrab | GroundMove::PivotGrab) {
        let wrong = r.ground_status >= 0 && r.ground_status != ground_move_status(hit.mv);
        // Grab's facing (TAIGA-1-US-9), when one was asked for: how it held the target, for the notice and the check.
        let facing = match r.grab_faced {
            1 => " facing you",
            -1 => " facing away",
            _ => "",
        };
        // The grab as the notice tells it: "Pivot grab", not the kit's "pivot_grab" (the user, 2026-11-25, TAIGA-1-US-9).
        let title = ground_move_title(hit.mv);
        let named = format!("{}{}", title[..1].to_uppercase(), &title[1..]);
        return match r.grabbed {
            _ if wrong => ("wrong_move", format!("Wrong move: status {} came out, not the {}", r.ground_status, title)),
            None if r.hit.is_some() => ("wrong_hitbox", "Hit, not grabbed".to_string()),
            None => ("out_of_reach", "Missed: the grab didn't take".to_string()),
            Some(_) if r.grab_want != 0 && r.grab_faced != r.grab_want => {
                ("wrong_facing", format!("Grabbed{facing}, not {}", if r.grab_want > 0 { "facing you" } else { "facing away" }))
            }
            Some(_) if r.thrown == PartnerThrow::empty() => ("no_throw", "Grabbed, no throw".to_string()),
            Some(_) if r.throw_want != PartnerThrow::SMART => {
                if r.thrown == r.throw_want {
                    ("hit", format!("{named}{facing}, {} throw{}", throw_name(r.thrown), reacted))
                } else {
                    ("wrong_throw", format!("Threw {}, not {}", throw_name(r.thrown), throw_name(r.throw_want)))
                }
            }
            Some(_) if r.throw_dir == 0 => ("wrong_way", format!("Threw {}, not toward you", throw_name(r.thrown))),
            Some(_) => {
                if r.throw_dir == r.throw_toward {
                    ("hit", format!("{named}{facing}, thrown toward you{}", reacted))
                } else {
                    ("wrong_way", "Thrown away from you".to_string())
                }
            }
        };
    }
    let sent_y = r.hit_sent.map(|(_, y)| y).or(r.sent_y);
    // A split hit (its boxes of one damage told apart by angle, `kit::ANGLE_APART`): the launch read in the hitlag is nearer
    // another box's angle than any of its own. Unread, by the way it went up or down.
    let wrong_way_sent = hit.split
        && match r.hit_sent {
            Some((sx, sy)) if sx != 0.0 || sy != 0.0 => {
                // Its angle above level, and the side of the facing it went to.
                let read = sy.atan2(sx.abs()).to_degrees();
                let side = if sx * r.taken_lr >= 0.0 { 1 } else { -1 };
                let kit = partner_kit();
                let near = |own: bool| {
                    kit.ground_boxes
                        .iter()
                        .filter(|b| b.mv == hit.mv && b.hits_air() && !b.holds())
                        .filter(|b| r.attack.chosen.binary_search(&(b.hitbox.frame, b.hitbox.id)).is_ok() == own)
                        .filter(|b| b.hitbox.damage >= hit.damage.0 && b.hitbox.damage <= hit.damage.1)
                        .filter_map(|b| {
                            let e = b.elevation()?;
                            Some(if b.side().map_or(false, |s| s != side) { f32::MAX } else { (e - read).abs() })
                        })
                        .fold(f32::MAX, f32::min)
                };
                near(false) < near(true)
            }
            _ => sent_y.map_or(false, |sy| (sy < 0.0) != (hit.sends == Sends::Down)),
        };
    let wrong_move = r.ground_status >= 0 && r.ground_status != ground_move_status(hit.mv);
    // The forward tilt or smash at another angle than planned (the stick read otherwise).
    let wrong_angle = r.ground_motion != 0 && ground_move_motion(hit.mv).map_or(false, |m| m != r.ground_motion);
    let (result, message) = if let Some((_, dealt)) = r.hit {
        if wrong_move {
            ("wrong_move", format!("Wrong move: status {} came out, not the {}", r.ground_status, hit.mv.name()))
        } else if wrong_angle {
            ("wrong_move", format!("Wrong angle: {} came out, not the {}", ground_motion_name(r.ground_motion), hit.mv.name()))
        } else if (if r.choice.is_empty() {
            // Within a hundredth: Mario's jab 3 (4%) dealt 4.2 fresh, which divides back to 4 or a hair under it (the jab string's
            // first PC-lane run, ft3, 2026-11-22: 2 of 4 jab 3 hits counted another box).
            dealt / FRESH_DAMAGE < r.attack.wanted_from - DEALT_WITHIN || dealt / FRESH_DAMAGE >= r.attack.wanted_below - DEALT_WITHIN
        } else {
            chosen_landed(&r.choice, dealt, false, r.hit.and_then(|(frame, _)| hit_attack_frame(r, frame)), r.multi_hits).is_none()
        }) || wrong_way_sent
        {
            ("wrong_hitbox", format!("Wrong hitbox: another box of the {}", hit.mv.name()))
        } else {
            let way = match hit.sends {
                Sends::Up | Sends::Down => match sent_y {
                    Some(sy) if sy > 0.0 => ", up",
                    Some(_) => ", down",
                    None => "",
                },
                _ => match r.sent_x.map(|sx| (sx > 0.0) == (r.p1_x > r.target_x)) {
                    Some(true) => ", toward you",
                    Some(false) => ", away from you",
                    None => "",
                },
            };
            ("hit", format!("{}{}{}", hit.mv.name(), way, reacted))
        }
    } else if r.multi_hits > 0 {
        ("multi_only", format!("Missed: only {} of the multi-hit", r.multi_hits))
    } else if landed_first(r) {
        ("target_landed", "Missed: the target landed".to_string())
    } else {
        ("out_of_reach", "Missed: out of reach".to_string())
    };
    r.result = result;
    (result, message)
}

/// The return with a special (the Return Move row's Din's Fire or Phantom Slash), from standing: planned once, when the launch is
/// final and the reaction time has passed (`training_mod_partner::specials`), turning around first if it faces away from you (both
/// send the way it faces), then its inputs as planned. The hit is whatever the target takes after the press (`on_opponent_frame`).
unsafe fn special_frame(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, lr: f32) -> Option<(&'static str, String)> {
    let special = r.special?;
    if r.special_plan.is_none() {
        let gate = r.gate().unwrap_or(now);
        let gate_open = r.gate().map_or(false, |g| now + 1 >= g);
        // Din's Fire and the Phantom send the way she faces: facing away from you, she turns first. Farore's Wind and Nayru's Love send
        // away from her, whichever way she faces.
        let away = matches!(special, Special::DinsFire | Special::Phantom) && (r.p1_x - x) * lr <= 0.0;
        let turn = if away { frames_to_turn(Start::Ground, StatusModule::status_kind(boma)) } else { 0 };
        if r.planning && r.launch_final.is_some() && (!away || now + 1 >= gate) {
            let earliest = if away { turn + 1 } else { gate.saturating_sub(now).max(1) };
            if special == Special::FaroresWind {
                let ground_y = PostureModule::pos_y(boma);
                r.floor = floor_span(boma, x, ground_y);
            }
            let facing = if away { -lr } else { lr };
            let y = PostureModule::pos_y(boma);
            let start = Instant::now();
            let tick = system_tick();
            let planned = {
                let target = r.target_from(now);
                // The hits chosen on its Special's page (TAIGA-1-US-41), any if none.
                with_wanted(special_mask(special), || match special {
                    Special::DinsFire => plan_dins(x, y, facing, &target, earliest),
                    Special::Phantom => plan_phantom(x, y, facing, &target, earliest),
                    Special::FaroresWind => plan_farores(x, y, facing, &target, earliest, r.floor),
                    Special::NayrusLove => plan_nayru(x, y, facing, &target, earliest),
                })
            };
            r.plan_us = us_since(start);
            r.plan_tick = tick;
            if let Some(p) = planned {
                r.special_plan = Some(p.plan);
                r.plan_miss = p.miss;
                r.plan_frame = now;
                r.taken_lr = facing;
                r.turn_frames = turn;
                r.turn_stick = if turn > 0 { facing.signum() as i8 * TURN_STICK } else { 0 };
                r.start_x = x;
            }
        }
        if r.special_plan.is_none() {
            let stimulus = r.stimulus_frame();
            let waited = |since: Option<u32>, frames: u32| since.map_or(false, |s| now.wrapping_sub(s) > frames);
            if gate_open && !r.planning {
                return end(r, "unplanned", "Missed (planning off)");
            }
            if gate_open && r.contact.is_none() && waited(stimulus, NO_PASS_FRAMES) {
                r.blind = true;
                return end(r, "no_pass", "No pass landed");
            }
            if gate_open && waited(r.contact, NO_LAUNCH_FRAMES) {
                return end(r, "too_late", "Missed: too late (no launch)");
            }
            if stimulus.is_none() && r.began.map_or(false, |b| now.wrapping_sub(b) > NO_STIMULUS_FRAMES) {
                return end(r, "no_pass", "No pass landed");
            }
            publish(pad(NEUTRAL, 0), None, r, now);
            return None;
        }
    }
    let Some(p) = r.special_plan else { return None };
    // What's published now is applied on this offset of the plan.
    let on = (now + 1).wrapping_sub(r.plan_frame);
    if on > last_box_on(&p) + ATTACK_DONE_AFTER {
        partner::publish(MappedInputs::empty(), None);
        return Some(outcome(r));
    }
    if is_in_hitstun(boma) {
        return end(r, "interrupted", "Interrupted");
    }
    let forward = r.taken_lr.signum() as i8 * STICK;
    let input = if on < p.press_on {
        pad(NEUTRAL, if now < r.plan_frame + r.turn_frames { r.turn_stick } else { 0 })
    } else {
        match p.special {
            // Pressed with the stick forward, held (steering it up or down) until the let-go.
            Special::DinsFire if on == p.press_on => pad_xy(SPECIAL, forward, 0),
            Special::DinsFire if on < p.second_on => pad_xy(SPECIAL, 0, p.steer * STICK),
            // Pressed with the stick down; pressed again for one frame to send the Phantom.
            Special::Phantom if on == p.press_on => pad_xy(SPECIAL, 0, -STICK),
            Special::Phantom if p.second_on > 0 && on == p.second_on => pad_xy(SPECIAL, 0, 0),
            // Pressed with the stick up; then the stick the warp goes by, held past the warp's start.
            Special::FaroresWind if on == p.press_on => pad_xy(SPECIAL, 0, STICK),
            Special::FaroresWind if on <= p.press_on + FW_STICK_UNTIL => pad_xy(NEUTRAL, p.stick.0, p.stick.1),
            Special::NayrusLove if on == p.press_on => pad_xy(SPECIAL, 0, 0),
            _ => pad(NEUTRAL, 0),
        }
    };
    if on == p.press_on {
        r.attack_frame = Some(now + 1);
    }
    publish(input, None, r, now);
    None
}

/// How far the floor runs either side of `x` at height `y`, for Farore's Wind's reappear: a ray down through `y` every `FLOOR_STEP`
/// units out to `FLOOR_REACH`, stopping at the first that meets no floor.
unsafe fn floor_span(boma: &mut BattleObjectModuleAccessor, x: f32, y: f32) -> (f32, f32) {
    let mut floor_at = |px: f32| {
        matches!(flight::ground(boma, Point { x: px, y: y + FLOOR_PROBE }, Point { x: px, y: y - FLOOR_PROBE }), Some(Contact::Floor))
    };
    let (mut lo, mut hi) = (x, x);
    while lo - FLOOR_STEP >= x - FLOOR_REACH && floor_at(lo - FLOOR_STEP) {
        lo -= FLOOR_STEP;
    }
    while hi + FLOOR_STEP <= x + FLOOR_REACH && floor_at(hi + FLOOR_STEP) {
        hi += FLOOR_STEP;
    }
    (lo, hi)
}

/// How a rep with a special ended: which of its hits landed (by the damage it did) and which way the target went, or why not.
fn special_outcome(r: &mut Rep, p: SpecialPlan) -> (&'static str, String) {
    let reacted = match (r.first_input, r.stimulus_frame()) {
        (Some(input), Some(s)) => format!(" (+{}f)", input as i64 - s as i64),
        _ => String::new(),
    };
    let (result, message) = if let Some((_, dealt)) = r.hit {
        // Its launch once read; if not, where it went since the hit.
        let moved = r.target_x - r.hit_target_x;
        let sent = r.sent_x.or(if moved.abs() > 1.0 { Some(moved) } else { None });
        let way = match sent.map(|sx| (sx > 0.0) == (r.p1_x > r.hit_target_x)) {
            Some(true) => ", toward you",
            Some(false) => ", away from you",
            None => "",
        };
        ("hit", format!("{}{}{}", hit_name(&p, dealt).1, way, reacted))
    } else if r.multi_hits > 0 {
        ("multi_only", format!("Missed: only {} of the multi-hit", r.multi_hits))
    } else if let Some(miss) = r.plan_miss {
        miss_message(miss, &r.chosen)
    } else if r.target_landed_at.map_or(false, |l| l <= r.plan_frame + last_box_on(&p)) {
        ("target_landed", "Missed: the target landed".to_string())
    } else {
        ("out_of_reach", "Missed: out of reach".to_string())
    };
    r.result = result;
    (result, message)
}
