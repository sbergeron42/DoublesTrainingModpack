//! The throw feeder: the partner grabs the opponent, pummels a chosen number of times and throws, so you can practise the
//! followup. Then the scene resets and it goes again. The Partner menu tab sets it up.
//!
//! Return (`returns.rs`) runs in the same reps: you hit the opponent and the partner hits it back to you. Since TAIGA-1-US-11
//! the two are rows of their own, Grab on Reset and Return, and both may be on: the rep starts with the grab and throw, and the
//! return follows your followup. This file handles the reps for both. Return's At The Hit has no reps: the partner plays as a
//! CPU, nothing resets, and each exchange starts at your hit; with Grab on Reset on too, each load starts with the grab and
//! throw, played by the mod, and the watch begins as it throws.
//!
//! A rep's throw and pummels are rolled once, when it begins. Inputs go through the partner's channel like any other: published
//! in a fighter hook on frame N, written by the control call on frame N + 1.
//!
//! Each frame P1's fighter hook runs first, then each CPU's control call and fighter hook. The CPUs go in entry order until their
//! AI is on; then the order changes from frame to frame (Switch, 13.0.5: Zelda before Mario on 28% and 63% of frames in two runs).
//! So what happens here follows that order: `on_frame` first, then `on_target_frame` and `on_partner_frame` as those fighters come up.

use core::sync::atomic::{AtomicBool, AtomicI32, AtomicU32, AtomicU8, Ordering::Relaxed};

use smash::app::{lua_bind::*, BattleObjectModuleAccessor};
use smash::hash40;
use smash::lib::lua_const::*;
use training_mod_sync::*;

use crate::common::consts::*;
use crate::common::input::{Buttons, MappedInputs};
use crate::common::menu::QUICK_MENU_ACTIVE;
use crate::common::{is_airborne, is_dead, is_in_clatter, is_in_hitstun, is_in_tech, is_ready_go, try_get_module_accessor, MENU};
use crate::training::partner::vector::GameVector;
use crate::training::partner::{self, arrange, rep, returns, sequence};
use crate::training::ui::menu::VANILLA_MENU_ACTIVE;
use crate::training::ui::notifications;
use crate::training::{doubles, frame_counter, save_states};

const NONE: i32 = -1;
const HEADER: &str = "Partner";
const NOTICE_FRAMES: u32 = 120;
const WAITING_NOTICE_FRAMES: u32 = 300;
const UNUSABLE_NOTICE_AFTER_FRAMES: u32 = 30;
const GONE_AFTER_FRAMES: u32 = 60;

const NEUTRAL: Buttons = Buttons::FLICK_JUMP;
// What a controller's grab button produces, read from P1's mapped inputs. Catch alone comes out as a jab.
const GRAB: Buttons = Buttons::from_bits_truncate(Buttons::FLICK_JUMP.bits() | Buttons::GUARD.bits() | Buttons::CATCH.bits());
const ATTACK: Buttons =
    Buttons::from_bits_truncate(Buttons::FLICK_JUMP.bits() | Buttons::ATTACK.bits() | Buttons::ATTACK_RAW.bits());
const STICK: i8 = 127;

// A press is one frame, and a fresh press needs a gap: the game reads a held button once.
const PRESS_GAP_FRAMES: u32 = 8;
const GRAB_TIMEOUT_FRAMES: u32 = 240;
const THROW_TIMEOUT_FRAMES: u32 = 60;
// The followup is over once the target has been free this long.
const FOLLOWUP_FREE_FRAMES: u32 = 20;
const FOLLOWUP_MAX_FRAMES: u32 = 420;
// Long enough to read the notice before the scene resets.
const AFTER_NOTICE_FRAMES: u32 = 45;
// The clatter time is what runs out to end a grab. Under Never it stays at least this high.
const CLATTER_KEEP: f32 = 30.0;

// Throw Side and Free Random put the target this far in front of the partner. A grab reaches further than this (Switch: Zelda).
const PLACED_GAP: f32 = 8.0;
const FREE_RANDOM_RANGE: f32 = 20.0;
// For Return, Free Random moves the partner up to this far from where it was saved.
const RETURN_RANDOM_RANGE: f32 = 10.0;
const GROUND_SEARCH_UNITS: i32 = 60;
// The two push each other apart, so right at an edge the outer one goes over: 11 reps in 13, 1 unit from it on the Switch.
const EDGE_MARGIN: f32 = 6.0;

#[derive(Clone, Copy, PartialEq, Debug)]
#[repr(u8)]
enum Phase {
    Off = 0,
    Waiting = 1, // a Save State or Load State starts the next rep
    Between = 2, // the next rep starts when the pause is over
    Reset = 3,
    Grab = 4,
    Hold = 5,
    Throw = 6,
    Followup = 7,
    Return = 8, // the Return mode's rep, played by `returns`
    Watch = 9,  // At The Hit: the partner is a CPU until `returns` takes it, and is given back after
}

static PHASE: AtomicU8 = AtomicU8::new(Phase::Off as u8);
static PHASE_START: AtomicU32 = AtomicU32::new(0);
static PAUSE_UNTIL: AtomicU32 = AtomicU32::new(0);
static PARTNER: AtomicI32 = AtomicI32::new(NONE);
static TARGET: AtomicI32 = AtomicI32::new(NONE);
static WATCHING: AtomicBool = AtomicBool::new(false);
static LAST_OPPONENT_FRAME: [AtomicU32; 4] =
    [AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX), AtomicU32::new(u32::MAX)];
static THROW: RwLock<PartnerThrow> = RwLock::new(PartnerThrow::FORWARD);
static SMART_USED: AtomicBool = AtomicBool::new(false);
static P1_X: AtomicU32 = AtomicU32::new(0);
static PUMMELS_WANTED: AtomicU32 = AtomicU32::new(0);
static PUMMELS_DONE: AtomicU32 = AtomicU32::new(0);
static GRAB_SEEN: AtomicBool = AtomicBool::new(false);
static LAST_PRESS: AtomicU32 = AtomicU32::new(0);
static PLACED: AtomicBool = AtomicBool::new(false);
static PAIR_PLACED: AtomicBool = AtomicBool::new(false);
static THROW_MOTION: AtomicU32 = AtomicU32::new(0);
static TARGET_FREE: AtomicU32 = AtomicU32::new(0);
/// An exchange goes on past a landed return (TAIGA-1-US-24): the opponent that return hit, whose free frames end the exchange
/// (`CONTINUED_FREE_FRAMES`) if no pass of yours comes first. NONE: no exchange going on.
static CONTINUED_TARGET: AtomicI32 = AtomicI32::new(NONE);
/// How long the opponent may be on the ground and in control (`target_is_busy`: not in the air, in hitstun, a tech or a knockdown) in
/// an exchange that goes on before it's over with no pass: a dropped combo ends in under a second, not on the return's 4 s limit.
const CONTINUED_FREE_FRAMES: u32 = 45;
static TARGET_DEAD: AtomicBool = AtomicBool::new(false);
static ARRANGING: AtomicBool = AtomicBool::new(false);
static SAVES_SEEN: AtomicU32 = AtomicU32::new(0);
static UNUSABLE_FRAMES: AtomicU32 = AtomicU32::new(0);
static UNUSABLE_ENTRY: AtomicI32 = AtomicI32::new(NONE);
static GONE_FRAMES: AtomicU32 = AtomicU32::new(0);
static LAST_STATUS: AtomicI32 = AtomicI32::new(NONE);
static LAST_FRAME: AtomicU32 = AtomicU32::new(u32::MAX);
static LAST_PARTNER_FRAME: AtomicU32 = AtomicU32::new(u32::MAX);
static LAST_TARGET_FRAME: AtomicU32 = AtomicU32::new(u32::MAX);
static REPS_FINISHED: AtomicU32 = AtomicU32::new(0);
// The Return and Grab on Reset rows as this rep started.
static RETURNING: AtomicBool = AtomicBool::new(false);
static FEEDING: AtomicBool = AtomicBool::new(false);
// Whether `returns` is running in this rep: from its start without Grab on Reset, from the throw with it.
static RETURN_LIVE: AtomicBool = AtomicBool::new(false);

/// Each rep starts with the partner's grab, pummels and throw: the Drill's Feed (TAIGA-1-US-50; the Grab on Reset row before,
/// TAIGA-1-US-11).
fn grab_on_reset() -> bool {
    read_with(&MENU, |m| m.partner_drill).feeds()
}

/// The partner returns what you hit: the Drill's Return (TAIGA-1-US-50; the Return row before, TAIGA-1-US-11).
fn return_on() -> bool {
    read_with(&MENU, |m| m.partner_drill).returns()
}

/// Where each rep starts, as the Positioning row said before TAIGA-1-US-50: Start Position's Random is Free Random, else Line Up's
/// Throw Toward You is Throw Side, else Saved.
fn positioning() -> PartnerPositioning {
    let (line_up, start) = read_with(&MENU, |m| (m.partner_line_up, m.partner_start_position));
    if start == PartnerStartPosition::RANDOM {
        PartnerPositioning::FREE_RANDOM
    } else if line_up == PartnerLineUp::TOWARD_YOU {
        PartnerPositioning::THROW_SIDE
    } else {
        PartnerPositioning::SAVED
    }
}

/// How many reps have ended.
pub fn reps_finished() -> u32 {
    REPS_FINISHED.load(Relaxed)
}

/// Whether the feeder is playing a CPU.
pub fn active() -> bool {
    PARTNER.load(Relaxed) != NONE
}

fn phase() -> Phase {
    match PHASE.load(Relaxed) {
        1 => Phase::Waiting,
        2 => Phase::Between,
        3 => Phase::Reset,
        4 => Phase::Grab,
        5 => Phase::Hold,
        6 => Phase::Throw,
        7 => Phase::Followup,
        8 => Phase::Return,
        9 => Phase::Watch,
        _ => Phase::Off,
    }
}

fn set_phase(phase: Phase) {
    PHASE.store(phase as u8, Relaxed);
    PHASE_START.store(frame_counter::ingame_frames(), Relaxed);
}

fn in_phase_frames() -> u32 {
    frame_counter::ingame_frames().wrapping_sub(PHASE_START.load(Relaxed))
}

fn notice(message: &str, frames: u32) {
    notifications::clear_notification(HEADER);
    notifications::notification(HEADER.to_string(), message.to_string(), frames);
}

fn pad(buttons: Buttons, stick_x: i8, stick_y: i8) -> MappedInputs {
    let mut input = MappedInputs::empty();
    input.buttons = buttons;
    input.lstick_x = stick_x;
    input.lstick_y = stick_y;
    input
}

fn publish(input: MappedInputs) {
    partner::publish(input, None);
}

fn accessor(entry: i32) -> Option<*mut BattleObjectModuleAccessor> {
    let fighter_id = match entry {
        0 => FighterId::Player,
        1 => FighterId::CPU,
        2 => FighterId::CPU2,
        3 => FighterId::CPU3,
        _ => return None,
    };
    try_get_module_accessor(fighter_id)
}

/// Whether the selected slot was saved with the fighters in this match. If it wasn't, it's nothing to drill from.
unsafe fn slot_fits_match() -> bool {
    (0..4).filter(|e| save_states::entry_is_active(*e)).all(|e| {
        accessor(e).map_or(false, |boma| smash::app::utility::get_kind(&mut *boma) == save_states::saved_spot(e).fighter_kind)
    })
}

/// Whether Return's At The Hit is on. It needs no save states: nothing resets.
fn at_the_hit() -> bool {
    return_on() && read_with(&MENU, |m| m.partner_takeover) == PartnerTakeover::AT_THE_HIT
}

fn usable_partner(entry: i32) -> bool {
    save_states::entry_is_active(entry) && !doubles::is_human_entry(entry) && doubles::are_teammates(0, entry)
}

/// The CPUs on your team now (entries 1 to 3), for Auto (TAIGA-1-US-50).
pub fn cpu_teammates() -> Vec<i32> {
    (1..4).filter(|&e| usable_partner(e)).collect()
}

/// The CPU Auto plays: the one CPU on your team. None with none, or with two or more (then a slot has to be picked).
pub fn auto_entry() -> Option<i32> {
    match cpu_teammates().as_slice() {
        [one] => Some(*one),
        _ => None,
    }
}

/// The CPU the menu row asks for, once it can be played.
unsafe fn wanted_partner() -> i32 {
    let row = read_with(&MENU, |m| m.partner_slot);
    if row == PartnerFighter::OFF {
        UNUSABLE_FRAMES.store(0, Relaxed);
        return NONE;
    }
    if !doubles::is_team_mode() || !is_ready_go() {
        UNUSABLE_FRAMES.store(0, Relaxed);
        return NONE;
    }
    // Auto: the one CPU on your team (TAIGA-1-US-50). A partner already playing stays while it's still the only one.
    let entry = match row.into_entry() {
        Some(entry) => entry,
        None => match auto_entry() {
            Some(entry) => entry,
            None => {
                let playing = PARTNER.load(Relaxed);
                if playing != NONE && cpu_teammates().contains(&playing) {
                    return playing;
                }
                if UNUSABLE_FRAMES.fetch_add(1, Relaxed) == UNUSABLE_NOTICE_AFTER_FRAMES {
                    let message = if cpu_teammates().is_empty() {
                        "Auto: no CPU on your team"
                    } else {
                        "Auto: two CPUs on your team, pick P2 to P4"
                    };
                    notice(message, NOTICE_FRAMES * 2);
                }
                return NONE;
            }
        },
    };
    let states_on = read_with(&MENU, |m| m.save_state_enable) == OnOff::ON || at_the_hit();
    // A partner that's already playing only stops if it's left the match: No. of CPUs was lowered, say.
    if states_on && PARTNER.load(Relaxed) == entry {
        if save_states::entry_is_active(entry) {
            GONE_FRAMES.store(0, Relaxed);
            return entry;
        }
        if GONE_FRAMES.fetch_add(1, Relaxed) < GONE_AFTER_FRAMES {
            return entry;
        }
    }
    GONE_FRAMES.store(0, Relaxed);
    if states_on && usable_partner(entry) {
        UNUSABLE_FRAMES.store(0, Relaxed);
        return entry;
    }
    // Another unusable choice gets its own notice, or going from P2 to P4 would look like nothing happening.
    if UNUSABLE_ENTRY.swap(entry, Relaxed) != entry {
        UNUSABLE_FRAMES.store(0, Relaxed);
    }
    if UNUSABLE_FRAMES.fetch_add(1, Relaxed) == UNUSABLE_NOTICE_AFTER_FRAMES {
        if states_on {
            notice(&format!("P{} isn't a CPU on your team", entry + 1), NOTICE_FRAMES * 2);
        } else {
            notice("Needs Save States on", NOTICE_FRAMES * 2);
        }
    }
    NONE
}

fn release() {
    publish(MappedInputs::empty());
    partner::set_held(None);
    save_states::clear_placements();
}

fn wait_for_layout() {
    SAVES_SEEN.store(save_states::saves(), Relaxed);
    notice("Save or Load State to start", WAITING_NOTICE_FRAMES);
    set_phase(Phase::Waiting);
}

/// Ends the rep that's running, if one is, because something outside it needs the fighters. The exchange is over: the next one starts
/// at Hit 1 (TAIGA-1-US-24).
fn stop_rep(reason: &'static str) {
    sequence::reset();
    CONTINUED_TARGET.store(NONE, Relaxed);
    if matches!(phase(), Phase::Reset | Phase::Grab | Phase::Hold | Phase::Throw | Phase::Followup | Phase::Return)
        || (phase() == Phase::Watch && rep::state() != rep::RepState::Idle)
    {
        log_detail();
        rep::end(reason);
        REPS_FINISHED.fetch_add(1, Relaxed);
        release();
    }
}

/// At The Hit: the partner is a CPU again, and the next pass is watched for.
fn start_watching() {
    RETURNING.store(true, Relaxed);
    FEEDING.store(false, Relaxed);
    RETURN_LIVE.store(true, Relaxed);
    TARGET.store(NONE, Relaxed);
    returns::begin();
    returns::watch(PARTNER.load(Relaxed));
    set_phase(Phase::Watch);
}

unsafe fn hand_over(next: i32, watching: bool) {
    sequence::reset();
    let previous = PARTNER.load(Relaxed);
    if previous != NONE {
        stop_rep("partner_changed");
        partner::set_owner(None);
    }
    PARTNER.store(next, Relaxed);
    WATCHING.store(watching, Relaxed);
    ARRANGING.store(false, Relaxed);
    if next == NONE {
        set_phase(Phase::Off);
        return;
    }
    if watching {
        start_watching();
        return;
    }
    partner::set_owner(Some(next));
    if slot_fits_match() {
        PAUSE_UNTIL.store(0, Relaxed);
        set_phase(Phase::Between);
    } else {
        wait_for_layout();
    }
}

/// The nearest fighter on the other team, from where the slot puts them.
unsafe fn pick_target(partner_entry: i32) -> i32 {
    let from = save_states::saved_spot(partner_entry).x;
    (0..4)
        .filter(|e| *e != partner_entry && save_states::entry_is_active(*e) && !doubles::are_teammates(*e, partner_entry))
        .map(|e| (e, (save_states::saved_spot(e).x - from).abs()))
        .min_by(|a, b| a.1.partial_cmp(&b.1).unwrap_or(core::cmp::Ordering::Equal))
        .map_or(NONE, |(e, _)| e)
}

unsafe fn start_rep(from_load: bool) {
    // Every reset is a new exchange: Hit 1 (TAIGA-1-US-24).
    sequence::reset();
    CONTINUED_TARGET.store(NONE, Relaxed);
    let partner_entry = PARTNER.load(Relaxed);
    let target = pick_target(partner_entry);
    if target == NONE {
        wait_for_layout();
        return;
    }
    TARGET.store(target, Relaxed);
    let throw = read_with(&MENU, |m| m.partner_throws).get_random();
    assign(&THROW, if throw == PartnerThrow::empty() { PartnerThrow::FORWARD } else { throw });
    PUMMELS_WANTED.store(read_with(&MENU, |m| m.partner_pummels).get_random().into_count(), Relaxed);
    PUMMELS_DONE.store(0, Relaxed);
    SMART_USED.store(false, Relaxed);
    GRAB_SEEN.store(false, Relaxed);
    LAST_PRESS.store(0, Relaxed);
    PLACED.store(false, Relaxed);
    PAIR_PLACED.store(false, Relaxed);
    THROW_MOTION.store(0, Relaxed);
    TARGET_FREE.store(0, Relaxed);
    TARGET_DEAD.store(false, Relaxed);
    let (feeding, returning) = (grab_on_reset(), return_on());
    RETURNING.store(returning, Relaxed);
    FEEDING.store(feeding, Relaxed);
    // With Grab on Reset the return starts at the throw (`return_after_throw`).
    RETURN_LIVE.store(returning && !feeding, Relaxed);
    if returning && !feeding {
        returns::begin();
    }
    // Whole Drill: the partner is the mod's for every rep. It was taken only when chosen (`hand_over`), so a return that let it go
    // (a ground return's AI let go, or taking it with no entry) left it to its AI for every rep after (MORTALITY, 2026-11-22).
    // At The Hit, the mod plays its grab and throw (Grab on Reset), then gives it back.
    if !WATCHING.load(Relaxed) || feeding {
        partner::set_owner(Some(partner_entry));
    }
    // In a return, the target is yours to hit: it isn't held. Grabbed, it's held until the throw.
    let hold_target = feeding && read_with(&MENU, |m| m.partner_target_escape) == TargetEscape::NEVER;
    partner::set_held(if hold_target { Some(target) } else { None });
    if from_load {
        rep::begin_from_load();
    } else {
        rep::begin();
    }
    set_phase(Phase::Reset);
}

unsafe fn has_ground(boma: *mut BattleObjectModuleAccessor, x: f32, y: f32) -> bool {
    // The game reads 16 bytes of each vector (see `vector`).
    let (start, along) = (GameVector::xy(x, y + 3.0), GameVector::xy(0.0, -8.0));
    GroundModule::ray_check(boma, start.as_2f(), along.as_2f(), true) != 0
}

/// A spot near `from` where the partner and a target `side` of it both have ground under them.
unsafe fn pair_spot(boma: *mut BattleObjectModuleAccessor, from: f32, y: f32, side: f32) -> Option<f32> {
    for units in 0..=GROUND_SEARCH_UNITS {
        for way in [-1.0f32, 1.0] {
            let x = from + way * side * units as f32;
            let spots = [x - side * EDGE_MARGIN, x, x + side * PLACED_GAP, x + side * (PLACED_GAP + EDGE_MARGIN)];
            if spots.iter().all(|spot| has_ground(boma, *spot, y)) {
                return Some(x);
            }
        }
    }
    None
}

/// Decides where this load puts the partner and the target. It runs before either gets to its spot.
unsafe fn place(boma: *mut BattleObjectModuleAccessor) {
    let (partner_entry, target) = (PARTNER.load(Relaxed), TARGET.load(Relaxed));
    let (me, them, you) = (save_states::saved_spot(partner_entry), save_states::saved_spot(target), save_states::saved_spot(0));
    let positioning = positioning();
    // A rep that starts with a grab is placed for the grab, whether a return follows or not.
    if RETURNING.load(Relaxed) && !FEEDING.load(Relaxed) {
        // The partner faces you, to send the opponent back your way. Free Random moves it a little, if there's ground.
        let mut x = me.x;
        if positioning == PartnerPositioning::FREE_RANDOM && me.grounded {
            let moved = me.x + get_random_float(-RETURN_RANDOM_RANGE, RETURN_RANDOM_RANGE);
            if has_ground(boma, moved, me.y) {
                x = moved;
            }
        }
        save_states::set_placement(partner_entry, x, if you.x >= x { 1.0 } else { -1.0 });
        return;
    }
    let same_ground = me.grounded && them.grounded && (me.y - them.y).abs() < 1.0;
    let toward = |x: f32| if x >= me.x { 1.0f32 } else { -1.0 };
    let (from, side) = if !same_ground {
        (me.x, None)
    } else if positioning == PartnerPositioning::THROW_SIDE {
        let side = match read(&THROW) {
            PartnerThrow::FORWARD => Some(toward(you.x)),
            PartnerThrow::BACK => Some(-toward(you.x)),
            _ => None,
        };
        (me.x, side)
    } else if positioning == PartnerPositioning::FREE_RANDOM {
        let side = if get_random_int(2) == 0 { 1.0 } else { -1.0 };
        (me.x + get_random_float(-FREE_RANDOM_RANGE, FREE_RANDOM_RANGE), Some(side))
    } else {
        (me.x, None)
    };
    if let Some(side) = side {
        if let Some(x) = pair_spot(boma, from, me.y, side) {
            save_states::set_placement(partner_entry, x, side);
            save_states::set_placement(target, x + side * PLACED_GAP, -side);
            PAIR_PLACED.store(true, Relaxed);
            return;
        }
    }
    // The fighters stay where they were saved, but a grab has to face its target.
    save_states::set_placement(partner_entry, me.x, toward(them.x));
}

fn log_detail() {
    if rep::logging() && RETURN_LIVE.load(Relaxed) {
        rep::set_detail(format!(
            "partner={} target={} pos={} {}",
            PARTNER.load(Relaxed),
            returns::target_entry(),
            match positioning() {
                PartnerPositioning::FREE_RANDOM => "free",
                PartnerPositioning::THROW_SIDE => "side",
                _ => "saved",
            },
            returns::detail()
        ));
    } else if rep::logging() {
        rep::set_detail(format!(
            "partner={} target={} throw={} smart={} want={} done={} paired={} throw_motion={:#x}",
            PARTNER.load(Relaxed),
            TARGET.load(Relaxed),
            read(&THROW),
            SMART_USED.load(Relaxed) as i32,
            PUMMELS_WANTED.load(Relaxed),
            PUMMELS_DONE.load(Relaxed),
            PAIR_PLACED.load(Relaxed) as i32,
            THROW_MOTION.load(Relaxed),
        ));
    }
}

/// The rep is over.
/// Where a release build notes each return rep (`human_log`): the rep log is a test build's only, and a test build reads the D-pad.
const HUMAN_LOG: &str = "sd:/ultimate/TrainingModpack/partner/reps_human.log";
/// It stops growing past this: the console's FTP stalls on big files.
const HUMAN_LOG_MAX: u64 = 1 << 20;

/// One line per finished return rep, in any build (the user, 2026-11-22, on MORTALITY: "none of the ground moves activate, check
/// logs", and a release build wrote none): the mode, the outcome, its message and the rep's detail (`returns::detail`).
fn human_log(result: &str, message: &str) {
    use std::io::Write;
    if !RETURN_LIVE.load(Relaxed) {
        return;
    }
    if std::fs::metadata(HUMAN_LOG).map_or(false, |m| m.len() > HUMAN_LOG_MAX) {
        return;
    }
    let mode = if at_the_hit() { "at_the_hit" } else { "whole_drill" };
    let text = format!("HUMAN f={} mode={} result={} message=\"{}\" {}\n", frame_counter::ingame_frames(), mode, result, message, returns::detail());
    if let Ok(mut f) = std::fs::OpenOptions::new().create(true).append(true).open(HUMAN_LOG) {
        let _ = f.write_all(text.as_bytes());
    }
}

fn finish(result: &'static str, message: Option<&str>) {
    human_log(result, message.unwrap_or(""));
    log_detail();
    rep::end(result);
    REPS_FINISHED.fetch_add(1, Relaxed);
    release();
    if let Some(message) = message {
        notice(message, NOTICE_FRAMES);
    }
    if read_with(&MENU, |m| m.partner_auto_reset) == OnOff::ON {
        let pause = if message.is_some() { AFTER_NOTICE_FRAMES } else { 0 };
        PAUSE_UNTIL.store(frame_counter::ingame_frames().wrapping_add(pause), Relaxed);
        set_phase(Phase::Between);
    } else {
        SAVES_SEEN.store(save_states::saves(), Relaxed);
        set_phase(Phase::Waiting);
    }
}

/// At The Hit: an exchange is over. The partner goes back to being a CPU.
/// At The Hit with Auto Reset on: the frame to load the save state on after an exchange (0: none due). Auto Reset decides resets
/// in both Takeover modes (the user, 2026-11-22: "the reset feature in Whole Drill should be moved into the Auto Reset feature").
static WATCH_RESET_AT: AtomicU32 = AtomicU32::new(0);

fn finish_watch(result: &'static str, message: &str, continuing: bool) {
    human_log(result, message);
    log_detail();
    rep::end(result);
    REPS_FINISHED.fetch_add(1, Relaxed);
    partner::set_owner(None);
    if !message.is_empty() {
        notice(message, NOTICE_FRAMES);
    }
    // Auto Reset on and a save state that fits this match: load it once the notice has been read (the load restarts the watch). Not
    // while the exchange goes on to the sequence's next hit (TAIGA-1-US-24): the next pass of yours is watched for, with no reset.
    if !continuing && read_with(&MENU, |m| m.partner_auto_reset) == OnOff::ON && unsafe { slot_fits_match() } {
        let pause = if message.is_empty() { 0 } else { AFTER_NOTICE_FRAMES };
        WATCH_RESET_AT.store(frame_counter::ingame_frames().wrapping_add(pause).max(1), Relaxed);
    }
    start_watching();
}

/// A return is over (TAIGA-1-US-24, story #29): with the Return Moves page's sequence, the exchange goes on to its next hit if this
/// one landed (`sequence::after_return`); otherwise, or past the last hit with After Last Hit on End Exchange, it's over as every
/// exchange was before. `watch`: At The Hit. The notice names the hit with more than one ("Hit 2/4: Back air Late, toward you").
fn returned(result: &'static str, message: String, watch: bool) {
    // The opponent this return hit, before the next return's `begin` forgets it.
    let target = returns::target_entry();
    CONTINUED_TARGET.store(NONE, Relaxed);
    let message = match sequence::label() {
        Some(label) => format!("{label}: {message}"),
        None => message,
    };
    match (sequence::after_return(result == "hit"), watch) {
        (sequence::Next::Continue, true) => {
            finish_watch(result, &message, true);
            returns::continue_watch();
            continue_on(target);
        }
        (sequence::Next::Continue, false) => {
            continue_exchange(result, &message);
            continue_on(target);
        }
        (sequence::Next::End, true) => finish_watch(result, &message, false),
        (sequence::Next::End, false) => finish(result, Some(&message)),
    }
}

/// The exchange goes on against `target` (TAIGA-1-US-24): its free frames are counted from now.
fn continue_on(target: i32) {
    TARGET_FREE.store(0, Relaxed);
    CONTINUED_TARGET.store(target, Relaxed);
}

/// An exchange that went on and the opponent is free with no pass of yours yet: it's over, as a dropped combo.
fn continued_and_free() -> bool {
    CONTINUED_TARGET.load(Relaxed) != NONE && !returns::has_contact() && TARGET_FREE.load(Relaxed) >= CONTINUED_FREE_FRAMES
}

/// Whole Drill: the return landed and the exchange goes on (TAIGA-1-US-24). This return's rep is logged as `finish` logs one, then the
/// next starts at once, with no reset: the partner, still the mod's, returns your next hit with the sequence's next one, and only your
/// hit counts as the pass. If you don't hit again, the return's own ends (no pass, timeout) end the exchange.
fn continue_exchange(result: &'static str, message: &str) {
    human_log(result, message);
    log_detail();
    rep::end(result);
    REPS_FINISHED.fetch_add(1, Relaxed);
    notice(message, NOTICE_FRAMES);
    returns::begin();
    returns::next_in_exchange();
    rep::begin_watched();
    RETURN_LIVE.store(true, Relaxed);
    set_phase(Phase::Return);
}

/// Once per frame, from P1's fighter hook, which comes first.
unsafe fn on_frame(boma: *mut BattleObjectModuleAccessor) {
    let next = wanted_partner();
    let watching = next != NONE && at_the_hit();
    if next != PARTNER.load(Relaxed) || watching != WATCHING.load(Relaxed) {
        hand_over(next, watching);
    }
    if next == NONE {
        return;
    }
    #[cfg(feature = "partner_log")]
    if !rep::logging() {
        rep::set_logging(true);
    }
    P1_X.store(PostureModule::pos_x(boma).to_bits(), Relaxed);
    // At The Hit with Grab on Reset: a load starts the mod's grab and throw (the feeder's own steps, below), and the watch begins as
    // it throws (`return_after_throw`).
    let feeding_now = matches!(phase(), Phase::Reset | Phase::Grab | Phase::Hold | Phase::Throw);
    if watching && !feeding_now {
        let paused = arrange::active() || read(&VANILLA_MENU_ACTIVE) || read(&QUICK_MENU_ACTIVE);
        if grab_on_reset() && save_states::is_loading() && !paused && slot_fits_match() {
            WATCH_RESET_AT.store(0, Relaxed);
            stop_rep("load");
            start_rep(true);
            return;
        }
        // A grab-and-throw rep that ended without a throw (missed, escaped): the partner is a CPU again, watched.
        if phase() != Phase::Watch {
            partner::set_owner(None);
            start_watching();
        }
        let reset_at = WATCH_RESET_AT.load(Relaxed);
        if reset_at != 0 && save_states::is_loading() {
            // Loaded already (your Load State, or a test cycle's): nothing left to reset.
            WATCH_RESET_AT.store(0, Relaxed);
        } else if reset_at != 0 && frame_counter::ingame_frames().wrapping_sub(reset_at) < u32::MAX / 2 {
            WATCH_RESET_AT.store(0, Relaxed);
            save_states::request_load();
        }
        if arrange::active() || read(&VANILLA_MENU_ACTIVE) || read(&QUICK_MENU_ACTIVE) || save_states::is_loading() {
            // `stop_rep` starts the sequence over too (a reset or your Load State is a new exchange).
            sequence::reset();
            stop_rep("paused");
            partner::set_owner(None);
            start_watching();
        } else {
            returns::on_p1_frame(boma);
        }
        return;
    }
    if arrange::active() {
        if !ARRANGING.swap(true, Relaxed) {
            SAVES_SEEN.store(save_states::saves(), Relaxed);
        }
        stop_rep("arrange");
        set_phase(Phase::Between);
        return;
    }
    if ARRANGING.swap(false, Relaxed) && save_states::saves() == SAVES_SEEN.load(Relaxed) {
        // A rep would load over the layout just made, so it waits for a save.
        wait_for_layout();
    }
    if read(&VANILLA_MENU_ACTIVE) || read(&QUICK_MENU_ACTIVE) {
        stop_rep("menu");
        if phase() != Phase::Waiting {
            PAUSE_UNTIL.store(0, Relaxed);
            set_phase(Phase::Between);
        }
        return;
    }
    let loading = save_states::is_loading();
    match phase() {
        Phase::Waiting => {
            if loading {
                start_rep(true);
            } else if save_states::saves() != SAVES_SEEN.load(Relaxed) {
                start_rep(false);
            }
        }
        Phase::Between => {
            if loading {
                start_rep(true);
            } else if frame_counter::ingame_frames().wrapping_sub(PAUSE_UNTIL.load(Relaxed)) < u32::MAX / 2 {
                start_rep(false);
            }
        }
        Phase::Reset => {
            if loading && !PLACED.swap(true, Relaxed) {
                place(boma);
            }
            if rep::state() == rep::RepState::Running {
                save_states::clear_placements();
                if FEEDING.load(Relaxed) {
                    set_phase(Phase::Grab);
                } else {
                    returns::on_running();
                    set_phase(Phase::Return);
                    returns::on_p1_frame(boma);
                }
            }
        }
        Phase::Return if !loading => returns::on_p1_frame(boma),
        // Grab on Reset and Return: your followup is watched for from the throw (`return_after_throw`).
        Phase::Followup if !loading && RETURN_LIVE.load(Relaxed) => returns::on_p1_frame(boma),
        Phase::Off => {}
        _ => {
            // The Load State combo, or Save State Autoload after a KO.
            if loading {
                stop_rep("load");
                start_rep(true);
            }
        }
    }
}

fn is_catching(status: i32) -> bool {
    status == *FIGHTER_STATUS_KIND_CATCH || status == *FIGHTER_STATUS_KIND_CATCH_DASH || status == *FIGHTER_STATUS_KIND_CATCH_TURN
}

fn is_holding(status: i32) -> bool {
    status == *FIGHTER_STATUS_KIND_CATCH_PULL
        || status == *FIGHTER_STATUS_KIND_CATCH_DASH_PULL
        || status == *FIGHTER_STATUS_KIND_CATCH_WAIT
        || status == *FIGHTER_STATUS_KIND_CATCH_ATTACK
}

/// Sends a one-frame press if it's been long enough since the last, and lets go otherwise.
fn press(buttons: Buttons) {
    let now = frame_counter::ingame_frames();
    if now.wrapping_sub(LAST_PRESS.load(Relaxed)) >= PRESS_GAP_FRAMES {
        LAST_PRESS.store(now, Relaxed);
        publish(pad(buttons, 0, 0));
    } else {
        publish(pad(NEUTRAL, 0, 0));
    }
}

/// Smart becomes forward or back as the throw starts, from where P1 is by then: a person moves during the pummels. P1 is the human
/// here because the partner has to be on P1's team.
unsafe fn resolve_smart(module_accessor: &mut BattleObjectModuleAccessor) {
    if read(&THROW) != PartnerThrow::SMART {
        return;
    }
    let to_p1 = f32::from_bits(P1_X.load(Relaxed)) - PostureModule::pos_x(module_accessor);
    let p1_in_front = to_p1 * PostureModule::lr(module_accessor) >= 0.0;
    assign(&THROW, if p1_in_front { PartnerThrow::FORWARD } else { PartnerThrow::BACK });
    SMART_USED.store(true, Relaxed);
}

/// Grab on Reset and Return both on (TAIGA-1-US-11): the throw is under way, and the return follows your followup. Whole Drill: the
/// same rep goes on, `returns` counting only your hit as the pass (`returns::after_throw`); the Followup phase still ends it if you
/// never hit. At The Hit: the grab-and-throw rep ends here, the partner is a CPU again, and your followup is watched for.
fn return_after_throw() {
    if WATCHING.load(Relaxed) {
        log_detail();
        rep::end("thrown");
        REPS_FINISHED.fetch_add(1, Relaxed);
        partner::set_held(None);
        partner::set_owner(None);
        start_watching();
        return;
    }
    returns::begin();
    returns::after_throw();
    RETURN_LIVE.store(true, Relaxed);
}

/// The partner let go early: the target got out, or someone broke it up.
fn hold_ended(status: i32) {
    if status == *FIGHTER_STATUS_KIND_CATCH_CUT {
        finish("escaped", Some("Target escaped"));
    } else {
        finish("interrupted", Some("Interrupted"));
    }
}

/// Once per frame, from the partner's fighter hook.
unsafe fn on_partner_frame(module_accessor: &mut BattleObjectModuleAccessor, status: i32) {
    match phase() {
        Phase::Grab => {
            if is_holding(status) {
                publish(pad(NEUTRAL, 0, 0));
                set_phase(Phase::Hold);
            } else if is_catching(status) {
                GRAB_SEEN.store(true, Relaxed);
                publish(pad(NEUTRAL, 0, 0));
            } else if GRAB_SEEN.load(Relaxed) {
                if is_in_hitstun(module_accessor) {
                    finish("interrupted", Some("Interrupted"));
                } else {
                    finish("missed", Some("Grab missed"));
                }
            } else if in_phase_frames() > GRAB_TIMEOUT_FRAMES {
                finish("no_grab", Some("Couldn't grab"));
            } else if status == *FIGHTER_STATUS_KIND_WAIT {
                press(GRAB);
            } else {
                publish(pad(NEUTRAL, 0, 0));
            }
        }
        Phase::Hold => {
            if !is_holding(status) {
                hold_ended(status);
            } else if status != *FIGHTER_STATUS_KIND_CATCH_WAIT {
                publish(pad(NEUTRAL, 0, 0));
            } else if PUMMELS_DONE.load(Relaxed) < PUMMELS_WANTED.load(Relaxed) {
                press(ATTACK);
            } else if WorkModule::is_enable_transition_term(module_accessor, *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_THROW_HI) {
                resolve_smart(module_accessor);
                set_phase(Phase::Throw);
                on_partner_frame(module_accessor, status);
            } else {
                publish(pad(NEUTRAL, 0, 0));
            }
        }
        Phase::Throw => {
            if status == *FIGHTER_STATUS_KIND_THROW {
                publish(pad(NEUTRAL, 0, 0));
                // The target is on its way: its own settings decide its DI and what it does next.
                partner::set_held(None);
                let motion = MotionModule::motion_kind(module_accessor);
                THROW_MOTION.store(
                    [hash40("throw_f"), hash40("throw_b"), hash40("throw_hi"), hash40("throw_lw")]
                        .iter()
                        .position(|m| *m == motion)
                        .map_or(0xff, |i| i as u32 + 1),
                    Relaxed,
                );
                set_phase(Phase::Followup);
                if RETURNING.load(Relaxed) {
                    return_after_throw();
                }
            } else if !is_holding(status) {
                hold_ended(status);
            } else if in_phase_frames() > THROW_TIMEOUT_FRAMES {
                finish("no_throw", Some("Couldn't throw"));
            } else {
                let lr = PostureModule::lr(module_accessor);
                let forward = if lr < 0.0 { -STICK } else { STICK };
                publish(match read(&THROW) {
                    PartnerThrow::BACK => pad(NEUTRAL, -forward, 0),
                    PartnerThrow::UP => pad(NEUTRAL, 0, STICK),
                    PartnerThrow::DOWN => pad(NEUTRAL, 0, -STICK),
                    _ => pad(NEUTRAL, forward, 0),
                });
            }
        }
        Phase::Return => {
            if continued_and_free() {
                returned("no_pass", "No pass landed".to_string(), false);
            } else if let Some((result, message)) = returns::on_partner_frame(module_accessor) {
                returned(result, message, false);
            }
        }
        Phase::Watch => {
            if continued_and_free() {
                returned("no_pass", "No pass landed".to_string(), true);
            } else if let Some((result, message)) = returns::on_partner_frame(module_accessor) {
                returned(result, message, true);
            }
        }
        Phase::Followup => {
            // A return following the throw: it ends the rep once your hit has started it, else the followup's own ends do.
            if RETURN_LIVE.load(Relaxed) {
                if let Some((result, message)) = returns::on_partner_frame(module_accessor) {
                    returned(result, message, false);
                    return;
                }
                if returns::has_contact() {
                    return;
                }
            }
            if TARGET_DEAD.load(Relaxed) {
                finish("ko", None);
            } else if TARGET_FREE.load(Relaxed) >= FOLLOWUP_FREE_FRAMES {
                finish("recovered", None);
            } else if in_phase_frames() > FOLLOWUP_MAX_FRAMES {
                finish("timeout", None);
            }
        }
        _ => {}
    }
}

/// Whether a fighter can still be followed up on: in the air, in hitstun, or on the ground getting up.
unsafe fn target_is_busy(module_accessor: &mut BattleObjectModuleAccessor, status: i32) -> bool {
    status == *FIGHTER_STATUS_KIND_THROWN
        || is_airborne(module_accessor)
        || is_in_hitstun(module_accessor)
        || is_in_tech(module_accessor)
        || [
            *FIGHTER_STATUS_KIND_DOWN,
            *FIGHTER_STATUS_KIND_DOWN_WAIT,
            *FIGHTER_STATUS_KIND_DOWN_WAIT_CONTINUE,
            *FIGHTER_STATUS_KIND_DOWN_CONTINUE,
            *FIGHTER_STATUS_KIND_DOWN_DAMAGE,
            *FIGHTER_STATUS_KIND_DOWN_EAT,
            *FIGHTER_STATUS_KIND_DOWN_REFLECT_LR,
            *FIGHTER_STATUS_KIND_DOWN_SPOT,
            *FIGHTER_STATUS_KIND_DOWN_STAND,
            *FIGHTER_STATUS_KIND_DOWN_STAND_ATTACK,
            *FIGHTER_STATUS_KIND_DOWN_STAND_FB,
        ]
        .contains(&status)
}

/// Once per frame, from the target's fighter hook.
unsafe fn on_target_frame(module_accessor: &mut BattleObjectModuleAccessor, status: i32) {
    match phase() {
        Phase::Hold | Phase::Throw => {
            // A grab ends when this runs out, mashing or not.
            if read_with(&MENU, |m| m.partner_target_escape) == TargetEscape::NEVER
                && is_in_clatter(module_accessor)
                && ControlModule::get_clatter_time(module_accessor, 0) < CLATTER_KEEP
            {
                ControlModule::set_clatter_time(module_accessor, CLATTER_KEEP, 0);
            }
        }
        Phase::Followup => {
            TARGET_DEAD.store(is_dead(module_accessor), Relaxed);
            if target_is_busy(module_accessor, status) {
                TARGET_FREE.store(0, Relaxed);
            } else {
                TARGET_FREE.fetch_add(1, Relaxed);
            }
        }
        _ => {}
    }
}

/// From the fighter hook, which can run several times a frame.
pub unsafe fn on_fighter_hook(module_accessor: &mut BattleObjectModuleAccessor) {
    let entry = WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    let frame = frame_counter::ingame_frames();
    if entry == 0 && LAST_FRAME.swap(frame, Relaxed) != frame {
        on_frame(module_accessor);
    }
    if PARTNER.load(Relaxed) == NONE || smash::app::utility::get_kind(module_accessor) == *FIGHTER_KIND_NANA {
        return;
    }
    let status = StatusModule::status_kind(module_accessor);
    if entry == PARTNER.load(Relaxed) {
        if LAST_STATUS.swap(status, Relaxed) != status && status == *FIGHTER_STATUS_KIND_CATCH_ATTACK && phase() == Phase::Hold {
            PUMMELS_DONE.fetch_add(1, Relaxed);
        }
        if LAST_PARTNER_FRAME.swap(frame, Relaxed) != frame {
            on_partner_frame(module_accessor, status);
        }
    } else {
        let returning_phase = matches!(phase(), Phase::Return | Phase::Watch);
        // The return's target is whichever opponent gets hit: in a return's own phases, and in the followup after a throw when a
        // return follows it (Grab on Reset and Return both on).
        if returning_phase || (phase() == Phase::Followup && RETURN_LIVE.load(Relaxed)) {
            let partner_entry = PARTNER.load(Relaxed);
            if (1..4).contains(&entry)
                && !doubles::are_teammates(entry, partner_entry)
                && LAST_OPPONENT_FRAME[entry as usize].swap(frame, Relaxed) != frame
            {
                let partner_hit =
                    accessor(partner_entry).map_or(false, |boma| AttackModule::is_infliction_status(boma, *COLLISION_KIND_MASK_HIT));
                returns::on_opponent_frame(module_accessor, entry, partner_hit);
            }
        }
        // An exchange that goes on (TAIGA-1-US-24): the opponent the last return hit, free or not.
        if returning_phase && entry == CONTINUED_TARGET.load(Relaxed) && LAST_TARGET_FRAME.swap(frame, Relaxed) != frame {
            if target_is_busy(module_accessor, status) {
                TARGET_FREE.store(0, Relaxed);
            } else {
                TARGET_FREE.fetch_add(1, Relaxed);
            }
        }
        if !returning_phase && entry == TARGET.load(Relaxed) && LAST_TARGET_FRAME.swap(frame, Relaxed) != frame {
            on_target_frame(module_accessor, status);
        }
    }
}
