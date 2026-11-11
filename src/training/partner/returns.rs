//! The return (step 6 of SSBU Reversing Agent docs/DOUBLES_PRACTICE_PARTNER.md): you hit the opponent, and the partner
//! jumps and lands an aerial, sending the opponent back toward you. Zelda only, for now. The Return Move row picks the aerial and
//! the hit: the late hit or the sweet spot, of the forward air (facing you) or the back air (facing away); Auto takes the late hit
//! of whichever needs no turn.
//!
//! Each rep:
//! 1. Wait for the stimulus the Reaction Stimulus row chose, on frame S. The partner's first input that isn't neutral is
//!    applied on S + R or later, R being Reaction Frames.
//! 2. Once the opponent's launch is final (its second frame out of hitlag with a launch speed), predict its flight and plan
//!    the return (`training_mod_partner::plan`): when to jump, which way to drift, when to attack. If no plan reaches, the
//!    partner goes with the closest attempt and the result says the miss was predicted.
//! 3. Jump when the plan says. Once airborne, plan again every frame from where the partner really is, against the same
//!    predicted flight, until the attack starts.
//! 4. Report which hit landed, told by the damage it did (under 10% is the late hit, 10% and up the sweet spot), and which way the
//!    opponent went.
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

use core::sync::atomic::{AtomicBool, Ordering::Relaxed};
use std::sync::Mutex;
use std::time::Instant;

use smash::app::{self, lua_bind::*, BattleObjectModuleAccessor};
use smash::hash40;
use smash::lib::lua_const::*;
use training_mod_partner::plan::{
    fall_step, plan_costed, with_double, Capsule, Cost, Jumps, Kit, Miss, Move, Partner, Plan, Planned, Target, DEFAULT_HURT,
    STICK_FROM,
};
use training_mod_partner::predict::{predict, Contact, Point};
use training_mod_partner::zelda::*;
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
const STICK: i8 = 127;
// Held through the jump squat, for a full hop.
const JUMP_HOLD_FRAMES: u32 = 6;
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
// The attack's last active frame is its 10th: this leaves room for the hit to show.
const ATTACK_DONE_FRAMES: u32 = 13;
const MAX_FRAMES: u32 = 420;
// At The Hit, a plan that says no is tried again this many frames later: the partner's AI may have moved it into reach.
const PLAN_EVERY: u32 = 3;
// The stick that turns it around: a harder one starts a dash (Switch: 127 did, 60 didn't, from standing and from a walk).
const TURN_STICK: i8 = 60;
// How far ahead the partner's fall is worked out, at most.
const MAX_FALL_FRAMES: usize = 120;
// A change in its vertical speed this close to gravity is free fall. Switch, 13.0.5: a jump's first five airborne frames are
// 1.15 off, and a double jump's first 2.05 off.
const FREE_FALL_TOLERANCE: f32 = 0.01;
// How long after a hit its AI stays stopped waiting for a launch, for hits that never launch: longer than the hitlag of a hit that does.
const HOLD_FOR_LAUNCH_FRAMES: u32 = 20;
// With fewer frames than this left to hit the target in, there's no return to wait for. The fastest return on the Switch took 11.
const MIN_RETURN_FRAMES: u32 = 11;
// Another fighter on the ground this close ahead stops a run: the two shove each other. Switch, 13.0.5: Zelda's dash fell from 1.958 to
// under 1 a frame within about 7.5 of Mario, and missed twice in 5 runs. A wider fighter reaches further, so this has room to spare.
const RUN_CLEARANCE: f32 = 10.0;
// Taken already in the air, the earliest airborne frame (counting the frame it's taken as 1) a double jump may show on: its AI
// may have held the jump button, so the first input is the button let go of, and the press comes after.
const DOUBLE_FROM_AIR: u32 = 4;
// The game's record of who last hit a fighter: P1 is 0 and a CPU 8. On the Switch it told 104 of P1's hits from 34 of the
// partner's AI, every one right.
const P1_ATTACKER_COLOR: i32 = 0;

const KIT: Kit<'static> = ZELDA_KIT;
const NO_COST: Cost = Cost { us: [0; 4], setup_us: 0, arcs: [0; 4], trials: [0; 4], skipped: [0; 4], checks: [0; 4] };

struct Rep {
    stimulus: PartnerStimulus,
    reaction: u32,
    // Frames, all from the frame counter. `began` is the frame the rep started running.
    began: Option<u32>,
    move_start: Option<u32>,
    first_hitbox: Option<u32>,
    contact: Option<u32>,
    p1_x: f32,
    target_x: f32,
    target_grounded: bool,
    // The first frame the target was on the ground after the pass launched it.
    target_landed_at: Option<u32>,
    // Who the pass hit, and each fighter's damage on the last frame.
    target: Option<i32>,
    damage: [Option<f32>; 4],
    target_was_launched: bool,
    // At The Hit: the partner is a CPU until `taken`, the frame the mod took it.
    watch: bool,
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
    // The jumps the Return Jump row allows. Once the jump is under way: whether it's a short hop, the airborne frame its double
    // jump shows on (0 for none yet) and the stick it had, and the heights it's following when they aren't the full hop's.
    jumps: Jumps,
    // The Return Move row, and the move this exchange plans with: the one it was taken for, or the last tried.
    moves: PartnerMove,
    attack: Move<'static>,
    short: bool,
    double_on: u32,
    double_stick: i8,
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
    target_motion: u64,
    scratch: Vec<Capsule>,
    target_percent: f32,
    target_weight: f32,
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
    first_input: Option<u32>,
    replans: u32,
    hit: Option<(u32, f32)>,
    stopped_since_hit: bool,
    sent_x: Option<f32>,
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
    result: &'static str,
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
            target_x: 0.0,
            target_grounded: true,
            target_landed_at: None,
            target: None,
            damage: [None; 4],
            target_was_launched: false,
            watch: false,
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
            jumps: Jumps::Auto,
            moves: PartnerMove::AUTO,
            attack: FAIR_LATE,
            short: false,
            double_on: 0,
            double_stick: 0,
            hop_table: Vec::new(),
            last_vy: 0.0,
            p1_throwing: false,
            attacker_color: -1,
            launch_final: None,
            path: Vec::new(),
            stun: Vec::new(),
            shapes: Vec::new(),
            target_motion: 0,
            scratch: Vec::new(),
            target_percent: 0.0,
            target_weight: 0.0,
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
            first_input: None,
            replans: 0,
            hit: None,
            stopped_since_hit: false,
            sent_x: None,
            predict_us: 0,
            plan_us: 0,
            replan_us: 0,
            plan_cost: NO_COST,
            plan_outside_us: 0,
            replan_cost: NO_COST,
            plan_tick: 0,
            replan_tick: 0,
            result: "",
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

    /// The kit it's returning with, and the jumps the Return Jump row allows. In a short hop, or once its double jump is under way,
    /// the heights it's following replace the hop; already in the air when taken, its own fall does. Nothing cuts those short, and
    /// after a double jump the attack comes after it.
    fn kit(&self) -> Kit<'_> {
        let (allow, attack) = (self.jumps, self.attack);
        if self.short || self.double_on > 0 {
            let first_attack = if self.from_air { 1 } else if self.short { KIT.short_first_attack } else { KIT.first_attack };
            Kit { hop: &self.hop_table, cut_rise: &[], first_attack: first_attack.max(self.double_on + 1), allow, attack, ..KIT }
        } else if self.from_air {
            Kit { hop: &self.air_hop, cut_rise: &[], first_attack: 1, allow, attack, ..KIT }
        } else {
            Kit { allow, attack, ..KIT }
        }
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
            KIT.double_after_short
        } else {
            KIT.double_after_full
        }
    }

    /// How many frames are left to hit the target in: until its hitstun ends or it lands.
    fn frames_left(&self, now: u32) -> u32 {
        let shift = self.launch_final.map_or(0, |f| now.saturating_sub(f) as usize);
        let in_stun = self.stun.iter().skip(shift).take_while(|left| **left > 0.0).count();
        let until_landing = self.lands.map_or(usize::MAX, |l| l.saturating_sub(shift));
        in_stun.min(until_landing) as u32
    }

    /// The predicted flight from `now` on: `target[i]` on now + 1 + i, and the index it lands on.
    fn target_from(&self, now: u32) -> Target<'_> {
        let shift = self.launch_final.map_or(0, |f| now.saturating_sub(f) as usize).min(self.path.len());
        Target {
            path: &self.path[shift..],
            lands: self.lands.map(|l| l.saturating_sub(shift)),
            stun: &self.stun[shift.min(self.stun.len())..],
            percent: self.target_percent,
            weight: self.target_weight,
            shapes: &self.shapes[shift.min(self.shapes.len())..],
            hurt: DEFAULT_HURT,
            grow: 0.0,
        }
    }
}

static REP: Mutex<Rep> = Mutex::new(Rep::new());
// Off only in a test, to measure what predicting and planning cost: the partner then goes straight up at the gate.
static PLANNING: AtomicBool = AtomicBool::new(true);

pub fn set_planning(on: bool) {
    PLANNING.store(on, Relaxed);
}

fn pad(buttons: Buttons, stick_x: i8) -> MappedInputs {
    let mut input = MappedInputs::empty();
    input.buttons = buttons;
    input.lstick_x = stick_x;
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

fn opt(v: Option<u32>) -> i64 {
    v.map_or(-1, |v| v as i64)
}

/// Whether a status is an attack, for Move Start: the ground and air attacks, specials and throws.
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
    let jumps = match read_with(&MENU, |m| m.partner_jump) {
        PartnerJump::FULL_HOP => Jumps::Full,
        PartnerJump::SHORT_HOP => Jumps::Short,
        PartnerJump::DOUBLE_JUMP => Jumps::Double,
        _ => Jumps::Auto,
    };
    let moves = read_with(&MENU, |m| m.partner_move);
    if let Ok(mut r) = REP.lock() {
        let (mut path, mut stun) = (core::mem::take(&mut r.path), core::mem::take(&mut r.stun));
        let (mut shapes, scratch) = (core::mem::take(&mut r.shapes), core::mem::take(&mut r.scratch));
        let (air_hop, hop_table) = (core::mem::take(&mut r.air_hop), core::mem::take(&mut r.hop_table));
        shapes.clear();
        path.clear();
        stun.clear();
        *r = Rep::new();
        r.path = path;
        r.stun = stun;
        r.shapes = shapes;
        r.scratch = scratch;
        r.air_hop = air_hop;
        r.hop_table = hop_table;
        r.jumps = jumps;
        r.moves = moves;
        r.stimulus = if stimulus == PartnerStimulus::empty() { PartnerStimulus::MOVE_START } else { stimulus };
        r.reaction = reaction.into_delay();
        r.planning = PLANNING.load(Relaxed);
    }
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
        r.partner = partner;
        r.began = Some(frame_counter::ingame_frames());
    }
}

/// Whether the mod has taken the partner for this exchange.
#[cfg(feature = "partner_test")]
pub fn is_taken() -> bool {
    REP.lock().map_or(false, |r| r.taken.is_some())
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
    r.p1_x = PostureModule::pos_x(boma);
    let status = StatusModule::status_kind(boma);
    let attacking = is_attack_status(status);
    r.p1_throwing = status == *FIGHTER_STATUS_KIND_THROW;
    if r.watch && r.contact.is_none() && !attacking {
        // An attack that whiffed isn't a pass: the next one starts over.
        r.move_start = None;
        r.first_hitbox = None;
    }
    if r.move_start.is_none() && attacking {
        r.move_start = Some(now);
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
    let damage = DamageModule::damage(boma, 0);
    let rose_by = r.damage[entry as usize].replace(damage).map_or(0.0, |before| damage - before);
    let rose = rose_by > 0.01;
    // A hit before the return's attack is the pass. In Whole Drill only you can hit them, and the first hit counts. At The
    // Hit, the partner's AI can hit them too, so it has to be your move, and the latest hit counts until it's taken over.
    let open = r.contact.is_none() || (r.watch && r.taken.is_none());
    let color = WorkModule::get_int(boma, *FIGHTER_INSTANCE_WORK_ID_INT_ATTACKER_COLOR);
    if rose && r.attack_frame.is_none() && open && (!r.watch || color == P1_ATTACKER_COLOR || r.p1_throwing) {
        r.target = Some(entry);
        r.contact = Some(now);
        r.launch_final = None;
        r.target_was_launched = false;
        r.target_landed_at = None;
        r.busy_frames = 0;
        r.attacker_color = color;
        if r.watch && rep::state() == rep::RepState::Idle {
            rep::begin_watched();
        }
    }
    if r.target != Some(entry) {
        return;
    }
    r.target_x = PostureModule::pos_x(boma);
    r.target_grounded = StatusModule::situation_kind(boma) == *SITUATION_KIND_GROUND;
    if r.target_grounded && r.launch_final.is_some() && r.target_landed_at.is_none() {
        r.target_landed_at = Some(now);
    }
    let energy = KineticModule::get_energy(boma, *FIGHTER_KINETIC_ENERGY_ID_DAMAGE) as *mut app::KineticEnergy;
    let (launch_x, launch_y) = (KineticEnergy::get_speed_x(energy), KineticEnergy::get_speed_y(energy));
    let stopped = StopModule::is_stop(boma);
    let launched = (launch_x != 0.0 || launch_y != 0.0) && !stopped;
    let was_launched = core::mem::replace(&mut r.target_was_launched, launched);

    if rose && r.attack_frame.is_some() && r.hit.is_none() && (!r.watch || partner_hit) {
        r.hit = Some((now, rose_by));
    }
    // Its hurtboxes for each animation frame of its flight, to plan against next time it's in this animation.
    let in_hitstun = WorkModule::get_float(boma, *FIGHTER_INSTANCE_WORK_ID_FLOAT_DAMAGE_REACTION_FRAME) > 0.0;
    if !stopped && (launched || in_hitstun) {
        hurt::remember(boma, &mut r.scratch);
    }
    if let Some((hit_frame, _)) = r.hit {
        // Which way the return sent it: its launch once final, after the hitlag.
        r.stopped_since_hit |= stopped && now > hit_frame;
        if r.sent_x.is_none() && r.stopped_since_hit && launched && was_launched {
            r.sent_x = Some(launch_x);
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
        r.lands = match predicted.contact {
            Some((n, Contact::Floor)) => Some(n - 1),
            _ => None,
        };
        // Its animation changes when hitstun ends, so remembered hurtboxes only stand for the frames before that.
        hurt::ahead(boma, r.path.len(), &mut r.shapes);
        for i in 0..r.shapes.len().min(r.stun.len()) {
            if r.stun[i] <= 0.0 {
                r.shapes[i] = None;
            }
        }
        r.target_motion = MotionModule::motion_kind(boma);
        r.launch_final = Some(now);
        r.predict_us = us_since(start);
    }
}

fn publish(input: MappedInputs, air_kind: Option<i32>, r: &mut Rep, now: u32) {
    if r.first_input.is_none() && (input.buttons != NEUTRAL || input.lstick_x != 0 || input.lstick_y != 0) {
        r.first_input = Some(now + 1);
    }
    partner::publish(input, air_kind);
}

fn miss_message(miss: Miss) -> (&'static str, String) {
    match miss {
        Miss::TooLate(frames) => ("too_late", format!("Missed: too late by {}f (predicted)", frames)),
        Miss::OutOfReach(units) => ("out_of_reach", format!("Missed: out of reach by {:.0} (predicted)", units.max(1.0))),
        Miss::WrongHitbox => ("wrong_hitbox", "Missed: only the sweet spot reached (predicted)".to_string()),
        Miss::WrongWay => ("wrong_way", "Missed: it would have gone the wrong way (predicted)".to_string()),
    }
}

/// How a rep that's over ended: the result for the log and the notice.
fn outcome(r: &mut Rep) -> (&'static str, String) {
    let reacted = match (r.first_input, r.stimulus_frame()) {
        (Some(input), Some(s)) => format!(" (+{}f)", input as i64 - s as i64),
        _ => String::new(),
    };
    let (result, message) = if let Some((_, dealt)) = r.hit {
        if dealt < r.attack.wanted_from || dealt >= r.attack.wanted_below {
            let which = if dealt >= SWEET_DAMAGE { "the sweet spot" } else { "the late hit" };
            ("wrong_hitbox", format!("Wrong hitbox: {}", which))
        } else {
            let toward = r.sent_x.map(|sx| (sx > 0.0) == (r.p1_x > r.target_x));
            let way = match toward {
                Some(true) => ", toward you",
                Some(false) => ", away from you",
                None => "",
            };
            ("hit", format!("{}{}{}", move_name(&r.attack).1, way, reacted))
        }
    } else if r.blind && !r.planning {
        ("unplanned", "Missed (planning off)".to_string())
    } else if r.blind {
        ("no_pass", "No pass landed".to_string())
    } else if let Some(miss) = r.plan_miss {
        miss_message(miss)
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

fn no_return(miss: Option<Miss>) -> String {
    match miss {
        Some(Miss::TooLate(_)) => "No return: too late",
        Some(Miss::OutOfReach(_)) => "No return: out of reach",
        Some(Miss::WrongHitbox) => "No return: only the sweet spot reached",
        Some(Miss::WrongWay) => "No return: it wouldn't have gone your way",
        None => "No return",
    }
    .to_string()
}

/// At The Hit, while the partner is still a CPU: whether this is the moment to take it for the return.
unsafe fn watch_step(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, x: f32, vx: f32, lr: f32, vy: f32, vy_was: f32) -> Watched {
    let Some(contact) = r.contact else { return Watched::Wait };
    let status = StatusModule::status_kind(boma);
    if r.status_at_hit < 0 {
        r.status_at_hit = status;
    }
    let away = (r.p1_x - x) * lr <= 0.0;
    let options = choices(r.moves, away);
    // Every move the row allows needs a turn from here: in the air that won't change.
    let wrong_round = options.iter().flatten().all(|&(_, turn)| turn);
    let Some(launched) = r.launch_final else {
        // A hit that doesn't launch gives nothing to plan on.
        let waited = now.wrapping_sub(contact);
        if waited > NO_LAUNCH_FRAMES {
            return Watched::Over("no_launch", String::new());
        }
        hold(r, boma, now, status, wrong_round, waited <= HOLD_FOR_LAUNCH_FRAMES);
        return Watched::Wait;
    };
    // Once hitstun is over the target can do anything, so the flight stops being worth planning on.
    let stun_left = r.stun.get(now.saturating_sub(launched) as usize).copied().unwrap_or(0.0);
    if stun_left <= 0.0 || r.target_landed_at.is_some() {
        let (result, message) = match r.busy_why {
            // Facing the wrong way for every move the row allows: away from you for a forward air, toward you for a back air.
            "facing" if away => ("facing_away", "No return: facing away".to_string()),
            "facing" => ("facing_away", "No return: facing you".to_string()),
            "status" => ("busy", "No return: busy".to_string()),
            "plan" => ("no_plan", no_return(r.refused)),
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
    if app::utility::get_kind(boma) != *FIGHTER_KIND_ZELDA {
        return Watched::Over("not_zelda", "Return needs Zelda as the partner".to_string());
    }
    if now < r.next_try {
        return Watched::Wait;
    }
    let timer = Instant::now();
    let tick = system_tick();
    let y = PostureModule::pos_y(boma);
    let air_from = if start == Start::Air {
        fall_ahead(r, boma, x, y, vx, vy);
        r.from_air = true;
        let double_from = r.double_from(boma);
        Some(Partner::Airborne { x, vx, airborne: 1, base_y: y, stick_now: stick_sign(boma), attacking_since: None, double_from, double_near: 0 })
    } else {
        None
    };
    // The whole plan on this frame, every jump it may use, for each move in turn until one lands. Planning it a step a frame cost
    // returns and saved no frames: a plan's slowest frames, 2.6 to 2.8 ms, missed no vsync on the Training stage or Town and City
    // (Switch 2, 2026-11-10; the agent repo's docs/PARTNER_HOPS.md, "Frames").
    let mut cost = NO_COST;
    let mut planned: Option<Planned> = None;
    let (mut turn, mut facing) = (0, lr);
    let mut first_try: Option<(Move<'static>, Option<Planned>)> = None;
    for &(attack, turns) in usable.iter().flatten() {
        // The jump can't be applied until the turn is showing.
        turn = if turns { turn_frames } else { 0 };
        facing = if turns { -lr } else { lr };
        let from = air_from.unwrap_or(Partner::Moving { x, y, vx, turning: turn > 0, run_room: run_room(r.partner, x, facing, status) });
        r.attack = attack;
        let p = {
            let kit = r.kit();
            plan_costed(&kit, from, facing, &r.target_from(now), turn + 1, &mut cost)
        };
        if p.as_ref().map_or(false, |p| p.miss.is_none()) {
            planned = p;
            break;
        }
        if first_try.is_none() {
            first_try = Some((attack, p));
        }
    }
    // None landed: the first move's answer is the one kept.
    if planned.is_none() {
        if let Some((attack, p)) = first_try {
            r.attack = attack;
            planned = p;
        }
    }
    r.tries += 1;
    let took = us_since(timer);
    if took > r.plan_us {
        r.plan_us = took;
        r.plan_tick = tick;
        r.plan_cost = cost;
        r.plan_outside_us = took.saturating_sub(cost.setup_us + cost.us.iter().sum::<u32>());
    }
    match planned {
        Some(p) if p.miss.is_none() => {
            r.first = Some((p.plan, None));
            r.plan_miss = None;
            r.plan = Some(p.plan);
            r.plan_frame = now;
        }
        // Falling, it may land in time to jump again. Otherwise its AI may yet move it into reach.
        not_yet => {
            if start != Start::Air || r.air_hop.len() as u32 + MIN_RETURN_FRAMES > r.frames_left(now) {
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
    if start == Start::Air {
        // The airborne code counts from a jump: this makes the frame it's taken on airborne frame 1 of its own fall.
        r.jump_frame = Some(now - KIT.jump_squat - 1);
        r.base_y = y;
        r.start_x = x;
        r.last_stick = stick_sign(boma);
    }
    r.taken = Some(now);
    partner::set_owner(Some(r.partner));
    Watched::Take
}

/// Stops its AI while the return waits, if that can help, so what it's doing runs out and nothing new starts. Once it's been let go,
/// it's a CPU for the rest of the exchange.
unsafe fn hold(r: &mut Rep, boma: &mut BattleObjectModuleAccessor, now: u32, status: i32, wrong_round: bool, in_time: bool) {
    if r.hold_over {
        return;
    }
    let airborne = StatusModule::situation_kind(boma) != *SITUATION_KIND_GROUND;
    // In the air it can't turn around, so facing the wrong way for every move allowed won't change there.
    if !in_time || is_in_hitstun(boma) || (airborne && wrong_round) || !(free_on_ground(status) || free_in_air(status) || ends_soon(status)) {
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

#[derive(Clone, Copy, PartialEq)]
enum Start {
    Ground,
    Air,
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
        *FIGHTER_STATUS_KIND_FALL,
        *FIGHTER_STATUS_KIND_FALL_AERIAL,
    ]
    .contains(&status)
}

/// Whether a status ends by itself soon enough to wait out: normal attacks, landings, dodges, shield and a jump's squat. Not specials,
/// which can run long and change with what it holds, and not grabs, where stopping its AI would leave it holding someone.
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

/// The moves to plan with, in order, each with whether it has to turn around first. `away` is that it faces away from you. A
/// forward air sends the way it faces, so it has to face you; a back air sends behind it, so it has to face away. Auto takes the
/// late hit of the one that needs no turn, and facing away on the ground, if the back air has no plan, the forward air after a turn
/// (the return before back airs).
fn choices(moves: PartnerMove, away: bool) -> [Option<(Move<'static>, bool)>; 2] {
    match moves {
        PartnerMove::FORWARD_AIR => [Some((FAIR_LATE, away)), None],
        PartnerMove::FAIR_SWEET_SPOT => [Some((FAIR_SWEET, away)), None],
        PartnerMove::BACK_AIR => [Some((BAIR_LATE, !away)), None],
        PartnerMove::BAIR_SWEET_SPOT => [Some((BAIR_SWEET, !away)), None],
        _ if away => [Some((BAIR_LATE, false)), Some((FAIR_LATE, true))],
        _ => [Some((FAIR_LATE, false)), None],
    }
}

/// The aerial the move is, for the attack input.
unsafe fn air_kind(attack: &Move) -> i32 {
    if attack.sends < 0.0 {
        *FIGHTER_COMMAND_ATTACK_AIR_KIND_B
    } else {
        *FIGHTER_COMMAND_ATTACK_AIR_KIND_F
    }
}

/// The move's name, for the log and the notice.
fn move_name(attack: &Move) -> (&'static str, &'static str) {
    match (attack.sends < 0.0, attack.wanted_from >= SWEET_DAMAGE) {
        (false, false) => ("fair", "Late forward air"),
        (false, true) => ("fair_sweet", "Forward air sweet spot"),
        (true, false) => ("bair", "Late back air"),
        (true, true) => ("bair_sweet", "Back air sweet spot"),
    }
}

/// How far it can run along `facing` from here: none unless it's standing, and short of any other fighter on the ground.
unsafe fn run_room(partner: i32, x: f32, facing: f32, status: i32) -> f32 {
    if status != *FIGHTER_STATUS_KIND_WAIT {
        return 0.0;
    }
    let mut room = f32::MAX;
    for (entry, fighter) in [FighterId::Player, FighterId::CPU, FighterId::CPU2, FighterId::CPU3].into_iter().enumerate() {
        if entry as i32 == partner || !save_states::entry_is_active(entry as i32) {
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

/// From the partner's fighter hook, once a frame: plans, then plays the return. Returns how the rep ended, once it has.
pub unsafe fn on_partner_frame(boma: &mut BattleObjectModuleAccessor) -> Option<(&'static str, String)> {
    let now = frame_counter::ingame_frames();
    let Ok(mut guard) = REP.lock() else { return None };
    let r = &mut *guard;
    let began = r.began?;
    let x = PostureModule::pos_x(boma);
    let vx = x - r.last_x;
    r.last_x = x;
    let lr = PostureModule::lr(boma);
    let vy = KineticModule::get_sum_speed_y(boma, *KINETIC_ENERGY_RESERVE_ATTRIBUTE_MAIN);
    let vy_was = core::mem::replace(&mut r.last_vy, vy);
    if r.watch && r.taken.is_none() {
        match watch_step(r, boma, now, x, vx, lr, vy, vy_was) {
            Watched::Wait => return None,
            Watched::Over(result, message) => {
                r.result = result;
                return Some((result, message));
            }
            Watched::Take => {}
        }
    } else if !r.watch && app::utility::get_kind(boma) != *FIGHTER_KIND_ZELDA {
        return end(r, "not_zelda", "Return needs Zelda as the partner");
    }
    if now.wrapping_sub(r.taken.unwrap_or(began)) > MAX_FRAMES {
        return end(r, "timeout", "Timed out");
    }

    if let Some((hit_frame, _)) = r.hit {
        partner::publish(MappedInputs::empty(), None);
        if r.sent_x.is_some() || now.wrapping_sub(hit_frame) > SENT_WAIT_FRAMES {
            return Some(outcome(r));
        }
        return None;
    }

    let Some(jumped) = r.jump_frame else {
        if r.plan.is_none() {
            let gate = r.gate().unwrap_or(now);
            let away = (r.p1_x - x) * lr <= 0.0;
            // The row's first move. One that has to turn around first is planned at the gate: the turn is its first input.
            let (attack, turns) = choices(r.moves, away)[0].unwrap_or((FAIR_LATE, false));
            let turn = if turns { frames_to_turn(Start::Ground, StatusModule::status_kind(boma)) } else { 0 };
            if r.launch_final.is_some() && (!turns || (turn > 0 && now + 1 >= gate)) {
                // The launch is final: plan the whole return from here.
                let earliest = if turns { turn + 1 } else { gate.saturating_sub(now).max(1) };
                let facing = if turns { -lr } else { lr };
                let y = PostureModule::pos_y(boma);
                let from = if turns { Partner::Moving { x, y, vx: 0.0, turning: true, run_room: 0.0 } } else { Partner::Standing { x, y } };
                r.attack = attack;
                let start = Instant::now();
                let tick = system_tick();
                let mut cost = NO_COST;
                let planned = {
                    let kit = r.kit();
                    plan_costed(&kit, from, facing, &r.target_from(now), earliest, &mut cost)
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
            }
            let stimulus = r.stimulus_frame();
            let waited = |since: Option<u32>, frames: u32| since.map_or(false, |s| now.wrapping_sub(s) > frames);
            let gate_open = r.gate().map_or(false, |g| now + 1 >= g);
            let straight_up = Some(Plan {
                jump_on: 1, run: 0, short: false, double_on: 0, stick: 0, attack_on: KIT.first_attack, hit_on: 0, hit_frame: 0, margin: 0.0,
                robust: false, deep: false,
            });
            if r.plan.is_none() && gate_open && (!r.planning || (r.contact.is_none() && waited(stimulus, NO_PASS_FRAMES))) {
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
        if r.watch && lr != r.taken_lr && now >= r.plan_frame + r.turn_frames {
            return end(r, "turned", "No return: turned around");
        }
        if let Some(p) = r.plan {
            if now + 1 >= r.plan_frame + p.jump_on {
                r.jump_frame = Some(now + 1);
                r.base_y = PostureModule::pos_y(boma);
                r.start_x = x;
                // A short hop: the jump button for this one frame only, and its own heights from here on.
                r.short = p.short;
                if p.short {
                    r.hop_table.clear();
                    r.hop_table.extend_from_slice(KIT.short_hop);
                }
                r.run_hold = p.run > 0 && p.stick as f32 == r.run_way;
                let stick = if r.run_hold { p.stick * STICK } else { 0 };
                r.last_stick = stick.signum();
                publish(pad(JUMP, stick), None, r, now);
                return None;
            }
            // A run: full stick right up to the jump. Facing away, this dashes the other way and turns it around as it goes.
            if p.run > 0 && now + 1 >= r.plan_frame + p.jump_on - p.run {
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
    let airborne = now as i64 - (jumped as i64 + KIT.jump_squat as i64);
    let in_air = StatusModule::situation_kind(boma) == *SITUATION_KIND_AIR;
    if is_in_hitstun(boma) || (airborne >= 1 && !in_air && r.attack_frame.is_none()) {
        return end(r, "interrupted", "Interrupted");
    }
    let held = if !r.from_air && !r.short && now + 1 < jumped + JUMP_HOLD_FRAMES { JUMP } else { NEUTRAL };

    if let Some(attacked) = r.attack_frame {
        if r.attack_seen.is_none() && StatusModule::status_kind(boma) == *FIGHTER_STATUS_KIND_ATTACK_AIR {
            r.attack_seen = Some(now);
        }
        let stick = r.plan.map_or(0, |p| p.stick) * STICK;
        let kind = air_kind(&r.attack);
        publish(pad(held, stick), Some(kind), r, now);
        r.last_stick = stick.signum();
        if now.wrapping_sub(attacked) >= ATTACK_DONE_FRAMES || (!in_air && now > attacked + 1) {
            partner::publish(MappedInputs::empty(), None);
            return Some(outcome(r));
        }
        return None;
    }

    // Between the double jump's press and its first frame the plan stays as it is: planned again from here, the next frame would
    // be the double jump's, which sets the speed across, and a plan from the air doesn't know of one already pressed.
    let double_pending = r.double_on > 0 && airborne + 1 == r.double_on as i64;
    if airborne >= 1 && !r.blind && !double_pending {
        // Plan again from where the partner really is, against the same predicted flight. On the frame its double jump shows, it
        // moved with its old speed across, and the double jump has just set the new one: that's what the next frame moves with.
        let start = Instant::now();
        let tick = system_tick();
        let vx = if r.double_on > 0 && airborne as u32 == r.double_on { KIT.double_speed * r.double_stick as f32 } else { vx };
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
        let mut cost = NO_COST;
        let replanned = {
            let kit = r.kit();
            plan_costed(&kit, partner, lr, &r.target_from(now), 1, &mut cost)
        };
        if let Some(p) = replanned {
            r.plan = Some(p.plan);
            r.plan_miss = p.miss;
            r.plan_frame = now;
            r.replans += 1;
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
        with_double(&KIT, &base, p.double_on, &mut r.hop_table);
        r.double_on = p.double_on;
        r.double_stick = stick.signum();
        publish(pad(JUMP, stick), None, r, now);
        return None;
    }
    if shows_on >= p.attack_on {
        r.attack_frame = Some(now + 1);
        let buttons = Buttons::from_bits_truncate(ATTACK.bits() | held.bits());
        let kind = air_kind(&r.attack);
        publish(pad(buttons, stick), Some(kind), r, now);
    } else {
        publish(pad(held, stick), None, r, now);
    }
    None
}

/// A pass-by-pass figure for the drill log: full hop/short hop/running start/double jump.
fn quad(a: [u32; 4]) -> String {
    format!("{}/{}/{}/{}", a[0], a[1], a[2], a[3])
}

/// What this rep chose and did, for the drill log's header.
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
         first_input={} jump={} attack={} attack_seen={} jump_on={} run={} run_hold={} short={} double_on={} jumps={} short_done={} double_done={} \
         stick={} attack_on={} hit_on={} hit_frame={} margin={:.3} robust={} deep={} miss={} \
         last_miss={} last_stick={} last_attack_on={} replans={} blind={} hit={} dealt={:.2} sent_x={:.4} p1_x={:.3} \
         target_x={:.3} landed={} target_percent={:.2} weight={:.2} stun0={:.3} motion={:#x} shapes={}/{} hit_shape={} \
         remembered={} predict_us={} plan_us={} replan_us={} cost_us={} cost_setup={} cost_outside={} cost_arcs={} cost_trials={} cost_skipped={} cost_checks={} \
         recost_us={} recost_arcs={} recost_trials={} recost_skipped={} recost_checks={} plan_tick={} replan_tick={} watch={} target_entry={} taken={} busy={} why={} decided_status={} \
         attacker_color={} from_air={} start_vx={:.4} tries={} turn={} held_at={} let_go_at={} status_at_hit={} move={} moves={} result={}",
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
        r.run_hold as i32,
        plan.map_or(0, |p| p.short as i32),
        plan.map_or(0, |p| p.double_on),
        match r.jumps {
            Jumps::Auto => "auto",
            Jumps::Full => "full",
            Jumps::Short => "short",
            Jumps::Double => "double",
        },
        r.short as i32,
        r.double_on,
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
        r.blind as i32,
        opt(r.hit.map(|h| h.0)),
        r.hit.map_or(0.0, |h| h.1),
        r.sent_x.unwrap_or(0.0),
        r.p1_x,
        r.target_x,
        opt(r.target_landed_at),
        r.target_percent,
        r.target_weight,
        r.stun.first().copied().unwrap_or(-1.0),
        r.target_motion,
        r.shapes.iter().filter(|s| s.is_some()).count(),
        r.shapes.len(),
        plan.map_or(-1, |p| {
            let i = (p.hit_on as usize + r.plan_frame.saturating_sub(r.launch_final.unwrap_or(0)) as usize).saturating_sub(1);
            r.shapes.get(i).map_or(-1, |s| s.is_some() as i64)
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
        move_name(&r.attack).0,
        match r.moves {
            PartnerMove::FORWARD_AIR => "fair",
            PartnerMove::BACK_AIR => "bair",
            PartnerMove::FAIR_SWEET_SPOT => "fair_sweet",
            PartnerMove::BAIR_SWEET_SPOT => "bair_sweet",
            _ => "auto",
        },
        r.result,
    )
}
