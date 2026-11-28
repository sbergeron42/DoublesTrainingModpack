//! One rep of a drill: reset the scene through the save state slot, wait for everyone to be at rest, run, end.
//!
//! The drill log keeps every fighter's state per frame in memory and hands it to one writer thread when a rep ends, so a
//! rep's frames aren't spent on file writes. It's off unless something turns it on.
//!
//! One thread, for good: a thread for each rep aborted the game on the 60th (nn::os::CreateThread, 2003-0013, on Switch).

use core::sync::atomic::{AtomicBool, AtomicI32, AtomicU32, AtomicU8, Ordering::Relaxed};
use std::io::Write;
use std::sync::Mutex;
use std::time::Duration;

use smash::app::{self, lua_bind::*, BattleObjectModuleAccessor};
use smash::hash40;
use smash::lib::lua_const::*;

use crate::common::input::MappedInputs;
use crate::training::{doubles, frame_counter, partner, save_states};

const NUM_ENTRIES: usize = 4;
const PATH: &str = "sd:/ultimate/TrainingModpack/partner_reps.log";
const MAX_RECORDS: usize = NUM_ENTRIES * 60 * 30; // 30 seconds of four fighters
const REQUEST_TIMEOUT_FRAMES: u32 = 30; // save states may be turned off
const SETTLE_TIMEOUT_FRAMES: u32 = 180;
// A CPU the partner isn't playing may be on an active behavior and never come to rest. From a load, one that does takes 3 to 6
// frames on the Switch, or up to 23 coming out of a crouch.
const OTHER_CPU_SETTLE_FRAMES: u32 = 25;
const AT_REST_SPEED: f32 = 0.001;
const WRITER_POLL: Duration = Duration::from_millis(200);
const WRITE_TRIES: u32 = 300;

#[derive(Clone, Copy, PartialEq, Debug)]
#[repr(u8)]
pub enum RepState {
    Idle = 0,
    Resetting = 1,
    Settling = 2,
    Running = 3,
}

#[derive(Clone, Copy)]
struct Record {
    frame: u32,
    entry: u8,
    nana: bool,
    status: i32,
    situation: i32,
    motion: u64,
    x: f32,
    y: f32,
    vx: f32,
    vy: f32,
    launch_x: f32,
    launch_y: f32,
    damage: f32,
    lr: f32,
    stick_x: f32,
    stick_y: f32,
    clatter: f32,
    hitboxes: u8,
    stopped: bool,
    // For the flight prediction (step 4): the gravity energy alone, the game's launch speed-up (its flag, the factor
    // now and its maximum), hitstun (the fighter's and the damage status's), and the fighter's gravity and fall speed.
    gravity_y: f32,
    speed_up: bool,
    speed_up_mag: f32,
    speed_up_max_mag: f32,
    reaction_frame: f32,
    reaction_frame_last: f32,
    status_reaction_frame: f32,
    air_accel_y: f32,
    fall_speed: f32,
    // The gravity energy object's first GRAVITY_WORDS words, while launched or in hitstun: to find where the game keeps
    // the gravity and fall cap it uses for this flight (it changes them for some launches).
    gravity_raw: Option<[u32; GRAVITY_WORDS]>,
    // The jostle energy object's first GRAVITY_WORDS words, on the same frames (je=): it holds a normal and a pushed speed, each
    // with its own brake, which the flight model now reads (training_mod_partner::predict::JostleParts, 2026-11-15).
    jostle_raw: Option<[u32; GRAVITY_WORDS]>,
    // The other kinetic energies' speeds (x, y), on the same frames: a hit moves its target by something more. Also on any frame in
    // the air: Captain Falcon rises 3.1 on an aerial's first frame, and which energy (if any) moves him is the question (SSBU
    // Reversing Agent docs/PARTNER_DI.md).
    energies: Option<[f32; ENERGY_SPEEDS]>,
    // In the air: its ground collision shape (GroundModule::get_rhombus, false then true: x, y, z, w each), the shape's offset (x,
    // y) and its correct kind (gr=), for the same question.
    ground: Option<[f32; GROUND_WORDS]>,
}

const GROUND_WORDS: usize = 11;

const ENERGY_SPEEDS: usize = 12;

const GRAVITY_WORDS: usize = 36;

static STATE: AtomicU8 = AtomicU8::new(RepState::Idle as u8);
static REP: AtomicU32 = AtomicU32::new(0);
static BEGIN_FRAME: AtomicU32 = AtomicU32::new(0);
static READY_FRAME: AtomicU32 = AtomicU32::new(0);
static LOAD_SEEN: AtomicBool = AtomicBool::new(false);
static SETTLE_TIMED_OUT: AtomicBool = AtomicBool::new(false);
static LAST_STEP_FRAME: AtomicU32 = AtomicU32::new(0);
static AT_REST: [AtomicBool; NUM_ENTRIES] = [
    AtomicBool::new(true),
    AtomicBool::new(true),
    AtomicBool::new(true),
    AtomicBool::new(true),
];
static LOGGING: AtomicBool = AtomicBool::new(false);
static DROPPED: AtomicU32 = AtomicU32::new(0);
static LAST_LOG_FRAME: [AtomicI32; NUM_ENTRIES * 2] = [
    AtomicI32::new(-1),
    AtomicI32::new(-1),
    AtomicI32::new(-1),
    AtomicI32::new(-1),
    AtomicI32::new(-1),
    AtomicI32::new(-1),
    AtomicI32::new(-1),
    AtomicI32::new(-1),
];
static RECORDS: Mutex<Vec<Record>> = Mutex::new(Vec::new());
// A finished buffer comes back here from the writer thread, so the next rep doesn't have to allocate one.
static SPARE: Mutex<Vec<Record>> = Mutex::new(Vec::new());
// Finished reps waiting for the writer thread.
static QUEUE: Mutex<Vec<(String, Vec<String>, Vec<Record>)>> = Mutex::new(Vec::new());
// Lines other code adds to this rep's log, written after its header: the flight predictions (`predict`).
static NOTES: Mutex<Vec<String>> = Mutex::new(Vec::new());
static WRITER_STARTED: AtomicBool = AtomicBool::new(false);
// What the drill chose for this rep, for the log.
static DETAIL: Mutex<String> = Mutex::new(String::new());
// A number a test sets to mark which part of a run each rep belongs to (0: none).
static TAG: AtomicU32 = AtomicU32::new(0);

pub fn set_tag(tag: u32) {
    TAG.store(tag, Relaxed);
}

/// This rep's tag (`set_tag`).
pub fn tag() -> u32 {
    TAG.load(Relaxed)
}

/// Partner test batches (the recomp lane's one boot, many pairs, 2026-11-18): a new match's rep state as a fresh boot has
/// it. Finished reps still queued for the writer thread stay queued (they are the last pair's).
#[cfg(feature = "partner_test")]
pub fn new_match() {
    STATE.store(RepState::Idle as u8, Relaxed);
    REP.store(0, Relaxed);
    BEGIN_FRAME.store(0, Relaxed);
    READY_FRAME.store(0, Relaxed);
    LOAD_SEEN.store(false, Relaxed);
    SETTLE_TIMED_OUT.store(false, Relaxed);
    LAST_STEP_FRAME.store(0, Relaxed);
    for a in &AT_REST {
        a.store(true, Relaxed);
    }
    LOGGING.store(false, Relaxed);
    DROPPED.store(0, Relaxed);
    for f in &LAST_LOG_FRAME {
        f.store(-1, Relaxed);
    }
    if let Ok(mut r) = RECORDS.lock() {
        r.clear();
    }
    if let Ok(mut n) = NOTES.lock() {
        n.clear();
    }
    if let Ok(mut d) = DETAIL.lock() {
        d.clear();
    }
    TAG.store(0, Relaxed);
}

/// How many reps have begun.
pub fn count() -> u32 {
    REP.load(Relaxed)
}

/// The frame the last rep started running on.
pub fn ready_frame() -> u32 {
    READY_FRAME.load(Relaxed)
}

pub fn state() -> RepState {
    match STATE.load(Relaxed) {
        1 => RepState::Resetting,
        2 => RepState::Settling,
        3 => RepState::Running,
        _ => RepState::Idle,
    }
}

fn set_state(state: RepState) {
    STATE.store(state as u8, Relaxed);
}

pub fn logging() -> bool {
    LOGGING.load(Relaxed)
}

/// What this rep's header says about the drill.
pub fn set_detail(detail: String) {
    if let Ok(mut d) = DETAIL.lock() {
        *d = detail;
    }
}

pub fn set_logging(on: bool) {
    LOGGING.store(on, Relaxed);
    if on && !WRITER_STARTED.swap(true, Relaxed) {
        std::thread::spawn(writer_loop);
    }
}

fn writer_loop() {
    loop {
        std::thread::sleep(WRITER_POLL);
        write_queued();
    }
}

// Held while reps are taken off the queue and written, so write_now returns only once every rep ended so far is on the SD.
static WRITING: Mutex<()> = Mutex::new(());

fn write_queued() {
    let _writing = WRITING.lock();
    let finished = QUEUE.lock().map(|mut q| core::mem::take(&mut *q)).unwrap_or_default();
    for (header, notes, records) in finished {
        write_rep(header, notes, records);
    }
}

/// Writes the reps that have ended, now, on this thread: a test run's rep list is done, and its log has to be complete on the
/// SD before the run is told so (test_script.rs mark_list_done).
#[cfg(feature = "partner_test")]
pub fn write_now() {
    write_queued();
}

/// Starts a rep: the partner lets go of the stick, and the scene resets through the save state slot.
pub fn begin() {
    start();
    save_states::request_load();
}

/// Starts a rep from a load that's already under way: the Load State combo, say.
pub fn begin_from_load() {
    start();
    LOAD_SEEN.store(true, Relaxed);
}

/// Starts a rep with no reset: At The Hit logs an exchange from the hit on, in the middle of play.
pub fn begin_watched() {
    // The partner is still a CPU here: there's no input of ours to clear.
    mark_started();
    READY_FRAME.store(frame_counter::ingame_frames(), Relaxed);
    set_state(RepState::Running);
}

fn start() {
    partner::publish(MappedInputs::empty(), None);
    mark_started();
}

fn mark_started() {
    REP.fetch_add(1, Relaxed);
    BEGIN_FRAME.store(frame_counter::ingame_frames(), Relaxed);
    LOAD_SEEN.store(false, Relaxed);
    SETTLE_TIMED_OUT.store(false, Relaxed);
    AT_REST.iter().for_each(|rest| rest.store(false, Relaxed));
    set_state(RepState::Resetting);
    #[cfg(feature = "partner_hs_probe")]
    if let (Ok(mut early), Ok(mut notes)) = (EARLY.lock(), NOTES.lock()) {
        notes.extend(early.drain(..));
    }
}

/// Ends a rep, with a word on how it ended for the log.
pub fn end(reason: &'static str) {
    if state() == RepState::Idle {
        return;
    }
    set_state(RepState::Idle);
    partner::publish(MappedInputs::empty(), None);
    if !LOGGING.load(Relaxed) {
        return;
    }
    let spare = SPARE.lock().map(|mut s| core::mem::take(&mut *s)).unwrap_or_default();
    let records = RECORDS.lock().map(|mut r| core::mem::replace(&mut *r, spare)).unwrap_or_default();
    let detail = DETAIL.lock().map(|mut d| core::mem::take(&mut *d)).unwrap_or_default();
    let header = format!(
        "REP rep={} tag={} begin={} ready={} end={} reason={} settle_timeout={} records={} dropped={} {}",
        REP.load(Relaxed),
        TAG.load(Relaxed),
        BEGIN_FRAME.load(Relaxed),
        READY_FRAME.load(Relaxed),
        frame_counter::ingame_frames(),
        reason,
        SETTLE_TIMED_OUT.load(Relaxed) as i32,
        records.len(),
        DROPPED.swap(0, Relaxed),
        detail,
    );
    let notes = NOTES.lock().map(|mut n| core::mem::take(&mut *n)).unwrap_or_default();
    if let Ok(mut queue) = QUEUE.lock() {
        queue.push((header, notes, records));
    }
}

/// Lines noted before the rep began (`note_early`), moved into its notes when it begins (`mark_started`). TAIGA-1-US-21: the HS
/// lines from your move's start, before At The Hit begins the rep at the hit. Feature `partner_hs_probe`.
#[cfg(feature = "partner_hs_probe")]
static EARLY: Mutex<Vec<String>> = Mutex::new(Vec::new());

/// `note`, or while no rep is running, kept (the last 400) for the next rep to begin.
#[cfg(feature = "partner_hs_probe")]
pub fn note_early(line: String) {
    if state() != RepState::Idle {
        note(line);
        return;
    }
    if !LOGGING.load(Relaxed) {
        return;
    }
    if let Ok(mut early) = EARLY.lock() {
        if early.len() >= 400 {
            early.remove(0);
        }
        early.push(line);
    }
}

/// Adds a line to this rep's log, if one is being kept.
pub fn note(line: String) {
    if LOGGING.load(Relaxed) && state() != RepState::Idle {
        if let Ok(mut notes) = NOTES.lock() {
            notes.push(line);
        }
    }
}

fn write_rep(header: String, notes: Vec<String>, mut records: Vec<Record>) {
    let mut text = String::with_capacity(records.len() * 200 + header.len() + 2);
    text.push_str(&header);
    text.push('\n');
    for line in &notes {
        text.push_str(line);
        text.push('\n');
    }
    for r in &records {
        text.push_str(&format!(
            "f={} e={} nana={} s={} sit={} m={:#x} x={:.4} y={:.4} vx={:.4} vy={:.4} lx={:.4} ly={:.4} d={:.2} lr={} sx={:.3} sy={:.3} c={:.1} h={:#x} stop={} gy={:.5} su={} mag={:.5} mmag={:.5} rf={:.3} rfl={:.3} srf={:.3} g={:.5} fs={:.5}\n",
            r.frame,
            r.entry,
            r.nana as u8,
            r.status,
            r.situation,
            r.motion,
            r.x,
            r.y,
            r.vx,
            r.vy,
            r.launch_x,
            r.launch_y,
            r.damage,
            r.lr,
            r.stick_x,
            r.stick_y,
            r.clatter,
            r.hitboxes,
            r.stopped as u8,
            r.gravity_y,
            r.speed_up as u8,
            r.speed_up_mag,
            r.speed_up_max_mag,
            r.reaction_frame,
            r.reaction_frame_last,
            r.status_reaction_frame,
            r.air_accel_y,
            r.fall_speed,
        ));
        if let Some(words) = &r.jostle_raw {
            text.pop();
            text.push_str(" je=");
            for (i, w) in words.iter().enumerate() {
                if i > 0 {
                    text.push(',');
                }
                text.push_str(&format!("{:08x}", w));
            }
            text.push('\n');
        }
        if let Some(words) = &r.gravity_raw {
            text.pop();
            text.push_str(" ge=");
            for (i, w) in words.iter().enumerate() {
                if i > 0 {
                    text.push(',');
                }
                text.push_str(&format!("{:08x}", w));
            }
            text.push('\n');
        }
        // Control, motion, stop, jostle, wind, ground movement: x then y.
        if let Some(speeds) = &r.energies {
            text.pop();
            text.push_str(" en=");
            for (i, v) in speeds.iter().enumerate() {
                if i > 0 {
                    text.push(',');
                }
                text.push_str(&format!("{:.4}", v));
            }
            text.push('\n');
        }
        if let Some(words) = &r.ground {
            text.pop();
            text.push_str(" gr=");
            for (i, v) in words.iter().enumerate() {
                if i > 0 {
                    text.push(',');
                }
                text.push_str(&format!("{:.4}", v));
            }
            text.push('\n');
        }
    }
    // Something else can hold the file for a while, an FTP read for one: on the Switch that cost 12 reps in 200.
    for _ in 0..WRITE_TRIES {
        if let Ok(mut f) = std::fs::OpenOptions::new().create(true).append(true).open(PATH) {
            let _ = f.write_all(text.as_bytes());
            break;
        }
        std::thread::sleep(WRITER_POLL);
    }
    records.clear();
    if let Ok(mut spare) = SPARE.lock() {
        if spare.capacity() < records.capacity() {
            *spare = records;
        }
    }
}

/// How the state moves on: once per frame, from whichever fighter's hook comes first.
unsafe fn step(frame: u32) {
    let begun = frame.wrapping_sub(BEGIN_FRAME.load(Relaxed));
    match state() {
        RepState::Resetting => {
            let loading = save_states::is_loading();
            if loading {
                LOAD_SEEN.store(true, Relaxed);
            } else if LOAD_SEEN.load(Relaxed) || begun > REQUEST_TIMEOUT_FRAMES {
                set_state(RepState::Settling);
            }
        }
        RepState::Settling => {
            // A human may already be moving again. That's theirs to do, and it mustn't change when the rep starts.
            let all_at_rest = (1..NUM_ENTRIES as i32).all(|e| {
                !save_states::entry_is_active(e)
                    || doubles::is_human_entry(e)
                    || AT_REST[e as usize].load(Relaxed)
                    || (!partner::owns(e) && begun > OTHER_CPU_SETTLE_FRAMES)
            });
            let timed_out = begun > SETTLE_TIMEOUT_FRAMES;
            if all_at_rest || timed_out {
                SETTLE_TIMED_OUT.store(timed_out, Relaxed);
                READY_FRAME.store(frame, Relaxed);
                set_state(RepState::Running);
            }
        }
        _ => {}
    }
}

/// From the fighter hook. Does nothing between reps.
pub unsafe fn on_fighter_hook(module_accessor: &mut BattleObjectModuleAccessor) {
    if state() == RepState::Idle {
        return;
    }
    let frame = frame_counter::ingame_frames();
    if LAST_STEP_FRAME.swap(frame, Relaxed) != frame {
        step(frame);
    }
    let entry = WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    if !(0..NUM_ENTRIES as i32).contains(&entry) {
        return;
    }
    let nana = app::utility::get_kind(module_accessor) == *FIGHTER_KIND_NANA;
    // The hook repeats when a status changes: the first call each frame counts.
    let slot = entry as usize + if nana { NUM_ENTRIES } else { 0 };
    if LAST_LOG_FRAME[slot].swap(frame as i32, Relaxed) == frame as i32 {
        return;
    }
    let vx = KineticModule::get_sum_speed_x(module_accessor, *KINETIC_ENERGY_RESERVE_ATTRIBUTE_MAIN);
    let vy = KineticModule::get_sum_speed_y(module_accessor, *KINETIC_ENERGY_RESERVE_ATTRIBUTE_MAIN);
    if !nana {
        AT_REST[entry as usize].store(vx.abs() < AT_REST_SPEED && vy.abs() < AT_REST_SPEED, Relaxed);
    }
    if !LOGGING.load(Relaxed) {
        return;
    }
    let mut hitboxes = 0u8;
    for id in 0..8 {
        if AttackModule::is_attack(module_accessor, id, false) {
            hitboxes |= 1 << id;
        }
    }
    // A launch isn't in the speeds above: it's the damage energy.
    let damage_energy = KineticModule::get_energy(module_accessor, *FIGHTER_KINETIC_ENERGY_ID_DAMAGE) as *mut app::KineticEnergy;
    let gravity_energy = KineticModule::get_energy(module_accessor, *FIGHTER_KINETIC_ENERGY_ID_GRAVITY) as *const u32;
    let launched = KineticEnergy::get_speed_x(damage_energy) != 0.0 || KineticEnergy::get_speed_y(damage_energy) != 0.0;
    let in_hitstun = WorkModule::get_float(module_accessor, *FIGHTER_INSTANCE_WORK_ID_FLOAT_DAMAGE_REACTION_FRAME) > 0.0;
    let jostle_energy = KineticModule::get_energy(module_accessor, *FIGHTER_KINETIC_ENERGY_ID_JOSTLE) as *const u32;
    let jostle_raw = if (launched || in_hitstun) && !jostle_energy.is_null() {
        let mut words = [0u32; GRAVITY_WORDS];
        for (i, w) in words.iter_mut().enumerate() {
            *w = core::ptr::read_volatile(jostle_energy.add(i));
        }
        Some(words)
    } else {
        None
    };
    let gravity_raw = if (launched || in_hitstun) && !gravity_energy.is_null() {
        let mut words = [0u32; GRAVITY_WORDS];
        for (i, w) in words.iter_mut().enumerate() {
            *w = core::ptr::read_volatile(gravity_energy.add(i));
        }
        Some(words)
    } else {
        None
    };
    let aloft = StatusModule::situation_kind(module_accessor) == *SITUATION_KIND_AIR;
    let energies = if launched || in_hitstun || aloft {
        let ids = [
            *FIGHTER_KINETIC_ENERGY_ID_CONTROL,
            *FIGHTER_KINETIC_ENERGY_ID_MOTION,
            *FIGHTER_KINETIC_ENERGY_ID_STOP,
            *FIGHTER_KINETIC_ENERGY_ID_JOSTLE,
            *FIGHTER_KINETIC_ENERGY_ID_ENV_WIND,
            *FIGHTER_KINETIC_ENERGY_ID_GROUND_MOVEMENT,
        ];
        let mut speeds = [0f32; ENERGY_SPEEDS];
        for (i, id) in ids.iter().enumerate() {
            let energy = KineticModule::get_energy(module_accessor, *id) as *mut app::KineticEnergy;
            if !energy.is_null() {
                speeds[2 * i] = KineticEnergy::get_speed_x(energy);
                speeds[2 * i + 1] = KineticEnergy::get_speed_y(energy);
            }
        }
        Some(speeds)
    } else {
        None
    };
    let ground = if aloft {
        let a = *GroundModule::get_rhombus(module_accessor, false);
        let b = *GroundModule::get_rhombus(module_accessor, true);
        Some([
            a.x,
            a.y,
            a.z,
            a.w,
            b.x,
            b.y,
            b.z,
            b.w,
            GroundModule::get_offset_x(module_accessor),
            GroundModule::get_offset_y(module_accessor),
            GroundModule::get_correct(module_accessor) as f32,
        ])
    } else {
        None
    };
    let record = Record {
        frame,
        entry: entry as u8,
        nana,
        status: StatusModule::status_kind(module_accessor),
        situation: StatusModule::situation_kind(module_accessor),
        motion: MotionModule::motion_kind(module_accessor),
        x: PostureModule::pos_x(module_accessor),
        y: PostureModule::pos_y(module_accessor),
        vx,
        vy,
        launch_x: KineticEnergy::get_speed_x(damage_energy),
        launch_y: KineticEnergy::get_speed_y(damage_energy),
        damage: DamageModule::damage(module_accessor, 0),
        lr: PostureModule::lr(module_accessor),
        stick_x: ControlModule::get_stick_x(module_accessor),
        stick_y: ControlModule::get_stick_y(module_accessor),
        clatter: if crate::common::is_in_clatter(module_accessor) {
            ControlModule::get_clatter_time(module_accessor, 0)
        } else {
            0.0
        },
        hitboxes,
        stopped: StopModule::is_stop(module_accessor),
        gravity_y: KineticEnergy::get_speed_y(
            KineticModule::get_energy(module_accessor, *FIGHTER_KINETIC_ENERGY_ID_GRAVITY) as *mut app::KineticEnergy,
        ),
        speed_up: WorkModule::is_flag(module_accessor, *FIGHTER_INSTANCE_WORK_ID_FLAG_DAMAGE_SPEED_UP),
        speed_up_mag: WorkModule::get_float(module_accessor, *FIGHTER_INSTANCE_WORK_ID_FLOAT_DAMAGE_SPEED_UP_MAG),
        speed_up_max_mag: WorkModule::get_float(module_accessor, *FIGHTER_INSTANCE_WORK_ID_FLOAT_DAMAGE_SPEED_UP_MAX_MAG),
        reaction_frame: WorkModule::get_float(module_accessor, *FIGHTER_INSTANCE_WORK_ID_FLOAT_DAMAGE_REACTION_FRAME),
        reaction_frame_last: WorkModule::get_float(
            module_accessor,
            *FIGHTER_INSTANCE_WORK_ID_FLOAT_DAMAGE_REACTION_FRAME_LAST,
        ),
        status_reaction_frame: WorkModule::get_float(module_accessor, *FIGHTER_STATUS_DAMAGE_WORK_FLOAT_REACTION_FRAME),
        air_accel_y: WorkModule::get_param_float(module_accessor, hash40("air_accel_y"), 0),
        fall_speed: WorkModule::get_param_float(module_accessor, hash40("air_speed_y_stable"), 0),
        gravity_raw,
        jostle_raw,
        energies,
        ground,
    };
    if let Ok(mut records) = RECORDS.lock() {
        if records.len() < MAX_RECORDS {
            records.push(record);
        } else {
            DROPPED.fetch_add(1, Relaxed);
        }
    }
}
