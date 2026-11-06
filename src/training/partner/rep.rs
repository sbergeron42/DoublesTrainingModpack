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
use smash::lib::lua_const::*;

use crate::common::input::MappedInputs;
use crate::training::{doubles, frame_counter, partner, save_states};

const NUM_ENTRIES: usize = 4;
const PATH: &str = "sd:/ultimate/TrainingModpack/partner_reps.log";
const MAX_RECORDS: usize = NUM_ENTRIES * 60 * 30; // 30 seconds of four fighters
const REQUEST_TIMEOUT_FRAMES: u32 = 30; // save states may be turned off
const SETTLE_TIMEOUT_FRAMES: u32 = 180;
const AT_REST_SPEED: f32 = 0.001;
const WRITER_POLL: Duration = Duration::from_millis(200);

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
    damage: f32,
    lr: f32,
    stick_x: f32,
    stick_y: f32,
    hitboxes: u8,
    stopped: bool,
}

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
static QUEUE: Mutex<Vec<(String, Vec<Record>)>> = Mutex::new(Vec::new());
static WRITER_STARTED: AtomicBool = AtomicBool::new(false);

/// How many reps have begun.
pub fn count() -> u32 {
    REP.load(Relaxed)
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

pub fn set_logging(on: bool) {
    LOGGING.store(on, Relaxed);
    if on && !WRITER_STARTED.swap(true, Relaxed) {
        std::thread::spawn(writer_loop);
    }
}

fn writer_loop() {
    loop {
        std::thread::sleep(WRITER_POLL);
        let finished = QUEUE.lock().map(|mut q| core::mem::take(&mut *q)).unwrap_or_default();
        for (header, records) in finished {
            write_rep(header, records);
        }
    }
}

/// Starts a rep: the partner lets go of the stick, and the scene resets through the save state slot.
pub fn begin() {
    partner::publish(MappedInputs::empty(), None);
    REP.fetch_add(1, Relaxed);
    BEGIN_FRAME.store(frame_counter::ingame_frames(), Relaxed);
    LOAD_SEEN.store(false, Relaxed);
    SETTLE_TIMED_OUT.store(false, Relaxed);
    AT_REST.iter().for_each(|rest| rest.store(false, Relaxed));
    save_states::request_load();
    set_state(RepState::Resetting);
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
    let header = format!(
        "REP rep={} begin={} ready={} end={} reason={} settle_timeout={} records={} dropped={}",
        REP.load(Relaxed),
        BEGIN_FRAME.load(Relaxed),
        READY_FRAME.load(Relaxed),
        frame_counter::ingame_frames(),
        reason,
        SETTLE_TIMED_OUT.load(Relaxed) as i32,
        records.len(),
        DROPPED.swap(0, Relaxed),
    );
    if let Ok(mut queue) = QUEUE.lock() {
        queue.push((header, records));
    }
}

fn write_rep(header: String, mut records: Vec<Record>) {
    let mut text = String::with_capacity(records.len() * 90 + header.len() + 2);
    text.push_str(&header);
    text.push('\n');
    for r in &records {
        text.push_str(&format!(
            "f={} e={} nana={} s={} sit={} m={:#x} x={:.4} y={:.4} vx={:.4} vy={:.4} d={:.2} lr={} sx={:.3} sy={:.3} h={:#x} stop={}\n",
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
            r.damage,
            r.lr,
            r.stick_x,
            r.stick_y,
            r.hitboxes,
            r.stopped as u8,
        ));
    }
    if let Ok(mut f) = std::fs::OpenOptions::new().create(true).append(true).open(PATH) {
        let _ = f.write_all(text.as_bytes());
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
                !save_states::entry_is_active(e) || doubles::is_human_entry(e) || AT_REST[e as usize].load(Relaxed)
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
        damage: DamageModule::damage(module_accessor, 0),
        lr: PostureModule::lr(module_accessor),
        stick_x: ControlModule::get_stick_x(module_accessor),
        stick_y: ControlModule::get_stick_y(module_accessor),
        hitboxes,
        stopped: StopModule::is_stop(module_accessor),
    };
    if let Ok(mut records) = RECORDS.lock() {
        if records.len() < MAX_RECORDS {
            records.push(record);
        } else {
            DROPPED.fetch_add(1, Relaxed);
        }
    }
}
