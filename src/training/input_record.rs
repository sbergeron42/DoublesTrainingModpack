use std::cmp::Ordering;

use core::sync::atomic::{AtomicBool, AtomicI32, AtomicU8, AtomicUsize, AtomicU32, Ordering as AtomicOrdering};

use skyline::nn::ui2d::ResColor;
use smash::app::{lua_bind::*, utility, BattleObjectModuleAccessor};
use smash::lib::lua_const::*;

use InputRecordState::*;
use PossessionState::*;

use crate::common::consts::{CURRENT_CPU_ENTRY_ID, FighterId, HitstunPlayback, OnOff, RecordTrigger};
use crate::common::input::*;
use crate::common::offsets::OFFSET_SET_CPU_CONTROLS;
use crate::common::{button_config, is_training_mode};
use crate::common::{is_in_hitstun, is_in_shieldstun, try_get_module_accessor, MENU};
use crate::training::{doubles, mash, partner};
use crate::training::ui::notifications::{clear_notification, color_notification};
use crate::{error, warn};

use training_mod_sync::*;

#[derive(PartialEq, Debug, Clone, Copy)]
#[repr(u8)]
pub enum InputRecordState {
    None = 0,
    Pause = 1,
    Record = 2,
}

impl InputRecordState {
    fn from_u8(v: u8) -> Self {
        match v {
            1 => Pause,
            2 => Record,
            _ => None,
        }
    }
}

#[derive(PartialEq, Debug, Clone, Copy)]
#[repr(u8)]
pub enum PossessionState {
    Player = 0,
    Cpu = 1,
    Lockout = 2,
    Standby = 3,
}

impl PossessionState {
    fn from_u8(v: u8) -> Self {
        match v {
            1 => Cpu,
            2 => Lockout,
            3 => Standby,
            _ => Player,
        }
    }
}

#[derive(PartialEq, Copy, Clone)]
pub enum StartingStatus {
    Aerial, // FIGHTER_STATUS_KIND_ATTACK_AIR TODO: This shouldn't happen without starting input recording in the air - when would we want this?
    // Probably should lock input recordings to either the ground or the air
    Airdodge, // FIGHTER_STATUS_KIND_ESCAPE_AIR, FIGHTER_STATUS_KIND_ESCAPE_AIR_SLIDE
    // Other statuses cannot be used to hitstun cancel via damage_fly_attack_frame/damage_fly_escape_frame
    // Some statuses can leave shield earlier though, so we should check for this
    SpecialHi,  // Up B: FIGHTER_STATUS_KIND_SPECIAL_HI,
    Jump,       // FIGHTER_STATUS_KIND_JUMP_SQUAT
    DoubleJump, //FIGHTER_STATUS_KIND_JUMP_AERIAL
    Spotdodge,  // FIGHTER_STATUS_KIND_ESCAPE
    Roll,       // FIGHTER_STATUS_KIND_ESCAPE_F, FIGHTER_STATUS_KIND_ESCAPE_B
    Grab,       // FIGHTER_STATUS_KIND_CATCH
    Other,
}

pub const STICK_NEUTRAL: f32 = 0.2;
pub const STICK_CLAMP_MULTIPLIER: f32 = 1.0 / 120.0; // 120.0 = CLAMP_MAX
const FINAL_RECORD_MAX: usize = 600; // Maximum length for input recording sequences (capacity)
const TOTAL_SLOT_COUNT: usize = 5; // Total number of input recording slots
const NUM_ENTRIES: usize = 4;
const LR_RIGHT_BITS: u32 = 0x3f800000; // 1.0f32.to_bits()
// A CPU counts as in the match if its control hook ran within this many frames. The game skips the hook during that
// CPU's hitlag and for a few frames at a KO (seen on 13.0.5).
const CPU_PRESENT_FRAMES: u32 = 120;

// Recording: P1 controls one CPU at a time, RECORD_ENTRY.
static INPUT_RECORD: AtomicU8 = AtomicU8::new(InputRecordState::None as u8);
static INPUT_RECORD_FRAME: AtomicUsize = AtomicUsize::new(0);
static POSSESSION: AtomicU8 = AtomicU8::new(PossessionState::Player as u8);
static LOCKOUT_FRAME: AtomicUsize = AtomicUsize::new(0);
static RECORD_ENTRY: AtomicI32 = AtomicI32::new(1);
static CURRENT_RECORD_SLOT: AtomicUsize = AtomicUsize::new(0);
static CURRENT_FRAME_LENGTH: AtomicUsize = AtomicUsize::new(60);

// What each slot was recorded with
const LR_RIGHT: AtomicU32 = AtomicU32::new(LR_RIGHT_BITS);
const NO_STATUS: AtomicI32 = AtomicI32::new(0);
static RECORDED_LR: [AtomicU32; TOTAL_SLOT_COUNT] = [LR_RIGHT; TOTAL_SLOT_COUNT]; // direction the CPU faced during recording
static STARTING_STATUS: [AtomicI32; TOTAL_SLOT_COUNT] = [NO_STATUS; TOTAL_SLOT_COUNT]; // First non-wait status in recording (for hitstun cancel)

/// One CPU's place in a playback. Each CPU has its own, so CPUs can play recordings at the same time.
struct CpuPlayback {
    active: AtomicBool,
    frame: AtomicUsize,
    slot: AtomicUsize,
    length: AtomicUsize,
    buffer: AtomicUsize,
    lr: AtomicU32, // direction the CPU faced at playback start
}

impl CpuPlayback {
    const fn new() -> Self {
        Self {
            active: AtomicBool::new(false),
            frame: AtomicUsize::new(0),
            slot: AtomicUsize::new(0),
            length: AtomicUsize::new(60),
            buffer: AtomicUsize::new(0),
            lr: AtomicU32::new(LR_RIGHT_BITS),
        }
    }

    fn stop(&self) {
        self.active.store(false, AtomicOrdering::Relaxed);
        self.frame.store(0, AtomicOrdering::Relaxed);
        self.buffer.store(0, AtomicOrdering::Relaxed);
    }
}

const IDLE_PLAYBACK: CpuPlayback = CpuPlayback::new();
static PLAYBACKS: [CpuPlayback; NUM_ENTRIES] = [IDLE_PLAYBACK; NUM_ENTRIES];

// The control hook runs once per CPU per frame in entry order, so a call for the same or a lower entry starts a new frame.
const NEVER: AtomicU32 = AtomicU32::new(0);
static LAST_CONTROL_ENTRY: AtomicI32 = AtomicI32::new(i32::MAX);
static CONTROL_FRAME: AtomicU32 = AtomicU32::new(0);
static CPU_LAST_CONTROL_FRAME: [AtomicU32; NUM_ENTRIES] = [NEVER; NUM_ENTRIES];
static RECORDING_HANDLED_FRAME: AtomicU32 = AtomicU32::new(0);

// Large arrays — keep as RwLock
pub static P1_FINAL_MAPPING: RwLock<[[MappedInputs; FINAL_RECORD_MAX]; TOTAL_SLOT_COUNT]> =
    RwLock::new([[{ MappedInputs::empty() }; FINAL_RECORD_MAX]; TOTAL_SLOT_COUNT]);
pub static P1_FRAME_LENGTH_MAPPING: RwLock<[usize; TOTAL_SLOT_COUNT]> =
    RwLock::new([60; TOTAL_SLOT_COUNT]);

// Helper functions for atomic enum/float access
fn load_input_record() -> InputRecordState {
    InputRecordState::from_u8(INPUT_RECORD.load(AtomicOrdering::Relaxed))
}
fn store_input_record(v: InputRecordState) {
    INPUT_RECORD.store(v as u8, AtomicOrdering::Relaxed);
}
fn load_possession() -> PossessionState {
    PossessionState::from_u8(POSSESSION.load(AtomicOrdering::Relaxed))
}
fn store_possession(v: PossessionState) {
    POSSESSION.store(v as u8, AtomicOrdering::Relaxed);
}
fn load_record_entry() -> i32 {
    RECORD_ENTRY.load(AtomicOrdering::Relaxed)
}
fn playback_of(entry: i32) -> Option<&'static CpuPlayback> {
    if entry < 0 {
        return Option::None;
    }
    PLAYBACKS.get(entry as usize)
}
fn any_active() -> bool {
    load_input_record() != None
        || PLAYBACKS.iter().any(|p| p.active.load(AtomicOrdering::Relaxed))
}
fn fighter_entry(module_accessor: &mut BattleObjectModuleAccessor) -> i32 {
    unsafe { WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID) }
}
fn accessor_for(entry: i32) -> Option<*mut BattleObjectModuleAccessor> {
    let fighter_id = match entry {
        0 => FighterId::Player,
        1 => FighterId::CPU,
        2 => FighterId::CPU2,
        3 => FighterId::CPU3,
        _ => return Option::None,
    };
    try_get_module_accessor(fighter_id)
}
/// Whether this player is a CPU in the current match.
fn cpu_is_present(entry: i32) -> bool {
    let last = CPU_LAST_CONTROL_FRAME[entry as usize].load(AtomicOrdering::Relaxed);
    last != 0
        && !doubles::is_human_entry(entry)
        && !partner::controls(entry)
        && CONTROL_FRAME.load(AtomicOrdering::Relaxed).wrapping_sub(last) < CPU_PRESENT_FRAMES
}

/// The CPU that records, and plays button and save state playback: the Recording CPU menu row if that CPU is in the
/// match, otherwise the first CPU.
pub fn recording_cpu() -> i32 {
    match read_with(&MENU, |m| m.recording_cpu).into_entry() {
        Some(entry) if cpu_is_present(entry) => entry,
        _ => (1..NUM_ENTRIES as i32).find(|e| cpu_is_present(*e)).unwrap_or(1),
    }
}

unsafe fn can_transition(module_accessor: *mut BattleObjectModuleAccessor, slot: usize) -> bool {
    let transition_term = into_transition_term(into_starting_status(STARTING_STATUS[slot].load(AtomicOrdering::Relaxed)));
    WorkModule::is_enable_transition_term(module_accessor, transition_term)
}

/// Starts a playback this CPU's profile queued. The current entry must be this CPU, for the mash queue.
unsafe fn should_mash_playback(entry: i32, cpu_module_accessor: *mut BattleObjectModuleAccessor) {
    if !mash::is_playback_queued() {
        return;
    }
    // playback is queued, so we might want to begin this frame
    let slot = mash::queued_playback_slot();
    let mut should_playback = false;
    // depending on our current status, we want to wait for different timings to begin playback

    // TODO: This isn't the best way to write this I'm sure, want to rewrite

    if is_in_hitstun(&mut *cpu_module_accessor) {
        // if we're in hitstun and want to enter the frame we start hitstop for SDI, start if we're in any damage status instantly
        if read_with(&MENU, |m| m.hitstun_playback) == HitstunPlayback::INSTANT {
            should_playback = true;
        }
        // if we want to wait until we exit hitstop and begin flying away for shield art etc, start if we're not in hitstop
        if read_with(&MENU, |m| m.hitstun_playback) == HitstunPlayback::HITSTOP
            && !StopModule::is_stop(cpu_module_accessor)
        {
            should_playback = true;
        }
        // if we're in hitstun and want to wait till FAF to act, then we want to match our starting status to the correct transition term to see if we can hitstun cancel
        if read_with(&MENU, |m| m.hitstun_playback) == HitstunPlayback::HITSTUN
            && can_transition(cpu_module_accessor, slot)
        {
            should_playback = true;
        }
    } else if is_in_shieldstun(&mut *cpu_module_accessor) {
        // TODO: Add instant shieldstun toggle for shield art out of electric hitstun? Idk that's so specific
        if can_transition(cpu_module_accessor, slot) {
            should_playback = true;
        }
    } else if can_transition(cpu_module_accessor, slot) {
        should_playback = true;
    }

    // how do we deal with buffering motion inputs out of shield? You can't complete them in one frame, but they can definitely be buffered during shield drop
    // probably need a separate standby setting for grounded, aerial, shield, where shield starts once you let go of shield, and aerial keeps you in the air?

    if should_playback {
        playback_for(entry, Some(slot));
    }
}

// TODO: set up a better match later and make this into one func

fn into_starting_status(status: i32) -> StartingStatus {
    if status == *FIGHTER_STATUS_KIND_ATTACK_AIR {
        return StartingStatus::Aerial;
    } else if (*FIGHTER_STATUS_KIND_ESCAPE_AIR..*FIGHTER_STATUS_KIND_ESCAPE_AIR_SLIDE)
        .contains(&status)
    {
        return StartingStatus::Airdodge;
    } else if status == *FIGHTER_STATUS_KIND_SPECIAL_HI {
        return StartingStatus::SpecialHi;
    } else if status == *FIGHTER_STATUS_KIND_JUMP_SQUAT {
        return StartingStatus::Jump;
    } else if status == *FIGHTER_STATUS_KIND_JUMP_AERIAL {
        return StartingStatus::DoubleJump;
    } else if status == *FIGHTER_STATUS_KIND_ESCAPE {
        return StartingStatus::Spotdodge;
    } else if (*FIGHTER_STATUS_KIND_ESCAPE_F..*FIGHTER_STATUS_KIND_ESCAPE_B).contains(&status) {
        return StartingStatus::Roll;
    } else if status == *FIGHTER_STATUS_KIND_CATCH {
        return StartingStatus::Grab;
    }
    StartingStatus::Other
}

fn into_transition_term(starting_status: StartingStatus) -> i32 {
    match starting_status {
        StartingStatus::Aerial => *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_ATTACK_AIR,
        StartingStatus::Airdodge => *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_ESCAPE_AIR,
        StartingStatus::Other => *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_SPECIAL_S, // placeholder - most likely don't want to use this in final build, and have a different set of checks
        StartingStatus::SpecialHi => *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_SPECIAL_HI,
        StartingStatus::Jump => *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_JUMP_SQUAT,
        StartingStatus::DoubleJump => *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_JUMP_AERIAL,
        StartingStatus::Spotdodge => *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_ESCAPE,
        StartingStatus::Roll => *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_ESCAPE_F,
        StartingStatus::Grab => *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_CATCH,
    }
}

/// Called from every CPU's fighter hook, which can run several times a frame: for each CPU, for Nana, and again on a
/// status change. The work runs once per frame.
pub unsafe fn handle_recording() {
    let frame = CONTROL_FRAME.load(AtomicOrdering::Relaxed);
    if RECORDING_HANDLED_FRAME.swap(frame, AtomicOrdering::Relaxed) == frame {
        return;
    }
    if let Some(player_module_accessor) = try_get_module_accessor(FighterId::Player) {
        if let Some(cpu_module_accessor) = accessor_for(load_record_entry()) {
            handle_recording_for_fighter(&mut *player_module_accessor);
            handle_recording_for_fighter(&mut *cpu_module_accessor);
        }
    }
}

unsafe fn handle_recording_for_fighter(module_accessor: &mut BattleObjectModuleAccessor) {
    // Allow this because sometimes we want to make sure our NNSDK doesn't have
    // an erroneous definition
    #[allow(clippy::unnecessary_cast)]
    let entry_id_int =
        WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID) as i32;
    let fighter_kind = utility::get_kind(module_accessor);
    let fighter_is_nana = fighter_kind == *FIGHTER_KIND_NANA;

    CURRENT_RECORD_SLOT.store(
        read_with(&MENU, |m| m.recording_slot).into_idx().unwrap_or(0),
        AtomicOrdering::Relaxed,
    );

    if entry_id_int == 0 && !fighter_is_nana {
        if button_config::combo_passes(button_config::ButtonCombo::InputPlayback) {
            playback(read_with(&MENU, |m| m.playback_button_slots).get_random().into_idx());
        } else if read_with(&MENU, |m| m.record_trigger).contains(&RecordTrigger::COMMAND)
            && button_config::combo_passes(button_config::ButtonCombo::InputRecord)
        {
            lockout_record();
        }
        let mut input_record = load_input_record();
        // A new match may not have the player a recording was on: without this, P1 would stay locked out.
        if input_record != None && !cpu_is_present(load_record_entry()) {
            store_input_record(None);
            store_possession(Player);
            INPUT_RECORD_FRAME.store(0, AtomicOrdering::Relaxed);
            input_record = None;
        }
        if !any_active() {
            clear_notification("Input Recording");
        }
        // Handle recording end
        let mut irf = INPUT_RECORD_FRAME.load(AtomicOrdering::Relaxed);
        if input_record == Record
            && irf >= CURRENT_FRAME_LENGTH.load(AtomicOrdering::Relaxed).saturating_sub(1)
        {
            store_possession(Player);
            reset_queued_playback(load_record_entry());

            // If we need to crop the recording for neutral input
            // INPUT_RECORD_FRAME must be > 0 to prevent bounding errors
            if read_with(&MENU, |m| m.recording_crop) == OnOff::ON && irf > 0 {
                while irf > 0 && is_input_neutral(irf - 1) {
                    // Discard frames at the end of the recording until the last frame with input
                    irf -= 1;
                }
                CURRENT_FRAME_LENGTH.store(irf, AtomicOrdering::Relaxed);
                let mut p1_frame_length_mapping = lock_write(&P1_FRAME_LENGTH_MAPPING);
                (*p1_frame_length_mapping)[CURRENT_RECORD_SLOT.load(AtomicOrdering::Relaxed)] = irf;
                drop(p1_frame_length_mapping);
            }

            store_input_record(None);
            INPUT_RECORD_FRAME.store(0, AtomicOrdering::Relaxed);
        }
        // Handle playback end, for each CPU
        for entry in 1..NUM_ENTRIES as i32 {
            let cpu = &PLAYBACKS[entry as usize];
            if cpu.active.load(AtomicOrdering::Relaxed) && !cpu_is_present(entry) {
                cpu.stop();
            }
            if cpu.active.load(AtomicOrdering::Relaxed)
                && cpu.frame.load(AtomicOrdering::Relaxed)
                    >= cpu.length.load(AtomicOrdering::Relaxed).saturating_sub(1)
            {
                reset_queued_playback(entry);
                if read_with(&MENU, |m| m.playback_loop) == OnOff::ON {
                    playback_for(entry, Some(cpu.slot.load(AtomicOrdering::Relaxed)));
                } else {
                    cpu.stop();
                }
            }
        }
        // Displays if the inputs from the current frame were a result of playback
        if load_possession() == Player {
            let starting = PLAYBACKS.iter().find(|cpu| {
                // can be either frame, seems like a thread issue
                cpu.active.load(AtomicOrdering::Relaxed) && cpu.frame.load(AtomicOrdering::Relaxed) <= 1
            });
            if let Some(cpu) = starting {
                clear_notification("Input Recording");
                color_notification(
                    "Input Recording".to_string(),
                    "Playback".to_owned(),
                    cpu.length.load(AtomicOrdering::Relaxed) as u32,
                    ResColor {
                        r: 0,
                        g: 0,
                        b: 0,
                        a: 255,
                    },
                );
            }
        }
    }

    // Handle Possession Coloring
    let possession = load_possession();
    let is_record_cpu = entry_id_int == load_record_entry();
    if is_record_cpu && possession == Lockout {
        clear_notification("Input Recording");
        color_notification(
            "Input Recording".to_string(),
            "Lockout".to_owned(),
            60,
            ResColor {
                r: 8,
                g: 8,
                b: 200,
                a: 255,
            },
        );
        set_color_rgb_2(
            module_accessor,
            0.0,
            0.0,
            1.0,
            *MODEL_COLOR_TYPE_COLOR_BLEND,
        );
    } else if is_record_cpu && possession == Standby {
        clear_notification("Input Recording");
        color_notification(
            "Input Recording".to_string(),
            "Standby".to_owned(),
            60,
            ResColor {
                r: 200,
                g: 8,
                b: 200,
                a: 255,
            },
        );
        set_color_rgb_2(
            module_accessor,
            1.0,
            0.0,
            1.0,
            *MODEL_COLOR_TYPE_COLOR_BLEND,
        );
    } else if is_record_cpu && possession == Cpu {
        clear_notification("Input Recording");
        color_notification(
            "Input Recording".to_string(),
            "Recording".to_owned(),
            60,
            ResColor {
                r: 200,
                g: 8,
                b: 8,
                a: 255,
            },
        );
        set_color_rgb_2(
            module_accessor,
            1.0,
            0.0,
            0.0,
            *MODEL_COLOR_TYPE_COLOR_BLEND,
        );
    }
}

/// Clears a playback this CPU's profile queued, which has now run. The mash queue is per entry.
fn reset_queued_playback(entry: i32) {
    let current = CURRENT_CPU_ENTRY_ID.swap(entry, AtomicOrdering::Relaxed);
    if mash::is_playback_queued() {
        mash::reset();
    }
    CURRENT_CPU_ENTRY_ID.store(current, AtomicOrdering::Relaxed);
}

pub unsafe fn lockout_record() {
    let entry = recording_cpu();
    let cpu_module_accessor = accessor_for(entry)
        .expect("Could not get CPU module accessor in lockout_record");
    RECORD_ENTRY.store(entry, AtomicOrdering::Relaxed);
    if let Some(cpu) = playback_of(entry) {
        cpu.stop();
    }
    let recording_duration = read_with(&MENU, |m| m.recording_duration).into_frames();
    let current_record_slot = CURRENT_RECORD_SLOT.load(AtomicOrdering::Relaxed);
    let mut p1_final_mapping = lock_write(&P1_FINAL_MAPPING);
    (*p1_final_mapping)[current_record_slot] = [{ MappedInputs::empty() }; FINAL_RECORD_MAX];
    drop(p1_final_mapping);
    let mut p1_frame_length_mapping = lock_write(&P1_FRAME_LENGTH_MAPPING);
    (*p1_frame_length_mapping)[current_record_slot] = recording_duration;
    drop(p1_frame_length_mapping);
    CURRENT_FRAME_LENGTH.store(recording_duration, AtomicOrdering::Relaxed);
    store_input_record(Pause);
    INPUT_RECORD_FRAME.store(0, AtomicOrdering::Relaxed);
    store_possession(Lockout);
    LOCKOUT_FRAME.store(30, AtomicOrdering::Relaxed); // This needs to be this high or issues occur dropping shield - but does this cause problems when trying to record ledge?
    // Store the direction the CPU is facing when we initially record, so we can turn their inputs around if needed
    RECORDED_LR[current_record_slot].store(PostureModule::lr(cpu_module_accessor).to_bits(), AtomicOrdering::Relaxed);
}

/// Button and save state playback: the Recording CPU plays. Returns whether we did playback
pub unsafe fn playback(slot: Option<usize>) -> bool {
    playback_for(recording_cpu(), slot)
}

/// Starts a playback on one CPU, from the top of the recording. Other CPUs aren't touched.
pub unsafe fn playback_for(entry: i32, slot: Option<usize>) -> bool {
    let recording_here = load_record_entry() == entry;
    if recording_here && load_input_record() == Pause {
        warn!("Tried to playback during lockout!");
        return false;
    }
    let Some(cpu) = playback_of(entry) else {
        warn!("Tried to playback on an invalid CPU!");
        return false;
    };
    if let Some(slot) = slot {
        let cpu_module_accessor = accessor_for(entry)
            .expect("Could not get CPU module accessor in playback");
        let frame_length = lock_read(&P1_FRAME_LENGTH_MAPPING)[slot];
        cpu.length.store(frame_length, AtomicOrdering::Relaxed);
        cpu.slot.store(slot, AtomicOrdering::Relaxed);
        // Playback takes over from a recording on this CPU
        if recording_here && load_input_record() == Record {
            store_input_record(None);
            store_possession(Player);
            INPUT_RECORD_FRAME.store(0, AtomicOrdering::Relaxed);
        }
        cpu.frame.store(0, AtomicOrdering::Relaxed);
        cpu.buffer.store(0, AtomicOrdering::Relaxed);
        cpu.lr.store(PostureModule::lr(cpu_module_accessor).to_bits(), AtomicOrdering::Relaxed);
        cpu.active.store(true, AtomicOrdering::Relaxed);
        true
    } else {
        warn!("Tried to playback without a slot selected!");
        false
    }
}

pub unsafe fn playback_ledge(entry: i32, slot: Option<usize>) {
    let did_playback = playback_for(entry, slot);
    if did_playback {
        let mut bf = 5usize; // So we can make sure the option is buffered and won't get ledge trumped if delay is 0
                              // drop down from ledge can't be buffered on the same frame as jump/attack/roll/ngu so we have to do this
                              // Need to buffer 1 less frame for non-lassos
        let cpu_module_accessor = accessor_for(entry)
            .expect("Could not get CPU module accessor in playback_ledge");
        let status_kind = StatusModule::status_kind(cpu_module_accessor);
        if status_kind == *FIGHTER_STATUS_KIND_CLIFF_CATCH {
            bf -= 1;
        }
        if let Some(cpu) = playback_of(entry) {
            cpu.buffer.store(bf, AtomicOrdering::Relaxed);
        }
    }
}

/// Ends any recording and every CPU's playback.
pub unsafe fn stop_playback() {
    store_input_record(None);
    INPUT_RECORD_FRAME.store(0, AtomicOrdering::Relaxed);
    store_possession(Player);
    PLAYBACKS.iter().for_each(CpuPlayback::stop);
}

/// Ends one CPU's playback.
pub fn stop_playback_for(entry: i32) {
    if let Some(cpu) = playback_of(entry) {
        cpu.stop();
    }
}

pub unsafe fn is_input_neutral(input_frame: usize) -> bool {
    // Returns whether we should be done with standby this frame (if any significant controller input has been made)
    let current_record_slot = CURRENT_RECORD_SLOT.load(AtomicOrdering::Relaxed);
    let frame_input = lock_read(&P1_FINAL_MAPPING)[current_record_slot][input_frame];

    let clamped_lstick_x =
        ((frame_input.lstick_x as f32) * STICK_CLAMP_MULTIPLIER).clamp(-1.0, 1.0);
    let clamped_lstick_y =
        ((frame_input.lstick_y as f32) * STICK_CLAMP_MULTIPLIER).clamp(-1.0, 1.0);
    let clamped_rstick_x =
        ((frame_input.rstick_x as f32) * STICK_CLAMP_MULTIPLIER).clamp(-1.0, 1.0);
    let clamped_rstick_y =
        ((frame_input.rstick_y as f32) * STICK_CLAMP_MULTIPLIER).clamp(-1.0, 1.0);

    // No buttons pressed or just flick jump-- if they really did a stick jump, we'd have lstick movement as well
    let buttons_pressed =
        !(frame_input.buttons.is_empty() || frame_input.buttons == Buttons::FLICK_JUMP);
    let lstick_movement =
        clamped_lstick_x.abs() >= STICK_NEUTRAL || clamped_lstick_y.abs() >= STICK_NEUTRAL;
    let rstick_movement =
        clamped_rstick_x.abs() >= STICK_NEUTRAL || clamped_rstick_y.abs() >= STICK_NEUTRAL;
    !(lstick_movement || rstick_movement || buttons_pressed)
}

pub unsafe fn handle_final_input_mapping(player_idx: i32, out: *mut MappedInputs) {
    let possession = load_possession();
    if player_idx == 0 {
        // if player 1
        if load_input_record() == Record {
            let mut irf = INPUT_RECORD_FRAME.load(AtomicOrdering::Relaxed);
            // check for standby before starting action:
            if possession == Standby && !is_input_neutral(0) {
                // last input made us start an action, so start recording and end standby.
                irf += 1;
                INPUT_RECORD_FRAME.store(irf, AtomicOrdering::Relaxed);
                store_possession(Cpu);
            }

            if irf == 1 {
                // We're on the second frame of recording, grabbing the status should give us the status that resulted from the first frame of input
                // We'll want to save this status so that we use the correct TRANSITION TERM for hitstun cancelling out of damage fly
                // This CPU can be missing: a recording left armed when quitting carries into the next match's loading,
                // which may not have that player. handle_recording cancels it once the match runs.
                if let Some(cpu_module_accessor) = accessor_for(load_record_entry()) {
                    STARTING_STATUS[CURRENT_RECORD_SLOT.load(AtomicOrdering::Relaxed)].store(
                        StatusModule::status_kind(cpu_module_accessor),
                        AtomicOrdering::Relaxed,
                    );
                }
            }
            let mut p1_final_mapping = lock_write(&P1_FINAL_MAPPING);
            let current_record_slot = CURRENT_RECORD_SLOT.load(AtomicOrdering::Relaxed);
            (*p1_final_mapping)[current_record_slot][irf] = *out;
            drop(p1_final_mapping);
            *out = MappedInputs::empty(); // don't control player while recording
        }
        // Don't allow for player input during Lockout
        if possession == Lockout {
            *out = MappedInputs::empty();
        }
    }
}

#[skyline::hook(offset = *OFFSET_SET_CPU_CONTROLS)]
unsafe fn dtm_set_cpu_controls(p_data: *mut *mut u8) {
    let controller_data = *p_data.add(1) as *mut ControlModuleInternal;
    // This call's fighter, from its AI object: the game compares this field with the AI's target entry (+0xc50).
    // Counting calls doesn't work: the game skips a fighter's call during its hitlag and when it's KO'd.
    let entry = *(p_data as *const u8).add(0x160).cast::<i32>();

    // The AI rank (p_data + 0xC0C) is not written here. Writing it every frame made the game's level setter
    // (FUN_71006b8400, which skips an unchanged rank) skip the rest of a level change: the derived float at
    // +0xC20 and the AI's refresh, so a CPU kept part of another level (SSBU Reversing Agent docs/CPU_LEVEL.md).
    // Each CPU's own level goes through that setter instead (doubles::cpu_behavior_level_hook and
    // cpu_level_setup_hook).

    // The original is the AI's per-frame update. A CPU the practice partner plays doesn't need it.
    if !(is_training_mode() && partner::controls(entry)) {
        call_original!(p_data);
    }

    if !is_training_mode() {
        return;
    }

    // For human entries in team mode: override AI output with saved FIM-produced input.
    if doubles::is_team_mode() && doubles::inject_human_input(entry, controller_data) {
        // Human entry — controller input injected. Skip input_record.
        return;
    }

    let Some(cpu) = playback_of(entry).filter(|_| entry > 0) else {
        return;
    };
    if entry <= LAST_CONTROL_ENTRY.swap(entry, AtomicOrdering::Relaxed) {
        CONTROL_FRAME.fetch_add(1, AtomicOrdering::Relaxed);
    }
    CPU_LAST_CONTROL_FRAME[entry as usize].store(CONTROL_FRAME.load(AtomicOrdering::Relaxed), AtomicOrdering::Relaxed);

    // The practice partner plays this CPU, or Arrange mode is holding it: recordings and playback leave it alone.
    if partner::apply_input(entry, controller_data) {
        return;
    }

    let Some(cpu_module_accessor) = accessor_for(entry) else {
        // Sometimes we can try to grab their module accessor before they are valid?
        return;
    };

    let recording_here = load_record_entry() == entry;

    // Check if we need to begin playback this frame due to a mash toggle
    // This check prevents out of shield if mash exiting is on
    if !cpu.active.load(AtomicOrdering::Relaxed) && !(recording_here && load_input_record() != None) {
        let current = CURRENT_CPU_ENTRY_ID.swap(entry, AtomicOrdering::Relaxed);
        should_mash_playback(entry, cpu_module_accessor);
        CURRENT_CPU_ENTRY_ID.store(current, AtomicOrdering::Relaxed);
    }

    if recording_here && load_input_record() == Pause {
        let lockout_frame = LOCKOUT_FRAME.load(AtomicOrdering::Relaxed);
        match lockout_frame.cmp(&0) {
            Ordering::Greater => LOCKOUT_FRAME.store(lockout_frame - 1, AtomicOrdering::Relaxed),
            Ordering::Equal => {
                store_input_record(Record);
                store_possession(Standby);
            }
            Ordering::Less => error!("LOCKOUT_FRAME OUT OF BOUNDS"),
        }
    }

    let recording = recording_here && load_input_record() == Record;
    let playing = cpu.active.load(AtomicOrdering::Relaxed);
    if recording || playing {
        let slot = if recording {
            CURRENT_RECORD_SLOT.load(AtomicOrdering::Relaxed)
        } else {
            cpu.slot.load(AtomicOrdering::Relaxed)
        };
        // if we aren't facing the way we were when we initially recorded, we reverse horizontal inputs
        let mut x_input_multiplier = if recording {
            1.0
        } else {
            f32::from_bits(RECORDED_LR[slot].load(AtomicOrdering::Relaxed))
                * f32::from_bits(cpu.lr.load(AtomicOrdering::Relaxed))
        };
        // Don't flip Shulk's dial inputs
        let fighter_kind = utility::get_kind(&mut *cpu_module_accessor);
        if fighter_kind == *FIGHTER_KIND_SHULK {
            let circle_menu_flag = WorkModule::is_flag(
                &mut *cpu_module_accessor,
                *FIGHTER_SHULK_INSTANCE_WORK_ID_FLAG_SPECIAL_N_CIRCLE_MENU,
            );
            if circle_menu_flag {
                // While in dial, don't flip horizontal inputs
                x_input_multiplier = 1.0;
            }
            // If we have issues with the frame after the dial comes out, change condition to
            //  circle_menu_flag && FIGHTER_SHULK_INSTANCE_WORK_ID_INT_SPECIAL_N_DECIDE_INTERVAL_FRAME > 1
        }
        // Prevent us from falling off of the ledge in standby
        if StatusModule::status_kind(cpu_module_accessor) == *FIGHTER_STATUS_KIND_CLIFF_WAIT
            && recording
            && is_standby()
            && WorkModule::get_int(
                cpu_module_accessor,
                *FIGHTER_STATUS_CLIFF_WORK_INT_CATCH_REST_TIME,
            ) < 50
        {
            WorkModule::set_int(
                cpu_module_accessor,
                200,
                *FIGHTER_STATUS_CLIFF_WORK_INT_CATCH_REST_TIME,
            );
        }

        let mut irf = if recording {
            INPUT_RECORD_FRAME.load(AtomicOrdering::Relaxed)
        } else {
            cpu.frame.load(AtomicOrdering::Relaxed)
        };
        let p1_final_mapping = lock_read(&P1_FINAL_MAPPING);
        let mut saved_mapped_inputs = p1_final_mapping[slot][irf];
        drop(p1_final_mapping);
        let mut bf = if recording { 0 } else { cpu.buffer.load(AtomicOrdering::Relaxed) };
        if (0 < bf) && (bf <= 3) {
            // Our option is already buffered, now we need to 0 out inputs to make sure our future controls act like flicks/presses instead of holding the button
            saved_mapped_inputs = MappedInputs::empty();
        }

        (*controller_data).buttons = saved_mapped_inputs.buttons;
        (*controller_data).stick_x =
            x_input_multiplier * ((saved_mapped_inputs.lstick_x as f32) / (i8::MAX as f32));
        (*controller_data).stick_y = (saved_mapped_inputs.lstick_y as f32) / (i8::MAX as f32);
        // Clamp stick inputs for separate part of structure
        let mut clamped_lstick_x = x_input_multiplier
            * ((saved_mapped_inputs.lstick_x as f32) * STICK_CLAMP_MULTIPLIER).clamp(-1.0, 1.0);
        let mut clamped_lstick_y =
            ((saved_mapped_inputs.lstick_y as f32) * STICK_CLAMP_MULTIPLIER).clamp(-1.0, 1.0);
        clamped_lstick_x = if clamped_lstick_x.abs() >= STICK_NEUTRAL {
            clamped_lstick_x
        } else {
            0.0
        };
        clamped_lstick_y = if clamped_lstick_y.abs() >= STICK_NEUTRAL {
            clamped_lstick_y
        } else {
            0.0
        };
        (*controller_data).clamped_lstick_x = clamped_lstick_x;
        (*controller_data).clamped_lstick_y = clamped_lstick_y;

        // Keep counting frames, unless we're in standby waiting for an input, or are buffering an option
        // When buffering an option, we keep inputting the first frame of input during the buffer window
        let length = if recording {
            CURRENT_FRAME_LENGTH.load(AtomicOrdering::Relaxed)
        } else {
            cpu.length.load(AtomicOrdering::Relaxed)
        };
        if bf > 0 {
            bf -= 1;
        } else if irf < length.saturating_sub(1) && !(recording && load_possession() == Standby) {
            irf += 1;
        }
        if recording {
            INPUT_RECORD_FRAME.store(irf, AtomicOrdering::Relaxed);
        } else {
            cpu.buffer.store(bf, AtomicOrdering::Relaxed);
            cpu.frame.store(irf, AtomicOrdering::Relaxed);
        }
    }
}


/// Whether recorded inputs are driving this CPU: it's being recorded on or playing back.
pub fn is_playback_for(entry: i32) -> bool {
    is_recording_for(entry)
        || playback_of(entry).map_or(false, |cpu| cpu.active.load(AtomicOrdering::Relaxed))
}

pub fn is_recording_for(entry: i32) -> bool {
    load_input_record() == Record && load_record_entry() == entry
}

/// is_playback_for from a module accessor, for the hooks that run many times a frame: reads the entry only when a
/// recording or playback is on.
pub fn is_playback_for_fighter(module_accessor: &mut BattleObjectModuleAccessor) -> bool {
    any_active() && is_playback_for(fighter_entry(module_accessor))
}

fn is_standby() -> bool {
    let possession = load_possession();
    possession == Standby || possession == Lockout
}

pub fn is_standby_for(entry: i32) -> bool {
    is_standby() && load_record_entry() == entry
}

pub fn is_standby_for_fighter(module_accessor: &mut BattleObjectModuleAccessor) -> bool {
    is_standby() && load_record_entry() == fighter_entry(module_accessor)
}

extern "C" {
    // TODO: we should be using this from skyline
    #[link_name = "\u{1}_ZN3app8lua_bind31ModelModule__set_color_rgb_implEPNS_26BattleObjectModuleAccessorEfffNS_16MODEL_COLOR_TYPEE"]
    pub fn set_color_rgb_2(
        arg1: *mut BattleObjectModuleAccessor,
        arg2: f32,
        arg3: f32,
        arg4: f32,
        arg5: i32,
    );
}

pub fn init() {
    skyline::install_hooks!(dtm_set_cpu_controls);
}
