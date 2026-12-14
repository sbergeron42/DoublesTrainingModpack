use core::sync::atomic::{AtomicBool, AtomicU32, Ordering};

use smash::app::{self, lua_bind::*};
use smash::lib::lua_const::*;

use crate::common::consts::*;
use crate::common::*;
use crate::training::{frame_counter, input_record, mash};

use training_mod_sync::*;

const NUM_ENTRIES: usize = 4;
fn eidx() -> usize {
    (CURRENT_CPU_ENTRY_ID.load(core::sync::atomic::Ordering::Relaxed) as usize).min(NUM_ENTRIES - 1)
}

const NOT_SET: u32 = 9001;
static LEDGE_DELAY: [AtomicU32; NUM_ENTRIES] = [
    AtomicU32::new(NOT_SET), AtomicU32::new(NOT_SET),
    AtomicU32::new(NOT_SET), AtomicU32::new(NOT_SET),
];
static LEDGE_CASE: [RwLock<LedgeOption>; NUM_ENTRIES] = [
    RwLock::new(LedgeOption::empty()), RwLock::new(LedgeOption::empty()),
    RwLock::new(LedgeOption::empty()), RwLock::new(LedgeOption::empty()),
];

// Arena practice runs the offline ledge logic (TAIGA-1-US-217 follow-up, #100): Ledge Options, Ledge Delay and the four
// ledge overrides from each CPU's profile. Its random picks come from the session's synchronized RNG
// (arena_menu::ensure_rng, on the agreed command path), so both consoles pick the same. Catches counted for the log.
static ARENA_CATCHES: [AtomicU32; 2] = [AtomicU32::new(0), AtomicU32::new(0)];
// Set while force_option asks the game whether a getup is possible yet, so is_enable_transition_term answers that
// question with the game's own value instead of the Arena block below.
static ARENA_OWN_QUERY: AtomicBool = AtomicBool::new(false);
const ARENA_CLIFF_TERMS: [i32; 6] = [0x1E000046, 0x1E000047, 0x1E000048, 0x1E000049, 0x1E00004B, 0x1E00004C];

pub fn begin_arena() {
    for (i, catches) in ARENA_CATCHES.iter().enumerate() {
        let entry = i + 2;
        catches.store(0, Ordering::Relaxed);
        *lock_write(&LEDGE_CASE[entry]) = LedgeOption::empty();
        LEDGE_DELAY[entry].store(NOT_SET, Ordering::Relaxed);
        frame_counter::full_reset(LEDGE_DELAY_COUNTERS[entry]);
    }
}

static LEDGE_DELAY_COUNTERS: LazyLock<[usize; NUM_ENTRIES]> = LazyLock::new(|| [
    frame_counter::register_counter(frame_counter::FrameCounterType::InGame),
    frame_counter::register_counter(frame_counter::FrameCounterType::InGame),
    frame_counter::register_counter(frame_counter::FrameCounterType::InGame),
    frame_counter::register_counter(frame_counter::FrameCounterType::InGame),
]);

pub fn reset_ledge_delay() {
    let ei = eidx();
    if LEDGE_DELAY[ei].load(Ordering::Relaxed) != NOT_SET {
        LEDGE_DELAY[ei].store(NOT_SET, Ordering::Relaxed);
        frame_counter::full_reset(LEDGE_DELAY_COUNTERS[ei]);
    }
}

pub fn reset_ledge_case() {
    let ei = eidx();
    let mut ledge_case_lock = lock_write(&LEDGE_CASE[ei]);
    if *ledge_case_lock != LedgeOption::empty() {
        *ledge_case_lock = LedgeOption::empty();
    }
}

fn roll_ledge_delay() {
    let ei = eidx();
    if LEDGE_DELAY[ei].load(Ordering::Relaxed) != NOT_SET {
        return;
    }
    LEDGE_DELAY[ei].store(current_profile_with(|p| p.ledge_delay).get_random().into_longdelay(), Ordering::Relaxed);
}

fn roll_ledge_case() {
    let ei = eidx();
    let mut ledge_case_lock = lock_write(&LEDGE_CASE[ei]);
    if *ledge_case_lock != LedgeOption::empty() {
        return;
    }
    *ledge_case_lock = current_profile_with(|p| p.ledge_state).get_random();
}

fn get_ledge_option() -> Option<Action> {
    let prof = current_profile();
    let mut override_action: Option<Action> = None;
    let regular_action = if prof.mash_triggers.contains(&MashTrigger::LEDGE) {
        Some(prof.mash_state.get_random())
    } else {
        None
    };

    match read(&LEDGE_CASE[eidx()]) {
        LedgeOption::NEUTRAL => {
            if prof.ledge_neutral_override != Action::empty() {
                override_action = Some(prof.ledge_neutral_override.get_random());
            }
        }
        LedgeOption::ROLL => {
            if prof.ledge_roll_override != Action::empty() {
                override_action = Some(prof.ledge_roll_override.get_random());
            }
        }
        LedgeOption::JUMP => {
            if prof.ledge_jump_override != Action::empty() {
                override_action = Some(prof.ledge_jump_override.get_random());
            }
        }
        LedgeOption::ATTACK => {
            if prof.ledge_attack_override != Action::empty() {
                override_action = Some(prof.ledge_attack_override.get_random());
            }
        }
        _ => {
            override_action = None;
        }
    }
    override_action.or(regular_action)
}

pub unsafe fn force_option(module_accessor: &mut app::BattleObjectModuleAccessor) {
    let arena = arena_cpu(module_accessor);
    if StatusModule::situation_kind(module_accessor) != *SITUATION_KIND_CLIFF {
        // No longer on ledge, so re-roll the ledge case and reset the delay counter for next time
        reset_ledge_case();
        reset_ledge_delay();
        return;
    }
    // Need to roll ledge delay so we know if getup needs to be buffered
    let fresh = arena && read(&LEDGE_CASE[eidx()]) == LedgeOption::empty();
    roll_ledge_delay();
    roll_ledge_case();
    if fresh {
        let entry = eidx();
        let catch = ARENA_CATCHES[entry - 2].fetch_add(1, Ordering::Relaxed);
        let case = read(&LEDGE_CASE[entry]);
        crate::arena_probe::record(120, entry as u32, [catch as u64, case.into_status().unwrap_or(0) as u64,
            LEDGE_DELAY[entry].load(Ordering::Relaxed) as u64, crate::arena_probe::sim() as u64, 0, 0, 0, 0]);
    }

    // This flag is false when needing to buffer, and true when getting up
    let flag_cliff =
        WorkModule::is_flag(module_accessor, *FIGHTER_INSTANCE_WORK_ID_FLAG_CATCH_CLIFF);
    let current_frame = MotionModule::frame(module_accessor) as i32;
    let ei = eidx();
    let ledge_delay = LEDGE_DELAY[ei].load(Ordering::Relaxed);
    let ledge_case = read(&LEDGE_CASE[ei]);
    // Allow this because sometimes we want to make sure our NNSDK doesn't have
    // an erroneous definition
    #[allow(clippy::unnecessary_cast)]
    let status_kind = StatusModule::status_kind(module_accessor) as i32;
    let should_buffer_playback = (ledge_delay == 0) && (current_frame == 13); // 18 - 5 of buffer
    let should_buffer;
    let prev_status_kind = StatusModule::prev_status_kind(module_accessor, 0);

    if status_kind == *FIGHTER_STATUS_KIND_CLIFF_WAIT
        && prev_status_kind == *FIGHTER_STATUS_KIND_CLIFF_CATCH
    {
        // For regular ledge grabs, we were just in catch and want to buffer on this frame
        should_buffer = (ledge_delay == 0) && (current_frame == 19) && (!flag_cliff);
    } else if status_kind == *FIGHTER_STATUS_KIND_CLIFF_WAIT {
        // otherwise we're in "wait" from grabbing with lasso, so we want to buffer on frame
        should_buffer = (ledge_delay == 0) && (current_frame == 18) && (flag_cliff);
    } else {
        should_buffer = false;
    }

    ARENA_OWN_QUERY.store(true, Ordering::Relaxed);
    let can_act = WorkModule::is_enable_transition_term(
        module_accessor,
        *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_CLIFF_ATTACK,
    );
    ARENA_OWN_QUERY.store(false, Ordering::Relaxed);
    if !can_act {
        // Not able to take any action yet
        // We buffer playback on frame 18 because we don't change status this frame from inputting on next frame; do we need to do one earlier for lasso?
        if should_buffer_playback
            && ledge_case.is_playback()
            && current_profile_with(|p| p.ledge_delay) != LongDelay::empty()
        {
            input_record::playback_ledge(ei as i32, ledge_case.playback_slot());
            return;
        }
        // This check isn't reliable for buffered options in time, so don't return if we need to buffer an option this frame
        if !should_buffer {
            return;
        }
    }

    if ledge_case == LedgeOption::WAIT {
        // Do nothing, but don't reset the ledge case.
        return;
    }

    if frame_counter::should_delay(ledge_delay, LEDGE_DELAY_COUNTERS[ei]) {
        // Not yet time to perform the ledge action
        return;
    }

    let status = ledge_case.into_status().unwrap_or(0);
    if ledge_case.is_playback() {
        input_record::playback_for(ei as i32, ledge_case.playback_slot());
    } else {
        StatusModule::change_status_request_from_script(module_accessor, status, true);
    }

    if let Some(ledge_option) = get_ledge_option().filter(|action| *action != Action::empty()) {
        mash::external_buffer_menu_mash(ledge_option);
    }
}

pub unsafe fn is_enable_transition_term(
    _module_accessor: *mut app::BattleObjectModuleAccessor,
    term: i32,
) -> Option<bool> {
    if !is_operation_cpu(&mut *_module_accessor) && !arena_cpu(&mut *_module_accessor) {
        return None;
    }

    // Only handle ledge scenarios from menu
    if StatusModule::status_kind(_module_accessor) != *FIGHTER_STATUS_KIND_CLIFF_WAIT
        || current_profile_with(|p| p.ledge_state) == LedgeOption::empty()
    {
        return None;
    }

    // Arena practice CPUs keep the game's own AI running (offline Training CPUs make no inputs), and on the ledge it
    // picks its own getup before force_option applies the profile's at frame 19: a CPU with only Roll and Jump did a
    // getup attack (#100, TAIGA-1-US-216). With Ledge Options set, only force_option gets the CPU off the ledge.
    if arena_cpu(&mut *_module_accessor) && !ARENA_OWN_QUERY.load(Ordering::Relaxed) && ARENA_CLIFF_TERMS.contains(&term) {
        return Some(false);
    }

    // Disallow the default cliff-climb if we are waiting or we didn't get up during a recording
    let ei = eidx();
    let ledge_case = read(&LEDGE_CASE[ei]);
    let ledge_delay = LEDGE_DELAY[ei].load(Ordering::Relaxed);
    if term == *FIGHTER_STATUS_TRANSITION_TERM_ID_CONT_CLIFF_CLIMB
        && ((ledge_case == LedgeOption::WAIT
            || frame_counter::get_frame_count(LEDGE_DELAY_COUNTERS[ei]) < ledge_delay)
            || (ledge_case.is_playback() && !input_record::is_playback_for(ei as i32)))
    {
        return Some(false);
    }
    None
}

pub fn get_command_flag_cat(module_accessor: &mut app::BattleObjectModuleAccessor) {
    if !is_operation_cpu(module_accessor) || arena_cpu(module_accessor) {
        return;
    }

    // Set up check for beginning of ledge grab
    unsafe {
        // Behave normally if we're playing back recorded inputs or controlling the cpu
        if input_record::is_playback_for_fighter(module_accessor) {
            return;
        }

        if current_profile_with(|p| p.ledge_state) == LedgeOption::empty() {
            return;
        }

        force_option(module_accessor);
    }
}

pub fn arena_cpu(module_accessor:&mut app::BattleObjectModuleAccessor)->bool {
    if !crate::arena_probe::arena_active() || crate::arena_probe::training_active() { return false; }
    let entry=unsafe{WorkModule::get_int(module_accessor,*FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID)};
    (2..4).contains(&entry)
}

/// Once per agreed sim frame per Arena CPU (arena_menu::commands): what get_command_flag_cat does offline.
pub unsafe fn arena_tick(module_accessor:&mut app::BattleObjectModuleAccessor) {
    if !arena_cpu(module_accessor) { return; }
    if current_profile_with(|p| p.ledge_state) == LedgeOption::empty() {
        reset_ledge_case();
        reset_ledge_delay();
        return;
    }
    force_option(module_accessor);
}
