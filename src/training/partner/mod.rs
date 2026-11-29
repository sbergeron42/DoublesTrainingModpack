//! The practice partner: the mod plays one CPU directly, while everything else stays as it is.
//!
//! This is the input channel (step 1 of SSBU Reversing Agent docs/DOUBLES_PRACTICE_PARTNER.md). While a CPU is owned:
//! - `set_cpu_controls` writes the published input to it, through `apply_input`;
//! - the same hook doesn't call the game's AI update for it;
//! - `is_operation_cpu` is false for it, the same opt-out humans get, so mash, shield, DI, full hop and forced aerials
//!   leave it alone.
//!
//! The Partner menu row chooses the CPU, and `feeder` plays it: throws, or with Mode on Return, `returns`. The `partner_test`
//! feature adds a test script.
//!
//! `arrange` places fighters with one controller, and holds CPUs still the same way while it's on. `rep` runs one rep of a
//! drill, from a save state reset, and keeps its log.

// The drill log and a few counters are only turned on or read by the test script.
#![allow(dead_code)]

use core::sync::atomic::{AtomicI32, Ordering::Relaxed};

use smash::app::{lua_bind::*, BattleObjectModuleAccessor};
use smash::lib::lua_const::*;
use training_mod_sync::*;

use crate::common::input::{ControlModuleInternal, MappedInputs};
use crate::training::{doubles, input_record};

pub mod arrange;
pub mod capture;
#[cfg(feature = "partner_core_probe")]
pub mod core_probe;
pub mod feeder;
pub mod hurt;
pub mod hit_choice;
pub mod plan_pool;
pub mod plan_worker;
pub mod predict;
pub mod rep;
pub mod returns;
pub mod sequence;
#[cfg(feature = "partner_test")]
pub mod test_script;
pub mod vector;

const NONE: i32 = -1;

static OWNER: AtomicI32 = AtomicI32::new(NONE);
static HELD: AtomicI32 = AtomicI32::new(NONE);
static AIR_KIND: AtomicI32 = AtomicI32::new(NONE);
static INPUT: RwLock<MappedInputs> = RwLock::new(MappedInputs::empty());

/// Whether the partner plays this entry.
pub fn owns(entry: i32) -> bool {
    OWNER.load(Relaxed) == entry
}

/// Whether the partner decides this entry's inputs: it's owned, or it's a CPU being held still.
pub fn controls(entry: i32) -> bool {
    owns(entry) || ((arrange::active() || HELD.load(Relaxed) == entry) && entry > 0 && !doubles::is_human_entry(entry))
}

/// Holds one more CPU still, with its AI and the mod's options off, or lets go with None.
pub fn set_held(entry: Option<i32>) {
    HELD.store(entry.unwrap_or(NONE), Relaxed);
}

/// From the fighter hook, every call. Each does nothing unless it's in use.
pub unsafe fn on_fighter_hook(module_accessor: &mut BattleObjectModuleAccessor) {
    arrange::on_fighter_hook(module_accessor);
    rep::on_fighter_hook(module_accessor);
    predict::on_fighter_hook(module_accessor);
    capture::on_fighter_hook(module_accessor);
    feeder::on_fighter_hook(module_accessor);
    if crate::common::is_training_mode() {
        hurt::warm(module_accessor);
        returns::warm_kit(module_accessor);
    }
}

/// Hands a CPU to the partner, or gives it back to its CPU Behavior with None. A human can't be handed over.
pub fn set_owner(entry: Option<i32>) {
    publish(MappedInputs::empty(), Option::None);
    match entry {
        Some(e) if (1..4).contains(&e) && !doubles::is_human_entry(e) => {
            input_record::stop_playback_for(e);
            OWNER.store(e, Relaxed);
        }
        _ => OWNER.store(NONE, Relaxed),
    }
}

/// The input the owned CPU uses from its next control call on. `air_kind` chooses the aerial without touching the stick
/// (`FIGHTER_COMMAND_ATTACK_AIR_KIND_*`), so drift can be held through the attack.
pub fn publish(input: MappedInputs, air_kind: Option<i32>) {
    assign(&INPUT, input);
    AIR_KIND.store(air_kind.unwrap_or(NONE), Relaxed);
}

/// From `set_cpu_controls`, after the game's AI wrote its output. Returns whether this entry is the partner's.
pub unsafe fn apply_input(entry: i32, cmi: *mut ControlModuleInternal) -> bool {
    if !controls(entry) {
        return false;
    }
    let input = if owns(entry) && !arrange::active() { read(&INPUT) } else { MappedInputs::empty() };
    doubles::write_mapped_inputs(cmi, input);
    #[cfg(feature = "partner_test")]
    test_script::on_write(input);
    true
}

/// The aerial the partner chose for this fighter, if any.
pub fn attack_air_kind(module_accessor: &mut BattleObjectModuleAccessor) -> Option<i32> {
    let owner = OWNER.load(Relaxed);
    let kind = AIR_KIND.load(Relaxed);
    if owner == NONE || kind == NONE {
        return Option::None;
    }
    let entry = unsafe { WorkModule::get_int(module_accessor, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID) };
    (entry == owner).then_some(kind)
}
