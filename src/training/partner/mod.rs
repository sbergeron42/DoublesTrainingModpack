//! The practice partner: the mod plays one CPU directly, while everything else stays as it is.
//!
//! This is the input channel (step 1 of SSBU Reversing Agent docs/DOUBLES_PRACTICE_PARTNER.md). While a CPU is owned:
//! - `set_cpu_controls` writes the published input to it, through `apply_input`;
//! - the same hook doesn't call the game's AI update for it;
//! - `is_operation_cpu` is false for it, the same opt-out humans get, so mash, shield, DI, full hop and forced aerials
//!   leave it alone.
//!
//! Nothing owns a CPU in a release build yet, so these paths are inert: the Partner menu row arrives with the throw
//! feeder (step 3). The `partner_test` feature adds a test script that drives them.

// Used by the test script until the menu row arrives.
#![allow(dead_code)]

use core::sync::atomic::{AtomicI32, Ordering::Relaxed};

use smash::app::{lua_bind::*, BattleObjectModuleAccessor};
use smash::lib::lua_const::*;
use training_mod_sync::*;

use crate::common::input::{ControlModuleInternal, MappedInputs};
use crate::training::{doubles, input_record};

#[cfg(feature = "partner_test")]
pub mod test_script;

const NONE: i32 = -1;

static OWNER: AtomicI32 = AtomicI32::new(NONE);
static AIR_KIND: AtomicI32 = AtomicI32::new(NONE);
static INPUT: RwLock<MappedInputs> = RwLock::new(MappedInputs::empty());

/// Whether the partner plays this entry.
pub fn owns(entry: i32) -> bool {
    OWNER.load(Relaxed) == entry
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
    if !owns(entry) {
        return false;
    }
    let input = read(&INPUT);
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
