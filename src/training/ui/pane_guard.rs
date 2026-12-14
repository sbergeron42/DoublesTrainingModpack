//! The mod's pane lookups, with a check for a pane pointer that can't be real.
//!
//! Smash crashed once (2026-11-07, Switch 1, crash report 01794038425) in the game's pane search, called from
//! `find_pane_by_name_recursive` with the pane pointer 8 and a 7-character name. Which lookup passed it isn't known.
//! That's once in 51 boots of this source; 30 of them ran with this guard, which caught nothing. This version of the lookup writes the first few such calls, with the line that made them, to
//! `pane_guard.log` on the SD card, and finds nothing instead of crashing. A lookup that must succeed
//! (`find_pane_by_name_recursive_expect`) then panics with its own message, after the record is written.
//!
//! Import this trait instead of `smash::ui2d::SmashPane`: with both in scope the method name is ambiguous.
use core::panic::Location;
use std::io::Write;
use std::sync::atomic::{AtomicU32, Ordering};

use skyline::nn::ui2d::Pane;

const LOG_PATH: &str = "sd:/ultimate/TrainingModpack/pane_guard.log";
/// Nothing is mapped in the first 64 KB, so a pane pointer below this is a bug, not a pane.
const LOWEST_PANE: usize = 0x1_0000;
/// Calls written per boot, so a bug that repeats every frame doesn't fill the card.
const MAX_RECORDS: u32 = 8;
static RECORDS: AtomicU32 = AtomicU32::new(0);

pub trait SmashPane {
    #[track_caller]
    unsafe fn find_pane_by_name_recursive(&self, name: &str) -> Option<&mut Pane>;
}

impl SmashPane for Pane {
    #[track_caller]
    unsafe fn find_pane_by_name_recursive(&self, name: &str) -> Option<&mut Pane> {
        let pane = self as *const Pane as usize;
        if pane < LOWEST_PANE {
            record(pane, name, Location::caller());
            return None;
        }
        <Pane as smash::ui2d::SmashPane>::find_pane_by_name_recursive(self, name)
    }
}

fn record(pane: usize, name: &str, at: &Location) {
    let n = RECORDS.fetch_add(1, Ordering::Relaxed);
    if n >= MAX_RECORDS {
        return;
    }
    let Ok(mut file) = std::fs::OpenOptions::new().create(true).append(true).open(LOG_PATH) else {
        return;
    };
    let _ = writeln!(file, "pane {pane:#x} name {name:?} at {at} (record {})", n + 1);
}
