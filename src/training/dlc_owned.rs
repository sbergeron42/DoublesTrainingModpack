//! Whether this console owns a DLC fighter (TAIGA-1-US-189), asked the game's own way.
//!
//! Every console has the DLC fighters' data and loads them (an online opponent's or another console's CPU); owning one
//! only decides whether this console's player may select it. The game decides that in two steps, as its own callers
//! do (e.g. 13.0.4 0x710179774c, 13.0.5 0x710179767c):
//! - `is_dlc(hash_db, ui_chara)` (13.0.4 0x3265d40, 13.0.5 0x32662f0): ui_chara_db's static `is_dlc` field.
//! - `is_owned(dlc_db, ui_chara)` (0x556ad0 in both): looks the fighter up in the DLC database's map, takes its
//!   add-on-content index and looks for it in the console's owned list (read once from nn::aoc::ListAddOnContent at boot
//!   and stored XOR'd; this function decodes it). `dlc_db` is `*(*(main + slot))`, slot 13.0.4 0x52b8338, 13.0.5
//!   0x52b9338.
//!
//! Note: the mod's older `check_char_availability` is not an ownership check: it reads ui_chara_db's `fighter_type`
//! (echo fighters), see doubles.rs.
use core::sync::atomic::{AtomicBool, Ordering};
use std::sync::LazyLock;
use crate::common::offsets::by_version;

static OFFSET_IS_DLC: LazyLock<usize> = LazyLock::new(|| by_version(0x3265d40, 0x32662f0));
const OFFSET_IS_OWNED: usize = 0x556ad0;
static DLC_DB_SLOT: LazyLock<usize> = LazyLock::new(|| by_version(0x52b8338, 0x52b9338));
static LOGGED: AtomicBool = AtomicBool::new(false);

fn text() -> usize { unsafe { skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize } }

/// The tagged ui_chara hash the game's functions take (tag 0xC1, no table index).
fn tagged(name: &str) -> u64 { 0xC100_0000_0000_0000 | (smash::hash40(&format!("ui_chara_{}", name)) & 0xff_ffff_ffff) }

unsafe fn dlc_db() -> usize {
    let slot = core::ptr::read_volatile((text() + *DLC_DB_SLOT) as *const usize);
    if slot == 0 { return 0; }
    core::ptr::read_volatile(slot as *const usize)
}

/// Whether this console may select fighter `name` (a `ui_chara_*` name without the prefix): a fighter that isn't DLC, or a
/// DLC fighter this console owns. None while the game's databases aren't up yet.
pub fn owns(name: &str) -> Option<bool> {
    unsafe {
        let hash_db = super::doubles::hash_db();
        let dlc = dlc_db();
        if hash_db == 0 || dlc == 0 { return None; }
        let h = tagged(name);
        let is_dlc: unsafe extern "C" fn(usize, u64) -> bool = core::mem::transmute(text() + *OFFSET_IS_DLC);
        if !is_dlc(hash_db, h) { return Some(true); }
        let is_owned: unsafe extern "C" fn(usize, u64) -> bool = core::mem::transmute(text() + OFFSET_IS_OWNED);
        Some(is_owned(dlc, h))
    }
}

/// Logs this console's DLC ownership once (op 190, entry 0: one bit per DLC fighter in `ARENA_CPU_FIGHTERS` order from
/// Piranha Plant; v1 = which ones are DLC at all).
fn log_once() {
    if LOGGED.load(Ordering::Relaxed) { return; }
    let dlc_names = &training_mod_consts::ARENA_CPU_FIGHTERS[70..];
    let (mut owned, mut dlc) = (0u64, 0u64);
    for (i, n) in dlc_names.iter().enumerate() {
        match owns(n) {
            None => return,
            Some(o) => { if o { owned |= 1 << i; } }
        }
        let is_dlc: unsafe extern "C" fn(usize, u64) -> bool = unsafe { core::mem::transmute(text() + *OFFSET_IS_DLC) };
        if unsafe { is_dlc(super::doubles::hash_db(), tagged(n)) } { dlc |= 1 << i; }
    }
    if !LOGGED.swap(true, Ordering::Relaxed) {
        crate::arena_probe::record(190, 0, [owned, dlc, dlc_names.len() as u64, 0, 0, 0, 0, 0]);
    }
}

/// The TUI's choice gate (training_mod_tui::CHOICE_GATE): on a CPU's DLC row, only fighters this console owns.
fn gate(row: &str, option: &str) -> bool {
    if row != "arena_cpu1_fighter_d" && row != "arena_cpu2_fighter_d" { return true; }
    log_once();
    let Some(i) = training_mod_consts::ArenaFighterD::ALL_NAMES.iter().position(|n| *n == option) else { return true };
    let name = training_mod_consts::ARENA_CPU_FIGHTERS[70 + i];
    // Not known yet (databases not up): refuse, as the game's select would show nothing to choose.
    let ok = owns(name).unwrap_or(false);
    if !ok { crate::arena_probe::record(189, i as u32, [0, 0, 0, 0, 0, 0, 0, 0]); }
    ok
}

pub fn install() {
    *training_mod_tui::CHOICE_GATE.write().unwrap() = Some(gate);
}
