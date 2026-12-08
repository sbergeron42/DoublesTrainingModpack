//! Arena practice save-state loads KO the fighters the way offline loads do, but those KOs don't count (TAIGA-1-US-181).
//! The game counts a KO in three FighterManager functions that its death code calls with the dead fighter's entry id
//! (13.0.5, agent repo .lab/dtm/US-181/ko-count-notes.md):
//! - 0x6769f0 credits the KO to the last attacker. It also counts a self-destruct when the attacker is the fighter itself.
//! - 0x676e10 counts a self-destruct. It also credits the last hitter, through 0x6769f0.
//! - 0x678f80 counts the fall, takes a stock (in stock rules), puts a fighter at 0 stocks out, and tells the HUD.
//! While a fighter's KO comes from a load, the first two return early for that fighter, and the third runs with the
//! stock and falls put back (see count_fall). The load starts from a wire command on the same simulation frame on both
//! consoles, so both treat the same KOs alike. A real KO in practice still counts.
use super::*;

const EXPECTED: [(usize, [u8; 16]); 3] = [
    (0x6769f0, [0xff,0x03,0x02,0xd1,0xfc,0x6f,0x02,0xa9,0xfa,0x67,0x03,0xa9,0xf8,0x5f,0x04,0xa9]),
    (0x676e10, [0xff,0xc3,0x01,0xd1,0xfa,0x67,0x02,0xa9,0xf8,0x5f,0x03,0xa9,0xf6,0x57,0x04,0xa9]),
    (0x678f80, [0xff,0x43,0x02,0xd1,0xfc,0x6f,0x03,0xa9,0xfa,0x67,0x04,0xa9,0xf8,0x5f,0x05,0xa9]),
];

static INSTALLED: AtomicBool = AtomicBool::new(false);
/// Per entry: its KO now comes from a save-state load and must not count.
static UNCOUNTED: [AtomicBool; 8] = [
    AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false),
    AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false), AtomicBool::new(false),
];

fn signatures_match() -> bool {
    EXPECTED.iter().all(|(offset, bytes)| (0..16).all(|i| unsafe {
        core::ptr::read_volatile((base() + offset + i) as *const u8) == bytes[i]
    }))
}

/// Installs the three hooks if the game's code at their addresses matches 13.0.5's. Without them, Arena loads keep the
/// placement without a KO.
pub fn install() {
    if signatures_match() {
        skyline::install_hooks!(credit_ko, count_self_destruct, count_fall);
        INSTALLED.store(true, Ordering::Relaxed);
    }
}

/// Whether Arena loads can KO without counting.
pub fn installed() -> bool {
    INSTALLED.load(Ordering::Relaxed)
}

/// Marks (or clears) `entry`'s KO as a load's: not counted.
pub fn set_uncounted(entry: i32, on: bool) {
    if (0..8).contains(&entry) {
        UNCOUNTED[entry as usize].store(on, Ordering::Relaxed);
    }
}

pub fn clear_all() {
    for u in &UNCOUNTED {
        u.store(false, Ordering::Relaxed);
    }
}

fn skip(entry: u64) -> bool {
    let entry = entry as u32 as usize;
    entry < 8 && UNCOUNTED[entry].load(Ordering::Relaxed)
}

/// `entry`'s falls, stocks, self-destructs and KOs scored (all kinds summed), as the game's lua_bind reads them.
pub fn counts(entry: i32) -> [u64; 4] {
    use smash::app::lua_bind::{FighterInformation, FighterManager};
    unsafe {
        let mgr = *(training_mod_sync::read(&crate::common::FIGHTER_MANAGER_ADDR) as *mut *mut smash::app::FighterManager);
        if mgr.is_null() || !(0..8).contains(&entry) {
            return [u64::MAX; 4];
        }
        let info = FighterManager::get_fighter_information(mgr, smash::app::FighterEntryID(entry));
        if info.is_null() {
            return [u64::MAX; 4];
        }
        [
            FighterInformation::dead_count(info, -2) as u32 as u64,
            FighterInformation::stock_count(info) as u32 as u64,
            FighterInformation::suicide_count(info, -2) as u32 as u64,
            FighterInformation::total_beat_count(info, -2) as u32 as u64,
        ]
    }
}

// op 133: a count skipped (which function: 1 credit, 2 self-destruct, 3 fall; the other entry or reason; the sim frame).
#[skyline::hook(offset = 0x6769f0)]
unsafe fn credit_ko(mgr: u64, victim: u64, killer: u64, attacker: u64, flag: u64) {
    if skip(victim) {
        record(133, victim as u32, [1, killer as u32 as u64, crate::arena_probe::sim() as u64, 0, 0, 0, 0, 0]);
        return;
    }
    original!()(mgr, victim, killer, attacker, flag)
}

#[skyline::hook(offset = 0x676e10)]
unsafe fn count_self_destruct(mgr: u64, victim: u64, reason: u64) {
    if skip(victim) {
        record(133, victim as u32, [2, reason as u32 as u64, crate::arena_probe::sim() as u64, 0, 0, 0, 0, 0]);
        return;
    }
    original!()(mgr, victim, reason)
}

/// The victim's FighterInformation data (entry + 0xf8), or 0.
unsafe fn info_data(mgr: u64, victim: u64) -> usize {
    let victim = victim as u32 as usize;
    if mgr == 0 || victim >= 8 {
        return 0;
    }
    let entry = core::ptr::read_volatile((mgr as usize + 0x20 + victim * 8) as *const usize);
    if entry == 0 { 0 } else { core::ptr::read_volatile((entry + 0xf8) as *const usize) }
}

/// 0x678f80 can't simply be skipped: its stock update and death event are what bring the fighter back (on hardware,
/// skipping it left every loaded fighter in Dead for good). So it runs, with one stock added first (its stock - 1 then
/// leaves the stock as it was, and never reaches 0, which would put the fighter out), and the falls (0xcc..0xd4) and
/// stock (0xd8) are put back afterwards.
#[skyline::hook(offset = 0x678f80)]
unsafe fn count_fall(mgr: u64, victim: u64, reason: u64, rebirth_wait: u64) {
    let data = if skip(victim) { info_data(mgr, victim) } else { 0 };
    if data == 0 {
        return original!()(mgr, victim, reason, rebirth_wait);
    }
    let falls = [0xccusize, 0xd0, 0xd4].map(|o| core::ptr::read_volatile((data + o) as *const i32));
    let stock = core::ptr::read_volatile((data + 0xd8) as *const i32);
    if stock >= 0 {
        core::ptr::write_volatile((data + 0xd8) as *mut i32, stock + 1);
    }
    original!()(mgr, victim, reason, rebirth_wait);
    let after = core::ptr::read_volatile((data + 0xd8) as *const i32);
    for (o, v) in [0xccusize, 0xd0, 0xd4].iter().zip(falls) {
        core::ptr::write_volatile((data + o) as *mut i32, v);
    }
    core::ptr::write_volatile((data + 0xd8) as *mut i32, stock);
    record(133, victim as u32, [3, reason as u32 as u64, crate::arena_probe::sim() as u64, stock as u32 as u64,
        after as u32 as u64, 0, 0, 0]);
}
