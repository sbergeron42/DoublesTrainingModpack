//! Lab only (partner_test, TAIGA-1-US-287): a guest gets the place it would have if other players had joined before it and
//! left. `inject-seats` in the probe folder holds how many places to keep: "2" gives the first guest station 3.
//! The host's game gives a joining console the first empty entry of its station list (0x710370a760: 16 entries of 0x20 bytes
//! at +0x18, the station id first) and tells every console that number; it's the player's match slot later. While that runs,
//! the kept entries look taken. Everything else is the game's own code, and the entries are empty again right after.
//! Without the file nothing changes. Never in a release build.
use super::*;
#[skyline::hook(offset = 0x370a760)]
unsafe fn station_joins(session: usize, from: u64, message: u64) {
    let text = std::fs::read_to_string(format!("{}/inject-seats", DIRECTORY)).unwrap_or_default();
    let keep = text.trim().parse::<usize>().unwrap_or(0).min(6);
    let entry = |i: usize| (session + 0x18 + i * 0x20) as *mut u64;
    let mut held = [false; 8];
    for i in 1..=keep {
        if *entry(i) == 0 { *entry(i) = 1; held[i] = true; }
    }
    original!()(session, from, message);
    for i in 1..=keep {
        if held[i] && *entry(i) == 1 { *entry(i) = 0; }
    }
    let taken = (0..16).fold(0u64, |v, i| v | ((*entry(i) != 0) as u64) << i);
    record(202, keep as u32, [keep as u64, taken, 0, 0, 0, 0, 0, 0]);
}
pub fn install() { skyline::install_hooks!(station_joins); }
