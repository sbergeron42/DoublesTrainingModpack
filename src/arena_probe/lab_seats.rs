//! Lab only (partner_test, TAIGA-1-US-287): seats a player in a chosen match slot, as if other players had joined before and
//! left. `inject-seats` in the probe folder holds "station slot" (for example "1 3": the first guest in slot 3).
//! In an Arena the host's game gives a joining player the slot of its station number (0x71016f75f0); its request can also
//! name a slot, which other online modes use, and this fills that in. Everything after it is the game's own code.
//! Without the file nothing changes. Never in a release build.
use super::*;
#[skyline::hook(offset = 0x16f75f0)]
unsafe fn seat(players: u64, station: u64, request: *mut u8) -> u64 {
    let wanted = *request.add(2);
    if wanted == 0xff {
        let text = std::fs::read_to_string(format!("{}/inject-seats", DIRECTORY)).unwrap_or_default();
        let mut n = text.split_whitespace().filter_map(|w| w.parse::<u8>().ok());
        if let (Some(s), Some(slot)) = (n.next(), n.next()) {
            if s as u64 == station & 0xff && slot < 8 { *request.add(2) = slot; }
        }
    }
    let used = *request.add(2);
    let slot = original!()(players, station, request);
    *request.add(2) = wanted;
    record(202, slot as u32 & 0xff, [station & 0xff, wanted as u64, used as u64, slot & 0xff, 0, 0, 0, 0]);
    slot
}
pub fn install() { skyline::install_hooks!(seat); }
