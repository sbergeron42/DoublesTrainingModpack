//! Arena practice handshake (TAIGA-1-US-177): practice starts only when every console in the Arena runs this mod.
//!
//! The channel is ssbu-pia-manager v2 (API 3, `libssbu_pia_manager.nro`, project-ultelier): a plugin claims a named
//! channel and sends its own packets through Pia's socket, only to stations that also run the manager. A vanilla
//! console gets nothing from this module, and nothing is stored on Nintendo's servers. The manager is optional: its
//! functions are looked up at runtime, and without it (or with another API version) the answer is always "no", so
//! every Arena stays vanilla.
//!
//! Protocol: every 50 ms while online, a hello to each modded station in the mesh: magic, protocol version, and
//! whether we have heard that station in the last second. A station counts as agreed after both directions have
//! held for one second. Practice needs every connected station agreed; any silence for a second drops it. The
//! answer is latched when the match's rules are set up (`latch`) and the CPU setup of the same match uses that
//! latched value (`latched`), so one console takes one decision per match.
//!
//! Since TAIGA-1-US-183 (protocol 2) the hello also carries this console's Arena CPU picks (mod menu, CPU 1/2 fighter and
//! costume). They are latched with the answer: the picks when both consoles have sent the same ones for a second, else
//! the default (both CPUs as P1), so both consoles insert the same fighters.
//!
//! Since TAIGA-1-US-184 (protocol 3) each console owns one CPU: the console with the lower mesh index CPU 1, the other
//! CPU 2 (each hello carries the mesh index the sender sees for the receiver). The latched picks take each CPU from its
//! owner's hello, so a player's pick on the Arena character select (training::arena_panel, the CPU panel) reaches the other console.
use super::*;
use std::sync::atomic::{AtomicU32, AtomicUsize};
#[path = "handshake_logic.rs"]
mod logic;
use logic::*;

const CHANNEL: &str = "dubs-training-modpack";
const API_VERSION: u32 = 3;
const SEND_MS: u64 = 50;
const IDLE_MS: u64 = 500;
/// Give every plugin's main (Online Deluxe installs the manager in its own) time to run before we look.
const START_DELAY_S: u64 = 20;

/// The manager's three inline hook sites in 13.0.5 and their original first instructions. If any differs, the
/// manager is already installed (by Online Deluxe, for example) or someone else hooks there: a second install would
/// double-hook the function and abort at boot, so we leave it.
const HOOK_SITES: [(usize, u32); 3] = [(0x15384c, 0x3941c268), (0x1580a0, 0xd102c3ff), (0x194ab4, 0x39043008)];

/// 0 not started, 1 no manager, 2 other API version, 3 installed by us, 4 already installed, 5 channel taken,
/// 6 running.
static STATE: AtomicU32 = AtomicU32::new(0);
static AGREED: AtomicBool = AtomicBool::new(false);
static LATCHED: AtomicBool = AtomicBool::new(false);
/// The picks both consoles would use now (`agreed_pick`), and this match's latched copy; four bytes, little-endian.
static PICK: AtomicU32 = AtomicU32::new(0);
static LATCHED_PICK: AtomicU32 = AtomicU32::new(0);
/// Whether PICK / LATCHED_PICK are agreed picks, not the fallback (TAIGA-1-US-184).
static PICK_OK: AtomicBool = AtomicBool::new(false);
static LATCHED_PICK_OK: AtomicBool = AtomicBool::new(false);
/// This console's own picks, last read from the menu.
static OWN_PICK: AtomicU32 = AtomicU32::new(0);
/// Last evaluation: stations, modded, in mesh, agreed (one byte each).
static COUNTS: AtomicU32 = AtomicU32::new(0);
/// This console's own CPU (0 = CPU 1, 1 = CPU 2) while every station is agreed and there is exactly one; NO_INDEX
/// otherwise (TAIGA-1-US-184).
static OWN_CPU: AtomicU32 = AtomicU32::new(NO_INDEX as u32);

const NAMES: [&str; 13] = [
    "ssbu_pia_manager_api_version\0",
    "ssbu_pia_manager_install\0",
    "ssbu_pia_manager_set_enabled\0",
    "ssbu_pia_manager_is_connected\0",
    "ssbu_pia_manager_claim_channel\0",
    "ssbu_pia_manager_get_connected_stations\0",
    "ssbu_pia_manager_release_connected_station\0",
    "ssbu_pia_manager_connected_station_get_id\0",
    "ssbu_pia_manager_connected_station_is_modded\0",
    "ssbu_pia_manager_connected_station_get_mesh_index\0",
    "ssbu_pia_manager_connected_station_send_packet\0",
    "ssbu_pia_manager_connected_station_recv_packet\0",
    "ssbu_pia_manager_get_max_packet_size\0",
];
const ZERO: AtomicUsize = AtomicUsize::new(0);
static FNS: [AtomicUsize; 13] = [ZERO; 13];

type Station = *const u8;
struct Api {
    api_version: extern "C" fn() -> u32,
    install: extern "C" fn(),
    set_enabled: extern "C" fn(bool),
    is_connected: extern "C" fn() -> bool,
    claim_channel: extern "C" fn(*const u8, usize) -> i32,
    get_stations: extern "C" fn(*mut Station, usize) -> usize,
    release: extern "C" fn(Station),
    get_id: extern "C" fn(Station) -> i64,
    is_modded: extern "C" fn(Station) -> bool,
    mesh_index: extern "C" fn(Station) -> i32,
    send: extern "C" fn(Station, u32, *const u8, usize) -> bool,
    recv: extern "C" fn(Station, u32, *mut u8, usize) -> isize,
    max_packet: extern "C" fn() -> usize,
}

unsafe fn resolve() -> Option<Api> {
    for (i, name) in NAMES.iter().enumerate() {
        let mut address: usize = 0;
        skyline::nn::ro::LookupSymbol(&mut address, name.as_ptr());
        if address == 0 {
            return None;
        }
        FNS[i].store(address, Ordering::Relaxed);
    }
    let f = |i: usize| FNS[i].load(Ordering::Relaxed);
    use core::mem::transmute as t;
    Some(Api {
        api_version: t(f(0)), install: t(f(1)), set_enabled: t(f(2)), is_connected: t(f(3)),
        claim_channel: t(f(4)), get_stations: t(f(5)), release: t(f(6)), get_id: t(f(7)), is_modded: t(f(8)),
        mesh_index: t(f(9)), send: t(f(10)), recv: t(f(11)), max_packet: t(f(12)),
    })
}

fn now_ms() -> u64 { tick() / 19_200 }

unsafe fn installed_elsewhere() -> bool {
    HOOK_SITES.iter().any(|(offset, original)| word(base() + offset) != *original)
}

unsafe fn run() {
    std::thread::sleep(Duration::from_secs(START_DELAY_S));
    let api = match resolve() {
        Some(api) => api,
        None => { STATE.store(1, Ordering::Relaxed); record(17, 1, [0; 8]); return; }
    };
    let version = (api.api_version)();
    if version != API_VERSION {
        STATE.store(2, Ordering::Relaxed);
        record(17, 2, [version as u64, 0, 0, 0, 0, 0, 0, 0]);
        return;
    }
    if installed_elsewhere() {
        STATE.store(4, Ordering::Relaxed);
    } else {
        (api.install)();
        (api.set_enabled)(true);
        STATE.store(3, Ordering::Relaxed);
    }
    let channel = (api.claim_channel)(CHANNEL.as_ptr(), CHANNEL.len());
    if channel < 0 {
        record(17, 5, [STATE.load(Ordering::Relaxed) as u64, 0, 0, 0, 0, 0, 0, 0]);
        STATE.store(5, Ordering::Relaxed);
        return;
    }
    let channel = channel as u32;
    record(17, STATE.load(Ordering::Relaxed), [channel as u64, (api.max_packet)() as u64, 0, 0, 0, 0, 0, 0]);
    STATE.store(6, Ordering::Relaxed);
    let mut peers: Vec<Peer> = Vec::with_capacity(8);
    let mut buffer = vec![0u8; (api.max_packet)().max(64)];
    let mut raw: [Station; 8] = [core::ptr::null(); 8];
    let mut last_counts = u32::MAX;
    let mut own = [0u8; 4];
    let mut own_since = 0u64;
    loop {
        let mine = crate::training::arena::cpu_picks();
        if mine != own {
            // Only a change to this console's own CPU restarts the wait (owned_change).
            if owned_change(own, mine, own_cpu(&peers)) { own_since = now_ms(); }
            own = mine;
            OWN_PICK.store(u32::from_le_bytes(own), Ordering::Relaxed);
        }
        if !(api.is_connected)() {
            PICK.store(0, Ordering::Relaxed);
            PICK_OK.store(false, Ordering::Relaxed);
            OWN_CPU.store(NO_INDEX as u32, Ordering::Relaxed);
            if !peers.is_empty() || AGREED.load(Ordering::Relaxed) {
                peers.clear();
                AGREED.store(false, Ordering::Relaxed);
                COUNTS.store(0, Ordering::Relaxed);
                record(18, 0, [0; 8]);
                last_counts = 0;
            }
            std::thread::sleep(Duration::from_millis(IDLE_MS));
            continue;
        }
        let count = (api.get_stations)(raw.as_mut_ptr(), raw.len()).min(raw.len());
        let now = now_ms();
        let mut stations: Vec<(i64, bool, bool)> = Vec::with_capacity(count);
        for &station in raw.iter().take(count) {
            if station.is_null() { continue; }
            let id = (api.get_id)(station);
            let modded = (api.is_modded)(station);
            let mesh = (api.mesh_index)(station);
            let in_mesh = mesh >= 0;
            let index = if (0..NO_INDEX as i32).contains(&mesh) { mesh as u8 } else { NO_INDEX };
            stations.push((id, modded, in_mesh));
            if modded {
                // Read everything this station sent; keep the newest answer.
                loop {
                    let len = (api.recv)(station, channel, buffer.as_mut_ptr(), buffer.len());
                    if len < 0 { break; }
                    if let Some((heard, pick, my_index)) = parse(&buffer[..(len as usize).min(buffer.len())]) {
                        match peers.iter_mut().find(|p| p.id == id) {
                            Some(p) => {
                                if now.saturating_sub(p.last_rx) > FRESH_MS || (heard && !p.peer_heard) { p.since = now; }
                                if pick != p.pick {
                                    if owned_change(p.pick, pick, cpu_of(index, my_index)) { p.pick_since = now; }
                                    p.pick = pick;
                                }
                                p.last_rx = now;
                                p.peer_heard = heard;
                                p.index = index;
                                p.my_index = my_index;
                            }
                            None => peers.push(Peer { id, last_rx: now, peer_heard: heard, since: now, pick, pick_since: now,
                                index, my_index }),
                        }
                    }
                }
                if in_mesh {
                    let hearing = peers.iter().any(|p| p.id == id && now.saturating_sub(p.last_rx) <= FRESH_MS);
                    let packet = packet(hearing, own, index);
                    (api.send)(station, channel, packet.as_ptr(), packet.len());
                }
            }
            (api.release)(station);
        }
        peers.retain(|p| stations.iter().any(|s| s.0 == p.id));
        let (agreed, counts) = evaluate(&peers, &stations, now);
        COUNTS.store(counts, Ordering::Relaxed);
        let mine = if agreed && counts & 0xff == 1 { own_cpu(&peers).map_or(NO_INDEX as u32, |c| c as u32) } else { NO_INDEX as u32 };
        if OWN_CPU.swap(mine, Ordering::Relaxed) != mine {
            let p = peers.first();
            record(150, mine, [mine as u64, p.map_or(NO_INDEX, |p| p.index) as u64, p.map_or(NO_INDEX, |p| p.my_index) as u64,
                counts as u64, 0, 0, 0, 0]);
        }
        let now_pick = agreed_pick(own, own_since, &peers, agreed, now);
        PICK_OK.store(now_pick.is_some(), Ordering::Relaxed);
        let pick = u32::from_le_bytes(now_pick.unwrap_or([0; 4]));
        if PICK.swap(pick, Ordering::Relaxed) != pick {
            let theirs = peers.first().map_or(u32::MAX, |p| u32::from_le_bytes(p.pick));
            record(19, 1, [pick as u64, u32::from_le_bytes(own) as u64, theirs as u64, agreed as u64, 0, 0, 0, 0]);
        }
        if AGREED.swap(agreed, Ordering::Relaxed) != agreed || counts != last_counts {
            record(18, agreed as u32, [counts as u64 & 0xff, counts as u64 >> 8 & 0xff, counts as u64 >> 16 & 0xff,
                counts as u64 >> 24, 0, 0, 0, 0]);
            last_counts = counts;
        }
        std::thread::sleep(Duration::from_millis(SEND_MS));
    }
}

/// Starts the handshake worker: one long-lived thread for the whole boot.
pub fn install() {
    let _ = std::thread::Builder::new().name("dtm_handshake".into()).stack_size(0x10000)
        .spawn(|| unsafe { run() });
}

/// Takes this match's decision (called where the match's rules are set up) and logs it as op 16.
pub fn latch() -> bool {
    let agreed = AGREED.load(Ordering::Relaxed);
    LATCHED.store(agreed, Ordering::Relaxed);
    let ok = agreed && PICK_OK.load(Ordering::Relaxed);
    let pick = if ok { PICK.load(Ordering::Relaxed) } else { 0 };
    LATCHED_PICK.store(pick, Ordering::Relaxed);
    LATCHED_PICK_OK.store(ok, Ordering::Relaxed);
    record(19, 0, [pick as u64, OWN_PICK.load(Ordering::Relaxed) as u64, ok as u64, agreed as u64,
        OWN_CPU.load(Ordering::Relaxed) as u64, 0, 0, 0]);
    let counts = COUNTS.load(Ordering::Relaxed) as u64;
    record(16, agreed as u32, [agreed as u64, STATE.load(Ordering::Relaxed) as u64, counts & 0xff, counts >> 8 & 0xff,
        counts >> 16 & 0xff, counts >> 24, 0, 0]);
    agreed
}

/// This match's decision, as taken by `latch`.
pub fn latched() -> bool { LATCHED.load(Ordering::Relaxed) }

/// This match's CPU picks, as taken by `latch`: CPU 1 fighter, costume, CPU 2 fighter, costume (fighter 0 = Same as P1).
pub fn latched_pick() -> [u8; 4] { LATCHED_PICK.load(Ordering::Relaxed).to_le_bytes() }

/// Whether this match's latched picks are the agreed ones (true) or the fallback (false).
pub fn latched_pick_agreed() -> bool { LATCHED_PICK_OK.load(Ordering::Relaxed) }

/// This console's own CPU for the Arena character select (TAIGA-1-US-184): Some(0) = CPU 1, Some(1) = CPU 2, while
/// every station in the Arena runs the mod and is agreed, and there is exactly one other console. None otherwise: the
/// character select stays vanilla.
pub fn own_cpu_now() -> Option<usize> {
    let c = OWN_CPU.load(Ordering::Relaxed);
    if c < 2 { Some(c as usize) } else { None }
}
