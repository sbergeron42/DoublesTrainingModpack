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
//!
//! Since TAIGA-1-US-198 (protocol 6) the session's start settings go over this channel before the match. Each console
//! keeps the start rows `send_start` would send from its saved settings (built by the `dtm_start_rows` thread outside a
//! session) and sends them every half second in a start packet; the hello carries their digest and the digest of the
//! rows held from the peer. At the latch both consoles decide (`start_source`) whether this match's session starts from
//! the CPU 1 owner's rows, applied locally before any gameplay frame (training::arena_menu::begin), instead of Row
//! commands sent through the fighter inputs in the match, which held the host's player for about 6 s.
use super::*;
use std::sync::atomic::{AtomicU32, AtomicUsize};
#[path = "handshake_logic.rs"]
mod logic;
use logic::*;
use super::status::{self, Link, Manager};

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
/// How far the handshake is with the one other console (`status::Link`), while it isn't agreed (TAIGA-1-US-286).
static LINK: AtomicU32 = AtomicU32::new(Link::Connecting as u32);
/// TAIGA-1-US-198: this console's own start rows and their digest (`dtm_start_rows`), the rows held from the peer, the
/// start rows the session would use now (`start_source`), and this match's latched copy.
static OWN_ROWS: std::sync::Mutex<Option<(u32, Vec<StartRow>)>> = std::sync::Mutex::new(None);
static HELD_ROWS: std::sync::Mutex<Option<(u32, Vec<StartRow>)>> = std::sync::Mutex::new(None);
static START_NOW: std::sync::Mutex<Option<(bool, Vec<StartRow>)>> = std::sync::Mutex::new(None);
static LATCHED_START: std::sync::Mutex<Option<Vec<StartRow>>> = std::sync::Mutex::new(None);
/// How often the start packet goes out (every Nth hello).
const START_EVERY: u32 = 10;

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

/// TAIGA-1-US-287: when the ready panel closed with practice on (ms), 0 otherwise. For FREEZE_MS after it, or until the
/// match's rules step (`latch`), a station that joins doesn't change this console's answer: both consoles closed the panel
/// together, but each would see the newcomer at its own moment.
static PANEL_YES: AtomicU64 = AtomicU64::new(0);
/// Whether the peer's latest hello says its own answer is yes too (`both_ready`).
static PEER_READY: AtomicBool = AtomicBool::new(false);
/// Whether the peer also starts practice from any two match slots (`CAP_SLOTS`).
static PEER_SLOTS: AtomicBool = AtomicBool::new(false);

/// The ready panel closed with everyone on one color and practice on (training_init::ring_order_colors).
pub fn panel_said_yes() { PANEL_YES.store(now_ms().max(1), Ordering::Relaxed); }
/// Whether the peer starts practice from any two match slots.
pub fn peer_any_slots() -> bool { PEER_SLOTS.load(Ordering::Relaxed) }

/// Lab only: `inject-drop` in the probe folder holds "silent period" in ms, and this console neither sends nor hears for the
/// first `silent` ms of every `period` (TAIGA-1-US-287's check that both consoles still decide the same).
#[cfg(feature = "partner_test")]
fn injected_silence(now: u64) -> bool {
    static SILENT: AtomicU32 = AtomicU32::new(0);
    static PERIOD: AtomicU32 = AtomicU32::new(0);
    static READ_AT: AtomicU64 = AtomicU64::new(0);
    static WAS: AtomicBool = AtomicBool::new(false);
    if now.saturating_sub(READ_AT.load(Ordering::Relaxed)) > 2000 {
        READ_AT.store(now, Ordering::Relaxed);
        let text = std::fs::read_to_string(format!("{}/inject-drop", DIRECTORY)).unwrap_or_default();
        let mut n = text.split_whitespace().filter_map(|w| w.parse::<u32>().ok());
        SILENT.store(n.next().unwrap_or(0), Ordering::Relaxed);
        PERIOD.store(n.next().unwrap_or(0), Ordering::Relaxed);
    }
    let period = PERIOD.load(Ordering::Relaxed) as u64;
    let silent = period > 0 && now % period < SILENT.load(Ordering::Relaxed) as u64;
    if WAS.swap(silent, Ordering::Relaxed) != silent { record(201, silent as u32, [silent as u64, now, 0, 0, 0, 0, 0, 0]); }
    silent
}
#[cfg(not(feature = "partner_test"))]
fn injected_silence(_now: u64) -> bool { false }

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
    let mut round = 0u32;
    let mut last_source = u32::MAX;
    // Lab only (TAIGA-1-US-286): phantom stations without the mod, as many as the file says, read once a second.
    #[cfg(feature = "partner_test")]
    let mut phantoms = 0i64;
    // Every station seen: its id, since when, and whether its last packet of ours was of another version.
    let mut seen: Vec<(i64, u64, bool)> = Vec::with_capacity(8);
    loop {
        round = round.wrapping_add(1);
        let own_rows = OWN_ROWS.lock().map(|g| g.clone()).unwrap_or(None);
        let own_digest = own_rows.as_ref().map_or(0, |r| r.0);
        let start_bytes = if round % START_EVERY == 0 {
            own_rows.as_ref().and_then(|(_, rows)| start_packet(rows, buffer.len()))
        } else { None };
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
            PEER_READY.store(false, Ordering::Relaxed);
            PEER_SLOTS.store(false, Ordering::Relaxed);
            // Also without any modded peer, which the block below doesn't cover (TAIGA-1-US-286).
            COUNTS.store(0, Ordering::Relaxed);
            LINK.store(Link::Connecting as u32, Ordering::Relaxed);
            seen.clear();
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
        let deaf = injected_silence(now);
        let panel = PANEL_YES.load(Ordering::Relaxed);
        let frozen = panel != 0 && now.saturating_sub(panel) < FREEZE_MS && peers.iter().any(|p| p.held);
        let mut stations: Vec<(i64, bool, bool)> = Vec::with_capacity(count);
        #[cfg(feature = "partner_test")]
        {
            if round % 20 == 0 {
                let n = std::fs::read_to_string("sd:/ultimate/arena-training-probe/lobby_phantoms").ok()
                    .and_then(|s| s.trim().parse::<i64>().ok()).unwrap_or(0).clamp(0, 6);
                if n != phantoms { record(232, n as u32, [0; 8]); phantoms = n; }
            }
            for i in 0..phantoms { stations.push((-1000 - i, false, true)); }
        }
        for &station in raw.iter().take(count) {
            if station.is_null() { continue; }
            let id = (api.get_id)(station);
            let modded = (api.is_modded)(station);
            let mesh = (api.mesh_index)(station);
            let in_mesh = mesh >= 0;
            let index = if (0..NO_INDEX as i32).contains(&mesh) { mesh as u8 } else { NO_INDEX };
            // Between the panel's yes and the match, a newcomer doesn't count (TAIGA-1-US-287).
            if frozen && !peers.iter().any(|p| p.id == id) { (api.release)(station); continue; }
            stations.push((id, modded, in_mesh));
            let at = seen.iter().position(|s| s.0 == id).unwrap_or_else(|| { seen.push((id, now, false)); seen.len() - 1 });
            if modded {
                // Read everything this station sent; keep the newest answer.
                loop {
                    let len = (api.recv)(station, channel, buffer.as_mut_ptr(), buffer.len());
                    if len < 0 { break; }
                    if deaf { continue; }
                    let data = &buffer[..(len as usize).min(buffer.len())];
                    if other_version(data, crate::training::arena_wire::SCHEMA) { seen[at].2 = true; continue; }
                    if let Some((digest, rows)) = parse_start(data) {
                        if let Ok(mut held) = HELD_ROWS.lock() {
                            if held.as_ref().map_or(true, |h| h.0 != digest) {
                                record(198, 1, [digest as u64, rows.len() as u64, 0, 0, 0, 0, 0, 0]);
                                *held = Some((digest, rows));
                            }
                        }
                        continue;
                    }
                    if let Some((heard, pick, my_index, their_own, their_held, caps)) = parse(data, crate::training::arena_wire::SCHEMA) {
                        seen[at].2 = false;
                        match peers.iter_mut().find(|p| p.id == id) {
                            Some(p) => {
                                if now.saturating_sub(p.last_rx) > FRESH_MS || (heard && !p.peer_heard) { p.since = now; }
                                if pick != p.pick {
                                    if owned_change(p.pick, pick, cpu_of(index, my_index)) { p.pick_since = now; }
                                    p.pick = pick;
                                }
                                if their_own != p.own_digest || their_held != p.held_digest { p.digest_since = now; }
                                p.last_rx = now;
                                p.peer_heard = heard;
                                p.index = index;
                                p.my_index = my_index;
                                p.own_digest = their_own;
                                p.held_digest = their_held;
                                p.caps = caps;
                                if heard { p.last_heard = now; }
                            }
                            None => peers.push(Peer { id, last_rx: now, peer_heard: heard, since: now, pick, pick_since: now,
                                index, my_index, own_digest: their_own, held_digest: their_held, digest_since: now,
                                caps, last_heard: if heard { now } else { 0 }, held: false }),
                        }
                    }
                }
                if in_mesh && !deaf {
                    let hearing = peers.iter().any(|p| p.id == id && now.saturating_sub(p.last_rx) <= FRESH_MS);
                    let held_digest = HELD_ROWS.lock().map_or(0, |h| h.as_ref().map_or(0, |h| h.0));
                    let packet = packet(hearing, own, index, own_digest, held_digest, crate::training::arena_wire::SCHEMA,
                        OWN_CAPS | if AGREED.load(Ordering::Relaxed) { CAP_READY } else { 0 });
                    (api.send)(station, channel, packet.as_ptr(), packet.len());
                    if let Some(bytes) = &start_bytes {
                        (api.send)(station, channel, bytes.as_ptr(), bytes.len());
                    }
                }
            }
            (api.release)(station);
        }
        peers.retain(|p| stations.iter().any(|s| s.0 == p.id));
        update_holds(&mut peers, &stations, now);
        seen.retain(|s| stations.iter().any(|t| t.0 == s.0));
        let link = match seen.as_slice() {
            [(id, ..)] if peers.iter().any(|p| p.id == *id && seats_blocked(p)) => Link::OldSeats,
            [(id, since, other)] => status::link(peers.iter().any(|p| p.id == *id), *other, now.saturating_sub(*since)),
            _ => Link::Connecting,
        };
        LINK.store(link as u32, Ordering::Relaxed);
        let (agreed, counts) = evaluate(&peers, &stations, now);
        PEER_READY.store(both_ready(agreed, &peers), Ordering::Relaxed);
        PEER_SLOTS.store(!peers.is_empty() && peers.iter().all(|p| p.caps & CAP_SLOTS != 0), Ordering::Relaxed);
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
        // TAIGA-1-US-198: where this match's start settings would come from now.
        let held = HELD_ROWS.lock().map(|g| g.clone()).unwrap_or(None);
        let source = start_source(&peers, agreed, own_digest, held.as_ref().map_or(0, |h| h.0), now);
        let start = match source {
            Some(true) => own_rows.map(|(_, rows)| (true, rows)),
            Some(false) => held.map(|(_, rows)| (false, rows)),
            None => None,
        };
        let code = start.as_ref().map_or(0, |(mine, rows)| if *mine { 1 } else { 2 } | (rows.len() as u32) << 8);
        if code != last_source {
            let p = peers.first();
            record(198, 2, [code as u64 & 0xff, code as u64 >> 8, own_digest as u64,
                HELD_ROWS.lock().map_or(0, |h| h.as_ref().map_or(0, |h| h.0)) as u64,
                p.map_or(0, |p| p.own_digest) as u64, p.map_or(0, |p| p.held_digest) as u64, 0, 0]);
            last_source = code;
        }
        if let Ok(mut s) = START_NOW.lock() { *s = start; }
        if AGREED.swap(agreed, Ordering::Relaxed) != agreed || counts != last_counts {
            record(18, agreed as u32, [counts as u64 & 0xff, counts as u64 >> 8 & 0xff, counts as u64 >> 16 & 0xff,
                counts as u64 >> 24, 0, 0, 0, 0]);
            last_counts = counts;
        }
        std::thread::sleep(Duration::from_millis(SEND_MS));
    }
}

/// Starts the handshake worker: one long-lived thread for the whole boot. And `dtm_start_rows` (TAIGA-1-US-198): once a
/// second, outside an Arena session, this console's start rows from its saved settings when they changed. It builds a
/// TUI of its own (create_app), which needs a larger stack than the handshake's.
pub fn install() {
    let _ = std::thread::Builder::new().name("dtm_handshake".into()).stack_size(0x10000)
        .spawn(|| unsafe { run() });
    let _ = std::thread::Builder::new().name("dtm_start_rows".into()).stack_size(0x100000)
        .spawn(start_rows_worker);
}

fn start_rows_worker() {
    std::thread::sleep(Duration::from_secs(START_DELAY_S));
    let mut last = String::new();
    loop {
        std::thread::sleep(Duration::from_secs(1));
        if crate::training::arena_menu::in_session() { continue; }
        let (key, menu, profiles) = crate::training::arena_menu::saved_settings();
        if key == last { continue; }
        let rows: Vec<StartRow> = crate::training::arena_menu::start_rows(&menu, &profiles);
        let digest = rows_digest(&rows);
        record(198, 0, [digest as u64, rows.len() as u64, 0, 0, 0, 0, 0, 0]);
        if let Ok(mut own) = OWN_ROWS.lock() { *own = Some((digest, rows)); }
        last = key;
    }
}

/// Takes this match's decision (called where the match's rules are set up) and logs it as op 16.
pub fn latch() -> bool {
    // Both consoles' answers (TAIGA-1-US-287): the peer's comes with each of its hellos.
    let own = AGREED.load(Ordering::Relaxed);
    let agreed = own && PEER_READY.load(Ordering::Relaxed);
    LATCHED.store(agreed, Ordering::Relaxed);
    let panel = PANEL_YES.swap(0, Ordering::Relaxed);
    let ok = agreed && PICK_OK.load(Ordering::Relaxed);
    let pick = if ok { PICK.load(Ordering::Relaxed) } else { 0 };
    LATCHED_PICK.store(pick, Ordering::Relaxed);
    LATCHED_PICK_OK.store(ok, Ordering::Relaxed);
    record(19, 0, [pick as u64, OWN_PICK.load(Ordering::Relaxed) as u64, ok as u64, agreed as u64,
        OWN_CPU.load(Ordering::Relaxed) as u64, 0, 0, 0]);
    // TAIGA-1-US-198: this match's start rows, when both consoles have them.
    let start = if agreed { START_NOW.lock().map(|g| g.clone()).unwrap_or(None) } else { None };
    record(198, 3, [start.as_ref().map_or(0, |s| if s.0 { 1 } else { 2 }), start.as_ref().map_or(0, |s| s.1.len() as u64),
        rows_digest(start.as_ref().map_or(&[][..], |s| &s.1[..])) as u64, 0, 0, 0, 0, 0]);
    if let Ok(mut l) = LATCHED_START.lock() { *l = start.map(|s| s.1); }
    let counts = COUNTS.load(Ordering::Relaxed) as u64;
    record(16, agreed as u32, [agreed as u64, STATE.load(Ordering::Relaxed) as u64, counts & 0xff, counts >> 8 & 0xff,
        counts >> 16 & 0xff, counts >> 24, own as u64, if panel == 0 { 0 } else { now_ms().saturating_sub(panel) }]);
    agreed
}

/// This match's decision, as taken by `latch`.
pub fn latched() -> bool { LATCHED.load(Ordering::Relaxed) }

/// This match's CPU picks, as taken by `latch`: CPU 1 fighter, costume, CPU 2 fighter, costume (fighter 0 = Same as P1).
pub fn latched_pick() -> [u8; 4] { LATCHED_PICK.load(Ordering::Relaxed).to_le_bytes() }

/// Whether this match's latched picks are the agreed ones (true) or the fallback (false).
pub fn latched_pick_agreed() -> bool { LATCHED_PICK_OK.load(Ordering::Relaxed) }

/// This match's start rows, as taken by `latch` (TAIGA-1-US-198): Some when the session starts from them on both
/// consoles, None for the old path (the host's Row commands in the match).
pub fn latched_start() -> Option<Vec<(u16, u8, u8)>> { LATCHED_START.lock().map(|g| g.clone()).unwrap_or(None) }

/// This console's own CPU for the Arena character select (TAIGA-1-US-184): Some(0) = CPU 1, Some(1) = CPU 2, while
/// every station in the Arena runs the mod and is agreed, and there is exactly one other console. None otherwise: the
/// character select stays vanilla.
pub fn own_cpu_now() -> Option<usize> {
    let c = OWN_CPU.load(Ordering::Relaxed);
    if c < 2 { Some(c as usize) } else { None }
}

/// What the room's answer (`status::decide`) needs from here: the worker's state, the other consoles in the Arena, and the
/// link with the one other console (TAIGA-1-US-286).
pub fn room_inputs() -> (Manager, u32, Link) {
    let manager = match STATE.load(Ordering::Relaxed) {
        1 => Manager::Missing,
        2 => Manager::WrongApi,
        5 => Manager::NoChannel,
        6 => Manager::Running,
        _ => Manager::Starting,
    };
    (manager, COUNTS.load(Ordering::Relaxed) & 0xff, Link::from_u8(LINK.load(Ordering::Relaxed) as u8))
}
