//! Arena CPU experiment plus observational report hooks for SSBU 13.0.5.
//! CPU setup intentionally changes gameplay; no report arguments, payloads, results,
//! or transmission policy are directly changed by the report hooks.
//! Builder entry hooks leave all registers to Skyline's inline-hook trampoline.
//! Save forwards the exact this/Uid pointers and returns the original Result.
//! Hooks only copy small records into a bounded queue with a single reader. A separate
//! thread writes SD files; no file operations or network initialization in hooks.


use std::fs::OpenOptions;
use std::io::Write;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::time::Duration;
use skyline::hooks::{getRegionAddress, InlineCtx, Region};

const CAPACITY: usize = 4096;
const DIRECTORY: &str = "sd:/ultimate/arena-training-probe";
mod cpu;
pub(crate) mod handshake;
pub mod ko_count;
mod training_init;
#[cfg(feature = "partner_test")]
mod lab_seats;
const SIGNATURES: [(usize, [u8; 16]); 3] = [
    (0x1740140, [0xe9,0x23,0xb9,0x6d,0xfc,0x6f,0x01,0xa9,0xfa,0x67,0x02,0xa9,0xf8,0x5f,0x03,0xa9]),
    (0x1746780, [0xff,0x03,0x02,0xd1,0xe8,0x23,0x00,0xfd,0xf7,0x27,0x00,0xf9,0xf6,0x57,0x05,0xa9]),
    (0x168c4d0, [0xff,0xc3,0x01,0xd1,0xf9,0x13,0x00,0xf9,0xf8,0x5f,0x03,0xa9,0xf6,0x57,0x04,0xa9]),
];

#[derive(Clone, Copy)]
struct Event {
    tick: u64,
    call: u64,
    operation: u32, // 1 builder entry, 2 Save entry, 3 Save return
    builder: u32,   // 1 match_data, 2 match_end, 3 session_end
    result: u32,
    mode: u32,
    selector: u32,
    callback: u32,
    sim: u32,
    thread: u64,
    event: [u8; 32],
    values: [u64; 8],
}
impl Event {
    const ZERO: Self = Self { tick:0, call:0, operation:0, builder:0, result:0,
        mode:0, selector:0, callback:0, sim:0, thread:0, event:[0;32], values:[0;8] };
}
mod queue;
pub mod status;
mod teams;
static QUEUE: queue::Queue<Event, CAPACITY> = queue::Queue::new();
static DROPPED: AtomicU64 = AtomicU64::new(0);
static CALL: AtomicU64 = AtomicU64::new(1);
static DATA: AtomicU64 = AtomicU64::new(0);
static MATCH_END: AtomicU64 = AtomicU64::new(0);
static SESSION_END: AtomicU64 = AtomicU64::new(0);
static SAVE_IN: AtomicU64 = AtomicU64::new(0);
static SAVE_OUT: AtomicU64 = AtomicU64::new(0);

fn tick() -> u64 {
    let value: u64;
    unsafe { core::arch::asm!("mrs {}, cntpct_el0", out(reg) value); }
    value
}
fn thread() -> u64 {
    let value: u64;
    unsafe { core::arch::asm!("mrs {}, tpidrro_el0", out(reg) value); }
    // Only a local thread discriminator, never an account or network identity.
    value & 0xffff_ffff
}
fn base() -> usize { unsafe { getRegionAddress(Region::Text) as usize } }
unsafe fn word(address: usize) -> u32 { core::ptr::read_volatile(address as *const u32) }
unsafe fn pointer(address: usize) -> usize { core::ptr::read_volatile(address as *const usize) }
unsafe fn session() -> usize {
    let root = pointer(base() + 0x52c4c58);
    if root == 0 { return 0; }
    let manager = pointer(root + 8);
    if manager == 0 { return 0; }
    pointer(manager + 0x88)
}
unsafe fn event(operation: u32, builder: u32, call: u64, session_arg: usize) -> Event {
    let s = if session_arg != 0 { session_arg } else { session() };
    Event { tick:tick(), call, operation, builder,
        mode:word(base()+0x53050f0), selector:if s == 0 { u32::MAX } else { word(s+0x269c0) },
        sim:word(base()+0x52c5184), thread:thread(), ..Event::ZERO }
}
fn push(record: Event) {
    if !QUEUE.push(record) {
        DROPPED.fetch_add(1, Ordering::Relaxed);
    }
}

fn drain(buffer: &mut [Event; 64]) -> usize {
    for (index, item) in buffer.iter_mut().enumerate() {
        // The observer log writer is the only reader.
        match unsafe { QUEUE.pop() } {
            Some(record) => *item = record,
            None => return index,
        }
    }
    buffer.len()
}

#[skyline::hook(offset = 0x1740140, inline)]
unsafe fn match_data(_ctx: &mut InlineCtx) {
    DATA.fetch_add(1, Ordering::Relaxed);
    push(event(1, 1, CALL.fetch_add(1, Ordering::Relaxed), 0));
}
#[skyline::hook(offset = 0x1746780, inline)]
unsafe fn match_end(_ctx: &mut InlineCtx) {
    MATCH_END.fetch_add(1, Ordering::Relaxed);
    push(event(1, 2, CALL.fetch_add(1, Ordering::Relaxed), 0));
}
#[skyline::hook(offset = 0x168c4d0, inline)]
unsafe fn session_end(ctx: &mut InlineCtx) {
    SESSION_END.fetch_add(1, Ordering::Relaxed);
    let mut record = event(1, 3, CALL.fetch_add(1, Ordering::Relaxed), ctx.registers[0].x() as usize);
    record.callback = ctx.registers[2].w();
    push(record);
}

extern "C" {
    // nnheaders/include/nn/prepo.h: Result PlayReport::Save(const account::Uid&).
    // Hidden C++ this is x0, Uid reference x1, 32-bit Result is w0.
    #[link_name = "_ZN2nn5prepo10PlayReport4SaveERKNS_7account3UidE"]
    fn save_report(report: *mut u8, uid: *const u8) -> u32;
}
#[skyline::hook(replace = save_report)]
unsafe fn observe_save(report: *mut u8, uid: *const u8) -> u32 {
    SAVE_IN.fetch_add(1, Ordering::Relaxed);
    let call = CALL.fetch_add(1, Ordering::Relaxed);
    let mut before = event(2, 0, call, 0);
    // PlayReport begins with char m_EventId[32]. Copy just this public event name,
    // never the report payload, account UID, authentication data, or gathering ID.
    if !report.is_null() {
        for i in 0..32 {
            let value = core::ptr::read_volatile(report.add(i));
            if value == 0 { break; }
            before.event[i] = if value.is_ascii_graphic() { value } else { b'?' };
        }
    }
    push(before);
    let result = original!()(report, uid);
    SAVE_OUT.fetch_add(1, Ordering::Relaxed);
    let mut after = before;
    after.operation = 3;
    after.tick = tick();
    after.result = result;
    push(after);
    result
}

extern "C" {
    #[link_name="_ZN2nn5prepo10PlayReport3AddEPKcl"]
    fn add_int(report:*mut u8,key:*const u8,value:i64)->u32;
    #[link_name="_ZN2nn5prepo10PlayReport3AddEPKcd"]
    fn add_double(report:*mut u8,key:*const u8,value:f64)->u32;
}
unsafe fn report_field(report:*mut u8,key:*const u8,value:u64,result:u32,op:u32) {
    if report.is_null() || key.is_null() {return;}
    let expected=b"ev_match_data\0";
    if !(0..expected.len()).all(|i|core::ptr::read_volatile(report.add(i))==expected[i]) {return;}
    let mut name=[0u8;32];
    for i in 0..32 {let v=core::ptr::read_volatile(key.add(i));if v==0 {break;}name[i]=v;}
    let len=name.iter().position(|b|*b==0).unwrap_or(32);
    let key=&name[..len];
    let allowed=[b"player_num".as_slice(),b"battle_ave_cp_level",b"match_mode",b"match_submode",b"rule_can_pause",b"battle_rule",b"battle_stock",b"battle_time_limit",b"battle_game_time"];
    if !allowed.contains(&key) && !(key.starts_with(b"player_") && key.ends_with(b"kind")) {return;}
    let mut e=event(op,0,CALL.fetch_add(1,Ordering::Relaxed),0);
    e.event=name;e.values[0]=value;e.result=result;push(e);
}
#[skyline::hook(replace=add_int)]
unsafe fn observe_add_int(report:*mut u8,key:*const u8,value:i64)->u32 {
    let result=original!()(report,key,value);
    report_field(report,key,value as u64,result,4);
    result
}
#[skyline::hook(replace=add_double)]
unsafe fn observe_add_double(report:*mut u8,key:*const u8,value:f64)->u32 {
    let result=original!()(report,key,value);
    report_field(report,key,value.to_bits(),result,5);
    result
}

fn signatures_match() -> bool {
    SIGNATURES.iter().all(|(offset, expected)| (0..16).all(|i| unsafe {
        core::ptr::read_volatile((base()+offset+i) as *const u8) == expected[i]
    }))
}
fn write_log(hooked: bool, boot: u64) {
    // Fresh file per boot; never overwrite a previous trial. No network listener.
    if std::fs::create_dir_all(DIRECTORY).is_err() { return; }
    let path = format!("{}/boot-{:016x}.log", DIRECTORY, boot);
    // This Skyline std fork requires create(true) even with create_new(true).
    let mut file = match OpenOptions::new().write(true).create(true).create_new(true).open(&path) {
        Ok(f) => f, Err(_) => return,
    };
    if writeln!(file, "H version=2 hooked={} tick_hz=19200000 boot={}", hooked as u32, boot).is_err() { return; }
    drop(file);
    let mut batch = [Event::ZERO; 64];
    loop {
        // Horizon excludes FTP readers while this writer owns the file. Close it
        // between batches so evidence can be copied without stopping the game.
        let mut file = match OpenOptions::new().append(true).open(&path) {
            Ok(f) => std::io::BufWriter::with_capacity(65536, f),
            Err(_) => { std::thread::sleep(Duration::from_secs(1)); continue; }
        };
        for _ in 0..64 {
            let n = drain(&mut batch);
            for e in batch.iter().take(n) {
                let len = e.event.iter().position(|v| *v == 0).unwrap_or(32);
                let name = core::str::from_utf8(&e.event[..len]).unwrap_or("invalid");
                if writeln!(file, "E tick={} call={} op={} builder={} event={} result={:08x} mode={:08x} selector={} callback={} sim={} thread={:x} v0={:x} v1={:x} v2={:x} v3={:x} v4={:x} v5={:x} v6={:x} v7={:x}",
                    e.tick,e.call,e.operation,e.builder,if name.is_empty(){"-"}else{name},e.result,e.mode,e.selector,e.callback,e.sim,e.thread,e.values[0],e.values[1],e.values[2],e.values[3],e.values[4],e.values[5],e.values[6],e.values[7]).is_err() { return; }
            }
            if n < batch.len() { break; }
        }
        if writeln!(file, "C tick={} data={} match_end={} session_end={} save_in={} save_out={} dropped={}",
            tick(),DATA.load(Ordering::Relaxed),MATCH_END.load(Ordering::Relaxed),SESSION_END.load(Ordering::Relaxed),
            SAVE_IN.load(Ordering::Relaxed),SAVE_OUT.load(Ordering::Relaxed),DROPPED.load(Ordering::Relaxed)).is_err() { return; }
        if file.flush().is_err() { return; }
        drop(file);
        std::thread::sleep(Duration::from_secs(1));
    }
}


/// Lab switch for the report observer and the probe log. Without this file the plugin installs no
/// PlayReport hooks and writes nothing to the SD card; Arena practice itself is unaffected.
const OBSERVE_FLAG: &str = "sd:/ultimate/arena-training-probe/observe";

pub fn main() {
    let boot = tick();
    // Every Arena hook is at a fixed 13.0.5 address: install only when the code there matches.
    let hooked = signatures_match() && cpu::signatures_match() && training_init::signatures_match();
    let observe = std::path::Path::new(OBSERVE_FLAG).exists();
    if hooked {
        if observe {
            skyline::install_hooks!(match_data, match_end, session_end, observe_save, observe_add_int, observe_add_double);
        }
        cpu::install();
        training_init::install();
        handshake::install();
        ko_count::install();
        #[cfg(feature = "partner_test")]
        lab_seats::install();
    }
    if observe {
        let _ = std::thread::Builder::new().name("report_observer".into()).stack_size(0x10000)
            .spawn(move || write_log(hooked, boot));
    }
}

pub fn arena_active() -> bool { cpu::active() }
/// The two players' match slots in this practice match, lowest first: 0 and 1 unless other players left the room before
/// (TAIGA-1-US-287). The game's synchronized input channels go by them; the fighters are entries 0 and 1 either way.
pub fn human_slots() -> [usize; 2] { cpu::human_seats() }
/// This console's own CPU for the Arena character select (TAIGA-1-US-184): Some(0) = CPU 1, Some(1) = CPU 2, only in a
/// Team Battle Arena where every console runs the mod (handshake agreed) and there are exactly two consoles.
pub fn arena_select_own_cpu() -> Option<usize> {
    // The handshake first: the room pointers are read only while a modded peer is connected.
    handshake::own_cpu_now()?;
    match room_status() { status::Room::Ready { own_cpu } => Some(own_cpu), _ => None }
}
/// Whether the Arena this console is in can start Team Training now, and the first thing missing if not
/// (TAIGA-1-US-286). It reads the room's Format through the room pointers: call it only where a room exists (the
/// Arena's lobby, its select, its match setup), or after `handshake::own_cpu_now` said a peer is connected.
pub fn room_status() -> status::Room {
    let (manager, others, link) = handshake::room_inputs();
    let team_battle = unsafe { cpu::room_format() } == Some(cpu::TEAM_BATTLE);
    let old_seats = status::old_seats(unsafe { cpu::room_members() }, handshake::peer_any_slots());
    status::decide(manager, team_battle, others, handshake::own_cpu_now(), old_seats, link)
}
/// Online with exactly one other console, both running the mod (handshake agreed): the Arena select's CPU pick may
/// apply (TAIGA-1-US-184). An atomic load, cheap enough for every draw.
pub fn online() -> bool { handshake::own_cpu_now().is_some() }
pub fn training_active() -> bool { training_init::enabled() }
pub fn practice_round() -> u32 { training_init::round() }
pub fn record(op:u32,slot:u32,values:[u64;8]) { unsafe { let mut e=event(op,slot,CALL.fetch_add(1,Ordering::Relaxed),0);e.values=values;push(e); } }
pub fn sim() -> u32 { unsafe {word(base()+0x52c5184)} }
/// The sim frame Arena practice starts its shared session at: the peers' handshake through the input stream, its held
/// markers and the native menu. 180 cleared the vanilla entrances and READY/GO, and fighter input waited for it. With the
/// quick start (TAIGA-1-US-169: the entrance state ends at sim 3, ready-go right after) it's 10, so players can move at
/// once. Decided from this match's rules, the same on both consoles.
/// This match took the quick start (TAIGA-1-US-169).
pub fn quick_start() -> bool { training_init::quick_start() }
pub fn practice_start_sim() -> u32 { if training_init::quick_start() {10} else {180} }
