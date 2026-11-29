//! TAIGA-1-US-42, measuring how much of each core the game leaves free (`partner_core_probe`, test builds only): could more plan
//! workers, or a head start in the hitlag, get the time the searches need without taking it from the game?
//!
//! One small thread per core the game may use, held on that core, wakes every `EVERY` and reads the kernel's idle time for its core
//! (svcGetInfo IdleTickCount: the core's idle thread's CPU time, readable only from that core). The threads sleep between reads, so
//! they take next to no time themselves. `cp_line` logs each core's last reading each frame; the plan worker's own CPU time is added
//! up per job (`plan_worker::cpu_ticks`). The difference between two readings over the system ticks between them is the share of
//! the core nothing ran on.

use core::sync::atomic::{AtomicBool, AtomicU32, AtomicU64, Ordering::Relaxed};
use std::time::Duration;

const CORES: usize = 4;
const EVERY: Duration = Duration::from_millis(2);
const STACK: usize = 0x4000;
/// svcGetInfo's IdleTickCount.
const INFO_IDLE_TICK_COUNT: u32 = 10;

static STARTED: AtomicBool = AtomicBool::new(false);
static MASK: AtomicU64 = AtomicU64::new(0);
static IDLE: [AtomicU64; CORES] = [AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0)];
static AT: [AtomicU64; CORES] = [AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0)];
/// The last failed read's result code, or the core the thread found itself on if not its own (+0x1000), per core.
static ERR: [AtomicU32; CORES] = [AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0)];

extern "C" {
    #[link_name = "\u{1}_ZN2nn2os17SetThreadCoreMaskEPNS0_10ThreadTypeEim"]
    fn SetThreadCoreMask(thread: *mut skyline::nn::os::ThreadType, ideal_core: i32, affinity_mask: u64);
    #[link_name = "\u{1}_ZN2nn2os20GetCurrentCoreNumberEv"]
    fn GetCurrentCoreNumber() -> i32;
}

/// The system tick (19.2 MHz).
pub fn tick() -> u64 {
    let t: u64;
    unsafe {
        core::arch::asm!("mrs {0}, cntpct_el0", out(reg) t, options(nomem, nostack));
    }
    t
}

/// svcGetInfo: (result, value).
pub unsafe fn get_info(id0: u32, handle: u32, id1: u64) -> (u32, u64) {
    let rc: u64;
    let out: u64;
    core::arch::asm!(
        "svc 0x29",
        inout("x0") 0u64 => rc,
        inout("x1") id0 as u64 => out,
        inout("x2") handle as u64 => _,
        inout("x3") id1 => _,
        out("x4") _,
        out("x5") _,
        out("x6") _,
        out("x7") _,
        options(nostack)
    );
    (rc as u32, out)
}

/// The calling thread's own CPU time in system ticks (svcGetInfo ThreadTickCount on the current thread's pseudo handle), or 0.
pub fn own_cpu_ticks() -> u64 {
    let (rc, v) = unsafe { get_info(0xF000_0002, 0xFFFF_8000, u64::MAX) };
    if rc == 0 {
        v
    } else {
        0
    }
}

/// Starts the threads, once.
pub fn start() {
    if STARTED.swap(true, Relaxed) {
        return;
    }
    let mask = unsafe { skyline::nn::os::GetThreadAvailableCoreMask() };
    MASK.store(mask, Relaxed);
    for core in 0..CORES {
        if mask & (1 << core) != 0 {
            let _ = std::thread::Builder::new().stack_size(STACK).spawn(move || sampler(core));
        }
    }
}

fn sampler(core: usize) {
    unsafe {
        SetThreadCoreMask(skyline::nn::os::GetCurrentThread(), core as i32, 1 << core);
    }
    loop {
        let on = unsafe { GetCurrentCoreNumber() };
        if on == core as i32 {
            let (rc, idle) = unsafe { get_info(INFO_IDLE_TICK_COUNT, 0, u64::MAX) };
            let at = tick();
            if rc == 0 {
                IDLE[core].store(idle, Relaxed);
                AT[core].store(at, Relaxed);
            } else {
                ERR[core].store(rc, Relaxed);
            }
        } else {
            ERR[core].store(0x1000 + on.max(0) as u32, Relaxed);
        }
        std::thread::sleep(EVERY);
    }
}

/// This frame's line: the game thread's tick and core, each core's last idle reading and when it was taken, the plan worker's CPU
/// time so far and its priority now.
pub fn cp_line(now: u32) -> String {
    let mut s = format!("CP f={now} t={} core={}", tick(), unsafe { GetCurrentCoreNumber() });
    let mask = MASK.load(Relaxed);
    for core in 0..CORES {
        if mask & (1 << core) != 0 {
            s.push_str(&format!(" i{core}={}@{}", IDLE[core].load(Relaxed), AT[core].load(Relaxed)));
            let err = ERR[core].load(Relaxed);
            if err != 0 {
                s.push_str(&format!(" e{core}={err:#x}"));
            }
        }
    }
    let (busy, jobs) = super::plan_worker::cpu_ticks();
    s.push_str(&format!(" w={busy} wj={jobs} wp={}", super::plan_worker::priority_now()));
    s
}

/// The time spent in the P1 and opponent hooks since the last `FT` line (system ticks).
static OTHER_TICKS: AtomicU64 = AtomicU64::new(0);

/// Times a hook's call: `Other` adds its time to the next `FT` line; `Partner` logs the frame's line when it ends (any return):
/// the frame, the tick it began at, the partner's time this frame and the other hooks' since the last line.
pub enum FrameTimer {
    Partner(u32, u64),
    Other(u64),
}

impl FrameTimer {
    pub fn partner(now: u32) -> FrameTimer {
        FrameTimer::Partner(now, tick())
    }
    pub fn other() -> FrameTimer {
        FrameTimer::Other(tick())
    }
}

impl Drop for FrameTimer {
    fn drop(&mut self) {
        let t = tick();
        match *self {
            FrameTimer::Other(t0) => {
                OTHER_TICKS.fetch_add(t.saturating_sub(t0), Relaxed);
            }
            FrameTimer::Partner(now, t0) => {
                let other = OTHER_TICKS.swap(0, Relaxed);
                super::rep::note_early(format!("FT f={now} t={t0} p_us={} o_us={}", t.saturating_sub(t0) * 10 / 192, other * 10 / 192));
            }
        }
    }
}
