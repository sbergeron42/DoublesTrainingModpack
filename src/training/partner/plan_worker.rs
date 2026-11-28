//! One long-lived thread at the lowest priority, for the two-calculation return's first-plan search (TAIGA-1-US-21,
//! `training_mod_partner::two_calc`): the search runs during the target's hitlag on its predicted flight, here, so the frame the plan
//! is due only checks it. At the lowest priority it only runs while the game's own threads on its core wait (the time a frame leaves
//! free), so it can't hold a frame up.
//!
//! One thread, for good (as `rep`'s writer): a thread per job would abort the game at about the 60th (nn::os::CreateThread,
//! 2003-0013, on Switch). One job waits at a time: a newer one replaces it. The game's thread never waits on this one's locks
//! (`try_lock` only).
//!
//! Its cores: every core the game may use, ideally core 2. Left on the core it was made on (Switch 1, 2026-11-27), 11 of 20
//! searches weren't done by the launch, 8 frames after they were sent, and the ones that were took 36-553 ms for a few ms of work:
//! a game thread busy on that core leaves a lowest-priority thread no time. With all cores allowed the kernel can run it on
//! whichever one goes idle.

use core::sync::atomic::{AtomicBool, AtomicI32, AtomicPtr, AtomicU64, Ordering::Relaxed};
use std::sync::Mutex;
use std::time::Duration;

type Job = Box<dyn FnOnce() + Send + 'static>;

/// nn::os's lowest thread priority (its highest is 0, the default 16).
const LOWEST_PRIORITY: i32 = 31;
/// How often the thread looks for a job while idle.
const POLL: Duration = Duration::from_millis(1);

/// The core it's best run on, if the game may use it (the main thread is on core 0).
const IDEAL_CORE: i32 = 2;

extern "C" {
    // nn::os, imported by 13.0.5 main from the SDK (skyline's nnsdk doesn't declare them).
    #[link_name = "\u{1}_ZN2nn2os17SetThreadCoreMaskEPNS0_10ThreadTypeEim"]
    fn SetThreadCoreMask(thread: *mut skyline::nn::os::ThreadType, ideal_core: i32, affinity_mask: u64);
    #[link_name = "\u{1}_ZN2nn2os20GetCurrentCoreNumberEv"]
    fn GetCurrentCoreNumber() -> i32;
}

/// The thread's stack: the search runs on the game's thread too, but the mod's other threads set theirs (the default may be small).
const STACK: usize = 0x100000;

static PENDING: Mutex<Option<Job>> = Mutex::new(None);
static STARTED: AtomicBool = AtomicBool::new(false);
static FAILED: AtomicBool = AtomicBool::new(false);
/// The thread's priority before and after it lowered its own (-1 until it started), for the log.
static PRIORITY_WAS: AtomicI32 = AtomicI32::new(-1);
static PRIORITY_NOW: AtomicI32 = AtomicI32::new(-1);
/// The cores it may run on, and the one its last job ended on (-1 until then), for the log.
static CORE_MASK: AtomicU64 = AtomicU64::new(0);
static LAST_CORE: AtomicI32 = AtomicI32::new(-1);
/// The thread itself, once started (`boost`).
static THREAD: AtomicPtr<skyline::nn::os::ThreadType> = AtomicPtr::new(core::ptr::null_mut());

/// While the game's thread waits for a job's answer (the head start, TAIGA-1-US-21): the thread back at the priority it started
/// with (`true`), so it isn't left the time a frame leaves free; then at the lowest again (`false`).
pub fn boost(on: bool) {
    let thread = THREAD.load(Relaxed);
    let priority = if on { PRIORITY_WAS.load(Relaxed) } else { LOWEST_PRIORITY };
    if !thread.is_null() && priority >= 0 {
        unsafe {
            skyline::nn::os::ChangeThreadPriority(thread, priority);
        }
    }
}

/// Hands a job to the thread, starting it the first time. False if the thread couldn't be made or the queue was busy this instant
/// (the job is dropped: the plan's frame then searches as before).
pub fn submit(job: Job) -> bool {
    if !STARTED.swap(true, Relaxed) && std::thread::Builder::new().stack_size(STACK).spawn(worker_loop).is_err() {
        FAILED.store(true, Relaxed);
    }
    if FAILED.load(Relaxed) {
        return false;
    }
    match PENDING.try_lock() {
        Ok(mut pending) => {
            *pending = Some(job);
            true
        }
        Err(_) => false,
    }
}

/// The thread's priority before it lowered it, and now (-1 before it started).
pub fn priorities() -> (i32, i32) {
    (PRIORITY_WAS.load(Relaxed), PRIORITY_NOW.load(Relaxed))
}

/// The cores it may run on (a mask) and the core its last job ended on.
pub fn cores() -> (u64, i32) {
    (CORE_MASK.load(Relaxed), LAST_CORE.load(Relaxed))
}

/// `partner_core_probe`: the CPU time the thread's finished jobs took (system ticks), and how many.
#[cfg(feature = "partner_core_probe")]
static CPU_TICKS: AtomicU64 = AtomicU64::new(0);
#[cfg(feature = "partner_core_probe")]
static JOBS: AtomicU64 = AtomicU64::new(0);
#[cfg(feature = "partner_core_probe")]
pub fn cpu_ticks() -> (u64, u64) {
    (CPU_TICKS.load(Relaxed), JOBS.load(Relaxed))
}

/// The thread's priority now (-1 before it started), boosts included.
#[cfg(feature = "partner_core_probe")]
pub fn priority_now() -> i32 {
    let thread = THREAD.load(Relaxed);
    if thread.is_null() {
        -1
    } else {
        unsafe { skyline::nn::os::GetThreadPriority(thread) }
    }
}

fn worker_loop() {
    unsafe {
        let me = skyline::nn::os::GetCurrentThread();
        THREAD.store(me, Relaxed);
        PRIORITY_WAS.store(skyline::nn::os::GetThreadPriority(me), Relaxed);
        skyline::nn::os::ChangeThreadPriority(me, LOWEST_PRIORITY);
        PRIORITY_NOW.store(skyline::nn::os::GetThreadPriority(me), Relaxed);
        let available = skyline::nn::os::GetThreadAvailableCoreMask();
        if available != 0 {
            let ideal = if available & (1 << IDEAL_CORE) != 0 { IDEAL_CORE } else { 63 - available.leading_zeros() as i32 };
            SetThreadCoreMask(me, ideal, available);
            CORE_MASK.store(available, Relaxed);
        }
    }
    loop {
        let job = PENDING.try_lock().ok().and_then(|mut p| p.take());
        match job {
            Some(job) => {
                #[cfg(feature = "partner_core_probe")]
                let cpu_was = super::core_probe::own_cpu_ticks();
                job();
                LAST_CORE.store(unsafe { GetCurrentCoreNumber() }, Relaxed);
                #[cfg(feature = "partner_core_probe")]
                {
                    CPU_TICKS.fetch_add(super::core_probe::own_cpu_ticks().saturating_sub(cpu_was), Relaxed);
                    JOBS.fetch_add(1, Relaxed);
                }
            }
            None => std::thread::sleep(POLL),
        }
    }
}
