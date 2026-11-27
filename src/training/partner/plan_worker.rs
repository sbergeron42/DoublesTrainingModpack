//! One long-lived thread at the lowest priority, for the two-calculation return's first-plan search (TAIGA-1-US-21,
//! `training_mod_partner::two_calc`): the search runs during the target's hitlag on its predicted flight, here, so the frame the plan
//! is due only checks it. At the lowest priority it only runs while the game's own threads on its core wait (the time a frame leaves
//! free), so it can't hold a frame up.
//!
//! One thread, for good (as `rep`'s writer): a thread per job would abort the game at about the 60th (nn::os::CreateThread,
//! 2003-0013, on Switch). One job waits at a time: a newer one replaces it. The game's thread never waits on this one's locks
//! (`try_lock` only).

use core::sync::atomic::{AtomicBool, AtomicI32, Ordering::Relaxed};
use std::sync::Mutex;
use std::time::Duration;

type Job = Box<dyn FnOnce() + Send + 'static>;

/// nn::os's lowest thread priority (its highest is 0, the default 16).
const LOWEST_PRIORITY: i32 = 31;
/// How often the thread looks for a job while idle.
const POLL: Duration = Duration::from_millis(1);

/// The thread's stack: the search runs on the game's thread too, but the mod's other threads set theirs (the default may be small).
const STACK: usize = 0x100000;

static PENDING: Mutex<Option<Job>> = Mutex::new(None);
static STARTED: AtomicBool = AtomicBool::new(false);
static FAILED: AtomicBool = AtomicBool::new(false);
/// The thread's priority before and after it lowered its own (-1 until it started), for the log.
static PRIORITY_WAS: AtomicI32 = AtomicI32::new(-1);
static PRIORITY_NOW: AtomicI32 = AtomicI32::new(-1);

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

fn worker_loop() {
    unsafe {
        let me = skyline::nn::os::GetCurrentThread();
        PRIORITY_WAS.store(skyline::nn::os::GetThreadPriority(me), Relaxed);
        skyline::nn::os::ChangeThreadPriority(me, LOWEST_PRIORITY);
        PRIORITY_NOW.store(skyline::nn::os::GetThreadPriority(me), Relaxed);
    }
    loop {
        let job = PENDING.try_lock().ok().and_then(|mut p| p.take());
        match job {
            Some(job) => job(),
            None => std::thread::sleep(POLL),
        }
    }
}
