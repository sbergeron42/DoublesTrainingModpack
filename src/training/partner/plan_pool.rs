//! Helper threads for one search's plans that don't depend on each other (TAIGA-1-US-42): while a search freezes the game's thread,
//! about 2.6 of the Switch's 4 cores sit idle (Switch 1, the core probe, 2026-11-28). `run` hands out a batch's task numbers to the
//! calling thread and the helpers; each task writes its own slot, so the results don't depend on which thread ran what.
//!
//! The helpers live for good (a thread per search would abort the game at about the 60th: `plan_worker`) at the lowest priority, so
//! they only take time the game's threads leave. One batch at a time: a second caller (the plan worker's head start while the game
//! thread searches) runs its tasks alone. The batch lives on the caller's stack; `USERS` makes the caller wait until no helper can
//! still reach it before returning.

use core::sync::atomic::{AtomicBool, AtomicPtr, AtomicUsize, Ordering::SeqCst};
use std::sync::Mutex;
use std::time::Duration;

/// Helpers besides the caller: the Switch's 4 cores, less the caller's.
const HELPERS: usize = 3;
const LOWEST_PRIORITY: i32 = 31;
const POLL: Duration = Duration::from_millis(1);
/// How often the caller looks whether the helpers are done.
const WAIT: Duration = Duration::from_micros(200);
const STACK: usize = 0x100000;

struct Batch {
    task: *const (dyn Fn(usize) + Sync),
    n: usize,
    next: AtomicUsize,
    done: AtomicUsize,
}

static CURRENT: AtomicPtr<Batch> = AtomicPtr::new(core::ptr::null_mut());
/// Helpers between taking `CURRENT` and letting go of it.
static USERS: AtomicUsize = AtomicUsize::new(0);
static ONE_BATCH: Mutex<()> = Mutex::new(());
static STARTED: AtomicBool = AtomicBool::new(false);
static ALIVE: AtomicUsize = AtomicUsize::new(0);
/// Tasks the helpers ran (not the caller), for the log.
static HELPED: AtomicUsize = AtomicUsize::new(0);

extern "C" {
    #[link_name = "\u{1}_ZN2nn2os17SetThreadCoreMaskEPNS0_10ThreadTypeEim"]
    fn SetThreadCoreMask(thread: *mut skyline::nn::os::ThreadType, ideal_core: i32, affinity_mask: u64);
}

fn start() {
    if STARTED.swap(true, SeqCst) {
        return;
    }
    for i in 0..HELPERS {
        if std::thread::Builder::new().stack_size(STACK).spawn(move || helper(i)).is_ok() {
            ALIVE.fetch_add(1, SeqCst);
        }
    }
}

fn helper(i: usize) {
    unsafe {
        let me = skyline::nn::os::GetCurrentThread();
        skyline::nn::os::ChangeThreadPriority(me, LOWEST_PRIORITY);
        let available = skyline::nn::os::GetThreadAvailableCoreMask();
        if available != 0 {
            // Ideally cores 1, 2, 3 (the game's thread is on core 0), any core the game may use.
            let ideal = (i as i32 + 1).min(63 - available.leading_zeros() as i32);
            let ideal = if available & (1 << ideal) != 0 { ideal } else { available.trailing_zeros() as i32 };
            SetThreadCoreMask(me, ideal, available);
        }
    }
    loop {
        USERS.fetch_add(1, SeqCst);
        let b = CURRENT.load(SeqCst);
        if !b.is_null() {
            let b = unsafe { &*b };
            loop {
                let t = b.next.fetch_add(1, SeqCst);
                if t >= b.n {
                    break;
                }
                unsafe { (*b.task)(t) };
                HELPED.fetch_add(1, SeqCst);
                b.done.fetch_add(1, SeqCst);
            }
        }
        USERS.fetch_sub(1, SeqCst);
        std::thread::sleep(POLL);
    }
}

/// Runs `task(0..n)`, each once, on this thread and the helpers; returns when all are done. If another batch is running, all on
/// this thread.
pub fn run(n: usize, task: &(dyn Fn(usize) + Sync)) {
    let Ok(_one) = ONE_BATCH.try_lock() else {
        (0..n).for_each(task);
        return;
    };
    start();
    // The helpers can't outlive the batch: `CURRENT` is cleared and `USERS` waited out before returning.
    let erased: *const (dyn Fn(usize) + Sync) = unsafe { core::mem::transmute::<&(dyn Fn(usize) + Sync), &'static (dyn Fn(usize) + Sync)>(task) };
    let batch = Batch { task: erased, n, next: AtomicUsize::new(0), done: AtomicUsize::new(0) };
    CURRENT.store(&batch as *const Batch as *mut Batch, SeqCst);
    loop {
        let t = batch.next.fetch_add(1, SeqCst);
        if t >= n {
            break;
        }
        task(t);
        batch.done.fetch_add(1, SeqCst);
    }
    // Sleeping, not spinning: a helper the kernel put on this thread's core gets it while this waits.
    while batch.done.load(SeqCst) < n {
        std::thread::sleep(WAIT);
    }
    CURRENT.store(core::ptr::null_mut(), SeqCst);
    while USERS.load(SeqCst) != 0 {
        std::thread::sleep(WAIT);
    }
}

/// Helpers started, and the tasks they've run so far.
pub fn stats() -> (usize, usize) {
    (ALIVE.load(SeqCst), HELPED.load(SeqCst))
}
