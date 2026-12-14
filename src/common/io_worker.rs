//! One long-lived thread for the mod menu's slow work (TAIGA-1-US-25): SD card writes and timing lines run here instead of on
//! the game's main thread, and no thread is created per event (Smash aborts at about the 60th thread created in a boot).
use std::sync::mpsc::{channel, Sender};
use std::sync::Mutex;

use training_mod_sync::*;

type Job = Box<dyn FnOnce() + Send + 'static>;

static WORKER: LazyLock<Mutex<Sender<Job>>> = LazyLock::new(|| {
    let (tx, rx) = channel::<Job>();
    std::thread::Builder::new()
        .stack_size(0x10000)
        .spawn(move || {
            while let Ok(job) = rx.recv() {
                job();
            }
        })
        .expect("io worker thread");
    Mutex::new(tx)
});

/// Runs `job` on the worker thread, in order with the jobs before it.
pub fn run(job: impl FnOnce() + Send + 'static) {
    if let Ok(tx) = WORKER.lock() {
        let _ = tx.send(Box::new(job));
    }
}

/// Where the menu's timing lines go.
pub const TIMING_LOG: &str = "sd:/ultimate/TrainingModpack/tui_close_times.log";

/// Appends one line to the timing log, on the worker thread. Test builds only (`partner_test`): a release build writes nothing,
/// so the file can't grow with every menu close. TAIGA-1-US-25's before/after timings were taken with this on.
pub fn log_line(line: String) {
    if !cfg!(feature = "partner_test") && !cfg!(feature = "menu_timing") {
        return;
    }
    run(move || {
        use std::io::Write;
        if let Ok(mut f) = std::fs::OpenOptions::new().create(true).append(true).open(TIMING_LOG) {
            let _ = writeln!(f, "{line}");
        }
    });
}

/// Microseconds since `t`.
pub fn us(t: std::time::Instant) -> u128 {
    t.elapsed().as_micros()
}
