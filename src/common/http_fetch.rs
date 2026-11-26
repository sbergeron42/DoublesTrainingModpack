//! HTTP GET with a deadline that holds on the Switch (TAIGA-1-US-15).
//!
//! minreq's `with_timeout` covers connecting and reading the headers only. It reads the body afterwards with a socket
//! read timeout that it sets ignoring errors, and on the Switch that timeout has no effect: a connection that goes silent
//! without closing (Wi-Fi lost, a route that dies) blocked the boot on a black screen until the server closed it, 9
//! minutes in the MORTALITY test of 2026-11-26. So the request runs on one worker thread and the caller waits for it
//! with its own deadline: `total` seconds in all and at most `STALL_SECS` without a new byte. A worker still stuck then
//! is left behind (it ends when its connection finally closes; its partial download stays allocated until then).
use std::io;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::mpsc::{channel, RecvTimeoutError};
use std::sync::Arc;
use std::time::{Duration, Instant};

use anyhow::{anyhow, bail, Result};

/// The longest a download may go without receiving a byte.
pub const STALL_SECS: u64 = 30;

/// GETs `url`, expecting HTTP 200, and returns the body. Fails within `total` seconds, or `STALL_SECS` after the last
/// byte arrived, whatever the network does.
pub fn fetch(url: &str, headers: &[(&'static str, &'static str)], total: u64) -> Result<Vec<u8>> {
    fetch_with(url, headers, total, STALL_SECS)
}

pub fn fetch_with(url: &str, headers: &[(&'static str, &'static str)], total: u64, stall: u64) -> Result<Vec<u8>> {
    let received = Arc::new(AtomicUsize::new(0));
    let (sender, receiver) = channel();
    let worker_received = received.clone();
    let mut request = minreq::get(url).with_timeout(total);
    for (name, value) in headers {
        request = request.with_header(*name, *value);
    }
    std::thread::Builder::new()
        .name("dtm_update_fetch".to_string())
        .spawn(move || {
            let result = (|| -> Result<Vec<u8>> {
                let response = request.send_lazy().map_err(describe_minreq)?;
                if response.status_code != 200 {
                    bail!("the server answered HTTP {}", response.status_code);
                }
                // Byte by byte (minreq's `Read` waits to fill the whole buffer), so a slow but live download keeps
                // reporting progress.
                let mut body = Vec::new();
                for item in response {
                    let (byte, left) = item.map_err(describe_minreq)?;
                    if body.is_empty() {
                        body.reserve(left.saturating_add(1).min(64 << 20));
                    }
                    body.push(byte);
                    if body.len() % 1024 == 0 {
                        worker_received.store(body.len(), Ordering::Relaxed);
                    }
                }
                worker_received.store(body.len(), Ordering::Relaxed);
                Ok(body)
            })();
            // The caller may have given up already; then nobody listens and the result is dropped here.
            let _ = sender.send(result);
        })
        .map_err(|e| anyhow!("could not start the download: {e}"))?;

    let start = Instant::now();
    let (mut seen, mut seen_at) = (0usize, start);
    loop {
        match receiver.recv_timeout(Duration::from_millis(250)) {
            Ok(result) => return result,
            Err(RecvTimeoutError::Disconnected) => bail!("the download stopped unexpectedly"),
            Err(RecvTimeoutError::Timeout) => {}
        }
        let now = Instant::now();
        let got = received.load(Ordering::Relaxed);
        if got != seen {
            (seen, seen_at) = (got, now);
        }
        if now.duration_since(seen_at) >= Duration::from_secs(stall) {
            bail!("the connection was lost (nothing received for {stall} s, {got} bytes in)");
        }
        if now.duration_since(start) >= Duration::from_secs(total) {
            bail!("the download took longer than {total} s ({got} bytes in)");
        }
    }
}

/// Connection failures in words instead of "unknown error (os error 104)": the Switch's errors carry only the number.
fn lost(e: &io::Error) -> bool {
    use io::ErrorKind::*;
    // Horizon's errno values follow Linux: ECONNRESET 104, ECONNABORTED 103, EPIPE 32, ETIMEDOUT 110,
    // ENETDOWN 100, ENETUNREACH 101, EHOSTUNREACH 113, ENOTCONN 107.
    matches!(e.kind(), ConnectionReset | ConnectionAborted | BrokenPipe | UnexpectedEof | TimedOut | NotConnected)
        || matches!(e.raw_os_error(), Some(104 | 103 | 32 | 110 | 100 | 101 | 113 | 107))
}

fn describe_io(e: io::Error) -> anyhow::Error {
    if lost(&e) {
        anyhow!("the connection was lost ({e})")
    } else {
        anyhow!(e)
    }
}

fn describe_minreq(e: minreq::Error) -> anyhow::Error {
    match e {
        minreq::Error::IoError(io) => describe_io(io),
        other => anyhow!(other),
    }
}
