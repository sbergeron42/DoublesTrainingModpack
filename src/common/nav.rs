//! Nav service (every build but a tagged release; see `enabled`): the game's own UI state for the PC's menu navigation, instead of reading the
//! screen from a capture card (SSBU Reversing Agent docs/NAV_SERVICE.md).
//!
//! The draw hook (ui/mod.rs) sees every UI layout every frame, by name. From it this module keeps:
//! - which layouts drew recently (the screen: `chara_select_base` is a character select, `stage_select` the stage select);
//! - on request, the named panes of one layout: where each is on screen (its global matrix), its size and visibility, and
//!   for a text pane its text. Fighter tiles (`set_parts_chr_s_NN`), stage tiles (`set_parts_n_stage_NN`) and the hands
//!   (`set_hand_NN`) are panes, so the PC steers a hand onto a tile from exact positions and checks each step.
//!
//! The PC asks over TCP (port NAV_PORT), one line per request, one JSON line per answer:
//!   ping                               {"ok":true,"stamp":...,"binds":n} (binds > 1: the listener was bound again)
//!   layouts [max_age_ms]               the layouts drawn in the last max_age_ms (default 250)
//!   panes <layout> <prefix>[,<prefix>] every pane of that layout whose name starts with a prefix ("*" = all)
//!   text <layout> <pane>               a text pane's string (the caller knows from the layout file it is a txt1 pane)
//! One long-lived thread serves it (Smash aborts at about the 60th thread created in a boot): non-blocking sockets, up to
//! MAX_CLIENTS at once, and a loopback self-check that binds the port again if the listener stops handing over
//! connections (see poll_until_broken). Rare events go to EVENTS_FILE. The draw hook never blocks
//! on it: it takes a pending request only with try_lock, and answers it the next time that layout draws.
use std::collections::HashMap;
use std::io::{Read, Write};
use std::net::{SocketAddr, TcpListener, TcpStream};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{LazyLock, Mutex};
use std::time::{Duration, Instant};

use serde::Serialize;
use skyline::nn::ui2d::{Pane, PaneNode};

pub const NAV_PORT: u16 = 6973;
/// How long a request waits for its layout to draw.
const REPLY_WAIT: Duration = Duration::from_millis(600);
const MAX_PANES: usize = 20000;
const MAX_DEPTH: u32 = 24;

static START: LazyLock<Instant> = LazyLock::new(Instant::now);
static DRAWN: LazyLock<Mutex<HashMap<String, (u64, u64)>>> = LazyLock::new(|| Mutex::new(HashMap::new()));
static DRAWS: AtomicU64 = AtomicU64::new(0);
static STARTED: AtomicBool = AtomicBool::new(false);
/// Listener binds since boot (ping's `binds`): more than 1 means the listener broke and was bound again.
static BINDS: AtomicU64 = AtomicU64::new(0);

#[derive(Serialize, Clone)]
pub struct PaneInfo {
    /// Name, and the path of parent names from the layout's root.
    n: String,
    path: String,
    /// Visible flag (bit 0) and the alpha the pane is drawn with.
    v: bool,
    a: u8,
    /// Screen position of the pane's origin: the translation of its global matrix (layout units, 1920x1080, origin in
    /// the centre, y up).
    x: f32,
    y: f32,
    /// Size times the global matrix's scale.
    w: f32,
    h: f32,
    /// Local translation, as the layout file stores it.
    lx: f32,
    ly: f32,
}

enum Ask {
    Panes(Vec<String>),
    Text(String),
}

struct Request {
    layout: String,
    ask: Ask,
    reply: Option<Result<String, String>>,
}

static REQUEST: Mutex<Option<Request>> = Mutex::new(None);

fn now_ms() -> u64 {
    START.elapsed().as_millis() as u64
}

/// On in every build but a tagged release (tools/release.py sets DTM_RELEASE_TAG), so the published plugin never opens
/// a port; the `nav_service` feature turns it on in a tagged build too. Off, the draw hook returns at its first check.
pub fn enabled() -> bool {
    (cfg!(feature = "nav_service") || crate::common::release::RELEASE_TAG.is_none()) && !std::path::Path::new(NAV_OFF_FILE).exists()
}

/// Present on the SD card: no nav server, whatever the build. For the recomp lanes: there the server's first bind (before the
/// game has started sockets) is an SDK abort, not an error to retry on, so every Build 4 lane run stopped at boot (box lane
/// us44h, 2026-11-28: "nn::socket call before Initialize"; TAIGA-1-US-44). A console doesn't have it.
const NAV_OFF_FILE: &str = "sd:/ultimate/TrainingModpack/nav_off";

/// Starts the server thread, once.
pub fn install() {
    if STARTED.swap(true, Ordering::SeqCst) {
        return;
    }
    LazyLock::force(&START);
    let spawned = std::thread::Builder::new()
        .name("dtm_nav".to_string())
        .stack_size(0x10000)
        .spawn(serve);
    if let Err(e) = spawned {
        crate::logging::info!("nav: no server thread: {e}");
    }
}

extern "C" {
    // The SDK's C socket API. Both are safe before nn::socket::Initialize: GetLastErrno then gives 22 and SetLastErrno
    // does nothing; after it, both use the C library's errno ([sdk 0x36fa60 / 0x36fac0], as the recomp's
    // runtime/nnnet_c4a.inc records and checks).
    fn nnsocketGetLastErrno() -> i32;
    fn nnsocketSetLastErrno(errno: i32);
    // Closing: Skyline's std drops a socket with libc::close, which doesn't close an nn::socket descriptor (libc-nnsdk
    // binds no nnsocketClose). Every connection the service accepted stayed open: after enough of them (arena_nav made
    // one per poll) the game's sockets ran out and 6973 reset every request; a dropped listener kept the port
    // (bind: os error 98, 2026-12-06).
    fn nnsocketClose(fd: i32) -> i32;
    fn nnsocketShutdown(fd: i32, how: i32) -> i32;
}

/// A std socket closed with the SDK's own close when dropped (see nnsocketClose above). std's TcpStream and TcpListener
/// are just the descriptor (an i32) on this target and expose no AsRawFd, so it is read from their bytes; if their size
/// ever differs, std's drop runs as before.
struct Sock<T>(core::mem::ManuallyDrop<T>);

const SHUT_RDWR: i32 = 2;

fn sdk_close_works<T>() -> bool {
    core::mem::size_of::<T>() == 4
}

impl<T> Sock<T> {
    fn new(inner: T) -> Self {
        Sock(core::mem::ManuallyDrop::new(inner))
    }
    fn fd(&self) -> Option<i32> {
        sdk_close_works::<T>().then(|| unsafe { core::ptr::read(&*self.0 as *const T as *const i32) })
    }
}

impl<T> core::ops::Deref for Sock<T> {
    type Target = T;
    fn deref(&self) -> &T {
        &self.0
    }
}

impl<T> Drop for Sock<T> {
    fn drop(&mut self) {
        match self.fd() {
            Some(fd) => unsafe {
                nnsocketShutdown(fd, SHUT_RDWR);
                nnsocketClose(fd);
                // The std object is not dropped: its libc::close would act on a number that may be reused by now.
            },
            None => unsafe { core::mem::ManuallyDrop::drop(&mut self.0) },
        }
    }
}

/// EAGAIN is "unknown error (os error 11)" in this std: its decode_error_kind maps every errno to Other.
fn would_block(e: &std::io::Error) -> bool {
    e.kind() == std::io::ErrorKind::WouldBlock || e.raw_os_error() == Some(11)
}

fn interrupted(e: &std::io::Error) -> bool {
    e.kind() == std::io::ErrorKind::Interrupted || e.raw_os_error() == Some(4)
}

/// Whether the game has initialized sockets: errno set to 0 reads back as 0 only once nn::socket is up. A socket call
/// before that is an SDK abort, which stopped every recomp lane a few seconds into boot (TAIGA-1-US-51); the console
/// returned an error instead, so the old bind-and-retry loop only worked there.
fn sockets_up() -> bool {
    unsafe {
        nnsocketSetLastErrno(0);
        nnsocketGetLastErrno() == 0
    }
}

fn serve() {
    // No socket call of ours until the game has made sockets work (TAIGA-1-US-51). Never, in a run that doesn't: the
    // service then just stays off.
    let mut waited = 0u32;
    while !sockets_up() {
        if waited == 0 {
            crate::logging::info!("nav: waiting for the game to initialize sockets");
        }
        waited += 1;
        std::thread::sleep(Duration::from_millis(500));
    }
    crate::logging::info!("nav: sockets up after {} ms", waited * 500);
    // Clients outlive a rebind: only the listener is replaced.
    let mut conns: Vec<Conn> = Vec::new();
    loop {
        let listener = Sock::new(bind());
        let n = BINDS.fetch_add(1, Ordering::Relaxed) + 1;
        event(&format!("listening on {NAV_PORT} (bind {n})"));
        let why = if listener.set_nonblocking(true).is_ok() {
            NONBLOCKING.store(true, Ordering::Relaxed);
            poll_until_broken(&listener, &mut conns)
        } else {
            NONBLOCKING.store(false, Ordering::Relaxed);
            accept_until_broken(&listener)
        };
        // Closed with the SDK's close (Sock), so the port is free to bind again.
        event(&format!("binding {NAV_PORT} again: {why}"));
        drop(listener);
        std::thread::sleep(Duration::from_millis(500));
        while !sockets_up() {
            std::thread::sleep(Duration::from_millis(500));
        }
    }
}

fn bind() -> TcpListener {
    loop {
        match TcpListener::bind(("0.0.0.0", NAV_PORT)) {
            Ok(l) => return l,
            Err(e) => {
                event(&format!("bind {NAV_PORT}: {e}; retrying"));
                std::thread::sleep(Duration::from_secs(2));
            }
        }
    }
}

/// Rare service events (binds, rebinds and why), appended to an SD file with the boot time in ms, so a dead service can
/// be explained after the fact. Not per connection: println! (the logger) on every accept was one more call that could
/// block the only serving thread.
const EVENTS_FILE: &str = "sd:/ultimate/TrainingModpack/nav_events.log";

fn event(what: &str) {
    let truncate = std::fs::metadata(EVENTS_FILE).map(|m| m.len() > 64 * 1024).unwrap_or(false);
    let file = std::fs::OpenOptions::new().create(true).append(!truncate).write(true).truncate(truncate).open(EVENTS_FILE);
    if let Ok(mut f) = file {
        let _ = writeln!(f, "{} {}", now_ms(), what);
    }
}

/// Failures in a row after which the listener counts as broken and is bound again: accept errors, or (blocking
/// fallback only) clients whose connection failed before any answer.
const BROKEN_AFTER: u32 = 3;
/// At most this many clients at once; a new one past it closes the one idle longest.
const MAX_CLIENTS: usize = 8;
/// A client that sends nothing for this long, with nothing left to send it, is closed: a connection that died without
/// a FIN (an applet switch can do that) must not hold a socket forever.
const CLIENT_IDLE: Duration = Duration::from_secs(300);
/// Self-check: every SELF_CHECK_EVERY the service connects to itself on 127.0.0.1; the listener must hand that
/// connection to accept() within SELF_CHECK_WAIT. SELF_CHECK_FAILS misses in a row = broken listener.
const SELF_CHECK_EVERY: Duration = Duration::from_secs(3);
const SELF_CHECK_WAIT: Duration = Duration::from_millis(1500);
const SELF_CHECK_FAILS: u32 = 2;

static NONBLOCKING: AtomicBool = AtomicBool::new(false);
static ACCEPTS: AtomicU64 = AtomicU64::new(0);
static CLIENTS: AtomicU64 = AtomicU64::new(0);
static IDLE_CLOSED: AtomicU64 = AtomicU64::new(0);
/// The descriptor of the last accepted connection: numbers that keep climbing would mean sockets leak again.
static LAST_FD: AtomicU64 = AtomicU64::new(0);
static SELF_OK: AtomicU64 = AtomicU64::new(0);
static SELF_MISSED: AtomicU64 = AtomicU64::new(0);
/// 0 = not tried yet, 1 = on, 2 = off (loopback connect unsupported here).
static SELF_STATE: std::sync::atomic::AtomicU8 = std::sync::atomic::AtomicU8::new(0);

struct Conn {
    stream: Sock<TcpStream>,
    pending: Vec<u8>,
    out: Vec<u8>,
    sent: usize,
    last: Instant,
}

/// The self-check's own connection, held (not dropped, which would close it) until accept() hands over the other end.
struct Probe {
    #[allow(dead_code)]
    stream: Sock<TcpStream>,
    local: Option<SocketAddr>,
    since: Instant,
}

/// One thread, nothing blocking: the listener and every client are non-blocking and polled every few ms. Before
/// (2026-12-06, Switch 1, 1 run in 4 of arena_lab's host route) the thread served one client at a time with blocking
/// accept() and read(): a connection that went silent at the keyboard hand-off kept it in read() for good, new
/// connections queued unaccepted, and 6973 reset every request until relaunch with no accept error to react to.
fn poll_until_broken(listener: &TcpListener, conns: &mut Vec<Conn>) -> String {
    let mut accept_errors = 0u32;
    let mut probe: Option<Probe> = None;
    let mut misses = 0u32;
    let mut last_check = Instant::now();
    loop {
        let mut busy = false;
        loop {
            match listener.accept() {
                Ok((stream, peer)) => {
                    let stream = Sock::new(stream);
                    accept_errors = 0;
                    ACCEPTS.fetch_add(1, Ordering::Relaxed);
                    if let Some(fd) = stream.fd() {
                        LAST_FD.store(fd as u64, Ordering::Relaxed);
                    }
                    if let Some(p) = &probe {
                        let mine = match p.local {
                            Some(local) => local == peer,
                            None => peer.ip().is_loopback(),
                        };
                        if mine {
                            probe = None;
                            misses = 0;
                            SELF_OK.fetch_add(1, Ordering::Relaxed);
                            continue;
                        }
                    }
                    if stream.set_nonblocking(true).is_err() {
                        continue;
                    }
                    let _ = stream.set_nodelay(true);
                    if conns.len() >= MAX_CLIENTS {
                        if let Some(i) = (0..conns.len()).min_by_key(|&i| conns[i].last) {
                            conns.remove(i);
                        }
                    }
                    conns.push(Conn { stream, pending: Vec::with_capacity(1024), out: Vec::new(), sent: 0, last: Instant::now() });
                    busy = true;
                }
                Err(e) if would_block(&e) => break,
                Err(e) => {
                    accept_errors += 1;
                    if accept_errors >= BROKEN_AFTER {
                        return format!("{accept_errors} accept errors in a row ({e})");
                    }
                    break;
                }
            }
        }
        conns.retain_mut(|c| service(c, &mut busy));
        CLIENTS.store(conns.len() as u64, Ordering::Relaxed);

        // Self-check.
        if let Some(p) = &probe {
            if p.since.elapsed() >= SELF_CHECK_WAIT {
                probe = None;
                misses += 1;
                SELF_MISSED.fetch_add(1, Ordering::Relaxed);
                if misses >= SELF_CHECK_FAILS {
                    return format!("self-check: {misses} loopback connections in a row never reached accept()");
                }
            }
        } else if sdk_close_works::<TcpStream>()
            && SELF_STATE.load(Ordering::Relaxed) != 2
            && last_check.elapsed() >= SELF_CHECK_EVERY
        {
            last_check = Instant::now();
            let addr = SocketAddr::from(([127, 0, 0, 1], NAV_PORT));
            match TcpStream::connect_timeout(&addr, Duration::from_millis(500)) {
                Ok(stream) => {
                    SELF_STATE.store(1, Ordering::Relaxed);
                    let local = stream.local_addr().ok();
                    probe = Some(Probe { stream: Sock::new(stream), local, since: Instant::now() });
                }
                Err(e) => {
                    use std::io::ErrorKind::*;
                    // Refused or unanswered on loopback: nothing is listening any more (raw: ETIMEDOUT 110,
                    // ECONNREFUSED 111, ECONNRESET 104, ECONNABORTED 103, EAGAIN 11).
                    let gone = matches!(e.kind(), TimedOut | WouldBlock | ConnectionRefused | ConnectionReset | ConnectionAborted)
                        || matches!(e.raw_os_error(), Some(110 | 111 | 104 | 103 | 11));
                    match gone {
                        true if SELF_STATE.load(Ordering::Relaxed) == 1 =>
                        {
                            misses += 1;
                            SELF_MISSED.fetch_add(1, Ordering::Relaxed);
                            if misses >= SELF_CHECK_FAILS {
                                return format!("self-check: loopback connect failed {misses} times in a row ({e})");
                            }
                        }
                        _ => {
                            // Never worked: this std or network stack can't do it. Run without the check.
                            if SELF_STATE.load(Ordering::Relaxed) == 0 {
                                SELF_STATE.store(2, Ordering::Relaxed);
                                event(&format!("self-check off: loopback connect failed: {e} ({:?})", e.kind()));
                            }
                        }
                    }
                }
            }
        }
        if !busy {
            std::thread::sleep(Duration::from_millis(3));
        }
    }
}

/// Reads what has arrived, answers complete lines, sends what it can. False = close this client.
fn service(c: &mut Conn, busy: &mut bool) -> bool {
    let mut stream: &TcpStream = &c.stream;
    let mut chunk = [0u8; 2048];
    loop {
        match stream.read(&mut chunk) {
            Ok(0) => return false,
            Ok(n) if n <= chunk.len() => {
                c.pending.extend_from_slice(&chunk[..n]);
                c.last = Instant::now();
                *busy = true;
                if c.pending.len() > 64 * 1024 {
                    break;
                }
            }
            Ok(_) => return false,
            Err(e) if would_block(&e) => break,
            Err(e) if interrupted(&e) => continue,
            Err(_) => return false,
        }
    }
    // Answer a line only once the previous answer is sent, so a client that pipelines gets its answers in order and a
    // slow reader can't grow the buffer without bound.
    while c.sent >= c.out.len() {
        let Some(end) = c.pending.iter().position(|&b| b == b'\n') else {
            if c.pending.len() > 4096 {
                c.pending.clear(); // no line that long is valid
            }
            break;
        };
        let line: Vec<u8> = c.pending.drain(..=end).collect();
        let text = String::from_utf8_lossy(&line);
        c.out.clear();
        c.sent = 0;
        c.out.extend_from_slice(handle(text.trim()).as_bytes());
        c.out.push(b'\n');
        *busy = true;
        flush(c);
        if c.sent < c.out.len() {
            break;
        }
    }
    if c.sent < c.out.len() {
        if !flush(c) {
            return false;
        }
        *busy = true;
    } else if c.last.elapsed() >= CLIENT_IDLE {
        IDLE_CLOSED.fetch_add(1, Ordering::Relaxed);
        return false;
    }
    true
}

/// Sends as much of the answer as the socket takes now. False = the connection failed.
fn flush(c: &mut Conn) -> bool {
    let mut stream: &TcpStream = &c.stream;
    while c.sent < c.out.len() {
        match stream.write(&c.out[c.sent..]) {
            Ok(0) => return false,
            Ok(n) => {
                c.sent += n;
                c.last = Instant::now();
            }
            Err(e) if would_block(&e) => return true,
            Err(e) if interrupted(&e) => continue,
            Err(_) => return false,
        }
    }
    if c.sent >= c.out.len() {
        c.out.clear();
        c.sent = 0;
    }
    true
}

/// Blocking fallback, if this std can't make the listener non-blocking: one client at a time, as before.
fn accept_until_broken(listener: &TcpListener) -> String {
    let mut failures = 0u32;
    loop {
        match listener.accept() {
            Ok((stream, _peer)) => {
                let stream = Sock::new(stream);
                ACCEPTS.fetch_add(1, Ordering::Relaxed);
                let mut answered = 0u64;
                match client(&stream, &mut answered) {
                    Ok(()) => failures = 0,
                    Err(_) if answered > 0 => failures = 0,
                    Err(_) => failures += 1,
                }
            }
            Err(_) => {
                failures += 1;
                std::thread::sleep(Duration::from_millis(200));
            }
        }
        if failures >= BROKEN_AFTER {
            return format!("{failures} failures in a row (blocking fallback)");
        }
    }
}

/// Plain read() and write() on the stream. Not BufReader or try_clone: on the Switch, BufReader's read_buf path panics
/// in Skyline's std ("assertion failed: filled <= self.buf.init", core/src/io/borrowed_buf.rs, 2026-11-28), and the
/// sockets have no dup.
fn client(stream: &TcpStream, answered: &mut u64) -> std::io::Result<()> {
    let _ = stream.set_nodelay(true);
    let mut reader = stream;
    let mut out = stream;
    let mut pending: Vec<u8> = Vec::with_capacity(1024);
    let mut chunk = [0u8; 512];
    loop {
        while let Some(end) = pending.iter().position(|&b| b == b'\n') {
            let line: Vec<u8> = pending.drain(..=end).collect();
            let text = String::from_utf8_lossy(&line);
            let answer = handle(text.trim());
            out.write_all(answer.as_bytes())?;
            out.write_all(b"\n")?;
            *answered += 1;
        }
        if pending.len() > 4096 {
            pending.clear(); // no line that long is valid
        }
        let n = reader.read(&mut chunk)?;
        if n == 0 || n > chunk.len() {
            return Ok(());
        }
        pending.extend_from_slice(&chunk[..n]);
    }
}

fn err(msg: &str) -> String {
    serde_json::json!({"ok": false, "error": msg}).to_string()
}

fn handle(line: &str) -> String {
    let mut words = line.split_whitespace();
    match words.next() {
        Some("ping") => serde_json::json!({
            "ok": true, "stamp": crate::common::build_stamp::DTM_BUILD_STAMP, "ms": now_ms(),
            "draws": DRAWS.load(Ordering::Relaxed), "binds": BINDS.load(Ordering::Relaxed),
            "nonblocking": NONBLOCKING.load(Ordering::Relaxed), "accepts": ACCEPTS.load(Ordering::Relaxed),
            "clients": CLIENTS.load(Ordering::Relaxed), "idle_closed": IDLE_CLOSED.load(Ordering::Relaxed),
            "self_check": (["untried", "on", "off"][SELF_STATE.load(Ordering::Relaxed).min(2) as usize]),
            "self_ok": SELF_OK.load(Ordering::Relaxed), "self_missed": SELF_MISSED.load(Ordering::Relaxed),
            "last_fd": LAST_FD.load(Ordering::Relaxed), "sdk_close": sdk_close_works::<TcpStream>()
        })
        .to_string(),
        // TAIGA-1-US-47: what Training left set, and the game's battle setting (read only).
        Some("dtm") => crate::training::doubles::us47_state().to_string(),
        Some("layouts") => {
            let max_age = words.next().and_then(|w| w.parse().ok()).unwrap_or(250u64);
            let now = now_ms();
            let drawn = DRAWN.lock().unwrap();
            let mut list: Vec<_> = drawn
                .iter()
                .filter(|(_, (t, _))| now.saturating_sub(*t) <= max_age)
                .map(|(n, (t, c))| serde_json::json!({"name": n, "age_ms": now - t, "draws": c}))
                .collect();
            list.sort_by(|a, b| a["name"].as_str().cmp(&b["name"].as_str()));
            serde_json::json!({"ok": true, "ms": now, "layouts": list}).to_string()
        }
        Some("panes") => match (words.next(), words.next()) {
            (Some(layout), Some(prefixes)) => {
                let p = prefixes.split(',').map(|s| s.to_string()).collect();
                ask(layout, Ask::Panes(p))
            }
            _ => err("usage: panes <layout> <prefix>[,<prefix>]"),
        },
        Some("text") => match (words.next(), words.next()) {
            (Some(layout), Some(pane)) => ask(layout, Ask::Text(pane.to_string())),
            _ => err("usage: text <layout> <pane>"),
        },
        _ => err("unknown request"),
    }
}

/// Posts the request and polls for the draw hook's answer every 2 ms. No Condvar: Skyline's std asserts in
/// Condvar::wait_timeout when the wait does time out ("r == libc::ETIMEDOUT || r == 0", pthread_switch.rs:148,
/// 2026-11-28, a request for a layout that had just closed).
fn ask(layout: &str, what: Ask) -> String {
    *REQUEST.lock().unwrap() = Some(Request { layout: layout.to_string(), ask: what, reply: None });
    let deadline = Instant::now() + REPLY_WAIT;
    loop {
        std::thread::sleep(Duration::from_millis(2));
        let mut slot = REQUEST.lock().unwrap();
        if let Some(reply) = slot.as_mut().and_then(|r| r.reply.take()) {
            *slot = None;
            return match reply {
                Ok(s) => s,
                Err(e) => err(&e),
            };
        }
        if Instant::now() >= deadline {
            *slot = None;
            return err("layout not drawn");
        }
    }
}

/// From the draw hook, for every layout every frame.
pub unsafe fn on_draw(layout_name: &str, root: *const Pane) {
    if !STARTED.load(Ordering::Relaxed) || root.is_null() {
        return;
    }
    DRAWS.fetch_add(1, Ordering::Relaxed);
    let t = now_ms();
    if let Ok(mut drawn) = DRAWN.try_lock() {
        match drawn.get_mut(layout_name) {
            Some(e) => {
                e.0 = t;
                e.1 += 1;
            }
            None => {
                drawn.insert(layout_name.to_string(), (t, 1));
            }
        }
    }
    let Ok(mut slot) = REQUEST.try_lock() else { return };
    let Some(req) = slot.as_mut() else { return };
    if req.reply.is_some() || req.layout != layout_name {
        return;
    }
    req.reply = Some(match &req.ask {
        Ask::Panes(prefixes) => {
            let found: Vec<PaneInfo> =
                matching(layout_name, root, prefixes).iter().map(|h| info(h.pane as *const Pane, &h.path)).collect();
            Ok(serde_json::json!({"ok": true, "layout": layout_name, "ms": t, "panes": found}).to_string())
        }
        Ask::Text(name) => match find_cached(layout_name, root, name) {
            Some(p) => {
                let tb = &*(p as *const skyline::nn::ui2d::TextBox);
                let len = (tb.text_len as usize).min(256);
                let buf = tb.text_buf as *const u16;
                if buf.is_null() {
                    Err("no text buffer".to_string())
                } else {
                    let s = String::from_utf16_lossy(core::slice::from_raw_parts(buf, len));
                    Ok(serde_json::json!({"ok": true, "pane": name, "text": s}).to_string())
                }
            }
            None => Err(format!("no pane {name}")),
        },
    });
    drop(slot);
}

unsafe fn name_of(p: *const Pane) -> &'static str {
    let bytes = &(*p).name;
    let len = bytes.iter().position(|&c| c == 0).unwrap_or(bytes.len());
    core::str::from_utf8(core::slice::from_raw_parts(bytes.as_ptr() as *const u8, len)).unwrap_or("")
}

unsafe fn children(p: *const Pane) -> impl Iterator<Item = *const Pane> {
    let sentinel = &(*p).children_list as *const PaneNode as *mut PaneNode;
    let mut current = (*p).children_list.next;
    let mut count = 0u32;
    core::iter::from_fn(move || {
        if current.is_null() || current == sentinel || count >= 512 {
            return None;
        }
        let child = (current as *const u8).sub(0x08) as *const Pane;
        current = (*current).next;
        count += 1;
        Some(child)
    })
}

unsafe fn info(p: *const Pane, path: &str) -> PaneInfo {
    let pane = &*p;
    // nn::ui2d's global matrix is a 3x4 row-major matrix: translation in the last column.
    let m: [f32; 12] = core::mem::transmute(pane.global_matrix);
    let gx = (m[0] * m[0] + m[4] * m[4]).sqrt();
    let gy = (m[1] * m[1] + m[5] * m[5]).sqrt();
    PaneInfo {
        n: name_of(p).to_string(),
        path: path.to_string(),
        v: pane.flags & 1 != 0,
        a: pane.global_alpha,
        x: m[3],
        y: m[7],
        w: pane.size_x * gx,
        h: pane.size_y * gy,
        lx: pane.pos_x,
        ly: pane.pos_y,
    }
}

/// A pane a request matched: its address, name and path, kept between requests.
struct Hit {
    pane: usize,
    /// Owned: a copy of the name, so a pane freed since can't match itself.
    name: String,
    path: String,
}

/// Matches kept per (layout, request), with the layout root they were found under. The character select's
/// chara_select_base has about 12,100 panes: walking them for every poll took about 95 ms of the draw thread (a
/// 6-frame stall per request, 2026-11-28). A repeat request re-reads only the kept panes, after checking the root is
/// the same and each kept pane still has its name; otherwise it walks again. Draw thread only.
static CACHE: LazyLock<Mutex<HashMap<String, (usize, Vec<Hit>)>>> = LazyLock::new(|| Mutex::new(HashMap::new()));
const CACHE_MAX_HITS: usize = 512;

unsafe fn still_valid(root: *const Pane, entry: &(usize, Vec<Hit>)) -> bool {
    entry.0 == root as usize && !entry.1.is_empty() && entry.1.iter().all(|h| name_of(h.pane as *const Pane) == h.name.as_str())
}

unsafe fn matching(layout: &str, root: *const Pane, prefixes: &[String]) -> Vec<Hit> {
    let key = format!("{layout}|P|{}", prefixes.join(","));
    let mut cache = CACHE.lock().unwrap();
    if let Some(entry) = cache.get(&key) {
        if still_valid(root, entry) {
            return entry.1.iter().map(|h| Hit { pane: h.pane, name: h.name.clone(), path: h.path.clone() }).collect();
        }
    }
    let mut found = Vec::new();
    let mut stack = Vec::new();
    walk(root, &mut stack, 0, prefixes, &mut found);
    if !found.is_empty() && found.len() <= CACHE_MAX_HITS && !prefixes.iter().any(|x| x == "*") {
        if cache.len() > 256 {
            cache.clear();
        }
        let kept = found.iter().map(|h| Hit { pane: h.pane, name: h.name.clone(), path: h.path.clone() }).collect();
        cache.insert(key, (root as usize, kept));
    }
    found
}

unsafe fn find_cached(layout: &str, root: *const Pane, spec: &str) -> Option<*const Pane> {
    let key = format!("{layout}|T|{spec}");
    let mut cache = CACHE.lock().unwrap();
    if let Some(entry) = cache.get(&key) {
        if still_valid(root, entry) {
            return Some(entry.1[0].pane as *const Pane);
        }
    }
    let p = find(root, spec, 0)?;
    cache.insert(key, (root as usize, vec![Hit { pane: p as usize, name: name_of(p).to_string(), path: String::new() }]));
    Some(p)
}

/// Every pane under `p` whose name starts with a prefix. The path string is built only for a match.
unsafe fn walk(p: *const Pane, stack: &mut Vec<&'static str>, depth: u32, prefixes: &[String], out: &mut Vec<Hit>) {
    if p.is_null() || depth > MAX_DEPTH || out.len() >= MAX_PANES {
        return;
    }
    let name = name_of(p);
    if prefixes.iter().any(|x| x == "*" || name.starts_with(x.as_str())) {
        out.push(Hit { pane: p as usize, name: name.to_string(), path: stack.join("/") });
    }
    stack.push(name);
    for c in children(p) {
        walk(c, stack, depth + 1, prefixes, out);
    }
    stack.pop();
}

/// The first pane matching `spec`: a name, or a path suffix "a/b/name" (each part an ancestor, in order, not
/// necessarily adjacent), for a name used in several places (the stage select's three preview copies).
unsafe fn find(p: *const Pane, spec: &str, depth: u32) -> Option<*const Pane> {
    let parts: Vec<&str> = spec.split('/').filter(|s| !s.is_empty()).collect();
    if parts.is_empty() {
        return None;
    }
    find_parts(p, &parts, 0, depth)
}

/// `matched` = how many of the leading parts the ancestors above `p` have matched.
unsafe fn find_parts(p: *const Pane, parts: &[&str], matched: usize, depth: u32) -> Option<*const Pane> {
    if p.is_null() || depth > MAX_DEPTH {
        return None;
    }
    let name = name_of(p);
    let last = parts.len() - 1;
    if matched == last && name == parts[last] {
        return Some(p);
    }
    let next = if matched < last && name == parts[matched] { matched + 1 } else { matched };
    for c in children(p) {
        if let Some(f) = find_parts(c, parts, next, depth + 1) {
            return Some(f);
        }
    }
    None
}
