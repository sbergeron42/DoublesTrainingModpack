//! Coexistence with jugeeya's Training Modpack (libtraining_modpack.nro, v7.1.1) on one SD card, Smash 13.0.5
//! (TAIGA-1-US-30): intended routing for offline Team Training and eligible Arena practice.
//!
//! The two plugins share most of their code, so they hook or patch the same 56 functions, and each finds them by
//! byte needles that the other's hook stubs overwrite. Atmosphère lists the plugins folder by name, so this plugin
//! ("libdubs...") always loads first. With his plugin on the SD card:
//!
//! 1. `begin` (start of our main): every shared site must still hold the game's clean bytes (`coexist_sites.rs`).
//! 2. Our hooks install as usual, on clean code, so their originals run the game's own code.
//! 3. `after_our_hooks` (end of our hook installs): note our stub at each site, then put the clean bytes back, so his
//!    needles and scans match when his main runs.
//! 4. A hook on `nn::ro::LookupModuleSymbol` wraps every later plugin's main. After the one that hooks the shared
//!    sites (his), `route` gives each site to both plugins:
//!    - a hook whose stubs are both long (`ldr x17, #8; br x17; .quad`, the usual case) gets a stub to its dispatcher
//!      slot, which jumps to our entry while `COEXIST_OURS` is set and to his otherwise. Nothing in the game's code
//!      changes after boot.
//!    - a hook whose stubs are both a single `b` (an inline hook near Skyline) is switched by rewriting that one
//!      instruction when ownership changes on character select or at Arena practice boundaries.
//!    - the draw hook (`Chain`) stays ours for the Team/Solo toggle and Arena scene checks.
//!      When the other plugin owns the shared hooks, `dtm_handle_draw` forwards to its entry.
//!    - the SSS_TRAINING patch is the same nop in both.
//!    Each plugin's original then runs the game's clean code.
//! 5. The three lua2cpp hooks in the `common` module get the same treatment when it loads (`common_*`).
//!
//! Without his plugin, or on another game version, nothing here does anything.

use core::ffi::{c_char, c_void, CStr};
use std::sync::atomic::{AtomicBool, AtomicU8, AtomicUsize, Ordering};

use skyline::hooks::{getRegionAddress, Region};
use training_mod_sync::*;

use super::coexist_sites::{N_SLOTS, SITES_13_0_5};
use crate::logging::*;

/// This boot's coexistence decisions, for bug reports (only written with jugeeya's plugin installed).
const LOG_PATH: &str = "sd:/ultimate/TrainingModpack/coexist.log";
static LOG_STARTED: AtomicBool = AtomicBool::new(false);

fn clog_line(msg: String) {
    use std::io::Write;
    info!("coexist: {msg}");
    let mut opts = std::fs::OpenOptions::new();
    opts.create(true);
    if !LOG_STARTED.swap(true, Ordering::Relaxed) {
        let _ = std::fs::create_dir_all("sd:/ultimate/TrainingModpack");
        opts.write(true).truncate(true);
    } else {
        opts.append(true);
    }
    if let Ok(mut f) = opts.open(LOG_PATH) {
        let _ = writeln!(f, "{msg}");
    }
}

macro_rules! clog {
    ($($t:tt)*) => { clog_line(format!($($t)*)) };
}

pub const JUGEEYA_PLUGIN: &str =
    "sd:/atmosphere/contents/01006A800016E000/romfs/skyline/plugins/libtraining_modpack.nro";

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum SiteKind {
    /// Both hook it: dispatcher (long stubs) or one-instruction switch (short stubs).
    Hook,
    /// Both inline-hook it. Routed like Hook.
    Inline,
    /// Ours always; may forward to his entry (the draw hook).
    Chain,
    /// Both apply the same patch.
    Patch,
}

pub struct Site {
    pub name: &'static str,
    pub offset: usize,
    pub kind: SiteKind,
    pub clean: [u8; 16],
}

/// Nonzero while our code owns shared hooks. Read by the dispatchers.
static COEXIST_OURS: AtomicU8 = AtomicU8::new(0);
/// Per dispatcher slot: [his entry, our entry].
static mut COEXIST_SLOTS: [[u64; 2]; N_SLOTS] = [[0; 2]; N_SLOTS];

/// His plugin is present and every shared site was clean when ours started.
static ACTIVE: AtomicBool = AtomicBool::new(false);
/// `route` has run.
static ROUTED: AtomicBool = AtomicBool::new(false);
static NEXT_SLOT: AtomicUsize = AtomicUsize::new(0);
/// The real main of the plugin whose lookup was wrapped last.
static PENDING_MAIN: AtomicUsize = AtomicUsize::new(0);
/// His draw hook entry (the Chain site), when chaining works.
static DRAW_HIS: AtomicUsize = AtomicUsize::new(0);

/// One routed site: where it is and how a mode change applies to it.
#[derive(Clone, Copy)]
struct Routed {
    addr: usize,
    /// Some((his word, our word)) for a one-instruction switch.
    swap: Option<(u32, u32)>,
}
static SWAPS: RwLock<Vec<Routed>> = RwLock::new(Vec::new());

/// Our stub bytes at each site, noted before the clean bytes go back (indexed like SITES_13_0_5).
static OURS_BYTES: RwLock<Vec<[u8; 16]>> = RwLock::new(Vec::new());

/// The lua2cpp sites in `common`: (name, address, clean bytes, our bytes).
static COMMON_SITES: RwLock<Vec<(&'static str, usize, [u8; 16], [u8; 16])>> = RwLock::new(Vec::new());

core::arch::global_asm!(
    include_str!("coexist_dispatch.s"),
    flag = sym COEXIST_OURS,
    slots = sym COEXIST_SLOTS,
);

extern "C" {
    fn coexist_dispatch();

    #[link_name = "_ZN2nn2ro18LookupModuleSymbolEPmPKNS0_6ModuleEPKc"]
    fn nn_ro_lookup_module_symbol(out: *mut usize, module: *const c_void, name: *const c_char) -> u32;
}

fn text() -> usize {
    unsafe { getRegionAddress(Region::Text) as usize }
}

unsafe fn read16(addr: usize) -> [u8; 16] {
    core::ptr::read_volatile(addr as *const [u8; 16])
}

/// Write code bytes and make the instruction cache see them.
unsafe fn write_code(addr: usize, bytes: &[u8]) {
    let res = skyline::patching::sky_memcpy(addr as *const c_void, bytes.as_ptr() as *const c_void, bytes.len());
    if res.ok().is_err() {
        clog!("could not write {} bytes at {:#x}", bytes.len(), addr);
        return;
    }
    super::hook_stub::sync_icache(addr, bytes.len());
}

/// A hook stub at `addr`: (its length, its target). Long literal form, the movz/movk form `make_relocatable` writes,
/// or a single `b`.
fn decode(addr: usize, b: &[u8; 16]) -> Option<(usize, u64)> {
    let w = |i: usize| u32::from_le_bytes([b[4 * i], b[4 * i + 1], b[4 * i + 2], b[4 * i + 3]]);
    if w(0) == 0x5800_0051 && w(1) == 0xd61f_0220 {
        return Some((16, u64::from_le_bytes(core::convert::TryInto::try_into(&b[8..16]).unwrap())));
    }
    let imm = |x: u32| ((x >> 5) & 0xffff) as u64;
    if w(0) & 0xffe0_001f == 0xd280_0011
        && w(1) & 0xffe0_001f == 0xf2a0_0011
        && w(2) & 0xffe0_001f == 0xf2c0_0011
        && w(3) == 0xd61f_0220
    {
        return Some((16, imm(w(0)) | imm(w(1)) << 16 | imm(w(2)) << 32));
    }
    if w(0) & 0xfc00_0000 == 0x1400_0000 {
        let off = (((w(0) & 0x03ff_ffff) << 6) as i32 >> 4) as i64;
        return Some((4, (addr as i64 + off) as u64));
    }
    None
}

fn plugin_present() -> bool {
    std::fs::metadata(JUGEEYA_PLUGIN).is_ok()
}

/// Is coexistence routing on (his plugin loaded with ours)?
pub fn is_active() -> bool {
    ACTIVE.load(Ordering::Relaxed)
}

/// Step 1, at the very start of our main, before any of our hooks.
pub fn begin() {
    if !plugin_present() {
        return;
    }
    if !*super::offsets::IS_13_0_5 {
        clog!("jugeeya's Training Modpack is installed, but coexistence is only set up for Smash 13.0.5 (this is {})",
            super::events::SMASH_VERSION.as_str()
        );
        return;
    }
    let base = text();
    let dirty: Vec<&str> = SITES_13_0_5
        .iter()
        .filter(|s| unsafe { read16(base + s.offset) } != s.clean)
        .map(|s| s.name)
        .collect();
    if !dirty.is_empty() {
        clog!("shared sites already changed before this plugin loaded ({dirty:?}); coexistence off");
        return;
    }
    ACTIVE.store(true, Ordering::Relaxed);
    clog!("jugeeya's Training Modpack is installed; {} shared sites", SITES_13_0_5.len());
    skyline::install_hook!(lookup_module_symbol_hook);
}

/// Step 3, after all of our hooks and patches are in.
pub fn after_our_hooks() {
    if !is_active() {
        return;
    }
    let base = text();
    let mut ours = Vec::with_capacity(SITES_13_0_5.len());
    for s in SITES_13_0_5 {
        let addr = base + s.offset;
        let b = unsafe { read16(addr) };
        if s.kind != SiteKind::Patch && decode(addr, &b).is_none() {
            clog!("no hook stub of ours at {} ({:#x}): {:02x?}", s.name, s.offset, b);
        }
        ours.push(b);
    }
    for s in SITES_13_0_5 {
        unsafe { write_code(base + s.offset, &s.clean) };
    }
    assign(&OURS_BYTES, ours);
    clog!("clean bytes restored at the shared sites for jugeeya's plugin");
}

#[skyline::hook(replace = nn_ro_lookup_module_symbol)]
unsafe fn lookup_module_symbol_hook(out: *mut usize, module: *const c_void, name: *const c_char) -> u32 {
    let res = call_original!(out, module, name);
    if res == 0
        && is_active()
        && !ROUTED.load(Ordering::Relaxed)
        && !out.is_null()
        && *out != 0
        && !name.is_null()
        && CStr::from_ptr(name).to_bytes() == b"main"
    {
        PENDING_MAIN.store(*out, Ordering::Relaxed);
        *out = wrapped_main as usize;
    }
    res
}

/// Runs a later plugin's main; after the one that hooks the shared sites, routes them.
extern "C" fn wrapped_main() {
    let main = PENDING_MAIN.swap(0, Ordering::Relaxed);
    clog!("a later plugin's main {:#x}: start", main);
    if main != 0 {
        unsafe { core::mem::transmute::<usize, extern "C" fn()>(main)() };
    }
    clog!("a later plugin's main {:#x}: done, his hooks in: {}", main, his_hooks_in());
    if !ROUTED.load(Ordering::Relaxed) && his_hooks_in() {
        route();
    }
}

fn his_hooks_in() -> bool {
    let base = text();
    SITES_13_0_5
        .iter()
        .any(|s| s.kind == SiteKind::Hook && unsafe { read16(base + s.offset) } != s.clean)
}

/// For the first game tick: if his hooks never appeared, give every site to ours.
pub fn ensure_routed() {
    if is_active() && !ROUTED.load(Ordering::Relaxed) {
        clog!("jugeeya's plugin hooked none of the shared sites; this plugin takes them");
        route();
    }
}

fn next_slot() -> Option<usize> {
    let i = NEXT_SLOT.fetch_add(1, Ordering::Relaxed);
    (i < N_SLOTS).then_some(i)
}

/// A movz/movk/br stub (no data among the instructions) to `target`.
fn long_stub(target: u64) -> [u8; 16] {
    let words = super::hook_stub::instructions_only(target);
    let mut b = [0u8; 16];
    for (i, w) in words.iter().enumerate() {
        b[4 * i..4 * i + 4].copy_from_slice(&w.to_le_bytes());
    }
    b
}

/// Route one hooked site given his bytes and ours. `near` = another site starts within 16 bytes. Returns a log line.
unsafe fn route_site(name: &str, addr: usize, kind: SiteKind, clean: &[u8; 16], his_b: &[u8; 16], ours_b: &[u8; 16], near: bool) -> String {
    if kind == SiteKind::Patch {
        if his_b != ours_b {
            return format!("{name}: patch differs from ours, his kept");
        }
        return format!("{name}: same patch");
    }
    if his_b == clean {
        write_code(addr, ours_b);
        return format!("{name}: his hook missing, ours only");
    }
    let (his, ours) = match (decode(addr, his_b), decode(addr, ours_b)) {
        (Some(h), Some(o)) => (h, o),
        _ => return format!("{name}: unknown stub, his kept ({his_b:02x?} / {ours_b:02x?})"),
    };
    clog!("{name}: his {:#x} ({} bytes), ours {:#x} ({} bytes)", his.1, his.0, ours.1, ours.0);
    if his.0 != ours.0 || (near && his.0 == 16) {
        if kind == SiteKind::Chain {
            write_code(addr, ours_b);
            return format!("{name}: stubs {} / {} bytes, can't chain: ours only (his draw hook off)", his.0, ours.0);
        }
        return format!("{name}: stubs {} / {} bytes, his kept", his.0, ours.0);
    }
    if kind == SiteKind::Chain {
        // Ours stays; both trampolines return to the same place, so ours can call his entry.
        write_code(addr, &ours_b[..ours.0]);
        DRAW_HIS.store(his.1 as usize, Ordering::Relaxed);
        return format!("{name}: chained ({} byte stubs)", ours.0);
    }
    if his.0 == 16 {
        let Some(slot) = next_slot() else {
            return format!("{name}: out of dispatcher slots, his kept");
        };
        COEXIST_SLOTS[slot] = [his.1, ours.1];
        let dispatcher = coexist_dispatch as usize as u64 + 64 * slot as u64;
        write_code(addr, &long_stub(dispatcher));
        return format!("{name}: dispatcher slot {slot}");
    }
    // Both single branches: switch the instruction itself on mode changes.
    let w = |b: &[u8; 16]| u32::from_le_bytes(core::convert::TryInto::try_into(&b[..4]).unwrap());
    let (hw, ow) = (w(his_b), w(ours_b));
    lock_write(&SWAPS).push(Routed { addr, swap: Some((hw, ow)) });
    let cur = if COEXIST_OURS.load(Ordering::Relaxed) != 0 { ow } else { hw };
    write_code(addr, &cur.to_le_bytes());
    format!("{name}: one-instruction switch")
}

/// Step 4: give each shared site to both plugins.
fn route() {
    if ROUTED.swap(true, Ordering::Relaxed) {
        return;
    }
    let base = text();
    let ours = read_clone(&OURS_BYTES);
    // Test aid: TrainingModpack/coexist_test.txt lines `skip NAME` (or `skip *`) leave those sites to his plugin.
    let skips: Vec<String> = std::fs::read_to_string("sd:/ultimate/TrainingModpack/coexist_test.txt")
        .unwrap_or_default()
        .lines()
        .filter_map(|l| l.trim().strip_prefix("skip ").map(|n| n.trim().to_string()))
        .collect();
    if !skips.is_empty() {
        clog!("test file: skipping {skips:?}");
    }
    let mut lines = Vec::new();
    for (i, s) in SITES_13_0_5.iter().enumerate() {
        if skips.iter().any(|n| n == "*" || n == s.name) {
            lines.push(format!("{}: skipped (test file), his kept", s.name));
            continue;
        }
        let addr = base + s.offset;
        let near = SITES_13_0_5
            .iter()
            .any(|o| o.offset != s.offset && o.offset.abs_diff(s.offset) < 16);
        let his = unsafe { read16(addr) };
        lines.push(unsafe { route_site(s.name, addr, s.kind, &s.clean, &his, &ours[i], near) });
    }
    for l in &lines {
        clog!("{l}");
    }
    // His `common` hooks install after ours (nro hooks run in registration order); this one runs after his.
    let _ = skyline::nro::add_hook(common_after_his);
}

/// Our `common` hooks are about to install (nro_main): note the clean bytes of each site.
pub fn common_before_ours(sites: &[(&'static str, usize)]) {
    if !is_active() {
        return;
    }
    let mut v = lock_write(&COMMON_SITES);
    v.clear();
    for &(name, addr) in sites {
        v.push((name, addr, unsafe { read16(addr) }, [0; 16]));
    }
}

/// Our `common` hooks are in: note our stubs and put the clean bytes back for his.
pub fn common_after_ours() {
    if !is_active() {
        return;
    }
    let mut v = lock_write(&COMMON_SITES);
    for site in v.iter_mut() {
        site.3 = unsafe { read16(site.1) };
        unsafe { write_code(site.1, &site.2) };
    }
}

fn common_after_his(nro: &skyline::nro::NroInfo<'_>) {
    if nro.module.isLoaded || nro.name != "common" {
        return;
    }
    let sites = read_clone(&COMMON_SITES);
    for (name, addr, clean, ours) in sites {
        let his = unsafe { read16(addr) };
        let l = unsafe { route_site(name, addr, SiteKind::Hook, &clean, &his, &ours, false) };
        clog!("common {l}");
    }
}

/// Select the shared hook owner for offline mode or Arena practice.
pub fn set_ours(ours: bool) {
    let was = COEXIST_OURS.swap(ours as u8, Ordering::Relaxed);
    if !is_active() || !ROUTED.load(Ordering::Relaxed) {
        return;
    }
    if was != ours as u8 {
        clog!("{}", if ours { "this plugin's hooks" } else { "jugeeya's hooks" });
    }
    for r in lock_read(&SWAPS).iter() {
        if let Some((his, our)) = r.swap {
            unsafe { write_code(r.addr, &(if ours { our } else { his }).to_le_bytes()) };
        }
    }
}

/// While his plugin owns shared hooks, our unshared hooks should step aside.
pub fn steps_aside() -> bool {
    is_active() && COEXIST_OURS.load(Ordering::Relaxed) == 0
}

// The last practice layouts can outlive end_battle and room_return. Jugeeya's
// handle_draw assumes it allocated those panes. Keep its draw callback away
// from them until main_menu, even after the gameplay hooks have switched back.
static PRACTICE_LAYOUTS: AtomicBool = AtomicBool::new(false);

pub(crate) fn arena_layouts(active: bool) {
    PRACTICE_LAYOUTS.store(active, Ordering::Release);
}

pub(crate) fn skip_other_draw() -> bool {
    PRACTICE_LAYOUTS.load(Ordering::Acquire)
}

/// Test aid: a line in coexist.log.
pub fn note(msg: &str) {
    clog!("{msg}");
}

/// Test aid: log the first return from his draw hook.
pub fn draw_returned() {
    static FIRST: AtomicBool = AtomicBool::new(true);
    if FIRST.swap(false, Ordering::Relaxed) {
        clog!("his draw returned");
    }
}

/// His draw hook entry, when ours should hand the frame to it.
pub fn draw_other() -> Option<usize> {
    static FIRST: AtomicBool = AtomicBool::new(true);
    if is_active() && FIRST.swap(false, Ordering::Relaxed) {
        clog!("first draw call: routed {}, ours {}, his draw {:#x}", ROUTED.load(Ordering::Relaxed),
              COEXIST_OURS.load(Ordering::Relaxed), DRAW_HIS.load(Ordering::Relaxed));
    }
    if !is_active() || COEXIST_OURS.load(Ordering::Relaxed) != 0 {
        return None;
    }
    match DRAW_HIS.load(Ordering::Relaxed) {
        0 => None,
        f => Some(f),
    }
}
