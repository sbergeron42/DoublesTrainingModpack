//! Research probe for TAIGA-1-US-186 (#84): can the online Arena select show a second (CPU) panel and token?
//!
//! Logs the select's setup parameters (op 156), its panels once they're ready (op 157), the CPU toggle (op 158), and
//! every change of the pick copies the game keeps (op 159). In a modded Team Battle Arena (the #82 gate) it asks the
//! select for two panels (mode_params +0x0C) and turns the second one into a CPU, the way Training's select does.
use core::sync::atomic::{AtomicBool, AtomicU32, AtomicUsize, AtomicU64, Ordering};
use crate::arena_probe::record;

const OFFSET_STATE_TOGGLE: usize = 0x1A1DBF0;
const HASH: u64 = 0xff_ffff_ffff;

static EXPAND: AtomicBool = AtomicBool::new(false);
static SCENE: AtomicUsize = AtomicUsize::new(0);
static STEP: AtomicU32 = AtomicU32::new(0);
static WAITED: AtomicU32 = AtomicU32::new(0);
static WIDE: [AtomicU64; 8] = [AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0),
    AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0)];
static WIDE0: [AtomicU64; 8] = [AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0),
    AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0)];
/// The CPU panel (0 none) and whether the mod's own toggle is running.
static CPU_PANEL: AtomicUsize = AtomicUsize::new(0);
static OWN_TOGGLE: AtomicBool = AtomicBool::new(false);
static LAST: [AtomicU64; 8] = [AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0),
    AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0), AtomicU64::new(0)];

fn text() -> usize { unsafe { skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize } }
unsafe fn r64(a: usize) -> u64 { core::ptr::read_volatile(a as *const u64) }
unsafe fn r32(a: usize) -> u32 { core::ptr::read_volatile(a as *const u32) }

/// css_setup for a select that isn't Training's, before the game runs it.
pub unsafe fn setup(mode_params: *mut u8) {
    CPU_PANEL.store(0, Ordering::Relaxed);
    SCENE.store(0, Ordering::Relaxed);
    STEP.store(0, Ordering::Relaxed);
    WAITED.store(0, Ordering::Relaxed);
    let p = mode_params as usize;
    let gate = crate::arena_probe::arena_select_own_cpu();
    record(156, gate.map_or(0xff, |c| c as u32), [r64(p), r64(p + 8), r64(p + 0x10), r64(p + 0x18), r64(p + 0x20),
        r64(p + 0x28), r64(p + 0x30), r64(p + 0x38)]);
    let expand = gate.is_some() && r32(p + 0xC) < 2;
    EXPAND.store(expand, Ordering::Relaxed);
    if expand { core::ptr::write_volatile((p + 0xC) as *mut u32, 2); }
}

unsafe fn panels(scene: usize) -> (usize, usize) {
    let start = r64(scene + 0x250) as usize;
    let end = r64(scene + 0x258) as usize;
    if start == 0 || end <= start { (0, 0) } else { (start, (end - start) / 0x10) }
}

/// Each update of a non-Training select (MainThread), after the game's update.
pub unsafe fn update(scene: usize) {
    if SCENE.swap(scene, Ordering::Relaxed) != scene { STEP.store(0, Ordering::Relaxed); WAITED.store(0, Ordering::Relaxed); }
    let (vec, n) = panels(scene);
    let step = STEP.load(Ordering::Relaxed);
    if step == 0 && n > 0 {
        let p0 = r64(vec + 8) as usize;
        let ready = p0 != 0 && { let ui = r64(p0 + 0x5E8) as usize; ui != 0 && r64(ui + 0x178) != 0 };
        if ready || WAITED.fetch_add(1, Ordering::Relaxed) > 300 {
            let mut v = [r32(scene + 0x16C) as u64 | (r32(scene + 0x160) as u64) << 32,
                r32(scene + 0x17C) as u64 | (r32(scene + 0x180) as u64) << 32, n as u64, 0, 0, 0, 0, 0];
            for i in 0..n.min(5) {
                let p = r64(vec + i * 0x10 + 8) as usize;
                v[3 + i] = if p == 0 { 0 } else { (r32(p + 0x1F8) as u64) << 48 | (r64(p + 0x200) & HASH) };
            }
            record(157, ready as u32, v);
            STEP.store(1, Ordering::Relaxed);
        }
    }
    if STEP.load(Ordering::Relaxed) == 1 && EXPAND.load(Ordering::Relaxed) && n >= 2 {
        let p1 = r64(vec + 0x18) as usize;
        let ui = if p1 == 0 { 0 } else { r64(p1 + 0x5E8) as usize };
        if ui != 0 && r64(ui + 0x178) != 0 {
            let before = r32(p1 + 0x1F8);
            type StateToggleFn = unsafe extern "C" fn(*mut u8, *mut u8, u32);
            let f: StateToggleFn = core::mem::transmute(text() + OFFSET_STATE_TOGGLE);
            OWN_TOGGLE.store(true, Ordering::Relaxed);
            f(scene as *mut u8, (vec + 0x10) as *mut u8, 1);
            OWN_TOGGLE.store(false, Ordering::Relaxed);
            CPU_PANEL.store(p1, Ordering::Relaxed);
            record(158, before, [r32(p1 + 0x1F8) as u64, r64(p1 + 0x200), p1 as u64, 0, 0, 0, 0, 0]);
            // Show it: the new count in scene+0x160, Smash's layout mode for the call (online's 0x13 skips the
            // positioning, as Training's 0xB does), the layout with the old count, then 0x13 back. The CPU panel is
            // locked against a controller taking it (panel+0x1C0 = 0), so no second member can join through it.
            let orig = super::doubles::panel_layout_original();
            if orig != 0 {
                type LayoutFn = unsafe extern "C" fn(*mut u8, u32, u32);
                let layout: LayoutFn = core::mem::transmute(orig);
                core::ptr::write_volatile((scene + 0x160) as *mut u32, 2);
                core::ptr::write_volatile((scene + 0x16C) as *mut u32, 0x6);
                layout(scene as *mut u8, 1, 1);
                core::ptr::write_volatile((scene + 0x16C) as *mut u32, 0x13);
                core::ptr::write_volatile((p1 + 0x1C0) as *mut u8, 0);
            }
            record(161, (orig != 0) as u32, [r32(scene + 0x160) as u64, r32(scene + 0x16C) as u64, r32(p1 + 0x1F8) as u64,
                r64(p1 + 0x200) & HASH, core::ptr::read_volatile((p1 + 0x1C0) as *const u8) as u64, 0, 0, 0]);
            STEP.store(2, Ordering::Relaxed);
        }
    }
    // The pick copies: slot 0 and slot 1 (hash, costume), the select's 0x5309648, the own pick 0x5306f68 and 0x5307190,
    // and panel 1's hash and type.
    let t = text();
    let slot = |s: usize| (r64(t + 0x5308770 + s * 0x1c8 + 0x38) & HASH)
        | (core::ptr::read_volatile((t + 0x5308770 + s * 0x1c8 + 0x48) as *const u8) as u64) << 40;
    let p1 = if n >= 2 { r64(vec + 0x18) as usize } else { 0 };
    let p0 = if n >= 1 { r64(vec + 8) as usize } else { 0 };
    let now = [slot(0), slot(1), r64(t + 0x5309648) & HASH, r64(t + 0x5306f68) & HASH, r64(t + 0x5307190) & HASH,
        if p0 == 0 { 0 } else { (r32(p0 + 0x1F8) as u64) << 48 | (r64(p0 + 0x200) & HASH) },
        if p1 == 0 { 0 } else { (r32(p1 + 0x1F8) as u64) << 48 | (r64(p1 + 0x200) & HASH) },
        if p1 == 0 { 0 } else { r64(p1 + 0x210) }];
    let mut changed = false;
    for i in 0..8 { if LAST[i].swap(now[i], Ordering::Relaxed) != now[i] { changed = true; } }
    if changed { record(159, n as u32, now); }
    if p1 != 0 {
        let wide = [r64(p1 + 0x1F8), r64(p1 + 0x200), r64(p1 + 0x208), r64(p1 + 0x210), r64(p1 + 0x218), r64(p1 + 0x220),
            r64(p1 + 0x228), r64(p1 + 0x1C0)];
        let mut c2 = false;
        for i in 0..8 { if WIDE[i].swap(wide[i], Ordering::Relaxed) != wide[i] { c2 = true; } }
        if c2 { record(162, 1, wide); }
    }
    if p0 != 0 {
        let wide = [r64(p0 + 0x1F8), r64(p0 + 0x200), r64(p0 + 0x208), r64(p0 + 0x210), r64(p0 + 0x218), r64(p0 + 0x220),
            r64(p0 + 0x228), r64(p0 + 0x1C0)];
        let mut c2 = false;
        for i in 0..8 { if WIDE0[i].swap(wide[i], Ordering::Relaxed) != wide[i] { c2 = true; } }
        if c2 { record(162, 0, wide); }
    }
}

/// The select's panel layout (css_panel_layout_hook, a select that isn't Training's). Returns the slot count and whether
/// the mode was switched for the call; logs op 160 (v0 mode, v1 slot count asked, v2 arg2, v3 shown before, v4 shown
/// after).
pub unsafe fn layout_before(scene: *mut u8, slot_count: u32, arg2: u32) -> (u32, bool) {
    let s = scene as usize;
    let mode = r32(s + 0x16C);
    let expand = EXPAND.load(Ordering::Relaxed) && mode == 0x13;
    record(160, expand as u32, [mode as u64, slot_count as u64, arg2 as u64, r32(s + 0x160) as u64, 0, 0, 0, 0]);
    let _ = expand;
    (slot_count, false)
}
pub unsafe fn layout_after(scene: *mut u8, switched: bool) {
    let s = scene as usize;
    if switched { core::ptr::write_volatile((s + 0x16C) as *mut u32, 0x13); }
    record(160, 2 + switched as u32, [r32(s + 0x16C) as u64, 0, 0, 0, r32(s + 0x160) as u64, 0, 0, 0]);
}
pub fn expanding() -> bool { EXPAND.load(Ordering::Relaxed) }

/// The select's panel toggle (state_toggle) and human join (make_panel_human) on the Arena CPU panel: logged (op 163:
/// v0 0 toggle / 1 join, v1 new type) and refused, except the mod's own toggle. Keeps "Add Members" and the remove tab
/// from turning the CPU panel into a second local member or taking it away.
pub unsafe fn refuse(entry: *const u8, what: u32, kind: u32) -> bool {
    let cpu = CPU_PANEL.load(Ordering::Relaxed);
    if cpu == 0 || entry.is_null() || OWN_TOGGLE.load(Ordering::Relaxed) { return false; }
    let panel = r64(entry as usize + 8) as usize;
    let hit = panel == cpu;
    record(163, hit as u32, [what as u64, kind as u64, panel as u64, cpu as u64, 0, 0, 0, 0]);
    hit
}

/// Any select's setup: the old CPU panel is gone.
pub fn reset() { CPU_PANEL.store(0, Ordering::Relaxed); EXPAND.store(false, Ordering::Relaxed); }
