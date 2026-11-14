//! Fighters' real hurtboxes, read from the game and remembered by animation frame, so the return can plan against them.
//!
//! **Reading them** (13.0.5; static from main.elf, checked on the Switch on 840 part-frames of a tumbling Mario):
//! - the hit module is at accessor + 0xb0;
//! - group 0's record is at `*(module + 0x60)`: an index into the sets at +0 and the number of parts (i16) at +6;
//! - the set is at `*(module + 0x28) + index * 0x2d0`, and part i's shape object at `set + 0x30 + i * 8`;
//! - a shape is a capsule. One end is at words 4-6. Its centre is what the shape's vtable +0x20 points to (that's
//!   `HitModule::get_center_pos`), so the other end is twice the centre less the first. Its bounding box (words 16-17 and
//!   20-21, x and y) is the ends plus the radius.
//!
//! **Only on 13.0.5:** the hit module's `get_center_pos` must be the instructions this layout was read from (the offsets
//! above are in them). Otherwise nothing is read, and the return plans with its guess, as before.
//!
//! **Remembering them:** within one animation, a fighter's hurtboxes relative to its position repeat exactly from rep to
//! rep (Switch: to 0.0000 units over 19 frames). A tumbling Mario gets one of two animations at random, about 85 to 15,
//! whose hurtboxes differ by up to 9 units. So they're kept by fighter, animation and animation frame, and looked up for
//! the animation the target is in once its launch is final.
//!
//! **Computed from the game's files first:** for a fighter with a hurtbox file (`training_mod_partner::hurtdata`), its hurtboxes
//! on every frame ahead are computed from its animation, exactly, the first time too. Remembered ones stand in for the rest.

use core::sync::atomic::{AtomicU8, AtomicUsize, Ordering::Relaxed};
use std::collections::BTreeMap;
use std::sync::Mutex;

use smash::app::{self, lua_bind::*, BattleObjectModuleAccessor};
use training_mod_partner::hurtdata::FighterHurt;
use training_mod_partner::plan::Capsule;

const HIT_MODULE: usize = 0xb0;
const MAX_PARTS: usize = 24;
/// Enough for a few fighters' tumbles; past it, nothing new is kept.
const MAX_FRAMES_KEPT: usize = 4096;

/// The hit module's `get_center_pos` (vtable +0x200) on 13.0.5, at main + 0x46b6a0: it holds every offset used here.
const CENTER_POS_1305: [u32; 12] = [
    0xa9bf7bfd, 0x910003fd, 0xf9403008, 0x321e0fe9, 0x9b297c49, 0xb8a96908, 0xf9401409, 0x52805a0a, 0x9b0a2508, 0x8b21cd08,
    0xf9401900, 0xf9400008,
];
const CENTER_POS_SLOT: usize = 0x200 / 8;
/// Whether the layout matches: 0 not checked, 1 yes, 2 no. For the `get_center_pos` at CHECKED.
static LAYOUT: AtomicU8 = AtomicU8::new(0);
static CHECKED: AtomicUsize = AtomicUsize::new(0);

/// The shape object's vtable +0x20: returns a pointer to its centre (x, y, z, w).
type CenterFn = unsafe extern "C" fn(*const u32) -> *const f32;

/// Fighter kind, animation (motion kind), animation frame counted in steps of its rate.
type Key = (i32, u64, i32);

/// Hurtboxes relative to the fighter's position, with x along its facing.
static MEMORY: Mutex<BTreeMap<Key, Vec<Capsule>>> = Mutex::new(BTreeMap::new());

/// The fighter's hurtboxes (group 0) now, relative to its position in world coordinates.
pub unsafe fn read(boma: &mut BattleObjectModuleAccessor, out: &mut Vec<Capsule>) {
    out.clear();
    let module = *((boma as *mut BattleObjectModuleAccessor as *const u8).add(HIT_MODULE) as *const *const u8);
    if module.is_null() || !layout_matches(module) {
        return;
    }
    let record = *(module.add(0x60) as *const *const u8);
    let sets = *(module.add(0x28) as *const *const u8);
    if record.is_null() || sets.is_null() {
        return;
    }
    let index = *(record as *const i32);
    let parts = *(record.add(6) as *const i16);
    if index < 0 || parts <= 0 {
        return;
    }
    let set = sets.add(index as usize * 0x2d0);
    let (x, y) = (PostureModule::pos_x(boma), PostureModule::pos_y(boma));
    for part in 0..(parts as usize).min(MAX_PARTS) {
        let shape = *(set.add(0x30 + part * 8) as *const *const u32);
        if shape.is_null() {
            continue;
        }
        let vtable = *(shape as *const *const usize);
        let centre: CenterFn = core::mem::transmute(*vtable.add(4));
        let c = centre(shape);
        let word = |i: usize| f32::from_bits(*shape.add(i));
        let (ax, ay) = (word(4), word(5));
        let (bx, by) = (2.0 * *c - ax, 2.0 * *c.add(1) - ay);
        let r = (ax.min(bx) - word(16)).max(word(20) - ax.max(bx));
        out.push(Capsule { ax: ax - x, ay: ay - y, bx: bx - x, by: by - y, r });
    }
}

/// Whether this hit module's code is the 13.0.5 code the layout was read from. Checked once per implementation.
unsafe fn layout_matches(module: *const u8) -> bool {
    let vtable = *(module as *const *const usize);
    if vtable.is_null() {
        return false;
    }
    let function = *vtable.add(CENTER_POS_SLOT);
    if CHECKED.load(Relaxed) != function {
        let code = function as *const u32;
        let same = !code.is_null() && (0..CENTER_POS_1305.len()).all(|i| *code.add(i) == CENTER_POS_1305[i]);
        LAYOUT.store(if same { 1 } else { 2 }, Relaxed);
        CHECKED.store(function, Relaxed);
    }
    LAYOUT.load(Relaxed) == 1
}

/// The step an animation frame is on: frames advance by the animation's rate, from 0.
fn step(frame: f32, rate: f32) -> Option<i32> {
    (rate > 0.0).then(|| (frame / rate).round() as i32)
}

/// Keeps this fighter's hurtboxes for its animation frame now. For a fighter in flight, out of hitlag.
pub unsafe fn remember(boma: &mut BattleObjectModuleAccessor, scratch: &mut Vec<Capsule>) {
    let Some(n) = step(MotionModule::frame(boma), MotionModule::rate(boma)) else { return };
    let key = (app::utility::get_kind(boma), MotionModule::motion_kind(boma), n);
    let Ok(mut memory) = MEMORY.lock() else { return };
    if memory.contains_key(&key) || memory.len() >= MAX_FRAMES_KEPT {
        return;
    }
    read(boma, scratch);
    if scratch.is_empty() {
        return;
    }
    let lr = PostureModule::lr(boma);
    let along = scratch.iter().map(|c| Capsule { ax: c.ax * lr, bx: c.bx * lr, ..*c }).collect();
    memory.insert(key, along);
}

/// Each fighter's hurtbox file, read the first time it's asked for (None: no file).
static FILES: Mutex<BTreeMap<i32, Option<FighterHurt>>> = Mutex::new(BTreeMap::new());

/// Where `ahead` found the hurtboxes.
#[derive(Clone, Copy, PartialEq)]
pub enum Source {
    /// Computed from the fighter's hurtbox file.
    File,
    /// Remembered from earlier frames of the same animation.
    Memory,
}

impl Source {
    pub fn name(self) -> &'static str {
        match self {
            Source::File => "file",
            Source::Memory => "memory",
        }
    }
}

/// The hurtboxes for this fighter on each of the `ahead` frames from now, if its animation plays on as it is: computed from its
/// hurtbox file when it has one with this animation, or else as remembered, where seen. In world coordinates relative to its
/// position, for the facing it has now.
pub unsafe fn ahead(boma: &mut BattleObjectModuleAccessor, ahead: usize, frames: &mut Vec<Option<Vec<Capsule>>>) -> Source {
    frames.clear();
    let (kind, motion) = (app::utility::get_kind(boma), MotionModule::motion_kind(boma));
    let (frame, rate, end) = (MotionModule::frame(boma), MotionModule::rate(boma), MotionModule::end_frame(boma));
    let lr = PostureModule::lr(boma);
    if let Ok(mut files) = FILES.lock() {
        let file = files.entry(kind).or_insert_with(|| FighterHurt::built_in(kind));
        if let Some(file) = file.as_ref().filter(|f| f.animation(motion).is_some()) {
            let size = PostureModule::scale(boma);
            for k in 1..=ahead {
                let later = frame + rate * k as f32;
                let mut caps = Vec::new();
                let known = later <= end && file.capsules(motion, later, lr, size, &mut caps);
                frames.push(known.then_some(caps));
            }
            return Source::File;
        }
    }
    let Ok(memory) = MEMORY.lock() else { return Source::Memory };
    for k in 1..=ahead {
        let later = frame + rate * k as f32;
        let shape = if later > end {
            None
        } else {
            step(later, rate).and_then(|n| memory.get(&(kind, motion, n))).map(|caps| {
                caps.iter().map(|c| Capsule { ax: c.ax * lr, bx: c.bx * lr, ..*c }).collect()
            })
        };
        frames.push(shape);
    }
    Source::Memory
}

/// How many animation frames are remembered, for the log.
pub fn remembered() -> usize {
    MEMORY.lock().map_or(0, |m| m.len())
}
