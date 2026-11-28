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

/// The fighter's hurtboxes (group 0) attacks can hit now (`attackable`), relative to its position in world coordinates.
pub unsafe fn read(boma: &mut BattleObjectModuleAccessor, out: &mut Vec<Capsule>) {
    out.clear();
    let (x, y, z) = (PostureModule::pos_x(boma), PostureModule::pos_y(boma), PostureModule::pos_z(boma));
    each_part(boma, true, |p| out.push(Capsule { ax: p[0] - x, ay: p[1] - y, bx: p[3] - x, by: p[4] - y, r: p[6], az: p[2] - z, bz: p[5] - z }));
}

/// Test only (the capture log): every hurtbox (group 0) as the hit module holds it now, attacks or not, in world coordinates with
/// their depth: each part's ends (x, y, z), its radius from the bounding box's x and y, and its radius from the box's z.
pub unsafe fn read_world(boma: &mut BattleObjectModuleAccessor, out: &mut Vec<[f32; 8]>) {
    out.clear();
    each_part(boma, false, |p| out.push(p));
}

/// Whether attacks are tested against this hurtbox shape now: it's on (+0x84) and its mask keeps `MASK_ATTACK`.
unsafe fn attackable(shape: *const u32) -> bool {
    *(shape as *const u8).add(0x84) != 0 && *shape.add(3) & MASK_ATTACK != 0
}

/// Each hurtbox part (group 0): its ends (x, y, z), its radius from the bounding box's x and y (words 16 and 20, 17 and 21), and
/// "from its z" (words 18 and 22), which means nothing: the game keeps the box in x and y only and leaves those words 0 (13.0.5
/// `FUN_71003e87a0`). Kept so the log's format stays.
/// `attackable_only`: only the parts attacks can hit now.
unsafe fn each_part(boma: &mut BattleObjectModuleAccessor, attackable_only: bool, mut f: impl FnMut([f32; 8])) {
    each_shape(boma, |_, shape| {
        if attackable_only && !attackable(shape) {
            return;
        }
        let vtable = *(shape as *const *const usize);
        let centre: CenterFn = core::mem::transmute(*vtable.add(4));
        let c = centre(shape);
        let word = |i: usize| f32::from_bits(*shape.add(i));
        let (ax, ay, az) = (word(4), word(5), word(6));
        let (bx, by, bz) = (2.0 * *c - ax, 2.0 * *c.add(1) - ay, 2.0 * *c.add(2) - az);
        let r = (ax.min(bx) - word(16)).max(word(20) - ax.max(bx));
        let rz = (az.min(bz) - word(18)).max(word(22) - az.max(bz));
        f([ax, ay, az, bx, by, bz, r, rz]);
    });
}

/// Each hurtbox part's shape object (group 0) with its part number (its index in vl.prc hit_data: set slot i is the part the group's
/// record starts at, its i16 at +4, plus i; 0 for group 0 in every fighter logged), while the hit module's code is 13.0.5's.
unsafe fn each_shape(boma: &mut BattleObjectModuleAccessor, mut f: impl FnMut(usize, *const u32)) {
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
    let first = *(record.add(4) as *const i16);
    let parts = *(record.add(6) as *const i16);
    if index < 0 || first < 0 || parts <= 0 {
        return;
    }
    let set = sets.add(index as usize * 0x2d0);
    for slot in 0..(parts as usize).min(MAX_PARTS) {
        let shape = *(set.add(0x30 + slot * 8) as *const *const u32);
        if !shape.is_null() {
            f(first as usize + slot, shape);
        }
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
    // Depth doesn't flip with the facing (it's minus the model's x either way): only x does.
    let along = scratch.iter().map(|c| Capsule { ax: c.ax * lr, bx: c.bx * lr, ..*c }).collect();
    memory.insert(key, along);
}

/// Each fighter's hurtbox file, read the first time it's asked for (None: no file).
static FILES: Mutex<BTreeMap<i32, Option<FighterHurt>>> = Mutex::new(BTreeMap::new());

/// The whole cast's hurtbox files on the SD card, one per fighter kind (`<kind>.bin`, the format of the built-in ones; written by
/// SSBU Reversing Agent .lab/partner/hurtfiles/cast_factory.py from the game's files). Too large to build in: about 30 MB.
const SD_FILES: &str = "sd:/ultimate/TrainingModpack/partner/hurt";

/// A fighter's hurtbox file: built in (Mario, Kirby, Fox, Bowser), or else on the SD card.
fn file_for(kind: i32) -> Option<FighterHurt> {
    FighterHurt::built_in(kind).or_else(|| {
        let data = std::fs::read(format!("{}/{}.bin", SD_FILES, kind)).ok()?;
        FighterHurt::parse(&data).filter(|f| f.kind == kind)
    })
}

/// The animation state `ahead` reads, as a replay's `PT` line carries it (the agent repo's offline replay, 2026-11-19): the
/// fighter's kind, motion, frame, rate, end frame, facing, scale, the parts attacks can't hit (`unhittable`), and whether its
/// file has the motion. From these and the same file the host computes the same hurtboxes `ahead` does.
#[cfg(feature = "partner_test")]
pub unsafe fn pose_state(boma: &mut BattleObjectModuleAccessor) -> String {
    let (kind, motion) = (app::utility::get_kind(boma), MotionModule::motion_kind(boma));
    let (frame, rate, end) = (MotionModule::frame(boma), MotionModule::rate(boma), MotionModule::end_frame(boma));
    let (lr, size) = (PostureModule::lr(boma), PostureModule::scale(boma));
    let (file, off) = match FILES.lock() {
        Ok(mut files) => match files.entry(kind).or_insert_with(|| file_for(kind)).as_ref() {
            Some(f) if f.animation(motion).is_some() => (true, unhittable(boma, f)),
            _ => (false, 0),
        },
        Err(_) => (false, 0),
    };
    format!("kind={} motion={:#x} frame={} rate={} end={} lr={} scale={} off={:#x} file={}", kind, motion, frame, rate, end, lr, size, off, file as u8)
}

/// From the fighter hook: reads a fighter's hurtbox file the first time the fighter is seen (at the start of a match), so the
/// first launch doesn't read the SD card in the frame it plans in.
pub unsafe fn warm(boma: &mut BattleObjectModuleAccessor) {
    let kind = app::utility::get_kind(boma);
    if let Ok(mut files) = FILES.lock() {
        files.entry(kind).or_insert_with(|| file_for(kind));
    }
}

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
/// position, for the facing it has now. Its jostle boxes on the same frames into `jostle`, from a file that has them (empty
/// otherwise).
pub unsafe fn ahead(boma: &mut BattleObjectModuleAccessor, ahead: usize, frames: &mut Vec<Option<Vec<Capsule>>>,
                    jostle: &mut Vec<Option<[f32; 4]>>) -> Source {
    ahead_from(boma, ahead, 0, frames, jostle)
}

/// `ahead`, for a fighter in hitlag with `hold` frames of it left: its animation stays where it is for those, then plays on (on the
/// first frame out of hitlag it has moved on one step). For the flights planned on before the DI shows (`FanFlight`), whose pose
/// doesn't depend on the DI.
pub unsafe fn ahead_from(boma: &mut BattleObjectModuleAccessor, ahead: usize, hold: usize, frames: &mut Vec<Option<Vec<Capsule>>>,
                         jostle: &mut Vec<Option<[f32; 4]>>) -> Source {
    frames.clear();
    jostle.clear();
    let (kind, motion) = (app::utility::get_kind(boma), MotionModule::motion_kind(boma));
    let (frame, rate, end) = (MotionModule::frame(boma), MotionModule::rate(boma), MotionModule::end_frame(boma));
    let lr = PostureModule::lr(boma);
    if let Ok(mut files) = FILES.lock() {
        let file = files.entry(kind).or_insert_with(|| file_for(kind));
        if let Some(file) = file.as_ref().filter(|f| f.animation(motion).is_some()) {
            let size = PostureModule::scale(boma);
            let off = unhittable(boma, file);
            for k in 1..=ahead {
                let later = frame + rate * k.saturating_sub(hold) as f32;
                let (mut caps, mut box_) = (Vec::new(), None);
                let known = later <= end && file.pose(motion, later, lr, size, &mut caps, Some(&mut box_), off);
                frames.push(known.then_some(caps));
                // Its jostle box, from a version 2 file (the push between it and the partner: `plan::Jostle`).
                jostle.push(box_);
            }
            return Source::File;
        }
    }
    let Ok(memory) = MEMORY.lock() else { return Source::Memory };
    for k in 1..=ahead {
        let later = frame + rate * k.saturating_sub(hold) as f32;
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

/// `ahead` for an animation the fighter isn't playing yet, from its hurtbox file only: `motion` on frames `frame + rate * k`
/// (k = 1..=`ahead`), facing `lr`. For a target in hitlag, whose flight plays another animation than the one it holds
/// (`predict::launch_motion`, TAIGA-1-US-21): with `frame` its frame on the launch's final frame, these line up with what `ahead`
/// reads there. False (and nothing filled in) without a file that has the animation.
pub unsafe fn ahead_in(boma: &mut BattleObjectModuleAccessor, motion: u64, frame: f32, rate: f32, lr: f32, ahead: usize,
                       frames: &mut Vec<Option<Vec<Capsule>>>, jostle: &mut Vec<Option<[f32; 4]>>) -> bool {
    frames.clear();
    jostle.clear();
    let kind = app::utility::get_kind(boma);
    let end = MotionModule::end_frame_from_hash(boma, smash::phx::Hash40::new_raw(motion));
    let Ok(mut files) = FILES.lock() else { return false };
    let file = files.entry(kind).or_insert_with(|| file_for(kind));
    let Some(file) = file.as_ref().filter(|f| f.animation(motion).is_some()) else { return false };
    let size = PostureModule::scale(boma);
    let off = unhittable(boma, file);
    for k in 1..=ahead {
        let later = frame + rate * k as f32;
        let (mut caps, mut box_) = (Vec::new(), None);
        let known = later <= end && file.pose(motion, later, lr, size, &mut caps, Some(&mut box_), off);
        frames.push(known.then_some(caps));
        jostle.push(box_);
    }
    true
}

/// Bit 0 of a hurtbox shape's mask (its word at +0xc): whether attacks are tested against it. The game's hit test (13.0.5
/// `FUN_71003e65d0`) passes a pair only if each shape's category meets the other's mask in every field (`FUN_710051d6b0`); every
/// attack's category has just bit 0 in the lowest field (`FUN_71003dc180`), so a hurtbox whose mask lacks bit 0 is never hit.
const MASK_ATTACK: u32 = 1;

/// The parts of this fighter attacks can't hit now, as a bit mask by part: its status isn't normal (off, intangible or invincible),
/// or its mask leaves attacks out. The file has every part its vl.prc lists as on, but a fighter's own code can take a part out of
/// attacks' reach through the hit module (vtable +0x1a8, `FUN_710046a9c0`), the part named by its vl.prc `param_private`:
/// Donkey Kong's part 13 (`hit_no_no_attack`, cleared at his start, `FUN_7100993ae0`), Rosalina's part 13 (the same key, switched
/// on and off by her code) and Banjo-Kazooie's part 11. Plans counting on Donkey Kong's part 13 missed (2026-11-15: SSBU Reversing
/// Agent docs/PARTNER_JOSTLE.md).
unsafe fn unhittable(boma: &mut BattleObjectModuleAccessor, file: &FighterHurt) -> u64 {
    let mut off = 0u64;
    for p in file.boxes.iter().filter_map(|b| b.part).filter(|&p| p < 64) {
        if HitModule::get_status(boma, p as i32, 0) != 0 {
            off |= 1 << p;
        }
    }
    each_shape(boma, |p, shape| {
        if p < 64 && !attackable(shape) {
            off |= 1 << p;
        }
    });
    off
}

/// Partner test batches (the recomp lane's one boot, many pairs, 2026-11-18): a new match forgets the hurtboxes seen so
/// far, as a fresh boot starts with none (remembered ones are preferred over the files' when planning).
#[cfg(feature = "partner_test")]
pub fn clear_memory() {
    if let Ok(mut m) = MEMORY.lock() {
        m.clear();
    }
}

/// How many animation frames are remembered, for the log.
pub fn remembered() -> usize {
    MEMORY.lock().map_or(0, |m| m.len())
}
