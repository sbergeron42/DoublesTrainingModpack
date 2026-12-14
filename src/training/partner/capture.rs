//! Logs every active hitbox of the fighter the partner plays, each frame, into the drill log (an `H` line per hitbox):
//! its id, damage, angle, knockback values, size, bone and offset as the game holds them (`AttackModule::attack_data`,
//! as Hitbox Visualization reads them), and where that puts it in the world. Step 5 of SSBU Reversing Agent
//! docs/DOUBLES_PRACTICE_PARTNER.md: the table of what Zelda's forward air can reach.
//!
//! The partner's articles (projectiles and the like: Din's Fire's fireball and blast, the Phantom) are logged too: an `A` line
//! each per frame with what it is and where, and its hitboxes as `H` lines marked with the article.
//!
//! The world position is the bone's position with the offset applied, `ModelModule::joint_global_position_with_offset`.
//! Its last argument isn't documented, so both values are logged (`w` with it true, `v` false) until pictures of Hitbox
//! Visualization settle which is right.

use core::sync::atomic::{AtomicU32, Ordering::Relaxed};

use smash::app::{self, lua_bind::*, BattleObjectModuleAccessor};
use smash::lib::lua_const::*;
use smash::phx::{Hash40, Vector3f};

use crate::training::frame_counter;
use crate::training::partner::vector::GameVector;
use crate::training::partner::{owns, rep};

const NUM_ENTRIES: usize = 4;
const HITBOXES: i32 = 8;
// Article ids a fighter can have, as far as any goes.
const ARTICLES: i32 = 0x25;

static LAST_FRAME: [AtomicU32; NUM_ENTRIES] = [AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0)];
// The battle object id of the partner's last article seen. Weapons' ids are a slot in bits 16 to 23 over the same top byte
// (Din's Fire's fireball was 0x102a0000 every time, 13.0.5): the other slots are looked through for weapons that aren't anyone's
// article any more (its blast, once the fireball that made it is gone).
static LAST_ARTICLE_OBJECT: AtomicU32 = AtomicU32::new(0);
const WEAPON_SLOTS: u32 = 0x100;
// Weapons' battle object ids: category 1 in the top nibble (Din's Fire's fireball 0x102a0000).
const WEAPON_BASE: u32 = 0x1000_0000;

/// The game writes 16 bytes of the position, so it gets one of its own vectors (see `vector`).
unsafe fn world(boma: &mut BattleObjectModuleAccessor, node: u64, x: f32, y: f32, z: f32, flag: bool) -> Vector3f {
    let offset = GameVector::xyz(x, y, z);
    let mut out = GameVector::default();
    ModelModule::joint_global_position_with_offset(boma, Hash40::new_raw(node), offset.as_3f(), out.as_3f_mut(), flag);
    Vector3f { x: out.x, y: out.y, z: out.z }
}

/// The partner's grab boxes up this frame: a G line each, with its bone, for timing (their positions come the same way as
/// hitboxes'; the bindings' position call has the wrong return type).
unsafe fn grab_lines(boma: &mut BattleObjectModuleAccessor, frame: u32, entry: i32) {
    for id in 0..4 {
        if GrabModule::is_grab(boma, id) {
            rep::note(format!(
                "G f={} e={} id={} node={:#x} px={:.4} py={:.4} lr={} motion={:#x} mf={:.1}",
                frame,
                entry,
                id,
                GrabModule::node(boma, id),
                PostureModule::pos_x(boma),
                PostureModule::pos_y(boma),
                PostureModule::lr(boma),
                MotionModule::motion_kind(boma),
                MotionModule::frame(boma),
            ));
        }
    }
}

/// The frame each fighter was last in hitstun or hitlag (the `U3` lines go on for `HURT_AFTER` frames after).
#[cfg(feature = "partner_hurt3d")]
static LAST_STUN: [AtomicU32; NUM_ENTRIES] = [AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0)];
#[cfg(feature = "partner_hurt3d")]
const HURT_AFTER: u32 = 20;

/// Another fighter's hurtboxes this frame, while it's in hitstun or hitlag and for `HURT_AFTER` frames after: a `U3` line with each
/// part's ends in world coordinates with their depth (x, y, z), its radius from the bounding box's x and y, and from its z. Whether
/// the game's hits are 3D, and the pose after a tumble's hitstun: SSBU Reversing Agent docs/PARTNER_MOVE.md, "Depth". Feature
/// `partner_hurt3d`.
#[cfg(feature = "partner_hurt3d")]
unsafe fn hurt_lines(boma: &mut BattleObjectModuleAccessor, frame: u32, entry: i32) {
    let stun = WorkModule::get_float(boma, *FIGHTER_INSTANCE_WORK_ID_FLOAT_DAMAGE_REACTION_FRAME);
    let stop = StopModule::is_stop(boma);
    if stun > 0.0 || stop {
        LAST_STUN[entry as usize].store(frame, Relaxed);
    } else if frame > LAST_STUN[entry as usize].load(Relaxed) + HURT_AFTER {
        return;
    }
    let mut parts = Vec::with_capacity(24);
    crate::training::partner::hurt::read_world(boma, &mut parts);
    let mut text = String::with_capacity(parts.len() * 64);
    for p in &parts {
        text.push_str(&format!("{:.4},{:.4},{:.4},{:.4},{:.4},{:.4},{:.4},{:.4};", p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7]));
    }
    let statuses: String = (0..parts.len()).map(|i| HitModule::get_status(boma, i as i32, 0).to_string()).collect::<Vec<_>>().join(",");
    rep::note(format!(
        "U3 f={} e={} m={:#x} mf={:.4} rate={:.4} end={:.4} s={} lr={} x={:.4} y={:.4} z={:.4} stop={} rf={:.3} st={} parts={}",
        frame,
        entry,
        MotionModule::motion_kind(boma),
        MotionModule::frame(boma),
        MotionModule::rate(boma),
        MotionModule::end_frame(boma),
        StatusModule::status_kind(boma),
        PostureModule::lr(boma),
        PostureModule::pos_x(boma),
        PostureModule::pos_y(boma),
        PostureModule::pos_z(boma),
        stop as u8,
        stun,
        statuses,
        text,
    ));
    hit_fields_line(boma, frame, entry);
}

#[cfg(feature = "partner_hurt3d")]
static LAST_HF: std::sync::Mutex<[Option<String>; NUM_ENTRIES]> = std::sync::Mutex::new([None, None, None, None]);

/// What the game's hit test reads from this fighter's hurtbox sets and shapes: an `HF` line whenever it changes. 13.0.5
/// `FUN_71003e65d0` tests two collision objects' sets part by part: for each set, parts from its +8 for its +0xc; a part's shape
/// counts only if its byte +0x84 is set, its box (+0x40..+0x54, x and y) meets the other's, the category filter `FUN_710051d6b0`
/// passes (its +8 against the other's +0xc), the exact test `FUN_710051d780` passes (skipped when +0x85 is set; radius +0xa0 through
/// the callback at +0x28, times the scale at +0x100) and the callbacks at +0x30 of both shapes agree. Pointers into main's code as
/// `t<offset>`. To find which of these turns away Donkey Kong's part 13 (SSBU Reversing Agent docs/PARTNER_JOSTLE.md).
#[cfg(feature = "partner_hurt3d")]
unsafe fn hit_fields_line(boma: &mut BattleObjectModuleAccessor, frame: u32, entry: i32) {
    let base = skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize;
    let rel = |p: usize| -> String {
        if p >= base && p < base + 0x600_0000 { format!("t{:x}", p - base) } else { format!("{:x}", p) }
    };
    let ptr = |p: *const u8, off: usize| -> *const u8 { *(p.add(off) as *const *const u8) };
    let word = |p: *const u8, off: usize| -> usize { *(p.add(off) as *const usize) };
    let i32_at = |p: *const u8, off: usize| -> i32 { *(p.add(off) as *const i32) };
    let u32_at = |p: *const u8, off: usize| -> u32 { *(p.add(off) as *const u32) };
    let f32_at = |p: *const u8, off: usize| -> f32 { *(p.add(off) as *const f32) };
    let module = ptr(boma as *const _ as *const u8, 0xb0);
    if module.is_null() {
        return;
    }
    let record = ptr(module, 0x60);
    let (sets, count) = (ptr(module, 0x28), i32_at(module, 0x30));
    let rec_parts = if record.is_null() { 0 } else { *(record.add(6) as *const i16) as i32 };
    let mut text = format!(
        "vt={} rec={} sets={} obj=[{:x},{:x},{:x},{},{}]",
        rel(word(module, 0)),
        if record.is_null() { String::from("-") } else { format!("{:x},{:x}", u32_at(record, 0), u32_at(record, 4)) },
        count,
        u32_at(module, 0x34),
        u32_at(module, 0x38),
        word(module, 0x40),
        *module.add(0x49),
        *module.add(0x4a),
    );
    if !sets.is_null() {
        for s in 0..count.clamp(0, 4) as usize {
            let set = sets.add(s * 0x2d0);
            let (first, n) = (i32_at(set, 8), i32_at(set, 0xc));
            text.push_str(&format!(
                " S{}=[{},{},id={:x},t={:.2},use={},k={},c={},{},{},cb={}]",
                s,
                first,
                n,
                u32_at(set, 0x2a8),
                f32_at(set, 0x2b0),
                i32_at(set, 0x2b8),
                *(set.add(0x2bc) as *const i16),
                *set.add(0x2be),
                *set.add(0x2c1),
                *set.add(0x2c3),
                rel(word(set, 0x2c8)),
            ));
            for i in 0..(first + n).max(rec_parts).clamp(0, 24) as usize {
                let shape = ptr(set, 0x30 + i * 8);
                if shape.is_null() {
                    continue;
                }
                text.push_str(&format!(
                    " p{}=[{:x},{:x},rc={},pc={},ty={},on={},nx={},R={:.3},s={:.3},{:.3},{:.3},vt={}]",
                    i,
                    u32_at(shape, 8),
                    u32_at(shape, 0xc),
                    rel(word(shape, 0x28)),
                    rel(word(shape, 0x30)),
                    i32_at(shape, 0x80),
                    *shape.add(0x84),
                    *shape.add(0x85),
                    f32_at(shape, 0xa0),
                    f32_at(shape, 0x100),
                    f32_at(shape, 0x104),
                    f32_at(shape, 0x108),
                    rel(word(shape, 0)),
                ));
            }
        }
    }
    let Ok(mut last) = LAST_HF.lock() else { return };
    if last[entry as usize].as_deref() != Some(text.as_str()) {
        rep::note(format!("HF f={} e={} kind={} {}", frame, entry, app::utility::get_kind(boma), text));
        last[entry as usize] = Some(text);
    }
}

/// Every fighter's jostle box this frame as the game holds it: a `J` line. The area module (accessor + 0xc0) works it out
/// (13.0.5 `FUN_71006b4e80`): its collision shape's box (`shape`, two corners at +0x40 and +0x50 of the object at +0x28 of the
/// container) widened by the fighter's jostle_front ahead and jostle_back behind, times its scale, written as two corners at +0x40 and
/// +0x50 (and an offset pair at +0x60, +0x68) of the object at +0x98 (`area`). Logged raw, to check that reading against the
/// fighters' positions. Feature `partner_jostle`.
#[cfg(feature = "partner_jostle")]
unsafe fn jostle_line(boma: &mut BattleObjectModuleAccessor, frame: u32, entry: i32) {
    let read_ptr = |p: *const u8, off: usize| -> *const u8 { if p.is_null() { p } else { *(p.add(off) as *const *const u8) } };
    let module = read_ptr(boma as *const _ as *const u8, 0xc0);
    let container = read_ptr(read_ptr(module, 0x18), 0x18);
    let (shape, area) = (read_ptr(container, 0x28), read_ptr(container, 0x98));
    if shape.is_null() || area.is_null() {
        rep::note(format!("J f={} e={} missing module={} container={}", frame, entry, !module.is_null(), !container.is_null()));
        return;
    }
    let floats = |p: *const u8, off: usize, n: usize| -> String {
        (0..n).map(|i| format!("{:.4}", *(p.add(off + 4 * i) as *const f32))).collect::<Vec<_>>().join(",")
    };
    // The jostle manager's entry for this fighter (13.0.5 `FUN_7100475c00`, `FUN_71004761a0`): it starts with the area object's
    // pointer. Looked for in the jostle module (accessor + 0x118), in it or one pointer away: its push (+0x10), push speed (+0x1c),
    // overlap (+0x20) and the rest to +0x60, and its push table (the object at +8: by ground/air pair, then step and cap).
    let jostle_module = read_ptr(boma as *const _ as *const u8, 0x118);
    let mut slot: (*const u8, i64) = (core::ptr::null(), -1);
    if !jostle_module.is_null() {
        for off in (0..0x400usize).step_by(8) {
            let p = *(jostle_module.add(off) as *const *const u8);
            if p == area {
                slot = (jostle_module.add(off), off as i64);
                break;
            }
            if (p as usize) > 0x1000 && (p as usize) % 8 == 0 && *(p as *const *const u8) == area {
                slot = (p, 0x10000 + off as i64);
                break;
            }
        }
    }
    let (entry_text, table_text) = if slot.0.is_null() {
        (String::from("-"), String::from("-"))
    } else {
        let table = read_ptr(slot.0, 8);
        (floats(slot.0, 0x10, 20), if table.is_null() { String::from("-") } else { floats(table, 0, 8) })
    };
    rep::note(format!(
        "JE f={} e={} at={:#x} entry={} table={}",
        frame, entry, slot.1, entry_text, table_text
    ));
    rep::note(format!(
        "J f={} e={} x={:.4} y={:.4} lr={} s={} m={:#x} mf={:.4} on={} area={} aoff={} shape={} soff={} sflag={}",
        frame,
        entry,
        PostureModule::pos_x(boma),
        PostureModule::pos_y(boma),
        PostureModule::lr(boma),
        StatusModule::status_kind(boma),
        MotionModule::motion_kind(boma),
        MotionModule::frame(boma),
        *(module.add(0x54) as *const i32),
        floats(area, 0x40, 8),
        floats(area, 0x60, 4),
        floats(shape, 0x40, 8),
        floats(shape, 0x60, 4),
        *shape.add(0x21),
    ));
}

/// From the fighter hook, while the drill log is on: the partner's hitboxes this frame.
pub unsafe fn on_fighter_hook(boma: &mut BattleObjectModuleAccessor) {
    if !rep::logging() {
        return;
    }
    let entry = WorkModule::get_int(boma, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    if !(0..NUM_ENTRIES as i32).contains(&entry) {
        return;
    }
    // The hook repeats when a status changes: the first call each frame counts.
    let frame = frame_counter::ingame_frames();
    if LAST_FRAME[entry as usize].swap(frame, Relaxed) == frame {
        return;
    }
    #[cfg(feature = "partner_jostle")]
    jostle_line(boma, frame, entry);
    if !owns(entry) {
        #[cfg(feature = "partner_hurt3d")]
        hurt_lines(boma, frame, entry);
        return;
    }
    grab_lines(boma, frame, entry);
    hit_lines(boma, frame, entry, None);
    article_lines(boma, frame, entry, 0, 1);
    nearby_weapon_lines(frame, entry, boma.battle_object_id);
}

/// Weapons in the other slots of the partner's last article's id range (before any article is seen, the weapon range
/// `WEAPON_BASE`), other than that article, founded by the partner: an `A` line each (article 900 and its object id), then its
/// hitboxes. A weapon shot loose on the frame it's made (Mario's Fireball, TAIGA-1-US-28) is never one of the partner's
/// articles at a frame's end, so the range can't wait for one: the sp1 capture logged no Fireball at all.
unsafe fn nearby_weapon_lines(frame: u32, entry: i32, partner: u32) {
    let last = LAST_ARTICLE_OBJECT.load(Relaxed);
    let base = if last == 0 { WEAPON_BASE } else { last & 0xff00_0000 };
    for slot in 0..WEAPON_SLOTS {
        let object = base | (slot << 16);
        if object == last {
            continue;
        }
        if app::sv_battle_object::is_null(object)
            || !app::sv_battle_object::is_active(object)
            || app::sv_battle_object::category(object) != *BATTLE_OBJECT_CATEGORY_WEAPON
        {
            continue;
        }
        let held = app::sv_battle_object::module_accessor(object);
        if held.is_null() {
            continue;
        }
        let held = &mut *held;
        // Another fighter's weapon (the target's or P1's) shares the range.
        if WorkModule::get_int(held, *WEAPON_INSTANCE_WORK_ID_INT_ACTIVATE_FOUNDER_ID) as u32 != partner {
            continue;
        }
        rep::note(format!(
            "A f={} e={} article=900 obj={:#x} kind={} s={} x={:.4} y={:.4} lr={} scale={:.4} motion={:#x} mf={:.2}",
            frame,
            entry,
            object,
            app::utility::get_kind(held),
            StatusModule::status_kind(held),
            PostureModule::pos_x(held),
            PostureModule::pos_y(held),
            PostureModule::lr(held),
            PostureModule::scale(held),
            MotionModule::motion_kind(held),
            MotionModule::frame(held),
        ));
        hit_lines(held, frame, entry, Some(900));
    }
}

/// `boma`'s active hitboxes this frame, an `H` line each; `article` marks one of the partner's articles.
unsafe fn hit_lines(boma: &mut BattleObjectModuleAccessor, frame: u32, entry: i32, article: Option<i32>) {
    for id in 0..HITBOXES {
        if !AttackModule::is_attack(boma, id, false) {
            continue;
        }
        let data = AttackModule::attack_data(boma, id, false);
        let a = *data;
        // The bytes after what `AttackData` names, 0x50 to 0xa8 (the decomp's AttackData runs to 0xa7): which way a box sends
        // isn't named, so it's found by comparing moves whose scripts say.
        let raw = core::slice::from_raw_parts((data as *const u8).add(0x50), 0x58);
        let raw: String = raw.iter().map(|b| format!("{:02x}", b)).collect();
        let w = world(boma, a.node, a.x, a.y, a.z, true);
        let v = world(boma, a.node, a.x, a.y, a.z, false);
        let capsule = a.x2 != 0.0 || a.y2 != 0.0 || a.z2 != 0.0;
        let mut line = format!(
            "H f={} e={} id={} dmg={:.2} ang={} kbg={} fkb={} bkb={} size={:.3} node={:#x} off={:.3},{:.3},{:.3} w={:.4},{:.4},{:.4} v={:.4},{:.4},{:.4} px={:.4} py={:.4} lr={} motion={:#x} mf={:.1} sit={:#x} raw={}",
            frame,
            entry,
            id,
            a.power,
            a.vector,
            a.r_eff,
            a.r_fix,
            a.r_add,
            a.size,
            a.node,
            a.x,
            a.y,
            a.z,
            w.x,
            w.y,
            w.z,
            v.x,
            v.y,
            v.z,
            PostureModule::pos_x(boma),
            PostureModule::pos_y(boma),
            PostureModule::lr(boma),
            MotionModule::motion_kind(boma),
            MotionModule::frame(boma),
            a.target_situation,
            raw,
        );
        if let Some(article) = article {
            line.push_str(&format!(" article={}", article));
        }
        if capsule {
            let w2 = world(boma, a.node, a.x2, a.y2, a.z2, true);
            line.push_str(&format!(" off2={:.3},{:.3},{:.3} w2={:.4},{:.4},{:.4}", a.x2, a.y2, a.z2, w2.x, w2.y, w2.z));
        }
        rep::note(line);
    }
}

/// The partner's articles out this frame: an `A` line each (its kind, status, position, facing, scale and motion frame), then its
/// hitboxes, then its own articles `depth` levels down (Din's Fire's fireball makes the blast). An article's own are numbered
/// `base` + 100 x (its parent's id + 1) + its id.
unsafe fn article_lines(boma: &mut BattleObjectModuleAccessor, frame: u32, entry: i32, base: i32, depth: u32) {
    for id in 0..=ARTICLES {
        if !ArticleModule::is_exist(boma, id) {
            continue;
        }
        let article = ArticleModule::get_article(boma, id);
        if article.is_null() {
            continue;
        }
        let object = Article::get_battle_object_id(article) as u32;
        LAST_ARTICLE_OBJECT.store(object, Relaxed);
        let held = app::sv_battle_object::module_accessor(object);
        if held.is_null() {
            continue;
        }
        let held = &mut *held;
        rep::note(format!(
            "A f={} e={} article={} obj={:#x} kind={} s={} x={:.4} y={:.4} lr={} scale={:.4} motion={:#x} mf={:.2}",
            frame,
            entry,
            base + id,
            object,
            app::utility::get_kind(held),
            StatusModule::status_kind(held),
            PostureModule::pos_x(held),
            PostureModule::pos_y(held),
            PostureModule::lr(held),
            PostureModule::scale(held),
            MotionModule::motion_kind(held),
            MotionModule::frame(held),
        ));
        hit_lines(held, frame, entry, Some(base + id));
        if depth > 0 {
            article_lines(held, frame, entry, base + 100 * (id + 1), depth - 1);
        }
    }
}
