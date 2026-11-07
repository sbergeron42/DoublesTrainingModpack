//! Logs every active hitbox of the fighter the partner plays, each frame, into the drill log (an `H` line per hitbox):
//! its id, damage, angle, knockback values, size, bone and offset as the game holds them (`AttackModule::attack_data`,
//! as Hitbox Visualization reads them), and where that puts it in the world. Step 5 of SSBU Reversing Agent
//! docs/DOUBLES_PRACTICE_PARTNER.md: the table of what Zelda's forward air can reach.
//!
//! The world position is the bone's position with the offset applied, `ModelModule::joint_global_position_with_offset`.
//! Its last argument isn't documented, so both values are logged (`w` with it true, `v` false) until pictures of Hitbox
//! Visualization settle which is right.

use core::sync::atomic::{AtomicU32, Ordering::Relaxed};

use smash::app::{lua_bind::*, BattleObjectModuleAccessor};
use smash::lib::lua_const::*;
use smash::phx::{Hash40, Vector3f};

use crate::training::frame_counter;
use crate::training::partner::{owns, rep};

const NUM_ENTRIES: usize = 4;
const HITBOXES: i32 = 8;

static LAST_FRAME: [AtomicU32; NUM_ENTRIES] = [AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0), AtomicU32::new(0)];

unsafe fn world(boma: &mut BattleObjectModuleAccessor, node: u64, x: f32, y: f32, z: f32, flag: bool) -> Vector3f {
    let offset = Vector3f { x, y, z };
    let mut out = Vector3f { x: 0.0, y: 0.0, z: 0.0 };
    ModelModule::joint_global_position_with_offset(boma, Hash40::new_raw(node), &offset, &mut out, flag);
    out
}

/// From the fighter hook, while the drill log is on: the partner's hitboxes this frame.
pub unsafe fn on_fighter_hook(boma: &mut BattleObjectModuleAccessor) {
    if !rep::logging() {
        return;
    }
    let entry = WorkModule::get_int(boma, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    if !(0..NUM_ENTRIES as i32).contains(&entry) || !owns(entry) {
        return;
    }
    // The hook repeats when a status changes: the first call each frame counts.
    let frame = frame_counter::ingame_frames();
    if LAST_FRAME[entry as usize].swap(frame, Relaxed) == frame {
        return;
    }
    for id in 0..HITBOXES {
        if !AttackModule::is_attack(boma, id, false) {
            continue;
        }
        let a = *AttackModule::attack_data(boma, id, false);
        let w = world(boma, a.node, a.x, a.y, a.z, true);
        let v = world(boma, a.node, a.x, a.y, a.z, false);
        let capsule = a.x2 != 0.0 || a.y2 != 0.0 || a.z2 != 0.0;
        let mut line = format!(
            "H f={} e={} id={} dmg={:.2} ang={} kbg={} fkb={} bkb={} size={:.3} node={:#x} off={:.3},{:.3},{:.3} w={:.4},{:.4},{:.4} v={:.4},{:.4},{:.4} px={:.4} py={:.4} lr={} motion={:#x} mf={:.1}",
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
        );
        if capsule {
            let w2 = world(boma, a.node, a.x2, a.y2, a.z2, true);
            line.push_str(&format!(" off2={:.3},{:.3},{:.3} w2={:.4},{:.4},{:.4}", a.x2, a.y2, a.z2, w2.x, w2.y, w2.z));
        }
        rep::note(line);
    }
}
