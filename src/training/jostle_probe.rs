//! Test builds only (feature `jostle_probe`): each fighter's jostle team and the values the game's push uses for teammates,
//! about once a second, in every mode (a real Smash Mode Team Battle as well as Training). For comparing the two
//! (TAIGA-1-US-12, SSBU Reversing Agent docs/TEAM_JOSTLE.md).
//!
//! A `JP` line per fighter in `sd:/ultimate/TrainingModpack/jostle_probe.log`:
//! `JP f=<frame> training=<0|1> team_battle=<byte> team_attack=<byte> entry=<id> kind=<fighter kind> team_no=<n>
//!  hit_team=<n> jostle_team=<n> vt=<jostle module vtable, main offset> rate=<jostle_team_overlap_rate> x=<pos x>`
//!
//! 13.0.5 only: the jostle module is accessor + 0x118 (lua_bind JostleModule__*_impl; a fighter's has vtable 0x4f883e8),
//! its team at + 0x48 (set_team, FUN_7100478ca0, vtable slot 0x160), and battle_object.prc's block at
//! **(main + 0x52b8540) holds jostle_team_overlap_rate at + 0x23c (FUN_7100475c00).
use core::sync::atomic::{AtomicU32, Ordering};
use std::io::Write;

use smash::app::lua_bind::*;
use smash::app::BattleObjectModuleAccessor;
use smash::lib::lua_const::*;

const PATH: &str = "sd:/ultimate/TrainingModpack/jostle_probe.log";
const EVERY: u32 = 60;
const JOSTLE_MODULE: usize = 0x118;
const JOSTLE_TEAM: usize = 0x48;
const BATTLE_OBJECT_PARAMS: usize = 0x52b8540;
const TEAM_OVERLAP_RATE: usize = 0x23c;
const TEAM_BATTLE_FLAG: usize = 0x52c51e8;
const TEAM_ATTACK_FLAG: usize = 0x52c51c4;

/// A counter per entry, and a second set for Nana (she shares Popo's entry id).
static FRAMES: [AtomicU32; 16] = [const { AtomicU32::new(0) }; 16];

/// Called for each fighter once a frame (command category 1), before the training mode check.
pub unsafe fn on_fighter(boma: &mut BattleObjectModuleAccessor) {
    if !*crate::common::offsets::IS_13_0_5 {
        return;
    }
    let entry = WorkModule::get_int(boma, *FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    if !(0..8).contains(&entry) {
        return;
    }
    let kind = smash::app::utility::get_kind(boma);
    let slot = entry as usize + if kind == *FIGHTER_KIND_NANA { 8 } else { 0 };
    let frame = FRAMES[slot].fetch_add(1, Ordering::Relaxed);
    if frame % EVERY != 0 {
        return;
    }
    let base = skyline::hooks::getRegionAddress(skyline::hooks::Region::Text) as usize;
    let module = *((boma as *const _ as usize + JOSTLE_MODULE) as *const usize);
    let (vt, team) = if module == 0 {
        (0usize, i32::MIN)
    } else {
        ((*(module as *const usize)).wrapping_sub(base), *((module + JOSTLE_TEAM) as *const i32))
    };
    let holder = *((base + BATTLE_OBJECT_PARAMS) as *const usize);
    let params = if holder == 0 { 0 } else { *(holder as *const usize) };
    let rate = if params == 0 { f32::NAN } else { *((params + TEAM_OVERLAP_RATE) as *const f32) };
    let line = format!(
        "JP f={} training={} team_battle={} team_attack={} entry={} kind={} team_no={} hit_team={} jostle_team={} vt={:#x} rate={} x={:.2}\n",
        frame,
        crate::common::is_training_mode_raw() as u8,
        *((base + TEAM_BATTLE_FLAG) as *const u8),
        *((base + TEAM_ATTACK_FLAG) as *const u8),
        entry,
        kind,
        TeamModule::team_no(boma),
        TeamModule::hit_team_no(boma),
        team,
        vt,
        rate,
        PostureModule::pos_x(boma),
    );
    if let Ok(mut f) = std::fs::OpenOptions::new().create(true).append(true).open(PATH) {
        let _ = f.write_all(line.as_bytes());
    }
}
