//! Private matched-peer Training rules inside the existing Arena scene.
//! Detailed network mode, station mask, report builders and Save stay native.
use super::*;
static ROUND: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
/// This match is Arena practice: it starts like Training, without entrances or READY/GO (TAIGA-1-US-169). Set by
/// init_rules once the Team Battle gate passes, cleared by the next init_rules and at the battle's end.
static QUICK_START: AtomicBool = AtomicBool::new(false);
// First entrance update marks the end of loading and logs operation 125 once.
static ENTERED_BATTLE: AtomicBool = AtomicBool::new(false);
const HEADS: [(usize,[u8;16]);8] = [
    (0x1785b90,[0xff,0x83,0x02,0xd1,0xfc,0x6f,0x04,0xa9,0xfa,0x67,0x05,0xa9,0xf8,0x5f,0x06,0xa9]),
    (0x1513970,[0xff,0x43,0x01,0xd1,0xf7,0x0b,0x00,0xf9,0xf6,0x57,0x02,0xa9,0xf4,0x4f,0x03,0xa9]),
    (0x1555eb0,[0xff,0x43,0x01,0xd1,0xf8,0x5f,0x01,0xa9,0xf6,0x57,0x02,0xa9,0xf4,0x4f,0x03,0xa9]),
    (0x1518820,[0xf7,0x0f,0x1c,0xf8,0xf6,0x57,0x01,0xa9,0xf4,0x4f,0x02,0xa9,0xfd,0x7b,0x03,0xa9]),
    // The entrance state's update (StateAppearanceProduction, TAIGA-1-US-169).
    (0x14f7230,[0xff,0x03,0x02,0xd1,0xfc,0x6f,0x02,0xa9,0xfa,0x67,0x03,0xa9,0xf8,0x5f,0x04,0xa9]),
    // The announcer's start calls (load_vc_narration_audiofiles, TAIGA-1-US-198). The same in 13.0.4 and 13.0.5.
    (0x156bb00,[0xff,0x43,0x01,0xd1,0xf7,0x0b,0x00,0xf9,0xf6,0x57,0x02,0xa9,0xf4,0x4f,0x03,0xa9]),
    // The ready panel's colors by ring order, and where its close calls that when everyone is on one color (TAIGA-1-US-199).
    (0x18961c0,[0xff,0xc3,0x00,0xd1,0xf4,0x4f,0x01,0xa9,0xfd,0x7b,0x02,0xa9,0xfd,0x83,0x00,0x91]),
    (0x1894770,[0x20,0x01,0x00,0x14,0xe0,0x03,0x13,0xaa,0x92,0x06,0x00,0x94,0x78,0x00,0x00,0x14]),
];
pub fn signatures_match()->bool {
    crate::training::arena_session::supported() && HEADS.iter().all(|(o,b)|(0..16).all(|i|unsafe {byte(base()+o+i)==b[i]}))
}
unsafe fn byte(p:usize)->u8 {core::ptr::read_volatile(p as *const u8)}
unsafe fn put8(p:usize,v:u8) {core::ptr::write_volatile(p as *mut u8,v);}
unsafe fn put32(p:usize,v:u32) {core::ptr::write_volatile(p as *mut u32,v);}
pub(super) fn enabled()->bool {false} // Never activate the full local Training runtime.
pub(super) fn round()->u32 {ROUND.load(Ordering::Relaxed)}
/// This match took the quick start (no entrances or READY/GO, TAIGA-1-US-169).
pub fn quick_start()->bool {QUICK_START.load(Ordering::Relaxed)}
fn observing()->bool {round()>0 && unsafe {word(base()+0x53050f0)==0x7010200}}
unsafe fn snapshot(op:u32) {
    let r=base()+0x52c51b0;
    record(op,0,[byte(r) as u64,byte(r+2) as u64,word(r+0x48) as u64,
        word(r+0x4c) as u64,byte(r+0x19) as u64,byte(r+0xe) as u64,
        crate::common::TRAINING_MENU_ADDR as usize as u64,word(base()+0x5314494) as u64]);
}
#[skyline::hook(offset=0x1785b90)]
unsafe fn init_rules(config:usize) {
    // Retire interrupted setup even if the next match falls back to ordinary rules.
    release_hooks();
    original!()(config);
    QUICK_START.store(false,Ordering::Relaxed);
    if word(base()+0x53050f0)!=0x7010200 {return;}
    snapshot(40);
    // One handshake answer per match, taken here and reused by the CPU setup (cpu::prepare), TAIGA-1-US-177.
    let peer=super::handshake::latch();
    let slots=base()+0x5308770;
    let valid=word(slots+0x30)==0 && word(slots+0x1c8+0x30)==0
        && (2..8).all(|i|word(slots+i*0x1c8+0x30)==3)
        && pointer(slots+0x40)>>56==0xc1;
    // Same gate as the CPUs (cpu::prepare): practice rules only in a Team Battle Arena (TAIGA-1-US-175).
    let format=super::cpu::room_format();
    // Both humans on the same team color, picked on the ready panel (TAIGA-1-US-199).
    let team=super::cpu::practice_team();
    record(48,0,[format.map_or(u64::MAX,|f|f as u64),valid as u64,peer as u64,
        word(slots+0x34) as u64,word(slots+0x1c8+0x34) as u64,team.is_some() as u64,byte(base()+0x52c51e8) as u64,0]);
    // Practice only when every console in the Arena answered the handshake; otherwise a vanilla match.
    if !valid || format!=Some(super::cpu::TEAM_BATTLE) || !peer || team.is_none() {return;}
    // Both consoles start this practice match from the same CPU rows: the agreed picks, each CPU from its owner
    // (TAIGA-1-US-184). Not on the fallback, which would drop a player's own pick.
    if super::handshake::latched_pick_agreed() { crate::training::arena::adopt_cpu_picks(super::handshake::latched_pick()); }
    let r=base()+0x52c51b0;
    if byte(r)!=0x14 {record(49,0,[byte(r) as u64,0,0,0,0,0,0,0]);return;}
    ENTERED_BATTLE.store(false,Ordering::Relaxed);
    // Take ownership before the first practice layout allocation.
    crate::training::doubles::practice_hooks(true);
    let round=ROUND.fetch_add(1,Ordering::Relaxed)+1;
    // Keep compact Arena 0x14, its factory choice, pause policy and network path.
    // Native zero-limit rules; clear the derived timer enable/display flags too.
    put32(r+0x48,0);put8(r+0xe,0);put8(r+0x10,0);
    // Team battle (0x71052c51e8): the game sets it when at least two teams are in use (0x71017ac9d0), and it counted before
    // the CPUs' slots are filled, with both humans on one team (TAIGA-1-US-199). The CPUs are the second team.
    put8(r+0x38,1);
    if round>=1 {
        put8(r+2,0); // native Time rules: respawns without a finite stock budget
        put32(r+0x4c,0);
    }
    // Start like Training (TAIGA-1-US-169, the user: no entrances, no GO, move at once). The game's own skip-entrance
    // byte (rule +0x13, 0x71052c51c3: init_rules sets it only for one other mode, and the match scene copies it to +0x73):
    // fighters appear standing. `appearance_update` then ends the entrance state on its first update, so the scene goes
    // straight to the battle (HUD in, clock on, ready-go) as it would after GO. Both are decided from these rules, the
    // same on both consoles.
    put8(r+0x13,1);
    QUICK_START.store(true,Ordering::Relaxed);
    NARRATION_LOGGED.store(false,Ordering::Relaxed);
    record(47,round,[round as u64,byte(r) as u64,byte(r+2) as u64,word(r+0x48) as u64,word(r+0x4c) as u64,byte(r+0x13) as u64,0,0]);
    snapshot(41);
    crate::training::arena::begin_match();
}
// C++ nontrivial return storage is in x8, rules in x1. A normal Rust
// replacement signature cannot forward this ABI. Inline preserves registers.
#[skyline::hook(offset=0x1513970,inline)]
unsafe fn make_controller(ctx:&mut InlineCtx) {
    if observing() {
        let rules=ctx.registers[1].x() as usize;
        record(42,0,[if rules==0 {u64::MAX}else{byte(rules) as u64},
            ctx.registers[8].x(),rules as u64,0,0,0,0,0]);
    }
}
#[skyline::hook(offset=0x1555eb0,inline)]
unsafe fn training_constructor(_ctx:&mut InlineCtx) {if observing(){snapshot(43);}}
/// The entrance state's update (StateAppearanceProduction, 0x71014f7230 in 13.0.5): 2 ends the state (event 4), and the
/// scene goes on to the battle. In Arena practice it ends on its first update (TAIGA-1-US-169); operation 125 records the
/// first one of a match with the sim frame and what the game's own update would have returned is not run.
#[skyline::hook(offset=0x14f7230)]
unsafe fn appearance_update(x0:u64,x1:u64,x2:u64,x3:u64)->u32 {
    if !QUICK_START.load(Ordering::Relaxed) {return original!()(x0,x1,x2,x3);}
    super::cpu::release_team_rule(); // the versus screen is gone (TAIGA-1-US-199)
    if !ENTERED_BATTLE.swap(true,Ordering::Relaxed) {record(125,0,[2,sim() as u64,0,0,0,0,0,0]);}
    2
}
static NARRATION_LOGGED: AtomicBool = AtomicBool::new(false);
/// The announcer's start calls (load_vc_narration_audiofiles, 0x710156bb00 in 13.0.4 and 13.0.5): it resets the narrator's
/// state, then queues READY and GO (with their delays) unless the match is Training (mode 0x11 with +6 clear), where it
/// stops there. In Arena practice it stops there too (TAIGA-1-US-198: the user still heard the GO the quick start had
/// taken off the screen): the same field writes as its early exit, and nothing queued. Operation 199 records the first
/// one of a match with the sim frame.
#[skyline::hook(offset=0x156bb00)]
unsafe fn narration_start(n:*mut u8) {
    if !QUICK_START.load(Ordering::Relaxed) {return original!()(n);}
    if !NARRATION_LOGGED.swap(true,Ordering::Relaxed) {record(199,0,[1,sim() as u64,0,0,0,0,0,0]);}
    core::ptr::write_unaligned(n.add(8) as *mut u16,1);
    core::ptr::write_unaligned(n.add(0x18) as *mut u64,0x1_0000_0001);
    let w28=core::ptr::read_unaligned(n.add(0x28) as *const u32);
    core::ptr::write_unaligned(n.add(0x20) as *mut u32,0);
    core::ptr::write_unaligned(n.add(0x24) as *mut u32,w28);
    *n.add(0xa)=0;
    *n.add(0x2c)=0;
    core::ptr::write_unaligned(n.add(0x2f) as *mut u16,0);
    core::ptr::write_unaligned(n.add(0x50) as *mut u64,0);
}
#[skyline::hook(offset=0x1518820,inline)]
unsafe fn end_battle(ctx:&mut InlineCtx) {
    QUICK_START.store(false,Ordering::Relaxed);
    crate::training::arena::finish_match();
    release_hooks();
    if observing(){
        let p=ctx.registers[1].x() as usize;
        record(44,0,[if p==0 {u64::MAX}else{byte(p) as u64},0,0,0,0,0,0,0]);
    }
}
pub(crate) fn release_hooks() {
    crate::training::doubles::practice_hooks(false);
}

// Disconnects can skip battle end. The lobby can still draw during setup.
pub(crate) fn check_scene(layout: &str) {
    if quick_start() && crate::common::coexist::is_active()
        && crate::training::doubles::hook_owner::scene_exit(
            layout, ENTERED_BATTLE.load(Ordering::Relaxed),
            unsafe { word(base()+0x53050f0) == 0x7010200 },
        )
    {
        release_hooks();
    }
}

/// The next `ring_order_colors` call comes from the ready panel closing with everyone on one color.
static ONE_COLOR: AtomicBool = AtomicBool::new(false);
/// When the ready panel of a Team Battle Arena closes, the game counts the colors in use (0x7101893958). With only one it
/// puts everyone back on the ring order's colors (first red, second blue), so two players who picked the same color were
/// split again on both consoles (TAIGA-1-US-199, seen on hardware by #91's run). This marks that call; the panel opening
/// makes the same call and must keep it.
#[skyline::hook(offset=0x1894774,inline)]
unsafe fn panel_closes_on_one_color(_ctx:&mut InlineCtx) {ONE_COLOR.store(true,Ordering::Relaxed);}
/// Gives the ring's players their colors by ring order. Skipped for that one call when the match can be practice, that is
/// when both consoles run the mod and agree: the players keep the color they both picked, and the panel goes on from the
/// same point as with two colors. Against a console without the mod the game's own split stays. Operation 200 records the
/// call: skipped, and the two colors before it.
#[skyline::hook(offset=0x18961c0)]
unsafe fn ring_order_colors(panel:u64) {
    if !ONE_COLOR.swap(false,Ordering::Relaxed) {return original!()(panel);}
    let keep=super::handshake::own_cpu_now().is_some() && super::cpu::room_format()==Some(super::cpu::TEAM_BATTLE);
    let slots=base()+0x5308770;
    record(200,0,[keep as u64,word(slots+0x34) as u64,word(slots+0x1c8+0x34) as u64,0,0,0,0,0]);
    if !keep {original!()(panel);}
}
pub fn install(){skyline::install_hooks!(init_rules,make_controller,training_constructor,end_battle,appearance_update,narration_start,panel_closes_on_one_color,ring_order_colors);}
