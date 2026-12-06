//! Private matched-peer Training rules inside the existing Arena scene.
//! Detailed network mode, station mask, report builders and Save stay native.
use super::*;
static ROUND: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
const HEADS: [(usize,[u8;16]);4] = [
    (0x1785b90,[0xff,0x83,0x02,0xd1,0xfc,0x6f,0x04,0xa9,0xfa,0x67,0x05,0xa9,0xf8,0x5f,0x06,0xa9]),
    (0x1513970,[0xff,0x43,0x01,0xd1,0xf7,0x0b,0x00,0xf9,0xf6,0x57,0x02,0xa9,0xf4,0x4f,0x03,0xa9]),
    (0x1555eb0,[0xff,0x43,0x01,0xd1,0xf8,0x5f,0x01,0xa9,0xf6,0x57,0x02,0xa9,0xf4,0x4f,0x03,0xa9]),
    (0x1518820,[0xf7,0x0f,0x1c,0xf8,0xf6,0x57,0x01,0xa9,0xf4,0x4f,0x02,0xa9,0xfd,0x7b,0x03,0xa9]),
];
pub fn signatures_match()->bool {
    crate::training::arena_session::supported() && HEADS.iter().all(|(o,b)|(0..16).all(|i|unsafe {byte(base()+o+i)==b[i]}))
}
unsafe fn byte(p:usize)->u8 {core::ptr::read_volatile(p as *const u8)}
unsafe fn put8(p:usize,v:u8) {core::ptr::write_volatile(p as *mut u8,v);}
unsafe fn put32(p:usize,v:u32) {core::ptr::write_volatile(p as *mut u32,v);}
pub(super) fn enabled()->bool {false} // Never activate the full local Training runtime.
pub(super) fn round()->u32 {ROUND.load(Ordering::Relaxed)}
fn observing()->bool {round()>0 && unsafe {word(base()+0x53050f0)==0x7010200}}
unsafe fn snapshot(op:u32) {
    let r=base()+0x52c51b0;
    record(op,0,[byte(r) as u64,byte(r+2) as u64,word(r+0x48) as u64,
        word(r+0x4c) as u64,byte(r+0x19) as u64,byte(r+0xe) as u64,
        crate::common::TRAINING_MENU_ADDR as usize as u64,word(base()+0x5314494) as u64]);
}
#[skyline::hook(offset=0x1785b90)]
unsafe fn init_rules(config:usize) {
    original!()(config);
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
    record(48,0,[format.map_or(u64::MAX,|f|f as u64),valid as u64,peer as u64,0,0,0,0,0]);
    // Practice only when every console in the Arena answered the handshake; otherwise a vanilla match.
    if !valid || format!=Some(super::cpu::TEAM_BATTLE) || !peer {return;}
    let r=base()+0x52c51b0;
    if byte(r)!=0x14 {record(49,0,[byte(r) as u64,0,0,0,0,0,0,0]);return;}
    let round=ROUND.fetch_add(1,Ordering::Relaxed)+1;
    // Keep compact Arena 0x14, its factory choice, pause policy and network path.
    // Native zero-limit rules; clear the derived timer enable/display flags too.
    put32(r+0x48,0);put8(r+0xe,0);put8(r+0x10,0);
    if round>=1 {
        put8(r+2,0); // native Time rules: respawns without a finite stock budget
        put32(r+0x4c,0);
    }
    record(47,round,[round as u64,byte(r) as u64,byte(r+2) as u64,word(r+0x48) as u64,word(r+0x4c) as u64,0,0,0]);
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
#[skyline::hook(offset=0x1518820,inline)]
unsafe fn end_battle(ctx:&mut InlineCtx) {
    crate::training::arena::finish_match();
    if observing(){
        let p=ctx.registers[1].x() as usize;
        record(44,0,[if p==0 {u64::MAX}else{byte(p) as u64},0,0,0,0,0,0,0]);
    }
}
pub fn install(){skyline::install_hooks!(init_rules,make_controller,training_constructor,end_battle);}
