//! Narrow matched-peer Arena CPU experiment. Does not add a network station.
use super::*;
use std::sync::atomic::AtomicU32;

const ARENA: u32 = 0x07010200;
const SLOT: usize = 0x5308770;
const STRIDE: usize = 0x1c8;
static ACTIVE: AtomicBool = AtomicBool::new(false);
static PREPARING: AtomicBool = AtomicBool::new(false);
static SETUPS: AtomicU32 = AtomicU32::new(0);
/// The CPUs' team for this match, for `finalize`.
static CPU_TEAM: AtomicU32 = AtomicU32::new(1);
/// This match's human and CPU slots, one hex digit each, for `finalize`: human, human, CPU, CPU (TAIGA-1-US-287). A slot is
/// the player's station number in the room, so after other players left the humans can be in 0 and 2, or 0 and 3; the two
/// CPUs take the lowest free slots. One CPU did not change the 45 fps of TAIGA-1-US-172: the cost was the Arena draw code,
/// not the CPUs.
static SEATS: AtomicU32 = AtomicU32::new(0x3210);
pub(super) fn human_seats() -> [usize;2] { let s=seats(); [s[0],s[1]] }
fn seats() -> [usize;4] { let s=SEATS.load(Ordering::Relaxed); core::array::from_fn(|i|(s>>(i*4)&0xf) as usize) }
/// Arena practice runs only in a Team Battle Arena (TAIGA-1-US-175). The room's Format byte is the same on host and
/// guest before match setup (agent repo knowledge/arena-room-settings.md): 1 = 4-Player Smash, 2 = 3-Player Smash,
/// 3 = 1-on-1, 4 = Team Battle. Every other Arena, and Team Battle with three or four humans, stays vanilla.
pub(super) const TEAM_BATTLE: u8 = 4;
/// A match slot's team color (TAIGA-1-US-199): the player's pick on the ready panel, carried to both consoles in the room's
/// player record (+0x3c; 0x71016eb370 copies it here). The game's HUD and fighter setup take the team from it.
const SLOT_TEAM: usize = 0x34;
/// The two humans' team if they picked the same color, which is what asks for practice; None is a vanilla match. Read by
/// the rules step (training_init) and the CPU setup below, after both humans' slots are filled in.
pub(super) unsafe fn practice_team() -> Option<u32> {
    let h=humans()?;
    super::teams::practice_team(word(base()+SLOT+h[0]*STRIDE+SLOT_TEAM), word(base()+SLOT+h[1]*STRIDE+SLOT_TEAM))
}
/// The two humans' match slots, when they are the only ones in the match (teams::human_slots).
pub(super) unsafe fn humans() -> Option<[usize;2]> {
    super::teams::human_slots(core::array::from_fn(|i|word(base()+SLOT+i*STRIDE+0x30)))
}
/// The team rule (0x710530a9c0). With it on, the fighter setup gives each fighter its slot's team when at least two teams
/// are in use (0x71017ac9d0); off, its player number. The game turns it off as the ready panel closes with everyone on one
/// color (with two colors it stays on), which is why two red players came out red and blue (TAIGA-1-US-199, read on both
/// consoles). The versus screen takes its colors by it too, so it stays on until the fight begins.
const TEAM_RULE: usize = 0x530a9c0;
/// The game's own value while a practice match holds the rule on; NO_RULE when it doesn't.
static HELD_RULE: AtomicU32 = AtomicU32::new(NO_RULE);
const NO_RULE: u32 = u32::MAX;
/// The fight begins: the team rule goes back to the game's value, so the match report and the room see no change. A match
/// cut off while loading leaves it on, the lobby's own value in a Team Battle Arena.
pub(super) unsafe fn release_team_rule() {
    let rule=HELD_RULE.swap(NO_RULE,Ordering::Relaxed);
    if rule!=NO_RULE {put8(base()+TEAM_RULE,rule as u8);}
}
const ROOM_HOLDER: usize = 0x52c4c58;
const ROOM_FORMAT: usize = 0x9dc7;
const ROOM_MEMBERS: usize = 0xa000;
/// The current Arena room: *(*(*(main + 0x52c4c58) + 8) + 0x88); None without one.
unsafe fn room() -> Option<usize> {
    let holder = pointer(base()+ROOM_HOLDER);
    if holder==0 {return None;}
    let manager = pointer(holder+8);
    if manager==0 {return None;}
    let room = pointer(manager+0x88);
    if room==0 {None} else {Some(room)}
}
/// The room's Format.
pub(super) unsafe fn room_format() -> Option<u8> { room().map(|r|byte(r+ROOM_FORMAT)) }
/// The stations in the room, one bit each (TAIGA-1-US-287); 0 without a room. A player's bit number is its match slot.
pub(super) unsafe fn room_members() -> u32 { room().map_or(0,|r|word(r+ROOM_MEMBERS)) }

const EXPECTED: [(usize, [u8;16]); 5] = [
    (0x178e200, [0xfc,0x6f,0xba,0xa9,0xfa,0x67,0x01,0xa9,0xf8,0x5f,0x02,0xa9,0xf6,0x57,0x03,0xa9]),
    (0x1789230, [0xff,0x03,0x02,0xd1,0xfc,0x6f,0x02,0xa9,0xfa,0x67,0x03,0xa9,0xf8,0x5f,0x04,0xa9]),
    (0x3adef0, [0x68,0x16,0x40,0xf9,0x88,0x00,0x00,0xb5,0xc9,0x02,0x40,0xf9,0xe8,0x03,0x15,0xaa]),
    (0x3adf9c, [0x68,0x16,0x40,0xf9,0x88,0x00,0x00,0xb5,0xe9,0x02,0x40,0xf9,0xe8,0x03,0x16,0xaa]),
    (0x3ae034, [0x68,0x16,0x40,0xf9,0x88,0x00,0x00,0xb5,0xc9,0x02,0x40,0xf9,0xe8,0x03,0x15,0xaa]),
];
pub fn signatures_match() -> bool {
    EXPECTED.iter().all(|(offset, bytes)| (0..16).all(|i| unsafe {
        core::ptr::read_volatile((base()+offset+i) as *const u8)==bytes[i]
    }))
}
unsafe fn byte(a:usize)->u8 { core::ptr::read_volatile(a as *const u8) }
unsafe fn put32(a:usize,v:u32) { core::ptr::write_volatile(a as *mut u32,v); }
unsafe fn put8(a:usize,v:u8) { core::ptr::write_volatile(a as *mut u8,v); }
fn note(op:u32, slot:u32, values:[u64;8]) {
    unsafe { let mut e=event(op,slot,CALL.fetch_add(1,Ordering::Relaxed),0); e.values=values; push(e); }
}

#[skyline::hook(offset=0x178e200)]
unsafe fn prepare() {
    if word(base()+0x53050f0)==ARENA {
        let ordinal=SETUPS.fetch_add(1,Ordering::Relaxed);
        let mut kinds=[0u64;8];
        for i in 0..8 { kinds[i]=word(base()+SLOT+i*STRIDE+0x30) as u64; }
        note(10,ordinal,kinds);
        let seated=humans();
        let h=seated.unwrap_or([0,1]);
        let hash=pointer(base()+SLOT+h[0]*STRIDE+0x40) as u64;
        // Two humans already assigned, every other slot unused, a resolved character.
        // No lobby, spectator-only, four-human, Quickplay or Training activation.
        let format=room_format();
        let humans=seated.is_some() && (h==[0,1] || super::handshake::peer_any_slots())
            && hash>>56==0xc1 && hash&0xffffffffff!=0;
        // Two humans in a Team Battle Arena: the CPUs make it the 2v2 the format expects. Both consoles must run the
        // mod (TAIGA-1-US-177): the handshake's answer as latched by this match's rules setup (training_init).
        let peer=super::handshake::latched();
        // Both humans on the same team color (TAIGA-1-US-199); on different colors it's an ordinary 1v1.
        let team=practice_team();
        let valid=humans && format==Some(TEAM_BATTLE) && peer && team.is_some();
        let cpus=super::teams::cpu_team(team.unwrap_or(0));
        CPU_TEAM.store(cpus,Ordering::Relaxed);
        note(15,ordinal,[format.map_or(u64::MAX,|f|f as u64),humans as u64,valid as u64,peer as u64,
            word(base()+SLOT+h[0]*STRIDE+SLOT_TEAM) as u64,word(base()+SLOT+h[1]*STRIDE+SLOT_TEAM) as u64,cpus as u64,byte(base()+TEAM_RULE) as u64]);
        ACTIVE.store(false,Ordering::Relaxed);
        // The mod menu's CPU picks as both consoles agreed them (handshake, TAIGA-1-US-183); fighter 0 = Same as P1.
        let pick=super::handshake::latched_pick();
        if valid {
            let src=base()+SLOT+h[0]*STRIDE;
            let c=super::teams::cpu_slots(h);
            SEATS.store((h[0]|h[1]<<4|c[0]<<8|c[1]<<12) as u32,Ordering::Relaxed);
            for (n,slot) in c.iter().copied().enumerate() {
            let dst=base()+SLOT+slot*STRIDE;
            // Copy only the inline fighter selection/rule portion, not station,
            // account, name, controller, or owning pointer records. The native
            // empty slot's station byte and separate controller record stay intact.
            for i in 0x28..0x60 { put8(dst+i,byte(src+i)); }
            put32(dst+0x28,(slot+1) as u32); // native one-based slot index
            put32(dst+0x30,1); // CPU kind
            put32(dst+SLOT_TEAM,cpus); // both CPUs on one team, never the humans' (TAIGA-1-US-199)
            put8(dst+0x48,(byte(src+0x48)+n as u8+1)%8);
            // The CPU's select level (TAIGA-1-US-214; was always 1): its console's CPU panel, Lv. 3 if never chosen.
            put8(dst+0x49,crate::training::arena::pick_level(pick[n*2+1]));
            let (fighter,costume)=(pick[n*2] as usize,pick[n*2+1]);
            if let Some(name)=fighter.checked_sub(1).and_then(|i|training_mod_consts::ARENA_CPU_FIGHTERS.get(i)) {
                // The two ui_chara hashes (40 bits each; the upper bytes are the game's tag, kept) and the costume.
                let ui=smash::hash40(&format!("ui_chara_{}",name));
                for at in [0x38,0x40] {
                    let old=core::ptr::read_volatile((dst+at) as *const u64);
                    core::ptr::write_volatile((dst+at) as *mut u64,(old&!0xff_ffff_ffffu64)|(ui&0xff_ffff_ffff));
                }
                put8(dst+0x48,costume&7);
            }
            ACTIVE.store(true,Ordering::Relaxed);
            note(11,slot as u32,[pointer(dst+0x40) as u64,1,byte(dst+0x48) as u64,byte(dst) as u64,
                u32::from_le_bytes(pick) as u64,0,0,0]);
            }
        }
    }
    PREPARING.store(true,Ordering::Relaxed);
    // A practice match is a real team match: the rule is on from here until the fight begins (release_team_rule).
    HELD_RULE.store(NO_RULE,Ordering::Relaxed);
    if word(base()+0x53050f0)==ARENA && ACTIVE.load(Ordering::Relaxed) {
        HELD_RULE.store(byte(base()+TEAM_RULE) as u32,Ordering::Relaxed);
        put8(base()+TEAM_RULE,1);
    }
    original!()();
    PREPARING.store(false,Ordering::Relaxed);
    if word(base()+0x53050f0)==ARENA {
        let mut kinds=[0u64;8];
        for i in 0..8 { kinds[i]=byte(base()+0x52c5730+i*0x260+10) as u64; }
        note(12,0,kinds);
    }
}

/// Puts this match's fighter records in the order of a plain two-player room: the players at 0 and 1, the CPUs at 2 and 3
/// (TAIGA-1-US-287). The battle scene makes fighter entry N from record N (0x71014d91a0), so with the players in slots 0
/// and 3 the guest was entry 3 and a CPU entry 1, and the whole mod expects the players at 0 and 1. The records are plain
/// memory: the game copies all eight with one memcpy. Run right after the game filled them and before it loads fighters
/// from them. `+0x14` and `+0xa7` are the record's own number; `+0xc`, the player order the game reads inputs by, moves
/// along (the host 0, the guest 1, the CPUs 2 and 3).
unsafe fn seat_players_first(seats:[usize;4]) {
    const SIZE: usize = 0x260;
    let at=base()+0x52c5730;
    let mut old=[0u8;SIZE*8];
    core::ptr::copy_nonoverlapping(at as *const u8,old.as_mut_ptr(),SIZE*8);
    let rest=(0..8usize).filter(|s|!seats.contains(s));
    for (n,from) in seats.iter().copied().chain(rest).enumerate() {
        let p=at+n*SIZE;
        core::ptr::copy_nonoverlapping(old.as_ptr().add(from*SIZE),p as *mut u8,SIZE);
        put32(p+0x14,n as u32);
        put8(p+0xa7,n as u8);
        if n<4 {note(21,n as u32,[from as u64,byte(p+10) as u64,byte(p+8) as u64,word(p+0xc) as u64,word(p+0x10) as u64,
            word(p+0x1c) as u64,word(p+0x24) as u64,0]);}
    }
}

#[skyline::hook(offset=0x1789230)]
unsafe fn finalize() {
    let [h0,h1,c0,c1]=seats();
    let info=|slot:usize|base()+0x52c5730+slot*0x260;
    let eligible=PREPARING.load(Ordering::Relaxed) && ACTIVE.load(Ordering::Relaxed)
        && word(base()+0x53050f0)==ARENA
        && [c0,c1].iter().all(|s|byte(info(*s)+10)==1)
        && byte(info(h0)+10)==0 && byte(info(h1)+10)==0
        && word(base()+0x5314494)==1<<h0|1<<h1;
    original!()();
    if eligible {
        for (n,slot) in [h0,h1].iter().copied().enumerate() {
            let p=info(slot);
            note(13,slot as u32,[word(p+0xc) as u64,word(p+0x10) as u64,word(p+0x14) as u64,word(p+0x1c) as u64,
                word(p+0x24) as u64,n as u64,word(base()+0x5314494) as u64,SEATS.load(Ordering::Relaxed) as u64]);
        }
        for (n,slot) in [c0,c1].iter().copied().enumerate() {
        let entry=n as u32+2;
        let p=info(slot);
        let after=byte(p+10);
        // Arena's mask rejects slots 2/3. Keep the network mask unchanged and
        // give this local CPU its own fighter index, no controller selector.
        put8(p+10,1);
        put32(p+0xc,entry);
        put32(p+0x10,entry+1);
        put32(p+0x14,entry);
        put32(p+0x1c,u32::MAX);
        put32(p+0x24,CPU_TEAM.load(Ordering::Relaxed)); // the team, as the game's own setup has it in a team battle
        note(14,slot as u32,[1,after as u64,word(base()+0x5314494) as u64,
            byte(p+10) as u64,word(p+0xc) as u64,word(p+0x1c) as u64,0,0]);
        }
        if [h0,h1,c0,c1]!=[0,1,2,3] {seat_players_first([h0,h1,c0,c1]);}
    }
}

extern "C" {
    #[link_name="_ZN3app8lua_bind24WorkModule__get_int_implEPNS_26BattleObjectModuleAccessorEi"]
    fn entry(accessor:usize,id:i32)->i32;
    #[link_name="_ZN3app8lua_bind30StatusModule__status_kind_implEPNS_26BattleObjectModuleAccessorE"]
    fn status(accessor:usize)->i32;
    #[link_name="_ZN3app8lua_bind25PostureModule__pos_x_implEPNS_26BattleObjectModuleAccessorE"]
    fn x(accessor:usize)->f32;
    #[link_name="_ZN3app8lua_bind25PostureModule__pos_y_implEPNS_26BattleObjectModuleAccessorE"]
    fn y(accessor:usize)->f32;
    #[link_name="_ZN3app8lua_bind25DamageModule__damage_implEPNS_26BattleObjectModuleAccessorEi"]
    fn damage(accessor:usize,index:i32)->f32;
    #[link_name="_ZN3app8lua_bind22PostureModule__lr_implEPNS_26BattleObjectModuleAccessorE"]
    fn lr(accessor:usize)->f32;
    #[link_name="_ZN3app8lua_bind24MotionModule__frame_implEPNS_26BattleObjectModuleAccessorE"]
    fn motion(accessor:usize)->f32;
}
unsafe fn observe(ctx:&InlineCtx,site:u32) {
    if !ACTIVE.load(Ordering::Relaxed) || word(base()+0x53050f0)!=ARENA {return;}
    let object=ctx.registers[19].x() as usize;
    if object==0 || word(object+8)>>28!=0 {return;}
    let accessor=pointer(object+0x20);
    if accessor==0 {return;}
    let slot=entry(accessor,0x10000000);
    if !(0..4).contains(&slot) {return;}
    if site==0 {
        crate::training::arena::practice_tick(&mut *(accessor as *mut smash::app::BattleObjectModuleAccessor));
    }
    let frame=word(base()+0x52c5184);
    if frame%10!=0 {return;}
    const INIT:AtomicU32=AtomicU32::new(u32::MAX);
    static LAST:[AtomicU32;12]=[INIT;12];
    if LAST[slot as usize*3+site as usize].swap(frame,Ordering::Relaxed)==frame {return;}
    let mut e=event(20,slot as u32,CALL.fetch_add(1,Ordering::Relaxed),0);
    e.callback=site;
    e.values=[word(object+0xc) as u64,status(accessor) as u64,x(accessor).to_bits() as u64,
        y(accessor).to_bits() as u64,damage(accessor,0).to_bits() as u64,
        lr(accessor).to_bits() as u64,motion(accessor).to_bits() as u64,word(object+8) as u64];
    push(e);
}
#[skyline::hook(offset=0x3adef0,inline)]
unsafe fn phase_a(ctx:&mut InlineCtx) {observe(ctx,0);}
#[skyline::hook(offset=0x3adf9c,inline)]
unsafe fn phase_b(ctx:&mut InlineCtx) {observe(ctx,1);}
#[skyline::hook(offset=0x3ae034,inline)]
unsafe fn phase_c(ctx:&mut InlineCtx) {observe(ctx,2);}
pub fn install() { crate::training::arena_native_menu::install(); crate::training::arena_pause::install(); crate::training::arena_session::install(); skyline::install_hooks!(prepare,finalize,phase_a,phase_b,phase_c); }

pub fn active()->bool { ACTIVE.load(Ordering::Relaxed) && unsafe {word(base()+0x53050f0)==ARENA} }
