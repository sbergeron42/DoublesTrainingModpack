//! Arena control clock: consume only complete native synchronized input frames.
//! Native Arena controller, station mask, reports and watchdog remain untouched.
use core::sync::atomic::{AtomicBool,AtomicU32,Ordering};
use skyline::hooks::{getRegionAddress,Region,InlineCtx};
static RAW_LAST:[core::sync::atomic::AtomicU64;2]=[core::sync::atomic::AtomicU64::new(0),core::sync::atomic::AtomicU64::new(0)];
static CALLS:AtomicU32=AtomicU32::new(0);
static RETURNS:AtomicU32=AtomicU32::new(0);
static MAPPINGS:AtomicU32=AtomicU32::new(0);
pub fn mapping_trace(){MAPPINGS.fetch_add(1,Ordering::Relaxed);}
pub fn trace()->[u64;4]{[CALLS.load(Ordering::Relaxed) as u64,RETURNS.load(Ordering::Relaxed) as u64,MAPPINGS.load(Ordering::Relaxed) as u64,CLOCK.load(Ordering::Relaxed) as u64]}
static PAUSED:AtomicBool=AtomicBool::new(false);
static CLOCK:AtomicU32=AtomicU32::new(0);
static LAST:AtomicU32=AtomicU32::new(u32::MAX);
fn base()->usize{unsafe{getRegionAddress(Region::Text) as usize}}
unsafe fn word(offset:usize)->u32{core::ptr::read_volatile((base()+offset) as *const u32)}
pub fn begin(){for v in &RAW_LAST{v.store(0,Ordering::Relaxed);}set(false);CLOCK.store(0,Ordering::Relaxed);LAST.store(u32::MAX,Ordering::Relaxed);}
pub fn set(value:bool){
 let old=PAUSED.swap(value,Ordering::Relaxed);
 if old&&!value {unsafe{let p=(base()+0x52b92ec) as *mut u32;core::ptr::write_volatile(p,core::ptr::read_volatile(p)&!4);}}
}
pub fn finish(){let owned=PAUSED.load(Ordering::Relaxed);set(false);if owned {unsafe{reconcile();}}}
fn symbol(raw:u32)->u8{((raw>>10)&1) as u8|(((raw>>12)&1)<<1) as u8|(((raw>>13)&1)<<2) as u8|(((raw>>14)&1)<<3) as u8}
#[skyline::hook(offset=0x17547f0)]
unsafe fn consume(manager:usize)->u64{
 CALLS.fetch_add(1,Ordering::Relaxed);
 let ok=original!()(manager);
 let returned=RETURNS.fetch_add(1,Ordering::Relaxed)+1;
 if super::arena::active()&&returned%120==0 {crate::arena_probe::record(105,0,[returned as u64,ok,core::ptr::read_volatile((manager+0xd) as *const u8) as u64,core::ptr::read_volatile((manager+776) as *const u64),core::ptr::read_volatile((manager+848) as *const u64),word(0x52b92e8) as u64,word(0x52b92ec) as u64,CLOCK.load(Ordering::Relaxed) as u64]);}
 if ok!=0&&super::arena::active(){
  let mask=core::ptr::read_volatile((manager+0xd) as *const u8);
  // One channel per match slot: 0 and 1 in a plain two-player room, but 0 and 3 after two other players left
  // (TAIGA-1-US-287). The fighters are entries 0 and 1 there too, so this frame's copy is handed over as 0 and 1.
  let seats=crate::arena_probe::human_slots();
  if mask==1u8<<seats[0]|1u8<<seats[1] {
   let tick=CLOCK.fetch_add(1,Ordering::Relaxed)+1;
   let mut words=[0u32;2];let mut raw=[0u64;2];
   let channel=|i:usize|(manager+0x2b8+i*8) as *mut u64;
   for i in 0..2 {raw[i]=core::ptr::read_volatile(channel(seats[i]));}
   if seats!=[0,1] {
    for s in &seats {core::ptr::write_volatile(channel(*s),0);}
    for i in 0..2 {core::ptr::write_volatile(channel(i),raw[i]);}
   }
   for i in 0..2 {
    let cell=channel(i);
    words[i]=super::arena_wire::frame_payload(raw[i]);
    let gameplay=super::arena_wire::gameplay_input(raw[i]);
    // Consume only the synchronized output copy, after the native queue pop.
    // Never modify the packet/history queue or feed payload sticks to fighters.
    if gameplay!=raw[i]{core::ptr::write_volatile(cell,gameplay);}
    if RAW_LAST[i].swap(raw[i],Ordering::Relaxed)!=raw[i]&&words[i]!=0{crate::arena_probe::record(95,i as u32,[tick as u64,raw[i],gameplay,words[i] as u64,0,0,0,0]);}
   }
   super::arena_menu::network_tick(words,tick);
   if tick%60==0 {crate::arena_probe::record(76,0,[tick as u64,word(0x52b92e8) as u64,word(0x52b92ec) as u64,mask as u64,raw[0],raw[1],PAUSED.load(Ordering::Relaxed) as u64,0]);}
  }
 }
 ok
}
/// This console's own pad for the network: the sender asks for each match slot its station owns, but the pad is registered
/// at the fighter's entry, which in a room with a gap isn't the slot (TAIGA-1-US-287): slot 3's player is entry 1.
#[skyline::hook(offset=0x1755160)]
unsafe fn local_pad(manager:usize,out:*mut u64,slot:i32)->u64{
 let entry=if super::arena::active(){
  crate::arena_probe::human_slots().iter().position(|s|*s as i32==slot).map_or(slot,|i|i as i32)
 }else{slot};
 original!()(manager,out,entry)
}
#[skyline::hook(offset=0x555da0)]
unsafe fn reconcile(){
 if super::arena::active()&&PAUSED.load(Ordering::Relaxed){let p=(base()+0x52b92ec) as *mut u32;core::ptr::write_volatile(p,core::ptr::read_volatile(p)|4);}
 original!()();
 if super::arena::active(){let flags=word(0x52b92e8);if LAST.swap(flags,Ordering::Relaxed)!=flags {crate::arena_probe::record(77,0,[CLOCK.load(Ordering::Relaxed) as u64,flags as u64,word(0x52b92ec) as u64,PAUSED.load(Ordering::Relaxed) as u64,0,0,0,0]);}}
}

// Observe the native packet comparison without changing its result or failure path.
#[skyline::hook(offset=0x16cf304,inline)]
unsafe fn mismatch(ctx:&mut InlineCtx){
 if !super::arena::active(){return;}
 let state=ctx.registers[0].x() as usize;
 let packet=ctx.registers[2].x() as usize;
 let other=ctx.registers[11].x() as usize;
 crate::arena_probe::record(107,ctx.registers[1].x() as u32,[
  CLOCK.load(Ordering::Relaxed) as u64,
  core::ptr::read_unaligned(packet as *const u16) as u64,
  ctx.registers[8].x(),ctx.registers[9].x(),
  core::ptr::read_volatile((packet+5) as *const u8) as u64,
  core::ptr::read_volatile((other+5) as *const u8) as u64,
  core::ptr::read_volatile((state+95) as *const u8) as u64,
  super::arena_menu::display_view() as u64]);
}
#[skyline::hook(offset=0x16cd550,inline)]
unsafe fn network_clear(ctx:&mut InlineCtx){
 if !super::arena::active(){return;}
 let state=ctx.registers[19].x() as usize;
 crate::arena_probe::record(108,0,[CLOCK.load(Ordering::Relaxed) as u64,
  core::ptr::read_volatile((state+54) as *const u8) as u64,
  core::ptr::read_volatile((state+94) as *const u8) as u64,
  core::ptr::read_volatile((state+95) as *const u8) as u64,
  core::ptr::read_volatile((state+98) as *const u8) as u64,0,0,0]);
}

pub fn install(){
 let signatures:[(usize,[u8;16]);5]=[
 (0x1755160,[0x5f,0x04,0x00,0x31,0x40,0x02,0x00,0x54,0x49,0x7c,0x40,0x93,0xe8,0x03,0x01,0xaa]),
 (0x16cf304,[8, 124, 65, 57, 8, 1, 0, 50, 8, 124, 1, 57, 192, 3, 95, 214]),
 (0x16cd550,[31, 209, 0, 120, 104, 50, 64, 185, 31, 5, 0, 113, 33, 2, 0, 84]),

 (0x17547f0,[0x08,0x34,0x40,0x39,0x68,0x00,0x00,0x36,0x09,0x84,0x41,0xf9,0xc9,0x04,0x00,0xb4]),
 (0x555da0,[0xf3,0x0f,0x1e,0xf8,0xfd,0x7b,0x01,0xa9,0xfd,0x43,0x00,0x91,0x33,0x6b,0x02,0x90])];
 if signatures.iter().all(|(o,s)|s.iter().enumerate().all(|(i,v)|unsafe{core::ptr::read_volatile((base()+o+i) as *const u8)==*v})) {skyline::install_hooks!(consume,local_pad,reconcile,mismatch,network_clear);}
}
