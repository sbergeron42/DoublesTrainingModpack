//! Shared Training exit through Arena's existing quit/wait controller path.
use core::sync::atomic::{AtomicBool,AtomicU64,Ordering};
use skyline::hooks::{getRegionAddress,Region};
static EXIT:AtomicBool=AtomicBool::new(false);
static ISSUED:AtomicBool=AtomicBool::new(false);
static RETURNED:AtomicBool=AtomicBool::new(false);
static LAST:AtomicU64=AtomicU64::new(u64::MAX);
fn base()->usize{unsafe{getRegionAddress(Region::Text) as usize}}
unsafe fn byte(p:usize)->u8{core::ptr::read_volatile(p as *const u8)}
unsafe fn pointer(p:usize)->usize{core::ptr::read_volatile(p as *const usize)}
unsafe fn put8(p:usize,v:u8){core::ptr::write_volatile(p as *mut u8,v)}
unsafe fn putptr(p:usize,v:usize){core::ptr::write_volatile(p as *mut usize,v)}
pub fn begin(){RETURNED.store(false,Ordering::Relaxed);EXIT.store(false,Ordering::Relaxed);ISSUED.store(false,Ordering::Relaxed);LAST.store(u64::MAX,Ordering::Relaxed);}
pub fn request_exit(){EXIT.store(true,Ordering::Relaxed);super::arena_pause::set(false);}
#[skyline::hook(offset=0x1561ef0)]
unsafe fn update(controller:usize){
 original!()(controller);
 if !super::arena::active()||pointer(controller)!=base()+0x506fde8{return;}
 let rules=pointer(controller+0x10);if rules==0||byte(rules)!=0x14{return;}
 let network_root=pointer(base()+0x52c4d08);
 let network=if network_root==0{0}else{pointer(network_root+8)};
 if EXIT.load(Ordering::Relaxed)&&!ISSUED.load(Ordering::Relaxed)&&network!=0&&byte(controller+0x163)!=0 {
  // Same fields and next callback as native Arena's confirmed Quit branch
  // (1562df0 -> 1563270). The callback waits for native network completion.
  put8(controller+0x175,1);put8(controller+0x176,0);
  putptr(controller+0x1e0,base()+0x1563270);putptr(controller+0x1e8,0);
  ISSUED.store(true,Ordering::Relaxed);
  crate::arena_probe::record(80,0,[byte(rules) as u64,byte(network+0x62) as u64,byte(network+0x63) as u64,1,0,0,0,0]);
  let quit:unsafe extern "C" fn(usize,u8)=core::mem::transmute(base()+0x16ce7c0);quit(network,1);
 }
 if EXIT.load(Ordering::Relaxed){
  let state=byte(controller+0x163) as u64|((byte(controller+0x175) as u64)<<8)|((if network==0{255}else{byte(network+0x62)} as u64)<<16)|((if network==0{255}else{byte(network+0x63)} as u64)<<24);
  if LAST.swap(state,Ordering::Relaxed)!=state {crate::arena_probe::record(81,0,[state,(pointer(controller+0x1e0)-base()) as u64,ISSUED.load(Ordering::Relaxed) as u64,0,0,0,0,0]);}
 }
}
// This native call-site selects the Arena room's return parameter. A pause
// controller quit (reason 5) chooses spectator return (2), which leaves the
// ring active. An agreed Training exit completes the round without ranks (4).
// Only the scene parameter changes: native finalizers and report data stay intact.
#[skyline::hook(offset=0x2374ca4,inline)]
unsafe fn room_return(ctx:&mut skyline::hooks::InlineCtx){
 // Includes interrupted setup and returns without an agreed Quit.
 crate::arena_probe::release_hooks();
 if EXIT.load(Ordering::Relaxed)&&ISSUED.load(Ordering::Relaxed)&&ctx.registers[10].w()==2&&!RETURNED.swap(true,Ordering::Relaxed){
  ctx.registers[10].set_w(4);
  crate::arena_probe::record(82,0,[2,4,0,0,0,0,0,0]);
 }
}
const SIGNATURES:[(usize,[u8;16]);4]=[
 (0x2374ca4,[0x5e,0x00,0x00,0x14,0xea,0x03,0x00,0x32,0x5c,0x00,0x00,0x14,0xea,0x03,0x1f,0x2a]),
 (0x1561ef0,[0xf3,0x0f,0x1e,0xf8,0xfd,0x7b,0x01,0xa9,0xfd,0x43,0x00,0x91,0x08,0x8c,0x45,0x39]),
 (0x16ce7c0,[0xff,0xc3,0x02,0xd1,0xef,0x3b,0x01,0x6d,0xed,0x33,0x02,0x6d,0xeb,0x2b,0x03,0x6d]),
 (0x1563270,[0xf3,0x0f,0x1e,0xf8,0xfd,0x7b,0x01,0xa9,0xfd,0x43,0x00,0x91,0x08,0xeb,0x01,0xb0])];
pub fn supported()->bool{SIGNATURES.iter().all(|(o,s)|s.iter().enumerate().all(|(i,v)|unsafe{byte(base()+o+i)==*v}))}
pub fn install(){if supported(){skyline::install_hooks!(update,room_return);}}
