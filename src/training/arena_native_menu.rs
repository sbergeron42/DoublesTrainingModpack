//! Native Training UI in Arena's UI lifecycle. Local UI never applies gameplay.
use core::sync::atomic::{AtomicBool,AtomicU32,AtomicUsize,Ordering};
use skyline::hooks::{getRegionAddress,Region,InlineCtx};
use skyline::nn::ui2d::{Pane,PaneNode,TextBox};
use smash::{app::{BattleObjectModuleAccessor,lua_bind::*},ui2d::SmashPane};
use crate::common::text_box::SmashTextBox;
use super::arena_wire::{native_slot,native_valid};
use smash::lib::lua_const::*;
const EMPTY:AtomicU32=AtomicU32::new(u32::MAX);
static STARTED:AtomicBool=AtomicBool::new(false);
static OPEN:AtomicBool=AtomicBool::new(false);
static INTERNAL:AtomicBool=AtomicBool::new(false);
static EXIT_SENT:AtomicBool=AtomicBool::new(false);
static MENU:AtomicUsize=AtomicUsize::new(0);
static ITEM_VIEW:AtomicU32=AtomicU32::new(0);
static LIMIT_VIEW:[AtomicU32;3]=[EMPTY;3];
static INPUT:training_mod_sync::RwLock<super::arena_wire::MenuButtons>=training_mod_sync::RwLock::new(super::arena_wire::MenuButtons::new());
static INPUT_CONTROLLER:AtomicUsize=AtomicUsize::new(0);
static INPUT_MASK:AtomicU32=AtomicU32::new(0);
static INPUT_FRAME:AtomicU32=AtomicU32::new(0);
static INPUT_LAST:AtomicU32=AtomicU32::new(u32::MAX);
static HUMAN:[AtomicUsize;2]=[AtomicUsize::new(0),AtomicUsize::new(0)];
static PAD:AtomicU32=AtomicU32::new(0);
static LAST:AtomicU32=AtomicU32::new(u32::MAX);
static STOCK:AtomicBool=AtomicBool::new(false);
static NAV:AtomicU32=AtomicU32::new(0);
static VIEW:AtomicU32=AtomicU32::new(u32::MAX);
static NAV_LAST:AtomicU32=AtomicU32::new(u32::MAX);
pub fn navigation(){NAV.store(20,Ordering::Relaxed);NAV_LAST.store(u32::MAX,Ordering::Relaxed);}
pub fn shared_view(v:u16){NAV.store(0,Ordering::Relaxed);VIEW.store(v as u32,Ordering::Relaxed);}
// Shared rows by slot (ROWS): CPU damage, fixed damage, CPU behavior, P1 damage, No. of CPUs, Invincibility display,
// CPU Shuffling, Stale Moves (TAIGA-1-US-182). Start values: arena_wire::NATIVE_DEFAULTS.
const SLOTS:usize=14;
static DRAFT:[AtomicU32;SLOTS]=[EMPTY;SLOTS];
const ZERO:AtomicU32=AtomicU32::new(0);
static VALUE:[AtomicU32;SLOTS]=[ZERO;SLOTS];
static REV:[AtomicU32;SLOTS]=[ZERO;SLOTS];
static SHUFFLE:[AtomicU32;4]=[EMPTY;4];
/// No. of CPUs (TAIGA-1-US-182): with 1, CPU 2 (entry 3) is parked; with 3 (shown as 1, TAIGA-1-US-196) CPU 1 (entry 2) is: in the game's STANDBY status (hidden, out of play,
/// as a Pokemon Trainer's benched Pokemon), its AI, mash and menu adapters skipped. Applied on its first simulation
/// callback after the agreed value changes, the same frame on both consoles; 2 brings it back where it was parked.
/// Each CPU's position (x, y) and facing when parked, as f32 bits. One set each: switching the single CPU parks one and
/// brings the other back in the same frame.
static PARK_POS:[[AtomicU32;3];2]=[[ZERO;3],[ZERO;3]];
static PARKED:[AtomicBool;4]=[AtomicBool::new(false),AtomicBool::new(false),AtomicBool::new(false),AtomicBool::new(false)];
pub fn parked(entry:usize)->bool{entry<4&&PARKED[entry].load(Ordering::Relaxed)}
/// The entry No. of CPUs parks for an agreed value: 1 parks CPU 2 (entry 3), 3 parks CPU 1 (entry 2), 2 none.
pub const fn parks(value:u32)->usize{match value{1=>3,3=>2,_=>usize::MAX}}
/// Which single CPU the player last chose (1 or 3), so Left from 2 returns to it (TAIGA-1-US-196).
static SOLO:AtomicU32=AtomicU32::new(1);
/// No. of CPUs as this console shows it: its own pending edit, else the agreed value.
fn cpu_count()->u32{let d=DRAFT[4].load(Ordering::Relaxed);if d!=u32::MAX{d}else{super::arena_menu::native_values()[4] as u32}}
static DAMAGE_REV:[AtomicU32;4]=[EMPTY;4];
static BEHAVIOR:[AtomicU32;4]=[EMPTY;4];
static FIXED:[AtomicU32;4]=[EMPTY;4];
static STATUS:[AtomicU32;4]=[EMPTY;4];
const ROWS:[u8;SLOTS]=[1,2,4,12,0,9,10,11,7,8,14,15,3,5];
/// CPU Behavior per CPU (TAIGA-1-US-214), as offline Team Training's: the main page's row 4 edits one CPU at a time, L/R
/// picks which (when both are in play). CPU 1 (entry 2) is shared row 4, CPU 2 (entry 3) shared row 5 (slot 13 in Playtest Build 9; #99's Knockback Mode has 12) (a wire number only:
/// the menu's row 5, Items, has no value). Which CPU this console's row shows is local.
const BEHAVIOR_SLOT:[usize;2]=[2,13];
const BEHAVIOR_ROW:[u8;2]=[4,5];
static BEHAVIOR_EDIT:AtomicU32=AtomicU32::new(2);
/// Each CPU's AI level (rank) as the match set it up from the fighter select's CPU level, read from its entry (+0x37)
/// before this mod first writes it; u32::MAX until read. "CPU (Lv. n)" plays at this level and shows its Lv.
static SELECT_RANK:[AtomicU32;4]=[EMPTY;4];
/// The select's CPU levels as AI ranks (doubles::css_level_to_ai_rank): Lv. 1-9.
const RANKS:[u32;9]=[0,15,21,31,42,48,60,75,100];
/// A CPU's select level (1-9) from its rank: the highest level whose rank it reaches; 0 = not read yet.
pub fn select_level(entry:usize)->u32{
 if entry>=4{return 0;}let r=SELECT_RANK[entry].load(Ordering::Relaxed);if r==u32::MAX{return 0;}
 RANKS.iter().rposition(|k|r>=*k).map_or(1,|i|i as u32+1)
}
pub fn behavior_entry()->u32{BEHAVIOR_EDIT.load(Ordering::Relaxed)}
/// Both CPUs in play (neither parked by No. of CPUs): only then does L/R switch the CPU Behavior row.
pub fn both_cpus()->bool{!parked(2)&&!parked(3)}
/// The CPU Behavior row's label setter: fn(menu, value, label holder = menu + 1256); for "CPU (Lv. n)" it shows menu
/// +0xB50, plus one (doubles::OFFSET_CPU_BEHAVIOR_LABEL, same in 13.0.4 and 13.0.5).
const OFFSET_BEHAVIOR_LABEL:usize=0x1bbbf80;
/// Edited CPU, its level and value last labelled: the label is redrawn when any changes.
static BEHAVIOR_LABEL:AtomicU32=AtomicU32::new(u32::MAX);
/// Player Damage % (TAIGA-1-US-194), as offline Team Training's: the main page's damage row edits one player at a
/// time, L/R picks who (P1-P4 = entries 0-3). Each entry's value is its own shared row: P1 12 (also Other Settings'
/// P1 Damage %), P2 14, CPU 1 (P3) 1, CPU 2 (P4) 15. Which player this console's row shows is local.
const DAMAGE_SLOT:[usize;4]=[3,10,0,11];
const DAMAGE_ROW:[u8;4]=[12,14,1,15];
static EDIT:AtomicU32=AtomicU32::new(0);
/// Each player's damage as of their last simulation callback (f32 bits), for the menu to show; never a fighter pointer.
static DAMAGE_NOW:[AtomicU32;4]=[ZERO;4];
pub fn edit_entry()->u32{EDIT.load(Ordering::Relaxed)}
fn base()->usize{unsafe{getRegionAddress(Region::Text) as usize}}
unsafe fn p(a:usize)->usize{core::ptr::read_volatile(a as *const usize)}
unsafe fn w(a:usize)->u32{core::ptr::read_volatile(a as *const u32)}
/// Offline Training's menu sounds (TAIGA-1-US-213), measured on Switch 1 (13.0.5) by logging every 0x24076d0 call: the
/// menu opening plays SE_MENU_OPEN (called from 0x155912c), and closing it, with + or with B, plays SE_MENU_CLOSE (from
/// 0x1560280). Hash40s; their names aren't known.
pub const SE_MENU_OPEN:u64=0x19_2cf2_25ce;pub const SE_MENU_CLOSE:u64=0x1a_5421_f012;
/// Play one of the game's system sounds as its own callers do: 0x24076d0 builds a sound handle and starts the sound, then
/// the handle is released (its vtable 0x4f73d50, and the shared count at +0x38 when the handle is the current one).
pub unsafe fn play_system_se(hash:u64){
 let mut h=[0u64;12];let a=h.as_mut_ptr() as usize;
 let play:unsafe extern "C" fn(usize,u64)=core::mem::transmute(base()+0x24076d0);play(a,hash);
 core::ptr::write_volatile((a+8) as *mut usize,base()+0x4f73d50);
 let shared=p(a+0x10);
 if shared!=0&&core::ptr::read_volatile((base()+0x6dd53a8) as *const u8)==1&&w(a+0x18)==w(base()+0x6dd53ac){
  (*((shared+0x38) as *const AtomicU32)).fetch_sub(1,Ordering::AcqRel);
 }
 crate::arena_probe::record(213,0,[hash,0,0,0,0,0,0,0]);
}
unsafe fn b(a:usize)->u8{core::ptr::read_volatile(a as *const u8)}
unsafe fn put(a:usize,v:u8){core::ptr::write_volatile(a as *mut u8,v)}
unsafe fn putw(a:usize,v:u32){core::ptr::write_volatile(a as *mut u32,v)}
/// The native menu's last view when it closed (TAIGA-1-US-193): main page row 0 at a match's start.
static CLOSED_VIEW:AtomicU32=AtomicU32::new(0);
pub fn closed_view()->u16{CLOSED_VIEW.load(Ordering::Relaxed) as u16}
pub fn begin(){forget_stock_panes();LABELLED.store(u64::MAX,Ordering::Relaxed);CLOSED_VIEW.store(0,Ordering::Relaxed);EDIT.store(0,Ordering::Relaxed);for d in &DAMAGE_NOW{d.store(0,Ordering::Relaxed);}
 BEHAVIOR_EDIT.store(2,Ordering::Relaxed);BEHAVIOR_LABEL.store(u32::MAX,Ordering::Relaxed);for r in &SELECT_RANK{r.store(u32::MAX,Ordering::Relaxed);}
 *training_mod_sync::lock_write(&INPUT)=super::arena_wire::MenuButtons::new();
 INPUT_CONTROLLER.store(0,Ordering::Relaxed);INPUT_MASK.store(0,Ordering::Relaxed);
 INPUT_FRAME.store(0,Ordering::Relaxed);INPUT_LAST.store(u32::MAX,Ordering::Relaxed);
 ITEM_VIEW.store(0,Ordering::Relaxed);for h in &HUMAN{h.store(0,Ordering::Relaxed);}
 for value in &LIMIT_VIEW{value.store(u32::MAX,Ordering::Relaxed);}
 NAV.store(0,Ordering::Relaxed);VIEW.store(u32::MAX,Ordering::Relaxed);NAV_LAST.store(u32::MAX,Ordering::Relaxed);
 STARTED.store(false,Ordering::Relaxed);OPEN.store(false,Ordering::Relaxed);EXIT_SENT.store(false,Ordering::Relaxed);MENU.store(0,Ordering::Relaxed);LAST.store(u32::MAX,Ordering::Relaxed);STOCK.store(false,Ordering::Relaxed);
 for i in 0..SLOTS {DRAFT[i].store(u32::MAX,Ordering::Relaxed);VALUE[i].store(super::arena_wire::NATIVE_DEFAULTS[i] as u32,Ordering::Relaxed);REV[i].store(0,Ordering::Relaxed);}
 for i in 0..4 {DAMAGE_REV[i].store(0,Ordering::Relaxed);BEHAVIOR[i].store(u32::MAX,Ordering::Relaxed);FIXED[i].store(u32::MAX,Ordering::Relaxed);STATUS[i].store(u32::MAX,Ordering::Relaxed);PARKED[i].store(false,Ordering::Relaxed);SHUFFLE[i].store(u32::MAX,Ordering::Relaxed);}
 GLOBALS.store(u32::MAX,Ordering::Relaxed);SPEED.store(u32::MAX,Ordering::Relaxed);SPEED_SLOT.store(0xff,Ordering::Relaxed);
 for i in 0..4{COMBO_LAST[i].store(0,Ordering::Relaxed);COMBO_TOTAL[i].store(0,Ordering::Relaxed);SHOWN[i].store(0,Ordering::Relaxed);}SHOWN_REV.fetch_add(1,Ordering::Relaxed);
}
pub fn phase_reset(){for i in 0..4{BEHAVIOR[i].store(u32::MAX,Ordering::Relaxed);FIXED[i].store(u32::MAX,Ordering::Relaxed);SHUFFLE[i].store(u32::MAX,Ordering::Relaxed);}}
pub fn pad(id:u32){PAD.store(id,Ordering::Relaxed);}
pub fn input_epoch()->u32{INPUT_FRAME.load(Ordering::Relaxed)}
/// An agreed value that equals this console's draft settles the draft, whoever sent it: otherwise a draft whose value
/// was agreed through an earlier packet is re-submitted forever (nothing left to send, so never acknowledged) and the
/// help line stays on "Sending shared edit..." (TAIGA-1-US-193).
pub fn agreed(row:u8,value:u16){if let Some(i)=native_slot(row){VALUE[i].store(value as u32,Ordering::Relaxed);REV[i].fetch_add(1,Ordering::Relaxed);super::arena_wire::ack_native_draft(&DRAFT[i],value);}}
pub fn acknowledged(row:u8,value:u16){if let Some(i)=native_slot(row){super::arena_wire::ack_native_draft(&DRAFT[i],value);}}
pub fn item_view(category:u8,index:u16){ITEM_VIEW.store((category as u32)<<16|index as u32,Ordering::Relaxed);shared_view(64);}
// Native Training asks its item creation planner whether each icon is available.
// That planner draws from gameplay RNG stream 6, even when called only to render
// the menu. Arena peers render at different times. Use a pure capability query
// here; actual creation and its final checks remain on the agreed control tick.
#[skyline::hook(offset=0x13e7710)]
unsafe fn item_available(holder:usize,name:*const u64)->u64{
 if !super::arena::active(){return original!()(holder,name);}
 if name.is_null(){return 0;}
 let manager=p(base()+0x52c4070) as *mut smash::app::ItemManager;
 let root=p(base()+0x532f730);if manager.is_null()||root==0{return 0;}
 let params=p(p(root+8)+616);
 let resolve:unsafe extern "C" fn(usize,u64)->u32=core::mem::transmute(base()+0x3280b10);
 let classify:unsafe extern "C" fn(usize,u64)->u32=core::mem::transmute(base()+0x3280000);
 let kind=resolve(params,*name);let class=classify(params,*name);
 let total=ItemManager::get_num_of_active_item_all(manager);
 // Native planner's active-count limits: Assist at +15bbad8, shared
 // Poke/Master Ball group at +15bb7ec. Read counts only; never invoke the
 // planner from rendering. Pending summons and other native constraints are
 // still checked by actual creation on the agreed tick.
 let counts=p(manager as usize+0x58);
 if counts==0{return 0;}
 let grouped=match kind{0=>p(counts),6|7=>p(counts+6*8)+p(counts+7*8),_=>0};
 let within=match kind{0=>grouped<2,6|7=>grouped<3,_=>true};
 let available=kind<=200&&class!=14&&class!=15&&total<8&&within;
 if matches!(kind,0|6|7){
  let slot=if kind==0{0}else{kind as usize-5};
  let key=(available as u32)|((grouped as u32)<<1)|((total as u32)<<8);
  if LIMIT_VIEW[slot].swap(key,Ordering::Relaxed)!=key{crate::arena_probe::record(112,kind,[available as u64,grouped as u64,total,0,0,0,0,0]);}
 }
 available as u64
}
#[skyline::hook(offset=0x13e7cdc,inline)]
unsafe fn item_catalogue(ctx:&mut InlineCtx){
 if crate::arena_probe::arena_active(){let out=(ctx.registers[29].x() as usize-176) as *mut u32;for i in 0..7{out.add(i).write(if i==6{0x1ff}else{u32::MAX});}}
}
// Input produces commands only; native item creation runs from agreed input.
pub unsafe fn input(c:&mut crate::common::input::Controller){
 let frame=INPUT_FRAME.load(Ordering::Relaxed);if INPUT_LAST.swap(frame,Ordering::Relaxed)==frame{return;}
 // The left stick moves the cursor as the D-pad does (TAIGA-1-US-213): its directions (bits 20-23) fold onto the D-pad's
 // (bits 0-3, same order). Before this only the D-pad was shared: a stick move went to this console's game alone, the
 // shared view stayed put and pulled the page back, so Other Settings never stayed open.
 let raw=u32::from_le_bytes(c.current_buttons.into_bytes());let raw=raw|((raw>>20)&15);
 let (edges,repeat)=training_mod_sync::lock_write(&INPUT).sample(raw);
 let down=crate::common::input::ButtonBitfield::from_bytes(edges.to_le_bytes());
 let view=super::arena_menu::display_view();let menu=MENU.load(Ordering::Relaxed);if menu==0{return;}
 let mut consumed=false;
 if view==64{
  let item=ITEM_VIEW.load(Ordering::Relaxed);let cat=(item>>16) as u8;let index=(item&65535) as u16;
  let grid=p(menu+0x7c0);if grid==0{return;}let count=w(grid+648);let cols=w(grid+652);
  if down.b(){super::arena_menu::submit_view(5);shared_view(5);consumed=true;}
  else if down.l()||down.r(){if down.l()!=down.r(){super::arena_menu::item_submit((cat+if down.r(){1}else{3})%4,0,false);}consumed=true;}
  else if down.dpad_up()||down.dpad_down()||down.dpad_left()||down.dpad_right()||repeat!=0{
   if count>0&&count<=128&&cols>0&&cols<=128{
    let bits=u32::from_le_bytes(down.into_bytes())|repeat;
    let delta=if bits&1!=0{-(cols as i32)}else if bits&4!=0{cols as i32}else if bits&2!=0{1}else{-1};
    super::arena_menu::item_submit(cat,(index as i32+delta).max(0).min(count as i32-1) as u16,false);
   }consumed=true;
  }else if down.a(){if index==0{super::arena_menu::submit_view(5);shared_view(5);}else{super::arena_menu::item_submit(cat,index,true);}consumed=true;}
 }else if view<64{
  let page=(view>>5)&1;let row=view&31;
  // L/R as offline reads them (TAIGA-1-US-214): the mapped bits or the physical buttons. With L or R mapped to another
  // action (the user's controller: L jumps) the mapped bit never comes, so the damage row stayed on P1.
  let (sl,sr)=(down.l()||down.real_digital_l(),down.r()||down.real_digital_r());
  if down.dpad_up()||down.dpad_down()||repeat&5!=0{
   let rows:&[u16]=if page==0{&[0,1,2,3,4,5,6,13]}else{&[7,8,9,10,11,12,13]};
   let i=rows.iter().position(|r|*r==row).unwrap_or(0);let next=rows[(i+if down.dpad_down()||repeat&4!=0{1}else{rows.len()-1})%rows.len()]|(page<<5);
   super::arena_menu::submit_view(next);shared_view(next);consumed=true;
  }else if page==0&&row==1&&(sl||sr){
   // Player Damage % (TAIGA-1-US-194): L/R picks the player this console's row edits; a parked CPU is skipped.
   let mut e=EDIT.load(Ordering::Relaxed);
   if sl!=sr{for _ in 0..4{e=(e+if sr{1}else{3})%4;if !parked(e as usize){break;}}}
   EDIT.store(e,Ordering::Relaxed);LABELLED.store(u64::MAX,Ordering::Relaxed);consumed=true;
   crate::arena_probe::record(176,e,[1,sr as u64,0,0,0,0,0,0]);
  }else if page==0&&row==4&&(sl||sr){
   // CPU Behavior (TAIGA-1-US-214): L/R picks the CPU this console's row edits, when both are in play.
   if sl!=sr&&both_cpus(){let e=5-BEHAVIOR_EDIT.load(Ordering::Relaxed);BEHAVIOR_EDIT.store(e,Ordering::Relaxed);LABELLED.store(u64::MAX,Ordering::Relaxed);
    crate::arena_probe::record(176,e,[4,sr as u64,0,0,0,0,0,0]);}
   consumed=true;
  }else if page==0&&row==0&&(sl||sr)&&sl!=sr{
   // One CPU: L/R picks which one stays, a shared edit like Left/Right (TAIGA-1-US-196).
   let now=cpu_count();if now==1||now==3{let next=4-now;SOLO.store(next,Ordering::Relaxed);DRAFT[4].store(next,Ordering::Relaxed);
    crate::arena_probe::record(87,0,[0,next as u64,1,0,0,0,0,0]);}consumed=true;
  }else if page==0&&(row==5||row==6)&&(down.dpad_left()||down.dpad_right()){
   // Items and Other Settings sit side by side: Left/Right between them is a shared move too (TAIGA-1-US-182).
   let next=if row==5{6}else{5};super::arena_menu::submit_view(next);shared_view(next);consumed=true;
  }else if down.a(){
   // Items (row 5) is greyed online (TAIGA-1-US-193): A does nothing there.
   let target=if row==13{super::arena_menu::native_exit();None}else if page==0&&row==6{Some(39)}else{None};
   if let Some(v)=target{super::arena_menu::submit_view(v);shared_view(v);}consumed=true;
  }else if down.b()&&page==1{super::arena_menu::submit_view(6);shared_view(6);consumed=true;}
  // B on the main page closes the menu for both players, as offline Training's B does (TAIGA-1-US-193).
  else if down.b()&&page==0{super::arena_menu::native_close();consumed=true;}
 }
 // Keep native processing from seeing held navigation/confirmation on frames
 // between our edges as well. Left/right value edits on main pages stay native.
 let side=view<64&&(view>>5)&1==0&&(view&31==5||view&31==6);
 let damage_row=view<64&&(view>>5)&1==0&&(view&31==1||view&31==4);
 let solo=view<64&&(view>>5)&1==0&&view&31==0;
 let dirs=if view==64{15}else{5|if side{2|8}else{0}};
 // L and R (mapped 256|512, physical 1<<28|1<<29) are ours on the rows they switch (TAIGA-1-US-214).
 let owned=dirs|(dirs<<20)|32|64|if view==64||damage_row||solo{256|512}else{0}|if damage_row||solo{3<<28}else{0};
 let _=consumed;
 // Mapping can run more than once per frame. Leave the source intact so each
 // invocation sees the same held buttons; mask only during the native UI call.
 INPUT_MASK.store(owned,Ordering::Relaxed);INPUT_CONTROLLER.store(c as *mut _ as usize,Ordering::Relaxed);
}
pub unsafe fn spawn(src:usize,category:u8,index:u16,clock:u32,serial:u32){
 let menu=MENU.load(Ordering::Relaxed);let boma=HUMAN[src].load(Ordering::Relaxed) as *mut BattleObjectModuleAccessor;
 let mgr=p(base()+0x52c4070) as *mut smash::app::ItemManager;
 let mut result=0;let mut kind=u32::MAX;let mut count=0;
 if menu!=0&&!boma.is_null()&&!mgr.is_null()&&super::arena_wire::item_valid(category,index){
  let start=p(menu+2648+24*category as usize);let end=p(menu+2656+24*category as usize);
  if start!=0&&end>=start&&(index as usize)<(end-start)/8{
   let name=p(start+8*index as usize);let root=p(base()+0x532f730);let params=p(p(root+8)+616);
   let resolve:unsafe extern "C" fn(usize,u64)->u32=core::mem::transmute(base()+0x3280b10);
   let classify:unsafe extern "C" fn(usize,u64)->u32=core::mem::transmute(base()+0x3280000);
   kind=resolve(params,name as u64);let class=classify(params,name as u64);
   count=ItemManager::get_num_of_active_item_all(mgr) as u32;
   // Special summons require their own loader; refuse without touching gameplay.
   if kind<=200&&class!=14&&class!=15&&count<8&&!ItemModule::is_have_item(boma,0){
    ItemModule::have_item(boma,smash::app::ItemKind(kind as i32),0,0,false,false);
    if ItemModule::get_have_item_kind(boma,0)==kind as i32{
     let pos=*PostureModule::pos(boma);let target=smash::phx::Vector3f{x:pos.x,y:pos.y+12.0,z:pos.z};
     ItemModule::warp_item(boma,&target,0);ItemModule::drop_item(boma,0.0,0.0,0);
     result=(ItemManager::get_num_of_active_item_all(mgr) as u32==count+1) as u32;
    }
   }
  }
 }
 crate::arena_probe::record(102,src as u32,[category as u64,index as u64,kind as u64,result as u64,count as u64,clock as u64,serial as u64,0]);
}
pub unsafe fn item_audit(clock:u32){
 if clock%30!=0{return;}let mgr=p(base()+0x52c4070) as *mut smash::app::ItemManager;if mgr.is_null(){return;}
 let count=ItemManager::get_num_of_active_item_all(mgr) as u32;if count>64{return;}
 crate::arena_probe::record(103,0,[clock as u64,count as u64,0,0,0,0,0,0]);
 for i in 0..count{let item=ItemManager::get_active_item(mgr,i as u64) as *mut smash::app::Item;
  let boma=Item::item_module_accessor(item) as *mut BattleObjectModuleAccessor;let pos=*PostureModule::pos(boma);
  crate::arena_probe::record(104,0,[clock as u64,Item::get_battle_object_id(item),smash::app::utility::get_kind(&mut *boma) as u64,StatusModule::status_kind(boma) as u64,pos.x.to_bits() as u64,pos.y.to_bits() as u64,pos.z.to_bits() as u64,0]);
 }
}
#[skyline::hook(offset=0x13b3ed0,inline)]
unsafe fn enable(ctx:&mut InlineCtx){
 if crate::arena_probe::arena_active(){let root=ctx.registers[19].x() as usize;put(root+0x1d0,1);crate::arena_probe::record(83,0,[1,w(base()+0x53050f0) as u64,b(base()+0x52c51b0) as u64,0,0,0,0,0]);}
}
unsafe fn field(menu:usize,row:u8)->u32{match row{0=>w(menu+0xb40),1=>w(menu+0xb44),2=>b(menu+0xb48) as u32,3=>b(menu+0xb49) as u32,4=>w(menu+0xb4c),
 7=>w(menu+0xb54),8=>b(menu+0xb6c) as u32,9=>b(menu+0xb58) as u32,10=>w(menu+0xb5c),11=>b(menu+0xb60) as u32,12=>w(menu+0xb64),_=>0}}
/// Whether Arena practice owns the Training menu's row setter (0x1bbacc0) this frame. The setter has one hook,
/// doubles::training_row_set_hook (two hooks on one function crash at boot); it hands the call here.
pub fn owns_row_set()->bool {NATIVE_HOOKED.load(Ordering::Relaxed)&&super::arena::active()}
static NATIVE_HOOKED:AtomicBool=AtomicBool::new(false);
pub unsafe fn arena_native_set(holder:usize,row:*const u32,value:*const u32,original:&dyn Fn(usize,*const u32,*const u32)){
 if !super::arena::active()||INTERNAL.load(Ordering::Relaxed){original(holder,row,value);return;}
 let r=*row;let mut v=(*value as i32).max(0).min(999) as u16;
 // Speed (TAIGA-1-US-195): Right from x1 goes to 2/3, Left from 2/3 back to x1, past the offline-only 1 Frame.
 if r==7{let cur=field(p(holder+8),7);if v==2{v=if cur>=3{1}else{3};}else if v>5{v=5;}}
 // The game's own step runs past 2 (it clamps in the setter); 3 is this row's one-CPU-with-CPU-2 value, set only by L/R
 // (TAIGA-1-US-196), so a step to it is dropped.
 if r==0&&v>2{return;}
 // Row 5 (Items) has no value; its number is CPU 2's behavior on the wire (TAIGA-1-US-214).
 if r==5{return;}
 let target=match r{1=>DAMAGE_ROW[EDIT.load(Ordering::Relaxed) as usize&3],4=>BEHAVIOR_ROW[(BEHAVIOR_EDIT.load(Ordering::Relaxed) as usize).clamp(2,3)-2],_=>r as u8};
 if r<=12&&native_valid(target,v)&&super::arena_menu::paused()&&!super::arena_menu::is_open()&&!super::arena_menu::exiting(){
  // Native UI also calls this setter each frame to refresh its current row.
  // Only a change from the displayed value represents a new local intent.
  if super::arena_wire::native_intent_changed(r as u8,field(p(holder+8),r as u8),v){
   // The game's row steps 1..2; 3 is one CPU with CPU 2 in, shown as 1 (TAIGA-1-US-196).
   let v=if r==0&&v==1{SOLO.load(Ordering::Relaxed) as u16}else{v};
   DRAFT[native_slot(target).unwrap()].store(v as u32,Ordering::Relaxed);
   crate::arena_probe::record(87,0,[target as u64,v as u64,0,0,0,0,0,0]);
  }
  original(holder,row,&(if r==0&&v==3{1}else{v as u32}));
 }
 // Other rows stay unchanged: their gameplay adapters are not implemented.
}
/// The damage row's number for a player nobody has set this match: their damage now, as offline (TAIGA-1-US-10).
unsafe fn player_shown(slot:usize,value:u32)->u32{
 if REV[slot].load(Ordering::Relaxed)!=0||DRAFT[slot].load(Ordering::Relaxed)!=u32::MAX{return value;}
 let e=DAMAGE_SLOT.iter().position(|s|*s==slot).unwrap_or(0);let d=f32::from_bits(DAMAGE_NOW[e].load(Ordering::Relaxed));
 if d.is_finite(){(d as i32).clamp(0,999) as u32}else{value}
}
unsafe fn display_value(menu:usize,row:u8,value:u32){
 if field(menu,row)==value{return;}
 INTERNAL.store(true,Ordering::Relaxed);
 let holder=[0usize,menu];let setter:unsafe extern "C" fn(usize,*const u32,*const u32)=core::mem::transmute(base()+0x1bbacc0);
 setter(holder.as_ptr() as usize,&(row as u32),&value);
 INTERNAL.store(false,Ordering::Relaxed);
}
#[skyline::hook(offset=0x13e8a60)]
unsafe fn arena_native_update(component:usize){
 if !super::arena::active(){original!()(component);return;}
 let epoch=INPUT_FRAME.fetch_add(1,Ordering::Relaxed)+1;
 if epoch%120==0 {let t=super::arena_pause::trace();crate::arena_probe::record(106,0,[epoch as u64,t[0],t[1],t[2],t[3],w(base()+0x52b92e8) as u64,w(base()+0x52b92ec) as u64,0]);}
 let state=p(component+0x50);let task=if state==0{0}else{p(state+8)};let menu=if task==0{0}else{p(task+0x80)};
 if menu==0{original!()(component);return;}MENU.store(menu,Ordering::Relaxed);
 if crate::arena_probe::sim()>crate::arena_probe::practice_start_sim()&&!STARTED.swap(true,Ordering::Relaxed){put(state+0x228,1);put(state+0x232,0);crate::arena_probe::record(84,0,[w(menu+0xb40) as u64,w(menu+0xb44) as u64,w(menu+0xb4c) as u64,0,0,0,0,0]);}
 let open=super::arena_menu::paused()&&!super::arena_menu::is_open()&&!super::arena_menu::exiting();let old=OPEN.swap(open,Ordering::Relaxed);
 if open&&!old {
  // Reopen the agreed/drafted view, not each console's remembered native page.
  let view=super::arena_menu::display_view();shared_view(if view&256==0{view}else{0});
  put(state+0x229,1);put(state+0x22d,0);put(state+0x22e,0);put(state+0x22a,0);putw(state+0x210,0);putw(state+0x214,PAD.load(Ordering::Relaxed));
 }
 if !open&&old {NAV.store(0,Ordering::Relaxed);put(state+0x22a,1);
  // Reopen here after the shared TUI (whose closed view reads 256) (TAIGA-1-US-193).
  let v=super::arena_menu::display_view();if v<64{CLOSED_VIEW.store(v as u32,Ordering::Relaxed);}
 }
 let controller=INPUT_CONTROLLER.load(Ordering::Relaxed) as *mut crate::common::input::Controller;
 let saved=if open&&!controller.is_null(){
  let c=&mut *controller;let saved=(c.current_buttons,c.just_down,c.autorepeat_keys);let mask=!INPUT_MASK.load(Ordering::Relaxed);
  c.current_buttons=crate::common::input::ButtonBitfield::from_bytes((u32::from_le_bytes(c.current_buttons.into_bytes())&mask).to_le_bytes());
  c.just_down=crate::common::input::ButtonBitfield::from_bytes((u32::from_le_bytes(c.just_down.into_bytes())&mask).to_le_bytes());c.autorepeat_keys&=mask;Some(saved)
 }else{None};
 original!()(component);
 if let Some((current,down,repeat))=saved{let c=&mut *controller;c.current_buttons=current;c.just_down=down;c.autorepeat_keys=repeat;}
 let fsm=w(state+0x200);
 if open&&(5..=10).contains(&fsm){
  // The game's own page can drift from the shared view (A on the greyed Items opened the item grid on one console
  // only, TAIGA-1-US-193): whenever nothing is being applied and the page differs, bring it back to the shared view.
  let shown=super::arena_menu::display_view();
  if VIEW.load(Ordering::Relaxed)==u32::MAX&&shown<64&&fsm!=5+((shown as u32>>5)&1){shared_view(shown);crate::arena_probe::record(172,0,[shown as u64,fsm as u64,0,0,0,0,0,0]);}
  let view=VIEW.load(Ordering::Relaxed);
  if view!=u32::MAX {
   let item=ITEM_VIEW.load(Ordering::Relaxed);let page=if view==64{2+(item>>16)}else{(view>>5)&1};let row=view&31;let wanted=5+page;
   if fsm!=wanted {
    // Use the same hide/animation/wait stack as native Other Settings/Back.
    // Replacing only the logical state leaves the old panel drawn.
    let depth=w(state+0x1fc);if depth<18{
     if fsm>=7&&wanted>=7{
      let category:unsafe extern "C" fn(usize,u32)=core::mem::transmute(base()+0x1bb9290);category(menu,page-2);putw(state+0x1b0+depth as usize*4,wanted);
     }else{
     let hide:unsafe extern "C" fn(usize)=core::mem::transmute(base()+0x1bb9c00);
     let animate:unsafe extern "C" fn(f32,usize)=core::mem::transmute(base()+0x377aee0);
     hide(menu);animate(1.0,menu+if page>=2{0x98}else if page==1{0x88}else if fsm>=7{0xb8}else{0xa8});
     putw(state+0x1b0+depth as usize*4,wanted);
     putw(state+0x1fc,depth+1);putw(state+0x1b0+(depth as usize+1)*4,4);
     }
     crate::arena_probe::record(94,0,[view as u64,fsm as u64,wanted as u64,depth as u64,0,0,0,0]);
    }
   }else{
    if view==64{
     let select:unsafe extern "C" fn(usize,i32,u32,u32)=core::mem::transmute(base()+0x3783c10);select(menu+0x7c0,(item&65535) as i32,0,1);
     crate::arena_probe::record(101,0,[(item>>16) as u64,(item&65535) as u64,w(p(menu+0x7c0)+648) as u64,0,0,0,0,0]);
    }else if w(menu+0x7f0)!=row {
     let select:unsafe extern "C" fn(usize,i32,u32)=core::mem::transmute(base()+0x3771a80);
     for (offset,on) in [(0x7a8,row!=13),(0x7b8,row==13)] {
      let group=p(menu+offset);if group!=0{let activate:unsafe extern "C" fn(usize,bool)=core::mem::transmute(p(p(group)+0x70));activate(group,on);}
     }
     select(menu+if row==13{0x7b8}else{0x7a8},if row==13{0}else{row as i32},0);
     // Native update must observe the row transition to switch arrow input owner.
     // Writing the cached row here bypasses that transition.
    }
    VIEW.store(u32::MAX,Ordering::Relaxed);
    crate::arena_probe::record(93,0,[view as u64,fsm as u64,w(menu+0x7f0) as u64,0,0,0,0,0]);
   }
  }else if fsm<=6&&NAV.load(Ordering::Relaxed)>0 {
   NAV.fetch_sub(1,Ordering::Relaxed);let value=w(menu+0x7f0)|((fsm-5)<<5);
   if super::arena_wire::view_valid(value as u16)&&NAV_LAST.swap(value,Ordering::Relaxed)!=value{super::arena_menu::submit_view(value as u16);}
  }
 }
 // 22e is an earlier quit request, NOT a resume flag. 22d is the final quit.
 if b(state+0x22d)!=0&&!EXIT_SENT.load(Ordering::Relaxed)&&super::arena_menu::native_exit(){EXIT_SENT.store(true,Ordering::Relaxed);crate::arena_probe::record(90,0,[1,0,0,0,0,0,0,0]);}
 let values=super::arena_menu::native_values();
 for i in 0..SLOTS {
  let draft=DRAFT[i].load(Ordering::Relaxed);
  if draft!=u32::MAX {super::arena_menu::native_submit(ROWS[i],draft as u16);}
  let preview=DRAFT[i].load(Ordering::Relaxed);let shown=if preview==u32::MAX{values[i] as u32}else{preview};
  if i==4&&(shown==1||shown==3){SOLO.store(shown,Ordering::Relaxed);}
  // Rows 14/15 have no menu field; row 1 shows the edited player, row 4 the edited CPU (below; row 5 is CPU 2's).
  match ROWS[i]{1|14|15|4|5=>{},r=>display_value(menu,r,if r==0&&shown==3{1}else{shown})}
 }
 // CPU Behavior (TAIGA-1-US-214): the edited CPU's value, and "CPU (Lv. n)" its select level. A parked CPU's row isn't shown.
 let c=BEHAVIOR_EDIT.load(Ordering::Relaxed) as usize;let c=if c==2&&parked(2){3}else if c==3&&parked(3){2}else{c.clamp(2,3)};
 if c as u32!=BEHAVIOR_EDIT.swap(c as u32,Ordering::Relaxed){LABELLED.store(u64::MAX,Ordering::Relaxed);}
 {let s=BEHAVIOR_SLOT[c-2];let pv=DRAFT[s].load(Ordering::Relaxed);let shown=if pv==u32::MAX{values[s] as u32}else{pv};
  let lv=select_level(c);if lv!=0{putw(menu+0xb50,lv-1);}
  display_value(menu,4,shown);
  let key=(c as u32)|lv<<4|shown<<8;
  if BEHAVIOR_LABEL.swap(key,Ordering::Relaxed)!=key{
   let set_label:unsafe extern "C" fn(usize,i32,usize)=core::mem::transmute(base()+OFFSET_BEHAVIOR_LABEL);set_label(menu,shown as i32,menu+1256);
   crate::arena_probe::record(177,c as u32,[shown as u64,lv as u64,SELECT_RANK[c].load(Ordering::Relaxed) as u64,0,0,0,0,0]);
  }}
 // The CPU whose damage was showing left play: show the other CPU's instead.
 let e=EDIT.load(Ordering::Relaxed);if (e==2||e==3)&&parked(e as usize){EDIT.store(5-e,Ordering::Relaxed);LABELLED.store(u64::MAX,Ordering::Relaxed);}
 {let s=DAMAGE_SLOT[EDIT.load(Ordering::Relaxed) as usize&3];let pv=DRAFT[s].load(Ordering::Relaxed);
  display_value(menu,1,player_shown(s,if pv==u32::MAX{values[s] as u32}else{pv}));}
 let stamp=w(state+0x200)|(b(state+0x22d) as u32)<<8|(b(state+0x22e) as u32)<<9|(b(state+0x22f) as u32)<<10|(w(menu+0x7f0)<<16);
 if LAST.swap(stamp,Ordering::Relaxed)!=stamp{crate::arena_probe::record(85,0,[stamp as u64,w(menu+0xb40) as u64,w(menu+0xb44) as u64,w(menu+0xb4c) as u64,w(menu+0xb54) as u64,w(menu+0xb64) as u64,PAD.load(Ordering::Relaxed) as u64,b(menu+0xb48) as u64]);}
}
// Apply on each fighter's first simulation callback after agreement/resume.
// Never run Training's battle controller or mutate gameplay from native UI.
pub unsafe fn tick(boma:&mut BattleObjectModuleAccessor,entry:usize){
 if entry>=4||crate::arena_probe::sim()<crate::arena_probe::practice_start_sim(){return;}
 if entry<2{HUMAN[entry].store(boma as *mut _ as usize,Ordering::Relaxed);}
 DAMAGE_NOW[entry].store(DamageModule::damage(boma,0).to_bits(),Ordering::Relaxed);
 if entry==0{globals();}
 combo(boma,entry);
 // No. of CPUs: park or bring back CPU 2 (entry 3), or CPU 1 (entry 2) when the players chose CPU 2 (TAIGA-1-US-196), on
 // its first callback after the agreed value changes.
 if entry>=2 {
  let want=parks(VALUE[4].load(Ordering::Relaxed))==entry;
  if PARKED[entry].load(Ordering::Relaxed)!=want {
   KineticModule::clear_speed_all(boma);
   if want {
    // Remember where it was, to bring it back there (TAIGA-1-US-193): a fixed return spot could land it on a player.
    PARK_POS[entry-2][0].store(PostureModule::pos_x(boma).to_bits(),Ordering::Relaxed);PARK_POS[entry-2][1].store(PostureModule::pos_y(boma).to_bits(),Ordering::Relaxed);
    PARK_POS[entry-2][2].store(PostureModule::lr(boma).to_bits(),Ordering::Relaxed);
    StatusModule::change_status_request(boma,*FIGHTER_STATUS_KIND_STANDBY,false);
    VisibilityModule::set_whole(boma,false);
   }else{
    let at=|i:usize|f32::from_bits(PARK_POS[entry-2][i].load(Ordering::Relaxed));
    let pos=smash::phx::Vector3f{x:at(0),y:at(1)+0.5,z:0.0};
    PostureModule::set_pos(boma,&pos);PostureModule::set_lr(boma,if at(2)<0.0{-1.0}else{1.0});
    VisibilityModule::set_whole(boma,true);
    StatusModule::change_status_request(boma,*FIGHTER_STATUS_KIND_FALL,false);
    BEHAVIOR[entry].store(u32::MAX,Ordering::Relaxed);FIXED[entry].store(u32::MAX,Ordering::Relaxed);DAMAGE_REV[entry].store(u32::MAX,Ordering::Relaxed);
   }
   PARKED[entry].store(want,Ordering::Relaxed);
   crate::arena_probe::record(173,entry as u32,[want as u64,crate::arena_probe::sim() as u64,StatusModule::status_kind(boma) as u64,
    PostureModule::pos_x(boma).to_bits() as u64,PostureModule::pos_y(boma).to_bits() as u64,0,0,0]);
  }
  if want {
   // Keep it out of play: anything that moves it out of STANDBY (a hit can't: it has no hurtbox there) is undone.
   if StatusModule::status_kind(boma)!=*FIGHTER_STATUS_KIND_STANDBY&&StatusModule::status_kind(boma)!=*FIGHTER_STATUS_KIND_DEAD {
    StatusModule::change_status_request(boma,*FIGHTER_STATUS_KIND_STANDBY,false);VisibilityModule::set_whole(boma,false);
   }
   return;
  }
 }
 let status=StatusModule::status_kind(boma) as u32;
 if STATUS[entry].swap(status,Ordering::Relaxed)!=status&&(status==*FIGHTER_STATUS_KIND_REBIRTH as u32||status==*FIGHTER_STATUS_KIND_ENTRY as u32){BEHAVIOR[entry].store(u32::MAX,Ordering::Relaxed);FIXED[entry].store(u32::MAX,Ordering::Relaxed);DAMAGE_REV[entry].store(u32::MAX,Ordering::Relaxed);SHUFFLE[entry].store(u32::MAX,Ordering::Relaxed);}
 if entry>=2 {
  let fixed=VALUE[1].load(Ordering::Relaxed);if FIXED[entry].swap(fixed,Ordering::Relaxed)!=fixed{DamageModule::set_damage_lock(boma,fixed!=0);crate::arena_probe::record(89,entry as u32,[2,fixed as u64,0,0,0,0,0,0]);}
  // Each CPU its own behavior (TAIGA-1-US-214): CPU 1 row 4, CPU 2 row 5.
  let behavior=VALUE[BEHAVIOR_SLOT[entry-2]].load(Ordering::Relaxed);
  if BEHAVIOR[entry].load(Ordering::Relaxed)!=behavior{
   let mgr=*(training_mod_sync::read(&crate::common::FIGHTER_MANAGER_ADDR) as *mut *mut smash::app::FighterManager);
   let fighter=FighterManager::get_fighter_entry(mgr,smash::app::FighterEntryID(entry as i32)) as usize;
   if fighter!=0&&p(fighter+0x4178)!=0 {
    // The select's level, as the match set this CPU up: its entry's level before this mod first writes it. Both consoles
    // set the match up from the same player list, so both read the same rank.
    if SELECT_RANK[entry].load(Ordering::Relaxed)==u32::MAX{let r=b(fighter+0x37) as u32;SELECT_RANK[entry].store(r,Ordering::Relaxed);
     BEHAVIOR_LABEL.store(u32::MAX,Ordering::Relaxed);crate::arena_probe::record(177,entry as u32,[u64::MAX,select_level(entry) as u64,r as u64,1,0,0,0,0]);}
    let ai=p(fighter+0x4178);let mode=[0,1,0,2,5,3,25,26][behavior as usize];
    let set_mode:unsafe extern "C" fn(usize,u32)=core::mem::transmute(base()+0x6b82b0);
    let set_level:unsafe extern "C" fn(usize,u32)=core::mem::transmute(base()+0x6b8400);
    // "CPU (Lv. n)" plays at the select's level (Build 8 gave it rank 1, below Lv. 1: the user's VTM6).
    let rank=SELECT_RANK[entry].load(Ordering::Relaxed);let rank=if rank<=100{rank}else{RANKS[2]};
    set_mode(ai,mode);put(fighter+0x35,mode as u8);let level=if behavior==2{rank}else{100};set_level(ai,level);put(fighter+0x37,level as u8);
    BEHAVIOR[entry].store(behavior,Ordering::Relaxed);crate::arena_probe::record(89,entry as u32,[4,behavior as u64,mode as u64,level as u64,rank as u64,0,0,0]);
   }
  }
  // CPU Shuffling (row 10): the byte the CPU's AI reads as cp_slide_type, as Training's applier writes it
  // (FUN_710155a000 at 0x155af80: AI +0x58 -> +0xC10, its +0x980 sub-AI's, and the entry's +0x36).
  let shuffle=VALUE[6].load(Ordering::Relaxed);
  if SHUFFLE[entry].load(Ordering::Relaxed)!=shuffle{
   let mgr=*(training_mod_sync::read(&crate::common::FIGHTER_MANAGER_ADDR) as *mut *mut smash::app::FighterManager);
   let fighter=FighterManager::get_fighter_entry(mgr,smash::app::FighterEntryID(entry as i32)) as usize;
   if fighter!=0 {
    let v=shuffle.clamp(1,3) as u8;let ai=p(fighter+0x4178);
    if ai!=0{let m=p(ai+0x58);if m!=0{if p(base()+0x52b6fd8)!=0{put(m+0xc10,v);}let sub=p(m+0x980);if sub!=0{put(sub+0xc10,v);}}}
    put(fighter+0x36,v);SHUFFLE[entry].store(shuffle,Ordering::Relaxed);
    crate::arena_probe::record(89,entry as u32,[10,shuffle as u64,ai as u64&0xffff,0,0,0,0,0]);
   }
  }
 }
 let slot=DAMAGE_SLOT[entry];let revision=REV[slot].load(Ordering::Relaxed);
 if DAMAGE_REV[entry].swap(revision,Ordering::Relaxed)!=revision {
  let value=VALUE[slot].load(Ordering::Relaxed);set_damage(boma,entry,value as f32);
  crate::arena_probe::record(89,entry as u32,[ROWS[slot] as u64,value as u64,revision as u64,DamageModule::damage(boma,0).to_bits() as u64,0,0,0,0]);
 }
}
/// Stale Moves (row 11) and the Invincibility display (row 9) are FighterManager-wide bytes (+0xCF and +0xEF, and
/// the display's second byte), written as Training's applier does (FUN_710155a000). Called from P1's simulation
/// callback, so both consoles write the agreed value on the same frame; written again whenever it differs.
static GLOBALS:AtomicU32=AtomicU32::new(u32::MAX);
/// Speed (TAIGA-1-US-195): the agreed value, and the slot this mod holds in the game's whole-world slow table
/// (DAT_71052c3610 +0x20: 16 x {active, magnitude}, +0x40 dirty; the largest magnitude wins). The Timer item and
/// SlowModule::set_whole use the same table in online matches. Written from P1's simulation callback, so both consoles
/// slow down on the same frame.
static SPEED:AtomicU32=EMPTY;
static SPEED_SLOT:AtomicU32=AtomicU32::new(0xff);
pub fn speed()->u32{VALUE[8].load(Ordering::Relaxed)}
/// 2/3 runs the main loop's simulation at 120 steps a second (two a screen frame), each at 1/3 speed, as Training does
/// (FUN_710155a000 case 3: period index 0x593b444 = 4, rate 0x523d004 = 120). The game never puts these back itself in
/// Arena, so any other speed, a match's start and its end do.
static FAST:AtomicBool=AtomicBool::new(false);
pub fn fast()->bool{FAST.load(Ordering::Relaxed)}
unsafe fn period(fast:bool){
 if FAST.swap(fast,Ordering::Relaxed)==fast{return;}
 putw(base()+0x593b444,if fast{4}else{0});putw(base()+0x523d004,if fast{0x78}else{0x3c});
}
/// The practice is over on this console: normal speed, whatever was set.
pub unsafe fn speed_end(){
 crate::training::doubles::arena_kb_end();
 period(false);let t=p(base()+0x52c3610);let s=SPEED_SLOT.swap(0xff,Ordering::Relaxed) as usize;
 if t!=0&&s<16{put(t+0x20+s*2,0);put(t+0x21+s*2,1);put(t+0x40,1);}
}
pub fn combo_on()->bool{VALUE[9].load(Ordering::Relaxed)!=0}
/// Knockback Mode (TAIGA-1-US-215): Doubles (the default) or Singles, agreed. As this console shows it: its own pending edit first.
pub fn kb_doubles()->bool{let d=DRAFT[12].load(Ordering::Relaxed);(if d!=u32::MAX{d}else{VALUE[12].load(Ordering::Relaxed)})!=0}
fn kb_doubles_agreed()->bool{VALUE[12].load(Ordering::Relaxed)!=0}
unsafe fn apply_speed(){
 let want=VALUE[8].load(Ordering::Relaxed);let t=p(base()+0x52c3610);if t==0||SPEED.load(Ordering::Relaxed)==want{return;}
 let s=SPEED_SLOT.swap(0xff,Ordering::Relaxed) as usize;
 if s<16{put(t+0x20+s*2,0);put(t+0x21+s*2,1);put(t+0x40,1);}
 let mag:u8=match want{3=>3,4=>2,5=>4,_=>0};period(want==3);let mut slot=0xffu32;
 if mag!=0{if let Some(i)=(0..16usize).find(|i|b(t+0x20+i*2)==0){put(t+0x20+i*2,1);put(t+0x21+i*2,mag);put(t+0x40,1);slot=i as u32;SPEED_SLOT.store(slot,Ordering::Relaxed);}}
 SPEED.store(want,Ordering::Relaxed);
 crate::arena_probe::record(175,0,[want as u64,mag as u64,slot as u64,crate::arena_probe::sim() as u64,0,0,0,0]);
}
/// Combo display (TAIGA-1-US-195): Training's panel numbers from the victim's own work values, which every mode keeps
/// (FUN_71006347e0): combo hits INT_SUCCEED_HIT_COUNT 0x10000037, combo damage FLOAT_SUCCEED_HIT_DAMAGE 0x11, and
/// FLAG_SUCCEED_HIT_COUNT_RED 0x200000B1 (the victim could have escaped). Training's receiver (FUN_710136aa20) exists
/// only in Training. As offline, P1 (entry 0) gets no counter. Simulation state: the same on both consoles.
static COMBO_LAST:[AtomicU32;4]=[ZERO;4];
static COMBO_TOTAL:[AtomicU32;4]=[ZERO;4];
/// Shown: hits, combo damage (f32 bits), last hit's damage (f32 bits), red; and a revision for redrawing.
static SHOWN:[AtomicU32;4]=[ZERO;4];
static SHOWN_REV:AtomicU32=AtomicU32::new(0);
/// The revision whose count colour was last played.
static COLOURED:AtomicU32=AtomicU32::new(0);
unsafe fn combo(boma:&mut BattleObjectModuleAccessor,entry:usize){
 if entry==0||entry>=4{return;}
 let count=WorkModule::get_int(boma,0x10000037).max(0) as u32;let total=WorkModule::get_float(boma,0x11);
 let last=COMBO_LAST[entry].swap(count,Ordering::Relaxed);
 let before=f32::from_bits(COMBO_TOTAL[entry].swap(total.to_bits(),Ordering::Relaxed));
 if count>last&&count>0{
  let hit=if count>1&&total>=before{total-before}else{total};
  // Training rounds on the float's bit pattern before showing it (FUN_710136aa20).
  let round=|x:f32|f32::from_bits((x.to_bits()+0xf)&!0xf);
  SHOWN[0].store(count,Ordering::Relaxed);SHOWN[1].store(round(total).to_bits(),Ordering::Relaxed);
  SHOWN[2].store(round(hit).to_bits(),Ordering::Relaxed);SHOWN[3].store(WorkModule::is_flag(boma,0x200000B1) as u32,Ordering::Relaxed);
  SHOWN_REV.fetch_add(1,Ordering::Relaxed);
 }
}
unsafe fn globals(){
 apply_speed();
 // Knockback Mode (TAIGA-1-US-215): offline Team Training's values for 4 or 2 fighters, every frame from P1's callback.
 crate::training::doubles::arena_kb_apply(kb_doubles_agreed());
 let mgr=*(training_mod_sync::read(&crate::common::FIGHTER_MANAGER_ADDR) as *const usize);if mgr==0{return;}
 let stale=VALUE[7].load(Ordering::Relaxed) as u8;let glow=VALUE[5].load(Ordering::Relaxed) as u8;
 if b(mgr+0xcf)!=stale{put(mgr+0xcf,stale);}
 if b(mgr+0xef)!=glow{put(mgr+0xef,glow);}
 let g=p(base()+0x5335e90);if g!=0{let a=p(g+8);if a!=0{let c=p(a+0x1190);if c!=0{let d=p(c+0x28);if d!=0&&b(d+0x2c)!=glow{put(d+0x2c,glow);}}}}
 let both=(stale as u32)|(glow as u32)<<8;
 if GLOBALS.swap(both,Ordering::Relaxed)!=both{crate::arena_probe::record(174,0,[stale as u64,glow as u64,crate::arena_probe::sim() as u64,0,0,0,0,0]);}
}
unsafe fn set_damage(boma:&mut BattleObjectModuleAccessor,entry:usize,value:f32){DamageModule::set_damage_lock(boma,false);DamageModule::heal(boma,-DamageModule::damage(boma,0),0);DamageModule::add_damage(boma,value,0);if entry>=2{DamageModule::set_damage_lock(boma,VALUE[1].load(Ordering::Relaxed)!=0);}}
pub unsafe fn reset_damage(boma:&mut BattleObjectModuleAccessor,entry:usize){if entry>=4{return;}let value=VALUE[DAMAGE_SLOT[entry]].load(Ordering::Relaxed);set_damage(boma,entry,value as f32);}
/// Whether a pane's name contains "stock" (any case), read in place: no allocation (TAIGA-1-US-172).
unsafe fn stock_name(pane:*const Pane)->bool{
 let name=&(*pane).name;let len=name.iter().position(|c|*c==0).unwrap_or(name.len());
 (0..len.saturating_sub(4)).any(|i|(0..5).all(|j|(name[i+j] as u8).to_ascii_lowercase()==b"stock"[j]))
}
unsafe fn collect(root:*mut Pane,depth:u32,out:&mut Vec<usize>){
 if root.is_null()||depth>24{return;}
 if stock_name(root){out.push(root as usize);}
 let sentinel=&(*root).children_list as *const PaneNode as *mut PaneNode;let mut at=(*root).children_list.next;let mut i=0;
 while !at.is_null()&&at!=sentinel&&i<500 {collect((at as *mut u8).sub(8) as *mut Pane,depth+1,out);at=(*at).next;i+=1;}
}
/// The match HUD's stock panes, found once per HUD layout. Walking the whole HUD every frame (with two String
/// allocations per pane) cost most of a frame and held Arena practice at 45 fps (TAIGA-1-US-172).
static STOCK_PANES:std::sync::Mutex<(usize,Vec<usize>)>=std::sync::Mutex::new((0,Vec::new()));
pub fn forget_stock_panes(){if let Ok(mut s)=STOCK_PANES.lock(){*s=(0,Vec::new());}}
pub unsafe fn draw(root:&Pane){
 let key=root as *const Pane as usize;let Ok(mut cached)=STOCK_PANES.lock() else{return;};
 // A cached pane that no longer carries a stock name means the layout was rebuilt: find them again.
 if cached.0!=key||cached.1.iter().any(|p|!stock_name(*p as *const Pane)){
  let mut panes=Vec::new();collect(root as *const Pane as *mut Pane,0,&mut panes);*cached=(key,panes);
 }
 for p in &cached.1{(*(*p as *mut Pane)).set_visible(false);}
 let count=cached.1.len() as u32;
 if count>0&&!STOCK.swap(true,Ordering::Relaxed){crate::arena_probe::record(86,0,[count as u64,0,0,0,0,0,0,0]);}
}
unsafe fn label(menu:usize,offset:usize,text:&str){let handle=p(menu+offset);if handle!=0{let pane=p(handle+0x10);if pane!=0{(*(pane as *mut TextBox)).set_text_string(text);}}}
/// The menu and help row last labelled: text is set again only when either changes (TAIGA-1-US-172).
static LABELLED:core::sync::atomic::AtomicU64=core::sync::atomic::AtomicU64::new(u64::MAX);
pub unsafe fn draw_training(){
 if !super::arena::active(){return;}let menu=MENU.load(Ordering::Relaxed);if menu==0{return;}
 let pending=DRAFT.iter().any(|d|d.load(Ordering::Relaxed)!=u32::MAX);
 let shown=super::arena_menu::display_view();
 // The shared view's row (Quit Training is not in the main rows' list, so menu+0x7f0 can't say it).
 let row=if shown<64{(shown&31) as u32}else{w(menu+0x7f0)};
 // Also every 30 frames, in case the native menu rewrote one of these labels itself.
 let refresh=(crate::arena_probe::sim()/30) as u64;
 let key=(menu as u64)<<20^(row as u64)<<12^(pending as u64)<<11^(refresh&0x7ff)^(SHOWN_REV.load(Ordering::Relaxed) as u64)<<40^(cpu_count() as u64)<<62;
 // While the menu is open the game rewrites its row help and value texts on its own schedule; writing ours only now
 // and then left the two alternating on screen (TAIGA-1-US-193, the user: "trying to display 2 things at once"). So
 // while it is open, ours are written every frame, and only where they differ from the game's.
 let open=OPEN.load(Ordering::Relaxed);
 if LABELLED.swap(key,Ordering::Relaxed)==key&&!open{return;}
 let help=if pending{Some("Sending shared edit...")}else{match row{
  0=>Some(match cpu_count(){1=>"No. of CPUs (shared): CPU 1 is in. L/R: switch to CPU 2.",3=>"No. of CPUs (shared): CPU 2 is in. L/R: switch to CPU 1.",
   _=>"No. of CPUs (shared). With 1, L/R picks which CPU stays."}),
  1=>Some("Set each player's damage percent (shared). L/R: choose the player (P1, P2 humans; P3, P4 CPUs)."),
  3=>Some(if kb_doubles(){"Knockback Mode (shared): Doubles. Damage and knockback as in a 4-player match."}else{"Knockback Mode (shared): Singles. Damage and knockback as in a 1-on-1 (1.2x damage)."}),
  4=>Some(if both_cpus(){"Set each CPU's behavior (shared). L/R: choose the CPU (P3, P4). CPU (Lv.) is its fighter select level."}
   else{"Set the CPU's behavior (shared). CPU (Lv.) is its fighter select level."}),
  5=>Some("Items: not available online yet."),
  7=>Some("Speed (shared): slows both consoles together. 1 Frame is offline only."),
  13=>Some("Quit Training for both players and return to the Arena."),
  _=>None}};
 // Text references have their pane handle at +8; numeric references above
 // already name that handle. Do not mistake the reference vtable for a pane.
 if let Some(help)=help{label(menu,0x350,help);}
 // Row 3 is Knockback Mode online (TAIGA-1-US-215), as in offline Team Training: its value text (the game's On/Off).
 {let (now,old)=if kb_doubles(){("Doubles","Singles")}else{("Singles","Doubles")};label(menu,0x498+8,now);label(menu,0x4a8+8,old);}
 // The right-hand panel (status_R_numbers): Total Damage (num_00 + its decimal), Combo (num_01), Damage (num_02 + its
 // decimal), as Training writes them (FUN_71013e8d80); "--" until the first hit.
 if SHOWN[0].load(Ordering::Relaxed)==0{
  for offset in [0x2e8,0x308,0x318]{label(menu,offset+8,"--");}
  for offset in [0x2f8,0x328]{label(menu,offset+8,"");}
 }else{
  // Cut, not rounded, to one decimal, as Training does (1.575 reads 1.5, like the percent on the HUD).
  let split=|bits:u32|{let x=f32::from_bits(bits);let whole=x as i32;(format!("{}",whole),format!(".{}",((x-whole as f32)*10.0) as i32))};
  let (ti,td)=split(SHOWN[1].load(Ordering::Relaxed));let (di,dd)=split(SHOWN[2].load(Ordering::Relaxed));
  label(menu,0x2e8+8,&ti);label(menu,0x2f8+8,&td);label(menu,0x308+8,&format!("{}",SHOWN[0].load(Ordering::Relaxed)));
  label(menu,0x318+8,&di);label(menu,0x328+8,&dd);
  // The count's colour, once per new hit: animation 0x2d8 when the victim could have escaped, else 0x2c8 (FUN_71013e8d80).
  let rev=SHOWN_REV.load(Ordering::Relaxed);
  if COLOURED.swap(rev,Ordering::Relaxed)!=rev{
   let at=menu+if SHOWN[3].load(Ordering::Relaxed)!=0{0x2d8}else{0x2c8};
   if p(at+8)!=0{let play:unsafe extern "C" fn(f32,usize)=core::mem::transmute(base()+0x377aee0);play(1.0,at);}
  }
 }
}
pub fn install(){
 let signatures:[(usize,[u8;16]);14]=[
 (0x13e7710,[246,87,189,169,244,79,1,169,253,123,2,169,253,131,0,145]),
 (0x13e7cdc,[251,115,68,169,127,3,28,235,128,13,0,84,72,250,1,144]),
 (0x1bb9290,[255,195,6,209,252,103,22,169,248,95,23,169,246,87,24,169]),
 (0x3783c10,[255,3,1,209,246,87,1,169,244,79,2,169,253,123,3,169]),
 (0x3280b10,[255,67,1,209,248,95,1,169,246,87,2,169,244,79,3,169]),
 (0x3280000,[255,67,1,209,248,95,1,169,246,87,2,169,244,79,3,169]),
 (0x1bb9c00,[0xf3,0x0f,0x1e,0xf8,0xfd,0x7b,0x01,0xa9,0xfd,0x43,0x00,0x91,0x08,0x0c,0x40,0xf9]),
 (0x377aee0,[0xe8,0x0f,0x1c,0xfc,0xf6,0x57,0x01,0xa9,0xf4,0x4f,0x02,0xa9,0xfd,0x7b,0x03,0xa9]),
 (0x3771a80,[0xf6,0x57,0xbd,0xa9,0xf4,0x4f,0x01,0xa9,0xfd,0x7b,0x02,0xa9,0xfd,0x83,0x00,0x91]),
 (0x13b3ed0,[0x1f,0x25,0,0x71,0x60,0,0,0x54,0x7f,0x82,0x25,0x39,0x7f,0xe2,0x26,0x39]),
 (0x13e8a60,[0xf6,0x57,0xbd,0xa9,0xf4,0x4f,1,0xa9,0xfd,0x7b,2,0xa9,0xfd,0x83,0,0x91]),
 (0x1bbacc0,[0xfc,0x67,0xbb,0xa9,0xf8,0x5f,1,0xa9,0xf6,0x57,2,0xa9,0xf4,0x4f,3,0xa9]),
 (0x6b82b0,[0xe8,0x5f,2,0xd0,8,0xed,0x47,0xf9,0x88,1,0,0xb4,0,0x2c,0x40,0xf9]),
 (0x6b8400,[0xf5,0x0f,0x1d,0xf8,0xf4,0x4f,1,0xa9,0xfd,0x7b,2,0xa9,0xfd,0x83,0,0x91])];
 if signatures.iter().all(|(o,s)|s.iter().enumerate().all(|(i,v)|unsafe{b(base()+o+i)==*v})){skyline::install_hooks!(enable,arena_native_update,item_catalogue,item_available);NATIVE_HOOKED.store(true,Ordering::Relaxed);}
}
