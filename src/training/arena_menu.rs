//! Local profile UI; only synchronized, ordered commands mutate CPU profiles.
use core::sync::atomic::{AtomicBool,AtomicI32,AtomicU32,AtomicU64,Ordering};
use smash::app::{BattleObjectModuleAccessor,lua_bind::*};
use smash::lib::lua_const::*;
use crate::common::input::{SomeControllerStruct,MappedInputs,Buttons};
use training_mod_consts::{MashTrigger,SubMenuTrait,Action,Shield,CpuProfile,PROFILES,MENU,refresh_current_profile};
use training_mod_sync::*;
use training_mod_tui::{SubMenu,SubMenuType,InputControl,StatefulTable,Toggle};
use super::arena_wire::{self,Field,Decoder,Session,Sender,Applied,ACTION_NAMES};
const MAX:AtomicU32=AtomicU32::new(u32::MAX);const EMPTY:AtomicU64=AtomicU64::new(0);
static OPEN:AtomicBool=AtomicBool::new(false);
/// The console (local player index) whose player opened the TUI; -1 when closed. As offline, only that player drives
/// the TUI and loses fighter input while it is open (TAIGA-1-US-173).
static OWNER:AtomicI32=AtomicI32::new(-1);
/// Frames + has been held, per local player. As offline (button_config): a tap under HOLD_FRAMES toggles the vanilla
/// Training menu, holding HOLD_FRAMES opens the TUI.
static PLUS_FRAMES:[AtomicU32;2]=[AtomicU32::new(0),AtomicU32::new(0)];
const HOLD_FRAMES:u32=10;
static OPEN_HELD:AtomicBool=AtomicBool::new(false);
static TUI_INPUT:RwLock<arena_wire::EpochMenuButtons>=RwLock::new(arena_wire::EpochMenuButtons::new());
static TARGET:AtomicU32=AtomicU32::new(0);
static PAGE:AtomicU32=AtomicU32::new(0);
static SESSION_ROW:AtomicU32=AtomicU32::new(0);
static CONFIRM_EXIT:AtomicBool=AtomicBool::new(false);
static LOCAL:AtomicI32=AtomicI32::new(-1);
static OUTBOX:RwLock<arena_wire::Outbox>=RwLock::new(arena_wire::Outbox{items:std::collections::VecDeque::new()});
static VIEW_DRAFT:AtomicU32=AtomicU32::new(u32::MAX);
static SENDER:RwLock<Sender>=RwLock::new(Sender::new());
static SESSION:RwLock<Session>=RwLock::new(Session::new());
static DECODERS:RwLock<[Decoder;2]>=RwLock::new([Decoder::new();2]);
static QUEUE:[[AtomicU64;8];2]=[[EMPTY;8],[EMPTY;8]];
static LAST_COMMIT:AtomicU32=AtomicU32::new(u32::MAX);
static LAST_CLOCK:AtomicU32=AtomicU32::new(0);
static LAST_CPU:[AtomicU32;2]=[MAX;2];
static LAST_GUARD_AUDIT:[AtomicU32;2]=[MAX;2];
static FLAGS:[AtomicI32;2]=[AtomicI32::new(0),AtomicI32::new(0)];
static DIRTY:[AtomicBool;2]=[AtomicBool::new(true),AtomicBool::new(true)];
static MISSING_PLAYER:[AtomicBool;2]=[AtomicBool::new(false),AtomicBool::new(false)];
static TRIGGERS:LazyLock<RwLock<SubMenu<'static>>>=LazyLock::new(||{
 let mut menu=MashTrigger::to_submenu("Mash Triggers","mash_triggers","",SubMenuType::ToggleMultiple,false);
 menu.toggles=StatefulTable::with_items(17,1,menu.toggles.as_vec());RwLock::new(menu)
});
static ACTIONS:LazyLock<RwLock<SubMenu<'static>>>=LazyLock::new(||{
 let mut menu=Action::to_submenu("Mash Action","mash_state","",SubMenuType::ToggleSingle,false);
 menu.toggles=StatefulTable::with_items(ACTION_NAMES.len(),1,ACTION_NAMES.iter().map(|title|Toggle{title,value:0,max:1}).collect());RwLock::new(menu)
});
fn ui(page:u32)->&'static RwLock<SubMenu<'static>>{if page==0{&TRIGGERS}else{&ACTIONS}}
fn action(index:u8)->Action{
 [Action::empty(),Action::JAB,Action::F_TILT,Action::U_TILT,Action::D_TILT,Action::F_SMASH,Action::U_SMASH,Action::D_SMASH,Action::NEUTRAL_B,Action::SIDE_B,Action::UP_B,Action::DOWN_B,Action::GRAB,Action::JUMP,Action::SPOT_DODGE,Action::ROLL_F,Action::ROLL_B,Action::NAIR,Action::FAIR,Action::BAIR,Action::UAIR,Action::DAIR][index as usize]
}
fn record(op:u32,entry:u32,v:[u64;8]){crate::arena_probe::record(op,entry,v);}

/// The menu options' random picks (byteflags' get_random: a setting with several options, weighted) draw from rand's
/// thread_rng, which each console seeds from its own OS entropy: two consoles picked different mash actions from the same
/// state and the game's sync check ended the match (No Contest, TAIGA-1-US-174). In Arena practice every thread that
/// picks gets, at its first CPU hook of the session, a generator seeded from the game's own synchronized stream at that
/// same simulation point on both consoles, and never reseeded (threshold 0). Ported from US-174 f0c4d70 (TAIGA-1-US-177).
static RNG_EPOCH:AtomicU32=AtomicU32::new(0);
std::thread_local!{static THREAD_EPOCH:core::cell::Cell<u32>=core::cell::Cell::new(0);}
pub fn ensure_rng(entry:i32){
 let epoch=RNG_EPOCH.load(Ordering::Relaxed);if epoch==0{return;}
 if THREAD_EPOCH.with(|c|c.replace(epoch))==epoch{return;}
 use rand::SeedableRng;
 let a=unsafe{smash::app::sv_math::rand(smash::hash40("fighter"),i32::MAX)} as u32 as u64;
 let b=unsafe{smash::app::sv_math::rand(smash::hash40("fighter"),i32::MAX)} as u32 as u64;
 let mut x=(a<<32)|b;let mut seed=[0u8;32];
 for chunk in seed.chunks_mut(8){x=x.wrapping_add(0x9E3779B97F4A7C15);let mut z=x;z=(z^(z>>30)).wrapping_mul(0xBF58476D1CE4E5B9);z=(z^(z>>27)).wrapping_mul(0x94D049BB133111EB);chunk.copy_from_slice(&(z^(z>>31)).to_le_bytes());}
 // rand 0.7.4 (the skyline-rs fork): ThreadRng is one Rc<UnsafeCell<ReseedingRng<ChaCha12Core, OsRng>>> (see
 // partner::test_script::fresh_rng_if_due).
 type Inner=rand::rngs::adapter::ReseedingRng<rand_chacha::ChaCha12Core,rand::rngs::OsRng>;
 let rc:std::rc::Rc<core::cell::UnsafeCell<Inner>>=unsafe{core::mem::transmute(rand::thread_rng())};
 unsafe{*rc.get()=Inner::new(rand_chacha::ChaCha12Core::from_seed(seed),0,rand::rngs::OsRng);}
 record(125,entry as u32,[epoch as u64,crate::arena_probe::sim() as u64,(a<<32)|b,unsafe{skyline::nn::os::GetCurrentThread()} as u64,0,0,0,0]);
}

pub fn begin(){
 super::ledge::begin_arena();
 *lock_write(&TUI_INPUT)=arena_wire::EpochMenuButtons::new();
 super::arena_ui::begin();
 SESSION_ROW.store(0,Ordering::Relaxed);CONFIRM_EXIT.store(false,Ordering::Relaxed);
 for page in 0..2 {lock_write(ui(page)).toggles.select(0,0);}
 OPEN.store(false,Ordering::Relaxed);OPEN_HELD.store(false,Ordering::Relaxed);
 LOCAL.store(-1,Ordering::Relaxed);TARGET.store(0,Ordering::Relaxed);PAGE.store(0,Ordering::Relaxed);
 *lock_write(&OUTBOX)=arena_wire::Outbox::default();VIEW_DRAFT.store(u32::MAX,Ordering::Relaxed);
 *lock_write(&SENDER)=Sender::new();*lock_write(&SESSION)=Session::new();*lock_write(&DECODERS)=[Decoder::new();2];
 for cells in &QUEUE {for c in cells {c.store(0,Ordering::Relaxed);}}
 LAST_COMMIT.store(u32::MAX,Ordering::Relaxed);LAST_CLOCK.store(0,Ordering::Relaxed);
 // A new seed for the random picks: each thread that picks takes it at its first CPU hook (ensure_rng).
 let e=RNG_EPOCH.load(Ordering::Relaxed).wrapping_add(1);RNG_EPOCH.store(if e==0{1}else{e},Ordering::Relaxed);
 for i in 0..2 {LAST_CPU[i].store(u32::MAX,Ordering::Relaxed);FLAGS[i].store(0,Ordering::Relaxed);DIRTY[i].store(true,Ordering::Relaxed);MISSING_PLAYER[i].store(false,Ordering::Relaxed);
  let mut p=CpuProfile::default();p.mash_state=action(1);p.mash_triggers=MashTrigger::empty();p.follow_up=Action::empty();lock_write(&PROFILES)[i]=p;
 }
 let mut m=lock_write(&MENU);m.cpu_profile_assign[1]=0;m.cpu_profile_assign[2]=1;
}
pub fn finish(){OPEN.store(false,Ordering::Relaxed);OWNER.store(-1,Ordering::Relaxed);for f in &PLUS_FRAMES{f.store(0,Ordering::Relaxed);}lock_write(&SENDER).pending=None;}
pub fn exiting()->bool{read(&SESSION).exiting}
pub fn paused()->bool{read(&SESSION).paused}
pub fn is_open()->bool{OPEN.load(Ordering::Relaxed)}
fn load_values(ui:&mut SubMenu<'static>,page:u32,p:arena_wire::Profile){
 for (i,t) in ui.toggles.iter_mut().enumerate(){if let Some(t)=t {t.value=if page==0{((p.triggers>>i)&1) as u8}else{(p.action as usize==i) as u8};}}
}
pub unsafe fn mapping(idx:i32,s:&mut SomeControllerStruct,out:&mut MappedInputs)->bool {
 if !super::arena::active()||!(0..2).contains(&idx){return false;}
 super::arena_pause::mapping_trace();
 LOCAL.store(idx,Ordering::Relaxed);
 let c=&mut *s.controller;super::arena_native_menu::pad(c.controller_id);let b=c.current_buttons;let down=c.just_down;
 let (edges,repeat)=lock_write(&TUI_INPUT).sample(super::arena_native_menu::input_epoch(),u32::from_le_bytes(b.into_bytes()));
 let menu_down=crate::common::input::ButtonBitfield::from_bytes((edges|repeat).to_le_bytes());
 let chord=b.b()&&b.dpad_up();let was=OPEN_HELD.swap(chord,Ordering::Relaxed);
 let state=read(&SESSION);
 // + as offline: count the hold; a hold of HOLD_FRAMES opens the TUI, a shorter press toggles the vanilla menu on release.
 let held_frames=if b.plus()&&!state.exiting{PLUS_FRAMES[idx as usize].fetch_add(1,Ordering::Relaxed)+1}else{0};
 let released=if b.plus(){0}else{PLUS_FRAMES[idx as usize].swap(0,Ordering::Relaxed)};
 let hold_open=held_frames==HOLD_FRAMES&&!is_open();
 if (chord&&!was||hold_open)&&!is_open(){OPEN.store(true,Ordering::Relaxed);OWNER.store(idx,Ordering::Relaxed);record(60,idx as u32,[1,hold_open as u64,0,0,0,0,0,0]);}
 let open=is_open();
 let owner=OWNER.load(Ordering::Relaxed)==idx;
 if released>0&&released<HOLD_FRAMES&&!state.exiting&&!open {
  let sender=lock_write(&SENDER);let mut queue=lock_write(&OUTBOX);
  let target=!queue.desired(&sender,0,Field::Control,0).map_or(state.paused,|v|v.1);
  if queue.push(&sender,0,Field::Control,0,target){record(74,idx as u32,[target as u64,0,0,0,0,0,0,0]);}
 }
 if open&&owner&&!chord&&!state.exiting {
  if menu_down.b(){if !CONFIRM_EXIT.swap(false,Ordering::Relaxed){OPEN.store(false,Ordering::Relaxed);OWNER.store(-1,Ordering::Relaxed);record(60,idx as u32,[0,0,0,0,0,0,0,0]);}}
  if menu_down.x(){TARGET.fetch_xor(1,Ordering::Relaxed);}
  if menu_down.y(){PAGE.store((PAGE.load(Ordering::Relaxed)+1)%4,Ordering::Relaxed);CONFIRM_EXIT.store(false,Ordering::Relaxed);}
  let target=TARGET.load(Ordering::Relaxed) as usize;let page=PAGE.load(Ordering::Relaxed);
  if page==2 {
   if !CONFIRM_EXIT.load(Ordering::Relaxed)&&(menu_down.dpad_up()||menu_down.dpad_down()){SESSION_ROW.fetch_xor(1,Ordering::Relaxed);}
   if menu_down.a(){
    let exit=SESSION_ROW.load(Ordering::Relaxed)==1;
    if exit&&!CONFIRM_EXIT.swap(true,Ordering::Relaxed){}else{
     let sender=lock_write(&SENDER);
     if lock_write(&OUTBOX).push(&sender,0,Field::Control,exit as u16,exit||!state.paused){record(78,idx as u32,[exit as u64,0,0,0,0,0,0,0]);CONFIRM_EXIT.store(false,Ordering::Relaxed);}
    }
   }
  }else if page==3 {
   if menu_down.a(){
    let sender=lock_write(&SENDER);let mut queue=lock_write(&OUTBOX);
    let held=queue.desired(&sender,target as u8,Field::Shield,22).map_or(state.profiles[target].shield_hold,|v|v.1);
    queue.push(&sender,target as u8,Field::Shield,22,!held);
   }
  }else{
  let mut menu=lock_write(ui(page));load_values(&mut menu,page,state.profiles[target]);
  if menu_down.dpad_up(){menu.on_up();}if menu_down.dpad_down(){menu.on_down();}
  if menu_down.a(){
   let index=menu.toggles.state.selected_row().unwrap_or(0);
   let field=if page==0{Field::Trigger}else{Field::Action};
   let sender=lock_write(&SENDER);let mut queue=lock_write(&OUTBOX);
   let on=page!=0||!queue.desired(&sender,target as u8,field,index as u16).map_or(state.profiles[target].triggers&(1<<index)!=0,|v|v.1);
   queue.push(&sender,target as u8,field,index as u16,on);
  }
 }
 }
 if (chord&&!was&&owner)||hold_open||(open&&owner&&(menu_down.b()||menu_down.x()||menu_down.y()||menu_down.dpad_up()||menu_down.dpad_down()||menu_down.a())) {
  let page=PAGE.load(Ordering::Relaxed);let row=if page==2{SESSION_ROW.load(Ordering::Relaxed)}else if page==3{0}else{lock_read(ui(page)).toggles.state.selected_row().unwrap_or(0) as u32};
  let value=if is_open(){256|row|(page<<5)|(TARGET.load(Ordering::Relaxed)<<7)|((CONFIRM_EXIT.load(Ordering::Relaxed) as u32)<<9)}else{0};
  submit_view(value as u16);
 }
 if state.paused&&!open&&!state.exiting&&!chord{super::arena_native_menu::input(c);}
 if state.ready(){let mut sender=lock_write(&SENDER);let before=sender.pending;lock_write(&OUTBOX).dispatch(&mut sender);if before.is_none(){if let Some(p)=sender.pending{record(97,idx as u32,[p.word() as u64,p.field as u64,p.index as u64,p.cpu as u64,0,0,0,0]);}}}
 let sender=lock_write(&SENDER);let sym=if crate::arena_probe::sim()>=180{sender.output()}else{0};let transmitting=sender.transmitting();
 // Fighter input stops while: this player drives the TUI, a shared command is in flight, the vanilla menu is open
 // (for everyone, as offline), the session is exiting, or + is down (it opens a menu, never reaches a fighter).
 if open&&owner||transmitting||chord||state.paused||state.exiting||b.plus()||released>0 {
  *out=MappedInputs::empty();
  if sym!=0 {out.buttons=if sym>>16==1{Buttons::APPEAL_HI|Buttons::APPEAL_SL|Buttons::APPEAL_SR}else{Buttons::APPEAL_LW|Buttons::APPEAL_SL|Buttons::APPEAL_SR};
   let bytes=sym.to_le_bytes();out.lstick_x=bytes[0] as i8;out.lstick_y=bytes[1] as i8;out.rstick_x=0;out.rstick_y=0;
  }
  return true;
 }false
}
pub unsafe fn symbol(b:&mut BattleObjectModuleAccessor)->u8{
 let mut out=0;for (i,k) in [*CONTROL_PAD_BUTTON_APPEAL_HI,*CONTROL_PAD_BUTTON_APPEAL_LW,*CONTROL_PAD_BUTTON_APPEAL_S_L,*CONTROL_PAD_BUTTON_APPEAL_S_R].iter().enumerate(){if ControlModule::check_button_on(b,*k){out|=1<<i;}}out
}
pub unsafe fn tick(_b:&mut BattleObjectModuleAccessor,entry:i32,sim:u32){
 // Sudden Death reuses simulation counters without a fresh Arena setup.
 // Reset only CPU caches; agreed-input clock and wire sequences continue.
 let previous=LAST_CLOCK.swap(sim,Ordering::Relaxed);
 if previous!=0&&sim>previous.saturating_add(1){record(73,entry as u32,[previous as u64,sim as u64,0,0,0,0,0,0]);}
 if previous>sim {
  for i in 0..2 {LAST_CPU[i].store(u32::MAX,Ordering::Relaxed);FLAGS[i].store(0,Ordering::Relaxed);DIRTY[i].store(true,Ordering::Relaxed);}
  record(70,0,[previous as u64,sim as u64,read(&SESSION).signature() as u64,0,0,0,0,0]);
 }
 // CPU cache lifecycle remains tied to simulation; wire decoding uses the
 // native agreed-input clock below, which must keep running during pause.
}
pub unsafe fn network_tick(symbols:[u32;2],sim:u32){
 let local=LOCAL.load(Ordering::Relaxed);
 if (0..2).contains(&local)&&crate::arena_probe::sim()>=180 {
  let mut sender=lock_write(&SENDER);let before=sender.tick;let attempts=sender.attempts;
  sender.observe(symbols[local as usize]);
  if sender.tick!=before {record(61,local as u32,[sender.output() as u64,sender.tick as u64,sender.pending.map_or(0,|p|p.word()) as u64,sender.attempts as u64,sim as u64,symbols[local as usize] as u64,0,0]);}
  if sender.attempts!=attempts{record(68,local as u32,[sender.attempts as u64,0,sender.pending.map_or(0,|p|p.word()) as u64,sim as u64,0,0,0,0]);}
 }

 for entry in 0..2 {
  let decoded=lock_write(&DECODERS)[entry].push(symbols[entry],sim);
  if let Some(p)=decoded {let due=sim+2;
   QUEUE[entry][due as usize%8].store(((due as u64)<<32)|p.word() as u64,Ordering::Relaxed);
   record(62,entry as u32,[due as u64,p.cpu as u64,p.index as u64,p.on as u64,p.word() as u64,p.field as u64,p.seq as u64,0]);
  }
 }
 // Apply every due batch once, source 0 then source 1, before CPU commands.
 if LAST_COMMIT.swap(sim,Ordering::Relaxed)==sim{return;}
 for src in 0..2 {
  if let Some(p)=arena_wire::take_due(&QUEUE[src][sim as usize%8],sim){
   let (result,state)={let mut state=lock_write(&SESSION);let result=state.apply(src,p);(result,*state)};
   match result {
    Applied::ItemView=>{super::arena_native_menu::item_view(p.cpu,p.index);record(100,src as u32,[p.cpu as u64,p.index as u64,sim as u64,p.seq as u64,state.signature() as u64,0,0,0]);},
    Applied::ItemSpawn=>{super::arena_native_menu::spawn(src,p.cpu,p.index,sim,state.item_serial);},
    Applied::Edit{old,new}=>{
     let i=p.cpu as usize;let profile=state.profiles[i];
     let vals:Vec<u8>=(0..17).map(|j|((profile.triggers>>j)&1) as u8).collect();
     {let mut profiles=lock_write(&PROFILES);profiles[i].mash_triggers=serde_json::from_value(serde_json::json!(vals)).unwrap();profiles[i].mash_state=action(profile.action);profiles[i].shield_state=if profile.shield_hold{Shield::HOLD}else{Shield::NONE};}
     DIRTY[i].store(true,Ordering::Relaxed);
     record(63,src as u32,[i as u64,p.index as u64,p.on as u64,old as u64,new as u64,sim as u64,p.field as u64,p.seq as u64]);
    },
    Applied::View{value}=>{if LOCAL.load(Ordering::Relaxed)!=src as i32{OWNER.store(if value&256!=0{src as i32}else{-1},Ordering::Relaxed);apply_view(value);}record(92,src as u32,[value as u64,sim as u64,p.seq as u64,state.signature() as u64,0,0,0,0]);},
    Applied::Native{old,new}=>{super::arena_native_menu::agreed(p.cpu,new);record(88,src as u32,[p.cpu as u64,old as u64,new as u64,sim as u64,p.seq as u64,state.signature() as u64,0,0]);},
    Applied::Exit{first}=>{if first{super::arena_session::request_exit();}record(79,src as u32,[first as u64,sim as u64,p.seq as u64,state.signature() as u64,0,0,0,0]);},
    // The vanilla menu no longer pauses the game (offline it doesn't): input stops instead, in mapping (TAIGA-1-US-173).
    Applied::Pause{old,new}=>{record(75,src as u32,[old as u64,new as u64,sim as u64,p.seq as u64,state.signature() as u64,0,0,0]);},
    _=>record(66,src as u32,[match result{Applied::Hello=>1,Applied::Duplicate=>2,_=>3},p.word() as u64,state.ready() as u64,p.seq as u64,0,0,0,0]),
   }
   if result!=Applied::Rejected&&LOCAL.load(Ordering::Relaxed)==src as i32 {
    let mut sender=lock_write(&SENDER);let matching=sender.pending==Some(p);sender.acknowledge(p);
    if matching&&p.field==Field::View{let _=VIEW_DRAFT.compare_exchange(p.index as u32,u32::MAX,Ordering::Relaxed,Ordering::Relaxed);}
    if matching&&p.field==Field::Native{super::arena_native_menu::acknowledged(p.cpu,p.index);}
   }
   record(67,src as u32,[state.signature() as u64,state.profiles[0].triggers as u64,state.profiles[1].triggers as u64,state.profiles[0].action as u64,state.profiles[1].action as u64,state.next[0] as u64,state.next[1] as u64,state.ready() as u64]);
  }
 }
 super::arena_native_menu::item_audit(sim);
}
pub unsafe fn commands(b:&mut BattleObjectModuleAccessor,cat:i32)->i32 {
 if cat!=FIGHTER_PAD_COMMAND_CATEGORY1{return 0;}
 let entry=WorkModule::get_int(b,*FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);if !(2..4).contains(&entry){return 0;}
 let i=entry as usize-2;let sim=crate::arena_probe::sim();if LAST_CPU[i].swap(sim,Ordering::Relaxed)==sim{return FLAGS[i].load(Ordering::Relaxed);}
 // Arena can destroy P1 before its end-battle callback while CPUs still query
 // commands. The local Training mash path assumes P1 exists for distance tests.
 // Yield to native AI during that gap (also safe during temporary despawn),
 // and clear the mash queue before re-entering if the fighter returns.
 let player=crate::common::try_get_module_accessor(training_mod_consts::FighterId::Player);
 #[cfg(feature="arena_transition_fixture")]
 let player=super::arena::regression_player(player,sim);
 if player.map_or(true,|p|p.is_null()){
  FLAGS[i].store(0,Ordering::Relaxed);DIRTY[i].store(true,Ordering::Relaxed);
  if !MISSING_PLAYER[i].swap(true,Ordering::Relaxed){record(69,entry as u32,[1,player.is_some() as u64,0,0,0,0,0,0]);}
  return 0;
 }
 if MISSING_PLAYER[i].swap(false,Ordering::Relaxed){record(69,entry as u32,[0,0,0,0,0,0,0,0]);}
 ensure_rng(entry);
 super::set_current_entry_id(b);refresh_current_profile(entry);if DIRTY[i].swap(false,Ordering::Relaxed){super::mash::full_reset();}
 let state=read(&SESSION);let profile=state.profiles[i];
 let flag=if profile.action==0 {0}else{super::mash::get_command_flag_cat(b,cat)};FLAGS[i].store(flag,Ordering::Relaxed);if i==0 {super::frame_counter::tick_ingame();}
 // The dedicated DTM handlers consume the same synchronized CPU profile.
 // Keep their state updates on the Arena command path, after entry/profile
 // selection, so each CPU advances once per agreed simulation frame.
 if cat==FIGHTER_PAD_COMMAND_CATEGORY1 {
  super::shield::arena_tick(b);
  super::ledge::arena_tick(b);
  // Narrow status observer for hardware: the regular fighter probe samples
  // every 10 frames and can miss short GuardDamage windows. Capture exact
  // current/previous GuardDamage frames without changing CPU inputs.
  let status=StatusModule::status_kind(b);
  let previous=StatusModule::prev_status_kind(b,0);
  if status==FIGHTER_STATUS_KIND_GUARD_DAMAGE||previous==FIGHTER_STATUS_KIND_GUARD_DAMAGE {
   if LAST_GUARD_AUDIT[i].swap(sim,Ordering::Relaxed)!=sim {
    record(119,entry as u32,[sim as u64,status as u64,previous as u64,
     profile.triggers as u64,profile.action as u64,0,0,0]);
   }
  }
 }
 if sim%10==0 {record(64,entry as u32,[profile.triggers as u64,flag as u32 as u64,StatusModule::status_kind(b) as u64,profile.action as u64,state.signature() as u64,MotionModule::motion_kind(b),0,0]);}flag
}
pub unsafe fn aerial_kind(b:&mut BattleObjectModuleAccessor,original:i32)->i32 {
 if !super::arena::active(){return original;}
 let entry=WorkModule::get_int(b,*FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
 if !(2..4).contains(&entry){return original;}
 let state=read(&SESSION);let selected=state.profiles[entry as usize-2].action;
 if !state.ready()||state.exiting||!(17..22).contains(&selected){return original;}
 ensure_rng(entry);
 super::set_current_entry_id(b);refresh_current_profile(entry);
 let kind=super::mash::get_attack_air_kind(b).unwrap_or(original);
 record(113,entry as u32,[selected as u64,original as u32 as u64,kind as u32 as u64,StatusModule::status_kind(b) as u64,MotionModule::motion_kind(b),0,0,0]);
 kind
}
pub fn lines()->Vec<String>{
 if exiting(){return vec![String::from("Exiting Training..."),String::from("Returning both players to the Arena")];}
 if PAGE.load(Ordering::Relaxed)==2&&is_open(){let row=SESSION_ROW.load(Ordering::Relaxed);let state=read(&SESSION);return vec![String::from("Training Session / No time limit"),String::from("Up/Down A Select | Y Page | B Back"),
  if CONFIRM_EXIT.load(Ordering::Relaxed){String::from("Exit for both players? A Confirm | B Cancel")}else{String::from("Changes apply to both players")},
  format!("{} {}",if row==0{">"}else{" "},if state.paused{"Close Training Menu"}else{"Open Training Menu"}),format!("{} Exit Training",if row==1{">"}else{" "})];}
 if PAGE.load(Ordering::Relaxed)==3&&is_open(){let target=TARGET.load(Ordering::Relaxed) as usize;let state=read(&SESSION);let profile=state.profiles[target];let status=if lock_read(&SENDER).pending.is_some(){String::from("Awaiting shared edit")}else{String::from("Applied to both players")};return vec![format!("CPU {}: Shield",target+1),String::from("A Toggle | X CPU | Y Page | B Back"),status,format!("{} [{}] Hold Shield",if profile.shield_hold{">"}else{">"},if profile.shield_hold{"x"}else{" "})];}

 if !is_open()&&paused(){return vec![String::from("Training Menu | + Close | Hold + Mod Menu")];}
 let target=TARGET.load(Ordering::Relaxed) as usize;let page=PAGE.load(Ordering::Relaxed);let state=read(&SESSION);let mut menu=lock_write(ui(page));load_values(&mut menu,page,state.profiles[target]);
 let selected=menu.toggles.state.selected_row().unwrap_or(0);let sender=lock_write(&SENDER);
 let status=if sender.failed {String::from("Waiting for agreed input; automatic recovery")}
  else if let Some(p)=sender.pending{format!("Awaiting {} / attempt {}",if p.field==Field::Hello{"peer setup"}else{"shared edit"},sender.attempts)}
  else if !state.ready(){if crate::arena_probe::sim()>=900 {String::from("Peer setup missing / mismatched; edits disabled")}else{String::from("Waiting for compatible peer setup...")}}
  else{format!("Applied | Action: {}",ACTION_NAMES[state.profiles[target].action as usize])};
 let mut lines=vec![format!("{} / CPU {} / {}",if state.paused{"Menu open"}else{"Arena"},target+1,if page==0{"Mash Triggers"}else{"Mash Action"}),String::from("Up/Down A Set | X CPU | Y Page | B Close"),status];
 for (i,t) in menu.toggles.iter().enumerate(){lines.push(format!("{} [{}] {}",if selected==i {">"}else{" "},if t.value!=0 {"x"}else{" "},t.title));}lines
}

// Native UI submits intent; the engine is changed only by agreed network commands.
pub fn native_submit(row:u8,value:u16)->bool{
 let state=read(&SESSION);if !state.ready()||state.exiting{return false;}
 let sender=lock_write(&SENDER);lock_write(&OUTBOX).push(&sender,row,Field::Native,value,true)
}
pub fn native_values()->[u16;4]{read(&SESSION).native}
pub fn presentation()->(u16,[arena_wire::Profile;2]){(display_view(),read(&SESSION).profiles)}
pub fn display_view()->u16{let v=VIEW_DRAFT.load(Ordering::Relaxed);if v==u32::MAX{read(&SESSION).view}else{v as u16}}
pub fn native_exit()->bool{
 let state=read(&SESSION);if state.exiting{return true;}if !state.ready(){return false;}
 let sender=lock_read(&SENDER);lock_write(&OUTBOX).push(&sender,0,Field::Control,1,true)
}

pub fn submit_view(value:u16){if value!=64&&!arena_wire::view_valid(value){return;}record(96,LOCAL.load(Ordering::Relaxed) as u32,[value as u64,0,0,0,0,0,0,0]);VIEW_DRAFT.store(value as u32,Ordering::Relaxed);let sender=lock_read(&SENDER);lock_write(&OUTBOX).push(&sender,0,Field::View,value,true);}
pub fn item_submit(category:u8,index:u16,spawn:bool)->bool{
 let state=read(&SESSION);if !state.ready()||state.exiting||!state.paused{return false;}
 let sender=lock_read(&SENDER);lock_write(&OUTBOX).push(&sender,category,if spawn{Field::ItemSpawn}else{Field::ItemView},index,true)
}
fn apply_view(value:u16){
 let draft=VIEW_DRAFT.load(Ordering::Relaxed);if draft!=u32::MAX&&draft!=value as u32{return;}
 let open=value&256!=0;OPEN.store(open,Ordering::Relaxed);
 if open {let page=((value>>5)&3) as u32;PAGE.store(page,Ordering::Relaxed);TARGET.store(((value>>7)&1) as u32,Ordering::Relaxed);CONFIRM_EXIT.store(value&512!=0,Ordering::Relaxed);let row=(value&31) as usize;if page==2{SESSION_ROW.store(row as u32,Ordering::Relaxed);}else if page<2{lock_write(ui(page)).toggles.select(row,0);}}
 else{super::arena_native_menu::shared_view(value);}
}
