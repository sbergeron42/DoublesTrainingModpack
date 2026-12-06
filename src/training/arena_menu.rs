//! Arena practice's mod menu is Build 5's offline TUI (TAIGA-1-US-174). Only the player who opened it drives it, on their
//! own console; the other player keeps playing. A row that changes Arena gameplay (`arena_wire::ROWS`) goes out as wire
//! commands and changes PROFILES only when applied, on both consoles on the same frame. Rows Arena can't run are greyed
//! with a reason (`disabled_reason`) and keep their value. The rest (Auto-Update) stay on this console.
use core::sync::atomic::{AtomicBool,AtomicI32,AtomicU32,AtomicU64,Ordering};
use smash::app::{BattleObjectModuleAccessor,lua_bind::*};
use smash::lib::lua_const::*;
use crate::common::input::{SomeControllerStruct,MappedInputs,Buttons,ButtonBitfield};
use crate::common::menu::{QUICK_MENU_APP,QUICK_MENU_ACTIVE,MENU_RECEIVED_INPUT};
use training_mod_consts::{CpuProfile,PROFILES,MENU,refresh_current_profile};
use training_mod_sync::*;
use training_mod_tui::{AppPage,SubMenu,MAX_CPU_SLOTS};
use super::arena_wire::{self,Field,Decoder,Session,Sender,Applied,RowValues,ROWS,ROW_COUNT,row_of,row_packet};
const MAX:AtomicU32=AtomicU32::new(u32::MAX);const EMPTY:AtomicU64=AtomicU64::new(0);
/// This console's player has the TUI open.
static OPEN:AtomicBool=AtomicBool::new(false);
/// The other console's player has theirs open (a View command): shown as one line, nothing else.
static REMOTE_OPEN:AtomicBool=AtomicBool::new(false);
/// The local player index that opened the TUI; -1 when closed. As offline, only that player drives the TUI and loses
/// fighter input while it is open (TAIGA-1-US-173).
static OWNER:AtomicI32=AtomicI32::new(-1);
/// Frames + has been held, per local player. As offline (button_config): a tap under HOLD_FRAMES toggles the vanilla
/// Training menu, holding HOLD_FRAMES opens the TUI.
static PLUS_FRAMES:[AtomicU32;2]=[AtomicU32::new(0),AtomicU32::new(0)];
const HOLD_FRAMES:u32=10;
static OPEN_HELD:AtomicBool=AtomicBool::new(false);
static TUI_INPUT:RwLock<arena_wire::EpochMenuButtons>=RwLock::new(arena_wire::EpochMenuButtons::new());
/// The buttons held at the last UI epoch, for the releases the TUI's Y needs.
static LAST_EPOCH:AtomicU32=AtomicU32::new(u32::MAX);
static LAST_HELD:AtomicU32=AtomicU32::new(0);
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
/// This console's saved shared rows of profiles 1 and 2 at the start, before both consoles start from the defaults.
/// P1's console sends the ones that differ (`send_start`).
static SAVED:RwLock<[[RowValues;ROW_COUNT];2]>=RwLock::new([[[0;32];ROW_COUNT];2]);
static START_SENT:AtomicBool=AtomicBool::new(false);
/// Each CPU's profile choice before Arena fixed it (CPU 1 = profile 1, CPU 2 = profile 2); put back at the end.
static SAVED_ASSIGN:RwLock<Option<[u8;MAX_CPU_SLOTS]>>=RwLock::new(None);
const ARENA_ASSIGN:[u8;MAX_CPU_SLOTS]=[0,0,1];
/// An applied Row changed PROFILES: the open TUI reloads its profile tabs once nothing of this console is in flight.
static RELOAD:AtomicBool=AtomicBool::new(false);
/// The wire's row table matches this build's profile rows (counts); edits are off when it doesn't.
static CATALOGUE_OK:AtomicBool=AtomicBool::new(false);
fn record(op:u32,entry:u32,v:[u64;8]){crate::arena_probe::record(op,entry,v);}

/// A profile's shared rows, as the TUI saves them: each row's toggle values.
fn rows_of(p:&CpuProfile)->[RowValues;ROW_COUNT]{
 let mut out=[[0;32];ROW_COUNT];let v=serde_json::to_value(p).unwrap_or_default();
 for (i,row) in ROWS.iter().enumerate(){
  if let Some(a)=v.get(row.0).and_then(|a|a.as_array()){for (j,x) in a.iter().enumerate().take(32){out[i][j]=x.as_u64().unwrap_or(0) as u8;}}
 }out
}
fn catalogue_ok()->bool{
 let v=serde_json::to_value(CpuProfile::default()).unwrap_or_default();
 ROWS.iter().all(|row|v.get(row.0).and_then(|a|a.as_array()).map_or(false,|a|a.len()==row.1 as usize))
}
/// Write rows of one profile (both consoles, only from agreed values).
fn set_rows(i:usize,rows:&[RowValues;ROW_COUNT],only:Option<usize>){
 let mut profiles=lock_write(&PROFILES);let Ok(mut v)=serde_json::to_value(profiles[i]) else{return;};
 for (r,row) in ROWS.iter().enumerate(){
  if only.map_or(false,|o|o!=r){continue;}
  v[row.0]=serde_json::json!(rows[r][..row.1 as usize].to_vec());
 }
 if let Ok(p)=serde_json::from_value(v){profiles[i]=p;}
}
fn trigger_mask(v:&RowValues)->u64{(0..32).fold(0,|m,j|m|(((v[j]!=0) as u64)<<j))}

/// Why a TUI row does nothing in Arena practice, shown greyed with this as its help line; None when it works (or
/// outside Arena).
pub fn disabled_reason(id:&str)->Option<&'static str>{
 if !super::arena::active()||row_of(id).is_some()||id=="update_policy"{return None;}
 Some(match id {
  "save_damage_cpu"|"save_damage_limits_cpu"|"save_state_mirroring"|"save_state_autoload"|"save_damage_player"|"save_damage_limits_player"
  |"save_state_enable"|"save_state_slot"|"randomize_slots"|"character_item"
   =>"Not in Arena: save states are offline only. Loading one on one console would desync the match.",
  "recording_slot"|"recording_cpu"|"record_trigger"|"recording_duration"|"recording_crop"|"playback_button_slots"|"hitstun_playback"
  |"save_state_playback"|"playback_loop"|"playback_mash"
   =>"Not in Arena: input recording and playback are not shared between the two consoles.",
  "menu_open_start_press"|"save_state_save"|"save_state_load"|"input_record"|"input_playback"|"arrange_fighters"
   =>"Not in Arena: hold + to open this menu; the save state and recording buttons are offline only.",
  "hitbox_vis"|"hud"|"frame_advantage"|"team_outlines"=>"Not in Arena: this display is drawn only in offline Training.",
  "input_delay"=>"Not in Arena: the Arena's online play sets the input delay.",
  "stage_hazards"|"team_attack"=>"Not in Arena: the Arena's own rules set this.",
  "lra_reset"=>"Not in Arena: L+R+A always resets in Arena practice, on both consoles.",
  id if id.starts_with("partner")=>"Not in Arena: the partner needs offline Team Training (save states, its own CPU control).",
  _=>"Not in Arena yet: this setting's code runs only in offline Training.",
 })
}

pub fn begin(){
 super::ledge::begin_arena();
 *lock_write(&TUI_INPUT)=arena_wire::EpochMenuButtons::new();
 LAST_EPOCH.store(u32::MAX,Ordering::Relaxed);LAST_HELD.store(0,Ordering::Relaxed);
 super::arena_ui::begin();
 OPEN.store(false,Ordering::Relaxed);REMOTE_OPEN.store(false,Ordering::Relaxed);OPEN_HELD.store(false,Ordering::Relaxed);
 OWNER.store(-1,Ordering::Relaxed);LOCAL.store(-1,Ordering::Relaxed);
 *lock_write(&OUTBOX)=arena_wire::Outbox::default();VIEW_DRAFT.store(u32::MAX,Ordering::Relaxed);
 *lock_write(&SENDER)=Sender::new();*lock_write(&DECODERS)=[Decoder::new();2];
 for cells in &QUEUE {for c in cells {c.store(0,Ordering::Relaxed);}}
 LAST_COMMIT.store(u32::MAX,Ordering::Relaxed);LAST_CLOCK.store(0,Ordering::Relaxed);
 START_SENT.store(false,Ordering::Relaxed);RELOAD.store(false,Ordering::Relaxed);
 let ok=catalogue_ok();CATALOGUE_OK.store(ok,Ordering::Relaxed);
 // Both consoles start from Build 5's defaults; P1's console then sends its saved rows that differ.
 let defaults=rows_of(&CpuProfile::default());
 {let profiles=read(&PROFILES);*lock_write(&SAVED)=[rows_of(&profiles[0]),rows_of(&profiles[1])];}
 let mut session=Session::new();session.rows=[defaults;2];*lock_write(&SESSION)=session;
 for i in 0..2 {
  set_rows(i,&defaults,None);
  LAST_CPU[i].store(u32::MAX,Ordering::Relaxed);FLAGS[i].store(0,Ordering::Relaxed);DIRTY[i].store(true,Ordering::Relaxed);MISSING_PLAYER[i].store(false,Ordering::Relaxed);
 }
 {let mut m=lock_write(&MENU);let mut saved=lock_write(&SAVED_ASSIGN);if saved.is_none(){*saved=Some(m.cpu_profile_assign);}m.cpu_profile_assign=ARENA_ASSIGN;}
 record(122,0,[ok as u64,session.signature() as u64,0,0,0,0,0,0]);
}
pub fn finish(){
 OPEN.store(false,Ordering::Relaxed);REMOTE_OPEN.store(false,Ordering::Relaxed);OWNER.store(-1,Ordering::Relaxed);
 for f in &PLUS_FRAMES{f.store(0,Ordering::Relaxed);}lock_write(&SENDER).pending=None;
 assign(&QUICK_MENU_ACTIVE,false);
 if let Some(a)=lock_write(&SAVED_ASSIGN).take(){lock_write(&MENU).cpu_profile_assign=a;}
}
pub fn exiting()->bool{read(&SESSION).exiting}
pub fn paused()->bool{read(&SESSION).paused}
/// This console's player has the TUI open.
pub fn is_open()->bool{OPEN.load(Ordering::Relaxed)}

/// Open Build 5's TUI for local player `idx`: CPU 1 and CPU 2 (entries 2 and 3) edit profiles 1 and 2.
fn open_tui(idx:i32){
 OPEN.store(true,Ordering::Relaxed);OWNER.store(idx,Ordering::Relaxed);
 let mut app=lock_write(&QUICK_MENU_APP);
 app.cpu_profile_assign=ARENA_ASSIGN;app.cpu_is_active=[false,true,true];
 app.open();
 let profile=app.edit_profile();crate::common::menu::load_profile_into_tabs(&mut app,profile);app.loaded_profile=Some(profile);
 drop(app);
 assign(&QUICK_MENU_ACTIVE,true);assign(&MENU_RECEIVED_INPUT,true);
 submit_view(256);
 record(60,idx as u32,[1,0,0,0,0,0,0,0]);
}
fn close_tui(idx:i32,save:bool){
 OPEN.store(false,Ordering::Relaxed);OWNER.store(-1,Ordering::Relaxed);
 if save {
  let app=lock_read(&QUICK_MENU_APP);let keep=read(&SAVED_ASSIGN).unwrap_or(ARENA_ASSIGN);
  crate::common::menu::arena_close(&app,keep);
 }else{assign(&QUICK_MENU_ACTIVE,false);}
 assign(&MENU_RECEIVED_INPUT,true);
 submit_view(0);
 record(60,idx as u32,[0,save as u64,0,0,0,0,0,0]);
}
fn all_submenus<'a>(app:&'a mut training_mod_tui::App<'static>)->Vec<(bool,&'a mut SubMenu<'static>)>{
 let training_mod_tui::App{tabs,profile_tabs,groups,..}=app;
 let ids:Vec<&str>=groups.keys().copied().collect();
 let mut out:Vec<(bool,&mut SubMenu<'static>)>=Vec::new();
 for tab in tabs.iter_mut(){for s in tab.submenus.iter_mut().flatten(){if !ids.contains(&s.id){out.push((false,s));}}}
 for tab in groups.values_mut(){for s in tab.submenus.iter_mut().flatten(){out.push((false,s));}}
 for tab in profile_tabs.iter_mut(){for s in tab.submenus.iter_mut().flatten(){out.push((true,s));}}
 out
}
/// After the owner's buttons acted: send each changed shared row of the CPU being edited, keep local rows, put back any
/// row Arena can't run (Reset All reaches them) and Arena's fixed profile choice.
fn reconcile(app:&mut training_mod_tui::App<'static>,before:&std::collections::HashMap<(bool,&'static str),SubMenu<'static>>,target:usize){
 let ready=read(&SESSION).ready()&&CATALOGUE_OK.load(Ordering::Relaxed);
 let mut sends:Vec<(usize,usize,u8)>=Vec::new();
 for (profile,s) in all_submenus(app){
  let Some(old)=before.get(&(profile,s.id)) else{continue;};
  if serde_json::to_value(&*s).ok()==serde_json::to_value(old).ok(){continue;}
  match (profile,row_of(s.id)) {
   (true,Some(r)) if ready&&target<2=>{
    let new:Vec<u8>=s.toggles.iter().map(|t|t.value).collect();let was:Vec<u8>=old.toggles.iter().map(|t|t.value).collect();
    if ROWS[r].3 {match new.iter().position(|&v|v!=0){Some(t)=>sends.push((r,t,new[t])),None=>sends.push((r,0,0))}}
    else{for t in 0..new.len().min(32){if new[t]!=was.get(t).copied().unwrap_or(0){sends.push((r,t,new[t]));}}}
   }
   (false,_) if s.id=="update_policy"=>{},
   _=>{record(124,target as u32,[row_of(s.id).map_or(99,|r|r as u64),profile as u64,ready as u64,0,0,0,0,0]);*s=old.clone();},
  }
 }
 if !sends.is_empty(){
  let sender=lock_read(&SENDER);let mut queue=lock_write(&OUTBOX);
  for (r,t,v) in sends {let p=row_packet(target as u8,r,t,v);
   if queue.push(&sender,p.cpu,p.field,p.index,p.on){record(123,target as u32,[r as u64,t as u64,v as u64,0,0,0,0,0]);}
  }
 }
 if app.cpu_profile_assign!=ARENA_ASSIGN {app.cpu_profile_assign=ARENA_ASSIGN;app.editing_profile_idx=app.editing_profile_idx.map(|_|app.edit_profile());}
}
/// The owner's buttons this UI epoch, through Build 5's button handling.
unsafe fn drive(c:&crate::common::input::Controller,edges:u32,repeat:u32,now:u32)->bool{
 let released=if LAST_EPOCH.swap(super::arena_native_menu::input_epoch(),Ordering::Relaxed)!=super::arena_native_menu::input_epoch(){
  LAST_HELD.swap(now,Ordering::Relaxed)&!now}else{0};
 let mut presses=ButtonBitfield::from_bytes((edges|repeat).to_le_bytes());
 // The key help glyphs follow the owner's controller, as offline.
 assign(&crate::common::menu::MENU_CONTROLLER_STYLE,c.style);
 let mut app=lock_write(&QUICK_MENU_APP);
 // A greyed row doesn't open: its value stays as saved.
 if app.page==AppPage::SUBMENU&&disabled_reason(app.selected_submenu().id).is_some(){
  if crate::common::button_config::button_mapping(crate::common::consts::ButtonConfig::A,c.style,presses){presses.set_a(false);}
 }
 let target=app.edit_profile();
 let before:std::collections::HashMap<(bool,&'static str),SubMenu<'static>>=all_submenus(&mut app).into_iter().map(|(p,s)|((p,s.id),s.clone())).collect();
 let acted=crate::common::menu::drive_menu(&mut app,c.style,presses,ButtonBitfield::from_bytes(now.to_le_bytes()),ButtonBitfield::from_bytes(released.to_le_bytes()),[false;4]);
 if !acted {return false;}
 reconcile(&mut app,&before,target);
 // Switched CPU: show the other profile (its shared rows are the agreed values).
 let want=app.edit_profile();
 if app.loaded_profile!=Some(want){crate::common::menu::load_profile_into_tabs(&mut app,want);app.loaded_profile=Some(want);}
 assign(&MENU_RECEIVED_INPUT,true);
 true
}
/// P1's console sends its saved shared rows that differ from the defaults, once both consoles are ready.
fn send_start(state:&Session){
 if START_SENT.swap(true,Ordering::Relaxed){return;}
 let saved=read(&SAVED);let sender=lock_read(&SENDER);let mut queue=lock_write(&OUTBOX);let mut n=0;
 for target in 0..2 {for r in 0..ROW_COUNT {
  let (want,have)=(&saved[target][r],&state.rows[target][r]);if want==have{continue;}
  if ROWS[r].3 {let p=match want.iter().position(|&v|v!=0){Some(t)=>row_packet(target as u8,r,t,want[t]),None=>row_packet(target as u8,r,0,0)};queue.push(&sender,p.cpu,p.field,p.index,p.on);n+=1;}
  else{for t in 0..ROWS[r].1 as usize{if want[t]!=have[t]{let p=row_packet(target as u8,r,t,want[t].min(ROWS[r].2));queue.push(&sender,p.cpu,p.field,p.index,p.on);n+=1;}}}
 }}
 record(122,1,[n,0,0,0,0,0,0,0]);
}
pub unsafe fn mapping(idx:i32,s:&mut SomeControllerStruct,out:&mut MappedInputs)->bool {
 if !super::arena::active()||!(0..2).contains(&idx){return false;}
 super::arena_pause::mapping_trace();
 LOCAL.store(idx,Ordering::Relaxed);
 let c=&mut *s.controller;super::arena_native_menu::pad(c.controller_id);let b=c.current_buttons;
 let now=u32::from_le_bytes(b.into_bytes());
 let (edges,repeat)=lock_write(&TUI_INPUT).sample(super::arena_native_menu::input_epoch(),now);
 let chord=b.b()&&b.dpad_up();let was=OPEN_HELD.swap(chord,Ordering::Relaxed);
 let state=read(&SESSION);
 if state.ready()&&idx==0&&CATALOGUE_OK.load(Ordering::Relaxed){send_start(&state);}
 // + as offline: count the hold; a hold of HOLD_FRAMES opens the TUI, a shorter press toggles the vanilla menu on release.
 let held_frames=if b.plus()&&!state.exiting{PLUS_FRAMES[idx as usize].fetch_add(1,Ordering::Relaxed)+1}else{0};
 let released=if b.plus(){0}else{PLUS_FRAMES[idx as usize].swap(0,Ordering::Relaxed)};
 let hold_open=held_frames==HOLD_FRAMES&&!is_open();
 if (chord&&!was||hold_open)&&!is_open()&&!state.exiting{open_tui(idx);}
 let open=is_open();let owner=OWNER.load(Ordering::Relaxed)==idx;
 if released>0&&released<HOLD_FRAMES&&!state.exiting&&!open {
  let sender=lock_write(&SENDER);let mut queue=lock_write(&OUTBOX);
  let target=!queue.desired(&sender,0,Field::Control,0).map_or(state.paused,|v|v.2);
  if queue.push(&sender,0,Field::Control,0,target){record(74,idx as u32,[target as u64,0,0,0,0,0,0,0]);}
 }
 if open&&owner&&state.exiting{close_tui(idx,false);}
 else if open&&owner&&!(chord&&!was)&&!hold_open {
  // Presses, held repeats, and releases (the TUI's Y acts on release).
  let releasing=LAST_HELD.load(Ordering::Relaxed)&!now!=0;
  if (edges|repeat!=0||releasing)&&drive(c,edges,repeat,now)&&lock_read(&QUICK_MENU_APP).page==AppPage::CLOSE{close_tui(idx,true);}
  // Agreed rows changed (the other player's edit, or ours applied): show them once nothing of ours is in flight.
  if is_open()&&RELOAD.load(Ordering::Relaxed)&&!lock_read(&OUTBOX).busy(&lock_read(&SENDER)){
   RELOAD.store(false,Ordering::Relaxed);
   let mut app=lock_write(&QUICK_MENU_APP);let p=app.edit_profile();crate::common::menu::load_profile_into_tabs(&mut app,p);
   assign(&MENU_RECEIVED_INPUT,true);
  }
 }
 if state.paused&&!is_open()&&!state.exiting&&!chord{super::arena_native_menu::input(c);}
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
    Applied::Row{target,row,toggle,old,new}=>{
     set_rows(target,&state.rows[target],Some(row));DIRTY[target].store(true,Ordering::Relaxed);RELOAD.store(true,Ordering::Relaxed);
     record(63,src as u32,[target as u64,row as u64,toggle as u64,old as u64,new as u64,sim as u64,p.seq as u64,state.signature() as u64]);
    },
    Applied::View{value}=>{if LOCAL.load(Ordering::Relaxed)!=src as i32{apply_view(value);}record(92,src as u32,[value as u64,sim as u64,p.seq as u64,state.signature() as u64,0,0,0,0]);},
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
   let r=&state.rows;
   record(67,src as u32,[state.signature() as u64,trigger_mask(&r[0][2]),trigger_mask(&r[1][2]),trigger_mask(&r[0][0]),trigger_mask(&r[1][0]),state.next[0] as u64,state.next[1] as u64,state.ready() as u64]);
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
 super::set_current_entry_id(b);refresh_current_profile(entry);if DIRTY[i].swap(false,Ordering::Relaxed){super::mash::full_reset();}
 let state=read(&SESSION);
 let flag=super::mash::get_command_flag_cat(b,cat);FLAGS[i].store(flag,Ordering::Relaxed);if i==0 {super::frame_counter::tick_ingame();}
 // The dedicated DTM handlers consume the same synchronized CPU profile.
 // Keep their state updates on the Arena command path, after entry/profile
 // selection, so each CPU advances once per agreed simulation frame.
 super::shield::arena_tick(b);
 super::ledge::arena_tick(b);
 // Narrow status observer for hardware: the regular fighter probe samples
 // every 10 frames and can miss short GuardDamage windows. Capture exact
 // current/previous GuardDamage frames without changing CPU inputs.
 let status=StatusModule::status_kind(b);
 let previous=StatusModule::prev_status_kind(b,0);
 if status==FIGHTER_STATUS_KIND_GUARD_DAMAGE||previous==FIGHTER_STATUS_KIND_GUARD_DAMAGE {
  if LAST_GUARD_AUDIT[i].swap(sim,Ordering::Relaxed)!=sim {
   record(119,entry as u32,[sim as u64,status as u64,previous as u64,trigger_mask(&state.rows[i][2]),trigger_mask(&state.rows[i][0]),0,0,0]);
  }
 }
 if sim%10==0 {record(64,entry as u32,[trigger_mask(&state.rows[i][2]),flag as u32 as u64,StatusModule::status_kind(b) as u64,trigger_mask(&state.rows[i][0]),state.signature() as u64,MotionModule::motion_kind(b),0,0]);}flag
}
pub unsafe fn aerial_kind(b:&mut BattleObjectModuleAccessor,original:i32)->i32 {
 if !super::arena::active(){return original;}
 let entry=WorkModule::get_int(b,*FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
 if !(2..4).contains(&entry){return original;}
 let state=read(&SESSION);
 if !state.ready()||state.exiting{return original;}
 super::set_current_entry_id(b);refresh_current_profile(entry);
 let kind=super::mash::get_attack_air_kind(b).unwrap_or(original);
 if kind!=original{record(113,entry as u32,[trigger_mask(&state.rows[entry as usize-2][0]),original as u32 as u64,kind as u32 as u64,StatusModule::status_kind(b) as u64,MotionModule::motion_kind(b),0,0,0]);}
 kind
}
/// The text panel's lines (info_melee), used when Training's own layout isn't there: status only; the TUI itself is
/// drawn in Training's layout (`arena_ui::draw_native`).
pub fn lines()->Vec<String>{
 if exiting(){return vec![String::from("Exiting Training..."),String::from("Returning both players to the Arena")];}
 let mut lines=Vec::new();
 if paused()&&!is_open(){lines.push(String::from("Training Menu | + Close | Hold + Mod Menu"));}
 if REMOTE_OPEN.load(Ordering::Relaxed){lines.push(String::from("Your partner is in the mod menu"));}
 let sender=lock_read(&SENDER);
 if sender.failed{lines.push(String::from("Waiting for agreed input; automatic recovery"));}
 else if !read(&SESSION).ready()&&crate::arena_probe::sim()>=900{lines.push(String::from("Peer setup missing / mismatched; menu edits disabled"));}
 lines
}
pub fn remote_open()->bool{REMOTE_OPEN.load(Ordering::Relaxed)}

// Native UI submits intent; the engine is changed only by agreed network commands.
pub fn native_submit(row:u8,value:u16)->bool{
 let state=read(&SESSION);if !state.ready()||state.exiting{return false;}
 let sender=lock_write(&SENDER);lock_write(&OUTBOX).push(&sender,row,Field::Native,value,true)
}
pub fn native_values()->[u16;4]{read(&SESSION).native}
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
/// The other console's view: 256 = its player opened the TUI, 0 = closed; below 64, the native menu's focus.
fn apply_view(value:u16){
 REMOTE_OPEN.store(value==256,Ordering::Relaxed);
 if value==256{return;}
 // A local draft of the native menu's focus wins until it is applied.
 let draft=VIEW_DRAFT.load(Ordering::Relaxed);if draft!=u32::MAX&&draft!=value as u32{return;}
 super::arena_native_menu::shared_view(value);
}
