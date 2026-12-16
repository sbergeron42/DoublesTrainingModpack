//! Arena practice's mod menu (TAIGA-1-US-174): Build 5's offline TUI, shared. Either player opens it (hold +, or
//! D-pad Up + B) and it opens on both consoles; either player drives it; both lose fighter input while it is open.
//! Every press goes out as a wire Menu command and both consoles apply it to their TUI on the same frame, so both menus
//! and every setting stay identical. The session starts from Build 5's defaults on both consoles; P1's console then
//! sends each of its saved settings that differ (Row commands). Online the menu shows only rows that work there
//! (`SHOWN`, TAIGA-1-US-181): every other row is taken out of the session's TUI (`hidden`), never greyed. At the end each
//! console keeps the session's values of the CPU settings Arena runs (`GAMEPLAY`) and gets its own values of everything
//! else back.
use core::sync::atomic::{AtomicBool,AtomicI32,AtomicU32,AtomicU64,AtomicU8,Ordering};
use smash::app::{BattleObjectModuleAccessor,lua_bind::*};
use smash::lib::lua_const::*;
use crate::common::input::{SomeControllerStruct,MappedInputs,Buttons,ButtonBitfield,ControllerStyle};
use crate::common::menu::{QUICK_MENU_APP,QUICK_MENU_ACTIVE,MENU_RECEIVED_INPUT};
use crate::common::consts::ButtonConfig;
use training_mod_consts::{CpuProfile,PROFILES,MENU,TrainingModpackMenu,refresh_current_profile};
use training_mod_sync::*;
use training_mod_tui::{AppPage,SubMenu,SubMenuType,InputControl,MAX_CPU_SLOTS};
use super::arena_wire::{self,Field,Decoder,Session,Sender,Applied,menu,row_packet,row_byte,byte_of,menu_packet};
const MAX:AtomicU32=AtomicU32::new(u32::MAX);const EMPTY:AtomicU64=AtomicU64::new(0);
/// The shared TUI is open (applied on both consoles from the same command).
static OPEN:AtomicBool=AtomicBool::new(false);
/// This console asked to open it; until the command applies, its player's input stops as if it were open.
static REQUESTED:AtomicBool=AtomicBool::new(false);
/// Mapping indexes past P2 seen this session (TAIGA-1-US-213 log).
static OUTSIDE:std::sync::atomic::AtomicU32=std::sync::atomic::AtomicU32::new(0);
/// The shared session's start (op 67, builder 2) is logged once, on the first frame commands may go out: sessions start
/// greeted at begin (no in-match hello), so without this the first op 67 would only come with the first command.
static READY_LOGGED:AtomicBool=AtomicBool::new(false);
/// Frames + has been held, per local player. As offline (button_config): a tap under HOLD_FRAMES toggles the vanilla
/// Training menu, holding HOLD_FRAMES opens the TUI.
static PLUS_FRAMES:[AtomicU32;2]=[AtomicU32::new(0),AtomicU32::new(0)];
const HOLD_FRAMES:u32=10;
static OPEN_HELD:AtomicBool=AtomicBool::new(false);
static TUI_INPUT:RwLock<arena_wire::EpochMenuButtons>=RwLock::new(arena_wire::EpochMenuButtons::new());
/// The buttons held at the last UI epoch (for Y, which acts on release) and whether Y was part of a chord.
static LAST_EPOCH:AtomicU32=AtomicU32::new(u32::MAX);
static LAST_HELD:AtomicU32=AtomicU32::new(0);
static Y_CHORDED:AtomicBool=AtomicBool::new(true);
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
/// The sim frame the in-game frame counter last advanced on, from whichever CPU's command path runs first (TAIGA-1-US-217).
static LAST_TICK:AtomicU32=AtomicU32::new(u32::MAX);
static LAST_GUARD_AUDIT:[AtomicU32;2]=[MAX;2];
static FLAGS:[AtomicI32;2]=[AtomicI32::new(0),AtomicI32::new(0)];
/// Throw Options' command (TAIGA-1-US-223): a category 2 flag, chosen on the category 1 path with the other rows and
/// handed out on the CPU's category 2 call (`cat2_flags`), as offline ORs it into every category.
static THROW:[AtomicI32;2]=[AtomicI32::new(0),AtomicI32::new(0)];
static DIRTY:[AtomicBool;2]=[AtomicBool::new(true),AtomicBool::new(true)];
static MISSING_PLAYER:[AtomicBool;2]=[AtomicBool::new(false),AtomicBool::new(false)];
static START_SENT:AtomicBool=AtomicBool::new(false);
/// Per local player: which save state combos (bit 0 save, bit 1 load) were fully held at the last mapping call. A combo
/// is sent once when it becomes held (mapping runs several times a frame).
static COMBO_HELD:[AtomicU32;2]=[AtomicU32::new(0),AtomicU32::new(0)];
/// A save or load combo was sent and some of its buttons are still held: that player's fighter input stays stopped (the
/// command's flight stops input, and a button still held when it comes back would read as a new press, a jump on tags
/// where ZL jumps).
static COMBO_LATCH:[AtomicBool;2]=[AtomicBool::new(false),AtomicBool::new(false)];
fn combo_any(style:crate::common::input::ControllerStyle,b:ButtonBitfield,keys:ButtonConfig)->bool{
 keys.to_vec().iter().any(|k|crate::common::button_config::button_mapping(*k,style,b))
}
/// Whether every button of a save state combo is held now.
fn combo_held(style:crate::common::input::ControllerStyle,b:ButtonBitfield,keys:ButtonConfig)->bool{
 let keys=keys.to_vec();!keys.is_empty()&&keys.iter().all(|k|crate::common::button_config::button_mapping(*k,style,b))
}
/// Arena fixes each CPU's profile: CPU 1 (P3) uses profile 1, CPU 2 (P4) profile 2.
const ARENA_ASSIGN:[u8;MAX_CPU_SLOTS]=[0,0,1];
/// The CPU settings whose code runs in Arena practice: their session values stay after Arena.
pub const GAMEPLAY:[&str;43]=["mash_state","follow_up","mash_triggers","falling_aerials","aerial_delay","oos_offset","reaction_time",
 "ledge_neutral_override","ledge_roll_override","ledge_jump_override","ledge_attack_override","tech_action_override",
 "clatter_override","tumble_override","hitstun_override","parry_override","shieldstun_override","footstool_override",
 "landing_override","trump_override","ledge_state","ledge_delay","shield_state",
 // TAIGA-1-US-185: DI and SDI, from the CPUs' own hooks (`directional_influence::arena_di`, `sdi::arena_sdi`).
 "di_state","sdi_state","sdi_strength",
 // TAIGA-1-US-223: the rest of offline's CPU rows. On the Arena command path (`commands`): throws and pummels, techs
 // and mistechs, clatter, fast fall, dodge staling, hidden tech animations. From the CPUs' own hooks (`arena_enter`):
 // air dodge, shield tilt, crouch, attack angle, full hop, tech rolls. On a save state load (`arena::commands`): buffs
 // and the held item.
 "air_dodge_dir","tech_state","miss_tech_state","clatter_strength","shield_tilt","crouch","stale_dodges","tech_hide",
 "attack_angle","throw_state","throw_delay","pummel_delay","full_hop","fast_fall","fast_fall_delay","buff_state","held_item"];

/// This console's Arena CPU picks from its menu: CPU 1 fighter, costume, CPU 2 fighter, costume (fighter 0 = Same as P1,
/// else 1 + an index into ARENA_CPU_FIGHTERS). Sent in the handshake's hello; used only when both consoles agree.
pub fn cpu_picks()->[u8;4]{
 let m=read(&MENU);
 let (f1,c1)=training_mod_consts::arena_cpu_pick(m.arena_cpu1_fighter_a,m.arena_cpu1_fighter_b,m.arena_cpu1_fighter_c,m.arena_cpu1_fighter_d,m.arena_cpu1_costume);
 let (f2,c2)=training_mod_consts::arena_cpu_pick(m.arena_cpu2_fighter_a,m.arena_cpu2_fighter_b,m.arena_cpu2_fighter_c,m.arena_cpu2_fighter_d,m.arena_cpu2_costume);
 [f1,c1&7|cpu_level(0)<<3,f2,c2&7|cpu_level(1)<<3]
}
/// Each CPU's level on the Arena select's CPU panel (TAIGA-1-US-214): 1-9, 0 = none chosen yet. This console's own CPU
/// from its own panel (`set_cpu_level`), the other from the agreed picks; kept until the game closes. It rides in the
/// picks' costume bytes (bits 3-6; the costume is bits 0-2), so it reaches the other console with the CPU's fighter.
static CPU_LEVEL:[AtomicU8;2]=[AtomicU8::new(0),AtomicU8::new(0)];
pub fn cpu_level(cpu:usize)->u8{CPU_LEVEL[cpu&1].load(Ordering::Relaxed)}
pub fn set_cpu_level(cpu:usize,level:u8){if (1..=9).contains(&level){CPU_LEVEL[cpu&1].store(level,Ordering::Relaxed);}}
/// A pick's costume byte as level (1-9, or 3 when none was chosen: the select's default) and costume.
pub fn pick_level(byte:u8)->u8{let l=byte>>3;if (1..=9).contains(&l){l}else{3}}

/// One CPU's four rows (cpu 0 = CPU 1, 1 = CPU 2) in this console's own menu: fighter number (0 = Same as P1) and costume
/// 0..7 (TAIGA-1-US-184). Refreshes the TUI app from MENU; not saved to the file here.
fn put_cpu_rows(m:&mut TrainingModpackMenu,cpu:usize,fighter:u8,costume:u8){
 let (a,b,c,d,k)=training_mod_consts::arena_cpu_rows(fighter,costume);
 if cpu==0{m.arena_cpu1_fighter_a=a;m.arena_cpu1_fighter_b=b;m.arena_cpu1_fighter_c=c;m.arena_cpu1_fighter_d=d;m.arena_cpu1_costume=k;}
 else{m.arena_cpu2_fighter_a=a;m.arena_cpu2_fighter_b=b;m.arena_cpu2_fighter_c=c;m.arena_cpu2_fighter_d=d;m.arena_cpu2_costume=k;}
}
/// The Arena character select's pick for this console's own CPU (TAIGA-1-US-184).
pub fn set_cpu_pick(cpu:usize,fighter:u8,costume:u8){
 put_cpu_rows(&mut lock_write(&MENU),cpu,fighter,costume);
 crate::common::menu::arena_restore_app();
}
/// This match's agreed picks (handshake latch) into both CPUs' rows, before the session takes its copy (OWN): both
/// consoles then start the shared session from the same rows, so the host's session start can't overwrite the guest's
/// own CPU with the host's copy of it (TAIGA-1-US-184).
pub fn adopt_cpu_picks(pick:[u8;4]){
 {let mut m=lock_write(&MENU);put_cpu_rows(&mut m,0,pick[0],pick[1]&7);put_cpu_rows(&mut m,1,pick[2],pick[3]&7);}
 set_cpu_level(0,pick[1]>>3);set_cpu_level(1,pick[3]>>3);
 crate::common::menu::arena_restore_app();
}

/// This console's settings before the session, put back at the end (all but GAMEPLAY).
#[derive(Clone,Copy)]
struct Own {menu:TrainingModpackMenu,profiles:[CpuProfile;2]}
static OWN:RwLock<Option<Own>>=RwLock::new(None);
/// One row of the session's setting catalogue: the wire's row number is its index.
#[derive(Clone,Copy,Debug)]
struct Entry {target:u8,id:&'static str,single:bool,slider_end:Option<u8>}
static CATALOGUE:RwLock<Vec<Entry>>=RwLock::new(Vec::new());
fn record(op:u32,entry:u32,v:[u64;8]){crate::arena_probe::record(op,entry,v);}

/// The menu options' random picks (byteflags' get_random: a setting with several options, weighted) draw from rand's
/// thread_rng, which each console seeds from its own OS entropy: two consoles picked different mash actions from the same
/// state and the game's sync check ended the match (No Contest, TAIGA-1-US-174). In Arena practice every thread that
/// picks gets, at its first CPU hook of the session, a generator seeded from the game's own synchronized stream at that
/// same simulation point on both consoles, and never reseeded (threshold 0).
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

/// Why a TUI row does nothing in Arena practice, shown greyed with this as its help line; None when it works (or
/// outside Arena).
/// The display rows Arena practice draws (TAIGA-1-US-181). Shared like every row (both consoles show the same); they draw
/// only and change nothing in the game. Copied into MENU, which their code reads (`sync_display`).
pub const DISPLAY:[&str;3]=["hitbox_vis","hud","frame_advantage"];
/// Save states in Arena practice (TAIGA-1-US-181, the user's choice: either player saves and loads). The rows are shared
/// like every row; a save or load goes out as a SaveState command and both consoles run it on the same frame
/// (`save_states::arena_request`). The root rows are copied into MENU, which save_states reads (`sync_display`); the CPU's
/// damage rows are profile rows (PROFILES). The slots are the session's own (`save_states::arena_begin`).
pub const SAVE:[&str;9]=["save_state_enable","save_state_slot","save_state_autoload","save_state_mirroring","randomize_slots",
 "save_damage_player","save_damage_limits_player","save_state_save","save_state_load"];
/// Rows about this console's own screen outside the match (TAIGA-1-US-286): not in the catalogue, and hidden online.
pub const LOCAL_ROWS:[&str;1]=["arena_lobby_status"];
pub const SAVE_CPU:[&str;2]=["save_damage_cpu","save_damage_limits_cpu"];
/// Online, a row is shown and works, or isn't shown (TAIGA-1-US-181). Shown: the CPU settings Arena runs (`GAMEPLAY`),
/// the display rows (`DISPLAY`) and the save state rows (`SAVE`, `SAVE_CPU`). The Arena CPU fighters are picked on the
/// Arena character select's CPU panel (no rows since TAIGA-1-US-197). Everything else is hidden, for these reasons:
/// - partner*: the partner needs offline Team Training (save states, its own CPU control). Online practice is with a friend.
/// - Input recording/playback (recording_*, playback_*, record_trigger, hitstun_playback, save_state_playback,
///   input_record, input_playback): one console playing back alone would desync the match.
/// - character_item: it gives P1 alone an item on a load; online both players are human.
/// - Buttons (menu_open_start_press, input_record/playback, arrange_fighters): hold + opens the menu online, and the
///   others are offline only. The save and load buttons are shown (`SAVE`).
/// - Arena rules (input_delay, stage_hazards, team_attack, lra_reset): the room sets them; L+R+A always resets online.
/// - team_outlines: Team Battle colors the teams itself, and the offline outline writes each fighter's game data, which
///   online would risk a desync.
/// - update_policy: a setting of this console, not of the match; an Arena session puts it back at the end. Change it offline.
/// - Every CPU setting runs in Arena since TAIGA-1-US-223; only their Playback Slot 1-5 options are hidden
///   (`menu::is_playback_option`), for the input recording reason above.
pub fn hidden(id:&str)->bool{!(GAMEPLAY.contains(&id)||DISPLAY.contains(&id)||SAVE.contains(&id)||SAVE_CPU.contains(&id))}
/// The session's root rows whose code reads MENU: the display rows and the save state rows.
fn synced(id:&str)->bool{DISPLAY.contains(&id)||SAVE.contains(&id)}
/// Hidden in this session: Arena practice is running and the row isn't shown online. Offline nothing is hidden.
fn hidden_now(id:&str)->bool{super::arena::active()&&hidden(id)}
/// The ids this session took out of the menu (the TUI renderer hides their icon panes). Empty outside Arena practice.
static HIDDEN_IDS:RwLock<Vec<&'static str>>=RwLock::new(Vec::new());
pub fn hidden_ids()->Vec<&'static str>{if super::arena::active(){read_clone(&HIDDEN_IDS)}else{Vec::new()}}
/// Arena practice draws its display rows now (hitbox_visualizer, combo, the HUD).
pub fn display_on()->bool{super::arena::active()}
/// This console's player (0 = P1, 1 = P2), -1 before its first mapped input.
pub fn local_player()->i32{LOCAL.load(Ordering::Relaxed)}
/// The session's display and save state rows into MENU (their code reads MENU). Both consoles, from the same TUI.
fn sync_display(app:&training_mod_tui::App<'static>){
 let Ok(from)=serde_json::from_str::<serde_json::Value>(&app.current_settings_to_json()) else{return;};
 let mut menu=lock_write(&MENU);
 let Ok(mut m)=serde_json::to_value(*menu) else{return;};
 for id in DISPLAY.iter().chain(SAVE.iter()) {if let Some(v)=from.get(*id){m[*id]=v.clone();}}
 if let Ok(new)=serde_json::from_value(m){*menu=new;}
}

/// Every setting of the TUI, in an order both consoles build alike: root tabs, then group pages by name, then the
/// profile tabs for profile 1 and profile 2. A slider is two rows (its ends). Rows beyond the wire's 256 are left out.
/// `LOCAL_ROWS` stay out: each console's own, never sent, and leaving them out keeps every Row id, so a new one needs
/// no SCHEMA bump (TAIGA-1-US-286).
fn build_catalogue(app:&training_mod_tui::App<'static>)->Vec<Entry>{
 let mut out=Vec::new();
 let mut push=|target:u8,s:&SubMenu<'static>|{
  if LOCAL_ROWS.contains(&s.id){return;}
  if matches!(s.submenu_type,SubMenuType::Slider){for end in 0..2{out.push(Entry{target,id:s.id,single:false,slider_end:Some(end)});}return;}
  let count=s.toggles.iter().count();
  if count==0||count>32||s.toggles.iter().any(|t|t.max>7){return;}
  out.push(Entry{target,id:s.id,single:matches!(s.submenu_type,SubMenuType::ToggleSingle),slider_end:None});
 };
 for tab in app.tabs.iter(){for s in tab.submenus.iter(){if !app.groups.contains_key(s.id){push(0,s);}}}
 let mut keys:Vec<&&str>=app.groups.keys().collect();keys.sort();
 for k in keys{for s in app.groups[*k].submenus.iter(){push(0,s);}}
 for target in [1u8,2]{for tab in app.profile_tabs.iter(){for s in tab.submenus.iter(){push(target,s);}}}
 out.truncate(256);out
}
fn json_values(json:&serde_json::Value,id:&str)->Vec<u8>{
 json.get(id).and_then(|a|a.as_array()).map_or(Vec::new(),|a|a.iter().map(|x|x.as_u64().unwrap_or(0).min(255) as u8).collect())
}
/// A setting's values: root rows from the TUI, profile rows from PROFILES (the TUI's profile tabs hold one profile).
fn values_of(app:&training_mod_tui::App<'static>,e:&Entry)->Vec<u8>{
 let json=if e.target==0{serde_json::to_value(app).unwrap_or_default()}else{serde_json::to_value(read(&PROFILES)[e.target as usize-1]).unwrap_or_default()};
 json_values(&json,e.id)
}
/// Set one toggle (or slider end) of a setting, on both consoles from the same command.
fn set_value(app:&mut training_mod_tui::App<'static>,e:&Entry,toggle:usize,value:u8){
 let mut vals=values_of(app,e);
 match e.slider_end {
  Some(end)=>{if vals.len()<2{return;}vals[end as usize]=byte_of(toggle,value);},
  None=>{if toggle>=vals.len(){return;}if e.single{for v in vals.iter_mut(){*v=0;}}vals[toggle]=value;},
 }
 if e.target==0 {app.update_one_from_json(&serde_json::json!({e.id:vals}).to_string(),e.id);}
 else {
  let i=e.target as usize-1;
  {let mut profiles=lock_write(&PROFILES);
   if let Ok(mut v)=serde_json::to_value(profiles[i]){v[e.id]=serde_json::json!(vals);if let Ok(p)=serde_json::from_value(v){profiles[i]=p;}}}
  DIRTY[i].store(true,Ordering::Relaxed);
  if app.loaded_profile==Some(i){crate::common::menu::load_profile_into_tabs(app,i);}
 }
}
/// The commands that turn `have` (a setting's session values) into `want` (P1's saved values).
fn row_commands(e:&Entry,want:&[u8],have:&[u8])->Vec<(usize,u8)>{
 if want==have||want.len()!=have.len(){return Vec::new();}
 if let Some(end)=e.slider_end{let b=want[end as usize];if b==have[end as usize]{return Vec::new();}let (t,v)=row_byte(b);return vec![(t,v)];}
 if e.single{return vec![match want.iter().position(|&v|v!=0){Some(t)=>(t,want[t].min(7)),None=>(0,0)}];}
 (0..want.len()).filter(|&t|want[t]!=have[t]).map(|t|(t,want[t].min(7))).collect()
}
/// Settings checksum: both consoles compute it after each applied command (logged), to show they agree.
fn settings_hash(app:&training_mod_tui::App<'static>)->u32{
 let root=serde_json::to_value(app).unwrap_or_default();
 let prof={let p=read(&PROFILES);[serde_json::to_value(p[0]).unwrap_or_default(),serde_json::to_value(p[1]).unwrap_or_default()]};
 let mut h=2166136261u32;
 for e in read_clone(&CATALOGUE).iter(){
  if e.slider_end==Some(1){continue;}
  let src=if e.target==0{&root}else{&prof[e.target as usize-1]};
  for b in json_values(src,e.id){h=(h^b as u32).wrapping_mul(16777619);}
 }
 h
}

pub fn begin(){
 super::ledge::begin_arena();
 *lock_write(&TUI_INPUT)=arena_wire::EpochMenuButtons::new();
 LAST_EPOCH.store(u32::MAX,Ordering::Relaxed);LAST_HELD.store(0,Ordering::Relaxed);Y_CHORDED.store(true,Ordering::Relaxed);
 super::arena_ui::begin();
 OPEN.store(false,Ordering::Relaxed);REQUESTED.store(false,Ordering::Relaxed);OPEN_HELD.store(false,Ordering::Relaxed);OUTSIDE.store(0,Ordering::Relaxed);READY_LOGGED.store(false,Ordering::Relaxed);
 LOCAL.store(-1,Ordering::Relaxed);
 *lock_write(&OUTBOX)=arena_wire::Outbox::default();VIEW_DRAFT.store(u32::MAX,Ordering::Relaxed);
 *lock_write(&SENDER)=Sender::started();*lock_write(&DECODERS)=[Decoder::new();2];*lock_write(&SESSION)=Session::started();
 for cells in &QUEUE {for c in cells {c.store(0,Ordering::Relaxed);}}
 LAST_COMMIT.store(u32::MAX,Ordering::Relaxed);LAST_CLOCK.store(0,Ordering::Relaxed);
 START_SENT.store(false,Ordering::Relaxed);
 for h in &COMBO_HELD{h.store(0,Ordering::Relaxed);}for l in &COMBO_LATCH{l.store(false,Ordering::Relaxed);}
 unsafe{super::save_states::arena_begin();}
 // TAIGA-1-US-185: no DI pick or SDI roll left from offline or the last match.
 super::directional_influence::arena_begin();super::sdi::arena_begin();
 // TAIGA-1-US-223: nothing left from offline or the last match in the other CPU rows' state.
 super::arena_rows::begin();
 // A new seed for the random picks: each thread that picks takes it at its first CPU hook (ensure_rng).
 let e=RNG_EPOCH.load(Ordering::Relaxed).wrapping_add(1);RNG_EPOCH.store(if e==0{1}else{e},Ordering::Relaxed);
 // This console's own settings, once per Arena session (a rematch keeps the first copy).
 {let mut own=lock_write(&OWN);if own.is_none(){let p=read(&PROFILES);*own=Some(Own{menu:read(&MENU),profiles:[p[0],p[1]]});}}
 // Both consoles: Build 5's defaults, a fresh TUI.
 {let mut p=lock_write(&PROFILES);p[0]=CpuProfile::default();p[1]=CpuProfile::default();}
 lock_write(&MENU).cpu_profile_assign=ARENA_ASSIGN;
 crate::common::menu::arena_reset_app(ARENA_ASSIGN);
 let catalogue=build_catalogue(&lock_read(&QUICK_MENU_APP));let n=catalogue.len();*lock_write(&CATALOGUE)=catalogue;
 // Online only rows that work (TAIGA-1-US-181), after the catalogue: the Row ids stay those of the full menu.
 {let app=lock_read(&QUICK_MENU_APP);
  let mut ids:Vec<&'static str>=app.tabs.iter().chain(app.profile_tabs.iter()).flat_map(|t|t.submenus.as_vec()).map(|s|s.id).filter(|id|hidden(id)).collect();
  ids.sort();ids.dedup();*lock_write(&HIDDEN_IDS)=ids;}
 crate::common::menu::arena_hide_rows(hidden);
 sync_display(&lock_read(&QUICK_MENU_APP));
 for i in 0..2 {LAST_CPU[i].store(u32::MAX,Ordering::Relaxed);FLAGS[i].store(0,Ordering::Relaxed);THROW[i].store(0,Ordering::Relaxed);DIRTY[i].store(true,Ordering::Relaxed);MISSING_PLAYER[i].store(false,Ordering::Relaxed);}
 LAST_TICK.store(u32::MAX,Ordering::Relaxed);
 let hash=settings_hash(&lock_read(&QUICK_MENU_APP));
 record(122,0,[n as u64,hash as u64,0,0,0,0,0,0]);
 // TAIGA-1-US-198: both consoles start the session from the CPU 1 owner's start rows the handshake brought, here,
 // before any gameplay frame, so no Row command has to go through P1's inputs in the match.
 if let Some(rows)=crate::arena_probe::handshake::latched_start(){
  // The CPU picks aren't rows (TAIGA-1-US-197): `adopt_cpu_picks` put the agreed ones into both consoles' saved settings.
  let catalogue=read_clone(&CATALOGUE);
  let hash={let mut app=lock_write(&QUICK_MENU_APP);
   for &(row,t,v) in &rows{if let Some(e)=catalogue.get(row as usize){set_value(&mut app,e,t as usize,v);}}
   sync_display(&app);settings_hash(&app)};
  START_SENT.store(true,Ordering::Relaxed);
  record(198,4,[rows.len() as u64,hash as u64,0,0,0,0,0,0]);
 }
}
/// The settings with options hidden online (Playback Slot 1-5, TAIGA-1-US-223): id -> how many options are shown.
fn shown_options(app:&training_mod_tui::App<'static>)->std::collections::HashMap<&'static str,usize>{
 app.tabs.iter().chain(app.profile_tabs.iter()).flat_map(|t|t.submenus.as_vec())
  .filter(|s|s.hidden_tail>0).map(|s|(s.id,s.toggles.len())).collect()
}
/// After Arena: keep the session's GAMEPLAY values, put back this console's own everything else, and save once.
pub fn finish(){
 OPEN.store(false,Ordering::Relaxed);REQUESTED.store(false,Ordering::Relaxed);
 for f in &PLUS_FRAMES{f.store(0,Ordering::Relaxed);}lock_write(&SENDER).pending=None;
 assign(&QUICK_MENU_ACTIVE,false);
 let Some(own)=lock_write(&OWN).take() else{return;};
 let mut changed=false;
 let shown=shown_options(&lock_read(&QUICK_MENU_APP));
 {
  let mut profiles=lock_write(&PROFILES);
  for i in 0..2 {
   let (Ok(session),Ok(mut mine))=(serde_json::to_value(profiles[i]),serde_json::to_value(own.profiles[i])) else{continue;};
   for id in GAMEPLAY {
    let mut kept=session[id].clone();
    // The options hidden online keep this console's own values (its offline Playback Slot picks).
    if let (Some(&n),Some(k),Some(m))=(shown.get(id),kept.as_array_mut(),mine[id].as_array()){for (t,v) in k.iter_mut().enumerate().skip(n){if let Some(o)=m.get(t){*v=o.clone();}}}
    if mine[id]!=kept{changed=true;mine[id]=kept;}
   }
   if let Ok(p)=serde_json::from_value(mine){profiles[i]=p;}
  }
 }
 // The Arena CPU picks aren't session rows since TAIGA-1-US-197: own.menu holds this console's picks as the select and
 // the handshake left them (`set_cpu_pick`, `adopt_cpu_picks`, both before the session's copy).
 *lock_write(&MENU)=own.menu;
 unsafe{super::save_states::arena_end();super::arena_native_menu::speed_end();}
 lock_write(&HIDDEN_IDS).clear();
 crate::common::menu::arena_restore_app();
 if changed{crate::common::menu::arena_save();}
 record(122,2,[changed as u64,0,0,0,0,0,0,0]);
}
pub fn exiting()->bool{read(&SESSION).exiting}
pub fn paused()->bool{read(&SESSION).paused}
/// The shared TUI is open on this console (and so on the other).
pub fn is_open()->bool{OPEN.load(Ordering::Relaxed)}

/// The menu actions of one UI epoch's buttons, with Build 5's mapping per controller (common::menu::drive_menu).
fn menu_actions(style:ControllerStyle,presses:ButtonBitfield,held:ButtonBitfield,released:ButtonBitfield)->u16{
 use crate::common::button_config::button_mapping as on;
 let mut m=0u16;
 if on(ButtonConfig::A,style,presses){m|=menu::A;}
 if on(ButtonConfig::B,style,presses){m|=menu::B;}
 if on(ButtonConfig::X,style,presses){m|=menu::X;}
 let y_held=on(ButtonConfig::Y,style,held);
 if on(ButtonConfig::Y,style,presses){Y_CHORDED.store(false,Ordering::Relaxed);}
 let mut chord=false;
 if style==ControllerStyle::GCController {
  if on(ButtonConfig::ZL,style,presses){if y_held{chord=true;m|=menu::CPU_PREV;}else{m|=menu::TAB_PREV;}}
  if on(ButtonConfig::ZR,style,presses){if y_held{chord=true;m|=menu::CPU_NEXT;}else{m|=menu::TAB_NEXT;}}
  if on(ButtonConfig::R,style,presses){m|=menu::RESET;}
 }else{
  if on(ButtonConfig::ZL,style,presses){m|=menu::TAB_PREV;}
  if on(ButtonConfig::ZR,style,presses){m|=menu::TAB_NEXT;}
  if on(ButtonConfig::L,style,presses){chord|=y_held;m|=menu::CPU_PREV;}
  if on(ButtonConfig::R,style,presses){if y_held{chord=true;m|=menu::RESET;}else{m|=menu::CPU_NEXT;}}
 }
 if chord{Y_CHORDED.store(true,Ordering::Relaxed);}
 if on(ButtonConfig::Y,style,released){if !Y_CHORDED.load(Ordering::Relaxed){m|=menu::Y_CLEAR;}Y_CHORDED.store(true,Ordering::Relaxed);}
 if presses.dpad_left()||presses.l_left()||presses.r_left(){m|=menu::LEFT;}
 if presses.dpad_right()||presses.l_right()||presses.r_right(){m|=menu::RIGHT;}
 if presses.dpad_up()||presses.l_up()||presses.r_up(){m|=menu::UP;}
 if presses.dpad_down()||presses.l_down()||presses.r_down(){m|=menu::DOWN;}
 m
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
/// Apply one Menu command to the TUI (both consoles, same frame). Returns whether a setting changed.
/// The TUI's CPU tabs: the CPUs in play by the agreed No. of CPUs (TAIGA-1-US-217). With one CPU only that CPU's tab is
/// offered and the edited CPU moves to it, so the settings go to the CPU in play, not the parked one. Slot 1 is CPU 1
/// (entry 2), slot 2 CPU 2 (entry 3). Agreed values only, so both consoles edit the same profile.
fn active_cpus(app:&mut training_mod_tui::App<'static>){
 let parks=super::arena_native_menu::parks(native_values()[4] as u32);
 app.cpu_is_active=[false,parks!=2,parks!=3];
 app.snap_to_active_cpu();
}
fn apply_menu(app:&mut training_mod_tui::App<'static>,mask:u16)->bool{
 // No. of CPUs may have changed since the TUI opened: the tabs hold the CPU in play's profile before any press.
 active_cpus(app);
 {let want=app.edit_profile();if app.loaded_profile!=Some(want){crate::common::menu::load_profile_into_tabs(app,want);app.loaded_profile=Some(want);}}
 let before:std::collections::HashMap<(bool,&'static str),SubMenu<'static>>=all_submenus(app).into_iter().map(|(p,s)|((p,s.id),s.clone())).collect();
 for bit in 0..13 {
  let action=1u16<<bit;if mask&action==0{continue;}
  match action {
   // A hidden row isn't in the menu; this only guards against one ever being selected.
   menu::A=>{if !(app.page==AppPage::SUBMENU&&hidden_now(app.selected_submenu().id)){
    // The sender checked the choice against its own console (TAIGA-1-US-189): apply it here as sent.
    training_mod_tui::GATE_BYPASS.store(true,Ordering::Relaxed);app.on_a();training_mod_tui::GATE_BYPASS.store(false,Ordering::Relaxed);}},
   menu::B=>app.on_b(),menu::X=>app.on_x(),menu::TAB_PREV=>app.on_zl(),menu::TAB_NEXT=>app.on_zr(),
   menu::CPU_PREV=>{app.switch_cpu(-1);},menu::CPU_NEXT=>{app.switch_cpu(1);},menu::RESET=>app.on_r(),menu::Y_CLEAR=>app.on_y(),
   menu::LEFT=>app.on_left(),menu::RIGHT=>app.on_right(),menu::UP=>app.on_up(),menu::DOWN=>app.on_down(),
   _=>{},
  }
  if app.page==AppPage::CLOSE{break;}
 }
 // A hidden row keeps its value; the profile choice stays Arena's.
 let mut changed=false;
 for (profile,s) in all_submenus(app){
  let Some(old)=before.get(&(profile,s.id)) else{continue;};
  if serde_json::to_value(&*s).ok()==serde_json::to_value(old).ok(){continue;}
  if hidden_now(s.id){*s=old.clone();}else{changed=true;}
 }
 if app.cpu_profile_assign!=ARENA_ASSIGN {app.cpu_profile_assign=ARENA_ASSIGN;app.editing_profile_idx=app.editing_profile_idx.map(|_|app.edit_profile());}
 // The profile tabs' values into PROFILES (the profile being edited), then the other CPU's profile if it switched.
 if let Some(i)=app.loaded_profile{if changed&&i<2{crate::common::menu::save_profile_from_tabs(app,i);DIRTY[i].store(true,Ordering::Relaxed);}}
 let want=app.edit_profile();
 if app.loaded_profile!=Some(want){crate::common::menu::load_profile_into_tabs(app,want);app.loaded_profile=Some(want);}
 changed
}
fn open_shared(){
 REQUESTED.store(false,Ordering::Relaxed);
 if OPEN.swap(true,Ordering::Relaxed){return;}
 let mut app=lock_write(&QUICK_MENU_APP);
 app.cpu_profile_assign=ARENA_ASSIGN;active_cpus(&mut app);
 app.open();
 let profile=app.edit_profile();crate::common::menu::load_profile_into_tabs(&mut app,profile);app.loaded_profile=Some(profile);
 drop(app);
 assign(&QUICK_MENU_ACTIVE,true);assign(&MENU_RECEIVED_INPUT,true);
}
fn close_shared(){
 REQUESTED.store(false,Ordering::Relaxed);
 if !OPEN.swap(false,Ordering::Relaxed){return;}
 crate::training::frame_counter::start_counting(*crate::common::menu::MENU_CLOSE_FRAME_COUNTER);
 assign(&QUICK_MENU_ACTIVE,false);assign(&MENU_RECEIVED_INPUT,true);
}
/// P1's console sends its saved settings that differ from the session's (Build 5's defaults), once both are ready.
/// Since TAIGA-1-US-198 only when the handshake didn't bring them (`begin` applies `latched_start` then): these
/// commands travel in the fighter inputs and held P1's player for about 6 s.
fn send_start(){
 if START_SENT.swap(true,Ordering::Relaxed){return;}
 let Some(own)=read(&OWN) else{return;};
 let cmds:Vec<_>=start_rows(&own.menu,&own.profiles).into_iter().map(|(row,t,v)|row_packet(row as usize,t as usize,v)).collect();
 let sender=lock_read(&SENDER);let mut queue=lock_write(&OUTBOX);
 for p in &cmds{queue.push(&sender,p.cpu,p.field,p.index,p.on);}
 record(122,1,[cmds.len() as u64,0,0,0,0,0,0,0]);
}
/// The start rows (TAIGA-1-US-198): what `send_start` sends for these saved settings, as (row, toggle, value). Computed
/// against a private session TUI (Build 5's defaults, the catalogue of the full menu, then the hidden rows taken out:
/// they have no session values, so they're never sent), and the default profiles, as `begin` leaves the session.
pub fn start_rows(menu:&TrainingModpackMenu,profiles:&[CpuProfile;2])->Vec<(u16,u8,u8)>{
 let mut app=crate::common::menu::arena_default_app(ARENA_ASSIGN);
 let catalogue=build_catalogue(&app);
 crate::common::menu::hide_rows_in(&mut app,hidden);
 // Options hidden online (Playback Slot 1-5, TAIGA-1-US-223): a saved value there isn't sent, so the session never has it.
 let shown=shown_options(&app);
 let root=serde_json::to_value(&app).unwrap_or_default();let base=serde_json::to_value(CpuProfile::default()).unwrap_or_default();
 let mine=[serde_json::to_value(*menu).unwrap_or_default(),serde_json::to_value(profiles[0]).unwrap_or_default(),serde_json::to_value(profiles[1]).unwrap_or_default()];
 let mut out=Vec::new();
 for (row,e) in catalogue.iter().enumerate(){
  let mut want=json_values(&mine[e.target as usize],e.id);let have=json_values(if e.target==0{&root}else{&base},e.id);
  if e.slider_end.is_none(){if let Some(&n)=shown.get(e.id){for v in want.iter_mut().skip(n){*v=0;}}}
  for (t,v) in row_commands(e,&want,&have){out.push((row as u16,t as u8,v));}
 }
 out
}
/// Whether an Arena session holds this console's settings (between `begin` and `finish`): MENU and PROFILES are the
/// session's then, not the saved ones.
pub fn in_session()->bool{read(&OWN).is_some()}
/// This console's saved settings outside a session, and a key that changes with them.
pub fn saved_settings()->(String,TrainingModpackMenu,[CpuProfile;2]){
 let menu=read(&MENU);let p=read(&PROFILES);let profiles=[p[0],p[1]];
 let key=format!("{}|{}|{}",serde_json::to_string(&menu).unwrap_or_default(),serde_json::to_string(&profiles[0]).unwrap_or_default(),serde_json::to_string(&profiles[1]).unwrap_or_default());
 (key,menu,profiles)
}
pub unsafe fn mapping(idx:i32,s:&mut SomeControllerStruct,out:&mut MappedInputs)->bool {
 if !super::arena::active(){return false;}
 // A player mapped past P2 gets no + or menu handling here (TAIGA-1-US-213): logged once per index and session.
 if !(0..2).contains(&idx){if (2..8).contains(&idx)&&OUTSIDE.fetch_or(1<<idx,Ordering::Relaxed)&(1<<idx)==0{record(218,idx as u32,[(*s.controller).controller_id as u64,0,0,0,0,0,0,0]);}return false;}
 super::arena_pause::mapping_trace();
 LOCAL.store(idx,Ordering::Relaxed);
 let c=&mut *s.controller;super::arena_native_menu::pad(c.controller_id);let b=c.current_buttons;
 let now=u32::from_le_bytes(b.into_bytes());let epoch=super::arena_native_menu::input_epoch();
 let (edges,repeat)=lock_write(&TUI_INPUT).sample(epoch,now);
 let released=if LAST_EPOCH.swap(epoch,Ordering::Relaxed)!=epoch{LAST_HELD.swap(now,Ordering::Relaxed)&!now}else{0};
 let chord=b.b()&&b.dpad_up();let was=OPEN_HELD.swap(chord,Ordering::Relaxed);
 let state=read(&SESSION);
 if state.ready()&&idx==0{send_start();}
 let open=is_open();
 // + as offline: count the hold; a hold of HOLD_FRAMES opens the TUI, a shorter press toggles the vanilla menu on release.
 // Speed 2/3 runs two input frames a screen frame (TAIGA-1-US-195): the same hold in time is twice the count.
 let hold=if super::arena_native_menu::fast(){2*HOLD_FRAMES}else{HOLD_FRAMES};
 let held_frames=if b.plus()&&!state.exiting{PLUS_FRAMES[idx as usize].fetch_add(1,Ordering::Relaxed)+1}else{0};
 let plus_up=if b.plus(){0}else{PLUS_FRAMES[idx as usize].swap(0,Ordering::Relaxed)};
 // TAIGA-1-US-213: an open request whose View 256 left the outbox without being sent would hold REQUESTED for the rest
 // of the match, and with it both menus (neither + nor the chord opens anything) and this player's fighter input.
 if REQUESTED.load(Ordering::Relaxed)&&!open{
  let sender=lock_read(&SENDER);let queued=lock_read(&OUTBOX).desired(&sender,0,Field::View,256,true)==Some((0,Field::View,256,true));
  if !queued&&REQUESTED.swap(false,Ordering::Relaxed){record(216,idx as u32,[state.ready() as u64,state.exiting as u64,state.paused as u64,sender.pending.map_or(0,|p|p.word()) as u64,0,0,0,0]);}
 }
 let gesture=chord&&!was||held_frames==hold;let short=plus_up>0&&plus_up<hold;
 // Why an open or a + press did nothing (TAIGA-1-US-213), in the probe log.
 if gesture||short{
  let requested=REQUESTED.load(Ordering::Relaxed);
  let refused=if gesture{open||state.exiting||!state.ready()||requested}else{state.exiting||open||requested};
  if refused{let sender=lock_read(&SENDER);let queue=lock_read(&OUTBOX);
   record(214,idx as u32,[gesture as u64,open as u64,state.exiting as u64,state.ready() as u64,requested as u64,state.paused as u64,
    queue.items.len() as u64,sender.pending.map_or(0,|p|p.word()) as u64|((sender.attempts as u64)<<32)]);}
 }
 let want_open=gesture&&!open&&!state.exiting&&state.ready();
 if want_open&&!REQUESTED.swap(true,Ordering::Relaxed){submit_view(256);record(60,idx as u32,[2,0,0,0,0,0,0,0]);}
 if short&&!state.exiting&&!open&&!REQUESTED.load(Ordering::Relaxed) {
  let sender=lock_write(&SENDER);let mut queue=lock_write(&OUTBOX);
  let target=!queue.desired(&sender,0,Field::Control,0,true).map_or(state.paused,|v|v.3);
  if queue.push(&sender,0,Field::Control,0,target){record(74,idx as u32,[target as u64,0,0,0,0,0,0,0]);}
 }
 // The shared menu: this player's presses go out as Menu commands (both consoles apply them). A held direction repeats
 // only when this console has nothing in flight, so a hold never builds a backlog.
 if open&&!state.exiting&&!(chord&&!was) {
  let presses=ButtonBitfield::from_bytes((edges|repeat).to_le_bytes());
  let mut mask=menu_actions(c.style,presses,b,ButtonBitfield::from_bytes(released.to_le_bytes()));
  if edges&15==0&&repeat!=0&&lock_read(&OUTBOX).busy(&lock_read(&SENDER)){mask&=!(menu::LEFT|menu::RIGHT|menu::UP|menu::DOWN);}
  // A choice this console may not make (a DLC fighter it doesn't own, TAIGA-1-US-189) isn't sent.
  if mask&menu::A!=0&&lock_write(&QUICK_MENU_APP).choice_refused(){mask&=!menu::A;}
  if mask!=0{assign(&crate::common::menu::MENU_CONTROLLER_STYLE,c.style);let p=menu_packet(mask);let sender=lock_read(&SENDER);
   if lock_write(&OUTBOX).push(&sender,p.cpu,p.field,p.index,p.on){record(123,idx as u32,[mask as u64,0,0,0,0,0,0,0]);}}
 }
 // Save states (TAIGA-1-US-181): this player's save or load combo goes out as a SaveState command; both consoles run it.
 {let live=!open&&!REQUESTED.load(Ordering::Relaxed)&&!state.paused&&!state.exiting&&state.ready()&&!chord&&!b.plus()
   &&crate::arena_probe::sim()>=crate::arena_probe::practice_start_sim();
  let (save,load)=training_mod_sync::read_with(&MENU,|m|(m.save_state_save,m.save_state_load));
  let held=if live{(combo_held(c.style,b,save) as u32)|((combo_held(c.style,b,load) as u32)<<1)}else{0};
  let was=COMBO_HELD[idx as usize].swap(held,Ordering::Relaxed);
  if held&!was!=0{COMBO_LATCH[idx as usize].store(true,Ordering::Relaxed);}
  else if !combo_any(c.style,b,save)&&!combo_any(c.style,b,load){COMBO_LATCH[idx as usize].store(false,Ordering::Relaxed);}
  for bit in 0..2u32 {if held&(1<<bit)!=0&&was&(1<<bit)==0{
   let sender=lock_read(&SENDER);
   if lock_write(&OUTBOX).push(&sender,1+bit as u8,Field::SaveState,0,true){record(128,idx as u32,[bit as u64,crate::arena_probe::sim() as u64,0,0,0,0,0,0]);}
  }}}
 if state.paused&&!open&&!state.exiting&&!chord{super::arena_native_menu::input(c);}
 if state.ready(){let mut sender=lock_write(&SENDER);let before=sender.pending;lock_write(&OUTBOX).dispatch(&mut sender);if before.is_none(){if let Some(p)=sender.pending{record(97,idx as u32,[p.word() as u64,p.field as u64,p.index as u64,p.cpu as u64,0,0,0,0]);}}}
 let sender=lock_write(&SENDER);let sym=if crate::arena_probe::sim()>=crate::arena_probe::practice_start_sim(){sender.output()}else{0};let transmitting=sender.transmitting();
 // Fighter input stops while: the shared TUI is open (for both players) or this player asked to open it, a shared
 // command is in flight, the vanilla menu is open (for everyone, as offline), the session is exiting, or + is down.
 if open||REQUESTED.load(Ordering::Relaxed)||transmitting||chord||state.paused||state.exiting||b.plus()||plus_up>0
  ||COMBO_LATCH[idx as usize].load(Ordering::Relaxed) {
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
  for i in 0..2 {LAST_CPU[i].store(u32::MAX,Ordering::Relaxed);FLAGS[i].store(0,Ordering::Relaxed);THROW[i].store(0,Ordering::Relaxed);DIRTY[i].store(true,Ordering::Relaxed);}
  LAST_TICK.store(u32::MAX,Ordering::Relaxed);
  record(70,0,[previous as u64,sim as u64,read(&SESSION).signature() as u64,0,0,0,0,0]);
 }
}
pub unsafe fn network_tick(symbols:[u32;2],sim:u32){
 let local=LOCAL.load(Ordering::Relaxed);
 if (0..2).contains(&local)&&crate::arena_probe::sim()>=crate::arena_probe::practice_start_sim() {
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
 if sim>=crate::arena_probe::practice_start_sim()&&!READY_LOGGED.swap(true,Ordering::Relaxed){
  let state=lock_read(&SESSION);record(67,2,[state.signature() as u64,0,0,0,0,state.next[0] as u64,state.next[1] as u64,state.ready() as u64]);
 }
 for src in 0..2 {
  if let Some(p)=arena_wire::take_due(&QUEUE[src][sim as usize%8],sim){
   let (result,state)={let mut state=lock_write(&SESSION);let result=state.apply(src,p);(result,*state)};
   match result {
    Applied::ItemView=>{super::arena_native_menu::item_view(p.cpu,p.index);record(100,src as u32,[p.cpu as u64,p.index as u64,sim as u64,p.seq as u64,state.signature() as u64,0,0,0]);},
    Applied::ItemSpawn=>{super::arena_native_menu::spawn(src,p.cpu,p.index,sim,state.item_serial);},
    Applied::SaveState{load}=>{let slot=super::save_states::arena_request(load);
     record(127,src as u32,[load as u64,slot as u64,sim as u64,p.seq as u64,state.signature() as u64,state.states as u64,0,0]);},
    Applied::Row{row,toggle,value}=>{
     let e=read_clone(&CATALOGUE).get(row).copied();
     let hash={let mut app=lock_write(&QUICK_MENU_APP);if let Some(e)=e{set_value(&mut app,&e,toggle,value);if synced(e.id){sync_display(&app);}}settings_hash(&app)};
     assign(&MENU_RECEIVED_INPUT,true);
     record(63,src as u32,[1,row as u64,toggle as u64,value as u64,e.is_some() as u64,sim as u64,p.seq as u64,hash as u64]);
    },
    Applied::Menu{mask}=>{
     let (changed,hash,closed)=if is_open(){
      let mut app=lock_write(&QUICK_MENU_APP);let changed=apply_menu(&mut app,mask);if changed{sync_display(&app);}let closed=app.page==AppPage::CLOSE;(changed,settings_hash(&app),closed)
     }else{(false,0,false)};
     if closed{close_shared();record(60,src as u32,[0,0,0,0,0,0,0,0]);}
     assign(&MENU_RECEIVED_INPUT,true);
     record(63,src as u32,[0,mask as u64,changed as u64,closed as u64,is_open() as u64,sim as u64,p.seq as u64,hash as u64]);
    },
    Applied::View{value}=>{
     if value==256{open_shared();let (cpu,active,profile)={let app=lock_read(&QUICK_MENU_APP);(app.edit_cpu,app.cpu_is_active,app.edit_profile())};
      // Which CPU tab the TUI opened on and which are offered (TAIGA-1-US-217).
      record(60,src as u32,[1,cpu as u64,active.iter().enumerate().map(|(i,&a)|(a as u64)<<i).sum(),profile as u64,0,0,0,0]);}else if LOCAL.load(Ordering::Relaxed)!=src as i32{apply_view(value);}
     record(92,src as u32,[value as u64,sim as u64,p.seq as u64,state.signature() as u64,0,0,0,0]);
    },
    Applied::Native{old,new}=>{super::arena_native_menu::agreed(p.cpu,new);record(88,src as u32,[p.cpu as u64,old as u64,new as u64,sim as u64,p.seq as u64,state.signature() as u64,0,0]);},
    Applied::Exit{first}=>{close_shared();if first{super::arena_session::request_exit();}record(79,src as u32,[first as u64,sim as u64,p.seq as u64,state.signature() as u64,0,0,0,0]);},
    // The vanilla menu no longer pauses the game (offline it doesn't): input stops instead, in mapping (TAIGA-1-US-173).
    // Offline Training's pause sound as the vanilla menu opens and closes, on both consoles (TAIGA-1-US-213).
    Applied::Pause{old,new}=>{if old!=new{use super::arena_native_menu as n;n::play_system_se(if new{n::SE_MENU_OPEN}else{n::SE_MENU_CLOSE});}record(75,src as u32,[old as u64,new as u64,sim as u64,p.seq as u64,state.signature() as u64,0,0,0]);},
    _=>record(66,src as u32,[match result{Applied::Hello=>1,Applied::Duplicate=>2,_=>3},p.word() as u64,state.ready() as u64,p.seq as u64,0,0,0,0]),
   }
   if result!=Applied::Rejected&&LOCAL.load(Ordering::Relaxed)==src as i32 {
    let mut sender=lock_write(&SENDER);let matching=sender.pending==Some(p);sender.acknowledge(p);
    if matching&&p.field==Field::View{let _=VIEW_DRAFT.compare_exchange(p.index as u32,u32::MAX,Ordering::Relaxed,Ordering::Relaxed);}
    if matching&&p.field==Field::Native{super::arena_native_menu::acknowledged(p.cpu,p.index);}
   }
   record(67,src as u32,[state.signature() as u64,0,0,0,0,state.next[0] as u64,state.next[1] as u64,state.ready() as u64]);
  }
 }
 super::arena_native_menu::item_audit(sim);
}
/// A CPU's category 2 command flags this sim frame: Throw Options' throw (`THROW`, set by `commands`).
pub unsafe fn cat2_flags(b:&mut BattleObjectModuleAccessor)->i32 {
 let entry=WorkModule::get_int(b,*FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
 if !(2..4).contains(&entry){return 0;}
 THROW[entry as usize-2].load(Ordering::Relaxed)
}
pub unsafe fn commands(b:&mut BattleObjectModuleAccessor,cat:i32)->i32 {
 if cat!=FIGHTER_PAD_COMMAND_CATEGORY1{return 0;}
 let entry=WorkModule::get_int(b,*FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);if !(2..4).contains(&entry){return 0;}
 // DI (TAIGA-1-US-185): a CPU out of hitstun drops its pick, as offline's command path does; for Popo and Nana each.
 super::directional_influence::arena_reset(b,entry);
 let i=entry as usize-2;let sim=crate::arena_probe::sim();
 // One in-game frame per agreed simulation frame, before either CPU's logic (TAIGA-1-US-181). Offline the frame is marked
 // due from P1's input mapping, which Arena doesn't run, so without this the CPUs' delays (Aerial Delay, Reaction Time,
 // Ledge Delay, ...) never count down. On the first CPU's call each sim frame, whichever CPU that is: with No. of CPUs 1
 // and CPU 2 in, CPU 1 is parked and returns below, and ticking only from CPU 1 stopped every delay (TAIGA-1-US-217).
 if LAST_TICK.swap(sim,Ordering::Relaxed)!=sim {super::frame_counter::start_frame();super::frame_counter::tick_ingame();}
 if LAST_CPU[i].swap(sim,Ordering::Relaxed)==sim{return FLAGS[i].load(Ordering::Relaxed);}
 // No. of CPUs 1: CPU 2 is parked (arena_native_menu), no commands (TAIGA-1-US-182).
 if super::arena_native_menu::parked(entry as usize){FLAGS[i].store(0,Ordering::Relaxed);THROW[i].store(0,Ordering::Relaxed);return 0;}
 // Arena can destroy P1 before its end-battle callback while CPUs still query
 // commands. The local Training mash path assumes P1 exists for distance tests.
 // Yield to native AI during that gap (also safe during temporary despawn),
 // and clear the mash queue before re-entering if the fighter returns.
 let player=crate::common::try_get_module_accessor(training_mod_consts::FighterId::Player);
 #[cfg(feature="arena_transition_fixture")]
 let player=super::arena::regression_player(player,sim);
 if player.map_or(true,|p|p.is_null()){
  FLAGS[i].store(0,Ordering::Relaxed);THROW[i].store(0,Ordering::Relaxed);DIRTY[i].store(true,Ordering::Relaxed);
  if !MISSING_PLAYER[i].swap(true,Ordering::Relaxed){record(69,entry as u32,[1,player.is_some() as u64,0,0,0,0,0,0]);}
  return 0;
 }
 if MISSING_PLAYER[i].swap(false,Ordering::Relaxed){record(69,entry as u32,[0,0,0,0,0,0,0,0]);}
 ensure_rng(entry);
 super::set_current_entry_id(b);refresh_current_profile(entry);if DIRTY[i].swap(false,Ordering::Relaxed){super::mash::full_reset();}
 let mut flag=super::mash::get_command_flag_cat(b,cat);
 // TAIGA-1-US-223: offline's other command-path rows, in offline's order (`dtm_handle_get_command_flag_cat`,
 // `once_per_frame_per_fighter`), once per agreed simulation frame per CPU, after the shared seed and this CPU's profile.
 let throw=super::throw::get_command_flag_throw_direction(b);THROW[i].store(throw,Ordering::Relaxed);
 WorkModule::set_flag(b,!training_mod_consts::current_profile_with(|p|p.stale_dodges).as_bool(),*FIGHTER_INSTANCE_WORK_ID_FLAG_DISABLE_ESCAPE_PENALTY);
 super::tech::hide_tech();
 super::tech::get_command_flag_cat(b);
 super::clatter::handle_clatter(b);
 super::fast_fall::get_command_flag_cat(b);
 super::arena_rows::audit(b,entry,sim,throw);
 FLAGS[i].store(flag,Ordering::Relaxed);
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
   record(119,entry as u32,[sim as u64,status as u64,previous as u64,0,0,0,0,0]);
  }
 }
 if sim%10==0 {record(64,entry as u32,[0,flag as u32 as u64,StatusModule::status_kind(b) as u64,0,read(&SESSION).signature() as u64,MotionModule::motion_kind(b),super::frame_counter::ingame_frames() as u64,0]);}flag
}
pub unsafe fn aerial_kind(b:&mut BattleObjectModuleAccessor,original:i32)->i32 {
 if !super::arena::active(){return original;}
 let entry=WorkModule::get_int(b,*FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
 if !(2..4).contains(&entry){return original;}
 let state=read(&SESSION);
 if !state.ready()||state.exiting{return original;}
 ensure_rng(entry);
 super::set_current_entry_id(b);refresh_current_profile(entry);
 let kind=super::mash::get_attack_air_kind(b).unwrap_or(original);
 if kind!=original{record(113,entry as u32,[0,original as u32 as u64,kind as u32 as u64,StatusModule::status_kind(b) as u64,MotionModule::motion_kind(b),0,0,0]);}
 kind
}
/// A CPU (P3 or P4) whose session settings run now, for the CPU hooks outside the command path (DI, SDI;
/// TAIGA-1-US-185): Arena practice is running, the session is agreed and not ending, and the CPU isn't parked. Seeds this
/// returns the entry and its session profile, read
/// directly (not through the current-entry cache another fighter's hook may be setting). Call `ensure_rng` before a random
/// pick.
pub unsafe fn arena_cpu(b:&mut BattleObjectModuleAccessor)->Option<(i32,CpuProfile)>{
 if !super::arena::active()||!crate::common::is_fighter(b){return None;}
 let entry=WorkModule::get_int(b,*FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
 if !(2..4).contains(&entry)||super::arena_native_menu::parked(entry as usize){return None;}
 let state=read(&SESSION);
 if !state.ready()||state.exiting{return None;}
 Some((entry,training_mod_consts::get_cpu_profile(entry)))
}
/// `arena_cpu`, for a CPU hook that runs offline code reading the current profile (TAIGA-1-US-223): the shared seed for
/// this thread, and this CPU as the current entry, whose profile cache the command path refreshes each frame.
pub unsafe fn arena_enter(b:&mut BattleObjectModuleAccessor)->Option<i32>{
 let (entry,_)=arena_cpu(b)?;
 ensure_rng(entry);super::set_current_entry_id(b);
 Some(entry)
}
/// The text panel's lines (info_melee), used when Training's own layout isn't there: status only; the TUI itself is
/// drawn in Training's layout (`arena_ui::draw_native`).
pub fn lines()->Vec<String>{
 if exiting(){return Vec::new();} // No overlay on Quit (TAIGA-1-US-193).
 let mut lines=Vec::new();
 if paused()&&!is_open(){lines.push(String::from("Training Menu | + Close | Hold + Mod Menu"));}
 let sender=lock_read(&SENDER);
 if sender.failed{lines.push(String::from("Waiting for agreed input; automatic recovery"));}
 else if !read(&SESSION).ready()&&crate::arena_probe::sim()>=900{lines.push(String::from("Peer setup missing / mismatched; menu edits disabled"));}
 lines
}

// Native UI submits intent; the engine is changed only by agreed network commands.
pub fn native_submit(row:u8,value:u16)->bool{
 let state=read(&SESSION);if !state.ready()||state.exiting{return false;}
 let sender=lock_write(&SENDER);lock_write(&OUTBOX).push(&sender,row,Field::Native,value,true)
}
pub fn native_values()->[u16;14]{read(&SESSION).native}
/// The view to show. A TUI closed from inside (B on its last page, a Menu command both consoles apply) leaves the
/// agreed view at 256; that reads as the native menu's first row, or the native menu's shared navigation stays off
/// for the rest of the match (TAIGA-1-US-182).
pub fn display_view()->u16{let v=VIEW_DRAFT.load(Ordering::Relaxed);let v=if v==u32::MAX{read(&SESSION).view}else{v as u16};if v==256&&!is_open(){super::arena_native_menu::closed_view()}else{v}}
/// B on the native menu's main page (TAIGA-1-US-193): resume, as + does; both consoles close the menu on the agreed frame.
pub fn native_close(){
 let state=read(&SESSION);if !state.ready()||state.exiting||!state.paused{return;}
 let sender=lock_write(&SENDER);let mut queue=lock_write(&OUTBOX);
 if queue.push(&sender,0,Field::Control,0,false){record(74,LOCAL.load(Ordering::Relaxed) as u32,[0,1,0,0,0,0,0,0]);}
}
pub fn native_exit()->bool{
 let state=read(&SESSION);if state.exiting{return true;}if !state.ready(){return false;}
 let sender=lock_read(&SENDER);lock_write(&OUTBOX).push(&sender,0,Field::Control,1,true)
}

pub fn submit_view(value:u16){if value!=64&&!arena_wire::view_valid(value){return;}record(96,LOCAL.load(Ordering::Relaxed) as u32,[value as u64,0,0,0,0,0,0,0]);if value!=256{VIEW_DRAFT.store(value as u32,Ordering::Relaxed);}let sender=lock_read(&SENDER);lock_write(&OUTBOX).push(&sender,0,Field::View,value,true);}
pub fn item_submit(category:u8,index:u16,spawn:bool)->bool{
 let state=read(&SESSION);if !state.ready()||state.exiting||!state.paused{return false;}
 let sender=lock_read(&SENDER);lock_write(&OUTBOX).push(&sender,category,if spawn{Field::ItemSpawn}else{Field::ItemView},index,true)
}
/// The other console's native menu focus (below 64).
fn apply_view(value:u16){
 // A local draft of the native menu's focus wins until it is applied.
 let draft=VIEW_DRAFT.load(Ordering::Relaxed);if draft!=u32::MAX&&draft!=value as u32{return;}
 super::arena_native_menu::shared_view(value);
}
