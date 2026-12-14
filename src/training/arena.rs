//! Private Arena experiment: L+R+A uses native mapped input transport.
use core::sync::atomic::{AtomicBool,AtomicU32,AtomicU64,Ordering};
use smash::app::{BattleObjectModuleAccessor,lua_bind::*};
use smash::lib::lua_const::*;
use crate::common::{input::{SomeControllerStruct,MappedInputs,Buttons},is_fighter};
use training_mod_sync::*;
#[cfg(feature="arena_transition_fixture")]
mod transition_fixture;
#[cfg(feature="arena_transition_fixture")]
pub(super) fn regression_player(p:Option<*mut BattleObjectModuleAccessor>,sim:u32)->Option<*mut BattleObjectModuleAccessor>{transition_fixture::player_lookup(p,sim)}
const ZERO:AtomicU32=AtomicU32::new(0);
const MAX:AtomicU32=AtomicU32::new(u32::MAX);
const EMPTY:AtomicU64=AtomicU64::new(0);
static RUNNING:AtomicBool=AtomicBool::new(false);
static INPUT:[AtomicU32;8]=[ZERO;8];
static ENCODED:[AtomicU32;8]=[ZERO;8];
static HELD:[AtomicU32;2]=[ZERO;2];
static LAST:[AtomicU32;4]=[MAX;4];
static QUEUE:[AtomicU64;8]=[EMPTY;8];
static COMMITTED:AtomicU32=AtomicU32::new(u32::MAX);
static RESET_MASK:AtomicU32=AtomicU32::new(0);
static CLOCK:AtomicU32=AtomicU32::new(0);
static LAYOUTS:AtomicU32=AtomicU32::new(0);
static DISPLAY_LAST:[AtomicU32;4]=[MAX;4];
// Where each fighter stood at the match's start (TAIGA-1-US-218): x and y bits, and its facing. L+R+A puts it back
// there. Taken from the game's own placement on the frames before practice input opens, so it's the same on both
// consoles (the simulation runs in lockstep) and nothing is sent. u64::MAX = not seen yet this phase.
const UNSEEN:AtomicU64=AtomicU64::new(u64::MAX);
static START_POS:[AtomicU64;4]=[UNSEEN;4];
static START_LR:[AtomicU32;4]=[ZERO;4];
pub(super) fn active()->bool {RUNNING.load(Ordering::Relaxed)&&crate::arena_probe::arena_active()}
pub fn begin_match(){
    super::shield::begin_arena();
    #[cfg(feature="arena_transition_fixture")]
    transition_fixture::begin();
    super::arena_native_menu::begin();
    super::arena_ui::forget_panes();
    super::arena_session::begin();
    super::arena_pause::begin();
    super::arena_menu::begin();
    for a in INPUT.iter().chain(ENCODED.iter()).chain(HELD.iter()){a.store(0,Ordering::Relaxed);}
    for a in &LAST {a.store(u32::MAX,Ordering::Relaxed);}
    for a in &DISPLAY_LAST {a.store(u32::MAX,Ordering::Relaxed);}
    for a in &QUEUE {a.store(0,Ordering::Relaxed);}
    COMMITTED.store(u32::MAX,Ordering::Relaxed);RESET_MASK.store(0,Ordering::Relaxed);CLOCK.store(0,Ordering::Relaxed);
    for a in &START_POS {a.store(u64::MAX,Ordering::Relaxed);}
    RUNNING.store(true,Ordering::Relaxed);
}
pub fn finish_match(){super::arena_pause::finish();super::arena_menu::finish();RUNNING.store(false,Ordering::Relaxed);}
// Only map here. Never apply a reset from unsynchronized local physical input.
pub unsafe fn encode_mapping(idx:i32,s:&mut SomeControllerStruct,out:&mut MappedInputs){
    if !(0..8).contains(&idx)||!active(){return;}
    if super::arena_menu::mapping(idx,s,out){return;}
    let b=s.controller.current_buttons;let chord=b.l()&&b.r()&&b.a();
    if chord {*out=MappedInputs{buttons:Buttons::APPEAL_HI|Buttons::APPEAL_LW|Buttons::APPEAL_SL|Buttons::APPEAL_SR,
        lstick_x:0,lstick_y:0,rstick_x:0,rstick_y:0};}
    if ENCODED[idx as usize].swap(chord as u32,Ordering::Relaxed)!=chord as u32 {
        crate::arena_probe::record(51,idx as u32,[chord as u64,out.buttons.bits() as u64,
            crate::arena_probe::practice_round() as u64,0,0,0,0,0]);
    }
}
unsafe fn marker(b:&mut BattleObjectModuleAccessor)->bool {
    [*CONTROL_PAD_BUTTON_APPEAL_HI,*CONTROL_PAD_BUTTON_APPEAL_LW,
     *CONTROL_PAD_BUTTON_APPEAL_S_L,*CONTROL_PAD_BUTTON_APPEAL_S_R].iter()
        .all(|&button|ControlModule::check_button_on(b,button))
}
pub unsafe fn commands(b:&mut BattleObjectModuleAccessor,category:i32,flag:i32)->i32 {
    if !active()||!is_fighter(b){return flag;}
    if category==FIGHTER_PAD_COMMAND_CATEGORY1 {display_tick(b);return flag | super::arena_menu::commands(b,category);}
    if category!=FIGHTER_PAD_COMMAND_CATEGORY2 {return flag;}
    let flag=flag | super::arena_menu::cat2_flags(b);
    let entry=WorkModule::get_int(b,*FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    if (0..2).contains(&entry)&&super::arena_menu::symbol(b).count_ones()>=2{
        return flag & !(*FIGHTER_PAD_CMD_CAT2_FLAG_APPEAL_HI|*FIGHTER_PAD_CMD_CAT2_FLAG_APPEAL_LW|
            *FIGHTER_PAD_CMD_CAT2_FLAG_APPEAL_S_L|*FIGHTER_PAD_CMD_CAT2_FLAG_APPEAL_S_R|
            *FIGHTER_PAD_CMD_CAT2_FLAG_APPEAL_SMASH);
    }
    flag
}
/// The display rows in Arena practice (TAIGA-1-US-181), once per fighter per simulation frame: the hitbox display for
/// every fighter, and Frame Advantage (this console's player against each CPU) from P1's call. They draw only.
unsafe fn display_tick(b:&mut BattleObjectModuleAccessor){
    let entry=WorkModule::get_int(b,*FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    if !(0..4).contains(&entry){return;}
    let sim=crate::arena_probe::sim();
    if DISPLAY_LAST[entry as usize].swap(sim,Ordering::Relaxed)==sim{return;}
    crate::hitbox_visualizer::get_command_flag_cat(b);
    if entry==0 {super::combo::arena_once_per_frame(super::arena_menu::local_player());}
}
// Limited position/damage reset. Preserve native clock, score, RNG, articles.
pub unsafe fn practice_tick(b:&mut BattleObjectModuleAccessor){
    if !active(){return;}
    let entry=WorkModule::get_int(b,*FIGHTER_INSTANCE_WORK_ID_INT_ENTRY_ID);
    if !(0..4).contains(&entry){return;}
    let sim=crate::arena_probe::sim();
    #[cfg(feature="arena_transition_fixture")]
    transition_fixture::tick(b,entry,sim);
    #[cfg(feature="arena_transition_fixture")]
    if transition_fixture::omit_callback(entry,sim){return;}
    // Every surviving fighter can observe a phase change. P1 may be absent.
    if CLOCK.swap(sim,Ordering::Relaxed)>sim {
        super::arena_native_menu::phase_reset();
        for a in &QUEUE {a.store(0,Ordering::Relaxed);}
        for a in &HELD {a.store(0,Ordering::Relaxed);}
        for a in &LAST {a.store(u32::MAX,Ordering::Relaxed);}
        COMMITTED.store(u32::MAX,Ordering::Relaxed);RESET_MASK.store(0,Ordering::Relaxed);
        for a in &START_POS {a.store(u64::MAX,Ordering::Relaxed);}
        crate::arena_probe::record(57,entry as u32,[sim as u64,0,0,0,0,0,0,0]);
    }
    if LAST[entry as usize].swap(sim,Ordering::Relaxed)==sim{return;}
    note_start(b,entry as usize,sim);
    super::arena_menu::tick(b,entry,sim);
    super::arena_native_menu::tick(b,entry as usize);
    // Save states (TAIGA-1-US-181): both consoles, every fighter, the same frames. Here, with L+R+A's reset, and not in
    // the command hook: a fighter placed there mid-jump was put back on its old path by the frame's later update.
    // TAIGA-1-US-223: a load's buffs and held item read the fighter's own profile (current entry; P3/P4's cache is
    // refreshed on the command path) and pick from the shared seed.
    // P1 and P2 (humans online) get the default profile, not what this console's offline frames left in their cache.
    if entry<2 {training_mod_consts::set_profile_cache(entry,training_mod_consts::CpuProfile::default());}
    super::arena_menu::ensure_rng(entry);super::set_current_entry_id(b);
    super::save_states::save_states(b);
    if entry<2 {
        let held=marker(b) as u32;
        if HELD[entry as usize].swap(held,Ordering::Relaxed)!=held {
            crate::arena_probe::record(52,entry as u32,[held as u64,(sim+2) as u64,
                crate::arena_probe::practice_round() as u64,0,0,0,0,0]);
            if held!=0&&sim>=crate::arena_probe::practice_start_sim() {
                let due=sim+2;let cell=&QUEUE[due as usize%8];let old=cell.load(Ordering::Relaxed);
                let mask=if (old>>32) as u32==due {old as u32}else{0};
                cell.store(((due as u64)<<32)|(mask|(1<<entry)) as u64,Ordering::Relaxed);
            }
        }
    }
    let mask=if COMMITTED.swap(sim,Ordering::Relaxed)!=sim {
        let mask=super::arena_wire::take_reset(&QUEUE[sim as usize%8],sim);
        RESET_MASK.store(mask,Ordering::Relaxed);
        if mask!=0 {crate::arena_probe::record(53,0,[crate::arena_probe::practice_round() as u64,sim as u64,mask as u64,0,0,0,0,0]);}
        mask
    }else{RESET_MASK.load(Ordering::Relaxed)};
    if mask==0{return;}
    // A parked CPU (No. of CPUs 1, TAIGA-1-US-182) stays out of play through a reset.
    if super::arena_native_menu::parked(entry as usize){return;}
    let before=DamageModule::damage(b,0);super::arena_native_menu::reset_damage(b,entry as usize);
    KineticModule::clear_speed_all(b);
    let pos=match start_spot(entry as usize){
        // The match's start spot and facing, standing (TAIGA-1-US-218). Forced as a save-state load is online: a
        // fighter in hitstun or a grab refuses a request.
        Some((x,y,lr))=>{
            let pos=smash::phx::Vector3f{x,y,z:0.0};
            PostureModule::set_pos(b,&pos);PostureModule::set_lr(b,lr);
            GroundModule::attach_ground(b,false);
            StatusModule::set_situation_kind(b,smash::app::SituationKind(*SITUATION_KIND_GROUND),false);
            StatusModule::change_status_force(b,*FIGHTER_STATUS_KIND_WAIT,false);
            pos
        }
        // Not seen at the start (it joined later): the old spread over the middle, dropped in.
        None=>{
            let pos=smash::phx::Vector3f{x:-30.0+20.0*entry as f32,y:12.0,z:0.0};
            PostureModule::set_pos(b,&pos);PostureModule::set_lr(b,if entry<2 {1.0}else{-1.0});
            StatusModule::change_status_request(b,*FIGHTER_STATUS_KIND_FALL,false);
            pos
        }
    };
    crate::arena_probe::record(54,entry as u32,[crate::arena_probe::practice_round() as u64,sim as u64,mask as u64,
        before.to_bits() as u64,pos.x.to_bits() as u64,pos.y.to_bits() as u64,
        StatusModule::status_kind(b) as u64,DamageModule::damage(b,0).to_bits() as u64]);
    // Op 180 (TAIGA-1-US-218): where L+R+A put it, and its facing; v4 = 1 at the match's start spot, 0 the fallback.
    crate::arena_probe::record(180,entry as u32,[sim as u64,pos.x.to_bits() as u64,pos.y.to_bits() as u64,
        PostureModule::lr(b).to_bits() as u64,start_spot(entry as usize).is_some() as u64,0,0,0]);
}
/// Keeps a fighter's spot where the match started it: its first grounded frame, before practice input opens
/// (TAIGA-1-US-218). The first, not the last: a CPU can already walk a few frames before input opens (Build 9 on
/// hardware: CPU 2 at -38.95 by sim 10, from a start at -40). Op 179: [sim, x, y, lr] when kept.
unsafe fn note_start(b:&mut BattleObjectModuleAccessor,entry:usize,sim:u32){
    if sim>crate::arena_probe::practice_start_sim(){return;}
    if START_POS[entry].load(Ordering::Relaxed)!=u64::MAX{return;}
    if StatusModule::situation_kind(b)!=*SITUATION_KIND_GROUND{return;}
    let (x,y,lr)=(PostureModule::pos_x(b),PostureModule::pos_y(b),PostureModule::lr(b));
    let bits=((x.to_bits() as u64)<<32)|y.to_bits() as u64;
    START_LR[entry].store(lr.to_bits(),Ordering::Relaxed);
    if START_POS[entry].swap(bits,Ordering::Relaxed)!=bits{
        crate::arena_probe::record(179,entry as u32,[sim as u64,x.to_bits() as u64,y.to_bits() as u64,lr.to_bits() as u64,0,0,0,0]);
    }
}
/// The match's start spot for L+R+A: (x, y, facing), or None if this fighter wasn't seen grounded before practice input.
fn start_spot(entry:usize)->Option<(f32,f32,f32)>{
    let bits=START_POS[entry].load(Ordering::Relaxed);
    if bits==u64::MAX{return None;}
    let lr=f32::from_bits(START_LR[entry].load(Ordering::Relaxed));
    Some((f32::from_bits((bits>>32) as u32),f32::from_bits(bits as u32),if lr<0.0{-1.0}else{1.0}))
}
pub unsafe fn observe_inputs(idx:i32,s:&mut SomeControllerStruct){
    if !(0..8).contains(&idx)||!crate::arena_probe::arena_active(){return;}
    let b=s.controller.current_buttons;
    let mask=(b.plus() as u32)|((b.b()&&b.dpad_up()) as u32)<<1|((b.l()&&b.r()&&b.a()) as u32)<<2;
    if INPUT[idx as usize].swap(mask,Ordering::Relaxed)!=mask {
        crate::arena_probe::record(32,idx as u32,[mask as u64,read(&crate::common::menu::QUICK_MENU_ACTIVE) as u64,
            crate::common::is_training_mode() as u64,crate::common::TRAINING_MENU_ADDR as usize as u64,0,0,0,0]);
    }
}
pub fn observe_layout(name:&str){
    let bit=match name {"info_melee"=>1,"info_training"=>2,"pause_training"=>4,_=>return};
    if LAYOUTS.fetch_or(bit,Ordering::Relaxed)&bit==0 {crate::arena_probe::record(33,0,[bit as u64,0,0,0,0,0,0,0]);}
}

/// This console's Arena CPU picks from its mod menu (TAIGA-1-US-183), for the handshake hello.
pub fn cpu_picks()->[u8;4]{super::arena_menu::cpu_picks()}

/// The Arena character select's CPU pick into this console's own CPU rows (TAIGA-1-US-184).
pub fn set_cpu_pick(cpu:usize,fighter:u8,costume:u8){super::arena_menu::set_cpu_pick(cpu,fighter,costume)}
/// This match's agreed CPU picks into the menu before the session starts (TAIGA-1-US-184).
pub fn adopt_cpu_picks(pick:[u8;4]){super::arena_menu::adopt_cpu_picks(pick)}
pub fn set_cpu_level(cpu:usize,level:u8){super::arena_menu::set_cpu_level(cpu,level)}
pub fn pick_level(byte:u8)->u8{super::arena_menu::pick_level(byte)}
/// Save the menu to the settings file.
pub fn save_menu(){crate::common::menu::arena_save()}
