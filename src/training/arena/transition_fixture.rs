//! Hardware-only regression fixture, excluded from normal builds.
//! Hold fighters apart to force a native score tie; native timeout enters Sudden
//! Death. Then force real eliminations so P1 is absent while CPU callbacks run.
//! No report/controller/network hooks or object-manager pointers are changed.
use core::sync::atomic::{AtomicU32,Ordering::Relaxed};
use smash::app::{BattleObjectModuleAccessor,lua_bind::*};
use smash::lib::lua_const::*;
static CLOCK:AtomicU32=AtomicU32::new(0);
static PHASE:AtomicU32=AtomicU32::new(0);
pub fn begin(){CLOCK.store(0,Relaxed);PHASE.store(0,Relaxed);}
pub fn omit_callback(entry:i32,sim:u32)->bool{
 let omit=crate::arena_probe::practice_round()<=2&&PHASE.load(Relaxed)>0&&entry==0&&sim<30;
 if omit&&sim==1{crate::arena_probe::record(71,0,[3,sim as u64,0,0,0,0,0,0]);}
 omit
}
// Inject only at the Arena mash caller's lookup boundary. Native objects,
// network stations, other engine lookups and report inputs remain intact.
// Both absence forms must suppress added mash, then recover on the same frame.
pub fn player_lookup(p:Option<*mut BattleObjectModuleAccessor>,sim:u32)->Option<*mut BattleObjectModuleAccessor>{
 if crate::arena_probe::practice_round()>2{return p;}
 let phase=PHASE.load(Relaxed);
 if (phase==0&&(1400..1520).contains(&sim))||(phase>0&&(600..720).contains(&sim)){return None;}
 if (phase==0&&(1600..1720).contains(&sim))||(phase>0&&(800..920).contains(&sim)){return Some(core::ptr::null_mut());}
 p
}
pub unsafe fn tick(b:&mut BattleObjectModuleAccessor,entry:i32,sim:u32){
 if crate::arena_probe::practice_round()>2{return;}
 let old=CLOCK.swap(sim,Relaxed);
 if old>1000&&sim<old {
  PHASE.fetch_add(1,Relaxed);
  crate::arena_probe::record(71,0,[1,old as u64,sim as u64,0,0,0,0,0]);
 }
 let phase=PHASE.load(Relaxed);
 // Round 1 eliminates P1 first, round 2 eliminates P2 first. Leave one CPU
 // alive until native end. This covers a missing source on either peer.
 let first=if crate::arena_probe::practice_round()==1{0}else{1};
 let eliminate=phase>0&&((entry==first&&sim>=1200)||(entry<2&&sim>=1800)||(entry==2&&sim>=2400));
 if sim%100==0&&entry==3 {
  let mut mask=0;
  for (i,id) in [training_mod_consts::FighterId::Player,training_mod_consts::FighterId::CPU,training_mod_consts::FighterId::CPU2,training_mod_consts::FighterId::CPU3].iter().enumerate(){
   if crate::common::try_get_module_accessor(*id).map_or(false,|p|!p.is_null()){mask|=1<<i;}
  }
  crate::arena_probe::record(71,3,[2,phase as u64,mask,0,0,0,0,0]);
 }
 if sim<250{return;}
 let status=StatusModule::status_kind(b);
 if status==*FIGHTER_STATUS_KIND_DEAD||status==*FIGHTER_STATUS_KIND_REBIRTH{return;}
 KineticModule::clear_speed_all(b);
 let pos=smash::phx::Vector3f{x:if eliminate{500.0}else{-60.0+40.0*entry as f32},y:15.0,z:0.0};
 PostureModule::set_pos(b,&pos);
 StatusModule::change_status_request(b,*FIGHTER_STATUS_KIND_FALL,false);
}
