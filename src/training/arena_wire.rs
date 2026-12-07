//! Matched-peer profile protocol. Feed Session only from synchronized input.
//! Schema agreement covers this catalogue/defaults, not all game/mod files.
pub const VERSION:u32=3;
pub const SCHEMA:u16=10;
// Native UI input is consumed after sampling. Do not use the game's just_down
// on the next frame: clearing its current buttons can synthesize another edge.
pub struct MenuButtons { held:u32, ticks:u32 }
// Mapping may run several times in one UI frame, including during pause.
// Count held repeat once per UI epoch and never repeat confirmation buttons.
pub struct EpochMenuButtons { buttons:MenuButtons, epoch:Option<u32> }
impl EpochMenuButtons {
 pub const fn new()->Self{Self{buttons:MenuButtons::new(),epoch:None}}
 pub fn sample(&mut self,epoch:u32,now:u32)->(u32,u32){
  if self.epoch==Some(epoch){return (0,0);}
  self.epoch=Some(epoch);self.buttons.sample(now)
 }
}
#[test]
fn menu_repeat_counts_ui_epochs_not_mapping_calls(){
 let mut pad=EpochMenuButtons::new();
 assert_eq!(pad.sample(0,36),(36,0));
 for epoch in 0..24 {
  for _ in 0..4 {assert_eq!(pad.sample(epoch,36),(0,0));}
 }
 assert_eq!(pad.sample(24,36),(0,4));
 assert_eq!(pad.sample(24,36),(0,0));
 assert_eq!(pad.sample(25,0),(0,0));
 assert_eq!(pad.sample(26,32),(32,0));
 for epoch in 27..100 {assert_eq!(pad.sample(epoch,32),(0,0));}
}
impl MenuButtons {
 pub const fn new()->Self{Self{held:0,ticks:0}}
 pub fn sample(&mut self,now:u32)->(u32,u32){
  let down=now & !self.held;let dirs=now&15;
  self.ticks=if dirs==0||dirs!=self.held&15{0}else{self.ticks.saturating_add(1)};
  self.held=now;
  (down,if dirs!=0&&self.ticks>=24&&(self.ticks-24)%6==0{dirs}else{0})
 }
}
#[test]
fn menu_buttons_hold_and_release(){
 let mut pad=MenuButtons::new();
 assert_eq!(pad.sample(32),(32,0));
 for _ in 0..90{assert_eq!(pad.sample(32),(0,0));}
 assert_eq!(pad.sample(0),(0,0));assert_eq!(pad.sample(32),(32,0));
 pad.sample(0);assert_eq!(pad.sample(4),(4,0));
 for _ in 1..24{assert_eq!(pad.sample(4),(0,0));}
 assert_eq!(pad.sample(4),(0,4));
 for _ in 0..5{assert_eq!(pad.sample(4),(0,0));}
 assert_eq!(pad.sample(4),(0,4));assert_eq!(pad.sample(2),(2,0));
}
pub const FRAME_TICKS:u32=2;
pub const RETRY_TICKS:u32=180;
pub const ACTION_NAMES:[&str;22]=["None","Jab","Forward Tilt","Up Tilt","Down Tilt","Forward Smash","Up Smash","Down Smash","Neutral Special","Side Special","Up Special","Down Special","Grab","Jump","Spot Dodge","Roll Forward","Roll Backward","Neutral Air","Forward Air","Back Air","Up Air","Down Air"];
// Native row IDs are stable within the signature-checked 13.0.5 UI.
pub fn view_valid(v:u16)->bool {let row=v&31;let page=(v>>5)&3;if v&256!=0 {page<4&&row<if page==2{2}else if page==3{1}else if page==1{ACTION_NAMES.len() as u16}else{17}}else{v<64&&((page==0&&(row<=6||row==13))||(page==1&&((7..=13).contains(&row))))}}
#[test]
fn aerial_catalogue_requires_matching_schema_and_valid_action_views(){
 for cpu in 0..2 {for index in 17..22 {
  let p=Packet{cpu,field:Field::Action,index,on:true,seq:1};assert_eq!(Packet::from_word(p.word()),Some(p));
  assert!(view_valid(256|32|((cpu as u16)<<7)|index));
 }}
 assert!(!view_valid(256|32|22));assert!(!view_valid(256|17));
 assert!(view_valid(256|96));assert!(!view_valid(256|97));
 let old=Packet{cpu:0,field:Field::Hello,index:9,on:true,seq:0};assert_eq!(Packet::from_word(old.word()),None);
}
pub fn native_slot(row:u8)->Option<usize>{match row{1=>Some(0),2=>Some(1),4=>Some(2),12=>Some(3),_=>None}}
pub fn native_valid(row:u8,value:u16)->bool{match row{1|12=>value<=999,2=>value<=1,4=>(1..=7).contains(&value),_=>false}}
pub fn native_intent_changed(row:u8,displayed:u32,value:u16)->bool{native_valid(row,value)&&displayed!=value as u32}
// Clear only the local draft actually acknowledged; a newer/reverted intent
// must survive. Shared state equality cannot acknowledge an in-flight edit.
pub fn ack_native_draft(draft:&core::sync::atomic::AtomicU32,value:u16){
 use core::sync::atomic::Ordering::Relaxed;
 let _=draft.compare_exchange(value as u32,u32::MAX,Relaxed,Relaxed);
}
#[derive(Clone,Copy,Debug,PartialEq,Eq)]
#[repr(u8)]
pub enum Field {Trigger=0,Action=1,Hello=2,Control=3,Native=4,View=5,ItemView=6,ItemSpawn=7,Shield=8}
impl Field {fn wire_id(self)->u32{if self==Field::Shield{1}else{self as u32}}}
pub fn item_valid(category:u8,index:u16)->bool{category<4&&index<[88,57,61,26][category as usize]}
#[derive(Clone,Copy,Debug,PartialEq,Eq)]
pub struct Packet {pub cpu:u8,pub field:Field,pub index:u16,pub on:bool,pub seq:u8}
fn crc(p:u32)->u32 {let mut c=255;for i in 0..24 {let mix=((c>>7)^(p>>i))&1;c=(c<<1)&255;if mix!=0 {c^=7;}}c}
impl Packet {
 pub const fn hello()->Self {Self{cpu:0,field:Field::Hello,index:SCHEMA,on:true,seq:0}}
 pub fn word(self)->u32 {let p=self.index as u32|((self.cpu as u32)<<10)|((self.on as u32)<<14)|(self.field.wire_id()<<15)|((self.seq as u32)<<18)|(VERSION<<22);p|(crc(p)<<24)}
 pub fn from_word(w:u32)->Option<Self>{
  let p=w&0xffffff;if w>>24!=crc(p)||p>>22!=VERSION{return None;}
  let index=(p&1023) as u16;let cpu=((p>>10)&15) as u8;let on=p&(1<<14)!=0;let seq=((p>>18)&15) as u8;
  let field=match (p>>15)&7 {
   0 if cpu<2&&index<17=>Field::Trigger,
   1 if cpu<2&&index==22=>Field::Shield,
   1 if cpu<2&&(index as usize)<ACTION_NAMES.len()&&on=>Field::Action,
   3 if cpu==0&&(index==0||index==1&&on)=>Field::Control,
   4 if on&&native_valid(cpu,index)=>Field::Native,
   5 if cpu==0&&on&&(index==64||view_valid(index))=>Field::View,
   6 if on&&item_valid(cpu,index)=>Field::ItemView,
   7 if on&&index>0&&item_valid(cpu,index)=>Field::ItemSpawn,
   2 if index==SCHEMA&&cpu==0&&on&&seq==0=>Field::Hello,_=>return None};
  Some(Self{cpu,field,index,on,seq})
 }
}
// Arena preserves the two mapped LEFT-stick bytes; right-stick bytes are
// absent at the native consumer. Two tagged halves carry one CRC-protected word.
pub const FRAME_MARKER:u32=(1<<10)|(1<<13)|(1<<14);
pub const FRAME_MARKER_HIGH:u32=(1<<12)|(1<<13)|(1<<14);
pub fn carrier(token:u32)->u64 {
 let marker=match token>>16{1=>FRAME_MARKER,2=>FRAME_MARKER_HIGH,_=>return 0};
 marker as u64|(((token&0xffff) as u64)<<32)
}
pub fn frame_payload(raw:u64)->u32 {
 let phase=match raw as u32{FRAME_MARKER=>1,FRAME_MARKER_HIGH=>2,_=>return 0};
 (phase<<16)|((raw>>32) as u32&0xffff)
}
pub fn gameplay_input(raw:u64)->u64 {if matches!(raw as u32,FRAME_MARKER|FRAME_MARKER_HIGH){0}else{raw}}
pub fn symbol(word:u32,tick:u32)->u32 {match tick{0=>0x10000|(word&0xffff),1=>0x20000|(word>>16),_=>0}}
/// Drain the real Arena queue cell exactly once. Counter reuse (Sudden Death)
/// must never replay an already applied packet.
pub fn take_due(cell:&core::sync::atomic::AtomicU64,sim:u32)->Option<Packet>{
 use core::sync::atomic::Ordering::Relaxed;
 let value=cell.load(Relaxed);
 if (value>>32) as u32!=sim||value as u32==0{return None;}
 cell.compare_exchange(value,0,Relaxed,Relaxed).ok()?;
 Packet::from_word(value as u32)
}
/// Consume one reset batch; the caller shares its mask across this frame's
/// fighter callbacks. Reusing a simulation counter cannot replay the batch.
pub fn take_reset(cell:&core::sync::atomic::AtomicU64,sim:u32)->u32{
 use core::sync::atomic::Ordering::Relaxed;
 let value=cell.load(Relaxed);
 if (value>>32) as u32!=sim||value as u32==0{return 0;}
 if cell.compare_exchange(value,0,Relaxed,Relaxed).is_ok(){value as u32}else{0}
}
#[derive(Clone,Copy)]
pub struct Decoder {last:u32,frame:u32,low:u32,started:bool}
impl Decoder {
 pub const fn new()->Self {Self{last:0,frame:0,low:0,started:false}}
 pub fn push(&mut self,token:u32,frame:u32)->Option<Packet>{
  if frame.wrapping_sub(self.frame)>RETRY_TICKS{self.started=false;}
  if token==self.last{return None;}self.last=token;
  if token==0{return None;}self.frame=frame;
  match token>>16 {
   1=>{self.low=token&0xffff;self.started=true;},
   2=>{let valid=self.started;self.started=false;if valid{return Packet::from_word(self.low|((token&0xffff)<<16));}},
   _=>self.started=false,
  }None
 }
}
#[derive(Clone,Copy,Debug,PartialEq,Eq)]
pub struct Profile {pub triggers:u32,pub action:u8,pub shield_hold:bool}
impl Profile {pub const fn new()->Self {Self{triggers:0,action:1,shield_hold:false}}}
#[derive(Clone,Copy,Debug,PartialEq,Eq)]
pub enum Applied {Hello,ItemView,ItemSpawn,View{value:u16},Edit{old:u32,new:u32},Native{old:u16,new:u16},Pause{old:bool,new:bool},Exit{first:bool},Duplicate,Rejected}
#[derive(Clone,Copy)]
pub struct Session {pub item:[u16;2],pub item_serial:u32,pub view:u16,pub native:[u16;4],pub exiting:bool,pub paused:bool,pub profiles:[Profile;2],pub hello:[bool;2],pub next:[u8;2],last:[Option<Packet>;2]}
impl Session {
 pub const fn new()->Self {Self{item:[0,0],item_serial:0,view:0,native:[0,0,1,0],exiting:false,paused:false,profiles:[Profile::new();2],hello:[false;2],next:[0;2],last:[None;2]}}
 pub fn ready(&self)->bool{self.hello[0]&&self.hello[1]}
 pub fn apply(&mut self,src:usize,p:Packet)->Applied {
  if src>=2||Packet::from_word(p.word())!=Some(p){return Applied::Rejected;}
  if self.last[src]==Some(p){return Applied::Duplicate;}
  if p.field==Field::Hello {
   if self.hello[src]{return Applied::Rejected;}
   self.hello[src]=true;self.next[src]=1;self.last[src]=Some(p);return Applied::Hello;
  }
  if !self.ready()||p.seq!=self.next[src]{return Applied::Rejected;}
  if p.field==Field::Control&&p.index==1 {let first=!self.exiting;self.exiting=true;self.paused=false;self.next[src]=(p.seq+1)&15;self.last[src]=Some(p);return Applied::Exit{first};}
  if self.exiting{return Applied::Rejected;}
  if p.field==Field::ItemView||p.field==Field::ItemSpawn{
   self.next[src]=(p.seq+1)&15;self.last[src]=Some(p);
   if p.field==Field::ItemView{self.item=[p.cpu as u16,p.index];self.view=64;return Applied::ItemView;}
   self.item_serial=self.item_serial.wrapping_add(1);return Applied::ItemSpawn;
  }
  if p.field==Field::Control {let old=self.paused;self.paused=p.on;self.next[src]=(p.seq+1)&15;self.last[src]=Some(p);return Applied::Pause{old,new:p.on};}
  if p.field==Field::View {self.view=p.index;self.next[src]=(p.seq+1)&15;self.last[src]=Some(p);return Applied::View{value:p.index};}
  if p.field==Field::Native {let slot=native_slot(p.cpu).unwrap();let old=self.native[slot];self.native[slot]=p.index;self.next[src]=(p.seq+1)&15;self.last[src]=Some(p);return Applied::Native{old,new:p.index};}
  let profile=&mut self.profiles[p.cpu as usize];
  let (old,new)=match p.field {
   Field::Trigger=>{let old=profile.triggers;let bit=1<<p.index;profile.triggers=if p.on {old|bit}else{old&!bit};(old,profile.triggers)},
   Field::Action=>{let old=profile.action;profile.action=p.index as u8;(old as u32,p.index as u32)},
   Field::Shield=>{let old=profile.shield_hold;profile.shield_hold=p.on;(old as u32,p.on as u32)},
   Field::Hello|Field::Control|Field::Native|Field::View|Field::ItemView|Field::ItemSpawn=>unreachable!(),
  };
  self.next[src]=(p.seq+1)&15;self.last[src]=Some(p);Applied::Edit{old,new}
 }
 /// Canonical profile/protocol checksum, not a gameplay or RNG checksum.
 pub fn signature(&self)->u32 {
  let mut h=2166136261u32;
  for i in 0..2 {for b in self.profiles[i].triggers.to_le_bytes().iter().copied().chain([self.profiles[i].action,self.profiles[i].shield_hold as u8,self.next[i],self.hello[i] as u8].iter().copied()){h=(h^b as u32).wrapping_mul(16777619);}}
  h=(h^self.view as u32).wrapping_mul(16777619);
  for v in [self.item[0] as u32,self.item[1] as u32,self.item_serial]{h=(h^v).wrapping_mul(16777619);}
  for v in self.native {for b in v.to_le_bytes(){h=(h^b as u32).wrapping_mul(16777619);}}
  ((h^self.paused as u32).wrapping_mul(16777619)^self.exiting as u32).wrapping_mul(16777619)
 }
}
/// One command in flight. Local echo acknowledges synchronized application,
/// not an independent remote RPC. Timeout preserves the command identity.
pub struct Sender {pub pending:Option<Packet>,pub tick:u32,pub attempts:u32,pub failed:bool,next:u8,waited:u32}
impl Sender {
 pub const fn new()->Self {Self{pending:Some(Packet::hello()),tick:0,attempts:1,failed:false,next:1,waited:0}}
 pub fn submit(&mut self,cpu:u8,field:Field,index:u16,on:bool)->bool {
  let p=Packet{cpu,field,index,on,seq:self.next};
  if self.pending.is_some()||field==Field::Hello||Packet::from_word(p.word())!=Some(p){return false;}
  self.pending=Some(p);self.tick=0;self.attempts=1;self.waited=0;true
 }
 pub fn acknowledge(&mut self,p:Packet){if self.pending==Some(p){self.pending=None;self.failed=false;if p.field!=Field::Hello{self.next=(p.seq+1)&15;}}}
 pub fn transmitting(&self)->bool{self.pending.is_some()}
 pub fn output(&self)->u32 {self.pending.map_or(0,|p|symbol(p.word(),self.tick))}
 // Hold each half until its agreed echo, then wait for application ACK.
 // A timeout automatically repeats both halves with the same sequence.
 pub fn observe(&mut self,echo:u32){
  if self.pending.is_none(){return;}
  self.waited=self.waited.saturating_add(1);
  if self.tick<FRAME_TICKS&&echo==self.output(){self.tick+=1;self.waited=0;}
  if self.waited>=RETRY_TICKS {self.tick=0;self.waited=0;self.attempts=self.attempts.saturating_add(1);}
 }
 #[cfg(test)]pub fn advance(&mut self)->u32{let s=self.output();self.observe(s);s}
}
#[derive(Default)]pub struct Outbox {pub items:std::collections::VecDeque<(u8,Field,u16,bool)>}
impl Outbox {
 pub fn desired(&self,tx:&Sender,cpu:u8,field:Field,index:u16)->Option<(u16,bool)>{
  let key=|c:u8,f:Field,i:u16|c==cpu&&f==field&&(field!=Field::Trigger||i==index);
  self.items.iter().rev().find(|&&(c,f,i,_)|key(c,f,i)).map(|&(_,_,i,on)|(i,on)).or_else(||tx.pending.filter(|p|key(p.cpu,p.field,p.index)).map(|p|(p.index,p.on)))
 }
 pub fn push(&mut self,tx:&Sender,cpu:u8,field:Field,index:u16,on:bool)->bool{
  let p=Packet{cpu,field,index,on,seq:0};if field==Field::Hello||Packet::from_word(p.word()).is_none(){return false;}
  if field!=Field::ItemSpawn&&self.desired(tx,cpu,field,index)==Some((index,on)){return true;}
  // Focus changes coalesce while settings/actions retain their order.
  if field==Field::View{self.items.retain(|v|v.1!=Field::View);}
  self.items.push_back((cpu,field,index,on));true
 }
 pub fn dispatch(&mut self,tx:&mut Sender){if tx.pending.is_none(){if let Some(&(c,f,i,on))=self.items.front(){if tx.submit(c,f,i,on){self.items.pop_front();}}}}
}
#[cfg(test)]mod tests {
 use super::*;
 #[test]fn item_packets_and_duplicate_spawns(){
  for cat in 0..5{for index in 0..129{for field in [Field::ItemView,Field::ItemSpawn]{
   let p=Packet{cpu:cat,field,index,on:true,seq:1};
   assert_eq!(Packet::from_word(p.word()).is_some(),item_valid(cat,index)&&(field!=Field::ItemSpawn||index>0));
  }}}
  let mut a=ready();let mut b=ready();let mut tx=Sender::new();tx.acknowledge(Packet::hello());
  let mut q=Outbox::default();assert!(q.push(&tx,1,Field::ItemView,1,true));
  assert!(q.push(&tx,1,Field::ItemSpawn,1,true));assert!(q.push(&tx,1,Field::ItemSpawn,1,true));
  assert_eq!(q.items.len(),3);let mut rx=Decoder::new();let mut spawns=0;
  for frame in 0..800{q.dispatch(&mut tx);let token=tx.advance();
   if let Some(p)=rx.push(if frame<100{0}else{token},frame){
    let result=a.apply(0,p);assert_eq!(result,b.apply(0,p));assert_ne!(result,Applied::Rejected);
    if result==Applied::ItemSpawn{spawns+=1;}
    let sig=a.signature();assert_eq!(a.apply(0,p),Applied::Duplicate);assert_eq!(sig,a.signature());
    assert_eq!(sig,b.signature());tx.acknowledge(p);
   }
  }
  assert_eq!(spawns,2);assert_eq!(a.item_serial,2);assert_eq!(a.item,[1,1]);
  assert_eq!(Packet::from_word(Packet{index:7,..Packet::hello()}.word()),None);
 }
 fn edit(seq:u8,field:Field,index:u16,on:bool)->Packet{Packet{cpu:0,field,index,on,seq}}
 fn ready()->Session{let mut s=Session::new();assert_eq!(s.apply(0,Packet::hello()),Applied::Hello);assert_eq!(s.apply(1,Packet::hello()),Applied::Hello);s}
 #[test]fn shield_hold_setting_roundtrips_and_syncs_per_cpu(){
  let mut a=ready();let mut b=ready();
  for (src,on,seq) in [(0,true,1),(1,true,1),(0,false,2),(1,false,2)] {
   let p=Packet{cpu:1,field:Field::Shield,index:22,on,seq};assert_eq!(Packet::from_word(p.word()),Some(p));
   for bit in 0..32{assert_eq!(Packet::from_word(p.word()^(1<<bit)),None);}
   assert!(matches!(a.apply(src,p),Applied::Edit{..}));assert!(matches!(b.apply(src,p),Applied::Edit{..}));
   assert_eq!(a.profiles[1].shield_hold,on);assert_eq!(a.signature(),b.signature());
  }
  assert!(!Packet::from_word(Packet{index:23,..Packet{cpu:1,field:Field::Shield,index:22,on:true,seq:1}}.word()).is_some());
 }
 #[test]fn native_catalogue_sync_and_boundaries(){
  let mut a=ready();let mut b=ready();let mut seq=[1,1];
  for row in [1,2,4,12] {for value in 0..=1023 {let p=Packet{cpu:row,field:Field::Native,index:value,on:true,seq:seq[row as usize%2]};
   if !native_valid(row,value){assert_eq!(Packet::from_word(p.word()),None);continue;}
   assert_eq!(Packet::from_word(p.word()),Some(p));for bit in 0..32{assert_eq!(Packet::from_word(p.word()^(1<<bit)),None);}
   let src=row as usize%2;assert!(matches!(a.apply(src,p),Applied::Native{..}));b.apply(src,p);assert_eq!(a.signature(),b.signature());assert_eq!(a.apply(src,p),Applied::Duplicate);seq[src]=(seq[src]+1)&15;
   let mut d=Decoder::new();let mut received=Vec::new();for t in 0..FRAME_TICKS{if let Some(v)=d.push(symbol(p.word(),t),t){received.push(v);}}assert_eq!(received,vec![p]);
  }}
  for row in [0,3,5,6,7,8,9,10,11,13,14,15]{assert!(!native_valid(row,0));}
 }
 #[test]fn coalesced_revert_and_opposing_echo_do_not_drop_or_repeat_intent(){
  use core::sync::atomic::{AtomicU32,Ordering::Relaxed};
  let mut s=ready();let draft=AtomicU32::new(1);
  let p=Packet{cpu:1,field:Field::Native,index:1,on:true,seq:1};
  draft.store(0,Relaxed); // Revert to original value before the first echo.
  s.apply(0,p);ack_native_draft(&draft,p.index);assert_eq!(draft.load(Relaxed),0);
  let revert=Packet{index:0,seq:2,..p};s.apply(0,revert);ack_native_draft(&draft,0);assert_eq!(draft.load(Relaxed),u32::MAX);assert_eq!(s.native[0],0);
  let mine=Packet{index:3,seq:3,..p};let theirs=Packet{index:5,seq:1,..p};draft.store(3,Relaxed);
  s.apply(0,mine);ack_native_draft(&draft,3);s.apply(1,theirs);
  assert_eq!(s.native[0],5);assert_eq!(draft.load(Relaxed),u32::MAX); // No resubmission of the losing edit.
 }
 #[test]fn native_per_frame_refresh_does_not_keep_sender_busy(){
  let mut tx=Sender::new();tx.acknowledge(Packet::hello());let mut rx=Decoder::new();let mut session=ready();
  let mut displayed=0;let mut draft=None;let mut applied=0;
  for frame in 0..800 {
   let desired=if frame<400{1}else{3};
   if native_intent_changed(1,displayed,desired){displayed=desired as u32;draft=Some(desired);}
   if let Some(value)=draft{tx.submit(1,Field::Native,value,true);}
   if let Some(p)=rx.push(tx.advance(),frame){assert!(matches!(session.apply(0,p),Applied::Native{..}));applied+=1;tx.acknowledge(p);if draft==Some(p.index){draft=None;}}
  }
  assert_eq!(applied,2);assert_eq!(session.native[0],3);assert!(tx.pending.is_none());assert_eq!(draft,None);
 }
 #[test]fn pause_is_idempotent_ordered_and_resumes_from_either_source(){
  let mut a=ready();let mut b=ready();
  let commands=[(0,edit(1,Field::Control,0,true)),(1,edit(1,Field::Control,0,true)),(1,edit(2,Field::Control,0,false)),(0,edit(2,Field::Control,0,true)),(0,edit(3,Field::Control,0,false))];
  for (src,p) in commands {assert_eq!(Packet::from_word(p.word()),Some(p));let old=a.paused;assert_eq!(a.apply(src,p),Applied::Pause{old,new:p.on});b.apply(src,p);assert_eq!(a.apply(src,p),Applied::Duplicate);assert_eq!(a.paused,p.on);assert_eq!(a.signature(),b.signature());}
  assert!(!a.paused);
 }
 #[test]fn exit_is_terminal_idempotent_and_accepts_both_sources(){
  let mut s=ready();assert!(matches!(s.apply(0,edit(1,Field::Control,0,true)),Applied::Pause{new:true,..}));
  let exit=edit(2,Field::Control,1,true);assert_eq!(Packet::from_word(exit.word()),Some(exit));assert_eq!(s.apply(0,exit),Applied::Exit{first:true});let sig=s.signature();
  assert!(s.exiting&&!s.paused);assert_eq!(s.apply(0,exit),Applied::Duplicate);assert_eq!(s.signature(),sig);
  assert_eq!(s.apply(0,edit(3,Field::Control,0,true)),Applied::Rejected);assert_eq!(s.apply(1,edit(1,Field::Action,3,true)),Applied::Rejected);
  assert_eq!(s.apply(1,edit(1,Field::Control,1,true)),Applied::Exit{first:false});assert!(!Session::new().exiting);
 }
 #[test]fn reset_batch_is_consumed_once_and_never_replayed(){
  use core::sync::atomic::AtomicU64;
  let cell=AtomicU64::new((994u64<<32)|3);
  assert_eq!(take_reset(&cell,986),0);assert_eq!(take_reset(&cell,994),3);
  assert_eq!(take_reset(&cell,994),0);
  for sim in 0..1100{assert_eq!(take_reset(&cell,sim),0);}
 }
 #[test]fn consumed_queue_does_not_replay_after_counter_rewind(){
  use core::sync::atomic::AtomicU64;
  let p=edit(1,Field::Action,3,true);let cell=AtomicU64::new((286u64<<32)|p.word() as u64);
  assert_eq!(take_due(&cell,278),None);assert_eq!(take_due(&cell,286),Some(p));assert_eq!(take_due(&cell,286),None);
  for frame in 0..300{assert_eq!(take_due(&cell,frame),None);}
 }
 #[test]fn catalogue_roundtrip_and_all_single_bit_corruptions(){
  for seq in 0..16 {for cpu in 0..2 {for field in [Field::Trigger,Field::Action,Field::Shield] {for index in 0..if field==Field::Shield{1}else{17} {for on in [false,true] {
   let index=if field==Field::Shield{22}else{index};
   if field==Field::Action&&!on {continue;}let p=Packet{cpu,field,index,on,seq};assert_eq!(Packet::from_word(p.word()),Some(p));
   let mut d=Decoder::new();let mut received=Vec::new();for t in 0..FRAME_TICKS{if let Some(v)=d.push(symbol(p.word(),t),t){received.push(v);}}
   assert_eq!(received,vec![p]);for bit in 0..32{assert_eq!(Packet::from_word(p.word()^(1<<bit)),None);}
  }}}}}
 }
 #[test]fn version_schema_ranges_and_truncated_frames_are_rejected(){
  for p in [0u32,1<<22,2<<22,(VERSION<<22)|17,(VERSION<<22)|(1<<15)|63|(1<<14),(VERSION<<22)|(3<<15)|1,(VERSION<<22)|(2<<15)|(1<<14)|1] {assert_eq!(Packet::from_word(p|(crc(p)<<24)),None);}
  let p=edit(1,Field::Action,6,true);let mut d=Decoder::new();
  assert_eq!(d.push(symbol(p.word(),1),1),None);
  assert_eq!(d.push(symbol(p.word(),0),2),None);assert_eq!(d.push(symbol(p.word(),1),3),Some(p));
  assert_eq!(d.push(symbol(p.word(),1),4),None);

 }
 #[test]fn handshake_order_duplicates_and_wrap(){
  let mut s=Session::new();let p=edit(1,Field::Action,6,true);assert_eq!(s.apply(0,p),Applied::Rejected);s.apply(0,Packet::hello());assert_eq!(s.apply(0,p),Applied::Rejected);s.apply(1,Packet::hello());
  for n in 1..65 {let p=edit((n%16) as u8,Field::Action,(n%17) as u16,true);assert!(matches!(s.apply(0,p),Applied::Edit{..}));let sig=s.signature();assert_eq!(s.apply(0,p),Applied::Duplicate);assert_eq!(s.signature(),sig);assert_eq!(s.apply(0,edit(((n+2)%16) as u8,Field::Action,1,true)),Applied::Rejected);}
  assert_eq!(s.apply(0,Packet::hello()),Applied::Rejected);
 }
 #[test]fn stable_source_order_resolves_opposing_same_frame_edits(){
  let mut a=ready();let mut b=ready();let commands=[edit(1,Field::Trigger,16,true),edit(1,Field::Trigger,16,false)];
  for src in 0..2 {a.apply(src,commands[src]);b.apply(src,commands[src]);}
  assert_eq!(a.profiles[0].triggers,0);assert_eq!(a.signature(),b.signature());
 }
 #[test]fn dropped_command_retries_once_and_ack_clears_pending(){
  let mut tx=Sender::new();tx.acknowledge(Packet::hello());assert!(tx.submit(1,Field::Action,13,true));let wanted=tx.pending.unwrap();let mut decoder=Decoder::new();let mut s=ready();let mut edits=0;
  for frame in 0..600 {let sym=tx.advance();let sym=if frame<100{0}else{sym};if let Some(p)=decoder.push(sym,frame){if matches!(s.apply(0,p),Applied::Edit{..}){edits+=1;}tx.acknowledge(p);}}
  assert_eq!(edits,1);assert_eq!(tx.attempts,2);assert_eq!(s.profiles[1].action,13);assert_eq!(tx.pending,None);assert_eq!(wanted.seq,1);
 }
 #[test]fn lost_echo_retries_automatically_beyond_three_attempts(){
  let mut tx=Sender::new();let wanted=tx.pending;let mut d=Decoder::new();let mut session=Session::new();let mut applied=0;
  for frame in 0..1600 {
   let echo=if frame<1000{0}else{tx.output()};
   tx.observe(echo);
   if let Some(p)=d.push(echo,frame){if session.apply(0,p)==Applied::Hello{applied+=1;}tx.acknowledge(p);}
  }
  assert!(tx.attempts>3);assert_eq!(applied,1);assert!(tx.pending.is_none());assert!(!tx.failed);assert_eq!(wanted,Some(Packet::hello()));
 }
 #[test]fn arbitrary_mapping_polls_and_delayed_echo_preserve_packet(){
  use std::collections::VecDeque;
  for delay in [1,3,8,17] {
   let mut tx=Sender::new();let mut rx=[Decoder::new();2];let mut sessions=[Session::new();2];let mut q=VecDeque::from(vec![0;delay]);let mut seen=[0;2];
   for frame in 0..2000 {
    let before=tx.tick;
    for _ in 0..(frame%7){assert_eq!(tx.output(),tx.output());}
    assert_eq!(tx.tick,before);
    q.push_back(tx.output());let echo=q.pop_front().unwrap();tx.observe(echo);
    for i in 0..2 {if let Some(p)=rx[i].push(echo,frame){if sessions[i].apply(0,p)==Applied::Hello{seen[i]+=1;}if i==0{tx.acknowledge(p);}}}
   }
   assert_eq!(seen,[1,1]);assert!(tx.pending.is_none());assert_eq!(tx.attempts,1);assert_eq!(sessions[0].signature(),sessions[1].signature());
  }
 }
 #[test]fn busy_commands_and_view_coalescing_are_delivered_in_order(){
  let mut tx=Sender::new();let mut q=Outbox::default();let mut rx=Decoder::new();let mut session=ready();tx.acknowledge(Packet::hello());
  q.push(&tx,0,Field::Control,0,true);q.dispatch(&mut tx);
  q.push(&tx,0,Field::View,256,true);q.push(&tx,0,Field::View,272,true);
  q.push(&tx,0,Field::Trigger,16,true);assert_eq!(q.desired(&tx,0,Field::Trigger,16),Some((16,true)));
  q.push(&tx,0,Field::Trigger,16,false);q.push(&tx,0,Field::Control,0,false);
  let mut seen=Vec::new();for t in 0..500{q.dispatch(&mut tx);if let Some(p)=rx.push(tx.advance(),t){assert_ne!(session.apply(0,p),Applied::Rejected);seen.push((p.field,p.index,p.on));tx.acknowledge(p);}}
  assert_eq!(seen,vec![(Field::Control,0,true),(Field::View,272,true),(Field::Trigger,16,true),(Field::Trigger,16,false),(Field::Control,0,false)]);
  assert_eq!(session.view,272);assert!(!session.paused);assert_eq!(session.profiles[0].triggers,0);assert!(tx.pending.is_none());
 }

 #[test]fn carrier_preserves_every_byte_and_neutralizes_only_reserved_frames(){
  for phase in [1,2] {for data in 0..=65535u32 {let token=(phase<<16)|data;let raw=carrier(token);assert_eq!(frame_payload(raw),token);assert_eq!(gameplay_input(raw),0);assert_eq!(raw>>48,0);}}
  for raw in [0,1,0x1234567800000001,0x7400,0x8000800000007400] {assert_eq!(frame_payload(raw),0);assert_eq!(gameplay_input(raw),raw);}
 }

 #[test]fn lost_application_ack_recovers_from_held_frame_without_manual_retry(){
  let mut tx=Sender::new();let mut rx=Decoder::new();let mut s=Session::new();let mut count=0;
  for frame in 0..500 {let word=tx.output();tx.observe(word);if let Some(p)=rx.push(word,frame){let applied=s.apply(0,p);if applied==Applied::Hello{count+=1;}if frame>=180{assert_eq!(applied,Applied::Duplicate);tx.acknowledge(p);}}}
  assert_eq!(count,1);assert_eq!(tx.attempts,2);assert!(tx.pending.is_none());
 }

}
