//! Matched-peer profile protocol. Feed Session only from synchronized input.
//! Schema agreement covers this catalogue/defaults, not all game/mod files.
pub const VERSION:u32=3;
pub const SCHEMA:u16=11;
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
/// Build 5's TUI rows that change Arena gameplay (TAIGA-1-US-174): CPU-profile rows whose code runs in Arena practice.
/// (id, toggle count, highest toggle value, single choice). A Row command sets one toggle of one row for CPU 1 or 2.
/// The order is the wire's row number: change it only with SCHEMA.
pub const ROWS:[(&str,u8,u8,bool);23]=[
 ("mash_state",30,5,false),("follow_up",30,5,false),("mash_triggers",17,1,false),("falling_aerials",2,5,false),
 ("aerial_delay",31,5,false),("oos_offset",31,5,false),("reaction_time",31,5,false),
 ("ledge_neutral_override",30,5,false),("ledge_roll_override",30,5,false),("ledge_jump_override",30,5,false),
 ("ledge_attack_override",30,5,false),("tech_action_override",30,5,false),("clatter_override",30,5,false),
 ("tumble_override",30,5,false),("hitstun_override",30,5,false),("parry_override",30,5,false),
 ("shieldstun_override",30,5,false),("footstool_override",30,5,false),("landing_override",30,5,false),
 ("trump_override",30,5,false),("ledge_state",10,5,false),("ledge_delay",31,5,false),("shield_state",4,1,true),
];
pub const ROW_COUNT:usize=ROWS.len();
pub fn row_of(id:&str)->Option<usize>{ROWS.iter().position(|r|r.0==id)}
/// A Row command's fields: index = row | toggle<<5, cpu = value | target<<3 (target 0 = CPU 1, 1 = CPU 2).
pub fn row_valid(index:u16,cpu:u8)->bool{
 let (row,toggle,value,target)=((index&31) as usize,index>>5,cpu&7,cpu>>3);
 row<ROW_COUNT&&toggle<ROWS[row].1 as u16&&value<=ROWS[row].2&&target<2
}
pub fn row_packet(target:u8,row:usize,toggle:usize,value:u8)->Packet{
 Packet{cpu:value|(target<<3),field:Field::Row,index:row as u16|((toggle as u16)<<5),on:true,seq:0}
}
/// (target, row, toggle, value) of a Row command.
pub fn row_parts(p:&Packet)->(usize,usize,usize,u8){((p.cpu>>3) as usize,(p.index&31) as usize,(p.index>>5) as usize,p.cpu&7)}
// View: 256 = this source's player has the TUI open, 0 = closed; below 64, the native Training menu's focus.
pub fn view_valid(v:u16)->bool {let row=v&31;let page=(v>>5)&3;v==256||v<64&&((page==0&&(row<=6||row==13))||(page==1&&((7..=13).contains(&row))))}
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
pub enum Field {Row=0,Hello=2,Control=3,Native=4,View=5,ItemView=6,ItemSpawn=7}
impl Field {fn wire_id(self)->u32{self as u32}}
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
   0 if on&&row_valid(index,cpu)=>Field::Row,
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
/// One row's toggle values (Build 5's TUI saves a row as its toggles' values).
pub type RowValues=[u8;32];
#[derive(Clone,Copy,Debug,PartialEq,Eq)]
pub enum Applied {Hello,ItemView,ItemSpawn,View{value:u16},Row{target:usize,row:usize,toggle:usize,old:u8,new:u8},Native{old:u16,new:u16},Pause{old:bool,new:bool},Exit{first:bool},Duplicate,Rejected}
#[derive(Clone,Copy)]
pub struct Session {pub item:[u16;2],pub item_serial:u32,pub view:u16,pub native:[u16;4],pub exiting:bool,pub paused:bool,pub rows:[[RowValues;ROW_COUNT];2],pub hello:[bool;2],pub next:[u8;2],last:[Option<Packet>;2]}
impl Session {
 /// Every row empty: the caller sets Build 5's defaults (`rows`) before the handshake, the same on both consoles.
 pub const fn new()->Self {Self{item:[0,0],item_serial:0,view:0,native:[0,0,1,0],exiting:false,paused:false,rows:[[[0;32];ROW_COUNT];2],hello:[false;2],next:[0;2],last:[None;2]}}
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
  self.next[src]=(p.seq+1)&15;self.last[src]=Some(p);
  match p.field {
   Field::ItemView=>{self.item=[p.cpu as u16,p.index];self.view=64;Applied::ItemView},
   Field::ItemSpawn=>{self.item_serial=self.item_serial.wrapping_add(1);Applied::ItemSpawn},
   Field::Control=>{let old=self.paused;self.paused=p.on;Applied::Pause{old,new:p.on}},
   Field::View=>{self.view=p.index;Applied::View{value:p.index}},
   Field::Native=>{let slot=native_slot(p.cpu).unwrap();let old=self.native[slot];self.native[slot]=p.index;Applied::Native{old,new:p.index}},
   Field::Row=>{
    let (target,row,toggle,value)=row_parts(&p);let values=&mut self.rows[target][row];let old=values[toggle];
    // A single-choice row holds one toggle: setting one clears the rest, as Build 5's TUI does.
    if ROWS[row].3 {*values=[0;32];}
    values[toggle]=value;Applied::Row{target,row,toggle,old,new:value}
   },
   Field::Hello=>unreachable!(),
  }
 }
 /// Canonical settings/protocol checksum, not a gameplay or RNG checksum.
 pub fn signature(&self)->u32 {
  let mut h=2166136261u32;let mut mix=|v:u32|{h=(h^v).wrapping_mul(16777619);};
  for target in &self.rows {for row in target {for &v in row.iter(){mix(v as u32);}}}
  for i in 0..2 {mix(self.next[i] as u32);mix(self.hello[i] as u32);}
  mix(self.view as u32);
  for v in [self.item[0] as u32,self.item[1] as u32,self.item_serial]{mix(v);}
  for v in self.native {for b in v.to_le_bytes(){mix(b as u32);}}
  mix(self.paused as u32);mix(self.exiting as u32);h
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
 // Commands that set the same thing: a Row's toggle of one CPU, otherwise the field (and its cpu byte).
 fn same(a:(u8,Field,u16),b:(u8,Field,u16))->bool{
  a.1==b.1&&if a.1==Field::Row{a.0>>3==b.0>>3&&a.2==b.2}else{a.0==b.0}
 }
 /// The newest queued or in-flight command that sets what (cpu, field, index) sets: (cpu, index, on).
 pub fn desired(&self,tx:&Sender,cpu:u8,field:Field,index:u16)->Option<(u8,u16,bool)>{
  let key=(cpu,field,index);
  self.items.iter().rev().find(|&&(c,f,i,_)|Self::same((c,f,i),key)).map(|&(c,_,i,on)|(c,i,on))
   .or_else(||tx.pending.filter(|p|Self::same((p.cpu,p.field,p.index),key)).map(|p|(p.cpu,p.index,p.on)))
 }
 pub fn push(&mut self,tx:&Sender,cpu:u8,field:Field,index:u16,on:bool)->bool{
  let p=Packet{cpu,field,index,on,seq:0};if field==Field::Hello||Packet::from_word(p.word()).is_none(){return false;}
  if field!=Field::ItemSpawn&&self.desired(tx,cpu,field,index)==Some((cpu,index,on)){return true;}
  // Focus changes coalesce while settings/actions retain their order.
  if field==Field::View{self.items.retain(|v|v.1!=Field::View);}
  self.items.push_back((cpu,field,index,on));true
 }
 pub fn dispatch(&mut self,tx:&mut Sender){if tx.pending.is_none(){if let Some(&(c,f,i,on))=self.items.front(){if tx.submit(c,f,i,on){self.items.pop_front();}}}}
 pub fn busy(&self,tx:&Sender)->bool{!self.items.is_empty()||tx.pending.is_some()}
}
#[cfg(test)]mod tests {
 use super::*;
 fn ready()->Session{let mut s=Session::new();assert_eq!(s.apply(0,Packet::hello()),Applied::Hello);assert_eq!(s.apply(1,Packet::hello()),Applied::Hello);s}
 fn edit(seq:u8,field:Field,index:u16,on:bool)->Packet{Packet{cpu:0,field,index,on,seq}}
 fn row(seq:u8,target:u8,r:usize,t:usize,v:u8)->Packet{Packet{seq,..row_packet(target,r,t,v)}}
 #[test]fn every_row_command_roundtrips_and_out_of_range_is_rejected(){
  let mut n=0;
  for target in 0..2u8 {for r in 0..32usize {for t in 0..32usize {for v in 0..8u8 {
   let p=Packet{cpu:v|(target<<3),field:Field::Row,index:(r as u16)|((t as u16)<<5),on:true,seq:3};
   let ok=r<ROW_COUNT&&t<ROWS[r.min(ROW_COUNT-1)].1 as usize&&v<=ROWS[r.min(ROW_COUNT-1)].2;
   assert_eq!(Packet::from_word(p.word()).is_some(),ok,"{target} {r} {t} {v}");
   if ok {n+=1;assert_eq!(row_parts(&Packet::from_word(p.word()).unwrap()),(target as usize,r,t,v));
    for bit in 0..32{assert_eq!(Packet::from_word(p.word()^(1<<bit)),None);}}
  }}}}
  assert!(n>1000);
  // A third target does not fit the 4-bit cpu field: such a command never survives its own encoding, so Sender refuses it.
  let far=Packet{cpu:1|(2<<3),..row_packet(0,0,0,1)};assert_ne!(Packet::from_word(far.word()),Some(far));
  let mut tx=Sender::new();tx.acknowledge(Packet::hello());assert!(!tx.submit(far.cpu,far.field,far.index,far.on));
  assert_eq!(Packet::from_word(Packet{on:false,..row_packet(0,0,0,1)}.word()),None);
  for (id,count,max,_) in ROWS {assert!(count<=32&&max<=7&&row_of(id).is_some());}
 }
 #[test]fn rows_sync_per_cpu_and_single_choice_clears_the_rest(){
  let mut a=ready();let mut b=ready();let shield=row_of("shield_state").unwrap();let mash=row_of("mash_state").unwrap();
  let cmds=[(0,row(1,1,shield,1,1)),(1,row(1,1,shield,2,1)),(0,row(2,0,mash,3,5)),(1,row(2,0,mash,4,2)),(0,row(3,0,mash,3,0))];
  for (src,p) in cmds {assert!(matches!(a.apply(src,p),Applied::Row{..}));b.apply(src,p);assert_eq!(a.apply(src,p),Applied::Duplicate);assert_eq!(a.signature(),b.signature());}
  assert_eq!(&a.rows[1][shield][..4],&[0,0,1,0]);assert_eq!(a.rows[0][shield],[0;32]);
  assert_eq!(&a.rows[0][mash][..5],&[0,0,0,0,2]);
 }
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
 #[test]fn native_catalogue_sync_and_boundaries(){
  let mut a=ready();let mut b=ready();let mut seq=[1,1];
  for r in [1,2,4,12] {for value in 0..=1023 {let p=Packet{cpu:r,field:Field::Native,index:value,on:true,seq:seq[r as usize%2]};
   if !native_valid(r,value){assert_eq!(Packet::from_word(p.word()),None);continue;}
   assert_eq!(Packet::from_word(p.word()),Some(p));for bit in 0..32{assert_eq!(Packet::from_word(p.word()^(1<<bit)),None);}
   let src=r as usize%2;assert!(matches!(a.apply(src,p),Applied::Native{..}));b.apply(src,p);assert_eq!(a.signature(),b.signature());assert_eq!(a.apply(src,p),Applied::Duplicate);seq[src]=(seq[src]+1)&15;
  }}
  for r in [0,3,5,6,7,8,9,10,11,13,14,15]{assert!(!native_valid(r,0));}
 }
 #[test]fn coalesced_revert_and_opposing_echo_do_not_drop_or_repeat_intent(){
  use core::sync::atomic::{AtomicU32,Ordering::Relaxed};
  let mut s=ready();let draft=AtomicU32::new(1);
  let p=Packet{cpu:1,field:Field::Native,index:1,on:true,seq:1};
  draft.store(0,Relaxed);s.apply(0,p);ack_native_draft(&draft,p.index);assert_eq!(draft.load(Relaxed),0);
  let revert=Packet{index:0,seq:2,..p};s.apply(0,revert);ack_native_draft(&draft,0);assert_eq!(draft.load(Relaxed),u32::MAX);assert_eq!(s.native[0],0);
 }
 #[test]fn pause_is_idempotent_ordered_and_resumes_from_either_source(){
  let mut a=ready();let mut b=ready();
  let commands=[(0,edit(1,Field::Control,0,true)),(1,edit(1,Field::Control,0,true)),(1,edit(2,Field::Control,0,false)),(0,edit(2,Field::Control,0,true)),(0,edit(3,Field::Control,0,false))];
  for (src,p) in commands {assert_eq!(Packet::from_word(p.word()),Some(p));let old=a.paused;assert_eq!(a.apply(src,p),Applied::Pause{old,new:p.on});b.apply(src,p);assert_eq!(a.apply(src,p),Applied::Duplicate);assert_eq!(a.paused,p.on);assert_eq!(a.signature(),b.signature());}
  assert!(!a.paused);
 }
 #[test]fn exit_is_terminal_idempotent_and_accepts_both_sources(){
  let mut s=ready();assert!(matches!(s.apply(0,edit(1,Field::Control,0,true)),Applied::Pause{new:true,..}));
  let exit=edit(2,Field::Control,1,true);assert_eq!(s.apply(0,exit),Applied::Exit{first:true});let sig=s.signature();
  assert!(s.exiting&&!s.paused);assert_eq!(s.apply(0,exit),Applied::Duplicate);assert_eq!(s.signature(),sig);
  assert_eq!(s.apply(0,edit(3,Field::Control,0,true)),Applied::Rejected);assert_eq!(s.apply(1,row(1,0,0,3,1)),Applied::Rejected);
  assert_eq!(s.apply(1,edit(1,Field::Control,1,true)),Applied::Exit{first:false});assert!(!Session::new().exiting);
 }
 #[test]fn reset_batch_is_consumed_once_and_never_replayed(){
  use core::sync::atomic::AtomicU64;
  let cell=AtomicU64::new((994u64<<32)|3);
  assert_eq!(take_reset(&cell,986),0);assert_eq!(take_reset(&cell,994),3);assert_eq!(take_reset(&cell,994),0);
  for sim in 0..1100{assert_eq!(take_reset(&cell,sim),0);}
 }
 #[test]fn consumed_queue_does_not_replay_after_counter_rewind(){
  use core::sync::atomic::AtomicU64;
  let p=row(1,0,0,3,1);let cell=AtomicU64::new((286u64<<32)|p.word() as u64);
  assert_eq!(take_due(&cell,278),None);assert_eq!(take_due(&cell,286),Some(p));assert_eq!(take_due(&cell,286),None);
  for frame in 0..300{assert_eq!(take_due(&cell,frame),None);}
 }
 #[test]fn version_schema_ranges_and_truncated_frames_are_rejected(){
  for p in [0u32,1<<22,2<<22,(VERSION<<22)|(1<<15)|(1<<14),(VERSION<<22)|(3<<15)|1,(VERSION<<22)|(2<<15)|(1<<14)|1] {assert_eq!(Packet::from_word(p|(crc(p)<<24)),None);}
  let p=row(1,0,2,6,1);let mut d=Decoder::new();
  assert_eq!(d.push(symbol(p.word(),1),1),None);
  assert_eq!(d.push(symbol(p.word(),0),2),None);assert_eq!(d.push(symbol(p.word(),1),3),Some(p));
  assert_eq!(d.push(symbol(p.word(),1),4),None);
 }
 #[test]fn handshake_order_duplicates_and_wrap(){
  let mut s=Session::new();let p=row(1,0,0,6,1);assert_eq!(s.apply(0,p),Applied::Rejected);s.apply(0,Packet::hello());assert_eq!(s.apply(0,p),Applied::Rejected);s.apply(1,Packet::hello());
  for n in 1..65 {let p=row((n%16) as u8,0,0,(n%30) as usize,1);assert!(matches!(s.apply(0,p),Applied::Row{..}));let sig=s.signature();assert_eq!(s.apply(0,p),Applied::Duplicate);assert_eq!(s.signature(),sig);assert_eq!(s.apply(0,row(((n+2)%16) as u8,0,0,1,1)),Applied::Rejected);}
  assert_eq!(s.apply(0,Packet::hello()),Applied::Rejected);
 }
 #[test]fn stable_source_order_resolves_opposing_same_frame_edits(){
  let mut a=ready();let mut b=ready();let commands=[row(1,0,2,16,1),row(1,0,2,16,0)];
  for src in 0..2 {a.apply(src,commands[src]);b.apply(src,commands[src]);}
  assert_eq!(a.rows[0][2][16],0);assert_eq!(a.signature(),b.signature());
 }
 #[test]fn dropped_command_retries_once_and_ack_clears_pending(){
  let mut tx=Sender::new();tx.acknowledge(Packet::hello());let w=row_packet(1,0,13,1);assert!(tx.submit(w.cpu,w.field,w.index,w.on));let wanted=tx.pending.unwrap();let mut decoder=Decoder::new();let mut s=ready();let mut edits=0;
  for frame in 0..600 {let sym=tx.advance();let sym=if frame<100{0}else{sym};if let Some(p)=decoder.push(sym,frame){if matches!(s.apply(0,p),Applied::Row{..}){edits+=1;}tx.acknowledge(p);}}
  assert_eq!(edits,1);assert_eq!(tx.attempts,2);assert_eq!(s.rows[1][0][13],1);assert_eq!(tx.pending,None);assert_eq!(wanted.seq,1);
 }
 #[test]fn lost_echo_retries_automatically_beyond_three_attempts(){
  let mut tx=Sender::new();let wanted=tx.pending;let mut d=Decoder::new();let mut session=Session::new();let mut applied=0;
  for frame in 0..1600 {
   let echo=if frame<1000{0}else{tx.output()};tx.observe(echo);
   if let Some(p)=d.push(echo,frame){if session.apply(0,p)==Applied::Hello{applied+=1;}tx.acknowledge(p);}
  }
  assert!(tx.attempts>3);assert_eq!(applied,1);assert!(tx.pending.is_none());assert!(!tx.failed);assert_eq!(wanted,Some(Packet::hello()));
 }
 #[test]fn arbitrary_mapping_polls_and_delayed_echo_preserve_packet(){
  use std::collections::VecDeque;
  for delay in [1,3,8,17] {
   let mut tx=Sender::new();let mut rx=[Decoder::new();2];let mut sessions=[Session::new();2];let mut q=VecDeque::from(vec![0;delay]);let mut seen=[0;2];
   for frame in 0..2000 {
    let before=tx.tick;for _ in 0..(frame%7){assert_eq!(tx.output(),tx.output());}assert_eq!(tx.tick,before);
    q.push_back(tx.output());let echo=q.pop_front().unwrap();tx.observe(echo);
    for i in 0..2 {if let Some(p)=rx[i].push(echo,frame){if sessions[i].apply(0,p)==Applied::Hello{seen[i]+=1;}if i==0{tx.acknowledge(p);}}}
   }
   assert_eq!(seen,[1,1]);assert!(tx.pending.is_none());assert_eq!(tx.attempts,1);assert_eq!(sessions[0].signature(),sessions[1].signature());
  }
 }
 #[test]fn busy_commands_row_coalescing_and_view_are_delivered_in_order(){
  let mut tx=Sender::new();let mut q=Outbox::default();let mut rx=Decoder::new();let mut session=ready();tx.acknowledge(Packet::hello());
  q.push(&tx,0,Field::Control,0,true);q.dispatch(&mut tx);
  q.push(&tx,0,Field::View,256,true);q.push(&tx,0,Field::View,0,true);
  let a=row_packet(0,2,16,1);let b=row_packet(0,2,16,0);let other=row_packet(1,2,16,1);
  q.push(&tx,a.cpu,a.field,a.index,a.on);assert_eq!(q.desired(&tx,a.cpu,a.field,a.index),Some((a.cpu,a.index,true)));
  assert_eq!(q.desired(&tx,other.cpu,other.field,other.index),None);
  q.push(&tx,b.cpu,b.field,b.index,b.on);assert_eq!(q.desired(&tx,a.cpu,a.field,a.index),Some((b.cpu,b.index,true)));
  assert!(q.push(&tx,b.cpu,b.field,b.index,b.on));q.push(&tx,0,Field::Control,0,false);assert!(q.busy(&tx));
  let mut seen=Vec::new();for t in 0..600{q.dispatch(&mut tx);if let Some(p)=rx.push(tx.advance(),t){assert_ne!(session.apply(0,p),Applied::Rejected);seen.push((p.field,p.cpu,p.index));tx.acknowledge(p);}}
  assert_eq!(seen,vec![(Field::Control,0,0),(Field::View,0,0),(Field::Row,a.cpu,a.index),(Field::Row,b.cpu,b.index),(Field::Control,0,0)]);
  assert_eq!(session.view,0);assert!(!session.paused);assert_eq!(session.rows[0][2][16],0);assert!(!q.busy(&tx));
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
 #[test]fn view_values(){
  assert!(view_valid(256)&&view_valid(0)&&view_valid(13)&&view_valid(32|7));assert!(!view_valid(257)&&!view_valid(256|32)&&!view_valid(7));
 }
}
