//! Matched-peer profile protocol. Feed Session only from synchronized input.
//! Schema agreement covers this catalogue/defaults, not all game/mod files.
pub const VERSION:u32=3;
// 13: Playtest Build 6 (TAIGA-1-US-180): #70 quick start + #75 shared TUI + #77 handshake gate, one past every
// branch merged into it (10, 12, 10), so a console on any one of those branches never pairs with this build.
// 14: TAIGA-1-US-182 (#80), the online Vanilla Training Menu rows (NATIVE_DEFAULTS 5 -> 8).
// 15: TAIGA-1-US-181, the in-game frame counter ticks in Arena practice, so the CPUs' delays count down (a build without
// it plays those CPUs differently). 14 is TAIGA-1-US-182 (Agent Charlie); the playtest merge of both keeps 15.
// 16: TAIGA-1-US-181, save states in Arena practice: a Save State command (Field::SaveState) both consoles apply on the
// same frame. A build of 15 would reject it, so the two never pair.
// 17: TAIGA-1-US-183 adds eight Arena CPU fighter rows to the catalogue (row numbers move). #80 took 14, #79 16.
// 18: Playtest Build 7 (TAIGA-1-US-188): #80 (14), #79 (16) and #84 with #81/#82 (17) merged on Build 6, one past every
// merged branch, so a console on any one of them never pairs with this build.
// 19: TAIGA-1-US-189 adds row D (the DLC fighters) to each Arena CPU (row numbers move).
// 20: TAIGA-1-US-195 (#90): Speed (row 7) and Combo (row 8) become shared native rows (NATIVE_DEFAULTS 8 -> 10).
// 21: TAIGA-1-US-197 removes the Arena CPU fighter rows from the catalogue (row numbers move); 20 is TAIGA-1-US-195's.
// 22: TAIGA-1-US-196 lets No. of CPUs (native row 0) carry 3: one CPU, CPU 2 in (CPU 1 parked). A build of 19-21 would
// reject that value. 20 is TAIGA-1-US-195's, 21 TAIGA-1-US-197's.
// 23: TAIGA-1-US-194 (#89) (21 is #92 US-197, 22 #91 US-196): Player Damage % per player: P2 (row 14) and CPU 2 (row 15) join P1 (row 12) and CPU 1
// (row 1) as shared rows (NATIVE_DEFAULTS 10 -> 12).
// 24: Playtest Build 8 (TAIGA-1-US-211): #88 to #94 merged on Build 7, one past every merged branch.
// 25: TAIGA-1-US-185 (#83): DI Direction, SDI Direction and SDI Strength run for the Arena CPUs (rows shown again, row
// numbers unchanged). A build of 24 would leave them off on its console while this one runs them, so the two never pair.
// 32: TAIGA-1-US-215 (#99): Knockback Mode (native row 3, Doubles/Singles) becomes a shared native row (NATIVE_DEFAULTS
// 12 -> 13). On #83's 25; 26-31 are Bravo's and Delta's.
// 33: TAIGA-1-US-223 (#103): the other 17 CPU rows run for the Arena CPUs and are shown (row numbers unchanged), and
// Playback Slot 1-5 are hidden and never sent in the start rows. On #99's 32.
// 30: TAIGA-1-US-217 (#101): with No. of CPUs 1 the shared TUI edits the CPU in play (its tab only), so a build of 24
// would edit the other CPU's profile from the same presses. 25-29 are other stories' (29 TAIGA-1-US-213).
// 31: TAIGA-1-US-216 (#100), on #101's branch: Arena CPUs run the offline ledge logic (Ledge Options, Ledge Delay, the
// ledge overrides) and shield logic (Infinite, Constant, OOS Offset, Reaction Time), drawing on the synchronized RNG, so a
// build of 30 would act differently on the same agreed frames.
// 29: TAIGA-1-US-213 (Agent Delta's block 29-31 for the Build 8 feedback): no in-match Hello. Sessions start greeted
// (`Session::started`, `Sender::started`); the handshake hello carries this SCHEMA instead (protocol 9).
// 27: TAIGA-1-US-214 (#98): CPU Behavior per CPU: CPU 2's (entry 3) is its own shared row, wire row 5 (the greyed Items
// row has no value, so the number was free), CPU 1's stays row 4 (NATIVE_DEFAULTS 12 -> 13). On Build 8's 24; 26 and 28
// are Bravo's too (26 unused).
// 34: Playtest Build 9 (TAIGA-1-US-225): #83/#99/#103, #96, #97, #98, #100/#101 and #102 merged on Build 8, one past every
// merged branch (33). Knockback Mode keeps native slot 12, CPU 2 behavior (wire row 5) is slot 13 (NATIVE_DEFAULTS 14).
pub const SCHEMA:u16=34;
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
/// One menu setting's toggle (TAIGA-1-US-174, shared menu): `row` numbers the session's setting catalogue (every row of
/// Build 5's TUI, built the same on both consoles), `toggle` and `value` set one toggle. A slider end is a row of its own
/// whose toggle and value carry one byte (`row_byte`). 16 payload bits: index = row low 7 | toggle low 3 << 7,
/// cpu = toggle high 2 | value low 2 << 2, on = row bit 7, and the wire id says value bit 2 (Row 0, RowHigh 1).
pub fn row_packet(row:usize,toggle:usize,value:u8)->Packet{
 let (row,toggle,value)=(row&255,toggle&31,value&7);
 Packet{cpu:((toggle>>3) as u8)|((value&3)<<2),field:if value>=4{Field::RowHigh}else{Field::Row},
  index:(row&127) as u16|(((toggle&7) as u16)<<7),on:row>=128,seq:0}
}
/// (row, toggle, value) of a Row command.
pub fn row_parts(p:&Packet)->(usize,usize,u8){
 ((p.index&127) as usize|((p.on as usize)<<7),((p.index>>7)&7) as usize|(((p.cpu&3) as usize)<<3),(p.cpu>>2)|if p.field==Field::RowHigh{4}else{0})
}
/// A byte (a slider end) as a Row command's toggle and value, and back.
pub fn row_byte(b:u8)->(usize,u8){((b>>3) as usize,b&7)}
pub fn byte_of(toggle:usize,value:u8)->u8{((toggle as u8)<<3)|(value&7)}
/// The shared menu's buttons, in the order they are applied (one Menu command carries one UI frame's presses).
pub mod menu {
 pub const A:u16=1;pub const B:u16=2;pub const X:u16=4;pub const TAB_PREV:u16=8;pub const TAB_NEXT:u16=16;
 pub const CPU_PREV:u16=32;pub const CPU_NEXT:u16=64;pub const RESET:u16=128;pub const Y_CLEAR:u16=256;
 pub const LEFT:u16=512;pub const RIGHT:u16=1024;pub const UP:u16=2048;pub const DOWN:u16=4096;
 pub const ALL:u16=8191;
}
/// A Menu command: index = mask low 10, cpu = 8 | mask high 3.
pub fn menu_packet(mask:u16)->Packet{Packet{cpu:8|((mask>>10)&7) as u8,field:Field::Menu,index:mask&1023,on:true,seq:0}}
pub fn menu_mask(p:&Packet)->u16{p.index|(((p.cpu&7) as u16)<<10)}
// View: 256 = open the shared TUI (on both consoles); 0 = closed; below 64, the native Training menu's focus.
pub fn view_valid(v:u16)->bool {let row=v&31;let page=(v>>5)&3;v==256||v<64&&((page==0&&(row<=6||row==13))||(page==1&&((7..=13).contains(&row))))}
/// The Vanilla Training Menu's shared rows: CPU damage, fixed damage, CPU behavior, P1 damage, and (TAIGA-1-US-182) No. of CPUs.
pub fn native_slot(row:u8)->Option<usize>{match row{1=>Some(0),2=>Some(1),4=>Some(2),12=>Some(3),0=>Some(4),9=>Some(5),10=>Some(6),11=>Some(7),7=>Some(8),8=>Some(9),14=>Some(10),15=>Some(11),3=>Some(12),5=>Some(13),_=>None}}
pub fn native_valid(row:u8,value:u16)->bool{match row{1|12|14|15=>value<=999,2|9|11=>value<=1,4|5=>(1..=7).contains(&value),0=>(1..=3).contains(&value),10=>(1..=3).contains(&value),
 // Speed (TAIGA-1-US-195): x1, 2/3, 1/2, 1/4 (the game's 1, 3, 4, 5). 1 Frame (2) stays offline only.
 7=>matches!(value,1|3|4|5),8=>value<=1,
 // Knockback Mode (TAIGA-1-US-215): 1 Doubles, 0 Singles.
 3=>value<=1,_=>false}}
/// Each shared native row's value at practice start, by slot (TAIGA-1-US-182): CPU damage 0, fixed damage Off, CPU
/// behavior Stop, P1 damage 0, No. of CPUs 2, Invincibility display Off, CPU Shuffling None (the game's 1), Stale
/// Moves On (as offline Team Training, which turns it on at session start).
/// Speed x1 and Combo Display (On) at start, as offline (TAIGA-1-US-195).
/// Player Damage % (TAIGA-1-US-194): P2 and CPU 2 start at 0, as P1 and CPU 1 do.
/// Knockback Mode (TAIGA-1-US-215): Doubles at start, as offline.
/// CPU Behavior per CPU (TAIGA-1-US-214): CPU 2 starts at Stop, as CPU 1 does.
pub const NATIVE_DEFAULTS:[u16;14]=[0,0,1,0,2,0,1,1,1,1,0,0,1,1];
pub fn native_intent_changed(row:u8,displayed:u32,value:u16)->bool{native_valid(row,value)&&displayed!=value as u32}
// Clear only the local draft actually acknowledged; a newer/reverted intent
// must survive. Shared state equality cannot acknowledge an in-flight edit.
pub fn ack_native_draft(draft:&core::sync::atomic::AtomicU32,value:u16){
 use core::sync::atomic::Ordering::Relaxed;
 let _=draft.compare_exchange(value as u32,u32::MAX,Relaxed,Relaxed);
}
#[derive(Clone,Copy,Debug,PartialEq,Eq)]
#[repr(u8)]
/// SaveState (TAIGA-1-US-181): save (cpu 1) or load (cpu 2) the save state slot, on both consoles on the same frame.
/// It shares wire id 3 with Control (cpu 0) and Menu (cpu bit 3).
pub enum Field {Row=0,RowHigh=1,Hello=2,Control=3,Native=4,View=5,ItemView=6,ItemSpawn=7,Menu=8,SaveState=9}
impl Field {fn wire_id(self)->u32{if self==Field::Menu||self==Field::SaveState{3}else{self as u32}}}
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
   0=>Field::Row,
   1=>Field::RowHigh,
   3 if cpu==0&&(index==0||index==1&&on)=>Field::Control,
   3 if cpu&8!=0&&on&&(index|(((cpu&7) as u16)<<10))!=0=>Field::Menu,
   3 if (cpu==1||cpu==2)&&on&&index==0=>Field::SaveState,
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
pub enum Applied {Hello,ItemView,ItemSpawn,SaveState{load:bool},View{value:u16},Row{row:usize,toggle:usize,value:u8},Menu{mask:u16},Native{old:u16,new:u16},Pause{old:bool,new:bool},Exit{first:bool},Duplicate,Rejected}
#[derive(Clone,Copy)]
pub struct Session {pub item:[u16;2],pub item_serial:u32,pub states:u32,pub view:u16,pub native:[u16;14],pub exiting:bool,pub paused:bool,pub hello:[bool;2],pub next:[u8;2],last:[Option<Packet>;2]}
impl Session {
 /// The order of commands from both sources; the shared menu and its settings are applied by the caller (arena_menu).
 pub const fn new()->Self {Self{item:[0,0],item_serial:0,states:0,view:0,native:NATIVE_DEFAULTS,exiting:false,paused:false,hello:[false;2],next:[0;2],last:[None;2]}}
 /// A session both consoles start greeted (TAIGA-1-US-213). Before, each console sent a Hello in its fighter input and
 /// nothing shared worked until both had arrived; a console whose player hadn't touched the controller sent nothing,
 /// so neither console's menus opened (the user's Build 8 hand test: about 100 s, until + was pressed on Switch 1).
 /// The handshake before the match already agreed that both run this build (protocol and SCHEMA), and both sessions
 /// start on the same agreed frame, so each source's first command is seq 1.
 pub const fn started()->Self {let mut s=Self::new();s.hello=[true,true];s.next=[1,1];s}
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
   Field::SaveState=>{self.states=self.states.wrapping_add(1);Applied::SaveState{load:p.cpu==2}},
   Field::Control=>{let old=self.paused;self.paused=p.on;Applied::Pause{old,new:p.on}},
   Field::View=>{self.view=p.index;Applied::View{value:p.index}},
   Field::Native=>{let slot=native_slot(p.cpu).unwrap();let old=self.native[slot];self.native[slot]=p.index;Applied::Native{old,new:p.index}},
   Field::Row|Field::RowHigh=>{let (row,toggle,value)=row_parts(&p);Applied::Row{row,toggle,value}},
   Field::Menu=>Applied::Menu{mask:menu_mask(&p)},
   Field::Hello=>unreachable!(),
  }
 }
 /// Canonical settings/protocol checksum, not a gameplay or RNG checksum.
 pub fn signature(&self)->u32 {
  let mut h=2166136261u32;let mut mix=|v:u32|{h=(h^v).wrapping_mul(16777619);};
  for i in 0..2 {mix(self.next[i] as u32);mix(self.hello[i] as u32);}
  mix(self.view as u32);
  for v in [self.item[0] as u32,self.item[1] as u32,self.item_serial,self.states]{mix(v);}
  for v in self.native {for b in v.to_le_bytes(){mix(b as u32);}}
  mix(self.paused as u32);mix(self.exiting as u32);h
 }
}
/// One command in flight. Local echo acknowledges synchronized application,
/// not an independent remote RPC. Timeout preserves the command identity.
pub struct Sender {pub pending:Option<Packet>,pub tick:u32,pub attempts:u32,pub failed:bool,next:u8,waited:u32}
impl Sender {
 pub const fn new()->Self {Self{pending:Some(Packet::hello()),tick:0,attempts:1,failed:false,next:1,waited:0}}
 /// A sender with nothing in flight, whose first command is seq 1 (`Session::started`, TAIGA-1-US-213).
 pub const fn started()->Self {Self{pending:None,tick:0,attempts:0,failed:false,next:1,waited:0}}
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
 // Commands that set the same thing: a Row's toggle of one row, otherwise the field (and its cpu byte).
 fn same(a:(u8,Field,u16,bool),b:(u8,Field,u16,bool))->bool{
  let row=|f:Field|f==Field::Row||f==Field::RowHigh;
  if row(a.1)&&row(b.1){let pa=Packet{cpu:a.0,field:a.1,index:a.2,on:a.3,seq:0};let pb=Packet{cpu:b.0,field:b.1,index:b.2,on:b.3,seq:0};
   let (ra,ta,_)=row_parts(&pa);let (rb,tb,_)=row_parts(&pb);return ra==rb&&ta==tb;}
  a.1==b.1&&a.0==b.0
 }
 /// The newest queued or in-flight command that sets what (cpu, field, index) sets: (cpu, index, on).
 /// The newest queued or in-flight command that sets what (cpu, field, index, on) sets: its (cpu, field, index, on).
 pub fn desired(&self,tx:&Sender,cpu:u8,field:Field,index:u16,on:bool)->Option<(u8,Field,u16,bool)>{
  let key=(cpu,field,index,on);
  self.items.iter().rev().copied().find(|&v|Self::same(v,key))
   .or_else(||tx.pending.map(|p|(p.cpu,p.field,p.index,p.on)).filter(|&v|Self::same(v,key)))
 }
 pub fn push(&mut self,tx:&Sender,cpu:u8,field:Field,index:u16,on:bool)->bool{
  let p=Packet{cpu,field,index,on,seq:0};if field==Field::Hello||Packet::from_word(p.word())!=Some(p){return false;}
  // Every press and spawn counts; a setting or a focus change already wanted is not sent again.
  if field!=Field::ItemSpawn&&field!=Field::Menu&&field!=Field::SaveState&&self.desired(tx,cpu,field,index,on)==Some((cpu,field,index,on)){return true;}
  // Focus changes coalesce while settings/actions retain their order.
  // A queued open of the shared TUI (View 256) stays: dropping it left the opener's request waiting forever, both menus
  // shut for that player (TAIGA-1-US-213).
  if field==Field::View{self.items.retain(|v|v.1!=Field::View||v.2==256);}
  self.items.push_back((cpu,field,index,on));true
 }
 pub fn dispatch(&mut self,tx:&mut Sender){if tx.pending.is_none(){if let Some(&(c,f,i,on))=self.items.front(){if tx.submit(c,f,i,on){self.items.pop_front();}}}}
 pub fn busy(&self,tx:&Sender)->bool{!self.items.is_empty()||tx.pending.is_some()}
}
#[cfg(test)]mod tests {
 use super::*;
 fn ready()->Session{let mut s=Session::new();assert_eq!(s.apply(0,Packet::hello()),Applied::Hello);assert_eq!(s.apply(1,Packet::hello()),Applied::Hello);s}
 fn edit(seq:u8,field:Field,index:u16,on:bool)->Packet{Packet{cpu:0,field,index,on,seq}}
 fn row(seq:u8,r:usize,t:usize,v:u8)->Packet{Packet{seq,..row_packet(r,t,v)}}
 #[test]fn every_row_command_and_slider_byte_roundtrips(){
  for r in 0..256usize {for t in 0..32usize {for v in 0..8u8 {
   let p=row(3,r,t,v);let got=Packet::from_word(p.word());assert_eq!(got,Some(p),"{r} {t} {v}");
   assert_eq!(row_parts(&got.unwrap()),(r,t,v));
   if (r+t) as u8%37==0 {for bit in 0..32{assert_eq!(Packet::from_word(p.word()^(1<<bit)),None);}}
  }}}
  for b in 0..=255u8 {let (t,v)=row_byte(b);assert_eq!(byte_of(t,v),b);}
 }
 #[test]fn menu_commands_roundtrip_in_order_and_never_coalesce(){
  for mask in 1..=menu::ALL {let p=Packet{seq:2,..menu_packet(mask)};let got=Packet::from_word(p.word()).unwrap();assert_eq!(got,p);assert_eq!(menu_mask(&got),mask);}
  assert_eq!(Packet::from_word(menu_packet(0).word()),None);
  // Pause and exit keep their own decoding beside Menu on the same wire id.
  assert_eq!(Packet::from_word(edit(1,Field::Control,1,true).word()).unwrap().field,Field::Control);
  let mut a=ready();let mut b=ready();
  for (src,seq,mask) in [(0,1,menu::DOWN),(1,1,menu::DOWN),(0,2,menu::A),(0,3,menu::A)] {let p=Packet{seq,..menu_packet(mask)};
   assert_eq!(a.apply(src,p),Applied::Menu{mask});assert_eq!(b.apply(src,p),Applied::Menu{mask});assert_eq!(a.apply(src,p),Applied::Duplicate);}
  let tx={let mut t=Sender::new();t.acknowledge(Packet::hello());t};let mut q=Outbox::default();let m=menu_packet(menu::A);
  for _ in 0..3 {assert!(q.push(&tx,m.cpu,m.field,m.index,m.on));}assert_eq!(q.items.len(),3);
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
  for r in [1,2,4,12,0,9,10,11,7,8,14,15,3,5] {for value in 0..=1023 {let p=Packet{cpu:r,field:Field::Native,index:value,on:true,seq:seq[r as usize%2]};
   if !native_valid(r,value){assert_eq!(Packet::from_word(p.word()),None);continue;}
   assert_eq!(Packet::from_word(p.word()),Some(p));for bit in 0..32{assert_eq!(Packet::from_word(p.word()^(1<<bit)),None);}
   let src=r as usize%2;assert!(matches!(a.apply(src,p),Applied::Native{..}));b.apply(src,p);assert_eq!(a.signature(),b.signature());assert_eq!(a.apply(src,p),Applied::Duplicate);seq[src]=(seq[src]+1)&15;
  }}
  for r in [0,6,7,10,13]{assert!(!native_valid(r,0));}
  // Knockback Mode (TAIGA-1-US-215): 0 Singles, 1 Doubles (the default).
  assert!(native_valid(3,0)&&native_valid(3,1)&&!native_valid(3,2));assert_eq!(Session::new().native[12],1);
  assert!(native_valid(5,1)&&native_valid(5,7)&&!native_valid(5,8)&&!native_valid(6,1)&&!native_valid(13,1));
  assert!(native_valid(14,999)&&!native_valid(14,1000)&&native_valid(15,0));
  assert!(native_valid(7,1)&&!native_valid(7,2)&&native_valid(7,3)&&native_valid(7,4)&&native_valid(7,5)&&!native_valid(7,6)&&native_valid(8,0)&&!native_valid(8,2));
  assert!(native_valid(9,1)&&!native_valid(9,2)&&native_valid(11,0)&&!native_valid(11,2)&&native_valid(10,3)&&!native_valid(10,4));
  assert_eq!(Session::new().native,NATIVE_DEFAULTS);
  assert!(native_valid(0,1)&&native_valid(0,2)&&native_valid(0,3)&&!native_valid(0,4));assert_eq!(Session::new().native[4],2);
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
  assert_eq!(s.apply(0,edit(3,Field::Control,0,true)),Applied::Rejected);assert_eq!(s.apply(1,row(1,0,3,1)),Applied::Rejected);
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
  let p=row(1,0,3,1);let cell=AtomicU64::new((286u64<<32)|p.word() as u64);
  assert_eq!(take_due(&cell,278),None);assert_eq!(take_due(&cell,286),Some(p));assert_eq!(take_due(&cell,286),None);
  for frame in 0..300{assert_eq!(take_due(&cell,frame),None);}
 }
 #[test]fn version_schema_ranges_and_truncated_frames_are_rejected(){
  for p in [0u32,1<<22,2<<22,(VERSION<<22)|(3<<15)|(8<<10)|(1<<14),(VERSION<<22)|(3<<15)|1,(VERSION<<22)|(2<<15)|(1<<14)|1] {assert_eq!(Packet::from_word(p|(crc(p)<<24)),None);}
  let p=row(1,2,6,1);let mut d=Decoder::new();
  assert_eq!(d.push(symbol(p.word(),1),1),None);
  assert_eq!(d.push(symbol(p.word(),0),2),None);assert_eq!(d.push(symbol(p.word(),1),3),Some(p));
  assert_eq!(d.push(symbol(p.word(),1),4),None);
 }
 #[test]fn handshake_order_duplicates_and_wrap(){
  let mut s=Session::new();let p=row(1,0,6,1);assert_eq!(s.apply(0,p),Applied::Rejected);s.apply(0,Packet::hello());assert_eq!(s.apply(0,p),Applied::Rejected);s.apply(1,Packet::hello());
  for n in 1..65 {let p=row((n%16) as u8,0,(n%30) as usize,1);assert!(matches!(s.apply(0,p),Applied::Row{..}));let sig=s.signature();assert_eq!(s.apply(0,p),Applied::Duplicate);assert_eq!(s.signature(),sig);assert_eq!(s.apply(0,row(((n+2)%16) as u8,0,1,1)),Applied::Rejected);}
  assert_eq!(s.apply(0,Packet::hello()),Applied::Rejected);
 }
 #[test]fn stable_source_order_resolves_opposing_same_frame_edits(){
  // Both consoles apply source 0 then source 1: the later one (0) is the value on both.
  let mut a=ready();let mut b=ready();let commands=[row(1,2,16,1),row(1,2,16,0)];let mut seen=[Vec::new(),Vec::new()];
  for src in 0..2 {seen[0].push(a.apply(src,commands[src]));seen[1].push(b.apply(src,commands[src]));}
  assert_eq!(seen[0],seen[1]);assert_eq!(seen[0][1],Applied::Row{row:2,toggle:16,value:0});assert_eq!(a.signature(),b.signature());
 }
 #[test]fn dropped_command_retries_once_and_ack_clears_pending(){
  let mut tx=Sender::new();tx.acknowledge(Packet::hello());let w=row_packet(130,13,1);assert!(tx.submit(w.cpu,w.field,w.index,w.on));let wanted=tx.pending.unwrap();let mut decoder=Decoder::new();let mut s=ready();let mut edits=0;
  for frame in 0..600 {let sym=tx.advance();let sym=if frame<100{0}else{sym};if let Some(p)=decoder.push(sym,frame){if matches!(s.apply(0,p),Applied::Row{..}){edits+=1;}tx.acknowledge(p);}}
  assert_eq!(edits,1);assert_eq!(tx.attempts,2);assert_eq!(tx.pending,None);assert_eq!(wanted.seq,1);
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
  let a=row_packet(2,16,1);let b=row_packet(2,16,5);let other=row_packet(130,16,1);let k=|p:Packet|(p.cpu,p.field,p.index,p.on);
  q.push(&tx,a.cpu,a.field,a.index,a.on);assert_eq!(q.desired(&tx,a.cpu,a.field,a.index,a.on),Some(k(a)));
  assert_eq!(q.desired(&tx,other.cpu,other.field,other.index,other.on),None);
  q.push(&tx,b.cpu,b.field,b.index,b.on);assert_eq!(q.desired(&tx,a.cpu,a.field,a.index,a.on),Some(k(b)));
  assert!(q.push(&tx,b.cpu,b.field,b.index,b.on));q.push(&tx,0,Field::Control,0,false);assert!(q.busy(&tx));
  let mut seen=Vec::new();for t in 0..600{q.dispatch(&mut tx);if let Some(p)=rx.push(tx.advance(),t){assert_ne!(session.apply(0,p),Applied::Rejected);seen.push((p.field,p.cpu,p.index));tx.acknowledge(p);}}
  assert_eq!(seen,vec![(Field::Control,0,0),(Field::View,0,256),(Field::View,0,0),(Field::Row,a.cpu,a.index),(Field::RowHigh,b.cpu,b.index),(Field::Control,0,0)]);
  assert_eq!(session.view,0);assert!(!session.paused);assert!(!q.busy(&tx));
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
 #[test]fn started_sessions_apply_the_first_command_without_hellos(){
  // TAIGA-1-US-213: no Hello from either console; source 1 stays silent the whole time.
  let mut tx=Sender::started();let mut q=Outbox::default();let mut rx=Decoder::new();let mut a=Session::started();let mut b=Session::started();
  assert!(a.ready()&&!tx.transmitting());q.push(&tx,0,Field::View,256,true);let mut applied=Vec::new();
  for t in 0..300 {q.dispatch(&mut tx);if let Some(p)=rx.push(tx.advance(),t){let r=a.apply(0,p);assert_eq!(b.apply(0,p),r);applied.push(r);tx.acknowledge(p);}}
  assert_eq!(applied,vec![Applied::View{value:256}]);assert!(!tx.transmitting());assert_eq!(a.signature(),b.signature());
  // A Hello from an older build is never applied as a command.
  assert_eq!(a.apply(1,Packet::hello()),Applied::Rejected);
 }
 #[test]fn view_values(){
  assert!(view_valid(256)&&view_valid(0)&&view_valid(13)&&view_valid(32|7));assert!(!view_valid(257)&&!view_valid(256|32)&&!view_valid(7));
 }
}

#[test]
fn save_state_commands_round_trip_and_count(){
 for (cpu,ok) in [(0u8,false),(1,true),(2,true),(3,false),(8,false)]{
  let p=Packet{cpu,field:Field::SaveState,index:0,on:true,seq:3};
  assert_eq!(Packet::from_word(p.word()).map(|q|q.field==Field::SaveState).unwrap_or(false),ok,"cpu {cpu}");
 }
 assert!(Packet::from_word(Packet{cpu:1,field:Field::SaveState,index:1,on:true,seq:0}.word()).map_or(true,|q|q.field!=Field::SaveState));
 // Control and Menu keep their meaning on wire id 3.
 assert_eq!(Packet::from_word(Packet{cpu:0,field:Field::Control,index:0,on:true,seq:0}.word()).unwrap().field,Field::Control);
 let mut s=Session::new();s.apply(0,Packet::hello());s.apply(1,Packet::hello());
 let before=s.signature();
 assert_eq!(s.apply(0,Packet{cpu:1,field:Field::SaveState,index:0,on:true,seq:1}),Applied::SaveState{load:false});
 assert_eq!(s.apply(1,Packet{cpu:2,field:Field::SaveState,index:0,on:true,seq:1}),Applied::SaveState{load:true});
 assert_eq!(s.states,2);assert_ne!(s.signature(),before);
 // Every press is sent, even the same one twice.
 let tx=Sender::new();let mut q=Outbox::default();
 assert!(q.push(&tx,2,Field::SaveState,0,true));assert!(q.push(&tx,2,Field::SaveState,0,true));assert_eq!(q.items.len(),2);
}
