//! Render shared Arena controls in DTM's native panels, with a text fallback.
//! Retains native animations and all gameplay/controller choices.
use std::convert::TryInto;
use sarc::{SarcFile,SarcEntry};
use std::sync::OnceLock;
use skyline::nn::ui2d::Pane;
use smash::ui2d::SmashPane;
use crate::common::text_box::SmashTextBox;
use core::sync::atomic::{AtomicBool,AtomicU64,Ordering};
static NATIVE:AtomicBool=AtomicBool::new(false);
static LAST_NATIVE:AtomicU64=AtomicU64::new(u64::MAX);
static LAST_PAINT:AtomicU64=AtomicU64::new(u64::MAX);
static NO_PANEL:AtomicBool=AtomicBool::new(false);
pub fn begin(){NATIVE.store(false,Ordering::Relaxed);for h in &HIDDEN{h.store(false,Ordering::Relaxed);}LAST_NATIVE.store(u64::MAX,Ordering::Relaxed);LAST_PAINT.store(u64::MAX,Ordering::Relaxed);NO_PANEL.store(false,Ordering::Relaxed);}

fn u16at(b:&[u8],o:usize)->u16{u16::from_le_bytes(b[o..o+2].try_into().unwrap())}
fn u32at(b:&[u8],o:usize)->u32{u32::from_le_bytes(b[o..o+4].try_into().unwrap())}
fn p16(b:&mut [u8],o:usize,v:u16){b[o..o+2].copy_from_slice(&v.to_le_bytes());}
fn p32(b:&mut [u8],o:usize,v:u32){b[o..o+4].copy_from_slice(&v.to_le_bytes());}
fn pf(b:&mut [u8],o:usize,v:f32){p32(b,o,v.to_bits());}
fn sections(b:&[u8])->Option<Vec<Vec<u8>>>{
 if b.get(..4)?!=b"FLYT" {return None;}let mut out=Vec::new();let mut o=u16at(b,6) as usize;
 for _ in 0..u16at(b,16){if o+8>b.len(){return None;}let n=u32at(b,o+4) as usize;if n<8||o+n>b.len(){return None;}out.push(b[o..o+n].to_vec());o+=n;}Some(out)
}
fn name(b:&mut [u8],s:&str){b[12..36].fill(0);b[12..12+s.len()].copy_from_slice(s.as_bytes());}
fn neutral(b:&mut [u8]){b[8]=1;b[9]=0;b[10]=255;for o in [44,48,52,56,60,64]{pf(b,o,0.0);}pf(b,68,1.0);pf(b,72,1.0);}
fn flyt(header:&[u8],parts:Vec<Vec<u8>>)->Vec<u8>{let mut b=header[..u16at(header,6) as usize].to_vec();p16(&mut b,16,parts.len() as u16);for s in parts{b.extend(s);}let n=b.len();p32(&mut b,12,n as u32);b}
fn graft(data:&[u8])->Option<Vec<u8>> {
 let mut arc=SarcFile::read(data).ok()?;let index=arc.files.iter().position(|f|f.name.as_deref()==Some("blyt/info_melee.bflyt"))?;
 let base=arc.files[index].data.clone();let mut root=sections(&base)?;
 // A native text donor keeps its own material/font tables in a separate part.
 let donor=arc.files.iter().filter(|f|f.name.as_deref().map_or(false,|n|n.ends_with(".bflyt"))).find_map(|f|{
  let s=sections(&f.data)?;
  if s.iter().any(|x|&x[..4]==b"txt1"&&x.len()>=0x88)&&s.iter().any(|x|&x[..4]==b"fnl1"){Some((f.data.clone(),s))}else{None}
 })?;
 let mut text=donor.1.iter().find(|s|&s[..4]==b"txt1"&&s.len()>=0x88)?.clone();
 let mut panel=Vec::new();for s in &donor.1 {if [b"lyt1",b"txl1",b"fnl1",b"mat1"].iter().any(|m|s.starts_with(*m)){panel.push(s.clone());}}
 let mut parent=root.iter().find(|s|&s[..4]==b"pan1")?.clone();name(&mut parent,"ArenaTuiRoot");neutral(&mut parent);panel.push(parent);panel.push(b"pas1\x08\0\0\0".to_vec());
 neutral(&mut text);p16(&mut text,0x54,512);pf(&mut text,0x4c,1150.0);pf(&mut text,0x50,32.0);
 pf(&mut text,0x70,26.0);pf(&mut text,0x74,28.0);
 for i in 0..20 {let mut line=text.clone();name(&mut line,&format!("ArenaTuiLine{:02}",i));pf(&mut line,44,-80.0);pf(&mut line,48,310.0-i as f32*29.0);panel.push(line);}
 panel.push(b"pae1\x08\0\0\0".to_vec());
 arc.files.push(SarcEntry{name:Some("blyt/arena_tui.bflyt".into()),data:flyt(&donor.0,panel)});
 let mut part=vec![0u8;0x54+12];part[..4].copy_from_slice(b"prt1");name(&mut part,"ArenaTui");neutral(&mut part);part[8]=0;
 pf(&mut part,76,1280.0);pf(&mut part,80,720.0);pf(&mut part,88,1.0);pf(&mut part,92,1.0);part.extend(b"arena_tui\0");while part.len()%4!=0{part.push(0);}let n=part.len();p32(&mut part,4,n as u32);
 let mut depth=0;let mut at=None;for (i,s) in root.iter().enumerate(){if &s[..4]==b"pas1"{depth+=1;}if &s[..4]==b"pae1"{depth-=1;if depth==0{at=Some(i);break;}}}
 root.insert(at?,part);arc.files[index].data=flyt(&base,root);let mut bytes=Vec::new();arc.write(&mut bytes).ok()?;Some(bytes)
}
static CACHE:OnceLock<Option<Vec<u8>>>=OnceLock::new();

/// The start layout's panes hidden in Arena practice (TAIGA-1-US-169): the countdown's 3, 2 and 1 (count_03..count_01, three
/// pictures each), the five-second count's 5 to 1 (count_15..count_11), and the "Ready" banner and "GO!" (ready, go). With the
/// entrance state skipped (`arena_probe::training_init`) the match is already live under them: the user asked for no GO.
const COUNTDOWN_PANES: [&str; 10] =
    ["count_03", "count_02", "count_01", "count_15", "count_14", "count_13", "count_12", "count_11", "ready", "go"];

/// Whether a drawn layout is the battle start/end layout with the countdown: `info_center` with its region suffix, as the game
/// names it from its file (`blyt/info_center+us_en.bflyt`). Not `info_center_txt`.
///
/// The pilot's two attempts both looked for `info_center` exactly: the archive patch for `blyt/info_center.bflyt` (never in the
/// archive, so operation 121 never ran) and, by the handoff's account, a draw-time hide of the same name.
/// GO's flash panes in the start layout (`info_center`), siblings of `go` (TAIGA-1-US-198).
const GO_FLASH_PANES: [&str; 3] = ["wind", "eff_lightning_00", "eff_lightning_01"];
/// Anchors of GO's particle effects (white lines shooting out over the stage). The anchors are invisible in the file and their
/// effects play anyway, so they are silenced through alpha, as `ui::damage` does for the death effects' `set_fxui_*` anchors.
const GO_EFFECT_ANCHORS: [&str; 3] = ["set_fxui_go", "set_fxui_go_line_hori", "set_fxui_go_line_cen"];

pub fn is_countdown_layout(name: &str) -> bool {
    name == "info_center" || name.starts_with("info_center+")
}

static COUNTDOWN_SEEN: AtomicBool = AtomicBool::new(false);

/// Arena practice starts with no 3, 2, 1 (TAIGA-1-US-169): the countdown's number panes are hidden as the start layout draws, each
/// frame, after its animation set them. The animation, its timing and Arena's input release are untouched: only what's drawn
/// changes. Operation 122 records the first such draw of a match with the layout's name.
pub unsafe fn hide_countdown(root: &Pane, layout_name: &str) {
    let mut hidden = 0u64;
    for name in COUNTDOWN_PANES {
        if let Some(p) = find(root, name) {
            p.set_visible(false);
            hidden += 1;
        }
    }
    // TAIGA-1-US-198: GO's flash still showed (a diagonal light streak and sparks about 3.5 s in): its `wind` and
    // `eff_lightning_00`/`_01` panes sit beside `go`, not under it. Hidden for the start only (the same window as the
    // stadium screen's), in a quick-start match.
    if crate::arena_probe::quick_start() && crate::arena_probe::sim() < STAGE_SCREEN_QUIET_SIMS {
        for name in GO_FLASH_PANES {
            if let Some(p) = find(root, name) {
                p.set_visible(false);
                hidden += 1;
            }
        }
        for name in GO_EFFECT_ANCHORS {
            if let Some(p) = find(root, name) {
                p.alpha = 0;
                p.global_alpha = 0;
                hidden += 1;
            }
        }
    }
    if !COUNTDOWN_SEEN.swap(true, Ordering::Relaxed) {
        let mut words = [0u64; 8];
        words[0] = hidden;
        for (i, chunk) in layout_name.as_bytes().chunks(8).take(7).enumerate() {
            let mut w = [0u8; 8];
            w[..chunk.len()].copy_from_slice(chunk);
            words[i + 1] = u64::from_le_bytes(w);
        }
        crate::arena_probe::record(122, 0, words);
    }
}

static STAGE_SCREEN_SEEN: AtomicBool = AtomicBool::new(false);
/// The sim frames from the quick start in which Pokémon Stadium's big screen is kept blank: the game still plays its "Ready" and
/// "GO!" there (seen on both consoles with eb05bea, 2026-12-06: Ready from the match's first frame, GO! about 1.3 s in). 300 is
/// five seconds, past both.
const STAGE_SCREEN_QUIET_SIMS: u32 = 300;

/// Pokémon Stadium (1 and 2) draws the start's Ready and GO! on its big screen through `info_aurora_pokesta`, apart from the HUD's
/// `info_center` (TAIGA-1-US-169: the user saw a GO! with the HUD's hidden). Those are the layout's `count_txt` group
/// (`set_txt_count_01..05`, `set_txt_01..08`: the countdown, Ready and GO!), apart from its `info` group (the stage's own lines).
/// In a quick-start match `count_txt` is hidden for the first `STAGE_SCREEN_QUIET_SIMS` frames; the screen's picture, its info
/// and anything it shows later stay. Operation 126 records the first such draw of a match: panes hidden and the sim frame.
pub unsafe fn hide_stage_screen_start(root: &Pane, layout_name: &str) {
    if layout_name != "info_aurora_pokesta" || !crate::arena_probe::quick_start() {
        return;
    }
    let sim = crate::arena_probe::sim();
    if sim >= STAGE_SCREEN_QUIET_SIMS {
        return;
    }
    let mut hidden = 0u64;
    if let Some(p) = find(root, "count_txt") {
        p.set_visible(false);
        hidden = 1;
    }
    if !STAGE_SCREEN_SEEN.swap(true, Ordering::Relaxed) {
        crate::arena_probe::record(126, 0, [hidden, sim as u64, 0, 0, 0, 0, 0, 0]);
    }
}

pub unsafe fn inject(ctx:&mut skyline::hooks::InlineCtx)->bool {
 if !crate::arena_probe::arena_active(){return false;}
 let data=std::slice::from_raw_parts(ctx.registers[21].x() as *const u8,ctx.registers[1].x() as usize);
 let Ok(arc)=SarcFile::read(data) else{return false;};
 // The countdown archive's layout patch (operation 121) is gone (TAIGA-1-US-169): it looked for `blyt/info_center.bflyt`, which
 // the archive names `blyt/info_center+us_en.bflyt`, and a fixed one would copy the 15 MB archive. `hide_countdown` hides the
 // numbers as they draw instead.
 if !arc.files.iter().any(|f|f.name.as_deref()==Some("blyt/info_melee.bflyt")){return false;}
 let replacement=CACHE.get_or_init(||{let out=graft(data);crate::arena_probe::record(65,0,[data.len() as u64,out.as_ref().map_or(0,|b|b.len()) as u64,0,0,0,0,0,0]);out});
 if let Some(b)=replacement {ctx.registers[21].set_x(b.as_ptr() as u64);for i in [1,23,24]{ctx.registers[i].set_x(b.len() as u64);}}
 true
}
/// Named panes the Arena draw code uses, found once per parent pane and checked by name before each use. Searching
/// the layout tree for each of them every frame held Arena practice at 45 fps (TAIGA-1-US-172). Cleared at match start.
static FOUND:std::sync::LazyLock<std::sync::Mutex<std::collections::HashMap<(usize,u64),usize>>>=std::sync::LazyLock::new(Default::default);
pub fn forget_panes(){if let Ok(mut f)=FOUND.lock(){f.clear();}LAST_TUI.store(u64::MAX,Ordering::Relaxed);COUNTDOWN_SEEN.store(false,Ordering::Relaxed);STAGE_SCREEN_SEEN.store(false,Ordering::Relaxed);}
fn name_hash(name:&str)->u64{name.bytes().fold(0xcbf29ce484222325u64,|h,b|(h^b as u64).wrapping_mul(0x100000001b3))}
unsafe fn named(pane:usize,name:&str)->bool{
 let stored=&(*(pane as *const Pane)).name;let bytes=name.as_bytes();
 bytes.len()<stored.len()&&bytes.iter().zip(stored.iter()).all(|(a,b)|*a==*b as u8)&&stored[bytes.len()]==0
}
unsafe fn find(parent:&Pane,name:&str)->Option<&'static mut Pane>{
 let key=(parent as *const Pane as usize,name_hash(name));
 let Ok(mut found)=FOUND.lock() else{return None;};
 if let Some(&pane)=found.get(&key){
  if pane==0{return None;}
  if named(pane,name){return Some(&mut *(pane as *mut Pane));}
 }
 let pane=parent.find_pane_by_name_recursive(name).map_or(0,|p|p as *mut Pane as usize);
 found.insert(key,pane);
 if pane==0{None}else{Some(&mut *(pane as *mut Pane))}
}
static LAST_TUI:AtomicU64=AtomicU64::new(u64::MAX);
/// A parked CPU's HUD panel (p3 for CPU 1, p4 for CPU 2) while No. of CPUs is 1 (TAIGA-1-US-182, -196): hidden, as offline
/// drops a removed CPU's panel. Written only when the parked state changes, so the game's own visibility is otherwise untouched.
static HIDDEN:[core::sync::atomic::AtomicBool;2]=[core::sync::atomic::AtomicBool::new(false),core::sync::atomic::AtomicBool::new(false)];
pub unsafe fn draw(root:&Pane){
 super::arena_native_menu::draw(root);
 for (i,name) in ["p3","p4"].iter().enumerate(){
  let parked=super::arena_native_menu::parked(i+2);
  // Every frame while parked: a reset makes the game show every panel again.
  if parked||HIDDEN[i].load(Ordering::Relaxed)!=parked{if let Some(p)=find(root,name){p.set_visible(!parked);HIDDEN[i].store(parked,Ordering::Relaxed);}}
 }
 if let Some(panel)=find(root,"ArenaTui"){
  // The TUI itself is Build 5's, drawn in Training's layout (draw_native); this panel only says what the other side is doing.
  let visible=!super::arena_menu::exiting()&&!NATIVE.load(Ordering::Relaxed)&&super::arena_menu::paused();
  panel.set_visible(visible);if !visible{return;}
  let lines=super::arena_menu::lines();
  let paint=lines.iter().fold(name_hash(""),|h,l|h.rotate_left(7)^name_hash(l));
  if LAST_TUI.swap(paint,Ordering::Relaxed)==paint{return;}
  for i in 0..20 {if let Some(p)=find(panel,&format!("ArenaTuiLine{:02}",i)){p.as_textbox().set_text_string(lines.get(i).map_or("",|s|s.as_str()));}}
 }
}
// Build 5's TUI (TAIGA-1-US-174) in Training's layout, through its own draw (ui::menu::draw), while this console's player
// has it open and while it fades out after closing. Its buttons are driven in arena_menu::mapping, never by the offline
// input path (which doesn't run in Arena).
pub unsafe fn draw_native(root:&Pane){
 // Player Damage % (TAIGA-1-US-194): the damage row's title says whom it edits, as offline Team Training's.
 if let Some(row)=find(root,"set_main_01"){if let Some(t)=find(row,"set_txt_title"){
  const T:[&str;4]=["Player Damage % (P1)","Player Damage % (P2)","Player Damage % (P3)","Player Damage % (P4)"];
  t.as_textbox().set_text_string(T[super::arena_native_menu::edit_entry() as usize&3]);}}
 // Knockback Mode (TAIGA-1-US-215) in Trajectory Guide's row, as offline Team Training titles it.
 if let Some(row)=find(root,"set_main_03"){if let Some(t)=find(row,"set_txt_title"){t.as_textbox().set_text_string("Knockback Mode");}}
 // CPU Behavior (TAIGA-1-US-214): with both CPUs in play the row edits one at a time and its title says which, as offline.
 if let Some(row)=find(root,"set_main_04"){if let Some(t)=find(row,"set_txt_title"){
  let text=if super::arena_native_menu::both_cpus(){if super::arena_native_menu::behavior_entry()==3{"CPU Behavior (P4)"}else{"CPU Behavior (P3)"}}else{"CPU Behavior"};
  t.as_textbox().set_text_string(text);}}
 // Combo (TAIGA-1-US-195): Do Not Display hides the right-hand numbers, as offline.
 if let Some(p)=find(root,"status_R_numbers"){p.set_visible(super::arena_native_menu::combo_on());}
 // Speed badge (top right), as offline shows it when the speed isn't x1.
 {let s=super::arena_native_menu::speed();let on=s==3||s==4||s==5;
  for name in ["pic_speed","pic_icn_speed","set_txt_speed"]{if let Some(p)=find(root,name){p.alpha=if on{255}else{0};}}
  if on{if let Some(p)=find(root,"set_txt_speed"){p.as_textbox().set_text_string(match s{3=>"2/3",4=>"1/2",_=>"1/4"});}}}
 // Items is greyed online (TAIGA-1-US-193, the user: not working online yet); arena_native_menu ignores A on it.
 if let Some(items)=find(root,"set_main_items"){for name in ["wnd_bg_00","set_txt_title","pic_00"]{if let Some(p)=find(items,name){p.alpha=90;}}}
 let Some(panel)=find(root,"TrModMenu") else{
  // The TUI open with no panel to draw it in would look like a menu that never opened (TAIGA-1-US-213).
  if super::arena_menu::is_open()&&!NO_PANEL.swap(true,Ordering::Relaxed){crate::arena_probe::record(217,0,[0,0,0,0,0,0,0,0]);}
  return;};
 NATIVE.store(true,Ordering::Relaxed);
 for name in ["TrModDisplay","TrModDisp0","TrModInputLog"]{if let Some(p)=find(root,name){p.set_visible(false);}}
 // Notifications (TAIGA-1-US-181): Frame Advantage and save states. Drawn on this console only; the box shows only
 // while there is one (display::draw).
 if let Some(p)=find(root,"TrModDisplay"){p.set_visible(true);}
 super::ui::display::draw(root);
 let open=super::arena_menu::is_open();
 if let Some(p)=find(root,"menu_L"){p.set_visible(!open);}
 let fading=super::frame_counter::get_frame_count(*crate::common::menu::MENU_CLOSE_FRAME_COUNTER)>0;
 if open||fading{super::ui::menu::draw(root);}else{panel.set_visible(false);}
 let key=open as u64|((fading as u64)<<1);
 if LAST_NATIVE.swap(key,Ordering::Relaxed)!=key{crate::arena_probe::record(111,0,[open as u64,fading as u64,0,0,0,0,0,0]);}
}
