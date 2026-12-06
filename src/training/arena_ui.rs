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
pub fn begin(){NATIVE.store(false,Ordering::Relaxed);LAST_NATIVE.store(u64::MAX,Ordering::Relaxed);LAST_PAINT.store(u64::MAX,Ordering::Relaxed);}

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

/// The countdown's number panes in the start layout (TAIGA-1-US-169): 3, 2 and 1 (count_03..count_01, three pictures each) and
/// the five-second count's 5 to 1 (count_15..count_11). GO is another pane (go_*): it stays.
const COUNTDOWN_PANES: [&str; 8] = ["count_03", "count_02", "count_01", "count_15", "count_14", "count_13", "count_12", "count_11"];

/// Whether a drawn layout is the battle start/end layout with the countdown: `info_center` with its region suffix, as the game
/// names it from its file (`blyt/info_center+us_en.bflyt`). Not `info_center_txt`.
///
/// The pilot's two attempts both looked for `info_center` exactly: the archive patch for `blyt/info_center.bflyt` (never in the
/// archive, so operation 121 never ran) and, by the handoff's account, a draw-time hide of the same name.
pub fn is_countdown_layout(name: &str) -> bool {
    name == "info_center" || name.starts_with("info_center+")
}

static COUNTDOWN_SEEN: AtomicBool = AtomicBool::new(false);
static COUNTDOWN_TEXT_SEEN: AtomicU64 = AtomicU64::new(0);

/// Every layout drawn in an Arena match, once each by name (operation 124: up to 56 bytes of the name): which layout draws what
/// on screen (TAIGA-1-US-169's countdown search). Cleared at match start.
static LAYOUTS_SEEN: std::sync::LazyLock<std::sync::Mutex<Vec<u64>>> = std::sync::LazyLock::new(Default::default);
pub fn note_layout(name: &str) {
    let h = name_hash(name);
    let Ok(mut seen) = LAYOUTS_SEEN.lock() else { return };
    if seen.contains(&h) || seen.len() >= 256 {
        return;
    }
    seen.push(h);
    let mut words = [0u64; 8];
    for (i, chunk) in name.as_bytes().chunks(8).take(7).enumerate() {
        let mut w = [0u8; 8];
        w[..chunk.len()].copy_from_slice(chunk);
        words[i + 1] = u64::from_le_bytes(w);
    }
    words[0] = seen.len() as u64;
    crate::arena_probe::record(124, 0, words);
}

/// The start's text countdown (TAIGA-1-US-169): Arena also draws 3, 2, 1 as plain white text in `info_center_txt`'s
/// `set_txt_center` (seen on both consoles with the picture numbers hidden, 2026-12-06). Hidden while that text is a bare
/// number; any other text it shows stays. Operation 123 records each number hidden, once per match.
pub unsafe fn hide_countdown_text(root: &Pane) {
    let Some(p) = find(root, "set_txt_center") else { return };
    let text = p.as_textbox();
    let len = text.text_len as usize;
    if len == 0 || len > 2 || text.text_buf.is_null() {
        return;
    }
    let chars = core::slice::from_raw_parts(text.text_buf as *const u16, len);
    if !chars.iter().all(|&c| (b'0' as u16..=b'9' as u16).contains(&c)) {
        return;
    }
    p.set_visible(false);
    let digit = chars.iter().fold(0u64, |n, &c| n * 10 + (c - b'0' as u16) as u64);
    if digit < 64 && COUNTDOWN_TEXT_SEEN.fetch_or(1 << digit, Ordering::Relaxed) & (1 << digit) == 0 {
        crate::arena_probe::record(123, 0, [digit, len as u64, 0, 0, 0, 0, 0, 0]);
    }
}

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
pub fn forget_panes(){if let Ok(mut f)=FOUND.lock(){f.clear();}LAST_TUI.store(u64::MAX,Ordering::Relaxed);COUNTDOWN_SEEN.store(false,Ordering::Relaxed);COUNTDOWN_TEXT_SEEN.store(0,Ordering::Relaxed);if let Ok(mut l)=LAYOUTS_SEEN.lock(){l.clear();}}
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
pub unsafe fn draw(root:&Pane){
 super::arena_native_menu::draw(root);
 if let Some(panel)=find(root,"ArenaTui"){
  let visible=super::arena_menu::exiting()||(!NATIVE.load(Ordering::Relaxed)&&(super::arena_menu::is_open()||super::arena_menu::paused()));
  panel.set_visible(visible);if !visible{return;}
  let lines=super::arena_menu::lines();
  let paint=lines.iter().fold(name_hash(""),|h,l|h.rotate_left(7)^name_hash(l));
  if LAST_TUI.swap(paint,Ordering::Relaxed)==paint{return;}
  for i in 0..20 {if let Some(p)=find(panel,&format!("ArenaTuiLine{:02}",i)){p.as_textbox().set_text_string(lines.get(i).map_or("",|s|s.as_str()));}}
 }
}
// Project the shared Arena menu into DTM's original layout. This does not run
// the local Training menu's mutation/input path or enable its battle controller.
pub unsafe fn draw_native(root:&Pane){
 let Some(panel)=find(root,"TrModMenu") else{return;};
 NATIVE.store(true,Ordering::Relaxed);
 let open=super::arena_menu::is_open();panel.set_visible(open);
 panel.alpha=255;panel.global_alpha=255;
 for name in ["LeftTab","CurrentTab","RightTab","SaveDefaults","ResetDefaults","ClearToggle","TrModDisplay","TrModDisp0","TrModInputLog","TrModSlider"]{
  if let Some(p)=find(root,name){p.set_visible(false);}
 }
 for name in ["menu_L","status_R"]{if let Some(p)=find(root,name){p.set_visible(!open);}}
 if !open{return;}
 let lines=super::arena_menu::lines();let (view,profiles)=super::arena_menu::presentation();
 let mut paint=0xcbf29ce484222325u64;
 for line in &lines{for byte in line.bytes(){paint=(paint^byte as u64).wrapping_mul(0x100000001b3);}}
 if LAST_PAINT.swap(paint,Ordering::Relaxed)==paint{return;}
 let page=(view>>5)&3;let cpu=((view>>7)&1) as usize;let selected=(view&31) as usize;
 let heading=if page==2{String::from("Training Session")}else if page==3{format!("CPU {}: Shield",cpu+1)}else{format!("CPU {}: {}",cpu+1,if page==0{"Mash Triggers"}else{"Mash Action"})};
 if let Some(title)=find(root,"TrModTitle"){
  for name in ["set_txt_00","set_txt_01"]{if let Some(p)=find(title,name){p.as_textbox().set_text_string(&heading);}}
 }
 if let Some(p)=find(root,"FooterTxt"){
  p.as_textbox().set_text_string(&format!("{} | {}",lines.get(1).map_or("",String::as_str),lines.get(2).map_or("",String::as_str)));
 }
 let count=if page==2{2}else if page==3{1}else if page==1{super::arena_wire::ACTION_NAMES.len()}else{17};let mut found=0;
 for row in 0..8{
  let Some(line)=find(root,&format!("TrModMenuButtonRow{}",row)) else{continue;};
  line.set_visible(row*4<count);
  for col in 0..4{
   let i=row*4+col;let Some(button)=find(line,&format!("Button{}",col)) else{continue;};
   button.set_visible(i<count);if i>=count{continue;}
   if let Some(text)=find(button,"TitleTxt"){
    let value=lines.get(i+3).map_or("",String::as_str);
    text.as_textbox().set_text_string(if page==2{value.trim_start_matches('>').trim()}else{value.get(6..).unwrap_or(value)});
    text.as_textbox().set_color(if selected==i{255}else{178},if selected==i{255}else{199},if selected==i{255}else{211},255);
    found+=1;
   }
   if let Some(bg)=find(button,"TitleBg"){
    let mat=&mut *bg.as_picture().material;
    let (r,g,b)=if selected==i{(0,28,118)}else{(8,13,17)};
    mat.set_white_res_color(skyline::nn::ui2d::ResColor{r,g,b,a:255});
    mat.set_black_res_color(skyline::nn::ui2d::ResColor{r:0,g:0,b:0,a:0});
   }
   // The original archive stacks its feature icons inside this container.
   // Text and the selection material carry state; don't expose stale icons.
   for name in ["Icon","ValueTxt"]{if let Some(p)=find(button,name){p.set_visible(false);}}
   let on=page==0&&profiles[cpu].triggers&(1<<i)!=0||page==1&&profiles[cpu].action as usize==i||page==3&&i==0&&profiles[cpu].shield_hold;
   if let Some(p)=find(button,"check"){p.set_visible(on);}
   if on{if let Some(text)=find(button,"TitleTxt"){
    let value=lines.get(i+3).map_or("",String::as_str);text.as_textbox().set_text_string(&format!("[x] {}",value.get(6..).unwrap_or(value)));
   }}
  }
 }
 let key=view as u64|((profiles[cpu].triggers as u64)<<16)|((profiles[cpu].action as u64)<<48);
 if LAST_NATIVE.swap(key,Ordering::Relaxed)!=key{crate::arena_probe::record(111,0,[view as u64,found,profiles[cpu].triggers as u64,profiles[cpu].action as u64,0,0,0,0]);}
}
