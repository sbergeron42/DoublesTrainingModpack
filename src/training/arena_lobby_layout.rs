//! Adds the Team Training line's panes to the Arena lobby's layout archive, in place (TAIGA-1-US-286). No game access here,
//! so the host can test it on the real archive (DTM_ONLINE_BUDDY = its path).
//!
//! The archive is 23 MB, nearly all textures, so it isn't copied (as arena_ui's graft does with info_melee's): the new
//! panes go into `blyt/online_buddy.bflyt`, and the small files between it and the textures move up by SHIFT bytes into
//! the unused bytes before the textures' aligned start. The archive keeps its size and every file its alignment.
//!
//! The panes are copies of the lobby's own "The Ring" label: its pill and its text, so the game draws them as any label of
//! this screen. The pill's round ends are one small texture projected at fixed distances from the pane's centre, and the
//! label's text is tinted blue, both in the materials: the new panes get copies of those two, for a wider pill and plain
//! colors.

use core::convert::TryInto;

pub const ROOT: &str = "DtmLobby";
pub const TEXT: &str = "DtmLobbyText";
/// The pill.
const PILL: &str = "DtmLobbyPill";
pub const LAYOUT: &str = "blyt/online_buddy.bflyt";
/// A multiple of 256: no moved file loses an alignment it has.
const SHIFT: usize = 0x300;
/// The line's place, from the screen's centre: over the ring, under the header bar, left of Online Deluxe's text.
const X: f32 = -58.0;
const Y: f32 = 427.0;
const WIDTH: f32 = 620.0;
const HEIGHT: f32 = 40.0;
/// How far from the pill's edges its material puts the middle of the round ends.
const CAP: f32 = 10.0;
/// Bytes of text the pane can hold.
const TEXT_BYTES: u16 = 256;

fn u16at(b: &[u8], o: usize) -> Option<usize> { Some(u16::from_le_bytes(b.get(o..o + 2)?.try_into().ok()?) as usize) }
fn u32at(b: &[u8], o: usize) -> Option<usize> { Some(u32::from_le_bytes(b.get(o..o + 4)?.try_into().ok()?) as usize) }
fn p16(b: &mut [u8], o: usize, v: u16) { b[o..o + 2].copy_from_slice(&v.to_le_bytes()); }
fn p32(b: &mut [u8], o: usize, v: u32) { b[o..o + 4].copy_from_slice(&v.to_le_bytes()); }
fn pf(b: &mut [u8], o: usize, v: f32) { p32(b, o, v.to_bits()); }
fn name(s: &[u8]) -> &[u8] { let n = &s[12..36]; &n[..n.iter().position(|c| *c == 0).unwrap_or(24)] }
fn rename(s: &mut [u8], n: &str) { s[12..36].fill(0); s[12..12 + n.len()].copy_from_slice(n.as_bytes()); }
fn place(s: &mut [u8], x: f32, y: f32, w: f32, h: f32) { pf(s, 44, x); pf(s, 48, y); pf(s, 76, w); pf(s, 80, h); }

/// A file of the SARC: its node's offset, and its data's start and end in the archive.
fn node(b: &[u8], path: &str) -> Option<(usize, usize, usize)> {
    let hash = path.bytes().fold(0u32, |h, c| h.wrapping_mul(0x65).wrapping_add(c as u32)) as usize;
    let data = u32at(b, 0xc)?;
    (0..u16at(b, 0x1a)?).map(|i| 0x20 + i * 16).find(|n| u32at(b, *n) == Some(hash))
        .and_then(|n| Some((n, data + u32at(b, n + 8)?, data + u32at(b, n + 12)?)))
}

/// Whether the archive is the Arena lobby's. Cheap: a header check and one pass over the file table.
pub fn is_lobby(b: &[u8]) -> bool { b.get(..4) == Some(b"SARC") && node(b, LAYOUT).is_some() }

/// The materials section with two more at its end: the label's pill, `WIDTH` wide, and the label's text, white.
fn materials(m: &[u8], pill: usize, text: usize) -> Option<Vec<u8>> {
    let count = u16at(m, 8)?;
    let entry = |i: usize| -> Option<Vec<u8>> {
        let end = if i + 1 < count { u32at(m, 16 + i * 4)? } else { m.len() };
        Some(m.get(u32at(m, 12 + i * 4)?..end)?.to_vec())
    };
    let (mut p, mut t) = (entry(pill)?, entry(text)?);
    // The two projections are last, 20 bytes each, the x offset first: the left end, and the right one mirrored.
    let (l, r) = (p.len().checked_sub(40)?, p.len() - 20);
    let half = f32::from_bits(u32at(&p, r)? as u32);
    if f32::from_bits(u32at(&p, l)? as u32) != -half || half <= 0.0 || t.len() != 44 { return None; }
    pf(&mut p, l, CAP - WIDTH / 2.0);
    pf(&mut p, r, WIDTH / 2.0 - CAP);
    t[40..44].fill(255);
    for (m, n) in [(&mut p, ROOT), (&mut t, TEXT)] { m[..28].fill(0); m[..n.len()].copy_from_slice(n.as_bytes()); }
    let table = 12 + count * 4;
    let mut out = m.get(..table)?.to_vec();
    for i in 0..count { let o = u32at(m, 12 + i * 4)?; p32(&mut out, 12 + i * 4, o as u32 + 8); }
    out.extend((m.len() as u32 + 8).to_le_bytes());
    out.extend((m.len() as u32 + 8 + p.len() as u32).to_le_bytes());
    out.extend(&m[table..]);
    out.extend(p);
    out.extend(t);
    p16(&mut out, 8, count as u16 + 2);
    let size = out.len() as u32;
    p32(&mut out, 4, size);
    Some(out)
}

/// The new panes, from the layout's own label sections. `material`: the first of the two new ones.
fn panes(picture: &[u8], text: &[u8], parent: &[u8], material: u16) -> Option<Vec<u8>> {
    // The text's name right after its fixed part (as this layout stores them).
    if picture.len() != 136 || text.len() < 0xac || u32at(text, 0x64)? != 0xa8 || parent.len() != 84 { return None; }
    let mut out = Vec::with_capacity(SHIFT);
    let mut root = parent.to_vec();
    rename(&mut root, ROOT);
    root[8] = 2; // hidden until `arena_lobby::draw` shows it; alpha reaches the children
    place(&mut root, X, Y, WIDTH, HEIGHT);
    out.extend(root);
    out.extend(b"pas1\x08\0\0\0");
    let mut p = picture.to_vec();
    rename(&mut p, PILL);
    place(&mut p, 0.0, 0.0, WIDTH, HEIGHT);
    p16(&mut p, 0x64, material);
    out.extend(p);
    let mut t = text[..0xac].to_vec();
    rename(&mut t, TEXT);
    p32(&mut t, 4, 0xac);
    place(&mut t, 0.0, 0.0, WIDTH - 20.0, HEIGHT - 10.0);
    p16(&mut t, 0x54, TEXT_BYTES);
    p16(&mut t, 0x56, 2);
    p16(&mut t, 0x58, material + 1);
    p32(&mut t, 0x80, 0); // no message id: the game would fill the text in from it
    pf(&mut t, 0x70, 21.5);
    pf(&mut t, 0x74, 36.0);
    t[0xa8..0xac].fill(0);
    out.extend(t);
    out.extend(b"pae1\x08\0\0\0");
    Some(out)
}

/// Adds the panes. False, with the archive untouched, if it isn't laid out as expected or already has them.
pub fn patch(b: &mut [u8]) -> bool { plan(b).map(|p| apply(b, p)).is_some() }

/// `new`: the whole layout file with the panes.
struct Plan { node: usize, file: usize, end: usize, new: Vec<u8>, moved_end: usize }

fn plan(b: &[u8]) -> Option<Plan> {
    let (node, file, end) = node(b, LAYOUT)?;
    let f = b.get(file..end)?;
    if f.get(..4)? != b"FLYT" { return None; }
    let count = u16at(f, 16)?;
    let mut o = u16at(f, 6)?;
    let (mut picture, mut text, mut parent, mut at, mut mats) = (None, None, None, None, None);
    let mut depth = 0i32;
    let mut inside = None;
    for _ in 0..count {
        let n = u32at(f, o + 4)?;
        let s = f.get(o..o + n)?;
        if n < 8 { return None; }
        match &s[..4] {
            b"mat1" => mats = Some(o..o + n),
            b"pas1" => depth += 1,
            b"pae1" => { depth -= 1; if inside == Some(depth) { at = Some(o); inside = None; } }
            b"pan1" if name(s) == b"label" => { parent = Some(s); inside = Some(depth); }
            b"pan1" if name(s) == ROOT.as_bytes() => return None,
            b"pic1" if name(s) == b"label_c" => picture = Some(s),
            b"txt1" if name(s) == b"txt_label_c" => text = Some(s),
            _ => {}
        }
        o += n;
    }
    let (picture, text, mats, at) = (picture?, text?, mats?, at?);
    if mats.end > at { return None; }
    let section = &f[mats.clone()];
    let added = panes(picture, text, parent?, u16at(section, 8)? as u16)?;
    let mut new = f[..mats.start].to_vec();
    new.extend(materials(section, u16at(picture, 0x64)?, u16at(text, 0x58)?)?);
    new.extend(&f[mats.end..at]);
    new.extend(added);
    new.extend(&f[at..]);
    if new.len() > f.len() + SHIFT { return None; }
    let size = new.len() as u32;
    p32(&mut new, 12, size);
    p16(&mut new, 16, count as u16 + 5); // pan1, pas1, pic1, txt1, pae1
    // Every file up to the next 4 KiB-aligned one (the textures) moves; there must be room for it before that one.
    let data = u32at(b, 0xc)?;
    let mut files = Vec::new();
    for i in 0..u16at(b, 0x1a)? {
        let n = 0x20 + i * 16;
        files.push((data + u32at(b, n + 8)?, data + u32at(b, n + 12)?));
    }
    files.sort_unstable();
    let next = files.iter().position(|f| f.0 == file)? + 1;
    let wall = next + files[next..].iter().position(|f| f.0 % 0x1000 == 0)?;
    let moved_end = files[wall - 1].1;
    if moved_end + SHIFT > files[wall].0 || files[wall].0 > b.len() { return None; }
    Some(Plan { node, file, end, new, moved_end })
}

fn apply(b: &mut [u8], p: Plan) {
    let data = u32at(b, 0xc).unwrap_or(0);
    for i in 0..u16at(b, 0x1a).unwrap_or(0) {
        let n = 0x20 + i * 16;
        let (s, e) = (u32at(b, n + 8).unwrap_or(0), u32at(b, n + 12).unwrap_or(0));
        if data + s >= p.end && data + e <= p.moved_end {
            p32(b, n + 8, (s + SHIFT) as u32);
            p32(b, n + 12, (e + SHIFT) as u32);
        }
    }
    b.copy_within(p.end..p.moved_end, p.end + SHIFT);
    let n = p.new.len();
    b[p.file..p.file + n].copy_from_slice(&p.new);
    b[p.file + n..p.end + SHIFT].fill(0);
    p32(b, p.node + 12, (p.file - data + n) as u32);
}

#[cfg(test)]
mod tests {
    use super::*;
    fn files(b: &[u8]) -> Vec<(usize, Vec<u8>)> {
        let data = u32at(b, 0xc).unwrap();
        (0..u16at(b, 0x1a).unwrap()).map(|i| 0x20 + i * 16)
            .map(|n| (u32at(b, n).unwrap(), b[data + u32at(b, n + 8).unwrap()..data + u32at(b, n + 12).unwrap()].to_vec())).collect()
    }
    #[test]
    fn the_real_archive() {
        let Ok(path) = std::env::var("DTM_ONLINE_BUDDY") else { panic!("set DTM_ONLINE_BUDDY to the lobby's layout.arc") };
        let old = std::fs::read(path).unwrap();
        let mut new = old.clone();
        assert!(is_lobby(&old));
        assert!(patch(&mut new));
        assert_eq!(old.len(), new.len());
        let (a, b) = (files(&old), files(&new));
        let lobby = LAYOUT.bytes().fold(0u32, |h, c| h.wrapping_mul(0x65).wrapping_add(c as u32)) as usize;
        for (x, y) in a.iter().zip(&b) {
            assert_eq!(x.0, y.0);
            if x.0 != lobby { assert!(x.1 == y.1, "another file changed"); }
        }
        // The layout still walks to its end, its panes balance, and ours are in it once.
        let f = &b.iter().find(|f| f.0 == lobby).unwrap().1;
        assert_eq!(u32at(f, 12).unwrap(), f.len());
        let (mut o, mut depth, mut ours) = (u16at(f, 6).unwrap(), 0, Vec::new());
        for _ in 0..u16at(f, 16).unwrap() {
            let s = &f[o..o + u32at(f, o + 4).unwrap()];
            match &s[..4] { b"pas1" => depth += 1, b"pae1" => depth -= 1, _ => {} }
            if s.len() >= 84 && name(s).starts_with(b"Dtm") { ours.push((depth, String::from_utf8(name(s).to_vec()).unwrap())); }
            o += s.len();
        }
        assert_eq!((o, depth), (f.len(), 0));
        let names: Vec<&str> = ours.iter().map(|x| x.1.as_str()).collect();
        assert_eq!(names, [ROOT, PILL, TEXT]);
        assert!(ours[1..].iter().all(|x| x.0 == ours[0].0 + 1));
        // Two more materials, the old ones as they were, and only our panes use the new ones.
        let section = |f: &[u8]| {
            let mut o = u16at(f, 6).unwrap();
            while &f[o..o + 4] != b"mat1" { o += u32at(f, o + 4).unwrap(); }
            f[o..o + u32at(f, o + 4).unwrap()].to_vec()
        };
        let list = |m: &[u8]| -> Vec<Vec<u8>> {
            let n = u16at(m, 8).unwrap();
            let mut at: Vec<usize> = (0..n).map(|i| u32at(m, 12 + i * 4).unwrap()).collect();
            at.push(m.len());
            at.windows(2).map(|w| m[w[0]..w[1]].to_vec()).collect()
        };
        let (was, is) = (list(&section(&a.iter().find(|f| f.0 == lobby).unwrap().1)), list(&section(f)));
        assert_eq!(is.len(), was.len() + 2);
        assert!(is[..was.len()] == was[..]);
        let x = |o: usize| f32::from_bits(u32at(&is[was.len()], o).unwrap() as u32);
        assert_eq!((is[was.len()].len(), x(196), x(216)), (236, -300.0, 300.0));
        // A second pass leaves it alone.
        let again = new.clone();
        assert!(!patch(&mut new));
        assert!(again == new);
    }
    #[test]
    fn leaves_other_data_alone() {
        for bad in [&b""[..], b"SARC", b"Yaz0aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", &[0u8; 64]] {
            let mut b = bad.to_vec();
            assert!(!is_lobby(&b));
            assert!(!patch(&mut b));
            assert_eq!(b, bad);
        }
    }
}
