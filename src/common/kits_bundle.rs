//! The partner kit files a release carries next to the plugin (TAIGA-1-US-15): one zip asset, `doubles_partner_kits.zip`,
//! holding the SD card's `partner/hurt/<kind>.bin` hurtbox files and `partner/kit/<kind>.kit` partner kits as `hurt/...`
//! and `kit/...`. Built by `tools/pack_partner_kits.py`, which writes the same bytes for the same files, so a release whose
//! kits didn't change has the same digest and isn't downloaded again.
//!
//! Only this reads the zip (no Switch calls), so it is tested on the PC.
use std::io::{Cursor, Read};

use anyhow::{bail, Result};

pub const KITS_ASSET_NAME: &str = "doubles_partner_kits.zip";

/// The folders a bundle may fill under `sd:/ultimate/TrainingModpack/partner`, each with its files' one extension.
pub const KIT_DIRS: [(&str, &str); 2] = [("hurt", "bin"), ("kit", "kit")];

const MAX_FILE: u64 = 8 << 20;
const MAX_TOTAL: u64 = 256 << 20;

pub struct KitFile {
    pub dir: &'static str,
    pub name: String,
    pub data: Vec<u8>,
}

/// `hurt/<kind>.bin` or `kit/<kind>.kit` (a fighter kind number) as (folder, file name); None for any other path, so a
/// bundle can't write anywhere else.
pub fn kit_path(path: &str) -> Option<(&'static str, String)> {
    let (dir, name) = path.split_once('/')?;
    let (dir, ext) = KIT_DIRS.iter().find(|(d, _)| *d == dir)?;
    let stem = name.strip_suffix(ext)?.strip_suffix('.')?;
    if stem.is_empty() || stem.len() > 4 || !stem.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    Some((dir, name.to_string()))
}

/// Every file of a bundle, unpacked and CRC-checked. Refuses the whole bundle for any unexpected entry.
pub fn read_bundle(bytes: &[u8]) -> Result<Vec<KitFile>> {
    let mut zip = zip::ZipArchive::new(Cursor::new(bytes))?;
    let mut files: Vec<KitFile> = Vec::new();
    let mut total = 0u64;
    for i in 0..zip.len() {
        let mut entry = zip.by_index(i)?;
        let path = entry.name().to_string();
        if entry.is_dir() {
            if KIT_DIRS.iter().any(|(d, _)| path.trim_end_matches('/') == *d) {
                continue;
            }
            bail!("unexpected folder {path} in the kits");
        }
        let Some((dir, name)) = kit_path(&path) else {
            bail!("unexpected file {path} in the kits");
        };
        if entry.size() > MAX_FILE {
            bail!("{path} is {} bytes", entry.size());
        }
        total += entry.size();
        if total > MAX_TOTAL {
            bail!("the kits unpack to over {MAX_TOTAL} bytes");
        }
        if files.iter().any(|f| f.dir == dir && f.name == name) {
            bail!("{path} is in the kits twice");
        }
        let mut data = Vec::with_capacity(entry.size() as usize);
        // Reading to the end checks the entry's CRC-32.
        (&mut entry).take(MAX_FILE + 1).read_to_end(&mut data)?;
        if data.len() as u64 != entry.size() {
            bail!("{path} unpacked to {} bytes, the zip lists {}", data.len(), entry.size());
        }
        files.push(KitFile { dir, name, data });
    }
    if files.is_empty() {
        bail!("the kits bundle has no files");
    }
    Ok(files)
}

/// SHA-256 (FIPS 180-4) as lowercase hex, without copying the data.
pub fn sha256_hex(data: &[u8]) -> String {
    const K: [u32; 64] = [
        0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5, 0xd807aa98,
        0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174, 0xe49b69c1, 0xefbe4786,
        0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da, 0x983e5152, 0xa831c66d, 0xb00327c8,
        0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967, 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13,
        0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819,
        0xd6990624, 0xf40e3585, 0x106aa070, 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a,
        0x5b9cca4f, 0x682e6ff3, 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7,
        0xc67178f2,
    ];
    let mut h: [u32; 8] = [
        0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19,
    ];
    let mut block = |chunk: &[u8]| {
        let mut w = [0u32; 64];
        for (i, word) in chunk.chunks_exact(4).enumerate() {
            w[i] = u32::from_be_bytes([word[0], word[1], word[2], word[3]]);
        }
        for i in 16..64 {
            let s0 = w[i - 15].rotate_right(7) ^ w[i - 15].rotate_right(18) ^ (w[i - 15] >> 3);
            let s1 = w[i - 2].rotate_right(17) ^ w[i - 2].rotate_right(19) ^ (w[i - 2] >> 10);
            w[i] = w[i - 16].wrapping_add(s0).wrapping_add(w[i - 7]).wrapping_add(s1);
        }
        let [mut a, mut b, mut c, mut d, mut e, mut f, mut g, mut hh] = h;
        for i in 0..64 {
            let s1 = e.rotate_right(6) ^ e.rotate_right(11) ^ e.rotate_right(25);
            let ch = (e & f) ^ (!e & g);
            let t1 = hh.wrapping_add(s1).wrapping_add(ch).wrapping_add(K[i]).wrapping_add(w[i]);
            let s0 = a.rotate_right(2) ^ a.rotate_right(13) ^ a.rotate_right(22);
            let maj = (a & b) ^ (a & c) ^ (b & c);
            let t2 = s0.wrapping_add(maj);
            hh = g;
            g = f;
            f = e;
            e = d.wrapping_add(t1);
            d = c;
            c = b;
            b = a;
            a = t1.wrapping_add(t2);
        }
        for (x, y) in h.iter_mut().zip([a, b, c, d, e, f, g, hh]) {
            *x = x.wrapping_add(y);
        }
    };
    let full = data.len() / 64 * 64;
    for chunk in data[..full].chunks_exact(64) {
        block(chunk);
    }
    let mut tail = data[full..].to_vec();
    tail.push(0x80);
    while tail.len() % 64 != 56 {
        tail.push(0);
    }
    tail.extend_from_slice(&(data.len() as u64).wrapping_mul(8).to_be_bytes());
    for chunk in tail.chunks_exact(64) {
        block(chunk);
    }
    h.iter().map(|x| format!("{x:08x}")).collect()
}
