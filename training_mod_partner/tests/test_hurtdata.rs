//! The hurtbox files against the PC computation they were written from, and against hurtboxes the game held on the Switch.
//!
//! - `hurt/mario.golden.txt`: Mario's capsules in model space at three frames of each animation, from the agent repo's
//!   `.lab/partner/hurtfiles/gen_hurt.py` (double precision).
//! - `tests/data/hurt_switch.txt`: 40 frames each of Mario, Fox, Bowser and Kirby as the target on Switch 1, 13.0.5, 2026-11-12
//!   (runs `hf-mario-fsweet`, `hf-fox`, `hf-bowser`, `hf-kirby`). Out of hitlag and not a motion's first frame: the frames the
//!   planner uses. Each part as the mod reads it: ends relative to the fighter's position, and a radius estimated from a box.
//!   Mario's `damage_air_2` is left out: it never lasted past its second frame there, and its second frame didn't match (it may
//!   blend in over more frames than the others).

use std::collections::BTreeMap;

use training_mod_partner::hurtdata::FighterHurt;
use training_mod_partner::plan::Capsule;

fn hash40(s: &str) -> u64 {
    let mut crc = 0xffff_ffffu32;
    for &byte in s.as_bytes() {
        crc ^= byte as u32;
        for _ in 0..8 {
            crc = if crc & 1 != 0 { (crc >> 1) ^ 0xedb8_8320 } else { crc >> 1 };
        }
    }
    ((s.len() as u64) << 32) | (!crc) as u64
}

fn dist(a: (f32, f32), b: (f32, f32)) -> f32 {
    ((a.0 - b.0).powi(2) + (a.1 - b.1).powi(2)).sqrt()
}

/// How far the worse end is off, pairing the ends whichever way fits better.
fn ends_off(c: &Capsule, a: (f32, f32), b: (f32, f32)) -> f32 {
    let (ca, cb) = ((c.ax, c.ay), (c.bx, c.by));
    dist(ca, a).max(dist(cb, b)).min(dist(ca, b).max(dist(cb, a)))
}

#[test]
fn marios_file_gives_the_pc_computation() {
    let f = FighterHurt::built_in(0).unwrap();
    let mut by_frame: BTreeMap<(String, String), Vec<[f32; 7]>> = BTreeMap::new();
    for line in include_str!("../hurt/mario.golden.txt").lines().filter(|l| !l.trim().is_empty()) {
        let w: Vec<&str> = line.split_whitespace().collect();
        let v: Vec<f32> = w[3..].iter().map(|x| x.parse().unwrap()).collect();
        by_frame.entry((w[0].to_string(), w[1].to_string())).or_default().push([v[0], v[1], v[2], v[3], v[4], v[5], v[6]]);
    }
    let (mut worst, mut n) = (0f32, 0);
    let mut out = Vec::new();
    for ((motion, frame), want) in &by_frame {
        assert!(f.capsules(hash40(motion), frame.parse().unwrap(), 1.0, 1.0, &mut out), "{motion} {frame}");
        assert_eq!(out.len(), want.len());
        for (c, w) in out.iter().zip(want) {
            // Facing right, size 1: the plane is (model z, model y).
            worst = worst.max(ends_off(c, (w[2], w[1]), (w[5], w[4]))).max((c.r - w[6]).abs());
            n += 1;
        }
    }
    println!("{n} capsules over {} frames, worst {worst:.6}", by_frame.len());
    assert!(n >= 300 && worst < 0.001, "worst {worst}");
}

#[test]
fn the_files_give_what_the_switch_held() {
    let mut worst: BTreeMap<i32, (f32, usize)> = BTreeMap::new();
    let mut files: BTreeMap<i32, FighterHurt> = BTreeMap::new();
    let mut out = Vec::new();
    for line in include_str!("data/hurt_switch.txt").lines().filter(|l| !l.trim().is_empty()) {
        let d: BTreeMap<&str, &str> = line.split_whitespace().filter_map(|kv| kv.split_once('=')).collect();
        let kind: i32 = d["kind"].parse().unwrap();
        let f = files.entry(kind).or_insert_with(|| FighterHurt::built_in(kind).unwrap());
        let motion = u64::from_str_radix(d["m"].trim_start_matches("0x"), 16).unwrap();
        let (mf, lr, size): (f32, f32, f32) = (d["mf"].parse().unwrap(), d["lr"].parse().unwrap(), d["scale"].parse().unwrap());
        let read: Vec<Vec<f32>> = d["parts"].split(';').map(|p| p.split(',').map(|x| x.parse().unwrap()).collect()).collect();
        assert!(f.capsules(motion, mf, lr, size, &mut out), "kind {kind} motion {motion:#x} frame {mf}");
        // The file leaves out hurtboxes the game keeps switched off, which read as a point with no radius.
        let live: Vec<&Vec<f32>> = read.iter().filter(|p| p[4] > 0.0).collect();
        assert_eq!(out.len(), live.len(), "kind {kind}");
        let e = worst.entry(kind).or_default();
        for (c, p) in out.iter().zip(live) {
            e.0 = e.0.max(ends_off(c, (p[0], p[1]), (p[2], p[3])));
        }
        e.1 += 1;
    }
    for (kind, (w, n)) in &worst {
        println!("kind {kind}: {n} frames, worst end off by {w:.5}");
    }
    assert_eq!(worst.len(), 4);
    assert!(worst.values().all(|(w, n)| *w < 0.002 && *n >= 40), "{worst:?}");
}
