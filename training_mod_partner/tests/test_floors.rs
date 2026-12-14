//! Landing on a stage's floors (plan::land_on, plan::extend_fall; docs/PARTNER_PLATFORMS.md in the agent repo).
use training_mod_partner::plan::{extend_fall, land_on, Kit};
use training_mod_partner::zelda::ZELDA_KIT;

/// A hop rising 2 a frame for 5 frames, then falling back 2 a frame: heights 2, 4, .., 10, 8, .., 2.
fn hop() -> Vec<f32> {
    let mut h: Vec<f32> = (1..=5).map(|k| 2.0 * k as f32).collect();
    h.extend((1..=4).rev().map(|k| 2.0 * k as f32));
    h
}

/// The arc's path straight up from x, from airborne frame 1.
fn path(x: f32, dx: f32, base_y: f32, h: &[f32]) -> Vec<(f32, f32)> {
    h.iter().enumerate().map(|(i, &y)| (x + dx * (i + 1) as f32, base_y + y)).collect()
}

#[test]
fn no_floors_lands_where_the_hop_ends() {
    let h = hop();
    let kit = Kit { hop: &h, ..ZELDA_KIT };
    assert_eq!(land_on(&kit, 0.0, 1, &path(0.0, 0.0, 0.0, &h)), None);
}

#[test]
fn lands_on_a_platform_coming_down() {
    let h = hop();
    let floors = [(0.0, -100.0, 100.0), (7.0, -5.0, 5.0)];
    let kit = Kit { hop: &h, floors: &floors, ..ZELDA_KIT };
    // Rising through 7 (frames 3, 4) doesn't land; coming down, frame 6 is at 8 and frame 7 at 6: it lands after frame 6.
    assert_eq!(land_on(&kit, 0.0, 1, &path(0.0, 0.0, 0.0, &h)), Some(6));
    // Drifting out past the platform's edge first: no landing on it, back on the floor where the hop ends.
    assert_eq!(land_on(&kit, 0.0, 1, &path(0.0, 1.0, 0.0, &h)), None);
}

#[test]
fn a_jump_off_a_platform_falls_to_the_floor_below() {
    let h = hop();
    let mut ext = Vec::new();
    extend_fall(&h, 0.5, 3.0, 24.0, &mut ext);
    assert!(ext.len() > h.len() && *ext.last().unwrap() <= -24.0);
    let floors = [(0.01, -100.0, 100.0), (24.13, 0.0, 10.0)];
    let kit = Kit { hop: &ext, floors: &floors, ..ZELDA_KIT };
    let base = 24.129;
    // Staying over the platform: lands back on it where the hop ends (the takeoff floor is the takeoff height).
    assert_eq!(land_on(&kit, base, 1, &path(5.0, 0.0, base, &ext)), Some(h.len() as u32));
    // Drifting off its edge: lands on the floor 24 below, later.
    let off = land_on(&kit, base, 1, &path(5.0, 1.0, base, &ext)).unwrap();
    assert!(off > h.len() as u32);
    let p = path(5.0, 1.0, base, &ext);
    assert!(p[off as usize - 1].1 > 0.01 && p[off as usize].1 <= 0.01);
}

#[test]
fn from_the_air_the_frame_before_counts() {
    // Planned again in the air on airborne frame 6 (path from frame 7): the height before it is the hop frame 6 (8), so it lands at
    // once: the last airborne frame is 6, before the path starts (the planner skips such an arc).
    let h = hop();
    let floors = [(7.0, -5.0, 5.0)];
    let kit = Kit { hop: &h, floors: &floors, ..ZELDA_KIT };
    let p: Vec<(f32, f32)> = path(0.0, 0.0, 0.0, &h)[6..].to_vec();
    assert_eq!(land_on(&kit, 0.0, 7, &p), Some(6));
}
