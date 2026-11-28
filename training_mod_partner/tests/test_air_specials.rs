//! TAIGA-1-US-31: an air special's path (`plan::AirPhys`).
use training_mod_partner::plan::AirPhys;

#[test]
fn an_air_special_that_keeps_the_jump_moves_as_the_jump() {
    // Mario's air Fireball (capture sp10): it keeps his jump, gravity 0.087, fall cap 1.5. From 1.03 up its 10th frame is 5.51 up
    // (captured 5.56); falling at the cap it drops 1.5 a frame.
    let fireball = AirPhys { m: 1.0, lo: -9.0, g: 0.087, cap: 1.5, mx: 1.0, brake: 0.0, from: 0 };
    let p = fireball.path(0.0, 1.03, &[], &[]);
    assert!((p[9].1 - 5.515).abs() < 0.01, "{:?}", p[9]);
    let fall = fireball.path(0.5, -1.5, &[], &[]);
    assert!((fall[2].1 + 4.5).abs() < 1e-4 && (fall[2].0 - 1.5).abs() < 1e-4, "{:?}", fall[2]);
}

#[test]
fn from_its_own_motion_frame_on_it_follows_its_root_whatever_it_came_in_at() {
    // A special whose own motion takes over on frame 3: frames 1-2 by the jump, then frame 2's place plus the root.
    let up = [0.0, 0.0, 5.0, 12.0];
    let ph = AirPhys { m: 1.0, lo: -9.0, g: 0.1, cap: 2.0, mx: 0.0, brake: 0.0, from: 3 };
    for vy in [1.0f32, -1.0] {
        let p = ph.path(0.0, vy, &up, &[]);
        let at2 = (vy - 0.1) + (vy - 0.2);
        assert!((p[1].1 - at2).abs() < 1e-4, "{vy}: {:?}", p[1]);
        assert!((p[2].1 - (at2 + 5.0)).abs() < 1e-4 && (p[3].1 - (at2 + 12.0)).abs() < 1e-4, "{vy}: {:?}", &p[..4]);
    }
}
