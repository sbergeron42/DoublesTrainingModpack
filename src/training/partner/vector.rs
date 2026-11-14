//! Vectors laid out as the game lays them out, for game calls that read or write one through a pointer.
//!
//! The game's `phx::Vector2f` and `phx::Vector3f` are 16 bytes, aligned to 16 (x, y, z, w), and it reads and writes all 16. Its
//! own callers keep 16-byte slots for them, and `WeaponSpecializer_EFlameEsword::ray_check_hit_pos_normal` stores its
//! `phx::Vector2f&` output as two 8-byte words (13.0.x). skyline-smash's `Vector2f` is 8 bytes and its `Vector3f` 12. So a game
//! call writing into one of those writes past it, onto whatever the caller keeps next to it.
//!
//! That broke the return from the air (Switch 1, 2026-11-12, the agent repo's docs/PARTNER_KIT.md). `predict::ground` kept its
//! normal 8 bytes below the slot where `returns::fall_ahead` had saved the caller's register d15. The ground ray wrote its 16
//! bytes over it. In the build where the partner hook kept her height in d15 across that call, every plan from the air then used
//! the wrong height. Builds that kept nothing in d15 there planned normally, so any added line moved the fault.

use smash::phx::{Vector2f, Vector3f};

/// A vector as the game holds one: four floats, 16-aligned. The unused lanes are 0.
#[repr(C, align(16))]
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct GameVector {
    pub x: f32,
    pub y: f32,
    pub z: f32,
    pub w: f32,
}

impl GameVector {
    pub const fn xy(x: f32, y: f32) -> GameVector {
        GameVector { x, y, z: 0.0, w: 0.0 }
    }

    pub const fn xyz(x: f32, y: f32, z: f32) -> GameVector {
        GameVector { x, y, z, w: 0.0 }
    }

    /// For a binding that takes a `phx::Vector2f` the game reads.
    pub fn as_2f(&self) -> *const Vector2f {
        (self as *const GameVector).cast()
    }

    /// For a binding that takes a `phx::Vector2f` the game writes.
    pub fn as_2f_mut(&mut self) -> *mut Vector2f {
        (self as *mut GameVector).cast()
    }

    /// For a binding that takes a `phx::Vector3f` the game reads.
    pub fn as_3f(&self) -> *const Vector3f {
        (self as *const GameVector).cast()
    }

    /// For a binding that takes a `phx::Vector3f` the game writes.
    pub fn as_3f_mut(&mut self) -> *mut Vector3f {
        (self as *mut GameVector).cast()
    }
}

const _: () = assert!(core::mem::size_of::<GameVector>() == 16 && core::mem::align_of::<GameVector>() == 16);
