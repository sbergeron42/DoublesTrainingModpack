//! The practice partner's prediction and planning, as plain functions with no game calls, so host tests can replay
//! flights logged on the Switch (`tests/`). The mod reads the game and calls these (`src/training/partner/`).

pub mod hits;
pub mod hit_choice;
pub mod hurtdata;
pub mod kit;
pub mod knockback;
mod knockback_data;
pub mod plan;
pub mod predict;
pub mod prepos;
pub mod sequence;
pub mod specials;
pub mod two_calc;
pub mod zelda;
pub mod zelda_jostle_data;
pub mod zelda_specials_data;
