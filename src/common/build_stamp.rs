//! The plugin's build stamp (TAIGA-1-US-29), made by `build.rs`.
//!
//! `STAMP` is kept in the .nro as plain text, so tools can read it from the file without running it:
//! `DTM-BUILD commit=<40 hex> base=<40 hex or none> dirty=<0|1> ;`. The agent repo's `switch_control.py install`
//! refuses a plugin for MORTALITY whose commit doesn't contain the current `playtest` tip.

pub const COMMIT: &str = env!("DTM_BUILD_COMMIT");
pub const BASE: &str = env!("DTM_BUILD_BASE_COMMIT");
pub const DIRTY: bool = matches!(env!("DTM_BUILD_DIRTY").as_bytes(), b"1");

#[used]
#[no_mangle]
pub static DTM_BUILD_STAMP: &str = concat!(
    "DTM-BUILD commit=",
    env!("DTM_BUILD_COMMIT"),
    " base=",
    env!("DTM_BUILD_BASE_COMMIT"),
    " dirty=",
    env!("DTM_BUILD_DIRTY"),
    " ;"
);

/// The short commit for the mod menu's title, with `+` when built from uncommitted changes.
pub fn short() -> String {
    let c: String = COMMIT.chars().take(7).collect();
    if DIRTY {
        format!("{c}+")
    } else {
        c
    }
}
