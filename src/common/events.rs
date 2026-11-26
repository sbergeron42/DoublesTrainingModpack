//! The game's version string. The upstream Training Modpack's analytics lived here too (a SMASH_OPEN event at boot and a
//! MENU_OPEN event with every setting at each mod menu close, sent to the upstream project's Firebase); they are removed
//! (TAIGA-1-US-25, at the user's request): the sends hung with no internet, and the mod menu's close waited on them.
use std::ffi::c_char;

use skyline::nn::oe;
use training_mod_sync::*;

pub static SMASH_VERSION: LazyLock<String> = LazyLock::new(|| {
    let mut smash_version = oe::DisplayVersion { name: [0; 16] };
    unsafe {
        oe::GetDisplayVersion(&mut smash_version);

        std::ffi::CStr::from_ptr(smash_version.name.as_ptr() as *const c_char)
            .to_string_lossy()
            .into_owned()
    }
});
