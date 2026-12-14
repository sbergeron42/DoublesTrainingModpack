use skyline::hooks::{getRegionAddress, Region};
use skyline::patching::Patch;

const LDR_X17_PLUS_8: u32 = 0x5800_0051;
const BR_X17: u32 = 0xd61f_0220;
const CACHE_LINE: usize = 64;

/// The jump to `target` as four instructions, with no data among them.
pub fn instructions_only(target: u64) -> [u32; 4] {
    let half = |shift: u32| (((target >> shift) & 0xffff) as u32) << 5;
    [
        0xd280_0011 | half(0),  // movz x17, #target[15:0]
        0xf2a0_0011 | half(16), // movk x17, #target[31:16], lsl 16
        0xf2c0_0011 | half(32), // movk x17, #target[47:32], lsl 32
        BR_X17,
    ]
}

/// Rewrites Skyline's hook stub at `offset` in main's .text, so another plugin can safely hook the
/// same function.
///
/// A hook overwrites the start of a function with `ldr x17, #8; br x17; <64-bit target>`. When a
/// second hook lands on that function, Skyline relocates all four words as if they were code,
/// including the target's low 32 bits. If those bits happen to read as a load-literal with a
/// negative offset, Skyline reads about 4 GB past the function and Smash dies while plugins load.
/// The bits depend on where ASLR put the plugin, so it only happens on some boots.
///
/// The rewritten stub makes the same jump with nothing to misread, and Skyline copies it as it is.
///
/// Does nothing if `offset` doesn't hold that stub. Only call this while plugins load: the words
/// aren't replaced atomically, so nothing may be running the function.
pub unsafe fn make_relocatable(offset: usize) {
    let site = (getRegionAddress(Region::Text) as *const u8).add(offset) as *const u32;
    if site.read_volatile() != LDR_X17_PLUS_8 || site.add(1).read_volatile() != BR_X17 {
        return;
    }
    let target = (site.add(2) as *const u64).read_unaligned();
    if target >> 48 != 0 {
        return;
    }

    Patch::in_text(offset)
        .data(instructions_only(target))
        .expect("Failed to rewrite a hook stub");

    // Patching only cleans the start of the page, which needn't include these words.
    sync_icache(site as usize, 16);
}

/// Make instruction fetch see `len` bytes of code just written at `addr`.
pub unsafe fn sync_icache(addr: usize, len: usize) {
    let lines = (addr & !(CACHE_LINE - 1)..addr + len).step_by(CACHE_LINE);
    for line in lines.clone() {
        core::arch::asm!("dc cvau, {0}", in(reg) line);
    }
    core::arch::asm!("dsb ish");
    for line in lines {
        core::arch::asm!("ic ivau, {0}", in(reg) line);
    }
    core::arch::asm!("dsb ish", "isb");
}
