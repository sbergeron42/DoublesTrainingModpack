#![allow(non_snake_case)]
extern crate byteflags;
extern crate num_derive;

use core::sync::atomic::{AtomicI32, Ordering};
use serde::{Deserialize, Serialize};

pub mod options;
pub use options::*;
pub mod files;
pub use files::*;
pub mod config;
pub use config::*;

use training_mod_sync::*;
use training_mod_tui::SubMenuType::*;
pub use training_mod_tui::*;

pub const TOGGLE_MAX: u8 = 5;
pub const MAX_PROFILES: usize = 8;
pub const MAX_CPU_SLOTS: usize = 3;

#[repr(C)]
#[derive(Clone, Copy, Serialize, Deserialize, Debug)]
#[serde(default)]
pub struct TrainingModpackMenu {
    pub aerial_delay: Delay,
    pub air_dodge_dir: Direction,
    pub attack_angle: AttackAngle,
    pub buff_state: BuffOption,
    pub character_item: CharacterItem,
    pub clatter_strength: ClatterFrequency,
    pub crouch: OnOff,
    pub di_state: Direction,
    pub falling_aerials: BoolFlag,
    pub fast_fall_delay: Delay,
    pub fast_fall: BoolFlag,
    pub follow_up: Action,
    pub frame_advantage: OnOff,
    pub full_hop: BoolFlag,
    pub hitbox_vis: OnOff,
    pub hud: OnOff,
    pub input_delay: Delay,
    pub ledge_delay: LongDelay,
    pub ledge_state: LedgeOption,
    pub mash_state: Action,
    pub mash_triggers: MashTrigger,
    pub miss_tech_state: MissTechFlags,
    pub oos_offset: Delay,
    pub pummel_delay: MedDelay,
    pub reaction_time: Delay,
    pub save_damage_cpu: SaveDamage,
    pub save_damage_limits_cpu: DamagePercent,
    pub save_damage_player: SaveDamage,
    pub save_damage_limits_player: DamagePercent,
    pub save_state_autoload: OnOff,
    pub save_state_enable: OnOff,
    pub save_state_slot: SaveStateSlot,
    pub randomize_slots: SaveStateSlot,
    pub save_state_mirroring: SaveStateMirroring,
    pub save_state_playback: PlaybackSlot,
    pub sdi_state: Direction,
    pub sdi_strength: SdiFrequency,
    pub shield_state: Shield,
    pub shield_tilt: Direction,
    pub stage_hazards: OnOff,
    pub tech_state: TechFlags,
    pub throw_delay: MedDelay,
    pub throw_state: ThrowOption,
    pub ledge_neutral_override: Action,
    pub ledge_roll_override: Action,
    pub ledge_jump_override: Action,
    pub ledge_attack_override: Action,
    pub tech_action_override: Action,
    pub clatter_override: Action,
    pub tumble_override: Action,
    pub hitstun_override: Action,
    pub parry_override: Action,
    pub shieldstun_override: Action,
    pub footstool_override: Action,
    pub landing_override: Action,
    pub trump_override: Action,
    pub recording_slot: RecordSlot,
    pub recording_cpu: RecordingCpu,
    pub record_trigger: RecordTrigger,
    pub recording_duration: RecordingDuration,
    pub playback_button_slots: PlaybackSlot,
    pub hitstun_playback: HitstunPlayback,
    pub playback_mash: OnOff,
    pub playback_loop: OnOff,
    pub menu_open_start_press: OnOff,
    pub save_state_save: ButtonConfig,
    pub save_state_load: ButtonConfig,
    pub input_record: ButtonConfig,
    pub input_playback: ButtonConfig,
    pub arrange_fighters: ButtonConfig,
    pub recording_crop: OnOff,
    pub stale_dodges: OnOff,
    pub tech_hide: OnOff,
    pub update_policy: UpdatePolicy,
    pub lra_reset: OnOff,
    pub team_outlines: OnOff,
    pub team_attack: OnOff,
    // Arena practice CPU fighters (TAIGA-1-US-183): each CPU's fighter is three rows (the TUI's 32-option limit) plus a
    // costume row. New keys: a settings file without them loads with Same as P1, costume 1.
    pub arena_cpu1_fighter_a: ArenaFighterA,
    pub arena_cpu1_fighter_b: ArenaFighterB,
    pub arena_cpu1_fighter_c: ArenaFighterC,
    // Row D, the DLC fighters (TAIGA-1-US-189): a new key, so older settings files load with it empty.
    pub arena_cpu1_fighter_d: ArenaFighterD,
    pub arena_cpu1_costume: ArenaCostume,
    pub arena_cpu2_fighter_a: ArenaFighterA,
    pub arena_cpu2_fighter_b: ArenaFighterB,
    pub arena_cpu2_fighter_c: ArenaFighterC,
    pub arena_cpu2_fighter_d: ArenaFighterD,
    pub arena_cpu2_costume: ArenaCostume,
    // Saved as partner_slot since TAIGA-1-US-50 (Auto added, a row of 5): `partner` before (training_mod_tui::migrate_partner_rows).
    pub partner_slot: PartnerFighter,
    // A row's saved length has to match, or the whole settings file is deleted on load (common/menu.rs). An added option means a
    // new key: this was partner_throw, with four.
    pub partner_throws: PartnerThrow,
    pub partner_pummels: PartnerPummels,
    // Positioning (Saved / Throw Side / Free Random) became these two (TAIGA-1-US-50): Line Up on Grab & Throw, Start Position on
    // Reps. `feeder::positioning` reads them as one.
    pub partner_line_up: PartnerLineUp,
    pub partner_start_position: PartnerStartPosition,
    pub partner_target_escape: TargetEscape,
    pub partner_auto_reset: OnOff,
    // The Mode row (Throw Feeder / Return, partner_mode) became Grab on Reset and Return (TAIGA-1-US-11), and those two became the
    // Drill (TAIGA-1-US-50): Return / Feed, then Return / Feed Only. training_mod_tui::migrate_menu converts both older forms.
    pub partner_drill: PartnerDrill,
    pub partner_takeover: PartnerTakeover,
    pub partner_stimulus: PartnerStimulus,
    pub partner_reaction: Delay,
    // The Reaction page's presets (TAIGA-1-US-50): Human is today's defaults (Move Start, 15 frames).
    pub partner_reaction_preset: ReactionPreset,
    // Added after the Return Jump row, under its own key: a settings file without it loads with Auto. Renamed from partner_move when
    // the neutral, up and down airs were added, from partner_moves when Zelda's specials were, and from partner_return_movess when the
    // ground attacks were (milestone 3): a saved row of the old length would fail to load and take the whole file with it. Renamed
    // from partner_return_moves when Dash Grab and Pivot Grab became Grab's facing (TAIGA-1-US-9, saved as partner_return_move_row)
    // and the plain specials were added (TAIGA-1-US-6, saved as partner_return_move_set). Playtest Build 2 (TAIGA-1-US-13) has both,
    // under partner_return_move_list: training_mod_tui::migrate_return_move_row converts all three older rows. Renamed
    // partner_return_move_menu when Zelda's four entries went (TAIGA-1-US-41, a row of 26): her specials are the four Specials.
    // Renamed partner_hit_1_attack when Fair Sweet Spot, Bair Sweet Spot and Dair Meteor went (TAIGA-1-US-45, a row of 23): the
    // hit is chosen on the aerial's page (X).
    pub partner_hit_1_attack: PartnerMove,
    // Added 2026-11-22 under its own key: a settings file without it loads with Off (serde(default)).
    pub partner_follow_through: PartnerFollowThrough,
    // Added 2026-11-25 (TAIGA-1-US-9) under its own key: a settings file without it loads with Facing Toward (serde(default)). Not
    // a row of the Partner tab: Grab's own page (X on Grab) sets it, and common::menu carries it into the saved menu.
    pub partner_grab_facing: PartnerGrabFacing,
    // Return hit sequences (TAIGA-1-US-24, 2026-11-26), each under its own key: a settings file without them loads with None and
    // End Exchange (serde(default)), today's single Return Move. Hit 1 is partner_hit_1_attack. Saved as partner_hit_N_move
    // since TAIGA-1-US-41 (Zelda's four entries gone: a row of 27), partner_hit_N_attack since TAIGA-1-US-45 (a row of 24).
    pub partner_hit_2_attack: PartnerStep,
    pub partner_hit_3_attack: PartnerStep,
    pub partner_hit_4_attack: PartnerStep,
    pub partner_hit_5_attack: PartnerStep,
    pub partner_after_last_hit: PartnerAfterLastHit,
    // Each hit's Jump and Fast Fall (TAIGA-1-US-39, 2026-11-28): the Partner tab's Return Jump (partner_jump) and Fast Fall
    // (partner_ff_use) rows became these, one pair per hit of the Return Moves page, under their own keys. A settings file without
    // them loads with Auto; training_mod_tui::migrate_hit_movement copies a saved Return Jump and Fast Fall into all five hits.
    pub partner_hit_1_jump: PartnerJump,
    pub partner_hit_2_jump: PartnerJump,
    pub partner_hit_3_jump: PartnerJump,
    pub partner_hit_4_jump: PartnerJump,
    pub partner_hit_5_jump: PartnerJump,
    pub partner_hit_1_ff: PartnerFastFall,
    pub partner_hit_2_ff: PartnerFastFall,
    pub partner_hit_3_ff: PartnerFastFall,
    pub partner_hit_4_ff: PartnerFastFall,
    pub partner_hit_5_ff: PartnerFastFall,
    #[serde(default)]
    pub cpu_profile_assign: [u8; MAX_CPU_SLOTS],
}

impl Default for TrainingModpackMenu {
    fn default() -> Self {
        BASE_MENU
    }
}

fn default_profiles() -> [CpuProfile; MAX_PROFILES] {
    [BASE_PROFILE; MAX_PROFILES]
}

#[repr(C)]
#[derive(Debug, Serialize, Deserialize)]
pub struct MenuJsonStruct {
    pub menu: TrainingModpackMenu,
    pub defaults_menu: TrainingModpackMenu,
    #[serde(default = "default_profiles")]
    pub profiles: [CpuProfile; MAX_PROFILES],
    #[serde(default = "default_profiles")]
    pub default_profiles: [CpuProfile; MAX_PROFILES],
}

#[repr(i32)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FighterId {
    Player = 0,
    CPU = 1,
    CPU2 = 2,
    CPU3 = 3,
}

pub static BASE_MENU: TrainingModpackMenu = TrainingModpackMenu {
    aerial_delay: Delay::empty(),
    air_dodge_dir: Direction::empty(),
    attack_angle: AttackAngle::empty(),
    buff_state: BuffOption::empty(),
    character_item: CharacterItem::NONE,
    clatter_strength: ClatterFrequency::NONE,
    crouch: OnOff::OFF,
    di_state: Direction::empty(),
    falling_aerials: BoolFlag::FALSE,
    fast_fall_delay: Delay::empty(),
    fast_fall: BoolFlag::FALSE,
    follow_up: Action::empty(),
    frame_advantage: OnOff::OFF,
    full_hop: BoolFlag::TRUE,
    hitbox_vis: OnOff::OFF,
    hud: OnOff::ON,
    input_delay: Delay::D0,
    ledge_delay: LongDelay::empty(),
    ledge_state: LedgeOption::default(),
    mash_state: Action::empty(),
    mash_triggers: MashTrigger::default(),
    miss_tech_state: MissTechFlags::all(),
    oos_offset: Delay::empty(),
    pummel_delay: MedDelay::empty(),
    reaction_time: Delay::empty(),
    save_damage_cpu: SaveDamage::DEFAULT,
    save_damage_limits_cpu: DamagePercent::default(),
    save_damage_player: SaveDamage::DEFAULT,
    save_damage_limits_player: DamagePercent::default(),
    save_state_autoload: OnOff::OFF,
    save_state_enable: OnOff::ON,
    save_state_slot: SaveStateSlot::S1,
    randomize_slots: SaveStateSlot::empty(),
    save_state_mirroring: SaveStateMirroring::NONE,
    save_state_playback: PlaybackSlot::empty(),
    sdi_state: Direction::empty(),
    sdi_strength: SdiFrequency::NONE,
    shield_state: Shield::NONE,
    shield_tilt: Direction::empty(),
    stage_hazards: OnOff::OFF,
    tech_state: TechFlags::all(),
    throw_delay: MedDelay::empty(),
    throw_state: ThrowOption::NONE,
    ledge_neutral_override: Action::empty(),
    ledge_roll_override: Action::empty(),
    ledge_jump_override: Action::empty(),
    ledge_attack_override: Action::empty(),
    tech_action_override: Action::empty(),
    clatter_override: Action::empty(),
    tumble_override: Action::empty(),
    hitstun_override: Action::empty(),
    parry_override: Action::empty(),
    shieldstun_override: Action::empty(),
    footstool_override: Action::empty(),
    landing_override: Action::empty(),
    trump_override: Action::empty(),
    recording_slot: RecordSlot::S1,
    recording_cpu: RecordingCpu::AUTO,
    recording_duration: RecordingDuration::F150,
    record_trigger: RecordTrigger::COMMAND,
    playback_button_slots: PlaybackSlot::S1,
    hitstun_playback: HitstunPlayback::HITSTUN,
    playback_mash: OnOff::ON,
    playback_loop: OnOff::OFF,
    menu_open_start_press: OnOff::ON,
    save_state_save: ButtonConfig {
        ZL: 1,
        DPAD_DOWN: 1,
        ..ButtonConfig::empty()
    },
    save_state_load: ButtonConfig {
        ZL: 1,
        DPAD_UP: 1,
        ..ButtonConfig::empty()
    },
    input_record: ButtonConfig {
        ZR: 1,
        DPAD_DOWN: 1,
        ..ButtonConfig::empty()
    },
    input_playback: ButtonConfig {
        ZR: 1,
        DPAD_UP: 1,
        ..ButtonConfig::empty()
    },
    arrange_fighters: ButtonConfig {
        ZL: 1,
        DPAD_LEFT: 1,
        ..ButtonConfig::empty()
    },
    recording_crop: OnOff::ON,
    stale_dodges: OnOff::ON,
    tech_hide: OnOff::OFF,
    update_policy: UpdatePolicy::default(),
    lra_reset: OnOff::ON,
    team_outlines: OnOff::ON,
    team_attack: OnOff::ON,
    arena_cpu1_fighter_a: ArenaFighterA::SAME_AS_P1,
    arena_cpu1_fighter_b: ArenaFighterB::empty(),
    arena_cpu1_fighter_c: ArenaFighterC::empty(),
    arena_cpu1_fighter_d: ArenaFighterD::empty(),
    arena_cpu1_costume: ArenaCostume::C1,
    arena_cpu2_fighter_a: ArenaFighterA::SAME_AS_P1,
    arena_cpu2_fighter_b: ArenaFighterB::empty(),
    arena_cpu2_fighter_c: ArenaFighterC::empty(),
    arena_cpu2_fighter_d: ArenaFighterD::empty(),
    arena_cpu2_costume: ArenaCostume::C1,
    partner_slot: PartnerFighter::AUTO,
    partner_throws: PartnerThrow::FORWARD,
    partner_pummels: PartnerPummels::ZERO,
    partner_line_up: PartnerLineUp::AS_SAVED,
    partner_start_position: PartnerStartPosition::AS_SAVED,
    partner_target_escape: TargetEscape::NEVER,
    partner_auto_reset: OnOff::ON,
    partner_drill: PartnerDrill::RETURN,
    partner_takeover: PartnerTakeover::WHOLE_DRILL,
    partner_stimulus: PartnerStimulus::MOVE_START,
    partner_reaction: Delay::D15,
    partner_reaction_preset: ReactionPreset::HUMAN,
    partner_hit_1_attack: PartnerMove::AUTO,
    partner_follow_through: PartnerFollowThrough::OFF,
    partner_grab_facing: PartnerGrabFacing::TOWARD,
    partner_hit_2_attack: PartnerStep::NONE,
    partner_hit_3_attack: PartnerStep::NONE,
    partner_hit_4_attack: PartnerStep::NONE,
    partner_hit_5_attack: PartnerStep::NONE,
    partner_after_last_hit: PartnerAfterLastHit::END_EXCHANGE,
    partner_hit_1_jump: PartnerJump::AUTO,
    partner_hit_2_jump: PartnerJump::AUTO,
    partner_hit_3_jump: PartnerJump::AUTO,
    partner_hit_4_jump: PartnerJump::AUTO,
    partner_hit_5_jump: PartnerJump::AUTO,
    partner_hit_1_ff: PartnerFastFall::AUTO,
    partner_hit_2_ff: PartnerFastFall::AUTO,
    partner_hit_3_ff: PartnerFastFall::AUTO,
    partner_hit_4_ff: PartnerFastFall::AUTO,
    partner_hit_5_ff: PartnerFastFall::AUTO,
    cpu_profile_assign: [0; MAX_CPU_SLOTS],
};

pub static DEFAULTS_MENU: RwLock<TrainingModpackMenu> = RwLock::new(BASE_MENU);
pub static MENU: RwLock<TrainingModpackMenu> = RwLock::new(BASE_MENU);

// --- Per-CPU Profile System ---

#[repr(C)]
// `default`: a saved profile from before a field existed still loads, and only that field takes its default.
#[derive(Clone, Copy, Serialize, Deserialize, Debug)]
#[serde(default)]
pub struct CpuProfile {
    // --- Mash Settings ---
    pub mash_state: Action,
    pub follow_up: Action,
    pub mash_triggers: MashTrigger,
    pub attack_angle: AttackAngle,
    pub throw_state: ThrowOption,
    pub throw_delay: MedDelay,
    pub pummel_delay: MedDelay,
    pub falling_aerials: BoolFlag,
    pub full_hop: BoolFlag,
    pub aerial_delay: Delay,
    pub fast_fall: BoolFlag,
    pub fast_fall_delay: Delay,
    pub oos_offset: Delay,
    pub reaction_time: Delay,
    // --- Override Settings ---
    pub ledge_neutral_override: Action,
    pub ledge_roll_override: Action,
    pub ledge_jump_override: Action,
    pub ledge_attack_override: Action,
    pub tech_action_override: Action,
    pub clatter_override: Action,
    pub tumble_override: Action,
    pub hitstun_override: Action,
    pub parry_override: Action,
    pub shieldstun_override: Action,
    pub footstool_override: Action,
    pub landing_override: Action,
    pub trump_override: Action,
    // --- Defensive Settings ---
    pub air_dodge_dir: Direction,
    pub di_state: Direction,
    pub sdi_state: Direction,
    pub sdi_strength: SdiFrequency,
    pub clatter_strength: ClatterFrequency,
    pub ledge_state: LedgeOption,
    pub ledge_delay: LongDelay,
    pub tech_state: TechFlags,
    pub miss_tech_state: MissTechFlags,
    pub shield_state: Shield,
    pub shield_tilt: Direction,
    pub crouch: OnOff,
    pub stale_dodges: OnOff,
    pub tech_hide: OnOff,
    pub buff_state: BuffOption,
    pub held_item: HeldItem,
    pub playback_mash: OnOff,
    // --- Save State (per-CPU) ---
    pub save_damage_cpu: SaveDamage,
    pub save_damage_limits_cpu: DamagePercent,
}

pub static BASE_PROFILE: CpuProfile = CpuProfile {
    mash_state: Action::empty(),
    follow_up: Action::empty(),
    mash_triggers: MashTrigger::default(),
    attack_angle: AttackAngle::empty(),
    throw_state: ThrowOption::NONE,
    throw_delay: MedDelay::empty(),
    pummel_delay: MedDelay::empty(),
    falling_aerials: BoolFlag::FALSE,
    full_hop: BoolFlag::TRUE,
    aerial_delay: Delay::empty(),
    fast_fall: BoolFlag::FALSE,
    fast_fall_delay: Delay::empty(),
    oos_offset: Delay::empty(),
    reaction_time: Delay::empty(),
    ledge_neutral_override: Action::empty(),
    ledge_roll_override: Action::empty(),
    ledge_jump_override: Action::empty(),
    ledge_attack_override: Action::empty(),
    tech_action_override: Action::empty(),
    clatter_override: Action::empty(),
    tumble_override: Action::empty(),
    hitstun_override: Action::empty(),
    parry_override: Action::empty(),
    shieldstun_override: Action::empty(),
    footstool_override: Action::empty(),
    landing_override: Action::empty(),
    trump_override: Action::empty(),
    air_dodge_dir: Direction::empty(),
    di_state: Direction::empty(),
    sdi_state: Direction::empty(),
    sdi_strength: SdiFrequency::NONE,
    clatter_strength: ClatterFrequency::NONE,
    ledge_state: LedgeOption::default(),
    ledge_delay: LongDelay::empty(),
    tech_state: TechFlags::all(),
    miss_tech_state: MissTechFlags::all(),
    shield_state: Shield::NONE,
    shield_tilt: Direction::empty(),
    crouch: OnOff::OFF,
    stale_dodges: OnOff::ON,
    tech_hide: OnOff::OFF,
    buff_state: BuffOption::empty(),
    held_item: HeldItem::NONE,
    playback_mash: OnOff::ON,
    save_damage_cpu: SaveDamage::DEFAULT,
    save_damage_limits_cpu: DamagePercent::default(),
};

impl Default for CpuProfile {
    fn default() -> Self {
        BASE_PROFILE
    }
}

pub static PROFILES: RwLock<[CpuProfile; MAX_PROFILES]> =
    RwLock::new([BASE_PROFILE; MAX_PROFILES]);
pub static DEFAULT_PROFILES: RwLock<[CpuProfile; MAX_PROFILES]> =
    RwLock::new([BASE_PROFILE; MAX_PROFILES]);

pub static CURRENT_CPU_ENTRY_ID: AtomicI32 = AtomicI32::new(1);

/// Per-entry profile cache. Updated once per fighter per frame via `refresh_current_profile()`.
/// Reads are cheap (single RwLock on a small struct) compared to the uncached path
/// which locks both MENU and PROFILES (two large-struct RwLocks) on every call.
static PROFILE_CACHE: [RwLock<CpuProfile>; 4] = [
    RwLock::new(BASE_PROFILE),
    RwLock::new(BASE_PROFILE),
    RwLock::new(BASE_PROFILE),
    RwLock::new(BASE_PROFILE),
];

/// Get the profile for a given CPU entry ID (1-3).
/// Always reads from PROFILES. Migration at load time ensures profiles
/// are populated from old MENU settings if needed.
pub fn get_cpu_profile(entry_id: i32) -> CpuProfile {
    if entry_id < 1 || entry_id > MAX_CPU_SLOTS as i32 {
        return read_with(&PROFILES, |p| p[0]);
    }
    let idx = read_with(&MENU, |m| m.cpu_profile_assign[(entry_id - 1) as usize]) as usize;
    if idx >= MAX_PROFILES {
        return read_with(&PROFILES, |p| p[0]);
    }
    read_with(&PROFILES, |p| p[idx])
}

/// Refresh the cached profile for the given entry ID.
/// Called once per fighter per frame from `once_per_frame_per_fighter`.
pub fn refresh_current_profile(entry_id: i32) {
    let profile = get_cpu_profile(entry_id);
    if entry_id >= 0 && (entry_id as usize) < 4 {
        assign(&PROFILE_CACHE[entry_id as usize], profile);
    }
}

/// Get the profile for the current CPU being processed this frame.
/// Reads from per-entry cache (one small RwLock) instead of recomputing
/// from MENU + PROFILES (two large RwLocks) on every call.
pub fn current_profile() -> CpuProfile {
    let entry_id = CURRENT_CPU_ENTRY_ID.load(Ordering::Relaxed);
    if entry_id >= 0 && (entry_id as usize) < 4 {
        return read(&PROFILE_CACHE[entry_id as usize]);
    }
    get_cpu_profile(entry_id)
}

/// Part of the current CPU's profile, such as `current_profile_with(|p| p.mash_state)`, without copying the
/// whole profile as `current_profile()` does. The hooks read single settings many times per fighter per frame.
pub fn current_profile_with<R>(f: impl FnOnce(&CpuProfile) -> R) -> R {
    let entry_id = CURRENT_CPU_ENTRY_ID.load(Ordering::Relaxed);
    if entry_id >= 0 && (entry_id as usize) < 4 {
        return read_with(&PROFILE_CACHE[entry_id as usize], f);
    }
    f(&get_cpu_profile(entry_id))
}

/// Part of one entry's profile, from the per-entry cache: for the hooks that know which fighter they're on.
pub fn profile_of_with<R>(entry_id: i32, f: impl FnOnce(&CpuProfile) -> R) -> R {
    if (0..4).contains(&entry_id) {
        return read_with(&PROFILE_CACHE[entry_id as usize], f);
    }
    f(&get_cpu_profile(entry_id))
}

/// Construct a CpuProfile from MENU fields (used for migration from old format).
pub fn profile_from_menu() -> CpuProfile {
    let m = read(&MENU);
    CpuProfile {
        mash_state: m.mash_state,
        follow_up: m.follow_up,
        mash_triggers: m.mash_triggers,
        attack_angle: m.attack_angle,
        throw_state: m.throw_state,
        throw_delay: m.throw_delay,
        pummel_delay: m.pummel_delay,
        falling_aerials: m.falling_aerials,
        full_hop: m.full_hop,
        aerial_delay: m.aerial_delay,
        fast_fall: m.fast_fall,
        fast_fall_delay: m.fast_fall_delay,
        oos_offset: m.oos_offset,
        reaction_time: m.reaction_time,
        ledge_neutral_override: m.ledge_neutral_override,
        ledge_roll_override: m.ledge_roll_override,
        ledge_jump_override: m.ledge_jump_override,
        ledge_attack_override: m.ledge_attack_override,
        tech_action_override: m.tech_action_override,
        clatter_override: m.clatter_override,
        tumble_override: m.tumble_override,
        hitstun_override: m.hitstun_override,
        parry_override: m.parry_override,
        shieldstun_override: m.shieldstun_override,
        footstool_override: m.footstool_override,
        landing_override: m.landing_override,
        trump_override: m.trump_override,
        air_dodge_dir: m.air_dodge_dir,
        di_state: m.di_state,
        sdi_state: m.sdi_state,
        sdi_strength: m.sdi_strength,
        clatter_strength: m.clatter_strength,
        ledge_state: m.ledge_state,
        ledge_delay: m.ledge_delay,
        tech_state: m.tech_state,
        miss_tech_state: m.miss_tech_state,
        shield_state: m.shield_state,
        shield_tilt: m.shield_tilt,
        crouch: m.crouch,
        stale_dodges: m.stale_dodges,
        tech_hide: m.tech_hide,
        buff_state: m.buff_state,
        held_item: HeldItem::NONE,
        playback_mash: m.playback_mash,
        save_damage_cpu: m.save_damage_cpu,
        save_damage_limits_cpu: m.save_damage_limits_cpu,
    }
}

/// Hit 1 of the Return Moves page (TAIGA-1-US-24): the Return Move row's help, for the first return of an exchange.
const HIT1_HELP: &str = "Hit 1 (Return): The partner's first return in an exchange (alone: every return, as before). X on a move: which hits (sweet spot, meteor).
Auto: an aerial that sends the opponent your way. Grab: X for its facing. Specials: from the ground; Zelda's are hers (X: which hit).";
/// Hits 2 to 5 of the Return Moves page (TAIGA-1-US-24).
const STEP_HELP: [&str; 4] = [
    "Hit 2 (Return): The partner's return after Hit 1 lands and you hit the opponent back to it. None: the sequence ends at Hit 1.
Any Return Move; X on a move: which of its hits, for this hit only. A miss ends the exchange: the next one starts at Hit 1.",
    "Hit 3 (Return): The return after Hit 2. None: the sequence ends at Hit 2. X on a move: which of its hits, for this hit only.",
    "Hit 4 (Return): The return after Hit 3. None: the sequence ends at Hit 3. X on a move: which of its hits, for this hit only.",
    "Hit 5 (Return): The return after Hit 4. None: the sequence ends at Hit 4. X on a move: which of its hits, for this hit only.",
];
/// Each hit's Jump and Fast Fall on the Return Moves page (TAIGA-1-US-39): (title, saved key, help), Hit 1 to Hit 5. They were the
/// Partner tab's Return Jump and Fast Fall, one setting for every return.
const HIT_JUMPS: [(&str, &str, &str); 5] = [
    ("Jump", "partner_hit_1_jump", "Hit 1 Jump: How the partner jumps for Hit 1. Auto: a full hop, or if none reaches, a short hop, a run first,
or a double jump. Full Hop, Short Hop, Double Jump: only that. Already in the air: Auto. Greyed: no jump for its move."),
    ("Jump", "partner_hit_2_jump", "Hit 2 Jump: How the partner jumps for Hit 2. Auto: a full hop, or if none reaches, a short hop, a run first,
or a double jump. Full Hop, Short Hop, Double Jump: only that. Already in the air: Auto. Greyed: no jump for its move."),
    ("Jump", "partner_hit_3_jump", "Hit 3 Jump: How the partner jumps for Hit 3. Auto: a full hop, or if none reaches, a short hop, a run first,
or a double jump. Full Hop, Short Hop, Double Jump: only that. Already in the air: Auto. Greyed: no jump for its move."),
    ("Jump", "partner_hit_4_jump", "Hit 4 Jump: How the partner jumps for Hit 4. Auto: a full hop, or if none reaches, a short hop, a run first,
or a double jump. Full Hop, Short Hop, Double Jump: only that. Already in the air: Auto. Greyed: no jump for its move."),
    ("Jump", "partner_hit_5_jump", "Hit 5 Jump: How the partner jumps for Hit 5. Auto: a full hop, or if none reaches, a short hop, a run first,
or a double jump. Full Hop, Short Hop, Double Jump: only that. Already in the air: Auto. Greyed: no jump for its move."),
];
const HIT_FAST_FALLS: [(&str, &str, &str); 5] = [
    ("Fast Fall", "partner_hit_1_ff", "Hit 1 Fast Fall: Whether the partner fast falls for Hit 1, with whichever jump Hit 1 Jump allows.
Auto: when that reaches the hit sooner or surer. Yes: whenever it can, else only when no fast fall reaches. No: never."),
    ("Fast Fall", "partner_hit_2_ff", "Hit 2 Fast Fall: Whether the partner fast falls for Hit 2, with whichever jump Hit 2 Jump allows.
Auto: when that reaches the hit sooner or surer. Yes: whenever it can, else only when no fast fall reaches. No: never."),
    ("Fast Fall", "partner_hit_3_ff", "Hit 3 Fast Fall: Whether the partner fast falls for Hit 3, with whichever jump Hit 3 Jump allows.
Auto: when that reaches the hit sooner or surer. Yes: whenever it can, else only when no fast fall reaches. No: never."),
    ("Fast Fall", "partner_hit_4_ff", "Hit 4 Fast Fall: Whether the partner fast falls for Hit 4, with whichever jump Hit 4 Jump allows.
Auto: when that reaches the hit sooner or surer. Yes: whenever it can, else only when no fast fall reaches. No: never."),
    ("Fast Fall", "partner_hit_5_ff", "Hit 5 Fast Fall: Whether the partner fast falls for Hit 5, with whichever jump Hit 5 Jump allows.
Auto: when that reaches the hit sooner or surer. Yes: whenever it can, else only when no fast fall reaches. No: never."),
];

pub unsafe fn create_app<'a>() -> App<'a> {
    let mut overall_menu = App::new();

    // ===== PROFILE TABS (per-CPU settings) =====

    // Mash Tab (profile)
    let mut mash_tab_submenus: Vec<SubMenu> = Vec::new();
    mash_tab_submenus.push(Action::to_submenu(
        "Mash Toggles",
        "mash_state",
        "Action to be performed as soon as possible",
        ToggleMultiple,
        true,
    ));
    mash_tab_submenus.push(Action::to_submenu(
        "Followup Toggles",
        "follow_up",
        "Actions to be performed after a Mash Option",
        ToggleMultiple,
        true,
    ));
    mash_tab_submenus.push(MashTrigger::to_submenu(
        "Mash Triggers",
        "mash_triggers",
        "Configure what causes the CPU to perform a Mash Option",
        ToggleMultiple,
        false,
    ));
    mash_tab_submenus.push(AttackAngle::to_submenu(
        "Attack Angle",
        "attack_angle",
        "For attacks that can be angled, such as some forward tilts",
        ToggleMultiple,
        true,
    ));
    mash_tab_submenus.push(ThrowOption::to_submenu(
        "Throw Options",
        "throw_state",
        "Throw to be performed when a grab is landed",
        ToggleMultiple,
        true,
    ));
    mash_tab_submenus.push(MedDelay::to_submenu(
        "Throw Delay",
        "throw_delay",
        "How many frames to delay the throw option",
        ToggleMultiple,
        true,
    ));
    mash_tab_submenus.push(MedDelay::to_submenu(
        "Pummel Delay",
        "pummel_delay",
        "How many frames after a grab to wait before starting to pummel",
        ToggleMultiple,
        true,
    ));
    mash_tab_submenus.push(BoolFlag::to_submenu(
        "Falling Aerials",
        "falling_aerials",
        "Should aerials be performed when rising or when falling",
        ToggleMultiple,
        true,
    ));
    mash_tab_submenus.push(BoolFlag::to_submenu(
        "Full Hop",
        "full_hop",
        "Should the CPU perform a full hop or a short hop when jumping",
        ToggleMultiple,
        true,
    ));
    mash_tab_submenus.push(Delay::to_submenu(
        "Aerial Delay",
        "aerial_delay",
        "How long to delay an aerial attack",
        ToggleMultiple,
        true,
    ));
    mash_tab_submenus.push(BoolFlag::to_submenu(
        "Fast Fall",
        "fast_fall",
        "Should the CPU fastfall during a jump",
        ToggleMultiple,
        true,
    ));
    mash_tab_submenus.push(Delay::to_submenu(
        "Fast Fall Delay",
        "fast_fall_delay",
        "How many frames the CPU should delay their fastfall",
        ToggleMultiple,
        true,
    ));
    mash_tab_submenus.push(Delay::to_submenu(
        "OoS Offset",
        "oos_offset",
        "How many times the CPU shield can be hit before performing a Mash option",
        ToggleMultiple,
        true,
    ));
    mash_tab_submenus.push(Delay::to_submenu(
        "Reaction Time",
        "reaction_time",
        "How many frames to delay before performing a Mash option out of shield",
        ToggleMultiple,
        true,
    ));
    let mash_tab = Tab {
        id: "mash",
        title: "Mash Settings",
        submenus: StatefulTable::with_items(NX_SUBMENU_ROWS, NX_SUBMENU_COLUMNS, mash_tab_submenus),
    };
    overall_menu.profile_tabs.push(mash_tab);

    // Override Tab (profile)
    let mut override_tab_submenus: Vec<SubMenu> = Vec::new();
    override_tab_submenus.push(Action::to_submenu(
        "Ledge Neutral Getup",
        "ledge_neutral_override",
        "Mash Actions to be performed after a Neutral Getup from ledge",
        ToggleMultiple,
        true,
    ));
    override_tab_submenus.push(Action::to_submenu(
        "Ledge Roll",
        "ledge_roll_override",
        "Mash Actions to be performed after a Roll Getup from ledge",
        ToggleMultiple,
        true,
    ));
    override_tab_submenus.push(Action::to_submenu(
        "Ledge Jump",
        "ledge_jump_override",
        "Mash Actions to be performed after a Jump Get up from ledge",
        ToggleMultiple,
        true,
    ));
    override_tab_submenus.push(Action::to_submenu(
        "Ledge Attack",
        "ledge_attack_override",
        "Mash Actions to be performed after a Getup Attack from ledge",
        ToggleMultiple,
        true,
    ));
    override_tab_submenus.push(Action::to_submenu(
        "Tech Action",
        "tech_action_override",
        "Mash Actions to be performed after any tech action",
        ToggleMultiple,
        true,
    ));
    override_tab_submenus.push(Action::to_submenu(
        "Clatter",
        "clatter_override",
        "Mash Actions to be performed after leaving a clatter situation (grab, bury, etc)",
        ToggleMultiple,
        true,
    ));
    override_tab_submenus.push(Action::to_submenu(
        "Tumble",
        "tumble_override",
        "Mash Actions to be performed after exiting a tumble state",
        ToggleMultiple,
        true,
    ));
    override_tab_submenus.push(Action::to_submenu(
        "Hitstun",
        "hitstun_override",
        "Mash Actions to be performed after exiting a hitstun state",
        ToggleMultiple,
        true,
    ));
    override_tab_submenus.push(Action::to_submenu(
        "Parry",
        "parry_override",
        "Mash Actions to be performed after a parry",
        ToggleMultiple,
        true,
    ));
    override_tab_submenus.push(Action::to_submenu(
        "Shieldstun",
        "shieldstun_override",
        "Mash Actions to be performed after exiting a shieldstun state",
        ToggleMultiple,
        true,
    ));
    override_tab_submenus.push(Action::to_submenu(
        "Footstool",
        "footstool_override",
        "Mash Actions to be performed after exiting a footstool state",
        ToggleMultiple,
        true,
    ));
    override_tab_submenus.push(Action::to_submenu(
        "Landing",
        "landing_override",
        "Mash Actions to be performed after landing on the ground",
        ToggleMultiple,
        true,
    ));
    override_tab_submenus.push(Action::to_submenu(
        "Ledge Trump",
        "trump_override",
        "Mash Actions to be performed after leaving a ledgetrump state",
        ToggleMultiple,
        true,
    ));
    let override_tab = Tab {
        id: "override",
        title: "Override Settings",
        submenus: StatefulTable::with_items(
            NX_SUBMENU_ROWS,
            NX_SUBMENU_COLUMNS,
            override_tab_submenus,
        ),
    };
    overall_menu.profile_tabs.push(override_tab);

    // Defensive Tab (profile)
    let mut defensive_tab_submenus: Vec<SubMenu> = Vec::new();
    defensive_tab_submenus.push(Direction::to_submenu(
        "Airdodge Direction",
        "air_dodge_dir",
        "Direction to angle airdodges",
        ToggleMultiple,
        true,
    ));
    defensive_tab_submenus.push(Direction::to_submenu(
        "DI Direction",
        "di_state",
        "Direction to angle the directional influence during hitlag",
        ToggleMultiple,
        true,
    ));
    defensive_tab_submenus.push(Direction::to_submenu(
        "SDI Direction",
        "sdi_state",
        "Direction to angle the smash directional influence during hitlag",
        ToggleMultiple,
        true,
    ));
    defensive_tab_submenus.push(SdiFrequency::to_submenu(
        "SDI Strength",
        "sdi_strength",
        "Relative strength of the smash directional influence inputs",
        ToggleSingle,
        false,
    ));
    defensive_tab_submenus.push(ClatterFrequency::to_submenu(
        "Clatter Strength",
        "clatter_strength",
        "Configure how rapidly the CPU will mash out of grabs, buries, etc.",
        ToggleSingle,
        false,
    ));
    defensive_tab_submenus.push(LedgeOption::to_submenu(
        "Ledge Options",
        "ledge_state",
        "Actions to be taken when on the ledge",
        ToggleMultiple,
        true,
    ));
    defensive_tab_submenus.push(LongDelay::to_submenu(
        "Ledge Delay",
        "ledge_delay",
        "How many frames to delay the ledge option",
        ToggleMultiple,
        true,
    ));
    defensive_tab_submenus.push(TechFlags::to_submenu(
        "Tech Options",
        "tech_state",
        "Actions to take when slammed into a hard surface",
        ToggleMultiple,
        true,
    ));
    defensive_tab_submenus.push(MissTechFlags::to_submenu(
        "Mistech Options",
        "miss_tech_state",
        "Actions to take after missing a tech",
        ToggleMultiple,
        true,
    ));
    defensive_tab_submenus.push(Shield::to_submenu(
        "Shield Toggles",
        "shield_state",
        "CPU Shield Behavior",
        ToggleSingle,
        false,
    ));
    defensive_tab_submenus.push(Direction::to_submenu(
        "Shield Tilt",
        "shield_tilt",
        "Direction to tilt the shield",
        ToggleSingle,
        false,
    ));
    defensive_tab_submenus.push(OnOff::to_submenu(
        "Crouch",
        "crouch",
        "Have the CPU crouch when on the ground",
        ToggleSingle,
        false,
    ));
    defensive_tab_submenus.push(OnOff::to_submenu("Dodge Staling", "stale_dodges", "Controls whether the CPU's dodges will worsen with repetitive use\n(Note: This can setting can cause combo behavior not possible in the original game)", ToggleSingle, false));
    defensive_tab_submenus.push(OnOff::to_submenu("Hide Tech Animations", "tech_hide", "Hides tech animations and effects after 7 frames to help with reacting to tech animation startup", ToggleSingle, false));
    defensive_tab_submenus.push(BuffOption::to_submenu(
        "Buff Options",
        "buff_state",
        "Buff(s) to be applied when loading a save state. Each player has their own: this works for a human P2 too.",
        ToggleMultiple,
        false,
    ));
    defensive_tab_submenus.push(HeldItem::to_submenu(
        "Held Item",
        "held_item",
        "One of the fighter's own items to hold when loading a save state, such as a banana, bomb or turnip. Works for a human P2 too. A CPU keeps holding it instead of throwing it, until it's knocked out of its hands.",
        ToggleSingle,
        false,
    ));
    defensive_tab_submenus.push(OnOff::to_submenu(
        "Playback Mash Interrupt",
        "playback_mash",
        "End input playback when a mash trigger occurs",
        ToggleSingle,
        false,
    ));
    defensive_tab_submenus.push(SaveDamage::to_submenu(
        "Save Dmg (CPU)",
        "save_damage_cpu",
        "Should save states retain CPU damage",
        ToggleSingle,
        false,
    ));
    defensive_tab_submenus.push(DamagePercent::to_submenu(
        "Dmg Range (CPU)",
        "save_damage_limits_cpu",
        "Limits on Random Damage to apply to the CPU when loading a save state",
        Slider,
        false,
    ));
    let defensive_tab = Tab {
        id: "defensive",
        title: "Defensive Settings",
        submenus: StatefulTable::with_items(
            NX_SUBMENU_ROWS,
            NX_SUBMENU_COLUMNS,
            defensive_tab_submenus,
        ),
    };
    overall_menu.profile_tabs.push(defensive_tab);

    // Ensure profile tabs have first tab selected
    if overall_menu.profile_tabs.state.selected().is_none() {
        overall_menu.profile_tabs.state.select(Some(0));
    }

    // ===== ROOT TABS (global settings) =====

    // Input Recording Tab
    let mut input_recording_tab_submenus: Vec<SubMenu> = Vec::new();
    input_recording_tab_submenus.push(RecordSlot::to_submenu(
        "Recording Slot",
        "recording_slot",
        "Choose which slot to record into",
        ToggleSingle,
        false,
    ));
    input_recording_tab_submenus.push(RecordingCpu::to_submenu(
        "Recording CPU",
        "recording_cpu",
        "Which CPU to record on, and which plays button and save state playback.\nFirst CPU: the lowest player who is a CPU. Also used if the chosen player isn't a CPU in this match.\nA CPU option's playback plays on that CPU.",
        ToggleSingle,
        false,
    ));
    input_recording_tab_submenus.push(RecordTrigger::to_submenu(
        "Recording Trigger",
        "record_trigger",
        "Whether to begin recording via button combination or upon loading a Save State",
        ToggleSingle,
        false,
    ));
    input_recording_tab_submenus.push(RecordingDuration::to_submenu(
        "Recording Duration",
        "recording_duration",
        "How long an input recording should last in frames",
        ToggleSingle,
        false,
    ));
    input_recording_tab_submenus.push(OnOff::to_submenu(
        "Recording Crop",
        "recording_crop",
        "Remove neutral input frames at the end of your recording",
        ToggleSingle,
        false,
    ));
    input_recording_tab_submenus.push(PlaybackSlot::to_submenu(
        "Playback Button Slots",
        "playback_button_slots",
        "Choose which slots to playback input recording upon pressing button combination",
        ToggleMultiple,
        true,
    ));
    input_recording_tab_submenus.push(HitstunPlayback::to_submenu(
        "Playback Hitstun Timing",
        "hitstun_playback",
        "When to begin playing back inputs when a hitstun mash trigger occurs",
        ToggleSingle,
        false,
    ));
    input_recording_tab_submenus.push(PlaybackSlot::to_submenu(
        "Save State Playback",
        "save_state_playback",
        "Choose which slots to playback input recording upon loading a save state",
        ToggleMultiple,
        true,
    ));
    input_recording_tab_submenus.push(OnOff::to_submenu(
        "Playback Loop",
        "playback_loop",
        "Repeat triggered input playbacks indefinitely",
        ToggleSingle,
        false,
    ));
    let input_tab = Tab {
        id: "input",
        title: "Input Recording",
        submenus: StatefulTable::with_items(
            NX_SUBMENU_ROWS,
            NX_SUBMENU_COLUMNS,
            input_recording_tab_submenus,
        ),
    };
    overall_menu.tabs.push(input_tab);

    // Button Tab
    let mut button_tab_submenus: Vec<SubMenu> = Vec::new();
    button_tab_submenus.push(OnOff::to_submenu("Menu Open Start Press", "menu_open_start_press", "Hold start or press minus to open the mod menu. To open the original menu, press start.\nThe default menu open option is always available as Hold DPad Up + Press B.", ToggleSingle, false));
    button_tab_submenus.push(ButtonConfig::to_submenu(
        "Save State Save",
        "save_state_save",
        "Hold any one button and press the others to trigger",
        ToggleMultiple,
        false,
    ));
    button_tab_submenus.push(ButtonConfig::to_submenu(
        "Save State Load",
        "save_state_load",
        "Hold any one button and press the others to trigger",
        ToggleMultiple,
        false,
    ));
    button_tab_submenus.push(ButtonConfig::to_submenu(
        "Input Record",
        "input_record",
        "Hold any one button and press the others to trigger",
        ToggleMultiple,
        false,
    ));
    button_tab_submenus.push(ButtonConfig::to_submenu(
        "Input Playback",
        "input_playback",
        "Hold any one button and press the others to trigger",
        ToggleMultiple,
        false,
    ));
    button_tab_submenus.push(ButtonConfig::to_submenu(
        "Arrange Fighters",
        "arrange_fighters",
        "Hold any one button and press the others to place fighters with one controller.\nL / R: pick a fighter. Stick: move it. Y: turn it around. A: drop them and leave.",
        ToggleMultiple,
        false,
    ));
    let button_tab = Tab {
        id: "button",
        title: "Button Config",
        submenus: StatefulTable::with_items(
            NX_SUBMENU_ROWS,
            NX_SUBMENU_COLUMNS,
            button_tab_submenus,
        ),
    };
    overall_menu.tabs.push(button_tab);

    // Save State Tab
    let mut save_state_tab_submenus: Vec<SubMenu> = Vec::new();
    save_state_tab_submenus.push(SaveStateMirroring::to_submenu(
        "Mirroring",
        "save_state_mirroring",
        "Flips save states in the left-right direction across the stage center",
        ToggleSingle,
        false,
    ));
    save_state_tab_submenus.push(OnOff::to_submenu(
        "Auto Save States",
        "save_state_autoload",
        "Load save state when any fighter dies",
        ToggleSingle,
        false,
    ));
    save_state_tab_submenus.push(SaveDamage::to_submenu(
        "Save Dmg (Player)",
        "save_damage_player",
        "Should save states retain player damage",
        ToggleSingle,
        false,
    ));
    save_state_tab_submenus.push(DamagePercent::to_submenu(
        "Dmg Range (Player)",
        "save_damage_limits_player",
        "Limits on random damage to apply to the player when loading a save state",
        Slider,
        false,
    ));
    save_state_tab_submenus.push(OnOff::to_submenu(
        "Enable Save States",
        "save_state_enable",
        "Enable save states! Save a state with Shield+Down Taunt, load it with Shield+Up Taunt.",
        ToggleSingle,
        false,
    ));
    save_state_tab_submenus.push(SaveStateSlot::to_submenu(
        "Save State Slot",
        "save_state_slot",
        "Save and load states from different slots.",
        ToggleSingle,
        false,
    ));
    save_state_tab_submenus.push(SaveStateSlot::to_submenu(
        "Randomize Slots",
        "randomize_slots",
        "Slots to randomize when loading save state.",
        ToggleMultiple,
        true,
    ));
    save_state_tab_submenus.push(CharacterItem::to_submenu(
        "Character Item",
        "character_item",
        "The item to give to the player's fighter when loading a save state",
        ToggleSingle,
        false,
    ));
    let save_state_tab = Tab {
        id: "save_state",
        title: "Save States",
        submenus: StatefulTable::with_items(
            NX_SUBMENU_ROWS,
            NX_SUBMENU_COLUMNS,
            save_state_tab_submenus,
        ),
    };
    overall_menu.tabs.push(save_state_tab);

    // Miscellaneous Tab
    let mut misc_tab_submenus: Vec<SubMenu> = Vec::new();
    misc_tab_submenus.push(OnOff::to_submenu("Frame Advantage", "frame_advantage", "Display the time difference between when the player is actionable and the CPU is actionable\nNote that the CPU must not be mashing any options.", ToggleSingle, false));
    misc_tab_submenus.push(OnOff::to_submenu(
        "Hitbox Visualization",
        "hitbox_vis",
        "Display a visual representation for active hitboxes (hides other visual effects)",
        ToggleSingle,
        false,
    ));
    misc_tab_submenus.push(Delay::to_submenu(
        "Input Delay",
        "input_delay",
        "Frames to delay player inputs by",
        ToggleSingle,
        false,
    ));
    misc_tab_submenus.push(OnOff::to_submenu(
        "Stage Hazards",
        "stage_hazards",
        "Turn stage hazards on/off",
        ToggleSingle,
        false,
    ));
    misc_tab_submenus.push(OnOff::to_submenu(
        "HUD",
        "hud",
        "Show/hide elements of the UI",
        ToggleSingle,
        false,
    ));
    misc_tab_submenus.push(UpdatePolicy::to_submenu(
        "Auto-Update",
        "update_policy",
        "At launch, offer newer Doubles Training Modpack releases: Stable, or Beta to include pre-releases. (Console release builds only!)",
        ToggleSingle,
        false,
    ));
    misc_tab_submenus.push(OnOff::to_submenu(
        "L+R+A Reset",
        "lra_reset",
        "Reset Training Room when pressing L+R+A",
        ToggleSingle,
        false,
    ));
    let misc_tab = Tab {
        id: "misc",
        title: "Misc Settings",
        submenus: StatefulTable::with_items(NX_SUBMENU_ROWS, NX_SUBMENU_COLUMNS, misc_tab_submenus),
    };
    overall_menu.tabs.push(misc_tab);

    // Doubles Tab
    let mut doubles_tab_submenus: Vec<SubMenu> = Vec::new();
    doubles_tab_submenus.push(OnOff::to_submenu(
        "Team Outlines",
        "team_outlines",
        "Show team-colored outlines on fighters in team mode.\nOutline colors match each fighter's assigned team color.",
        ToggleSingle,
        false,
    ));
    doubles_tab_submenus.push(OnOff::to_submenu(
        "Team Attack",
        "team_attack",
        "Teammates can hit each other in team mode, as in competitive doubles.\nOff: attacks pass through teammates.",
        ToggleSingle,
        false,
    ));
    // Arena practice CPU fighters (TAIGA-1-US-183): CPU 1 then CPU 2, each four fighter rows (row D, the DLC fighters, since
    // TAIGA-1-US-189) and a costume row.
    for (cpu, ids) in [
        ("CPU 1", ["arena_cpu1_fighter_a", "arena_cpu1_fighter_b", "arena_cpu1_fighter_c", "arena_cpu1_fighter_d", "arena_cpu1_costume"]),
        ("CPU 2", ["arena_cpu2_fighter_a", "arena_cpu2_fighter_b", "arena_cpu2_fighter_c", "arena_cpu2_fighter_d", "arena_cpu2_costume"]),
    ] {
        let titles: &'static [&'static str; 5] = if cpu == "CPU 1" {
            &["CPU 1 Fighter (Mario-Marth)", "CPU 1 Fighter (Lucina-Villager)", "CPU 1 Fighter (Mega Man-Incineroar)",
              "CPU 1 Fighter (Piranha Plant-Sora)", "CPU 1 Costume"]
        } else {
            &["CPU 2 Fighter (Mario-Marth)", "CPU 2 Fighter (Lucina-Villager)", "CPU 2 Fighter (Mega Man-Incineroar)",
              "CPU 2 Fighter (Piranha Plant-Sora)", "CPU 2 Costume"]
        };
        let help = "Arena practice: this CPU's fighter from the next match on. Four rows (A-Z by the select screen): a choice in one clears the others.
Same as P1: P1's fighter. DLC fighters: only ones this console owns can be chosen here; the other console loads them either way.
Not offered: Pokemon Trainer and the Miis.";
        doubles_tab_submenus.push(ArenaFighterA::to_submenu(titles[0], ids[0], help, ToggleSingle, false));
        doubles_tab_submenus.push(ArenaFighterB::to_submenu(titles[1], ids[1], help, ToggleSingle, false));
        doubles_tab_submenus.push(ArenaFighterC::to_submenu(titles[2], ids[2], help, ToggleSingle, false));
        doubles_tab_submenus.push(ArenaFighterD::to_submenu(titles[3], ids[3], help, ToggleSingle, false));
        doubles_tab_submenus.push(ArenaCostume::to_submenu(
            titles[4],
            ids[4],
            "Arena practice: this CPU's costume (1 to 8) from the next match on.",
            ToggleSingle,
            false,
        ));
    }
    let doubles_tab = Tab {
        id: "doubles",
        title: "Doubles Settings",
        submenus: StatefulTable::with_items(
            NX_SUBMENU_ROWS,
            NX_SUBMENU_COLUMNS,
            doubles_tab_submenus,
        ),
    };
    overall_menu.tabs.push(doubles_tab);

    // Partner Tab. Since TAIGA-1-US-50 (2026-11-28, the user's audit, story #55): six buttons, each showing its value
    // (training_mod_tui::button_text): Partner, Drill, Return Moves, Reaction, Grab & Throw, Reps. The rows set once and rarely
    // changed live on the group pages.
    let mut partner_tab_submenus: Vec<SubMenu> = Vec::new();
    partner_tab_submenus.push(PartnerFighter::to_submenu(
        "Partner",
        "partner_slot",
        "Partner: Which CPU on your team the mod plays. Auto: the one CPU on your team (pick P2 to P4 with two).\nOff: the mod leaves the CPUs alone. Needs Team Training; Save State style also needs a save state saved.",
        ToggleSingle,
        false,
    ));
    partner_tab_submenus.push(PartnerDrill::to_submenu(
        "Drill",
        "partner_drill",
        "Drill: Return: hit the opponent toward the partner and it hits it back to you (Return Moves).\nFeed: each rep starts with it grabbing and throwing to you. Then Return: it returns your followup. Feed Only: no returns.",
        ToggleSingle,
        false,
    ));
    // Grab & Throw: one button on the Partner tab opening a page of the grab's settings (TAIGA-1-US-14). Its rows keep their keys.
    // Since TAIGA-1-US-50: Grab on Reset's tick went into the Drill, and Line Up (Positioning's Throw Side) came in.
    let mut grab_throw_submenus: Vec<SubMenu> = Vec::new();
    // Named Throw Direction since TAIGA-1-US-46 (the user: "to make it more intuitive to what it does"); the key is kept, so saved
    // settings keep their choice. Grab returns (a Grab in the Return Moves) use it too.
    grab_throw_submenus.push(PartnerThrow::to_submenu(
        "Throw Direction",
        "partner_throws",
        "Throw Direction: Which throw the partner uses, on the feed and when a Grab is its return. Several: one at random\neach rep. Smart: forward or back, whichever goes toward you at that moment.",
        ToggleMultiple,
        false,
    ));
    grab_throw_submenus.push(PartnerPummels::to_submenu(
        "Pummels",
        "partner_pummels",
        "Pummels (Feed): How many times the partner pummels before throwing. Several: one at random each rep.",
        ToggleMultiple,
        false,
    ));
    grab_throw_submenus.push(TargetEscape::to_submenu(
        "Throw Escape",
        "partner_target_escape",
        "Throw Escape (Feed): Never: the opponent holds still until thrown, and the grab can't run out.\nUse Profile: it acts on its own settings, and can escape.",
        ToggleSingle,
        false,
    ));
    grab_throw_submenus.push(PartnerLineUp::to_submenu(
        "Line Up",
        "partner_line_up",
        "Line Up (Feed): Throw Toward You: the partner and opponent are placed so a forward or back throw goes your way.\nAs Saved: where your save state has them.",
        ToggleSingle,
        false,
    ));
    overall_menu.groups.insert(
        training_mod_tui::GRAB_THROW_GROUP,
        Tab {
            id: training_mod_tui::GRAB_THROW_GROUP,
            title: "Grab & Throw",
            submenus: StatefulTable::with_items(NX_SUBMENU_ROWS, NX_SUBMENU_COLUMNS, grab_throw_submenus),
        },
    );
    // Reaction (TAIGA-1-US-50): Reaction Stimulus and Reaction Frames, one page, with presets.
    let mut reaction_submenus: Vec<SubMenu> = Vec::new();
    reaction_submenus.push(ReactionPreset::to_submenu(
        "Preset",
        "partner_reaction_preset",
        "Preset: Instant: 0 frames after contact. Human: 15 frames after your move starts. Slow: 25 frames after it starts.\nCustom: Reacts To and After as you set them (changing either picks Custom).",
        ToggleSingle,
        false,
    ));
    reaction_submenus.push(PartnerStimulus::to_submenu(
        "Reacts To",
        "partner_stimulus",
        "Reacts To (Return): What the partner reacts to. Move Start: your attack begins. First Hitbox: it's out.\nContact: it hits the opponent. Several: one at random each return.",
        ToggleMultiple,
        false,
    ));
    reaction_submenus.push(Delay::to_submenu(
        "After",
        "partner_reaction",
        "After (Return): How many frames after that the partner may first move. Several: one at random each return.",
        ToggleMultiple,
        false,
    ));
    overall_menu.groups.insert(
        training_mod_tui::REACTION_GROUP,
        Tab {
            id: training_mod_tui::REACTION_GROUP,
            title: "Reaction",
            submenus: StatefulTable::with_items(NX_SUBMENU_ROWS, NX_SUBMENU_COLUMNS, reaction_submenus),
        },
    );
    // Reps (TAIGA-1-US-50): how reps run. Takeover by purpose (Style), Auto Reset, Positioning's Free Random, Follow-through.
    let mut reps_submenus: Vec<SubMenu> = Vec::new();
    reps_submenus.push(PartnerTakeover::to_submenu(
        "Style",
        "partner_takeover",
        "Style: Save State: every rep loads your save state, and the mod plays the partner the whole time (repeatable drills).\nLive: it plays as a normal CPU, and the mod steps in only when you hit the opponent (best with the CPU on Stop).",
        ToggleSingle,
        false,
    ));
    reps_submenus.push(OnOff::to_submenu(
        "Auto Reset",
        "partner_auto_reset",
        "Auto Reset: On: your save state loads again when the exchange is over, in either Style.\nOff: it waits for your Load State.",
        ToggleSingle,
        false,
    ));
    reps_submenus.push(PartnerStartPosition::to_submenu(
        "Start Position",
        "partner_start_position",
        "Start Position: As Saved: each rep starts where your save state has the fighters.\nRandom: the partner starts a little to either side (on the feed, the pair moves and may swap sides).",
        ToggleSingle,
        false,
    ));
    reps_submenus.push(PartnerFollowThrough::to_submenu(
        "Strings",
        "partner_follow_through",
        "Strings (Return): On: the partner presses again for a move's follow-up: Jab is its whole string (Captain Falcon's\njab 1, 2, 3), and Sora's air strings are whole. Off: first parts only, and Jab can't be a return.",
        ToggleSingle,
        false,
    ));
    overall_menu.groups.insert(
        training_mod_tui::REPS_GROUP,
        Tab {
            id: training_mod_tui::REPS_GROUP,
            title: "Reps",
            submenus: StatefulTable::with_items(NX_SUBMENU_ROWS, NX_SUBMENU_COLUMNS, reps_submenus),
        },
    );
    // Return Moves (TAIGA-1-US-24): the Return Move row became Hit 1 of a page of up to five hits, played in order within one exchange.
    // Hit 1 keeps the Return Move row's key, choices and help; Hits 2 to 5 and After Last Hit are new keys.
    // Since TAIGA-1-US-39 (2026-11-28) the page has one line per hit, read left to right: its move, its Jump, its Fast Fall
    // (`RETURN_MOVES_COLUMNS`), then After Last Hit on a line of its own.
    let mut return_moves_submenus: Vec<SubMenu> = Vec::new();
    return_moves_submenus.push(PartnerMove::to_submenu(
        "Hit 1",
        "partner_hit_1_attack",
        HIT1_HELP,
        ToggleSingle,
        false,
    ));
    for (i, (title, id)) in [("Hit 2", "partner_hit_2_attack"), ("Hit 3", "partner_hit_3_attack"), ("Hit 4", "partner_hit_4_attack"), ("Hit 5", "partner_hit_5_attack")]
        .into_iter()
        .enumerate()
    {
        let (jt, jid, jhelp) = HIT_JUMPS[i];
        let (ft, fid, fhelp) = HIT_FAST_FALLS[i];
        return_moves_submenus.push(PartnerJump::to_submenu(jt, jid, jhelp, ToggleSingle, false));
        return_moves_submenus.push(PartnerFastFall::to_submenu(ft, fid, fhelp, ToggleSingle, false));
        return_moves_submenus.push(PartnerStep::to_submenu(
            title,
            id,
            STEP_HELP[i],
            ToggleSingle,
            false,
        ));
    }
    let (jt, jid, jhelp) = HIT_JUMPS[4];
    let (ft, fid, fhelp) = HIT_FAST_FALLS[4];
    return_moves_submenus.push(PartnerJump::to_submenu(jt, jid, jhelp, ToggleSingle, false));
    return_moves_submenus.push(PartnerFastFall::to_submenu(ft, fid, fhelp, ToggleSingle, false));
    return_moves_submenus.push(PartnerAfterLastHit::to_submenu(
        "After Last Hit",
        "partner_after_last_hit",
        "After Last Hit (Return): What the partner does once the hits above run out and you keep the exchange going.
End Exchange: the exchange ends, as with one Return Move (Auto Reset, Load State, or At The Hit's next pass starts at Hit 1).
Repeat Last: it keeps returning with the last hit. Auto: Auto's choices. Loop: back to Hit 1 (the last hit must set it up).",
        ToggleSingle,
        false,
    ));
    partner_tab_submenus.push(SubMenu {
        title: "Return Moves",
        id: training_mod_tui::RETURN_MOVES_GROUP,
        help_text: "Return Moves (Return): What the partner hits with, hit by hit, and how it jumps and fast falls for each: Hit 1 to
Hit 5 are its returns in one exchange. Hit 1 alone is the old Return Move. A miss ends the exchange. A: open. B there: back.",
        submenu_type: ToggleSingle,
        toggles: StatefulTable::with_items(NX_SUBMENU_ROWS, NX_SUBMENU_COLUMNS, Vec::new()),
        slider: None,
    });
    overall_menu.groups.insert(
        training_mod_tui::RETURN_MOVES_GROUP,
        Tab {
            id: training_mod_tui::RETURN_MOVES_GROUP,
            title: "Return Moves",
            submenus: StatefulTable::with_items(NX_SUBMENU_ROWS, training_mod_tui::RETURN_MOVES_COLUMNS, return_moves_submenus),
        },
    );
    // The other three pages' buttons, after Return Moves (TAIGA-1-US-50): Reaction, Grab & Throw, Reps.
    for (title, id, help) in [
        ("Reaction", training_mod_tui::REACTION_GROUP,
         "Reaction (Return): When the partner may first move: what it reacts to, and how many frames after.\nPresets for the common cases. A: open. B there: back."),
        ("Grab & Throw", training_mod_tui::GRAB_THROW_GROUP,
         "Grab & Throw: Throw Direction (the feed and Grab returns), then the feed's Pummels, Throw Escape and Line Up.\nA: open. B there: back."),
        ("Reps", training_mod_tui::REPS_GROUP,
         "Reps: How reps run: Style (Save State or Live), Auto Reset, Start Position and Strings. Set once, rarely changed.\nA: open. B there: back."),
    ] {
        partner_tab_submenus.push(SubMenu {
            title,
            id,
            help_text: help,
            submenu_type: ToggleSingle,
            toggles: StatefulTable::with_items(NX_SUBMENU_ROWS, NX_SUBMENU_COLUMNS, Vec::new()),
            slider: None,
        });
    }
    let partner_tab = Tab {
        id: "partner",
        title: "Partner",
        submenus: StatefulTable::with_items(
            NX_SUBMENU_ROWS,
            NX_SUBMENU_COLUMNS,
            partner_tab_submenus,
        ),
    };
    overall_menu.tabs.push(partner_tab);

    // Ensure root tabs have first tab selected
    if overall_menu.tabs.get_selected().is_none() {
        overall_menu.tabs.state.select(Some(0));
    }

    overall_menu
}

#[cfg(test)]
mod hit_movement_tests {
    use super::*;

    /// TAIGA-1-US-39: the Return Moves page is one line per hit (move, Jump, Fast Fall), After Last Hit last; the Partner tab no
    /// longer has Return Jump or Fast Fall; every new row's key is a field of the saved menu.
    #[test]
    fn return_moves_page_has_a_line_per_hit() {
        let app = unsafe { create_app() };
        let page = &app.groups[training_mod_tui::RETURN_MOVES_GROUP];
        for i in 0..5 {
            assert_eq!(page.submenus.get(i, 0).unwrap().id, training_mod_tui::RETURN_STEP_ROWS[i]);
            assert_eq!(page.submenus.get(i, 1).unwrap().id, training_mod_tui::HIT_JUMP_ROWS[i]);
            assert_eq!(page.submenus.get(i, 2).unwrap().id, training_mod_tui::HIT_FAST_FALL_ROWS[i]);
            assert_eq!(page.submenus.get(i, 1).unwrap().toggles.iter().count(), 4);
            assert_eq!(page.submenus.get(i, 2).unwrap().toggles.iter().count(), 3);
        }
        assert_eq!(page.submenus.get(5, 0).unwrap().id, "partner_after_last_hit");
        let partner = app.tabs.iter().find(|t| t.id == "partner").unwrap();
        assert!(partner.submenus.iter().all(|s| s.id != "partner_jump" && s.id != "partner_ff_use"));
        let saved = serde_json::to_value(BASE_MENU).unwrap();
        for key in training_mod_tui::HIT_JUMP_ROWS.iter().chain(training_mod_tui::HIT_FAST_FALL_ROWS.iter()) {
            assert!(saved.get(*key).is_some(), "{key} is a menu field");
        }
        assert!(saved.get("partner_jump").is_none() && saved.get("partner_ff_use").is_none());
    }
}
