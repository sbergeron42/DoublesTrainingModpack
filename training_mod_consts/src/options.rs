use crate::TOGGLE_MAX;
use byteflags::*;
use core::f64::consts::PI;

#[cfg(feature = "smash")]
use smash::lib::lua_const::*;
use training_mod_tui::{
    StatefulSlider, StatefulTable, SubMenu, SubMenuType, Toggle, NX_SUBMENU_COLUMNS,
    NX_SUBMENU_ROWS,
};

pub trait SubMenuTrait {
    fn to_submenu<'a>(
        title: &'a str,
        id: &'a str,
        help_text: &'a str,
        submenu_type: SubMenuType,
        allow_weights: bool,
    ) -> SubMenu<'a>;
}

#[macro_export]
macro_rules! impl_submenutrait {
    ($e:ty) => {
        impl SubMenuTrait for $e {
            fn to_submenu<'a>(
                title: &'a str,
                id: &'a str,
                help_text: &'a str,
                submenu_type: SubMenuType,
                allow_weights: bool,
            ) -> SubMenu<'a> {
                match submenu_type {
                    SubMenuType::ToggleSingle => {
                        let value = 0;
                        let max = 1;
                        let toggles_vec: Vec<Toggle> = Self::ALL_NAMES
                            .iter()
                            .map(|title| Toggle { title, value, max })
                            .collect();
                        SubMenu {
                            hidden_tail: 0,
                            title: title,
                            id: id,
                            help_text: help_text,
                            submenu_type: submenu_type,
                            toggles: StatefulTable::with_items(
                                NX_SUBMENU_ROWS,
                                NX_SUBMENU_COLUMNS,
                                toggles_vec,
                            ),
                            slider: None,
                        }
                    }
                    SubMenuType::ToggleMultiple => {
                        let value = 0;
                        let max = if allow_weights { TOGGLE_MAX } else { 1 };
                        let toggles_vec: Vec<Toggle> = Self::ALL_NAMES
                            .iter()
                            .map(|title| Toggle { title, value, max })
                            .collect();
                        SubMenu {
                            hidden_tail: 0,
                            title: title,
                            id: id,
                            help_text: help_text,
                            submenu_type: submenu_type,
                            toggles: StatefulTable::with_items(
                                NX_SUBMENU_ROWS,
                                NX_SUBMENU_COLUMNS,
                                toggles_vec,
                            ),
                            slider: None,
                        }
                    }
                    SubMenuType::Slider => {
                        let slider = StatefulSlider {
                            lower: 0,
                            upper: 150,
                            ..StatefulSlider::new()
                        };
                        SubMenu {
                            hidden_tail: 0,
                            title: title,
                            id: id,
                            help_text: help_text,
                            submenu_type: submenu_type,
                            toggles: StatefulTable::with_items(
                                NX_SUBMENU_ROWS,
                                NX_SUBMENU_COLUMNS,
                                Vec::new(),
                            ),
                            slider: Some(slider),
                        }
                    }
                }
            }
        }
    };
}

pub fn get_random_int(_max: i32) -> i32 {
    #[cfg(feature = "smash")]
    unsafe {
        smash::app::sv_math::rand(smash::hash40("fighter"), _max)
    }

    #[cfg(not(feature = "smash"))]
    0
}

/// Generate a random float between _min and _max.
/// Note that (_min <= _max) is not enforced.
pub fn get_random_float(_min: f32, _max: f32) -> f32 {
    #[cfg(feature = "smash")]
    unsafe {
        _min + smash::app::sv_math::randf(smash::hash40("fighter"), _max - _min)
    }

    #[cfg(not(feature = "smash"))]
    _min
}

pub fn random_option<T>(arg: &[T]) -> &T {
    &arg[get_random_int(arg.len() as i32) as usize]
}

// DI
/*
 0, 0.785398, 1.570796, 2.356194, -3.14159, -2.356194,  -1.570796, -0.785398
 0, pi/4,     pi/2,     3pi/4,    pi,       5pi/4,      3pi/2,     7pi/4
*/

// DI / Left stick
byteflags! {
    pub struct Direction {
        pub OUT = "Out",
        pub UP_OUT = "Up Out",
        pub UP = "Up",
        pub UP_IN = "Up In",
        pub IN = "In",
        pub DOWN_IN = "Down In",
        pub DOWN = "Down",
        pub DOWN_OUT = "Down Out",
        pub NEUTRAL = "Neutral",
        pub LEFT = "Left",
        pub RIGHT = "Right",
    }
}

impl_submenutrait!(Direction);

impl Direction {
    pub fn into_angle(self) -> Option<f64> {
        let index = self.into_index();

        if index == 0.0 {
            None
        } else {
            Some((index - 1.0) * PI / 4.0)
        }
    }
    fn into_index(self) -> f64 {
        if self == Direction::empty() {
            return 0.0;
        };
        match self {
            Direction::OUT => 1.0,
            Direction::UP_OUT => 2.0,
            Direction::UP => 3.0,
            Direction::UP_IN => 4.0,
            Direction::IN => 5.0,
            Direction::DOWN_IN => 6.0,
            Direction::DOWN => 7.0,
            Direction::DOWN_OUT => 8.0,
            Direction::NEUTRAL => 0.0,
            Direction::LEFT => 5.0,
            Direction::RIGHT => 1.0,
            _ => panic!("Invalid value in Direction::into_index: {}", self),
        }
    }
}

// Ledge Option
byteflags! {
    pub struct LedgeOption
    {
        pub NEUTRAL = "Neutral Getup",
        pub ROLL = "Roll",
        pub JUMP = "Jump",
        pub ATTACK = "Getup Attack",
        pub WAIT = "Wait",
        pub PLAYBACK_1 = "Playback Slot 1",
        pub PLAYBACK_2 = "Playback Slot 2",
        pub PLAYBACK_3 = "Playback Slot 3",
        pub PLAYBACK_4 = "Playback Slot 4",
        pub PLAYBACK_5 = "Playback Slot 5",
    }
}

impl_submenutrait!(LedgeOption);

impl LedgeOption {
    pub fn into_status(self) -> Option<i32> {
        #[cfg(feature = "smash")]
        {
            Some(match self {
                LedgeOption::NEUTRAL => *FIGHTER_STATUS_KIND_CLIFF_CLIMB,
                LedgeOption::ROLL => *FIGHTER_STATUS_KIND_CLIFF_ESCAPE,
                LedgeOption::JUMP => *FIGHTER_STATUS_KIND_CLIFF_JUMP1,
                LedgeOption::ATTACK => *FIGHTER_STATUS_KIND_CLIFF_ATTACK,
                LedgeOption::WAIT => *FIGHTER_STATUS_KIND_CLIFF_WAIT,
                LedgeOption::PLAYBACK_1
                | LedgeOption::PLAYBACK_2
                | LedgeOption::PLAYBACK_3
                | LedgeOption::PLAYBACK_4
                | LedgeOption::PLAYBACK_5 => *FIGHTER_STATUS_KIND_NONE,
                _ => return None,
            })
        }

        #[cfg(not(feature = "smash"))]
        None
    }

    pub fn is_playback(self) -> bool {
        match self {
            LedgeOption::PLAYBACK_1
            | LedgeOption::PLAYBACK_2
            | LedgeOption::PLAYBACK_3
            | LedgeOption::PLAYBACK_4
            | LedgeOption::PLAYBACK_5 => true,
            _ => false,
        }
    }

    pub fn playback_slot(self) -> Option<usize> {
        Some(match self {
            LedgeOption::PLAYBACK_1 => 0,
            LedgeOption::PLAYBACK_2 => 1,
            LedgeOption::PLAYBACK_3 => 2,
            LedgeOption::PLAYBACK_4 => 3,
            LedgeOption::PLAYBACK_5 => 4,
            _ => return None,
        })
    }

    pub const fn default() -> LedgeOption {
        // Neutral,Roll,Jump,Attack (everything except wait)
        LedgeOption {
            NEUTRAL: 1,
            ROLL: 1,
            JUMP: 1,
            ATTACK: 1,
            ..LedgeOption::empty()
        }
    }
}

// Tech options
byteflags! {
    pub struct TechFlags {
        pub NO_TECH = "No Tech",
        pub ROLL_F = "Roll Forwards",
        pub ROLL_B = "Roll Backwards",
        pub IN_PLACE = "Tech In Place",
    }
}

impl_submenutrait!(TechFlags);

// Missed Tech Options
byteflags! {
    pub struct MissTechFlags {
        pub GETUP = "Neutral Getup",
        pub ATTACK = "Getup Attack",
        pub ROLL_F = "Roll Forwards",
        pub ROLL_B = "Roll Backwards",
    }
}

impl_submenutrait!(MissTechFlags);

byteflags! {
    pub struct Shield {
        pub NONE = "None",
        pub INFINITE = "Infinite",
        pub HOLD = "Hold",
        pub CONSTANT = "Constant",
    }
}

impl_submenutrait!(Shield);

byteflags! {
    pub struct SaveStateMirroring {
        pub NONE = "None",
        pub ALTERNATE = "Alternate",
        pub RANDOM = "Random",
    }
}

impl_submenutrait!(SaveStateMirroring);

byteflags! {
    pub struct OnOff {
        pub ON = "On",
        pub OFF = "Off",
    }
}

impl_submenutrait!(OnOff);

impl OnOff {
    pub fn from_val(val: u32) -> Option<Self> {
        match val {
            1 => Some(OnOff::ON),
            0 => Some(OnOff::OFF),
            _ => None,
        }
    }

    pub fn as_bool(self) -> bool {
        match self {
            OnOff::OFF => false,
            OnOff::ON => true,
            _ => panic!("Invalid value in OnOff::as_bool: {}", self),
        }
    }
}

byteflags! {
    pub struct Action {
        pub AIR_DODGE = "Air Dodge",
        pub JUMP = "Jump",
        pub SHIELD = "Shield",
        pub SPOT_DODGE = "Spot Dodge",
        pub ROLL_F = "Roll Forwards",
        pub ROLL_B = "Roll Backwards",
        pub NAIR = "Neutral Air",
        pub FAIR = "Forward Air",
        pub BAIR = "Back Air",
        pub UAIR = "Up Air",
        pub DAIR = "Down Air",
        pub NEUTRAL_B = "Neutral Special",
        pub SIDE_B = "Side Special",
        pub UP_B = "Up Special",
        pub DOWN_B = "Down Special",
        pub F_SMASH = "Forward Smash",
        pub U_SMASH = "Up Smash",
        pub D_SMASH = "Down Smash",
        pub JAB = "Jab",
        pub F_TILT = "Forward Tilt",
        pub U_TILT  = "Up Tilt",
        pub D_TILT  = "Down Tilt",
        pub GRAB = "Grab",
        pub DASH = "Dash",
        pub DASH_ATTACK = "Dash Attack",
        pub PLAYBACK_1 = "Playback Slot 1",
        pub PLAYBACK_2 = "Playback Slot 2",
        pub PLAYBACK_3 = "Playback Slot 3",
        pub PLAYBACK_4 = "Playback Slot 4",
        pub PLAYBACK_5 = "Playback Slot 5",
    }
}

impl_submenutrait!(Action);

impl Action {
    pub fn into_attack_air_kind(self) -> Option<i32> {
        #[cfg(feature = "smash")]
        {
            Some(match self {
                Action::NAIR => *FIGHTER_COMMAND_ATTACK_AIR_KIND_N,
                Action::FAIR => *FIGHTER_COMMAND_ATTACK_AIR_KIND_F,
                Action::BAIR => *FIGHTER_COMMAND_ATTACK_AIR_KIND_B,
                Action::DAIR => *FIGHTER_COMMAND_ATTACK_AIR_KIND_LW,
                Action::UAIR => *FIGHTER_COMMAND_ATTACK_AIR_KIND_HI,
                _ => return None,
            })
        }

        #[cfg(not(feature = "smash"))]
        None
    }

    pub fn is_playback(self) -> bool {
        match self {
            Action::PLAYBACK_1
            | Action::PLAYBACK_2
            | Action::PLAYBACK_3
            | Action::PLAYBACK_4
            | Action::PLAYBACK_5 => true,
            _ => false,
        }
    }

    pub fn playback_slot(self) -> usize {
        match self {
            Action::PLAYBACK_1 => 0,
            Action::PLAYBACK_2 => 1,
            Action::PLAYBACK_3 => 2,
            Action::PLAYBACK_4 => 3,
            Action::PLAYBACK_5 => 4,
            _ => panic!("Invalid Action playback slot: {}", self.to_string()),
        }
    }
}
byteflags! {
    pub struct AttackAngle {
        pub NEUTRAL = "Neutral",
        pub UP = "Up",
        pub DOWN = "Down",
    }
}

impl_submenutrait!(AttackAngle);

byteflags! {
    pub struct Delay {
        pub D0 = "0",
        pub D1 = "1",
        pub D2 = "2",
        pub D3 = "3",
        pub D4 = "4",
        pub D5 = "5",
        pub D6 = "6",
        pub D7 = "7",
        pub D8 = "8",
        pub D9 = "9",
        pub D10 = "10",
        pub D11 = "11",
        pub D12 = "12",
        pub D13 = "13",
        pub D14 = "14",
        pub D15 = "15",
        pub D16 = "16",
        pub D17 = "17",
        pub D18 = "18",
        pub D19 = "19",
        pub D20 = "20",
        pub D21 = "21",
        pub D22 = "22",
        pub D23 = "23",
        pub D24 = "24",
        pub D25 = "25",
        pub D26 = "26",
        pub D27 = "27",
        pub D28 = "28",
        pub D29 = "29",
        pub D30 = "30",
    }
}

impl_submenutrait!(Delay);

impl Delay {
    pub fn into_delay(&self) -> u32 {
        if *self == Delay::empty() {
            return 0;
        };
        match *self {
            Delay::D0 => 0,
            Delay::D1 => 1,
            Delay::D2 => 2,
            Delay::D3 => 3,
            Delay::D4 => 4,
            Delay::D5 => 5,
            Delay::D6 => 6,
            Delay::D7 => 7,
            Delay::D8 => 8,
            Delay::D9 => 9,
            Delay::D10 => 10,
            Delay::D11 => 11,
            Delay::D12 => 12,
            Delay::D13 => 13,
            Delay::D14 => 14,
            Delay::D15 => 15,
            Delay::D16 => 16,
            Delay::D17 => 17,
            Delay::D18 => 18,
            Delay::D19 => 19,
            Delay::D20 => 20,
            Delay::D21 => 21,
            Delay::D22 => 22,
            Delay::D23 => 23,
            Delay::D24 => 24,
            Delay::D25 => 25,
            Delay::D26 => 26,
            Delay::D27 => 27,
            Delay::D28 => 28,
            Delay::D29 => 29,
            Delay::D30 => 30,
            _ => panic!("Invalid value in Delay::into_delay: {}", self),
        }
    }
}

byteflags! {
    pub struct MedDelay {
        pub D0 = "0",
        pub D5 = "5",
        pub D10 = "10",
        pub D15 = "15",
        pub D20 = "20",
        pub D25 = "25",
        pub D30 = "30",
        pub D35 = "35",
        pub D40 = "40",
        pub D45 = "45",
        pub D50 = "50",
        pub D55 = "55",
        pub D60 = "60",
        pub D65 = "65",
        pub D70 = "70",
        pub D75 = "75",
        pub D80 = "80",
        pub D85 = "85",
        pub D90 = "90",
        pub D95 = "95",
        pub D100 = "100",
        pub D105 = "105",
        pub D110 = "110",
        pub D115 = "115",
        pub D120 = "120",
        pub D125 = "125",
        pub D130 = "130",
        pub D135 = "135",
        pub D140 = "140",
        pub D145 = "145",
        pub D150 = "150",
    }
}

impl_submenutrait!(MedDelay);

impl MedDelay {
    pub fn into_meddelay(&self) -> u32 {
        if *self == MedDelay::empty() {
            return 0;
        };
        match *self {
            MedDelay::D0 => 0,
            MedDelay::D5 => 5,
            MedDelay::D10 => 10,
            MedDelay::D15 => 15,
            MedDelay::D20 => 20,
            MedDelay::D25 => 25,
            MedDelay::D30 => 30,
            MedDelay::D35 => 35,
            MedDelay::D40 => 40,
            MedDelay::D45 => 45,
            MedDelay::D50 => 50,
            MedDelay::D55 => 55,
            MedDelay::D60 => 60,
            MedDelay::D65 => 65,
            MedDelay::D70 => 70,
            MedDelay::D75 => 75,
            MedDelay::D80 => 80,
            MedDelay::D85 => 85,
            MedDelay::D90 => 90,
            MedDelay::D95 => 95,
            MedDelay::D100 => 100,
            MedDelay::D105 => 105,
            MedDelay::D110 => 110,
            MedDelay::D115 => 115,
            MedDelay::D120 => 120,
            MedDelay::D125 => 125,
            MedDelay::D130 => 130,
            MedDelay::D135 => 135,
            MedDelay::D140 => 140,
            MedDelay::D145 => 145,
            MedDelay::D150 => 150,
            _ => panic!("Invalid value in MedDelay::into_meddelay: {}", self),
        }
    }
}

byteflags! {
    pub struct LongDelay {
        pub D0 = "0",
        pub D10 = "10",
        pub D20 = "20",
        pub D30 = "30",
        pub D40 = "40",
        pub D50 = "50",
        pub D60 = "60",
        pub D70 = "70",
        pub D80 = "80",
        pub D90 = "90",
        pub D100 = "100",
        pub D110 = "110",
        pub D120 = "120",
        pub D130 = "130",
        pub D140 = "140",
        pub D150 = "150",
        pub D160 = "160",
        pub D170 = "170",
        pub D180 = "180",
        pub D190 = "190",
        pub D200 = "200",
        pub D210 = "210",
        pub D220 = "220",
        pub D230 = "230",
        pub D240 = "240",
        pub D250 = "250",
        pub D260 = "260",
        pub D270 = "270",
        pub D280 = "280",
        pub D290 = "290",
        pub D300 = "300",
    }
}

impl_submenutrait!(LongDelay);

impl LongDelay {
    pub fn into_longdelay(&self) -> u32 {
        if *self == LongDelay::empty() {
            return 0;
        };
        match *self {
            LongDelay::D0 => 0,
            LongDelay::D10 => 10,
            LongDelay::D20 => 20,
            LongDelay::D30 => 30,
            LongDelay::D40 => 40,
            LongDelay::D50 => 50,
            LongDelay::D60 => 60,
            LongDelay::D70 => 70,
            LongDelay::D80 => 80,
            LongDelay::D90 => 90,
            LongDelay::D100 => 100,
            LongDelay::D110 => 110,
            LongDelay::D120 => 120,
            LongDelay::D130 => 130,
            LongDelay::D140 => 140,
            LongDelay::D150 => 150,
            LongDelay::D160 => 160,
            LongDelay::D170 => 170,
            LongDelay::D180 => 180,
            LongDelay::D190 => 190,
            LongDelay::D200 => 200,
            LongDelay::D210 => 210,
            LongDelay::D220 => 220,
            LongDelay::D230 => 230,
            LongDelay::D240 => 240,
            LongDelay::D250 => 250,
            LongDelay::D260 => 260,
            LongDelay::D270 => 270,
            LongDelay::D280 => 280,
            LongDelay::D290 => 290,
            LongDelay::D300 => 300,
            _ => panic!("Invalid value in LongDelay::into_longdelay: {}", self),
        }
    }
}

byteflags! {
    pub struct BuffOption
    {
        pub ACCELERATLE = "Acceleratle",
        pub OOMPH = "Oomph",
        pub PSYCHE = "Psyche Up",
        pub BOUNCE = "Bounce",
        pub ARSENE = "Arsene",
        pub BREATHING = "Deep Breathing",
        pub LIMIT = "Limit",
        pub KO = "KO Punch",
        pub WING = "1-Winged Angel",
        pub MONAD_JUMP = "Jump",
        pub MONAD_SPEED = "Speed",
        pub MONAD_SHIELD = "Shield",
        pub MONAD_BUSTER = "Buster",
        pub MONAD_SMASH = "Smash",
        pub POWER_DRAGON = "Power Dragon",
        pub WAFT_MINI = "Mini Waft",
        pub WAFT_HALF = "Half Waft",
        pub WAFT_FULL = "Full Waft",
    }
}

impl_submenutrait!(BuffOption);

impl BuffOption {
    pub fn into_int(self) -> Option<i32> {
        #[cfg(feature = "smash")]
        {
            Some(match self {
                BuffOption::ACCELERATLE => *FIGHTER_BRAVE_SPECIAL_LW_COMMAND11_SPEED_UP,
                BuffOption::OOMPH => *FIGHTER_BRAVE_SPECIAL_LW_COMMAND12_ATTACK_UP,
                BuffOption::PSYCHE => *FIGHTER_BRAVE_SPECIAL_LW_COMMAND21_CHARGE,
                BuffOption::BOUNCE => *FIGHTER_BRAVE_SPECIAL_LW_COMMAND13_REFLECT,
                BuffOption::BREATHING => 1,
                BuffOption::ARSENE => 1,
                BuffOption::LIMIT => 1,
                BuffOption::KO => 1,
                BuffOption::WING => 1,
                BuffOption::MONAD_JUMP => *FIGHTER_SHULK_MONAD_TYPE_JUMP,
                BuffOption::MONAD_SPEED => *FIGHTER_SHULK_MONAD_TYPE_SPEED,
                BuffOption::MONAD_SHIELD => *FIGHTER_SHULK_MONAD_TYPE_SHIELD,
                BuffOption::MONAD_BUSTER => *FIGHTER_SHULK_MONAD_TYPE_BUSTER,
                BuffOption::MONAD_SMASH => *FIGHTER_SHULK_MONAD_TYPE_SMASH,
                BuffOption::POWER_DRAGON => 1,
                BuffOption::WAFT_MINI => *FIGHTER_WARIO_GASS_LEVEL_M,
                BuffOption::WAFT_HALF => *FIGHTER_WARIO_GASS_LEVEL_L,
                BuffOption::WAFT_FULL => *FIGHTER_WARIO_GASS_LEVEL_FLY,
                _ => return None,
            })
        }

        #[cfg(not(feature = "smash"))]
        None
    }

    pub fn hero_buffs(self) -> BuffOption {
        // Return a struct with only Hero's selected buffs
        let hero_buffs_byteflags = BuffOption::ACCELERATLE
            .union(BuffOption::OOMPH)
            .union(BuffOption::BOUNCE)
            .union(BuffOption::PSYCHE);
        self.left_intersection(hero_buffs_byteflags)
    }

    pub fn shulk_buffs(self) -> BuffOption {
        // Return a struct with only Shulk's selected arts
        let shulk_buffs_byteflags = BuffOption::MONAD_JUMP
            .union(BuffOption::MONAD_SPEED)
            .union(BuffOption::MONAD_SHIELD)
            .union(BuffOption::MONAD_BUSTER)
            .union(BuffOption::MONAD_SMASH);
        self.left_intersection(shulk_buffs_byteflags)
    }

    pub fn wario_buffs(self) -> BuffOption {
        let wario_buffs_byteflags = BuffOption::WAFT_MINI
            .union(BuffOption::WAFT_HALF)
            .union(BuffOption::WAFT_FULL);
        self.left_intersection(wario_buffs_byteflags)
    }
}

byteflags! {
    pub struct ThrowOption
    {
        NONE = "None",
        FORWARD = "Forward Throw",
        BACKWARD = "Backward Throw",
        UP = "Up Throw",
        DOWN = "Down Throw",
    }
}

impl_submenutrait!(ThrowOption);

impl ThrowOption {
    pub fn into_cmd(self) -> Option<i32> {
        #[cfg(feature = "smash")]
        {
            Some(match self {
                ThrowOption::NONE => 0,
                ThrowOption::FORWARD => *FIGHTER_PAD_CMD_CAT2_FLAG_THROW_F,
                ThrowOption::BACKWARD => *FIGHTER_PAD_CMD_CAT2_FLAG_THROW_B,
                ThrowOption::UP => *FIGHTER_PAD_CMD_CAT2_FLAG_THROW_HI,
                ThrowOption::DOWN => *FIGHTER_PAD_CMD_CAT2_FLAG_THROW_LW,
                _ => return None,
            })
        }

        #[cfg(not(feature = "smash"))]
        None
    }
}

// The Partner row. Auto since TAIGA-1-US-50 (2026-11-28): the one CPU on your team, the new default. A row of 5, saved as
// partner_slot (training_mod_tui::migrate_partner_rows converts the old `partner` row of 4).
byteflags! {
    pub struct PartnerFighter {
        pub OFF = "Off",
        pub AUTO = "Auto",
        pub P2 = "P2",
        pub P3 = "P3",
        pub P4 = "P4",
    }
}

impl_submenutrait!(PartnerFighter);

impl PartnerFighter {
    /// The entry a named slot plays (P2 is entry 1). None for Off and Auto (Auto is resolved in the match: `feeder`).
    pub fn into_entry(self) -> Option<i32> {
        match self {
            PartnerFighter::P2 => Some(1),
            PartnerFighter::P3 => Some(2),
            PartnerFighter::P4 => Some(3),
            _ => None,
        }
    }
}

// The Drill row (TAIGA-1-US-50): what the partner does each rep. It replaces the Return row (On/Off) and Grab on Reset's tick:
// Feed is the reset grab, pummels and throw to you. Both off was Partner Off. Saved as partner_drill.
byteflags! {
    pub struct PartnerDrill {
        pub RETURN = "Return",
        pub FEED_THEN_RETURN = "Feed, then Return",
        pub FEED_ONLY = "Feed Only",
    }
}

impl_submenutrait!(PartnerDrill);

impl PartnerDrill {
    /// Each rep starts with the partner's grab and throw (Grab on Reset before TAIGA-1-US-50).
    pub fn feeds(self) -> bool {
        self == PartnerDrill::FEED_THEN_RETURN || self == PartnerDrill::FEED_ONLY
    }
    /// The partner returns what you hit (Return On before TAIGA-1-US-50).
    pub fn returns(self) -> bool {
        self != PartnerDrill::FEED_ONLY
    }
}

// Line Up (Grab & Throw, TAIGA-1-US-50): Positioning's Throw Side, for the feed only. Saved as partner_line_up.
byteflags! {
    pub struct PartnerLineUp {
        pub AS_SAVED = "As Saved",
        pub TOWARD_YOU = "Throw Toward You",
    }
}

impl_submenutrait!(PartnerLineUp);

// Start Position (Reps, TAIGA-1-US-50): Positioning's Free Random. Saved as partner_start_position.
byteflags! {
    pub struct PartnerStartPosition {
        pub AS_SAVED = "As Saved",
        pub RANDOM = "Random",
    }
}

impl_submenutrait!(PartnerStartPosition);

// The Reaction page's presets (TAIGA-1-US-50): one choice sets Reacts To and After. Custom: those rows as set. Saved as
// partner_reaction_preset; the menu sets it back to Custom when either row is changed by hand.
byteflags! {
    pub struct ReactionPreset {
        pub CUSTOM = "Custom",
        pub INSTANT = "Instant",
        pub HUMAN = "Human",
        pub SLOW = "Slow",
    }
}

impl_submenutrait!(ReactionPreset);

byteflags! {
    pub struct PartnerThrow {
        pub FORWARD = "Forward",
        pub BACK = "Back",
        pub UP = "Up",
        pub DOWN = "Down",
        pub SMART = "Smart",
    }
}

impl_submenutrait!(PartnerThrow);

byteflags! {
    pub struct PartnerPummels {
        pub ZERO = "0",
        pub ONE = "1",
        pub TWO = "2",
        pub THREE = "3",
    }
}

impl_submenutrait!(PartnerPummels);

impl PartnerPummels {
    pub fn into_count(self) -> u32 {
        match self {
            PartnerPummels::ONE => 1,
            PartnerPummels::TWO => 2,
            PartnerPummels::THREE => 3,
            _ => 0,
        }
    }
}

// Where each rep starts: no longer a menu row since TAIGA-1-US-50 (Line Up and Start Position), the feeder's own reading of them.
byteflags! {
    pub struct PartnerPositioning {
        pub SAVED = "Saved",
        pub THROW_SIDE = "Throw Side",
        pub FREE_RANDOM = "Free Random",
    }
}

impl_submenutrait!(PartnerPositioning);

byteflags! {
    pub struct TargetEscape {
        pub NEVER = "Never",
        pub USE_PROFILE = "Use Profile",
    }
}

impl_submenutrait!(TargetEscape);

byteflags! {
    pub struct PartnerTakeover {
        // Shown as Reps > Style since TAIGA-1-US-50 (by purpose): Whole Drill is Save State, At The Hit is Live.
        pub WHOLE_DRILL = "Save State",
        pub AT_THE_HIT = "Live",
    }
}

impl_submenutrait!(PartnerTakeover);

byteflags! {
    pub struct PartnerStimulus {
        pub MOVE_START = "Move Start",
        pub FIRST_HITBOX = "First Hitbox",
        pub CONTACT = "Contact",
    }
}

impl_submenutrait!(PartnerStimulus);

byteflags! {
    pub struct PartnerJump {
        pub AUTO = "Auto",
        pub FULL_HOP = "Full Hop",
        pub SHORT_HOP = "Short Hop",
        pub DOUBLE_JUMP = "Double Jump",
    }
}

impl_submenutrait!(PartnerJump);

// Auto / Yes / No since 2026-11-21 (the user: "a fast fall toggle of something like (Use fast fall when available Y/N/Auto)"),
// under a new key (`partner_ff_use`): the old two-option row's saved list would not load at three.
byteflags! {
    pub struct PartnerFastFall {
        pub AUTO = "Auto",
        pub YES = "Yes",
        pub NO = "No",
    }
}

impl_submenutrait!(PartnerFastFall);

// Follow-through (2026-11-22, the user: "a follow-through toggle (e.g. if there's a followup where you press A to get another
// different hit like Sora Nair1 into Nair2, or falcon gentleman)"): whether the partner presses again in a move's follow-up window
// (SSBU Reversing Agent docs/PARTNER_FOLLOW_THROUGH.md).
byteflags! {
    pub struct PartnerFollowThrough {
        pub OFF = "Off",
        pub ON = "On",
    }
}

impl_submenutrait!(PartnerFollowThrough);

byteflags! {
    pub struct PartnerMove {
        pub AUTO = "Auto",
        pub FORWARD_AIR = "Forward Air",
        pub BACK_AIR = "Back Air",
        // Fair Sweet Spot and Bair Sweet Spot (after Back Air) and Dair Meteor (after Down Air) were here until TAIGA-1-US-45
        // (2026-11-28): the sweet spot or meteor is a hit chosen on the aerial's page (X), Zelda's too. A row of 23, saved as
        // partner_hit_1_attack (training_mod_tui::migrate_return_move_row converts the row of 26).
        pub NEUTRAL_AIR = "Neutral Air",
        pub UP_AIR = "Up Air",
        pub DOWN_AIR = "Down Air",
        // Din's Fire, Phantom Slash, Farore's Wind and Nayru's Love were here until TAIGA-1-US-41 (2026-11-28): Zelda's are her
        // Side, Down, Up and Neutral Special now, as every fighter's (`returns.rs` `forced_special`). A row of 26 then, saved as
        // partner_return_move_menu.
        pub JAB = "Jab",
        pub DASH_ATTACK = "Dash Attack",
        pub FORWARD_TILT = "Forward Tilt",
        pub UP_TILT = "Up Tilt",
        pub DOWN_TILT = "Down Tilt",
        pub FORWARD_SMASH = "Forward Smash",
        pub UP_SMASH = "Up Smash",
        pub DOWN_SMASH = "Down Smash",
        // The angled forward tilts and smashes (2026-11-22), last so the rest keep their places.
        pub FTILT_UP = "Forward Tilt Up",
        pub FTILT_DOWN = "Forward Tilt Down",
        pub FSMASH_UP = "Forward Smash Up",
        pub FSMASH_DOWN = "Forward Smash Down",
        // Grab returns (2026-11-22): the partner grabs the target as it lands and throws it toward you. One entry since
        // TAIGA-1-US-9 (2026-11-25): which way the partner faces is chosen (`PartnerGrabFacing`, X on Grab), and the planner picks
        // the standing, dash or pivot grab that has it. Dash Grab and Pivot Grab were the two after it (a row of 28).
        pub GRAB = "Grab",
        // Plain hitbox specials from the ground (TAIGA-1-US-6, 2026-11-25), for any fighter whose special is plain. Merged after the
        // one Grab in Playtest Build 2 (TAIGA-1-US-13). With Zelda as the partner, hers (TAIGA-1-US-41).
        pub NEUTRAL_SPECIAL = "Neutral Special",
        pub SIDE_SPECIAL = "Side Special",
        pub UP_SPECIAL = "Up Special",
        pub DOWN_SPECIAL = "Down Special",
    }
}

impl_submenutrait!(PartnerMove);

// Return hit sequences (TAIGA-1-US-24, story #29): Hit 2 to Hit 5 of the Return Moves page. None, then every Return Move entry in
// the same order (Hit 1 is the Return Move row itself, `partner_return_move_menu`). None ends the sequence there. Saved as
// partner_hit_N_attack since TAIGA-1-US-45 dropped the Sweet Spot and Meteor entries (partner_hit_N_move before, a row
// of 27; partner_hit_N before TAIGA-1-US-41, a row of 31).
// `PartnerStep::to_move` maps an entry to its Return Move by position; a test checks the names line up.
byteflags! {
    pub struct PartnerStep {
        pub NONE = "None",
        pub AUTO = "Auto",
        pub FORWARD_AIR = "Forward Air",
        pub BACK_AIR = "Back Air",
        pub NEUTRAL_AIR = "Neutral Air",
        pub UP_AIR = "Up Air",
        pub DOWN_AIR = "Down Air",
        pub JAB = "Jab",
        pub DASH_ATTACK = "Dash Attack",
        pub FORWARD_TILT = "Forward Tilt",
        pub UP_TILT = "Up Tilt",
        pub DOWN_TILT = "Down Tilt",
        pub FORWARD_SMASH = "Forward Smash",
        pub UP_SMASH = "Up Smash",
        pub DOWN_SMASH = "Down Smash",
        pub FTILT_UP = "Forward Tilt Up",
        pub FTILT_DOWN = "Forward Tilt Down",
        pub FSMASH_UP = "Forward Smash Up",
        pub FSMASH_DOWN = "Forward Smash Down",
        pub GRAB = "Grab",
        pub NEUTRAL_SPECIAL = "Neutral Special",
        pub SIDE_SPECIAL = "Side Special",
        pub UP_SPECIAL = "Up Special",
        pub DOWN_SPECIAL = "Down Special",
    }
}

impl_submenutrait!(PartnerStep);

impl PartnerStep {
    /// The Return Move this step plays, or None for None (or nothing chosen).
    pub fn to_move(self) -> Option<PartnerMove> {
        let i = PartnerStep::ALL_CONSTS.iter().position(|c| *c == self)?;
        if i == 0 {
            return None;
        }
        PartnerMove::ALL_CONSTS.get(i - 1).copied()
    }
}

// What the partner does once the hits of the Return Moves page run out and the exchange is still going (TAIGA-1-US-24). End
// Exchange is today's behaviour: every exchange ends after its last return (one, with Hit 1 alone), then Auto Reset, Load State or
// At The Hit's next pass. The user chose it as the default (2026-11-26).
byteflags! {
    pub struct PartnerAfterLastHit {
        pub END_EXCHANGE = "End Exchange",
        pub REPEAT_LAST = "Repeat Last",
        pub AUTO = "Auto",
        pub LOOP = "Loop",
    }
}

impl_submenutrait!(PartnerAfterLastHit);

#[cfg(test)]
mod partner_step_tests {
    use super::*;

    /// TAIGA-1-US-24: Hits 2 to 5 list None, then the Return Move row's entries in its order, so `to_move` maps by position.
    #[test]
    fn steps_are_none_then_every_return_move() {
        assert_eq!(PartnerStep::ALL_NAMES[0], "None");
        assert_eq!(&PartnerStep::ALL_NAMES[1..], &PartnerMove::ALL_NAMES[..]);
        assert_eq!(PartnerStep::NONE.to_move(), None);
        assert_eq!(PartnerStep::empty().to_move(), None);
        assert_eq!(PartnerStep::AUTO.to_move(), Some(PartnerMove::AUTO));
        assert_eq!(PartnerStep::BACK_AIR.to_move(), Some(PartnerMove::BACK_AIR));
        assert_eq!(PartnerStep::DOWN_SPECIAL.to_move(), Some(PartnerMove::DOWN_SPECIAL));
        assert_eq!(PartnerStep::GRAB.to_move(), Some(PartnerMove::GRAB));
    }
}

// Grab facing (TAIGA-1-US-9, the user: "Grab should simply be defined as 'facing' ... facing their partner or away from their
// partner. This is because which way a person is facing affects how they can throw to their teammate"): the way the partner faces
// you as its grab takes the target. Toward: its forward throw is the one toward you; Away: its back throw. Chosen on Grab's own
// page (X on Grab in the Return Move row), not a row of the Partner tab.
byteflags! {
    pub struct PartnerGrabFacing {
        pub TOWARD = "Facing Toward",
        pub AWAY = "Facing Away",
    }
}

impl_submenutrait!(PartnerGrabFacing);

// TODO!() Is this redundant with OnOff?
byteflags! {
    pub struct BoolFlag {
        pub TRUE = "True",
        pub FALSE = "False",
    }
}

impl_submenutrait!(BoolFlag);

impl BoolFlag {
    pub fn into_bool(self) -> bool {
        matches!(self, BoolFlag::TRUE)
    }
}

byteflags! {
    pub struct SdiFrequency {
        pub NONE = "None",
        pub NORMAL = "Normal",
        pub MEDIUM = "Medium",
        pub HIGH = "High",
    }
}

impl_submenutrait!(SdiFrequency);

impl SdiFrequency {
    pub fn into_u32(self) -> u32 {
        match self {
            SdiFrequency::NONE => u32::MAX,
            SdiFrequency::NORMAL => 8,
            SdiFrequency::MEDIUM => 6,
            SdiFrequency::HIGH => 4,
            _ => panic!("Invalid value in SdiFrequency::into_u32: {}", self),
        }
    }
}

byteflags! {
    pub struct ClatterFrequency {
        pub NONE = "None",
        pub NORMAL = "Normal",
        pub MEDIUM = "Medium",
        pub HIGH = "High",
    }
}

impl_submenutrait!(ClatterFrequency);

impl ClatterFrequency {
    pub fn into_u32(self) -> u32 {
        match self {
            ClatterFrequency::NONE => u32::MAX,
            ClatterFrequency::NORMAL => 8,
            ClatterFrequency::MEDIUM => 5,
            ClatterFrequency::HIGH => 2,
            _ => panic!("Invalid value in ClatterFrequency::into_u32: {}", self),
        }
    }
}

byteflags! {
    pub struct CharacterItem {
        pub NONE = "None",
        pub PLAYER_VARIATION_1 = "Player 1st Var.",
        pub PLAYER_VARIATION_2 = "Player 2nd Var.",
        pub PLAYER_VARIATION_3 = "Player 3rd Var.",
        pub PLAYER_VARIATION_4 = "Player 4th Var.",
        pub PLAYER_VARIATION_5 = "Player 5th Var.",
        pub PLAYER_VARIATION_6 = "Player 6th Var.",
        pub PLAYER_VARIATION_7 = "Player 7th Var.",
        pub PLAYER_VARIATION_8 = "Player 8th Var.",
        pub CPU_VARIATION_1 = "CPU 1st Var.",
        pub CPU_VARIATION_2 = "CPU 2nd Var.",
        pub CPU_VARIATION_3 = "CPU 3rd Var.",
        pub CPU_VARIATION_4 = "CPU 4th Var.",
        pub CPU_VARIATION_5 = "CPU 5th Var.",
        pub CPU_VARIATION_6 = "CPU 6th Var.",
        pub CPU_VARIATION_7 = "CPU 7th Var.",
        pub CPU_VARIATION_8 = "CPU 8th Var.",
    }
}

impl_submenutrait!(CharacterItem);

impl CharacterItem {
    pub fn as_idx(&self) -> usize {
        match *self {
            CharacterItem::NONE => 0,
            CharacterItem::PLAYER_VARIATION_1 => 1,
            CharacterItem::PLAYER_VARIATION_2 => 2,
            CharacterItem::PLAYER_VARIATION_3 => 3,
            CharacterItem::PLAYER_VARIATION_4 => 4,
            CharacterItem::PLAYER_VARIATION_5 => 5,
            CharacterItem::PLAYER_VARIATION_6 => 6,
            CharacterItem::PLAYER_VARIATION_7 => 7,
            CharacterItem::PLAYER_VARIATION_8 => 8,
            CharacterItem::CPU_VARIATION_1 => 9,
            CharacterItem::CPU_VARIATION_2 => 10,
            CharacterItem::CPU_VARIATION_3 => 11,
            CharacterItem::CPU_VARIATION_4 => 12,
            CharacterItem::CPU_VARIATION_5 => 13,
            CharacterItem::CPU_VARIATION_6 => 14,
            CharacterItem::CPU_VARIATION_7 => 15,
            CharacterItem::CPU_VARIATION_8 => 16,
            _ => panic!("Invalid value in CharacterItem::as_idx: {}", self),
        }
    }
}

byteflags! {
    pub struct HeldItem {
        pub NONE = "None",
        pub VARIATION_1 = "1st Var.",
        pub VARIATION_2 = "2nd Var.",
        pub VARIATION_3 = "3rd Var.",
        pub VARIATION_4 = "4th Var.",
        pub VARIATION_5 = "5th Var.",
        pub VARIATION_6 = "6th Var.",
        pub VARIATION_7 = "7th Var.",
        pub VARIATION_8 = "8th Var.",
    }
}

impl_submenutrait!(HeldItem);

impl HeldItem {
    /// Which of the fighter's own items this is, counting from 0.
    pub fn variation(&self) -> Option<usize> {
        match *self {
            HeldItem::VARIATION_1 => Some(0),
            HeldItem::VARIATION_2 => Some(1),
            HeldItem::VARIATION_3 => Some(2),
            HeldItem::VARIATION_4 => Some(3),
            HeldItem::VARIATION_5 => Some(4),
            HeldItem::VARIATION_6 => Some(5),
            HeldItem::VARIATION_7 => Some(6),
            HeldItem::VARIATION_8 => Some(7),
            _ => None,
        }
    }
}

byteflags! {
    pub struct MashTrigger {
        pub HIT = "Hitstun",
        pub SHIELDSTUN = "Shieldstun",
        pub PARRY = "Parry",
        pub TUMBLE = "Tumble",
        pub LANDING = "Landing",
        pub TRUMP = "Ledge Trump",
        pub FOOTSTOOL = "Footstool",
        pub CLATTER = "Clatter",
        pub LEDGE = "Ledge Option",
        pub TECH = "Tech Option",
        pub MISTECH = "Mistech Option",
        pub GROUNDED = "Grounded",
        pub AIRBORNE = "Airborne",
        pub DISTANCE_CLOSE = "Distance: Close",
        pub DISTANCE_MID = "Distance: Mid",
        pub DISTANCE_FAR = "Distance: Far",
        pub ALWAYS = "Always",
    }
}

impl_submenutrait!(MashTrigger);

impl MashTrigger {
    pub const fn default() -> MashTrigger {
        // Hit, block, clatter
        MashTrigger {
            HIT: 1,
            TUMBLE: 1,
            SHIELDSTUN: 1,
            CLATTER: 1,
            ..MashTrigger::empty()
        }
    }
}

byteflags! {
    pub struct DamagePercent {
        pub LOWER = "Lower",
        pub UPPER = "Upper",
    }
}

impl_submenutrait!(DamagePercent);

impl DamagePercent {
    pub const fn default() -> DamagePercent {
        DamagePercent {
            LOWER: 0,
            UPPER: 150,
        }
    }
}

byteflags! {
    pub struct SaveDamage {
        pub DEFAULT = "Default",
        pub SAVED = "Save State",
        pub RANDOM = "Random Value",
    }
}

impl_submenutrait!(SaveDamage);

byteflags! {
    pub struct SaveStateSlot
    {
        pub S1 = "Slot 1",
        pub S2 = "Slot 2",
        pub S3 = "Slot 3",
        pub S4 = "Slot 4",
        pub S5 = "Slot 5",
    }
}

impl_submenutrait!(SaveStateSlot);

impl SaveStateSlot {
    pub fn into_idx(&self) -> Option<usize> {
        match *self {
            SaveStateSlot::S1 => Some(0),
            SaveStateSlot::S2 => Some(1),
            SaveStateSlot::S3 => Some(2),
            SaveStateSlot::S4 => Some(3),
            SaveStateSlot::S5 => Some(4),
            _ => None,
        }
    }
}

byteflags! {
    pub struct RecordSlot {
        pub S1 = "Slot 1",
        pub S2 = "Slot 2",
        pub S3 = "Slot 3",
        pub S4 = "Slot 4",
        pub S5 = "Slot 5",
    }
}

impl_submenutrait!(RecordSlot);

impl RecordSlot {
    pub fn into_idx(&self) -> Option<usize> {
        match *self {
            RecordSlot::S1 => Some(0),
            RecordSlot::S2 => Some(1),
            RecordSlot::S3 => Some(2),
            RecordSlot::S4 => Some(3),
            RecordSlot::S5 => Some(4),
            _ => None,
        }
    }
}

byteflags! {
    pub struct PlaybackSlot {
        pub S1 = "Slot 1",
        pub S2 = "Slot 2",
        pub S3 = "Slot 3",
        pub S4 = "Slot 4",
        pub S5 = "Slot 5",
    }
}

impl_submenutrait!(PlaybackSlot);

impl PlaybackSlot {
    pub fn into_idx(&self) -> Option<usize> {
        match *self {
            PlaybackSlot::S1 => Some(0),
            PlaybackSlot::S2 => Some(1),
            PlaybackSlot::S3 => Some(2),
            PlaybackSlot::S4 => Some(3),
            PlaybackSlot::S5 => Some(4),
            _ => None,
        }
    }
}

// Which CPU records, and plays button and save state playback
byteflags! {
    pub struct RecordingCpu {
        pub AUTO = "First CPU",
        pub P2 = "Player 2",
        pub P3 = "Player 3",
        pub P4 = "Player 4",
    }
}

impl_submenutrait!(RecordingCpu);

impl RecordingCpu {
    pub fn into_entry(&self) -> Option<i32> {
        match *self {
            RecordingCpu::P2 => Some(1),
            RecordingCpu::P3 => Some(2),
            RecordingCpu::P4 => Some(3),
            _ => None,
        }
    }
}

// If doing input recording out of hitstun, when does playback begin after?
byteflags! {
    pub struct HitstunPlayback {
        pub HITSTUN = "As Hitstun Ends",
        pub HITSTOP = "As Hitstop Ends",
        pub INSTANT = "As Hitstop Begins",
    }
}

impl_submenutrait!(HitstunPlayback);

byteflags! {
    pub struct RecordTrigger {
        pub COMMAND = "Button Combination",
        pub SAVESTATE = "Save State Load",
    }
}

impl_submenutrait!(RecordTrigger);

byteflags! {
    pub struct RecordingDuration {
        pub F60 = "60",
        pub F90 = "90",
        pub F120 = "120",
        pub F150 = "150",
        pub F180 = "180",
        pub F210 = "210",
        pub F240 = "240",
        pub F270 = "270",
        pub F300 = "300",
        pub F330 = "330",
        pub F360 = "360",
        pub F390 = "390",
        pub F420 = "420",
        pub F450 = "450",
        pub F480 = "480",
        pub F510 = "510",
        pub F540 = "540",
        pub F570 = "570",
        pub F600 = "600",
    }
}

impl_submenutrait!(RecordingDuration);

impl RecordingDuration {
    pub fn into_frames(&self) -> usize {
        match *self {
            RecordingDuration::F60 => 60,
            RecordingDuration::F90 => 90,
            RecordingDuration::F120 => 120,
            RecordingDuration::F150 => 150,
            RecordingDuration::F180 => 180,
            RecordingDuration::F210 => 210,
            RecordingDuration::F240 => 240,
            RecordingDuration::F270 => 270,
            RecordingDuration::F300 => 300,
            RecordingDuration::F330 => 330,
            RecordingDuration::F360 => 360,
            RecordingDuration::F390 => 390,
            RecordingDuration::F420 => 420,
            RecordingDuration::F450 => 450,
            RecordingDuration::F480 => 480,
            RecordingDuration::F510 => 510,
            RecordingDuration::F540 => 540,
            RecordingDuration::F570 => 570,
            RecordingDuration::F600 => 600,
            _ => panic!("Invalid value in RecordingDuration::into_frames: {}", self),
        }
    }
}

byteflags! {
    pub struct  ButtonConfig {
        pub A = "A",
        pub B = "B",
        pub X = "X",
        pub Y = "Y",
        pub L = "Pro L",
        pub R = "Pro R; GCC Z",
        pub ZL = "Pro ZL; GCC L",
        pub ZR = "Pro ZR; GCC R",
        pub DPAD_UP = "DPad Up",
        pub DPAD_DOWN = "DPad Down",
        pub DPAD_LEFT = "DPad Left",
        pub DPAD_RIGHT = "DPad Right",
        pub PLUS = "Plus",
        pub MINUS = "Minus",
        pub LSTICK = "Left Stick Press",
        pub RSTICK = "Right Stick Press",
    }
}

impl_submenutrait!(ButtonConfig);

byteflags! {
    pub struct UpdatePolicy {
        pub STABLE = "Stable",
        pub BETA = "Beta",
        pub DISABLED = "Disabled",
    }
}

impl_submenutrait!(UpdatePolicy);

impl UpdatePolicy {
    pub const fn default() -> UpdatePolicy {
        UpdatePolicy::STABLE
    }
}

// Arena practice CPU fighters (TAIGA-1-US-183, #81). The TUI holds at most 32 options per row, so each CPU's fighter is
// four rows (A, B, C, D) in select-screen order; choosing in one clears the others (training_mod_tui::ARENA_FIGHTER_ROWS).
// Row A's first option, Same as P1, is the old behavior. Offered: the base roster (Mario to Incineroar) except Pokemon
// Trainer (three fighters in one slot), and since TAIGA-1-US-189 the DLC fighters (row D, Piranha Plant to Sora): every
// console loads them, only selecting one needs owning it. Not offered: the Miis (each needs a Mii's own data).
byteflags! {
    pub struct ArenaFighterA {
        pub SAME_AS_P1 = "Same as P1",
        pub MARIO = "Mario",
        pub DONKEY = "Donkey Kong",
        pub LINK = "Link",
        pub SAMUS = "Samus",
        pub SAMUSD = "Dark Samus",
        pub YOSHI = "Yoshi",
        pub KIRBY = "Kirby",
        pub FOX = "Fox",
        pub PIKACHU = "Pikachu",
        pub LUIGI = "Luigi",
        pub NESS = "Ness",
        pub CAPTAIN = "Captain Falcon",
        pub PURIN = "Jigglypuff",
        pub PEACH = "Peach",
        pub DAISY = "Daisy",
        pub KOOPA = "Bowser",
        pub ICE_CLIMBER = "Ice Climbers",
        pub SHEIK = "Sheik",
        pub ZELDA = "Zelda",
        pub MARIOD = "Dr. Mario",
        pub PICHU = "Pichu",
        pub FALCO = "Falco",
        pub MARTH = "Marth",
    }
}
impl_submenutrait!(ArenaFighterA);

byteflags! {
    pub struct ArenaFighterB {
        pub LUCINA = "Lucina",
        pub YOUNGLINK = "Young Link",
        pub GANON = "Ganondorf",
        pub MEWTWO = "Mewtwo",
        pub ROY = "Roy",
        pub CHROM = "Chrom",
        pub GAMEWATCH = "Mr. Game & Watch",
        pub METAKNIGHT = "Meta Knight",
        pub PIT = "Pit",
        pub PITB = "Dark Pit",
        pub SZEROSUIT = "Zero Suit Samus",
        pub WARIO = "Wario",
        pub SNAKE = "Snake",
        pub IKE = "Ike",
        pub DIDDY = "Diddy Kong",
        pub LUCAS = "Lucas",
        pub SONIC = "Sonic",
        pub DEDEDE = "King Dedede",
        pub PIKMIN = "Olimar",
        pub LUCARIO = "Lucario",
        pub ROBOT = "R.O.B.",
        pub TOONLINK = "Toon Link",
        pub WOLF = "Wolf",
        pub MURABITO = "Villager",
    }
}
impl_submenutrait!(ArenaFighterB);

byteflags! {
    pub struct ArenaFighterC {
        pub ROCKMAN = "Mega Man",
        pub WIIFIT = "Wii Fit Trainer",
        pub ROSETTA = "Rosalina & Luma",
        pub LITTLEMAC = "Little Mac",
        pub GEKKOUGA = "Greninja",
        pub PALUTENA = "Palutena",
        pub PACMAN = "Pac-Man",
        pub REFLET = "Robin",
        pub SHULK = "Shulk",
        pub KOOPAJR = "Bowser Jr.",
        pub DUCKHUNT = "Duck Hunt",
        pub RYU = "Ryu",
        pub KEN = "Ken",
        pub CLOUD = "Cloud",
        pub KAMUI = "Corrin",
        pub BAYONETTA = "Bayonetta",
        pub INKLING = "Inkling",
        pub RIDLEY = "Ridley",
        pub SIMON = "Simon",
        pub RICHTER = "Richter",
        pub KROOL = "King K. Rool",
        pub SHIZUE = "Isabelle",
        pub GAOGAEN = "Incineroar",
    }
}
impl_submenutrait!(ArenaFighterC);

// Row D (TAIGA-1-US-189): the DLC fighters, in select-screen order. A new key per CPU, so saved settings keep their rows.
byteflags! {
    pub struct ArenaFighterD {
        pub PACKUN = "Piranha Plant",
        pub JACK = "Joker",
        pub BRAVE = "Hero",
        pub BUDDY = "Banjo & Kazooie",
        pub DOLLY = "Terry",
        pub MASTER = "Byleth",
        pub TANTAN = "Min Min",
        pub PICKEL = "Steve",
        pub EDGE = "Sephiroth",
        pub EFLAME = "Pyra/Mythra",
        pub DEMON = "Kazuya",
        pub TRAIL = "Sora",
    }
}
impl_submenutrait!(ArenaFighterD);

byteflags! {
    pub struct ArenaCostume {
        pub C1 = "1",
        pub C2 = "2",
        pub C3 = "3",
        pub C4 = "4",
        pub C5 = "5",
        pub C6 = "6",
        pub C7 = "7",
        pub C8 = "8",
    }
}
impl_submenutrait!(ArenaCostume);

/// The `ui_chara_*` name of every offered fighter: rows A (after Same as P1), B, C and D, in order.
pub const ARENA_CPU_FIGHTERS: [&str; 82] = [
    "mario", "donkey", "link", "samus", "samusd", "yoshi", "kirby", "fox", "pikachu", "luigi", "ness", "captain",
    "purin", "peach", "daisy", "koopa", "ice_climber", "sheik", "zelda", "mariod", "pichu", "falco", "marth",
    "lucina", "younglink", "ganon", "mewtwo", "roy", "chrom", "gamewatch", "metaknight", "pit", "pitb", "szerosuit",
    "wario", "snake", "ike", "diddy", "lucas", "sonic", "dedede", "pikmin", "lucario", "robot", "toonlink", "wolf",
    "murabito",
    "rockman", "wiifit", "rosetta", "littlemac", "gekkouga", "palutena", "pacman", "reflet", "shulk", "koopajr",
    "duckhunt", "ryu", "ken", "cloud", "kamui", "bayonetta", "inkling", "ridley", "simon", "richter", "krool",
    "shizue", "gaogaen",
    "packun", "jack", "brave", "buddy", "dolly", "master", "tantan", "pickel", "edge", "eflame", "demon", "trail",
];

fn first_on(bytes: &[u8]) -> Option<usize> {
    bytes.iter().position(|b| *b != 0)
}

/// One CPU's pick from its four fighter rows and costume row: (fighter number + 1, costume 0..7). Fighter 0 means
/// Same as P1 (also when no row has a choice). The number indexes `ARENA_CPU_FIGHTERS` after subtracting 1.
pub fn arena_cpu_pick(a: ArenaFighterA, b: ArenaFighterB, c: ArenaFighterC, d: ArenaFighterD, costume: ArenaCostume) -> (u8, u8) {
    let a_len = ArenaFighterA::ALL_NAMES.len() - 1;
    let b_len = ArenaFighterB::ALL_NAMES.len();
    let c_len = ArenaFighterC::ALL_NAMES.len();
    let fighter = match (first_on(&a.to_byte_vec()), first_on(&b.to_byte_vec()), first_on(&c.to_byte_vec()), first_on(&d.to_byte_vec())) {
        (Some(i), _, _, _) => i,
        (None, Some(i), _, _) => a_len + 1 + i,
        (None, None, Some(i), _) => a_len + b_len + 1 + i,
        (None, None, None, Some(i)) => a_len + b_len + c_len + 1 + i,
        _ => 0,
    };
    (fighter as u8, first_on(&costume.to_byte_vec()).unwrap_or(0) as u8)
}

/// The inverse of `arena_cpu_pick` (TAIGA-1-US-184): one CPU's five rows for fighter number `fighter` (0 = Same as P1,
/// else 1 + an index into `ARENA_CPU_FIGHTERS`; out of range counts as 0) and costume 0..7.
pub fn arena_cpu_rows(fighter: u8, costume: u8) -> (ArenaFighterA, ArenaFighterB, ArenaFighterC, ArenaFighterD, ArenaCostume) {
    let a_len = ArenaFighterA::ALL_CONSTS.len() - 1;
    let b_len = ArenaFighterB::ALL_CONSTS.len();
    let c_len = ArenaFighterC::ALL_CONSTS.len();
    let d_len = ArenaFighterD::ALL_CONSTS.len();
    let f = fighter as usize;
    let none = (ArenaFighterA::empty(), ArenaFighterB::empty(), ArenaFighterC::empty(), ArenaFighterD::empty());
    let (a, b, c, d) = if f == 0 || f > a_len + b_len + c_len + d_len {
        (ArenaFighterA::SAME_AS_P1, none.1, none.2, none.3)
    } else if f <= a_len {
        (ArenaFighterA::ALL_CONSTS[f], none.1, none.2, none.3)
    } else if f <= a_len + b_len {
        (none.0, ArenaFighterB::ALL_CONSTS[f - a_len - 1], none.2, none.3)
    } else if f <= a_len + b_len + c_len {
        (none.0, none.1, ArenaFighterC::ALL_CONSTS[f - a_len - b_len - 1], none.3)
    } else {
        (none.0, none.1, none.2, ArenaFighterD::ALL_CONSTS[f - a_len - b_len - c_len - 1])
    };
    (a, b, c, d, ArenaCostume::ALL_CONSTS[(costume & 7) as usize])
}

/// Whether fighter number `fighter` is a DLC fighter (row D, TAIGA-1-US-189).
pub fn arena_cpu_is_dlc(fighter: u8) -> bool {
    let base = ArenaFighterA::ALL_CONSTS.len() - 1 + ArenaFighterB::ALL_CONSTS.len() + ArenaFighterC::ALL_CONSTS.len();
    (fighter as usize) > base && (fighter as usize) <= ARENA_CPU_FIGHTERS.len()
}

#[cfg(test)]
mod arena_cpu_rows_tests {
    use super::*;
    #[test]
    fn rows_round_trip_every_fighter_and_costume() {
        for fighter in 0..=ARENA_CPU_FIGHTERS.len() as u8 {
            for costume in 0..8u8 {
                let (a, b, c, d, k) = arena_cpu_rows(fighter, costume);
                assert_eq!(arena_cpu_pick(a, b, c, d, k), (fighter, costume));
            }
        }
        let (a, b, c, d, k) = arena_cpu_rows(200, 9);
        assert_eq!(arena_cpu_pick(a, b, c, d, k), (0, 1), "out of range: Same as P1; costume masked to 0..7");
    }
    #[test]
    fn rows_name_the_list_in_order() {
        let names: Vec<&str> = ArenaFighterA::ALL_NAMES[1..].iter().chain(ArenaFighterB::ALL_NAMES.iter())
            .chain(ArenaFighterC::ALL_NAMES.iter()).chain(ArenaFighterD::ALL_NAMES.iter()).copied().collect();
        assert_eq!(names.len(), ARENA_CPU_FIGHTERS.len());
        assert_eq!(names[70], "Piranha Plant");
        assert_eq!(ARENA_CPU_FIGHTERS[70], "packun");
        assert_eq!(ARENA_CPU_FIGHTERS[81], "trail");
        assert!(!arena_cpu_is_dlc(70) && arena_cpu_is_dlc(71) && arena_cpu_is_dlc(82) && !arena_cpu_is_dlc(83));
    }
}
