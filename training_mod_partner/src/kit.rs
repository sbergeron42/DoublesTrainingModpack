//! A fighter's kit read from a kit file (`kits/`), written from one capture pass on the Switch: its full hop, short hop and double
//! jump, and every hitbox of its five aerials on every attack frame (SSBU Reversing Agent docs/PARTNER_KIT.md). The return's moves
//! are worked out from the boxes here instead of being written by hand for each fighter.
//!
//! An aerial's moves (`Hit`s) come from its boxes that can hit a target in the air during the aerial itself:
//! - **Boxes that hold the target in** (`KitBox::holds`) are never wanted: a multi-hit's set or low knockback, or an autolink angle.
//!   They can still spoil a hit by meeting the target first, as the neutral air's multi-hits do.
//! - **The other boxes launch.** Each sends one way (`KitBox::sends`), from its send mode (the game's `ATTACK_LR_CHECK_*`) and angle.
//! - **Damage tiers:** the launching boxes that send the same way split where one damage is at least `TIER_RATIO` times the one
//!   below it, as a sweet spot does over its late hit. Each tier is a move the partner can return with.
//!
//! For Zelda this gives the moves written for her by hand (`zelda.rs`), box for box: the forward and back airs' late hits and sweet
//! spots, the neutral air's last hit, the up air (17% and 12% together), and the down air's late hit and meteor.

use crate::knockback::Lr;
use crate::plan::{AirPhys, DoubleAnim, GroundKind, GroundMotion, Hitbox, Hold, Kit, Move, RevPath, RevSpecial, Sends, REV_FRAMES, SMASH_START_BRAKE};

/// The kit files built in, by fighter name.
pub const KIT_FILES: [(&str, &str); 5] = [
    ("zelda", include_str!("../kits/zelda.kit")),
    ("mario", include_str!("../kits/mario.kit")),
    ("kirby", include_str!("../kits/kirby.kit")),
    ("peach", include_str!("../kits/peach.kit")),
    ("fox", include_str!("../kits/fox.kit")),
];

/// A built-in kit file by fighter name.
pub fn kit_file(name: &str) -> Option<&'static str> {
    KIT_FILES.iter().find(|(n, _)| *n == name).map(|(_, text)| *text)
}

/// Kit files worked out from the game's files alone, with the fighter's movement (`move` line), by fighter kind (SSBU Reversing Agent
/// `.lab/partner/hurtfiles/gen_kit.py`): a partner other than Zelda plans from one of these, or else from its file on the SD card
/// (`KIT_SD`). Zelda plans from her captured file, as every Switch run of her return did.
/// Each with its `jostle` lines, kept in a file of their own (`.jostle`).
pub const GENERATED_KIT_FILES: [(i32, &str, &str); 4] = [
    (0, include_str!("../kits/generated/mario.kit"), include_str!("../kits/generated/mario.jostle")),
    (6, include_str!("../kits/generated/kirby.kit"), include_str!("../kits/generated/kirby.jostle")),
    (7, include_str!("../kits/generated/fox.kit"), include_str!("../kits/generated/fox.jostle")),
    (13, include_str!("../kits/generated/peach.kit"), include_str!("../kits/generated/peach.jostle")),
];

/// Milestone 3's ground lines of the built-in kits, by fighter kind: the ground kit (`.gkit`: `gbox`, `groot`, `skipped`; SSBU
/// Reversing Agent `.lab/partner/hurtfiles/cast_ground.py`) and how its attacks move it (`.gatk`: `gmotion`, `gcheck`, `gstart`;
/// `gm_attack.py`). Zelda's (kind 17) go with her captured kit (`KIT_FILES`). On the SD card a kit file carries its own.
pub const GROUND_KIT_FILES: [(i32, &str, &str); 5] = [
    (0, include_str!("../kits/generated/mario.gkit"), include_str!("../kits/generated/mario.gatk")),
    (6, include_str!("../kits/generated/kirby.gkit"), include_str!("../kits/generated/kirby.gatk")),
    (7, include_str!("../kits/generated/fox.gkit"), include_str!("../kits/generated/fox.gatk")),
    (13, include_str!("../kits/generated/peach.gkit"), include_str!("../kits/generated/peach.gatk")),
    (17, include_str!("../kits/generated/zelda.gkit"), include_str!("../kits/generated/zelda.gatk")),
];

/// The built-in kits' plain ground specials (TAIGA-1-US-6), by fighter kind: `gbox`, `groot`, `gmotion` and `gcheck` lines for
/// `special_n` .. `special_lw`, straight from the cast's specials capture (SSBU Reversing Agent `.lab/dtm/US-6/capture_kit.py`:
/// each special tapped from standing on the box lane, 13.0.5). Kirby's Hammer Flip, Fox's Reflector; Mario's Cape only holds (set
/// knockback: `BoxData::holds`) and Peach has no plain one. Since TAIGA-1-US-7 the movement specials from the same capture (`.lab/dtm/US-7/move_kit.py`):
/// Mario's Super Jump Punch, Fox's Fire Fox. On the SD card a kit file carries its own.
pub const SPECIAL_KIT_FILES: [(i32, &str); 3] = [
    (0, include_str!("../kits/generated/mario.gspk")),
    (6, include_str!("../kits/generated/kirby.gspk")),
    (7, include_str!("../kits/generated/fox.gspk")),
];

/// A built-in kit's ground lines by fighter kind, its plain specials' included, or none.
pub fn ground_kit_file(kind: i32) -> String {
    let specials = SPECIAL_KIT_FILES.iter().find(|(k, _)| *k == kind).map_or("", |(_, s)| *s);
    GROUND_KIT_FILES.iter().find(|(k, _, _)| *k == kind).map_or(String::new(), |(_, g, a)| format!("{g}{a}{specials}"))
}

/// The cast's generated kit files on the SD card, `<fighter kind>.kit`, `jostle` lines included (SSBU Reversing Agent
/// `.lab/partner/hurtfiles/cast_kits.py`, `gen_jostle_kit.py`).
pub const KIT_SD: &str = "sd:/ultimate/TrainingModpack/partner/kit";

/// A built-in generated kit file by fighter kind, its `jostle` lines and ground lines (`ground_kit_file`) added.
pub fn generated_kit_file(kind: i32) -> Option<String> {
    GENERATED_KIT_FILES.iter().find(|(k, _, _)| *k == kind).map(|(_, text, jostle)| format!("{text}{jostle}{}", ground_kit_file(kind)))
}

/// The status an aerial is in. Boxes in another (a landing hit after Kirby's down air) aren't the aerial's.
pub const ATTACK_AIR_STATUS: i32 = 54;
/// The situation bit for a target in the air, in a box's mask (0x1 is a target on the ground).
const SIT_AIR: u32 = 0x2;
/// Knockback growth under this holds the target in: Zelda's neutral air multi-hits have 10, Mario's down air 15, Peach's 30, and
/// Kirby's first two forward air kicks 38 and 39. The lowest of a launching box among the five fighters captured is 65 (Zelda's
/// meteor).
pub const HOLD_KBG: f32 = 50.0;
/// A ground attack's box under `HOLD_KBG` launches if its base knockback is this or more: the jabs' links are 15 to 40 (Mario's
/// 20/15, Captain Falcon's 25/20), while Mario's dash attack (43/100), Yoshi's (45/90) and Marth's down tilt (40/50) launch. The
/// cast's ground kits, 2026-11-19.
pub const GROUND_HOLD_BKB: f32 = 50.0;
/// The autolink angles: a box at one of these drags the target along.
const AUTOLINK: std::ops::RangeInclusive<u32> = 363..=368;
/// Within this many degrees of straight up or down a hit sends up or down, with no side to check: Zelda's up air at 90 and down air
/// at 270 and 275, Mario's forward air meteor at 280.
pub const UP_DOWN_WITHIN: u32 = 20;
/// The Sakurai angle: sideways and up, by the target's knockback.
const SAKURAI: u32 = 361;
/// One damage this many times the next lower one, of boxes sending the same way, starts another tier. Zelda's sweet spots do 5 times
/// their late hit and her meteor 3.2 times; her up air's 17% and 12% (1.42 times) are one move.
pub const TIER_RATIO: f32 = 1.5;
/// An aerial from a short hop deals this much of its damage.
pub const SHORT_HOP_DAMAGE: f32 = 0.85;
/// A fresh move deals this much of its damage. Switch, Zelda: her 16% meteor dealt 16.8, her 5% hits 5.2 and her 4% ones 4.2 (SSBU
/// Reversing Agent `.lab/partner/airs/runs/a-meteor`, `a-nair`).
pub const FRESH_DAMAGE: f32 = 1.05;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Aerial {
    Nair,
    Fair,
    Bair,
    Uair,
    Dair,
    /// The air specials (TAIGA-1-US-31): each special pressed in the air, its boxes and path as an aerial's (`box sp_air_n ...`).
    /// Not in `AERIALS`: Auto and the aerial strings don't take them; a special on the Return Move row does.
    SpN,
    SpS,
    SpHi,
    SpLw,
}

pub const AERIALS: [Aerial; 5] = [Aerial::Nair, Aerial::Fair, Aerial::Bair, Aerial::Uair, Aerial::Dair];
pub const AIR_SPECIALS: [Aerial; 4] = [Aerial::SpN, Aerial::SpS, Aerial::SpHi, Aerial::SpLw];
/// Every air move, aerials then air specials: the order of the kit's per-move arrays.
pub const ALL_AIR: [Aerial; 9] =
    [Aerial::Nair, Aerial::Fair, Aerial::Bair, Aerial::Uair, Aerial::Dair, Aerial::SpN, Aerial::SpS, Aerial::SpHi, Aerial::SpLw];

impl Aerial {
    pub fn name(self) -> &'static str {
        match self {
            Aerial::Nair => "nair",
            Aerial::Fair => "fair",
            Aerial::Bair => "bair",
            Aerial::Uair => "uair",
            Aerial::Dair => "dair",
            Aerial::SpN => "sp_air_n",
            Aerial::SpS => "sp_air_s",
            Aerial::SpHi => "sp_air_hi",
            Aerial::SpLw => "sp_air_lw",
        }
    }

    pub fn parse(s: &str) -> Option<Aerial> {
        ALL_AIR.iter().copied().find(|a| a.name() == s)
    }

    pub fn index(self) -> usize {
        ALL_AIR.iter().position(|a| *a == self).unwrap()
    }

    /// An air special (`AIR_SPECIALS`), pressed with the special button.
    pub fn is_special(self) -> bool {
        AIR_SPECIALS.contains(&self)
    }
}

/// How the game decides which side a box sends to: its `ATTACK_LR_CHECK_*` value, the attack data's byte at 0x6a.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SendMode {
    /// By which side of the attacker the target is.
    Pos,
    Speed,
    Lr,
    /// The way the attacker faces.
    Forward,
    /// Behind it.
    Back,
    Part,
    BackSlash,
    Left,
    Right,
}

impl SendMode {
    fn parse(s: &str) -> Option<SendMode> {
        Some(match s {
            "pos" => SendMode::Pos,
            "speed" => SendMode::Speed,
            "lr" => SendMode::Lr,
            "forward" => SendMode::Forward,
            "back" => SendMode::Back,
            "part" => SendMode::Part,
            "back_slash" => SendMode::BackSlash,
            "left" => SendMode::Left,
            "right" => SendMode::Right,
            _ => return None,
        })
    }
}

/// One box of a move on one attack frame: what it is, whichever move it's of (`KitBox` for an aerial's, `GroundBox` for a ground
/// attack's).
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct BoxData {
    pub hitbox: Hitbox,
    pub angle: u32,
    /// Fixed knockback: a box with any holds the target where it puts it.
    pub fkb: f32,
    pub send: SendMode,
    /// The situations it hits: 0x1 a target on the ground, 0x2 in the air.
    pub sit: u32,
    /// A ground attack's box (`GroundBox`): it holds only under `GROUND_HOLD_BKB` too (`holds`).
    pub ground: bool,
    /// A projectile's box (`gdetach`, TAIGA-1-US-28): it launches however little it grows (Mario's Fireball: 5%, kbg 20, bkb 35).
    /// Nothing follows a projectile's hit to hold the target in for, so the planner judges it as any hit: by the hitstun it gives
    /// against what the target has left, and the way it sends.
    pub launches: bool,
}

/// One box of an aerial on one attack frame, as captured.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct KitBox {
    pub aerial: Aerial,
    pub data: BoxData,
    /// The fighter's status on its frame.
    pub status: i32,
}

impl std::ops::Deref for KitBox {
    type Target = BoxData;
    fn deref(&self) -> &BoxData {
        &self.data
    }
}

/// A ground attack (milestone 3), as the ground kit files name them (SSBU Reversing Agent `.lab/partner/hurtfiles/cast_ground.py`),
/// the angled forward tilts and smashes (`ftilt_hi`, `fsmash_lw` and so on) too: the same status as the straight move, their own
/// motion, boxes and root (the user, 2026-11-22: "begin work specifically on angled tilts and smashes"). They come last, so the
/// straight moves keep their places.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum GroundMove {
    Jab,
    DashAttack,
    Ftilt,
    Utilt,
    Dtilt,
    Fsmash,
    Usmash,
    Dsmash,
    FtiltHi,
    FtiltLw,
    FsmashHi,
    FsmashLw,
    /// Grab returns (2026-11-22): the standing grab and the dash grab, from the `.ggrab` kit lines (SSBU Reversing Agent
    /// `.lab/partner/hurtfiles/cast_grab.py`): boxes for contact only, the throw toward you after.
    Grab,
    DashGrab,
    /// The pivot grab (CATCH_TURN): out of a dash, the stick back with the grab.
    PivotGrab,
    /// Plain hitbox specials from the ground (TAIGA-1-US-6, Milestone 4a, 2026-11-25): a special whose boxes are on the fighter, with
    /// no projectile, summon, charge or travel (SSBU Reversing Agent docs/PARTNER_PLAIN_SPECIALS.md). A fighter's kit has lines for
    /// the ones that are plain for it; the rest have none and aren't planned.
    SpecialN,
    SpecialS,
    SpecialHi,
    SpecialLw,
}

/// How many ground moves there are (`GROUND_MOVES`).
pub const GROUND_MOVE_COUNT: usize = 19;

pub const GROUND_MOVES: [GroundMove; GROUND_MOVE_COUNT] = [
    GroundMove::Jab,
    GroundMove::DashAttack,
    GroundMove::Ftilt,
    GroundMove::Utilt,
    GroundMove::Dtilt,
    GroundMove::Fsmash,
    GroundMove::Usmash,
    GroundMove::Dsmash,
    GroundMove::FtiltHi,
    GroundMove::FtiltLw,
    GroundMove::FsmashHi,
    GroundMove::FsmashLw,
    GroundMove::Grab,
    GroundMove::DashGrab,
    GroundMove::PivotGrab,
    GroundMove::SpecialN,
    GroundMove::SpecialS,
    GroundMove::SpecialHi,
    GroundMove::SpecialLw,
];

impl GroundMove {
    pub fn name(self) -> &'static str {
        match self {
            GroundMove::Jab => "jab",
            GroundMove::DashAttack => "dash_attack",
            GroundMove::Ftilt => "ftilt",
            GroundMove::Utilt => "utilt",
            GroundMove::Dtilt => "dtilt",
            GroundMove::Fsmash => "fsmash",
            GroundMove::Usmash => "usmash",
            GroundMove::Dsmash => "dsmash",
            GroundMove::FtiltHi => "ftilt_hi",
            GroundMove::FtiltLw => "ftilt_lw",
            GroundMove::FsmashHi => "fsmash_hi",
            GroundMove::FsmashLw => "fsmash_lw",
            GroundMove::Grab => "grab",
            GroundMove::DashGrab => "dash_grab",
            GroundMove::PivotGrab => "pivot_grab",
            GroundMove::SpecialN => "special_n",
            GroundMove::SpecialS => "special_s",
            GroundMove::SpecialHi => "special_hi",
            GroundMove::SpecialLw => "special_lw",
        }
    }

    /// The straight move an angled one is a version of (itself for the rest).
    pub fn straight(self) -> GroundMove {
        match self {
            GroundMove::FtiltHi | GroundMove::FtiltLw => GroundMove::Ftilt,
            GroundMove::FsmashHi | GroundMove::FsmashLw => GroundMove::Fsmash,
            g => g,
        }
    }

    /// Which way the stick angles it: 1 up, -1 down, 0 straight (or not an angled move).
    pub fn angle(self) -> i8 {
        match self {
            GroundMove::FtiltHi | GroundMove::FsmashHi => 1,
            GroundMove::FtiltLw | GroundMove::FsmashLw => -1,
            _ => 0,
        }
    }

    pub fn parse(s: &str) -> Option<GroundMove> {
        GROUND_MOVES.iter().copied().find(|g| g.name() == s)
    }

    fn index(self) -> usize {
        GROUND_MOVES.iter().position(|g| *g == self).unwrap()
    }

    /// What it is to the planner: which states an input brings it out of (`plan::ground_starts`) and how it moves the partner.
    pub fn kind(self) -> GroundKind {
        match self {
            GroundMove::Jab => GroundKind::Jab,
            GroundMove::DashAttack => GroundKind::DashAttack,
            GroundMove::Ftilt | GroundMove::Utilt | GroundMove::Dtilt | GroundMove::FtiltHi | GroundMove::FtiltLw => GroundKind::Tilt,
            GroundMove::Fsmash | GroundMove::FsmashHi | GroundMove::FsmashLw => GroundKind::ForwardSmash,
            // A grab input comes out where a jab's would (standing, walking, braking); in a dash or a run it's the dash grab, with
            // the stick held as a dash attack's.
            GroundMove::Grab => GroundKind::Grab,
            GroundMove::DashGrab => GroundKind::DashAttack,
            GroundMove::PivotGrab => GroundKind::PivotGrab,
            GroundMove::Usmash => GroundKind::UpSmash,
            GroundMove::Dsmash => GroundKind::DownSmash,
            GroundMove::SpecialS | GroundMove::SpecialHi => GroundKind::Special,
            GroundMove::SpecialN | GroundMove::SpecialLw => GroundKind::SpecialRun,
        }
    }
}

/// One box of a ground attack on one attack frame (a `gbox` line): by the move's game frame, the attack's first frame 1.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct GroundBox {
    pub mv: GroundMove,
    pub data: BoxData,
}

impl std::ops::Deref for GroundBox {
    type Target = BoxData;
    fn deref(&self) -> &BoxData {
        &self.data
    }
}

impl GroundBox {
    /// It can hit a target in the air: the partner's target is a launched fighter.
    pub fn hits_air(&self) -> bool {
        self.sit & SIT_AIR != 0
    }
}

/// A separate early hit lasts at most this many frames: Ganondorf's neutral air's first kick is out 6 (frames 7 to 12). Bowser
/// Jr.'s down air holds one 24-frame window (frames 15 to 38), re-hitting: a drag.
const SEPARATE_HIT_FRAMES: u32 = 8;

/// Whether an aerial's holds before its first launching box drag the target into it (`plan::Move::holds`): fixed knockback, an
/// autolink angle, a loop of 3 or more hits, or one window longer than `SEPARATE_HIT_FRAMES`. Otherwise its one or two early hits
/// are separate hits with angles of their own (Captain Falcon's neutral air: a 4% kick at 74 degrees, then the 6% hit 5 frames
/// later), and a plan through them is the hit-choice plan's "full" move, not the aerial's default (the user, 2026-11-19: "Nair 1
/// vs Nair 2", and "Full Nair" with tighter spacing). Of the cast's 78 multi-hit aerials 5 have separate hits: Captain Falcon's,
/// Chrom's, Roy's and Ganondorf's neutral airs and Duck Hunt's down air (SSBU Reversing Agent `.lab/partner/airs/runs/multi/survey.py`).
/// A move's holds the planner plans through (`plan::Move::holds`), by frame and id: those of its boxes that can hit in the air, if they
/// drag (`drags`); else none.
fn holds_of(air: &[&BoxData]) -> Vec<Hold> {
    if !drags(air) {
        return Vec::new();
    }
    let mut holds: Vec<Hold> = air
        .iter()
        .filter(|b| b.holds())
        .map(|b| Hold { frame: b.hitbox.frame, id: b.hitbox.id, fkb: b.fkb, angle: b.angle, lr: b.lr() })
        .collect();
    holds.sort_by_key(|h| (h.frame, h.id));
    holds
}

fn drags(air: &[&BoxData]) -> bool {
    let air = || air.iter().copied();
    let Some(launch_from) = air().filter(|b| !b.holds()).map(|b| b.hitbox.frame).min() else { return false };
    let early: Vec<&BoxData> = air().filter(|b| b.holds() && b.hitbox.frame < launch_from).collect();
    if early.is_empty() {
        return true; // its holds come after its first launching box: nothing before it to plan through
    }
    if early.iter().any(|b| b.fkb > 0.0 || AUTOLINK.contains(&b.angle)) {
        return true;
    }
    let mut frames: Vec<u32> = early.iter().map(|b| b.hitbox.frame).collect();
    frames.sort_unstable();
    frames.dedup();
    let (mut windows, mut longest, mut run) = (1, 1, 1);
    for w in frames.windows(2) {
        if w[1] > w[0] + 1 {
            windows += 1;
            run = 1;
        } else {
            run += 1;
        }
        longest = longest.max(run);
    }
    windows >= 3 || longest > SEPARATE_HIT_FRAMES
}

impl KitBox {
    /// It can hit a target in the air, during the aerial itself.
    pub fn in_air(&self) -> bool {
        self.sit & SIT_AIR != 0 && self.status == ATTACK_AIR_STATUS
    }
}

/// A fixed knockback box's knockback on a weight-100 target, as the game works it (`knockback::knockback`: 1 + fkb / 2 in place
/// of the percent's part): ((1 + fkb / 2) x 200 / 200 x 1.4 + 18) x kbg / 100 + bkb. The target's weight moves it little: Mario
/// (98) gets 0.6% more than this from Mario's Cape.
pub fn fixed_launch(b: &BoxData) -> f32 {
    ((1.0 + b.fkb / 2.0) * 1.4 + 18.0) * b.hitbox.kbg / 100.0 + b.hitbox.bkb
}

impl BoxData {
    /// It holds the target in rather than launching it: fixed knockback, an autolink angle, or little knockback growth (and for a
    /// ground attack's box, little base knockback as well).
    pub fn holds(&self) -> bool {
        !(self.launches && !AUTOLINK.contains(&self.angle))
            && (self.fkb > 0.0
            || AUTOLINK.contains(&self.angle)
            || (self.hitbox.kbg < HOLD_KBG && !(self.ground && self.hitbox.bkb >= GROUND_HOLD_BKB)))
    }

    /// Its send mode as the knockback model takes it: one by position, back, or else the way the attacker faces.
    pub fn lr(&self) -> Lr {
        match self.send {
            SendMode::Pos => Lr::Position,
            SendMode::Back => Lr::Back,
            _ => Lr::Forward,
        }
    }

    /// Which way it launches the target, or None for a way the planner doesn't check yet: back toward the attacker, or a send mode
    /// other than by position, forward or back.
    pub fn sends(&self) -> Option<Sends> {
        let a = if self.angle == SAKURAI { 45 } else { self.angle };
        if a >= 360 {
            return None;
        }
        if a.abs_diff(90) <= UP_DOWN_WITHIN {
            return Some(Sends::Up);
        }
        if a.abs_diff(270) <= UP_DOWN_WITHIN {
            return Some(Sends::Down);
        }
        // Its push across, along the way the send mode measures the angle from.
        let along = !(a > 90 && a < 270);
        match (self.send, along) {
            (SendMode::Forward, true) | (SendMode::Back, false) => Some(Sends::Ahead),
            (SendMode::Forward, false) | (SendMode::Back, true) => Some(Sends::Behind),
            (SendMode::Pos, true) => Some(Sends::Away),
            _ => None,
        }
    }

    /// Its launch's angle above level (negative: below), whichever side it sends to: a target in the air takes the Sakurai angle as
    /// 45. None for an autolink angle.
    pub fn elevation(&self) -> Option<f32> {
        let a = if self.angle == SAKURAI { 45 } else { self.angle };
        if a >= 360 {
            return None;
        }
        let r = (a as f32).to_radians();
        Some(r.sin().asin().to_degrees())
    }

    /// Which side of the attacker's facing it sends to: 1 along it (`Sends::Ahead`), -1 against it (`Sends::Behind`), None for a
    /// side the target's place decides, or none.
    pub fn side(&self) -> Option<i8> {
        match self.sends()? {
            Sends::Ahead => Some(1),
            Sends::Behind => Some(-1),
            _ => None,
        }
    }

    /// Whether the launch read in the hit's hitlag tells this box from `other`: their angles above level differ by more than
    /// `ANGLE_APART`, or they send to opposite sides of the facing (a down smash's front and back boxes).
    pub fn told_apart(&self, other: &BoxData) -> bool {
        let (Some(a), Some(b)) = (self.elevation(), other.elevation()) else { return false };
        (a - b).abs() > ANGLE_APART || matches!((self.side(), other.side()), (Some(x), Some(y)) if x != y)
    }

    /// Whether it sends the target down (true) or up (false) whatever the target's DI, so the way it goes after the hit tells this
    /// box from one that sends the other way. None near level, or for a way the planner doesn't check. Down is within
    /// `UP_DOWN_WITHIN` of straight down; up is its angle above level (the send mode only mirrors it) by `UP_DOWN_CLEAR` more than
    /// DI turns a launch (`damage_fly_correction_max`, 9.74 degrees).
    pub fn vertical(&self) -> Option<bool> {
        let way = self.sends()?;
        if way == Sends::Down {
            return Some(true);
        }
        let a = if self.angle == SAKURAI { 45.0 } else { self.angle as f32 };
        let clear = crate::knockback_data::COMMON.damage_fly_correction_max + UP_DOWN_CLEAR;
        (a > clear && a < 180.0 - clear).then_some(false)
    }
}

/// Boxes of one damage whose launch angles above or below level (`BoxData::elevation`) differ by more than this are told apart by
/// the launch read in the hit's hitlag (`hit_sent`: the box's own angle, before DI; Captain Falcon's meteor read -90 and his leg box
/// 40, 2026-11-19).
pub const ANGLE_APART: f32 = 10.0;

/// An up-sending box is told from a meteor by the way the target goes if it's this many degrees above level more than DI can turn
/// it (`KitBox::vertical`): every launch then has a clear sign.
const UP_DOWN_CLEAR: f32 = 10.0;

/// One move the partner can return with: the launching boxes of one aerial that send one way, in one damage tier.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Hit {
    pub aerial: Aerial,
    pub sends: Sends,
    /// Its tier among the aerial's tiers sending this way, 0 the weakest, and how many there are.
    pub tier: u32,
    pub tiers: u32,
    /// The least and most damage its boxes do.
    pub damage: (f32, f32),
    /// The range the planner wants (`Move::wanted_from`, `wanted_below`): of the aerial's boxes for a target in the air, only this
    /// hit's do damage in it, halfway to the next damage either side.
    pub wanted_from: f32,
    pub wanted_below: f32,
    /// The damage dealt by every box, fresh (`FRESH_DAMAGE`) and from a short hop as well (`SHORT_HOP_DAMAGE`), stays on the same side
    /// of that range as the box's own damage: the mod tells which box hit by the damage dealt.
    pub dealt_clear: bool,
    /// Boxes of the aerial that send another way do damage in its range too, so the damage can't tell them apart: a meteor and boxes
    /// that send up (`KitBox::vertical`). The planner wants only its own boxes (`FighterKit::attack` gives them as
    /// `plan::Move::chosen`), and the mod tells which landed by the way the target went: down for a hit that sends down, up for the
    /// rest. Captain Falcon's down air: 14% at 270 degrees on his foot, 14% at 361 on his leg. Before, the kit left both out
    /// (`FighterKit::skipped`), with 18 other meteors of the cast (the user, 2026-11-19: Olimar's and Falcon's down airs).
    pub split: bool,
    /// The aerial's whole string (follow-through, `FighterKit::air_string`): its last part launches, the earlier parts hold.
    pub string: bool,
}

impl Hit {
    fn from(aerial: Aerial, t: &Tier) -> Hit {
        Hit {
            aerial,
            sends: t.sends,
            tier: t.tier,
            tiers: t.tiers,
            damage: t.damage,
            wanted_from: t.wanted_from,
            wanted_below: t.wanted_below,
            dealt_clear: t.dealt_clear,
            split: t.split,
            string: false,
        }
    }
}

/// A ground attack's move the partner can return with (milestone 3): its launching boxes that can hit a target in the air, sending
/// one way, in one damage tier, worked out as an aerial's (`Hit`). Dealt fresh only: there's no short hop.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct GroundHit {
    pub mv: GroundMove,
    pub sends: Sends,
    pub tier: u32,
    pub tiers: u32,
    pub damage: (f32, f32),
    pub wanted_from: f32,
    pub wanted_below: f32,
    pub dealt_clear: bool,
    pub split: bool,
    /// The jab's whole string (follow-through, `FighterKit::jab_string`): its last part launches, the earlier parts hold.
    pub string: bool,
    /// The move's last hit window, wanted, with every box before it planned as a hold (`late_hit`): Captain Falcon's up smash Hit 2
    /// (frames 28-29), its Hit 1 (frames 22-23) being boxes of 12% that launch and that only lift alike.
    pub late: bool,
}

/// One way-and-damage tier of a move's launching boxes: what `tiers` works out, for an aerial's `Hit` or a ground attack's
/// `GroundHit`.
struct Tier {
    sends: Sends,
    tier: u32,
    tiers: u32,
    damage: (f32, f32),
    wanted_from: f32,
    wanted_below: f32,
    dealt_clear: bool,
    split: bool,
}

impl Tier {
    fn wants(&self, damage: f32) -> bool {
        damage >= self.wanted_from && damage < self.wanted_below
    }
}

/// A ground move's last hit window as a hit of its own (`GroundHit::late`), with every box before that window as a hold: where the
/// move's air boxes come in two or more windows, the last window's all launch one way, and each deals more than any earlier box (so
/// the damage dealt tells it from them). Captain Falcon's up smash: Hit 2 (frames 28-29, 13-14%, up) over Hit 1 (frames 22-23: 7%
/// boxes of set knockback 150 and 80, a 12% box of set knockback 10, and a 12% box that launches), whose up tier was otherwise
/// skipped (two 12% boxes at 80 degrees, one launching and one not). Hit 1 links into Hit 2 unless the target already flies at
/// `damage_speed_composition_speed` (2) or more and Hit 1's knockback is at most 0.9 of its flight's (`knockback::compose`): then it
/// keeps its speed and only turns.
fn late_hit(mv: GroundMove, air: &[&BoxData]) -> Option<(GroundHit, Vec<(u32, u32)>, Vec<Hold>)> {
    let mut frames: Vec<u32> = air.iter().map(|b| b.hitbox.frame).collect();
    frames.sort_unstable();
    frames.dedup();
    let late_from = frames.windows(2).filter(|w| w[1] > w[0] + 1).map(|w| w[1]).last()?;
    let (late, early): (Vec<&BoxData>, Vec<&BoxData>) = air.iter().copied().partition(|b| b.hitbox.frame >= late_from);
    let way = late.first()?.sends()?;
    if late.iter().any(|b| b.holds() || b.sends() != Some(way)) {
        return None;
    }
    let lo = late.iter().map(|b| b.hitbox.damage).fold(f32::MAX, f32::min);
    let hi = late.iter().map(|b| b.hitbox.damage).fold(0.0, f32::max);
    let early_max = early.iter().map(|b| b.hitbox.damage).fold(0.0, f32::max);
    if early.is_empty() || lo <= early_max {
        return None;
    }
    let mut own: Vec<(u32, u32)> = late.iter().map(|b| (b.hitbox.frame, b.hitbox.id)).collect();
    own.sort_unstable();
    own.dedup();
    let mut holds: Vec<Hold> = early.iter().map(|b| Hold { frame: b.hitbox.frame, id: b.hitbox.id, fkb: b.fkb, angle: b.angle, lr: b.lr() }).collect();
    holds.sort_by_key(|h| (h.frame, h.id));
    holds.dedup_by_key(|h| (h.frame, h.id));
    let hit = GroundHit {
        mv,
        sends: way,
        tier: 0,
        tiers: 1,
        damage: (lo, hi),
        wanted_from: (early_max + lo) / 2.0,
        wanted_below: f32::MAX,
        dealt_clear: true,
        split: false,
        string: false,
        late: true,
    };
    Some((hit, own, holds))
}

/// A move's hits from its boxes that can hit a target in the air (`air`), by the rule in this file's head: its tiers, why boxes are
/// left out, and for split hits (`Hit::split`) each way's launching boxes by frame and id, sorted. `dealt`: the shares of a box's
/// damage it may deal (fresh, and from a short hop for an aerial), which must stay on the box's own side of its tier's range for the
/// hit to be `dealt_clear`.
/// `by_angle`: boxes of the same damage are told apart by their launch angles (`BoxData::elevation`, `ANGLE_APART`), as read in the
/// hit's hitlag (`hit_sent`), not only up from down (`BoxData::vertical`): a ground attack's (milestone 3). The aerials keep
/// milestone 2's rule.
fn tiers(air: &[&BoxData], dealt: &[f32], by_angle: bool) -> (Vec<Tier>, Vec<String>, Vec<(Sends, Vec<(u32, u32)>)>) {
    const WAYS: [Sends; 5] = [Sends::Ahead, Sends::Behind, Sends::Away, Sends::Up, Sends::Down];
    let (mut out, mut skipped, mut chosen) = (Vec::new(), Vec::new(), Vec::<(Sends, Vec<(u32, u32)>)>::new());
    let launching: Vec<&BoxData> = air.iter().copied().filter(|b| !b.holds()).collect();
    for b in launching.iter().filter(|b| b.sends().is_none()) {
        skipped.push(format!("box {} on frame {}: sends {:?} at {}, not planned yet", b.hitbox.id, b.hitbox.frame, b.send, b.angle));
    }
    for way in WAYS {
        let mut damages: Vec<f32> = launching.iter().filter(|b| b.sends() == Some(way)).map(|b| b.hitbox.damage).collect();
        damages.sort_by(|x, y| x.partial_cmp(y).unwrap());
        damages.dedup();
        // Tiers: runs of damages each less than TIER_RATIO times the one before.
        let mut runs: Vec<(f32, f32)> = Vec::new();
        for d in damages {
            match runs.last_mut() {
                Some(t) if d < t.1 * TIER_RATIO => t.1 = d,
                _ => runs.push((d, d)),
            }
        }
        let count = runs.len() as u32;
        for (tier, (lo, hi)) in runs.into_iter().enumerate() {
            let mine = |b: &BoxData| b.sends() == Some(way) && !b.holds() && b.hitbox.damage >= lo && b.hitbox.damage <= hi;
            let clash: Vec<&BoxData> = air.iter().copied().filter(|b| !mine(b) && b.hitbox.damage >= lo && b.hitbox.damage <= hi).collect();
            // Boxes that do as much and send another way: a split hit if the way the target goes tells them apart, every one of its
            // own sending down and every other up, or the other way round (`Hit::split`).
            let down = way == Sends::Down;
            let told_apart = if by_angle {
                let own: Vec<&BoxData> = air.iter().copied().filter(|b| mine(b)).collect();
                clash.iter().all(|c| !c.holds() && own.iter().all(|o| o.told_apart(c)))
            } else {
                air.iter().filter(|b| mine(b)).all(|b| b.vertical() == Some(down))
                    && clash.iter().all(|b| !b.holds() && b.vertical() == Some(!down))
            };
            if let Some(b) = clash.iter().find(|_| !told_apart) {
                skipped.push(format!("{way:?} {lo}-{hi}%: box {} on frame {} does as much and isn't one of them", b.hitbox.id, b.hitbox.frame));
                continue;
            }
            let split = !clash.is_empty();
            if split && !chosen.iter().any(|(w, _)| *w == way) {
                let mut own: Vec<(u32, u32)> =
                    launching.iter().filter(|b| b.sends() == Some(way)).map(|b| (b.hitbox.frame, b.hitbox.id)).collect();
                own.sort_unstable();
                own.dedup();
                chosen.push((way, own));
            }
            let below = air.iter().map(|b| b.hitbox.damage).filter(|d| *d < lo).fold(None, |m: Option<f32>, d| Some(m.map_or(d, |m| m.max(d))));
            let above = air.iter().map(|b| b.hitbox.damage).filter(|d| *d > hi).fold(None, |m: Option<f32>, d| Some(m.map_or(d, |m| m.min(d))));
            let mut t = Tier {
                sends: way,
                tier: tier as u32,
                tiers: count,
                damage: (lo, hi),
                wanted_from: below.map_or(0.0, |m| (m + lo) / 2.0),
                wanted_below: above.map_or(f32::MAX, |m| (hi + m) / 2.0),
                dealt_clear: true,
                split,
            };
            t.dealt_clear = air.iter().all(|b| dealt.iter().all(|m| t.wants(b.hitbox.damage) == t.wants(b.hitbox.damage * m)));
            out.push(t);
        }
    }
    (out, skipped, chosen)
}

/// A fighter's kit as read from its kit file, with the moves worked out from it.
#[derive(Clone, Debug)]
pub struct FighterKit {
    pub name: String,
    /// The game's fighter kind.
    pub kind: i32,
    /// Height above takeoff on each airborne frame, from 1.
    pub full_hop: Vec<f32>,
    pub short_hop: Vec<f32>,
    /// A full hop with a double jump, which shows on airborne frame `double_shows` in status `double_status`.
    pub double_jump: Vec<f32>,
    pub double_shows: u32,
    pub double_status: i32,
    /// Every box captured, as in the file.
    pub boxes: Vec<KitBox>,
    /// Each aerial's boxes that can hit a target in the air, in `AERIALS` order, by frame then id.
    air: [Vec<Hitbox>; 9],
    /// Each aerial's holds among them (`plan::Move::holds`), in `AERIALS` order.
    holds: [Vec<Hold>; 9],
    /// The moves it can return with, aerial by aerial, then by the way they send and their tier.
    pub hits: Vec<Hit>,
    /// The launching boxes no move is made from, and why.
    pub skipped: Vec<(Aerial, String)>,
    /// For an aerial with split hits (`Hit::split`), each way's launching boxes by frame and id, sorted: a split hit's
    /// `plan::Move::chosen`.
    chosen: Vec<(Aerial, Sends, Vec<(u32, u32)>)>,
    /// From the double jump: how far it rises on the frame after it shows, and how much less each frame after (`Kit::double_rise`,
    /// `Kit::air_gravity`). From the full hop: its fastest fall (`Kit::fall_cap`).
    pub double_rise: f32,
    pub air_gravity: f32,
    pub fall_cap: f32,
    /// The `move` line, when the file has one: the fighter's own movement values (from its params), in place of `kit`'s `rest`.
    pub movement: Option<Movement>,
    /// How an aerial early in a full hop cuts its rise (`Kit::cut_rise`), worked out from the full hop and `air_gravity`: an attack
    /// showing on airborne frame a (2 or 3, while the jump's first push lasts) rises sqrt(2 g (peak - height on a)) - g/2 on the
    /// next frame, g less each frame after, so the hop still peaks where it would. Switch 1, 13.0.5, 2026-11-12 (the movement pass,
    /// five fighters): exact for each. One on airborne frame 1 makes it a short hop. Used with a `move` line.
    pub cut_rise: Vec<(u32, f32)>,
    /// `plan::Kit::aerial_rise`, from the move line's `aerial_rise` (comma separated): empty for none.
    pub aerial_rise: Vec<f32>,
    /// The move line's `run_start`, `run_hold` and `run_lerp` (`plan::Kit::run_start`, milestone 3).
    pub run_start: Vec<f32>,
    /// The move line's `walk` (`plan::Kit::walk`, milestone 3).
    pub walk: Vec<f32>,
    pub run_hold: f32,
    pub run_lerp: f32,
    /// The move line's `turn_run` (`plan::Kit::turn_run`): the run's speed, then its turnaround's frames.
    pub turn_run: Vec<f32>,
    pub turn_run_f: Vec<f32>,
    /// `plan::DoubleAnim`, from the move line: `double_up`, `double_along` and `double_root` (forward; `_back` for the back one,
    /// comma separated), `double_lift=1` and `double_air_vy` (SSBU Reversing Agent `.lab/partner/hurtfiles/gen_jumps.py`).
    pub double_up: [Vec<f32>; 2],
    pub double_along: [Vec<f32>; 2],
    pub double_root: [Vec<f32>; 2],
    pub double_lift: bool,
    pub double_air_vy: f32,
    /// `plan::Kit::depth_turns`, from the move line's `depth_turns=1`: the game turns this fighter round facing left.
    pub depth_turns: bool,
    /// The move line's `depth_flip`: moves (aerial and ground names, as the box lines have them) whose depth facing left goes the
    /// other way from `depth_turns` (`plan::Move::depth_flips`; PC lane logs, 2026-11-23).
    pub depth_flip: Vec<String>,
    /// Each aerial's root motion, in `AERIALS` order (`plan::Move::root_up`, `root_along`), from the move line's `root_up_<aerial>`
    /// and `root_along_<aerial>` (`Aerial::name`, comma separated): empty for none.
    pub air_root: [[Vec<f32>; 2]; 9],
    /// Each air special's own motion (`plan::Move::phys`): the move line's `phys_<name>=m,lo,g,cap,mx,brake,from` (TAIGA-1-US-31).
    /// None for the aerials, and an air special without one isn't planned.
    pub air_phys: [Option<AirPhys>; 9],
    /// Each air special's B-reverse and wavebounce (`plan::Move::flips`): the move line's `brev_<name>=` and `wave_<name>=` (the frame
    /// it turns on, then its drift by frame; TAIGA-1-US-31). Empty: none.
    pub air_flip: [[Vec<f32>; 2]; 9],
    /// Its jostle box tables (`jostle` lines; the push between fighters, `plan::Jostle`), by name: `jump_f`, `jump_b`, `double_f`,
    /// `double_b`, `fall` and `fall_aerial` by motion frame from 0, and each aerial's (`Aerial::name`) by game frame of the attack from
    /// 1. Each entry is (back, front, low, high) from its position along its facing (SSBU Reversing Agent
    /// `.lab/partner/hurtfiles/gen_jostle_kit.py`, the rule of Zelda's `zelda_jostle_data.rs`).
    pub jostle: Vec<(String, Vec<[f32; 4]>)>,
    /// Milestone 3: its ground attacks' boxes, as the ground kit lines have them (`gbox`, SSBU Reversing Agent
    /// `.lab/partner/hurtfiles/cast_ground.py`), and each move's that can hit a target in the air, in `GROUND_MOVES` order, by frame
    /// then id.
    pub ground_boxes: Vec<GroundBox>,
    ground_air: [Vec<Hitbox>; GROUND_MOVE_COUNT],
    ground_holds: [Vec<Hold>; GROUND_MOVE_COUNT],
    /// Its ground moves (`GroundHit`), move by move, then by the way they send and their tier; the boxes no move is made from and
    /// why, with the moves the generator left out (its `skipped` lines); and each split hit's own boxes.
    pub ground_hits: Vec<GroundHit>,
    pub ground_skipped: Vec<(GroundMove, String)>,
    ground_chosen: Vec<(GroundMove, Sends, Vec<(u32, u32)>)>,
    /// Each late hit's (`GroundHit::late`) wanted boxes and its holds: every box of the move's earlier windows.
    ground_late: Vec<(GroundMove, Sends, Vec<(u32, u32)>, Vec<Hold>)>,
    /// Each move's root motion (`groot`), [up, along] by motion frame from 1: empty for none.
    ground_root: [[Vec<f32>; 2]; GROUND_MOVE_COUNT],
    /// A move's own first step where it sets its speed (`groot <move> first=`: the dash grab), else 0 (`plan::GroundMotion::first_step`).
    ground_first: [f32; GROUND_MOVE_COUNT],
    /// A special's carried speed out of a dash, a run or a walk (`gcarry`, TAIGA-1-US-7): (mul, brake).
    pub ground_carry: [Option<(f32, f32)>; GROUND_MOVE_COUNT],
    /// `grev <move> turn= g= d=vin:... r=vin:...` (TAIGA-1-US-7): a special's reversed paths (`plan::RevSpecial`).
    pub ground_rev: Box<[Option<RevSpecial>; GROUND_MOVE_COUNT]>,
    /// `gturn <move> turn= g= d=vin:... r=vin:...` (TAIGA-1-US-27): a special pressed as a turnaround (`plan::TURN_PRESS_X`),
    /// its paths as `grev`'s (along the facing it had before the press).
    pub ground_turn: Box<[Option<RevSpecial>; GROUND_MOVE_COUNT]>,
    /// `gwave <move> turn= g= d=vin:... r=vin:...` (TAIGA-1-US-27): a wavebounce, the turnaround press then the stick back for
    /// `plan::REV_HOLD` frames, so the special keeps the facing it had; `turn` the frame it faces that way again. Its paths are
    /// along the facing against the final one (as `grev`'s against `lr`), so the planner reads them as a reversed special's.
    pub ground_wave: Box<[Option<RevSpecial>; GROUND_MOVE_COUNT]>,
    /// A projectile special's first frame of its projectile's boxes (`gdetach <move>=<frame>`, TAIGA-1-US-28; `GroundMotion::detach`).
    pub ground_detach: [u32; GROUND_MOVE_COUNT],
    /// Moves whose fixed knockback boxes launch rather than hold (`gfixed <move>=1`, TAIGA-1-US-28).
    pub ground_fixed: [bool; GROUND_MOVE_COUNT],
    /// The jump-canceled up special's carried speed (`gjc special_hi first= mul= brake=`, TAIGA-1-US-31; `GroundMotion::jc_carry`).
    pub ground_jc: [Option<(f32, f32, f32)>; GROUND_MOVE_COUNT],
    /// How each move moves the partner (the `.gatk` lines, SSBU Reversing Agent `.lab/partner/hurtfiles/gm_attack.py`): whether its
    /// motion moves the fighter (`gmotion`, motion_list.bin's move flag), the rule's worst error on its ground captures (`gcheck`,
    /// none where it wasn't captured: an angled move takes its straight move's), and the up and down smashes' start in frames
    /// (`gstart`).
    pub ground_moves: [Option<bool>; GROUND_MOVE_COUNT],
    pub ground_check: [Option<f32>; GROUND_MOVE_COUNT],
    pub ground_start: [u32; GROUND_MOVE_COUNT],
    /// The jab string's later parts (follow-through, SSBU Reversing Agent docs/PARTNER_FOLLOW_THROUGH.md): jab 2's and jab 3's
    /// boxes (`gbox jab2`, `gbox jab3`), by part (2, 3), each part's frames from its own first.
    pub jab_part_boxes: Vec<(u32, BoxData)>,
    /// Each jab part's follow-through window (`gcombo`), part 1 first.
    pub jab_combo: Vec<ComboWindow>,
    /// The jab string as one move (`work_out_jab_string`), if the fighter has one.
    pub jab_string: Option<JabString>,
    /// Aerial strings' later parts (Sora's neutral and forward air 2 and 3, `gbox nair2` ...): by part name, each part's frames from
    /// its own first; and each part's window (`acombo`: part, next part, press frame, start frame).
    pub air_part_boxes: Vec<(String, BoxData)>,
    pub air_combo: Vec<(String, String, u32, u32)>,
    /// The aerial strings as one move each (`work_out_air_strings`).
    pub air_strings: Vec<AirString>,
}

/// An aerial string planned as one move (follow-through, SSBU Reversing Agent docs/PARTNER_FOLLOW_THROUGH.md): the aerial's boxes,
/// then each later part's shifted by the frame it starts on, the last part wanted and the earlier parts holds (as the jab string,
/// `JabString`). A press from a part's `press` frame (its CHECK_COMBO_BUTTON_ON) is kept, and on its `start` frame (ENABLE_COMBO)
/// the next part begins: the next part's frame k is the string's `start + k`.
#[derive(Clone, Debug, PartialEq)]
pub struct AirString {
    pub aerial: Aerial,
    /// Each part's motion (`attack_air_n`, `attack_air_n2`, ...) and the frame of it (its own, from 1) to press for the next part
    /// from: none for the last part.
    pub parts: Vec<(String, Option<u32>)>,
    /// Each later part's offset: its frame k is the string's frame `start + k`.
    pub starts: Vec<u32>,
    pub boxes: Vec<Hitbox>,
    pub holds: Vec<Hold>,
    pub chosen: Vec<(u32, u32)>,
    pub hit: Hit,
}

/// The jab string planned as one move (follow-through, SSBU Reversing Agent docs/PARTNER_FOLLOW_THROUGH.md): jab 1's boxes, then each
/// later part's shifted by the frame it starts on (`starts`, from jab 1's first frame), the last part's boxes the hit and every
/// earlier part's a hold that launches the target anew (as a "Full" neutral air's first kick, `plan::Move::through`).
///
/// A part starts the frame after a press reaches it on or after its window's frame (`ComboWindow::from`), a press before that held
/// until then; in the rapid jab's window a press brings out the rapid jab instead, so the press for the next part waits for its end
/// (the PC lane's jab string capture, 2026-11-22: Captain Falcon's jab 2 4 frames after jab 1, jab 3 10 after jab 2 pressed then,
/// the rapid jab pressed on jab 2's frames 7 to 9; Mario's 4 and 5).
#[derive(Clone, Debug, PartialEq)]
pub struct JabString {
    /// The parts' windows, part 1 first (`FighterKit::jab_combo`), for the mod's presses.
    pub windows: Vec<ComboWindow>,
    /// Each later part's first frame, counted from jab 1's (jab 1's first frame is 0): [jab 2, jab 3].
    pub starts: Vec<u32>,
    pub boxes: Vec<Hitbox>,
    pub holds: Vec<Hold>,
    pub chosen: Vec<(u32, u32)>,
    pub hit: GroundHit,
}

impl JabString {
    /// The part's own frame (from 1) on which the mod presses for the next part: its window's first, or past the rapid jab's window
    /// (a press reaching a part in it brings out the rapid jab; an earlier press is held until the window opens, so it can't come
    /// sooner). The press is seen on the part's next frame, and the next part starts on the frame after that.
    pub fn press_on(w: &ComboWindow) -> u32 {
        w.rapid.map_or(w.from, |(_, off)| w.from.max(off))
    }
}

/// A jab part's follow-through window (a `gcombo` line, from its script's flags): a press from frame `from` of the part (its own
/// frames from 1) brings out the next part, if it has one (`next`); before `nohit` (0: none) only when the part hit. In the rapid
/// window (`rapid`, frames on to off) a press can bring out the rapid jab instead.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct ComboWindow {
    pub part: u32,
    pub next: bool,
    pub from: u32,
    pub nohit: u32,
    pub rapid: Option<(u32, u32)>,
}

/// An aerial string's later part (`nair2`, `fair3` ...): its aerial and part number.
fn air_part(name: &str) -> Option<(Aerial, u32)> {
    let (a, k) = name.split_at(name.len().checked_sub(1)?);
    let k: u32 = k.parse().ok()?;
    (k >= 2).then_some(())?;
    Some((Aerial::parse(a)?, k))
}

/// A string part's motion: `nair` is `attack_air_n`, `fair2` `attack_air_f2`.
fn air_part_motion(part: &str) -> String {
    let (a, k) = air_part(part).map_or((Aerial::parse(part), 1), |(a, k)| (Some(a), k));
    let base = match a {
        Some(Aerial::Nair) => "attack_air_n",
        Some(Aerial::Fair) => "attack_air_f",
        Some(Aerial::Bair) => "attack_air_b",
        Some(Aerial::Uair) => "attack_air_hi",
        Some(Aerial::Dair) => "attack_air_lw",
        Some(Aerial::SpN) => "special_air_n",
        Some(Aerial::SpS) => "special_air_s",
        Some(Aerial::SpHi) => "special_air_hi",
        Some(Aerial::SpLw) => "special_air_lw",
        None => "",
    };
    if k > 1 { format!("{base}{k}") } else { base.to_string() }
}

fn parse_combo(words: &[&str]) -> Result<ComboWindow, String> {
    let part = match words.first().copied() {
        Some("jab") => 1,
        Some("jab2") => 2,
        Some("jab3") => 3,
        other => return Err(format!("gcombo of {other:?}")),
    };
    let rapid = match field(words, "rapid")? {
        "-" => None,
        r => {
            let (a, b) = r.split_once('-').ok_or("rapid= isn't a-b")?;
            Some((a.parse::<f32>().map_err(|_| "rapid= a")? as u32, b.parse::<f32>().map_err(|_| "rapid= b")? as u32))
        }
    };
    Ok(ComboWindow {
        part,
        next: field(words, "next")? != "-",
        from: number::<f32>(words, "from")? as u32,
        nohit: number::<f32>(words, "nohit")? as u32,
        rapid,
    })
}

/// A ground move is planned with only if its movement came out within this of every ground capture of it (`FighterKit::ground_check`):
/// 557 of the cast's 610 captured moves (2026-11-19, `gm_attack.py`).
/// Raised from 0.05 to 1.2 (2026-11-20): 9 moves of the cast came out 0.05 to 1.2 off (Captain Falcon's forward tilt 0.71, up
/// tilt 1.02), small against their boxes; the 42 beyond stay out.
pub const GROUND_CHECK_WITHIN: f32 = 1.2;
/// The dash grab's slide brakes this many times the ground brake (common.prc `catch_dash_brake_mul`), for this many frames.
pub const CATCH_DASH_BRAKE: f32 = 1.6;
pub const CATCH_DASH_SLIDE: u32 = 40;

/// The down tilt crouches this many frames before its press: the ground capture's input (`plan::GroundMotion::lead`).
pub const DTILT_LEAD: u32 = 2;

/// A fighter's movement values, from its row in `fighter_param.prc` (the agent repo's `.lab/partner/hurtfiles/gen_kit.py`). Each is
/// the param named, and Zelda's equal what was measured for her by hand (`ZELDA_KIT`). The dash's (`dash_speed`, `run_speed`,
/// `ground_brake`, `run_accel`) were checked on five fighters' dashes (Switch 1, 13.0.5, 2026-11-12); the rest only on Zelda.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Movement {
    /// jump_squat_frame
    pub jump_squat: u32,
    /// jump_aerial_speed_x_mul. For a fighter with several midair jumps, fly_data's speed_x_mul, capped at air_speed_x_stable x
    /// speed_x_max_mul (vl.prc)
    pub double_speed: f32,
    /// The drift's acceleration after the double jump: as `drift`'s, or for several midair jumps air_accel_x_mul x speed_x_mul +
    /// air_accel_x_add
    pub double_accel: f32,
    /// air_accel_x_mul + air_accel_x_add (the stick held all the way), air_speed_x_stable, air_brake_x
    pub drift: crate::plan::Drift,
    /// ground_brake
    pub ground_brake: f32,
    /// jump_speed_x_mul
    pub jump_keeps: f32,
    /// dash_speed, run_speed_max, run_accel_add + run_accel_mul
    pub dash_speed: f32,
    pub run_speed: f32,
    pub run_accel: f32,
    /// run_accel_mul alone, the part of `run_accel` the stick scales (`plan::Kit::run_accel_stick`), if the line has it.
    pub run_accel_mul: Option<f32>,
    /// A turn's extra brake (`Kit::turn_brake`), when the line has walk_accel_mul and walk_accel_add: the turn's first frame changes
    /// the speed by the walk acceleration at the turn's stick, walk_accel_mul x `TURN_STICK` + walk_accel_add, which is that much
    /// more than ground_brake (SSBU Reversing Agent docs/PARTNER_TURN.md: Zelda's 0.21 x 0.4724 + 0.105 = 0.2042, 0.088 over her
    /// 0.116, measured on Switch 1).
    pub turn_brake: Option<f32>,
    /// The fast fall's speed (`dive`, its fighter_param dive_speed_y), if the move line has it.
    pub dive_speed: Option<f32>,
    /// Milestone 3's ground timings (`plan::Kit::dash_run` and on), when the move line has them: `dash_run`, `turn_dash_run`,
    /// `dash_len`, `turn_dash_len`, `turn_len`, `dash_brake`, `dash_brake_from`, `turn_dash_lag`.
    pub ground: GroundTimes,
}

/// The move line's ground timings, each if it's there (`Kit`'s otherwise; `dash_brake`: the fighter's ground_brake).
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct GroundTimes {
    pub dash_run: Option<u32>,
    pub turn_dash_run: Option<u32>,
    pub dash_len: Option<u32>,
    pub turn_dash_len: Option<u32>,
    pub turn_len: Option<u32>,
    pub dash_brake: Option<f32>,
    pub dash_brake_from: Option<u32>,
    /// Frames a dash back stands still before it moves (`plan::Kit::turn_dash_lag`): its game_turndash turns
    /// FIGHTER_STATUS_DASH_FLAG_TURN_DASH on on the frame after (most on frame 3; Dark Samus's on 2).
    pub turn_dash_lag: Option<u32>,
}

/// The stick a turn is made with, as a fraction of full (the mod's 60 of 127).
pub const TURN_STICK: f32 = 60.0 / 127.0;

/// To 4 decimal places, as the capture logs heights.
fn round4(x: f32) -> f32 {
    (x * 10000.0).round() / 10000.0
}

fn floats(words: &[&str]) -> Result<Vec<f32>, String> {
    words.iter().map(|w| w.parse::<f32>().map_err(|_| format!("not a number: {w}"))).collect()
}

fn field<'a>(words: &[&'a str], key: &str) -> Result<&'a str, String> {
    words
        .iter()
        .find_map(|w| w.split_once('=').filter(|(k, _)| *k == key).map(|(_, v)| v))
        .ok_or_else(|| format!("no {key}="))
}

fn number<T: std::str::FromStr>(words: &[&str], key: &str) -> Result<T, String> {
    let v = field(words, key)?;
    v.parse().map_err(|_| format!("{key}={v} isn't a number"))
}

fn parse_box(words: &[&str]) -> Result<KitBox, String> {
    let aerial = words.first().and_then(|a| Aerial::parse(a)).ok_or("no aerial")?;
    Ok(KitBox { aerial, data: parse_box_data(words)?, status: number(words, "status")? })
}

/// A `gbox` line's box, or None for a move that isn't a ground move.
fn parse_ground_box(words: &[&str]) -> Result<Option<GroundBox>, String> {
    let Some(mv) = words.first().and_then(|m| GroundMove::parse(m)) else { return Ok(None) };
    Ok(Some(GroundBox { mv, data: BoxData { ground: true, ..parse_box_data(words)? } }))
}

/// Comma-separated numbers under `key`, or none.
fn list_of(words: &[&str], key: &str) -> Result<Vec<f32>, String> {
    match words.iter().find_map(|w| w.split_once('=').filter(|(k, _)| *k == key).map(|(_, v)| v)) {
        Some(v) => floats(&v.split(',').filter(|x| !x.is_empty()).collect::<Vec<_>>()).map_err(|e| format!("{key}: {e}")),
        None => Ok(Vec::new()),
    }
}

fn parse_box_data(words: &[&str]) -> Result<BoxData, String> {
    let (tx, ty) = field(words, "to")?.split_once(',').ok_or("to= isn't x,y")?;
    let sit = field(words, "sit")?;
    Ok(BoxData {
        hitbox: Hitbox {
            frame: number(words, "f")?,
            id: number(words, "id")?,
            forward: number(words, "x")?,
            up: number(words, "y")?,
            radius: number(words, "r")?,
            damage: number(words, "dmg")?,
            kbg: number(words, "kbg")?,
            bkb: number(words, "bkb")?,
            to: (tx.parse().map_err(|_| "to= x")?, ty.parse().map_err(|_| "to= y")?),
            depth: match words.iter().find_map(|w| w.strip_prefix("z=")) {
                Some(z) => {
                    let (a, b) = z.split_once(',').ok_or("z= isn't a,b")?;
                    (a.parse().map_err(|_| "z= a")?, b.parse().map_err(|_| "z= b")?)
                }
                None => (0.0, 0.0),
            },
        },
        angle: number(words, "ang")?,
        fkb: number(words, "fkb")?,
        send: SendMode::parse(field(words, "send")?).ok_or("unknown send=")?,
        sit: u32::from_str_radix(sit.trim_start_matches("0x"), 16).map_err(|_| "sit= isn't hex")?,
        ground: false,
        launches: false,
    })
}

// Each table is about 15 KiB. Allocate directly on the heap so that returning
// or moving a kit during fighter initialization never copies those arrays.
fn empty_reversals() -> Box<[Option<RevSpecial>; GROUND_MOVE_COUNT]> {
    vec![None; GROUND_MOVE_COUNT].into_boxed_slice().try_into().unwrap()
}

impl FighterKit {
    /// Reads a kit file and works out the fighter's moves.
    pub fn parse(text: &str) -> Result<FighterKit, String> {
        let mut kit = FighterKit {
            name: String::new(),
            kind: -1,
            full_hop: Vec::new(),
            short_hop: Vec::new(),
            double_jump: Vec::new(),
            double_shows: 0,
            double_status: -1,
            boxes: Vec::new(),
            air: Default::default(),
            holds: Default::default(),
            hits: Vec::new(),
            skipped: Vec::new(),
            chosen: Vec::new(),
            double_rise: 0.0,
            air_gravity: 0.0,
            fall_cap: 0.0,
            movement: None,
            cut_rise: Vec::new(),
            aerial_rise: Vec::new(),
            run_start: Vec::new(),
            walk: Vec::new(),
            run_hold: 0.0,
            run_lerp: 0.0,
            turn_run: Vec::new(),
            turn_run_f: Vec::new(),
            double_up: Default::default(),
            double_along: Default::default(),
            double_root: Default::default(),
            double_lift: false,
            double_air_vy: 0.0,
            depth_turns: false,
            depth_flip: Vec::new(),
            air_root: Default::default(),
            air_phys: [None; 9],
            air_flip: Default::default(),
            jostle: Vec::new(),
            ground_boxes: Vec::new(),
            ground_air: Default::default(),
            ground_holds: Default::default(),
            ground_hits: Vec::new(),
            ground_skipped: Vec::new(),
            ground_chosen: Vec::new(),
            ground_late: Vec::new(),
            ground_root: Default::default(),
            ground_first: [0.0; GROUND_MOVE_COUNT],
            ground_carry: [None; GROUND_MOVE_COUNT],
            ground_rev: empty_reversals(),
            ground_turn: empty_reversals(),
            ground_wave: empty_reversals(),
            ground_detach: [0; GROUND_MOVE_COUNT],
            ground_fixed: [false; GROUND_MOVE_COUNT],
            ground_jc: [None; GROUND_MOVE_COUNT],
            ground_moves: [None; GROUND_MOVE_COUNT],
            ground_check: [None; GROUND_MOVE_COUNT],
            ground_start: [0; GROUND_MOVE_COUNT],
            jab_part_boxes: Vec::new(),
            jab_combo: Vec::new(),
            jab_string: None,
            air_part_boxes: Vec::new(),
            air_combo: Vec::new(),
            air_strings: Vec::new(),
        };
        // `key=value` words of a `gmotion`, `gcheck` or `gstart` line, by ground move (others passed over).
        let per_move = |r: &[&str], n: usize| -> Result<Vec<(usize, String)>, String> {
            r.iter()
                .map(|w| w.split_once('=').ok_or_else(|| format!("line {}: {w} isn't key=value", n + 1)))
                .filter_map(|kv| match kv {
                    Ok((k, v)) => GroundMove::parse(k).map(|g| Ok((g.index(), v.to_string()))),
                    Err(e) => Some(Err(e)),
                })
                .collect()
        };
        for (n, line) in text.lines().enumerate() {
            let line = line.trim();
            if line.is_empty() || line.starts_with('#') {
                continue;
            }
            let words: Vec<&str> = line.split_whitespace().collect();
            let rest = &words[1..];
            let numbers = |r: &[&str]| floats(&r.iter().copied().filter(|w| !w.contains('=')).collect::<Vec<_>>());
            match words[0] {
                // The ground kit's own fighter line (no kind) after the kit's.
                "fighter" if kit.kind != -1 && field(rest, "kind").is_err() => {}
                "fighter" => {
                    kit.name = rest.first().ok_or("no name")?.to_string();
                    kit.kind = number(rest, "kind")?;
                }
                "gbox" if rest.first().map_or(false, |m| air_part(m).is_some()) => {
                    let data = parse_box_data(rest).map_err(|e| format!("line {}: {e}", n + 1))?;
                    kit.air_part_boxes.push((rest[0].to_string(), data));
                }
                "gbox" if matches!(rest.first().copied(), Some("jab2" | "jab3")) => {
                    let part = if rest[0] == "jab2" { 2 } else { 3 };
                    let data = parse_box_data(rest).map_err(|e| format!("line {}: {e}", n + 1))?;
                    kit.jab_part_boxes.push((part, BoxData { ground: true, ..data }));
                }
                "gbox" => {
                    if let Some(b) = parse_ground_box(rest).map_err(|e| format!("line {}: {e}", n + 1))? {
                        kit.ground_boxes.push(b);
                    }
                }
                "acombo" => {
                    let part = rest.first().ok_or_else(|| format!("line {}: acombo with no part", n + 1))?.to_string();
                    let next = field(rest, "next").map_err(|e| format!("line {}: {e}", n + 1))?.to_string();
                    let press: u32 = number(rest, "press").map_err(|e| format!("line {}: {e}", n + 1))?;
                    let start: u32 = number(rest, "start").map_err(|e| format!("line {}: {e}", n + 1))?;
                    kit.air_combo.push((part, next, press, start));
                }
                "gcombo" => kit.jab_combo.push(parse_combo(rest).map_err(|e| format!("line {}: {e}", n + 1))?),
                "groot" => {
                    if let Some(g) = rest.first().and_then(|m| GroundMove::parse(m)) {
                        let up = list_of(rest, "up").map_err(|e| format!("line {}: {e}", n + 1))?;
                        let along = list_of(rest, "along").map_err(|e| format!("line {}: {e}", n + 1))?;
                        kit.ground_root[g.index()] = [up, along];
                        if let Ok(first) = number::<f32>(rest, "first") {
                            kit.ground_first[g.index()] = first;
                        }
                    }
                }
                // The ground generator's moves left out: `skipped <move>: <why>`.
                "skipped" => {
                    if let Some(g) = rest.first().and_then(|m| GroundMove::parse(m.trim_end_matches(':'))) {
                        kit.ground_skipped.push((g, rest[1..].join(" ")));
                    }
                }
                "gmotion" => {
                    for (i, v) in per_move(rest, n)? {
                        kit.ground_moves[i] = Some(v == "1");
                    }
                }
                // A special's carried speed (TAIGA-1-US-7): `gcarry <move> mul=<m> brake=<b>` (`GroundMotion::carry`).
                "gcarry" => {
                    let g = rest.first().and_then(|m| GroundMove::parse(m)).ok_or_else(|| format!("line {}: gcarry needs a move", n + 1))?;
                    let kv = |k: &str| rest.iter().find_map(|w| w.strip_prefix(k)).and_then(|v| v.parse::<f32>().ok());
                    let (Some(mul), Some(brake)) = (kv("mul="), kv("brake=")) else { return Err(format!("line {}: gcarry needs mul= and brake=", n + 1)) };
                    kit.ground_carry[g.index()] = Some((mul, brake));
                }
                "gjc" => {
                    let g = rest.first().and_then(|m| GroundMove::parse(m)).ok_or_else(|| format!("line {}: gjc needs a move", n + 1))?;
                    let kv = |k: &str| rest.iter().find_map(|w| w.strip_prefix(k)).and_then(|v| v.parse::<f32>().ok());
                    let (Some(first), Some(mul), Some(brake)) = (kv("first="), kv("mul="), kv("brake=")) else {
                        return Err(format!("line {}: gjc needs first=, mul= and brake=", n + 1));
                    };
                    kit.ground_jc[g.index()] = Some((first, mul, brake));
                }
                "grev" | "gturn" | "gwave" => {
                    let word = words[0];
                    let g = rest.first().and_then(|m| GroundMove::parse(m)).ok_or_else(|| format!("line {}: {word} needs a move", n + 1))?;
                    let turn = rest.iter().find_map(|w| w.strip_prefix("turn=")).and_then(|v| v.parse::<u8>().ok())
                        .ok_or_else(|| format!("line {}: {word} needs turn=", n + 1))?;
                    let path = |k: &str| -> Result<RevPath, String> {
                        let Some(v) = rest.iter().find_map(|w| w.strip_prefix(k)) else { return Ok(RevPath::NONE) };
                        let (vin, list) = match v.split_once(':') { Some((a, b)) => (a, b), None => ("0", v) };
                        let mut p = RevPath { vin: vin.parse().map_err(|_| format!("line {}: grev {k}{vin} isn't a number", n + 1))?, ..RevPath::NONE };
                        for (i, x) in list.split(',').enumerate().take(REV_FRAMES) {
                            p.dx[i] = x.parse().map_err(|_| format!("line {}: grev {k} {x} isn't a number", n + 1))?;
                            p.n = i as u8 + 1;
                        }
                        Ok(p)
                    };
                    let rs = Some(RevSpecial { turn, g: path("g=")?, d: path("d=")?, r: path("r=")? });
                    match word {
                        "gturn" => kit.ground_turn[g.index()] = rs,
                        "gwave" => kit.ground_wave[g.index()] = rs,
                        _ => kit.ground_rev[g.index()] = rs,
                    }
                }
                "gdetach" => {
                    for (i, v) in per_move(rest, n)? {
                        kit.ground_detach[i] = v.parse().map_err(|_| format!("line {}: gdetach {v} isn't a number", n + 1))?;
                    }
                }
                "gfixed" => {
                    for (i, v) in per_move(rest, n)? {
                        kit.ground_fixed[i] = v == "1";
                    }
                }
                "gcheck" => {
                    for (i, v) in per_move(rest, n)? {
                        kit.ground_check[i] = Some(v.parse().map_err(|_| format!("line {}: gcheck {v} isn't a number", n + 1))?);
                    }
                }
                "gstart" => {
                    for (i, v) in per_move(rest, n)? {
                        kit.ground_start[i] = v.parse().map_err(|_| format!("line {}: gstart {v} isn't a number", n + 1))?;
                    }
                }
                "full_hop" => kit.full_hop = numbers(rest)?,
                "short_hop" => kit.short_hop = numbers(rest)?,
                "double_jump" => {
                    kit.double_shows = number(rest, "shows")?;
                    kit.double_status = number(rest, "status")?;
                    kit.double_jump = numbers(rest)?;
                }
                "box" => kit.boxes.push(parse_box(rest).map_err(|e| format!("line {}: {e}", n + 1))?),
                "move" => {
                    let f = |key: &str| number::<f32>(rest, key).map_err(|e| format!("line {}: {e}", n + 1));
                    kit.movement = Some(Movement {
                        jump_squat: number(rest, "jump_squat").map_err(|e| format!("line {}: {e}", n + 1))?,
                        double_speed: f("double_speed")?,
                        double_accel: f("double_accel")?,
                        drift: crate::plan::Drift { accel: f("drift_accel")?, max: f("drift_max")?, brake: f("drift_brake")? },
                        ground_brake: f("ground_brake")?,
                        jump_keeps: f("jump_keeps")?,
                        dash_speed: f("dash_speed")?,
                        run_speed: f("run_speed")?,
                        run_accel: f("run_accel")?,
                        run_accel_mul: number::<f32>(rest, "run_accel_mul").ok(),
                        turn_brake: match (number::<f32>(rest, "walk_accel_mul"), number::<f32>(rest, "walk_accel_add")) {
                            (Ok(m), Ok(a)) => Some(round4(m * TURN_STICK + a - f("ground_brake")?)),
                            _ => None,
                        },
                        dive_speed: number::<f32>(rest, "dive").ok(),
                        ground: GroundTimes {
                            dash_run: number(rest, "dash_run").ok(),
                            turn_dash_run: number(rest, "turn_dash_run").ok(),
                            dash_len: number(rest, "dash_len").ok(),
                            turn_dash_len: number(rest, "turn_dash_len").ok(),
                            turn_len: number(rest, "turn_len").ok(),
                            dash_brake: number(rest, "dash_brake").ok(),
                            dash_brake_from: number(rest, "dash_brake_from").ok(),
                            turn_dash_lag: number(rest, "turn_dash_lag").ok(),
                        },
                    });
                    let list = |key: &str| -> Result<Vec<f32>, String> {
                        match rest.iter().find_map(|w| w.split_once('=').filter(|(k, _)| *k == key).map(|(_, v)| v)) {
                            Some(v) => floats(&v.split(',').collect::<Vec<_>>()).map_err(|e| format!("line {}: {key}: {e}", n + 1)),
                            None => Ok(Vec::new()),
                        }
                    };
                    kit.aerial_rise = list("aerial_rise")?;
                    kit.run_start = list("run_start")?;
                    kit.walk = list("walk")?;
                    kit.run_hold = number::<f32>(rest, "run_hold").unwrap_or(0.0);
                    kit.run_lerp = number::<f32>(rest, "run_lerp").unwrap_or(0.0);
                    kit.turn_run = list("turn_run")?;
                    kit.turn_run_f = list("turn_run_f")?;
                    kit.double_up = [list("double_up")?, list("double_up_back")?];
                    kit.double_along = [list("double_along")?, list("double_along_back")?];
                    kit.double_root = [list("double_root")?, list("double_root_back")?];
                    kit.double_lift = number::<u32>(rest, "double_lift").map_or(false, |v| v == 1);
                    kit.double_air_vy = number::<f32>(rest, "double_air_vy").unwrap_or(0.0);
                    kit.depth_turns = number::<u32>(rest, "depth_turns").map_or(false, |v| v == 1);
                    kit.depth_flip = rest
                        .iter()
                        .find_map(|w| w.strip_prefix("depth_flip="))
                        .map_or(Vec::new(), |v| v.split(',').filter(|m| !m.is_empty()).map(|m| m.to_string()).collect());
                    for a in ALL_AIR {
                        kit.air_root[a.index()] = [list(&format!("root_up_{}", a.name()))?, list(&format!("root_along_{}", a.name()))?];
                        let ph = list(&format!("phys_{}", a.name()))?;
                        // An 8th value of 1: the special ends helpless (`AirPhys::helpless`).
                        if ph.len() == 7 || ph.len() == 8 {
                            kit.air_phys[a.index()] = Some(AirPhys { m: ph[0], lo: ph[1], g: ph[2], cap: ph[3], mx: ph[4], brake: ph[5],
                                                                     from: ph[6] as u32, helpless: ph.get(7) == Some(&1.0) });
                        }
                        kit.air_flip[a.index()] = [list(&format!("brev_{}", a.name()))?, list(&format!("wave_{}", a.name()))?];
                    }
                }
                "jostle" => {
                    let name = rest.first().ok_or_else(|| format!("line {}: no jostle table name", n + 1))?.to_string();
                    let rows = rest[1..]
                        .iter()
                        .map(|q| {
                            let v = floats(&q.split(',').collect::<Vec<_>>())?;
                            <[f32; 4]>::try_from(v).map_err(|_| format!("not 4 numbers: {q}"))
                        })
                        .collect::<Result<Vec<_>, String>>()
                        .map_err(|e| format!("line {}: {e}", n + 1))?;
                    kit.jostle.push((name, rows));
                }
                other => return Err(format!("line {}: unknown line {other}", n + 1)),
            }
        }
        if kit.full_hop.is_empty() || kit.short_hop.is_empty() {
            return Err("no full hop or short hop".into());
        }
        kit.fall_cap = round4(kit.full_hop.windows(2).map(|w| w[0] - w[1]).fold(0.0, f32::max));
        let d = kit.double_shows as usize;
        if d == 0 || d + 2 > kit.double_jump.len() {
            return Err("no double jump".into());
        }
        // Speeds from the frame after it shows, while it still rises: the change between the first and last over that stretch.
        let rises: Vec<f32> = kit.double_jump[d - 1..].windows(2).map(|w| w[1] - w[0]).take_while(|v| *v > 0.0).collect();
        if rises.len() < 3 {
            return Err("double jump rises for too few frames".into());
        }
        kit.double_rise = round4(rises[0]);
        kit.air_gravity = round4((rises[0] - rises[rises.len() - 1]) / (rises.len() - 1) as f32);
        let peak = kit.full_hop.iter().copied().fold(0.0, f32::max);
        let g = kit.air_gravity;
        kit.cut_rise = (2..=3u32)
            .filter_map(|a| kit.full_hop.get(a as usize - 1).map(|h| (a, round4((2.0 * g * (peak - h)).sqrt() - g / 2.0))))
            .collect();
        for a in ALL_AIR {
            let mut boxes: Vec<Hitbox> = kit.boxes.iter().filter(|b| b.aerial == a && b.in_air()).map(|b| b.hitbox).collect();
            boxes.sort_by_key(|b| (b.frame, b.id));
            kit.air[a.index()] = boxes;
            let air: Vec<&BoxData> = kit.boxes.iter().filter(|b| b.aerial == a && b.in_air()).map(|b| &b.data).collect();
            kit.holds[a.index()] = holds_of(&air);
        }
        // The ground captures (`gcheck`) only had the straight forward tilt and smash. An angled one moves by the same rule, from
        // its own move flag and root (`gmotion`, `groot`): it takes the straight one's check.
        for g in GROUND_MOVES.into_iter().filter(|g| g.angle() != 0) {
            if kit.ground_check[g.index()].is_none() {
                kit.ground_check[g.index()] = kit.ground_check[g.straight().index()];
            }
        }
        // A move whose fixed knockback launches (`gfixed`, TAIGA-1-US-28: Mario's Cape, 7%, set knockback 80): each such box's
        // knockback as the game works it for a weight-100 target (`fixed_launch`), as base knockback with no growth, so the planner's
        // hitstun and launch take it as the same at any percent, and it isn't a hold.
        // A projectile's boxes (from its `gdetach` frame on) launch (`BoxData::launches`).
        for b in kit.ground_boxes.iter_mut() {
            let d = kit.ground_detach[b.mv.index()];
            if d > 0 && b.data.hitbox.frame >= d {
                b.data.launches = true;
            }
        }
        for b in kit.ground_boxes.iter_mut().filter(|b| kit.ground_fixed[b.mv.index()]) {
            if b.data.fkb > 0.0 && !AUTOLINK.contains(&b.data.angle) {
                b.data.hitbox.bkb = fixed_launch(&b.data);
                b.data.hitbox.kbg = 0.0;
                b.data.fkb = 0.0;
            }
        }
        for g in GROUND_MOVES {
            let air: Vec<&BoxData> = kit.ground_boxes.iter().filter(|b| b.mv == g && b.hits_air()).map(|b| &b.data).collect();
            let mut boxes: Vec<Hitbox> = air.iter().map(|b| b.hitbox).collect();
            boxes.sort_by_key(|b| (b.frame, b.id));
            kit.ground_air[g.index()] = boxes;
            kit.ground_holds[g.index()] = holds_of(&air);
        }
        kit.work_out_hits();
        kit.jab_string = kit.work_out_jab_string();
        kit.air_strings = kit.work_out_air_strings();
        Ok(kit)
    }

    /// An aerial's boxes that can hit a target in the air, by frame then id.
    pub fn air_boxes(&self, aerial: Aerial) -> &[Hitbox] {
        &self.air[aerial.index()]
    }

    /// A jostle box table by name (`jostle`), empty if the file has none: no push is modelled with it.
    pub fn jostle_table(&self, name: &str) -> &[[f32; 4]] {
        self.jostle.iter().find(|(n, _)| n == name).map_or(&[], |(_, t)| t.as_slice())
    }

    /// An air special's B-reverse and wavebounce (`plan::Move::flips`).
    fn flips_of(&self, a: Aerial) -> [&[f32]; 2] {
        let [b, w] = &self.air_flip[a.index()];
        [b.as_slice(), w.as_slice()]
    }

    /// The planner's move for a hit.
    pub fn attack(&self, hit: &Hit) -> Move<'_> {
        let [up, along] = &self.air_root[hit.aerial.index()];
        if let (true, Some(s)) = (hit.string, self.air_string(hit.aerial)) {
            return Move {
                boxes: &s.boxes,
                wanted_from: hit.wanted_from,
                wanted_below: hit.wanted_below,
                sends: hit.sends,
                root_up: up,
                root_along: along,
                holds: &s.holds,
                chosen: &s.chosen,
                through: true,
                then_clear: false, phys: self.air_phys[hit.aerial.index()], flips: self.flips_of(hit.aerial), depth_flips: self.flips(hit.aerial.name()),
            };
        }
        Move {
            boxes: self.air_boxes(hit.aerial),
            wanted_from: hit.wanted_from,
            wanted_below: hit.wanted_below,
            sends: hit.sends,
            root_up: up,
            root_along: along,
            holds: &self.holds[hit.aerial.index()],
            chosen: if hit.split { self.chosen_of(hit.aerial, hit.sends) } else { &[] },
            through: false, then_clear: false, phys: self.air_phys[hit.aerial.index()], flips: self.flips_of(hit.aerial), depth_flips: self.flips(hit.aerial.name()),
        }
    }

    /// An aerial's launching boxes that send `way`, if it has split hits (`Hit::split`); else none.
    fn chosen_of(&self, aerial: Aerial, way: Sends) -> &[(u32, u32)] {
        self.chosen.iter().find(|(a, w, _)| *a == aerial && *w == way).map_or(&[], |(_, _, c)| c.as_slice())
    }

    /// The hits of one aerial, by the way they send, then tier.
    pub fn hits_of(&self, aerial: Aerial) -> impl Iterator<Item = &Hit> {
        self.hits.iter().filter(move |h| h.aerial == aerial)
    }

    /// A ground move's boxes that can hit a target in the air, by frame then id.
    pub fn ground_air_boxes(&self, mv: GroundMove) -> &[Hitbox] {
        &self.ground_air[mv.index()]
    }

    /// Which way a ground move's up or down hit leans across, along its facing: 1 ahead, -1 behind, 0 straight (or sent by
    /// position, which follows the target's side, not the facing). An up or down hit has no side to check for an aerial, but on the
    /// ground the user saw Captain Falcon's up tilt (285: down and a little forward) done out of a dash back send the target away
    /// from them (2026-11-22, the turnaround audit video): its facing has to put the lean toward you.
    pub fn ground_lean(&self, mv: GroundMove, way: Sends) -> f32 {
        let (mut sum, mut n) = (0.0f32, 0u32);
        for b in self.ground_boxes.iter().filter(|b| b.mv == mv && b.hits_air() && b.sends() == Some(way)) {
            if b.send == SendMode::Forward {
                sum += (b.angle as f32).to_radians().cos();
            }
            n += 1;
        }
        let mean = if n == 0 { 0.0 } else { sum / n as f32 };
        // Within about 3 degrees of straight: no side.
        if mean.abs() < 0.05 { 0.0 } else { mean.signum() }
    }

    /// The aerial strings (`AirString`): each aerial whose part 1 has a window (`acombo`) to a later part with boxes.
    fn work_out_air_strings(&self) -> Vec<AirString> {
        let mut out = Vec::new();
        for a in AERIALS {
            let combo = |part: &str| self.air_combo.iter().find(|(p, _, _, _)| p == part);
            let part_boxes = |part: &str| -> Vec<BoxData> {
                if part == a.name() {
                    self.boxes.iter().filter(|b| b.aerial == a && b.in_air()).map(|b| b.data).collect()
                } else {
                    self.air_part_boxes.iter().filter(|(p, b)| p == part && b.sit & SIT_AIR != 0).map(|(_, b)| *b).collect()
                }
            };
            // The parts in order, each with its offset into the string.
            let mut chain: Vec<(String, u32, Option<u32>)> = vec![(a.name().to_string(), 0, None)];
            while let Some((_, next, press, start)) = combo(&chain.last().unwrap().0) {
                if part_boxes(next).is_empty() || chain.iter().any(|(p, _, _)| p == next) || chain.len() > 4 {
                    break;
                }
                let at = chain.last().unwrap().1 + start;
                chain.last_mut().unwrap().2 = Some(*press);
                chain.push((next.clone(), at, None));
            }
            if chain.len() < 2 || part_boxes(a.name()).is_empty() {
                continue;
            }
            let last = chain.len() - 1;
            let (mut boxes, mut holds, mut chosen, mut ways) = (Vec::new(), Vec::new(), Vec::new(), Vec::new());
            let mut damage = (f32::MAX, 0.0f32);
            for (i, (part, at, _)) in chain.iter().enumerate() {
                for b in part_boxes(part) {
                    let hb = Hitbox { frame: b.hitbox.frame + at, ..b.hitbox };
                    boxes.push(hb);
                    if i == last {
                        chosen.push((hb.frame, hb.id));
                        damage = (damage.0.min(hb.damage), damage.1.max(hb.damage));
                        if let Some(w) = b.sends() {
                            ways.push(w);
                        }
                    } else {
                        holds.push(Hold { frame: hb.frame, id: hb.id, fkb: b.fkb, angle: b.angle, lr: b.lr() });
                    }
                }
            }
            let Some(&sends) = ways.iter().max_by_key(|w| ways.iter().filter(|x| x == w).count()) else { continue };
            boxes.sort_by_key(|b| (b.frame, b.id));
            holds.sort_by_key(|h| (h.frame, h.id));
            chosen.sort_unstable();
            chosen.dedup();
            let hit = Hit {
                aerial: a,
                sends,
                tier: 0,
                tiers: 1,
                damage,
                wanted_from: damage.0,
                wanted_below: f32::MAX,
                dealt_clear: true,
                split: false,
                string: true,
            };
            let parts = chain.iter().map(|(p, _, press)| (air_part_motion(p), *press)).collect();
            let starts = chain.iter().skip(1).map(|(_, at, _)| *at).collect();
            out.push(AirString { aerial: a, parts, starts, boxes, holds, chosen, hit });
        }
        out
    }

    /// An aerial's string (`AirString`), if it has one.
    pub fn air_string(&self, aerial: Aerial) -> Option<&AirString> {
        self.air_strings.iter().find(|s| s.aerial == aerial)
    }

    /// The jab string (`JabString`), from jab 1's window and the later parts' boxes: none without a jab 2.
    fn work_out_jab_string(&self) -> Option<JabString> {
        let window = |part: u32| self.jab_combo.iter().find(|w| w.part == part);
        let first = window(1).filter(|w| w.next)?;
        let part_boxes = |part: u32| -> Vec<&BoxData> {
            if part == 1 {
                self.ground_boxes.iter().filter(|b| b.mv == GroundMove::Jab && b.hits_air()).map(|b| &b.data).collect()
            } else {
                self.jab_part_boxes.iter().filter(|(p, b)| *p == part && b.sit & SIT_AIR != 0).map(|(_, b)| b).collect()
            }
        };
        if part_boxes(1).is_empty() || part_boxes(2).is_empty() {
            return None;
        }
        // The mod presses once a part's own frame reaches its window (`JabString::press_on`), so the next part starts a frame after.
        let mut starts = vec![JabString::press_on(first) + 1];
        if let Some(w) = window(2).filter(|w| w.next && !part_boxes(3).is_empty()) {
            starts.push(starts[0] + JabString::press_on(w) + 1);
        }
        let last = starts.len() as u32 + 1;
        let (mut boxes, mut holds, mut chosen) = (Vec::new(), Vec::new(), Vec::new());
        let mut damage = (f32::MAX, 0.0f32);
        let mut ways: Vec<Sends> = Vec::new();
        for part in 1..=last {
            let shift = if part == 1 { 0 } else { starts[part as usize - 2] };
            for b in part_boxes(part) {
                let hb = Hitbox { frame: b.hitbox.frame + shift, ..b.hitbox };
                boxes.push(hb);
                if part == last {
                    chosen.push((hb.frame, hb.id));
                    damage = (damage.0.min(hb.damage), damage.1.max(hb.damage));
                    if let Some(w) = b.sends() {
                        ways.push(w);
                    }
                } else {
                    holds.push(Hold { frame: hb.frame, id: hb.id, fkb: b.fkb, angle: b.angle, lr: b.lr() });
                }
            }
        }
        boxes.sort_by_key(|b| (b.frame, b.id));
        holds.sort_by_key(|h| (h.frame, h.id));
        chosen.sort_unstable();
        chosen.dedup();
        // The way most of the last part's boxes send.
        let sends = *ways.iter().max_by_key(|w| ways.iter().filter(|x| x == w).count())?;
        let hit = GroundHit {
            mv: GroundMove::Jab,
            sends,
            tier: 0,
            tiers: 1,
            damage,
            wanted_from: damage.0,
            wanted_below: f32::MAX,
            dealt_clear: true,
            split: false,
            string: true,
            late: false,
        };
        let windows = (1..last).filter_map(|p| window(p).copied()).collect();
        Some(JabString { windows, starts, boxes, holds, chosen, hit })
    }

    /// The hits of one ground move, by the way they send, then tier.
    pub fn ground_hits_of(&self, mv: GroundMove) -> impl Iterator<Item = &GroundHit> {
        self.ground_hits.iter().filter(move |h| h.mv == mv)
    }

    /// Whether the planner plans with a ground move: its motion's move flag is known (`gmotion`) and its movement matched every ground
    /// capture of it (`gcheck` within `GROUND_CHECK_WITHIN`), and it has boxes that can hit a target in the air (a move the generator
    /// left out has none).
    pub fn ground_planned(&self, mv: GroundMove) -> bool {
        let i = mv.index();
        self.ground_moves[i].is_some() && self.ground_check[i].map_or(false, |e| e <= GROUND_CHECK_WITHIN) && !self.ground_air[i].is_empty()
    }

    /// The planner's move for a ground hit: its boxes, the range it wants, its root motion and holds.
    /// Whether `name`'s boxes go the other way in depth facing left from the fighter's rule (`depth_flip`).
    fn flips(&self, name: &str) -> bool {
        self.depth_flip.iter().any(|m| m == name)
    }

    pub fn ground_attack(&self, hit: &GroundHit) -> Move<'_> {
        let [up, along] = &self.ground_root[hit.mv.index()];
        if let (true, Some(s)) = (hit.string, &self.jab_string) {
            return Move {
                boxes: &s.boxes,
                wanted_from: hit.wanted_from,
                wanted_below: hit.wanted_below,
                sends: hit.sends,
                root_up: up,
                root_along: along,
                holds: &s.holds,
                chosen: &s.chosen,
                through: true,
                then_clear: false, phys: None, flips: [&[], &[]], depth_flips: self.flips(hit.mv.name()),
            };
        }
        if hit.late {
            if let Some((_, _, own, holds)) = self.ground_late.iter().find(|(g, w, _, _)| *g == hit.mv && *w == hit.sends) {
                return Move {
                    boxes: self.ground_air_boxes(hit.mv),
                    wanted_from: hit.wanted_from,
                    wanted_below: hit.wanted_below,
                    sends: hit.sends,
                    root_up: up,
                    root_along: along,
                    holds,
                    chosen: own,
                    // Hit 2 alone counts too: hit 1 is a hold it may come through (`plan::held`, with the game's rule for a hit on a
                    // target already flying, `knockback::compose`), or miss.
                    through: false,
                    then_clear: false, phys: None, flips: [&[], &[]], depth_flips: self.flips(hit.mv.name()),
                };
            }
        }
        Move {
            boxes: self.ground_air_boxes(hit.mv),
            wanted_from: hit.wanted_from,
            wanted_below: hit.wanted_below,
            sends: hit.sends,
            root_up: up,
            root_along: along,
            holds: &self.ground_holds[hit.mv.index()],
            chosen: if hit.split {
                self.ground_chosen.iter().find(|(g, w, _)| *g == hit.mv && *w == hit.sends).map_or(&[], |(_, _, c)| c.as_slice())
            } else {
                &[]
            },
            through: false, then_clear: false, phys: None, flips: [&[], &[]], depth_flips: self.flips(hit.mv.name()),
        }
    }

    /// How a ground move moves the partner, for the planner (`plan::GroundMotion`).
    pub fn ground_motion(&self, mv: GroundMove) -> GroundMotion {
        let i = mv.index();
        let lead = if mv == GroundMove::Dtilt { DTILT_LEAD } else { 0 };
        if mv == GroundMove::DashGrab && !self.ground_moves[i].unwrap_or(false) {
            // No measured slide in the kit (`groot dash_grab`, from `gmotion dash_grab=1`): it slides on, braking
            // `catch_dash_brake_mul` times the ground brake (common.prc 1.6), carried as a start that lasts the whole grab. A stand-in:
            // Falcon's measured slide ignores the speed it starts at (PC lane gr1, 2026-11-22: out of slow dashes this came up to
            // 2.7 units short).
            return GroundMotion { kind: mv.kind(), moves: false, start: CATCH_DASH_SLIDE, start_brake: CATCH_DASH_BRAKE, lead: 0, reverses: false, first_step: 0.0, skip: 0, carry: None, rev: None, turn: None, wave: None, rev_on: None, detach: 0, jc_carry: None };
        }
        GroundMotion {
            kind: mv.kind(),
            moves: self.ground_moves[i].unwrap_or(false),
            start: self.ground_start[i],
            start_brake: SMASH_START_BRAKE,
            lead,
            // The angled forward tilts too: out of the run's turnaround they missed as the up and down tilts' model has it (7 of 7
            // of Mario's angled up, PC lane ang1, 2026-11-22).
            reverses: mv.straight() == GroundMove::Ftilt,
            first_step: self.ground_first[i],
            skip: 0,
            carry: self.ground_carry[i],
            rev: self.ground_rev[i],
            turn: self.ground_turn[i],
            wave: self.ground_wave[i],
            rev_on: None,
            detach: self.ground_detach[i],
            jc_carry: self.ground_jc[i],
        }
    }

    /// The planner's kit: this fighter's jumps and `attack`, its movement values and cut rise if the file has a `move` line, and the
    /// rest from `rest`: the double jump's earliest frames, the dash's timing, how a turn brakes, and the earliest attack frames.
    /// Without a `move` line the movement values and the cut rise (`cut_rise`, `gravity`) are `rest`'s too.
    pub fn kit<'a>(&'a self, attack: Move<'a>, rest: &Kit<'a>) -> Kit<'a> {
        let base = Kit {
            // The slingshot: measured for Zelda only (`zelda::ZELDA_RUN_TURN_*`); the mod sets it.
            sling_room: 0.0,
            run_turn_brake: 0.0,
            run_turn_speed: 0.0,
            sling_min_run: 0,
            hop: &self.full_hop,
            short_hop: &self.short_hop,
            double_rise: self.double_rise,
            air_gravity: self.air_gravity,
            fall_cap: self.fall_cap,
            attack,
            depth_turns: self.depth_turns,
            ..*rest
        };
        match self.movement {
            Some(m) => Kit {
                jump_squat: m.jump_squat,
                double_speed: m.double_speed,
                double_accel: m.double_accel,
                drift: m.drift,
                ground_brake: m.ground_brake,
                jump_keeps: m.jump_keeps,
                dash_speed: m.dash_speed,
                run_speed: m.run_speed,
                run_accel: m.run_accel,
                turn_brake: m.turn_brake.unwrap_or(rest.turn_brake),
                dash_run: m.ground.dash_run.unwrap_or(rest.dash_run),
                turn_dash_run: m.ground.turn_dash_run.unwrap_or(rest.turn_dash_run),
                dash_len: m.ground.dash_len.unwrap_or(rest.dash_len),
                turn_dash_len: m.ground.turn_dash_len.unwrap_or(rest.turn_dash_len),
                turn_len: m.ground.turn_len.unwrap_or(rest.turn_len),
                lead_dashes: rest.lead_dashes,
                run_accel_stick: m.run_accel_mul.unwrap_or(0.0),
                dash_brake: m.ground.dash_brake.unwrap_or(m.ground_brake),
                dash_brake_from: m.ground.dash_brake_from.unwrap_or(0),
                turn_dash_lag: m.ground.turn_dash_lag.unwrap_or(rest.turn_dash_lag),
                // A move line without it: no fast fall, rather than `rest`'s.
                dive_speed: m.dive_speed.unwrap_or(0.0),
                fast_fall: crate::plan::FastFall::Auto,
                aerial_rise: &self.aerial_rise,
                run_start: &self.run_start,
                run_hold: self.run_hold,
                run_lerp: self.run_lerp,
                turn_run: &self.turn_run,
                turn_run_f: &self.turn_run_f,
                walk: if self.walk.is_empty() { rest.walk } else { &self.walk },
                double_anim: DoubleAnim {
                    up: [&self.double_up[0], &self.double_up[1]],
                    along: [&self.double_along[0], &self.double_along[1]],
                    lift: self.double_lift,
                    air_vy: self.double_air_vy,
                    root: [&self.double_root[0], &self.double_root[1]],
                },
                cut_rise: &self.cut_rise,
                gravity: self.air_gravity,
                ..base
            },
            None => base,
        }
    }

    fn work_out_hits(&mut self) {
        for a in ALL_AIR {
            let air: Vec<&BoxData> = self.boxes.iter().filter(|b| b.aerial == a && b.in_air()).map(|b| &b.data).collect();
            let (found, skipped, chosen) = tiers(&air, &[FRESH_DAMAGE, FRESH_DAMAGE * SHORT_HOP_DAMAGE], false);
            self.hits.extend(found.iter().map(|t| Hit::from(a, t)));
            self.skipped.extend(skipped.into_iter().map(|why| (a, why)));
            self.chosen.extend(chosen.into_iter().map(|(way, own)| (a, way, own)));
        }
        for g in GROUND_MOVES {
            let air: Vec<&BoxData> = self.ground_boxes.iter().filter(|b| b.mv == g && b.hits_air()).map(|b| &b.data).collect();
            let (found, skipped, chosen) = tiers(&air, &[FRESH_DAMAGE], true);
            self.ground_hits.extend(found.iter().map(|t| GroundHit {
                mv: g,
                sends: t.sends,
                tier: t.tier,
                tiers: t.tiers,
                damage: t.damage,
                wanted_from: t.wanted_from,
                wanted_below: t.wanted_below,
                dealt_clear: t.dealt_clear,
                split: t.split,
                string: false,
                late: false,
            }));
            self.ground_skipped.extend(skipped.into_iter().map(|why| (g, why)));
            self.ground_chosen.extend(chosen.into_iter().map(|(way, own)| (g, way, own)));
            // A grab's hit: the target in front of the partner (`Sends::Front`), whatever way its stand-in launch reads.
            if matches!(g, GroundMove::Grab | GroundMove::DashGrab | GroundMove::PivotGrab) {
                for h in self.ground_hits.iter_mut().filter(|h| h.mv == g) {
                    h.sends = Sends::Front;
                }
            }
            if let Some((hit, own, holds)) = late_hit(g, &air) {
                // Only where its way's tiers didn't already plan the last window (they were skipped, as Captain Falcon's up smash's).
                let planned = self.ground_hits.iter().any(|h| h.mv == g && h.sends == hit.sends && !h.late && hit.damage.0 >= h.wanted_from && hit.damage.0 < h.wanted_below);
                if !planned {
                    self.ground_late.push((g, hit.sends, own, holds));
                    self.ground_hits.push(hit);
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const TINY: &str = "\
# a made-up fighter
fighter tiny kind=99
full_hop 2 3.5 4.5 5 5 4.5 3.5 2 0.5
short_hop 1 1.5 1.5 1 0.5
double_jump shows=2 status=12 2 3.5 5.5 7.25 8.75 10 11 11.75 12.25 12.5 12.5
box fair f=3 id=0 x=5 y=4 to=0,0 r=2 dmg=20 ang=361 kbg=90 fkb=0 bkb=20 send=forward sit=0x3 status=54
box fair f=3 id=1 x=3 y=4 to=0,0 r=3 dmg=4 ang=361 kbg=80 fkb=0 bkb=5 send=forward sit=0x3 status=54
box fair f=4 id=1 x=3 y=4 to=0,0 r=3 dmg=4 ang=361 kbg=80 fkb=0 bkb=5 send=forward sit=0x3 status=54
box nair f=2 id=0 x=3 y=3 to=2,0 r=1 dmg=1.5 ang=367 kbg=100 fkb=0 bkb=20 send=pos sit=0x2 status=54
box nair f=2 id=1 x=3 y=3 to=0,0 r=4 dmg=3 ang=70 kbg=80 fkb=0 bkb=50 send=pos sit=0x1 status=54
box nair f=6 id=0 x=3 y=3 to=0,0 r=5 dmg=6 ang=361 kbg=100 fkb=0 bkb=30 send=pos sit=0x3 status=54
box dair f=9 id=0 x=0 y=0 to=0,0 r=5 dmg=2 ang=270 kbg=100 fkb=0 bkb=20 send=pos sit=0x3 status=24
";

    #[test]
    fn fighter_kit_fits_the_fighter_hooks_stack_budget() {
        let bytes = std::mem::size_of::<FighterKit>();
        assert!(bytes <= 8192, "fighter kit grew to {bytes} bytes");
        let mut k = FighterKit::parse(TINY).unwrap();
        k.ground_rev[GROUND_MOVE_COUNT - 1] = Some(RevSpecial {
            turn: 1, g: RevPath::NONE, d: RevPath::NONE, r: RevPath::NONE,
        });
        assert!(k.ground_turn[GROUND_MOVE_COUNT - 1].is_none());
        assert!(k.ground_wave[GROUND_MOVE_COUNT - 1].is_none());
    }

    #[test]
    fn a_kit_file_reads_its_jumps_and_works_out_the_double_jump() {
        let k = FighterKit::parse(TINY).unwrap();
        assert_eq!((k.name.as_str(), k.kind), ("tiny", 99));
        assert_eq!(k.full_hop.len(), 9);
        assert_eq!(k.fall_cap, 1.5);
        // Shows on airborne frame 2 at 3.5, rises 2 on the next, then 0.25 less each frame.
        assert_eq!((k.double_rise, k.air_gravity), (2.0, 0.25));
    }

    #[test]
    fn boxes_that_cant_hit_in_the_air_or_come_after_the_aerial_are_left_out() {
        let k = FighterKit::parse(TINY).unwrap();
        assert_eq!(k.air_boxes(Aerial::Nair).iter().map(|b| (b.frame, b.id)).collect::<Vec<_>>(), [(2, 0), (6, 0)]);
        assert!(k.air_boxes(Aerial::Dair).is_empty());
    }

    #[test]
    fn a_sweet_spot_and_a_late_hit_are_two_moves_and_a_multi_hit_none() {
        let k = FighterKit::parse(TINY).unwrap();
        let fair: Vec<_> = k.hits_of(Aerial::Fair).collect();
        assert_eq!(fair.len(), 2);
        assert_eq!((fair[0].sends, fair[0].tier, fair[0].damage), (Sends::Ahead, 0, (4.0, 4.0)));
        assert_eq!((fair[1].tier, fair[1].damage, fair[1].wanted_from), (1, (20.0, 20.0), 12.0));
        let nair: Vec<_> = k.hits_of(Aerial::Nair).collect();
        assert_eq!(nair.len(), 1);
        assert_eq!((nair[0].sends, nair[0].wanted_from, nair[0].wanted_below), (Sends::Away, 3.75, f32::MAX));
        assert!(nair[0].dealt_clear);
        // Its autolink box holds: the planner's move knows it (`plan::Move::holds`).
        assert_eq!(k.attack(nair[0]).holds, [Hold { frame: 2, id: 0, fkb: 0.0, angle: 367, lr: Lr::Position }]);
        assert!(k.attack(fair[0]).holds.is_empty());
    }

    #[test]
    fn a_meteor_and_a_box_sending_up_at_the_same_damage_are_two_hits() {
        // Captain Falcon's down air as his kit has it: 14% at 270 on the foot (box 0), 14% at 361 on the leg (box 1), frames 16 to
        // 18; and an up air whose 9% boxes send at 80 and 45, which DI can't tell apart.
        let mut text = String::from(
            "fighter t kind=97\nfull_hop 2 3.5 4.5 5 5 4.5 3.5 2 0.5\nshort_hop 1 1.5 1.5 1 0.5\n\
             double_jump shows=2 status=12 2 3.5 5.5 7.25 8.75 10 11 11.75 12.25 12.5 12.5\n",
        );
        for f in 16..=18 {
            text += &format!("box dair f={f} id=0 x=0 y=-4 to=0,0 r=4 dmg=14 ang=270 kbg=80 fkb=0 bkb=20 send=pos sit=0x3 status=54\n");
            text += &format!("box dair f={f} id=1 x=1 y=1 to=0,0 r=4 dmg=14 ang=361 kbg=60 fkb=0 bkb=20 send=pos sit=0x3 status=54\n");
        }
        text += "box uair f=7 id=0 x=0 y=9 to=0,0 r=4 dmg=9 ang=80 kbg=80 fkb=0 bkb=30 send=pos sit=0x3 status=54\n";
        text += "box uair f=7 id=1 x=3 y=8 to=0,0 r=4 dmg=9 ang=45 kbg=80 fkb=0 bkb=30 send=pos sit=0x3 status=54\n";
        let k = FighterKit::parse(&text).unwrap();
        let dair: Vec<&Hit> = k.hits_of(Aerial::Dair).collect();
        assert_eq!(dair.iter().map(|h| (h.sends, h.split)).collect::<Vec<_>>(), [(Sends::Away, true), (Sends::Down, true)]);
        let boxes = k.air_boxes(Aerial::Dair);
        let wanted = |h: &Hit| boxes.iter().filter(|b| k.attack(h).wants(b)).map(|b| (b.frame, b.id)).collect::<Vec<_>>();
        assert_eq!(wanted(dair[0]), [(16, 1), (17, 1), (18, 1)]);
        assert_eq!(wanted(dair[1]), [(16, 0), (17, 0), (18, 0)]);
        assert!(k.skipped.iter().all(|(a, _)| *a != Aerial::Dair), "{:?}", k.skipped);
        // 80 and 45 both send up: left out as before.
        assert_eq!(k.hits_of(Aerial::Uair).count(), 0);
        assert!(k.skipped.iter().any(|(a, why)| *a == Aerial::Uair && why.contains("does as much")), "{:?}", k.skipped);
    }

    #[test]
    fn only_holds_that_drag_are_planned_through() {
        // Each aerial: early boxes on the frames given (kbg 25 bkb 50 at 74 degrees unless said), then a 6% launcher on frame 20.
        let kit = |early: &[(u32, &str)]| {
            let mut text = String::from("fighter t kind=98
full_hop 2 3.5 4.5 5 5 4.5 3.5 2 0.5
short_hop 1 1.5 1.5 1 0.5
double_jump shows=2 status=12 2 3.5 5.5 7.25 8.75 10 11 11.75 12.25 12.5 12.5
");
            for (f, rest) in early {
                let rest = if rest.is_empty() { "ang=74 kbg=25 fkb=0" } else { rest };
                text.push_str(&format!("box nair f={f} id=1 x=3 y=4 to=0,0 r=3 dmg=4 {rest} bkb=50 send=forward sit=0x3 status=54
"));
            }
            text.push_str("box nair f=20 id=0 x=3 y=4 to=0,0 r=5 dmg=6 ang=361 kbg=120 fkb=0 bkb=45 send=forward sit=0x3 status=54
");
            let k = FighterKit::parse(&text).unwrap();
            let hit = *k.hits_of(Aerial::Nair).next().unwrap();
            k.attack(&hit).holds.len()
        };
        // Captain Falcon's neutral air: one kick of 2 frames, then the last hit: separate hits.
        assert_eq!(kit(&[(7, ""), (8, "")]), 0);
        // Two kicks: still separate.
        assert_eq!(kit(&[(7, ""), (8, ""), (12, ""), (13, "")]), 0);
        // An autolink kick, or one with fixed knockback, links into the last hit (Link's forward air, Fox's up air): a drag.
        assert_eq!(kit(&[(7, "ang=367 kbg=25 fkb=0"), (8, "ang=367 kbg=25 fkb=0")]), 2);
        assert_eq!(kit(&[(7, "ang=74 kbg=100 fkb=40")]), 1);
        // A loop of three (Mario's down air), or one window longer than SEPARATE_HIT_FRAMES re-hitting (Bowser Jr.'s): drags.
        assert_eq!(kit(&[(5, ""), (8, ""), (11, "")]), 3);
        assert_eq!(kit(&(5..15).map(|f| (f, "")).collect::<Vec<_>>()), 10);
    }

    #[test]
    fn each_box_sends_by_its_mode_and_angle() {
        let b = |send, angle| BoxData {
            hitbox: Hitbox { frame: 1, id: 0, forward: 0.0, up: 0.0, radius: 1.0, damage: 5.0, kbg: 90.0, bkb: 10.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
            angle,
            fkb: 0.0,
            send,
            sit: 3,
            ground: false,
            launches: false,
        }
        .sends();
        assert_eq!(b(SendMode::Forward, 361), Some(Sends::Ahead));
        assert_eq!(b(SendMode::Back, 30), Some(Sends::Behind));
        assert_eq!(b(SendMode::Back, 150), Some(Sends::Ahead));
        assert_eq!(b(SendMode::Pos, 361), Some(Sends::Away));
        assert_eq!(b(SendMode::Pos, 132), None);
        assert_eq!(b(SendMode::Pos, 75), Some(Sends::Up));
        assert_eq!(b(SendMode::Forward, 280), Some(Sends::Down));
        assert_eq!(b(SendMode::Lr, 45), None);
    }

    #[test]
    fn an_aerial_string_shifts_each_part_by_when_it_starts_and_wants_the_last() {
        // Sora's neutral air (cast_ground.py, 2026-11-22): part 2 starts at part 1's frame 23, part 3 at part 2's 19.
        let b = |mv: &str, f: u32, id: u32, dmg: f32, ang: u32, send: &str| {
            format!("gbox {mv} f={f} mf={} id={id} x=5 y=5 to=0,0 z=0,0 r=3 dmg={dmg} ang={ang} kbg=88 fkb=0 bkb=68 send={send} sit=0x3\n", f - 1)
        };
        let text = format!(
            "{TINY}\n{}{}acombo nair next=nair2 press=16 start=23\nacombo nair2 next=nair3 press=12 start=19\n",
            b("nair2", 5, 0, 3.5, 84, "forward"),
            b("nair3", 9, 0, 6.8, 68, "pos")
        );
        let k = FighterKit::parse(&text).unwrap();
        let s = k.air_string(Aerial::Nair).expect("a neutral air string");
        assert_eq!(s.starts, [23, 42]);
        assert_eq!(s.parts.iter().map(|(m, p)| (m.as_str(), *p)).collect::<Vec<_>>(),
                   [("attack_air_n", Some(16)), ("attack_air_n2", Some(12)), ("attack_air_n3", None)]);
        assert_eq!(s.chosen, [(51, 0)]);
        assert!(s.boxes.iter().any(|b| b.frame == 28) && s.holds.iter().any(|h| h.frame == 28));
        assert!(s.hit.string && s.hit.sends == Sends::Away);
        assert!(k.attack(&s.hit).through);
        assert!(k.air_string(Aerial::Fair).is_none());
    }

    #[test]
    fn the_jab_string_shifts_each_part_by_when_it_starts_and_wants_the_last() {
        // Captain Falcon's (cast_ground.py, 2026-11-22): jab 1 on frame 3, jab 2 on 5, jab 3 on 6; jab 2 pressed from frame 4 of jab 1,
        // jab 3 from 7 of jab 2 but past the rapid jab's window (7 to 10).
        let b = |mv: &str, f: u32, id: u32, dmg: f32, bkb: u32| {
            format!("gbox {mv} f={f} mf={} id={id} x=10 y=10 to=0,0 z=0,0 r=3 dmg={dmg} ang=361 kbg=25 fkb=0 bkb={bkb} send=forward sit=0x3\n", f - 1)
        };
        let text = format!(
            "{TINY}\n{}{}{}{}gcombo jab next=jab2 from=4 nohit=0 rapid=-\ngcombo jab2 next=jab3 from=7 nohit=0 rapid=7-10\n",
            b("jab", 3, 0, 1.5, 20), b("jab2", 5, 0, 1.5, 20), b("jab3", 6, 0, 5.0, 70), b("jab3", 6, 1, 5.0, 70)
        );
        let k = FighterKit::parse(&text).unwrap();
        let s = k.jab_string.as_ref().expect("a jab string");
        assert_eq!(s.starts, [5, 16]);
        assert_eq!(s.boxes.iter().map(|b| b.frame).collect::<Vec<_>>(), [3, 10, 22, 22]);
        assert_eq!(s.holds.iter().map(|h| h.frame).collect::<Vec<_>>(), [3, 10]);
        assert_eq!(s.chosen, [(22, 0), (22, 1)]);
        assert!(s.hit.string && s.hit.sends == Sends::Ahead && s.hit.damage == (5.0, 5.0));
        let m = k.ground_attack(&s.hit);
        assert!(m.through && m.boxes.len() == 4);
        // Without jab 3, the string ends with jab 2 (Fox's: jab 2 leads into the rapid jab).
        let text = format!("{TINY}\n{}{}gcombo jab next=jab2 from=4 nohit=0 rapid=-\n", b("jab", 3, 0, 1.5, 20), b("jab2", 5, 0, 1.5, 20));
        let k = FighterKit::parse(&text).unwrap();
        assert_eq!(k.jab_string.unwrap().starts, [5]);
    }

    #[test]
    fn an_up_or_down_ground_hit_leans_the_way_its_angle_does_along_its_facing() {
        // Captain Falcon's up tilt box (285, forward), and the same at 255, 270, and 285 by position.
        let line = |mv: &str, ang: u32, send: &str| {
            format!("gbox {mv} f=14 mf=16 id=1 x=2.952 y=25.745 to=0,0 z=-0.5,-0.5 r=3.5 dmg=11 ang={ang} kbg=90 fkb=0 bkb=22 send={send} sit=0x2\n")
        };
        let text = format!("{TINY}\n{}{}{}{}", line("utilt", 285, "forward"), line("dtilt", 255, "forward"), line("usmash", 270, "forward"),
                           line("dsmash", 285, "pos"));
        let k = FighterKit::parse(&text).unwrap();
        assert_eq!(k.ground_lean(GroundMove::Utilt, Sends::Down), 1.0);
        assert_eq!(k.ground_lean(GroundMove::Dtilt, Sends::Down), -1.0);
        assert_eq!(k.ground_lean(GroundMove::Usmash, Sends::Down), 0.0);
        assert_eq!(k.ground_lean(GroundMove::Dsmash, Sends::Down), 0.0);
    }

    #[test]
    fn each_generated_kit_reads_as_its_kind_with_moves_movement_and_jostle_boxes() {
        for (kind, _, _) in GENERATED_KIT_FILES {
            let k = FighterKit::parse(&generated_kit_file(kind).unwrap()).unwrap();
            assert_eq!(k.kind, kind, "{}", k.name);
            assert!(!k.hits.is_empty(), "{}", k.name);
            assert!(k.movement.is_some(), "{}", k.name);
            for t in ["jump_f", "fall", "double_f", "nair", "fair", "bair", "uair", "dair"] {
                assert!(!k.jostle_table(t).is_empty(), "{} {t}", k.name);
            }
        }
        assert_eq!(generated_kit_file(17), None);
    }

    #[test]
    fn zeldas_jostle_lines_from_the_general_generator_are_her_tables() {
        use crate::zelda_jostle_data::*;
        let text = format!("{}{}", include_str!("../kits/generated/zelda.kit"), include_str!("../kits/generated/zelda.jostle"));
        let k = FighterKit::parse(&text).unwrap();
        let tables: [(&str, &[[f32; 4]]); 11] = [
            ("jump_f", &ZELDA_JOSTLE_JUMP_F),
            ("jump_b", &ZELDA_JOSTLE_JUMP_B),
            ("double_f", &ZELDA_JOSTLE_DOUBLE_F),
            ("double_b", &ZELDA_JOSTLE_DOUBLE_B),
            ("fall", &ZELDA_JOSTLE_FALL),
            ("fall_aerial", &ZELDA_JOSTLE_FALL_AERIAL),
            ("nair", &ZELDA_JOSTLE_NAIR),
            ("fair", &ZELDA_JOSTLE_FAIR),
            ("bair", &ZELDA_JOSTLE_BAIR),
            ("uair", &ZELDA_JOSTLE_UAIR),
            ("dair", &ZELDA_JOSTLE_DAIR),
        ];
        for (name, table) in tables {
            assert_eq!(k.jostle_table(name), table, "{name}");
        }
        assert!(k.jostle_table("nothing").is_empty());
    }

    #[test]
    fn a_turns_brake_comes_from_the_walk_acceleration_when_the_move_line_has_it() {
        // Zelda's params (docs/PARTNER_TURN.md): her walk acceleration at the turn's stick is 0.2042, 0.088 over her ground brake.
        let line = "move jump_squat=6 double_speed=0.9 double_accel=0.065 drift_accel=0.065 drift_max=0.96 drift_brake=0.005 \
                    ground_brake=0.116 jump_keeps=0.7 dash_speed=1.958 run_speed=1.43 run_accel=0.1733";
        let with = format!("{line} walk_accel_mul=0.21 walk_accel_add=0.105");
        let base = include_str!("../kits/generated/zelda.kit");
        let swap = |m: &str| base.lines().map(|l| if l.starts_with("move ") { m } else { l }).collect::<Vec<_>>().join("\n");
        let k = FighterKit::parse(&swap(&with)).unwrap();
        assert_eq!(k.movement.unwrap().turn_brake, Some(0.0882));
        assert_eq!(FighterKit::parse(&swap(line)).unwrap().movement.unwrap().turn_brake, None);
    }

    #[test]
    fn a_move_in_depth_flip_goes_the_other_way_from_the_fighters_depth_rule() {
        // King K. Rool (PC lane logs, 2026-11-23): mirrored facing left, but his neutral air's depth turns (278 boxes of 278).
        let line = "move jump_squat=6 double_speed=0.9 double_accel=0.065 drift_accel=0.065 drift_max=0.96 drift_brake=0.005 \
                    ground_brake=0.116 jump_keeps=0.7 dash_speed=1.958 run_speed=1.43 run_accel=0.1733";
        let base = include_str!("../kits/generated/zelda.kit");
        let swap = |m: &str| base.lines().map(|l| if l.starts_with("move ") { m } else { l }).collect::<Vec<_>>().join("\n");
        let k = FighterKit::parse(&swap(&format!("{line} depth_flip=nair,dsmash"))).unwrap();
        assert_eq!(k.depth_flip, vec!["nair".to_string(), "dsmash".to_string()]);
        for h in &k.hits {
            assert_eq!(k.attack(h).depth_flips, h.aerial == Aerial::Nair, "{:?}", h.aerial);
        }
        assert!(FighterKit::parse(&swap(line)).unwrap().depth_flip.is_empty());
    }

    #[test]
    fn the_move_line_gives_the_ground_timings_and_zeldas_stand_in_otherwise() {
        // Sonic's (cast_ground_move.py, milestone 3): his dash brakes at twice his ground_brake.
        let line = "move jump_squat=4 double_speed=0.9 double_accel=0.065 drift_accel=0.065 drift_max=0.96 drift_brake=0.005 \
                    ground_brake=0.138 jump_keeps=0.7 dash_speed=2.31 run_speed=3.85 run_accel=0.209";
        let with = format!("{line} dash_run=10 turn_dash_run=12 dash_len=37 turn_dash_len=39 turn_len=11 dash_brake=0.276                             dash_brake_from=15 turn_dash_lag=1 run_start=3,3.0185,3.0365 run_hold=3.1 run_lerp=0.0217");
        let base = include_str!("../kits/generated/zelda.kit");
        let swap = |m: &str| base.lines().map(|l| if l.starts_with("move ") { m } else { l }).collect::<Vec<_>>().join("\n");
        let k = FighterKit::parse(&swap(&with)).unwrap();
        let kit = k.kit(k.attack(&k.hits[0]), &crate::zelda::ZELDA_KIT);
        assert_eq!((kit.dash_run, kit.turn_dash_run, kit.dash_len, kit.turn_dash_len, kit.turn_len), (10, 12, 37, 39, 11));
        assert_eq!((kit.dash_brake, kit.dash_brake_from, kit.turn_dash_lag), (0.276, 15, 1));
        assert_eq!((kit.run_start, kit.run_hold, kit.run_lerp), (&[3.0, 3.0185, 3.0365][..], 3.1, 0.0217));
        // Without them: Zelda's timings, and the let-go dash brakes at the fighter's own ground_brake.
        let k = FighterKit::parse(&swap(line)).unwrap();
        let kit = k.kit(k.attack(&k.hits[0]), &crate::zelda::ZELDA_KIT);
        assert_eq!((kit.dash_run, kit.dash_len, kit.turn_len), (15, 37, 11));
        assert_eq!((kit.dash_brake, kit.turn_dash_lag), (0.138, 2));
    }

    #[test]
    fn the_move_line_gives_the_double_jumps_animation() {
        let line = "move jump_squat=7 double_speed=0.9 double_accel=0.04 drift_accel=0.04 drift_max=0.89 drift_brake=0.01 \
                    ground_brake=0.115 jump_keeps=0.75 dash_speed=1.58 run_speed=1.55 run_accel=0.15 aerial_rise=0,0.5 \
                    double_up=0.0133,0.0541 double_up_back=0.0619 double_along_back=0,-0.0167 double_root=0,1.5 double_lift=1 \
                    double_air_vy=2.1325";
        let base = include_str!("../kits/generated/zelda.kit");
        let swap = |m: &str| base.lines().map(|l| if l.starts_with("move ") { m } else { l }).collect::<Vec<_>>().join("\n");
        let k = FighterKit::parse(&swap(line)).unwrap();
        let kit = k.kit(k.attack(&k.hits[0]), &crate::zelda::ZELDA_KIT);
        let a = kit.double_anim;
        assert_eq!((a.up[0], a.up[1], a.along[0], a.along[1]), (&[0.0133, 0.0541][..], &[0.0619][..], &[][..], &[0.0, -0.0167][..]));
        assert_eq!((a.root[0], a.root[1], a.lift, a.air_vy), (&[0.0, 1.5][..], &[][..], true, 2.1325));
        assert_eq!((kit.aerial_rise, kit.double_shown, kit.double_back), (&[0.0, 0.5][..], 0, false));
        // Without them, a double jump of params only.
        let plain = FighterKit::parse(base).unwrap();
        let p = plain.kit(plain.attack(&plain.hits[0]), &crate::zelda::ZELDA_KIT).double_anim;
        assert!(p.up[0].is_empty() && p.root[1].is_empty() && !p.lift && p.air_vy == 0.0);
    }
}
