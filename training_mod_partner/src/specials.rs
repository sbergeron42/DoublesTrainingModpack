//! Zelda's specials in the return, from standing: Din's Fire and Phantom Slash. Both throw their boxes away from her on a path
//! that's fixed once they're pressed, so a plan is just when to press and, for Din's Fire, when to let go (the fireball's age) and
//! which way to steer it, or for Phantom Slash, when to press again (which picks the Phantom's attack). Their boxes are checked
//! against the target's predicted flight the way the aerials' are (`plan`): the first frame a box meets the target decides the hit,
//! the lowest id of those meeting it wins, and the hit must give more hitstun than the target has left.
//!
//! Everything comes from Zelda's files (`zelda_specials_data`, generated from her param file, the scripts and the Phantom's
//! skeleton and animations) except what's marked measured: the fireball's and the Phantom's starting places, and when each shows
//! after its press (Switch 1, 13.0.5; SSBU Reversing Agent docs/PARTNER_SPECIALS.md).
//!
//! Offsets count from the frame the plan is made on, as in `plan`: an input applied on offset t was published on t - 1.

use crate::plan::{hitstun, Hitbox, Miss, Plan, Target, HURT_CORE, HURT_ENVELOPE, LAND_MARGIN, SHAPE_SLACK, STUN_MARGIN, WANTED_MARGIN};
use crate::kit::GroundMove;
use crate::zelda_specials_data::*;

/// The special a plan uses.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Special {
    DinsFire,
    Phantom,
    FaroresWind,
    NayrusLove,
}

/// A special's plan. Offsets are the frames its inputs are applied on (published the frame before).
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct SpecialPlan {
    pub special: Special,
    /// The special's press (with the stick forward for Din's Fire, down for Phantom Slash).
    pub press_on: u32,
    /// Din's Fire: the button let go of (it was held from the press). Phantom Slash: the special pressed again for one frame, or 0
    /// for none (the Phantom builds to full and attacks by itself).
    pub second_on: u32,
    /// Din's Fire: the stick held up (1) or down (-1) from the press to the let-go, steering the fireball; 0 neutral.
    pub steer: i8,
    /// Farore's Wind: the stick held from the frame after the press to `FW_STICK_UNTIL` frames after it (world x, up), which
    /// sets the warp; (0, 0) warps straight up.
    pub stick: (i8, i8),
    /// Din's Fire: the fireball's age when it goes off. Phantom Slash: the Phantom's charge.
    pub age_or_charge: u32,
    /// The offset of the planned hit, the box that makes it, and the hit's damage before the 1.05 for a fresh move.
    pub hit_on: u32,
    pub id: u32,
    pub damage: f32,
    /// How safe the hit is, as `plan::Plan::margin`: how deep the box reaches in, and for a hit that sends away from the
    /// Phantom, how far the target is past it. Negative for a predicted miss.
    pub margin: f32,
    /// The box the plan expects (`id`, with its `damage`) is the one meeting the target as guessed, or, if that one isn't `deep`
    /// and the smaller hurtbox meets another kind first, that other one.
    ///
    /// Whether it's still a good hit by the same kind of box (its damage and knockback) with the target's hurtbox as large as
    /// `HURT_ENVELOPE` (known hurtboxes grown by `SHAPE_SLACK`), and as small as `HURT_CORE` (shrunk by it), as the aerials'
    /// `robust` and `deep`. Din's Fire's sweet spot needs both to be counted on: on the Switch a plan for it with 1.13 units of
    /// margin, good only as predicted, got the sour spot in 30 of 30 reps (Mario at 133%, 2026-11-13).
    pub robust: bool,
    pub deep: bool,
}

/// What a special plan found: the plan, and if it misses, why.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct SpecialPlanned {
    pub plan: SpecialPlan,
    pub miss: Option<Miss>,
}

/// How many frames past the earliest one the press may wait.
pub const SPECIAL_MAX_WAIT: u32 = 45;

impl Special {
    /// Zelda's special in one of the four Specials of the Return Moves page (TAIGA-1-US-41): Nayru's Love is her Neutral Special,
    /// Din's Fire her Side, Farore's Wind her Up, Phantom Slash her Down.
    pub fn of_slot(slot: GroundMove) -> Option<Special> {
        match slot {
            GroundMove::SpecialN => Some(Special::NayrusLove),
            GroundMove::SpecialS => Some(Special::DinsFire),
            GroundMove::SpecialHi => Some(Special::FaroresWind),
            GroundMove::SpecialLw => Some(Special::Phantom),
            _ => None,
        }
    }

    /// The Special it is (`of_slot`'s other way).
    pub fn slot(self) -> GroundMove {
        match self {
            Special::NayrusLove => GroundMove::SpecialN,
            Special::DinsFire => GroundMove::SpecialS,
            Special::FaroresWind => GroundMove::SpecialHi,
            Special::Phantom => GroundMove::SpecialLw,
        }
    }
}

/// A special's hits that the Return Moves page can choose (TAIGA-1-US-41, the user: "allow it to specify between sweet/soft hit"),
/// in the page's order, as `hit_index` numbers them: Din's Fire's blast's sweet (id 0) and sour (id 1) spot, the Phantom's five
/// attacks (`PHANTOM_FORMS`), Farore's Wind's reappear and Nayru's Love's last hit, each by its centre (id 0) and edge (id 1).
pub fn hit_names(special: Special) -> &'static [&'static str] {
    match special {
        Special::DinsFire => &["Sweet Spot", "Sour Spot"],
        Special::Phantom => &["Kick", "Punch", "Slash", "Heavy Slash", "Full Slash"],
        Special::FaroresWind | Special::NayrusLove => &["Center", "Edge"],
    }
}

/// A `hit_names` hit's damage before the 1.05 for a fresh move; None for Din's Fire's, which grows with the fireball's age.
pub fn hit_damage(special: Special, i: usize) -> Option<f32> {
    match special {
        Special::DinsFire => None,
        Special::Phantom => PHANTOM_FORMS.get(i).and_then(|f| f.first()).map(|b| b.damage),
        Special::FaroresWind => FW_REAPPEAR_BOXES.get(i).map(|b| b.damage),
        Special::NayrusLove => NAYRU_FINISH.get(i).map(|b| b.damage),
    }
}

/// Which of `hit_names` a plan's hit is: by its box for Din's Fire, Farore's Wind and Nayru's Love, by the Phantom's attack.
pub fn hit_index(p: &SpecialPlan) -> usize {
    match p.special {
        Special::Phantom => phantom_form(phantom_attacks_at(p)).1,
        _ => (p.id as usize).min(1),
    }
}

/// The hits a plan may land with, a bit per `hit_index` (0: any), while `with_wanted` runs. One for the process, not a thread local
/// (the mod has none, and the plugin's target may not keep them): a rep plans one forced special at a time, and Auto plans none
/// under a mask.
static WANTED: core::sync::atomic::AtomicU32 = core::sync::atomic::AtomicU32::new(0);

/// Runs a search keeping to the hits in `mask` (a bit per `hit_index`; 0 for any, as Auto): a plan landing another hit counts as a
/// miss by the wrong box. The menu's choice for a Special (TAIGA-1-US-41).
pub fn with_wanted<R>(mask: u32, search: impl FnOnce() -> R) -> R {
    use core::sync::atomic::Ordering::Relaxed;
    WANTED.store(mask, Relaxed);
    let out = search();
    WANTED.store(0, Relaxed);
    out
}

/// Whether a good plan's hit is one `with_wanted` keeps to.
fn wanted(p: &SpecialPlan) -> bool {
    let mask = WANTED.load(core::sync::atomic::Ordering::Relaxed);
    mask == 0 || mask & (1 << hit_index(p)) != 0
}

// Din's Fire (measured, Switch 1): the fireball shows 13 frames after the press is applied, this far ahead of and above her on the
// ground; a let-go applied on R ends it on R + 1; the blast's boxes are up from 13 frames after its last frame, for 6.
const DEIN_BALL_FROM: u32 = 13;
const DEIN_BALL_FORWARD: f32 = 9.494;
const DEIN_BALL_UP: f32 = 14.737;
/// The youngest it can go off at: `no_bang` (18) frames old, then the next.
pub const DEIN_YOUNGEST: u32 = 19;
const DEIN_BLAST_AFTER: u32 = 13;
const DEIN_BLAST_FRAMES: u32 = 6;
// Steered down, it goes off on meeting the floor: on the Switch it went off at 21 frames old, its last place 3.341 above where she
// stood and the blast 2.006 (the model's next place). So an age is only planned if every place before the blast is this high.
const DEIN_FLOOR_CLEARANCE: f32 = 3.3;

// Phantom Slash (measured): the Phantom shows the frame after the press is applied, this far behind her on the ground. A second press
// applied on S sends it on its own frame S - (press + 1) + 1, but not before `PHANTOM_ATTACK_FRAME`; with none, on `PHANTOM_FULL`.
// Zelda's special lasts 66 frames with no second press: a later one isn't seen.
const PHANTOM_BEHIND: f32 = 15.0;
const PHANTOM_LAST_PRESS: u32 = 64;
// Its build steps: its attack by step (lua constants WEAPON_ZELDA_PHANTOM_BUILD_STEP_04_A, 04_B, 06_B, 08; past that the max), and
// the steps that add no charge (the A steps: 01_A, 03_A, 04_A, 06_A).
const PHANTOM_FORM_TOPS: [u32; 4] = [6, 7, 10, 12];
const PHANTOM_A_STEPS: [u32; 4] = [1, 4, 6, 9];

/// The blast's scale and damage multiple for a fireball this many frames old.
pub fn dein_scale(age: u32) -> (f32, f32) {
    let t = age as f32 / DEIN_COUNT;
    (DEIN_SIZE_MIN + (DEIN_SIZE_MAX - DEIN_SIZE_MIN) * t, 1.0 + (DEIN_ATTACK_MUL_MAX - 1.0) * t)
}

/// Where the blast is, ahead of and above where she stood (along her facing, up), for a fireball going off at `age`, steered `steer`;
/// None if steered into the floor before then. Its k-th move is `DEIN_SPEED` + `DEIN_ACCEL` x k at an angle turned
/// `DEIN_ANGLE_ADD` x k degrees the steered way, and the blast is one move past its last place.
pub fn dein_blast(age: u32, steer: i8) -> Option<(f32, f32)> {
    let (mut fwd, mut up) = (DEIN_BALL_FORWARD, DEIN_BALL_UP);
    for k in 1..=age {
        if up < DEIN_FLOOR_CLEARANCE {
            return None;
        }
        let speed = DEIN_SPEED + DEIN_ACCEL * k as f32;
        let angle = (steer as f32 * DEIN_ANGLE_ADD * k as f32).to_radians();
        fwd += speed * angle.cos();
        up += speed * angle.sin();
    }
    Some((fwd, up))
}

/// The Phantom's attacks, by its build step (`PHANTOM_FORM_TOPS`): the kick, the punch, the S and L slashes and the max.
pub const PHANTOM_FORMS: [&[Hitbox]; 5] = [&PHANTOM_KICK, &PHANTOM_PUNCH, &PHANTOM_S, &PHANTOM_L, &PHANTOM_MAX];
/// The kick's index in `PHANTOM_FORMS`: it sends away from the Phantom (ATTACK_LR_CHECK_POS); the others along her facing.
pub const PHANTOM_KICK_FORM: usize = 0;

/// The Phantom's build step, attack (an index in `PHANTOM_FORMS`) and charge, if it attacks on its own frame `a`.
pub fn phantom_form(a: u32) -> (u32, usize, u32) {
    let step = PHANTOM_BUILD_NEXT.iter().filter(|&&f| f < a).count() as u32;
    let form = PHANTOM_FORM_TOPS.iter().position(|&top| step <= top).unwrap_or(PHANTOM_FORMS.len() - 1);
    let charge = (1..=step).filter(|s| !PHANTOM_A_STEPS.contains(s)).count() as u32;
    (step, form, charge)
}

/// The Phantom's move across on each of its attack's frames from the first (0 on it), at this charge: `PHANTOM_SPEED` +
/// `PHANTOM_SPEED_CHARGE` x charge, less `PHANTOM_BRAKE` each frame from the first move, until it stops.
pub fn phantom_travel(charge: u32, j: u32) -> f32 {
    let v0 = PHANTOM_SPEED + PHANTOM_SPEED_CHARGE * charge as f32;
    (1..=j).map(|i| (v0 - PHANTOM_BRAKE * i as f32).max(0.0)).sum()
}

/// One box out on one frame, placed in the world.
struct Placed {
    offset: u32,
    id: u32,
    x: f32,
    y: f32,
    to: (f32, f32),
    radius: f32,
    hit: Hitbox,
    /// Sent away from this x (ATTACK_LR_CHECK_POS: the Phantom's kick, from the Phantom; Farore's Wind and Nayru's Love, from
    /// her), not along her facing: the target has to be between it and you.
    away_from: Option<f32>,
    /// A box the plan doesn't want to land: Farore's Wind's start, which sends up.
    unwanted: bool,
}

enum Outcome {
    Unwanted,
    Good(f32),
    WrongWay(f32),
}

/// The first frame any of `boxes` (sorted by offset) meets the target: the lowest id meeting it then, the box, and whether that hit
/// is good. Returns that, or how close the boxes came.
fn first_contact(boxes: &[Placed], _lr: f32, target: &Target) -> Result<(u32, u32, Hitbox, Outcome), f32> {
    let mut closest = f32::MAX;
    let mut i = 0;
    while i < boxes.len() {
        let offset = boxes[i].offset;
        let mut first: Option<(&Placed, f32)> = None;
        while i < boxes.len() && boxes[i].offset == offset {
            let b = &boxes[i];
            i += 1;
            let ti = offset as usize - 1;
            if ti >= target.path.len() || target.lands.map_or(false, |l| ti + LAND_MARGIN >= l) {
                continue;
            }
            // The specials' boxes sit in her own plane: captured at depth 0, or drawn out 0.97 either side of it, radius 5 to 16.
            let g = target.gap(ti, b.x, b.y, 0.0, (b.to.0, b.to.1, 0.0), b.radius, &[]);
            closest = closest.min(g);
            if g <= 0.0 && first.map_or(true, |(f, _)| b.id < f.id) {
                first = Some((b, g));
            }
        }
        if let Some((b, g)) = first {
            let ti = offset as usize - 1;
            let stun_left = target.stun.get(ti).copied().unwrap_or(0.0);
            let keeps = !target.stun.is_empty() && hitstun(&b.hit, target.percent, target.weight) < stun_left + STUN_MARGIN;
            let tx = target.path[ti].0;
            let past = b.away_from.map_or(f32::MAX, |from| (tx - from) * (target.you_x - tx).signum());
            let outcome = if b.unwanted {
                Outcome::Unwanted
            } else if keeps || past <= 0.0 {
                Outcome::WrongWay(past.min(0.0))
            } else {
                Outcome::Good((-g).min(past))
            };
            return Ok((offset, b.id, b.hit, outcome));
        }
    }
    Err(closest)
}

/// Room past the farthest a box could touch the target before a try is skipped unjudged (`all_far`): far misses are reported only
/// as at least this far, nearer ones exactly.
const NEAR_ROOM: f32 = 20.0;

/// How far from the target's position its hurtbox can reach on any frame: its stand-in capsule, and each known hurtbox (grown).
fn hurt_reach(target: &Target) -> f32 {
    let h = &target.hurt;
    let mut reach = h.high.abs().max(h.low.abs()) + h.radius;
    for shape in target.shapes.iter().flatten() {
        for c in shape {
            reach = reach.max(c.ax.hypot(c.ay).max(c.bx.hypot(c.by)) + c.r + target.grow.max(0.0));
        }
    }
    reach
}

/// If every box is more than `NEAR_ROOM` from touching the target on its frame (each box's centre against the target's position,
/// less the box's radius and length and the hurtbox's `reach`): how near they come at least. None if any may be nearer: it has to
/// be judged. A cheap check for flights that never land (Town and City, 2026-11-14), where most timings put the boxes nowhere near.
fn all_far(boxes: &[Placed], target: &Target, reach: f32) -> Option<f32> {
    let mut least = f32::MAX;
    for b in boxes {
        let Some(&(tx, ty)) = target.path.get(b.offset as usize - 1) else { continue };
        let at_least = (tx - b.x).hypot(ty - b.y) - (b.radius + b.to.0.hypot(b.to.1) + reach);
        if at_least <= NEAR_ROOM {
            return None;
        }
        least = least.min(at_least);
    }
    Some(least)
}

/// `all_far` for every press timing at once: if a circle at (`cx`, `cy`) of radius `extent` (around all the boxes of a timing; they
/// stay put whichever frame the press is on) is more than `NEAR_ROOM` from touching the target on every frame from offset `lo` to
/// `hi` (the soonest timing's first box to the latest's last), how near it comes at least. None if it may come nearer.
fn far_over(target: &Target, lo: u32, hi: u32, cx: f32, cy: f32, extent: f32, reach: f32) -> Option<f32> {
    let hi = (hi as usize).min(target.path.len());
    let mut least = f32::MAX;
    for &(tx, ty) in target.path.get(lo as usize - 1..hi).unwrap_or(&[]) {
        let at_least = (tx - cx).hypot(ty - cy) - (extent + reach);
        if at_least <= NEAR_ROOM {
            return None;
        }
        least = least.min(at_least);
    }
    Some(least)
}

/// The miss `judge` would make of boxes `all_far` found at least `at_least` from the target, unjudged.
fn far_miss(special: Special, press_on: u32, second_on: u32, steer: i8, age_or_charge: u32, at_least: f32) -> SpecialPlanned {
    let plan = SpecialPlan {
        special,
        press_on,
        second_on,
        steer,
        stick: (0, 0),
        age_or_charge,
        hit_on: 0,
        id: 0,
        damage: 0.0,
        margin: -at_least,
        robust: false,
        deep: false,
    };
    SpecialPlanned { plan, miss: Some(Miss::OutOfReach(at_least)) }
}

/// Better, as the aerials' plans are ranked (`plan`): a good hit over a miss; among good hits, robust and deep first, then robust,
/// then the most margin up to `WANTED_MARGIN`, then the soonest, then the most margin. Among misses, a wrong-way hit over one that
/// doesn't reach, then the nearer.
fn better(a: &SpecialPlanned, b: &SpecialPlanned) -> bool {
    let rank = |p: &SpecialPlanned| {
        let q = &p.plan;
        match p.miss {
            None => (0u8, 2 - q.robust as u8 - q.deep as u8, !q.robust as u8, -q.margin.min(WANTED_MARGIN), q.hit_on as f32, -q.margin),
            Some(Miss::WrongWay) | Some(Miss::WrongHitbox) => (1, 0, 0, 0.0, 0.0, -q.margin),
            Some(_) => (2, 0, 0, 0.0, 0.0, -q.margin),
        }
    };
    rank(a).partial_cmp(&rank(b)) == Some(core::cmp::Ordering::Less)
}

/// Whether two boxes hit alike: the same damage and knockback.
fn alike(a: &Hitbox, b: &Hitbox) -> bool {
    (a.damage - b.damage).abs() < 1e-3 && a.kbg == b.kbg && a.bkb == b.bkb
}

/// Whether a timing whose soonest wanted box comes on `soonest` can't beat `best`. A plan that hits robust and deep with
/// `WANTED_MARGIN` to spare is beaten (`better`) only by one hitting sooner, or as soon with more margin, so a search can skip every
/// timing whose boxes all come later. The same plans, found sooner: on the Switch Auto's search of all four took 4.4 ms.
fn past_settled(best: Option<&SpecialPlanned>, soonest: u32) -> bool {
    best.map_or(false, |b| b.miss.is_none() && b.plan.robust && b.plan.deep && b.plan.margin >= WANTED_MARGIN && soonest > b.plan.hit_on)
}

/// `best`, or the special's `too_late` miss if that ranks above it: what a search that tried no timing of its own gives.
fn or_too_late(best: Option<SpecialPlanned>, late: SpecialPlanned) -> Option<SpecialPlanned> {
    match best {
        Some(b) if !better(&late, &b) => Some(b),
        _ => Some(late),
    }
}

/// When no timing of the special has a box out before the target's predicted flight ends: a miss by this many frames at best.
fn too_late(special: Special, earliest: u32, first_box: u32, target: &Target) -> SpecialPlanned {
    let plan = SpecialPlan {
        special,
        press_on: earliest,
        second_on: 0,
        steer: 0,
        stick: (0, 0),
        age_or_charge: 0,
        hit_on: 0,
        id: 0,
        damage: 0.0,
        margin: 0.0,
        robust: false,
        deep: false,
    };
    let short = first_box.saturating_sub(target.lands.unwrap_or(target.path.len()) as u32);
    SpecialPlanned { plan, miss: Some(Miss::TooLate(short)) }
}

fn judge(special: Special, press_on: u32, second_on: u32, steer: i8, age_or_charge: u32, boxes: &[Placed], lr: f32, target: &Target,
         best: Option<&SpecialPlanned>) -> SpecialPlanned {
    judge_with(special, press_on, second_on, steer, (0, 0), age_or_charge, boxes, lr, target, best)
}

/// The plan these boxes make. `best` is the best plan so far: its robust and deep checks (two more trials) are only made for a plan
/// that could still beat it, as the aerials' are.
fn judge_with(special: Special, press_on: u32, second_on: u32, steer: i8, stick: (i8, i8), age_or_charge: u32, boxes: &[Placed], lr: f32,
              target: &Target, best: Option<&SpecialPlanned>) -> SpecialPlanned {
    let p = judge_any(special, press_on, second_on, steer, stick, age_or_charge, boxes, lr, target, best);
    // A hit the menu didn't choose (`with_wanted`, TAIGA-1-US-41): the wrong box, ranked as a wrong-way hit is.
    if p.miss.is_none() && !wanted(&p.plan) {
        return SpecialPlanned { miss: Some(Miss::WrongHitbox), ..p };
    }
    p
}

/// `judge_with`, any hit.
fn judge_any(special: Special, press_on: u32, second_on: u32, steer: i8, stick: (i8, i8), age_or_charge: u32, boxes: &[Placed], lr: f32,
             target: &Target, best: Option<&SpecialPlanned>) -> SpecialPlanned {
    let plan = |hit_on, id, damage, margin, robust, deep| {
        SpecialPlan { special, press_on, second_on, steer, stick, age_or_charge, hit_on, id, damage, margin, robust, deep }
    };
    match first_contact(boxes, lr, target) {
        Ok((offset, id, hit, Outcome::Good(m))) => {
            let hopeful = SpecialPlanned { plan: plan(offset, id, hit.damage, m, true, true), miss: None };
            if best.map_or(false, |b| !better(&hopeful, b)) {
                return SpecialPlanned { plan: plan(offset, id, hit.damage, m, false, false), miss: None };
            }
            // Still good, by the same kind of box, with the target's hurtbox larger and smaller.
            let with = |hurt, grow| first_contact(boxes, lr, &Target { hurt, grow, ..*target });
            let holds = |r: &Result<(u32, u32, Hitbox, Outcome), f32>| matches!(r, Ok((_, _, h, Outcome::Good(_))) if alike(h, &hit));
            let (larger, smaller) = (with(HURT_ENVELOPE, SHAPE_SLACK), with(HURT_CORE, -SHAPE_SLACK));
            let (robust, deep) = (holds(&larger), holds(&smaller));
            // Not deep, but good with the smaller hurtbox by another kind of box: that's the box to expect (on the Switch the sour
            // spot landed in 30 of 30 reps of a plan for the sweet spot that wasn't deep).
            match smaller {
                Ok((o, i, h, Outcome::Good(_))) if !deep => SpecialPlanned { plan: plan(o, i, h.damage, m, robust, false), miss: None },
                _ => SpecialPlanned { plan: plan(offset, id, hit.damage, m, robust, deep), miss: None },
            }
        }
        Ok((offset, id, hit, Outcome::WrongWay(m))) => {
            SpecialPlanned { plan: plan(offset, id, hit.damage, m, false, false), miss: Some(Miss::WrongWay) }
        }
        Ok((offset, id, hit, Outcome::Unwanted)) => {
            SpecialPlanned { plan: plan(offset, id, hit.damage, 0.0, false, false), miss: Some(Miss::WrongHitbox) }
        }
        Err(closest) => SpecialPlanned { plan: plan(0, 0, 0.0, -closest, false, false), miss: Some(Miss::OutOfReach(closest)) },
    }
}

/// Din's Fire from standing at (`x`, `y`) facing `lr`, pressed on `earliest` or up to `SPECIAL_MAX_WAIT` frames later, the fireball
/// going off at any age from `DEIN_YOUNGEST` to its life, steered or not: the best plan, as `better` ranks them. If even its soonest
/// box comes after the target's flight ends, a `TooLate` miss.
///
/// Its soonest box is 44 frames after the press (a 19-frame-old fireball, and the blast's 13 frames): on the falcon flights in
/// `tests/` (landing 14 to 64 frames on) it reaches none. It's for long flights.
pub fn plan_dins(x: f32, y: f32, lr: f32, target: &Target, earliest: u32) -> Option<SpecialPlanned> {
    dins_from(x, y, 0.0, lr, target, earliest, None)
}

/// `plan_dins`, starting from the best plan another special made (`plan_best`), from a walk at `vx` (`ground_slide`).
fn dins_from(x: f32, y: f32, vx: f32, lr: f32, target: &Target, earliest: u32, mut best: Option<SpecialPlanned>) -> Option<SpecialPlanned> {
    let mut boxes = Vec::new();
    let mut tried = false;
    let reach = hurt_reach(target);
    // How far she's slid by the fireball's frame (12), for each press frame; and the most and least of it, for the window check.
    let shift = slides_on(vx, lr, earliest, Special::DinsFire, DEIN_BALL_FROM - 1);
    let (lo, hi) = shift.iter().fold((0f32, 0f32), |(lo, hi), &d| (lo.min(d), hi.max(d)));
    for steer in [0i8, 1, -1] {
        for age in DEIN_YOUNGEST..=DEIN_LIFE {
            // Where the blast is and how large: the same whichever frame it's pressed on.
            let Some(blast) = dein_blast(age, steer) else { continue };
            let size = dein_scale(age);
            // Its blast's first box: the let-go's frame (`dins_placed`), then the blast.
            let first_box = |press_on: u32| press_on + DEIN_BALL_FROM + age - 1 + DEIN_BLAST_AFTER;
            if past_settled(best.as_ref(), first_box(earliest)) || first_box(earliest) as usize > target.path.len() {
                continue;
            }
            let extent = DEIN_BLAST.iter().map(|b| b.radius).fold(0.0, f32::max) * size.0;
            let last_box = first_box(earliest + SPECIAL_MAX_WAIT) + DEIN_BLAST_FRAMES - 1;
            let (mid, half) = ((lo + hi) / 2.0, (hi - lo) / 2.0);
            if let Some(at_least) = far_over(target, first_box(earliest), last_box, x + lr * blast.0 + mid, y + blast.1, extent + half, reach) {
                tried = true;
                let p = far_miss(Special::DinsFire, earliest, earliest + DEIN_BALL_FROM + age - 2, steer, age, at_least);
                if best.as_ref().map_or(true, |b| better(&p, b)) {
                    best = Some(p);
                }
                continue;
            }
            for press_on in earliest..=earliest + SPECIAL_MAX_WAIT {
                if past_settled(best.as_ref(), first_box(press_on)) {
                    break;
                }
                let xp = x + shift[(press_on - earliest) as usize];
                let Some(p) = dins_placed(xp, y, lr, target, press_on, age, steer, blast, size, &mut boxes, best.as_ref(), Some(reach)) else {
                    break;
                };
                tried = true;
                if best.as_ref().map_or(true, |b| better(&p, b)) {
                    best = Some(p);
                }
            }
        }
    }
    if tried {
        return best;
    }
    // Its soonest box: the youngest fireball, pressed as soon as it may be.
    or_too_late(best, too_late(Special::DinsFire, earliest, earliest + DEIN_YOUNGEST + DEIN_BALL_FROM - 1 + DEIN_BLAST_AFTER, target))
}

/// Din's Fire pressed on `press_on`, going off at `age`, steered `steer`, judged against the target; None if steered into the floor
/// first, or if its boxes come after the target's predicted flight ends.
pub fn try_dins(x: f32, y: f32, lr: f32, target: &Target, press_on: u32, age: u32, steer: i8) -> Option<SpecialPlanned> {
    dins_trial(x, y, lr, target, press_on, age, steer, &mut Vec::new(), None, None)
}

fn dins_trial(x: f32, y: f32, lr: f32, target: &Target, press_on: u32, age: u32, steer: i8, boxes: &mut Vec<Placed>,
              best: Option<&SpecialPlanned>, reach: Option<f32>) -> Option<SpecialPlanned> {
    let blast = dein_blast(age, steer)?;
    dins_placed(x, y, lr, target, press_on, age, steer, blast, dein_scale(age), boxes, best, reach)
}

/// `dins_trial` with the blast's place (`dein_blast`) and size (`dein_scale`) worked out. With `reach` (`hurt_reach`), boxes
/// `all_far` from the target are a miss unjudged.
fn dins_placed(x: f32, y: f32, lr: f32, target: &Target, press_on: u32, age: u32, steer: i8, (fwd, up): (f32, f32), (scale, mul): (f32, f32),
               boxes: &mut Vec<Placed>, best: Option<&SpecialPlanned>, reach: Option<f32>) -> Option<SpecialPlanned> {
    // Let go on the frame that makes it this old: it shows on press + 13, and its last frame is the let-go's next.
    let second_on = press_on + DEIN_BALL_FROM + age - 2;
    let first_box = second_on + 1 + DEIN_BLAST_AFTER;
    if first_box as usize > target.path.len() {
        return None;
    }
    boxes.clear();
    for k in 0..DEIN_BLAST_FRAMES {
        for b in DEIN_BLAST.iter() {
            let hit = Hitbox { damage: b.damage * mul, ..*b };
            boxes.push(Placed {
                offset: first_box + k,
                id: b.id,
                x: x + lr * fwd,
                y: y + up,
                to: (0.0, 0.0),
                radius: b.radius * scale,
                hit,
                away_from: None,
                unwanted: false,
            });
        }
    }
    if let Some(at_least) = reach.and_then(|r| all_far(boxes, target, r)) {
        return Some(far_miss(Special::DinsFire, press_on, second_on, steer, age, at_least));
    }
    Some(judge(Special::DinsFire, press_on, second_on, steer, age, boxes, lr, target, best))
}

/// Phantom Slash from standing at (`x`, `y`) facing `lr`, pressed on `earliest` or up to `SPECIAL_MAX_WAIT` frames later, with the
/// second press at each frame that changes the attack or its timing, or none: the best plan, as `better` ranks them.
pub fn plan_phantom(x: f32, y: f32, lr: f32, target: &Target, earliest: u32) -> Option<SpecialPlanned> {
    phantom_from(x, y, 0.0, lr, target, earliest, None)
}

/// `plan_phantom`, starting from the best plan another special made (`plan_best`), from a walk at `vx` (`ground_slide`).
fn phantom_from(x: f32, y: f32, vx: f32, lr: f32, target: &Target, earliest: u32, mut best: Option<SpecialPlanned>) -> Option<SpecialPlanned> {
    let mut boxes = Vec::new();
    let mut tried = false;
    let reach = hurt_reach(target);
    let start_x = x - lr * PHANTOM_BEHIND;
    // How far she's slid by her special's first frame (the Phantom shows behind her there), for each press frame.
    let shift = slides_on(vx, lr, earliest, Special::Phantom, 0);
    let (lo, hi) = shift.iter().fold((0f32, 0f32), |(lo, hi), &d| (lo.min(d), hi.max(d)));
    let (mid, half) = ((lo + hi) / 2.0, (hi - lo) / 2.0);
    // The second press `t` frames after the first (0: none); it attacks on its own frame `a`.
    let presses = (PHANTOM_ATTACK_FRAME..=PHANTOM_LAST_PRESS).map(|t| (t, t)).chain(core::iter::once((0, PHANTOM_FULL)));
    let presses: Vec<(u32, u32)> = presses.collect();
    for &(t, a) in presses.iter() {
        let (_, form, charge) = phantom_form(a);
        let add = PHANTOM_ATTACK_ADD_CHARGE * charge as f32;
        let kick = form == PHANTOM_KICK_FORM;
        let first_frame = PHANTOM_FORMS[form].iter().map(|b| b.frame).min().unwrap_or(0);
        let last_frame = PHANTOM_FORMS[form].iter().map(|b| b.frame).max().unwrap_or(0);
        // How far the Phantom has moved by each box's frame, and where that is from standing: the same whichever frame it's pressed
        // on, but for her slide.
        let travel: Vec<f32> = PHANTOM_FORMS[form].iter().map(|b| lr * phantom_travel(charge, b.frame)).collect();
        let at: Vec<f32> = travel.iter().map(|t| start_x + t).collect();
        // Its own frame 0 shows the frame after the press is applied.
        let attack_on = |press_on: u32| press_on + 1 + a;
        if attack_on(earliest) as usize > target.path.len() || past_settled(best.as_ref(), attack_on(earliest) + first_frame) {
            continue;
        }
        // A circle around every box (both ends of each), for all the timings at once.
        let ends = PHANTOM_FORMS[form].iter().zip(&at).flat_map(|(b, px)| {
            let (bx, by) = (px + lr * b.forward, y + b.up);
            [(bx, by, b.radius), (bx + lr * b.to.0, by + b.to.1, b.radius)]
        });
        let (lo_x, hi_x, lo_y, hi_y) = ends.clone().fold((f32::MAX, f32::MIN, f32::MAX, f32::MIN), |(a, b, c, d), (ex, ey, _)| {
            (a.min(ex), b.max(ex), c.min(ey), d.max(ey))
        });
        let (cx, cy) = ((lo_x + hi_x) / 2.0, (lo_y + hi_y) / 2.0);
        let extent = ends.map(|(ex, ey, r)| (ex - cx).hypot(ey - cy) + r).fold(0.0, f32::max);
        let last_box = attack_on(earliest + SPECIAL_MAX_WAIT) + last_frame;
        if let Some(at_least) = far_over(target, attack_on(earliest) + first_frame, last_box, cx + mid, cy, extent + half, reach) {
            tried = true;
            let p = far_miss(Special::Phantom, earliest, if t > 0 { earliest + t } else { 0 }, 0, charge, at_least);
            if best.as_ref().map_or(true, |b| better(&p, b)) {
                best = Some(p);
            }
            continue;
        }
        for press_on in earliest..=earliest + SPECIAL_MAX_WAIT {
            let attack_on = attack_on(press_on);
            if attack_on as usize > target.path.len() || past_settled(best.as_ref(), attack_on + first_frame) {
                break;
            }
            boxes.clear();
            let start_p = (x + shift[(press_on - earliest) as usize]) - lr * PHANTOM_BEHIND;
            for (b, &t) in PHANTOM_FORMS[form].iter().zip(&travel) {
                let px = start_p + t;
                boxes.push(Placed {
                    offset: attack_on + b.frame,
                    id: b.id,
                    x: px + lr * b.forward,
                    y: y + b.up,
                    to: (lr * b.to.0, b.to.1),
                    radius: b.radius,
                    hit: Hitbox { damage: b.damage + add, ..*b },
                    away_from: if kick { Some(px) } else { None },
                    unwanted: false,
                });
            }
            let second_on = if t > 0 { press_on + t } else { 0 };
            let p = match all_far(&boxes, target, reach) {
                Some(at_least) => far_miss(Special::Phantom, press_on, second_on, 0, charge, at_least),
                None => judge(Special::Phantom, press_on, second_on, 0, charge, &boxes, lr, target, best.as_ref()),
            };
            tried = true;
            if best.as_ref().map_or(true, |b| better(&p, b)) {
                best = Some(p);
            }
        }
    }
    if tried {
        return best;
    }
    // Its soonest box: the kick at its earliest, pressed as soon as it may be.
    let kick_first = PHANTOM_KICK.iter().map(|b| b.frame).min().unwrap_or(0);
    or_too_late(best, too_late(Special::Phantom, earliest, earliest + 1 + PHANTOM_ATTACK_FRAME + kick_first, target))
}

/// The Phantom's own frame it attacks on, under a plan: the second press's frames after the first, or `PHANTOM_FULL` with none.
fn phantom_attacks_at(p: &SpecialPlan) -> u32 {
    if p.second_on > 0 {
        (p.second_on - p.press_on).max(PHANTOM_ATTACK_FRAME)
    } else {
        PHANTOM_FULL
    }
}

/// The offset of the last frame a plan's boxes can be out on: past it, the special has hit or missed.
pub fn last_box_on(p: &SpecialPlan) -> u32 {
    match p.special {
        // The let-go is applied on `second_on` (or the youngest age's, if it was let go sooner): its blast's boxes end 19 frames later.
        Special::DinsFire => p.second_on.max(p.press_on + DEIN_BALL_FROM + DEIN_YOUNGEST - 2) + 1 + DEIN_BLAST_AFTER + DEIN_BLAST_FRAMES - 1,
        Special::Phantom => {
            let a = phantom_attacks_at(p);
            let (_, form, _) = phantom_form(a);
            p.press_on + 1 + a + PHANTOM_FORMS[form].iter().map(|b| b.frame).max().unwrap_or(0)
        }
        Special::FaroresWind => p.press_on + FW_REAPPEAR + 1,
        Special::NayrusLove => p.press_on + NAYRU_LAST,
    }
}

/// Which of the special's hits did this much damage (fresh, x 1.05), for the log and the notice: Din's Fire's sweet or sour spot at
/// the plan's age, or the Phantom's attack.
pub fn hit_name(p: &SpecialPlan, dealt: f32) -> (&'static str, &'static str) {
    match p.special {
        Special::DinsFire => {
            let (_, mul) = dein_scale(p.age_or_charge.max(DEIN_YOUNGEST));
            let sweet = DEIN_BLAST.iter().find(|b| b.id == 0).map_or(2.0, |b| b.damage) * mul * 1.05;
            let sour = DEIN_BLAST.iter().find(|b| b.id == 1).map_or(1.0, |b| b.damage) * mul * 1.05;
            if (dealt - sweet).abs() <= (dealt - sour).abs() {
                ("dins_sweet", "Din's Fire sweet spot")
            } else {
                ("dins_sour", "Din's Fire sour spot")
            }
        }
        Special::Phantom => match phantom_form(phantom_attacks_at(p)).1 {
            0 => ("phantom_kick", "Phantom kick"),
            1 => ("phantom_punch", "Phantom punch"),
            2 => ("phantom_slash", "Phantom slash"),
            3 => ("phantom_heavy", "Phantom heavy slash"),
            _ => ("phantom_max", "Phantom full slash"),
        },
        // The reappear's boxes, or the start's (6%: the same on the ground and in the air), whichever's damage is nearest.
        Special::FaroresWind => [
            (FW_REAPPEAR_BOXES[0].damage, ("farores", "Farore's Wind")),
            (FW_REAPPEAR_BOXES[1].damage, ("farores_edge", "Farore's Wind edge")),
            (FW_START_BOX.damage, ("farores_start", "Farore's Wind start")),
        ]
        .into_iter()
        .min_by(|a, b| (dealt - a.0 * 1.05).abs().total_cmp(&(dealt - b.0 * 1.05).abs()))
        .map_or(("farores", "Farore's Wind"), |(_, n)| n),
        Special::NayrusLove => {
            if (dealt - NAYRU_FINISH[0].damage * 1.05).abs() <= (dealt - NAYRU_FINISH[1].damage * 1.05).abs() {
                ("nayru", "Nayru's Love")
            } else {
                ("nayru_edge", "Nayru's Love edge")
            }
        }
    }
}

// Farore's Wind from the ground (`param_special_hi`, and Zelda's air_brake_x; measured on Switch 1 where noted): from the press
// applied on P she stays put through P + 17; the warp moves her on P + 18 to P + 35, each frame `wrap_speed_add` +
// `wrap_speed_multi` x the stick's tilt (capped at 1) along the stick, or straight up at full speed with the stick under
// `wrap_stick`; she reappears in the air on P + 35, the reappear's boxes out on P + 35 and P + 36 at her `rot` bone, 0.192 ahead and
// 9.721 up (measured). On P + 36 she has `wrap_xy_speed` of the warp's speed, less `air_brake_x` across and a tenth upward. The start's
// box is out on P + 6 and P + 7: it sends up, so the plan doesn't want it.
const FW_MOVE_TIME: u32 = 18;
const FW_SPEED_ADD: f32 = 2.0;
const FW_SPEED_MULTI: f32 = 2.2;
const FW_STICK_MIN: f32 = 0.5;
const FW_XY_SPEED: f32 = 0.2;
const FW_AIR_BRAKE_X: f32 = 0.006;
const FW_REAPPEAR: u32 = 35;
const FW_ROT: (f32, f32) = (0.192, 9.721);
/// How long the warp's stick is held after the press: past the warp's start (P + 17), when it's read.
pub const FW_STICK_UNTIL: u32 = 20;
/// The reappear in the air (`SpecialAirHi`): 12% and 8% at 55, sending away from her.
const FW_REAPPEAR_BOXES: [Hitbox; 2] = [
    Hitbox { frame: 0, id: 0, forward: 0.0, up: 0.0, radius: 11.0, damage: 12.0, kbg: 94.0, bkb: 80.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
    Hitbox { frame: 0, id: 1, forward: 0.0, up: 0.0, radius: 16.0, damage: 8.0, kbg: 90.0, bkb: 60.0, to: (0.0, 0.0), depth: (0.0, 0.0) },
];
/// The start's box on the ground (`SpecialHiStart`): 6% at 91 on her `top`, from 4 behind to 4 ahead at 6 up (x her scale, 0.97).
const FW_START_BOX: Hitbox = Hitbox { frame: 0, id: 0, forward: -3.88, up: 5.82, radius: 8.0, damage: 6.0, kbg: 30.0, bkb: 118.0, to: (7.76, 0.0), depth: (0.0, 0.0) };
const FW_START_ON: [u32; 2] = [6, 7];
/// How far in from the floor's ends she must reappear: she falls helpless from there, drifting a little.
pub const FW_EDGE_ROOM: f32 = 10.0;

/// Where Farore's Wind's warp takes her with the stick at (`x`, `y`) (each -127 to 127): the move each frame, along the stick at
/// `FW_SPEED_ADD` + `FW_SPEED_MULTI` x its tilt, or straight up at full speed under `FW_STICK_MIN`.
pub fn fw_warp(stick: (i8, i8)) -> (f32, f32) {
    let (x, y) = (stick.0 as f32 / 127.0, stick.1 as f32 / 127.0);
    let tilt = (x * x + y * y).sqrt();
    if tilt < FW_STICK_MIN {
        return (0.0, FW_SPEED_ADD + FW_SPEED_MULTI);
    }
    let speed = FW_SPEED_ADD + FW_SPEED_MULTI * tilt.min(1.0);
    (speed * x / tilt, speed * y / tilt)
}

/// Farore's Wind from standing at (`x`, `y`) facing `lr`, pressed on `earliest` or up to `SPECIAL_MAX_WAIT` frames later, warped
/// each way upward the stick can send it (every 5 degrees from 10 to 170, tilts 0.5 to 1, and straight up), reappearing over the floor
/// from `floor.0` to `floor.1` with `FW_EDGE_ROOM` to spare: the best plan, as `better` ranks them.
pub fn plan_farores(x: f32, y: f32, lr: f32, target: &Target, earliest: u32, floor: (f32, f32)) -> Option<SpecialPlanned> {
    farores_from(x, y, 0.0, lr, target, earliest, floor, None)
}

/// `plan_farores`, starting from the best plan another special made (`plan_best`), from a walk at `vx` (`ground_slide`).
fn farores_from(x: f32, y: f32, vx: f32, lr: f32, target: &Target, earliest: u32, floor: (f32, f32), mut best: Option<SpecialPlanned>)
    -> Option<SpecialPlanned> {
    let mut boxes = Vec::new();
    let mut tried = false;
    // How far she's slid by each press frame's start box frames (5 and 6) and the warp's start (16).
    let slid = |frame: u32| slides_on(vx, lr, earliest, Special::FaroresWind, frame);
    let (at5, at6, at16) = (slid(FW_START_ON[0] - 1), slid(FW_START_ON[1] - 1), slid(FW_REAPPEAR - FW_MOVE_TIME - 2));
    let mut sticks = vec![(0i8, 0i8)];
    for deg in (10..=170).step_by(5) {
        for tenth in 5..=10 {
            let (t, a) = (tenth as f32 / 10.0, (deg as f32).to_radians());
            sticks.push(((127.0 * t * a.cos()).round() as i8, (127.0 * t * a.sin()).round() as i8));
        }
    }
    for &stick in sticks.iter() {
        let v = fw_warp(stick);
        let face = if v.0.abs() > 1e-3 { v.0.signum() } else { lr };
        for press_on in earliest..=earliest + SPECIAL_MAX_WAIT {
            // Its wanted boxes are the reappear's (the start's isn't wanted).
            if (press_on + FW_REAPPEAR) as usize > target.path.len() || past_settled(best.as_ref(), press_on + FW_REAPPEAR) {
                break;
            }
            let i = (press_on - earliest) as usize;
            let (rx, ry) = ((x + at16[i]) + v.0 * FW_MOVE_TIME as f32, y + v.1 * FW_MOVE_TIME as f32);
            let (nx, ny) = (rx + FW_XY_SPEED * v.0 - FW_AIR_BRAKE_X * v.0.signum(), ry + FW_XY_SPEED * v.1 * 0.9);
            if rx.min(nx) < floor.0 + FW_EDGE_ROOM || rx.max(nx) > floor.1 - FW_EDGE_ROOM {
                continue;
            }
            // Nowhere near on either reappear frame (its largest box and the largest hurtbox it could meet): only the start's box,
            // which isn't wanted, could reach. Most of the search.
            let far = |k: u32, (zx, zy): (f32, f32)| {
                target.path.get((press_on + FW_REAPPEAR + k) as usize - 1).map_or(true, |&(tx, ty)| {
                    ((tx - zx).powi(2) + (ty + 5.0 - zy - FW_ROT.1).powi(2)).sqrt() > FW_REAPPEAR_BOXES[1].radius + 20.0
                })
            };
            if far(0, (rx, ry)) && far(1, (nx, ny)) {
                continue;
            }
            boxes.clear();
            for (on, slid) in [(FW_START_ON[0], at5[i]), (FW_START_ON[1], at6[i])] {
                let zx = x + slid;
                boxes.push(Placed {
                    offset: press_on + on,
                    id: FW_START_BOX.id,
                    x: zx + FW_START_BOX.forward,
                    y: y + FW_START_BOX.up,
                    to: FW_START_BOX.to,
                    radius: FW_START_BOX.radius,
                    hit: FW_START_BOX,
                    away_from: Some(zx),
                    unwanted: true,
                });
            }
            for (k, (zx, zy)) in [(rx, ry), (nx, ny)].into_iter().enumerate() {
                for b in FW_REAPPEAR_BOXES.iter() {
                    boxes.push(Placed {
                        offset: press_on + FW_REAPPEAR + k as u32,
                        id: b.id,
                        x: zx + face * FW_ROT.0,
                        y: zy + FW_ROT.1,
                        to: (0.0, 0.0),
                        radius: b.radius,
                        hit: *b,
                        away_from: Some(zx),
                        unwanted: false,
                    });
                }
            }
            let p = judge_with(Special::FaroresWind, press_on, 0, 0, stick, 0, &boxes, lr, target, best.as_ref());
            tried = true;
            if best.as_ref().map_or(true, |b| better(&p, b)) {
                best = Some(p);
            }
        }
    }
    if tried {
        return best;
    }
    or_too_late(best, too_late(Special::FaroresWind, earliest, earliest + FW_REAPPEAR, target))
}

// Nayru's Love from the ground (`SpecialN`, offsets x her scale, 0.97; frames measured on Switch 1): from the press applied on P,
// its multi-hit is out on P + 11 to P + 22 (2% at 160, around her at 6.79 up; its outer box only hits a target on the ground) and its
// last hit on P + 26 (5% and 4% at 361, from 3.88 and 10.67 either side at 7.76 up), all sending away from her.
//
// The multi-hit isn't wanted: the plan has the last hit land first. A target the multi-hit takes is held and pulled in to her middle,
// so which side of her it's on for the last hit, and so which way it goes, isn't what the plan saw. On Switch 1 (2026-11-14,
// `sh-without`; and `sp4-nayru`) 11 of 15 hits after the multi-hit sent Mario away from you, the last hit landing 0.03 to 2.5 past her
// middle; the last hit alone sent him toward you in 55 of 55.
const NAYRU_MULTI_FROM: u32 = 11;
const NAYRU_MULTI_UNTIL: u32 = 22;
const NAYRU_LAST: u32 = 26;
const NAYRU_MULTI: Hitbox = Hitbox { frame: 0, id: 0, forward: -0.485, up: 6.79, radius: 8.5, damage: 2.0, kbg: 40.0, bkb: 12.0, to: (0.97, 0.0), depth: (0.0, 0.0) };
const NAYRU_FINISH: [Hitbox; 2] = [
    Hitbox { frame: 0, id: 0, forward: -3.88, up: 7.76, radius: 7.0, damage: 5.0, kbg: 100.0, bkb: 50.0, to: (7.76, 0.0), depth: (0.0, 0.0) },
    Hitbox { frame: 0, id: 1, forward: -10.67, up: 7.76, radius: 5.0, damage: 4.0, kbg: 100.0, bkb: 40.0, to: (21.34, 0.0), depth: (0.0, 0.0) },
];

/// Nayru's Love from standing at (`x`, `y`), pressed on `earliest` or up to `SPECIAL_MAX_WAIT` frames later: the best plan, as `better`
/// ranks them.
pub fn plan_nayru(x: f32, y: f32, lr: f32, target: &Target, earliest: u32) -> Option<SpecialPlanned> {
    nayru_from(x, y, 0.0, lr, target, earliest, None)
}

/// `plan_nayru`, starting from the best plan another special made (`plan_best`), from a walk at `vx` (`ground_slide`).
fn nayru_from(x: f32, y: f32, vx: f32, lr: f32, target: &Target, earliest: u32, mut best: Option<SpecialPlanned>) -> Option<SpecialPlanned> {
    let mut boxes = Vec::new();
    let mut tried = false;
    let mut slid = Vec::new();
    for press_on in earliest..=earliest + SPECIAL_MAX_WAIT {
        if (press_on + NAYRU_MULTI_FROM) as usize > target.path.len() || past_settled(best.as_ref(), press_on + NAYRU_MULTI_FROM) {
            break;
        }
        // Her slide on each of its frames, to the last hit's.
        ground_slide(vx, lr, press_on, NAYRU_LAST, Special::NayrusLove, &mut slid);
        boxes.clear();
        for on in NAYRU_MULTI_FROM..=NAYRU_MULTI_UNTIL {
            let zx = x + slid[on as usize - 1];
            boxes.push(Placed {
                offset: press_on + on,
                id: NAYRU_MULTI.id,
                x: zx + NAYRU_MULTI.forward,
                y: y + NAYRU_MULTI.up,
                to: NAYRU_MULTI.to,
                radius: NAYRU_MULTI.radius,
                hit: NAYRU_MULTI,
                away_from: Some(zx),
                unwanted: true,
            });
        }
        let zx = x + slid[NAYRU_LAST as usize - 1];
        for b in NAYRU_FINISH.iter() {
            boxes.push(Placed {
                offset: press_on + NAYRU_LAST,
                id: b.id,
                x: zx + b.forward,
                y: y + b.up,
                to: b.to,
                radius: b.radius,
                hit: *b,
                away_from: Some(zx),
                unwanted: false,
            });
        }
        let p = judge(Special::NayrusLove, press_on, 0, 0, 0, &boxes, lr, target, best.as_ref());
        // The damage to expect is the last hit's.
        let p = SpecialPlanned { plan: SpecialPlan { damage: NAYRU_FINISH[0].damage, ..p.plan }, ..p };
        tried = true;
        if best.as_ref().map_or(true, |b| better(&p, b)) {
            best = Some(p);
        }
    }
    if tried {
        return best;
    }
    or_too_late(best, too_late(Special::NayrusLove, earliest, earliest + NAYRU_MULTI_FROM, target))
}

/// The best of Zelda's specials from standing at (`x`, `y`) facing `lr`, as `better` ranks them: Farore's Wind and Nayru's Love,
/// and Din's Fire and Phantom Slash if she faces you (`facing_you`: they send the way she faces). For Auto, when no aerial reaches.
///
/// Each special's search starts from the best plan so far, so it skips what can't beat it (`past_settled`): the plan is the one the
/// four searches made apart would give, ties going to the special searched first.
pub fn plan_best(x: f32, y: f32, lr: f32, target: &Target, earliest: u32, floor: (f32, f32), facing_you: bool) -> Option<SpecialPlanned> {
    search_all(x, y, 0.0, lr, target, earliest, floor, facing_you, None)
}

/// `plan_best` from a walk at `vx` along x, slowing to a stop (`ground_slide`): standing is `vx` 0.
pub fn plan_best_moving(x: f32, y: f32, vx: f32, lr: f32, target: &Target, earliest: u32, floor: (f32, f32), facing_you: bool)
    -> Option<SpecialPlanned> {
    search_all(x, y, vx, lr, target, earliest, floor, facing_you, None)
}

/// `plan_best_over` from a walk at `vx` (`plan_best_moving`).
pub fn plan_best_over_moving(x: f32, y: f32, vx: f32, lr: f32, target: &Target, earliest: u32, floor: (f32, f32), facing_you: bool, air: &Plan)
    -> Option<SpecialPlanned> {
    let stand_in = stand_in(air);
    search_all(x, y, vx, lr, target, earliest, floor, facing_you, Some(stand_in)).filter(|p| better(p, &stand_in) && over_air(&p.plan, air))
}

/// `plan_best` against an aerial plan that reaches (`air`, from `plan::plan`, planned from the same frame): the best special, as
/// `better` ranks them, only if it passes more of the hurtbox checks than the aerial (robust and deep, then robust), or as many and
/// hits sooner (`over_air`). Ties go to the aerial.
///
/// The margin up to `WANTED_MARGIN`, which `better` weighs before the hit's frame, isn't weighed here: on Switch 1 (2026-11-13) it
/// took Farore's Wind, hitting on frame 36, over a forward air that was robust and deep and hit on 14, for a margin of 0.93 against
/// 1.0. Between two aerials the frames differ by a few; between an aerial and a special, by up to 20 or more.
pub fn plan_best_over(x: f32, y: f32, lr: f32, target: &Target, earliest: u32, floor: (f32, f32), facing_you: bool, air: &Plan)
    -> Option<SpecialPlanned> {
    let stand_in = stand_in(air);
    search_all(x, y, 0.0, lr, target, earliest, floor, facing_you, Some(stand_in)).filter(|p| better(p, &stand_in) && over_air(&p.plan, air))
}

/// The aerial, as a special's plan with no margin: every special that could be taken over it ranks above this (`better`), so the
/// searches may start from it and skip what doesn't.
fn stand_in(air: &Plan) -> SpecialPlanned {
    SpecialPlanned {
        plan: SpecialPlan {
            special: Special::FaroresWind,
            press_on: 0,
            second_on: 0,
            steer: 0,
            stick: (0, 0),
            age_or_charge: 0,
            hit_on: air.hit_on,
            id: 0,
            damage: 0.0,
            margin: 0.0,
            robust: air.robust,
            deep: air.deep,
        },
        miss: None,
    }
}

/// Whether a special's plan that reaches is taken over an aerial's that reaches: more of the hurtbox checks passed (robust and deep,
/// then robust), or as many and a sooner hit, or the same hit with more margin.
pub fn over_air(s: &SpecialPlan, air: &Plan) -> bool {
    let rank = |robust: bool, deep: bool, hit_on: u32, margin: f32| (2 - robust as u8 - deep as u8, !robust as u8, hit_on as f32, -margin);
    rank(s.robust, s.deep, s.hit_on, s.margin).partial_cmp(&rank(air.robust, air.deep, air.hit_on, air.margin)) == Some(core::cmp::Ordering::Less)
}

fn search_all(x: f32, y: f32, vx: f32, lr: f32, target: &Target, earliest: u32, floor: (f32, f32), facing_you: bool,
              start: Option<SpecialPlanned>) -> Option<SpecialPlanned> {
    let mut best = farores_from(x, y, vx, lr, target, earliest, floor, start);
    best = nayru_from(x, y, vx, lr, target, earliest, best);
    if facing_you {
        best = dins_from(x, y, vx, lr, target, earliest, best);
        best = phantom_from(x, y, vx, lr, target, earliest, best);
    }
    best
}


// From the air (Switch 1, 13.0.5, the specials passes; the agent repo's `.lab/partner/hurtfiles/air_specials.py`, `dins_air.py` and
// `farores.py`, each exact to 0.0001 a frame while she's in the air). With the press applied on P, the special's first frame (P + 1)
// still moves her as she'd have moved. From its next frame, her rise:
// - Farore's Wind: the first frame's halved (`speed_div_y` 2), less `accel_y` (0.03) a frame, through the start; then the warp, as
//   from the ground.
// - Nayru's Love: the first frame's x `speed_mul_y` (0.7), less `accel_y` (0.048) a frame, falling no faster than 1.35. Its boxes
//   are the ground's (`SpecialAirN` has the same as `SpecialN`), around her as she moves.
// - Phantom Slash: the first frame's x `air_speed_mul_y` (0.6), less her gravity (0.071) a frame, no faster than 1.35. The Phantom is
//   14.55 behind her (measured), at her height, from her special's first frame, and follows her across and up until it attacks
//   (drifting, on Switch 1 2026-11-14 `sm-zelda`; on the ground it stays where it showed while she slides).
// - Din's Fire: none for 11 frames, then 0.012 (`accel_y`) more a frame through frame 24, then her gravity. The stick forward that
//   picks it drifts her 0.175 forward over its first 6 frames (from still across). The fireball shows on frame 12, 7.513 ahead of and
//   12.413 above her then (measured).
// With speed across (Switch 1, 2026-11-14, `sm-zelda`: from a full hop drifting at 0.585 and 1.092, `moving_specials.py`): the first
// frame as she'd have moved (for Din's Fire, with the forward stick's drift: 0.065 more, up to 1.092); then that speed x the
// special's own (Farore's Wind / `speed_div_x` 1.6667, Nayru's Love / `start_x_mul` 4, the Phantom x `air_speed_mul_x` 0.8,
// Din's Fire x `speed_mul_x` 0.8), less the brake each frame: her air brake 0.006, Din's Fire's `brake_x` 0.01. Exact on every rep.
const FW_AIR_DIV_Y: f32 = 2.0;
const FW_AIR_ACCEL_Y: f32 = 0.03;
/// The start's frames from the air before the warp moves her (0 to 16; the warp's first move is on frame 17, P + 18).
const FW_AIR_START: u32 = 17;
const NAYRU_AIR_MUL_Y: f32 = 0.7;
const NAYRU_AIR_ACCEL_Y: f32 = 0.048;
const PHANTOM_AIR_MUL_Y: f32 = 0.6;
const PHANTOM_BEHIND_AIR: f32 = 14.55;
const DEIN_AIR_STILL_UNTIL: u32 = 11;
const DEIN_AIR_ACCEL_Y: f32 = 0.012;
const DEIN_AIR_START_UNTIL: u32 = 24;
const FW_AIR_DIV_X: f32 = 1.6667;
const NAYRU_AIR_DIV_X: f32 = 4.0;
const PHANTOM_AIR_MUL_X: f32 = 0.8;
const DEIN_AIR_MUL_X: f32 = 0.8;
const DEIN_AIR_BRAKE_X: f32 = 0.01;
const ZELDA_AIR_ACCEL_X: f32 = 0.065;
const ZELDA_AIR_MAX_X: f32 = 1.092;
const DEIN_AIR_FORWARD: f32 = 7.513;
const DEIN_AIR_UP: f32 = 12.413;
const ZELDA_GRAVITY: f32 = 0.071;
const ZELDA_FALL_CAP: f32 = 1.35;
/// Farore's Wind's start box in the air (`SpecialAirHiStart`): 6% at 80 on her `rot` bone. It sends up, so the plan doesn't want it.
const FW_AIR_START_BOX: Hitbox = Hitbox { frame: 0, id: 0, forward: 0.0, up: 0.0, radius: 10.5, damage: 6.0, kbg: 100.0, bkb: 60.0, to: (0.0, 0.0), depth: (0.0, 0.0) };
/// How much further than its own size Farore's Wind's start box must stay from the target, from the air. A target flying close past
/// her pushes her (the fighters' jostle): on Switch 1 (2026-11-14, `air-fw`) Mario passing 2 to 7 under her moved her 0.5 to 1.8
/// before the warp, and in 3 of 44 the start box hit him (6%, sending up) instead of the planned reappear. Not modelled otherwise.
const FW_AIR_JOSTLE_ROOM: f32 = 2.0;
/// How far above the floor Farore's Wind from the air must reappear: a warp that meets the floor slides along it (not modelled).
const FW_AIR_CLEARANCE: f32 = 1.0;

/// Zelda in the air before a special: where she is on each offset from now (`path[0]`, now; `path[i]`, offset i) if she presses
/// nothing (the stick neutral, so her speed across falls by her air brake), for as long as she's in the air, and the height of the
/// floor she'd land on.
#[derive(Clone, Copy, Debug)]
pub struct Aloft<'a> {
    pub path: &'a [(f32, f32)],
    pub floor_y: f32,
}

/// How a special from the air moves her (above).
#[derive(Clone, Copy, PartialEq)]
enum Rise {
    Farores,
    Nayru,
    Phantom,
    Dins,
}

/// Where she is on each frame of a special from the air pressed on `press_on`, facing `lr`: `out[k]` on its frame k (offset
/// press_on + 1 + k), up to `frames` frames or until she'd be down on the floor. False if she isn't in the air on its first frame.
fn air_track(al: &Aloft, lr: f32, press_on: u32, frames: u32, rise: Rise, out: &mut Vec<(f32, f32)>) -> bool {
    out.clear();
    let p = press_on as usize;
    let (Some(&(x0, y0)), Some(&(x1, y1))) = (al.path.get(p), al.path.get(p + 1)) else { return false };
    let v0y = y1 - y0;
    // Across: the first frame as she'd have moved (Din's Fire's stick forward drifting her too), then the special's own speed.
    let (mut x, v0x) = if rise == Rise::Dins {
        let before = if p >= 1 { x0 - al.path[p - 1].0 } else { x1 - x0 };
        let v = (before + lr * ZELDA_AIR_ACCEL_X).clamp(-ZELDA_AIR_MAX_X, ZELDA_AIR_MAX_X);
        (x0 + v, v)
    } else {
        (x1, x1 - x0)
    };
    let (mut vx, brake) = match rise {
        Rise::Farores => (v0x / FW_AIR_DIV_X, FW_AIR_BRAKE_X),
        Rise::Nayru => (v0x / NAYRU_AIR_DIV_X, FW_AIR_BRAKE_X),
        Rise::Phantom => (v0x * PHANTOM_AIR_MUL_X, FW_AIR_BRAKE_X),
        Rise::Dins => (v0x * DEIN_AIR_MUL_X, DEIN_AIR_BRAKE_X),
    };
    let mut y = y1;
    out.push((x, y));
    let mut vy = match rise {
        Rise::Farores => v0y / FW_AIR_DIV_Y - FW_AIR_ACCEL_Y,
        Rise::Nayru => (v0y * NAYRU_AIR_MUL_Y - NAYRU_AIR_ACCEL_Y).max(-ZELDA_FALL_CAP),
        Rise::Phantom => (v0y * PHANTOM_AIR_MUL_Y - ZELDA_GRAVITY).max(-ZELDA_FALL_CAP),
        Rise::Dins => 0.0,
    };
    for k in 1..frames {
        y += vy;
        if y <= al.floor_y {
            break;
        }
        vx = vx.signum() * (vx.abs() - brake).max(0.0);
        x += vx;
        out.push((x, y));
        let next = k + 1;
        vy = match rise {
            Rise::Farores => vy - FW_AIR_ACCEL_Y,
            Rise::Nayru => (vy - NAYRU_AIR_ACCEL_Y).max(-ZELDA_FALL_CAP),
            Rise::Phantom => (vy - ZELDA_GRAVITY).max(-ZELDA_FALL_CAP),
            Rise::Dins if next <= DEIN_AIR_STILL_UNTIL => 0.0,
            Rise::Dins if next <= DEIN_AIR_START_UNTIL => vy - DEIN_AIR_ACCEL_Y,
            Rise::Dins => (vy - ZELDA_GRAVITY).max(-ZELDA_FALL_CAP),
        };
    }
    true
}

/// Her moves (dx, dy) on each frame of a special from the air, facing right, for the tests: `frames` frames from the press on offset
/// `press_on`.
pub fn air_moves(al: &Aloft, special: Special, press_on: u32, frames: u32) -> Vec<(f32, f32)> {
    let rise = match special {
        Special::FaroresWind => Rise::Farores,
        Special::NayrusLove => Rise::Nayru,
        Special::Phantom => Rise::Phantom,
        Special::DinsFire => Rise::Dins,
    };
    let mut track = Vec::new();
    if !air_track(al, 1.0, press_on, frames, rise, &mut track) {
        return Vec::new();
    }
    let mut prev = al.path[press_on as usize];
    track.iter().map(|&(x, y)| {
        let d = (x - prev.0, y - prev.1);
        prev = (x, y);
        d
    }).collect()
}

/// The fireball's flight from where it shows, at `age` and steered `steer`: the blast's place from there (along her facing, up), and
/// the lowest it goes from there before (to check it against the floor, as `dein_blast` does from the ground).
fn dein_flight(age: u32, steer: i8) -> ((f32, f32), f32) {
    let (mut fwd, mut up, mut lowest) = (0f32, 0f32, 0f32);
    for k in 1..=age {
        lowest = lowest.min(up);
        let speed = DEIN_SPEED + DEIN_ACCEL * k as f32;
        let angle = (steer as f32 * DEIN_ANGLE_ADD * k as f32).to_radians();
        fwd += speed * angle.cos();
        up += speed * angle.sin();
    }
    ((fwd, up), lowest)
}

/// Farore's Wind from the air, as `plan_farores` from the ground: each press frame, each way the stick can warp it (down too, if she
/// reappears above the floor), reappearing over the floor from `floor.0` to `floor.1` with `FW_EDGE_ROOM` to spare.
pub fn plan_farores_air(al: &Aloft, lr: f32, target: &Target, earliest: u32, floor: (f32, f32)) -> Option<SpecialPlanned> {
    farores_air(al, lr, target, earliest, floor, None)
}

fn farores_air(al: &Aloft, lr: f32, target: &Target, earliest: u32, floor: (f32, f32), mut best: Option<SpecialPlanned>)
    -> Option<SpecialPlanned> {
    let mut boxes = Vec::new();
    let mut track = Vec::new();
    let mut sticks = vec![(0i8, 0i8)];
    for deg in (0..360).step_by(5) {
        for tenth in 5..=10 {
            let (t, a) = (tenth as f32 / 10.0, (deg as f32).to_radians());
            sticks.push(((127.0 * t * a.cos()).round() as i8, (127.0 * t * a.sin()).round() as i8));
        }
    }
    for press_on in earliest..=earliest + SPECIAL_MAX_WAIT {
        if (press_on + FW_REAPPEAR) as usize > target.path.len() || past_settled(best.as_ref(), press_on + FW_REAPPEAR) {
            break;
        }
        // In the air through the start; a later press starts lower.
        if !air_track(al, lr, press_on, FW_AIR_START, Rise::Farores, &mut track) || track.len() < FW_AIR_START as usize {
            break;
        }
        let (sx, sy) = track[FW_AIR_START as usize - 1];
        for &stick in sticks.iter() {
            let v = fw_warp(stick);
            let (rx, ry) = (sx + v.0 * FW_MOVE_TIME as f32, sy + v.1 * FW_MOVE_TIME as f32);
            let (nx, ny) = (rx + FW_XY_SPEED * v.0 - FW_AIR_BRAKE_X * v.0.signum(), ry + FW_XY_SPEED * v.1 * 0.9);
            if rx.min(nx) < floor.0 + FW_EDGE_ROOM || rx.max(nx) > floor.1 - FW_EDGE_ROOM || ry.min(ny) < al.floor_y + FW_AIR_CLEARANCE {
                continue;
            }
            let far = |k: u32, (zx, zy): (f32, f32)| {
                target.path.get((press_on + FW_REAPPEAR + k) as usize - 1).map_or(true, |&(tx, ty)| {
                    ((tx - zx).powi(2) + (ty + 5.0 - zy - FW_ROT.1).powi(2)).sqrt() > FW_REAPPEAR_BOXES[1].radius + 20.0
                })
            };
            if far(0, (rx, ry)) && far(1, (nx, ny)) {
                continue;
            }
            let face = if v.0.abs() > 1e-3 { v.0.signum() } else { lr };
            boxes.clear();
            for on in FW_START_ON {
                let (zx, zy) = track[on as usize - 1];
                boxes.push(Placed {
                    offset: press_on + on,
                    id: FW_AIR_START_BOX.id,
                    x: zx + lr * FW_ROT.0,
                    y: zy + FW_ROT.1,
                    to: (0.0, 0.0),
                    radius: FW_AIR_START_BOX.radius + FW_AIR_JOSTLE_ROOM,
                    hit: FW_AIR_START_BOX,
                    away_from: Some(zx),
                    unwanted: true,
                });
            }
            for (k, (zx, zy)) in [(rx, ry), (nx, ny)].into_iter().enumerate() {
                for b in FW_REAPPEAR_BOXES.iter() {
                    boxes.push(Placed {
                        offset: press_on + FW_REAPPEAR + k as u32,
                        id: b.id,
                        x: zx + face * FW_ROT.0,
                        y: zy + FW_ROT.1,
                        to: (0.0, 0.0),
                        radius: b.radius,
                        hit: *b,
                        away_from: Some(zx),
                        unwanted: false,
                    });
                }
            }
            let p = judge_with(Special::FaroresWind, press_on, 0, 0, stick, 0, &boxes, lr, target, best.as_ref());
            if best.as_ref().map_or(true, |b| better(&p, b)) {
                best = Some(p);
            }
        }
    }
    best
}

/// Nayru's Love from the air, as `plan_nayru`: each press frame whose boxes all come out before she's down.
pub fn plan_nayru_air(al: &Aloft, lr: f32, target: &Target, earliest: u32) -> Option<SpecialPlanned> {
    nayru_air(al, lr, target, earliest, None)
}

fn nayru_air(al: &Aloft, lr: f32, target: &Target, earliest: u32, mut best: Option<SpecialPlanned>) -> Option<SpecialPlanned> {
    let mut boxes = Vec::new();
    let mut track = Vec::new();
    for press_on in earliest..=earliest + SPECIAL_MAX_WAIT {
        if (press_on + NAYRU_MULTI_FROM) as usize > target.path.len() || past_settled(best.as_ref(), press_on + NAYRU_MULTI_FROM) {
            break;
        }
        // Its last hit on frame 25 (P + 26): in the air until then.
        if !air_track(al, lr, press_on, NAYRU_LAST, Rise::Nayru, &mut track) || track.len() < NAYRU_LAST as usize {
            break;
        }
        boxes.clear();
        for on in NAYRU_MULTI_FROM..=NAYRU_MULTI_UNTIL {
            let (zx, zy) = track[on as usize - 1];
            boxes.push(Placed {
                offset: press_on + on,
                id: NAYRU_MULTI.id,
                x: zx + NAYRU_MULTI.forward,
                y: zy + NAYRU_MULTI.up,
                to: NAYRU_MULTI.to,
                radius: NAYRU_MULTI.radius,
                hit: NAYRU_MULTI,
                away_from: Some(zx),
                unwanted: true,
            });
        }
        let (zx, zy) = track[NAYRU_LAST as usize - 1];
        for b in NAYRU_FINISH.iter() {
            boxes.push(Placed {
                offset: press_on + NAYRU_LAST,
                id: b.id,
                x: zx + b.forward,
                y: zy + b.up,
                to: b.to,
                radius: b.radius,
                hit: *b,
                away_from: Some(zx),
                unwanted: false,
            });
        }
        let p = judge(Special::NayrusLove, press_on, 0, 0, 0, &boxes, lr, target, best.as_ref());
        let p = SpecialPlanned { plan: SpecialPlan { damage: NAYRU_FINISH[0].damage, ..p.plan }, ..p };
        if best.as_ref().map_or(true, |b| better(&p, b)) {
            best = Some(p);
        }
    }
    best
}

/// Phantom Slash from the air, as `plan_phantom`: each press frame and second press, if she's still in the air when the Phantom
/// attacks (its height is hers then).
pub fn plan_phantom_air(al: &Aloft, lr: f32, target: &Target, earliest: u32) -> Option<SpecialPlanned> {
    phantom_air(al, lr, target, earliest, None)
}

fn phantom_air(al: &Aloft, lr: f32, target: &Target, earliest: u32, mut best: Option<SpecialPlanned>) -> Option<SpecialPlanned> {
    let mut boxes = Vec::new();
    let mut track = Vec::new();
    let reach = hurt_reach(target);
    let presses: Vec<(u32, u32)> =
        (PHANTOM_ATTACK_FRAME..=PHANTOM_LAST_PRESS).map(|t| (t, t)).chain(core::iter::once((0, PHANTOM_FULL))).collect();
    for press_on in earliest..=earliest + SPECIAL_MAX_WAIT {
        // Its soonest attack, on its own frame 15.
        if (press_on + 1 + PHANTOM_ATTACK_FRAME) as usize > target.path.len() {
            break;
        }
        if !air_track(al, lr, press_on, PHANTOM_FULL + 1, Rise::Phantom, &mut track) || track.len() <= PHANTOM_ATTACK_FRAME as usize {
            break;
        }
        for &(t, a) in presses.iter() {
            let (_, form, charge) = phantom_form(a);
            let first_frame = PHANTOM_FORMS[form].iter().map(|b| b.frame).min().unwrap_or(0);
            let attack_on = press_on + 1 + a;
            // In the air when it attacks: it follows her there, 14.55 behind and at her height, and attacks from that place.
            let Some(&(hx, hy)) = track.get(a as usize) else { continue };
            let start_x = hx - lr * PHANTOM_BEHIND_AIR;
            if attack_on as usize > target.path.len() || past_settled(best.as_ref(), attack_on + first_frame) {
                continue;
            }
            let add = PHANTOM_ATTACK_ADD_CHARGE * charge as f32;
            let kick = form == PHANTOM_KICK_FORM;
            boxes.clear();
            for b in PHANTOM_FORMS[form].iter() {
                let px = start_x + lr * phantom_travel(charge, b.frame);
                boxes.push(Placed {
                    offset: attack_on + b.frame,
                    id: b.id,
                    x: px + lr * b.forward,
                    y: hy + b.up,
                    to: (lr * b.to.0, b.to.1),
                    radius: b.radius,
                    hit: Hitbox { damage: b.damage + add, ..*b },
                    away_from: if kick { Some(px) } else { None },
                    unwanted: false,
                });
            }
            let second_on = if t > 0 { press_on + t } else { 0 };
            let p = match all_far(&boxes, target, reach) {
                Some(at_least) => far_miss(Special::Phantom, press_on, second_on, 0, charge, at_least),
                None => judge(Special::Phantom, press_on, second_on, 0, charge, &boxes, lr, target, best.as_ref()),
            };
            if best.as_ref().map_or(true, |b| better(&p, b)) {
                best = Some(p);
            }
        }
    }
    best
}

/// Din's Fire from the air, as `plan_dins`: each press frame, age and steer, if she's still in the air at the let-go.
pub fn plan_dins_air(al: &Aloft, lr: f32, target: &Target, earliest: u32) -> Option<SpecialPlanned> {
    dins_air(al, lr, target, earliest, None)
}

fn dins_air(al: &Aloft, lr: f32, target: &Target, earliest: u32, mut best: Option<SpecialPlanned>) -> Option<SpecialPlanned> {
    let mut boxes = Vec::new();
    let mut track = Vec::new();
    let reach = hurt_reach(target);
    let steers = [0i8, 1, -1];
    let flights: Vec<Vec<((f32, f32), f32)>> =
        steers.iter().map(|&steer| (DEIN_YOUNGEST..=DEIN_LIFE).map(|age| dein_flight(age, steer)).collect()).collect();
    // The fireball's frame from her special's first frame, and the let-go's for an age (`second_on` - press - 1).
    let shows = DEIN_BALL_FROM - 1;
    for press_on in earliest..=earliest + SPECIAL_MAX_WAIT {
        let first_box = |age: u32| press_on + DEIN_BALL_FROM + age - 1 + DEIN_BLAST_AFTER;
        if first_box(DEIN_YOUNGEST) as usize > target.path.len() {
            break;
        }
        if !air_track(al, lr, press_on, DEIN_BALL_FROM + DEIN_LIFE, Rise::Dins, &mut track) || track.len() <= shows as usize {
            break;
        }
        let (zx, zy) = track[shows as usize];
        let (sx, sy) = (zx + lr * DEIN_AIR_FORWARD, zy + DEIN_AIR_UP);
        for (si, &steer) in steers.iter().enumerate() {
            for age in DEIN_YOUNGEST..=DEIN_LIFE {
                let second_on = press_on + DEIN_BALL_FROM + age - 2;
                if past_settled(best.as_ref(), first_box(age)) || first_box(age) as usize > target.path.len() {
                    break;
                }
                // In the air at the let-go, and the fireball not steered into the floor first.
                if track.len() <= (second_on - press_on - 1) as usize {
                    break;
                }
                let ((fwd, up), lowest) = flights[si][(age - DEIN_YOUNGEST) as usize];
                if sy + lowest - al.floor_y < DEIN_FLOOR_CLEARANCE {
                    break;
                }
                let (scale, mul) = dein_scale(age);
                boxes.clear();
                for k in 0..DEIN_BLAST_FRAMES {
                    for b in DEIN_BLAST.iter() {
                        boxes.push(Placed {
                            offset: first_box(age) + k,
                            id: b.id,
                            x: sx + lr * fwd,
                            y: sy + up,
                            to: (0.0, 0.0),
                            radius: b.radius * scale,
                            hit: Hitbox { damage: b.damage * mul, ..*b },
                            away_from: None,
                            unwanted: false,
                        });
                    }
                }
                let p = match all_far(&boxes, target, reach) {
                    Some(at_least) => far_miss(Special::DinsFire, press_on, second_on, steer, age, at_least),
                    None => judge(Special::DinsFire, press_on, second_on, steer, age, &boxes, lr, target, best.as_ref()),
                };
                if best.as_ref().map_or(true, |b| better(&p, b)) {
                    best = Some(p);
                }
            }
        }
    }
    best
}

/// `plan_best` from the air (`Aloft`): Farore's Wind and Nayru's Love, and Din's Fire and Phantom Slash if she faces
/// you. None if she can't do any before she's down.
pub fn plan_best_air(al: &Aloft, lr: f32, target: &Target, earliest: u32, floor: (f32, f32), facing_you: bool) -> Option<SpecialPlanned> {
    search_air(al, lr, target, earliest, floor, facing_you, None)
}

/// `plan_best_over` from the air.
pub fn plan_best_over_air(al: &Aloft, lr: f32, target: &Target, earliest: u32, floor: (f32, f32), facing_you: bool, air: &Plan)
    -> Option<SpecialPlanned> {
    let stand_in = stand_in(air);
    search_air(al, lr, target, earliest, floor, facing_you, Some(stand_in)).filter(|p| better(p, &stand_in) && over_air(&p.plan, air))
}

fn search_air(al: &Aloft, lr: f32, target: &Target, earliest: u32, floor: (f32, f32), facing_you: bool,
              start: Option<SpecialPlanned>) -> Option<SpecialPlanned> {
    let mut best = farores_air(al, lr, target, earliest, floor, start);
    best = nayru_air(al, lr, target, earliest, best);
    if facing_you {
        best = dins_air(al, lr, target, earliest, best);
        best = phantom_air(al, lr, target, earliest, best);
    }
    best
}

// From a walk (Switch 1, 2026-11-14, `sm-zelda`: walking at 0.5004, `moving_specials.py`): before the press her stick is neutral, so the
// walk's speed holds through offset 1 and loses her ground brake (0.116) a frame from offset 2. The special's first frame moves her as
// she'd have moved with its stick: Din's Fire's forward stick speeds the walk up (0.0714 at 0.5, measured; pressed on offset 1, while
// still walking, up to the walk's 0.914), the others' slows it by the brake. Then the brake each frame, the Phantom's second frame
// x `ground_speed_mul_x` (0.8) first. Exact on every rep; standing, Din's Fire doesn't move her (`d2-zelda`).
const ZELDA_GROUND_BRAKE: f32 = 0.116;
const ZELDA_WALK_MAX: f32 = 0.914;
const DEIN_WALK_STEP: f32 = 0.0714;
const PHANTOM_GROUND_MUL_X: f32 = 0.8;

/// A walk at `vx` with the stick let go, through the press on `press_on`: its speed on the press frame, and how far it's gone.
fn walk_until_press(vx: f32, press_on: u32) -> (f32, f32) {
    let way = vx.signum();
    let (mut speed, mut d) = (vx.abs(), 0f32);
    for t in 1..=press_on {
        if t >= 2 {
            speed = (speed - ZELDA_GROUND_BRAKE).max(0.0);
        }
        d += way * speed;
    }
    (speed, d)
}

/// How far along x she's slid from where she is now, on each of a special's first `frames` frames (`out[k]` on its frame k, offset
/// press_on + 1 + k), pressed on `press_on` from a walk at `vx`, facing `lr`. All 0 standing.
fn ground_slide(vx: f32, lr: f32, press_on: u32, frames: u32, special: Special, out: &mut Vec<f32>) {
    out.clear();
    let way = vx.signum();
    let (mut speed, mut d) = walk_until_press(vx, press_on);
    for k in 0..frames {
        speed = match (special, k) {
            (Special::DinsFire, 0) if press_on == 1 && speed > 0.0 && way == lr.signum() => (speed + DEIN_WALK_STEP).min(ZELDA_WALK_MAX),
            (Special::Phantom, 1) => (speed * PHANTOM_GROUND_MUL_X - ZELDA_GROUND_BRAKE).max(0.0),
            _ => (speed - ZELDA_GROUND_BRAKE).max(0.0),
        };
        d += way * speed;
        out.push(d);
    }
}

/// `ground_slide` on one frame of a special (`frame`), for each press frame from `earliest` to `SPECIAL_MAX_WAIT` later.
fn slides_on(vx: f32, lr: f32, earliest: u32, special: Special, frame: u32) -> Vec<f32> {
    let mut slid = Vec::new();
    (earliest..=earliest + SPECIAL_MAX_WAIT)
        .map(|press_on| {
            ground_slide(vx, lr, press_on, frame + 1, special, &mut slid);
            slid[frame as usize]
        })
        .collect()
}

/// Her moves along x on each of a special's first `frames` frames from a walk at `vx` (facing right), pressed on `press_on`, for the
/// tests.
pub fn ground_moves(special: Special, vx: f32, press_on: u32, frames: u32) -> Vec<f32> {
    let mut slid = Vec::new();
    ground_slide(vx, 1.0, press_on, frames, special, &mut slid);
    let mut last = walk_until_press(vx, press_on).1;
    slid.iter()
        .map(|&d| {
            let m = d - last;
            last = d;
            m
        })
        .collect()
}

/// One special, forced (the Return Move row), from the ground standing or from a walk at `vx` (`plan_best_moving`): its best plan.
/// None for Din's Fire and the Phantom unless she faces you (they send the way she faces, and a special has no turn here).
pub fn plan_one(special: Special, x: f32, y: f32, vx: f32, lr: f32, target: &Target, earliest: u32, floor: (f32, f32), facing_you: bool)
    -> Option<SpecialPlanned> {
    match special {
        Special::FaroresWind => farores_from(x, y, vx, lr, target, earliest, floor, None),
        Special::NayrusLove => nayru_from(x, y, vx, lr, target, earliest, None),
        Special::DinsFire if facing_you => dins_from(x, y, vx, lr, target, earliest, None),
        Special::Phantom if facing_you => phantom_from(x, y, vx, lr, target, earliest, None),
        _ => None,
    }
}

/// `plan_one` from the air (`Aloft`).
pub fn plan_one_air(special: Special, al: &Aloft, lr: f32, target: &Target, earliest: u32, floor: (f32, f32), facing_you: bool)
    -> Option<SpecialPlanned> {
    match special {
        Special::FaroresWind => farores_air(al, lr, target, earliest, floor, None),
        Special::NayrusLove => nayru_air(al, lr, target, earliest, None),
        Special::DinsFire if facing_you => dins_air(al, lr, target, earliest, None),
        Special::Phantom if facing_you => phantom_air(al, lr, target, earliest, None),
        _ => None,
    }
}
