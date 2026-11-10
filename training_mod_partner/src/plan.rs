//! The return's plan: when the partner jumps, which way it drifts and when it attacks, so a wanted hitbox meets a launched
//! target before anything stronger does, and sends it the way the partner faces (step 6 of SSBU Reversing Agent
//! docs/DOUBLES_PRACTICE_PARTNER.md).
//!
//! Frames are counted from now, the frame the plan is made on, as the fighter hook sees them: offset d is frame now + d.
//! An input published now is applied (by the control call) on now + 1, and what it changes shows from the frame after
//! that: an input applied on offset t takes effect from offset t + 1. So:
//! - a jump applied on offset j shows its jump squat on j + 1..j + squat, and airborne frame n is offset j + squat + n;
//! - an attack applied on a frame starts (shows its frame 1) on the next, and its frame k is k - 1 frames later;
//! - a stick applied on a frame changes the speed the partner moves with from the next.
//!
//! Measured on 13.0.5 (Switch): a jump published on frame P shows in the squat on P + 2 and airborne on P + 5, an attack
//! published on P shows on P + 2.
//!
//! The target is a vertical capsule over its position (`Hurt`); a hitbox meets it when they overlap. The first attack frame
//! that meets the target decides the hit, and of the boxes meeting it then, the lowest id wins (the game's rule). The plan
//! is good if that box is a wanted one, the target is ahead of its centre along the partner's facing, and the hit replaces
//! the target's launch.
//!
//! A hit during hitstun replaces the launch only if the hitstun it gives is more than what's left; otherwise the old launch
//! keeps its speed and is only bent a little (Switch, 13.0.5: 100 late hits with 21 frames of hitstun left, against 17 given,
//! kept going the way they were; 32 with 15 left, against 15.1 given, were sent back). The hitstun a hit gives is the
//! game's knockback formula times 0.4 (`hitstun`).

/// One hitbox of an attack on one attack frame, as an offset from the attacker (forward along its facing, up).
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Hitbox {
    pub frame: u32,
    pub id: u32,
    pub forward: f32,
    pub up: f32,
    pub radius: f32,
    pub damage: f32,
    /// Knockback growth and base knockback.
    pub kbg: f32,
    pub bkb: f32,
}

/// Air drift at full stick: speed builds by `accel` a frame up to `max`; with the stick let go it falls by `brake` a frame.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Drift {
    pub accel: f32,
    pub max: f32,
    pub brake: f32,
}

/// The target's hurtbox: a vertical capsule from `low` to `high` above its position, `radius` around.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Hurt {
    pub low: f32,
    pub high: f32,
    pub radius: f32,
}

/// A guess for a mid-weight like Mario tumbling, until hurtboxes are read from the game: between a core that measured 3-7
/// above his position at radius 2.5, and `HURT_ENVELOPE`.
pub const DEFAULT_HURT: Hurt = Hurt { low: 2.0, high: 9.0, radius: 4.0 };

/// One of a fighter's hurtboxes, relative to its position: a capsule from (ax, ay) to (bx, by), radius r.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Capsule {
    pub ax: f32,
    pub ay: f32,
    pub bx: f32,
    pub by: f32,
    pub r: f32,
}

/// The launched target, as predicted from now.
#[derive(Clone, Copy, Debug)]
pub struct Target<'a> {
    /// Where it is on each offset from 1: `path[i]` on offset i + 1.
    pub path: &'a [(f32, f32)],
    /// The index in `path` it lands on, if it does.
    pub lands: Option<usize>,
    /// Its hitstun left on each frame of `path`. Empty: not checked.
    pub stun: &'a [f32],
    /// Its percent now, and its weight.
    pub percent: f32,
    pub weight: f32,
    /// Its real hurtboxes on each frame of `path`, where known. Elsewhere (and if empty) `hurt` stands in.
    pub shapes: &'a [Option<Vec<Capsule>>],
    pub hurt: Hurt,
    /// Added to each known hurtbox's radius: positive for a larger one, negative for a smaller one.
    pub grow: f32,
}

/// The hitstun a hitbox gives a target at this percent and weight: Ultimate's knockback formula, with the hit's damage
/// added first, times 0.4.
pub fn hitstun(b: &Hitbox, percent: f32, weight: f32) -> f32 {
    let p = percent + b.damage;
    let kb = ((p / 10.0 + p * b.damage / 20.0) * 200.0 / (weight + 100.0) * 1.4 + 18.0) * b.kbg / 100.0 + b.bkb;
    kb * 0.4
}

/// A hit must give at least this many frames more hitstun than the target has left, so the prediction's error can't make it
/// fall short. Checked against the weakest wanted box on the frame: with real hurtboxes on the Switch, 31 hits with 18.41
/// frames left all kept the target's launch and 67 with 6.41 to 17.41 left all replaced it. That's the 17.94 frames boxes 1
/// and 2 give there, not box 3's 21.1.
pub const STUN_MARGIN: f32 = 0.5;
/// No hit is planned this close to the target's predicted landing: the landing is predicted to within 2 frames (step 4),
/// and on the Switch 8 of 12 hits planned within that missed, the target down first.
pub const LAND_MARGIN: usize = 2;

/// The move and jump the partner returns with.
#[derive(Clone, Copy, Debug)]
pub struct Kit<'a> {
    pub jump_squat: u32,
    /// Height above takeoff on each airborne frame, from frame 1. It lands on the frame after the last.
    pub hop: &'a [f32],
    pub boxes: &'a [Hitbox],
    pub drift: Drift,
    /// Hitboxes doing less damage than this are the ones wanted (the forward air's 4% late hit, not its 20% sweet spot).
    pub wanted_below: f32,
    /// An attack starting early in the jump cuts its rise short: `(a, v)` means an attack showing on airborne frame a
    /// rises v on the next frame, then `gravity` less each frame, falling no faster than `fall_cap`. An attack starting
    /// after every `a` here leaves `hop` as it is.
    pub cut_rise: &'a [(u32, f32)],
    pub gravity: f32,
    pub fall_cap: f32,
    /// The earliest airborne frame an attack may show on.
    pub first_attack: u32,
    /// On the ground with the stick let go, speed falls by this much a frame.
    pub ground_brake: f32,
    /// How much of its speed along the ground a jump with the stick neutral keeps as it leaves the ground.
    pub jump_keeps: f32,
    /// How much more speed the first frame of a turn around loses.
    pub turn_brake: f32,
    /// A dash: the speed it starts at and how many frames it keeps it, then it falls by `ground_brake` a frame to `run_speed`.
    pub dash_speed: f32,
    pub dash_holds: u32,
    pub run_speed: f32,
    /// How many frames later a dash the other way gets moving: it turns the partner around, from the same frame.
    pub turn_dash_lag: u32,
}

/// Where the partner is when the plan is made.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Partner {
    /// On the ground and not jumping yet.
    Standing { x: f32, y: f32 },
    /// The same, moving along the ground at `vx`: walking, turning, or sliding to a stop. The stick goes neutral with the first
    /// input, so it slows down from then on. `turning` is that it turns around first, which the plan's facing already allows for.
    /// `run_room` is how far along its facing it can run from here (see `run_takeoff`): 0 if it can't dash, and short of any fighter
    /// on the ground in the way.
    Moving { x: f32, y: f32, vx: f32, turning: bool, run_room: f32 },
    /// In the jump: `airborne` is the airborne frame shown now, `x` and `vx` as of it, `base_y` where it left the ground.
    /// `stick_now` is the stick already applied for the next frame. `attacking_since` is the airborne frame its attack
    /// started on, if it has.
    Airborne { x: f32, vx: f32, airborne: u32, base_y: f32, stick_now: i8, attacking_since: Option<u32> },
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Plan {
    /// Offset the jump's input is applied on (0 when already airborne).
    pub jump_on: u32,
    /// Frames of full stick along the facing just before the jump, or 0 to jump from where it is.
    pub run: u32,
    /// Stick held through the jump, in world x: -1, 0 or 1. Standing, it's neutral until airborne frame `STICK_FROM`.
    pub stick: i8,
    /// Airborne frame the attack's frame 1 shows on.
    pub attack_on: u32,
    /// Offset of the planned hit, and its attack frame.
    pub hit_on: u32,
    pub hit_frame: u32,
    /// How safe the hit is, in units: the least of how deep the box reaches in, how far the target is ahead of its centre,
    /// and how far a stronger box stays clear. Negative for a predicted miss: how far it stays out.
    pub margin: f32,
    /// Whether it's still a good hit with the target's hurtbox as large as `HURT_ENVELOPE`, and as small as `HURT_CORE`.
    /// Only worked out for the plan chosen and those it was compared with: elsewhere they may read false.
    pub robust: bool,
    pub deep: bool,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Miss {
    /// The target lands before the attack could reach it, by this many frames at best.
    TooLate(u32),
    /// The target stays out of reach, by this many units at best.
    OutOfReach(f32),
    /// Only an unwanted (stronger) hitbox can meet it first.
    WrongHitbox,
    /// A wanted box can meet it, but it wouldn't send the target back: the target is behind the box's centre, or has more
    /// hitstun left than the hit gives, so it keeps its launch.
    WrongWay,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Planned {
    pub plan: Plan,
    /// None when the plan reaches; otherwise the closest attempt and why it misses.
    pub miss: Option<Miss>,
}

/// Plans that still make a good hit with the target's hurtbox as large as this are preferred (`robust`): its first contact
/// is still a wanted box, ahead, that replaces the launch. A tumbling fighter's hurtbox turns as it spins. Mario tumbling on
/// the Switch, each pair at the same spot within 0.05 units, so the difference is how he was turned:
/// - box 3 missed him with its edge 10.9 above his position, and the sweet spot hit him with its edge 13.6 above;
/// - the sweet spot hit him with its centre 7.55 to the side at the height of his position: he reached 5.3 sideways.
///
/// Requiring a hit on a small core as well (3-7 above, radius 2.5) left almost no plans; `HURT_CORE` is between that and
/// `DEFAULT_HURT`. Plans good with both are preferred (`deep`), then with the envelope only.
pub const HURT_ENVELOPE: Hurt = Hurt { low: 0.0, high: 10.0, radius: 6.5 };
/// Switch: with a plan good for `DEFAULT_HURT` but not this, 14 of 100 reps missed Mario by a hair (2026-11-07, s7).
pub const HURT_CORE: Hurt = Hurt { low: 2.5, high: 8.0, radius: 3.0 };
/// Where the target's real hurtboxes are known, the robustness checks grow and shrink each by this much instead: the
/// error in its predicted position, about 0.15 units at +20 frames (step 4), with room to spare.
pub const SHAPE_SLACK: f32 = 0.4;
/// Plans with at least this much margin are preferred to sooner ones: on the Switch the same return with 0.07 units of
/// margin missed 15 of 100 times, with 0.64 none of 100 (both good with `HURT_ENVELOPE`, not with `HURT_CORE`).
pub const WANTED_MARGIN: f32 = 1.0;
/// How many frames past the earliest one a standing partner may wait before jumping.
pub const MAX_WAIT: u32 = 45;
/// Standing, the stick stays neutral through the jump squat and the first airborne frame: a jump takes speed from the
/// stick as it starts, which the hop table doesn't have. Drift starts on this airborne frame.
pub const STICK_FROM: u32 = 2;
const STICKS: [i8; 3] = [0, -1, 1];
/// The most frames of running planned. A run is only looked for when jumping from where it is can't reach.
pub const MAX_RUN: u32 = 30;
/// Below this speed along the ground it counts as standing, and can dash.
const STANDING_SPEED: f32 = 0.05;

fn step_vx(vx: f32, stick: i8, d: &Drift) -> f32 {
    if stick == 0 {
        if vx > 0.0 {
            (vx - d.brake).max(0.0)
        } else {
            (vx + d.brake).min(0.0)
        }
    } else {
        let s = stick as f32;
        (vx + s * d.accel).clamp(-d.max, d.max)
    }
}

/// The partner's position on each airborne frame from `from` to the end of the hop: moving with `before` until airborne
/// frame `stick_from`, then with `stick`.
fn arc(kit: &Kit, x: f32, vx: f32, from: u32, base_y: f32, before: i8, stick: i8, stick_from: u32,
       out: &mut Vec<(f32, f32)>) {
    out.clear();
    let (mut x, mut vx) = (x, vx);
    for n in from..=kit.hop.len() as u32 {
        vx = step_vx(vx, if n >= stick_from { stick } else { before }, &kit.drift);
        x += vx;
        out.push((x, base_y + kit.hop[n as usize - 1]));
    }
}

/// Where a partner moving along the ground at `vx` is on the last frame of its jump squat, and the speed it takes into the air,
/// if the jump is applied on offset `jump_on`. The input published now reaches the stick on offset 1, so speed holds through
/// that frame and falls from the next.
///
/// Switch, 13.0.5: walking at 0.909, a jump published on frame P shows speeds 0.794, 0.678 and 0.562 in the squat on P + 2 to
/// P + 4, and 0.3875 on the first airborne frame, which is 0.562 x 0.7 less the air brake.
///
/// Turning around, the turn shows from offset 2, and that frame loses `turn_brake` as well: walking at 0.910, 0.706 on it, against
/// 0.794 without the turn.
pub fn takeoff(kit: &Kit, x: f32, vx: f32, jump_on: u32, turning: bool) -> (f32, f32) {
    let (mut x, mut speed, way) = (x, vx.abs(), vx.signum());
    for offset in 1..=jump_on + kit.jump_squat {
        if offset >= 2 {
            let extra = if turning && offset == 2 { kit.turn_brake } else { 0.0 };
            speed = (speed - kit.ground_brake - extra).max(0.0);
        }
        x += way * speed;
    }
    (x, way * speed * kit.jump_keeps)
}

/// Where a partner standing at `x` is on the last frame of its jump squat, and the speed it takes into the air, after full stick along
/// `way` for `run` frames with the jump straight after. `back` is a dash the other way, which turns it around. `hold` keeps the stick on
/// through the jump.
///
/// Frame t counts from the first stick input being published, and the jump is published on t = run. Switch, 13.0.5, Zelda:
/// - a dash shows on t = 2 at 1.958, moves from t = 3, and keeps that speed through t = 7. Then it falls 0.116 a frame, to 1.43 while the
///   stick is held;
/// - a dash back is the same from two frames later, and has its new facing from t = 2;
/// - in the jump squat (t = run + 2 to run + 4) its first frame keeps moving as the dash does, and each later one loses 0.116. With the stick
///   let go the first frame loses that too, unless the dash is still at its full speed, and only a held stick keeps the 1.43 floor;
/// - it leaves the ground with 0.7 of its speed, capped at 1.092. With the stick held, at 1.092.
pub fn run_takeoff(kit: &Kit, x: f32, way: f32, run: u32, back: bool, hold: bool) -> (f32, f32) {
    let lag = if back { kit.turn_dash_lag as i64 } else { 0 };
    let (first_squat, last_squat) = (run as i64 + 2, run as i64 + 1 + kit.jump_squat as i64);
    let (mut x, mut speed) = (x, 0.0f32);
    for t in 0..=last_squat {
        let dash = t - lag;
        if dash < 2 {
            continue;
        }
        if dash == 2 {
            speed = kit.dash_speed;
            continue;
        }
        let held = t <= run as i64 + 1 || (hold && t == first_squat);
        speed = if t > first_squat {
            (speed - kit.ground_brake).max(0.0)
        } else if dash <= 2 + kit.dash_holds as i64 {
            speed
        } else if held {
            (speed - kit.ground_brake).max(kit.run_speed)
        } else {
            (speed - kit.ground_brake).max(0.0)
        };
        x += way * speed;
    }
    let takes = if hold { kit.drift.max } else { (speed * kit.jump_keeps).min(kit.drift.max) };
    (x, way * takes)
}

/// How far a hitbox is from the target's capsule: negative when they overlap.
fn gap(hx: f32, hy: f32, radius: f32, tx: f32, ty: f32, hurt: &Hurt) -> f32 {
    let nearest = hy.clamp(ty + hurt.low, ty + hurt.high);
    let (dx, dy) = (hx - tx, hy - nearest);
    (dx * dx + dy * dy).sqrt() - (radius + hurt.radius)
}

/// A circle around a whole shape: its centre and radius, relative to the fighter's position.
type Bound = (f32, f32, f32);

fn bound(shape: &[Capsule]) -> Bound {
    let (mut lo_x, mut lo_y, mut hi_x, mut hi_y, mut r) = (f32::MAX, f32::MAX, f32::MIN, f32::MIN, 0f32);
    for c in shape {
        lo_x = lo_x.min(c.ax).min(c.bx);
        hi_x = hi_x.max(c.ax).max(c.bx);
        lo_y = lo_y.min(c.ay).min(c.by);
        hi_y = hi_y.max(c.ay).max(c.by);
        r = r.max(c.r);
    }
    ((lo_x + hi_x) / 2.0, (lo_y + hi_y) / 2.0, ((hi_x - lo_x).powi(2) + (hi_y - lo_y).powi(2)).sqrt() / 2.0 + r)
}

/// How far a hitbox is from the nearest of the target's real hurtboxes (each grown by `grow`): negative when they overlap.
fn gap_shape(hx: f32, hy: f32, radius: f32, tx: f32, ty: f32, shape: &[Capsule], grow: f32, around: Option<Bound>) -> f32 {
    let (px, py) = (hx - tx, hy - ty);
    // The circle around the whole shape first: most boxes checked are nowhere near.
    if let Some((cx, cy, r)) = around {
        let far = ((px - cx).powi(2) + (py - cy).powi(2)).sqrt() - (radius + r + grow);
        if far > 0.0 {
            return far;
        }
    }
    shape
        .iter()
        .map(|c| {
            let (sx, sy) = (c.bx - c.ax, c.by - c.ay);
            let len = sx * sx + sy * sy;
            let t = if len > 0.0 { (((px - c.ax) * sx + (py - c.ay) * sy) / len).clamp(0.0, 1.0) } else { 0.0 };
            let (dx, dy) = (px - (c.ax + t * sx), py - (c.ay + t * sy));
            (dx * dx + dy * dy).sqrt() - (radius + c.r + grow)
        })
        .fold(f32::MAX, f32::min)
}

impl Target<'_> {
    /// How far a hitbox is from the target on frame `ti` of its path: from its real hurtboxes when known. `bounds` are their
    /// shapes' circles, frame by frame.
    fn gap(&self, ti: usize, hx: f32, hy: f32, radius: f32, bounds: &[Option<Bound>]) -> f32 {
        let (tx, ty) = self.path[ti];
        match self.shapes.get(ti) {
            Some(Some(shape)) => gap_shape(hx, hy, radius, tx, ty, shape, self.grow, bounds.get(ti).copied().flatten()),
            _ => gap(hx, hy, radius, tx, ty, &self.hurt),
        }
    }
}

#[derive(Clone, Copy, PartialEq)]
enum Hit {
    Good,
    WrongHitbox,
    WrongWay,
}

struct Trial {
    hit: Option<(u32, u32, f32, Hit)>, // offset, attack frame, margin, kind
    closest: f32,
    window_on: u32,
}

/// The kit's boxes grouped by attack frame (`frames[k]` for frame k), how far from the partner any of them reaches, and the
/// hop's heights for attacks that cut its rise short.
struct Boxes {
    frames: Vec<Vec<Hitbox>>,
    reach: f32,
    cut_hops: Vec<(u32, Vec<f32>)>,
}

impl Boxes {
    fn new(kit: &Kit) -> Boxes {
        let last = kit.boxes.iter().map(|b| b.frame).max().unwrap_or(0) as usize;
        let mut frames = vec![Vec::new(); last + 1];
        for b in kit.boxes {
            frames[b.frame as usize].push(*b);
        }
        let reach = kit.boxes.iter().map(|b| (b.forward * b.forward + b.up * b.up).sqrt() + b.radius).fold(0.0, f32::max);
        let cut_hops = kit
            .cut_rise
            .iter()
            .map(|&(a, v)| {
                let mut hop = kit.hop.to_vec();
                let mut rise = v;
                for n in a as usize + 1..=hop.len() {
                    hop[n - 1] = hop[n - 2] + rise;
                    rise = (rise - kit.gravity).max(-kit.fall_cap);
                }
                (a, hop)
            })
            .collect();
        Boxes { frames, reach, cut_hops }
    }

    /// The hop's height on each airborne frame with an attack showing on airborne frame `attack_on`.
    fn hop<'a>(&'a self, kit: &'a Kit, attack_on: u32) -> &'a [f32] {
        self.cut_hops.iter().find(|(a, _)| *a == attack_on).map_or(kit.hop, |(_, hop)| hop.as_slice())
    }
}

/// One attack starting on airborne frame `attack_on`, with the partner on `path` (airborne frame `path_from` first, on
/// offset `path_offset`).
fn try_attack(kit: &Kit, boxes: &Boxes, lr: f32, path: &[(f32, f32)], path_from: u32, path_offset: u32, attack_on: u32,
              target: &Target, bounds: &[Option<Bound>]) -> Trial {
    let (lands, hurt) = (target.lands, &target.hurt);
    let mut closest = f32::MAX;
    let mut window_on = u32::MAX;
    // The path has the uncut hop's heights: an early attack changes them.
    let hop = boxes.hop(kit, attack_on);
    let at = |n: u32| {
        let (x, y) = path[(n - path_from) as usize];
        (x, y - kit.hop[n as usize - 1] + hop[n as usize - 1])
    };
    for k in 1..boxes.frames.len() as u32 {
        let on_frame = &boxes.frames[k as usize];
        let n = attack_on + k - 1;
        if n > kit.hop.len() as u32 {
            break;
        }
        let offset = path_offset + (n - path_from);
        let ti = offset as usize - 1;
        let landed = |ti: usize| lands.map_or(false, |l| ti + LAND_MARGIN >= l);
        if ti < target.path.len() && !landed(ti) && !on_frame.is_empty() {
            // Too far for any box: skip checking each (most of the search).
            let ((px, py), (tx, ty)) = (at(n), target.path[ti]);
            // Known hurtboxes may reach further than the guess: check against the larger of it and the envelope.
            let wide = Hurt {
                low: hurt.low.min(HURT_ENVELOPE.low),
                high: hurt.high.max(HURT_ENVELOPE.high),
                radius: hurt.radius.max(HURT_ENVELOPE.radius) + target.grow.max(0.0),
            };
            let far = gap(px, py, boxes.reach, tx, ty, &wide);
            if far > 0.0 {
                window_on = window_on.min(offset);
                closest = closest.min(far);
                continue;
            }
        }
        let mut any = false;
        // The lowest-id box meeting the target, and how far the stronger boxes stay clear.
        let mut first: Option<(&Hitbox, f32, f32, usize)> = None; // the box, gap, how far the target is ahead of it, index
        let mut unwanted_gap = f32::MAX;
        for b in on_frame.iter() {
            any = true;
            window_on = window_on.min(offset);
            let ti = offset as usize - 1;
            if ti >= target.path.len() || landed(ti) {
                continue;
            }
            let (px, py) = at(n);
            let (tx, _) = target.path[ti];
            let hx = px + lr * b.forward;
            let g = target.gap(ti, hx, py + b.up, b.radius, bounds);
            let wanted = b.damage < kit.wanted_below;
            if !wanted {
                unwanted_gap = unwanted_gap.min(g);
            }
            closest = closest.min(g);
            if g <= 0.0 && first.map_or(true, |f| b.id < f.0.id) {
                first = Some((b, g, (tx - hx) * lr, ti));
            }
        }
        if !any {
            continue;
        }
        if let Some((b, g, ahead, ti)) = first {
            let stun_left = target.stun.get(ti).copied().unwrap_or(0.0);
            let weakest = on_frame
                .iter()
                .filter(|w| w.damage < kit.wanted_below)
                .map(|w| hitstun(w, target.percent, target.weight))
                .fold(hitstun(b, target.percent, target.weight), f32::min);
            let keeps_launch = !target.stun.is_empty() && weakest < stun_left + STUN_MARGIN;
            let (kind, margin) = if b.damage >= kit.wanted_below {
                (Hit::WrongHitbox, -unwanted_gap)
            } else if ahead <= 0.0 || keeps_launch {
                (Hit::WrongWay, ahead.min(0.0))
            } else {
                (Hit::Good, (-g).min(ahead).min(unwanted_gap))
            };
            return Trial { hit: Some((offset, k, margin, kind)), closest, window_on };
        }
    }
    Trial { hit: None, closest, window_on }
}

/// Plans the return. `earliest` is the first offset an input may be applied on (the reaction rule). `lr` is the partner's
/// facing.
pub fn plan(kit: &Kit, partner: Partner, lr: f32, target: &Target, earliest: u32) -> Option<Planned> {
    let lands = target.lands;
    let boxes = Boxes::new(kit);
    let bounds: Vec<Option<Bound>> = target.shapes.iter().map(|s| s.as_deref().map(bound)).collect();
    let earliest = earliest.max(1);
    let last_attack = kit.hop.len() as u32;
    let mut best: Option<(Plan, bool)> = None; // (plan, robust and deep)
    let mut closest: Option<(Plan, f32)> = None;
    let (mut wrong_box, mut wrong_way) = (false, false);
    let mut earliest_window = u32::MAX;
    // The attempt whose attack comes soonest: what's tried when the target lands before any attack could be measured.
    let mut soonest: Option<Plan> = None;
    let mut path = Vec::with_capacity(kit.hop.len());
    let (jumps, from, x, vx, base_y, attack_from, before, stick_from) = match partner {
        Partner::Standing { x, y } => (earliest..=earliest + MAX_WAIT, 1, x, 0.0, y, 1, 0, STICK_FROM),
        Partner::Moving { x, y, vx, .. } => (earliest..=earliest + MAX_WAIT, 1, x, vx, y, 1, 0, STICK_FROM),
        Partner::Airborne { x, vx, airborne, base_y, stick_now, attacking_since } => {
            if attacking_since.is_some() || airborne + 1 >= last_attack {
                return None; // committed: nothing left to choose
            }
            // The next frame moves with the stick already applied; an input applied on `earliest` shows a frame later.
            let next = airborne + 1;
            (0..=0, next, x, vx, base_y, airborne + 1 + earliest, stick_now, (next + 1).max(STICK_FROM))
        }
    };
    let first_hit_frame = kit.boxes.iter().map(|b| b.frame).min().unwrap_or(1);
    // The last offset the target can be hit on: the frame before it lands, or the end of its predicted flight.
    let horizon = lands.unwrap_or(target.path.len()) as u32;
    // A run comes after every jump from where it is, so one is only planned when those can't reach. Dashing the other way needs no turn first.
    let (may_run, back, run_from, run_room) = match partner {
        Partner::Moving { vx, turning, run_room, .. } => {
            (run_room > 0.0 && vx.abs() < STANDING_SPEED, turning, if turning { 1 } else { earliest }, run_room)
        }
        _ => (false, false, 0, 0.0),
    };
    let from_here = jumps.map(|jump_on| (jump_on, 0));
    let running = (1..=MAX_RUN).map(|run| (run_from + run, run));
    for pass in 0..2 {
    if pass == 1 && (best.is_some() || !may_run) {
        break;
    }
    let tries: Vec<(u32, u32)> = if pass == 0 { from_here.clone().collect() } else { running.clone().collect() };
    for (jump_on, run) in tries {
        // Offset of the first airborne frame on the path.
        let path_offset = if jump_on == 0 { 1 } else { jump_on + kit.jump_squat + 1 };
        // Offset of the first active frame of an attack starting on airborne frame `a`.
        let first_box_on = |a: u32| path_offset + (a + first_hit_frame - 1) - from;
        if first_box_on(attack_from.max(from).max(kit.first_attack)) > horizon && earliest_window != u32::MAX {
            break; // this jump and every later one can only attack after the target has landed
        }
        // A later jump can't hit sooner than its attack's first active frame: once a robust, deep plan hits by then, stop
        // looking.
        if jump_on > 0 {
            if let Some((b, true)) = best {
                if b.hit_on <= path_offset - 1 + first_hit_frame {
                    break;
                }
            }
        }
        // From the ground, the arc starts wherever the walk has carried it by the time it leaves.
        let (arc_x, arc_vx) = match partner {
            Partner::Moving { turning, .. } => takeoff(kit, x, vx, jump_on, turning),
            _ => (x, vx),
        };
        for &stick in STICKS.iter() {
            // With the stick held along the run through the jump, it leaves the ground faster and steers from the first frame.
            let hold = run > 0 && stick as f32 == lr;
            let (arc_x, arc_vx) = if run > 0 { run_takeoff(kit, x, lr, run, back, hold) } else { (arc_x, arc_vx) };
            if run > 0 && (arc_x - x).abs() > run_room {
                continue;
            }
            let (before, stick_from) = if hold { (stick, 1) } else { (before, stick_from) };
            arc(kit, arc_x, arc_vx, from, base_y, before, stick, stick_from, &mut path);
            for attack_on in attack_from.max(from).max(kit.first_attack)..=last_attack {
                if first_box_on(attack_on) > horizon && earliest_window != u32::MAX {
                    break; // this attack and every later one come out after the target has landed
                }
                let t = try_attack(kit, &boxes, lr, &path, from, path_offset, attack_on, target, &bounds);
                let candidate =
                    |hit_on, hit_frame, margin| Plan { jump_on, run, stick, attack_on, hit_on, hit_frame, margin, robust: false, deep: false };
                if t.window_on < earliest_window {
                    earliest_window = t.window_on;
                    soonest = Some(candidate(t.window_on, 0, f32::NEG_INFINITY));
                }
                match t.hit {
                    Some((hit_on, hit_frame, margin, Hit::Good)) => {
                        // Good with both other hurtboxes first, then with the envelope, then with the core; then the most
                        // margin up to WANTED_MARGIN, then the soonest hit, then the most margin.
                        let rank = |q: &Plan| {
                            (2 - q.robust as u8 - q.deep as u8, !q.robust as u8, -q.margin.min(WANTED_MARGIN), q.hit_on, -q.margin)
                        };
                        let beats = |q: &Plan| match best {
                            None => true,
                            Some((b, _)) => rank(q).partial_cmp(&rank(&b)) == Some(core::cmp::Ordering::Less),
                        };
                        let good_with = |hurt: Hurt, grow: f32| {
                            let t = try_attack(kit, &boxes, lr, &path, from, path_offset, attack_on, &Target { hurt, grow, ..*target }, &bounds);
                            matches!(t.hit, Some((_, _, _, Hit::Good)))
                        };
                        let p = candidate(hit_on, hit_frame, margin);
                        // Each check costs another trial: only for a plan that could still win with it.
                        let robust = beats(&Plan { robust: true, deep: true, ..p }) && good_with(HURT_ENVELOPE, SHAPE_SLACK);
                        let deep = beats(&Plan { robust, deep: true, ..p }) && good_with(HURT_CORE, -SHAPE_SLACK);
                        let p = Plan { robust, deep, ..p };
                        if beats(&p) {
                            best = Some((p, robust && deep));
                        }
                    }
                    Some((_, _, _, Hit::WrongHitbox)) => wrong_box = true,
                    Some((_, _, _, Hit::WrongWay)) => wrong_way = true,
                    None => {
                        if closest.map_or(true, |(_, g)| t.closest < g) && t.closest < f32::MAX {
                            closest = Some((candidate(t.window_on, 0, -t.closest), t.closest));
                        }
                    }
                }
            }
        }
    }
    }
    if let Some((plan, _)) = best {
        return Some(Planned { plan, miss: None });
    }
    if let Some(l) = lands {
        if earliest_window as usize > l {
            let plan = soonest?;
            return Some(Planned { plan, miss: Some(Miss::TooLate(earliest_window - l as u32)) });
        }
    }
    let (plan, by) = closest.or(soonest.map(|p| (p, f32::INFINITY)))?;
    let miss = if wrong_way {
        Miss::WrongWay
    } else if wrong_box {
        Miss::WrongHitbox
    } else {
        Miss::OutOfReach(by)
    };
    Some(Planned { plan, miss: Some(miss) })
}

/// A fighter's vertical speed on the next frame of free fall. At or past the cap it's fast falling, or at its fall speed, and
/// keeps that speed.
pub fn fall_step(vy: f32, gravity: f32, fall_cap: f32) -> f32 {
    if vy <= -fall_cap {
        vy
    } else {
        (vy - gravity).max(-fall_cap)
    }
}

/// Where a partner already in the air goes on each airborne frame from `from`, holding `stick` (for the mod to steer by and
/// tests to check).
pub fn path(kit: &Kit, x: f32, vx: f32, from: u32, base_y: f32, stick: i8) -> Vec<(f32, f32)> {
    let mut out = Vec::new();
    arc(kit, x, vx, from, base_y, stick, stick, from, &mut out);
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::zelda::*;

    fn kit() -> Kit<'static> {
        ZELDA_KIT
    }

    #[test]
    fn an_early_attack_cuts_the_rise_as_on_the_switch() {
        // Zelda on 13.0.5 with her forward air showing on airborne frame 2, then 3: heights on airborne frames 3 to 7.
        let zelda = kit();
        let boxes = Boxes::new(&zelda);
        for (a, logged) in [(2, [12.66, 14.26, 15.79, 17.25, 18.64]), (3, [14.74, 16.25, 17.69, 19.06, 20.36])] {
            let hop = boxes.hop(&zelda, a);
            for (i, y) in logged.iter().enumerate() {
                assert!((hop[2 + i] - y).abs() < 0.03, "attack on {a}, airborne {}: {} against {y}", 3 + i, hop[2 + i]);
            }
        }
        assert_eq!(boxes.hop(&zelda, 4), &ZELDA_FULL_HOP[..]);
    }

    fn at(path: &[(f32, f32)], lands: Option<usize>) -> Target<'_> {
        Target { path, lands, stun: &[], percent: 40.0, weight: 98.0, shapes: &[], hurt: DEFAULT_HURT, grow: 0.0 }
    }

    #[test]
    fn real_hurtboxes_are_used_where_known() {
        // A target 14 in front at the height of airborne frame 13. The guess has it hittable; the real hurtbox is one small
        // capsule far above its position, out of reach.
        let path = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let guessed = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&path, None), 1).unwrap();
        assert!(guessed.miss.is_none(), "{guessed:?}");
        let far = Capsule { ax: 0.0, ay: 60.0, bx: 0.0, by: 61.0, r: 0.5 };
        let shapes = vec![Some(vec![far]); 80];
        let known = Target { shapes: &shapes, ..at(&path, None) };
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &known, 1).unwrap();
        assert!(matches!(p.miss, Some(Miss::OutOfReach(_))), "{p:?}");
    }

    #[test]
    fn the_distance_to_a_capsule_is_to_its_nearest_point() {
        let c = Capsule { ax: 0.0, ay: 0.0, bx: 0.0, by: 10.0, r: 1.0 };
        for around in [None, Some(bound(&[c]))] {
            assert!((gap_shape(3.0, 5.0, 1.0, 0.0, 0.0, &[c], 0.0, around) - 1.0).abs() < 1e-5);
            assert!((gap_shape(0.0, 13.0, 1.0, 0.0, 0.0, &[c], 0.0, around) - 1.0).abs() < 1e-5);
            assert!((gap_shape(3.0, 5.0, 1.0, 0.0, 0.0, &[c], 0.5, around) - 0.5).abs() < 1e-5);
        }
        // Far away, the circle answers: never more than the true distance.
        assert!(gap_shape(40.0, 5.0, 1.0, 0.0, 0.0, &[c], 0.0, Some(bound(&[c]))) <= gap_shape(40.0, 5.0, 1.0, 0.0, 0.0, &[c], 0.0, None));
    }

    #[test]
    fn hitstun_matches_the_switch() {
        // Mario (weight 98) at 48.4% hit by box 1 for 4.2% launched at 1.123 a frame, kb about 37.4: hitstun about 15.
        // Box 3 at 48.4% kept a launch with 20.95 frames left.
        let b1 = ZELDA_FAIR.iter().find(|b| b.id == 1).unwrap();
        let b3 = ZELDA_FAIR.iter().find(|b| b.id == 3).unwrap();
        assert!((hitstun(b1, 48.4, 98.0) - 15.0).abs() < 0.5, "{}", hitstun(b1, 48.4, 98.0));
        assert!(hitstun(b3, 48.4, 98.0) < 20.95);
    }

    #[test]
    fn a_hit_that_gives_less_hitstun_than_is_left_goes_the_wrong_way() {
        let path = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let stun = vec![40.0; 80];
        let target = Target { stun: &stun, ..at(&path, None) };
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &target, 1).unwrap();
        assert!(matches!(p.miss, Some(Miss::WrongWay)), "{p:?}");
    }

    #[test]
    fn a_walking_start_takes_off_as_on_the_switch() {
        // Zelda walking left at 0.909 from 44.528, the jump published now. Switch, 13.0.5.
        let zelda = kit();
        let (x, vx) = takeoff(&zelda, 44.528, -0.9093, 1, false);
        assert!((x - 41.583).abs() < 0.01, "{x}");
        let first = arc_first(&zelda, x, vx);
        assert!((first - -0.3875).abs() < 0.002, "{first}");
        // A frame's wait first.
        let (x, vx) = takeoff(&zelda, 44.528, -0.9093, 2, false);
        assert!((x - 41.137).abs() < 0.01, "{x}");
        assert!((arc_first(&zelda, x, vx) - -0.3063).abs() < 0.002);
        // A slow walk has stopped by the time it leaves.
        let (x, vx) = takeoff(&zelda, 0.0, -0.2879, 1, false);
        assert!((x - -0.5157).abs() < 0.01, "{x}");
        assert_eq!(vx.abs(), 0.0);
    }

    #[test]
    fn turning_around_from_a_walk_takes_off_as_on_the_switch() {
        // Walking left at 0.909 from 44.528: the stick back for two frames, the jump published the frame after. Switch, 13.0.5.
        let zelda = kit();
        let (x, vx) = takeoff(&zelda, 44.528, -0.9093, 3, true);
        assert!((x - 41.248).abs() < 0.01, "{x}");
        let first = arc_first(&zelda, x, vx);
        assert!((first - -0.1634).abs() < 0.002, "{first}");
    }

    #[test]
    fn turning_around_waits_for_the_turn() {
        // Facing right with the target to the left: planned facing left, the jump can't be applied before offset 3.
        let target = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let p = plan(&kit(), Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: true, run_room: 0.0 }, -1.0, &at(&target, None), 3).unwrap();
        assert!(p.miss.is_none(), "{p:?}");
        assert!(p.plan.jump_on >= 3, "{p:?}");
    }

    fn arc_first(kit: &Kit, x: f32, vx: f32) -> f32 {
        let mut out = Vec::new();
        arc(kit, x, vx, 1, 0.0, 0, 0, STICK_FROM, &mut out);
        out[0].0 - x
    }

    #[test]
    fn standing_still_and_moving_at_no_speed_plan_alike() {
        let target = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let a = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, None), 1).unwrap();
        let b = plan(&kit(), Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: false, run_room: 0.0 }, -1.0, &at(&target, None), 1).unwrap();
        assert_eq!(a, b);
    }

    #[test]
    fn a_walking_start_finds_a_good_hit() {
        let target = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let moving = plan(&kit(), Partner::Moving { x: 0.0, y: 0.0, vx: -0.9, turning: false, run_room: 0.0 }, -1.0, &at(&target, None), 1).unwrap();
        assert!(moving.miss.is_none(), "{moving:?}");
    }

    #[test]
    fn a_run_takes_off_as_on_the_switch() {
        // Zelda from 70 facing left, full stick for this many frames, then the jump. Distance covered by the last squat frame. Switch, 13.0.5.
        let zelda = kit();
        for (run, released, held) in [(1, 5.526, 5.526), (5, 13.358, 13.358), (6, 14.968, 14.968), (8, 17.840, 17.840), (10, 20.248, 20.404),
                                      (12, 22.916, 23.264), (15, 27.206, 27.554), (20, 34.356, 34.704), (25, 41.506, 41.854)] {
            let (x, _) = run_takeoff(&zelda, 70.0, -1.0, run, false, false);
            assert!((70.0 - x - released).abs() < 0.01, "run {run}: {} against {released}", 70.0 - x);
            let (x, _) = run_takeoff(&zelda, 70.0, -1.0, run, false, true);
            assert!((70.0 - x - held).abs() < 0.01, "run {run} held: {} against {held}", 70.0 - x);
        }
        // Speed on the first airborne frame.
        for (run, speed) in [(1, 1.086), (5, 1.086), (8, 0.959), (10, 0.796), (15, 0.7514), (25, 0.7514)] {
            let (x, vx) = run_takeoff(&zelda, 70.0, -1.0, run, false, false);
            let first = arc_first(&zelda, x, vx);
            assert!((first + speed).abs() < 0.002, "run {run}: {first} against {speed}");
        }
        // With the stick held it leaves at full air speed.
        assert_eq!(run_takeoff(&zelda, 70.0, -1.0, 15, false, true).1, -zelda.drift.max);
    }

    #[test]
    fn a_dash_back_takes_off_as_on_the_switch() {
        // The same from 70, the stick the other way: she turns around as she dashes. Switch, 13.0.5.
        let zelda = kit();
        for (run, released) in [(4, 7.484), (6, 11.400), (8, 14.968), (10, 17.840), (15, 24.346)] {
            let (x, _) = run_takeoff(&zelda, 70.0, 1.0, run, true, false);
            assert!((x - 70.0 - released).abs() < 0.01, "run {run}: {} against {released}", x - 70.0);
        }
        let (x, _) = run_takeoff(&zelda, 70.0, 1.0, 15, true, true);
        assert!((x - 70.0 - 24.694).abs() < 0.01, "{x}");
        let (x, vx) = run_takeoff(&zelda, 70.0, 1.0, 15, true, false);
        assert!((arc_first(&zelda, x, vx) - 0.7514).abs() < 0.002);
    }

    #[test]
    fn it_runs_only_when_jumping_from_where_it_is_cannot_reach() {
        // Within reach of a jump: no run.
        let near = vec![(-14.0, ZELDA_FULL_HOP[12] - 6.0); 80];
        let standing = Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: false, run_room: f32::MAX };
        let p = plan(&kit(), standing, -1.0, &at(&near, None), 1).unwrap();
        assert!(p.miss.is_none() && p.plan.run == 0, "{p:?}");
        // Well beyond it, with time to get there.
        let far = vec![(-55.0, 20.0); 40];
        let p = plan(&kit(), standing, -1.0, &at(&far, None), 1).unwrap();
        assert!(p.miss.is_none(), "{p:?}");
        assert!(p.plan.run > 0 && p.plan.jump_on == 1 + p.plan.run, "{p:?}");
    }

    #[test]
    fn a_partner_that_cannot_dash_does_not_run() {
        let far = vec![(-55.0, 20.0); 40];
        let partner = Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: false, run_room: 0.0 };
        let p = plan(&kit(), partner, -1.0, &at(&far, None), 1).unwrap();
        assert!(p.miss.is_some() && p.plan.run == 0, "{p:?}");
        // Nor does one planned from a Whole Drill's standing start.
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&far, None), 1).unwrap();
        assert!(p.miss.is_some() && p.plan.run == 0, "{p:?}");
    }

    #[test]
    fn it_stops_short_of_a_fighter_in_the_way() {
        let far = vec![(-55.0, 20.0); 40];
        let open = plan(&kit(), Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: false, run_room: f32::MAX }, -1.0, &at(&far, None), 1).unwrap();
        let (x, _) = run_takeoff(&kit(), 0.0, -1.0, open.plan.run, false, open.plan.stick == -1);
        assert!(open.miss.is_none() && x < -5.0, "{open:?}");
        // With less room than that run needs, it can't get there.
        let partner = Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: false, run_room: x.abs() - 2.0 };
        let p = plan(&kit(), partner, -1.0, &at(&far, None), 1).unwrap();
        if p.miss.is_none() {
            assert!(run_takeoff(&kit(), 0.0, -1.0, p.plan.run, false, p.plan.stick == -1).0.abs() <= x.abs() - 2.0, "{p:?}");
        }
    }

    #[test]
    fn a_dash_back_needs_no_turn_first() {
        // Facing away and needing to face left: the run starts on the first frame, though a plain jump would have to wait for the turn.
        let far = vec![(-55.0, 20.0); 40];
        let partner = Partner::Moving { x: 0.0, y: 0.0, vx: 0.0, turning: true, run_room: f32::MAX };
        let p = plan(&kit(), partner, -1.0, &at(&far, None), 3).unwrap();
        assert!(p.miss.is_none(), "{p:?}");
        assert_eq!(p.plan.jump_on, 1 + p.plan.run, "{p:?}");
    }

    #[test]
    fn free_fall_matches_the_logged_hop() {
        // From airborne frame 6 on, her hop is plain free fall: gravity 0.071 a frame, capped at 1.35.
        let mut vy = ZELDA_FULL_HOP[5] - ZELDA_FULL_HOP[4];
        let mut y = ZELDA_FULL_HOP[5];
        for (n, logged) in ZELDA_FULL_HOP.iter().enumerate().skip(6) {
            vy = fall_step(vy, 0.071, 1.35);
            y += vy;
            assert!((y - logged).abs() < 0.04, "airborne {}: {y} against {logged}", n + 1);
        }
        // Fast falling keeps its speed.
        assert_eq!(fall_step(-2.2, 0.071, 1.35), -2.2);
    }

    #[test]
    fn a_partner_already_falling_plans_from_its_own_fall() {
        // Falling from 30 up, with room for 40 frames: a target ahead of her and a bit below is reachable.
        let mut hop = vec![0.0f32];
        let (mut vy, mut y) = (-0.2f32, 0.0f32);
        for _ in 0..40 {
            vy = fall_step(vy, 0.071, 1.35);
            y += vy;
            hop.push(y);
        }
        let zelda = Kit { hop: &hop, cut_rise: &[], first_attack: 1, ..kit() };
        let partner = Partner::Airborne { x: 0.0, vx: 0.0, airborne: 1, base_y: 30.0, stick_now: 0, attacking_since: None };
        let target = vec![(-14.0, 20.0); 80];
        let p = plan(&zelda, partner, -1.0, &at(&target, None), 1).unwrap();
        assert!(p.miss.is_none(), "{p:?}");
        assert_eq!(p.plan.jump_on, 0);
        assert!(p.plan.attack_on >= 3, "an attack can't show before the frame after next: {p:?}");
    }

    #[test]
    fn full_drift_matches_the_logged_hop() {
        // Logged: speed 0.065, 0.13, ... from the first drifting frame, capped at 1.092 from the 17th.
        let p = path(&kit(), 0.0, 0.0, 1, 0.0, 1);
        assert!((p[0].0 - 0.065).abs() < 1e-4);
        assert!((p[1].0 - (0.065 + 0.13)).abs() < 1e-4);
        assert!((p[20].0 - p[19].0 - 1.092).abs() < 1e-4);
        assert!((p[23].1 - 31.55).abs() < 0.01, "apex {}", p[23].1);
    }

    #[test]
    fn a_target_hanging_where_the_late_hit_goes_is_hit_by_it() {
        // Standing at 0 facing left; the target hangs well in front at the height of airborne frame 13, low enough that the
        // late boxes reach it on her way up, from behind it.
        let n = 13usize;
        let target = vec![(-14.0, ZELDA_FULL_HOP[n - 1] - 6.0); 80];
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, None), 1).unwrap();
        assert!(p.miss.is_none(), "{p:?}");
        assert!(p.plan.hit_frame >= 6 && p.plan.margin > 0.0, "{p:?}");
    }

    #[test]
    fn a_target_right_on_top_of_her_would_go_the_wrong_way() {
        // Hanging just behind her middle, with no drift to get in front of it: every box meeting it has its centre ahead
        // of the target.
        let still = Kit { drift: Drift { accel: 0.0, max: 0.0, brake: 0.0 }, ..kit() };
        let target = vec![(0.5, 20.0); 80];
        let p = plan(&still, Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, None), 1).unwrap();
        assert!(matches!(p.miss, Some(Miss::WrongWay)), "{p:?}");
    }

    #[test]
    fn the_reaction_rule_holds() {
        let target = vec![(-14.0, 20.0); 120];
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, None), 15).unwrap();
        assert!(p.plan.jump_on >= 15, "{p:?}");
    }

    #[test]
    fn airborne_attacks_wait_for_the_reaction_and_the_frame_already_set() {
        let target = vec![(-14.0, 20.0); 120];
        let partner = Partner::Airborne { x: 0.0, vx: 0.0, airborne: 5, base_y: 0.0, stick_now: 0, attacking_since: None };
        let p = plan(&kit(), partner, -1.0, &at(&target, None), 1).unwrap();
        assert!(p.plan.attack_on >= 7, "{p:?}");
    }

    #[test]
    fn a_target_that_lands_first_is_too_late() {
        let mut target = vec![(-14.0, 3.0); 6];
        target.extend(vec![(-14.0, 0.0); 40]);
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, Some(6)), 1).unwrap();
        assert!(matches!(p.miss, Some(Miss::TooLate(_))), "{p:?}");
    }

    #[test]
    fn a_target_far_above_is_out_of_reach() {
        let target = vec![(-14.0, 120.0); 120];
        let p = plan(&kit(), Partner::Standing { x: 0.0, y: 0.0 }, -1.0, &at(&target, None), 1).unwrap();
        assert!(matches!(p.miss, Some(Miss::OutOfReach(_))), "{p:?}");
    }
}
