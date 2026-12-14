//! The two-calculation return (TAIGA-1-US-21, the user's design of 2026-11-26: "one at hit/whenever and then one at when it reads
//! the DI"). The first plan's search used to run on the frame the target's launch was final, all at once: on Switch 1 it took 53 to
//! 147 ms, a freeze of 3 to 9 frames. Now:
//!
//! 1. At the hit, the mod rolls the CPU target's DI (it picks it anyway, at the hitlag's end) and, once the target's hitlag slide shows
//!    (`knockback::slide_end`), predicts the flight it will take (`knockback::hitlag_flight_start`). The search for the first plan
//!    runs on that flight on a worker thread at the lowest priority, so it only uses time the game leaves free.
//! 2. On the frame the plan is due, if the partner and its options are as they were and the real flight is the predicted one
//!    (`same_flight`), each option's stored answer is tried again on the real flight at its own jump frame (`plan::plan_steps_at`), and
//!    the option is picked from those the way the search picks (`decide`). Otherwise the search runs there as before.
//!
//! These are the rules the mod (`returns.rs`) and the replay test (`tests/replay_m2.rs`, `TWO_CALC=1`) both go by.

use crate::plan::{plan_steps_at, Cost, Kit, Partner, Planned, Step, Target, THIN_MARGIN};

/// How far apart, frame for frame, the flight predicted in the hitlag and the real one may be for the answers found on the first to
/// be tried on the second. They matched to 0.0026 in every logged rep (`.lab/dtm/US-21/slide-rule-flights.txt`): more than this
/// means something the hitlag didn't show (another DI, a push), and the search runs again.
pub const SAME_FLIGHT: f32 = 0.05;

/// Frames of the two flights compared: past the planner's longest wait and an aerial's reach.
pub const COMPARE_FRAMES: usize = 90;

/// Whether the flight known in the hitlag is the real one: the same landing frame, and within `SAME_FLIGHT` on every frame compared.
pub fn same_flight(predicted: &[(f32, f32)], predicted_lands: Option<usize>, real: &[(f32, f32)], real_lands: Option<usize>) -> bool {
    if predicted_lands != real_lands {
        return false;
    }
    let n = predicted.len().min(real.len()).min(COMPARE_FRAMES);
    if n == 0 || (predicted.len() < COMPARE_FRAMES && predicted.len() != real.len()) {
        return false;
    }
    predicted[..n].iter().zip(&real[..n]).all(|(p, r)| (p.0 - r.0).abs() <= SAME_FLIGHT && (p.1 - r.1).abs() <= SAME_FLIGHT)
}

/// How an option's answer was made, to try it again: the kit, the partner's start, its facing, the first offset an input could be on,
/// and the steps of the pass that found it.
#[derive(Clone, Copy)]
pub struct Made<'a, 'k> {
    pub kit: &'a Kit<'k>,
    pub from: Partner,
    pub facing: f32,
    pub earliest: u32,
    pub steps: &'a [Step],
}

/// An option's answer from the search on the predicted flight (its best plan, or its closest attempt and why it missed), and how it
/// was made. None: the search didn't reach that option (an earlier one landed well).
pub type Stored<'a, 'k> = Option<(Planned, Made<'a, 'k>)>;

/// What the plan's frame does with the stored answers.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Decision {
    /// Play this option's plan, as tried on the real flight.
    Use(usize, Planned),
    /// No option lands on the real flight either: what the search would have said, without it. The stored closest attempts stand.
    NoPlan,
    /// Search again on the plan's frame, as before.
    Search,
}

/// An answer tried again on the real flight (`target`), as it was made but over its own jump frame only (`plan::plan_steps_at`).
pub fn retry(made: &Made, target: &Target, stored: &Planned, cost: &mut Cost) -> Option<Planned> {
    plan_steps_at(made.kit, made.from, made.facing, target, made.earliest, stored.plan.jump_on, made.steps, cost)
}

/// The decision on the plan's frame, once the flight is the predicted one (`same_flight`). Every option the search on the predicted
/// flight reached has its answer tried again on the real flight (`retry`), and the option is picked from those the way the search
/// picks: with `choice_mode` the best margin that lands well (`THIN_MARGIN`), otherwise the first that lands well; else the first that
/// lands at all. `chosen` is the option the search on the predicted flight played, if one landed.
/// - It landed: play the pick, unless none lands, or only thinly where the stored plan landed well. Then search again: the real
///   flight's plan may be on another jump frame.
/// - None landed: play the pick if one lands now, else there's no plan, as the search would have said, without searching. Those
///   attempts were within a hair of reaching (in the replay they missed by 0.0001 to 0.03 units, the size of the flights' own error
///   against the real one), so trying them again is what can change the answer.
pub fn decide(chosen: Option<usize>, options: &[Stored], target: &Target, choice_mode: bool, cost: &mut Cost) -> Decision {
    let tried: Vec<Option<Planned>> = options
        .iter()
        .map(|o| o.and_then(|(stored, made)| retry(&made, target, &stored, cost)).filter(|p| p.miss.is_none()))
        .collect();
    let margin = |i: usize| tried[i].map_or(f32::MIN, |p| p.plan.margin);
    let well = (0..tried.len()).filter(|&i| margin(i) >= THIN_MARGIN);
    let pick = if choice_mode {
        well.fold(None, |best: Option<usize>, i| if best.map_or(true, |b| margin(i) > margin(b)) { Some(i) } else { best })
    } else {
        well.min()
    };
    let pick = pick.or_else(|| (0..tried.len()).find(|&i| tried[i].is_some()));
    match (chosen, pick) {
        (Some(c), Some(i)) => {
            let stored_well = options.get(c).copied().flatten().map_or(false, |(s, _)| s.miss.is_none() && s.plan.margin >= THIN_MARGIN);
            if stored_well && margin(i) < THIN_MARGIN {
                Decision::Search
            } else {
                Decision::Use(i, tried[i].unwrap())
            }
        }
        (Some(_), None) => Decision::Search,
        (None, Some(i)) => Decision::Use(i, tried[i].unwrap()),
        (None, None) => Decision::NoPlan,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn flights_compare_by_their_landing_and_every_frame() {
        let a: Vec<(f32, f32)> = (0..100).map(|i| (i as f32, 2.0 * i as f32)).collect();
        let mut b = a.clone();
        assert!(same_flight(&a, Some(40), &b, Some(40)));
        assert!(!same_flight(&a, Some(40), &b, Some(41)));
        b[30].1 += 0.04;
        assert!(same_flight(&a, None, &b, None));
        b[30].1 += 0.02;
        assert!(!same_flight(&a, None, &b, None));
        // Past the frames compared, it doesn't matter.
        let mut c = a.clone();
        c[95].0 += 1.0;
        assert!(same_flight(&a, None, &c, None));
        // A short predicted flight must be the whole real one.
        assert!(!same_flight(&a[..10], None, &a, None));
        assert!(same_flight(&a[..10], None, &a[..10], None));
    }
}
