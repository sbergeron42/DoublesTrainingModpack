//! Return hit sequences (TAIGA-1-US-24, story #29): how the exchange moves from hit to hit. No game or menu dependencies; the plugin's
//! `partner::sequence` holds the current hit and reads the menu.

/// What the partner does once the Return Moves page's hits run out and the exchange goes on (the menu's After Last Hit).
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum AfterLastHit {
    /// The exchange ends: what every exchange did before sequences (one return, then Auto Reset, Load State or At The Hit's next pass).
    EndExchange,
    /// It keeps returning with the last hit.
    RepeatLast,
    /// It keeps going with Auto's choices.
    Auto,
    /// Back to Hit 1.
    Loop,
}

/// The hit the next return plays, from 0 (Hit 1), or past the last with After Last Hit on Auto.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Step {
    Hit(u8),
    Auto,
}

/// After a return that `landed` (or not), on hit `step` of a sequence of `len` hits (1 to 5): the next return's hit, or None when the
/// exchange is over (the next one starts at Hit 1).
pub fn advance(step: Step, len: u8, landed: bool, after: AfterLastHit) -> Option<Step> {
    if !landed {
        return None;
    }
    let len = len.max(1);
    match step {
        Step::Auto => Some(Step::Auto),
        Step::Hit(i) if i + 1 < len => Some(Step::Hit(i + 1)),
        Step::Hit(i) => match after {
            AfterLastHit::EndExchange => None,
            AfterLastHit::RepeatLast => Some(Step::Hit(i.min(len - 1))),
            AfterLastHit::Auto => Some(Step::Auto),
            AfterLastHit::Loop => Some(Step::Hit(0)),
        },
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use AfterLastHit::*;

    /// Plays `landed` returns from Hit 1 and lists the hits they were on (1-based, 0 = Auto), and whether the exchange was still on.
    fn play(len: u8, after: AfterLastHit, landed: &[bool]) -> (Vec<u8>, bool) {
        let mut step = Some(Step::Hit(0));
        let mut played = Vec::new();
        for &l in landed {
            let Some(s) = step else { break };
            played.push(match s {
                Step::Hit(i) => i + 1,
                Step::Auto => 0,
            });
            step = advance(s, len, l, after);
        }
        (played, step.is_some())
    }

    #[test]
    fn hit_one_alone_with_end_exchange_is_one_return_per_exchange() {
        // Today's Return Move: the exchange ends after its return, landed or not.
        assert_eq!(play(1, EndExchange, &[true, true]), (vec![1], false));
        assert_eq!(play(1, EndExchange, &[false, true]), (vec![1], false));
    }

    #[test]
    fn a_sequence_plays_in_order_then_after_last_hit_decides() {
        let all = [true; 7];
        assert_eq!(play(4, EndExchange, &all), (vec![1, 2, 3, 4], false));
        assert_eq!(play(3, RepeatLast, &all), (vec![1, 2, 3, 3, 3, 3, 3], true));
        assert_eq!(play(3, Auto, &all), (vec![1, 2, 3, 0, 0, 0, 0], true));
        assert_eq!(play(3, Loop, &all), (vec![1, 2, 3, 1, 2, 3, 1], true));
        // One hit with the others: Repeat Last keeps returning with it, with no reset.
        assert_eq!(play(1, RepeatLast, &[true; 3]), (vec![1, 1, 1], true));
    }

    #[test]
    fn a_miss_ends_the_exchange_at_any_hit() {
        for after in [EndExchange, RepeatLast, Auto, Loop] {
            assert_eq!(play(4, after, &[true, false, true]), (vec![1, 2], false), "{after:?}");
            assert_eq!(play(2, after, &[true, true, false, true]).1, false, "{after:?}");
        }
    }
}
