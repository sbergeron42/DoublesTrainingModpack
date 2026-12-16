//! Which team colors make an Arena match practice (TAIGA-1-US-199). No game access here, so the host can test it
//! (`rustc --test src/arena_probe/teams.rs`).
//!
//! In a Team Battle Arena each player picks a team color on the ready panel (X on the flag). Two players on the same color
//! asked for practice: a 2v2 against the CPUs. Two players on different colors are an ordinary 1v1 that happens to be in a
//! Team Battle Arena, for example while the lobby waits for more people, and stay a vanilla match.

/// The game's team colors: 0 red, 1 blue, 2 green, 3 yellow (the same four `0x7117ac9d0` counts). -1 is "none yet".
const TEAMS: u32 = 4;

/// Both humans' team when they picked the same one; None (a vanilla match) when they differ or a color isn't set.
pub fn practice_team(a: u32, b: u32) -> Option<u32> {
    (a == b && a < TEAMS).then_some(a)
}

/// The one team both CPUs get: blue, or red when the humans are blue. Never the humans'.
pub fn cpu_team(humans: u32) -> u32 {
    if humans == 1 { 0 } else { 1 }
}

/// The match slots of the two humans, lowest first, from the eight slots' kinds (0 human, 1 CPU, 3 empty): exactly two
/// humans and nobody else; None is a vanilla match. A slot is the player's station number in the room, and the numbers
/// aren't closed up when somebody leaves: after a 4-player Arena the two who stay can be in 0 and 3 (TAIGA-1-US-287; before,
/// only 0 and 1 counted, so such a room never started practice until it was hosted again).
pub fn human_slots(kinds: [u32; 8]) -> Option<[usize; 2]> {
    let mut humans = (0..8).filter(|i| kinds[*i] == 0);
    let pair = [humans.next()?, humans.next()?];
    (humans.next().is_none() && kinds.iter().all(|k| *k == 0 || *k == 3)).then_some(pair)
}

/// The two CPUs' slots: the lowest two the humans aren't in (2 and 3 for humans in 0 and 1).
pub fn cpu_slots(humans: [usize; 2]) -> [usize; 2] {
    let mut free = (0..8).filter(|i| !humans.contains(i));
    [free.next().unwrap_or(2), free.next().unwrap_or(3)]
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn same_color_is_practice() {
        for t in 0..TEAMS {
            assert_eq!(practice_team(t, t), Some(t));
        }
    }
    #[test]
    fn different_colors_stay_vanilla() {
        for a in 0..TEAMS {
            for b in (0..TEAMS).filter(|b| *b != a) {
                assert_eq!(practice_team(a, b), None);
            }
        }
    }
    #[test]
    fn an_unset_color_stays_vanilla() {
        assert_eq!(practice_team(u32::MAX, u32::MAX), None);
        assert_eq!(practice_team(0, u32::MAX), None);
        assert_eq!(practice_team(TEAMS, TEAMS), None);
    }
    #[test]
    fn the_two_humans_in_any_slots() {
        for a in 0..8 {
            for b in a + 1..8 {
                let mut k = [3; 8];
                k[a] = 0; k[b] = 0;
                assert_eq!(human_slots(k), Some([a, b]));
                let c = cpu_slots([a, b]);
                assert!(c[0] < c[1] && c[1] < 4 && !c.contains(&a) && !c.contains(&b), "{a} {b}: {c:?}");
                for other in (0..8).filter(|o| *o != a && *o != b) {
                    for kind in [0, 1, 2] {
                        let mut k = k; k[other] = kind;
                        assert_eq!(human_slots(k), None, "a third player or a CPU");
                    }
                }
            }
        }
        assert_eq!(cpu_slots([0, 1]), [2, 3], "as in v2.0.0");
        assert_eq!(human_slots([0, 3, 3, 3, 3, 3, 3, 3]), None);
        assert_eq!(human_slots([3; 8]), None);
    }
    #[test]
    fn the_cpus_never_join_the_humans() {
        for t in 0..TEAMS {
            assert_ne!(cpu_team(t), t);
            assert!(cpu_team(t) < TEAMS);
        }
    }
}
