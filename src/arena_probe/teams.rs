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
    fn the_cpus_never_join_the_humans() {
        for t in 0..TEAMS {
            assert_ne!(cpu_team(t), t);
            assert!(cpu_team(t) < TEAMS);
        }
    }
}
