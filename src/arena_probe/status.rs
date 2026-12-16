//! Whether the Battle Arena this console is in can start Team Training now, and the first thing missing if not
//! (TAIGA-1-US-286). The one answer for the lobby's line, the character select's CPU panel and the match-start gate
//! (TAIGA-1-US-287), so none of them can say something else. No game access here, so the host can test it, as
//! handshake_logic.rs; `arena_probe::room_status` reads the live values.
//!
//! Only the room: the players' team colors and the match slots are set later, per match, and belong to the match gate.

/// The room as a match would find it now.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Room {
    /// Exactly one other console, both agreed, in a Team Battle Arena. `own_cpu`: 0 = CPU 1, 1 = CPU 2.
    Ready { own_cpu: usize },
    /// libssbu_pia_manager.nro isn't loaded.
    NoManager,
    /// It is, with another API version than the one this mod speaks.
    WrongManager,
    /// It is, but our channel could not be claimed.
    NoChannel,
    /// The Arena's Format isn't Team Battle (or there is no Arena).
    NotTeamBattle,
    /// No other player.
    Alone,
    /// More than one other player; the number of players in the Arena, this one included.
    TooMany(u32),
    /// The other player doesn't run this mod, or runs it without libssbu_pia_manager.nro: silent either way.
    NoMod,
    /// The other player runs this mod in a version that doesn't pair with this one.
    OtherVersion,
    /// The other player's mod pairs with this one, but it's a v2.0.0, which starts Team Training only with the players in the
    /// Arena's first two places, and here other players left (TAIGA-1-US-287). A new Arena or an update on their side fixes it.
    OldSeats,
    /// The other player isn't settled yet: just joined, or not heard for a moment.
    Connecting,
}

/// How far the handshake is with the one other console. Meaningful only with exactly one.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[repr(u8)]
pub enum Link { Connecting = 0, NoMod = 1, OtherVersion = 2 }
impl Link {
    pub fn from_u8(v: u8) -> Link { match v { 1 => Link::NoMod, 2 => Link::OtherVersion, _ => Link::Connecting } }
}

/// The handshake worker's state (`handshake::STATE`), as this decision needs it.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Manager { Starting, Missing, WrongApi, NoChannel, Running }

/// How long a station may stay silent on our channel before it counts as a console without the mod. Two consoles agree
/// 1.1 to 1.3 s after one joins (2026-12-16); a slower one shows the wrong answer only until it's heard.
pub const SETTLE_MS: u64 = 3000;

/// A station's link. `ours`: a hello of our version was ever heard from it. `other`: its last packet with our magic was of
/// another version. `age`: since it was first seen. `ssbu_pia_manager` alone (Online Deluxe) isn't the mod, so the
/// manager's own "modded" flag doesn't count here.
pub fn link(ours: bool, other: bool, age: u64) -> Link {
    if other { Link::OtherVersion }
    else if ours || age < SETTLE_MS { Link::Connecting }
    else { Link::NoMod }
}

/// Whether a v2.0.0 console refuses this room's seats (TAIGA-1-US-287). `members`: the room's stations, one bit each. A match
/// slot is the player's station number, given as the first free one at the join and kept when others leave; a v2.0.0 starts
/// practice only with the players in slots 0 and 1. `any_slots`: the other console's build takes any two.
pub fn old_seats(members: u32, any_slots: bool) -> bool { !any_slots && members & !0b11 != 0 }

/// The room's answer. `others`: the other consoles in the Arena. `own_cpu`: the handshake's, Some only while the one other
/// console is agreed and both mesh indexes are known (any two values: after a kick they need not be 0 and 1). `old_seats`:
/// the two aren't in the Arena's first two places and the other console is a v2.0.0 (`old_seats`, TAIGA-1-US-287).
pub fn decide(manager: Manager, team_battle: bool, others: u32, own_cpu: Option<usize>, old_seats: bool, link: Link) -> Room {
    match manager {
        Manager::Missing => return Room::NoManager,
        Manager::WrongApi => return Room::WrongManager,
        Manager::NoChannel => return Room::NoChannel,
        Manager::Starting | Manager::Running => {}
    }
    if !team_battle { return Room::NotTeamBattle; }
    if manager == Manager::Starting { return Room::Connecting; }
    match (others, own_cpu) {
        (0, _) => Room::Alone,
        (1, Some(_)) if old_seats => Room::OldSeats,
        (1, Some(own_cpu)) => Room::Ready { own_cpu },
        (1, None) => match link {
            Link::Connecting => Room::Connecting,
            Link::NoMod => Room::NoMod,
            Link::OtherVersion => Room::OtherVersion,
        },
        (n, _) => Room::TooMany(n + 1),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    const ALL: [Manager; 5] =
        [Manager::Starting, Manager::Missing, Manager::WrongApi, Manager::NoChannel, Manager::Running];
    #[test]
    fn ready_only_with_everything() {
        for m in ALL { for tb in [false, true] { for n in 0..9 { for own in [None, Some(0), Some(1)] {
            for l in [Link::Connecting, Link::NoMod, Link::OtherVersion] {
                for old in [false, true] {
                    let ready = matches!(decide(m, tb, n, own, old, l), Room::Ready { .. });
                    assert_eq!(ready, m == Manager::Running && tb && n == 1 && own.is_some() && !old, "{m:?} {tb} {n} {own:?} {old} {l:?}");
                }
            }
        } } } }
    }
    #[test]
    fn the_first_thing_missing() {
        let run = |tb, n, own, l| decide(Manager::Running, tb, n, own, false, l);
        assert_eq!(decide(Manager::Missing, false, 0, None, false, Link::Connecting), Room::NoManager);
        assert_eq!(decide(Manager::WrongApi, true, 1, None, false, Link::Connecting), Room::WrongManager);
        assert_eq!(decide(Manager::NoChannel, true, 1, None, false, Link::Connecting), Room::NoChannel);
        assert_eq!(decide(Manager::Starting, true, 1, None, false, Link::Connecting), Room::Connecting);
        assert_eq!(run(false, 1, Some(0), Link::Connecting), Room::NotTeamBattle);
        assert_eq!(run(true, 0, None, Link::NoMod), Room::Alone);
        assert_eq!(run(true, 3, None, Link::NoMod), Room::TooMany(4));
        assert_eq!(run(true, 1, None, Link::NoMod), Room::NoMod);
        assert_eq!(run(true, 1, None, Link::OtherVersion), Room::OtherVersion);
        assert_eq!(decide(Manager::Running, true, 1, Some(0), true, Link::Connecting), Room::OldSeats);
        assert_eq!(decide(Manager::Running, true, 1, None, true, Link::NoMod), Room::NoMod, "no mod comes first");
        assert_eq!(run(true, 1, None, Link::Connecting), Room::Connecting);
        assert_eq!(run(true, 1, Some(1), Link::NoMod), Room::Ready { own_cpu: 1 }, "agreed wins over an old link");
    }
    #[test]
    fn a_v2_0_0_needs_the_first_two_places() {
        assert!(!old_seats(0b0011, false), "host and first guest");
        for members in [0b0101u32, 0b1001, 0b0110, 0b1010, 0b1000_0001] {
            assert!(old_seats(members, false), "{members:b}");
            assert!(!old_seats(members, true), "both builds take any two: {members:b}");
        }
    }
    #[test]
    fn a_silent_station_gets_time_first() {
        assert_eq!(link(false, false, 0), Link::Connecting);
        assert_eq!(link(false, false, SETTLE_MS - 1), Link::Connecting);
        assert_eq!(link(false, false, SETTLE_MS), Link::NoMod);
        assert_eq!(link(true, false, 60_000), Link::Connecting, "it has the mod: a pause, not a missing mod");
        assert_eq!(link(false, true, 0), Link::OtherVersion);
        assert_eq!(link(true, true, 0), Link::OtherVersion);
    }
    #[test]
    fn link_survives_its_byte() {
        for l in [Link::Connecting, Link::NoMod, Link::OtherVersion] { assert_eq!(Link::from_u8(l as u8), l); }
    }
}
