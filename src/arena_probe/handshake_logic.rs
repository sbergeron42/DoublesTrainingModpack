//! The handshake's decision, free of Switch calls so it can be tested on the host:
//! `rustc --edition 2021 --test src/arena_probe/handshake_logic.rs`.
pub const MAGIC: [u8; 4] = *b"DTMH";
/// Bump when Arena practice changes in a way an older peer could not play along with.
/// 2: the hello also carries the console's Arena CPU picks (TAIGA-1-US-183).
/// 3: and the mesh index the sender sees for the receiver; each console's own CPU comes from its own picks (TAIGA-1-US-184).
/// 4: Playtest Build 7 (TAIGA-1-US-188): #79 save states, #80 native rows, #81/#84 CPU picks and panel together; one past
/// every merged branch (3), so a console on any of them never pairs with this build.
/// 5: TAIGA-1-US-189: CPU picks 71..=82 are the DLC fighters (a build of 4 would read them as Same as P1).
pub const PROTOCOL: u8 = 5;
/// A mesh index not known (yet).
pub const NO_INDEX: u8 = 0xff;
pub const FRESH_MS: u64 = 1000;
pub const STABLE_MS: u64 = 1000;

#[derive(Clone, Copy)]
pub struct Peer {
    pub id: i64, pub last_rx: u64, pub peer_heard: bool, pub since: u64, pub pick: [u8; 4], pub pick_since: u64,
    /// The peer's mesh index as our manager reports it, and ours as the peer's reports it (its hello). NO_INDEX unknown.
    pub index: u8, pub my_index: u8,
}

/// Which CPU is this console's own (TAIGA-1-US-184): the console with the lower mesh index picks CPU 1, the other CPU 2.
/// Some(0) = CPU 1, Some(1) = CPU 2; None while either index is unknown, they're equal, or there isn't exactly one peer.
pub fn own_cpu(peers: &[Peer]) -> Option<usize> {
    let [p] = peers else { return None };
    if p.index == NO_INDEX || p.my_index == NO_INDEX || p.index == p.my_index { return None; }
    Some(if p.my_index < p.index { 0 } else { 1 })
}

/// The CPU a station owns, from its mesh index and the other console's (lower = CPU 1); None while either is unknown.
pub fn cpu_of(index: u8, other: u8) -> Option<usize> {
    if index == NO_INDEX || other == NO_INDEX || index == other { return None; }
    Some(if index < other { 0 } else { 1 })
}

/// Whether a console's picks changing from `old` to `new` matter to the merge (`agreed_pick`): only the half of the CPU
/// it owns does; any change while the owner is unknown. Each console writes the merged picks into its menu when it
/// latches (training::arena::adopt_cpu_picks), which changes only the other half; counted as a change, that reset the
/// other console's one-second wait just before its own latch and the two consoles latched different picks (hardware,
/// 2026-12-08, TAIGA-1-US-184).
pub fn owned_change(old: [u8; 4], new: [u8; 4], cpu: Option<usize>) -> bool {
    match cpu {
        Some(c) => old[c * 2..c * 2 + 2] != new[c * 2..c * 2 + 2],
        None => old != new,
    }
}

/// The Arena CPU picks both consoles use: CPU 1 fighter, costume, CPU 2 fighter, costume (fighter 0 = Same as P1).
/// Each console's own CPU (`own_cpu`) from its own picks, the other CPU from the peer's (TAIGA-1-US-184; before, both
/// consoles had to hold the same four bytes, TAIGA-1-US-183). Only when every station is agreed (`evaluate`), there is
/// exactly one peer, heard within FRESH_MS, the ownership is known, and neither side changed its picks for STABLE_MS.
/// Otherwise None: both CPUs as P1 (all zero), the old default, the same on both consoles.
pub fn agreed_pick(own: [u8; 4], own_since: u64, peers: &[Peer], agreed: bool, now: u64) -> Option<[u8; 4]> {
    let (Some(mine), [p]) = (own_cpu(peers), peers) else { return None };
    if !agreed || now.saturating_sub(p.last_rx) > FRESH_MS || now.saturating_sub(p.pick_since.max(own_since)) < STABLE_MS {
        return None;
    }
    Some(if mine == 0 { [own[0], own[1], p.pick[2], p.pick[3]] } else { [p.pick[0], p.pick[1], own[2], own[3]] })
}

/// A hello: magic, protocol, whether we hear the station, our four pick bytes, the station's mesh index as we see it.
pub fn packet(hearing: bool, pick: [u8; 4], your_index: u8) -> [u8; 11] {
    [MAGIC[0], MAGIC[1], MAGIC[2], MAGIC[3], PROTOCOL, hearing as u8, pick[0], pick[1], pick[2], pick[3], your_index]
}

/// Every connected station agreed: modded, in the mesh, heard within FRESH_MS, hearing us, for STABLE_MS.
pub fn evaluate(peers: &[Peer], stations: &[(i64, bool, bool)], now: u64) -> (bool, u32) {
    let mut modded = 0u32;
    let mut mesh = 0u32;
    let mut agreed = 0u32;
    for (id, is_modded, in_mesh) in stations {
        modded += *is_modded as u32;
        mesh += *in_mesh as u32;
        if let Some(p) = peers.iter().find(|p| p.id == *id) {
            if *is_modded && *in_mesh && p.peer_heard && now.saturating_sub(p.last_rx) <= FRESH_MS
                && now.saturating_sub(p.since) >= STABLE_MS {
                agreed += 1;
            }
        }
    }
    let n = stations.len() as u32;
    (n > 0 && agreed == n, n.min(255) | modded.min(255) << 8 | mesh.min(255) << 16 | agreed.min(255) << 24)
}

/// Heard, the sender's picks, and our mesh index as the sender sees it.
pub fn parse(packet: &[u8]) -> Option<(bool, [u8; 4], u8)> {
    if packet.len() < 11 || packet[..4] != MAGIC || packet[4] != PROTOCOL {
        return None;
    }
    Some((packet[5] != 0, [packet[6], packet[7], packet[8], packet[9]], packet[10]))
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn needs_every_station_both_ways_for_a_second() {
        let s = [(7i64, true, true)];
        let p = |heard, since, last_rx| [Peer { id: 7, last_rx, peer_heard: heard, since, pick: [0; 4], pick_since: 0, index: 1, my_index: 0 }];
        assert!(evaluate(&p(true, 0, 5000), &s, 5000).0);
        assert!(!evaluate(&p(false, 0, 5000), &s, 5000).0, "peer has not heard us");
        assert!(!evaluate(&p(true, 4500, 5000), &s, 5000).0, "not stable for a second");
        assert!(!evaluate(&p(true, 0, 3000), &s, 5000).0, "silent for two seconds");
        assert!(!evaluate(&[], &s, 5000).0, "never heard");
        assert!(!evaluate(&p(true, 0, 5000), &[], 5000).0, "no stations");
        let two = [(7i64, true, true), (8, false, true)];
        assert!(!evaluate(&p(true, 0, 5000), &two, 5000).0, "a vanilla spectator keeps it vanilla");
        let unjoined = [(7i64, true, false)];
        assert!(!evaluate(&p(true, 0, 5000), &unjoined, 5000).0, "not in the mesh");
    }
    #[test]
    fn parses_only_our_packets() {
        assert_eq!(parse(&packet(true, [3, 1, 70, 7], 1)), Some((true, [3, 1, 70, 7], 1)));
        assert_eq!(parse(&packet(false, [0; 4], NO_INDEX)), Some((false, [0; 4], NO_INDEX)));
        assert_eq!(parse(b"DTMH\x02\x01\0\0\0\0"), None, "protocol 2 (#81) never pairs");
        assert_eq!(parse(b"DTMH\x03\x01\0\0\0\0"), None, "too short for the index");
        assert_eq!(parse(b"XXXX\x03\x01\0\0\0\0\0"), None);
        assert_eq!(parse(b"DTM"), None);
    }
    fn peer(pick: [u8; 4], pick_since: u64, last_rx: u64, index: u8, my_index: u8) -> [Peer; 1] {
        [Peer { id: 7, last_rx, peer_heard: true, since: 0, pick, pick_since, index, my_index }]
    }
    #[test]
    fn each_console_owns_one_cpu_by_mesh_index() {
        assert_eq!(own_cpu(&peer([0; 4], 0, 0, 1, 0)), Some(0), "we are index 0: CPU 1");
        assert_eq!(own_cpu(&peer([0; 4], 0, 0, 0, 1)), Some(1), "we are index 1: CPU 2");
        assert_eq!(own_cpu(&peer([0; 4], 0, 0, 2, 5)), Some(1), "not 0/1: the lower one is CPU 1");
        assert_eq!(own_cpu(&peer([0; 4], 0, 0, NO_INDEX, 0)), None);
        assert_eq!(own_cpu(&peer([0; 4], 0, 0, 1, NO_INDEX)), None);
        assert_eq!(own_cpu(&peer([0; 4], 0, 0, 1, 1)), None, "same index");
        assert_eq!(own_cpu(&[]), None);
        let two = [peer([0; 4], 0, 0, 1, 0)[0], peer([0; 4], 0, 0, 2, 0)[0]];
        assert_eq!(own_cpu(&two), None, "three consoles");
    }
    #[test]
    fn own_cpu_from_own_picks_other_from_the_peer() {
        let host = [5, 2, 9, 9];
        let guest = [8, 8, 40, 3];
        // Host is index 0 (CPU 1), guest index 1 (CPU 2). Both consoles compute the same four bytes.
        let at_host = agreed_pick(host, 0, &peer(guest, 0, 5000, 1, 0), true, 5000);
        let at_guest = agreed_pick(guest, 0, &peer(host, 0, 5000, 0, 1), true, 5000);
        assert_eq!(at_host, Some([5, 2, 40, 3]));
        assert_eq!(at_host, at_guest);
        // Equal picks (the shared menu after a session) give those picks, as in #81.
        assert_eq!(agreed_pick(host, 0, &peer(host, 0, 5000, 1, 0), true, 5000), Some(host));
    }
    #[test]
    fn only_the_owned_half_counts_as_a_change() {
        assert_eq!(cpu_of(0, 1), Some(0));
        assert_eq!(cpu_of(1, 0), Some(1));
        assert_eq!(cpu_of(NO_INDEX, 0), None);
        assert!(!owned_change([5, 2, 0, 0], [5, 2, 31, 1], Some(0)), "the other CPU adopted: no change");
        assert!(owned_change([5, 2, 0, 0], [5, 3, 0, 0], Some(0)), "own costume");
        assert!(!owned_change([5, 2, 31, 1], [43, 0, 31, 1], Some(1)));
        assert!(owned_change([5, 2, 31, 1], [5, 2, 31, 2], Some(1)));
        assert!(owned_change([5, 2, 0, 0], [5, 2, 31, 1], None), "owner unknown: any change");
    }
    #[test]
    fn picks_used_only_when_known_fresh_and_stable_for_a_second() {
        let own = [5, 2, 0, 0];
        let p = |pick_since, last_rx| peer([0, 0, 7, 1], pick_since, last_rx, 1, 0);
        assert_eq!(agreed_pick(own, 0, &p(0, 5000), true, 5000), Some([5, 2, 7, 1]));
        assert_eq!(agreed_pick(own, 4500, &p(0, 5000), true, 5000), None, "ours changed just now");
        assert_eq!(agreed_pick(own, 0, &p(4500, 5000), true, 5000), None, "theirs changed just now");
        assert_eq!(agreed_pick(own, 0, &p(0, 3000), true, 5000), None, "not heard for two seconds");
        assert_eq!(agreed_pick(own, 0, &p(0, 5000), false, 5000), None, "handshake not agreed");
        assert_eq!(agreed_pick(own, 0, &peer([0, 0, 7, 1], 0, 5000, NO_INDEX, 0), true, 5000), None, "ownership unknown");
        assert_eq!(agreed_pick(own, 0, &[], true, 5000), None, "no peer");
    }
}
