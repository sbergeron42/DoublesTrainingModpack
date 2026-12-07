//! The handshake's decision, free of Switch calls so it can be tested on the host:
//! `rustc --edition 2021 --test src/arena_probe/handshake_logic.rs`.
pub const MAGIC: [u8; 4] = *b"DTMH";
/// Bump when Arena practice changes in a way an older peer could not play along with.
/// 2: the hello also carries the console's Arena CPU picks (TAIGA-1-US-183).
pub const PROTOCOL: u8 = 2;
pub const FRESH_MS: u64 = 1000;
pub const STABLE_MS: u64 = 1000;

#[derive(Clone, Copy)]
pub struct Peer { pub id: i64, pub last_rx: u64, pub peer_heard: bool, pub since: u64, pub pick: [u8; 4], pub pick_since: u64 }

/// The Arena CPU picks both consoles use (TAIGA-1-US-183): CPU 1 fighter, costume, CPU 2 fighter, costume (fighter 0 =
/// Same as P1). Ours, when every station is agreed (`evaluate`) and every peer has sent the same picks as ours, heard within
/// FRESH_MS, with neither side changing them for STABLE_MS. Otherwise all zero: both CPUs as P1, the old default, the same
/// on both consoles.
pub fn agreed_pick(own: [u8; 4], own_since: u64, peers: &[Peer], agreed: bool, now: u64) -> [u8; 4] {
    let same = agreed && !peers.is_empty() && peers.iter().all(|p| p.pick == own
        && now.saturating_sub(p.last_rx) <= FRESH_MS && now.saturating_sub(p.pick_since.max(own_since)) >= STABLE_MS);
    if same { own } else { [0; 4] }
}

/// A hello: magic, protocol, whether we hear the station, our four pick bytes.
pub fn packet(hearing: bool, pick: [u8; 4]) -> [u8; 10] {
    [MAGIC[0], MAGIC[1], MAGIC[2], MAGIC[3], PROTOCOL, hearing as u8, pick[0], pick[1], pick[2], pick[3]]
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

pub fn parse(packet: &[u8]) -> Option<(bool, [u8; 4])> {
    if packet.len() < 10 || packet[..4] != MAGIC || packet[4] != PROTOCOL {
        return None;
    }
    Some((packet[5] != 0, [packet[6], packet[7], packet[8], packet[9]]))
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn needs_every_station_both_ways_for_a_second() {
        let s = [(7i64, true, true)];
        let p = |heard, since, last_rx| [Peer { id: 7, last_rx, peer_heard: heard, since, pick: [0; 4], pick_since: 0 }];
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
        assert_eq!(parse(&packet(true, [3, 1, 70, 7])), Some((true, [3, 1, 70, 7])));
        assert_eq!(parse(&packet(false, [0; 4])), Some((false, [0; 4])));
        assert_eq!(parse(b"DTMH\x01\x01\0\0"), None, "protocol 1 (Build 6) never pairs");
        assert_eq!(parse(b"DTMH\x02\x01\0\0"), None, "too short for the picks");
        assert_eq!(parse(b"XXXX\x02\x01\0\0\0\0"), None);
        assert_eq!(parse(b"DTM"), None);
    }
    #[test]
    fn picks_used_only_when_both_hold_the_same_for_a_second() {
        let own = [5, 2, 0, 0];
        let peer = |pick, pick_since, last_rx| [Peer { id: 7, last_rx, peer_heard: true, since: 0, pick, pick_since }];
        assert_eq!(agreed_pick(own, 0, &peer(own, 0, 5000), true, 5000), own);
        assert_eq!(agreed_pick(own, 0, &peer([5, 3, 0, 0], 0, 5000), true, 5000), [0; 4], "different costume");
        assert_eq!(agreed_pick(own, 4500, &peer(own, 0, 5000), true, 5000), [0; 4], "ours changed just now");
        assert_eq!(agreed_pick(own, 0, &peer(own, 4500, 5000), true, 5000), [0; 4], "theirs changed just now");
        assert_eq!(agreed_pick(own, 0, &peer(own, 0, 3000), true, 5000), [0; 4], "not heard for two seconds");
        assert_eq!(agreed_pick(own, 0, &peer(own, 0, 5000), false, 5000), [0; 4], "handshake not agreed");
        assert_eq!(agreed_pick(own, 0, &[], true, 5000), [0; 4], "no peer");
    }
}
