//! The handshake's decision, free of Switch calls so it can be tested on the host:
//! `rustc --edition 2021 --test src/arena_probe/handshake_logic.rs`.
pub const MAGIC: [u8; 4] = *b"DTMH";
/// Bump when Arena practice changes in a way an older peer could not play along with.
pub const PROTOCOL: u8 = 1;
pub const FRESH_MS: u64 = 1000;
pub const STABLE_MS: u64 = 1000;

#[derive(Clone, Copy)]
pub struct Peer { pub id: i64, pub last_rx: u64, pub peer_heard: bool, pub since: u64 }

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

pub fn parse(packet: &[u8]) -> Option<bool> {
    if packet.len() < 6 || packet[..4] != MAGIC || packet[4] != PROTOCOL {
        return None;
    }
    Some(packet[5] != 0)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn needs_every_station_both_ways_for_a_second() {
        let s = [(7i64, true, true)];
        let p = |heard, since, last_rx| [Peer { id: 7, last_rx, peer_heard: heard, since }];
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
        assert_eq!(parse(b"DTMH\x01\x01\0\0"), Some(true));
        assert_eq!(parse(b"DTMH\x01\x00\0\0"), Some(false));
        assert_eq!(parse(b"DTMH\x02\x01\0\0"), None);
        assert_eq!(parse(b"XXXX\x01\x01"), None);
        assert_eq!(parse(b"DTM"), None);
    }
}
