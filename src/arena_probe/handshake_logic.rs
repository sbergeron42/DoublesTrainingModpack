//! The handshake's decision, free of Switch calls so it can be tested on the host:
//! `rustc --edition 2021 --test src/arena_probe/handshake_logic.rs`.
pub const MAGIC: [u8; 4] = *b"DTMH";
/// Bump when Arena practice changes in a way an older peer could not play along with.
/// 2: the hello also carries the console's Arena CPU picks (TAIGA-1-US-183).
/// 3: and the mesh index the sender sees for the receiver; each console's own CPU comes from its own picks (TAIGA-1-US-184).
/// 4: Playtest Build 7 (TAIGA-1-US-188): #79 save states, #80 native rows, #81/#84 CPU picks and panel together; one past
/// every merged branch (3), so a console on any of them never pairs with this build.
/// 5: TAIGA-1-US-189: CPU picks 71..=82 are the DLC fighters (a build of 4 would read them as Same as P1).
/// 6: TAIGA-1-US-198: the hello also carries the two start-row digests, and a second packet (`START_MAGIC`) carries the
/// start rows: the session's start settings go over this channel before the match, not through the fighter inputs.
/// 7: TAIGA-1-US-199: practice only when both players picked the same team color, and the CPUs share one team (a 6 would
/// start practice on different colors while a 7 plays a normal match).
/// 8: Playtest Build 8 (TAIGA-1-US-211): #88 to #94 merged on Build 7, one past every merged branch.
/// 9: TAIGA-1-US-213: the hello also carries the menu catalogue's SCHEMA (arena_wire), which the in-match hello used to
/// carry: the in-match hello is gone, so a console whose player hasn't touched the controller no longer keeps both
/// consoles' menus shut. A peer on another SCHEMA isn't agreed, and the match is a normal one.
/// 9 (also): TAIGA-1-US-214: the pick costume bytes also carry the CPU's select level (bits 3-6); an 8 would read Lv. 3 as a
/// costume.
/// 10: Playtest Build 9 (TAIGA-1-US-225): both 9s merged (#97's SCHEMA in the hello, #98's CPU level in the pick bytes),
/// one past every merged branch, so Build 9 never pairs with a story build or Build 8.
pub const PROTOCOL: u8 = 10;
/// The start-rows packet (TAIGA-1-US-198).
pub const START_MAGIC: [u8; 4] = *b"DTMS";
/// A mesh index not known (yet).
pub const NO_INDEX: u8 = 0xff;
pub const FRESH_MS: u64 = 1000;
pub const STABLE_MS: u64 = 1000;
/// TAIGA-1-US-287: an agreed station stays agreed through a silence this long while it is still in the Arena, so one late
/// packet can't give the two consoles different answers for a match. Only between builds with `CAP_HOLD`.
pub const HOLD_MS: u64 = 10_000;
/// TAIGA-1-US-287: how long the answer given as the ready panel closes ignores stations that join after it. The match's
/// rules step came 0.9 to 1.2 s after the panel in 491 logged matches.
pub const FREEZE_MS: u64 = 5000;
/// TAIGA-1-US-287: one more hello byte after the v2.0.0 fields, which a v2.0.0 reads past (`parse` there checks only the
/// least length). 0 or absent: a v2.0.0 console.
/// `CAP_SLOTS`: practice starts with the players in any two match slots, not only 0 and 1 (a room that had other players).
pub const CAP_SLOTS: u8 = 1;
/// `CAP_HOLD`: keeps its answer through `HOLD_MS` and sends `CAP_READY`.
pub const CAP_HOLD: u8 = 2;
/// `CAP_READY`: the sender's own answer now. Practice needs both consoles' answers to be yes.
pub const CAP_READY: u8 = 4;
pub const OWN_CAPS: u8 = CAP_SLOTS | CAP_HOLD;

#[derive(Clone, Copy, Default)]
pub struct Peer {
    pub id: i64, pub last_rx: u64, pub peer_heard: bool, pub since: u64, pub pick: [u8; 4], pub pick_since: u64,
    /// The peer's mesh index as our manager reports it, and ours as the peer's reports it (its hello). NO_INDEX unknown.
    pub index: u8, pub my_index: u8,
    /// TAIGA-1-US-198: the digest of the peer's own start rows, the digest of the start rows it holds from us, and when
    /// either last changed.
    pub own_digest: u32, pub held_digest: u32, pub digest_since: u64,
    /// TAIGA-1-US-287: the peer's capability byte, when it last said it hears us, and whether it's agreed and held.
    pub caps: u8, pub last_heard: u64, pub held: bool,
}

/// Whether two stations can't practice because of where they sit (TAIGA-1-US-287): a match slot is the player's station
/// number, and a v2.0.0 console starts practice only with the players in slots 0 and 1. After other players leave, the two
/// who stay keep their numbers. A room like that needs `CAP_SLOTS` on both, else the match is a normal one on both.
pub fn seats_blocked(p: &Peer) -> bool {
    if p.caps & CAP_SLOTS != 0 || p.index == NO_INDEX || p.my_index == NO_INDEX { return false; }
    p.index.max(p.my_index) > 1
}

/// Marks the peers `evaluate` keeps through a silence (TAIGA-1-US-287): set once a station is agreed by the plain rule,
/// cleared after HOLD_MS without a hello that says it hears us. Both sides measure the same silence: the one that hears
/// nothing, and the one whose hellos aren't arriving (the other's say "not heard").
pub fn update_holds(peers: &mut [Peer], stations: &[(i64, bool, bool)], now: u64) {
    for p in peers.iter_mut() {
        let strict = stations.iter().any(|s| s.0 == p.id && plainly_agreed(p, s, now));
        if p.caps & CAP_HOLD == 0 || now.saturating_sub(p.last_heard) > HOLD_MS { p.held = false; }
        else if strict { p.held = true; }
    }
}

fn plainly_agreed(p: &Peer, (_, is_modded, in_mesh): &(i64, bool, bool), now: u64) -> bool {
    *is_modded && *in_mesh && p.peer_heard && now.saturating_sub(p.last_rx) <= FRESH_MS
        && now.saturating_sub(p.since) >= STABLE_MS
}

/// How long a peer may be silent before its picks and start rows stop counting: as long as it stays agreed.
fn silence_ok(p: &Peer, now: u64) -> bool { p.held || now.saturating_sub(p.last_rx) <= FRESH_MS }

/// Both consoles' answers for this match (TAIGA-1-US-287): ours, and the peer's latest one if its build sends it.
pub fn both_ready(agreed: bool, peers: &[Peer]) -> bool {
    agreed && peers.iter().all(|p| p.caps & CAP_HOLD == 0 || p.caps & CAP_READY != 0)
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
    if !agreed || !silence_ok(p, now) || now.saturating_sub(p.pick_since.max(own_since)) < STABLE_MS {
        return None;
    }
    Some(if mine == 0 { [own[0], own[1], p.pick[2], p.pick[3]] } else { [p.pick[0], p.pick[1], own[2], own[3]] })
}

/// A hello: magic, protocol, whether we hear the station, our four pick bytes, the station's mesh index as we see it,
/// the digest of our own start rows and the digest of the start rows we hold from the station (TAIGA-1-US-198), and the
/// menu catalogue's SCHEMA (TAIGA-1-US-213), and the capability byte (TAIGA-1-US-287).
pub fn packet(hearing: bool, pick: [u8; 4], your_index: u8, own_digest: u32, held_digest: u32, schema: u16, caps: u8) -> [u8; 22] {
    let (o, h, c) = (own_digest.to_le_bytes(), held_digest.to_le_bytes(), schema.to_le_bytes());
    [MAGIC[0], MAGIC[1], MAGIC[2], MAGIC[3], PROTOCOL, hearing as u8, pick[0], pick[1], pick[2], pick[3], your_index,
        o[0], o[1], o[2], o[3], h[0], h[1], h[2], h[3], c[0], c[1], caps]
}

/// One start row: the session catalogue's row number, the toggle (or slider byte) and the value, as `send_start`
/// would send it in a Row command.
pub type StartRow = (u16, u8, u8);

/// The digest of a list of start rows (FNV-1a over the bytes, never 0: 0 means "none").
pub fn rows_digest(rows: &[StartRow]) -> u32 {
    let mut h = 2166136261u32;
    for b in (rows.len() as u32).to_le_bytes().iter().copied()
        .chain(rows.iter().flat_map(|(r, t, v)| { let r = r.to_le_bytes(); [r[0], r[1], *t, *v] })) {
        h = (h ^ b as u32).wrapping_mul(16777619);
    }
    if h == 0 { 1 } else { h }
}

/// The start-rows packet: magic, protocol, digest, count (u16), then four bytes per row. None when it wouldn't fit `max`.
pub fn start_packet(rows: &[StartRow], max: usize) -> Option<Vec<u8>> {
    let len = 11 + rows.len() * 4;
    if len > max || rows.len() > u16::MAX as usize { return None; }
    let mut out = Vec::with_capacity(len);
    out.extend_from_slice(&START_MAGIC);
    out.push(PROTOCOL);
    out.extend_from_slice(&rows_digest(rows).to_le_bytes());
    out.extend_from_slice(&(rows.len() as u16).to_le_bytes());
    for (r, t, v) in rows { out.extend_from_slice(&r.to_le_bytes()); out.push(*t); out.push(*v); }
    Some(out)
}

/// A start-rows packet's digest and rows; None unless it is one, whole, and its digest matches.
pub fn parse_start(packet: &[u8]) -> Option<(u32, Vec<StartRow>)> {
    if packet.len() < 11 || packet[..4] != START_MAGIC || packet[4] != PROTOCOL { return None; }
    let digest = u32::from_le_bytes([packet[5], packet[6], packet[7], packet[8]]);
    let n = u16::from_le_bytes([packet[9], packet[10]]) as usize;
    if packet.len() != 11 + n * 4 { return None; }
    let rows: Vec<StartRow> = packet[11..].chunks(4).map(|c| (u16::from_le_bytes([c[0], c[1]]), c[2], c[3])).collect();
    if rows_digest(&rows) != digest { return None; }
    Some((digest, rows))
}

/// Whether this match's session start settings come from the handshake (TAIGA-1-US-198), and from whom.
/// The console owning CPU 1 (`own_cpu` Some(0), the host: the one that sends `send_start` otherwise) is the starter.
/// - Starter: its own rows, once the other console has echoed them (held digest == own digest) for STABLE_MS. Then it
///   skips `send_start`, so its player isn't held while the rows go through the inputs.
/// - The other console: the rows it holds, when they are the starter's current ones (held == the starter's own digest).
///   If the starter doesn't skip after all, its commands only set the same values again.
/// Some(true) = use own rows, Some(false) = use the held rows, None = the old path (Row commands in the match).
pub fn start_source(peers: &[Peer], agreed: bool, own_digest: u32, held_digest: u32, now: u64) -> Option<bool> {
    let (Some(cpu), [p]) = (own_cpu(peers), peers) else { return None };
    if !agreed || !silence_ok(p, now) { return None; }
    if cpu == 0 {
        (own_digest != 0 && p.held_digest == own_digest && now.saturating_sub(p.digest_since) >= STABLE_MS).then_some(true)
    } else {
        (held_digest != 0 && held_digest == p.own_digest).then_some(false)
    }
}

/// Every connected station agreed: modded, in the mesh, heard within FRESH_MS, hearing us, for STABLE_MS; or agreed before
/// and held through a silence (`update_holds`). Never while the seats are blocked (`seats_blocked`).
pub fn evaluate(peers: &[Peer], stations: &[(i64, bool, bool)], now: u64) -> (bool, u32) {
    let mut modded = 0u32;
    let mut mesh = 0u32;
    let mut agreed = 0u32;
    for s in stations {
        modded += s.1 as u32;
        mesh += s.2 as u32;
        if let Some(p) = peers.iter().find(|p| p.id == s.0) {
            if (p.held || plainly_agreed(p, s, now)) && !seats_blocked(p) { agreed += 1; }
        }
    }
    let n = stations.len() as u32;
    (n > 0 && agreed == n, n.min(255) | modded.min(255) << 8 | mesh.min(255) << 16 | agreed.min(255) << 24)
}

/// A hello's fields: heard, the sender's picks, our mesh index as the sender sees it, the sender's own start-rows
/// digest, the digest of the start rows it holds from us, and its capability byte (0 from a v2.0.0, TAIGA-1-US-287). None
/// also when its SCHEMA isn't ours (TAIGA-1-US-213).
pub fn parse(packet: &[u8], schema: u16) -> Option<(bool, [u8; 4], u8, u32, u32, u8)> {
    if packet.len() < 21 || packet[..4] != MAGIC || packet[4] != PROTOCOL || packet[19..21] != schema.to_le_bytes() {
        return None;
    }
    let u = |i: usize| u32::from_le_bytes([packet[i], packet[i + 1], packet[i + 2], packet[i + 3]]);
    Some((packet[5] != 0, [packet[6], packet[7], packet[8], packet[9]], packet[10], u(11), u(15),
        packet.get(21).copied().unwrap_or(0)))
}

/// A packet of ours from a version that doesn't pair with this one: our magic with another PROTOCOL, or a hello with
/// another SCHEMA (TAIGA-1-US-286). Reads only what every version sends; the packets themselves are unchanged.
pub fn other_version(packet: &[u8], schema: u16) -> bool {
    if packet.len() < 5 || (packet[..4] != MAGIC && packet[..4] != START_MAGIC) { return false; }
    packet[4] != PROTOCOL || (packet[..4] == MAGIC && packet.len() >= 21 && packet[19..21] != schema.to_le_bytes())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn needs_every_station_both_ways_for_a_second() {
        let s = [(7i64, true, true)];
        let p = |heard, since, last_rx| [Peer { id: 7, last_rx, peer_heard: heard, since, pick: [0; 4], pick_since: 0, index: 1, my_index: 0, ..Default::default() }];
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
        assert_eq!(parse(&packet(true, [3, 1, 70, 7], 1, 9, 8, 29, 0), 29), Some((true, [3, 1, 70, 7], 1, 9, 8, 0)));
        assert_eq!(parse(&packet(false, [0; 4], NO_INDEX, 0, 0, 29, 0), 29), Some((false, [0; 4], NO_INDEX, 0, 0, 0)));
        assert_eq!(parse(&packet(true, [0; 4], 1, 9, 8, 26, 0), 29), None, "another SCHEMA never pairs");
        assert_eq!(parse(b"DTMH\x02\x01\0\0\0\0", 29), None, "protocol 2 (#81) never pairs");
        assert_eq!(parse(b"DTMH\x05\x01\0\0\0\0\0", 29), None, "protocol 5 (#87) never pairs");
        assert_eq!(parse(&packet(true, [0; 4], 1, 9, 8, 29, 0)[..20], 29), None, "too short for the SCHEMA");
        let mut eight = packet(true, [0; 4], 1, 9, 8, 29, 0); eight[4] = 8;
        assert_eq!(parse(&eight[..19], 29), None, "protocol 8 (Build 8) never pairs");
        assert_eq!(parse(b"XXXX\x06\x01\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0", 29), None);
        assert_eq!(parse(b"DTM", 29), None);
    }
    #[test]
    fn tells_another_version_from_no_mod() {
        let ours = packet(true, [0; 4], 1, 9, 8, 29, OWN_CAPS);
        assert!(!other_version(&ours, 29));
        assert!(other_version(&ours, 30), "another SCHEMA");
        let mut old = ours; old[4] = PROTOCOL - 1;
        assert!(other_version(&old, 29), "another PROTOCOL");
        assert!(other_version(b"DTMH\x02\x01\0\0\0\0", 29), "protocol 2's short hello");
        let start = start_packet(&[(1, 0, 1)], 64).unwrap();
        assert!(!other_version(&start, 30), "start rows carry no SCHEMA");
        assert!(!other_version(b"XXXX\x02\x01", 29));
        assert!(!other_version(b"DTM", 29));
    }
    fn peer(pick: [u8; 4], pick_since: u64, last_rx: u64, index: u8, my_index: u8) -> [Peer; 1] {
        [Peer { id: 7, last_rx, peer_heard: true, since: 0, pick, pick_since, index, my_index, ..Default::default() }]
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
    #[test]
    fn start_rows_round_trip_and_reject_damage() {
        let rows: Vec<StartRow> = vec![(3, 0, 1), (200, 5, 7), (17, 2, 0)];
        let p = start_packet(&rows, 1400).unwrap();
        assert_eq!(parse_start(&p), Some((rows_digest(&rows), rows.clone())));
        assert_eq!(parse_start(&start_packet(&[], 64).unwrap()), Some((rows_digest(&[]), vec![])), "no rows is a list too");
        assert_ne!(rows_digest(&[]), 0);
        assert_ne!(rows_digest(&rows), rows_digest(&rows[..2]));
        let mut bad = p.clone(); bad[12] ^= 1;
        assert_eq!(parse_start(&bad), None, "digest mismatch");
        assert_eq!(parse_start(&p[..p.len() - 1]), None, "cut short");
        assert_eq!(start_packet(&rows, 22), None, "too big for the channel");
        assert_eq!(parse_start(&packet(true, [0; 4], 1, 0, 0, 29, 0)), None, "a hello isn't a start packet");
    }
    #[test]
    fn start_rows_from_the_cpu1_owner_once_echoed() {
        let peer = |index, my_index, own_digest, held_digest, digest_since| [Peer { id: 7, last_rx: 5000, peer_heard: true,
            index, my_index, own_digest, held_digest, digest_since, ..Default::default() }];
        // We are index 0 (the starter): our rows once the guest has held them for a second.
        assert_eq!(start_source(&peer(1, 0, 0, 44, 3000), true, 44, 0, 5000), Some(true));
        assert_eq!(start_source(&peer(1, 0, 0, 44, 4500), true, 44, 0, 5000), None, "echoed just now");
        assert_eq!(start_source(&peer(1, 0, 0, 43, 3000), true, 44, 0, 5000), None, "the guest holds older rows");
        assert_eq!(start_source(&peer(1, 0, 0, 0, 3000), true, 0, 0, 5000), None, "no rows of our own yet");
        // We are index 1: the rows we hold, when they are the starter's current ones.
        assert_eq!(start_source(&peer(0, 1, 44, 0, 4900), true, 0, 44, 5000), Some(false));
        assert_eq!(start_source(&peer(0, 1, 45, 0, 4900), true, 0, 44, 5000), None, "the starter's rows changed");
        assert_eq!(start_source(&peer(0, 1, 44, 0, 0), true, 0, 0, 5000), None, "none held");
        assert_eq!(start_source(&peer(0, 1, 44, 0, 0), false, 0, 44, 5000), None, "handshake not agreed");
        assert_eq!(start_source(&peer(NO_INDEX, 1, 44, 0, 0), true, 0, 44, 5000), None, "roles unknown");
        assert_eq!(start_source(&[], true, 44, 44, 5000), None);
    }
    /// TAIGA-1-US-287.
    #[test]
    fn a_v2_0_0_reads_the_new_hello_and_the_other_way() {
        let p = packet(true, [3, 1, 70, 7], 1, 9, 8, 29, OWN_CAPS | CAP_READY);
        assert_eq!(&p[..4], b"DTMH");
        assert_eq!(p[4], 10, "the same PROTOCOL as v2.0.0");
        assert!(p.len() >= 21 && p[19..21] == 29u16.to_le_bytes(), "what v2.0.0 checks: 21 bytes or more, the SCHEMA at 19");
        assert_eq!(parse(&p[..21], 29), Some((true, [3, 1, 70, 7], 1, 9, 8, 0)), "a v2.0.0 hello: no capabilities");
        assert_eq!(parse(&p, 29).unwrap().5, OWN_CAPS | CAP_READY);
    }
    fn seated(index: u8, my_index: u8, caps: u8) -> [Peer; 1] {
        [Peer { id: 7, last_rx: 5000, last_heard: 5000, peer_heard: true, index, my_index, caps, ..Default::default() }]
    }
    #[test]
    fn players_left_in_any_seats_agree_when_both_builds_know() {
        let s = [(7i64, true, true)];
        for (a, b) in [(0u8, 1u8), (1, 0), (0, 2), (0, 3), (1, 2), (3, 5), (2, 0), (3, 0)] {
            assert!(evaluate(&seated(a, b, OWN_CAPS), &s, 5000).0, "{a} {b}");
            assert_eq!(evaluate(&seated(a, b, 0), &s, 5000).0, a.max(b) == 1, "a v2.0.0 peer only in seats 0 and 1: {a} {b}");
        }
    }
    #[test]
    fn an_agreed_station_survives_a_silence_both_ways() {
        let s = [(7i64, true, true)];
        // It stops being heard at 5000: agreed until HOLD_MS after it last heard us.
        let mut p = seated(1, 0, OWN_CAPS);
        update_holds(&mut p, &s, 5000);
        for now in [5500, 6500, 9000, 15000] {
            update_holds(&mut p, &s, now);
            assert!(evaluate(&p, &s, now).0, "{now}");
            assert_eq!(agreed_pick([5, 2, 0, 0], 0, &p, true, now), Some([5, 2, 0, 0]), "the picks hold too");
        }
        update_holds(&mut p, &s, 15001);
        assert!(!evaluate(&p, &s, 15001).0, "too long");
        // The other side: it keeps hearing hellos that say "not heard".
        let mut p = seated(0, 1, OWN_CAPS);
        update_holds(&mut p, &s, 5000);
        p[0].peer_heard = false; p[0].last_rx = 12000;
        update_holds(&mut p, &s, 12000);
        assert!(evaluate(&p, &s, 12000).0);
        p[0].last_rx = 15001;
        update_holds(&mut p, &s, 15001);
        assert!(!evaluate(&p, &s, 15001).0);
        // Back after the silence: no second's wait while held (`since` restarts with the first packet).
        let mut p = seated(1, 0, OWN_CAPS);
        update_holds(&mut p, &s, 5000);
        p[0].last_rx = 8000; p[0].last_heard = 8000; p[0].since = 8000;
        update_holds(&mut p, &s, 8000);
        assert!(evaluate(&p, &s, 8000).0);
    }
    #[test]
    fn no_hold_for_a_v2_0_0_or_before_it_agreed_or_after_it_left() {
        let s = [(7i64, true, true)];
        let mut p = seated(1, 0, 0);
        update_holds(&mut p, &s, 5000);
        assert!(!evaluate(&p, &s, 6500).0, "v2.0.0 drops after a second, so we do too");
        let mut p = seated(1, 0, OWN_CAPS);
        p[0].since = 4500;
        update_holds(&mut p, &s, 5000);
        assert!(!evaluate(&p, &s, 5000).0, "not agreed yet: nothing to hold");
        let mut p = seated(1, 0, OWN_CAPS);
        update_holds(&mut p, &s, 5000);
        assert!(!evaluate(&p, &[], 5000).0, "it left");
        assert!(!evaluate(&p, &[(7, true, true), (8, false, true)], 5000).0, "another player joined");
    }
    #[test]
    fn practice_needs_both_answers() {
        assert!(both_ready(true, &seated(1, 0, OWN_CAPS | CAP_READY)));
        assert!(!both_ready(true, &seated(1, 0, OWN_CAPS)), "the peer says no");
        assert!(!both_ready(false, &seated(1, 0, OWN_CAPS | CAP_READY)), "we say no");
        assert!(both_ready(true, &seated(1, 0, 0)), "a v2.0.0 doesn't say");
    }
}
