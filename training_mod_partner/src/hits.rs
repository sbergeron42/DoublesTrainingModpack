//! A partner fighter's moves as hits a player can choose (the hit-choice plan, SSBU Reversing Agent docs/PARTNER_HIT_CHOICE.md):
//! its windows, its named hits and its unreachable boxes, from its `.hits` and `.ghits` files (the agent repo's
//! `.lab/partner/hurtfiles/hit_windows.py`, from the kit's boxes and the aerials' scripts, 2026-11-19).
//!
//! - A **window** is a run of attack frames whose boxes keep their ids and properties: each new set of `ATTACK` calls starts
//!   one. Checked against Ultimate Frame Data's active frames for Captain Falcon, Marth, Mario, Pit, Zelda and Fox: all 30
//!   aerials alike.
//! - A **named hit** is what the menu offers: some windows and boxes, with a name (generated, or the community's: Knee,
//!   Tipman, Tipper), its damage and what it does. `How` says how it lands.
//! - An **unreachable** box lies inside lower-id boxes on every frame of its window, so it never lands alone (4 in the cast).
//!
//! A separate file beside the kit, not new lines in it: `kit.rs` refuses a line kind it doesn't know, and milestone 2's lanes
//! read the kits with builds from before this.

use crate::kit::{Aerial, GroundMove};

/// A move in either hits file. Angled ground moves are data only: the current
/// kit/planner API skips them. Never alias them to the straight move.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum HitMove {
    Air(Aerial),
    Ground(GroundMove),
    GroundHigh(GroundMove),
    GroundLow(GroundMove),
}

impl HitMove {
    pub fn parse(word: &str) -> Option<Self> {
        if let Some(a) = Aerial::parse(word) { return Some(Self::Air(a)); }
        if let Some(g) = GroundMove::parse(word) { return Some(Self::Ground(g)); }
        let (base, high) = word.strip_suffix("_hi").map(|s| (s, true))
            .or_else(|| word.strip_suffix("_lw").map(|s| (s, false)))?;
        let g = GroundMove::parse(base)?;
        if !matches!(g, GroundMove::Ftilt | GroundMove::Fsmash) { return None; }
        Some(if high { Self::GroundHigh(g) } else { Self::GroundLow(g) })
    }
}

/// Nominal damage filter; `damage_clear` compares named damage intervals,
/// not fresh/short-hop multipliers (`kit::Hit::dealt_clear`).
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct DamageRange {
    pub wanted_from: f32,
    pub wanted_below: f32,
    pub damage_clear: bool,
}

#[derive(Clone, Debug, PartialEq)]
pub struct HitWindow {
    pub mv: HitMove,
    pub index: u32,
    /// Its first and last attack frame.
    pub from: u32,
    pub to: u32,
    pub boxes: Vec<u32>,
}

/// How a named hit lands.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum How {
    /// Its own boxes meet the target first.
    Alone,
    /// The last hit of a multi-hit whose early hits drag the target into it (`plan::Move::holds`).
    Through,
    /// Separate early hits and the last hit, all of them (Captain Falcon's "Full" neutral air): tighter spacing.
    Full,
}

#[derive(Clone, Debug, PartialEq)]
pub struct NamedHit {
    pub mv: HitMove,
    pub windows: Vec<u32>,
    pub boxes: Vec<u32>,
    /// The least and most damage of its boxes (for Full, both hits' together).
    pub damage: (f32, f32),
    /// What it does: meteor, semi-spike, sends up, sends forward, sends back, sends away.
    pub does: String,
    pub how: How,
    pub name: String,
    /// The generated name, where a community one replaced it.
    pub generated: Option<String>,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Hits {
    pub windows: Vec<HitWindow>,
    pub hits: Vec<NamedHit>,
    /// (move, window, box).
    pub unreachable: Vec<(HitMove, u32, u32)>,
}

fn field<'a>(words: &[&'a str], key: &str) -> Result<&'a str, String> {
    words
        .iter()
        .find_map(|w| w.strip_prefix(key).and_then(|r| r.strip_prefix('=')))
        .ok_or_else(|| format!("no {key}="))
}

fn list(s: &str) -> Result<Vec<u32>, String> {
    s.split(',').map(|v| v.parse().map_err(|_| format!("{v} isn't a number"))).collect()
}

fn range<T: std::str::FromStr>(s: &str) -> Result<(T, T), String>
where
    T: Copy,
{
    let mut it = s.splitn(2, '-');
    let lo = it.next().unwrap_or("");
    let lo: T = lo.parse().map_err(|_| format!("{s} isn't a range"))?;
    match it.next() {
        Some(hi) => Ok((lo, hi.parse().map_err(|_| format!("{s} isn't a range"))?)),
        None => Ok((lo, lo)),
    }
}

/// A name as the file writes it: underscores for spaces.
fn name(s: &str) -> String {
    s.replace('_', " ")
}

impl Hits {
    pub fn parse(text: &str) -> Result<Hits, String> {
        let mut out = Hits::default();
        for (n, line) in text.lines().enumerate() {
            let line = line.trim();
            if line.is_empty() || line.starts_with('#') {
                continue;
            }
            let words: Vec<&str> = line.split_whitespace().collect();
            let at = |e: String| format!("line {}: {e}", n + 1);
            let mv = || words.get(1).and_then(|a| HitMove::parse(a)).ok_or_else(|| at("unknown or missing move".into()));
            match words[0] {
                "window" => {
                    let index = words.get(2).and_then(|i| i.parse().ok()).ok_or_else(|| at("no window number".into()))?;
                    let (from, to) = range(field(&words, "f").map_err(at)?).map_err(at)?;
                    out.windows.push(HitWindow { mv: mv()?, index, from, to, boxes: list(field(&words, "boxes").map_err(at)?).map_err(at)? });
                }
                "hit" => {
                    let how = match field(&words, "how").map_err(at)? {
                        "alone" => How::Alone,
                        "through" => How::Through,
                        "full" => How::Full,
                        other => return Err(at(format!("how={other}?"))),
                    };
                    out.hits.push(NamedHit {
                        mv: mv()?,
                        windows: list(field(&words, "windows").map_err(at)?).map_err(at)?,
                        boxes: list(field(&words, "boxes").map_err(at)?).map_err(at)?,
                        damage: range(field(&words, "dmg").map_err(at)?).map_err(at)?,
                        does: name(field(&words, "does").map_err(at)?),
                        how,
                        name: name(field(&words, "name").map_err(at)?),
                        generated: field(&words, "generated").ok().map(name),
                    });
                }
                "unreachable" => {
                    let w = field(&words, "window").map_err(at)?.parse().map_err(|_| at("window?".into()))?;
                    let b = field(&words, "box").map_err(at)?.parse().map_err(|_| at("box?".into()))?;
                    out.unreachable.push((mv()?, w, b));
                }
                other => return Err(at(format!("unknown line kind {other}"))),
            }
        }
        Ok(out)
    }

    /// The window an aerial's attack frame falls in.
    pub fn window_at(&self, aerial: Aerial, frame: u32) -> Option<&HitWindow> {
        self.move_window_at(HitMove::Air(aerial), frame)
    }

    /// An aerial's named hits, in the file's order (time order, strongest first within a window).
    pub fn of(&self, aerial: Aerial) -> impl Iterator<Item = &NamedHit> {
        self.of_move(HitMove::Air(aerial))
    }

    pub fn of_move(&self, mv: HitMove) -> impl Iterator<Item = &NamedHit> {
        self.hits.iter().filter(move |h| h.mv == mv)
    }

    pub fn ground_of(&self, mv: GroundMove) -> impl Iterator<Item = &NamedHit> {
        self.of_move(HitMove::Ground(mv))
    }

    pub fn ground_window_at(&self, mv: GroundMove, frame: u32) -> Option<&HitWindow> {
        self.move_window_at(HitMove::Ground(mv), frame)
    }

    pub fn move_window_at(&self, mv: HitMove, frame: u32) -> Option<&HitWindow> {
        self.windows.iter().find(|w| w.mv == mv && (w.from..=w.to).contains(&frame))
    }
}

impl NamedHit {
    /// Sorted, unique pairs for `Move::chosen`. Kit attack frames are one-based,
    /// just like the hits files; no offset is applied. Empty means unselectable:
    /// do not pass that to the planner, where empty `chosen` is unrestricted.
    pub fn chosen(&self, hits: &Hits) -> Vec<(u32, u32)> {
        let mut out = Vec::new();
        for w in hits.windows.iter().filter(|w| w.mv == self.mv && self.windows.contains(&w.index)) {
            for &id in &self.boxes {
                if w.boxes.contains(&id) && !hits.unreachable.contains(&(self.mv, w.index, id)) {
                    out.extend((w.from..=w.to).map(|frame| (frame, id)));
                }
            }
        }
        out.sort_unstable();
        out.dedup();
        out
    }

    /// Midpoints to the nearest other named damage endpoints outside this hit's
    /// inclusive interval; extremes use 0 and f32::MAX, as `kit::Hit` does.
    /// Overlapping intervals, including shared endpoints, need `chosen`.
    /// Full hits carry cumulative damage: callers must handle `How::Full`
    /// separately rather than filtering each component box by the total.
    /// Call on a hit borrowed from `hits`, so this hit is excluded by identity.
    pub fn damage_range(&self, hits: &Hits) -> DamageRange {
        let (lo, hi) = self.damage;
        let (mut below, mut above): (Option<f32>, Option<f32>) = (None, None);
        let mut damage_clear = true;
        for other in hits.of_move(self.mv).filter(|h| !std::ptr::eq(*h, self)) {
            let (a, b) = other.damage;
            if a <= hi && b >= lo { damage_clear = false; }
            for d in [a, b] {
                if d < lo { below = Some(below.map_or(d, |v| v.max(d))); }
                if d > hi { above = Some(above.map_or(d, |v| v.min(d))); }
            }
        }
        DamageRange {
            wanted_from: below.map_or(0.0, |d| (d + lo) / 2.0),
            wanted_below: above.map_or(f32::MAX, |d| (hi + d) / 2.0),
            damage_clear,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // Captain Falcon's, as hit_windows.py writes them (2026-11-19).
    const CAPTAIN: &str = "\
# captain: hit windows, named hits and unreachable boxes
window nair 0 f=7-8 boxes=0,1,2,3,4
window nair 1 f=13-15 boxes=0,1,2
hit nair windows=0 boxes=0,2,4 dmg=4 does=sends_up how=alone name=Hit_1
hit nair windows=1 boxes=0,1,2 dmg=6 does=sends_forward how=alone name=Hit_2
hit nair windows=0,1 boxes=0,1,2 dmg=10 does=sends_forward how=full name=Full
window fair 0 f=14-14 boxes=0,1
window fair 1 f=15-30 boxes=0,1
hit fair windows=0 boxes=0 dmg=22 does=sends_forward how=alone name=Knee generated=Clean,_sweet_spot
hit fair windows=0 boxes=1 dmg=6 does=sends_forward how=alone name=Clean,_sour_spot
hit fair windows=1 boxes=0,1 dmg=3 does=sends_forward how=alone name=Late
window uair 0 f=7-10 boxes=0,1
window uair 1 f=11-12 boxes=0,1
hit uair windows=0 boxes=0,1 dmg=9-10 does=sends_up how=alone name=Clean
hit uair windows=1 boxes=0,1 dmg=8-9 does=semi-spike how=alone name=Tipman generated=Late
unreachable dair window=1 box=2
";

    #[test]
    fn a_hits_file_reads_its_windows_names_and_unreachable_boxes() {
        let h = Hits::parse(CAPTAIN).unwrap();
        assert_eq!(h.windows.len(), 6);
        assert_eq!(h.window_at(Aerial::Uair, 11).map(|w| (w.index, w.from, w.to)), Some((1, 11, 12)));
        assert!(h.window_at(Aerial::Nair, 10).is_none());
        let nair: Vec<_> = h.of(Aerial::Nair).map(|n| (n.name.as_str(), n.how)).collect();
        assert_eq!(nair, [("Hit 1", How::Alone), ("Hit 2", How::Alone), ("Full", How::Full)]);
        let knee = h.of(Aerial::Fair).next().unwrap();
        assert_eq!((knee.name.as_str(), knee.generated.as_deref(), knee.damage, knee.boxes.as_slice()), ("Knee", Some("Clean, sweet spot"), (22.0, 22.0), &[0][..]));
        let tipman = h.of(Aerial::Uair).nth(1).unwrap();
        assert_eq!((tipman.name.as_str(), tipman.damage, tipman.does.as_str()), ("Tipman", (8.0, 9.0), "semi-spike"));
        assert_eq!(h.unreachable, [(HitMove::Air(Aerial::Dair), 1, 2)]);
    }

    #[test]
    fn a_line_it_doesnt_know_is_refused() {
        assert!(Hits::parse("box nair f=1").unwrap_err().contains("unknown line kind"));
        assert!(Hits::parse("hit nair windows=0 boxes=0 dmg=4 does=x how=sometimes name=A").is_err());
    }
}
