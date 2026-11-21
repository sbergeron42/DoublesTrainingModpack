//! Per-fighter named-hit preferences. No game or menu dependencies.
use crate::hits::{HitMove, Hits, NamedHit};
use crate::kit::{Aerial::*, GroundMove::*};

#[derive(Clone, Debug, Default, PartialEq)]
pub struct HitChoices(Vec<(i32, HitMove, Vec<String>)>);

/// Playable fighter kinds in Ultimate (excludes enemy/unused kinds).
pub fn known_kind(kind: i32) -> bool {
    matches!(kind, 0..=75 | 81..=93)
}

pub fn move_word(mv: HitMove) -> String {
    match mv {
        HitMove::Air(a) => a.name().into(),
        HitMove::Ground(g) => g.name().into(),
        HitMove::GroundHigh(g) => format!("{}_hi", g.name()),
        HitMove::GroundLow(g) => format!("{}_lw", g.name()),
    }
}

impl HitChoices {
    /// Unknown kinds/moves are ignored. Malformed rows reset the file to Auto.
    /// Last duplicate row wins.
    /// A comma followed by underscore belongs to a name (Clean,_sour_spot).
    pub fn parse(text: &str) -> Self {
        let mut out = Self::default();
        for line in text
            .lines()
            .map(str::trim)
            .filter(|s| !s.is_empty() && !s.starts_with('#'))
        {
            let words: Vec<_> = line.split_whitespace().collect();
            if words.len() != 3 {
                return Self::default();
            }
            let kind = match words[0].parse::<i32>() {
                Ok(k) if known_kind(k) => k,
                _ => continue,
            };
            let mv = match HitMove::parse(words[1]) {
                Some(m) => m,
                None => continue,
            };
            let encoded = words[2];
            let mut start = 0;
            let mut names = Vec::new();
            for (i, c) in encoded.char_indices() {
                if c == ',' && encoded.as_bytes().get(i + 1) != Some(&b'_') {
                    names.push(encoded[start..i].replace('_', " "));
                    start = i + 1;
                }
            }
            names.push(encoded[start..].replace('_', " "));
            if names.iter().any(|n| n.is_empty()) {
                return Self::default();
            }
            out.set(kind, mv, names);
        }
        out
    }

    pub fn get(&self, kind: i32, mv: HitMove) -> &[String] {
        self.0
            .iter()
            .find(|(k, m, _)| *k == kind && *m == mv)
            .map_or(&[], |(_, _, n)| n)
    }

    /// Resolve against the current data, dropping stale or unselectable names.
    /// Empty remains Auto; it never means an empty hitbox restriction.
    pub fn resolve(&self, kind: i32, mv: HitMove, hits: &Hits) -> Vec<NamedHit> {
        hits.of_move(mv)
            .filter(|h| self.get(kind, mv).contains(&h.name) && !h.chosen(hits).is_empty())
            .cloned()
            .collect()
    }

    pub fn set(&mut self, kind: i32, mv: HitMove, names: Vec<String>) {
        if !known_kind(kind) {
            return;
        }
        let mut clean = Vec::new();
        for name in names {
            let name = name.replace('_', " ");
            if !name.trim().is_empty() && !name.contains(['\n', '\r']) && !clean.contains(&name) {
                clean.push(name);
            }
        }
        self.0.retain(|(k, m, _)| *k != kind || *m != mv);
        if !clean.is_empty() {
            self.0.push((kind, mv, clean));
        }
    }
}

impl std::fmt::Display for HitChoices {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut rows: Vec<_> = self.0.iter().collect();
        rows.sort_by_key(|(k, m, _)| (*k, move_word(*m)));
        for (kind, mv, names) in rows {
            writeln!(
                f,
                "{} {} {}",
                kind,
                move_word(*mv),
                names
                    .iter()
                    .map(|n| n.replace(' ', "_"))
                    .collect::<Vec<_>>()
                    .join(",")
            )?;
        }
        Ok(())
    }
}

pub fn button_summary(names: &[String]) -> String {
    match names {
        [] => "Auto".into(),
        [one] => one.clone(),
        many => format!("{} hits", many.len()),
    }
}

/// Moves with named-hit child pages (no tab or grid layout).
#[derive(Clone, Copy, Debug)]
pub struct HitMenuMove {
    pub mv: HitMove,
    pub id: &'static str,
    pub title: &'static str,
}

pub const HIT_MENU_MOVES: [HitMenuMove; 13] = [
    HitMenuMove {
        mv: HitMove::Air(Uair),
        id: "hit_uair",
        title: "Up air",
    },
    HitMenuMove {
        mv: HitMove::Air(Bair),
        id: "hit_bair",
        title: "Back air",
    },
    HitMenuMove {
        mv: HitMove::Air(Nair),
        id: "hit_nair",
        title: "Neutral air",
    },
    HitMenuMove {
        mv: HitMove::Air(Fair),
        id: "hit_fair",
        title: "Forward air",
    },
    HitMenuMove {
        mv: HitMove::Air(Dair),
        id: "hit_dair",
        title: "Down air",
    },
    HitMenuMove {
        mv: HitMove::Ground(Utilt),
        id: "hit_utilt",
        title: "Up tilt",
    },
    HitMenuMove {
        mv: HitMove::Ground(Jab),
        id: "hit_jab",
        title: "Jab",
    },
    HitMenuMove {
        mv: HitMove::Ground(Ftilt),
        id: "hit_ftilt",
        title: "Forward tilt",
    },
    HitMenuMove {
        mv: HitMove::Ground(Dtilt),
        id: "hit_dtilt",
        title: "Down tilt",
    },
    HitMenuMove {
        mv: HitMove::Ground(Usmash),
        id: "hit_usmash",
        title: "Up smash",
    },
    HitMenuMove {
        mv: HitMove::Ground(DashAttack),
        id: "hit_dash_attack",
        title: "Dash attack",
    },
    HitMenuMove {
        mv: HitMove::Ground(Fsmash),
        id: "hit_fsmash",
        title: "Forward smash",
    },
    HitMenuMove {
        mv: HitMove::Ground(Dsmash),
        id: "hit_dsmash",
        title: "Down smash",
    },
];

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn round_trip_and_auto() {
        let mut c = HitChoices::parse("11 fair Knee,Clean,_sour_spot,Late\n21 fair Tipper\n999 fair Bad\n-1 fair Bad\n11 special Bad\nno kind here\n");
        assert_eq!(
            c.get(11, HitMove::Air(Fair)),
            ["Knee", "Clean, sour spot", "Late"]
        );
        assert_eq!(c.to_string(), HitChoices::parse(&c.to_string()).to_string());
        assert!(c.get(999, HitMove::Air(Fair)).is_empty());
        assert_eq!(button_summary(c.get(11, HitMove::Air(Fair))), "3 hits");
        assert_eq!(button_summary(c.get(21, HitMove::Air(Fair))), "Tipper");
        c.set(11, HitMove::Air(Fair), vec![]);
        assert_eq!(button_summary(c.get(11, HitMove::Air(Fair))), "Auto");
        assert!(!c.to_string().contains("11 fair"));
    }
    #[test]
    fn malformed_file_is_auto_and_duplicate_rows_replace() {
        assert!(HitChoices::parse("11 fair Knee\nbroken")
            .to_string()
            .is_empty());
        assert!(HitChoices::parse("11 fair Knee,,Late")
            .to_string()
            .is_empty());
        let choices = HitChoices::parse("11 fair Knee\n11 fair Late,Late\n11 ftilt_hi Clean\n");
        assert_eq!(choices.get(11, HitMove::Air(Fair)), ["Late"]);
        assert_eq!(choices.get(11, HitMove::GroundHigh(Ftilt)), ["Clean"]);
        assert!(choices.get(11, HitMove::Ground(Ftilt)).is_empty());
        assert_eq!(
            HitChoices::parse(&choices.to_string()).to_string(),
            choices.to_string()
        );
    }

    #[test]
    fn resolution_ignores_stale_and_unreachable_hits() {
        let hits = Hits::parse(
            "window fair 0 f=14-14 boxes=0,1\n\
            hit fair windows=0 boxes=0 dmg=22 does=sends_forward how=alone name=Knee\n\
            hit fair windows=0 boxes=1 dmg=6 does=sends_forward how=alone name=Hidden\n\
            unreachable fair window=0 box=1\n",
        )
        .unwrap();
        let choices = HitChoices::parse("11 fair Knee,Hidden,Old_name");
        let resolved = choices.resolve(11, HitMove::Air(Fair), &hits);
        assert_eq!(resolved.len(), 1);
        assert_eq!(resolved[0].name, "Knee");
        assert!(choices.resolve(21, HitMove::Air(Fair), &hits).is_empty());
        assert!(choices.resolve(11, HitMove::Air(Bair), &hits).is_empty());
    }
}
