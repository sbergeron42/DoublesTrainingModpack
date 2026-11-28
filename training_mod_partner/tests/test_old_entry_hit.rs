//! TAIGA-1-US-45: Fair / Bair Sweet Spot and Dair Meteor became the plain aerial with a hit chosen on its page. `old_entry_hit`
//! names the hit each entry planned, from a fighter's hits file, for the settings file's conversion.
use training_mod_partner::{
    hit_choice::old_entry_hit,
    hits::{HitMove, Hits},
    kit::Aerial,
};

/// Zelda's forward, back and down air lines from her hits file (kind 17, 2026-11-25 set).
const ZELDA: &str = "\
window fair 0 f=6-6 boxes=0,1,2,3
window fair 1 f=7-10 boxes=1,2,3
hit fair windows=0 boxes=0 dmg=20 does=sends_forward how=alone name=Lightning_kick generated=Clean,_sweet_spot
hit fair windows=0 boxes=1,2,3 dmg=4 does=sends_forward how=alone name=Clean,_sour_spot
hit fair windows=1 boxes=1,2,3 dmg=4 does=sends_forward how=alone name=Late
window bair 0 f=6-6 boxes=0,1,2,3
window bair 1 f=7-10 boxes=1,2,3
hit bair windows=0 boxes=0 dmg=20 does=sends_back how=alone name=Lightning_kick generated=Clean,_sweet_spot
hit bair windows=0 boxes=1,2,3 dmg=4 does=sends_back how=alone name=Clean,_sour_spot
hit bair windows=1 boxes=1,2,3 dmg=4 does=sends_back how=alone name=Late
window dair 0 f=14-14 boxes=0,1
window dair 1 f=15-24 boxes=0,1
hit dair windows=0 boxes=0,1 dmg=16 does=meteor how=alone name=Clean
hit dair windows=1 boxes=0 dmg=5 does=meteor how=alone name=Late,_knee
hit dair windows=1 boxes=1 dmg=4 does=meteor how=alone name=Late,_foot
";

fn air(a: Aerial) -> HitMove {
    HitMove::Air(a)
}

#[test]
fn zeldas_sweet_spots_and_meteor() {
    let hits = Hits::parse(ZELDA).unwrap();
    assert_eq!(old_entry_hit(&hits, air(Aerial::Fair), false).as_deref(), Some("Lightning kick"));
    assert_eq!(old_entry_hit(&hits, air(Aerial::Bair), false).as_deref(), Some("Lightning kick"));
    assert_eq!(old_entry_hit(&hits, air(Aerial::Dair), true).as_deref(), Some("Clean"));
}

#[test]
fn a_meteor_of_another_fighter_and_moves_with_nothing_to_choose() {
    // A down air whose strongest box isn't the meteor: the meteor (kind 1's down air).
    let hits = Hits::parse(
        "\
window dair 0 f=16-17 boxes=0,1
hit dair windows=0 boxes=0 dmg=16 does=meteor how=alone name=Meteor
hit dair windows=0 boxes=1 dmg=18 does=sends_away how=alone name=Close
window fair 0 f=5-7 boxes=0
hit fair windows=0 boxes=0 dmg=8 does=sends_forward how=alone name=Clean
window bair 0 f=4-6 boxes=0
window bair 1 f=4-6 boxes=1
hit bair windows=0 boxes=0 dmg=5 does=sends_back how=alone name=Hit_1
hit bair windows=1 boxes=1 dmg=6 does=sends_back how=alone name=Hit_2
hit bair windows=0,1 boxes=0,1 dmg=11 does=sends_back how=full name=Full
",
    )
    .unwrap();
    assert_eq!(old_entry_hit(&hits, air(Aerial::Dair), true).as_deref(), Some("Meteor"));
    // One hit: a Sweet Spot entry planned it as the plain aerial does, nothing to choose.
    assert_eq!(old_entry_hit(&hits, air(Aerial::Fair), false), None);
    // A "Full" hit (two hits' damage together) is left out: the strongest single hit.
    assert_eq!(old_entry_hit(&hits, air(Aerial::Bair), false).as_deref(), Some("Hit 2"));
    // No meteor, no move: nothing.
    assert_eq!(old_entry_hit(&hits, air(Aerial::Fair), true), None);
    assert_eq!(old_entry_hit(&hits, air(Aerial::Uair), false), None);
}

/// The drill's result tells a chosen hit by its damage alone when no other hit of the move deals damage it could be confused with
/// (`hit_choice::Chosen::by_damage`, from `damage_range`'s `damage_clear`): Zelda's Lightning Kick (20%) is; her sour spot and late
/// hit (both 4%) aren't, and keep their windows.
#[test]
fn zeldas_lightning_kick_is_told_by_damage_alone() {
    let hits = Hits::parse(ZELDA).unwrap();
    let clear = |mv: HitMove, name: &str| hits.of_move(mv).find(|h| h.name == name).unwrap().damage_range(&hits).damage_clear;
    assert!(clear(air(Aerial::Fair), "Lightning kick"));
    assert!(clear(air(Aerial::Bair), "Lightning kick"));
    assert!(!clear(air(Aerial::Fair), "Late"));
    assert!(!clear(air(Aerial::Fair), "Clean, sour spot"));
    // Her down air's meteor (16%) too.
    assert!(clear(air(Aerial::Dair), "Clean"));
}
