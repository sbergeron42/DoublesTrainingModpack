//! Return hit sequences (TAIGA-1-US-24, story #29): the partner's returns within one exchange follow the Return Moves page, Hit 1 to
//! Hit 5. You hit the opponent, the partner returns it with Hit 1; you hit it again, the partner returns it with Hit 2; and so on.
//!
//! - Hit 1 is the Return Move row (`partner_hit_1_attack`); Hits 2 to 5 (`partner_hit_2_attack`..`_5_attack`) end the sequence at the first
//!   None.
//! - Only a return that lands (the result `hit`) moves the exchange on. Anything else (a miss, no pass, a timeout) ends it, and the
//!   next exchange starts at Hit 1, as does every reset, load, menu and change of partner (`reset`).
//! - Once the hits run out, After Last Hit decides (`training_mod_partner::sequence::advance`): End Exchange (the default, and what
//!   every exchange did before: one return, then Auto Reset, Load State, or At The Hit's next pass), Repeat Last, Auto or Loop.
//! - Each return is planned when it comes up, from the hit it's on (`current_move`, and `choice_step` for the hit's own named-hit
//!   choices): one plan per return, as before.
use std::sync::Mutex;
use training_mod_consts::{PartnerAfterLastHit, PartnerFastFall, PartnerJump, PartnerMove, MENU};
use training_mod_partner::sequence::{advance, AfterLastHit, Step};
use training_mod_sync::*;

/// The next return's hit.
static STEP: Mutex<Step> = Mutex::new(Step::Hit(0));

fn step() -> Step {
    STEP.lock().map_or(Step::Hit(0), |s| *s)
}

fn set_step(step: Step) {
    if let Ok(mut s) = STEP.lock() {
        *s = step;
    }
}

/// The page's hits in order, up to the first None.
fn hits() -> Vec<PartnerMove> {
    read_with(&MENU, |m| {
        let mut hits = vec![m.partner_hit_1_attack];
        for step in [m.partner_hit_2_attack, m.partner_hit_3_attack, m.partner_hit_4_attack, m.partner_hit_5_attack] {
            match step.to_move() {
                Some(mv) => hits.push(mv),
                None => break,
            }
        }
        hits
    })
}

/// How many hits the sequence has: 1 with Hit 1 alone.
pub fn len() -> usize {
    hits().len()
}

/// Back to Hit 1: a new exchange.
pub fn reset() {
    set_step(Step::Hit(0));
}

/// The move the next return plans with.
pub fn current_move() -> PartnerMove {
    match step() {
        Step::Auto => PartnerMove::AUTO,
        Step::Hit(i) => {
            let hits = hits();
            hits[(i as usize).min(hits.len() - 1)]
        }
    }
}

/// The Jump and Fast Fall of the hit the next return plays (TAIGA-1-US-39): that hit's own on the Return Moves page. Repeat Last
/// keeps the last hit's, Loop each hit's own; After Last Hit's Auto uses Auto for both.
pub fn current_movement() -> (PartnerJump, PartnerFastFall) {
    let i = match step() {
        Step::Auto => return (PartnerJump::AUTO, PartnerFastFall::AUTO),
        Step::Hit(i) => (i as usize).min(len() - 1),
    };
    read_with(&MENU, |m| {
        let jumps = [m.partner_hit_1_jump, m.partner_hit_2_jump, m.partner_hit_3_jump, m.partner_hit_4_jump, m.partner_hit_5_jump];
        let ffs = [m.partner_hit_1_ff, m.partner_hit_2_ff, m.partner_hit_3_ff, m.partner_hit_4_ff, m.partner_hit_5_ff];
        (jumps[i], ffs[i])
    })
}

/// The hit (1 to 5) whose named-hit choices the next return plans with; 0 for none (After Last Hit's Auto).
pub fn choice_step() -> u8 {
    match step() {
        Step::Auto => 0,
        Step::Hit(i) => (i as usize).min(len() - 1) as u8 + 1,
    }
}

/// The current return's place in the sequence for the drill's notice ("Hit 2/4"), with more than one hit; None with Hit 1 alone.
pub fn label() -> Option<String> {
    let n = len();
    match step() {
        Step::Auto => Some(format!("After hit {n}: Auto")),
        Step::Hit(_) if n <= 1 => None,
        Step::Hit(i) => Some(format!("Hit {}/{}", (i as usize).min(n - 1) + 1, n)),
    }
}

/// After a return: whether the exchange goes on with another return.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Next {
    /// It goes on: the next pass of yours is returned with the hit `current_move` now gives.
    Continue,
    /// It's over, as every exchange was before sequences: Hit 1 is next.
    End,
}

/// The return that just finished `landed` (its result was `hit`) or not: moves the sequence on, or ends the exchange.
pub fn after_return(landed: bool) -> Next {
    let after = match read_with(&MENU, |m| m.partner_after_last_hit) {
        PartnerAfterLastHit::REPEAT_LAST => AfterLastHit::RepeatLast,
        PartnerAfterLastHit::AUTO => AfterLastHit::Auto,
        PartnerAfterLastHit::LOOP => AfterLastHit::Loop,
        _ => AfterLastHit::EndExchange,
    };
    match advance(step(), len() as u8, landed, after) {
        Some(next) => {
            set_step(next);
            Next::Continue
        }
        None => {
            reset();
            Next::End
        }
    }
}
