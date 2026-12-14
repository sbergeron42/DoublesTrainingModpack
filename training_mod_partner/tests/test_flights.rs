//! Replays flights logged on the Switch (13.0.5, Mario launched on the Training stage) through `predict`, from the state
//! the mod reads, and checks the step 4 pass rules: at +20 frames the median error is at most 1 unit and the 95th
//! percentile at most 3, and the landing frame is within 2. `tests/data/flights.txt` is written by SSBU Reversing Agent
//! `.lab/partner/tools/flight_fixtures.py` from the drill logs. A flat floor stands in for the stage: every flight here
//! lands on its main floor.

use std::collections::BTreeMap;

use training_mod_partner::predict::{predict, Contact, Launch};

struct Logged {
    kind: String,
    launch: Launch,
    ground: f32,
    points: Vec<(f32, f32)>,
    land: usize,
}

fn load() -> Vec<Logged> {
    let text = include_str!("data/flights.txt");
    text.lines()
        .filter(|l| !l.trim().is_empty())
        .map(|line| {
            let mut parts = line.split_whitespace();
            let kind = parts.next().unwrap().to_string();
            let fields: BTreeMap<&str, &str> = parts.filter_map(|kv| kv.split_once('=')).collect();
            let f = |k: &str| fields[k].parse::<f32>().unwrap();
            let launch = Launch {
                x: f("x"),
                y: f("y"),
                launch_x: f("launch_x"),
                launch_y: f("launch_y"),
                fall: f("fall"),
                gravity: f("gravity"),
                fall_cap: f("fall_cap"),
                ease: f("ease"),
                gravity_after: f("gravity_after"),
                fall_cap_after: f("fall_cap_after"),
                speed_up: f("speed_up"),
                speed_up_max: f("speed_up_max"),
                hitstun: f("hitstun"),
                hitstun_left: f("hitstun_left"),
                jostle_x: fields.get("jostle_x").map_or(0.0, |v| v.parse().unwrap()),
                jostle_y: fields.get("jostle_y").map_or(0.0, |v| v.parse().unwrap()),
                jostle_parts: None,
            };
            let points = fields["pts"]
                .split(';')
                .map(|p| {
                    let (x, y) = p.split_once(',').unwrap();
                    (x.parse().unwrap(), y.parse().unwrap())
                })
                .collect();
            Logged { kind, launch, ground: f("ground"), points, land: fields["land"].parse().unwrap() }
        })
        .collect()
}

fn percentile(mut v: Vec<f32>, p: f32) -> f32 {
    v.sort_by(|a, b| a.partial_cmp(b).unwrap());
    v[((v.len() - 1) as f32 * p) as usize]
}

#[test]
fn logged_flights_meet_the_step_4_pass_rules() {
    let flights = load();
    assert!(flights.len() >= 50, "too few flights in tests/data/flights.txt: {}", flights.len());
    let mut at20: BTreeMap<String, Vec<f32>> = BTreeMap::new();
    let mut landing_misses = vec![];
    for fl in &flights {
        let ground = fl.ground;
        let flight = predict(&fl.launch, 200, |_, to| if to.y <= ground { Some(Contact::Floor) } else { None });
        if fl.land > 20 && flight.frames.len() >= 20 {
            let p = flight.frames[19];
            let (x, y) = fl.points[19];
            at20.entry(fl.kind.clone()).or_default().push(((p.x - x).powi(2) + (p.y - y).powi(2)).sqrt());
        }
        match flight.contact {
            Some((n, Contact::Floor)) if (n as i64 - fl.land as i64).abs() <= 2 => {}
            other => landing_misses.push((fl.kind.clone(), fl.land, other)),
        }
    }
    for (kind, errs) in &at20 {
        let median = percentile(errs.clone(), 0.5);
        let p95 = percentile(errs.clone(), 0.95);
        println!("{kind}: {} flights, +20 median {median:.3} p95 {p95:.3}", errs.len());
        assert!(median <= 1.0, "{kind}: median {median}");
        assert!(p95 <= 3.0, "{kind}: p95 {p95}");
    }
    assert!(landing_misses.is_empty(), "landing frame off by more than 2: {landing_misses:?}");
}
