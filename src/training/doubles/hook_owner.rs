//! Arena borrows the shared hooks without changing the offline character select.

// One owner per match, independent of fighter count or repeated callbacks.
pub(crate) fn transition(current: &mut bool, active: bool, team: bool) -> Option<bool> {
    if *current == active {
        return None;
    }
    *current = active;
    if team { None } else { Some(active) }
}

pub(crate) fn scene_exit(layout: &str, entered: bool, in_arena: bool) -> bool {
    !in_arena || layout == "main_menu" || (entered && layout == "online_buddy")
}

#[cfg(test)]
mod tests {
    use super::{scene_exit, transition};

    const INIT: &str = include_str!("../../arena_probe/training_init.rs");

    #[test]
    fn only_accepted_rules_take_hooks_before_match_setup() {
        let init = INIT.split_once("unsafe fn init_rules").unwrap().1;
        let (gates, start) = init.split_once("practice_hooks(true)").unwrap();
        assert!(gates.find("release_hooks();").unwrap() < gates.find("original!()").unwrap());
        assert!(gates.contains("(2..8).all(|i|word(slots+i*0x1c8+0x30)==3)"));
        assert!(gates.contains("!valid || format!=Some(super::cpu::TEAM_BATTLE) || !peer || team.is_none()"));
        assert!(gates.contains("if byte(r)!=0x14"));
        assert!(gates.contains("ENTERED_BATTLE.store(false"));
        assert!(start.contains("arena::begin_match();"));
    }

    #[test]
    fn quit_no_contest_and_interrupted_returns_have_cleanup() {
        let end = INIT.split_once("unsafe fn end_battle").unwrap().1;
        assert!(end.split_once("pub(crate) fn release_hooks").unwrap().0.contains("release_hooks();"));
        let room = include_str!("../arena_session.rs").split_once("unsafe fn room_return").unwrap().1;
        assert!(room.find("release_hooks();").unwrap() < room.find("if EXIT").unwrap());
        let draw = include_str!("../ui/mod.rs");
        assert!(draw.find("check_scene(layout_name)").unwrap() < draw.find("coexist::draw_other()").unwrap());
        let scene = INIT.split_once("pub(crate) fn check_scene").unwrap().1;
        assert!(scene.contains("hook_owner::scene_exit("));
        assert!(scene.contains("word(base()+0x53050f0) == 0x7010200"));
        assert!(scene.contains("release_hooks();"));
    }

    #[test]
    fn solo_repeated_entries_and_duplicate_teardown() {
        let mut active = false;
        for _ in 0..2 {
            assert_eq!(transition(&mut active, true, false), Some(true));
            for _ in 1..4 {
                assert_eq!(transition(&mut active, true, false), None);
            }
            assert_eq!(transition(&mut active, false, false), Some(false));
            assert_eq!(transition(&mut active, false, false), None);
        }
    }

    #[test]
    fn team_keeps_ownership_then_solo_can_borrow() {
        let mut active = false;
        assert_eq!(transition(&mut active, false, false), None);
        assert_eq!(transition(&mut active, true, true), None);
        assert!(active);
        assert_eq!(transition(&mut active, false, true), None);
        assert!(!active);
        assert_eq!(transition(&mut active, true, false), Some(true));
        assert_eq!(transition(&mut active, false, false), Some(false));
    }

    #[test]
    fn lobby_draws_overlap_loading_then_restore_on_return() {
        for team in [false, true] {
            let mut active = false;
            let mut ours = team;
            for _ in 0..2 {
                ours = transition(&mut active, true, team).unwrap_or(ours);
                for _ in 0..4 {
                    if scene_exit("online_buddy", false, true) {
                        ours = transition(&mut active, false, team).unwrap_or(ours);
                    }
                    assert!(active && ours);
                }
                assert!(!scene_exit("info_melee", true, true));
                assert!(scene_exit("online_buddy", true, true));
                ours = transition(&mut active, false, team).unwrap_or(ours);
                assert_eq!(ours, team);
                assert!(!active);
            }
        }
    }

    #[test]
    fn interrupted_setup_can_leave_before_entrance() {
        assert!(scene_exit("main_menu", false, true));
        assert!(scene_exit("online_buddy", false, false));
    }
}
