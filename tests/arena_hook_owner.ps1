# Offline source contracts plus a synthetic event model. No game or Rust execution.
$ErrorActionPreference = 'Stop'
function Read-SourceText([string]$Path) {
    Get-Content -Raw -LiteralPath (Join-Path $PSScriptRoot "../src/$Path")
}
function Assert-Sequence([string]$Source, [string[]]$Steps) {
    $index = 0
    foreach ($step in $Steps) {
        $index = $Source.IndexOf($step, $index, [StringComparison]::Ordinal)
        if ($index -lt 0) { throw "Missing or out of order: $step" }
        $index += $step.Length
    }
}
$init = Read-SourceText 'arena_probe/training_init.rs'
$owner = Read-SourceText 'training/doubles/hook_owner.rs'
Assert-Sequence $init @('fn init_rules(', 'release_hooks();', 'original!()', 'handshake::latch()',
    'let valid=word(slots+0x30)==0', '(2..8).all(|i|word(slots+i*0x1c8+0x30)==3)',
    '!valid || format!=Some(super::cpu::TEAM_BATTLE) || !peer || team.is_none() {return;}',
    'if byte(r)!=0x14', 'ENTERED_BATTLE.store(false', 'practice_hooks(true)', 'arena::begin_match()')
Assert-Sequence $init @('fn appearance_update(', 'ENTERED_BATTLE.swap(true', 'fn end_battle(',
    'finish_match();', 'release_hooks();', 'fn release_hooks()', 'practice_hooks(false)',
    'fn check_scene(', 'quick_start() && crate::common::coexist::is_active()', 'hook_owner::scene_exit(',
    'ENTERED_BATTLE.load(', 'word(base()+0x53050f0) == 0x7010200', 'release_hooks();')
Assert-Sequence (Read-SourceText 'training/arena_session.rs') @('fn room_return(', 'release_hooks();', 'if EXIT')
Assert-Sequence (Read-SourceText 'training/ui/mod.rs') @('check_scene(layout_name)', 'arena_panel::draw(',
    'coexist::arena_layouts(false)', 'coexist::draw_other()', 'coexist::skip_other_draw()', 'return original!()', 'his(layout')
Assert-Sequence (Read-SourceText 'training/doubles.rs') @('fn store_team_mode(', 'PRACTICE_HOOKS.lock()',
    'if !*practice', 'TEAM_MODE.store(team', 'fn practice_hooks(', 'if !crate::common::coexist::is_active()',
    'return;', 'PRACTICE_HOOKS.lock()', 'hook_owner::transition(&mut current, active, TEAM_MODE.load(',
    'route_hooks(ours)', 'coexist::set_ours(ours)', 'if !ours', 'ptr.store(0')
Assert-Sequence $owner @('if *current == active', 'return None;', '*current = active;',
    'if team { None } else { Some(active) }',
    '!in_arena || layout == "main_menu" || (entered && layout == "online_buddy")')
# Both plugins present: preserve Build 10's boot safeguards and late routing.
$routing = Read-SourceText 'common/coexist.rs'
Assert-Sequence (Read-SourceText 'lib.rs') @('coexist::begin();', 'arena_probe::main();',
    'training::training_mods();', 'coexist::after_our_hooks();')
Assert-Sequence $routing @('fn begin()', 'if !plugin_present()', 'return;', 'if !*super::offsets::IS_13_0_5',
    'return;', 'if !dirty.is_empty()', 'return;', 'ACTIVE.store(true', 'fn after_our_hooks()',
    'ours.push(b)', 'write_code(base + s.offset, &s.clean)', 'assign(&OURS_BYTES, ours)')
Assert-Sequence $routing @('fn wrapped_main()', '(main)()', '&& his_hooks_in()', 'route();',
    'fn route_site(', 'DRAW_HIS.store(', 'lock_write(&SWAPS).push(', 'COEXIST_OURS.load(',
    'fn route()', 'if ROUTED.swap(true', 'return;', 'route_site(s.name')
Assert-Sequence $routing @('fn set_ours(', 'COEXIST_OURS.swap(', '!ROUTED.load(', 'lock_read(&SWAPS)',
    'if ours { our } else { his }', 'fn draw_other()', 'COEXIST_OURS.load(', 'return None;', 'match DRAW_HIS.load(')
Write-Output 'Passed 10 source sequence checks'

# Replay overlapping lobby and fighter draws from both offline selections.
$count = 0
foreach ($team in $false, $true) {
    foreach ($exit in 'battle_end', 'room_return', 'lobby', 'disconnect', 'next_rules') {
        $ours = $team
        $active = $false
        $switches = 0
        foreach ($round in 1, 2) {
            $entered = $false
            $events = @('accept', 'online_buddy')
            if ($exit -notin 'disconnect', 'next_rules') {
                $events += @('online_buddy', 'fighter') * 4
            }
            if ($exit -eq 'lobby') { $events += 'entrance'; $events += 'online_buddy' }
            else { $events += $exit }
            foreach ($event in ($events + @('room_return', 'next_rules'))) {
                if ($event -eq 'entrance') { $entered = $true }
                $release = $event -in 'battle_end','room_return','disconnect','next_rules' -or
                    ($entered -and $event -eq 'online_buddy')
                if ($event -eq 'accept' -or $release) {
                    $requested = !$release
                    if ($active -ne $requested) {
                        $active = $requested
                        if (!$team) { $ours = $active; $switches++ }
                    }
                }
                if ($release) {
                    if ($active -or $ours -ne $team) { throw "Failed restoration on $event" }
                } elseif (!$active -or !$ours) { throw "Lost ownership on $event" }
            }
            if ($switches -ne (2 * $round * [int](!$team))) { throw "Duplicate switch on $exit" }
        }
        $count++
    }
}
Write-Output "Passed $count synthetic two-round traces"
