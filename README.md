# Doubles Training Modpack

[![Mod downloads](https://img.shields.io/endpoint?style=for-the-badge&url=https%3A%2F%2Fraw.githubusercontent.com%2Fsbergeron42%2FDoublesTrainingModpack%2Fdownload-badge%2Fdownloads.json)](https://github.com/sbergeron42/DoublesTrainingModpack/releases)

Turns Smash Ultimate's Training mode into a doubles lab: up to 4 humans and up to 3 CPUs.

<a href="https://sbergeron42.github.io/DoublesTrainingModpack/"><img src="https://sbergeron42.github.io/DoublesTrainingModpack/auto-install.svg" width="120" alt="auto install"></a><br>
<sub>Opens the installer in your browser. Choose your SD card and it installs or updates the mod.</sub>

<a href="https://sbergeron42.github.io/DoublesTrainingModpack/"><img src="./photos/doubles/installer.png" width="830" alt="The installer page after an install: Done. Ready for online practice"></a>

# Install

**First time? Start here.** Open the [installer](https://sbergeron42.github.io/DoublesTrainingModpack/) in Chrome or Edge on a
computer, choose your Switch's SD card and click Install. It adds everything the mod needs to a Switch that runs
[Atmosphère](https://github.com/Atmosphere-NX/Atmosphere/releases). It also updates the mod and fixes plugins that
clash with it.

To install by hand, get the [latest release](https://github.com/sbergeron42/DoublesTrainingModpack/releases/latest).

This is a fork of the [Ultimate Training Modpack](https://github.com/jugeeya/UltimateTrainingModpack). Credit to jugeeya
and other contributors, who made the menus, save states and CPU options this mod builds on.

<p align="center">
<img src="./photos/doubles/doubles-match.gif" width="640">
</p>

<p align="center"><i>Practice and lab sick dubs combos/setups with a buddy!</i></p>

<a name="doubles-features"/>

#  Features

## Team Training CSS
<p align="center">
<img src="./photos/doubles/team-css.jpg" width="640">
</p>

<p align="center"><i>`X` to toggle between Training and Team Training. UI works like in Smash mode's Team Battle.</i></p>

## Dubs Settings and Mechanics

<p align="center">
<img src="./photos/doubles/doubles-settings.jpg" width="640">
</p>

- **Doubles-specific mechanics:** Teammates can't footstool each other and have different jostle values.
- **Team Attack** and **Team Outlines** are on by default and can be turned off in the modpack menu.
- **Persisted CPU difficulties:** a Lv. 9 Zelda and a Lv. 1 Wolf play at Lv. 9 and Lv. 1.

## Vanilla Menu Enhancements

<p align="center">
<img src="./photos/doubles/per-player-menu.gif" width="640">
</p>

- **Select a row and tap `L` / `R` to switch Player.**
  - **Player Damage %** sets P1 to P4. It replaces CPU Damage % and P1 Damage % in vanilla Ultimate.
  - **CPU Behavior** sets per CPU: 'Stop', 'Walk', 'Lvl (n)', etc.

## CPU Profiles

<p align="center">
<img src="./photos/doubles/cpu-profiles.gif" width="640">
</p>

<p align="center"><i>Up to the title, then Left / Right to change profile.
<code>L</code> / <code>R</code> switch CPU (<code>Y</code> + <code>L</code> / <code>R</code> on GameCube).</i></p>

Ability to set unique behavior for each CPU and in an easy way. Up to 8 profiles are available.

## Practice Partner

- **Arrange Fighters (`ZL` + D-pad Left, in the Button tab):** place every fighter with one controller. `L` / `R` pick a fighter,
  the left stick moves it, `Y` turns it around and `A` drops everyone and leaves. Save the layout with Save State.
- **Partner tab:** a CPU on your team that the mod plays. Each button shows its setting; greyed buttons do nothing in the
  current setup. With Team Attack on, stay out of the partner's grab range: it can catch you. With it off it shouldn't, but for
  now it still does.
  - **Partner:** Auto (the one CPU on your team), a slot (P2 to P4), or Off.
  - **Drill:** **Return** (hit the opponent to the partner and it hits it back, with the **Return Moves**), **Feed, then
    Return** (each rep it grabs, pummels and throws to you, then returns your followup) or **Feed Only**.
  - **Reaction:** when the partner may first move: a preset (Instant, Human, Slow), or what it reacts to and how many frames
    after.
  - **Grab & Throw:** **Throw Direction** (the feed's throw and a Grab return's; several: one at random; **Smart** throws
    toward you), then the feed's **Pummels**, **Throw Escape** (Never, or the opponent's own profile) and **Line Up** (Throw
    Toward You places the pair so a forward or back throw goes your way).
  - **Reps:** **Style** (Save State: every rep from your save state; Live: the partner plays as a CPU until your hit),
    **Auto Reset** (Off waits for your Load State), **Start Position** (Random moves the partner a little) and **Strings**
    (jab and air strings whole; Jab needs it).

## Online Doubles Practice

Two players, each on their own Switch, practice together in a Battle Arena with up to 2 CPUs. See
**[Online](#online)** for what you need and how to start it.

## Everything else from Ultimate Training Modpack

Everything from the Ultimate Training Modpack is included. Refer to their
[README](https://github.com/jugeeya/UltimateTrainingModpack#readme) for more info.

- **Mash, follow-up and defensive options**: triggers, aerial delay, fast fall, DI, SDI,
  air dodge, ledge, tech, shield and more.
- **Save states** (default `ZL` + `D-Pad Down` to save, `ZL` + `D-Pad Up` to load):
  - five slots, mirroring and randomized damage;
  - charge levels, buffs and character items.
- **Input recording** (`ZR` + `D-Pad Down` to record, `ZR` + `D-Pad Up` to play back), usable as a CPU option:
  - **Recording CPU** picks which CPU you record on, and which plays button and save state playback;
  - a CPU option plays on that CPU, so CPUs can play different slots at once.
- **Misc:** hitbox visualization, frame advantage, input delay, stage hazards on/off, HUD toggle.
- **Menu use:** when several options are picked, one is chosen at random. `X` saves the current settings as your
  defaults.

<a name="online"/>

# Online

Two players, each on their own Switch, practice doubles together in a **Battle Arena**, against up to 2 CPUs. Each
player brings one CPU, and the Training tools work for both players.

## Prerequisites

Both players need all of this. Each console checks the other at the start of every match. If anything is missing or
different, the match is a normal online Arena match: no CPUs and no Training tools.

**The easy way: each player runs the [installer](https://sbergeron42.github.io/DoublesTrainingModpack/).** It sets up everything
below except the game, Atmosphère and Nintendo Switch Online.

- **Smash Ultimate 13.0.5**, with [Atmosphère](https://github.com/Atmosphere-NX/Atmosphere/releases) and
  [Skyline](https://github.com/skyline-dev/skyline/releases).
- **This mod, v2.0.2, on both consoles.** Copy the contents of the `sd` folder in
  [DoublesTrainingMod-v2.0.2.zip](https://github.com/sbergeron42/DoublesTrainingModpack/releases/latest) to the root of
  the SD card. This version fixes a crash when entering offline Team Training and includes the earlier fix for
  L + R + A resets. The same build supports Jugeeya's
  original `libtraining_modpack.nro` v7.1.1 for offline training. Use the installer to check compatibility.
- **Two helper plugins** in `atmosphere/contents/01006A800016E000/romfs/skyline/plugins/`, which the zip doesn't
  include. They're the same two that the Ultimate Training Modpack's own zip ships:
  - `libnro_hook.nro`: [nro-hook-plugin v0.4.0](https://github.com/ultimate-research/nro-hook-plugin/releases/tag/v0.4.0)
  - `libparam_hook.nro`: [params-hook-plugin](https://github.com/ultimate-research/params-hook-plugin/releases)
    (tested with v13.0.4)
- **ssbu-pia-manager 2.0.0** (`libssbu_pia_manager.nro`) in the same folder:
  [ssbu-pia-interface v2.0.0](https://github.com/project-ultelier/ssbu-pia-interface/releases/tag/v2.0.0). The two
  consoles talk to each other through it.
- **Optional:** [Online Deluxe 2.0.0](https://github.com/saad-script/ssbu-online-deluxe/releases/tag/v2.0.0) works
  alongside the mod, but it isn't needed. If you use it, it needs
  [ssbusync 2.0.0](https://github.com/project-ultelier/smash-ultelier/releases/tag/v2.0.0): with an older ssbusync it
  crashes at boot.
- **Online play:** Nintendo Switch Online. The Arena below is Friends-only, so add each other as friends.

## Steps

### 1. The host creates a Battle Arena

<p align="center"><img src="./photos/doubles/online/01-create-arena.jpg" width="640"></p>
<p align="center"><i>Online → Battle Arenas → <b>Create Arena</b>.</i></p>

<p align="center"><img src="./photos/doubles/online/02-arena-settings.jpg" width="640"></p>
<p align="center"><i>Set <b>Format</b> to <b>Team Battle</b> (anything else plays a normal match). Friends visibility is
a good idea; the rules, stock and time don't matter. Then + (Next).</i></p>

<p align="center"><img src="./photos/doubles/online/03-create-confirm.jpg" width="640"></p>
<p align="center"><i>Name and password are up to you. If you set a password, tell your partner. Then
<b>Create Arena</b>.</i></p>

<p align="center"><img src="./photos/doubles/online/04-room-id.jpg" width="640"></p>
<p align="center"><i>You're in the Arena. Its ID is at the top right: send it to your partner.</i></p>

### 2. The other player joins

<p align="center"><img src="./photos/doubles/online/05-join-arena.jpg" width="640"></p>
<p align="center"><i>Online → Battle Arenas → <b>Join Arena</b>.</i></p>

<p align="center"><img src="./photos/doubles/online/06-enter-id.jpg" width="640"></p>
<p align="center"><i><b>Enter Arena ID</b> (or find it under Friends' Arenas).</i></p>

<p align="center"><img src="./photos/doubles/online/07-type-id.jpg" width="640"></p>
<p align="center"><i>Type the host's Arena ID, then OK.</i></p>

<p align="center"><img src="./photos/doubles/online/08-search-result.jpg" width="640"></p>
<p align="center"><i>Pick the host's Arena (Team Battle).</i></p>

<p align="center"><img src="./photos/doubles/online/09-join-confirm.jpg" width="640"></p>
<p align="center"><i><b>Join</b>, and type the password if there is one.</i></p>

Only the two of you: a third player in the Arena turns it back into a normal match.

### 3. Pick your fighter, your CPU and its level

Each player does this on their own console, before going into the ring. Each console picks one CPU: the host's is
P3, the other player's is P4.

<p align="center"><img src="./photos/doubles/online/10-fighter-portrait.jpg" width="640"></p>
<p align="center"><i>In the Arena, point at your fighter's portrait (bottom right) and press A.</i></p>

<p align="center"><img src="./photos/doubles/online/11-fighter-select.jpg" width="640"></p>
<p align="center"><i>The Arena's fighter select, as in vanilla.</i></p>

<p align="center"><img src="./photos/doubles/online/12-cpu-panel.jpg" width="640"></p>
<p align="center"><i>Press <code>X</code>. The title changes to <b>Team Training</b>, and a grey CPU panel shows next to
yours, with a CPU token on the "CPU" tile. <code>X</code> again hides it.</i></p>

<p align="center"><img src="./photos/doubles/online/13-own-fighter.jpg" width="640"></p>
<p align="center"><i>Pick your own fighter with your token, as usual (A).</i></p>

<p align="center"><img src="./photos/doubles/online/14-cpu-token.jpg" width="640"></p>
<p align="center"><i>Point the hand at the CPU token and press A to pick it up.</i></p>

<p align="center"><img src="./photos/doubles/online/15-cpu-carry.jpg" width="640"></p>
<p align="center"><i>Carry it to a fighter: the CPU panel shows the fighter under it. R while carrying changes the
costume.</i></p>

<p align="center"><img src="./photos/doubles/online/16-cpu-placed.jpg" width="640"></p>
<p align="center"><i>A drops it: that's your CPU. Pokémon Trainer and the Miis can't be CPUs (the title says "Not for
CPUs"), and Random keeps the previous pick.</i></p>

<p align="center"><img src="./photos/doubles/online/17-level-box.jpg" width="640"></p>
<p align="center"><i>For the level, point at <b>CPU Lv.</b> on the CPU panel and press A.</i></p>

<p align="center"><img src="./photos/doubles/online/18-level-list.jpg" width="640"></p>
<p align="center"><i>Up / Down picks 1 to 9 (Lv. 7 here), A sets it.</i></p>

<p align="center"><img src="./photos/doubles/online/19-cpu-done.jpg" width="640"></p>
<p align="center"><i>Your CPU and its level. Set the level after the fighter: hiding and showing the panel again
(<code>X</code>, <code>X</code>) puts it back to Lv. 3.</i></p>

<p align="center"><img src="./photos/doubles/online/20-back-in-lobby.jpg" width="640"></p>
<p align="center"><i>+ (Ready to Fight) takes you back to the Arena. The CPU pick is saved for next time. If you skip
the CPU panel, your CPU plays your own fighter at Lv. 3.</i></p>

A player who owns a DLC fighter can pick it as their CPU. The other console doesn't need to own it.

### 4. Both walk into the ring

<p align="center"><img src="./photos/doubles/online/21-walk-in-ring.jpg" width="640"></p>
<p align="center"><i>Each player picks up their token and drops it in the ring (A).</i></p>

<p align="center"><img src="./photos/doubles/online/22-ring-ready.jpg" width="640"></p>
<p align="center"><i>With both in the ring, press + (Smash!).</i></p>

### 5. Both pick the same team color

<p align="center"><img src="./photos/doubles/online/23-ready-panel.jpg" width="640"></p>
<p align="center"><i>The ready panel: here P1 is red and P2 blue. A different color is a normal Team Battle match.
The timer is short (about 15 seconds): if it runs out, the match doesn't start, so press + in the ring again.</i></p>

<p align="center"><img src="./photos/doubles/online/24-same-color.jpg" width="640"></p>
<p align="center"><i><code>X</code> changes your own color. Press it until both flags are the same color, then both press
A.</i></p>

### 6. The match starts as Training

<p align="center"><img src="./photos/doubles/online/25-match-start.jpg" width="640"></p>
<p align="center"><i>You two, plus the two CPUs: the host's CPU (Falco, P3) and the other player's (here Pit, P4).</i></p>

<p align="center"><img src="./photos/doubles/online/26-training.jpg" width="640"></p>
<p align="center"><i>No entrances or countdown: both players can move right away, and the Training HUD shows.</i></p>

### 7. In Training

Everything below works from either console and happens on both. Settings are shared.

<p align="center"><img src="./photos/doubles/online/27-vanilla-menu.jpg" width="640"></p>
<p align="center"><i>Tap + for the vanilla Training menu, on both screens. <b>No. of CPUs</b>: 1 or 2. With 1,
<code>L</code> / <code>R</code> picks which CPU stays. <b>Player Damage %</b>: <code>L</code> / <code>R</code> picks the
player (P1 to P4). B closes it.</i></p>

<p align="center"><img src="./photos/doubles/online/28-cpu-behavior.jpg" width="640"></p>
<p align="center"><i><b>CPU Behavior</b> is per CPU. <b>CPU (Lv. 7)</b> plays at the level from step 3.</i></p>

<p align="center"><img src="./photos/doubles/online/29-cpu-behavior-p4.jpg" width="640"></p>
<p align="center"><i>With both CPUs in, <code>L</code> / <code>R</code> switches between P3 and P4.</i></p>

<p align="center"><img src="./photos/doubles/online/30-mod-menu.jpg" width="640"></p>
<p align="center"><i>Hold + for the mod menu. It opens on both consoles, either player can change settings, and the
fighters wait while it's open. B closes it. Online it shows only the settings that work online (no Partner tab and no
input recording).</i></p>

<p align="center"><img src="./photos/doubles/online/31-save-state.jpg" width="640"></p>
<p align="center"><i>Save states: <code>ZL</code> + D-pad Down saves, <code>ZL</code> + D-pad Up loads. Either player
can do it. Online the slots last for the session only, and a load never counts as a KO.</i></p>

<p align="center"><img src="./photos/doubles/online/32-reset.jpg" width="640"></p>
<p align="center"><i><code>L</code> + <code>R</code> + <code>A</code> puts everyone back where the match started them, at
0%.</i></p>

### 8. Leave

<p align="center"><img src="./photos/doubles/online/33-quit-training.jpg" width="640"></p>
<p align="center"><i>Tap +, then <b>Quit Training</b> at the top left. It takes both players back to the Arena.</i></p>

<p align="center"><img src="./photos/doubles/online/34-back-in-ring.jpg" width="640"></p>
<p align="center"><i>You're both still in the ring: + starts another session. To change fighters or CPUs, leave the
ring first (step 3).</i></p>

<a name="compatibility"/>

<a name="build"/>

# Build

The installer page is in `sd-check/`; GitHub puts each new release on it by itself (within the hour at most).
After changing the page, run `python sd-check/publish.py`.

Needs nightly Rust (see `rust-toolchain.toml`) and [cargo-skyline](https://github.com/jam1garner/cargo-skyline).

```bash
cargo skyline build --release
```

- **Output:** `target/aarch64-skyline-switch/release/libdubs_training_modpack.nro`.
- **`doubles_debug_log`:** writes a log to `sd:/ultimate/TrainingModpack/doubles_debug.log`.
- **`doubles_ui_diagnostics`:** adds UI pane probes and also turns on the log. Can stall in emulators.

# Compatibility + WIP

- **Tested on patch 13.0.5.**
- Offline, it runs next to the Ultimate Training Modpack. Online practice crashes with both installed.
- Some features haven't been tested/scaled to 4 players, like character items.
- Experimental/doubles-native features TBD, e.g. solo dubs practice (open to feedback!)
