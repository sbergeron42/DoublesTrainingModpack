# Doubles Training Modpack

A fork of the [Ultimate Training Modpack](https://github.com/jugeeya/UltimateTrainingModpack) that turns Smash
Ultimate's Training mode into a doubles lab: up to 4 humans and up to 3 CPUs.
Credit to jugeeya and other contributors, who made the menus,
save states and CPU options this mod builds on.

Download the **[latest release here](https://github.com/sbergeron42/DoublesTrainingModpack/releases/latest).**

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

- Two players, each on their own Switch, practice together in a **Battle Arena** (Team Battle) with up to 2 CPUs.
- **Both players pick the same team color** to start Training; different colors play a normal match.
- `X` on the fighter select shows the CPU panel. The vanilla menu, the mod menu, save states and `L` + `R` + `A` reset work
  for both players; settings are shared.
- **Both players need the same build of this mod**, plus pia-manager 2.0.0 (Online Deluxe / ssbusync 2.0.0).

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

<a name="compatibility"/>

<a name="build"/>

# Build

Needs nightly Rust (see `rust-toolchain.toml`) and [cargo-skyline](https://github.com/jam1garner/cargo-skyline).

```bash
cargo skyline build --release
```

- **Output:** `target/aarch64-skyline-switch/release/libdubs_training_modpack.nro`.
- **`doubles_debug_log`:** writes a log to `sd:/ultimate/TrainingModpack/doubles_debug.log`.
- **`doubles_ui_diagnostics`:** adds UI pane probes and also turns on the log. Can stall in emulators.

# Compatibility + WIP

- **Tested on patch 13.0.5.**
- Fully compatible with Ultimate Training Modpack.
- Some features haven't been tested/scaled to 4 players, like character items.
- Experimental/doubles-native features TBD, e.g. solo dubs practice (open to feedback!)
