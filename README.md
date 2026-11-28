# Doubles Training Modpack

A fork of the [Ultimate Training Modpack](https://github.com/jugeeya/UltimateTrainingModpack) that turns Smash
Ultimate's Training mode into a doubles lab: up to four fighters, any mix of humans and up to 3 CPUs.

**[Latest release](https://github.com/sbergeron42/DoublesTrainingModpack/releases/latest)**
(`libdubs_training_modpack.nro`). See [Installation](#installation).

<p align="center">
<img src="./photos/doubles/doubles-match.gif" width="640">
</p>

<p align="center"><i>Red: Captain Falcon (P1, human) and Zelda (CPU, Lv. 9). Blue: Donkey Kong
(P2, human) and Wolf (CPU, Lv. 1).</i></p>

<a name="doubles-features"/>

# Doubles features

## Team Training CSS
<p align="center">
<img src="./photos/doubles/team-css.jpg" width="640">
</p>

<p align="center"><i>`X` to toggle between Training and Team Training. UI works like in Smash mode's Team Battle.</i></p>

## Doubles Settings and Mechanics

<p align="center">
<img src="./photos/doubles/doubles-settings.jpg" width="640">
</p>

- **Doubles-specific mechanics:** Teammates don't push or footstool each other.
- **Team Attack** is on by default. Turn it off in the modpack menu.
- **Persisted unique CPU difficulty levels:** a Lv. 9 Zelda and a Lv. 1 Wolf play at Lv. 9 and Lv. 1.

## Vanilla Training Menu Options

<p align="center">
<img src="./photos/doubles/per-player-menu.gif" width="640">
</p>

- **Vanilla training menu (`+`):** select a row and tap `L` / `R` to switch fighter.
  - **Player Damage %** sets P1 to P4. It replaces CPU Damage % and P1 Damage % in vanilla Ultimate.
  - **CPU Behavior** is set per CPU, with same options as vanilla: 'Stop', 'Walk', 'Lvl (n)', etc.

## CPU Profiles

<p align="center">
<img src="./photos/doubles/cpu-profiles.gif" width="640">
</p>

<p align="center"><i>Up to the title, then Left / Right to change profile.
<code>L</code> / <code>R</code> switch CPU (<code>Y</code> + <code>L</code> / <code>R</code> on GameCube).</i></p>

Each CPU uses one of eight profiles (Mash, Override and Defensive tabs).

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

# Installation

You need [Atmosphere](https://github.com/Atmosphere-NX/Atmosphere/releases) and
[Skyline](https://github.com/skyline-dev/skyline/releases), as for the regular Training Modpack.

1. Put Skyline's `exefs` folder in `sd:/atmosphere/contents/01006A800016E000/`.
2. Put these in `sd:/atmosphere/contents/01006A800016E000/romfs/skyline/plugins/`:
   - `libdubs_training_modpack.nro` ([releases](https://github.com/sbergeron42/DoublesTrainingModpack/releases/latest));
   - `libnro_hook.nro` ([nro-hook-plugin](https://github.com/ultimate-research/nro-hook-plugin/releases));
   - `libparam_hook.nro` ([params-hook-plugin](https://github.com/ultimate-research/params-hook-plugin/releases)).
3. **Remove `libtraining_modpack.nro` if installed.** Running both isn't yet supported.

Settings are saved to `sd:/ultimate/TrainingModpack/training_modpack_dubs.conf`.

<a name="compatibility"/>

# Compatibility/Limitations

- **Tested on Smash Ultimate 13.0.5.**
- **Works alongside jugeeya's Ultimate Training Modpack v7.1.1** on Smash 13.0.5 (tested on a Switch, 2026-11-27). Keep both
  `libdubs_training_modpack.nro` and `libtraining_modpack.nro` in the plugins folder: this mod runs in Team Training,
  jugeeya's runs in normal Training and everywhere else. Each menu opens only in its own mode (both use B + D-pad Up).
  Only that pairing is tested: on another Smash version the two can't be used together (Smash closes at boot), and
  other jugeeya versions are untested. Don't rename either plugin file: this mod must load first, by name. Each boot writes
  `sd:/ultimate/TrainingModpack/coexist.log`; send it with bug reports.
- Some features haven't been tested/scaled to 4 players, like character items.
- Experimental/doubles-native features TBD (open to feedback!)

<a name="features"/>

# Training Modpack features

Everything from the Ultimate Training Modpack is included. Its
[README](https://github.com/jugeeya/UltimateTrainingModpack#readme) has screenshots, every option and the FAQ.

- **Mash, follow-up and defensive options** (set per CPU here): triggers, aerial delay, fast fall, DI, SDI,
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

<a name="build"/>

# Build from source

Needs nightly Rust (see `rust-toolchain.toml`) and [cargo-skyline](https://github.com/jam1garner/cargo-skyline).

```bash
cargo skyline build --release
```

- **Output:** `target/aarch64-skyline-switch/release/libdubs_training_modpack.nro`.
- **`doubles_debug_log`:** writes a log to `sd:/ultimate/TrainingModpack/doubles_debug.log`.
- **`doubles_ui_diagnostics`:** adds UI pane probes and also turns on the log. Keep it off in emulators, where
  it can stall.

<a name="credits"/>

# Credits

Built on the [Ultimate Training Modpack](https://github.com/jugeeya/UltimateTrainingModpack) by jugeeya and
[its contributors](https://github.com/jugeeya/UltimateTrainingModpack/graphs/contributors), who made the menus,
save states and CPU options this mod builds on.
