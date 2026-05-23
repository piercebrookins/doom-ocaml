# Doom-OCaml

![Doom-OCaml browser GUI screenshot](doomphoto.png)

An experimental Doom engine project in OCaml, built from the original
id Software Doom source release.

The long-term target is source-shaped behavior parity with
`linuxdoom-1.10`: WAD loading, fixed-point math, deterministic random tables,
map setup, thinkers, specials, renderer behavior, input, sound, and playable
IWAD/PWAD compatibility.

This repository is not a finished replacement for Chocolate Doom, PrBoom, or
the original executable. It is a work-in-progress port intended to make the
classic Doom engine readable, testable, and hackable from OCaml.

## Status

Current state:

- WAD directory parsing and lump caching.
- Doom map lump decoding and level setup.
- Fixed-point math, random tables, angle tables, and data-format helpers.
- Large parts of `p_*` gameplay behavior: mobjs, player state, pickups,
  damage, monster actions, missiles, doors, floors, ceilings, plats, teleports,
  line specials, sector specials, light specials, boss actions, and many
  source-parity fixtures.
- Texture, flat, palette, colormap, sprite, status-bar, and sound-lump loading.
- MUS lump parsing plus Standard MIDI export.
- SDL-free browser GUI export that can launch a playable WAD-backed canvas
  view with first-person rendering, HUD, automap, keyboard/mouse controls,
  pickups, combat, doors, specials, SFX, save/load, menu/config controls, and
  screenshots/smoke tests.
- A native SDL backend scaffold exists, but the local macOS SDL loader currently
  hangs before OCaml user code. The browser export is the reliable GUI path.

Known major gaps:

- Exact 1:1 renderer parity is incomplete: true visplanes, exact column/span
  drawing, masked clipping, and remaining BSP edge cases still need work.
- Browser manual play uses a generated JavaScript bridge after the initial
  OCaml replay instead of a live OCaml thinker/input loop.
- Live music playback/routing is incomplete, although MUS-to-MIDI export works.
- Full binary savegame compatibility, complete menus, and broad IWAD/PWAD audit
  are still open.

## Legal

The original Doom source release is GPL-2.0 and is included under
[`upstream-doom/`](upstream-doom/) for reference. This project is distributed
under the same GPL-2.0 terms; see [`LICENSE`](LICENSE).

Do not commit or redistribute commercial IWAD files such as `doom.wad`,
`doom2.wad`, `plutonia.wad`, or `tnt.wad`. Put your local WAD next to the repo
or pass its path explicitly when running commands.

## Requirements

- OCaml
- Dune 3.x
- A Doom-compatible IWAD for running real maps
- SDL2 development headers/libraries for `dune build @all`

Optional:

- Python 3 for source-generation helpers in `tools/`
- A static file server or browser for the exported HTML GUI

## Build

```sh
dune build @all
dune runtest
```

The core library and SDL-free tools build without needing SDL at runtime.
If you do not have SDL2 installed, build the SDL-free tools directly:

```sh
dune build src/info_cli.bc src/web_gui.bc
dune runtest
```

## Run A Map Smoke Test

```sh
dune exec doom-ocaml-info -- --level-info /path/to/doom.wad E1M1
dune exec doom-ocaml-info -- --tick-level /path/to/doom.wad E1M1 35
```

`doom-ocaml-info` is the safest CLI for CI and development because it avoids the
native SDL backend.

## Export The Browser GUI

```sh
dune exec doom-ocaml-web-gui -- --export-html /path/to/doom.wad E1M1 doom-ocaml-web-gui.html
python3 -m http.server 8765
```

Then open:

```text
http://127.0.0.1:8765/doom-ocaml-web-gui.html
```

The browser build is self-contained: map data, textures, flats, sprites,
palette data, status graphics, and selected sound effects are embedded in the
generated HTML.

## Browser Controls

- `W` / `S`: forward and backward
- `A` / `D`: strafe
- arrow keys or mouse lock: turn/look
- left click / `Ctrl`: fire
- right click / `E`: use
- number keys: switch weapons
- `Tab`: automap
- `G`: automap grid
- `M`: mark automap point
- `C`: clear automap marks
- `+` / `-`: automap zoom when automap is open
- `0`: reset automap zoom
- `Esc`: menu
- `F4`: sound menu
- `F5`: detail toggle
- `F6`: save
- `F8`: messages toggle
- `F9`: load
- `F11`: gamma
- `Pause`: pause

## Music Tools

```sh
dune exec doom-ocaml-info -- --music-info /path/to/doom.wad E1M1
dune exec doom-ocaml-info -- --music-export-midi /path/to/doom.wad E1M1 D_E1M1.mid
```

## Repo Layout

```text
src/              OCaml engine modules and CLI/browser entry points
test/             Source-parity regression tests
tools/            Generators for tables and mobj metadata
docs/             GitHub posting notes and project documentation
upstream-doom/    Original id Software Doom source release
```
