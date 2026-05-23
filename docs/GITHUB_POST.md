# Suggested GitHub Post

## Short Description

Experimental Doom engine project in OCaml, porting original id Software Doom
source behavior with WAD parsing, gameplay parity tests, and a playable
browser-exported GUI.

Preview image: `doomphoto.png`

## Longer Post

I have been building `doom-ocaml`, an experimental OCaml Doom engine project
based on the original id Software Doom source release.

It currently includes source-shaped WAD loading, map setup, fixed-point math,
deterministic random tables, many gameplay systems from the `p_*` modules,
texture/flat/sprite/status-bar loading, MUS-to-MIDI export, regression tests,
and a self-contained browser GUI export that can launch and play against a
local Doom-compatible IWAD.

It is not claiming full 1:1 parity yet. The main remaining work is exact
renderer parity, live OCaml thinker/input integration for the GUI, complete
music playback, native backend cleanup, full savegame/menu coverage, and a
broader IWAD/PWAD audit.

Commercial IWADs are not included. You provide your own `doom.wad`,
`doom2.wad`, or compatible WAD path locally.

## Demo Commands

```sh
dune build @all
dune runtest
dune exec doom-ocaml-info -- --tick-level /path/to/doom.wad E1M1 35
dune exec doom-ocaml-web-gui -- --export-html /path/to/doom.wad E1M1 doom-ocaml-web-gui.html
python3 -m http.server 8765
```

Then open:

```text
http://127.0.0.1:8765/doom-ocaml-web-gui.html
```
