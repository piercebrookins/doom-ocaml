#!/usr/bin/env python3
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
INFO_C = ROOT / "upstream-doom" / "linuxdoom-1.10" / "info.c"
INFO_H = ROOT / "upstream-doom" / "linuxdoom-1.10" / "info.h"
SOUNDS_H = ROOT / "upstream-doom" / "linuxdoom-1.10" / "sounds.h"
OUT = ROOT / "src" / "mobj_info.ml"

FLAGS = {
    "MF_SPECIAL": 1,
    "MF_SOLID": 2,
    "MF_SHOOTABLE": 4,
    "MF_NOSECTOR": 8,
    "MF_NOBLOCKMAP": 16,
    "MF_AMBUSH": 32,
    "MF_JUSTHIT": 64,
    "MF_JUSTATTACKED": 128,
    "MF_SPAWNCEILING": 256,
    "MF_NOGRAVITY": 512,
    "MF_DROPOFF": 0x400,
    "MF_PICKUP": 0x800,
    "MF_NOCLIP": 0x1000,
    "MF_SLIDE": 0x2000,
    "MF_FLOAT": 0x4000,
    "MF_TELEPORT": 0x8000,
    "MF_MISSILE": 0x10000,
    "MF_DROPPED": 0x20000,
    "MF_SHADOW": 0x40000,
    "MF_NOBLOOD": 0x80000,
    "MF_CORPSE": 0x100000,
    "MF_INFLOAT": 0x200000,
    "MF_COUNTKILL": 0x400000,
    "MF_COUNTITEM": 0x800000,
    "MF_SKULLFLY": 0x1000000,
    "MF_NOTDMATCH": 0x2000000,
    "MF_TRANSLATION": 0x0C000000,
}

FIELDS = [
    "doomednum",
    "spawnstate",
    "spawnhealth",
    "seestate",
    "seesound",
    "reactiontime",
    "attacksound",
    "painstate",
    "painchance",
    "painsound",
    "meleestate",
    "missilestate",
    "deathstate",
    "xdeathstate",
    "deathsound",
    "speed",
    "radius",
    "height",
    "mass",
    "damage",
    "activesound",
    "flags",
    "raisestate",
]

STATE_FIELDS = {
    "spawnstate",
    "seestate",
    "painstate",
    "meleestate",
    "missilestate",
    "deathstate",
    "xdeathstate",
    "raisestate",
}

SOUND_FIELDS = {
    "seesound",
    "attacksound",
    "painsound",
    "deathsound",
    "activesound",
}


def strip_comments(line: str) -> str:
    return re.sub(r"//.*", "", line).strip().rstrip(",")


def parse_enum_names(text: str, enum_start: str, terminator: str) -> list[str]:
    body = text.split(enum_start, 1)[1].split(terminator, 1)[0]
    names = []
    for line in body.splitlines():
        value = strip_comments(line)
        if not value:
            continue
        name = value.split("=", 1)[0].strip()
        if name:
            names.append(name)
    return names


def parse_states(text: str) -> dict[str, dict[str, str | int]]:
    state_map = {}
    body = text.split("state_t\tstates[NUMSTATES] = {", 1)[1].split("};", 1)[0]
    for line in body.splitlines():
        match = re.search(
            r"\{\s*(SPR_[A-Z0-9_]+)\s*,\s*([^,]+)\s*,\s*([^,]+)\s*,\s*\{\s*([^}]+)\s*\}\s*,\s*(S_[A-Z0-9_]+)\s*,.*//\s*(S_[A-Z0-9_]+)",
            line,
        )
        if match:
            state_map[match.group(6)] = {
                "sprite": match.group(1),
                "frame": int(match.group(2), 0),
                "tics": int(match.group(3), 0),
                "action": match.group(4).strip(),
                "nextstate": match.group(5).strip(),
            }
    return state_map


def eval_expr(expr: str, enum_values: dict[str, int]) -> int:
    expr = expr.strip()
    if expr in ("S_NULL", "sfx_None"):
        return 0
    if expr.startswith("S_") or expr.startswith("sfx_"):
        return enum_values[expr]
    if expr.startswith("MF_"):
        value = 0
        for part in expr.split("|"):
            value |= FLAGS[part.strip()]
        return value
    if "*FRACUNIT" in expr:
        return int(expr.split("*", 1)[0].strip()) * 65536
    return int(expr, 0)


def main() -> None:
    text = INFO_C.read_text()
    header = INFO_H.read_text()
    sprite_names = parse_enum_names(header, "typedef enum\n{", "    NUMSPRITES")
    state_enum_text = header.split("} spritenum_t;", 1)[1]
    state_names = parse_enum_names(state_enum_text, "typedef enum\n{", "    NUMSTATES")
    sounds_text = SOUNDS_H.read_text()
    sfx_text = sounds_text.split("} musicenum_t;", 1)[1]
    sound_names = parse_enum_names(sfx_text, "typedef enum\n{", "    NUMSFX")
    state_values = {name: index for index, name in enumerate(state_names)}
    sprite_values = {name: index for index, name in enumerate(sprite_names)}
    sound_values = {name: index for index, name in enumerate(sound_names)}
    state_sprites = parse_states(text)
    enum_values = {**state_values, **sprite_values, **sound_values}
    body = text.split("mobjinfo_t mobjinfo[NUMMOBJTYPES] = {", 1)[1]
    body = body.rsplit("};", 1)[0]
    entries = []
    current_name = None
    current_values = []
    in_entry = False
    for line in body.splitlines():
        name_match = re.search(r"\{\s*//\s*(MT_[A-Z0-9_]+)", line)
        if name_match:
            in_entry = True
            current_name = name_match.group(1)
            current_values = []
            continue
        if not in_entry:
            continue
        if line.strip().startswith("}"):
            if len(current_values) != len(FIELDS):
                raise RuntimeError(f"{current_name}: expected {len(FIELDS)} fields, got {len(current_values)}")
            entries.append((current_name, dict(zip(FIELDS, current_values))))
            in_entry = False
            continue
        value = strip_comments(line)
        if value:
            current_values.append(value)

    typed_entries = []
    for name, raw_values in entries:
        values = {}
        symbols = {}
        sprites = {}
        for field, raw in raw_values.items():
            values[field] = eval_expr(raw, enum_values)
            if field in STATE_FIELDS:
                symbol = raw.strip()
                symbols[field] = symbol
                sprites[field] = state_sprites.get(symbol, {}).get("sprite", "SPR_TROO")
            elif field in SOUND_FIELDS:
                symbols[field] = raw.strip()
        typed_entries.append((name, values, symbols, sprites))

    lines = [
        "type t = {",
        "  index : int;",
        "  name : string;",
        "  doomednum : int;",
        "  spawnstate : int;",
        "  spawnstate_name : string;",
        "  spawnstate_sprite : string;",
        "  spawnhealth : int;",
        "  seestate : int;",
        "  seestate_name : string;",
        "  seesound : int;",
        "  seesound_name : string;",
        "  reactiontime : int;",
        "  attacksound : int;",
        "  attacksound_name : string;",
        "  painstate : int;",
        "  painstate_name : string;",
        "  painchance : int;",
        "  painsound : int;",
        "  painsound_name : string;",
        "  meleestate : int;",
        "  meleestate_name : string;",
        "  missilestate : int;",
        "  missilestate_name : string;",
        "  deathstate : int;",
        "  deathstate_name : string;",
        "  xdeathstate : int;",
        "  xdeathstate_name : string;",
        "  deathsound : int;",
        "  deathsound_name : string;",
        "  speed : int;",
        "  radius : int;",
        "  height : int;",
        "  mass : int;",
        "  damage : int;",
        "  activesound : int;",
        "  activesound_name : string;",
        "  flags : int;",
        "  raisestate : int;",
        "  raisestate_name : string;",
        "}",
        "",
        "type state = {",
        "  state_index : int;",
        "  state_name : string;",
        "  sprite : string;",
        "  frame : int;",
        "  tics : int;",
        "  action_name : string;",
        "  nextstate : int;",
        "  nextstate_name : string;",
        "}",
        "",
        "let states = [|",
    ]
    for index, name in enumerate(state_names):
        state = state_sprites[name]
        nextstate_name = state["nextstate"]
        lines.append(
            f'  {{ state_index = {index}; state_name = "{name}"; sprite = "{state["sprite"]}"; frame = {state["frame"]}; tics = {state["tics"]}; action_name = "{state["action"]}"; nextstate = {state_values[nextstate_name]}; nextstate_name = "{nextstate_name}" }};'
        )
    lines.extend(
        [
            "|]",
            "",
            "let state index = states.(index)",
            "",
            "let sound_names = [|",
        ]
    )
    for name in sound_names:
        lines.append(f'  "{name}";')
    lines.extend(
        [
            "|]",
            "",
            "let sound_name index =",
            "  if index >= 0 && index < Array.length sound_names then sound_names.(index)",
            '  else Printf.sprintf "sfx_%d" index',
            "",
            "let sound_index name =",
            "  let rec loop index =",
            "    if index = Array.length sound_names then None",
            "    else if sound_names.(index) = name then Some index",
            "    else loop (index + 1)",
            "  in",
            "  loop 0",
            "",
            "let require_sound name =",
            "  match sound_index name with",
            "  | Some index -> index",
            '  | None -> invalid_arg ("unknown sound " ^ name)',
            "",
            "let mf_special = 1",
            "let mf_ambush = 32",
            "let mf_spawnceiling = 256",
            "let mf_countkill = 0x400000",
            "let mf_countitem = 0x800000",
            "let mf_notdmatch = 0x2000000",
            "",
            "let table = [|",
        ]
    )
    for index, (name, values, symbols, sprites) in enumerate(typed_entries):
        parts = [f"index = {index}", f'name = "{name}"']
        for field in FIELDS:
            parts.append(f"{field} = {values[field]}")
            if field == "spawnstate":
                parts.append(f'{field}_name = "{symbols[field]}"')
                parts.append(f'{field}_sprite = "{sprites[field]}"')
            elif field in STATE_FIELDS or field in SOUND_FIELDS:
                parts.append(f'{field}_name = "{symbols[field]}"')
        field_values = "; ".join(parts)
        lines.append(f"  {{ {field_values} }};")
    lines.extend(
        [
            "|]",
            "",
            "let by_doomednum doomednum =",
            "  Array.find_opt (fun info -> info.doomednum = doomednum) table",
            "",
        ]
    )
    OUT.write_text("\n".join(lines))


if __name__ == "__main__":
    main()
