#!/usr/bin/env python3
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[1]
TABLES_C = ROOT / "upstream-doom" / "linuxdoom-1.10" / "tables.c"
OUT = ROOT / "src" / "tables.ml"


def parse_array(text: str, decl: str) -> list[int]:
    body = text.split(decl, 1)[1].split("};", 1)[0]
    body = body.split("{", 1)[1]
    return [int(value) for value in re.findall(r"-?\d+", body)]


def emit_array(name: str, values: list[int], width: int = 8) -> list[str]:
    lines = [f"let {name} = [|"]
    for i in range(0, len(values), width):
        chunk = "; ".join(str(value) for value in values[i : i + width])
        lines.append(f"  {chunk};")
    lines.append("|]")
    return lines


def main() -> None:
    text = TABLES_C.read_text()
    finesine = parse_array(text, "int finesine[10240] =")
    tantoangle = parse_array(text, "angle_t tantoangle[2049] =")
    if len(finesine) != 10240:
        raise RuntimeError(f"expected 10240 finesine values, got {len(finesine)}")
    if len(tantoangle) != 2049:
        raise RuntimeError(f"expected 2049 tantoangle values, got {len(tantoangle)}")

    lines = [
        "let fineangles = 8192",
        "let angletofine_shift = 19",
        "let ang90 = 0x40000000",
        "let ang180 = 0x80000000",
        "let ang270 = 0xc0000000",
        "let sloperange = 2048",
        "let dbits = Fixed.fracbits - 11",
        "",
    ]
    lines.extend(emit_array("finesine", finesine))
    lines.append("")
    lines.extend(emit_array("tantoangle", tantoangle))
    lines.extend(
        [
            "",
            "let slope_div num den =",
            "  if den < 512 then sloperange",
            "  else",
            "    let ans = (num lsl 3) / (den lsr 8) in",
            "    if ans <= sloperange then ans else sloperange",
            "",
            "let uint32 value = Int64.logand (Int64.of_int value) 0xffffffffL",
            "",
            "let angle_to_fine angle =",
            "  Int64.to_int (Int64.shift_right_logical (uint32 angle) angletofine_shift)",
            "",
            "let fine_sine angle = finesine.(angle_to_fine angle)",
            "let fine_cosine angle = finesine.(angle_to_fine angle + (fineangles / 4))",
            "",
            "let point_to_angle x y =",
            "  if x = 0 && y = 0 then 0",
            "  else if x >= 0 then",
            "    if y >= 0 then",
            "      if x > y then tantoangle.(slope_div y x)",
            "      else ang90 - 1 - tantoangle.(slope_div x y)",
            "    else",
            "      let y = -y in",
            "      if x > y then -tantoangle.(slope_div y x)",
            "      else ang270 + tantoangle.(slope_div x y)",
            "  else",
            "    let x = -x in",
            "    if y >= 0 then",
            "      if x > y then ang180 - 1 - tantoangle.(slope_div y x)",
            "      else ang90 + tantoangle.(slope_div x y)",
            "    else",
            "      let y = -y in",
            "      if x > y then ang180 + tantoangle.(slope_div y x)",
            "      else ang270 - 1 - tantoangle.(slope_div x y)",
            "",
            "let point_to_angle2 x1 y1 x2 y2 = point_to_angle (x2 - x1) (y2 - y1)",
        ]
    )
    OUT.write_text("\n".join(lines) + "\n")


if __name__ == "__main__":
    main()
