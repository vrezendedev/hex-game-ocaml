open Raylib

let hex c r ?(rot : float = Math.Hex.default_rot) cl = draw_poly c 6 r rot cl

let hex_line c r ?(rot : float = Math.Hex.default_rot) cl =
  draw_poly_lines c 6 r rot cl
