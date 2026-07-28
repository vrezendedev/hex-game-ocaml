open Raylib

let hex pos sz ?(rot : float = Math.Hex.default_rot) cl =
  draw_poly pos 6 sz rot cl

let hex_line pos sz ?(rot : float = Math.Hex.default_rot) cl =
  draw_poly_lines pos 6 sz rot cl
