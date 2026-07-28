open Raylib

let default_rot = 30.
let hex_inradius r = sqrt 3. /. 2. *. r

let hex_width ?(rot = default_rot) r =
  let a = Float.rem rot 60. in
  let a = if a < 0. then a +. 60. else a in
  2. *. r *. cos (Geometry.deg_to_rad (Float.min a (60. -. a)))

let hex_height ?(rot = default_rot) r = hex_width ~rot:(rot +. 90.) r

let hex_width_int ?(rot = default_rot) r =
  Pixel.px_from_float (hex_width ~rot (float_of_int r))

let hex_height_int ?(rot = default_rot) r =
  Pixel.px_from_float (hex_width ~rot:(rot +. 90.) (float_of_int r))

let point_in_hex ?(rot = default_rot) px py x y r =
  let dx = px -. x and dy = py -. y in
  let a = hex_inradius r in
  let within k =
    let th = Geometry.deg_to_rad (rot +. 30. +. (60. *. float_of_int k)) in
    Float.abs ((dx *. cos th) +. (dy *. sin th)) <= a
  in
  within 0 && within 1 && within 2

let point_in_hex_int ?(rot = default_rot) px py x y r =
  point_in_hex ~rot (float_of_int px) (float_of_int py) (float_of_int x)
    (float_of_int y) (float_of_int r)

let hex_to_axial ind cols =
  let col = ind mod cols and row = ind / cols in
  (col - ((row - (row land 1)) / 2), row)

let hex_distance a b cols =
  let q1, r1 = hex_to_axial a cols and q2, r2 = hex_to_axial b cols in
  let dq = q1 - q2 and dr = r1 - r2 in
  (abs dq + abs dr + abs (dq + dr)) / 2

let are_neighbors_hexes a b cols = hex_distance a b cols = 1
