open Raylib

let set_x_y vec x y =
  Vector2.set_x vec x;
  Vector2.set_y vec y

let set_x_y_from_int vec x y =
  Vector2.set_x vec (float_of_int x);
  Vector2.set_y vec (float_of_int y)
