open Raylib
open Math.Pixel

let setup () =
  set_config_flags Raylib.ConfigFlags.window_resizable;
  init_window 800 450 "hex-rpg";
  set_target_fps 60;
  Game.State.create_state Game.Contexts.Menu

let update (s : Game.State.t) =
  let s = if Raylib.is_window_resized () then Game.State.to_refresh s else s in
  match s.ctx with
  | Menu -> Menu.Unit.update s
  | Gameplay -> Gameplay.Unit.update s

let draw (s : Game.State.t) =
  begin_drawing ();
  clear_background Color.raywhite;
  draw_text
    (Printf.sprintf "FPS:%d" (get_fps ()))
    (Raylib.get_render_width () - 64)
    2 18 Color.black;
  (match s.ctx with
  | Menu -> Menu.Unit.draw s
  | Gameplay -> Gameplay.Unit.draw s);
  end_drawing ()

let rec loop (s : Game.State.t) =
  if window_should_close () then close_window ()
  else
    let s = update s in
    draw s;
    loop s

let () = setup () |> loop
