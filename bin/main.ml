open Raylib
open Math.Pixel

let setup () =
  set_config_flags Raylib.ConfigFlags.window_resizable;
  init_window 800 450 "hex-rpg";
  set_target_fps 60;
  Game.State.create_state Game.Contexts.Menu

let update (s : Game.State.t) =
  let ls =
    {
      s with
      ctx_state =
        (if Raylib.is_window_resized () then Game.ContextsStates.Refresh
         else s.ctx_state);
    }
  in
  match s.ctx with
  | Menu -> Menu.Unit.update ls
  | Gameplay -> Gameplay.Unit.update ls

let draw (s : Game.State.t) =
  begin_drawing ();
  clear_background Color.raywhite;
  draw_text (Printf.sprintf "FPS:%d" (get_fps ())) 2 2 18 Color.black;
  (match s.ctx with
  | Menu -> Menu.Unit.draw s
  | Gameplay -> Gameplay.Unit.draw s);
  end_drawing ()

let rec loop (s : Game.State.t) =
  if window_should_close () then close_window ()
  else
    let ls = update s in
    draw ls;
    loop ls

let () = setup () |> loop
