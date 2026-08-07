module Unit : Game.GameUnit = struct
  let buttons_amount = 1

  let get_menu_button_label = function 0 -> Some "Play" | _ -> None

  let load (s : Game.State.t) =
    let rw = Raylib.get_render_width () / 2
    and btn_w = 96
    and btn_h = 32
    and padding_h = 32 in
    let pos_x = rw - (btn_w / 2) in

    let add_button updt_s i =
      Game.State.add_to_ui updt_s
        (World.Ui.Element.create_labeled ~kind:World.Ui.ElementsKind.Button
           ~x:pos_x
           ~y:(padding_h + (i * (btn_h + padding_h)))
           ~w:btn_w ~h:btn_h ~color:Raylib.Color.gray
           ~label:(get_menu_button_label i) ~font_size:16
           ~font_color:Raylib.Color.white)
    in
    Flow.Repeat.fold buttons_amount s add_button |> Game.State.to_ongoing

  let refresh (s : Game.State.t) = Game.State.reset_ui s |> load

  let on_menu_button_pressed (el : World.Ui.Element.t) s =
    Raylib.set_mouse_cursor Raylib.MouseCursor.Default;
    match el.label with
    | Some txt -> (
        match txt with
        | "Play" -> Game.State.create_state Game.Contexts.Gameplay
        | _ -> { s with pressed_element = None })
    | _ -> { s with pressed_element = None }

  let update_menu_buttons (s : Game.State.t) =
    let pressed = Raylib.is_mouse_button_pressed Raylib.MouseButton.Left
    and mouse_pos = Raylib.get_mouse_position () in
    let mouse_x = Raylib.Vector2.x mouse_pos |> Math.Pixel.px_from_float
    and mouse_y = Raylib.Vector2.y mouse_pos |> Math.Pixel.px_from_float in
    let elements =
      World.Ui.Element.get_button_states s.elements pressed mouse_x mouse_y
    in
    let pressed_element = World.Ui.Element.get_element_pressed elements in
    let mouse_cursor =
      if World.Ui.Element.any_element_hovered elements then
        Raylib.MouseCursor.Pointing_hand
      else Raylib.MouseCursor.Default
    in
    Raylib.set_mouse_cursor mouse_cursor;
    { s with pressed_element; elements }

  let ongoing (s : Game.State.t) =
    match s.pressed_element with
    | Some focused -> on_menu_button_pressed focused s
    | None -> update_menu_buttons s

  let update (s : Game.State.t) =
    match s.ctx_state with
    | Game.ContextsStates.Loading -> load s
    | Game.ContextsStates.Refresh -> refresh s
    | Game.ContextsStates.Ongoing -> ongoing s

  let draw (s : Game.State.t) = List.iter World.Ui.Element.draw s.elements
end
