module ElementsKind = struct
  type t = Button
end

module ElementsState = struct
  type t = Idle | Hovered | Pressed
end

module Element = struct
  type t = {
    kind : ElementsKind.t;
    x : int;
    y : int;
    w : int;
    h : int;
    color : Raylib.Color.t;
    label : string option;
    font_size : int;
    font_color : Raylib.Color.t;
    label_width : int;
    label_height : int;
    state : ElementsState.t;
  }

  let get_label_size fnt txt sz sp =
    match txt with
    | Some str -> Raylib.measure_text_ex fnt str sz sp
    | None -> Raylib.Vector2.zero ()

  let get_centralized e_pos e_length lb_size =
    e_pos + (e_length / 2) - (lb_size / 2)

  let get_left e = e.x

  let get_right e = e.x + e.w

  let get_top e = e.y

  let get_bottom e = e.y + e.h

  let is_hovering x y e =
    x >= get_left e && x <= get_right e && y >= get_top e && y <= get_bottom e

  let create_labeled ~kind ~x ~y ~w ~h ~color ~label ~font_size ~font_color =
    let text_size =
      get_label_size
        (Raylib.get_font_default ())
        label (float_of_int font_size) 1.
    in
    {
      kind;
      x;
      y;
      w;
      h;
      color;
      label;
      font_size;
      font_color;
      label_width = Raylib.Vector2.x text_size |> int_of_float;
      label_height = Raylib.Vector2.y text_size |> int_of_float;
      state = Idle;
    }

  let create ~kind ~x ~y ~w ~h ~color =
    create_labeled ~kind ~x ~y ~w ~h ~color ~label:None ~font_size:0
      ~font_color:Raylib.Color.white

  let get_element_pressed lst =
    if Raylib.is_mouse_button_released Raylib.MouseButton.Left then
      List.find_opt (fun el -> el.state = ElementsState.Pressed) lst
    else None

  let any_element_hovered lst =
    List.exists
      (fun el ->
        match el.state with
        | ElementsState.Idle -> false
        | ElementsState.Hovered | ElementsState.Pressed -> true)
      lst

  let get_button_states lst pressed mouse_x mouse_y =
    List.map
      (fun el ->
        match el.kind with
        | ElementsKind.Button when is_hovering mouse_x mouse_y el ->
            if pressed || el.state = ElementsState.Pressed then
              { el with state = ElementsState.Pressed }
            else { el with state = ElementsState.Hovered }
        | ElementsKind.Button -> { el with state = ElementsState.Idle })
      lst

  let draw el =
    match el.kind with
    | Button -> (
        let f_color =
          match el.state with Idle -> 0.25 | Hovered -> 0.7 | Pressed -> 1.
        in
        Raylib.draw_rectangle el.x el.y el.w el.h
          (Raylib.color_alpha el.color f_color);
        match el.label with
        | Some txt ->
            Raylib.draw_text txt
              (get_centralized el.x el.w el.label_width)
              (get_centralized el.y el.h el.label_height)
              el.font_size el.font_color
        | None -> ())
end
