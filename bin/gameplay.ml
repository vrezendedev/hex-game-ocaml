module Unit : Game.GameUnit = struct
  let move_to_mouse_pos (e : World.Entities.Entity.t) =
    let mouse_pos = Raylib.get_mouse_position () in
    let mouse_x = Raylib.Vector2.x mouse_pos
    and mouse_y = Raylib.Vector2.y mouse_pos in
    World.Entities.Entity.move_to e (int_of_float mouse_x)
      (int_of_float mouse_y)

  let create_hex id children attribute interactable x y =
    World.Entities.Entity.create_with_attribute ~id ~children
      ~kind:World.Entities.EntityKind.Hex ~attribute ~interactable ~x ~y
      ~w:Boards.tile_radius ~h:Boards.tile_radius

  let add_hex s children attribute interactable x y =
    Game.State.add_to_available s
      (create_hex (List.length s.availables) children attribute interactable x y)

  let create_childless_hex_stack s x y =
    add_hex s None
      (World.Entities.EntityAttributes.get_random_attribute ())
      true x y

  let create_kindred_hex_stack s x y amount =
    let children_y_offset = -5 and children_count = amount - 1 in
    let attributes =
      if Raylib.get_random_value 0 1 = 0 then
        let attribute =
          World.Entities.EntityAttributes.get_random_attribute ()
        in
        Array.make amount attribute
      else
        Array.init amount (fun _ ->
            World.Entities.EntityAttributes.get_random_attribute ())
    in
    let children =
      Some
        (List.init children_count (fun i ->
             create_hex i None attributes.(i) false x
               (y + ((i + 1) * children_y_offset))))
    in
    add_hex s children attributes.(children_count) true x y

  let create_hex_stack s x y =
    let amount = Raylib.get_random_value 1 4 in
    match amount with
    | 1 -> create_childless_hex_stack s x y
    | _ -> create_kindred_hex_stack s x y amount

  let create_availables (s : Game.State.t) =
    let x_offset_per_hex = 12 in
    let x = Boards.hex_width
    and y = Raylib.get_render_height () - Boards.hex_height in
    Flow.Repeat.fold 5 s (fun s i ->
        let final_x = x + (i * Boards.hex_width) + (i * x_offset_per_hex) in
        create_hex_stack s final_x y)

  let get_selected_entity lst =
    let mouse_pos = Raylib.get_mouse_position () in
    let mouse_x = Raylib.Vector2.x mouse_pos
    and mouse_y = Raylib.Vector2.y mouse_pos in
    let is_hovered = World.Entities.Entity.is_hovered ~mouse_x ~mouse_y in
    List.find_opt is_hovered lst

  let attempt_to_place_hex (s : Game.State.t) = { s with focused_entity = None }

  let handle_availables (s : Game.State.t) =
    match s.focused_entity with
    | Some focused ->
        if Raylib.is_mouse_button_down Raylib.MouseButton.Left then
          { s with focused_entity = Some (move_to_mouse_pos focused) }
        else attempt_to_place_hex s
    | None ->
        if Raylib.is_mouse_button_pressed Raylib.MouseButton.Left then
          { s with focused_entity = get_selected_entity s.availables }
        else s

  let update_availables (s : Game.State.t) =
    if List.length s.availables = 0 then create_availables s
    else handle_availables s

  let update_board_colors (s : Game.State.t) lst =
    let mouse_pos = Raylib.get_mouse_position () in
    let mouse_x = Raylib.Vector2.x mouse_pos
    and mouse_y = Raylib.Vector2.y mouse_pos in
    let colored =
     fun (en : World.Entities.Entity.t) ->
      let is_hovered = World.Entities.Entity.is_hovered en ~mouse_x ~mouse_y in
      match s.focused_entity with
      | Some _ ->
          if is_hovered && World.Entities.Entity.get_children_count en = 0 then
            { en with color = Raylib.Color.red }
          else { en with color = Raylib.Color.gray }
      | None ->
          {
            en with
            color = (if is_hovered then Raylib.Color.red else Raylib.Color.gray);
          }
    in
    let board = Some (List.map colored lst) in
    { s with board }

  let update_board (s : Game.State.t) =
    match s.board with
    | Some lst -> update_board_colors s lst
    | None ->
        let length = 5 in
        let x_offset = Boards.hex_width
        and y_offset = Boards.get_board_centralized_y length in
        Boards.square_board s length ~x_offset ~y_offset

  let load (s : Game.State.t) = update_board s |> Game.State.to_ongoing

  let refresh (s : Game.State.t) = Game.State.to_ongoing s

  let ongoing (s : Game.State.t) = update_availables s |> update_board

  let update (s : Game.State.t) =
    match s.ctx_state with
    | Game.ContextsStates.Loading -> load s
    | Game.ContextsStates.Refresh -> refresh s
    | Game.ContextsStates.Ongoing -> ongoing s

  let draw_board draw board =
    match board with Some lst -> List.iter draw lst | None -> ()

  let draw_availables draw availables =
    List.map
      (fun (e : World.Entities.Entity.t) ->
        match e.children with Some children -> e :: children | None -> [ e ])
      availables
    |> List.flatten |> List.rev |> List.iter draw

  let draw (s : Game.State.t) =
    let vec2 = Raylib.Vector2.create 0. 0. in
    let draw = World.Entities.Entity.draw ~vec:vec2 in
    draw_board draw s.board;
    match s.focused_entity with
    | Some focused ->
        let is_not_same = World.Entities.Entity.is_not_same ~ea:focused in
        let availables_filtered = List.filter is_not_same s.availables in
        draw_availables draw availables_filtered;
        draw focused
    | None -> draw_availables draw s.availables
end
