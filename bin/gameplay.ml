module Unit : Game.GameUnit = struct
  let get_centered_hex_row len =
    let h_rw = Raylib.get_render_width () / 2 in
    h_rw - (len * Boards.hex_width / 2)

  let create_offsetted_linear_board (s : Game.State.t) =
    let board_length = 5 in
    Boards.linear_board s board_length
      ~x_offset:(get_centered_hex_row board_length)
      ~y_offset:64

  let load (s : Game.State.t) =
    let ls = create_offsetted_linear_board s in
    { ls with ctx_state = Game.ContextsStates.Ongoing }

  let refresh (s : Game.State.t) =
    { s with ctx_state = Game.ContextsStates.Ongoing }

  let create_placeable_hexes (s : Game.State.t) =
    let amount = 5 and rh = Raylib.get_render_height () in
    let x_offset = get_centered_hex_row amount in
    let y = rh - Boards.hex_height in
    let ls =
      Flow.Repeat.fold amount s (fun updt_ls ind ->
          Game.State.add_to_entities updt_ls
            (World.Entities.Entity.create_with_attribute
               ~id:(List.length updt_ls.entities)
               ~kind:World.Entities.EntityKind.Hex
               ~attribute:
                 (World.Entities.EntityAttributes.get_random_attribute ())
               ~x:(x_offset + (Boards.hex_width * ind) + (ind * 16))
               ~y ~w:Boards.tile_size ~h:Boards.tile_size))
    in
    ls

  let update_placeable_hexes (s : Game.State.t) mouse_x mouse_y =
    match s.entity with
    | None ->
        let was_pressed =
          Raylib.is_mouse_button_pressed Raylib.MouseButton.Left
        in
        let entity =
          if was_pressed then
            List.find_opt
              (fun (en : World.Entities.Entity.t) ->
                en.kind = World.Entities.EntityKind.Hex
                && Math.Hex.point_in_hex_int mouse_x mouse_y en.x en.y en.w)
              s.entities
          else None
        in
        { s with entity }
    | Some selected ->
        let is_down = Raylib.is_mouse_button_down Raylib.MouseButton.Left in
        let entity =
          if is_down then Some { selected with x = mouse_x; y = mouse_y }
          else None (*@todo handle drop here*)
        in
        { s with entity }

  let ongoing (s : Game.State.t) =
    let mouse_pos = Raylib.get_mouse_position () in
    let mouse_x = Raylib.Vector2.x mouse_pos |> Math.Pixel.px_from_float
    and mouse_y = Raylib.Vector2.y mouse_pos |> Math.Pixel.px_from_float in
    let hexes =
      List.fold_left
        (fun acc (en : World.Entities.Entity.t) ->
          if en.kind = World.Entities.EntityKind.Hex then acc + 1 else acc)
        0 s.entities
    in
    let ls =
      if hexes = 0 then create_placeable_hexes s
      else update_placeable_hexes s mouse_x mouse_y
    in
    {
      ls with
      entities =
        List.map
          (fun (en : World.Entities.Entity.t) ->
            match en.kind with
            | World.Entities.EntityKind.Tile ->
                {
                  en with
                  color =
                    (if Math.Hex.point_in_hex_int mouse_x mouse_y en.x en.y en.w
                     then Raylib.Color.red
                     else Raylib.Color.gray);
                }
            | World.Entities.EntityKind.Hex -> en)
          ls.entities;
    }

  let update (s : Game.State.t) =
    match s.ctx_state with
    | Game.ContextsStates.Loading -> load s
    | Game.ContextsStates.Refresh -> refresh s
    | Game.ContextsStates.Ongoing -> ongoing s

  let draw (s : Game.State.t) =
    let vec2 = Raylib.Vector2.create 0. 0. in
    let selected_id =
      match s.entity with None -> -1 | Some selected -> selected.id
    in
    let draw = World.Entities.Entity.draw ~vec:vec2 in
    List.iter
      (fun (en : World.Entities.Entity.t) ->
        if en.id = selected_id then () else draw en)
      s.entities;
    match s.entity with None -> () | Some selected -> draw selected
end
