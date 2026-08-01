module Unit : Game.GameUnit = struct
  let create_hex id children attribute x y =
    World.Entities.Entity.create_with_attribute ~id ~children
      ~kind:World.Entities.EntityKind.Hex ~attribute ~x ~y ~w:Boards.tile_radius
      ~h:Boards.tile_radius

  let add_hex s children attribute x y =
    Game.State.add_to_available s
      (create_hex (List.length s.availables) children attribute x y)

  let create_childless_hex_stack s x y =
    add_hex s None (World.Entities.EntityAttributes.get_random_attribute ()) x y

  let create_kindred_hex_stack s x y amount =
    let children_count = amount - 1 in
    let y_offset = 5 in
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
             create_hex i None attributes.(i) x (y + ((i + 1) * y_offset))))
    in
    add_hex s children attributes.(children_count) x y

  let create_hex_stack s x y =
    let amount = Raylib.get_random_value 1 4 in
    match amount with
    | 1 -> create_childless_hex_stack s x y
    | _ -> create_kindred_hex_stack s x y amount

  let update_availables (s : Game.State.t) =
    if List.length s.availables = 0 then
      let x_offset_per_hex = 12 in
      let x = Boards.hex_width
      and y = Raylib.get_render_height () - Boards.hex_height in
      Flow.Repeat.fold 5 s (fun s i ->
          let final_x = x + (i * Boards.hex_width) + (i * x_offset_per_hex) in
          create_hex_stack s final_x y)
    else s

  let update_board_colors (s : Game.State.t) lst =
    let pos = Raylib.get_mouse_position () in
    let x = Raylib.Vector2.x pos in
    let y = Raylib.Vector2.y pos in
    let colored =
     fun (en : World.Entities.Entity.t) ->
      {
        en with
        color =
          (if World.Entities.Entity.is_hovered en x y then Raylib.Color.red
           else Raylib.Color.gray);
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

  let draw_available draw available = List.iter draw available

  let draw (s : Game.State.t) =
    let vec2 = Raylib.Vector2.create 0. 0. in
    let draw = World.Entities.Entity.draw ~vec:vec2 in
    draw_board draw s.board;
    draw_available draw s.availables
end
