module Unit : Game.GameUnit = struct
  let children_y_offset = -5

  let availables_count = 5

  let availables_x_gap = 12

  let board_length = 5

  let min_stack_size = 1

  let max_stack_size = 4

  let board_hover_color = Raylib.Color.red

  let board_idle_color = Raylib.Color.darkgray

  let spawn_child_y base_y i = base_y + ((i + 1) * children_y_offset)

  let expanded_child_y base_y i = base_y - (children_y_offset * i)

  let mouse_xy () =
    let pos = Raylib.get_mouse_position () in
    (Raylib.Vector2.x pos, Raylib.Vector2.y pos)

  let coin_flip () = Raylib.get_random_value 0 1 = 0

  let drop_focus (s : Game.State.t) = { s with focused_entity = None }

  let move_to_mouse_pos (e : World.Entities.Entity.t) =
    let mouse_x, mouse_y = mouse_xy () in
    World.Entities.Entity.move_to e
      ~x:(Math.Pixel.px_from_float mouse_x)
      ~y:(Math.Pixel.px_from_float mouse_y)

  let get_hovered_entity lst =
    let mouse_x, mouse_y = mouse_xy () in
    List.find_opt (World.Entities.Entity.is_hovered ~mouse_x ~mouse_y) lst

  let create_hex ~id ~children ~attribute ~interactable ~x ~y =
    World.Entities.Entity.create_with_attribute ~id ~children
      ~kind:World.Entities.EntityKind.Hex ~attribute ~interactable ~x ~y
      ~w:Boards.tile_radius ~h:Boards.tile_radius

  let add_hex (s : Game.State.t) ~children ~attribute ~interactable ~x ~y =
    Game.State.add_to_available s
      (create_hex ~id:(List.length s.availables) ~children ~attribute
         ~interactable ~x ~y)

  let create_childless_hex_stack s x y =
    add_hex s ~children:None
      ~attribute:(World.Entities.EntityAttributes.get_random_attribute ())
      ~interactable:true ~x ~y

  let create_kindred_hex_stack s x y amount =
    let children_count = amount - 1 in
    let attribute_at =
      if coin_flip () then
        let attribute =
          World.Entities.EntityAttributes.get_random_attribute ()
        in
        fun () -> attribute
      else World.Entities.EntityAttributes.get_random_attribute
    in
    let children =
      List.init children_count (fun i ->
          create_hex ~id:i ~children:None ~attribute:(attribute_at ())
            ~interactable:false ~x ~y:(spawn_child_y y i))
    in
    add_hex s ~children:(Some children) ~attribute:(attribute_at ())
      ~interactable:true ~x ~y

  let create_hex_stack s x y =
    let amount = Raylib.get_random_value min_stack_size max_stack_size in
    if amount <= 1 then create_childless_hex_stack s x y
    else create_kindred_hex_stack s x y amount

  let create_availables (s : Game.State.t) =
    let x = Boards.hex_width
    and y = Raylib.get_render_height () - Boards.hex_height in
    Flow.Repeat.fold availables_count s (fun s i ->
        let final_x = x + (i * (Boards.hex_width + availables_x_gap)) in
        create_hex_stack s final_x y)

  let hovered_tile (s : Game.State.t) =
    Option.bind s.board (fun board ->
        get_hovered_entity board |> Option.map (fun tile -> (board, tile)))

  let stack_onto_tile (tile : World.Entities.Entity.t)
      (focused : World.Entities.Entity.t) =
    let stack =
      match focused.children with
      | Some children -> focused :: children
      | None -> [ focused ]
    in
    let placed =
      List.mapi
        (fun i en ->
          let moved =
            World.Entities.Entity.move_to { en with id = i } ~x:tile.x ~y:tile.y
          in
          World.Entities.Entity.set_interactable moved false)
        stack
    in
    { tile with children = Some placed }

  let attempt_to_place_hex (s : Game.State.t) focused =
    match hovered_tile s with
    | Some (board, tile) when World.Entities.Entity.get_children_count tile = 0
      ->
        let tile_as_parent = stack_onto_tile tile focused in
        let is_same = World.Entities.Entity.is_same ~ea:tile_as_parent in
        let availables =
          List.filter
            (World.Entities.Entity.is_not_same ~ea:focused)
            s.availables
        in
        let board =
          List.map (fun en -> if is_same en then tile_as_parent else en) board
        in
        { s with availables; board = Some board; focused_entity = None }
    | _ -> drop_focus s

  let attempt_to_merge (s : Game.State.t) =
    match hovered_tile s with Some (_board, _tile) -> s | None -> s

  let handle_availables (s : Game.State.t) =
    match s.focused_entity with
    | Some focused ->
        if Raylib.is_mouse_button_down Raylib.MouseButton.Left then
          { s with focused_entity = Some (move_to_mouse_pos focused) }
        else attempt_to_place_hex s focused
    | None ->
        if Raylib.is_mouse_button_pressed Raylib.MouseButton.Left then
          { s with focused_entity = get_hovered_entity s.availables }
        else s

  let update_availables (s : Game.State.t) =
    match s.availables with
    | [] -> create_availables s
    | _ -> handle_availables s

  let expand_children (tile : World.Entities.Entity.t) children =
    List.mapi
      (fun i (child : World.Entities.Entity.t) ->
        { child with y = expanded_child_y tile.y i })
      children

  let collapse_children (tile : World.Entities.Entity.t) children =
    List.map
      (fun (child : World.Entities.Entity.t) ->
        if child.x <> tile.x || child.y <> tile.y then
          World.Entities.Entity.move_to child ~x:tile.x ~y:tile.y
        else child)
      children

  let restack_children ~hovered (tile : World.Entities.Entity.t) =
    match tile.children with
    | None -> tile
    | Some children ->
        let children =
          if hovered then expand_children tile children
          else collapse_children tile children
        in
        { tile with children = Some children }

  let refresh_board (s : Game.State.t) board =
    let mouse_x, mouse_y = mouse_xy () in
    let placing = Option.is_some s.focused_entity in
    let update_tile (en : World.Entities.Entity.t) =
      let hovered = World.Entities.Entity.is_hovered en ~mouse_x ~mouse_y in
      let highlight =
        hovered
        && ((not placing) || World.Entities.Entity.get_children_count en = 0)
      in
      let en =
        {
          en with
          color = (if highlight then board_hover_color else board_idle_color);
        }
      in
      if placing then en else restack_children ~hovered en
    in
    { s with board = Some (List.map update_tile board) }

  let init_board (s : Game.State.t) =
    let x_offset = Boards.hex_width
    and y_offset = Boards.get_board_centralized_y board_length in
    Boards.square_board s board_length ~x_offset ~y_offset

  let update_board (s : Game.State.t) =
    match s.board with
    | Some board -> refresh_board s board
    | None -> init_board s

  let load (s : Game.State.t) = update_board s |> Game.State.to_ongoing

  let refresh (s : Game.State.t) = Game.State.to_ongoing s

  let ongoing (s : Game.State.t) = update_availables s |> update_board

  let update (s : Game.State.t) =
    match s.ctx_state with
    | Game.ContextsStates.Loading -> load s
    | Game.ContextsStates.Refresh -> refresh s
    | Game.ContextsStates.Ongoing -> ongoing s

  let draw_board draw board = Option.iter (List.iter draw) board

  let stack_entities (e : World.Entities.Entity.t) =
    match e.children with Some children -> e :: children | None -> [ e ]

  let draw_availables draw availables =
    availables |> List.concat_map stack_entities |> List.rev |> List.iter draw

  let draw (s : Game.State.t) =
    let origin = Raylib.Vector2.create 0. 0. in
    let draw_entity = World.Entities.Entity.draw ~vec:origin in
    draw_board draw_entity s.board;
    match s.focused_entity with
    | Some focused ->
        s.availables
        |> List.filter (World.Entities.Entity.is_not_same ~ea:focused)
        |> draw_availables draw_entity;
        draw_entity focused
    | None -> draw_availables draw_entity s.availables
end
