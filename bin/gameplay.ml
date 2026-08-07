module Unit : Game.GameUnit = struct
  let children_y_offset = -5

  let placeables_count = 5

  let placeables_x_gap = 12

  let board_columns = 5

  let min_placeables_stack_size = 1

  let max_placeables_stack_size = 4

  let max_stack_size_to_clear = 10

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
      (create_hex ~id:(List.length s.placeables) ~children ~attribute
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
    let amount =
      Raylib.get_random_value min_placeables_stack_size
        max_placeables_stack_size
    in
    if amount <= 1 then create_childless_hex_stack s x y
    else create_kindred_hex_stack s x y amount

  let create_placeables (s : Game.State.t) =
    let x = Boards.hex_width
    and y = Raylib.get_render_height () - Boards.hex_height in
    Flow.Repeat.fold placeables_count s (fun s i ->
        let final_x = x + (i * (Boards.hex_width + placeables_x_gap)) in
        create_hex_stack s final_x y)

  let hovered_tile (s : Game.State.t) =
    Option.bind s.board (fun board ->
        get_hovered_entity board |> Option.map (fun tile -> (board, tile)))

  let get_focused_stack (focused : World.Entities.Entity.t) =
    match focused.children with
    | Some children -> focused :: children
    | None -> [ focused ]

  let stack_onto_tile (tile : World.Entities.Entity.t)
      (stack : World.Entities.Entity.t list) =
    let placed =
      List.mapi
        (fun i en ->
          let moved =
            World.Entities.Entity.move_to { en with id = i } ~x:tile.x ~y:tile.y
          in
          World.Entities.Entity.set_interactable moved false)
        (Collections.Lst.append_opt tile.children stack)
    in
    { tile with children = Some placed }

  let attempt_to_place_hex (s : Game.State.t) focused =
    match hovered_tile s with
    | Some (board, tile) when World.Entities.Entity.get_children_count tile = 0
      ->
        let tile_as_parent = stack_onto_tile tile (get_focused_stack focused) in
        let is_same = World.Entities.Entity.is_same ~ea:tile_as_parent in
        let placeables =
          List.filter
            (World.Entities.Entity.is_not_same ~ea:focused)
            s.placeables
        in
        let board =
          List.map (fun en -> if is_same en then tile_as_parent else en) board
        in
        ( Some tile_as_parent,
          { s with placeables; board = Some board; focused_entity = None } )
    | _ -> (None, drop_focus s)

  let contains_multiple_attributes (en : World.Entities.Entity.t) =
    match en.children with
    | None -> false
    | Some _ ->
        World.Entities.Entity.map_children_attributes en
        |> Collections.Lst.are_all_equal |> not

  let find_neighbors_of_attribute en board cols att =
    let of_attribute (e : World.Entities.Entity.t) =
      match e.children with
      | Some children ->
          (not (contains_multiple_attributes e))
          && (List.hd children).attribute = att
      | None -> false
    in
    Boards.get_neighbors en board cols |> List.filter of_attribute

  let get_children_of_attribute children att =
    let of_attribute (e : World.Entities.Entity.t) = e.attribute = att in
    ( List.take_while of_attribute children,
      List.drop_while of_attribute children )

  let get_hd_attribute children =
    List.hd children |> World.Entities.Entity.get_entity_attribute

  let attempt_transfer_to_neighbor (tile : World.Entities.Entity.t) board
      (s : Game.State.t) =
    match tile.children with
    | Some children -> begin
        let target_attribute = get_hd_attribute children in
        let neighbors =
          find_neighbors_of_attribute tile board board_columns target_attribute
        in
        match neighbors with
        | [] -> s
        | _ ->
            let by_children_count (a : World.Entities.Entity.t)
                (b : World.Entities.Entity.t) =
              compare
                (World.Entities.Entity.get_children_count a)
                (World.Entities.Entity.get_children_count b)
            in
            let target_neighbor =
              List.sort by_children_count neighbors |> List.hd
            in
            let stack, rest =
              get_children_of_attribute children target_attribute
            in
            let from_tile =
              { tile with children = (if rest = [] then None else Some rest) }
            in
            let to_tile = stack_onto_tile target_neighbor stack in
            let board =
              Some
                (List.map
                   (fun en ->
                     let is_same = World.Entities.Entity.is_same ~ea:en in
                     if is_same from_tile then from_tile
                     else if is_same to_tile then to_tile
                     else en)
                   board)
            in
            { s with board }
      end
    | None -> s

  let attempt_transfer_from_neighbors (tile : World.Entities.Entity.t) board
      (s : Game.State.t) =
    match tile.children with
    | Some children ->
        let target_attribute = get_hd_attribute children in
        let neighbors = Boards.get_neighbors tile board board_columns in
        let is_placed = World.Entities.Entity.is_same ~ea:tile in
        List.fold_left
          (fun (updt_state : Game.State.t) (neighbor : World.Entities.Entity.t)
             ->
            match (updt_state.board, neighbor.children) with
            | Some updt_board, Some neighbor_children -> begin
                let updt_tile = List.find is_placed updt_board in
                match
                  get_children_of_attribute neighbor_children target_attribute
                with
                | [], _ -> updt_state
                | stack, rest ->
                    let (from_tile : World.Entities.Entity.t) =
                      {
                        neighbor with
                        children = (if rest = [] then None else Some rest);
                      }
                    in
                    let to_tile = stack_onto_tile updt_tile stack in
                    let is_neighbor =
                      World.Entities.Entity.is_same ~ea:neighbor
                    in
                    let new_board =
                      Some
                        (List.map
                           (fun en ->
                             if is_neighbor en then from_tile
                             else if is_placed en then to_tile
                             else en)
                           updt_board)
                    in
                    { updt_state with board = new_board }
              end
            | _ -> updt_state)
          s neighbors
    | None -> s

  let attempt_to_merge (tile : World.Entities.Entity.t option)
      (s : Game.State.t) =
    match (tile, s.board) with
    | Some tile, Some board ->
        if contains_multiple_attributes tile then
          attempt_transfer_to_neighbor tile board s
        else attempt_transfer_from_neighbors tile board s
    | _ -> s

  let handle_placeables (s : Game.State.t) =
    match s.focused_entity with
    | Some focused ->
        if Raylib.is_mouse_button_down Raylib.MouseButton.Left then
          { s with focused_entity = Some (move_to_mouse_pos focused) }
        else
          let tile, state = attempt_to_place_hex s focused in
          attempt_to_merge tile state
    | None ->
        if Raylib.is_mouse_button_pressed Raylib.MouseButton.Left then
          { s with focused_entity = get_hovered_entity s.placeables }
        else s

  let attempt_to_clear_stack (s : Game.State.t) =
    match s.board with
    | Some board ->
        let board =
          Some
            (List.map
               (fun en ->
                 if
                   World.Entities.Entity.get_children_count en
                   < max_stack_size_to_clear
                 then en
                 else if not (contains_multiple_attributes en) then
                   match en.children with
                   | Some children -> { en with children = None }
                   | None -> en
                 else en)
               board)
        in
        { s with board }
    | None -> s

  let update_placeables (s : Game.State.t) =
    match s.placeables with
    | [] -> create_placeables s
    | _ -> handle_placeables s |> attempt_to_clear_stack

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

  let are_any_tile_available (s : Game.State.t) =
    match s.board with
    | Some board ->
        let is_available (e : World.Entities.Entity.t) =
          match e.children with
          | Some (_ :: _) -> false
          | None | Some [] -> true
        in
        List.exists is_available board
    | None -> false

  let update_game_conditions (s : Game.State.t) =
    if are_any_tile_available s then s
    else Game.State.create_state Game.Contexts.Menu

  let init_board (s : Game.State.t) =
    let x_offset = Boards.hex_width
    and y_offset = Boards.get_board_centralized_y board_columns in
    Boards.square_board s board_columns ~x_offset ~y_offset

  let update_board (s : Game.State.t) =
    match s.board with
    | Some board -> refresh_board s board
    | None -> init_board s

  let load (s : Game.State.t) = update_board s |> Game.State.to_ongoing

  let refresh (s : Game.State.t) = Game.State.to_ongoing s

  let ongoing (s : Game.State.t) =
    update_placeables s |> update_board |> update_game_conditions

  let update (s : Game.State.t) =
    match s.ctx_state with
    | Game.ContextsStates.Loading -> load s
    | Game.ContextsStates.Refresh -> refresh s
    | Game.ContextsStates.Ongoing -> ongoing s

  let draw_board draw board = Option.iter (List.iter draw) board

  let stack_entities (e : World.Entities.Entity.t) =
    match e.children with Some children -> e :: children | None -> [ e ]

  let draw_placeables draw placeables =
    placeables |> List.concat_map stack_entities |> List.rev |> List.iter draw

  let draw (s : Game.State.t) =
    let origin = Raylib.Vector2.create 0. 0. in
    let draw_entity = World.Entities.Entity.draw ~vec:origin in
    draw_board draw_entity s.board;
    match s.focused_entity with
    | Some focused ->
        s.placeables
        |> List.filter (World.Entities.Entity.is_not_same ~ea:focused)
        |> draw_placeables draw_entity;
        draw_entity focused
    | None -> draw_placeables draw_entity s.placeables
end
