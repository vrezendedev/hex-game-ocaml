let tile_radius = 36

let hex_width = Math.Hex.hex_width_int tile_radius

let half_hex_width = hex_width / 2

let hex_height = Math.Hex.hex_height_int tile_radius

let half_hex_height = hex_height / 2

let get_board_centralized_x len =
  (Raylib.get_render_width () / 2) - (hex_width * len / 2)

let get_board_centralized_y len =
  (Raylib.get_render_height () / 2) - (hex_height * len / 2)

let add_tile s id x y radius =
  Game.State.add_to_board s
    (World.Entities.Entity.create_without_attribute ~id ~children:None
       ~interactable:true ~kind:World.Entities.EntityKind.Tile ~x ~y ~w:radius
       ~h:radius ~color:Raylib.Color.gray)

let square_board (s : Game.State.t) len ~x_offset ~y_offset =
  let column_offset = 6 in
  let s =
    Flow.Repeat.fold len s (fun s_row row ->
        let is_even = row mod 2 = 0 in
        let pad_row = if is_even then 0 else half_hex_width in
        let row_offset = if not is_even then column_offset / 2 else 0 in
        let tile_y =
          y_offset + (row * hex_height)
          - (int_of_float (float_of_int hex_height *. 0.2) * row)
        in
        Flow.Repeat.fold len s_row (fun s_column column ->
            let pad_column = column * column_offset in
            let f_pad_x = pad_row + row_offset + pad_column in
            let tile_x = x_offset + (column * hex_width) + f_pad_x in
            add_tile s_column ((row * len) + column) tile_x tile_y tile_radius))
  in
  { s with board_length = len }
