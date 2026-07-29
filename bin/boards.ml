let tile_size = 36
let hex_width = Math.Hex.hex_width_int tile_size
let half_hex_width = hex_width / 2
let hex_height = Math.Hex.hex_height_int tile_size
let half_hex_height = hex_height / 2

let add_tile s id x y sz =
  Game.State.add_to_entities s
    (World.Entities.Entity.create_attributeless ~id ~parent:None ~order:0
       ~kind:World.Entities.EntityKind.Tile ~x ~y ~w:sz ~h:sz
       ~color:Raylib.Color.gray)

let linear_board (s : Game.State.t) len ~x_offset ~y_offset =
  let column_offset = 6 in
  Flow.Repeat.fold len s (fun s_row row ->
      let pair = row mod 2 = 0 in
      let pad_row = if pair then 0 else half_hex_width in
      let row_offset = if not pair then column_offset / 2 else 0 in
      let tile_y =
        y_offset + (row * hex_height)
        - (int_of_float (float_of_int hex_height *. 0.2) * row)
      in
      Flow.Repeat.fold len s_row (fun s_column column ->
          let pad_column = column * column_offset in
          let f_pad_x = pad_row + row_offset + pad_column in
          let tile_x = x_offset + (column * hex_width) + f_pad_x in
          add_tile s_column ((row * len) + column) tile_x tile_y tile_size))
