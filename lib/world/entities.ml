module EntityKind = struct
  type t = Tile | Hex
end

module EntityAttributes = struct
  type t =
    | Invalid
    | Strength
    | Dexterity
    | Constitution
    | Intelligence
    | Wisdom
    | Charisma

  let all =
    [| Strength; Dexterity; Constitution; Intelligence; Wisdom; Charisma |]

  let str_color = Raylib.Color.create 192 64 0 255

  let dex_color = Raylib.Color.create 173 235 0 255

  let con_color = Raylib.Color.create 227 11 93 255

  let int_color = Raylib.Color.create 49 130 187 255

  let wis_color = Raylib.Color.create 153 102 204 255

  let cha_color = Raylib.Color.create 255 238 140 255

  let get_attribute_color = function
    | Invalid -> Raylib.Color.white
    | Strength -> str_color
    | Dexterity -> dex_color
    | Constitution -> con_color
    | Intelligence -> int_color
    | Wisdom -> wis_color
    | Charisma -> cha_color

  let get_random_attribute () =
    all.(Raylib.get_random_value 0 (Array.length all - 1))
end

module Entity = struct
  type t = {
    id : int;
    children : t list option;
    kind : EntityKind.t;
    attribute : EntityAttributes.t;
    interactable : bool;
    x : int;
    y : int;
    w : int;
    h : int;
    color : Raylib.Color.t;
  }

  let create ~id ~kind ~children ~attribute ~interactable ~x ~y ~w ~h ~color =
    { id; kind; children; interactable; attribute; x; y; w; h; color }

  let create_with_attribute ~id ~children ~kind ~attribute ~interactable ~x ~y
      ~w ~h =
    create ~id ~children ~kind ~attribute ~interactable ~x ~y ~w ~h
      ~color:Raylib.Color.white

  let create_without_attribute ~id ~children ~kind ~interactable ~x ~y ~w ~h
      ~color =
    create ~id ~children ~kind ~attribute:EntityAttributes.Invalid ~interactable
      ~x ~y ~w ~h ~color

  let get_entity_kind e = e.kind

  let get_entity_attribute e = e.attribute

  let get_children_count e =
    match e.children with Some lst -> List.length lst | None -> 0

  let map_children f e =
    match e.children with Some lst -> List.map f lst | None -> []

  let map_children_attributes e = map_children get_entity_attribute e

  let is_hovered e ~mouse_x ~mouse_y =
    if not e.interactable then false
    else
      match e.kind with
      | Hex | Tile -> Math.Hex.point_in_hex_int mouse_x mouse_y e.x e.y e.w

  let is_same ~ea eb = ea.id = eb.id

  let is_not_same ~ea eb = ea.id <> eb.id

  let move_to e ~x ~y = { e with x; y }

  let set_interactable e v = { e with interactable = v }

  let draw_text_on_entity en txt fnt_size cl =
    let size =
      Raylib.measure_text_ex (Raylib_text.get_font_default ()) txt fnt_size 1.
    in
    let width = int_of_float (Raylib.Vector2.x size)
    and height = int_of_float (Raylib.Vector2.y size) in
    let x = en.x - (width / 2) and y = en.y - (height / 2) in
    Raylib.draw_text txt x y (Math.Pixel.px_from_float fnt_size) cl

  let rec draw el ~vec =
    Math.Vec2.set_x_y_from_int vec el.x el.y;
    match el.kind with
    | Tile ->
        (Graphics.Draw.hex_line vec (float_of_int el.w) el.color;
         match el.children with
         | Some children ->
             let reverse = List.rev children in
             List.iter (fun child -> draw child ~vec) reverse
         | None -> ());
        Raylib.draw_circle el.x el.y 12. Raylib.Color.black;
        draw_text_on_entity el
          (string_of_int (get_children_count el))
          18. Raylib.Color.white
    | Hex ->
        Graphics.Draw.hex vec (float_of_int el.w)
          (EntityAttributes.get_attribute_color el.attribute);
        Graphics.Draw.hex_line vec (float_of_int el.w) Raylib.Color.black
end
