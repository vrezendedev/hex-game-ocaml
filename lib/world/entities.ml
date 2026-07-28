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

  let str_color = Raylib.Color.create 192 64 0 255
  let dex_color = Raylib.Color.create 173 235 0 255
  let con_color = Raylib.Color.create 227 11 93 255
  let int_color = Raylib.Color.create 0 0 128 255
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
    match Raylib.get_random_value 0 5 with
    | 0 -> Strength
    | 1 -> Dexterity
    | 2 -> Constitution
    | 3 -> Intelligence
    | 4 -> Wisdom
    | 5 -> Charisma
    | _ -> Invalid
end

module Entity = struct
  type t = {
    id : int;
    kind : EntityKind.t;
    attribute : EntityAttributes.t;
    x : int;
    y : int;
    w : int;
    h : int;
    color : Raylib.Color.t;
  }

  let create ~id ~kind ~attribute ~x ~y ~w ~h ~color =
    { id; kind; attribute; x; y; w; h; color }

  let create_with_attribute ~id ~kind ~attribute ~x ~y ~w ~h =
    create ~id ~kind ~attribute ~x ~y ~w ~h ~color:Raylib.Color.white

  let create_attributeless ~id ~kind ~x ~y ~w ~h ~color =
    create ~id ~kind ~attribute:EntityAttributes.Invalid ~x ~y ~w ~h ~color

  let draw el ~vec =
    Math.Vec2.set_x_y_from_int vec el.x el.y;
    match el.kind with
    | Tile ->
        Graphics.Draw.hex_line vec (float_of_int el.w) el.color;
        let id = string_of_int el.id in
        Raylib.draw_text id el.x el.y 16 Raylib.Color.red
    | Hex ->
        Graphics.Draw.hex vec (float_of_int el.w)
          (EntityAttributes.get_attribute_color el.attribute)
end
