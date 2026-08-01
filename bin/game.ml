module Contexts = struct
  type t = Menu | Gameplay
end

module ContextsStates = struct
  type t = Ongoing | Loading | Refresh
end

module State = struct
  type t = {
    ctx : Contexts.t;
    ctx_state : ContextsStates.t;
    pressed_element : World.Ui.Element.t option;
    elements : World.Ui.Element.t list;
    board : World.Entities.Entity.t list option;
    board_length : int;
    availables : World.Entities.Entity.t list;
    focused_entity : World.Entities.Entity.t option;
  }

  let create_state ctx =
    {
      ctx;
      ctx_state = ContextsStates.Loading;
      pressed_element = None;
      elements = [];
      board = None;
      board_length = 0;
      availables = [];
      focused_entity = None;
    }

  let next s ctx_state = { s with ctx_state }

  let to_loading s = next s ContextsStates.Loading

  let to_ongoing s = next s ContextsStates.Ongoing

  let to_refresh s = next s ContextsStates.Refresh

  let add_to_ui s e = { s with elements = e :: s.elements }

  let add_to_board s e =
    match s.board with
    | Some lst -> { s with board = Some (e :: lst) }
    | None -> { s with board = Some [ e ] }

  let add_to_available s e = { s with availables = e :: s.availables }

  let reset_ui s = { s with pressed_element = None; elements = [] }
end

module type GameUnit = sig
  val update : State.t -> State.t

  val draw : State.t -> unit
end
