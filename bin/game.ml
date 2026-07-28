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
    element : World.Ui.Element.t option;
    elements : World.Ui.Element.t list;
    entity : World.Entities.Entity.t option;
    entities : World.Entities.Entity.t list;
  }

  let create_state ctx =
    {
      ctx;
      ctx_state = ContextsStates.Loading;
      element = None;
      elements = [];
      entity = None;
      entities = [];
    }

  let add_to_ui s e = { s with elements = e :: s.elements }
  let add_to_entities s e = { s with entities = e :: s.entities }
end

module type GameUnit = sig
  val update : State.t -> State.t
  val draw : State.t -> unit
end
