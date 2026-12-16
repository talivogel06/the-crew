(** What the app looks like. *)

val view : State.model -> State.msg Vdom.vdom

val app : string -> (State.model, State.msg) Vdom.app
(** The whole app, for the player with this id. *)
