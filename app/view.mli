(** What the app looks like. *)

val view : State.model -> State.msg Vdom.vdom

val app : ?testing:bool -> string -> (State.model, State.msg) Vdom.app
(** The whole app, for the player with this id. [testing] offers to play alone,
    which means seeing every hand. *)
