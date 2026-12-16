(** Where both markers are, and the scores so far. *)

type t = {
  stage : int;  (** Out of 25. Nothing moves on a special stage. *)
  route : int;
  at : int;  (** The crew's space, from 0. The airplane comes after the last. *)
  time_left : int;  (** How far the time marker is from the airplane. *)
  extra : int;  (** Tasks played since the time marker got there. *)
  scores : (int * int) list;  (** The stage, and its score. *)
}
[@@deriving eq, show, yojson]

val start : ?scores:(int * int) list -> stage:int -> route:int -> unit -> t option
(** [None] if there is no such stage or route. *)

val route : t -> Logbook.route option
(** [None] on a special stage. *)

val space : t -> Space.t option
(** What the crew is standing on. [None] on a special stage, or on arrival. *)

val arrived : t -> bool
(** Always false on a special stage. *)

val may_take : t -> int -> bool
(** Whether the crew may change to this route: all its spaces so far have to be
    the same, unless the stage has only just begun. *)

val move : spaces:int -> t -> t
(** After a task that was worth this many spaces, or failed if 0. Follows the
    special rule of the space the crew is on. *)

val place : at:int -> time_left:int -> t -> t option
(** Put the markers somewhere else, after a mistake. *)

val set_score : int -> int -> t -> t
(** Of this stage. *)

val total : t -> int
val final_total : t -> int option
(** Without the worst score, once every stage has one. *)
