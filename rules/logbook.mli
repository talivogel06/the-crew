(** The normal stages of the journey, as printed in the logbook. The special
    stages between them are in {!Stage}. *)

type space = {
  kind : Space.t;
  x : int;  (** Where it is on the page. *)
  y : int;
  delay : bool;  (** The path is blocked just after this space. *)
}

type route = {
  name : string;  (** Empty if there is only one. *)
  piles : int;  (** How many piles of tasks to choose from. *)
  spaces : space list;  (** From the start, without the airplane. *)
}

type t = {
  number : int;
  from : string;
  destination : string;
  plane : int * int;
  routes : route list;
  time_route : int;  (** Whose spaces the time marker moves along. *)
  time_start : int;  (** Where on that route it begins, from 0. *)
}

val all : t list
val find : int -> t option
val last_stage : int

val rounds : t -> int
(** How many spaces the time marker has to go. *)
