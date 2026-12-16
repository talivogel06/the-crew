(** The face-down piles of task cards that the crew picks from. Players see the
    back of each top card, which gives away how hard it is and nothing else. *)

type pile = {
  cards : int list;  (** The numbers of the tasks, from the top. *)
  discarded : bool;  (** Allowed once for each pile in every stage. *)
}

type drawn = { number : int; from : int  (** Which pile, from 0. *) }

type t = {
  piles : pile list;
  drawn : drawn option;  (** Face up, to be played next. *)
  played : int list;  (** Out of the game until a pile runs low. *)
}
[@@deriving eq, show, yojson]

val create : easy_first:bool -> int -> t
(** Two piles of all the tasks, from a seed. [easy_first] puts three of tasks 1
    to 6 on top of each, for a crew playing its first stage. *)

type back = Difficulty of int | Special_back | Random_back

val back : int -> back
(** What the back of this task's card shows. *)

val rated : back -> int
(** The difficulty, where special and random tasks count as 3. *)

val may_discard : pile -> bool
(** Not twice in a stage, and never a random task. *)

(** {1 Moves}

    Each names the card it is about, and gives [None] if that card isn't where
    it should be, such as when two people press at the same time. *)

val draw : int -> seed:int -> t -> t option
(** Turn over this task from the top of its pile. Once a pile runs low, the
    tasks played so far are shuffled back in, below the top cards. *)

val put_back : int -> t -> t option
val discard : int -> t -> t option
(** Puts it at the bottom of its pile. *)

val finish : int -> t -> t
(** This task has been played. Does nothing if it wasn't drawn from here. *)

val new_stage : piles:int -> seed:int -> t -> t option
(** Every pile may be discarded from again. They are only shuffled if their
    number changes: stage 21 has routes with one and with three. [None] if a
    task is waiting to be played. *)

val allow_discards : t -> t
