(** The game always has exactly three seats, so they are a variant rather than
    an integer: there is no such thing as an out-of-range seat. *)

type t = First | Second | Third [@@deriving eq, show, yojson]

val all : t list

val left : t -> t
(** The next seat in turn order. *)

val right : t -> t

val from : t -> t list
(** All three seats in turn order, starting from this one. *)

val index : t -> int
(** 0, 1 or 2. *)

(** {1 One value for each seat} *)

type 'a each = { first : 'a; second : 'a; third : 'a }
[@@deriving eq, show, yojson]
(** Such as everyone's hands, or their pending choices. *)

val init : (t -> 'a) -> 'a each
val get : 'a each -> t -> 'a
val set : 'a each -> t -> 'a -> 'a each
val update : 'a each -> t -> ('a -> 'a) -> 'a each
val for_all : ('a -> bool) -> 'a each -> bool
