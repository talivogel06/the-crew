(** The 40 playing cards. Only real ones can be made. *)

type suit = Pink | Blue | Green | Yellow | Helicopter
[@@deriving eq, ord, show, yojson]

type t = private { suit : suit; value : int }
[@@deriving eq, ord, show, yojson]
(** Reading from JSON fails for a card that doesn't exist. *)

val make : suit -> int -> t option
(** [None] unless the card exists: colors go from 1 to 9, and helicopters from
    1 to 4. *)

(** {1 Particular cards} *)

val deck : t list

val guide : t
(** Helicopter 4. Whoever is dealt it is the guide and leads the first trick. *)

val scooter : t
val skis : t

(** The stage-space symbols printed on some of the cards. *)
type symbol = Scooter | Skis | Bicycle | Machete

val symbol : t -> symbol option

(** {1 Lists of cards} *)

val sort : t list -> t list
(** By suit, then by value. *)

val mem : t -> t list -> bool
val remove : t -> t list -> t list

val diff : t list -> t list -> t list
(** [diff cards unwanted] is [cards] without any of [unwanted]. *)
