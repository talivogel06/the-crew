(** Three cards, one from each player, and who won them. *)

type play = { seat : Seat.t; card : Card.t } [@@deriving eq, show, yojson]

type t = { winner : Seat.t; plays : play list }
[@@deriving eq, show, yojson]
(** Plays are in the order they were made. *)

val of_plays : play list -> t
(** Works out the winner. Raises [Invalid_argument] on an empty list. *)

val cards : t -> Card.t list
val total : t -> int

val winning_card : t -> Card.t
(** The card that won the trick. *)
