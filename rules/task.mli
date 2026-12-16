(** The 104 task cards: what each one asks for, what has to be settled before
    the first trick, and whether a round fulfils it. Difficulties are those for
    three players. *)

(** {1 Before the first trick} *)

type assignment =
  | Everyone
  | Volunteer of { guide_allowed : bool }
      (** An individual task. Everyone votes, then the guide picks. *)
  | Before_dealing of { players : int; cards : int }
      (** These players are picked before seeing any cards, and each secretly
          draws this many color cards to win. *)

type role =
  | Guide
  | Left_of_guide
  | Right_of_guide
  | Taker
  | First_of_pair  (** The player to the guide's left. With Ghost, the guide. *)
  | Second_of_pair  (** To the guide's right. With Ghost, the scout. *)
  | Helper  (** To the guide's left. With Ghost, the scout. *)

(** Who takes on the task when two people play with Ghost. Some tasks leave no
    choice. *)
type with_ghost = Same | Guide_takes_it | Guide_and_scout_take_it

type ask =
  | Number of int * int  (** From the first to the second. *)
  | Color
  | Unused_color  (** One that nobody has named yet. *)
  | Neighbor  (** The player to their left or right. *)
  | Own_card  (** Laid face up, where it stays until it is played. *)

type question = { who : role; ask : ask; secret : bool }
(** Secret answers are hidden from the others until the round is over. *)

type answer =
  | Number_is of int
  | Color_is of Card.suit
  | Player_is of Seat.t
  | Card_is of Card.t
[@@deriving eq, show, yojson]

type talkers = Anyone | Only_guide | All_but_guide | All_but_taker

(** {1 Judging} *)

type record = {
  guide : Seat.t;
  ghost : Seat.t option;
  takers : Seat.t list;  (** Whoever took on the task, if it isn't shared. *)
  noted : (Seat.t * Card.t) list;  (** Cards drawn before dealing. *)
  target : int option;  (** The sum that the guide doesn't know. *)
  answers : answer list;  (** In the order of the questions. *)
  hidden : Card.t option;  (** The card removed unseen. *)
  guess : Card.t option;  (** What the crew thinks it was. *)
  tricks : Trick.t list;  (** Oldest first. *)
  total_tricks : int;
}

type verdict =
  | Undecided of { points : int option }
      (** With the spaces earned so far, for a task that counts them, unless
          that would give away a secret. *)
  | Succeeded of { spaces : int }
  | Failed
[@@deriving eq, show]

(** {1 The cards} *)

type difficulty =
  | Standard of int  (** Spaces gained by succeeding. *)
  | Special of int
      (** Spaces are counted during the round. This is added at the end, and is
          never positive. *)

type t = {
  number : int;
  random : bool;  (** The back of the card doesn't show the difficulty. *)
  difficulty : difficulty;
  text : string;
  with_ghost : with_ghost;
  text_with_ghost : string;
  assignment : assignment;
  questions : question list;
  highest_token : int option;
      (** The guide has to reach the sum of two different tokens, numbered from
          1 to this, without knowing it. *)
  talkers : talkers;
  redeal_if_guide_has_all_helicopters : bool;
  removes_card : bool;  (** One card is removed unseen, and nobody guides. *)
  judge : record -> verdict;
}

val all : t list
val find : int -> t option

val scout : guide:Seat.t -> ghost:Seat.t option -> Seat.t option
(** With Ghost, the person who isn't the guide. They play for Ghost. *)

val seat_of_role :
  guide:Seat.t -> ghost:Seat.t option -> takers:Seat.t list -> role -> Seat.t
(** Raises [Invalid_argument] for [Taker] if there is none. *)
