(** The nine special stages. They have no task cards. Instead, each has fixed
    tasks, with a limited number of attempts. Wording and numbers are those for
    three players, or two with Ghost. *)

(** {1 Choices}

    Most of what happens to a card follows from the task. These are the times
    when the crew has to choose, after a trick. *)

type ask =
  | May_fly of int  (** Africa: fly to this number, or stay. *)
  | Which_marker of { cover : int; covered : int list }
      (** Macao: all three markers are in use, so one of them has to move. *)
  | Which_tower of Card.t  (** London: the card fits on both. *)
  | Where_to_start of { card : Card.t; cells : int list }
      (** London: where on the clock the first card goes. *)
  | Crocodile  (** Amazon: turn over one card of the shuffled trick. *)

type decision =
  | Fly of bool
  | Uncover of int  (** Take the marker off this number. *)
  | Tower of int  (** 0 for the tower of four, 1 for the tower of five. *)
  | Start of int
  | Reveal of Card.t
[@@deriving eq, show, yojson]

(** {1 What lies on the table} *)

type content =
  | Empty
  | Laid of Card.t
  | Covered  (** By a marker. *)
  | Here  (** Where the crew is. *)

type cell = {
  row : int;
  column : int;
  width : int;  (** In columns. *)
  label : string;  (** What has to go here. *)
  sign : string;  (** The same, as short as can be. *)
  suits : Card.suit list;  (** If only these may go here. *)
  content : content;
}

(** What has become of a 6. *)
type six = Not_played | Right of Seat.t | Wrong of Seat.t
(** With whoever won it. *)

type board =
  | Cells of { columns : int; cells : cell list }
  | Flight of int list  (** The numbers visited, in order. *)
  | Sixes of (Card.t * six) list

val airports : (int * (float * float)) list
(** Where the numbers of the Africa map are, right and down from its corner. *)

(** {1 Judging} *)

type record = {
  tricks : Trick.t list;  (** Oldest first. *)
  total_tricks : int;
  removed : Card.t list;
  decisions : (int * decision) list;  (** With the number of the trick. *)
  start : int;  (** Amazon: how far along the river this deal began. *)
  last_deal : bool;  (** Amazon: no more cards will be dealt. *)
}

type progress = {
  verdict : Task.verdict;  (** Success is always worth 1 space. *)
  ask : ask option;  (** What to settle before going on. *)
  board : board;
  position : int;  (** Amazon: how far along the river. Otherwise 0. *)
}

val allows : ask -> Trick.t -> decision -> bool
(** Whether this settles the question, after this trick. *)

(** {1 The stages} *)

type challenge = {
  title : string;
  text : string;
  passes_helicopters : bool;
      (** As on a helicopter space: pass a card after a helicopter. *)
  progress : record -> progress;
}

type t = {
  number : int;
  name : string;
  tasks : challenge list;
  attempts : int;  (** For each task. *)
  bonus : challenge option;  (** Comes after the others. Three attempts. *)
  removes_seven : bool;
      (** Seven cards go back in the box, except with Ghost. *)
  picks_leader : bool;  (** The crew decides who leads the first trick. *)
  deals : int;  (** How many times the cards are dealt for one attempt. *)
}

val all : t list
val find : int -> t option

val challenge : t -> int -> challenge option
(** The tasks from 0, and then the bonus. *)

(** {1 Attempts and score} *)

type outcome =
  | Open of int  (** How many attempts have failed. *)
  | Done_in of int  (** The attempt that succeeded, from 1. *)
  | Given_up  (** No attempts left. *)

type standing = {
  outcomes : outcome list;  (** For each task, and then the bonus. *)
  next : (int * int) option;  (** The task, from 0, and the attempt, from 1. *)
  score : int option;  (** Once the three tasks, or the only one, are over. *)
}

val standing : t -> (int * bool) list -> standing
(** From every attempt so far, oldest first: the task, and whether it
    succeeded. Trying a task that is over begins the stage again. *)
