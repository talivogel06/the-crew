(** The rules of the game. Nothing in here knows about browsers, databases or
    clocks: a room changes only by {!apply}ing an action to it. *)

(** {1 Setup} *)

type place =
  | Space of Space.t
  | Special_stage  (** Remove 7 cards (never Helicopter 4): 11 each. *)

type task =
  | Numbered of { number : int; takers : Seat.t list }
      (** The takers are those picked before dealing, for the few tasks that
          need it. *)
  | Written of string  (** Typed in by the players, who judge it themselves. *)

type past_round = { place : place; task : task; spaces : int }
(** How far the crew moved. Zero if the task failed. *)

type settings = {
  place : place;
  driver : Seat.t;  (** Who steers, if this is a dog sled. *)
  task : task;
}

val default_settings : settings

type player = { id : string; name : string }

(** {1 A round} *)

type play = Trick.play = { seat : Seat.t; card : Card.t }
type trick = Trick.t = { winner : Seat.t; plays : play list }

type position = Top | Middle | Bottom
(** Highest, only, or lowest of its suit in the player's hand. *)

type communication = { card : Card.t; position : position }

type choice = Reserve_card | Helicopter_card | Jeep_cards

type pending =
  | Voting of bool option Seat.each
      (** Who wants to take on the task. Nobody sees the votes until all three
          are in. *)
  | Picking_taker of Seat.t list  (** The guide picks one of the volunteers. *)
  | Questions  (** See {!open_questions}. *)
  | Scooter_swap of { holder : Seat.t; offer : (Seat.t * Card.t) option }
      (** First the holder of the scooter picks a player and a card, and then
          that player picks a card to give back. *)
  | Choosing of { choice : choice; picks : Card.t list Seat.each }
      (** Everyone picks; nothing moves until the last pick is in. *)

type event =
  | Nobody_volunteered
  | Hands_passed
  | Helicopter_cards_passed
  | Jeep_shuffled
  | Scooter_swapped of Seat.t * Seat.t
  | Communication_failed of Seat.t  (** The token landed on red. *)

type round = {
  guide : Seat.t;
  hands : Card.t list Seat.each;
  reserves : Card.t option Seat.each;
  removed : Card.t list;
  draw_pile : Card.t list;
  table : play list;  (** The current trick, in the order played. *)
  tricks : trick list;  (** Completed tricks, newest first. *)
  communications : communication list;  (** Oldest first. *)
  lost_tokens : int;  (** Tokens that landed on red in a storm. *)
  steered : Seat.t option;
      (** Who has taken over leading this trick, on a dog sled. *)
  pending : pending list;
      (** What has to be settled before play goes on, in order. *)
  takers : Seat.t list;  (** Who took on the task, if it isn't shared. *)
  noted : (Seat.t * Card.t) list;
      (** Cards drawn before dealing. Only that player may know them. *)
  target : int option;  (** The guide may not know this. *)
  answers : Task.answer option list;  (** One for each of the questions. *)
  hidden : Card.t option;  (** The card nobody has seen. *)
  guess : Card.t option;  (** What the crew thinks it was. *)
  event : event option;  (** The last thing everyone should be told about. *)
}

type room = {
  rev : int;  (** Goes up by one with every action. *)
  crew : player list;  (** In seat order. *)
  settings : settings;
  results : past_round list;  (** Newest first. *)
  round : round option;
}

(** {1 Actions} *)

type action =
  | Join of player
  | Add_crewmate
  | Deal of { settings : settings; seed : int }
  | End_round  (** Without recording a result. *)
  | Play of { seat : Seat.t; card : Card.t }
  | Communicate of {
      seat : Seat.t;
      card : Card.t;
      position : position;
      seed : int;  (** For flipping the token in a storm. *)
    }
  | Offer_swap of { seat : Seat.t; target : Seat.t; card : Card.t }
  | Return_swap of { seat : Seat.t; card : Card.t }
  | Steer of { seat : Seat.t; lead : bool }
      (** The driver takes over leading this trick, or gives it back. *)
  | Choose of { seat : Seat.t; cards : Card.t list; seed : int }
  | Change_reserve of { seat : Seat.t; card : Card.t }
  | Vote of { seat : Seat.t; willing : bool }
  | Pick_taker of { seat : Seat.t; taker : Seat.t }
  | Answer of { seat : Seat.t; question : int; answer : Task.answer }
  | Guess of Card.t
  | Finish of { result : int; spaces : int }
      (** The players have the last word on how many spaces they move. [result]
          is how many results there were before this one. *)

type error =
  | Room_full
  | Already_joined
  | Needs_three_players
  | Round_in_progress
  | No_round
  | Round_over
  | Special_action_pending
  | No_special_action
  | Already_chosen
  | Wrong_number_of_cards of int
  | Not_your_turn
  | Card_not_in_hand
  | Must_follow_suit of Card.suit
  | Must_play_reserve
  | Trick_in_progress
  | Helicopters_cannot_be_communicated
  | Not_highest_lowest_or_only
  | Already_communicated
  | No_tokens_left
  | No_communication_here
  | Holding_bicycle
  | Not_the_driver
  | Cannot_swap_with_yourself
  | Communicated_card_must_stay
  | Guide_card_must_stay
  | No_reserve_card
  | No_such_task
  | Wrong_takers of int  (** How many the task needs. *)
  | Not_a_choice
  | Already_face_up
  | Task_forbids_communication
  | Tricks_left
  | Already_recorded

val create : player -> room
val apply : room -> action -> (room, error) result

(** {1 Questions about a room} *)

val seat_of : room -> string -> Seat.t option
(** The seat of the player with this id. *)

val name : room -> Seat.t -> string

(** {1 Questions about a round} *)

val total_tricks : round -> int
val finished : round -> bool

val trick_number : round -> int
(** The trick being played, from 1. Stays at the last one once finished. *)

val turn : round -> Seat.t option
(** [None] when nobody can play a card: the round is over or an action is
    pending. *)

val usual_leader : round -> Seat.t
(** Who leads this trick unless the dog sled's driver takes over. *)

val tricks_won : round -> Seat.t -> int
val legal_plays : round -> Seat.t -> Card.t list

val tokens : int
val tokens_left : round -> int

val may_communicate : settings -> round -> Seat.t -> (unit, error) result
(** Whether this seat may communicate now, or why not. *)

val machete_trick : settings -> round -> int option
(** The number of the first trick that fails the task, on a machete space. *)

val positions : Card.t list -> Card.t -> position list
(** The truthful ways to communicate a card from this hand. *)

(** {1 The task} *)

val task : settings -> Task.t option
(** [None] if the players typed it in. *)

val guide : settings -> round -> Seat.t option
(** [None] for the one task that is played without a guide. *)

val questions :
  settings -> round -> (int * Seat.t * Task.question * Task.answer option) list
(** With their numbers, who they are for, and the answers so far. Empty until
    the task has been assigned. *)

val open_questions : settings -> round -> (int * Seat.t * Task.question) list
(** The ones that can be answered now. *)

val possible_answers : round -> Seat.t -> Task.ask -> Task.answer list

val face_up : round -> Card.t option
(** The card laid open for the task, even if it has been played since. *)

val is_prepared : round -> bool
(** The task has been assigned and its questions answered. *)

val verdict : settings -> round -> Task.verdict option
(** What the app makes of the round so far. [None] if it can't tell, because
    the players typed the task in. *)

val is_decided : settings -> round -> bool

(** {1 Finding cards} *)

type whereabouts = Held_by of Seat.t | Played_by of Seat.t

val whereabouts : round -> Card.t -> whereabouts option
val is_communicated : round -> Card.t -> bool

val cards_to_choose : choice -> int

val choosable : round -> choice -> Seat.t -> Card.t list
(** Cards this seat may pick. Communicated cards are left out unless there are
    too few others. *)

(** {1 Conversions} *)

val equal_room : room -> room -> bool
val show_room : room -> string
val show_place : place -> string
val show_action : action -> string
val show_error : error -> string
val room_to_yojson : room -> Yojson.Safe.t
val room_of_yojson : Yojson.Safe.t -> (room, string) result
