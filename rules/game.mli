(** The rules of the game. Nothing in here knows about browsers, databases or
    clocks: a room changes only by {!apply}ing an action to it. *)

(** {1 Setup} *)

type mode =
  | Standard
  | Small_deck  (** Remove 7 cards (never Helicopter 4): 11 each. *)
  | Fog of int  (** Deal this many, then draw one after each trick. *)
  | Scooter  (** The Blue 1 holder swaps a card before the first trick. *)
  | Helicopter_pass  (** After a trick with a Helicopter, pass a card left. *)
  | Skis  (** After a trick with Blue 7, pass your whole hand left. *)
  | Jeep  (** After trick 3, pool two cards each, shuffle, and redeal. *)
  | Paragliding  (** Set a card aside, to be played in the final trick. *)

type settings = {
  mode : mode;
  note : string;
  allow_swaps : bool;
  strict_communication : bool;
}

val default_settings : settings

type player = { id : string; name : string }

(** {1 A round} *)

type play = { seat : Seat.t; card : Card.t }
type trick = { winner : Seat.t; plays : play list }

type position = Top | Middle | Bottom
(** Highest, only, or lowest of its suit in the player's hand. *)

type communication = { card : Card.t; position : position }

type choice = Reserve_card | Helicopter_card | Jeep_cards

type pending =
  | Scooter_swap of Seat.t
  | Choosing of { choice : choice; picks : Card.t list Seat.each }
      (** Everyone picks; nothing moves until the last pick is in. *)

type tiles = {
  low : int;
  high : int;
  drawn : (Seat.t * int) list;
}

type event =
  | Hands_passed
  | Helicopter_cards_passed
  | Jeep_shuffled
  | Scooter_swapped of Seat.t * Seat.t
  | Cards_swapped of Seat.t * Seat.t

type round = {
  guide : Seat.t;
  hands : Card.t list Seat.each;
  reserves : Card.t option Seat.each;
  removed : Card.t list;
  draw_pile : Card.t list;
  table : play list;  (** The current trick, in the order played. *)
  tricks : trick list;  (** Completed tricks, newest first. *)
  communications : communication list;  (** Oldest first. *)
  pending : pending option;
  tiles : tiles option;
  event : event option;  (** The last thing everyone should be told about. *)
}

type room = {
  rev : int;  (** Goes up by one with every action. *)
  crew : player list;  (** In seat order. *)
  settings : settings;
  round : round option;
}

(** {1 Actions} *)

type action =
  | Join of player
  | Add_crewmate
  | Deal of { settings : settings; seed : int }
  | End_round
  | Play of { seat : Seat.t; card : Card.t }
  | Communicate of { seat : Seat.t; card : Card.t; position : position }
  | Swap of { seat : Seat.t; target : Seat.t; card : Card.t; seed : int }
      (** Trade [card] for a random one of [target]'s. *)
  | Swap_for_scooter of {
      seat : Seat.t;
      target : Seat.t;
      card : Card.t;
      seed : int;
    }
  | Choose of { seat : Seat.t; cards : Card.t list; seed : int }
  | Change_reserve of { seat : Seat.t; card : Card.t }
  | Draw_tiles of {
      one : Seat.t;
      other : Seat.t;
      low : int;
      high : int;
      seed : int;
    }
  | Clear_tiles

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
  | Swaps_disabled
  | Cannot_swap_with_yourself
  | Communicated_card_must_stay
  | Guide_card_must_stay
  | Nothing_to_swap
  | No_reserve_card
  | Same_player_twice
  | Tile_range_too_small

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

val tricks_won : round -> Seat.t -> int
val legal_plays : round -> Seat.t -> Card.t list

val winner : play list -> Seat.t
(** Who wins these plays. Raises [Invalid_argument] on an empty list. *)

val tokens : int
val tokens_left : round -> int

val positions : Card.t list -> Card.t -> position list
(** The truthful ways to communicate a card from this hand. *)

type whereabouts = Held_by of Seat.t | Played_by of Seat.t

val whereabouts : round -> Card.t -> whereabouts option
val is_communicated : round -> Card.t -> bool

val swappable : round -> Seat.t -> Card.t list
(** Cards that may leave this hand in a swap. *)

val cards_to_choose : choice -> int

val choosable : round -> choice -> Seat.t -> Card.t list
(** Cards this seat may pick. Communicated cards are left out unless there are
    too few others. *)

(** {1 Conversions} *)

val equal_room : room -> room -> bool
val show_room : room -> string
val show_mode : mode -> string
val show_action : action -> string
val show_error : error -> string
val room_to_yojson : room -> Yojson.Safe.t
val room_of_yojson : Yojson.Safe.t -> (room, string) result
