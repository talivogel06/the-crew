(** The rules of the game. Nothing in here knows about browsers, databases or
    clocks: a room changes only by {!apply}ing an action to it. *)

(** {1 Setup} *)

type place =
  | Space of Space.t
  | Special_stage of { stage : int; task : int }
      (** One attempt at this task, from 0, of a stage in {!Stage}. *)

type task =
  | Numbered of { number : int; takers : Seat.t list }
      (** The takers are those picked before dealing, for the few tasks that
          need it. *)
  | Written of string  (** Typed in by the players, who judge it themselves. *)

type past_round = { place : place; task : task; spaces : int }
(** How far the crew moved. Zero if the task failed. On a special stage nobody
    moves, and 1 means success. *)

type settings = {
  place : place;
  driver : Seat.t;  (** Who steers, if this is a dog sled. *)
  task : task;
  take_backs : bool;
      (** A house rule: after playing a card, and before anyone else acts, you
          may take it back and communicate it instead. *)
  on_journey : bool;
      (** Whether the result moves the markers, if this is where they are. *)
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
  | Picking_leader  (** The crew decides who leads the first trick. *)
  | Deciding  (** The crew settles what {!progress} asks. *)

type event =
  | Nobody_volunteered
  | Hands_passed
  | Helicopter_cards_passed
  | Jeep_shuffled
  | Scooter_swapped of Seat.t * Seat.t
  | Communication_failed of Seat.t  (** The token landed on red. *)
  | Took_back of Seat.t

type pile = { top : Card.t; below : Card.t }
(** Two of Ghost's cards, the lower one face down. *)

type round = {
  guide : Seat.t;
  ghost : Seat.t option;  (** Plays when there are only two people. *)
  piles : pile list;
      (** Only the top cards count as being in Ghost's hand. *)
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
  keep_playing : bool;
      (** The crew will say how it went after the last trick, whatever the app
          makes of it before then. *)
  decisions : (int * Stage.decision) list;
      (** On a special stage, with the number of the trick. *)
  river : int;  (** Where on the Amazon this deal began. *)
  dealt : int;  (** How many times the cards have been dealt. *)
  undo : round option;
      (** Before the last card was played, if it may be taken back. *)
}

type room = {
  rev : int;  (** Goes up by one with every action. *)
  crew : player list;  (** In seat order. *)
  settings : settings;
  results : past_round list;  (** Newest first. *)
  task_piles : Task_piles.t option;
      (** [None] until they are shuffled, or if the crew uses its own cards. *)
  journey : Journey.t option;
      (** [None] until a stage is started, or if the crew uses its own logbook. *)
  round : round option;
}

(** {1 Actions} *)

type action =
  | Join of player
  | Rename of player  (** Someone already in the crew has a new name. *)
  | Add_crewmate  (** A stand-in, for trying the game out alone. *)
  | Add_ghost of { after : Seat.t }
      (** The third player for two people, who sits down after this one. *)
  | Remove_ghost
  | Arrange of string list
      (** Everyone's ids in their new seat order. Only between rounds. *)
  | Shuffle_tasks of { easy_first : bool; seed : int }
      (** Set out the task piles. See {!Task_piles} for this and the next few. *)
  | Draw_task of { number : int; seed : int }
  | Put_back_task of int
  | Discard_task of int
  | New_stage of { piles : int; seed : int }
  | Start_stage of { stage : int; route : int; seed : int }
      (** Also sets out as many task piles as the route needs. *)
  | Change_route of { route : int; seed : int }
  | Place_markers of { at : int; time_left : int }
      (** To put a mistake right. See {!Journey}. *)
  | Deal of { settings : settings; seed : int }
  | End_round  (** Without recording a result. *)
  | Keep_playing  (** Don't ask for the result until the last trick. *)
  | Pick_leader of Seat.t
  | Decide of { trick : int; decision : Stage.decision }
  | Deal_again of { seed : int }  (** In the same attempt, on the Amazon. *)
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
  | Take_back of { seat : Seat.t; position : position; seed : int }
      (** Communicate the card just played instead. *)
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
  | Needs_two_players
  | Ghost_cannot_communicate
  | Cannot_take_back
  | No_such_stage
  | No_more_deals
  | Crew_changed
  | Piles_changed
  | Markers_moved

val create : player -> room
val apply : room -> action -> (room, error) result

(** {1 Questions about a room} *)

val seat_of : room -> string -> Seat.t option
(** The seat of the player with this id. *)

val name : room -> Seat.t -> string

val moved_seat : before:room -> after:room -> Seat.t -> Seat.t option
(** Where whoever had this seat sits now. [None] if it was empty, or if they
    have left. *)

val standing : room -> int -> Stage.standing option
(** How the crew is doing on the stage with this number. *)

val stage_place : room -> int -> place
(** The stage with this number, at its next task. *)

val next_place : room -> place option
(** Where the crew marker is. [None] if no stage was started, or if the crew
    has reached the airplane. *)

val ghost_id : string
val ghost : room -> Seat.t option

(** {1 Questions about a round} *)

val scout : round -> Seat.t option
(** Who plays for Ghost: the person who isn't the guide. *)

val plays_for : round -> Seat.t -> Seat.t list
(** The seats this player acts for: their own, and Ghost's for the scout. *)

val waiting_for : settings -> round -> Seat.t list
(** Who has to act before the round can go on. *)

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

val tokens : round -> int
(** 3, or 2 with Ghost. *)

val tokens_left : round -> int

val may_communicate : settings -> round -> Seat.t -> (unit, error) result
(** Whether this seat may communicate now, or why not. *)

val possible_take_back :
  settings -> round -> (play * (position, error) result) option
(** The last card played, until someone else acts, with what it would say if it
    were taken back and communicated, or why it can't be. *)

val machete_trick : settings -> round -> int option
(** The number of the first trick that fails the task, on a machete space. *)

val positions : Card.t list -> Card.t -> position list
(** The truthful ways to communicate a card from this hand. *)

(** {1 The task} *)

val task : settings -> Task.t option
(** [None] if the players typed it in, or on a special stage. *)

val challenge : settings -> (Stage.t * Stage.challenge) option
(** On a special stage. *)

val progress : settings -> round -> Stage.progress option
(** On a special stage. *)

val may_deal_again : settings -> round -> bool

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

val swap_targets : round -> Seat.t -> Seat.t list
(** Who the holder of the scooter may swap with. *)

val choosable : round -> choice -> Seat.t -> Card.t list
(** Cards this seat may pick. Communicated cards are left out unless there are
    too few others. *)

(** {1 Conversions} *)

val equal_place : place -> place -> bool
val equal_room : room -> room -> bool
val show_room : room -> string
val show_place : place -> string
val show_action : action -> string
val show_error : error -> string
val room_to_yojson : room -> Yojson.Safe.t
val room_of_yojson : Yojson.Safe.t -> (room, string) result
