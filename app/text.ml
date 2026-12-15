(** Every word the players see. Change wording here. *)

open Rules

let title = "🧭 The Crew: Journey to the Ends of the Earth"
let subtitle = "3-Player Cooperative Trick-Taking"

(* Cards *)

let suit : Card.suit -> string = function
  | Pink -> "Pink"
  | Blue -> "Blue"
  | Green -> "Green"
  | Yellow -> "Yellow"
  | Helicopter -> "Heli"

let suit_symbol : Card.suit -> string = function
  | Pink -> "■"
  | Blue -> "●"
  | Green -> "▼"
  | Yellow -> "✖"
  | Helicopter -> "🚁"

let card_picture (card : Card.t) =
  match Card.symbol card with
  | Some Scooter -> "🛴"
  | Some Skis -> "🎿"
  | Some Bicycle -> "🚲"
  | Some Machete -> "🗡️"
  | None -> suit_symbol card.suit

let card (card : Card.t) = Printf.sprintf "%s %d" (suit card.suit) card.value

let position_marker : Game.position -> string = function
  | Top -> "▲ HIGH"
  | Middle -> "◆ ONLY"
  | Bottom -> "▼ LOW"

let position_button : Game.position -> string = function
  | Top -> "▲ Top (Highest)"
  | Middle -> "◆ Middle (Only)"
  | Bottom -> "▼ Bottom (Lowest)"

let position_meaning : Game.position -> string = function
  | Top -> "Highest of suit"
  | Middle -> "Only card of suit"
  | Bottom -> "Lowest of suit"

(* Rounds *)

let mode_option : Game.mode -> string = function
  | Standard -> "Standard Round (40 cards: 14 / 13 / 13 deal)"
  | Small_deck -> "Special Stage (Remove 7 non-Heli-4 cards → 11 each)"
  | Fog _ -> "In the Fog (Deal X cards + Guide +1; draw 1 after each trick)"
  | Scooter ->
      "Scooter Space (Blue 1 holder secretly swaps 1 card before Trick 1)"
  | Helicopter_pass ->
      "Helicopter Space (Whenever a Helicopter is played, pass 1 card left)"
  | Skis -> "Skis Space (When Blue 7 is played, pass entire hand left)"
  | Jeep ->
      "Jeep Space (After Trick 3, put 2 cards in middle, shuffle & draw 2)"
  | Paragliding ->
      "Paragliding Space (1 face-down reserve card; swap before tricks, play \
       last)"

let mode_badge : Game.mode -> string = function
  | Standard -> "Standard Round (40 Cards)"
  | Small_deck -> "Special Stage (33 Cards • 7 Removed)"
  | Fog _ -> "In the Fog"
  | Scooter -> "Scooter Space (Blue 1 Swap)"
  | Helicopter_pass -> "Helicopter Space (Pass 1 Left on Heli)"
  | Skis -> "Skis Space (Blue 7 Pass Hand Left)"
  | Jeep -> "Jeep Space (2-Card Pool After Trick 3)"
  | Paragliding -> "Paragliding Space (Face-Down Reserve)"

let choice : Game.choice -> string = function
  | Reserve_card ->
      "🪂 Choose 1 card to place face down. You will play it in the final \
       trick."
  | Helicopter_card ->
      "🚁 A Helicopter was played! Choose 1 card to pass to your left."
  | Jeep_cards ->
      "🚙 Choose 2 cards for the Jeep. All 6 are shuffled and dealt back."

let scooter_yours =
  "🛴 You hold the Scooter (Blue 1). Choose a card, then who to swap it with. \
   You get a random card back. Helicopter 4 cannot be exchanged."

let scooter_theirs name =
  Printf.sprintf "🛴 %s holds the Scooter (Blue 1) and is swapping a card." name

let waiting_for names =
  Printf.sprintf "Waiting for %s to choose..." (String.concat " and " names)

let event name : Game.event -> string = function
  | Hands_passed ->
      "🎿 Skis (Blue 7) played! Everyone passed their entire hand to the left."
  | Helicopter_cards_passed -> "🚁 Everyone passed 1 card to the left."
  | Jeep_shuffled -> "🚙 Jeep shuffle complete! Everyone got 2 cards back."
  | Scooter_swapped (a, b) ->
      Printf.sprintf "🛴 %s and %s swapped a card." (name a) (name b)
  | Cards_swapped (a, b) ->
      Printf.sprintf "⇄ %s and %s swapped a card." (name a) (name b)

let round_complete tricks =
  Printf.sprintf
    "🏁 Round complete! All %d tricks played. Click \"New Round\" to start the \
     next one."
    tricks

(* Problems *)

let error : Game.error -> string = function
  | Room_full -> "This room already has 3 crew members."
  | Already_joined -> "You are already in this room."
  | Needs_three_players ->
      "Exactly 3 crew members are required before dealing."
  | Round_in_progress -> "The cards have already been dealt."
  | No_round -> "This round has ended."
  | Round_over -> "This round is over."
  | Special_action_pending -> "Finish the special stage action first."
  | No_special_action -> "That special stage action is already done."
  | Already_chosen -> "You have already chosen."
  | Wrong_number_of_cards 1 -> "Choose 1 card."
  | Wrong_number_of_cards n -> Printf.sprintf "Choose %d cards." n
  | Not_your_turn -> "It isn't your turn."
  | Card_not_in_hand -> "That card is no longer in your hand."
  | Must_follow_suit s ->
      Printf.sprintf "You must follow the opening suit (%s) if you can."
        (suit s)
  | Must_play_reserve -> "The final trick is played with your reserve card."
  | Trick_in_progress -> "You can only do that before a trick begins."
  | Helicopters_cannot_be_communicated ->
      "Helicopters can never be communicated."
  | Not_highest_lowest_or_only ->
      "It must be your highest, lowest, or only card of that suit."
  | Already_communicated -> "That card has already been communicated."
  | No_tokens_left ->
      "All 3 shared communication tokens have been used this round."
  | Swaps_disabled -> "Card swaps are disabled for this round."
  | Cannot_swap_with_yourself -> "Choose another crew member."
  | Communicated_card_must_stay ->
      "Communicated cards have to stay in your hand."
  | Guide_card_must_stay -> "Helicopter 4 cannot be exchanged."
  | Nothing_to_swap -> "They have no card that can be swapped."
  | No_reserve_card -> "You have no reserve card to change."
  | Same_player_twice -> "Choose two different crew members."
  | Tile_range_too_small ->
      "The tile range must include at least 2 numbers (e.g., 1 to 5)."

let failure : Sync.failure -> string = function
  | Unreachable ->
      "Could not reach the game database. Check your connection and try again."
  | Refused ->
      "The game database refused access. Its security rules may have expired: \
       check Firestore → Rules in the Firebase console."
  | Unreadable ->
      "That room was made with a different version of the game. Create a new \
       one."
  | Missing -> "Room not found. Check the code."
  | Too_busy -> "Someone else was saving at the same time. Try again."
  | Server_error status ->
      Printf.sprintf "The game database had a problem (error %d). Try again."
        status

let bad_room_code = "Please enter a 5-character room code."
let bad_tile_numbers = "Enter whole numbers for the tile range."
