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
  | Some Scooter -> "🛵"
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

let space_picture : Space.t -> string = function
  | Train -> "🚂"
  | On_foot -> "🥾"
  | Paragliding -> "🪂"
  | Skis -> "🎿"
  | Scooter -> "🛵"
  | Bicycle -> "🚲"
  | Helicopter -> "🚁"
  | Fog _ -> "🌫️"
  | Storm -> "⛈️"
  | Donkey -> "🫏"
  | Jeep -> "🚙"
  | Machetes -> "🗡️"
  | Dog_sled -> "🛷"
  | Cable_car -> "🚡"
  | Ice -> "🧊"
  | Cracked_ice -> "🕳️"

let space_name : Space.t -> string = function
  | Train -> "Train"
  | On_foot -> "On Foot"
  | Paragliding -> "Paragliding"
  | Skis -> "Skis"
  | Scooter -> "Scooter"
  | Bicycle -> "Bicycle"
  | Helicopter -> "Helicopter"
  | Fog _ -> "Fog"
  | Storm -> "Storm"
  | Donkey -> "Donkey"
  | Jeep -> "Jeep"
  | Machetes -> "Machetes"
  | Dog_sled -> "Dog Sled"
  | Cable_car -> "Cable Car"
  | Ice -> "Ice"
  | Cracked_ice -> "Cracked Ice"

let space_rule : Space.t -> string = function
  | Train -> "No special rules."
  | On_foot ->
      "You must choose the task with the lower difficulty. Special and random \
       tasks count as 3."
  | Paragliding ->
      "Everyone puts 1 card face down, to be played in the final trick. You \
       can change yours before any trick. No communication."
  | Skis ->
      "After a trick with the skis (Blue 7), everyone passes their whole hand \
       to the left."
  | Scooter ->
      "Before the first trick, whoever has the scooter (Blue 1) picks another \
       player, and they secretly swap 1 card each."
  | Bicycle -> "You can't communicate while you hold a card with a bicycle."
  | Helicopter ->
      "After a trick with a helicopter, everyone secretly passes 1 card to \
       the left."
  | Fog size ->
      Printf.sprintf
        "You start with only %d cards (the guide has 1 more) and draw 1 after \
         each trick."
        size
  | Storm ->
      "Communicating flips a token. If it lands on red, you can't \
       communicate and the token is lost."
  | Donkey -> "The time marker moves 2 spaces after this task instead of 1."
  | Jeep ->
      "After trick 3, everyone puts 2 cards in the middle. They are shuffled \
       and dealt back."
  | Machetes ->
      "The task fails if a trick containing a machete adds up to 15 or 16."
  | Dog_sled ->
      "One player steers: they choose the task, allow or refuse any \
       communication, and may lead any trick."
  | Cable_car ->
      "If the task fails, the crew goes back to the stage's first cable car \
       space."
  | Ice -> "If the task fails, the crew moves 1 space back."
  | Cracked_ice ->
      "If the task succeeds, the crew moves backwards instead of forwards."

let place_picture : Game.place -> string = function
  | Space space -> space_picture space
  | Special_stage -> "⭐"

let place_name : Game.place -> string = function
  | Space space -> space_name space
  | Special_stage -> "Special Stage"

let place_rule : Game.place -> string = function
  | Space space -> space_rule space
  | Special_stage ->
      "7 cards are removed, so everyone gets 11. For stages 19 and 20, choose \
       Train instead: they use the full deck."

let machetes_failed trick =
  Printf.sprintf
    "🗡️ Trick %d had a machete and added up to 15 or 16, so the task has \
     failed."
    trick

let steering ~driver = driver ^ " is steering the dog sled."

let choice : Game.choice -> string = function
  | Reserve_card ->
      "🪂 Choose 1 card to place face down. You will play it in the final \
       trick."
  | Helicopter_card ->
      "🚁 A Helicopter was played! Choose 1 card to pass to your left."
  | Jeep_cards ->
      "🚙 Choose 2 cards for the Jeep. All 6 are shuffled and dealt back."

let scooter_offer =
  "🛵 You have the scooter (Blue 1). Choose a card, then who to swap it with. \
   They will choose which card to give you."

let scooter_return name =
  Printf.sprintf
    "🛵 %s has the scooter and is swapping a card with you. Choose a card to \
     give back."
    name

let scooter_waiting name = Printf.sprintf "🛵 Waiting for %s to choose..." name

let waiting_for names =
  Printf.sprintf "Waiting for %s to choose..." (String.concat " and " names)

let event name : Game.event -> string = function
  | Hands_passed ->
      "🎿 Skis (Blue 7) played! Everyone passed their entire hand to the left."
  | Helicopter_cards_passed -> "🚁 Everyone passed 1 card to the left."
  | Jeep_shuffled -> "🚙 Jeep shuffle complete! Everyone got 2 cards back."
  | Scooter_swapped (a, b) ->
      Printf.sprintf "🛵 %s and %s swapped a card." (name a) (name b)
  | Communication_failed seat ->
      Printf.sprintf
        "⛈️ %s tried to communicate, but the token landed on red." (name seat)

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
  | No_communication_here -> "You can't communicate while paragliding."
  | Holding_bicycle ->
      "You can't communicate while you hold a card with a bicycle."
  | Not_the_driver -> "Only the player steering the dog sled can do that."
  | Cannot_swap_with_yourself -> "Choose another crew member."
  | Communicated_card_must_stay ->
      "Communicated cards have to stay in your hand."
  | Guide_card_must_stay -> "Helicopter 4 cannot be exchanged."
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
