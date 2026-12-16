(** Every word the players see. Change wording here. *)

open Rules

let title = "The Crew: Journey to the Ends of the Earth"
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

let card (card : Card.t) = Printf.sprintf "%s %d" (suit card.suit) card.value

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

(* Tasks *)

let count thing n =
  Printf.sprintf "%d %s%s" n thing (if n = 1 then "" else "s")

let spaces = count "space"

(** With a proper minus sign. *)
let signed n = if n < 0 then Printf.sprintf "−%d" (-n) else string_of_int n

let difficulty : Task.difficulty -> string = function
  | Standard n -> spaces n
  | Special 0 -> "Special"
  | Special n -> "Special, " ^ signed n

let task : Game.task -> string = function
  | Numbered { number; _ } -> Printf.sprintf "Task %d" number
  | Written "" -> "No task entered"
  | Written text -> text

let pick_takers = function
  | 1 -> "Before seeing any cards, choose who will take on this task:"
  | n ->
      Printf.sprintf
        "Before seeing any cards, choose %d players to take on this task:" n

let vote = "Who will take on this task? Nobody sees your vote until all are in."
let vote_yes = "I'll take it"
let vote_no = "Not me"
let ghost_yes = "Ghost takes it"
let ghost_no = "Not Ghost"
let pick_volunteer = "More than one of you volunteered. Pick who takes it on."
let give_to name = "Give it to " ^ name

let ask : Task.ask -> string = function
  | Number _ -> "Choose your number."
  | Color -> "Choose a color."
  | Unused_color -> "Choose a color that nobody has named yet."
  | Neighbor -> "Choose a player."
  | Own_card -> "Choose one of your cards to lay face up."

let secret_question = "Only you will see this until the round is over."

let answer name : Task.answer -> string = function
  | Number_is n -> string_of_int n
  | Color_is color -> suit color
  | Player_is seat -> name seat
  | Card_is c -> card c

let target n = Printf.sprintf "The guide must win exactly %d." n

let target_hidden =
  "The others know how many you must win. You will find out at the end."

let noted ~name cards =
  Printf.sprintf "%s must win %s." name
    (String.concat " and " (List.map card cards))

let noted_hidden ~name count =
  Printf.sprintf "%s drew %s." name
    (if count = 1 then "a secret card" else "two secret cards")

let key thing seat = Printf.sprintf "%s %d" thing (Seat.index seat)

(* Playing a card *)

let lead = "You lead. Play any card."
let in_words : Card.suit -> string = function
  | Helicopter -> "helicopters"
  | (Pink | Blue | Green | Yellow) as color ->
      String.lowercase_ascii (suit color)

let follow suit = Printf.sprintf "Follow %s." (in_words suit)

let cannot_follow suit =
  Printf.sprintf "You have no %s, so play anything." (in_words suit)

let points_so_far n = Printf.sprintf "So far: %s" (signed n)

let guess =
  "🔍 Work out together which card was missing, then choose it here."

let guessed ~hidden ~guess =
  Printf.sprintf "The missing card was %s. You said %s." (card hidden)
    (card guess)

let verdict : Task.verdict option -> string = function
  | Some (Succeeded _) -> "✅ It looks like you did it!"
  | Some Failed -> "❌ It looks like the task failed."
  | Some (Undecided _) -> "The task isn't decided yet."
  | None -> "Did you do it? The app can't judge a task that was typed in."

let verdict_note = "This is only a suggestion. You have the last word."

let keep_playing_note =
  "Not settled yet? This closes for everyone, and comes back after the last \
   trick."

let keep_playing = "Keep Playing"
let succeeded = "✓ Succeeded"
let failed = "✗ Failed"

let past_round ({ place; task = t; spaces = n } : Game.past_round) =
  Printf.sprintf "%s %s • %s • %s" (place_picture place) (place_name place)
    (task t)
    (if n = 0 then "failed" else spaces n)

(* Playing with Ghost *)

let for_ghost = "For Ghost"

let ghost_offer =
  "Only two of you? Ghost can be your third crew member. Whoever isn't the \
   guide is the scout, and plays for Ghost. You get 2 communication tokens."

let ghost_seat name = "👻 Add Ghost After " ^ name

let ghost_hand ~face_down =
  if face_down = 0 then "All of Ghost's cards are face up."
  else Printf.sprintf
    "Only the face-up cards can be played. %d more are face down underneath, \
     and turn over after the trick."
    face_down

(* Taking back a card *)

let take_backs_rule =
  "House rule, for the rounds you deal: after playing a card, you may take it \
   back and communicate it instead, until someone else acts. The button appears \
   at the top of your hand."

let take_backs_on =
  "After playing a card, you may take it back and communicate it instead, \
   until someone else acts."

let take_back card_ position =
  Printf.sprintf "Take back %s and communicate it: %s" (card card_)
    (position_meaning position)

let no_take_back card_ why =
  Printf.sprintf "You can't take back %s. %s" (card card_)
    why

let event name : Game.event -> string = function
  | Took_back seat ->
      Printf.sprintf "↩️ %s took back a card and communicated it instead."
        (name seat)
  | Nobody_volunteered ->
      "Nobody who can take the task volunteered, so everyone votes again."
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
  Printf.sprintf "Round complete! All %d tricks played." tricks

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
      "All the communication tokens have been used this round."
  | No_communication_here -> "You can't communicate while paragliding."
  | Holding_bicycle ->
      "You can't communicate while you hold a card with a bicycle."
  | Not_the_driver -> "Only the player steering the dog sled can do that."
  | Cannot_swap_with_yourself -> "Choose another crew member."
  | Communicated_card_must_stay ->
      "Communicated cards have to stay in your hand."
  | Guide_card_must_stay -> "Helicopter 4 cannot be exchanged."
  | No_reserve_card -> "You have no reserve card to change."
  | No_such_task -> "Task cards are numbered from 1 to 104."
  | Wrong_takers 1 -> "Choose 1 player to take on the task."
  | Wrong_takers n -> Printf.sprintf "Choose %d players to take on the task." n
  | Not_a_choice -> "That can't be chosen any more."
  | Already_face_up -> "That card is already face up for the task."
  | Task_forbids_communication ->
      "The task doesn't let you communicate this round."
  | Tricks_left -> "Finish all the tricks first."
  | Already_recorded -> "That round has already been recorded."
  | Needs_two_players -> "Ghost only plays when there are exactly 2 of you."
  | Ghost_cannot_communicate -> "Ghost can't communicate."
  | Cannot_take_back -> "It's too late: something has happened since."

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
