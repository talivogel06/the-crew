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
  | Helicopter -> "✚"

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
  | Special_stage _ -> "⭐"

let place_name : Game.place -> string = function
  | Space space -> space_name space
  | Special_stage { stage; _ } -> Printf.sprintf "Stage %d" stage

let place_rule : Game.place -> string = function
  | Space space -> space_rule space
  | Special_stage { stage; _ } -> (
      match Stage.find stage with
      | Some { name; attempts; tasks = [ _ ]; _ } ->
          Printf.sprintf "%s. One task, with %d attempts." name attempts
      | Some { name; attempts; tasks; _ } ->
          Printf.sprintf "%s. %d tasks, with %d attempts each." name
            (List.length tasks) attempts
      | None -> "")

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

(** The outline of a meeple, 100 wide. *)
let meeple =
  "M50 6c10 0 18 8 18 18 0 5-1 8-3 11 14 4 29 10 29 19 0 8-12 9-21 8 3 10 12 20 17 30 2 4 0 6-4 6H62c-3 0-4-1-5-4-2-5-4-10-7-10s-5 5-7 10c-1 3-2 4-5 4H14c-4 0-6-2-4-6 5-10 14-20 17-30-9 1-21 0-21-8 0-9 15-15 29-19-2-3-3-6-3-11C32 14 40 6 50 6z"

let stage_title number =
  match (Logbook.find number, Stage.find number) with
  | Some { from; destination; _ }, _ when from = destination ->
      Printf.sprintf "Stage %d: %s" number from
  | Some { from; destination; _ }, _ ->
      Printf.sprintf "Stage %d: %s to %s" number from destination
  | None, Some { name; _ } -> Printf.sprintf "Stage %d: %s" number name
  | None, None -> Printf.sprintf "Stage %d" number

let which_stage = "Which stage are you on?"
let change_stage = "Change Stage"
let pick_by_hand = "Just Pick a Space"
let follow_logbook = "Follow the Logbook"
let next_stage number = "On to " ^ stage_title number

(** A score, where less is better. *)
let score n = if n > 0 then Printf.sprintf "+%d" n else signed n

let markers (journey : Journey.t) ~spaces_left =
  let you = Printf.sprintf "You are %s from the airplane" (spaces spaces_left) in
  match (journey.time_left, journey.extra) with
  | 0, 0 -> you ^ ". The time marker is there, so every task from here adds 1 to your score."
  | 0, n ->
      Printf.sprintf "%s. The time marker is there, and your score is %s so far."
        you (score n)
  | n, _ -> Printf.sprintf "%s. The time marker is %s from it." you (spaces n)

let arrival (stage : Logbook.t) n =
  Printf.sprintf "You made it to %s! Score: %s%s" stage.destination (score n)
    (if stage.number = 1 then ". The first stage is only for practice." else ".")

let choose_route = "Choose a route:"

let route_note (stage : Logbook.t) =
  match stage.number with
  | 21 -> "Route B has 1 pile of tasks, and route C has 3."
  | 15 ->
      "On route A, you can still choose the shortcut until you pass the place \
       where it splits off."
  | _ -> ""

let fix_markers = "Something wrong with the markers?"
let total_score n = "Total: " ^ score n
let final_score n = "Without your worst stage: " ^ score n
let shuffle_note =
  "Shuffle the task cards into two face-down piles. Nobody needs the real \
   ones. Tasks 1–6 are easier, for a first game."

let shuffle_all = "Shuffle All the Tasks"
let shuffle_easy_first = "Shuffle, with 1–6 on Top"

let piles_note =
  "Choose a pile by how many spaces it's worth, and turn over its top card."

let easier_one = "On foot, you have to take the easier one."

let task_back : Task_piles.back -> string * string = function
  | Difficulty n -> (string_of_int n, if n = 1 then "space" else "spaces")
  | Special_back -> ("★", "Special")
  | Random_back -> ("?", "Random")

let turn_over_task = "Turn Over"
let discard_task = "Discard"
let already_discarded = "Discarded once this stage"
let no_random_discards = "Random tasks can't be discarded"
let put_back_task = "Put It Back"
let type_instead = "Type a Task Instead"
let draw_instead = "Draw from the Piles Instead"
let new_stage = "Starting a new stage?"

let new_stage_note =
  "Each pile can be discarded from once per stage. Press New Stage to allow it \
   again. Stage 21 uses 1 pile on route B, and 3 on route C."

let pile_count n = Printf.sprintf "Use %s" (count "Pile" n)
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
  match place with
  | Space _ ->
      Printf.sprintf "%s %s • %s • %s" (place_picture place) (place_name place)
        (task t)
        (if n = 0 then "failed" else spaces n)
  | Special_stage { task; _ } ->
      Printf.sprintf "%s %s • Task %d • %s" (place_picture place)
        (place_name place) (task + 1)
        (if n = 0 then "failed" else "done")

(* Special stages *)

let stage (s : Stage.t) = Printf.sprintf "%d. %s" s.number s.name

let outcome ~allowed : Stage.outcome -> string = function
  | Open failed -> Printf.sprintf "Attempt %d of %d" (failed + 1) allowed
  | Done_in 1 -> "Done on the first attempt"
  | Done_in n -> Printf.sprintf "Done on attempt %d" n
  | Given_up -> "Not completed"

let stage_score n =
  Printf.sprintf "Score for this stage: %s. Write it in the logbook." (signed n)

let bonus_left = "You can still turn that into −3 with the bonus task."
let talk_it_over =
  "Talk it over, without giving away your cards. Then anyone can choose."
let who_leads = "Who leads the first trick?"
let lead_with name = name ^ " Leads"

let stage_ask : Stage.ask -> string = function
  | May_fly n -> Printf.sprintf "Fly to %d?" n
  | Which_marker { cover; _ } ->
      Printf.sprintf "That trick added up to %d. Which marker moves there?" cover
  | Which_tower c -> Printf.sprintf "Where does %s go?" (card c)
  | Where_to_start { card = c; _ } ->
      Printf.sprintf "Where on the clock does %s go?"
        (card c)
  | Crocodile -> "A crocodile! Turn over a card from that trick. Green means it bites."

let anyone_turns_over = "Anyone can turn it over."
let turn_over = "Turn Over a Card"

let decision : Stage.decision -> string = function
  | Fly true -> "Fly There"
  | Fly false -> "Stay Here"
  | Uncover n -> Printf.sprintf "Move the One on %d" n
  | Tower 0 -> "Tower of 4"
  | Tower _ -> "Tower of 5"
  | Start 0 -> "Top Left"
  | Start 3 -> "Top Right"
  | Start 5 -> "Bottom Right"
  | Start 7 -> "Bottom Left"
  | Start _ -> "On Its Number"
  | Reveal _ -> turn_over

let revealed (c : Card.t) =
  Printf.sprintf "The crocodile's card was %s. %s" (card c)
    (if Card.equal_suit c.suit Green then "It bit you!" else "You're safe.")

let deal_again = "Shuffle and Deal Again"

let deal_again_now =
  "You can stop this deal early. The crew stays where it is on the river."

let deal_again_note =
  "All the cards have been played. Your second and last deal starts from where \
   you are on the river, with the same guide."

(* Playing with Ghost *)

let for_ghost = "For Ghost"

let ghost_offer =
  "Only two of you? Ghost can be your third crew member. Whoever isn't the \
   guide is the scout, and plays for Ghost. You get 2 communication tokens."

let play_order names =
  match names with
  | first :: _ :: _ ->
      Printf.sprintf "Turns go %s, and then back to %s."
        (String.concat " → " names) first
  | _ -> "Turns go in seat order."

let swap_with name = "⇄ Swap with " ^ name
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
  | No_such_stage -> "There is no such special stage."
  | Markers_moved ->
      "Someone else just moved the markers. Take another look at the map."
  | Piles_changed ->
      "Someone else just chose a task or changed the piles. Take another look."
  | Crew_changed -> "Someone just joined or left. Try again."
  | No_more_deals -> "The cards have already been dealt again."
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
