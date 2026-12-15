type mode =
  | Standard
  | Small_deck
  | Fog of int
  | Scooter
  | Helicopter_pass
  | Skis
  | Jeep
  | Paragliding
[@@deriving eq, show { with_path = false }, yojson]

type settings = {
  mode : mode;
  note : string;
  allow_swaps : bool;
  strict_communication : bool;
}
[@@deriving eq, show { with_path = false }, yojson]

let default_settings =
  { mode = Standard; note = ""; allow_swaps = true; strict_communication = true }

type player = { id : string; name : string }
[@@deriving eq, show { with_path = false }, yojson]

type play = { seat : Seat.t; card : Card.t }
[@@deriving eq, show { with_path = false }, yojson]

type trick = { winner : Seat.t; plays : play list }
[@@deriving eq, show { with_path = false }, yojson]

type position = Top | Middle | Bottom
[@@deriving eq, show { with_path = false }, yojson]

type communication = { card : Card.t; position : position }
[@@deriving eq, show { with_path = false }, yojson]

type choice = Reserve_card | Helicopter_card | Jeep_cards
[@@deriving eq, show { with_path = false }, yojson]

type pending =
  | Scooter_swap of Seat.t
  | Choosing of { choice : choice; picks : Card.t list Seat.each }
[@@deriving eq, show { with_path = false }, yojson]

type tiles = { low : int; high : int; drawn : (Seat.t * int) list }
[@@deriving eq, show { with_path = false }, yojson]

type event =
  | Hands_passed
  | Helicopter_cards_passed
  | Jeep_shuffled
  | Scooter_swapped of Seat.t * Seat.t
  | Cards_swapped of Seat.t * Seat.t
[@@deriving eq, show { with_path = false }, yojson]

type round = {
  guide : Seat.t;
  hands : Card.t list Seat.each;
  reserves : Card.t option Seat.each;
  removed : Card.t list;
  draw_pile : Card.t list;
  table : play list;
  tricks : trick list;
  communications : communication list;
  pending : pending option;
  tiles : tiles option;
  event : event option;
}
[@@deriving eq, show { with_path = false }, yojson]

type room = {
  rev : int;
  crew : player list;
  settings : settings;
  round : round option;
}
[@@deriving eq, show { with_path = false }, yojson]

type action =
  | Join of player
  | Add_crewmate
  | Deal of { settings : settings; seed : int }
  | End_round
  | Play of { seat : Seat.t; card : Card.t }
  | Communicate of { seat : Seat.t; card : Card.t; position : position }
  | Swap of { seat : Seat.t; target : Seat.t; card : Card.t; seed : int }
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
[@@deriving show { with_path = false }]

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
[@@deriving show { with_path = false }]

let ( let* ) = Result.bind
let check condition error = if condition then Ok () else Error error

(* Questions *)

let create player =
  { rev = 0; crew = [ player ]; settings = default_settings; round = None }

let seat_of room id =
  List.find_opt
    (fun seat ->
      match List.nth_opt room.crew (Seat.index seat) with
      | Some player -> String.equal player.id id
      | None -> false)
    Seat.all

let name room seat =
  match List.nth_opt room.crew (Seat.index seat) with
  | Some player -> player.name
  | None -> "Empty seat"

let total_tricks round =
  (List.length Card.deck - List.length round.removed) / List.length Seat.all

let finished round = List.length round.tricks >= total_tricks round

let trick_number round =
  min (List.length round.tricks + 1) (total_tricks round)

let on_final_trick round =
  List.length round.tricks = total_tricks round - 1

let leader round =
  match round.tricks with [] -> round.guide | trick :: _ -> trick.winner

let turn round =
  if finished round || Option.is_some round.pending then None
  else List.nth_opt (Seat.from (leader round)) (List.length round.table)

let tricks_won round seat =
  List.length (List.filter (fun t -> Seat.equal t.winner seat) round.tricks)

let hand round seat = Seat.get round.hands seat

let legal_plays round seat =
  if turn round <> Some seat then []
  else
    match Seat.get round.reserves seat with
    | Some card when on_final_trick round -> [ card ]
    | Some _ | None -> (
        let hand = hand round seat in
        match round.table with
        | [] -> hand
        | lead :: _ -> (
            let follows (card : Card.t) =
              Card.equal_suit card.suit lead.card.suit
            in
            match List.filter follows hand with [] -> hand | same -> same))

let winner (plays : play list) =
  match plays with
  | [] -> invalid_arg "Game.winner: empty trick"
  | lead :: rest ->
      let beats (a : Card.t) (b : Card.t) =
        match (a.suit, b.suit) with
        | Helicopter, Helicopter -> a.value > b.value
        | Helicopter, _ -> true
        | _, Helicopter -> false
        | _ -> Card.equal_suit a.suit b.suit && a.value > b.value
      in
      let best =
        List.fold_left
          (fun (best : play) (play : play) ->
            if beats play.card best.card then play else best)
          lead rest
      in
      best.seat

let tokens = 3
let tokens_left round = max 0 (tokens - List.length round.communications)

let positions hand (card : Card.t) =
  match card.suit with
  | Helicopter -> []
  | Pink | Blue | Green | Yellow -> (
      let others =
        List.filter
          (fun (c : Card.t) ->
            Card.equal_suit c.suit card.suit && c.value <> card.value)
          hand
      in
      let all_others test = List.for_all (fun (c : Card.t) -> test c.value) in
      match others with
      | [] -> [ Middle ]
      | _ when all_others (fun v -> v < card.value) others -> [ Top ]
      | _ when all_others (fun v -> v > card.value) others -> [ Bottom ]
      | _ -> [])

type whereabouts = Held_by of Seat.t | Played_by of Seat.t

let whereabouts round card =
  let holds seat =
    Card.mem card (hand round seat)
    || Option.equal Card.equal (Seat.get round.reserves seat) (Some card)
  in
  match List.find_opt holds Seat.all with
  | Some seat -> Some (Held_by seat)
  | None ->
      round.table @ List.concat_map (fun t -> t.plays) round.tricks
      |> List.find_opt (fun (play : play) -> Card.equal play.card card)
      |> Option.map (fun (play : play) -> Played_by play.seat)

let is_communicated round card =
  List.exists
    (fun (c : communication) -> Card.equal c.card card)
    round.communications

let swappable round seat =
  List.filter (fun c -> not (is_communicated round c)) (hand round seat)

let cards_to_choose = function
  | Reserve_card | Helicopter_card -> 1
  | Jeep_cards -> 2

let choosable round choice seat =
  let preferred = swappable round seat in
  if List.length preferred >= cards_to_choose choice then preferred
  else hand round seat

(* Dealing *)

let no_picks = Seat.init (fun _ -> [])

(** Deal [cards] around the table, one at a time, starting from [seat]. *)
let deal_around seat cards =
  let hands, _ =
    List.fold_left
      (fun (hands, seat) card ->
        (Seat.update hands seat (List.cons card), Seat.left seat))
      (no_picks, seat) cards
  in
  hands

let deal_fog size seat cards =
  let cards = Card.remove Card.guide cards in
  let guide_hand, cards = Random_order.take size cards in
  let left_hand, cards = Random_order.take size cards in
  let right_hand, draw_pile = Random_order.take size cards in
  let hands =
    Seat.set no_picks seat (Card.guide :: guide_hand) |> fun hands ->
    Seat.set hands (Seat.left seat) left_hand |> fun hands ->
    Seat.set hands (Seat.right seat) right_hand
  in
  (hands, draw_pile)

let clamp low high n = max low (min high n)

let deal settings seed =
  let cards = Random_order.shuffle seed Card.deck in
  let first =
    match Random_order.shuffle (seed lxor 0x2a5a680) Seat.all with
    | seat :: _ -> seat
    | [] -> Seat.First
  in
  let removed, cards =
    match settings.mode with
    | Small_deck ->
        let removed, _ =
          Random_order.take 7 (Card.remove Card.guide cards)
        in
        (removed, Card.diff cards removed)
    | Standard | Fog _ | Scooter | Helicopter_pass | Skis | Jeep | Paragliding
      ->
        ([], cards)
  in
  let hands, draw_pile =
    match settings.mode with
    | Fog size -> deal_fog (clamp 3 12 size) first cards
    | Standard | Small_deck | Scooter | Helicopter_pass | Skis | Jeep
    | Paragliding ->
        (deal_around first cards, [])
  in
  let hands = Seat.init (fun seat -> Card.sort (Seat.get hands seat)) in
  let holder card =
    List.find_opt (fun seat -> Card.mem card (Seat.get hands seat)) Seat.all
  in
  let pending =
    match settings.mode with
    | Scooter ->
        Option.map (fun seat -> Scooter_swap seat) (holder Card.scooter)
    | Paragliding -> Some (Choosing { choice = Reserve_card; picks = no_picks })
    | Standard | Small_deck | Fog _ | Helicopter_pass | Skis | Jeep -> None
  in
  {
    guide = Option.value (holder Card.guide) ~default:first;
    hands;
    reserves = Seat.init (fun _ -> None);
    removed = Card.sort removed;
    draw_pile;
    table = [];
    tricks = [];
    communications = [];
    pending;
    tiles = None;
    event = None;
  }

(* Moving cards between hands *)

let add_cards hands seat cards =
  Seat.update hands seat (fun hand -> Card.sort (cards @ hand))

let remove_cards hands seat cards =
  Seat.update hands seat (fun hand -> Card.diff hand cards)

(** Everyone hands [given] to the player on their left. *)
let pass_left hands given =
  List.fold_left
    (fun hands seat -> add_cards hands (Seat.left seat) (Seat.get given seat))
    (Seat.init (fun seat -> Card.diff (Seat.get hands seat) (Seat.get given seat)))
    Seat.all

let exchange hands (seat, card) (target, other) =
  let hands = remove_cards hands seat [ card ] in
  let hands = remove_cards hands target [ other ] in
  add_cards (add_cards hands seat [ other ]) target [ card ]

(* Completing a trick *)

let draw_after_trick round =
  let order = Seat.from (leader round) in
  let drawn, draw_pile = Random_order.take (List.length order) round.draw_pile in
  let hands =
    List.fold_left2
      (fun hands seat card -> add_cards hands seat [ card ])
      round.hands
      (fst (Random_order.take (List.length drawn) order))
      drawn
  in
  { round with hands; draw_pile }

let complete_trick mode round =
  let plays = round.table in
  let round =
    {
      round with
      table = [];
      tricks = { winner = winner plays; plays } :: round.tricks;
      event = None;
    }
  in
  let played test = List.exists (fun (p : play) -> test p.card) plays in
  if finished round then round
  else
    match mode with
    | Fog _ -> draw_after_trick round
    | Skis when played (Card.equal Card.skis) ->
        {
          round with
          hands = pass_left round.hands round.hands;
          event = Some Hands_passed;
        }
    | Helicopter_pass
      when played (fun card -> Card.equal_suit card.suit Helicopter) ->
        let pending =
          Some (Choosing { choice = Helicopter_card; picks = no_picks })
        in
        { round with pending }
    | Jeep when List.length round.tricks = 3 ->
        let pending =
          Some (Choosing { choice = Jeep_cards; picks = no_picks })
        in
        { round with pending }
    | Standard | Small_deck | Scooter | Helicopter_pass | Skis | Jeep
    | Paragliding ->
        round

(* Actions within a round *)

let check_playing round =
  let* () = check (not (finished round)) Round_over in
  check (Option.is_none round.pending) Special_action_pending

let check_between_tricks round =
  let* () = check_playing round in
  check (round.table = []) Trick_in_progress

let play settings round seat card =
  let* () = check_playing round in
  let* () = check (turn round = Some seat) Not_your_turn in
  let reserve = Seat.get round.reserves seat in
  let from_reserve = Option.equal Card.equal reserve (Some card) in
  let* () =
    check (from_reserve || Card.mem card (hand round seat)) Card_not_in_hand
  in
  let* () =
    if Card.mem card (legal_plays round seat) then Ok ()
    else
      match (reserve, round.table) with
      | Some _, _ when on_final_trick round -> Error Must_play_reserve
      | _ when from_reserve -> Error Card_not_in_hand
      | _, lead :: _ -> Error (Must_follow_suit lead.card.suit)
      | _, [] -> Error Card_not_in_hand
  in
  let round =
    if from_reserve then
      { round with reserves = Seat.set round.reserves seat None }
    else { round with hands = remove_cards round.hands seat [ card ] }
  in
  let round = { round with table = round.table @ [ { seat; card } ] } in
  if List.length round.table < List.length Seat.all then Ok round
  else Ok (complete_trick settings.mode round)

let communicate settings round seat (card : Card.t) position =
  let strict = settings.strict_communication in
  let* () = check_playing round in
  let* () = check ((not strict) || round.table = []) Trick_in_progress in
  let* () = check ((not strict) || tokens_left round > 0) No_tokens_left in
  let* () = check (Card.mem card (hand round seat)) Card_not_in_hand in
  let* () =
    check
      (not (Card.equal_suit card.suit Helicopter))
      Helicopters_cannot_be_communicated
  in
  let* () = check (not (is_communicated round card)) Already_communicated in
  let* () =
    check
      (List.mem position (positions (hand round seat) card))
      Not_highest_lowest_or_only
  in
  Ok
    {
      round with
      communications = round.communications @ [ { card; position } ];
    }

let pick_random seed cards =
  match Random_order.shuffle seed cards with
  | card :: _ -> Ok card
  | [] -> Error Nothing_to_swap

let swap settings round seat target card seed =
  let* () = check settings.allow_swaps Swaps_disabled in
  let* () = check_between_tricks round in
  let* () = check (not (Seat.equal seat target)) Cannot_swap_with_yourself in
  let* () = check (Card.mem card (hand round seat)) Card_not_in_hand in
  let* () =
    check (not (is_communicated round card)) Communicated_card_must_stay
  in
  let* other = pick_random seed (swappable round target) in
  Ok
    {
      round with
      hands = exchange round.hands (seat, card) (target, other);
      event = Some (Cards_swapped (seat, target));
    }

let swap_for_scooter round seat target card seed =
  let* () =
    match round.pending with
    | Some (Scooter_swap actor) -> check (Seat.equal actor seat) Not_your_turn
    | Some (Choosing _) | None -> Error No_special_action
  in
  let* () = check (not (Seat.equal seat target)) Cannot_swap_with_yourself in
  let* () = check (Card.mem card (hand round seat)) Card_not_in_hand in
  let* () = check (not (Card.equal card Card.guide)) Guide_card_must_stay in
  let* other =
    pick_random seed (Card.remove Card.guide (swappable round target))
  in
  Ok
    {
      round with
      hands = exchange round.hands (seat, card) (target, other);
      pending = None;
      event = Some (Scooter_swapped (seat, target));
    }

let resolve_choice round choice picks seed =
  let round = { round with pending = None } in
  match choice with
  | Reserve_card ->
      {
        round with
        hands =
          Seat.init (fun s -> Card.diff (hand round s) (Seat.get picks s));
        reserves = Seat.init (fun s -> List.nth_opt (Seat.get picks s) 0);
      }
  | Helicopter_card ->
      {
        round with
        hands = pass_left round.hands picks;
        event = Some Helicopter_cards_passed;
      }
  | Jeep_cards ->
      let pool = List.concat_map (Seat.get picks) Seat.all in
      let dealt = deal_around Seat.First (Random_order.shuffle seed pool) in
      let swap_in s =
        Card.sort
          (Seat.get dealt s @ Card.diff (hand round s) (Seat.get picks s))
      in
      { round with hands = Seat.init swap_in; event = Some Jeep_shuffled }

let choose round seat cards seed =
  match round.pending with
  | None | Some (Scooter_swap _) -> Error No_special_action
  | Some (Choosing { choice; picks }) ->
      let* () = check (Seat.get picks seat = []) Already_chosen in
      let wanted = cards_to_choose choice in
      let cards = List.sort_uniq Card.compare cards in
      let* () =
        check (List.length cards = wanted) (Wrong_number_of_cards wanted)
      in
      let in_hand card = Card.mem card (hand round seat) in
      let* () = check (List.for_all in_hand cards) Card_not_in_hand in
      let allowed = choosable round choice seat in
      let* () =
        check
          (List.for_all (fun card -> Card.mem card allowed) cards)
          Communicated_card_must_stay
      in
      let picks = Seat.set picks seat cards in
      if Seat.for_all (fun picked -> picked <> []) picks then
        Ok (resolve_choice round choice picks seed)
      else Ok { round with pending = Some (Choosing { choice; picks }) }

let change_reserve round seat card =
  let* () = check_between_tricks round in
  let* () = check (Card.mem card (hand round seat)) Card_not_in_hand in
  let* () =
    check (not (is_communicated round card)) Communicated_card_must_stay
  in
  match Seat.get round.reserves seat with
  | None -> Error No_reserve_card
  | Some reserve ->
      let hands = remove_cards round.hands seat [ card ] in
      Ok
        {
          round with
          hands = add_cards hands seat [ reserve ];
          reserves = Seat.set round.reserves seat (Some card);
        }

let draw_tiles round one other low high seed =
  let* () = check (not (Seat.equal one other)) Same_player_twice in
  let* () = check (low < high && high - low < 1000) Tile_range_too_small in
  let numbers = List.init (high - low + 1) (fun i -> low + i) in
  match Random_order.shuffle seed numbers with
  | a :: b :: _ ->
      Ok
        { round with tiles = Some { low; high; drawn = [ (one, a); (other, b) ] } }
  | _ -> Error Tile_range_too_small

(* Rooms *)

let join room player =
  if List.exists (fun p -> String.equal p.id player.id) room.crew then
    Error Already_joined
  else if List.length room.crew >= List.length Seat.all then Error Room_full
  else Ok { room with crew = room.crew @ [ player ] }

let apply room action =
  let in_round f =
    match room.round with
    | None -> Error No_round
    | Some round ->
        let* round = f round in
        Ok { room with round = Some round }
  in
  let* room =
    match action with
    | Join player -> join room player
    | Add_crewmate ->
        let n = string_of_int (List.length room.crew + 1) in
        join room { id = "sim_" ^ n; name = "Crewmate " ^ n }
    | Deal { settings; seed } ->
        let* () = check (Option.is_none room.round) Round_in_progress in
        let* () =
          check
            (List.length room.crew = List.length Seat.all)
            Needs_three_players
        in
        Ok { room with settings; round = Some (deal settings seed) }
    | End_round ->
        (* Fine to repeat, since several people may click "New Round". *)
        Ok { room with round = None }
    | Play { seat; card } ->
        in_round (fun round -> play room.settings round seat card)
    | Communicate { seat; card; position } ->
        in_round (fun round ->
            communicate room.settings round seat card position)
    | Swap { seat; target; card; seed } ->
        in_round (fun round -> swap room.settings round seat target card seed)
    | Swap_for_scooter { seat; target; card; seed } ->
        in_round (fun round -> swap_for_scooter round seat target card seed)
    | Choose { seat; cards; seed } ->
        in_round (fun round -> choose round seat cards seed)
    | Change_reserve { seat; card } ->
        in_round (fun round -> change_reserve round seat card)
    | Draw_tiles { one; other; low; high; seed } ->
        in_round (fun round -> draw_tiles round one other low high seed)
    | Clear_tiles -> in_round (fun round -> Ok { round with tiles = None })
  in
  Ok { room with rev = room.rev + 1 }
