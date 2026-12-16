type place = Space of Space.t | Special_stage
[@@deriving eq, show { with_path = false }, yojson]

type task = Numbered of { number : int; takers : Seat.t list } | Written of string
[@@deriving eq, show { with_path = false }, yojson]

type past_round = { place : place; task : task; spaces : int }
[@@deriving eq, show { with_path = false }, yojson]

type settings = { place : place; driver : Seat.t; task : task }
[@@deriving eq, show { with_path = false }, yojson]

let default_settings =
  { place = Space Train; driver = First; task = Written "" }

type player = { id : string; name : string }
[@@deriving eq, show { with_path = false }, yojson]

type play = Trick.play = { seat : Seat.t; card : Card.t }
[@@deriving eq, show { with_path = false }, yojson]

type trick = Trick.t = { winner : Seat.t; plays : play list }
[@@deriving eq, show { with_path = false }, yojson]

type position = Top | Middle | Bottom
[@@deriving eq, show { with_path = false }, yojson]

type communication = { card : Card.t; position : position }
[@@deriving eq, show { with_path = false }, yojson]

type choice = Reserve_card | Helicopter_card | Jeep_cards
[@@deriving eq, show { with_path = false }, yojson]

type pending =
  | Voting of bool option Seat.each
  | Picking_taker of Seat.t list
  | Questions
  | Scooter_swap of { holder : Seat.t; offer : (Seat.t * Card.t) option }
  | Choosing of { choice : choice; picks : Card.t list Seat.each }
[@@deriving eq, show { with_path = false }, yojson]

type event =
  | Nobody_volunteered
  | Hands_passed
  | Helicopter_cards_passed
  | Jeep_shuffled
  | Scooter_swapped of Seat.t * Seat.t
  | Communication_failed of Seat.t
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
  lost_tokens : int;
  steered : Seat.t option;
  pending : pending list;
  takers : Seat.t list;
  noted : (Seat.t * Card.t) list;
  target : int option;
  answers : Task.answer option list;
  hidden : Card.t option;
  guess : Card.t option;
  event : event option;
}
[@@deriving eq, show { with_path = false }, yojson]

type room = {
  rev : int;
  crew : player list;
  settings : settings;
  results : past_round list;
  round : round option;
}
[@@deriving eq, show { with_path = false }, yojson]

type action =
  | Join of player
  | Add_crewmate
  | Deal of { settings : settings; seed : int }
  | End_round
  | Play of { seat : Seat.t; card : Card.t }
  | Communicate of {
      seat : Seat.t;
      card : Card.t;
      position : position;
      seed : int;
    }
  | Offer_swap of { seat : Seat.t; target : Seat.t; card : Card.t }
  | Return_swap of { seat : Seat.t; card : Card.t }
  | Steer of { seat : Seat.t; lead : bool }
  | Choose of { seat : Seat.t; cards : Card.t list; seed : int }
  | Change_reserve of { seat : Seat.t; card : Card.t }
  | Vote of { seat : Seat.t; willing : bool }
  | Pick_taker of { seat : Seat.t; taker : Seat.t }
  | Answer of { seat : Seat.t; question : int; answer : Task.answer }
  | Guess of Card.t
  | Finish of { result : int; spaces : int }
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
  | No_communication_here
  | Holding_bicycle
  | Not_the_driver
  | Cannot_swap_with_yourself
  | Communicated_card_must_stay
  | Guide_card_must_stay
  | No_reserve_card
  | No_such_task
  | Wrong_takers of int
  | Not_a_choice
  | Already_face_up
  | Task_forbids_communication
  | Tricks_left
  | Already_recorded
[@@deriving show { with_path = false }]

let ( let* ) = Result.bind
let check condition error = if condition then Ok () else Error error

(* Questions *)

let create player =
  { rev = 0; crew = [ player ]; settings = default_settings; results = []; round = None }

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
  let out = List.length round.removed + List.length (Option.to_list round.hidden) in
  (List.length Card.deck - out) / List.length Seat.all

let finished round = List.length round.tricks >= total_tricks round

let trick_number round =
  min (List.length round.tricks + 1) (total_tricks round)

let on_final_trick round =
  List.length round.tricks = total_tricks round - 1

let usual_leader round =
  match round.tricks with [] -> round.guide | trick :: _ -> trick.winner

let leader round = Option.value round.steered ~default:(usual_leader round)

let turn round =
  if finished round || round.pending <> [] then None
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

let tokens = 3

let tokens_left round =
  max 0 (tokens - List.length round.communications - round.lost_tokens)

let is_machete card =
  match Card.symbol card with
  | Some Machete -> true
  | Some (Scooter | Skis | Bicycle) | None -> false

let is_bicycle card =
  match Card.symbol card with
  | Some Bicycle -> true
  | Some (Scooter | Skis | Machete) | None -> false

let machete_trick settings round =
  let fails trick =
    let total = Trick.total trick in
    List.exists is_machete (Trick.cards trick) && (total = 15 || total = 16)
  in
  match settings.place with
  | Space Machetes ->
      List.rev round.tricks
      |> List.mapi (fun i trick -> (i + 1, trick))
      |> List.find_opt (fun (_, trick) -> fails trick)
      |> Option.map fst
  | Space _ | Special_stage -> None

(* The task *)

let task settings =
  match settings.task with
  | Numbered { number; _ } -> Task.find number
  | Written _ -> None

let guide settings round =
  match task settings with
  | Some { removes_card = true; _ } -> None
  | Some _ | None -> Some round.guide

let questions settings round =
  let seat (q : Task.question) =
    Task.seat_of_role ~guide:round.guide ~takers:round.takers q.who
  in
  let is_assigned =
    not
      (List.exists
         (function Voting _ | Picking_taker _ -> true | _ -> false)
         round.pending)
  in
  match task settings with
  | Some task when is_assigned ->
      List.mapi
        (fun i q -> (i, seat q, q, List.nth round.answers i))
        task.questions
  | Some _ | None -> []

(** Public questions are answered one at a time, in order. Secret ones can be
    answered together, since nobody learns anything from them. *)
let open_questions settings round =
  let rec open_ = function
    | (_, _, _, Some _) :: rest -> open_ rest
    | (i, seat, (q : Task.question), None) :: rest ->
        (i, seat, q) :: (if q.secret then open_secrets rest else [])
    | [] -> []
  and open_secrets = function
    | (_, _, (q : Task.question), _) :: _ when not q.secret -> []
    | (_, _, _, Some _) :: rest -> open_secrets rest
    | (i, seat, q, None) :: rest -> (i, seat, q) :: open_secrets rest
    | [] -> []
  in
  match round.pending with
  | Questions :: _ -> open_ (questions settings round)
  | _ -> []

let possible_answers round seat (ask : Task.ask) : Task.answer list =
  let colors = Card.[ Pink; Blue; Green; Yellow ] in
  let named color = List.mem (Some (Task.Color_is color)) round.answers in
  match ask with
  | Number (low, high) ->
      let high = min high (total_tricks round) in
      List.init (high - low + 1) (fun i -> Task.Number_is (low + i))
  | Color -> List.map (fun c -> Task.Color_is c) colors
  | Unused_color ->
      List.filter (fun c -> not (named c)) colors
      |> List.map (fun c -> Task.Color_is c)
  | Neighbor -> [ Player_is (Seat.left seat); Player_is (Seat.right seat) ]
  | Own_card -> List.map (fun c -> Task.Card_is c) (hand round seat)

let face_up round =
  List.find_map
    (function
      | Some (Task.Card_is card) -> Some card
      | Some (Number_is _ | Color_is _ | Player_is _) | None -> None)
    round.answers

let is_prepared round =
  let preparing = function
    | Voting _ | Picking_taker _ | Questions -> true
    | Scooter_swap _ | Choosing _ -> false
  in
  not (List.exists preparing round.pending)

let verdict settings round : Task.verdict option =
  if Option.is_some (machete_trick settings round) then Some Failed
  else
    match task settings with
    | None -> None
    | Some _ when not (is_prepared round) -> Some (Undecided { points = None })
    | Some task -> (
        let record : Task.record =
          {
            guide = round.guide;
            takers = round.takers;
            noted = round.noted;
            target = round.target;
            answers = List.filter_map Fun.id round.answers;
            hidden = round.hidden;
            guess = round.guess;
            tricks = List.rev round.tricks;
            total_tricks = total_tricks round;
          }
        in
        match (task.judge record, settings.place) with
        | Succeeded _, Space Machetes when not (finished round) ->
            (* A later trick could still go wrong. *)
            Some (Undecided { points = None })
        | verdict, _ -> Some verdict)

let is_decided settings round =
  match verdict settings round with
  | Some (Succeeded _ | Failed) -> true
  | Some (Undecided _) | None -> false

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

let uncommunicated round seat =
  List.filter (fun c -> not (is_communicated round c)) (hand round seat)

let cards_to_choose = function
  | Reserve_card | Helicopter_card -> 1
  | Jeep_cards -> 2

let choosable round choice seat =
  let preferred = uncommunicated round seat in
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

(** Whoever has Helicopter 4 starts with an extra card. *)
let deal_fog ~guided size seat cards =
  let extra = if guided then [ Card.guide ] else [] in
  let cards = Card.diff cards extra in
  let first_hand, cards = Random_order.take size cards in
  let left_hand, cards = Random_order.take size cards in
  let right_hand, draw_pile = Random_order.take size cards in
  let hands =
    Seat.set no_picks seat (extra @ first_hand) |> fun hands ->
    Seat.set hands (Seat.left seat) left_hand |> fun hands ->
    Seat.set hands (Seat.right seat) right_hand
  in
  (hands, draw_pile)

let clamp low high n = max low (min high n)

(** The color cards that some players drew before the deal, and must win. *)
let draw_notes (task : Task.t option) takers cards =
  match task with
  | Some { assignment = Before_dealing { cards = each; _ }; _ } ->
      let seats = List.concat_map (fun s -> List.init each (fun _ -> s)) takers in
      let is_color (card : Card.t) = card.suit <> Helicopter in
      let drawn, _ =
        Random_order.take (List.length seats) (List.filter is_color cards)
      in
      List.combine seats drawn
  | Some { assignment = Everyone | Volunteer _; _ } | None -> []

(** The sum of two different tokens, numbered from 1. *)
let draw_target (task : Task.t option) seed =
  let sum highest =
    let tokens = List.init highest (fun i -> i + 1) in
    let drawn, _ = Random_order.take 2 (Random_order.shuffle seed tokens) in
    List.fold_left ( + ) 0 drawn
  in
  Option.map sum (Option.bind task (fun t -> t.highest_token))

(** Everything to settle before the first trick, in order. *)
let preparation place (task : Task.t option) ~guide ~holder =
  let voting =
    match task with
    | Some { assignment = Volunteer { guide_allowed }; _ } ->
        let vote seat =
          if Seat.equal seat guide && not guide_allowed then Some false
          else None
        in
        [ Voting (Seat.init vote) ]
    | Some { assignment = Everyone | Before_dealing _; _ } | None -> []
  in
  let questions =
    match task with
    | None | Some { questions = []; _ } -> []
    | Some _ -> [ Questions ]
  in
  let space =
    match place with
    | Space Scooter ->
        Option.to_list (holder Card.scooter)
        |> List.map (fun holder -> Scooter_swap { holder; offer = None })
    | Space Paragliding ->
        [ Choosing { choice = Reserve_card; picks = no_picks } ]
    | Space _ | Special_stage -> []
  in
  voting @ questions @ space

let rec deal settings seed =
  let task = task settings in
  let removes_card, redeals, questions =
    match task with
    | Some t ->
        ( t.removes_card,
          t.redeal_if_guide_has_all_helicopters,
          List.length t.questions )
    | None -> (false, false, 0)
  in
  let cards = Random_order.shuffle seed Card.deck in
  let first =
    match Random_order.shuffle (seed lxor 0x2a5a680) Seat.all with
    | seat :: _ -> seat
    | [] -> Seat.First
  in
  let removed, cards =
    match settings.place with
    | Special_stage ->
        (* A card removed unseen is one of the seven, so hands stay even. *)
        let count = if removes_card then 6 else 7 in
        let removed, _ =
          Random_order.take count (Card.remove Card.guide cards)
        in
        (removed, Card.diff cards removed)
    | Space _ -> ([], cards)
  in
  let hidden, cards =
    match cards with
    | card :: rest when removes_card -> (Some card, rest)
    | _ -> (None, cards)
  in
  let hands, draw_pile =
    match settings.place with
    | Space (Fog size) ->
        deal_fog ~guided:(not removes_card) (clamp 1 12 size) first cards
    | Space _ | Special_stage -> (deal_around first cards, [])
  in
  let hands = Seat.init (fun seat -> Card.sort (Seat.get hands seat)) in
  let holder card =
    List.find_opt (fun seat -> Card.mem card (Seat.get hands seat)) Seat.all
  in
  let guide =
    if removes_card then first
    else Option.value (holder Card.guide) ~default:first
  in
  let takers =
    match settings.task with
    | Numbered { takers; _ } -> takers
    | Written _ -> []
  in
  let helicopters =
    List.filter
      (fun (card : Card.t) -> Card.equal_suit card.suit Helicopter)
      (Seat.get hands guide)
  in
  if redeals && List.length helicopters = 4 then deal settings (seed + 1)
  else
    {
      guide;
      hands;
      reserves = Seat.init (fun _ -> None);
      removed = Card.sort removed;
      draw_pile;
      table = [];
      tricks = [];
      communications = [];
      lost_tokens = 0;
      steered = None;
      pending = preparation settings.place task ~guide ~holder;
      takers;
      noted =
        draw_notes task takers
          (Random_order.shuffle (seed lxor 0x93b322d) (Card.diff Card.deck removed));
      target = draw_target task (seed lxor 0xf0e61e0);
      answers = List.init questions (fun _ -> None);
      hidden;
      guess = None;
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

let complete_trick place round =
  let plays = round.table in
  let round =
    {
      round with
      table = [];
      tricks = Trick.of_plays plays :: round.tricks;
      steered = None;
      event = None;
    }
  in
  let played test = List.exists (fun (p : play) -> test p.card) plays in
  if finished round then round
  else
    match place with
    | Space (Fog _) -> draw_after_trick round
    | Space Skis when played (Card.equal Card.skis) ->
        {
          round with
          hands = pass_left round.hands round.hands;
          event = Some Hands_passed;
        }
    | Space Helicopter
      when played (fun card -> Card.equal_suit card.suit Helicopter) ->
        let pending =
          [ Choosing { choice = Helicopter_card; picks = no_picks } ]
        in
        { round with pending }
    | Space Jeep when List.length round.tricks = 3 ->
        let pending = [ Choosing { choice = Jeep_cards; picks = no_picks } ] in
        { round with pending }
    | Space _ | Special_stage -> round

(* Actions within a round *)

let check_playing round =
  let* () = check (not (finished round)) Round_over in
  check (round.pending = []) Special_action_pending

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
  else Ok (complete_trick settings.place round)

let task_lets_communicate settings round seat =
  let is_taker = List.exists (Seat.equal seat) round.takers in
  let is_guide = Seat.equal seat round.guide in
  match task settings with
  | None | Some { talkers = Anyone; _ } -> true
  | Some { talkers = Only_guide; _ } -> is_guide
  | Some { talkers = All_but_guide; _ } -> not is_guide
  | Some { talkers = All_but_taker; _ } -> not is_taker

let may_communicate settings round seat =
  let* () = check_between_tricks round in
  let* () =
    check (task_lets_communicate settings round seat) Task_forbids_communication
  in
  let* () = check (tokens_left round > 0) No_tokens_left in
  match settings.place with
  | Space Paragliding -> Error No_communication_here
  | Space Bicycle ->
      check (not (List.exists is_bicycle (hand round seat))) Holding_bicycle
  | Space _ | Special_stage -> Ok ()

let communicate settings round seat (card : Card.t) position seed =
  let* () = may_communicate settings round seat in
  let* () = check (Card.mem card (hand round seat)) Card_not_in_hand in
  let* () =
    check
      (not (Card.equal_suit card.suit Helicopter))
      Helicopters_cannot_be_communicated
  in
  let* () = check (not (is_communicated round card)) Already_communicated in
  let* () =
    check (not (Option.equal Card.equal (face_up round) (Some card))) Already_face_up
  in
  let* () =
    check
      (List.mem position (positions (hand round seat) card))
      Not_highest_lowest_or_only
  in
  let lands_on_green =
    match settings.place with
    | Space Storm ->
        Random.State.bool (Random.State.make [| seed |])
    | Space _ | Special_stage -> true
  in
  if lands_on_green then
    Ok
      {
        round with
        communications = round.communications @ [ { card; position } ];
        event =
          (match round.event with
          | Some (Communication_failed _) -> None
          | event -> event);
      }
  else
    (* Nobody finds out which card it would have been. *)
    Ok
      {
        round with
        lost_tokens = round.lost_tokens + 1;
        event = Some (Communication_failed seat);
      }

let steer settings round seat lead =
  let* () = check_between_tricks round in
  let* () =
    check
      (equal_place settings.place (Space Dog_sled)
      && Seat.equal settings.driver seat)
      Not_the_driver
  in
  Ok { round with steered = (if lead then Some seat else None) }

(** Any card but the guide's may be swapped for the scooter. *)
let check_swappable round seat card =
  let* () = check (Card.mem card (hand round seat)) Card_not_in_hand in
  check (not (Card.equal card Card.guide)) Guide_card_must_stay

let offer_swap round seat target card =
  match round.pending with
  | Scooter_swap { holder; offer = None } :: rest ->
      let* () = check (Seat.equal holder seat) Not_your_turn in
      let* () = check (not (Seat.equal seat target)) Cannot_swap_with_yourself in
      let* () = check_swappable round seat card in
      let offer = Some (target, card) in
      Ok { round with pending = Scooter_swap { holder; offer } :: rest }
  | Scooter_swap { offer = Some _; _ } :: _ -> Error Already_chosen
  | (Choosing _ | Voting _ | Picking_taker _ | Questions) :: _ | [] ->
      Error No_special_action

let return_swap round seat card =
  match round.pending with
  | Scooter_swap { holder; offer = Some (target, offered) } :: rest ->
      let* () = check (Seat.equal target seat) Not_your_turn in
      let* () = check_swappable round seat card in
      Ok
        {
          round with
          hands = exchange round.hands (holder, offered) (target, card);
          pending = rest;
          event = Some (Scooter_swapped (holder, target));
        }
  | ( Scooter_swap { offer = None; _ }
    | Choosing _ | Voting _ | Picking_taker _ | Questions )
    :: _
  | [] ->
      Error No_special_action

let resolve_choice round choice picks seed =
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
  | (Scooter_swap _ | Voting _ | Picking_taker _ | Questions) :: _ | [] ->
      Error No_special_action
  | Choosing { choice; picks } :: rest ->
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
        Ok (resolve_choice { round with pending = rest } choice picks seed)
      else Ok { round with pending = Choosing { choice; picks } :: rest }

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

(* Preparing and finishing a task *)

(** Once everyone has voted, a lone volunteer gets the task, the guide picks
    between several, and if there are none then everyone votes again. *)
let vote settings round seat willing =
  match round.pending with
  | Voting votes :: rest -> (
      let* () = check (Seat.get votes seat = None) Already_chosen in
      let votes = Seat.set votes seat (Some willing) in
      let volunteers =
        List.filter (fun s -> Seat.get votes s = Some true) Seat.all
      in
      let round = { round with event = None } in
      if not (Seat.for_all Option.is_some votes) then
        Ok { round with pending = Voting votes :: rest }
      else
        match volunteers with
        | [ taker ] -> Ok { round with takers = [ taker ]; pending = rest }
        | _ :: _ ->
            Ok { round with pending = Picking_taker volunteers :: rest }
        | [] ->
            let again =
              preparation settings.place (task settings) ~guide:round.guide
                ~holder:(fun _ -> None)
              |> List.filter (function Voting _ -> true | _ -> false)
            in
            Ok
              {
                round with
                pending = again @ rest;
                event = Some Nobody_volunteered;
              })
  | (Scooter_swap _ | Choosing _ | Picking_taker _ | Questions) :: _ | [] ->
      Error No_special_action

let pick_taker round seat taker =
  match round.pending with
  | Picking_taker volunteers :: rest ->
      let* () = check (Seat.equal seat round.guide) Not_your_turn in
      let* () = check (List.mem taker volunteers) Not_a_choice in
      Ok { round with takers = [ taker ]; pending = rest }
  | (Scooter_swap _ | Choosing _ | Voting _ | Questions) :: _ | [] ->
      Error No_special_action

let answer settings round seat question answer =
  match
    ( round.pending,
      List.find_opt (fun (i, _, _) -> i = question) (open_questions settings round) )
  with
  | Questions :: rest, Some (_, asked, q) ->
      let* () = check (Seat.equal asked seat) Not_your_turn in
      let* () =
        check (List.mem answer (possible_answers round seat q.ask)) Not_a_choice
      in
      let answers =
        List.mapi
          (fun i old -> if i = question then Some answer else old)
          round.answers
      in
      let pending =
        if List.for_all Option.is_some answers then rest else round.pending
      in
      Ok { round with answers; pending }
  | Questions :: _, None -> Error Already_chosen
  | _ -> Error No_special_action

let guess round card =
  let* () = check (Option.is_some round.hidden) No_special_action in
  let* () = check (finished round) Tricks_left in
  let* () = check (Option.is_none round.guess) Already_chosen in
  Ok { round with guess = Some card }

let check_task task =
  match task with
  | Written _ -> Ok ()
  | Numbered { number; takers } -> (
      match Task.find number with
      | None -> Error No_such_task
      | Some task ->
          let wanted =
            match task.assignment with
            | Before_dealing { players; _ } -> players
            | Everyone | Volunteer _ -> 0
          in
          let distinct = List.sort_uniq compare takers in
          check
            (List.length takers = wanted && List.length distinct = wanted)
            (Wrong_takers wanted))

(** [result] counts the results so far, so that two players recording the same
    round can't record it twice, even if the next round has begun. *)
let finish room result spaces =
  let* () = check (result = List.length room.results) Already_recorded in
  let* () = check (Option.is_some room.round) No_round in
  let { place; task; _ } = room.settings in
  let results = { place; task; spaces = max 0 spaces } :: room.results in
  Ok { room with results; round = None }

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
        let* () = check_task settings.task in
        Ok { room with settings; round = Some (deal settings seed) }
    | End_round ->
        (* Fine to repeat, since several people may click "Throw Away". *)
        Ok { room with round = None }
    | Play { seat; card } ->
        in_round (fun round -> play room.settings round seat card)
    | Communicate { seat; card; position; seed } ->
        in_round (fun round ->
            communicate room.settings round seat card position seed)
    | Offer_swap { seat; target; card } ->
        in_round (fun round -> offer_swap round seat target card)
    | Return_swap { seat; card } ->
        in_round (fun round -> return_swap round seat card)
    | Steer { seat; lead } ->
        in_round (fun round -> steer room.settings round seat lead)
    | Choose { seat; cards; seed } ->
        in_round (fun round -> choose round seat cards seed)
    | Change_reserve { seat; card } ->
        in_round (fun round -> change_reserve round seat card)
    | Vote { seat; willing } ->
        in_round (fun round -> vote room.settings round seat willing)
    | Pick_taker { seat; taker } ->
        in_round (fun round -> pick_taker round seat taker)
    | Answer { seat; question; answer = given } ->
        in_round (fun round -> answer room.settings round seat question given)
    | Guess card -> in_round (fun round -> guess round card)
    | Finish { result; spaces } -> finish room result spaces
  in
  Ok { room with rev = room.rev + 1 }
