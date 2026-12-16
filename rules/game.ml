type place =
  | Space of Space.t
  | Special_stage of { stage : int; task : int }
[@@deriving eq, show { with_path = false }, yojson]

type task = Numbered of { number : int; takers : Seat.t list } | Written of string
[@@deriving eq, show { with_path = false }, yojson]

type past_round = { place : place; task : task; spaces : int }
[@@deriving eq, show { with_path = false }, yojson]

type settings = {
  place : place;
  driver : Seat.t;
  task : task;
  take_backs : bool;
  on_journey : bool; [@default false]
}
[@@deriving eq, show { with_path = false }, yojson]

let default_settings =
  {
    place = Space Train;
    driver = First;
    task = Written "";
    take_backs = false;
    on_journey = false;
  }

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
  | Picking_leader
  | Deciding
[@@deriving eq, show { with_path = false }, yojson]

type event =
  | Nobody_volunteered
  | Hands_passed
  | Helicopter_cards_passed
  | Jeep_shuffled
  | Scooter_swapped of Seat.t * Seat.t
  | Communication_failed of Seat.t
  | Took_back of Seat.t
[@@deriving eq, show { with_path = false }, yojson]

type pile = { top : Card.t; below : Card.t }
[@@deriving eq, show { with_path = false }, yojson]

type round = {
  guide : Seat.t;
  ghost : Seat.t option;
  piles : pile list;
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
  keep_playing : bool; [@default false]
  decisions : (int * Stage.decision) list; [@default []]
  river : int; [@default 0]
  dealt : int; [@default 1]
  undo : round option;
}
[@@deriving eq, show { with_path = false }, yojson]

type room = {
  rev : int;
  crew : player list;
  settings : settings;
  results : past_round list;
  task_piles : Task_piles.t option; [@default None]
  journey : Journey.t option; [@default None]
  round : round option;
}
[@@deriving eq, show { with_path = false }, yojson]

type action =
  | Join of player
  | Rename of player
  | Add_crewmate
  | Add_ghost of { after : Seat.t }
  | Remove_ghost
  | Arrange of string list
  | Shuffle_tasks of { easy_first : bool; seed : int }
  | Draw_task of { number : int; seed : int }
  | Put_back_task of int
  | Discard_task of int
  | New_stage of { piles : int; seed : int }
  | Start_stage of { stage : int; route : int; seed : int }
  | Change_route of { route : int; seed : int }
  | Place_markers of { at : int; time_left : int }
  | Deal of { settings : settings; seed : int }
  | End_round
  | Keep_playing
  | Pick_leader of Seat.t
  | Decide of { trick : int; decision : Stage.decision }
  | Deal_again of { seed : int }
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
  | Take_back of { seat : Seat.t; position : position; seed : int }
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
  | Needs_two_players
  | Ghost_cannot_communicate
  | Cannot_take_back
  | No_such_stage
  | No_more_deals
  | Crew_changed
  | Piles_changed
  | Markers_moved
[@@deriving show { with_path = false }]

let ( let* ) = Result.bind
let check condition error = if condition then Ok () else Error error

(* Questions *)

let create player =
  { rev = 0; crew = [ player ]; settings = default_settings; results = []; task_piles = None;
    journey = None; round = None }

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

let ghost_id = "ghost"
let ghost room = seat_of room ghost_id
let is_ghost round seat = Option.equal Seat.equal round.ghost (Some seat)
let people round = List.filter (fun s -> not (is_ghost round s)) Seat.all
let scout round = Task.scout ~guide:round.guide ~ghost:round.ghost

let plays_for round seat =
  match round.ghost with
  | Some ghost when Option.equal Seat.equal (scout round) (Some seat) ->
      [ seat; ghost ]
  | Some _ | None -> [ seat ]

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

let tokens round = if Option.is_some round.ghost then 2 else 3

let tokens_left round =
  max 0 (tokens round - List.length round.communications - round.lost_tokens)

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
  | Space _ | Special_stage _ -> None

(* The task *)

let challenge settings =
  match settings.place with
  | Space _ -> None
  | Special_stage { stage; task } ->
      Option.bind (Stage.find stage) (fun found ->
          Option.map
            (fun challenge -> (found, challenge))
            (Stage.challenge found task))

let task settings =
  match (settings.place, settings.task) with
  | Space _, Numbered { number; _ } -> Task.find number
  | Space _, Written _ | Special_stage _, _ -> None

let guide settings round =
  match task settings with
  | Some { removes_card = true; _ } when Option.is_none round.ghost -> None
  | Some _ | None -> Some round.guide

let questions settings round =
  let seat (q : Task.question) =
    Task.seat_of_role ~guide:round.guide ~ghost:round.ghost
      ~takers:round.takers q.who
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
    | Scooter_swap _ | Choosing _ | Picking_leader | Deciding -> false
  in
  not (List.exists preparing round.pending)

let progress settings round =
  let deals (stage : Stage.t) = stage.deals in
  Option.map
    (fun (stage, (challenge : Stage.challenge)) ->
      challenge.progress
        {
          tricks = List.rev round.tricks;
          total_tricks = total_tricks round;
          removed = round.removed;
          decisions = round.decisions;
          start = round.river;
          last_deal = round.dealt >= deals stage;
        })
    (challenge settings)

let verdict settings round : Task.verdict option =
  if Option.is_some (machete_trick settings round) then Some Failed
  else
    match task settings with
    | None ->
        Option.map
          (fun (p : Stage.progress) -> p.verdict)
          (progress settings round)
    | Some _ when not (is_prepared round) -> Some (Undecided { points = None })
    | Some task -> (
        let record : Task.record =
          {
            guide = round.guide;
            ghost = round.ghost;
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

(** Ghost doesn't set a card aside on a paragliding space. *)
let choosers round = function
  | Reserve_card -> people round
  | Helicopter_card | Jeep_cards -> Seat.all

let waiting_for settings round =
  match round.pending with
  | [] -> Option.to_list (turn round)
  | Voting votes :: _ ->
      List.filter (fun s -> Option.is_none (Seat.get votes s)) Seat.all
  | Picking_taker _ :: _ -> [ round.guide ]
  | Questions :: _ ->
      List.map (fun (_, seat, _) -> seat) (open_questions settings round)
  | Scooter_swap { holder; offer = None } :: _ -> [ holder ]
  | Scooter_swap { offer = Some (target, _); _ } :: _ -> [ target ]
  | Choosing { choice; picks } :: _ ->
      List.filter (fun s -> Seat.get picks s = []) (choosers round choice)
  | (Picking_leader | Deciding) :: _ -> people round

(** Ghost only takes part in a swap that Ghost starts. *)
let swap_targets round seat =
  List.filter (fun s -> not (Seat.equal s seat)) (people round)

let choosable round choice seat =
  let preferred = uncommunicated round seat in
  if List.length preferred >= cards_to_choose choice then preferred
  else hand round seat

(* Dealing *)

let no_picks = Seat.init (fun _ -> [])

(** Deal [cards] one at a time to these seats, in turn. *)
let deal_around seats cards =
  let count = List.length seats in
  List.mapi (fun i card -> (List.nth seats (i mod count), card)) cards
  |> List.fold_left
       (fun hands (seat, card) -> Seat.update hands seat (List.cons card))
       no_picks

(** [size] cards each. Whoever has Helicopter 4 gets it as an extra card, but
    not when playing with Ghost: the others then come out even without one. *)
let deal_fog ~guided ~with_ghost size seats cards =
  let extra = if guided then [ Card.guide ] else [] in
  let deal_to (hands, cards, extra) seat =
    let size = if with_ghost then size - List.length extra else size in
    let hand, cards = Random_order.take size cards in
    (Seat.set hands seat (extra @ hand), cards, [])
  in
  let hands, draw_pile, _ =
    List.fold_left deal_to (no_picks, Card.diff cards extra, extra) seats
  in
  (hands, draw_pile)

(** Seven cards face down with seven face up on top of them, or one pile fewer
    if a card was removed. Never Helicopter 4. *)
let deal_ghost ~seed ~below cards =
  let face_down, cards =
    Random_order.take below (Card.remove Card.guide cards)
  in
  let hand, cards = Random_order.take 7 cards in
  let covered, _ = Random_order.take below hand in
  let piles =
    List.map2 (fun top below -> { top; below }) covered face_down
  in
  (hand, piles, Random_order.shuffle seed (Card.guide :: cards))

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
let preparation place (task : Task.t option) ~ghost ~guide ~holder =
  let voting =
    match task with
    | Some { with_ghost = Guide_takes_it | Guide_and_scout_take_it; _ }
      when Option.is_some ghost ->
        []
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
    | Special_stage { stage; _ } -> (
        match Stage.find stage with
        | Some { picks_leader = true; _ } -> [ Picking_leader ]
        | Some _ | None -> [])
    | Space _ -> []
  in
  voting @ questions @ space

(** [guide] is for dealing again in the middle of an attempt. *)
let rec deal ?ghost ?guide:same_guide settings seed =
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
    let is_ghost seat = Option.equal Seat.equal ghost (Some seat) in
    Random_order.shuffle (seed lxor 0x2a5a680) Seat.all
    |> List.find (fun seat -> not (is_ghost seat))
  in
  let with_ghost = Option.is_some ghost in
  let people =
    List.filter
      (fun seat -> not (Option.equal Seat.equal ghost (Some seat)))
      (Seat.from first)
  in
  let removed, cards =
    match challenge settings with
    | Some ({ removes_seven = true; _ }, _) when not with_ghost ->
        let removed, _ = Random_order.take 7 (Card.remove Card.guide cards) in
        (removed, Card.diff cards removed)
    | Some _ | None -> ([], cards)
  in
  let hidden =
    if not removes_card then None
    else if with_ghost then
      List.nth_opt (Card.remove Card.guide cards) 0
    else List.nth_opt cards 0
  in
  let cards = Card.diff cards (Option.to_list hidden) in
  let ghost_hand, piles, cards =
    if with_ghost then
      deal_ghost ~seed:(seed lxor 0xeba2048)
        ~below:(if removes_card then 6 else 7)
        cards
    else ([], [], cards)
  in
  let guided = with_ghost || not removes_card in
  let hands, draw_pile =
    match settings.place with
    | Space (Fog size) ->
        deal_fog ~guided ~with_ghost (clamp 1 12 size) people cards
    | Space _ | Special_stage _ -> (deal_around people cards, [])
  in
  let hands =
    Option.fold ghost ~none:hands ~some:(fun seat ->
        Seat.set hands seat ghost_hand)
  in
  let hands = Seat.init (fun seat -> Card.sort (Seat.get hands seat)) in
  let holder card =
    List.find_opt (fun seat -> Card.mem card (Seat.get hands seat)) Seat.all
  in
  let guide =
    match same_guide with
    | Some guide -> guide
    | None when guided -> Option.value (holder Card.guide) ~default:first
    | None -> first
  in
  let takers =
    match (settings.task, task, Task.scout ~guide ~ghost) with
    | _, Some { with_ghost = Guide_takes_it; _ }, Some _ -> [ guide ]
    | _, Some { with_ghost = Guide_and_scout_take_it; _ }, Some scout ->
        [ guide; scout ]
    | Numbered { takers; _ }, _, _ -> takers
    | Written _, _, _ -> []
  in
  let helicopters =
    List.filter
      (fun (card : Card.t) -> Card.equal_suit card.suit Helicopter)
      (Seat.get hands guide)
  in
  if redeals && List.length helicopters = 4 then
    deal ?ghost ?guide:same_guide settings (seed + 1)
  else
    {
      guide;
      ghost;
      piles;
      hands;
      reserves = Seat.init (fun _ -> None);
      removed = Card.sort removed;
      draw_pile;
      table = [];
      tricks = [];
      communications = [];
      lost_tokens = 0;
      steered = None;
      pending = preparation settings.place task ~ghost ~guide ~holder;
      takers;
      noted =
        draw_notes task takers
          (Random_order.shuffle (seed lxor 0x93b322d) (Card.diff Card.deck removed));
      target = draw_target task (seed lxor 0xf0e61e0);
      answers = List.init questions (fun _ -> None);
      hidden;
      guess = None;
      event = None;
      keep_playing = false;
      decisions = [];
      river = 0;
      dealt = 1;
      undo = None;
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

(** Change some hands. Cards that Ghost receives go where the ones Ghost gave
    away were, on top of the same face-down cards. *)
let with_hands round hands =
  let piles =
    match round.ghost with
    | None -> round.piles
    | Some ghost ->
        let before = hand round ghost and after = Seat.get hands ghost in
        let given = Card.diff before after in
        let received = Card.diff after before in
        let replace top =
          List.find_index (Card.equal top) given
          |> Fun.flip Option.bind (List.nth_opt received)
          |> Option.value ~default:top
        in
        List.map (fun pile -> { pile with top = replace pile.top }) round.piles
  in
  { round with hands; piles }

(** Everyone passes their whole hand, or the two people swap theirs. *)
let pass_hands round =
  match (round.ghost, people round) with
  | Some _, [ one; other ] ->
      let hands = Seat.set round.hands one (hand round other) in
      { round with hands = Seat.set hands other (hand round one) }
  | _ -> { round with hands = pass_left round.hands round.hands }

(* Completing a trick *)

(** Turn over the card that was under the one Ghost just played. *)
let reveal_piles round =
  match round.ghost with
  | None -> round
  | Some ghost ->
      let covered, opened =
        List.partition (fun p -> Card.mem p.top (hand round ghost)) round.piles
      in
      {
        round with
        piles = covered;
        hands =
          add_cards round.hands ghost (List.map (fun p -> p.below) opened);
      }

let draw_after_trick round =
  let order =
    List.filter (fun s -> not (is_ghost round s)) (Seat.from (leader round))
  in
  let drawn, draw_pile = Random_order.take (List.length order) round.draw_pile in
  let hands =
    List.fold_left2
      (fun hands seat card -> add_cards hands seat [ card ])
      round.hands
      (fst (Random_order.take (List.length drawn) order))
      drawn
  in
  { round with hands; draw_pile }

let complete_trick settings round =
  let plays = round.table in
  let round =
    {
      round with
      table = [];
      tricks = Trick.of_plays plays :: round.tricks;
      steered = None;
      event = None;
    }
    |> reveal_piles
  in
  let played test = List.exists (fun (p : play) -> test p.card) plays in
  let place =
    match challenge settings with
    | Some (_, { passes_helicopters = true; _ }) -> Space Helicopter
    | Some _ | None -> settings.place
  in
  let asks =
    match progress settings round with
    | Some { ask; _ } -> Option.is_some ask
    | None -> false
  in
  if asks then { round with pending = [ Deciding ] }
  else if finished round then round
  else
    match place with
    | Space (Fog _) -> draw_after_trick round
    | Space Skis when played (Card.equal Card.skis) ->
        { (pass_hands round) with event = Some Hands_passed }
    | Space Helicopter
      when played (fun card -> Card.equal_suit card.suit Helicopter) ->
        let pending =
          [ Choosing { choice = Helicopter_card; picks = no_picks } ]
        in
        { round with pending }
    | Space Jeep when List.length round.tricks = 3 ->
        let pending = [ Choosing { choice = Jeep_cards; picks = no_picks } ] in
        { round with pending }
    | Space _ | Special_stage _ -> round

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
  let undo = if settings.take_backs then Some { round with undo = None } else None in
  let round = { round with undo } in
  let round =
    if from_reserve then
      { round with reserves = Seat.set round.reserves seat None }
    else { round with hands = remove_cards round.hands seat [ card ] }
  in
  let round = { round with table = round.table @ [ { seat; card } ] } in
  if List.length round.table < List.length Seat.all then Ok round
  else Ok (complete_trick settings round)

let task_lets_communicate settings round seat =
  let is_taker = List.exists (Seat.equal seat) round.takers in
  let is_guide = Seat.equal seat round.guide in
  match task settings with
  | None | Some { talkers = Anyone; _ } -> true
  | Some { talkers = Only_guide; _ } -> is_guide
  | Some { talkers = All_but_guide; _ } -> not is_guide
  | Some { talkers = All_but_taker; _ } -> not is_taker

let check_may_talk settings round seat =
  let* () = check (not (is_ghost round seat)) Ghost_cannot_communicate in
  let* () =
    check (task_lets_communicate settings round seat) Task_forbids_communication
  in
  let* () = check (tokens_left round > 0) No_tokens_left in
  match settings.place with
  | Space Paragliding -> Error No_communication_here
  | Space Bicycle ->
      check (not (List.exists is_bicycle (hand round seat))) Holding_bicycle
  | Space _ | Special_stage _ -> Ok ()

let may_communicate settings round seat =
  let* () = check_between_tricks round in
  check_may_talk settings round seat

(** Doesn't check that no trick is being played. *)
let tell settings round seat (card : Card.t) position seed =
  let* () = check_may_talk settings round seat in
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
    | Space _ | Special_stage _ -> true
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

let communicate settings round seat card position seed =
  let* () = check_between_tricks round in
  tell settings round seat card position seed

(** The last card played, with the round as it was before. That is [None] once
    the players have seen something that can't be taken back, such as new
    cards. *)
let last_play round =
  match round.undo with
  | None -> None
  | Some before -> (
      match (List.rev round.table, round.tricks) with
      | play :: _, _ -> Some (play, Some before)
      | [], trick :: _ when not (finished round) ->
          let nothing_new =
            (round.pending = [] || round.pending = [ Deciding ])
            && Option.is_none round.event
            && List.equal Card.equal round.draw_pile before.draw_pile
            && List.equal equal_pile round.piles before.piles
          in
          Some
            ( List.nth trick.plays (List.length trick.plays - 1),
              if nothing_new then Some before else None )
      | [], _ -> None)

let take_back settings round seat position seed =
  match last_play round with
  | Some (play, Some before) when Seat.equal play.seat seat ->
      let* after = tell settings before seat play.card position seed in
      let event =
        match after.event with
        | Some (Communication_failed _) as failed -> failed
        | _ -> Some (Took_back seat)
      in
      Ok { after with event }
  | Some _ | None -> Error Cannot_take_back

let possible_take_back settings round =
  let check (({ seat; card } as play), before) =
    match before with
    | None -> (play, Error Cannot_take_back)
    | Some before ->
        let position =
          match positions (hand before seat) card with
          | position :: _ -> position
          | [] -> Top (* Refused below, whatever the position. *)
        in
        (* The seed only decides how a token lands. *)
        let told = tell settings before seat card position 0 in
        (play, Result.map (fun _ -> position) told)
  in
  Option.map check (last_play round)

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
      let* () = check (List.mem target (swap_targets round seat)) Not_a_choice in
      let* () = check_swappable round seat card in
      let offer = Some (target, card) in
      Ok { round with pending = Scooter_swap { holder; offer } :: rest }
  | Scooter_swap { offer = Some _; _ } :: _ -> Error Already_chosen
  | ( Choosing _ | Voting _ | Picking_taker _ | Questions | Picking_leader
    | Deciding )
    :: _ | [] ->
      Error No_special_action

let return_swap round seat card =
  match round.pending with
  | Scooter_swap { holder; offer = Some (target, offered) } :: rest ->
      let* () = check (Seat.equal target seat) Not_your_turn in
      let* () = check_swappable round seat card in
      Ok
        {
          (with_hands round
             (exchange round.hands (holder, offered) (target, card)))
          with
          pending = rest;
          event = Some (Scooter_swapped (holder, target));
        }
  | ( Scooter_swap { offer = None; _ }
    | Choosing _ | Voting _ | Picking_taker _ | Questions | Picking_leader
    | Deciding )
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
        (with_hands round (pass_left round.hands picks)) with
        event = Some Helicopter_cards_passed;
      }
  | Jeep_cards ->
      let pool = List.concat_map (Seat.get picks) Seat.all in
      let dealt = deal_around Seat.all (Random_order.shuffle seed pool) in
      let swap_in s =
        Card.sort
          (Seat.get dealt s @ Card.diff (hand round s) (Seat.get picks s))
      in
      {
        (with_hands round (Seat.init swap_in)) with
        event = Some Jeep_shuffled;
      }

let choose round seat cards seed =
  match round.pending with
  | ( Scooter_swap _ | Voting _ | Picking_taker _ | Questions | Picking_leader
    | Deciding )
    :: _ | [] ->
      Error No_special_action
  | Choosing { choice; picks } :: rest ->
      let choosers = choosers round choice in
      let* () = check (List.mem seat choosers) No_special_action in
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
      if List.for_all (fun s -> Seat.get picks s <> []) choosers then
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
              preparation settings.place (task settings) ~ghost:round.ghost
                ~guide:round.guide
                ~holder:(fun _ -> None)
              |> List.filter (function Voting _ -> true | _ -> false)
            in
            Ok
              {
                round with
                pending = again @ rest;
                event = Some Nobody_volunteered;
              })
  | ( Scooter_swap _ | Choosing _ | Picking_taker _ | Questions
    | Picking_leader | Deciding )
    :: _ | [] ->
      Error No_special_action

let pick_taker round seat taker =
  match round.pending with
  | Picking_taker volunteers :: rest ->
      let* () = check (Seat.equal seat round.guide) Not_your_turn in
      let* () = check (List.mem taker volunteers) Not_a_choice in
      Ok { round with takers = [ taker ]; pending = rest }
  | ( Scooter_swap _ | Choosing _ | Voting _ | Questions | Picking_leader
    | Deciding )
    :: _ | [] ->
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

(** Anyone may press the button, once the crew has talked it over. *)
let pick_leader round seat =
  match round.pending with
  | Picking_leader :: rest -> Ok { round with steered = Some seat; pending = rest }
  | _ -> Error No_special_action

let decide settings round trick decision =
  match (round.pending, progress settings round, round.tricks) with
  | Deciding :: rest, Some { ask = Some ask; _ }, latest :: _ ->
      (* Two people may press at the same time. *)
      let* () = check (trick = List.length round.tricks) Already_chosen in
      let* () = check (Stage.allows ask latest decision) Not_a_choice in
      let decisions = round.decisions @ [ (trick, decision) ] in
      Ok { round with decisions; pending = rest }
  | _ -> Error No_special_action

let may_deal_again settings round =
  match challenge settings with
  | Some ({ deals; _ }, _) ->
      round.dealt < deals && round.table = [] && round.pending = []
      && not (is_decided settings round)
  | None -> false

(** Shuffle and deal all the cards again, as part of the same attempt. The
    guide stays the same. *)
let deal_again settings round seed =
  let* () = check (may_deal_again settings round) No_more_deals in
  let river =
    match progress settings round with Some p -> p.position | None -> 0
  in
  let fresh = deal ?ghost:round.ghost ~guide:round.guide settings seed in
  Ok { fresh with river; dealt = round.dealt + 1 }

let guess round card =
  let* () = check (Option.is_some round.hidden) No_special_action in
  let* () = check (finished round) Tricks_left in
  let* () = check (Option.is_none round.guess) Already_chosen in
  Ok { round with guess = Some card }

let check_place settings =
  match settings.place with
  | Space _ -> Ok ()
  | Special_stage _ -> check (Option.is_some (challenge settings)) No_such_stage

let check_task ~ghost task =
  match task with
  | Written _ -> Ok ()
  | Numbered { number; takers } -> (
      match Task.find number with
      | None -> Error No_such_task
      | Some task ->
          let wanted =
            match task.assignment with
            | Before_dealing { players; _ } when Option.is_none ghost -> players
            | Before_dealing _ | Everyone | Volunteer _ -> 0
          in
          let distinct = List.sort_uniq compare takers in
          check
            (List.length takers = wanted && List.length distinct = wanted)
            (Wrong_takers wanted))

(* Rooms *)

(** Every attempt at this stage so far, oldest first. *)
let attempts room stage =
  List.rev room.results
  |> List.filter_map (fun { place; spaces; _ } ->
         match place with
         | Special_stage x when x.stage = stage -> Some (x.task, spaces > 0)
         | Special_stage _ | Space _ -> None)

let standing room number =
  Option.map
    (fun stage -> Stage.standing stage (attempts room number))
    (Stage.find number)

(** A stage goes on with its next open task, or begins again. *)
let stage_place room stage =
  let task =
    match standing room stage with Some { next = Some (t, _); _ } -> t | _ -> 0
  in
  Special_stage { stage; task }

(** Where the next round takes place, if the crew is following the logbook. *)
let next_place room =
  Option.bind room.journey (fun (journey : Journey.t) ->
      match Stage.find journey.stage with
      | Some _ -> Some (stage_place room journey.stage)
      | None -> Option.map (fun s -> Space s) (Journey.space journey))

(** Any task of a special stage may be next. *)
let is_next_place room place =
  match (next_place room, place) with
  | Some (Special_stage a), Special_stage b -> a.stage = b.stage
  | Some next, _ -> equal_place next place
  | None, _ -> false

(** Choose the number of task piles for this route. A task that was waiting to
    be played goes back. *)
let set_out_piles ~same_stage ~seed room (journey : Journey.t) =
  let piles =
    match Journey.route journey with Some route -> route.piles | None -> 2
  in
  let change (t : Task_piles.t) =
    if same_stage && List.length t.piles = piles then t
    else
      let t =
        match t.drawn with
        | Some { number; _ } ->
            Option.value (Task_piles.put_back number t) ~default:t
        | None -> t
      in
      Option.value (Task_piles.new_stage ~piles ~seed t) ~default:t
  in
  {
    room with
    journey = Some journey;
    task_piles = Option.map change room.task_piles;
  }

let start_stage room stage route seed =
  let* () = check (Option.is_none room.round) Round_in_progress in
  let scores = Option.map (fun (j : Journey.t) -> j.scores) room.journey in
  match Journey.start ?scores ~stage ~route () with
  | None -> Error No_such_stage
  | Some journey -> Ok (set_out_piles ~same_stage:false ~seed room journey)

let change_route room route seed =
  let* () = check (Option.is_none room.round) Round_in_progress in
  match room.journey with
  | Some journey when Journey.may_take journey route ->
      Ok (set_out_piles ~same_stage:true ~seed room { journey with route })
  | Some _ | None -> Error Markers_moved

let place_markers room at time_left =
  let* () = check (Option.is_none room.round) Round_in_progress in
  match Option.bind room.journey (Journey.place ~at ~time_left) with
  | Some journey -> Ok { room with journey = Some journey }
  | None -> Error Markers_moved

(** [result] counts the results so far, so that two players recording the same
    round can't record it twice, even if the next round has begun. *)
let finish room result spaces =
  let* () = check (result = List.length room.results) Already_recorded in
  let* () = check (Option.is_some room.round) No_round in
  let { place; task; _ } = room.settings in
  let results = { place; task; spaces = max 0 spaces } :: room.results in
  let task_piles =
    match task with
    | Numbered { number; _ } ->
        Option.map (Task_piles.finish number) room.task_piles
    | Written _ -> room.task_piles
  in
  let room = { room with results; task_piles; round = None } in
  let move (journey : Journey.t) =
    match place with
    | _ when not room.settings.on_journey -> journey
    | Space _ -> Journey.move ~spaces:(max 0 spaces) journey
    | Special_stage { stage; _ } -> (
        match standing room stage with
        | Some { score = Some score; _ } -> Journey.set_score stage score journey
        | Some { score = None; _ } | None -> journey)
  in
  Ok { room with journey = Option.map move room.journey }

let join room player =
  if List.exists (fun p -> String.equal p.id player.id) room.crew then
    Error Already_joined
  else if List.length room.crew >= List.length Seat.all then Error Room_full
  else Ok { room with crew = room.crew @ [ player ] }

let add_ghost room after =
  let* () = check (Option.is_none room.round) Round_in_progress in
  let ghost = { id = ghost_id; name = "Ghost" } in
  match (room.crew, after) with
  | [ one; two ], Seat.First -> Ok { room with crew = [ one; ghost; two ] }
  | [ one; two ], (Second | Third) ->
      Ok { room with crew = [ one; two; ghost ] }
  | _ -> Error Needs_two_players

let remove_ghost room =
  let* () = check (Option.is_none room.round) Round_in_progress in
  let is_person p = not (String.equal p.id ghost_id) in
  Ok { room with crew = List.filter is_person room.crew }

let player_at room seat = List.nth_opt room.crew (Seat.index seat)

(** Where whoever had this seat sits now. *)
let moved_seat ~before ~after seat =
  Option.bind (player_at before seat) (fun p -> seat_of after p.id)

let arrange room ids =
  let* () = check (Option.is_none room.round) Round_in_progress in
  let sorted = List.sort String.compare in
  let* () =
    check
      (List.equal String.equal (sorted ids)
         (sorted (List.map (fun p -> p.id) room.crew)))
      Crew_changed
  in
  let find id = List.find (fun p -> String.equal p.id id) room.crew in
  let after = { room with crew = List.map find ids } in
  let driver = room.settings.driver in
  let driver =
    Option.value (moved_seat ~before:room ~after driver) ~default:driver
  in
  Ok { after with settings = { room.settings with driver } }

(** Only between rounds, and only if the cards are where the player saw them. *)
let with_task_piles room f =
  let* () = check (Option.is_none room.round) Round_in_progress in
  match Option.bind room.task_piles f with
  | None -> Error Piles_changed
  | Some piles -> Ok { room with task_piles = Some piles }

let apply room action =
  let in_round ?(keep_undo = false) f =
    match room.round with
    | None -> Error No_round
    | Some round ->
        let* round = f round in
        let undo = if keep_undo then round.undo else None in
        Ok { room with round = Some { round with undo } }
  in
  let* room =
    match action with
    | Join player -> join room player
    | Rename player ->
        let rename p = if String.equal p.id player.id then player else p in
        Ok { room with crew = List.map rename room.crew }
    | Add_crewmate ->
        let n = string_of_int (List.length room.crew + 1) in
        join room { id = "sim_" ^ n; name = "Crewmate " ^ n }
    | Add_ghost { after } -> add_ghost room after
    | Remove_ghost -> remove_ghost room
    | Arrange ids -> arrange room ids
    | Shuffle_tasks { easy_first; seed } ->
        (* Two people may press at the same time. *)
        let* () = check (Option.is_none room.task_piles) Piles_changed in
        let* () = check (Option.is_none room.round) Round_in_progress in
        let piles = Task_piles.create ~easy_first seed in
        Ok { room with task_piles = Some piles }
    | Draw_task { number; seed } ->
        with_task_piles room (Task_piles.draw number ~seed)
    | Put_back_task number ->
        with_task_piles room (Task_piles.put_back number)
    | Discard_task number -> with_task_piles room (Task_piles.discard number)
    | New_stage { piles; seed } ->
        with_task_piles room (Task_piles.new_stage ~piles ~seed)
    | Start_stage { stage; route; seed } -> start_stage room stage route seed
    | Change_route { route; seed } -> change_route room route seed
    | Place_markers { at; time_left } -> place_markers room at time_left
    | Deal { settings; seed } ->
        let* () = check (Option.is_none room.round) Round_in_progress in
        let* () =
          check
            (List.length room.crew = List.length Seat.all)
            Needs_three_players
        in
        let* () = check_place settings in
        let* () =
          check
            ((not settings.on_journey) || is_next_place room settings.place)
            Markers_moved
        in
        let settings =
          match settings.place with
          | Space _ -> settings
          | Special_stage _ -> { settings with task = Written "" }
        in
        let* () = check_task ~ghost:(ghost room) settings.task in
        let task_piles =
          (* A special stage lies between two others. *)
          match settings.place with
          | Space _ -> room.task_piles
          | Special_stage _ ->
              Option.map Task_piles.allow_discards room.task_piles
        in
        let round = Some (deal ?ghost:(ghost room) settings seed) in
        Ok { room with settings; task_piles; round }
    | End_round ->
        (* Fine to repeat, since several people may click "Throw Away". *)
        Ok { room with round = None }
    | Keep_playing ->
        (* Not a move in the game, so the last card may still be taken back. *)
        in_round ~keep_undo:true (fun round ->
            let* () = check (not (finished round)) Round_over in
            Ok { round with keep_playing = true })
    | Pick_leader seat -> in_round (fun round -> pick_leader round seat)
    | Decide { trick; decision } ->
        in_round (fun round -> decide room.settings round trick decision)
    | Deal_again { seed } ->
        in_round (fun round -> deal_again room.settings round seed)
    | Play { seat; card } ->
        in_round ~keep_undo:true (fun round ->
            play room.settings round seat card)
    | Take_back { seat; position; seed } ->
        in_round (fun round -> take_back room.settings round seat position seed)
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
