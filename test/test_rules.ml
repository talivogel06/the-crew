open Rules

let room = Alcotest.testable (Fmt.of_to_string Game.show_room) Game.equal_room
let error = Alcotest.of_pp (Fmt.of_to_string Game.show_error)
let seat = Alcotest.testable Seat.pp Seat.equal
let card = Alcotest.testable Card.pp Card.equal

let ok = function
  | Ok x -> x
  | Error e -> Alcotest.failf "unexpected error: %s" (Game.show_error e)

let apply room action = ok (Game.apply room action)
let fails name expected room action =
  Alcotest.(check (result reject error))
    name (Error expected)
    (Result.map ignore (Game.apply room action))

let full_room =
  let room = Game.create { id = "a"; name = "Ann" } in
  let room = apply room (Join { id = "b"; name = "Bo" }) in
  apply room (Join { id = "c"; name = "Cy" })

let settings place = { Game.default_settings with place }
let deal ?(room = full_room) ?(settings = Game.default_settings) seed =
  apply room (Deal { settings; seed })

(** Ann, Bo and Ghost, in that order. *)
let ghost_room =
  let room = Game.create { id = "a"; name = "Ann" } in
  let room = apply room (Join { id = "b"; name = "Bo" }) in
  apply room (Add_ghost { after = Second })

let round (room : Game.room) =
  match room.round with Some r -> r | None -> Alcotest.fail "no round"

let hand room seat = Seat.get (round room).hands seat
let sizes room = List.map (fun s -> List.length (hand room s)) Seat.all

(** Replace the hands, to set up an exact situation. *)
let rig ?(guide = Seat.First) (room : Game.room) first second third =
  let hands = { Seat.first; second; third } in
  { room with round = Some { (round room) with hands; guide } }

let c suit value =
  match Card.make suit value with
  | Some card -> card
  | None -> Alcotest.failf "no such card: %s %d" (Card.show_suit suit) value

(** Every card in play, wherever it is. *)
let all_cards (r : Game.round) =
  let plays = r.table @ List.concat_map (fun (t : Game.trick) -> t.plays) r.tricks in
  List.concat_map (Seat.get r.hands) Seat.all
  @ List.filter_map (Seat.get r.reserves) Seat.all
  @ r.removed @ r.draw_pile
  @ Option.to_list r.hidden
  @ List.map (fun (p : Game.pile) -> p.below) r.piles
  @ List.map (fun (p : Game.play) -> p.card) plays

(* Random play *)

let pick rng list = List.nth list (Random.State.int rng (List.length list))

(** Something a player could reasonably do now, or [None] if play is stuck. *)
let random_action rng settings (r : Game.round) : Game.action option =
  let seed = Random.State.bits rng in
  let waiting = Game.waiting_for settings r in
  match r.pending with
  | Voting _ :: _ ->
      Some (Vote { seat = pick rng waiting; willing = Random.State.bool rng })
  | Picking_taker volunteers :: _ ->
      Some (Pick_taker { seat = r.guide; taker = pick rng volunteers })
  | Questions :: _ ->
      let question, seat, q = pick rng (Game.open_questions settings r) in
      let answer = pick rng (Game.possible_answers r seat q.ask) in
      Some (Answer { seat; question; answer })
  | Scooter_swap { holder = seat; offer } :: _ ->
      let card seat =
        pick rng (Card.remove Card.guide (Seat.get r.hands seat))
      in
      Some
        (match offer with
        | None ->
            let target = pick rng (Game.swap_targets r seat) in
            Offer_swap { seat; target; card = card seat }
        | Some (seat, _) -> Return_swap { seat; card = card seat })
  | Choosing { choice; _ } :: _ ->
      let seat = pick rng waiting in
      let cards, _ =
        Game.choosable r choice seat
        |> Random_order.shuffle seed
        |> Random_order.take (Game.cards_to_choose choice)
      in
      Some (Choose { seat; cards; seed })
  | Picking_leader :: _ -> Some (Pick_leader (pick rng Seat.all))
  | Deciding :: _ ->
      let ask = Option.get (Option.get (Game.progress settings r)).ask in
      let latest = List.hd r.tricks in
      let decisions : Stage.decision list =
        match ask with
        | May_fly _ -> [ Fly true; Fly true; Fly false ]
        | Which_marker { covered; _ } -> List.map (fun n -> Stage.Uncover n) covered
        | Which_tower _ -> [ Tower 0; Tower 1 ]
        | Where_to_start { cells; _ } -> List.map (fun i -> Stage.Start i) cells
        | Crocodile -> List.map (fun c -> Stage.Reveal c) (Trick.cards latest)
      in
      Some
        (Decide { trick = List.length r.tricks; decision = pick rng decisions })
  | [] when Game.finished r ->
      if Game.may_deal_again settings r then Some (Deal_again { seed }) else None
  | [] -> (
      let seat = pick rng Seat.all in
      let hand = Seat.get r.hands seat in
      let play () =
        Option.bind (Game.turn r) (fun seat ->
            match Game.legal_plays r seat with
            | [] -> None
            | cards -> Some (Game.Play { seat; card = pick rng cards }))
      in
      let between = r.table = [] && hand <> [] in
      match (Random.State.int rng 10, Game.possible_take_back settings r) with
      | n, Some ({ seat; _ }, Ok position) when n < 5 ->
          Some (Take_back { seat; position; seed })
      | n, _ -> (
      match n with
      | 0 when between ->
          Some (Steer { seat; lead = Random.State.bool rng })
      | 1 when between -> (
          let card = pick rng hand in
          match Game.positions hand card with
          | [] -> play ()
          | position :: _ -> Some (Communicate { seat; card; position; seed }))
      | 2 when between -> Some (Change_reserve { seat; card = pick rng hand })
      | _ -> play ()))

let places =
  List.map (fun space -> Game.Space space) (Space.all ~fog:6)
  @ Game.[ Space (Fog 1); Space (Fog 12) ]

(** Every task of every special stage, with the bonus. *)
let stage_places =
  List.concat_map
    (fun (stage : Stage.t) ->
      List.init
        (List.length stage.tasks + List.length (Option.to_list stage.bonus))
        (fun task -> Game.Special_stage { stage = stage.number; task }))
    Stage.all

(** The task with this number, with the players it needs before dealing. 0 is a
    task typed in by the players. *)
let numbered number : Game.task =
  match Task.find number with
  | None -> Written "Win every trick"
  | Some { assignment = Before_dealing { players; _ }; _ } ->
      let takers, _ = Random_order.take players Seat.all in
      Numbered { number; takers }
  | Some _ -> Numbered { number; takers = [] }

(** Every task in turn, many times over, with random moves. *)
let test_random_rounds ?(rounds = 1050) ?(room = full_room)
    ?(take_backs = false) place () =
  for seed = 1 to rounds do
    let rng = Random.State.make [| seed |] in
    let with_ghost = Option.is_some (Game.ghost room) in
    let task : Game.task =
      match numbered (seed mod 105) with
      | Numbered { number; _ } when with_ghost -> Numbered { number; takers = [] }
      | task -> task
    in
    let settings = { (settings place) with task; take_backs } in
    let start = deal ~room ~settings seed in
    let expected = List.sort Card.compare Card.deck in
    let rec go room steps decided =
      let r = round room in
      Alcotest.(check (list card))
        "every card exists exactly once" expected
        (List.sort Card.compare (all_cards r));
      Option.iter
        (fun ghost ->
          List.iter
            (fun (p : Game.pile) ->
              Alcotest.(check bool)
                "covered by Ghost's hand, or by a card just played" true
                (Card.mem p.top (Seat.get r.hands ghost)
                || List.exists
                     (fun (x : Game.play) -> Card.equal x.card p.top)
                     r.table))
            r.piles)
        r.ghost;
      let verdict = Game.verdict settings r in
      if Option.is_some decided && verdict <> decided then
        Alcotest.failf "seed %d: the verdict changed its mind" seed;
      let decided = if Game.is_decided settings r then verdict else None in
      if
        Game.finished r && r.pending = []
        && not (Game.may_deal_again settings r)
      then room
      else if steps > 2000 then
        Alcotest.failf "seed %d: the round never ended" seed
      else
        match random_action rng settings r with
        | None -> Alcotest.failf "seed %d: nobody can move" seed
        | Some action -> (
            match (Game.apply room action, action) with
            | Ok room, Take_back _ -> go room (steps + 1) None
            | Ok room, _ -> go room (steps + 1) decided
            | Error _, (Steer _ | Communicate _ | Change_reserve _) ->
                go room (steps + 1) decided
            | Error e, _ ->
                Alcotest.failf "seed %d: %s refused: %s" seed
                  (Game.show_action action) (Game.show_error e))
    in
    let room = go start 0 None in
    let r = round room in
    let won = List.map (Game.tricks_won r) Seat.all in
    Alcotest.(check int)
      "every trick has a winner" (Game.total_tricks r)
      (List.fold_left ( + ) 0 won);
    Alcotest.(check bool) "nobody can play" true (Game.turn r = None);
    let room =
      if Option.is_some r.hidden then apply room (Guess (pick rng Card.deck))
      else room
    in
    Alcotest.(check bool)
      "the app judges numbered tasks, and machetes for any task"
      (Option.is_some (Game.task settings)
      || Option.is_some (Game.challenge settings)
      || Option.is_some (Game.machete_trick settings r))
      (Game.is_decided settings (round room))
  done

(* Dealing *)

let test_deck () =
  Alcotest.(check int) "40 cards" 40 (List.length Card.deck);
  Alcotest.(check int)
    "no duplicates" 40
    (List.length (List.sort_uniq Card.compare Card.deck))

let test_only_real_cards () =
  let exists suit value = Option.is_some (Card.make suit value) in
  Alcotest.(check (list bool))
    "pink 0, 1, 9, 10" [ false; true; true; false ]
    (List.map (exists Pink) [ 0; 1; 9; 10 ]);
  Alcotest.(check (list bool))
    "helicopter 4, 5" [ true; false ]
    (List.map (exists Helicopter) [ 4; 5 ]);
  let card value = `Assoc [ ("suit", `List [ `String "Pink" ]); ("value", `Int value) ] in
  Alcotest.(check bool) "saved card" true (Result.is_ok (Card.of_yojson (card 9)));
  Alcotest.(check bool) "saved nonsense" true (Result.is_error (Card.of_yojson (card 12)))

let test_deal_sizes () =
  let sorted place = List.sort compare (sizes (deal ~settings:(settings place) 1)) in
  Alcotest.(check (list int)) "standard" [ 13; 13; 14 ] (sorted (Space Train));
  Alcotest.(check (list int)) "small deck" [ 11; 11; 11 ] (sorted (Special_stage { stage = 5; task = 0 }));
  Alcotest.(check (list int))
    "stage 20 uses every card" [ 13; 13; 14 ]
    (sorted (Special_stage { stage = 20; task = 0 }));
  Alcotest.(check (list int)) "fog" [ 6; 6; 7 ] (sorted (Space (Fog 6)));
  Alcotest.(check (list int)) "fog is clamped" [ 1; 1; 2 ] (sorted (Space (Fog 0)))

let test_guide () =
  for seed = 1 to 200 do
    List.iter
      (fun place ->
        let room = deal ~settings:(settings place) seed in
        let r = round room in
        Alcotest.(check bool)
          "guide holds Helicopter 4" true
          (Card.mem Card.guide (hand room r.guide)))
      (places @ stage_places)
  done

let test_dealing_twice () =
  fails "no second deal" Round_in_progress (deal 1)
    (Deal { settings = Game.default_settings; seed = 2 });
  fails "needs three" Needs_three_players
    (Game.create { id = "a"; name = "Ann" })
    (Deal { settings = Game.default_settings; seed = 2 })

let test_joining () =
  fails "full" Room_full full_room (Join { id = "d"; name = "Di" });
  fails "same player" Already_joined
    (Game.create { id = "a"; name = "Ann" })
    (Join { id = "a"; name = "Ann" });
  Alcotest.(check (option seat))
    "third seat" (Some Third)
    (Game.seat_of full_room "c")

let test_arranging () =
  let names (room : Game.room) =
    List.map (fun (p : Game.player) -> p.name) room.crew
  in
  let room =
    {
      full_room with
      settings = { Game.default_settings with driver = Second };
    }
  in
  let moved = apply room (Arrange [ "b"; "c"; "a" ]) in
  Alcotest.(check (list string)) "new order" [ "Bo"; "Cy"; "Ann" ] (names moved);
  Alcotest.(check seat) "Bo still steers" First moved.settings.driver;
  Alcotest.(check (list string))
    "the same request twice changes nothing" (names moved)
    (names (apply moved (Arrange [ "b"; "c"; "a" ])));
  fails "someone missing" Crew_changed room (Arrange [ "b"; "a" ]);
  fails "someone twice" Crew_changed room (Arrange [ "b"; "a"; "a" ]);
  fails "a stranger" Crew_changed room (Arrange [ "b"; "a"; "d" ]);
  fails "not during a round" Round_in_progress (deal 1) (Arrange [ "b"; "c"; "a" ])

(* Task piles *)

let piles (room : Game.room) =
  match room.task_piles with
  | Some piles -> piles
  | None -> Alcotest.fail "no task piles"

let top room i = List.hd (List.nth (piles room).piles i).cards

let shuffled ?(easy_first = false) seed =
  apply full_room (Shuffle_tasks { easy_first; seed })

let test_easy_tasks_first () =
  let tops room =
    List.map
      (fun (p : Task_piles.pile) -> fst (Random_order.take 3 p.cards))
      (piles room).piles
  in
  let easy = tops (shuffled ~easy_first:true 1) in
  Alcotest.(check (list int))
    "1 to 6 on top" [ 1; 2; 3; 4; 5; 6 ]
    (List.sort compare (List.concat easy));
  Alcotest.(check (list int)) "three each" [ 3; 3 ] (List.map List.length easy);
  fails "only once" Piles_changed (shuffled 1)
    (Shuffle_tasks { easy_first = false; seed = 2 })

let test_drawing () =
  let room = shuffled 1 in
  let number = top room 0 and other = top room 1 in
  let drawn = apply room (Draw_task { number; seed = 1 }) in
  fails "one at a time" Piles_changed drawn (Draw_task { number = other; seed = 1 });
  fails "too late to discard" Piles_changed drawn (Discard_task other);
  fails "not the top card" Piles_changed room
    (Draw_task { number = List.nth (List.hd (piles room).piles).cards 1; seed = 1 });
  Alcotest.(check bool)
    "putting it back undoes it" true
    (Task_piles.equal (piles room) (piles (apply drawn (Put_back_task number))));
  let settings = { (settings (Space Train)) with task = numbered number } in
  let playing = apply drawn (Deal { settings; seed = 1 }) in
  fails "not during a round" Round_in_progress playing (Put_back_task number);
  Alcotest.(check bool)
    "still there if the cards are thrown away" true
    ((piles (apply playing End_round)).drawn <> None);
  let after = piles (apply playing (Finish { result = 0; spaces = 0 })) in
  Alcotest.(check bool) "nothing drawn" true (after.drawn = None);
  Alcotest.(check (list int)) "out of the game" [ number ] after.played

let test_discarding () =
  (* With a task that isn't random on top of the first pile. *)
  let room =
    List.init 50 shuffled
    |> List.find (fun room ->
           List.for_all
             (fun i -> Task_piles.back (top room i) <> Random_back)
             [ 0; 1 ])
  in
  let number = top room 0 in
  let once = apply room (Discard_task number) in
  let cards = (List.hd (piles once).piles).cards in
  Alcotest.(check int) "to the bottom" number (List.nth cards 51);
  fails "once for each pile" Piles_changed once (Discard_task (top once 0));
  ignore (apply once (Discard_task (top once 1)));
  let stage = apply once (New_stage { piles = 2; seed = 1 }) in
  Alcotest.(check (list int))
    "a new stage doesn't shuffle" cards (List.hd (piles stage).piles).cards;
  Alcotest.(check bool)
    "but allows another" true
    (List.for_all (fun (p : Task_piles.pile) -> not p.discarded) (piles stage).piles);
  let special =
    apply once
      (Deal { settings = settings (Special_stage { stage = 5; task = 0 }); seed = 1 })
  in
  Alcotest.(check bool)
    "so does a special stage" true
    (List.for_all (fun (p : Task_piles.pile) -> not p.discarded) (piles special).piles);
  let random =
    List.init 50 shuffled
    |> List.find (fun room -> Task_piles.back (top room 0) = Random_back)
  in
  fails "never a random task" Piles_changed random (Discard_task (top random 0))

(** A long campaign at random, with every number of piles. *)
let test_long_campaign () =
  for seed = 1 to 60 do
    let rng = Random.State.make [| seed |] in
    let t = ref (Task_piles.create ~easy_first:(seed mod 2 = 0) seed) in
    let refills = ref 0 in
    for _ = 1 to 400 do
      let before = !t in
      let seed = Random.State.bits rng in
      let next =
        match before.drawn with
        | Some { number; _ } when Random.State.int rng 5 > 0 ->
            Some (Task_piles.finish number before)
        | Some { number; _ } -> Task_piles.put_back number before
        | None -> (
            let pile = pick rng before.piles in
            let number = List.hd pile.cards in
            match Random.State.int rng 10 with
            | 0 -> Task_piles.new_stage ~piles:(1 + Random.State.int rng 3) ~seed before
            | 1 -> Task_piles.discard number before
            | _ -> Task_piles.draw number ~seed before)
      in
      Option.iter
        (fun (next : Task_piles.t) ->
          if next.played = [] && before.played <> [] then incr refills;
          t := next)
        next;
      let all =
        List.concat_map (fun (p : Task_piles.pile) -> p.cards) !t.piles
        @ !t.played
        @ List.map (fun (d : Task_piles.drawn) -> d.number) (Option.to_list !t.drawn)
      in
      Alcotest.(check (list int))
        "every task exactly once" (List.init 104 succ) (List.sort compare all);
      Alcotest.(check bool)
        "no pile is ever empty" true
        (List.for_all (fun (p : Task_piles.pile) -> p.cards <> []) !t.piles)
    done;
    Alcotest.(check bool) "played tasks come back" true (!refills > 0)
  done

(* Tricks *)

let wins name expected cards =
  let plays = List.map2 (fun seat card : Game.play -> { seat; card }) Seat.all cards in
  Alcotest.check seat name expected (Trick.of_plays plays).winner

let test_winner () =
  wins "highest of the lead suit" Second [ c Pink 3; c Pink 8; c Pink 5 ];
  wins "off-suit never wins" First [ c Pink 1; c Blue 9; c Green 9 ];
  wins "helicopter beats everything" Third [ c Pink 9; c Pink 8; c Helicopter 1 ];
  wins "highest helicopter" First [ c Helicopter 3; c Helicopter 1; c Helicopter 2 ]

let test_following () =
  let room =
    rig (deal 1)
      [ c Pink 3; c Blue 2 ]
      [ c Pink 8; c Helicopter 1 ]
      [ c Green 5; c Helicopter 2 ]
  in
  fails "wait your turn" Not_your_turn room (Play { seat = Second; card = c Pink 8 });
  fails "must hold the card" Card_not_in_hand room (Play { seat = First; card = c Pink 9 });
  let room = apply room (Play { seat = First; card = c Pink 3 }) in
  fails "must follow" (Must_follow_suit Pink) room
    (Play { seat = Second; card = c Helicopter 1 });
  let room = apply room (Play { seat = Second; card = c Pink 8 }) in
  let room = apply room (Play { seat = Third; card = c Helicopter 2 }) in
  Alcotest.(check int) "third wins" 1 (Game.tricks_won (round room) Third);
  Alcotest.(check (option seat)) "and leads" (Some Third) (Game.turn (round room));
  Alcotest.(check int) "the trick resolves at once" 0 (List.length (round room).table)

(* Communication *)

let test_communication () =
  let room =
    rig (deal 1)
      [ c Pink 2; c Pink 5; c Pink 9; c Blue 4; c Helicopter 3 ]
      [ c Green 1; c Green 2 ]
      [ c Yellow 1; c Yellow 2 ]
  in
  let say card position : Game.action =
    Communicate { seat = First; card; position; seed = 1 }
  in
  fails "not a helicopter" Helicopters_cannot_be_communicated room
    (say (c Helicopter 3) Middle);
  fails "middle card" Not_highest_lowest_or_only room (say (c Pink 5) Top);
  fails "no lying" Not_highest_lowest_or_only room (say (c Pink 2) Top);
  fails "only is not highest" Not_highest_lowest_or_only room (say (c Blue 4) Top);
  let room = apply room (say (c Pink 9) Top) in
  fails "not twice" Already_communicated room (say (c Pink 9) Top);
  let room = apply room (say (c Pink 2) Bottom) in
  let room = apply room (say (c Blue 4) Middle) in
  Alcotest.(check int) "no tokens" 0 (Game.tokens_left (round room));
  fails "tokens are shared" No_tokens_left room
    (Communicate { seat = Second; card = c Green 1; position = Bottom; seed = 1 })

let test_not_during_trick () =
  let room = rig (deal 1) [ c Pink 2; c Pink 5 ] [ c Green 1; c Green 2 ] [ c Blue 1; c Blue 2 ] in
  let room = apply room (Play { seat = First; card = c Pink 2 }) in
  fails "communicating" Trick_in_progress room
    (Communicate { seat = Second; card = c Green 1; position = Bottom; seed = 1 })

(* Special spaces *)

let test_scooter () =
  let room = deal ~settings:(settings (Space Scooter)) 5 in
  let holder = List.find (fun s -> Card.mem Card.scooter (hand room s)) Seat.all in
  let target = Seat.left holder and other = Seat.right holder in
  let cards seat = Card.remove Card.guide (hand room seat) in
  let given = List.hd (cards holder) and returned = List.hd (cards target) in
  let offer seat : Game.action = Offer_swap { seat; target; card = given } in
  fails "only the holder" Not_your_turn room (offer other);
  fails "an offer comes first" No_special_action room
    (Return_swap { seat = target; card = returned });
  let offered = apply room (offer holder) in
  Alcotest.(check (list int)) "nothing moves yet" (sizes room) (sizes offered);
  fails "only the chosen player" Not_your_turn offered
    (Return_swap { seat = other; card = List.hd (cards other) });
  let after = apply offered (Return_swap { seat = target; card = returned }) in
  Alcotest.(check (list int)) "same sizes" (sizes room) (sizes after);
  Alcotest.(check bool) "given" true (Card.mem given (hand after target));
  Alcotest.(check bool) "returned" true (Card.mem returned (hand after holder));
  Alcotest.(check bool) "play begins" true (Game.turn (round after) <> None)

let test_bicycle () =
  let room =
    rig
      (deal ~settings:(settings (Space Bicycle)) 1)
      [ c Pink 2; c Blue 4 ]
      [ c Green 1; c Green 2 ]
      [ c Yellow 8; c Yellow 2 ]
  in
  fails "holding Blue 4" Holding_bicycle room
    (Communicate { seat = First; card = c Pink 2; position = Middle; seed = 1 });
  ignore
    (apply room
       (Communicate
          { seat = Second; card = c Green 1; position = Bottom; seed = 1 }))

let test_storm () =
  let start =
    rig
      (deal ~settings:(settings (Space Storm)) 1)
      [ c Pink 2; c Pink 5 ] [ c Green 1; c Green 2 ] [ c Blue 1; c Blue 2 ]
  in
  let greens = ref 0 in
  for seed = 1 to 1000 do
    let room =
      apply start
        (Communicate { seat = First; card = c Pink 2; position = Bottom; seed })
    in
    let r = round room in
    Alcotest.(check int) "a token is used" 2 (Game.tokens_left r);
    let told = Game.is_communicated r (c Pink 2) in
    if told then incr greens;
    Alcotest.(check bool) "or it failed" (not told)
      (r.event = Some (Communication_failed First))
  done;
  Alcotest.(check bool) "about half" true (!greens > 400 && !greens < 600)

let test_dog_sled () =
  let sled = { (settings (Space Dog_sled)) with driver = Third } in
  let room =
    rig (deal ~settings:sled 1)
      [ c Pink 2; c Pink 5 ] [ c Pink 1; c Green 2 ] [ c Pink 9; c Blue 2 ]
  in
  let steer seat lead : Game.action = Steer { seat; lead } in
  fails "only the driver" Not_the_driver room (steer First true);
  let turn room = Game.turn (round room) in
  let led = apply room (steer Third true) in
  Alcotest.(check (option seat)) "driver leads" (Some Third) (turn led);
  Alcotest.(check (option seat)) "or not" (Some First) (turn (apply led (steer Third false)));
  let led = apply led (Play { seat = Third; card = c Pink 9 }) in
  Alcotest.(check (option seat)) "then to the left" (Some First) (turn led);
  fails "too late" Trick_in_progress led (steer Third false);
  let led = apply led (Play { seat = First; card = c Pink 2 }) in
  let led = apply led (Play { seat = Second; card = c Pink 1 }) in
  Alcotest.(check bool) "only for one trick" true ((round led).steered = None);
  fails "other spaces have no driver" Not_the_driver (deal 1) (steer First true)

let start_special space first second third =
  let room = deal ~settings:(settings (Space space)) 1 in
  rig room first second third

let play_trick room cards =
  List.fold_left2
    (fun room seat card -> apply room (Game.Play { seat; card }))
    room Seat.all cards

let test_machetes () =
  let trick space a b c' =
    let room = start_special space [ a; c Pink 1 ] [ b; c Pink 2 ] [ c'; c Pink 3 ] in
    let room = play_trick room [ a; b; c' ] in
    Game.machete_trick room.settings (round room)
  in
  let check name = Alcotest.(check (option int)) name in
  (* Yellow 5 and 8 are machetes. *)
  check "15" (Some 1) (trick Machetes (c Yellow 5) (c Yellow 9) (c Yellow 1));
  check "16" (Some 1) (trick Machetes (c Yellow 8) (c Yellow 7) (c Yellow 1));
  check "17" None (trick Machetes (c Yellow 8) (c Yellow 7) (c Yellow 2));
  check "no machete" None (trick Machetes (c Yellow 9) (c Yellow 4) (c Yellow 2));
  check "another space" None (trick Train (c Yellow 5) (c Yellow 9) (c Yellow 1))

let test_skis () =
  let room = start_special Skis [ c Blue 7; c Pink 1 ] [ c Blue 1; c Pink 2 ] [ c Blue 2; c Pink 3 ] in
  let room = play_trick room [ c Blue 7; c Blue 1; c Blue 2 ] in
  Alcotest.(check (list card)) "left got mine" [ c Pink 1 ] (hand room Second);
  Alcotest.(check (list card)) "I got right's" [ c Pink 3 ] (hand room First);
  Alcotest.(check bool) "everyone is told" true ((round room).event = Some Hands_passed)

let test_helicopter_pass () =
  let room =
    start_special Helicopter
      [ c Helicopter 1; c Pink 1; c Pink 4 ]
      [ c Blue 1; c Pink 2; c Pink 5 ]
      [ c Blue 2; c Pink 3; c Pink 6 ]
  in
  let room = play_trick room [ c Helicopter 1; c Blue 1; c Blue 2 ] in
  fails "play waits" Special_action_pending room (Play { seat = First; card = c Pink 1 });
  let choose room seat card = apply room (Choose { seat; cards = [ card ]; seed = 1 }) in
  let room = choose room Third (c Pink 3) in
  fails "one choice each" Already_chosen room
    (Choose { seat = Third; cards = [ c Pink 6 ]; seed = 1 });
  let room = choose room First (c Pink 4) in
  let room = choose room Second (c Pink 5) in
  Alcotest.(check (list card)) "first" [ c Pink 1; c Pink 3 ] (hand room First);
  Alcotest.(check (list card)) "second" [ c Pink 2; c Pink 4 ] (hand room Second);
  Alcotest.(check (list card)) "third" [ c Pink 5; c Pink 6 ] (hand room Third);
  Alcotest.(check (option seat)) "winner leads" (Some First) (Game.turn (round room))

let test_paragliding () =
  let room = deal ~settings:(settings (Space Paragliding)) 3 in
  let room =
    List.fold_left
      (fun room seat ->
        let cards = [ List.hd (hand room seat) ] in
        apply room (Choose { seat; cards; seed = 1 }))
      room Seat.all
  in
  let reserve room seat = Option.get (Seat.get (round room).reserves seat) in
  let old = reserve room Second and next = List.hd (hand room Second) in
  let room = apply room (Change_reserve { seat = Second; card = next }) in
  Alcotest.check card "changed" next (reserve room Second);
  Alcotest.(check bool) "old one is back" true (Card.mem old (hand room Second));
  let card =
    List.find (fun c -> Game.positions (hand room Second) c <> []) (hand room Second)
  in
  let position = List.hd (Game.positions (hand room Second) card) in
  fails "no communication" No_communication_here room
    (Communicate { seat = Second; card; position; seed = 1 })

(* Tasks *)

let deal_task ?(place = Game.Space Train) ?(takers = []) number seed =
  let task = Game.Numbered { number; takers } in
  deal ~settings:{ (settings place) with task } seed

let vote room seat willing = apply room (Vote { seat; willing })

let test_one_volunteer () =
  let room = deal_task 50 1 in
  let room = vote (vote room First false) Second true in
  fails "one vote each" Already_chosen room (Vote { seat = Second; willing = false });
  Alcotest.(check (list seat)) "not settled yet" [] (round room).takers;
  let room = vote room Third false in
  Alcotest.(check (list seat)) "the volunteer" [ Second ] (round room).takers;
  Alcotest.(check bool) "play can begin" true (Game.turn (round room) <> None)

let test_several_volunteers () =
  let room = deal_task 50 1 in
  let guide = (round room).guide in
  let left = Seat.left guide and right = Seat.right guide in
  let room = vote (vote (vote room left true) right true) guide false in
  fails "only the guide picks" Not_your_turn room
    (Pick_taker { seat = left; taker = left });
  fails "only from the volunteers" Not_a_choice room
    (Pick_taker { seat = guide; taker = guide });
  let room = apply room (Pick_taker { seat = guide; taker = right }) in
  Alcotest.(check (list seat)) "the guide's pick" [ right ] (round room).takers

let test_no_volunteers () =
  let room = deal_task 50 1 in
  let room = List.fold_left (fun r s -> vote r s false) room Seat.all in
  Alcotest.(check bool)
    "everyone hears about it" true
    ((round room).event = Some Nobody_volunteered);
  let room = vote room First true in
  let room = vote (vote room Second false) Third false in
  Alcotest.(check (list seat)) "the second vote" [ First ] (round room).takers

let test_guide_may_not_volunteer () =
  let room = deal_task 21 1 in
  let guide = (round room).guide in
  fails "the guide has no vote" Already_chosen room
    (Vote { seat = guide; willing = true })

let test_public_questions_in_order () =
  (* Task 54: everyone says how many tricks they will win, guide first. *)
  let room = deal_task 54 1 in
  let guide = (round room).guide in
  let say seat question n : Game.action =
    Answer { seat; question; answer = Number_is n }
  in
  fails "not yet" Already_chosen room (say (Seat.left guide) 1 4);
  fails "not theirs" Not_your_turn room (say (Seat.left guide) 0 4);
  fails "too many" Not_a_choice room (say guide 0 14);
  let room = apply room (say guide 0 4) in
  let room = apply room (say (Seat.left guide) 1 4) in
  fails "play waits" Special_action_pending room
    (Play { seat = guide; card = Card.guide });
  let room = apply room (say (Seat.right guide) 2 5) in
  Alcotest.(check bool) "play can begin" true (Game.turn (round room) <> None)

let test_secret_questions_together () =
  let room = deal_task 29 1 in
  let guide = (round room).guide in
  let room =
    apply room
      (Answer { seat = Seat.right guide; question = 2; answer = Number_is 4 })
  in
  Alcotest.(check int) "two left" 2
    (List.length (Game.open_questions room.settings (round room)))

let test_colors_named_once () =
  let room = deal_task 74 1 in
  let guide = (round room).guide in
  let say seat question : Game.action =
    Answer { seat; question; answer = Color_is Pink }
  in
  let room = apply room (say guide 0) in
  fails "taken" Not_a_choice room (say (Seat.left guide) 1)

let test_task_before_place () =
  (* Task 3 on a paragliding space: vote, answer, and then set cards aside. *)
  let room = deal_task ~place:(Space Paragliding) 3 1 in
  let card = List.hd (hand room First) in
  let choose : Game.action = Choose { seat = First; cards = [ card ]; seed = 1 } in
  fails "vote first" No_special_action room choose;
  let room = vote (vote (vote room First true) Second false) Third false in
  fails "then answer" No_special_action room choose;
  let room =
    apply room (Answer { seat = First; question = 0; answer = Number_is 3 })
  in
  ignore (apply room choose)

let test_noted_cards () =
  fails "a player is needed" (Wrong_takers 1) full_room
    (Deal
       {
         settings =
           { (settings (Space Train)) with task = Numbered { number = 48; takers = [] } };
         seed = 1;
       });
  for seed = 1 to 300 do
    let room = deal_task ~takers:[ First; Third ] 69 seed in
    match (round room).noted with
    | [ (First, a); (Third, b) ] ->
        Alcotest.(check bool) "different cards" false (Card.equal a b);
        List.iter
          (fun (x : Card.t) ->
            Alcotest.(check bool) "a color card" true (x.suit <> Helicopter);
            Alcotest.(check bool)
              "still in play" false
              (Card.mem x (round room).removed))
          [ a; b ]
    | _ -> Alcotest.fail "two noted cards expected"
  done

let test_target () =
  let sums =
    List.init 300 (fun seed -> Option.get (round (deal_task 7 seed)).target)
  in
  Alcotest.(check (list int))
    "sums of two different tokens from 1 to 3" [ 3; 4; 5 ]
    (List.sort_uniq compare sums)

let test_redeal () =
  let all_helicopters number seed =
    let r = round (deal_task number seed) in
    let is_helicopter (x : Card.t) = x.suit = Helicopter in
    List.length (List.filter is_helicopter (Seat.get r.hands r.guide)) = 4
  in
  let times number =
    List.length (List.filter (all_helicopters number) (List.init 1000 Fun.id))
  in
  Alcotest.(check bool) "it does happen" true (times 1 > 0);
  Alcotest.(check int) "but not for task 7" 0 (times 7);
  Alcotest.(check int) "nor for task 102" 0 (times 102)

let test_hidden_card () =
  List.iter
    (fun place ->
      let room = deal_task ~place 96 1 in
      let r = round room in
      Alcotest.(check bool) "a card is missing" true (Option.is_some r.hidden);
      Alcotest.(check (option seat)) "no guide" None (Game.guide room.settings r);
      let sizes = List.sort_uniq compare (sizes room) in
      Alcotest.(check int) "even hands" 1 (List.length sizes);
      fails "too early to guess" Tricks_left room (Guess (c Pink 1)))
    [ Game.Space Train; Space (Fog 6) ]

let test_who_may_talk () =
  let may number =
    let room = deal_task number 1 in
    let r = { (round room) with pending = []; takers = [ First ] } in
    let can seat = Result.is_ok (Game.may_communicate room.settings r seat) in
    List.map can (Seat.from r.guide)
  in
  Alcotest.(check (list bool)) "only the guide" [ true; false; false ] (may 7);
  Alcotest.(check (list bool)) "not the guide" [ false; true; true ] (may 8);
  Alcotest.(check int) "not the taker" 2 (List.length (List.filter Fun.id (may 32)))

let test_face_up_card () =
  let room = deal_task 92 1 in
  let seat = Seat.left (round room).guide in
  let hand = hand room seat in
  let can_tell x = Game.positions hand x <> [] in
  let x = List.find can_tell hand in
  let room = apply room (Answer { seat; question = 0; answer = Card_is x }) in
  Alcotest.(check int) "no token used" 3 (Game.tokens_left (round room));
  fails "everyone can see it already" Already_face_up room
    (Communicate
       { seat; card = x; position = List.hd (Game.positions hand x); seed = 1 })

let test_machetes_beat_the_task () =
  (* Trick 1 has the pink 2 and adds up to 15. *)
  let room = deal_task ~place:(Space Machetes) 1 1 in
  let room =
    rig room
      [ c Pink 9; c Blue 1 ]
      [ c Pink 2; c Blue 2 ]
      [ c Pink 4; c Blue 3 ]
  in
  let play room (seat, card) = apply room (Play { seat; card }) in
  let room =
    List.fold_left play room
      [ (Seat.First, c Pink 9); (Second, c Pink 2); (Third, c Pink 4) ]
  in
  Alcotest.(check bool)
    "failed" true
    (Game.verdict room.settings (round room) = Some Failed)

let test_finish () =
  let room = deal_task 1 1 in
  let after = apply room (Finish { result = 0; spaces = 3 }) in
  Alcotest.(check bool) "the round is over" true (after.round = None);
  Alcotest.(check (list int))
    "recorded" [ 3 ]
    (List.map (fun (x : Game.past_round) -> x.spaces) after.results);
  (* Someone else clicks too, but the next round has already begun. *)
  let next = apply after (Deal { settings = room.settings; seed = 2 }) in
  fails "only once" Already_recorded next (Finish { result = 0; spaces = 3 })

let test_json () =
  let check before =
    let json = Yojson.Safe.to_string (Game.room_to_yojson before) in
    match Game.room_of_yojson (Yojson.Safe.from_string json) with
    | Ok after -> Alcotest.check room "unchanged" before after
    | Error e -> Alcotest.fail e
  in
  List.iter (fun place -> check (deal ~settings:(settings place) 4)) places;
  (* Every task, at every step of its preparation and a little beyond. *)
  for number = 0 to 104 do
    let rng = Random.State.make [| number |] in
    let settings = { (settings (Space Train)) with task = numbered number } in
    let rec go room steps =
      check room;
      if steps > 0 then
        match random_action rng settings (round room) with
        | Some action ->
            let after = Game.apply room action in
            go (Result.value after ~default:room) (steps - 1)
        | None -> Alcotest.fail "nobody can move"
      else check (apply room (Finish { result = 0; spaces = 2 }))
    in
    go (deal ~settings number) 15
  done

(* Two players and Ghost *)

let deal_ghost ?(place = Game.Space Train) ?(number = 0) seed =
  let task : Game.task =
    if number = 0 then Written "" else Numbered { number; takers = [] }
  in
  deal ~room:ghost_room ~settings:{ (settings place) with task } seed

let seeds = List.init 200 Fun.id

let test_ghost_seat () =
  let two =
    apply (Game.create { id = "a"; name = "Ann" }) (Join { id = "b"; name = "Bo" })
  in
  let names (room : Game.room) =
    List.map (fun (p : Game.player) -> p.name) room.crew
  in
  let after seat = apply two (Add_ghost { after = seat }) in
  Alcotest.(check (list string)) "last" [ "Ann"; "Bo"; "Ghost" ] (names (after Second));
  Alcotest.(check (list string))
    "in the middle" [ "Ann"; "Ghost"; "Bo" ]
    (names (after First));
  Alcotest.(check (list string))
    "gone again" [ "Ann"; "Bo" ]
    (names (apply (after First) Remove_ghost));
  fails "not with three" Needs_two_players full_room (Add_ghost { after = First });
  fails "not alone" Needs_two_players
    (Game.create { id = "a"; name = "Ann" })
    (Add_ghost { after = First })

let test_ghost_deal () =
  List.iter
    (fun place ->
      List.iter
        (fun seed ->
          let room = deal_ghost ~place seed in
          let r = round room in
          Alcotest.(check (list int)) "13, 13 and 7" [ 13; 13; 7 ] (sizes room);
          Alcotest.(check int) "7 face down" 7 (List.length r.piles);
          Alcotest.(check int) "all 40 cards" 0 (List.length r.removed);
          Alcotest.(check int) "2 tokens" 2 (Game.tokens_left r);
          Alcotest.(check bool) "a person guides" true (r.guide <> Third);
          Alcotest.(check bool)
            "the other is the scout" true
            (Game.scout r = Some (if r.guide = First then Second else First)))
        seeds)
    [ Game.Space Train; Special_stage { stage = 5; task = 0 } ]

let test_ghost_missing_card () =
  List.iter
    (fun seed ->
      let room = deal_ghost ~number:96 seed in
      let r = round room in
      Alcotest.(check (list int)) "hands" [ 13; 13; 7 ] (sizes room);
      Alcotest.(check int) "6 face down" 6 (List.length r.piles);
      Alcotest.(check bool)
        "Helicopter 4 stays in" true
        (Card.mem Card.guide (Seat.get r.hands r.guide)))
    seeds

let test_ghost_fog () =
  let room = deal_ghost ~place:(Space (Fog 6)) 1 in
  let r = round room in
  Alcotest.(check (list int)) "no extra card" [ 6; 6; 7 ] (sizes room);
  Alcotest.(check int) "Ghost has all 14" 7 (List.length r.piles);
  Alcotest.(check int) "to draw" 14 (List.length r.draw_pile)

(** Play one trick, each player with their first legal card. *)
let play_trick room =
  let play room _ =
    let r = round room in
    let seat = Option.get (Game.turn r) in
    apply room (Play { seat; card = List.hd (Game.legal_plays r seat) })
  in
  List.fold_left play room Seat.all

let test_ghost_reveals () =
  let before = round (deal_ghost 1) in
  let after = round (play_trick (deal_ghost 1)) in
  let played =
    List.find
      (fun (p : Game.play) -> p.seat = Third)
      (List.hd after.tricks).plays
  in
  let pile =
    List.find (fun (p : Game.pile) -> Card.equal p.top played.card) before.piles
  in
  let hand = Seat.get after.hands Third in
  Alcotest.(check bool)
    "hidden until then" false
    (Card.mem pile.below (Seat.get before.hands Third));
  Alcotest.(check bool) "turned over" true (Card.mem pile.below hand);
  Alcotest.(check int) "6 left underneath" 6 (List.length after.piles)

let test_ghost_paragliding () =
  let room = deal_ghost ~place:(Space Paragliding) 1 in
  Alcotest.(check (list seat))
    "Ghost sets nothing aside" [ First; Second ]
    (Game.waiting_for room.settings (round room))

let test_ghost_scooter () =
  List.iter
    (fun seed ->
      let room = deal_ghost ~place:(Space Scooter) seed in
      let r = round room in
      let has s = Card.mem Card.scooter (Seat.get r.hands s) in
      match List.find_opt has Seat.all with
      | None -> Alcotest.(check int) "face down: no swap" 0 (List.length r.pending)
      | Some Third ->
          let target = Option.get (Game.scout r) in
          let given = List.hd (Seat.get r.hands Third) in
          let back =
            List.hd (Card.remove Card.guide (Seat.get r.hands target))
          in
          let room =
            apply room (Offer_swap { seat = Third; target; card = given })
          in
          let after =
            round (apply room (Return_swap { seat = target; card = back }))
          in
          let pile =
            List.find (fun (p : Game.pile) -> Card.equal p.top given) r.piles
          in
          Alcotest.(check bool)
            "the new card goes on the same pile" true
            (List.exists
               (fun (p : Game.pile) ->
                 Card.equal p.top back && Card.equal p.below pile.below)
               after.piles)
      | Some seat ->
          let card = List.hd (Card.remove Card.guide (Seat.get r.hands seat)) in
          fails "not with Ghost" Not_a_choice room
            (Offer_swap { seat; target = Third; card }))
    seeds

let test_ghost_skis () =
  let room = deal_ghost ~place:(Space Skis) 1 in
  let r = round room in
  let room =
    rig ~guide:First room
      [ Card.skis; c Pink 1; c Pink 2 ]
      [ c Blue 1; c Green 1; c Green 2 ]
      [ c Blue 2; c Yellow 1 ]
  in
  let room = { room with round = Some { (round room) with piles = [] } } in
  ignore r;
  let after = play_trick room in
  Alcotest.(check (list card)) "Ann" [ c Green 1; c Green 2 ] (hand after First);
  Alcotest.(check (list card)) "Bo" [ c Pink 1; c Pink 2 ] (hand after Second);
  Alcotest.(check (list card)) "not Ghost" [ c Yellow 1 ] (hand after Third)

let test_ghost_tasks () =
  List.iter
    (fun seed ->
      let takers number = (round (deal_ghost ~number seed)).takers in
      let guide number = (round (deal_ghost ~number seed)).guide in
      let check number expected =
        Alcotest.(check (list seat)) (string_of_int number) expected (takers number)
      in
      List.iter (fun n -> check n [ guide n ]) [ 32; 48; 53 ];
      check 69 [ guide 69; Option.get (Game.scout (round (deal_ghost ~number:69 seed))) ];
      let asked number =
        let room = deal_ghost ~number seed in
        List.map
          (fun (_, s, _, _) -> s)
          (Game.questions room.settings (round room))
      in
      let scout number = Option.get (Game.scout (round (deal_ghost ~number seed))) in
      Alcotest.(check (list seat)) "37" [ guide 37; scout 37 ] (asked 37);
      Alcotest.(check (list seat)) "71" [ guide 71 ] (asked 71);
      Alcotest.(check (list seat)) "91" [ guide 91 ] (asked 91);
      Alcotest.(check (list seat)) "92" [ scout 92 ] (asked 92))
    (List.init 20 Fun.id)

let test_ghost_acts_through_scout () =
  let r = round (deal_ghost 1) in
  let scout = Option.get (Game.scout r) in
  Alcotest.(check (list seat)) "the scout" [ scout; Third ] (Game.plays_for r scout);
  Alcotest.(check (list seat)) "not the guide" [ r.guide ] (Game.plays_for r r.guide);
  let card = List.hd (Seat.get r.hands Third) in
  fails "Ghost is silent" Ghost_cannot_communicate (deal_ghost 1)
    (Communicate { seat = Third; card; position = Top; seed = 1 })

(* Taking back a card *)

let take_back_room ?(take_backs = true) ?(place = Game.Space Train) () =
  let settings = { (settings place) with take_backs } in
  rig
    (deal ~settings 1)
    [ c Pink 9; c Pink 2; c Helicopter 4 ]
    [ c Pink 5; c Blue 3; c Blue 8 ]
    [ c Pink 7; c Green 1; c Green 5 ]

let take_back room seat position =
  Game.apply room (Take_back { seat; position; seed = 1 })

let test_take_back () =
  let start = take_back_room () in
  let one = apply start (Play { seat = First; card = c Pink 9 }) in
  let back = ok (take_back one First Top) in
  let r = round back in
  Alcotest.(check int) "the table is empty" 0 (List.length r.table);
  Alcotest.(check bool) "back in hand" true (Card.mem (c Pink 9) (hand back First));
  Alcotest.(check bool) "communicated" true (Game.is_communicated r (c Pink 9));
  Alcotest.(check int) "a token is used" 2 (Game.tokens_left r);
  Alcotest.(check bool) "their turn again" true (Game.turn r = Some First);
  (* And again with their next card, which also uses a token. *)
  let again = apply back (Play { seat = First; card = c Pink 2 }) in
  let again = ok (take_back again First Bottom) in
  Alcotest.(check int) "two tokens used" 1 (Game.tokens_left (round again));
  (* The second and third players may too. *)
  let two = apply one (Play { seat = Second; card = c Pink 5 }) in
  let r = round (ok (take_back two Second Middle)) in
  Alcotest.(check int) "only theirs comes back" 1 (List.length r.table);
  let three = apply two (Play { seat = Third; card = c Pink 7 }) in
  let r = round (ok (take_back three Third Middle)) in
  Alcotest.(check int) "the trick is open again" 2 (List.length r.table);
  Alcotest.(check int) "and nobody has won it" 0 (List.length r.tricks)

let cannot name error room seat position =
  fails name error room (Take_back { seat; position; seed = 1 })

let test_cannot_take_back () =
  let play room seat card = apply room (Play { seat; card }) in
  let off = play (take_back_room ~take_backs:false ()) First (c Pink 9) in
  cannot "switched off" Cannot_take_back off First Top;
  let one = play (take_back_room ()) First (c Pink 9) in
  cannot "someone else's" Cannot_take_back one Second Top;
  cannot "not true" Not_highest_lowest_or_only one First Bottom;
  let two = play one Second (c Pink 5) in
  cannot "too late" Cannot_take_back two First Top;
  let helicopter = play (take_back_room ()) First (c Helicopter 4) in
  cannot "a helicopter" Helicopters_cannot_be_communicated helicopter First Top;
  let silent = play (take_back_room ~place:(Space Bicycle) ()) First (c Pink 9) in
  let silent =
    let r = round silent in
    let undo =
      Option.map
        (fun (u : Game.round) ->
          { u with hands = Seat.set u.hands First [ c Pink 9; c Yellow 1 ] })
        r.undo
    in
    { silent with round = Some { r with undo } }
  in
  cannot "holding a bicycle" Holding_bicycle silent First Top;
  (* New cards have been drawn after the third card. *)
  let fog = take_back_room ~place:(Space (Fog 6)) () in
  let fog = play (play (play fog First (c Pink 9)) Second (c Pink 5)) Third (c Pink 7) in
  cannot "cards were drawn" Cannot_take_back fog Third Middle;
  Alcotest.(check bool)
    "and they are told so" true
    (match Game.possible_take_back fog.settings (round fog) with
    | Some ({ seat = Third; _ }, Error Cannot_take_back) -> true
    | _ -> false);
  (* Communicating after the trick settles it. *)
  let three = play two Third (c Pink 7) in
  let told =
    apply three
      (Communicate { seat = Second; card = c Blue 8; position = Top; seed = 1 })
  in
  cannot "someone communicated" Cannot_take_back told Third Middle

let test_take_back_without_tokens () =
  let room = take_back_room () in
  let room = { room with round = Some { (round room) with lost_tokens = 3 } } in
  let one = apply room (Play { seat = First; card = c Pink 9 }) in
  cannot "no tokens" No_tokens_left one First Top;
  Alcotest.(check bool)
    "and it isn't offered" true
    (match Game.possible_take_back one.settings (round one) with
    | Some (_, Error No_tokens_left) -> true
    | _ -> false)

(* Special stages *)

let stage number task = settings (Special_stage { stage = number; task })
let trick_number room = List.length (round room).tricks

(** The three cards of a trick, played in seat order. *)
let play_trick room cards =
  List.fold_left2
    (fun room seat card -> apply room (Play { seat; card }))
    room Seat.all cards

let test_no_such_stage () =
  let refused name number task =
    fails name No_such_stage full_room
      (Deal { settings = stage number task; seed = 1 })
  in
  refused "not a special stage" 6 0;
  refused "no such task" 5 3;
  refused "no bonus here" 5 4;
  refused "only one task" 8 1;
  ignore (deal ~settings:(stage 20 3) 1)

let test_pick_leader () =
  let number =
    (List.find (fun (s : Stage.t) -> s.picks_leader) Stage.all).number
  in
  let room = deal ~settings:(stage number 0) 1 in
  let r = round room in
  Alcotest.(check bool) "nobody plays yet" true (Game.turn r = None);
  Alcotest.(check (list seat))
    "anyone may say who" Seat.all
    (Game.waiting_for room.settings r);
  let other = List.find (fun s -> not (Seat.equal s r.guide)) Seat.all in
  let room = apply room (Pick_leader other) in
  Alcotest.(check bool) "they lead" true (Game.turn (round room) = Some other);
  fails "only once" No_special_action room (Pick_leader r.guide);
  fails "not on other stages" No_special_action
    (deal ~settings:(stage 8 0) 1)
    (Pick_leader First)

(** With the first card for Big Ben, which may go in several places. *)
let test_decide () =
  let room =
    rig
      (deal ~settings:{ (stage 23 2) with take_backs = true } 1)
      [ c Blue 2; c Blue 1 ] [ c Blue 1; c Pink 5 ] [ c Blue 3; c Pink 6 ]
  in
  let room = { room with round = Some { (round room) with removed = [] } } in
  fails "nothing to settle yet" No_special_action room
    (Decide { trick = 0; decision = Start 2 });
  let room = play_trick room [ c Blue 2; c Blue 1; c Blue 3 ] in
  let ask =
    match Game.progress room.settings (round room) with
    | Some { ask = Some (Where_to_start { cells; _ }); _ } -> cells
    | _ -> Alcotest.fail "should ask where to start"
  in
  Alcotest.(check bool) "nobody plays meanwhile" true (Game.turn (round room) = None);
  let cell = List.hd ask in
  fails "another trick" Already_chosen room
    (Decide { trick = 2; decision = Start cell });
  fails "another question" Not_a_choice room
    (Decide { trick = 1; decision = Fly true });
  fails "not one of the cells" Not_a_choice room
    (Decide { trick = 1; decision = Start 99 });
  let settled = apply room (Decide { trick = 1; decision = Start cell }) in
  Alcotest.(check bool) "play goes on" true (Option.is_some (Game.turn (round settled)));
  fails "two people pressed" No_special_action settled
    (Decide { trick = 1; decision = Start cell });
  (* Taking back the last card also undoes the question. *)
  match Game.possible_take_back room.settings (round room) with
  | Some ({ seat; _ }, Ok position) ->
      let back = apply room (Take_back { seat; position; seed = 1 }) in
      Alcotest.(check int) "the trick is open again" 0 (trick_number back);
      Alcotest.(check int) "with two cards" 2 (List.length (round back).table)
  | _ -> Alcotest.fail "the last card may be taken back"

(** Play at random until the crew may deal again, if that happens. *)
let rec until_may_deal_again rng (room : Game.room) =
  let r = round room in
  if trick_number room > 3 && Game.may_deal_again room.settings r then Some room
  else if Game.finished r && r.pending = [] then None
  else
    match random_action rng room.settings r with
    | None | Some (Deal_again _) -> until_may_deal_again rng room
    | Some action ->
        until_may_deal_again rng
          (Result.value (Game.apply room action) ~default:room)

let test_deal_again () =
  let moved = ref 0 in
  List.iter
    (fun crew ->
      for seed = 1 to 60 do
        let rng = Random.State.make [| seed |] in
        match until_may_deal_again rng (deal ~room:crew ~settings:(stage 19 0) seed) with
        | None -> ()
        | Some room ->
            let before = round room in
            let position (room : Game.room) =
              (Option.get (Game.progress room.settings (round room))).position
            in
            if position room > 0 then incr moved;
            let again = apply room (Deal_again { seed = seed + 1000 }) in
            let after = round again in
            Alcotest.(check seat) "the same guide" before.guide after.guide;
            Alcotest.(check int) "the same place" (position room) (position again);
            Alcotest.(check int) "no tricks" 0 (List.length after.tricks);
            Alcotest.(check (list int)) "full hands" (sizes (deal ~room:crew ~settings:(stage 19 0) seed) |> List.sort compare)
              (List.sort compare (sizes again));
            Alcotest.(check int) "fresh tokens" (Game.tokens after) (Game.tokens_left after);
            fails "only once" No_more_deals again (Deal_again { seed = 1 })
      done)
    [ full_room; ghost_room ];
  Alcotest.(check bool) "some had moved along the river" true (!moved > 5);
  fails "not on other stages" No_more_deals
    (deal ~settings:(stage 8 0) 1)
    (Deal_again { seed = 1 })

let test_chicago_helicopters () =
  let passes task cards =
    let room =
      rig
        (deal ~settings:(stage 20 task) 1)
        [ c Blue 2; c Blue 9; c Pink 1 ]
        [ c Helicopter 2; c Pink 5; c Pink 2 ]
        [ c Blue 3; c Pink 6; c Pink 3 ]
    in
    let room = apply room (Pick_leader First) in
    match (round (play_trick room cards)).pending with
    | Choosing { choice = Helicopter_card; _ } :: _ -> true
    | _ -> false
  in
  let with_helicopter = [ c Blue 2; c Helicopter 2; c Blue 3 ] in
  let stage20 = Option.get (Stage.find 20) in
  for task = 0 to 3 do
    let challenge = Option.get (Stage.challenge stage20 task) in
    Alcotest.(check bool)
      (Printf.sprintf "task %d" (task + 1))
      challenge.passes_helicopters (passes task with_helicopter);
    Alcotest.(check bool)
      "not without a helicopter" false
      (passes task [ c Blue 2; c Pink 5; c Blue 3 ])
  done

let test_stage_attempts () =
  let place task : Game.place = Special_stage { stage = 5; task } in
  let next name expected room =
    Alcotest.(check bool) name true
      (Game.equal_place (place expected) (Game.stage_place room 5))
  in
  let attempt room task spaces =
    let room = deal ~room ~settings:(settings (place task)) 1 in
    apply room (Finish { result = List.length room.results; spaces })
  in
  next "the first task" 0 full_room;
  let room = attempt full_room 0 0 in
  next "a second attempt" 0 room;
  let room = attempt room 0 0 in
  next "given up" 1 room;
  let room = attempt room 1 1 in
  next "done" 2 room;
  (* Other places in between don't matter. *)
  let room =
    let room = deal ~room ~settings:(stage 8 0) 1 in
    apply room (Finish { result = List.length room.results; spaces = 1 })
  in
  next "still the last task" 2 room;
  let room = attempt room 2 1 in
  Alcotest.(check (option int))
    "the score" (Some 2)
    (Option.bind (Game.standing room 5) (fun (s : Stage.standing) -> s.score))

(* The journey *)

let journey (room : Game.room) =
  match room.journey with
  | Some journey -> journey
  | None -> Alcotest.fail "no journey"

(** Against the community reference. Its 5 rounds for stage 15 are a mistake:
    in the logbook, the time marker starts 4 spaces from the airplane. *)
let test_logbook () =
  (* How many spaces there are before and between the delays, for each route. *)
  let legs (route : Logbook.route) =
    let rec go moves = function
      | [] -> [ moves ]
      | (s : Logbook.space) :: rest ->
          if s.delay && moves > 0 then moves :: go 1 rest else go (moves + 1) rest
    in
    go 0 route.spaces
  in
  let check number rounds expected =
    let stage = Option.get (Logbook.find number) in
    let name what = Printf.sprintf "stage %d: %s" number what in
    Alcotest.(check int) (name "rounds") rounds (Logbook.rounds stage);
    Alcotest.(check (list (list int)))
      (name "spaces") expected
      (List.map legs stage.routes)
  in
  check 1 5 [ [ 7 ] ];
  check 2 6 [ [ 9 ] ];
  check 3 5 [ [ 4; 6 ] ];
  check 4 5 [ [ 12 ] ];
  check 6 5 [ [ 7; 4 ] ];
  check 7 5 [ [ 6; 5 ] ];
  check 9 6 [ [ 11 ] ];
  check 10 6 [ [ 8; 5 ] ];
  check 12 6 [ [ 16 ] ];
  check 13 5 [ [ 13 ] ];
  check 15 4 [ [ 12 ]; [ 7; 3 ]; [ 10 ] ];
  check 17 5 [ [ 14 ] ];
  check 18 8 [ [ 3; 14 ] ];
  check 21 8 [ [ 20 ]; [ 1; 1; 1; 1; 1; 1; 1 ]; [ 20 ] ];
  check 22 6 [ [ 14 ] ];
  check 24 14 [ [ 3; 1; 1; 1; 1; 2; 1; 2; 1; 1; 1; 1 ] ];
  for number = 1 to 25 do
    Alcotest.(check bool)
      (Printf.sprintf "stage %d is normal or special" number)
      true
      (Option.is_some (Logbook.find number) <> Option.is_some (Stage.find number))
  done

let test_markers () =
  let start stage route = Option.get (Journey.start ~stage ~route ()) in
  let at ?(time = 0) stage at =
    let j = start stage 0 in
    Option.get (Journey.place ~at ~time_left:(j.time_left - time) j)
  in
  let moves name (j : Journey.t) spaces (crew, time) =
    let after = Journey.move ~spaces j in
    Alcotest.(check (pair int int))
      name
      (j.at + crew, j.time_left - time)
      (after.at, after.time_left)
  in
  moves "success" (start 1 0) 3 (3, 1);
  moves "failure" (start 1 0) 0 (0, 1);
  moves "stopped by a delay" (at 3 3) 5 (1, 1);
  moves "starting at a delay" (at 3 4) 3 (3, 1);
  moves "every space is a delay" (start 21 1) 6 (1, 1);
  moves "a donkey" (start 9 0) 2 (2, 2);
  moves "not past the airplane" (at 1 5) 6 (2, 1);
  moves "ice, failed" (at 22 2) 0 (-1, 1);
  moves "ice, succeeded" (at 22 2) 2 (2, 1);
  moves "cracked ice, failed" (at 22 3) 0 (0, 1);
  moves "cracked ice, succeeded" (at 22 3) 2 (-2, 1);
  moves "not before the start" (at 22 3) 6 (-3, 1);
  moves "back to the first cable car" (at 17 5) 0 (-5, 1);
  moves "which isn't always at the start" (at 24 9) 0 (-1, 1);
  let score name expected (j : Journey.t) =
    Alcotest.(check (option int)) name expected (List.assoc_opt j.stage j.scores)
  in
  let finish ~time j = Journey.move ~spaces:6 (Option.get (Journey.place ~at:8 ~time_left:time j)) in
  let stage2 = start 2 0 in
  score "not there yet" None stage2;
  score "early" (Some (-2)) (finish ~time:3 stage2);
  score "at the same time" (Some 0) (finish ~time:1 stage2);
  score "one task late" (Some 1) (finish ~time:0 stage2);
  let late = Journey.move ~spaces:0 (Option.get (Journey.place ~at:8 ~time_left:0 stage2)) in
  score "two tasks late" (Some 2) (Journey.move ~spaces:1 late);
  score "the first stage is for practice" (Some 0)
    (Journey.move ~spaces:6 (at 1 6));
  let all = List.init 25 (fun i -> (i + 1, if i = 7 then 4 else -1)) in
  Alcotest.(check (option int))
    "the worst score is left out" (Some (-24))
    (Journey.final_total { stage2 with scores = all })

let test_routes () =
  let start stage route = Option.get (Journey.start ~stage ~route ()) in
  let options j = List.filter (Journey.may_take j) [ 0; 1; 2; 3 ] in
  let check name expected j = Alcotest.(check (list int)) name expected (options j) in
  check "any route at first" [ 0; 1; 2 ] (start 15 0);
  let later at route =
    Option.get (Journey.place ~at ~time_left:2 (start 15 route))
  in
  check "the shortcut until it splits off" [ 0; 1 ] (later 5 0);
  check "and then no more" [ 0 ] (later 6 0);
  check "route B stays" [ 2 ] (later 0 2);
  (* Stage 21 changes the number of piles, without losing a task. *)
  let room = shuffled 1 in
  let count room = List.length (piles room).piles in
  let room = apply room (Draw_task { number = top room 0; seed = 1 }) in
  let room = apply room (Start_stage { stage = 21; route = 0; seed = 1 }) in
  Alcotest.(check int) "two piles" 2 (count room);
  Alcotest.(check bool) "the drawn task went back" true ((piles room).drawn = None);
  let three = apply room (Change_route { route = 2; seed = 1 }) in
  Alcotest.(check int) "three piles" 3 (count three);
  let one = apply three (Change_route { route = 1; seed = 1 }) in
  Alcotest.(check int) "one pile" 1 (count one);
  let next = apply one (Start_stage { stage = 22; route = 0; seed = 1 }) in
  Alcotest.(check int) "two again" 2 (count next);
  Alcotest.(check int)
    "all the tasks" 104
    (List.fold_left
       (fun n (p : Task_piles.pile) -> n + List.length p.cards)
       0 (piles next).piles);
  fails "no such route" No_such_stage next (Start_stage { stage = 22; route = 1; seed = 1 });
  fails "no such stage" No_such_stage next (Start_stage { stage = 26; route = 0; seed = 1 })

(** All 25 stages with random results, through the same actions as the app. *)
let test_whole_journey () =
  for seed = 1 to 40 do
    let rng = Random.State.make [| seed |] in
    let room = ref full_room in
    let act action = room := apply !room action in
    for stage = 1 to Logbook.last_stage do
      let routes =
        match Logbook.find stage with
        | Some s -> List.length s.routes
        | None -> 1
      in
      act (Start_stage { stage; route = Random.State.int rng routes; seed });
      let over () = List.mem_assoc stage (journey !room).scores in
      let rounds = ref 0 in
      while not (over ()) do
        incr rounds;
        if !rounds > 2000 then Alcotest.failf "stage %d never ended" stage;
        let place = Option.get (Game.next_place !room) in
        let settings = { (settings place) with on_journey = true } in
        (* Not from a space where the marker isn't. *)
        if place <> Space Train then
          fails "somewhere else" Markers_moved !room
            (Deal { settings = { settings with place = Space Train }; seed });
        act (Deal { settings; seed });
        let spaces =
          match place with
          | Special_stage _ -> Random.State.int rng 2
          | Space _ -> max 0 (Random.State.int rng 8 - 2)
        in
        act (Finish { result = List.length !room.results; spaces })
      done;
      if Option.is_some (Logbook.find stage) then begin
        Alcotest.(check bool) "at the airplane" true (Journey.arrived (journey !room));
        Alcotest.(check bool) "nowhere to play" true (Game.next_place !room = None)
      end
    done;
    Alcotest.(check int) "25 scores" 25 (List.length (journey !room).scores);
    Alcotest.(check bool)
      "a final score" true
      (Option.is_some (Journey.final_total (journey !room)));
    (* A round somewhere else leaves the markers alone. *)
    act (Start_stage { stage = 2; route = 0; seed });
    let before = journey !room in
    act (Deal { settings = settings (Space Ice); seed });
    act (Finish { result = List.length !room.results; spaces = 3 });
    Alcotest.(check bool) "not moved" true (Journey.equal before (journey !room));
    match Game.room_of_yojson (Game.room_to_yojson !room) with
    | Ok saved -> Alcotest.(check bool) "saved" true (Game.equal_room saved !room)
    | Error e -> Alcotest.fail e
  done

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "rules"
    [
      ( "dealing",
        [
          case "deck" test_deck;
          case "only real cards" test_only_real_cards;
          case "hand sizes" test_deal_sizes;
          case "guide" test_guide;
          case "when dealing is refused" test_dealing_twice;
          case "joining" test_joining;
          case "changing seats" test_arranging;
        ] );
      ( "task piles",
        [
          case "easy tasks first" test_easy_tasks_first;
          case "drawing" test_drawing;
          case "discarding" test_discarding;
          case "a long campaign" test_long_campaign;
        ] );
      ( "journey",
        [
          case "the logbook" test_logbook;
          case "moving the markers" test_markers;
          case "routes" test_routes;
          case "from start to finish" test_whole_journey;
        ] );
      ("tricks", [ case "winner" test_winner; case "following suit" test_following ]);
      ( "communication",
        [ case "what may be said" test_communication; case "when" test_not_during_trick ] );
      ( "special",
        [
          case "scooter" test_scooter;
          case "bicycle" test_bicycle;
          case "storm" test_storm;
          case "machetes" test_machetes;
          case "dog sled" test_dog_sled;
          case "skis" test_skis;
          case "helicopter pass" test_helicopter_pass;
          case "paragliding" test_paragliding;
        ] );
      ( "tasks",
        [
          case "one volunteer" test_one_volunteer;
          case "several volunteers" test_several_volunteers;
          case "no volunteers" test_no_volunteers;
          case "guide may not volunteer" test_guide_may_not_volunteer;
          case "public questions in order" test_public_questions_in_order;
          case "secret questions together" test_secret_questions_together;
          case "colors named once" test_colors_named_once;
          case "task before place" test_task_before_place;
          case "noted cards" test_noted_cards;
          case "secret target" test_target;
          case "redeal" test_redeal;
          case "hidden card" test_hidden_card;
          case "who may communicate" test_who_may_talk;
          case "face-up card" test_face_up_card;
          case "machetes beat the task" test_machetes_beat_the_task;
          case "recording a result" test_finish;
        ] );
      ( "ghost",
        [
          case "seat" test_ghost_seat;
          case "deal" test_ghost_deal;
          case "missing card" test_ghost_missing_card;
          case "fog" test_ghost_fog;
          case "turning over cards" test_ghost_reveals;
          case "paragliding" test_ghost_paragliding;
          case "scooter" test_ghost_scooter;
          case "skis" test_ghost_skis;
          case "tasks" test_ghost_tasks;
          case "the scout acts" test_ghost_acts_through_scout;
        ] );
      ( "taking back a card",
        [
          case "possible" test_take_back;
          case "not possible" test_cannot_take_back;
          case "no tokens" test_take_back_without_tokens;
        ] );
      ( "special stages",
        [
          case "only real ones" test_no_such_stage;
          case "who leads" test_pick_leader;
          case "settling a question" test_decide;
          case "dealing again" test_deal_again;
          case "helicopters in Chicago" test_chicago_helicopters;
          case "attempts" test_stage_attempts;
        ] );
      ("saving", [ case "JSON round trip" test_json ]);
      ( "1050 random rounds",
        List.map (fun p -> case (Game.show_place p) (test_random_rounds p)) places );
      ( "random rounds on special stages",
        List.concat_map
          (fun p ->
            let test room take_backs =
              test_random_rounds ~rounds:300 ~room ~take_backs p
            in
            [
              case (Game.show_place p) (test full_room false);
              case (Game.show_place p ^ ", Ghost") (test ghost_room false);
              case (Game.show_place p ^ ", take-backs") (test full_room true);
            ])
          stage_places );
      ( "random rounds with Ghost",
        List.map
          (fun p ->
            case (Game.show_place p) (test_random_rounds ~room:ghost_room p))
          places );
      ( "random rounds with Ghost in the first seat",
        List.map
          (fun p ->
            let room =
              apply ghost_room (Arrange [ Game.ghost_id; "a"; "b" ])
            in
            case (Game.show_place p) (test_random_rounds ~rounds:210 ~room p))
          (places @ stage_places) );
      ( "random rounds with take-backs",
        List.concat_map
          (fun p ->
            let test room =
              test_random_rounds ~rounds:210 ~room ~take_backs:true p
            in
            [
              case (Game.show_place p) (test full_room);
              case (Game.show_place p ^ ", Ghost") (test ghost_room);
            ])
          places );
    ]
