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
  @ Game.[ Space (Fog 1); Space (Fog 12); Special_stage ]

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
      if Game.finished r then room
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
  Alcotest.(check (list int)) "small deck" [ 11; 11; 11 ] (sorted Special_stage);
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
      places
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
    let room = deal_task ~place:Special_stage ~takers:[ First; Third ] 69 seed in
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
    [ Game.Space Train; Special_stage; Space (Fog 6) ]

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
    [ Game.Space Train; Special_stage ]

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
      ("saving", [ case "JSON round trip" test_json ]);
      ( "1050 random rounds",
        List.map (fun p -> case (Game.show_place p) (test_random_rounds p)) places );
      ( "random rounds with Ghost",
        List.map
          (fun p ->
            case (Game.show_place p) (test_random_rounds ~room:ghost_room p))
          places );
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
