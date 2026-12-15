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

let settings mode = { Game.default_settings with mode }
let deal ?(settings = Game.default_settings) seed =
  apply full_room (Deal { settings; seed })

let round (room : Game.room) =
  match room.round with Some r -> r | None -> Alcotest.fail "no round"

let hand room seat = Seat.get (round room).hands seat
let sizes room = List.map (fun s -> List.length (hand room s)) Seat.all

(** Replace the hands, to set up an exact situation. *)
let rig ?(guide = Seat.First) (room : Game.room) first second third =
  let hands = { Seat.first; second; third } in
  { room with round = Some { (round room) with hands; guide } }

let c suit value : Card.t = { suit; value }

(** Every card in play, wherever it is. *)
let all_cards (r : Game.round) =
  let plays = r.table @ List.concat_map (fun (t : Game.trick) -> t.plays) r.tricks in
  List.concat_map (Seat.get r.hands) Seat.all
  @ List.filter_map (Seat.get r.reserves) Seat.all
  @ r.removed @ r.draw_pile
  @ List.map (fun (p : Game.play) -> p.card) plays

(* Random play *)

let pick rng list = List.nth list (Random.State.int rng (List.length list))

(** Something a player could reasonably do now, or [None] if play is stuck. *)
let random_action rng (r : Game.round) : Game.action option =
  let seed = Random.State.bits rng in
  match r.pending with
  | Some (Scooter_swap seat) ->
      let cards = Card.remove Card.guide (Seat.get r.hands seat) in
      let target = pick rng [ Seat.left seat; Seat.right seat ] in
      Some (Swap_for_scooter { seat; target; card = pick rng cards; seed })
  | Some (Choosing { choice; picks }) ->
      let waiting = List.filter (fun s -> Seat.get picks s = []) Seat.all in
      let seat = pick rng waiting in
      let cards, _ =
        Game.choosable r choice seat
        |> Random_order.shuffle seed
        |> Random_order.take (Game.cards_to_choose choice)
      in
      Some (Choose { seat; cards; seed })
  | None -> (
      let seat = pick rng Seat.all in
      let hand = Seat.get r.hands seat in
      let play () =
        Option.bind (Game.turn r) (fun seat ->
            match Game.legal_plays r seat with
            | [] -> None
            | cards -> Some (Game.Play { seat; card = pick rng cards }))
      in
      let between = r.table = [] && hand <> [] in
      match Random.State.int rng 10 with
      | 0 when between ->
          let target = pick rng [ Seat.left seat; Seat.right seat ] in
          Some (Swap { seat; target; card = pick rng hand; seed })
      | 1 when between -> (
          let card = pick rng hand in
          match Game.positions hand card with
          | [] -> play ()
          | position :: _ -> Some (Communicate { seat; card; position }))
      | 2 when between -> Some (Change_reserve { seat; card = pick rng hand })
      | _ -> play ())

let modes =
  Game.
    [
      Standard; Small_deck; Fog 3; Fog 6; Fog 12; Scooter; Helicopter_pass;
      Skis; Jeep; Paragliding;
    ]

let test_random_rounds mode () =
  for seed = 1 to 1000 do
    let rng = Random.State.make [| seed |] in
    let start = deal ~settings:(settings mode) seed in
    let expected = List.sort Card.compare Card.deck in
    let rec go room steps =
      let r = round room in
      Alcotest.(check (list card))
        "every card exists exactly once" expected
        (List.sort Card.compare (all_cards r));
      if Game.finished r then r
      else if steps > 2000 then
        Alcotest.failf "seed %d: the round never ended" seed
      else
        match random_action rng r with
        | None -> Alcotest.failf "seed %d: nobody can move" seed
        | Some action -> (
            match (Game.apply room action, action) with
            | Ok room, _ -> go room (steps + 1)
            | Error e, (Play _ | Choose _ | Swap_for_scooter _) ->
                Alcotest.failf "seed %d: %s refused: %s" seed
                  (Game.show_action action) (Game.show_error e)
            | Error _, _ -> go room (steps + 1))
    in
    let r = go start 0 in
    let won = List.map (Game.tricks_won r) Seat.all in
    Alcotest.(check int)
      "every trick has a winner" (Game.total_tricks r)
      (List.fold_left ( + ) 0 won);
    Alcotest.(check bool) "nobody can play" true (Game.turn r = None)
  done

(* Dealing *)

let test_deck () =
  Alcotest.(check int) "40 cards" 40 (List.length Card.deck);
  Alcotest.(check int)
    "no duplicates" 40
    (List.length (List.sort_uniq Card.compare Card.deck))

let test_deal_sizes () =
  let sorted mode = List.sort compare (sizes (deal ~settings:(settings mode) 1)) in
  Alcotest.(check (list int)) "standard" [ 13; 13; 14 ] (sorted Standard);
  Alcotest.(check (list int)) "small deck" [ 11; 11; 11 ] (sorted Small_deck);
  Alcotest.(check (list int)) "fog" [ 6; 6; 7 ] (sorted (Fog 6));
  Alcotest.(check (list int)) "fog is clamped" [ 3; 3; 4 ] (sorted (Fog 0))

let test_guide () =
  for seed = 1 to 200 do
    List.iter
      (fun mode ->
        let room = deal ~settings:(settings mode) seed in
        let r = round room in
        Alcotest.(check bool)
          "guide holds Helicopter 4" true
          (Card.mem Card.guide (hand room r.guide)))
      modes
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
  Alcotest.check seat name expected (Game.winner plays)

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
    Communicate { seat = First; card; position }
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
    (Communicate { seat = Second; card = c Green 1; position = Bottom });
  let relaxed =
    { room with settings = { room.settings with strict_communication = false } }
  in
  ignore
    (apply relaxed
       (Communicate { seat = Second; card = c Green 1; position = Bottom }))

let test_not_during_trick () =
  let room = rig (deal 1) [ c Pink 2; c Pink 5 ] [ c Green 1; c Green 2 ] [ c Blue 1; c Blue 2 ] in
  let room = apply room (Play { seat = First; card = c Pink 2 }) in
  fails "communicating" Trick_in_progress room
    (Communicate { seat = Second; card = c Green 1; position = Bottom });
  fails "swapping" Trick_in_progress room
    (Swap { seat = Second; target = First; card = c Green 1; seed = 1 })

(* Swaps and special spaces *)

let test_swap () =
  let room = deal 5 in
  let mine = List.hd (hand room First) in
  let after = apply room (Swap { seat = First; target = Third; card = mine; seed = 9 }) in
  Alcotest.(check (list int)) "hands stay the same size" (sizes room) (sizes after);
  Alcotest.(check bool) "the card moved" true (Card.mem mine (hand after Third));
  fails "not yourself" Cannot_swap_with_yourself room
    (Swap { seat = First; target = First; card = mine; seed = 9 });
  let off =
    deal ~settings:{ Game.default_settings with allow_swaps = false } 5
  in
  fails "can be disabled" Swaps_disabled off
    (Swap { seat = First; target = Third; card = mine; seed = 9 })

let start_special mode first second third =
  let room = deal ~settings:(settings mode) 1 in
  rig room first second third

let play_trick room cards =
  List.fold_left2
    (fun room seat card -> apply room (Game.Play { seat; card }))
    room Seat.all cards

let test_skis () =
  let room = start_special Skis [ c Blue 7; c Pink 1 ] [ c Blue 1; c Pink 2 ] [ c Blue 2; c Pink 3 ] in
  let room = play_trick room [ c Blue 7; c Blue 1; c Blue 2 ] in
  Alcotest.(check (list card)) "left got mine" [ c Pink 1 ] (hand room Second);
  Alcotest.(check (list card)) "I got right's" [ c Pink 3 ] (hand room First);
  Alcotest.(check bool) "everyone is told" true ((round room).event = Some Hands_passed)

let test_helicopter_pass () =
  let room =
    start_special Helicopter_pass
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
  let room = deal ~settings:(settings Paragliding) 3 in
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
  Alcotest.(check bool) "old one is back" true (Card.mem old (hand room Second))

let test_tiles () =
  for seed = 1 to 100 do
    let room =
      apply (deal 1) (Draw_tiles { one = First; other = Third; low = 2; high = 4; seed })
    in
    match (round room).tiles with
    | Some { drawn = [ (First, a); (Third, b) ]; _ } ->
        let in_range n = 2 <= n && n <= 4 in
        Alcotest.(check bool) "valid" true (a <> b && in_range a && in_range b)
    | _ -> Alcotest.fail "two tiles expected"
  done;
  fails "two players" Same_player_twice (deal 1)
    (Draw_tiles { one = First; other = First; low = 1; high = 5; seed = 1 });
  fails "two tiles" Tile_range_too_small (deal 1)
    (Draw_tiles { one = First; other = Third; low = 5; high = 5; seed = 1 })

let test_json () =
  List.iter
    (fun mode ->
      let before = deal ~settings:(settings mode) 4 in
      let json = Yojson.Safe.to_string (Game.room_to_yojson before) in
      match Game.room_of_yojson (Yojson.Safe.from_string json) with
      | Ok after -> Alcotest.check room "unchanged" before after
      | Error e -> Alcotest.fail e)
    modes

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "rules"
    [
      ( "dealing",
        [
          case "deck" test_deck;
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
          case "swap" test_swap;
          case "skis" test_skis;
          case "helicopter pass" test_helicopter_pass;
          case "paragliding" test_paragliding;
          case "tiles" test_tiles;
        ] );
      ("saving", [ case "JSON round trip" test_json ]);
      ( "1000 random rounds",
        List.map (fun m -> case (Game.show_mode m) (test_random_rounds m)) modes );
    ]
