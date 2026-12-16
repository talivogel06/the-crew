open Rules
open App
open Support
open Players

let finished client =
  match (room client).round with Some r -> Game.finished r | None -> false

(** Play with every message delayed and reordered at random. *)
let test_online_round place () =
  for seed = 1 to 25 do
    let world, clients = three_players ~place seed in
    let steps = ref 0 in
    while not (List.for_all finished clients) do
      incr steps;
      if !steps > 100_000 then fail "seed %d: the round never ended" seed;
      let client = fst (World.draw world.rng clients) in
      match Random.State.int world.rng 4 with
      | 0 -> ignore (try_to_act world.rng client)
      | 1 -> World.fire_timers client
      | _ -> World.deliver_one world
    done;
    World.settle world clients;
    same_everywhere clients;
    List.iter (fun c -> sees c "Round complete!") clients
  done

let test_local_round place () =
  let world = World.create 1 in
  let client = World.client world "a" in
  press client "Local Pass & Play";
  for _ = 1 to 5 do
    set_place client place;
    press client "🃏 Deal Cards & Start Round";
    let steps = ref 0 in
    while not (finished client) do
      incr steps;
      if !steps > 10_000 then fail "the round never ended";
      World.fire_timers client;
      if not (try_to_act world.rng client) then
        let seats = Page.buttons_starting (World.page client) "View: " in
        World.send client (fst (World.draw world.rng seats))
    done;
    press client "New Round"
  done;
  Alcotest.(check int) "no network use" 0 (List.length world.in_flight)

let test_simultaneous_choices () =
  for seed = 1 to 50 do
    let world, clients = three_players ~place:(Space Paragliding) seed in
    (* Everyone confirms before anyone's choice reaches the server. *)
    List.iter
      (fun client ->
        ignore (try_to_act world.rng client);
        press client "Confirm")
      clients;
    World.settle world clients;
    same_everywhere clients;
    let reserves = (round (List.hd clients)).reserves in
    Alcotest.(check bool)
      "all three choices are kept" true
      (Seat.for_all Option.is_some reserves)
  done

let test_simultaneous_joins () =
  for seed = 1 to 50 do
    let world = World.create seed in
    let a, code = start world in
    let others = List.map (fun n -> join world n code) [ "Bo"; "Cy"; "Di" ] in
    World.settle world (a :: others);
    Alcotest.(check int) "room is full" 3 (List.length (room a).crew);
    let turned_away =
      List.filter
        (fun (c : World.client) -> c.model.error = Some (Text.error Room_full))
        others
    in
    Alcotest.(check int) "one is told so" 1 (List.length turned_away)
  done

let on_turn clients =
  let seat = Game.turn (round (List.hd clients)) in
  List.find (fun c -> Some (State.viewer_seat (session c)) = seat) clients

let play_one world clients =
  let client = on_turn clients in
  World.send client (List.hd (Page.clickable_cards (World.page client)));
  World.settle world clients;
  client

let test_closed_tab () =
  let world, clients = three_players 7 in
  ignore (play_one world clients);
  ignore (play_one world clients);
  let last = on_turn clients in
  World.send last (List.hd (Page.clickable_cards (World.page last)));
  (* The card is saved, and then the tab closes before anything else. *)
  World.deliver_all world;
  let others = List.filter (fun c -> c != last) clients in
  World.settle world others;
  List.iter
    (fun c ->
      Alcotest.(check int) "trick is complete" 1 (List.length (round c).tricks);
      Alcotest.(check bool) "play continues" true (Game.turn (round c) <> None))
    others

let test_offline () =
  let world, clients = three_players 3 in
  let client = on_turn clients in
  let cards () = List.length (Page.clickable_cards (World.page client)) in
  let before = cards () in
  client.online <- false;
  World.send client (List.hd (Page.clickable_cards (World.page client)));
  World.settle world [ client ];
  sees client "That wasn't saved.";
  sees client "Reconnecting...";
  Alcotest.(check int) "the card is back" before (cards ());
  client.online <- true;
  ignore (play_one world clients);
  same_everywhere clients;
  sees client "● Online"

let test_lost_reply () =
  let world, clients = three_players 3 in
  let client = on_turn clients in
  client.lose_replies <- true;
  World.send client (List.hd (Page.clickable_cards (World.page client)));
  World.settle world [ client ];
  client.lose_replies <- false;
  World.settle world clients;
  same_everywhere clients;
  Alcotest.(check int) "played exactly once" 1 (List.length (round client).table)

let test_return () =
  let world, clients = three_players 4 in
  let a = List.hd clients in
  let code =
    match (session a).place with Online code -> code | Local -> assert false
  in
  let hand client = Seat.get (round client).hands First in
  let before = hand a in
  (* A refreshed page knows only the saved player id and the code. *)
  let again = join world "A" code in
  World.deliver_all world;
  Alcotest.(check bool) "same hand" true (List.equal Card.equal before (hand again));
  Alcotest.(check int) "no extra player" 3 (List.length (room again).crew)

let test_local_then_online () =
  (* In the JavaScript version, both players ended up in the same seat. *)
  let world = World.create 1 in
  let a = World.client world "a" and b = World.client world "b" in
  List.iter
    (fun c ->
      press c "Local Pass & Play";
      press c "Leave Room")
    [ a; b ];
  press a "Create Online Room";
  World.deliver_all world;
  (match (session a).place with
  | Online code -> World.send b (Set_code code)
  | Local -> fail "expected an online room");
  press b "Join Room";
  World.deliver_all world;
  Alcotest.(check int) "two players" 2 (List.length (room b).crew);
  Alcotest.(check bool) "second seat" true (State.viewer_seat (session b) = Second)

let test_secrets () =
  let world, clients = three_players 2 in
  let a, b, c =
    match clients with [ a; b; c ] -> (a, b, c) | _ -> assert false
  in
  press a "🎲 Draw Tiles";
  press a "Draw Secret Tiles";
  World.settle world clients;
  sees a "Only the two selected crewmates";
  sees b "Only the two selected crewmates";
  sees c "each drew a secret tile (hidden from you)";
  does_not_see c "Only the two selected crewmates"

let test_database_problems () =
  let world = World.create 1 in
  let a = World.client world "a" in
  world.refuse <- true;
  press a "Create Online Room";
  World.deliver_all world;
  sees a "security rules may have expired";
  world.refuse <- false;
  World.send a (Set_code "ABCDE");
  press a "Join Room";
  World.deliver_all world;
  sees a "Room not found";
  (* A room made by the JavaScript version has different fields. *)
  Hashtbl.replace world.documents "test/rooms/ABCDE"
    { body = {|{"fields":{"code":{"stringValue":"ABCDE"}}}|}; updated = 1 };
  press a "Join Room";
  World.deliver_all world;
  sees a "different version of the game"

let test_names_are_text () =
  let world = World.create 1 in
  let a = World.client world "a" in
  World.send a (Set_name "<b>Ann</b>");
  press a "Local Pass & Play";
  sees a "<b>Ann</b>"

let test_communicate () =
  let world, clients = three_players 11 in
  let a = List.hd clients in
  let hand = Seat.get (round a).hands First in
  let card = List.find (fun c -> Game.positions hand c <> []) hand in
  let position = List.hd (Game.positions hand card) in
  press a "📡 Communicate Card";
  World.send a (Open (Communicate (Some card)));
  press a (Text.position_button position);
  World.settle world clients;
  List.iter (fun c -> sees c (Text.position_meaning position)) clients;
  same_everywhere clients

let test_paragliding_is_silent () =
  let world, clients = three_players ~place:(Space Paragliding) 1 in
  List.iter
    (fun client ->
      ignore (try_to_act world.rng client);
      press client "Confirm")
    clients;
  World.settle world clients;
  List.iter
    (fun client ->
      let button = Page.button (World.page client) "📡 Communicate Card" in
      Alcotest.(check bool) "greyed out" true (button = None);
      sees client "You can't communicate while paragliding.")
    clients

let places =
  List.map (fun space -> Game.Space space) (Space.all ~fog:6)
  @ [ Special_stage ]

let () =
  let case name f = Alcotest.test_case name `Quick f in
  let each f = List.map (fun p -> case (Game.show_place p) (f p)) places in
  Alcotest.run "app"
    [
      ("local rounds", each test_local_round);
      ("online rounds, random delays", each test_online_round);
      ( "at the same time",
        [
          case "choosing" test_simultaneous_choices;
          case "joining" test_simultaneous_joins;
        ] );
      ( "trouble",
        [
          case "tab closed after the third card" test_closed_tab;
          case "offline" test_offline;
          case "lost reply" test_lost_reply;
          case "returning to a room" test_return;
          case "local game, then online" test_local_then_online;
          case "database problems" test_database_problems;
        ] );
      ( "screens",
        [
          case "secret tiles" test_secrets;
          case "names are plain text" test_names_are_text;
          case "communicating" test_communicate;
          case "paragliding is silent" test_paragliding_is_silent;
        ] );
    ]
