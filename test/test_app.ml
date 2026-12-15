open Rules
open App

let fail = Alcotest.failf

let press client label =
  match Page.button (World.page client) label with
  | Some msg -> World.send client msg
  | None -> fail "no %S button on:\n%s" label (Page.text (World.page client))

let contains text part =
  match Str.search_forward (Str.regexp_string part) text 0 with
  | _ -> true
  | exception Not_found -> false

let sees client part =
  let text = Page.text (World.page client) in
  if not (contains text part) then fail "expected %S on:\n%s" part text

let does_not_see client part =
  let text = Page.text (World.page client) in
  if contains text part then fail "did not expect %S on:\n%s" part text

let session (client : World.client) =
  match client.model.screen with
  | In_room session -> session
  | Lobby _ ->
      fail "still in the lobby: %s"
        (Option.value client.model.error ~default:"(no error)")

let room client = State.room (session client)

let round client =
  match (room client).round with
  | Some round -> round
  | None -> fail "no round is being played"

let set_mode client mode =
  let form = (session client).form in
  let fog_size =
    match (mode : Game.mode) with Fog n -> string_of_int n | _ -> "6"
  in
  World.send client
    (Set_form { settings = { form.settings with mode }; fog_size })

let start world =
  let a = World.client world "a" in
  World.send a (Set_name "Ann");
  press a "Create Online Room";
  World.deliver_all world;
  let code =
    match (session a).place with
    | Online code -> code
    | Local -> fail "expected an online room"
  in
  (a, code)

let join world name code =
  let client = World.client world (String.lowercase_ascii name) in
  World.send client (Set_name name);
  World.send client (Set_code (String.lowercase_ascii code));
  press client "Join Room";
  client

let three_players ?(mode = Game.Standard) seed =
  let world = World.create seed in
  let a, code = start world in
  let b = join world "Bo" code in
  World.deliver_all world;
  let c = join world "Cy" code in
  let clients = [ a; b; c ] in
  World.settle world clients;
  set_mode a mode;
  press a "🃏 Deal Cards & Start Round";
  World.settle world clients;
  (world, clients)

let same_everywhere clients =
  match List.map room clients with
  | first :: rest ->
      List.iter
        (fun other ->
          if not (Game.equal_room first other) then fail "players disagree")
        rest
  | [] -> ()

(** One click that moves the round along, if this player has one. *)
let try_to_act rng client =
  let page = World.page client in
  let pick = function
    | [] -> false
    | msgs ->
        World.send client (fst (World.draw rng msgs));
        true
  in
  pick (Page.buttons_starting page "Confirm")
  || pick (Page.buttons_starting page "Swap with")
  || pick (Page.unselected_cards page)

let finished client =
  match (room client).round with Some r -> Game.finished r | None -> false

(** Play with every message delayed and reordered at random. *)
let test_online_round mode () =
  for seed = 1 to 40 do
    let world, clients = three_players ~mode seed in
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

let test_local_round mode () =
  let world = World.create 1 in
  let client = World.client world "a" in
  press client "Local Pass & Play";
  for _ = 1 to 5 do
    set_mode client mode;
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
    let world, clients = three_players ~mode:Paragliding seed in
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

let test_communicate_and_swap () =
  let world, clients = three_players 11 in
  let a = List.hd clients in
  let card : Card.t =
    List.find
      (fun c -> Game.positions (Seat.get (round a).hands First) c <> [])
      (Seat.get (round a).hands First)
  in
  press a "📡 Communicate Card";
  World.send a (Open (Communicate (Some card)));
  let position = List.hd (Game.positions (Seat.get (round a).hands First) card) in
  press a (Text.position_button position);
  World.settle world clients;
  List.iter (fun c -> sees c (Text.position_meaning position)) clients;
  press a "⇄ Swap";
  let choice = List.hd (Game.swappable (round a) First) in
  World.send a (Open (Swap { target = Second; card = Some choice }));
  press a "Confirm Swap";
  World.settle world clients;
  List.iter (fun c -> sees c "⇄ Ann and Bo swapped a card.") clients;
  same_everywhere clients

let modes =
  Game.
    [ Standard; Small_deck; Fog 6; Scooter; Helicopter_pass; Skis; Jeep; Paragliding ]

let () =
  let case name f = Alcotest.test_case name `Quick f in
  let each f = List.map (fun m -> case (Game.show_mode m) (f m)) modes in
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
          case "communicate, then swap" test_communicate_and_swap;
        ] );
    ]
