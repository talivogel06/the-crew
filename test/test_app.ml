open Rules
open App
open Support
open Players

let finished client =
  match room client with
  | { round = Some r; settings; _ } ->
      Game.finished r && r.pending = [] && not (Game.may_deal_again settings r)
  | { round = None; _ } -> false

(** A different task for each seed, all 104 of them in turn. *)
let task_for seed = string_of_int (1 + (seed mod List.length Task.all))

(** Guess the missing card, if there is one. *)
let guess_if_asked rng client =
  let to_guess () =
    let round = round client in
    Option.is_some round.hidden && Option.is_none round.guess
  in
  while to_guess () do
    ignore (try_to_act rng client)
  done

(** Play with every message delayed and reordered at random. *)
let test_online_round start first place () =
  for seed = first to first + 24 do
    let (world : World.t), clients = start place (task_for seed) seed in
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
    List.iter (fun c -> sees c "Round complete!") clients;
    guess_if_asked world.rng (List.hd clients);
    World.settle world clients;
    (* All three record the result before hearing from each other. *)
    List.iter (fun c -> press c Text.failed) clients;
    World.settle world clients;
    same_everywhere clients;
    Alcotest.(check int)
      "recorded once" 1
      (List.length (room (List.hd clients)).results)
  done

let test_local_round first place () =
  let world = World.create 1 in
  let client = World.client world "a" in
  press client "Test Alone";
  for seed = first to first + 24 do
    set_place client place;
    set_task client (task_for seed);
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
    World.fire_timers client;
    guess_if_asked world.rng client;
    press client (if seed mod 2 = 0 then Text.succeeded else Text.failed)
  done;
  Alcotest.(check int)
    "every round is recorded" 25
    (List.length (room client).results);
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
  does_not_see client "Reconnecting..."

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

let test_new_name () =
  let world, clients = three_players 4 in
  let a = List.hd clients and b = List.nth clients 1 in
  let code =
    match (session a).place with Online code -> code | Local -> assert false
  in
  let names client = List.map (fun p -> p.Game.name) (room client).crew in
  let check_names what expected =
    World.settle world clients;
    List.iter
      (fun c -> Alcotest.(check (list string)) what expected (names c))
      clients
  in
  let hand = Seat.get (round a).hands Second in
  press b "Leave Room";
  World.send b (Set_name "Bob");
  press b "Join Room";
  check_names "everyone sees the new name" [ "Ann"; "Bob"; "Cy" ];
  Alcotest.(check bool)
    "same seat and hand" true
    (State.viewer_seat (session b) = Second
    && List.equal Card.equal hand (Seat.get (round b).hands Second));
  (* A refreshed page has forgotten the name, which isn't a new name. *)
  let again = World.client world "bo" in
  World.send again (Set_code code);
  press again "Join Room";
  World.deliver_all world;
  Alcotest.(check (list string))
    "a blank name changes nothing" [ "Ann"; "Bob"; "Cy" ] (names again)

let test_changing_seats () =
  let world = World.create 7 in
  let a, code = start world in
  let b = join world "Bo" code in
  World.deliver_all world;
  let c = join world "Cy" code in
  let clients = [ a; b; c ] in
  World.settle world clients;
  (* Cy has picked Ann to steer. *)
  World.send c
    (Edit_form
       (fun form ->
         { form with settings = { form.settings with driver = First } }));
  let order expected =
    World.settle world clients;
    same_everywhere clients;
    List.iter (fun client -> sees client ("Turns go " ^ expected)) clients
  in
  order "Ann → Bo → Cy, and then back to Ann.";
  (* Two people have the same idea at the same time. *)
  press a (Text.swap_with "Bo");
  press b (Text.swap_with "Bo");
  order "Bo → Ann → Cy, and then back to Bo.";
  Alcotest.(check bool)
    "Cy's pick moved with Ann" true
    ((session c).form.settings.driver = Second);
  press c (Text.swap_with "Bo");
  order "Cy → Ann → Bo, and then back to Cy.";
  set_place a (Space Train);
  set_task a "";
  press a "🃏 Deal Cards & Start Round";
  World.settle world clients;
  Alcotest.(check bool)
    "everyone has their own seat" true
    (List.map (fun x -> State.viewer_seat (session x)) clients
    = [ Second; Third; First ])

let press_stage client number =
  match
    Page.buttons_starting (World.page client) (Printf.sprintf "%d. " number)
  with
  | msg :: _ -> World.send client msg
  | [] -> fail "stage %d isn't listed" number

let test_task_piles () =
  let world = World.create 8 in
  let a, code = start world in
  let b = join world "Bo" code in
  World.deliver_all world;
  let c = join world "Cy" code in
  let clients = [ a; b; c ] in
  World.settle world clients;
  let settle () =
    World.settle world clients;
    same_everywhere clients
  in
  let piles () = Option.get (room a).task_piles in
  press_stage c 1;
  settle ();
  (* Two people shuffle, and then two people choose, at the same time. *)
  press a Text.shuffle_all;
  press b Text.shuffle_all;
  settle ();
  Alcotest.(check bool)
    "nothing to deal yet" true
    (Page.button (World.page a) "🃏 Deal Cards & Start Round" = None);
  List.iter
    (fun (p : Task_piles.pile) ->
      let task = Option.get (Task.find (List.hd p.cards)) in
      List.iter (fun client -> does_not_see client task.text) clients)
    (piles ()).piles;
  press b Text.turn_over_task;
  press c Text.turn_over_task;
  settle ();
  let number =
    match (piles ()).drawn with
    | Some { number; _ } -> number
    | None -> fail "nothing was drawn"
  in
  List.iter (fun client -> sees client (Printf.sprintf "Task %d" number)) clients;
  press c Text.put_back_task;
  settle ();
  Alcotest.(check bool) "put back" true ((piles ()).drawn = None);
  press a Text.turn_over_task;
  settle ();
  (* Anyone can deal, whoever turned it over. *)
  World.send b (Edit_form (fun form -> { form with takers = Seat.all }));
  press b "🃏 Deal Cards & Start Round";
  settle ();
  (match (room a).settings.task with
  | Numbered x -> Alcotest.(check int) "the task that was drawn" number x.number
  | Written _ -> fail "the drawn task wasn't used");
  while not (finished a) do
    World.settle world clients;
    List.iter (fun client -> ignore (try_to_act world.rng client)) clients
  done;
  World.settle world clients;
  guess_if_asked world.rng a;
  World.settle world clients;
  press a Text.failed;
  settle ();
  Alcotest.(check (list int)) "it has been played" [ number ] (piles ()).played;
  List.iter (fun client -> sees client Text.piles_note) clients;
  List.iter
    (fun client -> sees client "You are 7 spaces from the airplane. The time marker is 4 spaces from it.")
    clients;
  (* On foot, only the easier one may be chosen. *)
  set_place a (Space On_foot);
  let choices = List.length (Page.buttons_starting (World.page a) Text.turn_over_task) in
  let rated =
    List.map
      (fun (p : Task_piles.pile) -> Task_piles.(rated (back (List.hd p.cards))))
      (piles ()).piles
  in
  let easiest = List.fold_left min 6 rated in
  Alcotest.(check int)
    "the easier one" (List.length (List.filter (( = ) easiest) rated)) choices

(** From the list of stages to the airplane, and on to the next stage. *)
let test_journey () =
  let world = World.create 9 in
  let a, code = start world in
  let b = join world "Bo" code in
  World.deliver_all world;
  let c = join world "Cy" code in
  let clients = [ a; b; c ] in
  let settle () =
    World.settle world clients;
    same_everywhere clients
  in
  settle ();
  (* Two people start different stages at the same time: the last one counts. *)
  press_stage a 2;
  press_stage b 1;
  settle ();
  let journey () = Option.get (room a).journey in
  press c Text.change_stage;
  press_stage c 2;
  settle ();
  List.iter (fun client -> sees client "Stage 2: Appenzell to Davos") clients;
  press a Text.shuffle_all;
  settle ();
  let rounds = ref 0 in
  while not (Journey.arrived (journey ())) do
    incr rounds;
    if !rounds > 60 then fail "never arrived";
    press a Text.turn_over_task;
    settle ();
    World.send b (Edit_form (fun form -> { form with takers = Seat.all }));
    press b "🃏 Deal Cards & Start Round";
    settle ();
    while not (finished a) do
      World.settle world clients;
      List.iter (fun client -> ignore (try_to_act world.rng client)) clients
    done;
    settle ();
    guess_if_asked world.rng a;
    settle ();
    press c (if !rounds mod 3 = 0 then Text.failed else Text.succeeded);
    settle ()
  done;
  Alcotest.(check bool)
    "there is nothing to deal" true
    (Page.button (World.page a) "🃏 Deal Cards & Start Round" = None);
  List.iter (fun client -> sees client "You made it to Davos!") clients;
  press b (Text.next_stage 3);
  settle ();
  List.iter (fun client -> sees client "Stage 3: St. Moritz to Milan") clients;
  Alcotest.(check int) "with a score" 1 (List.length (journey ()).scores);
  press b Text.change_stage;
  press_stage b 5;
  settle ();
  List.iter (fun client -> sees client "Types apart") clients;
  press c "🃏 Deal Cards & Start Round";
  settle ();
  Alcotest.(check bool)
    "a special stage" true
    ((room a).settings.place = Special_stage { stage = 5; task = 0 })

let test_local_then_online () =
  (* In the JavaScript version, both players ended up in the same seat. *)
  let world = World.create 1 in
  let a = World.client world "a" and b = World.client world "b" in
  List.iter
    (fun c ->
      press c "Test Alone";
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

let by_role clients =
  let guide = (round (List.hd clients)).guide in
  let sitting seat c = Seat.equal (State.viewer_seat (session c)) seat in
  let find seat = List.find (sitting seat) clients in
  (find guide, find (Seat.left guide), find (Seat.right guide))

let test_target_is_hidden () =
  let _, clients = three_players ~task:"7" 2 in
  let guide, left, right = by_role clients in
  let secret = Text.target (Option.get (round guide).target) in
  does_not_see guide secret;
  sees guide Text.target_hidden;
  sees left secret;
  sees right secret

let test_answer_is_hidden () =
  let world, clients = three_players ~task:"29" 2 in
  let guide, left, _ = by_role clients in
  World.send guide (Select_answer (Number_is 9));
  press guide "Confirm";
  World.settle world clients;
  sees guide ": 9";
  sees left "has answered in secret";
  does_not_see left ": 9"

let test_noted_card_is_hidden () =
  let world = World.create 3 in
  let a, code = start world in
  let b = join world "Bo" code in
  World.deliver_all world;
  let c = join world "Cy" code in
  World.settle world [ a; b; c ];
  set_place a (Space Train);
  set_task a ~takers:[] "48";
  Alcotest.(check bool)
    "can't deal yet" true
    (Page.button (World.page a) "🃏 Deal Cards & Start Round" = None);
  press a "Bo";
  press a "🃏 Deal Cards & Start Round";
  World.settle world [ a; b; c ];
  let card = snd (List.hd (round a).noted) in
  let secret = Text.noted ~name:"Bo" [ card ] in
  sees b secret;
  List.iter
    (fun x ->
      does_not_see x secret;
      sees x "Bo drew a secret card")
    [ a; c ]

let test_votes_are_hidden () =
  let world, clients = three_players ~task:"50" 2 in
  let guide, left, _ = by_role clients in
  press left Text.vote_yes;
  World.settle world clients;
  (* The guide can't tell who has voted, or how. *)
  sees guide Text.vote_yes;
  does_not_see guide "Taken on by"

(** The missing card must not show up anywhere until it has been guessed. *)
let test_missing_card () =
  let world, clients = three_players ~task:"96" 5 in
  while not (finished (List.hd clients)) do
    ignore (play_one world clients)
  done;
  World.settle world clients;
  let a = List.hd clients in
  List.iter
    (fun c ->
      does_not_see c "Every Trick";
      does_not_see c "The missing card was")
    clients;
  let hidden = Option.get (round a).hidden in
  World.send a (Pick { card = hidden; limit = 1 });
  press a "Confirm";
  World.settle world clients;
  List.iter
    (fun c ->
      sees c "The missing card was";
      sees c "Every Trick";
      sees c (Text.verdict (Some (Succeeded { spaces = 4 }))))
    clients

(** The app thinks it's over, but the crew would rather play on. *)
let test_keep_playing () =
  let decided client =
    Game.is_decided (room client).settings (round client)
  in
  (* Task 7 has a secret number, which is too high or too low quite early. *)
  let rec play_until_decided seed =
    let world, clients = three_players ~task:"7" seed in
    let a = List.hd clients in
    while not (decided a || finished a) do
      ignore (play_one world clients);
      World.settle world clients
    done;
    if finished a then play_until_decided (seed + 1) else (world, clients)
  in
  let world, clients = play_until_decided 1 in
  let asked = Text.verdict_note in
  let guide, left, _ = by_role clients in
  let secret = Text.target (Option.get (round guide).target) in
  List.iter (fun c -> sees c asked) clients;
  does_not_see guide secret;
  press left Text.keep_playing;
  World.settle world clients;
  List.iter (fun c -> does_not_see c asked) clients;
  (* It stays closed, and the secret stays secret, until the end. *)
  while not (finished guide) do
    does_not_see guide asked;
    does_not_see guide secret;
    ignore (play_one world clients);
    World.settle world clients
  done;
  List.iter
    (fun c ->
      sees c asked;
      sees c secret;
      does_not_see c Text.keep_playing)
    clients;
  press guide Text.succeeded;
  World.settle world clients;
  Alcotest.(check int) "recorded" 1 (List.length (room guide).results)

(** Two edits made before the page has been redrawn both count. *)
let test_quick_edits () =
  let client = World.client (World.create 1) "a" in
  press client "Test Alone";
  press client Text.pick_by_hand;
  press client Text.type_instead;
  let page = World.page client in
  let pick = List.hd (Page.buttons_starting page "🛵") in
  let typed = Page.typing page "41" in
  World.send client pick;
  World.send client typed;
  let settings = State.settings_of_form (room client) (session client).form in
  Alcotest.(check bool)
    "both are kept" true
    (settings.place = Space Scooter
    && settings.task = Numbered { number = 41; takers = [] })

(** Online, nobody can look at another player's hand. *)
let test_no_peeking () =
  List.iter
    (fun (world, clients) ->
      List.iter
        (fun (client : World.client) ->
          let buttons = Page.buttons_starting (World.page client) "View: " in
          Alcotest.(check int) "no such buttons" 0 (List.length buttons);
          let seat = State.viewer_seat (session client) in
          List.iter
            (fun (p : Game.player) -> World.send client (View_as p.id))
            (room client).crew;
          Alcotest.(check bool)
            "and no other way" true
            (State.viewer_seat (session client) = seat))
        clients;
      ignore world)
    [ three_players 1; two_players 1 ]

(** Real players aren't offered the mode that shows every hand. *)
let test_real_lobby () =
  let client = World.client (World.create 1) "a" in
  client.model <- { client.model with testing = false };
  does_not_see client "Test Alone";
  World.send client (Play_locally { ghost = false });
  match client.model.screen with
  | Lobby _ -> ()
  | In_room _ -> fail "started a test game"

let test_only_scout_plays_ghost () =
  for seed = 1 to 10 do
    let world, clients = two_players seed in
    let r = round (List.hd clients) in
    let is_scout c = Some (State.viewer_seat (session c)) = Game.scout r in
    let scout = List.find is_scout clients in
    let guide = List.find (fun c -> not (is_scout c)) clients in
    let turn () = Game.turn (round scout) in
    while turn () <> Some Third do
      ignore (play_one world clients)
    done;
    sees scout "Play a card for Ghost";
    does_not_see guide "Play a card for Ghost";
    let clickable c = List.length (Page.clickable_cards (World.page c)) in
    Alcotest.(check int) "the guide can't" 0 (clickable guide);
    let before = (round scout).hands.third in
    World.send scout (List.hd (Page.clickable_cards (World.page scout)));
    World.settle world clients;
    same_everywhere clients;
    Alcotest.(check bool)
      "Ghost has played" true
      (List.exists
         (fun card -> not (Card.mem card (round guide).hands.third))
         before)
  done

let test_no_reminders () =
  let world, clients = three_players 11 in
  let a = List.hd clients in
  let hand = Seat.get (round a).hands First in
  let card = List.find (fun c -> Game.positions hand c <> []) hand in
  let position = List.hd (Game.positions hand card) in
  World.send a (Act (Communicate { seat = First; card; position; seed = 1 }));
  World.settle world clients;
  List.iter (fun c -> does_not_see c "REMINDER") clients;
  sees a (Text.position_meaning position)

let test_change_the_result () =
  let world, clients = three_players ~task:"1" 5 in
  let a = List.hd clients in
  press a "End Round";
  World.send a (Set_spaces "2");
  press a Text.succeeded;
  World.settle world clients;
  List.iter (fun c -> sees c "🚂 Train • Task 1 • 2 spaces") clients;
  press a "🃏 Deal Cards & Start Round";
  World.settle world clients;
  press a "End Round";
  press a "Throw Away Without Recording";
  World.settle world clients;
  Alcotest.(check int) "still one" 1 (List.length (room a).results)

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
  press a "Test Alone";
  sees a "<b>Ann</b>"

let test_communicate () =
  let world, clients = three_players 11 in
  let a = List.hd clients in
  let hand = Seat.get (round a).hands First in
  let card = List.find (fun c -> Game.positions hand c <> []) hand in
  let position = List.hd (Game.positions hand card) in
  press a "Communicate";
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
      let button = Page.button (World.page client) "Communicate" in
      Alcotest.(check bool) "greyed out" true (button = None);
      sees client "You can't communicate while paragliding.")
    clients

let places =
  List.map (fun space -> Game.Space space) (Space.all ~fog:6)
  @ List.map
      (fun (stage, task) -> Game.Special_stage { stage; task })
      [ (5, 0); (8, 0); (14, 0); (19, 0); (20, 0); (20, 3); (23, 1); (23, 2) ]

let () =
  let case name f = Alcotest.test_case name `Quick f in
  (* 25 rounds in each place, which covers every task several times. *)
  let each f =
    List.mapi (fun i p -> case (Game.show_place p) (f (1 + (25 * i)) p)) places
  in
  Alcotest.run "app"
    [
      ("local rounds", each test_local_round);
      ("online rounds, random delays", each (test_online_round (fun place task -> three_players ~place ~task)));
      ( "online rounds with Ghost, random delays",
        each (test_online_round (fun place task -> two_players ~place ~task)) );
      ( "at the same time",
        [
          case "choosing" test_simultaneous_choices;
          case "joining" test_simultaneous_joins;
          case "a new name" test_new_name;
          case "changing seats" test_changing_seats;
          case "task piles" test_task_piles;
          case "the journey" test_journey;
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
          case "target hidden from the guide" test_target_is_hidden;
          case "answer hidden from the others" test_answer_is_hidden;
          case "noted card hidden from the others" test_noted_card_is_hidden;
          case "votes hidden" test_votes_are_hidden;
          case "missing card" test_missing_card;
          case "keep playing" test_keep_playing;
          case "changing the result" test_change_the_result;
          case "quick edits" test_quick_edits;
          case "no peeking" test_no_peeking;
          case "real lobby" test_real_lobby;
          case "only the scout plays for Ghost" test_only_scout_plays_ghost;
          case "no reminder banners" test_no_reminders;
          case "names are plain text" test_names_are_text;
          case "communicating" test_communicate;
          case "paragliding is silent" test_paragliding_is_silent;
        ] );
    ]
