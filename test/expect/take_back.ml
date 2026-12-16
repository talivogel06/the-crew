(** Taking back a card to communicate it instead, with everyone's view of it. *)

open Rules
open App
open Support
open Players

let name client = Game.name (room client) (State.viewer_seat (session client))

let show clients =
  List.iter
    (fun (client : World.client) ->
      let round = round client in
      let list = function [] -> "-" | items -> String.concat ", " items in
      let table = List.map (fun (p : Game.play) -> Text.card p.card) round.table in
      let told =
        List.map
          (fun (c : Game.communication) -> Text.card c.card)
          round.communications
      in
      let offered =
        Page.buttons_starting (World.page client) "Take back" <> []
      in
      let refused =
        contains (Page.text (World.page client)) "You can't take back"
      in
      Printf.printf "%-3s | table: %s | told: %s | tokens: %d%s%s%s\n" (name client)
        (list table) (list told) (Game.tokens_left round)
        (if offered then " | can take it back" else "")
        (if refused then " | told why not" else "")
        (match client.model.error with None -> "" | Some e -> " | " ^ e))
    clients

let client_at clients seat =
  List.find (fun c -> State.viewer_seat (session c) = seat) clients

(** Three players who allow take-backs, where the leader plays a card that they
    could have communicated, or couldn't have. *)
let game ?(tellable = true) () =
  let world = World.create 1 in
  let a, code = start world in
  let b = join world "Bo" code in
  World.deliver_all world;
  let c = join world "Cy" code in
  let clients = [ a; b; c ] in
  World.settle world clients;
  (* What counts is the choice of whoever deals. *)
  press a "↩️ Take-Backs: Off";
  set_place a (Space Train);
  set_task a "";
  press a "🃏 Deal Cards & Start Round";
  World.settle world clients;
  let r = round a in
  let hand = Seat.get r.hands r.guide in
  let can_tell c = Game.positions hand c <> [] in
  let card = List.find (fun c -> can_tell c = tellable) hand in
  let leader = client_at clients r.guide in
  let next = client_at clients (Seat.left r.guide) in
  World.send leader (Act (Play { seat = r.guide; card }));
  (world, clients, leader, next)

let take_back client =
  match Page.buttons_starting (World.page client) "Take back" with
  | [ msg ] -> World.send client msg
  | _ -> fail "expected one way to take it back"

let play client =
  World.send client (List.hd (Page.clickable_cards (World.page client)))

let%expect_test "a card becomes a communication" =
  let world, clients, leader, _ = game () in
  World.settle world clients;
  show clients;
  [%expect {|
    Ann | table: Blue 1 | told: - | tokens: 3
    Bo  | table: Blue 1 | told: - | tokens: 3 | can take it back
    Cy  | table: Blue 1 | told: - | tokens: 3
    |}];
  take_back leader;
  World.settle world clients;
  show clients;
  [%expect {|
    Ann | table: - | told: Blue 1 | tokens: 2
    Bo  | table: - | told: Blue 1 | tokens: 2
    Cy  | table: - | told: Blue 1 | tokens: 2
    |}]

let%expect_test "the next player has already played" =
  let world, clients, leader, next = game () in
  World.settle world clients;
  play next;
  World.settle world [ next ];
  (* The leader hasn't heard about it yet. *)
  take_back leader;
  World.settle world clients;
  show clients;
  [%expect {|
    Ann | table: Blue 1, Blue 3 | told: - | tokens: 3
    Bo  | table: Blue 1, Blue 3 | told: - | tokens: 3 | It's too late: something has happened since.
    Cy  | table: Blue 1, Blue 3 | told: - | tokens: 3 | can take it back
    |}]

let%expect_test "it isn't offered unless the option is on" =
  let world, clients = three_players 1 in
  let r = round (List.hd clients) in
  play (client_at clients r.guide);
  World.settle world clients;
  show clients;
  [%expect {|
    Ann | table: Blue 1 | told: - | tokens: 3
    Bo  | table: Blue 1 | told: - | tokens: 3
    Cy  | table: Blue 1 | told: - | tokens: 3
    |}]

let%expect_test "the card couldn't have been communicated" =
  let world, clients, _, _ = game ~tellable:false () in
  World.settle world clients;
  show clients;
  [%expect {|
    Ann | table: Blue 2 | told: - | tokens: 3
    Bo  | table: Blue 2 | told: - | tokens: 3 | told why not
    Cy  | table: Blue 2 | told: - | tokens: 3
    |}]
