(** Communicating is checked when you confirm, not when you open the menu, and
    again when it is saved, in case someone else acted first. *)

open Rules
open App
open Support
open Players

let name client = Game.name (room client) (State.viewer_seat (session client))

(** What each player can see of the table, the tokens, and any problem. *)
let show clients =
  List.iter
    (fun (client : World.client) ->
      let round = round client in
      let list = function [] -> "-" | items -> String.concat ", " items in
      let table =
        List.map (fun (p : Game.play) -> Text.card p.card) round.table
      in
      let told =
        List.map
          (fun (c : Game.communication) ->
            Text.card c.card ^ " " ^ Text.position_meaning c.position)
          round.communications
      in
      Printf.printf "%-3s | table: %-8s | told: %s | tokens: %d%s\n"
        (name client) (list table) (list told)
        (Game.tokens_left round)
        (match client.model.error with
        | None -> ""
        | Some error -> " | " ^ error))
    clients

(** Open the menu and choose a card, but don't confirm yet. Gives back the
    label of the button that confirms it. *)
let open_menu client =
  let seat = State.viewer_seat (session client) in
  let hand = Seat.get (round client).hands seat in
  let can_tell card =
    Game.positions hand card <> []
    && not (Game.is_communicated (round client) card)
  in
  let card = List.find can_tell hand in
  press client "Communicate";
  World.send client (Open (Communicate (Some card)));
  Text.position_button (List.hd (Game.positions hand card))

let communicate client = press client (open_menu client)

let play client =
  World.send client (List.hd (Page.clickable_cards (World.page client)))

(** The player who leads, and the other two. *)
let game () =
  let world, clients = three_players 1 in
  let guide = (round (List.hd clients)).guide in
  let leads c = Seat.equal (State.viewer_seat (session c)) guide in
  match List.partition leads clients with
  | [ leader ], [ one; other ] -> (world, clients, leader, one, other)
  | _ -> fail "expected one guide"

let%expect_test "a trick begins while the menu is open" =
  let world, clients, leader, one, _ = game () in
  let confirm = open_menu one in
  play leader;
  World.settle world clients;
  press one confirm;
  World.settle world clients;
  show clients;
  [%expect {|
    Ann | table: Blue 1   | told: - | tokens: 3 | You can only do that before a trick begins.
    Bo  | table: Blue 1   | told: - | tokens: 3
    Cy  | table: Blue 1   | told: - | tokens: 3
    |}]

let%expect_test "a trick begins at the same moment" =
  let world, clients, leader, one, _ = game () in
  let confirm = open_menu one in
  play leader;
  World.deliver_all world;
  (* The card is saved, but this player hasn't heard about it yet. *)
  press one confirm;
  show [ one ];
  [%expect {| Ann | table: -        | told: Pink 2 Lowest of suit | tokens: 2 |}];
  World.settle world clients;
  show clients;
  [%expect {|
    Ann | table: Blue 1   | told: - | tokens: 3 | You can only do that before a trick begins.
    Bo  | table: Blue 1   | told: - | tokens: 3
    Cy  | table: Blue 1   | told: - | tokens: 3
    |}]

let%expect_test "someone takes the last token while the menu is open" =
  let world, clients, leader, one, other = game () in
  communicate leader;
  World.settle world clients;
  communicate leader;
  World.settle world clients;
  let confirm = open_menu one in
  communicate other;
  World.settle world clients;
  press one confirm;
  World.settle world clients;
  show clients;
  [%expect {|
    Ann | table: -        | told: Blue 1 Lowest of suit, Blue 9 Highest of suit, Pink 1 Lowest of suit | tokens: 0 | All the communication tokens have been used this round.
    Bo  | table: -        | told: Blue 1 Lowest of suit, Blue 9 Highest of suit, Pink 1 Lowest of suit | tokens: 0
    Cy  | table: -        | told: Blue 1 Lowest of suit, Blue 9 Highest of suit, Pink 1 Lowest of suit | tokens: 0
    |}]

let%expect_test "two players take the last token at the same moment" =
  let world, clients, leader, one, other = game () in
  communicate leader;
  World.settle world clients;
  communicate leader;
  World.settle world clients;
  communicate other;
  communicate one;
  World.settle world clients;
  show clients;
  [%expect {|
    Ann | table: -        | told: Blue 1 Lowest of suit, Blue 9 Highest of suit, Pink 2 Lowest of suit | tokens: 0
    Bo  | table: -        | told: Blue 1 Lowest of suit, Blue 9 Highest of suit, Pink 2 Lowest of suit | tokens: 0
    Cy  | table: -        | told: Blue 1 Lowest of suit, Blue 9 Highest of suit, Pink 2 Lowest of suit | tokens: 0 | All the communication tokens have been used this round.
    |}]
