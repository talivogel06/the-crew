(** Getting players into a game, and acting for them. *)

open Rules
open App

let fail format = Printf.ksprintf failwith format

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

let set_place client place =
  let fog_size =
    match (place : Game.place) with
    | Space (Fog n) -> string_of_int n
    | Space _ | Special_stage _ -> "6"
  in
  World.send client
    (Edit_form
       (fun form ->
         {
           form with
           settings = { form.settings with place };
           by_hand = true;
           fog_size;
         }))

(** Type in the task, and pick the players it needs before dealing. *)
let set_task ?(takers = Seat.all) client task =
  World.send client (Edit_form (fun form -> { form with typing = true; task; takers }))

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

let three_players ?(place = Game.Space Train) ?(task = "") seed =
  let world = World.create seed in
  let a, code = start world in
  let b = join world "Bo" code in
  World.deliver_all world;
  let c = join world "Cy" code in
  let clients = [ a; b; c ] in
  World.settle world clients;
  set_place a place;
  set_task a task;
  press a "🃏 Deal Cards & Start Round";
  World.settle world clients;
  (world, clients)

(** Two people, with Ghost sitting after the second. *)
let two_players ?(place = Game.Space Train) ?(task = "") seed =
  let world = World.create seed in
  let a, code = start world in
  let b = join world "Bo" code in
  let clients = [ a; b ] in
  World.settle world clients;
  press a (Text.ghost_seat "Bo");
  World.settle world clients;
  set_place a place;
  set_task a task;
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
  (* Choices on special stages *)
  pick
    (List.concat_map
       (Page.buttons_starting page)
       [
         "Fly There"; "Stay Here"; "Move the One"; "Tower of"; "Top "; "Bottom ";
         "On Its Number"; Text.turn_over; Text.deal_again;
       ]
    @ (if contains (Page.text page) Text.who_leads then
         List.concat_map
           (fun (p : Game.player) ->
             Page.buttons_starting page (Text.lead_with p.name))
           (room client).crew
       else []))
  || pick (Page.buttons_starting page "Confirm")
  || pick (Page.buttons_starting page "Swap with")
  || pick
       (Page.buttons_starting page Text.vote_yes
       @ Page.buttons_starting page Text.vote_no)
  || pick
       (Page.buttons_starting page Text.ghost_yes
       @ Page.buttons_starting page Text.ghost_no)
  || pick (Page.buttons_starting page (Text.give_to ""))
  || pick (Page.options page)
  || pick (Page.unselected_cards page)
