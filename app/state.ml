(** What the app remembers, and how it changes. This follows the Elm
    architecture: {!update} takes the model and a message and returns the new
    model, plus commands for anything that has to happen outside. *)

open Rules

type place =
  | Local  (** One person trying the game out, who can see every hand. *)
  | Online of string  (** The room code. *)

(** The round settings being edited, before they are dealt. *)
type form = {
  settings : Game.settings;
      (** Except for the fog size and the task. The place only counts if the
          crew picks it by hand, or for choosing a task of a special stage. *)
  by_hand : bool;  (** Pick the place instead of following the logbook. *)
  choosing : bool;  (** Looking at the list of stages. *)
  fog_size : string;
  typing : bool;  (** Instead of drawing from the task piles. *)
  task : string;
      (** When typing: either the number on the card, or what it says. *)
  takers : Seat.t list;  (** For tasks that pick players before dealing. *)
}

type modal =
  | Communicate of Card.t option
  | Change_reserve
  | Last_trick
  | End_round

type session = {
  id : int;  (** Tells late replies for an earlier room apart from ours. *)
  place : place;
  viewer : string;  (** The player whose hand is shown. *)
  snapshot : Sync.snapshot;  (** The last version known to be saved. *)
  saving : Game.room option;  (** Our own action, while it is being saved. *)
  connected : bool;
  held_trick : Game.trick option;
      (** A just-completed trick, left on the table for a moment. *)
  form : form;
  modal : modal option;
  picks : Card.t list;  (** Cards selected for a special action. *)
  answer : Task.answer option;  (** Selected, but not confirmed yet. *)
  spaces : string option;  (** Typed in place of the suggested result. *)
}

type screen = Lobby of { busy : bool } | In_room of session

type model = {
  testing : bool;  (** Offers to play alone. Never on for real players. *)
  player_id : string;
  name : string;
  code : string;
  screen : screen;
  error : string option;
  sessions : int;  (** How many rooms have been opened so far. *)
}

type msg =
  | Set_name of string
  | Set_code of string
  | Play_locally of { ghost : bool }
  | Create_room
  | Create_with of int
  | Created of string * (Sync.snapshot, Sync.failure) result
  | Join_room
  | Joined of string * Sync.outcome
  | Leave
  | View_as of string
  | Edit_form of (form -> form)
      (** Says only what changes. Sending the whole form would undo an earlier
          edit that the page hasn't been redrawn with yet. *)
  | Open of modal
  | Close
  | Pick of { card : Card.t; limit : int }
      (** Select or deselect a card. Past the limit, the oldest pick goes. *)
  | Select_answer of Task.answer
  | Set_spaces of string
  | Act of Game.action
  | Act_randomly of (int -> Game.action)
  | Submitted of int * Sync.outcome
  | Poll of int
  | Polled of int * (Sync.snapshot, Sync.failure) result
  | Release_trick of int * int

(** Commands, carried out by the browser (or by a test). *)
type 'msg Vdom.Cmd.t +=
  | With_server of (Sync.server -> ('msg -> unit) -> unit)
  | After of int * 'msg  (** Milliseconds. *)
  | Random of (int -> 'msg)

let poll_every = 1300
let hold_trick_for = 1800

let form_of_settings (settings : Game.settings) =
  let fog_size =
    match settings.place with
    | Space (Fog size) -> string_of_int size
    | Space _ | Special_stage _ -> "6"
  in
  { settings; by_hand = false; choosing = false; fog_size; typing = false; task = ""; takers = [] }

(** What to play next: a special stage goes on with its next task. *)
let next_form (room : Game.room) =
  let place =
    match room.settings.place with
    | Special_stage { stage; _ } -> Game.stage_place room stage
    | Space _ as place -> place
  in
  form_of_settings { room.settings with place }

(** How many players this task needs before dealing. *)
let takers_needed ~ghost (task : Task.t) =
  match task.assignment with
  | _ when ghost -> 0
  | Before_dealing { players; _ } -> players
  | Everyone | Volunteer _ -> 0

(** Choose or unchoose a player. Past the limit, the oldest choice goes. *)
let toggle_taker ~limit seat form =
  let others = List.filter (fun s -> not (Seat.equal s seat)) form.takers in
  let takers =
    if List.mem seat form.takers then others
    else fst (Random_order.take limit (seat :: others))
  in
  { form with takers }

let drawn_task (room : Game.room) =
  Option.bind room.task_piles (fun (piles : Task_piles.t) -> piles.drawn)

let place_of_form (room : Game.room) form : Game.place =
  match
    ( form.settings.place,
      int_of_string_opt form.fog_size,
      Game.next_place room )
  with
  | Space (Fog _), Some size, _ when form.by_hand -> Space (Fog size)
  | place, _, _ when form.by_hand -> place
  | Special_stage chosen, _, Some (Special_stage { stage; _ })
    when chosen.stage = stage ->
      Special_stage chosen
  | _, _, Some next -> next
  | place, _, None -> place

let task_of_form (room : Game.room) form : Game.task =
  let ghost = Option.is_some (Game.ghost room) in
  let typed =
    match drawn_task room with
    | _ when form.typing -> String.trim form.task
    | Some { number; _ } -> string_of_int number
    | None -> ""
  in
  match (place_of_form room form, int_of_string_opt typed) with
  | Special_stage _, _ -> Written ""
  | Space _, None -> Written typed
  | Space _, Some number ->
      let needed =
        Option.fold ~none:0 ~some:(takers_needed ~ghost) (Task.find number)
      in
      let takers, _ = Random_order.take needed form.takers in
      Numbered { number; takers }

let settings_of_form room form : Game.settings =
  {
    form.settings with
    place = place_of_form room form;
    on_journey = not form.by_hand;
    task = task_of_form room form;
  }

let init ?(testing = false) player_id =
  Vdom.return
    {
      testing;
      player_id;
      name = "";
      code = "";
      screen = Lobby { busy = false };
      error = None;
      sessions = 0;
    }

(** The room as it should be shown: our own action appears immediately. *)
let room session = Option.value session.saving ~default:session.snapshot.room

let viewer_seat session =
  Option.value (Game.seat_of (room session) session.viewer) ~default:First

let code_letters = "ABCDEFGHJKLMNPQRSTUVWXYZ23456789"

let room_code seed =
  let rng = Random.State.make [| seed |] in
  String.init 5 (fun _ ->
      code_letters.[Random.State.int rng (String.length code_letters)])

let clean_code code =
  String.uppercase_ascii code
  |> String.to_seq
  |> Seq.filter (function 'A' .. 'Z' | '0' .. '9' -> true | _ -> false)
  |> String.of_seq

let player model =
  let name =
    match String.trim model.name with
    | "" -> Printf.sprintf "Crew %d" (10 + (Hashtbl.hash model.player_id mod 90))
    | name -> name
  in
  { Game.id = model.player_id; name }

let enter model place snapshot =
  let id = model.sessions + 1 in
  let session =
    {
      id;
      place;
      viewer = model.player_id;
      snapshot;
      saving = None;
      connected = true;
      held_trick = None;
      form = next_form snapshot.Sync.room;
      modal = None;
      picks = [];
      answer = None;
      spaces = None;
    }
  in
  let c =
    match place with Local -> [] | Online _ -> [ After (poll_every, Poll id) ]
  in
  Vdom.return ~c
    { model with screen = In_room session; sessions = id; error = None }

(** Call after anything that may have changed the room on show. *)
let room_changed ~before session =
  let after = room session in
  match (before.Game.round, after.round) with
  | Some old, Some round when List.length round.tricks > List.length old.tricks
    ->
      let count = List.length round.tricks in
      ( { session with held_trick = List.nth_opt round.tricks 0 },
        [ After (hold_trick_for, Release_trick (session.id, count)) ] )
  | Some old, Some round when List.length round.tricks = List.length old.tricks
    ->
      (session, [])
  | None, None ->
      (* Whoever was picked stays picked if people change seats. *)
      let moved = Game.moved_seat ~before ~after in
      let form = session.form in
      let driver = form.settings.driver in
      let driver = Option.value (moved driver) ~default:driver in
      let form =
        {
          form with
          settings = { form.settings with driver };
          takers = List.filter_map moved form.takers;
        }
      in
      ({ session with form }, [])
  | _, round ->
      (* A round began or ended, or our own action was undone. *)
      let form =
        if Option.is_none round then
          let { typing; by_hand; _ } = session.form in
          { (next_form after) with typing; by_hand }
        else session.form
      in
      ( {
          session with
          held_trick = None;
          form;
          modal = None;
          picks = [];
          answer = None;
          spaces = None;
        },
        [] )

let continue ?error ?(c = []) model ~before session =
  let session, more = room_changed ~before session in
  Vdom.return ~c:(c @ more) { model with screen = In_room session; error }

let act model session action =
  let before = room session in
  match (session.saving, Game.apply before action) with
  | Some _, _ -> Vdom.return model
  | None, Error error ->
      Vdom.return { model with error = Some (Text.error error) }
  | None, Ok after -> (
      let form =
        match action with
        | Game.Start_stage _ -> { session.form with choosing = false }
        | _ -> session.form
      in
      let session =
        { session with form; modal = None; picks = []; answer = None }
      in
      match session.place with
      | Local ->
          let snapshot = { session.snapshot with room = after } in
          continue model ~before { session with snapshot }
      | Online code ->
          let submit server send =
            Sync.submit server code session.snapshot action (fun outcome ->
                send (Submitted (session.id, outcome)))
          in
          continue model ~before
            ~c:[ With_server submit ]
            { session with saving = Some after })

let submitted model session outcome =
  let before = room session in
  let session = { session with saving = None } in
  match (outcome : Sync.outcome) with
  | Saved snapshot ->
      continue model ~before { session with snapshot; connected = true }
  | Rejected (error, snapshot) ->
      continue model ~before ~error:(Text.error error)
        { session with snapshot; connected = true }
  | Failed failure ->
      continue model ~before
        ~error:("That wasn't saved. " ^ Text.failure failure)
        session

let polled model session result =
  let c = [ After (poll_every, Poll session.id) ] in
  let before = room session in
  match result with
  | Ok (latest : Sync.snapshot) ->
      let session = { session with connected = true } in
      let is_news = latest.room.rev > session.snapshot.room.rev in
      let session =
        if is_news && Option.is_none session.saving then
          { session with snapshot = latest }
        else session
      in
      continue ?error:model.error model ~c ~before session
  | Error failure ->
      let error =
        match (failure : Sync.failure) with
        | Unreachable | Too_busy | Server_error _ -> model.error
        | Refused | Unreadable | Missing -> Some (Text.failure failure)
      in
      continue ?error model ~c ~before { session with connected = false }

let update_lobby model msg =
  let failed error =
    Vdom.return
      { model with screen = Lobby { busy = false }; error = Some error }
  in
  let busy c =
    Vdom.return ~c { model with screen = Lobby { busy = true }; error = None }
  in
  match msg with
  | Set_name name -> Vdom.return { model with name }
  | Set_code code -> Vdom.return { model with code }
  | Play_locally { ghost } when model.testing ->
      let add action room =
        Result.value (Game.apply room action) ~default:room
      in
      let room =
        Game.create (player model)
        |> add Add_crewmate
        |> add (if ghost then Add_ghost { after = Second } else Add_crewmate)
      in
      enter model Local { room; version = "" }
  | Create_room -> busy [ Random (fun seed -> Create_with seed) ]
  | Create_with seed ->
      let code = room_code seed in
      let create server send =
        Sync.create server code
          (Game.create (player model))
          (fun result -> send (Created (code, result)))
      in
      busy [ With_server create ]
  | Created (code, Ok snapshot) -> enter model (Online code) snapshot
  | Created (_, Error failure) -> failed (Text.failure failure)
  | Join_room -> (
      match clean_code model.code with
      | code when String.length code <> 5 -> failed Text.bad_room_code
      | code ->
          let join server send =
            (* Coming back without typing a name keeps the old one. *)
            let rename = String.trim model.name <> "" in
            Sync.join server code ~rename (player model) (fun outcome ->
                send (Joined (code, outcome)))
          in
          busy [ With_server join ])
  | Joined (code, Saved snapshot) -> enter model (Online code) snapshot
  | Joined (_, Rejected (error, _)) -> failed (Text.error error)
  | Joined (_, Failed failure) -> failed (Text.failure failure)
  | _ -> Vdom.return model

let update_session model session msg =
  let set session =
    Vdom.return { model with screen = In_room session; error = None }
  in
  match msg with
  | Leave ->
      Vdom.return { model with screen = Lobby { busy = false }; error = None }
  | View_as viewer when session.place = Local ->
      set { session with viewer; modal = None; picks = []; answer = None }
  | Edit_form edit -> set { session with form = edit session.form }
  | Open modal -> set { session with modal = Some modal }
  | Close -> set { session with modal = None }
  | Pick { card; limit } ->
      let picks =
        if Card.mem card session.picks then Card.remove card session.picks
        else fst (Random_order.take limit (card :: session.picks))
      in
      set { session with picks }
  | Select_answer answer -> set { session with answer = Some answer }
  | Set_spaces spaces -> set { session with spaces = Some spaces }
  | Act action -> act model session action
  | Act_randomly action ->
      Vdom.return ~c:[ Random (fun seed -> Act (action seed)) ] model
  | Submitted (id, outcome) when id = session.id ->
      submitted model session outcome
  | Poll id when id = session.id -> (
      match session.place with
      | Local -> Vdom.return model
      | Online code ->
          let load server send =
            Sync.load server code (fun result -> send (Polled (id, result)))
          in
          Vdom.return ~c:[ With_server load ] model)
  | Polled (id, result) when id = session.id -> polled model session result
  | Release_trick (id, count) when id = session.id ->
      let shown =
        match (room session).round with
        | Some round -> List.length round.tricks
        | None -> 0
      in
      let held_trick = if shown = count then None else session.held_trick in
      Vdom.return
        { model with screen = In_room { session with held_trick } }
  | _ -> Vdom.return model

let update model msg =
  match (msg, model.screen) with
  | _, Lobby _ -> update_lobby model msg
  | _, In_room session -> update_session model session msg
