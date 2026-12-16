open Rules
open State
open Vdom

let empty = fragment []
let cond condition node = if condition then node () else empty

(* Small building blocks *)

let panel ?(kind = "") children =
  div ~a:[ class_ (String.trim ("panel " ^ kind)) ] children

let row children = div ~a:[ class_ "flex-row" ] children
let spread children = div ~a:[ class_ "space-between" ] children
let grid n children = div ~a:[ class_ (Printf.sprintf "grid-%d" n) ] children
let heading level s = elt (Printf.sprintf "h%d" level) [ text s ]
let subtitle s = div ~a:[ class_ "subtitle" ] [ text s ]
let strong s = elt "strong" [ text s ]
let badge ?(kind = "") s = txt_span ~a:[ class_ ("badge " ^ kind) ] s

let button ?(enabled = true) ?(small = false) kind label msg =
  let size = if small then " btn-sm" else "" in
  elt "button"
    ~a:
      [
        type_button;
        class_ ("btn-" ^ kind ^ size);
        disabled (not enabled);
        onclick (fun _ -> msg);
      ]
    [ text label ]

let field label control =
  elt "label" [ text label; control ]

let text_input ?(a = []) current msg =
  input ~a:(a @ [ type_ "text"; value current; oninput msg ]) []

let number_input current msg =
  input ~a:[ type_ "number"; value current; oninput msg ] []

(** A drop-down over any list of values. *)
let choose_from options ~selected ~label msg =
  let option i x =
    elt "option"
      ~a:[ value (string_of_int i); bool_prop "selected" (x = selected) ]
      [ text (label x) ]
  in
  elt "select"
    ~a:[ onchange_index (fun i -> msg (List.nth options i)) ]
    (List.mapi option options)

let banner kind message = div ~a:[ class_ ("banner-" ^ kind) ] [ text message ]

let error_banner model =
  match model.error with None -> empty | Some e -> banner "error" e

let alert message = banner "alert" message

(* Cards *)

let card ?on ?(dim = false) ?(selected = false) ?tag ?position (c : Card.t) =
  let suit_class =
    match c.suit with
    | Pink -> "pink"
    | Blue -> "blue"
    | Green -> "green"
    | Yellow -> "yellow"
    | Helicopter -> "helicopter"
  in
  let flag name on = if on then [ name ] else [] in
  let classes =
    [ "playing-card"; suit_class ]
    @ flag "playable" (Option.is_some on)
    @ flag "unplayable" dim @ flag "selected" selected
  in
  let click = match on with Some msg -> [ onclick (fun _ -> msg) ] | None -> [] in
  let optional f = function Some x -> f x | None -> empty in
  let corner where a b =
    div ~a:[ class_ ("card-corner-" ^ where) ] [ txt_span a; txt_span b ]
  in
  let number = string_of_int c.value in
  div
    ~key:(Text.card c)
    ~a:(class_ (String.concat " " classes) :: attr "title" (Text.card c) :: click)
    [
      optional (txt_span ~a:[ class_ "card-reminder-pill" ]) tag;
      optional
        (fun (p : Game.position) ->
          let where =
            match p with Top -> "top" | Middle -> "middle" | Bottom -> "bottom"
          in
          txt_span
            ~a:[ class_ ("sonar-marker " ^ where) ]
            (Text.position_marker p))
        position;
      corner "top" number (Text.suit_symbol c.suit);
      div ~a:[ class_ "card-watermark" ] [ text (Text.card_picture c) ];
      corner "bottom" (Text.suit c.suit) number;
    ]

let card_grid cards = div ~a:[ class_ "modal-card-grid" ] cards

(* Lobby *)

let lobby model ~busy =
  let enabled = not busy in
  fragment
    [
      error_banner model;
      grid 2
        [
          panel
            [
              heading 2 "1. Create a Room";
              field "Your Crew Name"
                (text_input model.name
                   ~a:[ attr "placeholder" "e.g., Tali"; int_attr "maxlength" 18 ]
                   (fun s -> Set_name s));
              subtitle
                "Then share its code with your crew: 1 friend to play with \
                 Ghost, or 2 friends.";
              row [ button ~enabled "primary" "Create Online Room" Create_room ];
              cond model.testing (fun () ->
                  row
                    [
                      button ~enabled ~small:true "ghost" "Test Alone"
                        (Play_locally { ghost = false });
                      button ~enabled ~small:true "ghost" "Test Alone with Ghost"
                        (Play_locally { ghost = true });
                    ]);
            ];
          panel
            [
              heading 2 "2. Join with Room Code";
              field "5-Character Room Code"
                (text_input model.code
                   ~a:
                     [
                       attr "placeholder" "e.g., CREW7";
                       int_attr "maxlength" 6;
                       style "textTransform" "uppercase";
                     ]
                   (fun s -> Set_code s));
              row [ button ~enabled "emerald" "Join Room" Join_room ];
            ];
        ];
    ]

(* Between rounds *)

(** Every place to choose from, with the fog size that was typed in. *)
let places form : Game.place list =
  let fog = Option.value (int_of_string_opt form.fog_size) ~default:6 in
  List.map (fun space -> Game.Space space) (Space.all ~fog) @ [ Special_stage ]

let same_kind (a : Game.place) (b : Game.place) =
  match (a, b) with Space (Fog _), Space (Fog _) -> true | _ -> a = b

let place_picker form msg =
  let tile place =
    let chosen = same_kind place form.settings.place in
    elt "button"
      ~a:
        [
          type_button;
          class_ (if chosen then "space-tile chosen" else "space-tile");
          onclick (fun _ -> msg place);
        ]
      [
        div ~a:[ class_ "space-picture" ] [ text (Text.place_picture place) ];
        text (Text.place_name place);
      ]
  in
  div ~a:[ class_ "space-tiles" ] (List.map tile (places form))

let seat_switcher session =
  let crew = (room session).crew in
  if session.place <> Local then empty
  else
    row
      (List.map
         (fun (p : Game.player) ->
           let kind = if p.id = session.viewer then "amber" else "ghost" in
           button ~small:true kind ("View: " ^ p.name) (View_as p.id))
         (List.filter (fun (p : Game.player) -> p.id <> Game.ghost_id) crew))

let roster session =
  let room = room session in
  let seat_card seat =
    let number = Seat.index seat + 1 in
    let contents =
      match List.nth_opt room.crew (Seat.index seat) with
      | Some player ->
          let you = if player.id = session.viewer then " (You)" else "" in
          [
            strong (Printf.sprintf "Seat %d: %s%s" number player.name you);
            subtitle
              (if player.id = Game.ghost_id then "Played by the scout"
               else "Ready");
          ]
      | None ->
          [
            div [ text (Printf.sprintf "Seat %d: Empty" number) ];
            subtitle
              (match session.place with
              | Online code ->
                  Printf.sprintf "Share code %s with a friend" code
              | Local -> "");
          ]
    in
    div ~a:[ class_ "seat-card" ] contents
  in
  panel [ heading 3 "Crew Roster"; grid 3 (List.map seat_card Seat.all) ]

(** What the typed number means, to check against the card. *)
let task_preview ~ghost ~name form =
  match task_of_form ~ghost form with
  | Written _ -> subtitle "The app can judge the task if you enter its number."
  | Numbered { number; takers } -> (
      match Task.find number with
      | None -> subtitle (Text.error No_such_task)
      | Some task ->
          let needed = takers_needed ~ghost task in
          let toggle seat =
            let chosen = List.mem seat takers in
            button ~small:true
              (if chosen then "amber" else "ghost")
              (name seat)
              (Edit_form (toggle_taker ~limit:needed seat))
          in
          div
            ~a:[ class_ "task-preview" ]
            [
              row
                [
                  strong (Printf.sprintf "Task %d" number);
                  badge ~kind:"amber" (Text.difficulty task.difficulty);
                ];
              div [ text (if ghost then task.text_with_ghost else task.text) ];
              cond (needed > 0) (fun () ->
                  fragment
                    [
                      subtitle (Text.pick_takers needed);
                      row (List.map toggle Seat.all);
                    ]);
            ])

(** Whether the cards can be dealt for this task. *)
let is_task_ready ~ghost form =
  match task_of_form ~ghost form with
  | Written _ -> true
  | Numbered { number; takers } -> (
      match Task.find number with
      | None -> false
      | Some task -> List.length takers = takers_needed ~ghost task)

let recent_results room =
  let latest, _ = Random_order.take 5 room.Game.results in
  cond (latest <> []) (fun () ->
      panel
        [
          heading 2 "📜 Latest Results";
          div (List.map (fun x -> div [ text (Text.past_round x) ]) latest);
        ])

(** Two people can add Ghost, and take it out again if a friend turns up. *)
let ghost_panel session =
  let room = room session in
  match (Game.ghost room, room.crew) with
  | Some _, _ ->
      panel
        [
          spread
            [
              subtitle Text.ghost_offer;
              button ~small:true "ghost" "Remove Ghost" (Act Remove_ghost);
            ];
        ]
  | None, [ one; two ] ->
      let add (p : Game.player) after =
        button ~small:true "amber" (Text.ghost_seat p.name)
          (Act (Add_ghost { after }))
      in
      panel
        [ subtitle Text.ghost_offer; row [ add one First; add two Second ] ]
  | None, _ -> empty

let setup session =
  let room = room session in
  let ghost = Option.is_some (Game.ghost room) in
  let form = session.form in
  let crew_size = List.length room.crew in
  let change edit =
    Edit_form (fun form -> { form with settings = edit form.settings })
  in
  let settings = settings_of_form ~ghost form in
  fragment
    [
      panel
        [
          spread
            [
              div
                [
                  (match session.place with
                  | Online code ->
                      elt "h2"
                        [
                          text "Room Code: ";
                          txt_span ~a:[ class_ "room-code" ] code;
                        ]
                  | Local -> heading 2 "Testing Alone");
                  subtitle (Printf.sprintf "%d / 3 Crew Members Ready" crew_size);
                  cond (crew_size < 2) (fun () ->
                      subtitle "You need 3 players, or 2 players and Ghost.");
                ];
              seat_switcher session;
            ];
        ];
      roster session;
      ghost_panel session;
      panel
        [
          heading 2 "🗺️ Where is the crew marker?";
          place_picker form (fun place -> change (fun settings -> { settings with place }));
          div
            ~a:[ class_ "space-rule" ]
            [
              strong (Text.place_name settings.place ^ ": ");
              text (Text.place_rule settings.place);
            ];
          (match settings.place with
          | Space (Fog _) ->
              field "Number on the fog space"
                (number_input form.fog_size (fun fog_size ->
                     Edit_form (fun form -> { form with fog_size })))
          | Space Dog_sled ->
              field "Who is steering?"
                (choose_from
                   (List.filter (fun s -> Game.ghost room <> Some s) Seat.all)
                   ~selected:settings.driver
                   ~label:(Game.name room) (fun driver ->
                     change (fun settings -> { settings with driver })))
          | Space _ | Special_stage -> empty);
        ];
      panel
        [
          heading 2 "🎯 What is the task?";
          text_input form.task
            ~a:
              [
                attr "placeholder"
                  "The number on the card, e.g. 41, or what the task says";
              ]
            (fun task -> Edit_form (fun form -> { form with task; takers = [] }));
          task_preview ~ghost ~name:(Game.name room) form;
          div
            ~a:[ class_ "house-rule" ]
            [
              button ~small:true
                (if settings.take_backs then "amber" else "ghost")
                (if settings.take_backs then "↩️ Take-Backs: On"
                 else "↩️ Take-Backs: Off")
                (change (fun s -> { s with take_backs = not s.take_backs }));
              subtitle Text.take_backs_rule;
            ];
          row
            [
              button "primary" "🃏 Deal Cards & Start Round"
                
                ~enabled:
                  (crew_size = 3
                  && Option.is_none session.saving
                  && is_task_ready ~ghost form)
                (Act_randomly (fun seed -> Deal { settings; seed }));
            ];
        ];
      recent_results room;
    ]

(* During a round *)

type table = {
  session : session;
  round : Game.round;
  settings : Game.settings;
  me : Seat.t;
  name : Seat.t -> string;
}

let is_chosen session c = Card.mem c session.picks

(** A row of cards, of which up to [limit] can be selected. *)
let pickable session ~limit cards =
  let show c =
    card ~on:(Pick { card = c; limit }) ~selected:(is_chosen session c) c
  in
  card_grid (List.map show cards)

let status_bar t =
  let round = t.round in
  let open_ modal = Open modal in
  panel
    [
      spread
        [
          div
            [
              row
                [
                  badge
                    (Text.place_picture t.settings.place
                    ^ " "
                    ^ Text.place_name t.settings.place);
                  badge ~kind:"amber"
                    (Printf.sprintf "Trick %d / %d" (Game.trick_number round)
                       (Game.total_tricks round));
                  cond t.settings.take_backs (fun () ->
                      badge "↩️ Take-Backs On");
                  (match t.settings.place with
                  | Space (Fog _) ->
                      badge
                        (Printf.sprintf "Draw Pile: %d cards"
                           (List.length round.draw_pile))
                  | Space _ | Special_stage -> empty);
                ];
              subtitle (Text.place_rule t.settings.place);
            ];
          row
            [
              seat_switcher t.session;
              button ~small:true "ghost" "👁️ Last Trick" (open_ Last_trick);
              button ~small:true "ghost" "End Round" (open_ End_round);
            ];
        ];
    ]

(** Hidden information comes out once it can't change anything. *)
let is_revealed t =
  Game.finished t.round || Game.is_decided t.settings t.round

(** What was settled before the first trick, as far as this player may know. *)
let task_details t =
  let round = t.round in
  let revealed = is_revealed t in
  let mine seat = List.mem seat (Game.plays_for round t.me) in
  let answer (_, seat, (q : Task.question), given) =
    match given with
    | Some given when mine seat || revealed || not q.secret ->
        let lock = if q.secret then "🤫 " else "" in
        Some (lock ^ t.name seat ^ ": " ^ Text.answer t.name given)
    | Some _ -> Some ("🤫 " ^ t.name seat ^ " has answered in secret.")
    | None -> None
  in
  let noted seat =
    let is_theirs (s, _) = Seat.equal s seat in
    match List.map snd (List.filter is_theirs round.noted) with
    | [] -> None
    | cards when mine seat || revealed ->
        Some (Text.noted ~name:(t.name seat) cards)
    | cards ->
        Some (Text.noted_hidden ~name:(t.name seat) (List.length cards))
  in
  let target =
    match round.target with
    | None -> None
    | Some _ when mine round.guide && not revealed -> Some Text.target_hidden
    | Some n -> Some (Text.target n)
  in
  let missing =
    match (round.hidden, round.guess) with
    | Some hidden, Some guess -> Some (Text.guessed ~hidden ~guess)
    | _ -> None
  in
  Option.to_list target
  @ List.filter_map noted Seat.all
  @ List.filter_map answer (Game.questions t.settings round)
  @ Option.to_list missing

let task_panel t =
  let takers = String.concat " and " (List.map t.name t.round.takers) in
  let title, description, badges =
    match (t.settings.task, Game.task t.settings) with
    | (Numbered _ as numbered), Some task ->
        ( Text.task numbered,
          (if Option.is_some t.round.ghost then task.text_with_ghost
           else task.text),
          [ badge ~kind:"amber" (Text.difficulty task.difficulty) ] )
    | written, _ -> ("Task", Text.task written, [])
  in
  let points =
    match Game.verdict t.settings t.round with
    | Some (Undecided { points = Some n }) -> badge (Text.points_so_far n)
    | Some (Undecided { points = None } | Succeeded _ | Failed) | None -> empty
  in
  panel ~kind:"task"
    [
      row
        (heading 3 ("🎯 " ^ title)
        :: badges
        @ [
            cond (takers <> "") (fun () -> badge ("Taken on by " ^ takers));
            points;
          ]);
      div ~a:[ class_ "objective" ] [ text description ];
      div (List.map subtitle (task_details t));
    ]

(** Cards written small, for going over a whole round. *)
let chip (c : Card.t) =
  txt_span
    ~a:[ class_ ("chip " ^ String.lowercase_ascii (Text.suit c.suit)) ]
    (Printf.sprintf "%s %d" (Text.suit_symbol c.suit) c.value)

(** Only after the last trick, and not while a card is still to be guessed,
    since that is a test of memory. *)
let all_tricks t =
  let round = t.round in
  let guessing = Option.is_some round.hidden && Option.is_none round.guess in
  cond (Game.finished round && not guessing) (fun () ->
      let won seat =
        let cards =
          List.filter (fun (x : Game.trick) -> Seat.equal x.winner seat) round.tricks
          |> List.concat_map Trick.cards |> Card.sort
        in
        div
          ~a:[ class_ "review" ]
          (strong
             (Printf.sprintf "%s: %s, %s" (t.name seat)
                (Text.count "trick" (Game.tricks_won round seat))
                (Text.count "card" (List.length cards)))
          :: List.map chip cards)
      in
      let trick i (x : Game.trick) =
        div
          ~a:[ class_ "review" ]
          (strong (Printf.sprintf "%d. %s won:" (i + 1) (t.name x.winner))
          :: List.concat_map
               (fun ({ seat; card = c } : Game.play) ->
                 [ txt_span (t.name seat); chip c ])
               x.plays)
      in
      panel
        [
          heading 3 "📜 Who Won What";
          div (List.map won Seat.all);
          heading 3 "Every Trick";
          div (List.mapi trick (List.rev round.tricks));
        ])

(** Record how the round went. Suggests a result, but the players decide. *)
let result_controls t =
  let verdict = Game.verdict t.settings t.round in
  let suggested =
    match (verdict, Game.task t.settings) with
    | Some (Succeeded { spaces }), _ -> spaces
    | _, Some { difficulty = Standard spaces; _ } -> spaces
    | _ -> 1
  in
  let typed =
    Option.value t.session.spaces ~default:(string_of_int suggested)
  in
  let saved = (room t.session).results in
  let record spaces = Act (Finish { result = List.length saved; spaces }) in
  let enabled = Option.is_none t.session.saving in
  let success_kind, failure_kind =
    match verdict with
    | Some (Succeeded _) -> ("primary", "ghost")
    | Some Failed -> ("ghost", "primary")
    | Some (Undecided _) | None -> ("ghost", "ghost")
  in
  fragment
    [
      subtitle Text.verdict_note;
      field "Spaces to move if you succeeded"
        (number_input typed (fun spaces -> Set_spaces spaces));
      row
        [
          (match int_of_string_opt typed with
          | Some n when n > 0 ->
              button ~enabled success_kind Text.succeeded (record n)
          | Some _ | None ->
              button ~enabled:false success_kind Text.succeeded Close);
          button ~enabled failure_kind Text.failed (record 0);
        ];
    ]

(** Comes up as soon as the task is decided, even with tricks left. *)
let result_panel t =
  let round = t.round in
  let over = Game.finished round in
  let guessing =
    over && Option.is_some round.hidden && Option.is_none round.guess
  in
  if Option.is_some t.session.held_trick then empty
  else if guessing then
    let guess =
      match t.session.picks with
      | [ c ] -> button "amber" "Confirm" (Act (Guess c))
      | _ -> button "amber" "Confirm" ~enabled:false Close
    in
    panel ~kind:"special-action"
      [ subtitle Text.guess; pickable t.session ~limit:1 Card.deck; guess ]
  else
    cond (over || is_revealed t) (fun () ->
        panel ~kind:"special-action"
          [
            heading 3 (Text.verdict (Game.verdict t.settings round));
            (match t.settings.place with
            | Space (Donkey | Cable_car | Ice | Cracked_ice) ->
                subtitle (Text.place_rule t.settings.place)
            | Space _ | Special_stage -> empty);
            result_controls t;
          ])

let removed_cards t =
  cond (t.round.removed <> []) (fun () ->
      panel
        [
          heading 3 "📦 Cards Returned to the Box";
          row (List.map (fun c -> card c) t.round.removed);
        ])

let communications t =
  let token i =
    let used = i >= Game.tokens_left t.round in
    txt_span
      ~a:[ class_ (if used then "token-dot red" else "token-dot green") ]
      (if used then "Used" else "Token")
  in
  let communicated ({ card = c; position } : Game.communication) =
    let details =
      match Game.whereabouts t.round c with
      | Some (Played_by seat) ->
          [
            div
              [
                strong (t.name seat);
                text (Printf.sprintf ": %s (Played)" (Text.card c));
              ];
          ]
      | Some (Held_by seat) ->
          [
            card ~position c;
            div [ strong (t.name seat); subtitle (Text.position_meaning position) ];
          ]
      | None -> []
    in
    div ~a:[ class_ "seat-card flex-row" ] details
  in
  panel
    [
      spread
        [
          div
            [
              heading 3 "📡 Communication Tokens & Communicated Cards";
              subtitle
                "Use a green token before a trick starts (never during a \
                 trick, never on Helicopters).";
            ];
          row (List.init (Game.tokens t.round) token);
        ];
      (match t.round.communications with
      | [] -> subtitle "No cards communicated yet this round."
      | list -> grid 3 (List.map communicated list));
    ]

let special_action t =
  let session = t.session in
  (* Clicks are ignored while the last one is being saved, so show that. *)
  let button ?(enabled = true) =
    button ~enabled:(enabled && Option.is_none session.saving)
  in
  let waiting = Game.waiting_for t.settings t.round in
  (* The scout answers for themselves first, and then for Ghost. *)
  let mine = Game.plays_for t.round t.me in
  let actor = List.find_opt (fun s -> List.mem s waiting) mine in
  let me = Option.value actor ~default:t.me in
  let for_ghost = Option.equal Seat.equal t.round.ghost actor in
  let for_ghost = for_ghost && Option.is_some actor in
  let action ?(about = Text.place_name t.settings.place) title contents =
    let about = if for_ghost then Text.for_ghost ^ ": " ^ about else about in
    panel ~kind:"special-action"
      (heading 3 about :: subtitle title :: contents)
  in
  let about = "🎯 Before the First Trick" in
  let swappable () =
    pickable session ~limit:1
      (Card.remove Card.guide (Seat.get t.round.hands me))
  in
  let waiting_for seats =
    subtitle (Text.waiting_for (List.map t.name seats))
  in
  let with_pick label action =
    match session.picks with
    | [ card ] -> button ~small:true "amber" label (Act (action card))
    | _ -> button ~small:true "amber" label ~enabled:false Close
  in
  match t.round.pending with
  | [] -> empty
  | _ when Option.is_some session.held_trick -> empty
  | Voting _ :: _ ->
      let vote kind label willing =
        button ~small:true kind label (Act (Vote { seat = me; willing }))
      in
      action ~about Text.vote
        [
          (if Option.is_none actor then waiting_for waiting
           else
             let yes, no =
               if for_ghost then (Text.ghost_yes, Text.ghost_no)
               else (Text.vote_yes, Text.vote_no)
             in
             row [ vote "amber" yes true; vote "ghost" no false ]);
        ]
  | Picking_taker volunteers :: _ ->
      if Option.is_some actor then
        let give taker =
          button ~small:true "amber"
            (Text.give_to (t.name taker))
            (Act (Pick_taker { seat = me; taker }))
        in
        action ~about Text.pick_volunteer [ row (List.map give volunteers) ]
      else action ~about (Text.waiting_for [ t.name t.round.guide ]) []
  | Questions :: _ -> (
      let open_ = Game.open_questions t.settings t.round in
      match List.find_opt (fun (_, s, _) -> Seat.equal s me) open_ with
      | None ->
          let seats = List.map (fun (_, seat, _) -> seat) open_ in
          action ~about (Text.waiting_for (List.map t.name seats)) []
      | Some (question, _, q) ->
          let option (a : Task.answer) =
            let selected = session.answer = Some a in
            match a with
            | Card_is c -> card ~on:(Select_answer a) ~selected c
            | Number_is _ | Color_is _ | Player_is _ ->
                elt "button"
                  ~a:
                    [
                      type_button;
                      class_ (if selected then "option selected" else "option");
                      onclick (fun _ -> Select_answer a);
                    ]
                  [ text (Text.answer t.name a) ]
          in
          let options = Game.possible_answers t.round me q.ask in
          action ~about (Text.ask q.ask)
            [
              cond q.secret (fun () -> subtitle Text.secret_question);
              card_grid (List.map option options);
              (match session.answer with
              | Some answer when List.mem answer options ->
                  button ~small:true "amber" "Confirm"
                    (Act (Answer { seat = me; question; answer }))
              | Some _ | None ->
                  button ~small:true "amber" "Confirm" ~enabled:false Close);
            ])
  | Scooter_swap { holder; offer = None } :: _ ->
      if Option.is_none actor then
        action (Text.scooter_waiting (t.name holder)) []
      else
        action Text.scooter_offer
          [
            swappable ();
            row
              (List.map
                 (fun target ->
                   with_pick
                     ("Swap with " ^ t.name target)
                     (fun card -> Offer_swap { seat = me; target; card }))
                 (Game.swap_targets t.round me));
          ]
  | Scooter_swap { holder; offer = Some (target, _) } :: _ ->
      if Option.is_none actor then
        action (Text.scooter_waiting (t.name target)) []
      else
        action
          (Text.scooter_return (t.name holder))
          [
            swappable ();
            with_pick "Confirm" (fun card -> Return_swap { seat = me; card });
          ]
  | Choosing { choice; _ } :: _ ->
      if Option.is_some actor then
        let wanted = Game.cards_to_choose choice in
        let cards = session.picks in
        action (Text.choice choice)
          [
            pickable session ~limit:wanted (Game.choosable t.round choice me);
            button ~small:true "amber" "Confirm"
              ~enabled:(List.length cards = wanted)
              (Act_randomly (fun seed -> Choose { seat = me; cards; seed }));
          ]
      else
        action (Text.choice choice)
          [ waiting_for waiting ]

(** On a dog sled, the driver may take over leading the next trick. *)
let dog_sled t =
  let between =
    t.round.table = []
    && t.round.pending = []
    && not (Game.finished t.round)
  in
  let driver = t.settings.driver in
  let usual = Game.usual_leader t.round in
  match t.settings.place with
  | Space Dog_sled when between ->
      let control =
        if not (Seat.equal driver t.me && not (Seat.equal usual driver)) then
          empty
        else
          let lead = Option.is_none t.round.steered in
          button ~small:true "amber"
            (if lead then "Lead This Trick"
             else "Let " ^ t.name usual ^ " Lead")
            (Act (Steer { seat = t.me; lead }))
      in
      panel ~kind:"special-action"
        [
          spread
            [
              subtitle
                ("🛷 "
                ^ Text.steering ~driver:(t.name driver)
                ^ " Before each trick, check whether they want to lead it.");
              control;
            ];
        ]
  | Space _ | Special_stage -> empty

let guide_mark t seat =
  if Game.guide t.settings t.round = Some seat then " 🧭 (Guide)"
  else if Game.scout t.round = Some seat then " 🔭 (Scout)"
  else ""

let opponents t =
  let opponent seat =
    let is_turn = Game.turn t.round = Some seat in
    let guide = guide_mark t seat in
    div
      ~a:[ class_ (if is_turn then "seat-card active-turn" else "seat-card") ]
      [
        spread
          [
            row
              [
                strong (t.name seat ^ guide);
                cond is_turn (fun () -> badge ~kind:"amber" "Turn");
              ];
            subtitle
              (Printf.sprintf "Cards: %d • Tricks Won: %d"
                 (List.length (Seat.get t.round.hands seat))
                 (Game.tricks_won t.round seat));
          ];
      ]
  in
  div
    ~a:[ class_ "grid-2 opponents" ]
    (List.map opponent
       (List.filter
          (fun s -> t.round.ghost <> Some s)
          [ Seat.left t.me; Seat.right t.me ]))

(** Both players see Ghost's face-up cards. The scout plays them. *)
let ghost_hand t =
  match t.round.ghost with
  | None -> empty
  | Some ghost ->
      let round = t.round in
      let mine = List.mem ghost (Game.plays_for round t.me) in
      let ready =
        mine
        && Option.is_none t.session.held_trick
        && Option.is_none t.session.saving
      in
      let my_turn = ready && Game.turn round = Some ghost in
      let legal = if ready then Game.legal_plays round ghost else [] in
      let show c =
        let covers = List.exists (fun (p : Game.pile) -> Card.equal p.top c) in
        let node =
          if Card.mem c legal then
            card ~on:(Act (Play { seat = ghost; card = c })) c
          else card ~dim:my_turn c
        in
        div
          ~a:[ class_ (if covers round.piles then "pile covering" else "pile") ]
          [ node ]
      in
      panel
        ~kind:(if my_turn then "ghost-hand my-turn" else "ghost-hand")
        [
          heading 3
            (Printf.sprintf "👻 Ghost%s • Tricks Won: %d"
               (if mine then " (You play these)" else "")
               (Game.tricks_won round ghost));
          subtitle (Text.ghost_hand ~face_down:(List.length round.piles));
          div ~a:[ class_ "piles" ]
            (List.map show (Seat.get round.hands ghost));
        ]

(** The card this player has just played, if they may still take it back, or
    the reason that they can't. *)
let take_back t =
  match Game.possible_take_back t.settings t.round with
  | Some ({ seat; card }, possible)
    when Seat.equal seat t.me && Option.is_none t.session.saving ->
      Some (card, possible)
  | Some _ | None -> None

let trick_cards t plays =
  div
    ~a:[ class_ "trick-arena" ]
    (List.map
       (fun ({ seat; card = c } : Game.play) ->
         div
           ~a:[ class_ "trick-slot" ]
           [ card c; div ~a:[ class_ "trick-slot-name" ] [ text (t.name seat) ] ])
       plays)

let center_trick t =
  let show title lead contents =
    panel [ spread [ heading 3 title; lead ]; contents ]
  in
  let waiting message =
    div ~a:[ class_ "trick-arena" ] [ subtitle message ]
  in
  match (t.session.held_trick, Game.turn t.round) with
  | Some trick, _ ->
      show (t.name trick.winner ^ " wins the trick!") empty
        (trick_cards t trick.plays)
  | None, None when Game.finished t.round ->
      show "Round Complete" empty (waiting "All tricks have been played.")
  | None, None ->
      show "Center Trick" empty (waiting "Waiting for the special action...")
  | None, Some turn ->
      let yours =
        if Seat.equal turn t.me then " (YOUR TURN)"
        else if List.mem turn (Game.plays_for t.round t.me) then
          " (YOU CHOOSE)"
        else ""
      in
      let title = "Turn: " ^ t.name turn ^ yours in
      (match t.round.table with
      | [] ->
          show title
            (badge "Any Suit May Lead")
            (waiting
               (Printf.sprintf "Waiting for %s to lead a card..." (t.name turn)))
      | lead :: _ as plays ->
          let suit = lead.card.suit in
          show title
            (badge
               (Printf.sprintf "Must Follow: %s %s" (Text.suit_symbol suit)
                  (Text.suit suit)))
            (trick_cards t plays))

let communicated_position t c =
  List.find_opt
    (fun (x : Game.communication) -> Card.equal x.card c)
    t.round.communications
  |> Option.map (fun (x : Game.communication) -> x.position)

let my_hand t =
  let round = t.round in
  let ready =
    Option.is_none t.session.held_trick && Option.is_none t.session.saving
  in
  let my_turn = ready && Game.turn round = Some t.me in
  let legal = if ready then Game.legal_plays round t.me else [] in
  let play ?tag c =
    let position = communicated_position t c in
    let tag =
      if Game.face_up round = Some c then Some "FACE UP"
      else tag
    in
    if Card.mem c legal then
      card ?tag ?position ~on:(Act (Play { seat = t.me; card = c })) c
    else card ?tag ?position ~dim:my_turn c
  in
  let between =
    round.table = [] && round.pending = []
    && not (Game.finished round)
  in
  let can_communicate = Game.may_communicate t.settings round t.me in
  let take_back = take_back t in
  let guide = guide_mark t t.me in
  panel
    ~kind:(if my_turn then "my-turn" else "")
    [
      spread
        [
          div
            [
              heading 3
                (Printf.sprintf "%s's Hand%s • Tricks Won: %d" (t.name t.me)
                   guide
                   (Game.tricks_won round t.me));
              subtitle
                (match (take_back, can_communicate) with
                | Some (c, Error why), _ -> Text.no_take_back c (Text.error why)
                | _, Error
                    (( Holding_bicycle | No_communication_here
                     | Task_forbids_communication ) as why) ->
                    Text.error why
                | _, (Ok () | Error _) ->
                    "Click a highlighted card to play it, or communicate \
                     before a trick begins.");
            ];
          row
            [
              (match take_back with
              | Some (c, Ok position) ->
                  button "amber" (Text.take_back c position)
                    (Act_randomly
                       (fun seed -> Take_back { seat = t.me; position; seed }))
              | Some (_, Error _) | None -> empty);
              button ~small:true "emerald" "📡 Communicate Card"
                ~enabled:(Result.is_ok can_communicate)
                (Open (Communicate None));
            ];
        ];
      (match Seat.get round.reserves t.me with
      | None -> empty
      | Some reserve ->
          div
            ~a:[ class_ "reserve" ]
            [
              subtitle "🪂 Paragliding Reserve (Played on Final Trick):";
              row
                [
                  play ~tag:"RESERVE" reserve;
                  button ~small:true "ghost" "Change" ~enabled:between
                    (Open Change_reserve);
                ];
            ]);
      div
        ~a:[ class_ "hand-fan" ]
        (List.map (fun c -> play c) (Seat.get round.hands t.me));
    ]

(* Modals *)

let modal_window model title contents =
  div
    ~a:[ class_ "modal-backdrop" ]
    [
      div
        ~a:[ class_ "modal-card" ]
        (heading 2 title :: error_banner model :: contents);
    ]

let cancel = button "ghost" "Cancel" Close

let modal model t =
  let hand = Seat.get t.round.hands t.me in
  let window = modal_window model in
  match t.session.modal with
  | None -> empty
  | Some (Communicate selected) ->
      let options c =
        if Game.is_communicated t.round c || Game.face_up t.round = Some c then []
        else Game.positions hand c
      in
      let show c =
        if options c = [] then card ~dim:true c
        else
          card
            ~on:(Open (Communicate (Some c)))
            ~selected:(Option.equal Card.equal selected (Some c))
            c
      in
      let say c position =
        button ~small:true "emerald"
          (Text.position_button position)
          (Act_randomly
             (fun seed -> Communicate { seat = t.me; card = c; position; seed }))
      in
      window "📡 Communicate a Color Card"
        [
          subtitle
            "Choose one color card (never a Helicopter). It must be your \
             highest, lowest, or only card of that suit. It stays \
             marked until it is played.";
          card_grid (List.map show hand);
          (match selected with
          | None -> empty
          | Some c -> row (List.map (say c) (options c)));
          cancel;
        ]
  | Some Change_reserve ->
      let show c =
        if Game.is_communicated t.round c then card ~dim:true c
        else card ~on:(Act (Change_reserve { seat = t.me; card = c })) c
      in
      window "🪂 Change Your Reserve Card"
        [
          subtitle "Choose the card to put face down instead.";
          card_grid (List.map show hand);
          cancel;
        ]
  | Some End_round ->
      window "End This Round"
        [
          subtitle (Text.verdict (Game.verdict t.settings t.round));
          result_controls t;
          row
            [
              button "ghost" "Throw Away Without Recording" (Act End_round);
              cancel;
            ];
        ]
  | Some Last_trick ->
      window "👁️ Last Won Trick"
        [
          subtitle "Only the most recently completed trick may be inspected.";
          (match t.round.tricks with
          | [] ->
              div
                ~a:[ class_ "trick-arena" ]
                [ subtitle "No trick has been completed yet." ]
          | trick :: _ ->
              fragment
                [
                  trick_cards t trick.plays;
                  subtitle ("Won by " ^ t.name trick.winner);
                ]);
          button "ghost" "Close" Close;
        ]

let game model session round =
  let room = room session in
  let t =
    {
      session;
      round;
      settings = room.settings;
      me = viewer_seat session;
      name = Game.name room;
    }
  in
  fragment
    [
      cond (Option.is_none session.modal) (fun () -> error_banner model);
      (match round.event with
      | Some event -> alert (Text.event t.name event)
      | None -> empty);
      (match Game.machete_trick room.settings round with
      | Some trick -> alert (Text.machetes_failed trick)
      | None -> empty);
      cond (Game.finished round) (fun () ->
          alert (Text.round_complete (Game.total_tricks round)));
      status_bar t;
      result_panel t;
      task_panel t;
      removed_cards t;
      communications t;
      special_action t;
      dog_sled t;
      opponents t;
      center_trick t;
      ghost_hand t;
      my_hand t;
      all_tricks t;
      modal model t;
    ]

(* The page *)

let header model =
  let status =
    match model.screen with
    | Lobby _ -> empty
    | In_room { place = Local; _ } -> badge "● Testing Alone"
    | In_room { connected = true; _ } -> badge "● Online"
    | In_room { connected = false; _ } -> badge ~kind:"amber" "● Reconnecting..."
  in
  let leave =
    match model.screen with
    | Lobby _ -> empty
    | In_room _ -> button ~small:true "ghost" "Leave Room" Leave
  in
  panel
    [
      spread
        [
          div [ heading 1 Text.title; subtitle Text.subtitle ];
          row [ status; leave ];
        ];
    ]

let view model =
  div
    ~a:[ class_ "container" ]
    [
      header model;
      (match model.screen with
      | Lobby { busy } -> lobby model ~busy
      | In_room session -> (
          match (room session).round with
          | None -> fragment [ error_banner model; setup session ]
          | Some round -> game model session round));
    ]

let app ?testing player_id =
  Vdom.app ~init:(init ?testing player_id) ~update ~view ()
