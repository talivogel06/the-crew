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

(** For screen readers, where the page uses a drawing. *)
let unseen s = txt_span ~a:[ class_ "unseen" ] s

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
  let symbol (symbol : Card.symbol) =
    let picture =
      match symbol with
      | Scooter -> "scooter"
      | Skis -> "skis"
      | Bicycle -> "bicycle"
      | Machete -> "machete"
    in
    div ~a:[ class_ ("card-symbol " ^ picture) ] []
  in
  let token (p : Game.position) =
    let where =
      match p with Top -> "top" | Middle -> "middle" | Bottom -> "bottom"
    in
    elt "span"
      ~a:[ class_ ("card-token " ^ where); attr "title" (Text.position_meaning p) ]
      [ unseen (Text.position_meaning p) ]
  in
  div
    ~key:(Text.card c)
    ~a:(class_ (String.concat " " classes) :: attr "title" (Text.card c) :: click)
    [
      txt_span ~a:[ class_ "card-number" ] (string_of_int c.value);
      optional symbol (Card.symbol c);
      optional (txt_span ~a:[ class_ "card-tag" ]) tag;
      optional token position;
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
              row [ button ~enabled "primary" "Join Room" Join_room ];
            ];
        ];
    ]

(* Between rounds *)

(** Every place to choose from, with the fog size that was typed in. *)
let places room form : Game.place list =
  let fog = Option.value (int_of_string_opt form.fog_size) ~default:6 in
  let special =
    match form.settings.place with
    | Special_stage _ as place -> place
    | Space _ -> Game.stage_place room 5
  in
  List.map (fun space -> Game.Space space) (Space.all ~fog) @ [ special ]

let same_kind (a : Game.place) (b : Game.place) =
  match (a, b) with
  | Space (Fog _), Space (Fog _) | Special_stage _, Special_stage _ -> true
  | _ -> a = b

let place_picker room form msg =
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
        text
          (match place with
          | Space _ -> Text.place_name place
          | Special_stage _ -> "Special Stage");
      ]
  in
  div ~a:[ class_ "space-tiles" ] (List.map tile (places room form))

(** Which special stage, and which of its tasks. The next one is suggested. *)
let stage_picker room ~list ~stage:number ~task msg =
  let tile (stage : Stage.t) =
    let chosen = stage.number = number in
    elt "button"
      ~a:
        [
          type_button;
          class_ (if chosen then "space-tile chosen" else "space-tile");
          onclick (fun _ -> msg (Game.stage_place room stage.number));
        ]
      [ text (Text.stage stage) ]
  in
  let tasks (stage : Stage.t) (standing : Stage.standing) =
    let count = List.length stage.tasks in
    let choice i outcome =
      let title =
        match Stage.challenge stage i with Some c -> c.title | None -> ""
      in
      let title =
        if i < count then Printf.sprintf "%d. %s" (i + 1) title
        else "Bonus: " ^ title
      in
      let allowed = if i < count then stage.attempts else 3 in
      div
        ~a:[ class_ "stage-task" ]
        [
          button ~small:true
            (if i = task then "amber" else "ghost")
            title
            (msg (Special_stage { stage = number; task = i }));
          subtitle (Text.outcome ~allowed outcome);
        ]
    in
    fragment
      [
        div (List.mapi choice standing.outcomes);
        (match Stage.challenge stage task with
        | Some challenge ->
            div ~a:[ class_ "task-preview" ] [ text challenge.text ]
        | None -> empty);
        (match standing.score with
        | None -> empty
        | Some score ->
            div
              ~a:[ class_ "stage-score" ]
              [
                text (Text.stage_score score);
                cond
                  (Option.is_some stage.bonus && Option.is_some standing.next)
                  (fun () -> text (" " ^ Text.bonus_left));
              ]);
      ]
  in
  fragment
    [
      cond list (fun () ->
          div ~a:[ class_ "space-tiles stages" ] (List.map tile Stage.all));
      (match (Stage.find number, Game.standing room number) with
      | Some stage, Some standing -> tasks stage standing
      | _ -> empty);
    ]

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
  let ids = List.map (fun (p : Game.player) -> p.id) room.crew in
  (* Each button trades places with the next person, and the last seat's with
     the first. *)
  let swap i (player : Game.player) =
    let count = List.length room.crew in
    let next = (i + 1) mod count in
    let other = List.nth room.crew next in
    let order =
      List.map
        (fun id ->
          if id = player.id then other.id
          else if id = other.id then player.id
          else id)
        ids
    in
    cond (count = 3 || i + 1 < count) (fun () ->
        button ~small:true "ghost"
          (Text.swap_with other.name)
          ~enabled:(Option.is_none session.saving)
          (Act (Arrange order)))
  in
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
            swap (Seat.index seat) player;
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
  panel
    [
      heading 3 "Crew Roster";
      subtitle (Text.play_order (List.map (fun (p : Game.player) -> p.name) room.crew));
      grid 3 (List.map seat_card Seat.all);
    ]

let is_space : Game.place -> bool = function
  | Space _ -> true
  | Special_stage _ -> false

(** What the task says, and who takes it on if that comes before dealing. *)
let task_preview room form =
  let ghost = Option.is_some (Game.ghost room) in
  let name = Game.name room in
  match task_of_form room form with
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
let is_task_ready room form =
  let ghost = Option.is_some (Game.ghost room) in
  match task_of_form room form with
  | Written _ -> form.typing || not (is_space (place_of_form room form))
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

(** The top of each pile, face down. *)
let task_piles session (t : Task_piles.t) =
  let button ?(enabled = true) =
    button ~small:true ~enabled:(enabled && Option.is_none session.saving)
  in
  let top (pile : Task_piles.pile) =
    Option.map Task_piles.back (List.nth_opt pile.cards 0)
  in
  let easiest =
    List.filter_map (fun p -> Option.map Task_piles.rated (top p)) t.piles
    |> List.fold_left min max_int
  in
  let on_foot = place_of_form (room session) session.form = Space On_foot in
  let pile (p : Task_piles.pile) =
    match p.cards with
    | [] -> empty
    | number :: _ ->
        let back = Task_piles.back number in
        let symbol, label = Text.task_back back in
        let too_hard = on_foot && Task_piles.rated back > easiest in
        div
          ~a:[ class_ "task-pile" ]
          [
            div
              ~a:[ class_ (if too_hard then "task-back dim" else "task-back") ]
              [ div ~a:[ class_ "task-symbol" ] [ text symbol ]; text label ];
            button "amber" Text.turn_over_task ~enabled:(not too_hard)
              (Act_randomly (fun seed -> Draw_task { number; seed }));
            (if p.discarded then subtitle Text.already_discarded
             else if back = Random_back then subtitle Text.no_random_discards
             else
               button "ghost" Text.discard_task
                 ~enabled:(Task_piles.may_discard p)
                 (Act (Discard_task number)));
          ]
  in
  let count = List.length t.piles in
  let by_hand = session.form.by_hand in
  let change piles =
    button "ghost"
      (if piles = count then "New Stage" else Text.pile_count piles)
      (Act_randomly (fun seed -> New_stage { piles; seed }))
  in
  fragment
    [
      subtitle (if on_foot then Text.easier_one else Text.piles_note);
      div ~a:[ class_ "task-piles" ] (List.map pile t.piles);
      (* Following the logbook, this happens by itself. *)
      cond by_hand (fun () ->
          elt "details"
            ~a:[ class_ "new-stage" ]
            [
              elt "summary" [ text Text.new_stage ];
              subtitle Text.new_stage_note;
              row
                (List.map change
                   (count :: List.filter (( <> ) count) [ 1; 2; 3 ]));
            ]);
    ]

(** From the piles, or typed in by a crew that uses the real cards. *)
let choose_task session =
  let room = room session in
  let form = session.form in
  let small ?(kind = "ghost") label msg =
    button ~small:true kind label msg
      ~enabled:(Option.is_none session.saving)
  in
  let switch typing label =
    small ~kind:"quiet" label (Edit_form (fun form -> { form with typing }))
  in
  if form.typing then
    fragment
      [
        text_input form.task
          ~a:
            [
              attr "placeholder"
                "The number on the card, e.g. 41, or what the task says";
            ]
          (fun task ->
            Edit_form (fun form -> { form with task; takers = [] }));
        task_preview room form;
        row [ switch false Text.draw_instead ];
      ]
  else
    let type_instead = switch true Text.type_instead in
    match room.task_piles with
    | None ->
        let shuffle kind label easy_first =
          small ~kind label
            (Act_randomly (fun seed -> Shuffle_tasks { easy_first; seed }))
        in
        fragment
          [
            subtitle Text.shuffle_note;
            row
              [
                shuffle "amber" Text.shuffle_all false;
                shuffle "ghost" Text.shuffle_easy_first true;
                type_instead;
              ];
          ]
    | Some { drawn = Some { number; _ }; _ } ->
        fragment
          [
            task_preview room form;
            row
              [ small Text.put_back_task (Act (Put_back_task number)); type_instead ];
          ]
    | Some piles -> fragment [ task_piles session piles; row [ type_instead ] ]

(** The stage's path as printed in the logbook, with both markers. *)
let stage_map (stage : Logbook.t) (journey : Journey.t) =
  let plane_x, plane_y = stage.plane in
  let points (route : Logbook.route) =
    List.map (fun (s : Logbook.space) -> (s.x, s.y)) route.spaces
    @ [ stage.plane ]
  in
  let everywhere = List.concat_map points stage.routes in
  let least f = List.fold_left (fun n p -> min n (f p)) max_int everywhere in
  let most f = List.fold_left (fun n p -> max n (f p)) min_int everywhere in
  let margin = 85 in
  let left = least fst - margin and top = least snd - margin in
  let width = most fst + margin - left and height = most snd + margin - top in
  let at = attr and num name n = attr name (string_of_int n) in
  let shape name a = svg_elt name ~a [] in
  let label ?(a = []) name x y s =
    svg_elt "text" ~a:([ at "class" name; num "x" x; num "y" y ] @ a) [ text s ]
  in
  (* Two strokes across the middle of the path. *)
  let delay (x, y) (x', y') =
    let dx = float (x' - x) and dy = float (y' - y) in
    let length = Float.hypot dx dy in
    let ux = dx /. length and uy = dy /. length in
    let stroke offset =
      let cx = (float (x + x') /. 2.) +. (ux *. offset) in
      let cy = (float (y + y') /. 2.) +. (uy *. offset) in
      let coordinate name v = at name (Printf.sprintf "%.1f" v) in
      shape "line"
        [
          at "class" "delay";
          coordinate "x1" (cx -. (uy *. 26.)); coordinate "y1" (cy +. (ux *. 26.));
          coordinate "x2" (cx +. (uy *. 26.)); coordinate "y2" (cy -. (ux *. 26.));
        ]
    in
    [ stroke (-8.); stroke 8. ]
  in
  let space (s : Logbook.space) =
    svg_elt "g"
      [
        svg_elt "title" [ text (Text.space_name s.kind) ];
        shape "circle"
          [ at "class" "stop"; num "cx" s.x; num "cy" s.y; at "r" "48" ];
        label "picture" s.x (s.y + 18) (Text.space_picture s.kind);
        (match s.kind with
        | Fog n ->
            svg_elt "g"
              [
                shape "circle"
                  [
                    at "class" "fog"; num "cx" (s.x - 36); num "cy" (s.y - 36);
                    at "r" "21";
                  ];
                label "fog-size" (s.x - 36) (s.y - 25) (string_of_int n);
              ]
        | _ -> empty);
      ]
  in
  let route i (r : Logbook.route) =
    let points = points r in
    let line =
      List.map (fun (x, y) -> Printf.sprintf "%d,%d" x y) points
      |> String.concat " "
    in
    let delays =
      List.mapi
        (fun i (s : Logbook.space) ->
          if s.delay then delay (s.x, s.y) (List.nth points (i + 1)) else [])
        r.spaces
      |> List.concat
    in
    svg_elt "g"
      ~a:[ at "class" (if i = journey.route then "route" else "route other") ]
      ((shape "polyline" [ at "points" line ] :: delays)
      @ List.map space r.spaces)
  in
  let others, taken =
    List.mapi (fun i r -> (i, route i r)) stage.routes
    |> List.partition (fun (i, _) -> i <> journey.route)
  in
  let on i place =
    match List.nth_opt (List.nth stage.routes i).spaces place with
    | Some s -> (s.x, s.y)
    | None -> stage.plane
  in
  let marker name picture (x, y) =
    svg_elt "g"
      ~a:
        [
          at "class" ("marker-on-map " ^ name);
          at "transform" (Printf.sprintf "translate(%d %d)" x y);
        ]
      (shape "circle" [ at "r" "25" ] :: picture)
  in
  let crew = on journey.route journey.at in
  let time =
    let length = List.length (List.nth stage.routes stage.time_route).spaces in
    on stage.time_route (length - journey.time_left)
  in
  svg_elt "svg"
    ~a:
      [
        at "class" "stage-map";
        at "viewBox" (Printf.sprintf "%d %d %d %d" left top width height);
        at "role" "img"; at "aria-label" "The path of this stage";
      ]
    (List.map snd others @ List.map snd taken
    @ [
        shape "circle"
          [ at "class" "plane"; num "cx" plane_x; num "cy" plane_y; at "r" "56" ];
        label "picture" plane_x (plane_y + 18) "✈️";
        shape "circle"
          [ at "class" "here"; num "cx" (fst crew); num "cy" (snd crew); at "r" "55" ];
        marker "crew"
          [
            svg_elt "path"
              ~a:[ at "transform" "translate(-17 -17) scale(0.34)"; at "d" Text.meeple ]
              [];
          ]
          (fst crew + 38, snd crew + 34);
        marker "time" [ label "picture" 0 10 "⏳" ] (fst time - 38, snd time + 34);
      ])

(** All 25, to start any of them. *)
let stage_list session =
  let journey = (room session).journey in
  let tile i =
    let number = i + 1 in
    let name =
      match (Logbook.find number, Stage.find number) with
      | Some stage, _ -> stage.destination
      | None, Some stage -> "⭐ " ^ stage.name
      | None, None -> ""
    in
    let score =
      Option.bind journey (fun (j : Journey.t) -> List.assoc_opt number j.scores)
    in
    let current =
      match journey with Some j -> j.stage = number | None -> false
    in
    elt "button"
      ~a:
        [
          type_button;
          class_ (if current then "space-tile chosen" else "space-tile");
          disabled (Option.is_some session.saving);
          onclick (fun _ ->
              Act_randomly
                (fun seed -> Start_stage { stage = number; route = 0; seed }));
        ]
      [
        strong (string_of_int number ^ ". ");
        text name;
        (match score with
        | Some n -> subtitle (Text.score n)
        | None -> empty);
      ]
  in
  let totals =
    match journey with
    | Some ({ scores = _ :: _; _ } as j) ->
        div
          ~a:[ class_ "stage-score" ]
          [
            div [ text (Text.total_score (Journey.total j)) ];
            (match Journey.final_total j with
            | Some n -> div [ text (Text.final_score n) ]
            | None -> empty);
          ]
    | Some _ | None -> empty
  in
  fragment
    [
      div
        ~a:[ class_ "space-tiles stages" ]
        (List.init Logbook.last_stage tile);
      totals;
    ]

let next_stage_button session (journey : Journey.t) =
  let stage = journey.stage + 1 in
  cond (stage <= Logbook.last_stage) (fun () ->
      button "primary" (Text.next_stage stage)
        ~enabled:(Option.is_none session.saving)
        (Act_randomly (fun seed -> Start_stage { stage; route = 0; seed })))

(** The map of a normal stage, and what can be changed on it. *)
let normal_stage session (stage : Logbook.t) (journey : Journey.t) =
  let small ?(kind = "ghost") ?(enabled = true) label msg =
    button ~small:true kind label msg
      ~enabled:(enabled && Option.is_none session.saving)
  in
  let length = List.length (List.nth stage.routes journey.route).spaces in
  let routes =
    List.mapi (fun i (r : Logbook.route) -> (i, r.name)) stage.routes
    |> List.filter (fun (i, _) -> Journey.may_take journey i)
  in
  let place at time_left = Act (Place_markers { at; time_left }) in
  let rounds = Logbook.rounds stage in
  fragment
    [
      stage_map stage journey;
      (if Journey.arrived journey then
         fragment
           [
             div
               ~a:[ class_ "stage-score" ]
               [
                 text
                   (Text.arrival stage
                      (Option.value ~default:0
                         (List.assoc_opt stage.number journey.scores)));
               ];
             row [ next_stage_button session journey ];
           ]
       else div [ text (Text.markers journey ~spaces_left:(length - journey.at)) ]);
      cond
        (List.length routes > 1 && not (Journey.arrived journey))
        (fun () ->
          fragment
            [
              row
                (strong Text.choose_route
                :: List.map
                     (fun (route, name) ->
                       small
                         ~kind:(if route = journey.route then "amber" else "ghost")
                         name
                         (Act_randomly (fun seed -> Change_route { route; seed })))
                     routes);
              subtitle (Text.route_note stage);
            ]);
      elt "details"
        ~a:[ class_ "new-stage" ]
        [
          elt "summary" [ text Text.fix_markers ];
          row
            [
              text "Crew:";
              small "← Back" ~enabled:(journey.at > 0)
                (place (journey.at - 1) journey.time_left);
              small "Forward →" ~enabled:(journey.at < length)
                (place (journey.at + 1) journey.time_left);
            ];
          row
            [
              text "Time:";
              small "← Back" ~enabled:(journey.time_left < rounds)
                (place journey.at (journey.time_left + 1));
              small "Forward →" ~enabled:(journey.time_left > 0)
                (place journey.at (journey.time_left - 1));
            ];
        ];
    ]

(** From the logbook in the app, or picked by a crew that uses a real one. *)
let choose_place session set_place =
  let room = room session in
  let form = session.form in
  let switch label edit = button ~small:true "quiet" label (Edit_form edit) in
  let by_hand by_hand label =
    switch label (fun form -> { form with by_hand; choosing = false })
  in
  if form.by_hand then
    fragment
      [
        heading 2 "🗺️ Where is the crew marker?";
        place_picker room form set_place;
        row [ by_hand false Text.follow_logbook ];
      ]
  else
    match room.journey with
    | Some journey when not form.choosing ->
        fragment
          [
            heading 2 ("🗺️ " ^ Text.stage_title journey.stage);
            (match Logbook.find journey.stage with
            | Some stage -> normal_stage session stage journey
            | None ->
                cond (List.mem_assoc journey.stage journey.scores) (fun () ->
                    row [ next_stage_button session journey ]));
            row
              [
                switch Text.change_stage (fun form ->
                    { form with choosing = true });
                by_hand true Text.pick_by_hand;
              ];
          ]
    | _ ->
        fragment
          [
            heading 2 ("🗺️ " ^ Text.which_stage);
            stage_list session;
            row [ by_hand true Text.pick_by_hand ];
          ]

let setup session =
  let room = room session in
  let form = session.form in
  let crew_size = List.length room.crew in
  let change edit =
    Edit_form (fun form -> { form with settings = edit form.settings })
  in
  let set_place place = change (fun settings -> { settings with place }) in
  let settings = settings_of_form room form in
  (* There is a space to play on, and nobody is choosing another stage. *)
  let ready =
    form.by_hand
    || (Option.is_some (Game.next_place room) && not form.choosing)
  in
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
          choose_place session set_place;
          cond ready (fun () ->
              div
                ~a:[ class_ "space-rule" ]
                [
                  strong (Text.place_name settings.place ^ ": ");
                  text (Text.place_rule settings.place);
                ]);
          (match settings.place with
          | _ when not ready -> empty
          | Space (Fog _) when form.by_hand ->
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
          | Special_stage { stage; task } ->
              stage_picker room ~list:form.by_hand ~stage ~task set_place
          | Space _ -> empty);
        ];
      panel
        [
          cond (ready && is_space settings.place) (fun () ->
              fragment [ heading 2 "🎯 What is the task?"; choose_task session ]);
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
                  && ready && is_task_ready room form)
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

(** What was settled before the first trick, as far as this player may know. *)
let task_details t =
  let round = t.round in
  (* Not as soon as the app thinks the task is decided. It could be wrong, or
     the crew may want to play on. *)
  let revealed = Game.finished round in
  let mine seat = List.mem seat (Game.plays_for round t.me) in
  let answer (_, seat, (q : Task.question), given) =
    match given with
    | Some given when mine seat || revealed || not q.secret ->
        let hidden = if q.secret && not revealed then " (secret)" else "" in
        Some (t.name seat ^ ": " ^ Text.answer t.name given ^ hidden)
    | Some _ -> Some (t.name seat ^ " has answered in secret.")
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

(** Which attempt this is. *)
let stage_notes t =
  match (t.settings.place, Game.challenge t.settings) with
  | Special_stage { stage; task }, Some (found, _) ->
      let outcome =
        Option.bind (Game.standing (room t.session) stage)
          (fun (standing : Stage.standing) -> List.nth_opt standing.outcomes task)
      in
      let allowed =
        if task < List.length found.tasks then found.attempts else 3
      in
      let attempt =
        match outcome with
        | Some (Open _ as outcome) -> Text.outcome ~allowed outcome
        | Some (Done_in _ | Given_up) | None -> Text.outcome ~allowed (Open 0)
      in
      let deal =
        if found.deals > 1 then
          [ Printf.sprintf "Deal %d of %d" t.round.dealt found.deals ]
        else []
      in
      attempt :: deal
  | _ -> []

(** One slim bar, with the rules and everything else a tap away. *)
let top_bar t =
  let round = t.round in
  let takers = String.concat " and " (List.map t.name round.takers) in
  let number, description, worth =
    match (t.settings.task, Game.task t.settings) with
    | _ when Option.is_some (Game.challenge t.settings) ->
        ( (match t.settings.place with
          | Special_stage { task; _ } ->
              txt_span ~a:[ class_ "task-number" ] (string_of_int (task + 1))
          | Space _ -> empty),
          (match Game.challenge t.settings with
          | Some (_, challenge) -> challenge.text
          | None -> ""),
          None )
    | Numbered { number; _ }, Some task ->
        ( txt_span ~a:[ class_ "task-number" ] (string_of_int number),
          (if Option.is_some round.ghost then task.text_with_ghost
           else task.text),
          Some ("Worth " ^ Text.difficulty task.difficulty ^ ".") )
    | written, _ -> (empty, Text.task written, None)
  in
  let points =
    match Game.verdict t.settings round with
    | Some (Undecided { points = Some n }) -> badge (Text.points_so_far n)
    | Some (Undecided { points = None } | Succeeded _ | Failed) | None -> empty
  in
  let notes =
    (if takers = "" then [] else [ "Taken on by " ^ takers ^ "." ])
    @ stage_notes t @ task_details t
  in
  let place = Text.place_name t.settings.place in
  let line s = div [ text s ] in
  div
    ~a:[ class_ "top-bar" ]
    [
      div ~a:[ class_ "bar-place" ] [ text place ];
      elt "details"
        ~a:[ class_ "bar-task" ]
        [
          elt "summary"
            [
              number;
              div
                [
                  div ~a:[ class_ "objective" ] [ text description ];
                  cond (notes <> []) (fun () ->
                      div ~a:[ class_ "notes" ] (List.map line notes));
                ];
              points;
            ];
          div
            ~a:[ class_ "bar-more" ]
            [
              div [ strong (place ^ ": "); text (Text.place_rule t.settings.place) ];
              (match worth with
              | Some worth -> div [ strong "Task: "; text worth ]
              | None -> empty);
              cond t.settings.take_backs (fun () ->
                  div [ strong "Take-backs: "; text Text.take_backs_on ]);
            ];
        ];
      div
        ~a:[ class_ "bar-trick" ]
        [
          div
            [
              div
                ~a:[ class_ "trick-count" ]
                [
                  text
                    (Printf.sprintf "Trick %d of %d" (Game.trick_number round)
                       (Game.total_tricks round));
                ];
              (match t.settings.place with
              | Space (Fog _) ->
                  line
                    (Printf.sprintf "%s to draw"
                       (Text.count "card" (List.length round.draw_pile)))
              | Space _ | Special_stage _ -> empty);
            ];
          button ~small:true "quiet" "Last Trick" (Open Last_trick);
        ];
      elt "details"
        ~a:[ class_ "bar-menu" ]
        [
          elt "summary" [ text "Menu" ];
          div
            ~a:[ class_ "bar-more" ]
            [
              (match t.session.place with
              | Online code ->
                  div [ text "Room "; txt_span ~a:[ class_ "room-code" ] code ]
              | Local -> seat_switcher t.session);
              button ~small:true "ghost" "End Round" (Open End_round);
              button ~small:true "ghost" "Leave Room" Leave;
            ];
        ];
      (if t.session.connected then empty
       else badge ~kind:"amber" "Reconnecting...");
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
          heading 3 "Who Won What";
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
  let counts_spaces = is_space t.settings.place in
  let typed = if counts_spaces then typed else "1" in
  fragment
    [
      subtitle Text.verdict_note;
      cond counts_spaces (fun () ->
          field "Spaces to move if you succeeded"
            (number_input typed (fun spaces -> Set_spaces spaces)));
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

(** Nothing is left to play or to choose in this attempt. *)
let is_over t =
  Game.finished t.round && t.round.pending = []
  && not (Game.may_deal_again t.settings t.round)

let deal_again t =
  button "primary" Text.deal_again
    ~enabled:(Option.is_none t.session.saving)
    (Act_randomly (fun seed -> Deal_again { seed }))

(** Comes up as soon as the task is decided, even with tricks left, unless the
    crew would rather wait. *)
let result_panel t =
  let round = t.round in
  let over = is_over t in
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
    let decided = Game.is_decided t.settings round && not round.keep_playing in
    let dealing = Game.finished round && Game.may_deal_again t.settings round in
    if dealing then
      panel ~kind:"special-action"
        [ subtitle Text.deal_again_note; deal_again t ]
    else
      cond (over || decided) (fun () ->
          panel ~kind:"special-action"
            [
              heading 3 (Text.verdict (Game.verdict t.settings round));
              (match t.settings.place with
              | Space (Donkey | Cable_car | Ice | Cracked_ice) ->
                  subtitle (Text.place_rule t.settings.place)
              | Space _ | Special_stage _ -> empty);
              result_controls t;
              cond (not over) (fun () ->
                  div
                    ~a:[ class_ "keep-playing" ]
                    [
                      button "ghost" Text.keep_playing (Act Keep_playing)
                        ~enabled:(Option.is_none t.session.saving);
                      subtitle Text.keep_playing_note;
                    ]);
            ])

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
  let about = "Before the First Trick" in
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
  | Picking_leader :: _ ->
      let lead seat =
        button ~small:true "amber"
          (Text.lead_with (t.name seat))
          (Act (Pick_leader seat))
      in
      action ~about:Text.who_leads Text.talk_it_over
        [ row (List.map lead Seat.all) ]
  | Deciding :: _ -> empty (* See [stage_question]. *)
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
  | Space _ | Special_stage _ -> empty

(** Who this is, with the tricks they have won. *)
let plaque t seat =
  let round = t.round in
  let mark picture label =
    elt "span"
      ~a:[ class_ ("mark " ^ picture); attr "title" label ]
      [ unseen (" (" ^ label ^ ")") ]
  in
  let piece =
    if round.ghost = Some seat then "ghost-piece"
    else Printf.sprintf "meeple seat-%d" (Seat.index seat + 1)
  in
  div
    ~a:[ class_ "plaque" ]
    [
      (if Game.guide t.settings round = Some seat then mark "guide" "Guide"
       else if Game.scout round = Some seat then mark "scout" "Scout"
       else empty);
      div ~a:[ class_ ("piece " ^ piece) ] [];
      div
        [
          div ~a:[ class_ "plaque-name" ] [ text (t.name seat) ];
          div
            ~a:[ class_ "plaque-tricks" ]
            [ text (Text.count "trick" (Game.tricks_won round seat)) ];
        ];
    ]

let turn_class t seat =
  if Option.is_none t.session.held_trick && Game.turn t.round = Some seat then
    " active-turn"
  else ""

(** Another player, with the cards they have communicated in front of them. *)
let opponent t side seat =
  let told ({ card = c; position } : Game.communication) =
    match Game.whereabouts t.round c with
    | Some (Held_by holder) when Seat.equal holder seat ->
        Some (card ~position c)
    | Some (Held_by _ | Played_by _) | None -> None
  in
  div
    ~key:(Text.key "seat" seat)
    ~a:[ class_ ("seat " ^ side ^ turn_class t seat) ]
    [
      plaque t seat;
      div
        ~a:[ class_ "told" ]
        (List.filter_map told t.round.communications);
    ]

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
          ~key:("pile " ^ Text.card c)
          ~a:[ class_ (if covers round.piles then "pile covering" else "pile") ]
          [ node ]
      in
      div
        ~a:
          [
            class_ ("ghost-hand" ^ turn_class t ghost);
            attr "title" (Text.ghost_hand ~face_down:(List.length round.piles));
          ]
        [
          plaque t ghost;
          div ~a:[ class_ "piles" ] (List.map show (Seat.get round.hands ghost));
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

(** Where someone sits, as this player sees it. *)
let side t seat =
  if Seat.equal seat t.me then "near"
  else if Seat.equal seat (Seat.left t.me) then "left"
  else "right"

(** Cards lie towards whoever played them. A finished trick stays for a moment,
    and then moves to its winner. *)
let center_trick t =
  let plays, winner =
    match t.session.held_trick with
    | Some trick -> (trick.plays, Some trick.winner)
    | None -> (t.round.table, None)
  in
  let show ({ seat; card = c } : Game.play) =
    let won = if winner = Some seat then " won" else "" in
    div
      ~key:("played " ^ Text.card c)
      ~a:[ class_ ("played from-" ^ side t seat ^ won) ]
      [ card c; unseen (t.name seat) ]
  in
  let taken = match winner with Some w -> " to-" ^ side t w | None -> "" in
  div ~a:[ class_ ("trick" ^ taken) ] (List.map show plays)

(** What the crew has to settle after a trick on a special stage. It takes the
    place of the trick, so that the board stays in sight. *)
let stage_question t ask latest =
  let trick = List.length t.round.tricks in
  let decide decision = Game.Decide { trick; decision } in
  let button label msg =
    button ~small:true "amber" label msg
      ~enabled:(Option.is_none t.session.saving)
  in
  let choose decision = button (Text.decision decision) (Act (decide decision)) in
  let note, choices =
    match (ask : Stage.ask) with
    | May_fly _ -> (Text.talk_it_over, List.map choose [ Stage.Fly true; Fly false ])
    | Which_marker { covered; _ } ->
        (Text.talk_it_over, List.map (fun n -> choose (Uncover n)) covered)
    | Which_tower _ ->
        (Text.talk_it_over, List.map choose [ Stage.Tower 0; Tower 1 ])
    | Where_to_start { cells; _ } ->
        (Text.talk_it_over, List.map (fun i -> choose (Start i)) cells)
    | Crocodile ->
        let turn_over seed =
          let cards = Random_order.shuffle seed (Trick.cards latest) in
          decide (Reveal (List.hd cards))
        in
        (Text.anyone_turns_over, [ button Text.turn_over (Act_randomly turn_over) ])
  in
  panel ~kind:"special-action stage-question"
    [ heading 3 (Text.stage_ask ask); subtitle note; row choices ]

(** What a special stage has laid out, beside the trick. *)
let stage_board t =
  let round = t.round in
  let cell ({ row; column; width; label; sign; suits; content } : Stage.cell) =
    let state, inside =
      match content with
      | Empty -> ("", [])
      | Laid c -> (" laid", [ card c ])
      | Covered -> (" covered", [ div ~a:[ class_ "marker" ] []; unseen "covered" ])
      | Here -> (" here", [ div ~a:[ class_ "piece crew-marker" ] []; unseen "the crew" ])
    in
    let symbols =
      List.map
        (fun suit ->
          txt_span
            ~a:[ class_ ("suit " ^ String.lowercase_ascii (Text.suit suit)) ]
            (Text.suit_symbol suit))
        suits
    in
    div
      ~a:
        [
          class_ ("cell " ^ String.lowercase_ascii label ^ state);
          attr "title" label;
          style "gridArea"
            (Printf.sprintf "%d / %d / auto / span %d" (row + 1) (column + 1) width);
        ]
      (div ~a:[ class_ "sign" ]
         (symbols @ [ text sign ])
      :: inside)
  in
  let flight route =
    let at n = List.assoc n Stage.airports in
    let line =
      List.map
        (fun n ->
          let x, y = at n in
          Printf.sprintf "%.1f,%.1f" x y)
        route
      |> String.concat " "
    in
    let here = List.nth_opt (List.rev route) 0 in
    let airport (n, (x, y)) =
      let state =
        if here = Some n then "airport here"
        else if List.mem n route then "airport visited"
        else "airport"
      in
      let number = Printf.sprintf "%.1f" in
      [
        svg_elt "circle"
          ~a:
            [
              attr "class" state; attr "cx" (number x); attr "cy" (number y);
              attr "r" "6.5";
            ]
          [];
        svg_elt "text"
          ~a:[ attr "class" state; attr "x" (number x); attr "y" (number (y +. 3.2)) ]
          [ text (string_of_int n) ];
      ]
    in
    svg_elt "svg"
      ~a:
        [
          attr "class" "flight"; attr "viewBox" "-6 -6 98 98"; attr "role" "img";
          attr "aria-label"
            ("Visited so far: "
            ^ String.concat ", " (List.map string_of_int route));
        ]
      (svg_elt "polyline" ~a:[ attr "points" line ] []
      :: List.concat_map airport Stage.airports)
  in
  let six (c, (state : Stage.six)) =
    let kind, note =
      match state with
      | Not_played -> ("waiting", "Not yet")
      | Right seat -> ("right", "✓ " ^ t.name seat)
      | Wrong seat -> ("wrong", "✗ " ^ t.name seat)
    in
    div ~a:[ class_ ("six " ^ kind) ] [ card c; div [ text note ] ]
  in
  match Game.progress t.settings round with
  | None -> empty
  | Some progress ->
      let last_reveal =
        List.find_map
          (function _, Stage.Reveal c -> Some c | _ -> None)
          (List.rev round.decisions)
      in
      div
        ~a:[ class_ "board" ]
        [
          (match progress.board with
          | Cells { columns; cells } ->
              div
                ~a:[ class_ (Printf.sprintf "cells cells-%d" columns) ]
                (List.map cell cells)
          | Flight route -> flight route
          | Sixes sixes -> div ~a:[ class_ "sixes" ] (List.map six sixes));
          (match last_reveal with
          | Some c -> div ~a:[ class_ "board-note" ] [ text (Text.revealed c) ]
          | None -> empty);
          cond (round.removed <> []) (fun () ->
              div
                ~a:[ class_ "board-note review" ]
                (text "In the box:" :: List.map chip round.removed));
          cond
            (Game.may_deal_again t.settings round
            && (not (Game.finished round))
            && round.tricks <> []
            && Option.is_none t.session.held_trick)
            (fun () ->
              div
                ~a:[ class_ "board-note" ]
                [
                  button ~small:true "ghost" "Deal Again Now"
                    (Act_randomly (fun seed -> Deal_again { seed }));
                  subtitle Text.deal_again_now;
                ]);
        ]

let table t =
  let board = stage_board t in
  let trick_or_question =
    let held = Option.is_some t.session.held_trick in
    match
      (t.round.pending, Game.progress t.settings t.round, t.round.tricks)
    with
    | Deciding :: _, Some { ask = Some ask; _ }, latest :: _ when not held ->
        stage_question t ask latest
    | _ -> center_trick t
  in
  let on_stage = Option.is_some (Game.challenge t.settings) in
  let seat side seat =
    if t.round.ghost = Some seat then div ~a:[ class_ ("seat " ^ side) ] []
    else opponent t side seat
  in
  div
    ~a:
      [
        class_
          (String.concat " "
             (("table" :: (if Option.is_some t.round.ghost then [ "with-ghost" ] else []))
             @ if on_stage then [ "with-board" ] else []));
      ]
    [
      ghost_hand t;
      seat "left" (Seat.left t.me);
      div ~a:[ class_ "middle" ] [ board; trick_or_question ];
      seat "right" (Seat.right t.me);
    ]

let communicated_position t c =
  List.find_opt
    (fun (x : Game.communication) -> Card.equal x.card c)
    t.round.communications
  |> Option.map (fun (x : Game.communication) -> x.position)

(** What is going on, and what this player should do about it. *)
let prompt t =
  let round = t.round in
  let follow seat =
    match round.table with
    | [] -> Text.lead
    | { card = lead; _ } :: _ ->
        let has_suit (c : Card.t) = Card.equal_suit c.suit lead.suit in
        if List.exists has_suit (Seat.get round.hands seat) then
          Text.follow lead.suit
        else Text.cannot_follow lead.suit
  in
  let mine seat = List.mem seat (Game.plays_for round t.me) in
  match (t.session.held_trick, Game.turn round) with
  | Some trick, _ when Seat.equal trick.winner t.me -> ("You win the trick", "")
  | Some trick, _ -> (t.name trick.winner ^ " wins the trick", "")
  | None, None when Game.finished round && round.pending = [] ->
      ("Round complete", "")
  | None, None when round.pending = [ Deciding ] ->
      ("Decide together", "")
  | None, None ->
      let waiting = Game.waiting_for t.settings round in
      if List.exists mine waiting then ("Your choice", "It's above your cards.")
      else (Text.waiting_for (List.map t.name waiting), "")
  | None, Some turn when Seat.equal turn t.me -> ("Your turn", follow turn)
  | None, Some turn when mine turn ->
      ("Play a card for " ^ t.name turn, follow turn)
  | None, Some turn -> (t.name turn ^ "'s turn", "")

let tokens t =
  let left = Game.tokens_left t.round in
  let token i =
    div ~a:[ class_ (if i < left then "token" else "token used") ] []
  in
  let label = Text.count "communication token" left ^ " left" in
  div
    ~a:[ class_ "tokens"; attr "title" label ]
    (unseen label :: List.init (Game.tokens t.round) token)

let my_hand t =
  let round = t.round in
  let ready =
    Option.is_none t.session.held_trick && Option.is_none t.session.saving
  in
  let my_turn = ready && Game.turn round = Some t.me in
  let acting =
    match Game.turn round with
    | Some turn -> ready && List.mem turn (Game.plays_for round t.me)
    | None -> false
  in
  let legal = if ready then Game.legal_plays round t.me else [] in
  let play ?tag c =
    let position = communicated_position t c in
    let tag = if Game.face_up round = Some c then Some "Face up" else tag in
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
  let title, hint = prompt t in
  let note =
    match (take_back, can_communicate) with
    | Some (c, Error why), _ -> Text.no_take_back c (Text.error why)
    | _, Error
        (( Holding_bicycle | No_communication_here | Task_forbids_communication )
         as why) ->
        Text.error why
    | _, (Ok () | Error _) -> ""
  in
  let line s = cond (s <> "") (fun () -> div ~a:[ class_ "hint" ] [ text s ]) in
  let hand = Seat.get round.hands t.me in
  (* On a phone, a big hand is shown in two rows. *)
  let size = List.length hand in
  let first, second = Random_order.take ((size + 1) / 2) hand in
  let slot c = div ~key:(Text.card c) ~a:[ class_ "slot" ] [ play c ] in
  let half cards = div ~a:[ class_ "half" ] (List.map slot cards) in
  div
    ~a:[ class_ (if acting then "tray my-turn" else "tray") ]
    [
      div
        ~a:[ class_ "tray-top" ]
        [
          plaque t t.me;
          div
            ~a:[ class_ "prompt" ]
            [ div ~a:[ class_ "prompt-title" ] [ text title ]; line hint; line note ];
          (match take_back with
          | Some (c, Ok position) ->
              button "primary" (Text.take_back c position)
                (Act_randomly
                   (fun seed -> Take_back { seat = t.me; position; seed }))
          | Some (_, Error _) | None -> empty);
          div
            ~a:[ class_ "communicate" ]
            [
              button "paper" "Communicate"
                ~enabled:(Result.is_ok can_communicate)
                (Open (Communicate None));
              tokens t;
            ];
        ];
      (match Seat.get round.reserves t.me with
      | None -> empty
      | Some reserve ->
          div
            ~a:[ class_ "reserve" ]
            [
              play reserve;
              div [ text "Saved for the final trick" ];
              button ~small:true "paper" "Change" ~enabled:between
                (Open Change_reserve);
            ]);
      div
        ~a:[ class_ (if size > 7 then "hand-fan many" else "hand-fan") ]
        [ half first; half second ];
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
        button ~small:true "primary"
          (Text.position_button position)
          (Act_randomly
             (fun seed -> Communicate { seat = t.me; card = c; position; seed }))
      in
      window "Communicate a Card"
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
      window "Last Trick"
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
  let over = is_over t && Option.is_none session.held_trick in
  div
    ~a:[ class_ (if over then "game over" else "game") ]
    [
      top_bar t;
      div
        ~a:[ class_ "news" ]
        [
          cond (Option.is_none session.modal) (fun () -> error_banner model);
          (match round.event with
          | Some event -> alert (Text.event t.name event)
          | None -> empty);
          (match Game.machete_trick room.settings round with
          | Some trick when not round.keep_playing ->
              alert (Text.machetes_failed trick)
          | Some _ | None -> empty);
          cond (is_over t) (fun () ->
              alert (Text.round_complete (Game.total_tricks round)));
          special_action t;
          dog_sled t;
          result_panel t;
          cond (over && Option.is_some (Game.challenge t.settings)) (fun () ->
              panel [ heading 3 "What You Laid Out"; stage_board t ]);
          all_tricks t;
        ];
      cond (not over) (fun () -> table t);
      (* Someone may have a card left over. *)
      cond ((not over) || Seat.get round.hands t.me <> []) (fun () -> my_hand t);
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
  let page contents = div ~a:[ class_ "container" ] (header model :: contents) in
  div
    [
      (match model.screen with
      | Lobby { busy } -> page [ lobby model ~busy ]
      | In_room session -> (
          match (room session).round with
          | None -> page [ error_banner model; setup session ]
          | Some round -> game model session round));
    ]

let app ?testing player_id =
  Vdom.app ~init:(init ?testing player_id) ~update ~view ()
