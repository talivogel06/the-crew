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
                "Start a multiplayer room for you and 2 friends, or play all 3 \
                 hands locally on one screen.";
              row
                [
                  button ~enabled "primary" "Create Online Room" Create_room;
                  button ~enabled "ghost" "Local Pass & Play" Play_locally;
                ];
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

let settings_of_form form =
  let place = List.find (same_kind form.settings.place) (places form) in
  { form.settings with place }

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
  let simulated (p : Game.player) = String.starts_with ~prefix:"sim_" p.id in
  if not (List.exists simulated crew) then empty
  else
    row
      (List.map
         (fun (p : Game.player) ->
           let kind = if p.id = session.viewer then "amber" else "ghost" in
           button ~small:true kind ("View: " ^ p.name) (View_as p.id))
         crew)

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
            subtitle "Ready";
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

let setup session =
  let room = room session in
  let form = session.form in
  let crew_size = List.length room.crew in
  let change settings = Set_form { form with settings } in
  let settings = settings_of_form form in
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
                  | Local -> heading 2 "Local Pass & Play");
                  subtitle (Printf.sprintf "%d / 3 Crew Members Ready" crew_size);
                ];
              seat_switcher session;
            ];
        ];
      roster session;
      panel
        [
          heading 2 "🗺️ Where is the crew marker?";
          place_picker form (fun place -> change { settings with place });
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
                     Set_form { form with fog_size }))
          | Space Dog_sled ->
              field "Who is steering?"
                (choose_from Seat.all ~selected:settings.driver
                   ~label:(Game.name room) (fun driver ->
                     change { settings with driver }))
          | Space _ | Special_stage -> empty);
        ];
      panel
        [
          heading 2 "🎯 What is the task?";
          text_input settings.note
            ~a:[ attr "placeholder" "e.g., No trick may be won with a pink card" ]
            (fun note -> change { settings with note });
          row
            [
              button "primary" "🃏 Deal Cards & Start Round"
                ~enabled:(crew_size = 3 && Option.is_none session.saving)
                (Act_randomly (fun seed -> Deal { settings; seed }));
              cond (crew_size < 3) (fun () ->
                  button ~small:true "ghost" "+ Add Simulated Crewmate"
                    (Act Add_crewmate));
            ];
        ];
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
  let next = Seat.left t.me in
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
                  (match t.settings.place with
                  | Space (Fog _) ->
                      badge
                        (Printf.sprintf "Draw Pile: %d cards"
                           (List.length round.draw_pile))
                  | Space _ | Special_stage -> empty);
                ];
              subtitle (Text.place_rule t.settings.place);
              div
                ~a:[ class_ "objective" ]
                [
                  text
                    (if t.settings.note <> "" then
                       "🎯 Task: " ^ t.settings.note
                     else
                       Printf.sprintf "🧭 Guide: %s (dealt Helicopter 4)"
                         (t.name round.guide));
                ];
            ];
          row
            [
              seat_switcher t.session;
              button ~small:true "ghost" "👁️ Last Trick" (open_ Last_trick);
              button ~small:true "ghost" "🎲 Draw Tiles"
                (open_
                   (Tiles { one = t.me; other = next; low = "1"; high = "5" }));
              button ~small:true "ghost" "New Round" (Act End_round);
            ];
        ];
    ]

let secret_tiles t =
  match t.round.tiles with
  | None -> empty
  | Some { low; high; drawn } ->
      let mine = List.mem_assoc t.me drawn in
      let names = List.map (fun (seat, _) -> t.name seat) drawn in
      let tile (seat, number) =
        let you = if Seat.equal seat t.me then " (You)" else "" in
        div
          ~a:[ class_ "number-tile" ]
          [
            txt_span (t.name seat ^ you);
            txt_span ~a:[ class_ "number-tile-val" ] (string_of_int number);
          ]
      in
      panel
        ~kind:"secret-tiles"
        [
          spread
            [
              div
                [
                  heading 3
                    (Printf.sprintf "🎲 Secret Tiles (Range %d–%d)" low high);
                  subtitle
                    (if mine then
                       "Only the two selected crewmates can see these numbers:"
                     else
                       String.concat " and " names
                       ^ " each drew a secret tile (hidden from you).");
                ];
              button ~small:true "ghost" "Clear Tiles" (Act Clear_tiles);
            ];
          cond mine (fun () -> row (List.map tile drawn));
        ]

let removed_cards t =
  cond (t.round.removed <> []) (fun () ->
      panel
        [
          heading 3 "📦 7 Cards Returned to Box (Helicopter 4 Never Removed)";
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
            card ~tag:"REMINDER" ~position c;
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
          row (List.init Game.tokens token);
        ];
      (match t.round.communications with
      | [] -> subtitle "No cards communicated yet this round."
      | list -> grid 3 (List.map communicated list));
    ]

let special_action t =
  let session = t.session in
  let action title contents =
    panel ~kind:"special-action"
      (heading 3 (Text.place_name t.settings.place) :: subtitle title :: contents)
  in
  let swappable () =
    pickable session ~limit:1
      (Card.remove Card.guide (Seat.get t.round.hands t.me))
  in
  let with_pick label action =
    match session.picks with
    | [ card ] -> button ~small:true "amber" label (Act (action card))
    | _ -> button ~small:true "amber" label ~enabled:false Close
  in
  match t.round.pending with
  | None -> empty
  | Some _ when Option.is_some session.held_trick -> empty
  | Some (Scooter_swap { holder; offer = None }) ->
      if not (Seat.equal holder t.me) then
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
                     (fun card -> Offer_swap { seat = t.me; target; card }))
                 [ Seat.left t.me; Seat.right t.me ]);
          ]
  | Some (Scooter_swap { holder; offer = Some (target, _) }) ->
      if not (Seat.equal target t.me) then
        action (Text.scooter_waiting (t.name target)) []
      else
        action
          (Text.scooter_return (t.name holder))
          [
            swappable ();
            with_pick "Confirm" (fun card -> Return_swap { seat = t.me; card });
          ]
  | Some (Choosing { choice; picks }) ->
      let waiting = List.filter (fun s -> Seat.get picks s = []) Seat.all in
      if List.mem t.me waiting then
        let wanted = Game.cards_to_choose choice in
        let cards = session.picks in
        action (Text.choice choice)
          [
            pickable session ~limit:wanted (Game.choosable t.round choice t.me);
            button ~small:true "amber" "Confirm"
              ~enabled:(List.length cards = wanted)
              (Act_randomly (fun seed -> Choose { seat = t.me; cards; seed }));
          ]
      else
        action (Text.choice choice)
          [ subtitle (Text.waiting_for (List.map t.name waiting)) ]

(** On a dog sled, the driver may take over leading the next trick. *)
let dog_sled t =
  let between =
    t.round.table = []
    && Option.is_none t.round.pending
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

let opponents t =
  let opponent seat =
    let is_turn = Game.turn t.round = Some seat in
    let guide = if Seat.equal seat t.round.guide then " 🧭 (Guide)" else "" in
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
    (List.map opponent [ Seat.left t.me; Seat.right t.me ])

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
      let yours = if Seat.equal turn t.me then " (YOUR TURN)" else "" in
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
    let tag = if Option.is_some position then Some "REMINDER" else tag in
    if Card.mem c legal then
      card ?tag ?position ~on:(Act (Play { seat = t.me; card = c })) c
    else card ?tag ?position ~dim:my_turn c
  in
  let between =
    round.table = [] && Option.is_none round.pending
    && not (Game.finished round)
  in
  let can_communicate = Game.may_communicate t.settings round t.me in
  let guide = if Seat.equal t.me round.guide then " 🧭 (Guide)" else "" in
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
                (match can_communicate with
                | Error ((Holding_bicycle | No_communication_here) as why) ->
                    Text.error why
                | Ok () | Error _ ->
                    "Click a highlighted card to play it, or communicate \
                     before a trick begins.");
            ];
          button ~small:true "emerald" "📡 Communicate Card"
            ~enabled:(Result.is_ok can_communicate) (Open (Communicate None));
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

let seat_picker t ~except ~selected msg =
  let seats = List.filter (fun s -> not (List.mem s except)) Seat.all in
  choose_from seats ~selected ~label:t.name msg

let cancel = button "ghost" "Cancel" Close

let modal model t =
  let hand = Seat.get t.round.hands t.me in
  let window = modal_window model in
  match t.session.modal with
  | None -> empty
  | Some (Communicate selected) ->
      let options c =
        if Game.is_communicated t.round c then [] else Game.positions hand c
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
             highest, lowest, or only card of that suit. A Reminder tag stays \
             on the card until played.";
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
  | Some (Tiles ({ one; other; low; high } as tiles)) ->
      let edit tiles = Open tiles in
      let draw =
        match (int_of_string_opt low, int_of_string_opt high) with
        | Some low, Some high ->
            Act_randomly
              (fun seed -> Draw_tiles { one; other; low; high; seed })
        | _ -> Show_error Text.bad_tile_numbers
      in
      window "🎲 Secret 2-Player Tile Draw"
        [
          subtitle
            "Randomly draws 2 different tiles from the chosen range and gives \
             one to each selected player. Only those two players can see them.";
          grid 2
            [
              field "Player 1"
                (seat_picker t ~except:[] ~selected:one (fun one ->
                     edit (Tiles { tiles with one })));
              field "Player 2"
                (seat_picker t ~except:[] ~selected:other (fun other ->
                     edit (Tiles { tiles with other })));
              field "Lowest Tile Number"
                (number_input low (fun low -> edit (Tiles { tiles with low })));
              field "Highest Tile Number"
                (number_input high (fun high ->
                     edit (Tiles { tiles with high })));
            ];
          row [ button "primary" "Draw Secret Tiles" draw; cancel ];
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
      secret_tiles t;
      removed_cards t;
      communications t;
      special_action t;
      dog_sled t;
      opponents t;
      center_trick t;
      my_hand t;
      modal model t;
    ]

(* The page *)

let header model =
  let status =
    match model.screen with
    | Lobby _ -> empty
    | In_room { place = Local; _ } -> badge "● Local Game"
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

let app player_id = Vdom.app ~init:(init player_id) ~update ~view ()
