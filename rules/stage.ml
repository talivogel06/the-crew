type ask =
  | May_fly of int
  | Which_marker of { cover : int; covered : int list }
  | Which_tower of Card.t
  | Where_to_start of { card : Card.t; cells : int list }
  | Crocodile

type decision =
  | Fly of bool
  | Uncover of int
  | Tower of int
  | Start of int
  | Reveal of Card.t
[@@deriving eq, show { with_path = false }, yojson]

type content = Empty | Laid of Card.t | Covered | Here

type cell = {
  row : int;
  column : int;
  width : int;
  label : string;
  sign : string;
  suits : Card.suit list;
  content : content;
}

type six = Not_played | Right of Seat.t | Wrong of Seat.t

type board =
  | Cells of { columns : int; cells : cell list }
  | Flight of int list
  | Sixes of (Card.t * six) list

type record = {
  tricks : Trick.t list;
  total_tricks : int;
  removed : Card.t list;
  decisions : (int * decision) list;
  start : int;
  last_deal : bool;
}

type progress = {
  verdict : Task.verdict;
  ask : ask option;
  board : board;
  position : int;
}

type challenge = {
  title : string;
  text : string;
  passes_helicopters : bool;
  progress : record -> progress;
}

type t = {
  number : int;
  name : string;
  tasks : challenge list;
  attempts : int;
  bonus : challenge option;
  removes_seven : bool;
  picks_leader : bool;
  deals : int;
}

let success = Task.Succeeded { spaces = 1 }
let undecided = Task.Undecided { points = None }

let challenge_ ?(passes_helicopters = false) title text progress =
  { title; text; passes_helicopters; progress }

let decision record trick = List.assoc_opt trick record.decisions
let finished record = List.length record.tricks >= record.total_tricks

(** With the tricks numbered from 1. *)
let numbered record = List.mapi (fun i trick -> (i + 1, trick)) record.tricks

let cell ?(width = 1) ?(content = Empty) ?sign ?(suits = []) row column label =
  let sign = Option.value sign ~default:label in
  { row; column; width; label; sign; suits; content }

(* Laying out one card of each trick *)

let first (trick : Trick.t) = (List.hd trick.plays).card
let second (trick : Trick.t) = (List.nth trick.plays 1).card

let last (trick : Trick.t) =
  (List.nth trick.plays (List.length trick.plays - 1)).card

(** One card of each trick goes on the next cell, until they are all full.
    [fine] says whether the cards so far, oldest first, may lie there. *)
let lay ~columns ~cells ~take ~fine record =
  let tricks, _ = Random_order.take (List.length cells) record.tricks in
  let laid = List.map take tricks in
  let fill i cell =
    match List.nth_opt laid i with
    | Some card -> { cell with content = Laid card }
    | None -> cell
  in
  {
    verdict =
      (if not (fine laid) then Failed
       else if List.length laid = List.length cells then success
       else undecided);
    ask = None;
    board = Cells { columns; cells = List.mapi fill cells };
    position = 0;
  }

(* Pompeii and Machu Picchu: a square that winds inwards *)

let winding =
  [ (0, 0); (0, 1); (0, 2); (1, 2); (2, 2); (2, 1); (2, 0); (1, 0); (1, 1) ]

(** [fine] gets each card with its row and column. *)
let square title text ~take ~fine =
  let cells =
    List.mapi (fun i (r, c) -> cell r c (string_of_int (i + 1))) winding
  in
  let place cards =
    List.filteri (fun i _ -> i < List.length cards) winding
    |> List.map2 (fun card place -> (place, card)) cards
  in
  challenge_ title text
    (lay ~columns:3 ~cells ~take ~fine:(fun cards -> fine (place cards)))

let no_two placed ~near ~alike =
  let rec go = function
    | [] -> true
    | (place, card) :: rest ->
        List.for_all
          (fun (other, c) -> not (near place other && alike card c))
          rest
        && go rest
  in
  go placed

let beside (r, c) (r', c') = abs (r - r') + abs (c - c') = 1
let touching (r, c) (r', c') = max (abs (r - r')) (abs (c - c')) = 1
let same_type (a : Card.t) (b : Card.t) = Card.equal_suit a.suit b.suit
let same_number (a : Card.t) (b : Card.t) = a.value = b.value

(** How many cards there are of each kind. *)
let counts kind placed =
  let kinds = List.map (fun (_, card) -> kind card) placed in
  List.sort_uniq compare kinds
  |> List.map (fun k -> List.length (List.filter (( = ) k) kinds))

let lines_reach least placed =
  let line at =
    let cards = List.filter (fun (place, _) -> at place) placed in
    let total =
      List.fold_left (fun sum (_, (c : Card.t)) -> sum + c.value) 0 cards
    in
    List.length cards < 3 || total >= least
  in
  List.for_all
    (fun i -> line (fun (r, _) -> r = i) && line (fun (_, c) -> c = i))
    [ 0; 1; 2 ]

(* Mount Everest and the others that follow a path *)

type step = {
  label : string;
  sign : string;
  suits : Card.suit list;
  fits : previous:Card.t option -> Card.t -> bool;
}

let compared label sign compare_ =
  {
    label;
    sign;
    suits = [];
    fits =
      (fun ~previous card ->
        match previous with
        | Some (p : Card.t) -> compare_ card.value p.value
        | None -> false);
  }

let anything =
  { label = "Start"; sign = "★"; suits = []; fits = (fun ~previous:_ _ -> true) }

let higher = compared "Higher" "↑" ( > )
let lower = compared "Lower" "↓" ( < )
let same = compared "The same" "=" ( = )

let colored suit step =
  {
    step with
    label = Card.show_suit suit ^ ", " ^ String.lowercase_ascii step.label;
    suits = [ suit ];
    fits =
      (fun ~previous card ->
        Card.equal_suit card.suit suit && step.fits ~previous card);
  }

let one_of label suits =
  {
    label;
    sign = "";
    suits;
    fits =
      (fun ~previous:_ card ->
        List.exists (Card.equal_suit card.suit) suits);
  }

let path ~columns title text steps =
  let cells =
    List.mapi
      (fun i { label; sign; suits; _ } ->
        cell ~sign ~suits (i / columns) (i mod columns) label)
      steps
  in
  let rec fine ?previous steps cards =
    match (steps, cards) with
    | _, [] | [], _ -> true
    | step :: steps, card :: cards ->
        step.fits ~previous card && fine ~previous:card steps cards
  in
  challenge_ title text
    (lay ~columns ~cells ~take:first ~fine:(fun cards -> fine steps cards))

let everest title steps =
  path ~columns:4 title
    "Lay out the first card of each trick. Each must be higher than, lower \
     than, or the same as the one before."
    (anything :: steps)

let catacombs =
  path ~columns:3 "Follow the path"
    "Lay out the first card of each trick. Each must have the right number, \
     compared with the one before, and the right color if there is one."
    [
      anything;
      compared "3 or more higher" "↑3+" (fun a b -> a >= b + 3);
      colored Pink higher;
      compared "4 or more lower" "↓4+" (fun a b -> a <= b - 4);
      colored Yellow lower;
      same;
      colored Blue higher;
      colored Green higher;
      colored Yellow lower;
    ]

(* Africa *)

(** Measured from the reference, and checked against its notes about which
    numbers are on which side of which lines. *)
let airports =
  [
    (1, (70.6, 13.8)); (2, (13.8, 25.2)); (3, (36.6, 59.2)); (4, (70.6, 36.6));
    (5, (2.7, 2.7)); (6, (2.7, 59.2)); (7, (81.9, 82.0)); (8, (36.6, 25.2));
  ]

let crosses (a, b) (c, d) =
  let at n = List.assoc n airports in
  (* Which side of the line from [p] to [q] the point [r] is on. *)
  let side p q r =
    let (px, py), (qx, qy), (rx, ry) = (at p, at q, at r) in
    compare (((qx -. px) *. (ry -. py)) -. ((qy -. py) *. (rx -. px))) 0.
  in
  a <> c && a <> d && b <> c && b <> d
  && side a b c <> side a b d
  && side c d a <> side c d b

(** [route] is the numbers visited, newest first. *)
let may_fly route number =
  let rec legs = function
    | a :: (b :: _ as rest) -> (a, b) :: legs rest
    | _ -> []
  in
  let home = List.length route = List.length airports in
  List.mem_assoc number airports
  && (if home then number = 1 else not (List.mem number route))
  && not (List.exists (crosses (List.hd route, number)) (legs route))

let africa record =
  let complete route = List.length route > List.length airports in
  let visit (route, ask) (i, trick) =
    let number = (last trick).value in
    if complete route || not (may_fly route number) then (route, ask)
    else
      match decision record i with
      | Some (Fly true) -> (number :: route, ask)
      | Some _ -> (route, ask)
      | None -> (route, Some (May_fly number))
  in
  let route, ask = List.fold_left visit ([ 1 ], None) (numbered record) in
  let left =
    record.total_tricks - List.length record.tricks
    + if Option.is_some ask then 1 else 0
  in
  let needed = List.length airports + 1 - List.length route in
  {
    verdict =
      (if complete route then success
       else if needed > left then Failed
       else undecided);
    ask;
    board = Flight (List.rev route);
    position = 0;
  }

(* Macao *)

let macau_numbers = [ [ 19; 7; 25 ]; [ 24; 18; 6 ]; [ 10; 4; 23 ] ]

let macau record =
  let columns = List.init 3 (fun i -> List.map (fun l -> List.nth l i) macau_numbers) in
  let complete markers =
    List.exists
      (List.for_all (fun n -> List.mem n markers))
      (macau_numbers @ columns)
  in
  let cover (markers, ask) (i, trick) =
    let total = Trick.total trick in
    if
      complete markers
      || List.mem total markers
      || not (List.exists (List.mem total) macau_numbers)
    then (markers, ask)
    else if List.length markers < 3 then (markers @ [ total ], ask)
    else
      match decision record i with
      | Some (Uncover n) ->
          (List.filter (( <> ) n) markers @ [ total ], ask)
      | Some _ | None ->
          (markers, Some (Which_marker { cover = total; covered = markers }))
  in
  let markers, ask = List.fold_left cover ([], None) (numbered record) in
  let cells =
    List.concat
      (List.mapi
         (fun row numbers ->
           List.mapi
             (fun column n ->
               let content = if List.mem n markers then Covered else Empty in
               cell ~content row column (string_of_int n))
             numbers)
         macau_numbers)
  in
  {
    verdict =
      (if complete markers then success
       else if finished record && Option.is_none ask then Failed
       else undecided);
    ask;
    board = Cells { columns = 3; cells };
    position = 0;
  }

(* The Amazon *)

type water = Water | Crocodile_space | Dock

(** Three players begin at the first space. *)
let river =
  let w = Water and c = Crocodile_space in
  [ w; w; w; c; w; c; c; w; w; c; c; w; c; w; c; w; c; Dock ]

let amazon record =
  let dock = List.length river - 1 in
  let greens trick =
    List.length
      (List.filter
         (fun (c : Card.t) -> Card.equal_suit c.suit Green)
         (Trick.cards trick))
  in
  let drift (position, bitten, ask) (i, trick) =
    let moves = greens trick in
    if position >= dock || bitten || moves = 0 then (position, bitten, ask)
    else
      let position = min dock (position + moves) in
      match (List.nth river position, decision record i) with
      | (Water | Dock), _ -> (position, bitten, ask)
      | Crocodile_space, Some (Reveal card) ->
          (position, Card.equal_suit card.suit Green, ask)
      | Crocodile_space, _ -> (position, bitten, Some Crocodile)
  in
  let position, bitten, ask =
    List.fold_left drift (record.start, false, None) (numbered record)
  in
  let show i space =
    let label =
      match space with
      | Water -> if i = 0 then "Start" else "Water"
      | Crocodile_space -> "Crocodile"
      | Dock -> "Dock"
    in
    let sign =
      match space with
      | Water -> if i = 0 then "★" else ""
      | Crocodile_space -> "Croc"
      | Dock -> "Dock"
    in
    let content = if i = position then Here else Empty in
    cell ~content ~sign (i / 6) (i mod 6) label
  in
  {
    verdict =
      (if position >= dock then success
       else if bitten then Failed
       else if finished record && record.last_deal && Option.is_none ask then
         Failed
       else undecided);
    ask;
    board = Cells { columns = 6; cells = List.mapi show river };
    position;
  }

(* Route 66 *)

let sixes_of_tricks record =
  List.concat_map
    (fun (i, (trick : Trick.t)) ->
      List.mapi (fun place (play : Trick.play) -> (i, place, trick, play.card)) trick.plays
      |> List.filter (fun (_, _, _, (card : Card.t)) -> card.value = 6))
    (numbered record)

(** [fine] gets whether this was the final trick, the card's place in the trick,
    the trick, and whoever won the first 6. *)
let sixes ?(leftover_is_fine = false) fine record =
  let played = sixes_of_tricks record in
  let first_winner =
    match played with
    | (_, _, (trick : Trick.t), _) :: _ -> Some trick.winner
    | [] -> None
  in
  let result card =
    match List.find_opt (fun (_, _, _, c) -> Card.equal c card) played with
    | None -> Not_played
    | Some (i, place, trick, _) ->
        if fine ~final:(i = record.total_tricks) ~place ~trick ~card ~first_winner then
          Right trick.winner
        else Wrong trick.winner
  in
  let cards =
    List.filter_map (fun suit -> Card.make suit 6) [ Pink; Blue; Green; Yellow ]
  in
  let results = List.map (fun card -> (card, result card)) cards in
  let any test = List.exists (fun (_, six) -> test six) results in
  {
    verdict =
      (if any (function Wrong _ -> true | _ -> false) then Failed
       else if not (any (( = ) Not_played)) then success
       else if finished record then if leftover_is_fine then success else Failed
       else undecided);
    ask = None;
    board = Sixes results;
    position = 0;
  }

(* London *)

let tower_heights = [ 4; 5 ]

let tower_bridge record =
  let wanted = List.fold_left ( + ) 0 tower_heights in
  let fits towers card =
    List.filteri
      (fun i _ ->
        let tower = List.nth towers i in
        List.length tower < List.nth tower_heights i
        && match tower with
           | [] -> true
           | (top : Card.t) :: _ -> card.Card.value > top.value)
      [ 0; 1 ]
  in
  let add towers card i =
    List.mapi (fun j tower -> if i = j then card :: tower else tower) towers
  in
  let stack (towers, ask, failed) (i, trick) =
    if failed || Option.is_some ask || i > wanted then (towers, ask, failed)
    else
      let card = second trick in
      match (fits towers card, decision record i) with
      | [], _ -> (towers, ask, true)
      | [ only ], _ -> (add towers card only, ask, false)
      | _, Some (Tower n) -> (add towers card n, ask, false)
      | _, _ -> (towers, Some (Which_tower card), false)
  in
  let towers, ask, failed =
    List.fold_left stack ([ []; [] ], None, false) (numbered record)
  in
  let laid = List.fold_left (fun n tower -> n + List.length tower) 0 towers in
  (* The towers lie on their sides, with the base on the left. *)
  let show row tower =
    List.init (List.nth tower_heights row) (fun floor ->
        let content =
          match List.nth_opt (List.rev tower) floor with
          | Some card -> Laid card
          | None -> Empty
        in
        if floor = 0 then cell ~content ~sign:"★" row floor "Base"
        else cell ~content ~sign:"↑" row floor "Higher")
  in
  {
    verdict =
      (if failed then Failed else if laid = wanted then success else undecided);
    ask;
    board = Cells { columns = 5; cells = List.concat (List.mapi show towers) };
    position = 0;
  }

type hour = Corner | Number of int

(** Clockwise from the top left, with each place's row, column and width. *)
let clock =
  [
    (Corner, 0, 0, 1); (Number 1, 0, 1, 1); (Number 2, 0, 2, 1);
    (Corner, 0, 3, 1); (Number 3, 1, 3, 1); (Corner, 2, 3, 1);
    (Number 6, 2, 1, 2); (Corner, 2, 0, 1); (Number 9, 1, 0, 1);
  ]

let pink_8 = Option.get (Card.make Pink 8)

let big_ben record =
  let hours = List.length clock in
  let hour i =
    let hour, _, _, _ = List.nth clock (i mod hours) in
    hour
  in
  let fits i (card : Card.t) =
    match hour i with Corner -> true | Number n -> card.value = n
  in
  let tricks, _ = Random_order.take hours record.tricks in
  let cards = List.map first tricks in
  let start, ask =
    match (cards, decision record 1) with
    | [], _ -> (None, None)
    | _, Some (Start n) -> (Some n, None)
    | card :: _, _ ->
        let cells = List.filter (fun i -> fits i card) (List.init hours Fun.id) in
        (None, Some (Where_to_start { card; cells }))
  in
  let placed =
    match start with
    | None -> []
    | Some start -> List.mapi (fun i card -> ((start + i) mod hours, card)) cards
  in
  let corners = List.filter (fun (i, _) -> hour i = Corner) placed in
  let in_corner = List.exists (fun (_, c) -> Card.equal c pink_8) corners in
  let gone =
    (* It can't reach a corner any more. *)
    (not in_corner)
    && (List.length corners = 4
       || Card.mem pink_8 record.removed
       || List.exists
            (fun trick ->
              Card.mem pink_8 (Trick.cards trick)
              && not (Card.equal (first trick) pink_8))
            tricks)
  in
  let failed = gone || not (List.for_all (fun (i, c) -> fits i c) placed) in
  let show i (hour, row, column, width) =
    let label =
      match hour with Corner -> "Corner" | Number n -> string_of_int n
    in
    let sign = match hour with Corner -> "◇" | Number n -> string_of_int n in
    let content =
      match List.assoc_opt i placed with Some card -> Laid card | None -> Empty
    in
    cell ~width ~content ~sign row column label
  in
  {
    verdict =
      (if failed then Failed
       else if List.length placed = hours then success
       else undecided);
    ask;
    board = Cells { columns = 4; cells = List.mapi show clock };
    position = 0;
  }

let allows ask trick decision =
  match (ask, decision) with
  | May_fly _, Fly _ -> true
  | Which_marker { covered; _ }, Uncover n -> List.mem n covered
  | Which_tower _, Tower n -> n = 0 || n = 1
  | Where_to_start { cells; _ }, Start n -> List.mem n cells
  | Crocodile, Reveal card -> Card.mem card (Trick.cards trick)
  | ( (May_fly _ | Which_marker _ | Which_tower _ | Where_to_start _ | Crocodile),
      (Fly _ | Uncover _ | Tower _ | Start _ | Reveal _) ) ->
      false

(* The stages *)

let three_tasks ?bonus ?(removes_seven = true) ?(picks_leader = false) number
    name tasks =
  {
    number; name; tasks; attempts = 2; bonus; removes_seven; picks_leader;
    deals = 1;
  }

let one_task ?(removes_seven = true) ?(deals = 1) number name task =
  {
    number; name; tasks = [ task ]; attempts = 3; bonus = None; removes_seven;
    picks_leader = false; deals;
  }

let all =
  [
    three_tasks 5 "Pompeii"
      [
        square "Types apart"
          "Lay out the first card of each trick. Cards of the same type can't \
           be next to each other, except diagonally."
          ~take:first
          ~fine:(no_two ~near:beside ~alike:same_type);
        square "Numbers apart"
          "Lay out the second card of each trick. The same number can't be \
           next to itself, except diagonally."
          ~take:second
          ~fine:(no_two ~near:beside ~alike:same_number);
        square "Two of each"
          "Lay out the last card of each trick, with no more than 2 cards of \
           each type."
          ~take:last
          ~fine:(fun placed ->
            List.for_all (fun n -> n <= 2)
              (counts (fun (c : Card.t) -> c.suit) placed));
      ];
    one_task 8 "Africa"
      (challenge_ "Round trip"
         "After each trick, you may fly to the number on its last card. Visit \
          every number once, then return to 1. Your paths can't cross."
         africa);
    three_tasks 11 "Mount Everest"
      [
        everest "First climb" [ higher; lower; higher; lower; lower; same; higher ];
        everest "Second climb" [ lower; lower; same; higher; higher; higher; lower ];
        everest "Third climb" [ lower; lower; lower; lower; lower; same; lower ];
      ];
    one_task 14 "Macao"
      (challenge_ "Three in a row"
         "When a trick adds up to a number on the board, you must put a marker \
          on it. Cover a whole row or column with your 3 markers."
         macau);
    three_tasks 16 "Machu Picchu"
      [
        square "Rows and columns"
          "Lay out the first card of each trick. Every row and column must add \
           up to at least 22."
          ~take:first ~fine:(lines_reach 22);
        square "One pair"
          "Lay out the last card of each trick. Only one number may appear \
           twice, and none more than that."
          ~take:last
          ~fine:(fun placed ->
            let repeated =
              List.filter (fun n -> n > 1)
                (counts (fun (c : Card.t) -> c.value) placed)
            in
            repeated = [] || repeated = [ 2 ]);
        square "Types far apart"
          "Lay out the second card of each trick. Cards of the same type can't \
           be next to each other, not even diagonally."
          ~take:second
          ~fine:(no_two ~near:touching ~alike:same_type);
      ];
    one_task ~removes_seven:false ~deals:2 19 "Amazon Rainforest"
      (challenge_ "Reach the dock"
         "Move 1 space for each green card in a trick. On a crocodile, one \
          card of the trick is turned over at random, and green means you \
          fail. You have two deals to reach the dock."
         amazon);
    three_tasks ~removes_seven:false ~picks_leader:true 20 "Route 66"
      ~bonus:
        (challenge_ ~passes_helicopters:true "Chicago"
           "Every 6 must be in the last trick. One may be the card left over. \
            After a trick with a helicopter, everyone passes 1 card to the \
            left."
           (sixes ~leftover_is_fine:true
              (fun ~final ~place:_ ~trick:_ ~card:_ ~first_winner:_ -> final)))
      [
        challenge_ "Los Angeles" "Every 6 must be the second card of a trick."
          (sixes (fun ~final:_ ~place ~trick:_ ~card:_ ~first_winner:_ ->
               place = 1));
        challenge_ "Santa Fe" "Every 6 must win a trick."
          (sixes (fun ~final:_ ~place:_ ~trick ~card ~first_winner:_ ->
               Card.equal (Trick.winning_card trick) card));
        challenge_ "St. Louis" "The same crew member must win every 6."
          (sixes (fun ~final:_ ~place:_ ~trick ~card:_ ~first_winner ->
               first_winner = Some trick.winner));
      ];
    three_tasks 23 "London"
      [
        path ~columns:3 "Tate Gallery"
          "Lay out the first card of each trick. It must be of the type shown."
          [
            one_of "Pink or blue" [ Pink; Blue ]; one_of "Yellow" [ Yellow ];
            one_of "Green" [ Green ]; one_of "Pink" [ Pink ];
            one_of "Blue" [ Blue ]; one_of "Yellow" [ Yellow ];
            one_of "Pink or green" [ Pink; Green ];
            one_of "Helicopter" [ Helicopter ]; one_of "Green" [ Green ];
          ];
        challenge_ "Tower Bridge"
          "Put the second card of each trick on one of two towers, 4 and 5 \
           cards tall. Each must be higher than the card below it."
          tower_bridge;
        challenge_ "Big Ben"
          "Lay out the first card of each trick clockwise, starting where you \
           like. The numbers must be in place, and the Pink 8 in a corner."
          big_ben;
      ];
    one_task 25 "Parisian Catacombs" catacombs;
  ]

let find number = List.find_opt (fun stage -> stage.number = number) all

let challenge stage task =
  List.nth_opt (stage.tasks @ Option.to_list stage.bonus) task

(* Attempts and score *)

type outcome = Open of int | Done_in of int | Given_up

type standing = {
  outcomes : outcome list;
  next : (int * int) option;
  score : int option;
}

let standing stage attempts =
  let tasks = stage.tasks @ Option.to_list stage.bonus in
  let fresh = List.map (fun _ -> Open 0) tasks in
  let allowed task = if task < List.length stage.tasks then stage.attempts else 3 in
  let is_open = function Open _ -> true | Done_in _ | Given_up -> false in
  let add outcomes (task, success) =
    let outcomes =
      match List.nth_opt outcomes task with
      | Some outcome when not (is_open outcome) -> fresh
      | Some _ | None -> outcomes
    in
    let update i outcome =
      match outcome with
      | Open failed when i = task ->
          if success then Done_in (failed + 1)
          else if failed + 1 >= allowed task then Given_up
          else Open (failed + 1)
      | Open _ | Done_in _ | Given_up -> outcome
    in
    List.mapi update outcomes
  in
  let outcomes = List.fold_left add fresh attempts in
  let main, bonus = Random_order.take (List.length stage.tasks) outcomes in
  let next =
    List.mapi (fun i outcome -> (i, outcome)) outcomes
    |> List.find_map (function
         | i, Open failed -> Some (i, failed + 1)
         | _, (Done_in _ | Given_up) -> None)
  in
  let score =
    if List.exists is_open main then None
    else if List.exists (function Done_in _ -> true | _ -> false) bonus then
      Some (-3)
    else
      match main with
      | [ Done_in n ] -> Some ((2 * n) - 4)
      | [ _ ] -> Some 4
      | _ when List.for_all (( = ) (Done_in 1)) main -> Some (-2)
      | _ ->
          let completed =
            List.filter (function Done_in _ -> true | _ -> false) main
          in
          Some (6 - (2 * List.length completed))
  in
  { outcomes; next; score }
