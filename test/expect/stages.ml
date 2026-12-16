(** Every special stage, played out on paper: which cards were played, what the
    crew chose, and what the app makes of it. *)

open Rules

let suit = function
  | 'p' -> Card.Pink
  | 'b' -> Blue
  | 'g' -> Green
  | 'y' -> Yellow
  | 'h' -> Helicopter
  | c -> failwith (Printf.sprintf "no suit %c" c)

let card s =
  match Card.make (suit s.[0]) (int_of_string (String.sub s 1 1)) with
  | Some card -> card
  | None -> failwith ("no card " ^ s)

let short (c : Card.t) =
  let letter =
    match c.suit with
    | Pink -> "p" | Blue -> "b" | Green -> "g" | Yellow -> "y" | Helicopter -> "h"
  in
  letter ^ string_of_int c.value

(** Cards in the order played, such as ["p1 p2 b3"]. *)
let trick s =
  String.split_on_char ' ' s
  |> List.map2 (fun seat c -> { Trick.seat; card = card c }) Seat.all
  |> Trick.of_plays

let seat = function Seat.First -> "Ann" | Second -> "Bo" | Third -> "Cy"

let show_board = function
  | Stage.Cells { columns; cells } ->
      let at row column =
        List.find_opt (fun (c : Stage.cell) -> c.row = row && c.column = column) cells
      in
      let last = List.fold_left (fun m (c : Stage.cell) -> max m c.row) 0 cells in
      for row = 0 to last do
        List.init columns (fun column ->
            match at row column with
            | None -> "     "
            | Some c ->
                let inside =
                  match c.content with
                  | Empty -> c.sign
                  | Laid c -> short c
                  | Covered -> "(" ^ c.sign ^ ")"
                  | Here -> "HERE"
                in
                let suits =
                  if c.content <> Empty then ""
                  else
                    String.concat "/"
                      (List.map (fun s -> String.make 1 (Card.show_suit s).[0]) c.suits)
                in
                Printf.sprintf "%-5s" (suits ^ inside))
        |> String.concat "|" |> String.trim |> print_endline
      done
  | Flight route ->
      print_endline (String.concat " > " (List.map string_of_int route))
  | Sixes sixes ->
      let show (c, (six : Stage.six)) =
        short c
        ^
        match six with
        | Not_played -> " not yet"
        | Right s -> " right, " ^ seat s
        | Wrong s -> " wrong, " ^ seat s
      in
      print_endline (String.concat " | " (List.map show sixes))

let show_ask : Stage.ask -> string = function
  | May_fly n -> Printf.sprintf "fly to %d?" n
  | Which_marker { cover; covered } ->
      Printf.sprintf "cover %d with the marker from %s?" cover
        (String.concat ", " (List.map string_of_int covered))
  | Which_tower c -> Printf.sprintf "which tower for %s?" (short c)
  | Where_to_start { card; cells } ->
      Printf.sprintf "where to start with %s: %s?" (short card)
        (String.concat ", " (List.map string_of_int cells))
  | Crocodile -> "crocodile!"

let play ?(total = 11) ?(removed = []) ?(start = 0) ?(last_deal = true)
    ?(decisions = []) number task tricks =
  let stage = Option.get (Stage.find number) in
  let challenge = Option.get (Stage.challenge stage task) in
  let progress =
    challenge.progress
      {
        tricks = List.map trick tricks;
        total_tricks = total;
        removed = List.map card removed;
        decisions;
        start;
        last_deal;
      }
  in
  show_board progress.board;
  print_endline
    (match (progress.verdict, progress.ask) with
    | Undecided _, Some ask -> "asks: " ^ show_ask ask
    | Undecided _, None -> "undecided"
    | Succeeded _, _ -> "succeeded"
    | Failed, _ -> "failed")

(** For the tasks that only look at one card, the others don't matter. *)
let first = List.map (fun c -> c ^ " h1 h2")
let second = List.map (fun c -> "h1 " ^ c ^ " h2")
let last = List.map (fun c -> "h1 h2 " ^ c)
let cards = String.split_on_char ' '

let%expect_test "Pompeii: the same type can't be side by side" =
  play 5 0 (first (cards "p1 b2 p3 b4 p5 b6 p7 b8 y9"));
  play 5 0 (first (cards "p1 b2 p3 p4"));
  (* The 8th card is beside the 1st. *)
  play 5 0 (first (cards "p1 b2 p3 b4 p5 b6 g7 p8"));
  (* On the diagonal is fine. *)
  play 5 0 (first (cards "p1 b2 g3 b4"));
  [%expect {|
    p1   |b2   |p3
    b8   |y9   |b4
    p7   |b6   |p5
    succeeded
    p1   |b2   |p3
    8    |9    |p4
    7    |6    |5
    failed
    p1   |b2   |p3
    p8   |9    |b4
    g7   |b6   |p5
    failed
    p1   |b2   |g3
    8    |9    |b4
    7    |6    |5
    undecided
    |}]

let%expect_test "Pompeii: the same number can't be side by side" =
  play 5 1 (second (cards "p1 b2 g1 y2 p9"));
  play 5 1 (second (cards "p1 b1"));
  [%expect {|
    p1   |b2   |g1
    8    |9    |y2
    7    |6    |p9
    undecided
    p1   |b1   |3
    8    |9    |4
    7    |6    |5
    failed
    |}]

let%expect_test "Pompeii: at most two of each type" =
  play 5 2 (last (cards "p1 p2 b1 b2 g1 g2 y1 y2 h4"));
  play 5 2 (last (cards "p1 p2 b1 p3"));
  [%expect {|
    p1   |p2   |b1
    y2   |h4   |b2
    y1   |g2   |g1
    succeeded
    p1   |p2   |b1
    8    |9    |p3
    7    |6    |5
    failed
    |}]

let%expect_test "Africa: round trip" =
  let fly n = List.init n (fun i -> (i + 1, Stage.Fly true)) in
  play 8 0 (last [ "p4" ]);
  play 8 0 (last [ "p4" ]) ~decisions:[ (1, Fly false) ];
  (* A 9 isn't on the map, and neither is going home early. *)
  play 8 0 (last (cards "p4 p9 p1")) ~decisions:(fly 1);
  (* From 1 to 3, and then from 4 to 2 would cross that path. *)
  play 8 0 (last (cards "p3 p7 p4 p2")) ~decisions:(fly 3);
  play 8 0 (last (cards "p4 p7 p3 p6 p2 p5 p8 p1")) ~decisions:(fly 8);
  (* Too few tricks left to see everything. *)
  play 8 0 (last (cards "p9 b9 g9 y9"));
  [%expect {|
    1
    asks: fly to 4?
    1
    undecided
    1 > 4
    undecided
    1 > 3 > 7 > 4
    undecided
    1 > 4 > 7 > 3 > 6 > 2 > 5 > 8 > 1
    succeeded
    1
    failed
    |}]

let%expect_test "Mount Everest" =
  play 11 0 (first (cards "p3 p5 b2 g7 y6 p1 b1 g4"));
  play 11 0 (first (cards "p3 p3"));
  play 11 1 (first (cards "p9 b5 g3 y3"));
  play 11 2 (first (cards "p9 b8 g7 y5 p4 b2 g2 y1"));
  [%expect {|
    p3   |p5   |b2   |g7
    y6   |p1   |b1   |g4
    succeeded
    p3   |p3   |↓  |↑
    ↓  |↓  |=    |↑
    failed
    p9   |b5   |g3   |y3
    ↑  |↑  |↑  |↓
    undecided
    p9   |b8   |g7   |y5
    p4   |b2   |g2   |y1
    succeeded
    |}]

let%expect_test "Macao: three in a row" =
  play 14 0 [ "p9 p8 p2" ];
  play 14 0 [ "p9 p8 p2"; "p1 b1 g5" ];
  play 14 0 [ "p9 p8 p2"; "p1 b1 g5"; "b9 g9 y7" ];
  (* All three are out, so one has to move. *)
  let three = [ "p9 p8 p2"; "p1 b1 g5"; "b2 b3 b1" ] in
  play 14 0 (three @ [ "b9 g9 y7" ]);
  play 14 0 (three @ [ "b9 g9 y7" ]) ~decisions:[ (4, Uncover 6) ];
  play 14 0 ~total:1 [ "p1 p2 p3" ];
  play 14 0 ~total:1 [ "p1 p2 p5" ];
  [%expect {|
    (19) |7    |25
    24   |18   |6
    10   |4    |23
    undecided
    (19) |(7)  |25
    24   |18   |6
    10   |4    |23
    undecided
    (19) |(7)  |(25)
    24   |18   |6
    10   |4    |23
    succeeded
    (19) |(7)  |25
    24   |18   |(6)
    10   |4    |23
    asks: cover 25 with the marker from 19, 7, 6?
    (19) |(7)  |(25)
    24   |18   |6
    10   |4    |23
    succeeded
    19   |7    |25
    24   |18   |(6)
    10   |4    |23
    failed
    19   |7    |25
    24   |18   |6
    10   |4    |23
    failed
    |}]

let%expect_test "Machu Picchu" =
  play 16 0 (first (cards "p9 p5 p8 b5 b9 b8 g5 g8 g9"));
  play 16 0 (first (cards "p9 b8 g4"));
  play 16 1 (last (cards "p1 b1 g2 y3"));
  play 16 1 (last (cards "p1 b1 g2 y2"));
  play 16 1 (last (cards "p1 b1 g1"));
  play 16 2 (second (cards "p1 b2 p3 g4 b5 y6 b7 g8 h1"));
  (* Corner to corner counts here. *)
  play 16 2 (second (cards "p1 b2 g3 b4"));
  [%expect {|
    p9   |p5   |p8
    g8   |g9   |b5
    g5   |b8   |b9
    succeeded
    p9   |b8   |g4
    8    |9    |4
    7    |6    |5
    failed
    p1   |b1   |g2
    8    |9    |y3
    7    |6    |5
    undecided
    p1   |b1   |g2
    8    |9    |y2
    7    |6    |5
    failed
    p1   |b1   |g1
    8    |9    |4
    7    |6    |5
    failed
    p1   |b2   |p3
    g8   |h1   |g4
    b7   |y6   |b5
    succeeded
    p1   |b2   |g3
    8    |9    |b4
    7    |6    |5
    failed
    |}]

let%expect_test "Amazon" =
  play 19 0 ~total:13 [ "g1 g2 p3" ];
  play 19 0 ~total:13 [ "g1 g2 g3" ];
  play 19 0 ~total:13 [ "g1 g2 g3" ] ~decisions:[ (1, Reveal (card "g2")) ];
  play 19 0 ~total:13 [ "g1 g5 p3"; "g3 p1 p2" ]
    ~decisions:[ (2, Reveal (card "p1")) ];
  (* Going past the dock counts, and so does starting further on. *)
  play 19 0 ~total:13 ~start:15 [ "g1 g2 g3" ];
  (* The first deal can run out, but not the second. *)
  play 19 0 ~total:1 ~last_deal:false [ "p1 p2 p3" ];
  play 19 0 ~total:1 [ "p1 p2 p3" ];
  (* Staying put on a crocodile isn't landing on one. *)
  play 19 0 ~total:13 ~start:3 [ "p1 p2 p3" ];
  [%expect {|
    ★  |     |HERE |Croc |     |Croc
    Croc |     |     |Croc |Croc |
    Croc |     |Croc |     |Croc |Dock
    undecided
    ★  |     |     |HERE |     |Croc
    Croc |     |     |Croc |Croc |
    Croc |     |Croc |     |Croc |Dock
    asks: crocodile!
    ★  |     |     |HERE |     |Croc
    Croc |     |     |Croc |Croc |
    Croc |     |Croc |     |Croc |Dock
    failed
    ★  |     |     |HERE |     |Croc
    Croc |     |     |Croc |Croc |
    Croc |     |Croc |     |Croc |Dock
    undecided
    ★  |     |     |Croc |     |Croc
    Croc |     |     |Croc |Croc |
    Croc |     |Croc |     |Croc |HERE
    succeeded
    HERE |     |     |Croc |     |Croc
    Croc |     |     |Croc |Croc |
    Croc |     |Croc |     |Croc |Dock
    undecided
    HERE |     |     |Croc |     |Croc
    Croc |     |     |Croc |Croc |
    Croc |     |Croc |     |Croc |Dock
    failed
    ★  |     |     |HERE |     |Croc
    Croc |     |     |Croc |Croc |
    Croc |     |Croc |     |Croc |Dock
    undecided
    |}]

let%expect_test "Route 66" =
  play 20 0 ~total:13 [ "p1 p6 p3"; "b1 g6 b2" ];
  play 20 0 ~total:13 [ "p1 p2 p6" ];
  play 20 1 ~total:13 [ "p1 p6 p3" ];
  play 20 1 ~total:13 [ "p6 p7 p3" ];
  play 20 2 ~total:13 [ "p1 p6 p3"; "b1 b6 b2" ];
  play 20 2 ~total:13 [ "p1 p6 p3"; "b6 b1 b2" ];
  (* A 6 that never gets played. *)
  play 20 2 ~total:2 [ "p6 b6 g6"; "p1 p2 p3" ];
  [%expect {|
    p6 right, Bo | b6 not yet | g6 right, Cy | y6 not yet
    undecided
    p6 wrong, Cy | b6 not yet | g6 not yet | y6 not yet
    failed
    p6 right, Bo | b6 not yet | g6 not yet | y6 not yet
    undecided
    p6 wrong, Bo | b6 not yet | g6 not yet | y6 not yet
    failed
    p6 right, Bo | b6 right, Bo | g6 not yet | y6 not yet
    undecided
    p6 right, Bo | b6 wrong, Ann | g6 not yet | y6 not yet
    failed
    p6 right, Ann | b6 right, Ann | g6 right, Ann | y6 not yet
    failed
    |}]

let%expect_test "Chicago" =
  play 20 3 ~total:2 [ "p1 p2 p3"; "p6 b6 g6" ];
  play 20 3 ~total:3 [ "p1 p2 p3"; "p6 b1 b2" ];
  [%expect {|
    p6 right, Ann | b6 right, Ann | g6 right, Ann | y6 not yet
    succeeded
    p6 wrong, Ann | b6 not yet | g6 not yet | y6 not yet
    failed
    |}]

let%expect_test "London: Tate Gallery" =
  play 23 0 (first (cards "b1 y2 g3 p4 b5 y6 g7 h1 g9"));
  play 23 0 (first (cards "p1 y2 b3"));
  [%expect {|
    b1   |y2   |g3
    p4   |b5   |y6
    g7   |h1   |g9
    succeeded
    p1   |y2   |b3
    P    |B    |Y
    P/G  |H    |G
    failed
    |}]

let%expect_test "London: Tower Bridge" =
  play 23 1 (second [ "p3" ]);
  play 23 1 (second (cards "p3 p5")) ~decisions:[ (1, Tower 1) ];
  play 23 1
    (second (cards "p3 p5 b4"))
    ~decisions:[ (1, Tower 1); (2, Tower 0) ];
  play 23 1
    (second (cards "p3 p5 b2"))
    ~decisions:[ (1, Tower 1); (2, Tower 0) ];
  [%expect {|
    ★  |↑  |↑  |↑  |
    ★  |↑  |↑  |↑  |↑
    asks: which tower for p3?
    ★  |↑  |↑  |↑  |
    p3   |↑  |↑  |↑  |↑
    asks: which tower for p5?
    p5   |↑  |↑  |↑  |
    p3   |b4   |↑  |↑  |↑
    undecided
    p5   |↑  |↑  |↑  |
    p3   |↑  |↑  |↑  |↑
    failed
    |}]

let%expect_test "London: Big Ben" =
  play 23 2 (first [ "b2" ]);
  play 23 2 (first [ "b2"; "p8"; "g3" ]) ~decisions:[ (1, Start 2) ];
  play 23 2 (first [ "b2"; "p8"; "g4" ]) ~decisions:[ (1, Start 2) ];
  play 23 2
    (first (cards "b2 p8 g3 y5 g6 y1 b9 b4 p1"))
    ~decisions:[ (1, Start 2) ];
  (* The Pink 8 can't reach a corner any more. *)
  play 23 2 [ "b2 p8 b1" ];
  play 23 2 ~removed:[ "p8" ] [];
  [%expect {|
    ◇  |1    |2    |◇
    9    |     |     |3
    ◇  |6    |     |◇
    asks: where to start with b2: 0, 2, 3, 5, 7?
    ◇  |1    |b2   |p8
    9    |     |     |g3
    ◇  |6    |     |◇
    undecided
    ◇  |1    |b2   |p8
    9    |     |     |g4
    ◇  |6    |     |◇
    failed
    b4   |p1   |b2   |p8
    b9   |     |     |g3
    y1   |g6   |     |y5
    succeeded
    ◇  |1    |2    |◇
    9    |     |     |3
    ◇  |6    |     |◇
    failed
    ◇  |1    |2    |◇
    9    |     |     |3
    ◇  |6    |     |◇
    failed
    |}]

let%expect_test "Catacombs" =
  play 25 0 (first (cards "b2 g5 p6 b2 y1 g1 b3 g4 y2"));
  play 25 0 (first (cards "b2 g4"));
  play 25 0 (first (cards "b2 g5 b6"));
  [%expect {|
    b2   |g5   |p6
    b2   |y1   |g1
    b3   |g4   |y2
    succeeded
    b2   |g4   |P↑
    ↓4+|Y↓ |=
    B↑ |G↑ |Y↓
    failed
    b2   |g5   |b6
    ↓4+|Y↓ |=
    B↑ |G↑ |Y↓
    failed
    |}]

let%expect_test "attempts and scores" =
  let show number attempts =
    let stage = Option.get (Stage.find number) in
    let s = Stage.standing stage attempts in
    let outcome : Stage.outcome -> string = function
      | Open n -> Printf.sprintf "open, %d failed" n
      | Done_in n -> Printf.sprintf "done in %d" n
      | Given_up -> "given up"
    in
    Printf.printf "%s | next: %s | score: %s\n"
      (String.concat "; " (List.map outcome s.outcomes))
      (match s.next with
      | Some (task, attempt) -> Printf.sprintf "task %d, attempt %d" (task + 1) attempt
      | None -> "-")
      (Option.fold ~none:"-" ~some:string_of_int s.score)
  in
  show 5 [];
  show 5 [ (0, false) ];
  show 5 [ (0, false); (0, false); (1, true) ];
  show 5 [ (0, false); (0, false); (1, true); (2, true) ];
  show 5 [ (0, true); (1, true); (2, true) ];
  show 5 [ (0, true); (1, false); (1, true); (2, true) ];
  show 5 [ (0, false); (0, false); (1, false); (1, false); (2, false); (2, false) ];
  (* Trying the first task again starts over. *)
  show 5 [ (0, true); (1, true); (2, true); (0, false) ];
  show 8 [ (0, true) ];
  show 8 [ (0, false); (0, true) ];
  show 8 [ (0, false); (0, false); (0, true) ];
  show 8 [ (0, false); (0, false); (0, false) ];
  show 20 [ (0, true); (1, false); (1, false); (2, true) ];
  show 20 [ (0, true); (1, false); (1, false); (2, true); (3, false); (3, true) ];
  [%expect {|
    open, 0 failed; open, 0 failed; open, 0 failed | next: task 1, attempt 1 | score: -
    open, 1 failed; open, 0 failed; open, 0 failed | next: task 1, attempt 2 | score: -
    given up; done in 1; open, 0 failed | next: task 3, attempt 1 | score: -
    given up; done in 1; done in 1 | next: - | score: 2
    done in 1; done in 1; done in 1 | next: - | score: -2
    done in 1; done in 2; done in 1 | next: - | score: 0
    given up; given up; given up | next: - | score: 6
    open, 1 failed; open, 0 failed; open, 0 failed | next: task 1, attempt 2 | score: -
    done in 1 | next: - | score: -2
    done in 2 | next: - | score: 0
    done in 3 | next: - | score: 2
    given up | next: - | score: 4
    done in 1; given up; done in 1; open, 0 failed | next: task 4, attempt 1 | score: 2
    done in 1; given up; done in 1; done in 2 | next: - | score: -3
    |}]
