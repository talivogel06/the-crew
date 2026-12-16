(** How each task is judged, on short made-up rounds.

    A round is written as its tricks: P, B, G, Y and H are the suits. Ann is
    the guide and leads the first trick, then whoever won the last one leads,
    and play goes Ann, Bo, Cy. The output shows who won each trick. *)

open Rules

let card s =
  let suit : Card.suit =
    match s.[0] with
    | 'P' -> Pink
    | 'B' -> Blue
    | 'G' -> Green
    | 'Y' -> Yellow
    | 'H' -> Helicopter
    | _ -> failwith ("no such suit: " ^ s)
  in
  match Card.make suit (Char.code s.[1] - Char.code '0') with
  | Some card -> card
  | None -> failwith ("no such card: " ^ s)

let ann = Seat.First
let bo = Seat.Second
let cy = Seat.Third
let name = function Seat.First -> "Ann" | Second -> "Bo" | Third -> "Cy"

let tricks round =
  let add (leader, tricks) line =
    let cards = List.map card (String.split_on_char ' ' (String.trim line)) in
    let play seat card : Trick.play = { seat; card } in
    let trick = Trick.of_plays (List.map2 play (Seat.from leader) cards) in
    (trick.winner, trick :: tricks)
  in
  if round = "" then []
  else
    String.split_on_char '/' round
    |> List.fold_left add (ann, [])
    |> snd |> List.rev

(** Judge task [number] on this round. [left] is how many tricks are still to
    be played. *)
let judge ?ghost ?(taker = ann) ?(answers = []) ?(noted = []) ?target ?hidden ?guess
    ?(left = 0) number round =
  let task = Option.get (Task.find number) in
  let tricks = tricks round in
  let noted = List.map (fun (seat, c) -> (seat, card c)) noted in
  let verdict =
    task.judge
      {
        guide = ann;
        ghost;
        takers = [ taker ];
        noted;
        target;
        answers;
        hidden = Option.map card hidden;
        guess = Option.map card guess;
        tricks;
        total_tricks = List.length tricks + left;
      }
  in
  Printf.printf "%3d  %s(%s) %s\n" number
    (if round = "" then "" else round ^ " ")
    (String.concat ", "
       (List.map (fun (t : Trick.t) -> name t.winner) tricks))
    (match verdict with
    | Undecided { points = None } -> "undecided"
    | Undecided { points = Some n } -> Printf.sprintf "undecided, %d so far" n
    | Succeeded { spaces } -> Printf.sprintf "SUCCESS, %d" spaces
    | Failed -> "failed")

let number n = Task.Number_is n
let color c = Task.Color_is c

let%expect_test "1 to 13" =
  judge 1 "B1 P2 G3";
  judge 1 "P1 B2 G3";
  judge 1 ~left:1 "P1 G2 B3";
  judge 2 "P2 P4 B5";
  judge 2 "P2 P4 H2";
  judge 3 ~answers:[ number 1 ] "P9 P1 P2 / P1 P9 P2";
  judge 3 ~answers:[ number 1 ] ~left:5 "P9 P1 P2 / P8 P3 P4";
  judge 3 ~answers:[ number 0 ] ~taker:cy "P9 P1 P2 / P1 P9 P2";
  judge 4 "P9 H2 P1";
  judge 4 "H2 H3 P1";
  judge 5 "P7 P9 P8";
  judge 5 "P8 P1 P2";
  judge 6 "P9 P1 P2 / P3 P8 P4 / P5 P7 P6";
  judge 6 "P9 P1 P2 / P3 P8 P4 / P5 P6 P7";
  judge 6 "P9 P1 P2";
  judge 7 ~target:3 "P9 P1 P2 / P8 P3 P4 / P7 P5 P6";
  judge 7 ~target:4 "P9 P1 P2 / P8 P3 P4 / P7 P5 P6";
  judge 8 ~answers:[ Player_is bo ] "G1 G9 G2";
  judge 8 ~answers:[ Player_is cy ] "G1 G9 G2";
  judge 8 ~answers:[ Player_is cy ] "G1 G9 G2 / B1 B9 B2";
  judge 8 ~answers:[ Player_is bo ] "G1 G9 G2 / G3 G8 B2 / B1 B9 G4";
  judge 9 ~target:3 "P9 P1 P2";
  judge 9 ~target:3 ~left:5 "P9 P1 P2 / P8 B1 B2";
  judge 10 ~target:4 "P9 P1 P2 / B8 B1 P3";
  judge 10 ~target:5 "P9 P1 P2";
  judge 11 "P1 B1 P2 / P3 B3 P4 / P5 B5 P6 / P7 B7 P8 / G1 Y1 G2 / G3 Y3 G4";
  judge 11 "P1 B1 G1 / P3 P4 P5";
  judge 12 "P3 P4 P5 / P6 P7 P8 / G3 G4 G5 / G6 G7 G8 / B3 B4 B5 / B6 B7 B8";
  judge 12 "P3 P4 P5 / P6 P7 P8 / G3 G4 G5 / G6 G7 G8 / B3 B4 B5 / B6 B7 B1";
  judge 13 "P1 P8 P3 / P4 H1 B9";
  judge 13 "P1 P8 P9";
  [%expect {|
     1  B1 P2 G3 (Ann) SUCCESS, 1
     1  P1 B2 G3 (Ann) failed
     1  P1 G2 B3 (Ann) undecided
     2  P2 P4 B5 (Bo) SUCCESS, 3
     2  P2 P4 H2 (Cy) failed
     3  P9 P1 P2 / P1 P9 P2 (Ann, Bo) SUCCESS, 3
     3  P9 P1 P2 / P8 P3 P4 (Ann, Ann) failed
     3  P9 P1 P2 / P1 P9 P2 (Ann, Bo) SUCCESS, 3
     4  P9 H2 P1 (Bo) SUCCESS, 2
     4  H2 H3 P1 (Bo) failed
     5  P7 P9 P8 (Bo) SUCCESS, 1
     5  P8 P1 P2 (Ann) failed
     6  P9 P1 P2 / P3 P8 P4 / P5 P7 P6 (Ann, Bo, Cy) SUCCESS, 2
     6  P9 P1 P2 / P3 P8 P4 / P5 P6 P7 (Ann, Bo, Ann) SUCCESS, 1
     6  P9 P1 P2 (Ann) failed
     7  P9 P1 P2 / P8 P3 P4 / P7 P5 P6 (Ann, Ann, Ann) SUCCESS, 3
     7  P9 P1 P2 / P8 P3 P4 / P7 P5 P6 (Ann, Ann, Ann) failed
     8  G1 G9 G2 (Bo) SUCCESS, 4
     8  G1 G9 G2 (Bo) failed
     8  G1 G9 G2 / B1 B9 B2 (Bo, Cy) failed
     8  G1 G9 G2 / G3 G8 B2 / B1 B9 G4 (Bo, Cy, Ann) SUCCESS, 4
     9  P9 P1 P2 (Ann) SUCCESS, 5
     9  P9 P1 P2 / P8 B1 B2 (Ann, Ann) failed
    10  P9 P1 P2 / B8 B1 P3 (Ann, Ann) SUCCESS, 3
    10  P9 P1 P2 (Ann) failed
    11  P1 B1 P2 / P3 B3 P4 / P5 B5 P6 / P7 B7 P8 / G1 Y1 G2 / G3 Y3 G4 (Cy, Bo, Ann, Cy, Bo, Ann) SUCCESS, 1
    11  P1 B1 G1 / P3 P4 P5 (Ann, Cy) failed
    12  P3 P4 P5 / P6 P7 P8 / G3 G4 G5 / G6 G7 G8 / B3 B4 B5 / B6 B7 B8 (Cy, Bo, Ann, Cy, Bo, Ann) SUCCESS, 1
    12  P3 P4 P5 / P6 P7 P8 / G3 G4 G5 / G6 G7 G8 / B3 B4 B5 / B6 B7 B1 (Cy, Bo, Ann, Cy, Bo, Cy) failed
    13  P1 P8 P3 / P4 H1 B9 (Bo, Cy) SUCCESS, 5
    13  P1 P8 P9 (Cy) failed
    |}]

let%expect_test "14 to 26" =
  judge 14 "P7 P1 P2";
  judge 14 "P9 P1 P2";
  judge 14 "P9 P1 B2";
  judge 15 "P1 P3 H2";
  judge 15 "P1 P3 P5";
  judge 16 ~left:3 "P1 P2 P3 / P5 P7 P8";
  judge 17 "P9 P1 P2 / P3 P8 P4 / G1 G2 G9 / B1 B9 B2 / Y1 Y2 Y9 / B3 B8 B4 / Y3 Y4 Y8";
  judge 17 "P9 P1 P2 / P3 P8 P4";
  judge 17 ~left:3 "P9 P1 P2 / P8 P3 P4";
  judge 18 "P1 P2 B3";
  judge 18 "B1 P2 P3";
  judge 19 "P1 G2 Y3 / B1 G3 Y4";
  judge 19 "P1 G2 B3";
  judge 20 "P1 Y2 H3 / B1 G2 Y3";
  judge 20 "P1 Y2 G3";
  judge 21 ~taker:bo "P9 P1 P2 / P3 P8 P4";
  judge 21 ~taker:bo ~left:4 "P9 P1 P2 / P3 P4 P8";
  judge 21 ~taker:bo "P1 P9 P2 / B1 B2 B9";
  judge 22 "Y9 Y4 Y1 / P1 P9 P2";
  judge 22 "P1 P9 P2 / Y1 Y2 Y9";
  judge 22 ~left:3 "Y1 Y4 Y2";
  judge 22 ~left:3 "P9 P1 P2";
  judge 23 "P1 P2 P5 / P3 P4 P6";
  judge 23 "P3 P4 P6";
  judge 24 ~left:2 "P1 P2 P3 / P4 P4 P5";
  judge 25 "P1 P2 P3 / P4 P6 P7";
  judge 25 "P1 P3 P5";
  judge 26 "P1 P3 P2";
  judge 26 "P1 P2 P3";
  judge 26 "P3 P2 B3";
  [%expect {|
    14  P7 P1 P2 (Ann) SUCCESS, 3
    14  P9 P1 P2 (Ann) failed
    14  P9 P1 B2 (Ann) SUCCESS, 3
    15  P1 P3 H2 (Cy) SUCCESS, 6
    15  P1 P3 P5 (Cy) failed
    16  P1 P2 P3 / P5 P7 P8 (Cy, Bo) undecided, -7 so far
    17  P9 P1 P2 / P3 P8 P4 / G1 G2 G9 / B1 B9 B2 / Y1 Y2 Y9 / B3 B8 B4 / Y3 Y4 Y8 (Ann, Bo, Ann, Bo, Ann, Bo, Ann) SUCCESS, 4
    17  P9 P1 P2 / P3 P8 P4 (Ann, Bo) SUCCESS, 4
    17  P9 P1 P2 / P8 P3 P4 (Ann, Ann) failed
    18  P1 P2 B3 (Bo) SUCCESS, 3
    18  B1 P2 P3 (Ann) failed
    19  P1 G2 Y3 / B1 G3 Y4 (Ann, Ann) SUCCESS, 1
    19  P1 G2 B3 (Ann) failed
    20  P1 Y2 H3 / B1 G2 Y3 (Cy, Cy) SUCCESS, 1
    20  P1 Y2 G3 (Ann) failed
    21  P9 P1 P2 / P3 P8 P4 (Ann, Bo) SUCCESS, 3
    21  P9 P1 P2 / P3 P4 P8 (Ann, Cy) failed
    21  P1 P9 P2 / B1 B2 B9 (Bo, Ann) failed
    22  Y9 Y4 Y1 / P1 P9 P2 (Ann, Bo) SUCCESS, 6
    22  P1 P9 P2 / Y1 Y2 Y9 (Bo, Ann) failed
    22  Y1 Y4 Y2 (Bo) failed
    22  P9 P1 P2 (Ann) failed
    23  P1 P2 P5 / P3 P4 P6 (Cy, Bo) SUCCESS, 1
    23  P3 P4 P6 (Cy) failed
    24  P1 P2 P3 / P4 P4 P5 (Cy, Bo) undecided, -8 so far
    25  P1 P2 P3 / P4 P6 P7 (Cy, Bo) SUCCESS, 3
    25  P1 P3 P5 (Cy) failed
    26  P1 P3 P2 (Bo) SUCCESS, 3
    26  P1 P2 P3 (Cy) failed
    26  P3 P2 B3 (Ann) failed
    |}]

let%expect_test "27 to 40" =
  judge 27 ~left:4 "P1 P5 P6 / P2 P7 P8 / P4 P5 P6";
  judge 27 ~left:4
    "P1 B1 G1 / P2 B2 G2 / P3 B3 G3 / P4 B4 G4 / P5 B5 G5 / P6 B6 G6 / P7 B7 \
     G7 / P8 B8 G8 / P9 B9 G9";
  judge 27 ~left:4 "P1 B1 G1 / P2 B2 G2 / P3 B3 G3";
  judge 28 "G9 G1 Y2 / P1 P9 P2";
  judge 28 "G9 Y1 Y2";
  judge 29 ~answers:[ number 1; number 0; number 2 ] "P9 P1 P2 / P3 P8 P4";
  judge 29 ~left:1 ~answers:[ number 1; number 0; number 2 ] "P9 P1 P2";
  judge 29 ~answers:[ number 0; number 1; number 1 ] "P9 P1 P2";
  judge 30 "P1 P2 P3 / P4 P1 P2 / P5 P1 P2 / P6 P1 P2";
  judge 30 "P4 P1 P2 / P5 P1 P2 / P6 P1 P2";
  judge 30 "P1 P2 P3 / P4 P1 P2 / P5 B5 P2 / P6 P1 P2";
  judge 31 ~answers:[ number 3; number 1; number 0 ] "P9 P1 P2";
  judge 32 ~taker:bo ~answers:[ number 2 ] "Y1 Y9 P2";
  judge 32 ~taker:bo ~answers:[ number 1 ] ~left:3 "Y1 Y9 P2";
  judge 33 "B1 P9 P2";
  judge 33 "P1 P9 P2";
  judge 34 "Y1 B9 G9 / P1 H1 B2";
  judge 34 "G1 P9 P8";
  judge 35 "P9 P1 P2 / P8 P3 P4 / P5 P7 P6";
  judge 35 "P1 P2 P9 / P3 P4 P8";
  judge 36 "P1 P2 P9 / P8 P3 P4 / B1 B2 B9 / B8 B3 B4";
  judge 36 ~taker:bo "P1 P9 P2 / B1 B2 B9 / G1 G2 G9 / G8 G3 G4";
  judge 36 ~taker:bo
    "P1 P9 P2 / B1 B2 B9 / G1 G9 G2 / G3 G4 G8 / Y1 Y9 Y2";
  judge 36 ~taker:bo "P1 P9 P2 / B1 B2 B9 / G1 G2 G9";
  judge 37 ~answers:[ color Pink; number 1 ] "P1 B2 H1 / B1 P9 B3 / P2 H2 Y1";
  judge 37 ~answers:[ color Pink; number 1 ] "P1 H1 B2 / B1 H2 P2";
  judge 37 ~answers:[ color Pink; number 0 ] "P9 P1 P2";
  judge 38 "P1 P9 P2 / B1 B9 B2";
  judge 38 "P9 P1 P2";
  judge 39 "B1 B2 P3";
  judge 39 "B1 B2 B3";
  judge 40 "P9 B1 G1 / Y1 Y9 Y2";
  judge 40 ~left:2 "P9 B1 G1 / Y9 Y1 Y2";
  [%expect {|
    27  P1 P5 P6 / P2 P7 P8 / P4 P5 P6 (Cy, Bo, Ann) failed
    27  P1 B1 G1 / P2 B2 G2 / P3 B3 G3 / P4 B4 G4 / P5 B5 G5 / P6 B6 G6 / P7 B7 G7 / P8 B8 G8 / P9 B9 G9 (Ann, Ann, Ann, Ann, Ann, Ann, Ann, Ann, Ann) SUCCESS, 3
    27  P1 B1 G1 / P2 B2 G2 / P3 B3 G3 (Ann, Ann, Ann) undecided, -3 so far
    28  G9 G1 Y2 / P1 P9 P2 (Ann, Bo) SUCCESS, 1
    28  G9 Y1 Y2 (Ann) failed
    29  P9 P1 P2 / P3 P8 P4 (Ann, Bo) SUCCESS, 1
    29  P9 P1 P2 (Ann) undecided
    29  P9 P1 P2 (Ann) failed
    30  P1 P2 P3 / P4 P1 P2 / P5 P1 P2 / P6 P1 P2 (Cy, Cy, Cy, Cy) SUCCESS, 1
    30  P4 P1 P2 / P5 P1 P2 / P6 P1 P2 (Ann, Ann, Ann) failed
    30  P1 P2 P3 / P4 P1 P2 / P5 B5 P2 / P6 P1 P2 (Cy, Cy, Cy, Cy) failed
    31  P9 P1 P2 (Ann) SUCCESS, 2
    32  Y1 Y9 P2 (Bo) SUCCESS, 3
    32  Y1 Y9 P2 (Bo) failed
    33  B1 P9 P2 (Ann) SUCCESS, 2
    33  P1 P9 P2 (Bo) failed
    34  Y1 B9 G9 / P1 H1 B2 (Ann, Bo) SUCCESS, 6
    34  G1 P9 P8 (Ann) failed
    35  P9 P1 P2 / P8 P3 P4 / P5 P7 P6 (Ann, Ann, Bo) SUCCESS, 3
    35  P1 P2 P9 / P3 P4 P8 (Cy, Bo) failed
    36  P1 P2 P9 / P8 P3 P4 / B1 B2 B9 / B8 B3 B4 (Cy, Cy, Bo, Bo) failed
    36  P1 P9 P2 / B1 B2 B9 / G1 G2 G9 / G8 G3 G4 (Bo, Ann, Cy, Cy) failed
    36  P1 P9 P2 / B1 B2 B9 / G1 G9 G2 / G3 G4 G8 / Y1 Y9 Y2 (Bo, Ann, Bo, Ann, Bo) SUCCESS, 3
    36  P1 P9 P2 / B1 B2 B9 / G1 G2 G9 (Bo, Ann, Cy) failed
    37  P1 B2 H1 / B1 P9 B3 / P2 H2 Y1 (Cy, Bo, Cy) failed
    37  P1 H1 B2 / B1 H2 P2 (Bo, Cy) SUCCESS, 3
    37  P9 P1 P2 (Ann) SUCCESS, 3
    38  P1 P9 P2 / B1 B9 B2 (Bo, Cy) SUCCESS, 3
    38  P9 P1 P2 (Ann) failed
    39  B1 B2 P3 (Bo) SUCCESS, 2
    39  B1 B2 B3 (Cy) failed
    40  P9 B1 G1 / Y1 Y9 Y2 (Ann, Bo) SUCCESS, 3
    40  P9 B1 G1 / Y9 Y1 Y2 (Ann, Ann) failed
    |}]

let%expect_test "41 to 55" =
  judge 41 "Y9 P1 P2 / P3 P9 Y1 / Y2 Y8 P4";
  judge 41 "Y9 Y1 Y2";
  judge 42 "P9 G1 G2 / P8 P1 P2";
  judge 42 "P9 P1 G2";
  judge 42 ~left:3 "G9 P1 P2";
  judge 43 "P1 B2 P3";
  judge 43 "B1 P2 P3";
  judge 44 "P1 B2 P3";
  judge 44 "P1 P2 B3";
  judge 45 "P1 B9 H1 / P2 H2 B1";
  judge 45 "P9 P1 P2";
  judge 46 "P1 H1 P2";
  judge 46 "P1 P2 H1";
  judge 47 "P1 P2 H1";
  judge 47 "P1 H1 P2";
  judge 48 ~taker:bo ~noted:[ (bo, "P1") ] "P1 P9 P2";
  judge 48 ~taker:bo ~noted:[ (bo, "P1") ] ~left:5 "P9 P8 P1";
  judge 48 ~taker:bo ~noted:[ (bo, "P1") ] "P9 P8 P2";
  judge 49 "Y9 P1 P2 / P3 P9 Y1 / G1 G9 G2";
  judge 49 "Y9 P1 P2";
  judge 50 ~left:2 "P9 P1 B1 / G9 G1 Y1 / H4 H1 P2";
  judge 50 ~left:2 "P1 P9 P2";
  judge 50 "P9 P1 B1 / G9 G1 Y1";
  judge 51 "G9 G7 P2 / Y9 Y1 Y2";
  judge 51 ~left:4 "G1 G7 G2";
  judge 52 "P9 H2 P1";
  judge 52 "B9 H2 B1 / P1 P2 H3";
  judge 53 ~noted:[ (ann, "P1"); (ann, "B1") ] "P9 P1 B1";
  judge 53 ~left:1 ~noted:[ (ann, "P1"); (ann, "B1") ] "P9 P1 P2";
  judge 53 ~left:1 ~noted:[ (ann, "P1"); (ann, "B1") ] "P9 P1 P2 / B2 B9 B1";
  judge 54 ~answers:[ number 1; number 1; number 0 ] "P9 P1 P2 / P3 P8 P4";
  judge 54 ~answers:[ number 1; number 0; number 1 ] "P9 P1 P2 / P3 P8 P4";
  judge 55 ~answers:[ number 1; number 0; number 1 ] "P9 P1 P2 / P3 P8 P4";
  judge 55 ~answers:[ number 1; number 1; number 0 ] "P9 P1 P2 / P3 P8 P4";
  [%expect {|
    41  Y9 P1 P2 / P3 P9 Y1 / Y2 Y8 P4 (Ann, Bo, Cy) SUCCESS, 2
    41  Y9 Y1 Y2 (Ann) failed
    42  P9 G1 G2 / P8 P1 P2 (Ann, Ann) SUCCESS, 3
    42  P9 P1 G2 (Ann) failed
    42  G9 P1 P2 (Ann) failed
    43  P1 B2 P3 (Cy) SUCCESS, 3
    43  B1 P2 P3 (Ann) failed
    44  P1 B2 P3 (Cy) SUCCESS, 6
    44  P1 P2 B3 (Bo) failed
    45  P1 B9 H1 / P2 H2 B1 (Cy, Ann) SUCCESS, 3
    45  P9 P1 P2 (Ann) failed
    46  P1 H1 P2 (Bo) SUCCESS, 2
    46  P1 P2 H1 (Cy) failed
    47  P1 P2 H1 (Cy) SUCCESS, 1
    47  P1 H1 P2 (Bo) failed
    48  P1 P9 P2 (Bo) SUCCESS, 2
    48  P9 P8 P1 (Ann) failed
    48  P9 P8 P2 (Ann) failed
    49  Y9 P1 P2 / P3 P9 Y1 / G1 G9 G2 (Ann, Bo, Cy) SUCCESS, 2
    49  Y9 P1 P2 (Ann) failed
    50  P9 P1 B1 / G9 G1 Y1 / H4 H1 P2 (Ann, Ann, Ann) SUCCESS, 3
    50  P1 P9 P2 (Bo) failed
    50  P9 P1 B1 / G9 G1 Y1 (Ann, Ann) failed
    51  G9 G7 P2 / Y9 Y1 Y2 (Ann, Ann) SUCCESS, 2
    51  G1 G7 G2 (Bo) failed
    52  P9 H2 P1 (Bo) SUCCESS, 2
    52  B9 H2 B1 / P1 P2 H3 (Bo, Ann) failed
    53  P9 P1 B1 (Ann) SUCCESS, 3
    53  P9 P1 P2 (Ann) undecided
    53  P9 P1 P2 / B2 B9 B1 (Ann, Bo) failed
    54  P9 P1 P2 / P3 P8 P4 (Ann, Bo) SUCCESS, 3
    54  P9 P1 P2 / P3 P8 P4 (Ann, Bo) failed
    55  P9 P1 P2 / P3 P8 P4 (Ann, Bo) SUCCESS, 4
    55  P9 P1 P2 / P3 P8 P4 (Ann, Bo) failed
    |}]

let%expect_test "56 to 70" =
  judge 56 "P1 P2 B2";
  judge 56 "H1 P2 B2";
  judge 57 "P9 P1 P6 / P8 P2 P7 / P5 P4 P3";
  judge 58 "B1 P2 P3 / B2 P4 P5 / B3 P6 P7 / B4 P8 P9 / B5 G1 G2";
  judge 58 "B1 B2 B3 / G1 G2 G3";
  judge 59 "G1 G9 G2 / G8 G3 G4";
  judge 59 "G1 G4 G2";
  judge 60 "B1 P9 Y9";
  judge 60 "Y1 B9 G9";
  judge 61 "G5 P1 G1";
  judge 61 "G5 P1 G2";
  judge 62 "Y9 Y4 P1";
  judge 62 "Y9 Y4 Y1";
  judge 63 "P1 P5 P2";
  judge 63 "P1 P4 P2";
  judge 64 "P1 Y4 Y2";
  judge 64 "Y1 P4 P2";
  judge 65 "P1 B4 H2";
  judge 65 "P1 B4 G2";
  judge 66 "P9 B1 G1 / H3 H1 Y1";
  judge 66 "P9 B1 G1 / P8 Y1 P2";
  judge 66 "P1 P9 P2";
  judge 67 ~left:3
    "P1 P3 P4 / P2 P5 P6 / B1 B3 B4 / B2 B5 B6 / G1 G3 G4 / G2 G5 G6 / Y1 Y3 \
     Y4 / Y2 Y5 Y6 / H1 H3 P7 / H2 H4 P8";
  judge 67 ~left:3 "P1 P3 P4 / P2 P5 P6";
  judge 67 ~left:3 "P3 P4 P5";
  judge 68 "P9 P1 P2 / B9 B1 B2 / G9 G1 G2 / Y9 Y1 Y2";
  judge 68 "P9 B1 G2 / Y9 P1 P2";
  judge 69 ~noted:[ (ann, "P1"); (bo, "B1") ] "P9 P1 P2 / B2 B9 B1";
  judge 69 ~noted:[ (ann, "P1"); (bo, "B1") ] ~left:2 "P9 P1 B1";
  judge 70 "P9 P1 P2 / P3 P8 P4";
  judge 70 "P9 P1 P2 / P8 P3 P4";
  [%expect {|
    56  P1 P2 B2 (Bo) SUCCESS, 2
    56  H1 P2 B2 (Ann) failed
    57  P9 P1 P6 / P8 P2 P7 / P5 P4 P3 (Ann, Ann, Ann) SUCCESS, 2
    58  B1 P2 P3 / B2 P4 P5 / B3 P6 P7 / B4 P8 P9 / B5 G1 G2 (Ann, Ann, Ann, Ann, Ann) SUCCESS, 1
    58  B1 B2 B3 / G1 G2 G3 (Cy, Bo) failed
    59  G1 G9 G2 / G8 G3 G4 (Bo, Bo) SUCCESS, 2
    59  G1 G4 G2 (Bo) failed
    60  B1 P9 Y9 (Ann) SUCCESS, 6
    60  Y1 B9 G9 (Ann) failed
    61  G5 P1 G1 (Ann) SUCCESS, 1
    61  G5 P1 G2 (Ann) failed
    62  Y9 Y4 P1 (Ann) SUCCESS, 2
    62  Y9 Y4 Y1 (Ann) failed
    63  P1 P5 P2 (Bo) SUCCESS, 3
    63  P1 P4 P2 (Bo) failed
    64  P1 Y4 Y2 (Ann) SUCCESS, 2
    64  Y1 P4 P2 (Ann) failed
    65  P1 B4 H2 (Cy) SUCCESS, 2
    65  P1 B4 G2 (Ann) failed
    66  P9 B1 G1 / H3 H1 Y1 (Ann, Ann) SUCCESS, 5
    66  P9 B1 G1 / P8 Y1 P2 (Ann, Ann) failed
    66  P1 P9 P2 (Bo) failed
    67  P1 P3 P4 / P2 P5 P6 / B1 B3 B4 / B2 B5 B6 / G1 G3 G4 / G2 G5 G6 / Y1 Y3 Y4 / Y2 Y5 Y6 / H1 H3 P7 / H2 H4 P8 (Cy, Bo, Ann, Cy, Bo, Ann, Cy, Bo, Cy, Ann) SUCCESS, 2
    67  P1 P3 P4 / P2 P5 P6 (Cy, Bo) undecided
    67  P3 P4 P5 (Cy) failed
    68  P9 P1 P2 / B9 B1 B2 / G9 G1 G2 / Y9 Y1 Y2 (Ann, Ann, Ann, Ann) SUCCESS, 2
    68  P9 B1 G2 / Y9 P1 P2 (Ann, Ann) failed
    69  P9 P1 P2 / B2 B9 B1 (Ann, Bo) SUCCESS, 3
    69  P9 P1 B1 (Ann) failed
    70  P9 P1 P2 / P3 P8 P4 (Ann, Bo) SUCCESS, 2
    70  P9 P1 P2 / P8 P3 P4 (Ann, Ann) failed
    |}]

let%expect_test "71 to 85" =
  judge 71 ~answers:[ color Pink ] "P9 P1 P2 / B1 B9 B2";
  judge 71 ~answers:[ color Pink ] ~left:3 "B1 B9 P2";
  judge 72 "P9 P1 P2 / P3 P8 P4 / B1 B9 B2 / G1 G9 G2";
  judge 72 ~left:3 "P1 P9 P2 / B9 B1 B2";
  judge 73 "P9 P5 P2";
  judge 73 "P9 P5 B5";
  judge 74 ~answers:[ color Pink; color Blue; color Green ] "B9 Y1 G2";
  judge 74 ~answers:[ color Pink; color Blue; color Green ] ~left:3 "P9 Y1 G2";
  judge 75 "P9 B1 G1 / Y9 P1 P2 / P3 H1 B2 / G2 Y1 H2";
  judge 75
    "P9 B1 G1 / Y9 P1 P2 / P3 P8 Y1 / G9 B2 B3 / P4 P7 Y2 / G8 B4 B5";
  judge 76 "P7 P1 P2 / P3 P8 H1";
  judge 76 "P6 P1 P2";
  judge 77 "P9 P8 P7 / B9 B8 G1";
  judge 77 "P9 B8 G7";
  judge 78 "P9 B1 Y1";
  judge 78 "P9 P1 B1";
  judge 79 "P3 P1 P2 / P6 P4 P5 / P9 P7 P8 / B3 B1 B2 / B6 B4 B5";
  judge 79 "P3 P1 P2 / P6 P4 P5 / P8 P7 B8 / B3 B1 B2 / B6 B4 B5";
  judge 80 "P9 B1 G1 / Y9 Y1 Y2";
  judge 80 "P9 B1 G1 / Y1 Y9 Y2";
  judge 81 "P1 P2 P3 / P5 P6 P7";
  judge 81 "P5 P6 H4";
  judge 82 "P1 P9 P2 / P3 P4 P8 / B1 B9 B2";
  judge 82 ~left:3 "P9 P1 P2 / P8 P3 P4";
  judge 83 ~left:3 "P3 P1 P2 / P5 B6 H4 / P1 P1 P2 / P1 P2 P4";
  judge 84 ~left:3 "P1 P2 P3 / P1 P3 P2 / P1 B1 P2";
  judge 85 ~left:3 "P1 P9 P2 / P3 P8 P4 / P5 P7 P6 / P9 P1 P2 / P1 P9 P2";
  judge 85 ~left:3 "P1 P9 P2 / P3 P8 P4 / P5 P7 P6";
  judge 85 ~left:3
    "P1 P9 P2 / P3 P8 P4 / P5 P7 P6 / B1 B9 B2 / B3 B8 B4 / B5 B7 B6 / G1 G9 \
     G2 / G8 G3 G4";
  [%expect {|
    71  P9 P1 P2 / B1 B9 B2 (Ann, Bo) SUCCESS, 4
    71  B1 B9 P2 (Bo) failed
    72  P9 P1 P2 / P3 P8 P4 / B1 B9 B2 / G1 G9 G2 (Ann, Bo, Cy, Ann) SUCCESS, 5
    72  P1 P9 P2 / B9 B1 B2 (Bo, Bo) failed
    73  P9 P5 P2 (Ann) SUCCESS, 1
    73  P9 P5 B5 (Ann) failed
    74  B9 Y1 G2 (Ann) SUCCESS, 4
    74  P9 Y1 G2 (Ann) failed
    75  P9 B1 G1 / Y9 P1 P2 / P3 H1 B2 / G2 Y1 H2 (Ann, Ann, Bo, Ann) failed
    75  P9 B1 G1 / Y9 P1 P2 / P3 P8 Y1 / G9 B2 B3 / P4 P7 Y2 / G8 B4 B5 (Ann, Ann, Bo, Bo, Cy, Cy) SUCCESS, 3
    76  P7 P1 P2 / P3 P8 H1 (Ann, Cy) SUCCESS, 2
    76  P6 P1 P2 (Ann) failed
    77  P9 P8 P7 / B9 B8 G1 (Ann, Ann) SUCCESS, 2
    77  P9 B8 G7 (Ann) failed
    78  P9 B1 Y1 (Ann) SUCCESS, 3
    78  P9 P1 B1 (Ann) failed
    79  P3 P1 P2 / P6 P4 P5 / P9 P7 P8 / B3 B1 B2 / B6 B4 B5 (Ann, Ann, Ann, Ann, Ann) SUCCESS, 1
    79  P3 P1 P2 / P6 P4 P5 / P8 P7 B8 / B3 B1 B2 / B6 B4 B5 (Ann, Ann, Ann, Ann, Ann) failed
    80  P9 B1 G1 / Y9 Y1 Y2 (Ann, Ann) SUCCESS, 1
    80  P9 B1 G1 / Y1 Y9 Y2 (Ann, Bo) failed
    81  P1 P2 P3 / P5 P6 P7 (Cy, Bo) SUCCESS, 1
    81  P5 P6 H4 (Cy) failed
    82  P1 P9 P2 / P3 P4 P8 / B1 B9 B2 (Bo, Ann, Bo) SUCCESS, 3
    82  P9 P1 P2 / P8 P3 P4 (Ann, Ann) failed
    83  P3 P1 P2 / P5 B6 H4 / P1 P1 P2 / P1 P2 P4 (Ann, Cy, Bo, Ann) undecided, -2 so far
    84  P1 P2 P3 / P1 P3 P2 / P1 B1 P2 (Cy, Ann, Cy) undecided, -6 so far
    85  P1 P9 P2 / P3 P8 P4 / P5 P7 P6 / P9 P1 P2 / P1 P9 P2 (Bo, Cy, Ann, Ann, Bo) failed
    85  P1 P9 P2 / P3 P8 P4 / P5 P7 P6 (Bo, Cy, Ann) undecided, -3 so far
    85  P1 P9 P2 / P3 P8 P4 / P5 P7 P6 / B1 B9 B2 / B3 B8 B4 / B5 B7 B6 / G1 G9 G2 / G8 G3 G4 (Bo, Cy, Ann, Bo, Cy, Ann, Bo, Bo) SUCCESS, 1
    |}]

let%expect_test "86 to 104" =
  judge 86 ~left:3 "P5 P1 P2 / P6 P1 P2";
  judge 87 ~left:3 "P1 P2 P9 / P9 P1 P2";
  judge 88 ~left:3 "P9 P1 P2 / P8 P6 P3 / H3 P1 P2";
  judge 89 ~left:3 "P1 P2 P4 / P5 P6 P7";
  judge 90 ~left:3 "P8 P1 P2 / P9 P1 P2";
  judge 91 ~answers:[ color Blue ] "B9 B1 B2";
  judge 91 ~answers:[ color Blue ] "B1 B9 P2";
  judge 92 ~answers:[ Card_is (card "P2") ] "P9 P2 P1 / B1 B9 B2 / B3 B4 B8";
  judge 92 ~answers:[ Card_is (card "P2") ] ~left:3
    "P9 P2 P1 / B1 B9 B2 / B3 B8 B4";
  judge 93 "P9 P1 P2 / P8 P3 P4 / B1 B9 B2 / B8 B3 B4";
  judge 93 ~left:3 "P9 P1 P2 / B1 B9 B2 / B3 B4 B8";
  judge 94 "B9 B8 Y5";
  judge 94 ~left:3 "B1 B8 Y1";
  judge 95 ~answers:[ color Green ] "P1 P2 P3 / G1 G2 G3";
  judge 95 ~answers:[ color Green ] "G1 G2 H3";
  judge 96 ~hidden:"P4" "P1 P2 P3";
  judge 96 ~hidden:"P4" ~guess:"P4" "P1 P2 P3";
  judge 96 ~hidden:"P4" ~guess:"P5" "P1 P2 P3";
  judge 97 ~left:3 "P9 P1 P2";
  judge 97 "P9 P1 P2 / P8 P3 P4 / P7 P5 P6 / B9 B1 B2";
  judge 97 "P9 P1 B1";
  judge 98 ~left:3 "P9 P4 P2";
  judge 98 ~left:3 "P8 P4 P2";
  judge 99 ~left:3 "P9 P1 P4";
  judge 99 ~left:3 "P9 P1 P5";
  judge 100 ~left:3 "P9 B1 P5";
  judge 100 ~left:3 "P9 B1 G5";
  judge 101 ~left:3 "P9 B9 G5";
  judge 101 ~left:3 "P9 B8 G5";
  judge 102 ~target:1 "P9 P1 P2";
  judge 102 ~target:3 "P9 P1 P2";
  judge 103 "P8 P1 P2 / H3 P3 P4";
  judge 103 "P9 P1 P2";
  judge 104 "P1 H3 P3";
  judge 104 "H1 P1 P3";
  [%expect {|
     86  P5 P1 P2 / P6 P1 P2 (Ann, Ann) undecided, -4 so far
     87  P1 P2 P9 / P9 P1 P2 (Cy, Cy) undecided, -5 so far
     88  P9 P1 P2 / P8 P6 P3 / H3 P1 P2 (Ann, Ann, Ann) undecided, -4 so far
     89  P1 P2 P4 / P5 P6 P7 (Cy, Bo) undecided, -3 so far
     90  P8 P1 P2 / P9 P1 P2 (Ann, Ann) undecided, -6 so far
     91  B9 B1 B2 (Ann) SUCCESS, 3
     91  B1 B9 P2 (Bo) failed
     92  P9 P2 P1 / B1 B9 B2 / B3 B4 B8 (Ann, Bo, Ann) failed
     92  P9 P2 P1 / B1 B9 B2 / B3 B8 B4 (Ann, Bo, Cy) undecided
     93  P9 P1 P2 / P8 P3 P4 / B1 B9 B2 / B8 B3 B4 (Ann, Ann, Bo, Bo) SUCCESS, 2
     93  P9 P1 P2 / B1 B9 B2 / B3 B4 B8 (Ann, Bo, Ann) failed
     94  B9 B8 Y5 (Ann) SUCCESS, 2
     94  B1 B8 Y1 (Bo) failed
     95  P1 P2 P3 / G1 G2 G3 (Cy, Bo) SUCCESS, 1
     95  G1 G2 H3 (Cy) failed
     96  P1 P2 P3 (Cy) undecided
     96  P1 P2 P3 (Cy) SUCCESS, 4
     96  P1 P2 P3 (Cy) failed
     97  P9 P1 P2 (Ann) undecided, -2 so far
     97  P9 P1 P2 / P8 P3 P4 / P7 P5 P6 / B9 B1 B2 (Ann, Ann, Ann, Ann) SUCCESS, 1
     97  P9 P1 B1 (Ann) failed
     98  P9 P4 P2 (Ann) undecided, -1 so far
     98  P8 P4 P2 (Ann) failed
     99  P9 P1 P4 (Ann) undecided, -2 so far
     99  P9 P1 P5 (Ann) failed
    100  P9 B1 P5 (Ann) undecided, -3 so far
    100  P9 B1 G5 (Ann) failed
    101  P9 B9 G5 (Ann) undecided, -1 so far
    101  P9 B8 G5 (Ann) failed
    102  P9 P1 P2 (Ann) SUCCESS, 4
    102  P9 P1 P2 (Ann) failed
    103  P8 P1 P2 / H3 P3 P4 (Ann, Ann) SUCCESS, 5
    103  P9 P1 P2 (Ann) failed
    104  P1 H3 P3 (Bo) SUCCESS, 4
    104  H1 P1 P3 (Ann) failed
    |}]

(* The tasks that change when Bo is Ghost, which makes Cy the scout. *)
let%expect_test "with Ghost" =
  let judge = judge ~ghost:bo in
  let sure = [ color Pink; number 2 ] in
  judge 37 ~answers:sure "P9 B1 P1 / B2 B3 B9 / P8 P2 G1";
  judge 37 ~answers:sure "P9 B1 P1 / G2 G9 P2 / P3 P4 P8";
  judge 71 ~answers:[ color Pink ] "P1 P9 P2 / B1 G1 B2";
  judge 71 ~answers:[ color Pink ] ~left:3 "P1 P2 P9";
  judge 91 ~answers:[ color Blue ] ~left:3 "B9 B1 B2";
  judge 92 ~answers:[ Card_is (card "P2") ] "P9 P1 P2 / B1 B2 B9 / G1 G2 G9";
  judge 92 ~answers:[ Card_is (card "P2") ] "P9 P1 P2 / B1 B9 B2 / G9 G1 G2";
  [%expect {|
    37  P9 B1 P1 / B2 B3 B9 / P8 P2 G1 (Ann, Cy, Cy) SUCCESS, 3
    37  P9 B1 P1 / G2 G9 P2 / P3 P4 P8 (Ann, Bo, Ann) failed
    71  P1 P9 P2 / B1 G1 B2 (Bo, Ann) SUCCESS, 4
    71  P1 P2 P9 (Cy) failed
    91  B9 B1 B2 (Ann) failed
    92  P9 P1 P2 / B1 B2 B9 / G1 G2 G9 (Ann, Cy, Bo) SUCCESS, 2
    92  P9 P1 P2 / B1 B9 B2 / G9 G1 G2 (Ann, Bo, Bo) failed
    |}]
