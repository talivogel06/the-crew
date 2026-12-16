type assignment =
  | Everyone
  | Volunteer of { guide_allowed : bool }
  | Before_dealing of { players : int; cards : int }

type role =
  | Guide
  | Left_of_guide
  | Right_of_guide
  | Taker
  | First_of_pair
  | Second_of_pair
  | Helper

type with_ghost = Same | Guide_takes_it | Guide_and_scout_take_it
type ask = Number of int * int | Color | Unused_color | Neighbor | Own_card
type question = { who : role; ask : ask; secret : bool }

type answer =
  | Number_is of int
  | Color_is of Card.suit
  | Player_is of Seat.t
  | Card_is of Card.t
[@@deriving eq, show { with_path = false }, yojson]

type talkers = Anyone | Only_guide | All_but_guide | All_but_taker

type record = {
  guide : Seat.t;
  ghost : Seat.t option;
  takers : Seat.t list;
  noted : (Seat.t * Card.t) list;
  target : int option;
  answers : answer list;
  hidden : Card.t option;
  guess : Card.t option;
  tricks : Trick.t list;
  total_tricks : int;
}

type verdict =
  | Undecided of { points : int option }
  | Succeeded of { spaces : int }
  | Failed
[@@deriving eq, show { with_path = false }]

type difficulty = Standard of int | Special of int

type t = {
  number : int;
  random : bool;
  difficulty : difficulty;
  text : string;
  with_ghost : with_ghost;
  text_with_ghost : string;
  assignment : assignment;
  questions : question list;
  highest_token : int option;
  talkers : talkers;
  redeal_if_guide_has_all_helicopters : bool;
  removes_card : bool;
  judge : record -> verdict;
}

let scout ~guide ~ghost =
  Option.map
    (fun ghost ->
      if Seat.equal (Seat.left guide) ghost then Seat.right guide
      else Seat.left guide)
    ghost

let pair ~guide ~ghost =
  match scout ~guide ~ghost with
  | None -> (Seat.left guide, Seat.right guide)
  | Some scout -> (guide, scout)

let helper ~guide ~ghost =
  Option.value (scout ~guide ~ghost) ~default:(Seat.left guide)

let seat_of_role ~guide ~ghost ~takers = function
  | First_of_pair -> fst (pair ~guide ~ghost)
  | Second_of_pair -> snd (pair ~guide ~ghost)
  | Helper -> helper ~guide ~ghost
  | Guide -> guide
  | Left_of_guide -> Seat.left guide
  | Right_of_guide -> Seat.right guide
  | Taker -> (
      match takers with
      | seat :: _ -> seat
      | [] -> invalid_arg "Task.seat_of_role: nobody took the task")

(* Looking at cards *)

let colors = Card.[ Pink; Blue; Green; Yellow ]
let is suit (card : Card.t) = Card.equal_suit card.suit suit
let is_color card = not (is Helicopter card)
let value (card : Card.t) = card.value
let is_even card = value card mod 2 = 0
let is_odd card = not (is_even card)
let one_of values card = List.mem (value card) values
let count test list = List.length (List.filter test list)
let sum = List.fold_left ( + ) 0
let highest cards = List.fold_left max min_int (List.map value cards)
let lowest cards = List.fold_left min max_int (List.map value cards)
let times v cards = count (fun card -> value card = v) cards

(** Neighboring items, in order. *)
let rec pairs = function
  | a :: (b :: _ as rest) -> (a, b) :: pairs rest
  | [ _ ] | [] -> []

let rec last = function
  | [ x ] -> x
  | _ :: rest -> last rest
  | [] -> invalid_arg "Task.last"

let first = List.hd

(* Looking at tricks *)

let cards = Trick.cards
let opener trick = first (cards trick)
let closer trick = last (cards trick)
let has test trick = List.exists test (cards trick)
let won_with test trick = test (Trick.winning_card trick)

(** No two cards played one right after the other match these tests. *)
let never_in_a_row a b trick =
  not (List.exists (fun (x, y) -> a x && b y) (pairs (cards trick)))

(* Looking at a whole round *)

let is_over r = List.length r.tricks >= r.total_tricks
let left r = Seat.left r.guide
let right r = Seat.right r.guide
let neighbors r = [ left r; right r ]
let taker r =
  seat_of_role ~guide:r.guide ~ghost:r.ghost ~takers:r.takers Taker

(** The two players that some tasks are about. *)
let pair_of r =
  let first, second = pair ~guide:r.guide ~ghost:r.ghost in
  [ first; second ]
let won_by seat (trick : Trick.t) = Seat.equal trick.winner seat
let tricks_of r seat = List.filter (won_by seat) r.tricks
let tricks_won r seat = List.length (tricks_of r seat)
let cards_won r seat = List.concat_map cards (tricks_of r seat)
let count_won r seat test = count test (cards_won r seat)
let numbered r = List.mapi (fun i trick -> (i + 1, trick)) r.tricks

let numbers r =
  List.filter_map (function Number_is n -> Some n | _ -> None) r.answers

let named_colors r =
  List.filter_map (function Color_is c -> Some c | _ -> None) r.answers

(* Ways to judge a standard task *)

type state = Going | Good | Bad

(** Must hold for every trick. *)
let every test r =
  if not (List.for_all test r.tricks) then Bad
  else if is_over r then Good
  else Going

(** Must hold for at least one trick. *)
let some test r =
  if List.exists test r.tricks then Good else if is_over r then Bad else Going

(** Checked after the last trick. If it is [spoiled] before then, it has
    already failed. *)
let finally ?(spoiled = fun _ -> false) test r =
  if spoiled r then Bad
  else if not (is_over r) then Going
  else if test r then Good
  else Bad

let each_player test r = List.for_all (test r) Seat.all
let any_player test r = List.exists (test r) Seat.all

(** These amounts must be reached exactly. *)
let exactly amounts =
  finally
    ~spoiled:(fun r -> List.exists (fun (got, want) -> got > want) (amounts r))
    (fun r -> List.for_all (fun (got, want) -> got = want) (amounts r))

(** Each of these cards must be won by that player. *)
let must_win targets r =
  let won_by_another (seat, card) =
    List.exists
      (fun trick -> Card.mem card (cards trick) && not (won_by seat trick))
      r.tricks
  in
  let won (seat, card) = Card.mem card (cards_won r seat) in
  let targets = targets r in
  if List.exists won_by_another targets then Bad
  else if List.for_all won targets then Good
  else if is_over r then Bad
  else Going

let taker_wins test r =
  List.filter test Card.deck |> List.map (fun card -> (taker r, card))

(** This many tricks in a row, given whether each one counts. *)
let in_a_row n counts r =
  let longest, _ =
    List.fold_left
      (fun (longest, run) good ->
        let run = if good then run + 1 else 0 in
        (max longest run, run))
      (0, 0) (counts r)
  in
  if longest >= n then Good else if is_over r then Bad else Going

(** Nobody is ahead of anybody else by 2 or more. *)
let balanced test =
  finally (fun r ->
      let amounts = List.map (fun s -> count_won r s test) Seat.all in
      List.for_all (fun a -> List.for_all (fun b -> a - b < 2) amounts) amounts)

(** These players may not win any card of the named color. *)
let avoid_color r =
  let won seat = List.exists (fun c -> count_won r seat (is c) > 0) (named_colors r) in
  if List.exists won (pair_of r) then Bad
  else if is_over r then Good
  else Going

let standard spaces rule =
  ( Standard spaces,
    fun r ->
      match rule r with
      | Going -> Undecided { points = None }
      | Good -> Succeeded { spaces }
      | Bad -> Failed )

(* Ways to count a special task *)

type points = {
  earned : int;
  ended : bool;  (** No more can be earned, even if tricks are left. *)
  ruined : bool;
  hidden : bool;
}

let earned r earned =
  { earned; ended = is_over r; ruined = false; hidden = false }

let per_trick test r = earned r (count test r.tricks)
let per_player test r = earned r (count (test r) Seat.all)

(** Counts tricks until the first mistake. *)
let until_mistake ~limit tests r =
  let rec go n = function
    | true :: rest when n < limit -> go (n + 1) rest
    | rest -> (n, rest <> [] || n >= limit)
  in
  let n, stopped = go 0 (tests r) in
  { (earned r n) with ended = stopped || is_over r }

(** The taker may win only tricks that pass the test. *)
let taker_only test r =
  let tricks = tricks_of r (taker r) in
  {
    (earned r (List.length tricks)) with
    ruined = not (List.for_all test tricks);
  }

(** Everyone's secret prediction, in the order they were asked. *)
let predictions amount r =
  let correct seat predicted = amount r seat = predicted in
  let right = List.filter Fun.id (List.map2 correct (Seat.from r.guide) (numbers r)) in
  { (earned r (List.length right)) with hidden = true }

let special modifier rule =
  ( Special modifier,
    fun r ->
      let { earned; ended; ruined; hidden } = rule r in
      let spaces = earned + modifier in
      if ruined then Failed
      else if not ended then
        Undecided { points = (if hidden then None else Some spaces) }
      else if spaces > 0 then Succeeded { spaces }
      else Failed )

(* Questions *)

let ask ?(secret = false) who ask = { who; ask; secret }

let ask_everyone ?secret question =
  List.map
    (fun who -> ask ?secret who question)
    [ Guide; Left_of_guide; Right_of_guide ]

let tricks_range = Number (0, 13)
let cards_range = Number (0, 9)
let individual = Volunteer { guide_allowed = true }

(* The cards *)

let card ?(random = false) ?(assignment = Everyone) ?(questions = [])
    ?highest_token ?(talkers = Anyone) ?(redeal = false)
    ?(removes_card = false) ?(with_ghost = Same) ?text_with_ghost number
    (difficulty, judge) text =
  {
    number;
    random;
    difficulty;
    text;
    with_ghost;
    text_with_ghost = Option.value text_with_ghost ~default:text;
    assignment;
    questions;
    highest_token;
    talkers;
    redeal_if_guide_has_all_helicopters = redeal;
    removes_card;
    judge;
  }

let guide_tricks r =
  [ (tricks_won r r.guide, Option.value r.target ~default:0) ]

let guide_pinks r =
  [ (count_won r r.guide (is Pink), Option.value r.target ~default:0) ]

(** The highest number appears once, and beats the previous trick's. *)
let climbing r =
  let climbs (before, after) =
    let top = highest (cards after) in
    times top (cards after) = 1 && top > highest (cards before)
  in
  List.map climbs (pairs r.tricks)

let on_last_trick ?spoiled test =
  finally ?spoiled (fun r -> test (last r.tricks))

let all =
  [
    card 1
      (standard 1 (every (never_in_a_row (is Blue) (is Green))))
      "No green card right after a blue card in any trick.";
    card 2
      (standard 3 (every (fun t -> has is_odd t)))
      "No trick may be three even cards in a row.";
    card 3 ~assignment:individual
      ~questions:[ ask Taker tricks_range ]
      (standard 3
         (exactly (fun r ->
              List.map (fun n -> (tricks_won r (taker r), n)) (numbers r))))
      "Say how many tricks you will win, and win exactly that many.";
    card 4
      (standard 2
         (some (won_with (fun c -> is Helicopter c && value c = 2))))
      "Helicopter 2 must win a trick.";
    card 5
      (standard 1 (every (fun t -> not (one_of [ 8; 9 ] (opener t)))))
      "No trick may be opened with an 8 or a 9.";
    card 6
      (special (-1) (per_player (fun r s -> count_won r s (is Pink) > 0)))
      "+1 for each crew member who wins a pink card.";
    card 7 ~highest_token:3 ~talkers:Only_guide ~redeal:true
      (standard 3 (exactly guide_tricks))
      "Everyone but the guide sees a secret number. The guide must win exactly \
       that many tricks. Only the guide may communicate.";
    card 8 ~talkers:All_but_guide
      ~questions:[ ask ~secret:true Guide Neighbor ]
      (standard 4
         (finally (fun r ->
              let greens s = count_won r s (is Green) in
              List.for_all
                (fun answer ->
                  match answer with
                  | Player_is chosen ->
                      List.for_all
                        (fun s -> greens s = 3 = Seat.equal s chosen)
                        (neighbors r)
                  | Number_is _ | Color_is _ | Card_is _ -> true)
                r.answers)))
      "The guide secretly chooses one of the others, who must win exactly 3 \
       green cards. The remaining player must not win exactly 3. The guide may \
       not communicate.";
    card 9 ~highest_token:5 ~talkers:Only_guide
      (standard 5 (exactly guide_pinks))
      "Everyone but the guide sees a secret number. The guide must win exactly \
       that many pink cards. Only the guide may communicate.";
    card 10 ~highest_token:4 ~talkers:Only_guide
      (standard 3 (exactly guide_pinks))
      "Everyone but the guide sees a secret number. The guide must win exactly \
       that many pink cards. Only the guide may communicate.";
    card 11
      (special (-5)
         (per_trick (fun t ->
              has (fun c -> times (value c) (cards t) = 2) t)))
      "+1 for each trick in which a number appears exactly twice.";
    card 12
      (special (-5) (per_trick (fun t -> not (has (one_of [ 1; 2 ]) t))))
      "+1 for each trick without a 1 or a 2.";
    card 13 ~random:true
      (standard 5
         (every (won_with (fun c -> is Helicopter c || is_even c))))
      "Every trick must be won with a 2, 4, 6, 8 or a helicopter.";
    card 14
      (standard 3
         (finally
            (any_player (fun r s ->
                 List.filter (is Pink) (cards_won r s)
                 |> List.map value |> sum = 10))))
      "Someone must win pink cards that add up to exactly 10.";
    card 15 ~random:true
      (standard 6 (every (fun t -> is_even (closer t))))
      "The last card of every trick must be even.";
    card 16
      (special (-8) (per_trick (never_in_a_row is_odd is_odd)))
      "+1 for each trick without two odd cards in a row.";
    card 17 ~assignment:individual
      (standard 4 (fun r ->
           let right (i, t) = won_by (taker r) t = List.mem i [ 1; 3; 5; 7 ] in
           if not (List.for_all right (numbered r)) then Bad
           else if is_over r then Good
           else Going))
      "Win tricks 1, 3, 5 and 7, and no others.";
    card 18 ~random:true
      (standard 3 (every (fun t -> not (is Pink (closer t)))))
      "The last card of a trick may not be pink.";
    card 19 ~random:true
      (standard 1 (every (fun t -> not (has (is Pink) t && has (is Blue) t))))
      "No trick may contain both pink and blue.";
    card 20
      (standard 1
         (every (fun t ->
              not (has (is Pink) t && (has (is Blue) t || has (is Green) t)))))
      "No trick may contain pink together with blue or green.";
    card 21
      ~assignment:(Volunteer { guide_allowed = false })
      (standard 3
         (finally
            ~spoiled:(fun r ->
              List.exists
                (fun (a, b) -> won_by r.guide a && not (won_by (taker r) b))
                (pairs r.tricks))
            (fun r -> not (won_by r.guide (last r.tricks)))))
      "Win the trick after each trick that the guide wins. The guide may not \
       win the final trick.";
    card 22 ~assignment:individual
      (standard 6
         (finally
            ~spoiled:(fun r ->
              let mine = tricks_of r (taker r) in
              let yellow_4 = has (fun c -> is Yellow c && value c = 4) in
              List.length mine > 1
              || List.exists
                   (fun t -> yellow_4 t <> won_by (taker r) t)
                   r.tricks)
            (fun r -> tricks_won r (taker r) = 1)))
      "Win exactly 1 trick. It must contain the yellow 4.";
    card 23
      (special 0 (per_trick (fun t -> Trick.total t <= 8)))
      "+1 for each trick that adds up to 8 or less.";
    card 24
      (special (-9)
         (per_trick (fun t ->
              match cards t with
              | a :: b :: _ -> value b > value a
              | _ -> false)))
      "+1 for each trick whose second card is higher than its first.";
    card 25
      (standard 3 (every (fun t -> has is_even t && has is_odd t)))
      "No trick may be all even or all odd.";
    card 26
      (standard 3
         (every (fun t -> value (closer t) < highest (cards t))))
      "The last card of a trick may not have the highest number, or tie for it.";
    card 27
      (special (-6)
         (until_mistake ~limit:9 (fun r ->
              List.map (fun (i, t) -> has (one_of [ i ]) t) (numbered r))))
      "Trick 1 must contain a 1, trick 2 a 2, and so on up to 9. +1 for each, \
       until the first mistake.";
    card 28
      (special 0
         (per_player (fun r s ->
              count_won r s (is Green) > count_won r s (is Yellow))))
      "+1 for each crew member who wins more green cards than yellow.";
    card 29
      ~questions:(ask_everyone ~secret:true tricks_range)
      (special 0 (predictions tricks_won))
      "Everyone secretly notes how many tricks they will win. +1 for each \
       correct prediction.";
    card 30
      (standard 1 (in_a_row 3 climbing))
      "In 3 tricks in a row, the highest number must appear only once and be \
       higher than the highest number of the trick before.";
    card 31
      ~questions:(ask_everyone ~secret:true cards_range)
      (special 0 (predictions (fun r s -> count_won r s (is Pink))))
      "Everyone secretly notes how many pink cards they will win. +1 for each \
       correct prediction.";
    card 32 ~assignment:individual ~talkers:All_but_taker
      ~with_ghost:Guide_takes_it
      ~text_with_ghost:
        "The guide secretly notes how many yellow cards they will win, and \
         must win exactly that many. The guide may not communicate."
      ~questions:[ ask ~secret:true Taker (Number (1, 8)) ]
      (standard 3
         (exactly (fun r ->
              List.map
                (fun n -> (count_won r (taker r) (is Yellow), n))
                (numbers r))))
      "Secretly note how many yellow cards you will win, and win exactly that \
       many. You may not communicate.";
    card 33
      (standard 2 (every (fun t -> not (won_with (is Pink) t))))
      "No trick may be won with a pink card.";
    card 34
      (standard 6
         (every (won_with (fun c -> not (is Blue c || is Green c)))))
      "No trick may be won with a blue or green card.";
    card 35
      (standard 3
         (finally (fun r ->
              tricks_won r (left r) > 0
              && tricks_won r r.guide = 2 * tricks_won r (left r))))
      "The guide must win exactly twice as many tricks as the player to their \
       left. Zero doesn't count.";
    card 36 ~assignment:individual
      (standard 3
         (finally
            ~spoiled:(fun r ->
              let mine = tricks_of r (taker r) in
              let opened (t : Trick.t) =
                Seat.equal (first t.plays).seat (taker r)
              in
              List.length mine > 3 || List.exists opened mine)
            (fun r -> tricks_won r (taker r) = 3)))
      "Win exactly 3 tricks, without opening any of them.";
    card 37
      ~questions:[ ask First_of_pair Color; ask Second_of_pair cards_range ]
      ~text_with_ghost:
        "The guide names a color, then the scout names a number. Both must win \
         exactly that many cards of that color."
      (standard 3
         (exactly (fun r ->
              List.concat_map
                (fun seat ->
                  List.map2
                    (fun color n -> (count_won r seat (is color), n))
                    (named_colors r) (numbers r))
                (pair_of r))))
      "The player to the guide's left names a color, then the player to the \
       right names a number. Both must win exactly that many cards of that \
       color.";
    card 38
      (standard 3
         (finally (fun r ->
              tricks_won r (left r) = tricks_won r (right r)
              && tricks_won r (left r) > 0)))
      "The players to the guide's left and right must win the same number of \
       tricks, and at least 1. They may not discuss it.";
    card 39
      (standard 2 (every (fun t -> count (is Blue) (cards t) <= 2)))
      "No trick may contain more than two blue cards.";
    card 40
      (standard 3
         (let has_all r s =
            List.for_all (fun c -> count_won r s (is c) > 0) colors
          in
          finally ~spoiled:(any_player has_all) (fun _ -> true)))
      "Nobody may win cards of all four colors.";
    card 41
      (standard 2 (finally (each_player (fun r s -> count_won r s (is Yellow) > 0))))
      "Everyone must win at least 1 yellow card.";
    card 42
      (standard 3
         (on_last_trick
            ~spoiled:(fun r ->
              List.exists (fun t -> is Green (opener t)) r.tricks)
            (fun t -> not (has (is Green) t))))
      "No trick may open with green, and the final trick may not contain green.";
    card 43
      (standard 3 (every (never_in_a_row (is Pink) (is Pink))))
      "No two pink cards in a row in any trick.";
    card 44
      (standard 6
         (every (fun t -> not (is Blue (opener t) || is Blue (closer t)))))
      "The first and last card of a trick may not be blue.";
    card 45 ~random:true
      (standard 3 (balanced (is Pink)))
      "Nobody may win 2 or more pink cards more than anybody else.";
    card 46
      (standard 2
         (every (fun t ->
              not (is Helicopter (opener t) || is Helicopter (closer t)))))
      "The first and last card of a trick may not be a helicopter.";
    card 47
      (standard 1
         (every (fun t ->
              match cards t with
              | _ :: second :: _ -> not (is Helicopter second)
              | _ -> true)))
      "The second card of a trick may not be a helicopter.";
    card 48
      ~assignment:(Before_dealing { players = 1; cards = 1 })
      ~with_ghost:Guide_takes_it
      ~text_with_ghost:"The guide has secretly drawn a color card. They must win it."
      (standard 2 (must_win (fun r -> r.noted)))
      "One player, chosen before dealing, secretly draws a color card. They \
       must win it.";
    card 49
      (standard 2
         (finally
            (each_player (fun r s ->
                 count_won r s (is Yellow) <> count_won r s (is Green)))))
      "Nobody may win the same number of yellow and green cards.";
    card 50 ~assignment:individual
      (standard 3 (must_win (taker_wins (one_of [ 1 ]))))
      "Win all five 1s.";
    card 51 ~assignment:individual
      (standard 2
         (must_win
            (taker_wins (fun c ->
                 match (c.suit, c.value) with
                 | Green, 7 | Pink, 2 | Yellow, 1 -> true
                 | _ -> false))))
      "Win the green 7, the pink 2 and the yellow 1.";
    card 52
      (standard 2
         (some (fun t ->
              won_with (fun c -> is Helicopter c && value c = 2) t
              && has (is Pink) t)))
      "Helicopter 2 must win at least 1 pink card.";
    card 53
      ~assignment:(Before_dealing { players = 1; cards = 2 })
      ~with_ghost:Guide_takes_it
      ~text_with_ghost:"The guide has secretly drawn two color cards. They must win both."
      (standard 3 (must_win (fun r -> r.noted)))
      "One player, chosen before dealing, secretly draws two color cards. They \
       must win both.";
    card 54
      ~questions:(ask_everyone tricks_range)
      (standard 3
         (exactly (fun r ->
              List.map2
                (fun seat n -> (tricks_won r seat, n))
                (Seat.from r.guide) (numbers r))))
      "Starting with the guide, everyone says how many tricks they will win. \
       All must be right.";
    card 55
      ~questions:(ask_everyone tricks_range)
      (standard 4
         (exactly (fun r ->
              List.map2
                (fun seat n -> (tricks_won r (Seat.left seat), n))
                (Seat.from r.guide) (numbers r))))
      "Starting with the guide, everyone says how many tricks the player to \
       their left will win. All must be right.";
    card 56
      (standard 2
         (some (fun t -> is_color (opener t) && Trick.total t <= 5)))
      "At least one trick opened with a color card must add up to 5 or less.";
    card 57
      (special 0 (per_trick (fun t -> List.mem (Trick.total t) [ 16; 17 ])))
      "+1 for each trick that adds up to 16 or 17.";
    card 58
      (special (-4) (per_trick (has (is Blue))))
      "+1 for each trick with a blue card.";
    card 59
      (standard 2
         (on_last_trick (fun t -> is Green (closer t) && value (closer t) = 4)))
      "The last card of the last trick must be the green 4.";
    card 60
      (standard 6
         (every (fun t -> not (is Pink (opener t) || is Yellow (opener t)))))
      "No trick may be opened with pink or yellow.";
    card 61
      (standard 1
         (some (fun t ->
              List.filter (is Green) (cards t) |> List.map value |> sum = 6)))
      "At least one trick's green cards must add up to exactly 6.";
    card 62 ~random:true
      (standard 2
         (some (fun t ->
              List.filter (is Yellow) (cards t) |> List.map value |> sum = 13)))
      "At least one trick's yellow cards must add up to exactly 13.";
    card 63
      (standard 3
         (every (fun t -> highest (cards t) - lowest (cards t) >= 4)))
      "In every trick, the highest number must be at least 4 above the lowest.";
    card 64 ~random:true
      (standard 2 (every (fun t -> not (is Yellow (opener t)))))
      "No trick may be opened with a yellow card.";
    card 65
      (standard 2
         (every (fun t -> count (fun c -> has (is c) t) colors <= 2)))
      "No trick may contain more than two colors.";
    card 66 ~assignment:individual
      (standard 5
         (finally (fun r ->
              let won c = count_won r (taker r) (is c) in
              won Pink > 0 && List.for_all (fun c -> won c = won Pink) colors)))
      "Win the same number of cards in each color, and at least 1.";
    card 67
      (standard 2 (fun r ->
           let first_ten, _ = Random_order.take 10 r.tricks in
           if not (List.for_all (has (one_of [ 1; 2 ])) first_ten) then Bad
           else if List.length first_ten = min 10 r.total_tricks then Good
           else Going))
      "Each trick must contain a 1 or a 2. It is done after 10 tricks.";
    card 68 ~assignment:individual
      (standard 2 (fun r ->
           let won_in c = List.exists (won_with (is c)) (tricks_of r (taker r)) in
           if List.for_all won_in colors then Good
           else if is_over r then Bad
           else Going))
      "Win at least 1 trick with each color.";
    card 69
      ~assignment:(Before_dealing { players = 2; cards = 1 })
      ~with_ghost:Guide_and_scout_take_it
      ~text_with_ghost:
        "The guide and the scout have each secretly drawn a color card. Each \
         must win their own."
      (standard 3 (must_win (fun r -> r.noted)))
      "Two players, chosen before dealing, each secretly draw a color card. \
       Each must win their own.";
    card 70
      (special 0 (per_player (fun r s -> tricks_won r s mod 2 = 1)))
      "+1 for each crew member who wins an odd number of tricks.";
    card 71
      ~questions:[ ask First_of_pair Color ]
      ~text_with_ghost:
        "The guide names a color. Neither the guide nor the scout may win a \
         card of it."
      (standard 4 avoid_color)
      "The player to the guide's left names a color. Neither they nor the \
       player to the guide's right may win a card of it.";
    card 72 ~assignment:individual
      (standard 5
         (exactly (fun r ->
              List.filter (fun s -> not (Seat.equal s (taker r))) Seat.all
              |> List.map (fun s -> (tricks_won r s, 1)))))
      "Everyone else must win exactly 1 trick. You win all the rest.";
    card 73
      (standard 1 (balanced (one_of [ 5 ])))
      "Nobody may win 2 or more 5s more than anybody else.";
    card 74
      ~questions:(ask_everyone Unused_color)
      (standard 4
         (let broken r =
            List.exists2
              (fun seat color -> count_won r seat (is color) > 0)
              (Seat.from r.guide) (named_colors r)
          in
          finally ~spoiled:broken (fun _ -> true)))
      "Starting with the guide, everyone names a different color that they will \
       not win any cards of. All must be right.";
    card 75
      (standard 3
         (finally
            (each_player (fun r s ->
                 List.for_all (fun c -> count_won r s (is c) > 0) colors))))
      "Everyone must win at least 1 card of each color.";
    card 76
      (standard 2
         (every
            (won_with (fun c -> is Helicopter c || one_of [ 7; 8; 9 ] c))))
      "Every trick must be won with a 7, 8, 9 or a helicopter.";
    card 77 ~assignment:individual
      (standard 2
         (finally (fun r ->
              let won = List.map (fun c -> count_won r (taker r) (is c)) colors in
              List.length (List.sort_uniq Int.compare won) = 4)))
      "Win a different number of cards in each color. One may be zero.";
    card 78
      (standard 3
         (finally
            (each_player (fun r s ->
                 count_won r s (is Pink) = count_won r s (is Blue)))))
      "Everyone must win as many pink cards as blue cards.";
    card 79
      (standard 1
         (in_a_row 5 (fun r ->
              List.map (fun t -> one_of [ 3; 6; 9 ] (opener t)) r.tricks)))
      "5 tricks in a row must open with a 3, 6 or 9.";
    card 80 ~assignment:individual
      (standard 1 (fun r ->
           let won c = count_won r (taker r) (is c) > 0 in
           if List.for_all won colors then Good
           else if is_over r then Bad
           else Going))
      "Win at least 1 card of each color.";
    card 81
      (standard 1
         (on_last_trick (fun t -> not (has (one_of [ 1; 2; 3; 4 ]) t))))
      "The final trick may not contain a 1, 2, 3 or 4.";
    card 82 ~random:true
      (standard 3
         (finally
            ~spoiled:(fun r ->
              List.exists
                (fun ((a : Trick.t), b) -> won_by a.winner b)
                (pairs r.tricks))
            (fun _ -> true)))
      "Nobody may win 2 tricks in a row.";
    card 83
      (special (-4)
         (per_trick (fun t ->
              let values = List.sort_uniq Int.compare (List.map value (cards t)) in
              List.length values = 3 && last values - first values = 2)))
      "+1 for each trick whose numbers form a sequence, in any order.";
    card 84
      (special (-7)
         (per_trick (fun t ->
              List.for_all (fun (a, b) -> value a < value b) (pairs (cards t)))))
      "+1 for each trick played in ascending order.";
    card 85
      (special (-6)
         (until_mistake ~limit:max_int (fun r ->
              let clockwise ((a : Trick.t), b) = won_by (Seat.left a.winner) b in
              match r.tricks with
              | [] -> []
              | tricks -> true :: List.map clockwise (pairs tricks))))
      "Tricks must be won clockwise, without skipping anyone. +1 for each, \
       including the first, until the first mistake.";
    card 86
      (special (-5) (per_trick (won_with (one_of [ 1; 2; 3; 4; 5 ]))))
      "+1 for each trick won with a 1, 2, 3, 4 or 5.";
    card 87 ~random:true
      (special (-6)
         (per_trick (fun t -> Card.equal (Trick.winning_card t) (closer t))))
      "+1 for each trick won by its last card.";
    card 88
      (special (-6) (per_trick (won_with (one_of [ 3; 6; 9 ]))))
      "+1 for each trick won with a 3, 6 or 9.";
    card 89 ~random:true
      (special (-4) (per_trick (fun t -> not (has (one_of [ 3; 6; 9 ]) t))))
      "+1 for each trick without a 3, 6 or 9.";
    card 90
      (special (-7) (per_trick (won_with is_even)))
      "+1 for each trick won with an even card.";
    card 91
      ~questions:[ ask First_of_pair Color ]
      ~text_with_ghost:
        "The guide and the scout agree on a color. Neither of them may win a \
         card of it."
      (standard 3 avoid_color)
      "The players to the guide's left and right agree on a color. Neither of \
       them may win a card of it.";
    card 92
      ~questions:[ ask Helper Own_card ]
      ~text_with_ghost:
        "The scout lays one of their cards face up. Its number is how many \
         tricks the scout and the guide must win together."
      (standard 2
         (exactly (fun r ->
              let helper = helper ~guide:r.guide ~ghost:r.ghost in
              let together = tricks_won r r.guide + tricks_won r helper in
              List.filter_map
                (function
                  | Card_is c -> Some (together, value c)
                  | Number_is _ | Color_is _ | Player_is _ -> None)
                r.answers)))
      "The player to the guide's left lays one of their cards face up. Its \
       number is how many tricks they and the guide must win together.";
    card 93
      (standard 2
         (finally
            ~spoiled:(fun r ->
              (* Someone won, then someone else, and then the first again. *)
              let turns =
                List.filter
                  (fun ((a : Trick.t), b) -> not (won_by a.winner b))
                  (pairs r.tricks)
              in
              let winners =
                List.filter (fun s -> tricks_won r s > 0) Seat.all
              in
              List.length turns > max 0 (List.length winners - 1))
            (fun _ -> true)))
      "Everyone must win all of their tricks one after another. Zero is fine.";
    card 94 ~assignment:individual
      (standard 2
         (must_win
            (taker_wins (fun c ->
                 match (c.suit, c.value) with
                 | Blue, 8 | Yellow, 5 -> true
                 | _ -> false))))
      "Win the blue 8 and the yellow 5.";
    card 95
      ~questions:[ ask Guide Color ]
      (standard 1
         (finally (fun r ->
              List.for_all
                (fun c -> count (is c) (cards (last r.tricks)) >= 3)
                (named_colors r))))
      "Agree on a color. The last trick must contain three cards of it.";
    card 96 ~removes_card:true
      (standard 4 (fun r ->
           match r.guess with
           | None -> Going
           | Some guess ->
               if Option.equal Card.equal (Some guess) r.hidden then Good
               else Bad))
      "One card is removed unseen. After the last trick, work out together \
       which one it was.";
    card 97 ~assignment:individual
      (special (-3)
         (taker_only (fun t -> value (closer t) > lowest (cards t))))
      "Win only tricks whose last card isn't the lowest number, or tied for it. \
       +1 for each trick you win. One mistake fails the task.";
    card 98 ~assignment:individual
      (special (-2) (taker_only (fun t -> count is_even (cards t) = 2)))
      "Win only tricks with exactly two even cards. +1 for each trick you win. \
       One mistake fails the task.";
    card 99 ~assignment:individual
      (special (-3)
         (taker_only (fun t -> count (fun c -> value c < 5) (cards t) = 2)))
      "Win only tricks with exactly two cards below 5. +1 for each trick you \
       win. One mistake fails the task.";
    card 100 ~assignment:individual
      (special (-4)
         (taker_only (fun t ->
              count (fun s -> has (is s) t) (Card.Helicopter :: colors) <= 2)))
      "Win only tricks with at most two card types (helicopters are a type). \
       +1 for each trick you win. One mistake fails the task.";
    card 101 ~assignment:individual
      (special (-2)
         (taker_only (fun t ->
              has (fun c -> times (value c) (cards t) >= 2) t)))
      "Win only tricks in which a number appears more than once. +1 for each \
       trick you win. One mistake fails the task.";
    card 102 ~highest_token:4 ~talkers:Only_guide ~redeal:true
      (standard 4 (exactly guide_tricks))
      "Everyone but the guide sees a secret number. The guide must win exactly \
       that many tricks. Only the guide may communicate.";
    card 103
      (standard 5
         (every (fun t -> not (won_with (fun c -> is_color c && is_odd c) t))))
      "No trick may be won with an odd color card.";
    card 104
      (standard 4
         (every
            (let odd_color c = is_color c && is_odd c in
             never_in_a_row odd_color odd_color)))
      "No two odd color cards in a row in any trick.";
  ]

let find number = List.find_opt (fun task -> task.number = number) all
