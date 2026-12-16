type play = { seat : Seat.t; card : Card.t }
[@@deriving eq, show { with_path = false }, yojson]

type t = { winner : Seat.t; plays : play list }
[@@deriving eq, show { with_path = false }, yojson]

let beats (a : Card.t) (b : Card.t) =
  match (a.suit, b.suit) with
  | Helicopter, Helicopter -> a.value > b.value
  | Helicopter, _ -> true
  | _, Helicopter -> false
  | _ -> Card.equal_suit a.suit b.suit && a.value > b.value

let of_plays = function
  | [] -> invalid_arg "Trick.of_plays: empty trick"
  | lead :: rest as plays ->
      let best =
        List.fold_left
          (fun best play -> if beats play.card best.card then play else best)
          lead rest
      in
      { winner = best.seat; plays }

let cards trick = List.map (fun play -> play.card) trick.plays

let total trick =
  List.fold_left (fun sum (card : Card.t) -> sum + card.value) 0 (cards trick)

let winning_card trick =
  let won play = Seat.equal play.seat trick.winner in
  (List.find won trick.plays).card
