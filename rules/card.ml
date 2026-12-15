type suit = Pink | Blue | Green | Yellow | Helicopter
[@@deriving eq, ord, show { with_path = false }, yojson]

type t = { suit : suit; value : int }
[@@deriving eq, ord, show { with_path = false }, yojson]

(** Stage-space symbols printed on some of the cards. *)
type symbol = Scooter | Skis | Bicycle | Machete

let symbol card =
  match (card.suit, card.value) with
  | Blue, 1 -> Some Scooter
  | Blue, 7 -> Some Skis
  | Yellow, (1 | 3 | 6) | Green, (5 | 9) | Blue, 4 -> Some Bicycle
  | Yellow, (5 | 8) | Blue, 3 | Green, (4 | 6) | Pink, (2 | 7) -> Some Machete
  | (Pink | Blue | Green | Yellow | Helicopter), _ -> None

(** Whoever is dealt this card is the guide and leads the first trick. *)
let guide = { suit = Helicopter; value = 4 }

let scooter = { suit = Blue; value = 1 }
let skis = { suit = Blue; value = 7 }

let deck =
  let run suit highest = List.init highest (fun i -> { suit; value = i + 1 }) in
  List.concat_map (fun suit -> run suit 9) [ Pink; Blue; Green; Yellow ]
  @ run Helicopter 4

let sort = List.sort compare
let mem card cards = List.exists (equal card) cards
let remove card cards = List.filter (fun c -> not (equal c card)) cards
let diff cards unwanted = List.filter (fun c -> not (mem c unwanted)) cards
