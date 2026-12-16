type suit = Pink | Blue | Green | Yellow | Helicopter
[@@deriving eq, ord, show { with_path = false }, yojson]

type t = { suit : suit; value : int }
[@@deriving eq, ord, show { with_path = false }, yojson]

let highest = function Pink | Blue | Green | Yellow -> 9 | Helicopter -> 4

let make suit value =
  if 1 <= value && value <= highest suit then Some { suit; value } else None

let of_yojson json =
  Result.bind (of_yojson json) (fun { suit; value } ->
      Option.to_result ~none:"Card.t: no such card" (make suit value))

let deck =
  List.concat_map
    (fun suit -> List.init (highest suit) (fun i -> { suit; value = i + 1 }))
    [ Pink; Blue; Green; Yellow; Helicopter ]

let guide = { suit = Helicopter; value = 4 }
let scooter = { suit = Blue; value = 1 }
let skis = { suit = Blue; value = 7 }

type symbol = Scooter | Skis | Bicycle | Machete

let symbol card =
  match (card.suit, card.value) with
  | Blue, 1 -> Some Scooter
  | Blue, 7 -> Some Skis
  | Yellow, (1 | 3 | 6) | Green, (5 | 9) | Blue, 4 -> Some Bicycle
  | Yellow, (5 | 8) | Blue, 3 | Green, (4 | 6) | Pink, (2 | 7) -> Some Machete
  | (Pink | Blue | Green | Yellow | Helicopter), _ -> None

let sort = List.sort compare
let mem card cards = List.exists (equal card) cards
let remove card cards = List.filter (fun c -> not (equal c card)) cards
let diff cards unwanted = List.filter (fun c -> not (mem c unwanted)) cards
