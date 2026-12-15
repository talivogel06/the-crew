(** The game always has exactly three seats, so they are a variant rather than
    an integer: there is no such thing as an out-of-range seat. *)

type t = First | Second | Third [@@deriving eq, show { with_path = false }, yojson]

let all = [ First; Second; Third ]
let left = function First -> Second | Second -> Third | Third -> First
let right seat = left (left seat)

(** The three seats in turn order, starting from [seat]. *)
let from seat = [ seat; left seat; right seat ]

let index = function First -> 0 | Second -> 1 | Third -> 2

(** One value for each seat, such as a hand or a pending choice. *)
type 'a each = { first : 'a; second : 'a; third : 'a }
[@@deriving eq, show { with_path = false }, yojson]

let init f = { first = f First; second = f Second; third = f Third }

let get each = function
  | First -> each.first
  | Second -> each.second
  | Third -> each.third

let update each seat f =
  match seat with
  | First -> { each with first = f each.first }
  | Second -> { each with second = f each.second }
  | Third -> { each with third = f each.third }

let set each seat x = update each seat (fun _ -> x)
let for_all f each = List.for_all (fun seat -> f (get each seat)) all
