type pile = { cards : int list; discarded : bool }
[@@deriving eq, show { with_path = false }, yojson]

type drawn = { number : int; from : int }
[@@deriving eq, show { with_path = false }, yojson]

type t = { piles : pile list; drawn : drawn option; played : int list }
[@@deriving eq, show { with_path = false }, yojson]

(** Deal the cards out into this many lists, as evenly as possible. *)
let split count cards =
  List.init count (fun pile ->
      List.filteri (fun i _ -> i mod count = pile) cards)

let create ~easy_first seed =
  let numbers = List.map (fun (t : Task.t) -> t.number) Task.all in
  let easy, others =
    if easy_first then List.partition (fun n -> n <= 6) numbers
    else ([], numbers)
  in
  let shuffled cards = split 2 (Random_order.shuffle seed cards) in
  let pile top rest = { cards = top @ rest; discarded = false } in
  {
    piles = List.map2 pile (shuffled easy) (shuffled others);
    drawn = None;
    played = [];
  }

type back = Difficulty of int | Special_back | Random_back

let back number =
  match Task.find number with
  | Some { random = true; _ } | None -> Random_back
  | Some { difficulty = Special _; _ } -> Special_back
  | Some { difficulty = Standard n; _ } -> Difficulty n

let rated = function Difficulty n -> n | Special_back | Random_back -> 3

let may_discard = function
  | { cards = top :: _ :: _; discarded = false } -> back top <> Random_back
  | _ -> false

(** Change the pile with this card on top. *)
let at_top number t change =
  let is_top pile =
    match pile.cards with top :: _ -> top = number | [] -> false
  in
  match List.find_index is_top t.piles with
  | None -> None
  | Some from ->
      let piles = List.mapi (fun i p -> if i = from then change p else p) t.piles in
      Some (from, { t with piles })

let low = 5

let refill seed t =
  if List.for_all (fun p -> List.length p.cards >= low) t.piles then t
  else
    let tops = List.map (fun p -> fst (Random_order.take 1 p.cards)) t.piles in
    let below = List.concat_map (fun p -> snd (Random_order.take 1 p.cards)) t.piles in
    let below =
      Random_order.shuffle seed (below @ t.played)
      |> split (List.length t.piles)
    in
    let piles =
      List.map2
        (fun pile (top, below) -> { pile with cards = top @ below })
        t.piles (List.combine tops below)
    in
    { t with piles; played = [] }

let draw number ~seed t =
  if Option.is_some t.drawn then None
  else
    at_top number t (fun p -> { p with cards = List.tl p.cards })
    |> Option.map (fun (from, t) ->
           refill seed { t with drawn = Some { number; from } })

let put_back number t =
  match t.drawn with
  | Some d when d.number = number ->
      let return i p =
        if i = d.from then { p with cards = number :: p.cards } else p
      in
      Some { t with drawn = None; piles = List.mapi return t.piles }
  | Some _ | None -> None

let discard number t =
  let allowed =
    Option.is_none t.drawn
    && List.exists
         (fun p -> may_discard p && List.hd p.cards = number)
         t.piles
  in
  if not allowed then None
  else
    at_top number t (fun p ->
        { cards = List.tl p.cards @ [ number ]; discarded = true })
    |> Option.map snd

let finish number t =
  match t.drawn with
  | Some d when d.number = number ->
      { t with drawn = None; played = number :: t.played }
  | Some _ | None -> t

let allow_discards t =
  { t with piles = List.map (fun p -> { p with discarded = false }) t.piles }

let new_stage ~piles ~seed t =
  if Option.is_some t.drawn || piles < 1 || piles > 3 then None
  else if piles = List.length t.piles then Some (allow_discards t)
  else
    let cards = List.concat_map (fun p -> p.cards) t.piles in
    let piles =
      split piles (Random_order.shuffle seed cards)
      |> List.map (fun cards -> { cards; discarded = false })
    in
    Some { t with piles }
