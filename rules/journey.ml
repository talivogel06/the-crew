type t = {
  stage : int;
  route : int;
  at : int;
  time_left : int;
  extra : int;
  scores : (int * int) list;
}
[@@deriving eq, show { with_path = false }, yojson]

let start ?(scores = []) ~stage ~route () =
  let begun time_left = { stage; route; at = 0; time_left; extra = 0; scores } in
  match (Logbook.find stage, Stage.find stage) with
  | Some logbook, _ when route >= 0 && route < List.length logbook.routes ->
      Some (begun (Logbook.rounds logbook))
  | None, Some _ when route = 0 -> Some (begun 0)
  | _ -> None

let route t =
  Option.bind (Logbook.find t.stage) (fun (stage : Logbook.t) ->
      List.nth_opt stage.routes t.route)

let spaces t =
  match route t with Some route -> route.spaces | None -> []

let space t =
  Option.map (fun (s : Logbook.space) -> s.kind) (List.nth_opt (spaces t) t.at)

let arrived t = Option.is_some (route t) && t.at >= List.length (spaces t)

let may_take t i =
  match Logbook.find t.stage with
  | Some logbook when i >= 0 && i < List.length logbook.routes ->
      let so_far spaces = fst (Random_order.take (t.at + 1) spaces) in
      let others = (List.nth logbook.routes i).spaces in
      t.time_left = Logbook.rounds logbook && t.at = 0
      || so_far others = so_far (spaces t)
  | _ -> false

let set_score stage score t =
  let scores = (stage, score) :: List.remove_assoc stage t.scores in
  { t with scores = List.sort compare scores }

(** Write down the score on arrival. The first stage is only for practice. *)
let settle t =
  if not (arrived t) then
    { t with scores = List.remove_assoc t.stage t.scores }
  else
    let score =
      if t.stage = 1 then 0 else if t.extra > 0 then t.extra else -t.time_left
    in
    set_score t.stage score t

(** Forward this many, but no further than the next delay. *)
let rec advance spaces at moves =
  match List.nth_opt spaces at with
  | None -> at
  | Some _ when moves = 0 -> at
  | Some _ -> (
      match List.nth_opt spaces (at + 1) with
      | Some { Logbook.delay = true; _ } -> at + 1
      | _ -> advance spaces (at + 1) (moves - 1))

let move ~spaces:moves t =
  let path = spaces t in
  match space t with
  | None -> t
  | Some space ->
      let succeeded = moves > 0 in
      let first_cable_car =
        List.find_index (fun (s : Logbook.space) -> s.kind = Cable_car) path
      in
      let at =
        match (space, succeeded) with
        | Cracked_ice, true -> max 0 (t.at - moves)
        | _, true -> advance path t.at moves
        | Cable_car, false -> Option.value first_cable_car ~default:t.at
        | Ice, false -> max 0 (t.at - 1)
        | _, false -> t.at
      in
      let steps = match space with Donkey -> 2 | _ -> 1 in
      settle
        {
          t with
          at;
          time_left = max 0 (t.time_left - steps);
          extra = (if t.time_left = 0 then t.extra + 1 else t.extra);
        }

let place ~at ~time_left t =
  match Logbook.find t.stage with
  | Some stage
    when at >= 0
         && at <= List.length (spaces t)
         && time_left >= 0
         && time_left <= Logbook.rounds stage ->
      let extra = if time_left > 0 then 0 else t.extra in
      Some (settle { t with at; time_left; extra })
  | _ -> None

let total t = List.fold_left (fun sum (_, score) -> sum + score) 0 t.scores

let final_total t =
  if List.length t.scores < Logbook.last_stage then None
  else Some (total t - List.fold_left max min_int (List.map snd t.scores))
