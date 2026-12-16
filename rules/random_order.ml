let shuffle seed items =
  let rng = Random.State.make [| seed |] in
  items
  |> List.map (fun x -> (Random.State.bits rng, x))
  |> List.stable_sort (fun (a, _) (b, _) -> Int.compare a b)
  |> List.map snd

let take n items =
  let rec go n taken = function
    | x :: rest when n > 0 -> go (n - 1) (x :: taken) rest
    | rest -> (List.rev taken, rest)
  in
  go n [] items
