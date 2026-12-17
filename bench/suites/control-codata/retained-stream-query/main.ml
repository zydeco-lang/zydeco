type tree =
  | Leaf
  | Node of int * int * tree * tree

let rec build_tree lo hi =
  if lo > hi then Leaf
  else
    let mid = (lo + hi) / 2 in
    let value = (mid * 40503 + 7) mod 1048576 in
    Node (mid, value, build_tree lo (mid - 1), build_tree (mid + 1) hi)

let rec lookup_opt t key =
  match t with
  | Leaf -> None
  | Node (k, v, l, r) ->
    if key = k then Some v
    else if key < k then lookup_opt l key
    else lookup_opt r key

let rec range cur limit () =
  if cur > limit then Seq.Nil
  else Seq.Cons (cur, range (cur + 1) limit)

let rec stutter_expand mode saved src () =
  if mode = 0 then
    match src () with
    | Seq.Nil -> Seq.Nil
    | Seq.Cons (x, rest) -> Seq.Cons (x, stutter_expand 1 (x + 11) rest)
  else
    Seq.Cons (saved, stutter_expand 0 0 src)

let rec scan_mix run src () =
  match src () with
  | Seq.Nil -> Seq.Nil
  | Seq.Cons (x, rest) ->
    let next_run = (run + x) mod 1048576 in
    Seq.Cons (next_run, scan_mix next_run rest)

let rec duplicate_shifted mode saved src () =
  if mode = 0 then
    match src () with
    | Seq.Nil -> Seq.Nil
    | Seq.Cons (x, rest) ->
      Seq.Cons (x, duplicate_shifted 1 ((x + 262143) mod 1048576) rest)
  else
    Seq.Cons (saved, duplicate_shifted 0 0 src)

let rec scan_step run src () =
  match src () with
  | Seq.Nil -> Seq.Nil
  | Seq.Cons (x, rest) ->
    let next_run = (run * 3 + x + 7) mod 1048576 in
    Seq.Cons (next_run, scan_step next_run rest)

let rec duplicate_half mode saved src () =
  if mode = 0 then
    match src () with
    | Seq.Nil -> Seq.Nil
    | Seq.Cons (x, rest) ->
      Seq.Cons (x, duplicate_half 1 ((x + 524287) mod 1048576) rest)
  else
    Seq.Cons (saved, duplicate_half 0 0 src)

let () =
  let tree_sz = int_of_string Sys.argv.(1) in
  let n = int_of_string Sys.argv.(2) in
  let tree = build_tree 0 (tree_sz - 1) in
  let ss =
    range 1 n
    |> Seq.map (fun x -> x * 5 + 3)
    |> Seq.filter (fun x -> x mod 3 <> 0)
    |> stutter_expand 0 0
    |> Seq.map (fun x -> (x * 7 + 19) mod 2097152)
    |> Seq.filter (fun x -> x mod 5 <> 0)
    |> scan_mix 0
    |> duplicate_shifted 0 0
    |> Seq.map (fun x -> (x * 13 + 29) mod 2097152)
    |> Seq.filter (fun x -> x mod 4 <> 0)
    |> scan_step 0
    |> duplicate_half 0 0
    |> Seq.map (fun x -> (x * 11 + 5) mod 1048576)
    |> Seq.map (fun x -> (x * 40503 + 17) mod 1048576)
    |> Seq.filter (fun y -> y mod 2 <> 0)
    |> Seq.fold_left ( + ) 0
  in
  let rec query_loop j qacc =
    if j = 64 then qacc
    else
      let key = (ss + j * 40503) mod tree_sz in
      match lookup_opt tree key with
      | None -> query_loop (j + 1) qacc
      | Some v -> query_loop (j + 1) (qacc + v)
  in
  Printf.printf "%d\n" (ss + query_loop 0 0)
