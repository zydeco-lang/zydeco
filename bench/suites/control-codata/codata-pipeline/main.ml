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

let () =
  let n = int_of_string Sys.argv.(1) in
  let answer =
    range 1 n
    |> Seq.map (fun x -> x * 5 + 3)
    |> Seq.filter (fun x -> x mod 3 <> 0)
    |> stutter_expand 0 0
    |> Seq.map (fun x -> (x * 7 + 19) mod 2097152)
    |> Seq.filter (fun x -> x mod 5 <> 0)
    |> scan_mix 0
    |> duplicate_shifted 0 0
    |> Seq.map (fun x -> (x * 40503 + 17) mod 1048576)
    |> Seq.filter (fun y -> y mod 2 <> 0)
    |> Seq.fold_left ( + ) 0
  in
  Printf.printf "%d\n" answer
