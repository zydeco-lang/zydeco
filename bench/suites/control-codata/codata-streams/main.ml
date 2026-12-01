let rec range cur limit () =
  if cur > limit then Seq.Nil
  else Seq.Cons (cur, range (cur + 1) limit)

let () =
  let n = int_of_string Sys.argv.(1) in
  let answer =
    range 1 n
    |> Seq.map (fun x -> (x * 3) + 1)
    |> Seq.filter (fun y -> y mod 2 <> 0)
    |> Seq.fold_left ( + ) 0
  in
  Printf.printf "%d\n" answer
