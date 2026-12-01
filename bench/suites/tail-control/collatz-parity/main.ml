let rec step x acc =
  if x = 1 then acc
  else if x mod 2 = 0 then on_even x acc
  else on_odd x acc

and on_even v steps = step (v / 2) (steps + 1)
and on_odd v steps = step ((v * 3) + 1) (steps + 1)

let rec sum_range i limit total =
  if i > limit then total
  else sum_range (i + 1) limit (total + step i 0)

let () =
  let n = int_of_string Sys.argv.(1) in
  Printf.printf "%d\n" (sum_range 1 n 0)
