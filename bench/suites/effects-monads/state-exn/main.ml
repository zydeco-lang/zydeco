type 'a outcome =
  | Err of int
  | Ok of 'a * int

let return_m v s = Ok (v, s)

let bind_m m k s =
  match m s with
  | Err e -> Err e
  | Ok (v, s') -> k v s'

let get_state s = Ok (s, s)
let put_state s' _ = Ok ((), s')

let guard_step i s =
  if i mod 7 = 0 then Err i else Ok ((), s)

let monadic_step i =
  bind_m (guard_step i) (fun () ->
    bind_m get_state (fun s ->
      let next_s = ((s * 31) + i) mod 1000000007 in
      let contrib = next_s mod 997 in
      bind_m (put_state next_s) (fun () -> return_m contrib)))

let rec run_loop i limit state acc =
  if i > limit then acc + state
  else
    match monadic_step i state with
    | Err e ->
      let next_s = (state + e) mod 1000000007 in
      run_loop (i + 1) limit next_s (acc + e)
    | Ok (contrib, next_s) ->
      run_loop (i + 1) limit next_s (acc + contrib)

let () =
  let n = int_of_string Sys.argv.(1) in
  Printf.printf "%d\n" (run_loop 1 n 1 0)
