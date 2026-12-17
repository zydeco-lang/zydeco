type tree =
  | Leaf
  | Node of tree * int * int * int * tree

let height = function
  | Leaf -> 0
  | Node (_, _, _, h, _) -> h

let mk_node l k v r =
  let hl = height l in
  let hr = height r in
  let m = if hl > hr then hl else hr in
  Node (l, k, v, m + 1, r)

let rot_right = function
  | Node (Node (ll, xk, xv, _, lr), yk, yv, _, r) ->
      mk_node ll xk xv (mk_node lr yk yv r)
  | t -> t

let rot_left = function
  | Node (l, xk, xv, _, Node (rl, yk, yv, _, rr)) ->
      mk_node (mk_node l xk xv rl) yk yv rr
  | t -> t

let balance l k v r =
  let diff = height l - height r in
  if diff > 1 then
    match l with
    | Node (ll, _, _, _, lr) when height ll < height lr ->
        rot_right (mk_node (rot_left l) k v r)
    | _ -> rot_right (mk_node l k v r)
  else if diff < -1 then
    match r with
    | Node (rl, _, _, _, rr) when height rr < height rl ->
        rot_left (mk_node l k v (rot_right r))
    | _ -> rot_left (mk_node l k v r)
  else mk_node l k v r

let rec insert t k v =
  match t with
  | Leaf -> Node (Leaf, k, v, 1, Leaf)
  | Node (l, tk, tv, _, r) ->
      if k < tk then balance (insert l k v) tk tv r
      else if k > tk then balance l tk tv (insert r k v)
      else mk_node l k v r

let rec lookup_opt t k =
  match t with
  | Leaf -> None
  | Node (l, tk, tv, _, r) ->
      if k < tk then lookup_opt l k
      else if k > tk then lookup_opt r k
      else Some tv

let () =
  let n = int_of_string Sys.argv.(1) in
  let rec build i t =
    if i > n then t
    else
      let key = (i * 40503 + 17) mod 262144 in
      build (i + 1) (insert t key i)
  in
  let base = build 1 Leaf in
  let limit = n * 4 in
  let rec churn j cur acc =
    if j > limit then
      match lookup_opt base 17 with
      | None -> acc
      | Some v -> acc + v
    else
      let key = (j * 25165 + 7) mod 262144 in
      let delta =
        match lookup_opt cur key with
        | None -> 1
        | Some v -> v + 3
      in
      let next_acc = acc + delta in
      if j mod 16 = 0 then churn (j + 1) (insert cur key j) next_acc
      else churn (j + 1) cur next_acc
  in
  let ans = churn 1 base 0 in
  Printf.printf "%d\n" ans
