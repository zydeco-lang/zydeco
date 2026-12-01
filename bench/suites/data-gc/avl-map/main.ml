type tree =
  | Leaf
  | Node of tree * int * int * int * tree

let height = function
  | Leaf -> 0
  | Node (_, _, _, h, _) -> h

let mk_node l k v r =
  let hl = height l and hr = height r in
  Node (l, k, v, 1 + (if hl > hr then hl else hr), r)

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

let rec lookup t k =
  match t with
  | Leaf -> 0
  | Node (l, tk, tv, _, r) ->
    if k < tk then lookup l k
    else if k > tk then lookup r k
    else tv

let rec build_loop i limit t =
  if i > limit then t
  else
    let key = ((i * 40503) + 17) mod 16384 in
    build_loop (i + 1) limit (insert t key i)

let rec query_loop j limit t acc =
  if j > limit then acc
  else
    let key =
      if j mod 2 = 0 then ((((j / 2) + 1) * 40503) + 17) mod 16384
      else ((j * 25165) + 7) mod 16384
    in
    query_loop (j + 1) limit t (acc + lookup t key)

let () =
  let n = int_of_string Sys.argv.(1) in
  let tree = build_loop 1 n Leaf in
  Printf.printf "%d\n" (query_loop 1 n tree 0)
