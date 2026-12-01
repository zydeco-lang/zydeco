let make_affine_kernel mul_k add_k buf idx peer =
  let cur = Bytes.get_int64_le buf idx in
  let prod = Int64.mul cur mul_k in
  let next_val = Int64.add (Int64.add prod peer) add_k in
  Bytes.set_int64_le buf idx next_val

let step0 = make_affine_kernel 6364136223846793005L 1442695040888963407L
let step1 = make_affine_kernel 2862933555777941757L 3037000493L

let rec run_iters rem buf =
  if rem = 0 then ()
  else (
    let peer1 = Bytes.get_int64_le buf 8 in
    step0 buf 0 peer1;
    let peer0 = Bytes.get_int64_le buf 0 in
    step1 buf 8 peer0;
    run_iters (rem - 1) buf)

let () =
  let n = int_of_string Sys.argv.(1) in
  let buf = Bytes.create 16 in
  Bytes.set_int64_le buf 0 1L;
  Bytes.set_int64_le buf 8 2L;
  run_iters n buf;
  Printf.printf "%Ld\n" (Bytes.get_int64_le buf 0)
