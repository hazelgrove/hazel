(* Probe beginnings and continuations separately on every Unicode scalar. *)
let sweep () =
  let open Stdlib in
  let buf = Buffer.create 4 and result = Buffer.create 0x110000 in
  let flag n b = if b then 1 lsl n else 0 in
  for k = 0 to 0x10ffff do
    if Uchar.is_valid k then (
      Buffer.clear buf;
      Buffer.add_utf_8_uchar buf (Uchar.of_int k);
      let s = Buffer.contents buf in
      let open Token in
      let mask = flag 0 (is_potential_operand s)
             lor flag 1 (is_potential_operator s)
             lor flag 2 (is_ctr s)
             lor flag 3 (is_unqualified_var s)
             lor flag 4 (is_unqualified_var ("a" ^ s))
             lor flag 5 (is_livelit ("^a" ^ s)) in
      Buffer.add_char result (Char.chr (mask+48)))
    else Buffer.add_char result '-'
  done;
  print_string (Buffer.contents result)
