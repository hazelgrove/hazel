(* SipHash-1-3 with both keys zero: what Rust's std::collections::hash_map::DefaultHasher computes, and so what
   Fumola's Symbol::portable_hash and adapton-rs compute over a symbol's printed form. A symbol here gets exactly the
   hash, and so the level, that the same symbol gets there. *)

let ( +: ) = Int64.add
let ( ^: ) = Int64.logxor
let rotl x b = Int64.logor (Int64.shift_left x b) (Int64.shift_right_logical x (64 - b))

let hash (s : string) : int64 =
  let v0 = ref 0x736f6d6570736575L and v1 = ref 0x646f72616e646f6dL in
  let v2 = ref 0x6c7967656e657261L and v3 = ref 0x7465646279746573L in
  let round () =
    v0 := !v0 +: !v1; v1 := rotl !v1 13; v1 := !v1 ^: !v0; v0 := rotl !v0 32;
    v2 := !v2 +: !v3; v3 := rotl !v3 16; v3 := !v3 ^: !v2;
    v0 := !v0 +: !v3; v3 := rotl !v3 21; v3 := !v3 ^: !v0;
    v2 := !v2 +: !v1; v1 := rotl !v1 17; v1 := !v1 ^: !v2; v2 := rotl !v2 32
  in
  let compress m = v3 := !v3 ^: m; round (); v0 := !v0 ^: m in
  let len = String.length s in
  let words = len / 8 in
  for w = 0 to words - 1 do
    compress (String.get_int64_le s (w * 8))
  done;
  (* the last block: the remaining bytes, little-endian, and the length's low byte at the top *)
  let b = ref (Int64.shift_left (Int64.of_int (len land 0xff)) 56) in
  for i = 0 to (len mod 8) - 1 do
    b := Int64.logor !b (Int64.shift_left (Int64.of_int (Char.code s.[(words * 8) + i])) (8 * i))
  done;
  compress !b;
  v2 := !v2 ^: 0xffL;
  round (); round (); round ();
  !v0 ^: !v1 ^: !v2 ^: !v3
