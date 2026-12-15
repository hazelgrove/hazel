(* SipHash-1-3 with both keys zero: what Rust's std::collections::hash_map::DefaultHasher computes, and so what
   Fumola's Symbol::portable_hash and adapton-rs compute over a symbol's printed form. A symbol here gets exactly the
   hash, and so the level, that the same symbol gets there. *)

(* One loop, every round written out once, its state in local refs no closure captures: so ocamlopt keeps the four
   words unboxed, and a hash allocates nothing but its result (it was about 360 words a symbol, a boxed Int64 for each
   step of each round, when the round was a closure over the refs). The blocks are the string's 8-byte words, then the
   last block (the remaining bytes and the length's low byte at the top), then three finishing rounds, the first with
   0xff in v2. *)
(** The hash of the first [len] bytes of [s]. *)
let hash_sub (s : Bytes.t) (len : int) : int64 =
  let v0 = ref 0x736f6d6570736575L and v1 = ref 0x646f72616e646f6dL in
  let v2 = ref 0x6c7967656e657261L and v3 = ref 0x7465646279746573L in
  let words = len / 8 in
  let last = ref (Int64.shift_left (Int64.of_int (len land 0xff)) 56) in
  for i = 0 to (len mod 8) - 1 do
    last := Int64.logor !last (Int64.shift_left (Int64.of_int (Char.code (Bytes.unsafe_get s ((words * 8) + i)))) (8 * i))
  done;
  for i = 0 to words + 3 do
    let m = if i < words then Bytes.get_int64_le s (i * 8) else if i = words then !last else 0L in
    if i <= words then v3 := Int64.logxor !v3 m else if i = words + 1 then v2 := Int64.logxor !v2 0xffL;
    v0 := Int64.add !v0 !v1;
    v1 := Int64.logor (Int64.shift_left !v1 13) (Int64.shift_right_logical !v1 51);
    v1 := Int64.logxor !v1 !v0;
    v0 := Int64.logor (Int64.shift_left !v0 32) (Int64.shift_right_logical !v0 32);
    v2 := Int64.add !v2 !v3;
    v3 := Int64.logor (Int64.shift_left !v3 16) (Int64.shift_right_logical !v3 48);
    v3 := Int64.logxor !v3 !v2;
    v0 := Int64.add !v0 !v3;
    v3 := Int64.logor (Int64.shift_left !v3 21) (Int64.shift_right_logical !v3 43);
    v3 := Int64.logxor !v3 !v0;
    v2 := Int64.add !v2 !v1;
    v1 := Int64.logor (Int64.shift_left !v1 17) (Int64.shift_right_logical !v1 47);
    v1 := Int64.logxor !v1 !v2;
    v2 := Int64.logor (Int64.shift_left !v2 32) (Int64.shift_right_logical !v2 32);
    if i <= words then v0 := Int64.logxor !v0 m
  done;
  Int64.logxor (Int64.logxor !v0 !v1) (Int64.logxor !v2 !v3)

let hash (s : string) : int64 = hash_sub (Bytes.unsafe_of_string s) (String.length s)
