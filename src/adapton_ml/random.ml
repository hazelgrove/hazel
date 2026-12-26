(* Fumola's fastRandIterNew and randomInput.generateRandomInput (as adapton-rs's src/random.rs), so a bench here sorts
   exactly the input a Fumola or adapton-rs bench sorts. *)

(* a Lehmer generator, state = state * 48271 mod (2^31 - 1), in wrapping 32-bit arithmetic *)
let next state = ((state * 48271) land 0xFFFF_FFFF) mod 0x7fffffff

(** [generate_random_input seed size]: pairs [(i, x mod (size * 137))] for [i] from 1, values drawn from [seed]. *)
let generate_random_input seed size =
  let max = size * 137 in
  let s = ref seed in
  Array.init size (fun i ->
      s := next !s;
      (i + 1, !s mod max))
