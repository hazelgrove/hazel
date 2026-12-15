(* Symbols: the names of cells and thunks, and of the spaces they live in.

   A symbol is a small immutable tree, as Fumola's are: a natural number, a piece of text, or one symbol applied to
   another. Fumola writes them `name, 3, s(t) and s-`tag; here [text "name"], [nat 3], [call s t] and [tag s "tag"].
   Each carries its hash, computed once (SipHash-1-3 over its printed form, as Fumola and adapton-rs hash), and the
   level drawn from that hash, which is what level trees are built from. *)

type t = { h : int; level : int; kind : kind }
(* (h first: a comparison of two different symbols usually ends at their hashes) *)

and kind =
  | Nat of int  (** a natural number, Fumola's [3] *)
  | Text of string  (** a piece of text, Fumola's [`name] *)
  | Call of t * t  (** one symbol applied to another, Fumola's [s(t)], and the name a symbol gets inside a space *)
  | Tag of t * t  (** one symbol tagged by another, Fumola's [s-`tag] (printed [s-tag]): a node's helpers' names *)

let rec print b = function
  | Nat n -> Buffer.add_string b (string_of_int n)
  | Text s -> Buffer.add_string b s
  | Call (f, a) ->
      print b f.kind;
      Buffer.add_char b '(';
      print b a.kind;
      Buffer.add_char b ')'
  | Tag (f, a) ->
      print b f.kind;
      Buffer.add_char b '-';
      print b a.kind

let to_string s =
  let b = Buffer.create 16 in
  print b s.kind;
  Buffer.contents b

(** One whole level in [level]'s units (Fumola: [262144]). *)
let level_unit = 262144

(** Fumola's [geometric_pack]: four 16-bit fields of the hash, each's trailing zeros a sample, six bits apart, so the
    whole level (the last sample) is [level / level_unit]. Level 0 has half the symbols, level 1 a quarter, and so
    on. *)
let geometric_pack (h : int64) =
  let out = ref 0 in
  for i = 0 to 3 do
    let chunk = Int64.to_int (Int64.logand (Int64.shift_right_logical h (i * 16)) 0xFFFFL) in
    let tz = ref 0 in
    if chunk = 0 then tz := 16 else while chunk land (1 lsl !tz) = 0 do incr tz done;
    out := !out lor (!tz lsl (i * 6))
  done;
  !out

(* The printed form is written into one scratch buffer, reused by every [make], and hashed where it lies: a new symbol
   allocates its record, its kind and its hash's box, no string (a fresh Buffer, its growth and its contents copied
   were about 30 words a symbol). *)
let scratch = ref (Bytes.create 256)
let pos = ref 0

let room n =
  if !pos + n > Bytes.length !scratch then begin
    let b = Bytes.create (max (2 * Bytes.length !scratch) (!pos + n)) in
    Bytes.blit !scratch 0 b 0 !pos;
    scratch := b
  end

let put_char c =
  room 1;
  Bytes.unsafe_set !scratch !pos c;
  incr pos

let put_string s =
  let n = String.length s in
  room n;
  Bytes.blit_string s 0 !scratch !pos n;
  pos := !pos + n

(* [string_of_int n]'s digits *)
let rec put_int n =
  if n < 0 then
    if n = min_int then put_string (string_of_int n)
    else begin
      put_char '-';
      put_int (-n)
    end
  else begin
    if n >= 10 then put_int (n / 10);
    put_char (Char.unsafe_chr (48 + (n mod 10)))
  end

let rec write = function
  | Nat n -> put_int n
  | Text s -> put_string s
  | Call (f, a) ->
      write f.kind;
      put_char '(';
      write a.kind;
      put_char ')'
  | Tag (f, a) ->
      write f.kind;
      put_char '-';
      write a.kind

let make kind =
  pos := 0;
  write kind;
  let h64 = Siphash.hash_sub !scratch !pos in
  { h = Int64.to_int h64; level = geometric_pack h64; kind }

(** A natural number as a symbol (Fumola: [3]). *)
let nat n = make (Nat n)

(** A piece of text as a symbol (Fumola: [`name]). *)
let text s = make (Text s)

(** [call s t]: [s] applied to [t] (Fumola: [s(t)]). *)
let call f a = make (Call (f, a))

(** [s] with a tag (Fumola: [s-`tag], printed [s-tag]): a fresh name derived from [s], as a thunk's helpers are named. *)
let tag s t = make (Tag (s, text t))

(** The symbol's level, as Fumola's [prim "symbolLevel"] packs it. *)
let level s = s.level

(** The whole level, [level s / level_unit]. *)
let whole_level s = s.level / level_unit

let rec equal a b =
  a == b
  || a.h = b.h
     &&
     match (a.kind, b.kind) with
     | Nat x, Nat y -> x = y
     | Text x, Text y -> String.equal x y
     | Call (f, x), Call (g, y) | Tag (f, x), Tag (g, y) -> equal f g && equal x y
     | _ -> false

(** An order by hash, then structure: arbitrary but total, for maps keyed by symbols. *)
let rec compare a b =
  if a == b then 0
  else
    let c = Int.compare a.h b.h in
    if c <> 0 then c
    else
      match (a.kind, b.kind) with
      | Nat x, Nat y -> Int.compare x y
      | Text x, Text y -> String.compare x y
      | Call (f, x), Call (g, y) | Tag (f, x), Tag (g, y) ->
          let c = compare f g in
          if c <> 0 then c else compare x y
      | Nat _, _ -> -1
      | _, Nat _ -> 1
      | Text _, _ -> -1
      | _, Text _ -> 1
      | Call _, _ -> -1
      | _, Call _ -> 1

let hash s = s.h land max_int
let pp fmt s = Format.pp_print_string fmt (to_string s)
