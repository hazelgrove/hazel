open Util;

/**
 * higher precedence means lower int representation
 *
 * These precedences are interspersed with examples to help you
 * work out the precedence. For each example, if a construct
 * requires parentheses when placed in the '_____' space, then
 * your new construct's precedence is below the comment with
 * the example. (i.e. higher int)
 */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t = int;

let associativity_map: ref(list((t, Direction.t))) = ref([]);
let left_associative = (level: t) => {
  associativity_map := [(level, Direction.Left), ...associativity_map^];
  level;
};
let right_associative = (level: t) => {
  associativity_map := [(level, Direction.Right), ...associativity_map^];
  level;
};

let max: t = 0;

// ========== TYPES ==========
let type_sum_ap = 11;
// _____ (Int)
// + T1 + _____
let type_plus = 12 |> right_associative;
// _____ -> Int
let type_arrow = 13 |> right_associative;
// Int -> _____
// String , _____ , String
let type_prod = 14;
let type_binder = 15;
// poly t -> _____
// rec t -> _____

// ======== PATTERNS =========
// ======= EXPRESSIONS =======

// $_____
let dot = 22 |> left_associative;
let ap = 23;
// _____(x)
// 5 : _____
let asc = 24 |> left_associative;
// _____ : T
// - _____
let neg = 25;
// _____ ** 2
let power = 26 |> right_associative;
// 2 ** _____
// _____ << 2
/* Bit operations sit between `**` and `*`, in Motoko's order: shifts
   and rotations, then xor, and, or (Motoko's `^`, `&`, `|`). Motoko
   makes the shifts non-associative; the tile grammar has no such
   level, so they are left-associative, as in C and OCaml. */
let shift = 27 |> left_associative;
// 1 << _____
// _____ ~ 1
let bit_xor = 28 |> left_associative;
// 1 ~ _____
// _____ & 1
let bit_and = 29 |> left_associative;
// 1 & _____
// _____ .|. 1
let bit_or = 30 |> left_associative;
// 1 .|. _____
// 6 / _____
let mult = 31 |> left_associative;
let not_ = 31;
// _____ / 6
// 4 - _____
let plus = 32 |> left_associative;
// _____ - 4
// _____ :: []
let cons = 33 |> right_associative;
// 1 :: _____
// [1,2] @ _____
let concat = 34 |> right_associative;
// _____ @ [1,2]
// x == _____
let eqs = 35 |> left_associative;
// _____ == x
// _____ && true
let and_ = 36 |> right_associative;
// true && _____
// _____ || false
let or_ = 37 |> right_associative;

// Derivation Mode Only
// A /\ B \/ C ==> D
// ((A /\ B) \/ C) ==> D
let impl = 38;
// false || _____
let concave_grout = 38;

// ===== SEMICOLON (tightest structural form) =====
// Sequences naturally extend into bodies of let/fun/if/case
// _____ ; ()
let semi = 39 |> right_associative;
// () ; _____

// ===== STRUCTURAL FORMS =====
let if_ = 40;
let fun_ = 41;
// fun x -> _____

let lab = 43;

let case_ = 46;

let comma = 48;

/* Let looser than commas so can do `let x = 1 in x, x */
let let_ = 49;
// let x = 3 in _____

/* Rules looser than commas so can do `case a,b | _ => ... */
let rule_sep = 50;

/* Module-level semicolon: looser than let/type so that
   `let x = 1; let y = 2` parses as two separate module items,
   not as `let x = (1; let y = 2)` */
let mod_seq = 51;

// Derivation Mode Only
// Exp : Typ (HasType)
// Exp => Typ (Synthesis)
// Exp <= Typ (Analysis)
let ann = 52;

let min = 53;

let compare = (p1: t, p2: t): int =>
  (-1) * Int.compare((p1 :> int), (p2 :> int));
// let min = (p1: t, p2: t): t => max(p1, p2);

let associativity_map: IntMap.t(Direction.t) =
  associativity_map^ |> IntMap.of_list;

let associativity = (p: t): option(Direction.t) =>
  IntMap.find_opt(p, associativity_map);

let of_bin_op: Language.Operators.op_bin => t =
  fun
  | Nat(op)
  | SInt(op)
  | Int(op) =>
    switch (op) {
    | Plus => plus
    | Minus => plus
    | Times => mult
    | Power => power
    | Divide => mult
    | LessThan => eqs
    | LessThanOrEqual => eqs
    | GreaterThan => eqs
    | GreaterThanOrEqual => eqs
    | BitAnd => bit_and
    | BitOr => bit_or
    | BitXor => bit_xor
    | ShiftLeft
    | ShiftRight
    | RotateLeft
    | RotateRight => shift
    }
  | Float(op) =>
    switch (op) {
    | Plus => plus
    | Minus => plus
    | Times => mult
    | Power => power
    | Divide => mult
    | LessThan => eqs
    | LessThanOrEqual => eqs
    | GreaterThan => eqs
    | GreaterThanOrEqual => eqs
    | Equals => eqs
    | NotEquals => eqs
    }
  | Bool(op) =>
    switch (op) {
    | And => and_
    | Or => or_
    }
  | String(op) =>
    switch (op) {
    | Concat => concat
    }
  | Poly(op) =>
    switch (op) {
    | Equals => eqs
    | NotEquals => eqs
    };
