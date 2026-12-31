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
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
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

// `M.T` qualified access (and expression-level `m.x` field access)
// must bind tighter than the type-level postfix application `T(Int)`,
// so `M.T(Int)` parses as `(M.T)(Int)` rather than `M.(T(Int))`.
let dot = 10 |> left_associative;

// ========== TYPES ==========
/* A type path (`m.T`) binds tighter than every other type operator, as
   the Menhir grammar's DOT does, so `m.T -> m.T` is a function type
   between two paths. Not the expression `dot`, which is looser than all
   of these. */
let type_dot = 10 |> left_associative;
// _____.T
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
let ap = 23;
// _____(x)
// 5 : _____
// - _____
let neg = 24;
let asc = 25 |> left_associative;
// _____ : T
// _____ ** 2
let power = 26 |> right_associative;
// 2 ** _____
// 6 / _____
let mult = 27 |> left_associative;
let not_ = 27;
// _____ / 6
// 4 - _____
let plus = 28 |> left_associative;
// _____ - 4
// _____ :: []
let cons = 29 |> right_associative;
// 1 :: _____
// [1,2] @ _____
let concat = 30 |> right_associative;
// _____ @ [1,2]
// x == _____
let eqs = 31 |> left_associative;
// _____ == x
// _____ && true
let and_ = 32 |> right_associative;
// true && _____
// _____ || false
let or_ = 33 |> right_associative;
/* a[i] := _____ : a cell's write, at ||'s level (right
   associative), so a[i] := x || y writes x || y and ; ends it */
let assign = or_;

// Derivation Mode Only
// A /\ B \/ C ==> D
// ((A /\ B) \/ C) ==> D
let impl = 34;
// false || _____
let concave_grout = 34;

// ===== SEMICOLON (tightest structural form) =====
// Sequences naturally extend into bodies of let/fun/if/case
// _____ ; ()
let semi = 35 |> right_associative;
// () ; _____

// ===== STRUCTURAL FORMS =====
let if_ = 36;
let fun_ = 37;
// fun x -> _____

let lab = 39;

let case_ = 42;

let comma = 44;

/* Let looser than commas so can do `let x = 1 in x, x */
let let_ = 45;
// let x = 3 in _____

/* Rules looser than commas so can do `case a,b | _ => ... */
let rule_sep = 46;

/* Module-level semicolon: looser than let/type so that
   `let x = 1; let y = 2` parses as two separate module items,
   not as `let x = (1; let y = 2)` */
let mod_seq = 47;

// Derivation Mode Only
// Exp : Typ (HasType)
// Exp => Typ (Synthesis)
// Exp <= Typ (Analysis)
let ann = 48;

let min = 49;

let compare = (p1: t, p2: t): int =>
  (-1) * Int.compare((p1 :> int), (p2 :> int));
// let min = (p1: t, p2: t): t => max(p1, p2);

let associativity_map: IntMap.t(Direction.t) =
  associativity_map^ |> IntMap.of_list;

/* The parser asks for associativity on every tie. Precedence levels
   occupy a small fixed range, from max (0) through min. */
let associativity = {
  let table =
    Array.init(min + 1, ~f=p => IntMap.find_opt(p, associativity_map));
  (p: t) => (
    p >= max && p <= min ? table[p] : IntMap.find_opt(p, associativity_map):
      option(Direction.t)
  );
};

/* Whether an operand between an operator of precedence `left` and one of
   precedence `right` belongs to the right one */
let right_takes_operand = (~left: t, ~right: t): bool =>
  switch (compare(left, right)) {
  | 0 =>
    switch (associativity(left)) {
    | Some(Left) => false
    | Some(Right)
    | None => true
    }
  | c => c < 0
  };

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
