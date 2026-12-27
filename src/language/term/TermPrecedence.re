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
// _____.a
let type_dot = 10 |> left_associative;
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

let associativity = (p: t): option(Direction.t) =>
  IntMap.find_opt(p, associativity_map);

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

let of_bin_op: Operators.op_bin => t =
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

let rec of_exp = (exp: Exp.t): t => {
  switch (Exp.term_of(exp)) {
  // Forms which we are about to strip, so we just look inside
  | Closure(_, x)
  | DynamicErrorHole(x, _) => of_exp(x)

  | BinOp(op, _, _) => of_bin_op(op)

  // Indivisible forms never need parentheses around them
  | Var(_)
  | Invalid(_)
  | Atom(Bool(_) | Int(_) | SInt(_) | Float(_) | String(_) | Nat(_))
  | DrvQuote(_)
  | EmptyHole
  | Deferral(_)
  | BuiltinFun(_)
  | Undefined
  | LabelLit(_)
  | Constructor(_)
  | LivelitName(_) => max

  // Same goes for forms which are already surrounded
  | Parens(_)
  | Projector(_)
  | ListLit(_)
  | Test(_)
  | HintedTest(_)
  | ProofObject(_)
  | Module(_)
  | Match(_) => max

  | Asc(_) => asc
  | Ap(Forward, _, _)
  | DeferredAp(_)
  | TypAp(_) => ap
  | UnOp(Bool(Not), _) => not_
  | UnOp(Int(Minus) | Nat(Minus) | Float(Minus) | SInt(Minus), _) => neg
  | Cons(_) => cons
  | Ap(Reverse, _, _) => eqs
  | ListConcat(_) => concat
  | If(_) => if_
  | TypFun(_)
  | Fun(_)
  | FixF(_)
  | Forall(_) => fun_
  | Tuple([]) => max // the atomic () token (#2296)
  | Tuple(_) => comma
  | Seq(_) => semi
  | TupleExtension(_, _) => plus
  | Dot(_) => dot

  // Top-level things
  | Filter(_)
  | TyAlias(_)
  | Use(_)
  | Let(_)
  | Theorem(_) => let_

  // Matt: I think multiholes are min because we don't know the precedence of the `⟩?⟨`s
  | MultiHole(_) => min
  | ModuleExp(_) => let_
  };
};

/* Whether `exp` is a float whatever is around it. Statics reads a unary minus
   as a float's negation when its operand is a float, so `-exp` then reads back
   as it was. A variable or an application may be a float too, but that depends
   on types the printer does not have: they count as not. */
let rec is_float_by_form = (exp: Exp.t): bool =>
  switch (Exp.term_of(exp)) {
  | Atom(Float(_)) => true
  | Parens(e)
  | Projector(_, e) => is_float_by_form(e)
  | UnOp(op, _) =>
    switch (Operators.semantics_of_un_op(op)) {
    | Defined(_, out, _) => Atom.equal_cls(Atom.cls_of_kind(out), Float)
    | Undefined(_) => false
    }
  | BinOp(op, _, _) =>
    switch (Operators.semantics_of_bin_op(op)) {
    | Defined(_, _, out, _) => Atom.equal_cls(Atom.cls_of_kind(out), Float)
    | DefinedPoly(_)
    | Undefined(_) => false
    }
  | Atom(Bool(_) | Int(_) | SInt(_) | Nat(_) | String(_))
  | Var(_)
  | Ap(_)
  | DeferredAp(_)
  | TypAp(_)
  | Closure(_)
  | DynamicErrorHole(_)
  | Invalid(_)
  | DrvQuote(_)
  | EmptyHole
  | Deferral(_)
  | BuiltinFun(_)
  | Undefined
  | LabelLit(_)
  | Constructor(_)
  | LivelitName(_)
  | ListLit(_)
  | Test(_)
  | HintedTest(_)
  | ProofObject(_)
  | Module(_)
  | Match(_)
  | Asc(_)
  | Cons(_)
  | ListConcat(_)
  | If(_)
  | TypFun(_)
  | Fun(_)
  | FixF(_)
  | Forall(_)
  | Tuple(_)
  | Seq(_)
  | TupleExtension(_)
  | Dot(_)
  | Filter(_)
  | TyAlias(_)
  | Use(_)
  | Let(_)
  | Theorem(_)
  | MultiHole(_)
  | ModuleExp(_) => false
  };

let needs_parens = (~assoc, context, exp) => {
  let level = of_exp(exp);
  assoc ? level > context : level >= context;
};
