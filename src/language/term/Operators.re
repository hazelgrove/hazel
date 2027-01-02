open Util;
open Poly;

[@deriving (show({ with_path: false }), sexp, yojson)]
type mode =
  | Nat
  | Int
  | SInt
  | Float;

let default_mode = Int;

/* ========== DEFINITIONS ========== */

[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type op_un_bool =
  | Not;

[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type op_un_num =
  | Minus;

[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type op_bin_bool =
  | And
  | Or;

/* op_bin_num without Minus: natural numbers can't be subtracted. Defined
   before op_bin_num so that an unqualified Plus keeps its old meaning. */
[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type op_bin_nat =
  | Plus
  | Times
  | Power
  | Divide
  | LessThan
  | LessThanOrEqual
  | GreaterThan
  | GreaterThanOrEqual;

[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type op_bin_num =
  | Plus
  | Minus
  | Times
  | Power
  | Divide
  | LessThan
  | LessThanOrEqual
  | GreaterThan
  | GreaterThanOrEqual;

/* Float gets its own Equals/NotEquals (surfaced as `==.`/`!=.`) rather
   than reusing op_bin_poly, because IEEE float equality isn't structural
   (e.g. NaN != NaN) and we want the type checker/evaluator to distinguish
   it from polymorphic equality. Int/Nat/SInt equality goes through
   op_bin_poly below. */
[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type op_bin_float =
  | Plus
  | Minus
  | Times
  | Power
  | Divide
  | LessThan
  | LessThanOrEqual
  | GreaterThan
  | GreaterThanOrEqual
  | Equals
  | NotEquals;

let op_bin_float_of_num: op_bin_num => op_bin_float =
  fun
  | Plus => Plus
  | Minus => Minus
  | Times => Times
  | Power => Power
  | Divide => Divide
  | LessThan => LessThan
  | LessThanOrEqual => LessThanOrEqual
  | GreaterThan => GreaterThan
  | GreaterThanOrEqual => GreaterThanOrEqual;

[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type op_bin_string =
  | Concat;

[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type op_bin_poly =
  | Equals
  | NotEquals;

/* The binary operators with fixed atom types: those a builtin function
   stands for, e.g. int_plus. Defined before op_un and op_bin so that an
   unqualified Int keeps its old meaning. */
[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type op_bin_atom =
  | Int(op_bin_num)
  | SInt(op_bin_num)
  | Nat(op_bin_nat)
  | Float(op_bin_float)
  | Bool(op_bin_bool)
  | String(op_bin_string);

[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type op_un =
  | Int(op_un_num)
  | Nat(op_un_num)
  | SInt(op_un_num)
  | Float(op_un_num)
  | Bool(op_un_bool);

[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type op_bin =
  | Int(op_bin_num)
  | SInt(op_bin_num)
  | Nat(op_bin_num)
  | Float(op_bin_float)
  | Bool(op_bin_bool)
  | String(op_bin_string)
  | Poly(op_bin_poly);

/* Lift a numeric op to the cls-correct BinOp, or None for non-numeric
 * classes. */
let numeric_bin_op = (cls: Atom.cls, op: op_bin_num): option(op_bin) =>
  switch (cls) {
  | Int => Some(Int(op))
  | SInt => Some(SInt(op))
  | Nat => Some(Nat(op))
  | Float => Some(Float(op_bin_float_of_num(op)))
  | Bool
  | String => None
  };

[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type ap_direction =
  | Forward
  | Reverse;

/* ========== ELABORATION ========== */

type bad_literal =
  | BadInt(string);

let replace_literal =
    (lit: Atom.t, ana: option(Atom.cls), use_mode: option(mode))
    : result(Atom.t, bad_literal) => {
  switch (lit, ana, use_mode) {
  /* Already elaborated: its kind was decided when the program was written. */
  | (_, _, None) => Ok(lit)
  | (Int(n), Some(Int), _) => Ok(Int(n))
  | (Int(n), Some(Nat), _) => Ok(Nat(n))
  | (Int(n), Some(Float), _) => Ok(Float(Bigint.to_float(n)))
  | (Int(n), Some(SInt), _) =>
    switch (Bigint.to_int(n)) {
    | Some(i) => Ok(SInt(i))
    | None => Error(BadInt(Bigint.to_string(n)))
    }
  | (Int(n), _, Some(Int)) => Ok(Int(n))
  | (Int(n), _, Some(Nat)) => Ok(Nat(n))
  | (Int(n), _, Some(Float)) => Ok(Float(Bigint.to_float(n)))
  | (Int(n), _, Some(SInt)) =>
    switch (Bigint.to_int(n)) {
    | Some(i) => Ok(SInt(i))
    | None => Error(BadInt(Bigint.to_string(n)))
    }
  | (SInt(n), _, _) => Ok(SInt(n))
  | (Float(n), _, _) => Ok(Float(n))
  | (Bool(b), _, _) => Ok(Bool(b))
  | (String(s), _, _) => Ok(String(s))
  | (Nat(n), _, _) => Ok(Nat(n))
  };
};

/* Only an unelaborated Int op takes the ambient use mode; an operator that
   has its kind already was elaborated before and keeps it. */
let replace_un_op = (op: op_un, use_mode: option(mode)): op_un => {
  switch (op, use_mode) {
  | (op, None) => op
  | (Int(op), Some(Int)) => Int(op)
  | (Int(op), Some(SInt)) => SInt(op)
  | (Int(op), Some(Nat)) => Nat(op)
  | (Int(op), Some(Float)) => Float(op)
  | (SInt(op), Some(_)) => SInt(op)
  | (Nat(op), Some(_)) => Nat(op)
  | (Float(op), Some(_)) => Float(op)
  | (Bool(op), Some(_)) => Bool(op)
  };
};

/* Re-kind a numeric unary op the way replace_literal re-kinds literals:
   the analyzed class wins (so `let x: Float = -5` is float negation and
   the literal beneath retypes); with no atom analysis, an operand of
   definite class decides (bare `-1.5`, `-x`; the Int arm matters under
   a `use` mode, where `use Float in -(3 : Int)` is Int negation rather
   than a float op stuck on an Int operand). Nat operands do NOT
   re-kind — negation keeps the ambient op so today's nat-mode behavior
   is unchanged; an explicit Nat analysis does re-kind, surfacing the
   "cannot negate a natural number" operator error. */
let replace_un_op_cls =
    (op: op_un, ana: option(Atom.cls), operand: option(Atom.cls)): op_un =>
  switch (op) {
  | Bool(_) => op
  | Int(o)
  | Nat(o)
  | Float(o)
  | SInt(o) =>
    switch (ana, operand) {
    | (Some(Int), _) => Int(o)
    | (Some(Nat), _) => Nat(o)
    | (Some(Float), _) => Float(o)
    | (Some(SInt), _) => SInt(o)
    | (_, Some(Float)) => Float(o)
    | (_, Some(SInt)) => SInt(o)
    | (_, Some(Int)) => Int(o)
    | _ => op
    }
  };

let replace_bin_op = (op: op_bin, use_mode: option(mode)): op_bin => {
  switch (op, use_mode) {
  | (op, None) => op
  | (Int(op), Some(Int)) => Int(op)
  | (Int(op), Some(Nat)) => Nat(op)
  | (Int(op), Some(Float)) => Float(op_bin_float_of_num(op))
  | (Int(op), Some(SInt)) => SInt(op)
  | (SInt(op), _) => SInt(op)
  | (Nat(op), _) => Nat(op)
  | (Float(op), _) => Float(op)
  | (Bool(op), _) => Bool(op)
  | (String(op), _) => String(op)
  | (Poly(op), _) => Poly(op)
  };
};

/* ========== PRINTING ========== */

let show_op_un_bool: op_un_bool => string =
  fun
  | Not => "Boolean Negation";

let show_op_un_num: op_un_num => string =
  fun
  | Minus => "Integer Negation";

let show_unop: op_un => string =
  fun
  | Bool(op) => show_op_un_bool(op)
  | Float(Minus) => "Float Negation"
  | Nat(op)
  | SInt(op)
  | Int(op) => show_op_un_num(op);

let show_op_bin_bool: op_bin_bool => string =
  fun
  | And => "Boolean Conjunction"
  | Or => "Boolean Disjunction";

let show_op_bin_num: op_bin_num => string =
  fun
  | Plus => "Addition"
  | Minus => "Subtraction"
  | Times => "Multiplication"
  | Power => "Exponentiation"
  | Divide => "Division"
  | LessThan => "Less Than"
  | LessThanOrEqual => "Less Than or Equal"
  | GreaterThan => "Greater Than"
  | GreaterThanOrEqual => "Greater Than or Equal";

let show_op_bin_float: op_bin_float => string =
  fun
  | Plus => "Float Addition"
  | Minus => "Float Subtraction"
  | Times => "Float Multiplication"
  | Power => "Float Exponentiation"
  | Divide => "Float Division"
  | LessThan => "Float Less Than"
  | LessThanOrEqual => "Float Less Than or Equal"
  | GreaterThan => "Float Greater Than"
  | GreaterThanOrEqual => "Float Greater Than or Equal"
  | Equals => "Float Equality"
  | NotEquals => "Float Inequality";

let show_op_bin_string: op_bin_string => string =
  fun
  | Concat => "String Concatenation";

let show_op_bin_poly: op_bin_poly => string =
  fun
  | Equals => "Polymorphic Equality"
  | NotEquals => "Polymorphic Inequality";

let show_binop: op_bin => string =
  fun
  | Int(op)
  | SInt(op)
  | Nat(op) => show_op_bin_num(op)
  | Float(op) => show_op_bin_float(op)
  | Bool(op) => show_op_bin_bool(op)
  | String(op) => show_op_bin_string(op)
  | Poly(op) => show_op_bin_poly(op);

/* Surface token spellings: see FormId.bin_op_to_string. */

/* ========== SEMANTICS ========== */

type un_semantics =
  | Defined(
      Atom.kind('a),
      Atom.kind('b),
      'a => result('b, InvalidOperationError.t),
    )
    : un_semantics
  | Undefined(string);

let just = (f, x) => Ok(f(x));

let semantics_of_un_op = (op: op_un): un_semantics =>
  switch (op) {
  | Int(Minus) => Defined(Int, Int, just(Bigint.neg))
  | Float(Minus) => Defined(Float, Float, just(x => -. x))
  | SInt(Minus) => Defined(SInt, SInt, just(x => - x))
  | Nat(Minus) => Undefined("Cannot negate a natural number")
  | Bool(Not) => Defined(Bool, Bool, just(x => !x))
  };

type bin_semantics =
  | Defined(
      Atom.kind('a),
      Atom.kind('b),
      Atom.kind('c),
      ('a, 'b) => result('c, InvalidOperationError.t),
    )
    : bin_semantics
  | DefinedPoly(op_bin_poly)
  | Undefined(string);

let just = (f, x, y) => Ok(f(x, y));
let int_power = (x, y) =>
  if (y < Bigint.zero) {
    Error(InvalidOperationError.NegativeExponent);
  } else if (Option.is_none(Bigint.to_int(y))) {
    /* Bigint.pow takes the exponent as a machine integer. */
    Error(
      InvalidOperationError.IntegerTooBig,
    );
  } else {
    Ok(Bigint.pow(x, y));
  };
let sint_power = (x, y) =>
  if (y < 0) {
    Error(InvalidOperationError.NegativeExponent);
  } else {
    Ok(IntUtil.ipow(x, y));
  };
let int_divide = (x, y) =>
  if (Bigint.equal(y, Bigint.zero)) {
    Error(InvalidOperationError.DivideByZero);
  } else {
    Ok(Bigint.(/)(x, y));
  };
let sint_divide = (x, y) =>
  if (y == 0) {
    Error(InvalidOperationError.DivideByZero);
  } else {
    Ok(x / y);
  };

/* An operator with fixed atom types, as a function of its operands. */
type typed_bin_op =
  | TypedBin(
      Atom.kind('a),
      Atom.kind('b),
      Atom.kind('c),
      ('a, 'b) => result('c, InvalidOperationError.t),
    )
    : typed_bin_op;

let semantics_of_atom_op = (op: op_bin_atom): typed_bin_op =>
  switch (op) {
  | Int(Plus) => TypedBin(Int, Int, Int, just(Bigint.(+)))
  | Int(Minus) => TypedBin(Int, Int, Int, just(Bigint.(-)))
  | Int(Times) => TypedBin(Int, Int, Int, just(Bigint.( * )))
  | Int(Power) => TypedBin(Int, Int, Int, int_power)
  | Int(Divide) => TypedBin(Int, Int, Int, int_divide)
  | Int(LessThan) => TypedBin(Int, Int, Bool, just((<)))
  | Int(LessThanOrEqual) => TypedBin(Int, Int, Bool, just((<=)))
  | Int(GreaterThan) => TypedBin(Int, Int, Bool, just((>)))
  | Int(GreaterThanOrEqual) => TypedBin(Int, Int, Bool, just((>=)))

  | SInt(Plus) => TypedBin(SInt, SInt, SInt, just((+)))
  | SInt(Minus) => TypedBin(SInt, SInt, SInt, just((-)))
  | SInt(Times) => TypedBin(SInt, SInt, SInt, just(( * )))
  | SInt(Power) => TypedBin(SInt, SInt, SInt, sint_power)
  | SInt(Divide) => TypedBin(SInt, SInt, SInt, sint_divide)
  | SInt(LessThan) => TypedBin(SInt, SInt, Bool, just((<)))
  | SInt(LessThanOrEqual) => TypedBin(SInt, SInt, Bool, just((<=)))
  | SInt(GreaterThan) => TypedBin(SInt, SInt, Bool, just((>)))
  | SInt(GreaterThanOrEqual) => TypedBin(SInt, SInt, Bool, just((>=)))

  | Nat(Plus) => TypedBin(Nat, Nat, Nat, just(Bigint.(+)))
  | Nat(Times) => TypedBin(Nat, Nat, Nat, just(Bigint.( * )))
  | Nat(Power) => TypedBin(Nat, Nat, Nat, int_power)
  | Nat(Divide) => TypedBin(Nat, Nat, Nat, int_divide)
  | Nat(LessThan) => TypedBin(Nat, Nat, Bool, just((<)))
  | Nat(LessThanOrEqual) => TypedBin(Nat, Nat, Bool, just((<=)))
  | Nat(GreaterThan) => TypedBin(Nat, Nat, Bool, just((>)))
  | Nat(GreaterThanOrEqual) => TypedBin(Nat, Nat, Bool, just((>=)))

  | Float(Plus) => TypedBin(Float, Float, Float, just((+.)))
  | Float(Minus) => TypedBin(Float, Float, Float, just((-.)))
  | Float(Times) => TypedBin(Float, Float, Float, just(( *. )))
  | Float(Power) => TypedBin(Float, Float, Float, just(( ** )))
  | Float(Divide) => TypedBin(Float, Float, Float, just((/.)))
  | Float(LessThan) => TypedBin(Float, Float, Bool, just((<)))
  | Float(LessThanOrEqual) => TypedBin(Float, Float, Bool, just((<=)))
  | Float(GreaterThan) => TypedBin(Float, Float, Bool, just((>)))
  | Float(GreaterThanOrEqual) => TypedBin(Float, Float, Bool, just((>=)))
  | Float(Equals) => TypedBin(Float, Float, Bool, just((==)))
  | Float(NotEquals) => TypedBin(Float, Float, Bool, just((!=)))

  | String(Concat) => TypedBin(String, String, String, just((++)))

  | Bool(And) => TypedBin(Bool, Bool, Bool, just((&&))) // Note: booleans have extra short-cutting rules in transition
  | Bool(Or) => TypedBin(Bool, Bool, Bool, just((||)))
  };

let semantics_of_bin_op = (op: op_bin): bin_semantics => {
  let defined = (op: op_bin_atom): bin_semantics =>
    switch (semantics_of_atom_op(op)) {
    | TypedBin(x, y, z, f) => Defined(x, y, z, f)
    };
  switch (op) {
  | Int(op) => defined(Int(op))
  | SInt(op) => defined(SInt(op))
  | Nat(Minus) =>
    Undefined(
      "Cannot subtract natural numbers, for truncated subtraction use `monus`",
    )
  | Nat(Plus) => defined(Nat(Plus))
  | Nat(Times) => defined(Nat(Times))
  | Nat(Power) => defined(Nat(Power))
  | Nat(Divide) => defined(Nat(Divide))
  | Nat(LessThan) => defined(Nat(LessThan))
  | Nat(LessThanOrEqual) => defined(Nat(LessThanOrEqual))
  | Nat(GreaterThan) => defined(Nat(GreaterThan))
  | Nat(GreaterThanOrEqual) => defined(Nat(GreaterThanOrEqual))
  | Float(op) => defined(Float(op))
  | Bool(op) => defined(Bool(op))
  | String(op) => defined(String(op))
  | Poly(op) => DefinedPoly(op)
  };
};

/* ========== BUILTINS ========== */

let op_name = (op: op_bin_atom): string =>
  switch (op) {
  | Int(Plus) => "int_plus"
  | Int(Minus) => "int_minus"
  | Int(Times) => "int_times"
  | Int(Power) => "int_power"
  | Int(Divide) => "int_divide"
  | Int(LessThan) => "int_lt"
  | Int(LessThanOrEqual) => "int_lte"
  | Int(GreaterThan) => "int_gt"
  | Int(GreaterThanOrEqual) => "int_gte"
  | SInt(Plus) => "sint_plus"
  | SInt(Minus) => "sint_minus"
  | SInt(Times) => "sint_times"
  | SInt(Power) => "sint_power"
  | SInt(Divide) => "sint_divide"
  | SInt(LessThan) => "sint_lt"
  | SInt(LessThanOrEqual) => "sint_lte"
  | SInt(GreaterThan) => "sint_gt"
  | SInt(GreaterThanOrEqual) => "sint_gte"
  | Nat(Plus) => "nat_plus"
  | Nat(Times) => "nat_times"
  | Nat(Power) => "nat_power"
  | Nat(Divide) => "nat_divide"
  | Nat(LessThan) => "nat_lt"
  | Nat(LessThanOrEqual) => "nat_lte"
  | Nat(GreaterThan) => "nat_gt"
  | Nat(GreaterThanOrEqual) => "nat_gte"
  | Float(Plus) => "float_plus"
  | Float(Minus) => "float_minus"
  | Float(Times) => "float_times"
  | Float(Power) => "float_power"
  | Float(Divide) => "float_divide"
  | Float(LessThan) => "float_lt"
  | Float(LessThanOrEqual) => "float_lte"
  | Float(GreaterThan) => "float_gt"
  | Float(GreaterThanOrEqual) => "float_gte"
  | Float(Equals) => "float_eq"
  | Float(NotEquals) => "float_neq"
  | String(Concat) => "string_concat"
  | Bool(And) => "bool_and"
  | Bool(Or) => "bool_or"
  };

let builtin_of_op = (op: op_bin_atom): Atom.builtin =>
  switch (semantics_of_atom_op(op)) {
  | TypedBin(x, y, z, f) => TwoFun(x, y, z, f)
  };
