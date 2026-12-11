open Util;
open Poly;

[@deriving (show({with_path: false}), sexp, yojson)]
type mode =
  | Nat
  | Int
  | SInt
  | Float;

let default_mode = Int;

/* ========== DEFINITIONS ========== */

[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type op_un_bool =
  | Not;

/* BitNot is bitwise complement, `~x` (Motoko spells it `^x`; in Hazel
   `^` begins livelit names). It is defined on Int and SInt only: the
   complement of a natural number is negative, and a Float has no bits
   to complement. */
[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type op_un_num =
  | Minus
  | BitNot;

[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type op_bin_bool =
  | And
  | Or;

[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type op_bin_num =
  | Plus
  | Minus
  | Times
  | Power
  | Divide
  | LessThan
  | LessThanOrEqual
  | GreaterThan
  | GreaterThanOrEqual
  /* Bit operations, after Motoko's: `&`, `.|.`, `~` (Motoko's `|` and
     `^`), `<<`, `>>`, `<<>`, `<>>`. Integer-only: they have no Float
     counterpart (op_bin_float_of_num returns None for them). */
  | BitAnd
  | BitOr
  | BitXor
  | ShiftLeft
  | ShiftRight
  | RotateLeft
  | RotateRight;

/* The bit operations among the numeric ops: integer-only, so no
   class or `use` mode re-kinds them to Float. */
let is_bitwise: op_bin_num => bool =
  fun
  | BitAnd
  | BitOr
  | BitXor
  | ShiftLeft
  | ShiftRight
  | RotateLeft
  | RotateRight => true
  | Plus
  | Minus
  | Times
  | Power
  | Divide
  | LessThan
  | LessThanOrEqual
  | GreaterThan
  | GreaterThanOrEqual => false;

/* Float gets its own Equals/NotEquals (surfaced as `==.`/`!=.`) rather
   than reusing op_bin_poly, because IEEE float equality isn't structural
   (e.g. NaN != NaN) and we want the type checker/evaluator to distinguish
   it from polymorphic equality. Int/Nat/SInt equality goes through
   op_bin_poly below. */
[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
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

/* None for the bit operations, which have no Float counterpart. */
let op_bin_float_of_num: op_bin_num => option(op_bin_float) =
  fun
  | Plus => Some(Plus)
  | Minus => Some(Minus)
  | Times => Some(Times)
  | Power => Some(Power)
  | Divide => Some(Divide)
  | LessThan => Some(LessThan)
  | LessThanOrEqual => Some(LessThanOrEqual)
  | GreaterThan => Some(GreaterThan)
  | GreaterThanOrEqual => Some(GreaterThanOrEqual)
  | BitAnd
  | BitOr
  | BitXor
  | ShiftLeft
  | ShiftRight
  | RotateLeft
  | RotateRight => None;

[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type op_bin_string =
  | Concat;

[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type op_bin_poly =
  | Equals
  | NotEquals;

[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type op_un =
  | Int(op_un_num)
  | Nat(op_un_num)
  | SInt(op_un_num)
  | Float(op_un_num)
  | Bool(op_un_bool);

[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type op_bin =
  | Int(op_bin_num)
  | SInt(op_bin_num)
  | Nat(op_bin_num)
  | Float(op_bin_float)
  | Bool(op_bin_bool)
  | String(op_bin_string)
  | Poly(op_bin_poly);

/* Lift a numeric op to the cls-correct BinOp, or None for non-numeric
 * classes (and for a bit operation at Float). */
let numeric_bin_op = (cls: Atom.cls, op: op_bin_num): option(op_bin) =>
  switch (cls) {
  | Int => Some(Int(op))
  | SInt => Some(SInt(op))
  | Nat => Some(Nat(op))
  | Float => Option.map(op_bin_float_of_num(op), ~f=(f): op_bin => Float(f))
  | Bool
  | String => None
  };

[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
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
  | (_, None, None) => Ok(lit)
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
  | (Int(n), Some(Bool | String), None) => Ok(Int(n))
  | (SInt(n), _, _) => Ok(SInt(n))
  | (Float(n), _, _) => Ok(Float(n))
  | (Bool(b), _, _) => Ok(Bool(b))
  | (String(s), _, _) => Ok(String(s))
  | (Nat(n), _, _) => Ok(Nat(n))
  };
};

/* Re-kind a numeric unary op to Float, unless it is bitwise complement,
   which is integer-only: a Float context leaves it as it was, so a
   Float operand is an ordinary type error (as for the binary bit
   operations, see replace_bin_op). */
let un_op_to_float = (op: op_un, o: op_un_num): op_un =>
  switch (o) {
  | Minus => Float(o)
  | BitNot => op
  };

let replace_un_op = (op: op_un, use_mode: option(mode)): op_un => {
  switch (op, use_mode) {
  | (op, None) => op
  | (Int(o) | Nat(o) | Float(o) | SInt(o), Some(Int)) => Int(o)
  | (Int(o) | Nat(o) | Float(o) | SInt(o), Some(SInt)) => SInt(o)
  | (Int(o) | Nat(o) | Float(o) | SInt(o), Some(Nat)) => Nat(o)
  | (Int(o) | Nat(o) | Float(o) | SInt(o), Some(Float)) =>
    un_op_to_float(op, o)
  | (Bool(o), _) => Bool(o)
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
    | (Some(Float), _) => un_op_to_float(op, o)
    | (Some(SInt), _) => SInt(o)
    | (_, Some(Float)) => un_op_to_float(op, o)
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
  /* the bit operations have no Float counterpart: under `use Float` they
     stay integer operations */
  | (Int(o), Some(Float)) =>
    switch (op_bin_float_of_num(o)) {
    | Some(f) => Float(f)
    | None => Int(o)
    }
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
  | Minus => "Integer Negation"
  | BitNot => "Bitwise Complement";

let show_unop: op_un => string =
  fun
  | Bool(op) => show_op_un_bool(op)
  | Float(Minus) => "Float Negation"
  | Float(op)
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
  | GreaterThanOrEqual => "Greater Than or Equal"
  | BitAnd => "Bitwise And"
  | BitOr => "Bitwise Or"
  | BitXor => "Bitwise Exclusive Or"
  | ShiftLeft => "Shift Left"
  | ShiftRight => "Shift Right"
  | RotateLeft => "Rotate Left"
  | RotateRight => "Rotate Right";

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
  | Int(BitNot) => Defined(Int, Int, just(Bigint.bit_not))
  | SInt(BitNot) => Defined(SInt, SInt, just(Int.bit_not))
  | Nat(BitNot) =>
    Undefined(
      "Cannot complement a natural number: the complement of n is -n - 1",
    )
  | Float(BitNot) => Undefined("Bitwise complement needs an integer")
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

/* Bit operations.

   Int and Nat are unbounded, so their bitwise and/or/xor/complement act
   on an infinite two's complement representation (as in Python or
   Zarith): ~x == -x - 1, and -1 has every bit set. Shifts are exact:
   x << n == x * 2^n, and x >> n == floor(x / 2^n) (arithmetic). A
   negative count is a dynamic error; so is a left-shift count too big
   for an OCaml int (IntegerTooBig), while a right shift by such a count is 0 or -1.
   Rotation needs a width, so it is undefined on Int and Nat.

   SInt follows Motoko's Int64: the count of a shift or rotation is
   taken modulo 64 (so it is never an error, and -1 means 63), `<<`
   drops the bits it shifts past bit 63, and `>>` copies the sign bit.
   The work is done in Int64. SInt has 64 bits, but until #2828 lands
   its value is held in an OCaml int, which can be narrower; a 64-bit
   result the OCaml int cannot hold is an IntegerTooBig error rather
   than a silent wrap. And, or, xor and complement always fit. */
let int_shift_count = (n: Bigint.t): result(option(int), _) =>
  if (Bigint.is_negative(n)) {
    Error(InvalidOperationError.NegativeShift);
  } else {
    Ok(Bigint.to_int(n));
  };
let int_shift_left = (x, n) =>
  switch (int_shift_count(n)) {
  | Error(e) => Error(e)
  | Ok(Some(k)) => Ok(Bigint.shift_left(x, k))
  | Ok(None) => Error(InvalidOperationError.IntegerTooBig)
  };
let int_shift_right = (x, n) =>
  switch (int_shift_count(n)) {
  | Error(e) => Error(e)
  | Ok(Some(k)) => Ok(Bigint.shift_right(x, k))
  | Ok(None) => Ok(Bigint.is_negative(x) ? Bigint.minus_one : Bigint.zero)
  };
/* The count modulo 64; `land` is a Euclidean modulus for a power of
   two, so negative counts wrap too. */
let sint_count = (n: int): int => n land 63;
let sint_of_int64 = (r: Int64.t): result(int, InvalidOperationError.t) =>
  switch (Int64.to_int(r)) {
  | Some(i) => Ok(i)
  | None => Error(InvalidOperationError.IntegerTooBig)
  };
let sint_shift_left = (x, n) =>
  sint_of_int64(Int64.shift_left(Int64.of_int(x), sint_count(n)));
let sint_shift_right = (x, n) =>
  sint_of_int64(Int64.shift_right(Int64.of_int(x), sint_count(n)));
let sint_rotate_left = (x, n) => {
  let k = sint_count(n);
  let v = Int64.of_int(x);
  if (k == 0) {
    Ok(x);
  } else {
    sint_of_int64(
      Int64.bit_or(
        Int64.shift_left(v, k),
        Int64.shift_right_logical(v, 64 - k),
      ),
    );
  };
};
let sint_rotate_right = (x, n) => sint_rotate_left(x, - n);
let no_rotation = "Rotation needs a fixed width: write it under `use SInt in`";

let semantics_of_bin_op = (op: op_bin): bin_semantics =>
  switch (op) {
  | Int(Plus) => Defined(Int, Int, Int, just(Bigint.(+)))
  | Int(Minus) => Defined(Int, Int, Int, just(Bigint.(-)))
  | Int(Times) => Defined(Int, Int, Int, just(Bigint.( * )))
  | Int(Power) => Defined(Int, Int, Int, int_power)
  | Int(Divide) => Defined(Int, Int, Int, int_divide)
  | Int(LessThan) => Defined(Int, Int, Bool, just((<)))
  | Int(LessThanOrEqual) => Defined(Int, Int, Bool, just((<=)))
  | Int(GreaterThan) => Defined(Int, Int, Bool, just((>)))
  | Int(GreaterThanOrEqual) => Defined(Int, Int, Bool, just((>=)))
  | Int(BitAnd) => Defined(Int, Int, Int, just(Bigint.bit_and))
  | Int(BitOr) => Defined(Int, Int, Int, just(Bigint.bit_or))
  | Int(BitXor) => Defined(Int, Int, Int, just(Bigint.bit_xor))
  | Int(ShiftLeft) => Defined(Int, Int, Int, int_shift_left)
  | Int(ShiftRight) => Defined(Int, Int, Int, int_shift_right)
  | Int(RotateLeft | RotateRight) => Undefined(no_rotation)

  | SInt(Plus) => Defined(SInt, SInt, SInt, just((+)))
  | SInt(Minus) => Defined(SInt, SInt, SInt, just((-)))
  | SInt(Times) => Defined(SInt, SInt, SInt, just(( * )))
  | SInt(Power) => Defined(SInt, SInt, SInt, sint_power)
  | SInt(Divide) => Defined(SInt, SInt, SInt, sint_divide)
  | SInt(LessThan) => Defined(SInt, SInt, Bool, just((<)))
  | SInt(LessThanOrEqual) => Defined(SInt, SInt, Bool, just((<=)))
  | SInt(GreaterThan) => Defined(SInt, SInt, Bool, just((>)))
  | SInt(GreaterThanOrEqual) => Defined(SInt, SInt, Bool, just((>=)))
  | SInt(BitAnd) => Defined(SInt, SInt, SInt, just(Int.bit_and))
  | SInt(BitOr) => Defined(SInt, SInt, SInt, just(Int.bit_or))
  | SInt(BitXor) => Defined(SInt, SInt, SInt, just(Int.bit_xor))
  | SInt(ShiftLeft) => Defined(SInt, SInt, SInt, sint_shift_left)
  | SInt(ShiftRight) => Defined(SInt, SInt, SInt, sint_shift_right)
  | SInt(RotateLeft) => Defined(SInt, SInt, SInt, sint_rotate_left)
  | SInt(RotateRight) => Defined(SInt, SInt, SInt, sint_rotate_right)

  | Nat(Plus) => Defined(Nat, Nat, Nat, just(Bigint.(+)))
  | Nat(Minus) =>
    Undefined(
      "Cannot subtract natural numbers, for truncated subtraction use `monus`",
    )
  | Nat(Times) => Defined(Nat, Nat, Nat, just(Bigint.( * )))
  | Nat(Power) => Defined(Nat, Nat, Nat, just(Bigint.pow))
  | Nat(Divide) => Defined(Nat, Nat, Nat, int_divide)
  | Nat(LessThan) => Defined(Nat, Nat, Bool, just((<)))
  | Nat(LessThanOrEqual) => Defined(Nat, Nat, Bool, just((<=)))
  | Nat(GreaterThan) => Defined(Nat, Nat, Bool, just((>)))
  | Nat(GreaterThanOrEqual) => Defined(Nat, Nat, Bool, just((>=)))
  | Nat(BitAnd) => Defined(Nat, Nat, Nat, just(Bigint.bit_and))
  | Nat(BitOr) => Defined(Nat, Nat, Nat, just(Bigint.bit_or))
  | Nat(BitXor) => Defined(Nat, Nat, Nat, just(Bigint.bit_xor))
  | Nat(ShiftLeft) => Defined(Nat, Nat, Nat, int_shift_left)
  | Nat(ShiftRight) => Defined(Nat, Nat, Nat, int_shift_right)
  | Nat(RotateLeft | RotateRight) => Undefined(no_rotation)

  | Float(Plus) => Defined(Float, Float, Float, just((+.)))
  | Float(Minus) => Defined(Float, Float, Float, just((-.)))
  | Float(Times) => Defined(Float, Float, Float, just(( *. )))
  | Float(Power) => Defined(Float, Float, Float, just(( ** )))
  | Float(Divide) => Defined(Float, Float, Float, just((/.)))
  | Float(LessThan) => Defined(Float, Float, Bool, just((<)))
  | Float(LessThanOrEqual) => Defined(Float, Float, Bool, just((<=)))
  | Float(GreaterThan) => Defined(Float, Float, Bool, just((>)))
  | Float(GreaterThanOrEqual) => Defined(Float, Float, Bool, just((>=)))
  | Float(Equals) => Defined(Float, Float, Bool, just((==)))
  | Float(NotEquals) => Defined(Float, Float, Bool, just((!=)))

  | String(Concat) => Defined(String, String, String, just((++)))

  | Bool(And) => Defined(Bool, Bool, Bool, just((&&))) // Note: booleans have extra short-cutting rules in transition
  | Bool(Or) => Defined(Bool, Bool, Bool, just((||)))

  | Poly(Equals) => DefinedPoly(Equals)
  | Poly(NotEquals) => DefinedPoly(NotEquals)
  };

/* ========== BUILTINS ========== */

let op_name = (op: op_bin): string =>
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
  | Int(BitAnd) => "int_bit_and"
  | Int(BitOr) => "int_bit_or"
  | Int(BitXor) => "int_bit_xor"
  | Int(ShiftLeft) => "int_shift_left"
  | Int(ShiftRight) => "int_shift_right"
  | Int(RotateLeft) => "int_rotate_left"
  | Int(RotateRight) => "int_rotate_right"
  | SInt(Plus) => "sint_plus"
  | SInt(Minus) => "sint_minus"
  | SInt(Times) => "sint_times"
  | SInt(Power) => "sint_power"
  | SInt(Divide) => "sint_divide"
  | SInt(LessThan) => "sint_lt"
  | SInt(LessThanOrEqual) => "sint_lte"
  | SInt(GreaterThan) => "sint_gt"
  | SInt(GreaterThanOrEqual) => "sint_gte"
  | SInt(BitAnd) => "sint_bit_and"
  | SInt(BitOr) => "sint_bit_or"
  | SInt(BitXor) => "sint_bit_xor"
  | SInt(ShiftLeft) => "sint_shift_left"
  | SInt(ShiftRight) => "sint_shift_right"
  | SInt(RotateLeft) => "sint_rotate_left"
  | SInt(RotateRight) => "sint_rotate_right"
  | Nat(Plus) => "nat_plus"
  | Nat(Minus) => "nat_minus"
  | Nat(Times) => "nat_times"
  | Nat(Power) => "nat_power"
  | Nat(Divide) => "nat_divide"
  | Nat(LessThan) => "nat_lt"
  | Nat(LessThanOrEqual) => "nat_lte"
  | Nat(GreaterThan) => "nat_gt"
  | Nat(GreaterThanOrEqual) => "nat_gte"
  | Nat(BitAnd) => "nat_bit_and"
  | Nat(BitOr) => "nat_bit_or"
  | Nat(BitXor) => "nat_bit_xor"
  | Nat(ShiftLeft) => "nat_shift_left"
  | Nat(ShiftRight) => "nat_shift_right"
  | Nat(RotateLeft) => "nat_rotate_left"
  | Nat(RotateRight) => "nat_rotate_right"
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
  | Poly(Equals) => "poly_eq"
  | Poly(NotEquals) => "poly_neq"
  };

let builtins = {
  Atom.(
    all_of_op_bin
    |> List.filter_map(~f=op =>
         switch (semantics_of_bin_op(op)) {
         | Undefined(_) => None
         | DefinedPoly(_) => None
         | Defined(x, y, z, f) => Some((op_name(op), TwoFun(x, y, z, f)))
         }
       )
  );
};
