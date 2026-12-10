[@deriving (show({with_path: false}), sexp, yojson)]
type mode =
  | Nat
  | Int
  | SInt
  | Float;
let default_mode: mode;
[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type op_un_bool =
  | Not;
[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type op_un_num =
  | Minus;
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
  | GreaterThanOrEqual;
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
let op_bin_float_of_num: op_bin_num => op_bin_float;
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
let numeric_bin_op: (Atom.cls, op_bin_num) => option(op_bin);
[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type ap_direction =
  | Forward
  | Reverse;
type bad_literal =
  | BadInt(string);
let replace_literal:
  (Atom.t, option(Atom.cls), option(mode)) =>
  Core.result(Atom.t, bad_literal);
let replace_un_op: (op_un, option(mode)) => op_un;
let replace_un_op_cls: (op_un, option(Atom.cls), option(Atom.cls)) => op_un;
let replace_bin_op: (op_bin, option(mode)) => op_bin;
let show_unop: op_un => string;
let show_binop: op_bin => string;
type un_semantics =
  | Defined(
      Atom.kind('a),
      Atom.kind('b),
      'a => Core.result('b, InvalidOperationError.t),
    )
    : un_semantics
  | Undefined(string);
let semantics_of_un_op: op_un => un_semantics;
type bin_semantics =
  | Defined(
      Atom.kind('a),
      Atom.kind('b),
      Atom.kind('c),
      ('a, 'b) => Core.result('c, InvalidOperationError.t),
    )
    : bin_semantics
  | DefinedPoly(op_bin_poly)
  | Undefined(string);
let just: (('a, 'b) => 'c, 'a, 'b) => Core._result('c, 'd);
let int_power:
  (Util.Bigint.t, Util.Bigint.t) =>
  Core._result(Util.Bigint.t, InvalidOperationError.t);
let sint_power: (int, int) => Core._result(int, InvalidOperationError.t);
let int_divide:
  (Util.Bigint.t, Util.Bigint.t) =>
  Core._result(Util.Bigint.t, InvalidOperationError.t);
let sint_divide: (int, int) => Core._result(int, InvalidOperationError.t);
let semantics_of_bin_op: op_bin => bin_semantics;
let op_name: op_bin => string;
let builtins: list((string, Atom.builtin));
