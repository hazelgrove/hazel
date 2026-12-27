[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = int;
let max: t;
let type_dot: t;
let type_sum_ap: int;
let type_plus: t;
let type_arrow: t;
let type_prod: int;
let type_binder: int;
let dot: t;
let ap: int;
let asc: t;
let neg: int;
let power: t;
let mult: t;
let not_: int;
let plus: t;
let cons: t;
let concat: t;
let eqs: t;
let and_: t;
let or_: t;
let impl: int;
let concave_grout: int;
let semi: t;
let if_: int;
let fun_: int;
let lab: int;
let case_: int;
let comma: int;
let let_: int;
let rule_sep: int;
let mod_seq: int;
let ann: int;
let min: int;
let compare: (t, t) => int;
let associativity: t => option(Util.Direction.t);
/* Whether an operand between an operator of precedence `left` and one of
   precedence `right` belongs to the right one */
let right_takes_operand: (~left: t, ~right: t) => bool;
let of_bin_op: Operators.op_bin => t;

let of_exp: Exp.t => t;
let is_float_by_form: Exp.t => bool;
let needs_parens: (~assoc: bool, t, Exp.t) => bool;
