/* How a proof step's outgoing goal relates to its incoming one, read
 * incoming first: `Le` says incoming <= outgoing.
 *
 * `ImpliedBy` (`<==`): the outgoing goal implies the incoming one, so a
 * chain that reaches `true` still proves the goal it started from.
 * `Implies` (`==>`) is its converse, for a focus where a stronger part
 * would weaken the goal, as under `!`. The order relations relate Int
 * terms, which a focus's steps act on. Steps on a part lift to steps on
 * the goal around it (`Laws`). */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t =
  | Equal
  | ImpliedBy
  | Implies
  | Le
  | Lt
  | Ge
  | Gt;

let all = [Equal, ImpliedBy, Implies, Le, Lt, Ge, Gt];

/* The same steps read outgoing first. */
let flip: t => t =
  fun
  | Equal => Equal
  | ImpliedBy => Implies
  | Implies => ImpliedBy
  | Le => Ge
  | Lt => Gt
  | Ge => Le
  | Gt => Lt;

/* The non-strict relation a strict one implies (`le_of_lt`). */
let non_strict: t => t =
  fun
  | Lt => Le
  | Gt => Ge
  | (Equal | ImpliedBy | Implies | Le | Ge) as r => r;

/* The comparison an operator states between its operands. */
let of_comparison: Operators.op_bin_num => option(t) =
  fun
  | LessThan => Some(Lt)
  | LessThanOrEqual => Some(Le)
  | GreaterThan => Some(Gt)
  | GreaterThanOrEqual => Some(Ge)
  | Plus
  | Minus
  | Times
  | Power
  | Divide => None;

/* As written before a step, and as its operator in a comparison. */
let token: t => string =
  fun
  | Equal => "=="
  | ImpliedBy => "<=="
  | Implies => "==>"
  | Le => "<="
  | Lt => "<"
  | Ge => ">="
  | Gt => ">";

let glyph: t => string =
  fun
  | Equal => "≡"
  | ImpliedBy => "⇐"
  | Implies => "⇒"
  | Le => "≤"
  | Lt => "<"
  | Ge => "≥"
  | Gt => ">";
