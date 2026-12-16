/* How a proof step's outgoing goal relates to its incoming one, read
 * incoming first: `Le` says incoming <= outgoing.
 *
 * `ImpliedBy` (`<==`): the outgoing goal implies the incoming one, so a
 * chain that reaches `true` still proves the goal it started from. The
 * order relations relate Int terms, which a focus's steps act on, and
 * lift to `ImpliedBy` on the goal around them (`Laws`). */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t =
  | Equal
  | ImpliedBy
  | Le
  | Lt
  | Ge
  | Gt;

/* The same steps read outgoing first. `ImpliedBy` has no converse among
 * these: the stepper only proves goals from what implies them. */
let flip: t => option(t) =
  fun
  | Equal => Some(Equal)
  | Le => Some(Ge)
  | Lt => Some(Gt)
  | Ge => Some(Le)
  | Gt => Some(Lt)
  | ImpliedBy => None;

/* The non-strict relation a strict one implies (`le_of_lt`). */
let non_strict: t => t =
  fun
  | Lt => Le
  | Gt => Ge
  | (Equal | ImpliedBy | Le | Ge) as r => r;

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
  | Le => "<="
  | Lt => "<"
  | Ge => ">="
  | Gt => ">";

let glyph: t => string =
  fun
  | Equal => "≡"
  | ImpliedBy => "⇐"
  | Le => "≤"
  | Lt => "<"
  | Ge => "≥"
  | Gt => ">";
