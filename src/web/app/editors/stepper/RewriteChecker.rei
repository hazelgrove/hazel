open Language;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type refusal =
  | UnknownType
  | Float
  | HasHole
  | TooLarge
  | NotEqual;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type result =
  | Valid
  | Refused(refusal);

let refusal_message: refusal => string;

/* Whether an algebra step may replace `from_`, a part of `goal`, by `to_`.
   `ctx` is the context of the goal, whose variables stand for values.

   Both sides are read as polynomials over Int, SInt or Nat: literals, `+`,
   `-`, `*`, and `**` whose exponent is a constant. Any other operand of that
   type, such as a division or a function call, is opaque: equal only to
   itself. Accepted are sides that are the same polynomial and have the same
   operands that may fail or run forever. Then, whatever the variables stand
   for, either both sides have the same value or neither has one.

   Refused altogether are:
   - Float: its `+` and `*` round, so that they are not even associative;
   - an operand whose type is not known: `x + 0` fails on a string `x`;
   - an operand with a hole in it, as two holes can be filled differently. */
let check_rewrite:
  (~ctx: SemanticCtx.t, ~goal: Exp.t, ~from_: Exp.t, ~to_: Exp.t) => result;
