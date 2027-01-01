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

/* For all values of the variables in ctx, a valid replacement of from_
   in goal by to_ preserves the numeric result, including having no value.
   Both terms are elaborated. We compare polynomials over Int, SInt or Nat
   with constant nonnegative powers, up to an expansion limit. We refuse
   Float arithmetic, unknown operand types, static errors and holes.

   A division, call or other opaque operand is equal only to itself. It
   must occur on both sides since it may fail or diverge. This applies
   even to variables bound inside the goal, such as function parameters. */
let check_rewrite:
  (~ctx: SemanticCtx.t, ~goal: Exp.t, ~from_: Exp.t, ~to_: Exp.t) => result;
