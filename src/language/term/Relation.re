/* How a proof step's outgoing goal relates to its incoming one.
 * `ImpliedBy` (`<==`): the outgoing goal implies the incoming one, so a
 * chain that reaches `true` still proves the goal it started from. */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t =
  | Equal
  | ImpliedBy;

/* The relation of two steps in sequence. */
let compose = (r1: t, r2: t): t =>
  switch (r1, r2) {
  | (Equal, Equal) => Equal
  | (ImpliedBy, Equal)
  | (Equal, ImpliedBy)
  | (ImpliedBy, ImpliedBy) => ImpliedBy
  };

let glyph: t => string =
  fun
  | Equal => "≡"
  | ImpliedBy => "⇐";
