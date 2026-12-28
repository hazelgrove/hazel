/* Written names and resolved sites, transitively through the types of
   those bindings. Keep with the source and expectation that gave them. */
type syntax =
  | Binding(Pat.t, Exp.t)
  | Statement(Exp.t)
  | Alias(bool, TPat.t, Typ.t);

type t;
let inputs: (~ctx: Ctx.t, ~expected: option(Typ.t), syntax) => t;
let identical: (syntax, syntax) => bool;
let key_term: syntax => Exp.t;
let same: (~before: Ctx.t, ~after: Ctx.t, t) => bool;
