/* Written names and resolved sites, transitively through the types of
   those bindings. Keep with the source and expectation that gave them. */
type t;
let inputs: (~ctx: Ctx.t, ~expected: option(Typ.t), Pat.t, Exp.t) => t;
let same: (~before: Ctx.t, ~after: Ctx.t, t) => bool;
