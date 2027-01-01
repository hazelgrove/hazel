let detect:
  TermBase.Pat.t =>
  option((TermBase.Pat.t, list(TermBase.Pat.t), option(TermBase.Typ.t)));
/* The pattern of the names a `let` with this binder binds in its body. */
let binder: TermBase.Pat.t => TermBase.Pat.t;
/* The binder and definition of a `let`, written with `fun` where they use the
   sugar, and as they are where they do not. */
let desugar:
  (TermBase.Pat.t, TermBase.Exp.t) => (TermBase.Pat.t, TermBase.Exp.t);
let argument: (TermBase.Pat.t, TermBase.Pat.t) => TermBase.Pat.t;
let surface_of: TermBase.Pat.t => list((Id.t, Id.t));
