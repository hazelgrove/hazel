type parameter;
type value_parameter = {
  pattern: TermBase.Pat.t,
  site: Util.Id.t,
};
let value_params_with_sites: list(parameter) => list(value_parameter);
let value_params: list(parameter) => list(TermBase.Pat.t);
let desugar_module:
  (TermBase.MPat.t, TermBase.Exp.t) => (TermBase.MPat.t, TermBase.Exp.t);
let detect:
  TermBase.Pat.t =>
  option((TermBase.Pat.t, list(parameter), option(TermBase.Typ.t)));
/* The pattern of the names a `let` with this binder binds in its body. */
let binder: TermBase.Pat.t => TermBase.Pat.t;
/* The binder and definition of a `let`, written with `fun` where they use the
   sugar, and as they are where they do not. */
let desugar:
  (TermBase.Pat.t, TermBase.Exp.t) => (TermBase.Pat.t, TermBase.Exp.t);
let desugar_item: TermBase.Mod.t => TermBase.Mod.t;
