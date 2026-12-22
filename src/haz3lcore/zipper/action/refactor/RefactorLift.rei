/* Lifting a definition out of its enclosing function, and the inverse. */
type lift_enclosure =
  | LiftFun(Language.Exp.t, option(Language.Exp.t))
  | LiftSugar;
type lift_site_t = {
  ls_outer: Language.Exp.t,
  ls_enc: lift_enclosure,
  ls_block: list(Language.Exp.t),
  ls_crossed: list(string),
};
let lift_site: (~target: Id.t, Language.Exp.t) => option(lift_site_t);
let lift_wall_blockers: (~target: Id.t, Language.Exp.t) => list(Id.t);
let lift_function_impl: RefactorBase.impl;
type unlift_site = {
  helper: Language.Exp.t,
  name_pat: Language.Pat.t,
  helper_params: list((string, Id.t)),
  body: Language.Exp.t,
  caller: Language.Exp.t,
  caller_params: list((string, Id.t)),
  fun_body: Language.Exp.t,
  rebuild: Language.Exp.t => Language.Exp.t,
};
let unlift_site: (~target: Id.t, Language.Exp.t) => option(unlift_site);
let unlift_function_impl: RefactorBase.impl;
