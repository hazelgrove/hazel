include (module type of StaticsBase);
let syn_marks_match:
  (Ctx.t, list(Typ.t), list(Id.t)) => (Typ.t, list(Mark.t));
let ctr_ana_typ: (Ctx.t, Typ.t, Constructor.t) => option(Typ.t);
let syn_marks_ctr:
  (Ctx.t, Constructor.t, Typ.t, option(option(Typ.t))) =>
  (Typ.t, list(Mark.t));
/* Normalize a constructor's type annotation, but keep it compact when the
   constructor's return type is an unshadowed builtin alias. */
let normalize_ctr_type: (Ctx.t, Typ.t) => Typ.t;
