include (module type of {
  include StaticsBase;
});
let free_constructor_syn_ty: Constructor.t => Typ.t;
let syn_marks_match:
  (Ctx.t, list(Typ.t), list(Id.t)) => (Typ.t, list(Mark.t));
let ctr_ana_typ: (Ctx.t, Typ.t, Constructor.t) => option(Typ.t);
let syn_marks_ctr:
  (Ctx.t, Constructor.t, Typ.t, option(option(Typ.t))) =>
  (Typ.t, list(Mark.t));
