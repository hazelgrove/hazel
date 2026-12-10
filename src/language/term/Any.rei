include (module type of {
  include TermBase.Any;
});
let fast_equal: (Equality.Any.t, Equality.Any.t) => bool;
let equal: (Equality.Any.t, Equality.Any.t) => bool;
let is_exp: t => option(TermBase.Exp.t);
let is_pat: t => option(TermBase.Pat.t);
let is_typ: t => option(TermBase.Typ.t);
let is_drv_exp: t => option(DrvTermBase.Exp.t);
let drv_hole: list(TermBase.Any.t) => DrvTermBase.type_hole;
let is_mod: t => option(TermBase.Mod.t);
let is_sig: t => option(TermBase.Sig.t);
let ids: Grammar.any_t(IdTagged.IdTag.t) => list(Id.t);
let rep_id: TermBase.any_t => Id.t;
let written_apart: t => t;
