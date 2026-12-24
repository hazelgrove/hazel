/* A type a module exports: its name, its type, and the id of the
   declaration that binds it (where jump-to-definition and var-highlight
   on `M.T` land). */
type type_export = {
  name: Var.t,
  typ: Typ.t,
  binding_id: Id.t,
};
type value_export = {
  name: Var.t,
  /* What has the member's type: its name, or `f(x)` for a function's. */
  pat: Pat.t,
  /* Its name, where an error about it is shown. */
  name_pat: Pat.t,
};

type lowered = {
  expanded: Exp.t,
  /* In the order of the signature's members, where there is one. */
  value_exports: list(value_export),
  /* Those that the signature does not have, each with its error. */
  too_many: list((value_export, list(Mark.t))),
  /* Whether each member of the signature is there. */
  none_missing: bool,
};
let collect_module_refs_in_typ: (Ctx.t, Id.t, Typ.t) => CoCtx.t;
let collect_pat_type_refs:
  (Ctx.t, Grammar.pat_t(IdTagged.IdTag.t)) => CoCtx.t;
let mpat_to_pat: MPat.t => Pat.t;
let single_bound_var: Pat.t => option(Var.t);
let type_exports_alias_type: list(type_export) => option(Typ.t);
let collect_type_exports: (Ctx.t, list(Mod.t)) => list(type_export);
/* A module as nested lets around the tuple of its members, checked against its
   signature `ana`, if that is one */
let lower: (~ctx: Ctx.t, ~ana: Typ.t, list(Mod.t)) => lowered;
/* The members of other types than the signature `ana` has for them, each with
   its error, `actual` being the module's type */
let of_other_types:
  (Ctx.t, ~ana: Typ.t, ~actual: Typ.t, list(value_export)) =>
  list((value_export, list(Mark.t)));
/* Puts errors on the names of members */
let mark_members:
  (list((value_export, list(Mark.t))), StaticsBase.Map.t) =>
  StaticsBase.Map.t;
/* The name an item of a signature declares a value or a module by, and where */
let signature_name: Sig.t => option((Var.t, Any.t));
let reclassify_expanded_module_items:
  (list(Mod.t), StaticsBase.Map.t) => StaticsBase.Map.t;
let module_actual_type:
  (~ctx: Ctx.t, list(value_export), StaticsBase.Map.t) => Typ.t;
let module_elab: (~module_exp_id: Id.t, Exp.t) => Exp.t;
let moduleexp_elab: Exp.t => Exp.t;
/* Whether an expression of a tuple type is a module: one written out, or its
   name. */
let names_module: Exp.t => bool;
