type value_export = {
  name: Var.t,
  pat: Pat.t,
};
type lowered = {
  expanded: Exp.t,
  value_exports: list(value_export),
};
let collect_module_refs_in_typ: (Ctx.t, Id.t, Typ.t) => CoCtx.t;
let collect_pat_type_refs:
  (Ctx.t, Grammar.pat_t(IdTagged.IdTag.t)) => CoCtx.t;
let mpat_to_pat: MPat.t => Pat.t;
let single_bound_var: Pat.t => option(Var.t);
let pat_for_bound_name: (Var.t, Pat.t) => Pat.t;
let modlet_bound_vars: Pat.t => list(Var.t);
let item_bound_names: Mod.t => list(Var.t);
let collect_later_names: list(Mod.t) => list(Var.t);
let value_exports: list(Mod.t) => list(value_export);
let labeled_tuple_exp: list(value_export) => Exp.t;
let extract_ana_labels: Typ.t => list((Var.t, Typ.t));
let type_exports_type: list((Var.t, Typ.t)) => Typ.t;
let type_exports_alias_type: list((Var.t, Typ.t)) => option(Typ.t);
let collect_type_exports: (Ctx.t, list(Mod.t)) => list((Var.t, Typ.t));
let modlet_pat: (list((Var.t, Typ.t)), Pat.t) => Pat.t;
let wrap_item: (~ana_labels: list((Var.t, Typ.t)), Mod.t, Exp.t) => Exp.t;
let lower: (~ana: Typ.t=?, list(Mod.t)) => lowered;
let strip_module_sig_pats: Exp.t => Exp.t;
let strip_module_sig_pats_in_pat: Pat.t => Pat.t;
let restore_module_body_id: (~id: Util.Id.t, Exp.t) => Exp.t;
let reclassify_expanded_module_items:
  (list(Mod.t), StaticsBase.Map.t) => StaticsBase.Map.t;
let module_actual_type:
  (~ctx: Ctx.t, list(value_export), StaticsBase.Map.t) => Typ.t;
let module_elab: (~module_exp_id: Id.t, Exp.t) => Exp.t;
let moduleexp_elab: (~def_elab_direct: Exp.t, Exp.t) => Exp.t;
