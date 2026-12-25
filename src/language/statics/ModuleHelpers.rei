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
let type_exports_alias_type: list(type_export) => option(Typ.t);
let collect_type_exports: (Ctx.t, list(Mod.t)) => list(type_export);
let lower: (~ana: Typ.t=?, list(Mod.t)) => lowered;
let reclassify_expanded_module_items:
  (list(Mod.t), StaticsBase.Map.t) => StaticsBase.Map.t;
let module_actual_type:
  (~ctx: Ctx.t, list(value_export), StaticsBase.Map.t) => Typ.t;
/* The elaboration of a module from that of its expansion, and the path to the
   tuple that closes it: the items, each inside the one before, and the tuple. */
let module_elab: (~module_exp_id: Id.t, Exp.t) => (Exp.t, list(Exp.t));
let moduleexp_elab: (~def_elab_direct: Exp.t, Exp.t) => Exp.t;
/* Whether an expression of a tuple type is a module: one written out, or its
   name. */
let names_module: Exp.t => bool;
