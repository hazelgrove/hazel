let collect_module_refs_in_typ: (Ctx.t, Id.t, Typ.t) => CoCtx.t;
let collect_pat_type_refs:
  (Ctx.t, Grammar.pat_t(IdTagged.IdTag.t)) => CoCtx.t;
let mpat_to_pat: MPat.t => Pat.t;
/* The module path an expression denotes, if any. */
let path_of_exp: (Ctx.t, Exp.t) => option(Typ.t);
/* A module `let` pattern annotated with the types the signature expects. */
let modlet_pat: (list((Var.t, Typ.t)), Pat.t) => Pat.t;
/* Module items lowered to nested Let/TyAlias wrappers for type checking. */
let lower: (~ana_items: option(list(Sig.t)), list(Mod.t)) => Exp.t;
let reclassify_expanded_module_items:
  (list(Mod.t), StaticsBase.Map.t) => StaticsBase.Map.t;
/* The signature synthesized for a module body. */
let module_sig_type: (~ctx: Ctx.t, list(Mod.t), StaticsBase.Map.t) => Typ.t;
let missing_items: (~ana_items: option(list(Sig.t)), Typ.t) => list(Sig.t);
let member_names: list(Sig.t) => list(Var.t);
let has_hole_binder: list(Mod.t) => bool;
let assume_members: (Typ.t, list(Sig.t)) => Typ.t;
let check_ana_type_members:
  (~ana_items: option(list(Sig.t)), list(Mod.t), StaticsBase.Map.t) =>
  (StaticsBase.Map.t, list(Var.t));
/* Inverse of the lowering over the checked chain: the module's items with
   their elaborated definitions. */
let refold_module_elab: (list(Mod.t), Exp.t) => list(Mod.t);
let moduleexp_elab: (~def_elab_direct: Exp.t, Exp.t) => Exp.t;
