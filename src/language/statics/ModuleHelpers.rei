/* A type a module exports: its name, its type, and the id of the
   definition that binds it (where jump-to-definition and var-highlight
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
let single_bound_var: Pat.t => option(Var.t);
/* The type aliases that a definition checked against [ana] exports to the
   name it is bound to, as one labeled tuple type. None when it exports
   none: it is not a module, or is one under an implicit `typfun`. */
let definition_type_exports: (Ctx.t, ~ana: Typ.t, Exp.t) => option(Typ.t);
/* The value bindings in the closing tuple, in export order. */
let value_exports: list(Mod.t) => list(value_export);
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
/* The label an item of a signature declares a value or a module by, and where
   its name is written */
let signature_label: Sig.t => option((Label.t, Any.t));
let reclassify_expanded_module_items:
  (list(Mod.t), StaticsBase.Map.t) => StaticsBase.Map.t;
let module_actual_type:
  (~ctx: Ctx.t, list(value_export), StaticsBase.Map.t) => Typ.t;
/* The elaboration of a module from that of its expansion, and the path to the
   tuple that closes it: the items, each inside the one before, and the tuple. */
let module_elab: (~module_exp_id: Id.t, Exp.t) => (Exp.t, list(Exp.t));
/* Strips the module pattern's signature, keeping the definition checked by
   Let: its expected type may include an implicit quantifier. */
let moduleexp_elab: Exp.t => Exp.t;
/* Whether an expression of a tuple type is a module: one written out, or its
   name. */
let names_module: Exp.t => bool;
