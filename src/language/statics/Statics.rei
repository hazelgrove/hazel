include (module type of StaticsBase);

/* What checking one item of a module alone needs of the rest of it: what the
   signature expects of the members it exports, the names it exports, what the
   items before it bind, and a hole standing for the items after it. */
type mod_segment = {
  seg_expected: ModuleHelpers.expected,
  seg_exported: ModuleHelpers.exported,
  seg_siblings: ModuleHelpers.siblings,
  seg_tail: Exp.t,
};
let multi:
  (
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    Map.t,
    list(Any.t)
  ) =>
  (list(CoCtx.t), list(Any.t), Map.t);
let uexp_to_info_map:
  (
    ~ctx: Ctx.t,
    ~ana: Typ.t=?,
    ~is_in_filter: bool=?,
    ~is_ap_head: bool=?,
    ~ancestors: Info.ancestors,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    ~segment: option(mod_segment)=?,
    ~fit: fit=?,
    Exp.t,
    Map.t
  ) =>
  (Info.exp, Exp.t, Map.t);
let upat_to_info_map:
  (
    ~is_synswitch: bool,
    ~ctx: Ctx.t,
    ~co_ctx: CoCtx.t,
    ~ancestors: Info.ancestors,
    ~duplicate_bindings: list(Var.t)=?,
    ~ana: Typ.t=?,
    ~under_ascription: bool=?,
    /* Whether this pattern is the head of a constructor application
       pattern, i.e. the `C` of `C(p)`, possibly in parens. */
    ~is_ap_head: bool=?,
    /* Whether ana says more than is known of the value: a variable then casts
       it. */
    ~cast_variables: bool=?,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    ~warn_unused: bool=?,
    Pat.t,
    Map.t
  ) =>
  (Info.pat, Pat.t, Map.t);
let utyp_to_info_map:
  (
    ~ctx: Ctx.t,
    ~expects: TypExpectation.t=?,
    ~ancestors: Info.ancestors,
    Typ.t,
    Map.t
  ) =>
  (Info.typ, Map.t);
let utpat_to_info_map:
  (
    ~at_alias_head: bool=?,
    ~alias_kind: TypKind.t=?,
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~warnings: list(Warning.list_item)=?,
    ~duplicate_binders: list(TyVar.t)=?,
    TPat.t,
    Map.t
  ) =>
  (Info.tpat, Map.t);
let mk:
  (
    ~ana: Typ.t=?,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    CoreSettings.t,
    Ctx.t,
    Exp.t
  ) =>
  (Map.t, Exp.t);

/* [mk] bypassing its memo, for callers that cache for themselves. */
let mk_unmemoized:
  (
    ~ana: Typ.t=?,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    CoreSettings.t,
    Ctx.t,
    Exp.t
  ) =>
  (Map.t, Exp.t);

/* A module literal of one item, checked as [segment] says its item is
   checked in its whole module; unmemoized. */
let mk_segment:
  (
    ~probe_ids: Util.Id.Map.t(unit)=?,
    CoreSettings.t,
    Ctx.t,
    ~segment: mod_segment,
    Exp.t
  ) =>
  (Map.t, Exp.t);
