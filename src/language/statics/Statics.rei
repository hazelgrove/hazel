include (module type of StaticsBase);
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
    ~ancestors: Info.ancestors,
    ~probe_ids: Util.Id.Map.t(unit)=?,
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
    /* The variables the whole pattern binds more than once. Not given for a
       whole pattern, only for a part of one. */
    ~duplicate_bindings: list(Var.t)=?,
    ~ana: Typ.t=?,
    ~under_ascription: bool=?,
    /* Whether this pattern is the head of a constructor application
       pattern, i.e. the `C` of `C(p)`, possibly in parens. */
    ~is_ap_head: bool=?,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    ~warn_unused: bool=?,
    /* Whether a list's elements are analyzed again at what they all say of
       their type; false only for a pattern that is elaborated */
    ~refine_lists: bool=?,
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
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~warnings: list(Warning.list_item)=?,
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
