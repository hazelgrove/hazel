include (module type of {
  include StaticsBase;
});
let add_info: (list(Id.t), StaticsBase.Info.t, Map.t) => Map.t;
let add_missing_info: (list(Id.t), StaticsBase.Info.t, Map.t) => Map.t;
let any_to_info_map:
  (
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    Any.t,
    Map.t
  ) =>
  (CoCtx.t, Any.t, Map.t);
let multi:
  (
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    Map.t,
    list(Any.t)
  ) =>
  (list(CoCtx.t), list(Any.t), Map.t);
let drv_to_info_map:
  (
    Drv.Any.t,
    Map.t,
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~sort: DrvSort.t
  ) =>
  Map.t;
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
    ~duplicate_bindings: list(Var.t)=?,
    ~ana: Typ.t=?,
    ~under_ascription: bool=?,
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
let utyp_to_ty_and_info_map:
  (~ctx: Ctx.t, ~ancestors: list(Id.t), Typ.t, Map.t) =>
  (Info.typ, Typ.t, Map.t);
let resolved_utyp_to_info_map:
  (
    ~ctx: Ctx.t,
    ~expects: TypExpectation.t=?,
    ~ancestors: list(Id.t),
    Typ.t,
    Map.t
  ) =>
  Core.Tuple2.t(Info.typ, Map.t);
let utpat_to_info_map:
  (
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~warnings: list(Warning.list_item)=?,
    TPat.t,
    Map.t
  ) =>
  (Info.tpat, Map.t);
let variant_to_info_map:
  (
    ~ctx: Ctx.t,
    ~ancestors: list(Id.t),
    ~ty_sum: Typ.t,
    (Map.t, list(Constructor.t)),
    ConstructorMap.variant(Grammar.typ_t(IdTagged.IdTag.t))
  ) =>
  (Map.t, list(Constructor.t));
let rul_to_info_map:
  (
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    Rul.t,
    Map.t
  ) =>
  (CoCtx.t, Any.t, Map.t);
let mod_to_info_map:
  (
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    Mod.t,
    Map.t
  ) =>
  (CoCtx.t, Any.t, Map.t);
let sig_to_info_map:
  (
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    Sig.t,
    Map.t
  ) =>
  (CoCtx.t, Any.t, Map.t);
let mpat_to_info_map:
  (
    ~ctx: Ctx.t,
    ~ancestors: Info.ancestors,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    MPat.t,
    Map.t
  ) =>
  (CoCtx.t, Any.t, Map.t);
let mk:
  (
    ~ana: Typ.t=?,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    CoreSettings.t,
    Ctx.t,
    Exp.t
  ) =>
  (Map.t, Exp.t);
