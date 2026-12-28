include (module type of StaticsBase);
let uexp_to_info_map:
  (
    ~ctx: Ctx.t,
    ~ana: Typ.t=?,
    ~is_in_filter: bool=?,
    ~only_type: bool=?,
    ~ancestors: Info.ancestors,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    /* For ImplicitQuantification.wrap_exp: what the `let` that the term
       defines quantifies it over, what names mean by the annotations it is
       in, and the implicit `typfun`s already around
       it. */
    ~own_tvars: list(TyVar.t)=?,
    ~scope: ImplicitQuantification.scope=?,
    ~chain: ImplicitQuantification.chain=?,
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
  (~ctx: Ctx.t, ~ancestors: Info.ancestors, TPat.t, Map.t) =>
  (Info.tpat, Map.t);
/* A whole walk without the whole-program memo or a definition cache. */
let mk_uncached:
  (~ana: Typ.t, ~probe_ids: Util.Id.Map.t(unit), Ctx.t, Exp.t) =>
  (Map.t, Exp.t);
let mk:
  (
    ~ana: Typ.t=?,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    CoreSettings.t,
    Ctx.t,
    Exp.t
  ) =>
  (Map.t, Exp.t);

/* One walk owned by the calling editor. */
type cache;
let incremental:
  (
    ~previous: option(cache),
    ~probe_ids: Util.Id.Map.t(unit),
    Ctx.t,
    Exp.t
  ) =>
  (Map.t, Exp.t, cache);
/* Used also for recognizing label operations in renaming. */
let custom_statics_of_head: (Ctx.t, Exp.t) => option(Ctx.custom_statics);
