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
    ~own_tvars: list(ImplicitQuantification.variable)=?,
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
/* Coverage of the values of a type, normalized, by patterns analyzed at it. */
let check_coverage:
  (~ctx: Ctx.t, Typ.t, list(Info.pat)) => Coverage.CheckMatrix.t;
let utyp_to_info_map:
  (
    ~ctx: Ctx.t,
    ~expects: TypExpectation.t=?,
    ~ancestors: Info.ancestors,
    Typ.t,
    Map.t
  ) =>
  (Info.typ, Map.t);
let mk:
  (
    ~ana: Typ.t=?,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    CoreSettings.t,
    Ctx.t,
    Exp.t
  ) =>
  (Map.t, Exp.t);

/* One full analysis without consulting or populating the program memo. */
let whole:
  (~ana: Typ.t=?, ~probe_ids: Util.Id.Map.t(unit)=?, Ctx.t, Exp.t) =>
  (Map.t, Exp.t);

/* Whole hits replace the map. A patch is relative to the supplied walk. */
type changes =
  | Replace(Map.t)
  | Patch(list(DefinitionWalk.change));
type cache;
type answer = (Map.t, Exp.t, cache, changes);
/* Recover the completed walk for a displayed map after undo or a slide
   change. Both the program key and the map itself must match. */
let recalled:
  (~probe_ids: Util.Id.Map.t(unit), Ctx.t, Exp.t, Map.t) => option(cache);

/* Call advance until it returns Some, or drop the check at any time.
   A suspended check is single-use and never updates the previous result. */
type check;
/* With memoize=false exercise the definition walk even on a whole hit. */
let start:
  (
    ~memoize: bool=?,
    ~ana: Typ.t=?,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    ~previous: option(cache),
    Ctx.t,
    Exp.t
  ) =>
  check;
let advance: check => option(answer);
let incremental:
  (
    ~ana: Typ.t=?,
    ~probe_ids: Util.Id.Map.t(unit)=?,
    ~previous: option(cache),
    Ctx.t,
    Exp.t
  ) =>
  answer;

/* Entries into the let binding rule, including module containers and
   trials. Scaling measures the difference across one check. */
let binding_checks: ref(int);
