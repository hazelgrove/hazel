let target_subterm_ids:
  (~drill_let: bool=?, Language.Id.t, Language.Statics.Map.t) =>
  list(Util.Id.t);
type probe_status =
  | Manual(list(Language.Id.t))
  | Statics(list(Language.Id.t))
  | Multi
  | Ephemeral(list(Language.Id.t))
  | Suppressed(list(Language.Id.t))
  | Non;
let probe_status:
  (Language.Id.t, Language.Statics.Map.t, Zipper.Refractor.t) => probe_status;
let expansion_inputs:
  ref(option((TermData.t, TermMap.t, Measured.t, Language.Statics.Map.t)));
let expansion_results: ref(list((Language.Id.t, list(Language.Id.t))));
let ids_from_term:
  (
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    Language.Id.t
  ) =>
  list(Language.Id.t);
let sort_ids_lexically:
  (~syntax: CachedSyntax.t, list(Language.Id.t)) => list(Language.Id.t);
