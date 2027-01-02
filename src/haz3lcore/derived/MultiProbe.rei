type selection_state = {seen_patterns: list(Util.Id.t)};
type selection_env = {
  terms: TermMap.t,
  data: TermData.t,
  measured: Measured.t,
  info_map: Language.Statics.Map.t,
};
type row_context = {
  row_index: int,
  ids: list(Util.Id.t),
  hole_only: bool,
};
let compare_by_col_desc: ((Util.Id.t, int), (Util.Id.t, int)) => int;
let ids_to_multiprobe:
  (Util.Id.t, TermData.t, TermMap.t, Measured.t, Language.Statics.Map.t) =>
  option(list(option(Util.Id.t)));
let has_function_type: (Util.Id.t, Language.Statics.Map.t) => bool;
/* Is this a place that can get a value when evaluated? */
let can_sample: (Language.Statics.Map.t, option(Language.Info.t)) => bool;
