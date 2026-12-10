type selection_state = {seen_patterns: list(Util.Id.t)};
let empty_state: selection_state;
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
let get_term: (Util.Id.t, TermMap.t) => option(Language.Any.t);
let term_is_hole: Language.Any.t => bool;
let term_is_parens: Language.Any.t => bool;
let term_is_tuple: Language.Any.t => bool;
let term_is_tuplabel: Language.Any.t => bool;
let term_is_list_literal: Language.Any.t => bool;
let term_is_if: Language.Any.t => bool;
let term_is_let: Language.Any.t => bool;
let term_is_mod_declaration: Language.Any.t => bool;
let let_body_is_hole: Language.Any.t => bool;
let has_function_type: (Util.Id.t, Language.Statics.Map.t) => bool;
let term_spans_multiple_rows: (Util.Id.t, TermData.t, Measured.t) => bool;
let term_end_position: (Util.Id.t, selection_env) => option((int, int));
let row_is_hole_only: (list(Util.Id.t), TermMap.t) => bool;
let collect_terms_for_row:
  (list(Piece.t), int, TermData.t, Measured.t) => list((Util.Id.t, int));
let compare_by_col_desc: ((Util.Id.t, int), (Util.Id.t, int)) => int;
let get_row_term_ids_prioritized:
  (Util.Id.t, TermData.t, Measured.t) => option(list(list(Util.Id.t)));
let build_row_contexts:
  (list(list(Util.Id.t)), TermMap.t) => list(row_context);
let is_incomplete_tile: (Util.Id.t, TermData.t) => bool;
let is_rule_tile: (Util.Id.t, TermData.t) => bool;
let is_incomplete_binding_form: (Util.Id.t, TermData.t) => bool;
let is_delimiter_prefix: (Util.Id.t, TermData.t) => bool;
let is_meaningful_alternative: (Util.Id.t, TermMap.t, TermData.t) => bool;
let row_has_non_hole_alternative:
  (Util.Id.t, list(Util.Id.t), TermMap.t, TermData.t) => bool;
let candidate_allowed_by_holes:
  (Util.Id.t, row_context, selection_env) => bool;
let candidate_allowed_by_function_types:
  (Util.Id.t, row_context, selection_env) => bool;
let candidate_allowed_by_container: (Util.Id.t, selection_env) => bool;
let candidate_allowed_by_let_hole:
  (Util.Id.t, row_context, selection_env) => bool;
let candidate_allowed_by_term_sort: (Util.Id.t, selection_env) => bool;
let candidate_allowed_by_delimiter_prefix: (Util.Id.t, selection_env) => bool;
let candidate_allowed_by_mod_declaration: (Util.Id.t, selection_env) => bool;
let candidate_allowed_by_rule: (Util.Id.t, selection_env) => bool;
let candidate_is_allowed:
  (Util.Id.t, row_context, selection_env, selection_state) => bool;
let extract_candidate_with_end:
  (list(Util.Id.t), selection_env, (int, int)) =>
  option((Util.Id.t, list(Util.Id.t)));
let adjust_candidates_for_if: (row_context, selection_env) => list(Util.Id.t);
let adjust_candidates_for_incomplete_binding:
  (list(Util.Id.t), selection_env) => list(Util.Id.t);
let update_state_with_candidate:
  (Util.Id.t, selection_env, selection_state) => selection_state;
let choose_candidate:
  (list(Util.Id.t), row_context, selection_env, selection_state) =>
  (option(Util.Id.t), selection_state);
let select_in_row:
  (row_context, selection_env, selection_state) =>
  (option(Util.Id.t), selection_state);
let normalize_to_rep_id: (Util.Id.t, TermMap.t) => Util.Id.t;
let ids_to_multiprobe:
  (Util.Id.t, TermData.t, TermMap.t, Measured.t, Language.Statics.Map.t) =>
  option(list(option(Util.Id.t)));
