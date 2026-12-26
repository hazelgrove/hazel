open Haz3lcore;

let exp_to_segment_settings: ExpToSegment.Settings.t = {
  secondary: AutoFormat,
  parenthesization: Defensive,
  label_format: QuoteWhenNecessary,
  inline: false,
  fold_case_clauses: false,
  fold_fn_bodies: `NoFold,
  hide_fixpoints: false,
  show_ascriptions: true,
  show_filters: true,
  show_unknown_as_hole: true,
  use_literal_lexemes: false,
  hole_tiles: false,
  show_implicit_quantifiers: false,
  cut_types: true,
  project_tables: false,
};

let segmentize =
  ExpToSegment.exp_to_segment(
    ~ctx=ExpToSegment.in_scope_everywhere,
    ~settings=exp_to_segment_settings,
    _,
  );

/* What a program printed can be put into another. */
let print = exp =>
  Printer.of_segment(~holes="?", CutTypes.to_copy(segmentize(exp)));
