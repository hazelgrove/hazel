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

let print = (~ctx, exp) =>
  ExpToSegment.exp_to_segment(~ctx, ~settings=exp_to_segment_settings, exp)
  |> CutTypes.to_copy
  |> Printer.of_segment(~holes="?");
