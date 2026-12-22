module Evaluation: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    show_case_clauses: bool,
    show_fn_bodies: bool,
    show_fixpoints: bool,
    show_ascription_steps: bool,
    show_ascriptions: bool,
    show_case_steps: bool,
    show_lookup_steps: bool,
    show_stepper_filters: bool,
    stepper_history: bool,
    show_settings: bool,
    show_hidden_steps: bool,
    enable_proof: bool,
    project_tables: bool,
  };
  let init: t;
};
module FormatShortcut: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Nothing
    | Indent
    | Spaces
    | Breaks;
};
module DragChain: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Off
    | SameKind
    | Everything;
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  statics: bool,
  elaborate: bool,
  assist: bool,
  dynamics: bool,
  probe_all: bool,
  auto_reindent: bool,
  format_shortcut: FormatShortcut.t,
  indentation_ux: bool,
  flip_animations: bool,
  animate_all_edits: bool,
  drag_chain: DragChain.t,
  drag_push: bool,
  drag_composites: bool,
  drag_labels: bool,
  drag_tracks: bool,
  display_warnings: bool,
  selection_chunkiness: bool,
  evaluation: Evaluation.t,
};
let off: t;
let on: t;
let eq_ignoring_stepper_modals: (t, t) => bool;
