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
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  statics: bool,
  elaborate: bool,
  assist: bool,
  dynamics: bool,
  probe_all: bool,
  incremental_eval: bool,
  auto_reindent: bool,
  format_shortcut: FormatShortcut.t,
  indentation_ux: bool,
  flip_animations: bool,
  display_warnings: bool,
  /* Show the `poly`s, `typfun`s and `@<…>` that implicit quantification
     inserts, dimmed; see ImplicitQuantification. */
  show_implicit_quantifiers: bool,
  selection_chunkiness: bool,
  evaluation: Evaluation.t,
};
let off: t;
let on: t;
/* Whether a setting is in effect, not just chosen: what it needs is on too.
   Gate features on these, not on the fields. */
let evaluating: t => bool;
let completing: t => bool;
let elaborating: t => bool;
/* Both evaluation and the elaboration view consume the elaborated term. */
let needs_elaboration: t => bool;
let probing_all: t => bool;
let showing_warnings: t => bool;
let eq_ignoring_stepper_modals: (t, t) => bool;
