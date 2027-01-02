[@deriving (show({ with_path: false }), sexp, yojson)]
type feedback_option =
  | ThumbsUp
  | ThumbsDown;
[@deriving (show({ with_path: false }), sexp, yojson)]
type example_model = {
  sub_id: ExplainThisForm.example_id,
  feedback: feedback_option,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type form_model = {
  group: ExplainThisForm.group_id,
  form: ExplainThisForm.form_id,
  explanation_feedback: option(feedback_option),
  examples: list(example_model),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type group_model = {
  group: ExplainThisForm.group_id,
  selected: ExplainThisForm.form_id,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  specificity_open: bool,
  forms: list(form_model),
  groups: list(group_model),
};
module Settings: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type input =
    | Pointer
    | Focus;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type highlight =
    | NoHighlight
    /* Show the most recently entered link. Keep the other input's term
       while it is still active so it can take over on leave. */
    | One(input, Util.Id.t, option(Util.Id.t))
    | All;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    show: bool,
    show_feedback: bool,
    highlight,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type highlight_action =
    | Toggle
    | Enter(input, Util.Id.t)
    | Leave(input)
    | Clear;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action =
    | ToggleShowFeedback
    | SetHighlight(highlight_action);
};
let init: t;
let get_explanation_feedback:
  (ExplainThisForm.group_id, ExplainThisForm.form_id, t) =>
  option(feedback_option);
let get_example_feedback:
  (
    ExplainThisForm.group_id,
    ExplainThisForm.form_id,
    ExplainThisForm.example_id,
    t
  ) =>
  option(feedback_option);
let get_form_and_options:
  (ExplainThisForm.group, t) =>
  (
    option(ExplainThisForm.form),
    list((ExplainThisForm.form_id, Haz3lcore.Segment.t)),
  );
[@deriving (show({ with_path: false }), yojson, sexp)]
type explainthismodel = t;
module Store: {
  type t = explainthismodel;
  let pp: (Ppx_deriving_runtime.Format.formatter, t) => unit;
  let show: t => string;
  let t_of_sexp: Sexplib0.Sexp.t => t;
  let sexp_of_t: t => Sexplib0.Sexp.t;
  let t_of_yojson: Yojson.Safe.t => t;
  let yojson_of_t: t => Yojson.Safe.t;
  let default: unit => t;
  let key: Store.key;
  let key_string: string;
  let serialize: t => string;
  let save: t => unit;
  let reset: unit => t;
  let load: unit => t;
  let export: unit => string;
  let import: string => unit;
};
