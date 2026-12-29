open Util;
open Language;

/* The stepper a probe drawer shows for one sample. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  span: Sample.span_ref,
  /* None until the sample is there with its function values, which a
     sample keeps only while its probe steps */
  exp: option(Exp.t),
  [@default None]
  unavailable: option(string),
  /* Kept in the stepper's environment so a failed predicate starts with
     f(2), even when the editor folds the definition of f. */
  [@default []]
  functions: list((string, Exp.t)),
  stepper: StepperView.Model.t,
  /* the stepper took an action since it was last calculated */
  dirty: bool,
  /* the step the pointer last went to: its editor draws its selection,
     so a redex's first click shows before the second steps */
  [@default None]
  focus: option(StepperView.Focus.t),
};

type start =
  | Ready(Exp.t, list((string, Exp.t)), bool)
  | Unavailable(string);

let step_start:
  (~info_map: Statics.Map.t, ~dynamics: Dynamics.Map.t, Sample.span_ref) =>
  option(start);
let ctx: SemanticCtx.t;
let calculate:
  (
    ~settings: Calc.t(CoreSettings.t),
    ~info_map: Statics.Map.t,
    ~dynamics: Dynamics.Map.t,
    ~stepping: option(Sample.span_ref),
    option(t)
  ) =>
  option(t);
let update: (~settings: Settings.t, StepperView.Update.t, t) => Updated.t(t);
let stepper_rows: (~settings: CoreSettings.t, StepperView.Model.t) => int;
let rows: (~settings: CoreSettings.t, t) => int;
let one_line: string => string;
open Virtual_dom.Vdom;
let bar:
  (
    ~classes: list(string)=?,
    ~label: string,
    ~name: string,
    ~title: string=?,
    ~status: list(Node.t)=?,
    ~undo: option(Ui_effect.t(unit)),
    list(Node.t)
  ) =>
  Node.t;
let failed_run_picker:
  (~pick: Sample.t => Ui_effect.t(unit), Sample.span_ref, list(Sample.t)) =>
  list(Node.t);
let view:
  (
    ~globals: Globals.t,
    ~inject: StepperView.Update.t => Ui_effect.t(unit),
    ~focus: option(StepperView.Focus.t) => Ui_effect.t(unit),
    ~close: Ui_effect.t(unit),
    ~run_picker: list(Node.t)=?,
    ~stepped: string,
    t
  ) =>
  option(Node.t);
