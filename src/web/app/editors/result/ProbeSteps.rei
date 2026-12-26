/* The stepper a probe drawer shows for one sample: the probed expression,
   closed over the sample's values, stepped from there. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  span: Language.Sample.span_ref,
  /* None until the sample is there with its function values */
  exp: option(Language.Exp.t),
  stepper: StepperView.Model.t,
  dirty: bool,
  focus: option(StepperView.Focus.t),
};
let targets:
  (option(Language.Sample.span_ref), Language.Sample.targets) =>
  Language.Sample.targets;
let closed_exp:
  (
    ~info_map: Language.Statics.Map.t,
    ~dynamics: Language.Dynamics.Map.t,
    Language.Sample.span_ref
  ) =>
  option(Language.Exp.t);
/* The builtins, which steppers of a program run in. */
let ctx: Language.SemanticCtx.t;
let calculate:
  (
    ~settings: Util.Calc.t(Language.CoreSettings.t),
    ~info_map: Language.Statics.Map.t,
    ~dynamics: Language.Dynamics.Map.t,
    ~stepping: option(Language.Sample.span_ref),
    option(t)
  ) =>
  option(t);
let update: (~settings: Settings.t, StepperView.Update.t, t) => Updated.t(t);
/* The rows a stepper's trace takes, and a stepping drawer's with its title
   bar. */
let stepper_rows:
  (~settings: Language.CoreSettings.t, StepperView.Model.t) => int;
let rows: (~settings: Language.CoreSettings.t, t) => int;
/* Code on one line, capped in length. */
let one_line: string => string;
/* A drawer's title bar: what it steps, then its controls, undo first. */
let bar:
  (
    ~classes: list(string)=?,
    ~label: string,
    ~name: string,
    ~title: string=?,
    ~status: list(Virtual_dom.Vdom.Node.t)=?,
    ~undo: option(Ui_effect.t(unit)),
    list(Virtual_dom.Vdom.Node.t)
  ) =>
  Virtual_dom.Vdom.Node.t;
let view:
  (
    ~globals: Globals.t,
    ~inject: StepperView.Update.t => Ui_effect.t(unit),
    ~focus: option(StepperView.Focus.t) => Ui_effect.t(unit),
    ~close: Ui_effect.t(unit),
    ~stepped: string,
    t
  ) =>
  option(Virtual_dom.Vdom.Node.t);
