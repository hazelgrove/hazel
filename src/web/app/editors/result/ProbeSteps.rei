/* The stepper a probe drawer shows for one sample: the probed expression,
   closed over the sample's values, stepped from there. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  span: Language.Sample.span_ref,
  /* None until the sample is there with its function values */
  exp: option(Language.Exp.t),
  /* Inputs to substitution for this span. Avoid walking the captured
     values again on a selection, a step or a caret move. */
  source: option((Language.Exp.t, Language.Sample.Env.t)),
  stepper: StepperView.Model.t,
  dirty: bool,
};
let targets:
  (option(Language.Sample.span_ref), Language.Sample.targets) =>
  Language.Sample.targets;
let closed_exp:
  (
    ~info_map: Language.Statics.Map.t,
    ~samples: Util.Id.t => option(list(Language.Sample.t)),
    Language.Sample.span_ref
  ) =>
  option(Language.Exp.t);
/* The builtins, which steppers of a program run in. */
let ctx: Language.SemanticCtx.t;
let calculate:
  (
    ~settings: Util.Calc.t(Language.CoreSettings.t),
    ~info_map: Language.Statics.Map.t,
    /* of the program that [info_map] describes */
    ~samples: Util.Id.t => option(list(Language.Sample.t)),
    /* whether its run is still under way */
    ~pending: bool,
    ~stepping: option(Language.Sample.span_ref),
    option(t)
  ) =>
  option(t);
let steps: StepperView.Update.t => bool;
let update: (~settings: Settings.t, StepperView.Update.t, t) => Updated.t(t);
let rows: (~settings: Language.CoreSettings.t, t) => int;
/* A short title with the whitespace between tokens folded. */
let title: Haz3lcore.Segment.t => string;
let view:
  (
    ~globals: Globals.t,
    ~inject: StepperView.Update.t => Ui_effect.t(unit),
    ~selected: option(StepperView.Focus.t),
    ~take_focus: StepperView.Focus.t => Ui_effect.t(unit),
    ~close: Ui_effect.t(unit),
    ~stepped: string,
    t
  ) =>
  Virtual_dom.Vdom.Node.t;
