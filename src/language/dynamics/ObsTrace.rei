[@deriving (show({with_path: false}), sexp, yojson)]
type event =
  | SpanOpen({
      syntax_id: Util.Id.t,
      stack: CallStack.t,
      step: int,
    })
  | SpanClose({
      syntax_id: Util.Id.t,
      value: DHExp.t,
      env: Environment.t(Exp.t),
      spec: Sample.capture_spec,
      step: int,
    })
  | CallEnter({
      frame: CallStack.frame,
      arg: CallStack.elided_value,
      stack: CallStack.t,
    })
  | Minted(Sample.t);
[@deriving (show({with_path: false}), sexp, yojson)]
type open_span = {
  syntax_id: Util.Id.t,
  stack: CallStack.t,
  step_open: int,
  app: option((CallStack.elided_value, CallStack.frame)),
};
[@deriving (show({with_path: false}), sexp, yojson)]
type fold = {
  probes: Sample.Map.t,
  opens: list(open_span),
};
let init: fold;
let add_sample: (Sample.Map.t, Sample.t) => Sample.Map.t;
let fold_step: (fold, event) => fold;
let assemble: list(event) => Sample.Map.t;
