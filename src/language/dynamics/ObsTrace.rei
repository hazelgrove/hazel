[@deriving (show({ with_path: false }), sexp, yojson)]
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
      syntax_id: Util.Id.t,
      /* None is a partial application, which may come to no call */
      frame: option(CallStack.frame),
      arg: CallStack.elided_value,
      stack: CallStack.t,
    })
  | Minted(Sample.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type open_span = {
  syntax_id: Util.Id.t,
  stack: CallStack.t,
  step_open: int,
  arg: option(CallStack.elided_value),
  frame: option(CallStack.frame),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type fold = {
  probes: Sample.Log.t,
  opens: list(open_span),
};
let fold_step: (fold, event) => fold;
let assemble: list(event) => Sample.Map.t;
