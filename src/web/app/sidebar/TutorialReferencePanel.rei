type context = {
  reference: option(string),
  probe_config: option(TutorialProbeConfig.t),
};
let of_lesson: Tutorial.p('a) => option(context);
let strip_view:
  (
    ~globals: Globals.t,
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~config: TutorialProbeConfig.t
  ) =>
  list(Util.WebUtil.Node.t);
let console_mode: ref(bool);
let console_header:
  (
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit)
  ) =>
  Util.WebUtil.Node.t;
let view:
  (
    ~globals: Globals.t,
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~editor: CodeWithStatics.Model.t,
    context
  ) =>
  Util.WebUtil.Node.t;
