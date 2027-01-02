type context = {
  reference: option(string),
  probe_config: option(TutorialProbeConfig.t),
};
let of_lesson: Tutorial.p('a) => option(context);
let view:
  (
    ~globals: Globals.t,
    ~explain_this_inject:
      ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~editor: CodeWithStatics.Model.t,
    context
  ) =>
  Util.WebUtil.Node.t;
