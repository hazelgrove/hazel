let view:
  (
    ~inject: Settings.Update.t => Ui_effect.t(unit),
    Language.CoreSettings.Evaluation.t
  ) =>
  list(Virtual_dom.Vdom.Node.t);
