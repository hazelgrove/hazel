let memo:
  ref(
    option(
      (
        Language.Rule.t,
        FontMetrics.t,
        Settings.Model.t,
        bool,
        Virtual_dom.Vdom.Node.t,
      ),
    ),
  );
let view: (~globals: Globals.t) => Virtual_dom.Vdom.Node.t;
