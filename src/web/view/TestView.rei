module TestStatus = Language.TestStatus;
module TestMap = Language.TestMap;
module TestResults = Language.TestResults;
let jump_to_visible_test:
  (
    ~globals: Globals.t,
    (~settings: Settings.t, Util.Id.t, 'model) => option('target),
    'model,
    Util.Id.t
  ) =>
  Ui_effect.t(unit);
let test_bar:
  (
    ~inject_jump: Util.Id.t => Virtual_dom__.Effect.t(unit),
    ~test_results: TestResults.t
  ) =>
  Virtual_dom.Vdom.Node.t;
let test_summary:
  (
    ~inject_jump: Util.Id.t => Virtual_dom__.Effect.t(unit),
    ~test_results: option(TestResults.t)
  ) =>
  Util.WebUtil.Node.t;
