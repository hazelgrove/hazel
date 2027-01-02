module TestStatus = Language.TestStatus;
module TestMap = Language.TestMap;
module TestResults = Language.TestResults;
let test_bar_with_links:
  (
    ~jump_attr: Util.Id.t => Virtual_dom.Vdom.Attr.t,
    ~test_results: TestResults.t
  ) =>
  Virtual_dom.Vdom.Node.t;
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
