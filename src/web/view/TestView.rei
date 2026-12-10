module TestStatus = Language.TestStatus;
module TestMap = Language.TestMap;
module TestResults = Language.TestResults;
let test_bar_segment:
  (
    ~inject_jump: 'a => Virtual_dom__.Effect.t(unit),
    ('a, list(TestMap.instance_report))
  ) =>
  Virtual_dom.Vdom.Node.t;
let test_bar:
  (
    ~inject_jump: Util.Id.t => Virtual_dom__.Effect.t(unit),
    ~test_results: TestResults.t
  ) =>
  Virtual_dom.Vdom.Node.t;
let percent_view: (int, int) => Util.WebUtil.Node.t;
let test_percentage: TestResults.t => Util.WebUtil.Node.t;
let test_text: TestResults.t => Util.WebUtil.Node.t;
let test_summary:
  (
    ~inject_jump: Util.Id.t => Virtual_dom__.Effect.t(unit),
    ~test_results: option(TestResults.t)
  ) =>
  Util.WebUtil.Node.t;
