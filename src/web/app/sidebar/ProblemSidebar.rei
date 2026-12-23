module ScrollIntoViewHook: {
  let create: unit => Virtual_dom__Hooks.t;
  module For_testing: {
    let type_id: Core.Type_equal.Id.t(unit);
  };
};
let view:
  (
    ~globals: Globals.t,
    ~cursor: Cursor.cursor(Editors.Update.t),
    ~collection: Haz3lcore.ProblemCollection.problem_collection
  ) =>
  Util.WebUtil.Node.t;
/* The status line the problem list shows for a term's info. */
let problem_status_view:
  (~globals: Globals.t, Language.Info.t) => Util.WebUtil.Node.t;
