/* The actions that a submission stores, apart from the update that
   performs them: export reads them before the page changes its store. */
module Action: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type benchmark_action =
    | Start
    | Finish;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Globals(Globals.Update.t)
    | Editors(Editors.Update.t)
    | ExplainThis(ExplainThisUpdate.update)
    | MakeActive(Editors.Selection.t)
    | Benchmark(benchmark_action)
    | Refresh
    | Start
    | Save;
};

/* One stored action with its time. Each carries the format's version;
   reading another version raises ExportFormat.Refused. */
module Entry: {
  [@deriving sexp]
  type t = (float, Action.t);
  [@deriving sexp]
  type s = list(t);
};
