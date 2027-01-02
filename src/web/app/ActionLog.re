/* Export checks the actions before Page changes the store. Keep their
   type independent of the update that performs them. */
module Action = {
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

module Entry = {
  type t = (float, Action.t);

  /* IndexedDB appends one action at a time, so a single log can span
     several builds. Check each version before decoding its action. */
  let sexp_of_t = entry =>
    Sexplib.Sexp.List([
      Int.sexp_of_t(ExportFormat.version),
      [%sexp_of: (float, Action.t)](entry),
    ]);

  let t_of_sexp = (sexp: Sexplib.Sexp.t): t =>
    switch (sexp) {
    | List([v, entry]) when Int.t_of_sexp(v) == ExportFormat.version =>
      [%of_sexp: (float, Action.t)](entry)
    /* Sexplib represents arbitrary input. Only the two-element list above
       pairs an entry with the required version. */
    | _ => raise(ExportFormat.Refused)
    };

  [@deriving sexp]
  type s = list(t);
};
