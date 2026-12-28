/* Sparse annotations on a program outline. [request] is the only place
   that asks the editor for the results of checking and running a slide.
   It never initiates either. */
type t;
let empty: t;
/* The next request can have a different source but the same signs. */
let same_signs: (t, t) => bool;
let request:
  (
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~paths: Haz3lcore.EntryPath.t,
    ~problems: Haz3lcore.ProblemCollection.problem_collection,
    ~statics: Haz3lcore.CachedStatics.t,
    ~evaluation: EvalResult.Model.t,
    t
  ) =>
  t;

/* Only this entry's errors unless its children are hidden. */
let errors: (t, ~folded: bool, Haz3lcore.Outline.entry) => int;
let test: (t, Util.Id.t) => option(Language.TestStatus.t);
