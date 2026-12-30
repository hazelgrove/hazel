/* The members of a livelit defined in the program, run in the editor: see
   UserLivelitEval.re. Each gives its answer, or an error to show in the
   use's box. */

/* The definition's value: def elaborated (LivelitCtx.Defined), whose
   `let ^name` pattern is at [binder], run with the lets it depends on,
   found through [statics_at], the program's statics. The last run per
   livelit is kept while that term reads the same. */
let definition:
  (~statics_at: Util.Id.t => option(Info.t), ~binder: Util.Id.t, Exp.t) =>
  result(Exp.t, string);

/* Given the definition's value: the model a new use starts from. */
let init: Exp.t => result(Exp.t, string);

/* The HTML a use, by its id, draws with this model. Its last answer is
   kept while the value and the model read the same. */
let view: (~use: Util.Id.t, Exp.t, Exp.t) => result(Exp.t, string);

/* The model after an action, given the model before it. */
let update: (Exp.t, Exp.t, Exp.t) => result(Exp.t, string);
