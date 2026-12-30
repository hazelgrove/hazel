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

/* The definition with the lets it depends on around it, unrun: closed but
   for the builtins, as hazel-jit compiles it. */
let closed_definition:
  (~statics_at: Util.Id.t => option(Info.t), ~binder: Util.Id.t, Exp.t) =>
  result(Exp.t, string);

/* A splice's code, as its use's model holds it elaborated, run as a
   definition is: with the lets it depends on, found from the ctx statics
   checked the splice in, by its id. The last run per splice is kept while
   that term reads the same and the editor foreign store has not changed. */
let splice_value:
  (~statics_at: Util.Id.t => option(Info.t), ~splice: Util.Id.t, Exp.t) =>
  result(Exp.t, string);

/* What an update asks of the editor: a new splice, by its id, holding the
   code given as text or a hole; or a splice's code replaced. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type splice_effect =
  | NewSplice(string, option(string))
  | SetSplice(string, string);

/* How a view's commands are answered, given the arguments each was given:
   eval_splice's ref, and editor's and result_view's ref and Dim. */
type view_handlers = {
  eval_splice: Exp.t => result(Exp.t, string),
  editor: (Exp.t, Exp.t) => result(Exp.t, string),
  result_view: (Exp.t, Exp.t) => result(Exp.t, string),
};

/* `SpliceRef((id, value))`, and the id and value a ref holds. */
let splice_ref: (string, Exp.t) => Exp.t;
let of_splice_ref: Exp.t => option((string, Exp.t));

/* `ForeignRef((id, value))`, and the id and value a ref holds. */
let foreign_ref: (string, Exp.t) => Exp.t;
let of_foreign_ref: Exp.t => option((string, Exp.t));

/* init and update, with the splice effects they ask for, in order. Their
   foreign writes (foreign_new, foreign_set) go to ForeignStore when they
   run to their model. */
let init_with:
  (~finish: ((Exp.t, list(splice_effect))) => result('a, string), Exp.t) =>
  result('a, string);
let init_effects: Exp.t => result((Exp.t, list(splice_effect)), string);
/* Prepare the editable model while writes can still be rolled back.
   The caller publishes it only after a successful return. */
let update_with:
  (
    ~finish: ((Exp.t, list(splice_effect))) => result('a, string),
    Exp.t,
    Exp.t,
    Exp.t
  ) =>
  result('a, string);
let update_effects:
  (Exp.t, Exp.t, Exp.t) => result((Exp.t, list(splice_effect)), string);

/* The HTML a use, by its id, draws with this model. Its last answer is
   kept while the value and the model read the same. */
let view:
  (~handlers: view_handlers=?, ~use: Util.Id.t, Exp.t, Exp.t) =>
  result(Exp.t, string);

/* A view's command, as hazel-jit's compiled view answers it, walked to its
   HTML with these handlers. */
let view_of_command:
  (~handlers: view_handlers=?, Exp.t) => result(Exp.t, string);

/* Bounded per-use cache shared by compiled and interpreted drawings. */
let remember: (Stdlib.Hashtbl.t(Id.t, 'a), Id.t, 'a) => unit;

/* Create once per view cache. Invalidates entries on a foreign write. */
let view_lookup: (Stdlib.Hashtbl.t(Id.t, 'a), Id.t) => option('a);
