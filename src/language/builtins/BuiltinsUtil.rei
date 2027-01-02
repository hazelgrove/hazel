[@deriving (show({ with_path: false }), sexp)]
type const = {
  name: Var.t,
  typ: Typ.term,
  imp: DHExp.t,
};
/* None if the argument doesn't (yet) determine the result, so the call is
   indeterminate; Some(Error(_)) for a dynamic error, which the evaluator
   reports by wrapping the call in an error hole. */
type outcome = option(result(DHExp.t, InvalidOperationError.t));
[@deriving (show({ with_path: false }), sexp)]
type fn = {
  name: Var.t,
  arg: Typ.term,
  ret: Typ.term,
  imp: DHExp.t => outcome,
  custom_statics: option(Ctx.custom_statics),
};
/* `fix self -> body`. Every builtin written in Hazel is one, even if it does
   not call itself, as a fixpoint carries the environment it is closed over. */
[@deriving (show({ with_path: false }), sexp)]
type fixpoint = {
  self: Var.t,
  body: Exp.t,
};
[@deriving (show({ with_path: false }), sexp)]
type hazel_fn = {
  name: string,
  arg: Typ.term,
  ret: Typ.term,
  str: string,
  imp: fixpoint,
};
[@deriving (show({ with_path: false }), sexp)]
type builtin =
  | Const(const)
  | Fn(fn)
  | HazelFn(hazel_fn);
[@deriving (show({ with_path: false }), sexp)]
type forms = Util.VarMap.t_(DHExp.t => outcome);
module Fresh = IdTagged.FreshGrammar;
let fn_builtin: fn => builtin;
let const_builtin: const => builtin;
let hazel_fn_builtin: hazel_fn => builtin;
let fixpoint: (Var.t, Exp.t) => fixpoint;
let ctx_entry_of_builtin: builtin => Ctx.entry;
let form_of_builtin: builtin => option((string, DHExp.t => outcome));
/* The library term named `name` with ids that depend only on the name and
   node order, so every process (UI, evaluator workers) gives it the same
   ones. */
let with_stable_ids: (string, Exp.t) => Exp.t;
/* The fixpoint, with stable ids, closed over `closure` if there is one. */
let hazel_fn_term:
  (~closure: option(Environment.t(Exp.t)), hazel_fn) => Exp.t;
let imp_of_builtin: builtin => (string, TermBase.exp_t);
let name_of_builtin: builtin => string;
exception BuiltinAlreadyDefined(Var.t);
let extend: (Util.VarMap.t_(builtin), builtin) => Util.VarMap.t_(builtin);
let to_map: list(builtin) => Util.VarMap.t_(builtin);
let (let-unbox):
  ((Unboxing.unbox_request('a), DHExp.t), 'a => option('b)) => option('b);
let binary: ((DHExp.t, DHExp.t) => option('a), DHExp.t) => option('a);
let ternary:
  ((DHExp.t, DHExp.t, DHExp.t) => option('a), DHExp.t) => option('a);
let float_op: (float => float, DHExp.t) => outcome;
let of_atom_builtin: ((string, Atom.builtin)) => builtin;

/* A constructor's type at this instance of its sum, if declared. */
let constructor_type: (Typ.t, string) => option(Typ.t);
