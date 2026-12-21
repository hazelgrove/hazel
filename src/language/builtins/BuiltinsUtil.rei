[@deriving (show({ with_path: false }), sexp)]
type const = {
  name: Var.t,
  typ: Typ.term,
  imp: DHExp.t,
};
/* A builtin implemented in OCaml; Builtins.fn_of gives each BuiltinFun.t's. */
[@deriving (show({ with_path: false }), sexp)]
type fn = {
  arg: Typ.term,
  ret: Typ.term,
  imp: DHExp.t => option(DHExp.t),
  custom_statics: option(Ctx.custom_statics),
};
[@deriving (show({ with_path: false }), sexp)]
type hazel_fn = {
  name: string,
  arg: Typ.term,
  ret: Typ.term,
  str: string,
  imp: Exp.t,
};
[@deriving (show({ with_path: false }), sexp)]
type builtin =
  | Const(const)
  | Fn(BuiltinFun.t, fn)
  | HazelFn(hazel_fn);
module Fresh = IdTagged.FreshGrammar;
let const_builtin: const => builtin;
let hazel_fn_builtin: hazel_fn => builtin;
let ctx_entry_of_builtin: builtin => Ctx.entry;
let imp_of_builtin: builtin => (string, TermBase.exp_t);
let name_of_builtin: builtin => string;
exception BuiltinAlreadyDefined(Var.t);
let extend: (Util.VarMap.t_(builtin), builtin) => Util.VarMap.t_(builtin);
let to_map: list(builtin) => Util.VarMap.t_(builtin);
let (let-unbox):
  ((Unboxing.unbox_request('a), DHExp.t), 'a => option('b)) => option('b);
let binary:
  ((DHExp.t, DHExp.t) => option(DHExp.t), DHExp.t) => option(DHExp.t);
let ternary:
  ((DHExp.t, DHExp.t, DHExp.t) => option(DHExp.t), DHExp.t) =>
  option(DHExp.t);
let float_op:
  (float => float, DHExp.t) => option(Grammar.exp_t(IdTagged.IdTag.t));
let of_atom_builtin: Atom.builtin => fn;
/* The mod builtin for one class. Its DivideByZero hole holds the whole
   call. */
let mod_fn: Atom.num_cls => fn;
