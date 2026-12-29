[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | DynamicErrorHole
  | Deferral
  | Undefined
  | Atom(Atom.cls)
  | DrvQuote
  | ListLit
  | Constructor
  | Fun
  | TypFun
  | LabelLit
  | TupleExtension
  | Tuple
  | Dot
  /* A Dot whose left side is a module or a labeled tuple, and the label of
     a module's: classes statics gives, not term forms. */
  | ModuleProjection
  | TupleProjection
  | ModuleMember
  | Var
  | Let
  | Theorem
  | ProofObject
  | Forall
  | FixF
  | TyAlias
  | Use
  | Ap
  | TypAp
  | DeferredAp
  | If
  | Seq
  | Test
  | HintedTest
  | Filter
  | Closure
  | Parens
  | Projector
  | Cons
  | UnOp(Operators.op_un)
  | BinOp(Operators.op_bin)
  | BuiltinFun
  | Match
  | Asc
  | LivelitName
  | LivelitAp
  | ListConcat
  | Module
  | ModuleExp;
include (module type of TermBase.Exp);
let fast_equal: (Equality.Exp.t, Equality.Exp.t) => bool;
let equal: (Equality.Exp.t, Equality.Exp.t) => bool;
let fast_equal_ignoring_list_types: (t, t) => bool;
let fast_equal_with_annotations: (t, t) => bool;
let temp: term => t;
let fresh: term => t;
let hole: list(TermBase.Any.t) => term;
let rep_id: t => Id.t;
let term_of: t => term;
let unwrap: t => (term, term => t);
let strip_projectors: t => t;
/* What is under any Parens and Projector layers, and a function that puts
   those layers back around a replacement. */
let split_wrappers: t => (t, t => t);
/* The first half of split_wrappers. */
let strip_wrappers: t => t;
let cls_of_term: Grammar.exp_term('a) => cls;
/* The ids e's statics info is stored under: a tuple also owns its
   entries' `=` tiles, as it owns its commas, and a partial application its
   arguments' */
let info_ids: t => list(Id.t);
let is_fun: t => bool;
/* Whether the term is itself a module (not looking through parens). */
let is_module: t => bool;
let ctr_name: t => option(Constructor.t);
let is_deferral: t => bool;
/* Which of the arguments left it takes; None if it is no deferral or is not
   numbered */
let deferral_number: t => option(int);
/* The arguments of a partial application with a number for each deferral: in the
   order they are in, unless they have theirs. A stray `_` is given, not left */
let number_deferrals: list(TupleEntry.t(t)) => list(TupleEntry.t(t));
let get_num_of_functions: t => option(int);
let replace_all_ids: t => t;
let replace_all_ids_typ: Typ.t => Typ.t;
let value_path: t => list(t);
let get_fn_name: t => option(Var.t);
let map_fn_name: (option(Var.t) => option(Var.t), t) => t;
/* A tuple of the entries. A single one without a label is written with `_`,
   the only way to write it: (1) is just 1. */
let to_tuple: list(TupleEntry.t(t)) => t;
let find_by_id: (Id.t, t) => option(t);
let add_name: (option(string), t) => t;
let tpat_binder: t => option(TPat.t);
/* The names free in an expression, sorted and without duplicates. A
   closure's environment is not looked into, and a binder the walk does not
   track can make a bound name show up as free. */
let free_vars: t => list(Var.t);

/* The types stored on constructors, which map_term leaves out. */
let map_constructor_typ: (Typ.t => Typ.t, t) => t;
let map_constructor_pat_typ: (Typ.t => Typ.t, Pat.t) => Pat.t;
/* The items of a module as items a program can have: a binder renamed in the
   running program shows the label it keeps, `let (y=y') = e`, and so does an
   evaluated binding whose name a later item uses for something else. */
let module_items_as_written: list(Mod.t) => list(Mod.t);
/* [note] of the tag of each node in the expression, of any sort, a label among
   them, and of the `=` of each labeled entry: all that
   Grammar.map_exp_annotation goes through, but those of a type object once, in
   however many places it is. And of each constructor of a sum type.
   [on_statement] sees the propositions that synthesize a proof type. */
let each_tag:
  (
    ~on_typ: Typ.t => unit=?,
    ~on_statement: t => unit=?,
    IdTagged.IdTag.t => unit,
    t
  ) =>
  unit;
/* Before evaluation, keep a value quoted by a type referring to its
   definition across the binders introduced by expanding that type.
   [binding] supplies the site a variable used where it was written.
   Return both names of each changed binder for incremental evaluation. */
let protect_quoted:
  (~binding: (Id.t, Var.t) => option(Id.t), t) => (Binding.s, t);
