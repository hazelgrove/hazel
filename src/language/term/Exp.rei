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
/* One transparent layer, for walks from a child to its parent. */
let unwrap_once: t => option(t);
/* What is under any Parens and Projector layers, and a function that puts
   those layers back around a replacement. */
let split_wrappers: t => (t, t => t);
/* The first half of split_wrappers. */
let strip_wrappers: t => t;
/* A value can also be under closures, filters and casts. */
let strip_value_layers: (~casts: bool, t) => t;
let strip_value_wrappers: t => t;
let cls_of_term: Grammar.exp_term('a) => cls;
/* The ids e's statics info is stored under: a tuple also owns its
   entries' `=` tiles, as it owns its commas, and a partial application its
   arguments' */
let info_ids: t => list(Id.t);
let is_fun: t => bool;
/* Whether the term is itself a module (not looking through parens). */
let is_module: t => bool;
let module_items: t => option(list(TermBase.Mod.t));
let ctr_name: t => option(Constructor.t);
let is_deferral: t => bool;
/* Which of the arguments left it takes; None if it is no deferral or is not
   numbered */
let deferral_number: t => option(int);
/* The arguments of a partial application with a number for each deferral: in the
   order they are in, unless they have theirs. A stray `_` is given, not left */
let number_deferrals: list(TupleEntry.t(t)) => list(TupleEntry.t(t));
let mentions: (list(Var.t), t) => bool;
let replace_all_ids: t => t;
let replace_all_ids_typ: Typ.t => Typ.t;
/* Give each pattern a new occurrence, keeping binding sites and types. */
let freshen_pattern: Pat.t => Pat.t;
let value_path: t => list(t);
let get_fn_name: t => option(Var.t);
let map_fn_name: (option(Var.t) => option(Var.t), t) => t;
/* A tuple of the entries. A single one without a label is written with `_`,
   the only way to write it: (1) is just 1. */
let to_tuple: list(TupleEntry.t(t)) => t;
/* The first subterm that [f] holds of, each tried before those inside it, and
   none after the one found. */
let find_subterm: (~f: t => bool, t) => option(t);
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
/* [note] of the tag of each node in the expression, of any sort, a label among
   them, and of the `=` of each labeled entry: all that
   Grammar.map_exp_annotation goes through, but those of a type object once, in
   however many places it is. And of each constructor of a sum type. */
let each_tag: (IdTagged.IdTag.t => unit, t) => unit;

/* The rest of a binding, sequence or filter that gives the form its value. */
let value_rest: t => option(t);
/* For read-only map_term visitors. In place of continue(e), call
   visit(continue, e). Call finish() after walking the root. */
let pending_lines: unit => ((t => t, t) => t, unit => unit);
