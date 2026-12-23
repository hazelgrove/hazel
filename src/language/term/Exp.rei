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
  | ExplicitNonlabel
  | Label
  | TupLabel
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
type annotation_entry = IdTagged.annotation_entry;
let annotation_trace: t => list(annotation_entry);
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
let match_tup_label:
  Grammar.exp_t(IdTagged.IdTag.t) => option((LabeledTuple.label, t));
let get_label: t => option(LabeledTuple.label);
let is_fun: t => bool;
/* The items of a module literal, the form a module value takes (not
   looking through parens). */
let module_items: t => option(list(Mod.t));
/* Whether the term is itself a module (not looking through parens). */
let is_module: t => bool;
let ctr_name: t => option(Constructor.t);
let is_deferral: t => bool;
let get_num_of_functions: t => option(int);
let replace_all_ids: t => t;
let replace_all_ids_typ: Typ.t => Typ.t;
let unfix: (t, Pat.t) => Grammar.exp_t(IdTagged.IdTag.t);
let get_fn_name: t => option(Var.t);
let map_fn_name: (option(Var.t) => option(Var.t), t) => t;
let get_fn_def_id: t => option(Id.t);
let to_tuple: list(t) => t;
let find_by_id: (Id.t, t) => option(t);
let add_name: (option(string), t) => t;
let tpat_binder: t => option(TPat.t);
let written_apart: t => t;
/* The body of a form that the rest of a program goes on in (`let`, `;`, `type`
   and so on), and the form with another body; None for any other form. */
let spine_body: t => option((t, t => t));
/* [e] with [acc] in its body hole, if the hole is down the binding-form
   spine; [rebuilt] sees each rebuilt node, innermost first */
let graft_spine: (~rebuilt: t => t=?, Id.t, t, t) => option(t);
/* The names free in an expression, sorted and without duplicates. A
   closure's environment is not looked into, and a binder the walk does not
   track can make a bound name show up as free. */
let free_vars: t => list(Var.t);
/* The items of a module as items a program can have: a binder renamed in the
   running program shows the label it keeps, `let (y=y') = e`, and so does an
   evaluated binding whose name a later item uses for something else. */
let module_items_as_written: list(Mod.t) => list(Mod.t);
