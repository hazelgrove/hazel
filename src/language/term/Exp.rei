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
/* Types compared as fast_equal_with_annotations compares those inside an
   expression. Typ.fast_equal_with_annotations asks only whether they mean the
   same: it takes (_=Int, Int) for (Int, _=Int), one label hole or malformed
   label for another, and `poly a -> a` for `poly b -> b`. */
let fast_equal_typ_with_annotations: (TermBase.Typ.t, TermBase.Typ.t) => bool;

/* fast_equal_with_annotations for a batch of comparisons, of two expressions
   and of parts of them with one another: it keeps each answer, and looks again
   at no part it has compared. Make a new one for each batch, as it holds on to
   what it has compared. */
let fast_equal_with_annotations_remembering: (unit, t, t) => bool;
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
   order they are in, unless they have theirs */
let number_deferrals: list(TupleEntry.t(t)) => list(TupleEntry.t(t));
let get_num_of_functions: t => option(int);
let replace_all_ids:
  (
    ~f_mod:
      (TermBase.Mod.t => TermBase.Mod.t, TermBase.Mod.t) => TermBase.Mod.t=?,
    ~f_sig:
      (TermBase.Sig.t => TermBase.Sig.t, TermBase.Sig.t) => TermBase.Sig.t=?,
    ~f_mpat:
      (TermBase.MPat.t => TermBase.MPat.t, TermBase.MPat.t) => TermBase.MPat.t
        =?,
    ~f_any:
      (TermBase.Any.t => TermBase.Any.t, TermBase.Any.t) => TermBase.Any.t=?,
    t
  ) =>
  t;
let replace_all_ids_typ:
  (
    ~f_mod:
      (TermBase.Mod.t => TermBase.Mod.t, TermBase.Mod.t) => TermBase.Mod.t=?,
    ~f_sig:
      (TermBase.Sig.t => TermBase.Sig.t, TermBase.Sig.t) => TermBase.Sig.t=?,
    ~f_mpat:
      (TermBase.MPat.t => TermBase.MPat.t, TermBase.MPat.t) => TermBase.MPat.t
        =?,
    ~f_any:
      (TermBase.Any.t => TermBase.Any.t, TermBase.Any.t) => TermBase.Any.t=?,
    Typ.t
  ) =>
  Typ.t;
let unfix: (t, Pat.t) => Grammar.exp_t(IdTagged.IdTag.t);
let get_fn_name: t => option(Var.t);
let map_fn_name: (option(Var.t) => option(Var.t), t) => t;
let get_fn_def_id: t => option(Id.t);
/* A tuple of the entries. A single one without a label is written with `_`,
   the only way to write it: (1) is just 1. */
let to_tuple: list(TupleEntry.t(t)) => t;
let find_by_id: (Id.t, t) => option(t);
let add_name: (option(string), t) => t;
let tpat_binder: t => option(TPat.t);
let written_apart: t => t;
/* The names free in an expression, sorted and without duplicates. A
   closure's environment is not looked into, and a binder the walk does not
   track can make a bound name show up as free. */
let free_vars: t => list(Var.t);
/* Calls a function on every expression in an expression, itself included and
   last, with the names free in it as `free_vars` has them, and those that
   `also_reads` gives for the expressions in it, bound by the same binders.
   Expressions inside types are not among them. */
/* Calls the function on every expression, each before those in it. The others
   are for the terms of other sorts, as in map_term. */
let iter:
  (
    ~f_pat:
      (TermBase.Pat.t => TermBase.Pat.t, TermBase.Pat.t) => TermBase.Pat.t=?,
    ~f_mod:
      (TermBase.Mod.t => TermBase.Mod.t, TermBase.Mod.t) => TermBase.Mod.t=?,
    ~f_mpat:
      (TermBase.MPat.t => TermBase.MPat.t, TermBase.MPat.t) => TermBase.MPat.t
        =?,
    t => unit,
    t
  ) =>
  unit;
let iter_with_free_vars:
  (~also_reads: t => list(Var.t)=?, ~f: (t, String.Set.t) => unit, t) => unit;
