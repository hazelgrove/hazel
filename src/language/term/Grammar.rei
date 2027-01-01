[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type projector_data = {
  kind: ProjectorKind.t,
  model: string,
};
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type deferral_position_t =
  | InAp
  /* Only in elaborations: it takes this one of the arguments left */
  | InApNth(int)
  | OutsideAp;
/* A closed signature binds only the root of a path. `up` counts enclosing
   signatures, zero for the one containing the item. The surrounding
   selections retain their own labels, kinds and source locations. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type member_root =
  | ValueRoot(string)
  | TypeRoot(string);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type member_ref = {
  up: int,
  root: member_root,
};

/* Along a module path the left side of each dot is a module.
   A continuing dot selects a submodule, the last one a type.
   A projection from a type (including a signature) is ProdProjection. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type selection =
  | ModuleStep
  | TypeStep;

type any_t('a) =
  | Exp(exp_t('a))
  | Pat(pat_t('a))
  | Typ(typ_t('a))
  | TPat(tpat_t('a))
  | Rul(rul_t('a))
  | Drv(DrvGrammar.any_t('a))
  | Mod(mod_t('a))
  | Sig(sig_t('a))
  | MPat(mpat_t('a))
  | Label(label_t('a))
  | Hyp(hyp_t('a))
  | Any(unit)
/* A tuple entry's label, or the field named on the right of a dot. */
and label_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | Label(string)
  /* `_ = e`: an entry explicitly left unlabeled */
  | ExplicitNonlabel
and label_t('a) = Annotated.t(label_term('a), 'a)
/* An entry of a tuple. A labeled entry's annotation holds its `=` tile's
   id; the tuple, not the entry, owns that id in the statics map. */
and tuple_entry('a, 'e) =
  | Labeled('a, label_t('a), 'e)
  | Unlabeled('e)
and exp_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | DynamicErrorHole(exp_t('a), InvalidOperationError.t)
  | Deferral(deferral_position_t)
  | Undefined
  | Atom(Atom.t)
  | DrvQuote(DrvGrammar.any_t('a), DrvSort.t)
  | ListLit((list(exp_t('a)), typ_t('a)))
  | Constructor(string, option(option(typ_t('a))))
  | Fun(pat_t('a), exp_t('a), option(typ_t('a)), option(Var.t))
  | TypFun(tpat_t('a), exp_t('a), option(Var.t))
  | Tuple(list(tuple_entry('a, exp_t('a))))
  /* A backtick label used as a value, e.g. an argument to select_labels */
  | LabelLit(string)
  | Dot(exp_t('a), label_t('a))
  | LivelitName(string)
  | Var(Var.t)
  | Let(pat_t('a), exp_t('a), exp_t('a))
  | Theorem(hyp_t('a), exp_t('a), exp_t('a))
  | Forall(pat_t('a), exp_t('a))
  | FixF(pat_t('a), exp_t('a), option(Environment.t(exp_t('a))))
  | TyAlias(tpat_t('a), typ_t('a), exp_t('a))
  | Use(typ_t('a), exp_t('a))
  | Ap(Operators.ap_direction, exp_t('a), exp_t('a))
  | TypAp(exp_t('a), typ_t('a))
  | DeferredAp(exp_t('a), list(tuple_entry('a, exp_t('a))))
  | If(exp_t('a), exp_t('a), exp_t('a))
  | Seq(exp_t('a), exp_t('a))
  | Test(exp_t('a))
  | HintedTest(exp_t('a), exp_t('a))
  | Filter(stepper_filter_kind_t('a), exp_t('a))
  | Closure(Environment.t(exp_t('a)), exp_t('a))
  | Parens(exp_t('a))
  | Projector(projector_data, exp_t('a))
  | Cons(exp_t('a), exp_t('a), typ_t('a))
  | ListConcat(exp_t('a), exp_t('a), typ_t('a))
  | UnOp(Operators.op_un, exp_t('a))
  | BinOp(Operators.op_bin, exp_t('a), exp_t('a))
  | BuiltinFun(string)
  | Match(exp_t('a), list((pat_t('a), exp_t('a))))
  | TupleExtension(exp_t('a), exp_t('a))
  | Asc(exp_t('a), typ_t('a))
  | Module(list(mod_t('a)))
  | ModuleExp(mpat_t('a), exp_t('a), exp_t('a))
and exp_t('a) = Annotated.t(exp_term('a), 'a)
and pat_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | Wild
  | Atom(Atom.t)
  | ListLit(list(pat_t('a)))
  | Constructor(string, option(option(typ_t('a))))
  /* The path in a qualified pattern is checked as in an expression.
     Only a bare, typed Constructor reaches matching. */
  | Qualified(exp_t('a), label_t('a))
  | Cons(pat_t('a), pat_t('a))
  | Var(Var.t)
  | Tuple(list(tuple_entry('a, pat_t('a))))
  /* A backtick label matched as a value, e.g. `a` in a case arm */
  | LabelLit(string)
  | Parens(pat_t('a))
  | Projector(projector_data, pat_t('a))
  | Ap(pat_t('a), pat_t('a))
  | TypeParams(pat_t('a), tpat_t('a))
  | Asc(pat_t('a), typ_t('a))
and pat_t('a) = Annotated.t(pat_term('a), 'a)
and typ_term('a) =
  | Unknown(type_provenance('a))
  | Atom(Atom.cls)
  | DrvQuoteTy(DrvSort.t)
  | Var(TyVar.t)
  | List(typ_t('a))
  | Arrow(typ_t('a), typ_t('a))
  | TypAbs(tpat_t('a), typ_t('a))
  | TypParamAp(typ_t('a), typ_t('a))
  /* The multiple type arguments of one application, only ever as the
     argument of a `TypParamAp` (`T(a, b)`) or of a value-level `TypAp`
     (`f@<Int, Bool>`); `T((a, b))` applies `T` to one argument, the
     tuple. */
  | TypTuple(list(typ_t('a)))
  /* A `_` for an argument to be supplied later, only ever as a slot of a
     `TypParamAp`'s argument: `T(String, _)` (TypDeferral). A `_` anywhere
     else is no type, and is a hole. */
  | Deferral
  | Sum(ConstructorMap.ordered(typ_t('a)))
  | Prod(list(tuple_entry('a, typ_t('a))))
  /* the type of a backtick label value */
  | Label(string)
  | Parens(typ_t('a))
  | Projector(projector_data, typ_t('a))
  | Rec(tpat_t('a), typ_t('a))
  | Poly(tpat_t('a), typ_t('a))
  | ProdProjection(typ_t('a), label_t('a))
  | ProdExtension(typ_t('a), typ_t('a))
  | Sig(signature('a))
  /* Inside a closed signature, a type that an item before this one declares.
     Only closing makes it; it is not written, and prints as its path. */
  | TypeMember(member_ref)
  | Path(path_step('a))
and path_step('a) =
  | Select(typ_t('a), selection, label_t('a))
  /* The parser reads f(x) as TypParamAp. Before a module dot it is
     a value call. Record that once, like the namespace of each dot. */
  | Call(typ_t('a), typ_t('a))
  | Literal(Atom.t)
  | Instantiate(typ_t('a), typ_t('a))
  | Narrow(typ_t('a), typ_t('a))
  /* Only statics makes it; it is not written, and prints as its name. */
  | Hidden(hidden('a))
  /* In what is known of a thing, that thing: the start of a path to a part. */
  | This
/* RULE (the page, §6). A thing whose name has ended and that a type still speaks
   of: an entry `h : ρ` of `H`. The name carries its entry, so that `H` is what a
   type names, and no rule has to hand it on. Two are one if their names are: the
   entry is what is known of it. */
and hidden('a) = {
  name: TyVar.t,
  /* [name] is [Thing.name] of it. */
  thing: Thing.t,
  typ: typ_t('a),
  known: known('a),
}
/* What is known of a value beside its type (Known): a path to it, and
   what is known of its parts. */
and known('a) = {
  at: option(typ_t('a)),
  parts: known_parts('a),
}
and known_parts('a) =
  | Nothing
  /* Of a tuple, in the order of the entries of its type. */
  | Entries(list(known('a)))
  /* Of a module: those of its values of which something is known. */
  | Members(list((string, known('a))))
  /* Of what a function gives, whatever it is given. */
  | Result(known('a))
  /* Of each element of a list. */
  | Elements(known('a))
and typ_t('a)
/* A signature type as written, its items scoping sequentially (a later item
   may mention an earlier type member), or closed (TypeDecl.close). */
and signature('a) =
  | Open(list(sig_t('a)))
  | Closed(ClosedSig.t(sig_t('a)))
and tpat_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | Var(TyVar.t)
  | Param(tpat_t('a), list(tpat_t('a)))
  | Nonrec(tpat_t('a))
  /* the binder list of `poly a, b -> …` (also `typfun`, `abs`) */
  | Tuple(list(tpat_t('a)))
  | Parens(tpat_t('a))
and tpat_t('a) = Annotated.t(tpat_term('a), 'a)
and rul_term('a) =
  | Invalid(string)
  | MultiHole(list(any_t('a)))
  | Rules(exp_t('a), list((pat_t('a), exp_t('a))))
and rul_t('a) = Annotated.t(rul_term('a), 'a)
and mod_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | ModLet(pat_t('a), exp_t('a))
  | ModType(tpat_t('a), typ_t('a))
  | ModExp(exp_t('a))
  | ModuleMod(mpat_t('a), exp_t('a))
  /* Dynamics only: a `let` item some of whose binders substitution renamed,
     so that none captures a name of a value put under it. The list pairs each
     new name with the label the member keeps. */
  | ModRenamed(list((Var.t, Var.t)), pat_t('a), exp_t('a))
  /* Dynamics only: a binding whose definition has been evaluated. A module
     whose items are all ModVal is a module value. */
  | ModVal(Var.t, exp_t('a))
and mod_t('a) = Annotated.t(mod_term('a), 'a)
and sig_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  /* A whole item hole in a closed signature, with the type
     arguments a filling could mention. */
  | SigHole(list(any_t('a)), typ_t('a))
  | SigLet(pat_t('a))
  | SigType(tpat_t('a), option(typ_t('a)))
  /* `module M : S` declares a sub-module member (the MPat carries the
     optional signature). */
  | SigModule(mpat_t('a))
and sig_t('a) = Annotated.t(sig_term('a), 'a)
and mpat_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | Var(Var.t)
  | Arguments(mpat_t('a), pat_t('a))
  | TypeParams(mpat_t('a), tpat_t('a))
  | Asc(mpat_t('a), typ_t('a))
and mpat_t('a) = Annotated.t(mpat_term('a), 'a)
/* The name a theorem gives a fact. It binds in the theorem namespace, not
   the variable one. */
and hyp_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | Var(Var.t)
and hyp_t('a) = Annotated.t(hyp_term('a), 'a)
and stepper_filter_kind_t('a) =
  | Filter(filter('a))
  | Residue(int, FilterAction.t)
and type_hole('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
and type_provenance('a) =
  | Dynamic
  | SynSwitch
  | Hole(type_hole('a))
  /* A hidden type makes no runtime demand. Retain its checked
     path, or at its declaration the public signature of the seal,
     to typecheck an elaborated part or a displayed step. */
  | Erased(typ_t('a))
  | Internal
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
and filter('a) = {
  pat: exp_t('a),
  act: FilterAction.t,
};
/* The spelling of a type belongs to the grammar. Keep the same abstraction
   inside expressions, annotations, signature items and type arguments. */
let typ: Annotated.t(typ_term('a), 'a) => typ_t('a);
let written: typ_t('a) => Annotated.t(typ_term('a), 'a);

/* Adapt the callback once. Wrapping its continuation would cost stack
   frames for every level of a nested type. */
type mapper('a) = ('a => 'a, 'a) => 'a;
let map_written:
  mapper(Annotated.t(typ_term('a), 'a)) => mapper(typ_t('a));

let map_known: (typ_t('a) => typ_t('b), known('a)) => known('b);
/* A definition, filter or sequence has the rest of the program as its
   body. Menhir has the same structure in a different representation. */
let program_body: exp_t('a) => option(exp_t('a));
/* Enter through the last expression, run [leaf] on the non-chain tail, then
   finish each line in reverse order with its already-folded body answer.
   Stop before any known suffix. */
let fold_program:
  (
    ~body_of: 'a => option('a),
    ~find: 'a => option('b)=?,
    ~enter: 'a => 'frame,
    ~leaf: 'a => 'b,
    ~finish: ('frame, 'b) => 'b,
    'a
  ) =>
  'b;
/* Use the supplied mapper only for the body returned by [body_of]. */
let map_program: (~body_of: 'a => option('a), ('a => 'b, 'a) => 'b, 'a) => 'b;
let map_exp_annotation: ('a => 'b, exp_t('a)) => exp_t('b);
let map_any_annotation: ('a => 'b, any_t('a)) => any_t('b);
let map_pat_annotation: ('a => 'b, pat_t('a)) => pat_t('b);
let map_typ_annotation: ('a => 'b, typ_t('a)) => typ_t('b);
let map_tpat_annotation: ('a => 'b, tpat_t('a)) => tpat_t('b);
let map_rul_annotation: ('a => 'b, rul_t('a)) => rul_t('b);
let map_mod_annotation: ('a => 'b, mod_t('a)) => mod_t('b);
let map_sig_annotation: ('a => 'b, sig_t('a)) => sig_t('b);
let map_hyp_annotation: ('a => 'b, hyp_t('a)) => hyp_t('b);
let map_mpat_annotation: ('a => 'b, mpat_t('a)) => mpat_t('b);
let map_tuple_entry_annotation:
  ('a => 'b, ('a => 'b, 'e1) => 'e2, tuple_entry('a, 'e1)) =>
  tuple_entry('b, 'e2);
let map_label_annotation: ('a => 'b, label_t('a)) => label_t('b);
let map_stepper_filter_kind_annotation:
  ('a => 'b, stepper_filter_kind_t('a)) => stepper_filter_kind_t('b);
let map_type_provenance_annotation:
  ('a => 'b, type_provenance('a)) => type_provenance('b);
let map_type_hole_annotation: ('a => 'b, type_hole('a)) => type_hole('b);
module type DefaultAnnotation = {
  type t;
  let default_value: unit => t;
};
module Factory:
  (DefaultAnnotation: DefaultAnnotation) =>
   {
    type exp = exp_t(DefaultAnnotation.t);
    type pat = pat_t(DefaultAnnotation.t);
    type typ = typ_t(DefaultAnnotation.t);
    type tpat = tpat_t(DefaultAnnotation.t);
    type typ_provenance = type_provenance(DefaultAnnotation.t);
    type mod_ = mod_t(DefaultAnnotation.t);
    type hyp = hyp_t(DefaultAnnotation.t);
    let default_annotation:
      option(DefaultAnnotation.t) => DefaultAnnotation.t;
    module DrvGrammar: {
      let placeholder:
        (~ann: DefaultAnnotation.t=?, unit) =>
        DrvGrammar.any_t(DefaultAnnotation.t);
    };
    module Label: {
      let invalid:
        (~ann: DefaultAnnotation.t=?, string) => label_t(DefaultAnnotation.t);
      let label:
        (~ann: DefaultAnnotation.t=?, string) => label_t(DefaultAnnotation.t);
      let explicit_non_label:
        (~ann: DefaultAnnotation.t=?, unit) => label_t(DefaultAnnotation.t);
      let empty_hole:
        (~ann: DefaultAnnotation.t=?, unit) => label_t(DefaultAnnotation.t);
      let multi_hole:
        (~ann: DefaultAnnotation.t=?, list(any_t(DefaultAnnotation.t))) =>
        label_t(DefaultAnnotation.t);
    };
    module Exp: {
      type t = exp_t(DefaultAnnotation.t);
      let invalid:
        (~ann: DefaultAnnotation.t=?, string) => exp_t(DefaultAnnotation.t);
      let empty_hole:
        (~ann: DefaultAnnotation.t=?, unit) => exp_t(DefaultAnnotation.t);
      let multi_hole:
        (~ann: DefaultAnnotation.t=?, list(any_t(DefaultAnnotation.t))) =>
        exp_t(DefaultAnnotation.t);
      let dynamic_error_hole:
        (
          ~ann: DefaultAnnotation.t=?,
          exp_t(DefaultAnnotation.t),
          InvalidOperationError.t
        ) =>
        exp_t(DefaultAnnotation.t);
      let deferral:
        (~ann: DefaultAnnotation.t=?, deferral_position_t) =>
        exp_t(DefaultAnnotation.t);
      let undefined:
        (~ann: DefaultAnnotation.t=?, unit) => exp_t(DefaultAnnotation.t);
      let basic:
        (~ann: DefaultAnnotation.t=?, Atom.t) => exp_t(DefaultAnnotation.t);
      let bool:
        (~ann: DefaultAnnotation.t=?, bool) => exp_t(DefaultAnnotation.t);
      let big_int:
        (~ann: DefaultAnnotation.t=?, Util.Bigint.t) =>
        exp_t(DefaultAnnotation.t);
      let int:
        (~ann: DefaultAnnotation.t=?, int) => exp_t(DefaultAnnotation.t);
      let sint:
        (~ann: DefaultAnnotation.t=?, int) => exp_t(DefaultAnnotation.t);
      let float:
        (~ann: DefaultAnnotation.t=?, float) => exp_t(DefaultAnnotation.t);
      let string:
        (~ann: DefaultAnnotation.t=?, string) => exp_t(DefaultAnnotation.t);
      let nat:
        (~ann: DefaultAnnotation.t=?, Util.Bigint.t) =>
        exp_t(DefaultAnnotation.t);
      let drv_exp:
        (
          ~ann: DefaultAnnotation.t=?,
          Language__DrvGrammar.any_t(DefaultAnnotation.t),
          DrvSort.t
        ) =>
        exp_t(DefaultAnnotation.t);
      let list_lit:
        (
          ~ann: DefaultAnnotation.t=?,
          ~ty: typ_t(DefaultAnnotation.t),
          list(exp_t(DefaultAnnotation.t))
        ) =>
        exp_t(DefaultAnnotation.t);
      let constructor:
        (
          ~ann: DefaultAnnotation.t=?,
          string,
          option(option(typ_t(DefaultAnnotation.t)))
        ) =>
        exp_t(DefaultAnnotation.t);
      let fn:
        (
          ~ann: DefaultAnnotation.t=?,
          pat_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t),
          option(typ_t(DefaultAnnotation.t)),
          option(Var.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let typ_fun:
        (
          ~ann: DefaultAnnotation.t=?,
          tpat_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t),
          option(Var.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      /* an unlabeled tuple */
      let tuple:
        (~ann: DefaultAnnotation.t=?, list(exp_t(DefaultAnnotation.t))) =>
        exp_t(DefaultAnnotation.t);
      let tuple_entries:
        (
          ~ann: DefaultAnnotation.t=?,
          list(tuple_entry(DefaultAnnotation.t, exp_t(DefaultAnnotation.t)))
        ) =>
        exp_t(DefaultAnnotation.t);
      let label_lit:
        (~ann: DefaultAnnotation.t=?, string) => exp_t(DefaultAnnotation.t);
      /* An entry labeled with a name; ~ann is the `=` tile's */
      let labeled:
        (
          ~ann: DefaultAnnotation.t=?,
          ~label_ann: DefaultAnnotation.t=?,
          string,
          exp_t(DefaultAnnotation.t)
        ) =>
        tuple_entry(DefaultAnnotation.t, exp_t(DefaultAnnotation.t));
      /* An entry with any label */
      let labeled':
        (
          ~ann: DefaultAnnotation.t=?,
          label_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        tuple_entry(DefaultAnnotation.t, exp_t(DefaultAnnotation.t));
      let dot:
        (
          ~ann: DefaultAnnotation.t=?,
          exp_t(DefaultAnnotation.t),
          label_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let tuple_extension:
        (
          ~ann: DefaultAnnotation.t=?,
          exp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let var:
        (~ann: DefaultAnnotation.t=?, Var.t) => exp_t(DefaultAnnotation.t);
      let livelit_name:
        (~ann: DefaultAnnotation.t=?, string) => exp_t(DefaultAnnotation.t);
      let livelit_ap:
        (
          ~ann: DefaultAnnotation.t=?,
          Operators.ap_direction,
          exp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let let_:
        (
          ~ann: DefaultAnnotation.t=?,
          pat_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let theorem:
        (
          ~ann: DefaultAnnotation.t=?,
          hyp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let forall:
        (
          ~ann: DefaultAnnotation.t=?,
          pat_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let fix_f:
        (
          ~ann: DefaultAnnotation.t=?,
          pat_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t),
          option(Environment.t(exp_t(DefaultAnnotation.t)))
        ) =>
        exp_t(DefaultAnnotation.t);
      let ty_alias:
        (
          ~ann: DefaultAnnotation.t=?,
          tpat_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let use:
        (
          ~ann: DefaultAnnotation.t=?,
          typ_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let ap:
        (
          ~ann: DefaultAnnotation.t=?,
          Operators.ap_direction,
          exp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let typ_ap:
        (
          ~ann: DefaultAnnotation.t=?,
          exp_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      /* unlabeled arguments */
      let deferred_ap:
        (
          ~ann: DefaultAnnotation.t=?,
          exp_t(DefaultAnnotation.t),
          list(exp_t(DefaultAnnotation.t))
        ) =>
        exp_t(DefaultAnnotation.t);
      let if_:
        (
          ~ann: DefaultAnnotation.t=?,
          exp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let seq:
        (
          ~ann: DefaultAnnotation.t=?,
          exp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let test:
        (~ann: DefaultAnnotation.t=?, exp_t(DefaultAnnotation.t)) =>
        exp_t(DefaultAnnotation.t);
      let hinted_test:
        (
          ~ann: DefaultAnnotation.t=?,
          exp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let filter:
        (
          ~ann: DefaultAnnotation.t=?,
          stepper_filter_kind_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let closure:
        (
          ~ann: DefaultAnnotation.t=?,
          Environment.t(exp_t(DefaultAnnotation.t)),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let parens:
        (~ann: DefaultAnnotation.t=?, exp_t(DefaultAnnotation.t)) =>
        exp_t(DefaultAnnotation.t);
      let projector:
        (
          ~ann: DefaultAnnotation.t=?,
          projector_data,
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let cons:
        (
          ~ann: DefaultAnnotation.t=?,
          ~ty: typ_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let list_concat:
        (
          ~ann: DefaultAnnotation.t=?,
          ~ty: typ_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let un_op:
        (
          ~ann: DefaultAnnotation.t=?,
          Operators.op_un,
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let bin_op:
        (
          ~ann: DefaultAnnotation.t=?,
          Operators.op_bin,
          exp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let builtin_fun:
        (~ann: DefaultAnnotation.t=?, string) => exp_t(DefaultAnnotation.t);
      let match:
        (
          ~ann: DefaultAnnotation.t=?,
          exp_t(DefaultAnnotation.t),
          list((pat_t(DefaultAnnotation.t), exp_t(DefaultAnnotation.t)))
        ) =>
        exp_t(DefaultAnnotation.t);
      let asc:
        (
          ~ann: DefaultAnnotation.t=?,
          exp_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
      let module_:
        (~ann: DefaultAnnotation.t=?, list(mod_t(DefaultAnnotation.t))) =>
        exp_t(DefaultAnnotation.t);
      let module_exp:
        (
          ~ann: DefaultAnnotation.t=?,
          mpat_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        exp_t(DefaultAnnotation.t);
    };
    module Pat: {
      let invalid:
        (~ann: DefaultAnnotation.t=?, string) => pat_t(DefaultAnnotation.t);
      let empty_hole:
        (~ann: DefaultAnnotation.t=?, unit) => pat_t(DefaultAnnotation.t);
      let multi_hole:
        (~ann: DefaultAnnotation.t=?, list(any_t(DefaultAnnotation.t))) =>
        pat_t(DefaultAnnotation.t);
      let wild:
        (~ann: DefaultAnnotation.t=?, unit) => pat_t(DefaultAnnotation.t);
      let basic:
        (~ann: DefaultAnnotation.t=?, Atom.t) => pat_t(DefaultAnnotation.t);
      let big_int:
        (~ann: DefaultAnnotation.t=?, Util.Bigint.t) =>
        pat_t(DefaultAnnotation.t);
      let int:
        (~ann: DefaultAnnotation.t=?, int) => pat_t(DefaultAnnotation.t);
      let sint:
        (~ann: DefaultAnnotation.t=?, int) => pat_t(DefaultAnnotation.t);
      let float:
        (~ann: DefaultAnnotation.t=?, float) => pat_t(DefaultAnnotation.t);
      let bool:
        (~ann: DefaultAnnotation.t=?, bool) => pat_t(DefaultAnnotation.t);
      let string:
        (~ann: DefaultAnnotation.t=?, string) => pat_t(DefaultAnnotation.t);
      let nat:
        (~ann: DefaultAnnotation.t=?, Util.Bigint.t) =>
        pat_t(DefaultAnnotation.t);
      let list_lit:
        (~ann: DefaultAnnotation.t=?, list(pat_t(DefaultAnnotation.t))) =>
        pat_t(DefaultAnnotation.t);
      let constructor:
        (
          ~ann: DefaultAnnotation.t=?,
          string,
          option(option(typ_t(DefaultAnnotation.t)))
        ) =>
        pat_t(DefaultAnnotation.t);
      let cons:
        (
          ~ann: DefaultAnnotation.t=?,
          pat_t(DefaultAnnotation.t),
          pat_t(DefaultAnnotation.t)
        ) =>
        pat_t(DefaultAnnotation.t);
      let var:
        (~ann: DefaultAnnotation.t=?, Var.t) => pat_t(DefaultAnnotation.t);
      /* an unlabeled tuple */
      let tuple:
        (~ann: DefaultAnnotation.t=?, list(pat_t(DefaultAnnotation.t))) =>
        pat_t(DefaultAnnotation.t);
      let tuple_entries:
        (
          ~ann: DefaultAnnotation.t=?,
          list(tuple_entry(DefaultAnnotation.t, pat_t(DefaultAnnotation.t)))
        ) =>
        pat_t(DefaultAnnotation.t);
      let label_lit:
        (~ann: DefaultAnnotation.t=?, string) => pat_t(DefaultAnnotation.t);
      /* An entry labeled with a name; ~ann is the `=` tile's */
      let labeled:
        (
          ~ann: DefaultAnnotation.t=?,
          ~label_ann: DefaultAnnotation.t=?,
          string,
          pat_t(DefaultAnnotation.t)
        ) =>
        tuple_entry(DefaultAnnotation.t, pat_t(DefaultAnnotation.t));
      /* An entry with any label */
      let labeled':
        (
          ~ann: DefaultAnnotation.t=?,
          label_t(DefaultAnnotation.t),
          pat_t(DefaultAnnotation.t)
        ) =>
        tuple_entry(DefaultAnnotation.t, pat_t(DefaultAnnotation.t));
      let parens:
        (~ann: DefaultAnnotation.t=?, pat_t(DefaultAnnotation.t)) =>
        pat_t(DefaultAnnotation.t);
      let projector:
        (
          ~ann: DefaultAnnotation.t=?,
          projector_data,
          pat_t(DefaultAnnotation.t)
        ) =>
        pat_t(DefaultAnnotation.t);
      let ap:
        (
          ~ann: DefaultAnnotation.t=?,
          pat_t(DefaultAnnotation.t),
          pat_t(DefaultAnnotation.t)
        ) =>
        pat_t(DefaultAnnotation.t);
      let asc:
        (
          ~ann: DefaultAnnotation.t=?,
          pat_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t)
        ) =>
        pat_t(DefaultAnnotation.t);
    };
    module Typ: {
      let unknown:
        (~ann: DefaultAnnotation.t=?, type_provenance(DefaultAnnotation.t)) =>
        typ_t(DefaultAnnotation.t);
      let int:
        (~ann: DefaultAnnotation.t=?, unit) => typ_t(DefaultAnnotation.t);
      let sint:
        (~ann: DefaultAnnotation.t=?, unit) => typ_t(DefaultAnnotation.t);
      let float:
        (~ann: DefaultAnnotation.t=?, unit) => typ_t(DefaultAnnotation.t);
      let bool:
        (~ann: DefaultAnnotation.t=?, unit) => typ_t(DefaultAnnotation.t);
      let string:
        (~ann: DefaultAnnotation.t=?, unit) => typ_t(DefaultAnnotation.t);
      let nat:
        (~ann: DefaultAnnotation.t=?, unit) => typ_t(DefaultAnnotation.t);
      let drv_typ:
        (~ann: DefaultAnnotation.t=?, DrvSort.t) => typ_t(DefaultAnnotation.t);
      let var:
        (~ann: DefaultAnnotation.t=?, string) => typ_t(DefaultAnnotation.t);
      let list:
        (~ann: DefaultAnnotation.t=?, typ_t(DefaultAnnotation.t)) =>
        typ_t(DefaultAnnotation.t);
      let arrow:
        (
          ~ann: DefaultAnnotation.t=?,
          typ_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t)
        ) =>
        typ_t(DefaultAnnotation.t);
      let typ_abs:
        (
          ~ann: DefaultAnnotation.t=?,
          tpat_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t)
        ) =>
        typ_t(DefaultAnnotation.t);
      let typ_param_ap:
        (
          ~ann: DefaultAnnotation.t=?,
          typ_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t)
        ) =>
        typ_t(DefaultAnnotation.t);
      let typ_tuple:
        (~ann: DefaultAnnotation.t=?, list(typ_t(DefaultAnnotation.t))) =>
        typ_t(DefaultAnnotation.t);
      let sum:
        (
          ~ann: DefaultAnnotation.t=?,
          ConstructorMap.t(typ_t(DefaultAnnotation.t))
        ) =>
        typ_t(DefaultAnnotation.t);
      /* an unlabeled product */
      let prod:
        (~ann: DefaultAnnotation.t=?, list(typ_t(DefaultAnnotation.t))) =>
        typ_t(DefaultAnnotation.t);
      let prod_entries:
        (
          ~ann: DefaultAnnotation.t=?,
          list(tuple_entry(DefaultAnnotation.t, typ_t(DefaultAnnotation.t)))
        ) =>
        typ_t(DefaultAnnotation.t);
      /* An entry labeled with a name; ~ann is the `=` tile's */
      let labeled:
        (
          ~ann: DefaultAnnotation.t=?,
          ~label_ann: DefaultAnnotation.t=?,
          string,
          typ_t(DefaultAnnotation.t)
        ) =>
        tuple_entry(DefaultAnnotation.t, typ_t(DefaultAnnotation.t));
      /* An entry with any label */
      let labeled':
        (
          ~ann: DefaultAnnotation.t=?,
          label_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t)
        ) =>
        tuple_entry(DefaultAnnotation.t, typ_t(DefaultAnnotation.t));
      let type_member:
        (~ann: DefaultAnnotation.t=?, ~up: int=?, member_root) =>
        typ_t(DefaultAnnotation.t);
      let sig_:
        (~ann: DefaultAnnotation.t=?, list(sig_t(DefaultAnnotation.t))) =>
        typ_t(DefaultAnnotation.t);
      let prod_projection:
        (
          ~ann: DefaultAnnotation.t=?,
          typ_t(DefaultAnnotation.t),
          label_t(DefaultAnnotation.t)
        ) =>
        typ_t(DefaultAnnotation.t);
      let prod_extension:
        (
          ~ann: DefaultAnnotation.t=?,
          typ_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t)
        ) =>
        typ_t(DefaultAnnotation.t);
      let label:
        (~ann: DefaultAnnotation.t=?, string) => typ_t(DefaultAnnotation.t);
      let deferral:
        (~ann: DefaultAnnotation.t=?, unit) => typ_t(DefaultAnnotation.t);
      let parens:
        (~ann: DefaultAnnotation.t=?, typ_t(DefaultAnnotation.t)) =>
        typ_t(DefaultAnnotation.t);
      let projector:
        (
          ~ann: DefaultAnnotation.t=?,
          projector_data,
          typ_t(DefaultAnnotation.t)
        ) =>
        typ_t(DefaultAnnotation.t);
      let rec_:
        (
          ~ann: DefaultAnnotation.t=?,
          tpat_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t)
        ) =>
        typ_t(DefaultAnnotation.t);
      let poly:
        (
          ~ann: DefaultAnnotation.t=?,
          tpat_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t)
        ) =>
        typ_t(DefaultAnnotation.t);
      let empty_hole:
        (~ann: DefaultAnnotation.t=?, unit) => typ_t(DefaultAnnotation.t);
    };
    module TPat: {
      let invalid:
        (~ann: DefaultAnnotation.t=?, string) => tpat_t(DefaultAnnotation.t);
      let empty_hole:
        (~ann: DefaultAnnotation.t=?, unit) => tpat_t(DefaultAnnotation.t);
      let multi_hole:
        (~ann: DefaultAnnotation.t=?, list(any_t(DefaultAnnotation.t))) =>
        tpat_t(DefaultAnnotation.t);
      let var:
        (~ann: DefaultAnnotation.t=?, string) => tpat_t(DefaultAnnotation.t);
      let param:
        (
          ~ann: DefaultAnnotation.t=?,
          tpat_t(DefaultAnnotation.t),
          list(tpat_t(DefaultAnnotation.t))
        ) =>
        tpat_t(DefaultAnnotation.t);
      let tuple:
        (~ann: DefaultAnnotation.t=?, list(tpat_t(DefaultAnnotation.t))) =>
        tpat_t(DefaultAnnotation.t);
      let parens:
        (~ann: DefaultAnnotation.t=?, tpat_t(DefaultAnnotation.t)) =>
        tpat_t(DefaultAnnotation.t);
    };
    module Rul: {
      let rul_invalid:
        (~ann: DefaultAnnotation.t=?, string) => rul_t(DefaultAnnotation.t);
      let rul_hole:
        (~ann: DefaultAnnotation.t=?, list(any_t(DefaultAnnotation.t))) =>
        rul_t(DefaultAnnotation.t);
      let rul_rules:
        (
          ~ann: DefaultAnnotation.t=?,
          exp_t(DefaultAnnotation.t),
          list((pat_t(DefaultAnnotation.t), exp_t(DefaultAnnotation.t)))
        ) =>
        rul_t(DefaultAnnotation.t);
    };
    module Mod: {
      let invalid:
        (~ann: DefaultAnnotation.t=?, string) => mod_t(DefaultAnnotation.t);
      let empty_hole:
        (~ann: DefaultAnnotation.t=?, unit) => mod_t(DefaultAnnotation.t);
      let multi_hole:
        (~ann: DefaultAnnotation.t=?, list(any_t(DefaultAnnotation.t))) =>
        mod_t(DefaultAnnotation.t);
      let mod_let:
        (
          ~ann: DefaultAnnotation.t=?,
          pat_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        mod_t(DefaultAnnotation.t);
      let mod_type:
        (
          ~ann: DefaultAnnotation.t=?,
          tpat_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t)
        ) =>
        mod_t(DefaultAnnotation.t);
      let mod_exp:
        (~ann: DefaultAnnotation.t=?, exp_t(DefaultAnnotation.t)) =>
        mod_t(DefaultAnnotation.t);
      let module_mod:
        (
          ~ann: DefaultAnnotation.t=?,
          mpat_t(DefaultAnnotation.t),
          exp_t(DefaultAnnotation.t)
        ) =>
        mod_t(DefaultAnnotation.t);
    };
    module Sig: {
      let invalid:
        (~ann: DefaultAnnotation.t=?, string) => sig_t(DefaultAnnotation.t);
      let empty_hole:
        (~ann: DefaultAnnotation.t=?, unit) => sig_t(DefaultAnnotation.t);
      let multi_hole:
        (~ann: DefaultAnnotation.t=?, list(any_t(DefaultAnnotation.t))) =>
        sig_t(DefaultAnnotation.t);
      let sig_let:
        (~ann: DefaultAnnotation.t=?, pat_t(DefaultAnnotation.t)) =>
        sig_t(DefaultAnnotation.t);
      let sig_type:
        (
          ~ann: DefaultAnnotation.t=?,
          tpat_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t)
        ) =>
        sig_t(DefaultAnnotation.t);
      let sig_module:
        (~ann: DefaultAnnotation.t=?, mpat_t(DefaultAnnotation.t)) =>
        sig_t(DefaultAnnotation.t);
    };
    module MPat: {
      let invalid:
        (~ann: DefaultAnnotation.t=?, string) => mpat_t(DefaultAnnotation.t);
      let empty_hole:
        (~ann: DefaultAnnotation.t=?, unit) => mpat_t(DefaultAnnotation.t);
      let multi_hole:
        (~ann: DefaultAnnotation.t=?, list(any_t(DefaultAnnotation.t))) =>
        mpat_t(DefaultAnnotation.t);
      let var:
        (~ann: DefaultAnnotation.t=?, Var.t) => mpat_t(DefaultAnnotation.t);
      let asc:
        (
          ~ann: DefaultAnnotation.t=?,
          mpat_t(DefaultAnnotation.t),
          typ_t(DefaultAnnotation.t)
        ) =>
        mpat_t(DefaultAnnotation.t);
    };
    module Hyp: {
      let invalid:
        (~ann: DefaultAnnotation.t=?, string) => hyp_t(DefaultAnnotation.t);
      let empty_hole:
        (~ann: DefaultAnnotation.t=?, unit) => hyp_t(DefaultAnnotation.t);
      let multi_hole:
        (~ann: DefaultAnnotation.t=?, list(any_t(DefaultAnnotation.t))) =>
        hyp_t(DefaultAnnotation.t);
      let var:
        (~ann: DefaultAnnotation.t=?, Var.t) => hyp_t(DefaultAnnotation.t);
    };
    module StepperFilter: {
      let filter:
        filter(DefaultAnnotation.t) =>
        stepper_filter_kind_t(DefaultAnnotation.t);
      let residue:
        (int, FilterAction.t) => stepper_filter_kind_t(DefaultAnnotation.t);
    };
    module TypeHole: {
      let invalid: string => type_hole(DefaultAnnotation.t);
      let empty_hole: unit => type_hole(DefaultAnnotation.t);
      let multi_hole:
        list(any_t(DefaultAnnotation.t)) => type_hole(DefaultAnnotation.t);
    };
    module TypeProvenance: {
      let syn_switch: unit => type_provenance(DefaultAnnotation.t);
      let hole:
        type_hole(DefaultAnnotation.t) =>
        type_provenance(DefaultAnnotation.t);
      let internal: unit => type_provenance(DefaultAnnotation.t);
    };
  };
module UnitGrammar: {
  type exp = exp_t(unit);
  type pat = pat_t(unit);
  type typ = typ_t(unit);
  type tpat = tpat_t(unit);
  type typ_provenance = type_provenance(unit);
  type mod_ = mod_t(unit);
  type hyp = hyp_t(unit);
  let default_annotation: option(unit) => unit;
  module DrvGrammar: {
    let placeholder: (~ann: unit=?, unit) => DrvGrammar.any_t(unit);
  };
  module Label: {
    let invalid: (~ann: unit=?, string) => label_t(unit);
    let label: (~ann: unit=?, string) => label_t(unit);
    let explicit_non_label: (~ann: unit=?, unit) => label_t(unit);
    let empty_hole: (~ann: unit=?, unit) => label_t(unit);
    let multi_hole: (~ann: unit=?, list(any_t(unit))) => label_t(unit);
  };
  module Exp: {
    type t = exp_t(unit);
    let invalid: (~ann: unit=?, string) => exp_t(unit);
    let empty_hole: (~ann: unit=?, unit) => exp_t(unit);
    let multi_hole: (~ann: unit=?, list(any_t(unit))) => exp_t(unit);
    let dynamic_error_hole:
      (~ann: unit=?, exp_t(unit), InvalidOperationError.t) => exp_t(unit);
    let deferral: (~ann: unit=?, deferral_position_t) => exp_t(unit);
    let undefined: (~ann: unit=?, unit) => exp_t(unit);
    let basic: (~ann: unit=?, Atom.t) => exp_t(unit);
    let bool: (~ann: unit=?, bool) => exp_t(unit);
    let big_int: (~ann: unit=?, Util.Bigint.t) => exp_t(unit);
    let int: (~ann: unit=?, int) => exp_t(unit);
    let sint: (~ann: unit=?, int) => exp_t(unit);
    let float: (~ann: unit=?, float) => exp_t(unit);
    let string: (~ann: unit=?, string) => exp_t(unit);
    let nat: (~ann: unit=?, Util.Bigint.t) => exp_t(unit);
    let drv_exp:
      (~ann: unit=?, Language__DrvGrammar.any_t(unit), DrvSort.t) =>
      exp_t(unit);
    let list_lit:
      (~ann: unit=?, ~ty: typ_t(unit), list(exp_t(unit))) => exp_t(unit);
    let constructor:
      (~ann: unit=?, string, option(option(typ_t(unit)))) => exp_t(unit);
    let fn:
      (
        ~ann: unit=?,
        pat_t(unit),
        exp_t(unit),
        option(typ_t(unit)),
        option(Var.t)
      ) =>
      exp_t(unit);
    let typ_fun:
      (~ann: unit=?, tpat_t(unit), exp_t(unit), option(Var.t)) =>
      exp_t(unit);
    let tuple: (~ann: unit=?, list(exp_t(unit))) => exp_t(unit);
    let tuple_entries:
      (~ann: unit=?, list(tuple_entry(unit, exp_t(unit)))) => exp_t(unit);
    let label_lit: (~ann: unit=?, string) => exp_t(unit);
    let labeled:
      (~ann: unit=?, ~label_ann: unit=?, string, exp_t(unit)) =>
      tuple_entry(unit, exp_t(unit));
    let labeled':
      (~ann: unit=?, label_t(unit), exp_t(unit)) =>
      tuple_entry(unit, exp_t(unit));
    let dot: (~ann: unit=?, exp_t(unit), label_t(unit)) => exp_t(unit);
    let tuple_extension:
      (~ann: unit=?, exp_t(unit), exp_t(unit)) => exp_t(unit);
    let var: (~ann: unit=?, Var.t) => exp_t(unit);
    let livelit_name: (~ann: unit=?, string) => exp_t(unit);
    let livelit_ap:
      (~ann: unit=?, Operators.ap_direction, exp_t(unit), exp_t(unit)) =>
      exp_t(unit);
    let let_:
      (~ann: unit=?, pat_t(unit), exp_t(unit), exp_t(unit)) => exp_t(unit);
    let theorem:
      (~ann: unit=?, hyp_t(unit), exp_t(unit), exp_t(unit)) => exp_t(unit);
    let forall: (~ann: unit=?, pat_t(unit), exp_t(unit)) => exp_t(unit);
    let fix_f:
      (
        ~ann: unit=?,
        pat_t(unit),
        exp_t(unit),
        option(Environment.t(exp_t(unit)))
      ) =>
      exp_t(unit);
    let ty_alias:
      (~ann: unit=?, tpat_t(unit), typ_t(unit), exp_t(unit)) => exp_t(unit);
    let use: (~ann: unit=?, typ_t(unit), exp_t(unit)) => exp_t(unit);
    let ap:
      (~ann: unit=?, Operators.ap_direction, exp_t(unit), exp_t(unit)) =>
      exp_t(unit);
    let typ_ap: (~ann: unit=?, exp_t(unit), typ_t(unit)) => exp_t(unit);
    let deferred_ap:
      (~ann: unit=?, exp_t(unit), list(exp_t(unit))) => exp_t(unit);
    let if_:
      (~ann: unit=?, exp_t(unit), exp_t(unit), exp_t(unit)) => exp_t(unit);
    let seq: (~ann: unit=?, exp_t(unit), exp_t(unit)) => exp_t(unit);
    let test: (~ann: unit=?, exp_t(unit)) => exp_t(unit);
    let hinted_test:
      (~ann: unit=?, exp_t(unit), exp_t(unit)) => exp_t(unit);
    let filter:
      (~ann: unit=?, stepper_filter_kind_t(unit), exp_t(unit)) =>
      exp_t(unit);
    let closure:
      (~ann: unit=?, Environment.t(exp_t(unit)), exp_t(unit)) =>
      exp_t(unit);
    let parens: (~ann: unit=?, exp_t(unit)) => exp_t(unit);
    let projector:
      (~ann: unit=?, projector_data, exp_t(unit)) => exp_t(unit);
    let cons:
      (~ann: unit=?, ~ty: typ_t(unit), exp_t(unit), exp_t(unit)) =>
      exp_t(unit);
    let list_concat:
      (~ann: unit=?, ~ty: typ_t(unit), exp_t(unit), exp_t(unit)) =>
      exp_t(unit);
    let un_op: (~ann: unit=?, Operators.op_un, exp_t(unit)) => exp_t(unit);
    let bin_op:
      (~ann: unit=?, Operators.op_bin, exp_t(unit), exp_t(unit)) =>
      exp_t(unit);
    let builtin_fun: (~ann: unit=?, string) => exp_t(unit);
    let match:
      (~ann: unit=?, exp_t(unit), list((pat_t(unit), exp_t(unit)))) =>
      exp_t(unit);
    let asc: (~ann: unit=?, exp_t(unit), typ_t(unit)) => exp_t(unit);
    let module_: (~ann: unit=?, list(mod_t(unit))) => exp_t(unit);
    let module_exp:
      (~ann: unit=?, mpat_t(unit), exp_t(unit), exp_t(unit)) => exp_t(unit);
  };
  module Pat: {
    let invalid: (~ann: unit=?, string) => pat_t(unit);
    let empty_hole: (~ann: unit=?, unit) => pat_t(unit);
    let multi_hole: (~ann: unit=?, list(any_t(unit))) => pat_t(unit);
    let wild: (~ann: unit=?, unit) => pat_t(unit);
    let basic: (~ann: unit=?, Atom.t) => pat_t(unit);
    let big_int: (~ann: unit=?, Util.Bigint.t) => pat_t(unit);
    let int: (~ann: unit=?, int) => pat_t(unit);
    let sint: (~ann: unit=?, int) => pat_t(unit);
    let float: (~ann: unit=?, float) => pat_t(unit);
    let bool: (~ann: unit=?, bool) => pat_t(unit);
    let string: (~ann: unit=?, string) => pat_t(unit);
    let nat: (~ann: unit=?, Util.Bigint.t) => pat_t(unit);
    let list_lit: (~ann: unit=?, list(pat_t(unit))) => pat_t(unit);
    let constructor:
      (~ann: unit=?, string, option(option(typ_t(unit)))) => pat_t(unit);
    let cons: (~ann: unit=?, pat_t(unit), pat_t(unit)) => pat_t(unit);
    let var: (~ann: unit=?, Var.t) => pat_t(unit);
    let tuple: (~ann: unit=?, list(pat_t(unit))) => pat_t(unit);
    let tuple_entries:
      (~ann: unit=?, list(tuple_entry(unit, pat_t(unit)))) => pat_t(unit);
    let label_lit: (~ann: unit=?, string) => pat_t(unit);
    let labeled:
      (~ann: unit=?, ~label_ann: unit=?, string, pat_t(unit)) =>
      tuple_entry(unit, pat_t(unit));
    let labeled':
      (~ann: unit=?, label_t(unit), pat_t(unit)) =>
      tuple_entry(unit, pat_t(unit));
    let parens: (~ann: unit=?, pat_t(unit)) => pat_t(unit);
    let projector:
      (~ann: unit=?, projector_data, pat_t(unit)) => pat_t(unit);
    let ap: (~ann: unit=?, pat_t(unit), pat_t(unit)) => pat_t(unit);
    let asc: (~ann: unit=?, pat_t(unit), typ_t(unit)) => pat_t(unit);
  };
  module Typ: {
    let unknown: (~ann: unit=?, type_provenance(unit)) => typ_t(unit);
    let int: (~ann: unit=?, unit) => typ_t(unit);
    let sint: (~ann: unit=?, unit) => typ_t(unit);
    let float: (~ann: unit=?, unit) => typ_t(unit);
    let bool: (~ann: unit=?, unit) => typ_t(unit);
    let string: (~ann: unit=?, unit) => typ_t(unit);
    let nat: (~ann: unit=?, unit) => typ_t(unit);
    let drv_typ: (~ann: unit=?, DrvSort.t) => typ_t(unit);
    let var: (~ann: unit=?, string) => typ_t(unit);
    let list: (~ann: unit=?, typ_t(unit)) => typ_t(unit);
    let arrow: (~ann: unit=?, typ_t(unit), typ_t(unit)) => typ_t(unit);
    let typ_abs: (~ann: unit=?, tpat_t(unit), typ_t(unit)) => typ_t(unit);
    let typ_param_ap:
      (~ann: unit=?, typ_t(unit), typ_t(unit)) => typ_t(unit);
    let typ_tuple: (~ann: unit=?, list(typ_t(unit))) => typ_t(unit);
    let sum: (~ann: unit=?, ConstructorMap.t(typ_t(unit))) => typ_t(unit);
    let prod: (~ann: unit=?, list(typ_t(unit))) => typ_t(unit);
    let prod_entries:
      (~ann: unit=?, list(tuple_entry(unit, typ_t(unit)))) => typ_t(unit);
    let labeled:
      (~ann: unit=?, ~label_ann: unit=?, string, typ_t(unit)) =>
      tuple_entry(unit, typ_t(unit));
    let labeled':
      (~ann: unit=?, label_t(unit), typ_t(unit)) =>
      tuple_entry(unit, typ_t(unit));
    let type_member: (~ann: unit=?, ~up: int=?, member_root) => typ_t(unit);
    let sig_: (~ann: unit=?, list(sig_t(unit))) => typ_t(unit);
    let prod_projection:
      (~ann: unit=?, typ_t(unit), label_t(unit)) => typ_t(unit);
    let prod_extension:
      (~ann: unit=?, typ_t(unit), typ_t(unit)) => typ_t(unit);
    let label: (~ann: unit=?, string) => typ_t(unit);
    let deferral: (~ann: unit=?, unit) => typ_t(unit);
    let parens: (~ann: unit=?, typ_t(unit)) => typ_t(unit);
    let projector:
      (~ann: unit=?, projector_data, typ_t(unit)) => typ_t(unit);
    let rec_: (~ann: unit=?, tpat_t(unit), typ_t(unit)) => typ_t(unit);
    let poly: (~ann: unit=?, tpat_t(unit), typ_t(unit)) => typ_t(unit);
    let empty_hole: (~ann: unit=?, unit) => typ_t(unit);
  };
  module TPat: {
    let invalid: (~ann: unit=?, string) => tpat_t(unit);
    let empty_hole: (~ann: unit=?, unit) => tpat_t(unit);
    let multi_hole: (~ann: unit=?, list(any_t(unit))) => tpat_t(unit);
    let var: (~ann: unit=?, string) => tpat_t(unit);
    let param:
      (~ann: unit=?, tpat_t(unit), list(tpat_t(unit))) => tpat_t(unit);
    let tuple: (~ann: unit=?, list(tpat_t(unit))) => tpat_t(unit);
    let parens: (~ann: unit=?, tpat_t(unit)) => tpat_t(unit);
  };
  module Rul: {
    let rul_invalid: (~ann: unit=?, string) => rul_t(unit);
    let rul_hole: (~ann: unit=?, list(any_t(unit))) => rul_t(unit);
    let rul_rules:
      (~ann: unit=?, exp_t(unit), list((pat_t(unit), exp_t(unit)))) =>
      rul_t(unit);
  };
  module Mod: {
    let invalid: (~ann: unit=?, string) => mod_t(unit);
    let empty_hole: (~ann: unit=?, unit) => mod_t(unit);
    let multi_hole: (~ann: unit=?, list(any_t(unit))) => mod_t(unit);
    let mod_let: (~ann: unit=?, pat_t(unit), exp_t(unit)) => mod_t(unit);
    let mod_type: (~ann: unit=?, tpat_t(unit), typ_t(unit)) => mod_t(unit);
    let mod_exp: (~ann: unit=?, exp_t(unit)) => mod_t(unit);
    let module_mod:
      (~ann: unit=?, mpat_t(unit), exp_t(unit)) => mod_t(unit);
  };
  module Sig: {
    let invalid: (~ann: unit=?, string) => sig_t(unit);
    let empty_hole: (~ann: unit=?, unit) => sig_t(unit);
    let multi_hole: (~ann: unit=?, list(any_t(unit))) => sig_t(unit);
    let sig_let: (~ann: unit=?, pat_t(unit)) => sig_t(unit);
    let sig_type: (~ann: unit=?, tpat_t(unit), typ_t(unit)) => sig_t(unit);
    let sig_module: (~ann: unit=?, mpat_t(unit)) => sig_t(unit);
  };
  module MPat: {
    let invalid: (~ann: unit=?, string) => mpat_t(unit);
    let empty_hole: (~ann: unit=?, unit) => mpat_t(unit);
    let multi_hole: (~ann: unit=?, list(any_t(unit))) => mpat_t(unit);
    let var: (~ann: unit=?, Var.t) => mpat_t(unit);
    let asc: (~ann: unit=?, mpat_t(unit), typ_t(unit)) => mpat_t(unit);
  };
  module Hyp: {
    let invalid: (~ann: unit=?, string) => hyp_t(unit);
    let empty_hole: (~ann: unit=?, unit) => hyp_t(unit);
    let multi_hole: (~ann: unit=?, list(any_t(unit))) => hyp_t(unit);
    let var: (~ann: unit=?, Var.t) => hyp_t(unit);
  };
  module StepperFilter: {
    let filter: filter(unit) => stepper_filter_kind_t(unit);
    let residue: (int, FilterAction.t) => stepper_filter_kind_t(unit);
  };
  module TypeHole: {
    let invalid: string => type_hole(unit);
    let empty_hole: unit => type_hole(unit);
    let multi_hole: list(any_t(unit)) => type_hole(unit);
  };
  module TypeProvenance: {
    let syn_switch: unit => type_provenance(unit);
    let hole: type_hole(unit) => type_provenance(unit);
    let internal: unit => type_provenance(unit);
  };
};
