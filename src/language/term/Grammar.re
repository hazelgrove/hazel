open Util;

/* Projector metadata for term-level projector wrappers */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type projector_data = {
  kind: ProjectorKind.t,
  model: string,
};

module type DefaultAnnotation = {
  type t;
  let default_value: unit => t;
};

/* The term types of one stage (see Stage): the constructors and payloads
   that stage's terms can hold. */
module Make = (S: Stage.S) => {
  /* From src/ppx_children: `children` generates map_children_* and
     fold_children_*, `map` the maps over the annotation, `make` the smart
     constructors, `convert` the conversion to another stage's terms, and
     `gen` random generators. */
  [@deriving
    (
      show({with_path: false}),
      sexp,
      yojson,
      eq,
      children,
      map,
      make,
      convert,
      gen,
    )
  ]
  [@children.node]
  type any_t('a) =
    | Exp(exp_t('a))
    | Pat(pat_t('a))
    | Typ(typ_t('a))
    | TPat(tpat_t('a))
    | Rul(rul_t('a))
    | Drv([@children.opaque] DrvGrammar.any_t('a))
    | Mod(mod_t('a))
    | Sig(sig_t('a))
    | MPat(mpat_t('a))
    | Label(label_t('a))
    | Any(unit)
  /* A tuple entry's label, or the field named on the right of a dot.
     Declared before the sort terms so their constructors of the same name
     (Label, ExplicitNonlabel, ...) stay the default when the type is unknown. */
  and label_term('a) =
    | Invalid(string)
    | EmptyHole
    | MultiHole(list(any_t('a)))
    | Label(LabelName.t)
    /* `_ = e`: an entry explicitly left unlabeled */
    | ExplicitNonlabel
  [@children.node]
  [@make "Label"]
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
    | DynamicErrorHole(exp_t('a), S.dyn_error)
    /* `_` as an argument: fine among a DeferredAp's arguments, an error
       anywhere else */
    | Deferral
    /* `$e` or `$v`: fine in a stepper filter's pattern, an error anywhere
       else */
    | MetaVar(MetaVar.t)
    | Undefined
    | Atom(S.atom)
    | DrvQuote([@children.opaque] DrvGrammar.any_t('a), DrvSort.t)
    | ListLit(list(exp_t('a)))
    /* The type double-option field of this constructor is required to assign the correct
       statics to constructors after evaluation. In dynamic expressions `Some(None)` means
       that it is a free constructor, while Some(Some(t)) means it has type t. In user expressions
       this field is None.*/
    | Constructor(
        Constructor.t,
        [@children.opaque] S.ctr_ty('a, typ_t('a), exp_t('a)),
      )
    | Fun(
        pat_t('a),
        exp_t('a),
        [@children.container (S.map_fun_ty, S.fold_fun_ty)]
        S.fun_ty('a, typ_t('a), exp_t('a)),
        S.fn_name,
      )
    | TypFun(tpat_t('a), exp_t('a), S.fn_name)
    | Tuple(list(tuple_entry('a, exp_t('a))))
    /* A backtick label used as a value, e.g. an argument to select_labels */
    | LabelLit(LabelName.t)
    | Dot(exp_t('a), label_t('a))
    | LivelitName(LivelitName.t)
    | Var(Var.t)
    | Let(pat_t('a), exp_t('a), exp_t('a))
    | Theorem(pat_t('a), exp_t('a), exp_t('a))
    | ProofObject(exp_t('a))
    | Forall(pat_t('a), exp_t('a))
    | FixF(pat_t('a), exp_t('a), [@children.opaque] S.fix_env(exp_t('a)))
    | TyAlias(tpat_t('a), typ_t('a), exp_t('a))
    | Use(typ_t('a), exp_t('a))
    | Ap(
        Operators.ap_direction,
        exp_t('a),
        [@children.container (S.map_ap_arg, S.fold_ap_arg)]
        S.ap_arg(exp_t('a)),
      )
    | TypAp(
        exp_t('a),
        [@children.container (S.map_ty, S.fold_ty)]
        S.ty('a, typ_t('a), exp_t('a)),
      )
    | DeferredAp(exp_t('a), list(tuple_entry('a, exp_t('a))))
    | If(exp_t('a), exp_t('a), exp_t('a))
    | Seq(exp_t('a), exp_t('a))
    | Test(exp_t('a))
    | HintedTest(exp_t('a), exp_t('a))
    | Filter(stepper_filter_kind_t('a), exp_t('a))
    | Closure([@children.opaque] S.closure_env(exp_t('a)), exp_t('a))
    | Parens(exp_t('a)) // (
    | Projector(projector_data, exp_t('a))
    | Cons(exp_t('a), exp_t('a))
    | ListConcat(exp_t('a), exp_t('a))
    | UnOp(S.op_un, exp_t('a))
    | BinOp(S.op_bin, exp_t('a), exp_t('a))
    | BuiltinFun(S.builtin)
    | Match(exp_t('a), list((pat_t('a), exp_t('a))))
    | TupleExtension(exp_t('a), exp_t('a))
    | Asc(
        exp_t('a),
        [@children.container (S.map_ty, S.fold_ty)]
        S.ty('a, typ_t('a), exp_t('a)),
      )
    | Module(list(mod_t('a)))
    | ModuleExp(mpat_t('a), exp_t('a), exp_t('a))
  [@children.node]
  [@make "Exp"]
  and exp_t('a) = Annotated.t(exp_term('a), 'a)
  and pat_term('a) =
    | Invalid(string)
    | EmptyHole
    | MultiHole(list(any_t('a)))
    | Wild
    | Atom(S.atom)
    | ListLit(list(pat_t('a)))
    | Constructor(
        Constructor.t,
        [@children.opaque] S.ctr_ty('a, typ_t('a), exp_t('a)),
      ) // see comment on constructor expressions
    | Cons(pat_t('a), pat_t('a))
    | Var(Var.t)
    | Tuple(list(tuple_entry('a, pat_t('a))))
    | Label(LabelName.t)
    | Parens(pat_t('a))
    | Projector(projector_data, pat_t('a))
    | Ap(pat_t('a), pat_t('a))
    | Asc(
        pat_t('a),
        [@children.container (S.map_ty, S.fold_ty)]
        S.ty('a, typ_t('a), exp_t('a)),
      )
  [@children.node]
  [@make "Pat"]
  and pat_t('a) = Annotated.t(pat_term('a), 'a)
  and typ_term('a) =
    | Unknown(type_provenance('a))
    | Atom(Atom.cls)
    | DrvQuoteTy(DrvSort.t)
    | Var(TypVar.t)
    | List(typ_t('a))
    | Arrow(typ_t('a), typ_t('a))
    | Sum(
        [@children.container (ConstructorMap.map, ConstructorMap.fold)]
        ConstructorMap.t(typ_t('a)),
      )
    | Prod(list(tuple_entry('a, typ_t('a))))
    /* the type of a backtick label value */
    | Label(LabelName.t)
    | Parens(typ_t('a))
    | Projector(projector_data, typ_t('a))
    | Rec(tpat_t('a), typ_t('a))
    | Poly(tpat_t('a), typ_t('a))
    | ProofOf(exp_t('a))
    | ProdProjection(typ_t('a), label_t('a))
    | ProdExtension(typ_t('a), typ_t('a))
    | Sig(list(sig_t('a)))
  [@children.node]
  [@make "Typ"]
  and typ_t('a) = Annotated.t(typ_term('a), 'a)
  and tpat_term('a) =
    | Invalid(string)
    | EmptyHole
    | MultiHole(list(any_t('a)))
    | Var(TypVar.t)
  [@children.node]
  [@make "TPat"]
  and tpat_t('a) = Annotated.t(tpat_term('a), 'a)
  and rul_term('a) =
    | Invalid(string)
    | MultiHole(list(any_t('a)))
    | Rules(exp_t('a), list((pat_t('a), exp_t('a))))
  [@children.node]
  [@make "Rul"]
  and rul_t('a) = Annotated.t(rul_term('a), 'a)
  and mod_term('a) =
    | Invalid(string)
    | EmptyHole
    | MultiHole(list(any_t('a)))
    | ModLet(pat_t('a), exp_t('a))
    | ModType(tpat_t('a), typ_t('a))
    | ModExp(exp_t('a))
    | ModuleMod(mpat_t('a), exp_t('a))
  [@children.node]
  [@make "Mod"]
  and mod_t('a) = Annotated.t(mod_term('a), 'a)
  and sig_term('a) =
    | Invalid(string)
    | EmptyHole
    | MultiHole(list(any_t('a)))
    | SigLet(pat_t('a))
    | SigType(tpat_t('a), typ_t('a))
  [@children.node]
  [@make "Sig"]
  and sig_t('a) = Annotated.t(sig_term('a), 'a)
  and mpat_term('a) =
    | Invalid(string)
    | EmptyHole
    | MultiHole(list(any_t('a)))
    | Var(Var.t)
    | Asc(mpat_t('a), typ_t('a))
  [@children.node]
  [@make "MPat"]
  and mpat_t('a) = Annotated.t(mpat_term('a), 'a)
  and stepper_filter_kind_t('a) =
    | Filter(filter('a))
    | Residue(int, S.residue_action)
  and type_hole('a) =
    | Invalid(string)
    | EmptyHole
    | MultiHole(list(any_t('a)))
  and type_provenance('a) =
    | SynSwitch
    | Hole(type_hole('a))
    | Internal
  and filter('a) = {
    pat: exp_t('a),
    act: FilterAction.t,
  };

  /* A computed type written out as this stage's type, the expressions its
     proof types hold written by [exp] */
  let rec typ_of_ty =
          (~exp: 'e => exp_t('a), ty: TyBase.t('a, 'e)): typ_t('a) => {
    let go = typ_of_ty(~exp);
    let tpat_of_binder = (b: TyBase.binder('a)): tpat_t('a) => {
      term:
        switch (b.term) {
        | Some(x) => Var(x)
        | None => EmptyHole
        },
      annotation: b.annotation,
    };
    let term: typ_term('a) =
      switch (ty.term) {
      | Unknown(SynSwitch) => Unknown(SynSwitch)
      | Unknown(Internal) => Unknown(Internal)
      | Unknown(Hole(EmptyHole)) => Unknown(Hole(EmptyHole))
      | Unknown(Hole(Invalid(s))) => Unknown(Hole(Invalid(s)))
      | Unknown(Hole(MultiHole)) => Unknown(Hole(MultiHole([])))
      | Atom(cls) => Atom(cls)
      | DrvQuoteTy(sort) => DrvQuoteTy(sort)
      | Var(x) => Var(x)
      | List(t) => List(go(t))
      | Arrow(t1, t2) => Arrow(go(t1), go(t2))
      | Sum(m) => Sum(ConstructorMap.map(go, m))
      | Prod(entries) =>
        Prod(
          List.map(
            ~f=
              (entry: TyBase.entry('a, 'e)): tuple_entry('a, typ_t('a)) =>
                switch (entry) {
                | Unlabeled(t) => Unlabeled(go(t))
                | Labeled(eq, l, t) =>
                  Labeled(
                    eq,
                    {
                      term:
                        switch (l.term) {
                        | Some(name) => Label(name)
                        | None => EmptyHole
                        },
                      annotation: l.annotation,
                    },
                    go(t),
                  )
                },
            entries,
          ),
        )
      | Label(name) => Label(name)
      | Rec(b, t) => Rec(tpat_of_binder(b), go(t))
      | Poly(b, t) => Poly(tpat_of_binder(b), go(t))
      | ProofOf(e) => ProofOf(exp(e))
      };
    {
      term,
      annotation: ty.annotation,
    };
  };

  /* Smart constructors for terms annotated with DefaultAnnotation.t: the
     generated ones (one per constructor, from `make`), plus shorthands for
     literals, atom types and tuple entries. */
  /* Whether an expression is `_`: a deferral among a DeferredAp's
     arguments, a stray one anywhere else */
  let is_deferral = (e: exp_t(_)): bool =>
    switch (e.term) {
    | Deferral => true
    | _ => false
    };

  module Factory =
         (
           DefaultAnnotation: DefaultAnnotation,
           /* The stage's literals */
           L: {
             let bool: bool => S.atom;
             let int: Bigint.t => S.atom;
             let float: float => S.atom;
             let string: string => S.atom;
           },
         ) => {
    type exp = exp_t(DefaultAnnotation.t);
    type pat = pat_t(DefaultAnnotation.t);
    type typ = typ_t(DefaultAnnotation.t);
    type tpat = tpat_t(DefaultAnnotation.t);
    type typ_provenance = type_provenance(DefaultAnnotation.t);
    type mod_ = mod_t(DefaultAnnotation.t);

    module C =
      Constructors({
        type t = DefaultAnnotation.t;
        let default = DefaultAnnotation.default_value;
      });

    let default_annotation = ann =>
      Option.value(~default=DefaultAnnotation.default_value(), ann);

    module TupleEntries = {
      /* An entry labeled with a name; ~ann is the `=` tile's */
      let labeled =
          (~ann=?, ~label_ann=?, name, v)
          : tuple_entry(DefaultAnnotation.t, 'v) =>
        Labeled(
          default_annotation(ann),
          C.Label.label(~ann=?label_ann, name),
          v,
        );
      /* An entry with any label */
      let labeled' = (~ann=?, l, v): tuple_entry(DefaultAnnotation.t, 'v) =>
        Labeled(default_annotation(ann), l, v);
    };

    module DrvGrammar = {
      let placeholder = (~ann=?, ()): DrvGrammar.any_t(DefaultAnnotation.t) =>
        DrvGrammar.Exp({
          term: DrvGrammar.Hole(Invalid("place_holder")),
          annotation: default_annotation(ann),
        });
    };
    module Label = C.Label;
    module Exp = {
      type t = exp_t(DefaultAnnotation.t);
      include C.Exp;
      let bool = (~ann=?, b) => atom(~ann?, L.bool(b));
      let big_int = (~ann=?, i) => atom(~ann?, L.int(i));
      let int = (~ann=?, i) => big_int(~ann?, Bigint.of_int(i));
      let float = (~ann=?, f) => atom(~ann?, L.float(f));
      let string = (~ann=?, s) => atom(~ann?, L.string(s));
      let tuple_entries = tuple;
      /* an unlabeled tuple */
      let tuple = (~ann=?, es) =>
        tuple_entries(~ann?, List.map(~f=e => Unlabeled(e), es));
      /* an application to unlabeled arguments, some of them deferred */
      let deferred_ap = (~ann=?, e, args) =>
        deferred_ap(~ann?, e, List.map(~f=e => Unlabeled(e), args));
      include TupleEntries;
    };
    module Pat = {
      include C.Pat;
      let bool = (~ann=?, b) => atom(~ann?, L.bool(b));
      let big_int = (~ann=?, i) => atom(~ann?, L.int(i));
      let int = (~ann=?, i) => big_int(~ann?, Bigint.of_int(i));
      let float = (~ann=?, f) => atom(~ann?, L.float(f));
      let string = (~ann=?, s) => atom(~ann?, L.string(s));
      let tuple_entries = tuple;
      /* an unlabeled tuple */
      let tuple = (~ann=?, ps) =>
        tuple_entries(~ann?, List.map(~f=p => Unlabeled(p), ps));
      include TupleEntries;
    };
    module Typ = {
      include C.Typ;
      let int = (~ann=?, ()) => atom(~ann?, Int);
      let sint = (~ann=?, ()) => atom(~ann?, SInt);
      let float = (~ann=?, ()) => atom(~ann?, Float);
      let bool = (~ann=?, ()) => atom(~ann?, Bool);
      let string = (~ann=?, ()) => atom(~ann?, String);
      let nat = (~ann=?, ()) => atom(~ann?, Nat);
      let empty_hole = (~ann=?, ()) => unknown(~ann?, Hole(EmptyHole));
      let prod_entries = prod;
      /* an unlabeled product */
      let prod = (~ann=?, ts) =>
        prod_entries(~ann?, List.map(~f=t => Unlabeled(t), ts));
      include TupleEntries;
    };
    module TPat = C.TPat;
    module Rul = C.Rul;
    module Mod = C.Mod;
    module Sig = C.Sig;
    module MPat = C.MPat;

    module StepperFilter = {
      let filter = (f): stepper_filter_kind_t(DefaultAnnotation.t) =>
        Filter(f);
      let residue = (i, act): stepper_filter_kind_t(DefaultAnnotation.t) =>
        Residue(i, act);
    };

    module TypeHole = {
      let invalid = (s): type_hole(DefaultAnnotation.t) => Invalid(s);
      let empty_hole = (): type_hole(DefaultAnnotation.t) => EmptyHole;
      let multi_hole = (l): type_hole(DefaultAnnotation.t) => MultiHole(l);
    };

    module TypeProvenance = {
      let syn_switch = (): type_provenance(DefaultAnnotation.t) => SynSwitch;
      let hole = (h): type_provenance(DefaultAnnotation.t) => Hole(h);
      let internal = (): type_provenance(DefaultAnnotation.t) => Internal;
    };
  };
};

/* One stage for every term, as before the term types were staged */
module Internal = Make(Stage.Internal);
include Internal;

/* What a user writes (Stage.Syntax) */
module Syntax = Make(Stage.Syntax);

/* Internal's smart constructors, with its SInt and Nat literals too */
module Factory = (DefaultAnnotation: DefaultAnnotation) => {
  module F =
    Internal.Factory(
      DefaultAnnotation,
      {
        let bool = (b): Atom.t => Bool(b);
        let int = (i): Atom.t => Int(i);
        let float = (f): Atom.t => Float(f);
        let string = (s): Atom.t => String(s);
      },
    );
  include (
            F:
               (module type of F) with
                module Exp := F.Exp and module Pat := F.Pat
          );
  module Exp = {
    include F.Exp;
    let sint = (~ann=?, i) => atom(~ann?, SInt(i));
    let nat = (~ann=?, i) => atom(~ann?, Nat(i));
  };
  module Pat = {
    include F.Pat;
    let sint = (~ann=?, i) => atom(~ann?, SInt(i));
    let nat = (~ann=?, i) => atom(~ann?, Nat(i));
  };
};

/* Smart constructors for written terms */
module SyntaxFactory = (DefaultAnnotation: DefaultAnnotation) => {
  module F =
    Syntax.Factory(
      DefaultAnnotation,
      {
        let bool = (b): Atom.Syntax.t => Bool(b);
        let int = (i): Atom.Syntax.t => Int(i);
        let float = (f): Atom.Syntax.t => Float(f);
        let string = (s): Atom.Syntax.t => String(s);
      },
    );
  include (F:  (module type of F) with module Exp := F.Exp);
  module Exp = {
    include F.Exp;
    /* An application's argument as written. As an argument, `_` is a
       deferral, so a stray one is held in parentheses, where it is not.
       The parentheses are not written, so they share the `_`'s tag: what
       statics reports of them is shown at the `_`. */
    let arg = (e: F.exp): ApArg.t(F.exp) => {
      let is_deferral = Syntax.is_deferral;
      switch (ApArg.of_exp(~is_deferral, e)) {
      | Some(arg) => arg
      | None =>
        Option.value_exn(
          ApArg.of_exp(~is_deferral, parens(~ann=e.annotation, e)),
          ~message="a parenthesized term is not a deferral",
        )
      };
    };
    let ap = (~ann=?, dir, f, e) => F.Exp.ap(~ann?, dir, f, arg(e));
  };
};

module UnitGrammar =
  Factory({
    type t = unit;
    let default_value = () => ();
  });
