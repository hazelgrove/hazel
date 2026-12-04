open Util;

let continue = x => x;
/*
   This megafile contains the definitions of the expression data types in
   Hazel. They are all in one file because they are mutually recursive, and
   OCaml doesn't let us have mutually recursive files. Any definition that
   is not mutually recursive across the whole data structure should be
   defined in Any.re, Exp.re, Typ.re, Pat.re, TPat.re, etc...

   Each module has:

   - A type definition for the term

   - A map_term function that allows you to apply a function to every term in
     the data structure with the following type:

     map_term:
     (
       ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
       ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
       ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
       ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
       ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
       ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
       t
     ) =>
     t;

     Each argument to `map_term` specifies what should happen at each node in the
     data structure. Each function takes two arguments: a `continue` function that
     allows the map to continue on all the children nodes, and the current node
     itself. If you don't explicitly call the `continue` function, the map will
     not traverse the children nodes. If you don't provide a function for a
     specific kind of node, the map will simply continue at that node without
     any additional action.

   - A fast_equal function that compares two terms for equality, it performs
     structural equality except for the case of closures, where it just compares
     the id of the closure.
 */

/* Projector metadata for term-level projector wrappers */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type projector_data = {
  kind: ProjectorKind.t,
  model: string,
};

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type deferral_position_t =
  | InAp
  | OutsideAp;

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type any_t =
  | Exp(exp_t)
  | Pat(pat_t)
  | Typ(typ_t)
  | TPat(tpat_t)
  | Rul(rul_t)
  | Drv(DrvGrammar.any_t(IdTag.t))
  | Mod(mod_t)
  | Sig(sig_t)
  | MPat(mpat_t)
  | Any(unit)
and exp_term =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t))
  | DynamicErrorHole(exp_t, InvalidOperationError.t)
  | Deferral(deferral_position_t)
  | Undefined
  | Atom(Atom.t)
  | DrvQuote(DrvGrammar.any_t(IdTag.t), DrvSort.t)
  | ListLit(list(exp_t))
  /* The type double-option field of this constructor is required to assign the correct
     statics to constructors after evaluation. In dynamic expressions `Some(None)` means
     that it is a free constructor, while Some(Some(t)) means it has type t. In user expressions
     this field is None.*/
  | Constructor(string, option(option(typ_t)))
  | Fun(pat_t, exp_t, option(typ_t), option(Var.t)) // typ_t field is only used to display types in results
  | TypFun(tpat_t, exp_t, option(Var.t))
  | Tuple(list(exp_t))
  | Label(string)
  | ExplicitNonlabel
  | TupLabel(exp_t, exp_t)
  | Dot(exp_t, exp_t)
  | LivelitName(string)
  | Var(Var.t)
  | Let(pat_t, exp_t, exp_t)
  | Theorem(pat_t, exp_t, exp_t)
  | ProofObject(exp_t)
  | Forall(pat_t, exp_t)
  | FixF(pat_t, exp_t, option(Environment.t(exp_t)))
  | TyAlias(tpat_t, typ_t, exp_t)
  | Use(typ_t, exp_t)
  | Ap(Operators.ap_direction, exp_t, exp_t)
  | TypAp(exp_t, typ_t)
  | DeferredAp(exp_t, list(exp_t))
  | If(exp_t, exp_t, exp_t)
  | Seq(exp_t, exp_t)
  | Test(exp_t)
  | HintedTest(exp_t, exp_t)
  | Filter(stepper_filter_kind_t, exp_t)
  | Closure([@show.opaque] Environment.t(exp_t), exp_t)
  | Parens(exp_t) // (
  | Projector(projector_data, exp_t)
  | Cons(exp_t, exp_t)
  | ListConcat(exp_t, exp_t)
  | UnOp(Operators.op_un, exp_t)
  | BinOp(Operators.op_bin, exp_t, exp_t)
  | BuiltinFun(string)
  | Match(exp_t, list((pat_t, exp_t)))
  | TupleExtension(exp_t, exp_t)
  | Asc(exp_t, typ_t)
  | Module(list(mod_t))
  | ModuleExp(mpat_t, exp_t, exp_t)
and exp_t = Annotated.t(exp_term, IdTag.t)
and pat_term =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t))
  | Wild
  | ExplicitNonlabel
  | Atom(Atom.t)
  | ListLit(list(pat_t))
  | Constructor(string, option(option(typ_t))) // see comment on constructor expressions
  | Cons(pat_t, pat_t)
  | Var(Var.t)
  | Tuple(list(pat_t))
  | Label(string)
  | TupLabel(pat_t, pat_t)
  | Parens(pat_t)
  | Projector(projector_data, pat_t)
  | Ap(pat_t, pat_t)
  | Asc(pat_t, typ_t)
and pat_t = Annotated.t(pat_term, IdTag.t)
and typ_term =
  | Unknown(type_provenance)
  | Atom(Atom.cls)
  | DrvQuoteTy(DrvSort.t)
  | Var(string)
  | List(typ_t)
  | Arrow(typ_t, typ_t)
  | Sum(ConstructorMap.t(typ_t))
  | Prod(list(typ_t))
  | ExplicitNonlabel
  | Label(string)
  | TupLabel(typ_t, typ_t)
  | Parens(typ_t)
  | Projector(projector_data, typ_t)
  | Rec(tpat_t, typ_t)
  | Poly(tpat_t, typ_t)
  | ProofOf(exp_t)
  | ProdProjection(typ_t, typ_t)
  | ProdExtension(typ_t, typ_t)
  | Sig(list(sig_t))
and typ_t = Annotated.t(typ_term, IdTag.t)
and tpat_term =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t))
  | Var(string)
and tpat_t = Annotated.t(tpat_term, IdTag.t)
and rul_term =
  | Invalid(string)
  | MultiHole(list(any_t))
  | Rules(exp_t, list((pat_t, exp_t)))
and rul_t = Annotated.t(rul_term, IdTag.t)
and mod_term =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t))
  | ModLet(pat_t, exp_t)
  | ModType(tpat_t, typ_t)
  | ModExp(exp_t)
  | ModuleMod(mpat_t, exp_t)
and mod_t = Annotated.t(mod_term, IdTag.t)
and sig_term =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t))
  | SigLet(pat_t)
  | SigType(tpat_t, typ_t)
and sig_t = Annotated.t(sig_term, IdTag.t)
and mpat_term =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t))
  | Var(Var.t)
  | Asc(mpat_t, typ_t)
and mpat_t = Annotated.t(mpat_term, IdTag.t)
and stepper_filter_kind_t =
  | Filter(filter)
  | Residue(int, FilterAction.t)
and type_hole =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t))
and type_provenance =
  | SynSwitch
  | Hole(type_hole)
  | Internal
and filter = {
  pat: exp_t,
  act: FilterAction.t,
};

let rec map_exp_annotation: (IdTag.t => IdTag.t, exp_t) => exp_t =
  (f, e) => (
    {
      let (term, annotation) = (e.term, e.annotation);
      let new_annotation = f(annotation);
      let term: exp_term =
        switch (term) {
        | Invalid(s) => Invalid(s)
        | EmptyHole => EmptyHole
        | MultiHole(l) =>
          MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
        | DynamicErrorHole(e, err) =>
          DynamicErrorHole(map_exp_annotation(f, e), err)
        | Deferral(pos) => Deferral(pos)
        | Undefined => Undefined
        | Atom(c) => Atom(c)
        | DrvQuote(d, s) => DrvQuote(DrvGrammar.map_any_annotation(f, d), s)
        | LivelitName(s) => LivelitName(s)
        | ListLit(l) =>
          ListLit(List.map(~f=x => map_exp_annotation(f, x), l))
        | Constructor(s, t) =>
          Constructor(
            s,
            Option.map(~f=Option.map(~f=map_typ_annotation(f)), t),
          )
        | Fun(p, e, t, v) =>
          Fun(
            map_pat_annotation(f, p),
            map_exp_annotation(f, e),
            Option.map(~f=x => map_typ_annotation(f, x), t),
            Option.map(~f=x => x, v),
          )
        | TypFun(p, e, v) =>
          TypFun(map_tpat_annotation(f, p), map_exp_annotation(f, e), v)
        | Tuple(l) => Tuple(List.map(~f=x => map_exp_annotation(f, x), l))
        | Label(l) => Label(l)
        | ExplicitNonlabel => ExplicitNonlabel
        | TupLabel(l, e) =>
          TupLabel(map_exp_annotation(f, l), map_exp_annotation(f, e))
        | Dot(e1, e2) =>
          Dot(map_exp_annotation(f, e1), map_exp_annotation(f, e2))
        | Var(v) => Var(v)
        | Let(p, e1, e2) =>
          Let(
            map_pat_annotation(f, p),
            map_exp_annotation(f, e1),
            map_exp_annotation(f, e2),
          )
        | Theorem(p, e1, e2) =>
          Theorem(
            map_pat_annotation(f, p),
            map_exp_annotation(f, e1),
            map_exp_annotation(f, e2),
          )
        | ProofObject(t) => ProofObject(map_exp_annotation(f, t))
        | Forall(p, e) =>
          Forall(map_pat_annotation(f, p), map_exp_annotation(f, e))
        | FixF(p, e, _) =>
          FixF(map_pat_annotation(f, p), map_exp_annotation(f, e), None)
        | TyAlias(p, t, e) =>
          TyAlias(
            map_tpat_annotation(f, p),
            map_typ_annotation(f, t),
            map_exp_annotation(f, e),
          )
        | Use(t, e) =>
          Use(map_typ_annotation(f, t), map_exp_annotation(f, e))
        | Ap(d, e1, e2) =>
          Ap(d, map_exp_annotation(f, e1), map_exp_annotation(f, e2))
        | TypAp(e, t) =>
          TypAp(map_exp_annotation(f, e), map_typ_annotation(f, t))
        | DeferredAp(e, l) =>
          DeferredAp(
            map_exp_annotation(f, e),
            List.map(~f=x => map_exp_annotation(f, x), l),
          )
        | If(e1, e2, e3) =>
          If(
            map_exp_annotation(f, e1),
            map_exp_annotation(f, e2),
            map_exp_annotation(f, e3),
          )
        | Seq(e1, e2) =>
          Seq(map_exp_annotation(f, e1), map_exp_annotation(f, e2))
        | Test(e) => Test(map_exp_annotation(f, e))
        | HintedTest(e1, h) =>
          HintedTest(map_exp_annotation(f, e1), map_exp_annotation(f, h))
        | Filter(k, e) =>
          Filter(
            map_stepper_filter_kind_annotation(f, k),
            map_exp_annotation(f, e),
          )
        | Closure(env, e) =>
          Closure(
            Environment.map(map_exp_annotation(f), env),
            map_exp_annotation(f, e),
          )
        | Parens(e) => Parens(map_exp_annotation(f, e))
        | Projector(data, e) => Projector(data, map_exp_annotation(f, e))
        | Cons(e1, e2) =>
          Cons(map_exp_annotation(f, e1), map_exp_annotation(f, e2))
        | ListConcat(e1, e2) =>
          ListConcat(map_exp_annotation(f, e1), map_exp_annotation(f, e2))
        | UnOp(op, e) => UnOp(op, map_exp_annotation(f, e))
        | BinOp(op, e1, e2) =>
          BinOp(op, map_exp_annotation(f, e1), map_exp_annotation(f, e2))
        | BuiltinFun(s) => BuiltinFun(s)
        | Match(e, l) =>
          Match(
            map_exp_annotation(f, e),
            List.map(
              ~f=
                ((p, e)) =>
                  (map_pat_annotation(f, p), map_exp_annotation(f, e)),
              l,
            ),
          )
        | TupleExtension(e1, e2) =>
          TupleExtension(
            map_exp_annotation(f, e1),
            map_exp_annotation(f, e2),
          )
        | Asc(e, t) =>
          Asc(map_exp_annotation(f, e), map_typ_annotation(f, t))
        | Module(items) =>
          Module(List.map(~f=map_mod_annotation(f), items))
        | ModuleExp(mp, def, body) =>
          ModuleExp(
            map_mpat_annotation(f, mp),
            map_exp_annotation(f, def),
            map_exp_annotation(f, body),
          )
        };
      {
        term,
        annotation: new_annotation,
      };
    }: exp_t
  )

and map_any_annotation: (IdTag.t => IdTag.t, any_t) => any_t =
  (f, e) => {
    switch (e) {
    | Exp(e) => Exp(map_exp_annotation(f, e))
    | Pat(p) => Pat(map_pat_annotation(f, p))
    | Typ(t) => Typ(map_typ_annotation(f, t))
    | TPat(tp) => TPat(map_tpat_annotation(f, tp))
    | Rul(r) => Rul(map_rul_annotation(f, r))
    | Drv(d) => Drv(DrvGrammar.map_any_annotation(f, d))
    | Mod(m) => Mod(map_mod_annotation(f, m))
    | Sig(s) => Sig(map_sig_annotation(f, s))
    | MPat(mp) => MPat(map_mpat_annotation(f, mp))
    | Any(_) => Any()
    };
  }
and map_pat_annotation: (IdTag.t => IdTag.t, pat_t) => pat_t =
  (f, e) => {
    let (term, annotation) = (e.term, e.annotation);
    let new_annotation = f(annotation);
    {
      term:
        switch (term) {
        | Invalid(s) => Invalid(s)
        | EmptyHole => EmptyHole
        | MultiHole(l) =>
          MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
        | Wild => Wild
        | Atom(c) => Atom(c)
        | ListLit(l) =>
          ListLit(List.map(~f=x => map_pat_annotation(f, x), l))
        | Constructor(s, t) =>
          Constructor(
            s,
            Option.map(~f=Option.map(~f=map_typ_annotation(f)), t),
          )
        | Cons(p1, p2) =>
          Cons(map_pat_annotation(f, p1), map_pat_annotation(f, p2))
        | Var(v) => Var(v)
        | Tuple(l) => Tuple(List.map(~f=x => map_pat_annotation(f, x), l))
        | ExplicitNonlabel => ExplicitNonlabel
        | Label(l) => Label(l)
        | TupLabel(p1, p2) =>
          TupLabel(map_pat_annotation(f, p1), map_pat_annotation(f, p2))
        | Parens(p) => Parens(map_pat_annotation(f, p))
        | Projector(data, p) => Projector(data, map_pat_annotation(f, p))
        | Ap(p1, p2) =>
          Ap(map_pat_annotation(f, p1), map_pat_annotation(f, p2))
        | Asc(p, t) =>
          Asc(map_pat_annotation(f, p), map_typ_annotation(f, t))
        },
      annotation: new_annotation,
    };
  }
and map_typ_annotation: (IdTag.t => IdTag.t, typ_t) => typ_t =
  (f, e) => {
    let (term, annotation) = (e.term, e.annotation);
    let new_annotation = f(annotation);
    {
      term:
        switch (term) {
        | Unknown(p) => Unknown(map_type_provenance_annotation(f, p))
        | Atom(c) => Atom(c)
        | DrvQuoteTy(s) => DrvQuoteTy(s)
        | Var(s) => Var(s)
        | List(t) => List(map_typ_annotation(f, t))
        | Arrow(t1, t2) =>
          Arrow(map_typ_annotation(f, t1), map_typ_annotation(f, t2))
        | Parens(t) => Parens(map_typ_annotation(f, t))
        | Projector(data, t) => Projector(data, map_typ_annotation(f, t))
        | Rec(tp, t) =>
          Rec(map_tpat_annotation(f, tp), map_typ_annotation(f, t))
        | Poly(tp, t) =>
          Poly(map_tpat_annotation(f, tp), map_typ_annotation(f, t))
        | ProofOf(e) => ProofOf(map_exp_annotation(f, e))
        | Prod(l) => Prod(List.map(~f=x => map_typ_annotation(f, x), l))
        | Label(l) => Label(l)
        | ExplicitNonlabel => ExplicitNonlabel
        | TupLabel(t1, t2) =>
          TupLabel(map_typ_annotation(f, t1), map_typ_annotation(f, t2))
        | Sum(m) =>
          Sum(ConstructorMap.map_preserving(map_typ_annotation(f), m))
        | ProdProjection(t1, t2) =>
          ProdProjection(
            map_typ_annotation(f, t1),
            map_typ_annotation(f, t2),
          )
        | ProdExtension(t1, t2) =>
          ProdExtension(
            map_typ_annotation(f, t1),
            map_typ_annotation(f, t2),
          )
        | Sig(items) => Sig(List.map(~f=map_sig_annotation(f), items))
        },
      annotation: new_annotation,
    };
  }
and map_tpat_annotation: (IdTag.t => IdTag.t, tpat_t) => tpat_t =
  (f, e) => {
    let (term, annotation) = (e.term, e.annotation);
    let new_annotation = f(annotation);
    {
      term:
        switch (term) {
        | Invalid(s) => Invalid(s)
        | EmptyHole => EmptyHole
        | MultiHole(l) =>
          MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
        | Var(s) => Var(s)
        },
      annotation: new_annotation,
    };
  }
and map_rul_annotation: (IdTag.t => IdTag.t, rul_t) => rul_t =
  (f, e) => {
    let (term, annotation) = (e.term, e.annotation);
    let new_annotation = f(annotation);
    {
      term:
        switch (term) {
        | Invalid(s) => Invalid(s)
        | MultiHole(l) =>
          MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
        | Rules(e, l) =>
          Rules(
            map_exp_annotation(f, e),
            List.map(
              ~f=
                ((p, e)) =>
                  (map_pat_annotation(f, p), map_exp_annotation(f, e)),
              l,
            ),
          )
        },
      annotation: new_annotation,
    };
  }
and map_mod_annotation: (IdTag.t => IdTag.t, mod_t) => mod_t =
  (f, e) => {
    let (term, annotation) = (e.term, e.annotation);
    let new_annotation = f(annotation);
    {
      term:
        switch (term) {
        | Invalid(s) => Invalid(s)
        | EmptyHole => EmptyHole
        | MultiHole(l) =>
          MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
        | ModLet(p, e) =>
          ModLet(map_pat_annotation(f, p), map_exp_annotation(f, e))
        | ModType(tp, t) =>
          ModType(map_tpat_annotation(f, tp), map_typ_annotation(f, t))
        | ModExp(e) => ModExp(map_exp_annotation(f, e))
        | ModuleMod(mp, e) =>
          ModuleMod(map_mpat_annotation(f, mp), map_exp_annotation(f, e))
        },
      annotation: new_annotation,
    };
  }
and map_sig_annotation: (IdTag.t => IdTag.t, sig_t) => sig_t =
  (f, e) => {
    let (term, annotation) = (e.term, e.annotation);
    let new_annotation = f(annotation);
    {
      term:
        switch (term) {
        | Invalid(s) => Invalid(s)
        | EmptyHole => EmptyHole
        | MultiHole(l) =>
          MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
        | SigLet(p) => SigLet(map_pat_annotation(f, p))
        | SigType(tp, t) =>
          SigType(map_tpat_annotation(f, tp), map_typ_annotation(f, t))
        },
      annotation: new_annotation,
    };
  }
and map_mpat_annotation: (IdTag.t => IdTag.t, mpat_t) => mpat_t =
  (f, e) => {
    let (term, annotation) = (e.term, e.annotation);
    let new_annotation = f(annotation);
    {
      term:
        switch (term) {
        | Invalid(s) => Invalid(s)
        | EmptyHole => EmptyHole
        | MultiHole(l) =>
          MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
        | Var(v) => Var(v)
        | Asc(mp, t) =>
          Asc(map_mpat_annotation(f, mp), map_typ_annotation(f, t))
        },
      annotation: new_annotation,
    };
  }
and map_stepper_filter_kind_annotation:
  (IdTag.t => IdTag.t, stepper_filter_kind_t) => stepper_filter_kind_t =
  (f, e) => {
    switch (e) {
    | Filter(filter) =>
      Filter({
        pat: map_exp_annotation(f, filter.pat),
        act: filter.act,
      })
    | Residue(i, act) => Residue(i, act)
    };
  }

and map_type_provenance_annotation:
  (IdTag.t => IdTag.t, type_provenance) => type_provenance =
  (f, e) => {
    switch (e) {
    | SynSwitch => SynSwitch
    | Hole(h) => Hole(map_type_hole_annotation(f, h))
    | Internal => Internal
    };
  }
and map_type_hole_annotation: (IdTag.t => IdTag.t, type_hole) => type_hole =
  (f, e) => {
    switch (e) {
    | Invalid(s) => Invalid(s)
    | EmptyHole => EmptyHole
    | MultiHole(l) =>
      MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
    };
  };

module rec Any: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = any_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = any_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_any=continue,
        x: any_t,
      ) => {
    let rec_call = (y: any_t): any_t =>
      switch (y) {
      | Exp(x) =>
        Exp(
          Exp.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_any,
            x,
          ),
        )
      | Pat(x) =>
        Pat(
          Pat.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_any,
            x,
          ),
        )
      | Typ(x) =>
        Typ(
          Typ.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_any,
            x,
          ),
        )
      | TPat(x) =>
        TPat(
          TPat.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_any,
            x,
          ),
        )
      | Rul(x) =>
        Rul(
          Rul.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_any,
            x,
          ),
        )
      /* Drv terms have their own traversal machinery in DrvTermBase; the
         generic Any.map_term doesn't descend into them. */
      | Drv(x) => Drv(x)
      | Mod(x) =>
        Mod(
          Mod.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_any,
            x,
          ),
        )
      | Sig(x) =>
        Sig(
          Sig.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_any,
            x,
          ),
        )
      | MPat(x) =>
        MPat(
          MPat.map_term(
            ~f_exp,
            ~f_pat,
            ~f_typ,
            ~f_tpat,
            ~f_rul,
            ~f_mod,
            ~f_sig,
            ~f_mpat,
            ~f_any,
            x,
          ),
        )
      | Any () => Any()
      };
    x |> f_any(rec_call);
  };
}
and Exp: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = exp_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = exp_t;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type deferral_position = deferral_position_t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = exp_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = exp_t;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type deferral_position = deferral_position_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_any=continue,
        x,
      ) => {
    let exp_map_term =
      Exp.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let pat_map_term =
      Pat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let typ_map_term =
      Typ.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let tpat_map_term =
      TPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let mpat_map_term =
      MPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let flt_map_term =
      StepperFilterKind.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_any,
      );
    let rec_call = ({term, _} as exp: t) => {
      ...exp,
      term:
        switch (term) {
        | EmptyHole
        | Invalid(_)
        | Atom(_)
        | DrvQuote(_)
        | Constructor(_)
        | Label(_)
        | ExplicitNonlabel
        | Deferral(_)
        | Var(_)
        | LivelitName(_)
        | Undefined => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        | DynamicErrorHole(e, err) => DynamicErrorHole(exp_map_term(e), err)
        | ListLit(ts) => ListLit(List.map(~f=exp_map_term, ts))
        | Fun(p, e, t, f) =>
          Fun(
            pat_map_term(p),
            exp_map_term(e),
            Option.map(~f=typ_map_term, t),
            f,
          )
        | TypFun(tp, e, f) => TypFun(tpat_map_term(tp), exp_map_term(e), f)
        | TupLabel(label, e) =>
          TupLabel(exp_map_term(label), exp_map_term(e))
        | Tuple(xs) => Tuple(List.map(~f=exp_map_term, xs))
        | TupleExtension(e1, e2) =>
          TupleExtension(exp_map_term(e1), exp_map_term(e2))
        | Dot(e1, e2) => Dot(exp_map_term(e1), exp_map_term(e2))
        | Let(p, e1, e2) =>
          Let(pat_map_term(p), exp_map_term(e1), exp_map_term(e2))
        | Theorem(p, e1, e2) =>
          Theorem(pat_map_term(p), exp_map_term(e1), exp_map_term(e2))
        | ProofObject(t) => ProofObject(exp_map_term(t))
        | Forall(p, e) => Forall(pat_map_term(p), exp_map_term(e))
        | FixF(p, e, env) => FixF(pat_map_term(p), exp_map_term(e), env)
        | TyAlias(tp, t, e) =>
          TyAlias(tpat_map_term(tp), typ_map_term(t), exp_map_term(e))
        | Use(t, e) => Use(typ_map_term(t), exp_map_term(e))
        | Ap(op, e1, e2) => Ap(op, exp_map_term(e1), exp_map_term(e2))
        | TypAp(e, t) => TypAp(exp_map_term(e), typ_map_term(t))
        | DeferredAp(e, es) =>
          DeferredAp(exp_map_term(e), List.map(~f=exp_map_term, es))
        | If(e1, e2, e3) =>
          If(exp_map_term(e1), exp_map_term(e2), exp_map_term(e3))
        | Seq(e1, e2) => Seq(exp_map_term(e1), exp_map_term(e2))
        | Test(e) => Test(exp_map_term(e))
        | HintedTest(e, h) => HintedTest(exp_map_term(e), exp_map_term(h))
        | Filter(f, e) => Filter(flt_map_term(f), exp_map_term(e))
        | Closure(env, e) => Closure(env, exp_map_term(e))
        | Parens(e) => Parens(exp_map_term(e))
        | Projector(data, e) => Projector(data, exp_map_term(e))
        | Cons(e1, e2) => Cons(exp_map_term(e1), exp_map_term(e2))
        | ListConcat(e1, e2) =>
          ListConcat(exp_map_term(e1), exp_map_term(e2))
        | UnOp(op, e) => UnOp(op, exp_map_term(e))
        | BinOp(op, e1, e2) =>
          BinOp(op, exp_map_term(e1), exp_map_term(e2))
        | BuiltinFun(str) => BuiltinFun(str)
        | Match(e, rls) =>
          Match(
            exp_map_term(e),
            List.map(
              ~f=((p, e)) => (pat_map_term(p), exp_map_term(e)),
              rls,
            ),
          )
        | Asc(e, t) => Asc(exp_map_term(e), typ_map_term(t))
        | Module(items) =>
          Module(
            List.map(
              ~f=
                Mod.map_term(
                  ~f_exp,
                  ~f_pat,
                  ~f_typ,
                  ~f_tpat,
                  ~f_rul,
                  ~f_mod,
                  ~f_sig,
                  ~f_mpat,
                  ~f_any,
                ),
              items,
            ),
          )
        | ModuleExp(mp, def, body) =>
          ModuleExp(
            mpat_map_term(mp),
            exp_map_term(def),
            exp_map_term(body),
          )
        },
    };
    x |> f_exp(rec_call);
  };
}
and Pat: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = pat_term; // The second Typ.t field is only meaningful in dynamic patterns
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = pat_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = pat_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = pat_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_any=continue,
        x,
      ) => {
    let pat_map_term =
      Pat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let typ_map_term =
      Typ.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let rec_call = ({term, _} as exp: t) => {
      ...exp,
      term:
        switch (term) {
        | EmptyHole
        | Invalid(_)
        | Wild
        | Atom(_)
        | Constructor(_)
        | Label(_)
        | Var(_)
        | ExplicitNonlabel => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        | ListLit(ts) => ListLit(List.map(~f=pat_map_term, ts))
        | Ap(e1, e2) => Ap(pat_map_term(e1), pat_map_term(e2))
        | Cons(e1, e2) => Cons(pat_map_term(e1), pat_map_term(e2))
        | Tuple(xs) => Tuple(List.map(~f=pat_map_term, xs))
        | TupLabel(label, e) =>
          TupLabel(pat_map_term(label), pat_map_term(e))
        | Parens(e) => Parens(pat_map_term(e))
        | Projector(data, p) => Projector(data, pat_map_term(p))
        | Asc(e, t) => Asc(pat_map_term(e), typ_map_term(t))
        },
    };
    x |> f_pat(rec_call);
  };
}
and Typ: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = typ_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = typ_t;

  type sum_map = ConstructorMap.t(t);

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = typ_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = typ_t;

  type sum_map = ConstructorMap.t(t);

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_any=continue,
        x,
      ) => {
    let typ_map_term =
      Typ.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let tpat_map_term =
      TPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let exp_map_term =
      Exp.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let rec_call = ({term, _} as exp: t) => {
      ...exp,
      term:
        switch (term) {
        | Unknown(Hole(EmptyHole))
        | Unknown(Hole(Invalid(_)))
        | Unknown(SynSwitch)
        | Unknown(Internal)
        | Atom(_)
        | DrvQuoteTy(_)
        | Label(_)
        | ExplicitNonlabel
        | Var(_) => term
        | List(t) => List(typ_map_term(t))
        | Unknown(Hole(MultiHole(things))) =>
          Unknown(Hole(MultiHole(List.map(~f=any_map_term, things))))
        | Prod(xs) => Prod(List.map(~f=typ_map_term, xs))
        | TupLabel(label, e) =>
          TupLabel(typ_map_term(label), typ_map_term(e))
        | Parens(e) => Parens(typ_map_term(e))
        | Projector(data, t) => Projector(data, typ_map_term(t))
        | Arrow(t1, t2) => Arrow(typ_map_term(t1), typ_map_term(t2))
        | Sum(variants) =>
          Sum(
            List.map(
              ~f=
                fun
                | ConstructorMap.Variant(c, ann, t) => {
                    /* We turn a variant back into its original term (see MakeTerm.parse_sum_term)
                     * in order to map over it. The main reason this was implemented is so that
                     * id renaming passes work. */
                    switch (
                      typ_map_term({
                        term: Var(c),
                        annotation: IdTag.mk_internal(ann.ids),
                      })
                    ) {
                    | {term: Var(c), annotation: {ids, _}} =>
                      ConstructorMap.Variant(
                        c,
                        {
                          ids,
                          secondary: ann.secondary,
                        },
                        Option.map(~f=typ_map_term, t),
                      )
                    | t => BadEntry(typ_map_term(t))
                    };
                  }
                | ConstructorMap.BadEntry(t) =>
                  ConstructorMap.BadEntry(typ_map_term(t)),
              variants,
            ),
          )
        | ProdProjection(t1, t2) =>
          ProdProjection(typ_map_term(t1), typ_map_term(t2))
        | ProdExtension(t1, t2) =>
          ProdExtension(typ_map_term(t1), typ_map_term(t2))
        | Rec(tp, t) => Rec(tpat_map_term(tp), typ_map_term(t))
        | Poly(tp, t) => Poly(tpat_map_term(tp), typ_map_term(t))
        | ProofOf(e) => ProofOf(exp_map_term(e))
        | Sig(items) =>
          Sig(
            List.map(
              ~f=
                Sig.map_term(
                  ~f_exp,
                  ~f_pat,
                  ~f_typ,
                  ~f_tpat,
                  ~f_rul,
                  ~f_mod,
                  ~f_sig,
                  ~f_mpat,
                  ~f_any,
                ),
              items,
            ),
          )
        },
    };
    x |> f_typ(rec_call);
  };
}
and TPat: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = tpat_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = tpat_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;

  let tyvar_of_utpat: t => option(string);
} = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = tpat_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = tpat_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_any=continue,
        x,
      ) => {
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let rec_call = ({term, _} as exp: t) => {
      ...exp,
      term:
        switch (term) {
        | EmptyHole
        | Invalid(_)
        | Var(_) => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        },
    };
    x |> f_tpat(rec_call);
  };

  let tyvar_of_utpat = ({term, _}: t) =>
    switch (term) {
    | Var(x) => Some(x)
    | _ => None
    };
}
and Rul: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = rul_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = rul_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = rul_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = rul_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_any=continue,
        x,
      ) => {
    let exp_map_term =
      Exp.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let pat_map_term =
      Pat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let rec_call = ({term, _} as exp: t) => {
      ...exp,
      term:
        switch (term) {
        | Invalid(_) => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        | Rules(e, rls) =>
          Rules(
            exp_map_term(e),
            List.map(
              ~f=((p, e)) => (pat_map_term(p), exp_map_term(e)),
              rls,
            ),
          )
        },
    };
    x |> f_rul(rec_call);
  };
}
and Mod: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = mod_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = mod_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = mod_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = mod_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_any=continue,
        x,
      ) => {
    let exp_map_term =
      Exp.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let pat_map_term =
      Pat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let typ_map_term =
      Typ.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let tpat_map_term =
      TPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let mpat_map_term =
      MPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let rec_call = ({term, _} as m: t) => {
      ...m,
      term:
        switch (term) {
        | EmptyHole
        | Invalid(_) => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        | ModLet(p, e) => ModLet(pat_map_term(p), exp_map_term(e))
        | ModType(tp, t) => ModType(tpat_map_term(tp), typ_map_term(t))
        | ModExp(e) => ModExp(exp_map_term(e))
        | ModuleMod(mp, e) => ModuleMod(mpat_map_term(mp), exp_map_term(e))
        },
    };
    x |> f_mod(rec_call);
  };
}
and Sig: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = sig_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = sig_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = sig_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = sig_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_any=continue,
        x,
      ) => {
    let pat_map_term =
      Pat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let typ_map_term =
      Typ.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let tpat_map_term =
      TPat.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let rec_call = ({term, _} as s: t) => {
      ...s,
      term:
        switch (term) {
        | EmptyHole
        | Invalid(_) => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        | SigLet(p) => SigLet(pat_map_term(p))
        | SigType(tp, t) => SigType(tpat_map_term(tp), typ_map_term(t))
        },
    };
    x |> f_sig(rec_call);
  };
}

and MPat: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = mpat_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = mpat_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
} = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = mpat_term;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = mpat_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_any=continue,
        x,
      ) => {
    let _ = (f_exp, f_pat, f_typ, f_tpat, f_rul);
    let any_map_term =
      Any.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let typ_map_term =
      Typ.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    let rec rec_call = ({term, _} as mp: t) => {
      ...mp,
      term:
        switch (term) {
        | EmptyHole
        | Invalid(_)
        | Var(_) => term
        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
        | Asc(inner, ty) => Asc(f_mpat(rec_call, inner), typ_map_term(ty))
        },
    };
    x |> f_mpat(rec_call);
  };
}
and StepperFilterKind: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = stepper_filter_kind_t;

  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;

  let map: (Exp.t => Exp.t, t) => t;
} = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = stepper_filter_kind_t;

  let map = (mapper, filter: t): t => {
    switch (filter) {
    | Filter({act, pat}) =>
      Filter({
        act,
        pat: mapper(pat),
      })
    | Residue(idx, act) => Residue(idx, act)
    };
  };

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_rul=continue,
        ~f_mod=continue,
        ~f_sig=continue,
        ~f_mpat=continue,
        ~f_any=continue,
      ) => {
    let exp_map_term =
      Exp.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat,
        ~f_rul,
        ~f_mod,
        ~f_sig,
        ~f_mpat,
        ~f_any,
      );
    (
      fun
      | Filter({pat: e, act}) =>
        Filter({
          pat: exp_map_term(e),
          act,
        })
      | Residue(i, a) => Residue(i, a):
        t => t
    );
  };
};

/* Smart constructors for every sort. Each takes an optional [~ann]; a node
   built without one is tagged with [default_value()]. */
module type DefaultAnnotation = {
  let default_value: unit => IdTag.t;
};

module Factory = (DefaultAnnotation: DefaultAnnotation) => {
  type exp = exp_t;
  type pat = pat_t;
  type typ = typ_t;
  type tpat = tpat_t;
  type typ_provenance = type_provenance;
  type mod_ = mod_t;

  let default_annotation = ann =>
    Option.value(~default=DefaultAnnotation.default_value(), ann);
  module DrvGrammar = {
    let placeholder = (~ann=?, ()): DrvGrammar.any_t(IdTag.t) =>
      DrvGrammar.Exp({
        term: DrvGrammar.Hole(Invalid("place_holder")),
        annotation: default_annotation(ann),
      });
  };
  module Exp = {
    type t = exp_t;
    let invalid = (~ann=?, s): exp_t => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): exp_t => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): exp_t => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let dynamic_error_hole = (~ann=?, e, err): exp_t => {
      term: DynamicErrorHole(e, err),
      annotation: default_annotation(ann),
    };
    let deferral = (~ann=?, pos): exp_t => {
      term: Deferral(pos),
      annotation: default_annotation(ann),
    };
    let undefined = (~ann=?, ()): exp_t => {
      term: Undefined,
      annotation: default_annotation(ann),
    };
    let basic = (~ann=?, c): exp_t => {
      term: Atom(c),
      annotation: default_annotation(ann),
    };
    let bool = (~ann=?, b): exp_t => {
      term: Atom(Bool(b)),
      annotation: default_annotation(ann),
    };
    let big_int = (~ann=?, i: Bigint.t): exp_t => {
      term: Atom(Int(i)),
      annotation: default_annotation(ann),
    };
    let int = (~ann=?, i: Int.t): exp_t => big_int(~ann?, Bigint.of_int(i));
    let sint = (~ann=?, i): exp_t => {
      term: Atom(SInt(i)),
      annotation: default_annotation(ann),
    };
    let float = (~ann=?, f): exp_t => {
      term: Atom(Float(f)),
      annotation: default_annotation(ann),
    };
    let string = (~ann=?, s): exp_t => {
      term: Atom(String(s)),
      annotation: default_annotation(ann),
    };
    let nat = (~ann=?, i): exp_t => {
      term: Atom(Nat(i)),
      annotation: default_annotation(ann),
    };
    let drv_exp = (~ann=?, d, s): exp_t => {
      term: DrvQuote(d, s),
      annotation: default_annotation(ann),
    };
    let list_lit = (~ann=?, l): exp_t => {
      term: ListLit(l),
      annotation: default_annotation(ann),
    };
    let constructor = (~ann=?, s, t): exp_t => {
      term: Constructor(s, t),
      annotation: default_annotation(ann),
    };
    let fn = (~ann=?, p, e, t, v): exp_t => {
      term: Fun(p, e, t, v),
      annotation: default_annotation(ann),
    };
    let typ_fun = (~ann=?, p, e, v): exp_t => {
      term: TypFun(p, e, v),
      annotation: default_annotation(ann),
    };
    let tuple = (~ann=?, l): exp_t => {
      term: Tuple(l),
      annotation: default_annotation(ann),
    };
    let explicit_non_label = (~ann=?, ()): exp_t => {
      term: ExplicitNonlabel,
      annotation: default_annotation(ann),
    };
    let label = (~ann=?, l): exp_t => {
      term: Label(l),
      annotation: default_annotation(ann),
    };
    let tup_label = (~ann=?, l, e): exp_t => {
      term: TupLabel(l, e),
      annotation: default_annotation(ann),
    };
    let dot = (~ann=?, e1, e2): exp_t => {
      term: Dot(e1, e2),
      annotation: default_annotation(ann),
    };
    let tuple_extension = (~ann=?, e1, e2): exp_t => {
      term: TupleExtension(e1, e2),
      annotation: default_annotation(ann),
    };
    let var = (~ann=?, v): exp_t => {
      term: Var(v),
      annotation: default_annotation(ann),
    };
    let livelit_name = (~ann=?, s): exp_t => {
      term: LivelitName(s),
      annotation: default_annotation(ann),
    };
    let livelit_ap = (~ann=?, d, e1, e2): exp_t => {
      term: Ap(d, e1, e2),
      annotation: default_annotation(ann),
    };
    let let_ = (~ann=?, p, e1, e2): exp_t => {
      term: Let(p, e1, e2),
      annotation: default_annotation(ann),
    };
    let theorem = (~ann=?, p, e1, e2): exp_t => {
      term: Theorem(p, e1, e2),
      annotation: default_annotation(ann),
    };
    let proof_object = (~ann=?, t): exp_t => {
      term: ProofObject(t),
      annotation: default_annotation(ann),
    };
    let forall = (~ann=?, p, e): exp_t => {
      term: Forall(p, e),
      annotation: default_annotation(ann),
    };
    let fix_f = (~ann=?, p, e, env): exp_t => {
      term: FixF(p, e, env),
      annotation: default_annotation(ann),
    };
    let ty_alias = (~ann=?, p, t, e): exp_t => {
      term: TyAlias(p, t, e),
      annotation: default_annotation(ann),
    };
    let use = (~ann=?, t, e): exp_t => {
      term: Use(t, e),
      annotation: default_annotation(ann),
    };
    let ap = (~ann=?, d, e1, e2): exp_t => {
      term: Ap(d, e1, e2),
      annotation: default_annotation(ann),
    };
    let typ_ap = (~ann=?, e, t): exp_t => {
      term: TypAp(e, t),
      annotation: default_annotation(ann),
    };
    let deferred_ap = (~ann=?, e, l): exp_t => {
      term: DeferredAp(e, l),
      annotation: default_annotation(ann),
    };
    let if_ = (~ann=?, e1, e2, e3): exp_t => {
      term: If(e1, e2, e3),
      annotation: default_annotation(ann),
    };
    let seq = (~ann=?, e1, e2): exp_t => {
      term: Seq(e1, e2),
      annotation: default_annotation(ann),
    };
    let test = (~ann=?, e): exp_t => {
      term: Test(e),
      annotation: default_annotation(ann),
    };
    let hinted_test = (~ann=?, e, h): exp_t => {
      term: HintedTest(e, h),
      annotation: default_annotation(ann),
    };
    let filter = (~ann=?, k, e): exp_t => {
      term: Filter(k, e),
      annotation: default_annotation(ann),
    };
    let closure = (~ann=?, env, e): exp_t => {
      term: Closure(env, e),
      annotation: default_annotation(ann),
    };
    let parens = (~ann=?, e): exp_t => {
      term: Parens(e),
      annotation: default_annotation(ann),
    };
    let projector = (~ann=?, data, e): exp_t => {
      term: Projector(data, e),
      annotation: default_annotation(ann),
    };
    let cons = (~ann=?, e1, e2): exp_t => {
      term: Cons(e1, e2),
      annotation: default_annotation(ann),
    };
    let list_concat = (~ann=?, e1, e2): exp_t => {
      term: ListConcat(e1, e2),
      annotation: default_annotation(ann),
    };
    let un_op = (~ann=?, op, e): exp_t => {
      term: UnOp(op, e),
      annotation: default_annotation(ann),
    };
    let bin_op = (~ann=?, op, e1, e2): exp_t => {
      term: BinOp(op, e1, e2),
      annotation: default_annotation(ann),
    };
    let builtin_fun = (~ann=?, s): exp_t => {
      term: BuiltinFun(s),
      annotation: default_annotation(ann),
    };
    let match = (~ann=?, e, l): exp_t => {
      term: Match(e, l),
      annotation: default_annotation(ann),
    };
    let asc = (~ann=?, e, t): exp_t => {
      term: Asc(e, t),
      annotation: default_annotation(ann),
    };
    let module_ = (~ann=?, m): exp_t => {
      term: Module(m),
      annotation: default_annotation(ann),
    };
    let module_exp = (~ann=?, mp, def, body): exp_t => {
      term: ModuleExp(mp, def, body),
      annotation: default_annotation(ann),
    };
  };
  module Pat = {
    let invalid = (~ann=?, s): pat_t => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): pat_t => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): pat_t => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let wild = (~ann=?, ()): pat_t => {
      term: Wild,
      annotation: default_annotation(ann),
    };
    let basic = (~ann=?, c): pat_t => {
      term: Atom(c),
      annotation: default_annotation(ann),
    };
    let big_int = (~ann=?, i): pat_t => {
      term: Atom(Int(i)),
      annotation: default_annotation(ann),
    };
    let int = (~ann=?, i): pat_t => big_int(~ann?, Bigint.of_int(i));
    let sint = (~ann=?, i): pat_t => {
      term: Atom(SInt(i)),
      annotation: default_annotation(ann),
    };
    let float = (~ann=?, f): pat_t => {
      term: Atom(Float(f)),
      annotation: default_annotation(ann),
    };
    let bool = (~ann=?, b): pat_t => {
      term: Atom(Bool(b)),
      annotation: default_annotation(ann),
    };
    let string = (~ann=?, s): pat_t => {
      term: Atom(String(s)),
      annotation: default_annotation(ann),
    };
    let nat = (~ann=?, i): pat_t => {
      term: Atom(Nat(i)),
      annotation: default_annotation(ann),
    };
    let list_lit = (~ann=?, l): pat_t => {
      term: ListLit(l),
      annotation: default_annotation(ann),
    };
    let constructor = (~ann=?, s, t): pat_t => {
      term: Constructor(s, t),
      annotation: default_annotation(ann),
    };
    let cons = (~ann=?, p1, p2): pat_t => {
      term: Cons(p1, p2),
      annotation: default_annotation(ann),
    };
    let var = (~ann=?, v): pat_t => {
      term: Var(v),
      annotation: default_annotation(ann),
    };
    let tuple = (~ann=?, l): pat_t => {
      term: Tuple(l),
      annotation: default_annotation(ann),
    };
    let explicit_non_label = (~ann=?, ()): pat_t => {
      term: ExplicitNonlabel,
      annotation: default_annotation(ann),
    };
    let label = (~ann=?, l): pat_t => {
      term: Label(l),
      annotation: default_annotation(ann),
    };
    let tup_label = (~ann=?, p1, p2): pat_t => {
      term: TupLabel(p1, p2),
      annotation: default_annotation(ann),
    };
    let parens = (~ann=?, p): pat_t => {
      term: Parens(p),
      annotation: default_annotation(ann),
    };
    let projector = (~ann=?, data, p): pat_t => {
      term: Projector(data, p),
      annotation: default_annotation(ann),
    };
    let ap = (~ann=?, p1, p2): pat_t => {
      term: Ap(p1, p2),
      annotation: default_annotation(ann),
    };

    let asc = (~ann=?, p, t): pat_t => {
      term: Asc(p, t),
      annotation: default_annotation(ann),
    };
  };

  module Typ = {
    let unknown = (~ann=?, p): typ_t => {
      term: Unknown(p),
      annotation: default_annotation(ann),
    };
    let int = (~ann=?, ()): typ_t => {
      term: Atom(Int),
      annotation: default_annotation(ann),
    };
    let sint = (~ann=?, ()): typ_t => {
      term: Atom(SInt),
      annotation: default_annotation(ann),
    };
    let float = (~ann=?, ()): typ_t => {
      term: Atom(Float),
      annotation: default_annotation(ann),
    };
    let bool = (~ann=?, ()): typ_t => {
      term: Atom(Bool),
      annotation: default_annotation(ann),
    };
    let string = (~ann=?, ()): typ_t => {
      term: Atom(String),
      annotation: default_annotation(ann),
    };
    let nat = (~ann=?, ()): typ_t => {
      term: Atom(Nat),
      annotation: default_annotation(ann),
    };
    let drv_typ = (~ann=?, s): typ_t => {
      term: DrvQuoteTy(s),
      annotation: default_annotation(ann),
    };
    let var = (~ann=?, s): typ_t => {
      term: Var(s),
      annotation: default_annotation(ann),
    };
    let list = (~ann=?, t): typ_t => {
      term: List(t),
      annotation: default_annotation(ann),
    };
    let arrow = (~ann=?, t1, t2): typ_t => {
      term: Arrow(t1, t2),
      annotation: default_annotation(ann),
    };
    let sum = (~ann=?, m): typ_t => {
      term: Sum(m),
      annotation: default_annotation(ann),
    };
    let prod = (~ann=?, l): typ_t => {
      term: Prod(l),
      annotation: default_annotation(ann),
    };
    let prod_projection = (~ann=?, t1, t2): typ_t => {
      term: ProdProjection(t1, t2),
      annotation: default_annotation(ann),
    };
    let prod_extension = (~ann=?, t1, t2): typ_t => {
      term: ProdExtension(t1, t2),
      annotation: default_annotation(ann),
    };
    let label = (~ann=?, l): typ_t => {
      term: Label(l),
      annotation: default_annotation(ann),
    };
    let explicit_non_label = (~ann=?, ()): typ_t => {
      term: ExplicitNonlabel,
      annotation: default_annotation(ann),
    };
    let tup_label = (~ann=?, t1, t2): typ_t => {
      term: TupLabel(t1, t2),
      annotation: default_annotation(ann),
    };
    let parens = (~ann=?, t): typ_t => {
      term: Parens(t),
      annotation: default_annotation(ann),
    };
    let projector = (~ann=?, data, t): typ_t => {
      term: Projector(data, t),
      annotation: default_annotation(ann),
    };
    let rec_ = (~ann=?, tp, t): typ_t => {
      term: Rec(tp, t),
      annotation: default_annotation(ann),
    };
    let poly = (~ann=?, tp, t): typ_t => {
      term: Poly(tp, t),
      annotation: default_annotation(ann),
    };
    let proof_of = (~ann=?, e): typ_t => {
      term: ProofOf(e),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): typ_t => {
      term: Unknown(Hole(EmptyHole)),
      annotation: default_annotation(ann),
    };
  };

  module TPat = {
    let invalid = (~ann=?, s): tpat_t => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): tpat_t => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): tpat_t => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let var = (~ann=?, s): tpat_t => {
      term: Var(s),
      annotation: default_annotation(ann),
    };
  };

  module Rul = {
    let rul_invalid = (~ann=?, s): rul_t => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let rul_hole = (~ann=?, l): rul_t => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let rul_rules = (~ann=?, e, l): rul_t => {
      term: Rules(e, l),
      annotation: default_annotation(ann),
    };
  };

  module Mod = {
    let invalid = (~ann=?, s): mod_t => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): mod_t => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): mod_t => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let mod_let = (~ann=?, p, e): mod_t => {
      term: ModLet(p, e),
      annotation: default_annotation(ann),
    };
    let mod_type = (~ann=?, tp, t): mod_t => {
      term: ModType(tp, t),
      annotation: default_annotation(ann),
    };
    let mod_exp = (~ann=?, e): mod_t => {
      term: ModExp(e),
      annotation: default_annotation(ann),
    };
    let module_mod = (~ann=?, mp, e): mod_t => {
      term: ModuleMod(mp, e),
      annotation: default_annotation(ann),
    };
  };

  module Sig = {
    let invalid = (~ann=?, s): sig_t => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): sig_t => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): sig_t => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let sig_let = (~ann=?, p): sig_t => {
      term: SigLet(p),
      annotation: default_annotation(ann),
    };
    let sig_type = (~ann=?, tp, t): sig_t => {
      term: SigType(tp, t),
      annotation: default_annotation(ann),
    };
  };

  module MPat = {
    let invalid = (~ann=?, s): mpat_t => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): mpat_t => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): mpat_t => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let var = (~ann=?, v): mpat_t => {
      term: Var(v),
      annotation: default_annotation(ann),
    };
    let asc = (~ann=?, mp, t): mpat_t => {
      term: Asc(mp, t),
      annotation: default_annotation(ann),
    };
  };

  module StepperFilter = {
    let filter = (f): stepper_filter_kind_t => {
      Filter({
        pat: map_exp_annotation(x => x, f.pat),
        act: f.act,
      });
    };
    let residue = (i, act): stepper_filter_kind_t => {
      Residue(i, act);
    };
  };

  module TypeHole = {
    let invalid = (s): type_hole => {
      Invalid(s);
    };
    let empty_hole = (): type_hole => {
      EmptyHole;
    };
    let multi_hole = (l): type_hole => {
      MultiHole(l);
    };
  };

  module TypeProvenance = {
    let syn_switch = (): type_provenance => {
      SynSwitch;
    };
    let hole = (h): type_provenance => {
      Hole(h);
    };
    let internal = (): type_provenance => {
      Internal;
    };
  };
};
