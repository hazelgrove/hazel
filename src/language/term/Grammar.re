open Util;

/* Projector metadata for term-level projector wrappers */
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

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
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
  | Any(unit)
/* A tuple entry's label, or the field named on the right of a dot.
   Declared before the sort terms so their constructors of the same name
   (Label, ExplicitNonlabel, ...) stay the default when the type is unknown. */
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
  /* The elements of a list, and their type.

     INVARIANT: a cast to `t` leaves every element of a list that carries `t`
     as it is, so evaluation skips it (Ascriptions.has_type). `?` is always
     true. `[t]` is the type statics gave the term that made the list, so an
     empty one has a type too. Under a variable, the list may carry more or
     less than statics says there. A list as the user wrote it carries
     `Unknown(SynSwitch)`, a type that statics is to settle: no elaborated list
     has that, and so no value.

     The forms that make a list keep this. Elaboration writes the element type
     into them, and casts what they are made of where its type is another; what
     statics says is of type `t` is taken to be. The
     steps for Cons and ListConcat give the new list that type, and cast the
     elements of a list that comes with another. A cast to `[t]` casts each
     element and leaves `t`, whatever the list carried (Ascriptions). A builtin
     written in Hazel is not elaborated: the lists it makes say themselves what
     they are of, or are of `?` (BuiltinsUtil.imp_of_builtin).
     The tests check that every elaboration has the type statics records
     (Test_Statics_ElabTypes), and every list this (Test_Evaluator_ListTypes).
     A builtin written in OCaml instead gives each list it makes the element
     type that it, or its custom statics, declares, or `?`. Statics starts the
     elements' meet from it, and falls back on it where they do not meet.

     Only change detection (Exp.fast_equal) compares it: equal lists reached
     along different paths carry different types. */
  | ListLit((list(exp_t('a)), typ_t('a)))
  /* The type double-option field of this constructor is required to assign the correct
     statics to constructors after evaluation. In dynamic expressions `Some(None)` means
     that it is a free constructor, while Some(Some(t)) means it has type t. In user expressions
     this field is None.

     INVARIANT: a cast to `t` leaves the argument of a constructor that carries
     `t -> s` as it is, so a cast of the whole to `s` has nothing to do
     (Ascriptions.refinement). It is kept as that of a list is: elaboration casts
     the argument where its type is another, a constructor that is not applied
     where it stands is under a cast to its own type, and a cast that gives the
     constructor another type casts the argument to what that takes. */
  | Constructor(string, option(option(typ_t('a))))
  | Fun(pat_t('a), exp_t('a), option(typ_t('a)), option(Var.t)) // typ_t is the input's type, for display and for the cast of an argument that lacks its labels
  | TypFun(tpat_t('a), exp_t('a), option(Var.t))
  | Tuple(list(tuple_entry('a, exp_t('a))))
  /* A backtick label used as a value, e.g. an argument to select_labels */
  | LabelLit(string)
  | Dot(exp_t('a), label_t('a))
  | LivelitName(string)
  | Var(Var.t)
  | Let(pat_t('a), exp_t('a), exp_t('a))
  | Theorem(pat_t('a), exp_t('a), exp_t('a))
  | ProofObject(exp_t('a))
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
  | Closure([@show.opaque] Environment.t(exp_t('a)), exp_t('a))
  | Parens(exp_t('a)) // (
  | Projector(projector_data, exp_t('a))
  /* With the type of the elements of the list they make, as in ListLit. */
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
  | Constructor(string, option(option(typ_t('a)))) // see comment on constructor expressions
  | Cons(pat_t('a), pat_t('a))
  | Var(Var.t)
  | Tuple(list(tuple_entry('a, pat_t('a))))
  /* A backtick label matched as a value, e.g. `a` in a case arm */
  | LabelLit(string)
  | Parens(pat_t('a))
  | Projector(projector_data, pat_t('a))
  | Ap(pat_t('a), pat_t('a))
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
  | ProofOf(exp_t('a))
  | ProdProjection(typ_t('a), label_t('a))
  | ProdExtension(typ_t('a), typ_t('a))
  | Sig(list(sig_t('a)))
and typ_t('a) = Annotated.t(typ_term('a), 'a)
and tpat_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | Var(TyVar.t)
  | Param(tpat_t('a), list(tpat_t('a)))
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
and mod_t('a) = Annotated.t(mod_term('a), 'a)
and sig_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | SigLet(pat_t('a))
  | SigType(tpat_t('a), typ_t('a))
  /* `module M : S` */
  | SigModule(mpat_t('a))
and sig_t('a) = Annotated.t(sig_term('a), 'a)
and mpat_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | Var(Var.t)
  | Asc(mpat_t('a), typ_t('a))
and mpat_t('a) = Annotated.t(mpat_term('a), 'a)
and stepper_filter_kind_t('a) =
  | Filter(filter('a))
  | Residue(int, FilterAction.t)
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

/* What follows a definition is another expression on the same line of
   descent. Leave the work for each definition on a list while visiting its
   body. [enter] runs outside in (e.g. to allocate ids), [finish] inside out.
   The other children of a definition start their own walks. */
let program_body = (e: exp_t('a)) =>
  switch (e.term) {
  | Let(_, _, body)
  | Theorem(_, _, body)
  | TyAlias(_, _, body)
  | Use(_, body)
  | ModuleExp(_, _, body)
  | Filter(Filter(_), body)
  | Seq(_, body) => Some(body)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Test(_)
  | HintedTest(_)
  | Filter(Residue(_), _)
  | Closure(_)
  | Parens(_)
  | Projector(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_) => None
  };

let fold_program = (~body_of, ~find=?, ~enter, ~leaf, ~finish, root) => {
  let rec unwind = (frames, answer) =>
    switch (frames) {
    | [] => answer
    | [frame, ...rest] => unwind(rest, finish(frame, answer))
    };
  switch (find) {
  | None =>
    let rec go = (pending, e) =>
      switch (body_of(e)) {
      | Some(body) => go([enter(e), ...pending], body)
      | None => unwind(pending, leaf(e))
      };
    go([], root);
  | Some(find) =>
    let rec go = (pending, e) =>
      switch (find(e)) {
      | Some(answer) => unwind(pending, answer)
      | None =>
        switch (body_of(e)) {
        | Some(body) => go([enter(e), ...pending], body)
        | None => unwind(pending, leaf(e))
        }
      };
    go([], root);
  };
};

let rec map_exp_annotation: type a b. (a => b, exp_t(a)) => exp_t(b) =
        (f, e) =>
  switch (e.term) {
  | Let(_, _, body)
  | Theorem(_, _, body)
  | TyAlias(_, _, body)
  | Use(_, body)
  | ModuleExp(_, _, body)
  | Filter(Filter(_), body)
  | Seq(_, body) =>
    switch (program_body(body)) {
    | None =>
      map_exp_chain(
        f,
        (e.term, f(e.annotation)),
        map_exp_annotation(f, body),
      )
    | Some(_) =>
      fold_program(
        ~body_of=program_body,
        ~enter=e => (e.term, f(e.annotation)),
        ~leaf=map_exp_annotation(f),
        ~finish=map_exp_chain(f),
        e,
      )
    }
  | Invalid(s) => {
      annotation: f(e.annotation),
      term: Invalid(s),
    }
  | EmptyHole => {
      annotation: f(e.annotation),
      term: EmptyHole,
    }
  | MultiHole(l) => {
      annotation: f(e.annotation),
      term: MultiHole(List.map(~f=x => map_any_annotation(f, x), l)),
    }
  | DynamicErrorHole(inner, err) => {
      annotation: f(e.annotation),
      term: DynamicErrorHole(map_exp_annotation(f, inner), err),
    }
  | Deferral(pos) => {
      annotation: f(e.annotation),
      term: Deferral(pos),
    }
  | Undefined => {
      annotation: f(e.annotation),
      term: Undefined,
    }
  | Atom(c) => {
      annotation: f(e.annotation),
      term: Atom(c),
    }
  | DrvQuote(d, s) => {
      annotation: f(e.annotation),
      term: DrvQuote(DrvGrammar.map_any_annotation(f, d), s),
    }
  | LivelitName(s) => {
      annotation: f(e.annotation),
      term: LivelitName(s),
    }
  | ListLit((l, t)) => {
      annotation: f(e.annotation),
      term:
        ListLit((
          List.map(~f=x => map_exp_annotation(f, x), l),
          map_typ_annotation(f, t),
        )),
    }
  | Constructor(s, t) => {
      annotation: f(e.annotation),
      term:
        Constructor(
          s,
          Option.map(~f=Option.map(~f=map_typ_annotation(f)), t),
        ),
    }
  | Fun(p, body, t, v) => {
      annotation: f(e.annotation),
      term:
        Fun(
          map_pat_annotation(f, p),
          map_exp_annotation(f, body),
          Option.map(~f=x => map_typ_annotation(f, x), t),
          v,
        ),
    }
  | TypFun(p, body, v) => {
      annotation: f(e.annotation),
      term:
        TypFun(map_tpat_annotation(f, p), map_exp_annotation(f, body), v),
    }
  | Tuple(l) => {
      annotation: f(e.annotation),
      term:
        Tuple(
          List.map(~f=map_tuple_entry_annotation(f, map_exp_annotation), l),
        ),
    }
  | LabelLit(l) => {
      annotation: f(e.annotation),
      term: LabelLit(l),
    }
  | Dot(inner, l) => {
      annotation: f(e.annotation),
      term: Dot(map_exp_annotation(f, inner), map_label_annotation(f, l)),
    }
  | Var(v) => {
      annotation: f(e.annotation),
      term: Var(v),
    }
  | ProofObject(t) => {
      annotation: f(e.annotation),
      term: ProofObject(map_exp_annotation(f, t)),
    }
  | Forall(p, body) => {
      annotation: f(e.annotation),
      term: Forall(map_pat_annotation(f, p), map_exp_annotation(f, body)),
    }
  | FixF(p, body, _) => {
      annotation: f(e.annotation),
      term:
        FixF(map_pat_annotation(f, p), map_exp_annotation(f, body), None),
    }
  | Ap(d, e1, e2) => {
      annotation: f(e.annotation),
      term: Ap(d, map_exp_annotation(f, e1), map_exp_annotation(f, e2)),
    }
  | TypAp(inner, t) => {
      annotation: f(e.annotation),
      term: TypAp(map_exp_annotation(f, inner), map_typ_annotation(f, t)),
    }
  | DeferredAp(fn, l) => {
      annotation: f(e.annotation),
      term:
        DeferredAp(
          map_exp_annotation(f, fn),
          List.map(~f=map_tuple_entry_annotation(f, map_exp_annotation), l),
        ),
    }
  | If(e1, e2, e3) => {
      annotation: f(e.annotation),
      term:
        If(
          map_exp_annotation(f, e1),
          map_exp_annotation(f, e2),
          map_exp_annotation(f, e3),
        ),
    }
  | Test(inner) => {
      annotation: f(e.annotation),
      term: Test(map_exp_annotation(f, inner)),
    }
  | HintedTest(e1, h) => {
      annotation: f(e.annotation),
      term: HintedTest(map_exp_annotation(f, e1), map_exp_annotation(f, h)),
    }
  | Filter(Residue(_) as k, inner) => {
      annotation: f(e.annotation),
      term:
        Filter(
          map_stepper_filter_kind_annotation(f, k),
          map_exp_annotation(f, inner),
        ),
    }
  | Closure(env, inner) => {
      annotation: f(e.annotation),
      term:
        Closure(
          Environment.map(map_exp_annotation(f), env),
          map_exp_annotation(f, inner),
        ),
    }
  | Parens(inner) => {
      annotation: f(e.annotation),
      term: Parens(map_exp_annotation(f, inner)),
    }
  | Projector(data, inner) => {
      annotation: f(e.annotation),
      term: Projector(data, map_exp_annotation(f, inner)),
    }
  | Cons(e1, e2, t) => {
      annotation: f(e.annotation),
      term:
        Cons(
          map_exp_annotation(f, e1),
          map_exp_annotation(f, e2),
          map_typ_annotation(f, t),
        ),
    }
  | ListConcat(e1, e2, t) => {
      annotation: f(e.annotation),
      term:
        ListConcat(
          map_exp_annotation(f, e1),
          map_exp_annotation(f, e2),
          map_typ_annotation(f, t),
        ),
    }
  | UnOp(op, inner) => {
      annotation: f(e.annotation),
      term: UnOp(op, map_exp_annotation(f, inner)),
    }
  | BinOp(op, e1, e2) => {
      annotation: f(e.annotation),
      term: BinOp(op, map_exp_annotation(f, e1), map_exp_annotation(f, e2)),
    }
  | BuiltinFun(s) => {
      annotation: f(e.annotation),
      term: BuiltinFun(s),
    }
  | Match(inner, l) => {
      annotation: f(e.annotation),
      term:
        Match(
          map_exp_annotation(f, inner),
          List.map(
            ~f=
              ((p, branch)) =>
                (map_pat_annotation(f, p), map_exp_annotation(f, branch)),
            l,
          ),
        ),
    }
  | TupleExtension(e1, e2) => {
      annotation: f(e.annotation),
      term:
        TupleExtension(
          map_exp_annotation(f, e1),
          map_exp_annotation(f, e2),
        ),
    }
  | Asc(inner, t) => {
      annotation: f(e.annotation),
      term: Asc(map_exp_annotation(f, inner), map_typ_annotation(f, t)),
    }
  | Module(items) => {
      annotation: f(e.annotation),
      term: Module(List.map(~f=map_mod_annotation(f), items)),
    }
  }
and map_exp_chain
    : type a b. (a => b, (exp_term(a), b), exp_t(b)) => exp_t(b) =
    (f, (term, annotation), body) => {
  let term: exp_term(b) =
    switch (term) {
    | Let(p, e1, _) =>
      Let(map_pat_annotation(f, p), map_exp_annotation(f, e1), body)
    | Theorem(p, e1, _) =>
      Theorem(map_pat_annotation(f, p), map_exp_annotation(f, e1), body)
    | TyAlias(p, t, _) =>
      TyAlias(map_tpat_annotation(f, p), map_typ_annotation(f, t), body)
    | Use(t, _) => Use(map_typ_annotation(f, t), body)
    | Seq(e1, _) => Seq(map_exp_annotation(f, e1), body)
    | Filter(Filter(_) as k, _) =>
      Filter(map_stepper_filter_kind_annotation(f, k), body)
    | ModuleExp(mp, def, _) =>
      ModuleExp(
        map_mpat_annotation(f, mp),
        map_exp_annotation(f, def),
        body,
      )
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Constructor(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | ProofObject(_)
    | Forall(_)
    | FixF(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Test(_)
    | HintedTest(_)
    | Filter(Residue(_), _)
    | Closure(_)
    | Parens(_)
    | Projector(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Module(_) => assert(false)
    };
  {
    annotation,
    term,
  };
}

and map_any_annotation: 'a 'b. ('a => 'b, any_t('a)) => any_t('b) = (f, e) => {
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
  | Label(l) => Label(map_label_annotation(f, l))
  | Any(_) => Any()
  };
}
and map_pat_annotation: 'a 'b. ('a => 'b, pat_t('a)) => pat_t('b) = (f, e) => {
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
      | ListLit(l) => ListLit(List.map(~f=x => map_pat_annotation(f, x), l))
      | Constructor(s, t) =>
        Constructor(
          s,
          Option.map(~f=Option.map(~f=map_typ_annotation(f)), t),
        )
      | Cons(p1, p2) =>
        Cons(map_pat_annotation(f, p1), map_pat_annotation(f, p2))
      | Var(v) => Var(v)
      | Tuple(l) =>
        Tuple(
          List.map(~f=map_tuple_entry_annotation(f, map_pat_annotation), l),
        )
      | LabelLit(l) => LabelLit(l)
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
and map_typ_annotation: 'a 'b. ('a => 'b, typ_t('a)) => typ_t('b) = (f, e) => {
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
      | TypAbs(tp, t) =>
        TypAbs(map_tpat_annotation(f, tp), map_typ_annotation(f, t))
      | TypParamAp(t1, t2) =>
        TypParamAp(map_typ_annotation(f, t1), map_typ_annotation(f, t2))
      | TypTuple(ts) =>
        TypTuple(List.map(~f=x => map_typ_annotation(f, x), ts))
      | Parens(t) => Parens(map_typ_annotation(f, t))
      | Projector(data, t) => Projector(data, map_typ_annotation(f, t))
      | Rec(tp, t) =>
        Rec(map_tpat_annotation(f, tp), map_typ_annotation(f, t))
      | Poly(tp, t) =>
        Poly(map_tpat_annotation(f, tp), map_typ_annotation(f, t))
      | ProofOf(e) => ProofOf(map_exp_annotation(f, e))
      | Prod(l) =>
        Prod(
          List.map(~f=map_tuple_entry_annotation(f, map_typ_annotation), l),
        )
      | Label(l) => Label(l)
      | Deferral => Deferral
      | Sum(m) =>
        Sum(ConstructorMap.map_preserving(map_typ_annotation(f), m))
      | ProdProjection(t, l) =>
        ProdProjection(map_typ_annotation(f, t), map_label_annotation(f, l))
      | ProdExtension(t1, t2) =>
        ProdExtension(map_typ_annotation(f, t1), map_typ_annotation(f, t2))
      | Sig(items) => Sig(List.map(~f=map_sig_annotation(f), items))
      },
    annotation: new_annotation,
  };
}
and map_tpat_annotation: 'a 'b. ('a => 'b, tpat_t('a)) => tpat_t('b) =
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
      | Param(head, params) =>
        Param(
          map_tpat_annotation(f, head),
          List.map(~f=x => map_tpat_annotation(f, x), params),
        )
      | Tuple(l) => Tuple(List.map(~f=x => map_tpat_annotation(f, x), l))
      | Parens(tp) => Parens(map_tpat_annotation(f, tp))
      },
    annotation: new_annotation,
  };
}
and map_rul_annotation: 'a 'b. ('a => 'b, rul_t('a)) => rul_t('b) = (f, e) => {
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
and map_mod_annotation: 'a 'b. ('a => 'b, mod_t('a)) => mod_t('b) = (f, e) => {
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
and map_sig_annotation: 'a 'b. ('a => 'b, sig_t('a)) => sig_t('b) = (f, e) => {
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
      | SigModule(mp) => SigModule(map_mpat_annotation(f, mp))
      },
    annotation: new_annotation,
  };
}
and map_mpat_annotation: 'a 'b. ('a => 'b, mpat_t('a)) => mpat_t('b) =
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
and map_tuple_entry_annotation
    :
        'a 'b 'e1 'e2.
        ('a => 'b, ('a => 'b, 'e1) => 'e2, tuple_entry('a, 'e1)) =>
        tuple_entry('b, 'e2)
       =
    (f, map_value, entry) =>
  switch (entry) {
  | Labeled(a, l, v) =>
    Labeled(f(a), map_label_annotation(f, l), map_value(f, v))
  | Unlabeled(v) => Unlabeled(map_value(f, v))
  }
and map_label_annotation: 'a 'b. ('a => 'b, label_t('a)) => label_t('b) =
    (f, e) => {
  term:
    switch (e.term) {
    | Invalid(s) => Invalid(s)
    | EmptyHole => EmptyHole
    | MultiHole(l) =>
      MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
    | Label(s) => Label(s)
    | ExplicitNonlabel => ExplicitNonlabel
    },
  annotation: f(e.annotation),
}
and map_stepper_filter_kind_annotation
    :
        'a 'b.
        ('a => 'b, stepper_filter_kind_t('a)) => stepper_filter_kind_t('b)
       =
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

and map_type_provenance_annotation
    : 'a 'b. ('a => 'b, type_provenance('a)) => type_provenance('b) =
    (f, e) => {
  switch (e) {
  | SynSwitch => SynSwitch
  | Hole(h) => Hole(map_type_hole_annotation(f, h))
  | Internal => Internal
  };
}
and map_type_hole_annotation
    : 'a 'b. ('a => 'b, type_hole('a)) => type_hole('b) =
    (f, e) => {
  switch (e) {
  | Invalid(s) => Invalid(s)
  | EmptyHole => EmptyHole
  | MultiHole(l) => MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
  };
};

module type DefaultAnnotation = {
  type t;
  let default_value: unit => t;
};

module Factory = (DefaultAnnotation: DefaultAnnotation) => {
  type exp = exp_t(DefaultAnnotation.t);
  type pat = pat_t(DefaultAnnotation.t);
  type typ = typ_t(DefaultAnnotation.t);
  type tpat = tpat_t(DefaultAnnotation.t);
  type typ_provenance = type_provenance(DefaultAnnotation.t);
  type mod_ = mod_t(DefaultAnnotation.t);

  let default_annotation = ann =>
    Option.value(~default=DefaultAnnotation.default_value(), ann);
  module DrvGrammar = {
    let placeholder = (~ann=?, ()): DrvGrammar.any_t(DefaultAnnotation.t) =>
      DrvGrammar.Exp({
        term: DrvGrammar.Hole(Invalid("place_holder")),
        annotation: default_annotation(ann),
      });
  };
  module Label = {
    let invalid = (~ann=?, s): label_t(DefaultAnnotation.t) => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let label = (~ann=?, name): label_t(DefaultAnnotation.t) => {
      term: Label(name),
      annotation: default_annotation(ann),
    };
    let explicit_non_label = (~ann=?, ()): label_t(DefaultAnnotation.t) => {
      term: ExplicitNonlabel,
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): label_t(DefaultAnnotation.t) => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): label_t(DefaultAnnotation.t) => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
  };

  module Exp = {
    type t = exp_t(DefaultAnnotation.t);
    let invalid = (~ann=?, s): exp_t(DefaultAnnotation.t) => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): exp_t(DefaultAnnotation.t) => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): exp_t(DefaultAnnotation.t) => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    // The contents must be evaluated values (the hole is final: nothing runs
    // or closes inside it).
    let dynamic_error_hole = (~ann=?, e, err): exp_t(DefaultAnnotation.t) => {
      term: DynamicErrorHole(e, err),
      annotation: default_annotation(ann),
    };
    let deferral = (~ann=?, pos): exp_t(DefaultAnnotation.t) => {
      term: Deferral(pos),
      annotation: default_annotation(ann),
    };
    let undefined = (~ann=?, ()): exp_t(DefaultAnnotation.t) => {
      term: Undefined,
      annotation: default_annotation(ann),
    };
    let basic = (~ann=?, c): exp_t(DefaultAnnotation.t) => {
      term: Atom(c),
      annotation: default_annotation(ann),
    };
    let bool = (~ann=?, b): exp_t(DefaultAnnotation.t) => {
      term: Atom(Bool(b)),
      annotation: default_annotation(ann),
    };
    let big_int = (~ann=?, i: Bigint.t): exp_t(DefaultAnnotation.t) => {
      term: Atom(Int(i)),
      annotation: default_annotation(ann),
    };
    let int = (~ann=?, i: Int.t): exp_t(DefaultAnnotation.t) =>
      big_int(~ann?, Bigint.of_int(i));
    let sint = (~ann=?, i): exp_t(DefaultAnnotation.t) => {
      term: Atom(SInt(i)),
      annotation: default_annotation(ann),
    };
    let float = (~ann=?, f): exp_t(DefaultAnnotation.t) => {
      term: Atom(Float(f)),
      annotation: default_annotation(ann),
    };
    let string = (~ann=?, s): exp_t(DefaultAnnotation.t) => {
      term: Atom(String(s)),
      annotation: default_annotation(ann),
    };
    let nat = (~ann=?, i): exp_t(DefaultAnnotation.t) => {
      term: Atom(Nat(i)),
      annotation: default_annotation(ann),
    };
    let drv_exp = (~ann=?, d, s): exp_t(DefaultAnnotation.t) => {
      term: DrvQuote(d, s),
      annotation: default_annotation(ann),
    };
    let list_lit = (~ann=?, ~ty, l): exp_t(DefaultAnnotation.t) => {
      term: ListLit((l, ty)),
      annotation: default_annotation(ann),
    };
    let constructor = (~ann=?, s, t): exp_t(DefaultAnnotation.t) => {
      term: Constructor(s, t),
      annotation: default_annotation(ann),
    };
    let fn = (~ann=?, p, e, t, v): exp_t(DefaultAnnotation.t) => {
      term: Fun(p, e, t, v),
      annotation: default_annotation(ann),
    };
    let typ_fun = (~ann=?, p, e, v): exp_t(DefaultAnnotation.t) => {
      term: TypFun(p, e, v),
      annotation: default_annotation(ann),
    };
    /* an unlabeled tuple */
    let tuple = (~ann=?, es): exp_t(DefaultAnnotation.t) => {
      term: Tuple(List.map(~f=e => Unlabeled(e), es)),
      annotation: default_annotation(ann),
    };
    let tuple_entries = (~ann=?, entries): exp_t(DefaultAnnotation.t) => {
      term: Tuple(entries),
      annotation: default_annotation(ann),
    };
    let label_lit = (~ann=?, l): exp_t(DefaultAnnotation.t) => {
      term: LabelLit(l),
      annotation: default_annotation(ann),
    };
    /* An entry labeled with a name; ~ann is the `=` tile's */
    let labeled =
        (~ann=?, ~label_ann=?, name, e)
        : tuple_entry(DefaultAnnotation.t, exp_t(DefaultAnnotation.t)) =>
      Labeled(
        default_annotation(ann),
        {
          term: Label(name),
          annotation: default_annotation(label_ann),
        },
        e,
      );
    /* An entry with any label */
    let labeled' =
        (~ann=?, l, e)
        : tuple_entry(DefaultAnnotation.t, exp_t(DefaultAnnotation.t)) =>
      Labeled(default_annotation(ann), l, e);
    let dot = (~ann=?, e, l): exp_t(DefaultAnnotation.t) => {
      term: Dot(e, l),
      annotation: default_annotation(ann),
    };
    let tuple_extension = (~ann=?, e1, e2): exp_t(DefaultAnnotation.t) => {
      term: TupleExtension(e1, e2),
      annotation: default_annotation(ann),
    };
    let var = (~ann=?, v): exp_t(DefaultAnnotation.t) => {
      term: Var(v),
      annotation: default_annotation(ann),
    };
    let livelit_name = (~ann=?, s): exp_t(DefaultAnnotation.t) => {
      term: LivelitName(s),
      annotation: default_annotation(ann),
    };
    let livelit_ap = (~ann=?, d, e1, e2): exp_t(DefaultAnnotation.t) => {
      term: Ap(d, e1, e2),
      annotation: default_annotation(ann),
    };
    let let_ = (~ann=?, p, e1, e2): exp_t(DefaultAnnotation.t) => {
      term: Let(p, e1, e2),
      annotation: default_annotation(ann),
    };
    let theorem = (~ann=?, p, e1, e2): exp_t(DefaultAnnotation.t) => {
      term: Theorem(p, e1, e2),
      annotation: default_annotation(ann),
    };
    let proof_object = (~ann=?, t): exp_t(DefaultAnnotation.t) => {
      term: ProofObject(t),
      annotation: default_annotation(ann),
    };
    let forall = (~ann=?, p, e): exp_t(DefaultAnnotation.t) => {
      term: Forall(p, e),
      annotation: default_annotation(ann),
    };
    let fix_f = (~ann=?, p, e, env): exp_t(DefaultAnnotation.t) => {
      term: FixF(p, e, env),
      annotation: default_annotation(ann),
    };
    let ty_alias = (~ann=?, p, t, e): exp_t(DefaultAnnotation.t) => {
      term: TyAlias(p, t, e),
      annotation: default_annotation(ann),
    };
    let use = (~ann=?, t, e): exp_t(DefaultAnnotation.t) => {
      term: Use(t, e),
      annotation: default_annotation(ann),
    };
    let ap = (~ann=?, d, e1, e2): exp_t(DefaultAnnotation.t) => {
      term: Ap(d, e1, e2),
      annotation: default_annotation(ann),
    };
    let typ_ap = (~ann=?, e, t): exp_t(DefaultAnnotation.t) => {
      term: TypAp(e, t),
      annotation: default_annotation(ann),
    };
    /* unlabeled arguments */
    let deferred_ap = (~ann=?, e, l): exp_t(DefaultAnnotation.t) => {
      term: DeferredAp(e, List.map(~f=e => Unlabeled(e), l)),
      annotation: default_annotation(ann),
    };
    let if_ = (~ann=?, e1, e2, e3): exp_t(DefaultAnnotation.t) => {
      term: If(e1, e2, e3),
      annotation: default_annotation(ann),
    };
    let seq = (~ann=?, e1, e2): exp_t(DefaultAnnotation.t) => {
      term: Seq(e1, e2),
      annotation: default_annotation(ann),
    };
    let test = (~ann=?, e): exp_t(DefaultAnnotation.t) => {
      term: Test(e),
      annotation: default_annotation(ann),
    };
    let hinted_test = (~ann=?, e, h): exp_t(DefaultAnnotation.t) => {
      term: HintedTest(e, h),
      annotation: default_annotation(ann),
    };
    let filter = (~ann=?, k, e): exp_t(DefaultAnnotation.t) => {
      term: Filter(k, e),
      annotation: default_annotation(ann),
    };
    let closure = (~ann=?, env, e): exp_t(DefaultAnnotation.t) => {
      term: Closure(env, e),
      annotation: default_annotation(ann),
    };
    let parens = (~ann=?, e): exp_t(DefaultAnnotation.t) => {
      term: Parens(e),
      annotation: default_annotation(ann),
    };
    let projector = (~ann=?, data, e): exp_t(DefaultAnnotation.t) => {
      term: Projector(data, e),
      annotation: default_annotation(ann),
    };
    let cons = (~ann=?, ~ty, e1, e2): exp_t(DefaultAnnotation.t) => {
      term: Cons(e1, e2, ty),
      annotation: default_annotation(ann),
    };
    let list_concat = (~ann=?, ~ty, e1, e2): exp_t(DefaultAnnotation.t) => {
      term: ListConcat(e1, e2, ty),
      annotation: default_annotation(ann),
    };
    let un_op = (~ann=?, op, e): exp_t(DefaultAnnotation.t) => {
      term: UnOp(op, e),
      annotation: default_annotation(ann),
    };
    let bin_op = (~ann=?, op, e1, e2): exp_t(DefaultAnnotation.t) => {
      term: BinOp(op, e1, e2),
      annotation: default_annotation(ann),
    };
    let builtin_fun = (~ann=?, s): exp_t(DefaultAnnotation.t) => {
      term: BuiltinFun(s),
      annotation: default_annotation(ann),
    };
    let match = (~ann=?, e, l): exp_t(DefaultAnnotation.t) => {
      term: Match(e, l),
      annotation: default_annotation(ann),
    };
    let asc = (~ann=?, e, t): exp_t(DefaultAnnotation.t) => {
      term: Asc(e, t),
      annotation: default_annotation(ann),
    };
    let module_ = (~ann=?, m): exp_t(DefaultAnnotation.t) => {
      term: Module(m),
      annotation: default_annotation(ann),
    };
    let module_exp = (~ann=?, mp, def, body): exp_t(DefaultAnnotation.t) => {
      term: ModuleExp(mp, def, body),
      annotation: default_annotation(ann),
    };
  };
  module Pat = {
    let invalid = (~ann=?, s): pat_t(DefaultAnnotation.t) => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): pat_t(DefaultAnnotation.t) => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): pat_t(DefaultAnnotation.t) => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let wild = (~ann=?, ()): pat_t(DefaultAnnotation.t) => {
      term: Wild,
      annotation: default_annotation(ann),
    };
    let basic = (~ann=?, c): pat_t(DefaultAnnotation.t) => {
      term: Atom(c),
      annotation: default_annotation(ann),
    };
    let big_int = (~ann=?, i): pat_t(DefaultAnnotation.t) => {
      term: Atom(Int(i)),
      annotation: default_annotation(ann),
    };
    let int = (~ann=?, i): pat_t(DefaultAnnotation.t) =>
      big_int(~ann?, Bigint.of_int(i));
    let sint = (~ann=?, i): pat_t(DefaultAnnotation.t) => {
      term: Atom(SInt(i)),
      annotation: default_annotation(ann),
    };
    let float = (~ann=?, f): pat_t(DefaultAnnotation.t) => {
      term: Atom(Float(f)),
      annotation: default_annotation(ann),
    };
    let bool = (~ann=?, b): pat_t(DefaultAnnotation.t) => {
      term: Atom(Bool(b)),
      annotation: default_annotation(ann),
    };
    let string = (~ann=?, s): pat_t(DefaultAnnotation.t) => {
      term: Atom(String(s)),
      annotation: default_annotation(ann),
    };
    let nat = (~ann=?, i): pat_t(DefaultAnnotation.t) => {
      term: Atom(Nat(i)),
      annotation: default_annotation(ann),
    };
    let list_lit = (~ann=?, l): pat_t(DefaultAnnotation.t) => {
      term: ListLit(l),
      annotation: default_annotation(ann),
    };
    let constructor = (~ann=?, s, t): pat_t(DefaultAnnotation.t) => {
      term: Constructor(s, t),
      annotation: default_annotation(ann),
    };
    let cons = (~ann=?, p1, p2): pat_t(DefaultAnnotation.t) => {
      term: Cons(p1, p2),
      annotation: default_annotation(ann),
    };
    let var = (~ann=?, v): pat_t(DefaultAnnotation.t) => {
      term: Var(v),
      annotation: default_annotation(ann),
    };
    /* an unlabeled tuple */
    let tuple = (~ann=?, ps): pat_t(DefaultAnnotation.t) => {
      term: Tuple(List.map(~f=p => Unlabeled(p), ps)),
      annotation: default_annotation(ann),
    };
    let tuple_entries = (~ann=?, entries): pat_t(DefaultAnnotation.t) => {
      term: Tuple(entries),
      annotation: default_annotation(ann),
    };
    let label_lit = (~ann=?, l): pat_t(DefaultAnnotation.t) => {
      term: LabelLit(l),
      annotation: default_annotation(ann),
    };
    /* An entry labeled with a name; ~ann is the `=` tile's */
    let labeled =
        (~ann=?, ~label_ann=?, name, p)
        : tuple_entry(DefaultAnnotation.t, pat_t(DefaultAnnotation.t)) =>
      Labeled(
        default_annotation(ann),
        {
          term: Label(name),
          annotation: default_annotation(label_ann),
        },
        p,
      );
    /* An entry with any label */
    let labeled' =
        (~ann=?, l, p)
        : tuple_entry(DefaultAnnotation.t, pat_t(DefaultAnnotation.t)) =>
      Labeled(default_annotation(ann), l, p);
    let parens = (~ann=?, p): pat_t(DefaultAnnotation.t) => {
      term: Parens(p),
      annotation: default_annotation(ann),
    };
    let projector = (~ann=?, data, p): pat_t(DefaultAnnotation.t) => {
      term: Projector(data, p),
      annotation: default_annotation(ann),
    };
    let ap = (~ann=?, p1, p2): pat_t(DefaultAnnotation.t) => {
      term: Ap(p1, p2),
      annotation: default_annotation(ann),
    };

    let asc = (~ann=?, p, t): pat_t(DefaultAnnotation.t) => {
      term: Asc(p, t),
      annotation: default_annotation(ann),
    };
  };

  module Typ = {
    let unknown = (~ann=?, p): typ_t(DefaultAnnotation.t) => {
      term: Unknown(p),
      annotation: default_annotation(ann),
    };
    let int = (~ann=?, ()): typ_t(DefaultAnnotation.t) => {
      term: Atom(Int),
      annotation: default_annotation(ann),
    };
    let sint = (~ann=?, ()): typ_t(DefaultAnnotation.t) => {
      term: Atom(SInt),
      annotation: default_annotation(ann),
    };
    let float = (~ann=?, ()): typ_t(DefaultAnnotation.t) => {
      term: Atom(Float),
      annotation: default_annotation(ann),
    };
    let bool = (~ann=?, ()): typ_t(DefaultAnnotation.t) => {
      term: Atom(Bool),
      annotation: default_annotation(ann),
    };
    let string = (~ann=?, ()): typ_t(DefaultAnnotation.t) => {
      term: Atom(String),
      annotation: default_annotation(ann),
    };
    let nat = (~ann=?, ()): typ_t(DefaultAnnotation.t) => {
      term: Atom(Nat),
      annotation: default_annotation(ann),
    };
    let drv_typ = (~ann=?, s): typ_t(DefaultAnnotation.t) => {
      term: DrvQuoteTy(s),
      annotation: default_annotation(ann),
    };
    let var = (~ann=?, s): typ_t(DefaultAnnotation.t) => {
      term: Var(TyVar.of_written(s)),
      annotation: default_annotation(ann),
    };
    let list = (~ann=?, t): typ_t(DefaultAnnotation.t) => {
      term: List(t),
      annotation: default_annotation(ann),
    };
    let arrow = (~ann=?, t1, t2): typ_t(DefaultAnnotation.t) => {
      term: Arrow(t1, t2),
      annotation: default_annotation(ann),
    };
    let typ_abs = (~ann=?, tp, t): typ_t(DefaultAnnotation.t) => {
      term: TypAbs(tp, t),
      annotation: default_annotation(ann),
    };
    let typ_param_ap = (~ann=?, t1, t2): typ_t(DefaultAnnotation.t) => {
      term: TypParamAp(t1, t2),
      annotation: default_annotation(ann),
    };
    let typ_tuple = (~ann=?, ts): typ_t(DefaultAnnotation.t) => {
      term: TypTuple(ts),
      annotation: default_annotation(ann),
    };
    let sum = (~ann=?, m): typ_t(DefaultAnnotation.t) => {
      term: Sum(m),
      annotation: default_annotation(ann),
    };
    /* an unlabeled product */
    let prod = (~ann=?, ts): typ_t(DefaultAnnotation.t) => {
      term: Prod(List.map(~f=t => Unlabeled(t), ts)),
      annotation: default_annotation(ann),
    };
    let prod_entries = (~ann=?, entries): typ_t(DefaultAnnotation.t) => {
      term: Prod(entries),
      annotation: default_annotation(ann),
    };
    /* An entry labeled with a name; ~ann is the `=` tile's */
    let labeled =
        (~ann=?, ~label_ann=?, name, t)
        : tuple_entry(DefaultAnnotation.t, typ_t(DefaultAnnotation.t)) =>
      Labeled(
        default_annotation(ann),
        {
          term: Label(name),
          annotation: default_annotation(label_ann),
        },
        t,
      );
    /* An entry with any label */
    let labeled' =
        (~ann=?, l, t)
        : tuple_entry(DefaultAnnotation.t, typ_t(DefaultAnnotation.t)) =>
      Labeled(default_annotation(ann), l, t);
    let prod_projection = (~ann=?, t, l): typ_t(DefaultAnnotation.t) => {
      term: ProdProjection(t, l),
      annotation: default_annotation(ann),
    };
    let prod_extension = (~ann=?, t1, t2): typ_t(DefaultAnnotation.t) => {
      term: ProdExtension(t1, t2),
      annotation: default_annotation(ann),
    };
    let label = (~ann=?, l): typ_t(DefaultAnnotation.t) => {
      term: Label(l),
      annotation: default_annotation(ann),
    };
    let deferral = (~ann=?, ()): typ_t(DefaultAnnotation.t) => {
      term: Deferral,
      annotation: default_annotation(ann),
    };
    let parens = (~ann=?, t): typ_t(DefaultAnnotation.t) => {
      term: Parens(t),
      annotation: default_annotation(ann),
    };
    let projector = (~ann=?, data, t): typ_t(DefaultAnnotation.t) => {
      term: Projector(data, t),
      annotation: default_annotation(ann),
    };
    let rec_ = (~ann=?, tp, t): typ_t(DefaultAnnotation.t) => {
      term: Rec(tp, t),
      annotation: default_annotation(ann),
    };
    let poly = (~ann=?, tp, t): typ_t(DefaultAnnotation.t) => {
      term: Poly(tp, t),
      annotation: default_annotation(ann),
    };
    let proof_of = (~ann=?, e): typ_t(DefaultAnnotation.t) => {
      term: ProofOf(e),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): typ_t(DefaultAnnotation.t) => {
      term: Unknown(Hole(EmptyHole)),
      annotation: default_annotation(ann),
    };
  };

  module TPat = {
    let invalid = (~ann=?, s): tpat_t(DefaultAnnotation.t) => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): tpat_t(DefaultAnnotation.t) => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): tpat_t(DefaultAnnotation.t) => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let var = (~ann=?, s): tpat_t(DefaultAnnotation.t) => {
      term: Var(TyVar.of_written(s)),
      annotation: default_annotation(ann),
    };
    let param = (~ann=?, head, params): tpat_t(DefaultAnnotation.t) => {
      term: Param(head, params),
      annotation: default_annotation(ann),
    };
    let tuple = (~ann=?, tps): tpat_t(DefaultAnnotation.t) => {
      term: Tuple(tps),
      annotation: default_annotation(ann),
    };
    let parens = (~ann=?, tp): tpat_t(DefaultAnnotation.t) => {
      term: Parens(tp),
      annotation: default_annotation(ann),
    };
  };

  module Rul = {
    let rul_invalid = (~ann=?, s): rul_t(DefaultAnnotation.t) => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let rul_hole = (~ann=?, l): rul_t(DefaultAnnotation.t) => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let rul_rules = (~ann=?, e, l): rul_t(DefaultAnnotation.t) => {
      term: Rules(e, l),
      annotation: default_annotation(ann),
    };
  };

  module Mod = {
    let invalid = (~ann=?, s): mod_t(DefaultAnnotation.t) => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): mod_t(DefaultAnnotation.t) => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): mod_t(DefaultAnnotation.t) => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let mod_let = (~ann=?, p, e): mod_t(DefaultAnnotation.t) => {
      term: ModLet(p, e),
      annotation: default_annotation(ann),
    };
    let mod_type = (~ann=?, tp, t): mod_t(DefaultAnnotation.t) => {
      term: ModType(tp, t),
      annotation: default_annotation(ann),
    };
    let mod_exp = (~ann=?, e): mod_t(DefaultAnnotation.t) => {
      term: ModExp(e),
      annotation: default_annotation(ann),
    };
    let module_mod = (~ann=?, mp, e): mod_t(DefaultAnnotation.t) => {
      term: ModuleMod(mp, e),
      annotation: default_annotation(ann),
    };
  };

  module Sig = {
    let invalid = (~ann=?, s): sig_t(DefaultAnnotation.t) => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): sig_t(DefaultAnnotation.t) => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): sig_t(DefaultAnnotation.t) => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let sig_let = (~ann=?, p): sig_t(DefaultAnnotation.t) => {
      term: SigLet(p),
      annotation: default_annotation(ann),
    };
    let sig_type = (~ann=?, tp, t): sig_t(DefaultAnnotation.t) => {
      term: SigType(tp, t),
      annotation: default_annotation(ann),
    };
    let sig_module = (~ann=?, mp): sig_t(DefaultAnnotation.t) => {
      term: SigModule(mp),
      annotation: default_annotation(ann),
    };
  };

  module MPat = {
    let invalid = (~ann=?, s): mpat_t(DefaultAnnotation.t) => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): mpat_t(DefaultAnnotation.t) => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): mpat_t(DefaultAnnotation.t) => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let var = (~ann=?, v): mpat_t(DefaultAnnotation.t) => {
      term: Var(v),
      annotation: default_annotation(ann),
    };
    let asc = (~ann=?, mp, t): mpat_t(DefaultAnnotation.t) => {
      term: Asc(mp, t),
      annotation: default_annotation(ann),
    };
  };

  module StepperFilter = {
    let filter = (f): stepper_filter_kind_t(DefaultAnnotation.t) => {
      Filter({
        pat: map_exp_annotation(x => x, f.pat),
        act: f.act,
      });
    };
    let residue = (i, act): stepper_filter_kind_t(DefaultAnnotation.t) => {
      Residue(i, act);
    };
  };

  module TypeHole = {
    let invalid = (s): type_hole(DefaultAnnotation.t) => {
      Invalid(s);
    };
    let empty_hole = (): type_hole(DefaultAnnotation.t) => {
      EmptyHole;
    };
    let multi_hole = (l): type_hole(DefaultAnnotation.t) => {
      MultiHole(l);
    };
  };

  module TypeProvenance = {
    let syn_switch = (): type_provenance(DefaultAnnotation.t) => {
      SynSwitch;
    };
    let hole = (h): type_provenance(DefaultAnnotation.t) => {
      Hole(h);
    };
    let internal = (): type_provenance(DefaultAnnotation.t) => {
      Internal;
    };
  };
};

module UnitGrammar =
  Factory({
    type t = unit;
    let default_value = () => ();
  });
