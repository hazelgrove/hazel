/* Read-only fold over the core grammar. The callbacks choose which
   subtrees to enter and what to do with runtime metadata. */

module type Visitor = {
  type acc;
  let atom: (acc, Atom.t) => acc;
  /* Visit the expression before deciding whether to enter its children. */
  let enter: (acc, TermBase.exp_t) => bool;
  /* The visitor controls sharing of types and closure environments. */
  let typ: ((acc, TermBase.typ_t) => acc, acc, TermBase.typ_t) => acc;
  /* A visitor may need the identity of each shared part as well as its paths. */
  let known: ((acc, TermBase.typ_t) => acc, acc, Known.t) => acc;
  /* A selection can remember the owner it was checked against. */
  let selection: ((acc, TermBase.typ_t) => acc, acc, TermBase.label_t) => acc;
  let constructor:
    ((acc, TermBase.typ_t) => acc, acc, option(option(TermBase.typ_t))) =>
    acc;
  let environment:
    ((acc, TermBase.exp_t) => acc, acc, Environment.t(TermBase.exp_t)) => acc;
  /* A module may stop early. An individual item may also occur in a hole. */
  let items: ((acc, TermBase.mod_t) => acc, acc, list(TermBase.mod_t)) => acc;
  let item: (acc, TermBase.mod_t) => acc;
};

module Make = (F: Visitor) => {
  type acc = F.acc;
  let opt = (f, acc, o) =>
    switch (o) {
    | Some(x) => f(acc, x)
    | None => acc
    };

  let list = (f, acc, l) => List.fold(l, ~init=acc, ~f);

  let rec exp = (acc, e: TermBase.exp_t) =>
    if (!F.enter(acc, e)) {
      acc;
    } else {
      switch (e.term) {
      | Atom(a) => F.atom(acc, a)
      | Invalid(_)
      | EmptyHole
      | Deferral(_)
      | Undefined
      | LabelLit(_)
      | LivelitName(_)
      | Var(_)
      | BuiltinFun(_) => acc
      /* Derivations have their own grammar, with no core terms or floats. */
      | DrvQuote(_, _) => acc
      | MultiHole(l) => list(any, acc, l)
      | DynamicErrorHole(e, _)
      | Test(e)
      | Parens(e)
      | Projector(_, e)
      | UnOp(_, e) => exp(acc, e)
      | ListLit((l, t)) => typ(list(exp, acc, l), t)
      | Tuple(l) => list(tuple_entry(exp), acc, l)
      | Constructor(_, t) => F.constructor(typ, acc, t)
      | Fun(p, e, t, _) => opt(typ, exp(pat(acc, p), e), t)
      | TypFun(tp, e, _) => exp(tpat(acc, tp), e)
      | Dot(e, l) => label(F.selection(typ, exp(acc, e), l), l)
      | Seq(e1, e2)
      | HintedTest(e1, e2)
      | Ap(_, e1, e2)
      | BinOp(_, e1, e2)
      | TupleExtension(e1, e2) => exp(exp(acc, e1), e2)
      | Cons(e1, e2, t)
      | ListConcat(e1, e2, t) => typ(exp(exp(acc, e1), e2), t)
      | Let(p, e1, e2) => exp(exp(pat(acc, p), e1), e2)
      | Theorem(h, e1, e2) => exp(exp(hyp(acc, h), e1), e2)
      | Forall(p, e) => exp(pat(acc, p), e)
      | FixF(p, e, env) =>
        opt(F.environment(exp), exp(pat(acc, p), e), env)
      | TyAlias(tp, t, e) => exp(typ(tpat(acc, tp), t), e)
      | Use(t, e) => exp(typ(acc, t), e)
      | TypAp(e, t)
      | Asc(e, t) => typ(exp(acc, e), t)
      | DeferredAp(e, l) => list(tuple_entry(exp), exp(acc, e), l)
      | If(e1, e2, e3) => exp(exp(exp(acc, e1), e2), e3)
      | Filter(k, e) => exp(stepper_filter_kind(acc, k), e)
      | Closure(env, e) => exp(F.environment(exp, acc, env), e)
      | Match(e, rules) => list(rule, exp(acc, e), rules)
      | Module(items) => F.items(mod_, acc, items)
      | ModuleExp(mp, e1, e2) => exp(exp(mpat(acc, mp), e1), e2)
      };
    }
  and rule = (acc, (p, e)) => exp(pat(acc, p), e)
  and tuple_entry
      :
          'e.
          (
            (acc, 'e) => acc,
            acc,
            Grammar.tuple_entry(IdTagged.IdTag.t, 'e)
          ) =>
          acc
         =
      (f, acc, entry) =>
    switch (entry) {
    | Labeled(_, l, v) => f(label(acc, l), v)
    | Unlabeled(v) => f(acc, v)
    }
  and label = (acc, l: TermBase.label_t) =>
    switch (l.term) {
    | Invalid(_)
    | EmptyHole
    | Label(_)
    | ExplicitNonlabel => acc
    | MultiHole(l) => list(any, acc, l)
    }
  and pat = (acc, p: TermBase.pat_t) =>
    switch (p.term) {
    | Atom(a) => F.atom(acc, a)
    | Invalid(_)
    | EmptyHole
    | Wild
    | Var(_)
    | LabelLit(_) => acc
    | MultiHole(l) => list(any, acc, l)
    | ListLit(l) => list(pat, acc, l)
    | Tuple(l) => list(tuple_entry(pat), acc, l)
    | Qualified(e, l) => label(exp(acc, e), l)
    | Constructor(_, t) => F.constructor(typ, acc, t)
    | TypeParams(p, tp) => tpat(pat(acc, p), tp)
    | Cons(p1, p2)
    | Ap(p1, p2) => pat(pat(acc, p1), p2)
    | Parens(p)
    | Projector(_, p) => pat(acc, p)
    | Asc(p, t) => typ(pat(acc, p), t)
    }
  and typ = (acc, t) => F.typ(typ_with_terms, acc, t)
  and typ_with_terms = (acc, t: TermBase.typ_t) =>
    switch (t.term) {
    | Unknown(prov) => type_provenance(acc, prov)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | Deferral
    | TypeMember(_)
    | Label(_) => acc
    | List(t)
    | Parens(t)
    | Projector(_, t) => typ(acc, t)
    | Arrow(t1, t2)
    | TypParamAp(t1, t2)
    | ProdExtension(t1, t2) => typ(typ(acc, t1), t2)
    | Path(Select(t, _, l))
    | ProdProjection(t, l) => label(typ(acc, t), l)
    | Path(Literal(a)) => F.atom(acc, a)
    | Path(This) => acc
    | Path(Hidden({ typ: t, known, _ })) =>
      F.known(typ, typ(acc, t), known)
    | Path(Call(p, t) | Instantiate(p, t) | Narrow(p, t)) =>
      typ(typ(acc, p), t)
    | Sum(m) => list(variant, acc, m)
    | Prod(l) => list(tuple_entry(typ), acc, l)
    | TypTuple(l) => list(typ, acc, l)
    | TypAbs(tp, t)
    | Rec(tp, t)
    | Poly(tp, t) => typ(tpat(acc, tp), t)
    | Sig(s) => list(sig_, acc, Sig.items(s))
    }
  and variant = (acc, v: ConstructorMap.variant(TermBase.typ_t)) =>
    switch (v) {
    | Variant(_, _, t) => opt(typ, acc, t)
    | BadEntry(t) => typ(acc, t)
    }
  and tpat = (acc, tp: TermBase.tpat_t) =>
    switch (tp.term) {
    | Invalid(_)
    | EmptyHole
    | Var(_) => acc
    | MultiHole(l) => list(any, acc, l)
    | Parens(tp) => tpat(acc, tp)
    | Param(head, params) => list(tpat, tpat(acc, head), params)
    | Tuple(l) => list(tpat, acc, l)
    }
  and mod_ = (acc, m: TermBase.mod_t) => {
    let acc = F.item(acc, m);
    let acc = list((a, (_, t)) => typ(a, t), acc, Mod.exported(m));
    switch (m.term) {
    | Invalid(_)
    | EmptyHole => acc
    | MultiHole(l) => list(any, acc, l)
    | ModLet(p, e)
    | ModRenamed(_, p, e) => exp(pat(acc, p), e)
    | ModType(tp, t) => typ(tpat(acc, tp), t)
    | ModExp(e) => exp(acc, e)
    | ModuleMod(mp, e) => exp(mpat(acc, mp), e)
    | ModVal(_, e) => exp(acc, e)
    };
  }
  and sig_ = (acc, s: TermBase.sig_t) =>
    switch (s.term) {
    | Invalid(_)
    | EmptyHole => acc
    | MultiHole(l) => list(any, acc, l)
    | SigHole(xs, args) => typ(list(any, acc, xs), args)
    | SigLet(p) => pat(acc, p)
    | SigType(tp, None) => tpat(acc, tp)
    | SigType(tp, Some(t)) => typ(tpat(acc, tp), t)
    | SigModule(mp) => mpat(acc, mp)
    }
  and mpat = (acc, mp: TermBase.mpat_t) =>
    switch (mp.term) {
    | Invalid(_)
    | EmptyHole
    | Var(_) => acc
    | MultiHole(l) => list(any, acc, l)
    | Arguments(mp, p) => pat(mpat(acc, mp), p)
    | TypeParams(mp, tp) => tpat(mpat(acc, mp), tp)
    | Asc(mp, t) => typ(mpat(acc, mp), t)
    }
  and hyp = (acc, h: TermBase.hyp_t) =>
    switch (h.term) {
    | Invalid(_)
    | EmptyHole
    | Var(_) => acc
    | MultiHole(l) => list(any, acc, l)
    }
  and rul = (acc, r: TermBase.rul_t) =>
    switch (r.term) {
    | Invalid(_) => acc
    | MultiHole(l) => list(any, acc, l)
    | Rules(e, rules) => list(rule, exp(acc, e), rules)
    }
  and any = (acc, a: TermBase.any_t) =>
    switch (a) {
    | Exp(e) => exp(acc, e)
    | Pat(p) => pat(acc, p)
    | Typ(t) => typ(acc, t)
    | TPat(tp) => tpat(acc, tp)
    | Rul(r) => rul(acc, r)
    | Mod(m) => mod_(acc, m)
    | Sig(s) => sig_(acc, s)
    | Hyp(h) => hyp(acc, h)
    | MPat(mp) => mpat(acc, mp)
    | Label(l) => label(acc, l)
    | Drv(_)
    | Any () => acc
    }
  and stepper_filter_kind = (acc, k: TermBase.stepper_filter_kind_t) =>
    switch (k) {
    | Filter({ pat, act: _ }) => exp(acc, pat)
    | Residue(_, _) => acc
    }
  and type_provenance = (acc, prov: TermBase.type_provenance) =>
    switch (prov) {
    | Erased(t) => typ(acc, t)
    | SynSwitch
    | Internal => acc
    | Hole(Invalid(_) | EmptyHole) => acc
    | Hole(MultiHole(l)) => list(any, acc, l)
    };
};
