open Util;

/* Collects `FloatUtil.bits` of every float literal reachable from a statics
   memo key, consing onto an accumulator: a read-only fold, so it allocates
   one cons cell per float and nothing per syntax node.

   Each visitor matches every constructor of its sort with no wildcard, so a
   new constructor (possibly with a float inside) is a compile error here
   rather than a silently skipped subtree. Constructors with no subterms are
   grouped in or-patterns. */

let atom = (acc, a: Atom.t) =>
  switch (a) {
  | Float(x) => [FloatUtil.bits(x), ...acc]
  | Int(_)
  | SInt(_)
  | Nat(_)
  | Bool(_)
  | String(_) => acc
  };

let opt = (f, acc, o) =>
  switch (o) {
  | Some(x) => f(acc, x)
  | None => acc
  };

let list = (f, acc, l) => List.fold(l, ~init=acc, ~f);

let rec exp = (acc, e: TermBase.exp_t) =>
  switch (e.term) {
  | Atom(a) => atom(acc, a)
  | Invalid(_)
  | EmptyHole
  | Deferral(_)
  | Undefined
  | Label(_)
  | ExplicitNonlabel
  | LivelitName(_)
  | Var(_)
  | BuiltinFun(_) => acc
  /* DrvGrammar has no float payloads (its `NumLit` holds an int), so a
     quoted derivation holds no float literal. */
  | DrvQuote(_, _) => acc
  | MultiHole(l) => list(any, acc, l)
  | DynamicErrorHole(e, _)
  | ProofObject(e)
  | Test(e)
  | Parens(e)
  | Projector(_, e)
  | UnOp(_, e) => exp(acc, e)
  | ListLit(l)
  | Tuple(l) => list(exp, acc, l)
  | Constructor(_, t) => opt(opt(typ), acc, t)
  | Fun(p, e, t, _) => opt(typ, exp(pat(acc, p), e), t)
  | TypFun(tp, e, _) => exp(tpat(acc, tp), e)
  | TupLabel(e1, e2)
  | Dot(e1, e2)
  | Seq(e1, e2)
  | HintedTest(e1, e2)
  | Cons(e1, e2)
  | ListConcat(e1, e2)
  | Ap(_, e1, e2)
  | BinOp(_, e1, e2)
  | TupleExtension(e1, e2) => exp(exp(acc, e1), e2)
  | Let(p, e1, e2)
  | Theorem(p, e1, e2) => exp(exp(pat(acc, p), e1), e2)
  | Forall(p, e) => exp(pat(acc, p), e)
  | FixF(p, e, env) => opt(environment, exp(pat(acc, p), e), env)
  | TyAlias(tp, t, e) => exp(typ(tpat(acc, tp), t), e)
  | Use(t, e) => exp(typ(acc, t), e)
  | TypAp(e, t)
  | Asc(e, t) => typ(exp(acc, e), t)
  | DeferredAp(e, l) => list(exp, exp(acc, e), l)
  | If(e1, e2, e3) => exp(exp(exp(acc, e1), e2), e3)
  | Filter(k, e) => exp(stepper_filter_kind(acc, k), e)
  | Closure(env, e) => exp(environment(acc, env), e)
  | Match(e, rules) => list(rule, exp(acc, e), rules)
  | Module(items) => list(mod_, acc, items)
  | ModuleExp(mp, e1, e2) => exp(exp(mpat(acc, mp), e1), e2)
  }
and rule = (acc, (p, e)) => exp(pat(acc, p), e)
and environment = (acc, env: Environment.t(TermBase.exp_t)) =>
  Environment.fold(((_, e), acc) => exp(acc, e), acc, env)
and pat = (acc, p: TermBase.pat_t) =>
  switch (p.term) {
  | Atom(a) => atom(acc, a)
  | Invalid(_)
  | EmptyHole
  | Wild
  | ExplicitNonlabel
  | Var(_)
  | Label(_) => acc
  | MultiHole(l) => list(any, acc, l)
  | ListLit(l)
  | Tuple(l) => list(pat, acc, l)
  | Constructor(_, t) => opt(opt(typ), acc, t)
  | Cons(p1, p2)
  | TupLabel(p1, p2)
  | Ap(p1, p2) => pat(pat(acc, p1), p2)
  | Parens(p)
  | Projector(_, p) => pat(acc, p)
  | Asc(p, t) => typ(pat(acc, p), t)
  }
and typ = (acc, t: TermBase.typ_t) =>
  switch (t.term) {
  | Unknown(prov) => type_provenance(acc, prov)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | ExplicitNonlabel
  | Label(_) => acc
  | List(t)
  | Parens(t)
  | Projector(_, t) => typ(acc, t)
  | Arrow(t1, t2)
  | TupLabel(t1, t2)
  | ProdProjection(t1, t2)
  | ProdExtension(t1, t2) => typ(typ(acc, t1), t2)
  | Sum(m) => list(variant, acc, m)
  | Prod(l) => list(typ, acc, l)
  | Rec(tp, t)
  | Poly(tp, t) => typ(tpat(acc, tp), t)
  | ProofOf(e) => exp(acc, e)
  | Sig(l) => list(sig_, acc, l)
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
  }
and mod_ = (acc, m: TermBase.mod_t) =>
  switch (m.term) {
  | Invalid(_)
  | EmptyHole => acc
  | MultiHole(l) => list(any, acc, l)
  | ModLet(p, e) => exp(pat(acc, p), e)
  | ModType(tp, t) => typ(tpat(acc, tp), t)
  | ModExp(e) => exp(acc, e)
  | ModuleMod(mp, e) => exp(mpat(acc, mp), e)
  }
and sig_ = (acc, s: TermBase.sig_t) =>
  switch (s.term) {
  | Invalid(_)
  | EmptyHole => acc
  | MultiHole(l) => list(any, acc, l)
  | SigLet(p) => pat(acc, p)
  | SigType(tp, t) => typ(tpat(acc, tp), t)
  }
and mpat = (acc, mp: TermBase.mpat_t) =>
  switch (mp.term) {
  | Invalid(_)
  | EmptyHole
  | Var(_) => acc
  | MultiHole(l) => list(any, acc, l)
  | Asc(mp, t) => typ(mpat(acc, mp), t)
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
  | MPat(mp) => mpat(acc, mp)
  /* As for `DrvQuote` above: no float payloads in DrvGrammar. */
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
  | SynSwitch
  | Internal => acc
  | Hole(Invalid(_) | EmptyHole) => acc
  | Hole(MultiHole(l)) => list(any, acc, l)
  };

let ctx_entry = (acc, entry: Ctx.entry) =>
  switch (entry) {
  | VarEntry({ typ: t, _ })
  | ConstructorEntry({ typ: t, _ }) => typ(acc, t)
  | TVarEntry({ kind: Singleton(t), _ }) => typ(acc, t)
  | TVarEntry({ kind: Abstract, _ }) => acc
  | LivelitEntry({
      model_t,
      model_default,
      expansion_t,
      action_t,
      name: _,
      id: _,
      expand: _,
      update: _,
      view: _,
      size: _,
    }) =>
    typ(typ(exp(typ(acc, model_t), model_default), expansion_t), action_t)
  };

let ctx = (acc, ctx: Ctx.t) => list(ctx_entry, acc, ctx.entries);

let of_key = (~ana: TermBase.typ_t, ~ctx as c: Ctx.t, e: TermBase.exp_t) =>
  exp(ctx(typ([], ana), c), e);
