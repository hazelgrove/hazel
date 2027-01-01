open Util;

/* Collects `FloatUtil.bits` of every float literal reachable from a statics
   memo key, consing onto an accumulator: a read-only fold, so it allocates
   one cons cell per float and nothing per syntax node.

   Each visitor matches every constructor of its sort with no wildcard, so a
   new constructor (possibly with a float inside) is a compile error here
   rather than a silently skipped subtree. Constructors with no subterms are
   grouped in or-patterns.

   Environments are persistent lists whose bindings hold closures over
   earlier suffixes of the same list, so walking every closure's environment
   in full re-walks the shared suffixes: a chain of n closures, each over the
   environment holding the previous one, costs 2^n. So each environment node
   is walked at most once per key: `seen` maps an env node's id to the nodes
   already walked with that id (compared by physical identity, so a
   structurally equal but unshared copy, or one that reuses an id, is still
   walked), and reaching a walked node again stops there, as its whole
   `prev_env` suffix has been walked too. Every env node reached also leaves
   an entry in `envs` (-1 if walked, else the index of the walk that covered
   it), so two keys that share differently get different `envs` and so never
   alias, and keys with equal `envs` take the same path and so get `bits`
   aligned float for float. */

type acc = {
  bits: list(int64),
  envs: list(int),
  walked: int,
  seen: Id.Map.t(list((Environment.t(TermBase.exp_t), int))),
  seen_typs: lazy_t(ObjectTable.t(TermBase.typ_t, int)),
  seen_parts: lazy_t(ObjectTable.t(Known.parts, int)),
};

type t = {
  bits: list(int64),
  envs: list(int),
};

let atom = (acc: acc, a: Atom.t) =>
  switch (a) {
  | Float(x) => {
      ...acc,
      bits: [FloatUtil.bits(x), ...acc.bits],
    }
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

/* The trace distinguishes two occurrences of a part from two copies
   with different literals. Types and Known parts share one numbering. */
let once = (table, visit, acc: acc, node) => {
  let seen = Lazy.force(table);
  switch (ObjectTable.find(seen, node)) {
  | Some(k) => {
      ...acc,
      envs: [k, ...acc.envs],
    }
  | None =>
    ObjectTable.set(seen, node, acc.walked);
    visit(
      {
        ...acc,
        envs: [(-1), ...acc.envs],
        walked: acc.walked + 1,
      },
      node,
    );
  };
};

let rec exp = (acc, e: TermBase.exp_t) =>
  switch (e.term) {
  | Atom(a) => atom(acc, a)
  | Invalid(_)
  | EmptyHole
  | Deferral(_)
  | Undefined
  | LabelLit(_)
  | LivelitName(_)
  | Var(_)
  | BuiltinFun(_) => acc
  /* DrvGrammar has no float payloads (its `NumLit` holds an integer), so a
     quoted derivation holds no float literal. */
  | DrvQuote(_, _) => acc
  | MultiHole(l) => list(any, acc, l)
  | DynamicErrorHole(e, _)
  | Test(e)
  | Parens(e)
  | Projector(_, e)
  | UnOp(_, e) => exp(acc, e)
  | ListLit((l, t)) => typ(list(exp, acc, l), t)
  | Tuple(l) => list(tuple_entry(exp), acc, l)
  | Constructor(_, t) => opt(opt(typ), acc, t)
  | Fun(p, e, t, _) => opt(typ, exp(pat(acc, p), e), t)
  | TypFun(tp, e, _) => exp(tpat(acc, tp), e)
  | Dot(e, l) => label(exp(acc, e), l)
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
  | FixF(p, e, env) => opt(environment, exp(pat(acc, p), e), env)
  | TyAlias(tp, t, e) => exp(typ(tpat(acc, tp), t), e)
  | Use(t, e) => exp(typ(acc, t), e)
  | TypAp(e, t)
  | Asc(e, t) => typ(exp(acc, e), t)
  | DeferredAp(e, l) => list(tuple_entry(exp), exp(acc, e), l)
  | If(e1, e2, e3) => exp(exp(exp(acc, e1), e2), e3)
  | Filter(k, e) => exp(stepper_filter_kind(acc, k), e)
  | Closure(env, e) => exp(environment(acc, env), e)
  | Match(e, rules) => list(rule, exp(acc, e), rules)
  | Module(items) => list(mod_, acc, items)
  | ModuleExp(mp, e1, e2) => exp(exp(mpat(acc, mp), e1), e2)
  }
and rule = (acc, (p, e)) => exp(pat(acc, p), e)
and tuple_entry
    :
        'e.
        ((acc, 'e) => acc, acc, Grammar.tuple_entry(IdTagged.IdTag.t, 'e)) =>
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
and environment = (acc: acc, env: Environment.t(TermBase.exp_t)) =>
  switch (env) {
  | Empty => acc
  | E({ id, binding: (_, e), prev_env, cached_search_tree: _ })
  | Fact({ id, fact: (_, e), prev_env, cached_search_tree: _ }) =>
    switch (
      List.find(Id.Map.find_multi(acc.seen, id), ~f=((walked, _)) =>
        phys_equal(walked, env)
      )
    ) {
    | Some((_, k)) => {
        ...acc,
        envs: [k, ...acc.envs],
      }
    | None =>
      let acc = {
        ...acc,
        envs: [(-1), ...acc.envs],
        walked: acc.walked + 1,
        seen: Id.Map.add_multi(acc.seen, ~key=id, ~data=(env, acc.walked)),
      };
      environment(exp(acc, e), prev_env);
    }
  }
and pat = (acc, p: TermBase.pat_t) =>
  switch (p.term) {
  | Atom(a) => atom(acc, a)
  | Invalid(_)
  | EmptyHole
  | Wild
  | Var(_)
  | LabelLit(_) => acc
  | MultiHole(l) => list(any, acc, l)
  | ListLit(l) => list(pat, acc, l)
  | Tuple(l) => list(tuple_entry(pat), acc, l)
  | Qualified(e, l) => label(exp(acc, e), l)
  | Constructor(_, t) => opt(opt(typ), acc, t)
  | TypeParams(p, tp) => tpat(pat(acc, p), tp)
  | Cons(p1, p2)
  | Ap(p1, p2) => pat(pat(acc, p1), p2)
  | Parens(p)
  | Projector(_, p) => pat(acc, p)
  | Asc(p, t) => typ(pat(acc, p), t)
  }
/* Only an expression in a type holds a float. Most types have none, and can be
   huge, with one object in many places; those that do can still share objects
   as a DAG, so each walked type object is recorded once like an env node. */
and typ = (acc, t: TermBase.typ_t) =>
  if (!TermBase.holds_other_terms(t)) {
    acc;
  } else {
    once(acc.seen_typs, typ_with_terms, acc, t);
  }
and typ_with_terms = (acc, t: TermBase.typ_t) =>
  switch (Typ.written_term(t)) {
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
  | Path(Literal(a)) => atom(acc, a)
  | Path(This) => acc
  | Path(Hidden({ typ: t, known: k, _ })) => known(typ(acc, t), k)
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
  | Nonrec(head) => tpat(acc, head)
  | Param(head, params) => list(tpat, tpat(acc, head), params)
  | Tuple(l) => list(tpat, acc, l)
  }
and mod_ = (acc, m: TermBase.mod_t) =>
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
  | Erased(t) => typ(acc, t)
  | Dynamic
  | SynSwitch
  | Internal => acc
  | Hole(Invalid(_) | EmptyHole) => acc
  | Hole(MultiHole(l)) => list(any, acc, l)
  }
and known = (acc, { at, parts }: Known.t) => {
  let acc = opt(typ, acc, at);
  phys_equal(parts, Nothing)
    ? acc : once(acc.seen_parts, known_parts, acc, parts);
}
and known_parts = (acc, parts: Known.parts) =>
  switch (parts) {
  | Nothing => acc
  | Entries(ks) => list(known, acc, ks)
  | Members(ks) => list((acc, (_, k)) => known(acc, k), acc, ks)
  | Result(k)
  | Elements(k) => known(acc, k)
  };

let ctx_entry = (acc, entry: Ctx.entry) =>
  switch (entry) {
  | TheoremEntry({ prop, _ }) => exp(acc, prop)
  | VarEntry({ typ: t, known: k, _ })
  | ConstructorEntry({ typ: t, known: k, _ }) => known(typ(acc, t), k)
  | TVarEntry({ kind: Singleton(t), _ }) => typ(acc, t)
  | TVarEntry({ kind: Abstract | Called(_), _ }) => acc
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

let collect = (f): t => {
  let init = {
    bits: [],
    envs: [],
    walked: 0,
    seen: Id.Map.empty,
    seen_typs: lazy(ObjectTable.create()),
    seen_parts: lazy(ObjectTable.create()),
  };
  let { bits, envs, walked: _, seen: _, seen_typs: _, seen_parts: _ } =
    f(init);
  {
    bits,
    envs,
  };
};

let of_key = (~ana: TermBase.typ_t, ~ctx as c: Ctx.t, e: TermBase.exp_t): t =>
  collect(init => exp(ctx(typ(init, ana), c), e));

/* A definition needs every field, including site ids, names and Known.
   Equality.syntactic_with_annotations ignores ids, and Poly.equal unfolds
   a shared pair of pairs as a tree. On js_of_ocaml a data block is an array
   including its tag. Compare each pair of blocks once, even within names
   and hidden paths. Object.is agrees with FloatUtil.same on zeros and NaNs.
   Opaque objects such as functions can only match themselves. */
let same_data = (a: 'a, b: 'a): bool => {
  Js_of_ocaml.Js.Unsafe.(
    fun_call(
      pure_js_expr(
        {|
    (function(a,b) {
      const pending = [a,b], seen = new Map();
      while (pending.length) {
        const y = pending.pop(), x = pending.pop();
        if (Object.is(x,y)) continue;
        if (!Array.isArray(x) || !Array.isArray(y) || x.length !== y.length) return 0;
        let matches = seen.get(x);
        if (!matches) seen.set(x, matches = new Set());
        if (matches.has(y)) continue;
        matches.add(y);
        for (let i = x.length - 1; i >= 0; --i) pending.push(x[i],y[i]);
      }
      return 1;
    })|},
      ),
      [|inject(a), inject(b)|],
    )
  );
};

let same = (walk, a, b) =>
  phys_equal(a, b)
  || (
    ObjectTable.on_js
      ? same_data(a, b)
      : Poly.equal(a, b)
        && Poly.equal(collect(walk(_, a)), collect(walk(_, b)))
  );

let same_entry = same(ctx_entry);
let same_type = same(typ);
let same_pat = same(pat);
let same_exp = same(exp);

let has_signed_zero = ({ bits, envs: _ }: t): bool =>
  List.exists(bits, ~f=b =>
    Int64.equal(b, FloatUtil.bits(0.0))
    || Int64.equal(b, FloatUtil.bits(-0.0))
  );
