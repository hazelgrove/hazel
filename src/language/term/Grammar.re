open Util;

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
type wildcard =
  | AnyExp
  | AnyValue;

[@deriving (show({with_path: false}), sexp, yojson, eq)]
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
  | Hyp(hyp_t('a))
  | Proof(proof_t('a))
  | PRul(prul_t('a))
  | Any(unit)
and exp_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | DynamicErrorHole(exp_t('a), InvalidOperationError.t)
  | Deferral(deferral_position_t)
  | Wildcard(wildcard)
  | Undefined
  | Atom(Atom.t)
  | DrvQuote(DrvGrammar.any_t('a), DrvSort.t)
  | ListLit(list(exp_t('a)))
  /* The type double-option field of this constructor is required to assign the correct
     statics to constructors after evaluation. In dynamic expressions `Some(None)` means
     that it is a free constructor, while Some(Some(t)) means it has type t. In user expressions
     this field is None.*/
  | Constructor(string, option(option(typ_t('a))))
  | Fun(pat_t('a), exp_t('a), option(typ_t('a)), option(Var.t)) // typ_t field is only used to display types in results
  | TypFun(tpat_t('a), exp_t('a), option(Var.t))
  | Tuple(list(exp_t('a)))
  | Label(string)
  | ExplicitNonlabel
  | TupLabel(exp_t('a), exp_t('a))
  | Dot(exp_t('a), exp_t('a))
  | LivelitName(string)
  | Var(Var.t)
  | Let(pat_t('a), exp_t('a), exp_t('a))
  | Theorem(hyp_t('a), exp_t('a), proof_t('a), exp_t('a))
  /* `explore <exp> end`: a stepper on <exp> with no target, whose steps
   * are written as `explore <exp> proof <steps> end`. Without the
   * `proof` the steps are an empty hole, whose id `Explore.proof_id`
   * derives from the explore's. Evaluates to `()`. */
  | Explore(exp_t('a), proof_t('a))
  | Forall(pat_t('a), exp_t('a))
  | Exists(pat_t('a), exp_t('a))
  | FixF(pat_t('a), exp_t('a), option(Environment.t(exp_t('a))))
  | TyAlias(tpat_t('a), typ_t('a), exp_t('a))
  | Use(typ_t('a), exp_t('a))
  | Ap(Operators.ap_direction, exp_t('a), exp_t('a))
  | TypAp(exp_t('a), typ_t('a))
  | DeferredAp(exp_t('a), list(exp_t('a)))
  | If(exp_t('a), exp_t('a), exp_t('a))
  | Seq(exp_t('a), exp_t('a))
  | Test(exp_t('a))
  | HintedTest(exp_t('a), exp_t('a))
  | Filter(stepper_filter_kind_t('a), exp_t('a))
  | Closure([@show.opaque] Environment.t(exp_t('a)), exp_t('a))
  | Parens(exp_t('a)) // (
  | Projector(projector_data, exp_t('a))
  | Cons(exp_t('a), exp_t('a))
  | ListConcat(exp_t('a), exp_t('a))
  | UnOp(Operators.op_un, exp_t('a))
  /* `!!e`, "e is standard": e evaluates to a value whose parts are
   * standard, and a function is standard when it gives a standard result
   * on every standard argument. A Bool whatever e's type; never `false`. */
  | Standard(exp_t('a))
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
  | ExplicitNonlabel
  | Atom(Atom.t)
  | ListLit(list(pat_t('a)))
  | Constructor(string, option(option(typ_t('a)))) // see comment on constructor expressions
  | Cons(pat_t('a), pat_t('a))
  /* `p + 1` matches n when `p` matches n - 1, and for a Nat only when
     n >= 1. One side must fold to a number literal: see `Pat.Addition`. */
  | Add(pat_t('a), pat_t('a))
  | Var(Var.t)
  | Tuple(list(pat_t('a)))
  | Label(string)
  | TupLabel(pat_t('a), pat_t('a))
  | Parens(pat_t('a))
  | Projector(projector_data, pat_t('a))
  | Ap(pat_t('a), pat_t('a))
  | Asc(pat_t('a), typ_t('a))
  /* `p !! h`: in a proof's `forall` step, the binder `p` with `h` naming
   * the fact that it is standard, `!!p`. */
  | Standard(pat_t('a), pat_t('a))
and pat_t('a) = Annotated.t(pat_term('a), 'a)
and typ_term('a) =
  | Unknown(type_provenance('a))
  | Atom(Atom.cls)
  | DrvQuoteTy(DrvSort.t)
  | Var(TyVar.t)
  | List(typ_t('a))
  | Arrow(typ_t('a), typ_t('a))
  | Sum(ConstructorMap.t(typ_t('a)))
  | Prod(list(typ_t('a)))
  | ExplicitNonlabel
  | Label(string)
  | TupLabel(typ_t('a), typ_t('a))
  | Parens(typ_t('a))
  | Projector(projector_data, typ_t('a))
  | Rec(tpat_t('a), typ_t('a))
  | Poly(tpat_t('a), typ_t('a))
  | ProdProjection(typ_t('a), typ_t('a))
  | ProdExtension(typ_t('a), typ_t('a))
  | Sig(list(sig_t('a)))
and typ_t('a) = Annotated.t(typ_term('a), 'a)
and tpat_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | Var(TyVar.t)
and tpat_t('a) = Annotated.t(tpat_term('a), 'a)
and rul_term('a) =
  | Invalid(string)
  | MultiHole(list(any_t('a)))
  | Rules(exp_t('a), list((pat_t('a), exp_t('a))))
and rul_t('a) = Annotated.t(rul_term('a), 'a)
and prul_term('a) =
  | Invalid(string)
  | MultiHole(list(any_t('a)))
  // Scrutinee + (pattern, proof-body) cases, as the child of `induction`.
  | ProofRules(exp_t('a), list((pat_t('a), proof_t('a))))
and prul_t('a) = Annotated.t(prul_term('a), 'a)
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
and sig_t('a) = Annotated.t(sig_term('a), 'a)
and mpat_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | Var(Var.t)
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
and proof_term('a) =
  | Invalid(string)
  | EmptyHole
  | MultiHole(list(any_t('a)))
  | Seq(proof_t('a), proof_t('a))
  /* `( <proof> )`: grouping only, which the checker, statics and
   * stepper all look through. It delimits a wrapping form like
   * `forall x => ...` inside a larger proof, such as the left of a `;`. */
  | Parens(proof_t('a))
  /* The rewrite steps act at the root of the incoming goal; `Focus`
   * points them at a subterm.
   *
   * `rewrite <fact> end` rewrites with a rule in scope, and
   * `rewriteleft <fact> end` with it right to left. `instantiation` is
   * the optional `with <var> = <exp>` clause: an explicit instantiation
   * of one of the cited rule's binders, seeded into the match context
   * before matching. One binding per step. */
  | AxiomStep({
      direction: Direction.t,
      equality: exp_t('a),
      instantiation: option((exp_t('a), exp_t('a))),
    })
  /* `algebra <replacement> end`: replace the goal with an expression Z3
   * finds equal to it. */
  | AlgebriteStep(exp_t('a))
  /* `step`: one evaluation step at the root, a rewrite whose replacement
   * is computed. The checker takes the step function as a parameter. */
  | EvalStep
  /* `evaluate`: steps at the root and inside, as the evaluator does,
   * until none applies. */
  | Evaluate
  /* `at <selector> do <proof> end`, or `at <selector> index 1 do ...`:
   * check <proof> against one occurrence of <selector> in the goal, and
   * put its result back in place of that occurrence. The selector may use
   * the wildcards `$e` and `$v`, as a stepper filter does. `index` counts matches from 0,
   * left to right; without one the first match (index 0) is meant. It
   * is annotated like a term, so its token keeps its id and whitespace. */
  | Focus({
      index: option(Annotated.t(int, 'a)),
      selector: exp_t('a),
      body: proof_t('a),
    })
  /* `cases <exp> | ... end`: case analysis. Each case gets the case
   * equation `<exp> == <pat>`, named `case_eq`, which shadows any
   * enclosing one; a nested split keeps an outer equation citable with
   * `alias h = case_eq =>` before it. */
  | Cases(exp_t('a), list((pat_t('a), proof_t('a))))
  /* `induction <exp> | ... end`: structural induction. Each case gets an
   * inductive hypothesis `ih_<var>` per recursive position and no case
   * equation; a computed `<exp>` is first generalized to a fresh
   * variable. */
  | Induction(exp_t('a), list((pat_t('a), proof_t('a))))
  | Forall(pat_t('a), proof_t('a))
  /* `assume <name> = <exp> => <proof>`: with goal `<exp> ==> G`,
   * hypothesize `<exp>` as the fact <name> and prove `G`. The hypothesis
   * shadows an enclosing one of the same name. */
  | Assume(exp_t('a), hyp_t('a), proof_t('a))
  /* `alias <name> = <fact> => <proof>`: name a fact already in scope.
   * Resolves <fact> as `revert` does (by name, or by spelling out the
   * proposition) and makes the same proposition citable as <name> in the
   * sub-proof. It assumes nothing new and leaves the goal alone; it lets
   * a fact stay citable after a hypothesis of the same name shadows it.
   * An unresolvable <fact> is marked `UnknownFactReverted`, and a theorem
   * about a variable rebound since it was stated `CitesCaptured`. */
  | Alias(hyp_t('a), exp_t('a), proof_t('a))
  /* `generalize x => <proof>`: re-quantify the in-scope variable `x`, so
   * the sub-proof's goal is `forall x -> G`. Used before `induction` to get
   * quantified induction hypotheses. */
  | Generalize(exp_t('a), proof_t('a))
  /* `witness <exp> => <proof>`: with goal `exists x -> P`, prove
   * `P[<exp>/x]`. The step needs `<exp>` standard. */
  | Witness(exp_t('a), proof_t('a))
  /* `obtain <x> with <name> = <fact> => <proof>`: with the fact
   * `exists y -> P` in scope, prove the goal for a fresh `x` given `P[x/y]`
   * as the fact <name>. `x` must not occur in the goal or the fact. */
  | Obtain(pat_t('a), hyp_t('a), exp_t('a), proof_t('a))
  /* `revert <exp> => <proof>`: move an in-scope fact back into the goal,
   * the converse of `assume`. With goal `G` and in-scope fact `F`, the
   * sub-proof's goal is `F ==> G`. No obligation: `F` holds here, so
   * `(F ==> G) == G` under the Kleene reading.
   *
   * With the optional `with <var> = <exp>` clause, the fact must be
   * quantified, and the antecedent is the fact instantiated at `exp`. */
  | Revert(exp_t('a), option((exp_t('a), exp_t('a))), proof_t('a))
  /* `have <name> = <exp> proof <subproof> => <body>`: forward
   * reasoning, i.e. `assume` with a proof attached. The subproof's goal
   * is <exp>, and <body> can cite <exp> as <name>. Until the subproof
   * closes, the `have` carries the obligation for <exp>. */
  | Have(exp_t('a), hyp_t('a), proof_t('a), proof_t('a))
and proof_t('a) = Annotated.t(proof_term('a), 'a)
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


let rec map_exp_annotation: type a b. (a => b, exp_t(a)) => exp_t(b) =
  (f, e) => (
    {
      let (term, annotation) = (e.term, e.annotation);
      let new_annotation: b = f(annotation);
      let term: exp_term(b) =
        switch (term) {
        | Invalid(s) => Invalid(s)
        | EmptyHole => EmptyHole
        | MultiHole(l) =>
          MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
        | DynamicErrorHole(e, err) =>
          DynamicErrorHole(map_exp_annotation(f, e), err)
        | Deferral(pos) => Deferral(pos)
        | Wildcard(w) => Wildcard(w)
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
        | Theorem(p, e1, pf, e2) =>
          Theorem(
            map_hyp_annotation(f, p),
            map_exp_annotation(f, e1),
            map_proof_annotation(f, pf),
            map_exp_annotation(f, e2),
          )
        | Explore(e, pf) =>
          Explore(map_exp_annotation(f, e), map_proof_annotation(f, pf))
        | Forall(p, e) =>
          Forall(map_pat_annotation(f, p), map_exp_annotation(f, e))
        | Exists(p, e) =>
          Exists(map_pat_annotation(f, p), map_exp_annotation(f, e))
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
        | Standard(e) => Standard(map_exp_annotation(f, e))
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
    }:
      exp_t(b)
  )

and map_any_annotation: 'a 'b. ('a => 'b, any_t('a)) => any_t('b) =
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
    | Hyp(h) => Hyp(map_hyp_annotation(f, h))
    | Proof(p) => Proof(map_proof_annotation(f, p))
    | PRul(r) => PRul(map_prul_annotation(f, r))
    | Any(_) => Any()
    };
  }
and map_proof_annotation: 'a 'b. ('a => 'b, proof_t('a)) => proof_t('b) =
  (f, e) => {
    let annotation = f(e.annotation);
    let exp = map_exp_annotation(f);
    let pat = map_pat_annotation(f);
    let hyp = map_hyp_annotation(f);
    let proof = map_proof_annotation(f);
    let inst = Option.map(~f=((v, i)) => (exp(v), exp(i)));
    {
      term:
        switch (e.term) {
        | Invalid(s) => Invalid(s)
        | EmptyHole => EmptyHole
        | MultiHole(l) => MultiHole(List.map(~f=map_any_annotation(f), l))
        | Seq(p1, p2) => Seq(proof(p1), proof(p2))
        | Parens(p) => Parens(proof(p))
        | AxiomStep({direction, equality, instantiation}) =>
          AxiomStep({
            direction,
            equality: exp(equality),
            instantiation: inst(instantiation),
          })
        | AlgebriteStep(e) => AlgebriteStep(exp(e))
        | EvalStep => EvalStep
        | Evaluate => Evaluate
        | Focus({index, selector, body}) =>
          Focus({
            index:
              Option.map(
                ~f=
                  (o: Annotated.t(int, _)) =>
                    Annotated.{
                      term: o.term,
                      annotation: f(o.annotation),
                    },
                index,
              ),
            selector: exp(selector),
            body: proof(body),
          })
        | Cases(e, cases) =>
          Cases(
            exp(e),
            List.map(~f=((p, body)) => (pat(p), proof(body)), cases),
          )
        | Induction(e, cases) =>
          Induction(
            exp(e),
            List.map(~f=((p, body)) => (pat(p), proof(body)), cases),
          )
        | Forall(x, body) => Forall(pat(x), proof(body))
        | Assume(e, name, body) => Assume(exp(e), hyp(name), proof(body))
        | Alias(x, e, body) => Alias(hyp(x), exp(e), proof(body))
        | Generalize(e, body) => Generalize(exp(e), proof(body))
        | Witness(e, body) => Witness(exp(e), proof(body))
        | Obtain(x, h, e, body) =>
          Obtain(pat(x), hyp(h), exp(e), proof(body))
        | Revert(e, i, body) => Revert(exp(e), inst(i), proof(body))
        | Have(e, name, sub, body) =>
          Have(exp(e), hyp(name), proof(sub), proof(body))
        },
      annotation,
    };
  }
and map_pat_annotation: 'a 'b. ('a => 'b, pat_t('a)) => pat_t('b) =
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
        | Add(p1, p2) =>
          Add(map_pat_annotation(f, p1), map_pat_annotation(f, p2))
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
        | Standard(p, h) =>
          Standard(map_pat_annotation(f, p), map_pat_annotation(f, h))
        },
      annotation: new_annotation,
    };
  }
and map_typ_annotation: 'a 'b. ('a => 'b, typ_t('a)) => typ_t('b) =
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
        },
      annotation: new_annotation,
    };
  }
and map_rul_annotation: 'a 'b. ('a => 'b, rul_t('a)) => rul_t('b) =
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
and map_prul_annotation: 'a 'b. ('a => 'b, prul_t('a)) => prul_t('b) =
  (f, e) => {
    let (term, annotation) = (e.term, e.annotation);
    let new_annotation = f(annotation);
    {
      term:
        switch (term) {
        | Invalid(s) => Invalid(s)
        | MultiHole(l) =>
          MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
        | ProofRules(e, l) =>
          ProofRules(
            map_exp_annotation(f, e),
            List.map(
              ~f=
                ((p, pr)) =>
                  (map_pat_annotation(f, p), map_proof_annotation(f, pr)),
              l,
            ),
          )
        },
      annotation: new_annotation,
    };
  }
and map_mod_annotation: 'a 'b. ('a => 'b, mod_t('a)) => mod_t('b) =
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
and map_sig_annotation: 'a 'b. ('a => 'b, sig_t('a)) => sig_t('b) =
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
and map_hyp_annotation: 'a 'b. ('a => 'b, hyp_t('a)) => hyp_t('b) =
  (f, h) => {
    term:
      switch (h.term) {
      | Invalid(s) => Invalid(s)
      | EmptyHole => EmptyHole
      | MultiHole(l) => MultiHole(List.map(~f=map_any_annotation(f), l))
      | Var(v) => Var(v)
      },
    annotation: f(h.annotation),
  }
and map_stepper_filter_kind_annotation:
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

and map_type_provenance_annotation:
  'a 'b.
  ('a => 'b, type_provenance('a)) => type_provenance('b)
 =
  (f, e) => {
    switch (e) {
    | SynSwitch => SynSwitch
    | Hole(h) => Hole(map_type_hole_annotation(f, h))
    | Internal => Internal
    };
  }
and map_type_hole_annotation:
  'a 'b.
  ('a => 'b, type_hole('a)) => type_hole('b)
 =
  (f, e) => {
    switch (e) {
    | Invalid(s) => Invalid(s)
    | EmptyHole => EmptyHole
    | MultiHole(l) =>
      MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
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
  type hyp = hyp_t(DefaultAnnotation.t);
  type proof = proof_t(DefaultAnnotation.t);

  let default_annotation = ann =>
    Option.value(~default=DefaultAnnotation.default_value(), ann);
  module DrvGrammar = {
    let placeholder = (~ann=?, ()): DrvGrammar.any_t(DefaultAnnotation.t) =>
      DrvGrammar.Exp({
        term: DrvGrammar.Hole(Invalid("place_holder")),
        annotation: default_annotation(ann),
      });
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
    let wildcard = (~ann=?, w): exp_t(DefaultAnnotation.t) => {
      term: Wildcard(w),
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
    let list_lit = (~ann=?, l): exp_t(DefaultAnnotation.t) => {
      term: ListLit(l),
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
    let tuple = (~ann=?, l): exp_t(DefaultAnnotation.t) => {
      term: Tuple(l),
      annotation: default_annotation(ann),
    };
    let explicit_non_label = (~ann=?, ()): exp_t(DefaultAnnotation.t) => {
      term: ExplicitNonlabel,
      annotation: default_annotation(ann),
    };
    let label = (~ann=?, l): exp_t(DefaultAnnotation.t) => {
      term: Label(l),
      annotation: default_annotation(ann),
    };
    let tup_label = (~ann=?, l, e): exp_t(DefaultAnnotation.t) => {
      term: TupLabel(l, e),
      annotation: default_annotation(ann),
    };
    let dot = (~ann=?, e1, e2): exp_t(DefaultAnnotation.t) => {
      term: Dot(e1, e2),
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
    let theorem = (~ann=?, p, e1, pf, e2): exp_t(DefaultAnnotation.t) => {
      term: Theorem(p, e1, pf, e2),
      annotation: default_annotation(ann),
    };
    let explore = (~ann=?, e, pf): exp_t(DefaultAnnotation.t) => {
      term: Explore(e, pf),
      annotation: default_annotation(ann),
    };
    let forall = (~ann=?, p, e): exp_t(DefaultAnnotation.t) => {
      term: Forall(p, e),
      annotation: default_annotation(ann),
    };
    let exists = (~ann=?, p, e): exp_t(DefaultAnnotation.t) => {
      term: Exists(p, e),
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
    let deferred_ap = (~ann=?, e, l): exp_t(DefaultAnnotation.t) => {
      term: DeferredAp(e, l),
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
    let cons = (~ann=?, e1, e2): exp_t(DefaultAnnotation.t) => {
      term: Cons(e1, e2),
      annotation: default_annotation(ann),
    };
    let list_concat = (~ann=?, e1, e2): exp_t(DefaultAnnotation.t) => {
      term: ListConcat(e1, e2),
      annotation: default_annotation(ann),
    };
    let un_op = (~ann=?, op, e): exp_t(DefaultAnnotation.t) => {
      term: UnOp(op, e),
      annotation: default_annotation(ann),
    };
    let standard = (~ann=?, e): exp_t(DefaultAnnotation.t) => {
      term: Standard(e),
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
    let add = (~ann=?, p1, p2): pat_t(DefaultAnnotation.t) => {
      term: Add(p1, p2),
      annotation: default_annotation(ann),
    };
    let var = (~ann=?, v): pat_t(DefaultAnnotation.t) => {
      term: Var(v),
      annotation: default_annotation(ann),
    };
    let tuple = (~ann=?, l): pat_t(DefaultAnnotation.t) => {
      term: Tuple(l),
      annotation: default_annotation(ann),
    };
    let explicit_non_label = (~ann=?, ()): pat_t(DefaultAnnotation.t) => {
      term: ExplicitNonlabel,
      annotation: default_annotation(ann),
    };
    let label = (~ann=?, l): pat_t(DefaultAnnotation.t) => {
      term: Label(l),
      annotation: default_annotation(ann),
    };
    let tup_label = (~ann=?, p1, p2): pat_t(DefaultAnnotation.t) => {
      term: TupLabel(p1, p2),
      annotation: default_annotation(ann),
    };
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
    let standard = (~ann=?, p, h): pat_t(DefaultAnnotation.t) => {
      term: Standard(p, h),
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
    let sum = (~ann=?, m): typ_t(DefaultAnnotation.t) => {
      term: Sum(m),
      annotation: default_annotation(ann),
    };
    let prod = (~ann=?, l): typ_t(DefaultAnnotation.t) => {
      term: Prod(l),
      annotation: default_annotation(ann),
    };
    let prod_projection = (~ann=?, t1, t2): typ_t(DefaultAnnotation.t) => {
      term: ProdProjection(t1, t2),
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
    let explicit_non_label = (~ann=?, ()): typ_t(DefaultAnnotation.t) => {
      term: ExplicitNonlabel,
      annotation: default_annotation(ann),
    };
    let tup_label = (~ann=?, t1, t2): typ_t(DefaultAnnotation.t) => {
      term: TupLabel(t1, t2),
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

  module PRul = {
    let prul_invalid = (~ann=?, s): prul_t(DefaultAnnotation.t) => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let prul_hole = (~ann=?, l): prul_t(DefaultAnnotation.t) => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let prul_proof_rules = (~ann=?, e, l): prul_t(DefaultAnnotation.t) => {
      term: ProofRules(e, l),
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

  module Hyp = {
    let invalid = (~ann=?, s): hyp_t(DefaultAnnotation.t) => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): hyp_t(DefaultAnnotation.t) => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): hyp_t(DefaultAnnotation.t) => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let var = (~ann=?, v): hyp_t(DefaultAnnotation.t) => {
      term: Var(v),
      annotation: default_annotation(ann),
    };
  };

  module Proof = {
    let invalid = (~ann=?, s): proof_t(DefaultAnnotation.t) => {
      term: Invalid(s),
      annotation: default_annotation(ann),
    };
    let empty_hole = (~ann=?, ()): proof_t(DefaultAnnotation.t) => {
      term: EmptyHole,
      annotation: default_annotation(ann),
    };
    let multi_hole = (~ann=?, l): proof_t(DefaultAnnotation.t) => {
      term: MultiHole(l),
      annotation: default_annotation(ann),
    };
    let seq = (~ann=?, p1, p2): proof_t(DefaultAnnotation.t) => {
      term: Seq(p1, p2),
      annotation: default_annotation(ann),
    };
    let parens = (~ann=?, p): proof_t(DefaultAnnotation.t) => {
      term: Parens(p),
      annotation: default_annotation(ann),
    };
    let axiom_step =
        (~ann=?, ~direction, ~equality, ~instantiation=None, ())
        : proof_t(DefaultAnnotation.t) => {
      term:
        AxiomStep({
          direction,
          equality,
          instantiation,
        }),
      annotation: default_annotation(ann),
    };
    let algebrite_step = (~ann=?, e): proof_t(DefaultAnnotation.t) => {
      term: AlgebriteStep(e),
      annotation: default_annotation(ann),
    };
    let eval_step = (~ann=?, ()): proof_t(DefaultAnnotation.t) => {
      term: EvalStep,
      annotation: default_annotation(ann),
    };
    let evaluate = (~ann=?, ()): proof_t(DefaultAnnotation.t) => {
      term: Evaluate,
      annotation: default_annotation(ann),
    };
    let focus =
        (~ann=?, ~index=None, selector, body): proof_t(DefaultAnnotation.t) => {
      term:
        Focus({
          index:
            Option.map(
              ~f=
                n =>
                  Annotated.{
                    term: n,
                    annotation: default_annotation(None),
                  },
              index,
            ),
          selector,
          body,
        }),
      annotation: default_annotation(ann),
    };
    let cases = (~ann=?, e, cases): proof_t(DefaultAnnotation.t) => {
      term: Cases(e, cases),
      annotation: default_annotation(ann),
    };
    let induction = (~ann=?, e, cases): proof_t(DefaultAnnotation.t) => {
      term: Induction(e, cases),
      annotation: default_annotation(ann),
    };
    let forall = (~ann=?, x, body): proof_t(DefaultAnnotation.t) => {
      term: Forall(x, body),
      annotation: default_annotation(ann),
    };
    let assume = (~ann=?, name, e, body): proof_t(DefaultAnnotation.t) => {
      term: Assume(e, name, body),
      annotation: default_annotation(ann),
    };
    let alias = (~ann=?, x, e, body): proof_t(DefaultAnnotation.t) => {
      term: Alias(x, e, body),
      annotation: default_annotation(ann),
    };
    let generalize = (~ann=?, e, body): proof_t(DefaultAnnotation.t) => {
      term: Generalize(e, body),
      annotation: default_annotation(ann),
    };
    let witness = (~ann=?, e, body): proof_t(DefaultAnnotation.t) => {
      term: Witness(e, body),
      annotation: default_annotation(ann),
    };
    let obtain = (~ann=?, x, h, e, body): proof_t(DefaultAnnotation.t) => {
      term: Obtain(x, h, e, body),
      annotation: default_annotation(ann),
    };
    let revert =
        (~ann=?, ~instantiation=None, e, body): proof_t(DefaultAnnotation.t) => {
      term: Revert(e, instantiation, body),
      annotation: default_annotation(ann),
    };
    let have = (~ann=?, ~name, e, sub, body): proof_t(DefaultAnnotation.t) => {
      term: Have(e, name, sub, body),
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
