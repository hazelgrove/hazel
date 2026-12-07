---
schemaVersion: 1
prNumber: 3002
prOwner: hazelgrove
prRepo: hazel
baseSha: 62434be57c6dafe08ea985143db00d657caf4984
headSha: e0f208c0f7d3d2f4fdc8b872163f138a3efb18f0
---

# cases and induction

`cases e` and `induction e` split a goal into one case per pattern of `e`. A `cases` case gets the fact `case_eq`, and an `induction` case gets an `ih_<var>` fact for each recursive position. A split is sound only when its cases cover a known type and a computed scrutinee terminates, so the checker enforces both, and the stepper draws each case as an arm. Typing `|` inside a split adds a case.

## Splitting the goal

Both splits share one checker rule, `check_split`, and differ only in what each case knows. A `cases` case replaces the scrutinee by the pattern in the goal and records `scrut == pat` as `case_eq`. An `induction` case gets no case equation. Its facts that mention the scrutinee leave scope, and it gains the goal restated at each sub-pattern of the scrutinee's own type. That is also why induction on a computed expression is sound: with nothing tying the pattern back to the expression's value, it is induction on a fresh variable.

<details open>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="0f3ea6b54aa6efc9e949ba4f1337576ff1fe8f40" -->

```diff
@@ -186,6 +193,16 @@ and proof_term('a) =
       selector: exp_t('a),
       body: proof_t('a),
     })
+  /* `cases <exp> | ... end`: case analysis. Each case gets the case
+   * equation `<exp> == <pat>`, named `case_eq`, which shadows any
+   * enclosing one; a nested split keeps an outer equation citable with
+   * `alias h = case_eq =>` before it. */
+  | Cases(exp_t('a), list((pat_t('a), proof_t('a))))
+  /* `induction <exp> | ... end`: structural induction. Each case gets an
+   * inductive hypothesis `ih_<var>` per recursive position and no case
+   * equation; a computed `<exp>` is first generalized to a fresh
+   * variable. */
+  | Induction(exp_t('a), list((pat_t('a), proof_t('a))))
   | Forall(pat_t('a), proof_t('a))
   /* `assume <name> = <exp> => <proof>`: with goal `<exp> ==> G`,
    * hypothesize `<exp>` as the fact <name> and prove `G`. The hypothesis
```

</details>

<details open>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="47f264865098dc2088c674af354d945123328958" -->

```diff
@@ -773,6 +821,14 @@ let check_rewrite =
     }
   };
 
+/* What each case of a split gets besides its pattern's bindings: for
+ * `cases`, the case equation `scrut == pat` as `case_eq`; for
+ * `induction`, the inductive hypotheses, with the facts that mention the
+ * scrutinee out of scope. */
+type case_facts =
+  | CaseEquation
+  | InductiveHypotheses;
+
 /* Threads `incoming` through the proof tree, returning the outgoing goal
  * (if the proof propagates) and a proof map with an entry at every proof
  * sub-term id. */
```

</details>

<details open>
<summary><code>src/language/proof/ProofCheck.re</code> · Both splits dispatch to check_split with their kind of case facts.</summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" summary="Both splits dispatch to check_split with their kind of case facts." baseBlob="47f264865098dc2088c674af354d945123328958" -->

```diff
@@ -869,6 +925,28 @@ let rec check =
     check_revert(~step, ~statics, ~ctx, ~id, incoming, e, instantiation, body)
   | Alias(x, e, body) =>
     check_alias(~step, ~statics, ~ctx, ~id, incoming, x, e, body)
+  | Cases(scrut, cases) =>
+    check_split(
+      ~step,
+      ~statics,
+      ~ctx,
+      ~id,
+      incoming,
+      scrut,
+      CaseEquation,
+      cases,
+    )
+  | Induction(scrut, cases) =>
+    check_split(
+      ~step,
+      ~statics,
+      ~ctx,
+      ~id,
+      incoming,
+      scrut,
+      InductiveHypotheses,
+      cases,
+    )
   };
 }
 
```

</details>

<details open>
<summary><code>src/language/proof/ProofCheck.re</code> · check_split: per case, the rewritten goal and its scope, then exhaustiveness on the split node.</summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" highlights="new:1551-1612,new:1636-1662" summary="check_split: per case, the rewritten goal and its scope, then exhaustiveness on the split node." baseBlob="47f264865098dc2088c674af354d945123328958" -->

```diff
@@ -1389,4 +1467,212 @@ and check_alias = (~step, ~statics, ~ctx, ~id, incoming, x, e, body) => {
       check(~step, ~statics, ~ctx=body_ctx, incoming, body);
     (out_body, record(~ctx, id, incoming, out_body, m));
   };
+}
+
+/* A split on `scrut` in the incoming goal: `cases` or `induction`.
+ *
+ * Each case's body is checked against the goal with `scrut` replaced by
+ * the case's pattern, in a scope extended with the pattern's bindings
+ * and the split's `case_facts`. If the cases are exhaustive, the split's
+ * outgoing is `true`; an unfinished case keeps the proof incomplete. The
+ * split node itself is marked for empty cases, non-exhaustive cases and
+ * an untyped scrutinee; per-case failures are marked on the cases.
+ *
+ * `induction` on a computed `scrut` is induction on a fresh variable
+ * standing for it: replacing `scrut` throughout the goal is the same
+ * substitution, and with no case equation and no fact about `scrut` in
+ * scope, nothing ties a case's pattern back to `scrut`'s actual value.
+ *
+ * Exhaustiveness here is stricter than the edit-time check in the
+ * statics: a column whose type is `Unknown` is refused rather than
+ * treated as vacuously covered (`Coverage.check(~strict_unknown)`),
+ * because certifying a proof is not the same as marking an error. */
+and check_split =
+    (
+      ~step,
+      ~statics,
+      ~ctx,
+      ~id,
+      incoming,
+      scrut: Exp.t,
+      case_facts: case_facts,
+      cases: list((Pat.t, Proof.t)),
+    )
+    : (option(Exp.t), ProofMap.t) => {
+  let tyctx = SemanticCtx.get_ctx(ctx);
+  let (gate_marks, gate_obligations) =
+    Gate.scrutinee(~step, ~statics, ~ctx, ~origin=id, scrut);
+  let scrut_id = Exp.rep_id(scrut);
+  /* The statics record the scrutinee's type when elaborating the
+   * theorem. When they leave the type unknown, it is read off the
+   * checker's ctx, which may bind the variable at a known type.
+   * Only a variable or an ascription is read, never the cases, so an
+   * untyped `forall b -> | true | false` stays refused. Unknown means
+   * unknown at the head: `[?]` still gives coverage a list shape. */
+  let scrut_ty = {
+    let head_unknown = ty =>
+      switch (Typ.term_of(ty)) {
+      | Unknown(_) => true
+      | _ => false
+      };
+    let rec ctx_ty = (e: Exp.t): option(Typ.t) =>
+      switch (Exp.term_of(e)) {
+      | Parens(inner) => ctx_ty(inner)
+      | Asc(inner, t) =>
+        switch (Typ.term_of(t)) {
+        | Unknown(_) => ctx_ty(inner)
+        | _ => Some(statics.typ(Exp.rep_id(e)) |> Option.value(~default=t))
+        }
+      | Var(x) =>
+        Ctx.lookup_var(tyctx, x)
+        |> Option.map(~f=(entry: Ctx.var_entry) => entry.typ)
+      | _ => None
+      };
+    let statics_ty =
+      statics.typ(scrut_id)
+      |> Option.value(~default=Typ.fresh(Unknown(Internal)));
+    switch (ctx_ty(scrut)) {
+    | Some(ty) when head_unknown(statics_ty) && !head_unknown(ty) => ty
+    | _ => statics_ty
+    };
+  };
+  let scrut_co_ctx =
+    statics.co_ctx(scrut_id) |> Option.value(~default=CoCtx.empty);
+  let induction_ctx =
+    SemanticCtx.map_ctx(
+      _ => Ctx.forget_facts(Induction.mentions(scrut), tyctx),
+      ctx,
+    );
+  /* The goal and scope of the case for `pat`. A pattern with a wildcard
+   * has no expression to put in the scrutinee's place, so its case proves
+   * the goal for the scrutinee as it is, with no case equation and no
+   * inductive hypotheses: proving it for an arbitrary value is stronger,
+   * so it covers whatever the other cases don't. */
+  let case = (pat: Pat.t) => {
+    let wild = Pat.has_wild(pat);
+    let added_vars = pat |> Pat.bindings |> Binding.variable_names;
+    let replace_scrut = (by: Pat.t, goal: Exp.t) =>
+      Induction.replace(
+        statics,
+        scrut,
+        scrut_co_ctx,
+        Exp.of_pat(by),
+        by |> Pat.bindings |> CoCtx.of_bindings,
+        added_vars,
+        goal,
+      );
+    let case_ctx =
+      switch (case_facts) {
+      /* The case equation, absent when the pattern's variables capture
+       * the scrutinee or it has a wildcard. */
+      | CaseEquation =>
+        let case_ctx = bind(ctx, pat, scrut_ty);
+        wild || CoCtx.has_any(scrut_co_ctx, added_vars)
+          ? case_ctx
+          : SemanticCtx.add_hypothesis(
+              case_ctx,
+              "case_eq",
+              Exp.fresh(BinOp(Poly(Equals), scrut, Exp.of_pat(pat))),
+            )
+            |> fst;
+      | InductiveHypotheses =>
+        let goal = incoming |> Option.value(~default=Exp.fresh(EmptyHole));
+        let ihs =
+          (wild ? [] : Induction.hypotheses(statics, scrut_ty, pat))
+          |> List.filter_map(~f=h =>
+               replace_scrut(h, goal)
+               |> Option.map(~f=ih => (Induction.hypothesis_name(h), ih))
+             );
+        List.fold_left(
+          ~f=
+            (ctx, (name, ih)) =>
+              SemanticCtx.add_hypothesis(ctx, name, ih) |> fst,
+          ~init=bind(induction_ctx, pat, scrut_ty),
+          ihs,
+        );
+      };
+    /* `replace_scrut` gives no goal when a pattern variable would capture
+     * a use in the goal away from the scrutinee. */
+    let case_goal =
+      wild ? incoming : Option.bind(incoming, ~f=replace_scrut(pat));
+    let captured =
+      switch (incoming, case_goal) {
+      | (Some(goal), None) =>
+        let free_in = (e, x) => Exp.occurs_free_any([x], e);
+        Some(
+          List.find(
+            ~f=x => free_in(goal, x) && !free_in(scrut, x),
+            added_vars,
+          )
+          |> Option.value(~default="?"),
+        );
+      | (Some(_), Some(_))
+      | (None, _) => None
+      };
+    (case_goal, case_ctx, captured);
+  };
+  let pats = List.map(~f=fst, cases);
+  let checked =
+    List.map(
+      ~f=
+        ((pat, body)) => {
+          let (case_goal, case_ctx, captured) = case(pat);
+          (check(~step, ~statics, ~ctx=case_ctx, case_goal, body), captured);
+        },
+      cases,
+    );
+  /* One mark per name, so each refused arm can say why. */
+  let captures =
+    List.filter_map(~f=snd, checked)
+    |> ListUtil.dedup
+    |> List.map(~f=var => ProofMark.BinderCaptures({var: var}));
+  /* Strict mode also catches nested `Unknown`s, e.g. an ADT whose
+   * payload type is a hole. */
+  let constraints =
+    List.filter_map(
+      ~f=pat => statics.pat_constraint(Pat.rep_id(pat)),
+      pats,
+    );
+  let is_exhaustive =
+    Poly.equal(
+      Coverage.check(~strict_unknown=true, constraints, scrut_ty).
+        exhaustiveness,
+      Exhaustive,
+    );
+  let marks =
+    captures
+    @ (
+      switch (is_exhaustive, Typ.term_of(scrut_ty)) {
+      | (true, _) => []
+      /* Covers a missing type too, which falls back to
+       * `Unknown(Internal)` above. */
+      | (false, Unknown(_)) => [ProofMark.InductionScrutineeUntyped]
+      | (false, _) => [ProofMark.InductionNotExhaustive]
+      }
+    );
+  /* The step's conclusion is the goal itself, so it steps to `true`
+   * whether or not its cases are finished; an open case keeps the
+   * proof incomplete (`ProofMap.status_of_proof`). A split with no
+   * cases is exhaustive only on a type with no values, where the
+   * goal holds vacuously. */
+  let outgoing =
+    is_exhaustive ? Some(Exp.temp(Atom(Bool(true)))) : incoming;
+  let m =
+    List.fold_left(
+      ~f=(acc, ((_, m), _)) => ProofMap.union(acc, m),
+      ~init=ProofMap.empty,
+      checked,
+    );
+  (
+    outgoing,
+    record(
+      ~ctx,
+      ~marks=gate_marks @ marks,
+      ~obligations=gate_obligations,
+      id,
+      incoming,
+      outgoing,
+      m,
+    ),
+  );
 };
```

</details>

<details open>
<summary><code>src/language/proof/Induction.re</code> · Induction.re: the inductive hypotheses of a pattern, their `ih_` names, which facts mention the scrutinee, and replacing it in the goal.</summary>

<!-- changetour:hunk file="src/language/proof/Induction.re" highlights="new:16-89" summary="Induction.re: the inductive hypotheses of a pattern, their `ih_` names, which facts mention the scrutinee, and replacing it in the goal." baseBlob="e7ada68a018a85c9319a19e94b5b060fd8b62702" -->

```diff
@@ -0,0 +1,290 @@
+/* Building the cases of a split (`cases` or `induction`), for the checker
+ * and the UI stepper: the goal with the scrutinee replaced by a case's
+ * pattern, an induction case's inductive hypotheses, and which facts
+ * leave its scope. The statics use it to scope a case body as the checker
+ * does. */
+
+/* Returns all sub-pattern of the original pattern that
+       1. Have the same type as the original pattern
+       2. Are not the original pattern itself.
+
+   `t` has to be normalized, as `statics` types are: for a recursive ADT
+   the scrutinee's type is written with the alias (`Term`), while the
+   constructor payloads carry the unrolled `Rec` form.
+   */
+
+let rec hypotheses = (statics: ProofStatics.t, t, pat) => {
+  switch (pat |> Pat.term_of) {
+  | _ when Typ.fast_equal(t, Typ.temp(Unknown(Internal))) => []
+  | Invalid(_) => []
+  | EmptyHole => []
+  | MultiHole(_) => []
+  | Wild => []
+  | Atom(_) => []
+  | ListLit(xs) =>
+    List.concat(List.map(~f=hypotheses_inner(statics, t, _), xs))
+  | Constructor(_) => []
+  | Cons(e1, e2) =>
+    hypotheses_inner(statics, t, e1) @ hypotheses_inner(statics, t, e2)
+  | Var(_) => []
+  | Tuple(xs) =>
+    List.concat(List.map(~f=hypotheses_inner(statics, t, _), xs))
+  /* A wrapper's strict sub-patterns are its contents'. Through
+   * `hypotheses_inner` the contents would count themselves, and a case
+   * pattern in parens would be its own hypothesis: its goal. */
+  | Parens(e)
+  | Projector(_, e)
+  | Asc(e, _) => hypotheses(statics, t, e)
+  | Ap(e1, e2) =>
+    hypotheses_inner(statics, t, e1) @ hypotheses_inner(statics, t, e2)
+  | Label(_) => []
+  | TupLabel(l, e) =>
+    hypotheses_inner(statics, t, l) @ hypotheses_inner(statics, t, e)
+  | ExplicitNonlabel => []
+  };
+}
+and hypotheses_inner' = (statics: ProofStatics.t, t, pat) => {
+  let is_correct_type =
+    statics.typ(Pat.rep_id(pat))
+    |> Option.map(~f=Typ.fast_equal(t))
+    |> Option.value(~default=false);
+  (is_correct_type ? [pat] : []) @ hypotheses(statics, t, pat);
+}
+and hypotheses_inner = (statics: ProofStatics.t, t, pat) =>
+  /* Wrappers share their inner pattern's type, so only the innermost one
+     counts as a hypothesis. */
+  switch (pat |> Pat.term_of) {
+  | Parens(x)
+  | Projector(_, x)
+  | Asc(x, _) => hypotheses_inner(statics, t, x)
+  | Invalid(_)
+  | EmptyHole
+  | MultiHole(_)
+  | Wild
+  | ExplicitNonlabel
+  | Atom(_)
+  | ListLit(_)
+  | Constructor(_)
+  | Cons(_)
+  | Var(_)
+  | Tuple(_)
+  | Label(_)
+  | TupLabel(_)
+  | Ap(_) => hypotheses_inner'(statics, t, pat)
+  };
+
+/* The name an inductive hypothesis is cited by: `ih_t` for the
+   sub-pattern `t`. A sub-pattern that isn't a variable, like `S(n)` in
+   `S(S(n))`, has no variable to name it after, so it is plain `ih`. */
+let hypothesis_name = (pat: Pat.t): string =>
+  switch (pat |> Pat.term_of) {
+  | Var(x) => "ih_" ++ x
+  | _ => "ih"
+  };
+
+/* Does `fact` mention `e`: free, for a variable, or as a subterm, for
+   a computed expression? An induction case is about a fresh value in
+   place of its scrutinee, so a fact that mentions the scrutinee is out of
+   scope there. Kept beside an inductive hypothesis that doesn't assume
+   it, it would prove too much. */
+let mentions = (e: Exp.t, fact: Exp.t): bool =>
+  switch (ProofSyntax.exp_to_name(e)) {
+  | Some(x) => Exp.occurs_free_any([x], fact)
+  | None =>
+    let found = ref(false);
+    let _: Exp.t =
+      Exp.map_term(
+        ~f_exp=
+          (continue, sub) =>
+            if (Equality.ignoring_ascriptions.exp(sub, e)) {
+              found := true;
+              sub;
+            } else {
+              continue(sub);
+            },
+        fact,
+      );
+    found^;
+  };
+
+/* Replace all occurrences of `replace` in `in_exp` with `with_exp`.
+   The coctx is used to prevent capture inside binders. `None` when a
+   binder would capture: the replacement would land under a binder for
+   one of `replace`'s or `with_exp`'s variables at a use of one of
+   `blacklist_vars`. Occurrences are found up to ascriptions, not up to
+   alpha-equivalence. */
+let replace =
+    (
+      statics: ProofStatics.t,
+      replace,
+      replace_coctx,
+      with_exp,
+      with_coctx,
+      blacklist_vars,
+      in_exp,
+    )
+    : option(Exp.t) => {
+  let captured = ref(false);
+  let is_bound = (pat: Pat.t): bool => {
+    let bvn = pat |> Pat.bindings |> Binding.variable_names;
+    CoCtx.has_any(replace_coctx, bvn)
+      ? true : CoCtx.has_any(with_coctx, bvn);
+  };
+  /* At a binder the replacement stops at, `exp` must not use a
+     blacklisted variable. */
+  let check_capture = (exp: Exp.t, blacklist_vars) => {
+    let coctx =
+      statics.co_ctx(Exp.rep_id(exp)) |> Option.value(~default=CoCtx.empty);
+    if (CoCtx.has_any(coctx, blacklist_vars)) {
+      captured := true;
+    };
+  };
+  let restrict_blacklist = (pat: Pat.t, blacklist_vars) => {
+    let bvn = pat |> Pat.bindings |> Binding.variable_names;
+    List.filter(
+      ~f=v => !List.mem(bvn, v, ~equal=String.equal),
+      blacklist_vars,
+    );
+  };
+  let rec replace_exp = (in_exp, blacklist_vars): Exp.t =>
+    Exp.map_term(
+      ~f_exp=
+        (continue, exp) => {
+          let (term, rewrap) = Exp.unwrap(exp);
+          switch (term) {
+          | _ when Equality.ignoring_ascriptions.exp(exp, replace) =>
+            with_exp |> Exp.replace_all_ids
+          /* Forms with binders: check if any bound variables are in the coctx,
+             if so, stop. */
+          | Fun(p, d1, x, y) =>
+            if (is_bound(p)) {
+              check_capture(exp, restrict_blacklist(p, blacklist_vars));
+              exp;
+            } else {
+              Fun(
+                p,
+                replace_exp(d1, restrict_blacklist(p, blacklist_vars)),
+                x,
+                y,
+              )
+              |> rewrap;
+            }
+          | Let(p, e1, e2) =>
+            if (is_bound(p)) {
+              check_capture(exp, restrict_blacklist(p, blacklist_vars));
+              Let(
+                p,
+                replace_exp(e1, restrict_blacklist(p, blacklist_vars)),
+                e2,
+              )
+              |> rewrap;
+            } else {
+              continue(exp);
+            }
+          | FixF(p, e, env) =>
+            if (is_bound(p)) {
+              check_capture(exp, blacklist_vars);
+              exp;
+            } else {
+              FixF(
+                p,
+                replace_exp(e, restrict_blacklist(p, blacklist_vars)),
+                env,
+              )
+              |> rewrap;
+            }
+          | Match(e, cases) =>
+            Match(
+              replace_exp(e, blacklist_vars),
+              List.map(
+                ~f=
+                  ((p, e)) =>
+                    if (is_bound(p)) {
+                      check_capture(
+                        e,
+                        restrict_blacklist(p, blacklist_vars),
+                      );
+                      (p, e);
+                    } else {
+                      (
+                        p,
+                        replace_exp(
+                          e,
+                          restrict_blacklist(p, blacklist_vars),
+                        ),
+                      );
+                    },
+                cases,
+              ),
+            )
+            |> rewrap
+          | Theorem(p, e1, pf, e2) =>
+            if (is_bound(p)) {
+              check_capture(exp, restrict_blacklist(p, blacklist_vars));
+              Theorem(p, replace_exp(e1, blacklist_vars), pf, e2) |> rewrap;
+            } else {
+              continue(exp);
+            }
+          | Forall(p, e) =>
+            if (is_bound(p)) {
+              check_capture(exp, restrict_blacklist(p, blacklist_vars));
+              exp;
+            } else {
+              Forall(
+                p,
+                replace_exp(e, restrict_blacklist(p, blacklist_vars)),
+              )
+              |> rewrap;
+            }
+          /* Variables: check if in blacklist */
+          | Var(x) when List.mem(blacklist_vars, x, ~equal=String.equal) =>
+            captured := true;
+            exp;
+          | Var(_) => continue(exp)
+          /* Forms without binders: continue */
+          | EmptyHole
+          | Undefined
+          | Invalid(_)
+          | MultiHole(_)
+          | DynamicErrorHole(_, _)
+          | Deferral(_)
+          | Atom(_)
+          | DrvQuote(_, _)
+          | ListLit(_)
+          | Constructor(_)
+          | TypFun(_)
+          | Tuple(_)
+          | TupleExtension(_)
+          | Label(_)
+          | TupLabel(_, _)
+          | Dot(_, _)
+          | LivelitName(_)
+          | TyAlias(_)
+          | Use(_, _)
+          | Ap(_, _, _)
+          | TypAp(_, _)
+          | DeferredAp(_, _)
+          | If(_, _, _)
+          | Seq(_, _)
+          | Test(_)
+          | HintedTest(_, _)
+          | Filter(_)
+          | Closure(_)
+          | Parens(_)
+          | Projector(_)
+          | Cons(_, _)
+          | ListConcat(_, _)
+          | UnOp(_, _)
+          | BinOp(_, _, _)
+          | BuiltinFun(_)
+          | Asc(_, _)
+          | ExplicitNonlabel
+          | Module(_)
+          | ModuleExp(_) => continue(exp)
+          };
+        },
+      in_exp,
+    );
+  let replaced = replace_exp(in_exp, blacklist_vars);
+  captured^ ? None : Some(replaced);
+};
```

</details>

A pattern becomes the expression that replaces the scrutinee, so `Exp.of_pat` converts one, for the checker and the statics alike. A wildcard has no expression counterpart. A wildcard case proves the goal for the scrutinee as it is, with no case equation, which is stronger than any single case and so covers whatever the other cases leave.

<details open>
<summary><code>src/language/term/Exp.re</code> · Exp.of_pat: read a case pattern as the expression that replaces the scrutinee.</summary>

<!-- changetour:hunk file="src/language/term/Exp.re" summary="Exp.of_pat: read a case pattern as the expression that replaces the scrutinee." baseBlob="79278d2e99b929ff4e5df7b4126b4187049be73b" -->

```diff
@@ -766,6 +766,39 @@ let add_name = (name: option(string), exp: t): t => {
   map_fn_name(_ => name, exp);
 };
 
+/* Read a pattern as an expression, so that the statics and the checker
+ * build a split's case equation `scrut == pat` the same way. It lives here because `Pat` can't depend on `Exp`.
+ *
+ * `Wild` has no expression counterpart; it becomes `true`. A split never
+ * reads a pattern with a wildcard this way (`Pat.has_wild`). */
+let rec of_pat = (pat: Pat.t): t => {
+  let term = pat |> Pat.term_of;
+  let rewrap: term => t =
+    term => {
+      term,
+      annotation: pat.annotation,
+    };
+  switch (term) {
+  | Invalid(x) => rewrap(Invalid(x))
+  | EmptyHole => rewrap(EmptyHole)
+  | MultiHole(xs) => rewrap(MultiHole(xs))
+  | Wild => rewrap(Atom(Bool(true)))
+  | Atom(a) => rewrap(Atom(a))
+  | ListLit(xs) => rewrap(ListLit(List.map(~f=of_pat, xs)))
+  | Constructor(c, t) => rewrap(Constructor(c, t))
+  | Cons(e1, e2) => rewrap(Cons(of_pat(e1), of_pat(e2)))
+  | Var(x) => rewrap(Var(x))
+  | Tuple(xs) => rewrap(Tuple(List.map(~f=of_pat, xs)))
+  | Parens(e) => rewrap(Parens(of_pat(e)))
+  | Projector(data, e) => rewrap(Projector(data, of_pat(e)))
+  | Ap(e1, e2) => rewrap(Ap(Forward, of_pat(e1), of_pat(e2)))
+  | Asc(e, t1) => rewrap(Asc(of_pat(e), t1))
+  | Label(l) => rewrap(Label(l))
+  | ExplicitNonlabel => rewrap(ExplicitNonlabel)
+  | TupLabel(l, e) => rewrap(TupLabel(of_pat(l), of_pat(e)))
+  };
+};
+
 /* Does any name in `vs` occur free in `e`, given `bound` already in scope?
  *
  * Binding structure follows the statics: a `let`'s binder scopes over its
```

</details>

<details open>
<summary><code>src/language/term/Pat.re</code> · Pat.has_wild: a pattern with a wildcard can't stand in for the scrutinee.</summary>

<!-- changetour:hunk file="src/language/term/Pat.re" summary="Pat.has_wild: a pattern with a wildcard can't stand in for the scrutinee." baseBlob="9415ddf2786497b2d7af385f48eeb488c1fc17a3" -->

```diff
@@ -295,3 +295,27 @@ let get_duplicate_bindings = (pat: t) => {
     bindings,
   );
 };
+
+/* Does the pattern contain a wildcard anywhere? A wildcard has no
+ * expression counterpart, so a proof split can't put such a pattern in
+ * its scrutinee's place. */
+let rec has_wild = (p: t): bool =>
+  switch (p.term) {
+  | Wild => true
+  | Invalid(_)
+  | EmptyHole
+  | MultiHole(_)
+  | ExplicitNonlabel
+  | Atom(_)
+  | Constructor(_)
+  | Var(_)
+  | Label(_) => false
+  | ListLit(ps)
+  | Tuple(ps) => List.exists(~f=has_wild, ps)
+  | Cons(a, b)
+  | TupLabel(a, b)
+  | Ap(a, b) => has_wild(a) || has_wild(b)
+  | Parens(q)
+  | Projector(_, q)
+  | Asc(q, _) => has_wild(q)
+  };
```

</details>

A split steps to `true` once its cases cover the scrutinee, as `assume` does, so the proof status now also requires every case body to reach `true`.

<details open>
<summary><code>src/language/dynamics/state/ProofMap.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/state/ProofMap.re" baseBlob="16f3a4813b68d86925099e8e738957c1438d46a5" -->

```diff
@@ -66,12 +66,16 @@ let outgoing_is = (b: bool, pm: t, proof: Proof.t): bool =>
   | None => false
   };
 
-/* The body of every `assume` that steps to `true` reaches `true`. An
- * `assume` of the goal's antecedent steps to `true` before its body is
- * finished. */
+/* Every case of a split in the subtree reaches `true`, and so does the
+ * body of every `assume` that steps to `true`. Both step to `true` before
+ * their bodies are finished: a split as soon as its cases cover the
+ * scrutinee, an `assume` of the goal's antecedent at once. */
 let rec cases_closed = (pm: t, proof: Proof.t): bool =>
   (
     switch (proof.term) {
+    | Cases(_, cases)
+    | Induction(_, cases) =>
+      List.for_all(~f=((_, body)) => outgoing_is(true, pm, body), cases)
     | Assume(_, _, body) =>
       !outgoing_is(true, pm, proof) || outgoing_is(true, pm, body)
     | Invalid(_)
```

</details>

<details open>
<summary><code>src/language/dynamics/state/ProofMap.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/state/ProofMap.re" baseBlob="16f3a4813b68d86925099e8e738957c1438d46a5" -->

```diff
@@ -93,11 +97,11 @@ let rec cases_closed = (pm: t, proof: Proof.t): bool =>
 
 /* UI status derived from a proof map for a given proof term:
  * - `Some(true)` (proven) iff the proof's outgoing expression is the
- *   literal `true`, no step in the proof is broken and every `assume`
- *   body reaches `true`.
+ *   literal `true`, no step in the proof is broken and every induction
+ *   case reaches `true`.
  * - `Some(false)` (disproven) iff the proof's outgoing expression is the
  *   literal `false` and no step in the proof is broken.
- * - `None` otherwise — incomplete proofs (holes, open `assume` bodies),
+ * - `None` otherwise — incomplete proofs (holes, open induction cases),
  *   broken steps (marks in the subtree), or any other non-boolean
  *   outgoing. A
  *   concrete-but-incorrect proof is not a disproof.
```

</details>

## Exhaustive, typed and terminating

The edit-time coverage check treats a column of unknown type as covered, so an unfinished program isn't flagged. The prover can't: `| true | false` reduces `forall b -> P(b)` to two cases only if `b` really is a boolean. `Coverage.check` gains `strict_unknown`, under which an unknown type is covered only by a catch-all, and an untyped scrutinee gets its own mark because its remedy is a type annotation, not another case. A split with no cases is exhaustive only on a type with no values, which is how a split on Void proves.

<details open>
<summary><code>src/language/statics/Coverage.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Coverage.re" baseBlob="98d86321eecf7564e798dc216f7b78665d6eca3f" -->

```diff
@@ -837,7 +837,8 @@ module Submatrices = {
     Ctr.Map.update(ctr, add_row(idx, cols), ctrs);
   };
 
-  let of_matrix = (m: Matrix.t, all_ctrs: Ctr.all_ctrs): t => {
+  let of_matrix =
+      (~strict_unknown: bool, m: Matrix.t, all_ctrs: Ctr.all_ctrs): t => {
     let seen_data = seen(m, all_ctrs);
     let {
       seen_ints,
```

</details>

<details open>
<summary><code>src/language/statics/Coverage.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Coverage.re" baseBlob="98d86321eecf7564e798dc216f7b78665d6eca3f" -->

```diff
@@ -966,7 +967,12 @@ module Submatrices = {
 
     let first_col_exhaustive =
       switch (all_ctrs) {
-      | Unknown => true
+      /* A column of unknown type. At edit time it counts as covered, so
+       * an in-progress program doesn't flag a match whose scrutinee type
+       * isn't known yet. With `strict_unknown` (the prover) it is treated
+       * like `Infinite`: with no known constructor set, only a catch-all
+       * (a wildcard, a variable or a hole) covers it. */
+      | Unknown => strict_unknown ? seen_truth || seen_hole : true
       | Infinite => seen_truth || seen_hole
       | Finite(_) => seen_truth || seen_hole || seen_all_ctrs
       };
```

</details>

<details open>
<summary><code>src/language/statics/Coverage.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Coverage.re" baseBlob="98d86321eecf7564e798dc216f7b78665d6eca3f" -->

```diff
@@ -998,7 +1004,7 @@ module type CheckMatrix = {
     redundant_rows,
   };
 
-  let check: (list(Constraint.t), Typ.t) => t;
+  let check: (~strict_unknown: bool=?, list(Constraint.t), Typ.t) => t;
 };
 
 module CheckMatrix: CheckMatrix = {
```

</details>

<details open>
<summary><code>src/language/statics/Coverage.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Coverage.re" baseBlob="98d86321eecf7564e798dc216f7b78665d6eca3f" -->

```diff
@@ -1081,7 +1087,8 @@ module CheckMatrix: CheckMatrix = {
     };
 
   // We assume col_tys is already normalized.
-  let rec check_matrix = (m: Matrix.t, col_tys: list(Typ.t)): result => {
+  let rec check_matrix =
+          (~strict_unknown: bool, m: Matrix.t, col_tys: list(Typ.t)): result => {
     switch (col_tys) {
     | [] => failwith("Empty column types.")
     | [first_col_ty, ...rem_col_tys] =>
```

</details>

<details open>
<summary><code>src/language/statics/Coverage.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Coverage.re" baseBlob="98d86321eecf7564e798dc216f7b78665d6eca3f" -->

```diff
@@ -1101,7 +1108,7 @@ module CheckMatrix: CheckMatrix = {
           first_col_redundant_rows,
           seen_data,
         } =
-          Submatrices.of_matrix(m, all_ctrs);
+          Submatrices.of_matrix(~strict_unknown, m, all_ctrs);
 
         let (is_exhaustive, unseen_pattern, redundant_rows) =
           Ctr.Map.fold(
```

</details>

<details open>
<summary><code>src/language/statics/Coverage.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Coverage.re" baseBlob="98d86321eecf7564e798dc216f7b78665d6eca3f" -->

```diff
@@ -1126,7 +1133,7 @@ module CheckMatrix: CheckMatrix = {
                   unseen_pattern: submatrix_unseen_pattern,
                   redundant_rows: submatrix_redundant_rows,
                 } =
-                  check_matrix(submatrix, col_tys);
+                  check_matrix(~strict_unknown, submatrix, col_tys);
 
                 let is_still_exhaustive =
                   is_exhaustive && is_submatrix_exhaustive;
```

</details>

<details open>
<summary><code>src/language/statics/Coverage.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Coverage.re" baseBlob="98d86321eecf7564e798dc216f7b78665d6eca3f" -->

```diff
@@ -1176,10 +1183,13 @@ module CheckMatrix: CheckMatrix = {
     };
   };
 
-  // IMPORTANT: ty should already be fully normalized.
-  let check = (xis: list(Constraint.t), ty: Typ.t): t => {
+  /* `ty` must already be fully normalized.
+   *
+   * With `strict_unknown`, a column of unknown type is not covered
+   * vacuously. The prover passes it; edit-time statics doesn't. */
+  let check = (~strict_unknown=false, xis: list(Constraint.t), ty: Typ.t): t => {
     let {is_exhaustive, unseen_pattern, redundant_rows} =
-      check_matrix(Matrix.of_constraints(xis), [ty]);
+      check_matrix(~strict_unknown, Matrix.of_constraints(xis), [ty]);
     {
       exhaustiveness:
         is_exhaustive
```

</details>

<details open>
<summary><code>src/language/proof/ProofMark.re</code> · New marks: a non-exhaustive split, an untyped scrutinee, and a possibly divergent scrutinee.</summary>

<!-- changetour:hunk file="src/language/proof/ProofMark.re" summary="New marks: a non-exhaustive split, an untyped scrutinee, and a possibly divergent scrutinee." baseBlob="d0281dcd495bedee002bd9dec13225b99c77e9e8" -->

```diff
@@ -69,15 +69,35 @@ type t =
   | ExpectedForallGoal
   /* Assume: incoming goal isn't `<assumption> ==> ...`. */
   | ExpectedImplicationGoal({assumption: Exp.t})
-  /* Forall: the name the binder gives the variable is also free in the
-   * goal it would be put around, so it would capture that use. */
+  /* Induction: a variable the case pattern binds is
+   * also free in the goal it would be put around, so it would capture
+   * that use. */
   | BinderCaptures({var: string})
   /* Generalize: the argument isn't a bare in-scope variable (a peeled
    * binder that can be re-quantified). */
   | MalformedGeneralize
   /* Revert: no in-scope fact matches the reverted expression. Less
-   * urgent than a broken axiom citation. */
-  | UnknownFactReverted;
+   * urgent than a broken axiom citation, more urgent than the structural
+   * induction marks. */
+  | UnknownFactReverted
+  /* Induction: cases don't cover the scrutinee's type. */
+  | InductionNotExhaustive
+  /* Induction: the scrutinee's type could not be positively determined
+   * (no statics info, or `Unknown` after normalization — an unannotated
+   * quantifier binder, a type hole, an alias resolving to a hole), so
+   * there is no constructor set for the cases to exhaust. The case
+   * split's soundness argument needs to know what the scrutinee ranges
+   * over: `| true | false` only reduces `forall b -> P(b)` to
+   * `P(true) && P(false)` if `b` really is a boolean, so the checker
+   * doesn't guess a type from the patterns. Distinct from
+   * `InductionNotExhaustive` because the remedy is to annotate the
+   * binder, not to add a case. */
+  | InductionScrutineeUntyped
+  /* Induction/split: a computed scrutinee (bool split) could not be
+   * shown structurally total, as for `PossiblyDivergentInstantiation`.
+   * Structural induction on a bare quantified variable never carries
+   * this mark. */
+  | PossiblyDivergentScrutinee;
 
 let compare = (a: t, b: t): int =>
   Int.compare(Variants.to_rank(a), Variants.to_rank(b));
```

</details>

A computed scrutinee must denote a value: a `case_eq` about a looping term would be unsound, and so would an induction goal that is not an instance of the generalized one. `Gate.scrutinee` reuses the totality check from the instantiation gate, and turns the scrutinee's domain conditions into obligations. A bare quantified variable passes freely, and a `fun` parameter under focus is refused. The domain-scan comment now points to splitting on a guard as the repair for an over-strong condition.

<details open>
<summary><code>src/language/proof/ProofCheck.re</code> · Gate.scrutinee: a quantified variable passes, a computed scrutinee must be total and incurs its domain conditions.</summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" summary="Gate.scrutinee: a quantified variable passes, a computed scrutinee must be total and incurs its domain conditions." baseBlob="47f264865098dc2088c674af354d945123328958" -->

```diff
@@ -347,6 +347,54 @@ module Gate = {
       )
     };
   };
+
+  /* For a split's scrutinee. A bare quantified variable needs nothing:
+   * quantifiers range over total values. A computed scrutinee has to
+   * denote a value: for `cases`, so its case equation is a symmetric
+   * equation, and for `induction`, so the goal is an instance of the
+   * generalized one. So a possibly-divergent scrutinee is marked and its
+   * domain conditions become obligations. */
+  let scrutinee =
+      (
+        ~step: step_fn,
+        ~statics: ProofStatics.t,
+        ~ctx: SemanticCtx.t,
+        ~origin: Id.t,
+        scrut: Exp.t,
+      )
+      : (list(ProofMark.t), list(Obligation.t)) => {
+    let env = SemanticCtx.get_env(ctx);
+    switch (ProofSyntax.exp_to_name(scrut)) {
+    /* A scrutinee still to fill in is unfinished, not divergent. */
+    | None when is_hole(scrut) => ([], [])
+    /* A function's parameter, under the `fun` that binds it, may not be
+     * a value (`SemanticCtx.unevaluated`). */
+    | _ when Option.is_some(SemanticCtx.unevaluated_in(ctx, scrut)) => (
+        [ProofMark.PossiblyDivergentScrutinee],
+        [],
+      )
+    | Some(x) when !Definitions.is_definition(env, x) => ([], [])
+    | Some(_)
+    | None =>
+      let marks =
+        switch (
+          Totality.check(
+            ~statics,
+            ~ctx=SemanticCtx.get_ctx(ctx),
+            Substitution.in_exp(env, scrut),
+          )
+        ) {
+        | Ok () => []
+        | Error(_) => [ProofMark.PossiblyDivergentScrutinee]
+        };
+      let obligations =
+        DomainConditions.scan(scrut)
+        |> List.map(
+             ~f=Discharge.obligation(~step, ~ctx, ~origin, ~kind=Definedness),
+           );
+      (marks, obligations);
+    };
+  };
 };
 
 /* Does `e` denote a value in `ctx`: no possibly-unevaluated variable,
```

</details>

<details open>
<summary><code>src/language/proof/DomainConditions.re</code></summary>

<!-- changetour:hunk file="src/language/proof/DomainConditions.re" baseBlob="50a50f5fa814c217029f41e9a42a49dea9a423b0" -->

```diff
@@ -8,8 +8,11 @@ open Util;
  * The gates in ProofCheck incur one obligation per condition.
  *
  * The scan is path-insensitive: in `if b == 0 then 0 else a / b` the
- * guarded division still emits `b != 0`. A weakest-precondition pass
- * would avoid that; conservative is always sound.
+ * guarded division still emits `b != 0`. The user repairs an over-strong
+ * condition by splitting on the guard and eval-stepping the conditional
+ * away in each branch, where the branch's `case_eq` fact discharges the
+ * condition by lookup. A weakest-precondition pass would avoid that;
+ * conservative is always sound.
  *
  * Coverage:
  *   - `a / b` (Int / SInt / Nat) → `b != 0`. Float division is total
```

</details>

The statics scope each case body as the checker does, so names resolve the same way in both. They also run the ordinary coverage check on the cases, which marks redundant cases and supplies the example pattern that names a missing case in the stepper's message.

<details>
<summary><code>src/language/statics/Statics.re</code> · Statics for a split: type the scrutinee, analyze each pattern against it, and give each body the case_eq or ih_ facts.</summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" summary="Statics for a split: type the scrutinee, analyze each pattern against it, and give each body the case_eq or ih_ facts." baseBlob="de5be2f04510b36dbd0ca9aa9135f98e2401ae4e" -->

```diff
@@ -4694,6 +4721,139 @@ and proof_to_info_map =
       (Some((var, inst)), m);
     };
   };
+  /* `cases` or `induction`. Synthesize the scrutinee's type, analyze each
+     pattern against it, then check each case body with the pattern's
+     bindings in scope. Coverage flags inexhaustive and redundant cases;
+     whether each body is a complete proof is the checker's job.
+     `case_eq_name` is the name of a `cases` split's case equation, and
+     `None` for `induction`. */
+  let go_split = (~case_eq_name: option(Var.t), scrut, cases, m) => {
+    let (scrut_info, scrut, m) = go_exp(scrut, m);
+    let (ps, bodies) = List.unzip(cases);
+    let (pats, m) =
+      map_m(
+        (p, m) => {
+          let (info, p, m) = go_binder(~ana=scrut_info.ty, p, m);
+          ((info, p), m);
+        },
+        ps,
+        m,
+      );
+    /* Each case body sees the facts `ProofCheck.check_split` installs,
+       so a name shadows as it does there. A `cases` case gets the case
+       equation `scrut == pat`, absent when the pattern rebinds a variable
+       of the scrutinee or has a wildcard. An `induction` case loses the
+       facts that mention the scrutinee and gets an `ih_<var>` per
+       recursive position: the goal at the induction with that position
+       in place of the scrutinee. A pattern with a wildcard gets none. The
+       statics don't track the goal, so an inductive hypothesis's
+       statement is left unknown. */
+    let body_ctx = ((info: Info.pat, pat: Pat.t)) => {
+      let id = IdTagged.rep_id(pat);
+      switch (case_eq_name) {
+      | Some(name) =>
+        Pat.has_wild(pat)
+        || CoCtx.has_any(
+             scrut_info.co_ctx,
+             pat |> Pat.bindings |> Binding.variable_names,
+           )
+          ? info.ctx
+          : with_fact(
+              ~ctx=info.ctx,
+              name,
+              ~id,
+              Exp.fresh(BinOp(Poly(Equals), scrut, Exp.of_pat(pat))),
+            )
+      | None =>
+        List.fold_left(
+          ~f=
+            (case_ctx, h) =>
+              Ctx.extend_theorem(
+                case_ctx,
+                {
+                  name: Induction.hypothesis_name(h),
+                  id,
+                  prop: None,
+                },
+              ),
+          ~init=Ctx.forget_facts(Induction.mentions(scrut), info.ctx),
+          Pat.has_wild(pat)
+            ? []
+            : Induction.hypotheses(
+                ProofStatics.of_info_map(m),
+                Typ.normalize(ctx, scrut_info.ty),
+                pat,
+              ),
+        )
+      };
+    };
+    let (bodies, m) =
+      map_m2(
+        (ctx, body, m) => go(~ctx, body, m),
+        List.map(~f=body_ctx, pats),
+        bodies,
+        m,
+      );
+    /* Unlike an expression `case`, a split must be exhaustive to be
+       valid, so inexhaustiveness is an error. The scrutinee is often a
+       bare `forall`-bound variable with no annotation (type `Unknown`),
+       which coverage treats as vacuously covered; so the coverage type is
+       refined from the case patterns (`[]` reveals `List`). A zero-case
+       split proves nothing and is always inexhaustive. */
+    let pat_infos = List.map(~f=fst, pats);
+    let normalized_scrut_ty = Typ.normalize(ctx, scrut_info.ty);
+    let coverage_ty =
+      switch (Typ.term_of(normalized_scrut_ty)) {
+      | Unknown(_) =>
+        pat_infos
+        |> List.map(~f=(pi: Info.pat) => Typ.normalize(ctx, pi.ty))
+        |> List.find(~f=t =>
+             switch (Typ.term_of(t)) {
+             | Unknown(_) => false
+             | _ => true
+             }
+           )
+        |> Option.value(~default=normalized_scrut_ty)
+      | _ => normalized_scrut_ty
+      };
+    let Coverage.CheckMatrix.{exhaustiveness, redundant_rows} =
+      Coverage.check(
+        List.map(~f=Info.pat_constraint, pat_infos),
+        coverage_ty,
+      );
+    /* The mark goes on the split's own form, not the scrutinee. */
+    let marks =
+      switch (cases, exhaustiveness) {
+      | ([], Exhaustive) => [
+          Mark.InexhaustiveMatch(
+            scrut_info.ty,
+            [],
+            Grammar.Pat(Pat.fresh(Wild)),
+          ),
+        ]
+      | (_, Exhaustive) => []
+      | (_, Inexhaustive(unseen_pattern)) => [
+          Mark.InexhaustiveMatch(scrut_info.ty, [], unseen_pattern),
+        ]
+      };
+    let m =
+      List.fold_left(
+        ~f=
+          (m, row) => {
+            let p = List.nth_exn(ps, row);
+            switch (Id.Map.find_opt(IdTagged.rep_id(p), m)) {
+            | Some(Info.InfoPat(info)) =>
+              let info =
+                prepend_pat_mark(info, Mark.Redundant, ~warnings=[], ());
+              add_info(IdTagged.ids(p), InfoPat(info), m);
+            | _ => m
+            };
+          },
+        ~init=m,
+        redundant_rows,
+      );
+    (scrut, List.zip_exn(List.map(~f=snd, pats), bodies), marks, m);
+  };
   switch (p_term.term) {
   | Invalid(_)
   | EmptyHole => add(p_term.term, m)
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="de5be2f04510b36dbd0ca9aa9135f98e2401ae4e" -->

```diff
@@ -4787,11 +4947,22 @@ and proof_to_info_map =
       }),
       m,
     );
+  | Cases(scrut, cases) =>
+    let (scrut, cases, marks, m) =
+      go_split(~case_eq_name=Some("case_eq"), scrut, cases, m);
+    add(~marks, Cases(scrut, cases), m);
+  | Induction(scrut, cases) =>
+    let (scrut, cases, marks, m) =
+      go_split(~case_eq_name=None, scrut, cases, m);
+    add(~marks, Induction(scrut, cases), m);
   | Forall(pat, body) =>
     /* The binders enter the variable namespace, at the type of the
        goal's binder when the goal is known, as the checker binds them
        (`ProofCheck.check_forall`). That binder's type was recorded when
-       the statement was walked. Without it the binder is `Unknown`. */
+       the statement was walked. Without it the binder is `Unknown`, and
+       so are the case patterns of an `induction` on it, which then has
+       no inductive hypotheses (`Induction.hypotheses` reads their types
+       from here). */
     let rec peel = (g: Exp.t) =>
       switch (Exp.term_of(g)) {
       | Parens(inner) => peel(inner)
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/ProofMarkView.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/ProofMarkView.re" baseBlob="cb0f8017d3d7907e0a556c475da7d405af66570f" -->

```diff
@@ -35,9 +35,28 @@ let view_exp = (~globals, exp: Exp.t) =>
     ],
   );
 
-let message = (~globals, m: ProofMark.t): list(Node.t) => {
+let view_any = (~globals, any: Any.t) =>
+  div(
+    ~attrs=[clss(["code-box-container"])],
+    [
+      CodeViewable.view_any(
+        ~globals,
+        ~settings=code_view_settings(globals.settings.core),
+        any,
+      ),
+    ],
+  );
+
+/* `missing`: a pattern no case covers, from the statics, which an
+   uncovered split names. */
+let message =
+    (~globals, ~missing: option(Any.t)=?, m: ProofMark.t): list(Node.t) => {
   let view_exp_box = view_exp(~globals);
   switch (m) {
+  | InductionNotExhaustive when Option.is_some(missing) => [
+      text("No case covers "),
+      view_any(~globals, Option.value_exn(missing)),
+    ]
   | MissingIncoming => [
       text("No incoming goal to act on (an earlier step failed)."),
     ]
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/ProofMarkView.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/ProofMarkView.re" baseBlob="cb0f8017d3d7907e0a556c475da7d405af66570f" -->

```diff
@@ -131,6 +150,17 @@ let message = (~globals, m: ProofMark.t): list(Node.t) => {
   | MalformedGeneralize => [
       text("`generalize` expects a bare in-scope variable."),
     ]
+  | InductionNotExhaustive => [
+      text("The cases don't cover the scrutinee's type."),
+    ]
+  | InductionScrutineeUntyped => [
+      text(
+        "The type of what this splits on is unknown, so its cases can't be checked. Split on a variable with a type, as in `forall xs: [Int] ->`.",
+      ),
+    ]
+  | PossiblyDivergentScrutinee => [
+      text("The split scrutinee may not terminate."),
+    ]
   | UnknownFactReverted => [text("No fact in scope matches this `revert`.")]
   | UnknownInstantiationVar({equality, var}) => [
       text("`" ++ var ++ "` is not a binder of `" ++ equality ++ "`."),
```

</details>

## Writing a split

A split's cases are a new sort, `PRul`: the proof analogue of a `case` expression's rules, with a pattern on the left of `=>` and a proof on the right. Making it a sort lets the existing rule tile `|` serve both. Typing `|` inside a split expands to a rule, remolding gives it the `PRul` row, and the rules chain with their `cases` or `induction` header as `case` rules do.

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="7485c0594032b6e16a422d765b4fb0f918627d81" -->

```diff
@@ -246,6 +246,7 @@ let rows_of: family => list(row) =
           Drv(Exp),
         ),
       ),
+      mk(L, Mold.mk_bin'(P.rule_sep, PRul, Exp, [Pat], Proof)),
     ]
   | Pipeline => [mk_infix(Exp, P.eqs)] // in OCaml, pipeline precedence is in same class as '=', '<', etc.
   | FilterHide => [mk_pre_c(L, P.let_, Exp, [Exp])]
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="7485c0594032b6e16a422d765b4fb0f918627d81" -->

```diff
@@ -314,6 +315,8 @@ let rows_of: family => list(row) =
   | ProofAxiomRev => [mk_op_c(L, Proof, [Exp])]
   | ProofAxiomRevWith => [mk_op_c(L, Proof, [Exp, Exp, Exp])]
   | ProofEval => [mk_op_c(L, Proof, [])]
+  | ProofCases
+  | ProofInduction => [mk_op_c(L, Proof, [PRul])]
   /* `have <exp> proof <subproof> => <body>` */
   | ProofHave => [mk_pre_c(L, P.fun_, Proof, [Exp, Proof])]
   /* The named forms put the fact's name first, as `alias` does:
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="7485c0594032b6e16a422d765b4fb0f918627d81" -->

```diff
@@ -625,10 +628,11 @@ module Expansion = {
 
   /* Get expansion for a token in a specific sort context.
      Returns monotile if no expansion exists for this sort.
-     Exception: Rul context is permissive - it falls back to any
+     Exception: Rul and PRul contexts are permissive - they fall back to any
      expansion, because rules contain operands of other sorts but have no
-     direct forms for things like parens. Proof words stay names in a
-     case's rules. Other sorts remain strict. */
+     direct forms for things like parens. Proof words expand only in a
+     proof's rules, so in a case's rules they stay names. Other sorts remain
+     strict. */
   let get = (sort: Sort.t, t: Token.t): (Label.t, Direction.t) => {
     let matching =
       sorted_expansions
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="7485c0594032b6e16a422d765b4fb0f918627d81" -->

```diff
@@ -637,11 +641,13 @@ module Expansion = {
     | Some((_, _, lbl, dir)) => (lbl, dir)
     | None =>
       switch (sort) {
-      | Rul =>
+      | Rul
+      | PRul =>
         let any_match =
           sorted_expansions
           |> List.find(~f=((tok, s, _, _)) =>
-               String.equal(tok, t) && s != Proof
+               String.equal(tok, t)
+               && (sort == PRul || s != Proof && s != PRul)
              );
         switch (any_match) {
         | Some((_, _, lbl, dir)) => (lbl, dir)
```

</details>

<details open>
<summary><code>src/haz3lcore/tiles/Skel.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/tiles/Skel.re" baseBlob="ce5c46bd499775690648a24b78f301ea8adec08d" -->

```diff
@@ -32,8 +32,13 @@ let is_chainable = (p1: Piece.t, p2: Piece.t): bool =>
     let both_infix = () =>
       Mold.is_infix_op(Tile.mold(t1)) && Mold.is_infix_op(Tile.mold(t2));
     switch (t1.form, t2.form) {
-    /* case rules chain with each other and their case header */
-    | (Form.Compound(Case | Rule), Form.Compound(Rule)) => true
+    /* case, cases and induction rules chain with each other and their
+       header */
+    | (
+        Form.Compound(Case | ProofCases | ProofInduction | Rule),
+        Form.Compound(Rule),
+      ) =>
+      true
     | (Form.Compound(Comma), Form.Compound(Comma)) => both_infix()
     /* semicolons chain within a module or signature body */
     | (Form.Compound(CellJoin), Form.Compound(CellJoin)) =>
```

</details>

<details open>
<summary><code>src/haz3lcore/zipper/action/Insert.re</code> · Typing `|` inside or right after a `cases` or `induction` keyword expands to a case rule.</summary>

<!-- changetour:hunk file="src/haz3lcore/zipper/action/Insert.re" summary="Typing `|` inside or right after a `cases` or `induction` keyword expands to a case rule." baseBlob="d1b18fee27c16f510e92c2aa9743a9ed5a752c5f" -->

```diff
@@ -24,13 +24,40 @@ let expansion = (sort: Sort.t, t: Token.t, z: t): (Label.t, Direction.t) => {
     | Some(a) when Form.has_label_of(a.form, Case) => true
     | _ => false
     };
+  /* `cases` and `induction` own their case rules as case does. */
+  let is_induction = (f: Form.t): bool =>
+    switch (f) {
+    | Form.Compound(ProofCases | ProofInduction) => true
+    | _ => false
+    };
+  let before_induction_shard = (z: t): bool =>
+    List.exists(
+      ~f=
+        (p: Piece.t) =>
+          switch (p) {
+          | Tile({form, shards: [0], _}) => is_induction(form)
+          | _ => false
+          },
+      z.relatives.siblings |> fst,
+    );
+  let inside_induction = (z: t): bool =>
+    switch (Ancestors.parent(z.relatives.ancestors)) {
+    | Some(a) => is_induction(a.form)
+    | None => false
+    };
   switch (t) {
   | _ when Token.is_string_delim(t) || Token.is_quoted_label_delim(t) =>
     /* Special case for constructing string/label literals. */
     ([t ++ t], Left)
-  | "|" when before_case_shard(z) || inside_case(z) =>
-    /* SPECIAL CASE: Case rule delimiter.
-       Inside a case, always expand | to Rule form regardless of local sort.
+  | "|"
+      when
+        before_case_shard(z)
+        || inside_case(z)
+        || before_induction_shard(z)
+        || inside_induction(z) =>
+    /* SPECIAL CASE: Case and induction rule delimiter.
+       Inside a case or induction, always expand | to Rule form regardless
+       of local sort; remolding then picks its Rul or PRul row.
 
        Why this is needed: The Rule form's left nib is Exp (it expects an
        expression). But rule bodies can have type ascriptions like `expr : Type`,
```

</details>

<details open>
<summary><code>src/haz3lcore/tiles/Segment.re</code> · remold_prul: remold a split's child, allowing proof bodies to the right of its rules.</summary>

<!-- changetour:hunk file="src/haz3lcore/tiles/Segment.re" summary="remold_prul: remold a split's child, allowing proof bodies to the right of its rules." baseBlob="7d6237d4bf23f4c660ac970d68d2ec0135679dc9" -->

```diff
@@ -622,6 +623,52 @@ and remold_rul = (shape, seg: t): t =>
       }
     }
   }
+and remold_prul = (shape, seg: t): t =>
+  /* Mirrors remold_rul but allows Proof on the right of a PRul-sorted tile
+     (i.e. ProofRule), since proof-rules bind to Proof bodies.  The scrutinee
+     is an ordinary Exp chain that precedes the first rule tile. */
+  switch (seg) {
+  | [] => []
+  | [hd, ...tl] =>
+    switch (hd) {
+    | Secondary(_)
+    | Grout(_) => [hd, ...remold_prul(shape, tl)]
+    | Projector(p) => [
+        hd,
+        ...remold_prul(snd(ProjectorCore.shapes(p)), tl),
+      ]
+    | Tile(t) =>
+      switch (remold_tile(PRul, shape, t)) {
+      | Some(t) when !Tile.has_end(Right, t) =>
+        let (_, r) = Tile.nibs(t);
+        let remolded = remold(~shape=r.shape, tl, r.sort);
+        [Tile(t), ...remolded];
+      | Some(t) =>
+        switch (Tile.nibs(t)) {
+        | (_, {shape, sort: Exp}) =>
+          let (remolded, shape, rest) =
+            remold_exp_uni(shape, tl, [Sort.PRul]);
+          [Piece.Tile(t), ...remolded] @ remold_prul(shape, rest);
+        | (_, {shape, sort: Pat}) =>
+          let (remolded, shape, rest) =
+            remold_pat_uni(shape, tl, [Sort.PRul]);
+          [Piece.Tile(t), ...remolded] @ remold_prul(shape, rest);
+        | (_, {shape, sort: Proof}) =>
+          let (remolded, shape, rest) =
+            remold_proof_uni(shape, tl, [Sort.PRul]);
+          [Piece.Tile(t), ...remolded] @ remold_prul(shape, rest);
+        | _ => failwith("remold_prul unexpected")
+        }
+      | None =>
+        let (remolded, shape, rest) =
+          remold_exp_uni(shape, [hd, ...tl], []);
+        switch (remolded) {
+        | [] => [Piece.Tile(t), ...remold_prul(shape, tl)]
+        | [_, ..._] => remolded @ remold_prul(shape, rest)
+        };
+      }
+    }
+  }
 and remold_exp = (shape, seg: t): t =>
   switch (seg) {
   | [] => []
```

</details>

Making terms reads the `PRul` child back as a scrutinee and its cases. A partial edit becomes a MultiHole, so it stays reachable. An empty case body between two rules parses as an expression hole, so it is read as a proof hole. Otherwise one empty body would turn the whole split into a MultiHole.

<details open>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code> · is_proof_rules: read a split's rule tiles and bodies, taking an empty body as a proof hole.</summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" summary="is_proof_rules: read a split's rule tiles and bodies, taking an empty body as a proof hole." baseBlob="1ab07672aa4d8b39c283d9560509476e0e989f58" -->

```diff
@@ -203,6 +203,37 @@ let is_drv_rules = ((ts, kids): tiles): option(Aba.t(Drv.Pat.t, Drv.Exp.t)) => {
     |> OptUtil.sequence;
   Aba.mk(ps, clauses);
 };
+let is_proof_rules = ((ts, kids): tiles): option(Aba.t(Pat.t, Proof.t)) => {
+  open OptUtil.Syntax;
+  let+ ps =
+    (ts: list(tile))
+    |> List.map(
+         ~f=fun
+            | (_, (F(Compound(Rule)), [Pat(p)])) => Some(p)
+            | _ => None: tile => option(TermBase.pat_t),
+       )
+    |> OptUtil.sequence
+  /* An empty case body between two rule tiles is grout in a slot whose
+     nib sorts disagree (Proof before it, Exp after), so it parses as an
+     Exp hole. Read it as a Proof hole, or a single empty body would turn
+     the whole split into a MultiHole. */
+  and+ bodies =
+    kids
+    |> List.map(
+         ~f=fun
+            | Proof(body) => Some(body)
+            | Exp({term: EmptyHole, annotation}) =>
+              Some(
+                {
+                  term: EmptyHole,
+                  annotation,
+                }: TermBase.proof_t,
+              )
+            | _ => None: TermBase.any_t => option(TermBase.proof_t),
+       )
+    |> OptUtil.sequence;
+  Aba.mk(ps, bodies);
+};
 
 let ids_of_tiles = (tiles: tiles) => List.map(~f=fst, Aba.get_as(tiles));
 let ids =
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" baseBlob="1ab07672aa4d8b39c283d9560509476e0e989f58" -->

```diff
@@ -1752,6 +1786,16 @@ and proof_term: unsorted => (Proof.term, list(Id.t)) = {
         instantiation,
       }),
     );
+  /* Absorbs the PRul's `|`/`=>` ids, as Case does with Rules. `mk` gets
+     the PRul's leading term and its cases. */
+  let split = (tm, prul: PRul.t, mk) =>
+    switch (prul.term) {
+    | ProofRules(head, cases) =>
+      adopted_ids := prul.annotation.ids @ adopted_ids^;
+      (mk(head, cases), prul.annotation.ids);
+    | Invalid(_)
+    | MultiHole(_) => ret(hole(tm))
+    };
   fun
   | Op(tiles) as tm =>
     switch (tiles) {
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" baseBlob="1ab07672aa4d8b39c283d9560509476e0e989f58" -->

```diff
@@ -1817,6 +1861,10 @@ and proof_term: unsorted => (Proof.term, list(Id.t)) = {
           );
         | _ => ret(hole(tm))
         };
+      | (F(Compound(ProofCases)), [PRul(prul)]) =>
+        split(tm, prul, (scrut, cases) => Cases(scrut, cases))
+      | (F(Compound(ProofInduction)), [PRul(prul)]) =>
+        split(tm, prul, (scrut, cases) => Induction(scrut, cases))
       | (F(Tok(t)), []) when t != " " && !Token.is_explicit_hole(t) =>
         ret(Invalid(t))
       | _ => ret(hole(tm))
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code> · prul: a split's child is a scrutinee with cases, a bare scrutinee, or a MultiHole.</summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" summary="prul: a split's child is a scrutinee with cases, a bare scrutinee, or a MultiHole." baseBlob="1ab07672aa4d8b39c283d9560509476e0e989f58" -->

```diff
@@ -1892,6 +1940,41 @@ and rul = (unsorted): Rul.t => {
   };
 }
 
+/* The child of `cases` and `induction`: `<scrut> | p => <proof> | ...`, or a bare
+   scrutinee with no cases. Any other shape is a MultiHole, so partial
+   edits stay reachable. */
+and prul = (unsorted): PRul.t => {
+  let wrap = (pr: PRul.t): Any.t => PRul(pr);
+  let mk_proof_rules = (scrut: Exp.t, cases) =>
+    return(wrap, ids(unsorted), ProofRules(scrut, cases));
+  let mk_multihole = () =>
+    return(
+      wrap,
+      ids(unsorted),
+      MultiHole(kids_of_unsorted(unsorted)): PRul.term,
+    );
+  switch (unsorted) {
+  | Bin(Exp(scrut), tiles, Proof(last_body)) =>
+    switch (is_proof_rules(tiles)) {
+    | Some((ps, leading_bodies)) =>
+      mk_proof_rules(scrut, List.zip_exn(ps, leading_bodies @ [last_body]))
+    | None => mk_multihole()
+    }
+  /* A bare scrutinee. Its tiles are the scrutinee's own, so the PRul takes
+     no ids (`PRul.ids` falls back to the scrutinee's), as `rul` does. If it
+     took them, the split would adopt them and its info would overwrite the
+     scrutinee's, leaving the scrutinee untyped for the checker. */
+  | Op(_)
+  | Pre(_, Exp(_))
+  | Post(Exp(_), _)
+  | Bin(Exp(_), _, Exp(_)) => {
+      term: ProofRules(exp(unsorted), []),
+      annotation: IdTagged.IdTag.mk_internal([]),
+    }
+  | _ => mk_multihole()
+  };
+}
+
 and unsorted = (sort: Sort.t, skel: Skel.t, seg: Segment.t): unsorted => {
   /* Remove projectors. We do this here as opposed to removing
    * them in an external call to save a whole-syntax pass. */
```

</details>

<details open>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="0f3ea6b54aa6efc9e949ba4f1337576ff1fe8f40" -->

```diff
@@ -127,6 +128,12 @@ and rul_term('a) =
   | MultiHole(list(any_t('a)))
   | Rules(exp_t('a), list((pat_t('a), exp_t('a))))
 and rul_t('a) = Annotated.t(rul_term('a), 'a)
+and prul_term('a) =
+  | Invalid(string)
+  | MultiHole(list(any_t('a)))
+  // Scrutinee + (pattern, proof-body) cases, as the child of `induction`.
+  | ProofRules(exp_t('a), list((pat_t('a), proof_t('a))))
+and prul_t('a) = Annotated.t(prul_term('a), 'a)
 and mod_term('a) =
   | Invalid(string)
   | EmptyHole
```

</details>

<details open>
<summary><code>src/language/term/PRul.re</code> · The PRul term module.</summary>

<!-- changetour:hunk file="src/language/term/PRul.re" summary="The PRul term module." baseBlob="68366a4da3c92903ab1c3cdd96840b407ba8559e" -->

```diff
@@ -0,0 +1,25 @@
+include TermBase.PRul;
+
+[@deriving (show({with_path: false}), sexp, yojson, enumerate)]
+type cls =
+  | ProofRule;
+
+/* Proof-rule sort mirroring Rul, used as the child of the `induction` tile.
+   As with Rul, a PRul may hold a scrutinee with no rules, so id lookup
+   falls back to the scrutinee's ids when the PRul has none of its own. */
+let ids = (~any_ids, {term, annotation: {ids, _}}: t) =>
+  switch (ids) {
+  | [_, ..._] => ids
+  | [] =>
+    switch (term) {
+    | MultiHole([tm, ..._]) => any_ids(tm)
+    | ProofRules(scrut, []) => IdTagged.ids(scrut)
+    | _ => []
+    }
+  };
+
+let rep_id = (~any_ids, tm) =>
+  switch (ids(~any_ids, tm)) {
+  | [] => raise(Invalid_argument("PRul.rep_id"))
+  | [id, ..._] => id
+  };
```

</details>

The explanations describe each split by what its cases receive. Entries for `rewrite`, `from`, `generalize`, `revert` and `alias` now mention `case_eq` and `ih_` facts. The `revert` example now uses the induction it previously had to avoid.

<details>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code> · Explanations and examples for cases and induction.</summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" summary="Explanations and examples for cases and induction." baseBlob="d64cc43554f340e4b357cbe50b324b7c3f516a91" -->

```diff
@@ -234,6 +234,70 @@ let focus = (~selector_id: Id.t, ~body_id: Id.t): Simple.t => {
   };
 };
 
+// Case analysis and induction
+
+let cases = (~scrut_id: Id.t): Simple.t => {
+  let (sc, pt, bd) = (exp("e"), pat("p"), proof("proof"));
+  {
+    group_id: ProofCasesStep,
+    form_id: ProofCasesStep,
+    abstract: (
+      [
+        mk_cases([
+          [space(), sc, space(), mk_proof_rule([slot(pt)]), space(), bd],
+        ]),
+      ],
+      [(Piece.id(sc), scrut_id)],
+    ),
+    explanation:
+      sprintf(
+        "Splits the goal into one case per pattern of the [*expression*](%s), which can be any expression. In each case the expression is replaced by the pattern in the goal, and the fact `case_eq` states `expression == pattern`. The patterns must cover the expression's type, its type must be known, and a computed expression must visibly terminate; a split with no cases covers only a type with no values. Cases give no `ih_` facts: for those, use `induction`. A nested split's `case_eq` hides the outer one: write `alias h = case_eq =>` at the top of a case to keep its equation available as `h` in splits nested inside.",
+        scrut_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofCases1,
+        term:
+          mk_example(
+            "let sign = fun n -> if n > 0 then 1 else 0 in\ntheorem t = forall n: Int -> sign(n) <= 1 proof from sign(n) do step end; cases n > 0\n| true => from if true then 1 else 0 do step end; step\n| false => from if false then 1 else 0 do step end; step\nend in 0",
+          ),
+        message: "Unfolding `sign(n)` leaves an `if` on `n > 0`. In the `true` case that test is `true` in the goal, so the `if` takes its first branch; in the `false` case, its second. Either way the result is at most `1`.",
+      },
+    ],
+  };
+};
+
+let induction = (~scrut_id: Id.t): Simple.t => {
+  let (sc, pt, bd) = (exp("e"), pat("p"), proof("proof"));
+  {
+    group_id: ProofInductionStep,
+    form_id: ProofInductionStep,
+    abstract: (
+      [
+        mk_induction([
+          [space(), sc, space(), mk_proof_rule([slot(pt)]), space(), bd],
+        ]),
+      ],
+      [(Piece.id(sc), scrut_id)],
+    ),
+    explanation:
+      sprintf(
+        "Splits the goal into one case per pattern of the [*expression*](%s), as `cases` does, and in each case adds a fact for every variable of the expression's own type, named after it: `ih_t` for a tail `t`. That fact is the goal with the variable in place of the expression. The patterns must cover the type. A computed expression is first replaced by a fresh variable, so there is no `case_eq`, and facts that mention the expression leave scope in the cases: `revert` a fact before the induction to keep it. Write `generalize` first to get `ih_` facts that are `forall`s, which can be used at other values. An `ih_` fact hides an outer one of the same name; `alias` keeps the outer one.",
+        scrut_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofInduction1,
+        term:
+          mk_example(
+            "type Nt = +Z+S(Nt) in\nlet pos = fun e -> case e | Z => true | S(b) => true end in\ntheorem t = forall e: Nt -> pos(e) proof induction e\n| Z => from pos(Z) do step end\n| S(b) => revert pos(b) => from pos(b) do rewrite ih_b end end; from true ==> pos(S(b)) do step end; from pos(S(b)) do step end\nend in 0",
+          ),
+        message: "The two cases cover `Nt`. The base case evaluates outright; the step case uses the fact `ih_b`, which states the goal for `b`.",
+      },
+    ],
+  };
+};
+
 // Binder manipulation
 
 let forall_step = (~pat_id: Id.t, ~body_id: Id.t): Simple.t => {
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="d64cc43554f340e4b357cbe50b324b7c3f516a91" -->

```diff
@@ -527,6 +591,8 @@ let rec single = (p: Proof.t): Simple.t =>
   | EvalStep => eval_step
   | Focus({selector, body, _}) =>
     focus(~selector_id=Exp.rep_id(selector), ~body_id=Proof.rep_id(body))
+  | Cases(scrut, _cases) => cases(~scrut_id=Exp.rep_id(scrut))
+  | Induction(scrut, _cases) => induction(~scrut_id=Exp.rep_id(scrut))
   | Forall(pat, body) =>
     forall_step(~pat_id=Pat.rep_id(pat), ~body_id=Proof.rep_id(body))
   | Assume(e, h, body) =>
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="d64cc43554f340e4b357cbe50b324b7c3f516a91" -->

```diff
@@ -81,7 +81,7 @@ let axiom = (~name_id: Id.t): Simple.t => {
     abstract: ([mk_axiom([slot(nm)])], [(Piece.id(nm), name_id)]),
     explanation:
       sprintf(
-        "Uses the [*fact*](%s) — a theorem, a builtin rule, or a fact in scope such as `assume` or `have` — as a rule: on a goal that matches its left side, replaces the goal with its right side; inside a `from`, rewrites just the focused part. A fact that is a proposition `P` rather than an equation reads as `P == true`, so it rewrites `P` to `true`. A name means the nearest fact with that name; `alias` reaches one that a nearer fact hides. A rule with `==>` conditions adds them as side conditions of this step. Add `with x = e` when matching can't determine one of the rule's variables.",
+        "Uses the [*fact*](%s) — a theorem, a builtin rule, or a fact in scope such as `assume`, `case_eq`, `ih_t` or `have` — as a rule: on a goal that matches its left side, replaces the goal with its right side; inside a `from`, rewrites just the focused part. A fact that is a proposition `P` rather than an equation reads as `P == true`, so it rewrites `P` to `true`. A name means the nearest fact with that name; `alias` reaches one that a nearer fact hides. A rule with `==>` conditions adds them as side conditions of this step. Add `with x = e` when matching can't determine one of the rule's variables.",
         name_id |> Id.to_string,
       ),
     examples: [
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="d64cc43554f340e4b357cbe50b324b7c3f516a91" -->

```diff
@@ -217,7 +217,7 @@ let focus = (~selector_id: Id.t, ~body_id: Id.t): Simple.t => {
     ),
     explanation:
       sprintf(
-        "Focuses on the first part of the goal that matches the [*selector*](%s), or the nth with `at n`, counting from 1 left to right, and runs the [*steps*](%s) on that part alone. Their result goes back into the goal in its place. In the selector, `$e` matches any expression, `$v` any value and `$x` any variable. It can match under a `fun`, a `forall`, a `let` body or a case arm, and facts about an outer variable of the same name don't apply there. A `forall`'s variable is an unknown value, as under `forall x =>`. A `fun`'s parameter may stand for an unfinished computation, so citing a theorem at it is refused there: state facts about functions for each argument, as `forall x -> f(x) == g(x)`. The steps' side conditions are their own.",
+        "Focuses on the first part of the goal that matches the [*selector*](%s), or the nth with `at n`, counting from 1 left to right, and runs the [*steps*](%s) on that part alone. Their result goes back into the goal in its place. In the selector, `$e` matches any expression, `$v` any value and `$x` any variable. It can match under a `fun`, a `forall`, a `let` body or a case arm, and facts about an outer variable of the same name don't apply there. A `forall`'s variable is an unknown value, as under `forall x =>`. A `fun`'s parameter may stand for an unfinished computation, so `cases` and citing a theorem at it are refused there: state facts about functions for each argument, as `forall x -> f(x) == g(x)`. The steps' side conditions are their own.",
         selector_id |> Id.to_string,
         body_id |> Id.to_string,
       ),
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="d64cc43554f340e4b357cbe50b324b7c3f516a91" -->

```diff
@@ -308,7 +372,7 @@ let generalize = (~exp_id: Id.t, ~body_id: Id.t): Simple.t => {
     ),
     explanation:
       sprintf(
-        "Turns the named [*variable*](%s) back into a `forall`: the [*rest of the proof*](%s) proves `forall x -> goal`. Facts that mention the variable (from `assume` or `have`) leave scope inside, since they are about the old value.",
+        "Turns the named [*variable*](%s) back into a `forall`: the [*rest of the proof*](%s) proves `forall x -> goal`. Before `induction`, this makes the `ih_` facts `forall`s, so they can be used at values other than the one in hand. Facts that mention the variable (`assume`, `case_eq`, earlier `ih_` facts) leave scope inside, since they are about the old value.",
         exp_id |> Id.to_string,
         body_id |> Id.to_string,
       ),
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="d64cc43554f340e4b357cbe50b324b7c3f516a91" -->

```diff
@@ -347,9 +411,9 @@ let revert = (~exp_id: Id.t, ~body_id: Id.t): Simple.t => {
         sub_id: ProofRevert1,
         term:
           mk_example(
-            "theorem t = forall x: Int -> x == 1 ==> x + 1 == 2 proof assume h = x == 1 => revert h => from x do rewrite h end end; from 1 == 1 do step end; from true ==> x + 1 == 2 do step end; from x do rewrite h end end; from 1 + 1 do step end; step in 0",
+            "type Nt = +Z+S(Nt) in\nlet pos = fun e -> case e | Z => true | S(b) => true end in\ntheorem t = forall e: Nt -> pos(e) proof induction e\n| Z => from pos(Z) do step end\n| S(b) => revert pos(b) => from pos(b) do rewrite ih_b end end; from true ==> pos(S(b)) do step end; from pos(S(b)) do step end\nend in 0",
           ),
-        message: "`revert h` puts the fact back into the goal, giving `x == 1 ==> x + 1 == 2`. Rewriting its `x` with `h` gives `1 == 1`, which evaluates to `true`, and evaluation drops the antecedent. `h` is still in scope, so it rewrites the other `x` too.",
+        message: "In the step case the fact `pos(b)` goes into the goal, giving `pos(b) ==> pos(S(b))`. Rewriting it with `ih_b` makes the antecedent `true`, and evaluation drops it.",
       },
     ],
   };
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="d64cc43554f340e4b357cbe50b324b7c3f516a91" -->

```diff
@@ -372,7 +436,7 @@ let revert_with =
     ),
     explanation:
       sprintf(
-        "Moves one instance of the [*fact*](%s) into the goal: the fact must be a `forall` over the [*variable*](%s), which is set to the [*value*](%s), and the [*rest of the proof*](%s) gets that instance as an antecedent. The value must visibly terminate, and its side conditions are added here. This is how a `forall` fact is used at a value other than its own.",
+        "Moves one instance of the [*fact*](%s) into the goal: the fact must be a `forall` over the [*variable*](%s), which is set to the [*value*](%s), and the [*rest of the proof*](%s) gets that instance as an antecedent. The value must visibly terminate, and its side conditions are added here. This is how a `forall` fact, such as an `ih_` fact after `generalize`, is used at a value other than its own.",
         exp_id |> Id.to_string,
         var_id |> Id.to_string,
         inst_id |> Id.to_string,
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="d64cc43554f340e4b357cbe50b324b7c3f516a91" -->

```diff
@@ -484,7 +548,7 @@ let alias = (~name_id: Id.t, ~exp_id: Id.t, ~body_id: Id.t): Simple.t => {
     ),
     explanation:
       sprintf(
-        "Gives a fact in scope a second [*name*](%s) for the [*rest of the proof*](%s). The [*fact*](%s) is given as for `revert`: by name, or written out. Nothing else changes: no side condition, and the goal stays the same. Its use is to keep a fact available when a later step will hide its name: alias an `assume`'s fact before another `assume` of the same name. Writing the proposition out is the only way to reach a fact that is already hidden.",
+        "Gives a fact in scope a second [*name*](%s) for the [*rest of the proof*](%s). The [*fact*](%s) is given as for `revert`: by name, or written out. Nothing else changes: no side condition, and the goal stays the same. Its use is to keep a fact available when a later step will hide its name: alias an outer `case_eq` at the top of a case before a nested split, or an `assume`'s fact before another `assume` of the same name. Writing the proposition out is the only way to reach a fact that is already hidden.",
         name_id |> Id.to_string,
         body_id |> Id.to_string,
         exp_id |> Id.to_string,
```

</details>

## Cases as arms in the stepper

A split row nests one chain per case. Its bar shows the pattern in an editable slot, with the facts the case adds in a trailing `(where ih_t : …)`. `cases` also shows the scrutinee's type. The bar reads those facts off the first row's scope, keeping only the ones the split's own scope lacks, so the bar shows what the checker actually installed.

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -53,6 +54,7 @@ and nested =
   | Leaf
   /* The body of forall, assume, revert, generalize or alias. */
   | Body(list(t))
+  | Cases(list((Pat.t, list(t))))
   | Premises({
       sub: list(t),
       body: list(t),
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -232,6 +240,15 @@ let rec chain =
     | Revert(_, _, body)
     | Generalize(_, body) => row(Step(Body(nested(body))))
     | Alias(_, _, body) => row(Step(Body(rest(body))))
+    | Cases(_, cases)
+    | Induction(_, cases) =>
+      row(
+        Step(
+          Cases(
+            List.map(~f=((pat, body)) => (pat, nested(body)), cases),
+          ),
+        ),
+      )
     | Have(_, _, sub, body) =>
       row(
         Step(
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -281,6 +298,15 @@ let of_theorem = (~proof_map: ProofMap.t, proof: Proof.t): list(t) => {
             kind:
               switch (row.kind) {
               | Step(Body(rows)) => Step(Body(closed(rows)))
+              | Step(Cases(cases)) =>
+                Step(
+                  Cases(
+                    List.map(
+                      ~f=((pat, rows)) => (pat, closed(rows)),
+                      cases,
+                    ),
+                  ),
+                )
               | Step(Premises({sub, body})) =>
                 Step(
                   Premises({
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -318,6 +361,8 @@ let rec all = (rows: list(t)): list(t) =>
           row,
           ...switch (row.kind) {
              | Step(Body(rows)) => all(rows)
+             | Step(Cases(cases)) =>
+               List.concat_map(~f=((_, c)) => all(c), cases)
              | Step(Premises({sub, body})) => all(sub) @ all(body)
              | Step(Focus(rows)) => all(rows)
              | Step(Leaf)
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -2555,10 +2619,14 @@ module View = {
             chain(sub),
           ),
         )
+      | (Cases(case_rows), Cases(scrut, _)) =>
+        split(~keyword="cases", ~typed=true, row, scrut, case_rows)
+      | (Cases(case_rows), Induction(scrut, _)) =>
+        split(~keyword="induction", ~typed=false, row, scrut, case_rows)
       /* Not an arm: the part the goal above underlines, rewritten in a box
        * an arrow runs to from that part, as the write box's does. */
       | (Focus(rows), Focus(_)) => focus_box(row, rows)
-      | (Leaf | Body(_) | Premises(_) | Focus(_), _) => []
+      | (Leaf | Body(_) | Cases(_) | Premises(_) | Focus(_), _) => []
       };
     }
     /* A focus's steps, in a box an arrow runs to from the part they
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code> · The split block: one arm per case, with its pattern, its facts and, for a refused arm, why.</summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" highlights="new:2668-2760" summary="The split block: one arm per case, with its pattern, its facts and, for a refused arm, why." baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -2596,6 +2664,128 @@ module View = {
           ],
         ),
       ];
+    }
+    and split = (~keyword, ~typed, row: Rows.t, scrut: Exp.t, case_rows) => {
+      let step = row.step;
+      let anchor = Proof.rep_id(step);
+      /* The facts a case adds to the split's scope: the case equation or
+       * the inductive hypotheses. */
+      let outer_facts =
+        Rows.ctx(row)
+        |> Option.map(~f=SemanticCtx.facts)
+        |> Option.value(~default=[])
+        |> List.map(~f=((_, id, _)) => id);
+      let hypotheses = (rows: list(Rows.t)) =>
+        switch (rows) {
+        | [first, ..._] =>
+          Rows.ctx(first)
+          |> Option.map(~f=SemanticCtx.facts)
+          |> Option.value(~default=[])
+          |> List.filter(~f=((_, id, _)) =>
+               !List.mem(outer_facts, id, ~equal=Id.equal)
+             )
+          |> List.rev_map(~f=((name, _, fact)) =>
+               [
+                 derived_name(name),
+                 bar_word(":"),
+                 derived(
+                   Exp(
+                     ProofRule.conclusion_exp(ProofRule.exp_to_rule(fact)),
+                   ),
+                 ),
+               ]
+             )
+        | [] => []
+        };
+      /* `(where ih_t : …, ih_u : …)`, or nothing for a case that adds no
+       * fact. */
+      let where_ = (rows: list(Rows.t)) =>
+        switch (hypotheses(rows)) {
+        | [] => []
+        | facts => [
+            div_c(
+              "step-arm-where",
+              [bar_word("(where")]
+              @ List.concat(
+                  List.mapi(
+                    ~f=
+                      (i, fact) =>
+                        i == 0 ? fact : [bar_punct(","), ...fact],
+                    facts,
+                  ),
+                )
+              @ [bar_punct(")")],
+            ),
+          ]
+        };
+      let case = (i, (pat: Pat.t, rows)) => {
+        let pattern =
+          splice(
+            ~step,
+            ~slot=Pattern(i),
+            ~target=
+              SubEditor.Target.(
+                child(~anchor, 0)
+                |> descend(NthTile(["|", "=>"], i), ~child=0)
+              ),
+            Pat(pat),
+          );
+        /* A refused arm says why on a lozenge at the end of its bar, as a
+         * broken step does on its line. Its steps have no goal to act on,
+         * so they show as waiting. */
+        let refused = Rows.refused_binding(row, pat);
+        let unreached = refused != None;
+        let (note, lozenge) =
+          switch (refused) {
+          | Some(var) => (
+              [],
+              [
+                Row.lozenge(
+                  ~popup=
+                    ProofMarkView.message(
+                      ~globals,
+                      BinderCaptures({var: var}),
+                    ),
+                  Node.text("case"),
+                ),
+              ],
+            )
+          | None => (where_(rows), [])
+          };
+        [
+          div_c(
+            "step-arm-bar",
+            [bar_keyword("case"), pattern] @ note @ lozenge,
+          ),
+          div_c("step-slot", chain(~unreached, rows)),
+        ];
+      };
+      /* The scrutinee is edited in place, in the bar that opens the C. */
+      let scrut_bar =
+        div_c(
+          "step-arm-bar",
+          [
+            bar_keyword(keyword),
+            bar_word("on"),
+            splice(
+              ~step,
+              ~slot=Scrut,
+              ~target=
+                SubEditor.Target.(
+                  child(~anchor, 0)
+                  |> until(BeforeOrEnd(NthTile(["|", "=>"], 0)))
+                ),
+              Exp(scrut),
+            ),
+          ]
+          @ (typed ? typed_of(Exp.rep_id(scrut)) : []),
+        );
+      [
+        div_c(
+          "step-section arm",
+          [scrut_bar] @ List.concat(List.mapi(~f=case, case_rows)),
+        ),
+      ];
     };
     let settings_modal =
       is_toplevel && globals.settings.core.evaluation.show_settings
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -1950,6 +1960,12 @@ module View = {
     let bar_word = text => div_c("step-arm-word", [Node.text(text)]);
     let derived = any => div_c("step-arm-code", [code(any)]);
     let derived_name = name => derived(Exp(Exp.fresh(Var(name))));
+    /* `: <type>`, the type the statics gave the term `id`. */
+    let typed_of = (id: Id.t) =>
+      switch (Statics.Map.ty_of(id, info_map)) {
+      | Some(ty) => [bar_word(":"), derived(Typ(ty))]
+      | None => []
+      };
     /* `: <type>` for a variable a step binds, as its body's first row
      * sees it: the statics give a proof's binder no type of its own. */
     let typed_var = (p: Pat.t, rows: list(Rows.t)) =>
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -1965,6 +1981,9 @@ module View = {
         |> Option.value(~default=[])
       | _ => []
       };
+    /* Punctuation that hugs the word before it: `,` and `)`. */
+    let bar_punct = text =>
+      div_c("step-arm-word step-arm-punct", [Node.text(text)]);
     /* The steps written for `steps` at `row`: bridged to the step after a
      * hole, with each focus's selector generalized. */
     let final_steps = (row: Rows.t, steps: list(Proof.t)) =>
```

</details>

<details open>
<summary><code>src/web/www/style/stepper.css</code> · Styles for punctuation, the where-run of facts, and a refused arm's lozenge.</summary>

<!-- changetour:hunk file="src/web/www/style/stepper.css" summary="Styles for punctuation, the where-run of facts, and a refused arm's lozenge." baseBlob="a8d62995d82ce69361d090d418d81566b509cd10" -->

```diff
@@ -833,13 +833,33 @@
   white-space: nowrap;
 }
 
+.step-arm-punct {
+  margin-left: -0.4em;
+}
+
 /* The code in a bar is the code font at the size goals use, against the
  * bar's smaller words. */
 .step-arm-bar .step-arm-code,
 .step-arm-bar .inline-editor-wrapper {
   font-size: calc(1em / 0.85);
 }
 
+/* A case's facts, `(where ih_t : …)`, one run that wraps as a whole. */
+.step-arm-where {
+  display: flex;
+  flex-direction: row;
+  flex-wrap: wrap;
+  align-items: center;
+  gap: 0.4em;
+}
+
+/* A refused arm's lozenge, at the end of its bar: drawn as a step's, in
+ * the page's text rather than the bar's. */
+.step-arm-bar > .step-justification-wrap {
+  margin-left: auto;
+  color: var(--text-default);
+}
+
 /* Code printed in a dark bar takes the bar's light text, all tokens
  * alike. Editable chips keep their own colours. */
 .step-arm-code * {
```

</details>

When a pattern binds a name that the goal already uses, the checker refuses that arm and doesn't check its steps. The arm's bar shows why on a lozenge, and its rows read as blocked instead of pending, with a note that nothing reaches them. A non-exhaustive split's popup names the missing pattern, which the statics provide. A split whose scrutinee is still a hole opens the box to type it.

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -309,6 +335,23 @@ let is_unproven = (~proof_map: ProofMap.t, row: t): bool =>
   && passes_goal_through(row.step)
   && ProofMap.status_of_proof(proof_map, row.step) != Some(true);
 
+/* The name a split's arm binds that the checker refused, as the goal
+ * already uses it: the arm's goal would capture that use, so the arm's
+ * steps aren't checked. */
+let refused_binding = (split: t, pat: Pat.t): option(Var.t) => {
+  let bound = pat |> Pat.bindings |> Binding.variable_names;
+  Option.value_map(split.entry, ~default=[], ~f=(e: ProofMap.entry) =>
+    e.marks
+  )
+  |> List.find_map(~f=(mark: ProofMark.t) =>
+       switch (mark) {
+       | BinderCaptures({var}) when List.mem(bound, var, ~equal=String.equal) =>
+         Some(var)
+       | _ => None
+       }
+     );
+};
+
 /* Every row, nested chains included. */
 let rec all = (rows: list(t)): list(t) =>
   List.concat_map(
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -2213,12 +2242,23 @@ module View = {
       | [{kind: End, _}, above, ..._] => after_split(Some(above))
       | _ => false
       };
+    let unreached_note = unreached =>
+      unreached
+        ? Some("Nothing reaches this step: the split above isn't checked.")
+        : None;
+    /* `unreached`: the rows are a case of a split the checker refused, so
+     * nothing will give them goals. */
     let rec chain =
-            (~top=false, ~target=!is_toplevel, rows: list(Rows.t))
+            (
+              ~top=false,
+              ~target=!is_toplevel,
+              ~unreached=false,
+              rows: list(Rows.t),
+            )
             : list(Node.t) => [
       Node.div(
         ~attrs=[Attr.classes(["stepper", "cell-result"])],
-        rows_view(~top, ~prev_broken=None, rows)
+        rows_view(~top, ~unreached, ~prev_broken=None, rows)
         @ (
           target
           && !refuted
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -2228,17 +2268,24 @@ module View = {
         ),
       ),
     ]
-    and rows_view = (~top, ~prev_broken, rows: list(Rows.t)): list(Node.t) => {
+    and rows_view =
+        (~top, ~unreached=false, ~prev_broken, rows: list(Rows.t))
+        : list(Node.t) => {
       let last =
         ListUtil.last_opt(rows) |> Option.map(~f=(r: Rows.t) => r.key);
       let (nodes, _, _) =
         List.fold_left(
           ~f=
             ((nodes, prev_broken, above), row: Rows.t) => {
-              let status = Rows.Status.of_row(row);
+              let status =
+                switch (Rows.Status.of_row(row)) {
+                | Pending when unreached => Rows.Status.Blocked
+                | status => status
+                };
               let node =
                 view_row(
                   ~top,
+                  ~unreached,
                   ~after_split=row.kind == End && after_split(above),
                   ~prev_broken,
                   ~status,
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -2256,6 +2303,7 @@ module View = {
     and view_row =
         (
           ~top,
+          ~unreached,
           /* An end row under a step whose arms take its goal over: `≡ true`
            * and the stepper's controls. */
           ~after_split=false,
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -2271,6 +2319,18 @@ module View = {
       | Step(_) when !globals.settings.core.evaluation.stepper_history => []
       | Step(nested) =>
         let step = row.step;
+        let missing =
+          switch (Statics.Map.lookup(Proof.rep_id(step), info_map)) {
+          | Some(info) =>
+            List.find_map(
+              ~f=
+                fun
+                | Mark.InexhaustiveMatch(_, _, example) => Some(example)
+                | _ => None,
+              Info.marks_of(info),
+            )
+          | None => None
+          };
         let conditions = Rows.side_conditions(row);
         let expanded =
           switch (Model.find(row.key, model)) {
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -2316,8 +2376,10 @@ module View = {
           ~status,
           ~show_equiv=Model.find(row.key, model) != None,
           ~after_broken=prev_broken != None,
+          ~blocked_note=?unreached_note(unreached),
           ~checking=checking(row),
           ~delete=Some(edit_syntax(Picker.Patches.remove(step))),
+          ~missing,
           ~editor_view=goal_view(~hints=false, ~prev_broken, row),
           ~justification=Node.text(justification(step)),
           ~dots,
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -2329,6 +2391,7 @@ module View = {
           | Some(rows) =>
             rows_view(
               ~top,
+              ~unreached,
               ~prev_broken=Rows.Status.broken_mark(status),
               rows,
             )
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -2451,6 +2514,7 @@ module View = {
             ~status,
             ~show_equiv=true,
             ~after_broken=prev_broken != None,
+            ~blocked_note=?unreached_note(unreached),
             ~pending=unproven,
             ~checking=checking(row),
             ~delete,
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -1178,6 +1184,8 @@ module View = {
            * takes a while. */
           ~checking: bool=false,
           ~delete: option(Ui_effect.t(unit)),
+          /* A pattern no case of a split covers, which its popup names. */
+          ~missing: option(Any.t)=None,
           ~editor_view: Node.t,
           ~justification: Node.t,
           /* Collapsed side conditions, drawn left of the lozenge. */
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -1193,7 +1201,7 @@ module View = {
         | Incomplete => (["incomplete"], [])
         | Broken(mark) => (
             ["broken"],
-            ProofMarkView.message(~globals, mark),
+            ProofMarkView.message(~globals, ~missing?, mark),
           )
         | Blocked => (["blocked"], [Node.text(blocked_note)])
         };
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -1931,6 +1939,8 @@ module View = {
         /* The editor holding the proof text, which the sub-editors splice
          * into. */
         ~backing: CodeEditable.Channel.t,
+        /* The statics of the proof text. */
+        ~info_map: Statics.Map.t,
         ~proof_map: ProofMap.t,
         proof: Proof.t,
         model: Model.t,
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="bf097aed05727dd266068c46b76f40c51d566945" -->

```diff
@@ -880,6 +880,7 @@ module View = {
             model: cell.editor,
             inject: a => inject(StepperEditorAction(a)),
           },
+          ~info_map=CodeEditable.Model.get_statics(cell.editor).info_map,
           ~proof_map=cell.proof_map,
           CellStepper.proof(cell),
           cell.stepper,
```

</details>

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" baseBlob="c92894075010dc0e8bba3a3e5a27dfc593959cda" -->

```diff
@@ -394,6 +394,7 @@ module View = {
           ~is_toplevel=false,
           ~edit_syntax,
           ~backing=main_editor,
+          ~info_map=model.info_map,
           ~proof_map,
           proof,
           stepper,
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -987,12 +989,14 @@ module Update = {
 };
 
 module Focus = {
-  /* Which sub-editor of a step: a form's argument, or the name it gives a
-   * fact. */
+  /* Which sub-editor of a step: a form's argument, the name it gives a
+   * fact, a split's scrutinee, or its i-th case's pattern. */
   [@deriving (show({with_path: false}), sexp, yojson)]
   type slot =
     | Arg
-    | Name;
+    | Name
+    | Scrut
+    | Pattern(int);
 
   [@deriving (show({with_path: false}), sexp, yojson)]
   type t =
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -2037,6 +2056,16 @@ module View = {
       | (Some(patch), None, Some(_), Assume(_) | Have(_)) =>
         write_patch(row, steps, patch)
       | (Some(patch), None, Some(arg_id), _) => into(patch, arg_id, Arg)
+      /* A split on a scrutinee still to fill in has no case, and so no
+       * box, yet. */
+      | (
+          Some(patch),
+          None,
+          None,
+          Cases({term: EmptyHole, _} as scrut, []) |
+          Induction({term: EmptyHole, _} as scrut, []),
+        ) =>
+        into(patch, Exp.rep_id(scrut), Scrut)
       | (Some(patch), None, None, _)
       | (Some(patch), Some(_), _, _) => write_patch(row, steps, patch)
       };
```

</details>

Stepper tests cover the nested rows, the missing-case message, refused arms and layout. The KeepText layout tests land here because they use an induction proof: each stepper write must keep the text the user wrote around it.

<details open>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="2ed390c1e8d37496f7e51b4f0eb0df990742b09a" -->

```diff
@@ -138,6 +138,12 @@ let premises = (row: Rows.t): (list(Rows.t), list(Rows.t)) =>
   | _ => Alcotest.fail("not a have: " ++ kind(row))
   };
 
+let cases = (row: Rows.t): list(list(Rows.t)) =>
+  switch (row.kind) {
+  | Step(Cases(cases)) => List.map(~f=snd, cases)
+  | _ => Alcotest.fail("not an induction: " ++ kind(row))
+  };
+
 let first = (rows: list(Rows.t)): Rows.t =>
   switch (rows) {
   | [row, ..._] => row
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · A cases row nests each case's rows, with the pattern in place of the scrutinee.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="A cases row nests each case's rows, with the pattern in place of the scrutinee." baseBlob="2ed390c1e8d37496f7e51b4f0eb0df990742b09a" -->

```diff
@@ -327,6 +333,82 @@ module Walk = {
         check(string, "it proves the goal", "true", goal(last(f.rows)));
       },
     ),
+    test_case(
+      "a cases row nests each case's rows",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            "theorem t = forall (b : Bool) -> b || false == b proof cases b | true => ? | false => ? end in t",
+          );
+        let cases = cases(first(f.rows));
+        check(int, "two cases", 2, List.length(cases));
+        check(
+          list(string),
+          "each case's goal has its pattern for the scrutinee",
+          ["true || false == true", "false || false == false"],
+          List.map(~f=rows => goal(first(rows)), cases),
+        );
+        check(
+          bool,
+          "each case's scope has its case equation",
+          true,
+          List.for_all(
+            ~f=
+              rows =>
+                List.Assoc.mem(
+                  facts(first(rows)),
+                  "case_eq",
+                  ~equal=String.equal,
+                ),
+            cases,
+          ),
+        );
+      },
+    ),
+    test_case(
+      "an induction case's scope has its inductive hypotheses and no case equation",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            "theorem t = forall (xs : [Int]) -> xs == xs proof induction xs | [] => ? | y :: rest => ? end in t",
+          );
+        switch (cases(first(f.rows))) {
+        | [nil, cons] =>
+          check(
+            list(string),
+            "the cons case's new facts",
+            ["ih_rest"],
+            List.map(~f=fst, facts(first(cons)))
+            |> List.filter(~f=name =>
+                 !
+                   List.Assoc.mem(
+                     facts(first(nil)),
+                     name,
+                     ~equal=String.equal,
+                   )
+               ),
+          );
+          check(
+            bool,
+            "no case has a case equation",
+            false,
+            List.Assoc.mem(
+              facts(first(nil)),
+              "case_eq",
+              ~equal=String.equal,
+            )
+            || List.Assoc.mem(
+                 facts(first(cons)),
+                 "case_eq",
+                 ~equal=String.equal,
+               ),
+          );
+        | _ => Alcotest.fail("expected two cases")
+        };
+      },
+    ),
     test_case(
       "a step that doesn't apply is broken",
       `Quick,
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · A missing case is named once, with the statics' example when there is one.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="A missing case is named once, with the statics' example when there is one." baseBlob="2ed390c1e8d37496f7e51b4f0eb0df990742b09a" -->

```diff
@@ -349,6 +431,63 @@ module Walk = {
         };
       },
     ),
+    test_case(
+      "a missing case is named once, in the checker's sentence",
+      `Quick,
+      () => {
+        let globals = Web.Globals.Model.init();
+        let texts = nodes =>
+          List.filter_map(
+            ~f=
+              fun
+              | Virtual_dom.Vdom.Node.Text(s) => Some(s)
+              | _ => None,
+            nodes,
+          );
+        check(
+          list(string),
+          "with the statics' example",
+          ["No case covers "],
+          texts(
+            Web.ProofMarkView.message(
+              ~globals,
+              ~missing=Pat(Pat.fresh(Wild)): Language.Any.t,
+              InductionNotExhaustive,
+            ),
+          ),
+        );
+        check(
+          list(string),
+          "without one",
+          ["The cases don't cover the scrutinee's type."],
+          texts(Web.ProofMarkView.message(~globals, InductionNotExhaustive)),
+        );
+      },
+    ),
+    test_case(
+      "a split takes its goal over, so nothing follows it in the chain",
+      `Quick,
+      () => {
+        let hands_off = src =>
+          Rows.hands_off_goal(first(Fixture.mk(src).rows));
+        check(
+          bool,
+          "an induction",
+          true,
+          hands_off(
+            "theorem t = forall xs: [Int] -> xs @ [] == xs proof induction xs end in t",
+          ),
+        );
+        check(
+          bool,
+          "a rewrite",
+          false,
+          hands_off(
+            "theorem t = 1 + 4 == 5 proof from 1 + 4 == 5 do rewrite refl end end in t",
+          ),
+        );
+      },
+    ),
   ];
 };
 
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · Steps offered inside an induction case, at a call's argument and at the call.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="Steps offered inside an induction case, at a call's argument and at the call." baseBlob="2ed390c1e8d37496f7e51b4f0eb0df990742b09a" -->

```diff
@@ -1367,6 +1506,40 @@ module Regressions = {
         check(option(string), "Step", None, selected(f));
       },
     ),
+    test_case(
+      "a step inside a call's argument is offered at the argument, and β at the call",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            "let len = fun xs -> case xs | [] => 0 | _ :: t => 1 + len(t) end in theorem t = forall xs: [Int] -> len(xs @ []) == len(xs) proof induction xs | [] => ? | y :: ys => ? end in t",
+          );
+        let row = first(List.hd_exn(cases(first(f.rows))));
+        let goal = Fixture.goal(f, row);
+        check(
+          list(string),
+          "offered",
+          ["len([])", "[] @ []", "len([] @ [])"],
+          offered(goal),
+        );
+        List.iteri(
+          ~f=
+            (n, _) =>
+              switch (Picker.take_step(goal, n)) {
+              | Some(pick) =>
+                check(
+                  bool,
+                  written(Picker.focused(pick)) ++ " checks",
+                  true,
+                  Picker.outgoing(goal, goal.written, Picker.focused(pick))
+                  != None,
+                )
+              | None => Alcotest.fail("an offered step writes nothing")
+              },
+          goal.eval_steps,
+        );
+      },
+    ),
     test_case(
       "a strategy's `?` argument leaves its step unfinished, not wrong",
       `Quick,
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · An arm whose pattern binds a name the goal uses is refused.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="An arm whose pattern binds a name the goal uses is refused." baseBlob="2ed390c1e8d37496f7e51b4f0eb0df990742b09a" -->

```diff
@@ -1900,6 +2073,30 @@ in
         );
       },
     ),
+    test_case(
+      "an arm whose pattern binds a name the goal uses is refused",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            "theorem t = forall xs: [Int] -> forall x: Int -> forall z: Int -> (xs @ [x]) @ [z] == xs @ [x, z] proof induction xs | [] => ? | [x] => ? | z :: rest => ? end in t",
+          );
+        let row = first(f.rows);
+        switch (row.kind) {
+        | Step(Cases(cases)) =>
+          check(
+            list(option(string)),
+            "refused",
+            [None, Some("x"), Some("z")],
+            List.map(
+              ~f=((pat, _)) => Rows.refused_binding(row, pat),
+              cases,
+            ),
+          )
+        | _ => Alcotest.fail("the first row is not a split")
+        };
+      },
+    ),
     test_case(
       "a focus ordinal counts occurrences in the goal as shown",
       `Quick,
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · An induction's cases are arms in the layout.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="An induction's cases are arms in the layout." baseBlob="2ed390c1e8d37496f7e51b4f0eb0df990742b09a" -->

```diff
@@ -2113,6 +2310,48 @@ module Structure = {
         );
       },
     ),
+    test_case(
+      "a form's body and an induction's cases are arms",
+      `Quick,
+      () => {
+        let forall =
+          Fixture.mk(
+            "theorem t = true ==> forall x : Int -> x == x proof assume h = true => forall x => from x == x do rewrite refl end end in t",
+          );
+        let assume = first(forall.rows);
+        check(
+          layout,
+          "assume",
+          Block({
+            conditions: [],
+            arms: true,
+          }),
+          Rows.layout(assume, ~expanded=[]),
+        );
+        check(
+          layout,
+          "forall",
+          Block({
+            conditions: [],
+            arms: true,
+          }),
+          Rows.layout(first(body(assume)), ~expanded=[]),
+        );
+        let induction =
+          Fixture.mk(
+            "theorem t = forall xs : [Int] -> xs == xs proof induction xs | [] => ? | y :: ys => ? end in t",
+          );
+        check(
+          layout,
+          "induction",
+          Block({
+            conditions: [],
+            arms: true,
+          }),
+          Rows.layout(first(induction.rows), ~expanded=[]),
+        );
+      },
+    ),
     test_case(
       "have and alias keep their goal: the body continues the chain",
       `Quick,
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · Selecting the printer's parentheses in a case's goal selects what they enclose.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="Selecting the printer's parentheses in a case's goal selects what they enclose." baseBlob="2ed390c1e8d37496f7e51b4f0eb0df990742b09a" -->

```diff
@@ -3492,6 +3731,82 @@ module Offers = {
         );
       },
     ),
+    test_case(
+      "a mouse selection of the printer's parentheses, as their two shards around what they enclose, selects what they enclose",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            "theorem t = forall y: Int -> forall xs: [Int] -> (y :: xs) @ [] == y :: xs proof induction xs | [] => ? | u :: t => from (y :: u :: t) @ [] do step end; ? end in t",
+          );
+        let row = List.nth_exn(cases(first(f.rows)), 1) |> List.last_exn;
+        let goal = Fixture.goal(f, row);
+        check(
+          string,
+          "the goal",
+          "y:: (u:: t @ []) == y:: u:: t",
+          print(goal.written),
+        );
+        let rec parens = (seg: Segment.t) =>
+          List.find_map(seg, ~f=(p: Piece.t) =>
+            switch (p) {
+            | Tile(t) when Poly.equal(t.form, Form.Compound(Parens)) =>
+              Some(t)
+            | Tile(t) => List.find_map(t.children, ~f=parens)
+            | _ => None
+            }
+          );
+        let editor = goal.editor.editor;
+        let tile =
+          switch (parens(Zipper.unselect_and_zip(editor.state.zipper))) {
+          | Some(t) => t
+          | None => Alcotest.fail("no parentheses in the goal's editor")
+          };
+        /* What a drag from before `(` to after `)` selects. */
+        let content =
+          [
+            Piece.Tile({
+              ...tile,
+              shards: [0],
+              children: [],
+            }),
+          ]
+          @ List.concat(tile.children)
+          @ [
+            Piece.Tile({
+              ...tile,
+              shards: [1],
+              children: [],
+            }),
+          ];
+        let zipper = editor.state.zipper;
+        let goal = {
+          ...goal,
+          editor: {
+            ...goal.editor,
+            editor: {
+              ...editor,
+              state: {
+                ...editor.state,
+                zipper: {
+                  ...zipper,
+                  selection: {
+                    ...zipper.selection,
+                    content,
+                  },
+                },
+              },
+            },
+          },
+        };
+        check(
+          option(string),
+          "selected",
+          Some("u:: t @ []"),
+          Option.map(~f=print, Picker.Goal.selected(goal)),
+        );
+      },
+    ),
     test_case(
       "with a call on the left selected, the ghost shows all the call becomes, not a piece of it",
       `Quick,
```

</details>

<details open>
<summary><code>test/Test_ListCaseStep.re</code></summary>

<!-- changetour:hunk file="test/Test_ListCaseStep.re" baseBlob="5a255ad13c09fe7bf1e9dfdece94b5a41d553d75" -->

```diff
@@ -35,6 +35,15 @@ let both_nil =
 let first_goal = (f: Fixture.t): Picker.Goal.t =>
   Fixture.goal(f, Test_StepperView.first(f.rows));
 
+/* The first row of induction case `i`. */
+let case_row = (f: Fixture.t, i): Rows.t =>
+  switch (
+    List.nth(Test_StepperView.cases(Test_StepperView.first(f.rows)), i)
+  ) {
+  | Some(rows) => Test_StepperView.first(rows)
+  | None => Alcotest.fail("no case " ++ string_of_int(i))
+  };
+
 let offered = (goal: Picker.Goal.t): list(EvaluatorStep.step) =>
   List.filter_map(
     ~f=
```

</details>

<details>
<summary><code>test/Test_ListCaseStep.re</code> · Helper: take the first offered step in an induction case.</summary>

<!-- changetour:hunk file="test/Test_ListCaseStep.re" summary="Helper: take the first offered step in an induction case." baseBlob="5a255ad13c09fe7bf1e9dfdece94b5a41d553d75" -->

```diff
@@ -149,6 +158,29 @@ let test_taking_it_writes_a_checked_step = () => {
   };
 };
 
+/* Takes the first offered step in induction case `i`, writes it into the
+ * case's hole, and checks the written step. */
+let take_in_case = (i, ~hole, ~exp, ~outgoing) => {
+  let f = Fixture.mk(~name="every", every_by_cases);
+  let goal = Fixture.goal(f, case_row(f, i));
+  let (selector, idx) =
+    switch (offered(goal)) {
+    | [_, ..._] => written_focus(goal, 0, ~exp)
+    | [] => Alcotest.fail("no step offered")
+    };
+  let src =
+    replace_once(
+      ~sub=hole ++ " => ?",
+      ~by=hole ++ " => " ++ focused_eval(~exp=selector, ~idx),
+      every_by_cases,
+    );
+  switch (case_row(Fixture.mk(~name="every", src), i)) {
+  | {kind: Step(_), step: {term: Focus(_), _}, entry: Some(entry), _} =>
+    check_entry(entry, ~outgoing)
+  | _ => Alcotest.fail("the case is not a checked eval step")
+  };
+};
+
 /* One step per side, each highlighting its side and writing the index
  * under which the checker reduces that side. */
 let test_each_occurrence_writes_its_index = () => {
```

</details>

<details open>
<summary><code>test/Test_ListCaseStep.re</code></summary>

<!-- changetour:hunk file="test/Test_ListCaseStep.re" baseBlob="5a255ad13c09fe7bf1e9dfdece94b5a41d553d75" -->

```diff
@@ -193,6 +225,17 @@ let tests = (
       `Quick,
       test_taking_it_writes_a_checked_step,
     ),
+    test_case("in the [] case body", `Quick, () =>
+      take_in_case(
+        0,
+        ~hole="[]",
+        ~exp="all_lists([])",
+        ~outgoing=Some("true == true"),
+      )
+    ),
+    test_case("in the x :: t case body", `Quick, () =>
+      take_in_case(1, ~hole="x :: t", ~exp="all_lists(x:: t)", ~outgoing=None)
+    ),
     test_case(
       "equal occurrences each write their own index",
       `Quick,
```

</details>

<details open>
<summary><code>test/Test_ProofLayout.re</code></summary>

<!-- changetour:hunk file="test/Test_ProofLayout.re" baseBlob="8170523271880a79123847029eeb96e2f5fe64bc" -->

```diff
@@ -612,6 +612,14 @@ module Edit = {
     | _ => p
     };
 
+  /* The last step of the `i`th case of a split. */
+  let last_of_case = (i: int, p: Proof.t): Proof.t =>
+    switch (p.term) {
+    | Cases(_, cases)
+    | Induction(_, cases) => last_step(snd(List.nth_exn(cases, i)))
+    | _ => Alcotest.fail("not a split")
+    };
+
   /* Replaces the node `target` picks from the proof of `name`. */
   let patch =
       (
```

</details>

<details>
<summary><code>test/Test_ProofLayout.re</code> · Layout: a step added inside an induction case adds one line.</summary>

<!-- changetour:hunk file="test/Test_ProofLayout.re" summary="Layout: a step added inside an induction case adds one line." baseBlob="8170523271880a79123847029eeb96e2f5fe64bc" -->

```diff
@@ -694,6 +702,56 @@ module Edit = {
         );
       },
     ),
+    test_case(
+      "a step added inside an induction's case adds one line",
+      `Quick,
+      () => {
+        let z = Lazy.force(examples_zipper);
+        check(
+          string,
+          "invol",
+          replace_first(
+            ~before="    rewrite refl end\n  | x :: t =>",
+            ~after="    rewrite refl end;\n    step\n  | x :: t =>",
+            serialize(z),
+          ),
+          serialize(
+            patch(
+              ~target=last_of_case(0),
+              ~replacement=last => Proof.fresh(Seq(last, eval_step())),
+              "invol",
+              z,
+            ),
+          ),
+        );
+      },
+    ),
+    test_case(
+      "a removed step takes its line with it",
+      `Quick,
+      () => {
+        let z = Lazy.force(examples_zipper);
+        let step = last_of_case(1, proof_of("snoc", zipper_term(z)));
+        check(
+          string,
+          "snoc",
+          replace_first(
+            ~before=
+              "    from rev(y :: t) do rewrite rev_cons end end;\n    rewrite refl end\n  end",
+            ~after="    from rev(y :: t) do rewrite rev_cons end end\n  end",
+            serialize(z),
+          ),
+          serialize(
+            Haz3lcore.EditorTransform.apply_patch(
+              z,
+              Haz3lcore.EditorTransform.mk_proof_remove_patch(
+                ~target_id=Proof.rep_id(step),
+              ),
+            ),
+          ),
+        );
+      },
+    ),
     test_case(
       "a first step stays on the theorem's line, a second makes a block",
       `Quick,
```

</details>

<details>
<summary><code>test/Test_ProofLayout.re</code> · KeepText tests: what each stepper write leaves of the text the user wrote.</summary>

<!-- changetour:hunk file="test/Test_ProofLayout.re" summary="KeepText tests: what each stepper write leaves of the text the user wrote." baseBlob="8170523271880a79123847029eeb96e2f5fe64bc" -->

```diff
@@ -734,8 +792,337 @@ module Edit = {
   ];
 };
 
+/* What each stepper write leaves of the text the user wrote: comments
+   and hand layout around and inside the edited steps stay, and only the
+   new text is laid out. Each test checks the whole text after the write,
+   that every comment survives, and that the text parses to the program
+   the write makes. */
+module KeepText = {
+  module Patches = Web.StepperPicker.Patches;
+  module Terms = Web.StepperPicker.Terms;
+  module Rewrite = Haz3lcore.EditorTransform.Rewrite;
+  let serialize = Edit.serialize;
+  let zipper_term = Edit.zipper_term;
+
+  let program = {|# about t #
+theorem t = forall xs: [Int] -> rev(rev(xs)) == xs proof
+  # first #
+  induction xs  # scrut #
+  | [] =>
+    from rev([]) do rewrite rev_nil end end;  # base one #
+    from rev([]) do  rewrite rev_nil  end end;   rewrite refl end
+  | x :: t =>
+    # step #
+    from rev(x :: t) do rewrite rev_cons end end;
+    from rev(rev(t)) do
+      rewrite ih_t end;   # in focus #
+      step
+    end;
+    rewrite refl end  # last #
+  end
+in t|};
+
+  let rec steps = (p: Proof.t): list(Proof.t) =>
+    switch (p.term) {
+    | Seq(a, b) => steps(a) @ steps(b)
+    | _ => [p]
+    };
+
+  let induction = (z): Proof.t => Edit.proof_of("t", zipper_term(z));
+
+  /* The steps of the induction's `i`th case. */
+  let case = (i: int, z): list(Proof.t) =>
+    switch (induction(z).term) {
+    | Cases(_, cases)
+    | Induction(_, cases) => steps(snd(List.nth_exn(cases, i)))
+    | _ => Alcotest.fail("not a split")
+    };
+
+  let row = (kind: Web.StepperRows.kind, step: Proof.t): Web.StepperRows.t => {
+    key: (Proof.rep_id(step), kind == End ? Outgoing : Incoming),
+    step,
+    kind,
+    entry: None,
+    goal: None,
+    acts_on: None,
+    continues: true,
+  };
+
+  let comments = (text: string): list(string) => {
+    let rec from = pos =>
+      switch (Stdlib.String.index_from_opt(text, pos, '#')) {
+      | None => []
+      | Some(start) =>
+        switch (Stdlib.String.index_from_opt(text, start + 1, '#')) {
+        | None => []
+        | Some(stop) => [
+            String.sub(text, ~pos=start, ~len=stop - start + 1),
+            ...from(stop + 1),
+          ]
+        }
+      };
+    from(0) |> List.sort(~compare);
+  };
+
+  /* The program the patch makes, printed fresh and parsed back. */
+  let patched = (z, patch: Haz3lcore.EditorTransform.patch): Exp.t => {
+    let root = zipper_term(z);
+    let proof = (target_id, replacement) =>
+      Rewrite.proof_in_exp(~target_id, replacement, root);
+    let new_root =
+      switch (patch) {
+      | ExpPatch({target_id, replacement, _}) =>
+        Rewrite.exp(~target_id, replacement, root) |> Option.map(~f=snd)
+      | ProofPatch({target_id, replacement, _}) =>
+        proof(target_id, replacement) |> Option.map(~f=snd)
+      | ProofRemovePatch({target_id}) =>
+        let (target_id, replacement) =
+          Rewrite.step_removal(
+            ~target_id,
+            Rewrite.seq_parent_in_exp(~target_id, root),
+          );
+        proof(target_id, replacement) |> Option.map(~f=snd);
+      };
+    switch (new_root) {
+    | Some(e) =>
+      e
+      |> Haz3lcore.ExpToSegment.exp_to_segment(
+           ~settings=Haz3lcore.ExpToSegment.Settings.editable(~inline=true),
+         )
+      |> Haz3lcore.Printer.of_segment(~holes="?", ~refractors=[])
+      |> parse_exp
+    | None => Alcotest.fail("the patch's target isn't in the program")
+    };
+  };
+
+  let check_write =
+      (
+        ~src=program,
+        ~lost: list(string)=[],
+        ~expected: string,
+        patch: Haz3lcore.Zipper.t => Haz3lcore.EditorTransform.patch,
+      ) => {
+    let z = parse_zipper(src);
+    let patch = patch(z);
+    let out = serialize(Haz3lcore.EditorTransform.apply_patch(z, patch));
+    check(string, "text", expected, out);
+    check(
+      list(string),
+      "comments",
+      List.filter(
+        ~f=c => !List.mem(lost, c, ~equal=String.equal),
+        comments(src),
+      ),
+      comments(out),
+    );
+    check(
+      bool,
+      "parses to the patched program",
+      true,
+      Exp.fast_equal(patched(z, patch), parse_exp(out)),
+    );
+  };
+
+  let eval = () => Proof.fresh(EvalStep);
+
+  let tests = [
+    test_case("Enter after a case's last step adds one line", `Quick, () =>
+      check_write(
+        ~expected=
+          Edit.replace_first(
+            ~before="   rewrite refl end\n",
+            ~after="   rewrite refl end;\n    step\n",
+            program,
+          ),
+        z =>
+        Patches.write(row(End, Util.ListUtil.last(case(0, z))), eval())
+      )
+    ),
+    test_case(
+      "Enter after a line ending in a comment leaves the comment there",
+      `Quick,
+      () =>
+      check_write(
+        ~expected=
+          Edit.replace_first(
+            ~before="rewrite refl end  # last #\n",
+            ~after="rewrite refl end;  # last #\n    step\n",
+            program,
+          ),
+        z =>
+        Patches.write(row(End, Util.ListUtil.last(case(1, z))), eval())
+      )
+    ),
+    test_case("Tab before a step adds one line above it", `Quick, () =>
+      check_write(
+        ~expected=
+          Edit.replace_first(
+            ~before="    from rev(rev(t)) do\n",
+            ~after="    step;\n    from rev(rev(t)) do\n",
+            program,
+          ),
+        z =>
+        Patches.write(
+          row(Step(Leaf), List.nth_exn(case(1, z), 1)),
+          eval(),
+        )
+      )
+    ),
+    test_case("a step joined to a focus's steps adds one line", `Quick, () =>
+      check_write(
+        ~expected=
+          Edit.replace_first(
+            ~before="      step\n    end;",
+            ~after="      step;\n      step\n    end;",
+            program,
+          ),
+        z =>
+        switch (List.nth_exn(case(1, z), 1).term) {
+        | Focus({body, _}) => Patches.join(body, eval())
+        | _ => Alcotest.fail("not a focus")
+        }
+      )
+    ),
+    test_case(
+      "a strategy's wrapping form goes in above the step and its comment",
+      `Quick,
+      () =>
+      check_write(
+        ~expected=
+          Edit.replace_first(
+            ~before="  | x :: t =>\n",
+            ~after=
+              "  | x :: t =>\n    (\n      generalize t =>\n        ?\n    );\n",
+            program,
+          ),
+        z =>
+        Patches.write(
+          row(Step(Leaf), List.hd_exn(case(1, z))),
+          Proof.fresh(Terms.generalize(~exp=Exp.fresh(Var("t")))),
+        )
+      )
+    ),
+    test_case("removing a step removes it and its `;` only", `Quick, () =>
+      check_write(
+        ~expected=
+          Edit.replace_first(
+            ~before=
+              "\n    from rev([]) do  rewrite rev_nil  end end;   rewrite",
+            ~after="\n    rewrite",
+            program,
+          ),
+        z =>
+        Patches.remove(List.nth_exn(case(0, z), 1))
+      )
+    ),
+    test_case("removing a chain's last step removes its `;`", `Quick, () =>
+      check_write(
+        ~expected=
+          Edit.replace_first(
+            ~before="    end;\n    rewrite refl end  # last #\n",
+            ~after="    end  # last #\n",
+            program,
+          ),
+        z =>
+        Patches.remove(Util.ListUtil.last(case(1, z)))
+      )
+    ),
+    test_case("a second step turns a one-line proof into a block", `Quick, () =>
+      check_write(
+        ~src="theorem t = 1 == 1 proof  step # done # in t",
+        ~expected="theorem t = 1 == 1 proof\n  step;\n  step # done #\nin t",
+        z =>
+        Patches.write(row(End, Edit.proof_of("t", zipper_term(z))), eval())
+      )
+    ),
+    test_case("Tab keeps steps the user put on one line", `Quick, () =>
+      check_write(
+        ~src=
+          "theorem t = (1 + 1) * (1 + 1) == 4 proof\n  from 1 + 1 at 2 do step end;   from 1 + 1 do step end;\n  step\nin t",
+        ~expected=
+          "theorem t = (1 + 1) * (1 + 1) == 4 proof\n  from 1 + 1 at 2 do step end;   from 1 + 1 do step end;\n  step;\n  step\nin t",
+        z =>
+        Patches.write(
+          row(End, Edit.last_step(Edit.proof_of("t", zipper_term(z)))),
+          eval(),
+        )
+      )
+    ),
+    test_case(
+      "flipping an axiom's direction rewrites only its keyword", `Quick, () =>
+      check_write(
+        ~src="theorem t = 1 == 1 proof\n  rewrite  # which #  refl end\nin t",
+        ~expected=
+          "theorem t = 1 == 1 proof\n  rewriteleft  # which #  refl end\nin t",
+        z => {
+          let step = Edit.proof_of("t", zipper_term(z));
+          switch (step.term) {
+          | AxiomStep(a) =>
+            Haz3lcore.EditorTransform.mk_proof_patch(
+              ~target_id=Proof.rep_id(step),
+              {
+                ...step,
+                term:
+                  AxiomStep({
+                    ...a,
+                    direction: Util.Direction.toggle(a.direction),
+                  }),
+              },
+            )
+          | _ => Alcotest.fail("not an axiom step")
+          };
+        },
+      )
+    ),
+    test_case(
+      "the caret stays by the text it was at",
+      `Quick,
+      () => {
+        let with_caret = (z: Haz3lcore.Zipper.t) =>
+          Haz3lcore.Printer.of_zipper(~holes="?", ~caret="¦", z);
+        let at = (step: Proof.t, z) =>
+          switch (
+            Haz3lcore.Move.jump_to_side_of_id(Left, z, Proof.rep_id(step))
+          ) {
+          | Some(z) => z
+          | None => Alcotest.fail("can't put the caret at the step")
+          };
+        let write = z =>
+          Haz3lcore.EditorTransform.apply_patch(
+            z,
+            Patches.write(
+              row(End, Util.ListUtil.last(case(0, z))),
+              eval(),
+            ),
+          );
+        let z = parse_zipper(program);
+        let edited = Util.ListUtil.last(case(0, z));
+        let later = List.nth_exn(case(1, z), 1);
+        List.iter(
+          ~f=
+            ((name, step, before)) =>
+              check_contains(
+                ~msg=name,
+                with_caret(write(at(step, z))),
+                "¦" ++ before,
+              ),
+          [
+            (
+              "at the step written after",
+              edited,
+              "rewrite refl end;\n    step",
+            ),
+            ("at a later step", later, "from rev(rev(t)) do"),
+          ],
+        );
+      },
+    ),
+  ];
+};
+
 let tests = [
   ("ProofLayout.Forms", form_tests),
   ("ProofLayout.Examples", examples_tests),
   ("ProofLayout.Edits", Edit.tests),
+  ("ProofLayout.KeepText", KeepText.tests),
 ];
```

</details>

## Proofs that use splits

The checker tests pin the difference between the two splits, the gates and the coverage rules. Longer proofs exercise them together: equivalences that need `generalize` before `induction`, and a small simply typed lambda calculus whose decision procedures must pass the totality gate. A reproduction of a user's program checks that every row the stepper reaches has a checker entry.

<details>
<summary><code>test/evaluator/Test_CasesInduction.re</code> · cases versus induction: case_eq or ih_ facts, which facts leave scope, and induction on a computed value.</summary>

<!-- changetour:hunk file="test/evaluator/Test_CasesInduction.re" summary="cases versus induction: case_eq or ih_ facts, which facts leave scope, and induction on a computed value." baseBlob="7ab46e6a596a0a4f76f4aee5d6cefe1627c5c059" -->

```diff
@@ -0,0 +1,417 @@
+open Alcotest;
+open Language;
+open Test_Evaluator_Prelude;
+open Test_ProofMap.Harness;
+open Poly;
+
+/* The two splits. `cases e` gives each case the case equation
+ * `e == pat` and no inductive hypothesis. `induction e` gives each case
+ * its inductive hypotheses and no case equation, a computed `e` is first
+ * generalized, and the facts that mention `e` are out of scope in its
+ * cases. Nothing gives both: an inductive hypothesis kept beside a fact
+ * tying the case to the scrutinee's actual value would prove too much. */
+
+let tl = "let tl = fun xs -> case xs | [] => [] | _ :: t => t end in ";
+
+/* The bodies of the root split's cases. */
+let case_bodies = (proof: Proof.t): list(Proof.t) => {
+  let rec split = (p: Proof.t) =>
+    switch (p.term) {
+    | Cases(_, cases)
+    | Induction(_, cases) => List.map(~f=snd, cases)
+    | Assume(_, _, body)
+    | Forall(_, body) => split(body)
+    | Have(_, _, sub, _) => split(sub)
+    | _ => Alcotest.fail("no split at the root")
+    };
+  split(proof);
+};
+
+/* Printed without spaces, which the printer places loosely. */
+let printed = (e: Exp.t): string =>
+  print_exp(e) |> String.split(~on=' ') |> String.concat(~sep="");
+
+/* The facts in scope in a case body, by name, with their statements. */
+let facts = (pm: ProofMap.t, body: Proof.t): list((string, string)) =>
+  switch (ProofMap.lookup(Proof.rep_id(body), pm)) {
+  | Some({ctx, _}) =>
+    SemanticCtx.facts(ctx)
+    |> List.map(~f=((name, _, fact)) => (name, printed(fact)))
+  | None => Alcotest.fail("no scope recorded for the case")
+  };
+
+let check_goal = (msg, expected, pm, body) =>
+  check(string, msg, expected, printed(incoming_of(pm, body)));
+
+let check_fact = (msg, ~name, expected, pm, body) =>
+  check(
+    option(string),
+    msg,
+    expected,
+    List.Assoc.find(facts(pm, body), name, ~equal=String.equal),
+  );
+
+let both_cases = (src: string): (ProofMap.t, Proof.t, Proof.t) => {
+  let (pm, proof) = run(src);
+  switch (case_bodies(proof)) {
+  | [nil, cons] => (pm, nil, cons)
+  | _ => Alcotest.fail("expected two cases")
+  };
+};
+
+let test_induction_has_no_case_equation = () => {
+  let (pm, nil, cons) =
+    both_cases(
+      "theorem t = forall xs: [Int] -> xs == xs proof induction xs | [] => ? | y :: rest => ? end in t",
+    );
+  check_fact("no case equation for []", ~name="case_eq", None, pm, nil);
+  check_fact("no case equation for ::", ~name="case_eq", None, pm, cons);
+  check_fact(
+    "the inductive hypothesis",
+    ~name="ih_rest",
+    Some("rest==rest"),
+    pm,
+    cons,
+  );
+};
+
+let test_cases_has_no_inductive_hypothesis = () => {
+  let (pm, _, cons) =
+    both_cases(
+      "theorem t = forall xs: [Int] -> xs == xs proof cases xs | [] => ? | y :: rest => ? end in t",
+    );
+  check_fact(
+    "the case equation",
+    ~name="case_eq",
+    Some("xs==y::rest"),
+    pm,
+    cons,
+  );
+  check_fact("no inductive hypothesis", ~name="ih_rest", None, pm, cons);
+};
+
+/* With `xs == [1]` in scope beside the unconditional `ih_rest`, the cons
+ * case could prove anything about `xs`. */
+let test_induction_hides_facts_about_a_variable = () => {
+  let src = "theorem t = forall xs: [Int] -> forall n: Int -> n == 1 ==> xs == [1] ==> xs == xs proof assume hn = n == 1 => assume h = xs == [1] => induction xs | [] => ? | y :: rest => ? end in t";
+  let (pm, nil, cons) = both_cases(src);
+  check_fact("the fact about xs is out of scope", ~name="h", None, pm, nil);
+  check_fact("the fact about xs is out of scope", ~name="h", None, pm, cons);
+  check_fact(
+    "a fact that doesn't mention xs stays",
+    ~name="hn",
+    Some("n==1"),
+    pm,
+    cons,
+  );
+};
+
+let test_cases_keeps_facts_about_a_variable = () => {
+  let (pm, _, cons) =
+    both_cases(
+      "theorem t = forall xs: [Int] -> xs == [1] ==> xs == xs proof assume h = xs == [1] => cases xs | [] => ? | y :: rest => ? end in t",
+    );
+  check_fact(
+    "the fact about xs stays",
+    ~name="h",
+    Some("xs==[1]"),
+    pm,
+    cons,
+  );
+};
+
+/* Induction on a computed value is induction on a fresh variable in its
+ * place. The cases' goals and hypotheses have the pattern in place of
+ * `tl(xs)`, and nothing in scope says what `tl(xs)` is. */
+let test_induction_generalizes_a_computed_scrutinee = () => {
+  let (pm, nil, cons) =
+    both_cases(
+      tl
+      ++ "theorem t = forall xs: [Int] -> tl(xs) == [] ==> tl(xs) == tl(xs) proof assume h = tl(xs) == [] => induction tl(xs) | [] => ? | y :: rest => ? end in t",
+    );
+  check_goal("the [] case's goal", "[]==[]", pm, nil);
+  check_goal("the :: case's goal", "y::rest==y::rest", pm, cons);
+  check_fact(
+    "the inductive hypothesis",
+    ~name="ih_rest",
+    Some("rest==rest"),
+    pm,
+    cons,
+  );
+  check_fact("no case equation", ~name="case_eq", None, pm, nil);
+  check_fact(
+    "the fact about tl(xs) is out of scope",
+    ~name="h",
+    None,
+    pm,
+    nil,
+  );
+};
+
+let test_cases_on_a_computed_scrutinee = () => {
+  let (pm, _, cons) =
+    both_cases(
+      tl
+      ++ "theorem t = forall xs: [Int] -> tl(xs) == [] ==> tl(xs) == tl(xs) proof assume h = tl(xs) == [] => cases tl(xs) | [] => ? | y :: rest => ? end in t",
+    );
+  check_fact(
+    "the case equation",
+    ~name="case_eq",
+    Some("tl(xs)==y::rest"),
+    pm,
+    cons,
+  );
+  check_fact("no inductive hypothesis", ~name="ih_rest", None, pm, cons);
+  check_fact(
+    "the fact about tl(xs) stays",
+    ~name="h",
+    Some("tl(xs)==[]"),
+    pm,
+    cons,
+  );
+};
+
+/* Induction on `[1]` gives the `::` case `ih_t: false`, the goal itself.
+ * Sound only because the `[]` case has no case equation `[1] == []` to
+ * close it with, so it stays open. */
+let test_induction_on_a_literal_proves_nothing = () => {
+  let (pm, proof) =
+    run_named(
+      "bad",
+      "theorem bad = false proof induction [1] | [] => rewrite case_eq end | h :: t => rewrite ih_t end end in bad",
+    );
+  check(
+    bool,
+    "the [] case can't cite a case equation",
+    true,
+    has_mark_kind(
+      pm,
+      proof,
+      fun
+      | ProofMark.UnknownEquality("case_eq") => true
+      | _ => false,
+    ),
+  );
+  check(
+    bool,
+    "not proven",
+    false,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
+  );
+};
+
+/* A split's cases have to cover its scrutinee's type, so a split with
+ * none is not exhaustive, unless the type has no values, where it proves
+ * its goal. */
+let empty_split = (src: string) => {
+  let (pm, proof) = run(src);
+  (
+    ProofMap.marks_of(Proof.rep_id(proof), pm),
+    ProofMap.full_status_of_proof(pm, proof),
+  );
+};
+
+let test_empty_split_is_not_exhaustive = () =>
+  List.iter(
+    ~f=
+      src =>
+        check(
+          bool,
+          src,
+          true,
+          switch (empty_split(src)) {
+          | ([ProofMark.InductionNotExhaustive], _) => true
+          | _ => false
+          },
+        ),
+    [
+      "theorem t = forall b: Bool -> b == b proof cases b end in t",
+      "theorem t = forall xs: [Int] -> xs == xs proof induction xs end in t",
+    ],
+  );
+
+/* A split with no cases whose scrutinee isn't a variable. With no `|`
+ * tiles, the split's child is the scrutinee alone, whose ids the split
+ * used to adopt, so its info overwrote the scrutinee's type and the
+ * scrutinee read as untyped. Its type is known (`[]` is a list, of
+ * unknown element type), so it is not exhaustive, not untyped. */
+let test_empty_split_on_computed_scrutinee = () => {
+  let rec split = (p: Proof.t) =>
+    switch (p.term) {
+    | Cases(_)
+    | Induction(_) => p
+    | Seq(_, next)
+    | Forall(_, next) => split(next)
+    | _ => Alcotest.fail("no split")
+    };
+  List.iter(
+    ~f=
+      src => {
+        let (pm, proof) = run(src);
+        check(
+          bool,
+          src,
+          true,
+          ProofMap.marks_of(Proof.rep_id(split(proof)), pm)
+          == [ProofMark.InductionNotExhaustive],
+        );
+      },
+    [
+      "theorem t = forall n: Int -> n > 0 || true proof cases n > 0 end in t",
+      "let sign = fun n -> if n > 0 then 1 else 0 in theorem t = forall n: Int -> sign(n) <= 1 proof from sign(n) do step end; cases n > 0 end in t",
+      "theorem t = [] == [] proof induction [] end in t",
+    ],
+  );
+};
+
+let test_empty_split_on_void_proves = () => {
+  let (marks, status) =
+    empty_split("theorem t = forall v: Void -> false proof cases v end in t");
+  check(bool, "no marks", true, marks == []);
+  check(bool, "proven", true, status == ProofMap.Proven);
+};
+
+/* A case pattern in parens or with an ascription is the scrutinee in
+ * the case, not a strict part of it, so it is not one of its own
+ * inductive hypotheses: that hypothesis would be the case's goal. */
+let wrapped_case = (pat: string) => {
+  let src =
+    "theorem t = forall xs: [Int] -> xs == [] proof induction xs | [] => rewrite refl end | "
+    ++ pat
+    ++ " => from y :: t do rewrite ih end end; rewrite refl end end in t";
+  let (pm, proof) = run(src);
+  let hypotheses =
+    switch (case_bodies(proof)) {
+    | [_, cons] =>
+      facts(pm, cons)
+      |> List.map(~f=fst)
+      |> List.filter(~f=name => String.is_prefix(name, ~prefix="ih"))
+    | _ => Alcotest.fail("expected two cases")
+    };
+  (ProofMap.full_status_of_proof(pm, proof), hypotheses);
+};
+
+let test_wrapped_case_is_not_its_own_hypothesis = (pat, ()) => {
+  let (status, hypotheses) = wrapped_case(pat);
+  check(bool, "not proven", false, status == ProofMap.Proven);
+  check(list(string), "the hypotheses", ["ih_t"], hypotheses);
+};
+
+/* Inside a `have`, whose statement's binders are introduced by an
+ * explicit `forall l =>`, an induction case gets its inductive
+ * hypotheses as in a theorem, where the statement's binders are
+ * introduced on their own: in the checker's scope, and in the statics',
+ * so that citing `ih_u` resolves. */
+let test_induction_in_have_has_hypotheses = () => {
+  let src = "theorem t = true proof have h = forall l: [Int] -> forall a: Int -> l == l proof forall l => forall a => induction l | [] => ? | z :: u => ? end => ? in t";
+  let exp = parse_exp(src);
+  let (state, statics, elab) = eval_with_proof(exp);
+  let pm = EvaluatorState.get_proof_map(state);
+  let cons =
+    switch (case_bodies(proof_of(elab))) {
+    | [_, cons] => cons
+    | _ => Alcotest.fail("expected two cases")
+    };
+  check_fact(
+    "the inductive hypothesis",
+    ~name="ih_u",
+    Some("u==u"),
+    pm,
+    cons,
+  );
+  let in_statics =
+    switch (Statics.Map.lookup(Proof.rep_id(cons), statics)) {
+    | Some(Info.InfoProof({ctx, _})) =>
+      Option.is_some(Ctx.lookup_theorem(ctx, "ih_u"))
+    | _ => Alcotest.fail("no statics recorded for the case")
+    };
+  check(bool, "the statics have ih_u in scope", true, in_statics);
+};
+
+/* The reported proof: citing `ih_u` inside the `have` is not refused. */
+let test_have_cites_its_inductive_hypothesis = () => {
+  let src = "let rev = fun xs -> case xs | [] => [] | y :: t => rev(t) @ [y] end in theorem t = true proof have snoc = forall l: [Int] -> forall a: Int -> rev(l @ [a]) == a :: rev(l) proof forall l => forall a => induction l | [] => ? | z :: u => from z :: u @ [a] do step end; from rev(z :: (u @ [a])) do step end; from rev(u @ [a]) do rewrite ih_u end end; ? end => ? in t";
+  let (pm, proof) = run(src);
+  check_mark_free("the steps citing ih_u", pm, proof);
+};
+
+let tests = (
+  "CasesInduction",
+  [
+    test_case(
+      "a split with no cases is not exhaustive",
+      `Quick,
+      test_empty_split_is_not_exhaustive,
+    ),
+    test_case(
+      "a split with no cases on a computed scrutinee is typed",
+      `Quick,
+      test_empty_split_on_computed_scrutinee,
+    ),
+    test_case(
+      "a split with no cases on Void proves its goal",
+      `Quick,
+      test_empty_split_on_void_proves,
+    ),
+    test_case(
+      "an induction case has no case equation",
+      `Quick,
+      test_induction_has_no_case_equation,
+    ),
+    test_case(
+      "a cases case has no inductive hypothesis",
+      `Quick,
+      test_cases_has_no_inductive_hypothesis,
+    ),
+    test_case(
+      "an induction case doesn't see facts about its scrutinee",
+      `Quick,
+      test_induction_hides_facts_about_a_variable,
+    ),
+    test_case(
+      "a cases case keeps facts about its scrutinee",
+      `Quick,
+      test_cases_keeps_facts_about_a_variable,
+    ),
+    test_case(
+      "induction generalizes a computed scrutinee",
+      `Quick,
+      test_induction_generalizes_a_computed_scrutinee,
+    ),
+    test_case(
+      "cases on a computed scrutinee",
+      `Quick,
+      test_cases_on_a_computed_scrutinee,
+    ),
+    test_case(
+      "induction on a literal proves nothing",
+      `Quick,
+      test_induction_on_a_literal_proves_nothing,
+    ),
+    test_case(
+      "a case pattern in parens is not its own hypothesis",
+      `Quick,
+      test_wrapped_case_is_not_its_own_hypothesis("(y :: t)"),
+    ),
+    test_case(
+      "an ascribed case pattern is not its own hypothesis",
+      `Quick,
+      test_wrapped_case_is_not_its_own_hypothesis("(y :: t : [Int])"),
+    ),
+    test_case(
+      "a case pattern in two wrappers keeps its inner hypotheses",
+      `Quick,
+      test_wrapped_case_is_not_its_own_hypothesis("((y :: t))"),
+    ),
+    test_case(
+      "an induction inside a have has its inductive hypotheses",
+      `Quick,
+      test_induction_in_have_has_hypotheses,
+    ),
+    test_case(
+      "an induction inside a have can cite its hypothesis",
+      `Quick,
+      test_have_cites_its_inductive_hypothesis,
+    ),
+  ],
+);
```

</details>

<details open>
<summary><code>test/evaluator/Test_Definedness.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Definedness.re" baseBlob="9d1c5c454ff51e25c527e29f00d64a3c2797d87b" -->

```diff
@@ -14,6 +14,11 @@ open Poly;
 let check_count = (msg, expected, obs) =>
   Alcotest.check(Alcotest.int, msg, expected, List.length(obs));
 
+let is_divergent_scrutinee: ProofMark.t => bool =
+  fun
+  | ProofMark.PossiblyDivergentScrutinee => true
+  | _ => false;
+
 /* An open instantiation containing division: `x := y / z` scans to the
  * denominator condition `z != 0`, which stays Pending (open goals are
  * never evaluated). */
```

</details>

<details>
<summary><code>test/evaluator/Test_Definedness.re</code> · The scrutinee gate, and exhaustiveness refusing an untyped or uncovered split.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Definedness.re" summary="The scrutinee gate, and exhaustiveness refusing an untyped or uncovered split." baseBlob="9d1c5c454ff51e25c527e29f00d64a3c2797d87b" -->

```diff
@@ -128,6 +133,222 @@ let test_recursive_call_in_eval_step_ungated = () => {
   );
 };
 
+/* --- Split / induction gate -------------------------------------------- */
+
+/* Structural induction on a bare quantified variable emits nothing. The
+ * binder is annotated so this tests the divergence gate alone: an
+ * unannotated binder is refused separately, for having an unknown
+ * scrutinee type (tests below). */
+let test_induction_bare_variable_no_gate = () => {
+  let src = {|theorem t = forall b: Bool -> b == b proof induction b | true => from true == true do rewrite refl end end | false => from false == false do rewrite refl end end end in t|};
+  let (pm, proof, obs) = obligations(src);
+  check_count("bare-variable induction emits zero obligations", 0, obs);
+  Alcotest.check(
+    Alcotest.bool,
+    "no PossiblyDivergentScrutinee mark",
+    false,
+    has_mark_kind(pm, proof, is_divergent_scrutinee),
+  );
+};
+
+/* A computed bool scrutinee (split) is domain-scanned: splitting on
+ * `x / y == 1` emits `y != 0` on the induction node, path-insensitively,
+ * before any branch is entered. */
+let test_split_computed_scrutinee_emits_condition = () => {
+  let src = {|theorem t = forall x -> forall y -> x / y == x / y proof induction x / y == 1 | true => ? | false => ? end in t|};
+  let (pm, proof, obs) = obligations(src);
+  check_count("split emits the denominator condition", 1, obs);
+  switch (obs) {
+  | [ob] =>
+    check_exp("the condition is y != 0", "y != 0", ob.goal);
+    Alcotest.check(
+      Alcotest.bool,
+      "the condition is pending",
+      true,
+      Obligation.is_pending(ob),
+    );
+  | _ => ()
+  };
+  Alcotest.check(
+    Alcotest.bool,
+    "a total computed scrutinee is not refused",
+    false,
+    has_mark_kind(pm, proof, is_divergent_scrutinee),
+  );
+};
+
+/* A computed scrutinee that calls a recursive function is refused. */
+let test_split_divergent_scrutinee_refused = () => {
+  let src = {|let f = fun n -> if n > 0 then f(n - 1) else 0 in theorem t = forall x -> x == x proof induction f(1) == 0 | true => ? | false => ? end in t|};
+  let (pm, proof, _obs) = obligations(src);
+  Alcotest.check(
+    Alcotest.bool,
+    "PossiblyDivergentScrutinee mark is emitted",
+    true,
+    has_mark_kind(pm, proof, is_divergent_scrutinee),
+  );
+};
+
+/* --- Induction exhaustiveness: the scrutinee's type must be known ----- */
+
+/* A case split reduces `forall x -> P(x)` to one obligation per case,
+ * which is only valid if the cases exhaust what `x` ranges over, so the
+ * check needs to know the scrutinee's type. When it is `Unknown` the
+ * induction is refused (`InductionScrutineeUntyped`) rather than counted
+ * as vacuously covered, as the edit-time statics do with the same
+ * `Coverage.check`. */
+
+let is_induction_untyped: ProofMark.t => bool =
+  fun
+  | ProofMark.InductionScrutineeUntyped => true
+  | _ => false;
+
+let is_induction_not_exhaustive: ProofMark.t => bool =
+  fun
+  | ProofMark.InductionNotExhaustive => true
+  | _ => false;
+
+let status_of = (src: string): ProofMap.full_status => {
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  ProofMap.full_status_of_proof(pm, proof_of_named("t", elab));
+};
+
+let check_not_proven = (msg, src) =>
+  Alcotest.check(
+    Alcotest.bool,
+    msg,
+    true,
+    switch (status_of(src)) {
+    | Incomplete => true
+    | Proven
+    | Refuted
+    | ProvenModulo(_) => false
+    },
+  );
+
+let check_mark = (msg, src, pred) => {
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  Alcotest.check(
+    Alcotest.bool,
+    msg,
+    true,
+    has_mark_kind(pm, proof_of_named("t", elab), pred),
+  );
+};
+
+/* (1) The scrutinee `z != 0` is a comparison, so it is `Bool`-typed even
+ * though `z` is an unannotated binder: an ordinary missing-`false`-case
+ * failure. */
+let user_repro = {|let f = fun x -> 100 / x in
+let g = fun w -> 100 / w in
+theorem t = forall y -> forall z -> f(y) + 4 / 2 + 8 / z == f(y) + 4 / 2 + 8 / z
+proof induction z != 0 | true => from f(y) + 4 / 2 + 8 / z == f(y) + 4 / 2 + 8 / z do rewrite refl end end end
+in 0|};
+
+let test_user_repro_not_proven = () => {
+  check_not_proven("the reported repro does not certify", user_repro);
+  check_mark(
+    "and it is flagged inexhaustive (Bool scrutinee, `false` case missing)",
+    user_repro,
+    is_induction_not_exhaustive,
+  );
+};
+
+/* An untyped scrutinee, a bare unannotated `forall` binder. Non-strict
+ * `Coverage.check` reports a single-case split on an `Unknown` column as
+ * exhaustive, which would certify these false theorems; each must be
+ * refused with `InductionScrutineeUntyped`. */
+let untyped_witnesses = [
+  (
+    "forall b -> b == true",
+    {|theorem t = forall b -> b == true proof induction b | true => from true == true do rewrite refl end end end in t|},
+  ),
+  (
+    "forall n -> n == 0",
+    {|theorem t = forall n -> n == 0 proof induction n | 0 => from 0 == 0 do rewrite refl end end end in t|},
+  ),
+  (
+    "forall xs -> xs == []",
+    {|theorem t = forall xs -> xs == [] proof induction xs | [] => from [] == [] do rewrite refl end end end in t|},
+  ),
+];
+
+let test_untyped_scrutinee_witnesses_refused = () =>
+  untyped_witnesses
+  |> List.iter(~f=((name, src)) => {
+       check_not_proven("false theorem does not certify: " ++ name, src);
+       check_mark(
+         "InductionScrutineeUntyped on: " ++ name,
+         src,
+         is_induction_untyped,
+       );
+     });
+
+/* (2) Annotated scrutinee, `true` case only: refused by the ordinary
+ * exhaustiveness path (the type is known, a case is missing). The control
+ * confirming the bool-split constraints reach Coverage. */
+let test_annotated_true_only_not_proven = () => {
+  let src = {|theorem t = forall b: Bool -> b == b proof induction b | true => from true == true do rewrite refl end end end in t|};
+  check_not_proven("annotated Bool, `true` only, does not certify", src);
+  check_mark(
+    "flagged InductionNotExhaustive, not Untyped",
+    src,
+    is_induction_not_exhaustive,
+  );
+};
+
+/* (3) An annotated scrutinee with both cases certifies. */
+let test_annotated_both_cases_proven = () => {
+  let src = {|theorem t = forall b: Bool -> b == b proof induction b | true => from true == true do rewrite refl end end | false => from false == false do rewrite refl end end end in t|};
+  Alcotest.check(
+    Alcotest.bool,
+    "annotated Bool with both cases is Proven",
+    true,
+    status_of(src) == ProofMap.Proven,
+  );
+};
+
+/* (4) An untyped scrutinee with both bool cases is refused too.
+ * `| true | false` only reduces `forall b -> P(b)` to
+ * `P(true) && P(false)` if `b` really is a boolean; with the type
+ * unknown, `b` may range over `Int`. The checker doesn't infer `Bool`
+ * from the case patterns. */
+let test_untyped_both_cases_still_refused = () => {
+  let src = {|theorem t = forall b -> b == b proof induction b | true => from true == true do rewrite refl end end | false => from false == false do rewrite refl end end end in t|};
+  check_not_proven("untyped scrutinee with both bool cases is refused", src);
+  check_mark("with the untyped mark", src, is_induction_untyped);
+};
+
+/* Over-refusal guards. Refusing `Unknown` columns must not refuse these. */
+
+/* A single wildcard/variable case is a genuine catch-all: it covers any
+ * type, known or not, so it certifies even on an untyped scrutinee. */
+let test_untyped_wildcard_case_still_proven = () => {
+  let src = {|theorem t = forall b -> b == b proof induction b | x => from x == x do rewrite refl end end end in t|};
+  Alcotest.check(
+    Alcotest.bool,
+    "catch-all case on an untyped scrutinee is Proven",
+    true,
+    status_of(src) == ProofMap.Proven,
+  );
+};
+
+/* `Unknown` in a position coverage never consults is fine: splitting a
+ * `[?]` scrutinizes the list spine, not the element type. */
+let test_unknown_element_type_still_proven = () => {
+  let src = {|theorem t = forall xs: [?] -> xs == xs proof induction xs | [] => from [] == [] do rewrite refl end end | y :: ys => from y :: ys == y :: ys do rewrite refl end end end in t|};
+  Alcotest.check(
+    Alcotest.bool,
+    "list-of-unknown-element split is Proven",
+    true,
+    status_of(src) == ProofMap.Proven,
+  );
+};
+
+/* --- Algebrite gate ----------------------------------------------------- */
+
 /* --- Float division is total ----------------------------------------- */
 
 /* Float division is IEEE-total: `1. /. 0.` is the value infinity.
```

</details>

<details>
<summary><code>test/evaluator/Test_Definedness.re</code> · Registers the gate and exhaustiveness tests.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Definedness.re" summary="Registers the gate and exhaustiveness tests." baseBlob="9d1c5c454ff51e25c527e29f00d64a3c2797d87b" -->

```diff
@@ -302,6 +523,56 @@ let tests = (
       `Quick,
       test_recursive_call_in_eval_step_ungated,
     ),
+    test_case(
+      "bare-variable induction emits no gate traffic",
+      `Quick,
+      test_induction_bare_variable_no_gate,
+    ),
+    test_case(
+      "bool split on a computed scrutinee emits its domain condition",
+      `Quick,
+      test_split_computed_scrutinee_emits_condition,
+    ),
+    test_case(
+      "bool split on a divergent scrutinee is refused",
+      `Quick,
+      test_split_divergent_scrutinee_refused,
+    ),
+    test_case(
+      "induction on a comparison missing the false case does not certify",
+      `Quick,
+      test_user_repro_not_proven,
+    ),
+    test_case(
+      "untyped scrutinee cannot certify a false theorem",
+      `Quick,
+      test_untyped_scrutinee_witnesses_refused,
+    ),
+    test_case(
+      "annotated scrutinee, true case only, is inexhaustive",
+      `Quick,
+      test_annotated_true_only_not_proven,
+    ),
+    test_case(
+      "annotated scrutinee with both cases is proven",
+      `Quick,
+      test_annotated_both_cases_proven,
+    ),
+    test_case(
+      "untyped scrutinee with both bool cases is still refused",
+      `Quick,
+      test_untyped_both_cases_still_refused,
+    ),
+    test_case(
+      "catch-all case on an untyped scrutinee still certifies",
+      `Quick,
+      test_untyped_wildcard_case_still_proven,
+    ),
+    test_case(
+      "unknown element type does not block a list split",
+      `Quick,
+      test_unknown_element_type_still_proven,
+    ),
     test_case(
       "float division is IEEE-total: no obligation, no refusal",
       `Quick,
```

</details>

<details>
<summary><code>test/Test_InductionWildcard.re</code> · Wildcard cases: an open wildcard case, a wildcard that proves, and a lone wildcard as exhaustive.</summary>

<!-- changetour:hunk file="test/Test_InductionWildcard.re" summary="Wildcard cases: an open wildcard case, a wildcard that proves, and a lone wildcard as exhaustive." baseBlob="30540abcba34e6a01a61cc8c3d628721e21c0bee" -->

```diff
@@ -0,0 +1,166 @@
+open Alcotest;
+open Language;
+open Test_ProofMap.Harness;
+open Poly;
+
+/* A case pattern with a wildcard is checked like any other. It has no
+ * expression to put in the scrutinee's place, so its case's goal keeps
+ * the scrutinee as it is: it proves the goal for an arbitrary value,
+ * which covers whatever the other cases don't. It gets no case equation
+ * and no inductive hypotheses, which it couldn't state. */
+
+/* The root split and its cases' bodies. */
+let rec split = (p: Proof.t): (Proof.t, list(Proof.t)) =>
+  switch (p.term) {
+  | Cases(_, cases)
+  | Induction(_, cases) => (p, List.map(~f=snd, cases))
+  | Forall(_, body) => split(body)
+  | _ => Alcotest.fail("no split at the root")
+  };
+
+let last = (xs: list('a)): 'a =>
+  switch (List.last(xs)) {
+  | Some(x) => x
+  | None => Alcotest.fail("the split has no cases")
+  };
+
+/* Printed without spaces, which the printer places loosely. */
+let printed = (e: Exp.t): string =>
+  print_exp(e) |> String.split(~on=' ') |> String.concat(~sep="");
+
+let fact_names = (pm: ProofMap.t, body: Proof.t): list(string) =>
+  switch (ProofMap.lookup(Proof.rep_id(body), pm)) {
+  | Some({ctx, _}) =>
+    SemanticCtx.facts(ctx) |> List.map(~f=((n, _, _)) => n)
+  | None => Alcotest.fail("no scope recorded for the case")
+  };
+
+let split_facts = (pm, body) =>
+  fact_names(pm, body)
+  |> List.filter(~f=name =>
+       String.equal(name, "case_eq") || String.is_prefix(name, ~prefix="ih")
+     );
+
+let split_marks = (pm, proof) =>
+  ProofMap.marks_of(Proof.rep_id(fst(split(proof))), pm);
+
+/* A false theorem with a wildcard case doesn't prove: the wildcard case's
+ * steps are written for a value it doesn't have. */
+let check_false_theorem = (src: string, ()) => {
+  let (pm, proof) = run(src);
+  check(bool, "the split is unmarked", true, split_marks(pm, proof) == []);
+  check(
+    bool,
+    "not proven",
+    false,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
+  );
+};
+
+/* The reported proof: the `_` case is an ordinary unfinished case whose
+ * goal is the theorem's, with nothing about `xs`. */
+let test_induction_wildcard_case_is_open = () => {
+  let (pm, proof) =
+    run(
+      "theorem app_nil = forall xs: [Int] -> xs @ [] == xs proof induction xs | [] => from [] @ [] do step end; rewrite refl end | _ => ? end in ?",
+    );
+  let (_, bodies) = split(proof);
+  let wild = last(bodies);
+  check(bool, "the split is exhaustive", true, split_marks(pm, proof) == []);
+  check(
+    string,
+    "the goal keeps the scrutinee",
+    "xs@[]==xs",
+    printed(incoming_of(pm, wild)),
+  );
+  check(list(string), "no inductive hypotheses", [], split_facts(pm, wild));
+  check_mark_free("the [] case", pm, List.hd_exn(bodies));
+  check(
+    bool,
+    "incomplete",
+    true,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Incomplete,
+  );
+};
+
+let test_cases_wildcard_proves = () => {
+  let (pm, proof) =
+    run(
+      "theorem t = forall b: Bool -> b == b proof cases b | true => rewrite refl end | _ => rewrite refl end end in t",
+    );
+  let wild = last(snd(split(proof)));
+  check(
+    string,
+    "the goal keeps the scrutinee",
+    "b==b",
+    printed(incoming_of(pm, wild)),
+  );
+  check(list(string), "no case equation", [], split_facts(pm, wild));
+  check_mark_free("the proof", pm, proof);
+  check_proven("the proof", pm, proof);
+};
+
+/* A lone wildcard covers a type with infinitely many values. */
+let test_lone_wildcard_is_exhaustive = () => {
+  let (pm, proof) =
+    run(
+      "theorem t = forall n: Int -> n + 0 == n proof induction n | _ => ? end in t",
+    );
+  check(bool, "the split is unmarked", true, split_marks(pm, proof) == []);
+};
+
+let tests = (
+  "InductionWildcard",
+  [
+    test_case(
+      "an induction's wildcard case is an open case with its goal",
+      `Quick,
+      test_induction_wildcard_case_is_open,
+    ),
+    test_case(
+      "a cases split with a wildcard last case proves",
+      `Quick,
+      test_cases_wildcard_proves,
+    ),
+    test_case(
+      "a lone wildcard case covers an Int",
+      `Quick,
+      test_lone_wildcard_is_exhaustive,
+    ),
+    test_case(
+      "false theorem: wildcard after a case that checks",
+      `Quick,
+      check_false_theorem(
+        {|theorem w = forall b: Bool -> b == true proof induction b | true => from true == true do rewrite refl end end | _ => from true == true do rewrite refl end end end in true|},
+      ),
+    ),
+    test_case(
+      "false theorem: wildcard in a cons head",
+      `Quick,
+      check_false_theorem(
+        {|let first = fun xs -> case xs | [] => true | h :: t => h end in theorem w = forall xs: [Bool] -> first(xs) == true proof induction xs | [] => from first([]) do step end; from true == true do rewrite refl end end | _ :: t => from first(true :: t) do step end; from true == true do rewrite refl end end end in true|},
+      ),
+    ),
+    test_case(
+      "false theorem: wildcard nested in a cons head",
+      `Quick,
+      check_false_theorem(
+        {|let first = fun xs -> case xs | [] => true | [] :: rest => true | (h :: t) :: rest => h end in theorem w = forall xs: [[Bool]] -> first(xs) == true proof induction xs | [] => from first([]) do step end; from true == true do rewrite refl end end | [] :: rest => from first([] :: rest) do step end; from true == true do rewrite refl end end | (_ :: t) :: rest => from first((true :: t) :: rest) do step end; from true == true do rewrite refl end end end in true|},
+      ),
+    ),
+    test_case(
+      "false theorem: wildcard in a constructor payload",
+      `Quick,
+      check_false_theorem(
+        {|type N = +Z + S((Bool, Bool)) in let first = fun n -> case n | Z => true | S((a, y)) => a end in theorem w = forall n: N -> first(n) == true proof induction n | Z => from first(Z) do step end; from true == true do rewrite refl end end | S((_, _)) => from first(S((true, true))) do step end; from true == true do rewrite refl end end end in true|},
+      ),
+    ),
+    test_case(
+      "false theorem: wildcard in an ascribed tuple",
+      `Quick,
+      check_false_theorem(
+        {|theorem w = forall p: (Bool, Bool) -> p == (true, true) proof induction p | ((_, _) : (Bool, Bool)) => from (true, true) == (true, true) do rewrite refl end end end in true|},
+      ),
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_HypothesisNaming.re</code> · case_eq at depth is the inner split's, and alias keeps an outer one.</summary>

<!-- changetour:hunk file="test/evaluator/Test_HypothesisNaming.re" summary="case_eq at depth is the inner split's, and alias keeps an outer one." baseBlob="e1dcd872abb6a6726d83172bd4d8402c0708ff98" -->

```diff
@@ -193,10 +196,67 @@ let two_splits = (outer: string, inner: string, cite: string): string =>
   ++ cite
   ++ " => ? | false => ? end | false => ? end in t";
 
+let test_bare_case_eq_at_depth_is_the_inner_one = () => {
+  let (pm, proof) = run(two_splits("", "", "case_eq"));
+  check_resolves_to(
+    "at depth the bare `case_eq` is the INNER split's equation",
+    ~name_denotes="m > 0",
+    pm,
+    proof,
+  );
+};
+
+/* Aliased, the outer split's equation is citable from the deep leaf, as
+ * in Test_Milestone_STLC's `progress`. */
+let test_aliased_split_cited_from_deep_leaf = () => {
+  let (pm, proof) = run(two_splits("alias hn = case_eq => ", "", "hn"));
+  check_resolves_to(
+    "an aliased outer equation is citable inside a nested split",
+    ~name_denotes="n > 0",
+    pm,
+    proof,
+  );
+  check_mark_free("citing an aliased outer equation is mark-free", pm, proof);
+};
+
 /* --- 4. duplicate names shadow too --------------------------------- */
 
+/* Naming is not a uniqueness constraint. Two aliases may take the same
+ * name; the inner one shadows the outer, exactly as the fixed names do. */
+let test_duplicate_name_shadows = () => {
+  let (pm, proof) =
+    run(two_splits("alias h = case_eq => ", "alias h = case_eq => ", "h"));
+  check_resolves_to(
+    "a duplicate name shadows: it denotes the inner split",
+    ~name_denotes="m > 0",
+    pm,
+    proof,
+  );
+};
+
 /* --- 5. `alias`: naming a fact past a shadow ------------------------- */
 
+/* The outer split is unnamed, so inside the inner split its `case_eq` is
+ * shadowed. An `alias` taken in the outer scope, where the name still
+ * resolves to it, carries it in under a name the inner split doesn't
+ * take. */
+let test_alias_keeps_outer_fact_past_a_shadow = () => {
+  let (pm, proof) =
+    run(
+      "theorem t = forall n: Int -> forall m: Int -> n == n proof "
+      ++ "cases n > 0 | true => alias hn = case_eq => "
+      ++ "cases m > 0 | true => revert hn => ? "
+      ++ "| false => ? end | false => ? end in t",
+    );
+  check_resolves_to(
+    "an alias taken before the shadowing split keeps the outer fact",
+    ~name_denotes="n > 0",
+    pm,
+    proof,
+  );
+  check_mark_free("alias is mark-free", pm, proof);
+};
+
 /* An alias resolves its fact the way `revert` does, so it also accepts
  * the proposition spelled out. That is the only way to reach a fact that
  * is already shadowed where the alias is written. */
```

</details>

<details>
<summary><code>test/evaluator/Test_HypothesisNaming.re</code> · A fact's name is scoped to its form, and a wrapped sub-pattern is named for its variable.</summary>

<!-- changetour:hunk file="test/evaluator/Test_HypothesisNaming.re" summary="A fact's name is scoped to its form, and a wrapped sub-pattern is named for its variable." baseBlob="e1dcd872abb6a6726d83172bd4d8402c0708ff98" -->

```diff
@@ -265,6 +325,73 @@ let test_alias_incurs_no_obligation = () => {
 
 /* --- 6. names that were never introduced ---------------------------- */
 
+let test_unknown_name_is_unknown_equality = () => {
+  let (pm, proof) =
+    run(
+      "theorem t = forall n: Int -> n == n proof "
+      ++ "cases n > 0 | true => rewrite hzz end; ? "
+      ++ "| false => ? end in t",
+    );
+  check_has_unknown_equality(
+    "citing a name that was never introduced",
+    "hzz",
+    pm,
+    proof,
+  );
+};
+
+/* A fact's name is scoped to the form that introduced it. */
+/* A sub-pattern in parens or a projector is the same hypothesis as the
+ * bare one, so it is named for its variable. */
+let test_wrapped_sub_pattern_is_named_for_its_variable = () =>
+  List.iter(
+    ~f=
+      pat_src => {
+        let exp =
+          Test_Evaluator_Prelude.parse_exp(
+            "case (? : (rec t -> +Z+S(t))) | "
+            ++ pat_src
+            ++ " => 0 | _ => 1 end",
+          );
+        let statics = ProofStatics.of_info_map(fst(statics_and_elab(exp)));
+        let pat =
+          switch (exp.term) {
+          | Match(_, [(p, _), ..._]) => p
+          | _ => fail("expected a case expression: " ++ pat_src)
+          };
+        let t =
+          switch (statics.typ(Pat.rep_id(pat))) {
+          | Some(t) => t
+          | None => fail("no type for pattern: " ++ pat_src)
+          };
+        check(
+          list(string),
+          pat_src,
+          ["ih_n"],
+          List.map(
+            ~f=Induction.hypothesis_name,
+            Induction.hypotheses(statics, t, pat),
+          ),
+        );
+      },
+    ["S(n)", "S((n))", "S(^^fold(n))"],
+  );
+
+let test_name_is_scoped_to_its_form = () => {
+  let (pm, proof) =
+    run(
+      "theorem t = forall n: Int -> n == n proof "
+      ++ "cases n > 0 | true => alias hn = case_eq => ? | false => ? end; "
+      ++ "rewrite hn end in t",
+    );
+  check_has_unknown_equality(
+    "a fact's name does not escape its form",
+    "hn",
+    pm,
+    proof,
+  );
+};
+
 let tests = (
   "HypothesisNaming",
   [
```

</details>

<details open>
<summary><code>test/evaluator/Test_HypothesisNaming.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_HypothesisNaming.re" baseBlob="e1dcd872abb6a6726d83172bd4d8402c0708ff98" -->

```diff
@@ -288,6 +415,22 @@ let tests = (
       `Quick,
       test_assume_name_denotes_its_own_fact,
     ),
+    test_case(
+      "bare case_eq at depth is the inner split's",
+      `Quick,
+      test_bare_case_eq_at_depth_is_the_inner_one,
+    ),
+    test_case(
+      "aliased split cited from a deep leaf",
+      `Quick,
+      test_aliased_split_cited_from_deep_leaf,
+    ),
+    test_case("duplicate names shadow", `Quick, test_duplicate_name_shadows),
+    test_case(
+      "alias keeps an outer fact past a shadow",
+      `Quick,
+      test_alias_keeps_outer_fact_past_a_shadow,
+    ),
     test_case(
       "alias resolves a spelled-out proposition",
       `Quick,
```

</details>

<details open>
<summary><code>test/evaluator/Test_HypothesisNaming.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_HypothesisNaming.re" baseBlob="e1dcd872abb6a6726d83172bd4d8402c0708ff98" -->

```diff
@@ -303,5 +446,20 @@ let tests = (
       `Quick,
       test_alias_incurs_no_obligation,
     ),
+    test_case(
+      "a name never introduced is UnknownEquality",
+      `Quick,
+      test_unknown_name_is_unknown_equality,
+    ),
+    test_case(
+      "a fact's name does not escape its form",
+      `Quick,
+      test_name_is_scoped_to_its_form,
+    ),
+    test_case(
+      "a wrapped sub-pattern is named for its variable",
+      `Quick,
+      test_wrapped_sub_pattern_is_named_for_its_variable,
+    ),
   ],
 );
```

</details>

<details>
<summary><code>test/evaluator/Test_Have.re</code> · A split's true branch discharges an obligation by its case_eq.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Have.re" summary="A split's true branch discharges an obligation by its case_eq." baseBlob="a97bfcb74c3bb9121f19451bc7513d2a064faecd" -->

```diff
@@ -203,6 +203,45 @@ let split_probe_src = {|theorem t = forall z: Int -> 8 / z == 8 / z
 proof cases z != 0 | true => from 8 / z == 8 / z do rewrite refl end end | false => ? end
 in t|};
 
+/* The obligations panel's split exit, end to end: in the `true` branch
+ * the case equation `(z != 0) == true` covers the branch's `z != 0`
+ * obligation by lookup (modulo `ProofCheck.Discharge.strip_eq_true`). The `false`
+ * branch is left to the user, so the theorem is Incomplete. */
+let test_split_discharges_in_true_branch = () => {
+  let (pm, proof) = run(split_probe_src);
+  let obs = ProofMap.obligations_of_proof(pm, proof);
+  let dump = dump_obligations(obs);
+  int_check("one obligation:\n" ++ dump, 1, List.length(obs));
+  bool_check(
+    "discharged against the case equation:\n" ++ dump,
+    true,
+    List.for_all(
+      ~f=
+        (ob: Obligation.t) =>
+          switch (ob.discharge) {
+          | Remote(_) => true
+          | Evaluated
+          | Pending => false
+          },
+      obs,
+    ),
+  );
+  switch (obs) {
+  | [ob] =>
+    switch (Obligation.remote_fact(ob)) {
+    | Some((name, _)) =>
+      bool_check(
+        "the receipt names the case equation, got " ++ name,
+        true,
+        String.length(name) >= 7
+        && String.sub(name, ~pos=0, ~len=7) == "case_eq",
+      )
+    | None => Alcotest.fail("Remote discharge with no recoverable receipt")
+    }
+  | _ => ()
+  };
+};
+
 /* The (first) `have` node in a proof term. The theorem's proof root is
  * not necessarily the have itself (binder peeling, `;` chains), and the
  * obligation's `origin` is the have's own rep_id. */
```

</details>

<details open>
<summary><code>test/evaluator/Test_Have.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Have.re" baseBlob="a97bfcb74c3bb9121f19451bc7513d2a064faecd" -->

```diff
@@ -384,5 +435,10 @@ let tests = (
       `Quick,
       test_form_roundtrips,
     ),
+    test_case(
+      "split discharges the obligation in the true branch",
+      `Quick,
+      test_split_discharges_in_true_branch,
+    ),
   ],
 );
```

</details>

<details>
<summary><code>test/evaluator/Test_ClosureLibrary.re</code> · A split's true branch is really closed.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ClosureLibrary.re" summary="A split's true branch is really closed." baseBlob="1e27a9262c4fb1e8edecac5f351eea6ea447be0e" -->

```diff
@@ -223,6 +223,53 @@ let test_pow_pos_partial = () => {
   };
 };
 
+/* The half that is proven: the true branch of each split reaches
+ * `true`, so "Incomplete" above is one open branch rather than a proof
+ * that never started. The split closes the branch: its goal is already
+ * `true`.
+ *
+ * The false branch's goal is the literal `false`, and
+ * `ProofMap.status_of_proof` reads a `false` outgoing as refuted, so the
+ * open branch of a partially proven boolean lemma reports `Some(false)`,
+ * not `None`. That is sound, and the theorem's own status is still
+ * Incomplete (`check_partial`): the branch has been driven to `false`,
+ * and what remains is to contradict it against the split's `case_eq`.
+ * But the stepper shows such a branch as disproven rather than
+ * unknown. */
+let test_true_branch_is_really_closed = () => {
+  let (pm, proof) = run_named("nonzero_of_pos_proved", src_nonzero_of_pos);
+  let rec find_split = (p: Proof.t): option(Proof.t) =>
+    switch (p.term) {
+    | Cases(_, _) => Some(p)
+    | Assume(_, _, b)
+    | Forall(_, b)
+    | Generalize(_, b)
+    | Revert(_, _, b) => find_split(b)
+    | Seq(a, b) =>
+      switch (find_split(a)) {
+      | Some(x) => Some(x)
+      | None => find_split(b)
+      }
+    | _ => None
+    };
+  switch (find_split(proof)) {
+  | Some({term: Cases(_, [(_, true_body), (_, false_body)]), _}) =>
+    Alcotest.check(
+      Alcotest.option(bool),
+      "the true branch proves (outgoing is literal true)",
+      Some(true),
+      ProofMap.status_of_proof(pm, true_body),
+    );
+    Alcotest.check(
+      Alcotest.option(bool),
+      "the false branch is the open one, driven to the literal `false`",
+      Some(false),
+      ProofMap.status_of_proof(pm, false_body),
+    );
+  | _ => Alcotest.fail("expected a two-case bool split\n" ++ dump(pm, proof))
+  };
+};
+
 /* --- Section C: friction pins -------------------------------------------
  *
  * The checker facts the header's conclusion rests on. Each fails if the
```

</details>

<details>
<summary><code>test/evaluator/Test_ClosureLibrary.re</code> · Induction on an Int or Nat gives no inductive hypothesis.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ClosureLibrary.re" summary="Induction on an Int or Nat gives no inductive hypothesis." baseBlob="1e27a9262c4fb1e8edecac5f351eea6ea447be0e" -->

```diff
@@ -257,6 +304,41 @@ let test_pin_symbolic_comparison_is_stuck = () => {
   };
 };
 
+/* (C2) No numeric induction. `induction` on an Int or Nat binder is
+ * accepted, but the only patterns available are a literal and a
+ * catch-all variable: there is no successor pattern, hence no inductive
+ * hypothesis (`ih_n` is not even in scope). This is what blocks `pow_pos`:
+ * its proof wants induction on the exponent with a quantified IH, and
+ * `generalize` can supply the quantification but there is no induction
+ * principle to hand it to.
+ *
+ * Making the exponent a `Nat` doesn't help: Nat is an atom type, not an
+ * inductive one (the probe below is over Nat and still has no `ih_n`), and
+ * `**` parses to the Int operator class, so a Nat-typed variant would be
+ * a lemma about a different operator. */
+let test_pin_no_numeric_induction_hypothesis = () => {
+  let (pm, proof) =
+    run_named(
+      "t",
+      "theorem t = forall a1: Nat -> a1 != 0 proof induction a1 "
+      ++ "| 0 => ? | n => from n != 0 do rewrite ih_n end end end in t",
+    );
+  if (!
+        has_mark_kind(
+          pm,
+          proof,
+          fun
+          | ProofMark.UnknownEquality("ih_n") => true
+          | _ => false,
+        )) {
+    Alcotest.fail(
+      "a numeric induction produced an `ih_n` -- an induction principle "
+      ++ "for Nat/Int landed; pow_pos may now be provable!\n"
+      ++ dump(pm, proof),
+    );
+  };
+};
+
 /* (C4) A nested antecedent in parentheses, as `Axioms.re`'s `==>>`
  * reads, is introduced as the bare one is. */
 let test_parens_nested_antecedent_introduced = () => {
```

</details>

<details>
<summary><code>test/evaluator/Test_ClosureLibrary.re</code> · A sub-case closes by ex falso.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ClosureLibrary.re" summary="A sub-case closes by ex falso." baseBlob="1e27a9262c4fb1e8edecac5f351eea6ea447be0e" -->

```diff
@@ -300,6 +382,52 @@ let ex_falso_src =
     ++ "| n => ? end end",
   );
 
+let test_zero_case_closes_by_ex_falso = () => {
+  let (pm, proof) = run_named("t", ex_falso_src);
+  check_mark_free("ex falso probe", pm, proof);
+  let rec find_revert = (p: Proof.t): option(Proof.t) =>
+    switch (p.term) {
+    | Revert(_, _, _) => Some(p)
+    | Assume(_, _, b)
+    | Forall(_, b)
+    | Generalize(_, b) => find_revert(b)
+    | Seq(a, b) =>
+      switch (find_revert(a)) {
+      | Some(x) => Some(x)
+      | None => find_revert(b)
+      }
+    | Cases(_, cases)
+    | Induction(_, cases) =>
+      List.fold_left(
+        ~f=
+          (acc, (_, body)) =>
+            switch (acc) {
+            | Some(_) => acc
+            | None => find_revert(body)
+            },
+        ~init=None,
+        cases,
+      )
+    | _ => None
+    };
+  switch (find_revert(proof)) {
+  | Some(revert_node) =>
+    Alcotest.check(
+      Alcotest.option(bool),
+      "the a1 == 0 sub-case closes outright (ex falso)",
+      Some(true),
+      ProofMap.status_of_proof(pm, revert_node),
+    )
+  | None => Alcotest.fail("no revert node found\n" ++ dump(pm, proof))
+  };
+  check_status(
+    "the lemma is still Incomplete (the catch-all branch is open)",
+    ProofMap.Incomplete,
+    pm,
+    proof,
+  );
+};
+
 /* --- Section D: closed instances --------------------------------------
  *
  * The lemmas can't be proved in general, but every closed instance of
```

</details>

<details open>
<summary><code>test/evaluator/Test_ClosureLibrary.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_ClosureLibrary.re" baseBlob="1e27a9262c4fb1e8edecac5f351eea6ea447be0e" -->

```diff
@@ -444,16 +572,31 @@ let tests = (
       `Quick,
       test_pow_pos_partial,
     ),
+    test_case(
+      "the split's true branch is genuinely closed",
+      `Quick,
+      test_true_branch_is_really_closed,
+    ),
     test_case(
       "pin: a symbolic comparison does not step",
       `Quick,
       test_pin_symbolic_comparison_is_stuck,
     ),
+    test_case(
+      "pin: numeric induction generates no inductive hypothesis",
+      `Quick,
+      test_pin_no_numeric_induction_hypothesis,
+    ),
     test_case(
       "a nested antecedent in parentheses is introduced",
       `Quick,
       test_parens_nested_antecedent_introduced,
     ),
+    test_case(
+      "the a1 == 0 sub-case closes by ex falso",
+      `Quick,
+      test_zero_case_closes_by_ex_falso,
+    ),
     test_case(
       "closed instances are fully proven, guards by evaluation",
       `Quick,
```

</details>

<details>
<summary><code>test/evaluator/Test_ProofMap.re</code> · A split whose scrutinee is still a hole is unfinished, not marked.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" summary="A split whose scrutinee is still a hole is unfinished, not marked." baseBlob="c7a45e650a9f8c1bf66a6e055b2eca9212d2567a" -->

```diff
@@ -1502,9 +1514,43 @@ let test_refl_at_nan = () => {
   check_status("false stays false", ProofMap.Refuted, pm, proof);
 };
 
+/* A split whose scrutinee is still a hole, as the Strategy tab writes
+ * it, is unfinished, not marked as possibly divergent. */
+let test_hole_scrutinee_unmarked = () =>
+  List.iter(
+    ~f=
+      split => {
+        let (pm, _) =
+          run(
+            "theorem t = forall xs: [Int] -> xs == xs proof "
+            ++ split
+            ++ " ? end in t",
+          );
+        Alcotest.check(
+          Alcotest.bool,
+          split ++ " ?",
+          false,
+          List.mem(
+            List.concat_map(
+              ~f=((_, entry: ProofMap.entry)) => entry.marks,
+              Id.Map.bindings(pm),
+            ),
+            ProofMark.PossiblyDivergentScrutinee,
+            ~equal=Poly.equal,
+          ),
+        );
+      },
+    ["induction", "cases"],
+  );
+
 let tests = (
   "Evaluator.ProofMap",
   [
+    test_case(
+      "a split on a hole isn't possibly divergent",
+      `Quick,
+      test_hole_scrutinee_unmarked,
+    ),
     test_case(
       "a forall step renames the goal's binder",
       `Quick,
```

</details>

<details>
<summary><code>test/evaluator/Test_Equiv_Inductions.re</code> · Equivalence proofs by generalize and induction, such as len against a fold with an accumulator.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Equiv_Inductions.re" summary="Equivalence proofs by generalize and induction, such as len against a fold with an accumulator." baseBlob="dda592fef4d2d0070fea853e4f64c2ba11c0df53" -->

```diff
@@ -0,0 +1,584 @@
+open Alcotest;
+open Language;
+open Test_ProofMap.Harness;
+
+/* Harder equivalence proofs: generalize + induction +
+ * eval/axiom/rewrite.
+ *
+ * Three families:
+ *   A. the accumulator pattern, `acc + len(xs) == <fold>(xs, acc)`.
+ *      The unaccumulated statement can't close (the IH is at
+ *      accumulator 0 while the residual fold is at 1); `generalize acc`
+ *      fixes that.
+ *   B. reverse involution, `rev(rev(xs)) == xs`, which needs a snoc
+ *      helper that is itself an induction.
+ *   C. a round trip `of_int(to_int(n)) == n` over a recursive ADT.
+ *
+ * Families A and B have no hole lemmas. Every
+ * "Incomplete"/"ProvenModulo" expectation pins a limitation, documented
+ * at the test: (i) the unaccumulated statement, which shows the wrong
+ * accumulator rather than a checker limit; (ii) family C's `of_s`
+ * positivity obligation, not discharged; (iii) the two rewrite/`Nat`
+ * pins in C. */
+
+let has_mark_kind = Test_ProofMap.has_mark_kind;
+
+let check_incomplete = (msg, pm, proof) =>
+  check_status(msg, ProofMap.Incomplete, pm, proof);
+
+let has_pattern_not_found = (pm, proof) =>
+  has_mark_kind(
+    pm,
+    proof,
+    fun
+    | ProofMark.PatternNotFound(_) => true
+    | _ => false,
+  );
+
+let has_nothing_to_step = (pm, proof) =>
+  has_mark_kind(
+    pm,
+    proof,
+    fun
+    | ProofMark.NothingToStep => true
+    | _ => false,
+  );
+
+let has_possibly_divergent = (pm, proof) =>
+  has_mark_kind(
+    pm,
+    proof,
+    fun
+    | ProofMark.PossiblyDivergentInstantiation(_) => true
+    | _ => false,
+  );
+
+let has_unknown_equality = (pm, proof) =>
+  has_mark_kind(
+    pm,
+    proof,
+    fun
+    | ProofMark.UnknownEquality(_) => true
+    | _ => false,
+  );
+
+/* --- A. len vs a fold: the accumulator pattern ------------------------- */
+
+let prelude_a = {|let len = fun xs -> case xs | [] => 0 | _ :: t => 1 + len(t) end in let add1 = fun (acc, _) -> acc + 1 in |};
+
+/* Defining equations that close by one `step` + `refl`: `len` is
+ * an ordinary structural recursion, and `fold_left`/`add1` at the empty
+ * list reduce to the accumulator. */
+let len_nil = {|theorem len_nil = len([]) == 0 proof from len([]) do step end; from 0 == 0 do rewrite refl end end in |};
+let len_cons = {|theorem len_cons = forall h: Int -> forall t: [Int] -> len(h :: t) == 1 + len(t) proof from len(h :: t) do step end; from 1 + len(t) == 1 + len(t) do rewrite refl end end in |};
+let fold_nil = {|theorem fold_nil = forall a: Int -> fold_left([], add1, a) == a proof from fold_left([], add1, a) do step end; from a == a do rewrite refl end end in |};
+let add1_step = {|theorem add1_step = forall a: Int -> forall b: Int -> add1((a, b)) == a + 1 proof from add1((a, b)) do step end; from a + 1 == a + 1 do rewrite refl end end in |};
+
+/* `shuffle` is pure arithmetic and closes by the Algebrite rewrite. */
+let shuffle = {|theorem shuffle = forall a: Int -> forall b: Int -> a + (1 + b) == (a + 1) + b proof from a + (1 + b) do algebra (a + 1) + b end end; from (a + 1) + b == (a + 1) + b do rewrite refl end end in |};
+
+/* `fold_cons` closes because:
+ *   (1) the closing `refl` lands on an expression containing
+ *       `fold_left`, which applies its quantified function parameter,
+ *       and a quantified `f` is a total map, so the instantiation gate
+ *       lets it through;
+ *   (2) enough `step` steps make both sides converge to the same `case`
+ *       on `t`, which `refl` matches up to alpha-renaming.
+ * The left side takes three steps (step the cons, which leaves
+ * `fold_left(t, add1, add1(a, h))`, apply `add1`, unfold on `t`) and the
+ * right side one. See test_fold_cons_proves_by_eval. */
+let fold_cons = {|theorem fold_cons = forall h: Int -> forall t: [Int] -> forall a: Int -> fold_left(h :: t, add1, a) == fold_left(t, add1, a + 1) proof from fold_left(h :: t, add1, a) do step; from $e(a, h) do step end; step end; from fold_left(t, add1, a + 1) do step end; rewrite refl end in |};
+
+let lemmas_a =
+  len_nil ++ len_cons ++ fold_nil ++ add1_step ++ shuffle ++ fold_cons;
+
+let test_a_defining_equations_prove = () => {
+  let cases = [
+    ("len_nil", len_nil),
+    ("len_cons", len_cons),
+    ("fold_nil", fold_nil),
+    ("add1_step", add1_step),
+    ("shuffle", shuffle),
+  ];
+  List.iter(
+    ~f=
+      ((name, lemma)) => {
+        let (pm, proof) = run_named(name, prelude_a ++ lemma ++ name);
+        check_proven(
+          "defining equation " ++ name ++ " closes by eval/rewrite + refl",
+          pm,
+          proof,
+        );
+      },
+    cases,
+  );
+};
+
+/* The main theorem: `forall xs -> forall acc -> acc + len(xs) ==
+ * fold_left(xs, add1, acc)`.
+ *
+ * `generalize acc` makes the IH forall-quantified over the accumulator,
+ * so the cons case can cite it at `acc + 1`. This version applies the IH
+ * in the reverse direction (`rewriteleft`), rewriting the fold side back
+ * into `(acc + 1) + len(xs')`, so the final `refl` lands on a
+ * `len`-only expression. thm_a_fwd below closes the other way round. */
+let thm_a = {|theorem lenfold = forall xs: [Int] -> forall acc: Int -> acc + len(xs) == fold_left(xs, add1, acc) proof generalize acc => induction xs | [] => forall acc => from len([]) do rewrite len_nil end end; from fold_left([], add1, acc) do rewrite fold_nil end end; from acc + 0 do algebra acc end end; from acc == acc do rewrite refl end end | x :: xs' => forall acc => from len(x :: xs') do rewrite len_cons end end; from fold_left(x :: xs', add1, acc) do rewrite fold_cons end end; from acc + (1 + len(xs')) do rewrite shuffle end end; from fold_left(xs', add1, acc + 1) do rewriteleft ih_xs' end end; from $e == $e do rewrite refl end end end in |};
+
+let test_generalized_accumulator_proves = () => {
+  let (pm, proof) =
+    run_named("lenfold", prelude_a ++ lemmas_a ++ thm_a ++ "lenfold");
+  check_mark_free("the generalized len/fold proof is mark-free", pm, proof);
+  check_obligation_count("no obligations", 0, pm, proof);
+  check_proven(
+    "acc + len(xs) == fold_left(xs, add1, acc) is Proven",
+    pm,
+    proof,
+  );
+};
+
+/* The same theorem closing the other way. Here the IH is cited forward,
+ * rewriting `(acc + 1) + len(xs')` into `fold_left(xs', add1, acc + 1)`,
+ * so the residual goal is
+ * `fold_left(xs', add1, acc + 1) == fold_left(xs', add1, acc + 1)` and
+ * the closing move is a plain `rewrite refl`. That passes the
+ * instantiation gate although `fold_left` applies its abstract function
+ * parameter, because a quantified `f` is a total map. */
+let thm_a_fwd = {|theorem lenfoldf = forall xs: [Int] -> forall acc: Int -> acc + len(xs) == fold_left(xs, add1, acc) proof generalize acc => induction xs | [] => forall acc => from len([]) do rewrite len_nil end end; from fold_left([], add1, acc) do rewrite fold_nil end end; from acc + 0 do algebra acc end end; from acc == acc do rewrite refl end end | x :: xs' => forall acc => from len(x :: xs') do rewrite len_cons end end; from fold_left(x :: xs', add1, acc) do rewrite fold_cons end end; from acc + (1 + len(xs')) do rewrite shuffle end end; from (acc + 1) + len(xs') do rewrite ih_xs' end end; from $e == $e do rewrite refl end end end in |};
+
+let test_forward_ih_accumulator_proves = () => {
+  let (pm, proof) =
+    run_named("lenfoldf", prelude_a ++ lemmas_a ++ thm_a_fwd ++ "lenfoldf");
+  check_mark_free("the forward-IH len/fold proof is mark-free", pm, proof);
+  Alcotest.check(
+    Alcotest.bool,
+    "closing refl on a residual fold_left == fold_left is not refused",
+    false,
+    has_possibly_divergent(pm, proof),
+  );
+  check_obligation_count("no obligations", 0, pm, proof);
+  check_proven(
+    "forward-IH version closes on refl at fold_left == fold_left",
+    pm,
+    proof,
+  );
+};
+
+/* `fold_cons` proves by eval alone. One step short, the sides don't
+ * match yet. */
+let test_fold_cons_proves_by_eval = () => {
+  let fc = proof =>
+    prelude_a
+    ++ {|theorem fc = forall h: Int -> forall t: [Int] -> forall a: Int -> fold_left(h :: t, add1, a) == fold_left(t, add1, a + 1) proof |}
+    ++ proof
+    ++ {| in fc|};
+  let (pm, proof) =
+    run_named(
+      "fc",
+      fc(
+        {|from fold_left(h :: t, add1, a) do step; from $e(a, h) do step end; step end; from fold_left(t, add1, a + 1) do step end; rewrite refl end|},
+      ),
+    );
+  Alcotest.check(
+    Alcotest.bool,
+    "eval DOES step fold_left on a cons -- this was never a stuck-step pin",
+    false,
+    has_nothing_to_step(pm, proof),
+  );
+  Alcotest.check(
+    Alcotest.bool,
+    "and the closing refl is not refused as divergent",
+    false,
+    has_possibly_divergent(pm, proof),
+  );
+  check_mark_free("fold_cons by eval is mark-free", pm, proof);
+  check_proven(
+    "fold_left(h :: t, add1, a) == fold_left(t, add1, a + 1) by eval + refl",
+    pm,
+    proof,
+  );
+  let (pm, proof) =
+    run_named(
+      "fc",
+      fc(
+        {|from fold_left(h :: t, add1, a) do step; from $e(a, h) do step end end; from fold_left(t, add1, a + 1) do step end; rewrite refl end|},
+      ),
+    );
+  check_incomplete(
+    "fold_cons does not close with the left side one step short",
+    pm,
+    proof,
+  );
+};
+
+/* Negative control: without the accumulator generalization the theorem
+ * is `len(xs) == fold_left(xs, add1, 0)`. In the cons case `fold_cons`
+ * moves the fold to accumulator `0 + 1`, but the IH only speaks about
+ * accumulator `0` -- the cited fold does not occur in the goal, hence
+ * PatternNotFound. This is the accumulator mismatch, concretely. */
+let test_naive_accumulator_is_incomplete = () => {
+  let src =
+    prelude_a
+    ++ lemmas_a
+    ++ {|theorem naive = forall xs: [Int] -> len(xs) == fold_left(xs, add1, 0) proof induction xs | [] => from len([]) do rewrite len_nil end end; from fold_left([], add1, 0) do rewrite fold_nil end end; from 0 == 0 do rewrite refl end end | x :: xs' => from len(x :: xs') do rewrite len_cons end end; from fold_left(x :: xs', add1, 0) do rewrite fold_cons end end; from fold_left(xs', add1, 0) do rewriteleft ih_xs' end end; from $e == $e do rewrite refl end end end in naive|};
+  let (pm, proof) = run_named("naive", src);
+  Alcotest.check(
+    Alcotest.bool,
+    "the IH at accumulator 0 does not occur in the residual goal",
+    true,
+    has_pattern_not_found(pm, proof),
+  );
+  check_incomplete("the naive induction does not close", pm, proof);
+};
+
+/* `refl` is `forall x -> (x == x) == true`, and the instantiation
+ * gate refuses any instantiation Totality.check can't show total. The
+ * `fold_left` fix applies its function parameter `f`, an abstract
+ * variable, but a quantified function parameter is a total map, so
+ * `fold_left(t, add1, 0) == fold_left(t, add1, 0)` is Proven, like the
+ * `len` control. (A divergent instantiation such as `omega == omega` is
+ * still refused; see Test_FunctionTotality.) */
+let test_refl_eq_proves_on_fold_left_expression = () => {
+  let src =
+    prelude_a
+    ++ {|theorem w = forall t: [Int] -> fold_left(t, add1, 0) == fold_left(t, add1, 0) proof from fold_left(t, add1, 0) == fold_left(t, add1, 0) do rewrite refl end end in w|};
+  let (pm, proof) = run_named("w", src);
+  Alcotest.check(
+    Alcotest.bool,
+    "refl at a fold_left expression is not refused as divergent",
+    false,
+    has_possibly_divergent(pm, proof),
+  );
+  check_mark_free("and it leaves no marks", pm, proof);
+  check_proven("so X == X over fold_left closes", pm, proof);
+  /* Control: the same shape over `len` is Proven. */
+  let control =
+    prelude_a
+    ++ {|theorem w2 = forall t: [Int] -> len(t) == len(t) proof from len(t) == len(t) do rewrite refl end end in w2|};
+  let (pm', proof') = run_named("w2", control);
+  check_proven("control: refl over `len` closes", pm', proof');
+};
+
+/* Currying is not a barrier, but the left side's first redex is not its
+ * root: `fadd(h :: t)(a)` applies `fadd(h :: t)`, which has to step
+ * first. Focused there, one step applies the outer argument; then the
+ * left side's root steps to the right side's shape and `refl`
+ * closes. */
+let test_curried_accumulator_equation_closes_by_focus = () => {
+  let fadd_cons = proof =>
+    {|let fadd = fun xs -> fun acc -> case xs | [] => acc | _ :: t => fadd(t)(acc + 1) end in theorem fadd_cons = forall h: Int -> forall t: [Int] -> forall a: Int -> fadd(h :: t)(a) == fadd(t)(a + 1) proof |}
+    ++ proof
+    ++ {| in fadd_cons|};
+  let (pm, proof) =
+    run_named(
+      "fadd_cons",
+      fadd_cons(
+        {|from fadd(h :: t)(a) do from fadd(h :: t) do step end; step end; rewrite refl end|},
+      ),
+    );
+  check_mark_free("the curried cons equation is mark-free", pm, proof);
+  check_proven("the curried accumulator's cons equation closes", pm, proof);
+  let (pm, proof) =
+    run_named(
+      "fadd_cons",
+      fadd_cons({|from fadd(h :: t)(a) do step end; rewrite refl end|}),
+    );
+  Alcotest.check(
+    Alcotest.bool,
+    "the root of `fadd(h :: t)(a)` is not a redex",
+    true,
+    has_nothing_to_step(pm, proof),
+  );
+};
+
+/* Uncurrying the accumulator avoids the counting: the tupled
+ * `fa((xs, acc))` reduces beta + case in a single `step` step, like
+ * `len`. */
+let prelude_fu = {|let len = fun xs -> case xs | [] => 0 | _ :: t => 1 + len(t) end in let fa = fun (xs, acc) -> case xs | [] => acc | _ :: t => fa((t, acc + 1)) end in |};
+let lemmas_fu =
+  len_nil
+  ++ len_cons
+  ++ {|theorem fa_nil = forall a: Int -> fa(([], a)) == a proof from fa(([], a)) do step end; from a == a do rewrite refl end end in theorem fa_cons = forall h: Int -> forall t: [Int] -> forall a: Int -> fa((h :: t, a)) == fa((t, a + 1)) proof from fa((h :: t, a)) do step end; from $e == $e do rewrite refl end end in |}
+  ++ shuffle;
+let thm_fu = {|theorem lenfa = forall xs: [Int] -> forall acc: Int -> acc + len(xs) == fa((xs, acc)) proof generalize acc => induction xs | [] => forall acc => from len([]) do rewrite len_nil end end; from fa(([], acc)) do rewrite fa_nil end end; from acc + 0 do algebra acc end end; from acc == acc do rewrite refl end end | x :: xs' => forall acc => from len(x :: xs') do rewrite len_cons end end; from fa((x :: xs', acc)) do rewrite fa_cons end end; from acc + (1 + len(xs')) do rewrite shuffle end end; from fa((xs', acc + 1)) do rewriteleft ih_xs' end end; from $e == $e do rewrite refl end end end in |};
+
+let test_uncurried_accumulator_hole_free = () => {
+  let (pm, proof) =
+    run_named("lenfa", prelude_fu ++ lemmas_fu ++ thm_fu ++ "lenfa");
+  check_mark_free("hole-free accumulator proof is mark-free", pm, proof);
+  check_obligation_count("no obligations", 0, pm, proof);
+  check_proven(
+    "acc + len(xs) == fa((xs, acc)) is Proven with no hole lemmas",
+    pm,
+    proof,
+  );
+};
+
+/* --- B. reverse involution -------------------------------------------- */
+
+let prelude_b = {|let rev = fun xs -> case xs | [] => [] | x :: t => rev(t) @ [x] end in |};
+
+let rev_nil = {|theorem rev_nil = rev([]) == [] proof from rev([]) do step end; from ([]: [Int]) == ([]: [Int]) do rewrite refl end end in |};
+let rev_cons = {|theorem rev_cons = forall x: Int -> forall t: [Int] -> rev(x :: t) == rev(t) @ [x] proof from rev(x :: t) do step end; from rev(t) @ [x] == rev(t) @ [x] do rewrite refl end end in |};
+
+/* The append equations. `@` steps on constructor form, so `[] @ m` and
+ * `(y :: l) @ m` each take one `step` step with `l`/`m` still
+ * quantified, and `refl` closes (test_append_equations_prove_by_eval). */
+let app_lemmas = {|theorem app_nil_l = forall m: [Int] -> [] @ m == m proof from [] @ m do step end; from m == m do rewrite refl end end in theorem app_cons = forall y: Int -> forall l: [Int] -> forall m: [Int] -> (y :: l) @ m == y :: (l @ m) proof from (y :: l) @ m do step end; from y :: (l @ m) == y :: (l @ m) do rewrite refl end end in |};
+
+let lemmas_b = rev_nil ++ rev_cons ++ app_lemmas;
+
+/* The helper that reverse involution needs, itself an induction over xs
+ * (with the outer `x` held fixed, so no `generalize` is needed). The nil
+ * case is pure computation: a focus on `rev([] @ [x])` evaluates it down
+ * to `[x]`, which `x :: []` also steps to. The cons case is the
+ * interesting one and closes with app_cons / rev_cons / IH / app_cons /
+ * rev_cons. */
+let snoc = {|theorem snoc = forall xs: [Int] -> forall x: Int -> rev(xs @ [x]) == x :: rev(xs) proof induction xs | [] => from rev([]) do rewrite rev_nil end end; from rev([] @ [x]) do from [] @ [x] do step end; step; from $e([]) do step end; step end; from x :: [] do step end; rewrite refl end | y :: t => from (y :: t) @ [x] do rewrite app_cons end end; from rev(y :: (t @ [x])) do rewrite rev_cons end end; from rev(t @ [x]) do rewrite ih_t end end; from (x :: rev(t)) @ [y] do rewrite app_cons end end; from rev(y :: t) do rewrite rev_cons end end; from $e == $e do rewrite refl end end end in |};
+
+let invol = {|theorem invol = forall xs: [Int] -> rev(rev(xs)) == xs proof induction xs | [] => from rev([]) do rewrite rev_nil end end; from rev([]) do rewrite rev_nil end end; from $e == $e do rewrite refl end end | x :: t => from rev(x :: t) do rewrite rev_cons end end; from rev(rev(t) @ [x]) do rewrite snoc end end; from rev(rev(t)) do rewrite ih_t end end; from $e == $e do rewrite refl end end end in |};
+
+let test_rev_defining_equations_prove = () => {
+  List.iter(
+    ~f=
+      ((name, lemma)) => {
+        let (pm, proof) = run_named(name, prelude_b ++ lemma ++ name);
+        check_proven("rev equation " ++ name ++ " closes by eval", pm, proof);
+      },
+    [("rev_nil", rev_nil), ("rev_cons", rev_cons)],
+  );
+};
+
+/* `[] @ m` and `(y :: l) @ m` step although `m` is quantified, because
+ * `@` steps on constructor form: each closes by one `step` + `refl`,
+ * with no marks. */
+let test_append_equations_prove_by_eval = () => {
+  let nil_l = {|theorem app_nil_l = forall m: [Int] -> [] @ m == m proof from [] @ m do step end; from m == m do rewrite refl end end in app_nil_l|};
+  let (pm, proof) = run_named("app_nil_l", nil_l);
+  Alcotest.check(
+    Alcotest.bool,
+    "`[] @ m` is not stuck",
+    false,
+    has_nothing_to_step(pm, proof),
+  );
+  check_mark_free("the `[] @ m` proof is mark-free", pm, proof);
+  check_proven("`[] @ m == m` is Proven for quantified m", pm, proof);
+  let cons = {|theorem app_cons = forall y: Int -> forall l: [Int] -> forall m: [Int] -> (y :: l) @ m == y :: (l @ m) proof from (y :: l) @ m do step end; from y :: (l @ m) == y :: (l @ m) do rewrite refl end end in app_cons|};
+  let (pm', proof') = run_named("app_cons", cons);
+  check_mark_free("the `(y :: l) @ m` proof is mark-free", pm', proof');
+  check_proven(
+    "`(y :: l) @ m == y :: (l @ m)` is Proven for quantified l, m",
+    pm',
+    proof',
+  );
+};
+
+/* The snoc helper: an induction in its own right, on top of the two
+ * append lemmas. */
+let test_snoc_proves = () => {
+  let (pm, proof) =
+    run_named("snoc", prelude_b ++ lemmas_b ++ snoc ++ "snoc");
+  check_mark_free("the snoc induction is mark-free", pm, proof);
+  check_proven(
+    "rev(xs @ [x]) == x :: rev(xs) is Proven (induction on xs)",
+    pm,
+    proof,
+  );
+};
+
+/* ...and with snoc in hand the involution is a short induction. */
+let test_reverse_involution_proves = () => {
+  let (pm, proof) =
+    run_named("invol", prelude_b ++ lemmas_b ++ snoc ++ invol ++ "invol");
+  check_mark_free("the involution proof is mark-free", pm, proof);
+  check_obligation_count("no obligations", 0, pm, proof);
+  check_proven("rev(rev(xs)) == xs is Proven", pm, proof);
+};
+
+/* --- C. Nat round trip ------------------------------------------------- */
+
+/* The ADT isn't called `Nat`, which is a reserved Hazel type name
+ * (Token.re / Ctx.re / MakeTerm's `["Nat"] => Atom(Nat)`):
+ * `type Nat = +Z + S(Nat)` doesn't introduce a recursive ADT, and
+ * `induction n` over it generates no inductive hypotheses
+ * (test_nat_is_a_reserved_type_name). */
+let prelude_c = {|type Nt = +Z + S(Nt) in let to_int = fun n -> case n | Z => 0 | S(m) => 1 + to_int(m) end in let of_int = fun k -> if k <= 0 then Z else S(of_int(k - 1)) in |};
+
+/* `to_int`'s equations are one-step evals. `of_int(0)` needs three eval
+ * steps (unfold, decide `0 <= 0`, select the branch). Hazel's `if` has
+ * no `end` delimiter, and writing one produces a hole-riddled
+ * elaboration in which of_int looks stuck. */
+let lemmas_c = {|theorem to_z = to_int(Z) == 0 proof from to_int(Z) do step end; from 0 == 0 do rewrite refl end end in theorem to_s = forall m: Nt -> to_int(S(m)) == 1 + to_int(m) proof from to_int(S(m)) do step end; from 1 + to_int(m) == 1 + to_int(m) do rewrite refl end end in theorem of_z = of_int(0) == Z proof from of_int(0) do step end; from $e do step end; from $e do step end; from $e == $e do rewrite refl end end in theorem of_s = forall k: Int -> k > 0 ==> of_int(k) == S(of_int(k - 1)) proof ? in theorem minus_one = forall j: Int -> 1 + j - 1 == j proof from 1 + j - 1 do algebra j end end; from j == j do rewrite refl end end in |};
+
+let round = {|theorem round = forall n: Nt -> of_int(to_int(n)) == n proof induction n | Z => from to_int(Z) do rewrite to_z end end; from of_int(0) do rewrite of_z end end; from $e == $e do rewrite refl end end | S(m) => from to_int(S(m)) do rewrite to_s end end; from of_int(1 + to_int(m)) do rewrite of_s end end; from 1 + to_int(m) - 1 do rewrite minus_one end end; from of_int(to_int(m)) do rewrite ih_m end end; from $e == $e do rewrite refl end end end in |};
+
+let test_to_int_and_of_int_equations = () => {
+  let to_z = {|theorem to_z = to_int(Z) == 0 proof from to_int(Z) do step end; from 0 == 0 do rewrite refl end end in to_z|};
+  let (pm, proof) = run_named("to_z", prelude_c ++ to_z);
+  check_proven("to_int(Z) == 0 closes by eval", pm, proof);
+  let to_s = {|theorem to_s = forall m: Nt -> to_int(S(m)) == 1 + to_int(m) proof from to_int(S(m)) do step end; from 1 + to_int(m) == 1 + to_int(m) do rewrite refl end end in to_s|};
+  let (pm, proof) = run_named("to_s", prelude_c ++ to_s);
+  check_proven("to_int(S(m)) == 1 + to_int(m) closes by eval", pm, proof);
+  /* of_int isn't stuck: it needs three steps through the `if`. */
+  let of_z = {|theorem of_z = of_int(0) == Z proof from of_int(0) do step; from 0 <= 0 do step end; step end; rewrite refl end in of_z|};
+  let (pm, proof) = run_named("of_z", prelude_c ++ of_z);
+  check_proven("of_int(0) == Z closes in three eval steps", pm, proof);
+};
+
+/* The Algebrite `rewrite` step locates its target up to the environment,
+ * like axiom steps, so it finds `1 + to_int(m) - 1` after an earlier axiom
+ * step has left the environment-substituted `to_int` in the goal. */
+let test_rewrite_matches_through_the_environment = () => {
+  let src =
+    prelude_c
+    ++ lemmas_c
+    ++ {|theorem r = forall n: Nt -> of_int(to_int(n)) == n proof induction n | Z => ? | S(m) => from to_int(S(m)) do rewrite to_s end end; from of_int(1 + to_int(m)) do rewrite of_s end end; from 1 + to_int(m) - 1 do algebra to_int(m) end end end in r|};
+  let (pm, proof) = run_named("r", src);
+  Alcotest.check(
+    Alcotest.bool,
+    "the written `1 + to_int(m) - 1` is found by the rewrite step",
+    false,
+    has_pattern_not_found(pm, proof),
+  );
+};
+
+/* PIN: shadowing the reserved `Nat` type name yields an induction with
+ * no IHs (citing `ih_m` is UnknownEquality); the identical program under a
+ * non-reserved name has the IH available (it doesn't rewrite the goal,
+ * so the citation is refused for that, not for an unknown name). */
+let test_nat_is_a_reserved_type_name = () => {
+  let bad = {|type Nat = +Z + S(Nat) in let to_int = fun n -> case n | Z => 0 | S(m) => 1 + to_int(m) end in theorem t = forall n: Nat -> to_int(n) == 0 proof induction n | Z => ? | S(m) => rewrite ih_m end end in t|};
+  let (pm, proof) = run_named("t", bad);
+  Alcotest.check(
+    Alcotest.bool,
+    "induction over a `Nat`-named ADT generates no IH",
+    true,
+    has_unknown_equality(pm, proof),
+  );
+  let good = {|type Nt = +Z + S(Nt) in let to_int = fun n -> case n | Z => 0 | S(m) => 1 + to_int(m) end in theorem t = forall n: Nt -> to_int(n) == 0 proof induction n | Z => ? | S(m) => rewrite ih_m end end in t|};
+  let (pm', proof') = run_named("t", good);
+  Alcotest.check(
+    Alcotest.bool,
+    "under a non-reserved name the IH exists",
+    false,
+    has_unknown_equality(pm', proof'),
+  );
+};
+
+/* The round trip: mark-free and ProvenModulo. The single pending
+ * obligation is `of_s`'s guard instantiated at the cons case,
+ * `1 + to_int(m) > 0`; discharging it needs `to_int(m) >= 0`, another
+ * induction over Nt, not supplied here. */
+let test_nat_round_trip_proven_modulo = () => {
+  let (pm, proof) =
+    run_named("round", prelude_c ++ lemmas_c ++ round ++ "round");
+  check_mark_free("the round-trip proof is mark-free", pm, proof);
+  let obs = ProofMap.obligations_of_proof(pm, proof);
+  Alcotest.check(
+    Alcotest.int,
+    "exactly one obligation (of_s's positivity guard)",
+    1,
+    List.length(obs),
+  );
+  Alcotest.check(
+    Alcotest.bool,
+    "and it is pending",
+    true,
+    List.for_all(~f=Obligation.is_pending, obs),
+  );
+  switch (ProofMap.full_status_of_proof(pm, proof)) {
+  | ProofMap.ProvenModulo(_) => ()
+  | other =>
+    Alcotest.fail(
+      "expected ProvenModulo, got "
+      ++ ProofMap.show_full_status(other)
+      ++ "\n--- proof dump ---\n"
+      ++ dump(pm, proof),
+    )
+  };
+};
+
+let tests = (
+  "Equivalence inductions",
+  [
+    test_case(
+      "A: len/fold/add1 defining equations close by eval",
+      `Quick,
+      test_a_defining_equations_prove,
+    ),
+    test_case(
+      "A: generalize acc + induction proves acc + len(xs) == fold_left(xs, add1, acc)",
+      `Quick,
+      test_generalized_accumulator_proves,
+    ),
+    test_case(
+      "A: the same theorem closes with the IH cited forward",
+      `Quick,
+      test_forward_ih_accumulator_proves,
+    ),
+    test_case(
+      "A: fold_cons closes by eval + refl",
+      `Quick,
+      test_fold_cons_proves_by_eval,
+    ),
+    test_case(
+      "A: control -- the naive unaccumulated statement cannot close",
+      `Quick,
+      test_naive_accumulator_is_incomplete,
+    ),
+    test_case(
+      "A: refl proves an equation between fold_left expressions",
+      `Quick,
+      test_refl_eq_proves_on_fold_left_expression,
+    ),
+    test_case(
+      "A: a curried accumulator's cons equation closes by focusing on its head",
+      `Quick,
+      test_curried_accumulator_equation_closes_by_focus,
+    ),
+    test_case(
+      "A: the uncurried accumulator theorem proves with no hole lemmas",
+      `Quick,
+      test_uncurried_accumulator_hole_free,
+    ),
+    test_case(
+      "B: rev defining equations close by eval",
+      `Quick,
+      test_rev_defining_equations_prove,
+    ),
+    test_case(
+      "B: append equations prove by eval + refl (no holes)",
+      `Quick,
+      test_append_equations_prove_by_eval,
+    ),
+    test_case(
+      "B: the snoc helper is itself an induction, and it proves",
+      `Quick,
+      test_snoc_proves,
+    ),
+    test_case(
+      "B: reverse involution proves given snoc",
+      `Quick,
+      test_reverse_involution_proves,
+    ),
+    test_case(
+      "C: to_int and of_int defining equations close by eval",
+      `Quick,
+      test_to_int_and_of_int_equations,
+    ),
+    test_case(
+      "C: rewrite matches through the environment",
+      `Quick,
+      test_rewrite_matches_through_the_environment,
+    ),
+    test_case(
+      "C: pin -- `Nat` is reserved, so its induction has no IH",
+      `Quick,
+      test_nat_is_a_reserved_type_name,
+    ),
+    test_case(
+      "C: of_int(to_int(n)) == n is ProvenModulo the positivity guard",
+      `Quick,
+      test_nat_round_trip_proven_modulo,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_Milestone_STLC.re</code> · An STLC development: its decision procedures pass the totality gate, then canonical forms and progress.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Milestone_STLC.re" summary="An STLC development: its decision procedures pass the totality gate, then canonical forms and progress." baseBlob="6df226a564629935cad79ed327203b629254d8a7" -->

```diff
@@ -0,0 +1,700 @@
+open Alcotest;
+open Language;
+open Test_Evaluator_Prelude;
+open Test_ProofMap.Harness;
+
+/* A minimal simply-typed lambda calculus (de Bruijn) encoded as Hazel
+ * ADTs, with structurally recursive decision procedures (ty_eq / nth_ty /
+ * infer / step / subst / shift), and a proof of progress.
+ *
+ * Fully proven theorems assert Proven with nothing pending; partial
+ * proofs carry `?` holes with `FRICTION:` comments and assert their exact
+ * intermediate status, so the file pins what the prover can't yet do. */
+
+let has_mark_kind = Test_ProofMap.has_mark_kind;
+
+/* --- The encoding ------------------------------------------------------- */
+
+/* Types: TB (base) | TArr(Ty, Ty). Terms, de Bruijn: TmVar(Int) |
+ * TmLam(Ty, Term) | TmAp(Term, Term). Option types are hand-rolled ADTs
+ * (MaybeTy / MaybeTm) — the builtin Option is not used, to keep
+ * constructor coverage/pattern behavior under our control.
+ *
+ * All decision procedures take a tuple and are structurally recursive in
+ * one argument position; nth_ty recurses on the list (index decremented
+ * alongside), not on the Int.
+ *
+ * `step` implements CBV: congruence-1 (head not a value), congruence-2
+ * (head value, argument not), beta (both values, head a lambda). Beta is
+ * `subst((0, y, b))` — the outer down-shift of the classical de Bruijn
+ * beta is omitted (progress is insensitive to it and negative literals
+ * would be the only use of them here); `shift` is still exercised
+ * under binders inside `subst`. */
+
+let prelude =
+  "type Ty = +TB+TArr(Ty, Ty) in "
+  ++ "type Term = +TmVar(Int)+TmLam(Ty, Term)+TmAp(Term, Term) in "
+  ++ "type MaybeTy = +NoTy+SomeTy(Ty) in "
+  ++ "type MaybeTm = +NoTm+SomeTm(Term) in "
+  ++ "let ty_eq = fun p -> case p | (TB, TB) => true | (TB, TArr(x, y)) => false | (TArr(x, y), TB) => false | (TArr(x1, y1), TArr(x2, y2)) => ty_eq((x1, x2)) && ty_eq((y1, y2)) end in "
+  ++ "let nth_ty = fun p -> case p | ([], n) => NoTy | (t :: rest, n) => if n == 0 then SomeTy(t) else nth_ty((rest, n - 1)) end in "
+  ++ "let lam_result = fun p -> case p | (t, NoTy) => NoTy | (t, SomeTy(t2)) => SomeTy(TArr(t, t2)) end in "
+  ++ "let ap_result = fun p -> case p | (NoTy, m) => NoTy | (SomeTy(TB), m) => NoTy | (SomeTy(TArr(ta, tb)), NoTy) => NoTy | (SomeTy(TArr(ta, tb)), SomeTy(s)) => (if ty_eq((ta, s)) then SomeTy(tb) else NoTy) end in "
+  ++ "let infer = fun p -> case p | (ctx, TmVar(n)) => nth_ty((ctx, n)) | (ctx, TmLam(t, b)) => lam_result((t, infer((t :: ctx, b)))) | (ctx, TmAp(e1, e2)) => ap_result((infer((ctx, e1)), infer((ctx, e2)))) end in "
+  ++ "let is_value = fun e -> case e | TmVar(n) => false | TmLam(t, b) => true | TmAp(x, y) => false end in "
+  /* is_lam's branch order differs from is_value's on purpose. With the
+   * same order the two definitions are alpha-equal, and a selector
+   * `is_value(TmVar(n))` with no occurrence as written would match an
+   * `is_lam(TmVar(n))` once both are unfolded. */
+  ++ "let is_lam = fun e -> case e | TmLam(t, b) => true | TmVar(n) => false | TmAp(x, y) => false end in "
+  ++ "let is_some_tm = fun m -> case m | NoTm => false | SomeTm(x) => true end in "
+  ++ "let shift = fun p -> case p | (d, c, TmVar(n)) => (if n < c then TmVar(n) else TmVar(n + d)) | (d, c, TmLam(t, b)) => TmLam(t, shift((d, c + 1, b))) | (d, c, TmAp(x, y)) => TmAp(shift((d, c, x)), shift((d, c, y))) end in "
+  ++ "let subst = fun p -> case p | (j, v, TmVar(n)) => (if n == j then v else TmVar(n)) | (j, v, TmLam(t, b)) => TmLam(t, subst((j + 1, shift((1, 0, v)), b))) | (j, v, TmAp(x, y)) => TmAp(subst((j, v, x)), subst((j, v, y))) end in "
+  ++ "let step = fun e -> case e | TmVar(n) => NoTm | TmLam(t, b) => NoTm | TmAp(x, y) => (if is_value(x) then (if is_value(y) then case x | TmVar(n) => NoTm | TmLam(t, b) => SomeTm(subst((0, y, b))) | TmAp(f, a) => NoTm end else case step(y) | NoTm => NoTm | SomeTm(yp) => SomeTm(TmAp(x, yp)) end) else case step(x) | NoTm => NoTm | SomeTm(xp) => SomeTm(TmAp(xp, y)) end) end in ";
+
+let program = (rest: string): string => prelude ++ rest;
+
+/* --- (a) Smoke: every decision procedure passes the totality gate ------ */
+
+/* A refl instantiation at `f(x)` runs the instantiation gate on the
+ * substituted `f` (its FixF spine must be detected structurally
+ * recursive). Proven with no obligations means the gate passed. */
+let smoke = (fn_app: string): unit => {
+  let src =
+    program(
+      "theorem t = forall v: Term -> forall w: Ty -> forall ts: [Ty] -> forall i: Int -> forall m: MaybeTm -> "
+      ++ fn_app
+      ++ " == "
+      ++ fn_app
+      ++ " proof rewrite refl end in t",
+    );
+  let (pm, proof) = run_named("t", src);
+  check_obligation_count(
+    "smoke: no obligations for " ++ fn_app,
+    0,
+    pm,
+    proof,
+  );
+  check_proven("smoke: " ++ fn_app ++ " refl is Proven", pm, proof);
+};
+
+let test_smoke_ty_eq = () => smoke("ty_eq((w, w))");
+let test_smoke_nth_ty = () => smoke("nth_ty((ts, i))");
+let test_smoke_infer = () => smoke("infer((ts, v))");
+let test_smoke_is_value = () => smoke("is_value(v)");
+let test_smoke_step = () => smoke("step(v)");
+let test_smoke_subst = () => smoke("subst((i, v, v))");
+let test_smoke_shift = () => smoke("shift((i, i, v))");
+let test_smoke_is_some_tm = () => smoke("is_some_tm(m)");
+
+/* --- Dynamics sanity ---------------------------------------------------
+ *
+ * Each closed equation evaluates to `true`, which checks the encoding's
+ * dynamics. They run in the evaluator, not as `assume`d facts, because
+ * discharge by closed evaluation never runs a recursive function. */
+
+let closed_fact = (fact: string): unit =>
+  Alcotest.check(
+    Alcotest.bool,
+    fact,
+    true,
+    Exp.fast_equal(
+      parse_and_evaluate(program(fact)),
+      Exp.temp(Atom(Bool(true))),
+    ),
+  );
+
+/* infer types the identity function. */
+let test_dyn_infer_id = () =>
+  closed_fact("infer(([], TmLam(TB, TmVar(0)))) == SomeTy(TArr(TB, TB))");
+
+/* infer rejects an unbound variable and a self-application shape. */
+let test_dyn_infer_unbound = () =>
+  closed_fact("infer(([], TmVar(0))) == NoTy");
+
+/* A well-typed application: (\\x:TB. x) applied under a lambda. */
+let test_dyn_infer_ap = () =>
+  closed_fact(
+    "infer(([], TmAp(TmLam(TB, TmVar(0)), TmLam(TB, TmVar(0))))) == NoTy",
+  );
+
+/* step: beta fires on value-value application. */
+let test_dyn_step_beta = () =>
+  closed_fact(
+    "step(TmAp(TmLam(TB, TmVar(0)), TmLam(TB, TmVar(0)))) == SomeTm(TmLam(TB, TmVar(0)))",
+  );
+
+/* step: congruence-1 steps the head of a nested application. */
+let test_dyn_step_cong = () =>
+  closed_fact(
+    "step(TmAp(TmAp(TmLam(TB, TmVar(0)), TmLam(TB, TmVar(0))), TmVar(3))) == SomeTm(TmAp(TmLam(TB, TmVar(0)), TmVar(3)))",
+  );
+
+/* step: values and stuck terms do not step. */
+let test_dyn_step_stuck = () => closed_fact("step(TmVar(0)) == NoTm");
+
+/* --- (b) Canonical forms ------------------------------------------------ */
+
+/* The ==>-chain phrasing is fully provable: every case is closed by
+ * evaluation alone (the McCarthy dynamics of `==>` turn a false
+ * antecedent into `true` without touching the consequent). */
+let canonical_impl_src =
+  program(
+    "theorem canonical = forall e: Term -> forall t1: Ty -> forall t2: Ty -> is_value(e) ==> infer(([], e)) == SomeTy(TArr(t1, t2)) ==> is_lam(e) proof induction e "
+    ++ "| TmVar(n) => from is_value(TmVar(n)) do step end; from false ==> infer(([], TmVar(n))) == SomeTy(TArr(t1, t2)) ==> is_lam(TmVar(n)) do step end "
+    /* FRICTION: evaluating the antecedent to `true` and stripping
+     * `true ==> _` by eval doesn't work: the eval step's leading
+     * auto-steps fire hidden FixUnwrap transitions inside the untouched
+     * middle antecedent, leaving it fix-unrolled and unmatchable for the
+     * later assume-intro (fast_equal). Introducing both antecedents by
+     * assume avoids evaluating near them. */
+    ++ "| TmLam(t, b) => assume h = is_value(TmLam(t, b)) => assume h = infer(([], TmLam(t, b))) == SomeTy(TArr(t1, t2)) => from is_lam(TmLam(t, b)) do step end "
+    ++ "| TmAp(x, y) => from is_value(TmAp(x, y)) do step end; from false ==> infer(([], TmAp(x, y))) == SomeTy(TArr(t1, t2)) ==> is_lam(TmAp(x, y)) do step end "
+    ++ "end in canonical",
+  );
+
+let test_canonical_impl_proven = () => {
+  let (pm, proof) = run_named("canonical", canonical_impl_src);
+  check_obligation_count(
+    "canonical (==> form): no obligations",
+    0,
+    pm,
+    proof,
+  );
+  check_proven("canonical (==> form) is fully Proven", pm, proof);
+};
+
+/* A small genuine theorem exercising the full TmVar eval chain of
+ * progress (an unbound variable types as nothing, so anything follows):
+ * 4 eval steps unfold infer/nth_ty, falsify the antecedent, and
+ * McCarthy-collapse the implication. */
+let var_never_types_src =
+  program(
+    "theorem var_never_types = forall n: Int -> forall t: Ty -> infer(([], TmVar(n))) == SomeTy(t) ==> false proof "
+    ++ "from infer(([], TmVar(n))) do step end; from nth_ty(([], n)) do step end; from NoTy == SomeTy(t) do step end; from false ==> false do step end in var_never_types",
+  );
+
+let test_var_never_types = () => {
+  let (pm, proof) = run_named("var_never_types", var_never_types_src);
+  check_obligation_count("var_never_types: no obligations", 0, pm, proof);
+  check_proven("var_never_types is fully Proven", pm, proof);
+};
+
+/* --- Step-unfolding helper lemmas (equality conclusions) ----------------
+ *
+ * `step` on an application unfolds to a three-way conditional blob; to
+ * reason under it the blob must be quoted verbatim as an eval target.
+ * These lemmas pay that cost once each and export small guarded
+ * equations whose antecedents discharge by lookup against split case_eq
+ * facts at the use sites. */
+
+let cong1_case = (hd: string, arg: string): string =>
+  "case step("
+  ++ hd
+  ++ ") | NoTm => NoTm | SomeTm(xp) => SomeTm(TmAp(xp, "
+  ++ arg
+  ++ ")) end";
+
+let cong2_case = (hd: string, arg: string): string =>
+  "case step("
+  ++ arg
+  ++ ") | NoTm => NoTm | SomeTm(yp) => SomeTm(TmAp("
+  ++ hd
+  ++ ", yp)) end";
+
+/* Congruence-1: a non-value head means the application steps iff the
+ * head does. */
+let lemma_step_ap_val1 =
+  "theorem step_ap_val1 = forall u1: Term -> forall u2: Term -> is_value(u1) == false ==> step(TmAp(u1, u2)) == ("
+  ++ cong1_case("u1", "u2")
+  /* TODO: finish the proof by collapsing the conditional the eval
+   * leaves. `progress` cites the lemma as stated. */
+  ++ ") proof assume h = is_value(u1) == false => from step(TmAp(u1, u2)) do step end; from is_value(u1) do rewrite h end end; ? in ";
+
+/* Congruence-2 at a lambda head: the head's value-ness is computed by
+ * evaluation inside the lemma, so no is_value(head) antecedent is
+ * needed. */
+let lemma_step_lam_ap2 =
+  "theorem step_lam_ap2 = forall w1: Ty -> forall q1: Term -> forall u2: Term -> is_value(u2) == false ==> step(TmAp(TmLam(w1, q1), u2)) == ("
+  ++ cong2_case("TmLam(w1, q1)", "u2")
+  /* TODO: finish, as for step_ap_val1. */
+  ++ ") proof assume h = is_value(u2) == false => from step(TmAp(TmLam(w1, q1), u2)) do step end; from is_value(TmLam(w1, q1)) do step end; from is_value(u2) do rewrite h end end; ? in ";
+
+/* Beta: both sides values, lambda head. */
+let lemma_step_beta = "theorem step_beta = forall w1: Ty -> forall q1: Term -> forall u2: Term -> is_value(u2) == true ==> step(TmAp(TmLam(w1, q1), u2)) == SomeTm(subst((0, u2, q1))) proof assume h = is_value(u2) == true => from step(TmAp(TmLam(w1, q1), u2)) do step end; from is_value(TmLam(w1, q1)) do step end; from is_value(u2) do rewrite h end end; ? in ";
+
+/* is_some_tm(SomeTm(v)) == true — needed because evaluating
+ * `is_some_tm(SomeTm(subst(...)))` directly would first unfold the
+ * CBV-forced `subst` application into an unquotable blob. */
+let lemma_some_tm_is_some = "theorem some_tm_is_some = forall u1: Term -> is_some_tm(SomeTm(u1)) == true proof from is_some_tm(SomeTm(u1)) do step end; from true == true do rewrite refl end end in ";
+
+/* The step-unfolding lemmas' proofs are partial (see the FRICTION notes
+ * in each source): every retained step is mark-free, no obligations are
+ * incurred (assume is intro), and the proof pins as Incomplete. Their
+ * statements still act as conditional rewrite rules at the progress use
+ * sites: a rule comes from its statement, not its proof. */
+let lemma_partial_test = (name: string, lemma: string): unit => {
+  let (pm, proof) = run_named(name, program(lemma ++ name));
+  if (Option.is_some(Test_ProofMap.find_marked_sub(pm, proof))) {
+    Alcotest.fail(
+      "lemma " ++ name ++ " should be mark-free\n" ++ dump(pm, proof),
+    );
+  };
+  check_obligation_count(
+    "lemma " ++ name ++ ": no obligations",
+    0,
+    pm,
+    proof,
+  );
+  check_status(
+    "lemma " ++ name ++ " pins as Incomplete",
+    ProofMap.Incomplete,
+    pm,
+    proof,
+  );
+};
+
+let lemma_test = (name: string, lemma: string): unit => {
+  let (pm, proof) = run_named(name, program(lemma ++ name));
+  check_proven("lemma " ++ name ++ " is fully Proven", pm, proof);
+  check_obligation_count(
+    "lemma " ++ name ++ ": no obligations",
+    0,
+    pm,
+    proof,
+  );
+};
+
+let test_lemma_step_ap_val1 = () =>
+  lemma_partial_test("step_ap_val1", lemma_step_ap_val1);
+let test_lemma_step_lam_ap2 = () =>
+  lemma_partial_test("step_lam_ap2", lemma_step_lam_ap2);
+let test_lemma_step_beta = () =>
+  lemma_partial_test("step_beta", lemma_step_beta);
+let test_lemma_some_tm_is_some = () =>
+  lemma_test("some_tm_is_some", lemma_some_tm_is_some);
+
+/* --- (c) Progress -------------------------------------------------------
+ *
+ * forall e -> forall t -> infer([], e) == SomeTy(t) ==>
+ *   is_value(e) || is_some_tm(step(e))
+ *
+ * by generalize t => induction e. TmVar and TmLam close outright. The
+ * TmAp case is driven by ADT/bool splits on the computed scrutinees of
+ * infer's unfolding, closing every branch the vocabulary can close:
+ *   - all branches where infer computes NoTy: antecedent evaluates to
+ *     false, McCarthy `==>` collapses the goal to true;
+ *   - head-not-value + step(x0) = SomeTm(_): congruence lemma;
+ *   - lambda head + value argument: beta lemma;
+ *   - lambda head + non-value argument + step(y0) = SomeTm(_):
+ *     congruence lemma;
+ *   - value head that is a TmVar or a TmAp: vacuous by canonical forms,
+ *     closed by ex falso (`revert` the value-ness case_eq into the goal,
+ *     rewrite x0 there by the shape case_eq, and let evaluation falsify
+ *     the antecedent);
+ *   - value head that steps to NoTm, and lambda head + non-value
+ *     argument stepping to NoTm: vacuous by the inductive hypothesis at
+ *     the type the enclosing split produced. `revert` the IH
+ *     instantiated there (`revert ih_x0 with t0 = tf0`), rewrite its
+ *     antecedent away with the case_eqs in scope, and the same ex falso
+ *     collapse finishes it.
+ * `progress` is fully Proven (test_progress_proven). */
+
+let progress_consequent = "is_value(TmAp(x0, y0)) || is_some_tm(step(TmAp(x0, y0)))";
+
+/* One antecedent-falsified leaf: collapse ap_result by evaluation,
+ * falsify, McCarthy-collapse. The splits on `infer` calls have already
+ * replaced them in the goal. */
+let noty_leaf = (pair: string): string =>
+  "from ap_result(("
+  ++ pair
+  ++ ")) do step end; from NoTy == SomeTy(t0) do step end; from false ==> "
+  ++ progress_consequent
+  ++ " do step end";
+
+let progress_src =
+  program(
+    lemma_step_ap_val1
+    ++ lemma_step_lam_ap2
+    ++ lemma_step_beta
+    ++ lemma_some_tm_is_some
+    ++ "theorem progress = forall e0: Term -> forall t0: Ty -> infer(([], e0)) == SomeTy(t0) ==> is_value(e0) || is_some_tm(step(e0)) proof generalize t0 => induction e0 "
+    ++ "| TmVar(m0) => forall t0 => from infer(([], TmVar(m0))) do step end; from nth_ty(([], m0)) do step end; from NoTy == SomeTy(t0) do step end; from false ==> is_value(TmVar(m0)) || is_some_tm(step(TmVar(m0))) do step end "
+    ++ "| TmLam(w0, q0) => forall t0 => assume h = infer(([], TmLam(w0, q0))) == SomeTy(t0) => from is_value(TmLam(w0, q0)) do step end; from true || is_some_tm(step(TmLam(w0, q0))) do step end "
+    ++ "| TmAp(x0, y0) => forall t0 => "
+    /* This case gets two inductive hypotheses, `ih_x0` and `ih_y0`,
+     * which the two leaves below cite as `ihx` / `ihy`. */
+    ++ "alias ihx = ih_x0 => "
+    ++ "alias ihy = ih_y0 => "
+    ++ "from infer(([], TmAp(x0, y0))) do step end; "
+    /* `alias tx = case_eq` at the top of a case names this split's case
+     * equation, so the deep IH leaves below can still cite it: as
+     * `case_eq` it would be shadowed by the splits nested inside. */
+    ++ "cases infer(([], x0)) "
+    ++ "| NoTy => "
+    ++ "cases infer(([], y0)) "
+    ++ "| NoTy => "
+    ++ noty_leaf("NoTy, NoTy")
+    ++ " | SomeTy(s0) => "
+    ++ noty_leaf("NoTy, SomeTy(s0)")
+    ++ " end "
+    ++ "| SomeTy(tf0) => alias tx = case_eq => "
+    ++ "cases tf0 "
+    ++ "| TB => cases infer(([], y0)) "
+    ++ "| NoTy => "
+    ++ noty_leaf("SomeTy(TB), NoTy")
+    ++ " | SomeTy(s0) => "
+    ++ noty_leaf("SomeTy(TB), SomeTy(s0)")
+    ++ " end "
+    ++ "| TArr(ta0, tb0) => cases infer(([], y0)) "
+    ++ "| NoTy => "
+    ++ noty_leaf("SomeTy(TArr(ta0, tb0)), NoTy")
+    ++ " | SomeTy(s0) => alias ty = case_eq => from ap_result((SomeTy(TArr(ta0, tb0)), SomeTy(s0))) do step end; "
+    ++ "cases ty_eq((ta0, s0)) "
+    ++ "| false => from if false then SomeTy(tb0) else NoTy do step end; from NoTy == SomeTy(t0) do step end; from false ==> "
+    ++ progress_consequent
+    ++ " do step end "
+    ++ "| true => from if true then SomeTy(tb0) else NoTy do step end; "
+    ++ "assume h = SomeTy(tb0) == SomeTy(t0) => "
+    /* The `is_value(x0)` split comes before the two goal-evaluating
+     * steps, so the ex falso leaves below get the goal as written and the
+     * evaluation happens only in the branch that wants it. */
+    ++ "cases is_value(x0) "
+    /* Congruence-1: the head steps, so the application steps. */
+    ++ "| false => alias vx = case_eq => from is_value(TmAp(x0, y0)) do step end; "
+    ++ "from false || is_some_tm(step(TmAp(x0, y0))) do step end; "
+    ++ "from step(TmAp(x0, y0)) do rewrite step_ap_val1 end end; "
+    ++ "cases step(x0) "
+    /* Vacuous by the inductive hypothesis. IH(x0) at t0 := tf0, with
+     * case_eq infer(([], x0)) == SomeTy(tf0) and is_value(x0) == false,
+     * forces step(x0) == SomeTm(_), which contradicts case_eq
+     * step(x0) == NoTm. The IH is quantified (`forall t0 -> A(t0) ==> D`)
+     * and D doesn't mention t0, so matching can't fix the binder: the
+     * citation has to say what t0 is. `revert ihx with t0 = tf0` moves the
+     * instance into the goal; then the case_eqs in scope rewrite A to
+     * `SomeTy(tf0) == SomeTy(tf0)` (refl: true) and D to `false`,
+     * leaving `false ==> G`, which McCarthy-collapses to true. */
+    ++ "| NoTm => alias sx = case_eq => revert ihx with t0 = tf0 => "
+    ++ "from infer(([], x0)) do rewrite tx end end; "
+    ++ "from SomeTy(tf0) == SomeTy(tf0) do rewrite refl end end; "
+    ++ "from true ==> is_value(x0) || is_some_tm(step(x0)) do step end; "
+    ++ "from is_value(x0) do rewrite vx end end; "
+    ++ "from false || is_some_tm(step(x0)) do step end; "
+    ++ "from step(x0) do rewrite sx end end; "
+    ++ "from is_some_tm(NoTm) do step end; "
+    ++ "from false ==> is_some_tm(case NoTm | NoTm => NoTm | SomeTm(xp) => SomeTm(TmAp(xp, y0)) end) do step end "
+    ++ "| SomeTm(u0) => from is_some_tm(case SomeTm(u0) | NoTm => NoTm | SomeTm(xp) => SomeTm(TmAp(xp, y0)) end) do step end "
+    ++ "end "
+    ++ "| true => cases x0 "
+    /* Vacuous by canonical forms: is_value(x0) == true and
+     * x0 == TmVar(m0) are contradictory. Reverting the value-ness fact
+     * and rewriting x0 by the split's own case_eq gives
+     * `is_value(TmVar(m0)) == true`, which evaluates to `false`. */
+    ++ "| TmVar(m0) => alias hx0 = case_eq => revert is_value(x0) == true => from x0 do rewrite hx0 end end; from is_value(TmVar(m0)) do step end; from false == true do step end; from false ==> (is_value(TmAp(TmVar(m0), y0)) || is_some_tm(step(TmAp(TmVar(m0), y0)))) do step end "
+    ++ "| TmLam(w0, q0) => from is_value(TmAp(TmLam(w0, q0), y0)) do step end; "
+    ++ "from false || is_some_tm(step(TmAp(TmLam(w0, q0), y0))) do step end; "
+    ++ "cases is_value(y0) "
+    /* Beta: the canonical-forms leaf. */
+    ++ "| true => from step(TmAp(TmLam(w0, q0), y0)) do rewrite step_beta end end; from is_some_tm(SomeTm(subst((0, y0, q0)))) do rewrite some_tm_is_some end end "
+    /* Congruence-2 at a lambda head. */
+    ++ "| false => alias vy = case_eq => from step(TmAp(TmLam(w0, q0), y0)) do rewrite step_lam_ap2 end end; "
+    ++ "cases step(y0) "
+    /* The same IH leaf as above, at IH(y0) and t0 := s0, cited through
+     * the `ihy` alias. */
+    ++ "| NoTm => alias sy = case_eq => revert ihy with t0 = s0 => "
+    ++ "from infer(([], y0)) do rewrite ty end end; "
+    ++ "from SomeTy(s0) == SomeTy(s0) do rewrite refl end end; "
+    ++ "from true ==> is_value(y0) || is_some_tm(step(y0)) do step end; "
+    ++ "from is_value(y0) do rewrite vy end end; "
+    ++ "from false || is_some_tm(step(y0)) do step end; "
+    ++ "from step(y0) do rewrite sy end end; "
+    ++ "from is_some_tm(NoTm) do step end; "
+    ++ "from false ==> is_some_tm(case NoTm | NoTm => NoTm | SomeTm(yp) => SomeTm(TmAp(TmLam(w0, q0), yp)) end) do step end "
+    ++ "| SomeTm(u0) => from is_some_tm(case SomeTm(u0) | NoTm => NoTm | SomeTm(yp) => SomeTm(TmAp(TmLam(w0, q0), yp)) end) do step end "
+    ++ "end "
+    ++ "end "
+    /* Same ex falso as the TmVar leaf: is_value(x0) == true with
+     * x0 == TmAp(f0, a0). */
+    ++ "| TmAp(f0, a0) => alias hx0 = case_eq => revert is_value(x0) == true => from x0 do rewrite hx0 end end; from is_value(TmAp(f0, a0)) do step end; from false == true do step end; from false ==> (is_value(TmAp(TmAp(f0, a0), y0)) || is_some_tm(step(TmAp(TmAp(f0, a0), y0)))) do step end "
+    ++ "end "
+    ++ "end "
+    ++ "end "
+    ++ "end "
+    ++ "end "
+    ++ "end in progress",
+  );
+
+let test_progress_proven = () => {
+  let (pm, proof) = run_named("progress", progress_src);
+  /* Mark-free, with no holes. */
+  if (Option.is_some(Test_ProofMap.find_marked_sub(pm, proof))) {
+    Alcotest.fail(
+      "progress should be mark-free\n--- proof dump ---\n" ++ dump(pm, proof),
+    );
+  };
+  /* The three step-lemma applications each incur exactly their
+   * instantiated antecedent, all discharged Remote against split case_eq
+   * facts. Nothing is Pending. */
+  let obs = ProofMap.obligations_of_proof(pm, proof);
+  check_obligation_count(
+    "progress: exactly the 3 lemma antecedents",
+    3,
+    pm,
+    proof,
+  );
+  if (!
+        List.for_all(
+          ~f=
+            (ob: Obligation.t) =>
+              switch (ob.discharge) {
+              | Obligation.Remote(_) => true
+              | _ => false
+              },
+          obs,
+        )) {
+    Alcotest.fail(
+      "all progress obligations should discharge Remote (channel 1):\n"
+      ++ String.concat(~sep="\n", List.map(~f=show_obligation, obs)),
+    );
+  };
+  /* Every leaf closes: `progress` for STLC is proven in Hazel itself. The
+   * two vacuous leaves need the quantified inductive hypothesis at a type
+   * the split produced (`revert ihx with t0 = tf0` and
+   * `revert ihy with t0 = s0`), each naming its IH through an `alias`. */
+  check_proven_given_lemmas("progress is fully Proven", pm, proof);
+};
+
+/* --- Addressing occurrences in an unfolded body ------------------------
+
+   After `eval step(TmAp(u1, u2))` unfolds step's body into the goal, the
+   calls in it name their functions, so written selectors find them: one
+   to another definition (`is_value(u2)`) and a recursive one
+   (`step(u1)`). */
+
+let unroll_probe = (piece: string): (ProofMap.t, Proof.t) => {
+  let src =
+    program(
+      "theorem bp = forall u1: Term -> forall u2: Term -> is_value(u1) == false ==> step(TmAp(u1, u2)) == NoTm proof assume h = is_value(u1) == false => from step(TmAp(u1, u2)) do step end; from is_value(u1) do rewrite h end end; from "
+      ++ piece
+      ++ " do step end; ? in bp",
+    );
+  run_named("bp", src);
+};
+
+let test_unfolded_call_addressable = (piece: string, ()) => {
+  let (pm, proof) = unroll_probe(piece);
+  if (has_mark_kind(
+        pm,
+        proof,
+        fun
+        | ProofMark.PatternNotFound(_) => true
+        | _ => false,
+      )) {
+    Alcotest.fail(piece ++ " should be addressable\n" ++ dump(pm, proof));
+  };
+};
+
+/* --- Pins: inductive hypotheses --------------------------------------- */
+
+/* Structural induction over a user ADT generates inductive hypotheses,
+ * although recursive-ADT constructor payloads carry the unrolled `rec`
+ * form while the scrutinee carries the alias form (see
+ * `Induction.hypotheses`).
+ *
+ * `revert` matches an in-scope fact by `Exp.fast_equal`, so a mark-free
+ * revert of the spelled-out statement pins the IH exactly: the goal at
+ * the sub-term x0, still quantified over t0 because of the
+ * `generalize`. */
+let ih_probe_src = (cite: string): string =>
+  program(
+    "theorem ihprobe = forall e0: Term -> forall t0: Ty -> infer(([], e0)) == SomeTy(t0) ==> is_value(e0) || is_some_tm(step(e0)) proof generalize t0 => induction e0 "
+    ++ "| TmVar(m0) => ? | TmLam(w0, q0) => ? "
+    ++ "| TmAp(x0, y0) => forall t0 => "
+    ++ cite
+    ++ " end in ihprobe",
+  );
+
+/* The IH exists, quantified over t0, at the sub-term x0. */
+let test_ih_exists_quantified = () => {
+  let (pm, proof) =
+    run_named(
+      "ihprobe",
+      ih_probe_src(
+        "revert forall t0 -> infer(([], x0)) == SomeTy(t0) ==> is_value(x0) || is_some_tm(step(x0)) => ?",
+      ),
+    );
+  if (has_mark_kind(
+        pm,
+        proof,
+        fun
+        | ProofMark.UnknownFactReverted => true
+        | _ => false,
+      )) {
+    Alcotest.fail(
+      "the quantified IH at x0 should be an in-scope fact\n"
+      ++ dump(pm, proof),
+    );
+  };
+};
+
+/* Negative control: the IH is at the sub-term, not at the scrutinee. */
+let test_ih_not_at_scrutinee = () => {
+  let (pm, proof) =
+    run_named(
+      "ihprobe",
+      ih_probe_src(
+        "revert forall t0 -> infer(([], TmAp(x0, y0))) == SomeTy(t0) ==> is_value(TmAp(x0, y0)) || is_some_tm(step(TmAp(x0, y0))) => ?",
+      ),
+    );
+  if (!
+        has_mark_kind(
+          pm,
+          proof,
+          fun
+          | ProofMark.UnknownFactReverted => true
+          | _ => false,
+        )) {
+    Alcotest.fail("the goal at the scrutinee is not an IH");
+  };
+};
+
+/* Without a `with` clause, citing the quantified IH is refused: its
+   conclusion doesn't mention `t0`, so matching it leaves the binder
+   unresolved while the antecedent mentions it, an underdetermined
+   instantiation. */
+let test_ih_citation_underdetermined_without_with = () => {
+  let (pm, proof) =
+    run_named(
+      "ihprobe",
+      ih_probe_src(
+        /* This case installs two inductive hypotheses, one per sub-term;
+           the `alias` names x0's. */
+        "alias ihx = ih_x0 => revert ihx => from is_value(x0) || is_some_tm(step(x0)) do rewrite ihx end end",
+      ),
+    );
+  if (!
+        has_mark_kind(
+          pm,
+          proof,
+          fun
+          | ProofMark.UnderdeterminedInstantiation(_) => true
+          | _ => false,
+        )) {
+    Alcotest.fail(
+      "citing the quantified IH with no instantiation should still be "
+      ++ "refused as underdetermined\n"
+      ++ dump(pm, proof),
+    );
+  };
+};
+
+/* ...and with one it goes through: `revert ih_y0 with t0 = <ty>` moves the
+   instance of the IH into the goal, as the vacuous `progress` leaves do
+   (test_progress_proven). The IH is cited by name. */
+let test_ih_instantiated_with_clause = () => {
+  let (pm, proof) =
+    run_named("ihprobe", ih_probe_src("revert ih_y0 with t0 = t0 => ?"));
+  if (Option.is_some(Test_ProofMap.find_marked_sub(pm, proof))) {
+    Alcotest.fail(
+      "instantiating the quantified IH should be mark-free\n"
+      ++ dump(pm, proof),
+    );
+  };
+};
+
+/* The binder must actually be one the IH quantifies. */
+let test_ih_instantiation_unknown_binder = () => {
+  let (pm, proof) =
+    run_named("ihprobe", ih_probe_src("revert ih_y0 with zz = t0 => ?"));
+  if (!
+        has_mark_kind(
+          pm,
+          proof,
+          fun
+          | ProofMark.RevertFactNotQuantified(_) => true
+          | _ => false,
+        )) {
+    Alcotest.fail(
+      "`with zz = ...` names no binder of the IH and should be marked\n"
+      ++ dump(pm, proof),
+    );
+  };
+};
+
+let tests = (
+  "Evaluator.MilestoneSTLC",
+  [
+    test_case("smoke: ty_eq passes the gate", `Quick, test_smoke_ty_eq),
+    test_case("smoke: nth_ty passes the gate", `Quick, test_smoke_nth_ty),
+    test_case("smoke: infer passes the gate", `Quick, test_smoke_infer),
+    test_case("smoke: is_value passes the gate", `Quick, test_smoke_is_value),
+    test_case("smoke: step passes the gate", `Quick, test_smoke_step),
+    test_case("smoke: subst passes the gate", `Quick, test_smoke_subst),
+    test_case("smoke: shift passes the gate", `Quick, test_smoke_shift),
+    test_case(
+      "smoke: is_some_tm passes the gate",
+      `Quick,
+      test_smoke_is_some_tm,
+    ),
+    test_case("dynamics: infer types identity", `Quick, test_dyn_infer_id),
+    test_case(
+      "dynamics: infer rejects unbound var",
+      `Quick,
+      test_dyn_infer_unbound,
+    ),
+    test_case(
+      "dynamics: infer on an ill-typed application",
+      `Quick,
+      test_dyn_infer_ap,
+    ),
+    test_case("dynamics: beta step", `Quick, test_dyn_step_beta),
+    test_case("dynamics: congruence step", `Quick, test_dyn_step_cong),
+    test_case("dynamics: stuck term", `Quick, test_dyn_step_stuck),
+    test_case(
+      "canonical forms (==> form) fully proven",
+      `Quick,
+      test_canonical_impl_proven,
+    ),
+    test_case("var_never_types fully proven", `Quick, test_var_never_types),
+    test_case("lemma step_ap_val1", `Quick, test_lemma_step_ap_val1),
+    test_case("lemma step_lam_ap2", `Quick, test_lemma_step_lam_ap2),
+    test_case("lemma step_beta", `Quick, test_lemma_step_beta),
+    test_case("lemma some_tm_is_some", `Quick, test_lemma_some_tm_is_some),
+    test_case("progress is fully proven", `Quick, test_progress_proven),
+    test_case(
+      "ADT induction generates a quantified IH",
+      `Quick,
+      test_ih_exists_quantified,
+    ),
+    test_case(
+      "the IH is at the sub-term, not the scrutinee",
+      `Quick,
+      test_ih_not_at_scrutinee,
+    ),
+    test_case(
+      "quantified IH citation is underdetermined without `with`",
+      `Quick,
+      test_ih_citation_underdetermined_without_with,
+    ),
+    test_case(
+      "quantified IH instantiates with a `with` clause",
+      `Quick,
+      test_ih_instantiated_with_clause,
+    ),
+    test_case(
+      "`with` must name a binder the IH quantifies",
+      `Quick,
+      test_ih_instantiation_unknown_binder,
+    ),
+    test_case(
+      "a call to another definition in an unfolded body is addressable",
+      `Quick,
+      test_unfolded_call_addressable("is_value(u2)"),
+    ),
+    test_case(
+      "a recursive call in an unfolded body is addressable",
+      `Quick,
+      test_unfolded_call_addressable("step(u1)"),
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_RootMissingRepro.re</code> · A user's STLC program with holes: every row the stepper reaches is checked.</summary>

<!-- changetour:hunk file="test/evaluator/Test_RootMissingRepro.re" summary="A user's STLC program with holes: every row the stepper reaches is checked." baseBlob="239d35b9fe90fce3e531319b19b60606c8777ac5" -->

```diff
@@ -0,0 +1,112 @@
+open Alcotest;
+open Poly;
+
+/* User-reported program: STLC progress development with `?` holes left in
+ * the two step(_)==NoTm branches and trailing lemma holes. */
+let user_src = {prog|type Ty = +TB+TArr(Ty, Ty) in
+type Term = +TmVar(Int)+TmLam(Ty, Term)+TmAp(Term, Term) in
+type MaybeTy = +NoTy+SomeTy(Ty) in
+type MaybeTm = +NoTm+SomeTm(Term) in
+let ty_eq = fun p -> case p | (TB, TB) => true | (TB, TArr(x, y)) => false | (TArr(x, y), TB) => false | (TArr(x1, y1), TArr(x2, y2)) => ty_eq((x1, x2)) && ty_eq((y1, y2)) end in
+let nth_ty = fun p -> case p | ([], n) => NoTy | (t :: rest, n) => if n == 0 then SomeTy(t) else nth_ty((rest, n - 1)) end in
+let lam_result = fun p -> case p | (t, NoTy) => NoTy | (t, SomeTy(t2)) => SomeTy(TArr(t, t2)) end in
+let ap_result = fun p -> case p | (NoTy, m) => NoTy | (SomeTy(TB), m) => NoTy | (SomeTy(TArr(ta, tb)), NoTy) => NoTy | (SomeTy(TArr(ta, tb)), SomeTy(s)) => (if ty_eq((ta, s)) then SomeTy(tb) else NoTy) end in
+let infer = fun p -> case p | (ctx, TmVar(n)) => nth_ty((ctx, n)) | (ctx, TmLam(t, b)) => lam_result((t, infer((t :: ctx, b)))) | (ctx, TmAp(e1, e2)) => ap_result((infer((ctx, e1)), infer((ctx, e2)))) end in
+let is_value = fun e -> case e | TmVar(n) => false | TmLam(t, b) => true | TmAp(x, y) => false end in
+let is_lam = fun e -> case e | TmLam(t, b) => true | TmVar(n) => false | TmAp(x, y) => false end in
+let is_some_tm = fun m -> case m | NoTm => false | SomeTm(x) => true end in
+let shift = fun p -> case p | (d, c, TmVar(n)) => (if n < c then TmVar(n) else TmVar(n + d)) | (d, c, TmLam(t, b)) => TmLam(t, shift((d, c + 1, b))) | (d, c, TmAp(x, y)) => TmAp(shift((d, c, x)), shift((d, c, y))) end in
+let subst = fun p -> case p | (j, v, TmVar(n)) => (if n == j then v else TmVar(n)) | (j, v, TmLam(t, b)) => TmLam(t, subst((j + 1, shift((1, 0, v)), b))) | (j, v, TmAp(x, y)) => TmAp(subst((j, v, x)), subst((j, v, y))) end in
+let step = fun e -> case e | TmVar(n) => NoTm | TmLam(t, b) => NoTm | TmAp(x, y) => (if is_value(x) then (if is_value(y) then case x | TmVar(n) => NoTm | TmLam(t, b) => SomeTm(subst((0, y, b))) | TmAp(f, a) => NoTm end else case step(y) | NoTm => NoTm | SomeTm(yp) => SomeTm(TmAp(x, yp)) end) else case step(x) | NoTm => NoTm | SomeTm(xp) => SomeTm(TmAp(xp, y)) end) end in
+theorem step_ap_val1 = forall u1: Term -> forall u2: Term -> is_value(u1) == false ==> step(TmAp(u1, u2)) == (case step(u1) | NoTm => NoTm | SomeTm(xp) => SomeTm(TmAp(xp, u2)) end) proof assume h = is_value(u1) == false => from step(TmAp(u1, u2)) do step end; from is_value(u1) do rewrite h end end; ? in
+theorem step_lam_ap2 = forall w1: Ty -> forall q1: Term -> forall u2: Term -> is_value(u2) == false ==> step(TmAp(TmLam(w1, q1), u2)) == (case step(u2) | NoTm => NoTm | SomeTm(yp) => SomeTm(TmAp(TmLam(w1, q1), yp)) end) proof assume h = is_value(u2) == false => from step(TmAp(TmLam(w1, q1), u2)) do step end; from is_value(TmLam(w1, q1)) do step end; from is_value(u2) do rewrite h end end; ? in
+theorem step_beta = forall w1: Ty -> forall q1: Term -> forall u2: Term -> is_value(u2) == true ==> step(TmAp(TmLam(w1, q1), u2)) == SomeTm(subst((0, u2, q1))) proof assume h = is_value(u2) == true => from step(TmAp(TmLam(w1, q1), u2)) do step end; from is_value(TmLam(w1, q1)) do step end; from is_value(u2) do rewrite h end end; ? in
+theorem some_tm_is_some = forall u1: Term -> is_some_tm(SomeTm(u1)) == true proof from is_some_tm(SomeTm(u1)) do step end; from true == true do rewrite refl end end in
+theorem progress = forall e0: Term -> forall t0: Ty -> infer(([], e0)) == SomeTy(t0) ==> is_value(e0) || is_some_tm(step(e0)) proof generalize t0 => induction e0
+| TmVar(m0) => forall t0 => from infer(([], TmVar(m0))) do step end; from nth_ty(([], m0)) do step end; from NoTy == SomeTy(t0) do step end; from false ==> is_value(TmVar(m0)) || is_some_tm(step(TmVar(m0))) do step end
+| TmLam(w0, q0) => forall t0 => assume h = infer(([], TmLam(w0, q0))) == SomeTy(t0) => from is_value(TmLam(w0, q0)) do step end; from true || is_some_tm(step(TmLam(w0, q0))) do step end
+| TmAp(x0, y0) => forall t0 => from infer(([], TmAp(x0, y0))) do step end; cases infer(([], x0))
+| NoTy => alias tx = case_eq => from infer(([], x0)) do rewrite tx end end; cases infer(([], y0))
+| NoTy => alias ty = case_eq => from infer(([], y0)) do rewrite ty end end; from ap_result((NoTy, NoTy)) do step end; from NoTy == SomeTy(t0) do step end; from false ==> is_value(TmAp(x0, y0)) || is_some_tm(step(TmAp(x0, y0))) do step end
+| SomeTy(s0) => alias ty = case_eq => from infer(([], y0)) do rewrite ty end end; from ap_result((NoTy, SomeTy(s0))) do step end; from NoTy == SomeTy(t0) do step end; from false ==> is_value(TmAp(x0, y0)) || is_some_tm(step(TmAp(x0, y0))) do step end
+end
+| SomeTy(tf0) => alias tx = case_eq => from infer(([], x0)) do rewrite tx end end; cases tf0
+| TB => cases infer(([], y0))
+| NoTy => alias ty = case_eq => from infer(([], y0)) do rewrite ty end end; from ap_result((SomeTy(TB), NoTy)) do step end; from NoTy == SomeTy(t0) do step end; from false ==> is_value(TmAp(x0, y0)) || is_some_tm(step(TmAp(x0, y0))) do step end
+| SomeTy(s0) => alias ty = case_eq => from infer(([], y0)) do rewrite ty end end; from ap_result((SomeTy(TB), SomeTy(s0))) do step end; from NoTy == SomeTy(t0) do step end; from false ==> is_value(TmAp(x0, y0)) || is_some_tm(step(TmAp(x0, y0))) do step end
+end
+| TArr(ta0, tb0) => cases infer(([], y0))
+| NoTy => alias ty = case_eq => from infer(([], y0)) do rewrite ty end end; from ap_result((SomeTy(TArr(ta0, tb0)), NoTy)) do step end; from NoTy == SomeTy(t0) do step end; from false ==> is_value(TmAp(x0, y0)) || is_some_tm(step(TmAp(x0, y0))) do step end
+| SomeTy(s0) => alias ty = case_eq => from infer(([], y0)) do rewrite ty end end; from ap_result((SomeTy(TArr(ta0, tb0)), SomeTy(s0))) do step end; cases ty_eq((ta0, s0))
+| false => alias teq = case_eq => from ty_eq((ta0, s0)) do rewrite teq end end; from if false then SomeTy(tb0) else NoTy do step end; from NoTy == SomeTy(t0) do step end; from false ==> is_value(TmAp(x0, y0)) || is_some_tm(step(TmAp(x0, y0))) do step end
+| true => alias teq = case_eq => from ty_eq((ta0, s0)) do rewrite teq end end; from if true then SomeTy(tb0) else NoTy do step end; assume h = SomeTy(tb0) == SomeTy(t0) => cases is_value(x0)
+| false => from is_value(TmAp(x0, y0)) do step end; from false || is_some_tm(step(TmAp(x0, y0))) do step end; from step(TmAp(x0, y0)) do rewrite step_ap_val1 end end; cases step(x0)
+| NoTm => ?
+| SomeTm(u0) => alias sx = case_eq => from step(x0) do rewrite sx end end; from is_some_tm(case SomeTm(u0) | NoTm => NoTm | SomeTm(xp) => SomeTm(TmAp(xp, y0)) end) do step end
+end
+| true => cases x0
+| TmVar(m0) => alias hx0 = case_eq => revert is_value(x0) == true => from x0 do rewrite hx0 end end; from is_value(TmVar(m0)) == true do step end; from false == true do step end; from false ==> (is_value(TmAp(TmVar(m0), y0)) || is_some_tm(step(TmAp(TmVar(m0), y0)))) do step end
+| TmLam(w0, q0) => from is_value(TmAp(TmLam(w0, q0), y0)) do step end; from false || is_some_tm(step(TmAp(TmLam(w0, q0), y0))) do step end; cases is_value(y0)
+| true => from step(TmAp(TmLam(w0, q0), y0)) do rewrite step_beta end end; from is_some_tm(SomeTm(subst((0, y0, q0)))) do rewrite some_tm_is_some end end
+| false => from step(TmAp(TmLam(w0, q0), y0)) do rewrite step_lam_ap2 end end; cases step(y0)
+| NoTm => ?
+| SomeTm(u0) => alias sy = case_eq => from step(y0) do rewrite sy end end; from is_some_tm(case SomeTm(u0) | NoTm => NoTm | SomeTm(yp) => SomeTm(TmAp(TmLam(w0, q0), yp)) end) do step end
+end
+end
+| TmAp(f0, a0) => alias hx0 = case_eq => revert is_value(x0) == true => from x0 do rewrite hx0 end end; from is_value(TmAp(f0, a0)) == true do step end; from false == true do step end; from false ==> (is_value(TmAp(TmAp(f0, a0), y0)) || is_some_tm(step(TmAp(TmAp(f0, a0), y0)))) do step end
+end
+end
+end
+end
+end
+end
+end in progress|prog};
+
+/* Every row the walk reaches has the checker's entry, and every row with
+ * a goal has its state, in each theorem of a large development. */
+let test_rows_are_checked = () => {
+  let statics = Test_StepperView.Fixture.statics(user_src);
+  let cell =
+    Test_StepperView.Fixture.calculate(
+      ~is_edited=true,
+      statics,
+      Web.EvalResult.Model.init,
+    );
+  let names =
+    Web.Theorems.Model.theorems(cell.theorems)
+    |> List.map(~f=((_, thm: Web.Theorems.Model.theorem)) => thm.name);
+  check(int, "the program has 5 theorems", 5, List.length(names));
+  let violations = name => {
+    let f = Test_StepperView.Fixture.of_cell(~name, statics, cell);
+    Test_StepperView.Fixture.all(f)
+    |> List.concat_map(~f=(row: Web.StepperRows.t) =>
+         (
+           row.entry == None
+             ? [name ++ ": a row the checker didn't reach"] : []
+         )
+         @ (
+           row.goal != None
+           && Web.StepperView.Model.find(row.key, f.theorem.stepper) == None
+             ? [name ++ ": a row with a goal but no state"] : []
+         )
+       );
+  };
+  check(
+    list(string),
+    "violations",
+    [],
+    List.concat_map(~f=violations, names),
+  );
+};
+
+let tests = (
+  "Evaluator.RootMissingRepro",
+  [
+    /* Slow: this development takes minutes to check. */
+    test_case(
+      "user STLC progress program: every row is checked",
+      `Slow,
+      test_rows_are_checked,
+    ),
+  ],
+);
```

</details>

## Miscellaneous <!-- collapsed -->

Switch arms for the new constructors and sort, TermBase and Grammar threading, pretty-printing, the Menhir parser, editor CSS for the new sort, comment updates and test plumbing.

<details>
<summary><code>src/haz3lcore/EditorTransform.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/EditorTransform.re" baseBlob="04c0a3c0bc30a0190763334ccf7bc2f914070a0b" -->

```diff
@@ -372,8 +372,8 @@ module Reflow = {
  * Tokens are matched by id first: the printer stamps term ids onto the
  * pieces it writes, so a carried-over sub-term's tokens keep theirs. A
  * node the edit rebuilt has fresh ids, and its tokens are matched to the
- * old ones by label between the id matches, so that rebuilding a form
- * keeps the layout around its other children. */
+ * old ones by label between the id matches, so that rebuilding an
+ * induction to add a case keeps the layout around its other cases. */
 module Keep = {
   /* A segment as its tokens (tile shards, grout, projectors), with the
    * run of secondary before each one and one more for the run at the
```

</details>

<details>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="7485c0594032b6e16a422d765b4fb0f918627d81" -->

```diff
@@ -409,7 +412,7 @@ let infix_delimiter_ops_prefixes: list(Token.t) =
        /* The prover's delimiters (`at`, `do`, `with`, `proof`) would
           make common short variables (`a`, `d`, `w`, `p`) mold as
           operators in broken buffers outside proofs. */
-       | _ when form.mold.out == Proof => None
+       | _ when form.mold.out == Proof || form.mold.out == PRul => None
        | _ when fam == Theorem => None
        /* Only NON-leading delimiters contribute prefixes. A
           non-leading delimiter (the `in` of a let) is typed in infix
```

</details>

<details>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="7485c0594032b6e16a422d765b4fb0f918627d81" -->

```diff
@@ -867,7 +873,7 @@ let classify_label = (sort: Sort.t, label: Label.t): (t, Sort.t) => {
  * segment (Segment.parenthesize). classify_label can't be used for
  * this: parenthesization must always produce the Parens form, and at
  * Drv(Exp)/Drv(Pat) classify_label finds the Ap form first (see
- * same_label_rank). Sorts with no registered paren row (Rul, Mod,
+ * same_label_rank). Sorts with no registered paren row (Rul, PRul, Mod,
  * Sig, MPat, Any, remaining Drv) do fall back to classify_label:
  * (Parens, Any) with the op fallback mold. */
 let parens_form = (sort: Sort.t): (t, Sort.t) =>
```

</details>

<details>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" baseBlob="1ab07672aa4d8b39c283d9560509476e0e989f58" -->

```diff
@@ -498,6 +529,7 @@ let rec go_s = (s: Sort.t, skel: Skel.t, seg: Segment.t): Any.t =>
   | Typ => Typ(typ(unsorted(Typ, skel, seg)))
   | Exp => Exp(exp(unsorted(Exp, skel, seg)))
   | Rul => Rul(rul(unsorted(Rul, skel, seg)))
+  | PRul => PRul(prul(unsorted(PRul, skel, seg)))
   | Mod => Mod(mod_(unsorted(Mod, skel, seg))) /* Phase 1.2: proper module parsing */
   | Sig => Sig(sig_(unsorted(Sig, skel, seg)))
   | MPat => MPat(mpat(unsorted(MPat, skel, seg)))
```

</details>

<details>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" baseBlob="1ab07672aa4d8b39c283d9560509476e0e989f58" -->

```diff
@@ -1735,12 +1767,14 @@ and mpat_term: unsorted => TermBase.MPat.term = {
 and proof = unsorted => {
   let (term, inner_ids) = proof_term(unsorted);
   let lexeme = take_lexeme();
-  /* Own tile ids first, then absorbed child ids. */
+  /* Own tile ids first, then absorbed child ids: ExpToSegment's
+     split arms read them back in this order. */
   let ids = ids(unsorted) @ inner_ids;
   return(p => Proof(p), ~lexeme, ids, term);
 }
-/* Also returns the ids absorbed from a child, as exp_term does: `at n`
-   absorbs its literal's tile id. */
+/* Also returns the ids absorbed from a child, as exp_term does: the
+   split arms absorb their PRul child's `|`/`=>` tile ids, which
+   nothing else records, so ExpToSegment can re-emit those tiles. */
 and proof_term: unsorted => (Proof.term, list(Id.t)) = {
   let ret = (term: Proof.term) => (term, []);
   let hole = unsorted => Proof.hole(kids_of_unsorted(unsorted));
```

</details>

<details>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" baseBlob="1ab07672aa4d8b39c283d9560509476e0e989f58" -->

```diff
@@ -2112,9 +2195,10 @@ let for_projection =
           switch (tpat(unsorted)) {
           | _ => Some(TPat(tpat(unsorted)))
           }
-        /* Rul cases below prevent returning pseudo-terms
+        /* Rul/PRul cases below prevent returning pseudo-terms
          * consisting of case scrutinee + rule(s) */
-        | Rul => None
+        | Rul
+        | PRul => None
         | Mod => Some(Mod(mod_(unsorted)))
         | Sig => Some(Sig(sig_(unsorted)))
         | MPat => Some(MPat(mpat(unsorted)))
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="5e176c44bb377532558362144ac0ba7bbb4cefe0" -->

```diff
@@ -381,7 +381,9 @@ let external_precedence_proof = (p: Proof.t) =>
   | Parens(_)
   | AxiomStep(_)
   | EvalStep
-  | Focus(_) => Precedence.max
+  | Focus(_)
+  | Cases(_, _)
+  | Induction(_, _) => Precedence.max
   | Seq(_, _) => Precedence.semi
   | Forall(_, _)
   | Assume(_, _, _)
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="5e176c44bb377532558362144ac0ba7bbb4cefe0" -->

```diff
@@ -1188,6 +1190,18 @@ and parenthesize_proof =
       body: go(body),
     })
     |> rewrap
+  | Cases(scrut, cases) =>
+    Cases(
+      go_exp(~level=Precedence.rule_sep, scrut),
+      List.map(~f=((pat, body)) => (go_pat(pat), go(body)), cases),
+    )
+    |> rewrap
+  | Induction(scrut, cases) =>
+    Induction(
+      go_exp(~level=Precedence.rule_sep, scrut),
+      List.map(~f=((pat, body)) => (go_pat(pat), go(body)), cases),
+    )
+    |> rewrap
   };
 }
 
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="5e176c44bb377532558362144ac0ba7bbb4cefe0" -->

```diff
@@ -1258,13 +1272,15 @@ and parenthesize_any =
         p,
       ),
     )
-  /* Parenthesization for Drv, Mod, Sig, MPat, and Any is not yet defined.
-     Pretty-printing produces the term as-is; this is sound (never adds
-     invalid parens) but may omit disambiguating parens in nested contexts. */
+  /* Parenthesization for Drv, Mod, Sig, MPat, PRul, and Any is not yet
+     defined. Pretty-printing produces the term as-is; this is sound (never
+     adds invalid parens) but may omit disambiguating parens in nested
+     contexts. */
   | Drv(_) => any
   | Mod(_) => any
   | Sig(_) => any
   | MPat(_) => any
+  | PRul(_) => any
   | Any(_) => any
   };
 
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code> · Pretty-printing a split and its PRul child.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" summary="Pretty-printing a split and its PRul child." baseBlob="5e176c44bb377532558362144ac0ba7bbb4cefe0" -->

```diff
@@ -3473,6 +3489,37 @@ and proof_to_pretty = (~settings: Settings.t, p: Proof.t): pretty => {
   let mk_form = (~sort=Sort.Proof, fam, id, children) =>
     mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
   let id = p |> Proof.rep_id;
+  /* The PRul child is `<scrut> | p => body | ...`. */
+  let split = (~family: Form.family, scrut, cases) => {
+    let+ s = exp_to_pretty(~settings, scrut)
+    and+ rendered_cases: list((Segment.t, Segment.t)) =
+      cases
+      |> List.map(~f=((pat, body)) =>
+           (pat_to_pretty(~settings, pat), go(body))
+         )
+      |> all;
+    /* ids = [split tile, rule tiles...]: MakeTerm absorbs the rule tiles'
+       ids into the split's term, as with Match. */
+    let rule_ids =
+      (
+        switch (IdTagged.ids(p)) {
+        | [_, ...rest] => rest
+        | [] => []
+        }
+      )
+      |> PadIds.pad_ids(
+           ~forbidden=[id],
+           ~base=id,
+           List.length(rendered_cases),
+         );
+    let cases_seg: Segment.t =
+      List.map2_exn(
+        rule_ids, rendered_cases, ~f=(rule_id, (pat_seg, body_seg)) =>
+        [mk_form(~sort=Sort.PRul, Rule, rule_id, [pat_seg])] @ body_seg
+      )
+      |> List.concat;
+    wrap(p, [mk_form(family, id, [s @ cases_seg])]);
+  };
   switch (p.term) {
   | EmptyHole =>
     switch (hole_lexeme(p.annotation)) {
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="5e176c44bb377532558362144ac0ba7bbb4cefe0" -->

```diff
@@ -3581,6 +3628,8 @@ and proof_to_pretty = (~settings: Settings.t, p: Proof.t): pretty => {
     | None => wrap(p, [mk_form(ProofFocus, id, [sel, b])])
     | Some(at) => wrap(p, [mk_form(ProofFocusAt, id, [sel, at, b])])
     };
+  | Cases(scrut, cases) => split(~family=ProofCases, scrut, cases)
+  | Induction(scrut, cases) => split(~family=ProofInduction, scrut, cases)
   };
 }
 and any_to_pretty = (~settings: Settings.t, any: Any.t): pretty => {
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="5e176c44bb377532558362144ac0ba7bbb4cefe0" -->

```diff
@@ -3595,6 +3644,7 @@ and any_to_pretty = (~settings: Settings.t, any: Any.t): pretty => {
   | MPat(mp) => mpat_to_pretty(~settings, mp)
   | Rul(r) => rul_to_pretty(~settings, r)
   | Proof(p) => proof_to_pretty(~settings, p)
+  | PRul(_)
   | Any(_) =>
     let id = any |> Any.rep_id;
     p_just([
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" baseBlob="b04039dda4b8c40f03955509217fdf220af7198e" -->

```diff
@@ -724,7 +724,8 @@ and build_tile_doc = (s: settings, t: Tile.t, rest: list(Piece.t)): doc => {
         let acc =
           switch (sort) {
           | Proof => cats([Group(acc), block_doc(child, idx)])
-          | Rul =>
+          | Rul
+          | PRul =>
             cats([Group(acc), Space, rules_doc(child), Break, shard(idx)])
           | Drv(_)
           | Any
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" baseBlob="b04039dda4b8c40f03955509217fdf220af7198e" -->

```diff
@@ -1022,8 +1023,8 @@ and build_tile_doc = (s: settings, t: Tile.t, rest: list(Piece.t)): doc => {
     | _ => fallback()
     }
 
-  /* Other operand forms ending in "end": case, from/do, axiom,
-     rewrite */
+  /* Other operand forms ending in "end": case, induction, from/do,
+     axiom, rewrite */
   | _ when Tile.ends_with_end(t) => tile_with_rest(keywords_doc())
 
   /* Rule |/=> (case rule tiles with children) */
```

</details>

<details>
<summary><code>src/haz3lcore/tiles/Segment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/tiles/Segment.re" baseBlob="7d6237d4bf23f4c660ac970d68d2ec0135679dc9" -->

```diff
@@ -183,6 +183,7 @@ let rec remold = (~shape=Nib.Shape.concave(), seg: t, s: Sort.t) =>
   | Pat => remold_pat(shape, seg)
   | Exp => remold_exp(shape, seg)
   | Rul => remold_rul(shape, seg)
+  | PRul => remold_prul(shape, seg)
   | TPat => remold_tpat(shape, seg)
   | Mod => remold_mod(shape, seg)
   | Sig => remold_sig(shape, seg)
```

</details>

<details>
<summary><code>src/haz3lcore/tiles/Segment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/tiles/Segment.re" baseBlob="7d6237d4bf23f4c660ac970d68d2ec0135679dc9" -->

```diff
@@ -858,6 +905,11 @@ and remold_proof_uni = (shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) =>
           let (remolded_proof, shape, rest) =
             remold_proof_uni(shape, rest, parent_sorts);
           ([Piece.Tile(t), ...remolded_exp] @ remolded_proof, shape, rest);
+        | (_, {shape, sort: PRul}) => (
+            [Tile(t), ...remold_prul(shape, tl)],
+            shape,
+            [],
+          )
         | _ =>
           let (remolded, shape, rest) =
             remold_proof_uni(snd(Tile.shapes(t)), tl, parent_sorts);
```

</details>

<details>
<summary><code>src/haz3lcore/tiles/Segment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/tiles/Segment.re" baseBlob="7d6237d4bf23f4c660ac970d68d2ec0135679dc9" -->

```diff
@@ -894,6 +946,7 @@ and remold_proof = (shape, seg: t): t =>
           let (remolded, shape, rest) =
             remold_exp_uni(shape, tl, [Sort.Proof]);
           [Piece.Tile(t), ...remolded] @ remold_proof(shape, rest);
+        | (_, {shape, sort: PRul}) => [Tile(t), ...remold_prul(shape, tl)]
         | _ => [Tile(t), ...remold_proof(snd(Tile.shapes(t)), tl)]
         }
       }
```

</details>

<details>
<summary><code>src/language/grammar/FormId.re</code></summary>

<!-- changetour:hunk file="src/language/grammar/FormId.re" baseBlob="8dd559b13d4369546cb221788258ca604c45e358" -->

```diff
@@ -153,6 +153,8 @@ type family =
   | ProofAxiomRev
   | ProofAxiomRevWith
   | ProofEval
+  | ProofCases
+  | ProofInduction
   | ProofHave
   | ProofHaveNamed
   | ProofAssumeNamed
```

</details>

<details>
<summary><code>src/language/grammar/FormId.re</code></summary>

<!-- changetour:hunk file="src/language/grammar/FormId.re" baseBlob="8dd559b13d4369546cb221788258ca604c45e358" -->

```diff
@@ -283,6 +285,8 @@ let label_of_family: family => Label.t =
   | ProofAxiomRev => ["rewriteleft", "end"]
   | ProofAxiomRevWith => ["rewriteleft", "with", "=", "end"]
   | ProofEval => ["step"]
+  | ProofCases => ["cases", "end"]
+  | ProofInduction => ["induction", "end"]
   | ProofHave => ["have", "proof", "=>"]
   | ProofHaveNamed => ["have", "=", "proof", "=>"]
   | ProofAssumeNamed => ["assume", "=", "=>"]
```

</details>

<details>
<summary><code>src/language/proof/Obligation.re</code></summary>

<!-- changetour:hunk file="src/language/proof/Obligation.re" baseBlob="dcd19bc30f35d5b33540ff2e9559d15b0553479c" -->

```diff
@@ -3,17 +3,17 @@ open Util;
 /* The sequent-shaped proof obligations incurred by proof steps.
  *
  * An obligation is a sequent: a local context (the bindings visible at the
- * obligation site — obligations raised under a `forall` mention its
- * binders) plus a boolean goal. Obligations are *computed* by
+ * obligation site — obligations raised inside induction cases mention
+ * case-local binders) plus a boolean goal. Obligations are *computed* by
  * the checker on every pass and recorded in the ProofMap entry of the step
  * that incurred them; they are never stored in program text.
  *
  * `discharge` records what discharged the obligation, if anything. */
 
 [@deriving (show({with_path: false}), sexp, yojson)]
 type discharge =
-  /* Discharged by syntactic lookup of an in-scope fact (a hypothesis),
-   * identified by the fact's id. */
+  /* Discharged by syntactic lookup of an in-scope fact (case_eq,
+   * hypothesis), identified by the fact's id. */
   | Remote(Id.t)
   /* The goal was closed and evaluated to `true`, so the stepper can
    * replay it. */
```

</details>

<details>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="47f264865098dc2088c674af354d945123328958" -->

```diff
@@ -1215,7 +1293,7 @@ and check_have = (~step, ~statics, ~ctx, ~id, incoming, e, name, sub, body) => {
  * denoting true entails G at the ambient x.
  *
  * Capture: inside the body, every fact whose statement mentions x
- * (assume-hypotheses) is about the
+ * (assume-hypotheses, case_eq, IHs) is about the
  * old x, so those entries are removed from the body's scope. One filter
  * over the theorem namespace covers both `Discharge.lookup` and rule
  * lookup (`ProofCtx.of_theorem_ctx`); `is_captured` would cover only rule
```

</details>

<details>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="47f264865098dc2088c674af354d945123328958" -->

```diff
@@ -1292,7 +1370,7 @@ and check_generalize = (~step, ~statics, ~ctx, ~id, incoming, e, body) => {
  * The fact stays in scope and citable (by lookup and, through the
  * boolean reading, as a rewrite rule). That is what makes the ex falso
  * idiom work: revert the contradictory fact, rewrite it with other facts
- * until the antecedent evaluates to `false`, and
+ * (e.g. a `case_eq`) until the antecedent evaluates to `false`, and
  * `false ==> G` evaluates to `true`.
  *
  * With `with x = v`, the antecedent is the fact instantiated at `v`.
```

</details>

<details>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="47f264865098dc2088c674af354d945123328958" -->

```diff
@@ -1365,8 +1443,8 @@ and check_revert =
 }
 
 /* `alias <name> = <fact> => <body>` names a fact after the fact.
- * Facts with the same name shadow, so a nested `assume h` hides the
- * enclosing one's `h`; this resolves `<fact>` as `revert`
+ * Auto-installed facts have fixed names and shadow, so a nested split
+ * hides the enclosing one's `case_eq`; this resolves `<fact>` as `revert`
  * does and installs the same proposition again under `<name>` for the
  * body's scope.
  *
```

</details>

<details>
<summary><code>src/language/proof/ProofCtx.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCtx.re" baseBlob="7f510a671742992089e94068753cf24741defb23" -->

```diff
@@ -7,8 +7,8 @@ type entry = {
   exp: Exp.t,
   is_captured: bool,
   /* Hidden by a nearer entry of the same name. Hypothesis names are fixed
-     and shadow, so a scope can hold several facts named `h` and only the
-     innermost is reachable by that name. A shadowed entry is kept so
+     and shadow, so a scope can hold several `case_eq`s or `ih_t`s and only
+     the innermost is reachable by that name. A shadowed entry is kept so
      the UI can show the fact, which is still in scope and still true,
      while saying that its name does not reach it. */
   is_shadowed: bool,
```

</details>

<details>
<summary><code>src/language/proof/SemanticCtx.re</code></summary>

<!-- changetour:hunk file="src/language/proof/SemanticCtx.re" baseBlob="24069a0210801e1a94f024fe731ab61cb14c639b" -->

```diff
@@ -188,8 +188,8 @@ let unevaluated_in = (t: t, e: Exp.t): option(Var.t) =>
    statics are concerned) and not in `env` (it is not a value, so
    substitution and evaluation never see it).
 
-   The name is used as given, never freshened: an inner `h` shadows
-   the outer one rather than becoming `h'`. Citation
+   The name is used as given, never freshened: an inner `case_eq`
+   shadows the outer one rather than becoming `case_eq'`. Citation
    resolves innermost-first because `Ctx.extend` prepends and
    `Ctx.lookup_theorem` takes the first match. To keep a shadowed fact
    citable, name it at introduction (`assume h = e`, `have h = e`)
```

</details>

<details>
<summary><code>src/language/statics/Ctx.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Ctx.re" baseBlob="204e955d05b7a9ff2d1628a7d42481dc4870c411" -->

```diff
@@ -34,8 +34,8 @@ type node_or_list =
   | List(list(Virtual_dom.Vdom.Node.t));
 
 /* The theorem namespace. A theorem entry names a judgment, not a value:
-   theorems, axioms, and the hypotheses that `assume`/`have`
-   install. Like the type namespace (`TVarEntry`), it is
+   theorems, axioms, and the hypotheses that `assume`/`case_eq`/
+   `ih_<var>`/`have` install. Like the type namespace (`TVarEntry`), it is
    separate from variables: a theorem and a variable of the same name
    don't shadow each other. */
 [@deriving (show({with_path: false}), sexp, yojson)]
```

</details>

<details>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="de5be2f04510b36dbd0ca9aa9135f98e2401ae4e" -->

```diff
@@ -48,6 +48,7 @@ let rec any_to_info_map =
     let m = drv_to_info_map(drv, m, ~ctx, ~ancestors, ~sort=Jdmt);
     (CoCtx.empty, Drv(drv), m);
   | Rul(r) => rul_to_info_map(~ctx, ~ancestors, ~probe_ids, r, m)
+  | PRul(r) => prul_to_info_map(~ctx, ~ancestors, r, m)
   | Mod(m_term) => mod_to_info_map(~ctx, ~ancestors, ~probe_ids, m_term, m)
   | Sig(s_term) => sig_to_info_map(~ctx, ~ancestors, ~probe_ids, s_term, m)
   | MPat(mp_term) =>
```

</details>

<details>
<summary><code>src/language/statics/Statics.re</code> · Statics fallback for a PRul outside a split: walk it as a MultiHole.</summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" summary="Statics fallback for a PRul outside a split: walk it as a MultiHole." baseBlob="de5be2f04510b36dbd0ca9aa9135f98e2401ae4e" -->

```diff
@@ -4341,6 +4342,32 @@ and rul_to_info_map =
     (CoCtx.union(co_ctxs), Rul(r), m);
   | Invalid(_) => (CoCtx.empty, Rul(r), m)
   }
+and prul_to_info_map =
+    (~ctx, ~ancestors, r: PRul.t, m: Map.t): (CoCtx.t, Any.t, Map.t) =>
+  /* Fallback handler for proof-rule tiles not absorbed into an induction;
+     treat the contents as a multihole for purposes of info collection. */
+  switch (r.term) {
+  | ProofRules(scrut, cases) =>
+    let tms =
+      cases
+      |> List.map(~f=((p, body)) =>
+           [Grammar.Pat(p), Grammar.Proof(body)]
+         )
+      |> List.concat;
+    any_to_info_map(
+      ~ctx,
+      ~ancestors,
+      Exp({
+        term: MultiHole([Exp(scrut), ...tms]),
+        annotation: r.annotation,
+      }),
+      m,
+    );
+  | MultiHole(tms) =>
+    let (co_ctxs, _, m) = multi(~ctx, ~ancestors, m, tms);
+    (CoCtx.union(co_ctxs), PRul(r), m);
+  | Invalid(_) => (CoCtx.empty, PRul(r), m)
+  }
 and mod_to_info_map =
     (
       ~ctx,
```

</details>

<details>
<summary><code>src/language/term/Abbreviate.re</code></summary>

<!-- changetour:hunk file="src/language/term/Abbreviate.re" baseBlob="93d3853ecc10770d27da3c0d9554b7f476fe8ac6" -->

```diff
@@ -1772,6 +1772,7 @@ and abbreviate_any = (any: Any.t): Any.t =>
   | TPat(tp) => TPat(abbreviate_tpat(tp))
   | Rul(_) => any
   | Drv(_) => any
+  | PRul(_) => any
   | Mod(m) => Mod(abbreviate_mod_item(m))
   | Sig(s) => Sig(abbreviate_sig_item(s))
   | MPat(mp) => MPat(abbreviate_mpat(mp))
```

</details>

<details>
<summary><code>src/language/term/Any.re</code></summary>

<!-- changetour:hunk file="src/language/term/Any.re" baseBlob="93292c082510cfbbe47d00b1906f7ac9b9308525" -->

```diff
@@ -52,6 +52,7 @@ let rec ids: TermBase.any_t => list(Id.t) =
   | TPat(tm) => IdTagged.ids(tm)
   | Rul(tm) => Rul.ids(~any_ids=ids, tm)
   | Drv(tm) => Drv.Any.ids(tm)
+  | PRul(tm) => PRul.ids(~any_ids=ids, tm)
   | Mod(tm) => IdTagged.ids(tm)
   | Sig(tm) => IdTagged.ids(tm)
   | MPat(tm) => IdTagged.ids(tm)
```

</details>

<details>
<summary><code>src/language/term/Any.re</code></summary>

<!-- changetour:hunk file="src/language/term/Any.re" baseBlob="93292c082510cfbbe47d00b1906f7ac9b9308525" -->

```diff
@@ -77,6 +78,7 @@ let rep_id =
   | TPat(tm) => TPat.rep_id(tm)
   | Rul(tm) => Rul.rep_id(~any_ids=ids, tm)
   | Drv(tm) => Drv.Any.rep_id(tm)
+  | PRul(tm) => PRul.rep_id(~any_ids=ids, tm)
   | Mod(tm) => IdTagged.rep_id(tm)
   | Sig(tm) => IdTagged.rep_id(tm)
   | MPat(tm) => IdTagged.rep_id(tm)
```

</details>

<details>
<summary><code>src/language/term/Cls.re</code></summary>

<!-- changetour:hunk file="src/language/term/Cls.re" baseBlob="3c12eab87a3d5294af0525927c79c47f9697f16a" -->

```diff
@@ -6,6 +6,7 @@ type t =
   | Typ(Typ.cls)
   | TPat(TPat.cls)
   | Rul(Rul.cls)
+  | PRul(PRul.cls)
   | Secondary(Secondary.cls)
   | Mod(Mod.cls)
   | Sig(Sig.cls)
```

</details>

<details>
<summary><code>src/language/term/Cls.re</code></summary>

<!-- changetour:hunk file="src/language/term/Cls.re" baseBlob="3c12eab87a3d5294af0525927c79c47f9697f16a" -->

```diff
@@ -20,6 +21,7 @@ let show = (cls: t) =>
   | Typ(cls) => Typ.show_cls(cls)
   | TPat(cls) => TPat.show_cls(cls)
   | Rul(cls) => Rul.show_cls(cls)
+  | PRul(cls) => PRul.show_cls(cls)
   | Secondary(cls) => Secondary.show_cls(cls)
   | Mod(cls) => Mod.show_cls(cls)
   | Sig(cls) => Sig.show_cls(cls)
```

</details>

<details>
<summary><code>src/language/term/Equality.re</code> · Equality for PRul terms.</summary>

<!-- changetour:hunk file="src/language/term/Equality.re" summary="Equality for PRul terms." baseBlob="14a5c4e3271160817756e1069991599b298ee27d" -->

```diff
@@ -865,6 +865,34 @@ let equality =
     | (MultiHole(_), _) => false
     };
   }
+  and prul =
+      (alphas_exp: Alphas.t, alphas_typ: Alphas.t, r1: PRul.t, r2: PRul.t)
+      : bool => {
+    let pat' = pat(alphas_exp, alphas_typ);
+    let exp' = exp(alphas_exp, alphas_typ);
+    let proof' = proof(alphas_exp, alphas_typ);
+    switch (r1 |> Annotated.term_of, r2 |> Annotated.term_of) {
+    | (ProofRules(e1, rls1), ProofRules(e2, rls2))
+        when List.length(rls1) == List.length(rls2) =>
+      exp'(e1, e2)
+      && List.for_all2_exn(rls1, rls2, ~f=((p1, b1), (p2, b2)) =>
+           Option.is_some(pat'(p1, p2)) && proof'(b1, b2)
+         )
+    | (ProofRules(_, _), _) => false
+
+    | (MultiHole(_) | Invalid(_), MultiHole(_) | Invalid(_))
+        when ignore_unknown_provenance =>
+      true
+    | (Invalid(s1), Invalid(s2)) => s1 == s2
+    | (Invalid(_), _) => false
+    | (MultiHole(xs1), MultiHole(xs2))
+        when
+          List.length(xs1) == List.length(xs2)
+          && List.equal((_, _) => true, xs1, xs2) =>
+      true
+    | (MultiHole(_), _) => false
+    };
+  }
   and filter =
       (
         alphas_exp: Alphas.t,
```

</details>

<details>
<summary><code>src/language/term/Equality.re</code></summary>

<!-- changetour:hunk file="src/language/term/Equality.re" baseBlob="14a5c4e3271160817756e1069991599b298ee27d" -->

```diff
@@ -905,6 +933,8 @@ let equality =
     | (MPat(_), _) => false
     | (Proof(p1), Proof(p2)) => proof(alphas_exp, alphas_typ, p1, p2)
     | (Proof(_), _) => false
+    | (PRul(r1), PRul(r2)) => prul(alphas_exp, alphas_typ, r1, r2)
+    | (PRul(_), _) => false
     | (Any (), Any ()) => true
     | (Any (), _) => false
     | (Drv(d1), Drv(d2)) => d1 == d2
```

</details>

<details>
<summary><code>src/language/term/Equality.re</code></summary>

<!-- changetour:hunk file="src/language/term/Equality.re" baseBlob="14a5c4e3271160817756e1069991599b298ee27d" -->

```diff
@@ -978,6 +1008,12 @@ let equality =
         && exp'(s1, s2)
         && proof'(b1, b2)
       | (Focus(_), _) => false
+      | (Cases(e1, cs1), Cases(e2, cs2)) =>
+        exp'(e1, e2) && cases'(cs1, cs2)
+      | (Cases(_, _), _) => false
+      | (Induction(e1, cs1), Induction(e2, cs2)) =>
+        exp'(e1, e2) && cases'(cs1, cs2)
+      | (Induction(_, _), _) => false
       | (Forall(x1, b1), Forall(x2, b2)) =>
         Option.is_some(pat'(x1, x2)) && proof'(b1, b2)
       | (Forall(_, _), _) => false
```

</details>

<details>
<summary><code>src/language/term/Equality.re</code></summary>

<!-- changetour:hunk file="src/language/term/Equality.re" baseBlob="14a5c4e3271160817756e1069991599b298ee27d" -->

```diff
@@ -996,7 +1032,12 @@ let equality =
       | (Have(e1, a1, s1, b1), Have(e2, a2, s2, b2)) =>
         exp'(e1, e2) && name'(a1, a2) && proof'(s1, s2) && proof'(b1, b2)
       | (Have(_, _, _, _), _) => false
-      };
+      }
+    and cases' = (cs1, cs2) =>
+      List.length(cs1) == List.length(cs2)
+      && List.for_all2_exn(cs1, cs2, ~f=((pa, ba), (pb, bb)) =>
+           Option.is_some(pat'(pa, pb)) && proof'(ba, bb)
+         );
     proof'(p1, p2);
   };
 
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="0f3ea6b54aa6efc9e949ba4f1337576ff1fe8f40" -->

```diff
@@ -24,6 +24,7 @@ type any_t('a) =
   | Sig(sig_t('a))
   | MPat(mpat_t('a))
   | Proof(proof_t('a))
+  | PRul(prul_t('a))
   | Any(unit)
 and exp_term('a) =
   | Invalid(string)
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="0f3ea6b54aa6efc9e949ba4f1337576ff1fe8f40" -->

```diff
@@ -200,7 +217,8 @@ and proof_term('a) =
    * about a variable rebound since it was stated `CitesCaptured`. */
   | Alias(pat_t('a), exp_t('a), proof_t('a))
   /* `generalize x => <proof>`: re-quantify the in-scope variable `x`, so
-   * the sub-proof's goal is `forall x -> G`. */
+   * the sub-proof's goal is `forall x -> G`. Used before `induction` to get
+   * quantified induction hypotheses. */
   | Generalize(exp_t('a), proof_t('a))
   /* `revert <exp> => <proof>`: move an in-scope fact back into the goal,
    * the converse of `assume`. With goal `G` and in-scope fact `F`, the
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="0f3ea6b54aa6efc9e949ba4f1337576ff1fe8f40" -->

```diff
@@ -388,6 +406,7 @@ and map_any_annotation: 'a 'b. ('a => 'b, any_t('a)) => any_t('b) =
     | Sig(s) => Sig(map_sig_annotation(f, s))
     | MPat(mp) => MPat(map_mpat_annotation(f, mp))
     | Proof(p) => Proof(map_proof_annotation(f, p))
+    | PRul(r) => PRul(map_prul_annotation(f, r))
     | Any(_) => Any()
     };
   }
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="0f3ea6b54aa6efc9e949ba4f1337576ff1fe8f40" -->

```diff
@@ -428,6 +447,16 @@ and map_proof_annotation: 'a 'b. ('a => 'b, proof_t('a)) => proof_t('b) =
             selector: exp(selector),
             body: proof(body),
           })
+        | Cases(e, cases) =>
+          Cases(
+            exp(e),
+            List.map(~f=((p, body)) => (pat(p), proof(body)), cases),
+          )
+        | Induction(e, cases) =>
+          Induction(
+            exp(e),
+            List.map(~f=((p, body)) => (pat(p), proof(body)), cases),
+          )
         | Forall(x, body) => Forall(pat(x), proof(body))
         | Assume(e, name, body) => Assume(exp(e), pat(name), proof(body))
         | Alias(x, e, body) => Alias(pat(x), exp(e), proof(body))
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code> · Annotation mapping for PRul.</summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" summary="Annotation mapping for PRul." baseBlob="0f3ea6b54aa6efc9e949ba4f1337576ff1fe8f40" -->

```diff
@@ -559,6 +588,30 @@ and map_rul_annotation: 'a 'b. ('a => 'b, rul_t('a)) => rul_t('b) =
       annotation: new_annotation,
     };
   }
+and map_prul_annotation: 'a 'b. ('a => 'b, prul_t('a)) => prul_t('b) =
+  (f, e) => {
+    let (term, annotation) = (e.term, e.annotation);
+    let new_annotation = f(annotation);
+    {
+      term:
+        switch (term) {
+        | Invalid(s) => Invalid(s)
+        | MultiHole(l) =>
+          MultiHole(List.map(~f=x => map_any_annotation(f, x), l))
+        | ProofRules(e, l) =>
+          ProofRules(
+            map_exp_annotation(f, e),
+            List.map(
+              ~f=
+                ((p, pr)) =>
+                  (map_pat_annotation(f, p), map_proof_annotation(f, pr)),
+              l,
+            ),
+          )
+        },
+      annotation: new_annotation,
+    };
+  }
 and map_mod_annotation: 'a 'b. ('a => 'b, mod_t('a)) => mod_t('b) =
   (f, e) => {
     let (term, annotation) = (e.term, e.annotation);
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="0f3ea6b54aa6efc9e949ba4f1337576ff1fe8f40" -->

```diff
@@ -1123,6 +1176,21 @@ module Factory = (DefaultAnnotation: DefaultAnnotation) => {
     };
   };
 
+  module PRul = {
+    let prul_invalid = (~ann=?, s): prul_t(DefaultAnnotation.t) => {
+      term: Invalid(s),
+      annotation: default_annotation(ann),
+    };
+    let prul_hole = (~ann=?, l): prul_t(DefaultAnnotation.t) => {
+      term: MultiHole(l),
+      annotation: default_annotation(ann),
+    };
+    let prul_proof_rules = (~ann=?, e, l): prul_t(DefaultAnnotation.t) => {
+      term: ProofRules(e, l),
+      annotation: default_annotation(ann),
+    };
+  };
+
   module Mod = {
     let invalid = (~ann=?, s): mod_t(DefaultAnnotation.t) => {
       term: Invalid(s),
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="0f3ea6b54aa6efc9e949ba4f1337576ff1fe8f40" -->

```diff
@@ -1255,6 +1323,14 @@ module Factory = (DefaultAnnotation: DefaultAnnotation) => {
         }),
       annotation: default_annotation(ann),
     };
+    let cases = (~ann=?, e, cases): proof_t(DefaultAnnotation.t) => {
+      term: Cases(e, cases),
+      annotation: default_annotation(ann),
+    };
+    let induction = (~ann=?, e, cases): proof_t(DefaultAnnotation.t) => {
+      term: Induction(e, cases),
+      annotation: default_annotation(ann),
+    };
     let forall = (~ann=?, x, body): proof_t(DefaultAnnotation.t) => {
       term: Forall(x, body),
       annotation: default_annotation(ann),
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="d720db0a3bae5300ac60be36158e18cf7dfe2352" -->

```diff
@@ -7,6 +7,8 @@ type cls =
   | AxiomStep
   | EvalStep
   | Focus
+  | Cases
+  | Induction
   | Forall
   | Assume
   | Generalize
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="d720db0a3bae5300ac60be36158e18cf7dfe2352" -->

```diff
@@ -36,6 +38,8 @@ let rec cls_of_term: Grammar.proof_term('a) => cls =
   /* As `Exp.cls_of_term` does, report the form inside the parens. */
   | Parens(p) => cls_of_term(p.term)
   | AxiomStep(_) => AxiomStep
+  | Cases(_, _) => Cases
+  | Induction(_, _) => Induction
   | Forall(_, _) => Forall
   | Assume(_, _, _) => Assume
   | Generalize(_, _) => Generalize
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="d720db0a3bae5300ac60be36158e18cf7dfe2352" -->

```diff
@@ -53,6 +57,8 @@ let show_cls: cls => string =
   | EmptyHole => "? (unfinished proof)"
   | Seq => "; (one step, then the next)"
   | AxiomStep => "rewrite"
+  | Cases => "cases"
+  | Induction => "induction"
   | Forall => "forall"
   | Assume => "assume"
   | Generalize => "generalize"
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="d720db0a3bae5300ac60be36158e18cf7dfe2352" -->

```diff
@@ -91,6 +97,8 @@ let children = (p: t): list(t) =>
   | Alias(_, _, body)
   | Revert(_, _, body) => [body]
   | Have(_, _, sub, body) => [sub, body]
+  | Cases(_, cases)
+  | Induction(_, cases) => List.map(~f=snd, cases)
   };
 
 /* Is any step of this proof a hole? Holes in a step's arguments don't
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="d720db0a3bae5300ac60be36158e18cf7dfe2352" -->

```diff
@@ -105,6 +113,8 @@ let rec has_hole = (p: t): bool =>
   | AxiomStep(_)
   | EvalStep
   | Focus(_)
+  | Cases(_)
+  | Induction(_)
   | Forall(_)
   | Assume(_)
   | Generalize(_)
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="d720db0a3bae5300ac60be36158e18cf7dfe2352" -->

```diff
@@ -115,8 +125,9 @@ let rec has_hole = (p: t): bool =>
 
 /* Do the step's own arguments contain a hole? Unlike `has_hole`, this
  * skips nested sub-proofs: the stepper shows a hole in a case body as its
- * own "…" row, but a hole in an argument (a forall binder, a focus's
- * selector, a fact's name) has no other indicator. */
+ * own "…" row, but a hole in an argument (an induction pattern or
+ * scrutinee, a forall binder, a focus's selector, a fact's name) has no
+ * other indicator. */
 let rec args_have_hole = (p: t): bool => {
   module M = {
     exception Found_hole;
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="d720db0a3bae5300ac60be36158e18cf7dfe2352" -->

```diff
@@ -173,6 +184,10 @@ let rec args_have_hole = (p: t): bool => {
     exp(equality) || inst(instantiation)
   | EvalStep => false
   | Focus({selector, _}) => exp(selector)
+  | Cases(scrut, cases) =>
+    exp(scrut) || List.exists(~f=((case_pat, _)) => pat(case_pat), cases)
+  | Induction(scrut, cases) =>
+    exp(scrut) || List.exists(~f=((case_pat, _)) => pat(case_pat), cases)
   | Forall(x, _) => pat(x)
   | Assume(e, x, _) => exp(e) || pat(x)
   | Alias(x, e, _) => pat(x) || exp(e)
```

</details>

<details>
<summary><code>src/language/term/Sort.re</code></summary>

<!-- changetour:hunk file="src/language/term/Sort.re" baseBlob="8624b8e1ac6e8c075f56562a51e9fdbabe2a7784" -->

```diff
@@ -10,7 +10,8 @@ type t =
   | Mod
   | Sig
   | MPat
-  | Proof;
+  | Proof
+  | PRul;
 
 let to_string =
   fun
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="e4b9ac7aee9cde4e162d9d3623380db5ef649b3e" -->

```diff
@@ -80,6 +80,10 @@ type proof_t = Grammar.proof_t(IdTagged.IdTag.t);
 [@deriving (show({with_path: false}), sexp, yojson)]
 type proof_term = Grammar.proof_term(IdTagged.IdTag.t);
 [@deriving (show({with_path: false}), sexp, yojson)]
+type prul_t = Grammar.prul_t(IdTagged.IdTag.t);
+[@deriving (show({with_path: false}), sexp, yojson)]
+type prul_term = Grammar.prul_term(IdTagged.IdTag.t);
+[@deriving (show({with_path: false}), sexp, yojson)]
 type stepper_filter_kind_t = Grammar.stepper_filter_kind_t(IdTagged.IdTag.t);
 [@deriving (show({with_path: false}), sexp, yojson)]
 type type_hole = Grammar.type_hole(IdTagged.IdTag.t);
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="e4b9ac7aee9cde4e162d9d3623380db5ef649b3e" -->

```diff
@@ -273,6 +277,19 @@ module rec Any: {
             x,
           ),
         )
+      | PRul(x) =>
+        PRul(
+          PRul.map_term(
+            ~f_exp,
+            ~f_pat,
+            ~f_typ,
+            ~f_tpat,
+            ~f_rul,
+            ~f_any,
+            ~f_proof,
+            x,
+          ),
+        )
       | Any () => Any()
       };
     x |> f_any(rec_call);
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code> · TermBase's PRul module and its map_term.</summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" summary="TermBase's PRul module and its map_term." baseBlob="e4b9ac7aee9cde4e162d9d3623380db5ef649b3e" -->

```diff
@@ -977,6 +994,76 @@ and Rul: {
     x |> f_rul(rec_call);
   };
 }
+and PRul: {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type term = prul_term;
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = prul_t;
+
+  let map_term:
+    (
+      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
+      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
+      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
+      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
+      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
+      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
+      ~f_proof: (Proof.t => Proof.t, Proof.t) => Proof.t=?,
+      t
+    ) =>
+    t;
+} = {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type term = prul_term;
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = prul_t;
+
+  let map_term =
+      (
+        ~f_exp=continue,
+        ~f_pat=continue,
+        ~f_typ=continue,
+        ~f_tpat=continue,
+        ~f_rul=continue,
+        ~f_any=continue,
+        ~f_proof=continue,
+        x,
+      ) => {
+    let exp_map_term =
+      Exp.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_rul, ~f_any, ~f_proof);
+    let pat_map_term =
+      Pat.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_rul, ~f_any, ~f_proof);
+    let any_map_term =
+      Any.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_rul, ~f_any, ~f_proof);
+    let proof_map_term =
+      Proof.map_term(
+        ~f_exp,
+        ~f_pat,
+        ~f_typ,
+        ~f_tpat,
+        ~f_rul,
+        ~f_any,
+        ~f_proof,
+      );
+    let rec_call = ({term, _} as pr: t) => {
+      ...pr,
+      term:
+        switch (term) {
+        | Invalid(_) => term
+        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
+        | ProofRules(e, rls) =>
+          ProofRules(
+            exp_map_term(e),
+            List.map(
+              ~f=((p, body)) => (pat_map_term(p), proof_map_term(body)),
+              rls,
+            ),
+          )
+        },
+    };
+    rec_call(x);
+  };
+}
 and Mod: {
   [@deriving (show({with_path: false}), sexp, yojson)]
   type term = mod_term;
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="e4b9ac7aee9cde4e162d9d3623380db5ef649b3e" -->

```diff
@@ -1379,6 +1466,22 @@ and Proof: {
             selector: exp_map_term(selector),
             body: proof_map_term(body),
           })
+        | Cases(e, cases) =>
+          Cases(
+            exp_map_term(e),
+            List.map(
+              ~f=((pt, body)) => (pat_map_term(pt), proof_map_term(body)),
+              cases,
+            ),
+          )
+        | Induction(e, cases) =>
+          Induction(
+            exp_map_term(e),
+            List.map(
+              ~f=((pt, body)) => (pat_map_term(pt), proof_map_term(body)),
+              cases,
+            ),
+          )
         | Forall(x, body) => Forall(pat_map_term(x), proof_map_term(body))
         | Assume(e, name, body) =>
           Assume(exp_map_term(e), pat_map_term(name), proof_map_term(body))
```

</details>

<details>
<summary><code>src/menhirParser/AST.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/AST.re" baseBlob="4455d3400414bbd5413c3cebd5129a668069f119" -->

```diff
@@ -209,6 +209,10 @@ and proof =
   | ProofEval
   /* `from <selector> [at <n>] do <proof> end` */
   | ProofFocus(option(int), exp, proof)
+  /* `cases <scrut> | <pat> => <proof> ... end` */
+  | ProofCases(exp, list((pat, proof)))
+  /* `induction <scrut> | <pat> => <proof> ... end` */
+  | ProofInduction(exp, list((pat, proof)))
 
 and mod_item =
   | ModItemLet(pat, exp)
```

</details>

<details>
<summary><code>src/menhirParser/Conversion.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" baseBlob="810cfdb30850c77da2a1eaa647cdc23117337dba" -->

```diff
@@ -625,6 +625,10 @@ and Proof: {
         ~instantiation,
         (),
       );
+    let cases =
+      List.map(~f=((p, body)) =>
+        (Pat.of_menhir_ast(p), of_menhir_ast(body))
+      );
     switch (pf) {
     | EmptyHoleProof => empty_hole()
     | ProofSeq(p1, p2) => seq(of_menhir_ast(p1), of_menhir_ast(p2))
```

</details>

<details>
<summary><code>src/menhirParser/Conversion.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" baseBlob="810cfdb30850c77da2a1eaa647cdc23117337dba" -->

```diff
@@ -671,6 +675,10 @@ and Proof: {
     | ProofEval => eval_step()
     | ProofFocus(ordinal, selector, body) =>
       focus(~ordinal, Exp.of_menhir_ast(selector), of_menhir_ast(body))
+    | ProofCases(scrut, cs) =>
+      IndicatedG.Proof.cases(Exp.of_menhir_ast(scrut), cases(cs))
+    | ProofInduction(scrut, cs) =>
+      induction(Exp.of_menhir_ast(scrut), cases(cs))
     };
   };
 
```

</details>

<details>
<summary><code>src/menhirParser/Conversion.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" baseBlob="810cfdb30850c77da2a1eaa647cdc23117337dba" -->

```diff
@@ -725,6 +733,22 @@ and Proof: {
         Exp.of_core(selector),
         of_core(body),
       )
+    | Cases(scrut, cases) =>
+      ProofCases(
+        Exp.of_core(scrut),
+        List.map(
+          ~f=((p, body)) => (Pat.of_core(p), of_core(body)),
+          cases,
+        ),
+      )
+    | Induction(scrut, cases) =>
+      ProofInduction(
+        Exp.of_core(scrut),
+        List.map(
+          ~f=((p, body)) => (Pat.of_core(p), of_core(body)),
+          cases,
+        ),
+      )
     };
   };
 }
```

</details>

<details>
<summary><code>src/menhirParser/Lexer.mll</code></summary>

<!-- changetour:hunk file="src/menhirParser/Lexer.mll" baseBlob="cfe312ca5c9ec32e0fe08fb93904170b26d861cd" -->

```diff
@@ -27,6 +27,7 @@ let prover_keywords : (string, token) Stdlib.Hashtbl.t =
     [ ("theorem", THEOREM); ("proof", PROOF); ("forall", FORALL);
       ("assume", ASSUME);
       ("generalize", GENERALIZE); ("have", HAVE); ("revert", REVERT);
+      ("cases", CASES); ("induction", INDUCTION);
       ("alias", ALIAS); ("rewrite", REWRITE); ("rewriteleft", REWRITELEFT);
       ("with", WITH);
       ("from", FROM); ("at", AT); ("do", DO) ];
```

</details>

<details>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="a4f7ecac2d97c1c1b5681e83d90dbfc0cb4ba782" -->

```diff
@@ -126,6 +126,8 @@ open AST
 %token GENERALIZE
 %token HAVE
 %token REVERT
+%token INDUCTION
+%token CASES
 %token ALIAS
 %token REWRITE
 %token REWRITELEFT
```

</details>

<details>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="a4f7ecac2d97c1c1b5681e83d90dbfc0cb4ba782" -->

```diff
@@ -262,6 +264,8 @@ name:
     | GENERALIZE { "generalize" }
     | HAVE { "have" }
     | REVERT { "revert" }
+    | CASES { "cases" }
+    | INDUCTION { "induction" }
     | ALIAS { "alias" }
     | REWRITE { "rewrite" }
     | REWRITELEFT { "rewriteleft" }
```

</details>

<details>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="a4f7ecac2d97c1c1b5681e83d90dbfc0cb4ba782" -->

```diff
@@ -467,6 +471,10 @@ funExp:
 forallExp:
     | FORALL; p = funPat; DASH_ARROW; e = exp; { ForallExp (p, e) }
 
+(* Proof case: `| <pat> => <proof>`, the PRul analogue of `rul`. *)
+prul:
+    | TURNSTILE; p = pat; EQUAL_ARROW; pf = proof; { (p, pf) }
+
 proof:
     | QUESTION { EmptyHoleProof }
     | pf1 = proof; SEMI_COLON; pf2 = proof { ProofSeq(pf1, pf2) }
```

</details>

<details>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="a4f7ecac2d97c1c1b5681e83d90dbfc0cb4ba782" -->

```diff
@@ -486,6 +494,8 @@ proof:
     | x = IDENT { if String.equal x "step" then ProofEval else failwith ("Parse error: not a proof step: " ^ x) }
     | FROM; sel = exp; DO; pf = proof; END { ProofFocus(None, sel, pf) }
     | FROM; sel = exp; AT; n = INT; DO; pf = proof; END { ProofFocus(Some(Bigint.to_int_exn n), sel, pf) }
+    | CASES; e = exp; cases = list(prul); END { ProofCases(e, cases) }
+    | INDUCTION; e = exp; cases = list(prul); END { ProofInduction(e, cases) }
 
 
 %inline ifExp:
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" baseBlob="c6b3e85bec7d2e9fc3ff11fdd45a1021de7e0fdd" -->

```diff
@@ -667,7 +667,9 @@ let generalized = (goal: Picker.Goal.t, steps: list(Proof.t)): list(Proof.t) =>
     | Have(_)
     | Generalize(_)
     | Revert(_)
-    | Alias(_) => step
+    | Alias(_)
+    | Cases(_)
+    | Induction(_) => step
     };
   let (_, written) =
     List.fold_left(
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" baseBlob="c6b3e85bec7d2e9fc3ff11fdd45a1021de7e0fdd" -->

```diff
@@ -747,7 +749,9 @@ module Bridge = {
     | Have(_)
     | Generalize(_)
     | Revert(_)
-    | Alias(_) => false
+    | Alias(_)
+    | Cases(_)
+    | Induction(_) => false
     };
 
   /* What writing `steps` at `row`, whose goal is `goal`, writes: the steps
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperPicker.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperPicker.re" baseBlob="ae297f63abdbd79e1d106bdaff044224b086a5b4" -->

```diff
@@ -79,6 +79,8 @@ module Terms = {
     | Invalid(_)
     | MultiHole(_)
     | Seq(_, _)
+    | Cases(_, _)
+    | Induction(_, _)
     | AxiomStep(_)
     | EvalStep
     | Focus(_) => None
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -8,8 +8,9 @@ open Poly;
  *
  * Each step of a `;` chain is a row, showing the goal the step starts
  * from. A chain that ends in a step gets one more row, the step's
- * outgoing goal, where the proof continues. A form's body, a have's two
- * premises and a focus's steps are chains of their own, nested in the form's row. A focus of one step is
+ * outgoing goal, where the proof continues. A form's body, an
+ * induction's cases, a have's two premises and a focus's steps are
+ * chains of their own, nested in the form's row. A focus of one step is
  * drawn as that step, so it nests nothing. */
 
 [@deriving (show({with_path: false}), sexp, yojson)]
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -36,7 +37,7 @@ type t = {
   /* The id in `goal` of the part the step acts on: the occurrence a focus
    * selected, or all of `goal` for a step that rewrites it whole. None
    * for a step that changes the goal's shape or closes it from facts
-   * (forall, assume, ...). */
+   * (forall, induction, ...). */
   acts_on: option(Id.t),
   /* Whether a step can be written at the row, in its write box: in place
    * of a hole, or after the chain's last step where the proof goes on. */
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -116,6 +118,8 @@ let single_step = (focus: Proof.t): option(Proof.t) =>
     | Seq(_)
     | Parens(_)
     | Focus(_)
+    | Cases(_)
+    | Induction(_)
     | Forall(_)
     | Assume(_)
     | Alias(_)
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -126,15 +130,17 @@ let single_step = (focus: Proof.t): option(Proof.t) =>
   | _ => None
   };
 
-/* A form proving a goal of its own (forall, assume, ...) passes
+/* A form proving a goal of its own (forall, assume, a split, ...) passes
  * its goal through until its body closes it, so the proof doesn't go on
  * after it. */
 let passes_goal_through = (step: Proof.t): bool =>
   switch (unparen(step).term) {
   | Forall(_)
   | Assume(_)
   | Revert(_)
-  | Generalize(_) => true
+  | Generalize(_)
+  | Cases(_)
+  | Induction(_) => true
   | EmptyHole
   | Invalid(_)
   | MultiHole(_)
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -199,7 +205,9 @@ let rec chain =
     | Revert(_)
     | Generalize(_)
     | Have(_)
-    | Alias(_) => None
+    | Alias(_)
+    | Cases(_)
+    | Induction(_) => None
     };
   let row = kind => {
     key: (Proof.rep_id(step), Incoming),
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -350,7 +395,8 @@ let side_conditions = (row: t): list(Obligation.t) =>
   | (Step(Premises(_)), _)
   | (Hole | End, _)
   | (Step(_), None) => []
-  | (Step(Leaf | Body(_) | Focus(_)), Some(entry)) => entry.obligations
+  | (Step(Leaf | Body(_) | Cases(_) | Focus(_)), Some(entry)) =>
+    entry.obligations
   };
 
 /* The rows that carry on a step's own goal. `have` and `alias` keep the
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -359,16 +405,17 @@ let continuation = (row: t): option(list(t)) =>
   switch (row.kind) {
   | Step(Premises({body, _})) => Some(body)
   | Step(Body(rows)) when is_alias(row.step) => Some(rows)
-  | Step(Leaf | Body(_) | Focus(_))
+  | Step(Leaf | Body(_) | Cases(_) | Focus(_))
   | Hole
   | End => None
   };
 
 /* Whether the step's arms take its goal over, so that nothing follows it
- * in the chain: a form's body. (`have` and `alias`
+ * in the chain: a split's cases, or a form's body. (`have` and `alias`
  * keep the goal, and a focus hands back the rewritten one.) */
 let hands_off_goal = (row: t): bool =>
   switch (row.kind, continuation(row)) {
+  | (Step(Cases(_)), _)
   | (Step(Body(_)), None) => true
   | (Step(Body(_) | Leaf | Premises(_) | Focus(_)), _)
   | (Hole | End, _) => false
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -395,7 +442,7 @@ let layout = (row: t, ~expanded: list(int)): layout => {
   let arms =
     switch (row.kind, continuation(row)) {
     | (Step(Body(_)), Some(_)) => false
-    | (Step(Body(_) | Premises(_) | Focus(_)), _) => true
+    | (Step(Body(_) | Cases(_) | Premises(_) | Focus(_)), _) => true
     | (Step(Leaf) | Hole | End, _) => false
     };
   conditions == [] && !arms
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="f4b37a8dacbdef3688275bbc56c7411f47d08d46" -->

```diff
@@ -414,8 +461,8 @@ module Status = {
     /* Checked, with no marks. Says nothing about whether the goal is
      * proven. */
     | Clean
-    /* Clean, but the step's own arguments hold a hole: a forall
-     * binder, an axiom target.
+    /* Clean, but the step's own arguments hold a hole: an induction
+     * case's pattern or scrutinee, a forall binder, an axiom target.
      * Holes in nested proofs don't count: each has a row of its own. */
     | Incomplete
     /* At fault: the highest-priority mark. */
```

</details>

<details>
<summary><code>src/web/app/explainthis/Example.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/Example.re" baseBlob="3229a143560fb8308bfdd8b8244e7cc1a2a7513c" -->

```diff
@@ -112,6 +112,9 @@ let mk_axiom_rev = mk_tile(ProofAxiomRev, Proof);
 let mk_axiom_rev_with = mk_tile(ProofAxiomRevWith, Proof);
 let mk_eval_step = mk_tile(ProofEval, Proof);
 let mk_focus = mk_tile(ProofFocus, Proof);
+let mk_cases = mk_tile(ProofCases, Proof);
+let mk_induction = mk_tile(ProofInduction, Proof);
+let mk_proof_rule = mk_tile(Rule, PRul);
 let mk_have = mk_tile(ProofHave, Proof);
 let mk_have_named = mk_tile(ProofHaveNamed, Proof);
 let mk_alias = mk_tile(ProofAlias, Proof);
```

</details>

<details>
<summary><code>src/web/app/explainthis/ExplainThisForm.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThisForm.re" baseBlob="bc82ffff09a2962d32a6cb6e77a62a1cfce5d233" -->

```diff
@@ -165,6 +165,8 @@ type example_id =
   | ProofRewrite1
   | ProofEval1
   | ProofFocus1
+  | ProofCases1
+  | ProofInduction1
   | ProofForall1
   | ProofAssume1
   | ProofGeneralize1
```

</details>

<details>
<summary><code>src/web/app/explainthis/ExplainThisForm.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThisForm.re" baseBlob="bc82ffff09a2962d32a6cb6e77a62a1cfce5d233" -->

```diff
@@ -332,6 +334,8 @@ type form_id =
   | ProofRewriteStep
   | ProofEvalStep
   | ProofFocusStep
+  | ProofCasesStep
+  | ProofInductionStep
   | ProofForallStep
   | ProofAssumeStep
   | ProofGeneralizeStep
```

</details>

<details>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="d64cc43554f340e4b357cbe50b324b7c3f516a91" -->

```diff
@@ -6,7 +6,7 @@ open Example;
 /* ExplainThis documentation for the Proof sort — the prover's step forms.
  *
  * House rule for this file: every message names the facts the step brings
- * into scope (`assume`, `have`) and says whether the
+ * into scope (`assume`, `case_eq`, `ih_t`, `have`) and says whether the
  * step adds a side condition, in the words the Prover slides use, because
  * that is what a user sitting on the step needs to write the next one. */
 
```

</details>

<details>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -782,6 +782,8 @@ module Update = {
               switch (row.kind) {
               | Step(Body(rows))
               | Step(Focus(rows)) => chain(None, rows)
+              | Step(Cases(cases)) =>
+                List.concat_map(~f=((_, rows)) => chain(None, rows), cases)
               | Step(Premises({sub, body})) =>
                 chain(None, sub) @ chain(None, body)
               | Step(Leaf)
```

</details>

<details>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -1074,6 +1078,8 @@ module View = {
     | Generalize(_) => "generalize"
     | Have(_) => "have"
     | Alias(_) => "alias"
+    | Cases(_) => "cases"
+    | Induction(_) => "induction"
     | EmptyHole
     | Invalid(_)
     | MultiHole(_)
```

</details>

<details>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="194e0878bb7800a5d23742f1b586c96574eccda7" -->

```diff
@@ -2198,8 +2227,8 @@ module View = {
     /* A chain's rows, then, until they reach it, the `true` a proof aims
      * at: a quiet row shaped like a step row, so the chain reads evenly. A
      * focus's chain rewrites part of a goal, so it aims at nothing. */
-    /* A step whose arms take its goal over (a form's body) steps to
-     * `true`: what is left to prove is in the arms. So the
+    /* A step whose arms take its goal over (a split's cases, a form's
+     * body) steps to `true`: what is left to prove is in the arms. So the
      * row after it is always `≡ true`, whether or not the arms are
      * finished or the step is broken (its status is on its lozenge), and
      * the chain aims at nothing more. */
```

</details>

<details>
<summary><code>src/web/www/style/editor.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/editor.css" baseBlob="e1561ea85c8cd3b2b07f4d4e591fe19ff2ad8871" -->

```diff
@@ -119,6 +119,9 @@
 .code .token.Proof {
   color: var(--token-proof);
 }
+.code .token.PRul {
+  color: var(--token-prul);
+}
 
 .code .token.poly,
 .code .token.keyword {
```

</details>

<details>
<summary><code>src/web/www/style/editor.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/editor.css" baseBlob="e1561ea85c8cd3b2b07f4d4e591fe19ff2ad8871" -->

```diff
@@ -273,6 +276,11 @@ svg.shard.indicated.Proof {
     var(--off-x) var(--off-y) var(--blur) var(--shard-lines-proof)
   );
 }
+svg.shard.indicated.PRul {
+  filter: drop-shadow(
+    var(--off-x) var(--off-y) var(--blur) var(--shard-lines-prul)
+  );
+}
 
 svg.shard.indicated.Any > path {
   fill: var(--shard-any);
```

</details>

<details>
<summary><code>src/web/www/style/editor.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/editor.css" baseBlob="e1561ea85c8cd3b2b07f4d4e591fe19ff2ad8871" -->

```diff
@@ -307,6 +315,9 @@ svg.shard.indicated.MPat > path {
 svg.shard.indicated.Proof > path {
   fill: var(--shard-proof);
 }
+svg.shard.indicated.PRul > path {
+  fill: var(--shard-prul);
+}
 
 svg.shard.indicated.caret.Exp > path {
   fill: var(--shard-caret-exp);
```

</details>

<details>
<summary><code>src/web/www/style/editor.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/editor.css" baseBlob="e1561ea85c8cd3b2b07f4d4e591fe19ff2ad8871" -->

```diff
@@ -332,6 +343,9 @@ svg.shard.indicated.caret.MPat > path {
 svg.shard.indicated.caret.Proof > path {
   fill: var(--shard-caret-proof);
 }
+svg.shard.indicated.caret.PRul > path {
+  fill: var(--shard-caret-prul);
+}
 
 svg.shard.selected {
   z-index: var(--select-z);
```

</details>

<details>
<summary><code>src/web/www/style/editor.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/editor.css" baseBlob="e1561ea85c8cd3b2b07f4d4e591fe19ff2ad8871" -->

```diff
@@ -571,6 +585,9 @@ svg:has(.child-line) {
 .child-line.Proof {
   stroke: var(--shard-lines-proof);
 }
+.child-line.PRul {
+  stroke: var(--shard-lines-prul);
+}
 
 /* Invisible backdrop to capture clicks outside context menu */
 .context-menu-backdrop {
```

</details>

<details>
<summary><code>src/web/www/style/stepper.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/stepper.css" baseBlob="a8d62995d82ce69361d090d418d81566b509cd10" -->

```diff
@@ -313,8 +313,8 @@
   background-color: var(--stepper-lozenge-bkg);
 }
 
-/* A context menu opened inside a proof (in a form's argument or the
- * write box) shares the proof's stacking context, so it
+/* A context menu opened inside a proof (in a case pattern, the induction
+ * scrutinee or the write box) shares the proof's stacking context, so it
  * and its backdrop are raised above the proof's step panels. */
 .cell-result .context-menu-backdrop {
   z-index: calc(var(--proof-step-panel-z) + 1);
```

</details>

<details>
<summary><code>src/web/www/style/stepper.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/stepper.css" baseBlob="a8d62995d82ce69361d090d418d81566b509cd10" -->

```diff
@@ -608,7 +608,7 @@
 /* Per-row delete: rides the transition band next to the justification.
  * Subtle until the row is hovered — it's a destructive affordance, not
  * information. Hover is keyed to the row's own display line (not
- * .step-border, which for forall wraps every nested row and
+ * .step-border, which for induction/forall wraps every nested row and
  * would light up all the trash cans at once). */
 .step-transition .step-delete {
   opacity: 0;
```

</details>

<details>
<summary><code>src/web/www/style/stepper.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/stepper.css" baseBlob="a8d62995d82ce69361d090d418d81566b509cd10" -->

```diff
@@ -624,7 +624,7 @@
   opacity: 1;
 }
 
-/* Nested steppers (forall bodies, target-box rows) sit
+/* Nested steppers (induction cases, forall bodies, target-box rows) sit
  * inside their parent row's .step-border, which insets them on the
  * right by its padding, compounding per nesting level. Cancel the
  * parent's inset, so every row's right edge (and with it the transition
```

</details>

<details>
<summary><code>src/web/www/style/stepper.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/stepper.css" baseBlob="a8d62995d82ce69361d090d418d81566b509cd10" -->

```diff
@@ -728,7 +728,7 @@
 
 /* Prover: a step's block ------------------------------------------------
  *
- * A step with goals of its own (a form's body, have's
+ * A step with goals of its own (a form's body, induction's cases, have's
  * sub-proof) or with side conditions shown open draws a block in place of
  * the line to the next row: a C open to the right, with the step's
  * lozenge on its top edge, in the column the other lozenges use. Each
```

</details>

<details>
<summary><code>src/web/www/style/variables.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/variables.css" baseBlob="36ca72aa8c640313cf7596681ac5dd78724a1567" -->

```diff
@@ -95,7 +95,11 @@
 
   /* Proof sort */
   --token-proof: oklch(55% 0.17 150);
+  --token-prul: var(--token-proof);
   --shard-caret-proof: oklch(from var(--token-proof) 95% calc(c/4) h);
   --shard-proof: var(--shard-caret-proof);
   --shard-lines-proof: oklch(from var(--token-proof) 80% calc(c/2) h);
+  --shard-prul: var(--shard-proof);
+  --shard-caret-prul: var(--shard-caret-proof);
+  --shard-lines-prul: var(--shard-lines-proof);
 }
```

</details>

<details>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="9a4c5ed31a1301e556b2ffa845e0eb2d4b9e8221" -->

```diff
@@ -818,6 +818,12 @@ let representatives = (cls: Proof.cls): list(Proof.t) =>
         }),
       ),
     ]
+  | Cases => [
+      Proof.fresh(Cases(some_exp(), [(some_pat(), hole_proof())])),
+    ]
+  | Induction => [
+      Proof.fresh(Induction(some_exp(), [(some_pat(), hole_proof())])),
+    ]
   | Forall => [Proof.fresh(Forall(some_pat(), hole_proof()))]
   | Assume => [Proof.fresh(Assume(some_exp(), some_pat(), hole_proof()))]
   | Alias => [Proof.fresh(Alias(some_pat(), some_exp(), hole_proof()))]
```

</details>

<details>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="9a4c5ed31a1301e556b2ffa845e0eb2d4b9e8221" -->

```diff
@@ -849,6 +855,8 @@ let example_free = (cls: Proof.cls): bool =>
   | AxiomStep
   | EvalStep
   | Focus
+  | Cases
+  | Induction
   | Forall
   | Assume
   | Generalize
```

</details>

<details>
<summary><code>test/evaluator/Test_Evaluator.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Evaluator.re" baseBlob="04715e388635a9088189666ff8f3556d6953ab87" -->

```diff
@@ -40,11 +40,15 @@ let tests =
     Test_Obligations.tests,
     Test_Generalize.tests,
     Test_Revert.tests,
+    Test_CasesInduction.tests,
     Test_Instantiation.tests,
+    Test_Milestone_STLC.tests,
+    Test_RootMissingRepro.tests,
     Test_ClosureLibrary.tests,
     Test_Have.tests,
     Test_HypothesisNaming.tests,
     Test_FunctionTotality.tests,
+    Test_Equiv_Inductions.tests,
     Test_ListFoldLibrary.tests,
     Test_Focus.tests,
     Test_FullBeta.tests,
```

</details>

<details>
<summary><code>test/evaluator/Test_Have.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Have.re" baseBlob="a97bfcb74c3bb9121f19451bc7513d2a064faecd" -->

```diff
@@ -220,6 +259,18 @@ let rec find_have = (p: Proof.t): option(Proof.t) =>
   | Generalize(_, b)
   | Revert(_, _, b)
   | Parens(b) => find_have(b)
+  | Cases(_, cases)
+  | Induction(_, cases) =>
+    List.fold_left(
+      ~f=
+        (acc, (_, b)) =>
+          switch (acc) {
+          | Some(_) => acc
+          | None => find_have(b)
+          },
+      ~init=None,
+      cases,
+    )
   | EmptyHole
   | Invalid(_)
   | MultiHole(_)
```

</details>

<details>
<summary><code>test/evaluator/Test_HypothesisNaming.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_HypothesisNaming.re" baseBlob="e1dcd872abb6a6726d83172bd4d8402c0708ff98" -->

```diff
@@ -72,6 +72,9 @@ let rec find_revert = (p: Proof.t): option(Proof.t) =>
     | Some(_) as r => r
     | None => find_revert(b)
     }
+  | Cases(_, cases)
+  | Induction(_, cases) =>
+    List.find_map(~f=((_, b)) => find_revert(b), cases)
   | EmptyHole
   | Invalid(_)
   | MultiHole(_)
```

</details>

<details>
<summary><code>test/evaluator/Test_ProofMap.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" baseBlob="c7a45e650a9f8c1bf66a6e055b2eca9212d2567a" -->

```diff
@@ -148,6 +148,18 @@ module Harness = {
         | Some(_) as s => s
         | None => find_marked_sub(pm, body)
         }
+      | Cases(_, cases)
+      | Induction(_, cases) =>
+        let rec scan = (
+          fun
+          | [] => None
+          | [(_p, body), ...rest] =>
+            switch (find_marked_sub(pm, body)) {
+            | Some(_) as s => s
+            | None => scan(rest)
+            }
+        );
+        scan(cases);
       | EmptyHole
       | Invalid(_)
       | MultiHole(_)
```

</details>

<details>
<summary><code>test/haz3ltest.re</code></summary>

<!-- changetour:hunk file="test/haz3ltest.re" baseBlob="e885211ca78c4dd1e66f730030494877178da9ac" -->

```diff
@@ -83,6 +83,7 @@ let (suite, exit_with_test_status) =
     @ Test_MatchExp.tests
     @ Test_MatchExp.pattern_tests
     @ Test_ProofRuleMentions.tests
+    @ [Test_InductionWildcard.tests]
     @ Test_RefractorSerialization.tests
     @ [
       Test_TableCore.tests,
```

</details>
