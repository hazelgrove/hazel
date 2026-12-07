---
schemaVersion: 1
prNumber: 3001
prOwner: hazelgrove
prRepo: hazel
baseSha: c4542f3bb529e7a351e590113068c2290a52bdb4
headSha: 62434be57c6dafe08ea985143db00d657caf4984
---

# Hypotheses: assume, have, alias, revert and generalize

Five proof forms move facts in and out of the goal. `assume` takes the antecedent of an implication as a fact, `have` proves a stepping-stone fact on any goal, `alias` renames a fact, and `revert` and `generalize` put a fact or a variable back into the goal. Each form arrives with its syntax, its checker rule, its docs and its block in the stepper. The examples here avoid `induction` and `algebra`, which arrive in later stops.

## Facts are theorems in scope

The five forms share one idea: a fact is a theorem that lives only inside part of a proof. The grammar comments state each form's meaning. A hypothesis goes into the theorem namespace and nowhere else, so `rewrite h` cites it like any lemma, while the statics never see `h` as a variable and evaluation never substitutes it.

<details open>
<summary><code>src/language/term/Grammar.re</code> · The five forms in the proof grammar, each with its meaning in a comment.</summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" summary="The five forms in the proof grammar, each with its meaning in a comment." baseBlob="3c5e4cce4275d2458d10baf99ebd4d8f6c0a7cc9" -->

```diff
@@ -187,6 +187,35 @@ and proof_term('a) =
       body: proof_t('a),
     })
   | Forall(pat_t('a), proof_t('a))
+  /* `assume <name> = <exp> => <proof>`: with goal `<exp> ==> G`,
+   * hypothesize `<exp>` as the fact <name> and prove `G`. The hypothesis
+   * shadows an enclosing one of the same name. */
+  | Assume(exp_t('a), pat_t('a), proof_t('a))
+  /* `alias <name> = <fact> => <proof>`: name a fact already in scope.
+   * Resolves <fact> as `revert` does (by name, or by spelling out the
+   * proposition) and makes the same proposition citable as <name> in the
+   * sub-proof. It assumes nothing new and leaves the goal alone; it lets
+   * a fact stay citable after a hypothesis of the same name shadows it.
+   * An unresolvable <fact> is marked `UnknownFactReverted`, and a theorem
+   * about a variable rebound since it was stated `CitesCaptured`. */
+  | Alias(pat_t('a), exp_t('a), proof_t('a))
+  /* `generalize x => <proof>`: re-quantify the in-scope variable `x`, so
+   * the sub-proof's goal is `forall x -> G`. */
+  | Generalize(exp_t('a), proof_t('a))
+  /* `revert <exp> => <proof>`: move an in-scope fact back into the goal,
+   * the converse of `assume`. With goal `G` and in-scope fact `F`, the
+   * sub-proof's goal is `F ==> G`. No obligation: `F` holds here, so
+   * `(F ==> G) == G` under the Kleene reading.
+   *
+   * With the optional `with <var> = <exp>` clause, the fact must be
+   * quantified, and the antecedent is the fact instantiated at `exp`. */
+  | Revert(exp_t('a), option((exp_t('a), exp_t('a))), proof_t('a))
+  /* `have <exp> proof <subproof> => <body>`, or `have <name> = <exp>
+   * proof ...`: forward reasoning, i.e. `assume` with a proof attached.
+   * The subproof's goal is <exp>, and <body> can cite <exp> as `have`
+   * unless named. Until the subproof closes, the `have` carries the
+   * obligation for <exp>. */
+  | Have(exp_t('a), option(pat_t('a)), proof_t('a), proof_t('a))
 and proof_t('a) = Annotated.t(proof_term('a), 'a)
 and stepper_filter_kind_t('a) =
   | Filter(filter('a))
```

</details>

<details open>
<summary><code>src/language/proof/SemanticCtx.re</code> · add_hypothesis: a fact enters the theorem namespace under its name as given, so a nested one shadows it.</summary>

<!-- changetour:hunk file="src/language/proof/SemanticCtx.re" summary="add_hypothesis: a fact enters the theorem namespace under its name as given, so a nested one shadows it." baseBlob="d100d41aa6b8018445db5d6d1e9ece4809f161ee" -->

```diff
@@ -183,6 +183,39 @@ let mark_unevaluated = (names: list(Var.t), t: t): t => {
 let unevaluated_in = (t: t, e: Exp.t): option(Var.t) =>
   List.find(~f=x => Exp.occurs_free_any([x], e), t.unevaluated);
 
+/* A hypothesis goes only in the theorem namespace: not in the variable
+   namespace (no `Ctx.VarEntry`, so its name is free as far as the
+   statics are concerned) and not in `env` (it is not a value, so
+   substitution and evaluation never see it).
+
+   The name is used as given, never freshened: an inner `h` shadows
+   the outer one rather than becoming `h'`. Citation
+   resolves innermost-first because `Ctx.extend` prepends and
+   `Ctx.lookup_theorem` takes the first match. To keep a shadowed fact
+   citable, name it at introduction (`assume h = e`, `have h = e`)
+   or re-bind it with `alias h = <fact> => ...`. */
+let add_hypothesis = (t: t, name: Var.t, hyp: Exp.t): (t, Binding.t) => {
+  let id = Id.mk();
+  (
+    {
+      ...t,
+      ctx:
+        Ctx.extend_theorem(
+          t.ctx,
+          {
+            name,
+            id,
+            prop: Some(hyp),
+          },
+        ),
+    },
+    {
+      id,
+      name,
+    },
+  );
+};
+
 /* The variables the theorem with this id mentions that the program has
    rebound since it was stated, or none if it is not captured. */
 let rebound = (t: t, id: Id.t): list(Var.t) =>
```

</details>

<details open>
<summary><code>src/language/proof/SemanticCtx.re</code></summary>

<!-- changetour:hunk file="src/language/proof/SemanticCtx.re" baseBlob="d100d41aa6b8018445db5d6d1e9ece4809f161ee" -->

```diff
@@ -203,6 +236,7 @@ let facts_by_capture =
   |> List.partition_tf(~f=((_, id, _)) => List.is_empty(rebound(t, id)));
 
 let facts = (t: t) => fst(facts_by_capture(t));
+let captured_facts = (t: t) => snd(facts_by_capture(t));
 
 /* The statement of the fact `name` cites, the nearest theorem-namespace
    entry of that name, or the variables it mentions that the program has
```

</details>

<details open>
<summary><code>src/language/statics/Ctx.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Ctx.re" baseBlob="15dd13476fd60239daf663a7ef9b377b738f1cb1" -->

```diff
@@ -34,7 +34,8 @@ type node_or_list =
   | List(list(Virtual_dom.Vdom.Node.t));
 
 /* The theorem namespace. A theorem entry names a judgment, not a value:
-   theorems and axioms. Like the type namespace (`TVarEntry`), it is
+   theorems, axioms, and the hypotheses that `assume`/`have`
+   install. Like the type namespace (`TVarEntry`), it is
    separate from variables: a theorem and a variable of the same name
    don't shadow each other. */
 [@deriving (show({with_path: false}), sexp, yojson)]
```

</details>

Names shadow rather than freshen, so an inner `h` hides an outer one. `name_or` gives an unnamed form its fixed base name. `cited_fact` resolves the argument of `revert` and `alias` through the same first-match lookup that `rewrite` uses, so a name means the same fact to every step. A spelled-out proposition is the way to reach a fact whose name is hidden.

<details open>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="d1cbbf0a51f095a72cbc1bb52c808c0ccb8c7091" -->

```diff
@@ -71,6 +71,21 @@ let is_true = (goal: option(Exp.t)): bool =>
   | None => false
   };
 
+/* The name a naming form (`assume h = P`) asks for, or the form's fixed
+ * base name when it names nothing. A hole or a compound pattern names nothing,
+ * so it also gets the base name rather than dropping the hypothesis.
+ * Base names shadow; see `SemanticCtx.add_hypothesis`.
+ *
+ * The checker runs on the elaborated proof, where a bare identifier
+ * pattern can arrive wrapped (`Parens`, `Asc`), so the name is read
+ * through `Pat.bound_vars` rather than by matching `Var`. */
+let name_or = (~default: Var.t, name: option(Pat.t)): Var.t =>
+  switch (Option.map(~f=Pat.bound_vars, name)) {
+  | Some([h]) => h
+  | Some(_)
+  | None => default
+  };
+
 /* Discharging an obligation's goal: by lookup of a fact in scope, then by
  * closed evaluation, and by nothing else, so a user can always see why
  * an obligation was discharged. */
```

</details>

<details open>
<summary><code>src/language/proof/ProofCheck.re</code> · cited_fact: resolve a revert or alias argument by name, else as a written-out proposition among the facts in scope.</summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" summary="cited_fact: resolve a revert or alias argument by name, else as a written-out proposition among the facts in scope." baseBlob="d1cbbf0a51f095a72cbc1bb52c808c0ccb8c7091" -->

```diff
@@ -237,6 +252,47 @@ let cited_name =
   | None => Ok(None)
   };
 
+/* The fact a `revert` or `alias` step cites, found in scope: a hypothesis
+ * or theorem by name, looked up in the theorem namespace so that
+ * `revert h` names the same thing `rewrite h` does, or else the
+ * proposition as spelled out. A spelled-out proposition that only a
+ * captured theorem states gets that theorem's mark, which says why it
+ * can't be used. */
+let cited_fact = (~ctx: SemanticCtx.t, e: Exp.t): result(Exp.t, ProofMark.t) => {
+  open Result.Syntax;
+  let* named =
+    switch (ProofSyntax.exp_to_name(e)) {
+    | Some(name) => cited_name(~ctx, name)
+    | None => Ok(None)
+    };
+  let fact = Option.value(named, ~default=e);
+  switch (Discharge.lookup(ctx, fact)) {
+  | Some(_) => Ok(fact)
+  | None =>
+    switch (
+      Discharge.lookup(~among=SemanticCtx.captured_facts(ctx), ctx, fact)
+    ) {
+    | Some((theorem, id, _)) =>
+      Error(
+        ProofMark.CitesCaptured({
+          theorem,
+          rebound: SemanticCtx.rebound(ctx, id),
+        }),
+      )
+    | None => Error(ProofMark.UnknownFactReverted)
+    }
+  };
+};
+
+/* A form whose argument is still a hole, as the stepper writes
+ * `revert ? =>`, is unfinished rather than wrong: like a hole step, it
+ * passes the goal through unmarked. */
+let is_hole = (e: Exp.t): bool =>
+  switch (Exp.term_of(e)) {
+  | EmptyHole => true
+  | _ => false
+  };
+
 /* Definedness gates.
  *
  * Divergence (⊥) is never a boolean obligation: a failed
```

</details>

<details open>
<summary><code>src/language/proof/ProofCtx.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCtx.re" baseBlob="75b8d5d2535e357cf1936890b2d3e3664a584268" -->

```diff
@@ -48,7 +48,9 @@ let of_theorem_ctx = (~builtins, ~captured=[], ctx: Ctx.t): t => {
    * The result has to stay innermost-first, with the built-in axioms last.
    * Hypothesis names are fixed and shadow, and `lookup_rule` takes the
    * first match by name, so this order decides what a shadowed name means
-   * to a `rewrite` step. */
+   * to a `rewrite` step.
+   * It has to agree with `revert`, which resolves through
+   * `Ctx.lookup_theorem`, also first-match over these entries. */
   let (_, rev_rules) =
     List.fold_left(
       ~f=
```

</details>

<details open>
<summary><code>src/language/proof/ProofCtx.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCtx.re" baseBlob="75b8d5d2535e357cf1936890b2d3e3664a584268" -->

```diff
@@ -101,7 +103,8 @@ let of_theorem_ctx = (~builtins, ~captured=[], ctx: Ctx.t): t => {
 };
 
 /* The nearest entry with this name, unless it is captured. A captured
-   entry still shadows the outer entries with its name. */
+   entry still shadows the outer entries with its name, as it does for
+   `revert`. */
 let lookup_rule = (name: string, ctx: t): option(ProofRule.t) =>
   switch (List.find(~f=e => String.equal(e.name, name), ctx)) {
   | Some({is_captured: false, rule, _}) => Some(rule)
```

</details>

The statics mirror the checker's scopes. They walk a fact's name for its info but bind it only in the theorem namespace, so no unused-variable warning applies. `generalize` drops the facts that mention the variable, as the checker does.

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="aae4eff55b6000007de3c53f03fcfbb8bc05356b" -->

```diff
@@ -4516,8 +4516,8 @@ and proof_to_info_map =
     );
   };
   /* `goal` is what the proof proves, where the statics can tell: a
-     theorem's statement past its outer binders, and the parts of it
-     that `forall` peels. Only the
+     theorem's statement past its outer binders, a `have`'s statement,
+     and the parts of these that `forall` and `assume` peel. Only the
      types of its binders are read from it (see `Forall`). */
   let go = (~ctx=ctx, ~goal=?, p: Proof.t, m: Map.t): (Proof.t, Map.t) =>
     proof_to_info_map(~ctx, ~ancestors=ancestors_inclusive, ~goal?, p, m);
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code> · Statics helpers: walk a fact name for its info and extend only the theorem namespace.</summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" summary="Statics helpers: walk a fact name for its info and extend only the theorem namespace." baseBlob="aae4eff55b6000007de3c53f03fcfbb8bc05356b" -->

```diff
@@ -4543,11 +4543,44 @@ and proof_to_info_map =
       p,
       m,
     );
-  /* A proof's binders (`forall x =>`) name parts of the goal, which
-     steps reach through the goal (`from $e do`) as often as by name, so
-     they count as used. */
+  /* A proof's binders (case patterns, `forall x =>`) name
+     parts of the goal, which steps reach through the goal (`from $e do`)
+     as often as by name, so they count as used. Fact names
+     (`assume h = P`, `alias`) bind in the theorem namespace, not the variable one, so no
+     unused-variable warning applies to them either. */
   let go_binder = (~ana=?, p: Pat.t, m: Map.t) =>
     go_pat(~co_ctx=CoCtx.of_bindings(Pat.bindings(p)), ~ana?, p, m);
+  let go_prop = (e: Exp.t, m: Map.t): (Exp.t, Map.t) => {
+    let (_, e, m) = go_exp(~ana=Atom(Bool) |> Typ.temp, e, m);
+    (e, m);
+  };
+  /* A fact's name (`assume h = P`) is walked for its info, but its ctx is
+     discarded: like a theorem's name, it binds in the theorem namespace,
+     not the variable one. */
+  let go_name = (name: option(Pat.t), m: Map.t) =>
+    switch (name) {
+    | None => (None, m)
+    | Some(x) =>
+      let (_, x, m) = go_binder(x, m);
+      (Some(x), m);
+    };
+  /* The fact name a pattern gives, read through `Pat.bound_vars` as
+     `ProofCheck.name_or` reads it, so a name wrapped in `Parens`/`Asc`
+     still resolves. */
+  let fact_name = (x: Pat.t): option(Var.t) =>
+    switch (Pat.bound_vars(x)) {
+    | [h] => Some(h)
+    | _ => None
+    };
+  let with_fact = (~ctx=ctx, name: Var.t, ~id: Id.t, prop: Exp.t): Ctx.t =>
+    Ctx.extend_theorem(
+      ctx,
+      {
+        name,
+        id,
+        prop: Some(prop),
+      },
+    );
   /* `ctx` with `name` bound to a placeholder variable, for walking a name
      that isn't a program variable without marking it `Free`. */
   let with_placeholder = (~ctx=ctx, name: Var.t): Ctx.t =>
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code> · Statics for assume, alias, generalize, revert and have: each body sees the scope the checker gives it.</summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" summary="Statics for assume, alias, generalize, revert and have: each body sees the scope the checker gives it." baseBlob="aae4eff55b6000007de3c53f03fcfbb8bc05356b" -->

```diff
@@ -4775,6 +4808,92 @@ and proof_to_info_map =
     let (body, m) =
       go(~ctx=pat_info.ctx, ~goal=?Option.map(~f=snd, peeled), body, m);
     add(Forall(pat, body), m);
+  | Assume(e, name, body) =>
+    let (e_elab, m) = go_prop(e, m);
+    let (_, name, m) = go_binder(name, m);
+    /* The body can cite the assumption under its name; a nested `assume`
+       of the same name shadows the outer one. Only the theorem namespace
+       is extended: an assumption is not a value. A name that isn't a
+       single variable (a hole while editing) binds nothing. */
+    let body_ctx =
+      switch (fact_name(name)) {
+      | Some(h) => with_fact(h, ~id=IdTagged.rep_id(p_term), e)
+      | None => ctx
+      };
+    let rec consequent = (g: Exp.t) =>
+      switch (Exp.term_of(g)) {
+      | Parens(inner) => consequent(inner)
+      | BinOp(Bool(Implies), _, b) => Some(b)
+      | _ => None
+      };
+    let (body, m) =
+      go(~ctx=body_ctx, ~goal=?Option.bind(goal, ~f=consequent), body, m);
+    add(Assume(e_elab, name, body), m);
+  | Alias(x, e, body) =>
+    /* `alias <name> = <fact> => <body>` names a fact already in scope,
+       given by name or as a proposition (the checker matches it against
+       the facts in scope). The body sees the fact under <name>, with the
+       statement as written, or, for a name, that fact's statement. */
+    let (_, x_elab, m) = go_binder(x, m);
+    let (e_elab, aliased, m) =
+      switch (go_fact_name(e, m)) {
+      | Some((Some({prop: Some(prop), _}), e, m)) => (e, prop, m)
+      | Some((_, e, m)) => (e, e, m)
+      | None =>
+        let (e, m) = go_prop(e, m);
+        (e, e, m);
+      };
+    let body_ctx =
+      switch (fact_name(x_elab)) {
+      | Some(h) => with_fact(h, ~id=IdTagged.rep_id(x), aliased)
+      | None => ctx
+      };
+    let (body, m) = go(~ctx=body_ctx, body, m);
+    add(Alias(x_elab, e_elab, body), m);
+  | Generalize(e, body) =>
+    /* `generalize x => body` re-quantifies the in-scope variable `x`
+       (the checker rejects anything else with
+       `ProofMark.MalformedGeneralize`). The new quantifier rebinds `x` at
+       the same type, so `x` stays in the body's ctx, but the facts about
+       the old `x` don't, as in the checker. */
+    let body_ctx =
+      switch (ProofSyntax.exp_to_name(e)) {
+      | Some(x) => Ctx.forget_facts(Exp.occurs_free_any([x]), ctx)
+      | None => ctx
+      };
+    let (_, e, m) = go_exp(e, m);
+    let (body, m) = go(~ctx=body_ctx, body, m);
+    add(Generalize(e, body), m);
+  | Revert(e, instantiation, body) =>
+    /* `revert F => body` moves the in-scope fact `F`, given by name or as
+       a proposition, back into the goal. The body is checked in the
+       unchanged ctx: `F` stays citable and nothing new is bound. */
+    let (e_elab, m) =
+      switch (go_fact_name(e, m)) {
+      | Some((_, e, m)) => (e, m)
+      | None => go_prop(e, m)
+      };
+    let (instantiation, m) =
+      go_binder_instantiation(~prop=Some(e), instantiation, m);
+    let (body, m) = go(body, m);
+    add(Revert(e_elab, instantiation, body), m);
+  | Have(e, name, sub, body) =>
+    /* `have <exp> proof <subproof> => <body>`. The subproof proves
+       `<exp>`, so it is checked without it in scope; the body can cite it
+       under the name the checker uses (`have` unless named). */
+    let (e_elab, m) = go_prop(e, m);
+    let (name, m) = go_name(name, m);
+    let fact =
+      Option.bind(name, ~f=fact_name) |> Option.value(~default="have");
+    let (sub, m) = go(~goal=e, sub, m);
+    let (body, m) =
+      go(
+        ~ctx=with_fact(fact, ~id=IdTagged.rep_id(p_term), e),
+        ~goal?,
+        body,
+        m,
+      );
+    add(Have(e_elab, name, sub, body), m);
   };
 };
 
```

</details>

The naming tests check that the innermost name wins on both lookup paths, that a named `assume` leaves the outer fact citable, and that `alias` keeps a shadowed fact in reach.

<details>
<summary><code>test/evaluator/Test_HypothesisNaming.re</code> · Hypothesis naming tests: innermost wins, named introduction, and aliasing a fact before it is shadowed.</summary>

<!-- changetour:hunk file="test/evaluator/Test_HypothesisNaming.re" summary="Hypothesis naming tests: innermost wins, named introduction, and aliasing a fact before it is shadowed." baseBlob="817a0532595b53d1195d7cffe2eb1d98b8c9f85f" -->

```diff
@@ -0,0 +1,307 @@
+open Alcotest;
+open Language;
+open Test_ProofMap.Harness;
+
+/* Hypothesis naming: fixed names and shadowing, named forms, `alias`.
+ *
+ * The rules under test:
+ *
+ *   1. Every auto-installed fact takes its base name (`case_eq`,
+ *      `ih_<var>`, `have`) with no freshening, and an `assume` takes the
+ *      name it is given, so a second introduction of a name in an inner
+ *      scope shadows the first (`SemanticCtx.add_hypothesis`).
+ *   2. Citation resolves innermost first, because `Ctx.extend` prepends
+ *      and `Ctx.lookup_theorem` takes the first match. Citing a shadowed
+ *      name is not an error: it denotes the nearest enclosing
+ *      introduction.
+ *   3. `cases <e> as <h>` names the split's case equation in every
+ *      case, and `assume <h> = <e>` names the assumption, so with
+ *      distinct names a deep leaf can still cite an outer introduction.
+ *   4. `alias <h> = <fact> => ...` binds an already-known fact to a
+ *      second name: the way to reach a fact that has already been
+ *      shadowed. */
+
+let marks_of = (pm, proof): list(ProofMark.t) =>
+  switch (find_marked_sub(pm, proof)) {
+  | None => []
+  | Some((_, marks)) => marks
+  };
+
+let check_has_unknown_equality = (msg, name, pm, proof) =>
+  if (!
+        has_mark_kind(
+          pm,
+          proof,
+          fun
+          | ProofMark.UnknownEquality(n) => String.equal(n, name)
+          | _ => false,
+        )) {
+    Alcotest.fail(
+      msg
+      ++ ": expected UnknownEquality(\""
+      ++ name
+      ++ "\"), got "
+      ++ String.concat(
+           ~sep="; ",
+           List.map(~f=ProofMark.show, marks_of(pm, proof)),
+         ),
+    );
+  };
+
+/* Which fact did a name resolve to?
+ *
+ * `revert <name> => ?` resolves the name through `cited_fact` and moves
+ * that proposition into the body's goal as an antecedent (`F ==> G`), so
+ * the body's goal shows what the name denoted. That is sharper than
+ * checking for marks, since an unrelated rewrite failure is a mark too. */
+let rec find_revert = (p: Proof.t): option(Proof.t) =>
+  switch (p.term) {
+  | Revert(_, _, _) => Some(p)
+  | Seq(a, b) =>
+    switch (find_revert(a)) {
+    | Some(_) as r => r
+    | None => find_revert(b)
+    }
+  | Parens(b)
+  | Forall(_, b)
+  | Assume(_, _, b)
+  | Alias(_, _, b)
+  | Generalize(_, b) => find_revert(b)
+  | Have(_, _, sub, b) =>
+    switch (find_revert(sub)) {
+    | Some(_) as r => r
+    | None => find_revert(b)
+    }
+  | EmptyHole
+  | Invalid(_)
+  | MultiHole(_)
+  | AxiomStep(_)
+  | EvalStep => None
+  | Focus({body, _}) => find_revert(body)
+  };
+
+/* The antecedent a `revert <name>` moved into the goal, as printed text,
+   read off the body's incoming goal `F ==> G`. (The revert node's own
+   outgoing is its body's, which for a `?` body is the goal passed
+   through.) */
+let reverted_antecedent = (pm: ProofMap.t, proof: Proof.t): string =>
+  switch (find_revert(proof)) {
+  | None => Alcotest.fail("no revert node in the proof")
+  | Some({term: Revert(_, _, body), _}) =>
+    switch (ProofMap.lookup(Proof.rep_id(body), pm)) {
+    | Some({incoming: Some(g), _}) => print_exp(g)
+    | _ => Alcotest.fail("the revert's body has no incoming goal")
+    }
+  | Some(_) => Alcotest.fail("find_revert returned a non-revert node")
+  };
+
+let check_resolves_to = (msg, ~name_denotes: string, pm, proof) => {
+  let got = reverted_antecedent(pm, proof);
+  if (!contains(got, name_denotes)) {
+    Alcotest.fail(
+      msg
+      ++ ": expected the cited name to denote `"
+      ++ name_denotes
+      ++ "`, but the reverted goal is: "
+      ++ got,
+    );
+  };
+};
+
+/* --- 1. innermost wins (`Ctx.lookup_theorem`) ------------------------- */
+
+/* Two nested `assume`s, both named `h`. Reverting the name shows that
+ * it denotes the inner one. */
+let nested_assume_src =
+  "theorem t = forall x: Int -> forall y: Int -> x == 1 ==> y == 2 ==> x == x proof "
+  ++ "assume h = x == 1 => assume h = y == 2 => revert h => ? in t";
+
+let test_shadowed_name_resolves_innermost = () => {
+  let (pm, proof) = run(nested_assume_src);
+  check_resolves_to(
+    "the shadowed name `h` must resolve to the INNER assumption",
+    ~name_denotes="y == 2",
+    pm,
+    proof,
+  );
+};
+
+/* The same claim on the other lookup path. `revert` resolves a name
+ * through `SemanticCtx`/`Ctx.lookup_theorem`; an axiom step resolves it
+ * through `ProofCtx.lookup_rule` over `ProofCtx.of_theorem_ctx`. Both
+ * have to agree, or a name would mean one thing to `revert` and another
+ * to `rewrite`. Here the two candidate facts have different left-hand
+ * sides, so only the innermost reading can rewrite the target `m`. */
+let test_axiom_step_also_resolves_innermost = () => {
+  let (pm, proof) =
+    run(
+      "theorem t = forall n: Int -> forall m: Int -> n == 1 ==> m == 2 ==> m == m proof "
+      ++ "assume h = n == 1 => assume h = m == 2 => from m do rewrite h end end; ? in t",
+    );
+  check_mark_free(
+    "an axiom step citing a shadowed name must resolve to the INNER fact, "
+    ++ "exactly as revert does",
+    pm,
+    proof,
+  );
+};
+
+/* --- 2. `assume <h> = ...`: naming at introduction ------------------ */
+
+/* With the inner assumption under a name of its own, the outer one
+ * stays citable under its name. */
+let test_named_assume_leaves_outer_citable = () => {
+  let (pm, proof) =
+    run(
+      "theorem t = forall x: Int -> forall y: Int -> x == 1 ==> y == 2 ==> x == x proof "
+      ++ "assume hx = x == 1 => assume hy = y == 2 => revert hx => ? in t",
+    );
+  check_resolves_to(
+    "a distinct inner name leaves the outer assumption citable",
+    ~name_denotes="x == 1",
+    pm,
+    proof,
+  );
+};
+
+let test_assume_name_denotes_its_own_fact = () => {
+  let (pm, proof) =
+    run(
+      "theorem t = forall x: Int -> forall y: Int -> x == 1 ==> y == 2 ==> x == x proof "
+      ++ "assume hx = x == 1 => assume hy = y == 2 => revert hy => ? in t",
+    );
+  check_resolves_to(
+    "an assume's name denotes the assumption it was attached to",
+    ~name_denotes="y == 2",
+    pm,
+    proof,
+  );
+};
+
+/* --- 3. an aliased `case_eq` cited from a deep leaf ---------------- */
+
+/* Two nested splits, each `true` case starting with the steps it is
+ * given. Unaliased, the inner split's `case_eq` shadows the outer one, so
+ * at depth the name denotes the inner equation. */
+let two_splits = (outer: string, inner: string, cite: string): string =>
+  "theorem t = forall n: Int -> forall m: Int -> n == n proof "
+  ++ "cases n > 0 | true => "
+  ++ outer
+  ++ "cases m > 0 | true => "
+  ++ inner
+  ++ "revert "
+  ++ cite
+  ++ " => ? | false => ? end | false => ? end in t";
+
+/* --- 4. duplicate names shadow too --------------------------------- */
+
+/* --- 5. `alias`: naming a fact past a shadow ------------------------- */
+
+/* An alias resolves its fact the way `revert` does, so it also accepts
+ * the proposition spelled out. That is the only way to reach a fact that
+ * is already shadowed where the alias is written. */
+let test_alias_by_spelled_out_proposition = () => {
+  let (pm, proof) =
+    run(
+      "theorem t = forall x: Int -> forall y: Int -> x == 1 ==> y == 2 ==> x == x proof "
+      ++ "assume h = x == 1 => assume h = y == 2 => alias hx = x == 1 => "
+      ++ "revert hx => ? in t",
+    );
+  check_resolves_to(
+    "alias resolves a spelled-out proposition, reaching a shadowed fact",
+    ~name_denotes="x == 1",
+    pm,
+    proof,
+  );
+};
+
+/* Aliasing something that is not in scope gets revert's mark, and the
+ * body is checked against the unchanged goal. */
+let test_alias_unknown_fact_marks = () => {
+  let (pm, proof) =
+    run(
+      "theorem t = forall n: Int -> n == n proof "
+      ++ "alias hn = n == 99 => from n == n do rewrite refl end end in t",
+    );
+  if (!
+        has_mark_kind(
+          pm,
+          proof,
+          fun
+          | ProofMark.UnknownFactReverted => true
+          | _ => false,
+        )) {
+    Alcotest.fail(
+      "aliasing a fact that is not in scope should mark "
+      ++ "UnknownFactReverted, got "
+      ++ String.concat(
+           ~sep="; ",
+           List.map(~f=ProofMark.show, marks_of(pm, proof)),
+         ),
+    );
+  };
+};
+
+/* An alias asserts nothing new, so it is obligation-free and
+ * goal-preserving: a proof that closes without it closes with it. */
+let test_alias_incurs_no_obligation = () => {
+  let (pm, proof) =
+    run(
+      "theorem t = forall n: Int -> n == 1 ==> n == n proof "
+      ++ "assume h = n == 1 => alias hn = h => "
+      ++ "from n == n do rewrite refl end end in t",
+    );
+  check_mark_free("alias is mark-free and goal-preserving", pm, proof);
+  /* Zero, not "one fewer": the `assume` here is an implication intro
+     (the goal's antecedent is exactly what it assumes), which is
+     obligation-free, and the alias adds nothing. */
+  Alcotest.check(
+    Alcotest.int,
+    "alias incurs no obligation of its own",
+    0,
+    List.length(ProofMap.obligations_of_proof(pm, proof)),
+  );
+};
+
+/* --- 6. names that were never introduced ---------------------------- */
+
+let tests = (
+  "HypothesisNaming",
+  [
+    test_case(
+      "shadowed bare name resolves innermost",
+      `Quick,
+      test_shadowed_name_resolves_innermost,
+    ),
+    test_case(
+      "rewrite steps resolve innermost too",
+      `Quick,
+      test_axiom_step_also_resolves_innermost,
+    ),
+    test_case(
+      "a distinctly named assume leaves the outer one citable",
+      `Quick,
+      test_named_assume_leaves_outer_citable,
+    ),
+    test_case(
+      "a fact's name denotes its own fact",
+      `Quick,
+      test_assume_name_denotes_its_own_fact,
+    ),
+    test_case(
+      "alias resolves a spelled-out proposition",
+      `Quick,
+      test_alias_by_spelled_out_proposition,
+    ),
+    test_case(
+      "alias of an unknown fact marks",
+      `Quick,
+      test_alias_unknown_fact_marks,
+    ),
+    test_case(
+      "alias incurs no obligation",
+      `Quick,
+      test_alias_incurs_no_obligation,
+    ),
+  ],
+);
```

</details>

## Checking each form

Each form gets a rule in the checker. `assume` is implication introduction only: it needs a goal `A ==> B` whose `A` matches the proposition, up to definitions, and otherwise it is marked and passes the goal through. `have` is the cut rule. Its subproof is checked without the new fact, or `have P proof <cite P>` would prove anything. An unfinished subproof or body becomes a pending obligation, not a broken step. `generalize` re-quantifies a variable and drops the facts about its old value. `revert` turns a fact `F` into the antecedent `F ==> G`, which costs nothing because `F` holds here.

<details open>
<summary><code>src/language/proof/ProofCheck.re</code> · Dispatch to the new rules; a `have` whose proposition is still a hole passes the goal through.</summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" summary="Dispatch to the new rules; a `have` whose proposition is still a hole passes the goal through." baseBlob="d1cbbf0a51f095a72cbc1bb52c808c0ccb8c7091" -->

```diff
@@ -794,11 +851,40 @@ let rec check =
     )
   | Forall(pat, body) =>
     check_forall(~step, ~statics, ~ctx, ~id, incoming, pat, body)
+  | Assume(e, name, body) =>
+    check_assume(~step, ~statics, ~ctx, ~id, incoming, e, name, body)
+  /* Nothing is assumed, and the goal passes through. */
+  | Have(e, _, sub, body) when is_hole(e) =>
+    let (_, m_sub) = check(~step, ~statics, ~ctx, Some(e), sub);
+    let (_, m_body) = check(~step, ~statics, ~ctx, incoming, body);
+    (
+      incoming,
+      record(~ctx, id, incoming, incoming, ProofMap.union(m_sub, m_body)),
+    );
+  | Have(e, name, sub, body) =>
+    check_have(~step, ~statics, ~ctx, ~id, incoming, e, name, sub, body)
+  | Generalize(e, body) =>
+    check_generalize(~step, ~statics, ~ctx, ~id, incoming, e, body)
+  | Revert(e, instantiation, body) =>
+    check_revert(~step, ~statics, ~ctx, ~id, incoming, e, instantiation, body)
+  | Alias(x, e, body) =>
+    check_alias(~step, ~statics, ~ctx, ~id, incoming, x, e, body)
   };
 }
 
+/* A form that can't act on the goal: mark it, pass the goal through, and
+ * check the body against the unchanged goal so later steps stay
+ * meaningful. */
+and pass_through =
+    (~step, ~statics, ~ctx, ~id, ~marks, incoming, body)
+    : (option(Exp.t), ProofMap.t) => {
+  let (_, m) = check(~step, ~statics, ~ctx, incoming, body);
+  (incoming, record(~ctx, ~marks, id, incoming, incoming, m));
+}
+
 /* A form whose body proves a goal of its own instead of the incoming one
- * (a peeled binder's body, a pointwise equation). The body's partial result is about that goal, so the
+ * (a peeled binder's body, a pointwise equation, a re-quantified or
+ * reverted goal). The body's partial result is about that goal, so the
  * form discharges the incoming goal only when the body reaches `true`;
  * otherwise the incoming goal passes through. */
 and check_subgoal =
```

</details>

<details open>
<summary><code>src/language/proof/ProofCheck.re</code> · check_assume, check_have, check_generalize, check_revert and check_alias.</summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" highlights="new:1091-1211" summary="check_assume, check_have, check_generalize, check_revert and check_alias." baseBlob="d1cbbf0a51f095a72cbc1bb52c808c0ccb8c7091" -->

```diff
@@ -1000,4 +1086,307 @@ and check_forall = (~step, ~statics, ~ctx, ~id, incoming, pat, body) =>
       incoming,
       body,
     )
+  }
+
+/* Implication intro: with goal `A ==> B` where `e` is A (modulo the
+ * definitions in scope), hypothesize `e` and prove B. On any other goal
+ * the step is refused and the body keeps the goal; `have` introduces a
+ * fact on any goal. A hole for `e` assumes nothing yet, so the goal
+ * passes through unmarked, as for `have`. */
+and check_assume = (~step, ~statics, ~ctx, ~id, incoming, e, name, body) => {
+  let consequent =
+    switch (Option.bind(incoming, ~f=ProofRule.implication)) {
+    | Some((a, b))
+        when
+          Exp.fast_equal(a, e)
+          || MatchExp.equal_modulo(~defs=SemanticCtx.get_env(ctx), a, e) =>
+      Some(b)
+    | Some(_)
+    | None => None
+    };
+  switch (consequent) {
+  | Some(b) =>
+    /* The hypothesis shadows any enclosing one of the same name. A name
+     * that isn't a single variable (a hole while editing) binds nothing. */
+    let body_ctx =
+      switch (Pat.bound_vars(name)) {
+      | [h] => SemanticCtx.add_hypothesis(ctx, h, e) |> fst
+      | _ => ctx
+      };
+    let (_, m) = check(~step, ~statics, ~ctx=body_ctx, Some(b), body);
+    /* Assuming the goal's antecedent proves the implication once the
+     * body proves its consequent, so the block steps to `true` as a split
+     * does, and an unfinished body is caught as an open case is
+     * (`ProofMap.cases_closed`). Its body's result would not equal the
+     * implication: in a focus it would replace it. */
+    let outgoing = Some(Exp.temp(Atom(Bool(true))));
+    (outgoing, record(~ctx, id, incoming, outgoing, m));
+  | None =>
+    let marks =
+      is_hole(e)
+        ? [] : [ProofMark.ExpectedImplicationGoal({assumption: e})];
+    check_subgoal(
+      ~step,
+      ~statics,
+      ~ctx,
+      ~id,
+      ~marks,
+      incoming,
+      incoming,
+      body,
+    );
+  };
+}
+
+/* `have <exp> proof <subproof> => <body>`, the cut rule. With incoming
+ * goal `G` it incurs two obligations, both recorded on the have's own
+ * node, as a two-condition axiom would:
+ *
+ *   1. prove `<exp>` in the enclosing scope (if the subproof could cite
+ *      the have's own hypothesis, `have P proof <cite P> => ...` would
+ *      prove anything);
+ *   2. prove `G` in the scope extended with `<exp>`, named `have` unless
+ *      the have names it.
+ *
+ * Obligation 1 is dropped when the subproof reaches `true` with a clean
+ * subtree, obligation 2 when the body does. An open premise is a Pending
+ * obligation, not a broken step, so the form has no marks.
+ *
+ * Obligation 1 can also be discharged like any other, so an
+ * already-known `<exp>` needs no subproof. Obligation 2 can't: its scope
+ * contains the new `have` hypothesis, and lookup would discharge it
+ * whenever `G` equals `<exp>`, trivially.
+ *
+ * The hypothesis is installed whether or not the subproof is finished,
+ * so obligations incurred by steps inside the body can discharge against
+ * it by lookup.
+ *
+ * The outgoing is the body's, so obligation 2 is Pending exactly when
+ * the have's own outgoing is not a clean `true`, i.e. when
+ * `full_status_of_proof` already reads Incomplete; a pending second
+ * premise never reads as ProvenModulo. The one shape this misreports is
+ * `Seq(Have(...), tail)` with the goal closed in the tail, which is
+ * outside the have's scope anyway and which the stepper never writes. */
+and check_have = (~step, ~statics, ~ctx, ~id, incoming, e, name, sub, body) => {
+  let proves = (out, m, p) =>
+    is_true(out)
+    && ProofMap.proof_is_clean(m, p)
+    && ProofMap.cases_closed(m, p);
+  let (out_sub, m_sub) = check(~step, ~statics, ~ctx, Some(e), sub);
+  let sub_obligations =
+    proves(out_sub, m_sub, sub)
+      ? []
+      : [Discharge.obligation(~step, ~ctx, ~origin=id, ~kind=Premise, e)];
+  let (body_ctx, _) =
+    SemanticCtx.add_hypothesis(ctx, name_or(~default="have", name), e);
+  let (out_body, m_body) =
+    check(~step, ~statics, ~ctx=body_ctx, incoming, body);
+  /* In the extended scope, so the panel's local context for this row
+   * shows the `have` hypothesis. */
+  let body_obligations =
+    switch (incoming) {
+    | Some(goal) when !proves(out_body, m_body, body) => [
+        Obligation.{
+          origin: id,
+          kind: Premise,
+          bindings: SemanticCtx.get_ctx(body_ctx).entries,
+          goal,
+          discharge: Pending,
+        },
+      ]
+    | Some(_)
+    | None => []
+    };
+  (
+    out_body,
+    record(
+      ~ctx,
+      ~obligations=sub_obligations @ body_obligations,
+      id,
+      incoming,
+      out_body,
+      ProofMap.union(m_sub, m_body),
+    ),
+  );
+}
+
+/* Re-quantify an already-peeled binder x: with incoming goal G, the
+ * body's incoming goal is `forall x -> G`. Soundness: `forall x -> G`
+ * denoting true entails G at the ambient x.
+ *
+ * Capture: inside the body, every fact whose statement mentions x
+ * (assume-hypotheses) is about the
+ * old x, so those entries are removed from the body's scope. One filter
+ * over the theorem namespace covers both `Discharge.lookup` and rule
+ * lookup (`ProofCtx.of_theorem_ctx`); `is_captured` would cover only rule
+ * lookup, and only once the body re-peels the binder. The test is free
+ * occurrence (`ProofRule.mentions_any`), so a lemma `forall x -> ...`
+ * that binds its own x stays available. */
+and check_generalize = (~step, ~statics, ~ctx, ~id, incoming, e, body) => {
+  /* Every variable in scope, the proof's binders included, is in the env. */
+  let in_scope =
+    ProofSyntax.exp_to_name(e)
+    |> OptUtil.filter(x =>
+         Option.is_some(Environment.lookup(SemanticCtx.get_env(ctx), x))
+       );
+  switch (incoming, in_scope) {
+  | (None, _) =>
+    pass_through(
+      ~step,
+      ~statics,
+      ~ctx,
+      ~id,
+      ~marks=[ProofMark.MissingIncoming],
+      None,
+      body,
+    )
+  | (Some(_), None) when is_hole(e) =>
+    pass_through(~step, ~statics, ~ctx, ~id, ~marks=[], incoming, body)
+  /* The argument isn't a bare in-scope variable. */
+  | (Some(_), None) =>
+    pass_through(
+      ~step,
+      ~statics,
+      ~ctx,
+      ~id,
+      ~marks=[ProofMark.MalformedGeneralize],
+      incoming,
+      body,
+    )
+  | (Some(goal), Some(x)) =>
+    /* The binder keeps x's type, so the body's re-peel binds x as it was
+     * bound, and an `algebra` step can still verify arithmetic on it. */
+    let binder =
+      switch (Ctx.lookup_var(SemanticCtx.get_ctx(ctx), x)) {
+      | Some({typ: {term: Unknown(_), _}, _})
+      | None => Pat.fresh(Var(x))
+      | Some({typ, _}) => Pat.fresh(Asc(Pat.fresh(Var(x)), typ))
+      };
+    let subgoal = Exp.fresh(Forall(binder, goal));
+    /* x's own binder entry stays: it is inert once no fact mentions it
+     * (its env binding is the identity `x ↦ Var(x)`), and the body's
+     * re-peel of the new binder rebinds it anyway. */
+    let body_ctx = forget_facts_mentioning([x], ctx);
+    check_subgoal(
+      ~step,
+      ~statics,
+      ~ctx,
+      ~body_ctx,
+      ~id,
+      incoming,
+      Some(subgoal),
+      body,
+    );
+  };
+}
+
+/* Move an in-scope fact back into the goal, the inverse of assume's
+ * implication intro. With incoming goal `G` and an in-scope fact `F`
+ * matching the cited argument, the body's incoming goal is `F ==> G`.
+ *
+ * No obligation: `F` holds in this scope, so under the Kleene reading
+ * `F ==> G` denotes exactly what `G` denotes. The step only moves a fact
+ * from the context into the goal, where eval and rewrite steps can
+ * compute with it.
+ *
+ * The fact stays in scope and citable (by lookup and, through the
+ * boolean reading, as a rewrite rule). That is what makes the ex falso
+ * idiom work: revert the contradictory fact, rewrite it with other facts
+ * until the antecedent evaluates to `false`, and
+ * `false ==> G` evaluates to `true`.
+ *
+ * With `with x = v`, the antecedent is the fact instantiated at `v`.
+ * Sound for the same reason, once `v` passes the instantiation gate as a
+ * matched instantiation would at an axiom step: `forall x -> F(x)` holds
+ * in this scope, so `F(v)` does, so `F(v) ==> G` denotes what `G`
+ * denotes.
+ *
+ * The fact is found by `cited_fact`, so the cited expression must name
+ * it as it stands. A failure marks the step and passes the goal
+ * through. */
+and check_revert =
+    (~step, ~statics, ~ctx, ~id, incoming, e, instantiation, body) => {
+  open Result.Syntax;
+  let instantiate = (fact, (var, inst)) => {
+    let* x =
+      ProofSyntax.exp_to_name(var)
+      |> Result.of_option(
+           ~error=ProofMark.RevertFactNotQuantified({var: "?"}),
+         );
+    let* instantiated =
+      ProofRule.instantiate_binder(x, inst, fact)
+      |> Result.of_option(~error=ProofMark.RevertFactNotQuantified({var: x}));
+    switch (Gate.instantiations(~statics, ~ctx, [(x, inst)])) {
+    | Error(var) =>
+      Error(
+        ProofMark.PossiblyDivergentInstantiation({
+          equality: x,
+          var,
+        }),
+      )
+    | Ok(conditions) =>
+      Ok((
+        instantiated,
+        List.map(
+          ~f=Discharge.obligation(~step, ~ctx, ~origin=id, ~kind=Definedness),
+          conditions,
+        ),
+      ))
+    };
   };
+  let fail = mark =>
+    pass_through(~step, ~statics, ~ctx, ~id, ~marks=[mark], incoming, body);
+  switch (incoming, cited_fact(~ctx, e)) {
+  | (None, _) => fail(ProofMark.MissingIncoming)
+  | (Some(_), Error(_)) when is_hole(e) =>
+    pass_through(~step, ~statics, ~ctx, ~id, ~marks=[], incoming, body)
+  | (Some(_), Error(mark)) => fail(mark)
+  | (Some(goal), Ok(fact)) =>
+    let antecedent =
+      switch (instantiation) {
+      | None => Ok((fact, []))
+      | Some(instantiation) => instantiate(fact, instantiation)
+      };
+    switch (antecedent) {
+    | Error(mark) => fail(mark)
+    | Ok((antecedent, obligations)) =>
+      check_subgoal(
+        ~step,
+        ~statics,
+        ~ctx,
+        ~id,
+        ~obligations,
+        incoming,
+        Some(Exp.fresh(BinOp(Bool(Implies), antecedent, goal))),
+        body,
+      )
+    };
+  };
+}
+
+/* `alias <name> = <fact> => <body>` names a fact after the fact.
+ * Facts with the same name shadow, so a nested `assume h` hides the
+ * enclosing one's `h`; this resolves `<fact>` as `revert`
+ * does and installs the same proposition again under `<name>` for the
+ * body's scope.
+ *
+ * Nothing new is assumed, so there is no obligation, and the outgoing is
+ * the body's. An unresolvable fact gets the mark `revert` would give it,
+ * and the body is checked against the unchanged goal. A hole or compound
+ * pattern in the name slot names nothing, so the step is then a no-op
+ * rather than a broken one. */
+and check_alias = (~step, ~statics, ~ctx, ~id, incoming, x, e, body) => {
+  switch (cited_fact(~ctx, e), Pat.bound_vars(x)) {
+  | (Error(mark), _) =>
+    pass_through(~step, ~statics, ~ctx, ~id, ~marks=[mark], incoming, body)
+  | (Ok(fact), names) =>
+    let body_ctx =
+      switch (names) {
+      | [h] => SemanticCtx.add_hypothesis(ctx, h, fact) |> fst
+      | _ => ctx
+      };
+    let (out_body, m) =
+      check(~step, ~statics, ~ctx=body_ctx, incoming, body);
+    (out_body, record(~ctx, id, incoming, out_body, m));
+  };
+};
```

</details>

<details open>
<summary><code>src/language/proof/ProofRule.re</code> · instantiate_binder: `revert F with x = e` substitutes `e` for the `forall x` in the fact.</summary>

<!-- changetour:hunk file="src/language/proof/ProofRule.re" summary="instantiate_binder: `revert F with x = e` substitutes `e` for the `forall x` in the fact." baseBlob="14695222130be1edf8b64636dd56a6b4ae8dbc09" -->

```diff
@@ -85,6 +85,32 @@ let conclusion_exp = (rule: t): Exp.t =>
   | Other(e) => e
   };
 
+// Instantiating a binder
+
+/* Eliminate the quantifier over `x` in a proposition by substituting
+ * `e` for it, the semantics of `revert <fact> with x = e`:
+ *
+ *   `forall x -> B`            ↦  `B[x := e]`
+ *
+ * Binders quantified outside `x` stay in place. `None` when no binder in
+ * the prefix is named `x`. */
+let rec instantiate_binder = (x: Var.t, e: Exp.t, prop: Exp.t): option(Exp.t) => {
+  let subst = (body: Exp.t) =>
+    Substitution.in_exp(Environment.of_bindings([(x, e)]), body);
+  switch (prop |> Exp.term_of) {
+  | Parens(inner) => instantiate_binder(x, e, inner)
+  | Forall(pat, body) =>
+    switch (ProofSyntax.pat_to_name(pat)) {
+    | Some(actual) when String.equal(actual, x) => Some(subst(body))
+    | Some(_)
+    | None =>
+      instantiate_binder(x, e, body)
+      |> Option.map(~f=b => Exp.fresh(Forall(pat, b)))
+    }
+  | _ => None
+  };
+};
+
 /* The boolean reading.
  *
  * A rule that holds says its conclusion denotes `true`, so a boolean
```

</details>

A successful `assume` steps to `true` immediately, as a split does, because its body proves a different goal and in a focus that body's result would wrongly replace the implication. That makes an unfinished body look finished, so the proof status also checks `cases_closed`, which requires every such body to reach `true`.

<details open>
<summary><code>src/language/dynamics/state/ProofMap.re</code> · cases_closed: a proof is proven only when every `assume` that stepped to `true` has a body that reaches `true`.</summary>

<!-- changetour:hunk file="src/language/dynamics/state/ProofMap.re" summary="cases_closed: a proof is proven only when every `assume` that stepped to `true` has a body that reaches `true`." baseBlob="a807779a1f943192d7640764c37f5a54e5458114" -->

```diff
@@ -65,20 +66,46 @@ let outgoing_is = (b: bool, pm: t, proof: Proof.t): bool =>
   | None => false
   };
 
+/* The body of every `assume` that steps to `true` reaches `true`. An
+ * `assume` of the goal's antecedent steps to `true` before its body is
+ * finished. */
+let rec cases_closed = (pm: t, proof: Proof.t): bool =>
+  (
+    switch (proof.term) {
+    | Assume(_, _, body) =>
+      !outgoing_is(true, pm, proof) || outgoing_is(true, pm, body)
+    | Invalid(_)
+    | EmptyHole
+    | MultiHole(_)
+    | Seq(_)
+    | Parens(_)
+    | AxiomStep(_)
+    | EvalStep
+    | Focus(_)
+    | Forall(_)
+    | Alias(_)
+    | Generalize(_)
+    | Revert(_)
+    | Have(_) => true
+    }
+  )
+  && List.for_all(~f=cases_closed(pm), Proof.children(proof));
+
 /* UI status derived from a proof map for a given proof term:
  * - `Some(true)` (proven) iff the proof's outgoing expression is the
- *   literal `true` and no step in the proof is broken.
+ *   literal `true`, no step in the proof is broken and every `assume`
+ *   body reaches `true`.
  * - `Some(false)` (disproven) iff the proof's outgoing expression is the
  *   literal `false` and no step in the proof is broken.
- * - `None` otherwise — incomplete proofs (holes),
+ * - `None` otherwise — incomplete proofs (holes, open `assume` bodies),
  *   broken steps (marks in the subtree), or any other non-boolean
  *   outgoing. A
  *   concrete-but-incorrect proof is not a disproof.
  *
  * Mirrors the stepper's expression-validity convention
  * (`true` / `false` / unknown). */
 let status_of_proof = (pm: t, proof: Proof.t): option(bool) =>
-  if (!proof_is_clean(pm, proof)) {
+  if (!proof_is_clean(pm, proof) || !cases_closed(pm, proof)) {
     None;
   } else if (outgoing_is(true, pm, proof)) {
     Some(true);
```

</details>

<details open>
<summary><code>src/language/dynamics/state/ProofMap.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/state/ProofMap.re" baseBlob="a807779a1f943192d7640764c37f5a54e5458114" -->

```diff
@@ -15,7 +15,7 @@ type entry = {
   auto_outgoing: list((Exp.t, string)),
   outgoing: option(Exp.t),
   marks: list(ProofMark.t),
-  /* Obligations incurred by this step (e.g. a cited rule's premises),
+  /* Obligations incurred by this step (e.g. an `assume`'s hypothesis),
    * with their discharge provenance. Empty for most steps. */
   obligations: list(Obligation.t),
   /* The scope the checker checked this step in: the variables and facts
```

</details>

<details open>
<summary><code>src/language/dynamics/state/ProofMap.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/state/ProofMap.re" baseBlob="a807779a1f943192d7640764c37f5a54e5458114" -->

```diff
@@ -50,7 +50,8 @@ let error_ids = (pm: t): list(Id.t) =>
  * produced proof map into the accumulated state. */
 let union = (a: t, b: t): t => Id.Map.union((_id, _l, r) => Some(r), a, b);
 
-/* No entry in the proof's subtree carries a mark. The checker passes the goal through a failed step unchanged
+/* No entry in the proof's subtree carries a mark, a `have`'s subproof
+ * included. The checker passes the goal through a failed step unchanged
  * (`ProofCheck.check`), so a `true` outgoing goal alone doesn't mean the
  * proof holds. */
 let rec proof_is_clean = (pm: t, proof: Proof.t): bool =>
```

</details>

The new marks and their messages cover the ways a form can fail to act on the goal. They are the user-facing errors listed in the PR.

<details open>
<summary><code>src/language/proof/ProofMark.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofMark.re" baseBlob="174d88f1688617ee4a311850084d026910f6d51b" -->

```diff
@@ -38,15 +38,18 @@ type t =
    * of its binders unassigned, so the rewrite would bring them into the
    * goal free. */
   | UnderdeterminedInstantiation({equality: string})
-  /* Axiom: a `with <var> = <exp>` clause named something that is not a
-   * binder of the cited rule. The goal passes through, as with the other
-   * citation marks.
+  /* Axiom / revert: a `with <var> = <exp>` clause named something that
+   * is not a binder of the cited rule (axiom) or of the reverted fact
+   * (revert). The goal passes through, as with the other citation marks.
    * `var` is the offending name, or "?" for a non-variable slot. */
   | UnknownInstantiationVar({
       equality: string,
       var: string,
     })
-  /* Axiom: a metavariable instantiation could not be shown
+  /* Revert: a `with` clause was supplied but the in-scope fact has no
+   * `forall` to eliminate. */
+  | RevertFactNotQuantified({var: string})
+  /* Axiom / revert: a metavariable instantiation could not be shown
    * structurally total (Totality.check). Divergence is ⊥, which no
    * boolean obligation can rule out. `var` is the rule metavariable whose
    * instantiation failed. */
```

</details>

<details open>
<summary><code>src/language/proof/ProofMark.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofMark.re" baseBlob="174d88f1688617ee4a311850084d026910f6d51b" -->

```diff
@@ -64,9 +67,17 @@ type t =
   | NothingToStep
   /* Forall: incoming goal isn't a `forall`/`fun`-binder. */
   | ExpectedForallGoal
+  /* Assume: incoming goal isn't `<assumption> ==> ...`. */
+  | ExpectedImplicationGoal({assumption: Exp.t})
   /* Forall: the name the binder gives the variable is also free in the
    * goal it would be put around, so it would capture that use. */
-  | BinderCaptures({var: string});
+  | BinderCaptures({var: string})
+  /* Generalize: the argument isn't a bare in-scope variable (a peeled
+   * binder that can be re-quantified). */
+  | MalformedGeneralize
+  /* Revert: no in-scope fact matches the reverted expression. Less
+   * urgent than a broken axiom citation. */
+  | UnknownFactReverted;
 
 let compare = (a: t, b: t): int =>
   Int.compare(Variants.to_rank(a), Variants.to_rank(b));
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/ProofMarkView.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/ProofMarkView.re" baseBlob="f1e97fa449a126655b1ada2e93420015ec404bda" -->

```diff
@@ -118,13 +118,25 @@ let message = (~globals, m: ProofMark.t): list(Node.t) => {
       ),
     ]
   | ExpectedForallGoal => [text("Expected a `forall` goal here.")]
+  | ExpectedImplicationGoal({assumption}) => [
+      text("`assume` needs a goal of the form "),
+      view_exp_box(assumption),
+      text(" ==> …. Use `have` to add a fact to any goal."),
+    ]
   | BinderCaptures({var}) => [
       text(
         "`" ++ var ++ "` is already used in the goal. Choose another name.",
       ),
     ]
+  | MalformedGeneralize => [
+      text("`generalize` expects a bare in-scope variable."),
+    ]
+  | UnknownFactReverted => [text("No fact in scope matches this `revert`.")]
   | UnknownInstantiationVar({equality, var}) => [
       text("`" ++ var ++ "` is not a binder of `" ++ equality ++ "`."),
     ]
+  | RevertFactNotQuantified({var}) => [
+      text("The reverted fact is not quantified over `" ++ var ++ "`."),
+    ]
   };
 };
```

</details>

Each form has a test file. The `have` tests include the guard against a subproof citing its own fact. The `generalize` tests prove a theorem with a quantified induction hypothesis and check that the unquantified one falls short. The `revert` tests derive ex falso from two contradictory assumptions. Proof-map tests check that `assume` only introduces an implication and that an unfinished body keeps the proof incomplete.

<details>
<summary><code>test/evaluator/Test_Have.re</code> · have tests: proven and pending subproofs, citing the fact from the body, no self-citation, round-trip.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Have.re" summary="have tests: proven and pending subproofs, citing the fact from the body, no self-citation, round-trip." baseBlob="baca5a836c07097b170de64d48a1ac46456a8315" -->

```diff
@@ -0,0 +1,388 @@
+open Alcotest;
+open Language;
+open Test_Evaluator_Prelude;
+open Test_ProofMap.Harness;
+open Poly;
+
+/* The `have` proof form, `have <exp> proof <subproof> => <body>`: the
+ * cut rule, and the obligations panel's "prove here" exit.
+ *
+ * Semantics under test (`ProofCheck.check_have`). Have is a two-premise
+ * rule: with incoming goal G it incurs two obligations on its own node,
+ * one per premise, each retired by its own attached proof.
+ *   - premise 1's goal is <exp>, checked in the enclosing scope (it
+ *     can't cite the have's own hypothesis). Dropped when the subproof
+ *     closes it (`true`, clean subtree); otherwise it is discharged if it
+ *     can be, so an already-known <exp> goes Remote/Evaluated with no
+ *     subproof written;
+ *   - premise 2's goal is G, in the scope extended with <exp> under the
+ *     name "have". Dropped when the body closes it; otherwise Pending,
+ *     never discharged by lookup, which would trivially succeed against
+ *     the new `have` whenever G equals <exp>;
+ *   - that hypothesis is installed whether or not the subproof is done,
+ *     so an obligation incurred by a step inside the body discharges
+ *     Remote by lookup as soon as the wrapper is written;
+ *   - outgoing is the body's, and mark-free: an open premise is an
+ *     incomplete proof, not a broken step. */
+
+let int_check = (msg, expected, actual) =>
+  Alcotest.check(Alcotest.int, msg, expected, actual);
+
+let bool_check = (msg, expected, actual) =>
+  Alcotest.check(Alcotest.bool, msg, expected, actual);
+
+let dump_obligations = (obs: list(Obligation.t)): string =>
+  obs
+  |> List.map(~f=(ob: Obligation.t) =>
+       "  "
+       ++ String.map(~f=c => c == '\n' ? ' ' : c, print_exp(ob.goal))
+       ++ " -> "
+       ++ Obligation.show_discharge(ob.discharge)
+     )
+  |> String.concat(~sep="\n");
+
+/* The shared shape: a theorem whose statement leaves `x` unrestricted, so
+ * a `have` about `x` has an open goal, which closed evaluation can't
+ * discharge. That is what makes the difference between a
+ * proven and an unproven subproof visible in the obligation list. */
+let with_have = (subproof: string): string =>
+  "theorem t = forall x: Int -> x == x proof have x == x proof "
+  ++ subproof
+  ++ " => from x == x do rewrite refl end end in t";
+
+/* --- 1. a proven subproof discharges the have's obligation ----------- */
+
+let test_proven_subproof_discharges = () => {
+  let (pm, proof) = run(with_have("from x == x do rewrite refl end end"));
+  let obs = ProofMap.obligations_of_proof(pm, proof);
+  if (obs != []) {
+    Alcotest.fail(
+      "a proven `have` subproof should leave NO obligation, got:\n"
+      ++ dump_obligations(obs),
+    );
+  };
+  check_mark_free("have with a proven subproof", pm, proof);
+  bool_check(
+    "the theorem is plain Proven",
+    true,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
+  );
+};
+
+/* --- 2. an incomplete subproof leaves the obligation pending --------- */
+
+let test_incomplete_subproof_pending = () => {
+  let (pm, proof) = run(with_have("?"));
+  let obs = ProofMap.obligations_of_proof(pm, proof);
+  int_check(
+    "exactly one obligation — the have's own:\n" ++ dump_obligations(obs),
+    1,
+    List.length(obs),
+  );
+  bool_check(
+    "and it is pending:\n" ++ dump_obligations(obs),
+    true,
+    List.for_all(~f=Obligation.is_pending, obs),
+  );
+  /* Mark-free: an unfinished subproof is an incomplete proof, not a
+   * broken step. */
+  check_mark_free("have with a hole subproof", pm, proof);
+  /* The goal reached `true` granted the pending obligation. */
+  bool_check(
+    "status is ProvenModulo",
+    true,
+    switch (ProofMap.full_status_of_proof(pm, proof)) {
+    | ProvenModulo(_) => true
+    | Proven
+    | Refuted
+    | Incomplete => false
+    },
+  );
+};
+
+/* --- 3. the hypothesis is citable from the body ---------------------- */
+
+/* The point of the "prove here" action: an obligation incurred inside the
+ * body discharges against the have's hypothesis by lookup even while
+ * the subproof is still a hole. `8 / z` in the goal makes the axiom step
+ * incur `z != 0`, and nothing else in scope covers it. */
+let citable_src = {|theorem t = forall z: Int -> 8 / z == 8 / z
+proof have z != 0 proof ? => from 8 / z == 8 / z do rewrite refl end end
+in t|};
+
+let test_hypothesis_citable_in_body = () => {
+  let (pm, proof) = run(citable_src);
+  let obs = ProofMap.obligations_of_proof(pm, proof);
+  let dump = dump_obligations(obs);
+  /* Two obligations: the body's `z != 0` (Remote, against the have) and
+   * the have's own `z != 0` (Pending, until the subproof is written). */
+  int_check("two obligations:\n" ++ dump, 2, List.length(obs));
+  let remotes =
+    List.filter(
+      ~f=
+        (ob: Obligation.t) =>
+          switch (ob.discharge) {
+          | Remote(_) => true
+          | _ => false
+          },
+      obs,
+    );
+  int_check(
+    "the body's obligation is discharged Remote:\n" ++ dump,
+    1,
+    List.length(remotes),
+  );
+  /* The receipt names the hypothesis the checker installed. */
+  switch (remotes) {
+  | [ob] =>
+    switch (Obligation.remote_fact(ob)) {
+    | Some((name, _)) =>
+      bool_check(
+        "receipt names a `have` hypothesis, got " ++ name,
+        true,
+        String.length(name) >= 4
+        && String.sub(name, ~pos=0, ~len=4) == "have",
+      )
+    | None => Alcotest.fail("Remote discharge with no recoverable receipt")
+    }
+  | _ => ()
+  };
+  int_check(
+    "the have itself still carries one pending obligation:\n" ++ dump,
+    1,
+    List.length(List.filter(~f=Obligation.is_pending, obs)),
+  );
+  check_mark_free("have citable in body", pm, proof);
+};
+
+/* --- 4. the subproof may not cite the have's own hypothesis ---------- */
+
+/* Soundness guard: were the subproof checked in the extended scope, `have
+ * P proof <cite P> => ...` would prove anything. The subproof is checked
+ * in the enclosing scope, so citing `have` there is an unknown fact. */
+let self_cite_src = {|theorem t = forall x: Int -> x == x
+proof have x == 1 proof from x do rewrite have end end => from x == x do rewrite refl end end
+in t|};
+
+let test_subproof_cannot_self_cite = () => {
+  let (pm, proof) = run(self_cite_src);
+  bool_check(
+    "citing the have's own hypothesis inside its subproof does not prove it",
+    false,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
+  );
+  let obs = ProofMap.obligations_of_proof(pm, proof);
+  bool_check(
+    "the have's obligation is still pending:\n" ++ dump_obligations(obs),
+    true,
+    List.exists(~f=Obligation.is_pending, obs),
+  );
+};
+
+/* --- 5. round-trip: the form survives print/parse -------------------- */
+
+let test_form_roundtrips = () => {
+  let src = with_have("?");
+  let printed = print_exp(parse_exp(src));
+  bool_check(
+    "printed program still contains the have form: " ++ printed,
+    true,
+    contains(printed, "have"),
+  );
+  /* Re-parsing the printed text yields the same proof term. */
+  let p1 = proof_of(parse_exp(src));
+  let p2 = proof_of(parse_exp(printed));
+  bool_check(
+    "reparse is proof-equal:\n" ++ printed,
+    true,
+    Proof.fast_equal(p1, p2),
+  );
+};
+
+let split_probe_src = {|theorem t = forall z: Int -> 8 / z == 8 / z
+proof cases z != 0 | true => from 8 / z == 8 / z do rewrite refl end end | false => ? end
+in t|};
+
+/* The (first) `have` node in a proof term. The theorem's proof root is
+ * not necessarily the have itself (binder peeling, `;` chains), and the
+ * obligation's `origin` is the have's own rep_id. */
+let rec find_have = (p: Proof.t): option(Proof.t) =>
+  switch (p.term) {
+  | Have(_, _, _, _) => Some(p)
+  | Seq(a, b) =>
+    switch (find_have(a)) {
+    | Some(_) as r => r
+    | None => find_have(b)
+    }
+  | Forall(_, b)
+  | Assume(_, _, b)
+  | Alias(_, _, b)
+  | Generalize(_, b)
+  | Revert(_, _, b)
+  | Parens(b) => find_have(b)
+  | EmptyHole
+  | Invalid(_)
+  | MultiHole(_)
+  | AxiomStep(_)
+  | EvalStep => None
+  | Focus({body, _}) => find_have(body)
+  };
+
+/* --- 6. both premises open: two obligations on the have node --------- */
+
+/* Have is a two-premise rule, so `have P proof ? => ?` on goal G carries
+ * both premises as obligations of the have step itself, not only as
+ * nested proof incompleteness. `P` here is `x == 2`, which is neither in
+ * the theorem's context nor closed, so neither lookup nor closed
+ * evaluation can discharge premise 1. */
+let two_holes_src = {|theorem t = forall x: Int -> x == x
+proof have x == 2 proof ? => ?
+in t|};
+
+let test_two_open_premises = () => {
+  let (pm, proof) = run(two_holes_src);
+  let obs = ProofMap.obligations_of_proof(pm, proof);
+  let dump = dump_obligations(obs);
+  int_check(
+    "two obligations, one per premise:\n" ++ dump,
+    2,
+    List.length(obs),
+  );
+  /* Both are recorded on the have node, so the obligations panel groups
+   * them under this step, as it does a two-condition axiom's. */
+  let have_id =
+    switch (find_have(proof)) {
+    | Some(h) => Proof.rep_id(h)
+    | None => Alcotest.fail("no `have` node in the proof term")
+    };
+  bool_check(
+    "both obligations originate at the have step:\n" ++ dump,
+    true,
+    List.for_all(
+      ~f=(ob: Obligation.t) => Id.compare(ob.origin, have_id) == 0,
+      obs,
+    ),
+  );
+  bool_check(
+    "both are pending:\n" ++ dump,
+    true,
+    List.for_all(~f=Obligation.is_pending, obs),
+  );
+  /* Premise 1 is `<exp>`; premise 2 is the outer goal. */
+  bool_check(
+    "one obligation is the proposition:\n" ++ dump,
+    true,
+    List.exists(
+      ~f=
+        (ob: Obligation.t) =>
+          Exp.fast_equal(ob.goal, elaborated_exp("x == 2")),
+      obs,
+    ),
+  );
+  bool_check(
+    "the other is the incoming goal:\n" ++ dump,
+    true,
+    List.exists(
+      ~f=
+        (ob: Obligation.t) =>
+          Exp.fast_equal(ob.goal, elaborated_exp("x == x")),
+      obs,
+    ),
+  );
+  /* Premise 2's local context is the extended one: the panel must show
+   * the `have` hypothesis the premise is allowed to use. */
+  switch (
+    List.find(
+      ~f=
+        (ob: Obligation.t) =>
+          Exp.fast_equal(ob.goal, elaborated_exp("x == x")),
+      obs,
+    )
+  ) {
+  | Some(ob) =>
+    bool_check(
+      "the body premise's bindings carry the `have` hypothesis",
+      true,
+      List.exists(
+        ~f=
+          (e: Ctx.entry) =>
+            switch (e) {
+            | TheoremEntry({name, _}) => name == "have"
+            | _ => false
+            },
+        ob.bindings,
+      ),
+    )
+  | None => ()
+  };
+  check_mark_free("have with two hole premises", pm, proof);
+  /* Not ProvenModulo: with the body open the goal never reaches `true`,
+   * so a pending second premise cannot masquerade as "proven modulo". */
+  bool_check(
+    "status is Incomplete",
+    true,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Incomplete,
+  );
+};
+
+/* An open body premise with a closed subproof still leaves premise 2. */
+let test_body_premise_alone = () => {
+  let (pm, proof) =
+    run(
+      {|theorem t = forall x: Int -> x == x
+proof have 1 == 1 proof from 1 == 1 do rewrite refl end end => ?
+in t|},
+    );
+  let obs = ProofMap.obligations_of_proof(pm, proof);
+  let dump = dump_obligations(obs);
+  int_check("only the body premise remains:\n" ++ dump, 1, List.length(obs));
+  bool_check(
+    "and it is the incoming goal:\n" ++ dump,
+    true,
+    switch (obs) {
+    | [ob] => Exp.fast_equal(ob.goal, elaborated_exp("x == x"))
+    | _ => false
+    },
+  );
+};
+
+let tests = (
+  "Evaluator.Have",
+  [
+    test_case(
+      "proven subproof discharges the obligation",
+      `Quick,
+      test_proven_subproof_discharges,
+    ),
+    test_case(
+      "two open premises are two obligations on the have",
+      `Quick,
+      test_two_open_premises,
+    ),
+    test_case(
+      "a closed subproof still leaves the body premise",
+      `Quick,
+      test_body_premise_alone,
+    ),
+    test_case(
+      "incomplete subproof leaves it pending",
+      `Quick,
+      test_incomplete_subproof_pending,
+    ),
+    test_case(
+      "hypothesis is citable in the body",
+      `Quick,
+      test_hypothesis_citable_in_body,
+    ),
+    test_case(
+      "subproof cannot cite the have itself",
+      `Quick,
+      test_subproof_cannot_self_cite,
+    ),
+    test_case(
+      "form round-trips through the printer",
+      `Quick,
+      test_form_roundtrips,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_Generalize.re</code> · generalize tests: the re-quantified goal, facts about the old variable leaving scope, and a quantified hypothesis end to end.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Generalize.re" summary="generalize tests: the re-quantified goal, facts about the old variable leaving scope, and a quantified hypothesis end to end." baseBlob="584c58c0e24b71a244067e2ac5caf35c3e1e1729" -->

```diff
@@ -0,0 +1,253 @@
+open Alcotest;
+open Language;
+open Test_ProofMap.Harness;
+
+/* The `generalize` proof step.
+ *
+ * `generalize x => body` re-quantifies an already-peeled binder: the
+ * body's incoming goal is `forall x -> G`, every fact mentioning the old x
+ * is removed from the body's scope (capture soundness), and the node's
+ * outgoing is `true` only when the body proves the re-quantified goal.
+ * The payoff is forall-quantified inductive hypotheses. */
+
+/* The immediate body of a `generalize` node (the sub-proof that sees the
+ * re-quantified goal). */
+let generalize_body = (p: Proof.t): Proof.t =>
+  switch (p.term) {
+  | Generalize(_, body) => body
+  | _ => Alcotest.fail("expected the proof to be a generalize node")
+  };
+
+let is_forall = (e: Exp.t): bool =>
+  switch (e |> Exp.term_of) {
+  | Forall(_, _) => true
+  | _ => false
+  };
+
+/* --- 1. Mechanics ------------------------------------------------------ */
+
+/* Inside `generalize y` the goal is the re-quantified
+ * `forall y -> x + y == y + x`; re-peel it and close by rewrite + refl.
+ * The theorem is fully Proven. */
+let test_mechanics_requantified_goal = () => {
+  let src = {|theorem t = forall x -> forall y -> x + y == y + x proof generalize y => forall y => from x + y do algebra y + x end end; from y + x == y + x do rewrite refl end end in t|};
+  let (pm, proof) = run(src);
+  let body = generalize_body(proof);
+  let body_goal = incoming_of(pm, body);
+  Alcotest.check(
+    Alcotest.bool,
+    "the body's incoming goal is a plain forall",
+    true,
+    is_forall(body_goal),
+  );
+  check_exp(
+    "the body's incoming goal re-quantifies y",
+    "forall y -> x + y == y + x",
+    body_goal,
+  );
+  check_status("theorem is fully Proven", ProofMap.Proven, pm, proof);
+};
+
+/* --- 2. Capture -------------------------------------------------------- */
+
+/* A hypothesis about x must become unavailable inside `generalize x`:
+ * citing it fails with the ordinary unknown-equality behavior. */
+let test_captured_hypothesis_not_citable = () => {
+  let src = {|theorem t = forall x -> x == 1 ==> x == 1 proof assume h = x == 1 => generalize x => forall x => from x do rewrite h end end in t|};
+  let (pm, proof) = run(src);
+  Alcotest.check(
+    Alcotest.bool,
+    "citing the captured assume-fact is UnknownEquality",
+    true,
+    has_mark_kind(
+      pm,
+      proof,
+      fun
+      | ProofMark.UnknownEquality(_) => true
+      | _ => false,
+    ),
+  );
+  Alcotest.check(
+    Alcotest.option(bool),
+    "the theorem is not proven",
+    None,
+    ProofMap.status_of_proof(pm, proof),
+  );
+};
+
+/* An obligation identical to the captured fact must stay Pending inside
+ * the generalize, since lookup can't see the removed fact; the same
+ * program without `generalize` discharges it Remote. */
+let test_captured_fact_does_not_discharge = () => {
+  let src = {|theorem t = forall x -> x != 0 ==> x == x proof assume h = x != 0 => generalize x => forall x => have x != 0 proof ? => from x == x do rewrite refl end end in t|};
+  let (pm, proof) = run(src);
+  let obs = ProofMap.obligations_of_proof(pm, proof);
+  Alcotest.check(Alcotest.int, "the have's obligation", 1, List.length(obs));
+  Alcotest.check(
+    Alcotest.bool,
+    "it is Pending (no remote discharge across generalize)",
+    true,
+    List.for_all(~f=Obligation.is_pending, obs),
+  );
+  /* Control: without the generalize, the have's obligation discharges
+   * against the assumption by lookup (Remote). */
+  let control = {|theorem t = forall x -> x != 0 ==> x == x proof assume h = x != 0 => have x != 0 proof ? => from x == x do rewrite refl end end in t|};
+  let (pm', proof') = run(control);
+  let obs' = ProofMap.obligations_of_proof(pm', proof');
+  Alcotest.check(
+    Alcotest.bool,
+    "control: the inner obligation discharges Remote",
+    true,
+    List.exists(
+      ~f=
+        (ob: Obligation.t) =>
+          switch (ob.discharge) {
+          | Obligation.Remote(_) => true
+          | _ => false
+          },
+      obs',
+    ),
+  );
+};
+
+/* --- 3. Quantified IH end to end -------------------------------------- */
+
+/* rev_append-style length theorem: the cons case needs the IH at
+ * `x :: ys`, a different instantiation from the peeled ys, which the
+ * unquantified IH can't give and `generalize ys` does. Helper equations are supplied as hole-proof lemmas (the test
+ * targets the generalize/IH machinery, not list algebra). */
+let quantified_ih_src = {|let ra = fun xs -> fun ys -> case xs | [] => ys | h :: t => ra(t)(h :: ys) end in let len = fun l -> case l | [] => 0 | h :: t => 1 + len(t) end in theorem ra_nil = forall zs -> ra([])(zs) == zs proof ? in theorem ra_cons = forall h -> forall t -> forall zs -> ra(h :: t)(zs) == ra(t)(h :: zs) proof ? in theorem len_nil = len([]) == 0 proof ? in theorem len_cons = forall h -> forall t -> len(h :: t) == 1 + len(t) proof ? in theorem shuffle = forall a -> forall b -> a + (1 + b) == (1 + a) + b proof ? in theorem zero_add = forall n -> 0 + n == n proof ? in theorem u = forall xs: [Int] -> forall ys -> len(ra(xs)(ys)) == len(xs) + len(ys) proof generalize ys => induction xs | [] => forall ys => from ra([])(ys) do rewrite ra_nil end end; from len([]) do rewrite len_nil end end; from 0 + len(ys) do rewrite zero_add end end; from len(ys) == len(ys) do rewrite refl end end | x :: xs' => forall ys => from ra(x :: xs')(ys) do rewrite ra_cons end end; from len(ra(xs')(x :: ys)) do rewrite ih_xs' end end; from len(x :: ys) do rewrite len_cons end end; from len(x :: xs') do rewrite len_cons end end; from len(xs') + (1 + len(ys)) do rewrite shuffle end end; from (1 + len(xs')) + len(ys) == (1 + len(xs')) + len(ys) do rewrite refl end end end in u|};
+
+let test_quantified_ih_proves = () => {
+  let (pm, proof) = run_named("u", quantified_ih_src);
+  /* The induction operates on the re-quantified goal, so its generated
+   * IHs are forall-quantified over ys. */
+  let body = generalize_body(proof);
+  Alcotest.check(
+    Alcotest.bool,
+    "the induction's incoming goal is forall-quantified",
+    true,
+    is_forall(incoming_of(pm, body)),
+  );
+  let obs = ProofMap.obligations_of_proof(pm, proof);
+  Alcotest.check(Alcotest.int, "no obligations", 0, List.length(obs));
+  check_proven_given_lemmas(
+    "theorem u is fully Proven (IH cited at x :: ys)",
+    pm,
+    proof,
+  );
+};
+
+/* Negative control: without generalize, the IH is the unquantified
+ * equation at the peeled ys, and citing it at `x :: ys` fails
+ * (RuleDoesNotApply). */
+let test_unquantified_ih_too_weak = () => {
+  let src = {|let ra = fun xs -> fun ys -> case xs | [] => ys | h :: t => ra(t)(h :: ys) end in let len = fun l -> case l | [] => 0 | h :: t => 1 + len(t) end in theorem ra_cons = forall h -> forall t -> forall zs -> ra(h :: t)(zs) == ra(t)(h :: zs) proof ? in theorem u = forall xs: [Int] -> forall ys -> len(ra(xs)(ys)) == len(xs) + len(ys) proof induction xs | [] => ? | x :: xs' => from ra(x :: xs')(ys) do rewrite ra_cons end end; from len(ra(xs')(x :: ys)) do rewrite ih_xs' end end end in u|};
+  let (pm, proof) = run_named("u", src);
+  Alcotest.check(
+    Alcotest.bool,
+    "citing the naive IH at x :: ys does not apply",
+    true,
+    has_mark_kind(
+      pm,
+      proof,
+      fun
+      | ProofMark.RuleDoesNotApply(_) => true
+      | _ => false,
+    ),
+  );
+  Alcotest.check(
+    Alcotest.option(bool),
+    "the naive proof is not proven",
+    None,
+    ProofMap.status_of_proof(pm, proof),
+  );
+};
+
+/* --- 4. Malformed ------------------------------------------------------- */
+
+let has_malformed_generalize = (pm, proof) =>
+  has_mark_kind(
+    pm,
+    proof,
+    fun
+    | ProofMark.MalformedGeneralize => true
+    | _ => false,
+  );
+
+/* `generalize 5`: not a variable, so marked; the goal passes through. */
+let test_generalize_literal_marked = () => {
+  let src = {|theorem t = forall x -> x == x proof generalize 5 => from x == x do rewrite refl end end in t|};
+  let (pm, proof) = run(src);
+  Alcotest.check(
+    Alcotest.bool,
+    "MalformedGeneralize mark is emitted",
+    true,
+    has_malformed_generalize(pm, proof),
+  );
+  Alcotest.check(
+    Alcotest.option(bool),
+    "the theorem is not proven",
+    None,
+    ProofMap.status_of_proof(pm, proof),
+  );
+};
+
+/* `generalize z` with z not in scope: same mark. */
+let test_generalize_out_of_scope_marked = () => {
+  let src = {|theorem t = forall x -> x == x proof generalize z => from x == x do rewrite refl end end in t|};
+  let (pm, proof) = run(src);
+  Alcotest.check(
+    Alcotest.bool,
+    "MalformedGeneralize mark is emitted",
+    true,
+    has_malformed_generalize(pm, proof),
+  );
+  Alcotest.check(
+    Alcotest.option(bool),
+    "the theorem is not proven",
+    None,
+    ProofMap.status_of_proof(pm, proof),
+  );
+};
+
+let tests = (
+  "Evaluator.Generalize",
+  [
+    test_case(
+      "generalize re-quantifies the goal and the theorem proves",
+      `Quick,
+      test_mechanics_requantified_goal,
+    ),
+    test_case(
+      "a captured hypothesis is not citable inside generalize",
+      `Quick,
+      test_captured_hypothesis_not_citable,
+    ),
+    test_case(
+      "a captured fact does not discharge obligations",
+      `Quick,
+      test_captured_fact_does_not_discharge,
+    ),
+    test_case(
+      "quantified IH end-to-end: generalize + induction proves",
+      `Quick,
+      test_quantified_ih_proves,
+    ),
+    test_case(
+      "control: the unquantified IH is too weak",
+      `Quick,
+      test_unquantified_ih_too_weak,
+    ),
+    test_case(
+      "generalize of a literal is marked malformed",
+      `Quick,
+      test_generalize_literal_marked,
+    ),
+    test_case(
+      "generalize of an out-of-scope name is marked malformed",
+      `Quick,
+      test_generalize_out_of_scope_marked,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_Revert.re</code> · revert tests: ex falso, the fact staying in scope, an unknown fact, and boolean conclusions used as rules.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Revert.re" summary="revert tests: ex falso, the fact staying in scope, an unknown fact, and boolean conclusions used as rules." baseBlob="803525e948e6de90c112c5d41aab2fbd86cca7b4" -->

```diff
@@ -0,0 +1,224 @@
+open Alcotest;
+open Language;
+open Test_ProofMap.Harness;
+
+/* The `revert` proof step and the boolean reading of facts.
+ *
+ * `revert F => body` moves an in-scope fact back into the goal: the
+ * body's incoming goal is `F ==> G`. It is the inverse of assume's
+ * implication intro, sound and complete (F holds here, so
+ * `(F ==> G) == G`), hence obligation-free, and it lets eval and rewrite
+ * steps, which work only on the goal, compute with a hypothesis.
+ *
+ * Also covered: inductive hypotheses for recursive ADTs. */
+
+/* --- Ex falso: revert a fact, contradict it in the goal, eval ---------- */
+
+/* Two assumed equations that cannot both hold. Reverting the second puts
+ * it in the goal, where the first (still in scope, as a rewrite rule)
+ * turns it into `0 == 1`; evaluation then falsifies the antecedent and
+ * McCarthy-collapses the implication. This is the ex-falso idiom the step
+ * exists for: no absurdity rule, just "move it into the goal and
+ * compute". */
+/* The outer assumption needs a name of its own (`h0`): under the inner
+   one's name it would be shadowed, and citing that name here would
+   rewrite `n` to `1` rather than to `0`. */
+let ex_falso_src = "theorem t = forall n: Int -> n == 0 ==> n == 1 ==> false proof assume h0 = n == 0 => assume h = n == 1 => revert n == 1 => from n do rewrite h0 end end; from 0 == 1 do step end; from false ==> false do step end in t";
+
+let test_ex_falso = () => {
+  let (pm, proof) = run_named("t", ex_falso_src);
+  check_mark_free("revert ex falso", pm, proof);
+  /* revert itself incurs nothing; the two assumes are intros. */
+  check_obligation_count("revert ex falso", 0, pm, proof);
+  check_proven("revert ex falso is Proven", pm, proof);
+};
+
+/* --- The reverted fact stays in scope ---------------------------------- */
+
+/* Reverting doesn't consume the fact: it is still citable as a rewrite
+ * rule inside the body, and still discharges obligations by lookup. */
+let stays_in_scope_src = "theorem t = forall n: Int -> n == 0 ==> 1 == 1 proof assume h = n == 0 => revert n == 0 => from n do rewrite h end end; from 0 == 0 do step end; step; step in t";
+
+let test_revert_keeps_fact = () => {
+  let (pm, proof) = run_named("t", stays_in_scope_src);
+  check_mark_free("revert keeps the fact in scope", pm, proof);
+  check_proven("revert keeps the fact in scope: Proven", pm, proof);
+};
+
+/* --- No matching fact: mark and pass through -------------------------- */
+
+let unknown_src = "theorem t = forall n: Int -> n == 0 ==> 1 == 1 proof assume h = n == 0 => revert n == 7 => ? in t";
+
+let test_revert_unknown = () => {
+  let (pm, proof) = run_named("t", unknown_src);
+  if (!
+        has_mark_kind(
+          pm,
+          proof,
+          fun
+          | ProofMark.UnknownFactReverted => true
+          | _ => false,
+        )) {
+    Alcotest.fail("reverting a fact that is not in scope should mark");
+  };
+  check_obligation_count(
+    "revert of an unknown fact incurs nothing",
+    0,
+    pm,
+    proof,
+  );
+};
+
+/* --- Bare-boolean theorem conclusions used as rules ------------------- */
+
+/* The reading is uniform: it applies to every rule, not just to
+ * hypotheses. A theorem whose statement concludes in a bare boolean is
+ * therefore usable as a rewrite rule by a later theorem, with no
+ * `== true` anywhere in the source. `lem`'s own proof is a hole — a
+ * rule's usability does not depend on its proof being finished, which is
+ * what lets these tests be about the rule mechanism alone. */
+let lem_bare = "theorem lem = forall x: Int -> x * 0 != 1 proof ? in ";
+
+/* The same lemma with the reading spelled out as an Equality. Every
+ * assertion below is made against both, and they must agree. */
+let lem_eq = "theorem lem = forall x: Int -> (x * 0 != 1) == true proof ? in ";
+
+/* Forward (`rewrite`): the conclusion instance rewrites to `true`. */
+let fwd_src = "theorem t = 7 * 0 != 1 proof from 7 * 0 != 1 do rewrite lem end end in t";
+
+/* Reverse (`rewriteleft`): a `true` in the goal rewrites to the conclusion
+ * instance. Enabled for explicit citations only; rule discovery
+ * suppresses it, since `true` occurs everywhere
+ * (`ProofRule.Rewrite.matches`). The `with` clause supplies the
+ * instantiation that matching on a bare `true` can't recover, and
+ * evaluation then brings the instance back to `true`. */
+let rev_src = "theorem t = true proof from true do rewriteleft lem with x = 3 end end; from 3 * 0 do step end; from 0 != 1 do step end in t";
+
+let check_rule_use = (label: string, prelude: string, body: string) => {
+  let (pm, proof) = run_named("t", prelude ++ body);
+  check_mark_free(label, pm, proof);
+  check_obligation_count(
+    label ++ ": unconditional rule incurs nothing",
+    0,
+    pm,
+    proof,
+  );
+  check_proven_given_lemmas(label ++ ": Proven", pm, proof);
+};
+
+let test_bare_bool_theorem_as_rule_forward = () => {
+  check_rule_use(
+    "bare-boolean theorem as a rule, forward",
+    lem_bare,
+    fwd_src,
+  );
+  /* An Equality-concluding rule behaves identically. */
+  check_rule_use("the `== true` spelling, forward", lem_eq, fwd_src);
+};
+
+let test_bare_bool_theorem_as_rule_reverse = () => {
+  check_rule_use(
+    "bare-boolean theorem as a rule, reverse",
+    lem_bare,
+    rev_src,
+  );
+  check_rule_use("the `== true` spelling, reverse", lem_eq, rev_src);
+};
+
+/* Negative control: the reading is gated. A conclusion that is not a
+ * boolean proposition stays `Other`, which can't rewrite, so citing such
+ * a rule marks rather than rewriting the term to `true`. */
+let non_bool_src =
+  "theorem lem = forall x: Int -> x * 0 proof ? in "
+  ++ "theorem t = 7 * 0 != 1 proof from 7 * 0 do rewrite lem end end in t";
+
+let test_non_bool_conclusion_stays_inert = () => {
+  let (pm, proof) = run_named("t", non_bool_src);
+  if (!
+        has_mark_kind(
+          pm,
+          proof,
+          fun
+          | ProofMark.RuleDoesNotApply(_) => true
+          | _ => false,
+        )) {
+    Alcotest.fail(
+      "a non-boolean conclusion gained a rewrite reading\n" ++ dump(pm, proof),
+    );
+  };
+};
+
+/* --- Recursive-ADT inductive hypotheses ------------------------------- */
+
+/* `induction e` on a recursive ADT installs an IH per recursive
+ * sub-pattern, although the sub-pattern's type (the unrolled `rec` form)
+ * is not `Typ.fast_equal` to the scrutinee's (the alias). Reverting the
+ * IH by its exact statement pins its shape. */
+let adt_prelude = "type Nt = +Z+S(Nt) in let pos = fun e -> case e | Z => true | S(b) => true end in ";
+
+let adt_ih_src =
+  adt_prelude
+  ++ "theorem t = forall e: Nt -> pos(e) proof induction e "
+  ++ "| Z => from pos(Z) do step end "
+  ++ "| S(b) => revert pos(b) => from pos(b) do rewrite ih_b end end; from true ==> pos(S(b)) do step end; from pos(S(b)) do step end "
+  ++ "end in t";
+
+let test_adt_ih = () => {
+  let (pm, proof) = run_named("t", adt_ih_src);
+  check_mark_free("ADT induction installs an IH", pm, proof);
+  check_obligation_count("ADT IH citation incurs nothing", 0, pm, proof);
+  check_proven("ADT induction with a cited IH is Proven", pm, proof);
+};
+
+/* Negative control: a statement that is not an installed fact marks, so
+ * the test above is not vacuous. */
+let adt_ih_neg_src =
+  adt_prelude
+  ++ "theorem t = forall e: Nt -> pos(e) proof induction e "
+  ++ "| Z => ? "
+  ++ "| S(b) => revert pos(e) => ? "
+  ++ "end in t";
+
+let test_adt_ih_negative = () => {
+  let (pm, proof) = run_named("t", adt_ih_neg_src);
+  if (!
+        has_mark_kind(
+          pm,
+          proof,
+          fun
+          | ProofMark.UnknownFactReverted => true
+          | _ => false,
+        )) {
+    Alcotest.fail("reverting a non-fact should still mark");
+  };
+};
+
+let tests = (
+  "Evaluator.Revert",
+  [
+    test_case("revert + eval ex falso", `Quick, test_ex_falso),
+    test_case(
+      "revert keeps the fact in scope",
+      `Quick,
+      test_revert_keeps_fact,
+    ),
+    test_case("revert of an unknown fact marks", `Quick, test_revert_unknown),
+    test_case(
+      "bare-boolean theorem as a rule (forward), vs the == true spelling",
+      `Quick,
+      test_bare_bool_theorem_as_rule_forward,
+    ),
+    test_case(
+      "bare-boolean theorem as a rule (reverse), vs the == true spelling",
+      `Quick,
+      test_bare_bool_theorem_as_rule_reverse,
+    ),
+    test_case(
+      "a non-boolean conclusion stays inert",
+      `Quick,
+      test_non_bool_conclusion_stays_inert,
+    ),
+    test_case("recursive-ADT induction installs IHs", `Quick, test_adt_ih),
+    test_case("IH revert negative control", `Quick, test_adt_ih_negative),
+  ],
+);
```

</details>

<details open>
<summary><code>test/evaluator/Test_Instantiation.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Instantiation.re" baseBlob="6561e4458a286f772231a8f3f0fa79983a10f4c1" -->

```diff
@@ -8,10 +8,13 @@ open Poly;
  *
  *   `rewrite <name> with <x> = <e> end`
  *   `rewriteleft <name> with <x> = <e> end`
+ *   `revert <fact> with <x> = <e> => <proof>`
  *
  * For the axiom step the binding is seeded into `MatchExp`'s match
  * context before matching, so `UnderdeterminedInstantiation` only fires
- * on metavariables still unresolved after seeding.
+ * on metavariables still unresolved after seeding. For `revert` the
+ * named binder of the (quantified) in-scope fact is eliminated and the
+ * instantiated fact is what moves into the goal.
  *
  * The instantiation gate applies to the supplied expression as it does
  * to a matched one: possible divergence is refused, domain conditions
```

</details>

<details>
<summary><code>test/evaluator/Test_Instantiation.re</code> · revert … with tests: instantiating a quantified fact, an unknown binder, and the totality gate.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Instantiation.re" summary="revert … with tests: instantiating a quantified fact, an unknown binder, and the totality gate." baseBlob="6561e4458a286f772231a8f3f0fa79983a10f4c1" -->

```diff
@@ -187,6 +190,117 @@ let test_axiom_with_domain_condition = () => {
   );
 };
 
+/* --- revert + with ------------------------------------------------------- */
+
+/* `p` is a quantified fact in scope. `revert p with n = 5` moves the
+   instance `5 + 0 == 5` into the goal, not the quantified statement. */
+let quantified = "theorem p = forall n: Int -> n + 0 == n proof ? in ";
+
+let test_revert_with_instantiates = () => {
+  let (pm, proof) =
+    run_named(
+      "g",
+      prelude
+      ++ quantified
+      ++ "theorem g = f(2) == 3 proof revert p with n = 5 => from 5 + 0 do step end; from 5 == 5 do step end; from true ==> f(2) == 3 do step end; from f(2) do step end; from 2 + 1 do step end; from 3 == 3 do step end in g",
+    );
+  check_mark_free("revert+with", pm, proof);
+  check_status("revert+with closes the goal", ProofMap.Proven, pm, proof);
+};
+
+/* A quantified inductive hypothesis, cited by name and instantiated, as
+   in Test_Milestone_STLC. It covers two things the spelled-out form
+   doesn't: by-name resolution of a fact, and identification of a binder
+   whose installed name carries substitution-renaming primes the source
+   never shows. */
+let ih_src = (cite: string): string =>
+  "type L = +Nil+Cons(L) in "
+  ++ "let sz = fun l -> case l | Nil => 0 | Cons(r) => sz(r) + 1 end in "
+  ++ "theorem ihp = forall l0: L -> forall k0: Int -> sz(l0) == k0 ==> sz(l0) >= 0 proof generalize k0 => induction l0 "
+  ++ "| Nil => ? | Cons(r0) => forall k0 => "
+  ++ cite
+  ++ " end in ihp";
+
+let test_revert_ih_by_name = () => {
+  let (pm, proof) = run_named("ihp", ih_src("revert ih_r0 => ?"));
+  if (has_mark_kind(
+        pm,
+        proof,
+        fun
+        | ProofMark.UnknownFactReverted => true
+        | _ => false,
+      )) {
+    Alcotest.fail(
+      "a quantified IH should be revertible BY NAME\n" ++ dump(pm, proof),
+    );
+  };
+};
+
+let test_revert_ih_with_instantiation = () => {
+  let (pm, proof) =
+    run_named("ihp", ih_src("revert ih_r0 with k0 = 7 => ?"));
+  check_mark_free("revert ih_r0 with k0 = 7", pm, proof);
+  /* The antecedent moved into the goal is the instance at 7: the
+     quantifier is gone and `7` has replaced the binder. */
+  let d = dump(pm, proof);
+  if (!contains(d, "== 7 ==>")) {
+    Alcotest.fail(
+      "expected the instantiated antecedent `... == 7 ==> ...` in the "
+      ++ "goal:\n"
+      ++ d,
+    );
+  };
+};
+
+/* Naming a binder the fact does not quantify over is marked. */
+let test_revert_with_unknown_binder = () => {
+  let (pm, proof) =
+    run_named(
+      "g",
+      prelude
+      ++ quantified
+      ++ "theorem g = f(2) == 3 proof revert p with q = 5 => ? in g",
+    );
+  if (!
+        has_mark_kind(
+          pm,
+          proof,
+          fun
+          | ProofMark.RevertFactNotQuantified(_) => true
+          | _ => false,
+        )) {
+    Alcotest.fail(
+      "`revert p with q = ...` should report a non-quantified binder\n"
+      ++ dump(pm, proof),
+    );
+  };
+};
+
+/* The gates apply here too. */
+let test_revert_with_divergent_is_refused = () => {
+  let (pm, proof) =
+    run_named(
+      "g",
+      prelude
+      ++ diverger
+      ++ quantified
+      ++ "theorem g = f(2) == 3 proof revert p with n = bad(1) => ? in g",
+    );
+  if (!
+        has_mark_kind(
+          pm,
+          proof,
+          fun
+          | ProofMark.PossiblyDivergentInstantiation(_) => true
+          | _ => false,
+        )) {
+    Alcotest.fail(
+      "a divergent `revert ... with` instantiation should be refused\n"
+      ++ dump(pm, proof),
+    );
+  };
+};
+
 /* --- Every binder assigned ----------------------------------------------
 
    `z`'s binder `n` occurs only on its right-hand side, so citing it at a
```

</details>

<details open>
<summary><code>test/evaluator/Test_Instantiation.re</code> · Registers the revert … with tests.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Instantiation.re" summary="Registers the revert … with tests." baseBlob="6561e4458a286f772231a8f3f0fa79983a10f4c1" -->

```diff
@@ -280,6 +394,31 @@ let tests = (
       `Quick,
       test_axiom_with_domain_condition,
     ),
+    test_case(
+      "revert+with cashes in the instance",
+      `Quick,
+      test_revert_with_instantiates,
+    ),
+    test_case(
+      "revert: a quantified IH is citable by name",
+      `Quick,
+      test_revert_ih_by_name,
+    ),
+    test_case(
+      "revert+with: an IH instantiates by name",
+      `Quick,
+      test_revert_ih_with_instantiation,
+    ),
+    test_case(
+      "revert+with: non-quantified binder is marked",
+      `Quick,
+      test_revert_with_unknown_binder,
+    ),
+    test_case(
+      "revert+with: divergent instantiation is refused",
+      `Quick,
+      test_revert_with_divergent_is_refused,
+    ),
     test_case(
       "a binder only in the conclusion must be assigned",
       `Quick,
```

</details>

<details open>
<summary><code>test/evaluator/Test_ProofMap.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" baseBlob="1103276ec69d65271df3b9c690822f2abeb90784" -->

```diff
@@ -896,6 +905,22 @@ let check_assume_stays_pending = (prefix: string, fact: string, ()) => {
 
 let countdown = "let r = fun (n : Int) -> if n == 0 then 0 else r(n - 1) in ";
 
+/* (b) The assumed equation is used: citing the hypothesis name `h`
+ * rewrites the goal with the assumed equation, so the theorem is
+ * ProvenModulo its single pending obligation. */
+let test_assume_hypothesis_used = () => {
+  let src = {|theorem t = forall x -> x == 1 ==> x == 1 proof assume h = x == 1 => from x do rewrite h end end; from 1 == 1 do rewrite refl end end in t|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  Alcotest.check(
+    Alcotest.string,
+    "proven by citing the hypothesis",
+    "Proven",
+    ProofMap.show_full_status(ProofMap.full_status_of_proof(pm, proof)),
+  );
+};
+
 /* (c) A nested assume of an identical proposition: the inner obligation
  * discharges Remote against the outer hypothesis by lookup, so two
  * obligations are recorded but only one is pending. (`1 == 2` evaluates
```

</details>

<details>
<summary><code>test/evaluator/Test_ProofMap.re</code> · assume as implication introduction, and refused on a goal that isn't an implication.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" summary="assume as implication introduction, and refused on a goal that isn't an implication." baseBlob="1103276ec69d65271df3b9c690822f2abeb90784" -->

```diff
@@ -966,11 +991,76 @@ let test_implies_parse_and_roundtrip = () => {
   roundtrip("(a ==> b) ==> c");
 };
 
+/* Implication intro via assume: when the assumed exp is the antecedent of
+ * the incoming `A ==> B` goal, the checker strips it (the body's incoming
+ * is B) and no obligation is incurred. A complete proof goes through with
+ * full status Proven and zero obligations. */
+let test_impl_intro_via_assume = () => {
+  let src = {|theorem t = forall x -> x == 2 ==> x + 1 == 3 proof assume h = x == 2 => from x do rewrite h end end; from 2 + 1 do step end; from 3 == 3 do rewrite refl end end in t|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  Alcotest.check(
+    Alcotest.int,
+    "intro incurs ZERO obligations",
+    0,
+    List.length(ProofMap.obligations_of_proof(pm, proof)),
+  );
+  Alcotest.check(
+    Alcotest.bool,
+    "full status is Proven",
+    true,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
+  );
+};
+
+/* A non-matching assume against an implication goal is not an intro:
+ * the goal keeps its antecedent, so the proof can't strip it, and the
+ * assume incurs its obligation. */
+/* `assume` is implication introduction only: on a goal that isn't
+ * `P ==> Q` with P the written proposition it is refused, and incurs
+ * nothing. A hole for P assumes nothing yet and isn't refused. */
+let test_assume_needs_an_implication = () => {
+  let assume_marks = src => {
+    let (pm, proof) = run(src);
+    (
+      ProofMap.marks_of(Proof.rep_id(proof), pm),
+      ProofMap.obligations_of_proof(pm, proof),
+    );
+  };
+  let refused = src =>
+    switch (assume_marks(src)) {
+    | ([ProofMark.ExpectedImplicationGoal(_)], []) => true
+    | _ => false
+    };
+  Alcotest.check(
+    Alcotest.bool,
+    "refused when P isn't the antecedent",
+    true,
+    refused(
+      {|theorem t = forall x -> x == 2 ==> x + 1 == 3 proof assume h = x == 5 => ? in t|},
+    ),
+  );
+  Alcotest.check(
+    Alcotest.bool,
+    "refused when the goal isn't an implication",
+    true,
+    refused({|theorem t = 1 == 1 proof assume h = 1 == 2 => ? in t|}),
+  );
+  Alcotest.check(
+    Alcotest.bool,
+    "a hole isn't refused",
+    true,
+    assume_marks({|theorem t = 1 == 1 proof assume h = ? => ? in t|})
+    == ([], []),
+  );
+};
+
 /* Conditional rule via `==>`: a use site with a closed
  * instantiation incurs the instantiated antecedent, which closed evaluation
  * discharges (`Evaluated`), so full status is Proven. */
 let test_conditional_rule_closed_discharges = () => {
-  let src = {|theorem inv = forall x -> x != 0 ==> x == x proof ? in theorem u = 2 == 2 proof from 2 do rewrite inv end end; from 2 == 2 do rewrite refl end end in u|};
+  let src = {|theorem inv = forall x -> x != 0 ==> x == x proof assume h = x != 0 => from x == x do rewrite refl end end in theorem u = 2 == 2 proof from 2 do rewrite inv end end; from 2 == 2 do rewrite refl end end in u|};
   let (state, _, elab) = src |> parse_exp |> eval_with_proof;
   let pm = EvaluatorState.get_proof_map(state);
   let use_proof = proof_of_named("u", elab);
```

</details>

<details open>
<summary><code>test/evaluator/Test_ProofMap.re</code> · Each step records the scope it was checked in: the assume's node without its fact, the body with it.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" summary="Each step records the scope it was checked in: the assume's node without its fact, the body with it." baseBlob="1103276ec69d65271df3b9c690822f2abeb90784" -->

```diff
@@ -1240,6 +1330,43 @@ let test_theorem_body_is_ordinary_code = () => {
   );
 };
 
+/* Each step records the scope it was checked in: a form's own node has
+ * the enclosing scope, its body the scope the form opens. */
+let test_entries_record_scope = () => {
+  let src = {|theorem t = forall (x : Int) -> x == 1 ==> x == x proof assume h = x == 1 => ? in t|};
+  let (pm, proof) = run(src);
+  let hole =
+    switch (proof.term) {
+    | Assume(_, _, body) => body
+    | _ => Alcotest.fail("not assume h = _ => ?")
+    };
+  let ctx_of = (p: Proof.t) =>
+    switch (ProofMap.lookup(Proof.rep_id(p), pm)) {
+    | Some(entry) => entry.ctx
+    | None => Alcotest.fail("no entry")
+    };
+  let fact_names = p =>
+    SemanticCtx.facts(ctx_of(p)) |> List.map(~f=((name, _, _)) => name);
+  check(
+    bool,
+    "the statement's binder is in scope",
+    true,
+    Ctx.lookup_var(SemanticCtx.get_ctx(ctx_of(proof)), "x") != None,
+  );
+  check(
+    bool,
+    "the assume is checked without its hypothesis",
+    false,
+    List.mem(fact_names(proof), "h", ~equal=String.equal),
+  );
+  check(
+    bool,
+    "the assume's body has the hypothesis",
+    true,
+    List.mem(fact_names(hole), "h", ~equal=String.equal),
+  );
+};
+
 /* An induction steps to its conclusion, `true`, once its cases cover the
  * scrutinee, so the row after it never repeats the goal; a case still
  * open keeps the proof incomplete. */
```

</details>

<details>
<summary><code>test/evaluator/Test_ProofMap.re</code> · An assume steps to `true`; a have's premise needs its own splits and assumes closed.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" summary="An assume steps to `true`; a have's premise needs its own splits and assumes closed." baseBlob="1103276ec69d65271df3b9c690822f2abeb90784" -->

```diff
@@ -1257,9 +1384,153 @@ let test_unfinished_induction_steps_to_true = () => {
   check_status("an open case", ProofMap.Incomplete, pm, proof);
 };
 
+/* Assuming a goal's antecedent steps to `true`, as a split does, so the
+ * assume's body result never stands in for the implication; an
+ * unfinished body keeps the proof incomplete. */
+let test_assume_of_antecedent_steps_to_true = () => {
+  let (pm, proof) =
+    run({|theorem t = 1 == 2 ==> false proof assume h = 1 == 2 => ? in t|});
+  check_status("an unfinished body", ProofMap.Incomplete, pm, proof);
+  let (pm, proof) =
+    run(
+      {|theorem t = forall x: Int -> x == 1 ==> 2 == 2 proof assume h = x == 1 => step in t|},
+    );
+  check_status("a finished body", ProofMap.Proven, pm, proof);
+  /* In a focus, the body's result would replace the implication. */
+  let (pm, proof) =
+    run_named(
+      "bad",
+      {|theorem bad = forall x: Int -> (!(x == 0) || x == 1) == false proof from !(x == 0) || x == 1 do rewriteleft impl_def end; assume h = x == 0 => from x do rewrite h end end; step end; step in bad|},
+    );
+  check_status("in a focus", ProofMap.Incomplete, pm, proof);
+};
+
+/* A `have`'s premise is proven only when its subproof's splits and
+ * assumes are finished too. */
+let test_have_premise_needs_closed_cases = () => {
+  let pending = src => {
+    let (_, _, obs) = obligations(src);
+    List.length(List.filter(~f=Obligation.is_pending, obs));
+  };
+  Alcotest.check(
+    Alcotest.int,
+    "an open induction case",
+    1,
+    pending(
+      {|theorem t = 1 == 1 proof have 1 == 2 proof induction [1] | [] => ? | h :: rest => ? end => step in t|},
+    ),
+  );
+  Alcotest.check(
+    Alcotest.int,
+    "an unfinished assume",
+    1,
+    pending(
+      {|theorem t = forall x: Int -> 1 == 1 proof have x == 2 ==> x == 3 proof assume h = x == 2 => ? => step in t|},
+    ),
+  );
+};
+
+/* A `forall` step names the goal's binder: a different name renames it,
+ * unless the goal already uses that name. */
+let test_forall_renames_the_binder = () => {
+  let (pm, proof) =
+    run(
+      {|theorem t = forall a: Int -> a == a proof generalize a => forall b => from b == b do rewrite refl end end in t|},
+    );
+  check_status("renamed", ProofMap.Proven, pm, proof);
+  let (pm, _) =
+    run(
+      {|theorem t = forall a: Int -> forall b: Int -> a + b == a + b proof generalize a => forall b => ? in t|},
+    );
+  Alcotest.check(
+    Alcotest.bool,
+    "a name the goal uses is refused",
+    true,
+    List.mem(
+      List.concat_map(
+        ~f=((_, entry: ProofMap.entry)) => entry.marks,
+        Id.Map.bindings(pm),
+      ),
+      ProofMark.BinderCaptures({var: "b"}),
+      ~equal=Poly.equal,
+    ),
+  );
+};
+
+/* An implication in parentheses is still one: `assume` introduces its
+ * antecedent, and a lemma stated with one is a conditional rule. */
+let test_implication_through_parens = () => {
+  let (pm, proof) =
+    run(
+      {|theorem t = forall x: Int -> x == x ==> (forall y: Int -> (y == x ==> y == x)) proof assume h = x == x => forall y => assume h = y == x => ? in t|},
+    );
+  Alcotest.check(
+    Alcotest.int,
+    "assume: no pending obligation",
+    0,
+    List.length(
+      List.filter(
+        ~f=Obligation.is_pending,
+        ProofMap.obligations_of_proof(pm, proof),
+      ),
+    ),
+  );
+  let (pm, proof) =
+    run_named(
+      "u",
+      {|theorem inv = forall x -> (x != 0 ==> x == x) proof assume h = x != 0 => from x == x do rewrite refl end end in theorem u = forall y -> y == y proof from y do rewrite inv end end; from y == y do rewrite refl end end in u|},
+    );
+  switch (ProofMap.full_status_of_proof(pm, proof)) {
+  | ProvenModulo([ob]) =>
+    check_exp("a cited lemma's antecedent", "y != 0", ob.goal)
+  | other =>
+    Alcotest.fail(
+      "expected the antecedent pending, got "
+      ++ ProofMap.show_full_status(other),
+    )
+  };
+};
+
+/* `==` is reflexive at `nan`, so `refl` instantiated there proves only
+ * what is true. */
+let test_refl_at_nan = () => {
+  let (pm, proof) =
+    run_named(
+      "bad",
+      {|theorem refl_f = forall x: Float -> x == x proof rewrite refl end in theorem bad = false proof revert refl_f with x = nan => from $e == $e do step end; step in bad|},
+    );
+  check_status("false stays false", ProofMap.Refuted, pm, proof);
+};
+
 let tests = (
   "Evaluator.ProofMap",
   [
+    test_case(
+      "a forall step renames the goal's binder",
+      `Quick,
+      test_forall_renames_the_binder,
+    ),
+    test_case(
+      "an implication in parentheses is an implication",
+      `Quick,
+      test_implication_through_parens,
+    ),
+    test_case("refl at nan proves nothing false", `Quick, test_refl_at_nan),
+    test_case(
+      "assuming a goal's antecedent steps to true",
+      `Quick,
+      test_assume_of_antecedent_steps_to_true,
+    ),
+    test_case(
+      "a have's premise needs its subproof's cases closed",
+      `Quick,
+      test_have_premise_needs_closed_cases,
+    ),
+    test_case(
+      "each step records the scope it was checked in",
+      `Quick,
+      test_entries_record_scope,
+    ),
     test_case(
       "one eval step's outgoing feeds the goal",
       `Quick,
```

</details>

<details open>
<summary><code>test/evaluator/Test_ProofMap.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" baseBlob="1103276ec69d65271df3b9c690822f2abeb90784" -->

```diff
@@ -1349,6 +1620,11 @@ let tests = (
       `Quick,
       test_axiom_direction_roundtrip,
     ),
+    test_case(
+      "assumed hypothesis is citable and rewrites the goal",
+      `Quick,
+      test_assume_hypothesis_used,
+    ),
     test_case(
       "assume-free proof is Proven with no obligations",
       `Quick,
```

</details>

<details open>
<summary><code>test/evaluator/Test_ProofMap.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" baseBlob="1103276ec69d65271df3b9c690822f2abeb90784" -->

```diff
@@ -1377,6 +1653,16 @@ let tests = (
       `Quick,
       test_implies_parse_and_roundtrip,
     ),
+    test_case(
+      "implication intro via assume (no obligation)",
+      `Quick,
+      test_impl_intro_via_assume,
+    ),
+    test_case(
+      "assume h = needs a goal P ==> Q",
+      `Quick,
+      test_assume_needs_an_implication,
+    ),
     test_case(
       "conditional rule: closed instantiation discharges Evaluated",
       `Quick,
```

</details>

<details open>
<summary><code>test/evaluator/Test_FloatEquality.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_FloatEquality.re" baseBlob="acb39136eb0018c76de0c9977d5255d27fe0a034" -->

```diff
@@ -8,6 +9,21 @@ open Test_Evaluator_Prelude;
  * `-0.0` is a negation, so a `-0.0` literal only reaches a goal through a
  * `step`; in a pattern it is a literal. */
 
+let not_an_implication_goal: ProofMark.t => bool =
+  fun
+  | ExpectedImplicationGoal(_) => true
+  | _ => false;
+
+let check_assume_refused = src => {
+  let (pm, proof) = run_named("bad", src);
+  Alcotest.check(
+    Alcotest.bool,
+    "the assume is refused\n" ++ dump(pm, proof),
+    true,
+    has_mark_kind(pm, proof, not_an_implication_goal),
+  );
+};
+
 /* `case x | 0.0 => 1 | _ => 2 end` at `x = -0.0`. */
 let zero_pattern_at_negative_zero = "case 0.0 *. -1.0 | 0.0 => 1 | _ => 2 end";
 
```

</details>

<details>
<summary><code>test/evaluator/Test_FloatEquality.re</code> · Float tests: a rewrite with `x == 0.0` holds at -0.0, and assume tells `0.0` from `-0.0`.</summary>

<!-- changetour:hunk file="test/evaluator/Test_FloatEquality.re" summary="Float tests: a rewrite with `x == 0.0` holds at -0.0, and assume tells `0.0` from `-0.0`." baseBlob="acb39136eb0018c76de0c9977d5255d27fe0a034" -->

```diff
@@ -51,6 +67,39 @@ let check_coverage = (~expected, src) =>
 let tests = (
   "FloatEquality",
   [
+    Alcotest.test_case(
+      "a proof that rewrites with `x == 0.0` holds at -0.0",
+      `Quick,
+      () => {
+        let (pm, proof) =
+          run_named(
+            "t",
+            "theorem t = forall x: Float -> x == 0.0 ==> 1.0 /. x == 1.0 /. 0.0 proof assume h = x == 0.0 => from x do rewrite h end end; rewrite refl end in t",
+          );
+        check_proven("t", pm, proof);
+        evaluation_test(
+          "t's statement at -0.0",
+          IdTagged.FreshGrammar.Exp.bool(true),
+          elaborate(
+            parse_exp("let x = -0.0 in x == 0.0 ==> 1.0 /. x == 1.0 /. 0.0"),
+          ),
+        );
+      },
+    ),
+    Alcotest.test_case(
+      "assume doesn't take `x == 0.0` for the antecedent `x == -0.0`",
+      `Quick,
+      () =>
+      check_assume_refused(
+        "theorem bad = forall x: Float -> x == -0.0 ==> 1.0 /. x == 1.0 /. 0.0 proof from -0.0 do step end; assume h = x == 0.0 => from x do rewrite h end end; rewrite refl end in bad",
+      )
+    ),
+    Alcotest.test_case(
+      "assume h = doesn't take a definition that is 0.0 for -0.0", `Quick, () =>
+      check_assume_refused(
+        "let z = 0.0 in theorem bad = forall x: Float -> x == -0.0 ==> 1.0 /. x == 1.0 /. z proof from -0.0 do step end; assume h = x == z => from x do rewrite h end end; rewrite refl end in bad",
+      )
+    ),
     Alcotest.test_case(
       "a float pattern matches the values `==` equates with it",
       `Quick,
```

</details>

## Typing and explaining the forms

Each form is a new tile family. `assume` exists only in its named form. `have` and `revert` share a leading token with their named and `with` variants, so the plain family comes first and a later token switches the tile.

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="f8cf89c821d26231dcb85bd5932c4ea022b4b101" -->

```diff
@@ -305,12 +305,23 @@ let rows_of: family => list(row) =
   | ModuleMod => [mk_pre_c'(L, P.let_, Mod, [MPat], Exp)]
   | SigLet => [mk_pre_c'(L, P.let_, Sig, [], Pat)]
   | ProofForall => [mk_pre_c(L, P.fun_, Proof, [Pat])]
+  | ProofGeneralize => [mk_pre_c(L, P.fun_, Proof, [Exp])]
+  | ProofRevert => [mk_pre_c(L, P.fun_, Proof, [Exp])]
   | ProofAxiom => [mk_op_c(L, Proof, [Exp])]
+  | ProofRevertWith => [mk_pre_c(L, P.fun_, Proof, [Exp, Exp, Exp])]
   | ProofAxiomWith => [mk_op_c(L, Proof, [Exp, Exp, Exp])]
   /* `rewriteleft h end` applies `h` right to left. */
   | ProofAxiomRev => [mk_op_c(L, Proof, [Exp])]
   | ProofAxiomRevWith => [mk_op_c(L, Proof, [Exp, Exp, Exp])]
   | ProofEval => [mk_op_c(L, Proof, [])]
+  /* `have <exp> proof <subproof> => <body>` */
+  | ProofHave => [mk_pre_c(L, P.fun_, Proof, [Exp, Proof])]
+  /* The named forms put the fact's name first, as `alias` does:
+     `have <name> = <exp> proof ...`, `assume <name> = <exp> => ...`. */
+  | ProofHaveNamed => [mk_pre_c(L, P.fun_, Proof, [Pat, Exp, Proof])]
+  | ProofAssumeNamed => [mk_pre_c(L, P.fun_, Proof, [Pat, Exp])]
+  /* `alias <name> = <fact> => <proof>` */
+  | ProofAlias => [mk_pre_c(L, P.fun_, Proof, [Pat, Exp])]
   | ProofFocus => [mk_op_c(L, Proof, [Exp, Proof])]
   /* `from <selector> at <n> do <proof> end`, the nth occurrence. */
   | ProofFocusAt => [mk_op_c(L, Proof, [Exp, Exp, Proof])];
```

</details>

<details open>
<summary><code>src/language/grammar/FormId.re</code></summary>

<!-- changetour:hunk file="src/language/grammar/FormId.re" baseBlob="8f7466d94527c65a57f53cc5a014ffd457c024c5" -->

```diff
@@ -141,14 +141,22 @@ type family =
   | SigLet
   /* Proof steps. Typing a leading delimiter expands to the first family
      whose label starts with it, so each plain step comes before the
-     variants that share its leading token (`rewrite` before
-     `rewrite ... with`). */
+     variants that share its leading token (`have` before `have ... =`,
+     `revert` before `revert ... with`). `assume` has only its named
+     form. */
   | ProofForall
+  | ProofGeneralize
+  | ProofRevert
   | ProofAxiom
+  | ProofRevertWith
   | ProofAxiomWith
   | ProofAxiomRev
   | ProofAxiomRevWith
   | ProofEval
+  | ProofHave
+  | ProofHaveNamed
+  | ProofAssumeNamed
+  | ProofAlias
   | ProofFocus
   | ProofFocusAt;
 
```

</details>

<details open>
<summary><code>src/language/grammar/FormId.re</code></summary>

<!-- changetour:hunk file="src/language/grammar/FormId.re" baseBlob="8f7466d94527c65a57f53cc5a014ffd457c024c5" -->

```diff
@@ -267,11 +275,18 @@ let label_of_family: family => Label.t =
   | ModuleMod => ["module", "="]
   | SigLet => ["let"]
   | ProofForall => ["forall", "=>"]
+  | ProofGeneralize => ["generalize", "=>"]
+  | ProofRevert => ["revert", "=>"]
   | ProofAxiom => ["rewrite", "end"]
+  | ProofRevertWith => ["revert", "with", "=", "=>"]
   | ProofAxiomWith => ["rewrite", "with", "=", "end"]
   | ProofAxiomRev => ["rewriteleft", "end"]
   | ProofAxiomRevWith => ["rewriteleft", "with", "=", "end"]
   | ProofEval => ["step"]
+  | ProofHave => ["have", "proof", "=>"]
+  | ProofHaveNamed => ["have", "=", "proof", "=>"]
+  | ProofAssumeNamed => ["assume", "=", "=>"]
+  | ProofAlias => ["alias", "=", "=>"]
   | ProofFocus => ["from", "do", "end"]
   | ProofFocusAt => ["from", "at", "do", "end"];
 
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code> · Tiles to terms for the seven new families.</summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" summary="Tiles to terms for the seven new families." baseBlob="bafb9e4fc236decf81905b1c89776de36461ccef" -->

```diff
@@ -1827,6 +1827,31 @@ and proof_term: unsorted => (Proof.term, list(Id.t)) = {
     switch (tiles) {
     | ([(_id, (F(Compound(ProofForall)), [Pat(p)]))], []) =>
       ret(Forall(p, body))
+    | ([(_id, (F(Compound(ProofAssumeNamed)), [Pat(x), Exp(e)]))], []) =>
+      ret(Assume(e, x, body))
+    | ([(_id, (F(Compound(ProofAlias)), [Pat(x), Exp(e)]))], []) =>
+      ret(Alias(x, e, body))
+    | ([(_id, (F(Compound(ProofGeneralize)), [Exp(e)]))], []) =>
+      ret(Generalize(e, body))
+    | ([(_id, (F(Compound(ProofRevert)), [Exp(e)]))], []) =>
+      ret(Revert(e, None, body))
+    | (
+        [(_id, (F(Compound(ProofRevertWith)), [Exp(e), Exp(v), Exp(i)]))],
+        [],
+      ) =>
+      ret(Revert(e, Some((v, i)), body))
+    | ([(_id, (F(Compound(ProofHave)), [Exp(e), Proof(sub)]))], []) =>
+      ret(Have(e, None, sub, body))
+    | (
+        [
+          (
+            _id,
+            (F(Compound(ProofHaveNamed)), [Pat(x), Exp(e), Proof(sub)]),
+          ),
+        ],
+        [],
+      ) =>
+      ret(Have(e, Some(x), sub, body))
     | _ => ret(hole(tm))
     }
   | Bin(Proof(p1), tiles, Proof(p2)) as tm =>
```

</details>

`=` is the awkward token: it is also a prefix of `==` and `=>`, so typing either passes through a bare `=` that would switch a `have` to its named form. `insert_shard` therefore restores the plain form whenever the `=` shard doesn't end up placed, as it already did for `at`.

<details open>
<summary><code>src/haz3lcore/zipper/action/Insert.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/zipper/action/Insert.re" baseBlob="68ee5e6676f8d3129fa01889961436cc0967795e" -->

```diff
@@ -124,13 +124,14 @@ let insert_shard_core =
   };
 };
 
-/* Proof steps with a `with` or `at` variant share the plain step's
- * leading token, so they expand to the plain form and the later
- * `with`/`at` token switches the tile to the variant. This rewrites the
+/* Proof steps with a `with`, named (`=`) or `at` variant share the plain
+ * step's leading token, so they expand to the plain form and the later
+ * `with`/`=`/`at` token switches the tile to the variant. This rewrites the
  * nearest tile left of the caret that `variant` maps to a new family. The
  * scan stops at any other incomplete tile, since the token belongs to it.
  * The pieces between that tile and the caret are the variant's first
- * child, so they take its sort. */
+ * child, so they take its sort: the name in `assume h =` was typed as an
+ * expression and is a pattern once the `=` is down. */
 let switch_variant = (variant: Tile.t => option(Form.family), z: t): t => {
   let (pre, suf) = z.relatives.siblings;
   let rec go = (child: Segment.t, rev_before: list(Piece.t)) =>
```

</details>

<details open>
<summary><code>src/haz3lcore/zipper/action/Insert.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/zipper/action/Insert.re" baseBlob="68ee5e6676f8d3129fa01889961436cc0967795e" -->

```diff
@@ -171,6 +172,13 @@ let with_variant = (t: Tile.t): option(Form.family) =>
   switch (t.form, t.shards) {
   | (Compound(ProofAxiom), [0]) => Some(ProofAxiomWith)
   | (Compound(ProofAxiomRev), [0]) => Some(ProofAxiomRevWith)
+  | (Compound(ProofRevert), [0]) => Some(ProofRevertWith)
+  | _ => None
+  };
+
+let named_variant = (t: Tile.t): option(Form.family) =>
+  switch (t.form, t.shards) {
+  | (Compound(ProofHave), [0]) => Some(ProofHaveNamed)
   | _ => None
   };
 
```

</details>

<details open>
<summary><code>src/haz3lcore/zipper/action/Insert.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/zipper/action/Insert.re" baseBlob="68ee5e6676f8d3129fa01889961436cc0967795e" -->

```diff
@@ -180,11 +188,18 @@ let at_variant = (t: Tile.t): option(Form.family) =>
   | _ => None
   };
 
-/* "at" is a prefix of names like `atom`, so typing one passes through an
- * "at" token that switches an enclosing focus to its `at` form, and the
- * next keystroke removes that "at" shard again. An `at` form whose "at"
- * shard is not down is restored to the plain form. A real switch is
- * unaffected: insert_shard places the "at" in the same call. */
+/* "=" is a prefix of "==" and "=>", so typing either passes through an
+ * "=" token that switches an enclosing assume/have to its named
+ * form, and the next keystroke removes that "=" shard again. A named form
+ * whose "=" shard is not down is restored to the plain form. A real
+ * switch is unaffected: insert_shard places the "=" in the same call. */
+let plain_of_named_variant = (t: Tile.t): option(Form.family) =>
+  switch (t.form, t.shards) {
+  | (Compound(ProofHaveNamed), [0]) => Some(ProofHave)
+  | _ => None
+  };
+
+/* As for "=": "at" is a prefix of names like `atom`. */
 let plain_of_at_variant = (t: Tile.t): option(Form.family) =>
   switch (t.form, t.shards) {
   | (Compound(ProofFocusAt), [0]) => Some(ProofFocus)
```

</details>

<details open>
<summary><code>src/haz3lcore/zipper/action/Insert.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/zipper/action/Insert.re" baseBlob="68ee5e6676f8d3129fa01889961436cc0967795e" -->

```diff
@@ -205,6 +220,10 @@ let insert_shard =
   let z =
     t == "with" && Zipper.find_missing_shard(t, z) == None
       ? switch_variant(with_variant, z) : z;
+  let z =
+    t == "=" && Zipper.find_missing_shard(t, z) == None
+      ? switch_variant(named_variant, z)
+      : switch_variant(plain_of_named_variant, z);
   let z =
     t == "at" && Zipper.find_missing_shard(t, z) == None
       ? switch_variant(at_variant, z)
```

</details>

<details>
<summary><code>test/Test_Editing.re</code> · Typing `assume` in a proof hole gives its name, proposition and body slots.</summary>

<!-- changetour:hunk file="test/Test_Editing.re" summary="Typing `assume` in a proof hole gives its name, proposition and body slots." baseBlob="fb8fd5304450d11f8309315b91f64758715b144b" -->

```diff
@@ -6094,6 +6094,37 @@ let proof_word_tests = {
     | _ => None
     };
   };
+  /* The proof typed into a theorem's proof hole, as a term. `assume` has
+   * only its named form, so typing the keyword alone gives its name,
+   * proposition and body slots. */
+  let typed_proof = (text: string): Language.Proof.t => {
+    let z =
+      perform(
+        parse_with_caret("theorem t = 1 == 1 proof ¦ in t"),
+        string_to_ltr_actions(text),
+      );
+    switch (MakeTerm.from_zip_for_sem(z, ~root=Exp).term.term) {
+    | Theorem(_, _, proof, _) => proof
+    | _ => fail("not a theorem: " ++ text)
+    };
+  };
+  let assume_test = (text, expected) =>
+    test_case("`" ++ text ++ "` typed in a proof is an assume", `Quick, () =>
+      check(
+        option(triple(string, string, string)),
+        text,
+        Some(expected),
+        switch (typed_proof(text).term) {
+        | Assume(e, x, body) =>
+          Some((
+            Language.Exp.show_term(e.term),
+            Language.Pat.show_term(x.term),
+            Language.Proof.show_term(body.term),
+          ))
+        | _ => None
+        },
+      )
+    );
   let rewrite_test = (proof, expected) =>
     test_case(proof, `Quick, () =>
       check(
```

</details>

<details open>
<summary><code>test/Test_Editing.re</code></summary>

<!-- changetour:hunk file="test/Test_Editing.re" baseBlob="fb8fd5304450d11f8309315b91f64758715b144b" -->

```diff
@@ -6107,6 +6138,12 @@ let proof_word_tests = {
     in_case_rule("from"),
     in_case_rule("rewrite"),
     in_case_rule("rewriteleft"),
+    in_case_rule("assume"),
+    assume_test("assume", ("EmptyHole", "EmptyHole", "EmptyHole")),
+    assume_test(
+      "assume h = true => ?",
+      ("(Atom (Bool true))", "(Var \"h\")", "EmptyHole"),
+    ),
     rewrite_test("rewrite h end", ("Right", false)),
     rewrite_test("rewriteleft h end", ("Left", false)),
     rewrite_test("rewrite h with n = 1 end", ("Right", true)),
```

</details>

<details>
<summary><code>test/Test_ExpToSegment.re</code> · A left-nested chain ending in an assume prints with parens, so it keeps its scope when read back.</summary>

<!-- changetour:hunk file="test/Test_ExpToSegment.re" summary="A left-nested chain ending in an assume prints with parens, so it keeps its scope when read back." baseBlob="b6ff26288f03b54285e751f734a546279d710845" -->

```diff
@@ -1278,6 +1278,53 @@ let defensive_idempotence_tests = (
       {|Forall with arrow-type ascription|},
       {|forall f:(Int -> Int) -> f == f|},
     ),
+    /* The stepper builds left-nested chains. */
+    test_case(
+      {|Left-nested proof chain ending in an assume keeps its scope|},
+      `Quick,
+      () => {
+        let flatten_left = (p: Proof.t): Proof.t =>
+          switch (p.term) {
+          | Seq({term: Parens(inner), _}, rest) => {
+              ...p,
+              term: Seq(inner, rest),
+            }
+          | _ => p
+          };
+        let grouped =
+          Test_Evaluator_Prelude.parse_exp(
+            {|theorem t = 1 == 1 proof (step; assume h = 1 == 1 => ?); step in t|},
+          );
+        let left_nested =
+          grouped
+          |> Exp.map_term(~f_exp=(continue, e) =>
+               switch (e.term) {
+               | Theorem(p, stmt, proof, body) => {
+                   ...e,
+                   term: Theorem(p, stmt, flatten_left(proof), body),
+                 }
+               | _ => continue(e)
+               }
+             );
+        let reread =
+          Test_Evaluator_Prelude.parse_exp(editable_print(left_nested));
+        check(
+          bool,
+          "reads back with parens around the chain",
+          true,
+          Equality.(
+            equality({
+              ...syntactic_settings,
+              ignore_parens: false,
+            }).
+              exp
+          )(
+            reread,
+            grouped,
+          ),
+        );
+      },
+    ),
     defensive_idempotence_test(
       {|Fun with ascribed pattern|},
       {|fun (x : Int) -> x|},
```

</details>

<details open>
<summary><code>test/Test_ExpToSegment.re</code></summary>

<!-- changetour:hunk file="test/Test_ExpToSegment.re" baseBlob="b6ff26288f03b54285e751f734a546279d710845" -->

```diff
@@ -2086,6 +2133,15 @@ let proof_embedded_paren_tests = {
         focus(built_fun_ap(), refl),
         {|theorem t = 1 == 1 proof from (fun x -> 100 / x)(y) do rewrite refl end end in t|},
       ),
+      proof_paren_test(
+        {|assume hypothesis: fun in application head|},
+        Assume(
+          built_fun_ap(),
+          Pat.fresh(Var("h")),
+          Proof.fresh(EmptyHole),
+        ),
+        {|theorem t = 1 == 1 proof assume h = (fun x -> 100 / x)(y) => ? in t|},
+      ),
       /* A built `Seq` whose left arm is a wrapping form: the wrapping
          form's body slot extends rightward (P.fun_ is looser than P.semi),
          so without grouping parens `forall y => ?; step` reparses as
```

</details>

The explanations read each form in terms of the goal it leaves. Existing entries that used workarounds, such as `step` on an `if` to reach a `forall`, now use `assume`, and `rewrite` mentions facts in scope.

<details>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code> · Explanations and examples for assume, alias, generalize, revert, revert … with and have.</summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" summary="Explanations and examples for assume, alias, generalize, revert, revert … with and have." baseBlob="22538af77dca85fe934c8e0639205b2c3e065c2c" -->

```diff
@@ -256,9 +256,247 @@ let forall_step = (~pat_id: Id.t, ~body_id: Id.t): Simple.t => {
         sub_id: ProofForall1,
         term:
           mk_example(
-            "theorem t = if true then (forall x: Int -> x == x) else false proof step; forall x => rewrite refl end in 0",
+            "theorem t = true ==> (forall x: Int -> x == x) proof assume h = true => forall x => rewrite refl end in 0",
           ),
-        message: "`step` leaves the goal `forall x: Int -> x == x`; `forall x` names its variable, and `refl` closes `x == x`.",
+        message: "`assume h = true` leaves the goal `forall x: Int -> x == x`; `forall x` names its variable, and `refl` closes `x == x`.",
+      },
+    ],
+  };
+};
+
+let assume = (~name_id: Id.t, ~exp_id: Id.t, ~body_id: Id.t): Simple.t => {
+  let (nm, e, bd) = (pat("h"), exp("e"), proof_body());
+  {
+    group_id: ProofAssumeStep,
+    form_id: ProofAssumeStep,
+    abstract: (
+      [mk_assume([slot(nm), slot(e)]), space(), bd],
+      [
+        (Piece.id(nm), name_id),
+        (Piece.id(e), exp_id),
+        (Piece.id(bd), body_id),
+      ],
+    ),
+    explanation:
+      sprintf(
+        "On a goal `P ==> Q` whose `P` is the [*proposition*](%s), removes `P` from the goal and makes it a fact, under the [*name*](%s), for the [*rest of the proof*](%s), which proves `Q`. On any other goal the step is refused; `have` adds a fact to any goal. A nested `assume` with the same name hides this one: give it another name to keep both available. The name is only for the proof: it names a fact, not a value.",
+        exp_id |> Id.to_string,
+        name_id |> Id.to_string,
+        body_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofAssume1,
+        term:
+          mk_example(
+            "theorem t = forall x: Int -> forall y: Int -> x == 1 ==> y == 2 ==> x + y == 3 proof assume hx = x == 1 => assume hy = y == 2 => from x do rewrite hx end end; from y do rewrite hy end end; from 1 + 2 do step end; step in 0",
+          ),
+        message: "Each `assume` takes the goal's `P` as a fact: `hx` is `x == 1` and `hy` is `y == 2`. They rewrite `x` and `y`, and stepping closes `1 + 2 == 3`.",
+      },
+    ],
+  };
+};
+
+let generalize = (~exp_id: Id.t, ~body_id: Id.t): Simple.t => {
+  let (e, bd) = (exp("x"), proof_body());
+  {
+    group_id: ProofGeneralizeStep,
+    form_id: ProofGeneralizeStep,
+    abstract: (
+      [mk_generalize([slot(e)]), space(), bd],
+      [(Piece.id(e), exp_id), (Piece.id(bd), body_id)],
+    ),
+    explanation:
+      sprintf(
+        "Turns the named [*variable*](%s) back into a `forall`: the [*rest of the proof*](%s) proves `forall x -> goal`. Facts that mention the variable (from `assume` or `have`) leave scope inside, since they are about the old value.",
+        exp_id |> Id.to_string,
+        body_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofGeneralize1,
+        term:
+          mk_example(
+            "theorem t = forall n: Int -> n == n proof generalize n => forall n => rewrite refl end in 0",
+          ),
+        message: "`generalize n` turns the goal back into `forall n -> n == n`, and `forall n` names the variable again.",
+      },
+    ],
+  };
+};
+
+// Revert
+
+let revert = (~exp_id: Id.t, ~body_id: Id.t): Simple.t => {
+  let (e, bd) = (exp("fact"), proof_body());
+  {
+    group_id: ProofRevertStep,
+    form_id: ProofRevertStep,
+    abstract: (
+      [mk_revert([slot(e)]), space(), bd],
+      [(Piece.id(e), exp_id), (Piece.id(bd), body_id)],
+    ),
+    explanation:
+      sprintf(
+        "Moves the [*fact*](%s), given by name or written out, back into the goal: the [*rest of the proof*](%s) proves `fact ==> goal`. It adds no side condition, and the fact stays in scope. It lets steps work on the fact: rewrite the antecedent to `true` and drop it, or to `false`, and the implication is `true`.",
+        exp_id |> Id.to_string,
+        body_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofRevert1,
+        term:
+          mk_example(
+            "theorem t = forall x: Int -> x == 1 ==> x + 1 == 2 proof assume h = x == 1 => revert h => from x do rewrite h end end; from 1 == 1 do step end; from true ==> x + 1 == 2 do step end; from x do rewrite h end end; from 1 + 1 do step end; step in 0",
+          ),
+        message: "`revert h` puts the fact back into the goal, giving `x == 1 ==> x + 1 == 2`. Rewriting its `x` with `h` gives `1 == 1`, which evaluates to `true`, and evaluation drops the antecedent. `h` is still in scope, so it rewrites the other `x` too.",
+      },
+    ],
+  };
+};
+
+let revert_with =
+    (~exp_id: Id.t, ~var_id: Id.t, ~inst_id: Id.t, ~body_id: Id.t): Simple.t => {
+  let (e, vr, it, bd) = (exp("fact"), exp("x"), exp("e"), proof_body());
+  {
+    group_id: ProofRevertStep,
+    form_id: ProofRevertStep,
+    abstract: (
+      [mk_revert_with([slot(e), slot(vr), slot(it)]), space(), bd],
+      [
+        (Piece.id(e), exp_id),
+        (Piece.id(vr), var_id),
+        (Piece.id(it), inst_id),
+        (Piece.id(bd), body_id),
+      ],
+    ),
+    explanation:
+      sprintf(
+        "Moves one instance of the [*fact*](%s) into the goal: the fact must be a `forall` over the [*variable*](%s), which is set to the [*value*](%s), and the [*rest of the proof*](%s) gets that instance as an antecedent. The value must visibly terminate, and its side conditions are added here. This is how a `forall` fact is used at a value other than its own.",
+        exp_id |> Id.to_string,
+        var_id |> Id.to_string,
+        inst_id |> Id.to_string,
+        body_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofRevertWith1,
+        term:
+          mk_example(
+            "let f = fun x -> x + 1 in\ntheorem p = forall n: Int -> n == n proof rewrite refl end in\ntheorem g = f(2) == 3 proof revert p with n = 5 => from 5 == 5 do step end; from true ==> f(2) == 3 do step end; from f(2) do step end; from 2 + 1 do step end; from 3 == 3 do step end in 0",
+          ),
+        message: "`revert p with n = 5` puts the instance `5 == 5`, not the `forall`, into the goal. Evaluating it to `true` lets `step` drop the implication, leaving the original goal.",
+      },
+    ],
+  };
+};
+
+// Have
+
+let have = (~exp_id: Id.t, ~sub_id: Id.t, ~body_id: Id.t): Simple.t => {
+  let (e, sub, bd) = (exp("e"), proof("subproof"), proof_body());
+  {
+    group_id: ProofHaveStep,
+    form_id: ProofHaveStep,
+    abstract: (
+      [mk_have([slot(e), slot(sub)]), space(), bd],
+      [
+        (Piece.id(e), exp_id),
+        (Piece.id(sub), sub_id),
+        (Piece.id(bd), body_id),
+      ],
+    ),
+    explanation:
+      sprintf(
+        "Proves the [*proposition*](%s) in the [*subproof*](%s) and makes it a fact, named `have`, for the [*rest of the proof*](%s). It works on any goal. While the subproof is unfinished, the proposition is a side condition instead, and the theorem isn't proven until it is closed. Write `have <name> = <e> proof ...` to give the fact a name.",
+        exp_id |> Id.to_string,
+        sub_id |> Id.to_string,
+        body_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofHave1,
+        term:
+          mk_example(
+            "theorem t = forall z: Int -> z > 0 ==> z * z != 0 proof assume pos = z > 0 => have z != 0 proof rewrite nonzero_of_pos end => rewrite nonzero_mul end in 0",
+          ),
+        message: "The subproof derives `z != 0` from the assumption with the builtin rule `nonzero_of_pos`. That fact closes both side conditions `z != 0` of `rewrite nonzero_mul`.",
+      },
+    ],
+  };
+};
+
+// Hypothesis naming: the named `have` and `alias`
+
+let have_named =
+    (~name_id: Id.t, ~exp_id: Id.t, ~sub_id: Id.t, ~body_id: Id.t): Simple.t => {
+  let (nm, e, sub, bd) = (
+    pat("h"),
+    exp("e"),
+    proof("subproof"),
+    proof_body(),
+  );
+  {
+    group_id: ProofHaveNamedStep,
+    form_id: ProofHaveNamedStep,
+    abstract: (
+      [mk_have_named([slot(nm), slot(e), slot(sub)]), space(), bd],
+      [
+        (Piece.id(nm), name_id),
+        (Piece.id(e), exp_id),
+        (Piece.id(sub), sub_id),
+        (Piece.id(bd), body_id),
+      ],
+    ),
+    explanation:
+      sprintf(
+        "Proves the [*proposition*](%s) in the [*subproof*](%s) and makes it a fact for the [*rest of the proof*](%s) under the [*name*](%s) instead of `have`. Otherwise it is an unnamed `have`. A nested `have` takes the name `have` again and hides an outer one, but not this one. The name is only for the proof: it names a fact, not a value.",
+        exp_id |> Id.to_string,
+        sub_id |> Id.to_string,
+        body_id |> Id.to_string,
+        name_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofHaveNamed1,
+        term:
+          mk_example(
+            "theorem t = forall z: Int -> z > 0 ==> 8 / z == 8 / z proof assume pos = z > 0 => have nz = z != 0 proof rewrite nonzero_of_pos end => from 8 / z == 8 / z do rewrite refl end end in 0",
+          ),
+        message: "The subproof derives `z != 0` from the assumption, and the rest of the proof can use it as `nz`. That fact closes the division's side condition `z != 0`.",
+      },
+    ],
+  };
+};
+
+let alias = (~name_id: Id.t, ~exp_id: Id.t, ~body_id: Id.t): Simple.t => {
+  let (nm, e, bd) = (pat("h"), exp("fact"), proof_body());
+  {
+    group_id: ProofAliasStep,
+    form_id: ProofAliasStep,
+    abstract: (
+      [mk_alias([slot(nm), slot(e)]), space(), bd],
+      [
+        (Piece.id(nm), name_id),
+        (Piece.id(e), exp_id),
+        (Piece.id(bd), body_id),
+      ],
+    ),
+    explanation:
+      sprintf(
+        "Gives a fact in scope a second [*name*](%s) for the [*rest of the proof*](%s). The [*fact*](%s) is given as for `revert`: by name, or written out. Nothing else changes: no side condition, and the goal stays the same. Its use is to keep a fact available when a later step will hide its name: alias an `assume`'s fact before another `assume` of the same name. Writing the proposition out is the only way to reach a fact that is already hidden.",
+        name_id |> Id.to_string,
+        body_id |> Id.to_string,
+        exp_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofAlias1,
+        term:
+          mk_example(
+            "theorem t = forall x: Int -> forall y: Int -> x == 1 ==> y == 2 ==> x + y == 3 proof assume h = x == 1 => alias hx = h => assume h = y == 2 => from x do rewrite hx end end; from y do rewrite h end end; from 1 + 2 do step end; step in 0",
+          ),
+        message: "The second `assume` reuses the name `h` and hides the first. Aliasing the first as `hx` beforehand keeps it available.",
       },
     ],
   };
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code> · Each new form maps to its explanation.</summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" summary="Each new form maps to its explanation." baseBlob="22538af77dca85fe934c8e0639205b2c3e065c2c" -->

```diff
@@ -291,4 +529,40 @@ let rec single = (p: Proof.t): Simple.t =>
     focus(~selector_id=Exp.rep_id(selector), ~body_id=Proof.rep_id(body))
   | Forall(pat, body) =>
     forall_step(~pat_id=Pat.rep_id(pat), ~body_id=Proof.rep_id(body))
+  | Assume(e, h, body) =>
+    assume(
+      ~name_id=Pat.rep_id(h),
+      ~exp_id=Exp.rep_id(e),
+      ~body_id=Proof.rep_id(body),
+    )
+  | Alias(h, e, body) =>
+    alias(
+      ~name_id=Pat.rep_id(h),
+      ~exp_id=Exp.rep_id(e),
+      ~body_id=Proof.rep_id(body),
+    )
+  | Generalize(e, body) =>
+    generalize(~exp_id=Exp.rep_id(e), ~body_id=Proof.rep_id(body))
+  | Revert(e, None, body) =>
+    revert(~exp_id=Exp.rep_id(e), ~body_id=Proof.rep_id(body))
+  | Revert(e, Some((v, i)), body) =>
+    revert_with(
+      ~exp_id=Exp.rep_id(e),
+      ~var_id=Exp.rep_id(v),
+      ~inst_id=Exp.rep_id(i),
+      ~body_id=Proof.rep_id(body),
+    )
+  | Have(e, None, sub, body) =>
+    have(
+      ~exp_id=Exp.rep_id(e),
+      ~sub_id=Proof.rep_id(sub),
+      ~body_id=Proof.rep_id(body),
+    )
+  | Have(e, Some(h), sub, body) =>
+    have_named(
+      ~name_id=Pat.rep_id(h),
+      ~exp_id=Exp.rep_id(e),
+      ~sub_id=Proof.rep_id(sub),
+      ~body_id=Proof.rep_id(body),
+    )
   };
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="22538af77dca85fe934c8e0639205b2c3e065c2c" -->

```diff
@@ -81,7 +81,7 @@ let axiom = (~name_id: Id.t): Simple.t => {
     abstract: ([mk_axiom([slot(nm)])], [(Piece.id(nm), name_id)]),
     explanation:
       sprintf(
-        "Uses the [*fact*](%s) — a theorem or a builtin rule — as a rule: on a goal that matches its left side, replaces the goal with its right side; inside a `from`, rewrites just the focused part. A fact that is a proposition `P` rather than an equation reads as `P == true`, so it rewrites `P` to `true`. A name means the nearest fact with that name. A rule with `==>` conditions adds them as side conditions of this step. Add `with x = e` when matching can't determine one of the rule's variables.",
+        "Uses the [*fact*](%s) — a theorem, a builtin rule, or a fact in scope such as `assume` or `have` — as a rule: on a goal that matches its left side, replaces the goal with its right side; inside a `from`, rewrites just the focused part. A fact that is a proposition `P` rather than an equation reads as `P == true`, so it rewrites `P` to `true`. A name means the nearest fact with that name; `alias` reaches one that a nearer fact hides. A rule with `==>` conditions adds them as side conditions of this step. Add `with x = e` when matching can't determine one of the rule's variables.",
         name_id |> Id.to_string,
       ),
     examples: [
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="22538af77dca85fe934c8e0639205b2c3e065c2c" -->

```diff
@@ -122,7 +122,7 @@ let axiom_with = (~name_id: Id.t, ~var_id: Id.t, ~inst_id: Id.t): Simple.t => {
         sub_id: ProofAxiomWith1,
         term:
           mk_example(
-            "let f = fun x -> x + 1 in\ntheorem lem = forall n: Int -> n == 1 ==> f(2) == 3 proof ? in\ntheorem g = f(2) == 3 proof from f(2) do rewrite lem with n = 1 end end; step in 0",
+            "let f = fun x -> x + 1 in\ntheorem lem = forall n: Int -> n == 1 ==> f(2) == 3 proof assume h = n == 1 => from f(2) do step end; from 2 + 1 do step end; step in\ntheorem g = f(2) == 3 proof from f(2) do rewrite lem with n = 1 end end; step in 0",
           ),
         message: "`lem`'s variable `n` appears only in its condition, so matching `f(2)` can't determine it, and without `with` the step is refused. `with n = 1` sets it; the condition `1 == 1` is this step's side condition, which evaluation closes.",
       },
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="22538af77dca85fe934c8e0639205b2c3e065c2c" -->

```diff
@@ -179,7 +179,7 @@ let axiomrev_with = (~name_id: Id.t, ~var_id: Id.t, ~inst_id: Id.t): Simple.t =>
         sub_id: ProofAxiomRevWith1,
         term:
           mk_example(
-            "let f = fun x -> x + 1 in\ntheorem lem = forall n: Int -> n == 1 ==> f(2) == 3 proof ? in\ntheorem g = 3 == f(2) proof from 3 do rewriteleft lem with n = 1 end end; rewrite refl end in 0",
+            "let f = fun x -> x + 1 in\ntheorem lem = forall n: Int -> n == 1 ==> f(2) == 3 proof assume h = n == 1 => from f(2) do step end; from 2 + 1 do step end; step in\ntheorem g = 3 == f(2) proof from 3 do rewriteleft lem with n = 1 end end; rewrite refl end in 0",
           ),
         message: "Right to left, `lem` turns the `3` into `f(2)`, so the two sides are equal. `lem`'s `n` appears in neither side, so `with n = 1` is what lets it apply; its condition `1 == 1` is this step's side condition.",
       },
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="22538af77dca85fe934c8e0639205b2c3e065c2c" -->

```diff
@@ -247,7 +247,7 @@ let forall_step = (~pat_id: Id.t, ~body_id: Id.t): Simple.t => {
     ),
     explanation:
       sprintf(
-        "Names the [*variable*](%s) of a `forall` goal; the [*rest of the proof*](%s) proves the body for it, an unknown value. A theorem's outer `forall`s are named for you, so this is for a `forall` a later goal starts with.",
+        "Names the [*variable*](%s) of a `forall` goal; the [*rest of the proof*](%s) proves the body for it, an unknown value. A theorem's outer `forall`s are named for you, so this is for a `forall` a later goal starts with, such as after `assume` or `generalize`.",
         pat_id |> Id.to_string,
         body_id |> Id.to_string,
       ),
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/OpExp.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/OpExp.re" baseBlob="325eca7e74aa61693c070a60bdcd2bbc334fa84c" -->

```diff
@@ -830,7 +830,7 @@ let bool_implies_exp = (~left_id: Id.t, ~right_id: Id.t): form => {
     binop_explanation(
       ~left_id,
       ~right_id,
-      "Material implication. If the [*left operand*](%s) evaluates to `false`, the whole expression evaluates to `true` without evaluating the [*right operand*](%s). Otherwise, evaluates to the right operand. In a proof the connectives are read symmetrically (Kleene), so their laws — `impl_def` (`a ==> b` is `!a || b`), commutativity, associativity, De Morgan, `impl_true` — are built-in axioms you can cite.",
+      "Material implication. If the [*left operand*](%s) evaluates to `false`, the whole expression evaluates to `true` without evaluating the [*right operand*](%s). Otherwise, evaluates to the right operand. In a proof the connectives are read symmetrically (Kleene), so their laws — `impl_def` (`a ==> b` is `!a || b`), commutativity, associativity, De Morgan, `impl_true` — are built-in axioms you can cite. A goal `a ==> b` is also what `assume h = a` introduces, and what `revert` produces from a fact in scope.",
     ),
   examples: [bool_implies1_ex, bool_implies2_ex],
 };
```

</details>

<details open>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="a40224090f7db367ad5afb03c252a353529d9567" -->

```diff
@@ -928,7 +946,17 @@ let proof_sources = [
   "theorem t = (true && false) == (false && true) proof from true && false do rewrite and_comm end end in 0",
   "theorem t = (true && false) == (false && true) proof from false && true do rewriteleft and_comm end end in 0",
   "theorem t = forall x -> x == x proof forall x => from x == x do rewrite refl end end in 0",
+  "theorem t = forall n: Int -> n == 1 ==> n == 1 proof assume h = n == 1 => from n == 1 do rewrite h end end in 0",
+  "theorem t = forall x -> x == 1 proof have 1 == 1 proof from 1 == 1 do rewrite refl end end => ? in 0",
+  "theorem t = forall x -> x == 1 proof have h = 1 == 1 proof from 1 == 1 do rewrite refl end end => ? in 0",
+  "theorem inv = forall w -> w / w == 1 proof ? in theorem t = forall n -> n / n == 1 proof generalize n => forall n => from n / n do rewrite inv end end in 0",
   "let f = fun x -> x + 1 in theorem lem = forall n: Int -> n == 1 ==> f(2) == 3 proof ? in theorem g = f(2) == 3 proof from f(2) do rewrite lem with n = 1 end end in 0",
+  "let f = fun x -> x + 1 in theorem p = forall n: Int -> n + 0 == n proof ? in theorem g = f(2) == 3 proof revert p with n = 5 => ? in 0",
+  "theorem t = forall n: Int -> forall m: Int -> n == n proof cases n > 0 | true => alias hn = case_eq => cases m > 0 | true => revert hn => ? | false => ? end | false => ? end in 0",
+  "theorem t = forall n: Int -> n > 0 ==> n != 0 proof assume h = n > 0 => cases n > 0 | true => revert case_eq => ? | false => ? end in 0",
+  "theorem t = forall x: Int -> forall y: Int -> x == 1 ==> y == 2 ==> x == x proof assume h = x == 1 => assume hy = y == 2 => revert hy => ? in 0",
+  "theorem t = forall n: Int -> n == 1 ==> n == n proof assume h = n == 1 => alias hn = h => from n == n do rewrite refl end end in 0",
+  "type Nt = +Z+S(Nt) in let pos = fun e -> case e | Z => true | S(b) => true end in theorem t = forall e: Nt -> pos(e) proof induction e | Z => from pos(Z) do step end | S(b) => revert pos(b) => from pos(b) do rewrite ih_b end end end in 0",
 ];
 
 let parse_exp = (s: string) =>
```

</details>

<details open>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="a40224090f7db367ad5afb03c252a353529d9567" -->

```diff
@@ -939,6 +967,9 @@ let parse_exp = (s: string) =>
 
 let test_cursor_on_proof_step_explains = () => {
   let seen = ref(0);
+  /* Assert the sources really parse into the naming forms rather than
+     degrading to holes, which the loop below would skip in silence. */
+  let named = ref([]);
   List.iter(
     ~f=
       src => {
```

</details>

<details open>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="a40224090f7db367ad5afb03c252a353529d9567" -->

```diff
@@ -955,6 +986,12 @@ let test_cursor_on_proof_step_explains = () => {
               | EvalStep => ()
               | _ =>
                 incr(seen);
+                switch (user_term.term) {
+                | Assume(_) => named := ["assume", ...named^]
+                | Have(_, Some(_), _, _) => named := ["have", ...named^]
+                | Alias(_) => named := ["alias", ...named^]
+                | _ => ()
+                };
                 let (color_map, _) =
                   ET.color_map_of(~globals, ET.decide(~docs, Some(info)));
                 Alcotest.check(
```

</details>

<details open>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="a40224090f7db367ad5afb03c252a353529d9567" -->

```diff
@@ -978,6 +1015,17 @@ let test_cursor_on_proof_step_explains = () => {
     true,
     seen^ >= 20,
   );
+  List.iter(
+    ~f=
+      shape =>
+        Alcotest.check(
+          Alcotest.bool,
+          shape ++ ": source parsed into the named form",
+          true,
+          List.mem(named^, shape, ~equal=String.equal),
+        ),
+    ["assume", "have", "alias"],
+  );
 };
 
 let tests = (
```

</details>

## Blocks in the stepper

The stepper draws each form as a block. `assume`, `revert` and `generalize` hand their body a new goal, so the body nests as a chain of its own, like a `forall`. `have` and `alias` keep the goal: `alias` continues the outer chain, and `have` gets a new `Premises` kind with the subproof as an arm and the rest of the proof continuing below it. A have's two premises are drawn as goals, so its row lists no side conditions.

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="295b8da6324c476ae64aac6504b015c1c4124b19" -->

```diff
@@ -8,8 +8,8 @@ open Poly;
  *
  * Each step of a `;` chain is a row, showing the goal the step starts
  * from. A chain that ends in a step gets one more row, the step's
- * outgoing goal, where the proof continues. A form's body and a focus's
- * steps are chains of their own, nested in the form's row. A focus of one step is
+ * outgoing goal, where the proof continues. A form's body, a have's two
+ * premises and a focus's steps are chains of their own, nested in the form's row. A focus of one step is
  * drawn as that step, so it nests nothing. */
 
 [@deriving (show({with_path: false}), sexp, yojson)]
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="295b8da6324c476ae64aac6504b015c1c4124b19" -->

```diff
@@ -51,8 +51,12 @@ and kind =
   | End
 and nested =
   | Leaf
-  /* The body of a forall. */
+  /* The body of forall, assume, revert, generalize or alias. */
   | Body(list(t))
+  | Premises({
+      sub: list(t),
+      body: list(t),
+    })
   /* The steps of a focus of more than one step. */
   | Focus(list(t));
 
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="295b8da6324c476ae64aac6504b015c1c4124b19" -->

```diff
@@ -91,6 +95,12 @@ let rec split = (p: Proof.t): (Proof.t, option(Proof.t)) => {
   };
 };
 
+let is_alias = (step: Proof.t) =>
+  switch (step.term) {
+  | Alias(_) => true
+  | _ => false
+  };
+
 /* The one step of a focus drawn as that step's line: a step with no
  * nested rows of its own. */
 let single_step = (focus: Proof.t): option(Proof.t) =>
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="295b8da6324c476ae64aac6504b015c1c4124b19" -->

```diff
@@ -106,25 +116,35 @@ let single_step = (focus: Proof.t): option(Proof.t) =>
     | Seq(_)
     | Parens(_)
     | Focus(_)
-    | Forall(_) => None
+    | Forall(_)
+    | Assume(_)
+    | Alias(_)
+    | Generalize(_)
+    | Revert(_)
+    | Have(_) => None
     };
   | _ => None
   };
 
-/* A form proving a goal of its own (forall) passes
+/* A form proving a goal of its own (forall, assume, ...) passes
  * its goal through until its body closes it, so the proof doesn't go on
  * after it. */
 let passes_goal_through = (step: Proof.t): bool =>
   switch (unparen(step).term) {
-  | Forall(_) => true
+  | Forall(_)
+  | Assume(_)
+  | Revert(_)
+  | Generalize(_) => true
   | EmptyHole
   | Invalid(_)
   | MultiHole(_)
   | Seq(_)
   | Parens(_)
   | AxiomStep(_)
   | EvalStep
-  | Focus(_) => false
+  | Focus(_)
+  | Alias(_)
+  | Have(_) => false
   };
 
 /* The rows of the chain `proof`. With `open_end` off, a step can't be
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="295b8da6324c476ae64aac6504b015c1c4124b19" -->

```diff
@@ -157,6 +177,9 @@ let rec chain =
     | None => None
     };
   let nested = chain(~proof_map, ~open_end=true);
+  /* `have` and `alias` keep their goal, so their body is the rest of this
+   * chain. */
+  let rest = chain(~proof_map, ~open_end);
   let acts_on =
     switch (step.term) {
     /* The checker starts a focus's body from the occurrence it selected. */
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="295b8da6324c476ae64aac6504b015c1c4124b19" -->

```diff
@@ -199,7 +227,20 @@ let rec chain =
             : Leaf,
         ),
       )
-    | Forall(_, body) => row(Step(Body(nested(body))))
+    | Forall(_, body)
+    | Assume(_, _, body)
+    | Revert(_, _, body)
+    | Generalize(_, body) => row(Step(Body(nested(body))))
+    | Alias(_, _, body) => row(Step(Body(rest(body))))
+    | Have(_, _, sub, body) =>
+      row(
+        Step(
+          Premises({
+            sub: nested(sub),
+            body: rest(body),
+          }),
+        ),
+      )
     /* `split` leaves neither at the head. */
     | Parens(_)
     | Seq(_, _) => row(Step(Leaf))
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="295b8da6324c476ae64aac6504b015c1c4124b19" -->

```diff
@@ -208,6 +249,10 @@ let rec chain =
   | (Some(tail), _) => [row, ...chain(~proof_map, ~open_end, tail)]
   /* A hole at the end already stands for "the proof continues here". */
   | (None, Hole) => [row]
+  /* `have` and `alias` keep their goal, so their body's own last row is
+   * where the proof continues. */
+  | (None, Step(Premises(_))) => [row]
+  | (None, Step(Body(_))) when is_alias(step) => [row]
   | (None, Step(_) | End) => [
       row,
       {
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="295b8da6324c476ae64aac6504b015c1c4124b19" -->

```diff
@@ -236,6 +281,13 @@ let of_theorem = (~proof_map: ProofMap.t, proof: Proof.t): list(t) => {
             kind:
               switch (row.kind) {
               | Step(Body(rows)) => Step(Body(closed(rows)))
+              | Step(Premises({sub, body})) =>
+                Step(
+                  Premises({
+                    sub: closed(sub),
+                    body: closed(body),
+                  }),
+                )
               | Step(Focus(rows)) => Step(Focus(closed(rows)))
               | Step(Leaf)
               | Hole
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code> · continuation: the rows that carry on a step's goal, so have and alias don't end the chain.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" summary="continuation: the rows that carry on a step's goal, so have and alias don't end the chain." baseBlob="295b8da6324c476ae64aac6504b015c1c4124b19" -->

```diff
@@ -290,22 +343,35 @@ let ctx = (row: t): option(SemanticCtx.t) =>
   Option.map(~f=(e: ProofMap.entry) => e.ctx, row.entry);
 
 /* The side conditions a step row shows: the obligations its step
- * incurs. */
+ * incurs. A have's two premises are drawn as its own goals, the sub-proof
+ * arm and the goal continuing below it, so it shows none. */
 let side_conditions = (row: t): list(Obligation.t) =>
   switch (row.kind, row.entry) {
+  | (Step(Premises(_)), _)
   | (Hole | End, _)
   | (Step(_), None) => []
   | (Step(Leaf | Body(_) | Focus(_)), Some(entry)) => entry.obligations
   };
 
-/* Whether the step's arms take its goal over, so that nothing follows it
- * in the chain: a form's body. (A focus hands back the rewritten one.) */
-let hands_off_goal = (row: t): bool =>
+/* The rows that carry on a step's own goal. `have` and `alias` keep the
+ * goal, so their body reads as the rest of the outer chain. */
+let continuation = (row: t): option(list(t)) =>
   switch (row.kind) {
-  | Step(Body(_)) => true
-  | Step(Leaf | Focus(_))
+  | Step(Premises({body, _})) => Some(body)
+  | Step(Body(rows)) when is_alias(row.step) => Some(rows)
+  | Step(Leaf | Body(_) | Focus(_))
   | Hole
-  | End => false
+  | End => None
+  };
+
+/* Whether the step's arms take its goal over, so that nothing follows it
+ * in the chain: a form's body. (`have` and `alias`
+ * keep the goal, and a focus hands back the rewritten one.) */
+let hands_off_goal = (row: t): bool =>
+  switch (row.kind, continuation(row)) {
+  | (Step(Body(_)), None) => true
+  | (Step(Body(_) | Leaf | Premises(_) | Focus(_)), _)
+  | (Hole | End, _) => false
   };
 
 /* How a step is drawn between its row and the next. */
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="295b8da6324c476ae64aac6504b015c1c4124b19" -->

```diff
@@ -327,11 +393,10 @@ let layout = (row: t, ~expanded: list(int)): layout => {
     List.dedup_and_sort(~compare=Int.compare, expanded)
     |> List.filter(~f=i => i >= 0 && i < count);
   let arms =
-    switch (row.kind) {
-    | Step(Body(_) | Focus(_)) => true
-    | Step(Leaf)
-    | Hole
-    | End => false
+    switch (row.kind, continuation(row)) {
+    | (Step(Body(_)), Some(_)) => false
+    | (Step(Body(_) | Premises(_) | Focus(_)), _) => true
+    | (Step(Leaf) | Hole | End, _) => false
     };
   conditions == [] && !arms
     ? Line
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="d5de9aba0c6821b42aaef5961e6f7dc33fab3e16" -->

```diff
@@ -2300,6 +2323,17 @@ module View = {
           ~dots,
           ~block,
           (),
+        )
+        @ (
+          switch (Rows.continuation(row)) {
+          | Some(rows) =>
+            rows_view(
+              ~top,
+              ~prev_broken=Rows.Status.broken_mark(status),
+              rows,
+            )
+          | None => []
+          }
         );
       | Hole
       | End =>
```

</details>

<details open>
<summary><code>src/web/www/style/stepper.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/stepper.css" baseBlob="2b76bafcf17836c1efcb195a1d8347f4326177e0" -->

```diff
@@ -728,8 +728,8 @@
 
 /* Prover: a step's block ------------------------------------------------
  *
- * A step with goals of its own (a form's body) or with side conditions
- * shown open draws a block in place of
+ * A step with goals of its own (a form's body, have's
+ * sub-proof) or with side conditions shown open draws a block in place of
  * the line to the next row: a C open to the right, with the step's
  * lozenge on its top edge, in the column the other lozenges use. Each
  * section is a C: a bar naming what it adds, over a light slot holding
```

</details>

Each block's bar says what the step adds: `assume P as h`, `revert e into the goal as a premise`, `first have P as have`. A fact's name gets its own sub-editor slot. While the proposition is a hole the bar offers a box to type it into, and once it is written the bar names the fact. The picker writes each form with hole arguments and puts the caret in the first.

<details open>
<summary><code>src/web/app/editors/stepper/StepperPicker.re</code> · Picker terms for assume, revert, generalize and have, and where the caret lands in each.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperPicker.re" summary="Picker terms for assume, revert, generalize and have, and where the caret lands in each." baseBlob="29f53894617944d784bc6fdb5f3f4ab7503e5db7" -->

```diff
@@ -43,13 +43,37 @@ module Terms = {
    * new scope. Because `;` prints flat, inserting one before a step
    * reparses with that step and the rest of the chain inside the new
    * scope, which is the intended reading. */
+  /* `assume <name> = <exp> => ?`. */
+  let assume = (~name: Var.t, ~exp: Exp.t): TermBase.Proof.term =>
+    Assume(embed_exp(exp), Pat.fresh(Var(name)), Proof.fresh(EmptyHole));
+
+  let revert = (~exp: Exp.t): TermBase.Proof.term =>
+    Revert(embed_exp(exp), None, Proof.fresh(EmptyHole));
+
+  let generalize = (~exp: Exp.t): TermBase.Proof.term =>
+    Generalize(embed_exp(exp), Proof.fresh(EmptyHole));
+
+  /* `have <exp> proof ? => ?`: the subproof starts as a hole too. */
+  let have = (~exp: Exp.t): TermBase.Proof.term =>
+    Have(
+      embed_exp(exp),
+      None,
+      Proof.fresh(EmptyHole),
+      Proof.fresh(EmptyHole),
+    );
+
   /* The id of a form's argument, child 0 of its tile. `embed_exp`
    * freshens ids, so a caller can only read this back off the term. The
    * printer stamps it onto the argument's pieces, so it is also where the
    * caret lands to type into a freshly inserted form. */
   let rec arg_id = (t: TermBase.Proof.term): option(Id.t) =>
     switch (t) {
     | Parens(inner) => arg_id(inner.term)
+    | Assume(e, _, _)
+    | Alias(_, e, _)
+    | Revert(e, _, _)
+    | Generalize(e, _)
+    | Have(e, _, _, _) => Some(Exp.rep_id(e))
     | Forall(p, _) => Some(Pat.rep_id(p))
     | EmptyHole
     | Invalid(_)
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="d5de9aba0c6821b42aaef5961e6f7dc33fab3e16" -->

```diff
@@ -985,10 +987,12 @@ module Update = {
 };
 
 module Focus = {
-  /* Which sub-editor of a step: a form's argument. */
+  /* Which sub-editor of a step: a form's argument, or the name it gives a
+   * fact. */
   [@deriving (show({with_path: false}), sexp, yojson)]
   type slot =
-    | Arg;
+    | Arg
+    | Name;
 
   [@deriving (show({with_path: false}), sexp, yojson)]
   type t =
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="d5de9aba0c6821b42aaef5961e6f7dc33fab3e16" -->

```diff
@@ -1940,6 +1949,7 @@ module View = {
     let bar_keyword = text => div_c("step-arm-keyword", [Node.text(text)]);
     let bar_word = text => div_c("step-arm-word", [Node.text(text)]);
     let derived = any => div_c("step-arm-code", [code(any)]);
+    let derived_name = name => derived(Exp(Exp.fresh(Var(name))));
     /* `: <type>` for a variable a step binds, as its body's first row
      * sees it: the statics give a proof's binder no type of its own. */
     let typed_var = (p: Pat.t, rows: list(Rows.t)) =>
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="d5de9aba0c6821b42aaef5961e6f7dc33fab3e16" -->

```diff
@@ -2013,6 +2023,19 @@ module View = {
         step.term,
       ) {
       | (None, _, _, _) => Ui_effect.Ignore
+      /* The bar of an `assume` or `have` has a box to type the
+       * proposition into only while it is a hole; once written, the bar
+       * names the fact. */
+      | (
+          Some(patch),
+          None,
+          Some(arg_id),
+          Assume({term: EmptyHole, _}, _, _) |
+          Have({term: EmptyHole, _}, _, _, _),
+        ) =>
+        into(patch, arg_id, Arg)
+      | (Some(patch), None, Some(_), Assume(_) | Have(_)) =>
+        write_patch(row, steps, patch)
       | (Some(patch), None, Some(arg_id), _) => into(patch, arg_id, Arg)
       | (Some(patch), None, None, _)
       | (Some(patch), Some(_), _, _) => write_patch(row, steps, patch)
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="d5de9aba0c6821b42aaef5961e6f7dc33fab3e16" -->

```diff
@@ -2448,13 +2482,29 @@ module View = {
       ];
       let dark = sections => [div_c("step-section arm", sections)];
       /* The step's `i`-th child in the proof text, edited in place. */
-      let editor = (i, fallback) =>
+      let editor = (~slot=Focus.Arg, i, fallback) =>
         splice(
           ~step,
-          ~slot=Arg,
+          ~slot,
           ~target=SubEditor.Target.child(~anchor=Proof.rep_id(step), i),
           fallback,
         );
+      /* `assume`'s and `have`'s fact: its proposition, then its name. A
+       * named form puts the name first in the text, at child 0. */
+      let named_fact = (prop: Exp.t, name: Pat.t) => [
+        editor(1, Exp(prop)),
+        bar_word("as"),
+        editor(~slot=Name, 0, Pat(name)),
+      ];
+      let fact = (prop: Exp.t, name: option(Pat.t), ~default) =>
+        switch (name) {
+        | Some(name) => named_fact(prop, name)
+        | None => [
+            editor(0, Exp(prop)),
+            bar_word("as"),
+            derived_name(default),
+          ]
+        };
       switch (nested, step.term) {
       | (Body(rows), Forall(p, _)) =>
         dark(
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code> · The bars of the assume, revert, generalize and have blocks.</summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" summary="The bars of the assume, revert, generalize and have blocks." baseBlob="d5de9aba0c6821b42aaef5961e6f7dc33fab3e16" -->

```diff
@@ -2464,10 +2514,51 @@ module View = {
             chain(rows),
           ),
         )
+      | (Body(rows), Assume(e, name, _)) =>
+        dark(
+          arm([bar_keyword("assume")] @ named_fact(e, name), chain(rows)),
+        )
+      | (Body(rows), Revert(e, inst, _)) =>
+        let with_ =
+          switch (inst) {
+          | Some((var, value)) => [
+              bar_word("with"),
+              editor(1, Exp(var)),
+              bar_word("="),
+              editor(2, Exp(value)),
+            ]
+          | None => []
+          };
+        dark(
+          arm(
+            [bar_keyword("revert"), editor(0, Exp(e))]
+            @ with_
+            @ [bar_word("into the goal as a premise")],
+            chain(rows),
+          ),
+        );
+      | (Body(rows), Generalize(e, _)) =>
+        dark(
+          arm(
+            [
+              bar_keyword("generalize"),
+              editor(0, Exp(e)),
+              bar_word("back into a forall"),
+            ],
+            chain(rows),
+          ),
+        )
+      | (Premises({sub, _}), Have(e, name, _, _)) =>
+        dark(
+          arm(
+            [bar_keyword("first have")] @ fact(e, name, ~default="have"),
+            chain(sub),
+          ),
+        )
       /* Not an arm: the part the goal above underlines, rewritten in a box
        * an arrow runs to from that part, as the write box's does. */
       | (Focus(rows), Focus(_)) => focus_box(row, rows)
-      | (Leaf | Body(_) | Focus(_), _) => []
+      | (Leaf | Body(_) | Premises(_) | Focus(_), _) => []
       };
     }
     /* A focus's steps, in a box an arrow runs to from the part they
```

</details>

<details>
<summary><code>test/Test_EditorTransform.re</code> · A patched-in form keeps its empty argument's id, so the caret can jump into it.</summary>

<!-- changetour:hunk file="test/Test_EditorTransform.re" summary="A patched-in form keeps its empty argument's id, so the caret can jump into it." baseBlob="9c28cc1e3bad8f2b883037bfe42b64c6c4428434" -->

```diff
@@ -173,6 +173,43 @@ let patch_proof = (~reflow=true, target_src: string, replacement_src: string) =>
 let tests = (
   "EditorTransform",
   [
+    /* The step-picker inserts a wrapping form with an empty argument and
+       then jumps the caret into it (StepperPicker.Terms.arg_id). That jump
+       keys off the argument term's
+       rep id, so the id must survive the patch: `ExpToSegment` emits an
+       EmptyHole as a Grout stamped with the term's id, and the splice must
+       carry that Grout through unchanged. If it didn't, the inserted slot
+       would render but never take the caret. */
+    test_case(
+      "proof patch preserves an empty argument's id",
+      `Quick,
+      () => {
+        let z = parse_zipper("theorem t = 1 == 1 proof ? in t");
+        let arg = Exp.fresh(EmptyHole);
+        let arg_id = Exp.rep_id(arg);
+        let replacement =
+          Proof.fresh(
+            Assume(arg, Pat.fresh(Var("h")), Proof.fresh(EmptyHole)),
+          );
+        let out =
+          patch_proof_zipper(z, ~select=find_theorem_proof, replacement);
+        check_contains(
+          ~msg="the form is written with a hole argument",
+          serialize(out),
+          "assume h = ?",
+        );
+        check(
+          bool,
+          "the argument hole's id is present in the patched segment",
+          true,
+          List.mem(
+            Haz3lcore.Segment.ids(Haz3lcore.Zipper.unselect_and_zip(out)),
+            arg_id,
+            ~equal=Id.equal,
+          ),
+        );
+      },
+    ),
     test_case(
       "root transform rewrites the root expression",
       `Quick,
```

</details>

<details open>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="88faac3f7b2536cf1f9ee008d63fa680fee4a4d7" -->

```diff
@@ -132,6 +132,12 @@ let body = (row: Rows.t): list(Rows.t) =>
   | _ => Alcotest.fail("not a form with a body: " ++ kind(row))
   };
 
+let premises = (row: Rows.t): (list(Rows.t), list(Rows.t)) =>
+  switch (row.kind) {
+  | Step(Premises({sub, body})) => (sub, body)
+  | _ => Alcotest.fail("not a have: " ++ kind(row))
+  };
+
 let first = (rows: list(Rows.t)): Rows.t =>
   switch (rows) {
   | [row, ..._] => row
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · Stepper scopes: an assume's body and a have's premises render as nested chains with the checker's goals.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="Stepper scopes: an assume's body and a have's premises render as nested chains with the checker's goals." baseBlob="88faac3f7b2536cf1f9ee008d63fa680fee4a4d7" -->

```diff
@@ -321,6 +327,240 @@ module Walk = {
         check(string, "it proves the goal", "true", goal(last(f.rows)));
       },
     ),
+    test_case(
+      "a step that doesn't apply is broken",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            "theorem t = forall x: Int -> x == 1 ==> 1 + 1 == 2 proof assume h = x == 1 => from 1 do rewrite h end end in t",
+          );
+        let row = first(body(first(f.rows)));
+        switch (Rows.Status.of_row(row)) {
+        | Broken(RuleDoesNotApply(_)) => ()
+        | status =>
+          Alcotest.fail(
+            "status: "
+            ++ (
+              Rows.Status.broken_mark(status)
+              |> Option.value_map(~default="not broken", ~f=ProofMark.show)
+            ),
+          )
+        };
+      },
+    ),
+  ];
+};
+
+/* A form's body, and a have's premises, are chains of their own, with
+ * the goal and scope the checker gave them. */
+module Scopes = {
+  let assume_src = {|theorem t = forall x -> x == 1 ==> x == 1 proof assume h = x == 1 => from x do rewrite h end end; from 1 == 1 do rewrite refl end end in t|};
+  let have_src = {|theorem t = forall x -> x == 1 proof have 1 == 1 proof ? => ? in t|};
+
+  let tests = [
+    test_case(
+      "assume: the body renders as nested rows",
+      `Quick,
+      () => {
+        let f = Fixture.mk(assume_src);
+        check(
+          list(string),
+          "outer rows",
+          ["assume", "end"],
+          kinds(f.rows),
+        );
+        check(
+          list(string),
+          "body rows",
+          ["h", "refl", "end"],
+          kinds(body(first(f.rows))),
+        );
+      },
+    ),
+    test_case(
+      "assume: the body's scope has the `h` hypothesis",
+      `Quick,
+      () => {
+        let f = Fixture.mk(assume_src);
+        check(
+          option(string),
+          "the hypothesis",
+          Some("x == 1"),
+          List.Assoc.find(
+            facts(first(body(first(f.rows)))),
+            "h",
+            ~equal=String.equal,
+          ),
+        );
+        check(
+          bool,
+          "and the assume itself is checked without it",
+          false,
+          List.Assoc.mem(facts(first(f.rows)), "h", ~equal=String.equal),
+        );
+      },
+    ),
+    test_case(
+      "assume: implication intro strips the antecedent from the body's goal",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            "theorem t = forall x -> x == 2 ==> x + 1 == 3 proof assume h = x == 2 => ? in t",
+          );
+        check(
+          string,
+          "the body's goal",
+          "x + 1 == 3",
+          goal(first(body(first(f.rows)))),
+        );
+      },
+    ),
+    test_case(
+      "revert: the body's goal is the fact implying the old goal",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            "theorem t = forall x -> x == 1 ==> x == 1 proof assume h = x == 1 => revert x == 1 => ? in t",
+          );
+        let revert = first(body(first(f.rows)));
+        check(string, "the row", "revert", kind(revert));
+        let hole = first(body(revert));
+        check(string, "the body's goal", "x == 1 ==> x == 1", goal(hole));
+        check(
+          bool,
+          "the reverted fact is still citable",
+          true,
+          List.Assoc.mem(facts(hole), "h", ~equal=String.equal),
+        );
+      },
+    ),
+    test_case(
+      "generalize: the body's goal is re-quantified, without facts about the variable",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            "theorem t = forall x -> x == 1 ==> x == x proof assume h = x == 1 => generalize x => ? in t",
+          );
+        let generalize = first(body(first(f.rows)));
+        check(
+          bool,
+          "the hypothesis is in scope before the generalize",
+          true,
+          List.Assoc.mem(facts(generalize), "h", ~equal=String.equal),
+        );
+        let hole = first(body(generalize));
+        switch (hole.goal |> Option.map(~f=Exp.term_of)) {
+        | Some(Forall(_)) => ()
+        | _ => Alcotest.fail("the body's goal is not re-quantified")
+        };
+        check(
+          bool,
+          "and gone inside it",
+          false,
+          List.Assoc.mem(facts(hole), "h", ~equal=String.equal),
+        );
+      },
+    ),
+    test_case(
+      "have: the subproof is a chain rooted at the proposition",
+      `Quick,
+      () => {
+        let f = Fixture.mk(have_src);
+        let (sub, _) = premises(first(f.rows));
+        check(list(string), "the subproof's rows", ["hole"], kinds(sub));
+        check(string, "its goal", "1 == 1", goal(first(sub)));
+        check(
+          bool,
+          "a row to write in: it has state",
+          true,
+          Stepper.Model.find(first(sub).key, f.theorem.stepper) != None,
+        );
+      },
+    ),
+    test_case(
+      "have: a completed subproof renders its rows and reaches true",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            {|theorem t = forall x -> x == 1 proof have 1 == 1 proof from 1 == 1 do rewrite refl end end => ? in t|},
+          );
+        let (sub, _) = premises(first(f.rows));
+        check(
+          list(string),
+          "the subproof's rows",
+          ["refl", "end"],
+          kinds(sub),
+        );
+        check(
+          option(string),
+          "it reaches true",
+          Some("true"),
+          Rows.reached(sub) |> Option.map(~f=print),
+        );
+      },
+    ),
+    test_case(
+      "have: the body continues the outer goal, with `have` in scope",
+      `Quick,
+      () => {
+        let f = Fixture.mk(have_src);
+        let (_, body) = premises(first(f.rows));
+        check(list(string), "the body's rows", ["hole"], kinds(body));
+        check(string, "its goal", "x == 1", goal(first(body)));
+        check(
+          option(string),
+          "the hypothesis",
+          Some("1 == 1"),
+          List.Assoc.find(facts(first(body)), "have", ~equal=String.equal),
+        );
+      },
+    ),
+    test_case(
+      "have: the subproof is checked in the enclosing scope",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            {|theorem t = forall x -> x == 1 proof have 1 == 1 proof have 2 == 2 proof ? => ? => ? in t|},
+          );
+        let (sub, _) = premises(first(f.rows));
+        let (_, inner_body) = premises(first(sub));
+        let haves =
+          facts(first(inner_body))
+          |> List.filter(~f=((name, _)) => name == "have")
+          |> List.map(~f=snd);
+        check(
+          list(string),
+          "only the inner have's hypothesis",
+          ["2 == 2"],
+          haves,
+        );
+      },
+    ),
+    test_case(
+      "have: the obligation panel's Prove-here shape has both premises' rows",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            "let f = fun x -> 100 / x in theorem t = forall y -> f(y) == f(y) proof have y != 0 proof ? => ? in t",
+          );
+        let (sub, body) = premises(first(f.rows));
+        check(string, "the subproof's goal", "y != 0", goal(first(sub)));
+        check(string, "the body's goal", "f(y) == f(y)", goal(first(body)));
+        check(
+          list(string),
+          "both are holes",
+          ["hole", "hole"],
+          kinds([first(sub), first(body)]),
+        );
+      },
+    ),
   ];
 };
 
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · A step just written has its row before the next check, so its argument can take focus.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="A step just written has its row before the next check, so its argument can take focus." baseBlob="88faac3f7b2536cf1f9ee008d63fa680fee4a4d7" -->

```diff
@@ -730,6 +970,46 @@ module State = {
         );
       },
     ),
+    test_case(
+      "a step just written has its row before the next check",
+      `Quick,
+      () => {
+        /* Its argument's sub-editor has to be there to take focus. */
+        let term = parse_exp("theorem t = 1 + 4 == 5 proof ? in t");
+        let statics = Fixture.statics_of_term(term);
+        let cell =
+          Fixture.calculate(
+            ~is_edited=true,
+            statics,
+            Web.EvalResult.Model.init,
+          );
+        let edited =
+          Exp.map_term(
+            ~f_proof=
+              (cont, p: Proof.t) =>
+                switch (p.term) {
+                | EmptyHole =>
+                  Proof.fresh(
+                    Picker.Terms.assume(
+                      ~name="h",
+                      ~exp=Exp.fresh(EmptyHole),
+                    ),
+                  )
+                | _ => cont(p)
+                },
+            term,
+          );
+        let statics = Fixture.statics_of_term(edited);
+        let f =
+          Fixture.of_cell(
+            ~name="t",
+            statics,
+            Fixture.calculate(~pending=true, ~is_edited=true, statics, cell),
+          );
+        check(list(string), "rows", ["assume", "end"], kinds(f.rows));
+        check(bool, "not checked yet", true, first(f.rows).goal == None);
+      },
+    ),
     test_case(
       "a folded theorem keeps its stepper",
       `Quick,
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · A `?` argument leaves a step unfinished, not wrong.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="A `?` argument leaves a step unfinished, not wrong." baseBlob="88faac3f7b2536cf1f9ee008d63fa680fee4a4d7" -->

```diff
@@ -1087,6 +1367,45 @@ module Regressions = {
         check(option(string), "Step", None, selected(f));
       },
     ),
+    test_case(
+      "a strategy's `?` argument leaves its step unfinished, not wrong",
+      `Quick,
+      () =>
+      List.iter(
+        ~f=
+          step => {
+            let f =
+              Fixture.mk(
+                "theorem t = forall n: Int -> n > 5 ==> n > 3 proof assume h = n > 5 => "
+                ++ step
+                ++ " in t",
+              );
+            check(
+              list(string),
+              step ++ ": marks",
+              [],
+              List.concat_map(
+                ~f=
+                  (row: Rows.t) =>
+                    switch (row.entry) {
+                    | Some(entry) => List.map(~f=ProofMark.show, entry.marks)
+                    | None => []
+                    },
+                Fixture.all(f),
+              ),
+            );
+            check(
+              string,
+              step ++ ": status",
+              "incomplete",
+              Web.Obligations.Status.(
+                label(of_proof(f.cell.theorems.proof_map, f.theorem.proof))
+              ),
+            );
+          },
+        ["revert ? => ?", "generalize ? => ?", "have ? proof ? => ?"],
+      )
+    ),
     test_case(
       "theorem stepper: taking an offered step writes the checker's eval step in place of the hole",
       `Quick,
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · Picked forms are written with hole arguments and reparse as the same form.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="Picked forms are written with hole arguments and reparse as the same form." baseBlob="88faac3f7b2536cf1f9ee008d63fa680fee4a4d7" -->

```diff
@@ -1194,6 +1513,115 @@ module Insertion = {
   let implication = "theorem t = forall x -> x == 2 ==> x == 2 proof ? in t";
 
   let tests = [
+    test_case(
+      "Assume with no argument writes `assume h = ? =>`",
+      `Quick,
+      () => {
+        let out =
+          insert(
+            ~src=implication,
+            Picker.Terms.assume(~name="h", ~exp=hole()),
+          );
+        check_contains(~msg="the step", out, "assume h = ? =>");
+        check_contains(
+          ~msg="the statement survives",
+          out,
+          "forall x -> x == 2 ==> x == 2",
+        );
+      },
+    ),
+    test_case(
+      "Generalize with no argument writes `generalize ? =>`", `Quick, () =>
+      check_contains(
+        ~msg="the step",
+        insert(
+          ~src="theorem t = forall x -> x == x proof ? in t",
+          Picker.Terms.generalize(~exp=hole()),
+        ),
+        "generalize ?",
+      )
+    ),
+    test_case(
+      "an empty-argument form reparses with a hole argument", `Quick, () =>
+      switch (
+        reparsed(
+          insert(
+            ~src=implication,
+            Picker.Terms.assume(~name="h", ~exp=hole()),
+          ),
+        )
+      ) {
+      | {
+          term:
+            Assume(
+              {term: EmptyHole, _},
+              {term: Var("h"), _},
+              {term: EmptyHole, _},
+            ),
+          _,
+        } =>
+        ()
+      | p => Alcotest.fail("reparsed as " ++ Proof.show(p))
+      }
+    ),
+    test_case(
+      "a new form's argument hole is a caret target, and the form keeps its id",
+      `Quick,
+      () =>
+      List.iter(
+        ~f=
+          ((label, src, term)) => {
+            let arg_id =
+              switch (Picker.Terms.arg_id(term)) {
+              | Some(id) => id
+              | None => Alcotest.fail(label ++ ": no argument id")
+              };
+            let step = Proof.fresh(term);
+            let z = parse_zipper(src);
+            let z =
+              EditorTransform.apply_patch(
+                z,
+                EditorTransform.mk_proof_patch(
+                  ~target_id=Proof.rep_id(theorem_proof(z)),
+                  step,
+                ),
+              );
+            check(
+              bool,
+              label ++ ": the caret can jump to the argument",
+              true,
+              Move.jump_to_id_indicated(z, arg_id) != None,
+            );
+            /* The view focuses the new step's argument by the step's id. */
+            check(
+              bool,
+              label ++ ": the step keeps its id",
+              true,
+              Proof.rep_id(theorem_proof(z)) == Proof.rep_id(step),
+            );
+          },
+        [
+          (
+            "assume",
+            implication,
+            Picker.Terms.assume(~name="h", ~exp=hole()),
+          ),
+          ("generalize", implication, Picker.Terms.generalize(~exp=hole())),
+          /* Revert is picked, not typed, but focused the same way so the
+           * pick can be adjusted. */
+          (
+            "revert",
+            implication,
+            Picker.Terms.revert(~exp=parse_exp("x == 2")),
+          ),
+          (
+            "have",
+            "theorem t = forall x -> x == 1 proof ? in t",
+            Picker.Terms.have(~exp=hole()),
+          ),
+        ],
+      )
+    ),
     test_case("a step with no argument has no argument id", `Quick, () =>
       check(
         bool,
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · Picking revert and have, and where a picked step goes in the chain.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="Picking revert and have, and where a picked step goes in the chain." baseBlob="88faac3f7b2536cf1f9ee008d63fa680fee4a4d7" -->

```diff
@@ -1202,6 +1630,100 @@ module Insertion = {
         Picker.Terms.arg_id(Proof.fresh(EmptyHole).term) == None,
       )
     ),
+    test_case(
+      "a picked Assume argument writes `assume h = <e> => ?`", `Quick, () =>
+      check_contains(
+        ~msg="the step",
+        insert(
+          ~src=implication,
+          Picker.Terms.assume(~name="h", ~exp=parse_exp("x == 2")),
+        ),
+        "assume h = x == 2 =>",
+      )
+    ),
+    test_case("a picked Revert fact writes `revert <e> => ?`", `Quick, () =>
+      check_contains(
+        ~msg="the step",
+        insert(
+          ~src="theorem t = forall x -> x == 1 proof ? in t",
+          Picker.Terms.revert(~exp=parse_exp("x == 1")),
+        ),
+        "revert x == 1 =>",
+      )
+    ),
+    test_case(
+      "a picked Generalize argument writes `generalize <e> => ?`", `Quick, () =>
+      check_contains(
+        ~msg="the step",
+        insert(
+          ~src="theorem t = forall x -> x == x proof ? in t",
+          Picker.Terms.generalize(~exp=parse_exp("x")),
+        ),
+        "generalize x =>",
+      )
+    ),
+    test_case(
+      "Have with no argument writes `have ? proof ? =>`",
+      `Quick,
+      () => {
+        let out =
+          insert(
+            ~src="theorem t = forall x -> x == 1 proof ? in t",
+            Picker.Terms.have(~exp=hole()),
+          );
+        check_contains(~msg="the proposition", out, "have ?");
+        check_contains(~msg="an open subproof", out, "proof ?");
+        check_contains(~msg="the arrow", out, "=>");
+      },
+    ),
+    test_case("an empty-argument have reparses with three holes", `Quick, () =>
+      switch (
+        reparsed(
+          insert(
+            ~src="theorem t = forall x -> x == 1 proof ? in t",
+            Picker.Terms.have(~exp=hole()),
+          ),
+        )
+      ) {
+      | {
+          term:
+            Have(
+              {term: EmptyHole, _},
+              None,
+              {term: EmptyHole, _},
+              {term: EmptyHole, _},
+            ),
+          _,
+        } =>
+        ()
+      | p => Alcotest.fail("reparsed as " ++ Proof.show(p))
+      }
+    ),
+    test_case(
+      "a picked Have proposition writes `have <e> proof ? => ?`", `Quick, () =>
+      check_contains(
+        ~msg="the step",
+        insert(
+          ~src="theorem t = forall x -> x == 1 proof ? in t",
+          Picker.Terms.have(~exp=parse_exp("1 == 1")),
+        ),
+        "have 1 == 1 proof ?",
+      )
+    ),
+    test_case("an inserted form reparses as that form", `Quick, () =>
+      switch (
+        reparsed(
+          insert(
+            ~src=implication,
+            Picker.Terms.assume(~name="h", ~exp=parse_exp("x == 2")),
+          ),
+        )
+      ) {
+      | {term: Assume(e, {term: Var("h"), _}, {term: EmptyHole, _}), _} =>
+        check(string, "the argument", "x == 2", print(e))
+      | p => Alcotest.fail("reparsed as " ++ Proof.show(p))
+      }
+    ),
     test_case(
       "a step picked on a hole replaces it, on a step goes before it, on an end row extends the chain",
       `Quick,
```

</details>

<details open>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="88faac3f7b2536cf1f9ee008d63fa680fee4a4d7" -->

```diff
@@ -1368,6 +1890,14 @@ in
             "theorem t = (2 + 3) * 2 == 10 proof from (2 + 3) * 2 do from 2 + 3 do step end; step end; step in t",
           ),
         );
+        check(
+          list(string),
+          "after an unfinished assume",
+          ["end"],
+          unproven(
+            "theorem t = forall x: Int -> x == 1 ==> x + 0 == 1 proof assume h = x == 1 => ? in t",
+          ),
+        );
       },
     ),
     test_case(
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · Obligations from have and assume steps carry their kind.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="Obligations from have and assume steps carry their kind." baseBlob="88faac3f7b2536cf1f9ee008d63fa680fee4a4d7" -->

```diff
@@ -1583,6 +2113,56 @@ module Structure = {
         );
       },
     ),
+    test_case(
+      "have and alias keep their goal: the body continues the chain",
+      `Quick,
+      () => {
+        let have =
+          Fixture.mk(
+            "theorem t = forall z -> 8 / z == 8 / z proof have z != 0 proof ? => from 8 / z == 8 / z do rewrite refl end end in t",
+          );
+        let row = first(have.rows);
+        check(
+          list(string),
+          "no end row after the have",
+          ["have"],
+          kinds(have.rows),
+        );
+        check(list(string), "its premises are its arms", [], kinds_of(row));
+        check(
+          layout,
+          "a block with the sub-proof",
+          Block({
+            conditions: [],
+            arms: true,
+          }),
+          Rows.layout(row, ~expanded=[]),
+        );
+        check(
+          option(list(string)),
+          "continued by its body",
+          Some(["refl", "end"]),
+          Rows.continuation(row) |> Option.map(~f=kinds),
+        );
+        let alias =
+          Fixture.mk(
+            "theorem t = forall x -> x == 1 ==> x == 1 proof assume hx = x == 1 => alias h = x == 1 => ? in t",
+          );
+        let row = first(body(first(alias.rows)));
+        check(
+          layout,
+          "alias is a line",
+          Line,
+          Rows.layout(row, ~expanded=[]),
+        );
+        check(
+          option(list(string)),
+          "continued by its body",
+          Some(["hole"]),
+          Rows.continuation(row) |> Option.map(~f=kinds),
+        );
+      },
+    ),
     test_case(
       "obligations are tagged with their kind",
       `Quick,
```

</details>

## Miscellaneous <!-- collapsed -->

Switch arms for the new constructors, pretty-printing, the Menhir parser, TermBase threading, equality, comment updates and test registration.

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="4c4b69b3bcaf55c04f97e23a694b6bf6f785f5c3" -->

```diff
@@ -383,7 +383,12 @@ let external_precedence_proof = (p: Proof.t) =>
   | EvalStep
   | Focus(_) => Precedence.max
   | Seq(_, _) => Precedence.semi
-  | Forall(_, _) => Precedence.fun_
+  | Forall(_, _)
+  | Assume(_, _, _)
+  | Alias(_, _, _)
+  | Generalize(_, _)
+  | Revert(_, _, _)
+  | Have(_, _, _, _) => Precedence.fun_
   /* Prints as a single `?` (see proof_to_pretty) */
   | MultiHole(_) => Precedence.max
   };
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="4c4b69b3bcaf55c04f97e23a694b6bf6f785f5c3" -->

```diff
@@ -1153,6 +1158,20 @@ and parenthesize_proof =
       };
     Seq(p1, go(p2)) |> rewrap;
   | Forall(x, body) => Forall(go_pat(x), go(body)) |> rewrap
+  | Assume(e, name, body) =>
+    Assume(go_exp(e), go_pat(name), go(body)) |> rewrap
+  | Alias(x, e, body) => Alias(go_pat(x), go_exp(e), go(body)) |> rewrap
+  | Generalize(e, body) => Generalize(go_exp(e), go(body)) |> rewrap
+  | Revert(e, inst, body) =>
+    Revert(
+      go_exp(e),
+      Option.map(~f=((v, i)) => (go_exp(v), go_exp(i)), inst),
+      go(body),
+    )
+    |> rewrap
+  | Have(e, name, sub, body) =>
+    Have(go_exp(e), Option.map(~f=go_pat, name), go(sub), go(body))
+    |> rewrap
   | AxiomStep({direction, equality, instantiation}) =>
     AxiomStep({
       direction,
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code> · Pretty-printing of each new form.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" summary="Pretty-printing of each new form." baseBlob="4c4b69b3bcaf55c04f97e23a694b6bf6f785f5c3" -->

```diff
@@ -3482,6 +3501,41 @@ and proof_to_pretty = (~settings: Settings.t, p: Proof.t): pretty => {
     let+ x = pat_to_pretty(~settings, x)
     and+ b = go(body);
     wrap(p, [mk_form(ProofForall, id, [x])] @ b);
+  | Assume(e, x, body) =>
+    let+ e = exp_to_pretty(~settings, e)
+    and+ x = pat_to_pretty(~settings, x)
+    and+ b = go(body);
+    wrap(p, [mk_form(ProofAssumeNamed, id, [x, e])] @ b);
+  | Alias(x, e, body) =>
+    let+ x = pat_to_pretty(~settings, x)
+    and+ e = exp_to_pretty(~settings, e)
+    and+ b = go(body);
+    wrap(p, [mk_form(ProofAlias, id, [x, e])] @ b);
+  | Generalize(e, body) =>
+    let+ e = exp_to_pretty(~settings, e)
+    and+ b = go(body);
+    wrap(p, [mk_form(ProofGeneralize, id, [e])] @ b);
+  | Revert(e, None, body) =>
+    let+ e = exp_to_pretty(~settings, e)
+    and+ b = go(body);
+    wrap(p, [mk_form(ProofRevert, id, [e])] @ b);
+  | Revert(e, Some((v, inst)), body) =>
+    let+ e = exp_to_pretty(~settings, e)
+    and+ v = exp_to_pretty(~settings, v)
+    and+ inst = exp_to_pretty(~settings, inst)
+    and+ b = go(body);
+    wrap(p, [mk_form(ProofRevertWith, id, [e, v, inst])] @ b);
+  | Have(e, None, sub, body) =>
+    let+ e = exp_to_pretty(~settings, e)
+    and+ sub = go(sub)
+    and+ b = go(body);
+    wrap(p, [mk_form(ProofHave, id, [e, sub])] @ b);
+  | Have(e, Some(x), sub, body) =>
+    let+ x = pat_to_pretty(~settings, x)
+    and+ e = exp_to_pretty(~settings, e)
+    and+ sub = go(sub)
+    and+ b = go(body);
+    wrap(p, [mk_form(ProofHaveNamed, id, [x, e, sub])] @ b);
   | AxiomStep({direction, equality, instantiation}) =>
     let+ eq = exp_to_pretty(~settings, equality);
     let inst: list(Segment.t) =
```

</details>

<details>
<summary><code>src/language/proof/Obligation.re</code></summary>

<!-- changetour:hunk file="src/language/proof/Obligation.re" baseBlob="2c722a12005c7f912ffc44b43637de13d22fd1e7" -->

```diff
@@ -27,7 +27,7 @@ type kind =
    * list is nonempty (DomainConditions). */
   | Definedness
   /* A cited rule's assumption, `A` of `A ==> …`, as the match
-   * instantiated it. */
+   * instantiated it; or a premise of `have`'s cut rule. */
   | Premise;
 
 [@deriving (show({with_path: false}), sexp, yojson)]
```

</details>

<details>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="d1cbbf0a51f095a72cbc1bb52c808c0ccb8c7091" -->

```diff
@@ -349,7 +405,8 @@ let rec peel_binder = (goal: Exp.t): option((Pat.t, Typ.t, Exp.t)) =>
 
 /* Introduce a theorem statement's outer binders: extend the semantic ctx
  * with each binder's variables, and return the remaining core goal,
- * which keeps any `==>` antecedents. Used by the
+ * which keeps any `==>` antecedents (those are introduced with
+ * `assume`). Used by the
  * evaluator and the UI stepper to seed the proof goal. */
 let rec peel_stmt_binders =
         (ctx: SemanticCtx.t, goal: Exp.t): (SemanticCtx.t, Exp.t) =>
```

</details>

<details>
<summary><code>src/language/proof/ProofMark.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofMark.re" baseBlob="174d88f1688617ee4a311850084d026910f6d51b" -->

```diff
@@ -21,7 +21,7 @@ type t =
   | MalformedEqualityName
   /* Axiom: the named equality rule is not in scope. */
   | UnknownEquality(string)
-  /* Axiom: the cited theorem mentions variables the
+  /* Axiom / revert / alias: the cited theorem mentions variables the
    * program has rebound since it was stated (`rebound`), so it is about
    * their earlier bindings. */
   | CitesCaptured({
```

</details>

<details>
<summary><code>src/language/term/Equality.re</code></summary>

<!-- changetour:hunk file="src/language/term/Equality.re" baseBlob="038e01a948f15eead5f354454a333bfdfd98b951" -->

```diff
@@ -935,6 +935,15 @@ let equality =
       | (None, Some(_))
       | (Some(_), None) => false
       };
+    /* Optional fact names. */
+    let name' =
+        (a1: option(TermBase.Pat.t), a2: option(TermBase.Pat.t)): bool =>
+      switch (a1, a2) {
+      | (None, None) => true
+      | (Some(x1), Some(x2)) => Option.is_some(pat'(x1, x2))
+      | (None, Some(_))
+      | (Some(_), None) => false
+      };
     let rec proof' = (p1: TermBase.Proof.t, p2: TermBase.Proof.t): bool =>
       switch (p1 |> Annotated.term_of, p2 |> Annotated.term_of) {
       // Wrappers when ignored: unwrap. These cases must come first.
```

</details>

<details>
<summary><code>src/language/term/Equality.re</code></summary>

<!-- changetour:hunk file="src/language/term/Equality.re" baseBlob="038e01a948f15eead5f354454a333bfdfd98b951" -->

```diff
@@ -972,6 +981,21 @@ let equality =
       | (Forall(x1, b1), Forall(x2, b2)) =>
         Option.is_some(pat'(x1, x2)) && proof'(b1, b2)
       | (Forall(_, _), _) => false
+      | (Assume(e1, a1, b1), Assume(e2, a2, b2)) =>
+        exp'(e1, e2) && Option.is_some(pat'(a1, a2)) && proof'(b1, b2)
+      | (Assume(_, _, _), _) => false
+      | (Alias(x1, e1, b1), Alias(x2, e2, b2)) =>
+        Option.is_some(pat'(x1, x2)) && exp'(e1, e2) && proof'(b1, b2)
+      | (Alias(_, _, _), _) => false
+      | (Generalize(e1, b1), Generalize(e2, b2)) =>
+        exp'(e1, e2) && proof'(b1, b2)
+      | (Generalize(_, _), _) => false
+      | (Revert(e1, n1, b1), Revert(e2, n2, b2)) =>
+        exp'(e1, e2) && inst'(n1, n2) && proof'(b1, b2)
+      | (Revert(_, _, _), _) => false
+      | (Have(e1, a1, s1, b1), Have(e2, a2, s2, b2)) =>
+        exp'(e1, e2) && name'(a1, a2) && proof'(s1, s2) && proof'(b1, b2)
+      | (Have(_, _, _, _), _) => false
       };
     proof'(p1, p2);
   };
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="3c5e4cce4275d2458d10baf99ebd4d8f6c0a7cc9" -->

```diff
@@ -400,6 +429,12 @@ and map_proof_annotation: 'a 'b. ('a => 'b, proof_t('a)) => proof_t('b) =
             body: proof(body),
           })
         | Forall(x, body) => Forall(pat(x), proof(body))
+        | Assume(e, name, body) => Assume(exp(e), pat(name), proof(body))
+        | Alias(x, e, body) => Alias(pat(x), exp(e), proof(body))
+        | Generalize(e, body) => Generalize(exp(e), proof(body))
+        | Revert(e, i, body) => Revert(exp(e), inst(i), proof(body))
+        | Have(e, name, sub, body) =>
+          Have(exp(e), Option.map(~f=pat, name), proof(sub), proof(body))
         },
       annotation,
     };
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code> · Grammar constructor helpers for the new forms.</summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" summary="Grammar constructor helpers for the new forms." baseBlob="3c5e4cce4275d2458d10baf99ebd4d8f6c0a7cc9" -->

```diff
@@ -1224,6 +1259,28 @@ module Factory = (DefaultAnnotation: DefaultAnnotation) => {
       term: Forall(x, body),
       annotation: default_annotation(ann),
     };
+    let assume = (~ann=?, name, e, body): proof_t(DefaultAnnotation.t) => {
+      term: Assume(e, name, body),
+      annotation: default_annotation(ann),
+    };
+    let alias = (~ann=?, x, e, body): proof_t(DefaultAnnotation.t) => {
+      term: Alias(x, e, body),
+      annotation: default_annotation(ann),
+    };
+    let generalize = (~ann=?, e, body): proof_t(DefaultAnnotation.t) => {
+      term: Generalize(e, body),
+      annotation: default_annotation(ann),
+    };
+    let revert =
+        (~ann=?, ~instantiation=None, e, body): proof_t(DefaultAnnotation.t) => {
+      term: Revert(e, instantiation, body),
+      annotation: default_annotation(ann),
+    };
+    let have =
+        (~ann=?, ~name=None, e, sub, body): proof_t(DefaultAnnotation.t) => {
+      term: Have(e, name, sub, body),
+      annotation: default_annotation(ann),
+    };
   };
 
   module StepperFilter = {
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="1f879bb2de2432419707897489e9667c9efa24cd" -->

```diff
@@ -8,6 +8,11 @@ type cls =
   | EvalStep
   | Focus
   | Forall
+  | Assume
+  | Generalize
+  | Revert
+  | Have
+  | Alias
   | Parens;
 
 include TermBase.Proof;
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="1f879bb2de2432419707897489e9667c9efa24cd" -->

```diff
@@ -32,6 +37,11 @@ let rec cls_of_term: Grammar.proof_term('a) => cls =
   | Parens(p) => cls_of_term(p.term)
   | AxiomStep(_) => AxiomStep
   | Forall(_, _) => Forall
+  | Assume(_, _, _) => Assume
+  | Generalize(_, _) => Generalize
+  | Revert(_, _, _) => Revert
+  | Have(_, _, _, _) => Have
+  | Alias(_, _, _) => Alias
   | EvalStep => EvalStep
   | Focus(_) => Focus;
 
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="1f879bb2de2432419707897489e9667c9efa24cd" -->

```diff
@@ -44,6 +54,11 @@ let show_cls: cls => string =
   | Seq => "; (one step, then the next)"
   | AxiomStep => "rewrite"
   | Forall => "forall"
+  | Assume => "assume"
+  | Generalize => "generalize"
+  | Revert => "revert"
+  | Alias => "alias"
+  | Have => "have"
   | Parens => "Parenthesized proof"
   | EvalStep => "step"
   | Focus => "from";
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="1f879bb2de2432419707897489e9667c9efa24cd" -->

```diff
@@ -70,7 +85,12 @@ let children = (p: t): list(t) =>
   | Seq(p1, p2) => [p1, p2]
   | Focus({body, _})
   | Parens(body)
-  | Forall(_, body) => [body]
+  | Forall(_, body)
+  | Assume(_, _, body)
+  | Generalize(_, body)
+  | Alias(_, _, body)
+  | Revert(_, _, body) => [body]
+  | Have(_, _, sub, body) => [sub, body]
   };
 
 /* Is any step of this proof a hole? Holes in a step's arguments don't
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="1f879bb2de2432419707897489e9667c9efa24cd" -->

```diff
@@ -85,13 +105,18 @@ let rec has_hole = (p: t): bool =>
   | AxiomStep(_)
   | EvalStep
   | Focus(_)
-  | Forall(_) => List.exists(~f=has_hole, children(p))
+  | Forall(_)
+  | Assume(_)
+  | Generalize(_)
+  | Revert(_)
+  | Have(_)
+  | Alias(_) => List.exists(~f=has_hole, children(p))
   };
 
 /* Do the step's own arguments contain a hole? Unlike `has_hole`, this
  * skips nested sub-proofs: the stepper shows a hole in a case body as its
  * own "…" row, but a hole in an argument (a forall binder, a focus's
- * selector) has no other indicator. */
+ * selector, a fact's name) has no other indicator. */
 let rec args_have_hole = (p: t): bool => {
   module M = {
     exception Found_hole;
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="1f879bb2de2432419707897489e9667c9efa24cd" -->

```diff
@@ -133,6 +158,11 @@ let rec args_have_hole = (p: t): bool => {
     | None => false
     | Some((v, i)) => exp(v) || exp(i)
     };
+  let name = (name: option(Pat.t)): bool =>
+    switch (name) {
+    | None => false
+    | Some(x) => pat(x)
+    };
   switch (p.term) {
   | EmptyHole
   | Invalid(_)
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="1f879bb2de2432419707897489e9667c9efa24cd" -->

```diff
@@ -144,5 +174,11 @@ let rec args_have_hole = (p: t): bool => {
   | EvalStep => false
   | Focus({selector, _}) => exp(selector)
   | Forall(x, _) => pat(x)
+  | Assume(e, x, _) => exp(e) || pat(x)
+  | Alias(x, e, _) => pat(x) || exp(e)
+  | Generalize(e, _) => exp(e)
+  /* A have's subproof is a nested proof and reports its own holes. */
+  | Have(e, x, _, _) => exp(e) || name(x)
+  | Revert(e, i, _) => exp(e) || inst(i)
   };
 };
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code> · TermBase map threading for the new forms.</summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" summary="TermBase map threading for the new forms." baseBlob="75591ee5b6ec25c7bbb2f9fbcf34020dc120590c" -->

```diff
@@ -1380,6 +1380,28 @@ and Proof: {
             body: proof_map_term(body),
           })
         | Forall(x, body) => Forall(pat_map_term(x), proof_map_term(body))
+        | Assume(e, name, body) =>
+          Assume(exp_map_term(e), pat_map_term(name), proof_map_term(body))
+        | Alias(x, e, body) =>
+          Alias(pat_map_term(x), exp_map_term(e), proof_map_term(body))
+        | Generalize(e, body) =>
+          Generalize(exp_map_term(e), proof_map_term(body))
+        | Revert(e, inst, body) =>
+          Revert(
+            exp_map_term(e),
+            Option.map(
+              ~f=((v, i)) => (exp_map_term(v), exp_map_term(i)),
+              inst,
+            ),
+            proof_map_term(body),
+          )
+        | Have(e, name, sub, body) =>
+          Have(
+            exp_map_term(e),
+            Option.map(~f=pat_map_term, name),
+            proof_map_term(sub),
+            proof_map_term(body),
+          )
         },
     };
     x |> f_proof(rec_call);
```

</details>

<details>
<summary><code>src/menhirParser/AST.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/AST.re" baseBlob="57a2aae2dd47c405ff1b5c6c0cfe8a5088fc8df0" -->

```diff
@@ -184,6 +184,21 @@ and proof =
   | ProofSeq(proof, proof)
   | ParenProof(proof)
   | ProofForall(pat, proof)
+  /* `assume <name> = <exp> => <proof>`: hypothesize <exp> as the fact
+     <name>. */
+  | ProofAssumeNamed(pat, exp, proof)
+  /* `alias <name> = <fact> => <proof>`: give a known fact a second name,
+     so it stays citable after its own name is shadowed. */
+  | ProofAlias(pat, exp, proof)
+  | ProofGeneralize(exp, proof)
+  | ProofRevert(exp, proof)
+  /* The extra (var, exp) pair is the `with <var> = <exp>` clause. */
+  | ProofRevertWith(exp, exp, exp, proof)
+  /* `have <exp> proof <subproof> => <body>`: the asserted proposition,
+     its proof, and the body it is a hypothesis for. */
+  | ProofHave(exp, proof, proof)
+  /* `have <name> = <exp> proof <subproof> => <body>` */
+  | ProofHaveNamed(pat, exp, proof, proof)
   /* `rewrite <equality> end` */
   | ProofAxiom(exp)
   | ProofAxiomRev(exp)
```

</details>

<details>
<summary><code>src/menhirParser/Conversion.re</code> · Menhir AST to term conversion for the new forms.</summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" summary="Menhir AST to term conversion for the new forms." baseBlob="384570b31374d4f8f953a03ab68d7892c51533fd" -->

```diff
@@ -631,6 +631,37 @@ and Proof: {
     | ParenProof(p) => parens(of_menhir_ast(p))
     | ProofForall(p, body) =>
       forall(Pat.of_menhir_ast(p), of_menhir_ast(body))
+    | ProofAssumeNamed(x, e, body) =>
+      assume(
+        Pat.of_menhir_ast(x),
+        Exp.of_menhir_ast(e),
+        of_menhir_ast(body),
+      )
+    | ProofAlias(x, e, body) =>
+      alias(
+        Pat.of_menhir_ast(x),
+        Exp.of_menhir_ast(e),
+        of_menhir_ast(body),
+      )
+    | ProofGeneralize(e, body) =>
+      generalize(Exp.of_menhir_ast(e), of_menhir_ast(body))
+    | ProofRevert(e, body) =>
+      revert(Exp.of_menhir_ast(e), of_menhir_ast(body))
+    | ProofHave(e, sub, body) =>
+      have(Exp.of_menhir_ast(e), of_menhir_ast(sub), of_menhir_ast(body))
+    | ProofHaveNamed(x, e, sub, body) =>
+      have(
+        ~name=Some(Pat.of_menhir_ast(x)),
+        Exp.of_menhir_ast(e),
+        of_menhir_ast(sub),
+        of_menhir_ast(body),
+      )
+    | ProofRevertWith(e, v, i, body) =>
+      revert(
+        ~instantiation=Some(inst(v, i)),
+        Exp.of_menhir_ast(e),
+        of_menhir_ast(body),
+      )
     | ProofAxiom(eq) => axiom(Util.Direction.Right, eq)
     | ProofAxiomRev(eq) => axiom(Util.Direction.Left, eq)
     | ProofAxiomWith(eq, v, i) =>
```

</details>

<details>
<summary><code>src/menhirParser/Conversion.re</code> · Term to Menhir AST conversion for the new forms.</summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" summary="Term to Menhir AST conversion for the new forms." baseBlob="384570b31374d4f8f953a03ab68d7892c51533fd" -->

```diff
@@ -653,6 +684,28 @@ and Proof: {
     | Seq(p1, p2) => ProofSeq(of_core(p1), of_core(p2))
     | Parens(p) => ParenProof(of_core(p))
     | Forall(p, body) => ProofForall(Pat.of_core(p), of_core(body))
+    | Assume(e, x, body) =>
+      ProofAssumeNamed(Pat.of_core(x), Exp.of_core(e), of_core(body))
+    | Alias(x, e, body) =>
+      ProofAlias(Pat.of_core(x), Exp.of_core(e), of_core(body))
+    | Generalize(e, body) => ProofGeneralize(Exp.of_core(e), of_core(body))
+    | Have(e, None, sub, body) =>
+      ProofHave(Exp.of_core(e), of_core(sub), of_core(body))
+    | Have(e, Some(x), sub, body) =>
+      ProofHaveNamed(
+        Pat.of_core(x),
+        Exp.of_core(e),
+        of_core(sub),
+        of_core(body),
+      )
+    | Revert(e, None, body) => ProofRevert(Exp.of_core(e), of_core(body))
+    | Revert(e, Some((v, i)), body) =>
+      ProofRevertWith(
+        Exp.of_core(e),
+        Exp.of_core(v),
+        Exp.of_core(i),
+        of_core(body),
+      )
     | AxiomStep({direction, equality, instantiation}) =>
       /* `rewrite` applies the equality left-to-right, `rewriteleft`
          right-to-left; a `with` clause picks the -With variants. */
```

</details>

<details>
<summary><code>src/menhirParser/Lexer.mll</code></summary>

<!-- changetour:hunk file="src/menhirParser/Lexer.mll" baseBlob="cba0178dbd1fac8b64b4d63106a57561f66b9dbd" -->

```diff
@@ -25,7 +25,9 @@ let prover_keywords : (string, token) Stdlib.Hashtbl.t =
   let t = Stdlib.Hashtbl.create 32 in
   List.iter ~f:(fun (k, v) -> Stdlib.Hashtbl.replace t k v)
     [ ("theorem", THEOREM); ("proof", PROOF); ("forall", FORALL);
-      ("rewrite", REWRITE); ("rewriteleft", REWRITELEFT);
+      ("assume", ASSUME);
+      ("generalize", GENERALIZE); ("have", HAVE); ("revert", REVERT);
+      ("alias", ALIAS); ("rewrite", REWRITE); ("rewriteleft", REWRITELEFT);
       ("with", WITH);
       ("from", FROM); ("at", AT); ("do", DO) ];
   t
```

</details>

<details>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="7cf5a7a4147db775d5972ca019744351fc74b95c" -->

```diff
@@ -122,6 +122,11 @@ open AST
 %token FORALL
 %token THEOREM
 %token PROOF
+%token ASSUME
+%token GENERALIZE
+%token HAVE
+%token REVERT
+%token ALIAS
 %token REWRITE
 %token REWRITELEFT
 %token WITH
```

</details>

<details>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="7cf5a7a4147db775d5972ca019744351fc74b95c" -->

```diff
@@ -141,10 +146,10 @@ open AST
 %right DASH_ARROW
 %nonassoc IF_EXP
 
-/* The proof prefix form `forall p =>` binds at Precedence.fun_, which is
-   looser than the proof-sequence `;` (Precedence.semi) — so
-   `forall p => a; b` puts the whole sequence in the body, matching the
-   segment parser. */
+/* Proof prefix forms (`forall p =>`, `assume h = e =>`, `revert e =>`,
+   `generalize e =>`) bind at Precedence.fun_, which is looser than the
+   proof-sequence `;` (Precedence.semi) — so `assume h = e => a; b` puts the
+   whole sequence in the body, matching the segment parser. */
 %nonassoc PROOF_PRE
 
 /* Flat sequences - tighter than structural forms */
```

</details>

<details>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="7cf5a7a4147db775d5972ca019744351fc74b95c" -->

```diff
@@ -253,6 +258,11 @@ binExp:
 name:
     | i = IDENT { i }
     | PROOF { "proof" }
+    | ASSUME { "assume" }
+    | GENERALIZE { "generalize" }
+    | HAVE { "have" }
+    | REVERT { "revert" }
+    | ALIAS { "alias" }
     | REWRITE { "rewrite" }
     | REWRITELEFT { "rewriteleft" }
     | WITH { "with" }
```

</details>

<details>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="7cf5a7a4147db775d5972ca019744351fc74b95c" -->

```diff
@@ -462,6 +472,13 @@ proof:
     | pf1 = proof; SEMI_COLON; pf2 = proof { ProofSeq(pf1, pf2) }
     | OPEN_PAREN; pf = proof; CLOSE_PAREN { ParenProof(pf) }
     | FORALL; p = pat; EQUAL_ARROW; pf = proof { ProofForall(p, pf) } %prec PROOF_PRE
+    | ASSUME; x = name; SINGLE_EQUAL; e = exp; EQUAL_ARROW; pf = proof { ProofAssumeNamed(VarPat(x), e, pf) } %prec PROOF_PRE
+    | ALIAS; x = pat; SINGLE_EQUAL; e = exp; EQUAL_ARROW; pf = proof { ProofAlias(x, e, pf) } %prec PROOF_PRE
+    | GENERALIZE; e = exp; EQUAL_ARROW; pf = proof { ProofGeneralize(e, pf) } %prec PROOF_PRE
+    | HAVE; e = exp; PROOF; sub = proof; EQUAL_ARROW; pf = proof { ProofHave(e, sub, pf) } %prec PROOF_PRE
+    | HAVE; x = name; SINGLE_EQUAL; e = exp; PROOF; sub = proof; EQUAL_ARROW; pf = proof { ProofHaveNamed(VarPat(x), e, sub, pf) } %prec PROOF_PRE
+    | REVERT; e = exp; EQUAL_ARROW; pf = proof { ProofRevert(e, pf) } %prec PROOF_PRE
+    | REVERT; e = exp; WITH; v = exp; SINGLE_EQUAL; i = exp; EQUAL_ARROW; pf = proof { ProofRevertWith(e, v, i, pf) } %prec PROOF_PRE
     | REWRITE; eq = exp; END { ProofAxiom(eq) }
     | REWRITELEFT; eq = exp; END { ProofAxiomRev(eq) }
     | REWRITE; eq = exp; WITH; v = exp; SINGLE_EQUAL; i = exp; END { ProofAxiomWith(eq, v, i) }
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" baseBlob="29861ac14d2e25f9cafdfd4b8ba159a7ebda921b" -->

```diff
@@ -662,7 +662,12 @@ let generalized = (goal: Picker.Goal.t, steps: list(Proof.t)): list(Proof.t) =>
     | Parens(_)
     | EvalStep
     | AxiomStep(_)
-    | Forall(_) => step
+    | Forall(_)
+    | Assume(_)
+    | Have(_)
+    | Generalize(_)
+    | Revert(_)
+    | Alias(_) => step
     };
   let (_, written) =
     List.fold_left(
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" baseBlob="29861ac14d2e25f9cafdfd4b8ba159a7ebda921b" -->

```diff
@@ -737,7 +742,12 @@ module Bridge = {
     | Invalid(_)
     | MultiHole(_)
     | Seq(_)
-    | Forall(_) => false
+    | Forall(_)
+    | Assume(_)
+    | Have(_)
+    | Generalize(_)
+    | Revert(_)
+    | Alias(_) => false
     };
 
   /* What writing `steps` at `row`, whose goal is `goal`, writes: the steps
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="295b8da6324c476ae64aac6504b015c1c4124b19" -->

```diff
@@ -36,7 +36,7 @@ type t = {
   /* The id in `goal` of the part the step acts on: the occurrence a focus
    * selected, or all of `goal` for a step that rewrites it whole. None
    * for a step that changes the goal's shape or closes it from facts
-   * (forall). */
+   * (forall, assume, ...). */
   acts_on: option(Id.t),
   /* Whether a step can be written at the row, in its write box: in place
    * of a hole, or after the chain's last step where the proof goes on. */
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="295b8da6324c476ae64aac6504b015c1c4124b19" -->

```diff
@@ -171,7 +194,12 @@ let rec chain =
     | MultiHole(_)
     | Seq(_)
     | Parens(_)
-    | Forall(_) => None
+    | Forall(_)
+    | Assume(_)
+    | Revert(_)
+    | Generalize(_)
+    | Have(_)
+    | Alias(_) => None
     };
   let row = kind => {
     key: (Proof.rep_id(step), Incoming),
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="295b8da6324c476ae64aac6504b015c1c4124b19" -->

```diff
@@ -266,6 +318,7 @@ let rec all = (rows: list(t)): list(t) =>
           row,
           ...switch (row.kind) {
              | Step(Body(rows)) => all(rows)
+             | Step(Premises({sub, body})) => all(sub) @ all(body)
              | Step(Focus(rows)) => all(rows)
              | Step(Leaf)
              | Hole
```

</details>

<details>
<summary><code>src/web/app/explainthis/Example.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/Example.re" baseBlob="afd57fe5558050830c8fc374522fed3f692b500b" -->

```diff
@@ -102,12 +102,19 @@ let mk_theorem = mk_tile(Theorem, Exp);
 let mk_forall = mk_tile(Forall, Exp);
 let proof_seq = () => mk_monotile(CellJoin, Proof);
 let mk_proof_forall = mk_tile(ProofForall, Proof);
+let mk_assume = mk_tile(ProofAssumeNamed, Proof);
+let mk_generalize = mk_tile(ProofGeneralize, Proof);
+let mk_revert = mk_tile(ProofRevert, Proof);
+let mk_revert_with = mk_tile(ProofRevertWith, Proof);
 let mk_axiom = mk_tile(ProofAxiom, Proof);
 let mk_axiom_with = mk_tile(ProofAxiomWith, Proof);
 let mk_axiom_rev = mk_tile(ProofAxiomRev, Proof);
 let mk_axiom_rev_with = mk_tile(ProofAxiomRevWith, Proof);
 let mk_eval_step = mk_tile(ProofEval, Proof);
 let mk_focus = mk_tile(ProofFocus, Proof);
+let mk_have = mk_tile(ProofHave, Proof);
+let mk_have_named = mk_tile(ProofHaveNamed, Proof);
+let mk_alias = mk_tile(ProofAlias, Proof);
 let linebreak = () => Piece.Secondary(Secondary.mk_newline(Id.mk()));
 let space = () => Piece.Secondary(Secondary.mk_space(Id.mk()));
 
```

</details>

<details>
<summary><code>src/web/app/explainthis/ExplainThisForm.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThisForm.re" baseBlob="961fbf737b12a78406f5c5781b09fe34b2de1ccc" -->

```diff
@@ -165,7 +165,14 @@ type example_id =
   | ProofRewrite1
   | ProofEval1
   | ProofFocus1
-  | ProofForall1;
+  | ProofForall1
+  | ProofAssume1
+  | ProofGeneralize1
+  | ProofRevert1
+  | ProofRevertWith1
+  | ProofHave1
+  | ProofHaveNamed1
+  | ProofAlias1;
 
 /* No deriving: nothing serializes an `example`, `form` or `group`. Only the id
    enums need serializers, because `ExplainThisModel.t` is what `Store`
```

</details>

<details>
<summary><code>src/web/app/explainthis/ExplainThisForm.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThisForm.re" baseBlob="961fbf737b12a78406f5c5781b09fe34b2de1ccc" -->

```diff
@@ -325,7 +332,14 @@ type form_id =
   | ProofRewriteStep
   | ProofEvalStep
   | ProofFocusStep
-  | ProofForallStep;
+  | ProofForallStep
+  | ProofAssumeStep
+  | ProofGeneralizeStep
+  | ProofRevertStep
+  | ProofHaveStep
+  /* Hypothesis naming: the named `have` and `alias`. */
+  | ProofHaveNamedStep
+  | ProofAliasStep;
 
 type form = {
   id: form_id,
```

</details>

<details>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="22538af77dca85fe934c8e0639205b2c3e065c2c" -->

```diff
@@ -6,7 +6,7 @@ open Example;
 /* ExplainThis documentation for the Proof sort — the prover's step forms.
  *
  * House rule for this file: every message names the facts the step brings
- * into scope and says whether the
+ * into scope (`assume`, `have`) and says whether the
  * step adds a side condition, in the words the Prover slides use, because
  * that is what a user sitting on the step needs to write the next one. */
 
```

</details>

<details>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="d5de9aba0c6821b42aaef5961e6f7dc33fab3e16" -->

```diff
@@ -782,6 +782,8 @@ module Update = {
               switch (row.kind) {
               | Step(Body(rows))
               | Step(Focus(rows)) => chain(None, rows)
+              | Step(Premises({sub, body})) =>
+                chain(None, sub) @ chain(None, body)
               | Step(Leaf)
               | Hole
               | End => []
```

</details>

<details>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="d5de9aba0c6821b42aaef5961e6f7dc33fab3e16" -->

```diff
@@ -1065,6 +1069,11 @@ module View = {
       Rows.single_step(step)
       |> Option.value_map(~default="focus", ~f=justification)
     | Forall(_) => "forall"
+    | Assume(_) => "assume"
+    | Revert(_) => "revert"
+    | Generalize(_) => "generalize"
+    | Have(_) => "have"
+    | Alias(_) => "alias"
     | EmptyHole
     | Invalid(_)
     | MultiHole(_)
```

</details>

<details>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="a40224090f7db367ad5afb03c252a353529d9567" -->

```diff
@@ -819,6 +819,19 @@ let representatives = (cls: Proof.cls): list(Proof.t) =>
       ),
     ]
   | Forall => [Proof.fresh(Forall(some_pat(), hole_proof()))]
+  | Assume => [Proof.fresh(Assume(some_exp(), some_pat(), hole_proof()))]
+  | Alias => [Proof.fresh(Alias(some_pat(), some_exp(), hole_proof()))]
+  | Generalize => [Proof.fresh(Generalize(some_exp(), hole_proof()))]
+  | Revert => [
+      Proof.fresh(Revert(some_exp(), None, hole_proof())),
+      Proof.fresh(Revert(some_exp(), inst(), hole_proof())),
+    ]
+  | Have => [
+      Proof.fresh(Have(some_exp(), None, hole_proof(), hole_proof())),
+      Proof.fresh(
+        Have(some_exp(), Some(some_pat()), hole_proof(), hole_proof()),
+      ),
+    ]
   /* Parens are transparent: their doc is the inner form's, so the
      representative wraps a form that has a worked example. */
   | Parens => [
```

</details>

<details>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="a40224090f7db367ad5afb03c252a353529d9567" -->

```diff
@@ -837,6 +850,11 @@ let example_free = (cls: Proof.cls): bool =>
   | EvalStep
   | Focus
   | Forall
+  | Assume
+  | Generalize
+  | Revert
+  | Have
+  | Alias
   | Parens => false
   };
 
```

</details>

<details>
<summary><code>test/evaluator/Test_Evaluator.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Evaluator.re" baseBlob="44f6e100e15507211d3cf2fc79461c3e5c4861d5" -->

```diff
@@ -38,8 +38,12 @@ let tests =
     Test_StructuralRecursion.tests,
     Test_FunContracts.tests,
     Test_Obligations.tests,
+    Test_Generalize.tests,
+    Test_Revert.tests,
     Test_Instantiation.tests,
     Test_ClosureLibrary.tests,
+    Test_Have.tests,
+    Test_HypothesisNaming.tests,
     Test_FunctionTotality.tests,
     Test_ListFoldLibrary.tests,
     Test_Focus.tests,
```

</details>

<details>
<summary><code>test/evaluator/Test_FloatEquality.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_FloatEquality.re" baseBlob="acb39136eb0018c76de0c9977d5255d27fe0a034" -->

```diff
@@ -1,5 +1,6 @@
 open Language;
 open Test_Evaluator_Prelude;
+open Test_ProofMap.Harness;
 
 /* `==` is the equality the checker rewrites with, so it has to tell apart
  * any two floats a program can: `0.0` and `-0.0` differ (`1.0 /. x`
```

</details>

<details>
<summary><code>test/evaluator/Test_ProofMap.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" baseBlob="1103276ec69d65271df3b9c690822f2abeb90784" -->

```diff
@@ -138,7 +138,16 @@ module Harness = {
         | None => find_marked_sub(pm, p2)
         }
       | Parens(body)
-      | Forall(_, body) => find_marked_sub(pm, body)
+      | Forall(_, body)
+      | Assume(_, _, body)
+      | Alias(_, _, body)
+      | Generalize(_, body)
+      | Revert(_, _, body) => find_marked_sub(pm, body)
+      | Have(_, _, sub, body) =>
+        switch (find_marked_sub(pm, sub)) {
+        | Some(_) as s => s
+        | None => find_marked_sub(pm, body)
+        }
       | EmptyHole
       | Invalid(_)
       | MultiHole(_)
```

</details>

<details>
<summary><code>test/evaluator/Test_ProofMap.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" baseBlob="1103276ec69d65271df3b9c690822f2abeb90784" -->

```diff
@@ -1004,7 +1094,7 @@ let test_conditional_rule_closed_discharges = () => {
  * evaluated (open goals never are) and nothing in scope covers it, so it
  * is Pending and the use is ProvenModulo. */
 let test_conditional_rule_open_pending = () => {
-  let src = {|theorem inv = forall x -> x != 0 ==> x == x proof ? in theorem u = forall y -> y == y proof from y do rewrite inv end end; from y == y do rewrite refl end end in u|};
+  let src = {|theorem inv = forall x -> x != 0 ==> x == x proof assume h = x != 0 => from x == x do rewrite refl end end in theorem u = forall y -> y == y proof from y do rewrite inv end end; from y == y do rewrite refl end end in u|};
   let (state, _, elab) = src |> parse_exp |> eval_with_proof;
   let pm = EvaluatorState.get_proof_map(state);
   let use_proof = proof_of_named("u", elab);
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="88faac3f7b2536cf1f9ee008d63fa680fee4a4d7" -->

```diff
@@ -478,7 +718,7 @@ module State = {
       () => {
         let f =
           Fixture.mk(
-            {|theorem t = 1 + 1 == 2 proof from 1 + 1 do step end in t|},
+            {|theorem t = forall x -> x == 1 proof have 1 == 1 proof ? => from 1 + 1 do step end in t|},
           );
         let f = Fixture.act(f, (first(f.rows).key, Goal(Move(Start))));
         let again =
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="88faac3f7b2536cf1f9ee008d63fa680fee4a4d7" -->

```diff
@@ -3158,6 +3738,7 @@ module Offers = {
 let tests = (
   "StepperView",
   Walk.tests
+  @ Scopes.tests
   @ State.tests
   @ Picking.tests
   @ Regressions.tests
```

</details>
