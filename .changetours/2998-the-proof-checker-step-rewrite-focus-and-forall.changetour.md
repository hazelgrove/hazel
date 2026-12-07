---
schemaVersion: 1
prNumber: 2998
prOwner: hazelgrove
prRepo: hazel
baseSha: df922f13dbb77a177ac9b0ca1293393a5c9b2b2d
headSha: 20f7eea04083228f12c334833f6a6b0fcfcd8c3d
---

# The proof checker: step, rewrite, focus and forall

Proofs are now checked, in the evaluation worker: the checker threads a goal through each step and records the goals in and out of every step, with its errors and side conditions. Four step forms arrive with their syntax: `step` (full β), `rewrite`/`rewriteleft` with a theorem or builtin axiom, `from … at n do … end` to focus on a subterm, and `forall x =>`. Theorems get a namespace of their own, so later proofs can cite them, and the context inspector lists them.

## Step forms in the syntax

The proof sort gains its step forms. `AxiomStep` is both `rewrite` and `rewriteleft`, with a direction and an optional `with x = e` instantiation. `EvalStep` is `step`. `Focus` holds a selector, an optional occurrence and a sub-proof. `Forall` names a goal's binder.

<details open>
<summary><code>src/language/term/Grammar.re</code> · The step forms: `AxiomStep`, `EvalStep`, `Focus` and `Forall`.</summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" summary="The step forms: `AxiomStep`, `EvalStep`, `Focus` and `Forall`." baseBlob="ad988c2df6406d101e367b4bdf0d76e22d34493d" -->

```diff
@@ -155,8 +155,38 @@ and proof_term('a) =
   | EmptyHole
   | MultiHole(list(any_t('a)))
   | Seq(proof_t('a), proof_t('a))
-  /* `( <proof> )`: grouping only. */
+  /* `( <proof> )`: grouping only, which the checker, statics and
+   * stepper all look through. It delimits a wrapping form like
+   * `forall x => ...` inside a larger proof, such as the left of a `;`. */
   | Parens(proof_t('a))
+  /* The rewrite steps act at the root of the incoming goal; `Focus`
+   * points them at a subterm.
+   *
+   * `rewrite <fact> end` rewrites with a rule in scope, and
+   * `rewriteleft <fact> end` with it right to left. `instantiation` is
+   * the optional `with <var> = <exp>` clause: an explicit instantiation
+   * of one of the cited rule's binders, seeded into the match context
+   * before matching. One binding per step. */
+  | AxiomStep({
+      direction: Direction.t,
+      equality: exp_t('a),
+      instantiation: option((exp_t('a), exp_t('a))),
+    })
+  /* `step`: one evaluation step at the root, a rewrite whose replacement
+   * is computed. The checker takes the step function as a parameter. */
+  | EvalStep
+  /* `from <selector> do <proof> end`, or `from <selector> at 2 do ...`:
+   * check <proof> against one occurrence of <selector> in the goal, and
+   * put its result back in place of that occurrence. The selector may use
+   * the `$e`/`$v`/`$x` metavariables. `ordinal` counts matches from 1,
+   * left to right; without one the first match is meant. It is annotated
+   * like a term, so its token keeps its id and whitespace. */
+  | Focus({
+      ordinal: option(Annotated.t(int, 'a)),
+      selector: exp_t('a),
+      body: proof_t('a),
+    })
+  | Forall(pat_t('a), proof_t('a))
 and proof_t('a) = Annotated.t(proof_term('a), 'a)
 and stepper_filter_kind_t('a) =
   | Filter(filter('a))
```

</details>

<details open>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="ad988c2df6406d101e367b4bdf0d76e22d34493d" -->

```diff
@@ -335,7 +365,10 @@ and map_any_annotation: 'a 'b. ('a => 'b, any_t('a)) => any_t('b) =
 and map_proof_annotation: 'a 'b. ('a => 'b, proof_t('a)) => proof_t('b) =
   (f, e) => {
     let annotation = f(e.annotation);
+    let exp = map_exp_annotation(f);
+    let pat = map_pat_annotation(f);
     let proof = map_proof_annotation(f);
+    let inst = Option.map(~f=((v, i)) => (exp(v), exp(i)));
     {
       term:
         switch (e.term) {
```

</details>

<details open>
<summary><code>src/language/term/Grammar.re</code> · Annotation mapping descends into the step forms.</summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" summary="Annotation mapping descends into the step forms." baseBlob="ad988c2df6406d101e367b4bdf0d76e22d34493d" -->

```diff
@@ -344,6 +377,29 @@ and map_proof_annotation: 'a 'b. ('a => 'b, proof_t('a)) => proof_t('b) =
         | MultiHole(l) => MultiHole(List.map(~f=map_any_annotation(f), l))
         | Seq(p1, p2) => Seq(proof(p1), proof(p2))
         | Parens(p) => Parens(proof(p))
+        | AxiomStep({direction, equality, instantiation}) =>
+          AxiomStep({
+            direction,
+            equality: exp(equality),
+            instantiation: inst(instantiation),
+          })
+        | EvalStep => EvalStep
+        | Focus({ordinal, selector, body}) =>
+          Focus({
+            ordinal:
+              Option.map(
+                ~f=
+                  (o: Annotated.t(int, _)) =>
+                    Annotated.{
+                      term: o.term,
+                      annotation: f(o.annotation),
+                    },
+                ordinal,
+              ),
+            selector: exp(selector),
+            body: proof(body),
+          })
+        | Forall(x, body) => Forall(pat(x), proof(body))
         },
       annotation,
     };
```

</details>

<details open>
<summary><code>src/language/term/Grammar.re</code> · Factory constructors for the step forms.</summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" summary="Factory constructors for the step forms." baseBlob="ad988c2df6406d101e367b4bdf0d76e22d34493d" -->

```diff
@@ -1130,6 +1186,44 @@ module Factory = (DefaultAnnotation: DefaultAnnotation) => {
       term: Parens(p),
       annotation: default_annotation(ann),
     };
+    let axiom_step =
+        (~ann=?, ~direction, ~equality, ~instantiation=None, ())
+        : proof_t(DefaultAnnotation.t) => {
+      term:
+        AxiomStep({
+          direction,
+          equality,
+          instantiation,
+        }),
+      annotation: default_annotation(ann),
+    };
+    let eval_step = (~ann=?, ()): proof_t(DefaultAnnotation.t) => {
+      term: EvalStep,
+      annotation: default_annotation(ann),
+    };
+    let focus =
+        (~ann=?, ~ordinal=None, selector, body): proof_t(DefaultAnnotation.t) => {
+      term:
+        Focus({
+          ordinal:
+            Option.map(
+              ~f=
+                n =>
+                  Annotated.{
+                    term: n,
+                    annotation: default_annotation(None),
+                  },
+              ordinal,
+            ),
+          selector,
+          body,
+        }),
+      annotation: default_annotation(ann),
+    };
+    let forall = (~ann=?, x, body): proof_t(DefaultAnnotation.t) => {
+      term: Forall(x, body),
+      annotation: default_annotation(ann),
+    };
   };
 
   module StepperFilter = {
```

</details>

<details open>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="3904786aa066e7ccdc1886d6741696a0e493b0bb" -->

```diff
@@ -4,6 +4,10 @@ type cls =
   | EmptyHole
   | MultiHole
   | Seq
+  | AxiomStep
+  | EvalStep
+  | Focus
+  | Forall
   | Parens;
 
 include TermBase.Proof;
```

</details>

<details open>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="3904786aa066e7ccdc1886d6741696a0e493b0bb" -->

```diff
@@ -25,7 +29,11 @@ let rec cls_of_term: Grammar.proof_term('a) => cls =
   | MultiHole(_) => MultiHole
   | Seq(_, _) => Seq
   /* As `Exp.cls_of_term` does, report the form inside the parens. */
-  | Parens(p) => cls_of_term(p.term);
+  | Parens(p) => cls_of_term(p.term)
+  | AxiomStep(_) => AxiomStep
+  | Forall(_, _) => Forall
+  | EvalStep => EvalStep
+  | Focus(_) => Focus;
 
 /* The docs panel's title for a step: what the user types for it. */
 let show_cls: cls => string =
```

</details>

<details open>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="3904786aa066e7ccdc1886d6741696a0e493b0bb" -->

```diff
@@ -34,7 +42,11 @@ let show_cls: cls => string =
   | MultiHole => "Broken proof"
   | EmptyHole => "? (unfinished proof)"
   | Seq => "; (one step, then the next)"
-  | Parens => "Parenthesized proof";
+  | AxiomStep => "rewrite"
+  | Forall => "forall"
+  | Parens => "Parenthesized proof"
+  | EvalStep => "step"
+  | Focus => "from";
 
 /* Ignores parens and projectors, as `Exp.fast_equal` does. */
 let fast_equal =
```

</details>

<details open>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="3904786aa066e7ccdc1886d6741696a0e493b0bb" -->

```diff
@@ -52,9 +64,13 @@ let children = (p: t): list(t) =>
   switch (p.term) {
   | EmptyHole
   | Invalid(_)
-  | MultiHole(_) => []
+  | MultiHole(_)
+  | AxiomStep(_)
+  | EvalStep => []
   | Seq(p1, p2) => [p1, p2]
-  | Parens(body) => [body]
+  | Focus({body, _})
+  | Parens(body)
+  | Forall(_, body) => [body]
   };
 
 /* Is any step of this proof a hole? Holes in a step's arguments don't
```

</details>

<details open>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="3904786aa066e7ccdc1886d6741696a0e493b0bb" -->

```diff
@@ -65,5 +81,9 @@ let rec has_hole = (p: t): bool =>
   | Invalid(_)
   | MultiHole(_) => true
   | Seq(_)
-  | Parens(_) => List.exists(~f=has_hole, children(p))
+  | Parens(_)
+  | AxiomStep(_)
+  | EvalStep
+  | Focus(_)
+  | Forall(_) => List.exists(~f=has_hole, children(p))
   };
```

</details>

<details open>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="e5dae9a1740e6e759e1c822986c907b74f06ba5f" -->

```diff
@@ -1337,6 +1337,10 @@ and Proof: {
         ~f_proof=continue,
         x,
       ) => {
+    let exp_map_term =
+      Exp.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_rul, ~f_any, ~f_proof);
+    let pat_map_term =
+      Pat.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_rul, ~f_any, ~f_proof);
     let any_map_term =
       Any.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_rul, ~f_any, ~f_proof);
     let proof_map_term =
```

</details>

<details open>
<summary><code>src/language/term/TermBase.re</code> · Proof.map_term descends into the step forms' expressions and patterns.</summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" summary="Proof.map_term descends into the step forms' expressions and patterns." baseBlob="e5dae9a1740e6e759e1c822986c907b74f06ba5f" -->

```diff
@@ -1358,6 +1362,24 @@ and Proof: {
         | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
         | Seq(p1, p2) => Seq(proof_map_term(p1), proof_map_term(p2))
         | Parens(p) => Parens(proof_map_term(p))
+        | AxiomStep({direction, equality, instantiation}) =>
+          AxiomStep({
+            direction,
+            equality: exp_map_term(equality),
+            instantiation:
+              Option.map(
+                ~f=((v, i)) => (exp_map_term(v), exp_map_term(i)),
+                instantiation,
+              ),
+          })
+        | EvalStep => EvalStep
+        | Focus({ordinal, selector, body}) =>
+          Focus({
+            ordinal,
+            selector: exp_map_term(selector),
+            body: proof_map_term(body),
+          })
+        | Forall(x, body) => Forall(pat_map_term(x), proof_map_term(body))
         },
     };
     x |> f_proof(rec_call);
```

</details>

<details open>
<summary><code>src/language/term/Equality.re</code> · Equality compares `with` clauses.</summary>

<!-- changetour:hunk file="src/language/term/Equality.re" summary="Equality compares `with` clauses." baseBlob="e8581fea6186664908bbc3644e044b96d854c7a0" -->

```diff
@@ -919,7 +919,22 @@ let equality =
         p2: TermBase.Proof.t,
       )
       : bool => {
+    let exp' = exp(alphas_exp, alphas_typ);
+    let pat' = pat(alphas_exp, alphas_typ);
     let any' = any(alphas_exp, alphas_typ);
+    /* Optional `with <var> = <exp>` clauses. */
+    let inst' =
+        (
+          n1: option((TermBase.Exp.t, TermBase.Exp.t)),
+          n2: option((TermBase.Exp.t, TermBase.Exp.t)),
+        )
+        : bool =>
+      switch (n1, n2) {
+      | (None, None) => true
+      | (Some((v1, i1)), Some((v2, i2))) => exp'(v1, v2) && exp'(i1, i2)
+      | (None, Some(_))
+      | (Some(_), None) => false
+      };
     let rec proof' = (p1: TermBase.Proof.t, p2: TermBase.Proof.t): bool =>
       switch (p1 |> Annotated.term_of, p2 |> Annotated.term_of) {
       // Wrappers when ignored: unwrap. These cases must come first.
```

</details>

<details open>
<summary><code>src/language/term/Equality.re</code> · Equality on the step forms.</summary>

<!-- changetour:hunk file="src/language/term/Equality.re" summary="Equality on the step forms." baseBlob="e8581fea6186664908bbc3644e044b96d854c7a0" -->

```diff
@@ -937,6 +952,26 @@ let equality =
       | (MultiHole(_), _) => false
       | (Seq(a1, a2), Seq(b1, b2)) => proof'(a1, b1) && proof'(a2, b2)
       | (Seq(_, _), _) => false
+      | (
+          AxiomStep({direction: d1, equality: q1, instantiation: n1}),
+          AxiomStep({direction: d2, equality: q2, instantiation: n2}),
+        ) =>
+        d1 == d2 && exp'(q1, q2) && inst'(n1, n2)
+      | (AxiomStep(_), _) => false
+      | (EvalStep, EvalStep) => true
+      | (EvalStep, _) => false
+      | (
+          Focus({ordinal: o1, selector: s1, body: b1}),
+          Focus({ordinal: o2, selector: s2, body: b2}),
+        ) =>
+        Option.map(~f=Annotated.term_of, o1)
+        == Option.map(~f=Annotated.term_of, o2)
+        && exp'(s1, s2)
+        && proof'(b1, b2)
+      | (Focus(_), _) => false
+      | (Forall(x1, b1), Forall(x2, b2)) =>
+        Option.is_some(pat'(x1, x2)) && proof'(b1, b2)
+      | (Forall(_, _), _) => false
       };
     proof'(p1, p2);
   };
```

</details>

In the editor each variant is a family of its own. `rewrite h with x = e` and `from s at 2 do` share their leading token with the plain form. So typing `with` or `at` switches the tile under construction to the variant, rather than needing a second leading keyword. Proof-sort forms contribute no infix-delimiter prefixes, so `a`, `d` and `w` stay variables outside proofs.

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="08a431838e0549ce3e30ae24d4797fd53b94ccf0" -->

```diff
@@ -303,7 +303,17 @@ let rows_of: family => list(row) =
     ]
   | ModuleExp => [mk_pre_c'(L, P.let_, Exp, [MPat, Exp], Exp)]
   | ModuleMod => [mk_pre_c'(L, P.let_, Mod, [MPat], Exp)]
-  | SigLet => [mk_pre_c'(L, P.let_, Sig, [], Pat)];
+  | SigLet => [mk_pre_c'(L, P.let_, Sig, [], Pat)]
+  | ProofForall => [mk_pre_c(L, P.fun_, Proof, [Pat])]
+  | ProofAxiom => [mk_op_c(L, Proof, [Exp])]
+  | ProofAxiomWith => [mk_op_c(L, Proof, [Exp, Exp, Exp])]
+  /* `rewriteleft h end` applies `h` right to left. */
+  | ProofAxiomRev => [mk_op_c(L, Proof, [Exp])]
+  | ProofAxiomRevWith => [mk_op_c(L, Proof, [Exp, Exp, Exp])]
+  | ProofEval => [mk_op_c(L, Proof, [])]
+  | ProofFocus => [mk_op_c(L, Proof, [Exp, Proof])]
+  /* `from <selector> at <n> do <proof> end`, the nth occurrence. */
+  | ProofFocusAt => [mk_op_c(L, Proof, [Exp, Exp, Proof])];
 
 /* Join a family's rows with its label (FormId.label_of_family, the
  * label's single home). Failfast: a mold whose child count disagrees
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="08a431838e0549ce3e30ae24d4797fd53b94ccf0" -->

```diff
@@ -385,9 +395,10 @@ let infix_delimiter_ops_prefixes: list(Token.t) =
   forms
   |> List.filter_map(~f=((fam, form: def)) => {
        switch ((form.mold.nibs |> snd).shape) {
-       /* The theorem's `proof` delimiter would make the common short
-          variable `p` mold as an operator in broken buffers outside
-          proofs. */
+       /* The prover's delimiters (`at`, `do`, `with`, `proof`) would
+          make common short variables (`a`, `d`, `w`, `p`) mold as
+          operators in broken buffers outside proofs. */
+       | _ when form.mold.out == Proof => None
        | _ when fam == Theorem => None
        /* Only NON-leading delimiters contribute prefixes. A
           non-leading delimiter (the `in` of a let) is typed in infix
```

</details>

<details open>
<summary><code>src/language/grammar/FormId.re</code></summary>

<!-- changetour:hunk file="src/language/grammar/FormId.re" baseBlob="68ea2a67660cb98bb9c246ac724be70c7d20f972" -->

```diff
@@ -138,7 +138,19 @@ type family =
   | ModType
   | ModuleExp
   | ModuleMod
-  | SigLet;
+  | SigLet
+  /* Proof steps. Typing a leading delimiter expands to the first family
+     whose label starts with it, so each plain step comes before the
+     variants that share its leading token (`rewrite` before
+     `rewrite ... with`). */
+  | ProofForall
+  | ProofAxiom
+  | ProofAxiomWith
+  | ProofAxiomRev
+  | ProofAxiomRevWith
+  | ProofEval
+  | ProofFocus
+  | ProofFocusAt;
 
 /* A form identity, sort-free: label is derived from the form alone;
  * the mold is derived from (form, sort) where sort is the tile's
```

</details>

<details open>
<summary><code>src/language/grammar/FormId.re</code></summary>

<!-- changetour:hunk file="src/language/grammar/FormId.re" baseBlob="68ea2a67660cb98bb9c246ac724be70c7d20f972" -->

```diff
@@ -253,7 +265,15 @@ let label_of_family: family => Label.t =
   | ModType => ["type", "="]
   | ModuleExp => ["module", "=", "in"]
   | ModuleMod => ["module", "="]
-  | SigLet => ["let"];
+  | SigLet => ["let"]
+  | ProofForall => ["forall", "=>"]
+  | ProofAxiom => ["rewrite", "end"]
+  | ProofAxiomWith => ["rewrite", "with", "=", "end"]
+  | ProofAxiomRev => ["rewriteleft", "end"]
+  | ProofAxiomRevWith => ["rewriteleft", "with", "=", "end"]
+  | ProofEval => ["step"]
+  | ProofFocus => ["from", "do", "end"]
+  | ProofFocusAt => ["from", "at", "do", "end"];
 
 let label_of: t => Label.t =
   fun
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code> · `MakeTerm` reads each step family, absorbing the `at n` literal's id.</summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" summary="`MakeTerm` reads each step family, absorbing the `at n` literal's id." baseBlob="d4b56d83564f8544456cc6e316ed7eb3553e0bc1" -->

```diff
@@ -1733,36 +1733,108 @@ and mpat_term: unsorted => TermBase.MPat.term = {
 }
 
 and proof = unsorted => {
-  let term = proof_term(unsorted);
+  let (term, inner_ids) = proof_term(unsorted);
   let lexeme = take_lexeme();
-  return(p => Proof(p), ~lexeme, ids(unsorted), term);
+  /* Own tile ids first, then absorbed child ids. */
+  let ids = ids(unsorted) @ inner_ids;
+  return(p => Proof(p), ~lexeme, ids, term);
 }
-and proof_term: unsorted => Proof.term = {
+/* Also returns the ids absorbed from a child, as exp_term does: `at n`
+   absorbs its literal's tile id. */
+and proof_term: unsorted => (Proof.term, list(Id.t)) = {
+  let ret = (term: Proof.term) => (term, []);
   let hole = unsorted => Proof.hole(kids_of_unsorted(unsorted));
+  let axiom = (~instantiation=?, direction, equality: Exp.t) =>
+    ret(
+      AxiomStep({
+        equality,
+        direction,
+        instantiation,
+      }),
+    );
   fun
   | Op(tiles) as tm =>
     switch (tiles) {
     | ([(_id, tile)], []) =>
       switch (tile) {
       | (F(Tok(t)), []) when is_hole_label(t) =>
         set_lexeme(t);
-        hole(tm);
-      | (F(Compound(Parens)), [Proof(body)]) => Parens(body)
+        ret(hole(tm));
+      | (F(Compound(Parens)), [Proof(body)]) => ret(Parens(body))
       | (F(Compound(Parens)), [kid]) =>
         /* Cross-sort parens (see the exp case) */
-        Parens(IdTagged.mk_internal([Id.mk()], Proof.hole([kid])))
+        ret(Parens(IdTagged.mk_internal([Id.mk()], Proof.hole([kid]))))
+      | (F(Compound(ProofAxiom)), [Exp(equality)]) =>
+        axiom(Right, equality)
+      | (F(Compound(ProofAxiomRev)), [Exp(equality)]) =>
+        axiom(Left, equality)
+      | (
+          F(Compound(ProofAxiomWith)),
+          [Exp(equality), Exp(var), Exp(inst)],
+        ) =>
+        axiom(~instantiation=(var, inst), Right, equality)
+      | (
+          F(Compound(ProofAxiomRevWith)),
+          [Exp(equality), Exp(var), Exp(inst)],
+        ) =>
+        axiom(~instantiation=(var, inst), Left, equality)
+      | (F(Compound(ProofEval)), []) => ret(EvalStep)
+      | (F(Compound(ProofFocus)), [Exp(selector), Proof(body)]) =>
+        ret(
+          Focus({
+            ordinal: None,
+            selector,
+            body,
+          }),
+        )
+      /* The occurrence keeps its literal's annotation, so it prints back
+         with its id and whitespace, and the focus absorbs the literal's
+         tile id. Anything but a positive literal makes the focus a hole. */
+      | (
+          F(Compound(ProofFocusAt)),
+          [Exp(selector), Exp(at), Proof(body)],
+        ) =>
+        let n =
+          switch (at.term) {
+          | Atom(Int(n)) => Bigint.to_int(n)
+          | _ => None
+          };
+        switch (n) {
+        | Some(n) when n >= 1 =>
+          let ids = at.annotation.ids;
+          adopted_ids := ids @ adopted_ids^;
+          (
+            Focus({
+              ordinal:
+                Some({
+                  term: n,
+                  annotation: at.annotation,
+                }),
+              selector,
+              body,
+            }),
+            ids,
+          );
+        | _ => ret(hole(tm))
+        };
       | (F(Tok(t)), []) when t != " " && !Token.is_explicit_hole(t) =>
-        Invalid(t)
-      | _ => hole(tm)
+        ret(Invalid(t))
+      | _ => ret(hole(tm))
       }
-    | _ => hole(tm)
+    | _ => ret(hole(tm))
+    }
+  | Pre(tiles, Proof(body)) as tm =>
+    switch (tiles) {
+    | ([(_id, (F(Compound(ProofForall)), [Pat(p)]))], []) =>
+      ret(Forall(p, body))
+    | _ => ret(hole(tm))
     }
   | Bin(Proof(p1), tiles, Proof(p2)) as tm =>
     switch (tiles) {
-    | ([(_id, (F(Compound(CellJoin)), []))], []) => Seq(p1, p2)
-    | _ => hole(tm)
+    | ([(_id, (F(Compound(CellJoin)), []))], []) => ret(Seq(p1, p2))
+    | _ => ret(hole(tm))
     }
-  | (Pre(_) | Post(_) | Bin(_)) as tm => hole(tm);
+  | (Pre(_) | Post(_) | Bin(_)) as tm => ret(hole(tm));
 }
 
 and rul = (unsorted): Rul.t => {
```

</details>

<details open>
<summary><code>src/haz3lcore/zipper/action/Insert.re</code> · `switch_variant`: typing `with` or `at` turns the plain tile into its variant.</summary>

<!-- changetour:hunk file="src/haz3lcore/zipper/action/Insert.re" summary="`switch_variant`: typing `with` or `at` turns the plain tile into its variant." baseBlob="9573d2dfe5459064ab2dc322f1dfd44c43e2674d" -->

```diff
@@ -124,6 +124,73 @@ let insert_shard_core =
   };
 };
 
+/* Proof steps with a `with` or `at` variant share the plain step's
+ * leading token, so they expand to the plain form and the later
+ * `with`/`at` token switches the tile to the variant. This rewrites the
+ * nearest tile left of the caret that `variant` maps to a new family. The
+ * scan stops at any other incomplete tile, since the token belongs to it.
+ * The pieces between that tile and the caret are the variant's first
+ * child, so they take its sort. */
+let switch_variant = (variant: Tile.t => option(Form.family), z: t): t => {
+  let (pre, suf) = z.relatives.siblings;
+  let rec go = (child: Segment.t, rev_before: list(Piece.t)) =>
+    switch (rev_before) {
+    | [] => None
+    | [Tile(t) as p, ...rest] =>
+      switch (variant(t)) {
+      | Some(fam) =>
+        let t = {
+          ...t,
+          form: Compound(fam),
+          sort: Proof,
+        };
+        let child =
+          switch (Tile.mold(t).in_) {
+          | [sort, ..._] => Segment.remold(child, sort)
+          | [] => child
+          };
+        Some(List.rev(rest) @ [Tile(t), ...child]);
+      | None when !Tile.is_complete(t) => None
+      | None => go([p, ...child], rest)
+      }
+    | [p, ...rest] => go([p, ...child], rest)
+    };
+  switch (go([], List.rev(pre))) {
+  | Some(pre) => {
+      ...z,
+      relatives: {
+        ...z.relatives,
+        siblings: (pre, suf),
+      },
+    }
+  | None => z
+  };
+};
+
+let with_variant = (t: Tile.t): option(Form.family) =>
+  switch (t.form, t.shards) {
+  | (Compound(ProofAxiom), [0]) => Some(ProofAxiomWith)
+  | (Compound(ProofAxiomRev), [0]) => Some(ProofAxiomRevWith)
+  | _ => None
+  };
+
+let at_variant = (t: Tile.t): option(Form.family) =>
+  switch (t.form, t.shards) {
+  | (Compound(ProofFocus), [0]) => Some(ProofFocusAt)
+  | _ => None
+  };
+
+/* "at" is a prefix of names like `atom`, so typing one passes through an
+ * "at" token that switches an enclosing focus to its `at` form, and the
+ * next keystroke removes that "at" shard again. An `at` form whose "at"
+ * shard is not down is restored to the plain form. A real switch is
+ * unaffected: insert_shard places the "at" in the same call. */
+let plain_of_at_variant = (t: Tile.t): option(Form.family) =>
+  switch (t.form, t.shards) {
+  | (Compound(ProofFocusAt), [0]) => Some(ProofFocus)
+  | _ => None
+  };
+
 /* Insert a new shard based on token `t` on the `d`-side of the caret */
 let insert_shard =
     (
```

</details>

<details open>
<summary><code>src/haz3lcore/zipper/action/Insert.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/zipper/action/Insert.re" baseBlob="9573d2dfe5459064ab2dc322f1dfd44c43e2674d" -->

```diff
@@ -134,7 +201,14 @@ let insert_shard =
       z: t,
       ~root,
     )
-    : t =>
+    : t => {
+  let z =
+    t == "with" && Zipper.find_missing_shard(t, z) == None
+      ? switch_variant(with_variant, z) : z;
+  let z =
+    t == "at" && Zipper.find_missing_shard(t, z) == None
+      ? switch_variant(at_variant, z)
+      : switch_variant(plain_of_at_variant, z);
   if (Zipper.find_missing_shard(t, z) != None) {
     let z = destroy_selection(z);
     let target = Zipper.find_missing_shard(t, z) |> Option.value_exn;
```

</details>

<details open>
<summary><code>src/haz3lcore/zipper/action/Insert.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/zipper/action/Insert.re" baseBlob="9573d2dfe5459064ab2dc322f1dfd44c43e2674d" -->

```diff
@@ -149,6 +223,7 @@ let insert_shard =
       ~root,
     );
   };
+};
 
 /* Replace `d`-neighbor shard with a new one based on token `t` */
 let replace_shard =
```

</details>

<details>
<summary><code>test/Test_Editing.re</code> · Proof words stay names in expressions, and typed rewrites get the right variant.</summary>

<!-- changetour:hunk file="test/Test_Editing.re" summary="Proof words stay names in expressions, and typed rewrites get the right variant." baseBlob="453afab9e07b6874234db6a53f8789f1ca7996a3" -->

```diff
@@ -6061,6 +6061,71 @@ let fold_tests = [
   ),
 ];
 
+/* Proof words are keywords only in proof syntax: in an expression they are
+ * names, even in a case's rules, where typing falls back to forms of any
+ * sort. */
+let proof_word_tests = {
+  let sorts_of = (word: string, z: Zipper.t): list(string) =>
+    tile_sorts_of_zip(z)
+    |> List.filter_map(~f=((tok, sort)) =>
+         String.equal(tok, word) ? Some(Sort.show(sort)) : None
+       );
+  let typed_at = (init: string, word: string): list(string) =>
+    perform(parse_with_caret(init), string_to_ltr_actions(word))
+    |> sorts_of(word);
+  let in_case_rule = word =>
+    test_case("`" ++ word ++ "` typed in a case's rule is a name", `Quick, () =>
+      check(
+        list(string),
+        word,
+        ["Exp"],
+        typed_at("case 0 | _ => 1 | _ => ¦ end", word),
+      )
+    );
+  /* The rewrite step a theorem's typed proof is: its direction, and
+   * whether it has a `with` clause. */
+  let typed_rewrite = (proof: string): option((string, bool)) => {
+    let z =
+      mk("theorem t = 1 == 1 proof " ++ proof ++ " in t¦")
+      |> perform(Zipper.init());
+    switch (MakeTerm.from_zip_for_sem(z, ~root=Exp).term.term) {
+    | Theorem(_, _, {term: AxiomStep({direction, instantiation, _}), _}, _) =>
+      Some((Direction.show(direction), Option.is_some(instantiation)))
+    | _ => None
+    };
+  };
+  let rewrite_test = (proof, expected) =>
+    test_case(proof, `Quick, () =>
+      check(
+        option(pair(string, bool)),
+        proof,
+        Some(expected),
+        typed_rewrite(proof),
+      )
+    );
+  [
+    in_case_rule("from"),
+    in_case_rule("rewrite"),
+    in_case_rule("rewriteleft"),
+    rewrite_test("rewrite h end", ("Right", false)),
+    rewrite_test("rewriteleft h end", ("Left", false)),
+    rewrite_test("rewrite h with n = 1 end", ("Right", true)),
+    rewrite_test("rewriteleft h with n = 1 end", ("Left", true)),
+    test_case(
+      "`from` typed in an induction's rule is a proof step", `Quick, () =>
+      check(
+        list(string),
+        "from",
+        ["Proof"],
+        typed_at(
+          "theorem t = 1 == 1 proof induction n | 0 => ¦ end in t",
+          "from",
+        ),
+      )
+    ),
+  ];
+};
+
 let tests = [
   ("Editing.Fold", fold_tests),
   ("Editing.PendingDelim", pending_delim_tests),
```

</details>

<details open>
<summary><code>test/Test_Editing.re</code></summary>

<!-- changetour:hunk file="test/Test_Editing.re" baseBlob="453afab9e07b6874234db6a53f8789f1ca7996a3" -->

```diff
@@ -6099,4 +6164,5 @@ let tests = [
   ("Editing.CrossBoundary", cross_boundary_tests),
   ("Editing.InnerDestruct", inner_destruct_tests),
   ("Editing.Grapheme", grapheme_tests),
+  ("Editing.ProofWords", proof_word_tests),
 ];
```

</details>

The menhir parser gets the same forms. `rewrite`, `rewriteleft`, `with`, `from`, `at` and `do` are soft keywords that still parse as names. `step` is not a keyword at all: the parser reads it from an identifier. The colours config used a helper called `at`, which is renamed.

<details open>
<summary><code>src/menhirParser/Lexer.mll</code></summary>

<!-- changetour:hunk file="src/menhirParser/Lexer.mll" baseBlob="dbe67944d09550a4e8944af7bf7a9952abbf171c" -->

```diff
@@ -19,11 +19,15 @@ let semi_token () =
 (* The prover's keywords. Matching them as separate rules overflows
    ocamllex's transition table, so `identifier` looks them up instead.
    The parser's `name` rule accepts most of them as names too; a word added
-   here needs an arm there. *)
+   here needs an arm there. `step` is not a keyword: the parser reads it as
+   a proof step from an IDENT. *)
 let prover_keywords : (string, token) Stdlib.Hashtbl.t =
   let t = Stdlib.Hashtbl.create 32 in
   List.iter ~f:(fun (k, v) -> Stdlib.Hashtbl.replace t k v)
-    [ ("theorem", THEOREM); ("proof", PROOF); ("forall", FORALL) ];
+    [ ("theorem", THEOREM); ("proof", PROOF); ("forall", FORALL);
+      ("rewrite", REWRITE); ("rewriteleft", REWRITELEFT);
+      ("with", WITH);
+      ("from", FROM); ("at", AT); ("do", DO) ];
   t
 
 let advance_line lexbuf =
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="43cdad70f7647e8d70f949e870fcf8399907706c" -->

```diff
@@ -122,6 +122,12 @@ open AST
 %token FORALL
 %token THEOREM
 %token PROOF
+%token REWRITE
+%token REWRITELEFT
+%token WITH
+%token FROM
+%token DO
+%token AT
 
 
 
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="43cdad70f7647e8d70f949e870fcf8399907706c" -->

```diff
@@ -135,6 +141,12 @@ open AST
 %right DASH_ARROW
 %nonassoc IF_EXP
 
+/* The proof prefix form `forall p =>` binds at Precedence.fun_, which is
+   looser than the proof-sequence `;` (Precedence.semi) — so
+   `forall p => a; b` puts the whole sequence in the body, matching the
+   segment parser. */
+%nonassoc PROOF_PRE
+
 /* Flat sequences - tighter than structural forms */
 %right SEMI_COLON
 
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="43cdad70f7647e8d70f949e870fcf8399907706c" -->

```diff
@@ -241,6 +253,12 @@ binExp:
 name:
     | i = IDENT { i }
     | PROOF { "proof" }
+    | REWRITE { "rewrite" }
+    | REWRITELEFT { "rewriteleft" }
+    | WITH { "with" }
+    | FROM { "from" }
+    | AT { "at" }
+    | DO { "do" }
 
 label:
     | l = name { l }
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="43cdad70f7647e8d70f949e870fcf8399907706c" -->

```diff
@@ -443,6 +461,14 @@ proof:
     | QUESTION { EmptyHoleProof }
     | pf1 = proof; SEMI_COLON; pf2 = proof { ProofSeq(pf1, pf2) }
     | OPEN_PAREN; pf = proof; CLOSE_PAREN { ParenProof(pf) }
+    | FORALL; p = pat; EQUAL_ARROW; pf = proof { ProofForall(p, pf) } %prec PROOF_PRE
+    | REWRITE; eq = exp; END { ProofAxiom(eq) }
+    | REWRITELEFT; eq = exp; END { ProofAxiomRev(eq) }
+    | REWRITE; eq = exp; WITH; v = exp; SINGLE_EQUAL; i = exp; END { ProofAxiomWith(eq, v, i) }
+    | REWRITELEFT; eq = exp; WITH; v = exp; SINGLE_EQUAL; i = exp; END { ProofAxiomRevWith(eq, v, i) }
+    | x = IDENT { if String.equal x "step" then ProofEval else failwith ("Parse error: not a proof step: " ^ x) }
+    | FROM; sel = exp; DO; pf = proof; END { ProofFocus(None, sel, pf) }
+    | FROM; sel = exp; AT; n = INT; DO; pf = proof; END { ProofFocus(Some(Bigint.to_int_exn n), sel, pf) }
 
 
 %inline ifExp:
```

</details>

<details open>
<summary><code>src/menhirParser/AST.re</code> · The menhir AST's step forms.</summary>

<!-- changetour:hunk file="src/menhirParser/AST.re" summary="The menhir AST's step forms." baseBlob="3a7037e743e495cdc4489d5b3502946b7a93ea35" -->

```diff
@@ -174,11 +174,26 @@ and exp =
   | Module(list(mod_item))
   | ModuleExp(pat, exp, exp)
 
-/* The proof sort (`proof_term` in Grammar.re). */
+/* The proof sort (`proof_term` in Grammar.re). Like the tiles, the
+   `with` and named variants are separate constructors, and `AxiomStep`'s
+   direction is encoded by the two ProofAxiom* constructors:
+   `rewrite` applies its equality left-to-right (Direction.Right),
+   `rewriteleft` right-to-left (Direction.Left). */
 and proof =
   | EmptyHoleProof
   | ProofSeq(proof, proof)
   | ParenProof(proof)
+  | ProofForall(pat, proof)
+  /* `rewrite <equality> end` */
+  | ProofAxiom(exp)
+  | ProofAxiomRev(exp)
+  /* (equality, var, instantiation): `rewrite <equality> with <var> = <exp>
+     end`. */
+  | ProofAxiomWith(exp, exp, exp)
+  | ProofAxiomRevWith(exp, exp, exp)
+  | ProofEval
+  /* `from <selector> [at <n>] do <proof> end` */
+  | ProofFocus(option(int), exp, proof)
 
 and mod_item =
   | ModItemLet(pat, exp)
```

</details>

<details open>
<summary><code>src/menhirParser/Conversion.re</code> · Converting menhir step forms to core terms.</summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" summary="Converting menhir step forms to core terms." baseBlob="4a47a5627ac603e6c70838583ce8921f651fd03b" -->

```diff
@@ -617,10 +617,29 @@ and Proof: {
 } = {
   open IndicatedG.Proof;
   let rec of_menhir_ast = (pf: AST.proof): IndicatedG.proof => {
+    let inst = (v, i) => (Exp.of_menhir_ast(v), Exp.of_menhir_ast(i));
+    let axiom = (direction, ~instantiation=?, eq) =>
+      axiom_step(
+        ~direction,
+        ~equality=Exp.of_menhir_ast(eq),
+        ~instantiation,
+        (),
+      );
     switch (pf) {
     | EmptyHoleProof => empty_hole()
     | ProofSeq(p1, p2) => seq(of_menhir_ast(p1), of_menhir_ast(p2))
     | ParenProof(p) => parens(of_menhir_ast(p))
+    | ProofForall(p, body) =>
+      forall(Pat.of_menhir_ast(p), of_menhir_ast(body))
+    | ProofAxiom(eq) => axiom(Util.Direction.Right, eq)
+    | ProofAxiomRev(eq) => axiom(Util.Direction.Left, eq)
+    | ProofAxiomWith(eq, v, i) =>
+      axiom(Util.Direction.Right, ~instantiation=inst(v, i), eq)
+    | ProofAxiomRevWith(eq, v, i) =>
+      axiom(Util.Direction.Left, ~instantiation=inst(v, i), eq)
+    | ProofEval => eval_step()
+    | ProofFocus(ordinal, selector, body) =>
+      focus(~ordinal, Exp.of_menhir_ast(selector), of_menhir_ast(body))
     };
   };
 
```

</details>

<details open>
<summary><code>src/menhirParser/Conversion.re</code> · Converting core step forms back to the menhir AST.</summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" summary="Converting core step forms back to the menhir AST." baseBlob="4a47a5627ac603e6c70838583ce8921f651fd03b" -->

```diff
@@ -633,6 +652,26 @@ and Proof: {
     | MultiHole(_) => EmptyHoleProof
     | Seq(p1, p2) => ProofSeq(of_core(p1), of_core(p2))
     | Parens(p) => ParenProof(of_core(p))
+    | Forall(p, body) => ProofForall(Pat.of_core(p), of_core(body))
+    | AxiomStep({direction, equality, instantiation}) =>
+      /* `rewrite` applies the equality left-to-right, `rewriteleft`
+         right-to-left; a `with` clause picks the -With variants. */
+      let eq = Exp.of_core(equality);
+      switch (direction, instantiation) {
+      | (Right, None) => AST.ProofAxiom(eq)
+      | (Left, None) => AST.ProofAxiomRev(eq)
+      | (Right, Some((v, i))) =>
+        AST.ProofAxiomWith(eq, Exp.of_core(v), Exp.of_core(i))
+      | (Left, Some((v, i))) =>
+        AST.ProofAxiomRevWith(eq, Exp.of_core(v), Exp.of_core(i))
+      };
+    | EvalStep => ProofEval
+    | Focus({ordinal, selector, body}) =>
+      ProofFocus(
+        Option.map(~f=Language.Annotated.term_of, ordinal),
+        Exp.of_core(selector),
+        of_core(body),
+      )
     };
   };
 }
```

</details>

<details open>
<summary><code>hazel-programs/config/colors.hz</code></summary>

<!-- changetour:hunk file="hazel-programs/config/colors.hz" baseBlob="2d60398d71ac4c9c3ec73cef2ae655d1b4abde15" -->

```diff
@@ -62,14 +62,14 @@ let theme_of(p : ColorPalette, role : ColorOverrides): ColorScheme = ^^fold(let
 let text_l = color_lightness(p.`ink`) in
 let toward(base, c, t) =
   color_with_lightness(c, base +. (text_l -. base) *. t) in
-# at(c, t) places c on this scheme's OWN contrast axis: t = 0. is the #
+# on_axis(c, t) places c on this scheme's OWN contrast axis: t = 0. is the #
 # page background's lightness, t = 1. the body text's. That is why one #
 # definition is correct in all four schemes, where a fixed lightness is #
 # right in light and invisible in dark. #
-let at(c, t) = toward(bg_l, c, t) in
+let on_axis(c, t) = toward(bg_l, c, t) in
 # wash scales chroma too: a fill wants a wash of its hue, an accent #
 # the whole thing. #
-let wash(c, t, sat) = at(color_saturate(c, sat), t) in
+let wash(c, t, sat) = on_axis(color_saturate(c, sat), t) in
 # a fill must be placed against the surface it actually sits ON, and #
 # not every surface is the page: table rows sit on the code background, #
 # ten lightness points off the page in dark. Same span, same ink. #
```

</details>

The printer defends expressions inside step slots as it does elsewhere. It also parenthesizes the left of a `;` when that side ends in a wrapping form, because the wrapping form's body would otherwise take in the steps after the `;`.

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code> · The precedence a proof form presents to what follows it.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" summary="The precedence a proof form presents to what follows it." baseBlob="8f6f0370deb258a4b76010e1295e2c6589c1af5a" -->

```diff
@@ -371,6 +371,23 @@ let external_precedence_typ = (tp: Typ.t) =>
   | Sig(_) => Precedence.min
   };
 
+/* Only the wrapping forms, whose body extends to the end of the enclosing
+   proof, and `;` can be broken by a following tile. Every other proof is a
+   leaf or closed by `end`. */
+let external_precedence_proof = (p: Proof.t) =>
+  switch (Annotated.term_of(p)) {
+  | EmptyHole
+  | Invalid(_)
+  | Parens(_)
+  | AxiomStep(_)
+  | EvalStep
+  | Focus(_) => Precedence.max
+  | Seq(_, _) => Precedence.semi
+  | Forall(_, _) => Precedence.fun_
+  /* Prints as a single `?` (see proof_to_pretty) */
+  | MultiHole(_) => Precedence.max
+  };
+
 /* Conditional parenthesization helpers.
    With Defensive: add parens based on precedence comparison (original behavior).
    With Structural: never add parens here; only explicit Parens nodes in the term are emitted.
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="8f6f0370deb258a4b76010e1295e2c6589c1af5a" -->

```diff
@@ -1091,6 +1108,10 @@ and parenthesize_rul =
   };
 }
 
+/* Proof forms are keyword-delimited, but the expressions in their slots
+ * still need defending. Each slot is a bracketed tile child, so `min` is
+ * the right level, except a split's scrutinee, which shares its slot
+ * with the `| p => body` chain and defends at `rule_sep`. */
 and parenthesize_proof =
     (
       ~parenthesization: Settings.parenthesization,
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="8f6f0370deb258a4b76010e1295e2c6589c1af5a" -->

```diff
@@ -1099,6 +1120,11 @@ and parenthesize_proof =
       proof: Proof.t,
     )
     : Proof.t => {
+  let go_exp = (~level=Precedence.min, e: Exp.t): Exp.t =>
+    parenthesize(~parenthesization, ~show_ascriptions, ~show_filters, e)
+    |> paren_at(~parenthesization, level);
+  let go_pat = (p: Pat.t): Pat.t =>
+    parenthesize_pat(~parenthesization, ~show_ascriptions, ~show_filters, p);
   let go =
     parenthesize_proof(~parenthesization, ~show_ascriptions, ~show_filters);
   let (term, rewrap: Proof.term => Proof.t) = IdTagged.unwrap(proof);
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code> · `;` parenthesizes a left side that ends in a wrapping form.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" summary="`;` parenthesizes a left side that ends in a wrapping form." baseBlob="8f6f0370deb258a4b76010e1295e2c6589c1af5a" -->

```diff
@@ -1107,7 +1133,42 @@ and parenthesize_proof =
   | Invalid(_)
   | MultiHole(_) => proof
   | Parens(p) => Parens(go(p)) |> rewrap
-  | Seq(p1, p2) => Seq(go(p1), go(p2)) |> rewrap
+  /* `;` is right-associative and a wrapping form's body takes in every
+     step after it, so the left child needs parens when its last step is
+     a wrapping form: bare, `(a; assume h = e => b); c` would read as
+     `a; assume h = e => (b; c)`. Any other left-nested chain prints flat. */
+  | Seq(p1, p2) =>
+    let rec last_step = (p: Proof.t): Proof.t =>
+      switch (Annotated.term_of(p)) {
+      | Seq(_, q) => last_step(q)
+      | _ => p
+      };
+    let p1 = go(p1);
+    let p1 =
+      switch (parenthesization) {
+      | Defensive
+          when external_precedence_proof(last_step(p1)) >= Precedence.fun_ =>
+        Proof.fresh(Parens(p1))
+      | _ => p1
+      };
+    Seq(p1, go(p2)) |> rewrap;
+  | Forall(x, body) => Forall(go_pat(x), go(body)) |> rewrap
+  | AxiomStep({direction, equality, instantiation}) =>
+    AxiomStep({
+      direction,
+      equality: go_exp(equality),
+      instantiation:
+        Option.map(~f=((v, i)) => (go_exp(v), go_exp(i)), instantiation),
+    })
+    |> rewrap
+  | EvalStep => proof
+  | Focus({ordinal, selector, body}) =>
+    Focus({
+      ordinal,
+      selector: go_exp(selector),
+      body: go(body),
+    })
+    |> rewrap
   };
 }
 
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code> · Printing the step forms.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" summary="Printing the step forms." baseBlob="8f6f0370deb258a4b76010e1295e2c6589c1af5a" -->

```diff
@@ -3417,6 +3478,55 @@ and proof_to_pretty = (~settings: Settings.t, p: Proof.t): pretty => {
     let+ s1 = go(p1)
     and+ s2 = go(p2);
     wrap(p, s1 @ [mk_form(CellJoin, id, [])] @ s2);
+  | Forall(x, body) =>
+    let+ x = pat_to_pretty(~settings, x)
+    and+ b = go(body);
+    wrap(p, [mk_form(ProofForall, id, [x])] @ b);
+  | AxiomStep({direction, equality, instantiation}) =>
+    let+ eq = exp_to_pretty(~settings, equality);
+    let inst: list(Segment.t) =
+      switch (instantiation) {
+      | None => []
+      | Some((v, e)) => [
+          exp_to_pretty(~settings, v),
+          exp_to_pretty(~settings, e),
+        ]
+      };
+    let fam: Form.family =
+      switch (direction, instantiation) {
+      | (Right, None) => ProofAxiom
+      | (Right, Some(_)) => ProofAxiomWith
+      | (Left, None) => ProofAxiomRev
+      | (Left, Some(_)) => ProofAxiomRevWith
+      };
+    wrap(p, [mk_form(fam, id, [eq, ...inst])]);
+  | EvalStep => p_just(wrap(p, [mk_form(ProofEval, id, [])]))
+  | Focus({ordinal, selector, body}) =>
+    let+ sel = exp_to_pretty(~settings, selector)
+    and+ at =
+      switch (ordinal) {
+      | Some({term: n, annotation}) when n > 1 =>
+        let at: Exp.t = {
+          term: Atom(Int(Bigint.of_int(n))),
+          annotation,
+        };
+        Some(exp_to_pretty(~settings, at));
+      | Some(_)
+      | None => None
+      }
+    and+ b = go(body);
+    /* `from` isn't a keyword to the spacing heuristics, which would glue
+       it to a following `(`, so the slot opens with a space unless its
+       stored whitespace already does. */
+    let sel =
+      switch (sel) {
+      | [Secondary(_), ..._] => sel
+      | _ => [Secondary(mk_space(Id.mk())), ...sel]
+      };
+    switch (at) {
+    | None => wrap(p, [mk_form(ProofFocus, id, [sel, b])])
+    | Some(at) => wrap(p, [mk_form(ProofFocusAt, id, [sel, at, b])])
+    };
   };
 }
 and any_to_pretty = (~settings: Settings.t, any: Any.t): pretty => {
```

</details>

<details>
<summary><code>test/Test_ExpToSegment.re</code> · Expressions in proof steps get the same defensive parens as elsewhere.</summary>

<!-- changetour:hunk file="test/Test_ExpToSegment.re" summary="Expressions in proof steps get the same defensive parens as elsewhere." baseBlob="1fa759b359c35734a0e7af0240af26cbfecdab60" -->

```diff
@@ -2022,9 +2022,179 @@ let pad_ids_tests = (
   ],
 );
 
+/* Expressions embedded in proof steps get the same defensive parens as
+   any other expression. Steps inserted by the stepper UI are built, not
+   parsed, so they carry no explicit Parens node: `parenthesize` has to
+   descend through the proof to add them, otherwise a `fun`
+   in application-head position reparses as the argument being applied
+   inside the body (`(fun x -> 100 / x)(y)` printing as
+   `fun x -> 100 / x(y)`). */
+let built_fun_ap = (): Exp.t => {
+  let body = Test_Evaluator_Prelude.parse_exp({|100 / x|});
+  let pat = Pat.fresh(Var("x"));
+  let f = Exp.fresh(Fun(pat, body, None, None));
+  Exp.fresh(Ap(Forward, f, Test_Evaluator_Prelude.parse_exp({|y|})));
+};
+
+let theorem_around = (pf: TermBase.Proof.term): Exp.t =>
+  Exp.fresh(
+    Theorem(
+      Pat.fresh(Var("t")),
+      Test_Evaluator_Prelude.parse_exp({|1 == 1|}),
+      Proof.fresh(pf),
+      Exp.fresh(Var("t")),
+    ),
+  );
+
+let proof_paren_test =
+    (name: string, pf: TermBase.Proof.term, expected: string) =>
+  test_case(
+    name,
+    `Quick,
+    () => {
+      let printed = editable_print(theorem_around(pf));
+      check(string, "printed with defensive parens", expected, printed);
+      /* and it reparses to the same text */
+      switch (Parser.to_term(printed, ~root=Exp)) {
+      | Some(t) =>
+        check(string, "reparse fixed point", printed, editable_print(t))
+      | None => Alcotest.fail("failed to reparse: " ++ printed)
+      };
+    },
+  );
+
+let proof_embedded_paren_tests = {
+  let focus = (selector, step: TermBase.Proof.term): TermBase.Proof.term =>
+    Focus({
+      ordinal: None,
+      selector,
+      body: Proof.fresh(step),
+    });
+  let refl: TermBase.Proof.term =
+    AxiomStep({
+      direction: Util.Direction.Right,
+      equality: Exp.fresh(Var("refl")),
+      instantiation: None,
+    });
+  (
+    "Defensive Parens: Proof-Embedded Expressions",
+    [
+      proof_paren_test(
+        {|focus selector: plain fun in application head|},
+        focus(built_fun_ap(), refl),
+        {|theorem t = 1 == 1 proof from (fun x -> 100 / x)(y) do rewrite refl end end in t|},
+      ),
+      /* A built `Seq` whose left arm is a wrapping form: the wrapping
+         form's body slot extends rightward (P.fun_ is looser than P.semi),
+         so without grouping parens `forall y => ?; step` reparses as
+         `Forall(y, Seq(?, eval))`. */
+      proof_paren_test(
+        {|Seq left arm: a wrapping form is parenthesized|},
+        Seq(
+          Proof.fresh(
+            Forall(Pat.fresh(Var("y")), Proof.fresh(EmptyHole)),
+          ),
+          Proof.fresh(EvalStep),
+        ),
+        {|theorem t = 1 == 1 proof(forall y => ?); step in t|},
+      ),
+      /* Control: `;` is associative and right-associative, so a
+         left-nested Seq still prints flat — no parens churn. */
+      proof_paren_test(
+        {|Seq left arm: a nested Seq still prints flat|},
+        Seq(
+          Proof.fresh(
+            Seq(
+              Proof.fresh(focus(Exp.fresh(Var("a")), EvalStep)),
+              Proof.fresh(focus(Exp.fresh(Var("b")), EvalStep)),
+            ),
+          ),
+          Proof.fresh(focus(Exp.fresh(Var("c")), EvalStep)),
+        ),
+        {|theorem t = 1 == 1 proof from a do step end; from b do step end; from c do step end in t|},
+      ),
+    ],
+  );
+};
+
+/* A focus's selector reads back as the same term from its `from … do`
+   slot, whatever form it is: the slot is delimited, so the selector needs
+   no parentheses. Checked with both parsers, and with the linebreaks the
+   printer puts in. */
+let selector_roundtrip_test = (~ordinal=?, selector: string) =>
+  test_case(
+    selector,
+    `Quick,
+    () => {
+      let exp =
+        theorem_around(
+          Focus({
+            ordinal: Option.map(~f=IdTagged.fresh, ordinal),
+            selector: Test_Evaluator_Prelude.parse_exp(selector),
+            body: Proof.fresh(EvalStep),
+          }),
+        );
+      List.iter(
+        ~f=
+          inline => {
+            let printed =
+              print_seg(
+                ExpToSegment.exp_to_segment(
+                  exp,
+                  ~settings=ExpToSegment.Settings.editable(~inline),
+                ),
+              );
+            let reads_back = (parser: string, reparsed: option(Exp.t)) =>
+              switch (reparsed) {
+              | Some(reparsed) =>
+                check(
+                  Test_Evaluator_Prelude.dhexp_typ,
+                  parser ++ ": " ++ printed,
+                  exp,
+                  reparsed,
+                )
+              | None =>
+                Alcotest.fail(parser ++ " failed to reparse: " ++ printed)
+              };
+            reads_back("typing parser", Parser.to_term(printed, ~root=Exp));
+            reads_back(
+              "fast parser",
+              PersistentZipper.parse_text(~source="test", ~root=Exp, printed)
+              |> Option.map(~f=z =>
+                   MakeTerm.from_zip_for_sem(z, ~root=Exp).term
+                 ),
+            );
+          },
+        [true, false],
+      );
+    },
+  );
+
+let selector_roundtrip_tests = (
+  "Round-Trip: Focus Selectors",
+  [
+    selector_roundtrip_test("x"),
+    selector_roundtrip_test("f(x) + 1"),
+    selector_roundtrip_test("a == b"),
+    selector_roundtrip_test("a == b && c == d"),
+    selector_roundtrip_test("if a then b else c"),
+    selector_roundtrip_test("if $e then $e else $e"),
+    selector_roundtrip_test("case x | 0 => 1 | _ => 2 end"),
+    selector_roundtrip_test("fun x -> x + 1"),
+    selector_roundtrip_test("let y = 1 in y + 1"),
+    selector_roundtrip_test("a; b"),
+    selector_roundtrip_test("1 + (if a then b else c)"),
+    selector_roundtrip_test(~ordinal=2, "x + 1"),
+    selector_roundtrip_test(~ordinal=2, "if a then b else c"),
+    selector_roundtrip_test(~ordinal=2, "let y = 1 in y + 1"),
+  ],
+);
+
 let all = [
   tests,
   pad_ids_tests,
+  proof_embedded_paren_tests,
+  selector_roundtrip_tests,
   roundtrip_tests,
   roundtrip_incomplete_tests,
   roundtrip_defensive_paren_tests,
```

</details>

## The checker

`ProofCheck` walks a proof with an incoming goal and returns the outgoing one. Each node's result goes into a `ProofMap` keyed by the node's id. A failed step records a `ProofMark` and passes its incoming goal on, so later steps are still checked against the last good goal. Proven status therefore also needs a mark-free subtree. The checker never calls the dynamics itself: `step` uses a step function the evaluator passes in.

<details open>
<summary><code>src/language/proof/ProofCheck.re</code> · ProofCheck.re: the checker.</summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" summary="ProofCheck.re: the checker." baseBlob="b3ea0282c5e49b3367a3f86e701ca56845113aec" -->

```diff
@@ -0,0 +1,907 @@
+open Util;
+
+/* Proof checker (big-step).
+ *
+ * Walks a proof term, threading an "incoming" goal through each sub-form
+ * and producing an "outgoing" goal (if the proof propagates through).
+ * The walk also builds a ProofMap keyed by each proof sub-term id,
+ * recording the (incoming, outgoing) pair seen at that node, the
+ * `ProofMark.t` errors of the step and the obligations it incurs.
+ *
+ * A step that fails records its mark but passes the incoming goal
+ * through, so later steps are still checked against the last good goal.
+ * Because that can carry `true`/`false` past a broken step, proven and
+ * disproven status also require a mark-free proof subtree
+ * (`ProofMap.status_of_proof`).
+ *
+ * This module doesn't depend on the dynamics (`Transition`,
+ * `Evaluator`): when the checker needs to take an evaluation step, it
+ * calls the injected `step_fn`, which the evaluator supplies when it
+ * invokes the checker.
+ */
+
+type step_result = {
+  auto_incoming: list((string, Exp.t)),
+  auto_outgoing: list((Exp.t, string)),
+  outgoing: Exp.t,
+};
+
+/* Where a `step_fn` takes its step: at the first redex in evaluation
+ * order, or only at the root of the expression it is given. */
+type redex_at =
+  | Anywhere
+  | Root;
+
+type step_fn =
+  (~env: Environment.t(Exp.t), ~at: redex_at, Exp.t) => option(step_result);
+
+let record =
+    (
+      ~ctx: SemanticCtx.t,
+      ~marks: list(ProofMark.t)=[],
+      ~auto_incoming: list((string, Exp.t))=[],
+      ~auto_outgoing: list((Exp.t, string))=[],
+      ~obligations: list(Obligation.t)=[],
+      id: Id.t,
+      incoming: option(Exp.t),
+      outgoing: option(Exp.t),
+      m: ProofMap.t,
+    )
+    : ProofMap.t =>
+  ProofMap.add(
+    id,
+    {
+      incoming,
+      auto_incoming,
+      auto_outgoing,
+      outgoing,
+      marks,
+      obligations,
+      ctx,
+    },
+    m,
+  );
+
+let is_true = (goal: option(Exp.t)): bool =>
+  switch (goal) {
+  | Some(e) => Exp.fast_equal(e, Exp.temp(Atom(Bool(true))))
+  | None => false
+  };
+
+/* Discharging an obligation's goal: by lookup of a fact in scope, then by
+ * closed evaluation, and by nothing else, so a user can always see why
+ * an obligation was discharged. */
+module Discharge = {
+  /* The only normalization in the discharge relation: `P == true` and
+   * `true == P` normalize to `P`, recursively.
+   *
+   * The obligations panel's split exit needs it: `cases P | true =>
+   * ... | false => ...` installs `P == true` as the true branch's
+   * hypothesis, and the obligation the branch has to retire is the bare
+   * `P`.
+   *
+   * Sound in the flat domain: `P == true` denotes `true` only when `P`
+   * does (if `P` is `false` the equation is `false`; if `P` is `err` or ⊥
+   * so is the equation). Being an equivalence, it can be applied to both
+   * sides. */
+  let rec strip_eq_true = (e: Exp.t): Exp.t =>
+    switch (Exp.term_of(e)) {
+    | BinOp(Poly(Equals), a, b) when is_true(Some(b)) => strip_eq_true(a)
+    | BinOp(Poly(Equals), a, b) when is_true(Some(a)) => strip_eq_true(b)
+    | Parens(e') => strip_eq_true(e')
+    | _ => e
+    };
+
+  /* The fact among `among` (by default the facts in scope,
+   * `SemanticCtx.facts`) equal to `goal`, up to `strip_eq_true`: as
+   * written, or else once the definitions they name are unfolded where
+   * they differ. */
+  let lookup =
+      (~among=?, ctx: SemanticCtx.t, goal: Exp.t)
+      : option((Var.t, Id.t, Exp.t)) => {
+    let among =
+      Option.value_or_thunk(among, ~default=() => SemanticCtx.facts(ctx));
+    let goal_nf = strip_eq_true(goal);
+    let find = same =>
+      List.find(among, ~f=((_name, _id, fact)) =>
+        same(fact, goal) || same(strip_eq_true(fact), goal_nf)
+      );
+    switch (find(Exp.fast_equal)) {
+    | Some(_) as found => found
+    | None => find(MatchExp.equal_modulo(~defs=SemanticCtx.get_env(ctx)))
+    };
+  };
+
+  let has_subterm = (matches: Exp.t => bool, e: Exp.t): bool => {
+    let found = ref(false);
+    let _: Exp.t =
+      Exp.map_term(
+        ~f_exp=
+          (continue, e) =>
+            if (matches(e)) {
+              found := true;
+              e;
+            } else {
+              continue(e);
+            },
+        e,
+      );
+    found^;
+  };
+
+  /* Runs `step` to a fixpoint. The fuel bound is generous, since
+   * `step_fn` has no termination signal.
+   *
+   * It stops at the first term holding a dynamic error (`1 / 0`). Each
+   * `step` starts afresh, so it would redo the failed operation inside
+   * the error hole and wrap a new hole around it: the term grows on every
+   * step and never gets anywhere. Stopping only leaves a goal pending,
+   * since a term with an error in it isn't `true`. */
+  let evaluate = (~step: step_fn, ~env, e: Exp.t): Exp.t => {
+    let is_error = (e: Exp.t) =>
+      switch (Exp.term_of(e)) {
+      | DynamicErrorHole(_) => true
+      | _ => false
+      };
+    let rec go = (fuel, e) =>
+      switch (fuel <= 0 ? None : step(~env, ~at=Anywhere, e)) {
+      | Some({outgoing, _}) when has_subterm(is_error, outgoing) => outgoing
+      | Some({outgoing, _}) => go(fuel - 1, outgoing)
+      | None => e
+      };
+    go(1000, e);
+  };
+
+  /* How `goal` is discharged: by lookup, or else by closed evaluation to
+   * `true`. Only a goal whose free variables are all definitions
+   * (`2 != 0`, `f(2) > 0`) is evaluated, and not one that calls a
+   * recursive function: only explicit steps (`step`) run those. Both are
+   * judged on a copy with the definitions substituted. */
+  let find = (~step: step_fn, ~ctx: SemanticCtx.t, goal: Exp.t) => {
+    let substituted =
+      lazy(Substitution.in_exp(SemanticCtx.get_env(ctx), goal));
+    /* Statics against an empty ctx leave an empty co-context exactly
+     * when there are no free variables. */
+    let is_closed = () => {
+      let goal = Lazy.force(substituted);
+      let (statics, _) =
+        Statics.mk(
+          ~ana=Typ.temp(Atom(Bool)),
+          CoreSettings.on,
+          Ctx.empty,
+          goal,
+        );
+      switch (Statics.Map.lookup_exp(Exp.rep_id(goal), statics)) {
+      | Some(info) => List.is_empty(Info.exp_co_ctx(info))
+      | None => true
+      };
+    };
+    /* With its definitions substituted, every recursive function a goal
+     * can call (written in the goal, in a user's closure or in a builtin)
+     * is a `FixF` node in it. */
+    let has_fixpoint = () =>
+      has_subterm(
+        e =>
+          switch (Exp.term_of(e)) {
+          | FixF(_) => true
+          | _ => false
+          },
+        Lazy.force(substituted),
+      );
+    switch (lookup(ctx, goal)) {
+    | Some((_, fact_id, _)) => Obligation.Remote(fact_id)
+    | None when is_closed() && !has_fixpoint() =>
+      is_true(Some(evaluate(~step, ~env=SemanticCtx.get_env(ctx), goal)))
+        ? Obligation.Evaluated : Obligation.Pending
+    | None => Obligation.Pending
+    };
+  };
+
+  /* The obligation to prove `goal`, incurred at step `origin` and
+   * discharged if it can be. */
+  let obligation =
+      (
+        ~step: step_fn,
+        ~ctx: SemanticCtx.t,
+        ~origin: Id.t,
+        ~kind: Obligation.kind,
+        goal: Exp.t,
+      )
+      : Obligation.t =>
+    Obligation.{
+      origin,
+      kind,
+      bindings: SemanticCtx.get_ctx(ctx).entries,
+      goal,
+      discharge: find(~step, ~ctx, goal),
+    };
+};
+
+/* The statement of the fact a step cites by `name`, if a fact has that
+ * name. A captured theorem is refused, with the variables it mentions
+ * that the program has rebound since. */
+let cited_name =
+    (~ctx: SemanticCtx.t, name: Var.t): result(option(Exp.t), ProofMark.t) =>
+  switch (SemanticCtx.lookup_fact(ctx, name)) {
+  | Some(Ok(prop)) => Ok(Some(prop))
+  | Some(Error(rebound)) =>
+    Error(
+      ProofMark.CitesCaptured({
+        theorem: name,
+        rebound,
+      }),
+    )
+  | None => Ok(None)
+  };
+
+/* Domain errors (err) can be stated as booleans: the domain scan's
+ * conditions of the instantiations an axiom or lemma step's match bound
+ * are incurred as ordinary obligations. Eval steps have no gates: they
+ * preserve denotation. Common instantiations (x := y, x := 2,
+ * x := a + b) scan to nothing. */
+let instantiation_conditions =
+    (instantiations: list((Var.t, Exp.t))): list(Exp.t) =>
+  instantiations
+  |> List.concat_map(~f=((_, e)) => DomainConditions.scan(e))
+  |> DomainConditions.dedup;
+
+// Binders
+
+/* `ctx` without the facts that mention any of `names`, for a scope in
+ * which those names are rebound: the facts are about the old binding.
+ * Unlike `ProofCtx`'s capture check, this also hides them from
+ * `Discharge.lookup`. */
+let forget_facts_mentioning =
+    (names: list(Var.t), ctx: SemanticCtx.t): SemanticCtx.t =>
+  SemanticCtx.map_ctx(
+    Ctx.forget_facts(fact =>
+      ProofRule.mentions_any(ProofRule.exp_to_rule(fact), names)
+    ),
+    ctx,
+  );
+
+/* `ctx` extended with the variables `p` binds, at type `ty`. Every proof
+ * binder goes through here. Names in goals and facts are resolved by
+ * scope, so a fact that mentions a rebound name is about what the name
+ * meant outside, and is dropped. That covers a binder that shadows a
+ * definition (`forall len ->`) as well as one that shadows an earlier
+ * binder. */
+let bind = (ctx: SemanticCtx.t, p: Pat.t, ty: Typ.t): SemanticCtx.t =>
+  SemanticCtx.add_from_pattern(
+    forget_facts_mentioning(p |> Pat.bindings |> Binding.variable_names, ctx),
+    p,
+    ty,
+  );
+
+/* Peel the outermost binder from a "for all pat, P" goal, for the
+ * `Forall` proof form: the binder, its type and the body. */
+let rec peel_binder = (goal: Exp.t): option((Pat.t, Typ.t, Exp.t)) =>
+  switch (goal |> Exp.term_of) {
+  /* A goal may parenthesize an inner binder. */
+  | Parens(inner) => peel_binder(inner)
+  | Fun(p, body, t, _) =>
+    let t = OptUtil.get(() => Typ.fresh(Unknown(Internal)), t);
+    Some((p, t, body));
+  | Forall(p, body) => Some((p, Typ.fresh(Unknown(Internal)), body))
+  | _ => None
+  };
+
+/* Introduce a theorem statement's outer binders: extend the semantic ctx
+ * with each binder's variables, and return the remaining core goal,
+ * which keeps any `==>` antecedents. Used by the evaluator to seed the
+ * proof goal. */
+let rec peel_stmt_binders =
+        (ctx: SemanticCtx.t, goal: Exp.t): (SemanticCtx.t, Exp.t) =>
+  switch (goal |> Exp.term_of) {
+  /* Transparent, for the reason spelled out on `peel_binder`. */
+  | Parens(inner) => peel_stmt_binders(ctx, inner)
+  | Forall(p, body) =>
+    let ctx = bind(ctx, p, Typ.fresh(Unknown(Internal)));
+    peel_stmt_binders(ctx, body);
+  | _ => (ctx, goal)
+  };
+
+// Rewrite steps
+
+/* A rewrite step's effect, for a step that only rewrites. */
+let rewritten = (outgoing: Exp.t): step_result => {
+  auto_incoming: [],
+  auto_outgoing: [],
+  outgoing,
+};
+
+/* `axiom <rule> end`: rewrite the goal with a rule in scope. */
+module Axiom = {
+  /* The rewritten goal, with the rule's assumptions instantiated by the
+   * match (the conditions the step incurs as obligations) and the
+   * metavariable instantiations the match bound (for
+   * `instantiation_conditions`).
+   *
+   * Every binder of the rule must be assigned, by the match or by a
+   * `with <var> = <exp>` clause (`~instantiation`), or the step is
+   * refused (`UnderdeterminedInstantiation`). The `with` binding is
+   * seeded into the match context before matching and returned with the
+   * matched ones, so the same gates apply to it. */
+  let apply =
+      (
+        ~statics: ProofStatics.t,
+        ~ctx: SemanticCtx.t,
+        ~direction: Direction.t,
+        ~equality: string,
+        ~instantiation: option((Var.t, Exp.t))=None,
+        goal: Exp.t,
+      )
+      : result((Exp.t, list(Exp.t), list((Var.t, Exp.t))), ProofMark.t) => {
+    open Result.Syntax;
+    let env = SemanticCtx.get_env(ctx);
+    let proof_ctx =
+      ProofCtx.of_theorem_ctx(
+        ~builtins=Axioms.v,
+        ~captured=ctx.captured,
+        SemanticCtx.get_ctx(ctx),
+      );
+    let* rule =
+      ProofCtx.lookup_rule(equality, proof_ctx)
+      |> Result.of_option(~error=ProofMark.UnknownEquality(equality));
+    /* A cited rule with a boolean conclusion `P` reads as `P == true`.
+     * `~statics` settles conclusions whose shape doesn't (a plain
+     * variable, a Bool-typed application). */
+    let rule = ProofRule.BoolReading.apply(~statics=Some(statics), rule);
+    let* bindings =
+      switch (instantiation) {
+      | None => Ok(None)
+      | Some((var, inst)) =>
+        ProofRule.Rewrite.seed(
+          var,
+          inst,
+          ProofRule.Rewrite.empty_bindings(rule.bindings),
+        )
+        |> Option.map(~f=Option.some)
+        |> Result.of_option(
+             ~error=
+               ProofMark.UnknownInstantiationVar({
+                 equality,
+                 var,
+               }),
+           )
+      };
+    /* An explicit citation names the direction, so the boolean reading's
+     * `true |-> P` direction is offered here although rule discovery
+     * suppresses it. */
+    let (l, r) =
+      ProofRule.Rewrite.matches(
+        ~statics,
+        ~env,
+        ~bindings?,
+        ~reverse=true,
+        rule,
+        goal,
+      );
+    let rewrite =
+      switch (direction) {
+      | Direction.Left => l
+      | Direction.Right => r
+      };
+    switch (rewrite) {
+    | None =>
+      Error(
+        RuleDoesNotApply({
+          equality,
+          direction,
+        }),
+      )
+    | Some((_, mctx)) when ProofRule.Rewrite.has_unassigned(mctx) =>
+      Error(UnderdeterminedInstantiation({equality: equality}))
+    | Some((w, mctx)) =>
+      let conditions =
+        List.map(~f=MatchExp.substitute_exp(mctx), rule.assumptions);
+      let instantiations =
+        List.filter_map(
+          ~f=((n, (_, assigned))) => Option.map(~f=e => (n, e), assigned),
+          mctx,
+        );
+      Ok((Exp.replace_all_ids(w), conditions, instantiations));
+    };
+  };
+
+  /* The step as written: the rule's instantiated assumptions and the
+   * instantiations' domain conditions are its obligations. */
+  let check =
+      (
+        ~step: step_fn,
+        ~statics: ProofStatics.t,
+        ~ctx: SemanticCtx.t,
+        ~origin: Id.t,
+        ~direction: Direction.t,
+        ~equality: Exp.t,
+        ~instantiation: option((Exp.t, Exp.t)),
+        goal: Exp.t,
+      )
+      : result((step_result, list(Obligation.t)), ProofMark.t) => {
+    open Result.Syntax;
+    let* equality =
+      ProofSyntax.exp_to_name(equality)
+      |> Result.of_option(~error=ProofMark.MalformedEqualityName);
+    let* _ = cited_name(~ctx, equality);
+    /* A non-variable `with <var>` slot is reported like an unknown binder
+     * name. */
+    let* instantiation =
+      switch (instantiation) {
+      | None => Ok(None)
+      | Some((var, inst)) =>
+        switch (ProofSyntax.exp_to_name(var)) {
+        | Some(var) => Ok(Some((var, inst)))
+        | None =>
+          Error(
+            ProofMark.UnknownInstantiationVar({
+              equality,
+              var: "?",
+            }),
+          )
+        }
+      };
+    let* (out, conditions, instantiations) =
+      apply(~statics, ~ctx, ~direction, ~equality, ~instantiation, goal);
+    /* A condition that is both a premise and a domain condition is
+     * shown once, as the premise the rule states. */
+    let premises = DomainConditions.dedup(conditions);
+    let domain_conditions =
+      instantiation_conditions(instantiations)
+      |> List.filter(~f=c => !List.exists(~f=Exp.fast_equal(c), premises));
+    let obligations =
+      List.map(
+        ~f=Discharge.obligation(~step, ~ctx, ~origin, ~kind=Premise),
+        premises,
+      )
+      @ List.map(
+          ~f=Discharge.obligation(~step, ~ctx, ~origin, ~kind=Definedness),
+          domain_conditions,
+        );
+    Ok((rewritten(out), obligations));
+  };
+};
+
+/* Full β: a redex contracts whatever its argument is, a diverging or
+ * unfinished one included, since there is no function extensionality to
+ * make that unsound. The redexes, at the root of the goal:
+ *   - a lambda, or a named function, recursive or not, applied to
+ *     anything. A recursive definition is unrolled once, and the goal
+ *     names it again afterwards (`Definitions.fold`), so `len(x :: t)`
+ *     steps to `1 + len(t)` whatever `t` is;
+ *   - a `let` binding one variable;
+ *   - a `case` whose scrutinee shows enough structure for an arm to be
+ *     chosen: `x :: app(xs, ys)` matches `y :: t` with `t` bound to
+ *     `app(xs, ys)` unevaluated, but nothing is chosen when an earlier
+ *     arm's pattern needs to see inside an unfinished part.
+ * A contracted call whose body is such a `case` on its parameter
+ * chooses the arm in the same step, as evaluation does. The parameter
+ * must be a variable: a destructuring one needs its argument's shape.
+ * One contraction per step, never a normal form: `loop(0)` unfolds
+ * forever. */
+module Beta = {
+  /* The arm of `case scrut | rules` chosen, with its variables bound. */
+  let choose = (scrut: Exp.t, rules: list((Pat.t, Exp.t))): option(Exp.t) => {
+    let rec go =
+      fun
+      | [] => None
+      | [(p, branch), ...rest] =>
+        switch (PatternMatch.matches(Id.Map.empty, p, scrut).matches) {
+        | Matches(bindings) =>
+          Some(
+            Substitution.in_exp(
+              Substitution.env_for(bindings, ~into=branch),
+              branch,
+            ),
+          )
+        | DoesNotMatch => go(rest)
+        | IndetMatch => None
+        };
+    go(rules);
+  };
+
+  /* A function value as a parameter and a body: a lambda, or a
+   * fixpoint unrolled once. Not through a closure: its body's names mean
+   * what its environment says, not what the goal's scope does. */
+  let rec lambda = (f: Exp.t): option((Var.t, Exp.t)) =>
+    switch (Exp.term_of(f)) {
+    | Parens(f)
+    | Asc(f, _) => lambda(f)
+    | Fun(p, body, _, _) =>
+      ProofSyntax.pat_to_name(p) |> Option.map(~f=x => (x, body))
+    | FixF(p, inner, _) =>
+      switch (ProofSyntax.pat_to_name(p)) {
+      | Some(self) =>
+        lambda(
+          Substitution.in_exp(Environment.of_bindings([(self, f)]), inner),
+        )
+      | None => None
+      }
+    | _ => None
+    };
+
+  /* `body` with `arg` for `x`, without capturing a variable of `arg`. */
+  let substitute = (x: Var.t, arg: Exp.t, body: Exp.t): Exp.t =>
+    Substitution.in_exp(
+      Substitution.env_for([(x, arg)], ~into=body),
+      body,
+    );
+
+  /* A body that is a `case` on what was just substituted chooses its
+   * arm now, when it can. */
+  let and_choose = (e: Exp.t): Exp.t =>
+    switch (Exp.term_of(ProofSyntax.unwrap(e))) {
+    | Match(scrut, rules) =>
+      choose(scrut, rules) |> Option.value(~default=e)
+    | _ => e
+    };
+
+  /* The root of `e` contracted, if it is a redex. */
+  let redex = (~env: Environment.t(Exp.t), e: Exp.t): option(Exp.t) => {
+    open OptUtil.Syntax;
+    let+ contracted =
+      switch (Exp.term_of(ProofSyntax.unwrap(e))) {
+      | Ap(Forward, f, arg) =>
+        let* head =
+          switch (ProofSyntax.exp_to_name(f)) {
+          | Some(name) => Definitions.unfold(env, name)
+          | None => Some(f)
+          };
+        let+ (x, body) = lambda(head);
+        and_choose(substitute(x, arg, body));
+      | Let(p, def, body) =>
+        switch (Exp.term_of(ProofSyntax.unwrap(def))) {
+        | FixF(_) => None
+        | _ =>
+          let+ x = ProofSyntax.pat_to_name(p);
+          substitute(x, def, body);
+        }
+      | Match(scrut, rules) => choose(scrut, rules)
+      | _ => None
+      };
+    Exp.replace_all_ids(contracted);
+  };
+};
+
+/* `step`: one evaluation step at the root of the goal, or, where
+ * evaluation takes none, the redex there contracted (`Beta`). Evaluation
+ * contracts a lambda or `let` itself whatever the argument, as a variable
+ * pattern matches anything, but not a named function whose argument isn't
+ * a value yet. The evaluator inlines the definitions it looks up, and the
+ * goals it leaves name them again (`Definitions.fold`). */
+module Eval = {
+  let check =
+      (~step: step_fn, ~env: Environment.t(Exp.t), goal: Exp.t)
+      : result((step_result, list(Obligation.t)), ProofMark.t) => {
+    let fold = Definitions.fold(env);
+    switch (step(~env, ~at=Root, goal)) {
+    | Some({auto_incoming, auto_outgoing, outgoing}) =>
+      Ok((
+        {
+          auto_incoming:
+            List.map(~f=((j, e)) => (j, fold(e)), auto_incoming),
+          auto_outgoing:
+            List.map(~f=((e, j)) => (fold(e), j), auto_outgoing),
+          outgoing: fold(outgoing),
+        },
+        [],
+      ))
+    | None =>
+      switch (Beta.redex(~env, goal)) {
+      | Some(contracted) => Ok((rewritten(fold(contracted)), []))
+      | None => Error(ProofMark.NothingToStep)
+      }
+    };
+  };
+};
+
+// The walk
+
+/* An axiom, algebrite or eval step rewrites the goal at its root. With no
+ * goal there is nothing to rewrite; a step that doesn't apply is marked
+ * and passes the goal through. */
+let check_rewrite =
+    (
+      ~ctx: SemanticCtx.t,
+      ~id: Id.t,
+      incoming: option(Exp.t),
+      apply:
+        Exp.t => result((step_result, list(Obligation.t)), ProofMark.t),
+    )
+    : (option(Exp.t), ProofMap.t) =>
+  switch (incoming) {
+  | None => (
+      None,
+      record(
+        ~ctx,
+        ~marks=[ProofMark.MissingIncoming],
+        id,
+        None,
+        None,
+        ProofMap.empty,
+      ),
+    )
+  | Some(goal) =>
+    switch (apply(goal)) {
+    | Ok(({auto_incoming, auto_outgoing, outgoing}, obligations)) =>
+      let outgoing = Some(outgoing);
+      (
+        outgoing,
+        record(
+          ~ctx,
+          ~auto_incoming,
+          ~auto_outgoing,
+          ~obligations,
+          id,
+          incoming,
+          outgoing,
+          ProofMap.empty,
+        ),
+      );
+    | Error(mark) => (
+        incoming,
+        record(~ctx, ~marks=[mark], id, incoming, incoming, ProofMap.empty),
+      )
+    }
+  };
+
+/* Threads `incoming` through the proof tree, returning the outgoing goal
+ * (if the proof propagates) and a proof map with an entry at every proof
+ * sub-term id. */
+let rec check =
+        (
+          ~step: step_fn,
+          ~statics: ProofStatics.t,
+          ~ctx: SemanticCtx.t,
+          incoming: option(Exp.t),
+          proof: Proof.t,
+        )
+        : (option(Exp.t), ProofMap.t) => {
+  let id = Proof.rep_id(proof);
+  switch (proof.term) {
+  /* A hole is an unfinished proof, not an error: it passes the goal
+   * through unmarked, so later steps keep working. */
+  | EmptyHole => (
+      incoming,
+      record(~ctx, id, incoming, incoming, ProofMap.empty),
+    )
+  /* Unparseable proof text, or a multi-hole, whose children aren't proof
+   * terms. */
+  | Invalid(_)
+  | MultiHole(_) => (
+      incoming,
+      record(
+        ~ctx,
+        ~marks=[ProofMark.MalformedProofTerm],
+        id,
+        incoming,
+        incoming,
+        ProofMap.empty,
+      ),
+    )
+  | Seq(p1, p2) =>
+    let (out1, m1) = check(~step, ~statics, ~ctx, incoming, p1);
+    let (out2, m2) = check(~step, ~statics, ~ctx, out1, p2);
+    (out2, record(~ctx, id, incoming, out2, ProofMap.union(m1, m2)));
+  /* The parens node records the inner step's outgoing too, so the UI can
+   * key off either id. */
+  | Parens(p) =>
+    let (out, m) = check(~step, ~statics, ~ctx, incoming, p);
+    (out, record(~ctx, id, incoming, out, m));
+  | AxiomStep({direction, equality, instantiation}) =>
+    check_rewrite(
+      ~ctx,
+      ~id,
+      incoming,
+      Axiom.check(
+        ~step,
+        ~statics,
+        ~ctx,
+        ~origin=id,
+        ~direction,
+        ~equality,
+        ~instantiation,
+      ),
+    )
+  | EvalStep =>
+    check_rewrite(
+      ~ctx,
+      ~id,
+      incoming,
+      Eval.check(~step, ~env=SemanticCtx.get_env(ctx)),
+    )
+  | Focus({ordinal, selector, body}) =>
+    check_focus(
+      ~step,
+      ~statics,
+      ~ctx,
+      ~id,
+      incoming,
+      ordinal |> Option.map(~f=Annotated.term_of) |> Option.value(~default=1),
+      selector,
+      body,
+    )
+  | Forall(pat, body) =>
+    check_forall(~step, ~statics, ~ctx, ~id, incoming, pat, body)
+  };
+}
+
+/* A form whose body proves a goal of its own instead of the incoming one
+ * (a peeled binder's body, a pointwise equation). The body's partial result is about that goal, so the
+ * form discharges the incoming goal only when the body reaches `true`;
+ * otherwise the incoming goal passes through. */
+and check_subgoal =
+    (
+      ~step,
+      ~statics,
+      ~ctx,
+      ~body_ctx=ctx,
+      ~id,
+      ~marks=[],
+      ~obligations=[],
+      incoming,
+      subgoal: option(Exp.t),
+      body,
+    )
+    : (option(Exp.t), ProofMap.t) => {
+  let (out_body, m) = check(~step, ~statics, ~ctx=body_ctx, subgoal, body);
+  let outgoing = is_true(out_body) ? out_body : incoming;
+  (outgoing, record(~ctx, ~marks, ~obligations, id, incoming, outgoing, m));
+}
+
+/* `from <selector> at <n> do <body> end`: the body is a chain of its
+ * own whose incoming goal is the selected occurrence, and the focus's
+ * outgoing is the goal with that occurrence replaced by the body's
+ * outgoing. Every step of the body relates its goals by `==`, so by
+ * congruence the replaced goal equals the incoming one. The body's
+ * outgoing keeps its ids in the result; its ids are the occurrence's own
+ * or fresh, since every rewrite step freshens what it writes.
+ *
+ * The occurrence may sit under binders of the goal (a `fun`, a
+ * `forall`, a `let` body, a case arm). In the body each variable they
+ * bind is fresh and arbitrary: it is bound to itself in the env and the
+ * facts that mention its name are dropped, since they are about an
+ * outer variable of that name.
+ *
+ * A selector with no such occurrence is marked, the goal passes through,
+ * and the body is checked with no goal. */
+and check_focus =
+    (~step, ~statics, ~ctx, ~id, incoming, ordinal, selector, body)
+    : (option(Exp.t), ProofMap.t) => {
+  let env = SemanticCtx.get_env(ctx);
+  let target =
+    Option.bind(incoming, ~f=goal =>
+      Occurrence.nth_env_target(~statics, ~env, selector, ordinal - 1, goal)
+      |> Option.map(~f=target => (goal, target))
+    );
+  switch (incoming, target) {
+  | (None, _) =>
+    check_subgoal(
+      ~step,
+      ~statics,
+      ~ctx,
+      ~id,
+      ~marks=[ProofMark.MissingIncoming],
+      None,
+      None,
+      body,
+    )
+  | (Some(_), None) =>
+    let (_, m) = check(~step, ~statics, ~ctx, None, body);
+    (
+      incoming,
+      record(
+        ~ctx,
+        ~marks=[
+          ProofMark.PatternNotFound({
+            selector,
+            ordinal,
+          }),
+        ],
+        id,
+        incoming,
+        incoming,
+        m,
+      ),
+    );
+  | (Some(_), Some((goal, target))) =>
+    let binders = Occurrence.binders(Exp.rep_id(target), goal);
+    let body_ctx =
+      List.fold_left(
+        ~f=(ctx, p: Pat.t) => bind(ctx, p, Typ.fresh(Unknown(Internal))),
+        ~init=ctx,
+        binders,
+      );
+    let (out_body, m) =
+      check(~step, ~statics, ~ctx=body_ctx, Some(target), body);
+    let outgoing =
+      switch (out_body) {
+      | Some(out) =>
+        Some(Occurrence.replace_by_id(Exp.rep_id(target), goal, out))
+      | None => incoming
+      };
+    (outgoing, record(~ctx, id, incoming, outgoing, m));
+  };
+}
+
+/* The binder comes from the incoming goal. A different name written in
+ * the proof renames it, unless the goal already uses that name. */
+and check_forall = (~step, ~statics, ~ctx, ~id, incoming, pat, body) =>
+  switch (Option.map(~f=peel_binder, incoming)) {
+  | None =>
+    check_subgoal(
+      ~step,
+      ~statics,
+      ~ctx,
+      ~id,
+      ~marks=[ProofMark.MissingIncoming],
+      None,
+      None,
+      body,
+    )
+  | Some(Some((p, t, inner))) =>
+    let open_body = (p, inner) =>
+      check_subgoal(
+        ~step,
+        ~statics,
+        ~ctx,
+        ~body_ctx=bind(ctx, p, t),
+        ~id,
+        incoming,
+        Some(inner),
+        body,
+      );
+    switch (ProofSyntax.pat_to_name(p), ProofSyntax.pat_to_name(pat)) {
+    | (Some(from), Some(to_)) when !String.equal(from, to_) =>
+      if (Exp.occurs_free_any([to_], inner)) {
+        check_subgoal(
+          ~step,
+          ~statics,
+          ~ctx,
+          ~id,
+          ~marks=[ProofMark.BinderCaptures({var: to_})],
+          incoming,
+          incoming,
+          body,
+        );
+      } else {
+        let renamed =
+          Pat.map_term(
+            ~f_pat=
+              (continue, q: Pat.t) =>
+                switch (Pat.term_of(q)) {
+                | Var(x) when String.equal(x, from) => {
+                    ...q,
+                    term: Var(to_),
+                  }
+                | _ => continue(q)
+                },
+            p,
+          );
+        /* `to_` maps to itself so that substitution renames an inner
+         * binder that would capture it. */
+        let inner =
+          Substitution.in_exp(
+            Environment.of_bindings([
+              (to_, Exp.fresh(Var(to_))),
+              (from, Exp.fresh(Var(to_))),
+            ]),
+            inner,
+          );
+        open_body(renamed, inner);
+      }
+    | _ => open_body(p, inner)
+    };
+  /* No binder to peel: mark it, but let the body keep working on the goal
+   * as is. */
+  | Some(None) =>
+    check_subgoal(
+      ~step,
+      ~statics,
+      ~ctx,
+      ~id,
+      ~marks=[ProofMark.ExpectedForallGoal],
+      incoming,
+      incoming,
+      body,
+    )
+  };
```

</details>

<details open>
<summary><code>src/language/dynamics/state/ProofMap.re</code> · ProofMap.re: each step's goals, marks, obligations and scope, and the proof's status.</summary>

<!-- changetour:hunk file="src/language/dynamics/state/ProofMap.re" summary="ProofMap.re: each step's goals, marks, obligations and scope, and the proof's status." baseBlob="a4db1227c1efc8011676170b93129406d715e273" -->

```diff
@@ -0,0 +1,124 @@
+open Util;
+
+/* For each proof sub-term the checker reaches, keyed by its `rep_id`: the
+ * goal going into the step and the goal coming out, the marks that the
+ * editor shows on that node, and the scope it was checked in.
+ *
+ * `None` on either side means checking broke down here: the incoming goal
+ * couldn't be computed because an earlier step failed, or this step's
+ * rule didn't apply. */
+
+[@deriving (show({with_path: false}), sexp, yojson)]
+type entry = {
+  incoming: option(Exp.t),
+  auto_incoming: list((string, Exp.t)),
+  auto_outgoing: list((Exp.t, string)),
+  outgoing: option(Exp.t),
+  marks: list(ProofMark.t),
+  /* Obligations incurred by this step (e.g. a cited rule's premises),
+   * with their discharge provenance. Empty for most steps. */
+  obligations: list(Obligation.t),
+  /* The scope the checker checked this step in: the variables and facts
+   * a step written here can use. A form's body is recorded under the
+   * body's own id, with the scope the form opens for it. */
+  ctx: SemanticCtx.t,
+};
+
+[@deriving (show({with_path: false}), sexp, yojson)]
+type t = Id.Map.t(entry);
+
+let empty: t = Id.Map.empty;
+
+let add = (id: Id.t, entry: entry, pm: t): t => Id.Map.add(id, entry, pm);
+
+let lookup = (id: Id.t, pm: t): option(entry) => Id.Map.find_opt(id, pm);
+
+let marks_of = (id: Id.t, pm: t): list(ProofMark.t) =>
+  switch (lookup(id, pm)) {
+  | Some({marks, _}) => marks
+  | None => []
+  };
+
+let error_ids = (pm: t): list(Id.t) =>
+  Id.Map.fold(
+    (id, entry, acc) => List.is_empty(entry.marks) ? acc : [id, ...acc],
+    pm,
+    [],
+  );
+
+/* Union prefers the right-hand side on overlap; used to merge a freshly-
+ * produced proof map into the accumulated state. */
+let union = (a: t, b: t): t => Id.Map.union((_id, _l, r) => Some(r), a, b);
+
+/* No entry in the proof's subtree carries a mark. The checker passes the goal through a failed step unchanged
+ * (`ProofCheck.check`), so a `true` outgoing goal alone doesn't mean the
+ * proof holds. */
+let rec proof_is_clean = (pm: t, proof: Proof.t): bool =>
+  List.is_empty(marks_of(Proof.rep_id(proof), pm))
+  && List.for_all(~f=proof_is_clean(pm), Proof.children(proof));
+
+let outgoing_is = (b: bool, pm: t, proof: Proof.t): bool =>
+  switch (lookup(Proof.rep_id(proof), pm)) {
+  | Some({outgoing: Some(e), _}) =>
+    Exp.fast_equal(e, Exp.temp(Atom(Bool(b))))
+  | Some({outgoing: None, _})
+  | None => false
+  };
+
+/* UI status derived from a proof map for a given proof term:
+ * - `Some(true)` (proven) iff the proof's outgoing expression is the
+ *   literal `true` and no step in the proof is broken.
+ * - `Some(false)` (disproven) iff the proof's outgoing expression is the
+ *   literal `false` and no step in the proof is broken.
+ * - `None` otherwise — incomplete proofs (holes),
+ *   broken steps (marks in the subtree), or any other non-boolean
+ *   outgoing. A
+ *   concrete-but-incorrect proof is not a disproof.
+ *
+ * Mirrors the stepper's expression-validity convention
+ * (`true` / `false` / unknown). */
+let status_of_proof = (pm: t, proof: Proof.t): option(bool) =>
+  if (!proof_is_clean(pm, proof)) {
+    None;
+  } else if (outgoing_is(true, pm, proof)) {
+    Some(true);
+  } else if (outgoing_is(false, pm, proof)) {
+    Some(false);
+  } else {
+    None;
+  };
+
+/* All obligations recorded in the proof subtree, in proof-term order. */
+let rec obligations_of_proof = (pm: t, proof: Proof.t): list(Obligation.t) => {
+  let here =
+    switch (lookup(Proof.rep_id(proof), pm)) {
+    | Some({obligations, _}) => obligations
+    | None => []
+    };
+  here @ List.concat_map(~f=obligations_of_proof(pm), Proof.children(proof));
+};
+
+/* The still-undischarged obligations in the proof subtree. */
+let pending_obligations = (pm: t, proof: Proof.t): list(Obligation.t) =>
+  obligations_of_proof(pm, proof) |> List.filter(~f=Obligation.is_pending);
+
+/* `status_of_proof`, refined by obligations:
+ * - Proven / Refuted: `status_of_proof` is `true`/`false` and nothing in
+ *   the subtree is pending;
+ * - ProvenModulo(obs): proven, but the obligations `obs` are pending;
+ * - Incomplete: everything else. */
+[@deriving (show({with_path: false}), sexp, yojson)]
+type full_status =
+  | Proven
+  | Refuted
+  | ProvenModulo(list(Obligation.t))
+  | Incomplete;
+
+let full_status_of_proof = (pm: t, proof: Proof.t): full_status =>
+  switch (status_of_proof(pm, proof), pending_obligations(pm, proof)) {
+  | (Some(true), []) => Proven
+  | (Some(true), pending) => ProvenModulo(pending)
+  | (Some(false), []) => Refuted
+  | (Some(false), _)
+  | (None, _) => Incomplete
+  };
```

</details>

<details open>
<summary><code>src/language/proof/ProofMark.re</code> · ProofMark.re: the ways a step can fail.</summary>

<!-- changetour:hunk file="src/language/proof/ProofMark.re" summary="ProofMark.re: the ways a step can fail." baseBlob="bd3fb93f163433a2dc3f6e8bdee711a135262e8b" -->

```diff
@@ -0,0 +1,77 @@
+open Util;
+
+/* The ways a proof step can go wrong during checking (ProofCheck), as
+   opposed to the statics' `Mark.t`. Stored in `ProofMap.entry.marks` and
+   rendered like statics errors. */
+
+/* Declaration order is the priority order (for the cursor inspector and
+   error selection): earlier constructors have higher priority, as in
+   `Mark.re`. */
+[@deriving (show({with_path: false}), sexp, yojson, variants)]
+type t =
+  /* Propagation break: this step can't act because the incoming goal is
+   * missing (an earlier step failed, or we're inside an unprovable
+   * forall). */
+  | MissingIncoming
+  /* The proof term itself is malformed syntax (Invalid/MultiHole) —
+   * distinct from an EmptyHole, which is an intentionally-incomplete
+   * proof and carries no mark. */
+  | MalformedProofTerm
+  /* Axiom: equality argument isn't a resolvable name. */
+  | MalformedEqualityName
+  /* Axiom: the named equality rule is not in scope. */
+  | UnknownEquality(string)
+  /* Axiom: the cited theorem mentions variables the
+   * program has rebound since it was stated (`rebound`), so it is about
+   * their earlier bindings. */
+  | CitesCaptured({
+      theorem: string,
+      rebound: list(string),
+    })
+  /* Axiom: the rule exists but doesn't unify with the target in the
+   * chosen direction. */
+  | RuleDoesNotApply({
+      equality: string,
+      direction: Direction.t,
+    })
+  /* Axiom: a rule matched, but the match and any `with` clause left some
+   * of its binders unassigned, so the rewrite would bring them into the
+   * goal free. */
+  | UnderdeterminedInstantiation({equality: string})
+  /* Axiom: a `with <var> = <exp>` clause named something that is not a
+   * binder of the cited rule. The goal passes through, as with the other
+   * citation marks.
+   * `var` is the offending name, or "?" for a non-variable slot. */
+  | UnknownInstantiationVar({
+      equality: string,
+      var: string,
+    })
+  /* Focus: the goal has fewer than `ordinal` matches of `selector`. */
+  | PatternNotFound({
+      selector: Exp.t,
+      ordinal: int,
+    })
+  /* Eval: the root of the goal isn't a redex, even after the steps the
+   * stepper hides (variable lookups and the like). */
+  | NothingToStep
+  /* Forall: incoming goal isn't a `forall`/`fun`-binder. */
+  | ExpectedForallGoal
+  /* Forall: the name the binder gives the variable is also free in the
+   * goal it would be put around, so it would capture that use. */
+  | BinderCaptures({var: string});
+
+let compare = (a: t, b: t): int =>
+  Int.compare(Variants.to_rank(a), Variants.to_rank(b));
+
+let highest = (marks: list(t)): option(t) =>
+  switch (marks) {
+  | [] => None
+  | [h, ...tl] =>
+    Some(
+      List.fold_left(
+        ~f=(best, cur) => compare(cur, best) < 0 ? cur : best,
+        ~init=h,
+        tl,
+      ),
+    )
+  };
```

</details>

`rewrite` reads a fact as a rule. `ProofRule` peels the statement's outer `forall`s and its `==>` antecedents, and a boolean conclusion `P` is read as `P == true`. Matching goes through `MatchExp`, now with metavariables: `$e` and `$v` are non-linear, as in stepper filters, and a named `$x` is linear. `ProofCtx` lists the citable facts innermost first, then the builtin axioms. A fact that mentions a variable the program has since rebound is marked captured and can't be cited.

<details open>
<summary><code>src/language/proof/ProofRule.re</code> · ProofRule.re: a statement read as a conditional rewrite rule, and matching it.</summary>

<!-- changetour:hunk file="src/language/proof/ProofRule.re" summary="ProofRule.re: a statement read as a conditional rewrite rule, and matching it." baseBlob="f6db628b241c79bff864e9e87e08919c9a4050ec" -->

```diff
@@ -1,131 +1,348 @@
 open Util;
 
+/* A theorem statement read as a rewrite rule: `forall x where g ->
+ * A ==> l == r` is the rule `l |-> r` (and back) over the binder `x`,
+ * with the assumptions `g` and `A`. */
+
 [@deriving (show({with_path: false}), sexp, yojson)]
 type conclusion =
   | Equality(Exp.t, Exp.t)
+  /* A boolean conclusion `P`, read as the equation `P == true` (see
+   * `BoolReading`). Not collapsed into `Equality(P, true)` because
+   * display states the reading rather than show an equation nobody
+   * wrote, and because the reverse (`true` |-> `P`) direction is gated
+   * separately (`Rewrite.matches`'s `~reverse`). `exp_to_rule` never
+   * produces this; only the reading does. */
+  | BoolFact(Exp.t)
   | Other(Exp.t);
 
 [@deriving (show({with_path: false}), sexp, yojson)]
 type t = {
   bindings: list(Ctx.entry),
-  // assumptions: list(Exp.t),
+  /* Conditions on the rule, in source order: the peeled top-level `==>`
+   * antecedents (`A ==> B ==> concl` contributes [A, B]). A rule with
+   * assumptions is a conditional rewrite rule; applying it emits each assumption,
+   * instantiated by the match, as an obligation. */
+  assumptions: list(Exp.t),
   conclusion,
 };
 
-let rec exp_to_rule = (exp: Exp.t): t =>
-  switch (exp |> Exp.strip_wrappers |> Exp.term_of) {
+/* Peel only the outer `forall` binders off a theorem statement,
+ * collecting the binders' ctx entries. Returns the remaining core, which
+ * may retain `==>` antecedents. */
+let rec peel_binders = (exp: Exp.t): (list(Ctx.entry), Exp.t) =>
+  switch (exp |> Exp.term_of) {
+  /* A parenthesized binder is still a binder. */
+  | Parens(e) => peel_binders(e)
   | Forall(p, e) =>
     let bindings' =
       SemanticCtx.bind_pattern(p, Typ.temp(Unknown(Internal)), Ctx.empty)
       |> Option.map(~f=(x: Ctx.t) => x.entries)
       |> OptUtil.get(() => []);
-    let {bindings, conclusion} = exp_to_rule(e);
-    {
-      bindings: bindings' @ bindings,
-      conclusion,
-    };
-  // | BinOp(Bool(Or), {term: UnOp(Bool(Not), e1), _}, e2) =>
-  //   // TODO: Negate more generally and implication
-  //   let {bindings, assumptions, conclusion} = exp_to_rule(e2);
-  //   {
-  //     bindings,
-  //     assumptions: [e1] @ assumptions,
-  //     conclusion,
-  //   };
-  | BinOp(Poly(Equals), e1, e2) => {
-      bindings: [],
-      conclusion: Equality(e1, e2),
-    }
-  | _ => {
-      bindings: [],
-      conclusion: Other(exp),
-    }
+    let (bindings, core) = peel_binders(e);
+    (bindings' @ bindings, core);
+  | _ => ([], exp)
   };
 
-let rule_to_exp = (rule: t): Exp.t => {
-  let rec _wrap_assumptions = (assumptions: list(Exp.t), body: Exp.t): Exp.t =>
-    switch (assumptions) {
-    | [] => body
-    | [a, ...rs] =>
-      _wrap_assumptions(
-        rs,
-        Exp.fresh(BinOp(Bool(Or), Exp.fresh(UnOp(Bool(Not), a)), body)),
-      )
-    };
-  let rec wrap_foralls = (bindings: list(Ctx.entry), body: Exp.t): Exp.t =>
-    switch (bindings) {
-    | [] => body
-    | [VarEntry({name, typ, _}), ...rs] =>
-      wrap_foralls(
-        rs,
-        Exp.fresh(
-          Forall(Pat.fresh(Asc(Pat.fresh(Var(name)), typ)), body),
-        ),
-      )
-    | [ConstructorEntry(_) | TVarEntry(_) | LivelitEntry(_), ...rs] =>
-      wrap_foralls(rs, body)
-    };
-  let body =
-    switch (rule.conclusion) {
-    | Equality(e1, e2) => Exp.fresh(BinOp(Poly(Equals), e1, e2))
-    | Other(e) => e
+/* `A ==> B` as `(A, B)`, through parentheses. */
+let rec implication = (exp: Exp.t): option((Exp.t, Exp.t)) =>
+  switch (exp |> Exp.term_of) {
+  | Parens(inner) => implication(inner)
+  | BinOp(Bool(Implies), a, b) => Some((a, b))
+  | _ => None
+  };
+
+/* The rule a statement states, read as written: the boolean reading is
+ * applied only where a rule is used (`BoolReading`). */
+let exp_to_rule = (exp: Exp.t): t => {
+  /* `A ==> B ==> concl` yields ([A, B], concl). */
+  let rec peel_implications = (exp: Exp.t): (list(Exp.t), Exp.t) =>
+    switch (implication(exp)) {
+    | Some((e1, e2)) =>
+      let (assumptions, core) = peel_implications(e2);
+      ([e1, ...assumptions], core);
+    | None => ([], exp)
     };
-  wrap_foralls(
-    rule.bindings,
-    /*wrap_assumptions(rule.assumptions,*/ body /*)*/,
-  );
+  let (bindings, core) = peel_binders(exp);
+  let (antecedents, conclusion) = peel_implications(core);
+  {
+    bindings,
+    assumptions: antecedents,
+    conclusion:
+      switch (conclusion |> Exp.term_of) {
+      | BinOp(Poly(Equals), e1, e2) => Equality(e1, e2)
+      | _ => Other(conclusion)
+      },
+  };
 };
 
+/* The rule's conclusion as written: a `BoolFact` is the bare boolean,
+ * not the equation it is read as. */
 let conclusion_exp = (rule: t): Exp.t =>
   switch (rule.conclusion) {
   | Equality(e1, e2) => Exp.fresh(BinOp(Poly(Equals), e1, e2))
+  | BoolFact(e)
   | Other(e) => e
   };
 
-let rec get_empty_bindings = (ctx: list(Ctx.entry)) =>
-  switch (ctx) {
-  | [] => []
-  | [VarEntry(var_entry), ...rs] => [
-      (var_entry.name, (var_entry.typ, None)),
-      ...get_empty_bindings(rs),
-    ]
-  | [_, ...rs] => get_empty_bindings(rs)
+/* The boolean reading.
+ *
+ * A rule that holds says its conclusion denotes `true`, so a boolean
+ * conclusion `P` (a comparison, a connective, a Bool-typed application)
+ * can be read as the equation `P == true`, which
+ * makes it usable as a rewrite rule. So `... ==> (a * b != 0)` needs no
+ * trailing `== true`.
+ *
+ * The reading is applied where a rule is used (`ProofCheck`'s axiom
+ * step, the stepper's rule display and activity filter), never inside
+ * `exp_to_rule`: goal classification and `conclusion_exp` must see the
+ * proposition as written. */
+module BoolReading = {
+  /* A syntactic answer to "is this expression boolean-valued?". `Unclear`
+   * is the answer for a variable, an application, a `case` or an `if`,
+   * whose type only the statics knows. */
+  type shape =
+    | Boolean
+    | NotBoolean
+    | Unclear;
+
+  let rec shape = (e: Exp.t): shape => {
+    /* Spelled out rather than read off `Operators.semantics_of_bin_op` so
+     * that a new operator is a non-exhaustive-match warning here. */
+    let bin_op_is_bool = (op: Operators.op_bin): bool =>
+      switch (op) {
+      | Bool(And | Or | Implies)
+      | Poly(Equals | NotEquals) => true
+      | Int(op)
+      | SInt(op)
+      | Nat(op) =>
+        switch (op) {
+        | LessThan
+        | LessThanOrEqual
+        | GreaterThan
+        | GreaterThanOrEqual => true
+        | Plus
+        | Minus
+        | Times
+        | Power
+        | Divide => false
+        }
+      | Float(op) =>
+        switch (op) {
+        | LessThan
+        | LessThanOrEqual
+        | GreaterThan
+        | GreaterThanOrEqual
+        | Equals
+        | NotEquals => true
+        | Plus
+        | Minus
+        | Times
+        | Power
+        | Divide => false
+        }
+      | String(Concat) => false
+      };
+    let un_op_is_bool = (op: Operators.op_un): bool =>
+      switch (op) {
+      | Bool(Not) => true
+      | Int(Minus)
+      | Nat(Minus)
+      | SInt(Minus)
+      | Float(Minus) => false
+      };
+    switch (e |> Exp.term_of) {
+    /* Transparent wrappers. `exp_to_rule` does not peel these, so a
+     * parenthesised equation still classifies `Other`; peeling here means
+     * `... ==> (P)` reads the same as `... ==> P`. */
+    | Parens(e)
+    | Projector(_, e)
+    | Asc(e, _) => shape(e)
+    | Atom(Bool(_)) => Boolean
+    | Atom(Int(_) | Nat(_) | SInt(_) | Float(_) | String(_)) => NotBoolean
+    | UnOp(op, _) => un_op_is_bool(op) ? Boolean : NotBoolean
+    | BinOp(op, _, _) => bin_op_is_bool(op) ? Boolean : NotBoolean
+    | ListLit(_)
+    | Tuple(_)
+    | Cons(_, _)
+    | ListConcat(_, _)
+    | Fun(_, _, _, _)
+    | TypFun(_, _, _) => NotBoolean
+    | _ => Unclear
+    };
   };
 
-let can_eq =
-    (~info_map, ~env, rule: t, exp: Exp.t): (option(Exp.t), option(Exp.t)) => {
-  switch (rule.conclusion) {
-  | Equality(a, b) =>
-    let bindings = get_empty_bindings(rule.bindings);
-    (
-      MatchExp.match_exp(~info_map, ~exp_env=env, ~exp_r_ctx=bindings, b, exp)
-      |> Option.map(~f=MatchExp.substitute_exp(_, a)),
-      MatchExp.match_exp(~info_map, ~exp_env=env, ~exp_r_ctx=bindings, a, exp)
-      |> Option.map(~f=MatchExp.substitute_exp(_, b)),
-    );
-  | Other(_) => (None, None)
+  /* `Other(P)` becomes `BoolFact(P)` when `P` is a boolean proposition.
+   * `~statics` is type evidence for an `Unclear` shape; without it, as
+   * in the obligations panel, the reading is purely syntactic. Anything
+   * it can't settle stays `Other`, which can't rewrite. */
+  let apply = (~statics: option(ProofStatics.t)=None, rule: t): t => {
+    let is_bool_prop = (e: Exp.t): bool =>
+      switch (shape(e), statics) {
+      | (Boolean, _) => true
+      | (NotBoolean, _)
+      | (Unclear, None) => false
+      | (Unclear, Some(statics)) =>
+        switch (Option.map(~f=Typ.term_of, statics.typ(Exp.rep_id(e)))) {
+        | Some(Atom(Bool)) => true
+        | Some(_)
+        | None => false
+        }
+      };
+    switch (rule.conclusion) {
+    | Equality(_, _)
+    | BoolFact(_) => rule
+    | Other(e) =>
+      is_bool_prop(e)
+        ? {
+          ...rule,
+          conclusion: BoolFact(e),
+        }
+        : rule
+    };
   };
+
+  /* The equation a `BoolFact` is read as, for display. */
+  let equation = (rule: t): option(Exp.t) =>
+    switch (rule.conclusion) {
+    | BoolFact(e) =>
+      Some(
+        Exp.fresh(BinOp(Poly(Equals), e, Exp.fresh(Atom(Bool(true))))),
+      )
+    | Equality(_, _)
+    | Other(_) => None
+    };
 };
 
-let is_active = (~info_map, ~env, rule: t, exp: Exp.t): bool =>
-  switch (can_eq(~info_map, ~env, rule, exp)) {
-  | (Some(_), _)
-  | (_, Some(_)) => true
-  | _ => false
+/* Rewriting with a rule: matching one side of its conclusion against an
+ * expression (MatchExp) and instantiating the other side. */
+module Rewrite = {
+  /* The match context with every binder of the rule unassigned. */
+  let empty_bindings = (bindings: list(Ctx.entry)): MatchExp.match_ctx =>
+    List.filter_map(
+      ~f=
+        (entry: Ctx.entry) =>
+          switch (entry) {
+          | VarEntry({name, typ, _}) => Some((name, (typ, None)))
+          | ConstructorEntry(_)
+          | TVarEntry(_)
+          | LivelitEntry(_)
+          | TheoremEntry(_) => None
+          },
+      bindings,
+    );
+
+  /* Pre-assign one of the rule's binders in a match context, for a
+   * `with <var> = <exp>` clause. `None` when `name` is not a binder of the
+   * rule, which the caller reports as `UnknownInstantiationVar`. */
+  let seed =
+      (name: Var.t, exp: Exp.t, bindings: MatchExp.match_ctx)
+      : option(MatchExp.match_ctx) =>
+    MatchExp.match_ctx_has(bindings, name)
+      ? Some(
+          List.map(
+            ~f=
+              ((n, (t, e))) =>
+                String.equal(n, name)
+                  ? (n, (t, Some(exp))) : (n, (t, e)),
+            bindings,
+          ),
+        )
+      : None;
+
+  /* A rewrite from a match that left a binder unassigned would bring the
+   * rule's own variable into the goal free. */
+  let has_unassigned = (mctx: MatchExp.match_ctx): bool =>
+    List.exists(
+      ~f=((_, (_, assigned))) => Option.is_none(assigned),
+      mctx,
+    );
+
+  /* The rule's rewrites of `exp` in each direction, (Left, Right), i.e.
+   * (`rewriteleft`, `rewrite`), each with the match context that produced it,
+   * so callers can instantiate the rule's assumptions and detect
+   * unassigned binders. `~bindings` overrides the initial (all
+   * unassigned) match context, which is how a `with` clause is seeded. */
+  let matches =
+      (~statics, ~env, ~bindings=?, ~reverse=false, rule: t, exp: Exp.t)
+      : (
+          option((Exp.t, MatchExp.match_ctx)),
+          option((Exp.t, MatchExp.match_ctx)),
+        ) => {
+    let bindings =
+      switch (bindings) {
+      | Some(b) => b
+      | None => empty_bindings(rule.bindings)
+      };
+    let via = (from, to_) =>
+      MatchExp.match_exp(~statics, ~defs=env, ~exp_r_ctx=bindings, from, exp)
+      |> Option.map(~f=mctx => (MatchExp.substitute_exp(mctx, to_), mctx));
+    switch (rule.conclusion) {
+    /* Right matches the LHS and rewrites to the RHS. */
+    | Equality(a, b) => (via(b, a), via(a, b))
+    /* Read as `P == true`. Forward (`rewrite`) rewrites `P` to `true`.
+     *
+     * Reverse (`rewriteleft`) rewrites a `true` in the goal to `P`. That is
+     * sound, but `true` occurs everywhere, so offering it during rule
+     * discovery would make every boolean rule "active" at every `true`.
+     * Only an explicit citation, which names the rule, the direction and
+     * the occurrence, turns it on (`~reverse`). */
+    | BoolFact(p) => (
+        reverse ? via(Exp.fresh(Atom(Bool(true))), p) : None,
+        via(p, Exp.fresh(Atom(Bool(true)))),
+      )
+    | Other(_) => (None, None)
+    };
+  };
+
+  /* The rewrites the checker accepts: those whose match assigned every
+   * binder. */
+  let apply =
+      (~statics, ~env, ~reverse=false, rule: t, exp: Exp.t)
+      : (option(Exp.t), option(Exp.t)) => {
+    let (l, r) = matches(~statics, ~env, ~reverse, rule, exp);
+    let determined = side =>
+      switch (side) {
+      | Some((w, mctx)) when !has_unassigned(mctx) => Some(w)
+      | Some(_)
+      | None => None
+      };
+    (determined(l), determined(r));
   };
 
-let get_coctx = (ctx: Ctx.t, ana: Typ.t, rule: t): CoCtx.t => {
-  let full_ctx = List.fold_left(~f=Ctx.extend, ~init=ctx, rule.bindings);
-  let c_exp = conclusion_exp(rule);
-  /* TODO[Matt]: using full statics here feels a little overblown
-     especially given we need to fake some settings to it, perhaps
-     discuss with Andrew */
-  let (statics, _) = Statics.mk(~ana, CoreSettings.on, full_ctx, c_exp);
-  let root_id = Exp.rep_id(c_exp);
-  let inner_coctx =
-    switch (Statics.Map.lookup_exp(root_id, statics)) {
-    | Some(exp) => Info.exp_co_ctx(exp)
-    | None => []
+  let is_active = (~statics, ~env, rule: t, exp: Exp.t): bool =>
+    switch (apply(~statics, ~env, rule, exp)) {
+    | (Some(_), _)
+    | (_, Some(_)) => true
+    | (None, None) => false
     };
-  CoCtx.mk(ctx, full_ctx, inner_coctx);
+};
+
+// Free variables
+
+/* Does the rule's core proposition (its assumptions as a `==>` chain
+ * onto its conclusion) mention any of `vs` free, modulo the rule's own
+ * binders? A free-variable walk, since it runs on every fact in scope at
+ * every binder. */
+let mentions_any = (rule: t, vs: list(Var.t)): bool => {
+  let core =
+    List.fold_right(
+      ~f=(a, acc) => Exp.fresh(BinOp(Bool(Implies), a, acc)),
+      rule.assumptions,
+      ~init=conclusion_exp(rule),
+    );
+  let binders =
+    List.filter_map(
+      ~f=
+        (entry: Ctx.entry) =>
+          switch (entry) {
+          | VarEntry({name, _}) => Some(name)
+          | ConstructorEntry(_)
+          | TVarEntry(_)
+          | LivelitEntry(_)
+          | TheoremEntry(_) => None
+          },
+      rule.bindings,
+    );
+  Exp.occurs_free_any(~bound=binders, vs, core);
 };
```

</details>

<details open>
<summary><code>src/language/proof/Axioms.re</code> · The builtin axioms: reflexivity, Kleene laws for the connectives, and closure lemmas.</summary>

<!-- changetour:hunk file="src/language/proof/Axioms.re" summary="The builtin axioms: reflexivity, Kleene laws for the connectives, and closure lemmas." baseBlob="ab7668e467be0a053d13181077745a2657771dc6" -->

```diff
@@ -1,20 +1,152 @@
+/* Built-in axioms available to every proof, applied through the ordinary
+ * axiom step with no dedicated checker logic.
+ *
+ * Soundness means consistency: no term is provably equal to two
+ * different values, so `true == false` is never provable. Proofs may do
+ * more than evaluation: an equation may be proved of a term that
+ * wouldn't evaluate to a value (one that errors or diverges), so whether
+ * a law agrees with evaluation of an undefined term (left-to-right
+ * short-circuiting `&&`, say) is not the test.
+ *
+ * Each axiom holds for every value of its variables' types. A variable
+ * matched to a term that errors is harmless for such a law: read the
+ * term as some fixed value, and nothing gives it another. The danger is
+ * a term that unfolds into an equation no value satisfies, like a
+ * recursive `p()` that steps to `!p()`, and a law that fails at some
+ * value of its type, like a division law at a zero divisor. What guards
+ * the second is the check on what a rule's variables are matched to
+ * (`ProofCheck.instantiation_conditions`: DomainConditions incurs the
+ * domain conditions of the partial operations in it). Nothing guards
+ * the first yet. To test an axiom, try to derive `true == false`, with
+ * a self-negating call like `p` above.
+ *
+ * Keep the name list in sync with `Statics.initial_theorems`. */
+
+let var = (x: string): Exp.t => Var(x) |> Exp.fresh;
+let tt: Exp.t = Atom(Bool(true)) |> Exp.fresh;
+let ff: Exp.t = Atom(Bool(false)) |> Exp.fresh;
+let band = (a: Exp.t, b: Exp.t): Exp.t =>
+  BinOp(Bool(And), a, b) |> Exp.fresh;
+let bor = (a: Exp.t, b: Exp.t): Exp.t => BinOp(Bool(Or), a, b) |> Exp.fresh;
+let (&&&) = band;
+let (|||) = bor;
+let (==>>) = (a: Exp.t, b: Exp.t): Exp.t =>
+  BinOp(Bool(Implies), a, b) |> Exp.fresh;
+let neg = (a: Exp.t): Exp.t => UnOp(Bool(Not), a) |> Exp.fresh;
+let eq = (a: Exp.t, b: Exp.t): Exp.t =>
+  BinOp(Poly(Equals), a, b) |> Exp.fresh;
+let forall = (x: string, body: Exp.t): Exp.t =>
+  Forall(Var(x) |> Pat.fresh, body) |> Exp.fresh;
+
+/* The innermost binder is last in `xs`. */
+let foralls = (xs: list(string), body: Exp.t): Exp.t =>
+  List.fold_right(~f=forall, xs, ~init=body);
+
+/* Closure-lemma builders. They use the operators user code parses to,
+ * so the lemmas match user goals and the conditions DomainConditions
+ * builds: `*`/`+`/`**`/`>`/`<`/`>=` parse to the Int class and `!=` to
+ * Poly(NotEquals). There are no SInt or Nat versions of the lemmas. */
+let mul = (a: Exp.t, b: Exp.t): Exp.t =>
+  BinOp(Int(Times), a, b) |> Exp.fresh;
+let add = (a: Exp.t, b: Exp.t): Exp.t =>
+  BinOp(Int(Plus), a, b) |> Exp.fresh;
+let pow = (a: Exp.t, b: Exp.t): Exp.t =>
+  BinOp(Int(Power), a, b) |> Exp.fresh;
+let neq0 = (a: Exp.t): Exp.t =>
+  DomainConditions.neq_zero(DomainConditions.int_zero(), a);
+let gt0 = (a: Exp.t): Exp.t =>
+  BinOp(Int(GreaterThan), a, DomainConditions.int_zero()) |> Exp.fresh;
+let lt0 = (a: Exp.t): Exp.t =>
+  BinOp(Int(LessThan), a, DomainConditions.int_zero()) |> Exp.fresh;
+let geq0 = DomainConditions.geq_zero_int;
+
+let a = var("a");
+let b = var("b");
+let c = var("c");
+
+let axioms: list((string, Exp.t)) = [
+  /* Reflexivity of equality. */
+  ("refl", forall("x", eq(eq(var("x"), var("x")), tt))),
+  /* Definition of implication. Kleene: ==> is *defined* as !a || b. */
+  ("impl_def", foralls(["a", "b"], eq(a ==>> b, neg(a) ||| b))),
+  /* Commutativity / associativity: Kleene ∧/∨ are symmetric. */
+  ("and_comm", foralls(["a", "b"], eq(a &&& b, b &&& a))),
+  ("or_comm", foralls(["a", "b"], eq(a ||| b, b ||| a))),
+  /* The custom infix ops inherit OCaml associativity (`&&&` is
+   * right-assoc, `|||` left-assoc), so the associativity laws use the
+   * prefix constructors to make the grouping explicit. */
+  (
+    "and_assoc",
+    foralls(
+      ["a", "b", "c"],
+      eq(band(band(a, b), c), band(a, band(b, c))),
+    ),
+  ),
+  (
+    "or_assoc",
+    foralls(["a", "b", "c"], eq(bor(bor(a, b), c), bor(a, bor(b, c)))),
+  ),
+  /* De Morgan: valid in strong Kleene (¬U = U on both sides). */
+  (
+    "demorgan_and",
+    foralls(["a", "b"], eq(neg(a &&& b), neg(a) ||| neg(b))),
+  ),
+  (
+    "demorgan_or",
+    foralls(["a", "b"], eq(neg(a ||| b), neg(a) &&& neg(b))),
+  ),
+  /* Units / annihilators. U ∧ T = U, U ∧ F = F, U ∨ T = T, U ∨ F = U. */
+  ("and_true", forall("a", eq(a &&& tt, a))),
+  ("and_false", forall("a", eq(a &&& ff, ff))),
+  ("or_true", forall("a", eq(a ||| tt, tt))),
+  ("or_false", forall("a", eq(a ||| ff, a))),
+  /* Double negation: ¬¬U = U. */
+  ("not_not", forall("a", eq(neg(neg(a)), a))),
+  /* Implication units. (U ==> T) = ¬U ∨ T = T; (T ==> a) = F ∨ a = a;
+   * (F ==> a) = T ∨ a = T (even for a = U). */
+  ("impl_true", forall("a", eq(a ==>> tt, tt))),
+  ("true_impl", forall("a", eq(tt ==>> a, a))),
+  ("false_impl", forall("a", eq(ff ==>> a, tt))),
+  /* --- Closure lemmas ---------------------------------------------------
+   *
+   * Conditional rewrite rules with boolean conclusions. A cited rule
+   * concluding `P` reads as `P == true` (`ProofRule.BoolReading`),
+   * so rewriting `P` to `true` incurs the antecedents as obligations,
+   * which are discharged like any other (applying `nonzero_mul` incurs
+   * `a != 0` and `b != 0`).
+   *
+   * Soundness: a guard proven true has defined operands, so the
+   * conclusion's arithmetic is defined and the (in)equality holds over
+   * exact bigint arithmetic (`*`/`+` are total; `**` errors only on a
+   * negative exponent, which `b >= 0` excludes; a > 0 and b >= 0 give
+   * a ** b >= 1 > 0). With a guard undefined or false the obligation
+   * can't be discharged, so the rule can't be applied.
+   *
+   * `b >= 0 ==> a ** b >= 0` is false for negative bases
+   * ((-2) ** 3 == -8), hence the positive-base `pow_pos`. */
+  (
+    "nonzero_mul",
+    foralls(["a", "b"], neq0(a) ==>> (neq0(b) ==>> neq0(mul(a, b)))),
+  ),
+  ("nonzero_of_pos", forall("a", gt0(a) ==>> neq0(a))),
+  ("nonzero_of_neg", forall("a", lt0(a) ==>> neq0(a))),
+  (
+    "pos_mul",
+    foralls(["a", "b"], gt0(a) ==>> (gt0(b) ==>> gt0(mul(a, b)))),
+  ),
+  (
+    "pos_add",
+    foralls(["a", "b"], gt0(a) ==>> (gt0(b) ==>> gt0(add(a, b)))),
+  ),
+  (
+    "pow_pos",
+    foralls(["a", "b"], gt0(a) ==>> (geq0(b) ==>> gt0(pow(a, b)))),
+  ),
+];
+
 let v: ProofCtx.t =
-  []
-  |> ProofCtx.add_exp(
-       "Reflexive(==)",
-       Forall(
-         Var("x") |> Pat.fresh,
-         BinOp(
-           Poly(Equals),
-           BinOp(
-             Poly(Equals),
-             Var("x") |> Exp.fresh,
-             Var("x") |> Exp.fresh,
-           )
-           |> Exp.fresh,
-           Atom(Bool(true)) |> Exp.fresh,
-         )
-         |> Exp.fresh,
-       )
-       |> Exp.fresh,
-     );
+  List.fold_left(
+    ~f=(ctx, (name, exp)) => ProofCtx.add_exp(name, exp, ctx),
+    ~init=[],
+    axioms,
+  );
```

</details>

<details open>
<summary><code>src/language/proof/ProofCtx.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCtx.re" baseBlob="d59293b90f1d9dff07d930cedd7d338e2519de2b" -->

```diff
@@ -6,6 +6,12 @@ type entry = {
   rule: ProofRule.t,
   exp: Exp.t,
   is_captured: bool,
+  /* Hidden by a nearer entry of the same name. Hypothesis names are fixed
+     and shadow, so a scope can hold several facts named `h` and only the
+     innermost is reachable by that name. A shadowed entry is kept so
+     the UI can show the fact, which is still in scope and still true,
+     while saying that its name does not reach it. */
+  is_shadowed: bool,
 };
 
 [@deriving (show({with_path: false}), sexp, yojson)]
```

</details>

<details open>
<summary><code>src/language/proof/ProofCtx.re</code> · `of_theorem_ctx`: the citable facts in a scope, with captured ones marked.</summary>

<!-- changetour:hunk file="src/language/proof/ProofCtx.re" summary="`of_theorem_ctx`: the citable facts in a scope, with captured ones marked." baseBlob="d59293b90f1d9dff07d930cedd7d338e2519de2b" -->

```diff
@@ -19,12 +25,86 @@ let add_exp = (name: string, exp: Exp.t, ctx: t) => {
       rule,
       exp,
       is_captured: false,
+      is_shadowed: false,
     },
     ...ctx,
   ];
 };
 
+/* The rules citable in a scope: every fact in the scope's theorem
+ * namespace (`Ctx.TheoremEntry`), innermost first, then the built-in
+ * axioms.
+ *
+ * A fact stated in terms of a name that an inner binder has since rebound
+ * is about the old binding, so it is marked `is_captured` and is not
+ * citable. The test is a free-occurrence check (`ProofRule.mentions_any`)
+ * against the variable names bound strictly inside the fact's own entry,
+ * or the fact is among `captured`. */
+let of_theorem_ctx = (~builtins, ~captured=[], ctx: Ctx.t): t => {
+  /* Entries are innermost-first, so walking them in that order and
+   * accumulating the variable names seen so far gives, at each fact, the
+   * set of variables rebound strictly inside it.
+   *
+   * The result has to stay innermost-first, with the built-in axioms last.
+   * Hypothesis names are fixed and shadow, and `lookup_rule` takes the
+   * first match by name, so this order decides what a shadowed name means
+   * to a `rewrite` step. */
+  let (_, rev_rules) =
+    List.fold_left(
+      ~f=
+        ((seen_vars, rules), entry) =>
+          switch (entry) {
+          | Ctx.VarEntry({name, _}) => ([name, ...seen_vars], rules)
+          | Ctx.TheoremEntry({name, id, prop: Some(prop)}) =>
+            let rule = ProofRule.exp_to_rule(prop);
+            let is_captured =
+              List.Assoc.mem(captured, id, ~equal=Id.equal)
+              || ProofRule.mentions_any(rule, seen_vars);
+            let entry = {
+              name,
+              rule,
+              exp: prop,
+              is_captured,
+              /* Filled in below, once the whole list is known. */
+              is_shadowed: false,
+            };
+            (seen_vars, [entry, ...rules]);
+          | Ctx.TheoremEntry({prop: None, _})
+          | Ctx.ConstructorEntry(_)
+          | Ctx.TVarEntry(_)
+          | Ctx.LivelitEntry(_) => (seen_vars, rules)
+          },
+      ~init=([], []),
+      ctx.entries,
+    );
+  let rules = List.rev(rev_rules) @ builtins;
+  /* Mark every entry a nearer one of the same name hides. The list is
+     innermost-first, so "nearer" is "earlier". */
+  let (_, marked) =
+    List.fold_left(
+      ~f=
+        ((seen, acc), entry) =>
+          (
+            [entry.name, ...seen],
+            [
+              {
+                ...entry,
+                is_shadowed: List.mem(seen, entry.name, ~equal=String.equal),
+              },
+              ...acc,
+            ],
+          ),
+      ~init=([], []),
+      rules,
+    );
+  List.rev(marked);
+};
+
+/* The nearest entry with this name, unless it is captured. A captured
+   entry still shadows the outer entries with its name. */
 let lookup_rule = (name: string, ctx: t): option(ProofRule.t) =>
-  ctx
-  |> List.find(~f=e => String.equal(e.name, name) && !e.is_captured)
-  |> Option.map(~f=e => e.rule);
+  switch (List.find(~f=e => String.equal(e.name, name), ctx)) {
+  | Some({is_captured: false, rule, _}) => Some(rule)
+  | Some({is_captured: true, _})
+  | None => None
+  };
```

</details>

<details open>
<summary><code>src/language/proof/MetaVar.re</code> · MetaVar.re: `$e`, `$v` and named `$x`.</summary>

<!-- changetour:hunk file="src/language/proof/MetaVar.re" summary="MetaVar.re: `$e`, `$v` and named `$x`." baseBlob="ab41366c11dddfd749f0501ee88d61158f86040a" -->

```diff
@@ -0,0 +1,112 @@
+/* Pattern metavariables.
+ *
+ * Hazel's stepper filters already have a metavariable convention: inside
+ * a `pause`/`eval`/`hide` filter pattern, `$e` stands for any
+ * expression and `$v` for any value (see FilterMatcher.matches_exp,
+ * which drives Equality's `use_expr_wildcards`, and Statics'
+ * `is_in_filter` case that keeps them from reading as free variables).
+ *
+ * A proof focus's selector (`from <selector> do ... end`) reuses that
+ * convention verbatim rather than inventing a second one, so a user who
+ * has written a filter already knows the syntax. Nothing new needs to parse: Token.var_regexp
+ * already admits a `$`-prefixed name, so `$e` arrives as `Var("$e")`.
+ *
+ * This module only classifies and collects, so that the statics (to
+ * suppress free-variable marks) and the proof checker (to locate a
+ * focus) can share it without depending on each other.
+ *
+ * Whether an expression is a *value* is not a syntactic question, so, as
+ * Equality does with `use_expr_wildcards`, it is an injected predicate
+ * rather than a dependency on the evaluator.
+ */
+
+open Util;
+
+[@deriving (show({with_path: false}), sexp, yojson)]
+type t =
+  /* `$e`: any expression. Non-linear — each occurrence matches
+   * independently, matching filter semantics (Equality returns `true`
+   * unconditionally for `$e`). */
+  | Any
+  /* `$v`: any value, per the injected predicate. Also non-linear. */
+  | Value
+  /* `$x`, `$acc`, ...: a *named* metavariable. Unlike `$e`/`$v` these
+   * are linear: every occurrence of the same name must match the same
+   * expression. Filters have no named metavariables; MatchExp handles
+   * them through its match_ctx. */
+  | Named(string);
+
+type env = {is_value: Exp.t => bool};
+
+let sigil = '$';
+let any_name = "$e";
+let value_name = "$v";
+
+/* A `$`-prefixed name. `$` alone is not a metavariable. */
+let is_meta_name = (name: string): bool =>
+  String.length(name) > 1 && Char.equal(name.[0], sigil);
+
+let of_name = (name: string): option(t) =>
+  if (!is_meta_name(name)) {
+    None;
+  } else if (String.equal(name, any_name)) {
+    Some(Any);
+  } else if (String.equal(name, value_name)) {
+    Some(Value);
+  } else {
+    Some(Named(name));
+  };
+
+/* Recognize a metavariable *node*. `Var` is the surface form; the
+ * `Constructor` case mirrors Equality's wildcard cases, which see
+ * metavariables in that shape on some post-elaboration filter paths. */
+let of_exp = (e: Exp.t): option(t) =>
+  switch (e |> Exp.term_of) {
+  | Var(name)
+  | Constructor(name, _) => of_name(name)
+  | _ => None
+  };
+
+/* Every metavariable occurring in a pattern, first-occurrence order. */
+let collect = (e: Exp.t): list(t) => {
+  let acc = ref([]);
+  let _ =
+    Exp.map_term(
+      ~f_exp=
+        (cont, e) => {
+          switch (of_exp(e)) {
+          | Some(m) when !List.mem(acc^, m, ~equal=Poly.equal) =>
+            acc := acc^ @ [m]
+          | _ => ()
+          };
+          cont(e);
+        },
+      e,
+    );
+  acc^;
+};
+
+/* The names of the linear (named) metavariables in a pattern. */
+let named_names = (e: Exp.t): list(string) =>
+  e
+  |> collect
+  |> List.filter_map(
+       ~f=
+         fun
+         | Named(name) => Some(name)
+         | Any
+         | Value => None,
+     );
+
+/* The checker uses this to keep ground targets on the exact-match path
+ * (see Occurrence.nth_target). */
+let has_meta = (e: Exp.t): bool => !List.is_empty(collect(e));
+
+/* Does a metavariable match `exp`? Only meaningful for the non-linear
+ * kinds; `Named` is resolved by the caller's match context. */
+let matches = (~env: env, m: t, exp: Exp.t): bool =>
+  switch (m) {
+  | Any => true
+  | Value => env.is_value(exp)
+  | Named(_) => true
+  };
```

</details>

<details open>
<summary><code>src/language/proof/MatchExp.re</code></summary>

<!-- changetour:hunk file="src/language/proof/MatchExp.re" baseBlob="6df2f6917793985127986dfa1c230280ab7bae4a" -->

```diff
@@ -23,6 +23,9 @@ let rec are_alpha_equiv = (alphas: alphas, x: string, y: string): bool =>
 let is_in_alphas_l = (alphas: alphas, x: string): bool =>
   List.exists(~f=((x1, _)) => String.equal(x, x1), alphas);
 
+let is_in_alphas_r = (alphas: alphas, y: string): bool =>
+  List.exists(~f=((_, y1)) => y == y1, alphas);
+
 /* Match exp against another pattern exp_r.
 
      - alphas: list of alpha equivalences, e.g. [("x", "y")] means x in exp_r
```

</details>

<details open>
<summary><code>src/language/proof/MatchExp.re</code> · `match_exp` takes the proof statics, metavariables and definitions.</summary>

<!-- changetour:hunk file="src/language/proof/MatchExp.re" summary="`match_exp` takes the proof statics, metavariables and definitions." baseBlob="6df2f6917793985127986dfa1c230280ab7bae4a" -->

```diff
@@ -31,18 +34,23 @@ let is_in_alphas_l = (alphas: alphas, x: string): bool =>
        None if not matched but can be matched.
      - exp_r: the pattern expression to match against.
      - exp: the expression to match.
+     - defs: the definitions a free name on either side may be unfolded to,
+       where the other side has structure the name hides. Names are
+       compared as written first.
    */
 
 let rec match_exp =
         (
-          ~info_map: Statics.Map.t,
+          ~statics: ProofStatics.t,
+          ~meta: option(MetaVar.env)=None,
+          ~defs: Environment.t(Exp.t)=Environment.empty,
           alphas: alphas,
           ctx: match_ctx,
           exp_r: Exp.t,
           exp: Exp.t,
         )
         : option(match_ctx) => {
-  let match_exp = match_exp(~info_map);
+  let match_exp = match_exp(~statics, ~meta, ~defs);
   switch (exp_r |> Exp.term_of, exp |> Exp.term_of) {
   /* Parens */
   | (Parens(e1), _)
```

</details>

<details open>
<summary><code>src/language/proof/MatchExp.re</code> · Metavariables in `match_exp`.</summary>

<!-- changetour:hunk file="src/language/proof/MatchExp.re" summary="Metavariables in `match_exp`." baseBlob="6df2f6917793985127986dfa1c230280ab7bae4a" -->

```diff
@@ -52,16 +60,35 @@ let rec match_exp =
   // TODO: Better cast logic
   | (Asc(e1, _), _) => match_exp(alphas, ctx, e1, exp)
   | (_, Asc(e2, _)) => match_exp(alphas, ctx, exp_r, e2)
+  /* Pattern metavariables $e and $v, only when the caller supplies
+   * `meta`. They are non-linear: they match without recording anything,
+   * as the stepper's filter patterns do (Equality's `use_expr_wildcards`).
+   * Named metavariables ($x) are seeded into `ctx` by the caller and go
+   * through the ordinary match_ctx case below, which makes them linear. */
+  | (Var(x), _)
+      when
+        switch (meta, MetaVar.of_name(x)) {
+        | (Some(_), Some(Any | Value)) => true
+        | _ => false
+        } =>
+    MetaVar.matches(
+      ~env=Option.value_exn(meta),
+      Option.value_exn(MetaVar.of_name(x)),
+      exp,
+    )
+      ? Some(ctx) : None
   /* Variables */
   | (Var(x), _) when match_ctx_has(ctx, x) && !is_in_alphas_l(alphas, x) =>
     let (typ, assigned_exp) =
       List.Assoc.find_exn(ctx, x, ~equal=String.equal);
-    let exp_typ = Statics.Map.ty_of(Exp.rep_id(exp), info_map);
+    let exp_typ = statics.typ(Exp.rep_id(exp));
+    /* The binder's type is as the rule writes it, and an alias in it can't
+     * be resolved here, so only a type without one is compared. */
     switch (exp_typ) {
     | Some(exp_typ)
-        when {
-          !Typ.is_consistent(Ctx.empty, exp_typ, typ);
-        } =>
+        when
+          Typ.free_vars(typ) == []
+          && !Typ.is_consistent(Ctx.empty, exp_typ, typ) =>
       None
     | _ =>
       switch (assigned_exp) {
```

</details>

<details open>
<summary><code>src/language/proof/MatchExp.re</code> · A name on either side may be unfolded to its definition.</summary>

<!-- changetour:hunk file="src/language/proof/MatchExp.re" summary="A name on either side may be unfolded to its definition." baseBlob="6df2f6917793985127986dfa1c230280ab7bae4a" -->

```diff
@@ -75,13 +102,24 @@ let rec match_exp =
           ),
         )
       | Some(e) =>
-        print_endline("ASSIGNED");
-        print_endline("assigned exp: " ++ Exp.show(e));
-        Equality.ignoring_ascriptions.exp(e, exp) ? Some(ctx) : None;
+        /* Bound by an earlier occurrence or by an explicit `with`
+         * instantiation; this occurrence must agree. */
+        Equality.ignoring_ascriptions.exp(e, exp) ? Some(ctx) : None
       }
     };
   | (Var(x), Var(y)) when are_alpha_equiv(alphas, x, y) => Some(ctx)
+  | (Var(x), _) when !is_in_alphas_l(alphas, x) =>
+    switch (Definitions.unfold(defs, x)) {
+    | Some(value) => match_exp(alphas, ctx, value, exp)
+    | None => None
+    }
   | (Var(_), _) => None
+  | (_, Var(y))
+      when !is_in_alphas_r(alphas, y) && Definitions.is_definition(defs, y) =>
+    switch (Definitions.unfold(defs, y)) {
+    | Some(value) => match_exp(alphas, ctx, exp_r, value)
+    | None => None
+    }
   /* Forms with binders */
   /* Forms without binders */
   | (Invalid(x), Invalid(y)) when String.equal(x, y) => Some(ctx)
```

</details>

<details open>
<summary><code>src/language/proof/MatchExp.re</code> · Literals compare with `Equality.atom`.</summary>

<!-- changetour:hunk file="src/language/proof/MatchExp.re" summary="Literals compare with `Equality.atom`." baseBlob="6df2f6917793985127986dfa1c230280ab7bae4a" -->

```diff
@@ -105,20 +143,8 @@ let rec match_exp =
   | (Deferral(_), _) => None
   | (Undefined, Undefined) => Some(ctx)
   | (Undefined, _) => None
-  | (Atom(Bool(b1)), Atom(Bool(b2))) when Bool.equal(b1, b2) => Some(ctx)
-  | (Atom(Bool(_)), _) => None
-  | (Atom(Int(i1)), Atom(Int(i2))) when i1 == i2 => Some(ctx)
-  | (Atom(Int(_)), _) => None
-  | (Atom(Float(f1)), Atom(Float(f2))) when Float.equal(f1, f2) =>
-    Some(ctx)
-  | (Atom(Float(_)), _) => None
-  | (Atom(String(s1)), Atom(String(s2))) when String.equal(s1, s2) =>
-    Some(ctx)
-  | (Atom(String(_)), _) => None
-  | (Atom(SInt(i1)), Atom(SInt(i2))) when i1 == i2 => Some(ctx)
-  | (Atom(SInt(_)), _) => None
-  | (Atom(Nat(i1)), Atom(Nat(i2))) when i1 == i2 => Some(ctx)
-  | (Atom(Nat(_)), _) => None
+  | (Atom(a1), Atom(a2)) when Equality.atom(a1, a2) => Some(ctx)
+  | (Atom(_), _) => None
   | (ListLit(xs), ListLit(ys)) when List.length(xs) == List.length(ys) =>
     ListUtil.fold_left_opt(
       (ctx, (x, y)) => match_exp(alphas, ctx, x, y),
```

</details>

<details open>
<summary><code>src/language/proof/MatchExp.re</code> · Literal patterns compare with `Equality.atom` too.</summary>

<!-- changetour:hunk file="src/language/proof/MatchExp.re" summary="Literal patterns compare with `Equality.atom` too." baseBlob="6df2f6917793985127986dfa1c230280ab7bae4a" -->

```diff
@@ -295,20 +321,8 @@ and match_pat = (pat_r: Pat.t, pat: Pat.t): option(alphas) =>
   | (Wild, _) => None
   | (Var(x), Var(y)) => Some([(x, y)])
   | (Var(_), _) => None
-  | (Atom(Int(i1)), Atom(Int(i2))) when i1 == i2 => Some([])
-  | (Atom(Int(_)), _) => None
-  | (Atom(Float(f1)), Atom(Float(f2))) when Float.equal(f1, f2) =>
-    Some([])
-  | (Atom(Float(_)), _) => None
-  | (Atom(Bool(b1)), Atom(Bool(b2))) when Bool.equal(b1, b2) => Some([])
-  | (Atom(Bool(_)), _) => None
-  | (Atom(String(s1)), Atom(String(s2))) when String.equal(s1, s2) =>
-    Some([])
-  | (Atom(String(_)), _) => None
-  | (Atom(SInt(i1)), Atom(SInt(i2))) when i1 == i2 => Some([])
-  | (Atom(SInt(_)), _) => None
-  | (Atom(Nat(i1)), Atom(Nat(i2))) when i1 == i2 => Some([])
-  | (Atom(Nat(_)), _) => None
+  | (Atom(a1), Atom(a2)) when Equality.atom(a1, a2) => Some([])
+  | (Atom(_), _) => None
   | (ListLit(xs), ListLit(ys)) when List.length(xs) == List.length(ys) =>
     ListUtil.fold_left_opt(
       (alphas, (x, y)) =>
```

</details>

<details open>
<summary><code>src/language/proof/MatchExp.re</code> · Pattern matching for selectors, matching modulo definitions, and finding reflexivities.</summary>

<!-- changetour:hunk file="src/language/proof/MatchExp.re" summary="Pattern matching for selectors, matching modulo definitions, and finding reflexivities." baseBlob="6df2f6917793985127986dfa1c230280ab7bae4a" -->

```diff
@@ -386,17 +400,100 @@ let substitute_exp = (sub: match_ctx, exp: Exp.t): Exp.t =>
     exp,
   );
 
-/* TODO[Matt]: we can probably make this faster by avoiding substituting
-   if we know it doesn't match */
+/* ---- Pattern matching for focus selectors ---------------------------
+ *
+ * A "pattern" here is just an Exp that may contain metavariables (see
+ * MetaVar). A pattern with no metavariables is a ground pattern and
+ * matches only expressions it is structurally equal to.
+ *
+ * Named metavariables ($x) get their linearity from `match_ctx`: we
+ * seed one unassigned entry per distinct name, and the existing
+ * `Var(x) when match_ctx_has(ctx, x)` case both records the first
+ * occurrence and requires later occurrences to agree with it.
+ */
+
+/* The value notion is the stepper's, injected rather than reimplemented
+ * — the same predicate FilterMatcher hands to Equality. */
+let meta_env = (~env: Environment.t(Exp.t)): MetaVar.env =>
+  MetaVar.{
+    is_value: exp => ValueChecker.check_value(env, exp) != ValueChecker.Expr,
+  };
+
+/* One unassigned match_ctx entry per distinct named metavariable. */
+let meta_ctx = (pat: Exp.t): match_ctx =>
+  pat
+  |> MetaVar.named_names
+  |> List.map(~f=name => (name, (Unknown(Internal) |> Typ.temp, None)));
+
+/* Match `pat` against `exp`, returning the metavariable assignments.
+ * `env` is used only to decide `$v`. */
+let match_pattern =
+    (
+      ~statics: ProofStatics.t=ProofStatics.empty,
+      ~env: Environment.t(Exp.t)=Environment.empty,
+      ~defs: Environment.t(Exp.t)=Environment.empty,
+      ~alphas: alphas=[],
+      pat: Exp.t,
+      exp: Exp.t,
+    )
+    : option(match_ctx) =>
+  match_exp(
+    ~statics,
+    ~meta=Some(meta_env(~env)),
+    ~defs,
+    alphas,
+    meta_ctx(pat),
+    pat,
+    exp,
+  );
+
+let matches_pattern =
+    (
+      ~statics=ProofStatics.empty,
+      ~env=Environment.empty,
+      ~defs=Environment.empty,
+      pat: Exp.t,
+      exp: Exp.t,
+    )
+    : bool =>
+  match_pattern(~statics, ~env, ~defs, pat, exp) |> Option.is_some;
+
 let match_exp =
     (
-      ~info_map,
+      ~statics,
       ~alphas=[],
-      ~exp_env: Environment.t(Exp.t),
+      ~defs: Environment.t(Exp.t),
       ~exp_r_ctx: match_ctx,
       exp_r: Exp.t,
       exp: Exp.t,
-    ) => {
-  let exp = Substitution.in_exp(exp_env, exp);
-  match_exp(~info_map, alphas, exp_r_ctx, exp_r, exp);
+    ) =>
+  match_exp(~statics, ~defs, alphas, exp_r_ctx, exp_r, exp);
+
+/* Whether `a` and `b` are the same term once the definitions in `defs`
+ * they name are unfolded. */
+let equal_modulo = (~defs: Environment.t(Exp.t), a: Exp.t, b: Exp.t): bool =>
+  match_exp(~statics=ProofStatics.empty, ~defs, ~exp_r_ctx=[], a, b)
+  |> Option.is_some;
+
+/* The equations `a == b` in `e` whose sides match, which reflexivity
+ * closes. */
+let find_refls = (~statics, ~defs, e) => {
+  let refls = ref([]);
+  let _ =
+    Exp.map_term(
+      ~f_exp=
+        (cont, exp) => {
+          switch (exp |> Exp.term_of) {
+          | BinOp(Poly(Equals), e1, e2)
+              when
+                match_exp(~statics, ~defs, ~exp_r_ctx=[], e1, e2)
+                |> Option.is_some =>
+            refls := [exp, ...refls^];
+            cont(exp);
+          | _ => cont(exp)
+          }
+        },
+      e,
+    );
+  refls^;
 };
```

</details>

<details open>
<summary><code>src/language/proof/ProofSyntax.re</code> · Readers shared by the checker and its analyses.</summary>

<!-- changetour:hunk file="src/language/proof/ProofSyntax.re" summary="Readers shared by the checker and its analyses." baseBlob="a96b809b5a3c6772698a1dc7c9865a17e73c04b1" -->

```diff
@@ -1,4 +1,49 @@
-/* Small readers and conversions of the syntax proofs are written in. */
+/* Small readers and conversions of the syntax proofs are written in,
+ * shared by the checker and its definedness analyses. */
+
+// Reading through wrappers
+
+/* Looks through the wrappers that change neither what an expression
+ * denotes nor what it names: the editor's parens and projectors,
+ * ascriptions and closures. */
+let rec unwrap = (e: Exp.t): Exp.t =>
+  switch (e |> Exp.term_of) {
+  | Parens(inner)
+  | Projector(_, inner)
+  | Asc(inner, _)
+  | Closure(_, inner) => unwrap(inner)
+  | _ => e
+  };
+
+/* The name a bare variable spells: a cited rule or fact, a `with <var>`
+ * binder, a variable to generalize. */
+let exp_to_name = (e: Exp.t): option(Var.t) =>
+  switch (unwrap(e) |> Exp.term_of) {
+  | Var(name) => Some(name)
+  | _ => None
+  };
+
+/* The variable a simple binder pattern binds. A destructuring pattern
+ * binds no single name. */
+let rec pat_to_name = (p: Pat.t): option(Var.t) =>
+  switch (p |> Pat.term_of) {
+  | Var(x) => Some(x)
+  | Parens(p1)
+  | Asc(p1, _) => pat_to_name(p1)
+  | _ => None
+  };
+
+let add_wrapping_function = (~typ=?, pat: Pat.t): Exp.t => {
+  Fun(pat, EmptyHole |> Exp.fresh, typ, None) |> Exp.fresh;
+};
+
+let rec remove_wrapping_function = (exp: Exp.t): Pat.t => {
+  switch (exp |> Exp.term_of) {
+  | Fun(p, _, _, _) => p
+  | Asc(e, _) => remove_wrapping_function(e) // see https://github.com/hazelgrove/hazel/issues/1586
+  | _ => MultiHole([Exp(exp)]) |> Pat.fresh
+  };
+};
 
 // Erasing theorems
 
```

</details>

`from` finds its target with `Occurrence`. A selector without metavariables is compared by equality. If the goal as written has too few matches, it is searched again with definitions unfolded where they hide structure the selector needs.

<details open>
<summary><code>src/language/proof/Occurrence.re</code></summary>

<!-- changetour:hunk file="src/language/proof/Occurrence.re" baseBlob="3362bcbcc451a9e782420d299d3088bee32c9233" -->

```diff
@@ -1,10 +1,11 @@
 open Util;
 
-/* Locating an occurrence of a subterm.
+/* Locating the subterm a proof focus selects.
  *
- * The nth occurrence of `<exp>` in a term is its nth subterm that equals
+ * `from <nth> <exp> do` selects the nth subterm of the goal that equals
  * `<exp>`, counting left to right in the source and not descending into a
- * counted match. `index` and `nth` count from 0. */
+ * counted match. The stepper counts with `index`, which is 0-based; the checker
+ * reads the occurrence back with `nth_env_target`. */
 
 /* Immediate expression children, in `map_term` order, including those
  * inside patterns. */
```

</details>

<details open>
<summary><code>src/language/proof/Occurrence.re</code> · Locating a selector's target, with and without unfolding definitions.</summary>

<!-- changetour:hunk file="src/language/proof/Occurrence.re" summary="Locating a selector's target, with and without unfolding definitions." baseBlob="3362bcbcc451a9e782420d299d3088bee32c9233" -->

```diff
@@ -126,3 +127,182 @@ let nth_matching = (matches: Exp.t => bool, n: int, e: Exp.t): option(Exp.t) =>
 /* The (n+1)th occurrence of `e1` in `e2`. */
 let nth = (e1: Exp.t, n: int, e2: Exp.t): option(Exp.t) =>
   nth_matching(exp => Equality.ignoring_ascriptions.exp(exp, e1), n, e2);
+
+/* The (n+1)th subterm of `e2` that matches `pat`, an expression that may
+ * contain `$e`/`$v`/`$x` metavariables (see MetaVar). A metavariable-free
+ * pattern matches exactly the terms it is structurally equal to, so
+ * indexing among matches generalizes indexing among occurrences. */
+let nth_pattern =
+    (
+      ~statics: ProofStatics.t=ProofStatics.empty,
+      ~env: Environment.t(Exp.t)=Environment.empty,
+      pat: Exp.t,
+      n: int,
+      e2: Exp.t,
+    )
+    : option(Exp.t) =>
+  nth_matching(MatchExp.matches_pattern(~statics, ~env, pat), n, e2);
+
+/* The subterm a selector names. Pattern matching
+ * (MatchExp) and the equality `nth` uses (Equality) are different
+ * relations, so only a target that uses the pattern language goes
+ * through the matcher; a ground target is compared with Equality. */
+let nth_target =
+    (
+      ~statics: ProofStatics.t=ProofStatics.empty,
+      ~env: Environment.t(Exp.t)=Environment.empty,
+      selector: Exp.t,
+      n: int,
+      e2: Exp.t,
+    )
+    : option(Exp.t) =>
+  MetaVar.has_meta(selector)
+    ? nth_pattern(~statics, ~env, selector, n, e2) : nth(selector, n, e2);
+
+/* `nth_target` modulo the definitions in `env`. The goal is searched as
+ * written first. Only if it has too few occurrences there is it searched
+ * again, unfolding a name where it hides structure the selector has
+ * (`MatchExp`'s `~defs`).
+ *
+ * Equality compares up to parens/projectors, ascriptions,
+ * alpha-renaming (expression and type), function names, filters and
+ * hole provenance, but not up to elaboration-supplied type information.
+ * Two same-named constructors at different types are different terms,
+ * and a step must not retarget across them. So both sides must be
+ * elaborated: an unelaborated `Constructor(c, None)` never equals its
+ * elaborated `Constructor(c, Some(Some(ty)))`, and the mismatch reads as
+ * "target not found". This is why the theorem context records
+ * elaborated statements (`Statics`' Theorem arm):
+ * `ProofCtx.of_theorem_ctx` splices a cited rule's right-hand side into
+ * elaborated goals. */
+let nth_env_target =
+    (
+      ~statics: ProofStatics.t,
+      ~env: Environment.t(Exp.t),
+      selector: Exp.t,
+      n: int,
+      e2: Exp.t,
+    )
+    : option(Exp.t) =>
+  switch (nth_target(~statics, ~env, selector, n, e2)) {
+  | Some(_) as found => found
+  | None =>
+    nth_matching(
+      MatchExp.matches_pattern(~statics, ~env, ~defs=env, selector),
+      n,
+      e2,
+    )
+  };
+
+/* `exp` with the node whose id is `id` replaced by `new_exp`, ids and
+ * all, so `new_exp` can be found again in the result. The caller ensures
+ * none of its ids occur elsewhere in `exp`. */
+let replace_by_id = (id: Id.t, exp: Exp.t, new_exp: Exp.t) =>
+  Exp.map_term(
+    ~f_exp=
+      (cont, exp) => Id.equal(Exp.rep_id(exp), id) ? new_exp : cont(exp),
+    exp,
+  );
+
+/* `selector` with as many of its subterms replaced by `$e` as keep
+ * `nth_env_target` resolving it to the node with id `node` in `goal`, at
+ * an index no greater than `index`, and the index it resolves at. Only a
+ * replacement that passes this check is kept, so a `selector` that misses
+ * the node comes back unchanged. Subterms are tried outermost first, then
+ * left to right, so a whole argument becomes one `$e` before its parts are
+ * tried. */
+let generalize =
+    (
+      ~statics: ProofStatics.t,
+      ~env: Environment.t(Exp.t),
+      ~index: int,
+      selector: Exp.t,
+      node: Id.t,
+      goal: Exp.t,
+    )
+    : (Exp.t, int) => {
+  let index_of = candidate =>
+    List.init(index + 1, ~f=n => n)
+    |> List.find(~f=n =>
+         Option.equal(
+           Id.equal,
+           Option.map(
+             ~f=Exp.rep_id,
+             nth_env_target(~statics, ~env, candidate, n, goal),
+           ),
+           Some(node),
+         )
+       );
+  List.fold_left(
+    ~f=
+      ((current, _) as best, sub) =>
+        switch (Exp.find_by_id(Exp.rep_id(sub), current)) {
+        /* Inside a subterm already replaced. */
+        | None => best
+        /* The `_` of `f(_, x)` is what makes it a partial application:
+         * written as `$e(…)` it reads back as a call. */
+        | Some({term: Deferral(_), _}) => best
+        | Some(_) =>
+          let candidate =
+            replace_by_id(
+              Exp.rep_id(sub),
+              current,
+              Exp.fresh(Var(MetaVar.any_name)),
+            );
+          switch (index_of(candidate)) {
+          | Some(n) => (candidate, n)
+          | None => best
+          };
+        },
+    ~init=(selector, index),
+    in_source_order(~stop=_ => false, selector),
+  );
+};
+
+/* The node of `onto` at the position the node with id `id` has in
+ * `from`, for two copies of one term with different ids. */
+let rec at_same_position =
+        (~from: Exp.t, ~onto: Exp.t, id: Id.t): option(Exp.t) =>
+  if (Id.equal(Exp.rep_id(from), id)) {
+    Some(onto);
+  } else {
+    let (from_kids, onto_kids) = (children(from), children(onto));
+    List.length(from_kids) == List.length(onto_kids)
+      ? List.zip_exn(from_kids, onto_kids)
+        |> List.find_map(~f=((f, o)) =>
+             at_same_position(~from=f, ~onto=o, id)
+           )
+      : None;
+  };
+
+/* The patterns binding variables around the node with id `id` in `e`,
+ * outermost first: the parameters of the
+ * `fun`s, `fix`es and `forall`s it is inside, the patterns of the
+ * `let`s whose body it is in, and of the case arms it is in. Empty if
+ * `id` isn't in `e`. */
+let binders = (id: Id.t, e: Exp.t): list(Pat.t) => {
+  let rec go = (outer, e: Exp.t) =>
+    if (Id.equal(Exp.rep_id(e), id)) {
+      Some(List.rev(outer));
+    } else {
+      let under = p => go([p, ...outer]);
+      switch (Exp.term_of(e)) {
+      | Fun(p, _, _, _)
+      | FixF(p, _, _) => List.find_map(~f=under(p), children(e))
+      | Forall(p, _) => List.find_map(~f=under(p), children(e))
+      | Let(p, def, body) =>
+        switch (go(outer, def)) {
+        | Some(_) as found => found
+        | None => under(p, body)
+        }
+      | Match(scrut, rules) =>
+        switch (go(outer, scrut)) {
+        | Some(_) as found => found
+        | None =>
+          List.find_map(~f=((p, branch)) => under(p, branch), rules)
+        }
+      | _ => List.find_map(~f=go(outer), children(e))
+      };
+    };
+  go([], e) |> Option.value(~default=[]);
+};
```

</details>

A step can be correct only under conditions: the antecedents of the rule it cites, or the domain conditions of what it puts into the goal, such as a nonzero divisor. These are `Obligation`s, recorded on the step, and discharged by evaluation or by a fact in scope. `DomainConditions` is a conservative syntactic scan for those domain conditions. `Definitions` keeps goals written in terms of the program's names, and unfolds a name only where a step needs its body.

<details open>
<summary><code>src/language/proof/Obligation.re</code> · Obligation.re: a side condition and how it was discharged.</summary>

<!-- changetour:hunk file="src/language/proof/Obligation.re" summary="Obligation.re: a side condition and how it was discharged." baseBlob="d1f6da9dd2e333d920c403eaa3a9c2c9dc2f3267" -->

```diff
@@ -0,0 +1,69 @@
+open Util;
+
+/* The sequent-shaped proof obligations incurred by proof steps.
+ *
+ * An obligation is a sequent: a local context (the bindings visible at the
+ * obligation site — obligations raised under a `forall` mention its
+ * binders) plus a boolean goal. Obligations are *computed* by
+ * the checker on every pass and recorded in the ProofMap entry of the step
+ * that incurred them; they are never stored in program text.
+ *
+ * `discharge` records what discharged the obligation, if anything. */
+
+[@deriving (show({with_path: false}), sexp, yojson)]
+type discharge =
+  /* Discharged by syntactic lookup of an in-scope fact (a hypothesis),
+   * identified by the fact's id. */
+  | Remote(Id.t)
+  /* The goal was closed and evaluated to `true`. */
+  | Evaluated
+  | Pending;
+
+/* Why a step incurs the obligation. */
+[@deriving (show({with_path: false}), sexp, yojson)]
+type kind =
+  /* A term the step introduces is defined: a divisor is nonzero, a
+   * list is nonempty (DomainConditions). */
+  | Definedness
+  /* A cited rule's assumption, `A` of `A ==> …`, as the match
+   * instantiated it. */
+  | Premise;
+
+[@deriving (show({with_path: false}), sexp, yojson)]
+type t = {
+  /* The proof step that incurred the obligation. */
+  origin: Id.t,
+  kind,
+  /* The bindings visible at the obligation site. */
+  bindings: list(Ctx.entry),
+  /* As written: it names the program's definitions. */
+  goal: Exp.t,
+  discharge,
+};
+
+/* For a `Remote` discharge, the covering fact's name and statement,
+ * found by id among the obligation's own bindings (`Ctx.TheoremEntry`s).
+ * `None` for any other discharge, or if the id is not among the
+ * bindings. */
+let remote_fact = (ob: t): option((Var.t, Exp.t)) =>
+  switch (ob.discharge) {
+  | Remote(fact_id) =>
+    ob.bindings
+    |> List.find_map(~f=(e: Ctx.entry) =>
+         switch (e) {
+         | TheoremEntry({id, name, prop: Some(fact)})
+             when Id.compare(id, fact_id) == 0 =>
+           Some((name, fact))
+         | _ => None
+         }
+       )
+  | Evaluated
+  | Pending => None
+  };
+
+let is_pending = (ob: t): bool =>
+  switch (ob.discharge) {
+  | Pending => true
+  | Remote(_)
+  | Evaluated => false
+  };
```

</details>

<details open>
<summary><code>src/language/proof/DomainConditions.re</code> · DomainConditions.re: the conservative scan for partial operations.</summary>

<!-- changetour:hunk file="src/language/proof/DomainConditions.re" summary="DomainConditions.re: the conservative scan for partial operations." baseBlob="3345989c1d12baf6d2255dca7c1f49198ebccf03" -->

```diff
@@ -0,0 +1,156 @@
+open Util;
+
+/* The conservative domain scan.
+ *
+ * `scan` collects the boolean domain conditions of every
+ * partial-primitive application syntactically present in an expression:
+ * the conditions under which no subterm evaluates to a domain error.
+ * The gates in ProofCheck incur one obligation per condition.
+ *
+ * The scan is path-insensitive: in `if b == 0 then 0 else a / b` the
+ * guarded division still emits `b != 0`. A weakest-precondition pass
+ * would avoid that; conservative is always sound.
+ *
+ * Coverage:
+ *   - `a / b` (Int / SInt / Nat) → `b != 0`. Float division is total
+ *     under IEEE: `1.0 /. 0.0` is `infinity`, so it emits nothing.
+ *   - `int_mod` / `sint_mod` / `nat_mod` / `float_mod` → `b != 0`
+ *     (float mod errors on 0.0, unlike float division).
+ *   - `a ** e` (Int / SInt) → `e >= 0` (they error on NegativeExponent;
+ *     Nat power is total). Skipped when the exponent is a non-negative
+ *     literal.
+ *   - `int_of_float` / `sint_of_float` / `nat_of_float` →
+ *     `is_finite(arg)` (they error on nan and inf).
+ *
+ * The scan doesn't descend into `Fun` bodies: a lambda's body doesn't
+ * run until applied, and its conditions are phrased in the lambda's own
+ * bound variables, which mean nothing to the caller.
+ *
+ * Not covered:
+ *   - the `int_of_string` family: the language has no boolean predicate
+ *     for parseability.
+ *   - `string_sub` / `string_search` index bounds.
+ *   - `nat_of_float` negativity (`arg >= 0.0`) and `Int → SInt/Nat`
+ *     conversion errors (IntegerTooBig / NegativeNat): only finiteness
+ *     is emitted.
+ *   - mod/conversion builtins applied to a computed (non-literal)
+ *     tuple: the denominator can't be named.
+ *
+ * Identical conditions are deduplicated (Exp.fast_equal). */
+
+/* Deduplicate by Exp.fast_equal, preserving order. */
+let dedup = (conditions: list(Exp.t)): list(Exp.t) =>
+  List.fold_left(
+    ~f=
+      (acc, c) => List.exists(~f=Exp.fast_equal(c), acc) ? acc : acc @ [c],
+    ~init=[],
+    conditions,
+  );
+
+// Building conditions
+
+/* Conditions use the operators user code parses to, so that a condition
+ * `Exp.fast_equal`s the same guard written by hand: `!=` is polymorphic
+ * inequality, and `>=` is the operand class's comparison. The closure
+ * lemmas in Axioms are stated with these builders so that they conclude
+ * exactly these conditions. */
+let int_zero = (): Exp.t => Exp.fresh(Atom(Int(Bigint.zero)));
+let nat_zero = (): Exp.t => Exp.fresh(Atom(Nat(Bigint.zero)));
+let sint_zero = (): Exp.t => Exp.fresh(Atom(SInt(0)));
+
+/* `b != 0`, at the class of `zero`. */
+let neq_zero = (zero: Exp.t, b: Exp.t): Exp.t =>
+  Exp.fresh(BinOp(Poly(NotEquals), b, zero));
+
+let geq_zero_int = (e: Exp.t): Exp.t =>
+  Exp.fresh(BinOp(Int(GreaterThanOrEqual), e, int_zero()));
+
+/* Conditions of one builtin application, if it is a partial builtin
+ * the scan covers. */
+let builtin_conditions = (name: string, arg: Exp.t): list(Exp.t) => {
+  /* The second component of a syntactically visible pair argument (mod
+   * and the other two-argument builtins take a 2-tuple). */
+  let pair_snd = (arg: Exp.t): option(Exp.t) =>
+    switch (ProofSyntax.unwrap(arg) |> Exp.term_of) {
+    | Tuple([_, b]) => Some(b)
+    | _ => None
+    };
+  /* `is_finite(arg)`, with a Var head so that it matches a user-written
+   * `is_finite(x)` fact, and env-substitutes to the builtin for closed
+   * evaluation. */
+  let is_finite = (arg: Exp.t): Exp.t =>
+    Exp.fresh(Ap(Operators.Forward, Exp.fresh(Var("is_finite")), arg));
+  switch (name) {
+  | "int_mod" =>
+    pair_snd(arg) |> Option.map(~f=neq_zero(int_zero())) |> Option.to_list
+  | "sint_mod" =>
+    pair_snd(arg) |> Option.map(~f=neq_zero(sint_zero())) |> Option.to_list
+  | "nat_mod" =>
+    pair_snd(arg) |> Option.map(~f=neq_zero(nat_zero())) |> Option.to_list
+  /* Float mod's condition uses IEEE float inequality `!=.`. */
+  | "float_mod" =>
+    pair_snd(arg)
+    |> Option.map(~f=b =>
+         Exp.fresh(
+           BinOp(Float(NotEquals), b, Exp.fresh(Atom(Float(0.0)))),
+         )
+       )
+    |> Option.to_list
+  | "int_of_float"
+  | "sint_of_float"
+  | "nat_of_float" => [is_finite(arg)]
+  | _ => []
+  };
+};
+
+// The scan
+
+/* The domain conditions of every partial-primitive application in
+ * `exp`, in traversal (pre-)order, deduplicated. */
+let scan = (exp: Exp.t): list(Exp.t) => {
+  /* A manifestly non-negative exponent literal needs no condition. */
+  let nonneg_literal = (e: Exp.t): bool =>
+    switch (ProofSyntax.unwrap(e) |> Exp.term_of) {
+    | Atom(Int(n))
+    | Atom(Nat(n)) => Bigint.(>=)(n, Bigint.zero)
+    | Atom(SInt(i)) => i >= 0
+    | _ => false
+    };
+  let conditions = ref([]);
+  let emit = (c: Exp.t) => conditions := [c, ...conditions^];
+  let visit = (e: Exp.t): unit =>
+    switch (e |> Exp.term_of) {
+    /* Integral division errors on 0. Float division is IEEE-total. */
+    | BinOp(Int(Divide), _, b) => emit(neq_zero(int_zero(), b))
+    | BinOp(SInt(Divide), _, b) => emit(neq_zero(sint_zero(), b))
+    | BinOp(Nat(Divide), _, b) => emit(neq_zero(nat_zero(), b))
+    /* Int/SInt power error on a negative exponent (Operators.re
+     * int_power/sint_power); Nat power is total. */
+    | BinOp(Int(Power), _, e2) when !nonneg_literal(e2) =>
+      emit(geq_zero_int(e2))
+    | BinOp(SInt(Power), _, e2) when !nonneg_literal(e2) =>
+      emit(Exp.fresh(BinOp(SInt(GreaterThanOrEqual), e2, sint_zero())))
+    | Ap(_, fn, arg) =>
+      switch (ProofSyntax.unwrap(fn) |> Exp.term_of) {
+      | Var(name)
+      | BuiltinFun(name) =>
+        List.iter(~f=emit, builtin_conditions(name, arg))
+      | _ => ()
+      }
+    | _ => ()
+    };
+  let _: Exp.t =
+    Exp.map_term(
+      ~f_exp=
+        (continue, e: Exp.t) => {
+          visit(e);
+          switch (e |> Exp.term_of) {
+          /* Function bodies are skipped (module header). */
+          | Fun(_) => e
+          | _ => continue(e)
+          };
+        },
+      exp,
+    );
+  conditions^ |> List.rev |> dedup;
+};
```

</details>

<details open>
<summary><code>src/language/proof/Definitions.re</code> · Definitions.re: unfolding a program name, and folding a value back to its name.</summary>

<!-- changetour:hunk file="src/language/proof/Definitions.re" summary="Definitions.re: unfolding a program name, and folding a value back to its name." baseBlob="fa7c68c39ec75140b074d799cf6a6dabdc0f2a18" -->

```diff
@@ -0,0 +1,111 @@
+/* The program's definitions, as a proof sees them.
+ *
+ * Goals and facts are kept as written: they mention the program's
+ * definitions by name (`len(xs)`), resolved in the environment of the
+ * scope they are in. There a definition is bound to its value and a proof
+ * variable to itself. A definition's body enters a goal only where a step
+ * needs it: `step` looks names up as the evaluator does, and comparisons
+ * unfold a name where the other side has structure (`MatchExp`). */
+
+let is_definition = (env: Environment.t(Exp.t), x: Var.t): bool =>
+  switch (Environment.lookup(env, x)) {
+  | Some({term: Var(y), _}) => !String.equal(y, x)
+  | Some(_) => true
+  | None => false
+  };
+
+/* The value `x` is defined as, closed and with fresh ids. */
+let unfold = (env: Environment.t(Exp.t), x: Var.t): option(Exp.t) =>
+  is_definition(env, x)
+    ? Some(Substitution.in_exp(env, Exp.fresh(Var(x)))) : None;
+
+/* `e` with each function value that is a definition in `env` written as
+ * the definition's name: evaluating `len(x :: xs)` leaves the recursive
+ * call as `len`'s fixpoint, or that fixpoint unrolled once, and this
+ * gives back `1 + len(xs)`.
+ *
+ * A value is folded only where the name means that definition, so not
+ * under a binder of `e` with the same name. Candidates are found by the
+ * name the elaborator gives a function (`len+` for a recursive one), and
+ * must equal the definition up to alpha once both are closed and any
+ * fixpoint is unrolled once, since either side may hold either form. */
+let fold = (env: Environment.t(Exp.t), e: Exp.t): Exp.t => {
+  let unrolled = (e: Exp.t): Exp.t => {
+    let e = Substitution.in_exp(Environment.empty, e);
+    switch (Exp.term_of(e)) {
+    | FixF(p, body, _) =>
+      switch (ProofSyntax.pat_to_name(p)) {
+      | Some(f) =>
+        Substitution.in_exp(Environment.of_bindings([(f, e)]), body)
+      | None => e
+      }
+    | _ => e
+    };
+  };
+  let definitions = Stdlib.Hashtbl.create(8);
+  let defines = (name: Var.t, value: Exp.t): bool => {
+    let definition =
+      switch (Stdlib.Hashtbl.find_opt(definitions, name)) {
+      | Some(d) => d
+      | None =>
+        let d = unfold(env, name) |> Option.map(~f=unrolled);
+        Stdlib.Hashtbl.add(definitions, name, d);
+        d;
+      };
+    switch (definition) {
+    | Some(d) => Equality.semantic.exp(unrolled(value), d)
+    | None => false
+    };
+  };
+  let strip = (suffix: string, name: Var.t): Var.t => {
+    let n = ref(String.length(name));
+    while (n^ > 0
+           && String.equal(String.sub(name, ~pos=n^ - 1, ~len=1), suffix)) {
+      decr(n);
+    };
+    String.sub(name, ~pos=0, ~len=n^);
+  };
+  /* A builtin's fixpoint has no elaborated name, so its binder's is used,
+   * without the primes substitution adds to avoid capture. */
+  let rec fn_name = (e: Exp.t): option(Var.t) =>
+    switch (Exp.term_of(e)) {
+    | Closure(_, inner)
+    | Parens(inner) => fn_name(inner)
+    | FixF(p, inner, _) =>
+      switch (fn_name(inner)) {
+      | Some(_) as name => name
+      | None => ProofSyntax.pat_to_name(p) |> Option.map(~f=strip("'"))
+      }
+    | Fun(_, _, _, Some(name)) => Some(strip("+", name))
+    | _ => None
+    };
+  let rec go = (bound: list(Var.t), e: Exp.t): Exp.t =>
+    Exp.map_term(~f_exp=f_exp(bound), e)
+  and f_exp = (bound, continue, e: Exp.t): Exp.t => {
+    let (term, rewrap) = Exp.unwrap(e);
+    let under = (p: Pat.t) => go(Pat.bound_vars(p) @ bound);
+    switch (fn_name(e)) {
+    | Some(name)
+        when !List.mem(bound, name, ~equal=String.equal) && defines(name, e) =>
+      Exp.fresh(Var(name))
+    | _ =>
+      switch (term) {
+      | Fun(p, body, t, n) => Fun(p, under(p, body), t, n) |> rewrap
+      | FixF(p, body, env) => FixF(p, under(p, body), env) |> rewrap
+      | Forall(p, body) => Forall(p, under(p, body)) |> rewrap
+      | Let(p, def, body) =>
+        Let(p, go(bound, def), under(p, body)) |> rewrap
+      | Match(scrut, rules) =>
+        Match(
+          go(bound, scrut),
+          List.map(~f=((p, branch)) => (p, under(p, branch)), rules),
+        )
+        |> rewrap
+      /* Names in a closure's body resolve in its own environment. */
+      | Closure(_) => e
+      | _ => continue(e)
+      }
+    };
+  };
+  go([], e);
+};
```

</details>

<details open>
<summary><code>src/language/proof/SemanticCtx.re</code> · SemanticCtx keeps hypotheses in the theorem namespace and records captured theorems.</summary>

<!-- changetour:hunk file="src/language/proof/SemanticCtx.re" summary="SemanticCtx keeps hypotheses in the theorem namespace and records captured theorems." baseBlob="a15665ffa9a1413aa80176e2139681035e2b9f78" -->

```diff
@@ -4,58 +4,54 @@ open Util;
      This module is a combination of a Ctx.t and a ClosureEnvironment.t
      It is used in places where we need to associate both types and values
      with variables, such as in the stepper.
+
+     Hypotheses live only in the theorem namespace of `ctx`
+     (`Ctx.TheoremEntry`), never in `env`. Goals and facts name the
+     program's definitions, and `env` is what those names mean
+     (`Definitions`).
  */
 
 [@deriving (show({with_path: false}), sexp, yojson)]
 type t = {
   ctx: Ctx.t,
   env: Environment.t(Exp.t),
+  /* Theorems in `ctx` that are about a variable since rebound by the
+   * program, which `ctx` has no binder for, each with the rebound
+   * variables it mentions. */
+  captured: list((Id.t, list(Var.t))),
 };
 
-let free_name = (t: t, base: Var.t): Var.t =>
-  Var.free_name(
-    base,
-    List.map(~f=(e: Ctx.var_entry) => e.name, Ctx.get_var_entries(t.ctx)),
-  );
-
-let of_ctx_and_env: (Ctx.t, Environment.t(Exp.t)) => t =
-  (ctx, env) => {
-    ctx,
-    env,
-  };
+let of_ctx_and_env = (~captured=[], ctx: Ctx.t, env: Environment.t(Exp.t)): t => {
+  ctx,
+  env,
+  captured,
+};
 
-let add_entry: (t, Id.t, Var.t, Typ.t, option(Exp.t)) => t =
-  ({ctx, env}, id, name, typ, value) => {
-    let ctx =
-      Ctx.extend(
-        ctx,
-        Ctx.VarEntry({
-          name,
-          id,
-          typ,
-          custom_statics: None,
-        }),
-      );
-    let value = OptUtil.get(() => Exp.fresh(Var(name)), value);
-    let env = env |> Environment.extend(_, (name, value));
-    {
-      ctx,
-      env,
-    };
-  };
+/* `t` with the types, constructors and variables of `typing` under its
+ * own entries, for typing an expression in its scope. The facts stay
+ * `t`'s. */
+let with_typing = (typing: Ctx.t, t: t): t => {
+  ...t,
+  ctx: {
+    ...t.ctx,
+    entries:
+      t.ctx.entries
+      @ List.filter(
+          ~f=
+            fun
+            | Ctx.TheoremEntry(_) => false
+            | VarEntry(_)
+            | ConstructorEntry(_)
+            | TVarEntry(_)
+            | LivelitEntry(_) => true,
+          typing.entries,
+        ),
+  },
+};
 
-let add_entry_free_name =
-    (t: t, name: Var.t, typ: Typ.t, value: option(Exp.t)): (t, Binding.t) => {
-  let name = free_name(t, name);
-  let id = Id.mk();
-  let t = add_entry(t, id, name, typ, value);
-  (
-    t,
-    {
-      id,
-      name,
-    },
-  );
+let map_ctx = (f: Ctx.t => Ctx.t, t: t): t => {
+  ...t,
+  ctx: f(t.ctx),
 };
 
 /* `ctx` with the variables `dhpat` binds, at their types when `dhpat`
```

</details>

<details open>
<summary><code>src/language/proof/SemanticCtx.re</code></summary>

<!-- changetour:hunk file="src/language/proof/SemanticCtx.re" baseBlob="a15665ffa9a1413aa80176e2139681035e2b9f78" -->

```diff
@@ -143,7 +139,8 @@ let bind_pattern = (dhpat: DHPat.t, ty: Typ.t, ctx: Ctx.t): option(Ctx.t) => {
   List.fold_left(~f=(ctx, entry) => Ctx.extend(ctx, entry), ~init=ctx, l);
 };
 
-let add_from_pattern = ({ctx, env}: t, pattern: Pat.t, pat_typ: Typ.t) => {
+let add_from_pattern =
+    ({ctx, env, _} as t: t, pattern: Pat.t, pat_typ: Typ.t) => {
   let ctx =
     bind_pattern(pattern, pat_typ, ctx) |> Option.value(~default=ctx);
   let env =
```

</details>

<details open>
<summary><code>src/language/proof/SemanticCtx.re</code> · Facts in a scope, split into citable and captured.</summary>

<!-- changetour:hunk file="src/language/proof/SemanticCtx.re" summary="Facts in a scope, split into citable and captured." baseBlob="a15665ffa9a1413aa80176e2139681035e2b9f78" -->

```diff
@@ -156,10 +153,47 @@ let add_from_pattern = ({ctx, env}: t, pattern: Pat.t, pat_typ: Typ.t) => {
       ),
     );
   {
+    ...t,
     ctx,
     env,
   };
 };
 
+/* The variables the theorem with this id mentions that the program has
+   rebound since it was stated, or none if it is not captured. */
+let rebound = (t: t, id: Id.t): list(Var.t) =>
+  List.Assoc.find(t.captured, id, ~equal=Id.equal)
+  |> Option.value(~default=[]);
+
+/* The facts in this scope, innermost first: the theorem-namespace entries
+   whose statement is known, split into those a step can cite and the
+   captured ones, which are about a binding the program has since
+   replaced. Built-in axioms (`prop: None`) are supplied separately as
+   `Axioms.v` rule builtins. */
+let facts_by_capture =
+    (t: t): (list((Var.t, Id.t, Exp.t)), list((Var.t, Id.t, Exp.t))) =>
+  Ctx.get_theorem_entries(t.ctx)
+  |> List.filter_map(~f=(e: Ctx.theorem_entry) =>
+       Option.map(e.prop, ~f=prop => (e.name, e.id, prop))
+     )
+  |> List.partition_tf(~f=((_, id, _)) => List.is_empty(rebound(t, id)));
+
+let facts = (t: t) => fst(facts_by_capture(t));
+
+/* The statement of the fact `name` cites, the nearest theorem-namespace
+   entry of that name, or the variables it mentions that the program has
+   rebound since, if it is captured. A captured entry still hides the
+   outer ones of its name. */
+let lookup_fact = (t: t, name: Var.t): option(result(Exp.t, list(Var.t))) =>
+  switch (Ctx.lookup_theorem(t.ctx, name)) {
+  | Some({id, prop: Some(prop), _}) =>
+    switch (rebound(t, id)) {
+    | [] => Some(Ok(prop))
+    | names => Some(Error(names))
+    }
+  | Some({prop: None, _})
+  | None => None
+  };
+
 let get_ctx = (t: t): Ctx.t => t.ctx;
 let get_env = (t: t): Environment.t(Exp.t) => t.env;
```

</details>

## Theorems become citable

Theorems get a namespace in `Ctx`, separate from variables, like the type namespace. A theorem and a variable of the same name don't shadow each other: `theorem t` followed by `let t = 5` still lets a proof cite `t`. The builtin axioms are seeded as theorem entries with no statement. The entry records the elaborated statement, since citations splice its sides into goals, which are elaborated.

<details open>
<summary><code>src/language/statics/Ctx.re</code> · `TheoremEntry`, the theorem namespace's entry.</summary>

<!-- changetour:hunk file="src/language/statics/Ctx.re" summary="`TheoremEntry`, the theorem namespace's entry." baseBlob="762656c276a53d95ea5a861d4790a3d1792fd467" -->

```diff
@@ -33,12 +33,27 @@ type node_or_list =
   | Node(Virtual_dom.Vdom.Node.t)
   | List(list(Virtual_dom.Vdom.Node.t));
 
+/* The theorem namespace. A theorem entry names a judgment, not a value:
+   theorems and axioms. Like the type namespace (`TVarEntry`), it is
+   separate from variables: a theorem and a variable of the same name
+   don't shadow each other. */
+[@deriving (show({with_path: false}), sexp, yojson)]
+type theorem_entry = {
+  name: Var.t,
+  id: Id.t,
+  /* The proposition this entry asserts. `None` for the built-in axioms,
+     whose statements are rules in `Axioms.re` (see
+     `Statics.initial_theorems`). */
+  prop: option(TermBase.exp_t),
+};
+
 [@deriving (show({with_path: false}), sexp, yojson)]
 type entry =
   | VarEntry(var_entry)
   | ConstructorEntry(var_entry)
   | TVarEntry(tvar_entry)
-  | LivelitEntry(LivelitCtx.raw_livelit);
+  | LivelitEntry(LivelitCtx.raw_livelit)
+  | TheoremEntry(theorem_entry);
 
 [@deriving (show({with_path: false}), sexp, yojson)]
 type t = {
```

</details>

<details open>
<summary><code>src/language/statics/Ctx.re</code> · Extending the context with a theorem.</summary>

<!-- changetour:hunk file="src/language/statics/Ctx.re" summary="Extending the context with a theorem." baseBlob="762656c276a53d95ea5a861d4790a3d1792fd467" -->

```diff
@@ -59,6 +74,27 @@ let extend = (ctx: t, entry): t => {
 let extend_tvar = (ctx: t, tvar_entry: tvar_entry): t =>
   extend(ctx, TVarEntry(tvar_entry));
 
+let extend_theorem = (ctx: t, thm_entry: theorem_entry): t =>
+  extend(ctx, TheoremEntry(thm_entry));
+
+/* `ctx` without the facts `about` holds of. The built-in axioms state no
+   proposition here, so they stay. */
+let forget_facts = (about: TermBase.exp_t => bool, ctx: t): t => {
+  ...ctx,
+  entries:
+    List.filter(
+      ~f=
+        fun
+        | TheoremEntry({prop: Some(fact), _}) => !about(fact)
+        | TheoremEntry({prop: None, _})
+        | VarEntry(_)
+        | ConstructorEntry(_)
+        | TVarEntry(_)
+        | LivelitEntry(_) => true,
+      ctx.entries,
+    ),
+};
+
 let extend_alias = (ctx: t, name: string, id: Id.t, ty: TermBase.Typ.t): t =>
   extend_tvar(
     ctx,
```

</details>

<details open>
<summary><code>src/language/statics/Ctx.re</code> · Looking up a theorem, and listing the theorem entries.</summary>

<!-- changetour:hunk file="src/language/statics/Ctx.re" summary="Looking up a theorem, and listing the theorem entries." baseBlob="762656c276a53d95ea5a861d4790a3d1792fd467" -->

```diff
@@ -110,11 +146,30 @@ let lookup_livelit = (ctx: t, name: string): option(LivelitCtx.raw_livelit) =>
     ctx.entries,
   );
 
+let lookup_theorem = (ctx: t, name: Var.t): option(theorem_entry) =>
+  List.find_map(
+    ~f=
+      fun
+      | TheoremEntry(h) when String.equal(h.name, name) => Some(h)
+      | _ => None,
+    ctx.entries,
+  );
+
+let get_theorem_entries = (ctx: t): list(theorem_entry) =>
+  List.filter_map(
+    ~f=
+      fun
+      | TheoremEntry(h) => Some(h)
+      | _ => None,
+    ctx.entries,
+  );
+
 let get_id: entry => Id.t =
   fun
   | VarEntry({id, _})
   | ConstructorEntry({id, _})
   | TVarEntry({id, _}) => id
+  | TheoremEntry({id, _}) => id
   | LivelitEntry({name, _}) => Id.mk_str(name);
 
 let lookup_var = (ctx: t, name: string): option(var_entry) =>
```

</details>

<details open>
<summary><code>src/language/statics/Ctx.re</code> · Theorems shadow only theorems.</summary>

<!-- changetour:hunk file="src/language/statics/Ctx.re" summary="Theorems shadow only theorems." baseBlob="762656c276a53d95ea5a861d4790a3d1792fd467" -->

```diff
@@ -263,26 +318,51 @@ let filter_shadowed = (ctx: t): t => {
     ctx.entries
     |> List.fold_left(
          ~f=
-           ((ctx, term_set, typ_set), entry) => {
+           ((ctx, term_set, typ_set, thm_set), entry) => {
              switch (entry) {
              | VarEntry({name, _})
              | ConstructorEntry({name, _}) =>
                VarSet.mem(name, term_set)
-                 ? (ctx, term_set, typ_set)
-                 : ([entry, ...ctx], VarSet.add(name, term_set), typ_set)
+                 ? (ctx, term_set, typ_set, thm_set)
+                 : (
+                   [entry, ...ctx],
+                   VarSet.add(name, term_set),
+                   typ_set,
+                   thm_set,
+                 )
              | TVarEntry({name, _}) =>
                VarSet.mem(name, typ_set)
-                 ? (ctx, term_set, typ_set)
-                 : ([entry, ...ctx], term_set, VarSet.add(name, typ_set))
+                 ? (ctx, term_set, typ_set, thm_set)
+                 : (
+                   [entry, ...ctx],
+                   term_set,
+                   VarSet.add(name, typ_set),
+                   thm_set,
+                 )
              | LivelitEntry({name, _}) =>
                VarSet.mem(name, term_set)
-                 ? (ctx, term_set, typ_set)
-                 : ([entry, ...ctx], VarSet.add(name, term_set), typ_set)
+                 ? (ctx, term_set, typ_set, thm_set)
+                 : (
+                   [entry, ...ctx],
+                   VarSet.add(name, term_set),
+                   typ_set,
+                   thm_set,
+                 )
+             | TheoremEntry({name, _}) =>
+               /* Theorems shadow only other theorems. */
+               VarSet.mem(name, thm_set)
+                 ? (ctx, term_set, typ_set, thm_set)
+                 : (
+                   [entry, ...ctx],
+                   term_set,
+                   typ_set,
+                   VarSet.add(name, thm_set),
+                 )
              }
            },
-         ~init=([], VarSet.empty, VarSet.empty),
+         ~init=([], VarSet.empty, VarSet.empty, VarSet.empty),
        )
-    |> (((ctx, _, _)) => List.rev(ctx)),
+    |> (((ctx, _, _, _)) => List.rev(ctx)),
 };
 
 let filter_stepper_filter_variables = (ctx: t): t => {
```

</details>

<details open>
<summary><code>src/language/statics/Ctx.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Ctx.re" baseBlob="762656c276a53d95ea5a861d4790a3d1792fd467" -->

```diff
@@ -296,6 +376,7 @@ let filter_stepper_filter_variables = (ctx: t): t => {
              | VarEntry({name, _})
              | ConstructorEntry({name, _})
              | LivelitEntry({name, _})
+             | TheoremEntry({name, _})
              | TVarEntry({name, _}) =>
                if (String.is_prefix(name, ~prefix="$")) {
                  ctx;
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code> · A theorem binds its name in the theorem namespace, with its elaborated statement.</summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" summary="A theorem binds its name in the theorem namespace, with its elaborated statement." baseBlob="64e4210fe16fb8f683edcd0c1a19932183f0a14c" -->

```diff
@@ -2307,15 +2373,33 @@ and uexp_to_info_map =
           ]),
         m,
       );
-    | Theorem({term: Var(_), _} as p, e1, pf, e2) =>
+    | Theorem({term: Var(x), _} as p, e1, pf, e2) =>
       let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
-      let (e1', e1_elab, pf_elab, m) = theorem_to_info_map(e1, pf, m);
-      /* `theorem t = ...` binds nothing yet. The pattern is walked for its
-         info, but nothing it binds reaches the body's context, so `t` in
-         the body is free (or names some value `t`). */
+      let (e1', e1_elab, pf_elab, pf_co_ctx, m) =
+        theorem_to_info_map(e1, pf, m);
+      /* `theorem t = ...` binds `t` in the theorem namespace only. The
+         pattern is walked for its info, but nothing it binds reaches the
+         body's variable context, so `t` in expression position is free
+         (or names some value `t`).
+
+         The fact records the elaborated statement: citing the theorem
+         splices its right-hand side into goals, which are elaborated, and
+         `Equality.ignoring_ascriptions` doesn't equate the unelaborated
+         `Constructor(c, None)` with the goal's
+         `Constructor(c, Some(Some(ty)))`. An `eval ... at` target written
+         after such a rewrite would not be found. */
       let (p', _, _) =
         go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana=syn, p, m);
-      let (e2, e2_elab, m) = go(~ctx, ~ana, e2, m);
+      let body_ctx =
+        Ctx.extend_theorem(
+          ctx,
+          {
+            name: x,
+            id: IdTagged.rep_id(p),
+            prop: Some(e1_elab),
+          },
+        );
+      let (e2, e2_elab, m) = go(~ctx=body_ctx, ~ana, e2, m);
       let (p, p_elab, m) =
         go_pat(
           ~is_synswitch=false,
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="64e4210fe16fb8f683edcd0c1a19932183f0a14c" -->

```diff
@@ -2331,7 +2415,14 @@ and uexp_to_info_map =
         ~marks=[],
         /* No `CoCtx.mk(ctx, p.ctx, ...)`: the theorem pattern binds no
            variable, so the body's uses are not closed off here. */
-        ~co_ctx=CoCtx.union([p'.co_ctx, e1'.co_ctx, e2.co_ctx, pat_typ_refs]),
+        ~co_ctx=
+          CoCtx.union([
+            p'.co_ctx,
+            e1'.co_ctx,
+            pf_co_ctx,
+            e2.co_ctx,
+            pat_typ_refs,
+          ]),
         ~probe_targets=
           SubexpProbeTargets.union_all([
             p.probe_targets,
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="64e4210fe16fb8f683edcd0c1a19932183f0a14c" -->

```diff
@@ -2342,7 +2433,8 @@ and uexp_to_info_map =
       );
     | Theorem(p, e1, pf, e2) =>
       let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
-      let (e1', e1_elab, pf_elab, m) = theorem_to_info_map(e1, pf, m);
+      let (e1', e1_elab, pf_elab, pf_co_ctx, m) =
+        theorem_to_info_map(e1, pf, m);
       let (p', _, _) =
         go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana=syn, p, m);
       let (e2, e2_elab, m) = go(~ctx=p'.ctx, ~ana, e2, m);
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="64e4210fe16fb8f683edcd0c1a19932183f0a14c" -->

```diff
@@ -2363,6 +2455,7 @@ and uexp_to_info_map =
           CoCtx.union([
             p'.co_ctx,
             e1'.co_ctx,
+            pf_co_ctx,
             CoCtx.mk(ctx, p.ctx, e2.co_ctx),
             pat_typ_refs,
           ]),
```

</details>

The statics also walk the new forms. A proof sees the variables bound by its statement's outer `forall`s. A rewrite slot must name a fact in scope, or it gets `FreeHypothesis` or `AxiomSlotNotHypothesis`. A `with` value is analysed at the binder's type. A focus selector is analysed like a filter pattern, so its metavariables aren't free variables.

<details open>
<summary><code>src/language/statics/Statics.re</code> · A theorem's proof sees its statement's outer binders.</summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" summary="A theorem's proof sees its statement's outer binders." baseBlob="64e4210fe16fb8f683edcd0c1a19932183f0a14c" -->

```diff
@@ -322,13 +322,75 @@ and uexp_to_info_map =
   let go_pat =
     upat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, ~probe_ids);
   let go_typ = utyp_to_info_map(~ctx, ~ancestors=ancestors_inclusive);
-  /* A theorem's statement, a proposition, and its proof. */
+  /* A theorem's statement, a proposition, and its proof. The proof can't
+     cite the theorem it proves, but sees the variables bound by the
+     statement's outer `forall`s, so a proof of `forall x -> P` reasons
+     about an arbitrary `x`. */
   let theorem_to_info_map = (stmt: Exp.t, proof: Proof.t, m: Map.t) => {
     let (stmt_info, stmt_elab, m) =
       go(~in_theorem=true, ~ana=Atom(Bool) |> Typ.temp, stmt, m);
+    /* Walks the binders the `Forall` rule does, threading the map so the
+       binder patterns keep their info entries. */
+    let rec proof_ctx_of_goal = (ctx, goal: Exp.t, m): (Ctx.t, Exp.t, Map.t) =>
+      switch (goal |> Exp.term_of) {
+      /* Look through parens, as `ProofCheck.peel_stmt_binders` does.
+         Stopping at the paren would leave the inner binder free in the
+         proof. */
+      | Parens(e1) => proof_ctx_of_goal(ctx, e1, m)
+      | Forall(fp, fbody) =>
+        /* Only the binder's ctx is needed. The statement's own walk has
+           already recorded the binder, with the uses the statement makes;
+           recording it again here, with no uses, would mark it unused. */
+        let (fp', _, _) =
+          upat_to_info_map(
+            ~is_synswitch=false,
+            ~ctx,
+            ~co_ctx=CoCtx.empty,
+            ~ancestors=ancestors_inclusive,
+            ~probe_ids,
+            fp,
+            m,
+          );
+        proof_ctx_of_goal(fp'.ctx, fbody, m);
+      | _ => (ctx, goal, m)
+      };
+    let (proof_ctx, goal, m) = proof_ctx_of_goal(ctx, stmt, m);
     let (proof_elab, m) =
-      proof_to_info_map(~ctx, ~ancestors=ancestors_inclusive, proof, m);
-    (stmt_info, stmt_elab, proof_elab, m);
+      proof_to_info_map(
+        ~ctx=proof_ctx,
+        ~goal,
+        ~ancestors=ancestors_inclusive,
+        proof,
+        m,
+      );
+    /* The proof's free variables: the uses of variables bound outside
+       it, by the binder they have at the theorem. A proof's binders and
+       the placeholders for the names of the facts it cites are other
+       binders. Evaluation reuses a node only if its free variables are
+       unchanged, and checking the proof reads these. */
+    let proof_co_ctx = {
+      let uses = ref([]);
+      let _: Proof.t =
+        Proof.map_term(
+          ~f_exp=
+            (continue, e) => {
+              switch (e.term, Id.Map.find_opt(IdTagged.rep_id(e), m)) {
+              | (Var(x), Some(InfoExp(info))) =>
+                switch (Ctx.lookup_var(info.ctx, x), Ctx.lookup_var(ctx, x)) {
+                | (Some(at_use), Some(at_theorem))
+                    when phys_equal(at_use, at_theorem) =>
+                  uses := [info.co_ctx, ...uses^]
+                | _ => ()
+                }
+              | _ => ()
+              };
+              continue(e);
+            },
+          proof,
+        );
+      CoCtx.union(uses^);
+    };
+    (stmt_info, stmt_elab, proof_elab, proof_co_ctx, m);
   };
   /* Analyze an expression in label position. Adds info for the label
      directly (like TupLabel does for its children) and returns
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="64e4210fe16fb8f683edcd0c1a19932183f0a14c" -->

```diff
@@ -709,9 +771,13 @@ and uexp_to_info_map =
           m,
         )
       };
-    | Var(("$e" | "$v") as name) when is_in_filter =>
-      /* Inside a filter, the meta-variables `$e` and `$v` stand for any
-         expression/value, so we synthesize to `?` without consulting the ctx. */
+    | Var(name) when is_in_filter && MetaVar.is_meta_name(name) =>
+      /* Inside a pattern (a stepper filter, or a proof focus's
+         selector), a metavariable stands for any expression/value, so
+         we synthesize to `?` without consulting the ctx. Returning an
+         empty co_ctx is what keeps it from reading as a free variable.
+         `MetaVar` owns the naming convention: `$e`, `$v`, and the named
+         `$x` used by proof-step patterns. */
       add(
         ~elab_term=Var(name) |> rewrap,
         ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="64e4210fe16fb8f683edcd0c1a19932183f0a14c" -->

```diff
@@ -4397,11 +4490,13 @@ and mpat_to_info_map =
   };
 }
 and proof_to_info_map =
-    (~ctx, ~ancestors, p_term: Proof.t, m: Map.t): (Proof.t, Map.t) => {
+    (~ctx, ~ancestors, ~goal: option(Exp.t)=?, p_term: Proof.t, m: Map.t)
+    : (Proof.t, Map.t) => {
   let ancestors_inclusive = [IdTagged.rep_id(p_term), ...ancestors];
   /* Record this node's info, and rebuild it around its elaborated parts.
-     The ids and annotation are kept. */
-  let add = (term: Proof.term, m: Map.t): (Proof.t, Map.t) => {
+     The ids and annotation are kept, so the proof map (keyed by id) and
+     the checker stay in sync. */
+  let add = (~marks=[], term: Proof.term, m: Map.t): (Proof.t, Map.t) => {
     let info =
       Info.InfoProof({
         id: IdTagged.rep_id(p_term),
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="64e4210fe16fb8f683edcd0c1a19932183f0a14c" -->

```diff
@@ -4410,7 +4505,7 @@ and proof_to_info_map =
         sort: Proof,
         ctx,
         ancestors,
-        marks: [],
+        marks,
       });
     (
       {
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code> · The statics walk citations, instantiations, selectors and binders.</summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" summary="The statics walk citations, instantiations, selectors and binders." baseBlob="64e4210fe16fb8f683edcd0c1a19932183f0a14c" -->

```diff
@@ -4420,8 +4515,152 @@ and proof_to_info_map =
       add_info(IdTagged.ids(p_term), info, m),
     );
   };
-  let go = (p: Proof.t, m: Map.t): (Proof.t, Map.t) =>
-    proof_to_info_map(~ctx, ~ancestors=ancestors_inclusive, p, m);
+  /* `goal` is what the proof proves, where the statics can tell: a
+     theorem's statement past its outer binders, and the parts of it
+     that `forall` peels. Only the
+     types of its binders are read from it (see `Forall`). */
+  let go = (~ctx=ctx, ~goal=?, p: Proof.t, m: Map.t): (Proof.t, Map.t) =>
+    proof_to_info_map(~ctx, ~ancestors=ancestors_inclusive, ~goal?, p, m);
+  /* Every expression in a proof is inside a theorem, where the
+     non-computable forms (`forall`, function `==`) are legal. */
+  let go_exp = (~ctx=ctx, ~ana=?, ~is_in_filter=?, e: Exp.t, m: Map.t) =>
+    uexp_to_info_map(
+      ~ctx,
+      ~ana?,
+      ~is_in_filter?,
+      ~in_theorem=true,
+      ~ancestors=ancestors_inclusive,
+      e,
+      m,
+    );
+  let go_pat = (~co_ctx=CoCtx.empty, ~ana=?, p: Pat.t, m: Map.t) =>
+    upat_to_info_map(
+      ~is_synswitch=false,
+      ~ctx,
+      ~co_ctx,
+      ~ana?,
+      ~ancestors=ancestors_inclusive,
+      p,
+      m,
+    );
+  /* A proof's binders (`forall x =>`) name parts of the goal, which
+     steps reach through the goal (`from $e do`) as often as by name, so
+     they count as used. */
+  let go_binder = (~ana=?, p: Pat.t, m: Map.t) =>
+    go_pat(~co_ctx=CoCtx.of_bindings(Pat.bindings(p)), ~ana?, p, m);
+  /* `ctx` with `name` bound to a placeholder variable, for walking a name
+     that isn't a program variable without marking it `Free`. */
+  let with_placeholder = (~ctx=ctx, name: Var.t): Ctx.t =>
+    Ctx.extend(
+      ctx,
+      VarEntry({
+        name,
+        id: Id.invalid,
+        typ: Unknown(Internal) |> Typ.temp,
+        custom_statics: None,
+      }),
+    );
+  let rec unwrap_head = (e: Exp.t): Exp.t =>
+    switch (e.term) {
+    | Parens(inner)
+    | Projector(_, inner) => unwrap_head(inner)
+    | _ => e
+    };
+  /* A slot that cites a fact, when it holds a bare name `h`. The name
+     belongs to the theorem namespace, so it is walked as a placeholder if
+     a fact has it, and is marked `FreeHypothesis` if not. Returns the
+     cited fact. None when the slot isn't a bare name. */
+  let go_fact_name =
+      (e: Exp.t, m: Map.t)
+      : option((option(Ctx.theorem_entry), Exp.t, Map.t)) => {
+    let head = unwrap_head(e);
+    switch (head.term) {
+    | Var(name) =>
+      let fact = Ctx.lookup_theorem(ctx, name);
+      let (_, e, m) =
+        switch (fact) {
+        | Some(_) => go_exp(~ctx=with_placeholder(name), e, m)
+        | None => go_exp(e, m)
+        };
+      let m =
+        switch (fact, Id.Map.find_opt(IdTagged.rep_id(head), m)) {
+        | (None, Some(InfoExp(info))) =>
+          let marks =
+            List.map(
+              ~f=
+                fun
+                | Mark.Free(_) => Mark.FreeHypothesis(name)
+                | mark => mark,
+              info.marks,
+            );
+          add_info(
+            [IdTagged.rep_id(head)],
+            InfoExp({
+              ...info,
+              marks,
+            }),
+            m,
+          );
+        | _ => m
+        };
+      Some((fact, e, m));
+    | _ => None
+    };
+  };
+  /* `with <var> = <exp>`, where `<var>` names a binder of the proposition
+     `prop` being cited, not a program variable, so it is walked as a
+     placeholder; the checker reports an unknown binder
+     (`ProofMark.UnknownInstantiationVar`). `<exp>` analyzes against the
+     binder's type when `prop` ascribes one, and otherwise synthesizes: a
+     missing ascription is not an error here, since the checker decides
+     whether the citation makes sense. */
+  let go_binder_instantiation =
+      (~prop: option(Exp.t), instantiation: option((Exp.t, Exp.t)), m) => {
+    /* The ascribed type of the binder `x` among `prop`'s outer `forall`
+       binders. */
+    let rec binder_typ_in_pat = (x: Var.t, pat: Pat.t): option(Typ.t) =>
+      switch (pat.term) {
+      | Parens(p1) => binder_typ_in_pat(x, p1)
+      | Asc(p1, ty) =>
+        switch (p1.term) {
+        | Var(y) when String.equal(y, x) => Some(ty)
+        | Parens(_) => binder_typ_in_pat(x, p1)
+        | _ => None
+        }
+      | _ => None
+      };
+    let rec binder_typ_in_prop = (x: Var.t, prop: Exp.t): option(Typ.t) =>
+      switch (prop.term) {
+      | Parens(e1) => binder_typ_in_prop(x, e1)
+      | Forall(pat, body) =>
+        switch (binder_typ_in_pat(x, pat)) {
+        | Some(_) as found => found
+        | None => binder_typ_in_prop(x, body)
+        }
+      | _ => None
+      };
+    switch (instantiation) {
+    | None => (None, m)
+    | Some((var, inst)) =>
+      let binder =
+        switch (unwrap_head(var).term) {
+        | Var(name) => Some(name)
+        | _ => None
+        };
+      let (_, var, m) =
+        switch (binder) {
+        | Some(name) => go_exp(~ctx=with_placeholder(name), var, m)
+        | None => go_exp(var, m)
+        };
+      let ana =
+        switch (binder, prop) {
+        | (Some(x), Some(prop)) => binder_typ_in_prop(x, prop)
+        | _ => None
+        };
+      let (_, inst, m) = go_exp(~ana?, inst, m);
+      (Some((var, inst)), m);
+    };
+  };
   switch (p_term.term) {
   | Invalid(_)
   | EmptyHole => add(p_term.term, m)
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code> · Statics for each step form.</summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" summary="Statics for each step form." baseBlob="64e4210fe16fb8f683edcd0c1a19932183f0a14c" -->

```diff
@@ -4435,13 +4674,157 @@ and proof_to_info_map =
   | Parens(p) =>
     let (p, m) = go(p, m);
     add(Parens(p), m);
+  | AxiomStep({direction, equality, instantiation}) =>
+    /* The equality slot names a fact; it can't be an arbitrary
+       expression. */
+    let (cited, equality_elab, m) =
+      switch (go_fact_name(equality, m)) {
+      | Some(walked) => walked
+      | None =>
+        let (info, elab, m) = go_exp(equality, m);
+        let info = {
+          ...info,
+          marks: [
+            Mark.AxiomSlotNotHypothesis(Exp(equality)),
+            ...info.marks,
+          ],
+        };
+        (
+          None,
+          elab,
+          add_info([IdTagged.rep_id(equality)], InfoExp(info), m),
+        );
+      };
+    let (instantiation, m) =
+      go_binder_instantiation(
+        ~prop=Option.bind(cited, ~f=(fact: Ctx.theorem_entry) => fact.prop),
+        instantiation,
+        m,
+      );
+    add(
+      AxiomStep({
+        direction,
+        equality: equality_elab,
+        instantiation,
+      }),
+      m,
+    );
+  | EvalStep => add(EvalStep, m)
+  | Focus({ordinal, selector, body}) =>
+    /* The selector is a pattern over the goal. Its `$e`/`$v`/`$x`
+       metavariables (`MetaVar`) must not read as free variables, which
+       `is_in_filter` gives any metavariable-bearing pattern. It may also
+       name variables the goal binds (`x` under a `fun x ->`), which the
+       ctx doesn't have, so a name the ctx lacks is walked as a
+       placeholder; a selector that matches nothing is the checker's to
+       report. The body is walked with those names too, since the checker
+       binds the goal's binders around the target in it. A binder the
+       selector doesn't name stays unknown here. */
+    let names = ref([]);
+    let _: Exp.t =
+      Exp.map_term(
+        ~f_exp=
+          (continue, e) => {
+            switch (e.term) {
+            | Var(x)
+                when
+                  Option.is_none(Ctx.lookup_var(ctx, x))
+                  && !MetaVar.is_meta_name(x) =>
+              names := [x, ...names^]
+            | _ => ()
+            };
+            continue(e);
+          },
+        selector,
+      );
+    let selector_ctx =
+      List.fold_left(
+        ~f=(ctx, name) => with_placeholder(~ctx, name),
+        ~init=ctx,
+        names^,
+      );
+    let (_, selector, m) =
+      go_exp(~ctx=selector_ctx, ~is_in_filter=true, selector, m);
+    let (body, m) = go(~ctx=selector_ctx, body, m);
+    add(
+      Focus({
+        ordinal,
+        selector,
+        body,
+      }),
+      m,
+    );
+  | Forall(pat, body) =>
+    /* The binders enter the variable namespace, at the type of the
+       goal's binder when the goal is known, as the checker binds them
+       (`ProofCheck.check_forall`). That binder's type was recorded when
+       the statement was walked. Without it the binder is `Unknown`. */
+    let rec peel = (g: Exp.t) =>
+      switch (Exp.term_of(g)) {
+      | Parens(inner) => peel(inner)
+      | Forall(gp, inner) => Some((gp, inner))
+      | _ => None
+      };
+    let peeled = Option.bind(goal, ~f=peel);
+    let ana =
+      Option.bind(peeled, ~f=((gp, _)) =>
+        Map.lookup_pat(IdTagged.rep_id(gp), m)
+        |> Option.map(~f=(info: Info.pat) => info.ty)
+      );
+    let (pat_info, pat, m) = go_binder(~ana?, pat, m);
+    let (body, m) =
+      go(~ctx=pat_info.ctx, ~goal=?Option.map(~f=snd, peeled), body, m);
+    add(Forall(pat, body), m);
   };
 };
 
+/* The built-in axioms every program can cite. Their statements are rules
+   in `Axioms.axioms`, hence `prop: None`. The names are copied rather than
+   read from there because `Axioms` depends on this module (through
+   `ProofCtx` and `ProofRule`); keep the two in sync. */
+let initial_theorems: list(Ctx.theorem_entry) =
+  [
+    "refl",
+    "impl_def",
+    "and_comm",
+    "or_comm",
+    "and_assoc",
+    "or_assoc",
+    "demorgan_and",
+    "demorgan_or",
+    "and_true",
+    "and_false",
+    "or_true",
+    "or_false",
+    "not_not",
+    "impl_true",
+    "true_impl",
+    "false_impl",
+    /* Closure lemmas. */
+    "nonzero_mul",
+    "nonzero_of_pos",
+    "nonzero_of_neg",
+    "pos_mul",
+    "pos_add",
+    "pow_pos",
+    /* Nat. */
+    "nat_succ_ne_zero",
+    "nat_add_sub",
+  ]
+  |> List.map(~f=name =>
+       Ctx.{
+         name,
+         id: Id.mk_str(name),
+         prop: None,
+       }
+     );
+
 let mk =
   Core.Memo.general(
     ~cache_size_bound=1000,
     ((ana, ctx, e, probe_ids, in_theorem)) => {
+      let ctx =
+        List.fold_left(~f=Ctx.extend_theorem, ~init=ctx, initial_theorems);
       let (_, elab, m) =
         uexp_to_info_map(
           ~ana,
```

</details>

<details open>
<summary><code>src/language/statics/Mark.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Mark.re" baseBlob="5ef577175dd363ed483e1a78ea85f452a603098b" -->

```diff
@@ -106,7 +106,9 @@ type t =
   | ExpectedConstructor
   | IsMulti
   | DuplicateLabel(LabeledTuple.label, Typ.t)
-  | DuplicateVar(string, Typ.t);
+  | DuplicateVar(string, Typ.t)
+  | FreeHypothesis(Var.t)
+  | AxiomSlotNotHypothesis(Grammar.any_t(IdTagged.IdTag.t));
 
 /* Declaration-order tag index, derived by ppx_variants_conv. */
 let compare = (a: t, b: t): int =>
```

</details>

<details open>
<summary><code>src/haz3lcore/TyDi/ErrorPrint.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/TyDi/ErrorPrint.re" baseBlob="82341c3a3e7a2b7fd3b799c4048f05e01b08064b" -->

```diff
@@ -93,7 +93,10 @@ let drv_error: DrvInfo.error => string =
 let exp_mark_to_string = (ctx: Ctx.t, ana: Typ.t, m: Mark.t): string => {
   let common_from_core = () => core_mark_string(ctx, ana, m);
   switch (m) {
+  | DynamicError(_) => common_from_core()
   | Free(name) => "Variable " ++ name ++ " is not bound"
+  | FreeHypothesis(name) => "Hypothesis " ++ name ++ " is not in scope"
+  | AxiomSlotNotHypothesis(_) => "Axiom slot must reference a hypothesis by name"
   | InexhaustiveMatch(_) => "Match is not exhaustive"
   | IsDeferral(InAp) => "(internal)"
   | IsDeferral(_) => "Unused deferral"
```

</details>

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code></summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" baseBlob="24cd784b9bf1a9348a059e9dc07199396ba04cbf" -->

```diff
@@ -282,6 +287,13 @@ let core_mark_err_view =
     | TypParseFailure
     | TPatShadowsType(_)
     | TPatNotAVar(_) => [text("Type error")]
+    | FreeHypothesis(name) => [
+        code(name),
+        text(" is not a hypothesis in scope"),
+      ]
+    | AxiomSlotNotHypothesis(_) => [
+        text("Axiom slot must be a hypothesis name"),
+      ]
     }
   )
   @ (
```

</details>

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code></summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" baseBlob="24cd784b9bf1a9348a059e9dc07199396ba04cbf" -->

```diff
@@ -797,6 +809,10 @@ let exp_mark_err_view =
   | ExpectationMismatch(_)
   | NoMeet(_)
   | CompareFun(_) => common_from_core()
+  | FreeHypothesis(name) =>
+    div_err([code(name), text(" is not a hypothesis in scope")])
+  | AxiomSlotNotHypothesis(_) =>
+    div_err([text("Axiom slot must be a hypothesis name")])
   };
 };
 
```

</details>

<details>
<summary><code>test/statics/Test_Statics_Proof.re</code></summary>

<!-- changetour:hunk file="test/statics/Test_Statics_Proof.re" baseBlob="97e76fe9342581066c05a4d0af50f60ed772bce9" -->

```diff
@@ -36,6 +36,16 @@ let expects_no_mark = (name: string, source: string, pred: Mark.t => bool) =>
     },
   );
 
+let is_free_hyp =
+  fun
+  | Mark.FreeHypothesis(_) => true
+  | _ => false;
+
+let is_axiom_slot_error =
+  fun
+  | Mark.AxiomSlotNotHypothesis(_) => true
+  | _ => false;
+
 let is_free_var =
   fun
   | Mark.Free(_) => true
```

</details>

<details>
<summary><code>test/statics/Test_Statics_Proof.re</code> · Statics tests: citations, binders and shadowing in proofs.</summary>

<!-- changetour:hunk file="test/statics/Test_Statics_Proof.re" summary="Statics tests: citations, binders and shadowing in proofs." baseBlob="97e76fe9342581066c05a4d0af50f60ed772bce9" -->

```diff
@@ -46,9 +56,151 @@ let is_expectation_mismatch =
   | Mark.ExpectationMismatch(_) => true
   | _ => false;
 
+let is_redundant =
+  fun
+  | Mark.Redundant => true
+  | _ => false;
+
+let is_inexhaustive =
+  fun
+  | Mark.InexhaustiveMatch(_) => true
+  | _ => false;
+
+/* Hovering `name` in the program: its info has no marks and
+   its scope has `name` as a fact. */
+let cites_fact_in_scope = (name: string, source: string) =>
+  test_case(
+    "hovering `" ++ name ++ "` resolves it as a fact in scope",
+    `Quick,
+    () => {
+      let m = statics(parse_exp(source));
+      let hovered =
+        Id.Map.fold(
+          (_, info: Info.t, found) =>
+            switch (found, info) {
+            | (None, InfoExp({user_term: {term: Var(x), _}, _} as e))
+                when String.equal(x, name) =>
+              Some(e)
+            | _ => found
+            },
+          m,
+          None,
+        );
+      switch (hovered) {
+      | None => Alcotest.fail("no `" ++ name ++ "` in the program")
+      | Some(e) =>
+        Alcotest.(check(list(string)))(
+          "no marks",
+          [],
+          List.map(~f=Mark.show, e.marks),
+        );
+        Alcotest.check(
+          bool,
+          "a fact in scope",
+          true,
+          Option.is_some(Ctx.lookup_theorem(e.ctx, name)),
+        );
+      };
+    },
+  );
+
+/* A list split, `induction` or `cases`, whose cons case cites `fact`. */
+let snoc_citing = (~split="induction", fact) =>
+  {|theorem t = forall xs: [Int] -> forall x: Int -> xs @ [x] == xs @ [x] proof |}
+  ++ split
+  ++ {| xs | [] => ? | y :: rest => from rest @ [x] do rewrite |}
+  ++ fact
+  ++ {| end end end in t|};
+
 let tests = (
   "Statics.Proof",
   [
+    /* Built-in axiom `refl` is a hypothesis, so an axiom step
+       referring to it should not produce a FreeHypothesis mark. */
+    expects_no_mark(
+      "rewrite refl is a known hypothesis",
+      {|theorem t = true proof from 1 do rewrite refl end end in t|},
+      is_free_hyp,
+    ),
+    /* A completely unknown name in the axiom equality slot should
+       trigger FreeHypothesis. */
+    expects_mark(
+      "rewrite bogus is a free hypothesis",
+      {|theorem t = true proof from 1 do rewrite bogus end end in t|},
+      is_free_hyp,
+    ),
+    /* `forall x => ...`: `x` should be visible as a variable,
+       not as a hypothesis. */
+    expects_no_mark(
+      "forall binds a variable visible in body",
+      {|theorem t = true proof forall x => from x do rewrite refl end end in 0|},
+      is_free_var,
+    ),
+    /* The theorem introduces the goal's outer `forall`-bound variables
+       into the proof scope, so referencing `x` in the proof of
+       `forall x -> x == x` is not a free variable. */
+    expects_no_mark(
+      "theorem goal forall var is visible in proof",
+      {|theorem t = forall x -> x == x proof from x == x do rewrite refl end end in 0|},
+      is_free_var,
+    ),
+    /* Proof induction must be exhaustive: a list induction with only the
+       empty-list case is inexhaustive, even when the scrutinee is an
+       unannotated forall variable (type Unknown refined from the patterns). */
+    expects_mark(
+      "induction on unannotated forall var flags inexhaustive",
+      {|theorem t = forall xs -> xs == xs proof induction xs | [] => ? end in t|},
+      is_inexhaustive,
+    ),
+    /* Covering both list constructors is exhaustive (no mark). */
+    expects_no_mark(
+      "induction covering [] and :: is exhaustive",
+      {|theorem t = forall xs -> xs == xs proof induction xs | [] => ? | y :: ys => ? end in t|},
+      is_inexhaustive,
+    ),
+    /* A proof induction with no cases proves nothing -> inexhaustive. */
+    expects_mark(
+      "induction with no cases flags inexhaustive",
+      {|theorem t = forall xs -> xs == xs proof induction xs end in t|},
+      is_inexhaustive,
+    ),
+    /* Induction with two identical patterns should flag redundancy. */
+    expects_mark(
+      "induction flags redundant rows",
+      {|theorem t = true proof induction 1 | 1 => ? | 1 => ? end in t|},
+      is_redundant,
+    ),
+    /* Induction with a non-exhaustive match should flag inexhaustiveness. */
+    expects_mark(
+      "induction flags inexhaustive match",
+      {|theorem t = true proof induction 1 | 0 => ? end in t|},
+      is_inexhaustive,
+    ),
+    expects_mark(
+      "cases flags inexhaustive match",
+      {|theorem t = true proof cases 1 | 0 => ? end in t|},
+      is_inexhaustive,
+    ),
+    /* `assume` introduces a hypothesis citable in its body: an axiom step
+       naming the hypothesis (`h`) is not a free hypothesis. */
+    expects_no_mark(
+      "assume body sees the hypothesis",
+      {|theorem t = 1 == 1 proof assume h = 2 == 2 => from 2 do rewrite h end end in t|},
+      is_free_hyp,
+    ),
+    /* The assumption analyzes against Bool: a non-bool assumption is a
+       static type error. */
+    expects_mark(
+      "non-bool assumption flags a type error",
+      {|theorem t = 1 == 1 proof assume h = 5 => ? in t|},
+      is_expectation_mismatch,
+    ),
+    /* ...and a boolean assumption is not. */
+    expects_no_mark(
+      "bool assumption has no type error",
+      {|theorem t = 1 == 1 proof assume h = 2 == 2 => ? in t|},
+      is_expectation_mismatch,
+    ),
     /* --- Implication ------------------------------------------------- */
     /* `==>` types Bool × Bool → Bool: boolean operands are fine... */
     expects_no_mark(
```

</details>

<details open>
<summary><code>test/statics/Test_Statics_Proof.re</code></summary>

<!-- changetour:hunk file="test/statics/Test_Statics_Proof.re" baseBlob="97e76fe9342581066c05a4d0af50f60ed772bce9" -->

```diff
@@ -62,7 +214,9 @@ let tests = (
       {|theorem t = 5 ==> true proof ? in t|},
       is_expectation_mismatch,
     ),
-    /* --- Proofs are not values --------------------------------------- */
+    /* --- Proofs are not values ---------------------------------------
+       Theorems, axioms and hypotheses live in their own context
+       namespace, like type aliases. */
     /* (a) A theorem name is not a value, so naming it in expression
        position is a free variable. */
     expects_mark(
```

</details>

<details>
<summary><code>test/statics/Test_Statics_Proof.re</code> · Statics tests: citations find theorems through the theorem namespace.</summary>

<!-- changetour:hunk file="test/statics/Test_Statics_Proof.re" summary="Statics tests: citations find theorems through the theorem namespace." baseBlob="97e76fe9342581066c05a4d0af50f60ed772bce9" -->

```diff
@@ -77,5 +231,143 @@ let tests = (
       {|let t = 5 in theorem t = true proof ? in t|},
       is_free_var,
     ),
+    /* (c) ...and a later `let` of the same name doesn't hide the theorem
+       from a `rewrite` slot, which looks the name up in the theorem
+       namespace. */
+    expects_no_mark(
+      "citation finds a theorem shadowed by a later value binding",
+      {|theorem lem = 1 == 1 proof ? in let lem = 5 in theorem g = true proof from 1 do rewrite lem end end in lem|},
+      is_free_hyp,
+    ),
+    /* (d) Hypotheses are invisible to expressions for the same reason:
+       an `assume`'s hypothesis is citable in a proof but is not a
+       variable of the program. */
+    expects_mark(
+      "an assume hypothesis is not an expression variable",
+      {|theorem t = 1 == 1 proof assume h = 2 == 2 => ? in h|},
+      is_free_var,
+    ),
+    /* --- Hypothesis naming, at edit time ------------------------------
+       The statics installs a fact's name in the theorem namespace, so a
+       citation of it resolves while the user types, not only when the
+       checker runs. */
+    expects_no_mark(
+      "an assume's name is a known hypothesis at edit time",
+      {|theorem t = forall n -> n == n proof assume h = n == 1 => from n do rewrite h end end in t|},
+      is_free_hyp,
+    ),
+    /* `alias` re-binds an in-scope fact under a second name, and the
+       body sees it. */
+    expects_no_mark(
+      "an alias name is a known hypothesis at edit time",
+      {|theorem t = forall n -> n == n proof assume hn = n == 1 => alias h = hn => from n do rewrite h end end in t|},
+      is_free_hyp,
+    ),
+    /* The alias's fact slot is a fact reference, not a program variable:
+       a bare name there must not read as free. (The body is `0`, not
+       `t`: a theorem's own name is free in expression position, as
+       tested above, and would mask this.) */
+    expects_no_mark(
+      "an alias's fact slot resolves a hypothesis name",
+      {|theorem t = forall n -> n == n proof assume hn = n == 1 => alias h = hn => ? in 0|},
+      is_free_var,
+    ),
+    /* ...and aliasing a name that is not a fact does mark. */
+    expects_mark(
+      "aliasing an unknown name marks at edit time",
+      {|theorem t = forall n -> n == n proof alias h = nosuchfact => ? in t|},
+      is_free_hyp,
+    ),
+    /* --- The facts a split's case installs ---------------------------
+       A case body sees what `ProofCheck.check_split` gives it: in an
+       `induction`, an `ih_<var>` per recursive position, and in a
+       `cases`, the case equation. */
+    expects_no_mark(
+      "`ih_rest` is in scope in a recursive case",
+      snoc_citing("ih_rest"),
+      is_free_hyp,
+    ),
+    cites_fact_in_scope("ih_rest", snoc_citing("ih_rest")),
+    expects_mark(
+      "`ih_rest` is not in scope in a base case",
+      {|theorem t = forall xs: [Int] -> xs == xs proof induction xs | [] => from xs do rewrite ih_rest end end | y :: rest => ? end in t|},
+      is_free_hyp,
+    ),
+    expects_no_mark(
+      "`case_eq` is in scope in a `cases` case",
+      snoc_citing(~split="cases", "case_eq"),
+      is_free_hyp,
+    ),
+    cites_fact_in_scope("case_eq", snoc_citing(~split="cases", "case_eq")),
+    expects_mark(
+      "`case_eq` is not in scope in an `induction` case",
+      snoc_citing("case_eq"),
+      is_free_hyp,
+    ),
+    expects_mark(
+      "`ih_rest` is not in scope in a `cases` case",
+      snoc_citing(~split="cases", "ih_rest"),
+      is_free_hyp,
+    ),
+    /* An induction case is about a fresh value in the scrutinee's place,
+       so a fact about the scrutinee is out of scope there. */
+    expects_mark(
+      "an `induction` case can't cite a fact about the scrutinee",
+      {|theorem t = forall xs: [Int] -> xs == [] ==> xs == xs proof assume h = xs == [] => induction xs | [] => from xs do rewrite h end end | y :: rest => ? end in t|},
+      is_free_hyp,
+    ),
+    expects_no_mark(
+      "a `cases` case can cite a fact about the scrutinee",
+      {|theorem t = forall xs: [Int] -> xs == [] ==> xs == xs proof assume h = xs == [] => cases xs | [] => from xs do rewrite h end end | y :: rest => ? end in t|},
+      is_free_hyp,
+    ),
+    expects_no_mark(
+      "an `induction` case can cite a fact that doesn't mention the scrutinee",
+      {|theorem t = forall xs: [Int] -> forall n: Int -> n == 1 ==> xs == xs proof assume h = n == 1 => induction xs | [] => from n do rewrite h end end | y :: rest => ? end in t|},
+      is_free_hyp,
+    ),
+    /* The case equation `xs == y :: xs` would mention the pattern's own
+       `xs`, not the scrutinee, so the checker doesn't install it. */
+    expects_mark(
+      "no `case_eq` when the pattern rebinds the scrutinee",
+      {|theorem t = forall xs: [Int] -> xs == xs proof cases xs | [] => ? | y :: xs => from xs do rewrite case_eq end end end in t|},
+      is_free_hyp,
+    ),
+    /* `generalize x` makes `x` arbitrary again, so the facts about the
+       old `x` leave scope, as in the checker. */
+    expects_mark(
+      "generalize hides the facts about its variable",
+      {|theorem t = forall x: Int -> x > 0 ==> x + 0 == x proof assume h = x > 0 => generalize x => revert h => ? in t|},
+      is_free_hyp,
+    ),
+    expects_mark(
+      "an unknown name in a case still errors",
+      snoc_citing("nosuchfact"),
+      is_free_hyp,
+    ),
+    /* --- Other forms that extend a body's scope ---------------------- */
+    expects_no_mark(
+      "a `have` body sees the hypothesis",
+      {|theorem t = 1 == 1 proof have 2 == 2 proof ? => from 1 do rewrite have end end in t|},
+      is_free_hyp,
+    ),
+    /* The subproof proves the `have`; it can't cite it. */
+    expects_mark(
+      "a `have` subproof doesn't see the hypothesis",
+      {|theorem t = 1 == 1 proof have 2 == 2 proof from 2 do rewrite have end end => ? in t|},
+      is_free_hyp,
+    ),
+    /* `x` is bound by the goal's `fun x ->` around the focused `x + 0`,
+       which the checker brings into the focus body's scope. */
+    expects_no_mark(
+      "a focus body sees a binder its selector names",
+      {|theorem t = (fun x -> x + 0) == (fun x -> x) proof from x + 0 do algebra x end end; ? in 0|},
+      is_free_var,
+    ),
+    expects_mark(
+      "a focus body's binder names don't escape it",
+      {|theorem t = (fun x -> x + 0) == (fun x -> x) proof from x + 0 do algebra x end end; algebra x in 0|},
+      is_free_var,
+    ),
   ],
 );
```

</details>

<details>
<summary><code>test/statics/Test_Statics_Noncomputable.re</code></summary>

<!-- changetour:hunk file="test/statics/Test_Statics_Noncomputable.re" baseBlob="0f433bd6ed89fa250a8865e6e7fe85c877732e82" -->

```diff
@@ -156,12 +156,12 @@ let tests = (
     /* --- `forall` inside a theorem ------------------------------------ */
     expects_no_warning(
       "forall in a theorem statement is quiet",
-      {|theorem t = forall x -> x == x proof ? in 0|},
+      {|theorem t = forall x -> x == x proof from x == x do rewrite refl end end in 0|},
       is_forall_warning,
     ),
     expects_no_errors(
       "forall in a theorem statement is not an error",
-      {|theorem t = forall x -> x == x proof ? in 0|},
+      {|theorem t = forall x -> x == x proof from x == x do rewrite refl end end in 0|},
     ),
     /* The continuation after `in` is ordinary code, so a `forall` there
        still warns even though it sits inside a `theorem` term. */
```

</details>

<details>
<summary><code>test/statics/Test_Statics_Noncomputable.re</code></summary>

<!-- changetour:hunk file="test/statics/Test_Statics_Noncomputable.re" baseBlob="0f433bd6ed89fa250a8865e6e7fe85c877732e82" -->

```diff
@@ -201,6 +201,13 @@ let tests = (
         Alcotest.check(int, src, 1, count(is_forall_warning, s));
       },
     ),
+    /* A `forall` in a proof (here, an `on` target inside an axiom step) is
+       inside the theorem block and must not warn. */
+    expects_no_warning(
+      "forall inside a proof is quiet",
+      {|theorem t = true proof from (forall x -> x == x) do rewrite refl end end in 0|},
+      is_forall_warning,
+    ),
     /* --- stepper editors count as inside a theorem -------------------- */
     expects_no_warning_via(
       statics_stepper,
```

</details>

`ProofStatics.namespace` is the set of theorems a proof can cite, with the captured ones, read off the typing context. The worker has no statics map, so `TheoremNamespace` rebuilds the checker's scope from that namespace and the environment where evaluation reached the theorem.

<details open>
<summary><code>src/language/proof/ProofStatics.re</code> · ProofStatics.re: the theorems a proof can cite, with the captured ones.</summary>

<!-- changetour:hunk file="src/language/proof/ProofStatics.re" summary="ProofStatics.re: the theorems a proof can cite, with the captured ones." baseBlob="e1f68fcd9bf183ac177545e913979f1918c2a94e" -->

```diff
@@ -0,0 +1,96 @@
+open Util;
+
+/* The theorems a theorem's proof can cite: those in scope at it, innermost
+ * first, and which of them are captured, being about a variable the program
+ * has rebound since (as `ProofCtx.of_theorem_ctx` reads a scope), each with
+ * the rebound variables it mentions. The builtin axioms are left out. */
+[@deriving (show({with_path: false}), sexp, yojson)]
+type namespace = {
+  theorems: list(Ctx.theorem_entry),
+  captured: list((Id.t, list(Var.t))),
+};
+
+let empty_namespace = {
+  theorems: [],
+  captured: [],
+};
+
+/* The namespace in the typing context `ctx` of a theorem. */
+let namespace_of_ctx = (ctx: Ctx.t): namespace => {
+  let (_, theorems, captured) =
+    List.fold_left(
+      ~f=
+        ((rebound, theorems, captured), entry: Ctx.entry) =>
+          switch (entry) {
+          | VarEntry({name, _}) => ([name, ...rebound], theorems, captured)
+          | TheoremEntry({prop: Some(prop), id, _} as theorem) =>
+            /* One walk for a theorem that mentions none of them. */
+            let mentioned =
+              Exp.occurs_free_any(rebound, prop)
+                ? List.dedup_and_sort(rebound, ~compare=String.compare)
+                  |> List.filter(~f=x => Exp.occurs_free_any([x], prop))
+                : [];
+            (
+              rebound,
+              [theorem, ...theorems],
+              List.is_empty(mentioned)
+                ? captured : [(id, mentioned), ...captured],
+            );
+          | TheoremEntry({prop: None, _})
+          | ConstructorEntry(_)
+          | TVarEntry(_)
+          | LivelitEntry(_) => (rebound, theorems, captured)
+          },
+      ~init=([], [], []),
+      ctx.entries,
+    );
+  {
+    theorems: List.rev(theorems),
+    captured,
+  };
+};
+
+/* What the proof checker reads from the statics of the program it checks,
+ * by id. The full statics map implements it, and so does the smaller map
+ * the evaluator gets, so the checker runs wherever the evaluator does. */
+type t = {
+  /* The type of an expression or pattern, normalized: the checker has no
+   * typing context to resolve an alias against. */
+  typ: Id.t => option(Typ.t),
+  /* The free variables of an expression. */
+  co_ctx: Id.t => option(CoCtx.t),
+  /* What a case pattern covers. */
+  pat_constraint: Id.t => option(Coverage.Constraint.t),
+  /* The namespace at a theorem's node. */
+  namespace: Id.t => option(namespace),
+};
+
+let empty: t = {
+  typ: _ => None,
+  co_ctx: _ => None,
+  pat_constraint: _ => None,
+  namespace: _ => None,
+};
+
+let of_info_map = (m: StaticsBase.Map.t): t => {
+  typ: id =>
+    switch (StaticsBase.Map.lookup(id, m)) {
+    | Some(InfoExp({ty, ctx, _}))
+    | Some(InfoPat({ty, ctx, _})) => Some(Typ.normalize(ctx, ty))
+    | Some(
+        InfoDrv(_) | InfoTyp(_) | InfoTPat(_) | InfoMod(_) | InfoSig(_) |
+        InfoMPat(_) |
+        InfoProof(_) |
+        Secondary(_),
+      )
+    | None => None
+    },
+  co_ctx: id =>
+    StaticsBase.Map.lookup_exp(id, m)
+    |> Option.map(~f=(info: Info.exp) => info.co_ctx),
+  pat_constraint: id =>
+    StaticsBase.Map.lookup_pat(id, m) |> Option.map(~f=Info.pat_constraint),
+  namespace: id =>
+    StaticsBase.Map.lookup_exp(id, m)
+    |> Option.map(~f=(info: Info.exp) => namespace_of_ctx(info.ctx)),
+};
```

</details>

<details open>
<summary><code>src/language/proof/TheoremNamespace.re</code></summary>

<!-- changetour:hunk file="src/language/proof/TheoremNamespace.re" baseBlob="b183e5b4cff17c5ccda8d0386be9e432f9d4dc9b" -->

```diff
@@ -0,0 +1,19 @@
+/* The scope a theorem's proof is checked in, at the env `env` where
+ * evaluation reached the theorem: the theorems in its namespace and the
+ * builtin axioms. */
+let scope =
+    (~env: Environment.t(Exp.t), namespace: ProofStatics.namespace)
+    : SemanticCtx.t =>
+  SemanticCtx.of_ctx_and_env(
+    ~captured=namespace.captured,
+    {
+      ...Ctx.empty,
+      entries:
+        List.map(~f=entry => Ctx.TheoremEntry(entry), namespace.theorems)
+        @ List.rev_map(
+            ~f=entry => Ctx.TheoremEntry(entry),
+            Statics.initial_theorems,
+          ),
+    },
+    env,
+  );
```

</details>

## From the worker to the editor

Proofs are checked once evaluation completes, in the order evaluation reached the theorems. The worker has no statics, so `EvalInfo` carries what the checker reads, and only for a program that has a theorem: normalized types, pattern coverage and each theorem's namespace. `step` reduces with the stepper's `EvaluatorStep`, passing through auto-hidden steps and variable lookups, so one proof step is one meaningful reduction.

<details open>
<summary><code>src/language/dynamics/EvalInfo.re</code> · EvalInfo carries the proof checker's slice of the statics.</summary>

<!-- changetour:hunk file="src/language/dynamics/EvalInfo.re" summary="EvalInfo carries the proof checker's slice of the statics." baseBlob="703664b247393c5145054235f1155e9668927081" -->

```diff
@@ -22,14 +22,29 @@ type entry = {
   probe_targets,
 };
 
+/* What the proof checker reads, for a program with theorems. Types are
+ * normalized: there is no typing context to resolve an alias against
+ * where the evaluator runs. */
+[@deriving (show({with_path: false}), sexp, yojson)]
+type proofs = {
+  /* Of each expression and pattern. */
+  types: Id.Map.t(Typ.t),
+  /* What each pattern covers. */
+  covers: Id.Map.t(Coverage.Constraint.t),
+  /* The theorems each theorem can cite, by its node's id. */
+  namespaces: Id.Map.t(ProofStatics.namespace),
+};
+
 [@deriving (show({with_path: false}), sexp, yojson)]
 type t = {
   statics: Id.Map.t(entry),
+  proofs: option(proofs),
   targets: Sample.targets /* IDs of expressions/patterns to sample */
 };
 
 let empty: t = {
   statics: Id.Map.empty,
+  proofs: None,
   targets: Sample.no_targets,
 };
 
```

</details>

<details open>
<summary><code>src/language/dynamics/EvalInfo.re</code> · Building that slice, only for a program with a theorem.</summary>

<!-- changetour:hunk file="src/language/dynamics/EvalInfo.re" summary="Building that slice, only for a program with a theorem." baseBlob="703664b247393c5145054235f1155e9668927081" -->

```diff
@@ -56,19 +71,97 @@ let of_targets = (targets: Sample.targets): t => {
 let of_info_map =
     (~probe_all: bool, ~targets: Sample.targets, info_map: StaticsBase.Map.t)
     : t => {
-  statics:
-    Id.Map.filter_map(
-      (_id, info) =>
+  let has_theorem =
+    Id.Map.exists(
+      (_, info) =>
         switch (info) {
-        | Info.InfoExp({elab_term, co_ctx, probe_targets, _}) =>
-          Some({
-            elab_term,
-            co_ctx,
-            probe_targets: probe_all ? ProbeAll : ProbeTargets(probe_targets),
-          })
-        | _ => None
+        | Info.InfoExp({elab_term: {term: Theorem(_), _}, _}) => true
+        | _ => false
         },
       info_map,
-    ),
-  targets,
+    );
+  let proofs = () => {
+    /* Normalizing copies every alias it expands, so equal types are made
+     * one value again, which the worker message then sends once. The
+     * copies keep the alias's ids, so they are equal as values. */
+    let seen = Stdlib.Hashtbl.create(64);
+    let normalize = (ctx, ty) => {
+      let ty = Typ.normalize(ctx, ty);
+      switch (Stdlib.Hashtbl.find_opt(seen, ty)) {
+      | Some(same) => same
+      | None =>
+        Stdlib.Hashtbl.add(seen, ty, ty);
+        ty;
+      };
+    };
+    {
+      types:
+        Id.Map.filter_map(
+          (_, info) =>
+            switch (info) {
+            | Info.InfoExp({ctx, ty, _})
+            | Info.InfoPat({ctx, ty, _}) => Some(normalize(ctx, ty))
+            | _ => None
+            },
+          info_map,
+        ),
+      covers:
+        Id.Map.filter_map(
+          (_, info) =>
+            switch (info) {
+            | Info.InfoPat({constraint_, _}) => Some(constraint_)
+            | _ => None
+            },
+          info_map,
+        ),
+      namespaces:
+        Id.Map.filter_map(
+          (_, info) =>
+            switch (info) {
+            | Info.InfoExp({elab_term: {term: Theorem(_), _}, ctx, _}) =>
+              Some(ProofStatics.namespace_of_ctx(ctx))
+            | _ => None
+            },
+          info_map,
+        ),
+    };
+  };
+  {
+    statics:
+      Id.Map.filter_map(
+        (_id, info) =>
+          switch (info) {
+          | Info.InfoExp({elab_term, co_ctx, probe_targets, _}) =>
+            Some({
+              elab_term,
+              co_ctx,
+              probe_targets:
+                probe_all ? ProbeAll : ProbeTargets(probe_targets),
+            })
+          | _ => None
+          },
+        info_map,
+      ),
+    proofs: has_theorem ? Some(proofs()) : None,
+    targets,
+  };
 };
+
+/* The checker's view of the statics. None for a program without theorems,
+ * where there is nothing to check. */
+let proof_statics = (map: t): option(ProofStatics.t) =>
+  Option.map(
+    ~f=
+      ({types, covers, namespaces}) =>
+        ProofStatics.{
+          typ: id => Id.Map.find_opt(id, types),
+          namespace: id => Id.Map.find_opt(id, namespaces),
+          co_ctx: id =>
+            Option.map(
+              ~f=(entry: entry) => entry.co_ctx,
+              find_opt(id, map),
+            ),
+          pat_constraint: id => Id.Map.find_opt(id, covers),
+        },
+    map.proofs,
+  );
```

</details>

<details open>
<summary><code>src/language/dynamics/Evaluator.re</code> · `Proofs`: checking each theorem the evaluation reached, with `step` as one meaningful reduction.</summary>

<!-- changetour:hunk file="src/language/dynamics/Evaluator.re" summary="`Proofs`: checking each theorem the evaluation reached, with `step` as one meaningful reduction." baseBlob="f0a1c4a697ea4e85eba655bbc60448440063d324" -->

```diff
@@ -92,6 +92,123 @@ let continues_delegation =
     delegations,
   );
 
+/* Checking theorems' proofs. Their `step` steps reduce with the stepper
+ * (`EvaluatorStep`), not with this module's trampoline. */
+module Proofs = {
+  /* The steps a `step` proof step passes through silently. One proof
+   * step is one meaningful reduction, so besides the stepper's auto-hidden
+   * steps it also passes through `VarLookup`s. */
+  let advance_hidden = (~max_steps=?, ~env, e) => {
+    let hidden_step = e =>
+      switch (EvaluatorStep.get_status(~settings=CoreSettings.on, e, env)) {
+      | AutoStep(s) => Some(s)
+      | AvailableSteps([s, ..._])
+          when Poly.equal(EvaluatorStep.get_step_kind(s), VarLookup) =>
+        Some(s)
+      | AvailableSteps(_) => None
+      };
+    let rec advance = (~taken, e) =>
+      switch (hidden_step(e), max_steps) {
+      | (None, _) => Some(([], e))
+      | (Some(_), Some(max)) when taken >= max => None
+      | (Some(s), _) =>
+        switch (EvaluatorStep.take_step(s)) {
+        | Some(next) =>
+          let justification =
+            s |> EvaluatorStep.get_step_kind |> stepper_justification;
+          advance(~taken=taken + 1, next)
+          |> Option.map(~f=((rest, outgoing)) =>
+               ([(e, justification, next), ...rest], outgoing)
+             );
+        | None => Some(([], e))
+        }
+      };
+    advance(~taken=0, e);
+  };
+
+  /* One `step` proof step: the silent steps, the visible step, and the
+   * silent steps after it. */
+  let step: ProofCheck.step_fn =
+    (~env, ~at, e) => {
+      /* Unbounded, so never None. */
+      let advance_hidden = e =>
+        advance_hidden(~env, e) |> Option.value(~default=([], e));
+      let (leading_auto_steps, e) = advance_hidden(e);
+      let visible_step =
+        switch (EvaluatorStep.get_status(~settings=CoreSettings.on, e, env)) {
+        | AvailableSteps(steps) =>
+          switch (at) {
+          | Anywhere => Util.ListUtil.hd_opt(steps)
+          | Root => List.find(~f=EvaluatorStep.is_at_root, steps)
+          }
+        | AutoStep(_) => None
+        };
+      switch (visible_step) {
+      | Some(s) =>
+        switch (EvaluatorStep.take_step(s)) {
+        | Some(next) =>
+          let (trailing_auto_steps, outgoing) = advance_hidden(next);
+          Some(
+            ProofCheck.{
+              auto_incoming:
+                List.map(
+                  ~f=
+                    ((_, justification, output)) => (justification, output),
+                  leading_auto_steps,
+                ),
+              auto_outgoing:
+                List.map(
+                  ~f=((input, justification, _)) => (input, justification),
+                  trailing_auto_steps,
+                ),
+              outgoing,
+            },
+          );
+        | None => None
+        }
+      | None => None
+      };
+    };
+
+  let check_proof =
+      (~statics: ProofStatics.t, ~ctx: SemanticCtx.t, ~goal: Exp.t, proof)
+      : ProofMap.t =>
+    ProofCheck.check(~step, ~statics, ~ctx, Some(goal), proof) |> snd;
+
+  /* A theorem's proof checked in `scope`: the statement's outer `forall`s
+   * are introduced first, so their variables enter the proof's context,
+   * and the proof is checked against the rest, including any `==>`
+   * antecedents (which the proof introduces with `assume`). */
+  let check_theorem =
+      (~statics: ProofStatics.t, ~scope: SemanticCtx.t, ~statement, proof)
+      : ProofMap.t => {
+    let (ctx, goal) = ProofCheck.peel_stmt_binders(scope, statement);
+    check_proof(~statics, ~ctx, ~goal, proof);
+  };
+
+  /* The proofs of the theorems evaluation reached. */
+  let check_theorems =
+      (~statics: ProofStatics.t, ~elaborated: Exp.t, theorems): ProofMap.t =>
+    List.fold_left(
+      ~f=
+        (proof_map, (id, _, env, _)) =>
+          switch (Exp.find_by_id(id, elaborated)) {
+          | Some({term: Theorem(_, statement, proof, _), _}) =>
+            let namespace =
+              statics.namespace(id)
+              |> Option.value(~default=ProofStatics.empty_namespace);
+            let scope = TheoremNamespace.scope(~env, namespace);
+            ProofMap.union(
+              proof_map,
+              check_theorem(~statics, ~scope, ~statement, proof),
+            );
+          | _ => proof_map
+          },
+      ~init=ProofMap.empty,
+      List.rev(theorems),
+    );
+};
+
 let rec evaluate =
         // Constants
         (
```

</details>

<details open>
<summary><code>src/language/dynamics/Evaluator.re</code> · Checking proofs when evaluation completes.</summary>

<!-- changetour:hunk file="src/language/dynamics/Evaluator.re" summary="Checking proofs when evaluation completes." baseBlob="f0a1c4a697ea4e85eba655bbc60448440063d324" -->

```diff
@@ -508,6 +625,36 @@ let completed = (state: EvaluatorState.t): EvaluatorState.t => {
   },
 };
 
+/* The statics to check proofs with: the full map when given, or else what
+ * `eval_info` carries. None when neither has any, and proofs aren't
+ * checked. */
+let proof_statics =
+    (~statics: Statics.Map.t, eval_info: EvalInfo.t): option(ProofStatics.t) =>
+  Id.Map.is_empty(statics)
+    ? EvalInfo.proof_statics(eval_info)
+    : Some(ProofStatics.of_info_map(statics));
+
+/* `completed`, with the proofs of the theorems evaluation reached checked,
+ * in the order it reached them. */
+let completed_with_proofs =
+    (
+      ~proofs: option(ProofStatics.t),
+      elaborated: DHExp.t,
+      state: EvaluatorState.t,
+    )
+    : EvaluatorState.t =>
+  switch (proofs) {
+  | None => completed(state)
+  | Some(statics) =>
+    let proof_map =
+      Proofs.check_theorems(
+        ~statics,
+        ~elaborated,
+        EvaluatorState.get_theorems(state),
+      );
+    completed(EvaluatorState.merge_proof_map(state, proof_map));
+  };
+
 let finish = (~env, e: DHExp.t): Exp.t =>
   e |> Substitution.in_exp(env) |> Exp.replace_all_ids;
 
```

</details>

<details open>
<summary><code>src/language/dynamics/Evaluator.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/Evaluator.re" baseBlob="f0a1c4a697ea4e85eba655bbc60448440063d324" -->

```diff
@@ -582,6 +729,7 @@ let evaluate_and_limit =
       ~step_limit: int,
       ~prev: EvaluatorState.incr_eval=IncrEval.empty,
       ~eval_info: EvalInfo.t=EvalInfo.empty,
+      ~statics: Statics.Map.t=Id.Map.empty,
       ~env,
       ~reuse_map: option(IncrEval.reuse_map)=?,
       ~outbox: option(ref(IncrEval.outbox(EvaluatorState.t)))=?,
```

</details>

<details open>
<summary><code>src/language/dynamics/Evaluator.re</code> · Limited evaluation checks proofs when it completes.</summary>

<!-- changetour:hunk file="src/language/dynamics/Evaluator.re" summary="Limited evaluation checks proofs when it completes." baseBlob="f0a1c4a697ea4e85eba655bbc60448440063d324" -->

```diff
@@ -597,13 +745,22 @@ let evaluate_and_limit =
     )
   ) {
   | SliceDone(x, _) =>
-    LimitedCompleted((finish(~env, x), completed(state^)))
+    LimitedCompleted((
+      finish(~env, x),
+      completed_with_proofs(
+        ~proofs=proof_statics(~statics, eval_info),
+        d,
+        state^,
+      ),
+    ))
   | SliceYielded(_) => StepLimitExceeded
   };
 };
 
 type yielding_evaluation = {
   env: Environment.t(Exp.t),
+  eval_info: EvalInfo.t,
+  elaborated: DHExp.t,
   state: ref(EvaluatorState.t),
   outbox: ref(IncrEval.outbox(EvaluatorState.t)),
   continuation: Trampoline.Yielding.continuation(DHExp.t),
```

</details>

<details open>
<summary><code>src/language/dynamics/Evaluator.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/Evaluator.re" baseBlob="f0a1c4a697ea4e85eba655bbc60448440063d324" -->

```diff
@@ -636,6 +793,8 @@ let start_yielding_evaluation =
     );
   {
     env,
+    eval_info,
+    elaborated: d,
     state,
     outbox,
     continuation: Trampoline.Yielding.start(result),
```

</details>

<details open>
<summary><code>src/language/dynamics/Evaluator.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/Evaluator.re" baseBlob="f0a1c4a697ea4e85eba655bbc60448440063d324" -->

```diff
@@ -657,7 +816,11 @@ let run_yielding_slice =
   | SliceDone(x, _) =>
     EvaluationCompleted((
       finish(~env=evaluation.env, x),
-      completed(evaluation.state^),
+      completed_with_proofs(
+        ~proofs=proof_statics(~statics=Id.Map.empty, evaluation.eval_info),
+        evaluation.elaborated,
+        evaluation.state^,
+      ),
     ))
   | SliceYielded(continuation) =>
     EvaluationYielded({
```

</details>

<details open>
<summary><code>src/language/dynamics/Evaluator.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/Evaluator.re" baseBlob="f0a1c4a697ea4e85eba655bbc60448440063d324" -->

```diff
@@ -712,6 +875,7 @@ let evaluate =
     (
       ~prev: EvaluatorState.incr_eval=IncrEval.empty,
       ~eval_info: EvalInfo.t=EvalInfo.empty,
+      ~statics: Statics.Map.t=Id.Map.empty,
       ~env,
       d: DHExp.t,
     )
```

</details>

<details open>
<summary><code>src/language/dynamics/Evaluator.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/Evaluator.re" baseBlob="f0a1c4a697ea4e85eba655bbc60448440063d324" -->

```diff
@@ -728,5 +892,12 @@ let evaluate =
   /* Must be sequenced before reading `state`: running the trampoline is what
      populates it, and tuple components are evaluated right-to-left. */
   let value = finish(~env, Trampoline.run(result));
-  (value, completed(state^));
+  (
+    value,
+    completed_with_proofs(
+      ~proofs=proof_statics(~statics, eval_info),
+      d,
+      state^,
+    ),
+  );
 };
```

</details>

<details open>
<summary><code>src/language/dynamics/Evaluator.rei</code> · Evaluator.rei documents the incremental evaluator and its new arguments.</summary>

<!-- changetour:hunk file="src/language/dynamics/Evaluator.rei" summary="Evaluator.rei documents the incremental evaluator and its new arguments." baseBlob="99f07c562995059f31d04c91d1553f951f23beaf" -->

```diff
@@ -11,10 +11,23 @@ type limited_result =
   | LimitedCompleted((Exp.t, EvaluatorState.t))
   | StepLimitExceeded;
 
+/* Incremental evaluator. Reuses entries from `prev` for non-deferred
+ * sub-expressions whose elaboration (per `eval_info`) and co-ctx
+ * dependencies are unchanged. The defaults for `prev` and `eval_info`
+ * turn reuse off.
+ *
+ * `eval_info` is a serializable projection of the statics map (see
+ * `EvalInfo.of_info_map`); the full map holds closures and can't cross
+ * postMessage. Once evaluation is done, the proofs of the theorems it
+ * reached are checked, in the order it reached them, with the statics
+ * `eval_info` carries for a program with theorems, or with `statics`,
+ * the full map, when it is given. Each check is cached in the state's
+ * `incr_eval` and reused from `prev`. */
 let evaluate:
   (
     ~prev: EvaluatorState.incr_eval=?,
     ~eval_info: EvalInfo.t=?,
+    ~statics: Statics.Map.t=?,
     ~env: Environment.t(Exp.t),
     Exp.t
   ) =>
```

</details>

<details open>
<summary><code>src/language/dynamics/Evaluator.rei</code></summary>

<!-- changetour:hunk file="src/language/dynamics/Evaluator.rei" baseBlob="99f07c562995059f31d04c91d1553f951f23beaf" -->

```diff
@@ -37,6 +50,7 @@ let evaluate_and_limit:
     ~step_limit: int,
     ~prev: EvaluatorState.incr_eval=?,
     ~eval_info: EvalInfo.t=?,
+    ~statics: Statics.Map.t=?,
     ~env: Environment.t(Exp.t),
     ~reuse_map: IncrEval.reuse_map=?,
     ~outbox: ref(IncrEval.outbox(EvaluatorState.t))=?,
```

</details>

<details open>
<summary><code>src/language/dynamics/Evaluator.rei</code> · The `Proofs` interface.</summary>

<!-- changetour:hunk file="src/language/dynamics/Evaluator.rei" summary="The `Proofs` interface." baseBlob="99f07c562995059f31d04c91d1553f951f23beaf" -->

```diff
@@ -62,3 +76,24 @@ let yielding_step_count: yielding_evaluation => int;
 
 let drain_streaming_outbox:
   yielding_evaluation => IncrEval.outbox(EvaluatorState.t);
+
+/* Checking theorems' proofs. */
+module Proofs: {
+  /* The steps a `step` proof step passes through silently from an
+   * expression (auto-hidden steps and `VarLookup`s), each as (input,
+   * justification, output), and the expression they reach. None if there
+   * are more than `max_steps`. */
+  let advance_hidden:
+    (~max_steps: int=?, ~env: Environment.t(Exp.t), Exp.t) =>
+    option((list((Exp.t, string, Exp.t)), Exp.t));
+
+  /* One `step` proof step: the silent steps, one visible step, and the
+   * silent steps after it. The checker takes its evaluation steps with
+   * this. */
+  let step: ProofCheck.step_fn;
+
+  /* The proof map of `proof` checked against `goal` in `ctx`. */
+  let check_proof:
+    (~statics: ProofStatics.t, ~ctx: SemanticCtx.t, ~goal: Exp.t, Proof.t) =>
+    ProofMap.t;
+};
```

</details>

<details open>
<summary><code>src/CLI/Run.re</code></summary>

<!-- changetour:hunk file="src/CLI/Run.re" baseBlob="09cf3c9aecb81e5a6921dee2b4166612f2c76923" -->

```diff
@@ -11,8 +11,9 @@ let statics_and_elab = (exp: Exp.t): (Statics.Map.t, Exp.t) =>
 let elaborate = (exp: Exp.t): Exp.t => snd(statics_and_elab(exp));
 
 let evaluate = (exp: Exp.t): Exp.t => {
+  let (statics, elab) = statics_and_elab(exp);
   let (result, _) =
-    Evaluator.evaluate(~env=Builtins.env_init, elaborate(exp));
+    Evaluator.evaluate(~statics, ~env=Builtins.env_init, elab);
   result;
 };
 
```

</details>

<details open>
<summary><code>src/language/dynamics/Dynamics.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/Dynamics.re" baseBlob="13c0e7e2dfeddcfb32e62ebbe21947b43f80a034" -->

```diff
@@ -54,4 +54,5 @@ type t = {
   probe_map: Sample.Map.t,
   test_results: TestResults.t,
   theorems: list((Id.t, string, Environment.t(Exp.t), Exp.t)),
+  proof_map: ProofMap.t,
 };
```

</details>

<details open>
<summary><code>src/language/dynamics/state/EvaluatorState.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/state/EvaluatorState.re" baseBlob="a0a3c18a7cda38c9a7bac9c71ff854f9742c6df0" -->

```diff
@@ -40,6 +40,7 @@ type t = {
   obs_trace: list(ObsTrace.event),
   step_count: int,
   incr_eval,
+  proof_map: ProofMap.t /* Incoming/outgoing expressions per proof sub-term id */
 }
 
 // Note[Matt]: There are probably memory improvements to be made here by untying this knot.
```

</details>

<details open>
<summary><code>src/language/dynamics/state/EvaluatorState.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/state/EvaluatorState.re" baseBlob="a0a3c18a7cda38c9a7bac9c71ff854f9742c6df0" -->

```diff
@@ -68,6 +69,7 @@ let empty: t = {
   step_count: 0,
   theorems: [],
   incr_eval: IncrEval.empty,
+  proof_map: ProofMap.empty,
 };
 
 let empty_at = (step_count: int): t => {
```

</details>

<details open>
<summary><code>src/language/dynamics/state/EvaluatorState.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/state/EvaluatorState.re" baseBlob="a0a3c18a7cda38c9a7bac9c71ff854f9742c6df0" -->

```diff
@@ -135,6 +137,7 @@ let append = (base: t, ext: t): t => {
      * carry through. */
     obs_opens: base.obs_opens,
     obs_trace,
+    proof_map: ProofMap.union(base.proof_map, ext.proof_map),
   };
 };
 
```

</details>

<details open>
<summary><code>src/language/dynamics/state/EvaluatorState.re</code> · Reading and merging the proof map.</summary>

<!-- changetour:hunk file="src/language/dynamics/state/EvaluatorState.re" summary="Reading and merging the proof map." baseBlob="a0a3c18a7cda38c9a7bac9c71ff854f9742c6df0" -->

```diff
@@ -178,13 +181,22 @@ let get_probes = ({probes, _}) => probes;
 
 let get_theorems = ({theorems, _}) => theorems;
 
+let get_proof_map = ({proof_map, _}) => proof_map;
+
 let get_incr_eval = ({incr_eval, _}: t) => incr_eval;
 
 let add_incr_entry = (state: t, id: Id.t, entry: IncrEval.entry(t)): t => {
   ...state,
   incr_eval: IncrEval.add_entry(id, entry, state.incr_eval),
 };
 
+let merge_proof_map = ({proof_map, _} as es, pm) => {
+  {
+    ...es,
+    proof_map: ProofMap.union(proof_map, pm),
+  };
+};
+
 let update =
     (
       eval_info: EvalInfo.t,
```

</details>

<details open>
<summary><code>src/language/dynamics/stepper/EvaluatorStep.re</code> · `all_steps` and `is_at_root`, for proof `step`s.</summary>

<!-- changetour:hunk file="src/language/dynamics/stepper/EvaluatorStep.re" summary="`all_steps` and `is_at_root`, for proof `step`s." baseBlob="3543f4f83bd8cbb4f85a45fa454b7ddb6bdfb290" -->

```diff
@@ -428,8 +428,25 @@ let get_status = (~settings: CoreSettings.t, exp, env) => {
   };
 };
 
+let all_steps = (~settings: CoreSettings.t, exp, env) =>
+  decompose(exp, env)
+  |> List.map(~f=x =>
+       snd(should_hide_eval_obj(~settings=settings.evaluation, x))
+     );
+
 let get_step_id = (step: step): Id.t => step.d_loc |> DHExp.rep_id;
 
+let is_at_root = (step: step): bool => {
+  let rec at_root = (ctx: EvalCtx.t) =>
+    switch (ctx) {
+    | Mark => true
+    | Term({term: Parens(ctx) | Asc(ctx, _) | Closure(_, ctx), _}) =>
+      at_root(ctx)
+    | Term(_) => false
+    };
+  at_root(step.ctx);
+};
+
 let get_step_kind = (step: step): step_kind => step.knd;
 
 let take_step = (step: EvalObj.t) => {
```

</details>

<details open>
<summary><code>src/language/dynamics/stepper/EvaluatorStep.rei</code></summary>

<!-- changetour:hunk file="src/language/dynamics/stepper/EvaluatorStep.rei" baseBlob="915b034220abd935066dae4b1a80f367c8f122e3" -->

```diff
@@ -16,6 +16,11 @@ type status =
 let get_status:
   (~settings: CoreSettings.t, Exp.t, Environment.t(Exp.t)) => status;
 
+/* Every step the expression can take, including those `get_status` would
+   take automatically. */
+let all_steps:
+  (~settings: CoreSettings.t, Exp.t, Environment.t(Exp.t)) => list(step);
+
 let refresh_step:
   (~settings: CoreSettings.t, Exp.t, Environment.t(Exp.t), persistent) =>
   option((FilterAction.action, step));
```

</details>

<details open>
<summary><code>src/language/dynamics/stepper/EvaluatorStep.rei</code></summary>

<!-- changetour:hunk file="src/language/dynamics/stepper/EvaluatorStep.rei" baseBlob="915b034220abd935066dae4b1a80f367c8f122e3" -->

```diff
@@ -27,4 +32,8 @@ let take_step: step => option(Exp.t);
 
 let get_step_id: step => Id.t;
 
+/* Whether the step reduces the whole expression it was found in, up to
+   parentheses, ascriptions and closures. */
+let is_at_root: step => bool;
+
 let get_step_kind: step => Transition.step_kind;
```

</details>

<details open>
<summary><code>src/language/dynamics/transition/Transition.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/transition/Transition.re" baseBlob="5342e580e6db05a47510d0eebe136ff5cc4b537a" -->

```diff
@@ -566,7 +566,9 @@ module Transition = (EV: EV_MODE) => {
       let. _ = otherwise(env, d);
       let e' = Substitution.in_exp(env, e);
       /* A theorem is a judgment, not a value, so its name binds nothing
-         in `env`. The statement is recorded as a side effect. */
+         in `env`; citations resolve through the theorem namespace in
+         `Ctx`. The statement is recorded as a side effect for the theorem
+         stepper (`Theorems.re`). */
       Step({
         expr: subst_env(env, d1),
         side_effects: [
```

</details>

`@` now steps by its defining equations when its left side is in constructor form. Without that, `[] @ m` with a quantified `m` would be stuck inside a proof `step`.

<details open>
<summary><code>src/language/dynamics/transition/Transition.re</code> · `@` steps by its defining equations when the right side isn't a literal.</summary>

<!-- changetour:hunk file="src/language/dynamics/transition/Transition.re" summary="`@` steps by its defining equations when the right side isn't a literal." baseBlob="5342e580e6db05a47510d0eebe136ff5cc4b537a" -->

```diff
@@ -1169,14 +1171,49 @@ module Transition = (EV: EV_MODE) => {
         req_final(req(env), d1 => ListConcat1(d1, d2) |> wrap_ctx, d1)
       and. d2' =
         req_final(req(env), d2 => ListConcat2(d1, d2) |> wrap_ctx, d2);
-      let-unbox ds1 = (ListLit, d1');
-      let-unbox ds2 = (ListLit, d2');
-      Step({
-        expr: list_lit(ds1 @ ds2),
-        side_effects: [],
-        kind: ListConcat,
-        is_value: true,
-      });
+      switch (Unboxing.unbox(ListLit, d1'), Unboxing.unbox(ListLit, d2')) {
+      /* Ground fast path: both sides are known-length literals, so a single
+         step concatenates them into one literal. */
+      | (Matches(ds1), Matches(ds2)) =>
+        Step({
+          expr: list_lit(ds1 @ ds2),
+          side_effects: [],
+          kind: ListConcat,
+          is_value: true,
+        })
+      /* Otherwise use the defining equations of @, which only need the
+         left side in constructor form:
+           [] @ ys        -->  ys
+           (x :: xs) @ ys -->  x :: (xs @ ys)
+         so @ steps when the right side or the cons tail is only final,
+         e.g. a quantified variable in a proof. There is no right-unit
+         rule: `m @ []` needs induction, so it stays stuck. */
+      | _ =>
+        switch (Unboxing.unbox(ListLitn(0), d1')) {
+        | Matches(_) =>
+          Step({
+            expr: d2',
+            side_effects: [],
+            kind: ListConcat,
+            is_value: false,
+          })
+        | DoesNotMatch
+        | IndetMatch =>
+          switch (Unboxing.unbox(Cons, d1')) {
+          | Matches((x, xs)) =>
+            Step({
+              expr: cons(x, list_concat(xs, d2')),
+              side_effects: [],
+              kind: ListConcat,
+              is_value: false,
+            })
+          /* Left side is not a list constructor (a variable or a hole): no
+             defining equation applies. */
+          | DoesNotMatch
+          | IndetMatch => Indet
+          }
+        }
+      };
     | ListLit(ds) =>
       let. _ = otherwise(env, ds => ListLit(ds) |> rewrap)
       and. _ =
```

</details>

Incremental evaluation and `EvalResult` both compare programs while ignoring ids. A checked theorem is keyed by its id, so text pasted over a theorem would keep stale results. Both now treat a theorem whose ids changed as new.

<details open>
<summary><code>src/language/dynamics/IncrEval.re</code> · A theorem's header and ids, which incremental reuse compares.</summary>

<!-- changetour:hunk file="src/language/dynamics/IncrEval.re" summary="A theorem's header and ids, which incremental reuse compares." baseBlob="5d40da0fa18da080be65b18d788743475c959b6d" -->

```diff
@@ -325,6 +325,56 @@ let update_maps_after_binding =
   with_pat_provenance(~source_id, ~flag, pat, reuse_map);
 };
 
+/* Every id in `e`, in a fixed order. */
+let ids_of = (e: Exp.t): list(Id.t) => {
+  let acc = ref([]);
+  let f = (continue, t: IdTagged.t(_)) => {
+    acc := [IdTagged.rep_id(t), ...acc^];
+    continue(t);
+  };
+  let _: Exp.t =
+    Exp.map_term(
+      ~f_exp=f,
+      ~f_pat=f,
+      ~f_typ=f,
+      ~f_tpat=f,
+      ~f_rul=f,
+      ~f_proof=f,
+      e,
+    );
+  acc^;
+};
+
+/* A theorem without its body, which holds every later theorem: what its
+ * proof's check depends on, and is keyed by. */
+let theorem_header = (theorem: Exp.t): Exp.t =>
+  switch (theorem.term) {
+  | Theorem(p, goal, proof, _) => {
+      ...theorem,
+      term: Theorem(p, goal, proof, Exp.temp(EmptyHole)),
+    }
+  | _ => theorem
+  };
+
+/* The ids of each theorem in `e`, its body left to the theorems in it, in
+ * a fixed order. */
+let theorem_ids = (e: Exp.t): list(list(Id.t)) => {
+  let acc = ref([]);
+  let _: Exp.t =
+    Exp.map_term(
+      ~f_exp=
+        (continue, e: Exp.t) => {
+          switch (e.term) {
+          | Theorem(_) => acc := [ids_of(theorem_header(e)), ...acc^]
+          | _ => ()
+          };
+          continue(e);
+        },
+      e,
+    );
+  acc^;
+};
+
 let reuse_check =
     (
       ~call_stack: CallStack.t,
```

</details>

<details open>
<summary><code>src/language/dynamics/IncrEval.re</code> · Incremental reuse requires the same theorem nodes.</summary>

<!-- changetour:hunk file="src/language/dynamics/IncrEval.re" summary="Incremental reuse requires the same theorem nodes." baseBlob="5d40da0fa18da080be65b18d788743475c959b6d" -->

```diff
@@ -360,6 +410,22 @@ let reuse_check =
        );
   let* () = OptUtil.some_if(elab_same, ());
 
+  /* fast_equal ignores ids too, and a reused node replays the theorems it
+     reached by the ids they had, which their proofs are checked and shown
+     by. An edit can re-create a theorem under a node that keeps its id (a
+     paste, an agent's rewrite), so the node's theorems must be the same
+     nodes. A program without theorems has none to compare. */
+  let* () =
+    OptUtil.some_if(
+      Option.is_none(eval_info.proofs)
+      || List.equal(
+           List.equal(Id.equal),
+           theorem_ids(entry.prev_elab),
+           theorem_ids(info.elab_term),
+         ),
+      (),
+    );
+
   let* () =
     OptUtil.some_if(
       EvalInfo.equal_probe_targets(
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="e351fc0331313d287268fa03d4c3f9c470f21a52" -->

```diff
@@ -30,6 +30,7 @@ module Model = {
     streaming_state: Calc.saved(option(EvaluatorState.t)),
     pending_eval_ids: list(Id.t),
     display,
+    theorems: Theorems.Model.t,
     /* Bumped whenever an input of evaluation (elab, settings, targets)
      * changes. Worker replies carry the generation of their request, and
      * replies to an older request are refused. */
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="e351fc0331313d287268fa03d4c3f9c470f21a52" -->

```diff
@@ -48,6 +49,7 @@ module Model = {
     streaming_state: Calc.Pending,
     pending_eval_ids: [],
     display: Evaluation(Calc.Pending),
+    theorems: Theorems.Model.init,
     request_gen: 0,
   };
 
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · A program with re-created theorems counts as changed.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="A program with re-created theorems counts as changed." baseBlob="e351fc0331313d287268fa03d4c3f9c470f21a52" -->

```diff
@@ -197,15 +205,33 @@ module Update = {
           streaming_state,
           pending_eval_ids,
           display,
+          theorems,
           request_gen,
         }: Model.t,
       ) => {
     // Check whether settings / elab / targets have changed
     let settings =
       cached_settings
       |> Calc.set(settings, ~eq=CoreSettings.eq_ignoring_stepper_modals);
+    /* A program that reads the same is the same, but for its theorems:
+     * what evaluation found for them (their checks, and the theorems
+     * themselves) is kept by their ids, which an edit can change and
+     * leave the text as it was (the same text pasted over a theorem, an
+     * agent's rewrite). Those theorems are new, and are evaluated again. */
     let elab =
-      Calc.set(~eq=Exp.fast_equal_with_lexemes, statics.elaborated, elab);
+      Calc.set(
+        ~eq=
+          (a, b) =>
+            phys_equal(a, b)
+            || Exp.fast_equal_with_lexemes(a, b)
+            && List.equal(
+                 List.equal(Id.equal),
+                 IncrEval.theorem_ids(a),
+                 IncrEval.theorem_ids(b),
+               ),
+        statics.elaborated,
+        elab,
+      );
     let targets =
       Calc.set(
         ~eq=Id.Map.equal(Sample.equal_capture_spec),
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="e351fc0331313d287268fa03d4c3f9c470f21a52" -->

```diff
@@ -342,6 +368,7 @@ module Update = {
         test_results:
           state |> EvaluatorState.get_tests |> TestResults.mk_results,
         theorems: state |> EvaluatorState.get_theorems,
+        proof_map: state |> EvaluatorState.get_proof_map,
       };
     let dynamics =
       dynamics
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="e351fc0331313d287268fa03d4c3f9c470f21a52" -->

```diff
@@ -422,6 +449,18 @@ module Update = {
         |> (x => Model.Evaluation(x));
       };
 
+    // HACK[Matt]: say that statics is updated iff dynamics is updated
+    let statics: Calc.t('a) =
+      switch (dynamics) {
+      | NewValue(_) => NewValue(statics)
+      | OldValue(_) => OldValue(statics)
+      };
+
+    let theorems =
+      Calc.get_value(settings).dynamics
+        ? theorems |> Theorems.Update.calculate(~statics, ~dynamics)
+        : theorems;
+
     (
       {
         cached_settings: settings |> Calc.save,
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="e351fc0331313d287268fa03d4c3f9c470f21a52" -->

```diff
@@ -435,6 +474,7 @@ module Update = {
         streaming_state: streaming_state |> Calc.save,
         pending_eval_ids,
         display,
+        theorems,
         request_gen,
       }: Model.t
     );
```

</details>

In the editor, a cell's proof map flows to the code view, which draws proof marks as errors. It also flows to the cursor inspector, which shows a step's incoming and outgoing goals under its highest-priority mark. The theorem list comes back with each theorem's status, and the theorem exercise gets its score back.

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="e351fc0331313d287268fa03d4c3f9c470f21a52" -->

```diff
@@ -80,6 +82,12 @@ module Model = {
   let pending_eval_ids = (model: t): list(Id.t) =>
     eval_is_pending(model) ? model.pending_eval_ids : [];
 
+  /* Proof-check results for this cell, from its last completed evaluation
+   * (empty until then, or if the cell contains no theorems). Consumed by
+   * the cursor inspector to show incoming/outgoing expressions on proof
+   * sub-terms. */
+  let proof_map = (model: t): ProofMap.t => model.theorems.proof_map;
+
   let request_gen = (model: t): int => model.request_gen;
 
   let get_elaboration = (model: t): option(Exp.t) =>
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="e351fc0331313d287268fa03d4c3f9c470f21a52" -->

```diff
@@ -643,7 +683,12 @@ module View = {
           ]
         | None => []
         };
-      (result, test_overlay);
+      let theorems =
+        result_kind == `NoTheorems ? [] : Theorems.View.view(model.theorems);
+      let theorems =
+        List.is_empty(theorems)
+          ? [] : [WebUtil.div_c("theorems", theorems)];
+      (result @ theorems, test_overlay);
 
     // Just showing elaboration because evaluation is off:
     | `EvalResults
```

</details>

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code> · Theorems.re: the theorem list with each proof's status, and the exercise score.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" summary="Theorems.re: the theorem list with each proof's status, and the exercise score." baseBlob="64602369dcccf6d9d7169d5a6b53d54272df0e64" -->

```diff
@@ -0,0 +1,136 @@
+open Util;
+open Language;
+open Poly;
+
+/* The theorems of a cell, each with its proof's status. The theorems and
+ * their proof map come from the last completed evaluation. */
+
+/* This file follows conventions in [docs/ui-architecture.md] */
+
+module Model = {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type theorem = {
+    name: string,
+    /* The proof as written; a hole when there is none. */
+    proof: Proof.t,
+  };
+
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = {
+    /* In program order. */
+    thms: list(Id.t),
+    thm_map: Id.Map.t(theorem),
+    /* The cell's ProofMap, shared by all its theorems. */
+    proof_map: ProofMap.t,
+  };
+
+  let init = {
+    thms: [],
+    thm_map: Id.Map.empty,
+    proof_map: ProofMap.empty,
+  };
+
+  let theorems = (model: t): list((Id.t, theorem)) =>
+    List.filter_map(
+      ~f=
+        id =>
+          Id.Map.find_opt(id, model.thm_map) |> Option.map(~f=t => (id, t)),
+      model.thms,
+    );
+
+  let get_score = (model: t): option((float, float)) => {
+    let thms = theorems(model);
+    /* Only a proof with nothing unproven scores. */
+    let proven =
+      List.filter(
+        ~f=
+          ((_, thm)) =>
+            Obligations.Status.of_proof(model.proof_map, thm.proof) == Proven,
+        thms,
+      );
+    Some((
+      float_of_int(List.length(proven)),
+      float_of_int(List.length(thms)),
+    ));
+  };
+};
+
+module Update = {
+  let calculate =
+      /* The cell's current statics. */
+      (
+        ~statics: Calc.t(Haz3lcore.CachedStatics.t),
+        ~dynamics: Calc.t(option(Dynamics.t)),
+        model: Model.t,
+      )
+      : Model.t =>
+    switch (statics, dynamics) {
+    | (OldValue(_), OldValue(_)) => model
+    | _ =>
+      switch (Calc.get_value(dynamics)) {
+      | None => Model.init
+      | Some(dynamics) =>
+        let info_map = Calc.get_value(statics).info_map;
+        let theorem = ((id, name, _, _)) => {
+          let proof =
+            switch (
+              Statics.Map.lookup_exp(id, info_map)
+              |> Option.map(~f=(info: Info.exp) =>
+                   Exp.term_of(info.user_term)
+                 )
+            ) {
+            | Some(Theorem(_, _, proof, _)) => proof
+            | _ => Proof.fresh(EmptyHole)
+            };
+          (
+            id,
+            Model.{
+              name,
+              proof,
+            },
+          );
+        };
+        let theorems = List.rev_map(~f=theorem, dynamics.theorems);
+        {
+          thms: List.map(~f=fst, theorems),
+          thm_map: Id.Map.of_list(theorems),
+          proof_map: dynamics.proof_map,
+        };
+      }
+    };
+};
+
+module View = {
+  open WebUtil;
+
+  let view = (model: Model.t) => {
+    let theorem = ((id, {name, proof}: Model.theorem)) => {
+      let status = Obligations.Status.of_proof(model.proof_map, proof);
+      Node.div(
+        ~attrs=[
+          Attr.id("theorem-" ++ Id.to_string(id)),
+          Attr.classes(["theorem"]),
+        ],
+        [
+          div_c(
+            "theorem-header",
+            [
+              Node.strong([Node.text("Proof of theorem ")]),
+              Node.text(name),
+              Node.div(
+                ~attrs=[
+                  Attr.classes([
+                    "theorem-status",
+                    Obligations.Status.class_(status),
+                  ]),
+                ],
+                [Node.text(Obligations.Status.label(status))],
+              ),
+            ],
+          ),
+        ],
+      );
+    };
+    List.map(~f=theorem, Model.theorems(model));
+  };
+};
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/Obligations.re</code> · Obligations.re: a theorem's status from its obligations.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/Obligations.re" summary="Obligations.re: a theorem's status from its obligations." baseBlob="704253e17fb1f9a06cb36bb335f2b6f9416457ea" -->

```diff
@@ -0,0 +1,32 @@
+open Language;
+
+/* A theorem's obligations, as its header and its side-condition circles
+ * show them: the status they give the theorem. */
+
+module Status = {
+  /* What a theorem's header says. */
+  type t =
+    | Proven
+    | Incomplete;
+
+  let of_proof = (pm: ProofMap.t, proof: Proof.t): t =>
+    switch (ProofMap.full_status_of_proof(pm, proof)) {
+    | Proven => Proven
+    | Refuted
+    | ProvenModulo(_)
+    | Incomplete => Incomplete
+    };
+
+  let label = (status: t): string =>
+    switch (status) {
+    | Proven => "proven"
+    | Incomplete => "incomplete"
+    };
+
+  /* Class suffixes are kept in sync with theorems.css. */
+  let class_ = (status: t): string =>
+    switch (status) {
+    | Proven => "true"
+    | Incomplete => "unknown"
+    };
+};
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/ProofMarkView.re</code> · ProofMarkView.re: proof marks as messages.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/ProofMarkView.re" summary="ProofMarkView.re: proof marks as messages." baseBlob="9a089f8c5ca0dbda77243c1ed2454be1a906c37c" -->

```diff
@@ -0,0 +1,120 @@
+open Virtual_dom.Vdom;
+open Node;
+open Util.WebUtil;
+open Util;
+open Language;
+
+/* Proof-check marks (ProofMark.t) as messages, for the cursor
+   inspector. */
+
+/* How the prover's read-only views show expressions: inline, with the
+ * user's display settings. A read-only view draws no projectors, so a
+ * folded function shows as its name rather than as a fold, and tables
+ * print as code. */
+let code_view_settings =
+    (settings: CoreSettings.t): Haz3lcore.ExpToSegment.Settings.t => {
+  ...
+    Haz3lcore.ExpToSegment.Settings.of_core(
+      ~inline=true,
+      ~fold_fn_bodies=settings.evaluation.show_fn_bodies ? `NoFold : `Text,
+      settings,
+    ),
+  project_tables: false,
+};
+
+let view_exp = (~globals, exp: Exp.t) =>
+  div(
+    ~attrs=[clss(["code-box-container"])],
+    [
+      CodeViewable.view_exp(
+        ~globals,
+        ~settings=code_view_settings(globals.settings.core),
+        exp,
+      ),
+    ],
+  );
+
+let message = (~globals, m: ProofMark.t): list(Node.t) => {
+  let view_exp_box = view_exp(~globals);
+  switch (m) {
+  | MissingIncoming => [
+      text("No incoming goal to act on (an earlier step failed)."),
+    ]
+  | MalformedProofTerm => [
+      text("This step contains text that isn't a valid proof step."),
+    ]
+  | MalformedEqualityName => [
+      text("Expected an equality name (a variable referring to an axiom)."),
+    ]
+  | UnknownEquality(name) => [text("Unknown equality \"" ++ name ++ "\".")]
+  | CitesCaptured({theorem, rebound}) =>
+    let quote = x => "`" ++ x ++ "`";
+    [
+      text(
+        switch (rebound) {
+        | [x] =>
+          quote(theorem)
+          ++ " is about an earlier "
+          ++ quote(x)
+          ++ "; "
+          ++ quote(x)
+          ++ " has been rebound since "
+          ++ quote(theorem)
+          ++ " was stated."
+        | _ =>
+          quote(theorem)
+          ++ " is about earlier "
+          ++ String.concat(~sep=", ", List.map(~f=quote, rebound))
+          ++ "; they have been rebound since "
+          ++ quote(theorem)
+          ++ " was stated."
+        },
+      ),
+    ];
+  | RuleDoesNotApply({equality, direction}) => [
+      text(
+        "Equality \""
+        ++ equality
+        ++ "\" doesn't apply in the "
+        ++ (
+          switch ((direction: Direction.t)) {
+          | Left => "left"
+          | Right => "right"
+          }
+        )
+        ++ " direction here.",
+      ),
+    ]
+  | UnderdeterminedInstantiation({equality}) => [
+      text(
+        "Rule \""
+        ++ equality
+        ++ "\" matched, but quantified variables remain undetermined; supply an explicit instantiation.",
+      ),
+    ]
+  | PatternNotFound({selector, ordinal: 1}) => [
+      text("Could not find "),
+      view_exp_box(selector),
+      text(" in the goal."),
+    ]
+  | PatternNotFound({selector, ordinal}) => [
+      text("Could not find occurrence " ++ string_of_int(ordinal) ++ " of "),
+      view_exp_box(selector),
+      text(" in the goal."),
+    ]
+  | NothingToStep => [
+      text(
+        "Nothing to evaluate at the root of the goal. Focus on a subterm with `from`.",
+      ),
+    ]
+  | ExpectedForallGoal => [text("Expected a `forall` goal here.")]
+  | BinderCaptures({var}) => [
+      text(
+        "`" ++ var ++ "` is already used in the goal. Choose another name.",
+      ),
+    ]
+  | UnknownInstantiationVar({equality, var}) => [
+      text("`" ++ var ++ "` is not a binder of `" ++ equality ++ "`."),
+    ]
+  };
+};
```

</details>

<details open>
<summary><code>src/web/app/Cursor.re</code></summary>

<!-- changetour:hunk file="src/web/app/Cursor.re" baseBlob="9694a624c910ae2a640ccef2c895026d55e4c20f" -->

```diff
@@ -17,6 +17,10 @@ type cursor('update) = {
   error_ids: list(Util.Id.t),
   /* Context-sensitive actions for command palette and keyboard shortcuts */
   contextual_actions: list(ContextualAction.t),
+  /* Proof check results, keyed by proof sub-term id. Used by the cursor
+   * inspector to show incoming/outgoing expressions for proof terms.
+   * Defaults to empty when no evaluation has been run yet. */
+  proof_map: Language.ProofMap.t,
 };
 
 let map = (f: 'a => 'b, cursor) => {
```

</details>

<details open>
<summary><code>src/web/app/Cursor.re</code></summary>

<!-- changetour:hunk file="src/web/app/Cursor.re" baseBlob="9694a624c910ae2a640ccef2c895026d55e4c20f" -->

```diff
@@ -48,11 +52,17 @@ let empty = {
   redo_action: None,
   error_ids: [],
   contextual_actions: [],
+  proof_map: Language.ProofMap.empty,
 };
 
 let with_actions = (actions: list(ContextualAction.t), cursor) => {
   ...cursor,
   contextual_actions: cursor.contextual_actions @ actions,
 };
 
+let with_proof_map = (proof_map: Language.ProofMap.t, cursor) => {
+  ...cursor,
+  proof_map,
+};
+
 let (let+) = (cursor, f) => map(f, cursor);
```

</details>

<details open>
<summary><code>src/web/app/Page.re</code></summary>

<!-- changetour:hunk file="src/web/app/Page.re" baseBlob="e82b1db14a5696d2d0b26240c6151a15876a103f" -->

```diff
@@ -1017,7 +1017,11 @@ module View = {
       ),
       sidebar,
       bottom_bar,
-      ContextInspector.view(~globals, cursor.info),
+      ContextInspector.view(
+        ~globals,
+        ~proof_map=cursor.proof_map,
+        cursor.info,
+      ),
       HoverRuleSpec.view(~globals),
     ];
   };
```

</details>

<details open>
<summary><code>src/web/app/editors/cell/CellEditor.re</code> · Cursor info carries the cell's proof map.</summary>

<!-- changetour:hunk file="src/web/app/editors/cell/CellEditor.re" summary="Cursor info carries the cell's proof map." baseBlob="06893600938a29dedcb5e9f50b081b45b168cd25" -->

```diff
@@ -187,22 +187,25 @@ module Selection = {
   let get_cursor_info =
       (~inject: Update.t => Ui_effect.t(unit), ~selection, model: Model.t)
       : cursor(Update.t) => {
+    let proof_map = EvalResult.Model.proof_map(model.result);
     switch (selection) {
     | MainEditor =>
       let+ ci =
         CodeEditable.Selection.get_cursor_info(
           ~inject=a => inject(MainEditor(a)),
           ~selection=(),
           model.editor,
-        );
+        )
+        |> Cursor.with_proof_map(proof_map);
       Update.MainEditor(ci);
     | Result(selection) =>
       let+ ci =
         EvalResult.Selection.get_cursor_info(
           ~inject=a => inject(ResultAction(a)),
           ~selection,
           model.result,
-        );
+        )
+        |> Cursor.with_proof_map(proof_map);
       Update.ResultAction(ci);
     };
   };
```

</details>

<details open>
<summary><code>src/web/app/editors/cell/CellEditor.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/cell/CellEditor.re" baseBlob="06893600938a29dedcb5e9f50b081b45b168cd25" -->

```diff
@@ -289,6 +292,7 @@ module View = {
         ~predicted_reuse=EvalResult.Model.predicted_reuse(model.result),
         ~pending_eval_ids=EvalResult.Model.pending_eval_ids(model.result),
         ~show_active_eval=EvalResult.Model.eval_is_pending(model.result),
+        ~proof_map=EvalResult.Model.proof_map(model.result),
         model.editor,
       );
     div(
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="99bb30c73357214ced147055a1426272cdc94a56" -->

```diff
@@ -541,6 +541,7 @@ module View = {
         ~predicted_reuse: option(Language.EvaluatorState.incr_eval)=?,
         ~pending_eval_ids: list(Id.t)=[],
         ~show_active_eval: bool=false,
+        ~proof_map: Language.ProofMap.t=Language.ProofMap.empty,
         ~expand_selection=?,
         model: Model.t,
       ) => {
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="99bb30c73357214ced147055a1426272cdc94a56" -->

```diff
@@ -784,7 +785,13 @@ module View = {
       @ projectors
       @ refractors_model;
     let code_view =
-      CodeWithStatics.View.view(~globals, ~overlays, ~cull, model);
+      CodeWithStatics.View.view(
+        ~globals,
+        ~overlays,
+        ~cull,
+        ~proof_map,
+        model,
+      );
 
     let loc = (e: Pointer.Event.t) =>
       FontMetrics.get_goal(
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeViewable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeViewable.re" baseBlob="16e468e414f1aa37aa501dceaefc56bb385b9f04" -->

```diff
@@ -51,3 +51,6 @@ let view_typ = (~globals: Globals.t, ~settings, typ: Language.Typ.t) =>
 
 let view_any = (~globals: Globals.t, ~settings, any: Language.Any.t) =>
   any |> ExpToSegment.any_to_segment(~settings) |> view_segment(~globals);
+
+let view_exp = (~globals: Globals.t, ~settings, exp: Language.Exp.t) =>
+  exp |> ExpToSegment.exp_to_segment(~settings) |> view_segment(~globals);
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeWithStatics.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeWithStatics.re" baseBlob="d1e63d57c969a50f6461d3c9bc3efdd45611f9b5" -->

```diff
@@ -82,6 +82,7 @@ module Model = {
     redo_action: None,
     error_ids: model.statics.error_ids,
     contextual_actions: [],
+    proof_map: Language.ProofMap.empty,
   };
 
   [@deriving (show({with_path: false}), sexp, yojson)]
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeWithStatics.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeWithStatics.re" baseBlob="d1e63d57c969a50f6461d3c9bc3efdd45611f9b5" -->

```diff
@@ -258,7 +259,13 @@ module View = {
   type event;
 
   let view =
-      (~globals, ~overlays: list(Node.t)=[], ~cull=false, model: Model.t) => {
+      (
+        ~globals,
+        ~overlays: list(Node.t)=[],
+        ~cull=false,
+        ~proof_map: Language.ProofMap.t=Language.ProofMap.empty,
+        model: Model.t,
+      ) => {
     let {
       editor:
         {
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeWithStatics.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeWithStatics.re" baseBlob="d1e63d57c969a50f6461d3c9bc3efdd45611f9b5" -->

```diff
@@ -293,14 +300,19 @@ module View = {
       );
     /* shared by the error and warning arms */
     let completion = Arms.lazy_completion(z);
+    /* Union proof-mark ids into the red-shard overlay. Proof-check marks
+     * are produced at evaluation time (see src/language/proof/ProofCheck.re
+     * and ProofMark.t) and flow in here via CodeEditable → CellEditor,
+     * which reads them from the EvalResult's proof_map. */
+    let proof_error_ids = Language.ProofMap.error_ids(proof_map);
     let error_decos =
       Arms.Errors.of_ids(
         ~refine_sort,
         ~simple_indication=globals.settings.simple_indication,
         ~font_metrics=globals.font_metrics,
         ~syntax=model.editor.syntax,
         ~completion,
-        model.statics.error_ids,
+        model.statics.error_ids @ proof_error_ids,
       );
     let warning_ids =
       globals.settings.core.display_warnings ? model.statics.warning_ids : [];
```

</details>

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code> · A proof step with marks styles the inspector header as an error.</summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" summary="A proof step with marks styles the inspector header as an error." baseBlob="24cd784b9bf1a9348a059e9dc07199396ba04cbf" -->

```diff
@@ -55,7 +55,21 @@ let ctx_toggle = (~globals: Globals.t): Node.t =>
     //[text("Γ")],
   );
 
-let term_view = (~globals: Globals.t, ~force_error=false, ci) => {
+/* A proof step with checker marks is styled like a term with a type
+ * error. */
+let has_proof_error = (ci: Info.t, proof_map: ProofMap.t): bool =>
+  switch (ci) {
+  | InfoProof(info) => ProofMap.marks_of(info.id, proof_map) != []
+  | _ => false
+  };
+
+let term_view =
+    (
+      ~globals: Globals.t,
+      ~force_error=false,
+      ~proof_map: ProofMap.t=ProofMap.empty,
+      ci,
+    ) => {
   /* Drv(_) sorts have verbose type-level names like "DrvJdmt"/"DrvProp"
      via Sort.to_string (needed for pretty-printing `DrvQuoteTy`). For the
      inspector header we prefer the terse form ("Jdmt", "Prop", ...),
```

</details>

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code> · The header's error state includes proof marks.</summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" summary="The header's error state includes proof marks." baseBlob="24cd784b9bf1a9348a059e9dc07199396ba04cbf" -->

```diff
@@ -70,20 +84,21 @@ let term_view = (~globals: Globals.t, ~force_error=false, ci) => {
         }
       );
   let sort_class = Info.is_label(ci) ? "Label" : ci |> Info.class_of;
+  let is_err = Info.is_error(ci) || has_proof_error(ci, proof_map);
   div(
     ~attrs=[
       clss(
         ["ci-header", sort_class]
         @ (
-          force_error || Info.is_error(ci)
+          force_error || is_err
             ? [errc]
             : Info.is_warning(ci) && globals.settings.core.display_warnings
                 ? [warnc] : [okc]
         ),
       ),
     ],
-    [
-      ctx_toggle(~globals),
+    [ctx_toggle(~globals)]
+    @ [
       div(~attrs=[clss(["term-tag"])], [text(sort_text)]),
       div(~attrs=[clss(["divider"])], [text("/")]),
       cls_view(ci),
```

</details>

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code> · The inspector shares the prover's code-view settings.</summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" summary="The inspector shares the prover's code-view settings." baseBlob="24cd784b9bf1a9348a059e9dc07199396ba04cbf" -->

```diff
@@ -100,30 +115,20 @@ let elements_noun: Cls.t => string =
   | Exp(BinOp(Poly(_))) => "Operands"
   | _ => "Sub-expressions";
 
-let code_view_settings: Haz3lcore.ExpToSegment.Settings.t = {
-  secondary: AutoFormat,
-  parenthesization: Defensive,
-  label_format: QuoteWhenNecessary,
-  inline: true,
-  fold_case_clauses: false,
-  fold_fn_bodies: `NoFold,
-  hide_fixpoints: false,
-  show_ascriptions: true,
-  show_filters: false,
-  show_unknown_as_hole: true,
-  use_literal_lexemes: false,
-  hole_tiles: false,
-  project_tables: false,
-};
-
 let view_any = (~globals, any: Any.t) =>
   any
-  |> CodeViewable.view_any(~globals, ~settings=code_view_settings)
+  |> CodeViewable.view_any(
+       ~globals,
+       ~settings=ProofMarkView.code_view_settings(globals.settings.core),
+     )
   |> code_box_container;
 
 let view_type = (~globals, typ: Typ.t) =>
   typ
-  |> CodeViewable.view_typ(~globals, ~settings=code_view_settings)
+  |> CodeViewable.view_typ(
+       ~globals,
+       ~settings=ProofMarkView.code_view_settings(globals.settings.core),
+     )
   |> code_box_container;
 
 let core_mark_err_view =
```

</details>

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code> · The inspector's proof view: incoming and outgoing goals under the top mark.</summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" summary="The inspector's proof view: incoming and outgoing goals under the top mark." baseBlob="24cd784b9bf1a9348a059e9dc07199396ba04cbf" -->

```diff
@@ -1086,14 +1102,45 @@ let tpat_view =
   };
 };
 
-let view_of_info = (~globals, ci): list(Node.t) => {
-  let wrapper = status_view => [term_view(~globals, ci), status_view];
+/* A proof step's goal coming in and going out, where an expression shows
+ * its type, under the highest-priority mark the checker recorded there. */
+let proof_view = (~globals, ~proof_map: ProofMap.t, info: Info.proof) => {
+  let view_exp_box = ProofMarkView.view_exp(~globals);
+  let opt_exp = (label: string, e: option(Exp.t)): list(Node.t) =>
+    switch (e) {
+    | Some(e) => [text(label), view_exp_box(e)]
+    | None => [text(label), text("—")]
+    };
+  switch (ProofMap.lookup(info.id, proof_map)) {
+  | Some({
+      incoming,
+      auto_incoming: _,
+      auto_outgoing: _,
+      outgoing,
+      marks,
+      obligations: _,
+      ctx: _,
+    }) =>
+    let body = opt_exp("in:", incoming) @ opt_exp("out:", outgoing);
+    switch (ProofMark.highest(marks)) {
+    | Some(m) => div_err(ProofMarkView.message(~globals, m) @ body)
+    | None => div_ok(body)
+    };
+  | None => div_ok([text(info.cls |> Cls.show)])
+  };
+};
+
+let view_of_info = (~globals, ~proof_map: ProofMap.t, ci): list(Node.t) => {
+  let wrapper = status_view => [
+    term_view(~globals, ~proof_map, ci),
+    status_view,
+  ];
   switch (ci) {
   | Secondary(_) => wrapper(div([]))
   | InfoMod({cls, _}) => wrapper(div_ok([text(cls |> Cls.show)]))
   | InfoSig({cls, _}) => wrapper(div_ok([text(cls |> Cls.show)]))
   | InfoMPat({cls, _}) => wrapper(div_ok([text(cls |> Cls.show)]))
-  | InfoProof({cls, _}) => wrapper(div_ok([text(cls |> Cls.show)]))
+  | InfoProof(info) => wrapper(proof_view(~globals, ~proof_map, info))
   | InfoExp({cls, message, _} as ie) =>
     wrapper(exp_view(~globals, cls, message, ie))
   | InfoPat({cls, message, _} as ip) =>
```

</details>

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code> · The inspector's error state includes proof marks.</summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" summary="The inspector's error state includes proof marks." baseBlob="24cd784b9bf1a9348a059e9dc07199396ba04cbf" -->

```diff
@@ -1106,19 +1153,21 @@ let view_of_info = (~globals, ci): list(Node.t) => {
   };
 };
 
-let inspector_view = (~globals: Globals.t, ci): Node.t =>
+let inspector_view = (~globals: Globals.t, ~proof_map, ci): Node.t => {
+  let is_err = Info.is_error(ci) || has_proof_error(ci, proof_map);
   div(
     ~attrs=[
       Attr.id("cursor-inspector"),
       clss([
-        Info.is_error(ci)
+        is_err
           ? errc
           : Info.is_warning(ci) && globals.settings.core.display_warnings
               ? warnc : okc,
       ]),
     ],
-    view_of_info(~globals, ci),
+    view_of_info(~globals, ~proof_map, ci),
   );
+};
 
 let projector_error_inspector =
     (
```

</details>

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code></summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" baseBlob="24cd784b9bf1a9348a059e9dc07199396ba04cbf" -->

```diff
@@ -1171,7 +1220,8 @@ let view = (~globals: Globals.t, cursor: Cursor.cursor(Editors.Update.t)) => {
     switch (projector_err) {
     | Some((_, err)) when !Info.is_error(ci) =>
       bar_view([projector_error_inspector(~globals, ci, err)])
-    | _ => bar_view([inspector_view(~globals, ci)])
+    | _ =>
+      bar_view([inspector_view(~globals, ~proof_map=cursor.proof_map, ci)])
     }
   };
 };
```

</details>

<details open>
<summary><code>src/web/view/ContextInspector.re</code> · The context inspector lists theorems and axioms.</summary>

<!-- changetour:hunk file="src/web/view/ContextInspector.re" summary="The context inspector lists theorems and axioms." baseBlob="3bd3e62d966ca187e116d94dcf797541cd07c06f" -->

```diff
@@ -66,39 +66,81 @@ let context_entry_view = (~globals, entry: Language.Ctx.entry): Node.t => {
         view_type(expansion_t),
       ],
     )
+  | TheoremEntry({name, _}) =>
+    div(
+      ~attrs=[
+        Attr.on_click(_ => globals.inject_global(jump_to(entry))),
+        clss(["context-entry", "code", "hypothesis-entry"]),
+      ],
+      [
+        div_name([text(name)]),
+        div(~attrs=[clss(["seperator"])], [text(":")]),
+        div(~attrs=[clss(["prop"])], [text("theorem")]),
+      ],
+    )
   };
 };
 
-let ctx_view = (~globals, ctx: Language.Ctx.t): Node.t =>
-  div(
-    ~attrs=[clss(["context-inspector"])],
-    List.map(
-      ~f=context_entry_view(~globals),
-      ctx
-      |> Language.Ctx.filter_shadowed
-      |> Language.Ctx.filter_stepper_filter_variables
-      |> (x => x.entries)
-      |> List.rev,
-    ),
-  );
+let is_axiom: Language.Ctx.entry => bool =
+  fun
+  | TheoremEntry({id, _}) =>
+    List.exists(
+      ~f=(axiom: Language.Ctx.theorem_entry) => Util.Id.equal(axiom.id, id),
+      Language.Statics.initial_theorems,
+    )
+  | VarEntry(_)
+  | ConstructorEntry(_)
+  | TVarEntry(_)
+  | LivelitEntry(_) => false;
 
-let ctx_sorts_view = (~globals, ci: Language.Statics.Info.t) =>
-  Language.Info.ctx_of(ci)
+/* The built-in axioms are listed only where a proof can cite them: on a
+   proof step, or on a term inside a proof the checker has reached. */
+let lists_axioms = (~proof_map, ci: Language.Info.t): bool =>
+  switch (ci) {
+  | InfoProof(_) => true
+  | _ =>
+    List.exists(
+      ~f=id => Option.is_some(Language.ProofMap.lookup(id, proof_map)),
+      Language.Info.ancestors_of(ci),
+    )
+  };
+
+let entries = (~axioms: bool, ctx: Language.Ctx.t): list(Language.Ctx.entry) =>
+  ctx
   |> Language.Ctx.filter_shadowed
   |> Language.Ctx.filter_stepper_filter_variables
   |> (x => x.entries)
-  |> List.rev
-  |> List.map(~f=context_entry_view(~globals));
+  |> List.filter(~f=entry => axioms || !is_axiom(entry))
+  |> List.rev;
 
-let view = (~globals: Globals.t, ci: option(Language.Statics.Info.t)): Node.t => {
+let ctx_view = (~globals, ctx: Language.Ctx.t): Node.t =>
+  div(
+    ~attrs=[clss(["context-inspector"])],
+    List.map(~f=context_entry_view(~globals), entries(~axioms=true, ctx)),
+  );
+
+let view =
+    (
+      ~globals: Globals.t,
+      ~proof_map: Language.ProofMap.t,
+      ci: option(Language.Statics.Info.t),
+    )
+    : Node.t => {
   let clss =
     clss(
       ["context-inspector"]
       @ (globals.settings.context_inspector ? ["visible"] : []),
     );
   switch (ci) {
   | Some(ci) when globals.settings.context_inspector =>
-    div(~attrs=[clss], ctx_sorts_view(~globals, ci))
+    div(
+      ~attrs=[clss],
+      entries(
+        ~axioms=lists_axioms(~proof_map, ci),
+        Language.Info.ctx_of(ci),
+      )
+      |> List.map(~f=context_entry_view(~globals)),
+    )
   | _ => div([])
   };
 };
```

</details>

<details open>
<summary><code>src/web/view/TheoremExerciseMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/TheoremExerciseMode.re" baseBlob="94927d45fade39be47f7a74582544fabb283c067" -->

```diff
@@ -578,7 +578,14 @@ module View = {
         model.cells.theorem,
       );
 
+    let score_view =
+      Grading.score_view(
+        Theorems.Model.get_score(model.cells.theorem.result.theorems)
+        |> Option.value(~default=(Float.nan, Float.nan)),
+      );
+
     [
+      score_view,
       title_view,
       module_name_view,
       prompt_view,
```

</details>

<details>
<summary><code>test/Test_ContextInspector.re</code> · The context inspector lists the builtin axioms inside a proof.</summary>

<!-- changetour:hunk file="test/Test_ContextInspector.re" summary="The context inspector lists the builtin axioms inside a proof." baseBlob="2c1b7c8d03a493d6f460711c6025ce650694f007" -->

```diff
@@ -0,0 +1,76 @@
+open Alcotest;
+open Language;
+
+/* How many built-in axioms the context inspector lists with the cursor on
+   a term of `src` that `at` picks. */
+let axioms_listed = (src: string, ~at: Info.t => bool): int => {
+  let (state, statics, _) =
+    Test_ProofMap.Harness.eval_with_proof(
+      Test_Evaluator_Prelude.parse_exp(src),
+    );
+  let ci =
+    switch (List.find(~f=at, Id.Map.bindings(statics) |> List.map(~f=snd))) {
+    | Some(ci) => ci
+    | None => fail("no term at the cursor")
+    };
+  let axioms =
+    List.map(~f=(a: Ctx.theorem_entry) => a.name, Statics.initial_theorems);
+  Web.ContextInspector.entries(
+    ~axioms=
+      Web.ContextInspector.lists_axioms(
+        ~proof_map=EvaluatorState.get_proof_map(state),
+        ci,
+      ),
+    Info.ctx_of(ci),
+  )
+  |> List.count(
+       ~f=
+         fun
+         | Ctx.TheoremEntry({name, _}) =>
+           List.mem(axioms, name, ~equal=String.equal)
+         | _ => false,
+     );
+};
+
+let var = (x, ci: Info.t) =>
+  switch (ci) {
+  | InfoExp({user_term: {term: Var(y), _}, _}) => String.equal(x, y)
+  | _ => false
+  };
+
+let proof_step: Info.t => bool =
+  fun
+  | InfoProof(_) => true
+  | _ => false;
+
+let all = List.length(Statics.initial_theorems);
+
+let cited = "let x = 1 in theorem t = x == x proof rewrite refl in 0";
+
+let tests = (
+  "ContextInspector",
+  [
+    test_case("a program without proofs lists no axioms", `Quick, () =>
+      check(
+        int,
+        "axioms listed",
+        0,
+        axioms_listed("let x = 1 in x", ~at=var("x")),
+      )
+    ),
+    test_case("a proof step lists every axiom", `Quick, () =>
+      check(int, "axioms listed", all, axioms_listed(cited, ~at=proof_step))
+    ),
+    test_case("a theorem's statement lists no axioms", `Quick, () =>
+      check(int, "axioms listed", 0, axioms_listed(cited, ~at=var("x")))
+    ),
+    test_case("the fact a proof cites lists every axiom", `Quick, () =>
+      check(
+        int,
+        "axioms listed",
+        all,
+        axioms_listed(cited, ~at=var("refl")),
+      )
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/Test_ProofContext.re</code> · Proofs are checked with the statics their request carried.</summary>

<!-- changetour:hunk file="test/Test_ProofContext.re" summary="Proofs are checked with the statics their request carried." baseBlob="952f558b1100d830ab00e856e08917d15e6567bc" -->

```diff
@@ -0,0 +1,236 @@
+open Alcotest;
+open Haz3lcore;
+open Web;
+open Language;
+open Poly;
+
+/* Evaluation checks proofs with the statics its request carries, and
+ * EvalResult ignores replies to requests it has since replaced. The
+ * reference is the evaluator checking the same program with its full
+ * statics. */
+
+let settings = CoreSettings.on;
+
+let cached_statics = (term: Exp.t): CachedStatics.t =>
+  CachedStatics.init_from_term(~settings, ~is_dynamic_term=false, term);
+
+let native_map = (cs: CachedStatics.t): ProofMap.t =>
+  Evaluator.evaluate(
+    ~eval_info=
+      EvalInfo.of_info_map(
+        ~probe_all=settings.probe_all,
+        ~targets=cs.targets,
+        cs.info_map,
+      ),
+    ~statics=cs.info_map,
+    ~env=Builtins.env_init,
+    cs.elaborated,
+  )
+  |> snd
+  |> EvaluatorState.get_proof_map;
+
+/* Each entry's marks and goals, as the user sees them. */
+let summary = (pm: ProofMap.t): list(string) => {
+  let exp = e =>
+    Option.value_map(e, ~default="-", ~f=Test_ProofMap.print_exp);
+  Id.Map.bindings(pm)
+  |> List.map(~f=((id, entry: ProofMap.entry)) =>
+       Id.to_string(id)
+       ++ " ["
+       ++ String.concat(~sep="; ", List.map(~f=ProofMark.show, entry.marks))
+       ++ "] "
+       ++ exp(entry.incoming)
+       ++ " => "
+       ++ exp(entry.outgoing)
+     );
+};
+
+let check_map = (msg, ~expected: ProofMap.t, m: EvalResult.Model.t) =>
+  check(
+    list(string),
+    msg,
+    summary(expected),
+    summary(EvalResult.Model.proof_map(m)),
+  );
+
+let test_checked_with_statics = () => {
+  /* Without the type of `b`, the checker can't tell `false` is missing. */
+  let cs =
+    cached_statics(
+      Test_Evaluator_Prelude.parse_exp(
+        {|theorem t = forall (b : Bool) -> b || true proof
+  induction b
+  | true => from true || true do step end
+  end
+in 0|},
+      ),
+    );
+  let m =
+    EvalResult.Update.calculate(
+      ~settings,
+      ~queue_worker=None,
+      ~is_edited=true,
+      cs,
+      EvalResult.Model.init,
+    );
+  check_map("checked with the statics", ~expected=native_map(cs), m);
+};
+
+/* The edit changes `k`'s type, which only the statics know, and `j`'s
+ * value, which only the evaluation's env knows, so checking the edited
+ * program's statics against the old env matches neither program. The edit
+ * keeps every id, as edits in the editor do. */
+let before_edit =
+  Test_Evaluator_Prelude.parse_exp(
+    {|let (k, j) : (Bool, Int) = (true, 40 + 1) in theorem t = k || j == 41 proof
+  induction k
+  | true => from true || j == 41 do step end
+  | false => from false || j == 41 do step end
+  end
+in 0|},
+  );
+
+let after_edit = {
+  let unknown_typ = ref(None);
+  let _ =
+    TermBase.Exp.map_term(
+      ~f_typ=
+        (continue, t: Typ.t) => {
+          switch (t.term) {
+          | Unknown(_) => unknown_typ := Some(t.term)
+          | _ => ()
+          };
+          continue(t);
+        },
+      Test_Evaluator_Prelude.parse_exp("let x : ? = 1 in 0"),
+    );
+  let f_typ = (continue, t: Typ.t): Typ.t =>
+    switch (t.term, unknown_typ^) {
+    | (Atom(Bool), Some(unknown)) => {
+        ...t,
+        term: unknown,
+      }
+    | _ => continue(t)
+    };
+  Test_Evaluator_Incremental.replace_int_lit(
+    ~from=40,
+    ~to_=41,
+    TermBase.Exp.map_term(~f_typ, before_edit),
+  );
+};
+
+/* EvalResult with a worker whose requests are collected. */
+let queued = ref([]);
+
+let calculate = (~is_edited, cs, m) =>
+  EvalResult.Update.calculate(
+    ~settings,
+    ~queue_worker=Some(r => queued := [r, ...queued^]),
+    ~is_edited,
+    cs,
+    m,
+  );
+
+let update = (action, m) =>
+  EvalResult.Update.update(~settings=Settings.Model.init, action, m).model;
+
+let latest_request = (): WorkerServer.Request.value =>
+  switch (queued^) {
+  | [r, ..._] => r
+  | [] => Alcotest.fail("no request queued")
+  };
+
+let reply = (req: WorkerServer.Request.value) =>
+  switch (WorkerServer.evaluate_sync(req)) {
+  | Ok((result, state)) =>
+    ProgramResult.ResultOk(
+      ProgramResult.{
+        result,
+        state,
+      },
+    )
+  | Error(e) => ProgramResult.ResultFail(e)
+  };
+
+let ack = (req: WorkerServer.Request.value): EvalResult.Update.t =>
+  UpdateStreamingEval(req.generation, IncrEval.empty_outbox);
+
+/* Evaluates `cs` on the worker through to its result. */
+let evaluate = (cs, m) => {
+  let m = calculate(~is_edited=true, cs, m);
+  let req = latest_request();
+  let m = calculate(~is_edited=false, cs, update(ack(req), m));
+  let m = update(UpdateResult(req.generation, reply(req)), m);
+  calculate(~is_edited=false, cs, m);
+};
+
+let test_pending_keeps_previous_check = () => {
+  queued := [];
+  let before = cached_statics(before_edit);
+  let after = cached_statics(after_edit);
+  let native_before = native_map(before);
+  let native_after = native_map(after);
+  check(
+    bool,
+    "the edit changes the proof map",
+    false,
+    summary(native_before) == summary(native_after),
+  );
+  let m = evaluate(before, EvalResult.Model.init);
+  check_map("before the edit", ~expected=native_before, m);
+  let m = calculate(~is_edited=true, after, m);
+  let req = latest_request();
+  check_map("edit pending", ~expected=native_before, m);
+  let m = calculate(~is_edited=false, after, update(ack(req), m));
+  check_map("edit acknowledged", ~expected=native_before, m);
+  let m = update(UpdateResult(req.generation, reply(req)), m);
+  let m = calculate(~is_edited=false, after, m);
+  check_map("edit evaluated", ~expected=native_after, m);
+};
+
+let test_replaced_request_ignored = () => {
+  queued := [];
+  let before = cached_statics(before_edit);
+  let after = cached_statics(after_edit);
+  let m = evaluate(before, EvalResult.Model.init);
+  let m = calculate(~is_edited=true, after, m);
+  let replaced = latest_request();
+  /* Undoing the edit replaces its request. */
+  let undone = cached_statics(before_edit);
+  let m = calculate(~is_edited=true, undone, m);
+  let current = latest_request();
+  let m = update(ack(replaced), m);
+  let m = update(UpdateResult(replaced.generation, reply(replaced)), m);
+  let m =
+    update(
+      UpdateResult(replaced.generation, ResultFail(ProgramResult.Timeout)),
+      m,
+    );
+  let m = calculate(~is_edited=false, undone, m);
+  check(bool, "still pending", true, EvalResult.Model.eval_is_pending(m));
+  check_map("its result is ignored", ~expected=native_map(before), m);
+  let m = update(UpdateResult(current.generation, reply(current)), m);
+  let m = calculate(~is_edited=false, undone, m);
+  check_map("the current result", ~expected=native_map(undone), m);
+};
+
+let tests = (
+  "ProofContext",
+  [
+    test_case(
+      "proofs are checked with the cell's statics",
+      `Quick,
+      test_checked_with_statics,
+    ),
+    test_case(
+      "while an edit is evaluated, proofs stay checked against the program before it",
+      `Quick,
+      test_pending_keeps_previous_check,
+    ),
+    test_case(
+      "replies to a replaced request are ignored",
+      `Quick,
+      test_replaced_request_ignored,
+    ),
+  ],
+);
```

</details>

The docs panel documents each step form. The theorem entry's example now has a real proof.

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="dc7f2872d8e8eb191d2554d524956f97d15d9931" -->

```diff
@@ -10,6 +10,11 @@ open Example;
  * step adds a side condition, in the words the Prover slides use, because
  * that is what a user sitting on the step needs to write the next one. */
 
+/* A child slot, padded so the tile's shards read as delimiters. */
+let slot = (p: Piece.t): Segment.t => [space(), p, space()];
+
+let proof_body = () => proof("proof");
+
 // Degenerate forms
 
 let empty_hole: Simple.t = {
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code> · Docs for `step`, `rewrite`, `rewriteleft`, their `with` forms, `from` and `forall`.</summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" summary="Docs for `step`, `rewrite`, `rewriteleft`, their `with` forms, `from` and `forall`." baseBlob="dc7f2872d8e8eb191d2554d524956f97d15d9931" -->

```diff
@@ -56,8 +61,204 @@ let seq = (~fst_id: Id.t, ~snd_id: Id.t): Simple.t => {
     examples: [
       {
         sub_id: ProofSeq1,
-        term: mk_example("theorem t = 1 + 4 == 5 proof ?; ? in 0"),
-        message: "A proof of two steps, neither written yet.",
+        term:
+          mk_example(
+            "theorem t = 1 + 4 == 5 proof from 1 + 4 do step end; step in 0",
+          ),
+        message: "The first step evaluates `1 + 4`, leaving the goal `5 == 5`; the second evaluates that to `true`.",
+      },
+    ],
+  };
+};
+
+// Citation: rewrite / rewriteleft, with and without `with`
+
+let axiom = (~name_id: Id.t): Simple.t => {
+  let nm = exp("fact");
+  {
+    group_id: ProofAxiomStep,
+    form_id: ProofAxiomStep,
+    abstract: ([mk_axiom([slot(nm)])], [(Piece.id(nm), name_id)]),
+    explanation:
+      sprintf(
+        "Uses the [*fact*](%s) — a theorem or a builtin rule — as a rule: on a goal that matches its left side, replaces the goal with its right side; inside a `from`, rewrites just the focused part. A fact that is a proposition `P` rather than an equation reads as `P == true`, so it rewrites `P` to `true`. A name means the nearest fact with that name. A rule with `==>` conditions adds them as side conditions of this step. Add `with x = e` when matching can't determine one of the rule's variables.",
+        name_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofAxiom1,
+        term:
+          mk_example(
+            "theorem t = (true && false) == (false && true) proof from true && false do rewrite and_comm end end; rewrite refl end in 0",
+          ),
+        message: "`and_comm` is a builtin rule, `a && b == b && a`. Rewriting the focused `true && false` with it makes the two sides equal, and `refl` closes the goal.",
+      },
+    ],
+  };
+};
+
+let axiom_with = (~name_id: Id.t, ~var_id: Id.t, ~inst_id: Id.t): Simple.t => {
+  let (nm, vr, it) = (exp("fact"), exp("x"), exp("e"));
+  {
+    group_id: ProofAxiomStep,
+    form_id: ProofAxiomStep,
+    abstract: (
+      [mk_axiom_with([slot(nm), slot(vr), slot(it)])],
+      [
+        (Piece.id(nm), name_id),
+        (Piece.id(vr), var_id),
+        (Piece.id(it), inst_id),
+      ],
+    ),
+    explanation:
+      sprintf(
+        "Uses the [*fact*](%s) as `rewrite` does, with its [*variable*](%s) set to the [*value*](%s) before matching. Write it when the variable appears only in the rule's conditions, so matching the goal can't determine it. The value must visibly terminate, and its own side conditions, such as `e != 0` for a divisor, are added to this step.",
+        name_id |> Id.to_string,
+        var_id |> Id.to_string,
+        inst_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofAxiomWith1,
+        term:
+          mk_example(
+            "let f = fun x -> x + 1 in\ntheorem lem = forall n: Int -> n == 1 ==> f(2) == 3 proof ? in\ntheorem g = f(2) == 3 proof from f(2) do rewrite lem with n = 1 end end; step in 0",
+          ),
+        message: "`lem`'s variable `n` appears only in its condition, so matching `f(2)` can't determine it, and without `with` the step is refused. `with n = 1` sets it; the condition `1 == 1` is this step's side condition, which evaluation closes.",
+      },
+    ],
+  };
+};
+
+let axiomrev = (~name_id: Id.t): Simple.t => {
+  let nm = exp("fact");
+  {
+    group_id: ProofAxiomRevStep,
+    form_id: ProofAxiomRevStep,
+    abstract: ([mk_axiom_rev([slot(nm)])], [(Piece.id(nm), name_id)]),
+    explanation:
+      sprintf(
+        "`rewrite` right to left: on a goal that matches the [*fact*](%s)'s right side, replaces the goal with its left side; inside a `from`, rewrites just the focused part. On a fact that is a proposition `P`, it rewrites `true` to `P`; since `true` is everywhere, that is only done for a fact you name.",
+        name_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofAxiomRev1,
+        term:
+          mk_example(
+            "theorem t = (true && false) == (false && true) proof from false && true do rewriteleft and_comm end end; rewrite refl end in 0",
+          ),
+        message: "`and_comm` states `a && b == b && a`. Right to left on the focused `false && true`, it gives `true && false`, so the two sides are equal and `refl` closes the goal.",
+      },
+    ],
+  };
+};
+
+let axiomrev_with = (~name_id: Id.t, ~var_id: Id.t, ~inst_id: Id.t): Simple.t => {
+  let (nm, vr, it) = (exp("fact"), exp("x"), exp("e"));
+  {
+    group_id: ProofAxiomRevStep,
+    form_id: ProofAxiomRevStep,
+    abstract: (
+      [mk_axiom_rev_with([slot(nm), slot(vr), slot(it)])],
+      [
+        (Piece.id(nm), name_id),
+        (Piece.id(vr), var_id),
+        (Piece.id(it), inst_id),
+      ],
+    ),
+    explanation:
+      sprintf(
+        "`rewriteleft` with the [*fact*](%s)'s [*variable*](%s) set to the [*value*](%s) before matching. Matching a rule's right side often leaves more of its variables undetermined than matching its left, so this direction needs `with` more often. The value is checked as for `rewrite ... with`.",
+        name_id |> Id.to_string,
+        var_id |> Id.to_string,
+        inst_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofAxiomRevWith1,
+        term:
+          mk_example(
+            "let f = fun x -> x + 1 in\ntheorem lem = forall n: Int -> n == 1 ==> f(2) == 3 proof ? in\ntheorem g = 3 == f(2) proof from 3 do rewriteleft lem with n = 1 end end; rewrite refl end in 0",
+          ),
+        message: "Right to left, `lem` turns the `3` into `f(2)`, so the two sides are equal. `lem`'s `n` appears in neither side, so `with n = 1` is what lets it apply; its condition `1 == 1` is this step's side condition.",
+      },
+    ],
+  };
+};
+
+// Step / focus
+
+let eval_step: Simple.t = {
+  group_id: ProofEvalStep,
+  form_id: ProofEvalStep,
+  abstract: ([mk_eval_step([])], []),
+  explanation: "Takes one evaluation step at the root of the goal, or of the focused part inside a `from`: unfolds a definition, applies a function, or takes a branch. A function or `let` there takes its argument as it is, value or not, so `(fun x -> x + 1)(2 + 3)` becomes `2 + 3 + 1`, and `len(x :: app(xs, ys))` becomes `1 + len(app(xs, ys))`. A `case` takes the arm its scrutinee shows enough of. Otherwise the step is refused: focus on a part that can. The step adds no side condition.",
+  examples: [
+    {
+      sub_id: ProofEval1,
+      term:
+        mk_example(
+          "theorem t = 2 + 3 == 5 proof from 2 + 3 do step end; step in 0",
+        ),
+      message: "The root `2 + 3 == 5` can't step while `2 + 3` isn't a value, so the first step focuses on `2 + 3` and evaluates it to `5`. The second evaluates `5 == 5` to `true`.",
+    },
+  ],
+};
+
+let focus = (~selector_id: Id.t, ~body_id: Id.t): Simple.t => {
+  let (sl, bd) = (exp("selector"), proof("steps"));
+  {
+    group_id: ProofFocusStep,
+    form_id: ProofFocusStep,
+    abstract: (
+      [mk_focus([slot(sl), slot(bd)])],
+      [(Piece.id(sl), selector_id), (Piece.id(bd), body_id)],
+    ),
+    explanation:
+      sprintf(
+        "Focuses on the first part of the goal that matches the [*selector*](%s), or the nth with `at n`, counting from 1 left to right, and runs the [*steps*](%s) on that part alone. Their result goes back into the goal in its place. In the selector, `$e` matches any expression, `$v` any value and `$x` any variable. It can match under a `fun`, a `forall`, a `let` body or a case arm, and facts about an outer variable of the same name don't apply there. A `forall`'s variable is an unknown value, as under `forall x =>`. A `fun`'s parameter may stand for an unfinished computation, so citing a theorem at it is refused there: state facts about functions for each argument, as `forall x -> f(x) == g(x)`. The steps' side conditions are their own.",
+        selector_id |> Id.to_string,
+        body_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofFocus1,
+        term:
+          mk_example(
+            "theorem t = (1 + 2) + (3 + 4) == 10 proof from $v + $v at 2 do step end; from $v + $v do step end; from 3 + 7 do step end; step in 0",
+          ),
+        message: "`$v + $v` matches an addition of two values. `at 2` picks the second, so the first focus evaluates `3 + 4`, leaving `(1 + 2) + 7 == 10`; the second evaluates `1 + 2`. Then `3 + 7` evaluates to `10`, and `10 == 10` to `true`.",
+      },
+    ],
+  };
+};
+
+// Binder manipulation
+
+let forall_step = (~pat_id: Id.t, ~body_id: Id.t): Simple.t => {
+  let (pt, bd) = (pat("x"), proof_body());
+  {
+    group_id: ProofForallStep,
+    form_id: ProofForallStep,
+    abstract: (
+      [mk_proof_forall([slot(pt)]), space(), bd],
+      [(Piece.id(pt), pat_id), (Piece.id(bd), body_id)],
+    ),
+    explanation:
+      sprintf(
+        "Names the [*variable*](%s) of a `forall` goal; the [*rest of the proof*](%s) proves the body for it, an unknown value. A theorem's outer `forall`s are named for you, so this is for a `forall` a later goal starts with.",
+        pat_id |> Id.to_string,
+        body_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofForall1,
+        term:
+          mk_example(
+            "theorem t = if true then (forall x: Int -> x == x) else false proof step; forall x => rewrite refl end in 0",
+          ),
+        message: "`step` leaves the goal `forall x: Int -> x == x`; `forall x` names its variable, and `refl` closes `x == x`.",
       },
     ],
   };
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="dc7f2872d8e8eb191d2554d524956f97d15d9931" -->

```diff
@@ -75,4 +276,19 @@ let rec single = (p: Proof.t): Simple.t =>
   /* Grouping only: explain the form inside the parens. */
   | Parens(inner) => single(inner)
   | Seq(p1, p2) => seq(~fst_id=Proof.rep_id(p1), ~snd_id=Proof.rep_id(p2))
+  | AxiomStep({direction, equality, instantiation}) =>
+    let name_id = Exp.rep_id(equality);
+    switch (direction, instantiation) {
+    | (Right, None) => axiom(~name_id)
+    | (Left, None) => axiomrev(~name_id)
+    | (Right, Some((v, i))) =>
+      axiom_with(~name_id, ~var_id=Exp.rep_id(v), ~inst_id=Exp.rep_id(i))
+    | (Left, Some((v, i))) =>
+      axiomrev_with(~name_id, ~var_id=Exp.rep_id(v), ~inst_id=Exp.rep_id(i))
+    };
+  | EvalStep => eval_step
+  | Focus({selector, body, _}) =>
+    focus(~selector_id=Exp.rep_id(selector), ~body_id=Proof.rep_id(body))
+  | Forall(pat, body) =>
+    forall_step(~pat_id=Pat.rep_id(pat), ~body_id=Proof.rep_id(body))
   };
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/TheoremExp.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/TheoremExp.re" baseBlob="6e4537e714b3e803b492205787feb1ddb9c91472" -->

```diff
@@ -31,7 +31,7 @@ let theorem_exp =
   expandable_id: None,
   explanation:
     sprintf(
-      "Asserts that the [*statement*](%s) denotes `true`, to be shown by the following [*proof*](%s). The [*name*](%s) labels the theorem and is not a value: it has no type and never evaluates. The [*body*](%s) is ordinary code, so using the theorem's name there is an unbound variable.",
+      "Asserts that the [*statement*](%s) denotes `true`, checked by the following [*proof*](%s), and binds the [*name*](%s) in the theorem namespace, where later proofs can cite it as a rule. Theorem names are not values: they have no type, they never evaluate, and they shadow only each other. The [*body*](%s) is ordinary code, so using the theorem's name there is an unbound variable.",
       Id.to_string(thm_id),
       Id.to_string(proof_id),
       Id.to_string(pat_id),
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/TheoremExp.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/TheoremExp.re" baseBlob="6e4537e714b3e803b492205787feb1ddb9c91472" -->

```diff
@@ -40,8 +40,11 @@ let theorem_exp =
   examples: [
     {
       sub_id: Theorem,
-      term: mk_example("theorem lem = 1 + 1 == 2 proof ? in 0"),
-      message: "The statement `1 + 1 == 2` has an unfinished proof, `?`. The body is the ordinary expression `0`.",
+      term:
+        mk_example(
+          "theorem lem = 1 + 1 == 2 proof from 1 + 1 do step end; from 2 == 2 do rewrite refl end end in 0",
+        ),
+      message: "The statement `1 + 1 == 2` is proven by evaluating the sum and closing the resulting `2 == 2` by reflexivity. `lem` is now citable in the proofs of later theorems; the body is the ordinary expression `0`.",
     },
   ],
 };
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/OpExp.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/OpExp.re" baseBlob="b3933bf6d0f89a9eb0b0954bbdaf2fa7cfdc57ec" -->

```diff
@@ -830,7 +830,7 @@ let bool_implies_exp = (~left_id: Id.t, ~right_id: Id.t): form => {
     binop_explanation(
       ~left_id,
       ~right_id,
-      "Material implication. If the [*left operand*](%s) evaluates to `false`, the whole expression evaluates to `true` without evaluating the [*right operand*](%s). Otherwise, evaluates to the right operand.",
+      "Material implication. If the [*left operand*](%s) evaluates to `false`, the whole expression evaluates to `true` without evaluating the [*right operand*](%s). Otherwise, evaluates to the right operand. In a proof the connectives are read symmetrically (Kleene), so their laws — `impl_def` (`a ==> b` is `!a || b`), commutativity, associativity, De Morgan, `impl_true` — are built-in axioms you can cite.",
     ),
   examples: [bool_implies1_ex, bool_implies2_ex],
 };
```

</details>

<details open>
<summary><code>src/web/app/explainthis/Example.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/Example.re" baseBlob="585edf797dfd8a2ef1f348ceed4cb9323009a24a" -->

```diff
@@ -101,6 +101,13 @@ let mk_debug = mk_tile(FilterDebug, Exp);
 let mk_theorem = mk_tile(Theorem, Exp);
 let mk_forall = mk_tile(Forall, Exp);
 let proof_seq = () => mk_monotile(CellJoin, Proof);
+let mk_proof_forall = mk_tile(ProofForall, Proof);
+let mk_axiom = mk_tile(ProofAxiom, Proof);
+let mk_axiom_with = mk_tile(ProofAxiomWith, Proof);
+let mk_axiom_rev = mk_tile(ProofAxiomRev, Proof);
+let mk_axiom_rev_with = mk_tile(ProofAxiomRevWith, Proof);
+let mk_eval_step = mk_tile(ProofEval, Proof);
+let mk_focus = mk_tile(ProofFocus, Proof);
 let linebreak = () => Piece.Secondary(Secondary.mk_newline(Id.mk()));
 let space = () => Piece.Secondary(Secondary.mk_space(Id.mk()));
 
```

</details>

<details open>
<summary><code>src/web/app/explainthis/ExplainThisForm.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThisForm.re" baseBlob="8be2ac5cf3b4a5a7e45422deba4ba4dcb9061c78" -->

```diff
@@ -157,7 +157,15 @@ type example_id =
   | ModuleKeyword1
   | ModuleKeywordDecl1
   /* Prover forms */
-  | ProofSeq1;
+  | ProofSeq1
+  | ProofAxiom1
+  | ProofAxiomWith1
+  | ProofAxiomRev1
+  | ProofAxiomRevWith1
+  | ProofRewrite1
+  | ProofEval1
+  | ProofFocus1
+  | ProofForall1;
 
 /* No deriving: nothing serializes an `example`, `form` or `group`. Only the id
    enums need serializers, because `ExplainThisModel.t` is what `Store`
```

</details>

<details open>
<summary><code>src/web/app/explainthis/ExplainThisForm.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThisForm.re" baseBlob="8be2ac5cf3b4a5a7e45422deba4ba4dcb9061c78" -->

```diff
@@ -311,7 +319,13 @@ type form_id =
   | ProofEmptyHole
   | ProofMultiHole
   | ProofInvalid
-  | ProofSeqStep;
+  | ProofSeqStep
+  | ProofAxiomStep
+  | ProofAxiomRevStep
+  | ProofRewriteStep
+  | ProofEvalStep
+  | ProofFocusStep
+  | ProofForallStep;
 
 type form = {
   id: form_id,
```

</details>

<details>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="e7977ce3777781842a90f6927395b3e7e5f33e36" -->

```diff
@@ -781,6 +781,9 @@ let contains = (hay: string, needle: string): bool => {
 };
 
 let hole_proof = () => Proof.fresh(EmptyHole);
+let some_exp = (): Exp.t => Exp.fresh(EmptyHole);
+let some_pat = (): Pat.t => Pat.fresh(EmptyHole);
+let inst = () => Some((some_exp(), some_exp()));
 
 /* Representative terms, one per constructor (and one per shape of the
    optional `with` clause, which selects a different message). Exhaustive
```

</details>

<details>
<summary><code>test/Test_ExplainThis.re</code> · Docs tests cover each step form.</summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" summary="Docs tests cover each step form." baseBlob="e7977ce3777781842a90f6927395b3e7e5f33e36" -->

```diff
@@ -791,10 +794,35 @@ let representatives = (cls: Proof.cls): list(Proof.t) =>
   | EmptyHole => [Proof.fresh(EmptyHole)]
   | MultiHole => [Proof.fresh(MultiHole([]))]
   | Seq => [Proof.fresh(Seq(hole_proof(), hole_proof()))]
+  | AxiomStep =>
+    [Util.Direction.Right, Util.Direction.Left]
+    |> List.concat_map(~f=direction =>
+         [None, inst()]
+         |> List.map(~f=instantiation =>
+              Proof.fresh(
+                AxiomStep({
+                  direction,
+                  equality: some_exp(),
+                  instantiation,
+                }),
+              )
+            )
+       )
+  | EvalStep => [Proof.fresh(EvalStep)]
+  | Focus => [
+      Proof.fresh(
+        Focus({
+          ordinal: None,
+          selector: some_exp(),
+          body: hole_proof(),
+        }),
+      ),
+    ]
+  | Forall => [Proof.fresh(Forall(some_pat(), hole_proof()))]
   /* Parens are transparent: their doc is the inner form's, so the
      representative wraps a form that has a worked example. */
   | Parens => [
-      Proof.fresh(Parens(Proof.fresh(Seq(hole_proof(), hole_proof())))),
+      Proof.fresh(Parens(Proof.fresh(Forall(some_pat(), hole_proof())))),
     ]
   };
 
```

</details>

<details>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="e7977ce3777781842a90f6927395b3e7e5f33e36" -->

```diff
@@ -805,6 +833,10 @@ let example_free = (cls: Proof.cls): bool =>
   | EmptyHole
   | MultiHole => true
   | Seq
+  | AxiomStep
+  | EvalStep
+  | Focus
+  | Forall
   | Parens => false
   };
 
```

</details>

<details>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="e7977ce3777781842a90f6927395b3e7e5f33e36" -->

```diff
@@ -890,7 +922,14 @@ let test_proof_forms_documented = () =>
    in these programs asserts that the dispatch reaches ProofDoc rather than
    a stub. Between them the sources cover every step form that takes
    children. */
-let proof_sources = ["theorem t = 1 + 4 == 5 proof ?; ? in 0"];
+let proof_sources = [
+  "theorem t = 1 + 4 == 5 proof from 1 + 4 do step end; from 5 == 5 do step end in 0",
+  "theorem t = 1 + 1 == 2 proof from 1 + 1 do algebra 2 end end in 0",
+  "theorem t = (true && false) == (false && true) proof from true && false do rewrite and_comm end end in 0",
+  "theorem t = (true && false) == (false && true) proof from false && true do rewriteleft and_comm end end in 0",
+  "theorem t = forall x -> x == x proof forall x => from x == x do rewrite refl end end in 0",
+  "let f = fun x -> x + 1 in theorem lem = forall n: Int -> n == 1 ==> f(2) == 3 proof ? in theorem g = f(2) == 3 proof from f(2) do rewrite lem with n = 1 end end in 0",
+];
 
 let parse_exp = (s: string) =>
   switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
```

</details>

<details>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="e7977ce3777781842a90f6927395b3e7e5f33e36" -->

```diff
@@ -909,10 +948,11 @@ let test_cursor_on_proof_step_explains = () => {
             switch (info) {
             | InfoProof({user_term, _}) =>
               switch (user_term.term) {
-              /* The degenerate forms have no children to color. */
+              /* The degenerate forms and `step` have no children to color. */
               | EmptyHole
               | MultiHole(_)
-              | Invalid(_) => ()
+              | Invalid(_)
+              | EvalStep => ()
               | _ =>
                 incr(seen);
                 let (color_map, _) =
```

</details>

<details>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="e7977ce3777781842a90f6927395b3e7e5f33e36" -->

```diff
@@ -936,7 +976,7 @@ let test_cursor_on_proof_step_explains = () => {
     Alcotest.bool,
     "the sources really contain proof steps",
     true,
-    seen^ >= 1,
+    seen^ >= 20,
   );
 };
 
```

</details>

## Tests of the checker

`Test_ProofMap` is the main suite, with the harness the others share. The rest each pin one part of the checker: focus, full β, explicit instantiation, obligations and definedness, scoping of definition names, and the theorem namespace built during evaluation against the statics'. Two suites prove small libraries. `Test_ClosureLibrary` records why the arithmetic closure lemmas have to be axioms. `Test_ProverKnownBugs` pins known bugs as they behave today.

<details>
<summary><code>test/evaluator/Test_ProofMap.re</code> · The main checker suite and its harness.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" summary="The main checker suite and its harness." baseBlob="aad378771cdd49ebbb970f53bf4a2c0c775db75e" -->

```diff
@@ -0,0 +1,1446 @@
+open Alcotest;
+open Language;
+open Test_Evaluator_Prelude;
+open Poly;
+
+/* Tests for the big-step proof checking phase. Each test parses a
+ * program containing a theorem, evaluates it through the big-step
+ * evaluator, and inspects the resulting EvaluatorState.proof_map for
+ * the mark we expect on the proof term just inside the theorem. */
+
+/* The harness the proof tests share: run a program, find a theorem's
+ * proof, and check the proof map, printing every proof node's goals and
+ * marks on failure. */
+module Harness = {
+  let statics_and_elab = (exp: Exp.t): (Statics.Map.t, Exp.t) =>
+    Statics.mk(
+      CoreSettings.on,
+      Builtins.ctx_init(Some(Operators.default_mode)),
+      exp,
+    );
+
+  let eval_with_proof =
+      (exp: Exp.t): (EvaluatorState.t, Statics.Map.t, Exp.t) => {
+    let (statics, elab) = statics_and_elab(exp);
+    let (_, state) =
+      Evaluator.evaluate(~statics, ~env=Builtins.env_init, elab);
+    (state, statics, elab);
+  };
+
+  /* Find a Theorem's proof sub-term in the elaborated expression. We use
+   * map_term's stash side-channel to capture the first Theorem proof we
+   * encounter; test programs only contain one. */
+  let find_theorem_proof = (e: Exp.t): option(Proof.t) => {
+    let found = ref(None);
+    let f_exp = (continue, e: Exp.t): Exp.t => {
+      switch (e.term) {
+      | Theorem(_, _, proof, _) when found^ == None =>
+        found := Some(proof);
+        e;
+      | _ => continue(e)
+      };
+    };
+    let _ = TermBase.Exp.map_term(~f_exp, e);
+    found^;
+  };
+
+  let proof_of = (elab: Exp.t): Proof.t =>
+    switch (find_theorem_proof(elab)) {
+    | Some(p) => p
+    | None => Alcotest.fail("no theorem found in elaborated expression")
+    };
+
+  let proof_entry = (state: EvaluatorState.t, elab: Exp.t): ProofMap.entry =>
+    switch (
+      ProofMap.lookup(
+        Proof.rep_id(proof_of(elab)),
+        EvaluatorState.get_proof_map(state),
+      )
+    ) {
+    | Some(entry) => entry
+    | None => Alcotest.fail("no proof-map entry for theorem proof")
+    };
+
+  let elaborated_exp = (src: string): Exp.t => {
+    let (_, elab) = statics_and_elab(parse_exp(src));
+    elab;
+  };
+
+  let check_exp = (msg: string, expected: string, actual: Exp.t) =>
+    Alcotest.check(
+      Alcotest.bool,
+      msg,
+      true,
+      Exp.fast_equal(elaborated_exp(expected), actual),
+    );
+
+  let require_exp = (msg: string, exp: option(Exp.t)): Exp.t =>
+    switch (exp) {
+    | Some(exp) => exp
+    | None => Alcotest.fail(msg)
+    };
+
+  /* Find the proof of the theorem bound to `name`, for programs with
+   * several theorems (e.g. a guarded lemma and its use site). */
+  let rec pat_var_name = (p: Pat.t): option(string) =>
+    switch (p.term) {
+    | Var(x) => Some(x)
+    | Parens(p)
+    | Projector(_, p)
+    | Asc(p, _) => pat_var_name(p)
+    | _ => None
+    };
+
+  let find_theorem_proof_named = (name: string, e: Exp.t): option(Proof.t) => {
+    let found = ref(None);
+    let f_exp = (continue, e: Exp.t): Exp.t => {
+      switch (e.term) {
+      | Theorem(p, _, proof, _) when pat_var_name(p) == Some(name) =>
+        if (found^ == None) {
+          found := Some(proof);
+        };
+        continue(e);
+      | _ => continue(e)
+      };
+    };
+    let _ = TermBase.Exp.map_term(~f_exp, e);
+    found^;
+  };
+
+  let proof_of_named = (name: string, elab: Exp.t): Proof.t =>
+    switch (find_theorem_proof_named(name, elab)) {
+    | Some(p) => p
+    | None => Alcotest.fail("no theorem named " ++ name)
+    };
+
+  let print_exp = (e: Exp.t): string =>
+    e
+    |> Haz3lcore.ExpToSegment.exp_to_segment(
+         ~settings=Haz3lcore.ExpToSegment.Settings.editable(~inline=true),
+       )
+    |> Haz3lcore.Printer.of_segment(~holes="?", ~refractors=[]);
+
+  /* Walk the inner proof recursively and collect the first proof sub-term
+   * whose mark list is non-empty. Used to locate whichever sub-step the
+   * checker reported a mark against. */
+  let rec find_marked_sub =
+          (pm: ProofMap.t, proof: Proof.t)
+          : option((Id.t, list(ProofMark.t))) => {
+    let id = Proof.rep_id(proof);
+    let marks = ProofMap.marks_of(id, pm);
+    if (marks != []) {
+      Some((id, marks));
+    } else {
+      switch (proof.term) {
+      | Seq(p1, p2) =>
+        switch (find_marked_sub(pm, p1)) {
+        | Some(_) as s => s
+        | None => find_marked_sub(pm, p2)
+        }
+      | Parens(body)
+      | Forall(_, body) => find_marked_sub(pm, body)
+      | EmptyHole
+      | Invalid(_)
+      | MultiHole(_)
+      | AxiomStep(_)
+      | EvalStep => None
+      | Focus({body, _}) => find_marked_sub(pm, body)
+      };
+    };
+  };
+
+  let has_mark_kind =
+      (pm: ProofMap.t, proof: Proof.t, pred: ProofMark.t => bool): bool =>
+    switch (find_marked_sub(pm, proof)) {
+    | Some((_, marks)) => List.exists(~f=pred, marks)
+    | None => false
+    };
+
+  /* Runs `src`, returning the proof map and its first theorem's proof. */
+  let run = (src: string): (ProofMap.t, Proof.t) => {
+    let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+    (EvaluatorState.get_proof_map(state), proof_of(elab));
+  };
+
+  let run_named = (name: string, src: string): (ProofMap.t, Proof.t) => {
+    let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+    (EvaluatorState.get_proof_map(state), proof_of_named(name, elab));
+  };
+
+  /* `run`, with the obligations recorded in the proof. */
+  let obligations = (src: string): (ProofMap.t, Proof.t, list(Obligation.t)) => {
+    let (pm, proof) = run(src);
+    (pm, proof, ProofMap.obligations_of_proof(pm, proof));
+  };
+
+  let incoming_of = (pm: ProofMap.t, p: Proof.t): Exp.t =>
+    switch (ProofMap.lookup(Proof.rep_id(p), pm)) {
+    | Some({incoming: Some(e), _}) => e
+    | _ => Alcotest.fail("no incoming goal recorded for the proof node")
+    };
+
+  let contains = (haystack: string, needle: string): bool => {
+    let hl = String.length(haystack);
+    let nl = String.length(needle);
+    let rec go = i =>
+      i
+      + nl <= hl
+      && (String.sub(haystack, ~pos=i, ~len=nl) == needle || go(i + 1));
+    nl == 0 || go(0);
+  };
+
+  /* On one line, and cut short when long. */
+  let trunc = (s: string): string => {
+    let s = String.map(~f=c => c == '\n' ? ' ' : c, s);
+    String.length(s) > 2000 ? String.sub(s, ~pos=0, ~len=2000) ++ " ..." : s;
+  };
+
+  let show_obligation = (ob: Obligation.t): string =>
+    trunc(print_exp(ob.goal))
+    ++ " ["
+    ++ Obligation.show_discharge(ob.discharge)
+    ++ "]";
+
+  /* Each step of `proof` with its incoming and outgoing goals, marks and
+   * obligations, indented by nesting, for failure messages. */
+  let dump = (pm: ProofMap.t, proof: Proof.t): string => {
+    let exp_str = (e: option(Exp.t)): string =>
+      switch (e) {
+      | Some(e) => trunc(print_exp(e))
+      | None => "<none>"
+      };
+    let rec go = (indent: string, p: Proof.t): string => {
+      let (inc, out, marks, obs) =
+        switch (ProofMap.lookup(Proof.rep_id(p), pm)) {
+        | Some({incoming, outgoing, marks, obligations, _}) => (
+            exp_str(incoming),
+            exp_str(outgoing),
+            marks
+            |> List.map(~f=m => trunc(ProofMark.show(m)))
+            |> String.concat(~sep="; "),
+            obligations
+            |> List.map(~f=show_obligation)
+            |> String.concat(~sep="; "),
+          )
+        | None => ("<no entry>", "", "", "")
+        };
+      let here =
+        indent
+        ++ Proof.show_cls(Proof.cls_of_term(p.term))
+        ++ "\n"
+        ++ indent
+        ++ "  in:  "
+        ++ inc
+        ++ "\n"
+        ++ indent
+        ++ "  out: "
+        ++ out
+        ++ (marks == "" ? "" : "\n" ++ indent ++ "  marks: " ++ marks)
+        ++ (obs == "" ? "" : "\n" ++ indent ++ "  obs: " ++ obs);
+      /* A sequence's steps line up; anything else nests. */
+      let inner =
+        switch (p.term) {
+        | Seq(_) => indent
+        | _ => indent ++ "  "
+        };
+      String.concat(
+        ~sep="\n",
+        [here, ...List.map(~f=go(inner), Proof.children(p))],
+      );
+    };
+    go("", proof);
+  };
+
+  let check_mark_free = (msg, pm, proof) =>
+    switch (find_marked_sub(pm, proof)) {
+    | None => ()
+    | Some((_, marks)) =>
+      Alcotest.fail(
+        msg
+        ++ ": expected no marks, got "
+        ++ String.concat(~sep="; ", List.map(~f=ProofMark.show, marks))
+        ++ "\n--- proof dump ---\n"
+        ++ dump(pm, proof),
+      )
+    };
+
+  let check_status = (msg, expected: ProofMap.full_status, pm, proof) => {
+    let actual = ProofMap.full_status_of_proof(pm, proof);
+    if (actual != expected) {
+      Alcotest.fail(
+        msg
+        ++ "\nexpected: "
+        ++ ProofMap.show_full_status(expected)
+        ++ "\ngot:      "
+        ++ ProofMap.show_full_status(actual)
+        ++ "\n--- proof dump ---\n"
+        ++ dump(pm, proof),
+      );
+    };
+  };
+
+  let check_proven = (msg, pm, proof) =>
+    check_status(msg, ProofMap.Proven, pm, proof);
+
+  /* Tests leave lemmas unfinished (`proof ?`) to use them as axioms. */
+  let check_proven_given_lemmas = check_proven;
+
+  let check_obligation_count = (msg, expected: int, pm, proof) => {
+    let count = List.length(ProofMap.obligations_of_proof(pm, proof));
+    if (count != expected) {
+      Alcotest.fail(
+        msg
+        ++ "\nexpected "
+        ++ string_of_int(expected)
+        ++ " obligations, got "
+        ++ string_of_int(count)
+        ++ "\n--- proof dump ---\n"
+        ++ dump(pm, proof),
+      );
+    };
+  };
+};
+include Harness;
+
+let proof_id_of = (elab: Exp.t): Id.t =>
+  switch (find_theorem_proof(elab)) {
+  | Some(p) => Proof.rep_id(p)
+  | None => Alcotest.fail("no theorem found in elaborated expression")
+  };
+
+/* The entry of the step a theorem's proof focuses on. */
+let focused_entry = (state: EvaluatorState.t, elab: Exp.t): ProofMap.entry =>
+  switch (proof_of(elab).term) {
+  | Focus({body, _}) =>
+    switch (
+      ProofMap.lookup(
+        Proof.rep_id(body),
+        EvaluatorState.get_proof_map(state),
+      )
+    ) {
+    | Some(entry) => entry
+    | None => Alcotest.fail("no proof-map entry for the focused step")
+    }
+  | _ => Alcotest.fail("the proof is not a focus")
+  };
+
+/* A parenthesized redex has one hidden transition before the visible
+ * arithmetic step. auto_incoming stores (justification, resulting_exp):
+ * the expression is therefore the result of removing parentheses, not
+ * the input that still contains them. */
+let test_leading_auto_step_trace = () => {
+  let src = {|theorem t = (1 + 2) == 3 proof from (1 + 2) do step end in t|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let entry = focused_entry(state, elab);
+  check_exp(
+    "incoming precedes hidden step",
+    "(1 + 2)",
+    require_exp("expected incoming", entry.incoming),
+  );
+  switch (entry.auto_incoming) {
+  | [("remove parentheses", resulting_exp)] =>
+    check_exp(
+      "auto_incoming expression follows hidden step",
+      "1 + 2",
+      resulting_exp,
+    )
+  | _ => Alcotest.fail("expected one leading remove-parentheses transition")
+  };
+  Alcotest.check(
+    Alcotest.int,
+    "no hidden transitions follow visible arithmetic",
+    0,
+    List.length(entry.auto_outgoing),
+  );
+  check_exp(
+    "outgoing follows visible arithmetic",
+    "3",
+    require_exp("expected outgoing", entry.outgoing),
+  );
+};
+
+/* Selecting the conditional branch is the visible step; removing the
+ * selected branch's parentheses is hidden afterward. auto_outgoing stores
+ * (input_exp, justification), so it must retain the still-parenthesized
+ * input rather than the result of the hidden transition. */
+let test_trailing_auto_step_trace = () => {
+  let src = {|theorem t = (if true then (3) else 4) == 3 proof from (if true then (3) else 4) do step end in t|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let entry = focused_entry(state, elab);
+  switch (entry.auto_outgoing) {
+  | [(input_exp, "remove parentheses")] =>
+    check_exp(
+      "auto_outgoing expression precedes hidden step",
+      "(3)",
+      input_exp,
+    )
+  | _ =>
+    Alcotest.fail(
+      "expected one trailing remove-parentheses transition: "
+      ++ ProofMap.show_entry(entry),
+    )
+  };
+  check_exp(
+    "outgoing follows trailing lookup",
+    "3",
+    require_exp("expected outgoing", entry.outgoing),
+  );
+};
+
+/* Reflexivity axiom on a closed equality: outgoing of the top-level
+ * proof should be `true`, giving a checkmark. */
+let test_refl_checkmark = () => {
+  let src = {|theorem t = 1 == 1 proof from 1 == 1 do rewrite refl end end in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pm = EvaluatorState.get_proof_map(state);
+  Alcotest.check(
+    Alcotest.option(bool),
+    "refl proof should be checkmark",
+    Some(true),
+    ProofMap.status_of_proof(pm, proof_of(elab)),
+  );
+};
+
+/* A theorem with outer universal quantifiers: the foralls are
+ * auto-introduced, so a bare reflexivity proof on the conclusion proves
+ * the theorem (outgoing `true`) without needing an explicit `forall`
+ * proof step. */
+let test_refl_forall_checkmark = () => {
+  let src = {|theorem t = forall x -> x == x proof from x == x do rewrite refl end end in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pm = EvaluatorState.get_proof_map(state);
+  Alcotest.check(
+    Alcotest.option(bool),
+    "forall reflexivity proof should be checkmark",
+    Some(true),
+    ProofMap.status_of_proof(pm, proof_of(elab)),
+  );
+};
+
+/* An empty-hole proof acts as the identity (recovery): the goal passes
+ * through unchanged, so an unreduced goal stays unproven. */
+let test_empty_hole_nothing = () => {
+  let src = {|theorem t = 1 + 1 == 2 proof ? in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  Alcotest.check(
+    Alcotest.option(bool),
+    "empty-hole proof should be nothing",
+    None,
+    ProofMap.status_of_proof(pm, proof),
+  );
+  /* The hole passes the goal through rather than going dark. */
+  let outgoing =
+    switch (ProofMap.lookup(Proof.rep_id(proof), pm)) {
+    | Some({outgoing, _}) => outgoing
+    | None => None
+    };
+  Alcotest.check(
+    Alcotest.bool,
+    "empty-hole proof passes the goal through",
+    true,
+    outgoing != None,
+  );
+};
+
+/* A hole-free but unsuccessful proof of a false statement: the axiom
+ * doesn't apply, so outgoing is None. That is not a disproof
+ * (`Some(false)` requires outgoing `false`), and it must not be marked
+ * proven either — status stays `None`. */
+let test_false_goal_not_checkmark = () => {
+  let src = {|theorem t = 1 == 2 proof from 1 == 2 do rewrite refl end end in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  Alcotest.check(
+    Alcotest.bool,
+    "proof has no EmptyHole/Invalid/MultiHole",
+    false,
+    Proof.has_hole(proof),
+  );
+  Alcotest.check(
+    Alcotest.option(bool),
+    "failed proof is neither proven nor disproven",
+    None,
+    ProofMap.status_of_proof(pm, proof),
+  );
+};
+
+/* A state-merge round-trip: append a freshly-evaluated state (carrying a
+ * proof-map entry) onto an empty base and check the entry survives the
+ * merge. */
+let test_append_proof_map = () => {
+  let src = {|theorem t = 1 == 1 proof from 1 == 1 do rewrite refl end end in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pid = proof_id_of(elab);
+  let pm = EvaluatorState.get_proof_map(state);
+  /* Merge the evaluated state onto a fresh empty base; the proof_map
+   * should be carried through the append. */
+  let merged = EvaluatorState.append(EvaluatorState.empty, state);
+  let pm_merged = EvaluatorState.get_proof_map(merged);
+  Alcotest.check(
+    Alcotest.bool,
+    "merged proof map has entry for proof id",
+    ProofMap.lookup(pid, pm_merged) != None,
+    ProofMap.lookup(pid, pm) != None,
+  );
+};
+
+/* --- Proof-mark tests ---------------------------------------------
+ *
+ * Each test exercises a specific `ProofMark.t` variant by constructing
+ * a theorem whose inner proof step should fail in the expected way,
+ * then asserts that the proof-map marks at the inner step's id include
+ * the right mark kind. `proof-mark error_ids` must also surface that id. */
+
+/* The proof-map error_ids list must include the id of any marked sub-term
+ * — this drives the red shard overlay in the code view. */
+let marked_id_is_surfaced = (pm: ProofMap.t, proof: Proof.t): bool =>
+  switch (find_marked_sub(pm, proof)) {
+  | Some((id, _)) => List.mem(ProofMap.error_ids(pm), id, ~equal=Id.equal)
+  | None => false
+  };
+
+/* UnknownEquality: an axiom that names a rule not in scope. */
+let test_unknown_equality_mark = () => {
+  let src = {|theorem t = 1 == 1 proof from 1 == 1 do rewrite bogus end end in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  Alcotest.check(
+    Alcotest.bool,
+    "UnknownEquality mark is emitted",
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
+    Alcotest.bool,
+    "marked id appears in ProofMap.error_ids",
+    true,
+    marked_id_is_surfaced(pm, proof),
+  );
+};
+
+/* PatternNotFound: axiom's at_exp pattern isn't present at the
+ * requested occurrence in the incoming goal. */
+let test_pattern_not_found_mark = () => {
+  let src = {|theorem t = 1 == 1 proof from 5 == 5 do rewrite refl end end in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  Alcotest.check(
+    Alcotest.bool,
+    "PatternNotFound mark is emitted",
+    true,
+    has_mark_kind(
+      pm,
+      proof,
+      fun
+      | ProofMark.PatternNotFound(_) => true
+      | _ => false,
+    ),
+  );
+};
+
+/* Rewrite (AlgebriteStep) should locate the `at_exp` pattern in the
+ * incoming goal. Here `x + x` is literally the left-hand side of the
+ * goal `x + x == 2 * x`, so occurrence 0 must be found and no
+ * PatternNotFound mark should be emitted. */
+let test_rewrite_finds_pattern = () => {
+  let src = {|theorem t = forall x -> x + x == 2 * x proof from x + x do algebra 2 * x end end in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  Alcotest.check(
+    Alcotest.bool,
+    "algebra must find `x + x` (no PatternNotFound mark)",
+    false,
+    has_mark_kind(
+      pm,
+      proof,
+      fun
+      | ProofMark.PatternNotFound(_) => true
+      | _ => false,
+    ),
+  );
+};
+
+/* A focus ordinal counts occurrences in the goal as written: the goal
+ * `sum == fold_left(_, sum, 0)` has one `0`, though `sum`'s body has
+ * more. */
+let rewrite_zero_src = {|let plus = fun (x,y) -> x + y in
+let sum(xs) = case xs
+| [] => 0
+| x::xs => x + sum(xs)
+end
+in
+
+theorem t =
+    sum == fold_left(_, sum, 0)
+proof
+    from 0 do algebra 0 + 0 end end
+in t|};
+
+let test_rewrite_zero_as_written = () => {
+  let (state, _, elab) = rewrite_zero_src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  let entry =
+    switch (ProofMap.lookup(Proof.rep_id(proof), pm)) {
+    | Some(entry) => entry
+    | None => Alcotest.fail("no proof-map entry for the rewrite")
+    };
+  check_exp(
+    "the goal's own `0` is the one rewritten",
+    "sum == fold_left(_, sum, 0 + 0)",
+    require_exp("expected outgoing", entry.outgoing),
+  );
+};
+
+/* Same as above but under `use Nat`, which sets the numeric operator
+ * mode to Nat, so both the goal's `x + x` and the rewrite's `at_exp`
+ * must elaborate to Nat(Plus) and still match. This needs the proof
+ * term's expressions to be elaborated too. */
+let test_rewrite_finds_pattern_nat = () => {
+  let src = {|use Nat in theorem t = forall x -> x + x == 2 * x proof from x + x do algebra 2 * x end end in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  Alcotest.check(
+    Alcotest.bool,
+    "algebra under `use Nat` must find `x + x` (no PatternNotFound mark)",
+    false,
+    has_mark_kind(
+      pm,
+      proof,
+      fun
+      | ProofMark.PatternNotFound(_) => true
+      | _ => false,
+    ),
+  );
+};
+
+/* NothingToStep: an eval step on a fully-normalised subterm. The literal
+ * `1` has no reducible step under the evaluator. */
+let test_nothing_to_step_mark = () => {
+  let src = {|theorem t = 1 == 1 proof from 1 do step end in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  Alcotest.check(
+    Alcotest.bool,
+    "NothingToStep mark is emitted",
+    true,
+    has_mark_kind(
+      pm,
+      proof,
+      fun
+      | ProofMark.NothingToStep => true
+      | _ => false,
+    ),
+  );
+};
+
+/* ExpectedForallGoal: a `forall` proof when the goal isn't a forall. */
+let test_expected_forall_goal_mark = () => {
+  let src = {|theorem t = 1 == 1 proof forall x => from 1 == 1 do rewrite refl end end in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  Alcotest.check(
+    Alcotest.bool,
+    "ExpectedForallGoal mark is emitted",
+    true,
+    has_mark_kind(
+      pm,
+      proof,
+      fun
+      | ProofMark.ExpectedForallGoal => true
+      | _ => false,
+    ),
+  );
+};
+
+/* MissingIncoming: once a step breaks propagation, the next step in a
+ * sequence should record MissingIncoming against its own id. */
+let test_missing_incoming_mark = () => {
+  /* The first axiom is bogus: it records a mark but passes the goal
+   * through, so the second axiom still acts on `1 == 1` and succeeds.
+   * The proof reaches `true`, but the broken step keeps it from counting
+   * as proven. */
+  let src = {|theorem t = 1 == 1 proof from 1 == 1 do rewrite bogus end end; from 1 == 1 do rewrite refl end end in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  /* No step goes dark: nothing carries MissingIncoming. */
+  let rec scan = (p: Proof.t): bool => {
+    let here =
+      List.exists(
+        ~f=
+          fun
+          | ProofMark.MissingIncoming => true
+          | _ => false,
+        ProofMap.marks_of(Proof.rep_id(p), pm),
+      );
+    here
+    || (
+      switch (p.term) {
+      | Seq(a, b) => scan(a) || scan(b)
+      | _ => false
+      }
+    );
+  };
+  Alcotest.check(
+    Alcotest.bool,
+    "broken step recovers instead of blocking the second step",
+    false,
+    scan(proof),
+  );
+  /* The second step ran against the passed-through goal and reduced it
+   * to `true`... */
+  let outgoing =
+    switch (ProofMap.lookup(Proof.rep_id(proof), pm)) {
+    | Some({outgoing: Some(e), _}) => Some(e)
+    | _ => None
+    };
+  Alcotest.check(
+    Alcotest.bool,
+    "later step still ran on the recovered goal",
+    true,
+    switch (outgoing) {
+    | Some(e) => Exp.fast_equal(e, Exp.temp(Atom(Bool(true))))
+    | None => false
+    },
+  );
+  /* ...but a proof with a broken step in it is not proven. */
+  Alcotest.check(
+    Alcotest.option(bool),
+    "broken-but-recovered proof is not marked proven",
+    None,
+    ProofMap.status_of_proof(pm, proof),
+  );
+};
+
+/* Chained eval steps: each step's outgoing feeds the next. */
+let test_one_eval_step_outgoing = () => {
+  let src = {|theorem thm = 1 + 4 == 5 proof from 1 + 4 do step end in thm|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let entry = proof_entry(state, elab);
+  check_exp(
+    "one-step outgoing",
+    "5 == 5",
+    require_exp("expected outgoing", entry.outgoing),
+  );
+};
+
+let test_two_eval_steps_outgoing = () => {
+  let src = {|theorem thm = 1 + 4 == 5 proof from 1 + 4 do step end; from 5 == 5 do step end in thm|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let entry = proof_entry(state, elab);
+  check_exp(
+    "two-step outgoing",
+    "true",
+    require_exp("expected outgoing", entry.outgoing),
+  );
+};
+
+/* A theorem mid-edit (body after `in` still empty) must still get its
+   proof checked into the proof map. */
+let test_empty_body_still_checked = () => {
+  let src = "theorem thm = 1 + 4 == 5 proof \nfrom 1 + 4 do step end\n  in";
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let entry = proof_entry(state, elab);
+  check_exp(
+    "empty-body one-step outgoing",
+    "5 == 5",
+    require_exp("expected outgoing (empty body)", entry.outgoing),
+  );
+};
+
+/* MalformedProofTerm: unparseable text in proof position is an error,
+ * unlike an EmptyHole (an intentionally-incomplete proof, unmarked). */
+let test_malformed_proof_term_mark = () => {
+  let src = {|theorem t = 1 == 1 proof 1 + 1 in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  Alcotest.check(
+    Alcotest.bool,
+    "MalformedProofTerm mark is emitted",
+    true,
+    has_mark_kind(
+      pm,
+      proof,
+      fun
+      | ProofMark.MalformedProofTerm => true
+      | _ => false,
+    ),
+  );
+};
+
+let test_empty_hole_proof_unmarked = () => {
+  let src = {|theorem t = 1 == 1 proof ? in t|};
+  let uexp = parse_exp(src);
+  let (state, _, elab) = eval_with_proof(uexp);
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  Alcotest.check(
+    Alcotest.bool,
+    "an empty-hole proof carries no mark",
+    true,
+    find_marked_sub(pm, proof) == None,
+  );
+};
+
+/* Direction survives the axiom surface syntax: `rewriteleft` parses to a
+ * Left-direction step, and printing + reparsing preserves it. */
+let axiom_direction_of = (p: Proof.t): option(Util.Direction.t) => {
+  let rec go = (p: Proof.t): option(Util.Direction.t) =>
+    switch (p.term) {
+    | AxiomStep({direction, _}) => Some(direction)
+    | Seq(p1, p2) =>
+      switch (go(p1)) {
+      | Some(_) as d => d
+      | None => go(p2)
+      }
+    | Forall(_, body) => go(body)
+    | _ => None
+    };
+  go(p);
+};
+
+let test_axiom_direction_roundtrip = () => {
+  let src = {|theorem t = 1 == 1 proof rewriteleft refl end in t|};
+  let direction_of = (e: Exp.t): option(Util.Direction.t) =>
+    switch (find_theorem_proof(e)) {
+    | Some(p) => axiom_direction_of(p)
+    | None => None
+    };
+  let uexp = parse_exp(src);
+  Alcotest.check(
+    Alcotest.bool,
+    "rewriteleft parses to a Left-direction step",
+    true,
+    direction_of(uexp) == Some(Util.Direction.Left),
+  );
+  let reparsed = parse_exp(print_exp(uexp));
+  Alcotest.check(
+    Alcotest.bool,
+    "direction survives print + reparse",
+    true,
+    direction_of(reparsed) == Some(Util.Direction.Left),
+  );
+};
+
+/* --- Assume / obligation tests -------------------------------------
+ *
+ * `assume <name> = <exp> => <proof>` hypothesizes <exp> for the sub-proof and
+ * incurs a sequent obligation, recorded on the assume node's proof-map
+ * entry with discharge provenance. `full_status_of_proof` refines
+ * `status_of_proof` with the obligation-aware `ProvenModulo`. */
+
+/* (a) An unused, undischargeable assumption: the proof still reaches
+ * `true` (`status_of_proof` is unaffected), but full status is
+ * ProvenModulo with exactly one pending obligation `1 == 2`. (The
+ * assumption is closed but evaluates to `false`, so closed evaluation
+ * doesn't discharge it; a closed `true` assumption would discharge as
+ * `Evaluated`, see the next test.) */
+/* (a') Closed evaluation: a closed assumption that evaluates to `true`
+ * discharges as `Evaluated`, so the theorem is fully Proven despite the
+ * assumption. */
+/* Closed evaluation never runs a recursive function, whether the goal
+ * calls it directly, through a non-recursive closure or as a builtin. */
+let check_assume_stays_pending = (prefix: string, fact: string, ()) => {
+  let src =
+    prefix
+    ++ "theorem t = 1 == 1 proof have "
+    ++ fact
+    ++ " proof ? => from 1 == 1 do rewrite refl end end in t";
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  Alcotest.check(
+    Alcotest.bool,
+    "the obligation stays Pending",
+    true,
+    switch (ProofMap.obligations_of_proof(pm, proof_of(elab))) {
+    | [ob] => ob.discharge == Obligation.Pending
+    | _ => false
+    },
+  );
+};
+
+let countdown = "let r = fun (n : Int) -> if n == 0 then 0 else r(n - 1) in ";
+
+/* (c) A nested assume of an identical proposition: the inner obligation
+ * discharges Remote against the outer hypothesis by lookup, so two
+ * obligations are recorded but only one is pending. (`1 == 2` evaluates
+ * to `false`, so the outer one stays pending.) */
+/* (d) An assume-free proof has no obligations and full status
+ * Proven. */
+let test_no_assume_full_status_proven = () => {
+  let src = {|theorem t = 1 == 1 proof from 1 == 1 do rewrite refl end end in t|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of(elab);
+  Alcotest.check(
+    Alcotest.int,
+    "no obligations recorded",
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
+/* --- Implication ---------------------------------------------------- */
+
+/* `==>` parses right-associative, just below `||`, and round-trips
+ * through printing. */
+let test_implies_parse_and_roundtrip = () => {
+  let same = (msg, a, b) =>
+    Alcotest.check(
+      Alcotest.bool,
+      msg,
+      true,
+      Exp.fast_equal(parse_exp(a), parse_exp(b)),
+    );
+  let diff = (msg, a, b) =>
+    Alcotest.check(
+      Alcotest.bool,
+      msg,
+      false,
+      Exp.fast_equal(parse_exp(a), parse_exp(b)),
+    );
+  same(
+    "==> binds looser than ==",
+    "a == b ==> c == d",
+    "(a == b) ==> (c == d)",
+  );
+  same("==> is right-associative", "a ==> b ==> c", "a ==> (b ==> c)");
+  diff("==> is not left-associative", "a ==> b ==> c", "(a ==> b) ==> c");
+  same(
+    "==> binds looser than ||",
+    "a || b ==> c || d",
+    "(a || b) ==> (c || d)",
+  );
+  let roundtrip = src => {
+    let e = parse_exp(src);
+    Alcotest.check(
+      Alcotest.bool,
+      "round-trip: " ++ src,
+      true,
+      Exp.fast_equal(e, parse_exp(print_exp(e))),
+    );
+  };
+  roundtrip("a == b ==> c == d");
+  roundtrip("a ==> b ==> c");
+  roundtrip("(a ==> b) ==> c");
+};
+
+/* Conditional rule via `==>`: a use site with a closed
+ * instantiation incurs the instantiated antecedent, which closed evaluation
+ * discharges (`Evaluated`), so full status is Proven. */
+let test_conditional_rule_closed_discharges = () => {
+  let src = {|theorem inv = forall x -> x != 0 ==> x == x proof ? in theorem u = 2 == 2 proof from 2 do rewrite inv end end; from 2 == 2 do rewrite refl end end in u|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  let use_proof = proof_of_named("u", elab);
+  let obs = ProofMap.obligations_of_proof(pm, use_proof);
+  Alcotest.check(
+    Alcotest.int,
+    "the use site incurs one obligation",
+    1,
+    List.length(obs),
+  );
+  switch (obs) {
+  | [ob] =>
+    check_exp("the obligation is the instantiated guard", "2 != 0", ob.goal);
+    Alcotest.check(
+      Alcotest.bool,
+      "discharged by closed evaluation",
+      true,
+      ob.discharge == Obligation.Evaluated,
+    );
+  | _ => ()
+  };
+  Alcotest.check(
+    Alcotest.bool,
+    "use is fully Proven",
+    true,
+    ProofMap.full_status_of_proof(pm, use_proof) == ProofMap.Proven,
+  );
+};
+
+/* Same rule with an open instantiation: the instantiated guard can't be
+ * evaluated (open goals never are) and nothing in scope covers it, so it
+ * is Pending and the use is ProvenModulo. */
+let test_conditional_rule_open_pending = () => {
+  let src = {|theorem inv = forall x -> x != 0 ==> x == x proof ? in theorem u = forall y -> y == y proof from y do rewrite inv end end; from y == y do rewrite refl end end in u|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  let use_proof = proof_of_named("u", elab);
+  switch (ProofMap.full_status_of_proof(pm, use_proof)) {
+  | ProvenModulo([ob]) =>
+    check_exp("pending obligation is the open guard", "y != 0", ob.goal)
+  | other =>
+    Alcotest.fail(
+      "expected ProvenModulo with one pending obligation, got: "
+      ++ ProofMap.show_full_status(other),
+    )
+  };
+};
+
+/* Underdetermined instantiation: a conditional rule whose assumption
+ * mentions a metavariable (`k`) the conclusion match cannot fix is
+ * refused with UnderdeterminedInstantiation. */
+let test_underdetermined_instantiation = () => {
+  let src = {|theorem r = forall x -> forall k -> k != 0 ==> x == x proof ? in theorem u = 2 == 2 proof from 2 do rewrite r end end in u|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  let use_proof = proof_of_named("u", elab);
+  Alcotest.check(
+    Alcotest.bool,
+    "UnderdeterminedInstantiation mark is emitted",
+    true,
+    has_mark_kind(
+      pm,
+      use_proof,
+      fun
+      | ProofMark.UnderdeterminedInstantiation(_) => true
+      | _ => false,
+    ),
+  );
+};
+
+/* Built-in Kleene axioms are usable as ordinary axiom steps. */
+let test_kleene_axiom_and_comm = () => {
+  let src = {|theorem t = (true && false) == (false && true) proof from true && false do rewrite and_comm end end; from (false && true) == (false && true) do rewrite refl end end in t|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  Alcotest.check(
+    Alcotest.bool,
+    "and_comm proof is Proven",
+    true,
+    ProofMap.full_status_of_proof(pm, proof_of(elab)) == ProofMap.Proven,
+  );
+};
+
+let test_kleene_axiom_impl_def = () => {
+  let src = {|theorem t = forall p -> forall q -> (p ==> q) == (!p || q) proof from p ==> q do rewrite impl_def end end; from (!p || q) == (!p || q) do rewrite refl end end in t|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  Alcotest.check(
+    Alcotest.bool,
+    "impl_def proof is Proven",
+    true,
+    ProofMap.full_status_of_proof(pm, proof_of(elab)) == ProofMap.Proven,
+  );
+};
+
+/* ---- Pattern targets in `on`/`at` slots ----------------------------
+ *
+ * The target slot of a proof step accepts a pattern with `$e`/`$v`/`$x`
+ * metavariables (MetaVar), reusing the stepper filter convention. The
+ * matched *concrete* subterm is what gets rewritten or evaluated, so
+ * these tests assert the same outcomes as their ground-quote
+ * neighbours above.
+ */
+
+/* `rewrite refl at 0 on $e == $e` in place of the exact quote: the
+ * pattern locates the equation, and the axiom still applies to the
+ * concrete `1 == 1` it matched. Compare test_refl_checkmark. */
+let test_pattern_refl_checkmark = () => {
+  let src = {|theorem t = 1 == 1 proof from $e == $e do rewrite refl end end in t|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  Alcotest.check(
+    Alcotest.option(bool),
+    "pattern-target refl proof should be checkmark",
+    Some(true),
+    ProofMap.status_of_proof(pm, proof_of(elab)),
+  );
+};
+
+/* The same under a binder: the pattern doesn't have to name `x`, so
+ * renaming the statement's variable doesn't break the proof. Compare
+ * test_refl_forall_checkmark. */
+let test_pattern_refl_forall_checkmark = () => {
+  let src = {|theorem t = forall x -> x == x proof from $e == $e do rewrite refl end end in t|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  Alcotest.check(
+    Alcotest.option(bool),
+    "pattern-target forall refl proof should be checkmark",
+    Some(true),
+    ProofMap.status_of_proof(pm, proof_of(elab)),
+  );
+};
+
+/* An eval step whose target is a pattern: `$e + $e` locates `1 + 2`
+ * and the concrete subterm is what steps. Compare
+ * test_leading_auto_step_trace, which quotes `(1 + 2)` exactly. */
+let test_pattern_eval_step_outgoing = () => {
+  let src = {|theorem t = (1 + 2) == 3 proof from $e + $e do step end in t|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let entry = proof_entry(state, elab);
+  check_exp(
+    "pattern-target eval step reaches the same outgoing",
+    "3 == 3",
+    require_exp("expected outgoing", entry.outgoing),
+  );
+};
+
+/* `$v` is value-restricted, so it discriminates where `$e` would not:
+ * in `(1 + 2) + (3 + 4)` the outer sum has non-value operands, so it is
+ * not a `$v + $v` match and only the two inner sums are. This also
+ * exercises `at n` among *pattern* matches, which count left to
+ * right, so `at 2` is the right sum. */
+let test_pattern_value_metavar_indexing = () => {
+  let src = {|theorem t = (1 + 2) + (3 + 4) == 10 proof from $v + $v at 2 do step end in t|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let entry = proof_entry(state, elab);
+  check_exp(
+    "second $v + $v match is the right-hand sum",
+    "(1 + 2) + 7 == 10",
+    require_exp("expected outgoing", entry.outgoing),
+  );
+};
+
+/* A pattern that matches nothing is reported exactly like a missing
+ * exact quote. Compare the PatternNotFound test for `5 == 5`. */
+let test_pattern_not_found = () => {
+  let src = {|theorem t = 1 == 1 proof from $e + $e do rewrite refl end end in t|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  Alcotest.check(
+    Alcotest.bool,
+    "unmatched pattern target is a PatternNotFound",
+    true,
+    has_mark_kind(
+      pm,
+      proof_of(elab),
+      fun
+      | ProofMark.PatternNotFound(_) => true
+      | _ => false,
+    ),
+  );
+};
+
+/* Metavariables in a target slot must not read as free variables: the
+ * statics case that covers stepper filters covers these slots too, so
+ * the program has no free-variable mark. */
+let test_pattern_metavar_not_free = () => {
+  let src = {|theorem t = 1 == 1 proof from $e == $e do rewrite refl end end in t|};
+  let (statics, _) = statics_and_elab(parse_exp(src));
+  let free =
+    Id.Map.exists(
+      (_, info) =>
+        switch (info) {
+        | Info.InfoExp({marks, _}) =>
+          List.exists(
+            ~f=
+              fun
+              | Mark.Free(name) => MetaVar.is_meta_name(name)
+              | _ => false,
+            marks,
+          )
+        | _ => false
+        },
+      statics,
+    );
+  Alcotest.check(
+    Alcotest.bool,
+    "no metavariable is marked free",
+    false,
+    free,
+  );
+};
+
+/* --- Proofs are not values ------------------------------------------
+ *
+ * Theorems and hypotheses live in their own context namespace, not as
+ * values. The statics side is tested in Test_Statics_Proof; these two
+ * test the checker, which reads the same `Ctx.TheoremEntry` entries.
+ */
+
+/* A `let` of the same name after the theorem doesn't hide the theorem
+ * from a citation: `rewrite lem` resolves in the theorem namespace, which
+ * the value binding can't shadow. */
+let test_citation_survives_value_shadowing = () => {
+  /* `lem` states `1 + 1 == 2`, so citing it rewrites `1 + 1` to `2`;
+     `g`'s goal then evaluates to `true`. The `let lem = 5` in between
+     rebinds the name in the value namespace only. */
+  let src = {|theorem lem = 1 + 1 == 2 proof from 1 + 1 do step end; from 2 == 2 do rewrite refl end end in let lem = 5 in theorem g = (1 + 1) + 1 == 3 proof from 1 + 1 do rewrite lem end end; from 2 + 1 do step end; from 3 == 3 do rewrite refl end end in lem|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of_named("g", elab);
+  /* The citation resolves. */
+  Alcotest.check(
+    Alcotest.bool,
+    "`rewrite lem` is not an unknown equality with `lem` rebound",
+    false,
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
+    "`rewrite lem` still applies with `lem` rebound to a value",
+    Some(true),
+    ProofMap.status_of_proof(pm, proof),
+  );
+};
+
+/* A theorem name is not a value, so in `theorem t = ... in t` the body
+ * is an ordinary expression (with `t` free), and the theorem is still
+ * checked: the proof map is populated. */
+let test_theorem_body_is_ordinary_code = () => {
+  let src = {|theorem t = 1 == 1 proof from 1 == 1 do rewrite refl end end in 7|};
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of_named("t", elab);
+  Alcotest.check(
+    Alcotest.option(bool),
+    "the theorem is still checked when the body ignores its name",
+    Some(true),
+    ProofMap.status_of_proof(pm, proof),
+  );
+};
+
+/* An induction steps to its conclusion, `true`, once its cases cover the
+ * scrutinee, so the row after it never repeats the goal; a case still
+ * open keeps the proof incomplete. */
+let test_unfinished_induction_steps_to_true = () => {
+  let (pm, proof) =
+    run(
+      {|theorem t = forall xs : [Int] -> xs == xs proof induction xs | [] => from [] == [] do rewrite refl end end | y :: ys => ? end in t|},
+    );
+  let outgoing =
+    switch (ProofMap.lookup(Proof.rep_id(proof), pm)) {
+    | Some({outgoing: Some(e), _}) => print_exp(e)
+    | _ => "<none>"
+    };
+  Alcotest.check(Alcotest.string, "outgoing", "true", outgoing);
+  check_status("an open case", ProofMap.Incomplete, pm, proof);
+};
+
+let tests = (
+  "Evaluator.ProofMap",
+  [
+    test_case(
+      "one eval step's outgoing feeds the goal",
+      `Quick,
+      test_one_eval_step_outgoing,
+    ),
+    test_case(
+      "two chained eval steps discharge the goal",
+      `Quick,
+      test_two_eval_steps_outgoing,
+    ),
+    test_case(
+      "empty theorem body still checks the proof",
+      `Quick,
+      test_empty_body_still_checked,
+    ),
+    test_case(
+      "eval trace records leading hidden transition",
+      `Quick,
+      test_leading_auto_step_trace,
+    ),
+    test_case(
+      "eval trace records trailing hidden transition",
+      `Quick,
+      test_trailing_auto_step_trace,
+    ),
+    test_case("refl produces checkmark", `Quick, test_refl_checkmark),
+    test_case(
+      "forall refl produces checkmark",
+      `Quick,
+      test_refl_forall_checkmark,
+    ),
+    test_case("empty hole produces nothing", `Quick, test_empty_hole_nothing),
+    test_case(
+      "false goal is not marked as proven",
+      `Quick,
+      test_false_goal_not_checkmark,
+    ),
+    test_case("append carries proof_map", `Quick, test_append_proof_map),
+    test_case(
+      "unknown equality emits mark",
+      `Quick,
+      test_unknown_equality_mark,
+    ),
+    test_case(
+      "pattern-not-found emits mark",
+      `Quick,
+      test_pattern_not_found_mark,
+    ),
+    test_case("algebra finds pattern", `Quick, test_rewrite_finds_pattern),
+    test_case(
+      "a focus ordinal counts occurrences as written",
+      `Quick,
+      test_rewrite_zero_as_written,
+    ),
+    test_case(
+      "algebra finds pattern under use Nat",
+      `Quick,
+      test_rewrite_finds_pattern_nat,
+    ),
+    test_case(
+      "nothing-to-step emits mark",
+      `Quick,
+      test_nothing_to_step_mark,
+    ),
+    test_case(
+      "expected forall goal emits mark",
+      `Quick,
+      test_expected_forall_goal_mark,
+    ),
+    test_case(
+      "missing-incoming propagates to later step",
+      `Quick,
+      test_missing_incoming_mark,
+    ),
+    test_case(
+      "malformed proof term emits mark",
+      `Quick,
+      test_malformed_proof_term_mark,
+    ),
+    test_case(
+      "empty-hole proof stays unmarked",
+      `Quick,
+      test_empty_hole_proof_unmarked,
+    ),
+    test_case(
+      "rewrite direction survives round trip",
+      `Quick,
+      test_axiom_direction_roundtrip,
+    ),
+    test_case(
+      "assume-free proof is Proven with no obligations",
+      `Quick,
+      test_no_assume_full_status_proven,
+    ),
+    test_case(
+      "closed evaluation doesn't run a recursive function",
+      `Quick,
+      check_assume_stays_pending(countdown, "r(3) == 0"),
+    ),
+    test_case(
+      "closed evaluation doesn't run a closure that recurses",
+      `Quick,
+      check_assume_stays_pending(
+        countdown ++ "let h = fun (n : Int) -> r(n) in ",
+        "h(3) == 0",
+      ),
+    ),
+    test_case(
+      "closed evaluation doesn't run a recursive builtin",
+      `Quick,
+      check_assume_stays_pending("", "length([1, 2]) == 2"),
+    ),
+    test_case(
+      "==> parses and round-trips",
+      `Quick,
+      test_implies_parse_and_roundtrip,
+    ),
+    test_case(
+      "conditional rule: closed instantiation discharges Evaluated",
+      `Quick,
+      test_conditional_rule_closed_discharges,
+    ),
+    test_case(
+      "conditional rule: open instantiation stays Pending",
+      `Quick,
+      test_conditional_rule_open_pending,
+    ),
+    test_case(
+      "underdetermined instantiation is refused",
+      `Quick,
+      test_underdetermined_instantiation,
+    ),
+    test_case(
+      "Kleene axiom and_comm is usable",
+      `Quick,
+      test_kleene_axiom_and_comm,
+    ),
+    test_case(
+      "Kleene axiom impl_def is usable",
+      `Quick,
+      test_kleene_axiom_impl_def,
+    ),
+    test_case(
+      "pattern target: $e == $e proves reflexivity",
+      `Quick,
+      test_pattern_refl_checkmark,
+    ),
+    test_case(
+      "pattern target: $e == $e under a binder",
+      `Quick,
+      test_pattern_refl_forall_checkmark,
+    ),
+    test_case(
+      "pattern target: eval $e + $e reaches the same outgoing",
+      `Quick,
+      test_pattern_eval_step_outgoing,
+    ),
+    test_case(
+      "pattern target: $v is value-restricted and `at` indexes matches",
+      `Quick,
+      test_pattern_value_metavar_indexing,
+    ),
+    test_case(
+      "pattern target: an unmatched pattern is PatternNotFound",
+      `Quick,
+      test_pattern_not_found,
+    ),
+    test_case(
+      "pattern target: metavariables are not free variables",
+      `Quick,
+      test_pattern_metavar_not_free,
+    ),
+    test_case(
+      "namespace separation: citation survives value shadowing",
+      `Quick,
+      test_citation_survives_value_shadowing,
+    ),
+    test_case(
+      "namespace separation: theorem body is ordinary code",
+      `Quick,
+      test_theorem_body_is_ordinary_code,
+    ),
+    test_case(
+      "an unfinished induction steps to true and stays incomplete",
+      `Quick,
+      test_unfinished_induction_steps_to_true,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_Focus.re</code> · `from … at n do … end` tests.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Focus.re" summary="`from … at n do … end` tests." baseBlob="cabb9f052e7aee892e96a9d054bb5d678875eaf3" -->

```diff
@@ -0,0 +1,367 @@
+open Alcotest;
+open Language;
+open Test_ProofMap.Harness;
+
+/* `from <selector> at <n> do <steps> end`: the steps act on one
+ * occurrence of the selector, and their result is put back in the goal.
+ * The rewrite steps themselves act only at the root of their goal. */
+
+let outgoing = (pm: ProofMap.t, p: Proof.t): string =>
+  switch (ProofMap.lookup(Proof.rep_id(p), pm)) {
+  | Some({outgoing: Some(e), _}) => print_exp(e)
+  | _ => Alcotest.fail("no outgoing goal recorded\n" ++ dump(pm, p))
+  };
+
+/* The first step of a chain. */
+let head = (p: Proof.t): Proof.t =>
+  switch (p.term) {
+  | Seq(first, _) => first
+  | _ => p
+  };
+
+let focus_body = (p: Proof.t): Proof.t =>
+  switch (p.term) {
+  | Focus({body, _}) => body
+  | _ => Alcotest.fail("not a focus: " ++ Proof.show(p))
+  };
+
+let has = (pred, pm, proof) => has_mark_kind(pm, proof, pred);
+
+let nothing_to_step: ProofMark.t => bool =
+  fun
+  | NothingToStep => true
+  | _ => false;
+
+let test_at_selects_the_nth_match = () => {
+  let (pm, proof) =
+    run_named(
+      "t",
+      "theorem t = (1 + 1) * (1 + 1) == 4 proof from 1 + 1 at 2 do step end; ? in t",
+    );
+  check(
+    string,
+    "the second `1 + 1` is evaluated in place",
+    "(1 + 1) * 2 == 4",
+    outgoing(pm, head(proof)),
+  );
+};
+
+let test_missing_occurrence_is_marked = () => {
+  let (pm, proof) =
+    run_named(
+      "t",
+      "theorem t = (1 + 1) * (1 + 1) == 4 proof from 1 + 1 at 3 do step end in t",
+    );
+  check(
+    bool,
+    "there is no third `1 + 1`",
+    true,
+    has(
+      fun
+      | PatternNotFound({ordinal: 3, _}) => true
+      | _ => false,
+      pm,
+      proof,
+    ),
+  );
+};
+
+let test_steps_chain_inside_a_focus = () => {
+  let (pm, proof) =
+    run_named(
+      "t",
+      "theorem t = (2 + 3) * 2 == 10 proof from (2 + 3) * 2 do from 2 + 3 do step end; step end; step in t",
+    );
+  check_mark_free("a focus of two steps", pm, proof);
+  check_proven("its result is lifted into the goal", pm, proof);
+};
+
+let test_eval_refuses_a_root_that_is_not_a_redex = () => {
+  let (pm, proof) = run_named("t", "theorem t = 1 + 2 == 3 proof step in t");
+  check(
+    bool,
+    "`1 + 2 == 3` can't step at its root",
+    true,
+    has(nothing_to_step, pm, proof),
+  );
+};
+
+let test_obligations_belong_to_the_inner_step = () => {
+  let (pm, proof) =
+    run_named(
+      "t",
+      "theorem t = forall y -> forall z -> (y / z == y / z) == true proof from y / z == y / z do rewrite refl end end; ? in t",
+    );
+  let focus = head(proof);
+  let obligations = p =>
+    switch (ProofMap.lookup(Proof.rep_id(p), pm)) {
+    | Some(entry) => List.length(entry.obligations)
+    | None => Alcotest.fail("no entry")
+    };
+  check(int, "the focus incurs none", 0, obligations(focus));
+  check(
+    bool,
+    "the rewrite incurs the divisor's",
+    true,
+    obligations(focus_body(focus)) > 0,
+  );
+};
+
+/* Under a binder the variable is fresh: closed parts still evaluate, an
+ * open part can't, and an outer fact about a same-named variable isn't
+ * available. */
+let test_eval_under_a_binder = () => {
+  let (pm, proof) =
+    run_named(
+      "t",
+      "theorem t = (fun x: Int -> 1 + 2) == (fun x: Int -> 3) proof from 1 + 2 do step end; rewrite refl end in t",
+    );
+  check_mark_free("a closed subterm of a lambda body steps", pm, proof);
+  check_proven("and the lambdas are then equal", pm, proof);
+};
+
+let test_open_term_does_not_step = () => {
+  let (pm, proof) =
+    run_named(
+      "t",
+      "theorem t = (fun x: Int -> x + 0) == (fun x: Int -> x) proof from x + 0 do step end in t",
+    );
+  check(
+    bool,
+    "`x + 0` with `x` bound by the lambda can't step",
+    true,
+    has(nothing_to_step, pm, proof),
+  );
+};
+
+/* Anything but a positive literal after `at` makes the focus a hole. */
+let test_occurrence_is_a_positive_literal = () =>
+  List.iter(
+    ~f=
+      at => {
+        let (_, proof) =
+          run_named(
+            "t",
+            "theorem t = 1 + 1 == 2 proof from 1 + 1 at "
+            ++ at
+            ++ " do step end in t",
+          );
+        check(
+          bool,
+          "`at " ++ at ++ "` is not a focus",
+          false,
+          switch (proof.term) {
+          | Focus(_) => true
+          | _ => false
+          },
+        );
+      },
+    ["0", "x", "?"],
+  );
+
+/* A selector that is just a definition's name finds it in the goal. */
+let test_selector_naming_a_definition = () => {
+  let (pm, proof) =
+    run_named(
+      "t",
+      "let rev = fun xs -> case xs | [] => [] | x :: t => rev(t) @ [x] end in theorem t = rev([]) == [] proof from rev do step end; ? in t",
+    );
+  check(
+    bool,
+    "found\n" ++ dump(pm, proof),
+    false,
+    has(
+      fun
+      | ProofMark.PatternNotFound(_) => true
+      | _ => false,
+      pm,
+      proof,
+    ),
+  );
+};
+
+/* `step` on a focused redex contracts it whatever its argument is. */
+let first_outgoing = (src: string): string => {
+  let (pm, proof) = run_named("t", src);
+  outgoing(pm, head(proof));
+};
+
+let refused = (src: string): bool => {
+  let (pm, proof) = run_named("t", src);
+  has(nothing_to_step, pm, proof);
+};
+
+let test_redexes_contract_at_any_argument = () => {
+  check(
+    string,
+    "a lambda applied to a sum",
+    "2 + 3 + 1 == 6",
+    first_outgoing(
+      "theorem t = (fun x -> x + 1)(2 + 3) == 6 proof from (fun x -> x + 1)(2 + 3) do step end; ? in t",
+    ),
+  );
+  check(
+    string,
+    "a let",
+    "2 + 3 + 1 == 6",
+    first_outgoing(
+      "theorem t = (let x = 2 + 3 in x + 1) == 6 proof from (let x = 2 + 3 in x + 1) do step end; ? in t",
+    ),
+  );
+  check(
+    string,
+    "a named function",
+    "2 + 3 + 1 == 6",
+    first_outgoing(
+      "let inc = fun x -> x + 1 in theorem t = inc(2 + 3) == 6 proof from inc(2 + 3) do step end; ? in t",
+    ),
+  );
+  check(
+    string,
+    "a value argument",
+    "5 + 1 == 6",
+    first_outgoing(
+      "theorem t = (fun x -> x + 1)(5) == 6 proof from (fun x -> x + 1)(5) do step end; ? in t",
+    ),
+  );
+};
+
+let test_some_redexes_wait_for_a_value = () => {
+  check(
+    bool,
+    "a destructuring parameter needs its argument's shape",
+    true,
+    refused(
+      "theorem t = (fun (a, b) -> a + b)(if true then (1, 2) else (3, 4)) == 3 proof from (fun (a, b) -> a + b)(if true then (1, 2) else (3, 4)) do step end; ? in t",
+    ),
+  );
+  check(
+    bool,
+    "a recursive function unfolds at any argument (full β)",
+    false,
+    refused(
+      "let count = fun n -> if n <= 0 then 0 else count(n - 1) in theorem t = count(1 + 1) == 0 proof from count(1 + 1) do step end; ? in t",
+    ),
+  );
+  check(
+    bool,
+    "a root that isn't a redex, with an operand that isn't a value",
+    true,
+    refused("theorem t = 2 + 3 == 5 proof step; ? in t"),
+  );
+};
+
+/* A goal's variables are free, so the argument's must not be captured
+ * by a binder in the body. */
+let test_contraction_avoids_capture = () => {
+  check(
+    string,
+    "a variable argument",
+    "(fun y' -> y) == (fun z -> y)",
+    first_outgoing(
+      "theorem t = forall y: Int -> (fun x -> fun y -> x)(y) == (fun z -> y) proof from (fun x -> fun y -> x)(y) do step end; ? in t",
+    ),
+  );
+  check(
+    string,
+    "an argument that isn't a value",
+    "(fun y' -> y + (1 + 1)) == (fun z -> y)",
+    first_outgoing(
+      "theorem t = forall y: Int -> (fun x -> fun y -> x)(y + (1 + 1)) == (fun z -> y) proof from (fun x -> fun y -> x)(y + (1 + 1)) do step end; ? in t",
+    ),
+  );
+  let (pm, proof) =
+    run_named(
+      "t",
+      "theorem t = forall y: Int -> (fun x -> fun y -> x)(y)(0) == 0 proof from (fun x -> fun y -> x)(y) do step end; step; ? in t",
+    );
+  check(
+    bool,
+    "so a false statement isn't proved",
+    false,
+    Poly.equal(ProofMap.full_status_of_proof(pm, proof), ProofMap.Proven),
+  );
+};
+
+/* The argument has no value, but beta at any argument doesn't ask for
+ * one, so this is provable. */
+let test_contraction_drops_an_argument_with_no_value = () => {
+  let (pm, proof) =
+    run_named(
+      "t",
+      "theorem t = (fun x -> 0)(1 / 0) == 0 proof from (fun x -> 0)(1 / 0) do step end; step in t",
+    );
+  check(
+    bool,
+    "proven",
+    true,
+    Poly.equal(ProofMap.full_status_of_proof(pm, proof), ProofMap.Proven),
+  );
+};
+
+let tests = (
+  "Evaluator.Focus",
+  [
+    test_case(
+      "step contracts a focused redex whatever its argument",
+      `Quick,
+      test_redexes_contract_at_any_argument,
+    ),
+    test_case(
+      "destructuring, recursion and other roots wait for a value",
+      `Quick,
+      test_some_redexes_wait_for_a_value,
+    ),
+    test_case(
+      "a contraction avoids capture",
+      `Quick,
+      test_contraction_avoids_capture,
+    ),
+    test_case(
+      "a contraction can drop an argument with no value",
+      `Quick,
+      test_contraction_drops_an_argument_with_no_value,
+    ),
+    test_case(
+      "an occurrence is a positive literal",
+      `Quick,
+      test_occurrence_is_a_positive_literal,
+    ),
+    test_case(
+      "at n selects the nth match",
+      `Quick,
+      test_at_selects_the_nth_match,
+    ),
+    test_case(
+      "a missing occurrence is marked",
+      `Quick,
+      test_missing_occurrence_is_marked,
+    ),
+    test_case(
+      "steps chain inside a focus and the result is lifted",
+      `Quick,
+      test_steps_chain_inside_a_focus,
+    ),
+    test_case(
+      "eval refuses a root that is not a redex",
+      `Quick,
+      test_eval_refuses_a_root_that_is_not_a_redex,
+    ),
+    test_case(
+      "obligations belong to the inner step",
+      `Quick,
+      test_obligations_belong_to_the_inner_step,
+    ),
+    test_case("eval under a binder", `Quick, test_eval_under_a_binder),
+    test_case(
+      "an open term does not step",
+      `Quick,
+      test_open_term_does_not_step,
+    ),
+    test_case(
+      "a selector naming a definition finds it",
+      `Quick,
+      test_selector_naming_a_definition,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_FullBeta.re</code> · Full β, no function extensionality.</summary>

<!-- changetour:hunk file="test/evaluator/Test_FullBeta.re" summary="Full β, no function extensionality." baseBlob="656de0032f5f65ef8c7d54cce4956aa0b29c3f26" -->

```diff
@@ -0,0 +1,193 @@
+open Language;
+open Test_ProofMap.Harness;
+
+/* No function extensionality, and β at any argument. A `fun`'s
+ * parameter can then receive a diverging argument, so rewriting under
+ * the lambda may not treat it as a value: otherwise `0 == -1` is
+ * provable. Function facts are stated pointwise instead. */
+
+let status_of = (name, src): string => {
+  let (pm, proof) = run_named(name, src);
+  switch (ProofMap.full_status_of_proof(pm, proof)) {
+  | Proven => "Proven"
+  | ProvenModulo(_) => "ProvenModulo"
+  | Refuted => "Refuted"
+  | Incomplete => "Incomplete"
+  };
+};
+
+let check_status = (~theorem="t", expected, src) => {
+  let (pm, proof) = run_named(theorem, src);
+  Alcotest.check(
+    Alcotest.string,
+    "status\n" ++ dump(pm, proof),
+    expected,
+    status_of(theorem, src),
+  );
+};
+
+let check_not_proven = (~theorem="t", src) => {
+  let (pm, proof) = run_named(theorem, src);
+  let status = status_of(theorem, src);
+  Alcotest.check(
+    Alcotest.bool,
+    "not proven, got " ++ status ++ "\n" ++ dump(pm, proof),
+    true,
+    String.equal(status, "Incomplete") || String.equal(status, "Refuted"),
+  );
+};
+
+let loop = "let loop = fun (x: Int) -> loop(x) + 1 in ";
+
+let lists = {|let len = fun (xs: [Int]) -> case xs | [] => 0 | _ :: t => 1 + len(t) end in
+let app = fun (xs: [Int], ys: [Int]) -> case xs | [] => ys | x :: t => x :: app(t, ys) end in
+|};
+
+let crops = {|type Crop = + Seed + Sprout + Bloom in
+let grow = fun (c: Crop) -> case c | Seed => Sprout | Sprout => Bloom | Bloom => Bloom end in
+let size = fun (cs: [Crop]) -> case cs | [] => 0 | _ :: t => 1 + size(t) end in
+|};
+
+let tests = (
+  "FullBeta",
+  [
+    Alcotest.test_case(
+      "0 == -1 by rewriting under a lambda applied to a loop is refused",
+      `Quick,
+      () =>
+      check_not_proven(
+        loop
+        ++ {|theorem t = 0 == -1 proof
+  have m = (0 == -1) == ((fun (x: Int) -> x - x)(loop(0)) == (fun (x: Int) -> x - (x + 1))(loop(0))) proof
+    from x - x do algebra 0 end end;
+    from x - (x + 1) do algebra -1 end end;
+    from (fun (x: Int) -> 0)(loop(0)) do step end;
+    from (fun (x: Int) -> -1)(loop(0)) do step end;
+    rewrite refl end
+  =>
+  rewrite m end;
+  from (fun (x: Int) -> x - x)(loop(0)) do step end;
+  from (fun (x: Int) -> x - (x + 1))(loop(0)) do step end;
+  from loop(0) at 2 do step end;
+  rewrite refl end
+in t|},
+      )
+    ),
+    /* The half of the route above that doesn't rest on `refl` at a
+     * diverging term, which the 30 Nov decision ungates: two functions
+     * made equal by algebra on their bodies, then applied to `loop(0)`. */
+    Alcotest.test_case(
+      "functions equal by algebra under the lambda, applied to a loop",
+      `Quick,
+      () =>
+      check_not_proven(
+        loop
+        ++ {|theorem t = (0 == -1) == ((fun (x: Int) -> x - x)(loop(0)) == (fun (x: Int) -> x - (x + 1))(loop(0))) proof
+  from x - x do algebra 0 end end;
+  from x - (x + 1) do algebra -1 end end;
+  from (fun (x: Int) -> 0)(loop(0)) do step end;
+  from (fun (x: Int) -> -1)(loop(0)) do step end;
+  rewrite refl end
+in t|},
+      )
+    ),
+    Alcotest.test_case("algebra under a lambda is refused", `Quick, () =>
+      check_not_proven(
+        {|theorem t = (fun (x: Int) -> x - x) == (fun (x: Int) -> 0) proof
+  from x - x do algebra 0 end end; rewrite refl end
+in t|},
+      )
+    ),
+    Alcotest.test_case(
+      "a split on a lambda's parameter under the lambda is refused", `Quick, () =>
+      check_not_proven(
+        {|theorem t = (fun (b: Bool) -> b || !b) == (fun (b: Bool) -> true) proof
+  from b || !b do cases b | true => step | false => step end end; rewrite refl end
+in t|},
+      )
+    ),
+    Alcotest.test_case(
+      "algebra under a forall in the goal still works", `Quick, () =>
+      check_status(
+        "Proven",
+        {|theorem t = forall x: Int -> x - x == 0 proof
+  from x - x do algebra 0 end end; rewrite refl end
+in t|},
+      )
+    ),
+    Alcotest.test_case(
+      "the pointwise statement of a function fact is provable", `Quick, () =>
+      check_status(
+        "Proven",
+        {|let f = fun (x: Int) -> x - x in
+theorem t = forall x: Int -> f(x) == 0 proof
+  from f(x) do step end; from x - x do algebra 0 end end; rewrite refl end
+in t|},
+      )
+    ),
+    Alcotest.test_case(
+      "a recursive function unfolds at an unfinished argument", `Quick, () =>
+      check_status(
+        "Proven",
+        lists
+        ++ {|theorem t = forall x: Int -> forall xs: [Int] -> forall ys: [Int] -> len(x :: app(xs, ys)) == 1 + len(app(xs, ys)) proof
+  from len(x :: app(xs, ys)) do step end; rewrite refl end
+in t|},
+      )
+    ),
+    Alcotest.test_case(
+      "a call in a list's head does not block the list's function", `Quick, () =>
+      check_status(
+        "Proven",
+        crops
+        ++ {|theorem t = size(grow(Sprout) :: []) == 1 + size([]) proof
+  from size(grow(Sprout) :: []) do step end; rewrite refl end
+in t|},
+      )
+    ),
+    Alcotest.test_case(
+      "no arm is chosen when an earlier pattern needs an unfinished part",
+      `Quick,
+      () =>
+      check_not_proven(
+        lists
+        ++ {|let empty = fun (l: [Int]) -> case l | [] => true | _ => false end in
+theorem t = forall xs: [Int] -> forall ys: [Int] -> empty(app(xs, ys)) == false proof
+  from empty(app(xs, ys)) do step end; rewrite refl end
+in t|},
+      )
+    ),
+    /* No inversion: β makes `(fun z -> 0)(loop(0))` provably `0`, but
+     * that says nothing about `loop(0)`, which a lemma still can't be
+     * instantiated at. */
+    Alcotest.test_case(
+      "a lemma can't be instantiated at a loop that β discarded",
+      `Quick,
+      () =>
+      check_not_proven(
+        loop
+        ++ {|theorem lem = forall n: Int -> n - n == 0 proof
+  from n - n do algebra 0 end end; rewrite refl end
+in
+theorem t = (fun (z: Int) -> 0)(loop(0)) == loop(0) - loop(0) proof
+  from (fun (z: Int) -> 0)(loop(0)) do step end;
+  from loop(0) - loop(0) do rewrite lem end end;
+  rewrite refl end
+in t|},
+      )
+    ),
+    /* An open argument substituted under a binder of the same name is
+     * not captured: the inner `y` is renamed. */
+    Alcotest.test_case(
+      "β with an open argument doesn't capture", `Quick, () =>
+      check_status(
+        "Proven",
+        {|theorem t = forall y: Int -> (fun (x: Int) -> fun (y: Int) -> x + y)(y + 1)(2) == (y + 1) + 2 proof
+  from (fun (x: Int) -> fun (y: Int) -> x + y)(y + 1) do step end;
+  from $f(2) do step end;
+  rewrite refl end
+in t|},
+      )
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_Instantiation.re</code> · `with x = e` tests.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Instantiation.re" summary="`with x = e` tests." baseBlob="bb17d7eca50ff9871f27981adff8c8ea55f90437" -->

```diff
@@ -0,0 +1,262 @@
+open Alcotest;
+open Language;
+open Test_Evaluator_Prelude;
+open Test_ProofMap.Harness;
+open Poly;
+
+/* Explicit instantiation at the citation site:
+ *
+ *   `rewrite <name> with <x> = <e> end`
+ *   `rewriteleft <name> with <x> = <e> end`
+ *
+ * For the axiom step the binding is seeded into `MatchExp`'s match
+ * context before matching, so `UnderdeterminedInstantiation` only fires
+ * on metavariables still unresolved after seeding.
+ *
+ * The supplied expression's domain conditions become obligations, as a
+ * matched one's do. */
+
+let one_line = (s: string): string =>
+  String.map(~f=c => c == '\n' ? ' ' : c, s);
+
+let obligation_goals = (pm, proof): list(string) =>
+  ProofMap.obligations_of_proof(pm, proof)
+  |> List.map(~f=(ob: Obligation.t) => one_line(print_exp(ob.goal)));
+
+let check_has_obligation = (msg, needle: string, pm, proof) => {
+  let goals = obligation_goals(pm, proof);
+  if (!List.exists(~f=g => g == needle, goals)) {
+    Alcotest.fail(
+      msg
+      ++ ": expected an obligation `"
+      ++ needle
+      ++ "`, got ["
+      ++ String.concat(~sep=", ", goals)
+      ++ "]",
+    );
+  };
+};
+
+/* --- Fixture -------------------------------------------------------------
+
+   `lem` is a conditional rule whose binder `n` appears in the antecedent
+   but not in the conclusion, so matching the conclusion can never
+   resolve it. (The quantified inductive hypotheses of
+   Test_Milestone_STLC have this shape.) Its own proof is a hole: a
+   cited fact need not be proven to be cited. */
+
+let prelude = "let f = fun x -> x + 1 in ";
+
+let lem = "theorem lem = forall n: Int -> n == 1 ==> f(2) == 3 proof ? in ";
+
+let src = (rest: string): string => prelude ++ lem ++ rest;
+
+/* --- axiom + with -------------------------------------------------------- */
+
+/* The control: without a `with` clause the citation is refused. */
+let test_axiom_underdetermined_without_with = () => {
+  let (pm, proof) =
+    run_named(
+      "g",
+      src(
+        "theorem g = f(2) == 3 proof from f(2) do rewrite lem end end in g",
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
+      "citing `lem` without `with` should be underdetermined\n"
+      ++ dump(pm, proof),
+    );
+  };
+};
+
+/* Seeding `n` resolves the rule, the rewrite goes through, and the
+   instantiated antecedent `1 == 1` is incurred as an obligation,
+   discharged by closed evaluation, so the theorem is fully Proven. */
+let test_axiom_with_resolves = () => {
+  let (pm, proof) =
+    run_named(
+      "g",
+      src(
+        "theorem g = f(2) == 3 proof from f(2) do rewrite lem with n = 1 end end; from 3 == 3 do step end in g",
+      ),
+    );
+  check_mark_free("axiom+with", pm, proof);
+  check_has_obligation(
+    "axiom+with incurs its antecedent",
+    "1 == 1",
+    pm,
+    proof,
+  );
+  check_proven_given_lemmas("axiom+with closes the goal", pm, proof);
+};
+
+/* `rewriteleft` takes the clause too (right-to-left application). */
+let test_axiomrev_with_resolves = () => {
+  let (pm, proof) =
+    run_named(
+      "g",
+      src(
+        "theorem g = 3 == 3 proof from 3 do rewriteleft lem with n = 1 end end in g",
+      ),
+    );
+  check_mark_free("rewriteleft+with", pm, proof);
+};
+
+/* A `with` clause naming something that is not a binder of the cited
+   rule is marked and passes the goal through. */
+let test_axiom_with_unknown_var = () => {
+  let (pm, proof) =
+    run_named(
+      "g",
+      src(
+        "theorem g = f(2) == 3 proof from f(2) do rewrite lem with m = 1 end end in g",
+      ),
+    );
+  if (!
+        has_mark_kind(
+          pm,
+          proof,
+          fun
+          | ProofMark.UnknownInstantiationVar(_) => true
+          | _ => false,
+        )) {
+    Alcotest.fail(
+      "`with m = ...` should be an unknown instantiation variable\n"
+      ++ dump(pm, proof),
+    );
+  };
+};
+
+/* --- The gates apply to the supplied expression ------------------------- */
+
+/* A domain error is an obligation: instantiating at `6 / d` incurs
+   `d != 0` through the ordinary scan. */
+let test_axiom_with_domain_condition = () => {
+  let (pm, proof) =
+    run_named(
+      "g",
+      src(
+        "theorem g = forall d: Int -> f(2) == 3 proof forall d => from f(2) do rewrite lem with n = 6 / d end end; from 3 == 3 do step end in g",
+      ),
+    );
+  check_has_obligation(
+    "instantiating at `6 / d` scans for the denominator",
+    "d != 0",
+    pm,
+    proof,
+  );
+};
+
+/* --- Every binder assigned ----------------------------------------------
+
+   `z`'s binder `n` occurs only on its right-hand side, so citing it at a
+   bare `0` leaves `n` unassigned, though no assumption mentions it. */
+
+let zero_mul = "theorem z = forall n: Int -> 0 == n * 0 proof ? in ";
+
+let check_underdetermined_passes_through = (src: string) => {
+  let (pm, proof) = run_named("g", zero_mul ++ src);
+  /* The citation, inside the focus on `0`. */
+  let step =
+    switch (proof.term) {
+    | Focus({body, _}) => body
+    | _ => proof
+    };
+  switch (ProofMap.lookup(Proof.rep_id(step), pm)) {
+  | Some({
+      marks: [UnderdeterminedInstantiation({equality: "z"})],
+      incoming,
+      outgoing,
+      _,
+    })
+      when incoming == outgoing =>
+    ()
+  | _ =>
+    Alcotest.fail(
+      "expected the citation refused and the goal unchanged\n"
+      ++ dump(pm, proof),
+    )
+  };
+};
+
+let test_unassigned_binder_in_conclusion = () =>
+  check_underdetermined_passes_through(
+    "theorem g = 0 == 0 proof from 0 do rewrite z end end in g",
+  );
+
+/* The proof's own `n` doesn't count as an assignment of the rule's. */
+let test_unassigned_binder_shadowed = () =>
+  check_underdetermined_passes_through(
+    "theorem g = forall n: Int -> 0 == 0 proof from 0 do rewrite z end end in g",
+  );
+
+let test_discovery_skips_unassigned_binder = () => {
+  let rule = ProofRule.exp_to_rule(parse_exp("forall n: Int -> 0 == n * 0"));
+  let target = parse_exp("0");
+  let (info_map, _) = statics_and_elab(target);
+  Alcotest.check(
+    Alcotest.bool,
+    "not offered at a bare `0`",
+    false,
+    ProofRule.Rewrite.is_active(
+      ~statics=ProofStatics.of_info_map(info_map),
+      ~env=Environment.empty,
+      rule,
+      target,
+    ),
+  );
+};
+
+let tests = (
+  "Evaluator.Instantiation",
+  [
+    test_case(
+      "control: no `with` is still underdetermined",
+      `Quick,
+      test_axiom_underdetermined_without_with,
+    ),
+    test_case(
+      "axiom+with resolves an underdetermined rule",
+      `Quick,
+      test_axiom_with_resolves,
+    ),
+    test_case(
+      "rewriteleft+with resolves too",
+      `Quick,
+      test_axiomrev_with_resolves,
+    ),
+    test_case(
+      "axiom+with: unknown binder name is marked",
+      `Quick,
+      test_axiom_with_unknown_var,
+    ),
+    test_case(
+      "gate: domain condition becomes an obligation",
+      `Quick,
+      test_axiom_with_domain_condition,
+    ),
+    test_case(
+      "a binder only in the conclusion must be assigned",
+      `Quick,
+      test_unassigned_binder_in_conclusion,
+    ),
+    test_case(
+      "a shadowing proof variable doesn't assign a binder",
+      `Quick,
+      test_unassigned_binder_shadowed,
+    ),
+    test_case(
+      "discovery doesn't offer an unassigned binder",
+      `Quick,
+      test_discovery_skips_unassigned_binder,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_Obligations.re</code> · Obligations and theorem status.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Obligations.re" summary="Obligations and theorem status." baseBlob="0c7cfcfe2807e0b045175280f150c728909901e8" -->

```diff
@@ -0,0 +1,200 @@
+open Alcotest;
+open Language;
+open Test_Evaluator_Prelude;
+open Poly;
+
+module Status = Web.Obligations.Status;
+
+/* A theorem's obligations as its header and side-condition circles show
+ * them: the status, with its count of open conditions, and the goals as
+ * written.
+ *
+ * Reuses the Test_ProofMap harness like Test_Definedness. */
+
+let eval_with_proof = Test_ProofMap.eval_with_proof;
+let proof_of = Test_ProofMap.proof_of;
+let check_exp = Test_ProofMap.check_exp;
+
+let run = (src: string): (ProofMap.t, Proof.t) => {
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  (EvaluatorState.get_proof_map(state), proof_of(elab));
+};
+
+let bool_check = (msg, expected, actual) =>
+  Alcotest.check(Alcotest.bool, msg, expected, actual);
+
+let int_check = (msg, expected, actual) =>
+  Alcotest.check(Alcotest.int, msg, expected, actual);
+
+let contains_substring = (haystack: string, needle: string): bool => {
+  let hl = String.length(haystack);
+  let nl = String.length(needle);
+  let rec go = i =>
+    i
+    + nl <= hl
+    && (String.sub(haystack, ~pos=i, ~len=nl) == needle || go(i + 1));
+  nl == 0 || go(0);
+};
+
+let str_check = (msg, expected, actual) =>
+  Alcotest.check(Alcotest.string, msg, expected, actual);
+
+/* A sample program with two obligations in its proof:
+ *
+ *   z != 0   Pending    (open; nothing in scope covers it)
+ *   2 != 0   Evaluated  (ground; closed evaluation, channel 2)
+ */
+let repro = {|let f = fun x -> 100 / x in
+theorem t = forall y -> forall z -> f(y) + 4 / 2 + 8 / z == f(y) + 4 / 2 + 8 / z
+proof from f(y) + 4 / 2 + 8 / z == f(y) + 4 / 2 + 8 / z do rewrite refl end end
+in t|};
+
+/* --- status mapping ----------------------------------------------- */
+
+/* The header's status: proven; proven relying on the unfinished theorems
+ * a proof cites, which aren't counted as gaps; or incomplete, with a
+ * count of its open conditions. Only proven scores. */
+let test_status = () => {
+  let status = src => {
+    let (pm, proof) = Test_ProofMap.Harness.run_named("t", src);
+    Status.(label(of_proof(pm, proof)));
+  };
+  str_check(
+    "proven",
+    "proven",
+    status(
+      {|theorem t = 1 == 1 proof from 1 == 1 do rewrite refl end end in t|},
+    ),
+  );
+  str_check(
+    "an open condition",
+    "incomplete",
+    status(
+      {|theorem t = forall z: Int -> 8 / z == 8 / z proof rewrite refl end in t|},
+    ),
+  );
+  str_check(
+    "a hole",
+    "incomplete",
+    status({|theorem t = 1 + 1 == 2 proof ? in t|}),
+  );
+};
+
+/* End to end: the repro theorem's goal reaches `true` but one obligation
+ * is pending, so the chip is the ProvenModulo one, while the bool status
+ * stays `Some(true)`. */
+let test_repro_status_is_proven_modulo = () => {
+  let (pm, proof) = run(repro);
+  switch (ProofMap.full_status_of_proof(pm, proof)) {
+  | ProvenModulo(obs) =>
+    int_check("exactly one pending", 1, List.length(obs))
+  | Proven => Alcotest.fail("expected ProvenModulo, got Proven")
+  | Refuted => Alcotest.fail("expected ProvenModulo, got Refuted")
+  | Incomplete => Alcotest.fail("expected ProvenModulo, got Incomplete")
+  };
+  Alcotest.check(
+    Alcotest.option(bool),
+    "bool status is untouched",
+    Some(true),
+    ProofMap.status_of_proof(pm, proof),
+  );
+};
+
+/* A proof with no obligations at all is plain Proven; a hole is
+ * Incomplete. */
+let test_status_proven_and_incomplete = () => {
+  let (pm, proof) =
+    run(
+      {|theorem t = 1 == 1 proof from 1 == 1 do rewrite refl end end in t|},
+    );
+  bool_check(
+    "obligation-free proof is Proven",
+    true,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
+  );
+  let (pm, proof) = run({|theorem t = 1 + 1 == 2 proof ? in t|});
+  bool_check(
+    "hole proof is Incomplete",
+    true,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Incomplete,
+  );
+};
+
+/* --- covering facts ------------------------------------------------- */
+
+/* A Remote discharge recovers its covering fact from the obligation's own
+ * recorded bindings: an open closed circle's justification names it. */
+let test_remote_fact_is_the_covering_fact = () => {
+  let (pm, proof) =
+    run(
+      {|theorem t = forall y -> y != 0 ==> 8 / y == 8 / y proof assume h = y != 0 => from 8 / y == 8 / y do rewrite refl end end in t|},
+    );
+  let obs = ProofMap.obligations_of_proof(pm, proof);
+  List.iter(
+    ~f=
+      (ob: Obligation.t) =>
+        switch (ob.discharge, Obligation.remote_fact(ob)) {
+        | (Remote(_), Some((name, fact))) =>
+          str_check("the hypothesis that covers it", "h", name);
+          check_exp("the fact's statement", "y != 0", fact);
+        | (Remote(_), None) =>
+          Alcotest.fail("no covering fact recovered for a Remote discharge")
+        | (Evaluated | Pending, fact) =>
+          bool_check("only a Remote discharge has a fact", true, fact == None)
+        },
+    obs,
+  );
+  bool_check(
+    "the program has a Remote discharge",
+    true,
+    List.exists(
+      ~f=(ob: Obligation.t) => Obligation.remote_fact(ob) != None,
+      obs,
+    ),
+  );
+};
+
+/* --- readable goals ------------------------------------------------ */
+
+/* An obligation's goal is kept as written, naming the function rather
+ * than carrying its body. */
+let test_goal_is_as_written = () => {
+  let src = {|let d = fun q -> q + 1 in
+theorem t = forall y -> 1 == 1
+proof have d(y) != 0 proof ? => from 1 == 1 do rewrite refl end end
+in t|};
+  let (pm, proof) = run(src);
+  let obs = ProofMap.obligations_of_proof(pm, proof);
+  int_check("one premise obligation", 1, List.length(obs));
+  switch (obs) {
+  | [ob] => check_exp("the goal is what was written", "d(y) != 0", ob.goal)
+  | _ => ()
+  };
+};
+
+let tests = (
+  "Obligations",
+  [
+    test_case("the header reads proven or incomplete", `Quick, test_status),
+    test_case(
+      "one pending obligation makes a proven theorem ProvenModulo",
+      `Quick,
+      test_repro_status_is_proven_modulo,
+    ),
+    test_case(
+      "obligation-free and hole proofs are Proven / Incomplete",
+      `Quick,
+      test_status_proven_and_incomplete,
+    ),
+    test_case(
+      "a Remote discharge has its covering fact",
+      `Quick,
+      test_remote_fact_is_the_covering_fact,
+    ),
+    test_case(
+      "an obligation's goal is as written",
+      `Quick,
+      test_goal_is_as_written,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_Definedness.re</code> · Definedness obligations from the domain scan.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Definedness.re" summary="Definedness obligations from the domain scan." baseBlob="3f2cd4adeef4806513629567d2751c4202a47813" -->

```diff
@@ -0,0 +1,283 @@
+open Alcotest;
+open Language;
+open Test_Evaluator_Prelude;
+open Test_ProofMap.Harness;
+open Poly;
+
+/* Definedness gates.
+ *
+ * The domain scan (DomainConditions.re) turns partial-primitive
+ * applications into ordinary boolean obligations. */
+
+let check_count = (msg, expected, obs) =>
+  Alcotest.check(Alcotest.int, msg, expected, List.length(obs));
+
+/* An open instantiation containing division: `x := y / z` scans to the
+ * denominator condition `z != 0`, which stays Pending (open goals are
+ * never evaluated). */
+let test_open_division_instantiation_pending = () => {
+  let src = {|theorem u = forall y -> forall z -> y / z == y / z proof from y / z == y / z do rewrite refl end end in u|};
+  let (pm, proof, obs) = obligations(src);
+  check_count("one scanned obligation", 1, obs);
+  switch (obs) {
+  | [ob] =>
+    check_exp("the obligation is the denominator", "z != 0", ob.goal);
+    Alcotest.check(
+      Alcotest.bool,
+      "the obligation is pending",
+      true,
+      Obligation.is_pending(ob),
+    );
+  | _ => ()
+  };
+  switch (ProofMap.full_status_of_proof(pm, proof)) {
+  | ProvenModulo([_]) => ()
+  | other =>
+    Alcotest.fail(
+      "expected ProvenModulo with one obligation, got: "
+      ++ ProofMap.show_full_status(other),
+    )
+  };
+};
+
+/* A parenthesized inner binder. Binder peeling must look through the
+ * parens, or the inner binder is never peeled. */
+let test_parenthesized_binder_still_peels = () => {
+  let src = {|theorem t = forall y -> (forall z -> y + z == y + z) proof from y + z == y + z do rewrite refl end end in t|};
+  let (pm, proof, _) = obligations(src);
+  switch (ProofMap.full_status_of_proof(pm, proof)) {
+  | ProofMap.Proven => ()
+  | other =>
+    Alcotest.fail(
+      "expected fully Proven, got: " ++ ProofMap.show_full_status(other),
+    )
+  };
+};
+
+/* --- Instantiations that need nothing ------------------------------- */
+
+/* The common instantiations, a quantified variable or a sum of them,
+ * emit no obligations. */
+let test_instantiation_exemption_var = () => {
+  let src = {|theorem t = forall x -> x == x proof from x == x do rewrite refl end end in t|};
+  let (pm, proof, obs) = obligations(src);
+  check_count("x := x emits zero obligations", 0, obs);
+  Alcotest.check(
+    Alcotest.bool,
+    "fully Proven",
+    true,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
+  );
+};
+
+let test_instantiation_exemption_total_ops = () => {
+  let src = {|theorem t = forall a -> forall b -> a + b == a + b proof from a + b == a + b do rewrite refl end end in t|};
+  let (pm, proof, obs) = obligations(src);
+  check_count("x := a + b emits zero obligations", 0, obs);
+  Alcotest.check(
+    Alcotest.bool,
+    "fully Proven",
+    true,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
+  );
+};
+
+/* A recursive call inside an eval step is fine: eval steps preserve
+ * denotation and have no gates. */
+let test_recursive_call_in_eval_step_ungated = () => {
+  let src = {|let f = fun n -> if n > 0 then f(n - 1) else 0 in theorem t = f(1) == 0 proof from f(1) do step end in t|};
+  let (_, _, obs) = obligations(src);
+  check_count("eval step incurs no obligations", 0, obs);
+};
+
+/* --- Float division is total ----------------------------------------- */
+
+/* Float division is IEEE-total: `1. /. 0.` is the value infinity.
+ * Instantiating at it emits no obligation. */
+let test_float_division_is_total = () => {
+  let src = {|theorem t = 1. /. 0. == 1. /. 0. proof from 1. /. 0. == 1. /. 0. do rewrite refl end end in t|};
+  let (pm, proof, obs) = obligations(src);
+  check_count("float division emits zero obligations", 0, obs);
+  Alcotest.check(
+    Alcotest.bool,
+    "fully Proven",
+    true,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
+  );
+};
+
+/* --- Eval steps stay free --------------------------------------------- */
+
+let test_eval_step_division_no_gate = () => {
+  let src = {|theorem t = 4 / 2 == 2 proof from 4 / 2 do step end; from 2 == 2 do step end in t|};
+  let (pm, proof, obs) = obligations(src);
+  check_count("eval steps over division incur nothing", 0, obs);
+  Alcotest.check(
+    Alcotest.bool,
+    "fully Proven",
+    true,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
+  );
+};
+
+/* --- Scan coverage: builtins ------------------------------------------- */
+
+/* `int_mod(a, b)` emits `b != 0`. */
+let test_mod_builtin_condition = () => {
+  let src = {|theorem t = forall a -> forall b -> int_mod(a, b) == int_mod(a, b) proof from int_mod(a, b) == int_mod(a, b) do rewrite refl end end in t|};
+  let (_pm, _proof, obs) = obligations(src);
+  check_count("one mod obligation", 1, obs);
+  switch (obs) {
+  | [ob] => check_exp("the condition is b != 0", "b != 0", ob.goal)
+  | _ => ()
+  };
+};
+
+/* Int power with a variable exponent emits `y >= 0` (NegativeExponent
+ * is the error; Nat power would be total). */
+let test_power_exponent_condition = () => {
+  let src = {|theorem t = forall x -> forall y -> x ** y == x ** y proof from x ** y == x ** y do rewrite refl end end in t|};
+  let (_pm, _proof, obs) = obligations(src);
+  check_count("one exponent obligation", 1, obs);
+  switch (obs) {
+  | [ob] => check_exp("the condition is y >= 0", "y >= 0", ob.goal)
+  | _ => ()
+  };
+};
+
+/* `int_of_float` at a closed finite float: the `is_finite` condition is
+ * emitted and discharges by closed evaluation. */
+let test_of_float_is_finite_condition = () => {
+  let src = {|theorem t = int_of_float(2.5) == int_of_float(2.5) proof from int_of_float(2.5) == int_of_float(2.5) do rewrite refl end end in t|};
+  let (pm, proof, obs) = obligations(src);
+  check_count("one is_finite obligation", 1, obs);
+  Alcotest.check(
+    Alcotest.bool,
+    "discharged by closed evaluation",
+    true,
+    switch (obs) {
+    | [ob] => ob.discharge == Obligation.Evaluated
+    | _ => false
+    },
+  );
+  Alcotest.check(
+    Alcotest.bool,
+    "fully Proven",
+    true,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
+  );
+};
+
+/* Closed evaluation of a goal that hits a dynamic error ends at the
+ * error, not at `true`; a goal with no error reaches its value. The step
+ * count is capped, so that a loop that doesn't stop at the error fails at
+ * once instead of running its fuel out. */
+let test_closed_evaluation_stops_at_an_error = () => {
+  let cap = 20;
+  let evaluate = (src: string): (string, int) => {
+    let steps = ref(0);
+    let step: ProofCheck.step_fn =
+      (~env, ~at, e) => {
+        incr(steps);
+        steps^ > cap ? None : Evaluator.Proofs.step(~env, ~at, e);
+      };
+    let result =
+      ProofCheck.Discharge.evaluate(
+        ~step,
+        ~env=Builtins.env_init,
+        elaborate(parse_exp(src)),
+      );
+    (print_exp(result), steps^);
+  };
+  List.iter(
+    ~f=
+      src => {
+        let (result, steps) = evaluate(src);
+        Alcotest.check(
+          Alcotest.bool,
+          src ++ " isn't true",
+          false,
+          result == "true",
+        );
+        Alcotest.check(
+          Alcotest.bool,
+          src ++ " stops at the error",
+          true,
+          steps <= 5,
+        );
+      },
+    [
+      "1 / 0 == 1",
+      "(fun (x : Int) -> true)(1 / 0)",
+      {|int_of_string("abc") == 1|},
+    ],
+  );
+  List.iter(
+    ~f=
+      ((src, expected)) =>
+        Alcotest.check(Alcotest.string, src, expected, fst(evaluate(src))),
+    [
+      ("if false then 1 / 0 == 1 else true", "true"),
+      ("2 * 3 == 6", "true"),
+      ("6 / 2 == 3", "true"),
+      ("2 * 3 == 7", "false"),
+    ],
+  );
+};
+
+let tests = (
+  "Evaluator.Definedness",
+  [
+    test_case(
+      "closed evaluation stops at a dynamic error",
+      `Quick,
+      test_closed_evaluation_stops_at_an_error,
+    ),
+    test_case(
+      "open instantiation with division stays Pending",
+      `Quick,
+      test_open_division_instantiation_pending,
+    ),
+    test_case(
+      "instantiation at a quantified variable emits nothing",
+      `Quick,
+      test_instantiation_exemption_var,
+    ),
+    test_case(
+      "instantiation at a total-op composition emits nothing",
+      `Quick,
+      test_instantiation_exemption_total_ops,
+    ),
+    test_case(
+      "recursive call inside an eval step is ungated",
+      `Quick,
+      test_recursive_call_in_eval_step_ungated,
+    ),
+    test_case(
+      "float division is IEEE-total: no obligation",
+      `Quick,
+      test_float_division_is_total,
+    ),
+    test_case(
+      "eval steps over division stay free",
+      `Quick,
+      test_eval_step_division_no_gate,
+    ),
+    test_case("mod builtin emits b != 0", `Quick, test_mod_builtin_condition),
+    test_case(
+      "int power emits exponent >= 0",
+      `Quick,
+      test_power_exponent_condition,
+    ),
+    test_case(
+      "int_of_float emits is_finite, closed-evaluated",
+      `Quick,
+      test_of_float_is_finite_condition,
+    ),
+    test_case(
+      "a parenthesized binder still peels",
+      `Quick,
+      test_parenthesized_binder_still_peels,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_FunContracts.re</code> · The closure lemmas as conditional rewrite rules.</summary>

<!-- changetour:hunk file="test/evaluator/Test_FunContracts.re" summary="The closure lemmas as conditional rewrite rules." baseBlob="cacde4601ff74997975843fea3c295425add49dc" -->

```diff
@@ -0,0 +1,107 @@
+open Alcotest;
+open Language;
+open Test_ProofMap.Harness;
+open Poly;
+
+/* The closure lemmas of Axioms.re, guarded axioms used as ordinary
+ * conditional rewrite rules. */
+
+let check_count = (msg, expected, obs) =>
+  Alcotest.check(Alcotest.int, msg, expected, List.length(obs));
+
+let is_remote: Obligation.discharge => bool =
+  fun
+  | Obligation.Remote(_) => true
+  | _ => false;
+
+/* --- Closure lemmas -------------------------------------------------- */
+
+/* Nothing covers the antecedents: ProvenModulo with the two Pending. */
+let test_nonzero_mul_pending_without_binders = () => {
+  let src = {|theorem t = forall a -> forall b -> a * b != 0 proof from a * b != 0 do rewrite nonzero_mul end end in t|};
+  let (pm, proof, obs) = obligations(src);
+  check_count("the two antecedent obligations", 2, obs);
+  Alcotest.check(
+    Alcotest.bool,
+    "both are Pending",
+    true,
+    List.for_all(~f=Obligation.is_pending, obs),
+  );
+  switch (ProofMap.full_status_of_proof(pm, proof)) {
+  | ProvenModulo([_, _]) => ()
+  | other =>
+    Alcotest.fail(
+      "expected ProvenModulo with two pending, got: "
+      ++ ProofMap.show_full_status(other),
+    )
+  };
+};
+
+/* Bridging lemma: `nonzero_of_pos` turns a `> 0` fact into the `!= 0`
+ * an obligation needs, here as an axiom step rewriting the goal
+ * itself. */
+let test_nonzero_of_pos_bridge = () => {
+  let src = {|theorem t = forall a -> a > 0 ==> a != 0 proof assume h = a > 0 => from a != 0 do rewrite nonzero_of_pos end end in t|};
+  let (pm, proof, obs) = obligations(src);
+  check_count("one antecedent obligation", 1, obs);
+  switch (obs) {
+  | [ob] =>
+    check_exp("the antecedent is a > 0", "a > 0", ob.goal);
+    Alcotest.check(
+      Alcotest.bool,
+      "discharged Remote against the assumption",
+      true,
+      is_remote(ob.discharge),
+    );
+  | _ => ()
+  };
+  Alcotest.check(
+    Alcotest.bool,
+    "fully Proven",
+    true,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
+  );
+};
+
+/* Closed antecedents just run: `pos_mul` at literals. */
+let test_pos_mul_closed_evaluated = () => {
+  let src = {|theorem t = 2 * 3 > 0 proof from 2 * 3 > 0 do rewrite pos_mul end end in t|};
+  let (pm, proof, obs) = obligations(src);
+  check_count("the two antecedent obligations", 2, obs);
+  Alcotest.check(
+    Alcotest.bool,
+    "both discharged by closed evaluation",
+    true,
+    List.for_all(
+      ~f=(ob: Obligation.t) => ob.discharge == Obligation.Evaluated,
+      obs,
+    ),
+  );
+  Alcotest.check(
+    Alcotest.bool,
+    "fully Proven",
+    true,
+    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
+  );
+};
+
+let tests = (
+  "Evaluator.FunContracts",
+  [
+    test_case(
+      "nonzero_mul pending without binders (ProvenModulo)",
+      `Quick,
+      test_nonzero_mul_pending_without_binders,
+    ),
+    test_case(
+      "nonzero_of_pos bridges > 0 to != 0",
+      `Quick,
+      test_nonzero_of_pos_bridge,
+    ),
+    test_case(
+      "pos_mul closed antecedents evaluate",
+      `Quick,
+      test_pos_mul_closed_evaluated,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_DefinitionNames.re</code> · Goals keep definition names, resolved by scope.</summary>

<!-- changetour:hunk file="test/evaluator/Test_DefinitionNames.re" summary="Goals keep definition names, resolved by scope." baseBlob="0d1adc3a5ac6e701ca063a03c1a3da760fa2c450" -->

```diff
@@ -0,0 +1,203 @@
+open Language;
+open Test_ProofMap.Harness;
+
+/* Goals and facts name the program's definitions as written, and names
+ * are resolved by scope. A proof binder that rebinds a name hides the
+ * facts that mention it, and one that would capture a name the goal
+ * still uses is marked. One case per kind of binder. */
+
+let status_of = (name, src): string => {
+  let (pm, proof) = run_named(name, src);
+  switch (ProofMap.full_status_of_proof(pm, proof)) {
+  | Proven => "Proven"
+  | ProvenModulo(_) => "ProvenModulo"
+  | Refuted => "Refuted"
+  | Incomplete => "Incomplete"
+  };
+};
+
+let check_status = (~theorem="t", expected, src) => {
+  let (pm, proof) = run_named(theorem, src);
+  Alcotest.check(
+    Alcotest.string,
+    "status\n" ++ dump(pm, proof),
+    expected,
+    status_of(theorem, src),
+  );
+};
+
+let check_marked = (~theorem="t", what, pred, src) => {
+  let (pm, proof) = run_named(theorem, src);
+  Alcotest.check(
+    Alcotest.bool,
+    what ++ "\n" ++ dump(pm, proof),
+    true,
+    has_mark_kind(pm, proof, pred),
+  );
+};
+
+let captures: ProofMark.t => bool =
+  fun
+  | BinderCaptures(_) => true
+  | _ => false;
+
+let len = "let len = fun xs -> case xs | [] => 0 | x :: t => 1 + len(t) end in ";
+
+let tests = (
+  "DefinitionNames",
+  [
+    Alcotest.test_case(
+      "eval leaves a recursive call named by its definition",
+      `Quick,
+      () => {
+        let (pm, proof) =
+          run_named(
+            "t",
+            len
+            ++ "theorem t = forall y: Int -> forall ys: [Int] -> len(y :: ys) == 1 + len(ys) proof from len(y :: ys) do step end; ? in t",
+          );
+        let d = dump(pm, proof);
+        Alcotest.check(
+          Alcotest.bool,
+          "the goal after eval names len\n" ++ d,
+          true,
+          contains(d, "out: 1 + len(ys) == 1 + len(ys)"),
+        );
+      },
+    ),
+    Alcotest.test_case(
+      "eval leaves a builtin's recursive call named",
+      `Quick,
+      () => {
+        let (pm, proof) =
+          run_named(
+            "t",
+            "let add = fun (acc, x) -> acc + x in theorem t = forall h: Int -> forall l: [Int] -> forall a: Int -> fold_left(h :: l, add, a) == fold_left(l, add, a + h) proof from fold_left(h :: l, add, a) do step end; ? in t",
+          );
+        let d = dump(pm, proof);
+        Alcotest.check(
+          Alcotest.bool,
+          "the goal after eval names fold_left\n" ++ d,
+          true,
+          contains(d, "out: fold_left(l, add, add(a, h))"),
+        );
+      },
+    ),
+    Alcotest.test_case(
+      "forall: a binder named like a definition hides lemmas about it",
+      `Quick,
+      () =>
+      check_marked(
+        "the lemma about the program's len doesn't apply to the binder",
+        fun
+        | RuleDoesNotApply(_)
+        | UnknownEquality(_) => true
+        | _ => false,
+        len
+        ++ "theorem len_nil = len([]) == 0 proof from len([]) do step end; step in "
+        ++ "theorem t = forall len: ([Int] -> Int) -> len([]) == 0 proof rewrite len_nil end in t",
+      )
+    ),
+    Alcotest.test_case(
+      "forall: eval doesn't unfold a binder named like a definition",
+      `Quick,
+      () =>
+      check_marked(
+        "nothing to step",
+        fun
+        | NothingToStep => true
+        | _ => false,
+        len
+        ++ "theorem t = forall len: ([Int] -> Int) -> len([]) == 0 proof from len([]) do step end in t",
+      )
+    ),
+    Alcotest.test_case(
+      "generalize: facts about the generalized variable are hidden", `Quick, () =>
+      check_status(
+        ~theorem="bad",
+        "Incomplete",
+        "theorem bad = forall x: Int -> x == 0 ==> x == 0 proof assume h = x == 0 => generalize x => forall x => rewrite h end in bad",
+      )
+    ),
+    Alcotest.test_case(
+      "case pattern: a variable the goal uses outside the scrutinee is marked",
+      `Quick,
+      () =>
+      check_marked(
+        "captures",
+        captures,
+        "let k = 0 in theorem t = forall xs: [Int] -> xs == [] || k == 0 proof induction xs | [] => ? | k :: rest => ? end in t",
+      )
+    ),
+    Alcotest.test_case(
+      "case pattern: facts about a rebound name are hidden", `Quick, () =>
+      check_status(
+        ~theorem="bad",
+        "Incomplete",
+        "let hd0 = fun l -> case l | [] => true | y :: _ => y == 0 end in "
+        ++ "theorem bad = forall x: Int -> forall xs: [Int] -> x == 0 ==> hd0(xs) proof assume h = x == 0 => induction xs | [] => ? | x :: t => step; rewrite h end in bad",
+      )
+    ),
+    Alcotest.test_case(
+      "focus: under a lambda, lemmas about a definition it shadows are hidden",
+      `Quick,
+      () =>
+      check_status(
+        ~theorem="bad",
+        "Incomplete",
+        "let k = 0 in theorem k0 = k == 0 proof from k do step end; step in "
+        ++ "theorem bad = (fun k: Int -> k) == (fun k: Int -> 0) proof from k do rewrite k0 end end; rewrite refl in bad",
+      )
+    ),
+    Alcotest.test_case(
+      "have: the hypothesis is hidden under a binder that rebinds its names",
+      `Quick,
+      () =>
+      check_status(
+        ~theorem="bad",
+        "Incomplete",
+        "let k = 0 in theorem bad = true ==> (forall k: Int -> k == 0) proof have k == 0 proof step => assume h = true => forall k => rewrite have end in bad",
+      )
+    ),
+    Alcotest.test_case(
+      "assume: the hypothesis is hidden under a binder that rebinds its names",
+      `Quick,
+      () =>
+      check_status(
+        ~theorem="bad",
+        "Incomplete",
+        "theorem bad = forall x: Int -> x == 0 ==> (forall x: Int -> x == 0) proof assume h = x == 0 => forall x => rewrite h end in bad",
+      )
+    ),
+    Alcotest.test_case(
+      "assume: a hypothesis naming x only in a let's definition is hidden under a binder that rebinds x",
+      `Quick,
+      () =>
+      check_status(
+        ~theorem="bad",
+        "Incomplete",
+        "theorem bad = forall x: Int -> (let x = x in x) == 0 ==> forall x: Int -> (let x = x in x) == 0 proof assume h = (let x = x in x) == 0 => forall x => from let x = x in x do rewrite h end end; step in bad",
+      )
+    ),
+    Alcotest.test_case(
+      "assume: a hypothesis naming t inside `theorem t = ... in t` is hidden under a binder that rebinds t",
+      `Quick,
+      () =>
+      check_status(
+        ~theorem="bad",
+        "Incomplete",
+        "theorem bad = forall t: Int -> (theorem t = true proof ? in t) == 0 ==> forall t: Int -> (theorem t = true proof ? in t) == 0 proof assume h = (theorem t = true proof ? in t) == 0 => forall t => from theorem t = true proof ? in t do rewrite h end end; step in bad",
+      )
+    ),
+    Alcotest.test_case(
+      "have: an inner fact about a rebound name stays an obligation",
+      `Quick,
+      () =>
+      check_status(
+        ~theorem="bad",
+        "ProvenModulo",
+        "theorem bad = forall x: Int -> x == 0 ==> (forall x: Int -> x == 0) proof assume hx = x == 0 => forall x => have h = x == 0 proof ? => from x do rewrite h end end; step in bad",
+      )
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_TheoremNamespace.re</code> · The evaluator's theorem namespace agrees with the statics'.</summary>

<!-- changetour:hunk file="test/evaluator/Test_TheoremNamespace.re" summary="The evaluator's theorem namespace agrees with the statics'." baseBlob="81b5e3cf9e6c87dc60b84e89aed4ac391ecae90e" -->

```diff
@@ -0,0 +1,300 @@
+open Alcotest;
+open Language;
+open Test_Evaluator_Prelude;
+open Test_ProofMap.Harness;
+
+/* The theorem namespace a proof is checked in is built during evaluation.
+ * Theorem scoping is lexical, so at each theorem it has to be the
+ * namespace the statics give the proof: the same theorems, shadowed and
+ * captured the same way. */
+
+/* Each theorem's proof root, with the citable facts in its scope as
+ * (name, captured, shadowed): as the checker scoped it, and as the
+ * statics did. The builtin axioms are left out. */
+let scopes = (src: string) => {
+  let (state, statics, elab) = src |> parse_exp |> eval_with_proof;
+  let proof_map = EvaluatorState.get_proof_map(state);
+  let facts = (~captured=[], ctx) =>
+    ProofCtx.of_theorem_ctx(~builtins=[], ~captured, ctx)
+    |> List.map(~f=(e: ProofCtx.entry) =>
+         (e.name, e.is_captured, e.is_shadowed)
+       );
+  let proofs = ref([]);
+  let _: Exp.t =
+    Exp.map_term(
+      ~f_exp=
+        (continue, e) => {
+          switch (Exp.term_of(e)) {
+          | Theorem({term: Var(name), _}, _, proof, _) =>
+            proofs := [(name, Proof.rep_id(proof)), ...proofs^]
+          | _ => ()
+          };
+          continue(e);
+        },
+      elab,
+    );
+  List.rev_map(
+    ~f=
+      ((name, id)) => {
+        let checked =
+          ProofMap.lookup(id, proof_map)
+          |> Option.map(~f=(entry: ProofMap.entry) =>
+               facts(
+                 ~captured=entry.ctx.captured,
+                 SemanticCtx.get_ctx(entry.ctx),
+               )
+             );
+        let static =
+          Statics.Map.lookup(id, statics)
+          |> Option.map(~f=info => facts(Info.ctx_of(info)));
+        (name, checked, static);
+      },
+    proofs^,
+  );
+};
+
+let fact = triple(string, bool, bool);
+
+let check_scopes =
+    (src, ~expected: list((string, list((string, bool, bool))))) => {
+  let sorted = l => List.sort(~compare=Poly.compare, l);
+  let scopes = scopes(src);
+  let as_scoped_by = side =>
+    List.map(
+      ~f=((name, checked, static)) => (name, side(checked, static)),
+      scopes,
+    )
+    |> sorted;
+  let expected =
+    List.map(~f=((name, facts)) => (name, Some(facts)), expected)
+    |> sorted;
+  let scope = list(pair(string, option(list(fact))));
+  check(
+    scope,
+    "as the statics scope them",
+    expected,
+    as_scoped_by((_, static) => static),
+  );
+  check(
+    scope,
+    "as the checker scopes them",
+    expected,
+    as_scoped_by((checked, _) => checked),
+  );
+};
+
+/* `t` holds of this `f`, and not of `f_rebound`. */
+let t_about_f = "let f = fun x: Int -> x + 1 in theorem t = f(1) == 2 proof from f(1) do step end; from 1 + 1 do step end; step in ";
+let f_rebound = "let f = fun x: Int -> x + 5 in ";
+
+/* The ways a step can cite `t`: by name, as a `have` premise it
+ * discharges, through an alias, and spelled out. Each puts `f(1) == 2`
+ * into the goal as an antecedent. */
+let citations = [
+  "revert t",
+  "have f(1) == 2 proof ? => revert have",
+  "alias h = t => revert h",
+  "revert f(1) == 2",
+];
+
+/* Theorem `u = goal`, proved by citing `t` and evaluating the antecedent,
+ * with `f(1)` stepping to `1 + k`. With `f` rebound the antecedent is
+ * false, so this proves any goal. */
+let citing_t = (~k, ~goal, citation) =>
+  Printf.sprintf(
+    "theorem u = %s proof %s => from f(1) do step end; from 1 + %d do step end; from %d == 2 do step end; step in u",
+    goal,
+    citation,
+    k,
+    1 + k,
+  );
+
+let tests = (
+  "TheoremNamespace",
+  [
+    test_case("later theorems see earlier ones, innermost first", `Quick, () =>
+      check_scopes(
+        "let x = 1 in theorem a = x == 1 proof ? in theorem b = x + 0 == 1 proof ? in theorem c = true proof ? in 0",
+        ~expected=[
+          ("a", []),
+          ("b", [("a", false, false)]),
+          ("c", [("b", false, false), ("a", false, false)]),
+        ],
+      )
+    ),
+    test_case("a theorem in a definition is out of scope after it", `Quick, () =>
+      check_scopes(
+        "let y = (theorem a = 1 == 1 proof ? in 5) in theorem b = true proof ? in y",
+        ~expected=[("a", []), ("b", [])],
+      )
+    ),
+    test_case("a theorem of the same name shadows", `Quick, () =>
+      check_scopes(
+        "theorem a = 1 == 1 proof ? in theorem a = 2 == 2 proof ? in theorem c = true proof ? in 0",
+        ~expected=[
+          ("a", []),
+          ("a", [("a", false, false)]),
+          ("c", [("a", false, false), ("a", false, true)]),
+        ],
+      )
+    ),
+    test_case("rebinding a variable a theorem names captures it", `Quick, () =>
+      check_scopes(
+        "let x = 1 in let z = 0 in theorem a = x == 1 proof ? in let z = 3 in theorem b = true proof ? in let x = 2 in theorem c = true proof ? in 0",
+        ~expected=[
+          ("a", []),
+          ("b", [("a", false, false)]),
+          ("c", [("b", false, false), ("a", true, false)]),
+        ],
+      )
+    ),
+    test_case(
+      "rebinding a variable a theorem names only in a let's definition captures it",
+      `Quick,
+      () =>
+      check_scopes(
+        "let x = 1 in theorem a = (let x = x in x) == 1 proof ? in let x = 2 in theorem c = true proof ? in 0",
+        ~expected=[("a", []), ("c", [("a", true, false)])],
+      )
+    ),
+    test_case(
+      "a theorem is citable while its names keep their meaning", `Quick, () =>
+      List.iter(
+        citations,
+        ~f=citation => {
+          let (pm, proof) =
+            run_named(
+              "u",
+              t_about_f ++ citing_t(~k=1, ~goal="true", citation),
+            );
+          check_proven(citation, pm, proof);
+        },
+      )
+    ),
+    test_case(
+      "a theorem about a name the program has rebound can't be cited",
+      `Quick,
+      () =>
+      List.iter(
+        citations,
+        ~f=citation => {
+          let (pm, proof) =
+            run_named(
+              "u",
+              t_about_f
+              ++ f_rebound
+              ++ citing_t(~k=5, ~goal="false", citation),
+            );
+          switch (ProofMap.full_status_of_proof(pm, proof)) {
+          | Proven =>
+            Alcotest.fail(
+              citation ++ " proves `false` from `t`\n" ++ dump(pm, proof),
+            )
+          | ProvenModulo(_)
+          | Refuted
+          | Incomplete => ()
+          };
+        },
+      )
+    ),
+    test_case(
+      "citing a theorem about a rebound name is marked with that name",
+      `Quick,
+      () => {
+        let captured =
+          ProofMark.CitesCaptured({
+            theorem: "t",
+            rebound: ["f"],
+          });
+        List.iter(
+          [
+            "from f(1) do rewrite t end end",
+            "revert t => ?",
+            "alias h = t => ?",
+            "revert f(1) == 2 => ?",
+          ],
+          ~f=proof => {
+            let (pm, p) =
+              run_named(
+                "u",
+                t_about_f
+                ++ f_rebound
+                ++ "theorem u = f(1) == 2 proof "
+                ++ proof
+                ++ " in u",
+              );
+            Alcotest.check(
+              Alcotest.bool,
+              proof ++ " is marked\n" ++ dump(pm, p),
+              true,
+              has_mark_kind(pm, p, Poly.equal(captured)),
+            );
+          },
+        );
+      },
+    ),
+    test_case(
+      "the mark lists every rebound name the theorem mentions, and no other",
+      `Quick,
+      () => {
+        let (pm, p) =
+          run_named(
+            "u",
+            "let f = fun x: Int -> x in let g = fun x: Int -> x in let k = 0 in "
+            ++ "theorem t = f(1) == g(1) proof ? in "
+            ++ "let g = fun x: Int -> x + 1 in let k = 1 in let f = fun x: Int -> x + 2 in "
+            ++ "theorem u = false proof revert t => ? in u",
+          );
+        Alcotest.check(
+          Alcotest.bool,
+          "marked\n" ++ dump(pm, p),
+          true,
+          has_mark_kind(
+            pm,
+            p,
+            Poly.equal(
+              ProofMark.CitesCaptured({
+                theorem: "t",
+                rebound: ["f", "g"],
+              }),
+            ),
+          ),
+        );
+      },
+    ),
+    test_case(
+      "the message names the theorem and the rebound variables",
+      `Quick,
+      () => {
+        let globals = Web.Globals.Model.init();
+        let message = rebound =>
+          Web.ProofMarkView.message(
+            ~globals,
+            CitesCaptured({
+              theorem: "t",
+              rebound,
+            }),
+          )
+          |> List.map(
+               ~f=
+                 fun
+                 | Virtual_dom.Vdom.Node.Text(s) => s
+                 | _ => "",
+             )
+          |> String.concat;
+        Alcotest.check(
+          Alcotest.string,
+          "one variable",
+          "`t` is about an earlier `f`; `f` has been rebound since `t` was stated.",
+          message(["f"]),
+        );
+        Alcotest.check(
+          Alcotest.string,
+          "two variables",
+          "`t` is about earlier `f`, `g`; they have been rebound since `t` was stated.",
+          message(["f", "g"]),
+        );
+      },
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/Test_MatchExp.re</code> · Metavariable matching tests.</summary>

<!-- changetour:hunk file="test/Test_MatchExp.re" summary="Metavariable matching tests." baseBlob="50d852ea9da62d116d9488ff5f366fd08ba385d3" -->

```diff
@@ -196,3 +196,185 @@ let tests = [
     ],
   ),
 ];
+
+/* ---- Pattern metavariables in target slots (MetaVar / match_pattern) ---
+ *
+ * `$e` matches any expression, `$v` any value, and both are non-linear
+ * (occurrences are independent), exactly as in stepper filters. Named
+ * metavariables `$x` are linear: every occurrence must agree.
+ */
+
+let pattern_check = (~env=Language.Environment.empty, pat, exp, expected, ()) =>
+  check(
+    Alcotest.bool,
+    pat ++ " matches " ++ exp,
+    expected,
+    Language.MatchExp.matches_pattern(~env, parse_exp(pat), parse_exp(exp)),
+  );
+
+/* `Occurrence.nth_pattern` indexes among pattern matches. Returns the
+ * matched subterm rendered back to a string for easy comparison. */
+let nth_pat_check = (pat, n, target, expected: option(string), ()) => {
+  let matched =
+    Language.Occurrence.nth_pattern(parse_exp(pat), n, parse_exp(target));
+  switch (expected, matched) {
+  | (None, None) =>
+    check(
+      Alcotest.bool,
+      pat ++ " has no match #" ++ string_of_int(n),
+      true,
+      true,
+    )
+  | (Some(exp), Some(got)) =>
+    if (!Language.Exp.fast_equal(got, parse_exp(exp))) {
+      Alcotest.fail(
+        pat
+        ++ " match #"
+        ++ string_of_int(n)
+        ++ ": expected "
+        ++ exp
+        ++ " but got "
+        ++ Language.Exp.show(got),
+      );
+    }
+  | (Some(exp), None) =>
+    Alcotest.fail("expected match " ++ exp ++ " for " ++ pat)
+  | (None, Some(_)) => Alcotest.fail("expected no match for " ++ pat)
+  };
+};
+
+/* For a metavariable-free target, the dispatcher the checker uses has to
+ * agree with the exact-match `Occurrence.nth` lookup. */
+let ground_regression_check = (target, n, goal, ()) => {
+  let target' = parse_exp(target);
+  let goal' = parse_exp(goal);
+  let old = Language.Occurrence.nth(target', n, goal');
+  let new_ = Language.Occurrence.nth_target(target', n, goal');
+  check(
+    Alcotest.bool,
+    "ground target `" ++ target ++ "` #" ++ string_of_int(n) ++ " unchanged",
+    true,
+    Option.equal(Language.Exp.fast_equal, old, new_),
+  );
+};
+
+let pattern_tests = [
+  (
+    "MetaVar patterns",
+    [
+      /* $e: any expression, and non-linear. */
+      test_case(
+        "$e matches a literal",
+        `Quick,
+        pattern_check("$e", "1", true),
+      ),
+      test_case(
+        "$e matches a compound expression",
+        `Quick,
+        pattern_check("$e", "1 + 2", true),
+      ),
+      test_case(
+        "$e == $e matches a reflexive equation",
+        `Quick,
+        pattern_check("$e == $e", "1 == 1", true),
+      ),
+      test_case(
+        "$e is non-linear: sides need not agree",
+        `Quick,
+        pattern_check("$e == $e", "1 == 2", true),
+      ),
+      test_case(
+        "$e still respects the surrounding structure",
+        `Quick,
+        pattern_check("$e == $e", "1 + 2", false),
+      ),
+      /* $v: any value. */
+      test_case(
+        "$v matches a value",
+        `Quick,
+        pattern_check("$v + $v", "1 + 2", true),
+      ),
+      test_case(
+        "$v rejects a non-value operand",
+        `Quick,
+        pattern_check("$v + $v", "(1 + 2) + 4", false),
+      ),
+      test_case(
+        "$e accepts where $v rejects",
+        `Quick,
+        pattern_check("$e + $e", "(1 + 2) + 4", true),
+      ),
+      /* Named metavariables are linear. */
+      test_case(
+        "$x == $x requires both sides to agree",
+        `Quick,
+        pattern_check("$x == $x", "1 == 1", true),
+      ),
+      test_case(
+        "$x == $x rejects differing sides",
+        `Quick,
+        pattern_check("$x == $x", "1 == 2", false),
+      ),
+      /* Ground patterns are the degenerate case. */
+      test_case(
+        "a ground pattern matches only itself",
+        `Quick,
+        pattern_check("1 + 2", "1 + 2", true),
+      ),
+      test_case(
+        "a ground pattern rejects a different term",
+        `Quick,
+        pattern_check("1 + 2", "1 + 3", false),
+      ),
+      /* A focus's `at n` indexes among pattern matches.
+       * 1. The match is the parenthesized node: pattern matching
+       *    ignores parens, so the outermost matching node is `(1 + 2)`
+       *    itself, which is also the node the exact-match lookup
+       *    returns.
+       * 2. Matches count left to right in the source. `nth_pattern` uses
+       *    the same traversal as `Occurrence.nth`, so `at n` counts
+       *    pattern matches in the order it counts exact occurrences. */
+      test_case(
+        "nth_exp_pat: first $v + $v match",
+        `Quick,
+        nth_pat_check("$v + $v", 0, "(1 + 2) + (3 + 4)", Some("(1 + 2)")),
+      ),
+      test_case(
+        "nth_exp_pat: second $v + $v match",
+        `Quick,
+        nth_pat_check("$v + $v", 1, "(1 + 2) + (3 + 4)", Some("(3 + 4)")),
+      ),
+      test_case(
+        "nth_exp_pat: no third match",
+        `Quick,
+        nth_pat_check("$v + $v", 2, "(1 + 2) + (3 + 4)", None),
+      ),
+      test_case(
+        "nth_exp_pat: $e + $e takes the outermost sum first",
+        `Quick,
+        nth_pat_check(
+          "$e + $e",
+          0,
+          "(1 + 2) + (3 + 4)",
+          Some("(1 + 2) + (3 + 4)"),
+        ),
+      ),
+      /* Ground targets against the exact-match lookup. */
+      test_case(
+        "ground regression: occurrence 0",
+        `Quick,
+        ground_regression_check("1 + 2", 0, "(1 + 2) + (1 + 2) == 6"),
+      ),
+      test_case(
+        "ground regression: occurrence 1",
+        `Quick,
+        ground_regression_check("1 + 2", 1, "(1 + 2) + (1 + 2) == 6"),
+      ),
+      test_case(
+        "ground regression: missing occurrence",
+        `Quick,
+        ground_regression_check("9 + 9", 0, "(1 + 2) + (1 + 2) == 6"),
+      ),
+    ],
+  ),
+];
```

</details>

<details>
<summary><code>test/Test_ProofRuleMentions.re</code> · `ProofRule.mentions_any` tests.</summary>

<!-- changetour:hunk file="test/Test_ProofRuleMentions.re" summary="`ProofRule.mentions_any` tests." baseBlob="c9bd83f2ec029f2bef7f343c053dca57098049db" -->

```diff
@@ -0,0 +1,127 @@
+open Alcotest;
+
+/* `ProofRule.mentions_any` answers "does this fact mention x free?" for the
+ * prover's capture tests (`ProofCtx.of_theorem_ctx`'s `is_captured`,
+ * `ProofCheck`'s generalize). It walks the rule directly rather than
+ * running statics on it, which overflows a browser worker's stack on
+ * docs/stlc-progress-example.hazel (see `test/run_node.sh` for why the
+ * suite doesn't see stack limits).
+ *
+ * These pin occurrence, shadowing by every binding form the walk
+ * special-cases, and the reach into assumptions and into expressions
+ * nested under types. */
+
+let parse_exp = (s: string) =>
+  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
+  | Some(e) => e
+  | None => Alcotest.fail("Failed to parse expression: " ++ s)
+  };
+
+let mentions = (name: string, src: string): bool =>
+  Language.ProofRule.mentions_any(
+    Language.ProofRule.exp_to_rule(parse_exp(src)),
+    [name],
+  );
+
+let check_mentions = (~expected: bool, name, src, ()) =>
+  check(
+    bool,
+    (expected ? "mentions " : "does not mention ") ++ name ++ ": " ++ src,
+    expected,
+    mentions(name, src),
+  );
+
+let tests = [
+  (
+    "ProofRule.mentions_any",
+    [
+      test_case(
+        "free occurrence in the conclusion",
+        `Quick,
+        check_mentions(~expected=true, "x", "x == 1"),
+      ),
+      test_case(
+        "absent name",
+        `Quick,
+        check_mentions(~expected=false, "y", "x == 1"),
+      ),
+      test_case(
+        "free occurrence in an assumption",
+        `Quick,
+        check_mentions(~expected=true, "x", "x == 1 ==> 2 == 2"),
+      ),
+      test_case(
+        "the rule's own forall binder is not a mention",
+        `Quick,
+        check_mentions(~expected=false, "x", "forall x: Int -> x == 1"),
+      ),
+      test_case(
+        "a rule binder shadows only itself",
+        `Quick,
+        check_mentions(~expected=true, "y", "forall x: Int -> x == y"),
+      ),
+      test_case(
+        "shadowed by an inner fun binder",
+        `Quick,
+        check_mentions(~expected=false, "x", "(fun x -> x)(1) == 1"),
+      ),
+      test_case(
+        "free under an inner fun binder",
+        `Quick,
+        check_mentions(~expected=true, "x", "(fun y -> x)(1) == 1"),
+      ),
+      test_case(
+        "shadowed by an inner let binder",
+        `Quick,
+        check_mentions(~expected=false, "x", "(let x = 1 in x) == 1"),
+      ),
+      test_case(
+        "free in an inner let's body",
+        `Quick,
+        check_mentions(~expected=true, "x", "(let y = 1 in x) == 1"),
+      ),
+      test_case(
+        "free in an inner let's definition, which its binder doesn't scope over",
+        `Quick,
+        check_mentions(~expected=true, "x", "(let x = x in x) == 1"),
+      ),
+      test_case(
+        "free in a theorem's body: its name binds no variable",
+        `Quick,
+        check_mentions(
+          ~expected=true,
+          "t",
+          "(theorem t = true proof ? in t) == 1",
+        ),
+      ),
+      test_case(
+        "free in a theorem's statement",
+        `Quick,
+        check_mentions(
+          ~expected=true,
+          "t",
+          "(theorem t = t proof ? in true) == true",
+        ),
+      ),
+      test_case(
+        "shadowed by a case branch's pattern",
+        `Quick,
+        check_mentions(~expected=false, "x", "(case 1 | x => x end) == 1"),
+      ),
+      test_case(
+        "free in a case scrutinee that a branch shadows",
+        `Quick,
+        check_mentions(~expected=true, "x", "(case x | x => x end) == 1"),
+      ),
+      test_case(
+        "shadowed by an inner forall",
+        `Quick,
+        check_mentions(
+          ~expected=false,
+          "x",
+          "(forall x: Int -> x == 1) == true",
+        ),
+      ),
+    ],
+  ),
+];
```

</details>

<details>
<summary><code>test/evaluator/Test_ListFoldLibrary.re</code> · A small Bool-fold proof library.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ListFoldLibrary.re" summary="A small Bool-fold proof library." baseBlob="f7f9cc5ae3893b8a4cbe5eca1772965fb81b235d" -->

```diff
@@ -0,0 +1,74 @@
+open Alcotest;
+open Test_ProofMap.Harness;
+
+/* A small proof library: a Bool fold and its accumulator laws, where each
+ * later lemma cites the earlier ones. */
+
+let library = {|let foldl = fun (xs : [Bool], f, acc : Bool) ->
+  case xs | [] => acc | x :: rest => foldl(rest, f, f(acc, x)) end in
+let conj = fun (acc : Bool, x : Bool) -> acc && x in
+theorem true_and = forall (p : Bool) -> (true && p) == p proof
+  induction p
+  | true => from true && true do step end;
+    from true == true do step end
+  | false => from true && false do step end;
+    from false == false do step end
+  end
+in
+theorem fold_conj_false = forall (xs : [Bool]) -> foldl(xs, conj, false) == false proof
+  induction xs
+  | [] => from foldl([], conj, false) do step end;
+    from false == false do step end
+  | h :: t => from foldl(h :: t, conj, false) do step end;
+    from conj(false, h) do step end;
+    from false && h do step end;
+    from foldl(t, conj, false) do rewrite ih_t end end;
+    from false == false do step end
+  end
+in
+theorem fold_conj_acc = forall (b : Bool) -> forall (xs : [Bool]) ->
+  foldl(xs, conj, b) == (b && foldl(xs, conj, true)) proof
+  induction b
+  | true => from true && foldl(xs, conj, true) do rewrite true_and end end;
+    from foldl(xs, conj, true) == foldl(xs, conj, true) do rewrite refl end end
+  | false => from foldl(xs, conj, false) do rewrite fold_conj_false end end;
+    from false && foldl(xs, conj, true) do step end;
+    from false == false do step end
+  end
+in
+theorem fold_conj_cons = forall (h : Bool) -> forall (t : [Bool]) ->
+  foldl(h :: t, conj, true) == (h && foldl(t, conj, true)) proof
+  from foldl(h :: t, conj, true) do step end;
+  from conj(true, h) do step end;
+  from true && h do step end;
+  from foldl(t, conj, h) do rewrite fold_conj_acc end end;
+  induction h
+  | true => from true && foldl(t, conj, true) do rewrite true_and end end;
+    from true && foldl(t, conj, true) do rewrite true_and end end;
+    from foldl(t, conj, true) == foldl(t, conj, true) do rewrite refl end end
+  | false => from false && foldl(t, conj, true) do step end;
+    from false && foldl(t, conj, true) do step end;
+    from false == false do step end
+  end
+in
+0|};
+
+let proven = (name: string) =>
+  test_case(
+    name ++ " is proven",
+    `Quick,
+    () => {
+      let (pm, proof) = run_named(name, library);
+      check_proven(name, pm, proof);
+    },
+  );
+
+let tests = (
+  "ProofLibrary.ListFold",
+  [
+    proven("true_and"),
+    proven("fold_conj_false"),
+    proven("fold_conj_acc"),
+    proven("fold_conj_cons"),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_ClosureLibrary.re</code> · Why the closure lemmas can't be proved in Hazel.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ClosureLibrary.re" summary="Why the closure lemmas can't be proved in Hazel." baseBlob="f39ea9023209dcff976bf19bb9bcfaaafa6ffd58" -->

```diff
@@ -0,0 +1,468 @@
+open Alcotest;
+open Language;
+open Test_ProofMap.Harness;
+
+/* How far the six arithmetic closure lemmas of
+ * `src/language/proof/Axioms.re` can be proved in Hazel itself, rather
+ * than trusted as axioms.
+ *
+ * None of the six can be, and all for the same reason. Rewriting can only
+ * relate two predicates when some cited equation mentions both, and no
+ * built-in axiom mentions two different arithmetic comparisons: the
+ * Kleene axioms are purely boolean (`and_comm`, `impl_def`, ...),
+ * `refl` is reflexivity, and the only equations relating `>` to `!=`,
+ * or `a > 0`/`b > 0` to `a * b > 0`, are the six closure lemmas
+ * themselves, which would be circular. Evaluation can't bridge the gap
+ * either: on a symbolic operand a comparison is stuck (`NothingToStep`,
+ * `test_pin_symbolic_comparison_is_stuck`). Proving them needs
+ * monotonicity reasoning over ordered arithmetic, and
+ * `pow_pos` also needs induction on the exponent, which no Hazel numeric
+ * type provides (`test_pin_no_numeric_induction_hypothesis`).
+ *
+ * Nor can one lemma be proved from another: no two share a pair of
+ * comparisons. (`pos_mul` + `nonzero_of_pos` give `nonzero_mul` only for
+ * positive arguments.)
+ *
+ * So the file pins, as Test_Milestone_STLC does, each lemma's longest
+ * mark-free partial proof, its status, its obligations, and a `FRICTION:`
+ * note naming what is missing. Also:
+ *   - each lemma's true branch is closed (the bool split substitutes in
+ *     the goal, leaving the literal `true`), so half of each proof is
+ *     real;
+ *   - `nonzero_of_pos`'s a1 == 0 sub-case closes by the revert-based ex
+ *     falso idiom (`test_zero_case_closes_by_ex_falso`);
+ *   - every lemma's closed instances are fully proven by evaluation
+ *     (section D). */
+
+let has_mark_kind = Test_ProofMap.has_mark_kind;
+
+let is_remote = (ob: Obligation.t): bool =>
+  switch (ob.discharge) {
+  | Remote(_) => true
+  | _ => false
+  };
+
+let is_evaluated = (ob: Obligation.t): bool =>
+  Poly.equal(ob.discharge, Evaluated);
+
+/* --- Section A: the six statements ------------------------------------- */
+
+/* Each is the corresponding `Axioms.re` entry transcribed into surface
+ * syntax, identical up to binder names (a/b -> a1/b1). The Axioms.re
+ * builder is quoted above each one so the correspondence is checkable by
+ * eye. `==>` is right-associative, and the nested antecedent is written
+ * without parentheses, the shape `Axioms.foralls` builds.
+ *
+ * The conclusions are bare booleans, read as `P == true`
+ * (`ProofRule.BoolReading`). */
+
+/* forall("a", gt0(a) ==>> neq0(a)) */
+let stmt_nonzero_of_pos = "forall a1 -> a1 > 0 ==> a1 != 0";
+
+/* forall("a", lt0(a) ==>> neq0(a)) */
+let stmt_nonzero_of_neg = "forall a1 -> a1 < 0 ==> a1 != 0";
+
+/* foralls(["a","b"], neq0(a) ==>> (neq0(b) ==>> neq0(mul(a,b)))) */
+let stmt_nonzero_mul = "forall a1 -> forall b1 -> a1 != 0 ==> b1 != 0 ==> a1 * b1 != 0";
+
+/* foralls(["a","b"], gt0(a) ==>> (gt0(b) ==>> gt0(mul(a,b)))) */
+let stmt_pos_mul = "forall a1 -> forall b1 -> a1 > 0 ==> b1 > 0 ==> a1 * b1 > 0";
+
+/* foralls(["a","b"], gt0(a) ==>> (gt0(b) ==>> gt0(add(a,b)))) */
+let stmt_pos_add = "forall a1 -> forall b1 -> a1 > 0 ==> b1 > 0 ==> a1 + b1 > 0";
+
+/* foralls(["a","b"], gt0(a) ==>> (geq0(b) ==>> gt0(pow(a,b)))) */
+let stmt_pow_pos = "forall a1 -> forall b1 -> a1 > 0 ==> b1 >= 0 ==> a1 ** b1 > 0";
+
+let theorem = (name: string, stmt: string, proof: string): string =>
+  "theorem " ++ name ++ " = " ++ stmt ++ " proof " ++ proof ++ " in " ++ name;
+
+/* --- Section B: the six partial proofs ---------------------------------- */
+
+/* The shared proof skeleton. The goal core of every closure lemma is
+ * the bare predicate `P`, so:
+ *   1. assume-intro each antecedent (no obligation);
+ *   2. bool-split on P itself. The split substitutes in the goal here
+ *      (P is written exactly as it appears, with no env inlining,
+ *      unlike Test_Milestone_STLC's computed scrutinees), so the
+ *      branches come out as the literals `true` and `false`;
+ *   3. the true branch's goal is then `true`, and the hole passes it
+ *      through;
+ *   4. the false branch is where the arithmetic content is, and where
+ *      the proof gets stuck.
+ *
+ * FRICTION (all six): in the false branch the goal is `false` with the
+ * split's `case_eq` (`P == false`) and the intro'd antecedents in scope.
+ * Closing it means deriving a contradiction between two different
+ * arithmetic comparisons over a symbolic Int (e.g. `a1 > 0` against
+ * `(a1 != 0) == false`). Every available move fails:
+ *   - Rewriting needs an equation mentioning both comparisons. The only
+ *     such equations in scope are the six closure lemmas themselves
+ *     (circular).
+ *   - Evaluation is stuck: `a1 > 0` on a symbolic `a1` yields
+ *     `NothingToStep`, so reverting the antecedent into the goal gives
+ *     `a1 > 0 ==> false`, which can't be falsified. Ex falso works only
+ *     once `a1` is a literal (`test_zero_case_closes_by_ex_falso`).
+ *   - Splitting further doesn't help: Int/Nat case analysis is
+ *     `| 0 => | n =>` (a literal and a catch-all,
+ *     `test_pin_no_numeric_induction_hypothesis`), so the catch-all
+ *     branch reproduces the original goal with no inductive hypothesis. */
+let partial_proof = (antecedents: list(string), predicate: string): string =>
+  List.fold_right(
+    ~f=(a, rest) => "assume h = " ++ a ++ " => " ++ rest,
+    antecedents,
+    ~init="cases " ++ predicate ++ " | true => ? | false => ? end",
+  );
+
+let src_nonzero_of_pos =
+  theorem(
+    "nonzero_of_pos_proved",
+    stmt_nonzero_of_pos,
+    partial_proof(["a1 > 0"], "a1 != 0"),
+  );
+
+let src_nonzero_of_neg =
+  theorem(
+    "nonzero_of_neg_proved",
+    stmt_nonzero_of_neg,
+    partial_proof(["a1 < 0"], "a1 != 0"),
+  );
+
+let src_nonzero_mul =
+  theorem(
+    "nonzero_mul_proved",
+    stmt_nonzero_mul,
+    partial_proof(["a1 != 0", "b1 != 0"], "a1 * b1 != 0"),
+  );
+
+let src_pos_mul =
+  theorem(
+    "pos_mul_proved",
+    stmt_pos_mul,
+    partial_proof(["a1 > 0", "b1 > 0"], "a1 * b1 > 0"),
+  );
+
+let src_pos_add =
+  theorem(
+    "pos_add_proved",
+    stmt_pos_add,
+    partial_proof(["a1 > 0", "b1 > 0"], "a1 + b1 > 0"),
+  );
+
+let src_pow_pos =
+  theorem(
+    "pow_pos_proved",
+    stmt_pow_pos,
+    partial_proof(["a1 > 0", "b1 >= 0"], "a1 ** b1 > 0"),
+  );
+
+/* Every partial proof pins identically: mark-free (every retained step
+ * goes through), no pending obligations, and `Incomplete`, with one
+ * hole per lemma. The true branch really is proven; only the
+ * false branch is open. */
+let check_partial = (name: string, src: string, expected_obs: int): unit => {
+  let (pm, proof) = run_named(name, src);
+  check_mark_free(name, pm, proof);
+  check_obligation_count(
+    name ++ ": obligation count",
+    expected_obs,
+    pm,
+    proof,
+  );
+  if (List.exists(
+        ~f=Obligation.is_pending,
+        ProofMap.obligations_of_proof(pm, proof),
+      )) {
+    Alcotest.fail(
+      name ++ ": no obligation should be Pending\n" ++ dump(pm, proof),
+    );
+  };
+  check_status(
+    name ++ " pins as Incomplete (one documented false-branch hole)",
+    ProofMap.Incomplete,
+    pm,
+    proof,
+  );
+};
+
+let test_nonzero_of_pos_partial = () =>
+  check_partial("nonzero_of_pos_proved", src_nonzero_of_pos, 0);
+let test_nonzero_of_neg_partial = () =>
+  check_partial("nonzero_of_neg_proved", src_nonzero_of_neg, 0);
+let test_nonzero_mul_partial = () =>
+  check_partial("nonzero_mul_proved", src_nonzero_mul, 0);
+let test_pos_mul_partial = () =>
+  check_partial("pos_mul_proved", src_pos_mul, 0);
+let test_pos_add_partial = () =>
+  check_partial("pos_add_proved", src_pos_add, 0);
+
+/* pow_pos is the only one of the six that incurs an obligation: the bool
+ * split's domain scan sees `a1 ** b1` and emits `b1 >= 0`, which
+ * discharges Remote against the intro'd second antecedent. */
+let test_pow_pos_partial = () => {
+  check_partial("pow_pos_proved", src_pow_pos, 1);
+  let (pm, proof) = run_named("pow_pos_proved", src_pow_pos);
+  switch (ProofMap.obligations_of_proof(pm, proof)) {
+  | [ob] =>
+    Test_ProofMap.check_exp(
+      "pow_pos's split emits the ** domain condition",
+      "b1 >= 0",
+      ob.goal,
+    );
+    Alcotest.check(
+      Alcotest.bool,
+      "discharged Remote against the intro'd antecedent",
+      true,
+      is_remote(ob),
+    );
+  | obs =>
+    Alcotest.fail(
+      "expected exactly one obligation, got "
+      ++ string_of_int(List.length(obs)),
+    )
+  };
+};
+
+/* --- Section C: friction pins -------------------------------------------
+ *
+ * The checker facts the header's conclusion rests on. Each fails if the
+ * limitation goes away, which is the signal to revisit this file. */
+
+/* (C1) A comparison on a symbolic operand doesn't step, so closed
+ * evaluation can't decide it and ex falso has nothing to compute
+ * with. */
+let test_pin_symbolic_comparison_is_stuck = () => {
+  let (pm, proof) =
+    run_named(
+      "t",
+      theorem(
+        "t",
+        stmt_nonzero_of_pos,
+        "assume h = a1 > 0 => from a1 != 0 do step end; ?",
+      ),
+    );
+  if (!
+        has_mark_kind(
+          pm,
+          proof,
+          fun
+          | ProofMark.NothingToStep => true
+          | _ => false,
+        )) {
+    Alcotest.fail(
+      "a symbolic `a1 != 0` unexpectedly stepped -- evaluation gained "
+      ++ "symbolic arithmetic; revisit the closure-library verdict!\n"
+      ++ dump(pm, proof),
+    );
+  };
+};
+
+/* (C4) A nested antecedent in parentheses, as `Axioms.re`'s `==>>`
+ * reads, is introduced as the bare one is. */
+let test_parens_nested_antecedent_introduced = () => {
+  let parenthesised = "forall a1 -> forall b1 -> a1 != 0 ==> (b1 != 0 ==> a1 * b1 != 0)";
+  let (pm, proof) =
+    run_named(
+      "t",
+      theorem(
+        "t",
+        parenthesised,
+        partial_proof(["a1 != 0", "b1 != 0"], "a1 * b1 != 0"),
+      ),
+    );
+  check_obligation_count(
+    "the parenthesised nested antecedent is introduced",
+    0,
+    pm,
+    proof,
+  );
+};
+
+/* (C5) The false branch's a1 == 0 sub-case does close, by the
+ * revert-based ex falso idiom. Split the symbolic `a1` into the literal
+ * `0` and a catch-all; in the `0` branch the split's `case_eq` is
+ * `a1 == 0`, which rewrites `a1` to `0` inside the reverted antecedent,
+ * evaluation falsifies `0 > 0`, and `==>` collapses the goal to `true`.
+ * Only the catch-all branch (an arbitrary Int) stays open: the missing
+ * induction principle of (C2). The obstacle is symbolic operands, not
+ * the idiom. */
+let ex_falso_src =
+  theorem(
+    "t",
+    stmt_nonzero_of_pos,
+    "assume h = a1 > 0 => cases a1 != 0 "
+    ++ "| true => ? "
+    ++ "| false => cases a1 "
+    /* Inside the inner `a1` split, `case_eq` denotes that split's
+     * equation, which shadows the enclosing `a1 != 0` one. */
+    ++ "| 0 => revert a1 > 0 => from a1 do rewrite case_eq end end; "
+    ++ "from 0 > 0 do step end; from false ==> false do step end "
+    ++ "| n => ? end end",
+  );
+
+/* --- Section D: closed instances --------------------------------------
+ *
+ * The lemmas can't be proved in general, but every closed instance of
+ * each (the whole `==>` statement instantiated at literals) is decided
+ * by evaluation, so a `have` of one with no subproof discharges as
+ * `Evaluated`. That spot-checks that every closed instance of a theorem
+ * evaluates to true.
+ *
+ * Two instances per lemma, including boundary cases: a negative factor
+ * for `nonzero_mul`, `b1 == 0` for `pow_pos` (5 ** 0 == 1 > 0, the case
+ * the `b >= 0` guard exists to admit while excluding negatives). */
+
+let closed_instance = (name: string, fact: string): string =>
+  theorem(
+    name,
+    "1 == 1",
+    "have " ++ fact ++ " proof ? => from 1 == 1 do rewrite refl end end",
+  );
+
+let instances: list((string, string)) = [
+  ("nonzero_of_pos_at_7", "7 > 0 ==> 7 != 0"),
+  ("nonzero_of_pos_at_1", "1 > 0 ==> 1 != 0"),
+  ("nonzero_of_neg_at_neg3", "-3 < 0 ==> -3 != 0"),
+  ("nonzero_of_neg_at_neg1", "-1 < 0 ==> -1 != 0"),
+  ("nonzero_mul_at_2_3", "2 != 0 ==> 3 != 0 ==> 2 * 3 != 0"),
+  ("nonzero_mul_at_neg2_5", "-2 != 0 ==> 5 != 0 ==> -2 * 5 != 0"),
+  ("pos_mul_at_2_3", "2 > 0 ==> 3 > 0 ==> 2 * 3 > 0"),
+  ("pos_mul_at_1_1", "1 > 0 ==> 1 > 0 ==> 1 * 1 > 0"),
+  ("pos_add_at_2_3", "2 > 0 ==> 3 > 0 ==> 2 + 3 > 0"),
+  ("pos_add_at_1_7", "1 > 0 ==> 7 > 0 ==> 1 + 7 > 0"),
+  ("pow_pos_at_2_3", "2 > 0 ==> 3 >= 0 ==> 2 ** 3 > 0"),
+  ("pow_pos_at_5_0", "5 > 0 ==> 0 >= 0 ==> 5 ** 0 > 0"),
+];
+
+let check_instance = ((name, fact)): unit => {
+  let src = closed_instance(name, fact);
+  let (pm, proof) = run_named(name, src);
+  check_mark_free(name, pm, proof);
+  switch (ProofMap.obligations_of_proof(pm, proof)) {
+  | [ob] when is_evaluated(ob) => ()
+  | obs =>
+    Alcotest.fail(
+      name
+      ++ ": expected exactly one Evaluated obligation, got "
+      ++ String.concat(~sep=", ", List.map(~f=show_obligation, obs))
+      ++ "\n"
+      ++ dump(pm, proof),
+    )
+  };
+  check_status(name ++ " is fully Proven", ProofMap.Proven, pm, proof);
+};
+
+let test_instances = () => List.iter(~f=check_instance, instances);
+
+/* --- How the obligations are discharged -------------------------------
+ *
+ * Every obligation the file incurs, by how it was discharged: all 13 by
+ * lookup or closed evaluation. That says nothing about proof
+ * completeness: the six open false branches incur no obligation. */
+
+let all_workload: list((string, string)) =
+  [
+    ("nonzero_of_pos_proved", src_nonzero_of_pos),
+    ("nonzero_of_neg_proved", src_nonzero_of_neg),
+    ("nonzero_mul_proved", src_nonzero_mul),
+    ("pos_mul_proved", src_pos_mul),
+    ("pos_add_proved", src_pos_add),
+    ("pow_pos_proved", src_pow_pos),
+  ]
+  @ List.map(
+      ~f=((name, fact)) => (name, closed_instance(name, fact)),
+      instances,
+    );
+
+let test_channel_distribution = () => {
+  let (remote, evaluated, pending) =
+    List.fold_left(
+      ~f=
+        ((r, e, p), (name, src)) => {
+          let (pm, proof) = run_named(name, src);
+          List.fold_left(
+            ~f=
+              ((r, e, p), ob: Obligation.t) =>
+                switch (ob.discharge) {
+                | Remote(_) => (r + 1, e, p)
+                | Evaluated => (r, e + 1, p)
+                | Pending => (r, e, p + 1)
+                },
+            ~init=(r, e, p),
+            ProofMap.obligations_of_proof(pm, proof),
+          );
+        },
+      ~init=(0, 0, 0),
+      all_workload,
+    );
+
+  Alcotest.check(
+    Alcotest.int,
+    "lookup: pow_pos's ** domain condition",
+    1,
+    remote,
+  );
+  Alcotest.check(
+    Alcotest.int,
+    "closed evaluation: the 12 closed instances",
+    12,
+    evaluated,
+  );
+  Alcotest.check(Alcotest.int, "nothing pending", 0, pending);
+};
+
+let tests = (
+  "Evaluator.ClosureLibrary",
+  [
+    test_case(
+      "nonzero_of_pos: partial, blocked on symbolic order reasoning",
+      `Quick,
+      test_nonzero_of_pos_partial,
+    ),
+    test_case(
+      "nonzero_of_neg: partial, blocked on symbolic order reasoning",
+      `Quick,
+      test_nonzero_of_neg_partial,
+    ),
+    test_case(
+      "nonzero_mul: partial, blocked on symbolic product reasoning",
+      `Quick,
+      test_nonzero_mul_partial,
+    ),
+    test_case(
+      "pos_mul: partial, blocked on sign monotonicity of *",
+      `Quick,
+      test_pos_mul_partial,
+    ),
+    test_case(
+      "pos_add: partial, blocked on monotonicity of +",
+      `Quick,
+      test_pos_add_partial,
+    ),
+    test_case(
+      "pow_pos: partial; its ** domain condition discharges Remote",
+      `Quick,
+      test_pow_pos_partial,
+    ),
+    test_case(
+      "pin: a symbolic comparison does not step",
+      `Quick,
+      test_pin_symbolic_comparison_is_stuck,
+    ),
+    test_case(
+      "a nested antecedent in parentheses is introduced",
+      `Quick,
+      test_parens_nested_antecedent_introduced,
+    ),
+    test_case(
+      "closed instances are fully proven, guards by evaluation",
+      `Quick,
+      test_instances,
+    ),
+    test_case(
+      "every obligation discharges by lookup or evaluation",
+      `Quick,
+      test_channel_distribution,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_SymbolicListBuiltins.re</code> · `@` steps symbolically.</summary>

<!-- changetour:hunk file="test/evaluator/Test_SymbolicListBuiltins.re" summary="`@` steps symbolically." baseBlob="08cf99e2ba85cccc1d8ad1dda35897431393be31" -->

```diff
@@ -0,0 +1,227 @@
+open Alcotest;
+open Language;
+open Test_Evaluator_Prelude;
+
+/* Symbolic list operators: `@` steps when its left side is in constructor
+ * form.
+ *
+ * A quantified `m: [Int]` is a `Var`, which never unboxes as a list
+ * literal, so if `@` needed both sides to be literals, `[] @ m` and
+ * `(y :: l) @ m` would be stuck inside a proof `step`. Instead `@` has
+ * defining equations, like the `case` a user-defined `append` would use:
+ *
+ *     [] @ ys        ==  ys
+ *     (x :: xs) @ ys ==  x :: (xs @ ys)
+ *
+ * They fire whenever the left side is in constructor form and the right
+ * side is final. There is no rule for
+ *   - the right unit `xs @ [] == xs`, which needs induction; or
+ *   - a left side that is a bare variable or hole.
+ *
+ * Reuses the Test_ProofMap harness. */
+
+let eval_with_proof = Test_ProofMap.eval_with_proof;
+let proof_of = Test_ProofMap.proof_of;
+let has_mark_kind = Test_ProofMap.has_mark_kind;
+
+let run = (src: string): (ProofMap.t, Proof.t) => {
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  (pm, proof_of(elab));
+};
+
+let full_status = (src: string): ProofMap.full_status => {
+  let (pm, proof) = run(src);
+  ProofMap.full_status_of_proof(pm, proof);
+};
+
+let check_status = (msg: string, expected: ProofMap.full_status, src: string) => {
+  let actual = full_status(src);
+  Alcotest.check(
+    Alcotest.bool,
+    msg ++ " (got: " ++ ProofMap.show_full_status(actual) ++ ")",
+    true,
+    Poly.equal(actual, expected),
+  );
+};
+
+let nothing_to_step = (src: string): bool => {
+  let (pm, proof) = run(src);
+  has_mark_kind(
+    pm,
+    proof,
+    fun
+    | ProofMark.NothingToStep => true
+    | _ => false,
+  );
+};
+
+/* --- 1. The two defining equations of `@` ----------------------------- */
+
+/* `[] @ m == m` with `m` quantified: the right side is a variable that
+ * will never become a literal. */
+let test_append_nil_left = () =>
+  check_status(
+    "`[] @ m` steps to `m` with m quantified",
+    ProofMap.Proven,
+    {|theorem t = forall m: [Int] -> [] @ m == m proof from [] @ m do step end; from m == m do rewrite refl end end in t|},
+  );
+
+/* `(y :: l) @ m == y :: (l @ m)`: both the cons tail and the right side are
+ * quantified variables, so nothing here can flatten to a literal. One step
+ * peels the cons. */
+let test_append_cons_left = () =>
+  check_status(
+    "`(y :: l) @ m` peels to `y :: (l @ m)` with l, m quantified",
+    ProofMap.Proven,
+    {|theorem t = forall y: Int -> forall l: [Int] -> forall m: [Int] -> (y :: l) @ m == y :: (l @ m) proof from (y :: l) @ m do step end; from y :: (l @ m) == y :: (l @ m) do rewrite refl end end in t|},
+  );
+
+/* --- 2. The ground fast path ----------------------------------------- */
+
+/* When both sides are literals, `@` concatenates in a single step to one
+ * literal rather than peeling one cons at a time. Eval and stepper tests
+ * depend on this shape. */
+let test_ground_concat_still_one_step = () =>
+  check_status(
+    "`[1, 2] @ [3]` concatenates to a literal",
+    ProofMap.Proven,
+    {|theorem t = [1, 2] @ [3] == [1, 2, 3] proof from [1, 2] @ [3] do step end; from [1, 2, 3] == [1, 2, 3] do rewrite refl end end in t|},
+  );
+
+/* --- 3. What stays stuck --------------------------------------------- */
+
+/* A bare variable on the left matches neither defining equation, so
+ * `m @ n` is stuck. (Closing `m @ n == m @ n` by reflexivity is a
+ * separate question, about totality.) */
+let test_var_left_is_stuck = () =>
+  Alcotest.check(
+    Alcotest.bool,
+    "`m @ n` with both sides variables does not step",
+    true,
+    nothing_to_step(
+      {|theorem t = forall m: [Int] -> forall n: [Int] -> m @ n == m @ n proof from m @ n do step end; ? in t|},
+    ),
+  );
+
+/* The right unit is not a primitive step: `m @ []` needs induction on
+ * `m`. If this steps, `@` has a rule the small-step semantics can't
+ * justify. */
+let test_right_unit_is_stuck = () =>
+  Alcotest.check(
+    Alcotest.bool,
+    "`m @ []` does not step (the right unit needs induction)",
+    true,
+    nothing_to_step(
+      {|theorem t = forall m: [Int] -> m @ [] == m proof from m @ [] do step end; ? in t|},
+    ),
+  );
+
+/* --- 4. `case`-defined list operations, for comparison ---------------- */
+
+/* A user-defined `case` on a cons matches constructor form: the
+ * behaviour `@` shares. */
+let test_length_cons_proves = () =>
+  check_status(
+    "a `case`-defined length proves its cons equation",
+    ProofMap.Proven,
+    {|let len = fun l -> case l | [] => 0 | h :: t => 1 + len(t) end in theorem t = forall h: Int -> forall t: [Int] -> len(h :: t) == 1 + len(t) proof from len(h :: t) do step end; from 1 + len(t) == 1 + len(t) do rewrite refl end end in t|},
+  );
+
+/* --- 5. The `append` builtin -----------------------------------------
+ *
+ * `append` is `fun (xs, ys) -> xs @ ys` (BuiltinsList.re), so it needs one
+ * extra `step` to unfold the builtin and then uses the same equations. */
+
+let test_append_nil_inherits = () =>
+  check_status(
+    "`append([], m)` unfolds to `[] @ m` and then to `m`",
+    ProofMap.Proven,
+    {|theorem t = forall m: [Int] -> append([], m) == m proof from append([], m) do step; step end; rewrite refl end in t|},
+  );
+
+let test_append_cons_inherits = () =>
+  check_status(
+    "`append(y :: l, m)` unfolds and peels to `y :: (l @ m)`",
+    ProofMap.Proven,
+    {|theorem t = forall y: Int -> forall l: [Int] -> forall m: [Int] -> append(y :: l, m) == y :: (l @ m) proof from append(y :: l, m) do step; step end; rewrite refl end in t|},
+  );
+
+/* --- 6. `fold_left`: steps, and names its recursive call ---------------
+ *
+ * `fold_left` is a HazelFn `case`, so a `step` on a cons steps, leaving
+ * the recursive call as `fold_left(t, f, f(a, h))`. With the function
+ * applied, the defining equation closes by reflexivity. */
+
+let fold_left_cons_src = {|theorem t = forall h: Int -> forall t: [Int] -> forall a: Int -> fold_left(h :: t, fun (acc, x) -> acc + x, a) == fold_left(t, fun (acc, x) -> acc + x, a + h) proof from fold_left(h :: t, fun (acc, x) -> acc + x, a) do step end; from (fun (acc, x) -> acc + x)((a, h)) do step end; rewrite refl in t|};
+
+let test_fold_left_cons_steps = () =>
+  Alcotest.check(
+    Alcotest.bool,
+    "`fold_left` on a cons steps (it is a `case`, not a ListLit unbox)",
+    false,
+    nothing_to_step(fold_left_cons_src),
+  );
+
+let test_fold_left_cons_closes = () =>
+  check_status(
+    "fold_left's cons equation closes",
+    ProofMap.Proven,
+    fold_left_cons_src,
+  );
+
+let tests = (
+  "Evaluator.SymbolicListBuiltins",
+  [
+    test_case(
+      "`[] @ m == m` proves for quantified m",
+      `Quick,
+      test_append_nil_left,
+    ),
+    test_case(
+      "`(y :: l) @ m == y :: (l @ m)` proves for quantified l, m",
+      `Quick,
+      test_append_cons_left,
+    ),
+    test_case(
+      "ground `[1, 2] @ [3]` concatenates to a literal in one step",
+      `Quick,
+      test_ground_concat_still_one_step,
+    ),
+    test_case(
+      "pin: `m @ n` with a variable on the left does not step",
+      `Quick,
+      test_var_left_is_stuck,
+    ),
+    test_case(
+      "pin: the right unit `m @ []` does not step",
+      `Quick,
+      test_right_unit_is_stuck,
+    ),
+    test_case(
+      "reference: a `case`-defined length proves its cons equation",
+      `Quick,
+      test_length_cons_proves,
+    ),
+    test_case(
+      "the `append` builtin steps too: `append([], m) == m`",
+      `Quick,
+      test_append_nil_inherits,
+    ),
+    test_case(
+      "the `append` builtin steps too: `append(y :: l, m) == y :: (l @ m)`",
+      `Quick,
+      test_append_cons_inherits,
+    ),
+    test_case(
+      "`fold_left` on a cons does step",
+      `Quick,
+      test_fold_left_cons_steps,
+    ),
+    test_case(
+      "fold_left's cons equation closes by eval and reflexivity",
+      `Quick,
+      test_fold_left_cons_closes,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_FloatEquality.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_FloatEquality.re" baseBlob="517dd285ee4a442273c2d19bf2ef71a5fa2a2567" -->

```diff
@@ -1,10 +1,12 @@
 open Language;
 open Test_Evaluator_Prelude;
 
-/* `==` has to tell apart any two floats a program can: `0.0` and `-0.0`
- * differ (`1.0 /. x` tells them apart). Comparing terms, matching float
- * patterns and checking their coverage have to agree with it. In an
- * expression `-0.0` is a negation; in a pattern it is a literal. */
+/* `==` is the equality the checker rewrites with, so it has to tell apart
+ * any two floats a program can: `0.0` and `-0.0` differ (`1.0 /. x`
+ * tells them apart). Comparing terms, matching float patterns and
+ * checking their coverage have to agree with it. In an expression
+ * `-0.0` is a negation, so a `-0.0` literal only reaches a goal through a
+ * `step`; in a pattern it is a literal. */
 
 /* `case x | 0.0 => 1 | _ => 2 end` at `x = -0.0`. */
 let zero_pattern_at_negative_zero = "case 0.0 *. -1.0 | 0.0 => 1 | _ => 2 end";
```

</details>

<details>
<summary><code>test/evaluator/Test_ProverKnownBugs.re</code> · Known prover bugs, pinned as they behave today.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ProverKnownBugs.re" summary="Known prover bugs, pinned as they behave today." baseBlob="a410b34efe506cb34056142affae27af1b0f3c36" -->

```diff
@@ -0,0 +1,63 @@
+open Language;
+open Test_ProofMap.Harness;
+
+/* Each case pins a bug as it behaves today, named by its id in the
+ * prover's bug list. When a fix changes the behaviour the case fails:
+ * move its program to the regression tests of the area it belongs to,
+ * asserting the right verdict, and mark the bug fixed. */
+
+let status_of = (name, src): string => {
+  let (pm, proof) = run_named(name, src);
+  switch (ProofMap.full_status_of_proof(pm, proof)) {
+  | Proven => "Proven"
+  | ProvenModulo(_) => "ProvenModulo"
+  | Refuted => "Refuted"
+  | Incomplete => "Incomplete"
+  };
+};
+
+let pinned = (id, what, ~theorem="bad", ~now, src) =>
+  Alcotest.test_case(id ++ ": " ++ what, `Quick, () =>
+    Alcotest.check(
+      Alcotest.string,
+      id ++ " still behaves as filed",
+      now,
+      status_of(theorem, src),
+    )
+  );
+
+let parse_exp = Test_Evaluator_Prelude.parse_exp;
+
+let statics_marks = (src): list(Mark.t) => {
+  let (_, statics, _) = src |> parse_exp |> eval_with_proof;
+  Id.Map.fold((_, info, acc) => Info.marks_of(info) @ acc, statics, []);
+};
+
+let tests = (
+  "ProverKnownBugs",
+  [
+    Alcotest.test_case(
+      "PROVER-STATICS-FOCUS-BINDERS: a focus body can't name a goal binder its selector doesn't",
+      `Quick,
+      () => {
+        /* The binder is a `forall` inside the goal, not a `fun`: under a
+           `fun` the parameter may be unevaluated, and `algebra` on it is
+           refused (`AlgebraUnevaluated`), whatever the statics say. */
+        let src = "theorem t = true && (forall x: Int -> x + 0 == x + (x - x)) proof from 0 do algebra x - x end end in t";
+        let (pm, proof) = run_named("t", src);
+        Alcotest.check(
+          Alcotest.bool,
+          "the checker binds `x` in the body",
+          true,
+          Option.is_none(find_marked_sub(pm, proof)),
+        );
+        Alcotest.check(
+          Alcotest.bool,
+          "PROVER-STATICS-FOCUS-BINDERS still behaves as filed",
+          true,
+          List.mem(statics_marks(src), Mark.Free("x"), ~equal=Poly.equal),
+        );
+      },
+    ),
+  ],
+);
```

</details>

## Miscellaneous <!-- collapsed -->

Plumbing of `statics` and `proof_map` arguments, switch arms for `TheoremEntry`, `DynamicError` and `CompareFun` moved in their switches, and test registrations.

<details>
<summary><code>src/haz3lcore/TyDi/ErrorPrint.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/TyDi/ErrorPrint.re" baseBlob="82341c3a3e7a2b7fd3b799c4048f05e01b08064b" -->

```diff
@@ -165,7 +168,6 @@ let exp_mark_to_string = (ctx: Ctx.t, ana: Typ.t, m: Mark.t): string => {
   | ExpectationMismatch(_)
   | NoMeet(_)
   | CompareFun(_) => common_from_core()
-  | DynamicError(_) => common_from_core()
   };
 };
 
```

</details>

<details>
<summary><code>src/web/app/inspector/CursorInspector.re</code></summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" baseBlob="24cd784b9bf1a9348a059e9dc07199396ba04cbf" -->

```diff
@@ -186,6 +191,7 @@ let core_mark_err_view =
     | BadLabel(label) => [text("Malformed Label: "), view_any(label)]
     | FreeConstructor(name) => [code(name), text("not found")]
 
+    | CompareFun(ty) => [text("values cannot be compared:"), view_type(ty)]
     | InvalidLabel(name, expected_labels) =>
       switch (expected_labels) {
       | [] => [
```

</details>

<details>
<summary><code>src/web/app/inspector/CursorInspector.re</code></summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" baseBlob="24cd784b9bf1a9348a059e9dc07199396ba04cbf" -->

```diff
@@ -234,7 +240,6 @@ let core_mark_err_view =
         text("Duplicate Label:"),
         label_view(name),
       ]
-    | CompareFun(ty) => [text("values cannot be compared:"), view_type(ty)]
     | ExpectationMismatch({ana, syn}) => expectation_view(~ana, ~syn)
     | NoMeet(PolyEq, tys)
     | NoMeet(_, tys) when ana.term == Unknown(SynSwitch) => [
```

</details>

<details>
<summary><code>src/web/app/sidebar/DebugSidebar.re</code></summary>

<!-- changetour:hunk file="src/web/app/sidebar/DebugSidebar.re" baseBlob="9bd9624983f92ab3d2b6fd6c6ebb512067cfb2ef" -->

```diff
@@ -249,6 +249,7 @@ let ctx_entry_node = (~globals, entry: Ctx.entry): Node.t =>
   | TVarEntry({name, kind: Abstract, _}) =>
     ctx_row(text("type " ++ name), None)
   | LivelitEntry(_) => ctx_row(text("livelit"), None)
+  | TheoremEntry({name, _}) => ctx_row(text("theorem " ++ name), None)
   };
 
 let ctx_view_rendered = (~globals, ctx: Ctx.t): Node.t =>
```

</details>

<details>
<summary><code>src/web/app/sidebar/DebugSidebar.re</code></summary>

<!-- changetour:hunk file="src/web/app/sidebar/DebugSidebar.re" baseBlob="9bd9624983f92ab3d2b6fd6c6ebb512067cfb2ef" -->

```diff
@@ -304,6 +305,7 @@ let ctx_entry_text = (entry: Ctx.entry): string =>
     "type " ++ name ++ " = " ++ typ_to_text(~settings=code_settings, ty)
   | TVarEntry({name, kind: Abstract, _}) => "type " ++ name
   | LivelitEntry(_) => "livelit"
+  | TheoremEntry({name, _}) => "theorem " ++ name
   };
 
 let ctx_to_text = (ctx: Ctx.t): string =>
```

</details>

<details>
<summary><code>test/Test_MatchExp.re</code></summary>

<!-- changetour:hunk file="test/Test_MatchExp.re" baseBlob="50d852ea9da62d116d9488ff5f366fd08ba385d3" -->

```diff
@@ -9,7 +9,7 @@ let parse_exp = (s: string) => {
 
 let match_check =
     (
-      ~info_map=Language.Statics.Map.empty,
+      ~statics=Language.ProofStatics.empty,
       ~alphas=[],
       ~ctx_in=[],
       exp_r,
```

</details>

<details>
<summary><code>test/Test_MatchExp.re</code></summary>

<!-- changetour:hunk file="test/Test_MatchExp.re" baseBlob="50d852ea9da62d116d9488ff5f366fd08ba385d3" -->

```diff
@@ -39,9 +39,9 @@ let match_check =
     exp_r ++ " against " ++ exp,
     expected,
     Language.MatchExp.match_exp(
-      ~info_map,
+      ~statics,
       ~alphas,
-      ~exp_env=Language.Environment.empty,
+      ~defs=Language.Environment.empty,
       ~exp_r_ctx=ctx_in,
       exp_r',
       exp',
```

</details>

<details>
<summary><code>test/evaluator/Test_Evaluator.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Evaluator.re" baseBlob="2ac2379ea8300af639b4ee73dcaeb3d009a7e109" -->

```diff
@@ -15,6 +15,7 @@ let tests =
     Test_Evaluator_Function.tests,
     Test_Evaluator_Fixpoint.tests,
     Test_Evaluator_List.tests,
+    Test_SymbolicListBuiltins.tests,
     Test_Evaluator_Atom.tests,
     Test_Evaluator_Let.tests,
     Test_Evaluator_Operators.tests,
```

</details>

<details>
<summary><code>test/evaluator/Test_Evaluator.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Evaluator.re" baseBlob="2ac2379ea8300af639b4ee73dcaeb3d009a7e109" -->

```diff
@@ -30,4 +31,13 @@ let tests =
     Test_Evaluator_Incremental.tests,
     Test_Evaluator_IncrCorpus.tests,
     Test_OffDomain.tests,
+    Test_ProofMap.tests,
+    Test_Definedness.tests,
+    Test_FunContracts.tests,
+    Test_Obligations.tests,
+    Test_Instantiation.tests,
+    Test_ClosureLibrary.tests,
+    Test_ListFoldLibrary.tests,
+    Test_Focus.tests,
+    Test_FullBeta.tests,
   ];
```

</details>

<details>
<summary><code>test/haz3ltest.re</code></summary>

<!-- changetour:hunk file="test/haz3ltest.re" baseBlob="dfb542ae417fb0ca68a70c1365cc0194639f8b72" -->

```diff
@@ -80,6 +80,8 @@ let (suite, exit_with_test_status) =
     @ Test_RoundtripFuzz.tests
     @ Test_LocalReformat.tests
     @ Test_MatchExp.tests
+    @ Test_MatchExp.pattern_tests
+    @ Test_ProofRuleMentions.tests
     @ Test_RefractorSerialization.tests
     @ [
       Test_TableCore.tests,
```

</details>

<details>
<summary><code>test/haz3ltest.re</code></summary>

<!-- changetour:hunk file="test/haz3ltest.re" baseBlob="dfb542ae417fb0ca68a70c1365cc0194639f8b72" -->

```diff
@@ -121,7 +123,12 @@ let (suite, exit_with_test_status) =
     @ [Test_TheoremExercisePersistence.tests]
     @ Test_ShortcutAction.tests
     @ Test_Color.tests
-    @ [Test_ExplainThis.tests],
+    @ [Test_ExplainThis.tests]
+    @ [Test_ProofContext.tests]
+    @ [Test_ContextInspector.tests]
+    @ [Test_DefinitionNames.tests]
+    @ [Test_ProverKnownBugs.tests]
+    @ [Test_TheoremNamespace.tests],
   );
 Junit.to_file(Junit.make([suite]), "junit_tests.xml");
 Bisect.Runtime.write_coverage_data();
```

</details>
