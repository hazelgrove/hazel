---
schemaVersion: 1
prNumber: 3003
prOwner: hazelgrove
prRepo: hazel
baseSha: e0f208c0f7d3d2f4fdc8b872163f138a3efb18f0
headSha: c98c8b51893db3d7cd40802b1241922fe40eb881
---

# Side conditions, citations and status

A theorem's proof can cite another theorem, so its standing depends on that theorem's. Theorems are now checked in program order, and each proof sees the verdicts of the ones before it: citing an unfinished theorem adds a condition, and citing a refuted one is an error. The header then reads proven, proven*, refuted, "incomplete · n open" or "not checked", and only proven theorems score.

## Verdicts, in program order

Each theorem's check ends in a verdict: proven, unfinished or refuted. Unfinished covers both an open proof and one proven modulo open conditions, since either way a proof that cites it rests on its statement. The verdicts live in `SemanticCtx`, keyed by the id of the name each theorem binds, so a lookup by name goes through `Ctx` to the entry's id. A hypothesis has no verdict.

<details open>
<summary><code>src/language/proof/SemanticCtx.re</code></summary>

<!-- changetour:hunk file="src/language/proof/SemanticCtx.re" baseBlob="c2038977e5b446c7b6d8def55dfe50668a489a81" -->

```diff
@@ -11,10 +11,22 @@ open Util;
      (`Definitions`).
  */
 
+/* What checking a theorem's proof found, for the proofs that cite it. */
+[@deriving (show({with_path: false}), sexp, yojson)]
+type verdict =
+  | Proven
+  /* Neither proven nor refuted, or proven only modulo open obligations:
+   * a proof citing it rests on its statement. */
+  | Unfinished
+  | Refuted;
+
 [@deriving (show({with_path: false}), sexp, yojson)]
 type t = {
   ctx: Ctx.t,
   env: Environment.t(Exp.t),
+  /* The verdicts of the theorems checked before this proof, by the id of
+     the name each binds. A hypothesis has none. */
+  verdicts: list((Id.t, verdict)),
   /* Theorems in `ctx` that are about a variable since rebound by the
    * program, which `ctx` has no binder for, each with the rebound
    * variables it mentions. */
```

</details>

<details open>
<summary><code>src/language/proof/SemanticCtx.re</code></summary>

<!-- changetour:hunk file="src/language/proof/SemanticCtx.re" baseBlob="c2038977e5b446c7b6d8def55dfe50668a489a81" -->

```diff
@@ -31,6 +43,7 @@ type t = {
 let of_ctx_and_env = (~captured=[], ctx: Ctx.t, env: Environment.t(Exp.t)): t => {
   ctx,
   env,
+  verdicts: [],
   captured,
   unevaluated: [],
 };
```

</details>

<details open>
<summary><code>src/language/proof/SemanticCtx.re</code> · Lookups by id and by cited name.</summary>

<!-- changetour:hunk file="src/language/proof/SemanticCtx.re" summary="Lookups by id and by cited name." baseBlob="c2038977e5b446c7b6d8def55dfe50668a489a81" -->

```diff
@@ -57,11 +70,26 @@ let with_typing = (typing: Ctx.t, t: t): t => {
   },
 };
 
+let with_verdicts = (verdicts: list((Id.t, verdict)), t: t): t => {
+  ...t,
+  verdicts,
+};
+
 let map_ctx = (f: Ctx.t => Ctx.t, t: t): t => {
   ...t,
   ctx: f(t.ctx),
 };
 
+/* The verdict of the theorem with this id, None for a hypothesis. */
+let verdict = (t: t, id: Id.t): option(verdict) =>
+  List.Assoc.find(t.verdicts, id, ~equal=Id.equal);
+
+/* The verdict of the theorem `name` cites, None for a hypothesis or an
+   axiom. */
+let cited_verdict = (t: t, name: Var.t): option(verdict) =>
+  Ctx.lookup_theorem(t.ctx, name)
+  |> Option.bind(_, ~f=(e: Ctx.theorem_entry) => verdict(t, e.id));
+
 /* `ctx` with the variables `dhpat` binds, at their types when `dhpat`
    has type `ty`. `None` when `dhpat` can't have that type. */
 let bind_pattern = (dhpat: DHPat.t, ty: Typ.t, ctx: Ctx.t): option(Ctx.t) => {
```

</details>

`check_theorems` used to fold the theorems independently. It now threads the verdicts through the fold, so each theorem is checked in the scope of every verdict reached before it. `TheoremNamespace.scope` takes those verdicts and puts them in the context.

<details open>
<summary><code>src/language/dynamics/Evaluator.re</code> · The fold carries the verdicts so far and adds each theorem's own.</summary>

<!-- changetour:hunk file="src/language/dynamics/Evaluator.re" highlights="new:197-219" summary="The fold carries the verdicts so far and adds each theorem's own." baseBlob="b637cbde1b8c8c4dd7aeceb7d8ad297238d60ada" -->

```diff
@@ -188,27 +188,41 @@ module Proofs = {
     check_proof(~statics, ~ctx, ~goal, proof);
   };
 
-  /* The proofs of the theorems evaluation reached. */
+  /* The proofs of the theorems evaluation reached, checked in the order it
+   * reached them, each knowing the verdicts of the theorems before it, so
+   * a proof that cites one can tell whether it rests on a refuted or
+   * unfinished statement. */
   let check_theorems =
-      (~statics: ProofStatics.t, ~elaborated: Exp.t, theorems): ProofMap.t =>
-    List.fold_left(
-      ~f=
-        (proof_map, (id, _, env, _)) =>
-          switch (Exp.find_by_id(id, elaborated)) {
-          | Some({term: Theorem(_, statement, proof, _), _}) =>
-            let namespace =
-              statics.namespace(id)
-              |> Option.value(~default=ProofStatics.empty_namespace);
-            let scope = TheoremNamespace.scope(~env, namespace);
-            ProofMap.union(
-              proof_map,
-              check_theorem(~statics, ~scope, ~statement, proof),
-            );
-          | _ => proof_map
-          },
-      ~init=ProofMap.empty,
-      List.rev(theorems),
-    );
+      (~statics: ProofStatics.t, ~elaborated: Exp.t, theorems): ProofMap.t => {
+    let check = ((proof_map, verdicts), (id, _, env, _)) =>
+      switch (Exp.find_by_id(id, elaborated)) {
+      | Some({term: Theorem(p, statement, proof, _), _}) =>
+        let namespace =
+          statics.namespace(id)
+          |> Option.value(~default=ProofStatics.empty_namespace);
+        let scope = TheoremNamespace.scope(~env, ~verdicts, namespace);
+        let checked = check_theorem(~statics, ~scope, ~statement, proof);
+        let verdict: SemanticCtx.verdict =
+          switch (ProofMap.full_status_of_proof(checked, proof)) {
+          | Proven => Proven
+          | Refuted => Refuted
+          | ProvenModulo(_)
+          | Incomplete => Unfinished
+          };
+        (
+          ProofMap.union(proof_map, checked),
+          [(Pat.rep_id(p), verdict), ...verdicts],
+        );
+      | _ => (proof_map, verdicts)
+      };
+    let (proof_map, _) =
+      List.fold_left(
+        ~f=check,
+        ~init=(ProofMap.empty, []),
+        List.rev(theorems),
+      );
+    proof_map;
+  };
 };
 
 let rec evaluate =
```

</details>

<details open>
<summary><code>src/language/proof/TheoremNamespace.re</code></summary>

<!-- changetour:hunk file="src/language/proof/TheoremNamespace.re" baseBlob="c44a32174c9632db46d87cd10aaa5e3352a84659" -->

```diff
@@ -1,8 +1,12 @@
 /* The scope a theorem's proof is checked in, at the env `env` where
- * evaluation reached the theorem: the theorems in its namespace and the
- * builtin axioms. */
+ * evaluation reached the theorem: the theorems in its namespace, the builtin
+ * axioms, and the verdicts of the theorems checked before it. */
 let scope =
-    (~env: Environment.t(Exp.t), namespace: ProofStatics.namespace)
+    (
+      ~env: Environment.t(Exp.t),
+      ~verdicts: list((Id.t, SemanticCtx.verdict)),
+      namespace: ProofStatics.namespace,
+    )
     : SemanticCtx.t =>
   SemanticCtx.of_ctx_and_env(
     ~captured=namespace.captured,
```

</details>

<details open>
<summary><code>src/language/proof/TheoremNamespace.re</code></summary>

<!-- changetour:hunk file="src/language/proof/TheoremNamespace.re" baseBlob="c44a32174c9632db46d87cd10aaa5e3352a84659" -->

```diff
@@ -16,4 +20,5 @@ let scope =
           ),
     },
     env,
-  );
+  )
+  |> SemanticCtx.with_verdicts(verdicts);
```

</details>

## Citing follows the cited verdict

Citing an unfinished theorem is allowed, but the step now rests on its statement, and that is recorded as a new obligation kind, `Citation`. Citing a refuted theorem would prove anything, so the `rewrite` step fails with `CitesRefuted`. Discharge by lookup also stops using a theorem that isn't proven: it can still be reverted, but it closes nothing.

<details open>
<summary><code>src/language/proof/Obligation.re</code></summary>

<!-- changetour:hunk file="src/language/proof/Obligation.re" baseBlob="e9f23fcb4dfbdb0fbe83ca2a3eff185774dc8b08" -->

```diff
@@ -28,7 +28,10 @@ type kind =
   | Definedness
   /* A cited rule's assumption, `A` of `A ==> …`, as the match
    * instantiated it; or a premise of `have`'s cut rule. */
-  | Premise;
+  | Premise
+  /* A cited theorem whose proof isn't finished: the step rests on its
+   * statement. */
+  | Citation;
 
 [@deriving (show({with_path: false}), sexp, yojson)]
 type t = {
```

</details>

<details open>
<summary><code>src/language/proof/ProofMark.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofMark.re" baseBlob="5f7e50feacf642cf7fcca3df48be62ad14af4c15" -->

```diff
@@ -28,6 +28,9 @@ type t =
       theorem: string,
       rebound: list(string),
     })
+  /* Axiom: the named theorem's proof reaches `false`, so citing it would
+   * prove anything. */
+  | CitesRefuted(string)
   /* Axiom: the rule exists but doesn't unify with the target in the
    * chosen direction. */
   | RuleDoesNotApply({
```

</details>

<details open>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="d48b1e34ac6c658bd1f762f2b9bb9fc945a6f911" -->

```diff
@@ -589,6 +593,12 @@ module Axiom = {
       ProofSyntax.exp_to_name(equality)
       |> Result.of_option(~error=ProofMark.MalformedEqualityName);
     let* _ = cited_name(~ctx, equality);
+    let* () =
+      switch (SemanticCtx.cited_verdict(ctx, equality)) {
+      | Some(Refuted) => Error(ProofMark.CitesRefuted(equality))
+      | Some(Proven | Unfinished)
+      | None => Ok()
+      };
     /* A non-variable `with <var>` slot is reported like an unknown binder
      * name. */
     let* instantiation =
```

</details>

<details open>
<summary><code>src/language/proof/ProofCheck.re</code> · Citing an unfinished theorem adds its statement as a Citation obligation.</summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" summary="Citing an unfinished theorem adds its statement as a Citation obligation." baseBlob="d48b1e34ac6c658bd1f762f2b9bb9fc945a6f911" -->

```diff
@@ -632,7 +642,22 @@ module Axiom = {
             ~f=Discharge.obligation(~step, ~ctx, ~origin, ~kind=Definedness),
             domain_conditions,
           );
-      Ok((rewritten(out), obligations));
+      let citation =
+        switch (Ctx.lookup_theorem(SemanticCtx.get_ctx(ctx), equality)) {
+        | Some({id, prop: Some(statement), _})
+            when Poly.equal(SemanticCtx.verdict(ctx, id), Some(Unfinished)) => [
+            Discharge.obligation(
+              ~step,
+              ~ctx,
+              ~origin,
+              ~kind=Citation,
+              statement,
+            ),
+          ]
+        | Some(_)
+        | None => []
+        };
+      Ok((rewritten(out), obligations @ citation));
     };
   };
 };
```

</details>

<details open>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="d48b1e34ac6c658bd1f762f2b9bb9fc945a6f911" -->

```diff
@@ -113,16 +113,20 @@ module Discharge = {
   /* The fact among `among` (by default the facts in scope,
    * `SemanticCtx.facts`) equal to `goal`, up to `strip_eq_true`: as
    * written, or else once the definitions they name are unfolded where
-   * they differ. */
+   * they differ. With `proven`, a theorem not proven is passed over: it
+   * can be reverted, but discharges nothing. */
   let lookup =
-      (~among=?, ctx: SemanticCtx.t, goal: Exp.t)
+      (~proven=false, ~among=?, ctx: SemanticCtx.t, goal: Exp.t)
       : option((Var.t, Id.t, Exp.t)) => {
     let among =
       Option.value_or_thunk(among, ~default=() => SemanticCtx.facts(ctx));
     let goal_nf = strip_eq_true(goal);
     let find = same =>
-      List.find(among, ~f=((_name, _id, fact)) =>
-        same(fact, goal) || same(strip_eq_true(fact), goal_nf)
+      List.find(among, ~f=((_name, id, fact)) =>
+        switch (proven, SemanticCtx.verdict(ctx, id)) {
+        | (true, Some(Unfinished | Refuted)) => false
+        | _ => same(fact, goal) || same(strip_eq_true(fact), goal_nf)
+        }
       );
     switch (find(Exp.fast_equal)) {
     | Some(_) as found => found
```

</details>

<details open>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="d48b1e34ac6c658bd1f762f2b9bb9fc945a6f911" -->

```diff
@@ -206,7 +210,7 @@ module Discharge = {
           },
         Lazy.force(substituted),
       );
-    switch (lookup(ctx, goal)) {
+    switch (lookup(~proven=true, ctx, goal)) {
     | Some((_, fact_id, _)) => Obligation.Remote(fact_id)
     | None when is_closed() && !has_fixpoint() =>
       is_true(Some(evaluate(~step, ~env=SemanticCtx.get_env(ctx), goal)))
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/ProofMarkView.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/ProofMarkView.re" baseBlob="0fc709df4784319059fbc9e482c58bebbb5df524" -->

```diff
@@ -91,6 +91,9 @@ let message =
         },
       ),
     ];
+  | CitesRefuted(name) => [
+      text("`" ++ name ++ "` is refuted, so it can't be cited."),
+    ]
   | RuleDoesNotApply({equality, direction}) => [
       text(
         "Equality \""
```

</details>

The step search mirrors the checker: it stops offering a refuted theorem as a rule or a name. A goal kept from an earlier pass is reused only if the verdicts of its theorems are unchanged, since a verdict change changes what a citation does. On the stepper, a citation gets its own circle, marked so the header's "find the first open condition" can skip it.

<details open>
<summary><code>src/web/app/editors/stepper/StepperPicker.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperPicker.re" baseBlob="cbf382d87722e720e122a59b62902759ed46cdce" -->

```diff
@@ -523,8 +523,13 @@ module Goal = {
     };
   };
 
+  /* Whether `name` cites a refuted theorem in the goal's scope, which
+   * the checker refuses. */
+  let cites_refuted = (goal: t, name: string): bool =>
+    SemanticCtx.cited_verdict(goal.ctx, name) == Some(Refuted);
+
   /* Whether `goal`'s offers hold for `written` in `ctx` and `program`:
-   * the same goal, with the same facts and binders in scope; the
+   * the same goal, with the same facts, verdicts and binders in scope; the
    * same text defining each name it or a fact uses, as a step can unfold
    * any of them, and the names those use; and the same types for its
    * parts. The checker reads those by id, and a goal kept from an earlier
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperPicker.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperPicker.re" baseBlob="cbf382d87722e720e122a59b62902759ed46cdce" -->

```diff
@@ -559,6 +564,8 @@ module Goal = {
       | (TheoremEntry(a), TheoremEntry(b)) =>
         String.equal(a.name, b.name)
         && Option.equal(Exp.fast_equal, a.prop, b.prop)
+        && SemanticCtx.verdict(goal.ctx, a.id)
+        == SemanticCtx.verdict(ctx, b.id)
         && List.equal(
              String.equal,
              SemanticCtx.rebound(goal.ctx, a.id),
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" baseBlob="e8f8912e9e936b44715583b48ed4a7c7681f50e7" -->

```diff
@@ -231,6 +231,7 @@ let rule_uses =
   |> List.filter(~f=(entry: ProofCtx.entry) =>
        !entry.is_captured
        && !entry.is_shadowed
+       && !Picker.Goal.cites_refuted(goal, entry.name)
        && !String.equal(entry.name, "refl")
        && Option.value_map(only, ~default=true, ~f=String.equal(entry.name))
      )
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" baseBlob="e8f8912e9e936b44715583b48ed4a7c7681f50e7" -->

```diff
@@ -576,7 +577,9 @@ let names =
   let named = (kind, entries) =>
     entries
     |> List.filter(~f=(entry: ProofCtx.entry) =>
-         !entry.is_captured && !entry.is_shadowed
+         !entry.is_captured
+         && !entry.is_shadowed
+         && !Picker.Goal.cites_refuted(goal, entry.name)
        )
     |> List.map(~f=(entry: ProofCtx.entry) => (entry.name, kind));
   named(`Scope, scope) @ named(`Axiom, axioms);
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code> · Citation conditions get their own icon and a `citation` class.</summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" summary="Citation conditions get their own icon and a `citation` class." baseBlob="3adc12aa1246667520959d51ab62d0ca5dc8ede3" -->

```diff
@@ -1302,21 +1302,27 @@ module View = {
 
   /* A side condition: a circle on a line, which opens into a section
    * holding a read-only stepper from its goal to `true`. A closed one
-   * shows how the checker closed it. A step's circles sit on its line. */
+   * shows how the checker closed it; a pending one's `?` row holds the
+   * exits that discharge it. A step's circles sit on its line. */
   module Condition = {
     /* The circle's icon and the section's label. */
     let kind = (kind: Obligation.kind): (string, string) =>
       switch (kind) {
       | Definedness => ("÷", "definedness")
       | Premise => ("⇒", "premise")
+      | Citation => ("↗", "unfinished theorem")
       };
 
     let dot = (~toggle: Ui_effect.t(unit), ob: Obligation.t) => {
       let (icon, label) = kind(ob.kind);
       let unproven = Obligation.is_pending(ob);
       Node.div(
         ~attrs=[
-          Attr.classes(["condition-dot"] @ (unproven ? ["unproven"] : [])),
+          Attr.classes(
+            ["condition-dot"]
+            @ (unproven ? ["unproven"] : [])
+            @ (ob.kind == Citation ? ["citation"] : []),
+          ),
           Attr.title(
             "Side condition, "
             ++ label
```

</details>

## What the header says

`Status` separates the two reasons a proof can be proven modulo conditions. If every open condition is a citation, the proof is proven relative to theorems the user chose to assume, so it reads proven* and names them. Any other open condition is a gap, and the header counts the gaps. Clicking the count scrolls to the first open circle that isn't a citation. Scores count only proven theorems, because an unfinished lemma could state the theorem itself.

<details open>
<summary><code>src/web/app/editors/stepper/Obligations.re</code> · Status splits citations from gaps: proven*, refuted, and incomplete with a count.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/Obligations.re" highlights="new:19-41" summary="Status splits citations from gaps: proven*, refuted, and incomplete with a count." baseBlob="38ee190a2f2efc8aa70da12e6cd57895eecdf9ef" -->

```diff
@@ -4,29 +4,57 @@ open Language;
  * show them: the status they give the theorem. */
 
 module Status = {
-  /* What a theorem's header says. */
+  /* What a theorem's header says. A proof that cites unfinished theorems
+   * is proven relative to them, a deliberate assumption rather than a
+   * gap. Any other open condition is a gap: the proof isn't proven, and
+   * the header counts them, quietly, to help the user find them. */
   type t =
     | Proven
-    | Incomplete;
-
-  let of_proof = (pm: ProofMap.t, proof: Proof.t): t =>
-    switch (ProofMap.full_status_of_proof(pm, proof)) {
-    | Proven => Proven
+    /* The names of the unfinished theorems it cites. */
+    | Relying(list(string))
     | Refuted
-    | ProvenModulo(_)
-    | Incomplete => Incomplete
+    /* The open conditions, citations aside. */
+    | Incomplete(int);
+
+  let of_proof = (pm: ProofMap.t, proof: Proof.t): t => {
+    let (citations, gaps) =
+      ProofMap.pending_obligations(pm, proof)
+      |> List.partition_tf(~f=(ob: Obligation.t) =>
+           Poly.equal(ob.kind, Citation)
+         );
+    /* A citation's origin is the `rewrite` step naming the theorem. */
+    let rec find = (id, p: Proof.t) =>
+      Id.equal(Proof.rep_id(p), id)
+        ? Some(p) : List.find_map(~f=find(id), Proof.children(p));
+    let cited = (ob: Obligation.t) =>
+      switch (Option.map(~f=(p: Proof.t) => p.term, find(ob.origin, proof))) {
+      | Some(AxiomStep({equality, _})) => ProofSyntax.exp_to_name(equality)
+      | _ => None
+      };
+    switch (ProofMap.full_status_of_proof(pm, proof), gaps) {
+    | (Proven, _) => Proven
+    | (Refuted, _) => Refuted
+    | (ProvenModulo(_), []) =>
+      Relying(List.filter_map(~f=cited, citations) |> Util.ListUtil.dedup)
+    | (ProvenModulo(_) | Incomplete, _) => Incomplete(List.length(gaps))
     };
+  };
 
   let label = (status: t): string =>
     switch (status) {
     | Proven => "proven"
-    | Incomplete => "incomplete"
+    | Relying(_) => "proven*"
+    | Refuted => "refuted"
+    | Incomplete(0) => "incomplete"
+    | Incomplete(n) => "incomplete · " ++ string_of_int(n) ++ " open"
     };
 
   /* Class suffixes are kept in sync with theorems.css. */
   let class_ = (status: t): string =>
     switch (status) {
     | Proven => "true"
-    | Incomplete => "unknown"
+    | Relying(_) => "relying"
+    | Refuted => "false"
+    | Incomplete(_) => "unknown"
     };
 };
```

</details>

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code> · The header's tooltips, and the click that finds the first gap.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" highlights="new:445-466" summary="The header's tooltips, and the click that finds the first gap." baseBlob="6ad417859b967d234295fe9fd5ee59504169699c" -->

```diff
@@ -366,15 +403,69 @@ module View = {
           [
             Node.strong([Node.text("Proof of theorem ")]),
             Node.text(name),
-            Node.div(
-              ~attrs=[
-                Attr.classes([
-                  "theorem-status",
-                  Obligations.Status.class_(status),
-                ]),
-              ],
-              [Node.text(Obligations.Status.label(status))],
-            ),
+            switch (stale) {
+            | Some(_) =>
+              Node.div(
+                ~attrs=[
+                  Attr.classes(["theorem-status", "stale"]),
+                  Attr.title(
+                    "The program doesn't run as far as this theorem, or its proof can't be found. This is how it was last checked.",
+                  ),
+                ],
+                [Node.text("not checked")],
+              )
+            | None =>
+              let to_first_gap = _ =>
+                Ui_effect.of_sync_fun(
+                  () =>
+                    Js_of_ocaml.(
+                      Dom_html.document##querySelector(
+                        Js.string(
+                          "#"
+                          ++ dom_id
+                          ++ " .condition-dot.unproven:not(.citation)",
+                        ),
+                      )
+                    )
+                    |> Js_of_ocaml.Js.Opt.to_option
+                    |> Option.iter(
+                         ~f=JsUtil.scroll_vertically_into_view_ancestors,
+                       ),
+                  (),
+                );
+              Node.div(
+                ~attrs=
+                  [
+                    Attr.classes([
+                      "theorem-status",
+                      Obligations.Status.class_(status),
+                    ]),
+                  ]
+                  @ (
+                    switch (status) {
+                    | Relying(names) => [
+                        Attr.title(
+                          "Proven, assuming "
+                          ++ String.concat(~sep=", ", names)
+                          ++ ": cited here, but not proven yet.",
+                        ),
+                      ]
+                    | Incomplete(n) when n > 0 => [
+                        Attr.title(
+                          "Not proven: "
+                          ++ (n == 1 ? "a condition is" : "conditions are")
+                          ++ " still open. Click to find the first; its circle opens it.",
+                        ),
+                        Attr.on_click(to_first_gap),
+                      ]
+                    | Proven
+                    | Refuted
+                    | Incomplete(_) => []
+                    }
+                  ),
+                [Node.text(Obligations.Status.label(status))],
+              );
+            },
           ],
         );
       let stepper =
```

</details>

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" baseBlob="6ad417859b967d234295fe9fd5ee59504169699c" -->

```diff
@@ -59,8 +64,10 @@ module Model = {
     );
 
   let get_score = (model: t): option((float, float)) => {
-    let thms = theorems(model);
-    /* Only a proof with nothing unproven scores. */
+    let thms =
+      List.filter(~f=((_, thm)) => thm.stale == None, theorems(model));
+    /* Only a proof with nothing unproven scores. One relying on an
+     * unfinished lemma doesn't: the lemma could state the theorem itself. */
     let proven =
       List.filter(
         ~f=
```

</details>

<details open>
<summary><code>src/web/www/style/theorems.css</code> · Colours for refuted, proven*, the clickable count and stale theorems.</summary>

<!-- changetour:hunk file="src/web/www/style/theorems.css" summary="Colours for refuted, proven*, the clickable count and stale theorems." baseBlob="42e7746caad64190b15780d91f1076f043b020bb" -->

```diff
@@ -36,6 +36,37 @@
   animation: jello 1s ease 0s 1 normal none;
 }
 
+.theorem-status.false {
+  background-color: var(--test-fail-active);
+}
+
 .theorem-status.unknown {
   color: var(--light-page-color);
-}
\ No newline at end of file
+}
+
+/* Proven, relying on unfinished theorems it cites: proven's colours,
+ * without the `jello`, as the star says it isn't the whole story. */
+.theorem-status.relying {
+  background-color: var(--test-pass);
+  color: var(--test-percent-text);
+  cursor: help;
+}
+
+/* Incomplete with conditions open: their quiet count finds the first
+ * when clicked. */
+.theorem-status.unknown[title] {
+  cursor: pointer;
+}
+
+/* A theorem the program no longer reaches, drawn as it was last checked
+ * until it is back. */
+.theorem.stale > :not(.theorem-header) {
+  opacity: 0.5;
+  pointer-events: none;
+}
+
+.theorem-status.stale {
+  background-color: transparent;
+  border: 1px dashed var(--cell-result-text);
+  color: var(--cell-result-text);
+}
```

</details>

## A theorem the program no longer reaches

A typo above a theorem stops evaluation before it, and its stepper used to vanish with whatever the user had typed into it. Now the theorem stays while it is still in the program, marked stale. It is drawn with the proof map it was last checked with, read-only and faded, and reads "not checked". When the program reaches it again, it picks up its old state. Stale theorems don't score.

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" baseBlob="6ad417859b967d234295fe9fd5ee59504169699c" -->

```diff
@@ -30,6 +30,11 @@ module Model = {
     /* The program its proof was checked in. */
     program: StepperPicker.Program.t,
     stepper: StepperView.Model.t,
+    /* While the program no longer reaches the theorem, or its proof can't
+     * be found, the stepper is drawn as it last was, with the proof map
+     * it was checked with, and keeps its state for when the theorem is
+     * back. */
+    stale: option(ProofMap.t),
   };
 
   [@deriving (show({with_path: false}), sexp, yojson)]
```

</details>

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" baseBlob="6ad417859b967d234295fe9fd5ee59504169699c" -->

```diff
@@ -245,6 +252,10 @@ module Update = {
           | Some(info) => Some(info)
           | None => Statics.Map.lookup_exp(id, checked_statics.info_map)
           };
+        let stale = (thm: Model.theorem) => {
+          ...thm,
+          stale: Some(Option.value(~default=model.proof_map, thm.stale)),
+        };
         /* Each theorem keeps its stepper's state from the last pass. */
         let theorem = ((id, name, _, _)) =>
           switch (
```

</details>

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code> · A theorem not reached this pass is kept, stale, while it is still in the program.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" highlights="new:306-322" summary="A theorem not reached this pass is kept, stale, while it is still in the program." baseBlob="6ad417859b967d234295fe9fd5ee59504169699c" -->

```diff
@@ -274,19 +285,41 @@ module Update = {
                 proof,
                 program,
                 stepper,
+                stale: None,
               },
             );
-          | (_, _) => (
+          | (_, Some(thm)) => (id, stale(thm))
+          | (_, None) => (
               id,
               Model.{
                 name,
                 proof: Proof.fresh(EmptyHole),
                 program: program(id),
                 stepper: StepperView.Model.init,
+                stale: None,
               },
             )
           };
-        let theorems = List.rev_map(~f=theorem, dynamics.theorems);
+        let reached = List.rev_map(~f=theorem, dynamics.theorems);
+        /* A theorem the evaluation didn't reach, after a typo above it,
+         * stays while it is still in the program. */
+        let unreached =
+          List.filter_map(
+            ~f=
+              id =>
+                switch (
+                  List.Assoc.mem(reached, id, ~equal=Id.equal),
+                  Id.Map.find_opt(id, model.thm_map),
+                  Statics.Map.lookup_exp(id, info_map),
+                ) {
+                | (false, Some(thm), Some(_)) => Some((id, stale(thm)))
+                | (true, _, _)
+                | (false, None, _)
+                | (false, _, None) => None
+                },
+            model.thms,
+          );
+        let theorems = reached @ unreached;
         prune({
           thms: List.map(~f=fst, theorems),
           thm_map: Id.Map.of_list(theorems),
```

</details>

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" baseBlob="6ad417859b967d234295fe9fd5ee59504169699c" -->

```diff
@@ -356,8 +389,12 @@ module View = {
       ...globals,
       settings: stepper_settings(globals.settings),
     };
-    let theorem = ((id, {name, proof, program: _, stepper}: Model.theorem)) => {
-      let proof_map = model.proof_map;
+    let theorem =
+        ((id, {name, proof, program: _, stepper, stale}: Model.theorem)) => {
+      let proof_map = Option.value(~default=model.proof_map, stale);
+      /* A stale stepper is for reading: its proof may not be where it was
+       * in the program. */
+      let edit_syntax = stale == None ? edit_syntax : (_ => Ui_effect.Ignore);
       let status = Obligations.Status.of_proof(proof_map, proof);
       let dom_id = "theorem-" ++ Id.to_string(id);
       let header =
```

</details>

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" baseBlob="6ad417859b967d234295fe9fd5ee59504169699c" -->

```diff
@@ -400,7 +491,10 @@ module View = {
           stepper,
         );
       Node.div(
-        ~attrs=[Attr.id(dom_id), Attr.classes(["theorem"])],
+        ~attrs=[
+          Attr.id(dom_id),
+          Attr.classes(["theorem"] @ (stale == None ? [] : ["stale"])),
+        ],
         [header] @ stepper,
       );
     };
```

</details>

## Tests

Many tests leave lemmas as `proof ?` and cite them as axioms. Those citations are now obligations, so the harness gains `without_citations` and sets them aside in its counts and in `check_proven_given_lemmas`. New tests cover the header's words, the score, a citation following the cited verdict, and a theorem surviving a typo above it.

<details open>
<summary><code>test/evaluator/Test_ProofMap.re</code> · Harness helpers that set citation obligations aside.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" summary="Harness helpers that set citation obligations aside." baseBlob="cae2e582613df2d139f2eed01c25daa5eef60274" -->

```diff
@@ -308,11 +308,24 @@ module Harness = {
   let check_proven = (msg, pm, proof) =>
     check_status(msg, ProofMap.Proven, pm, proof);
 
-  /* Tests leave lemmas unfinished (`proof ?`) to use them as axioms. */
-  let check_proven_given_lemmas = check_proven;
+  /* Tests leave lemmas unfinished (`proof ?`) to use them as axioms, and
+   * citing one rests on it: an obligation of its own. These helpers set
+   * those citations aside. */
+  let without_citations = (obs: list(Obligation.t)) =>
+    List.filter(~f=(ob: Obligation.t) => ob.kind != Citation, obs);
+
+  /* Proven, or proven given the unfinished lemmas it cites. */
+  let check_proven_given_lemmas = (msg, pm, proof) =>
+    switch (ProofMap.full_status_of_proof(pm, proof)) {
+    | ProvenModulo(obs) when without_citations(obs) == [] => ()
+    | _ => check_proven(msg, pm, proof)
+    };
 
   let check_obligation_count = (msg, expected: int, pm, proof) => {
-    let count = List.length(ProofMap.obligations_of_proof(pm, proof));
+    let count =
+      List.length(
+        without_citations(ProofMap.obligations_of_proof(pm, proof)),
+      );
     if (count != expected) {
       Alcotest.fail(
         msg
```

</details>

<details>
<summary><code>test/evaluator/Test_ProofMap.re</code> · Unfinished, refuted and proven lemmas, cited.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" summary="Unfinished, refuted and proven lemmas, cited." baseBlob="cae2e582613df2d139f2eed01c25daa5eef60274" -->

```diff
@@ -1442,6 +1455,48 @@ let test_have_premise_needs_closed_cases = () => {
   );
 };
 
+/* Citing a theorem whose proof isn't finished rests on its statement, an
+ * obligation; citing a refuted one is an error on the step. */
+let test_citation_follows_the_cited_verdict = () => {
+  let cite = lemma =>
+    run_named(
+      "t",
+      "theorem lemma = 1 == 2 proof "
+      ++ lemma
+      ++ " in theorem t = 1 == 2 proof from 1 do rewrite lemma end end; step in t",
+    );
+  let (pm, proof) = cite("?");
+  switch (ProofMap.full_status_of_proof(pm, proof)) {
+  | ProvenModulo([{kind: Citation, _}]) => ()
+  | status =>
+    Alcotest.fail(
+      "unfinished: expected ProvenModulo on the citation, got "
+      ++ ProofMap.show_full_status(status),
+    )
+  };
+  let (pm, proof) = cite("step");
+  check_status("refuted", ProofMap.Incomplete, pm, proof);
+  Alcotest.check(
+    Alcotest.bool,
+    "the citing step is marked",
+    true,
+    List.mem(
+      List.concat_map(
+        ~f=((_, entry: ProofMap.entry)) => entry.marks,
+        Id.Map.bindings(pm),
+      ),
+      ProofMark.CitesRefuted("lemma"),
+      ~equal=Poly.equal,
+    ),
+  );
+  let (pm, proof) =
+    run_named(
+      "t",
+      {|theorem lemma = 1 + 1 == 2 proof step in theorem t = 1 + 1 == 2 proof from 1 + 1 do rewrite lemma end end; step in t|},
+    );
+  check_status("proven", ProofMap.Proven, pm, proof);
+};
+
 /* A `forall` step names the goal's binder: a different name renames it,
  * unless the goal already uses that name. */
 let test_forall_renames_the_binder = () => {
```

</details>

<details open>
<summary><code>test/evaluator/Test_ProofMap.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" baseBlob="cae2e582613df2d139f2eed01c25daa5eef60274" -->

```diff
@@ -1572,6 +1627,11 @@ let tests = (
       `Quick,
       test_have_premise_needs_closed_cases,
     ),
+    test_case(
+      "a citation follows the cited theorem's verdict",
+      `Quick,
+      test_citation_follows_the_cited_verdict,
+    ),
     test_case(
       "each step records the scope it was checked in",
       `Quick,
```

</details>

<details>
<summary><code>test/evaluator/Test_Obligations.re</code> · proven* names the lemma it assumes; the open count.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Obligations.re" summary="proven* names the lemma it assumes; the open count." baseBlob="9f18206dcd0f5a8b265e53ccd9219fb719ffdc40" -->

```diff
@@ -66,9 +66,26 @@ let test_status = () => {
       {|theorem t = 1 == 1 proof from 1 == 1 do rewrite refl end end in t|},
     ),
   );
+  str_check(
+    "relying",
+    "proven*",
+    status(
+      {|theorem lemma = forall n: Int -> n + 0 == n proof ? in theorem t = 2 + 0 == 2 proof from 2 + 0 do rewrite lemma end end; rewrite refl end in t|},
+    ),
+  );
+  let (pm, proof) =
+    Test_ProofMap.Harness.run_named(
+      "t",
+      {|theorem lemma = forall n: Int -> n + 0 == n proof ? in theorem t = 2 + 0 == 2 proof from 2 + 0 do rewrite lemma end end; rewrite refl end in t|},
+    );
+  bool_check(
+    "relying names what it assumes",
+    true,
+    Status.of_proof(pm, proof) == Status.Relying(["lemma"]),
+  );
   str_check(
     "an open condition",
-    "incomplete",
+    "incomplete · 1 open",
     status(
       {|theorem t = forall z: Int -> 8 / z == 8 / z proof rewrite refl end in t|},
     ),
```

</details>

<details open>
<summary><code>test/evaluator/Test_Obligations.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Obligations.re" baseBlob="9f18206dcd0f5a8b265e53ccd9219fb719ffdc40" -->

```diff
@@ -78,6 +95,13 @@ let test_status = () => {
     "incomplete",
     status({|theorem t = 1 + 1 == 2 proof ? in t|}),
   );
+  str_check(
+    "refuted",
+    "refuted",
+    status(
+      {|theorem t = 1 + 1 == 3 proof from 1 + 1 do step end; step in t|},
+    ),
+  );
   let score = src =>
     Web.Theorems.Model.get_score(
       Test_StepperView.Fixture.mk(src).cell.theorems,
```

</details>

<details open>
<summary><code>test/evaluator/Test_Obligations.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Obligations.re" baseBlob="9f18206dcd0f5a8b265e53ccd9219fb719ffdc40" -->

```diff
@@ -89,6 +113,15 @@ let test_status = () => {
     Some((0., 1.)),
     score(repro),
   );
+  /* Both theorems count; neither is proven outright. */
+  Alcotest.check(
+    score_t,
+    "relying on an unfinished lemma scores 0",
+    Some((0., 2.)),
+    score(
+      {|theorem lemma = forall n: Int -> n + 0 == n proof ? in theorem t = 2 + 0 == 2 proof from 2 + 0 do rewrite lemma end end; rewrite refl end in t|},
+    ),
+  );
 };
 
 /* End to end: the repro theorem's goal reaches `true` but one obligation
```

</details>

<details open>
<summary><code>test/evaluator/Test_Obligations.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Obligations.re" baseBlob="9f18206dcd0f5a8b265e53ccd9219fb719ffdc40" -->

```diff
@@ -186,7 +219,11 @@ in t|};
 let tests = (
   "Obligations",
   [
-    test_case("the header reads proven or incomplete", `Quick, test_status),
+    test_case(
+      "the header reads proven, proven* or incomplete with a count",
+      `Quick,
+      test_status,
+    ),
     test_case(
       "one pending obligation makes a proven theorem ProvenModulo",
       `Quick,
```

</details>

<details open>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="b1fd069e259f912e9ff6a8e89cc2d748020d3f1b" -->

```diff
@@ -2249,7 +2249,13 @@ module Structure = {
           | [x, y, ..._] => (x, y)
           | _ => Alcotest.fail("two steps expected")
           };
-        check(list(string), "a premise each", ["Premise"], kinds_of(x));
+        /* `inv` is unfinished, so citing it rests on its statement. */
+        check(
+          list(string),
+          "a premise and the citation each",
+          ["Premise", "Citation"],
+          kinds_of(x),
+        );
         check(
           list(bool),
           "all open",
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · A typo above a theorem keeps its stepper and its text until it is fixed.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="A typo above a theorem keeps its stepper and its text until it is fixed." baseBlob="b1fd069e259f912e9ff6a8e89cc2d748020d3f1b" -->

```diff
@@ -3030,6 +3036,57 @@ module Writing = {
         );
       },
     ),
+    test_case(
+      "a typo above a theorem keeps its stepper and its state until it is fixed",
+      `Quick,
+      () => {
+        let w = mk("theorem t = (1 + 1) * (2 + 0) == 4 proof ? in t");
+        let w = {
+          ...w,
+          f: type_(w.f, "4"),
+        };
+        let edit = (actions, w: t) => {
+          let zipper = Test_Editing.perform(w.zipper, actions);
+          {
+            zipper,
+            f: check_zipper(zipper, w.f.cell),
+          };
+        };
+        let typo = [
+          Action.Move(Start),
+          ...List.map(
+               ~f=c => Action.Insert(c),
+               ["e", "t", " ", "z", " ", "=", " ", "1", " ", "i", "n", " "],
+             ),
+        ];
+        let broken = edit(typo, w);
+        check(bool, "stale", true, broken.f.theorem.stale != None);
+        check(
+          string,
+          "the box keeps its text",
+          "4",
+          Printer.of_zipper(
+            ~holes="?",
+            box(broken.f).editor.editor.state.zipper,
+          ),
+        );
+        let fixed =
+          edit(
+            List.init(12, ~f=_ => Action.Destruct(Local(Left, ByChar))),
+            broken,
+          );
+        check(bool, "not stale", true, fixed.f.theorem.stale == None);
+        check(
+          string,
+          "the box still has its text",
+          "4",
+          Printer.of_zipper(
+            ~holes="?",
+            box(fixed.f).editor.editor.state.zipper,
+          ),
+        );
+      },
+    ),
     test_case(
       "after each Tab, focus goes to the box where the proof goes on",
       `Quick,
```

</details>

## Miscellaneous <!-- collapsed -->

Existing tests count obligations without citations.

<details>
<summary><code>test/evaluator/Test_Equiv_Inductions.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Equiv_Inductions.re" baseBlob="48346eaa4862056b955ceff68c50d5a8389fe73a" -->

```diff
@@ -472,7 +472,7 @@ let test_nat_round_trip_proven_modulo = () => {
   let (pm, proof) =
     run_named("round", prelude_c ++ lemmas_c ++ round ++ "round");
   check_mark_free("the round-trip proof is mark-free", pm, proof);
-  let obs = ProofMap.obligations_of_proof(pm, proof);
+  let obs = without_citations(ProofMap.obligations_of_proof(pm, proof));
   Alcotest.check(
     Alcotest.int,
     "exactly one obligation (of_s's positivity guard)",
```

</details>

<details>
<summary><code>test/evaluator/Test_Generalize.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Generalize.re" baseBlob="6bc543559efd9c92987f8cb72c2ff175c2fa7296" -->

```diff
@@ -129,7 +129,7 @@ let test_quantified_ih_proves = () => {
     true,
     is_forall(incoming_of(pm, body)),
   );
-  let obs = ProofMap.obligations_of_proof(pm, proof);
+  let obs = without_citations(ProofMap.obligations_of_proof(pm, proof));
   Alcotest.check(Alcotest.int, "no obligations", 0, List.length(obs));
   check_proven_given_lemmas(
     "theorem u is fully Proven (IH cited at x :: ys)",
```

</details>

<details>
<summary><code>test/evaluator/Test_Milestone_STLC.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Milestone_STLC.re" baseBlob="b4ae6851c2a328c1dbb8a1052d0bfd89a4b01c6b" -->

```diff
@@ -435,7 +435,7 @@ let test_progress_proven = () => {
   /* The three step-lemma applications each incur exactly their
    * instantiated antecedent, all discharged Remote against split case_eq
    * facts. Nothing is Pending. */
-  let obs = ProofMap.obligations_of_proof(pm, proof);
+  let obs = without_citations(ProofMap.obligations_of_proof(pm, proof));
   check_obligation_count(
     "progress: exactly the 3 lemma antecedents",
     3,
```

</details>
