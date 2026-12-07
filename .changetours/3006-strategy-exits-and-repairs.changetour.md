---
schemaVersion: 1
prNumber: 3006
prOwner: hazelgrove
prRepo: hazel
baseSha: 3731a9a6d781df2c093e57e607ca64892dbae440
headSha: 0f59c9c6f2bb9932bf15fba4f4cdf1c14e1723dd
---

# Strategy, exits and repairs

Three places in the stepper now offer the next move, each as a button that patches the proof text. The write box gains a Strategy tab that writes structured steps with holes. An open side-condition circle offers Prove here and Split on it, and a broken step's lozenge offers Try other direction or Add case. An exit is checked before it is offered: one that doesn't apply stays visible, disabled, with a title that says why.

## The Strategy tab

Steps that open a scope, such as `induction` or `have`, don't come out of typing a goal, so they get their own tab. `Strategies` lists them, each with the form it writes and a tooltip that says what it is for. The goal's own introductions come first and are offered only when the checker accepts them from this goal: `forall`, and `assume` on an implication, under a fact name that hides nothing in scope. The general strategies follow, offered on any goal. The `cases`, `induction` and `forall` builders arrive here, where they are first used; the splits start with no cases.

<details open>
<summary><code>src/web/app/editors/stepper/StepperPicker.re</code> · The intros the checker accepts from this goal, then the general strategies.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperPicker.re" highlights="new:1098-1126" summary="The intros the checker accepts from this goal, then the general strategies." baseBlob="82716645ddc9c08178e9b9ee8db9a0561a78c37c" -->

```diff
@@ -983,3 +1081,78 @@ module Ghost = {
     };
   };
 };
+
+/* The Proof strategy tab: the goal's own introduction, then the
+ * strategies any goal can use. Each writes its form with holes for the
+ * user to fill in. */
+module Strategies = {
+  type strategy = {
+    label: string,
+    /* What it writes and what for. */
+    tooltip: string,
+    writes: TermBase.Proof.term,
+  };
+
+  /* Those the checker accepts from the goal. `assume` is offered only on
+   * an implication `A ==> B`, and writes `A` in for its fact. */
+  let intros = (goal: Goal.t): list(strategy) => {
+    let written = goal.written;
+    let assume =
+      switch (ProofRule.implication(written)) {
+      | None => []
+      | Some((antecedent, _)) => [
+          {
+            label: "Assume",
+            tooltip: "Writes `assume h = A =>`: for a goal A ==> B, adds A as the fact h and proves B",
+            writes:
+              Terms.assume(
+                ~name=Terms.fresh_fact_name(Goal.typing_ctx(goal)),
+                ~exp=antecedent,
+              ),
+          },
+        ]
+      };
+    [
+      {
+        label: "Forall",
+        tooltip: "Writes `forall x =>`: names the argument, to prove the body for any x",
+        writes: Terms.forall(),
+      },
+      ...assume,
+    ]
+    |> List.filter(~f=s =>
+         check(goal, written, Proof.fresh(s.writes)) != None
+       );
+  };
+
+  let general = (): list(strategy) => {
+    let hole = Exp.fresh(EmptyHole);
+    [
+      {
+        label: "Induction",
+        tooltip: "Writes `induction x end`: one case per form of x, each with its inductive hypotheses",
+        writes: Terms.induction(~exp=hole),
+      },
+      {
+        label: "Cases",
+        tooltip: "Writes `cases e end` on any expression: one case per form of its value, each with its case equation `case_eq`",
+        writes: Terms.cases(~exp=hole),
+      },
+      {
+        label: "Have",
+        tooltip: "Writes `have ? proof ? =>`: proves a stepping-stone fact first, then uses it here",
+        writes: Terms.have(~exp=hole),
+      },
+      {
+        label: "Generalize",
+        tooltip: "Writes `generalize x =>`: makes x arbitrary again, a forall in the goal, e.g. before induction",
+        writes: Terms.generalize(~exp=hole),
+      },
+      {
+        label: "Revert",
+        tooltip: "Writes `revert <fact> =>`: moves a fact back into the goal as fact ==> goal, e.g. before induction",
+        writes: Terms.revert(~exp=hole),
+      },
+    ];
+  };
+};
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperPicker.re</code> · Builders for cases, induction and forall, and a fresh fact name for assume.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperPicker.re" summary="Builders for cases, induction and forall, and a fresh fact name for assume." baseBlob="82716645ddc9c08178e9b9ee8db9a0561a78c37c" -->

```diff
@@ -41,22 +41,48 @@ module Terms = {
       body: step,
     });
 
+  /* The splits start with no cases: the user adds them in the split's
+   * row. */
+  let cases = (~exp: Exp.t): TermBase.Proof.term =>
+    Cases(embed_exp(exp), []);
+
+  let induction = (~exp: Exp.t): TermBase.Proof.term =>
+    Induction(embed_exp(exp), []);
+
+  let forall = (): TermBase.Proof.term =>
+    Forall(Pat.fresh(EmptyHole), Proof.fresh(EmptyHole));
+
   /* The wrapping forms start with a hole for a body, so inserting one
    * never discards proof text: the hole it replaces reappears inside the
    * new scope. Because `;` prints flat, inserting one before a step
    * reparses with that step and the rest of the chain inside the new
    * scope, which is the intended reading. */
-  /* `assume <name> = <exp> => ?`. */
+  /* `assume <name> = <exp> => ?`. `fresh_fact_name` gives a name that
+   * hides nothing in scope. */
   let assume = (~name: Var.t, ~exp: Exp.t): TermBase.Proof.term =>
     Assume(embed_exp(exp), Pat.fresh(Var(name)), Proof.fresh(EmptyHole));
 
+  /* A name for a new fact that no variable or fact in `ctx` has: `h`,
+   * else `h1`, `h2`, ... */
+  let fresh_fact_name = (ctx: Ctx.t): Var.t => {
+    let taken = x =>
+      Option.is_some(Ctx.lookup_var(ctx, x))
+      || Option.is_some(Ctx.lookup_theorem(ctx, x));
+    let rec go = i => {
+      let x = i == 0 ? "h" : "h" ++ string_of_int(i);
+      taken(x) ? go(i + 1) : x;
+    };
+    go(0);
+  };
+
   let revert = (~exp: Exp.t): TermBase.Proof.term =>
     Revert(embed_exp(exp), None, Proof.fresh(EmptyHole));
 
   let generalize = (~exp: Exp.t): TermBase.Proof.term =>
     Generalize(embed_exp(exp), Proof.fresh(EmptyHole));
 
-  /* `have <exp> proof ? => ?`: the subproof starts as a hole too. */
+  /* `have <exp> proof ? => ?`: the subproof starts as a hole too, the
+   * shape the obligations panel's "Prove here" writes. */
   let have = (~exp: Exp.t): TermBase.Proof.term =>
     Have(
       embed_exp(exp),
```

</details>

The tab sits only on a theorem's stepper, after Write and Step; a cell's stepper steps a program and has none. Like Step, it acts on the whole goal, so it drops a part selection. A strategy is an occasional move, so after one the box switches back to Write, and the next box doesn't open on Strategy.

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -23,7 +23,8 @@ module Model = {
   [@deriving (show({with_path: false}), sexp, yojson)]
   type tab =
     | Write
-    | Step;
+    | Step
+    | Strategy;
 
   /* The write box at the end of an unfinished chain. Its text stays while
    * the row exists, and goes with it. */
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -121,9 +122,9 @@ module Model = {
     };
 
   /* The box's tabs, its default first. A cell's stepper steps a program,
-   * so it starts on Step. */
+   * so it has no Strategy tab, and starts on Step. */
   let tabs = (~settings as _: CoreSettings.t, ~cell: bool): list(tab) =>
-    cell ? [Step, Write] : [Write, Step];
+    cell ? [Step, Write] : [Write, Step, Strategy];
 
   /* Whether nothing is typed in the box. */
   let is_empty = (box: box): bool =>
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -592,12 +593,12 @@ module Update = {
               local.box,
             ),
         });
-      /* Step acts on the whole goal, so it drops a selection made to
-       * write a part's replacement. */
+      /* Step and Proof strategy act on the whole goal, so they drop a
+       * selection made to write a part's replacement. */
       | (Tab(tab), Some(box)) =>
         let (goal, box) =
           switch (tab, selected_part(local.goal)) {
-          | (Step, Some(_)) =>
+          | (Step | Strategy, Some(_)) =>
             let unselected =
               CodeSelectable.Update.update(
                 ~settings,
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -618,7 +619,7 @@ module Update = {
                 },
               ),
             );
-          | (Write | Step, _) => (local.goal, box)
+          | (Write | Step | Strategy, _) => (local.goal, box)
           };
         set({
           ...local,
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code> · One button per strategy; a click writes its form and returns to Write.</summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" summary="One button per strategy; a click writes its form and returns to Write." baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -1870,6 +1962,41 @@ module View = {
           items == [] ? [] : [div_c("box-items", List.mapi(~f=item, items))]
         );
       };
+      let strategies = () => {
+        let button = (~clss=[], ~tooltip, contents, effect) =>
+          Node.div(
+            ~attrs=[
+              Attr.classes(["strategy-button"] @ clss),
+              Attr.title(tooltip),
+              Attr.on_click(_ => effect),
+            ],
+            contents,
+          );
+        /* A strategy is an occasional intervention: after one, the box
+         * goes back to writing steps. */
+        let write_whole = term =>
+          Ui_effect.Many([
+            inject(Tab(Write)),
+            write({
+              at: None,
+              step: Proof.fresh(term),
+            }),
+          ]);
+        let strategy = (~intro, s: Picker.Strategies.strategy) =>
+          button(
+            ~clss=intro ? ["intro"] : [],
+            ~tooltip=s.tooltip,
+            [Node.text(s.label)],
+            write_whole(s.writes),
+          );
+        let intros = Picker.Strategies.intros(goal);
+        div_c(
+          "strategy-buttons",
+          List.map(~f=strategy(~intro=true), intros)
+          @ (intros == [] ? [] : [div_c("strategy-separator", [])])
+          @ List.map(~f=strategy(~intro=false), Picker.Strategies.general()),
+        );
+      };
       /* In pixels from the goal's first column, which the box's text
        * lines up with. The arrow starts just under the goal and ends at
        * the middle of the box's input, 55px further down. */
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -1554,6 +1645,7 @@ module View = {
       switch (tab) {
       | Write => "Write"
       | Step => "Step"
+      | Strategy => "Strategy"
       };
 
     /* The tab the user picked, or the stepper's default, its first. */
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -1933,6 +2060,7 @@ module View = {
             switch (tab) {
             | Write => input()
             | Step => []
+            | Strategy => [strategies()]
             },
           ),
         ],
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -743,6 +744,8 @@ module Update = {
               : [i, ...local.expanded],
         })
         |> return_quiet(~logged=true)
+      /* A strategy is an occasional intervention, so the box after it
+       * opens on the stepper's default tab. */
       | (Wrote(next), _) =>
         {
           ...model,
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -752,7 +755,8 @@ module Update = {
               next,
               tab:
                 switch (local.box) {
-                | Some({tab, _}) => tab
+                | Some({tab: Some((Write | Step) as tab), _}) => Some(tab)
+                | Some({tab: Some(Strategy) | None, _})
                 | None => None
                 },
             }),
```

</details>

<details>
<summary><code>src/web/www/style/stepper.css</code> · Strategy buttons sit on the panel, not on a code background.</summary>

<!-- changetour:hunk file="src/web/www/style/stepper.css" summary="Strategy buttons sit on the panel, not on a code background." baseBlob="d532de470150ffd18c2c54479b14f2747c580fa2" -->

```diff
@@ -313,6 +313,50 @@
   background-color: var(--stepper-lozenge-bkg);
 }
 
+/* The Proof strategy tab's buttons sit on the panel, not on a code
+ * background: they aren't code. */
+.strategy-buttons {
+  display: flex;
+  flex-direction: row;
+  flex-wrap: wrap;
+  align-items: flex-start;
+  gap: 0.4em;
+  padding: 0.15em 0;
+}
+
+.strategy-button {
+  display: flex;
+  align-items: baseline;
+  gap: 0.4em;
+  cursor: pointer;
+  font-family: var(--ui-font);
+  font-size: 0.85em;
+  padding: 0.2em 0.7em;
+  border: 1px solid var(--border-default);
+  border-radius: 4px;
+  background-color: var(--cell-result);
+  color: var(--stepper-condition-text);
+  white-space: nowrap;
+}
+
+.strategy-button:hover {
+  background-color: var(--stepper-lozenge-bkg);
+}
+
+/* The goal's own introduction comes first, dark. */
+.strategy-button.intro {
+  background-color: var(--stepper-arm);
+  border-color: var(--stepper-arm);
+  color: var(--stepper-arm-text);
+}
+
+.strategy-separator {
+  align-self: stretch;
+  width: 1px;
+  background-color: var(--cell-result-border);
+  margin: 0 0.2em;
+}
+
 /* A context menu opened inside a proof (in a case pattern, the induction
  * scrutinee or the write box) shares the proof's stacking context, so it
  * and its backdrop are raised above the proof's step panels. */
```

</details>

## Exits from an open side condition

An open circle offers two ways to discharge its condition. Prove here wraps the proof in `have <goal> proof ? =>`, so the have's hypothesis closes it and the `?` is proved later. Split on it wraps the proof in `cases <goal>` with a `true` arm holding the proof and an open `false` arm. Both wrap the whole step chain of the innermost scope holding the step that incurred the condition. A smaller region would break the `Seq` spine, and an outer one could take the goal out of scope of a case variable it mentions.

<details open>
<summary><code>src/web/app/editors/stepper/Obligations.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/Obligations.re" baseBlob="33e13690ff313a796ff82f0211aee298b57d4490" -->

```diff
@@ -1,7 +1,8 @@
 open Language;
 
 /* A theorem's obligations, as its header and its side-condition circles
- * show them: the status they give the theorem. */
+ * show them: the status they give the theorem, and the exits that
+ * discharge a pending one by patching the program. */
 
 module Status = {
   /* What a theorem's header says. A proof that cites unfinished theorems
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/Obligations.re</code> · Exits: the region each wraps, the two wrappers, and the check that decides whether each is offered.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/Obligations.re" highlights="new:241-301" summary="Exits: the region each wraps, the two wrappers, and the check that decides whether each is offered." baseBlob="33e13690ff313a796ff82f0211aee298b57d4490" -->

```diff
@@ -58,3 +59,297 @@ module Status = {
     | Incomplete(_) => "unknown"
     };
 };
+
+/* A pending obligation's exits, each a patch to the program text.
+ *
+ * For a proof step's obligation:
+ *   1. Prove here: wrap the proof region in `have <goal> proof ? => …`.
+ *      The obligation is discharged at once by the have's hypothesis, and
+ *      the `?` is proved later.
+ *   2. Split on it: wrap the region in `cases <goal> | true =>
+ *      <region> | false => ? end`. The `true` case's equation covers the
+ *      obligation; the `false` case is left open.
+ * Both are checked before they are offered: the wrapped proof is
+ * checked again, and an exit that would mark a step, the wrapper's own
+ * included, or leave the obligation pending shows disabled, as does one
+ * on a proof not checked yet. */
+module Exits = {
+  /* One exit. With no patch it shows disabled, its title saying why. */
+  type t = {
+    label: string,
+    title: string,
+    patch: option(Haz3lcore.EditorTransform.patch),
+  };
+
+  /* The theorem a step's exits patch: they wrap a region of its proof,
+   * and are checked in the program its proof was checked in. */
+  type ctx = {
+    proof: Proof.t,
+    proof_map: ProofMap.t,
+    program: StepperPicker.Program.t,
+  };
+
+  /* Is `origin` the id of a node in this proof subtree? */
+  let rec proof_contains = (~origin: Id.t, p: Proof.t): bool =>
+    Id.equal(Proof.rep_id(p), origin)
+    || (
+      switch (p.term) {
+      | EmptyHole
+      | Invalid(_)
+      | MultiHole(_)
+      | AxiomStep(_)
+      | AlgebriteStep(_)
+      | EvalStep => false
+      | Seq(a, b) =>
+        proof_contains(~origin, a) || proof_contains(~origin, b)
+      | Focus({body, _})
+      | Parens(body)
+      | Forall(_, body)
+      | Assume(_, _, body)
+      | Generalize(_, body)
+      | Alias(_, _, body)
+      | Revert(_, _, body) => proof_contains(~origin, body)
+      | Have(_, _, sub, body) =>
+        proof_contains(~origin, sub) || proof_contains(~origin, body)
+      | Cases(_, cases)
+      | Induction(_, cases) =>
+        List.exists(~f=((_, body)) => proof_contains(~origin, body), cases)
+      }
+    );
+
+  /* The goal, fit to write into the program, as in
+   * `StepperPicker.Terms.embed_exp`. The goal is a slice of the program
+   * and carries its tiles' ids: written in verbatim, one id would land on
+   * two tiles, which crashes the view. */
+  let embed_goal = (ob: Obligation.t): Exp.t =>
+    ob.goal |> Substitution.in_exp(Environment.empty) |> Exp.replace_all_ids;
+
+  /* The proof region the exits wrap: the whole step chain of the
+   * innermost scope holding the step that incurred the obligation. It has
+   * to be the innermost, or a goal mentioning a case's variable would be
+   * wrapped outside the case that binds it. Taking the whole chain keeps
+   * the wrapper's body a complete `Seq` spine. */
+  let region_of = (~ctx: ctx, ob: Obligation.t): option(Proof.t) => {
+    let origin = ob.origin;
+    let rec scope_body_containing = (p: Proof.t): option(Proof.t) =>
+      switch (p.term) {
+      | Forall(_, body)
+      | Assume(_, _, body)
+      | Generalize(_, body)
+      | Alias(_, _, body)
+      | Revert(_, _, body) =>
+        proof_contains(~origin, body) ? Some(body) : None
+      | Have(_, _, sub, body) =>
+        proof_contains(~origin, body)
+          ? Some(body) : proof_contains(~origin, sub) ? Some(sub) : None
+      | Cases(_, cases)
+      | Induction(_, cases) =>
+        List.find_map(
+          ~f=
+            ((_, body)) =>
+              proof_contains(~origin, body) ? Some(body) : None,
+          cases,
+        )
+      | Seq(a, b) =>
+        switch (scope_body_containing(a)) {
+        | Some(_) as r => r
+        | None => scope_body_containing(b)
+        }
+      /* Parens are not a scope. Nor is a focus: a wrapper inside one would
+         have the focused subterm for its goal. */
+      | Parens(inner)
+      | Focus({body: inner, _}) => scope_body_containing(inner)
+      | EmptyHole
+      | Invalid(_)
+      | MultiHole(_)
+      | AxiomStep(_)
+      | AlgebriteStep(_)
+      | EvalStep => None
+      };
+    let rec region_containing = (root: Proof.t): option(Proof.t) =>
+      if (!proof_contains(~origin, root)) {
+        None;
+      } else {
+        switch (scope_body_containing(root)) {
+        | Some(body) => region_containing(body)
+        | None => Some(root)
+        };
+      };
+    region_containing(ctx.proof);
+  };
+
+  /* Each wrapper gives the region wrapped, and an expression holding the
+   * wrapper's own syntax, to type it as the program's statics will once it
+   * is written. */
+
+  /* `have <goal> proof ? => <region>`. */
+  let have = (ob: Obligation.t, region: Proof.t): (Proof.t, Exp.t) => {
+    let goal = embed_goal(ob);
+    (Proof.fresh(Have(goal, None, Proof.fresh(EmptyHole), region)), goal);
+  };
+
+  /* `cases <goal> | true => <region> | false => ? end`: an ordinary
+   * case split on a bool, checked like any other, and typed as a `case`
+   * with its scrutinee and patterns. */
+  let split = (ob: Obligation.t, region: Proof.t): (Proof.t, Exp.t) => {
+    let goal = embed_goal(ob);
+    let cases = [
+      (Pat.fresh(Atom(Bool(true))), region),
+      (Pat.fresh(Atom(Bool(false))), Proof.fresh(EmptyHole)),
+    ];
+    (
+      Proof.fresh(Cases(goal, cases)),
+      Exp.fresh(
+        Match(
+          goal,
+          List.map(
+            ~f=((p, _)) => (p, Exp.fresh(Atom(Bool(true)))),
+            cases,
+          ),
+        ),
+      ),
+    );
+  };
+
+  let wrap_patch =
+      (wrapper, ~ctx: ctx, ob: Obligation.t)
+      : option(Haz3lcore.EditorTransform.patch) =>
+    region_of(~ctx, ob)
+    |> Option.map(~f=region =>
+         Haz3lcore.EditorTransform.mk_proof_patch(
+           ~target_id=Proof.rep_id(region),
+           fst(wrapper(ob, region)),
+         )
+       );
+  let have_patch = wrap_patch(have);
+  let split_patch = wrap_patch(split);
+
+  /* Answers of `wrap_problem` for one proof map. A long proof takes a
+   * while to check, and the view asks again on every redraw while the
+   * condition is open, so answers are kept until the proof is checked
+   * again. */
+  let checked_wraps:
+    ref((ProofMap.t, list(((string, Id.t, Id.t), option(string))))) =
+    ref((ProofMap.empty, []));
+
+  /* Why `wrapper` can't wrap `ob`'s region, if it can't. The theorem's
+   * proof is checked again with the region wrapped, and the wrap must mark
+   * no step that wasn't marked, the wrapper's own included, and discharge
+   * `ob`. Splitting on a condition the goal mentions rewrites the goal of
+   * the steps below, for one, and splitting on one that may diverge is
+   * refused. */
+  let wrap_problem =
+      (wrapper, ~ctx: ctx, ob: Obligation.t, region: Proof.t): option(string) =>
+    switch (
+      ProofMap.lookup(Proof.rep_id(ctx.proof), ctx.proof_map),
+      ProofMap.lookup(Proof.rep_id(region), ctx.proof_map),
+    ) {
+    | (Some({incoming: Some(goal), ctx: scope, _}), Some(at_region)) =>
+      let (wrapping, syntax) = wrapper(ob, region);
+      let wrapped =
+        Proof.map_term(
+          ~f_proof=
+            (continue, p) =>
+              Id.equal(Proof.rep_id(p), Proof.rep_id(region))
+                ? wrapping : continue(p),
+          ctx.proof,
+        );
+      let (types, _) =
+        Statics.mk(
+          CoreSettings.on,
+          StepperPicker.Program.typing_ctx(ctx.program, at_region.ctx),
+          syntax,
+        );
+      let checked =
+        Evaluator.Proofs.check_proof(
+          ~statics=
+            ProofStatics.of_info_map(
+              Id.Map.union(
+                (_, typed, _) => Some(typed),
+                types,
+                ctx.program.info_map,
+              ),
+            ),
+          ~ctx=scope,
+          ~goal,
+          wrapped,
+        );
+      let breaks =
+        Id.Map.exists(
+          (id, entry: ProofMap.entry) =>
+            !List.is_empty(entry.marks)
+            && List.is_empty(ProofMap.marks_of(id, ctx.proof_map)),
+          checked,
+        );
+      let pending =
+        switch (ProofMap.lookup(ob.origin, checked)) {
+        | Some(entry) =>
+          List.exists(
+            ~f=
+              (o: Obligation.t) =>
+                Obligation.is_pending(o) && Exp.fast_equal(o.goal, ob.goal),
+            entry.obligations,
+          )
+        | None => false
+        };
+      breaks
+        ? Some("Unavailable: it would break a step of the proof")
+        : pending
+            ? Some("Unavailable: it wouldn't discharge this condition") : None;
+    | (Some(_) | None, _) =>
+      Some("Unavailable until the proof is checked again")
+    };
+
+  /* A step's exits: none once the obligation is discharged. */
+  let for_step = (~ctx: ctx, ob: Obligation.t): list(t) => {
+    let wrap_problem = (~label, wrapper, region) => {
+      let (proof_map, answers) = checked_wraps^;
+      let answers = phys_equal(proof_map, ctx.proof_map) ? answers : [];
+      let key = (label, ob.origin, Exp.rep_id(ob.goal));
+      switch (List.Assoc.find(answers, key, ~equal=Poly.equal)) {
+      | Some(answer) => answer
+      | None =>
+        let answer = wrap_problem(wrapper, ~ctx, ob, region);
+        checked_wraps := (ctx.proof_map, [(key, answer), ...answers]);
+        answer;
+      };
+    };
+    let wrap = (~label, ~title, wrapper) =>
+      switch (region_of(~ctx, ob)) {
+      | None => {
+          label,
+          title: "Unavailable: the step that needs this isn't in the theorem's proof",
+          patch: None,
+        }
+      | Some(region) =>
+        switch (wrap_problem(~label, wrapper, region)) {
+        | Some(problem) => {
+            label,
+            title: problem,
+            patch: None,
+          }
+        | None => {
+            label,
+            title,
+            patch: wrap_patch(wrapper, ~ctx, ob),
+          }
+        }
+      };
+    Obligation.is_pending(ob)
+      ? [
+        wrap(
+          ~label="Prove here",
+          ~title=
+            "Wrap this part of the proof in `have <goal> proof ? => …` and prove it later",
+          have,
+        ),
+        wrap(
+          ~label="Split on it",
+          ~title=
+            "Case-split on this condition: the `true` branch gets it as a fact, the `false` branch stays open",
+          split,
+        ),
+      ]
+      : [];
+  };
+};
```

</details>

An exit is offered only if it works. `wrap_problem` re-checks the theorem's proof with the region wrapped, and the exit is disabled if it marks a step that wasn't marked, or leaves the condition pending. A long proof is slow to check and the view asks on every redraw, so answers are cached until the proof map changes. A proof still being checked shows no exits.

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -1955,6 +2083,8 @@ module View = {
         /* The statics of the proof text. */
         ~info_map: Statics.Map.t,
         ~proof_map: ProofMap.t,
+        /* What a pending side condition offers to discharge it. */
+        ~exits: Obligation.t => list(Obligations.Exits.t),
         proof: Proof.t,
         model: Model.t,
       )
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -1343,7 +1406,13 @@ module View = {
     };
 
     let view =
-        (~globals: Globals.t, ~toggle: Ui_effect.t(unit), ob: Obligation.t) => {
+        (
+          ~globals: Globals.t,
+          ~edit_syntax: Picker.Patches.patch => Ui_effect.t(unit),
+          ~exits: list(Obligations.Exits.t),
+          ~toggle: Ui_effect.t(unit),
+          ob: Obligation.t,
+        ) => {
       let (_, label) = kind(ob.kind);
       let code = code(~globals);
       let goal = ob.goal;
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -1367,6 +1436,24 @@ module View = {
             [div_c("step-output", [code(Exp(truth))])],
           ),
         ];
+      let exit = (e: Obligations.Exits.t) =>
+        Node.button(
+          ~attrs=
+            (
+              switch (e.patch) {
+              | Some(patch) => [
+                  Attr.classes(["condition-exit"]),
+                  Attr.on_click(_ => edit_syntax(patch)),
+                ]
+              | None => [
+                  Attr.classes(["condition-exit", "disabled"]),
+                  Attr.disabled,
+                ]
+              }
+            )
+            @ [Attr.title(e.title)],
+          [Node.text(e.label)],
+        );
       let rows =
         switch (ob.discharge, Obligation.remote_fact(ob)) {
         | (Remote(_), Some((name, _))) => closed(name)
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -1385,7 +1472,11 @@ module View = {
               ~equiv=Row.equiv_hidden(),
               [
                 div_c("step-unknown", [Node.text("?")]),
-                div_c("condition-hint", [Node.text("Not proven yet.")]),
+                switch (exits) {
+                | [] =>
+                  div_c("condition-hint", [Node.text("Not proven yet.")])
+                | _ => div_c("condition-exits", List.map(~f=exit, exits))
+                },
               ],
             ),
             Row.target(~globals),
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -2383,7 +2513,13 @@ module View = {
                   i =>
                     List.nth(conditions, i)
                     |> Option.map(~f=ob =>
-                         Condition.view(~globals, ~toggle=toggle(i), ob)
+                         Condition.view(
+                           ~globals,
+                           ~edit_syntax,
+                           ~exits=checking(row) ? [] : exits(ob),
+                           ~toggle=toggle(i),
+                           ob,
+                         )
                        ),
                 open_conditions,
               )
```

</details>

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" baseBlob="1be62a1fd7ce788c9a4c1246c161da18637a3618" -->

```diff
@@ -390,7 +390,7 @@ module View = {
       settings: stepper_settings(globals.settings),
     };
     let theorem =
-        ((id, {name, proof, program: _, stepper, stale}: Model.theorem)) => {
+        ((id, {name, proof, program, stepper, stale}: Model.theorem)) => {
       let proof_map = Option.value(~default=model.proof_map, stale);
       /* A stale stepper is for reading: its proof may not be where it was
        * in the program. */
```

</details>

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" baseBlob="1be62a1fd7ce788c9a4c1246c161da18637a3618" -->

```diff
@@ -487,6 +487,14 @@ module View = {
           ~backing=main_editor,
           ~info_map=model.info_map,
           ~proof_map,
+          ~exits=
+            Obligations.Exits.for_step(
+              ~ctx={
+                proof,
+                proof_map,
+                program,
+              },
+            ),
           proof,
           stepper,
         );
```

</details>

<details>
<summary><code>src/web/www/style/stepper.css</code> · Exit buttons drawn like a step's lozenge.</summary>

<!-- changetour:hunk file="src/web/www/style/stepper.css" summary="Exit buttons drawn like a step's lozenge." baseBlob="d532de470150ffd18c2c54479b14f2747c580fa2" -->

```diff
@@ -918,6 +978,39 @@
   color: var(--light-page-color);
 }
 
+.condition-exits {
+  display: flex;
+  flex-direction: row;
+  flex-wrap: wrap;
+  align-items: center;
+  gap: 0.3em;
+}
+
+/* Drawn like a step's lozenge. */
+.condition-exit {
+  font-family: inherit;
+  font-size: 0.8em;
+  padding: 0.1em 0.5em;
+  border: 1px solid var(--stepper-lozenge-border);
+  border-radius: 0.3em;
+  background-color: var(--stepper-lozenge-bkg);
+  color: inherit;
+  cursor: pointer;
+  white-space: nowrap;
+}
+
+.condition-exit:hover:not(.disabled) {
+  background-color: var(--stepper-lozenge-border);
+  color: var(--light-page-color);
+}
+
+/* An exit that doesn't apply stays visible; its title says why. */
+.condition-exit.disabled {
+  opacity: 0.4;
+  cursor: not-allowed;
+  text-decoration: line-through;
+}
+
 .condition-hint {
   font-size: 0.8em;
   opacity: 0.7;
```

</details>

## Repairs for a broken step

A broken step's popup gains repairs its line doesn't already have; deletion is already on the line. For a rule that doesn't apply, it offers the same rule in the other direction, but only when the flipped step checks from the step's goal. For a split the checker says is missing cases, it offers Add case.

<details open>
<summary><code>src/web/app/editors/stepper/StepperPicker.re</code> · flip_direction, add_case and set_cases build the patches; cases_missing reads the split's marks.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperPicker.re" highlights="new:166-196" summary="flip_direction, add_case and set_cases build the patches; cases_missing reads the split's marks." baseBlob="82716645ddc9c08178e9b9ee8db9a0561a78c37c" -->

```diff
@@ -133,6 +159,78 @@ module Patches = {
       | _ => Proof.fresh(Seq(body, step))
       },
     );
+
+  /* The repair for an axiom step that doesn't apply: the same step in
+   * the other direction, when that checks from the step's goal. A
+   * one-step focus is drawn as its step, so it offers its step's repair. */
+  let rec flip_direction =
+          (~statics: ProofStatics.t, ~proof_map: ProofMap.t, step: Proof.t)
+          : option(patch) =>
+    switch (step.term, StepperRows.single_step(step)) {
+    | (AxiomStep({direction, equality, instantiation}), _) =>
+      let flipped: Proof.t = {
+        ...step,
+        term:
+          AxiomStep({
+            direction: Direction.toggle(direction),
+            equality,
+            instantiation,
+          }),
+      };
+      switch (ProofMap.lookup(Proof.rep_id(step), proof_map)) {
+      | Some({incoming: Some(goal), ctx, _})
+          when
+            Evaluator.Proofs.check_proof(~statics, ~ctx, ~goal, flipped)
+            |> ProofMap.error_ids == [] =>
+        Some(
+          EditorTransform.mk_proof_patch(
+            ~target_id=Proof.rep_id(step),
+            flipped,
+          ),
+        )
+      | _ => None
+      };
+    | (_, Some(inner)) => flip_direction(~statics, ~proof_map, inner)
+    | (_, None) => None
+    };
+
+  /* Adding or removing a split's case rewrites the whole node. */
+  let set_cases =
+      (step: Proof.t, cases: list((Pat.t, Proof.t))): option(patch) => {
+    let rewrite = term =>
+      Some(
+        EditorTransform.mk_proof_patch(
+          ~target_id=Proof.rep_id(step),
+          Proof.fresh(term),
+        ),
+      );
+    switch (step.term) {
+    | Cases(scrut, _) => rewrite(Cases(scrut, cases))
+    | Induction(scrut, _) => rewrite(Induction(scrut, cases))
+    | _ => None
+    };
+  };
+
+  /* Whether the checker's `marks` on a split say cases are still to
+   * write: some are missing, or it couldn't tell which are needed. This
+   * decides only how a split asks for one; any split can take one. */
+  let cases_missing = (marks: list(ProofMark.t)): bool =>
+    List.exists(marks, ~f=m =>
+      Poly.equal(m, ProofMark.InductionNotExhaustive)
+      || Poly.equal(m, ProofMark.InductionScrutineeUntyped)
+    );
+
+  /* A new case, `| ? => ?`, after a split's others. Offered on every
+   * split, whether or not its cases already cover its scrutinee: a case
+   * the checker finds redundant says so itself. */
+  let add_case = (step: Proof.t): option(patch) => {
+    let new_case = (Pat.fresh(EmptyHole), Proof.fresh(EmptyHole));
+    switch (step.term) {
+    | Cases(_, cases)
+    | Induction(_, cases) => set_cases(step, cases @ [new_case])
+    | _ => None
+    };
+  };
 };
 
 // Goals
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code> · The popup's repair buttons, by the step's mark.</summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" summary="The popup's repair buttons, by the step's mark." baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -1305,6 +1310,64 @@ module View = {
           ),
         ],
       );
+
+    /* The repairs a broken step offers beyond what its line has (the
+     * line already deletes it): for an axiom that doesn't apply, trying
+     * the other direction; for a split whose cases miss a pattern, adding
+     * a case. */
+    let repairs =
+        (
+          ~settings as _: CoreSettings.t,
+          ~edit_syntax: Picker.Patches.patch => Ui_effect.t(unit),
+          /* The step's goal, which the repairs are checked from. */
+          ~goal: option(Picker.Goal.t),
+          ~proof_map: ProofMap.t,
+          status: Rows.Status.t,
+          step: Proof.t,
+        )
+        : list(Node.t) => {
+      let button = (~tooltip, label, patch) =>
+        Widgets.button(~clss=["proof-button"], ~tooltip, Node.text(label), _ =>
+          edit_syntax(patch)
+        );
+      switch (status) {
+      | Broken(mark) =>
+        let flip =
+          switch (mark) {
+          | RuleDoesNotApply(_) =>
+            Option.bind(goal, ~f=goal =>
+              Picker.Patches.flip_direction(
+                ~statics=Picker.Goal.statics(goal),
+                ~proof_map,
+                step,
+              )
+            )
+            |> Option.map(
+                 ~f=
+                   button(
+                     ~tooltip="Apply the equality in the other direction",
+                     "Try other direction",
+                   ),
+               )
+            |> Option.to_list
+          | _ => []
+          };
+        let add_case =
+          (
+            Picker.Patches.cases_missing([mark])
+              ? Picker.Patches.add_case(step) : None
+          )
+          |> Option.map(
+               ~f=button(~tooltip="Add a case to fill in", "Add case"),
+             )
+          |> Option.to_list;
+        flip @ add_case;
+      | Clean
+      | Incomplete
+      | Blocked
+      | Pending => []
+      };
+    };
   };
 
   /* A side condition: a circle on a line, which opens into a section
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -2399,6 +2535,20 @@ module View = {
           ~checking=checking(row),
           ~delete=Some(edit_syntax(Picker.Patches.remove(step))),
           ~missing,
+          ~repair=
+            Row.repairs(
+              ~settings=globals.settings.core,
+              ~edit_syntax,
+              ~goal=
+                switch (Model.find(row.key, model)) {
+                | Some({goal, checking: false, _}) => Some(goal)
+                | Some({checking: true, _})
+                | None => None
+                },
+              ~proof_map,
+              status,
+              step,
+            ),
           ~editor_view=goal_view(~hints=false, ~prev_broken, row),
           ~justification=Node.text(justification(step)),
           ~dots,
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -1152,7 +1156,7 @@ module View = {
    * The same syntax always takes the same space, so status never moves the
    * proof (no scroll jumps). It shows only on the lozenge, by its border,
    * and as a popup above it, hidden until the lozenge is clicked, holding
-   * the message and any detail. */
+   * the message, any detail and the repair buttons. */
   module Row = {
     /* A lozenge: a step's justification, or a case's keyword. With
      * something to explain it reads as a button, and clicking it opens a
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -1193,6 +1197,7 @@ module View = {
           ~delete: option(Ui_effect.t(unit)),
           /* A pattern no case of a split covers, which its popup names. */
           ~missing: option(Any.t)=None,
+          ~repair: list(Node.t)=[],
           ~editor_view: Node.t,
           ~justification: Node.t,
           /* Collapsed side conditions, drawn left of the lozenge. */
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -1208,9 +1213,9 @@ module View = {
         | Incomplete => (["incomplete"], [])
         | Broken(mark) => (
             ["broken"],
-            ProofMarkView.message(~globals, ~missing?, mark),
+            ProofMarkView.message(~globals, ~missing?, mark) @ repair,
           )
-        | Blocked => (["blocked"], [Node.text(blocked_note)])
+        | Blocked => (["blocked"], [Node.text(blocked_note)] @ repair)
         };
       let justification = lozenge(~popup=popup_body, justification);
       let delete_button =
```

</details>

Every split also gets case editing in place, not only a broken one. Each case's bar has a trash button that removes it, and a "Case ..." button below the last case adds one. While cases are missing that button shows without a hover, as the next thing to do. Both rewrite the whole split node through `set_cases`.

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -2638,10 +2788,17 @@ module View = {
             chain(sub),
           ),
         )
-      | (Cases(case_rows), Cases(scrut, _)) =>
-        split(~keyword="cases", ~typed=true, row, scrut, case_rows)
-      | (Cases(case_rows), Induction(scrut, _)) =>
-        split(~keyword="induction", ~typed=false, row, scrut, case_rows)
+      | (Cases(case_rows), Cases(scrut, cases)) =>
+        split(~keyword="cases", ~typed=true, row, scrut, cases, case_rows)
+      | (Cases(case_rows), Induction(scrut, cases)) =>
+        split(
+          ~keyword="induction",
+          ~typed=false,
+          row,
+          scrut,
+          cases,
+          case_rows,
+        )
       /* Not an arm: the part the goal above underlines, rewritten in a box
        * an arrow runs to from that part, as the write box's does. */
       | (Focus(rows), Focus(_)) => focus_box(row, rows)
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -2684,9 +2841,15 @@ module View = {
         ),
       ];
     }
-    and split = (~keyword, ~typed, row: Rows.t, scrut: Exp.t, case_rows) => {
+    and split =
+        (~keyword, ~typed, row: Rows.t, scrut: Exp.t, cases, case_rows) => {
       let step = row.step;
       let anchor = Proof.rep_id(step);
+      let set_cases = cases =>
+        switch (Picker.Patches.set_cases(step, cases)) {
+        | Some(patch) => edit_syntax(patch)
+        | None => Ui_effect.Ignore
+        };
       /* The facts a case adds to the split's scope: the case equation or
        * the inductive hypotheses. */
       let outer_facts =
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -2738,6 +2901,17 @@ module View = {
           ]
         };
       let case = (i, (pat: Pat.t, rows)) => {
+        let remove_case =
+          Widgets.button(
+            Icons.trash,
+            _ =>
+              switch (ListUtil.remove_nth(i, cases)) {
+              | Some(cases) => set_cases(cases)
+              | None => Ui_effect.Ignore
+              },
+            ~tooltip="Remove case",
+            ~clss=["subtle-button"],
+          );
         let pattern =
           splice(
             ~step,
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -2774,11 +2948,33 @@ module View = {
         [
           div_c(
             "step-arm-bar",
-            [bar_keyword("case"), pattern] @ note @ lozenge,
+            [bar_keyword("case"), pattern] @ note @ [remove_case] @ lozenge,
           ),
           div_c("step-slot", chain(~unreached, rows)),
         ];
       };
+      /* Any split can take another case. While cases are missing the
+       * button shows without a hover, as what to do next. */
+      let missing =
+        Picker.Patches.cases_missing(
+          Option.value_map(row.entry, ~default=[], ~f=(e: ProofMap.entry) =>
+            e.marks
+          ),
+        );
+      let add_case =
+        Picker.Patches.add_case(step)
+        |> Option.map(~f=patch =>
+             Widgets.button(
+               Node.text("Case ..."),
+               ~tooltip="Add case",
+               ~clss=
+                 ["subtle-button", "add-case-button"]
+                 @ (missing ? ["missing"] : []),
+               _ =>
+               edit_syntax(patch)
+             )
+           )
+        |> Option.to_list;
       /* The scrutinee is edited in place, in the bar that opens the C. */
       let scrut_bar =
         div_c(
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="f34d5f97b1b29f0516da62e2fb317ea7d4e32cda" -->

```diff
@@ -2802,7 +2998,9 @@ module View = {
       [
         div_c(
           "step-section arm",
-          [scrut_bar] @ List.concat(List.mapi(~f=case, case_rows)),
+          [scrut_bar]
+          @ List.concat(List.mapi(~f=case, case_rows))
+          @ add_case,
         ),
       ];
     };
```

</details>

<details open>
<summary><code>src/web/www/style/stepper.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/stepper.css" baseBlob="d532de470150ffd18c2c54479b14f2747c580fa2" -->

```diff
@@ -897,8 +941,24 @@
   padding: 0 0.5em;
 }
 
+.step-section.arm .add-case-button {
+  color: var(--stepper-arm-text);
+  margin-top: 0.3em;
+  width: max-content;
+}
+
+/* While cases are missing it shows without a hover, unlike the other
+ * subtle buttons: it is what to do next. */
+.step-section.arm .add-case-button.missing {
+  opacity: 0.8;
+}
+
+.step-section.arm .add-case-button:hover {
+  opacity: 1;
+}
+
 /* A side condition left collapsed: a dot on the step's line, with its
- * kind's icon. Red while unproven. */
+ * kind's icon. Red while unproven; open, its `?` row holds the exits. */
 .condition-dot {
   width: 15px;
   height: 15px;
```

</details>

## Tests

The exits are tested at two levels. `Test_EditorTransform` applies their patches to a parsed program and reads back the text, including that the patched syntax gets fresh tile ids. `Test_Obligations` runs the checker and checks that each enabled exit writes a proof it accepts, and that the disabled ones give the right reason. The repairs, the case buttons and the strategies each get tests beside the existing stepper tests.

<details>
<summary><code>test/Test_EditorTransform.re</code> · Hand-built obligations for driving the exits' patches.</summary>

<!-- changetour:hunk file="test/Test_EditorTransform.re" summary="Hand-built obligations for driving the exits' patches." baseBlob="0ed8313977171ed1880331788be4088f8b209bce" -->

```diff
@@ -62,6 +62,66 @@ let is_focus_step = (p: Proof.t): bool =>
   | _ => false
   };
 
+/* --- the exits' patches ---------------------------------------------
+ *
+ * `Web.Obligations.Exits` owns the pure patch builders for the exits;
+ * these tests drive them end to end through `apply_patch` and read the
+ * resulting program text. The obligations are built by hand rather than
+ * run through the checker on purpose: ids are per-parse, so a patch must
+ * target ids from the same zipper it is applied to (the checker's
+ * elaborated copy has its own id space — that path is covered by the
+ * model-level tests in Test_Obligations). */
+
+module Exits = Web.Obligations.Exits;
+
+/* An obligation as its exits see one: only `origin` (the incurring step)
+ * and `goal` drive them. */
+let mk_obligation = (~origin: Id.t, ~goal: string): Obligation.t => {
+  origin,
+  kind: Premise,
+  bindings: [],
+  goal: parse_exp(goal),
+  discharge: Pending,
+};
+
+/* An obligation whose goal reuses ids from the program `z`,
+   the way real obligations' goals do (they are slices of the checked
+   program). `<var> != 0`, built around the program's own `var` tile. */
+let find_var = (~name: Var.t, e: Exp.t): Exp.t => {
+  let found = ref(None);
+  let f_exp = (continue, e: Exp.t): Exp.t =>
+    switch (e.term) {
+    | Var(x) when String.equal(x, name) && Option.is_none(found^) =>
+      found := Some(e);
+      e;
+    | _ => continue(e)
+    };
+  let _ = TermBase.Exp.map_term(~f_exp, e);
+  switch (found^) {
+  | Some(e) => e
+  | None => Alcotest.fail("no `" ++ name ++ "` in the program")
+  };
+};
+
+let mk_obligation_reusing =
+    (~origin: Id.t, ~var: Var.t, z: Haz3lcore.Zipper.t): Obligation.t => {
+  let goal =
+    Exp.fresh(
+      BinOp(
+        Poly(NotEquals),
+        find_var(~name=var, zipper_term(z)),
+        Exp.fresh(Atom(Int(Bigint.of_int(0)))),
+      ),
+    );
+  {
+    origin,
+    kind: Premise,
+    bindings: [],
+    goal,
+    discharge: Pending,
+  };
+};
+
 /* Every tile id in the zipper's segment, children included. A tile id
    appearing twice is the shard-mismatch crash in latent form. */
 let rec tile_ids = (seg: Haz3lcore.Segment.t): list(Id.t) =>
```

</details>

<details open>
<summary><code>test/Test_EditorTransform.re</code> · A minimal exits context from a zipper.</summary>

<!-- changetour:hunk file="test/Test_EditorTransform.re" summary="A minimal exits context from a zipper." baseBlob="0ed8313977171ed1880331788be4088f8b209bce" -->

```diff
@@ -109,6 +169,30 @@ let check_no_duplicate_tile_ids = (~msg: string, z: Haz3lcore.Zipper.t) => {
   );
 };
 
+let exits_ctx_of = (z: Haz3lcore.Zipper.t): Exits.ctx => {
+  let term = zipper_term(z);
+  {
+    proof:
+      switch (find_theorem_proof(term)) {
+      | Some(p) => p
+      | None => Alcotest.fail("no proof")
+      },
+    proof_map: ProofMap.empty,
+    program: {
+      info_map: Statics.Map.empty,
+      typing: Ctx.empty,
+    },
+  };
+};
+
+let require_patch =
+    (msg: string, p: option(Haz3lcore.EditorTransform.patch))
+    : Haz3lcore.EditorTransform.patch =>
+  switch (p) {
+  | Some(p) => p
+  | None => Alcotest.fail(msg)
+  };
+
 let serialize = (z: Haz3lcore.Zipper.t): string =>
   Haz3lcore.Printer.of_zipper(~holes="?", z);
 
```

</details>

<details>
<summary><code>test/Test_EditorTransform.re</code> · Have and split patches wrap the right region and mint fresh ids.</summary>

<!-- changetour:hunk file="test/Test_EditorTransform.re" summary="Have and split patches wrap the right region and mint fresh ids." baseBlob="0ed8313977171ed1880331788be4088f8b209bce" -->

```diff
@@ -784,5 +868,204 @@ let tests = (
         );
       },
     ),
+    /* --- exit 1: prove here, via a `have` ----------------------------- */
+    test_case(
+      "have patch wraps the enclosing proof region",
+      `Quick,
+      () => {
+        let z =
+          parse_zipper(
+            "theorem t = 1 + 4 == 5 proof from 1 + 4 do step end; from 5 == 5 do step end in t",
+          );
+        let ctx = exits_ctx_of(z);
+        /* Incurred by the first step; the region is the whole chain. */
+        let origin =
+          switch (find_proofs(is_eval_step, ctx.proof)) {
+          | [first, ..._] => Proof.rep_id(first)
+          | _ => Alcotest.fail("no eval steps")
+          };
+        let patch =
+          require_patch(
+            "have action should be available",
+            Exits.have_patch(~ctx, mk_obligation(~origin, ~goal="2 != 0")),
+          );
+        let out =
+          Haz3lcore.EditorTransform.apply_patch(z, patch) |> serialize;
+        check_contains(~msg="the have keyword landed", out, "have");
+        check_contains(~msg="its proposition is the goal", out, "2 != 0");
+        check_contains(~msg="subproof slot is a hole", out, "proof");
+        check_contains(
+          ~msg="first step preserved",
+          out,
+          "from 1 + 4 do step end",
+        );
+        check_contains(
+          ~msg="second step preserved",
+          out,
+          "from 5 == 5 do step end",
+        );
+        /* Reparse: a Have whose body still holds both steps. */
+        switch (find_theorem_proof(parse_exp(out))) {
+        | Some({term: Have(_, _, sub, body), _}) =>
+          check(
+            bool,
+            "subproof is a hole",
+            true,
+            switch (sub.term) {
+            | EmptyHole => true
+            | _ => false
+            },
+          );
+          check(
+            int,
+            "both steps live in the have's body",
+            2,
+            List.length(find_proofs(is_eval_step, body)),
+          );
+        | Some(other) =>
+          Alcotest.fail(
+            "expected a Have proof, got: "
+            ++ Proof.show_cls(Proof.cls_of_term(other.term))
+            ++ "\nin:\n"
+            ++ out,
+          )
+        | None => Alcotest.fail("no proof after patch: " ++ out)
+        };
+      },
+    ),
+    /* --- exit 2: split on the obligation ----------------------------- */
+    test_case(
+      "split patch wraps the region in a true/false induction",
+      `Quick,
+      () => {
+        let z =
+          parse_zipper(
+            "theorem t = 1 + 4 == 5 proof from 1 + 4 do step end; from 5 == 5 do step end in t",
+          );
+        let ctx = exits_ctx_of(z);
+        let origin =
+          switch (find_proofs(is_eval_step, ctx.proof)) {
+          | [first, ..._] => Proof.rep_id(first)
+          | _ => Alcotest.fail("no eval steps")
+          };
+        let patch =
+          require_patch(
+            "split action should be available",
+            Exits.split_patch(~ctx, mk_obligation(~origin, ~goal="2 != 0")),
+          );
+        let out =
+          Haz3lcore.EditorTransform.apply_patch(z, patch) |> serialize;
+        check_contains(~msg="a case split landed", out, "cases");
+        check_contains(~msg="on the obligation goal", out, "2 != 0");
+        check_contains(~msg="true case", out, "true");
+        check_contains(~msg="false case", out, "false");
+        check_contains(~msg="steps preserved", out, "from 1 + 4 do step end");
+        switch (find_theorem_proof(parse_exp(out))) {
+        | Some({term: Cases(_, cases), _}) =>
+          check(int, "two cases", 2, List.length(cases));
+          switch (cases) {
+          | [(_, true_body), (_, false_body)] =>
+            check(
+              int,
+              "the original chain is the true branch",
+              2,
+              List.length(find_proofs(is_eval_step, true_body)),
+            );
+            check(
+              bool,
+              "the false branch is open",
+              true,
+              Proof.has_hole(false_body),
+            );
+          | _ => ()
+          };
+        | Some(other) =>
+          Alcotest.fail(
+            "expected an Induction proof, got: "
+            ++ Proof.show_cls(Proof.cls_of_term(other.term))
+            ++ "\nin:\n"
+            ++ out,
+          )
+        | None => Alcotest.fail("no proof after patch: " ++ out)
+        };
+      },
+    ),
+    /* --- id hygiene: patched syntax must not duplicate tile ids ------
+     *
+     * In the browser the obligation's goal is a slice of the
+     * checked program, so its exps carry the ids the program's tiles were
+     * parsed from. Embedding that slice verbatim puts one id on two
+     * tiles; `Measured.find_shards` then returns both occurrences' shards
+     * for a single tile and `Highlight.of_tile` dies with
+     *   "shard mismatch: ... label = [\"z\"] ... tile_Shards:2".
+     * The view isn't testable headlessly, but the duplicate is. */
+    test_case(
+      "have patch on a program-sourced goal mints fresh tile ids",
+      `Quick,
+      () => {
+        let z =
+          parse_zipper(
+            "theorem t = forall n: Int -> 8 / n == 8 / n proof from 8 / n do step end in t",
+          );
+        let ctx = exits_ctx_of(z);
+        let origin =
+          switch (find_proofs(is_eval_step, ctx.proof)) {
+          | [first, ..._] => Proof.rep_id(first)
+          | _ => Alcotest.fail("no eval steps")
+          };
+        let patch =
+          require_patch(
+            "have action available",
+            Exits.have_patch(
+              ~ctx,
+              mk_obligation_reusing(~origin, ~var="n", z),
+            ),
+          );
+        let patched = Haz3lcore.EditorTransform.apply_patch(z, patch);
+        check_no_duplicate_tile_ids(
+          ~msg="have patch reused the goal's program ids",
+          patched,
+        );
+        check_contains(
+          ~msg="the have still landed",
+          serialize(patched),
+          "have",
+        );
+      },
+    ),
+    test_case(
+      "split patch on a program-sourced goal mints fresh tile ids",
+      `Quick,
+      () => {
+        let z =
+          parse_zipper(
+            "theorem t = forall n: Int -> 8 / n == 8 / n proof from 8 / n do step end in t",
+          );
+        let ctx = exits_ctx_of(z);
+        let origin =
+          switch (find_proofs(is_eval_step, ctx.proof)) {
+          | [first, ..._] => Proof.rep_id(first)
+          | _ => Alcotest.fail("no eval steps")
+          };
+        let patch =
+          require_patch(
+            "split action available",
+            Exits.split_patch(
+              ~ctx,
+              mk_obligation_reusing(~origin, ~var="n", z),
+            ),
+          );
+        let patched = Haz3lcore.EditorTransform.apply_patch(z, patch);
+        check_no_duplicate_tile_ids(
+          ~msg="split patch reused the goal's program ids",
+          patched,
+        );
+        check_contains(
+          ~msg="the case split still landed",
+          serialize(patched),
+          "cases",
+        );
+      },
+    ),
   ],
 );
```

</details>

<details open>
<summary><code>test/evaluator/Test_Obligations.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Obligations.re" baseBlob="bfad0f4de4afeb4f160f91ba08dd63dd31f580a0" -->

```diff
@@ -4,10 +4,11 @@ open Test_Evaluator_Prelude;
 open Poly;
 
 module Status = Web.Obligations.Status;
+module Exits = Web.Obligations.Exits;
 
 /* A theorem's obligations as its header and side-condition circles show
- * them: the status, with its count of open conditions, and the goals as
- * written.
+ * them: the status, with its count of open conditions, the exits that
+ * discharge a pending one, and the goals as written.
  *
  * Reuses the Test_ProofMap harness like Test_Definedness. */
 
```

</details>

<details>
<summary><code>test/evaluator/Test_Obligations.re</code> · Enabled exits check; disabled ones say why; discharged conditions have none.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Obligations.re" summary="Enabled exits check; disabled ones say why; discharged conditions have none." baseBlob="bfad0f4de4afeb4f160f91ba08dd63dd31f580a0" -->

```diff
@@ -216,9 +217,292 @@ in t|};
   };
 };
 
+/* --- a step's exits ------------------------------------------------- */
+
+/* Availability is computed from the obligation's own data plus the
+ * theorem's syntax, so these tests run the real checker. (The
+ * patch/round-trip side is Test_EditorTransform's: ids are per-parse, so
+ * patches must be applied to the zipper they were built from.) */
+
+let run_with_ctx = (src: string): (ProofMap.t, Proof.t, Exits.ctx) => {
+  let (state, info_map, elab) = src |> parse_exp |> eval_with_proof;
+  let proof = proof_of(elab);
+  let proof_map = EvaluatorState.get_proof_map(state);
+  let typing = ref(Ctx.empty);
+  let _: Exp.t =
+    Exp.map_term(
+      ~f_exp=
+        (continue, e) => {
+          switch (
+            Exp.term_of(e),
+            Statics.Map.lookup_exp(Exp.rep_id(e), info_map),
+          ) {
+          | (Theorem(_), Some(info)) => typing := info.ctx
+          | _ => ()
+          };
+          continue(e);
+        },
+      elab,
+    );
+  (
+    proof_map,
+    proof,
+    {
+      proof,
+      proof_map,
+      program: {
+        info_map,
+        typing: typing^,
+      },
+    },
+  );
+};
+
+let pending_of = (pm, proof): list(Obligation.t) =>
+  ProofMap.obligations_of_proof(pm, proof)
+  |> List.filter(~f=Obligation.is_pending);
+
+let one_pending = (msg, pm, proof): Obligation.t =>
+  switch (pending_of(pm, proof)) {
+  | [ob] => ob
+  | obs =>
+    Alcotest.fail(
+      msg
+      ++ ": expected exactly one pending obligation, got "
+      ++ string_of_int(List.length(obs)),
+    )
+  };
+
+/* The obligation arises inside an induction case and mentions that
+ * case's own binder. */
+let case_scoped_src = {|theorem t = forall n: Int -> 8 / n == 8 / n
+proof induction n | 0 => ? | m => from 8 / m == 8 / m do rewrite refl end end end
+in t|};
+
+let test_exits_at_case_binder = () => {
+  let (pm, proof, ctx) = run_with_ctx(case_scoped_src);
+  let obs = pending_of(pm, proof);
+  let ob =
+    switch (
+      List.find(
+        ~f=(ob: Obligation.t) => Exp.occurs_free_any(["m"], ob.goal),
+        obs,
+      )
+    ) {
+    | Some(ob) => ob
+    | None =>
+      Alcotest.fail(
+        "expected a pending obligation mentioning the case binder `m`, got "
+        ++ string_of_int(List.length(obs)),
+      )
+    };
+  switch (Exits.for_step(~ctx, ob)) {
+  | [prove, split] =>
+    bool_check("prove here is available", true, prove.patch != None);
+    bool_check("split is available", true, split.patch != None);
+  | actions =>
+    Alcotest.fail(
+      "expected two actions, got " ++ string_of_int(List.length(actions)),
+    )
+  };
+  /* And the wrapping region is inside the case, so the emitted `have`'s
+   * proposition can mention `m` at all. */
+  switch (Exits.region_of(~ctx, ob)) {
+  | Some(region) =>
+    bool_check(
+      "the region is the case body, not the whole proof",
+      false,
+      Id.compare(Proof.rep_id(region), Proof.rep_id(proof)) == 0,
+    );
+    bool_check(
+      "and it contains the incurring step",
+      true,
+      Exits.proof_contains(~origin=ob.origin, region),
+    );
+  | None => Alcotest.fail("no wrapping region found for a case obligation")
+  };
+};
+
+/* A discharged obligation has no exits. */
+let test_no_exits_when_discharged = () => {
+  let (pm, proof, ctx) = run_with_ctx(repro);
+  let discharged =
+    ProofMap.obligations_of_proof(pm, proof)
+    |> List.filter(~f=ob => !Obligation.is_pending(ob));
+  bool_check(
+    "the repro has discharged obligations to check",
+    true,
+    List.length(discharged) > 0,
+  );
+  List.iter(
+    ~f=
+      ob =>
+        int_check(
+          "no exits on a discharged obligation",
+          0,
+          List.length(Exits.for_step(~ctx, ob)),
+        ),
+    discharged,
+  );
+};
+
+/* Against a theorem whose proof doesn't hold the incurring step, the
+ * exits are disabled, with a reason, rather than misdirected. */
+let test_exits_disabled_outside_the_theorem = () => {
+  let (pm, proof, _) = run_with_ctx(repro);
+  let ob = one_pending("repro", pm, proof);
+  let ctx: Exits.ctx = {
+    proof: Proof.fresh(EmptyHole),
+    proof_map: ProofMap.empty,
+    program: {
+      info_map: Statics.Map.empty,
+      typing: Ctx.empty,
+    },
+  };
+  switch (Exits.for_step(~ctx, ob)) {
+  | [prove, split] =>
+    bool_check("prove here disabled", true, prove.patch == None);
+    bool_check("split disabled", true, split.patch == None);
+    bool_check(
+      "and says why",
+      true,
+      contains_substring(prove.title, "Unavailable"),
+    );
+  | actions =>
+    Alcotest.fail(
+      "expected two actions, got " ++ string_of_int(List.length(actions)),
+    )
+  };
+};
+
+/* An exit that would break the proof shows disabled. Splitting on a
+ * condition the goal mentions rewrites the goal of the steps below it. */
+let test_split_disabled_when_it_breaks_a_step = () => {
+  let (pm, proof, ctx) =
+    run_with_ctx(
+      "theorem t = forall x: Int -> x == 1 proof have x == 1 proof ? => from x do rewrite have end end; from 1 == 1 do rewrite refl end end in t",
+    );
+  let ob = one_pending("split", pm, proof);
+  switch (Exits.for_step(~ctx, ob)) {
+  | [prove, split] =>
+    bool_check("prove here enabled", true, prove.patch != None);
+    bool_check("split disabled", true, split.patch == None);
+    str_check(
+      "and says why",
+      "Unavailable: it would break a step of the proof",
+      split.title,
+    );
+  | exits => Alcotest.fail(string_of_int(List.length(exits)) ++ " exits")
+  };
+};
+
+/* The marks on a theorem's steps. */
+let marks = (f: Test_StepperView.Fixture.t): list(string) =>
+  Test_StepperView.Fixture.all(f)
+  |> List.concat_map(~f=(row: Web.StepperRows.t) =>
+       switch (row.entry) {
+       | Some(entry) => List.map(~f=ProofMark.show, entry.marks)
+       | None => []
+       }
+     );
+
+/* The exits of a theorem stepped in the editor, as its view gets them. */
+let exits_ctx = (f: Test_StepperView.Fixture.t): Exits.ctx => {
+  proof: f.theorem.proof,
+  proof_map: f.cell.theorems.proof_map,
+  program: f.theorem.program,
+};
+
+/* Every exit enabled writes a proof the checker marks nowhere. `f` is
+ * possibly divergent, so a split on `f(y) != 0` is refused. */
+let test_exits_write_unmarked_proofs = () =>
+  List.iter(
+    ~f=
+      src => {
+        let w = Test_StepperView.Writing.mk(src);
+        List.iter(
+          ~f=
+            ob =>
+              List.iter(
+                ~f=
+                  (exit: Exits.t) =>
+                    switch (exit.patch) {
+                    | Some(patch) =>
+                      Alcotest.check(
+                        Alcotest.(list(string)),
+                        exit.label
+                        ++ " on "
+                        ++ Test_ProofMap.print_exp(ob.goal),
+                        [],
+                        marks(Test_StepperView.Writing.write(w, patch).f),
+                      )
+                    | None => ()
+                    },
+                Exits.for_step(~ctx=exits_ctx(w.f), ob),
+              ),
+          pending_of(w.f.cell.theorems.proof_map, w.f.theorem.proof),
+        );
+      },
+    [
+      "let f = fun n -> if n <= 0 then 1 else f(n - 1) in theorem t = forall y: Int -> 8 / f(y) + 0 == 8 / f(y) proof from 8 / f(y) + 0 do algebra 8 / f(y) end end in t",
+      "theorem t = forall z: Int -> 8 / z == 8 / z proof rewrite refl end in t",
+    ],
+  );
+
+/* Exits are checked against the proof's check, so a proof not yet
+ * checked offers none. */
+let test_exits_wait_for_the_check = () => {
+  let (pm, proof, ctx) = run_with_ctx(repro);
+  let ob = one_pending("repro", pm, proof);
+  switch (
+    Exits.for_step(
+      ~ctx={
+        ...ctx,
+        proof_map: ProofMap.empty,
+      },
+      ob,
+    )
+  ) {
+  | [prove, split] =>
+    bool_check("prove here disabled", true, prove.patch == None);
+    bool_check("split disabled", true, split.patch == None);
+  | exits => Alcotest.fail(string_of_int(List.length(exits)) ++ " exits")
+  };
+};
+
 let tests = (
   "Obligations",
   [
+    test_case(
+      "every exit enabled writes a proof the checker accepts",
+      `Quick,
+      test_exits_write_unmarked_proofs,
+    ),
+    test_case(
+      "a proof not yet checked has no exits enabled",
+      `Quick,
+      test_exits_wait_for_the_check,
+    ),
+    test_case(
+      "an exit that would break a step is disabled, with a reason",
+      `Quick,
+      test_split_disabled_when_it_breaks_a_step,
+    ),
+    test_case(
+      "the exits at an induction case wrap the case's body",
+      `Quick,
+      test_exits_at_case_binder,
+    ),
+    test_case(
+      "a discharged obligation has no exits",
+      `Quick,
+      test_no_exits_when_discharged,
+    ),
+    test_case(
+      "exits outside the theorem are disabled, with a reason",
+      `Quick,
+      test_exits_disabled_outside_the_theorem,
+    ),
     test_case(
       "the header reads proven, proven* or incomplete with a count",
       `Quick,
```

</details>

<details open>
<summary><code>test/Test_ProofLayout.re</code></summary>

<!-- changetour:hunk file="test/Test_ProofLayout.re" baseBlob="4c7a62f575d940cc588cb768235d8e14a8872c5e" -->

```diff
@@ -800,6 +800,7 @@ module Edit = {
 module KeepText = {
   module Patches = Web.StepperPicker.Patches;
   module Terms = Web.StepperPicker.Terms;
+  module Exits = Web.Obligations.Exits;
   module Rewrite = Haz3lcore.EditorTransform.Rewrite;
   let serialize = Edit.serialize;
   let zipper_term = Edit.zipper_term;
```

</details>

<details>
<summary><code>test/Test_ProofLayout.re</code> · Adding a case and writing a strategy keep the text around them.</summary>

<!-- changetour:hunk file="test/Test_ProofLayout.re" summary="Adding a case and writing a strategy keep the text around them." baseBlob="4c7a62f575d940cc588cb768235d8e14a8872c5e" -->

```diff
@@ -1027,6 +1028,36 @@ in t|};
         Patches.remove(Util.ListUtil.last(case(1, z)))
       )
     ),
+    test_case("Case adds a case and keeps the others as written", `Quick, () =>
+      check_write(
+        ~expected=
+          Edit.replace_first(
+            ~before="  # last #\n  end",
+            ~after="  # last #\n  | ? => ?\n  end",
+            program,
+          ),
+        z =>
+        switch (Patches.add_case(induction(z))) {
+        | Some(patch) => patch
+        | None => Alcotest.fail("no case to add")
+        }
+      )
+    ),
+    test_case(
+      "a strategy written in place of a hole keeps the text around it",
+      `Quick,
+      () =>
+      check_write(
+        ~src="theorem t = 1 == 1 proof  # todo #\n  ?\nin t",
+        ~expected=
+          "theorem t = 1 == 1 proof  # todo #\n  induction ? end\nin t",
+        z =>
+        Patches.write(
+          row(Hole, Edit.proof_of("t", zipper_term(z))),
+          Proof.fresh(Terms.induction(~exp=Exp.fresh(EmptyHole))),
+        )
+      )
+    ),
     test_case("a second step turns a one-line proof into a block", `Quick, () =>
       check_write(
         ~src="theorem t = 1 == 1 proof  step # done # in t",
```

</details>

<details open>
<summary><code>test/Test_ProofLayout.re</code></summary>

<!-- changetour:hunk file="test/Test_ProofLayout.re" baseBlob="4c7a62f575d940cc588cb768235d8e14a8872c5e" -->

```diff
@@ -1074,6 +1105,19 @@ in t|};
         },
       )
     ),
+    test_case("a rebuilt node keeps its steps' literal spellings", `Quick, () =>
+      check_write(
+        ~src=
+          "theorem t = forall b: Bool -> 1 == 1 proof\n  induction b\n  | true => from 007 + 1 do step end\n  end\nin t",
+        ~expected=
+          "theorem t = forall b: Bool -> 1 == 1 proof\n  induction b\n  | true => from 007 + 1 do step end\n  | ? => ?\n  end\nin t",
+        z =>
+        switch (Patches.add_case(Edit.proof_of("t", zipper_term(z)))) {
+        | Some(patch) => patch
+        | None => Alcotest.fail("no case to add")
+        }
+      )
+    ),
     test_case(
       "the caret stays by the text it was at",
       `Quick,
```

</details>

<details>
<summary><code>test/Test_ProofLayout.re</code> · The exits keep the proof's text and comments.</summary>

<!-- changetour:hunk file="test/Test_ProofLayout.re" summary="The exits keep the proof's text and comments." baseBlob="4c7a62f575d940cc588cb768235d8e14a8872c5e" -->

```diff
@@ -1118,11 +1162,77 @@ in t|};
       },
     ),
   ];
+
+  // Side-condition exits
+
+  module ET = Test_EditorTransform;
+
+  let exits_program = {|let f = fun n ->
+  # the body #
+  8  /  n
+in
+theorem t = forall n: Int ->  # any n #
+  8 / n == 8 / n proof
+  # first #
+  from 8 / n do step end;  # one #
+  step
+in t|};
+
+  let first_eval_origin = z =>
+    switch (ET.find_proofs(ET.is_eval_step, ET.exits_ctx_of(z).proof)) {
+    | [first, ..._] => Proof.rep_id(first)
+    | [] => Alcotest.fail("no eval steps")
+    };
+
+  let exit_tests = [
+    test_case("the have exit wraps the steps and keeps their text", `Quick, () =>
+      check_write(
+        ~src=exits_program,
+        ~expected=
+          Edit.replace_first(
+            ~before=
+              "proof\n  # first #\n  from 8 / n do step end;  # one #\n  step\n",
+            ~after=
+              "proof\n  have n != 0 proof ? =>\n    # first #\n    from 8 / n do step end;  # one #\n    step\n",
+            exits_program,
+          ),
+        z =>
+        ET.require_patch(
+          "have",
+          Exits.have_patch(
+            ~ctx=ET.exits_ctx_of(z),
+            ET.mk_obligation(~origin=first_eval_origin(z), ~goal="n != 0"),
+          ),
+        )
+      )
+    ),
+    test_case(
+      "the split exit wraps the steps and keeps their text", `Quick, () =>
+      check_write(
+        ~src=exits_program,
+        ~expected=
+          Edit.replace_first(
+            ~before="  from 8 / n do step end;  # one #\n  step\n",
+            ~after=
+              "  cases n != 0\n  | true =>\n    from 8 / n do step end;  # one #\n    step\n  | false => ?\n  end\n",
+            exits_program,
+          ),
+        z =>
+        ET.require_patch(
+          "split",
+          Exits.split_patch(
+            ~ctx=ET.exits_ctx_of(z),
+            ET.mk_obligation(~origin=first_eval_origin(z), ~goal="n != 0"),
+          ),
+        )
+      )
+    ),
+  ];
 };
 
 let tests = [
   ("ProofLayout.Forms", form_tests),
   ("ProofLayout.Examples", examples_tests),
   ("ProofLayout.Edits", Edit.tests),
-  ("ProofLayout.KeepText", KeepText.tests),
+  ("ProofLayout.KeepText", KeepText.tests @ KeepText.exit_tests),
 ];
```

</details>

<details open>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="108e5bd3fcdc57881b06e8a65d45e7fc0240c7a2" -->

```diff
@@ -403,7 +403,7 @@ module Walk = {
       },
     ),
     test_case(
-      "a step that doesn't apply is broken",
+      "a step that doesn't apply is broken, and offers its repairs",
       `Quick,
       () => {
         let f =
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · Which broken steps can be flipped, and what the popup offers.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="Which broken steps can be flipped, and what the popup offers." baseBlob="108e5bd3fcdc57881b06e8a65d45e7fc0240c7a2" -->

```diff
@@ -422,6 +422,73 @@ module Walk = {
             ),
           )
         };
+        let flips = (f: Fixture.t, row: Rows.t) =>
+          Picker.Patches.flip_direction(
+            ~statics=Picker.Goal.statics(Fixture.goal(f, row)),
+            ~proof_map=f.cell.theorems.proof_map,
+            row.step,
+          )
+          != None;
+        check(bool, "it can be flipped", true, flips(f, row));
+        let f =
+          Fixture.mk(
+            "theorem t = 1 + 4 == 5 proof from 1 + 4 == 5 do rewrite refl end end in t",
+          );
+        check(
+          bool,
+          "reflexivity, the same both ways, can't",
+          false,
+          flips(f, first(f.rows)),
+        );
+      },
+    ),
+    test_case(
+      "a broken step's popup offers only repairs its line doesn't have",
+      `Quick,
+      () => {
+        /* The line already deletes the step, so the popup doesn't. */
+        let repairs = (src, pick) => {
+          let f = Fixture.mk(src);
+          let row = pick(f.rows);
+          List.length(
+            Stepper.View.Row.repairs(
+              ~settings=Web.Globals.Model.init().settings.core,
+              ~edit_syntax=_ => Ui_effect.Ignore,
+              ~goal=Some(Fixture.goal(f, row)),
+              ~proof_map=f.cell.theorems.proof_map,
+              Rows.Status.of_row(row),
+              row.step,
+            ),
+          );
+        };
+        check(
+          int,
+          "an equality that applies the other way: trying that",
+          1,
+          repairs(
+            "theorem t = forall x: Int -> x == 1 ==> 1 + 1 == 2 proof assume h = x == 1 => from 1 do rewrite h end end in t",
+            rows =>
+            first(body(first(rows)))
+          ),
+        );
+        check(
+          int,
+          "reflexivity that doesn't apply: nothing",
+          0,
+          repairs(
+            "theorem t = 1 + 4 == 5 proof from 1 + 4 == 5 do rewrite refl end end in t",
+            first,
+          ),
+        );
+        check(
+          int,
+          "an induction missing a case: adding one",
+          1,
+          repairs(
+            "theorem t = forall xs: [Int] -> xs @ [] == xs proof induction xs | [] => ? end in t",
+            first,
+          ),
+        );
       },
     ),
     test_case(
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · A split can always take a case, and says when it needs one.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="A split can always take a case, and says when it needs one." baseBlob="108e5bd3fcdc57881b06e8a65d45e7fc0240c7a2" -->

```diff
@@ -457,6 +524,58 @@ module Walk = {
         );
       },
     ),
+    test_case(
+      "an induction can always take another case, and says when it needs one",
+      `Quick,
+      () => {
+        /* (offers a case, says cases are missing) */
+        let case = src => {
+          let f = Fixture.mk(src);
+          let row = first(f.rows);
+          (
+            Picker.Patches.add_case(row.step) != None,
+            Picker.Patches.cases_missing(
+              Option.value_map(row.entry, ~default=[], ~f=(e: ProofMap.entry) =>
+                e.marks
+              ),
+            ),
+          );
+        };
+        let pair = pair(bool, bool);
+        check(
+          pair,
+          "one case of two",
+          (true, true),
+          case(
+            "theorem t = forall b: Bool -> b || !b proof induction b | true => ? end in t",
+          ),
+        );
+        check(
+          pair,
+          "both",
+          (true, false),
+          case(
+            "theorem t = forall b: Bool -> b || !b proof induction b | true => ? | false => ? end in t",
+          ),
+        );
+        check(
+          pair,
+          "a scrutinee whose type is unknown",
+          (true, true),
+          case(
+            "theorem t = forall xs -> xs @ [] == xs proof induction xs end in t",
+          ),
+        );
+        check(
+          pair,
+          "not a split",
+          (false, false),
+          case(
+            "theorem t = 1 + 4 == 5 proof from 1 + 4 == 5 do rewrite refl end end in t",
+          ),
+        );
+      },
+    ),
     test_case(
       "a split takes its goal over, so nothing follows it in the chain",
       `Quick,
```

</details>

<details open>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="108e5bd3fcdc57881b06e8a65d45e7fc0240c7a2" -->

```diff
@@ -1243,6 +1362,21 @@ module Picking = {
 
   let ghost_t = option(triple(string, string, string));
 
+  let labels = (strategies: list(Picker.Strategies.strategy)) =>
+    List.map(~f=(s: Picker.Strategies.strategy) => s.label, strategies);
+
+  /* What the strategy labelled `label` writes. */
+  let writes = (strategies: list(Picker.Strategies.strategy), label) =>
+    switch (
+      List.find(
+        ~f=(s: Picker.Strategies.strategy) => s.label == label,
+        strategies,
+      )
+    ) {
+    | Some(s) => written(Proof.fresh(s.writes))
+    | None => Alcotest.fail("no " ++ label ++ " strategy")
+    };
+
   let equation = "theorem t = 1 + 2 + 3 == 6 proof ? in t";
   let implication = "theorem t = forall x -> x == 2 ==> x + 1 == 3 proof ? in t";
 
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · Which strategies are offered, in what order, and what each writes.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="Which strategies are offered, in what order, and what each writes." baseBlob="108e5bd3fcdc57881b06e8a65d45e7fc0240c7a2" -->

```diff
@@ -1320,6 +1454,149 @@ module Picking = {
         );
       },
     ),
+    test_case(
+      "the goal's own introduction comes first: Assume for an implication",
+      `Quick,
+      () => {
+        let goal = root_goal(implication);
+        let intros = Picker.Strategies.intros(goal);
+        check(list(string), "intros", ["Assume"], labels(intros));
+        check(
+          string,
+          "the antecedent to assume",
+          "assume h = x == 2 => ?",
+          writes(intros, "Assume"),
+        );
+        check(
+          list(string),
+          "an equation has none",
+          [],
+          labels(Picker.Strategies.intros(root_goal(equation))),
+        );
+        check(
+          list(string),
+          "an implication in parentheses",
+          ["Assume"],
+          labels(
+            Picker.Strategies.intros(
+              root_goal(
+                "theorem t = forall x -> (x == 2 ==> x + 1 == 3) proof ? in t",
+              ),
+            ),
+          ),
+        );
+      },
+    ),
+    test_case(
+      "Assume writes the antecedent and names its fact `h`, or the first of `h1`, `h2`, ... not in scope",
+      `Quick,
+      () => {
+        let assume_in = (src, pick) => {
+          let f = Fixture.mk(src);
+          writes(
+            Picker.Strategies.intros(Fixture.goal(f, pick(f.rows))),
+            "Assume",
+          );
+        };
+        check(
+          string,
+          "a fact named h",
+          "assume h1 = x == 2 => ?",
+          assume_in(
+            "theorem t = forall x -> x == 1 ==> x == 2 ==> x == 2 proof assume h = x == 1 => ? in t",
+            rows =>
+            first(body(first(rows)))
+          ),
+        );
+        check(
+          string,
+          "facts named h and h1",
+          "assume h2 = x == 3 => ?",
+          assume_in(
+            "theorem t = forall x -> x == 1 ==> x == 2 ==> x == 3 ==> x == 3 proof assume h = x == 1 => assume h1 = x == 2 => ? in t",
+            rows =>
+            first(body(first(body(first(rows)))))
+          ),
+        );
+        check(
+          string,
+          "a variable named h",
+          "assume h1 = h == 1 => ?",
+          writes(
+            Picker.Strategies.intros(
+              root_goal(
+                "theorem t = forall h -> h == 1 ==> h == 1 proof ? in t",
+              ),
+            ),
+            "Assume",
+          ),
+        );
+      },
+    ),
+    test_case(
+      "then the strategies any goal can use, each saying what it writes",
+      `Quick,
+      () => {
+        let general = Picker.Strategies.general();
+        check(
+          list(string),
+          "strategies",
+          ["Induction", "Cases", "Have", "Generalize", "Revert"],
+          labels(general),
+        );
+        check(
+          list(string),
+          "without a tooltip",
+          [],
+          general
+          @ Picker.Strategies.intros(root_goal(implication))
+          |> List.filter(~f=(s: Picker.Strategies.strategy) =>
+               s.tooltip == ""
+             )
+          |> labels,
+        );
+      },
+    ),
+    test_case(
+      "every strategy writes its form with holes to fill in",
+      `Quick,
+      () => {
+        let general = Picker.Strategies.general();
+        check(
+          list(string),
+          "writes",
+          [
+            "induction ? end",
+            "cases ? end",
+            "have ? proof ? => ?",
+            "generalize ? => ?",
+            "revert ? => ?",
+          ],
+          List.map(~f=writes(general), labels(general)),
+        );
+      },
+    ),
+    test_case(
+      "Forall is offered on a forall goal",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            "theorem t = forall x: Int -> x > 0 ==> (forall y: Int -> y == y) proof assume h = x > 0 => ? in t",
+          );
+        let goal = Fixture.goal(f, first(body(first(f.rows))));
+        check(
+          bool,
+          "Forall",
+          true,
+          List.mem(
+            labels(Picker.Strategies.intros(goal)),
+            "Forall",
+            ~equal=String.equal,
+          ),
+        );
+      },
+    ),
     test_case(
       "with no eval step left, the ghost is reflexivity inside the goal",
       `Quick,
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code> · An introduction is offered only where the checker accepts it.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" summary="An introduction is offered only where the checker accepts it." baseBlob="108e5bd3fcdc57881b06e8a65d45e7fc0240c7a2" -->

```diff
@@ -4097,6 +4374,45 @@ module Offers = {
         );
       },
     ),
+    test_case(
+      "an introduction is offered only where the checker, reading the program's statics, accepts it",
+      `Quick,
+      () => {
+        let w = Writing.mk(adders);
+        let goal = Fixture.goal(w.f, Writing.box_row(w.f));
+        check(string, "the goal", "add(x) == add2(x)", print(goal.written));
+        check(
+          list(string),
+          "nothing types the sides as functions",
+          [],
+          Picking.labels(Picker.Strategies.intros(goal)),
+        );
+        List.iter(
+          ~f=
+            src => {
+              let w = Writing.mk(src);
+              let goal = Fixture.goal(w.f, Writing.box_row(w.f));
+              List.iter(
+                ~f=
+                  (s: Picker.Strategies.strategy) =>
+                    check(
+                      list(string),
+                      s.label,
+                      [],
+                      marks_after(w, Proof.fresh(s.writes)),
+                    ),
+                Picker.Strategies.intros(goal),
+              );
+            },
+          [
+            adders,
+            "theorem t = (fun x -> x + 1) == (fun x -> 1 + x) proof ? in t",
+            "theorem t = forall x -> x == 2 ==> x + 1 == 3 proof ? in t",
+            "theorem t = forall x: Int -> x > 0 ==> (forall y: Int -> y == y) proof assume h = x > 0 => ? in t",
+          ],
+        );
+      },
+    ),
   ];
 };
 
```

</details>

## Miscellaneous <!-- collapsed -->

A cell's stepper passes no exits. Tests that switched to the Step tab to leave Write now switch to Strategy.

<details>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="8e9cb1472e12469d9fdd19c2ea2c15af9a5e83d3" -->

```diff
@@ -882,6 +882,7 @@ module View = {
           },
           ~info_map=CodeEditable.Model.get_statics(cell.editor).info_map,
           ~proof_map=cell.proof_map,
+          ~exits=_ => [],
           CellStepper.proof(cell),
           cell.stepper,
         );
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="108e5bd3fcdc57881b06e8a65d45e7fc0240c7a2" -->

```diff
@@ -887,7 +1006,7 @@ module State = {
       () => {
         let f = Fixture.mk("theorem t = 1 + 2 == 3 proof ? in t");
         let row = first(f.rows);
-        let f = Fixture.act(f, (row.key, Tab(Step)));
+        let f = Fixture.act(f, (row.key, Tab(Strategy)));
         let changed = {
           ...row,
           goal: Some(parse_exp("2 + 2 == 4")),
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="108e5bd3fcdc57881b06e8a65d45e7fc0240c7a2" -->

```diff
@@ -911,7 +1030,7 @@ module State = {
             bool,
             "the box keeps its tab",
             true,
-            tab(local) == Some(Step),
+            tab(local) == Some(Strategy),
           );
         | None => Alcotest.fail("the row lost its state")
         };
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="108e5bd3fcdc57881b06e8a65d45e7fc0240c7a2" -->

```diff
@@ -924,7 +1043,7 @@ module State = {
         let f = Fixture.mk(Settings_change.src);
         let row = first(f.rows);
         let applied = Settings_change.applied(Fixture.goal(f, row));
-        let f = Fixture.act(f, (row.key, Tab(Step)));
+        let f = Fixture.act(f, (row.key, Tab(Strategy)));
         let f =
           Fixture.act(
             f,
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="108e5bd3fcdc57881b06e8a65d45e7fc0240c7a2" -->

```diff
@@ -966,7 +1085,7 @@ module State = {
             bool,
             "the box keeps its tab",
             true,
-            tab(local) == Some(Step),
+            tab(local) == Some(Strategy),
           );
         | None => Alcotest.fail("the row lost its state")
         };
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="108e5bd3fcdc57881b06e8a65d45e7fc0240c7a2" -->

```diff
@@ -1480,7 +1757,7 @@ module Regressions = {
 
   let tests = [
     test_case(
-      "Step drops a selection of part of the goal, and Write keeps it",
+      "Step and Proof strategy drop a selection of part of the goal, and Write keeps it",
       `Quick,
       () => {
         let f = Fixture.mk("theorem t = 2 * (1 + 1) == 4 proof ? in t");
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="108e5bd3fcdc57881b06e8a65d45e7fc0240c7a2" -->

```diff
@@ -1495,8 +1772,8 @@ module Regressions = {
           Option.map(~f=print, Picker.Goal.selected(Fixture.goal(f, row)));
         let f = Fixture.act(f, (row.key, Tab(Write)));
         check(option(string), "Write", Some("(1 + 1)"), selected(f));
-        let f = Fixture.act(f, (row.key, Tab(Step)));
-        check(option(string), "Step", None, selected(f));
+        let f = Fixture.act(f, (row.key, Tab(Strategy)));
+        check(option(string), "Proof strategy", None, selected(f));
       },
     ),
     test_case(
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="108e5bd3fcdc57881b06e8a65d45e7fc0240c7a2" -->

```diff
@@ -3346,7 +3623,7 @@ module Scrolling = {
             ((label, action)) =>
               check(bool, label, true, not_always(update(action))),
           [
-            ("Tab", Stepper.Update.Tab(Step)),
+            ("Tab", Stepper.Update.Tab(Strategy)),
             ("Choose", Choose(Some(0))),
             ("SearchSlice", SearchSlice(0)),
             ("Complete", Complete("refl")),
```

</details>
