---
schemaVersion: 1
prNumber: 3004
prOwner: hazelgrove
prRepo: hazel
baseSha: c98c8b51893db3d7cd40802b1241922fe40eb881
headSha: 1f0237924582cf4c05f3befb2912cf86560a3ab3
---

# Algebra

`algebra e end` replaces the goal, or the focused part, with `e`, once Algebrite confirms the two are equal. The check is narrow on purpose: Int and Nat polynomial arithmetic over variables of that type, and anything else, Float included, is refused rather than trusted. Algebrite loads in the worker the first time a step needs it, and the step search learns to propose `algebra` steps too.

## The algebra step and its check

`AlgebriteStep` is a new rewrite step: the checker replaces the goal with the replacement, like any rewrite, after `Algebrite.check` accepts the pair. The check refuses Float terms first, because the field laws don't hold for IEEE floats. It then refuses a goal that mentions a `fun`'s parameter, which may stand for an unfinished computation where `x - x == 0` fails.

<details open>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="40b25c1565542da3595ec92454c7dee8a6f7bb31" -->

```diff
@@ -179,6 +179,9 @@ and proof_term('a) =
       equality: exp_t('a),
       instantiation: option((exp_t('a), exp_t('a))),
     })
+  /* `algebra <replacement> end`: replace the goal with an expression the
+   * CAS finds equal to it. */
+  | AlgebriteStep(exp_t('a))
   /* `step`: one evaluation step at the root, a rewrite whose replacement
    * is computed. The checker takes the step function as a parameter. */
   | EvalStep
```

</details>

<details open>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="7740378fdcbfbd62c802e220515abe164b64c4bd" -->

```diff
@@ -912,6 +1077,13 @@ let rec check =
         ~instantiation,
       ),
     )
+  | AlgebriteStep(replacement) =>
+    check_rewrite(
+      ~ctx,
+      ~id,
+      incoming,
+      Algebrite.check(~step, ~statics, ~ctx, ~origin=id, ~replacement),
+    )
   | EvalStep =>
     check_rewrite(
       ~ctx,
```

</details>

`verify` only trusts Algebrite on a fragment where its answer is right. It prints both sides as Int polynomials, or failing that as Nat ones, after substituting definitions. A Nat expression built from literals, `+`, `*` and literal powers has the value of the same polynomial over Int, so the Int answer carries over; Nat subtraction truncates and stays out. Variables are renamed so that `i` and `e` aren't read as the imaginary unit and Euler's number. Anything outside the fragment is `Unverified`, and the step fails rather than leaving its equation as an obligation. Only the domain conditions of both sides become obligations.

<details open>
<summary><code>src/language/proof/ProofCheck.re</code> · Algebrite.verify prints both sides into the fragment it trusts; check refuses Float and unevaluated parameters first.</summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" highlights="new:687-765" summary="Algebrite.verify prints both sides into the fragment it trusts; check refuses Float and unevaluated parameters first." baseBlob="7740378fdcbfbd62c802e220515abe164b64c4bd" -->

```diff
@@ -662,6 +662,171 @@ module Axiom = {
   };
 };
 
+/* `algebra <replacement> end`: replace the goal with an expression the
+ * CAS finds equal to it. The CAS's field laws are false for IEEE floats,
+ * so a Float-typed rewrite is refused. It reasons in a field, so both
+ * sides' domain conditions are its obligations.
+ *
+ * The CAS verifies the equation only for Int arithmetic it is right
+ * about: Int literals, +, −, ×, unary −, and ** with a literal exponent
+ * ≥ 0, over variables known to be Int. It verifies Nat literals, +, × and
+ * ** over variables known to be Nat the same way: such an expression has
+ * the value of the same polynomial over Int, and polynomials equal on
+ * every Nat are equal. Nat subtraction truncates, so it stays out.
+ * Definitions are substituted first,
+ * so one whose value is a literal counts as that literal, and one whose
+ * value is an error or a function leaves the fragment. A step the CAS
+ * finds wrong is refused, and so is any step it can't verify: the step
+ * fails rather than leaving its equation as an obligation. */
+module Algebrite = {
+  type verdict =
+    | Equal
+    | Differ
+    | Unverified;
+
+  let verify =
+      (~statics: ProofStatics.t, ~ctx: SemanticCtx.t, goal, replacement)
+      : verdict => {
+    /* By the statics at this occurrence, or else by the checker's binder
+     * for it: the statics type a proof's `forall x =>` binder `Unknown`,
+     * where the checker binds it at the goal's type. */
+    let has_cls = (cls: Atom.cls, x: Exp.t, name: Var.t): bool => {
+      let binder_typ = () =>
+        Ctx.lookup_var(SemanticCtx.get_ctx(ctx), name)
+        |> Option.map(~f=(entry: Ctx.var_entry) =>
+             Typ.term_of(Typ.normalize(Ctx.empty, entry.typ))
+           );
+      switch (Option.map(~f=Typ.term_of, statics.typ(Exp.rep_id(x)))) {
+      | Some(Unknown(_))
+      | None => Poly.equal(binder_typ(), Some(Atom(cls)))
+      | Some(ty) => Poly.equal(ty, Atom(cls))
+      };
+    };
+    /* Variables are renamed, since Algebrite reads `i` as the imaginary
+     * unit and `e` as Euler's number. */
+    let names = ref([]);
+    let rename = name =>
+      switch (List.Assoc.find(names^, name, ~equal=String.equal)) {
+      | Some(renamed) => renamed
+      | None =>
+        let renamed = "hzv" ++ string_of_int(List.length(names^));
+        names := [(name, renamed), ...names^];
+        renamed;
+      };
+    /* `cls` is Int or Nat. Every operator and operand has to be of it: a
+     * Nat variable under an Int `+` is ill-typed and doesn't evaluate. */
+    let rec print = (cls: Atom.cls, e: Exp.t): option(string) => {
+      open OptUtil.Syntax;
+      let binary = (a, op, b) => {
+        let* a = print(cls, a);
+        let+ b = print(cls, b);
+        "(" ++ a ++ ")" ++ op ++ "(" ++ b ++ ")";
+      };
+      switch (cls, Exp.term_of(e)) {
+      | (Int, Atom(Int(n)))
+      | (Nat, Atom(Nat(n))) => Some("(" ++ Bigint.to_string(n) ++ ")")
+      | (_, Var(x)) when has_cls(cls, e, x) => Some(rename(x))
+      | (_, Parens(e) | Asc(e, _)) => print(cls, e)
+      | (Int, UnOp(Int(Minus), e)) =>
+        print(cls, e) |> Option.map(~f=e => "-(" ++ e ++ ")")
+      | (Int, BinOp(Int(Plus), a, b))
+      | (Nat, BinOp(Nat(Plus), a, b)) => binary(a, "+", b)
+      | (Int, BinOp(Int(Minus), a, b)) => binary(a, "-", b)
+      | (Int, BinOp(Int(Times), a, b))
+      | (Nat, BinOp(Nat(Times), a, b)) => binary(a, "*", b)
+      | (Int, BinOp(Int(Power), a, {term: Atom(Int(n)), _} as b))
+          when Bigint.(>=)(n, Bigint.zero) =>
+        binary(a, "^", b)
+      | (Nat, BinOp(Nat(Power), a, {term: Atom(Nat(_)), _} as b)) =>
+        binary(a, "^", b)
+      | _ => None
+      };
+    };
+    let substituted = Substitution.in_exp(SemanticCtx.get_env(ctx));
+    let printed = (cls: Atom.cls) =>
+      OptUtil.zip(
+        print(cls, substituted(goal)),
+        print(cls, substituted(replacement)),
+      );
+    let sides =
+      switch (printed(Int)) {
+      | Some(_) as sides => sides
+      | None => printed(Nat)
+      };
+    switch (sides) {
+    | Some((l, r)) =>
+      switch (Cas.run^("simplify((" ++ l ++ ")-(" ++ r ++ "))")) {
+      | Some("0") => Equal
+      | Some(_) => Differ
+      | None => Unverified
+      }
+    | _ => Unverified
+    };
+  };
+
+  let check =
+      (
+        ~step: step_fn,
+        ~statics: ProofStatics.t,
+        ~ctx: SemanticCtx.t,
+        ~origin: Id.t,
+        ~replacement: Exp.t,
+        goal: Exp.t,
+      )
+      : result((step_result, list(Obligation.t)), ProofMark.t) => {
+    /* The statics first, with a syntactic fallback (a float literal or
+     * float arithmetic at the head) for expressions the statics didn't
+     * reach. */
+    let is_float = (e: Exp.t): bool => {
+      let rec float_head = (e: Exp.t): bool =>
+        switch (e |> Exp.term_of) {
+        | Parens(e1)
+        | Projector(_, e1) => float_head(e1)
+        | Atom(Float(_)) => true
+        | UnOp(Float(_), _) => true
+        | BinOp(Float(Plus | Minus | Times | Power | Divide), _, _) => true
+        | _ => false
+        };
+      switch (statics.typ(Exp.rep_id(e))) {
+      | Some(ty) =>
+        switch (Typ.term_of(ty)) {
+        | Atom(Float) => true
+        | Unknown(_) => float_head(e)
+        | _ => false
+        }
+      | None => float_head(e)
+      };
+    };
+    let obligation = Discharge.obligation(~step, ~ctx, ~origin);
+    let domain_conditions = () =>
+      DomainConditions.dedup(
+        DomainConditions.scan(goal) @ DomainConditions.scan(replacement),
+      )
+      |> List.map(~f=obligation(~kind=Definedness));
+    let rewritten = rewritten(Exp.replace_all_ids(replacement));
+    let unevaluated =
+      switch (SemanticCtx.unevaluated_in(ctx, goal)) {
+      | Some(_) as found => found
+      | None => SemanticCtx.unevaluated_in(ctx, replacement)
+      };
+    if (is_float(goal) || is_float(replacement)) {
+      Error(ProofMark.FloatAlgebrite);
+    } else if (Option.is_some(unevaluated)) {
+      Error(
+        ProofMark.AlgebraUnevaluated({
+          var: Option.value(unevaluated, ~default=""),
+        }),
+      );
+    } else {
+      switch (verify(~statics, ~ctx, goal, replacement)) {
+      | Equal => Ok((rewritten, domain_conditions()))
+      | Differ => Error(ProofMark.AlgebraDiffers)
+      | Unverified => Error(ProofMark.AlgebraUnverified)
+      };
+    };
+  };
+};
+
 /* Full β: a redex contracts whatever its argument is, a diverging or
  * unfinished one included, since there is no function extensionality to
  * make that unsound (a `fun`'s parameter is never taken to be a value:
```

</details>

<details open>
<summary><code>src/language/proof/ProofMark.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofMark.re" baseBlob="8fa934a643e23e3ad2e1e62a16f3ecdf2688f9b2" -->

```diff
@@ -60,6 +60,20 @@ type t =
       equality: string,
       var: string,
     })
+  /* Algebrite: Float-typed rewrites are refused, because the CAS's field
+   * laws are false for IEEE floats. */
+  | FloatAlgebrite
+  /* Algebrite: the goal mentions a function's parameter under the `fun`
+   * that binds it, which may stand for an unfinished computation
+   * (`SemanticCtx.unevaluated`). The CAS's laws hold only for values:
+   * `x - x == 0` is false when `x` diverges. */
+  | AlgebraUnevaluated({var: string})
+  /* Algebrite: the CAS finds the goal and the replacement different. */
+  | AlgebraDiffers
+  /* Algebrite: the step is outside what the CAS verifies (Int or Nat
+   * arithmetic over variables of that type), so it is refused rather
+   * than taken on trust. */
+  | AlgebraUnverified
   /* Focus: the goal has fewer than `ordinal` matches of `selector`. */
   | PatternNotFound({
       selector: Exp.t,
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/ProofMarkView.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/ProofMarkView.re" baseBlob="fe7c693f007dfbf1b5dfb69331b5e640255a0a9d" -->

```diff
@@ -124,6 +124,22 @@ let message =
         ++ " at an expression that may not terminate.",
       ),
     ]
+  | FloatAlgebrite => [
+      text("Algebraic rewrites are refused on float-typed expressions."),
+    ]
+  | AlgebraUnevaluated({var}) => [
+      text(
+        "`"
+        ++ var
+        ++ "` is a function's parameter here. It may stand for an unfinished computation, so algebra can't treat it as a number. State the fact for each argument instead, as `forall x -> f(x) == g(x)`.",
+      ),
+    ]
+  | AlgebraDiffers => [text("Algebra finds these are not equal.")]
+  | AlgebraUnverified => [
+      text(
+        "Algebra can't check this: it checks Int and Nat arithmetic (+, -, *, and powers by a number) over variables of that type.",
+      ),
+    ]
   | PatternNotFound({selector, ordinal: 1}) => [
       text("Could not find "),
       view_exp_box(selector),
```

</details>

Algebra reasons over Int, where `m + 1 == 0` has a solution, and it can't see through `monus`. Two Nat axioms state those facts instead. They are written with Nat operators so they never match an Int goal, where the first is false.

<details open>
<summary><code>src/language/proof/Axioms.re</code></summary>

<!-- changetour:hunk file="src/language/proof/Axioms.re" baseBlob="ff195dbc23f50ea83178e2258e6a29490e9f122f" -->

```diff
@@ -64,6 +64,18 @@ let a = var("a");
 let b = var("b");
 let c = var("c");
 
+let nat = (n: int): Exp.t => Atom(Nat(Bigint.of_int(n))) |> Exp.fresh;
+let nat_add = (a: Exp.t, b: Exp.t): Exp.t =>
+  BinOp(Nat(Plus), a, b) |> Exp.fresh;
+let monus = (a: Exp.t, b: Exp.t): Exp.t =>
+  Ap(Forward, var("monus"), Tuple([a, b]) |> Exp.fresh) |> Exp.fresh;
+let forall_nat = (x: string, body: Exp.t): Exp.t =>
+  Forall(
+    Asc(Var(x) |> Pat.fresh, Atom(Nat) |> Typ.fresh) |> Pat.fresh,
+    body,
+  )
+  |> Exp.fresh;
+
 let axioms: list((string, Exp.t)) = [
   /* Reflexivity of equality. */
   ("refl", forall("x", eq(eq(var("x"), var("x")), tt))),
```

</details>

<details open>
<summary><code>src/language/proof/Axioms.re</code></summary>

<!-- changetour:hunk file="src/language/proof/Axioms.re" baseBlob="ff195dbc23f50ea83178e2258e6a29490e9f122f" -->

```diff
@@ -142,6 +154,24 @@ let axioms: list((string, Exp.t)) = [
     "pow_pos",
     foralls(["a", "b"], gt0(a) ==>> (geq0(b) ==>> gt0(pow(a, b)))),
   ),
+  /* --- Nat -------------------------------------------------------------
+   *
+   * What `algebra` can't check about Nat. It reasons over Int, where
+   * `m + 1 == 0` has a solution, and `monus` truncates, so it isn't a
+   * polynomial. The binders range over Nats, so both sides are defined.
+   * They are stated with Nat operators, so they don't match Int goals,
+   * where the first is false. */
+  (
+    "nat_succ_ne_zero",
+    forall_nat("m", eq(eq(nat_add(var("m"), nat(1)), nat(0)), ff)),
+  ),
+  (
+    "nat_add_sub",
+    forall_nat(
+      "a",
+      forall_nat("k", eq(monus(nat_add(a, var("k")), var("k")), a)),
+    ),
+  ),
 ];
 
 let v: ProofCtx.t =
```

</details>

## Loading Algebrite where the checker runs

The checker lives in `language`, which can't touch JS, so `Cas.run` is a reference that each JS context fills in: the page, the worker and the test runner. The page already loads Algebrite as a global, in a module script that runs after the app starts, so `CasJs` looks it up at each use. The worker loads its own bundle, `worker-algebrite.js`, on the first call, so a program with no `algebra` step never pays for it. Under Node, the test stub requires the package.

<details open>
<summary><code>src/language/proof/Cas.re</code></summary>

<!-- changetour:hunk file="src/language/proof/Cas.re" baseBlob="60563f4ba83417ac1630d416cfcefd934a20caf2" -->

```diff
@@ -0,0 +1,6 @@
+/* The computer algebra system the checker verifies `algebra` steps with:
+ * Algebrite's `run`, which evaluates an Algebrite expression to its
+ * printed result, or None while no Algebrite is loaded. Whatever JS
+ * context loads Algebrite sets it (the page, the worker, the test
+ * runner). */
+let run: ref(string => option(string)) = ref(_ => None);
```

</details>

<details open>
<summary><code>src/web/util/CasJs.re</code> · Installs Cas.run, loading the worker's script on first use.</summary>

<!-- changetour:hunk file="src/web/util/CasJs.re" summary="Installs Cas.run, loading the worker's script on first use." baseBlob="712991f5cfb7284f8a33910b5a97688eb1b10f80" -->

```diff
@@ -0,0 +1,24 @@
+open Js_of_ocaml;
+
+/* Gives the checker the Algebrite this JS context loads as the global
+ * `Algebrite`. The page loads it in a module script, which runs after
+ * the app starts, so it is looked up at each use. Where it comes from
+ * `script` instead, the script is loaded at the first use, so a program
+ * with no `algebra` step never loads it. */
+let install = (~script: option(string)=?, ()): unit => {
+  let script = ref(script);
+  Language.Cas.run :=
+    (
+      input => {
+        switch (script^) {
+        | Some(url) =>
+          script := None;
+          Js.Unsafe.global##importScripts(Js.string(url));
+        | None => ()
+        };
+        let algebrite = Js.Unsafe.global##.Algebrite;
+        String.equal(Js.to_string(Js.typeof(algebrite)), "undefined")
+          ? None : Some(Js.to_string(algebrite##run(Js.string(input))));
+      }
+    );
+};
```

</details>

<details open>
<summary><code>src/web/Main.re</code></summary>

<!-- changetour:hunk file="src/web/Main.re" baseBlob="da60e02a62fff8fb07d2113e4fa4ca5997b3c2d7" -->

```diff
@@ -363,6 +363,7 @@ let start = default_model => {
 };
 
 CoverageExport.install();
+CasJs.install();
 
 switch (JsUtil.Fragment.get_current()) {
 | Some("debug") => DebugMode.go()
```

</details>

<details open>
<summary><code>src/web/Worker.re</code></summary>

<!-- changetour:hunk file="src/web/Worker.re" baseBlob="73cb704b99b7fe449bc21fdf94a5916a7c625ae9" -->

```diff
@@ -1,2 +1,3 @@
 /* Web worker thread */
+CasJs.install(~script="worker-algebrite.js", ());
 WorkerServer.install_message_handler();
```

</details>

<details open>
<summary><code>src/web/www/workerprelude.js</code></summary>

<!-- changetour:hunk file="src/web/www/workerprelude.js" baseBlob="625904399bfafc9f5410086b7cd9d99d6665c062" -->

```diff
@@ -0,0 +1,4 @@
+// The worker's own Algebrite, which the proof checker verifies algebra
+// steps with. Bundled into worker-algebrite.js, which the worker loads.
+import Algebrite from 'algebrite';
+self.Algebrite = Algebrite;
```

</details>

<details open>
<summary><code>src/web/www/dune</code></summary>

<!-- changetour:hunk file="src/web/www/dune" baseBlob="57c3eb8de0c90c51b2208d00ae2d0d08d117219b" -->

```diff
@@ -13,3 +13,13 @@
    prebundle.js
    --bundle
    --outfile=bundled.js)))
+
+(rule
+ (targets worker-algebrite.js)
+ (deps workerprelude.js)
+ (action
+  (run
+   %{project_root}/node_modules/esbuild/bin/esbuild
+   workerprelude.js
+   --bundle
+   --outfile=worker-algebrite.js)))
```

</details>

<details open>
<summary><code>test/haz3ltest.re</code></summary>

<!-- changetour:hunk file="test/haz3ltest.re" baseBlob="cc9f4cd8b8e8c434e0b261780f4ae14934ea1f9b" -->

```diff
@@ -1,5 +1,7 @@
 open Junit_alcotest;
 
+CasJs.install();
+
 Stdlib.Printexc.register_printer(exn => {
   switch (exn) {
   | Language.EvaluatorError.Exception(msg) =>
```

</details>

<details open>
<summary><code>test/idb_stub.js</code></summary>

<!-- changetour:hunk file="test/idb_stub.js" baseBlob="7d4ffb2f208e12dd1a9e95283799b357483d22e9" -->

```diff
@@ -1,5 +1,6 @@
-// Minimal stubs for browser globals needed by Ezjs_idb module initialization.
-// The test suite runs in Node.js which lacks these browser APIs.
+// The browser globals the test suite needs, which Node.js lacks: minimal
+// stubs for Ezjs_idb's module initialization, and the Algebrite the page
+// and the worker load, which the proof checker verifies algebra with.
 if (typeof window === "undefined") {
   globalThis.window = globalThis;
 }
```

</details>

<details open>
<summary><code>test/idb_stub.js</code></summary>

<!-- changetour:hunk file="test/idb_stub.js" baseBlob="7d4ffb2f208e12dd1a9e95283799b357483d22e9" -->

```diff
@@ -14,3 +15,6 @@ if (typeof IDBKeyRange === "undefined") {
 if (typeof indexedDB === "undefined") {
   globalThis.indexedDB = {open: () => ({result: null})};
 }
+if (typeof Algebrite === "undefined") {
+  globalThis.Algebrite = require("algebrite");
+}
```

</details>

## The step search proposes algebra

When the user types the goal they want, the search now also tries `algebra` from an arithmetic part to the typed part. That reaches rewrites `step` can't, since `step` only reduces in evaluation order: `1 + 2 + 3` to `1 + 5` is one `algebra` step. The search keeps to what the checker verifies, so a part with a call, a Nat `-` or a Nat `/` is left to other steps. Each candidate still goes through the checker before it is kept.

<details open>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code> · The search's moves now include algebra, and where it defers to step.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" summary="The search's moves now include algebra, and where it defers to step." baseBlob="a4a8f1573271f3f43830361bf0d8352074c0a375" -->

```diff
@@ -7,19 +7,29 @@ open Poly;
  * win.
  *
  * Its moves are steps a user could write: `step`, at the goal's root or
- * through a focus on a part that can step; reflexivity; and each fact,
- * theorem and axiom in either direction, at each part it rewrites.
- * Where `step` reaches the typed goal in as few steps as a rule, it is
- * found first, as it is tried first.
+ * through a focus on a part that can step; reflexivity; each fact, theorem
+ * and axiom in either direction, at each part it rewrites; and `algebra`
+ * of an arithmetic part to the typed part, when the algebra check says
+ * they're equal. That includes arithmetic with no variables, which `step`
+ * can only reduce in evaluation order: `1 + 2 + 3` to `1 + 5` is one
+ * `algebra` step and no sequence of `step`s. The fewest steps win, so
+ * `1 + 2 + 3` to `6` is one `algebra` step too; where `step` reaches the
+ * typed goal in as few, it is found first, as it is tried first. Writing
+ * out steps, arithmetic with no variables is left to `step`, one
+ * evaluation step at a time.
+ * The checker verifies only Int arithmetic over Int variables, and Nat
+ * sums, products and powers over Nat variables, and refuses any other
+ * `algebra` step, so a part with a call in it is left to other steps.
  * Each candidate is checked by the checker against the goal it starts
  * from, not by checking the theorem again, so a step found is a step the
  * checker accepts.
  *
  * Moves act only inside the smallest part of the goal that differs from
  * the typed goal: a step elsewhere would change something already right.
  * With part of the goal selected, the first step acts inside that part
- * instead, so a step that also works on a smaller part still acts on the
- * part the user chose.
+ * instead, so a step that also works on a smaller part, as `algebra` of
+ * `(x + 0) + (x + 0)` to `x + (x + 0)` does on the first `x + 0`, still
+ * acts on the part the user chose.
  * A rule can rewrite most goals somehow (`rewriteleft not_not` turns any
  * boolean `b` into `!!b`), so a rule's step is kept only if it shrinks
  * that part; a `step`, which may unfold a definition first, is kept
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" baseBlob="a4a8f1573271f3f43830361bf0d8352074c0a375" -->

```diff
@@ -170,6 +180,26 @@ let start =
   };
 };
 
+/* What can be checked as `rewrite`: arithmetic, with no booleans in it.
+ * A call isn't: the checker can't verify an `algebra` step with one in
+ * it, so it refuses it.
+ *
+ * Nat arithmetic is its literals, `+`, `*` and `**`, which is what the
+ * checker verifies of it. The algebra check subtracts and divides as a
+ * field does and Nat doesn't, so a part with a Nat `-` or `/` is left to
+ * other steps. */
+let rec arithmetic = (e: Exp.t): bool =>
+  switch (Exp.term_of(e)) {
+  | Atom(Int(_) | Nat(_))
+  | Var(_) => true
+  | Parens(e)
+  | UnOp(Int(Minus), e) => arithmetic(e)
+  | BinOp(Int(Plus | Minus | Times | Divide | Power), a, b)
+  | BinOp(Nat(Plus | Times | Power), a, b) =>
+    arithmetic(a) && arithmetic(b)
+  | _ => false
+  };
+
 /* A goal prepared for proposing steps on: as written, and without
  * ascriptions, as it is compared. */
 module Prepared = {
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code> · An algebra candidate when both parts are arithmetic and the algebra check equates them.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" highlights="new:401-414" summary="An algebra candidate when both parts are arithmetic and the algebra check equates them." baseBlob="a4a8f1573271f3f43830361bf0d8352074c0a375" -->

```diff
@@ -368,14 +399,32 @@ let candidates =
            Picker.Terms.axiom_step(~direction=Right, ~equality="refl"),
          )
        );
+  /* Ascriptions are left out of the test: stepping leaves them on what
+   * it substitutes (`j:Int`), and they print as nothing. */
+  let algebraic =
+    arithmetic(part_compared)
+    && arithmetic(wanted_part)
+    && algebra(part_compared, wanted_part)
+      ? Option.to_list(
+          at(part, Picker.Terms.algebrite_step(~replacement=wanted_part)),
+        )
+      : [];
   let rules = rule_uses(~keep=shrinks, goal, p, within) |> List.map(~f=snd);
   List.map(~f=step => (Eval, step), evals)
-  @ List.map(~f=step => (Rule, step), refls @ rules);
+  @ List.map(~f=step => (Rule, step), refls @ algebraic @ rules);
 };
 
 /* Searches on until `continue_` says to stop, the search ends, or it
- * reaches its bounds. */
-let run = (~continue_: unit => bool, goal: Picker.Goal.t, search: t): t => {
+ * reaches its bounds. `algebra` says whether two arithmetic expressions
+ * are equal. */
+let run =
+    (
+      ~continue_: unit => bool,
+      ~algebra: (Exp.t, Exp.t) => bool,
+      goal: Picker.Goal.t,
+      search: t,
+    )
+    : t => {
   let rec loop = (t: t) =>
     switch (t.status, t.expanding, t.frontier) {
     | (Found(_) | NotFound, _, _) => t
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" baseBlob="a4a8f1573271f3f43830361bf0d8352074c0a375" -->

```diff
@@ -317,10 +347,11 @@ let rule_uses =
  * typed replacement is `wanted_part`. */
 let candidates =
     (
+      ~algebra: (Exp.t, Exp.t) => bool,
       goal: Picker.Goal.t,
       ~wanted: Exp.t,
       from: node,
-      (part: Exp.t, _wanted_part: Exp.t),
+      (part: Exp.t, wanted_part: Exp.t),
     )
     : list((move, Proof.t)) => {
   let env = Picker.Goal.env(goal);
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" baseBlob="a4a8f1573271f3f43830361bf0d8352074c0a375" -->

```diff
@@ -454,7 +503,7 @@ let run = (~continue_: unit => bool, goal: Picker.Goal.t, search: t): t => {
             )
             |> Option.value_map(
                  ~default=[],
-                 ~f=candidates(goal, ~wanted=t.wanted, node),
+                 ~f=candidates(~algebra, goal, ~wanted=t.wanted, node),
                );
       loop({
         ...t,
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" baseBlob="a4a8f1573271f3f43830361bf0d8352074c0a375" -->

```diff
@@ -740,7 +790,8 @@ module Bridge = {
   let rec is_rewrite = (step: Proof.t) =>
     switch (step.term) {
     | EvalStep
-    | AxiomStep(_) => true
+    | AxiomStep(_)
+    | AlgebriteStep(_) => true
     | Focus({body, _})
     | Parens(body) => is_rewrite(StepperRows.unparen(body))
     | EmptyHole
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepperPicker.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperPicker.re" baseBlob="1ec2c9ead6ed672252b8b2dd67a2f868bc6e4bba" -->

```diff
@@ -28,6 +28,9 @@ module Terms = {
       instantiation: None,
     });
 
+  let algebrite_step = (~replacement: Exp.t): TermBase.Proof.term =>
+    AlgebriteStep(embed_exp(replacement));
+
   /* `from <selector> do <step> end`, selecting the match of `selector`
    * with 0-based `index`. */
   let focus =
```

</details>

The search takes the equality test as a parameter, `~algebra`, so it stays testable without Algebrite. The view passes `RewriteChecker.check_rewrite`, which now treats a missing Algebrite as "not equal", prints Nat powers, and no longer logs each check.

<details open>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" baseBlob="a4a8f1573271f3f43830361bf0d8352074c0a375" -->

```diff
@@ -761,6 +812,7 @@ module Bridge = {
    * alone, unless `row` is a hole with a step after it in `proof`. */
   let steps =
       (
+        ~algebra: (Exp.t, Exp.t) => bool,
         ~proof: Proof.t,
         goal: Picker.Goal.t,
         row: StepperRows.t,
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" baseBlob="a4a8f1573271f3f43830361bf0d8352074c0a375" -->

```diff
@@ -815,6 +867,7 @@ module Bridge = {
                 incr(checks);
                 checks^ <= max_checks;
               },
+            ~algebra,
             from,
             start(from, ~selected=None, ~wanted=goal.written),
           );
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="e048c58ebb2b3d73e77c3b3da09ad7a6f3b0c8dd" -->

```diff
@@ -686,7 +686,13 @@ module Update = {
               ~f=
                 (search: StepSearch.t) =>
                   search.status == Searching
-                    ? StepSearch.run(~continue_, local.goal, search) : search,
+                    ? StepSearch.run(
+                        ~continue_,
+                        ~algebra=RewriteChecker.check_rewrite,
+                        local.goal,
+                        search,
+                      )
+                    : search,
               box.search,
             ),
           suggestions:
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="e048c58ebb2b3d73e77c3b3da09ad7a6f3b0c8dd" -->

```diff
@@ -1995,7 +2002,13 @@ module View = {
     let final_steps = (row: Rows.t, steps: list(Proof.t)) =>
       switch (Model.find(row.key, model)) {
       | Some(local) =>
-        StepSearch.Bridge.steps(~proof, local.goal, row, steps)
+        StepSearch.Bridge.steps(
+          ~algebra=RewriteChecker.check_rewrite,
+          ~proof,
+          local.goal,
+          row,
+          steps,
+        )
         |> StepSearch.generalized(local.goal)
       | None => steps
       };
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/RewriteChecker.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/RewriteChecker.re" baseBlob="c372d9a7b8344a03187a6a7342789559a51f5c10" -->

```diff
@@ -27,7 +27,7 @@ let rec print_exp_for_algebrite = (~name_other, exp: Exp.t): string =>
   | Atom(Float(value)) => string_of_float(value)
   | Atom(Bool(value)) => string_of_bool(value)
   // We have to manually map ** (power) to ^ in Algebrite.
-  | BinOp(Int(Power), exp_left, exp_right) =>
+  | BinOp(Int(Power) | Nat(Power), exp_left, exp_right) =>
     "("
     ++ print_exp_for_algebrite(~name_other, exp_left)
     ++ " ^ "
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/RewriteChecker.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/RewriteChecker.re" baseBlob="c372d9a7b8344a03187a6a7342789559a51f5c10" -->

```diff
@@ -51,13 +51,19 @@ let rec print_exp_for_algebrite = (~name_other, exp: Exp.t): string =>
   | _ => name_other(exp)
   };
 
+/* The page loads Algebrite. Where it isn't loaded, nothing is equal by
+ * algebra. */
 let checkEquality = (expr1, expr2): bool => {
   let algebrite = Js.Unsafe.global##.Algebrite;
-  let diffExpr = sprintf("simplify((%s)-(%s))", expr1, expr2);
-  let algebrite_result = algebrite##run(Js.string(diffExpr));
-  switch (Js.to_string(algebrite_result)) {
-  | "0" => true
-  | _ => false
+  if (String.equal(Js.to_string(Js.typeof(algebrite)), "undefined")) {
+    false;
+  } else {
+    let diffExpr = sprintf("simplify((%s)-(%s))", expr1, expr2);
+    let algebrite_result = algebrite##run(Js.string(diffExpr));
+    switch (Js.to_string(algebrite_result)) {
+    | "0" => true
+    | _ => false
+    };
   };
 };
 
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/RewriteChecker.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/RewriteChecker.re" baseBlob="c372d9a7b8344a03187a6a7342789559a51f5c10" -->

```diff
@@ -74,11 +80,6 @@ let check_rewrite = (from_: Exp.t, to_: Exp.t): bool => {
   let to_ = DHExp.strip_ascriptions(to_);
   let left_str = print_exp_for_algebrite(~name_other, from_);
   let right_str = print_exp_for_algebrite(~name_other, to_);
-  print_endline("Checking rewrite:");
-  print_endline("From: " ++ left_str);
-  print_endline("To:   " ++ right_str);
-  print_endline("e1: " ++ Exp.show(from_));
-  print_endline("e2: " ++ Exp.show(to_));
   if (String.equal(left_str, "Unknown") || String.equal(right_str, "Unknown")) {
     false;
   } else {
```

</details>

## Explain This

`algebra` gets its own entry. The `generalize` and `revert` examples now use it, so their lemma is `n + 0 == n` rather than the trivial `n == n`, and the focus entry lists `algebra` among the steps refused at a `fun`'s parameter.

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code> · The algebra entry and its example.</summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" summary="The algebra entry and its example." baseBlob="cb3fc37c311f002579f1ad56e198989e89a0a1df" -->

```diff
@@ -187,7 +187,34 @@ let axiomrev_with = (~name_id: Id.t, ~var_id: Id.t, ~inst_id: Id.t): Simple.t =>
   };
 };
 
-// Step / focus
+// Algebra / step / focus
+
+let algebra = (~with_id: Id.t): Simple.t => {
+  let wi = exp("e");
+  {
+    group_id: ProofRewriteStep,
+    form_id: ProofRewriteStep,
+    abstract: (
+      [mk_algebra_step([slot(wi)])],
+      [(Piece.id(wi), with_id)],
+    ),
+    explanation:
+      sprintf(
+        "Replaces the goal, or the focused part inside a `from`, with the [*replacement*](%s), and checks with computer algebra that the two are equal. It checks Int and Nat arithmetic (`+`, `-`, `*`, and powers by a number) over variables of that type; a step it can't check is refused, not taken on trust. On Float terms the step is refused too: the field laws don't hold for floating point.",
+        with_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofRewrite1,
+        term:
+          mk_example(
+            "theorem t = 1 + 1 == 2 proof from 1 + 1 do algebra 2 end end; step in 0",
+          ),
+        message: "Rewrites the focused `1 + 1` to `2`, leaving `2 == 2`, which `step` evaluates to `true`.",
+      },
+    ],
+  };
+};
 
 let eval_step: Simple.t = {
   group_id: ProofEvalStep,
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="cb3fc37c311f002579f1ad56e198989e89a0a1df" -->

```diff
@@ -588,6 +615,7 @@ let rec single = (p: Proof.t): Simple.t =>
     | (Left, Some((v, i))) =>
       axiomrev_with(~name_id, ~var_id=Exp.rep_id(v), ~inst_id=Exp.rep_id(i))
     };
+  | AlgebriteStep(e) => algebra(~with_id=Exp.rep_id(e))
   | EvalStep => eval_step
   | Focus({selector, body, _}) =>
     focus(~selector_id=Exp.rep_id(selector), ~body_id=Proof.rep_id(body))
```

</details>

<details open>
<summary><code>src/web/app/explainthis/Example.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/Example.re" baseBlob="c9ab28774779a5ec991321e613689740c89b5f82" -->

```diff
@@ -110,6 +110,7 @@ let mk_axiom = mk_tile(ProofAxiom, Proof);
 let mk_axiom_with = mk_tile(ProofAxiomWith, Proof);
 let mk_axiom_rev = mk_tile(ProofAxiomRev, Proof);
 let mk_axiom_rev_with = mk_tile(ProofAxiomRevWith, Proof);
+let mk_algebra_step = mk_tile(ProofAlgebrite, Proof);
 let mk_eval_step = mk_tile(ProofEval, Proof);
 let mk_focus = mk_tile(ProofFocus, Proof);
 let mk_cases = mk_tile(ProofCases, Proof);
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="cb3fc37c311f002579f1ad56e198989e89a0a1df" -->

```diff
@@ -217,7 +244,7 @@ let focus = (~selector_id: Id.t, ~body_id: Id.t): Simple.t => {
     ),
     explanation:
       sprintf(
-        "Focuses on the first part of the goal that matches the [*selector*](%s), or the nth with `at n`, counting from 1 left to right, and runs the [*steps*](%s) on that part alone. Their result goes back into the goal in its place. In the selector, `$e` matches any expression, `$v` any value and `$x` any variable. It can match under a `fun`, a `forall`, a `let` body or a case arm, and facts about an outer variable of the same name don't apply there. A `forall`'s variable is an unknown value, as under `forall x =>`. A `fun`'s parameter may stand for an unfinished computation, so `cases` and citing a theorem at it are refused there: state facts about functions for each argument, as `forall x -> f(x) == g(x)`. The steps' side conditions are their own.",
+        "Focuses on the first part of the goal that matches the [*selector*](%s), or the nth with `at n`, counting from 1 left to right, and runs the [*steps*](%s) on that part alone. Their result goes back into the goal in its place. In the selector, `$e` matches any expression, `$v` any value and `$x` any variable. It can match under a `fun`, a `forall`, a `let` body or a case arm, and facts about an outer variable of the same name don't apply there. A `forall`'s variable is an unknown value, as under `forall x =>`. A `fun`'s parameter may stand for an unfinished computation, so `algebra`, `cases` and citing a theorem at it are refused there: state facts about functions for each argument, as `forall x -> f(x) == g(x)`. The steps' side conditions are their own.",
         selector_id |> Id.to_string,
         body_id |> Id.to_string,
       ),
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="cb3fc37c311f002579f1ad56e198989e89a0a1df" -->

```diff
@@ -381,9 +408,9 @@ let generalize = (~exp_id: Id.t, ~body_id: Id.t): Simple.t => {
         sub_id: ProofGeneralize1,
         term:
           mk_example(
-            "theorem t = forall n: Int -> n == n proof generalize n => forall n => rewrite refl end in 0",
+            "theorem t = forall n: Int -> n + 0 == n proof generalize n => forall n => from n + 0 do algebra n end end; rewrite refl end in 0",
           ),
-        message: "`generalize n` turns the goal back into `forall n -> n == n`, and `forall n` names the variable again.",
+        message: "`generalize n` turns the goal back into `forall n -> n + 0 == n`, and `forall n` names the variable again.",
       },
     ],
   };
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="cb3fc37c311f002579f1ad56e198989e89a0a1df" -->

```diff
@@ -447,9 +474,9 @@ let revert_with =
         sub_id: ProofRevertWith1,
         term:
           mk_example(
-            "let f = fun x -> x + 1 in\ntheorem p = forall n: Int -> n == n proof rewrite refl end in\ntheorem g = f(2) == 3 proof revert p with n = 5 => from 5 == 5 do step end; from true ==> f(2) == 3 do step end; from f(2) do step end; from 2 + 1 do step end; from 3 == 3 do step end in 0",
+            "let f = fun x -> x + 1 in\ntheorem p = forall n: Int -> n + 0 == n proof from n + 0 do algebra n end end; rewrite refl end in\ntheorem g = f(2) == 3 proof revert p with n = 5 => from 5 + 0 do step end; from 5 == 5 do step end; from true ==> f(2) == 3 do step end; from f(2) do step end; from 2 + 1 do step end; from 3 == 3 do step end in 0",
           ),
-        message: "`revert p with n = 5` puts the instance `5 == 5`, not the `forall`, into the goal. Evaluating it to `true` lets `step` drop the implication, leaving the original goal.",
+        message: "`revert p with n = 5` puts the instance `5 + 0 == 5`, not the `forall`, into the goal. Evaluating it to `true` lets `step` drop the implication, leaving the original goal.",
       },
     ],
   };
```

</details>

## Tests

`Test_AlgebraSteps` covers the fragment's edges: Int and Nat identities, wrong steps, `i` as a variable, definitions with literal or error values, untyped variables, division, and the two Nat rules. The search tests pass `no_algebra` by default and a stub where they want algebra. Definedness and closure tests check that division, Float terms and a boolean comparison are refused, with no obligations left behind.

<details>
<summary><code>test/evaluator/Test_AlgebraSteps.re</code> · Where algebra verifies, where it refuses, and the Nat rules.</summary>

<!-- changetour:hunk file="test/evaluator/Test_AlgebraSteps.re" summary="Where algebra verifies, where it refuses, and the Nat rules." baseBlob="519d07cbafa468915959ba192179b39f2cad752d" -->

```diff
@@ -0,0 +1,263 @@
+open Alcotest;
+open Language;
+open Test_ProofMap.Harness;
+
+/* `algebra` steps, verified by Algebrite. It verifies Int arithmetic
+ * (literals, +, −, ×, unary −, ** with a literal exponent) over variables
+ * known to be Int, and Nat arithmetic (literals, +, ×, **) over variables
+ * known to be Nat, and refuses a step it finds wrong or can't verify. */
+
+let status = (name, src) => {
+  let (pm, proof) = run_named(name, src);
+  switch (ProofMap.full_status_of_proof(pm, proof)) {
+  | Proven => "Proven"
+  | ProvenModulo(obs) =>
+    "ProvenModulo "
+    ++ String.concat(
+         ~sep=", ",
+         List.map(
+           ~f=(ob: Obligation.t) => Obligation.show_kind(ob.kind),
+           obs,
+         ),
+       )
+  | Refuted => "Refuted"
+  | Incomplete => "Incomplete"
+  };
+};
+
+let differs = (name, src) => {
+  let (pm, proof) = run_named(name, src);
+  has_mark_kind(
+    pm,
+    proof,
+    fun
+    | ProofMark.AlgebraDiffers => true
+    | _ => false,
+  );
+};
+
+let unverified = (name, src) => {
+  let (pm, proof) = run_named(name, src);
+  has_mark_kind(
+    pm,
+    proof,
+    fun
+    | ProofMark.AlgebraUnverified => true
+    | _ => false,
+  );
+};
+
+let tests = (
+  "AlgebraSteps",
+  [
+    test_case(
+      "a polynomial identity over Int variables is verified", `Quick, () =>
+      check(
+        string,
+        "Proven",
+        "Proven",
+        status(
+          "t",
+          "theorem t = forall a: Int -> forall b: Int -> (a + b) * (a + b) == a * a + 2 * a * b + b ** 2 proof from (a + b) * (a + b) do algebra a * a + 2 * a * b + b ** 2 end end; from $e == $e do rewrite refl end end in t",
+        ),
+      )
+    ),
+    test_case(
+      "a polynomial identity over Nat variables is verified", `Quick, () =>
+      check(
+        string,
+        "Proven",
+        "Proven",
+        status(
+          "t",
+          "use Nat in theorem t = forall a: Nat -> forall b: Nat -> (a + b) * (a + b) == a * a + 2 * a * b + b ** 2 proof from (a + b) * (a + b) do algebra a * a + 2 * a * b + b ** 2 end end; from $e == $e do rewrite refl end end in t",
+        ),
+      )
+    ),
+    test_case("a wrong Nat step is refused", `Quick, () =>
+      check(
+        bool,
+        "marked",
+        true,
+        differs(
+          "t",
+          "use Nat in theorem t = forall x: Nat -> x + x == 3 * x proof from x + x do algebra 3 * x end end in t",
+        ),
+      )
+    ),
+    /* True, but `monus` truncates, so it isn't a polynomial and the step
+       is refused. */
+    test_case("Nat subtraction is refused", `Quick, () =>
+      check(
+        bool,
+        "refused",
+        true,
+        unverified(
+          "t",
+          "use Nat in theorem t = forall x: Nat -> monus(x + 1, 1) == x proof from monus(x + 1, 1) do algebra x end end; rewrite refl end in t",
+        ),
+      )
+    ),
+    test_case("a wrong step is refused", `Quick, () =>
+      check(
+        bool,
+        "marked",
+        true,
+        differs(
+          "t",
+          "theorem t = forall x: Int -> x + x == 3 * x proof from x + x do algebra 3 * x end end in t",
+        ),
+      )
+    ),
+    test_case("`i` is a variable, not the imaginary unit", `Quick, () =>
+      check(
+        bool,
+        "marked",
+        true,
+        differs(
+          "t",
+          "theorem t = forall i: Int -> i * i + 1 == 0 proof from i * i do algebra 0 - 1 end end in t",
+        ),
+      )
+    ),
+    test_case("a definition with a literal value counts as it", `Quick, () =>
+      check(
+        string,
+        "Proven",
+        "Proven",
+        status(
+          "t",
+          "let n = 3 in theorem t = n + n == 6 proof from n + n do algebra 6 end end; from 6 == 6 do rewrite refl end end in t",
+        ),
+      )
+    ),
+    test_case(
+      "a definition whose value is an error leaves the step unverifiable, so refused",
+      `Quick,
+      () =>
+      check(
+        bool,
+        "refused",
+        true,
+        unverified(
+          "t",
+          "let x : Int = 1 / 0 in theorem t = 0 * x == 0 proof from 0 * x do algebra 0 end end; from 0 == 0 do rewrite refl end end in t",
+        ),
+      )
+    ),
+    test_case("a variable not known to be Int is refused", `Quick, () =>
+      check(
+        bool,
+        "refused",
+        true,
+        unverified(
+          "t",
+          "theorem t = forall x -> x + 0 == x proof from x + 0 do algebra x end end; from x == x do rewrite refl end end in t",
+        ),
+      )
+    ),
+    test_case("a step outside Int arithmetic is refused", `Quick, () =>
+      check(
+        bool,
+        "refused",
+        true,
+        unverified(
+          "bad",
+          "theorem bad = 1 == 2 proof algebra true end in bad",
+        ),
+      )
+    ),
+    /* False at n = 1: Int division rounds. */
+    test_case("Int division is not exact", `Quick, () =>
+      check(
+        bool,
+        "refused",
+        true,
+        unverified(
+          "half",
+          "theorem half = forall n: Int -> n / 2 * 2 == n proof from n / 2 * 2 do algebra n end end; rewrite refl end in half",
+        ),
+      )
+    ),
+    test_case("Nat division is not exact", `Quick, () =>
+      check(
+        bool,
+        "refused",
+        true,
+        unverified(
+          "half",
+          "use Nat in theorem half = forall n: Nat -> n / 2 * 2 == n proof from n / 2 * 2 do algebra n end end; rewrite refl end in half",
+        ),
+      )
+    ),
+    test_case("nat_succ_ne_zero decides a Nat test against 0", `Quick, () =>
+      check(
+        string,
+        "Proven",
+        "Proven",
+        status(
+          "t",
+          "use Nat in theorem t = forall m: Nat -> (if m + 1 == 0 then 0 else 5) == 5 proof from m + 1 == 0 do rewrite nat_succ_ne_zero end end; from if false then 0 else 5 do step end; rewrite refl end in t",
+        ),
+      )
+    ),
+    /* `m + 1 == 0` is true at m = -1. */
+    test_case("nat_succ_ne_zero doesn't apply to an Int", `Quick, () =>
+      check(
+        bool,
+        "refused",
+        true,
+        {
+          let (pm, proof) =
+            run_named(
+              "t",
+              "theorem t = forall m: Int -> (m + 1 == 0) == false proof from m + 1 == 0 do rewrite nat_succ_ne_zero end end; rewrite refl end in t",
+            );
+          has_mark_kind(
+            pm,
+            proof,
+            fun
+            | ProofMark.RuleDoesNotApply(_) => true
+            | _ => false,
+          );
+        },
+      )
+    ),
+    test_case("nat_add_sub takes off what was added", `Quick, () =>
+      check(
+        string,
+        "Proven",
+        "Proven",
+        status(
+          "t",
+          "use Nat in theorem t = forall m: Nat -> monus(m + 3, 3) == m proof from monus(m + 3, 3) do rewrite nat_add_sub end end; rewrite refl end in t",
+        ),
+      )
+    ),
+    /* Both rules apply, so the sum unfolds. It recurses through `monus`,
+       which the totality check doesn't follow, so `refl` at a goal that
+       mentions it is refused: the first mark is on that last step. */
+    test_case("a sum written with if unfolds at m + 1", `Quick, () =>
+      check(
+        bool,
+        "only refl is refused",
+        true,
+        {
+          let (pm, proof) =
+            run_named(
+              "t",
+              "use Nat in let sum = fun (n : Nat) -> if n == 0 then 0 else n + sum(monus(n, 1)) in theorem t = forall m: Nat -> sum(m + 1) == m + 1 + sum(m) proof from sum(m + 1) do step end; from m + 1 == 0 do rewrite nat_succ_ne_zero end end; from if false then 0 else m + 1 + sum(monus(m + 1, 1)) do step end; from monus(m + 1, 1) do rewrite nat_add_sub end end; rewrite refl end in t",
+            );
+          has_mark_kind(
+            pm,
+            proof,
+            fun
+            | ProofMark.PossiblyDivergentInstantiation({equality: "refl", _}) =>
+              true
+            | _ => false,
+          );
+        },
+      )
+    ),
+  ],
+);
```

</details>

<details open>
<summary><code>test/haz3ltest.re</code></summary>

<!-- changetour:hunk file="test/haz3ltest.re" baseBlob="cc9f4cd8b8e8c434e0b261780f4ae14934ea1f9b" -->

```diff
@@ -133,7 +135,8 @@ let (suite, exit_with_test_status) =
     @ [Test_NegativeSelector.tests]
     @ [Test_DefinitionNames.tests]
     @ [Test_ProverKnownBugs.tests]
-    @ [Test_TheoremNamespace.tests],
+    @ [Test_TheoremNamespace.tests]
+    @ [Test_AlgebraSteps.tests],
   );
 Junit.to_file(Junit.make([suite]), "junit_tests.xml");
 Bisect.Runtime.write_coverage_data();
```

</details>

<details open>
<summary><code>test/evaluator/Test_StepSearch.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepSearch.re" baseBlob="41f0c4fb75b19e4364d251dd43e73e2a280fd9e5" -->

```diff
@@ -34,9 +34,12 @@ let typed = (goal: Picker.Goal.t, text: string): Exp.t =>
   | None => Alcotest.fail("can't parse " ++ text)
   };
 
-let search = (goal, text) =>
+let no_algebra = (_, _) => false;
+
+let search = (~algebra=no_algebra, goal, text) =>
   Search.run(
     ~continue_=() => true,
+    ~algebra,
     goal,
     Search.start(goal, ~selected=None, ~wanted=typed(goal, text)),
   );
```

</details>

<details open>
<summary><code>test/evaluator/Test_StepSearch.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepSearch.re" baseBlob="41f0c4fb75b19e4364d251dd43e73e2a280fd9e5" -->

```diff
@@ -232,6 +237,14 @@ let tests = (
         );
       },
     ),
+    test_case("a part with a call is left to other steps", `Quick, () =>
+      check(
+        bool,
+        "a part with a call isn't arithmetic",
+        false,
+        Search.arithmetic(Test_Evaluator_Prelude.parse_exp("0 + len(ys)")),
+      )
+    ),
     test_case(
       "one eval step reaches the typed goal, written where the checker takes it",
       `Quick,
```

</details>

<details>
<summary><code>test/evaluator/Test_StepSearch.re</code> · The search proposes algebra steps, on the selected part, with ascriptions and over Nat.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepSearch.re" summary="The search proposes algebra steps, on the selected part, with ascriptions and over Nat." baseBlob="41f0c4fb75b19e4364d251dd43e73e2a280fd9e5" -->

```diff
@@ -353,10 +366,160 @@ let tests = (
         );
       },
     ),
+    test_case(
+      "an arithmetic part the algebra check equates is rewritten to what was typed",
+      `Quick,
+      () => {
+        let g =
+          goal("theorem t = forall (x : Int) -> x + x == 2 * x proof ? in t");
+        let algebra = (a, b) =>
+          Test_ProofMap.print_exp(a) == "x + x"
+          && Test_ProofMap.print_exp(b) == "2 * x";
+        check(
+          steps,
+          "steps",
+          Some(["from x + x do algebra 2 * x end end"]),
+          found(search(~algebra, g, "2 * x == 2 * x")),
+        );
+        check(
+          steps,
+          "not without it",
+          None,
+          found(search(g, "2 * x == 2 * x")),
+        );
+      },
+    ),
+    test_case(
+      "with part of the goal selected, the step acts on that part, though it works on a smaller one",
+      `Quick,
+      () => {
+        let g =
+          goal(
+            "theorem t = forall (x : Int) -> (x + 0) + (x + 0) == x + (x + 0) proof ? in t",
+          );
+        let algebra = (_, _) => true;
+        check(
+          steps,
+          "nothing selected",
+          Some(["from (x + 0) do algebra x end end"]),
+          found(search(~algebra, g, "x + (x + 0) == x + (x + 0)")),
+        );
+        let left =
+          switch (
+            List.find(Occurrence.children(g.written), ~f=e =>
+              Test_ProofMap.print_exp(e) == "(x + 0) + (x + 0)"
+            )
+          ) {
+          | Some(left) => left
+          | None => Alcotest.fail("no left side")
+          };
+        check(
+          steps,
+          "the left side selected",
+          Some(["from (x + 0) + (x + 0) do algebra x + (x + 0) end end"]),
+          found(
+            Search.run(
+              ~continue_=() => true,
+              ~algebra,
+              g,
+              Search.start(
+                g,
+                ~selected=Some((Exp.rep_id(left), typed(g, "x + (x + 0)"))),
+                ~wanted=typed(g, "x + (x + 0) == x + (x + 0)"),
+              ),
+            ),
+          ),
+        );
+      },
+    ),
+    test_case(
+      "arithmetic with a type ascription in it is still arithmetic the algebra check rewrites",
+      `Quick,
+      () => {
+        /* Stepping a call leaves ascriptions on what it substitutes, as
+         * `total((d + n, j))` gives `d + n + 10 * j:Int`, which prints
+         * without them. */
+        let g =
+          goal(
+            "theorem t = forall (d : Int) -> forall (j : Int) -> d + 10 * (j : Int) == 10 * j + d proof ? in t",
+          );
+        check(
+          steps,
+          "steps",
+          Some(["from d + 10 * (j:Int) do algebra 10 * j + d end end"]),
+          found(
+            search(~algebra=(_, _) => true, g, "10 * j + d == 10 * j + d"),
+          ),
+        );
+      },
+    ),
+    test_case(
+      "Nat sums, products and powers are arithmetic the algebra check rewrites",
+      `Quick,
+      () => {
+        let g =
+          goal(
+            "use Nat in theorem t = forall a: Nat -> forall s: Nat -> 2 * (a + s) == 2 * a + 2 * s proof ? in 0",
+          );
+        let algebra = (a, b) =>
+          Test_ProofMap.print_exp(a) == "2 * (a + s)"
+          && Test_ProofMap.print_exp(b) == "2 * a + 2 * s";
+        check(
+          steps,
+          "steps",
+          Some(["from 2 * (a + s) do algebra 2 * a + 2 * s end end"]),
+          found(search(~algebra, g, "2 * a + 2 * s == 2 * a + 2 * s")),
+        );
+        let arithmetic = text =>
+          Search.arithmetic(DHExp.strip_ascriptions(typed(g, text)));
+        check(bool, "a power", true, arithmetic("(a + 1) ** 2"));
+        /* Nat subtraction truncates and Nat division rounds down, which
+         * the algebra check knows nothing of. */
+        check(bool, "not a difference", false, arithmetic("a - s"));
+        check(bool, "not a quotient", false, arithmetic("a / 2"));
+      },
+    ),
+    test_case(
+      "arithmetic with no variables the algebra check equates is rewritten, though no steps get there",
+      `Quick,
+      () => {
+        let g = goal("theorem t = 1 + 2 + 3 + 4 == 10 proof ? in t");
+        let algebra = (a, b) =>
+          Test_ProofMap.print_exp(a) == "1 + 2 + 3"
+          && Test_ProofMap.print_exp(b) == "1 + 5";
+        check(
+          steps,
+          "algebra",
+          Some(["from 1 + 2 + 3 do algebra 1 + 5 end end"]),
+          found(search(~algebra, g, "1 + 5 + 4 == 10")),
+        );
+        check(
+          steps,
+          "steps alone don't",
+          None,
+          found(search(g, "1 + 5 + 4 == 10")),
+        );
+      },
+    ),
+    test_case(
+      "where steps reach the typed goal as soon as algebra does, the steps are found",
+      `Quick,
+      () => {
+        let g = goal("theorem t = 1 + 2 + 3 == 6 proof ? in t");
+        check(
+          steps,
+          "step",
+          Some(["from 1 + 2 do step end"]),
+          found(search(~algebra=(_, _) => true, g, "3 + 3 == 6")),
+        );
+      },
+    ),
     test_case(
       "typing into a row's box starts a search, its slices find the steps, and they are written one row each",
       `Quick,
       () => {
+        /* The part that differs is a list, not arithmetic, so `algebra`
+         * can't take it in one step. */
         let f =
           Fixture.mk("theorem t = [1 + 1, 2 * 3] == [2, 6] proof ? in t");
         let row = first(f.rows);
```

</details>

<details open>
<summary><code>test/evaluator/Test_Definedness.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Definedness.re" baseBlob="0fa9dadc44c7d534e3698bce926f6cf445102cf8" -->

```diff
@@ -19,6 +19,11 @@ let is_divergent_scrutinee: ProofMark.t => bool =
   | ProofMark.PossiblyDivergentScrutinee => true
   | _ => false;
 
+let is_float_algebrite: ProofMark.t => bool =
+  fun
+  | ProofMark.FloatAlgebrite => true
+  | _ => false;
+
 /* An open instantiation containing division: `x := y / z` scans to the
  * denominator condition `z != 0`, which stays Pending (open goals are
  * never evaluated). */
```

</details>

<details>
<summary><code>test/evaluator/Test_Definedness.re</code> · Division and Float rewrites are refused, with no obligations.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Definedness.re" summary="Division and Float rewrites are refused, with no obligations." baseBlob="0fa9dadc44c7d534e3698bce926f6cf445102cf8" -->

```diff
@@ -349,6 +354,46 @@ let test_unknown_element_type_still_proven = () => {
 
 /* --- Algebrite gate ----------------------------------------------------- */
 
+/* Division is outside what the CAS verifies, so a rewrite with it is
+ * refused, and incurs no obligations. */
+let test_algebrite_division_refused = () => {
+  let src = {|theorem t = forall a -> forall b -> a / b == a / b proof from a / b do algebra a / b end end in t|};
+  let (pm, proof, obs) = obligations(src);
+  check_count("no obligations", 0, obs);
+  Alcotest.check(
+    Alcotest.bool,
+    "refused as unverified",
+    true,
+    has_mark_kind(
+      pm,
+      proof,
+      fun
+      | ProofMark.AlgebraUnverified => true
+      | _ => false,
+    ),
+  );
+  Alcotest.check(
+    Alcotest.bool,
+    "integer rewrite is not refused as float",
+    false,
+    has_mark_kind(pm, proof, is_float_algebrite),
+  );
+};
+
+/* Float-typed Algebrite rewrites are refused: CAS field laws are false
+ * for IEEE floats. */
+let test_algebrite_float_refused = () => {
+  let src = {|theorem t = forall x -> x +. 1. ==. x +. 1. proof from x +. 1. do algebra 1. +. x end end in t|};
+  let (pm, proof, obs) = obligations(src);
+  Alcotest.check(
+    Alcotest.bool,
+    "FloatAlgebrite mark is emitted",
+    true,
+    has_mark_kind(pm, proof, is_float_algebrite),
+  );
+  check_count("a refused rewrite incurs no obligations", 0, obs);
+};
+
 /* --- Float division is total ----------------------------------------- */
 
 /* Float division is IEEE-total: `1. /. 0.` is the value infinity.
```

</details>

<details open>
<summary><code>test/evaluator/Test_Definedness.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Definedness.re" baseBlob="0fa9dadc44c7d534e3698bce926f6cf445102cf8" -->

```diff
@@ -573,6 +618,16 @@ let tests = (
       `Quick,
       test_unknown_element_type_still_proven,
     ),
+    test_case(
+      "algebrite rewrite emits denominator obligations",
+      `Quick,
+      test_algebrite_division_refused,
+    ),
+    test_case(
+      "float-typed algebrite rewrite is refused",
+      `Quick,
+      test_algebrite_float_refused,
+    ),
     test_case(
       "float division is IEEE-total: no obligation, no refusal",
       `Quick,
```

</details>

<details open>
<summary><code>test/evaluator/Test_ClosureLibrary.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_ClosureLibrary.re" baseBlob="f3124c063fba1f58bc032a69a20474252323a8ff" -->

```diff
@@ -106,7 +106,10 @@ let theorem = (name: string, stmt: string, proof: string): string =>
  *   - Splitting further doesn't help: Int/Nat case analysis is
  *     `| 0 => | n =>` (a literal and a catch-all,
  *     `test_pin_no_numeric_induction_hypothesis`), so the catch-all
- *     branch reproduces the original goal with no inductive hypothesis. */
+ *     branch reproduces the original goal with no inductive hypothesis.
+ *   - Algebrite doesn't close it: a boolean comparison isn't arithmetic
+ *     the CAS verifies, so the step's equation is left open
+ *     (`test_algebrite_leaves_the_lemma_open`). */
 let partial_proof = (antecedents: list(string), predicate: string): string =>
   List.fold_right(
     ~f=(a, rest) => "assume h = " ++ a ++ " => " ++ rest,
```

</details>

<details>
<summary><code>test/evaluator/Test_ClosureLibrary.re</code> · A boolean comparison isn't arithmetic algebra verifies.</summary>

<!-- changetour:hunk file="test/evaluator/Test_ClosureLibrary.re" summary="A boolean comparison isn't arithmetic algebra verifies." baseBlob="f3124c063fba1f58bc032a69a20474252323a8ff" -->

```diff
@@ -339,6 +342,33 @@ let test_pin_no_numeric_induction_hypothesis = () => {
   };
 };
 
+/* (C3) Algebrite can't prove a closure lemma. `algebra true` on
+ * `a1 != 0` is a boolean comparison, not Int arithmetic the CAS
+ * verifies, so the step is refused. */
+let test_algebrite_leaves_the_lemma_open = () => {
+  let (pm, proof) =
+    run_named(
+      "t",
+      theorem(
+        "t",
+        stmt_nonzero_of_pos,
+        "assume h = a1 > 0 => from a1 != 0 do algebra true end end",
+      ),
+    );
+  Alcotest.check(
+    Alcotest.bool,
+    "an unverified Algebrite rewrite is refused",
+    true,
+    has_mark_kind(
+      pm,
+      proof,
+      fun
+      | ProofMark.AlgebraUnverified => true
+      | _ => false,
+    ),
+  );
+};
+
 /* (C4) A nested antecedent in parentheses, as `Axioms.re`'s `==>>`
  * reads, is introduced as the bare one is. */
 let test_parens_nested_antecedent_introduced = () => {
```

</details>

<details open>
<summary><code>test/evaluator/Test_ClosureLibrary.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_ClosureLibrary.re" baseBlob="f3124c063fba1f58bc032a69a20474252323a8ff" -->

```diff
@@ -587,6 +617,11 @@ let tests = (
       `Quick,
       test_pin_no_numeric_induction_hypothesis,
     ),
+    test_case(
+      "an unverified Algebrite rewrite leaves the lemma open",
+      `Quick,
+      test_algebrite_leaves_the_lemma_open,
+    ),
     test_case(
       "a nested antecedent in parentheses is introduced",
       `Quick,
```

</details>

## Miscellaneous <!-- collapsed -->

The new form through the parsers, printers, term maps and switches; build wiring; tests passing the new search argument.

<details>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="454cc7983ab2c83894065c636707596e06e5ae40" -->

```diff
@@ -314,6 +314,7 @@ let rows_of: family => list(row) =
   /* `rewriteleft h end` applies `h` right to left. */
   | ProofAxiomRev => [mk_op_c(L, Proof, [Exp])]
   | ProofAxiomRevWith => [mk_op_c(L, Proof, [Exp, Exp, Exp])]
+  | ProofAlgebrite => [mk_op_c(L, Proof, [Exp])]
   | ProofEval => [mk_op_c(L, Proof, [])]
   | ProofCases
   | ProofInduction => [mk_op_c(L, Proof, [PRul])]
```

</details>

<details>
<summary><code>src/language/grammar/FormId.re</code></summary>

<!-- changetour:hunk file="src/language/grammar/FormId.re" baseBlob="4d291c040d306fb38f9855cc551b4f54ea58c650" -->

```diff
@@ -152,6 +152,7 @@ type family =
   | ProofAxiomWith
   | ProofAxiomRev
   | ProofAxiomRevWith
+  | ProofAlgebrite
   | ProofEval
   | ProofCases
   | ProofInduction
```

</details>

<details>
<summary><code>src/language/grammar/FormId.re</code></summary>

<!-- changetour:hunk file="src/language/grammar/FormId.re" baseBlob="4d291c040d306fb38f9855cc551b4f54ea58c650" -->

```diff
@@ -284,6 +285,7 @@ let label_of_family: family => Label.t =
   | ProofAxiomWith => ["rewrite", "with", "=", "end"]
   | ProofAxiomRev => ["rewriteleft", "end"]
   | ProofAxiomRevWith => ["rewriteleft", "with", "=", "end"]
+  | ProofAlgebrite => ["algebra", "end"]
   | ProofEval => ["step"]
   | ProofCases => ["cases", "end"]
   | ProofInduction => ["induction", "end"]
```

</details>

<details>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" baseBlob="08cd921f0e4283e35d9b2bb10b46b8b2a0928aff" -->

```diff
@@ -1822,6 +1822,7 @@ and proof_term: unsorted => (Proof.term, list(Id.t)) = {
           [Exp(equality), Exp(var), Exp(inst)],
         ) =>
         axiom(~instantiation=(var, inst), Left, equality)
+      | (F(Compound(ProofAlgebrite)), [Exp(e)]) => ret(AlgebriteStep(e))
       | (F(Compound(ProofEval)), []) => ret(EvalStep)
       | (F(Compound(ProofFocus)), [Exp(selector), Proof(body)]) =>
         ret(
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="f495244fc9929c90e27b66d06726d07b98628ef4" -->

```diff
@@ -380,6 +380,7 @@ let external_precedence_proof = (p: Proof.t) =>
   | Invalid(_)
   | Parens(_)
   | AxiomStep(_)
+  | AlgebriteStep(_)
   | EvalStep
   | Focus(_)
   | Cases(_, _)
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="f495244fc9929c90e27b66d06726d07b98628ef4" -->

```diff
@@ -1182,6 +1183,7 @@ and parenthesize_proof =
         Option.map(~f=((v, i)) => (go_exp(v), go_exp(i)), instantiation),
     })
     |> rewrap
+  | AlgebriteStep(e) => AlgebriteStep(go_exp(e)) |> rewrap
   | EvalStep => proof
   | Focus({ordinal, selector, body}) =>
     Focus({
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="f495244fc9929c90e27b66d06726d07b98628ef4" -->

```diff
@@ -3601,6 +3603,9 @@ and proof_to_pretty = (~settings: Settings.t, p: Proof.t): pretty => {
       | (Left, Some(_)) => ProofAxiomRevWith
       };
     wrap(p, [mk_form(fam, id, [eq, ...inst])]);
+  | AlgebriteStep(e) =>
+    let+ e = exp_to_pretty(~settings, e);
+    wrap(p, [mk_form(ProofAlgebrite, id, [e])]);
   | EvalStep => p_just(wrap(p, [mk_form(ProofEval, id, [])]))
   | Focus({ordinal, selector, body}) =>
     let+ sel = exp_to_pretty(~settings, selector)
```

</details>

<details>
<summary><code>src/language/dynamics/state/ProofMap.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/state/ProofMap.re" baseBlob="f4c7e6976279267d00b255de7f55839e486ba5a5" -->

```diff
@@ -84,6 +84,7 @@ let rec cases_closed = (pm: t, proof: Proof.t): bool =>
     | Seq(_)
     | Parens(_)
     | AxiomStep(_)
+    | AlgebriteStep(_)
     | EvalStep
     | Focus(_)
     | Forall(_)
```

</details>

<details>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="4022a5fe63a013dc7bffa8e809204d519c7c0750" -->

```diff
@@ -4902,6 +4902,9 @@ and proof_to_info_map =
       }),
       m,
     );
+  | AlgebriteStep(replacement) =>
+    let (_, replacement, m) = go_exp(replacement, m);
+    add(AlgebriteStep(replacement), m);
   | EvalStep => add(EvalStep, m)
   | Focus({ordinal, selector, body}) =>
     /* The selector is a pattern over the goal. Its `$e`/`$v`/`$x`
```

</details>

<details>
<summary><code>src/language/term/Equality.re</code></summary>

<!-- changetour:hunk file="src/language/term/Equality.re" baseBlob="c853e80ca269cf56f22eb247a0802c7d53e0e00c" -->

```diff
@@ -997,6 +997,8 @@ let equality =
         ) =>
         d1 == d2 && exp'(q1, q2) && inst'(n1, n2)
       | (AxiomStep(_), _) => false
+      | (AlgebriteStep(w1), AlgebriteStep(w2)) => exp'(w1, w2)
+      | (AlgebriteStep(_), _) => false
       | (EvalStep, EvalStep) => true
       | (EvalStep, _) => false
       | (
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="40b25c1565542da3595ec92454c7dee8a6f7bb31" -->

```diff
@@ -431,6 +434,7 @@ and map_proof_annotation: 'a 'b. ('a => 'b, proof_t('a)) => proof_t('b) =
             equality: exp(equality),
             instantiation: inst(instantiation),
           })
+        | AlgebriteStep(e) => AlgebriteStep(exp(e))
         | EvalStep => EvalStep
         | Focus({ordinal, selector, body}) =>
           Focus({
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="40b25c1565542da3595ec92454c7dee8a6f7bb31" -->

```diff
@@ -1300,6 +1304,10 @@ module Factory = (DefaultAnnotation: DefaultAnnotation) => {
         }),
       annotation: default_annotation(ann),
     };
+    let algebrite_step = (~ann=?, e): proof_t(DefaultAnnotation.t) => {
+      term: AlgebriteStep(e),
+      annotation: default_annotation(ann),
+    };
     let eval_step = (~ann=?, ()): proof_t(DefaultAnnotation.t) => {
       term: EvalStep,
       annotation: default_annotation(ann),
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="c9ed2b7da18f275a1c3d1a5fc7fc992359b7d58a" -->

```diff
@@ -5,6 +5,7 @@ type cls =
   | MultiHole
   | Seq
   | AxiomStep
+  | AlgebriteStep
   | EvalStep
   | Focus
   | Cases
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="c9ed2b7da18f275a1c3d1a5fc7fc992359b7d58a" -->

```diff
@@ -38,6 +39,7 @@ let rec cls_of_term: Grammar.proof_term('a) => cls =
   /* As `Exp.cls_of_term` does, report the form inside the parens. */
   | Parens(p) => cls_of_term(p.term)
   | AxiomStep(_) => AxiomStep
+  | AlgebriteStep(_) => AlgebriteStep
   | Cases(_, _) => Cases
   | Induction(_, _) => Induction
   | Forall(_, _) => Forall
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="c9ed2b7da18f275a1c3d1a5fc7fc992359b7d58a" -->

```diff
@@ -57,6 +59,7 @@ let show_cls: cls => string =
   | EmptyHole => "? (unfinished proof)"
   | Seq => "; (one step, then the next)"
   | AxiomStep => "rewrite"
+  | AlgebriteStep => "algebra"
   | Cases => "cases"
   | Induction => "induction"
   | Forall => "forall"
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="c9ed2b7da18f275a1c3d1a5fc7fc992359b7d58a" -->

```diff
@@ -87,6 +90,7 @@ let children = (p: t): list(t) =>
   | Invalid(_)
   | MultiHole(_)
   | AxiomStep(_)
+  | AlgebriteStep(_)
   | EvalStep => []
   | Seq(p1, p2) => [p1, p2]
   | Focus({body, _})
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="c9ed2b7da18f275a1c3d1a5fc7fc992359b7d58a" -->

```diff
@@ -111,6 +115,7 @@ let rec has_hole = (p: t): bool =>
   | Seq(_)
   | Parens(_)
   | AxiomStep(_)
+  | AlgebriteStep(_)
   | EvalStep
   | Focus(_)
   | Cases(_)
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="c9ed2b7da18f275a1c3d1a5fc7fc992359b7d58a" -->

```diff
@@ -182,6 +187,7 @@ let rec args_have_hole = (p: t): bool => {
   | Parens(p) => args_have_hole(p)
   | AxiomStep({equality, instantiation, direction: _}) =>
     exp(equality) || inst(instantiation)
+  | AlgebriteStep(e) => exp(e)
   | EvalStep => false
   | Focus({selector, _}) => exp(selector)
   | Cases(scrut, cases) =>
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="510bd0eec9cd7753f477f2e89db310242d647cec" -->

```diff
@@ -1459,6 +1459,7 @@ and Proof: {
                 instantiation,
               ),
           })
+        | AlgebriteStep(e) => AlgebriteStep(exp_map_term(e))
         | EvalStep => EvalStep
         | Focus({ordinal, selector, body}) =>
           Focus({
```

</details>

<details>
<summary><code>src/menhirParser/AST.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/AST.re" baseBlob="1aee2c1b9c68991d2eadd4776985644cc81e9df5" -->

```diff
@@ -206,6 +206,8 @@ and proof =
      end`. */
   | ProofAxiomWith(exp, exp, exp)
   | ProofAxiomRevWith(exp, exp, exp)
+  /* `algebra <replacement> end` */
+  | ProofAlgebrite(exp)
   | ProofEval
   /* `from <selector> [at <n>] do <proof> end` */
   | ProofFocus(option(int), exp, proof)
```

</details>

<details>
<summary><code>src/menhirParser/Conversion.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" baseBlob="9fd1525bb03e84f4a902695b3de47a2716ad1ec0" -->

```diff
@@ -672,6 +672,7 @@ and Proof: {
       axiom(Util.Direction.Right, ~instantiation=inst(v, i), eq)
     | ProofAxiomRevWith(eq, v, i) =>
       axiom(Util.Direction.Left, ~instantiation=inst(v, i), eq)
+    | ProofAlgebrite(e) => algebrite_step(Exp.of_menhir_ast(e))
     | ProofEval => eval_step()
     | ProofFocus(ordinal, selector, body) =>
       focus(~ordinal, Exp.of_menhir_ast(selector), of_menhir_ast(body))
```

</details>

<details>
<summary><code>src/menhirParser/Conversion.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" baseBlob="9fd1525bb03e84f4a902695b3de47a2716ad1ec0" -->

```diff
@@ -726,6 +727,7 @@ and Proof: {
       | (Left, Some((v, i))) =>
         AST.ProofAxiomRevWith(eq, Exp.of_core(v), Exp.of_core(i))
       };
+    | AlgebriteStep(e) => ProofAlgebrite(Exp.of_core(e))
     | EvalStep => ProofEval
     | Focus({ordinal, selector, body}) =>
       ProofFocus(
```

</details>

<details>
<summary><code>src/menhirParser/Lexer.mll</code></summary>

<!-- changetour:hunk file="src/menhirParser/Lexer.mll" baseBlob="093e9fb3882805f0dba872bb54d479ddf628c1f5" -->

```diff
@@ -29,7 +29,7 @@ let prover_keywords : (string, token) Stdlib.Hashtbl.t =
       ("generalize", GENERALIZE); ("have", HAVE); ("revert", REVERT);
       ("cases", CASES); ("induction", INDUCTION);
       ("alias", ALIAS); ("rewrite", REWRITE); ("rewriteleft", REWRITELEFT);
-      ("with", WITH);
+      ("algebra", ALGEBRA); ("with", WITH);
       ("from", FROM); ("at", AT); ("do", DO) ];
   t
 
```

</details>

<details>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="61ca2a4296317457e78792ccfece244d97e48b21" -->

```diff
@@ -131,6 +131,7 @@ open AST
 %token ALIAS
 %token REWRITE
 %token REWRITELEFT
+%token ALGEBRA
 %token WITH
 %token FROM
 %token DO
```

</details>

<details>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="61ca2a4296317457e78792ccfece244d97e48b21" -->

```diff
@@ -269,6 +270,7 @@ name:
     | ALIAS { "alias" }
     | REWRITE { "rewrite" }
     | REWRITELEFT { "rewriteleft" }
+    | ALGEBRA { "algebra" }
     | WITH { "with" }
     | FROM { "from" }
     | AT { "at" }
```

</details>

<details>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="61ca2a4296317457e78792ccfece244d97e48b21" -->

```diff
@@ -491,6 +493,7 @@ proof:
     | REWRITELEFT; eq = exp; END { ProofAxiomRev(eq) }
     | REWRITE; eq = exp; WITH; v = exp; SINGLE_EQUAL; i = exp; END { ProofAxiomWith(eq, v, i) }
     | REWRITELEFT; eq = exp; WITH; v = exp; SINGLE_EQUAL; i = exp; END { ProofAxiomRevWith(eq, v, i) }
+    | ALGEBRA; e = exp; END { ProofAlgebrite(e) }
     | x = IDENT { if String.equal x "step" then ProofEval else failwith ("Parse error: not a proof step: " ^ x) }
     | FROM; sel = exp; DO; pf = proof; END { ProofFocus(None, sel, pf) }
     | FROM; sel = exp; AT; n = INT; DO; pf = proof; END { ProofFocus(Some(Bigint.to_int_exn n), sel, pf) }
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" baseBlob="a4a8f1573271f3f43830361bf0d8352074c0a375" -->

```diff
@@ -665,6 +714,7 @@ let generalized = (goal: Picker.Goal.t, steps: list(Proof.t)): list(Proof.t) =>
     | Parens(_)
     | EvalStep
     | AxiomStep(_)
+    | AlgebriteStep(_)
     | Forall(_)
     | Assume(_)
     | Have(_)
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperPicker.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperPicker.re" baseBlob="1ec2c9ead6ed672252b8b2dd67a2f868bc6e4bba" -->

```diff
@@ -82,6 +85,7 @@ module Terms = {
     | Cases(_, _)
     | Induction(_, _)
     | AxiomStep(_)
+    | AlgebriteStep(_)
     | EvalStep
     | Focus(_) => None
     };
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="8f48f3823b5b8fd32fdb145c5501e6404bf14027" -->

```diff
@@ -111,6 +111,7 @@ let single_step = (focus: Proof.t): option(Proof.t) =>
     let inner = unparen(body);
     switch (inner.term) {
     | AxiomStep(_)
+    | AlgebriteStep(_)
     | EvalStep => Some(inner)
     | EmptyHole
     | Invalid(_)
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="8f48f3823b5b8fd32fdb145c5501e6404bf14027" -->

```diff
@@ -147,6 +148,7 @@ let passes_goal_through = (step: Proof.t): bool =>
   | Seq(_)
   | Parens(_)
   | AxiomStep(_)
+  | AlgebriteStep(_)
   | EvalStep
   | Focus(_)
   | Alias(_)
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="8f48f3823b5b8fd32fdb145c5501e6404bf14027" -->

```diff
@@ -194,6 +196,7 @@ let rec chain =
       |> Option.bind(_, ~f=(e: ProofMap.entry) => e.incoming)
       |> Option.map(~f=Exp.rep_id)
     | AxiomStep(_)
+    | AlgebriteStep(_)
     | EvalStep => Option.map(~f=Exp.rep_id, goal)
     | EmptyHole
     | Invalid(_)
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" baseBlob="8f48f3823b5b8fd32fdb145c5501e6404bf14027" -->

```diff
@@ -224,6 +227,7 @@ let rec chain =
     | Invalid(_)
     | MultiHole(_) => row(Hole)
     | AxiomStep(_)
+    | AlgebriteStep(_)
     | EvalStep => row(Step(Leaf))
     | Focus({body, _}) =>
       row(
```

</details>

<details>
<summary><code>src/web/view/StepperView.re</code></summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" baseBlob="e048c58ebb2b3d73e77c3b3da09ad7a6f3b0c8dd" -->

```diff
@@ -1068,6 +1074,7 @@ module View = {
     | AxiomStep({equality, direction, _}) =>
       (direction == Left ? "← " : "")
       ++ (ProofSyntax.exp_to_name(equality) |> Option.value(~default=""))
+    | AlgebriteStep(_) => "algebra"
     | EvalStep => "step"
     | Focus(_) =>
       Rows.single_step(step)
```

</details>

<details>
<summary><code>src/web/dune</code></summary>

<!-- changetour:hunk file="src/web/dune" baseBlob="63fab7b311f2ceba2f7bba70ccc3ceba974e699b" -->

```diff
@@ -24,7 +24,7 @@
  (name workerServer)
  (flags
   (:standard -open Core))
- (modules WorkerServer CoverageHook)
+ (modules WorkerServer CoverageHook CasJs)
  (wrapped false)
  (instrumentation
   (backend bisect_ppx))
```

</details>

<details>
<summary><code>src/web/dune</code></summary>

<!-- changetour:hunk file="src/web/dune" baseBlob="63fab7b311f2ceba2f7bba70ccc3ceba974e699b" -->

```diff
@@ -50,6 +50,7 @@
   Worker
   WorkerServer
   CoverageHook
+  CasJs
   Migrate_exercises)
  (libraries
   core
```

</details>

<details>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="94aef24ba009312a1a0f1bd7db0580bfc019ff7f" -->

```diff
@@ -808,6 +808,7 @@ let representatives = (cls: Proof.cls): list(Proof.t) =>
               )
             )
        )
+  | AlgebriteStep => [Proof.fresh(AlgebriteStep(some_exp()))]
   | EvalStep => [Proof.fresh(EvalStep)]
   | Focus => [
       Proof.fresh(
```

</details>

<details>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="94aef24ba009312a1a0f1bd7db0580bfc019ff7f" -->

```diff
@@ -853,6 +854,7 @@ let example_free = (cls: Proof.cls): bool =>
   | MultiHole => true
   | Seq
   | AxiomStep
+  | AlgebriteStep
   | EvalStep
   | Focus
   | Cases
```

</details>

<details>
<summary><code>test/evaluator/Test_Have.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Have.re" baseBlob="61c83b877cf950824e4bf9e22709230a6fe59c9d" -->

```diff
@@ -275,6 +275,7 @@ let rec find_have = (p: Proof.t): option(Proof.t) =>
   | Invalid(_)
   | MultiHole(_)
   | AxiomStep(_)
+  | AlgebriteStep(_)
   | EvalStep => None
   | Focus({body, _}) => find_have(body)
   };
```

</details>

<details>
<summary><code>test/evaluator/Test_HypothesisNaming.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_HypothesisNaming.re" baseBlob="3c70df1fe1a12e6c610979bf86a0dda441993434" -->

```diff
@@ -79,6 +79,7 @@ let rec find_revert = (p: Proof.t): option(Proof.t) =>
   | Invalid(_)
   | MultiHole(_)
   | AxiomStep(_)
+  | AlgebriteStep(_)
   | EvalStep => None
   | Focus({body, _}) => find_revert(body)
   };
```

</details>

<details>
<summary><code>test/evaluator/Test_ProofMap.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" baseBlob="6056d68a14d5e5a0efb2761783e2ba21338c2fd0" -->

```diff
@@ -164,6 +164,7 @@ module Harness = {
       | Invalid(_)
       | MultiHole(_)
       | AxiomStep(_)
+      | AlgebriteStep(_)
       | EvalStep => None
       | Focus({body, _}) => find_marked_sub(pm, body)
       };
```

</details>

<details>
<summary><code>test/evaluator/Test_StepSearch.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepSearch.re" baseBlob="41f0c4fb75b19e4364d251dd43e73e2a280fd9e5" -->

```diff
@@ -178,6 +181,7 @@ let tests = (
           let f = Fixture.mk(src);
           let row = first(f.rows);
           Search.Bridge.steps(
+            ~algebra=no_algebra,
             ~proof=f.theorem.proof,
             Fixture.goal(f, row),
             row,
```

</details>

<details>
<summary><code>test/evaluator/Test_StepSearch.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepSearch.re" baseBlob="41f0c4fb75b19e4364d251dd43e73e2a280fd9e5" -->

```diff
@@ -223,6 +227,7 @@ let tests = (
           "the step after the next is left without its part",
           ["from 2 + 3 do step end", "?"],
           Search.Bridge.steps(
+            ~algebra=no_algebra,
             ~proof=f.theorem.proof,
             Fixture.goal(f, row),
             row,
```

</details>

<details>
<summary><code>test/evaluator/Test_StepSearch.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepSearch.re" baseBlob="41f0c4fb75b19e4364d251dd43e73e2a280fd9e5" -->

```diff
@@ -532,6 +695,7 @@ let tests = (
                     budget := budget^ - 1;
                     budget^ >= 0;
                   },
+                ~algebra=no_algebra,
                 g,
                 s,
               ),
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperView.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperView.re" baseBlob="617a7d10bca6b9055c03314d9aa8abb59cfdd415" -->

```diff
@@ -292,14 +292,7 @@ module Walk = {
       "a step inserted before another heads the chain before the reparse",
       `Quick,
       () => {
-        let step = s =>
-          Proof.fresh(
-            Focus({
-              ordinal: None,
-              selector: parse_exp(s),
-              body: Proof.fresh(EvalStep),
-            }),
-          );
+        let step = s => Proof.fresh(AlgebriteStep(parse_exp(s)));
         let (a, b, c) = (step("1"), step("2"), step("3"));
         let (head, tail) =
           Rows.split(Proof.fresh(Seq(Proof.fresh(Seq(a, b)), c)));
```

</details>
