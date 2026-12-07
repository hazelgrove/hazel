---
schemaVersion: 1
prNumber: 3000
prOwner: hazelgrove
prRepo: hazel
baseSha: cf873e45d9159445f72e0864689b6b15a22a8216
headSha: c4542f3bb529e7a351e590113068c2290a52bdb4
---

# Termination: structural totality

Full β lets the prover contract a redex at any argument, so a rewrite must never bind a rule's variable to a term that may loop: divergence is ⊥, and no boolean side condition can rule it out. The checker gains a conservative test, structural totality, that accepts a recursive function only when every call shrinks one fixed argument. A failed test refuses the step outright, and the cursor inspector shows the same verdict as a badge on any expression.

## What counts as total

`Totality.check` walks an expression and fails, with a reason, whenever it can't see that evaluation stops. Its header fixes one meaning of total: a value you may evaluate and, if it is a function, apply anywhere on its domain. That is why a quantified function `f` counts as total while a bare `omega` does not. Totality is kept apart from definedness: `1/0` terminates in `err`, which stays a domain condition.

<details open>
<summary><code>src/language/proof/Totality.re</code> · The divergence gate: literals, constructors, builtins and applications of total parts pass; any fixpoint that isn't structurally recursive fails.</summary>

<!-- changetour:hunk file="src/language/proof/Totality.re" highlights="new:11-75" summary="The divergence gate: literals, constructors, builtins and applications of total parts pass; any fixpoint that isn't structurally recursive fails." baseBlob="21f4a1096e3bf054ae470c7067c3c346bd1aa5de" -->

```diff
@@ -0,0 +1,309 @@
+open Util;
+
+/* The structural-totality check: the proof checker's divergence gate.
+ *
+ * `check` conservatively decides "evaluating this expression cannot
+ * diverge". Divergence is ⊥: it can't be expressed as a boolean
+ * condition, so unlike a domain error it can never become an obligation,
+ * and the caller must refuse the step when this check fails. When
+ * unsure, the check fails with a reason.
+ *
+ * Totality
+ * --------
+ * "Total" means: you may evaluate it, and if it is a function you may
+ * apply it anywhere on its type's domain. There is no status of "total
+ * as a value but possibly looping as a function": a value you may not
+ * call is not a total value. So:
+ *   - a quantified binder of arrow type denotes a total map.
+ *     `forall f -> ... f(x) ...` is fine: both `f` and `f(x)` are total.
+ *     Instantiating such a binder at a looping closure (`omega`) is what
+ *     gets refused (ProofCheck.Gate.instantiations), not the use of the
+ *     binder.
+ *   - `fun x -> e` is total exactly when `e` is, with the pattern's
+ *     bindings assumed total (as values and, if arrow-typed, as maps).
+ *     Treating every lambda as a total value without looking at its body
+ *     would make `fun x -> omega(x)` total.
+ *   - a parameter of a function whose body we are walking is assumed
+ *     total, because the arguments were checked total first. This lets
+ *     `fold_left(xs, f, acc)` through: the builtin's body applies its
+ *     own `f` parameter, which stood for a total map at the call site.
+ *
+ * Totality is not definedness. `1/0` and `head([])` terminate in `err`,
+ * which DomainConditions turns into obligations. `fun x -> 1/x` is a
+ * total map here.
+ *
+ * What passes:
+ *   - literals, constructors, tuples/lists;
+ *   - variables: after substitution these are quantified binders,
+ *     lambda/fix parameters, or builtins, all total maps (above);
+ *   - lambdas whose body is total under the assumption that their
+ *     parameters are total;
+ *   - applications of total functions to total arguments, including
+ *     applications of abstract (quantified) functions;
+ *   - builtin applications (every Hazel builtin terminates; their
+ *     partiality is the domain scan's job);
+ *   - case/if with total scrutinee and all branches total.
+ *
+ * What fails:
+ *   - any reachable `FixF` that is not structurally recursive
+ *     (StructuralRecursion). Recursive `let`s are elaborated to `FixF`,
+ *     and evaluated environment values keep the `FixF` spine through
+ *     `Substitution.in_exp`, so one syntactic check covers `fix`,
+ *     recursive lets, and references to recursive definitions alike.
+ *     A structurally recursive fix passes: its body is walked with the
+ *     self-names assumed total (sound by well-founded induction on the
+ *     subterm order, since every recursive call strictly descends), so
+ *     the rest of the body is held to the same standard. A
+ *     non-structural fix fails with its own reason. This is why
+ *     `omega == omega` is refused even though `omega` is only a value
+ *     there: a looping map is not total.
+ *   - applying a variable that is definitely not of function type (the
+ *     term is ill-typed or unclassifiable);
+ *   - anything else we can't positively classify (holes, exotic forms).
+ *
+ * Quantified functions are total on their type's whole domain; there is
+ * no way to quantify over a function that is total only on part of it.
+ *
+ * The expression is expected to be environment-substituted
+ * (`Substitution.in_exp`) before calling: substitution inlines visible
+ * definitions (so non-recursive `let f = fun ...` applications can be
+ * checked through their bodies), erases closures, and leaves quantified
+ * binders as bare `Var`s. */
+
+[@deriving (show({with_path: false}), sexp, yojson)]
+type reason = string;
+
+let check =
+    (~statics: ProofStatics.t, ~ctx: Ctx.t, exp: Exp.t): result(unit, reason) => {
+  open Result.Syntax;
+  /* Could the variable `x` denote a function? Any variable that can be a
+   * function is assumed to be a total map, so this only rules out applying
+   * a name pinned to a non-function type (an ill-typed / unclassifiable
+   * term): by the statics at this occurrence, or else by the binder in
+   * `ctx`. Unknown types and names bound nowhere (lambda and fix
+   * parameters, whose binding site is inside the expression rather than in
+   * the surrounding context) are allowed. */
+  let may_be_function = (x: Exp.t, name: Var.t): bool => {
+    let typ =
+      switch (statics.typ(Exp.rep_id(x))) {
+      | Some(_) as typ => typ
+      | None =>
+        Ctx.lookup_var(ctx, name)
+        |> Option.map(~f=(entry: Ctx.var_entry) => entry.typ)
+      };
+    switch (Option.map(~f=Typ.term_of, typ)) {
+    | None => true
+    /* Definitely not a function. Everything else — arrows, unknowns,
+     * aliases, polymorphic and recursive types, wrappers — is allowed. */
+    | Some(Atom(_) | List(_) | Sum(_) | Prod(_) | Label(_) | ExplicitNonlabel) =>
+      false
+    | Some(_) => true
+    };
+  };
+  /* Builtins terminate. */
+  let is_builtin = (name: Var.t): bool =>
+    Option.is_some(Environment.lookup(Builtins.env_init, name));
+  /* `assumed`: names that may be treated as total, both as values and
+   * as maps, inside the term we are walking:
+   *   - self-names of enclosing structurally-recursive fixpoints (sound
+   *     by well-founded induction on the subterm order);
+   *   - parameters of any function whose body we walk, since the
+   *     arguments at the application site were checked total first, and
+   *     a quantified binder standing in an argument position denotes a
+   *     total map.
+   * Rebinding such a name shadows the assumption.
+   *
+   * Entering the body of a function or fixpoint, its parameters join
+   * `assumed`, shadowing any same-named outer assumption. */
+  let bind_total = (assumed: list(Var.t), p: Pat.t): list(Var.t) => {
+    let bound = Pat.bound_vars(p);
+    bound
+    @ List.filter(~f=n => !List.mem(bound, n, ~equal=String.equal), assumed);
+  };
+  /* On a reachable FixF: if it is structurally recursive, continue `k`
+   * into the body with the self-names assumed total; otherwise fail. */
+  let fix_gate =
+      (
+        ~assumed: list(Var.t),
+        fix: Exp.t,
+        p: Pat.t,
+        body: Exp.t,
+        k: (~assumed: list(Var.t), Exp.t) => result(unit, reason),
+      )
+      : result(unit, reason) =>
+    switch (StructuralRecursion.check(fix)) {
+    | Ok () => k(~assumed=bind_total(assumed, p), body)
+    | Error(r) =>
+      Error(
+        "the recursive function `"
+        ++ (
+          switch (p |> Pat.bindings |> Binding.variable_names) {
+          | [name, ..._] => name
+          | [] => "_"
+          }
+        )
+        ++ "` may diverge: it is recursive and not visibly structural ("
+        ++ r
+        ++ ")",
+      )
+    };
+  let rec go = (~assumed: list(Var.t), e: Exp.t): result(unit, reason) =>
+    switch (e |> Exp.term_of) {
+    /* Literals and other atomic values. */
+    | Atom(_)
+    | Constructor(_)
+    | BuiltinFun(_)
+    | Label(_)
+    | ExplicitNonlabel
+    | ListLit([])
+    | DrvQuote(_) => Ok()
+    /* A bare variable: after substitution these are quantified binders,
+     * lambda/fix parameters, or builtins, which all denote total maps
+     * (header). A looping closure is caught where a binder is
+     * instantiated (ProofCheck.Gate.instantiations). */
+    | Var(_) => Ok()
+    /* A lambda is total exactly when its body is, with the parameters
+     * assumed total (header). */
+    | Fun(p, body, _, _) => go(~assumed=bind_total(assumed, p), body)
+    | TypFun(_, body, _) => go(~assumed, body)
+    /* A structurally recursive fix unrolls to its body with itself (a
+     * total value, by the structural argument) bound, so check the body
+     * under that assumption. A non-structural fix is refused. */
+    | FixF(p, body, _) => fix_gate(~assumed, e, p, body, go)
+    /* Transparent wrappers. */
+    | Parens(e1)
+    | Projector(_, e1)
+    | Asc(e1, _)
+    | Filter(_, e1)
+    | Closure(_, e1)
+    | TyAlias(_, _, e1)
+    | Use(_, e1)
+    | Test(e1) => go(~assumed, e1)
+    /* Strict compound values and operators: total iff the children
+     * are. (`1/0` is `err`, not ⊥: the domain scan's job.) */
+    | ListLit(es)
+    | Tuple(es) => go_all(~assumed, es)
+    | TupLabel(e1, e2)
+    | Dot(e1, e2)
+    | TupleExtension(e1, e2)
+    | Cons(e1, e2)
+    | ListConcat(e1, e2)
+    | Seq(e1, e2)
+    | HintedTest(e1, e2)
+    | BinOp(_, e1, e2) =>
+      let* _ = go(~assumed, e1);
+      go(~assumed, e2);
+    | UnOp(_, e1) => go(~assumed, e1)
+    /* Non-recursive let (recursive lets carry a FixF in their definiens
+     * after elaboration). The let's bindings shadow any assumed
+     * self-names in its body, but the definiens was checked total, so
+     * they are themselves assumed total. */
+    | Let(p, e1, e2) =>
+      let* _ = go(~assumed, e1);
+      go(~assumed=bind_total(assumed, p), e2);
+    /* case/if: total if the scrutinee and all branches are. */
+    | If(e1, e2, e3) =>
+      let* _ = go(~assumed, e1);
+      let* _ = go(~assumed, e2);
+      go(~assumed, e3);
+    | Match(scrut, rules) =>
+      let* _ = go(~assumed, scrut);
+      List.fold_left(
+        ~f=
+          (acc, (p, rhs)) => {
+            let* _ = acc;
+            /* Pattern bindings destructure the (total) scrutinee. */
+            go(~assumed=bind_total(assumed, p), rhs);
+          },
+        ~init=Ok(),
+        rules,
+      );
+    | Ap(_, fn, arg) =>
+      let* _ = go(~assumed, arg);
+      go_ap(~assumed, ~depth=1, fn);
+    /* Everything else (holes, invalid text, deferrals, modules, quoted
+     * derivations with holes, type applications, ...) is refused. */
+    | EmptyHole
+    | Undefined
+    | Invalid(_)
+    | MultiHole(_)
+    | DynamicErrorHole(_)
+    | Deferral(_)
+    | LivelitName(_)
+    | TypAp(_)
+    | DeferredAp(_)
+    | Module(_)
+    | ModuleExp(_)
+    | Theorem(_)
+    | Forall(_) => Error("cannot establish that this expression terminates")
+    }
+  /* The head of an application spine. Arguments were already checked
+   * total, so a lambda head reduces to its body with its parameters
+   * assumed total (if one is a function it is a total map, so the body
+   * may apply it). `depth` counts the pending arguments: each lambda
+   * head consumes one, and an inner lambda reached with arguments still
+   * pending is itself applied. Without it,
+   * `(fun a -> fun b -> body)(x)(y)` would stop at the inner Fun as a
+   * value and never check `body`. */
+  and go_ap =
+      (~assumed: list(Var.t), ~depth: int, fn: Exp.t): result(unit, reason) =>
+    switch (fn |> Exp.term_of) {
+    | Parens(e1)
+    | Projector(_, e1)
+    | Asc(e1, _)
+    | Closure(_, e1) => go_ap(~assumed, ~depth, e1)
+    | Fun(p, body, _, _) =>
+      let assumed = bind_total(assumed, p);
+      depth <= 1
+        ? go(~assumed, body) : go_ap(~assumed, ~depth=depth - 1, body);
+    /* All Hazel builtins terminate (partiality is `err`, scanned by
+     * DomainConditions). */
+    | BuiltinFun(_) => Ok()
+    | Constructor(_) => Ok()
+    /* An applied structurally recursive fix terminates on total
+     * arguments; keep checking its body with the self-names assumed
+     * total. */
+    | FixF(p, body, _) =>
+      fix_gate(~assumed, fn, p, body, (~assumed, body) =>
+        go_ap(~assumed, ~depth, body)
+      )
+    /* Curried application: check the inner argument, keep unwrapping. */
+    | Ap(_, fn', arg') =>
+      let* _ = go(~assumed, arg');
+      go_ap(~assumed, ~depth=depth + 1, fn');
+    /* Applying a variable. Every function-typed name in scope denotes a
+     * total map:
+     *   - `assumed`: a recursive call of an enclosing structural fix,
+     *     or a parameter standing for an argument already checked total;
+     *   - a builtin, which terminates;
+     *   - otherwise a quantified binder, total by the quantifier's
+     *     meaning and enforced at instantiation.
+     * Only a name the statics have pinned to a non-function type is
+     * refused, as a term we can't classify. */
+    | Var(x) =>
+      if (List.mem(assumed, x, ~equal=String.equal)
+          || is_builtin(x)
+          || may_be_function(fn, x)) {
+        Ok();
+      } else {
+        Error(
+          "`"
+          ++ x
+          ++ "` is not a function here; cannot establish this application terminates",
+        );
+      }
+    | _ => Error("cannot establish that this application terminates")
+    }
+  and go_all =
+      (~assumed: list(Var.t), es: list(Exp.t)): result(unit, reason) =>
+    List.fold_left(
+      ~f=
+        (acc, e) => {
+          let* _ = acc;
+          go(~assumed, e);
+        },
+      ~init=Ok(),
+      es,
+    );
+  go(~assumed=[], exp);
+};
```

</details>

Recursion is the one hard case, and `StructuralRecursion` decides it. It tracks which variables are strict subterms of which parameter, and requires all recursive calls to agree on one decreasing position. Anything it does not positively understand, including mutual recursion and a self-name used other than as a call head, is refused with a reason that ends up in the badge's tooltip.

<details open>
<summary><code>src/language/proof/StructuralRecursion.re</code> · Structural-recursion detection: every recursive call must pass a strict subterm of the same parameter position.</summary>

<!-- changetour:hunk file="src/language/proof/StructuralRecursion.re" highlights="new:159-241" summary="Structural-recursion detection: every recursive call must pass a strict subterm of the same parameter position." baseBlob="a50ee8475232b597748062f3e158cd121f4eb8ab" -->

```diff
@@ -0,0 +1,407 @@
+/* Structural-recursion detection, the part of the divergence gate
+ * (Totality) that accepts recursive definitions.
+ *
+ * `check` conservatively decides whether a `FixF(self_pat, body, _)` is
+ * structurally recursive: every recursive call to the self-name inside
+ * the body passes, in some fixed argument position i (the same i for all
+ * call sites), a strict subterm of that position's parameter. "Strict
+ * subterm" is the classic syntactic notion: a variable bound by
+ * destructuring the parameter through at least one constructor layer
+ * (case patterns, destructuring lets, cons patterns `h :: t`, list
+ * literal patterns, or constructor patterns directly in a `fun` binder).
+ * When this holds, every recursive-call chain descends strictly in the
+ * well-founded subterm order on position i, so — provided everything
+ * else in the body terminates, which Totality.re verifies separately —
+ * evaluation terminates.
+ *
+ * What is tracked (per lexical scope):
+ *   - a status map: variable -> (param index, optional tuple component,
+ *     strict?). Parameters are seeded non-strict ("aliases"); casing on
+ *     an alias marks the pattern's bindings strict once the walk passes
+ *     under a constructor (`Ap`/`Cons`/`ListLit` pattern layers — depth
+ *     is transitive: `Ap(Lam(b), a)` marks both `b` and `a` strict);
+ *     casing on an already-strict variable marks even a bare-var
+ *     pattern strict (subterm-of-subterm).
+ *   - tuple parameters: `fun (a, b) -> ...` (or `case p | (a, b) => ...`
+ *     directly on parameter p) tracks components as (i, Some j); a call
+ *     `f((x, y))` is decreasing at (i, Some j) when component j is a
+ *     variable strict in (i, Some j). Components of a non-strict tuple
+ *     alias are themselves aliases, never strict (reconstructing the
+ *     same tuple must not pass).
+ *   - shadowing kills tracking: any rebinding of a tracked variable or
+ *     of the self-name (fun/let/case/fix patterns) removes it from the
+ *     maps in that scope.
+ *
+ * Refused:
+ *   - the self-name used anywhere other than as the head of a direct
+ *     application (passed along, rebound, returned bare);
+ *   - a call site with no decreasing position, or call sites whose
+ *     decreasing-position sets have empty intersection;
+ *   - mutual recursion (`fix (f, g) -> ...`, a tuple-bound fix): the
+ *     self pattern binds more than one name, and lexicographic or mutual
+ *     descent is not detected;
+ *   - a nested FixF inside the body that doesn't itself pass this check
+ *     (it is checked standalone, then its body is still walked for calls
+ *     to the outer self with the inner binders shadowed);
+ *   - any expression form the walk does not positively understand.
+ *
+ * Like Totality.check, the input is expected to be environment-
+ * substituted (Substitution.in_exp): other definitions are inlined
+ * (recursive ones surfacing their own FixF spine, handled as nested
+ * fixes), and only the self-name refers back to this fixpoint. */
+
+open Util;
+open Result.Syntax;
+
+[@deriving (show({with_path: false}), sexp, yojson)]
+type reason = string;
+
+/* Which parameter (and, for tuple parameters, which component) a
+ * tracked variable descends from. */
+type origin = {
+  param: int,
+  comp: option(int),
+};
+
+type status = {
+  origin,
+  strict: bool,
+};
+
+/* A candidate decreasing position at a call site. */
+type pos = (int, option(int));
+
+type env = list((Var.t, status));
+
+let shadow = (env: env, names: list(Var.t)): env =>
+  List.filter(
+    ~f=((n, _)) => !List.mem(names, n, ~equal=String.equal),
+    env,
+  );
+
+let var_status = (env: env, e: Exp.t): option(status) =>
+  switch (ProofSyntax.unwrap(e) |> Exp.term_of) {
+  | Var(x) => List.Assoc.find(env, x, ~equal=String.equal)
+  | _ => None
+  };
+
+/* Bindings introduced by matching a term of status `st` against pattern
+ * `p`. Constructor layers (Ap/Cons/ListLit) switch on strictness —
+ * transitively, so nested patterns like `Ap(Lam(b), a)` mark `b` strict
+ * through both layers. Tuple layers: strict components of a strict
+ * tuple stay strict (a component is a subterm); components of a
+ * non-strict parameter alias become component aliases (i, Some j) so
+ * tuple-passing recursion `f((b, n))` can be tracked; anything deeper
+ * is dropped (conservative — untracked, but still shadowed by the
+ * caller via Pat.bound_vars). */
+let rec pat_bind = (~origin: origin, ~strict: bool, p: Pat.t): env =>
+  switch (p |> Pat.term_of) {
+  | Parens(q)
+  | Projector(_, q)
+  | Asc(q, _)
+  | TupLabel(_, q) => pat_bind(~origin, ~strict, q)
+  | Var(x) => [
+      (
+        x,
+        {
+          origin,
+          strict,
+        },
+      ),
+    ]
+  | Ap(_, q) => pat_bind(~origin, ~strict=true, q)
+  | Cons(q1, q2) =>
+    pat_bind(~origin, ~strict=true, q1) @ pat_bind(~origin, ~strict=true, q2)
+  | ListLit(qs) =>
+    List.concat_map(~f=q => pat_bind(~origin, ~strict=true, q), qs)
+  | Tuple(qs) =>
+    if (strict) {
+      List.concat_map(~f=q => pat_bind(~origin, ~strict=true, q), qs);
+    } else if (Option.is_none(origin.comp)) {
+      List.concat(
+        List.mapi(
+          ~f=
+            (j, q) =>
+              pat_bind(
+                ~origin={
+                  param: origin.param,
+                  comp: Some(j),
+                },
+                ~strict=false,
+                q,
+              ),
+          qs,
+        ),
+      );
+    } else {
+      [];
+    }
+  /* Wild, atoms, nullary constructors, labels, holes: nothing tracked. */
+  | _ => []
+  };
+
+/* Uncurry an application spine: `f(a)(b)` -> (head f, [a, b]). */
+let uncurry = (e: Exp.t): (Exp.t, list(Exp.t)) => {
+  let rec go = (e: Exp.t, acc: list(Exp.t)) => {
+    let e = ProofSyntax.unwrap(e);
+    switch (e |> Exp.term_of) {
+    | Ap(_, fn, arg) => go(fn, [arg, ...acc])
+    | _ => (e, acc)
+    };
+  };
+  go(e, []);
+};
+
+/* The decreasing positions witnessed by one call's argument list:
+ * position k is valid when its actual argument is a variable strict in
+ * parameter k (or, for tuple arguments, has a component j that is a
+ * variable strict in (k, Some j)). */
+let valid_positions = (env: env, args: list(Exp.t)): list(pos) =>
+  List.concat(
+    List.mapi(
+      ~f=
+        (k, arg) =>
+          switch (ProofSyntax.unwrap(arg) |> Exp.term_of) {
+          | Var(x) =>
+            switch (List.Assoc.find(env, x, ~equal=String.equal)) {
+            | Some({origin: {param, comp: None}, strict: true})
+                when param == k => [
+                (k, None),
+              ]
+            | _ => []
+            }
+          | Tuple(comps) =>
+            List.concat(
+              List.mapi(
+                ~f=
+                  (j, c) =>
+                    switch (ProofSyntax.unwrap(c) |> Exp.term_of) {
+                    | Var(x) =>
+                      switch (List.Assoc.find(env, x, ~equal=String.equal)) {
+                      | Some({origin: {param, comp: Some(j')}, strict: true})
+                          when param == k && j' == j => [
+                          (k, Some(j)),
+                        ]
+                      | _ => []
+                      }
+                    | _ => []
+                    },
+                comps,
+              ),
+            )
+          | _ => []
+          },
+      args,
+    ),
+  );
+
+/* Walk the body accumulating, per recursive call, its set of valid
+ * decreasing positions. Errors are conservative refusals. */
+let rec check = (fix: Exp.t): result(unit, reason) =>
+  switch (ProofSyntax.unwrap(fix) |> Exp.term_of) {
+  | FixF(self_pat, body, _) =>
+    switch (self_pat |> Pat.bound_vars) {
+    /* `fix () -> ...`, `fix _ -> ...`: no self-name, so nothing can
+     * recur. Totality walks the body itself. */
+    | [] => Ok()
+    | [self] =>
+      let* possets = chain(~self, ~index=0, ~env=[], body);
+      switch (possets) {
+      | [] => Ok() /* no recursive calls at all */
+      | [first, ...rest] =>
+        let fixed =
+          List.fold_left(
+            ~f=
+              (acc, s) =>
+                List.filter(~f=p => List.mem(s, p, ~equal=Poly.equal), acc),
+            ~init=first,
+            rest,
+          );
+        if (List.is_empty(fixed)) {
+          Error(
+            "recursive calls to `"
+            ++ self
+            ++ "` do not all decrease on one fixed argument position",
+          );
+        } else {
+          Ok();
+        };
+      };
+    | _ =>
+      Error(
+        "the fixpoint binds several names at once (mutual recursion is not supported by structural-recursion detection)",
+      )
+    }
+  | _ => Error("not a fixpoint")
+  }
+
+/* Collect the curried parameter chain `fun p0 -> fun p1 -> ...`,
+ * seeding each parameter's bindings as (non-strict) aliases of
+ * position i — through constructor layers directly in the binder they
+ * are already strict subterms of the actual argument. */
+and chain =
+    (~self: Var.t, ~index: int, ~env: env, e: Exp.t)
+    : result(list(list(pos)), reason) =>
+  switch (ProofSyntax.unwrap(e) |> Exp.term_of) {
+  | Fun(p, body, _, _) =>
+    let bound = Pat.bound_vars(p);
+    if (List.mem(bound, self, ~equal=String.equal)) {
+      Ok([]) /* the self-name is shadowed by its own parameter */;
+    } else {
+      let env' =
+        pat_bind(
+          ~origin={
+            param: index,
+            comp: None,
+          },
+          ~strict=false,
+          p,
+        )
+        @ shadow(env, bound);
+      chain(~self, ~index=index + 1, ~env=env', body);
+    };
+  | _ => go(~self, ~env, e)
+  }
+
+and go =
+    (~self: Var.t, ~env: env, e: Exp.t): result(list(list(pos)), reason) => {
+  let go_all = (es: list(Exp.t)): result(list(list(pos)), reason) =>
+    List.fold_left(
+      ~f=
+        (acc, e) => {
+          let* xs = acc;
+          let* ys = go(~self, ~env, e);
+          Ok(xs @ ys);
+        },
+      ~init=Ok([]),
+      es,
+    );
+  /* Enter a subscope under pattern `p`, optionally seeding statuses for
+   * its bindings from the matched scrutinee's status. */
+  let under =
+      (~seed: option(status), p: Pat.t, e: Exp.t)
+      : result(list(list(pos)), reason) => {
+    let bound = Pat.bound_vars(p);
+    if (List.mem(bound, self, ~equal=String.equal)) {
+      Ok([]) /* self shadowed: no recursive calls possible below */;
+    } else {
+      let seeded =
+        switch (seed) {
+        | Some({origin, strict}) =>
+          /* Bindings under at least one constructor layer become
+           * strict; a bare alias of an already-strict variable is
+           * still strict (subterm of a subterm). */
+          pat_bind(~origin, ~strict, p)
+        | None => []
+        };
+      go(~self, ~env=seeded @ shadow(env, bound), e);
+    };
+  };
+  switch (e |> Exp.term_of) {
+  | Var(x) when String.equal(x, self) =>
+    Error(
+      "`"
+      ++ x
+      ++ "` escapes: it is used other than as the head of a direct call",
+    )
+  | Var(_)
+  | Atom(_)
+  | Constructor(_)
+  | BuiltinFun(_)
+  | Label(_)
+  | ExplicitNonlabel
+  | LivelitName(_)
+  | Undefined
+  | DrvQuote(_) => Ok([])
+  | Parens(e1)
+  | Projector(_, e1)
+  | Asc(e1, _)
+  | Filter(_, e1)
+  | Closure(_, e1)
+  | TyAlias(_, _, e1)
+  | Use(_, e1)
+  | TypAp(e1, _)
+  | Test(e1) => go(~self, ~env, e1)
+  | ListLit(es)
+  | Tuple(es) => go_all(es)
+  | TupLabel(e1, e2)
+  | Dot(e1, e2)
+  | TupleExtension(e1, e2)
+  | Cons(e1, e2)
+  | ListConcat(e1, e2)
+  | Seq(e1, e2)
+  | HintedTest(e1, e2) => go_all([e1, e2])
+  | BinOp(_, e1, e2) => go_all([e1, e2])
+  | UnOp(_, e1) => go(~self, ~env, e1)
+  | If(e1, e2, e3) => go_all([e1, e2, e3])
+  | DeferredAp(fn, args) => go_all([fn, ...args])
+  | Fun(p, body, _, _) => under(~seed=None, p, body)
+  | TypFun(_, body, _) => go(~self, ~env, body)
+  | Let(p, e1, e2) =>
+    let* r1 = go(~self, ~env, e1);
+    let* r2 = under(~seed=var_status(env, e1), p, e2);
+    Ok(r1 @ r2);
+  | Match(scrut, rules) =>
+    let* r0 = go(~self, ~env, scrut);
+    let seed = var_status(env, scrut);
+    List.fold_left(
+      ~f=
+        (acc, (p, rhs)) => {
+          let* xs = acc;
+          let* ys = under(~seed, p, rhs);
+          Ok(xs @ ys);
+        },
+      ~init=Ok(r0),
+      rules,
+    );
+  /* A nested fixpoint must itself be structurally recursive; its body
+   * is then still walked for calls to the outer self, with the inner
+   * binder shadowing. Totality re-checks the inner fix too, but this
+   * check must stand on its own. */
+  | FixF(p, body, _) =>
+    let* _ =
+      switch (check(e)) {
+      | Ok () => Ok([])
+      | Error(r) => Error("nested fixpoint: " ++ r)
+      };
+    let bound = Pat.bound_vars(p);
+    if (List.mem(bound, self, ~equal=String.equal)) {
+      Ok([]);
+    } else {
+      go(~self, ~env=shadow(env, bound), body);
+    };
+  | Ap(_) =>
+    let (head, args) = uncurry(e);
+    switch (head |> Exp.term_of) {
+    | Var(f) when String.equal(f, self) =>
+      /* Arguments may themselves contain recursive calls. */
+      let* inner = go_all(args);
+      let posset = valid_positions(env, args);
+      if (List.is_empty(posset)) {
+        Error(
+          "a recursive call to `"
+          ++ f
+          ++ "` passes no strict subterm of a parameter in any argument position",
+        );
+      } else {
+        Ok(inner @ [posset]);
+      };
+    | _ =>
+      let* rh = go(~self, ~env, head);
+      let* ra = go_all(args);
+      Ok(rh @ ra);
+    };
+  /* Holes, modules, theorems, quantifiers, invalid text, ... (Totality
+   * refuses them independently). */
+  | EmptyHole
+  | Invalid(_)
+  | MultiHole(_)
+  | DynamicErrorHole(_)
+  | Deferral(_)
+  | Module(_)
+  | ModuleExp(_)
+  | Theorem(_)
+  | Forall(_) =>
+    Error("contains a form structural-recursion detection does not analyze")
+  };
+};
```

</details>

The tests pin both sides of the line: structural recursion over ADTs, lists and nested patterns passes, and arithmetic descent such as `f(n - 1)` is refused. A second file covers functions as values: abstract functions and higher-order builtins pass, and instantiating a quantified function at a looping one does not.

<details>
<summary><code>test/evaluator/Test_StructuralRecursion.re</code> · Structural recursion tests: size over a term ADT, list recursion, nested pattern depth, and refused non-structural shapes.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StructuralRecursion.re" summary="Structural recursion tests: size over a term ADT, list recursion, nested pattern depth, and refused non-structural shapes." baseBlob="4b1a4dbfbe178432af3ba30c96bca4e04b814852" -->

```diff
@@ -0,0 +1,182 @@
+open Alcotest;
+open Language;
+open Test_ProofMap.Harness;
+
+/* Structural-recursion detection.
+ *
+ * StructuralRecursion.re recognizes fixpoints whose every recursive
+ * call passes, in one fixed argument position, a strict subterm of
+ * that position's parameter; Totality.re then lets such fixpoints (and
+ * their applications to total arguments) through the instantiation
+ * gate. Non-structural recursion must still be refused. */
+
+/* The instantiation passes the gate silently: no divergence mark, no
+ * obligations, fully Proven. */
+let expect_pass = (src: string): unit => {
+  let (pm, proof, obs) = obligations(src);
+  Alcotest.check(
+    Alcotest.bool,
+    "no PossiblyDivergentInstantiation mark",
+    false,
+    has_mark_kind(pm, proof, is_divergent_instantiation),
+  );
+  Alcotest.check(Alcotest.int, "zero obligations", 0, List.length(obs));
+  Alcotest.check(
+    Alcotest.bool,
+    "fully Proven",
+    true,
+    Poly.equal(ProofMap.full_status_of_proof(pm, proof), ProofMap.Proven),
+  );
+};
+
+/* The instantiation is refused: divergence mark, no obligations, not
+ * proven. */
+let expect_refused = (src: string): unit => {
+  let (pm, proof, obs) = obligations(src);
+  Alcotest.check(
+    Alcotest.bool,
+    "PossiblyDivergentInstantiation mark is emitted",
+    true,
+    has_mark_kind(pm, proof, is_divergent_instantiation),
+  );
+  Alcotest.check(
+    Alcotest.int,
+    "a refused step incurs no obligations",
+    0,
+    List.length(obs),
+  );
+  Alcotest.check(
+    Alcotest.option(bool),
+    "the refused proof is not proven",
+    None,
+    ProofMap.status_of_proof(pm, proof),
+  );
+};
+
+/* --- A Term-ADT decision procedure ------------------------------------ */
+
+/* `size` recurses on constructor payloads, the classic metatheory
+ * shape. */
+let test_term_adt_size_passes = () =>
+  expect_pass(
+    {|type Term = +Var(Int)+Lam(Term)+Ap(Term, Term) in let size = fun e -> case e | Var(n) => 1 | Lam(b) => 1 + size(b) | Ap(e1, e2) => 1 + size(e1) + size(e2) end in theorem t = forall x -> size(x) == size(x) proof from size(x) == size(x) do rewrite refl end end in t|},
+  );
+
+/* The same procedure written with surface `fix` (recursive `let`s
+ * elaborate to the same FixF; both spellings must pass). */
+let test_explicit_fix_passes = () =>
+  expect_pass(
+    {|type Term = +Var(Int)+Lam(Term)+Ap(Term, Term) in let size = fix f -> fun e -> case e | Var(n) => 1 | Lam(b) => 1 + f(b) | Ap(e1, e2) => 1 + f(e1) + f(e2) end in theorem t = forall x -> size(x) == size(x) proof from size(x) == size(x) do rewrite refl end end in t|},
+  );
+
+/* --- List recursion (the Ex_ReverseReverse shapes) ---------------------- */
+
+/* `snoc` recurses on the tail through `h :: t`; `rev` calls `snoc`
+ * (a nested, itself-structural fix after substitution) around its own
+ * structural call. */
+let test_snoc_rev_pass = () =>
+  expect_pass(
+    {|let snoc = fun xs -> fun y -> case xs | [] => [y] | h :: t => h :: snoc(t)(y) end in let rev = fun l -> case l | [] => [] | h :: t => snoc(rev(t))(h) end in theorem t = forall x -> rev(x) == rev(x) proof from rev(x) == rev(x) do rewrite refl end end in t|},
+  );
+
+/* --- Depth: strict subterms through nested pattern layers -------------- */
+
+/* `Ap(Lam(b), a)` binds `b` two constructor layers down; tracking is
+ * transitive, so `h(b)` passes. */
+let test_nested_pattern_depth_passes = () =>
+  expect_pass(
+    {|type Term = +Var(Int)+Lam(Term)+Ap(Term, Term) in let h = fun e -> case e | Ap(Lam(b), a) => h(b) | Ap(e1, e2) => 0 | Lam(b) => 0 | Var(n) => 0 end in theorem t = forall x -> h(x) == h(x) proof from h(x) == h(x) do rewrite refl end end in t|},
+  );
+
+/* Casing on an already-strict variable: bindings stay strict
+ * (subterm-of-subterm), one case at a time. */
+let test_two_step_case_passes = () =>
+  expect_pass(
+    {|type Term = +Var(Int)+Lam(Term)+Ap(Term, Term) in let h = fun e -> case e | Ap(l, a) => case l | Lam(b) => h(b) | Var(n) => 0 | Ap(e1, e2) => h(e1) end | Lam(b) => 0 | Var(n) => 0 end in theorem t = forall x -> h(x) == h(x) proof from h(x) == h(x) do rewrite refl end end in t|},
+  );
+
+/* --- Non-structural recursion is refused ----------------------------- */
+
+/* `n - 1` is arithmetic, not a subterm. */
+let test_arithmetic_recursion_refused = () =>
+  expect_refused(
+    {|let f = fun n -> if n > 0 then f(n - 1) else 0 in theorem t = f(1) == f(1) proof from f(1) == f(1) do rewrite refl end end in t|},
+  );
+
+/* `f(e)` passes the parameter itself, which is not strict. */
+let test_self_argument_refused = () =>
+  expect_refused(
+    {|let f = fun e -> f(e) in theorem t = f(1) == f(1) proof from f(1) == f(1) do rewrite refl end end in t|},
+  );
+
+/* A reconstructed argument (`Ap(e1, e1)` builds a new term of the
+ * same size) is not a subterm. */
+let test_reconstructed_argument_refused = () =>
+  expect_refused(
+    {|type Term = +Var(Int)+Lam(Term)+Ap(Term, Term) in let f = fun e -> case e | Var(n) => 0 | Lam(b) => f(b) | Ap(e1, e2) => f(Ap(e1, e1)) end in theorem t = f(Var(1)) == f(Var(1)) proof from f(Var(1)) == f(Var(1)) do rewrite refl end end in t|},
+  );
+
+/* Each call decreases somewhere, but not in one fixed position. */
+let test_inconsistent_positions_refused = () =>
+  expect_refused(
+    {|let g = fun a -> fun b -> case a | [] => 0 | h :: t => case b | [] => g(t)(b) | j :: u => g(a)(u) end end in theorem t = g([1])([2]) == g([1])([2]) proof from g([1])([2]) == g([1])([2]) do rewrite refl end end in t|},
+  );
+
+/* Shadowing kills the strict-subterm status: `t` is rebound before
+ * the call. */
+let test_shadowed_subterm_refused = () =>
+  expect_refused(
+    {|let s = fun l -> case l | [] => 0 | h :: t => let t = [] in s(t) end in theorem t = s([1]) == s([1]) proof from s([1]) == s([1]) do rewrite refl end end in t|},
+  );
+
+let tests = (
+  "Evaluator.StructuralRecursion",
+  [
+    test_case(
+      "Term-ADT size passes the instantiation gate",
+      `Quick,
+      test_term_adt_size_passes,
+    ),
+    test_case(
+      "explicit fix spelling passes",
+      `Quick,
+      test_explicit_fix_passes,
+    ),
+    test_case("snoc/rev list recursion passes", `Quick, test_snoc_rev_pass),
+    test_case(
+      "strict subterm through nested pattern layers passes",
+      `Quick,
+      test_nested_pattern_depth_passes,
+    ),
+    test_case(
+      "casing on an already-strict variable stays strict",
+      `Quick,
+      test_two_step_case_passes,
+    ),
+    test_case(
+      "arithmetic recursion is refused",
+      `Quick,
+      test_arithmetic_recursion_refused,
+    ),
+    test_case(
+      "passing the parameter itself is refused",
+      `Quick,
+      test_self_argument_refused,
+    ),
+    test_case(
+      "passing a re-constructed term is refused",
+      `Quick,
+      test_reconstructed_argument_refused,
+    ),
+    test_case(
+      "inconsistent decreasing positions are refused",
+      `Quick,
+      test_inconsistent_positions_refused,
+    ),
+    test_case(
+      "rebinding the subterm variable defeats the call",
+      `Quick,
+      test_shadowed_subterm_refused,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/evaluator/Test_FunctionTotality.re</code> · Function totality tests: abstract functions, higher-order builtins, totality versus definedness, and refusals.</summary>

<!-- changetour:hunk file="test/evaluator/Test_FunctionTotality.re" summary="Function totality tests: abstract functions, higher-order builtins, totality versus definedness, and refusals." baseBlob="5c6f58c36241d7f9ef189c060588cfeaa99dfa99" -->

```diff
@@ -0,0 +1,269 @@
+open Alcotest;
+open Language;
+open Test_Evaluator_Prelude;
+open Test_ProofMap.Harness;
+
+/* Totality of functions (see the Totality.re header).
+ *
+ * "Total" means one thing: you may evaluate it, and if it is a function
+ * you may apply it on its type's domain. There is no "total as a value
+ * but possibly looping as a function".
+ *
+ * So a quantified binder of arrow type is a total map: `forall f -> ...`
+ * licenses `f(x)` and `fold_left(xs, f, acc)`. What is refused is
+ * instantiating such a binder at a looping closure, and any term that
+ * reaches a non-structural fixpoint at all, including a bare `omega`,
+ * since a looping map is not a total value.
+ *
+ * Totality is not definedness: `1/0` and `head([])` terminate (in
+ * `err`), so they stay DomainConditions obligations. `inv = fun x ->
+ * 1/x` is a total map here. */
+
+let marks_of = (pm: ProofMap.t, proof: Proof.t): string =>
+  switch (find_marked_sub(pm, proof)) {
+  | Some((_, marks)) =>
+    String.concat(~sep="; ", List.map(~f=ProofMark.show, marks))
+  | None => "<no marks>"
+  };
+
+/* Passes the gate silently: no divergence mark, no obligations, and the
+ * theorem is fully Proven. */
+let expect_pass = (src: string): unit => {
+  let (pm, proof, obs) = obligations(src);
+  Alcotest.check(
+    Alcotest.bool,
+    "no PossiblyDivergentInstantiation mark, got: " ++ marks_of(pm, proof),
+    false,
+    has_mark_kind(pm, proof, is_divergent_instantiation),
+  );
+  Alcotest.check(Alcotest.int, "zero obligations", 0, List.length(obs));
+  switch (ProofMap.full_status_of_proof(pm, proof)) {
+  | ProofMap.Proven => ()
+  | other =>
+    Alcotest.fail(
+      "expected fully Proven, got: "
+      ++ ProofMap.show_full_status(other)
+      ++ "\nmarks: "
+      ++ marks_of(pm, proof),
+    )
+  };
+};
+
+/* Refused: divergence mark, no obligations (divergence is never an
+ * obligation), not proven. */
+let expect_refused = (src: string): unit => {
+  let (pm, proof, obs) = obligations(src);
+  Alcotest.check(
+    Alcotest.bool,
+    "PossiblyDivergentInstantiation mark is emitted, marks: "
+    ++ marks_of(pm, proof),
+    true,
+    has_mark_kind(pm, proof, is_divergent_instantiation),
+  );
+  Alcotest.check(
+    Alcotest.int,
+    "a refused step incurs no obligations",
+    0,
+    List.length(obs),
+  );
+  Alcotest.check(
+    Alcotest.option(bool),
+    "the refused proof is not proven",
+    None,
+    ProofMap.status_of_proof(pm, proof),
+  );
+};
+
+/* --- An abstract function is applicable ------------------------------ */
+
+/* `forall f -> forall x -> f(x) == f(x)`: neither the arrow-typed `f`
+ * nor `f(x)`, which has no visible definition, is refused. Both binders
+ * are annotated so this tests the divergence gate alone (an unannotated
+ * induction scrutinee is gated separately). */
+let test_abstract_function_applied = () =>
+  expect_pass(
+    {|theorem t = forall f: (Int -> Int) -> forall x: Int -> f(x) == f(x) proof from f(x) == f(x) do rewrite refl end end in t|},
+  );
+
+/* --- Higher-order builtins -------------------------------------------- */
+
+/* A concrete function through `fold_left`. `fold_left` is itself a
+ * (structural) Hazel fixpoint whose body applies its own `f`
+ * parameter, so this exercises the "parameters of a walked body are
+ * assumed total" rule even with no abstract function in sight. */
+let test_fold_left_concrete_function = () =>
+  expect_pass(
+    {|let add1 = fun (acc, _) -> acc + 1 in theorem t = forall xs: [Int] -> forall acc: Int -> fold_left(xs, add1, acc) == fold_left(xs, add1, acc) proof from fold_left(xs, add1, acc) == fold_left(xs, add1, acc) do rewrite refl end end in t|},
+  );
+
+/* An abstract `f` through `fold_left`. Walking
+ * `fold_left`'s body reaches `f(acc, x)` where `f` is the builtin's own
+ * parameter, standing for the quantified `f` we passed in — a total map,
+ * so the application is licensed. */
+/* TODO: the defining equation
+ * `fold_left(x :: xs, f, acc) == fold_left(xs, f, f(acc, x))` is not
+ * derivable: `eval fold_left(x :: xs, f, acc) at 0` inlines the
+ * builtin's fixpoint body but doesn't step the `case` on a symbolic
+ * `x :: xs`, so the step lands on an unreduced beta-redex and the
+ * following `refl` reports `PatternNotFound`. That is a limit of
+ * `step`, not of totality, so this file tests `E == E` instead. */
+let test_fold_left_abstract_function = () =>
+  expect_pass(
+    {|theorem t = forall f: ((Int, Int) -> Int) -> forall x: Int -> forall xs: [Int] -> forall acc: Int -> fold_left(x :: xs, f, acc) == fold_left(x :: xs, f, acc) proof from fold_left(x :: xs, f, acc) == fold_left(x :: xs, f, acc) do rewrite refl end end in t|},
+  );
+
+/* --- Totality is not definedness -------------------------------------- */
+
+/* `inv` divides. Division terminates (in `err` at 0), so `inv` is a
+ * total map and `inv == inv` needs no divergence mark.
+ * The `y != 0` side of it is DomainConditions' business, and there is
+ * no division to scan in `inv == inv` itself. */
+let test_inv_refl_no_divergence = () =>
+  expect_pass(
+    {|let inv = fun x -> 1 / x in theorem t = inv == inv proof from inv == inv do rewrite refl end end in t|},
+  );
+
+/* The plainest first-order instantiation passes. */
+let test_first_order_var_refl = () =>
+  expect_pass(
+    {|theorem t = forall x -> x == x proof from x == x do rewrite refl end end in t|},
+  );
+
+/* --- Refusals --------------------------------------------------------- */
+
+/* Non-structural (arithmetic) recursion: `n - 1` is not a subterm. */
+let test_nonstructural_recursion_refused = () =>
+  expect_refused(
+    {|let f = fun n -> if n > 0 then f(n - 1) else 0 in theorem t = f(1) == f(1) proof from f(1) == f(1) do rewrite refl end end in t|},
+  );
+
+/* `omega` as a value: a looping map is not total, so `omega == omega`
+ * is refused even though nothing is applied. */
+let test_omega_as_value_refused = () =>
+  expect_refused(
+    {|let omega = fun x -> omega(x) in theorem t = omega == omega proof from omega == omega do rewrite refl end end in t|},
+  );
+
+/* A lambda whose body loops is not a total value either: Totality
+ * looks at lambda bodies. */
+let test_lambda_with_divergent_body_refused = () =>
+  expect_refused(
+    {|let omega = fun x -> omega(x) in theorem t = (fun y -> omega(y)) == (fun y -> omega(y)) proof from (fun y -> omega(y)) == (fun y -> omega(y)) do rewrite refl end end in t|},
+  );
+
+/* --- Instantiating a quantified function at a diverging function ------ */
+
+/* The quantifier ranges over total maps, so the obligation to be total
+ * lands here: `lem`'s `f` may not be instantiated at `omega`. */
+let omega_lem =
+  "let omega = fun x -> omega(x) in "
+  /* A theorem statement's outer binders are auto-introduced
+   * (ProofCheck.peel_stmt_binders), so no explicit `forall f =>` step. */
+  ++ "theorem lem = forall f: (Int -> Int) -> f(0) == f(0) proof from f(0) == f(0) do rewrite refl end end in ";
+
+let test_lemma_is_proven = () => {
+  let (state, _, elab) = omega_lem ++ "lem" |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of_named("lem", elab);
+  switch (ProofMap.full_status_of_proof(pm, proof)) {
+  | ProofMap.Proven => ()
+  | other =>
+    Alcotest.fail(
+      "the quantified-function lemma should be Proven, got: "
+      ++ ProofMap.show_full_status(other)
+      ++ "\nmarks: "
+      ++ marks_of(pm, proof),
+    )
+  };
+};
+
+/* Mirrors Test_Instantiation's `with n = bad(1)` fixture, with the
+ * instantiated binder function-typed: `h` appears only in the
+ * antecedent, so the target `inc(2)` leaves it underdetermined and
+ * `with h = omega` is what supplies it — straight into the gate.
+ * (The lemma itself is a hole here; the Proven quantified-function
+ * lemma is covered by `test_lemma_is_proven` above.) */
+let test_instantiation_at_omega_refused = () => {
+  let src =
+    "let omega = fun x -> omega(x) in "
+    ++ "let inc = fun x -> x + 1 in "
+    ++ "theorem lem = forall h: (Int -> Int) -> h(1) == 1 ==> inc(2) == 3 proof ? in "
+    ++ "theorem g = inc(2) == 3 proof from inc(2) do rewrite lem with h = omega end end in g";
+  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
+  let pm = EvaluatorState.get_proof_map(state);
+  let proof = proof_of_named("g", elab);
+  if (!has_mark_kind(pm, proof, is_divergent_instantiation)) {
+    Alcotest.fail(
+      "instantiating a quantified function at `omega` should be refused\n"
+      ++ dump(pm, proof),
+    );
+  };
+};
+
+/* The same with no annotations: this doesn't depend on the statics
+   having resolved the binder's type. */
+let test_abstract_function_applied_unannotated = () =>
+  expect_pass(
+    {|theorem t = forall f -> forall x -> f(x) == f(x) proof from f(x) == f(x) do rewrite refl end end in t|},
+  );
+
+let tests = (
+  "Evaluator.FunctionTotality",
+  [
+    test_case(
+      "an abstract quantified function is applicable",
+      `Quick,
+      test_abstract_function_applied,
+    ),
+    test_case(
+      "an unannotated abstract function is applicable",
+      `Quick,
+      test_abstract_function_applied_unannotated,
+    ),
+    test_case(
+      "fold_left with a concrete function passes",
+      `Quick,
+      test_fold_left_concrete_function,
+    ),
+    test_case(
+      "fold_left with an abstract function passes",
+      `Quick,
+      test_fold_left_abstract_function,
+    ),
+    test_case(
+      "inv == inv needs no divergence mark",
+      `Quick,
+      test_inv_refl_no_divergence,
+    ),
+    test_case(
+      "first-order forall x -> x == x still passes",
+      `Quick,
+      test_first_order_var_refl,
+    ),
+    test_case(
+      "non-structural recursion is still refused",
+      `Quick,
+      test_nonstructural_recursion_refused,
+    ),
+    test_case(
+      "omega as a value is refused",
+      `Quick,
+      test_omega_as_value_refused,
+    ),
+    test_case(
+      "a lambda with a divergent body is refused",
+      `Quick,
+      test_lambda_with_divergent_body_refused,
+    ),
+    test_case(
+      "the quantified-function lemma is Proven",
+      `Quick,
+      test_lemma_is_proven,
+    ),
+    test_case(
+      "instantiating at omega is refused",
+      `Quick,
+      test_instantiation_at_omega_refused,
+    ),
+  ],
+);
```

</details>

## Refusing a possibly divergent instantiation

The check runs where a rule's variables are bound. `Gate.instantiations` replaces the old `instantiation_conditions`: it first refuses any instantiation that is possibly unevaluated or not total, and only then scans the rest for domain conditions. The check runs on a copy with the environment substituted, so it sees the bodies of the definitions an instantiation calls. Refusal is a mark, not an obligation, because no proposition about a looping term could be discharged.

<details open>
<summary><code>src/language/proof/ProofCheck.re</code> · Gate.instantiations: refuse a non-total instantiation, else return its domain conditions; denotes_value for later use.</summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" summary="Gate.instantiations: refuse a non-total instantiation, else return its domain conditions; denotes_value for later use." baseBlob="9255dbb7d6a8c16a979a2f77e85e469f44cd3f39" -->

```diff
@@ -237,16 +237,73 @@ let cited_name =
   | None => Ok(None)
   };
 
-/* Domain errors (err) can be stated as booleans: the domain scan's
- * conditions of the instantiations an axiom or lemma step's match bound
- * are incurred as ordinary obligations. Eval steps have no gates: they
- * preserve denotation. Common instantiations (x := y, x := 2,
- * x := a + b) scan to nothing. */
-let instantiation_conditions =
-    (instantiations: list((Var.t, Exp.t))): list(Exp.t) =>
-  instantiations
-  |> List.concat_map(~f=((_, e)) => DomainConditions.scan(e))
-  |> DomainConditions.dedup;
+/* Definedness gates.
+ *
+ * Divergence (⊥) is never a boolean obligation: a failed
+ * structural-totality check refuses the step (the PossiblyDivergent*
+ * marks). Domain errors (err) can be stated as booleans: the domain
+ * scan's conditions are incurred as ordinary obligations. Eval steps
+ * have no gates: they preserve denotation. */
+module Gate = {
+  /* For the instantiations an axiom or lemma step's match bound: each
+   * must be structurally total; `Error(var)` names the first that is not,
+   * and the step is refused. Otherwise `Ok(conditions)` carries the
+   * domain scan of the instantiations. Common instantiations (x := y,
+   * x := 2, x := a + b) pass and scan to nothing. */
+  let instantiations =
+      (
+        ~statics: ProofStatics.t,
+        ~ctx: SemanticCtx.t,
+        instantiations: list((Var.t, Exp.t)),
+      )
+      : result(list(Exp.t), Var.t) => {
+    let env = SemanticCtx.get_env(ctx);
+    /* Totality reads the bodies of the definitions an instantiation
+     * calls, so it checks a copy with them substituted: recursive ones
+     * surface their FixF spine, and quantified binders stay bare Vars. */
+    let divergent =
+      List.find_map(
+        ~f=
+          ((n, e)) =>
+            switch (
+              SemanticCtx.unevaluated_in(ctx, e)
+              |> Option.map(~f=_ => Error("unevaluated"))
+              |> Option.value_or_thunk(~default=() =>
+                   Totality.check(
+                     ~statics,
+                     ~ctx=SemanticCtx.get_ctx(ctx),
+                     Substitution.in_exp(env, e),
+                   )
+                 )
+            ) {
+            | Ok () => None
+            | Error(_) => Some(n)
+            },
+        instantiations,
+      );
+    switch (divergent) {
+    | Some(n) => Error(n)
+    | None =>
+      Ok(
+        instantiations
+        |> List.concat_map(~f=((_, e)) => DomainConditions.scan(e))
+        |> DomainConditions.dedup,
+      )
+    };
+  };
+};
+
+/* Does `e` denote a value in `ctx`: no possibly-unevaluated variable,
+ * and structurally total? */
+let denotes_value = (~statics, ~ctx: SemanticCtx.t, e: Exp.t): bool =>
+  Option.is_none(SemanticCtx.unevaluated_in(ctx, e))
+  && Result.is_ok(
+       Totality.check(
+         ~statics,
+         ~ctx=SemanticCtx.get_ctx(ctx),
+         Substitution.in_exp(SemanticCtx.get_env(ctx), e),
+       ),
+     );
 
 // Binders
 
```

</details>

<details open>
<summary><code>src/language/proof/ProofCheck.re</code> · An axiom step returns PossiblyDivergentInstantiation instead of obligations when the gate refuses.</summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" summary="An axiom step returns PossiblyDivergentInstantiation instead of obligations when the gate refuses." baseBlob="9255dbb7d6a8c16a979a2f77e85e469f44cd3f39" -->

```diff
@@ -446,28 +503,39 @@ module Axiom = {
       };
     let* (out, conditions, instantiations) =
       apply(~statics, ~ctx, ~direction, ~equality, ~instantiation, goal);
-    /* A condition that is both a premise and a domain condition is
-     * shown once, as the premise the rule states. */
-    let premises = DomainConditions.dedup(conditions);
-    let domain_conditions =
-      instantiation_conditions(instantiations)
-      |> List.filter(~f=c => !List.exists(~f=Exp.fast_equal(c), premises));
-    let obligations =
-      List.map(
-        ~f=Discharge.obligation(~step, ~ctx, ~origin, ~kind=Premise),
-        premises,
+    switch (Gate.instantiations(~statics, ~ctx, instantiations)) {
+    | Error(var) =>
+      Error(
+        PossiblyDivergentInstantiation({
+          equality,
+          var,
+        }),
       )
-      @ List.map(
-          ~f=Discharge.obligation(~step, ~ctx, ~origin, ~kind=Definedness),
-          domain_conditions,
-        );
-    Ok((rewritten(out), obligations));
+    | Ok(domain_conditions) =>
+      /* A condition that is both a premise and a domain condition is
+       * shown once, as the premise the rule states. */
+      let premises = DomainConditions.dedup(conditions);
+      let domain_conditions =
+        DomainConditions.dedup(domain_conditions)
+        |> List.filter(~f=c => !List.exists(~f=Exp.fast_equal(c), premises));
+      let obligations =
+        List.map(
+          ~f=Discharge.obligation(~step, ~ctx, ~origin, ~kind=Premise),
+          premises,
+        )
+        @ List.map(
+            ~f=Discharge.obligation(~step, ~ctx, ~origin, ~kind=Definedness),
+            domain_conditions,
+          );
+      Ok((rewritten(out), obligations));
+    };
   };
 };
 
 /* Full β: a redex contracts whatever its argument is, a diverging or
  * unfinished one included, since there is no function extensionality to
- * make that unsound. The redexes, at the root of the goal:
+ * make that unsound (a `fun`'s parameter is never taken to be a value:
+ * `check_focus`). The redexes, at the root of the goal:
  *   - a lambda, or a named function, recursive or not, applied to
  *     anything. A recursive definition is unrolled once, and the goal
  *     names it again afterwards (`Definitions.fold`), so `len(x :: t)`
```

</details>

<details open>
<summary><code>src/language/proof/ProofMark.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofMark.re" baseBlob="773023bf2d14eceed0c6f12db9f16f38ea0d397d" -->

```diff
@@ -46,6 +46,14 @@ type t =
       equality: string,
       var: string,
     })
+  /* Axiom: a metavariable instantiation could not be shown
+   * structurally total (Totality.check). Divergence is ⊥, which no
+   * boolean obligation can rule out. `var` is the rule metavariable whose
+   * instantiation failed. */
+  | PossiblyDivergentInstantiation({
+      equality: string,
+      var: string,
+    })
   /* Focus: the goal has fewer than `ordinal` matches of `selector`. */
   | PatternNotFound({
       selector: Exp.t,
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/ProofMarkView.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/ProofMarkView.re" baseBlob="aaa89fada358946bcd8bb2476e8c45acfed9dcb4" -->

```diff
@@ -93,6 +93,15 @@ let message = (~globals, m: ProofMark.t): list(Node.t) => {
         ++ "\" matched, but quantified variables remain undetermined; supply an explicit instantiation.",
       ),
     ]
+  | PossiblyDivergentInstantiation({equality, var}) => [
+      text(
+        "Applying \""
+        ++ equality
+        ++ "\" here instantiates "
+        ++ var
+        ++ " at an expression that may not terminate.",
+      ),
+    ]
   | PatternNotFound({selector, ordinal: 1}) => [
       text("Could not find "),
       view_exp_box(selector),
```

</details>

The axiom header now names both guards, since a self-negating recursive call is no longer an open hole in soundness.

<details open>
<summary><code>src/language/proof/Axioms.re</code></summary>

<!-- changetour:hunk file="src/language/proof/Axioms.re" baseBlob="6e591432fd93143dab86c957b66cce56bbef12c7" -->

```diff
@@ -14,11 +14,11 @@
  * a term that unfolds into an equation no value satisfies, like a
  * recursive `p()` that steps to `!p()`, and a law that fails at some
  * value of its type, like a division law at a zero divisor. What guards
- * the second is the check on what a rule's variables are matched to
- * (`ProofCheck.instantiation_conditions`: DomainConditions incurs the
- * domain conditions of the partial operations in it). Nothing guards
- * the first yet. To test an axiom, try to derive `true == false`, with
- * a self-negating call like `p` above.
+ * both is the check on what a rule's variables are matched to
+ * (`ProofCheck.Gate.instantiations`: Totality refuses a possibly
+ * divergent term, and DomainConditions incurs the domain conditions of
+ * the partial operations in it). To test an axiom, try to derive
+ * `true == false`, with a self-negating call like `p` above.
  *
  * Keep the name list in sync with `Statics.initial_theorems`. */
 
```

</details>

Existing definedness and instantiation tests gain the negative check: a common instantiation draws no divergence mark, and a call to a general-recursive function, matched or supplied with `with`, is refused with no obligations.

<details open>
<summary><code>test/evaluator/Test_Definedness.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Definedness.re" baseBlob="714dee395506800798c686f808d2009c02eda37e" -->

```diff
@@ -6,8 +6,10 @@ open Poly;
 
 /* Definedness gates.
  *
- * The domain scan (DomainConditions.re) turns partial-primitive
- * applications into ordinary boolean obligations. */
+ * Structural totality (Totality.re) refuses possibly-divergent
+ * instantiations/scrutinees with marks; the domain scan
+ * (DomainConditions.re) turns partial-primitive applications into
+ * ordinary boolean obligations. */
 
 let check_count = (msg, expected, obs) =>
   Alcotest.check(Alcotest.int, msg, expected, List.length(obs));
```

</details>

<details open>
<summary><code>test/evaluator/Test_Definedness.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Definedness.re" baseBlob="714dee395506800798c686f808d2009c02eda37e" -->

```diff
@@ -59,11 +61,17 @@ let test_parenthesized_binder_still_peels = () => {
 /* --- Instantiations that need nothing ------------------------------- */
 
 /* The common instantiations, a quantified variable or a sum of them,
- * emit no obligations. */
+ * emit no marks and no obligations. */
 let test_instantiation_exemption_var = () => {
   let src = {|theorem t = forall x -> x == x proof from x == x do rewrite refl end end in t|};
   let (pm, proof, obs) = obligations(src);
   check_count("x := x emits zero obligations", 0, obs);
+  Alcotest.check(
+    Alcotest.bool,
+    "no divergence mark",
+    false,
+    has_mark_kind(pm, proof, is_divergent_instantiation),
+  );
   Alcotest.check(
     Alcotest.bool,
     "fully Proven",
```

</details>

<details open>
<summary><code>test/evaluator/Test_Definedness.re</code> · A recursive call as an instantiation is refused; the same call inside an eval step stays ungated.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Definedness.re" summary="A recursive call as an instantiation is refused; the same call inside an eval step stays ungated." baseBlob="714dee395506800798c686f808d2009c02eda37e" -->

```diff
@@ -84,22 +92,56 @@ let test_instantiation_exemption_total_ops = () => {
   );
 };
 
-/* A recursive call inside an eval step is fine: eval steps preserve
- * denotation and have no gates. */
+/* --- Totality refusal -------------------------------------------------- */
+
+/* Instantiating at a call of a general-recursive function is refused:
+ * divergence is never an obligation. */
+let test_divergent_instantiation_refused = () => {
+  let src = {|let f = fun n -> if n > 0 then f(n - 1) else 0 in theorem t = f(1) == f(1) proof from f(1) == f(1) do rewrite refl end end in t|};
+  let (pm, proof, obs) = obligations(src);
+  Alcotest.check(
+    Alcotest.bool,
+    "PossiblyDivergentInstantiation mark is emitted",
+    true,
+    has_mark_kind(pm, proof, is_divergent_instantiation),
+  );
+  check_count("a refused step incurs no obligations", 0, obs);
+  Alcotest.check(
+    Alcotest.option(bool),
+    "the refused proof is not proven",
+    None,
+    ProofMap.status_of_proof(pm, proof),
+  );
+};
+
+/* The same recursive call inside an eval step is fine: eval steps
+ * preserve denotation and have no gates. */
 let test_recursive_call_in_eval_step_ungated = () => {
   let src = {|let f = fun n -> if n > 0 then f(n - 1) else 0 in theorem t = f(1) == 0 proof from f(1) do step end in t|};
-  let (_, _, obs) = obligations(src);
+  let (pm, proof, obs) = obligations(src);
   check_count("eval step incurs no obligations", 0, obs);
+  Alcotest.check(
+    Alcotest.bool,
+    "no divergence mark on an eval step",
+    false,
+    has_mark_kind(pm, proof, is_divergent_instantiation),
+  );
 };
 
 /* --- Float division is total ----------------------------------------- */
 
 /* Float division is IEEE-total: `1. /. 0.` is the value infinity.
- * Instantiating at it emits no obligation. */
+ * Instantiating at it emits no obligation and no refusal. */
 let test_float_division_is_total = () => {
   let src = {|theorem t = 1. /. 0. == 1. /. 0. proof from 1. /. 0. == 1. /. 0. do rewrite refl end end in t|};
   let (pm, proof, obs) = obligations(src);
   check_count("float division emits zero obligations", 0, obs);
+  Alcotest.check(
+    Alcotest.bool,
+    "no divergence mark",
+    false,
+    has_mark_kind(pm, proof, is_divergent_instantiation),
+  );
   Alcotest.check(
     Alcotest.bool,
     "fully Proven",
```

</details>

<details open>
<summary><code>test/evaluator/Test_Definedness.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Definedness.re" baseBlob="714dee395506800798c686f808d2009c02eda37e" -->

```diff
@@ -250,13 +292,18 @@ let tests = (
       `Quick,
       test_instantiation_exemption_total_ops,
     ),
+    test_case(
+      "recursive-call instantiation is refused",
+      `Quick,
+      test_divergent_instantiation_refused,
+    ),
     test_case(
       "recursive call inside an eval step is ungated",
       `Quick,
       test_recursive_call_in_eval_step_ungated,
     ),
     test_case(
-      "float division is IEEE-total: no obligation",
+      "float division is IEEE-total: no obligation, no refusal",
       `Quick,
       test_float_division_is_total,
     ),
```

</details>

<details open>
<summary><code>test/evaluator/Test_Instantiation.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Instantiation.re" baseBlob="03f69561883e8758433da8ec3b1fa7bd8048cb34" -->

```diff
@@ -13,8 +13,9 @@ open Poly;
  * context before matching, so `UnderdeterminedInstantiation` only fires
  * on metavariables still unresolved after seeding.
  *
- * The supplied expression's domain conditions become obligations, as a
- * matched one's do. */
+ * The instantiation gate applies to the supplied expression as it does
+ * to a matched one: possible divergence is refused, domain conditions
+ * become obligations. */
 
 let one_line = (s: string): string =>
   String.map(~f=c => c == '\n' ? ' ' : c, s);
```

</details>

<details open>
<summary><code>test/evaluator/Test_Instantiation.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Instantiation.re" baseBlob="03f69561883e8758433da8ec3b1fa7bd8048cb34" -->

```diff
@@ -47,6 +48,10 @@ let check_has_obligation = (msg, needle: string, pm, proof) => {
 
 let prelude = "let f = fun x -> x + 1 in ";
 
+/* A general-recursive function the totality checker cannot accept: the
+   recursive call's argument is arithmetic, not a strict subterm. */
+let diverger = "let bad = fun x -> bad(x + 1) in ";
+
 let lem = "theorem lem = forall n: Int -> n == 1 ==> f(2) == 3 proof ? in ";
 
 let src = (rest: string): string => prelude ++ lem ++ rest;
```

</details>

<details open>
<summary><code>test/evaluator/Test_Instantiation.re</code> · A divergent expression supplied through `with` is refused like a matched one.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Instantiation.re" summary="A divergent expression supplied through `with` is refused like a matched one." baseBlob="03f69561883e8758433da8ec3b1fa7bd8048cb34" -->

```diff
@@ -137,6 +142,33 @@ let test_axiom_with_unknown_var = () => {
 
 /* --- The gates apply to the supplied expression ------------------------- */
 
+/* Divergence is refused, never an obligation: a supplied expression
+   whose call graph reaches a non-structural fix can't be used to
+   instantiate. */
+let test_axiom_with_divergent_is_refused = () => {
+  let (pm, proof) =
+    run_named(
+      "g",
+      prelude
+      ++ diverger
+      ++ lem
+      ++ "theorem g = f(2) == 3 proof from f(2) do rewrite lem with n = bad(1) end end in g",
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
+      "a divergent supplied instantiation should be refused\n"
+      ++ dump(pm, proof),
+    );
+  };
+};
+
 /* A domain error is an obligation: instantiating at `6 / d` incurs
    `d != 0` through the ordinary scan. */
 let test_axiom_with_domain_condition = () => {
```

</details>

<details open>
<summary><code>test/evaluator/Test_Instantiation.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Instantiation.re" baseBlob="03f69561883e8758433da8ec3b1fa7bd8048cb34" -->

```diff
@@ -238,6 +270,11 @@ let tests = (
       `Quick,
       test_axiom_with_unknown_var,
     ),
+    test_case(
+      "gate: divergent instantiation is refused",
+      `Quick,
+      test_axiom_with_divergent_is_refused,
+    ),
     test_case(
       "gate: domain condition becomes an obligation",
       `Quick,
```

</details>

<details open>
<summary><code>test/evaluator/Test_ProofMap.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_ProofMap.re" baseBlob="ec1883681ed37a1109306b4319ac0fcce953bd9e" -->

```diff
@@ -156,6 +156,11 @@ module Harness = {
     | None => false
     };
 
+  let is_divergent_instantiation: ProofMark.t => bool =
+    fun
+    | ProofMark.PossiblyDivergentInstantiation(_) => true
+    | _ => false;
+
   /* Runs `src`, returning the proof map and its first theorem's proof. */
   let run = (src: string): (ProofMap.t, Proof.t) => {
     let (state, _, elab) = src |> parse_exp |> eval_with_proof;
```

</details>

## A `fun` parameter under focus is not a value

A `from` can rewrite under a binder, and the gate needs to know what each binder stands for. A `forall` variable is a value. A `fun` parameter is not: β contracts a lambda at any argument, so `(fun x -> x - x)(loop(0))` would otherwise rewrite to `0` under the lambda. `Occurrence.binders` now reports each binder's source, and `check_focus` marks a parameter, or a `let` or case variable bound to a non-value, as unevaluated.

<details open>
<summary><code>src/language/proof/Occurrence.re</code> · Each binder around a focus is reported with its source: quantified, a parameter, or a destructured expression.</summary>

<!-- changetour:hunk file="src/language/proof/Occurrence.re" summary="Each binder around a focus is reported with its source: quantified, a parameter, or a destructured expression." baseBlob="154ea48137952b1ed7557984724367485112b403" -->

```diff
@@ -275,31 +275,46 @@ let rec at_same_position =
       : None;
   };
 
+/* What a binder of the goal binds its variables to. */
+type binder_source =
+  /* A `forall`: any value of the type. */
+  | Quantified
+  /* A `fun` or `fix`: whatever the function is applied to, which under
+   * β may be an unfinished computation. A `fix`'s own name is a
+   * function that may loop. */
+  | Parameter
+  /* A `let`'s definition, or a case's scrutinee, which the pattern
+   * destructures. */
+  | Destructures(Exp.t);
+
 /* The patterns binding variables around the node with id `id` in `e`,
- * outermost first: the parameters of the
+ * outermost first, with what each binds to: the parameters of the
  * `fun`s, `fix`es and `forall`s it is inside, the patterns of the
  * `let`s whose body it is in, and of the case arms it is in. Empty if
  * `id` isn't in `e`. */
-let binders = (id: Id.t, e: Exp.t): list(Pat.t) => {
+let binders = (id: Id.t, e: Exp.t): list((Pat.t, binder_source)) => {
   let rec go = (outer, e: Exp.t) =>
     if (Id.equal(Exp.rep_id(e), id)) {
       Some(List.rev(outer));
     } else {
-      let under = p => go([p, ...outer]);
+      let under = (p, source) => go([(p, source), ...outer]);
       switch (Exp.term_of(e)) {
       | Fun(p, _, _, _)
-      | FixF(p, _, _) => List.find_map(~f=under(p), children(e))
-      | Forall(p, _) => List.find_map(~f=under(p), children(e))
+      | FixF(p, _, _) => List.find_map(~f=under(p, Parameter), children(e))
+      | Forall(p, _) => List.find_map(~f=under(p, Quantified), children(e))
       | Let(p, def, body) =>
         switch (go(outer, def)) {
         | Some(_) as found => found
-        | None => under(p, body)
+        | None => under(p, Destructures(def), body)
         }
       | Match(scrut, rules) =>
         switch (go(outer, scrut)) {
         | Some(_) as found => found
         | None =>
-          List.find_map(~f=((p, branch)) => under(p, branch), rules)
+          List.find_map(
+            ~f=((p, branch)) => under(p, Destructures(scrut), branch),
+            rules,
+          )
         }
       | _ => List.find_map(~f=go(outer), children(e))
       };
```

</details>

<details open>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="9255dbb7d6a8c16a979a2f77e85e469f44cd3f39" -->

```diff
@@ -764,7 +832,16 @@ and check_subgoal =
  * `forall`, a `let` body, a case arm). In the body each variable they
  * bind is fresh and arbitrary: it is bound to itself in the env and the
  * facts that mention its name are dropped, since they are about an
- * outer variable of that name.
+ * outer variable of that name. A `forall` binds a value, as
+ * `forall x =>` does, so the body's steps holding for every value is
+ * enough. A `fun`'s parameter is not a value: β contracts a lambda at
+ * any argument, a diverging one included, so the body's steps must hold
+ * for that too. Its variables are marked unevaluated, and the steps
+ * that need a value (`algebra`, a split, an instantiation) refuse them.
+ * Otherwise `(fun x -> x - x)(loop(0))` would rewrite to `0` under the
+ * lambda and, by β, `loop(0) - loop(0) == 0`. A `let` or case-arm
+ * variable is a value when what it destructures is (`denotes_value`).
+ * Steps that hold at any term (`refl`, `step`, β) stay free.
  *
  * A selector with no such occurrence is marked, the goal passes through,
  * and the body is checked with no goal. */
```

</details>

<details open>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="9255dbb7d6a8c16a979a2f77e85e469f44cd3f39" -->

```diff
@@ -811,7 +888,22 @@ and check_focus =
     let binders = Occurrence.binders(Exp.rep_id(target), goal);
     let body_ctx =
       List.fold_left(
-        ~f=(ctx, p: Pat.t) => bind(ctx, p, Typ.fresh(Unknown(Internal))),
+        ~f=
+          (ctx, (p, source): (Pat.t, Occurrence.binder_source)) => {
+            let value =
+              switch (source) {
+              | Quantified => true
+              | Parameter => false
+              | Destructures(e) => denotes_value(~statics, ~ctx, e)
+              };
+            let ctx = bind(ctx, p, Typ.fresh(Unknown(Internal)));
+            value
+              ? ctx
+              : SemanticCtx.mark_unevaluated(
+                  p |> Pat.bindings |> Binding.variable_names,
+                  ctx,
+                );
+          },
         ~init=ctx,
         binders,
       );
```

</details>

`SemanticCtx` carries the unevaluated names. Rebinding a name clears it, and the gate asks `unevaluated_in` before it runs the totality check.

<details open>
<summary><code>src/language/proof/SemanticCtx.re</code></summary>

<!-- changetour:hunk file="src/language/proof/SemanticCtx.re" baseBlob="1e9fc5ce97497db93bd382209beb98464cc2df73" -->

```diff
@@ -19,12 +19,20 @@ type t = {
    * program, which `ctx` has no binder for, each with the rebound
    * variables it mentions. */
   captured: list((Id.t, list(Var.t))),
+  /* Variables that may stand for an unfinished computation rather than
+   * a value: those a `fun` of the goal binds, when a focus rewrites
+   * under it. β contracts a lambda at any argument, so its parameter can
+   * receive a diverging one, and a step that is sound only on values
+   * (an `algebra` unknown, a split, an instantiation) must refuse it.
+   * Rebinding a name removes it. */
+  unevaluated: list(Var.t),
 };
 
 let of_ctx_and_env = (~captured=[], ctx: Ctx.t, env: Environment.t(Exp.t)): t => {
   ctx,
   env,
   captured,
+  unevaluated: [],
 };
 
 /* `t` with the types, constructors and variables of `typing` under its
```

</details>

<details open>
<summary><code>src/language/proof/SemanticCtx.re</code></summary>

<!-- changetour:hunk file="src/language/proof/SemanticCtx.re" baseBlob="1e9fc5ce97497db93bd382209beb98464cc2df73" -->

```diff
@@ -152,13 +160,29 @@ let add_from_pattern =
         pattern |> Pat.bindings |> Binding.variable_names,
       ),
     );
+  let bound = pattern |> Pat.bindings |> Binding.variable_names;
   {
     ...t,
     ctx,
     env,
+    unevaluated:
+      List.filter(
+        ~f=x => !List.mem(bound, x, ~equal=String.equal),
+        t.unevaluated,
+      ),
   };
 };
 
+/* `t` with `names` marked as possibly unevaluated (`unevaluated`). */
+let mark_unevaluated = (names: list(Var.t), t: t): t => {
+  ...t,
+  unevaluated: names @ t.unevaluated,
+};
+
+/* The first possibly-unevaluated variable free in `e`, if any. */
+let unevaluated_in = (t: t, e: Exp.t): option(Var.t) =>
+  List.find(~f=x => Exp.occurs_free_any([x], e), t.unevaluated);
+
 /* The variables the theorem with this id mentions that the program has
    rebound since it was stated, or none if it is not captured. */
 let rebound = (t: t, id: Id.t): list(Var.t) =>
```

</details>

## The totality badge

The cursor inspector runs the checker's own test on the elaborated term at the cursor, so a user sees the verdict before a proof step is refused. It is computed only for the cursor, since the statics do not track totality. The tooltip carries the reason.

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code></summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" baseBlob="aa74e926d338ff7edca56fb770522a8354285783" -->

```diff
@@ -55,6 +55,29 @@ let ctx_toggle = (~globals: Globals.t): Node.t =>
     //[text("Γ")],
   );
 
+/* Whether the expression at the cursor is total, by the proof checker's
+ * own test, `Totality.check`. It is computed for the cursor only, since
+ * statics doesn't track totality. The elaborated term is checked, where
+ * a recursive `let` is the `FixF` the test looks for. A bare `Var` reads
+ * as total: the checker treats variables as quantified binders. */
+let totality_badge = (ci: Info.t): list(Node.t) =>
+  switch (ci) {
+  | InfoExp(info) =>
+    let (cls, icon, tooltip) =
+      switch (
+        Totality.check(
+          ~statics=ProofStatics.empty,
+          ~ctx=info.ctx,
+          info.elab_term,
+        )
+      ) {
+      | Ok () => ("total", Icons.circle_with_check, "total")
+      | Error(reason) => ("not-total", Icons.circle_with_no_check, reason)
+      };
+    [div(~attrs=[clss(["totality", cls]), Attr.title(tooltip)], [icon])];
+  | _ => []
+  };
+
 /* A proof step with checker marks is styled like a term with a type
  * error. */
 let has_proof_error = (ci: Info.t, proof_map: ProofMap.t): bool =>
```

</details>

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code></summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" baseBlob="aa74e926d338ff7edca56fb770522a8354285783" -->

```diff
@@ -98,6 +121,7 @@ let term_view =
       ),
     ],
     [ctx_toggle(~globals)]
+    @ totality_badge(ci)
     @ [
       div(~attrs=[clss(["term-tag"])], [text(sort_text)]),
       div(~attrs=[clss(["divider"])], [text("/")]),
```

</details>

<details open>
<summary><code>src/web/www/style/cursor-inspector.css</code> · Badge styling: a small, quiet icon beside the Γ toggle, dimmer when not total.</summary>

<!-- changetour:hunk file="src/web/www/style/cursor-inspector.css" summary="Badge styling: a small, quiet icon beside the Γ toggle, dimmer when not total." baseBlob="f51763f13ef267b91e2a6bc53b67a0ec53e34d9f" -->

```diff
@@ -409,4 +409,33 @@
 
 .context-inspector .context-entry .seperator {
   color: var(--context-inspector-colon);
-}
\ No newline at end of file
+}
+/* Totality badge — tiny icon next to Γ in the ci-header, expression
+   cursors only. Mirrors .gamma sizing but is non-interactive (it is a
+   readout, not a toggle) and slightly smaller so it stays quiet. */
+
+#cursor-inspector .totality {
+  display: flex;
+  align-items: center;
+  height: 100%;
+  width: 1.4em;
+  cursor: default;
+}
+
+#cursor-inspector .totality svg {
+  scale: 0.44;
+  fill: var(--cell-active);
+  opacity: 0.55;
+}
+
+#cursor-inspector .totality:hover svg {
+  opacity: 1;
+}
+
+#cursor-inspector .totality.not-total svg {
+  opacity: 0.35;
+}
+
+#cursor-inspector .totality.not-total:hover svg {
+  opacity: 0.8;
+}
```

</details>

## Miscellaneous <!-- collapsed -->

A comment rename and the registration of the two new test files.

<details>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="9255dbb7d6a8c16a979a2f77e85e469f44cd3f39" -->

```diff
@@ -319,7 +376,7 @@ module Axiom = {
   /* The rewritten goal, with the rule's assumptions instantiated by the
    * match (the conditions the step incurs as obligations) and the
    * metavariable instantiations the match bound (for
-   * `instantiation_conditions`).
+   * `Gate.instantiations`).
    *
    * Every binder of the rule must be assigned, by the match or by a
    * `with <var> = <exp>` clause (`~instantiation`), or the step is
```

</details>

<details>
<summary><code>test/evaluator/Test_Evaluator.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Evaluator.re" baseBlob="a52804180f0ee31d1a3fc978fbe3a5b3849bf9b1" -->

```diff
@@ -35,10 +35,12 @@ let tests =
     Test_OffDomain.tests,
     Test_ProofMap.tests,
     Test_Definedness.tests,
+    Test_StructuralRecursion.tests,
     Test_FunContracts.tests,
     Test_Obligations.tests,
     Test_Instantiation.tests,
     Test_ClosureLibrary.tests,
+    Test_FunctionTotality.tests,
     Test_ListFoldLibrary.tests,
     Test_Focus.tests,
     Test_FullBeta.tests,
```

</details>
