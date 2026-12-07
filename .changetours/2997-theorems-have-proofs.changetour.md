---
schemaVersion: 1
prNumber: 2997
prOwner: hazelgrove
prRepo: hazel
baseSha: 45f9c28e5875b3c0197309d43764ebcc8096c061
headSha: e9a71771878c5f4c39d698464f13028206101f0c
---

# Theorems have proofs

`theorem t = <statement> proof <proof> in e` replaces `proof_object … end` and `proof_of … end`, and proofs become a sort of their own, with only the skeleton forms `?`, `;` and parentheses. Nothing is checked yet, a theorem's name binds nothing, and `forall` outside a theorem draws a warning. The old cell stepper is deleted; its replacement comes two stops later.

## A proof is a sort of its own

A proof is not an expression: it is a chain of steps acting on a goal. So it gets its own term type, `proof_term`, beside `exp_term`, and `Theorem` takes it as a fourth child. Only the forms every later step needs are here: a hole, a malformed step, `;` and parentheses. Each later stop adds constructors to this type.

<details open>
<summary><code>src/language/term/Grammar.re</code> · The proof sort: a hole, a malformed step, `;` and parentheses.</summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" summary="The proof sort: a hole, a malformed step, `;` and parentheses." baseBlob="e654062d4e275787310d66e5ee79ffa215521b10" -->

```diff
@@ -151,6 +150,14 @@ and mpat_term('a) =
   | Var(Var.t)
   | Asc(mpat_t('a), typ_t('a))
 and mpat_t('a) = Annotated.t(mpat_term('a), 'a)
+and proof_term('a) =
+  | Invalid(string)
+  | EmptyHole
+  | MultiHole(list(any_t('a)))
+  | Seq(proof_t('a), proof_t('a))
+  /* `( <proof> )`: grouping only. */
+  | Parens(proof_t('a))
+and proof_t('a) = Annotated.t(proof_term('a), 'a)
 and stepper_filter_kind_t('a) =
   | Filter(filter('a))
   | Residue(int, FilterAction.t)
```

</details>

<details open>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="e654062d4e275787310d66e5ee79ffa215521b10" -->

```diff
@@ -49,8 +50,7 @@ and exp_term('a) =
   | LivelitName(string)
   | Var(Var.t)
   | Let(pat_t('a), exp_t('a), exp_t('a))
-  | Theorem(pat_t('a), exp_t('a), exp_t('a))
-  | ProofObject(exp_t('a))
+  | Theorem(pat_t('a), exp_t('a), proof_t('a), exp_t('a))
   | Forall(pat_t('a), exp_t('a))
   | FixF(pat_t('a), exp_t('a), option(Environment.t(exp_t('a))))
   | TyAlias(tpat_t('a), typ_t('a), exp_t('a))
```

</details>

<details open>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="e654062d4e275787310d66e5ee79ffa215521b10" -->

```diff
@@ -23,6 +23,7 @@ type any_t('a) =
   | Mod(mod_t('a))
   | Sig(sig_t('a))
   | MPat(mpat_t('a))
+  | Proof(proof_t('a))
   | Any(unit)
 and exp_term('a) =
   | Invalid(string)
```

</details>

<details open>
<summary><code>src/language/term/Grammar.re</code> · Annotation mapping descends into a theorem's proof.</summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" summary="Annotation mapping descends into a theorem's proof." baseBlob="e654062d4e275787310d66e5ee79ffa215521b10" -->

```diff
@@ -321,9 +328,26 @@ and map_any_annotation: 'a 'b. ('a => 'b, any_t('a)) => any_t('b) =
     | Mod(m) => Mod(map_mod_annotation(f, m))
     | Sig(s) => Sig(map_sig_annotation(f, s))
     | MPat(mp) => MPat(map_mpat_annotation(f, mp))
+    | Proof(p) => Proof(map_proof_annotation(f, p))
     | Any(_) => Any()
     };
   }
+and map_proof_annotation: 'a 'b. ('a => 'b, proof_t('a)) => proof_t('b) =
+  (f, e) => {
+    let annotation = f(e.annotation);
+    let proof = map_proof_annotation(f);
+    {
+      term:
+        switch (e.term) {
+        | Invalid(s) => Invalid(s)
+        | EmptyHole => EmptyHole
+        | MultiHole(l) => MultiHole(List.map(~f=map_any_annotation(f), l))
+        | Seq(p1, p2) => Seq(proof(p1), proof(p2))
+        | Parens(p) => Parens(proof(p))
+        },
+      annotation,
+    };
+  }
 and map_pat_annotation: 'a 'b. ('a => 'b, pat_t('a)) => pat_t('b) =
   (f, e) => {
     let (term, annotation) = (e.term, e.annotation);
```

</details>

<details open>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="e654062d4e275787310d66e5ee79ffa215521b10" -->

```diff
@@ -554,6 +577,7 @@ module Factory = (DefaultAnnotation: DefaultAnnotation) => {
   type tpat = tpat_t(DefaultAnnotation.t);
   type typ_provenance = type_provenance(DefaultAnnotation.t);
   type mod_ = mod_t(DefaultAnnotation.t);
+  type proof = proof_t(DefaultAnnotation.t);
 
   let default_annotation = ann =>
     Option.value(~default=DefaultAnnotation.default_value(), ann);
```

</details>

<details open>
<summary><code>src/language/term/Grammar.re</code> · Constructors for the new proof forms in the grammar factory.</summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" summary="Constructors for the new proof forms in the grammar factory." baseBlob="e654062d4e275787310d66e5ee79ffa215521b10" -->

```diff
@@ -1093,6 +1109,29 @@ module Factory = (DefaultAnnotation: DefaultAnnotation) => {
     };
   };
 
+  module Proof = {
+    let invalid = (~ann=?, s): proof_t(DefaultAnnotation.t) => {
+      term: Invalid(s),
+      annotation: default_annotation(ann),
+    };
+    let empty_hole = (~ann=?, ()): proof_t(DefaultAnnotation.t) => {
+      term: EmptyHole,
+      annotation: default_annotation(ann),
+    };
+    let multi_hole = (~ann=?, l): proof_t(DefaultAnnotation.t) => {
+      term: MultiHole(l),
+      annotation: default_annotation(ann),
+    };
+    let seq = (~ann=?, p1, p2): proof_t(DefaultAnnotation.t) => {
+      term: Seq(p1, p2),
+      annotation: default_annotation(ann),
+    };
+    let parens = (~ann=?, p): proof_t(DefaultAnnotation.t) => {
+      term: Parens(p),
+      annotation: default_annotation(ann),
+    };
+  };
+
   module StepperFilter = {
     let filter = (f): stepper_filter_kind_t(DefaultAnnotation.t) => {
       Filter({
```

</details>

<details open>
<summary><code>src/language/term/Proof.re</code> · Proof.re: classes, docs titles, equality, children and hole detection.</summary>

<!-- changetour:hunk file="src/language/term/Proof.re" summary="Proof.re: classes, docs titles, equality, children and hole detection." baseBlob="e9eea10bfdb80039e416ce3e7924cb38ce0cd8ef" -->

```diff
@@ -0,0 +1,69 @@
+[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
+type cls =
+  | Invalid
+  | EmptyHole
+  | MultiHole
+  | Seq
+  | Parens;
+
+include TermBase.Proof;
+
+let fresh: term => t = IdTagged.fresh;
+
+let rep_id: t => Id.t = IdTagged.rep_id;
+
+let hole = (tms: list(TermBase.Any.t)): TermBase.Proof.term =>
+  switch (tms) {
+  | [] => EmptyHole
+  | [_, ..._] => MultiHole(tms)
+  };
+
+let rec cls_of_term: Grammar.proof_term('a) => cls =
+  fun
+  | Invalid(_) => Invalid
+  | EmptyHole => EmptyHole
+  | MultiHole(_) => MultiHole
+  | Seq(_, _) => Seq
+  /* As `Exp.cls_of_term` does, report the form inside the parens. */
+  | Parens(p) => cls_of_term(p.term);
+
+/* The docs panel's title for a step: what the user types for it. */
+let show_cls: cls => string =
+  fun
+  | Invalid => "Invalid proof"
+  | MultiHole => "Broken proof"
+  | EmptyHole => "? (unfinished proof)"
+  | Seq => "; (one step, then the next)"
+  | Parens => "Parenthesized proof";
+
+/* Ignores parens and projectors, as `Exp.fast_equal` does. */
+let fast_equal =
+  Equality.(
+    equality({
+      ...syntactic_settings,
+      ignore_parens: true,
+      ignore_projectors: true,
+    })
+  ).
+    proof;
+
+/* The sub-proofs directly inside a proof, in source order. */
+let children = (p: t): list(t) =>
+  switch (p.term) {
+  | EmptyHole
+  | Invalid(_)
+  | MultiHole(_) => []
+  | Seq(p1, p2) => [p1, p2]
+  | Parens(body) => [body]
+  };
+
+/* Is any step of this proof a hole? Holes in a step's arguments don't
+ * count. */
+let rec has_hole = (p: t): bool =>
+  switch (p.term) {
+  | EmptyHole
+  | Invalid(_)
+  | MultiHole(_) => true
+  | Seq(_)
+  | Parens(_) => List.exists(~f=has_hole, children(p))
+  };
```

</details>

<details open>
<summary><code>src/language/term/Sort.re</code></summary>

<!-- changetour:hunk file="src/language/term/Sort.re" baseBlob="6c1524a704b59f167b73843832570ef9fa6f7129" -->

```diff
@@ -9,7 +9,8 @@ type t =
   | Exp
   | Mod
   | Sig
-  | MPat;
+  | MPat
+  | Proof;
 
 let to_string =
   fun
```

</details>

`TermBase.Proof.map_term` is what lets the generic traversals see inside a theorem's proof. Every `map_term` in TermBase now takes an `~f_proof`; those threading hunks are in Miscellaneous.

<details open>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -76,6 +76,10 @@ type mpat_t = Grammar.mpat_t(IdTagged.IdTag.t);
 [@deriving (show({with_path: false}), sexp, yojson)]
 type mpat_term = Grammar.mpat_term(IdTagged.IdTag.t);
 [@deriving (show({with_path: false}), sexp, yojson)]
+type proof_t = Grammar.proof_t(IdTagged.IdTag.t);
+[@deriving (show({with_path: false}), sexp, yojson)]
+type proof_term = Grammar.proof_term(IdTagged.IdTag.t);
+[@deriving (show({with_path: false}), sexp, yojson)]
 type stepper_filter_kind_t = Grammar.stepper_filter_kind_t(IdTagged.IdTag.t);
 [@deriving (show({with_path: false}), sexp, yojson)]
 type type_hole = Grammar.type_hole(IdTagged.IdTag.t);
```

</details>

<details open>
<summary><code>src/language/term/TermBase.re</code> · Proof.map_term, the traversal every other map_term now calls into.</summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" summary="Proof.map_term, the traversal every other map_term now calls into." baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1224,6 +1302,67 @@ and MPat: {
     x |> f_mpat(rec_call);
   };
 }
+and Proof: {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type term = proof_term;
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = proof_t;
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
+  type term = proof_term;
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = proof_t;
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
+    let rec_call = ({term, _} as p: t) => {
+      ...p,
+      term:
+        switch (term) {
+        | EmptyHole
+        | Invalid(_) => term
+        | MultiHole(things) => MultiHole(List.map(~f=any_map_term, things))
+        | Seq(p1, p2) => Seq(proof_map_term(p1), proof_map_term(p2))
+        | Parens(p) => Parens(proof_map_term(p))
+        },
+    };
+    x |> f_proof(rec_call);
+  };
+}
 and StepperFilterKind: {
   [@deriving (show({with_path: false}), sexp, yojson)]
   type t = stepper_filter_kind_t;
```

</details>

<details open>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -408,9 +457,13 @@ and Exp: {
         | Dot(e1, e2) => Dot(exp_map_term(e1), exp_map_term(e2))
         | Let(p, e1, e2) =>
           Let(pat_map_term(p), exp_map_term(e1), exp_map_term(e2))
-        | Theorem(p, e1, e2) =>
-          Theorem(pat_map_term(p), exp_map_term(e1), exp_map_term(e2))
-        | ProofObject(t) => ProofObject(exp_map_term(t))
+        | Theorem(p, e1, pf, e2) =>
+          Theorem(
+            pat_map_term(p),
+            exp_map_term(e1),
+            proof_map_term(pf),
+            exp_map_term(e2),
+          )
         | Forall(p, e) => Forall(pat_map_term(p), exp_map_term(e))
         | FixF(p, e, env) => FixF(pat_map_term(p), exp_map_term(e), env)
         | TyAlias(tp, t, e) =>
```

</details>

<details open>
<summary><code>src/language/term/Equality.re</code></summary>

<!-- changetour:hunk file="src/language/term/Equality.re" baseBlob="9a7002cfc9a6901fb2b446c6709d1adec611aef1" -->

```diff
@@ -37,6 +37,7 @@ type equality = {
   mod_: (TermBase.Mod.t, TermBase.Mod.t) => bool,
   sig_: (TermBase.Sig.t, TermBase.Sig.t) => bool,
   mpat: (TermBase.MPat.t, TermBase.MPat.t) => bool,
+  proof: (TermBase.Proof.t, TermBase.Proof.t) => bool,
   any: (Any.t, Any.t) => bool,
 };
 
```

</details>

<details open>
<summary><code>src/language/term/Equality.re</code> · Structural equality on proofs, with the usual parens and projector settings.</summary>

<!-- changetour:hunk file="src/language/term/Equality.re" summary="Structural equality on proofs, with the usual parens and projector settings." baseBlob="9a7002cfc9a6901fb2b446c6709d1adec611aef1" -->

```diff
@@ -906,11 +903,42 @@ let equality =
     | (MPat(mp1), MPat(mp2)) =>
       mpat(alphas_exp, alphas_typ, mp1, mp2) |> Option.is_some
     | (MPat(_), _) => false
+    | (Proof(p1), Proof(p2)) => proof(alphas_exp, alphas_typ, p1, p2)
+    | (Proof(_), _) => false
     | (Any (), Any ()) => true
     | (Any (), _) => false
     | (Drv(d1), Drv(d2)) => d1 == d2
     | (Drv(_), _) => false
     };
+  }
+  and proof =
+      (
+        alphas_exp: Alphas.t,
+        alphas_typ: Alphas.t,
+        p1: TermBase.Proof.t,
+        p2: TermBase.Proof.t,
+      )
+      : bool => {
+    let any' = any(alphas_exp, alphas_typ);
+    let rec proof' = (p1: TermBase.Proof.t, p2: TermBase.Proof.t): bool =>
+      switch (p1 |> Annotated.term_of, p2 |> Annotated.term_of) {
+      // Wrappers when ignored: unwrap. These cases must come first.
+      | (Parens(x), _) when ignore_parens => proof'(x, p2)
+      | (_, Parens(x)) when ignore_parens => proof'(p1, x)
+      | (Parens(x), Parens(y)) => proof'(x, y)
+      | (Parens(_), _) => false
+      | (EmptyHole, EmptyHole) => true
+      | (EmptyHole, _) => false
+      | (Invalid(s1), Invalid(s2)) => s1 == s2
+      | (Invalid(_), _) => false
+      | (MultiHole(xs1), MultiHole(xs2)) =>
+        List.length(xs1) == List.length(xs2)
+        && List.for_all2_exn(xs1, xs2, ~f=any')
+      | (MultiHole(_), _) => false
+      | (Seq(a1, a2), Seq(b1, b2)) => proof'(a1, b1) && proof'(a2, b2)
+      | (Seq(_, _), _) => false
+      };
+    proof'(p1, p2);
   };
 
   {
```

</details>

<details open>
<summary><code>src/language/term/Equality.re</code></summary>

<!-- changetour:hunk file="src/language/term/Equality.re" baseBlob="9a7002cfc9a6901fb2b446c6709d1adec611aef1" -->

```diff
@@ -924,6 +952,7 @@ let equality =
     sig_: (s1, s2) => sig_(Alphas.empty, Alphas.empty, s1, s2),
     mpat: (mp1, mp2) =>
       mpat(Alphas.empty, Alphas.empty, mp1, mp2) |> Option.is_some,
+    proof: proof(Alphas.empty, Alphas.empty),
     any: any(Alphas.empty, Alphas.empty),
   };
 };
```

</details>

The statics give each proof node an `InfoProof` entry. It records the scope and the form's class and no type, since a proof step has none. The cursor inspector and the docs panel read this entry.

<details open>
<summary><code>src/language/statics/Info.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Info.re" baseBlob="86ce68586787b1eed559e5cbbb23257e65d964a5" -->

```diff
@@ -126,6 +126,17 @@ type mpat = {
   ancestors,
 };
 
+[@deriving (show({with_path: false}), sexp, yojson)]
+type proof = {
+  id: Id.t,
+  user_term: Proof.t,
+  cls: Cls.t,
+  sort: Sort.t,
+  ctx: Ctx.t,
+  ancestors,
+  marks: list(Mark.t) /* Statics errors on the proof node itself */,
+};
+
 [@deriving (show({with_path: false}), sexp, yojson)]
 type secondary = {
   id: Id.t, // Id of term static info is sourced from
```

</details>

<details open>
<summary><code>src/language/statics/Info.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Info.re" baseBlob="86ce68586787b1eed559e5cbbb23257e65d964a5" -->

```diff
@@ -145,6 +156,7 @@ type t =
   | InfoMod(mod_)
   | InfoSig(sig_)
   | InfoMPat(mpat)
+  | InfoProof(proof)
   | Secondary(secondary);
 
 /* ==================================== Getters ==================================== */
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -52,6 +52,9 @@ let rec any_to_info_map =
   | Sig(s_term) => sig_to_info_map(~ctx, ~ancestors, ~probe_ids, s_term, m)
   | MPat(mp_term) =>
     mpat_to_info_map(~ctx, ~ancestors, ~probe_ids, mp_term, m)
+  | Proof(p_term) =>
+    let (p, m) = proof_to_info_map(~ctx, ~ancestors, p_term, m);
+    (CoCtx.empty, Proof(p), m);
   | Any () => (CoCtx.empty, Any(), m)
   }
 and multi =
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code> · `proof_to_info_map` records an `InfoProof` for every proof node.</summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" summary="`proof_to_info_map` records an `InfoProof` for every proof node." baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -4396,18 +4395,60 @@ and mpat_to_info_map =
     let (_, _, m) = any_to_info_map(~ctx, ~ancestors, Typ(typ), m);
     (CoCtx.empty, MPat(mp_term), add_mpat_info(m));
   };
+}
+and proof_to_info_map =
+    (~ctx, ~ancestors, p_term: Proof.t, m: Map.t): (Proof.t, Map.t) => {
+  let ancestors_inclusive = [IdTagged.rep_id(p_term), ...ancestors];
+  /* Record this node's info, and rebuild it around its elaborated parts.
+     The ids and annotation are kept. */
+  let add = (term: Proof.term, m: Map.t): (Proof.t, Map.t) => {
+    let info =
+      Info.InfoProof({
+        id: IdTagged.rep_id(p_term),
+        user_term: p_term,
+        cls: Cls.Proof(Proof.cls_of_term(p_term.term)),
+        sort: Proof,
+        ctx,
+        ancestors,
+        marks: [],
+      });
+    (
+      {
+        ...p_term,
+        term,
+      },
+      add_info(IdTagged.ids(p_term), info, m),
+    );
+  };
+  let go = (p: Proof.t, m: Map.t): (Proof.t, Map.t) =>
+    proof_to_info_map(~ctx, ~ancestors=ancestors_inclusive, p, m);
+  switch (p_term.term) {
+  | Invalid(_)
+  | EmptyHole => add(p_term.term, m)
+  | MultiHole(tms) =>
+    let (_, _, m) = multi(~ctx, ~ancestors=ancestors_inclusive, m, tms);
+    add(p_term.term, m);
+  | Seq(p1, p2) =>
+    let (p1, m) = go(p1, m);
+    let (p2, m) = go(p2, m);
+    add(Seq(p1, p2), m);
+  | Parens(p) =>
+    let (p, m) = go(p, m);
+    add(Parens(p), m);
+  };
 };
 
 let mk =
   Core.Memo.general(
     ~cache_size_bound=1000,
-    ((ana, ctx, e, probe_ids)) => {
+    ((ana, ctx, e, probe_ids, in_theorem)) => {
       let (_, elab, m) =
         uexp_to_info_map(
           ~ana,
           ~ctx,
           ~ancestors=[],
           ~probe_ids,
+          ~in_theorem,
           e,
           Id.Map.empty,
         );
```

</details>

<details>
<summary><code>test/statics/Test_Statics_Proof.re</code> · Statics tests for `==>` and theorems.</summary>

<!-- changetour:hunk file="test/statics/Test_Statics_Proof.re" summary="Statics tests for `==>` and theorems." baseBlob="23c76c1d827f220c91044f200ee28d4a1e9f4ea7" -->

```diff
@@ -0,0 +1,81 @@
+open Alcotest;
+open Test_Statics_Prelude;
+open Language;
+
+/* Helpers to check that the statics result for a given program
+   contains a mark matching a supplied predicate, or that it contains
+   no errors of interest. */
+let has_mark = (pred: Mark.t => bool, map: Statics.Map.t): bool =>
+  Id.Map.exists(
+    (_, info: Info.t) => List.exists(~f=pred, Info.marks_of(info)),
+    map,
+  );
+
+let no_mark = (pred: Mark.t => bool, map: Statics.Map.t): bool =>
+  !has_mark(pred, map);
+
+let expects_mark = (name: string, source: string, pred: Mark.t => bool) =>
+  test_case(
+    name,
+    `Quick,
+    () => {
+      let exp = parse_exp(source);
+      let s = statics(exp);
+      Alcotest.check(bool, name, true, has_mark(pred, s));
+    },
+  );
+
+let expects_no_mark = (name: string, source: string, pred: Mark.t => bool) =>
+  test_case(
+    name,
+    `Quick,
+    () => {
+      let exp = parse_exp(source);
+      let s = statics(exp);
+      Alcotest.check(bool, name, true, no_mark(pred, s));
+    },
+  );
+
+let is_free_var =
+  fun
+  | Mark.Free(_) => true
+  | _ => false;
+
+let is_expectation_mismatch =
+  fun
+  | Mark.ExpectationMismatch(_) => true
+  | _ => false;
+
+let tests = (
+  "Statics.Proof",
+  [
+    /* --- Implication ------------------------------------------------- */
+    /* `==>` types Bool × Bool → Bool: boolean operands are fine... */
+    expects_no_mark(
+      "==> accepts boolean operands",
+      {|theorem t = true ==> true proof ? in t|},
+      is_expectation_mismatch,
+    ),
+    /* ...non-boolean ones are a type error. */
+    expects_mark(
+      "==> rejects non-boolean operands",
+      {|theorem t = 5 ==> true proof ? in t|},
+      is_expectation_mismatch,
+    ),
+    /* --- Proofs are not values --------------------------------------- */
+    /* (a) A theorem name is not a value, so naming it in expression
+       position is a free variable. */
+    expects_mark(
+      "a theorem name in expression position is free",
+      {|theorem t = true proof ? in t|},
+      is_free_var,
+    ),
+    /* (b) ...so a `let` and a `theorem` of the same name don't collide:
+       `t` in the body is the value 5, not the theorem. */
+    expects_no_mark(
+      "let-bound name and theorem name do not collide",
+      {|let t = 5 in theorem t = true proof ? in t|},
+      is_free_var,
+    ),
+  ],
+);
```

</details>

The docs panel gets a `ProofDoc` module for the proof sort, and the theorem and `forall` entries are reworded. Its house rule: each message says which facts a step brings into scope and whether it adds a side condition. A test checks that every proof form has written docs, that the docs mention each child they colour, and that each example parses.

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code> · ProofDoc.re: docs for `?`, broken and invalid proofs, and `;`.</summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" summary="ProofDoc.re: docs for `?`, broken and invalid proofs, and `;`." baseBlob="e47c689417223b74f5aaeecf86ec50da81103c51" -->

```diff
@@ -0,0 +1,78 @@
+open Haz3lcore;
+open Language;
+open ExplainThisForm;
+open Example;
+
+/* ExplainThis documentation for the Proof sort — the prover's step forms.
+ *
+ * House rule for this file: every message names the facts the step brings
+ * into scope and says whether the
+ * step adds a side condition, in the words the Prover slides use, because
+ * that is what a user sitting on the step needs to write the next one. */
+
+// Degenerate forms
+
+let empty_hole: Simple.t = {
+  group_id: ProofEmptyHole,
+  form_id: ProofEmptyHole,
+  abstract: ([proof("?")], []),
+  explanation: "An unfinished proof: the goal it is handed stays open, so the theorem reads incomplete.",
+  examples: [],
+};
+
+let multi_hole: Simple.t = {
+  group_id: ProofMultiHole,
+  form_id: ProofMultiHole,
+  abstract: ([proof("?")], []),
+  explanation: "These pieces don't form a proof step yet, so nothing is checked here and the goal stays open.",
+  examples: [],
+};
+
+let invalid: Simple.t = {
+  group_id: ProofInvalid,
+  form_id: ProofInvalid,
+  abstract: ([proof("?")], []),
+  explanation: "Not a proof step: this text isn't any of the step forms, so nothing is checked here and the goal stays open.",
+  examples: [],
+};
+
+// Sequencing
+
+let seq = (~fst_id: Id.t, ~snd_id: Id.t): Simple.t => {
+  let (p1, p2) = (proof("step"), proof("proof"));
+  {
+    group_id: ProofSeqStep,
+    form_id: ProofSeqStep,
+    abstract: (
+      [p1, space(), proof_seq(), space(), p2],
+      [(Piece.id(p1), fst_id), (Piece.id(p2), snd_id)],
+    ),
+    explanation:
+      sprintf(
+        "Runs the [*first step*](%s) on the goal, then gives the goal it leaves to the [*rest of the proof*](%s). A proof is a chain of steps, each replacing the goal with one that is enough to prove it, until the goal is `true`.",
+        fst_id |> Id.to_string,
+        snd_id |> Id.to_string,
+      ),
+    examples: [
+      {
+        sub_id: ProofSeq1,
+        term: mk_example("theorem t = 1 + 4 == 5 proof ?; ? in 0"),
+        message: "A proof of two steps, neither written yet.",
+      },
+    ],
+  };
+};
+
+// Dispatch
+
+/* Total over the Proof sort: the compiler is the completeness check that
+   no prover form falls back to a generic message. */
+let rec single = (p: Proof.t): Simple.t =>
+  switch (p.term) {
+  | EmptyHole => empty_hole
+  | MultiHole(_) => multi_hole
+  | Invalid(_) => invalid
+  /* Grouping only: explain the form inside the parens. */
+  | Parens(inner) => single(inner)
+  | Seq(p1, p2) => seq(~fst_id=Proof.rep_id(p1), ~snd_id=Proof.rep_id(p2))
+  };
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/TheoremExp.re</code> · The theorem entry's wording and example use `proof ?`.</summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/TheoremExp.re" summary="The theorem entry's wording and example use `proof ?`." baseBlob="28ef1fa3772f189ac500cb60d76f078d909be018" -->

```diff
@@ -4,33 +4,48 @@ open ExplainThisForm;
 
 let p = pat("p");
 let exp_thm = exp("h");
+let pf = proof("?");
 let exp_body = exp("e");
 let theorem_exp_coloring_ids =
-    (~body_id: Id.t, ~pat_id: Id.t, ~thm_id: Id.t): list((Id.t, Id.t)) => [
+    (~body_id: Id.t, ~pat_id: Id.t, ~thm_id: Id.t, ~proof_id: Id.t)
+    : list((Id.t, Id.t)) => [
   (Piece.id(p), pat_id),
   (Piece.id(exp_thm), thm_id),
+  (Piece.id(pf), proof_id),
   (Piece.id(exp_body), body_id),
 ];
 let theorem_exp_form = [
-  mk_theorem([[space(), p, space()], [space(), exp_thm, space()]]),
+  mk_theorem([
+    [space(), p, space()],
+    [space(), exp_thm, space()],
+    [space(), pf, space()],
+  ]),
   linebreak(),
   exp_body,
 ];
-/* `body_id` is not mentioned in the explanation, but the abstract form has an
-   `e` placeholder for the body, so it is needed to colour it. */
-let theorem_exp = (~pat_id: Id.t, ~thm_id: Id.t, ~body_id: Id.t): form => {
+let theorem_exp =
+    (~pat_id: Id.t, ~thm_id: Id.t, ~proof_id: Id.t, ~body_id: Id.t): form => {
   id: TheoremExp,
   syntactic_form: theorem_exp_form,
-  colorings: theorem_exp_coloring_ids(~body_id, ~pat_id, ~thm_id),
+  colorings: theorem_exp_coloring_ids(~body_id, ~pat_id, ~thm_id, ~proof_id),
   expandable_id: None,
   explanation:
     sprintf(
-      "Asserts that the [*goal*](%s) is true in the following expression, and [*names*](%s) the theorem for later reuse.",
-      Id.to_string(pat_id),
+      "Asserts that the [*statement*](%s) denotes `true`, to be shown by the following [*proof*](%s). The [*name*](%s) labels the theorem and is not a value: it has no type and never evaluates. The [*body*](%s) is ordinary code, so using the theorem's name there is an unbound variable.",
       Id.to_string(thm_id),
+      Id.to_string(proof_id),
+      Id.to_string(pat_id),
+      Id.to_string(body_id),
     ),
-  examples: [],
+  examples: [
+    {
+      sub_id: Theorem,
+      term: mk_example("theorem lem = 1 + 1 == 2 proof ? in 0"),
+      message: "The statement `1 + 1 == 2` has an unfinished proof, `?`. The body is the ordinary expression `0`.",
+    },
+  ],
 };
 
-let tests = (~pat_id: Id.t, ~thm_id: Id.t, ~body_id: Id.t): group =>
-  singleton(theorem_exp(~pat_id, ~thm_id, ~body_id));
+let tests =
+    (~pat_id: Id.t, ~thm_id: Id.t, ~proof_id: Id.t, ~body_id: Id.t): group =>
+  singleton(theorem_exp(~pat_id, ~thm_id, ~proof_id, ~body_id));
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ForallExp.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ForallExp.re" baseBlob="cda65c75937ebe24027fbb8eb2e78f45edde69e8" -->

```diff
@@ -21,11 +21,17 @@ let forall_exp = (~pat_id: Id.t, ~body_id: Id.t): form => {
   expandable_id: Some((Piece.id(tpat), [exp_arg])),
   explanation:
     sprintf(
-      "The forall expression asserts that for every value of the [*variables*](%s) the inside of the forall always returns true [*inner type*](%s). This expression does not work at runtime (it would take forever if it did!), but is useful for specifying properties of functions and data types.",
+      "Asserts that for every total value of the [*variable*](%s) the [*body*](%s) denotes `true`. Quantifiers range over total values only — terminating, error-free ones — which is what makes a proven `forall` an operational guarantee: every closed instance of it really evaluates to `true`. It states a property rather than computing one, so it does not run (that would take forever).",
       Id.to_string(pat_id),
       Id.to_string(body_id),
     ),
-  examples: [],
+  examples: [
+    {
+      sub_id: Forall,
+      term: mk_example("theorem t = forall x -> x + 0 == x proof ? in 0"),
+      message: "The statement of `t` quantifies over every Int `x`. Proving it means proving `x + 0 == x` for an arbitrary `x`, not for any particular one.",
+    },
+  ],
 };
 
 let forall = (~pat_id: Id.t, ~body_id: Id.t): group =>
```

</details>

<details open>
<summary><code>src/web/app/explainthis/ExplainThis.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThis.re" baseBlob="8dc344a54bfbc09e3cf1549a41e6e79ebe2b6316" -->

```diff
@@ -838,6 +838,8 @@ let decide =
     | _ => Prose("Signature item")
     }
   | Some(InfoMPat(_)) => Prose("Module name")
+  | Some(InfoProof({user_term, _})) =>
+    message_single(ProofDoc.single(user_term))
   | Some(InfoExp({cls: Mod(ModLet), _})) =>
     message_single(ModLetDecl.single)
   | Some(InfoExp({cls: Mod(ModType), _})) =>
```

</details>

<details open>
<summary><code>src/web/app/explainthis/ExplainThis.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThis.re" baseBlob="8dc344a54bfbc09e3cf1549a41e6e79ebe2b6316" -->

```diff
@@ -1234,14 +1236,12 @@ let decide =
         | Projector(_)
         | Asc(_) => NoDoc // Shouldn't get hit?
         };
-      | Theorem(pat, thm, body) =>
+      | Theorem(pat, thm, pf, body) =>
         let pat_id = IdTagged.rep_id(pat);
         let thm_id = IdTagged.rep_id(thm);
+        let proof_id = IdTagged.rep_id(pf);
         let body_id = IdTagged.rep_id(body);
-        get_message(TheoremExp.tests(~pat_id, ~thm_id, ~body_id));
-      | ProofObject(exp) =>
-        let typ_id = IdTagged.rep_id(exp);
-        get_message(ProofObjectExp.proof_of_exps(~typ_id));
+        get_message(TheoremExp.tests(~pat_id, ~thm_id, ~proof_id, ~body_id));
       | Forall(pat, typ) =>
         let pat_id = IdTagged.rep_id(pat);
         let body_id = IdTagged.rep_id(typ);
```

</details>

<details open>
<summary><code>src/web/app/explainthis/ExplainThisForm.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThisForm.re" baseBlob="a809621b800ee2fd7c7dab3ff253eb785616ca47" -->

```diff
@@ -156,7 +155,9 @@ type example_id =
   | SigLet1
   | SigType1
   | ModuleKeyword1
-  | ModuleKeywordDecl1;
+  | ModuleKeywordDecl1
+  /* Prover forms */
+  | ProofSeq1;
 
 /* No deriving: nothing serializes an `example`, `form` or `group`. Only the id
    enums need serializers, because `ExplainThisModel.t` is what `Store`
```

</details>

<details open>
<summary><code>src/web/app/explainthis/ExplainThisForm.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThisForm.re" baseBlob="a809621b800ee2fd7c7dab3ff253eb785616ca47" -->

```diff
@@ -307,7 +306,12 @@ type form_id =
   | SigLetDecl
   | SigTypeDecl
   | ModuleKeywordExp
-  | ModuleKeywordDecl;
+  | ModuleKeywordDecl
+  /* Prover forms: the Proof sort's own steps. */
+  | ProofEmptyHole
+  | ProofMultiHole
+  | ProofInvalid
+  | ProofSeqStep;
 
 type form = {
   id: form_id,
```

</details>

<details open>
<summary><code>src/web/app/explainthis/Example.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/Example.re" baseBlob="6f776b23ab7010c4a7b87e34bf97a4ca86e8b90a" -->

```diff
@@ -34,6 +34,7 @@ let exp = v => operand(Sort.Exp, v);
 let pat = v => operand(Sort.Pat, v);
 let typ = t => operand(Sort.Typ, t);
 let tpat = v => operand(Sort.TPat, v);
+let proof = v => operand(Sort.Proof, v);
 let mk_list_exp = mk_tile(ListLit, Exp);
 let mk_list_pat = mk_tile(ListLit, Pat);
 let mk_list_typ = mk_tile(ListLit, Typ);
```

</details>

<details open>
<summary><code>src/web/app/explainthis/Example.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/Example.re" baseBlob="6f776b23ab7010c4a7b87e34bf97a4ca86e8b90a" -->

```diff
@@ -99,7 +100,7 @@ let mk_pause = mk_tile(FilterPause, Exp);
 let mk_debug = mk_tile(FilterDebug, Exp);
 let mk_theorem = mk_tile(Theorem, Exp);
 let mk_forall = mk_tile(Forall, Exp);
-let mk_proof_of = mk_tile(ProofOf, Typ);
+let proof_seq = () => mk_monotile(CellJoin, Proof);
 let linebreak = () => Piece.Secondary(Secondary.mk_newline(Id.mk()));
 let space = () => Piece.Secondary(Secondary.mk_space(Id.mk()));
 
```

</details>

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code></summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" baseBlob="88185d55eb6298fedc3612adc544646e95329db8" -->

```diff
@@ -1082,6 +1093,7 @@ let view_of_info = (~globals, ci): list(Node.t) => {
   | InfoMod({cls, _}) => wrapper(div_ok([text(cls |> Cls.show)]))
   | InfoSig({cls, _}) => wrapper(div_ok([text(cls |> Cls.show)]))
   | InfoMPat({cls, _}) => wrapper(div_ok([text(cls |> Cls.show)]))
+  | InfoProof({cls, _}) => wrapper(div_ok([text(cls |> Cls.show)]))
   | InfoExp({cls, message, _} as ie) =>
     wrapper(exp_view(~globals, cls, message, ie))
   | InfoPat({cls, message, _} as ip) =>
```

</details>

<details>
<summary><code>test/Test_ExplainThis.re</code> · Every proof form has written docs that colour its children, and its examples parse.</summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" summary="Every proof form has written docs that colour its children, and its examples parse." baseBlob="3a617bb21dda5bb1bf3a364c5b61dcda0d253bc8" -->

```diff
@@ -761,6 +761,185 @@ let golden_case = ((name, src)) =>
     },
   );
 
+/* --- prover-form documentation completeness ------------------------------ */
+
+/* Every form of the Proof sort must map to a real message, not a generic
+   "Proof term" fallback. `ProofDoc.single` is total over `Proof.term`, so
+   the compiler already guarantees an arm exists; what this test guarantees
+   is that each arm carries prose, that the prose references every child it
+   colors (a coloring whose id never appears in the message paints
+   nothing), that no `%s` placeholder was left unfilled, and that each
+   example's source really parses. */
+
+let contains = (hay: string, needle: string): bool => {
+  let (nh, nn) = (String.length(hay), String.length(needle));
+  let rec go = (i: int) =>
+    i + nn > nh
+      ? false
+      : String.equal(String.sub(hay, ~pos=i, ~len=nn), needle) || go(i + 1);
+  go(0);
+};
+
+let hole_proof = () => Proof.fresh(EmptyHole);
+
+/* Representative terms, one per constructor (and one per shape of the
+   optional `with` clause, which selects a different message). Exhaustive
+   by construction: a new proof form fails to compile here. */
+let representatives = (cls: Proof.cls): list(Proof.t) =>
+  switch (cls) {
+  | Invalid => [Proof.fresh(Invalid("~"))]
+  | EmptyHole => [Proof.fresh(EmptyHole)]
+  | MultiHole => [Proof.fresh(MultiHole([]))]
+  | Seq => [Proof.fresh(Seq(hole_proof(), hole_proof()))]
+  /* Parens are transparent: their doc is the inner form's, so the
+     representative wraps a form that has a worked example. */
+  | Parens => [
+      Proof.fresh(Parens(Proof.fresh(Seq(hole_proof(), hole_proof())))),
+    ]
+  };
+
+/* The degenerate forms carry a message but no worked example. */
+let example_free = (cls: Proof.cls): bool =>
+  switch (cls) {
+  | Invalid
+  | EmptyHole
+  | MultiHole => true
+  | Seq
+  | Parens => false
+  };
+
+let check_doc =
+    (~what: string, ~needs_example: bool, doc: Web.ExplainThisForm.Simple.t) => {
+  let msg = doc.explanation;
+  Alcotest.check(
+    Alcotest.bool,
+    what ++ ": message is real prose",
+    true,
+    String.length(msg) > 80,
+  );
+  Alcotest.check(
+    Alcotest.bool,
+    what ++ ": message is not the generic fallback",
+    false,
+    contains(msg, "Proof term"),
+  );
+  Alcotest.check(
+    Alcotest.bool,
+    what ++ ": no unfilled format placeholder",
+    false,
+    contains(msg, "%s"),
+  );
+  /* Every colored child must be referenced by the message. */
+  let (_, colorings) = doc.abstract;
+  List.iter(
+    ~f=
+      ((_, id)) =>
+        Alcotest.check(
+          Alcotest.bool,
+          what
+          ++ ": message references its colored child "
+          ++ Id.to_string(id),
+          true,
+          contains(msg, Id.to_string(id)),
+        ),
+    colorings,
+  );
+  if (needs_example) {
+    Alcotest.check(
+      Alcotest.bool,
+      what ++ ": has at least one example",
+      true,
+      !List.is_empty(doc.examples),
+    );
+  };
+  /* An example whose source failed to parse comes back as an empty
+     segment, so this checks the example programs are real syntax. */
+  List.iter(
+    ~f=
+      (ex: Web.ExplainThisForm.example) =>
+        Alcotest.check(
+          Alcotest.bool,
+          what ++ ": example parses",
+          true,
+          !List.is_empty(Lazy.force(ex.term)),
+        ),
+    doc.examples,
+  );
+};
+
+let test_proof_forms_documented = () =>
+  List.iter(
+    ~f=
+      (cls: Proof.cls) =>
+        List.iter(
+          ~f=
+            p =>
+              check_doc(
+                ~what=Proof.show_cls(cls),
+                ~needs_example=!example_free(cls),
+                Web.ProofDoc.single(p),
+              ),
+          representatives(cls),
+        ),
+    Proof.all_of_cls,
+  );
+
+/* End-to-end: the cursor inspector's own path. `color_map_of` gives an
+   empty color map for plain prose and a populated one for a form whose
+   message references its children, so a non-empty map on every InfoProof
+   in these programs asserts that the dispatch reaches ProofDoc rather than
+   a stub. Between them the sources cover every step form that takes
+   children. */
+let proof_sources = ["theorem t = 1 + 4 == 5 proof ?; ? in 0"];
+
+let parse_exp = (s: string) =>
+  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
+  | Some(e) => e
+  | None => Alcotest.fail("Failed to parse: " ++ s)
+  };
+
+let test_cursor_on_proof_step_explains = () => {
+  let seen = ref(0);
+  List.iter(
+    ~f=
+      src => {
+        let info_map = statics(parse_exp(src));
+        Id.Map.iter(
+          (_id, info: Info.t) =>
+            switch (info) {
+            | InfoProof({user_term, _}) =>
+              switch (user_term.term) {
+              /* The degenerate forms have no children to color. */
+              | EmptyHole
+              | MultiHole(_)
+              | Invalid(_) => ()
+              | _ =>
+                incr(seen);
+                let (color_map, _) =
+                  ET.color_map_of(~globals, ET.decide(~docs, Some(info)));
+                Alcotest.check(
+                  Alcotest.bool,
+                  Proof.show_cls(Proof.cls_of_term(user_term.term))
+                  ++ ": cursor gets a message referencing its children",
+                  false,
+                  Id.Map.is_empty(color_map),
+                );
+              }
+            | _ => ()
+            },
+          info_map,
+        );
+      },
+    proof_sources,
+  );
+  Alcotest.check(
+    Alcotest.bool,
+    "the sources really contain proof steps",
+    true,
+    seen^ >= 1,
+  );
+};
+
 let tests = (
   "ExplainThis",
   [
```

</details>

<details open>
<summary><code>test/Test_ExplainThis.re</code></summary>

<!-- changetour:hunk file="test/Test_ExplainThis.re" baseBlob="3a617bb21dda5bb1bf3a364c5b61dcda0d253bc8" -->

```diff
@@ -770,6 +949,16 @@ let tests = (
     ),
     coverage_case,
     pairing_case,
+    Alcotest.test_case(
+      "every prover form has a real message",
+      `Quick,
+      test_proof_forms_documented,
+    ),
+    Alcotest.test_case(
+      "cursor on a proof step gets a real message",
+      `Quick,
+      test_cursor_on_proof_step_explains,
+    ),
     ...List.map(~f=golden_case, corpus),
   ],
 );
```

</details>

## Proof syntax in the editor and the parsers

In the editor, a theorem's mold gains a `Proof` child after `proof`, and `;`, `?` and parentheses get `Proof` molds. `MakeTerm` reads that sort into a `Proof.t`, and `Segment` remolds it like the other sorts. The theorem family contributes no infix-delimiter prefixes: otherwise the `p` of `proof` would turn a variable `p` into an operator in a half-typed buffer.

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="d7b4081d72384798a3f46bf704a43453ca8d6b26" -->

```diff
@@ -293,7 +293,7 @@ let rows_of: family => list(row) =
       mk_pre_c(L, P.let_, Drv(Exp), [Drv(Pat), Drv(Exp)]),
       mk_pre_c(L, P.let_, Exp, [Pat, Exp]),
     ]
-  | Theorem => [mk_pre_c(L, P.let_, Exp, [Pat, Exp])]
+  | Theorem => [mk_pre_c(L, P.let_, Exp, [Pat, Exp, Proof])]
   | TypeAlias => [mk_pre_c(L, P.let_, Exp, [TPat, Typ])]
   | ModBody => [mk_op_c(LT, Exp, [Mod]), mk_op_c(LT, Typ, [Sig])]
   | ModLet => [mk_pre_c'(L, P.let_, Mod, [Pat], Exp)]
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="d7b4081d72384798a3f46bf704a43453ca8d6b26" -->

```diff
@@ -100,6 +100,7 @@ let rows_of: family => list(row) =
       mk_infix(Exp, P.semi),
       mk_infix(Mod, P.mod_seq),
       mk_infix(Sig, P.mod_seq),
+      mk_infix(Proof, P.semi),
     ]
   | Plus => [
       mk_infix(Exp, P.plus),
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="d7b4081d72384798a3f46bf704a43453ca8d6b26" -->

```diff
@@ -200,6 +201,7 @@ let rows_of: family => list(row) =
       mk_parens(Drv(Exp)),
       mk_parens(Drv(Pat)),
       mk_parens(Drv(Typ)),
+      mk_parens(Proof),
     ]
   | ApEmpty => [
       mk_post_c(LT, P.ap, Exp, []),
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="d7b4081d72384798a3f46bf704a43453ca8d6b26" -->

```diff
@@ -216,8 +218,6 @@ let rows_of: family => list(row) =
   | ApExpTyp => [mk_post_c(L, P.ap, Exp, [Typ])]
   | Case => [mk_op_c(L, Exp, [Rul]), mk_op_c(L, Drv(Exp), [Drv(Exp)])]
   | Test => [mk_op_c(L, Exp, [Exp])]
-  | ProofOf => [mk_op_c(L, Typ, [Exp])]
-  | ProofObject => [mk_op_c(L, Exp, [Exp])]
   | HintedTest => [mk_op_c(L, Exp, [Exp, Exp])]
   | Fun => [
       mk_pre_c(L, P.fun_, Exp, [Pat]),
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="d7b4081d72384798a3f46bf704a43453ca8d6b26" -->

```diff
@@ -383,8 +383,12 @@ let is_annoying_delim = t =>
  * delimiter */
 let infix_delimiter_ops_prefixes: list(Token.t) =
   forms
-  |> List.filter_map(~f=((_, form: def)) => {
+  |> List.filter_map(~f=((fam, form: def)) => {
        switch ((form.mold.nibs |> snd).shape) {
+       /* The theorem's `proof` delimiter would make the common short
+          variable `p` mold as an operator in broken buffers outside
+          proofs. */
+       | _ when fam == Theorem => None
        /* Only NON-leading delimiters contribute prefixes. A
           non-leading delimiter (the `in` of a let) is typed in infix
           position, where the backup infix mold smooths entry. A
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="d7b4081d72384798a3f46bf704a43453ca8d6b26" -->

```diff
@@ -492,13 +496,16 @@ let get_atomic_form: atomic_form => (Token.t => bool, list(Mold.t)) =
     )
   | ExplicitHole => (
       Token.is_explicit_hole,
-      [op(Exp), op(Pat), op(Typ), op(TPat), op(Drv(Typ))],
+      [op(Exp), op(Pat), op(Typ), op(TPat), op(Drv(Typ)), op(Proof)],
     )
   | ImplicitHoleMarker => (
       Token.is_implicit_hole_marker,
-      [op(Exp), op(Pat), op(Typ), op(TPat), op(Drv(Typ))],
+      [op(Exp), op(Pat), op(Typ), op(TPat), op(Drv(Typ)), op(Proof)],
+    )
+  | LLMHole => (
+      Token.is_llm_hole,
+      [op(Exp), op(Pat), op(Typ), op(TPat), op(Proof)],
     )
-  | LLMHole => (Token.is_llm_hole, [op(Exp), op(Pat), op(Typ), op(TPat)])
   | Wild => (Token.is_wild, [op(Pat), op(Drv(Exp))])
   | String => (Token.is_string, [op(Exp), op(Pat)])
   | QuotedLabel => (Token.is_quoted_label, [op(Exp), op(Pat), op(Typ)])
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="d7b4081d72384798a3f46bf704a43453ca8d6b26" -->

```diff
@@ -596,9 +603,10 @@ module Expansion = {
 
   /* Get expansion for a token in a specific sort context.
      Returns monotile if no expansion exists for this sort.
-     Exception: Rul context is permissive - falls back to any expansion.
-     This is because Rul (case rules) contains Exp/Pat operands but has no
-     direct forms for things like parens. Other sorts remain strict. */
+     Exception: Rul context is permissive - it falls back to any
+     expansion, because rules contain operands of other sorts but have no
+     direct forms for things like parens. Proof words stay names in a
+     case's rules. Other sorts remain strict. */
   let get = (sort: Sort.t, t: Token.t): (Label.t, Direction.t) => {
     let matching =
       sorted_expansions
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="d7b4081d72384798a3f46bf704a43453ca8d6b26" -->

```diff
@@ -608,11 +616,11 @@ module Expansion = {
     | None =>
       switch (sort) {
       | Rul =>
-        /* Rul context: fall back to any expansion since rules contain
-           Exp/Pat operands but have no direct operand forms. */
         let any_match =
           sorted_expansions
-          |> List.find(~f=((tok, _, _, _)) => String.equal(tok, t));
+          |> List.find(~f=((tok, s, _, _)) =>
+               String.equal(tok, t) && s != Proof
+             );
         switch (any_match) {
         | Some((_, _, lbl, dir)) => (lbl, dir)
         | None => ([t], Right)
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/Form.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/Form.re" baseBlob="d7b4081d72384798a3f46bf704a43453ca8d6b26" -->

```diff
@@ -849,7 +857,8 @@ let parens_form = (sort: Sort.t): (t, Sort.t) =>
   | Drv(Prop)
   | Drv(Exp)
   | Drv(Pat)
-  | Drv(Typ) => (Compound(Parens), sort)
+  | Drv(Typ)
+  | Proof => (Compound(Parens), sort)
   | _ => classify_label(sort, Token.tuple_lbl)
   };
 
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" baseBlob="8f709a913bd245871485ca1ffc381857f70c48ca" -->

```diff
@@ -501,6 +501,7 @@ let rec go_s = (s: Sort.t, skel: Skel.t, seg: Segment.t): Any.t =>
   | Mod => Mod(mod_(unsorted(Mod, skel, seg))) /* Phase 1.2: proper module parsing */
   | Sig => Sig(sig_(unsorted(Sig, skel, seg)))
   | MPat => MPat(mpat(unsorted(MPat, skel, seg)))
+  | Proof => Proof(proof(unsorted(Proof, skel, seg)))
   | Any =>
     let sort = Segment.sort_of(skel, seg);
     if (sort == Any) {
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" baseBlob="8f709a913bd245871485ca1ffc381857f70c48ca" -->

```diff
@@ -929,8 +928,8 @@ and exp_term: unsorted => (Exp.term, list(Id.t)) = {
         | (F(Compound(Let)), [Pat(pat), Exp(def)]) => Let(pat, def, r)
         | (F(Compound(ModuleExp)), [MPat(mp), Exp(def)]) =>
           ModuleExp(mp, def, r)
-        | (F(Compound(Theorem)), [Pat(pat), Exp(thm)]) =>
-          Theorem(pat, thm, r)
+        | (F(Compound(Theorem)), [Pat(pat), Exp(thm), Proof(pf)]) =>
+          Theorem(pat, thm, pf, r)
         | (F(Compound(FilterHide)), [Exp(filter)]) =>
           Filter(
             Filter({
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code> · `MakeTerm.proof` reads the proof sort: `?`, parens and `;`, and anything else is a hole or invalid.</summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" summary="`MakeTerm.proof` reads the proof sort: `?`, parens and `;`, and anything else is a hole or invalid." baseBlob="8f709a913bd245871485ca1ffc381857f70c48ca" -->

```diff
@@ -1734,6 +1732,39 @@ and mpat_term: unsorted => TermBase.MPat.term = {
   | (Pre(_) | Post(_) | Bin(_)) as tm => ret(hole(tm));
 }
 
+and proof = unsorted => {
+  let term = proof_term(unsorted);
+  let lexeme = take_lexeme();
+  return(p => Proof(p), ~lexeme, ids(unsorted), term);
+}
+and proof_term: unsorted => Proof.term = {
+  let hole = unsorted => Proof.hole(kids_of_unsorted(unsorted));
+  fun
+  | Op(tiles) as tm =>
+    switch (tiles) {
+    | ([(_id, tile)], []) =>
+      switch (tile) {
+      | (F(Tok(t)), []) when is_hole_label(t) =>
+        set_lexeme(t);
+        hole(tm);
+      | (F(Compound(Parens)), [Proof(body)]) => Parens(body)
+      | (F(Compound(Parens)), [kid]) =>
+        /* Cross-sort parens (see the exp case) */
+        Parens(IdTagged.mk_internal([Id.mk()], Proof.hole([kid])))
+      | (F(Tok(t)), []) when t != " " && !Token.is_explicit_hole(t) =>
+        Invalid(t)
+      | _ => hole(tm)
+      }
+    | _ => hole(tm)
+    }
+  | Bin(Proof(p1), tiles, Proof(p2)) as tm =>
+    switch (tiles) {
+    | ([(_id, (F(Compound(CellJoin)), []))], []) => Seq(p1, p2)
+    | _ => hole(tm)
+    }
+  | (Pre(_) | Post(_) | Bin(_)) as tm => hole(tm);
+}
+
 and rul = (unsorted): Rul.t => {
   let e = exp(unsorted);
   let mk_rules = (scrut: Exp.t, rules, ids): Rul.t => {
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" baseBlob="8f709a913bd245871485ca1ffc381857f70c48ca" -->

```diff
@@ -1977,12 +2015,13 @@ let for_projection =
           switch (tpat(unsorted)) {
           | _ => Some(TPat(tpat(unsorted)))
           }
-        /* Rul case below prevents returning pseudo-terms
+        /* Rul cases below prevent returning pseudo-terms
          * consisting of case scrutinee + rule(s) */
         | Rul => None
         | Mod => Some(Mod(mod_(unsorted)))
         | Sig => Some(Sig(sig_(unsorted)))
         | MPat => Some(MPat(mpat(unsorted)))
+        | Proof => Some(Proof(proof(unsorted)))
         /* Default unresolved sort to Exp, matching go_s above.
          * Reject bare Tuple(_) for the same reason as the Exp
          * branch: at top level it isn't well-structured in
```

</details>

<details open>
<summary><code>src/language/grammar/FormId.re</code></summary>

<!-- changetour:hunk file="src/language/grammar/FormId.re" baseBlob="dc3a3c2e5d0a19d30d8cedd5630f58b13c2462bc" -->

```diff
@@ -250,7 +246,7 @@ let label_of_family: family => Label.t =
   | Impl => ["==>"]
   | If => ["if", "then", "else"]
   | Let => ["let", "=", "in"]
-  | Theorem => ["theorem", "=", "in"]
+  | Theorem => ["theorem", "=", "proof", "in"]
   | TypeAlias => ["type", "=", "in"]
   | ModBody => Token.mod_lbl
   | ModLet => ["let", "="]
```

</details>

<details open>
<summary><code>src/haz3lcore/tiles/Segment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/tiles/Segment.re" baseBlob="21f5d4aeb1622255cf6f2f24b7aff03dcc43c83f" -->

```diff
@@ -187,6 +187,7 @@ let rec remold = (~shape=Nib.Shape.concave(), seg: t, s: Sort.t) =>
   | Mod => remold_mod(shape, seg)
   | Sig => remold_sig(shape, seg)
   | MPat => remold_mpat(shape, seg)
+  | Proof => remold_proof(shape, seg)
   }
 and remold_tile = (s: Sort.t, shape, t: Tile.t): option(Tile.t) => {
   open OptUtil.Syntax;
```

</details>

<details open>
<summary><code>src/haz3lcore/tiles/Segment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/tiles/Segment.re" baseBlob="21f5d4aeb1622255cf6f2f24b7aff03dcc43c83f" -->

```diff
@@ -569,6 +570,12 @@ and remold_exp_uni = (shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) =>
             remold_template_uni(sort, shape, tl);
           let (remolded_exp, shape, rest) = remold_exp_uni(shape, rest, []);
           ([Piece.Tile(t), ...remolded_drv] @ remolded_exp, shape, rest);
+        | (_, {shape, sort: Proof}) =>
+          let (remolded_proof, shape, rest) =
+            remold_proof_uni(shape, tl, [Sort.Exp, ...parent_sorts]);
+          let (remolded_exp, shape, rest) =
+            remold_exp_uni(shape, rest, parent_sorts);
+          ([Piece.Tile(t), ...remolded_proof] @ remolded_exp, shape, rest);
         | _ =>
           let (remolded, shape, rest) =
             remold_exp_uni(snd(Tile.shapes(t)), tl, parent_sorts);
```

</details>

<details open>
<summary><code>src/haz3lcore/tiles/Segment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/tiles/Segment.re" baseBlob="21f5d4aeb1622255cf6f2f24b7aff03dcc43c83f" -->

```diff
@@ -649,6 +656,10 @@ and remold_exp = (shape, seg: t): t =>
           let (remolded, shape, rest) =
             remold_mod_uni(shape, tl, [Sort.Exp]);
           [Piece.Tile(t), ...remolded] @ remold_exp(shape, rest);
+        | (_, {shape, sort: Proof}) =>
+          let (remolded, shape, rest) =
+            remold_proof_uni(shape, tl, [Sort.Exp]);
+          [Piece.Tile(t), ...remolded] @ remold_exp(shape, rest);
         | _ => [Tile(t), ...remold_exp(snd(Tile.shapes(t)), tl)]
         }
       }
```

</details>

<details open>
<summary><code>src/haz3lcore/tiles/Segment.re</code> · `remold_proof`, the proof sort's remolding, which hands pattern and expression children to their own remolders.</summary>

<!-- changetour:hunk file="src/haz3lcore/tiles/Segment.re" summary="`remold_proof`, the proof sort's remolding, which hands pattern and expression children to their own remolders." baseBlob="21f5d4aeb1622255cf6f2f24b7aff03dcc43c83f" -->

```diff
@@ -810,6 +821,83 @@ and remold_mpat = (shape, seg: t): t =>
         }
       }
     }
+  }
+and remold_proof_uni = (shape, seg: t, parent_sorts): (t, Nib.Shape.t, t) =>
+  switch (seg) {
+  | [] => ([], shape, [])
+  | [hd, ...tl] =>
+    switch (hd) {
+    | Secondary(_)
+    | Grout(_) =>
+      let (remolded, shape, rest) =
+        remold_proof_uni(shape, tl, parent_sorts);
+      ([hd, ...remolded], shape, rest);
+    | Projector(p) =>
+      let (remolded, shape, rest) =
+        remold_proof_uni(snd(ProjectorCore.shapes(p)), tl, parent_sorts);
+      ([hd, ...remolded], shape, rest);
+    | Tile(t) =>
+      switch (remold_tile(Proof, shape, t)) {
+      | None => ([], shape, seg)
+      | Some(t) when !Tile.has_end(Right, t) =>
+        let (_, r) = Tile.nibs(t);
+        let remolded = remold(~shape=r.shape, tl, r.sort);
+        let (_, shape, _) = shape_affix(Left, remolded, r.shape);
+        ([Tile(t), ...remolded], shape, []);
+      | Some(t) =>
+        switch (Tile.nibs(t)) {
+        | (_, {shape, sort: Pat}) =>
+          let (remolded_pat, shape, rest) =
+            remold_pat_uni(shape, tl, [Sort.Proof, ...parent_sorts]);
+          let (remolded_proof, shape, rest) =
+            remold_proof_uni(shape, rest, parent_sorts);
+          ([Piece.Tile(t), ...remolded_pat] @ remolded_proof, shape, rest);
+        | (_, {shape, sort: Exp}) =>
+          let (remolded_exp, shape, rest) =
+            remold_exp_uni(shape, tl, [Sort.Proof, ...parent_sorts]);
+          let (remolded_proof, shape, rest) =
+            remold_proof_uni(shape, rest, parent_sorts);
+          ([Piece.Tile(t), ...remolded_exp] @ remolded_proof, shape, rest);
+        | _ =>
+          let (remolded, shape, rest) =
+            remold_proof_uni(snd(Tile.shapes(t)), tl, parent_sorts);
+          ([Tile(t), ...remolded], shape, rest);
+        }
+      }
+    }
+  }
+and remold_proof = (shape, seg: t): t =>
+  switch (seg) {
+  | [] => []
+  | [hd, ...tl] =>
+    switch (hd) {
+    | Secondary(_)
+    | Grout(_) => [hd, ...remold_proof(shape, tl)]
+    | Projector(p) => [
+        hd,
+        ...remold_proof(snd(ProjectorCore.shapes(p)), tl),
+      ]
+    | Tile(t) =>
+      switch (remold_tile(Proof, shape, t)) {
+      | None => [Tile(t), ...remold_proof(snd(Tile.shapes(t)), tl)]
+      | Some(t) when !Tile.has_end(Right, t) =>
+        let (_, r) = Tile.nibs(t);
+        let remolded = remold(~shape=r.shape, tl, r.sort);
+        [Tile(t), ...remolded];
+      | Some(t) =>
+        switch (Tile.nibs(t)) {
+        | (_, {shape, sort: Pat}) =>
+          let (remolded, shape, rest) =
+            remold_pat_uni(shape, tl, [Sort.Proof]);
+          [Piece.Tile(t), ...remolded] @ remold_proof(shape, rest);
+        | (_, {shape, sort: Exp}) =>
+          let (remolded, shape, rest) =
+            remold_exp_uni(shape, tl, [Sort.Proof]);
+          [Piece.Tile(t), ...remolded] @ remold_proof(shape, rest);
+        | _ => [Tile(t), ...remold_proof(snd(Tile.shapes(t)), tl)]
+        }
+      }
+    }
   };
 
 /* Note: This was previously memoized via Core.Memo.general(~cache_size_bound=10000, ...).
```

</details>

<details>
<summary><code>test/Test_CanonicalCompletion.re</code> · A pinned count of molds per sort moves, since the proof forms add labels.</summary>

<!-- changetour:hunk file="test/Test_CanonicalCompletion.re" summary="A pinned count of molds per sort moves, since the proof forms add labels." baseBlob="0b8f090c38c5fe85964b2918e3b535647c557b45" -->

```diff
@@ -1893,15 +1893,16 @@ let clippable_guard_tests = {
     Alcotest.test_case("form-table sort coverage", `Quick, () =>
       Alcotest.(check(string))(
         "coverage",
-        /* Pat 8 -> 9: negative literal patterns (#2419) gave `-` a
-           Pat mold. Re-decided, not repinned blindly: 9/88 is still
-           real signal, so clippable_sort stands.
-           Typ 14 -> 15, TPat 2 -> 4: #2448's symbolic delimiter-prefix
-           backup molds (Form.symbolic_delim_prefixes = `-`, `=`) reach
-           the InfixDelimiterPrefix atomic, which molds at all four
-           sorts. Re-decided: both frontiers stay far from vacuous, so
-           clippable_sort stands. */
-        "Exp 67/88 | Pat 9/88 | Typ 15/88 | TPat 4/88 | Rul 1/88",
+        /* If this drifts, re-make the `clippable_sort` decision (pinned
+           by the next test) rather than bumping the number. An Exp
+           frontier is vacuous (68 of 105 labels carry an Exp mold),
+           while Pat, Typ and TPat stay narrow. Pat counts negative
+           literal patterns; Typ and TPat count the
+           symbolic delimiter-prefix backup molds
+           (Form.symbolic_delim_prefixes = `-`, `=`), which mold at all
+           four sorts. All four also count the proof's one-token `step`,
+           which as a bare word takes the atomic molds. */
+        "Exp 68/104 | Pat 10/104 | Typ 15/104 | TPat 5/104 | Rul 1/104",
         table,
       )
     ),
```

</details>

<details open>
<summary><code>test/Test_MakeTerm.re</code></summary>

<!-- changetour:hunk file="test/Test_MakeTerm.re" baseBlob="5da22a61c41c137303b30ae46462aba763626901" -->

```diff
@@ -406,5 +406,17 @@ let tests =
           ();
         },
       ),
+      /* Malformed proof text makes a hole term, never an exception. */
+      test_case(
+        "Malformed proof: have with two proof clauses in an induction case",
+        `Quick,
+        () => {
+          let _ =
+            parse_exp(
+              "theorem fill = true proof induction x | h => have p proof y proof induction a | [] => ? in 0",
+            );
+          ();
+        },
+      ),
     ],
   );
```

</details>

The menhir parser lexes the prover's words through one lookup table, since a rule per keyword overflows ocamllex. `proof` is a soft keyword: the parser's new `name` rule accepts it wherever a name goes, as the editor does. `$e`-style metavariables lex as identifiers so later focus selectors can use them.

<details open>
<summary><code>src/menhirParser/Lexer.mll</code></summary>

<!-- changetour:hunk file="src/menhirParser/Lexer.mll" baseBlob="d3886aa1e410313ebc91cfde6940ae9a130dfa69" -->

```diff
@@ -16,6 +16,16 @@ let pop_delim () =
 let semi_token () =
   match !delim_stack with '{' :: _ -> MOD_SEMI | _ -> SEMI_COLON
 
+(* The prover's keywords. Matching them as separate rules overflows
+   ocamllex's transition table, so `identifier` looks them up instead.
+   The parser's `name` rule accepts most of them as names too; a word added
+   here needs an arm there. *)
+let prover_keywords : (string, token) Stdlib.Hashtbl.t =
+  let t = Stdlib.Hashtbl.create 32 in
+  List.iter ~f:(fun (k, v) -> Stdlib.Hashtbl.replace t k v)
+    [ ("theorem", THEOREM); ("proof", PROOF); ("forall", FORALL) ];
+  t
+
 let advance_line lexbuf =
   let pos = lexbuf.lex_curr_p in
   let pos' = { pos with
```

</details>

<details open>
<summary><code>src/menhirParser/Lexer.mll</code></summary>

<!-- changetour:hunk file="src/menhirParser/Lexer.mll" baseBlob="d3886aa1e410313ebc91cfde6940ae9a130dfa69" -->

```diff
@@ -94,6 +104,9 @@ let name_rest = ['a'-'z' 'A'-'Z' '0'-'9' '_'] | nonascii
 (* `'` continues a variable but not a constructor, as in the editor. *)
 let var_rest = name_rest | '\''
 let identifier = name_start var_rest*
+(* `$e`, `$x`: the metavariables of focus selectors, which the editor reads
+   as ordinary variables. Either case may follow the `$`. *)
+let metavariable = '$' (name_start | ['A'-'Z']) var_rest*
 let constructor_ident = ['A'-'Z'] name_rest*
 let sexp_string = '`' [^'`']* '`'
 let ints = ['0'-'9']+
```

</details>

<details open>
<summary><code>src/menhirParser/Lexer.mll</code></summary>

<!-- changetour:hunk file="src/menhirParser/Lexer.mll" baseBlob="d3886aa1e410313ebc91cfde6940ae9a130dfa69" -->

```diff
@@ -215,7 +228,11 @@ rule token =
     | "named_fun" {NAMED_FUN}
     | "poly" {POLY}
     | "rec" {REC}
-    | identifier as i { IDENT(i) }
+    | metavariable as i { IDENT(i) }
+    | identifier as i
+      { match Stdlib.Hashtbl.find_opt prover_keywords i with
+        | Some t -> t
+        | None -> IDENT(i) }
     | constructor_ident as i { CONSTRUCTOR_IDENT(i)}
     | eof { EOF }
     | _ { raise (Failure ("Lex error: unknown char: '" ^ Lexing.lexeme lexbuf ^ "'")) }
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="ab5fbc60c432d96fb5c45c7438fedcb7cbd1d6fa" -->

```diff
@@ -117,7 +117,11 @@ open AST
 
 %token SEMI_COLON
 
+(* Prover forms *)
 %token IMPLIES
+%token FORALL
+%token THEOREM
+%token PROOF
 
 
 
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="ab5fbc60c432d96fb5c45c7438fedcb7cbd1d6fa" -->

```diff
@@ -229,8 +233,17 @@ program:
 binExp:
     | e1 = exp; b = binOp; e2 = exp { BinExp (e1, b, e2) }
 
+(* Proof keywords are tokens so that proof syntax can see them, but anywhere
+   a name goes they are ordinary names, as in the editor. Each needs an arm
+   here and an entry in the lexer's prover_keywords. `theorem` and `forall`
+   stay reserved: they open expression forms, so as names they would clash
+   with those forms on `(`, and the editor reserves them too. *)
+name:
+    | i = IDENT { i }
+    | PROOF { "proof" }
+
 label:
-    | l = IDENT { l }
+    | l = name { l }
     | l = QUOTED_LABEL { l }
     (* Ill-sorted labels appear in error-demo slides: (1="hello") *)
     | i = INT { Bigint.to_string(i) }
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="ab5fbc60c432d96fb5c45c7438fedcb7cbd1d6fa" -->

```diff
@@ -258,7 +271,7 @@ sumTyp:
     
 typ:
     | c = CONSTRUCTOR_IDENT { TypVar(c) }
-    | c = IDENT { TypVar(c) }
+    | c = name { TypVar(c) }
     | T_TYP; s = STRING { InvalidTyp(s) }
     | PROJECTOR_INVOKE; OPEN_PAREN; t = typ; CLOSE_PAREN; { t }
     | INT_TYPE { IntType }
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="ab5fbc60c432d96fb5c45c7438fedcb7cbd1d6fa" -->

```diff
@@ -320,7 +333,7 @@ nonAscriptingPat:
     | FLOAT_TYPE { ConstructorPat("Float", None) }
     | BOOL_TYPE { ConstructorPat("Bool", None) }
     | STRING_TYPE { ConstructorPat("String", None) }
-    | p = IDENT { VarPat(p) }
+    | p = name { VarPat(p) }
     | i = INT { AtomPat (Int i) }
     | f = FLOAT { AtomPat (Float f) }
     | s = STRING { AtomPat (String s)}
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="ab5fbc60c432d96fb5c45c7438fedcb7cbd1d6fa" -->

```diff
@@ -402,7 +415,7 @@ ascTyp:
     | POLY; a = tpat; DASH_ARROW; t = ascTyp { PolyType(a, t) }
     | REC; c = tpat; DASH_ARROW; t = ascTyp { RecType(c, t) }
     | c = CONSTRUCTOR_IDENT { TypVar(c) }
-    | c = IDENT { TypVar(c) }
+    | c = name { TypVar(c) }
     | INT_TYPE { IntType }
     | SINT_TYPE { SIntType }
     | NAT_TYPE { NatType }
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="ab5fbc60c432d96fb5c45c7438fedcb7cbd1d6fa" -->

```diff
@@ -421,7 +434,15 @@ ascTyp:
    production consumes. *)
 funExp: 
     | FUN; p = funPat; DASH_ARROW; e1 = exp; { Fun (p, e1, None) }
-    | NAMED_FUN; name = IDENT; p = funPat; DASH_ARROW; e1 = exp { Fun (p, e1, Some(name)) }
+    | NAMED_FUN; n = name; p = funPat; DASH_ARROW; e1 = exp { Fun (p, e1, Some(n)) }
+
+forallExp:
+    | FORALL; p = funPat; DASH_ARROW; e = exp; { ForallExp (p, e) }
+
+proof:
+    | QUESTION { EmptyHoleProof }
+    | pf1 = proof; SEMI_COLON; pf2 = proof { ProofSeq(pf1, pf2) }
+    | OPEN_PAREN; pf = proof; CLOSE_PAREN { ParenProof(pf) }
 
 
 %inline ifExp:
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="ab5fbc60c432d96fb5c45c7438fedcb7cbd1d6fa" -->

```diff
@@ -437,7 +458,7 @@ tpat:
     | TP_TPAT; s = STRING {InvalidTPat(s)}
     | p = PROJECTOR_INVOKE {InvalidTPat(p)}
     | QUESTION {EmptyHoleTPat}
-    | v = IDENT {VarTPat v}
+    | v = name {VarTPat v}
     | v = CONSTRUCTOR_IDENT {VarTPat v}
 
 unExp:
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="ab5fbc60c432d96fb5c45c7438fedcb7cbd1d6fa" -->

```diff
@@ -453,7 +474,7 @@ exp:
     | b = binExp { b }
     | i = INT { Atom (Int i) }
     | f = FLOAT { Atom (Float f) }
-    | v = IDENT { Var v }
+    | v = name { Var v }
     | l = LIVELIT_IDENT { LivelitName l }
     (* Base-type keywords are ordinary constructors in exp position
        (HTML's Int/Float/Bool/String nodes) — MakeTerm parity. *)
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="ab5fbc60c432d96fb5c45c7438fedcb7cbd1d6fa" -->

```diff
@@ -489,13 +510,15 @@ exp:
     | LET; p1 = pat; COMMA; ps = separated_nonempty_list(COMMA, pat); SINGLE_EQUAL; e1 = exp; IN; e2 = exp { Let (TuplePat(p1 :: ps), e1, e2) } %prec LET_EXP
     | LET; i = pat; SINGLE_EQUAL; e1 = exp; COMMA; es = separated_nonempty_list(COMMA, exp); IN; e2 = exp { Let (i, TupleExp(e1 :: es), e2) } %prec LET_EXP
     | LET; p1 = pat; COMMA; ps = separated_nonempty_list(COMMA, pat); SINGLE_EQUAL; e1 = exp; COMMA; es = separated_nonempty_list(COMMA, exp); IN; e2 = exp { Let (TuplePat(p1 :: ps), TupleExp(e1 :: es), e2) } %prec LET_EXP
-    | MODULE; i = IDENT; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { ModuleExp(VarPat(i), e1, e2) } %prec LET_EXP
+    | MODULE; i = name; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { ModuleExp(VarPat(i), e1, e2) } %prec LET_EXP
     | MODULE; c = CONSTRUCTOR_IDENT; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { ModuleExp(VarPat(c), e1, e2) } %prec LET_EXP
-    | MODULE; i = IDENT; COLON; t = typ; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { ModuleExp(AscPat(VarPat(i), t), e1, e2) } %prec LET_EXP
+    | MODULE; i = name; COLON; t = typ; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { ModuleExp(AscPat(VarPat(i), t), e1, e2) } %prec LET_EXP
     | MODULE; c = CONSTRUCTOR_IDENT; COLON; t = typ; SINGLE_EQUAL; e1 = exp; IN; e2 = exp { ModuleExp(AscPat(VarPat(c), t), e1, e2) } %prec LET_EXP
     | i = ifExp { i }
     | TRUE { Atom (Bool true) }
     | f = funExp {f}
+    | f = forallExp {f}
+    | THEOREM; p = pat; SINGLE_EQUAL; e1 = exp; PROOF; pf = proof; IN; e2 = exp { Theorem (p, e1, pf, e2) } %prec LET_EXP
     | FALSE { Atom (Bool false) }
     | FIX;  p = funPat; DASH_ARROW; e = exp { FixF(p, e) }
     | TYP_FUN; t = tpat; DASH_ARROW; e = exp {TypFun(t, e)}
```

</details>

<details open>
<summary><code>src/menhirParser/Parser.mly</code></summary>

<!-- changetour:hunk file="src/menhirParser/Parser.mly" baseBlob="ab5fbc60c432d96fb5c45c7438fedcb7cbd1d6fa" -->

```diff
@@ -526,9 +549,9 @@ modItemExp:
 
 modItem:
     | LET; i = pat; SINGLE_EQUAL; e = modItemExp { ModItemLet(i, e) }
-    | MODULE; i = IDENT; SINGLE_EQUAL; e = modItemExp { ModItemModule(VarPat(i), e) }
+    | MODULE; i = name; SINGLE_EQUAL; e = modItemExp { ModItemModule(VarPat(i), e) }
     | MODULE; c = CONSTRUCTOR_IDENT; SINGLE_EQUAL; e = modItemExp { ModItemModule(VarPat(c), e) }
-    | MODULE; i = IDENT; COLON; t = typ; SINGLE_EQUAL; e = modItemExp { ModItemModule(AscPat(VarPat(i), t), e) }
+    | MODULE; i = name; COLON; t = typ; SINGLE_EQUAL; e = modItemExp { ModItemModule(AscPat(VarPat(i), t), e) }
     | MODULE; c = CONSTRUCTOR_IDENT; COLON; t = typ; SINGLE_EQUAL; e = modItemExp { ModItemModule(AscPat(VarPat(c), t), e) }
     | TYP; tp = tpat; SINGLE_EQUAL; ty = typ { ModItemType(tp, ty) }
     | e = modItemExp { ModItemExp(e) }
```

</details>

<details open>
<summary><code>src/menhirParser/AST.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/AST.re" baseBlob="3d6cfadccc7405c78dccbf1b632290b914f10df6" -->

```diff
@@ -141,8 +140,7 @@ and exp =
   | BinExp(exp, bin_op, exp)
   | UnOp(op_un, exp)
   | Let(pat, exp, exp)
-  | Theorem(pat, exp, exp)
-  | ProofObject(exp)
+  | Theorem(pat, exp, proof, exp)
   | Fun(pat, exp, option(string))
   | ForallExp(pat, exp)
   | CaseExp(exp, list((pat, exp)))
```

</details>

<details open>
<summary><code>src/menhirParser/AST.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/AST.re" baseBlob="3d6cfadccc7405c78dccbf1b632290b914f10df6" -->

```diff
@@ -176,6 +174,12 @@ and exp =
   | Module(list(mod_item))
   | ModuleExp(pat, exp, exp)
 
+/* The proof sort (`proof_term` in Grammar.re). */
+and proof =
+  | EmptyHoleProof
+  | ProofSeq(proof, proof)
+  | ParenProof(proof)
+
 and mod_item =
   | ModItemLet(pat, exp)
   | ModItemType(tpat, typ)
```

</details>

<details open>
<summary><code>src/menhirParser/Conversion.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" baseBlob="11f85dd58141cc0e31dba81a54b64b6685eaa42c" -->

```diff
@@ -254,9 +254,13 @@ module rec Exp: {
       }
     | Let(p, e1, e2) =>
       let_(Pat.of_menhir_ast(p), of_menhir_ast(e1), of_menhir_ast(e2))
-    | Theorem(p, e1, e2) =>
-      theorem(Pat.of_menhir_ast(p), of_menhir_ast(e1), of_menhir_ast(e2))
-    | ProofObject(t) => proof_object(Exp.of_menhir_ast(t))
+    | Theorem(p, e1, pf, e2) =>
+      theorem(
+        Pat.of_menhir_ast(p),
+        of_menhir_ast(e1),
+        Proof.of_menhir_ast(pf),
+        of_menhir_ast(e2),
+      )
     | ForallExp(p, e) => forall(Pat.of_menhir_ast(p), of_menhir_ast(e))
     | FixF(p, e) => fix_f(Pat.of_menhir_ast(p), of_menhir_ast(e), None)
     | TypFun(t, e) =>
```

</details>

<details open>
<summary><code>src/menhirParser/Conversion.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" baseBlob="11f85dd58141cc0e31dba81a54b64b6685eaa42c" -->

```diff
@@ -373,9 +377,8 @@ module rec Exp: {
     | Tuple(l) => TupleExp(List.map(~f=of_core, l))
     | TupleExtension(e1, e2) => TupleExp([of_core(e1), of_core(e2)])
     | Let(p, e1, e2) => Let(Pat.of_core(p), of_core(e1), of_core(e2))
-    | Theorem(p, e1, e2) =>
-      Theorem(Pat.of_core(p), of_core(e1), of_core(e2))
-    | ProofObject(t) => ProofObject(Exp.of_core(t))
+    | Theorem(p, e1, pf, e2) =>
+      Theorem(Pat.of_core(p), of_core(e1), Proof.of_core(pf), of_core(e2))
     | Forall(p, e) => ForallExp(Pat.of_core(p), Exp.of_core(e))
     | FixF(p, e, _) => FixF(Pat.of_core(p), of_core(e))
     | TypFun(tp, e, _) => TypFun(TPat.of_core(tp), of_core(e))
```

</details>

<details open>
<summary><code>src/menhirParser/Conversion.re</code> · Conversion between menhir's proof AST and the core proof term.</summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" summary="Conversion between menhir's proof AST and the core proof term." baseBlob="11f85dd58141cc0e31dba81a54b64b6685eaa42c" -->

```diff
@@ -610,6 +611,31 @@ and TPat: {
     };
   };
 }
+and Proof: {
+  let of_menhir_ast: AST.proof => IndicatedG.proof;
+  let of_core: IndicatedG.proof => AST.proof;
+} = {
+  open IndicatedG.Proof;
+  let rec of_menhir_ast = (pf: AST.proof): IndicatedG.proof => {
+    switch (pf) {
+    | EmptyHoleProof => empty_hole()
+    | ProofSeq(p1, p2) => seq(of_menhir_ast(p1), of_menhir_ast(p2))
+    | ParenProof(p) => parens(of_menhir_ast(p))
+    };
+  };
+
+  let rec of_core = (pf: IndicatedG.proof): AST.proof => {
+    switch (pf.term) {
+    | EmptyHole => EmptyHoleProof
+    /* No menhir syntax for a broken proof term; the empty hole is the
+       closest well-formed stand-in. */
+    | Invalid(_)
+    | MultiHole(_) => EmptyHoleProof
+    | Seq(p1, p2) => ProofSeq(of_core(p1), of_core(p2))
+    | Parens(p) => ParenProof(of_core(p))
+    };
+  };
+}
 and Pat: {
   let of_menhir_ast: AST.pat => IndicatedG.pat;
   let of_core: IndicatedG.pat => AST.pat;
```

</details>

<details>
<summary><code>test/Test_Menhir.re</code> · A helper comparing menhir ASTs directly.</summary>

<!-- changetour:hunk file="test/Test_Menhir.re" summary="A helper comparing menhir ASTs directly." baseBlob="045d57314aef7910dac88b2b2d7f8137610aec70" -->

```diff
@@ -111,6 +111,30 @@ let menhir_roundtrip_test = (name: string, source: string) =>
     },
   );
 
+/* Compares menhir ASTs directly. Used to check `Conversion.Exp.of_core`,
+   the core -> menhir-AST direction, which `menhir_matches` never
+   exercises. */
+let ast_check =
+  (testable(Fmt.using(AST.show_exp, Fmt.string)))(AST.equal_exp)
+  |> Alcotest.check;
+
+/* Round-trip through the other direction: take the segment parser's core
+   term for `src`, render it back to a menhir AST with `of_core`, and
+   require it to equal what menhir parses from the same text. */
+let of_core_renders_test = (name: string, src: string) =>
+  test_case(
+    name,
+    `Quick,
+    () => {
+      let core = make_term_parse(src);
+      ast_check(
+        "of_core(MakeTerm parse) matches menhir parse",
+        Interface.parse_program(src),
+        Conversion.Exp.of_core(Grammar.map_exp_annotation(_ => false, core)),
+      );
+    },
+  );
+
 let menhir_maketerm_equivalent_test =
     (~speed_level=`Quick, name: string, actual: string) =>
   test_case(name, speed_level, () => {
```

</details>

<details open>
<summary><code>test/Test_Menhir.re</code> · The soft proof keywords, which must still parse as names.</summary>

<!-- changetour:hunk file="test/Test_Menhir.re" summary="The soft proof keywords, which must still parse as names." baseBlob="045d57314aef7910dac88b2b2d7f8137610aec70" -->

```diff
@@ -282,6 +306,25 @@ let qcheck_menhir_serialized_equivalent_test =
     },
   );
 
+/* Proof keywords that are ordinary names outside proof syntax. */
+let soft_proof_keywords = [
+  "proof",
+  "assume",
+  "generalize",
+  "have",
+  "revert",
+  "cases",
+  "induction",
+  "alias",
+  "rewrite",
+  "rewriteleft",
+  "algebra",
+  "with",
+  "from",
+  "at",
+  "do",
+];
+
 let tests =
   Fresh.(
     "MenhirParser",
```

</details>

<details open>
<summary><code>test/Test_Menhir.re</code></summary>

<!-- changetour:hunk file="test/Test_Menhir.re" baseBlob="045d57314aef7910dac88b2b2d7f8137610aec70" -->

```diff
@@ -524,6 +567,11 @@ let tests =
         bin_op(Int(Divide), bin_op(Int(Times), int(1), int(2)), int(3)),
         "1 * 2 / 3",
       ),
+      menhir_only_test(
+        "Less than a negative, unspaced",
+        bin_op(Int(LessThan), var("x"), un_op(Int(Minus), int(1))),
+        "x<-1",
+      ),
       full_parser_test(
         "plus and minus precendence",
         bin_op(Int(Plus), bin_op(Int(Minus), int(1), int(2)), int(3)),
```

</details>

<details>
<summary><code>test/Test_Menhir.re</code> · Parser tests for `==>`, `forall`, `theorem … proof … in` and soft keywords.</summary>

<!-- changetour:hunk file="test/Test_Menhir.re" summary="Parser tests for `==>`, `forall`, `theorem … proof … in` and soft keywords." baseBlob="045d57314aef7910dac88b2b2d7f8137610aec70" -->

```diff
@@ -1081,7 +1129,252 @@ let ex5 = list_of_mylist(x) in
         Fresh.Exp.(dot(var("m"), label("X"))),
         {|m.X|},
       ),
+      /* ===================================================================
+         Prover syntax
+         =================================================================== */
+      /* --- `==>` : right-associative, one level looser than `||` ------- */
+      full_parser_test(
+        "Implies",
+        bin_op(Bool(Implies), var("a"), var("b")),
+        "a ==> b",
+      ),
+      full_parser_test(
+        "Implies is right associative",
+        bin_op(
+          Bool(Implies),
+          var("a"),
+          bin_op(Bool(Implies), var("b"), var("c")),
+        ),
+        "a ==> b ==> c",
+      ),
+      full_parser_test(
+        "Implies binds looser than equality",
+        bin_op(
+          Bool(Implies),
+          bin_op(Poly(Equals), var("a"), var("b")),
+          bin_op(Poly(Equals), var("c"), var("d")),
+        ),
+        "a == b ==> c == d",
+      ),
+      full_parser_test(
+        "Implies binds looser than disjunction",
+        bin_op(
+          Bool(Implies),
+          bin_op(Bool(Or), var("a"), var("b")),
+          bin_op(Bool(Or), var("c"), var("d")),
+        ),
+        "a || b ==> c || d",
+      ),
+      full_parser_test(
+        "Conjunction binds tighter than implies",
+        bin_op(
+          Bool(Implies),
+          bin_op(Bool(And), var("a"), var("b")),
+          var("c"),
+        ),
+        "a && b ==> c",
+      ),
+      /* --- `forall` ---------------------------------------------------- */
+      full_parser_test(
+        "Forall",
+        forall(Pat.var("x"), bin_op(Poly(Equals), var("x"), var("x"))),
+        "forall x -> x == x",
+      ),
+      full_parser_test(
+        "Forall with ascribed binder",
+        forall(
+          Pat.asc(Pat.var("n"), Typ.int()),
+          bin_op(Poly(Equals), var("n"), int(0)),
+        ),
+        "forall n : Int -> n == 0",
+      ),
+      /* The body extends across `==>`: fun_ (37) is looser than impl (34). */
+      full_parser_test(
+        "Forall body swallows implications",
+        forall(
+          Pat.asc(Pat.var("n"), Typ.int()),
+          bin_op(
+            Bool(Implies),
+            bin_op(Poly(Equals), var("n"), int(0)),
+            bin_op(Poly(Equals), var("n"), int(1)),
+          ),
+        ),
+        "forall n : Int -> n == 0 ==> n == 1",
+      ),
+      /* --- proof prefix forms ------------------------------------------ */
+      menhir_maketerm_equivalent_test(
+        "Theorem with an empty-hole proof",
+        "theorem t = forall x -> x == x proof ? in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Proof assume",
+        "theorem t = forall n : Int -> n == 0 ==> n == 0 proof assume h = n == 0 => ? in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Proof revert",
+        "theorem t = forall n : Int -> n == 0 ==> 1 == 1 proof assume h = n == 0 => revert n == 0 => ? in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Proof generalize",
+        "theorem t = forall n : Int -> n == n proof forall n => generalize n => ? in t",
+      ),
+      /* `assume h = e => a; b` puts the whole sequence in the body: the prefix
+         forms sit at fun_ (37), looser than the proof `;` at semi (35). */
+      menhir_maketerm_equivalent_test(
+        "Proof prefix binds looser than proof sequencing",
+        "theorem t = forall x -> x == x proof assume h = x == x => ?; ? in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Proof rewrite step",
+        "theorem t = forall x -> x == x proof from x == x do rewrite refl end end in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Proof rewriteleft step",
+        "theorem t = forall x -> x == x proof from x == x do rewriteleft refl end end in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Proof rewriteleft step with an instantiation",
+        "theorem t = forall x -> x == x proof from x == x do rewriteleft refl with x = 1 end end in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Proof eval step",
+        "theorem t = 1 + 1 == 2 proof from 1 + 1 do step end in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Proof algebra step",
+        "theorem t = 1 + 1 == 2 proof from 1 + 1 do algebra 2 end end in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Proof step at the root",
+        "theorem t = 2 == 2 proof step in t",
+      ),
+      /* `step` is a proof step only where a step goes. */
+      menhir_maketerm_equivalent_test(
+        "A function named step, focused on and stepped",
+        "let step = fun x -> x in theorem t = step(1) == 1 proof from step(1) do step end; step in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Proof focus at an occurrence, with two steps",
+        "theorem t = (1 + 1) * (1 + 1) == 4 proof from 1 + 1 at 2 do step; algebra 2 end end in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Proof induction",
+        "theorem t = forall n : Int -> n == n proof induction n | 0 => ? | m => ? end in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Parenthesized proof",
+        "theorem t = 1 == 1 proof (step) in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Parenthesized chain as the left of a `;`",
+        "theorem t = 1 == 1 proof (step; assume h = 1 == 1 => ?); step in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Focus selector with a metavariable",
+        "let rev = fun xs -> xs in theorem t = rev([]) == [] proof from $e([]) do step end; rewrite refl end in t",
+      ),
+      /* --- full prover programs (from test/evaluator) ------------------ */
+      /* Test_Revert.ex_falso_src */
+      menhir_maketerm_equivalent_test(
+        "Full program: ex falso via assume/revert",
+        "theorem t = forall n: Int -> n == 0 ==> n == 1 ==> false proof assume h0 = n == 0 => assume h = n == 1 => revert n == 1 => from n do rewrite h0 end end; from 0 == 1 do step end; from false ==> false do step end in t",
+      ),
+      /* Test_Revert.adt_ih_src: ADT induction with a reverted IH. */
+      menhir_maketerm_equivalent_test(
+        "Full program: ADT induction with a reverted IH",
+        "type Nt = +Z+S(Nt) in let pos = fun e -> case e | Z => true | S(b) => true end in theorem t = forall e: Nt -> pos(e) proof induction e | Z => from pos(Z) do step end | S(b) => revert pos(b) => from pos(b) do rewrite ih_b end end; from true ==> pos(S(b)) do step end; from pos(S(b)) do step end end in t",
+      ),
+      /* --- hypothesis naming -------------------------------------------
+         The menhir grammar's naming productions must agree with the
+         tile-level forms, so these compare the two parsers directly. */
+      menhir_maketerm_equivalent_test(
+        "assume <name> = ...",
+        "theorem t = forall n: Int -> n == 1 ==> n == n proof assume h = n == 1 => from n do rewrite h end end; ? in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "cases",
+        "theorem t = forall n: Int -> n == n proof cases n > 0 | true => from n > 0 do rewrite case_eq end end | false => ? end in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "alias <name> = <fact>",
+        "theorem t = forall n: Int -> n == 1 ==> n == n proof assume hn = n == 1 => alias h = hn => from n do rewrite h end end; ? in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "alias with a spelled-out proposition",
+        "theorem t = forall n: Int -> n == 1 ==> n == n proof assume hn = n == 1 => alias h = n == 1 => from n do rewrite h end end; ? in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "have <name> = ...",
+        "theorem t = 1 == 1 proof have h = 1 == 1 proof ? => rewrite h end in t",
+      ),
+      menhir_maketerm_equivalent_test(
+        "Citing a have by its default name",
+        "theorem t = 1 == 1 proof have 1 == 1 proof ? => rewrite have end in t",
+      ),
+      /* Plain `cases` keeps parsing identically with an `assume` in a
+         case body. */
+      menhir_maketerm_equivalent_test(
+        "plain cases with an assume in a case body",
+        "theorem t = forall n: Int -> n == n proof cases n > 0 | true => assume h = n == 1 => ? | false => ? end in t",
+      ),
+      /* --- core -> menhir AST (Conversion.of_core) ---------------------- */
+      of_core_renders_test("of_core: implies", "a ==> b ==> c"),
+      of_core_renders_test(
+        "of_core: theorem with assume/revert",
+        "theorem t = forall n : Int -> n == 0 ==> 1 == 1 proof assume h = n == 0 => revert n == 0 => ? in t",
+      ),
+      of_core_renders_test(
+        "of_core: proof steps",
+        "theorem t = 1 + 1 == 2 proof from 1 + 1 do step end; from 1 + 1 do algebra 2 end end; from 2 == 2 do rewrite refl end end in t",
+      ),
+      of_core_renders_test(
+        "of_core: rewrite steps in both directions",
+        "theorem t = 1 == 1 proof from 1 do rewrite h end end; from 1 do rewriteleft h with x = 1 end end; rewriteleft refl end in t",
+      ),
+      of_core_renders_test(
+        "of_core: parenthesized proof",
+        "theorem t = 1 == 1 proof (step; assume h = 1 == 1 => ?); step in t",
+      ),
+      of_core_renders_test(
+        "of_core: named assume and have",
+        "theorem t = forall n : Int -> n == 1 ==> n == n proof assume h = n == 1 => have k = n == 1 proof ? => ? in t",
+      ),
+      of_core_renders_test(
+        "of_core: proof induction and generalize",
+        "theorem t = forall n : Int -> n == n proof forall n => generalize n => induction n | 0 => ? | m => ? end in t",
+      ),
       QCheck_alcotest.to_alcotest(qcheck_menhir_maketerm_equivalent_test),
       QCheck_alcotest.to_alcotest(qcheck_menhir_serialized_equivalent_test),
+      ...List.concat_map(
+           ~f=
+             w =>
+               [
+                 menhir_only_test(
+                   "Proof keyword as a variable: " ++ w,
+                   let_(
+                     Pat.var(w),
+                     int(1),
+                     ap(
+                       Forward,
+                       fn(Pat.var(w), var(w), None, None),
+                       var(w),
+                     ),
+                   ),
+                   sprintf("let %s = 1 in (fun %s -> %s)(%s)", w, w, w, w),
+                 ),
+                 menhir_maketerm_equivalent_test(
+                   "Proof keyword as a name, label and tuple binder: " ++ w,
+                   sprintf(
+                     "let %s = 1 in (fun (%s, x) -> (%s = %s, x))(%s, 2)",
+                     w,
+                     w,
+                     w,
+                     w,
+                     w,
+                   ),
+                 ),
+               ],
+           soft_proof_keywords,
+         ),
     ],
   );
```

</details>

<details open>
<summary><code>test/Test_FastParse.re</code></summary>

<!-- changetour:hunk file="test/Test_FastParse.re" baseBlob="bb7f2932b54bd980e782888dcc775cb5294d24bb" -->

```diff
@@ -99,6 +99,15 @@ let rejected = (name, txt) =>
     )
   });
 
+/* The stepper writes `$e` metavariables into focus selectors. */
+let metavariable_selector = {|let rev = fun xs -> case xs | [] => [] | x :: t => rev(t) @ [x] end in
+
+theorem rev_nil = rev([]) == [] proof
+  from $e([]) do step end;
+  rewrite refl end
+in
+rev_nil|};
+
 let tests = (
   "FastParse",
   [
```

</details>

<details open>
<summary><code>test/Test_FastParse.re</code></summary>

<!-- changetour:hunk file="test/Test_FastParse.re" baseBlob="bb7f2932b54bd980e782888dcc775cb5294d24bb" -->

```diff
@@ -189,6 +198,8 @@ let tests = (
     ),
     semantic("module with members", "let m = { let a = 1; let b = 2 } in m"),
     semantic("case with ctor pats", "case a | Down(x, y) => x | Up => 0 end"),
+    verbatim("focus selector with a metavariable", metavariable_selector),
+    semantic("focus selector with a metavariable", metavariable_selector),
     rejected("unbalanced brace", "let m = { let a = 1 in m"),
     test_case("projector trigger materializes", `Quick, () => {
       switch (
```

</details>

Proofs are coloured as their own sort.

<details open>
<summary><code>src/web/www/style/editor.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/editor.css" baseBlob="b5750179352646875ec74f69cd47dcdf230b7b2d" -->

```diff
@@ -116,6 +116,9 @@
 .code .token.MPat {
   color: var(--token-mpat);
 }
+.code .token.Proof {
+  color: var(--token-proof);
+}
 
 .code .token.poly,
 .code .token.keyword {
```

</details>

<details open>
<summary><code>src/web/www/style/editor.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/editor.css" baseBlob="b5750179352646875ec74f69cd47dcdf230b7b2d" -->

```diff
@@ -265,6 +268,11 @@ svg.shard.indicated.Sig {
 svg.shard.indicated.MPat {
   filter: drop-shadow(var(--off-x) var(--off-y) var(--blur) var(--token-mpat));
 }
+svg.shard.indicated.Proof {
+  filter: drop-shadow(
+    var(--off-x) var(--off-y) var(--blur) var(--shard-lines-proof)
+  );
+}
 
 svg.shard.indicated.Any > path {
   fill: var(--shard-any);
```

</details>

<details open>
<summary><code>src/web/www/style/editor.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/editor.css" baseBlob="b5750179352646875ec74f69cd47dcdf230b7b2d" -->

```diff
@@ -296,6 +304,9 @@ svg.shard.indicated.Sig > path {
 svg.shard.indicated.MPat > path {
   fill: var(--shard-mpat);
 }
+svg.shard.indicated.Proof > path {
+  fill: var(--shard-proof);
+}
 
 svg.shard.indicated.caret.Exp > path {
   fill: var(--shard-caret-exp);
```

</details>

<details open>
<summary><code>src/web/www/style/editor.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/editor.css" baseBlob="b5750179352646875ec74f69cd47dcdf230b7b2d" -->

```diff
@@ -318,6 +329,9 @@ svg.shard.indicated.caret.Sig > path {
 svg.shard.indicated.caret.MPat > path {
   fill: var(--shard-caret-mpat);
 }
+svg.shard.indicated.caret.Proof > path {
+  fill: var(--shard-caret-proof);
+}
 
 svg.shard.selected {
   z-index: var(--select-z);
```

</details>

<details open>
<summary><code>src/web/www/style/editor.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/editor.css" baseBlob="b5750179352646875ec74f69cd47dcdf230b7b2d" -->

```diff
@@ -554,6 +568,9 @@ svg:has(.child-line) {
 .child-line.MPat {
   stroke: var(--token-mpat);
 }
+.child-line.Proof {
+  stroke: var(--shard-lines-proof);
+}
 
 /* Invisible backdrop to capture clicks outside context menu */
 .context-menu-backdrop {
```

</details>

<details open>
<summary><code>src/web/www/style/variables.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/variables.css" baseBlob="de4fb6c30eb31eed268125a0f3a91733da5097b4" -->

```diff
@@ -71,4 +71,10 @@
   --RT0: oklch(90% 0.06 350); /* row fill */
   --RT1: oklch(60% 0.25 350); /* stroke */
   --RT2: oklch(40% 0.25 350); /* active stroke */
+
+  /* Proof sort */
+  --token-proof: oklch(55% 0.17 150);
+  --shard-caret-proof: oklch(from var(--token-proof) 95% calc(c/4) h);
+  --shard-proof: var(--shard-caret-proof);
+  --shard-lines-proof: oklch(from var(--token-proof) 80% calc(c/2) h);
 }
```

</details>

## Printing theorems and proofs

The printer turns proofs back into text. `proof_to_pretty` prints the skeleton forms. The layout code is generalized ahead of the step forms. `is_prefix_arrow_form` now also covers proof forms that end in `=>` and wrap the rest of the proof. A slot of steps lays out as a block between its keywords. A `;` after a `fun`, `let` or rule is printed as that form's body.

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code> · A theorem prints with its `proof` slot.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" summary="A theorem prints with its `proof` slot." baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -596,32 +616,41 @@ let rec parenthesize =
       parenthesize(e2) |> paren_assoc_at(Precedence.let_),
     )
     |> rewrap
-  | Theorem(p, thm, e) =>
+  | Theorem(p, thm, pf, e) =>
     Theorem(
       parenthesize_pat(p) |> paren_pat_at(Precedence.min),
       parenthesize(thm) |> paren_at(Precedence.min),
+      /* Steps that are built, not parsed, have expressions with no
+         Parens nodes, and need defensive ones too. */
+      parenthesize_proof(
+        ~parenthesization,
+        ~show_ascriptions,
+        ~show_filters,
+        pf,
+      ),
       parenthesize(e) |> paren_assoc_at(Precedence.let_),
     )
     |> rewrap
-  | ProofObject(t) =>
-    ProofObject(parenthesize(t) |> paren_at(Precedence.min)) |> rewrap
   | FixF(p, e, c) =>
     FixF(
       parenthesize_pat(p) |> paren_pat_at(Precedence.min),
       parenthesize(e) |> paren_assoc_at(Precedence.fun_),
       c // TODO: Parenthesize through closure
     )
     |> rewrap
+  /* A type alone in a delimited slot is bare, whatever its precedence:
+     nothing there can capture it, and `type t = (+A + B) in` doesn't
+     define its constructors. */
   | TyAlias(tp, t, e) =>
     TyAlias(
       tp,
-      parenthesize_typ(t) |> paren_typ_at(Precedence.min),
+      parenthesize_typ(t),
       parenthesize(e) |> paren_assoc_at(Precedence.let_),
     )
     |> rewrap
   | Use(t, e) =>
     Use(
-      parenthesize_typ(t) |> paren_typ_at(Precedence.min),
+      parenthesize_typ(t),
       parenthesize(e) |> paren_assoc_at(Precedence.let_),
     )
     |> rewrap
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code> · A theorem's printed form gains its proof child, and `proof_object` goes.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" summary="A theorem's printed form gains its proof child, and `proof_object` goes." baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -2270,18 +2313,15 @@ let rec exp_to_pretty = (~settings: Settings.t, exp: Exp.t): pretty => {
     and+ e2 = go(e2);
     let e2 = settings.inline ? e2 : [Secondary(mk_newline(Id.mk()))] @ e2;
     wrap(exp, [mk_form(Let, id, [p, e1])] @ e2);
-  | Theorem(p, thm, e) =>
+  | Theorem(p, thm, pf, e) =>
     // TODO: Add optional newlines
     let id = exp |> Exp.rep_id;
     let+ p = pat_to_pretty(~settings: Settings.t, p)
     and+ thm = go(thm)
+    and+ pf = proof_to_pretty(~settings: Settings.t, pf)
     and+ e = go(e);
     let e = settings.inline ? e : [Secondary(mk_newline(Id.mk()))] @ e;
-    wrap(exp, [mk_form(Theorem, id, [p, thm])] @ e);
-  | ProofObject(t) =>
-    let id = exp |> Exp.rep_id;
-    let+ t = exp_to_pretty(~settings: Settings.t, t);
-    wrap(exp, [mk_form(ProofObject, id, [t])]);
+    wrap(exp, [mk_form(Theorem, id, [p, thm, pf])] @ e);
   | FixF(p, e, _) =>
     // TODO: Add optional newlines
     let id = exp |> Exp.rep_id;
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code> · `parenthesize_proof` walks the skeleton forms.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" summary="`parenthesize_proof` walks the skeleton forms." baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -1077,6 +1091,26 @@ and parenthesize_rul =
   };
 }
 
+and parenthesize_proof =
+    (
+      ~parenthesization: Settings.parenthesization,
+      ~show_ascriptions: bool,
+      ~show_filters: bool,
+      proof: Proof.t,
+    )
+    : Proof.t => {
+  let go =
+    parenthesize_proof(~parenthesization, ~show_ascriptions, ~show_filters);
+  let (term, rewrap: Proof.term => Proof.t) = IdTagged.unwrap(proof);
+  switch (term) {
+  | EmptyHole
+  | Invalid(_)
+  | MultiHole(_) => proof
+  | Parens(p) => Parens(go(p)) |> rewrap
+  | Seq(p1, p2) => Seq(go(p1), go(p2)) |> rewrap
+  };
+}
+
 and parenthesize_any =
     (
       ~parenthesization: Settings.parenthesization,
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -1135,6 +1169,15 @@ and parenthesize_any =
         r,
       ),
     )
+  | Proof(p) =>
+    Proof(
+      parenthesize_proof(
+        ~parenthesization,
+        ~show_ascriptions,
+        ~show_filters,
+        p,
+      ),
+    )
   /* Parenthesization for Drv, Mod, Sig, MPat, and Any is not yet defined.
      Pretty-printing produces the term as-is; this is sound (never adds
      invalid parens) but may omit disambiguating parens in nested contexts. */
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code> · `proof_to_pretty` prints the skeleton forms.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" summary="`proof_to_pretty` prints the skeleton forms." baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -3350,6 +3386,39 @@ and sig_to_pretty = (~settings: Settings.t, item: Sig.t): pretty => {
 and mpat_to_pretty = (~settings: Settings.t, mp: MPat.t): pretty => {
   p_just(mpat_to_seg(~settings, mp));
 }
+and proof_to_pretty = (~settings: Settings.t, p: Proof.t): pretty => {
+  let go = proof_to_pretty(~settings);
+  let wrap = wrap_with_secondary(~secondary=settings.secondary);
+  let (@) = concat_segment(~secondary=settings.secondary);
+  let mk_form = (~sort=Sort.Proof, fam, id, children) =>
+    mk_form(~secondary=settings.secondary, ~sort, fam, id, children);
+  let id = p |> Proof.rep_id;
+  switch (p.term) {
+  | EmptyHole =>
+    switch (hole_lexeme(p.annotation)) {
+    | Some(tok) => wrap(p, text_to_pretty(id, Sort.Proof, tok))
+    | None =>
+      wrap(
+        p,
+        [
+          Grout({
+            id,
+            shape: Convex,
+          }),
+        ],
+      )
+    }
+  | Invalid(s) => wrap(p, invalid_to_pretty(id, Sort.Proof, s))
+  | MultiHole(_) => wrap(p, text_to_pretty(id, Sort.Proof, "?"))
+  | Parens(inner) =>
+    let+ inner = go(inner);
+    wrap(p, [mk_form(Parens, id, [inner])]);
+  | Seq(p1, p2) =>
+    let+ s1 = go(p1)
+    and+ s2 = go(p2);
+    wrap(p, s1 @ [mk_form(CellJoin, id, [])] @ s2);
+  };
+}
 and any_to_pretty = (~settings: Settings.t, any: Any.t): pretty => {
   switch (any) {
   | Exp(e) => exp_to_pretty(~settings: Settings.t, e)
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -3361,6 +3430,7 @@ and any_to_pretty = (~settings: Settings.t, any: Any.t): pretty => {
   | Sig(s) => sig_to_pretty(~settings, s)
   | MPat(mp) => mpat_to_pretty(~settings, mp)
   | Rul(r) => rul_to_pretty(~settings, r)
+  | Proof(p) => proof_to_pretty(~settings, p)
   | Any(_) =>
     let id = any |> Any.rep_id;
     p_just([
```

</details>

<details open>
<summary><code>src/haz3lcore/tiles/Tile.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/tiles/Tile.re" baseBlob="bb86c351b4fd14f8e623302d2bab739e50eb30e8" -->

```diff
@@ -76,14 +76,7 @@ let ends_with_end = (t: t): bool =>
 /* definition forms: let/type/theorem/module */
 let is_definition_form = (t: t): bool =>
   switch (label(t)) {
-  | [_, "=", "in"] => true
-  | _ => false
-  };
-
-/* binder prefix forms: fun/fix/typfun/poly/forall/rec */
-let is_prefix_arrow_form = (t: t): bool =>
-  switch (label(t)) {
-  | [_, "->"] => true
+  | [_, "=", ..._] => ends_with_in(t)
   | _ => false
   };
 
```

</details>

<details open>
<summary><code>src/haz3lcore/tiles/Tile.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/tiles/Tile.re" baseBlob="bb86c351b4fd14f8e623302d2bab739e50eb30e8" -->

```diff
@@ -133,6 +126,15 @@ let has_concave_left_nib = (t: t): bool =>
   | _ => false
   };
 
+/* binder prefix forms: fun/fix/typfun/poly/forall/rec, and the forms that
+ * wrap the rest of a proof (forall/assume/have/...). A rule also ends in
+ * `=>`, but has a left operand. */
+let is_prefix_arrow_form = (t: t): bool =>
+  switch (label(t) |> List.rev) {
+  | ["->" | "=>", _, ..._] => !has_concave_left_nib(t)
+  | _ => false
+  };
+
 let to_piece = t => Tile(t);
 
 let sorted_children = (t: t) => {
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" baseBlob="d76990f4ae7e0cf024b595803a3c0ecacb30b98b" -->

```diff
@@ -421,6 +421,20 @@ let is_compound_prefix = (p: Piece.t): bool =>
   | _ => false
   };
 
+/* Is the infix operator `op` inside the body of `p`? True when `p` is a
+   rule or a prefix form that takes a body (fun, if, let, the proof forms
+   that wrap the rest of a proof) and binds looser than `op`. */
+let takes_into_body = (op: Piece.t, p: Piece.t): bool =>
+  switch (p, infix_precedence(op)) {
+  | (Tile(t), Some(op_prec))
+      when Tile.is_multidelimiter(t) && Tile.is_complete(t) =>
+    switch (Tile.shapes(t)) {
+    | (_, Concave(prec)) => prec > op_prec
+    | (_, Convex) => false
+    }
+  | _ => false
+  };
+
 /* A "trailing hole" is either an implicit empty hole (Convex Grout) or
    an explicit hole (Tile with label `?`). When one of these appears as
    the sole body of a block-like form (e.g., `let x = 1 in ?`), we emit
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" baseBlob="d76990f4ae7e0cf024b595803a3c0ecacb30b98b" -->

```diff
@@ -434,7 +448,7 @@ let is_trailing_hole = (p: Piece.t): bool =>
 
 /* A "block form" is a compound expression whose layout naturally spans
    multiple lines: compound prefixes (let/fun/if/...) and compound operand
-   forms ending in "end" (case/end, test/end, proof_of/end, ...). We use
+   forms ending in "end" (case/end, test/end, ...). We use
    this to decide when to force a HardBreak before an expression so that
    block-like expressions always land on their own line. */
 let is_block_form = (p: Piece.t): bool =>
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" baseBlob="d76990f4ae7e0cf024b595803a3c0ecacb30b98b" -->

```diff
@@ -648,8 +662,8 @@ and build_tile_doc = (s: settings, t: Tile.t, rest: list(Piece.t)): doc => {
     | _ => None
     };
 
-  /* Attach semi and rest after a tile doc. Used by case/end, test/end,
-     hint/test/end, and other operand forms ending in "end". */
+  /* Attach semi and rest after a tile doc. Used by the operand forms:
+     delimiter pairs and the forms ending in "end". */
   let tile_with_rest = (tile_doc: doc): doc =>
     switch (rest) {
     | [semi, ...rest2] when Piece.is_semi(semi) =>
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code> · Blocks of steps and rule slots get their own layouts.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" summary="Blocks of steps and rule slots get their own layouts." baseBlob="d76990f4ae7e0cf024b595803a3c0ecacb30b98b" -->

```diff
@@ -666,11 +680,83 @@ and build_tile_doc = (s: settings, t: Tile.t, rest: list(Piece.t)): doc => {
     | _ => cats([tile_doc, Break, Group(segment_to_doc(s, rest))])
     };
 
+  /* A slot of steps is a block, bracketed by the keywords around it as
+     delimiters bracket their contents: the steps go on lines of their own
+     and `closer` starts the line after them, unless the group fits on one
+     line.
+       from e do
+         a;
+         b
+       end */
+  let block_doc = (steps: Segment.t, closer: int): doc =>
+    cats([
+      Nest(indent_unit, cats([Break, child_doc(s, steps)])),
+      Break,
+      shard(closer),
+    ]);
+
+  /* A slot of rules, `<scrutinee> | p => body | ...`: the scrutinee stays
+     on its keyword's line and every rule starts a line. */
+  let rules_doc = (rules: Segment.t): doc =>
+    switch (split_at_next_rule(strip_whitespace(rules))) {
+    | (_, []) => child_doc(s, rules)
+    | (scrut, rules) =>
+      cats([
+        Group(segment_to_doc(s, scrut)),
+        HardBreak,
+        segment_to_doc(s, rules),
+      ])
+    };
+
+  /* The tile's keywords and children. A child follows its keyword on the
+     same line. When the tile doesn't fit on one line, each later keyword
+     starts a line; `closer` goes before the last one, so a Space makes it
+     trail instead (`fun x ->`).
+
+     A slot of steps or rules is the tile's body. What precedes it is
+     grouped apart, so that the header stays on one line when the body
+     breaks, and the keyword closing a body always starts a line. */
+  let keywords = (~closer: doc): doc => {
+    let rec go = (acc: doc, idx: int, slots: list((Sort.t, Segment.t))): doc =>
+      switch (slots) {
+      | [] => acc
+      | [(sort, child), ...slots] =>
+        let acc =
+          switch (sort) {
+          | Proof => cats([Group(acc), block_doc(child, idx)])
+          | Rul =>
+            cats([Group(acc), Space, rules_doc(child), Break, shard(idx)])
+          | Drv(_)
+          | Any
+          | Pat
+          | Typ
+          | TPat
+          | Exp
+          | Mod
+          | Sig
+          | MPat =>
+            cats([
+              acc,
+              Space,
+              Nest(indent_unit, child_doc(s, child)),
+              slots == [] ? closer : Break,
+              shard(idx),
+            ])
+          };
+        go(acc, idx + 1, slots);
+      };
+    go(shard(0), 1, Tile.sorted_children(t));
+  };
+
+  /* The Group keeps the tile flat when it fits (`rewrite refl end`) even
+     when the surrounding context breaks, e.g. a proof step before a `;`. */
+  let keywords_doc = (): doc => Group(keywords(~closer=Break));
+
   switch (t.form) {
-  /* Definition forms: let/=/in, type/=/in, theorem/=/in, module/=/in */
+  /* Definition forms: let/=/in, type/=/in, module/=/in, theorem/=/proof/in */
   | _ when Tile.is_definition_form(t) =>
     switch (triples) {
-    | [(_, pat_child, _), (_, binding_child, _)] =>
+    | [(_, pat_child, _), (_, binding_child, _), ...steps] =>
       let prefix =
         cats([
           shard(0),
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" baseBlob="d76990f4ae7e0cf024b595803a3c0ecacb30b98b" -->

```diff
@@ -682,7 +768,10 @@ and build_tile_doc = (s: settings, t: Tile.t, rest: list(Piece.t)): doc => {
       /* Hanging style: let x = (\n...\n) in
          Otherwise:      let x =\n  (...) in */
       let binding_content = strip_whitespace(binding_child);
-      let in_suffix = cats([Space, shard(last_shard_idx)]);
+      /* The keyword after the binding trails it when it closes the form
+         (` in`). A theorem's `proof` opens the block of its steps instead,
+         and starts a line when the statement breaks. */
+      let in_suffix = cats([steps == [] ? Space : Break, shard(2)]);
       /* Hanging lambda: keep `= fun ... ->` on the binding line when
          prefix + fun header fit the width budget (static decision —
          the greedy fits lookahead cannot express this preference
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" baseBlob="d76990f4ae7e0cf024b595803a3c0ecacb30b98b" -->

```diff
@@ -746,7 +835,13 @@ and build_tile_doc = (s: settings, t: Tile.t, rest: list(Piece.t)): doc => {
           }
         };
       let let_in_doc = Group(cats([prefix, binding_doc]));
-      Group(cats([let_in_doc, body_doc(true)]));
+      let definition =
+        switch (steps) {
+        | [] => let_in_doc
+        | [(_, steps, _), ..._] =>
+          Group(cats([let_in_doc, block_doc(steps, last_shard_idx)]))
+        };
+      Group(cats([definition, body_doc(true)]));
     | _ => fallback()
     }
 
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code> · Prefix arrow forms share one header layout, which proof forms reuse.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" summary="Prefix arrow forms share one header layout, which proof forms reuse." baseBlob="d76990f4ae7e0cf024b595803a3c0ecacb30b98b" -->

```diff
@@ -793,45 +888,41 @@ and build_tile_doc = (s: settings, t: Tile.t, rest: list(Piece.t)): doc => {
     | _ => fallback()
     }
 
-  /* Prefix arrow forms: fun/->, fix/->, typfun/->, poly/->, forall/->, rec/-> */
+  /* Prefix arrow forms: fun/->, fix/->, typfun/->, poly/->, forall/->,
+     rec/->, and the forms that wrap the rest of a proof: forall/=>,
+     assume/as/=>, have/proof/=> */
   | _ when Tile.is_prefix_arrow_form(t) =>
-    switch (triples) {
-    | [(_, param_child, _)] =>
-      let param_doc = child_doc(s, param_child);
-      let header =
-        cats([shard(0), Space, param_doc, Space, shard(last_shard_idx)]);
-      if (s.break_fun_params) {
-        cats([header, body_doc(false)]);
-      } else {
-        switch (rest) {
-        | [] => Group(header)
-        | [p] when is_trailing_hole(p) =>
-          cats([
-            Group(header),
-            Nest(indent_unit, cats([HardBreak, piece_doc(p)])),
-          ])
-        | _ =>
-          switch (split_at_comma(rest)) {
-          | Some(_) => cats([Group(header), body_doc(false)])
+    let header = keywords(~closer=Space);
+    if (s.break_fun_params) {
+      cats([header, body_doc(false)]);
+    } else {
+      switch (rest) {
+      | [] => Group(header)
+      | [p] when is_trailing_hole(p) =>
+        cats([
+          Group(header),
+          Nest(indent_unit, cats([HardBreak, piece_doc(p)])),
+        ])
+      | _ =>
+        switch (split_at_comma(rest)) {
+        | Some(_) => cats([Group(header), body_doc(false)])
+        | None =>
+          switch (try_hanging_delim(rest, ())) {
+          | Some(hanging) => Group(cats([Group(header), Space, hanging]))
           | None =>
-            switch (try_hanging_delim(rest, ())) {
-            | Some(hanging) => Group(cats([Group(header), Space, hanging]))
-            | None =>
-              Group(
-                cats([
-                  Group(header),
-                  Nest(
-                    indent_unit,
-                    cats([Break, Group(segment_to_doc(s, rest))]),
-                  ),
-                ]),
-              )
-            }
+            Group(
+              cats([
+                Group(header),
+                Nest(
+                  indent_unit,
+                  cats([Break, Group(segment_to_doc(s, rest))]),
+                ),
+              ]),
+            )
           }
-        };
+        }
       };
-    | _ => fallback()
-    }
+    };
 
   /* Delimiter pairs: (...), [...], {...} */
   | Form.Compound(Parens | Ap | ListLit | ModBody) =>
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" baseBlob="d76990f4ae7e0cf024b595803a3c0ecacb30b98b" -->

```diff
@@ -859,11 +950,10 @@ and build_tile_doc = (s: settings, t: Tile.t, rest: list(Piece.t)): doc => {
           )
         };
       switch (rest) {
-      | [] => delim_doc
       | [next, ..._] when is_paren_or_bracket(next) =>
         /* curried application: (f)(x) stays attached */
         cats([delim_doc, segment_to_doc(s, rest)])
-      | _ => cats([delim_doc, Break, Group(segment_to_doc(s, rest))])
+      | _ => tile_with_rest(delim_doc)
       };
     | _ => fallback()
     }
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" baseBlob="d76990f4ae7e0cf024b595803a3c0ecacb30b98b" -->

```diff
@@ -884,19 +974,6 @@ and build_tile_doc = (s: settings, t: Tile.t, rest: list(Piece.t)): doc => {
     | _ => fallback()
     }
 
-  /* case/end */
-  | Form.Compound(Case) =>
-    switch (triples) {
-    | [(_, body_child, _)] =>
-      let inner = child_doc(s, body_child);
-      let tile_doc =
-        Group(
-          cats([shard(0), Space, inner, Break, shard(last_shard_idx)]),
-        );
-      tile_with_rest(tile_doc);
-    | _ => fallback()
-    }
-
   /* test/end: flat when it fits; otherwise break after "test" with
      "end" trailing the last body line */
   | Form.Compound(Test) =>
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code> · Forms ending in `end` share the keyword layout.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" summary="Forms ending in `end` share the keyword layout." baseBlob="d76990f4ae7e0cf024b595803a3c0ecacb30b98b" -->

```diff
@@ -945,19 +1022,9 @@ and build_tile_doc = (s: settings, t: Tile.t, rest: list(Piece.t)): doc => {
     | _ => fallback()
     }
 
-  /* Other operand forms ending in "end": proof_of/end, proof_object/end.
-     Same treatment as case/end (Space after keyword, Break before end). */
-  | _ when Tile.ends_with_end(t) =>
-    switch (triples) {
-    | [(_, body_child, _)] =>
-      let inner = child_doc(s, body_child);
-      let tile_doc =
-        Group(
-          cats([shard(0), Space, inner, Break, shard(last_shard_idx)]),
-        );
-      tile_with_rest(tile_doc);
-    | _ => fallback()
-    }
+  /* Other operand forms ending in "end": case, from/do, axiom,
+     rewrite */
+  | _ when Tile.ends_with_end(t) => tile_with_rest(keywords_doc())
 
   /* Rule |/=> (case rule tiles with children) */
   | Form.Compound(Rule) =>
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code> · The generic multi-keyword tile uses the shared keyword layout.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" summary="The generic multi-keyword tile uses the shared keyword layout." baseBlob="d76990f4ae7e0cf024b595803a3c0ecacb30b98b" -->

```diff
@@ -1025,27 +1092,12 @@ and build_tile_doc = (s: settings, t: Tile.t, rest: list(Piece.t)): doc => {
     | _ => fallback()
     }
 
-  /* Generic multi-keyword tile: interleave shards and children with Break.
-     Children get Nest so multi-line children indent relative to keywords. */
+  /* Generic multi-keyword tile */
   | _ =>
-    let rec build_rest =
-            (idx, triples: list((Tile.t, Segment.t, Tile.t))): doc =>
-      switch (triples) {
-      | [] => Empty
-      | [(_, child, _), ...rest_triples] =>
-        cats([
-          Space,
-          Nest(indent_unit, child_doc(s, child)),
-          Break,
-          shard(idx),
-          build_rest(idx + 1, rest_triples),
-        ])
-      };
-    let tile_doc = cats([shard(0), build_rest(1, triples)]);
     switch (rest) {
-    | [] => tile_doc
-    | _ => cats([tile_doc, body_doc(false)])
-    };
+    | [] => keywords_doc()
+    | _ => cats([keywords_doc(), body_doc(false)])
+    }
   };
 }
 
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/PrettySegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PrettySegment.re" baseBlob="d76990f4ae7e0cf024b595803a3c0ecacb30b98b" -->

```diff
@@ -1060,14 +1112,16 @@ and semi_tail_doc = (s: settings, after: list(Piece.t)): doc => {
 
 /* Split at the first top-level semicolon, but only when the item
    before it has 2+ pieces (single-piece items keep their specialized
-   handling below) */
+   handling below) and is an item of its own: in `fun x -> a; b` and
+   `| p => a; b` the semicolon is part of the body, which lays it out. */
 and split_at_semi_multi =
     (ps: list(Piece.t)): option((list(Piece.t), Piece.t, list(Piece.t))) => {
   let rec go = (acc, ps: list(Piece.t)) =>
     switch (ps) {
     | [] => None
     | [p, ...rest] when Piece.is_semi(p) =>
-      List.length(acc) >= 2 ? Some((List.rev(acc), p, rest)) : None
+      List.length(acc) >= 2 && !List.exists(~f=takes_into_body(p), acc)
+        ? Some((List.rev(acc), p, rest)) : None
     | [p, ...rest] => go([p, ...acc], rest)
     };
   go([], ps);
```

</details>

<details>
<summary><code>test/Test_ProofLayout.re</code> · Layout tests for theorems and proofs.</summary>

<!-- changetour:hunk file="test/Test_ProofLayout.re" summary="Layout tests for theorems and proofs." baseBlob="4e53f4808ba5ff62e6417a16afa13b8cf6397b15" -->

```diff
@@ -0,0 +1,297 @@
+/* How theorems and their proofs are laid out by the pretty printer. */
+
+let layout = Test_PrettyPrint.test_format_seg;
+
+let form_tests = [
+  layout(
+    ~name="a short proof stays on the theorem's line",
+    ~input="theorem t = 1 == 1 proof step in t",
+    ~expected={|theorem t = 1 == 1 proof step in
+t|},
+    (),
+  ),
+  layout(
+    ~name="an unwritten proof stays on the theorem's line",
+    ~input="theorem t = 1 == 1 proof ? in t",
+    ~expected={|theorem t = 1 == 1 proof ? in
+t|},
+    (),
+  ),
+  layout(
+    ~name="several steps go one per line, between `proof` and `in`",
+    ~input="theorem t = 1 == 1 proof from 1 do step end; step in t",
+    ~expected={|theorem t = 1 == 1 proof
+  from 1 do step end;
+  step
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="one step too long for the theorem's line goes below it",
+    ~width=40,
+    ~input=
+      "theorem t = f(1) + g(2) == 3 proof from f(1) + g(2) do step end in t",
+    ~expected=
+      {|theorem t = f(1) + g(2) == 3 proof
+  from f(1) + g(2) do step end
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a statement too long for its line breaks as a let's would",
+    ~width=40,
+    ~input=
+      "theorem t = some_function(1) + another(2) == the_result(3) proof step in t",
+    ~expected=
+      {|theorem t =
+  some_function(1) + another(2)
+  == the_result(3)
+proof
+  step
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name=
+      "a quantified statement keeps its first binder on the theorem's line",
+    ~width=50,
+    ~input=
+      "theorem t = forall x: Int -> forall y: Int -> x + y == y + x proof step in t",
+    ~expected=
+      {|theorem t = forall x : Int ->
+  forall y : Int -> x + y == y + x
+proof
+  step
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a focus with several steps is a block",
+    ~input=
+      "theorem t = 1 == 1 proof from (2 + 3) * 2 do from 2 + 3 do step end; step end; step in t",
+    ~expected=
+      {|theorem t = 1 == 1 proof
+  from (2 + 3) * 2 do
+    from 2 + 3 do step end;
+    step
+  end;
+  step
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a focus on a metavariable selector",
+    ~input=
+      "theorem t = 1 == 1 proof from $e([]) at 2 do step end; from $e(a, h) do step; step end in t",
+    ~expected=
+      {|theorem t = 1 == 1 proof
+  from $e([]) at 2 do step end;
+  from $e(a, h) do
+    step;
+    step
+  end
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a focus with one step too long for its line is a block",
+    ~width=50,
+    ~input=
+      "theorem t = 1 == 1 proof from a_long_function(x, y + 1) do rewrite a_long_lemma with n = f(1, 2) end end in t",
+    ~expected=
+      {|theorem t = 1 == 1 proof
+  from a_long_function(x, y + 1) do
+    rewrite a_long_lemma with n = f(1, 2) end
+  end
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a wrapping form with a short body stays on one line",
+    ~input=
+      "theorem t = forall n: Int -> n == n proof forall n => rewrite refl end in t",
+    ~expected=
+      {|theorem t = forall n : Int -> n == n proof forall n => rewrite refl end in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a wrapping form's steps are indented below it, as a fun's body is",
+    ~input=
+      "theorem t = 1 == 1 proof forall n => from n + 0 do algebra n end end; rewrite refl end in t",
+    ~expected=
+      {|theorem t = 1 == 1 proof
+  forall n =>
+    from n + 0 do algebra n end end;
+    rewrite refl end
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a wrapping form after other steps takes the steps after it",
+    ~input="theorem t = 1 == 1 proof step; forall x => step; step in t",
+    ~expected=
+      {|theorem t = 1 == 1 proof
+  step;
+  forall x =>
+    step;
+    step
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a wrapping form with an unwritten body leaves it a line",
+    ~input="theorem t = 1 == 1 proof forall n => ? in t",
+    ~expected={|theorem t = 1 == 1 proof
+  forall n =>
+    ?
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a have's proof is a block, closed by `=>`",
+    ~input=
+      "theorem t = 1 == 1 proof assume h = p => have q proof from q do rewrite h end end; step => rewrite refl end in t",
+    ~expected=
+      {|theorem t = 1 == 1 proof
+  assume h = p =>
+    have q proof
+      from q do rewrite h end end;
+      step
+    =>
+      rewrite refl end
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a have with a one-step proof keeps it on its line",
+    ~input=
+      "theorem t = 1 == 1 proof have q proof step => step; rewrite refl end in t",
+    ~expected=
+      {|theorem t = 1 == 1 proof
+  have q proof step =>
+    step;
+    rewrite refl end
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="induction is laid out as case is",
+    ~input=
+      "theorem t = 1 == 1 proof induction xs | [] => step | y :: t => from rev(y :: t) do rewrite rev_cons end end; rewrite refl end end in t",
+    ~expected=
+      {|theorem t = 1 == 1 proof
+  induction xs
+  | [] => step
+  | y :: t =>
+    from rev(y :: t) do rewrite rev_cons end end;
+    rewrite refl end
+  end
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="cases with one short case still gives it a line",
+    ~input="theorem t = 1 == 1 proof cases f(b) | true => step end in t",
+    ~expected=
+      {|theorem t = 1 == 1 proof
+  cases f(b)
+  | true => step
+  end
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="an induction inside a case of another",
+    ~input=
+      "theorem t = 1 == 1 proof induction xs | [] => induction ys | [] => step | z :: zs => step; step end | y :: t => step end in t",
+    ~expected=
+      {|theorem t = 1 == 1 proof
+  induction xs
+  | [] =>
+    induction ys
+    | [] => step
+    | z :: zs =>
+      step;
+      step
+    end
+  | y :: t => step
+  end
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a wrapped induction, its cases wrapped in turn",
+    ~input=
+      "theorem t = 1 == 1 proof generalize acc => induction xs | [] => forall acc => step; step | y :: t => forall acc => step end in t",
+    ~expected=
+      {|theorem t = 1 == 1 proof
+  generalize acc =>
+    induction xs
+    | [] =>
+      forall acc =>
+        step;
+        step
+    | y :: t => forall acc => step
+    end
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a citation too long for its line breaks before its keywords",
+    ~width=30,
+    ~input=
+      "theorem t = 1 == 1 proof rewrite a_long_lemma_name with n = some_function(1, 2) end in t",
+    ~expected=
+      {|theorem t = 1 == 1 proof
+  rewrite a_long_lemma_name
+  with n
+  = some_function(1, 2)
+  end
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a parenthesized proof keeps its `;`",
+    ~input="theorem t = 1 == 1 proof (forall x => step); step in t",
+    ~expected={|theorem t = 1 == 1 proof
+  (forall x => step);
+  step
+in
+t|},
+    (),
+  ),
+  layout(
+    ~name="a theorem in an indented position",
+    ~input=
+      "let f = fun x -> theorem t = 1 == 1 proof from 1 do step end; step in t in f",
+    ~expected=
+      {|let f = fun x ->
+  theorem t = 1 == 1 proof
+    from 1 do step end;
+    step
+  in
+  t in
+f|},
+    (),
+  ),
+];
+
+let tests = [("ProofLayout.Forms", form_tests)];
```

</details>

<details>
<summary><code>test/Test_PrettyPrint.re</code> · Layout tests for a `;` sequence after a body-taking form.</summary>

<!-- changetour:hunk file="test/Test_PrettyPrint.re" summary="Layout tests for a `;` sequence after a body-taking form." baseBlob="e06c1128262dcff3e1b3a2af8ff57e688291425b" -->

```diff
@@ -1224,6 +1224,80 @@ else 3|},
   ),
 ];
 
+/* === Sequences ===
+   `;` binds tighter than a rule and than the prefix forms that take a body
+   (fun, if, let), so a sequence that follows one is its body. */
+
+let sequence_tests = [
+  test_format_seg(
+    ~name="A sequence after an arrow is the function's body",
+    ~input="fun x -> a; b",
+    ~expected={|fun x ->
+  a;
+  b|},
+    (),
+  ),
+  test_format_seg(
+    ~name="A sequence in a case rule goes below the rule",
+    ~input="case s | a => x; y | b => z end",
+    ~expected={|case s
+| a =>
+  x;
+  y
+| b => z
+end|},
+    (),
+  ),
+  test_format_seg(
+    ~name="A sequence after else is in the else branch",
+    ~input="if c then a else b; d",
+    ~expected={|if c
+then a
+else b;
+d|},
+    (),
+  ),
+  test_format_seg(
+    ~name="A let in a sequence keeps the lines after it",
+    ~input="a; let x = 1 in b; c",
+    ~expected={|a;
+let x = 1 in
+b;
+c|},
+    (),
+  ),
+  test_format_seg(
+    ~name="A semicolon stays with the parentheses before it",
+    ~input="(a); b",
+    ~expected={|(a);
+b|},
+    (),
+  ),
+];
+
+/* === Case scrutinees === */
+
+let scrutinee_tests = [
+  test_format_seg(
+    ~name="An application scrutinee still breaks the rules",
+    ~input="case f(x) | 0 => 1 end",
+    ~expected={|case f(x)
+| 0 => 1
+end|},
+    (),
+  ),
+  test_format_seg(
+    ~name="An operator in the scrutinee breaks apart from those in the rules",
+    ~width=30,
+    ~input="case alpha + beta | 0 => gamma + delta | _ => e end",
+    ~expected={|case alpha + beta
+| 0 => gamma + delta
+| _ => e
+end|},
+    (),
+  ),
+];
+
 /* === SpaceNormalize canonicalize (Format(Spacing) backend) === */
 
 let respace = (input: string): string =>
```

</details>

<details open>
<summary><code>test/Test_PrettyPrint.re</code></summary>

<!-- changetour:hunk file="test/Test_PrettyPrint.re" baseBlob="e06c1128262dcff3e1b3a2af8ff57e688291425b" -->

```diff
@@ -1333,6 +1407,8 @@ let tests = [
   ("PrettyPrint.Breaking", breaking_tests),
   ("PrettyPrint.Delimiters", delimiter_tests),
   ("PrettyPrint.Case", case_tests),
+  ("PrettyPrint.Scrutinees", scrutinee_tests),
+  ("PrettyPrint.Sequences", sequence_tests),
   ("PrettyPrint.Complex", complex_tests),
   ("PrettyPrint.CommaCompound", comma_compound_tests),
   ("PrettyPrint.Realworld", realworld_tests),
```

</details>

<details open>
<summary><code>test/Test_ExpToSegment.re</code></summary>

<!-- changetour:hunk file="test/Test_ExpToSegment.re" baseBlob="66aad6a54a0dec3932a4fc15cca162e029cfbb4b" -->

```diff
@@ -858,6 +858,19 @@ in f(42)|},
       {|Ids stable: let/fun/case|},
       {|let f = fun x -> case x | A => 1 end in f(2)|},
     ),
+    /* The ids of an induction's `|`/`=>` rule tiles. These tiles live in
+       the induction's `PRul` child, so `MakeTerm` absorbs their ids onto
+       the `Induction` term for `ExpToSegment` to re-emit. Losing them
+       passes the id-ignoring `segments` check and fails only
+       `equiv (strict mod grout)`. `cases` keeps its rules the same way. */
+    roundtrip_ids_test(
+      {|Ids stable: proof induction rules|},
+      {|theorem x = 1 proof induction y | a => from y do rewrite y end end | b => ? end in x|},
+    ),
+    roundtrip_ids_test(
+      {|Ids stable: proof cases rules|},
+      {|theorem x = 1 proof cases y | a => from y do rewrite case_eq end end | b => ? end in x|},
+    ),
     roundtrip_test({|Sum type: spaced|}, {|type T = + A + B in T|}),
     roundtrip_test({|Sum type: compact|}, {|type T = +A+B in T|}),
     /* Bare sums: the parse's id count distinguishes `A + B` from
```

</details>

<details>
<summary><code>test/Test_ExpToSegment.re</code> · Round-trip tests move from `proof_object`/`proof_of` to `theorem … proof … in`.</summary>

<!-- changetour:hunk file="test/Test_ExpToSegment.re" summary="Round-trip tests move from `proof_object`/`proof_of` to `theorem … proof … in`." baseBlob="66aad6a54a0dec3932a4fc15cca162e029cfbb4b" -->

```diff
@@ -938,21 +951,179 @@ end|}),
     roundtrip_test({|Forall: simple|}, {|forall a -> 1|}),
     roundtrip_test({|Forall: with spaces|}, {|forall a  ->  1|}),
     roundtrip_test({|Forall: compact|}, {|forall a->1|}),
+    /* material implication */
+    roundtrip_test({|Implies: simple|}, {|true ==> false|}),
+    roundtrip_test({|Implies: with equalities|}, {|a == b ==> c == d|}),
+    roundtrip_test({|Implies: chained|}, {|a ==> b ==> c|}),
+    roundtrip_test({|Implies: left-parenthesized|}, {|(a ==> b) ==> c|}),
     /* Use expressions (use ... in) */
     roundtrip_test({|Use: simple|}, {|use Nat in 1|}),
     roundtrip_test({|Use: spaced|}, {|use Nat  in  1|}),
     roundtrip_test({|Use: compact|}, {|use Nat in 1|}),
-    /* ProofOf (proof_of ... end) - type-level */
-    roundtrip_test({|ProofOf: simple|}, {|1 : proof_of 1 end|}),
-    roundtrip_test({|ProofOf: spaced|}, {|1 : proof_of  1  end|}),
-    /* ProofObject (proof_object ... end) - expression-level */
-    roundtrip_test({|ProofObject: simple|}, {|proof_object 1 end|}),
-    roundtrip_test({|ProofObject: spaced|}, {|proof_object  1  end|}),
-    roundtrip_test({|ProofObject: with expr|}, {|proof_object 1 + 2 end|}),
-    /* Theorem expressions (theorem ... = ... in) */
-    roundtrip_test({|Theorem: simple|}, {|theorem x = 1 in x|}),
-    roundtrip_test({|Theorem: spaced|}, {|theorem x  =  1  in  x|}),
-    roundtrip_test({|Theorem: compact|}, {|theorem x=1 in x|}),
+    /* Theorem expressions (theorem ... = ... proof ... in ...) */
+    roundtrip_test(
+      {|Theorem: simple|},
+      {|theorem x = 1 proof from y do rewrite y end end in x|},
+    ),
+    /* Grouping parens at Proof sort. Without them, `(` in a proof slot
+       would remold as an Exp paren and the wrapping form inside it would
+       become a MultiHole. */
+    roundtrip_test(
+      {|Theorem: parenthesized proof|},
+      {|theorem x = 1 proof ( from y do rewrite y end end ) in x|},
+    ),
+    /* Control: an unwritten hole body prints back as a `?` monotile, with
+       and without the parens, as grout does elsewhere. */
+    roundtrip_test(
+      {|Theorem: forall with an unwritten hole body|},
+      {|theorem x = 1 proof forall y =>? in x|},
+    ),
+    roundtrip_test(
+      {|Theorem: parenthesized forall with an unwritten hole body|},
+      {|theorem x = 1 proof ( forall y =>? ) in x|},
+    ),
+    roundtrip_test(
+      {|Theorem: parenthesized forall with a hole body|},
+      {|theorem x = 1 proof ( forall y => ? ) in x|},
+    ),
+    roundtrip_test(
+      {|Theorem: parenthesized proof as the left arm of a `;`|},
+      {|theorem x = 1 proof ( forall y => ? ); from y do rewrite y end end in x|},
+    ),
+    roundtrip_test(
+      {|Theorem: spaced|},
+      {|theorem x  =  1  proof  from y do rewrite y end end  in  x|},
+    ),
+    roundtrip_test(
+      {|Theorem: compact|},
+      {|theorem x=1 proof from y do rewrite y end end in x|},
+    ),
+    /* Proof: induction (single case, case-like syntax — no `with` keyword) */
+    roundtrip_test(
+      {|Induction: single-case|},
+      {|theorem x = 1 proof induction y | a => from y do rewrite y end end end in x|},
+    ),
+    /* Proof: induction (multi-case) */
+    roundtrip_test(
+      {|Induction: multi-case|},
+      {|theorem x = 1 proof induction y | a => from y do rewrite y end end | b => from z do rewrite z end end end in x|},
+    ),
+    /* Proof: forall (quantified variable) */
+    roundtrip_test(
+      {|Forall: simple|},
+      {|theorem x = 1 proof forall y => from y do rewrite y end end in x|},
+    ),
+    /* Proof: assume (hypothesized proposition) */
+    roundtrip_test(
+      {|Assume: simple|},
+      {|theorem x = 1 proof assume h = 2 == 2 => from y do rewrite y end end in x|},
+    ),
+    roundtrip_test(
+      {|Assume: nested|},
+      {|theorem x = 1 proof assume h2 = 2 == 2 => assume h3 = 3 == 3 => from y do rewrite y end end in x|},
+    ),
+    /* Proof: a focus. The occurrence after `at` keeps its whitespace. */
+    roundtrip_test(
+      {|Focus: at|},
+      {|theorem x = 1 proof from y + 1 at 2 do step end in x|},
+    ),
+    roundtrip_test(
+      {|Focus: at, spaced|},
+      {|theorem x = 1 proof from y + 1  at  2  do step end in x|},
+    ),
+    /* "at" is a prefix of `atom`, which switches the focus to its `at`
+       form while it is typed (see `Insert.plain_of_at_variant`). */
+    roundtrip_test(
+      {|Focus: a selector starting with at|},
+      {|theorem x = 1 proof from atom do step end in x|},
+    ),
+    roundtrip_test(
+      {|Focus: at, after a selector starting with at|},
+      {|theorem x = 1 proof from atom at 2 do step end in x|},
+    ),
+    roundtrip_test(
+      {|Focus: nested, several steps|},
+      {|theorem x = 1 proof from y at 11 do from z do step; step end end in x|},
+    ),
+    /* Proof: explicit instantiation (`with <var> = <exp>` on a citation
+       step). Each with-variant is a distinct compound form beside its
+       plain form, so both spellings must round-trip. */
+    roundtrip_test(
+      {|AxiomWith: simple|},
+      {|theorem x = 1 proof from y do rewrite y with n = 2 end end in x|},
+    ),
+    roundtrip_test(
+      {|AxiomWith: spaced|},
+      {|theorem x = 1 proof from y do rewrite y  with  n  =  2 end end in x|},
+    ),
+    roundtrip_test(
+      {|AxiomLeft: simple|},
+      {|theorem x = 1 proof from y do rewriteleft y end end in x|},
+    ),
+    roundtrip_test(
+      {|AxiomLeftWith: simple|},
+      {|theorem x = 1 proof from y do rewriteleft y with n = 2 end end in x|},
+    ),
+    roundtrip_test(
+      {|RevertWith: simple|},
+      {|theorem x = 1 proof revert y with n = 2 => from y do rewrite y end end in x|},
+    ),
+    roundtrip_test(
+      {|RevertWith: compound instantiation|},
+      {|theorem x = 1 proof revert y with n = 2 + 3 => from y do rewrite y end end in x|},
+    ),
+    /* The plain forms must keep round-tripping unchanged: `with` is only
+       absorbed by a citation step that is still missing its own shards. */
+    roundtrip_test(
+      {|Revert: plain still round-trips|},
+      {|theorem x = 1 proof revert y => from y do rewrite y end end in x|},
+    ),
+    roundtrip_test(
+      {|Algebrite: `with` still belongs to algebra|},
+      {|theorem x = 1 proof from y do algebra z end end in x|},
+    ),
+    /* Hypothesis naming. The named forms share their leading token with
+       the plain forms, and "=" is a prefix of "==" and "=>", so these pin
+       that the named forms survive a round trip and that the plain ones
+       do too (see `Insert.plain_of_named_variant`). */
+    roundtrip_test(
+      {|AssumeNamed: names the hypothesis|},
+      {|theorem x = 1 proof assume h = y == 1 => from y do rewrite h end end in x|},
+    ),
+    roundtrip_test(
+      {|Cases: plain|},
+      {|theorem x = 1 proof cases y | true => ? | false => ? end in x|},
+    ),
+    roundtrip_test(
+      {|HaveNamed: names the fact|},
+      {|theorem x = 1 proof have h = y == 1 proof ? => from y do rewrite h end end in x|},
+    ),
+    roundtrip_test(
+      {|Have: plain, with an equality in its proposition|},
+      {|theorem x = 1 proof have y == 1 proof ? => ? in x|},
+    ),
+    roundtrip_test(
+      {|Assume: plain, with an equality in its proposition|},
+      {|theorem x = 1 proof assume h = y == 1 => ? in x|},
+    ),
+    roundtrip_test(
+      {|Alias: retroactive naming|},
+      {|theorem x = 1 proof alias h = hy => from y do rewrite h end end in x|},
+    ),
+    roundtrip_test(
+      {|Alias: fact spelled out as a proposition|},
+      {|theorem x = 1 proof alias h = y == 1 => from y do rewrite h end end in x|},
+    ),
+    /* An `assume` in a case body must not turn its split into the named
+       form: its `==` and `=>` pass through "=" on the way. */
+    roundtrip_test(
+      {|Cases: plain survives an assume in a case body|},
+      {|theorem x = 1 proof cases y | true => assume h = y == 1 => ? | false => ? end in x|},
+    ),
+    roundtrip_test(
+      {|Induction: plain survives an assume in a case body|},
+      {|theorem x = 1 proof induction y | true => assume h = y == 1 => ? | false => ? end in x|},
+    ),
     /* Module expressions: empty module roundtrip */
     roundtrip_test({|Module: empty|}, {|{}|}),
     /* Module text round-trip tests */
```

</details>

Defensive printing was not idempotent. A term that was already `Parens` could be wrapped again, so each parse and print round trip added a layer of parentheses. Now a `Parens` node is never wrapped a second time, and a test checks that printing reaches a fixed point after one pass.

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code> · Helpers that recognise a node that is already `Parens`.</summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" summary="Helpers that recognise a node that is already `Parens`." baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -375,7 +373,27 @@ let external_precedence_typ = (tp: Typ.t) =>
 
 /* Conditional parenthesization helpers.
    With Defensive: add parens based on precedence comparison (original behavior).
-   With Structural: never add parens here; only explicit Parens nodes in the term are emitted. */
+   With Structural: never add parens here; only explicit Parens nodes in the term are emitted.
+   A term that is already Parens is never wrapped again, even at
+   Precedence.max, or every parse/print round trip would add a layer. */
+let is_parens = (exp: Exp.t): bool =>
+  switch (Exp.term_of(exp)) {
+  | Parens(_) => true
+  | _ => false
+  };
+
+let is_parens_pat = (pat: Pat.t): bool =>
+  switch (Pat.term_of(pat)) {
+  | Parens(_) => true
+  | _ => false
+  };
+
+let is_parens_typ = (typ: Typ.t): bool =>
+  switch (Typ.term_of(typ)) {
+  | Parens(_) => true
+  | _ => false
+  };
+
 let paren_at =
     (
       ~parenthesization: Settings.parenthesization,
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -386,7 +404,7 @@ let paren_at =
   switch (parenthesization) {
   | Structural => exp
   | Defensive =>
-    external_precedence(exp) >= internal_precedence
+    !is_parens(exp) && external_precedence(exp) >= internal_precedence
       ? Exp.fresh(Parens(exp)) : exp
   };
 
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -400,7 +418,7 @@ let paren_assoc_at =
   switch (parenthesization) {
   | Structural => exp
   | Defensive =>
-    external_precedence(exp) > internal_precedence
+    !is_parens(exp) && external_precedence(exp) > internal_precedence
       ? Exp.fresh(Parens(exp)) : exp
   };
 
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -414,7 +432,8 @@ let paren_pat_at =
   switch (parenthesization) {
   | Structural => pat
   | Defensive =>
-    external_precedence_pat(pat) >= internal_precedence
+    !is_parens_pat(pat)
+    && external_precedence_pat(pat) >= internal_precedence
       ? Pat.fresh(Parens(pat)) : pat
   };
 
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -428,7 +447,7 @@ let paren_pat_assoc_at =
   switch (parenthesization) {
   | Structural => pat
   | Defensive =>
-    external_precedence_pat(pat) > internal_precedence
+    !is_parens_pat(pat) && external_precedence_pat(pat) > internal_precedence
       ? Pat.fresh(Parens(pat)) : pat
   };
 
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -442,7 +461,8 @@ let paren_typ_at =
   switch (parenthesization) {
   | Structural => typ
   | Defensive =>
-    external_precedence_typ(typ) >= internal_precedence
+    !is_parens_typ(typ)
+    && external_precedence_typ(typ) >= internal_precedence
       ? Typ.fresh(Parens(typ)) : typ
   };
 
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -456,7 +476,7 @@ let paren_typ_assoc_at =
   switch (parenthesization) {
   | Structural => typ
   | Defensive =>
-    external_precedence_typ(typ) > internal_precedence
+    !is_parens_typ(typ) && external_precedence_typ(typ) > internal_precedence
       ? Typ.fresh(Parens(typ)) : typ
   };
 
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -642,7 +671,7 @@ let rec parenthesize =
   | TypAp(e, tp) =>
     TypAp(
       parenthesize(e) |> paren_assoc_at(Precedence.ap),
-      parenthesize_typ(tp) |> paren_typ_at(Precedence.min),
+      parenthesize_typ(tp),
     )
     |> rewrap
   | DeferredAp(e, es) =>
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -863,7 +892,6 @@ and parenthesize_typ =
     parenthesize_typ(~parenthesization, ~show_filters, ~show_ascriptions);
   let paren_typ_at = paren_typ_at(~parenthesization);
   let paren_typ_assoc_at = paren_typ_assoc_at(~parenthesization);
-  let paren_at = paren_at(~parenthesization);
   let should_auto_wrap_tuple = parenthesization == Defensive;
   let (term, rewrap) = Typ.unwrap(typ);
   switch (term) {
```

</details>

<details open>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -877,17 +905,9 @@ and parenthesize_typ =
   | DrvQuoteTy(_) => typ
 
   // Other forms
-  | Parens(t) =>
-    Parens(
-      parenthesize_typ(~already_paren=true, t)
-      |> paren_typ_at(Precedence.min),
-    )
-    |> rewrap
-  | Projector(data, t) =>
-    Projector(data, parenthesize_typ(t) |> paren_typ_at(Precedence.min))
-    |> rewrap
-  | List(t) =>
-    List(parenthesize_typ(t) |> paren_typ_at(Precedence.min)) |> rewrap
+  | Parens(t) => Parens(parenthesize_typ(~already_paren=true, t)) |> rewrap
+  | Projector(data, t) => Projector(data, parenthesize_typ(t)) |> rewrap
+  | List(t) => List(parenthesize_typ(t)) |> rewrap
   | Prod([]) => typ
   | Prod([t])
       when
```

</details>

<details>
<summary><code>test/Test_ExpToSegment.re</code> · Defensive printing must reach a fixed point after one print.</summary>

<!-- changetour:hunk file="test/Test_ExpToSegment.re" summary="Defensive printing must reach a fixed point after one print." baseBlob="66aad6a54a0dec3932a4fc15cca162e029cfbb4b" -->

```diff
@@ -1056,6 +1227,86 @@ let roundtrip_defensive_paren_tests = (
   ],
 );
 
+/* Defensive printing must be idempotent: parse → print → parse → print
+   reaches a fixed point after the first print. Otherwise every editor
+   round-trip adds a layer of parens, e.g. on an ascription that is
+   already parenthesized (`forall x:(([Int]))`). */
+let editable_print = (exp: Exp.t): string =>
+  print_seg(
+    ExpToSegment.exp_to_segment(
+      exp,
+      ~settings={
+        ...ExpToSegment.Settings.editable(~inline=true),
+        use_literal_lexemes: false,
+      },
+    ),
+  );
+
+let defensive_idempotence_test = (name: string, input: string) =>
+  test_case(name, `Quick, () => {
+    switch (Parser.to_term(input, ~root=Exp)) {
+    | Some(term) =>
+      let once = editable_print(term);
+      switch (Parser.to_term(once, ~root=Exp)) {
+      | Some(term') =>
+        let twice = editable_print(term');
+        check(string, {|Defensive print fixed point|}, once, twice);
+      | None => Alcotest.fail({|Failed to re-parse printed text: |} ++ once)
+      };
+    | None => Alcotest.fail({|Failed to parse|})
+    }
+  });
+
+let defensive_idempotence_tests = (
+  "Defensive Print Idempotence",
+  [
+    defensive_idempotence_test(
+      {|Forall with list-type ascription|},
+      {|forall x:[Int] -> x == x|},
+    ),
+    defensive_idempotence_test(
+      {|Forall with atomic-type ascription|},
+      {|forall x:Int -> x == x|},
+    ),
+    defensive_idempotence_test(
+      {|Forall with pre-parenthesized ascription|},
+      {|forall x:([Int]) -> x == x|},
+    ),
+    defensive_idempotence_test(
+      {|Forall with arrow-type ascription|},
+      {|forall f:(Int -> Int) -> f == f|},
+    ),
+    defensive_idempotence_test(
+      {|Fun with ascribed pattern|},
+      {|fun (x : Int) -> x|},
+    ),
+    defensive_idempotence_test(
+      {|Let with ascribed pattern|},
+      {|let x : [Int] = [1] in x|},
+    ),
+    defensive_idempotence_test(
+      {|Sum type definition|},
+      {|type T = +A + B(T) in A|},
+    ),
+    defensive_idempotence_test(
+      {|Parenthesized sum type|},
+      {|let x : [(+A + B)] = [] in x|},
+    ),
+    /* A parenthesized sum doesn't define its constructors, so a program
+       printed with one doesn't read back as the program it was. */
+    test_case({|Sum type definition is printed bare|}, `Quick, () =>
+      check(
+        string,
+        "no parentheses around the sum",
+        {|type T = + A + B(T) in A|},
+        editable_print(
+          Test_Evaluator_Prelude.parse_exp({|type T = +A + B(T) in A|}),
+        ),
+      )
+    ),
+  ],
+);
+
 /* Larger program round-trip tests with comments, formatting, and multi-line structure.
    These verify that secondary-in-terms handles complex nested expressions correctly. */
 let roundtrip_larger_programs = (
```

</details>

<details open>
<summary><code>test/Test_ExpToSegment.re</code></summary>

<!-- changetour:hunk file="test/Test_ExpToSegment.re" baseBlob="66aad6a54a0dec3932a4fc15cca162e029cfbb4b" -->

```diff
@@ -1777,6 +2028,7 @@ let all = [
   roundtrip_tests,
   roundtrip_incomplete_tests,
   roundtrip_defensive_paren_tests,
+  defensive_idempotence_tests,
   roundtrip_larger_programs,
   roundtrip_grout_string_tests,
   roundtrip_projector_tests,
```

</details>

## Theorems are judgments, not values

A theorem used to bind its name to a `ProofObject` of type `proof_of …`. Now its name binds nothing in the variable context, the environment or substitution, so `t` in a theorem's body is an unbound variable or an outer value called `t`. The next stop puts names in a separate theorem namespace. Transition still records the statement as a side effect.

<details open>
<summary><code>src/language/statics/Statics.re</code> · A theorem's pattern is walked, but nothing it binds reaches the body.</summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" summary="A theorem's pattern is walked, but nothing it binds reaches the body." baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -2282,18 +2307,15 @@ and uexp_to_info_map =
           ]),
         m,
       );
-    | Theorem({term: Var(_), _} as p, e1, e2) =>
+    | Theorem({term: Var(_), _} as p, e1, pf, e2) =>
       let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
-      let (e1', e1_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Typ.temp, e1, m);
+      let (e1', e1_elab, pf_elab, m) = theorem_to_info_map(e1, pf, m);
+      /* `theorem t = ...` binds nothing yet. The pattern is walked for its
+         info, but nothing it binds reaches the body's context, so `t` in
+         the body is free (or names some value `t`). */
       let (p', _, _) =
-        go_pat(
-          ~is_synswitch=false,
-          ~co_ctx=CoCtx.empty,
-          ~ana=Typ.fresh(ProofOf(e1)),
-          p,
-          m,
-        );
-      let (e2, e2_elab, m) = go(~ctx=p'.ctx, ~ana, e2, m);
+        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana=syn, p, m);
+      let (e2, e2_elab, m) = go(~ctx, ~ana, e2, m);
       let (p, p_elab, m) =
         go_pat(
           ~is_synswitch=false,
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -2304,16 +2326,12 @@ and uexp_to_info_map =
           m,
         );
       add(
-        ~elab_term=Theorem(p_elab, e1_elab, e2_elab) |> rewrap,
+        ~elab_term=Theorem(p_elab, e1_elab, pf_elab, e2_elab) |> rewrap,
         ~elab_syn_ty=e2.elab_syn_ty,
         ~marks=[],
-        ~co_ctx=
-          CoCtx.union([
-            p'.co_ctx,
-            e1'.co_ctx,
-            CoCtx.mk(ctx, p.ctx, e2.co_ctx),
-            pat_typ_refs,
-          ]),
+        /* No `CoCtx.mk(ctx, p.ctx, ...)`: the theorem pattern binds no
+           variable, so the body's uses are not closed off here. */
+        ~co_ctx=CoCtx.union([p'.co_ctx, e1'.co_ctx, e2.co_ctx, pat_typ_refs]),
         ~probe_targets=
           SubexpProbeTargets.union_all([
             p.probe_targets,
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -2322,9 +2340,9 @@ and uexp_to_info_map =
           ]),
         m,
       );
-    | Theorem(p, e1, e2) =>
+    | Theorem(p, e1, pf, e2) =>
       let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
-      let (e1', e1_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Typ.temp, e1, m);
+      let (e1', e1_elab, pf_elab, m) = theorem_to_info_map(e1, pf, m);
       let (p', _, _) =
         go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana=syn, p, m);
       let (e2, e2_elab, m) = go(~ctx=p'.ctx, ~ana, e2, m);
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -2338,7 +2356,7 @@ and uexp_to_info_map =
           m,
         );
       add(
-        ~elab_term=Theorem(p_elab, e1_elab, e2_elab) |> rewrap,
+        ~elab_term=Theorem(p_elab, e1_elab, pf_elab, e2_elab) |> rewrap,
         ~elab_syn_ty=e2.elab_syn_ty,
         ~marks=[BadTheorem(e2.ty)],
         ~co_ctx=
```

</details>

<details open>
<summary><code>src/language/dynamics/transition/Transition.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/transition/Transition.re" baseBlob="1d23c76e7afcc7f89e2d27463277277a4ff03550" -->

```diff
@@ -562,12 +562,13 @@ module Transition = (EV: EV_MODE) => {
         });
       };
 
-    | Theorem({term: Var(n), _} as dp, e, d1) =>
+    | Theorem({term: Var(n), _} as dp, e, _pf, d1) =>
       let. _ = otherwise(env, d);
       let e' = Substitution.in_exp(env, e);
-      let env' = Environment.extend(env, (n, generated(ProofObject(e'))));
+      /* A theorem is a judgment, not a value, so its name binds nothing
+         in `env`. The statement is recorded as a side effect. */
       Step({
-        expr: subst_env(env', d1),
+        expr: subst_env(env, d1),
         side_effects: [
           RecordTheorem(DHExp.rep_id(d), n, env, e'),
           RecordPatMatch({
```

</details>

<details open>
<summary><code>src/language/dynamics/Substitution.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/Substitution.re" baseBlob="02bb82a0e4401e4e6495aae62a64a6fa392100e7" -->

```diff
@@ -69,9 +69,9 @@ let rec in_exp = (env: Environment.t(Exp.t), exp: Exp.t) =>
         | FixF(p, e, None) =>
           let (env', p') = in_pat(env, env, p);
           FixF(p', in_exp(env', e), None) |> rewrap;
-        | Theorem(p, e1, e2) =>
-          let (env', p') = in_pat(env, env, p);
-          Theorem(p', in_exp(env, e1), in_exp(env', e2)) |> rewrap;
+        // A theorem's name is in the theorem namespace and binds no variable
+        | Theorem(p, e1, pf, e2) =>
+          Theorem(p, in_exp(env, e1), pf, in_exp(env, e2)) |> rewrap
         | Forall(pat, e) =>
           let (env', pat') = in_pat(env, env, pat);
           Forall(pat', in_exp(env', e)) |> rewrap;
```

</details>

<details open>
<summary><code>src/language/term/Exp.re</code></summary>

<!-- changetour:hunk file="src/language/term/Exp.re" baseBlob="090cacad45290161fac6133a4d5312df933abeb2" -->

```diff
@@ -781,7 +770,7 @@ let add_name = (name: option(string), exp: t): t => {
  *
  * Binding structure follows the statics: a `let`'s binder scopes over its
  * body only (a recursive definition is elaborated to a `FixF`, which binds
- * the name itself), and a theorem's name scopes over its body. As in the
+ * the name itself), and a theorem's name binds no variable. As in the
  * statics, `Closure(env, body)` looks only at `body`: expanding `env`
  * would inline the whole environment, the blow-up this walk exists to
  * avoid.
```

</details>

<details open>
<summary><code>src/language/term/Exp.re</code></summary>

<!-- changetour:hunk file="src/language/term/Exp.re" baseBlob="090cacad45290161fac6133a4d5312df933abeb2" -->

```diff
@@ -811,10 +800,9 @@ let occurs_free_any = (~bound: list(Var.t)=[], vs: list(Var.t), e: t): bool => {
         go_pat(bound, p);
         go(bound, def);
         under(Pat.bound_vars(p) @ bound, [body]);
-      | Theorem(p, stmt, body) =>
+      | Theorem(p, stmt, _, body) =>
         go_pat(bound, p);
-        go(bound, stmt);
-        under(Pat.bound_vars(p) @ bound, [body]);
+        under(bound, [stmt, body]);
       | Forall(p, body) =>
         go_pat(bound, p);
         under(Pat.bound_vars(p) @ bound, [body]);
```

</details>

<details open>
<summary><code>test/Test_Substitution.re</code> · Substitution passes through a theorem's name.</summary>

<!-- changetour:hunk file="test/Test_Substitution.re" summary="Substitution passes through a theorem's name." baseBlob="450dd964984110b6ca3156d0d411a13f1a068b7e" -->

```diff
@@ -99,6 +99,22 @@ let tests = (
         check(exp, "x -> 1 in let x = (x, 2) in x", expected, result);
       },
     ),
+    test_case(
+      "a theorem's name binds no variable",
+      `Quick,
+      () => {
+        let parse = Test_Evaluator_Prelude.parse_exp;
+        check(
+          exp,
+          "t -> 5 in theorem t = 1 == 1 proof step in t + 1",
+          parse("theorem t = 1 == 1 proof step in 5 + 1"),
+          Substitution.in_exp(
+            Environment.of_list([("t", Exp.int(5))]),
+            parse("theorem t = 1 == 1 proof step in t + 1"),
+          ),
+        );
+      },
+    ),
     test_case(
       "env_for: an argument's free variable is not captured",
       `Quick,
```

</details>

<details open>
<summary><code>test/evaluator/Test_Stepper.re</code> · A theorem doesn't hide a variable of the same name.</summary>

<!-- changetour:hunk file="test/evaluator/Test_Stepper.re" summary="A theorem doesn't hide a variable of the same name." baseBlob="c90ef8c9fbf74b1bdce1ca2876fbf6590f8ed91e" -->

```diff
@@ -63,5 +63,21 @@ let tests = (
         ),
       )
     }),
+    test_case(
+      "a theorem doesn't hide a variable of its name",
+      `Quick,
+      () => {
+        let program = "let t = 5 in theorem t = 1 == 1 proof step in t + 1";
+        check(
+          step_limited,
+          program,
+          LimitedCompleted((
+            IdTagged.FreshGrammar.Exp.int(6),
+            EvaluatorState.empty,
+          )),
+          full_small_step_reduction(elaborate(parse_exp(program))),
+        );
+      },
+    ),
   ],
 );
```

</details>

<details open>
<summary><code>test/Test_UnusedWarnings.re</code> · Unused-binder warnings in statements and proofs.</summary>

<!-- changetour:hunk file="test/Test_UnusedWarnings.re" summary="Unused-binder warnings in statements and proofs." baseBlob="0cc6a430a45ce02e1e6bfed7767b7457899e4815" -->

```diff
@@ -374,5 +358,39 @@ let tests = (
       "let x = (a=1, b=2) in let y = 3 in x ... (a=y)",
       [],
     ),
+    check_unused(
+      "theorem with a proof: a statement binder the statement uses",
+      "theorem t = forall x : [Int] -> x == x @ [] proof ? in t",
+      [],
+    ),
+    check_unused(
+      "theorem with a proof: an unused statement binder still warns",
+      "theorem t = forall (x : Int) -> true proof ? in t",
+      ["x"],
+    ),
+    check_unused(
+      "proof: induction case binders",
+      {|theorem t = forall x : [Int] -> x == x @ [] proof
+induction x
+| [] => from [] @ [] do step end; from $e do step end
+| u :: us => from u :: us @ [] do step end
+end in t|},
+      [],
+    ),
+    check_unused(
+      "proof: forall binders",
+      "theorem t = forall (x : Int) -> forall (y : Int) -> x + y == y + x proof forall x => forall z => ? in t",
+      [],
+    ),
+    check_unused(
+      "proof: fact names",
+      "theorem t = forall (x : Int) -> x == 1 ==> x == 1 proof forall x => assume h = x == 1 => alias k = h => ? in t",
+      [],
+    ),
+    check_unused(
+      "proof: an ordinary binding still warns",
+      "let y = 1 in theorem t = forall (x : Int) -> x == x proof forall x => ? in t",
+      ["y"],
+    ),
   ],
 );
```

</details>

A statement may use forms with no evaluation semantics: `forall`, and `==` on values that contain functions. Statics take an `~in_theorem` flag that is set inside the statement. Outside a theorem, `forall` gets a warning rather than an error, and function `==` keeps its `CompareFun` error. Dynamic terms, the ones result views display, are analysed as inside a theorem.

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -196,6 +199,9 @@ and uexp_to_info_map =
       ~ctx: Ctx.t,
       ~ana=syn,
       ~is_in_filter=false,
+      /* True inside a theorem's proposition or proof, where forms with no
+         evaluation semantics (`forall`, function `==`) are legal. */
+      ~in_theorem=false,
       ~ancestors,
       ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
       uexp: Exp.t,
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -280,6 +286,7 @@ and uexp_to_info_map =
         ~ctx=ctx,
         ~ana=syn,
         ~is_in_filter=is_in_filter,
+        ~in_theorem=in_theorem,
         ~ancestors=ancestors_inclusive,
         uexp: Exp.t,
         m: Map.t,
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -289,12 +296,18 @@ and uexp_to_info_map =
       ~ctx,
       ~ana,
       ~is_in_filter,
+      ~in_theorem,
       ~ancestors,
       ~probe_ids,
       uexp,
       m,
     );
   };
+  /* `forall` is a proposition, not a value: it has no evaluation
+     semantics, so outside a theorem it is flagged (as a warning, since it
+     still types as Bool). A `let`-bound `forall` is flagged too. */
+  let forall_warnings =
+    in_theorem ? [] : [Warning.Exp(ForallOutsideTheorem)];
   let map_m_go = (m, anas, es) => {
     let (pairs, m) =
       map_m2(
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -309,6 +322,14 @@ and uexp_to_info_map =
   let go_pat =
     upat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, ~probe_ids);
   let go_typ = utyp_to_info_map(~ctx, ~ancestors=ancestors_inclusive);
+  /* A theorem's statement, a proposition, and its proof. */
+  let theorem_to_info_map = (stmt: Exp.t, proof: Proof.t, m: Map.t) => {
+    let (stmt_info, stmt_elab, m) =
+      go(~in_theorem=true, ~ana=Atom(Bool) |> Typ.temp, stmt, m);
+    let (proof_elab, m) =
+      proof_to_info_map(~ctx, ~ancestors=ancestors_inclusive, proof, m);
+    (stmt_info, stmt_elab, proof_elab, m);
+  };
   /* Analyze an expression in label position. Adds info for the label
      directly (like TupLabel does for its children) and returns
      the label name if valid. Used by CustomStatics for builtin label args. */
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -841,10 +862,13 @@ and uexp_to_info_map =
             m,
           )
         | Some(ty) when Typ.has_fun_up_to_aliases(ctx, ty) =>
+          /* Values that contain functions can't be compared by evaluation.
+             Inside a theorem the comparison is a proposition, proved by
+             rewriting; elsewhere it is a type error. */
           add(
             ~elab_term=elab_poly,
             ~elab_syn_ty=Atom(Bool) |> Typ.fresh,
-            ~marks=[CompareFun(ty)],
+            ~marks=in_theorem ? [] : [CompareFun(ty)],
             ~co_ctx=co_poly,
             ~probe_targets=probe_targets_poly,
             m,
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -1981,6 +2005,7 @@ and uexp_to_info_map =
         ~elab_term=Forall(p_elab, e_elab) |> rewrap,
         ~elab_syn_ty=Atom(Bool) |> Typ.temp,
         ~marks=[],
+        ~warnings=forall_warnings,
         ~co_ctx=CoCtx.mk(ctx, p.ctx, e.co_ctx),
         ~probe_targets=
           SubexpProbeTargets.union_all([p.probe_targets, e.probe_targets]),
```

</details>

<details open>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -4435,9 +4476,11 @@ let mk =
     (
       ~ana=Typ.temp(Unknown(SynSwitch)),
       ~probe_ids=Id.Map.empty,
+      ~in_theorem=false,
       core: CoreSettings.t,
       ctx,
       exp,
     ) =>
   core.statics
-    ? mk((ana, ctx, exp, probe_ids)) : (Id.Map.empty, Exp.fresh(Tuple([])));
+    ? mk((ana, ctx, exp, probe_ids, in_theorem))
+    : (Id.Map.empty, Exp.fresh(Tuple([])));
```

</details>

<details open>
<summary><code>src/haz3lcore/derived/CachedStatics.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/derived/CachedStatics.re" baseBlob="ff423f6ddbf2680fa64af51eec468b4ef807dbd2" -->

```diff
@@ -112,7 +112,14 @@ let init_from_term =
       ctx,
     );
   let (info_map, elaborated) =
-    Statics.mk(~ana?, ~probe_ids, settings, ctx_init, term);
+    Statics.mk(
+      ~ana?,
+      ~probe_ids,
+      ~in_theorem=is_dynamic_term,
+      settings,
+      ctx_init,
+      term,
+    );
   let error_ids = Statics.Map.error_ids(info_map);
   let warning_ids = Statics.Map.warning_ids(info_map);
   let elaborated =
```

</details>

<details open>
<summary><code>src/language/statics/Warning.re</code> · `ForallOutsideTheorem`, the first expression warning.</summary>

<!-- changetour:hunk file="src/language/statics/Warning.re" summary="`ForallOutsideTheorem`, the first expression warning." baseBlob="cbb6133ba4d06e3d0084787263ffaff783b11746" -->

```diff
@@ -10,11 +10,21 @@ type warning_typ =
   /* A type defined as itself: no value has it. */
   | NonContractive(string);
 
+/* Expression forms that have no evaluation semantics. These are legal
+   propositions, so they are warnings rather than marks: they only mean
+   "this will not run" when written outside a theorem statement or
+   proof. */
+[@deriving (show({with_path: false}), sexp, yojson, eq)]
+type warning_exp =
+  /* `forall` / `forall ... where ...` used as ordinary code. */
+  | ForallOutsideTheorem;
+
 [@deriving (show({with_path: false}), sexp, yojson, eq)]
 type list_item =
   | Pat(warning_pat)
   | TPat(warning_typ)
-  | Typ(warning_typ);
+  | Typ(warning_typ)
+  | Exp(warning_exp);
 
 /* The warnings for binding type alias [name] to [def]. */
 let type_binding = (name, def: Typ.alias_def): list(list_item) =>
```

</details>

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code></summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" baseBlob="88185d55eb6298fedc3612adc544646e95329db8" -->

```diff
@@ -309,6 +309,11 @@ let common_warn_view = (~globals, warning: Warning.list_item): list(Node.t) =>
       code("rec " ++ name),
       text("is defined as itself."),
     ]
+  | Exp(ForallOutsideTheorem) => [
+      text(
+        "Warning: forall is a proposition, not a value; it only runs as part of a theorem statement.",
+      ),
+    ]
   };
 
 /* [warnings] when there are any and warnings are displayed, else [ok]. */
```

</details>

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code></summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" baseBlob="88185d55eb6298fedc3612adc544646e95329db8" -->

```diff
@@ -797,7 +802,7 @@ let exp_mark_err_view =
 
 let exp_view =
     (
-      ~globals,
+      ~globals: Globals.t,
       ~show_type_colon=true,
       cls: Cls.t,
       message: Message.t,
```

</details>

<details open>
<summary><code>src/web/app/inspector/CursorInspector.re</code> · The expression view shows the forall warning in place of the ok message.</summary>

<!-- changetour:hunk file="src/web/app/inspector/CursorInspector.re" summary="The expression view shows the forall warning in place of the ok message." baseBlob="88185d55eb6298fedc3612adc544646e95329db8" -->

```diff
@@ -824,41 +829,47 @@ let exp_view =
   let marks = info.marks;
   switch (marks != []) {
   | false =>
-    switch (message) {
-    | Exp(Default) =>
-      div_ok(
-        common_ok_view(
-          ~globals,
-          ~show_type_colon,
-          ~lifted_ty,
-          ~reordered,
-          ~introduced_labels,
-          ~inferred_label,
-          ~label_sort=info.label_sort,
-          cls,
-          Message.Syn(info.elab_syn_ty),
-        ),
-      )
-    | Exp(AnaDeferralConsistent(ana)) =>
-      div_ok([text("Expecting type"), view_type(~globals, ana)])
-    | Exp(Common(ok)) =>
-      div_ok(
-        common_ok_view(
-          ~globals,
-          ~show_type_colon,
-          ~lifted_ty,
-          ~reordered,
-          ~introduced_labels,
-          ~inferred_label,
-          ~label_sort=info.label_sort,
-          cls,
-          ok,
-        ),
-      )
-    | Pat(_)
-    | TypOk(_)
-    | TPatOk(_) =>
-      failwith("CursorInspector.exp_view: expected Message.Exp(...)")
+    switch (info.warnings) {
+    /* Non-computable forms outside a theorem: warn instead of the ok view. */
+    | [Exp(w), ..._] when globals.settings.core.display_warnings =>
+      div_warn(common_warn_view(~globals, Exp(w)))
+    | _ =>
+      switch (message) {
+      | Exp(Default) =>
+        div_ok(
+          common_ok_view(
+            ~globals,
+            ~show_type_colon,
+            ~lifted_ty,
+            ~reordered,
+            ~introduced_labels,
+            ~inferred_label,
+            ~label_sort=info.label_sort,
+            cls,
+            Message.Syn(info.elab_syn_ty),
+          ),
+        )
+      | Exp(AnaDeferralConsistent(ana)) =>
+        div_ok([text("Expecting type"), view_type(~globals, ana)])
+      | Exp(Common(ok)) =>
+        div_ok(
+          common_ok_view(
+            ~globals,
+            ~show_type_colon,
+            ~lifted_ty,
+            ~reordered,
+            ~introduced_labels,
+            ~inferred_label,
+            ~label_sort=info.label_sort,
+            cls,
+            ok,
+          ),
+        )
+      | Pat(_)
+      | TypOk(_)
+      | TPatOk(_) =>
+        failwith("CursorInspector.exp_view: expected Message.Exp(...)")
+      }
     }
   | true =>
     switch (Mark.highest(marks)) {
```

</details>

<details open>
<summary><code>src/CLI/Diagnostic.re</code></summary>

<!-- changetour:hunk file="src/CLI/Diagnostic.re" baseBlob="0616c30e4845db1d4aef5246c0a861be65ba289f" -->

```diff
@@ -49,6 +49,7 @@ let warning_string = (item: Language.Warning.list_item): string =>
   | TPat(NonContractive(name)) => "type " ++ name ++ " is defined as itself"
   | Typ(NonContractive(name)) =>
     "recursive type rec " ++ name ++ " is defined as itself"
+  | Exp(ForallOutsideTheorem) => "forall outside a theorem has no value"
   };
 
 /* Format a single diagnostic (error or warning) in Rust-style with source
```

</details>

<details>
<summary><code>test/statics/Test_Statics_Noncomputable.re</code> · Statics tests: `forall` and function `==` inside and outside a theorem.</summary>

<!-- changetour:hunk file="test/statics/Test_Statics_Noncomputable.re" summary="Statics tests: `forall` and function `==` inside and outside a theorem." baseBlob="27267e083f0dc8359cac1a349c121baf4a8b59fb" -->

```diff
@@ -0,0 +1,262 @@
+open Alcotest;
+open Test_Statics_Prelude;
+open Language;
+
+/* Non-computable forms: `forall` is a proposition, and `==` / `!=` at a
+   type containing a function has no evaluation semantics. Inside a theorem's statement or proof they are
+   legal; outside they are warnings, not marks. */
+
+let warnings = (map: Statics.Map.t): list(Warning.list_item) =>
+  Id.Map.fold(
+    (_, info: Info.t, acc) => Info.warnings_of(info) @ acc,
+    map,
+    [],
+  );
+
+let is_forall_warning =
+  fun
+  | Warning.Exp(ForallOutsideTheorem) => true
+  | _ => false;
+
+let compare_fun_errors = (map: Statics.Map.t): int =>
+  errors(map)
+  |> List.concat_map(~f=snd)
+  |> List.filter(
+       ~f=
+         fun
+         | Mark.CompareFun(_) => true
+         | _ => false,
+     )
+  |> List.length;
+
+let count = (pred, map) =>
+  List.length(List.filter(~f=pred, warnings(map)));
+
+let expects_warning =
+    (name: string, source: string, pred: Warning.list_item => bool) =>
+  test_case(
+    name,
+    `Quick,
+    () => {
+      let s = statics(parse_exp(source));
+      Alcotest.check(bool, name, true, count(pred, s) > 0);
+    },
+  );
+
+let expects_no_warning =
+    (name: string, source: string, pred: Warning.list_item => bool) =>
+  test_case(
+    name,
+    `Quick,
+    () => {
+      let s = statics(parse_exp(source));
+      Alcotest.check(int, name, 0, count(pred, s));
+    },
+  );
+
+/* --- stepper path -------------------------------------------------
+   A stepper / eval-result editor re-runs statics on an already-evaluated
+   term, which may have come out of a theorem's statement or proof. Those
+   editors pass `is_dynamic_term=true`, which threads through to
+   `Statics.mk(~in_theorem=true, ...)`, so the non-computable warnings must
+   stay quiet there. The cell editor (`is_dynamic_term=false`) keeps warning. */
+
+let statics_stepper = term =>
+  fst(
+    Statics.mk(
+      ~in_theorem=true,
+      CoreSettings.on,
+      Builtins.ctx_init(Some(Int)),
+      term,
+    ),
+  );
+
+let statics_cached_stepper = term => {
+  let s =
+    Haz3lcore.CachedStatics.init_from_term(
+      ~settings=CoreSettings.on,
+      ~is_dynamic_term=true,
+      term,
+    );
+  s.info_map;
+};
+
+let expects_no_warning_via =
+    (
+      statics_of: Exp.t => Statics.Map.t,
+      name: string,
+      source: string,
+      pred: Warning.list_item => bool,
+    ) =>
+  test_case(
+    name,
+    `Quick,
+    () => {
+      let s = statics_of(parse_exp(source));
+      Alcotest.check(int, name, 0, count(pred, s));
+    },
+  );
+
+/* Whether comparing functions is reported as a type error. */
+let expects_compare_fun_via =
+    (
+      statics_of: Exp.t => Statics.Map.t,
+      name: string,
+      source: string,
+      expected: bool,
+    ) =>
+  test_case(
+    name,
+    `Quick,
+    () => {
+      let s = statics_of(parse_exp(source));
+      Alcotest.check(bool, name, expected, compare_fun_errors(s) > 0);
+    },
+  );
+
+/* No expression anywhere in the program carries a mark. */
+let expects_no_errors = (name: string, source: string) =>
+  test_case(
+    name,
+    `Quick,
+    () => {
+      let s = statics(parse_exp(source));
+      let marks = List.map(~f=snd, errors(s));
+      Alcotest.check(
+        list(testable_issue),
+        name,
+        [],
+        List.map(~f=ms => Marks(ms), marks),
+      );
+    },
+  );
+
+let tests = (
+  "Statics.Noncomputable",
+  [
+    /* --- `forall` outside a theorem ---------------------------------- */
+    expects_warning(
+      "bare forall warns",
+      {|forall x -> x == x|},
+      is_forall_warning,
+    ),
+    /* Int `==` is computable: no function-comparison error. */
+    expects_compare_fun_via(
+      statics,
+      "bare forall over Int == is not a function comparison",
+      {|forall x -> x == x|},
+      false,
+    ),
+    expects_no_errors("bare forall is not an error", {|forall x -> x == x|}),
+    expects_warning(
+      "forall in a let body warns",
+      {|let p = forall x -> x == x in p|},
+      is_forall_warning,
+    ),
+    /* --- `forall` inside a theorem ------------------------------------ */
+    expects_no_warning(
+      "forall in a theorem statement is quiet",
+      {|theorem t = forall x -> x == x proof ? in 0|},
+      is_forall_warning,
+    ),
+    expects_no_errors(
+      "forall in a theorem statement is not an error",
+      {|theorem t = forall x -> x == x proof ? in 0|},
+    ),
+    /* The continuation after `in` is ordinary code, so a `forall` there
+       still warns even though it sits inside a `theorem` term. */
+    expects_warning(
+      "forall in the theorem continuation warns",
+      {|theorem t = true proof ? in forall x -> true|},
+      is_forall_warning,
+    ),
+    /* --- function equality outside a theorem -------------------------- */
+    expects_compare_fun_via(
+      statics,
+      "function == outside a theorem is a type error",
+      {|(fun x -> x) == (fun x -> x)|},
+      true,
+    ),
+    /* `!=` shares the DefinedPoly path with `==`. */
+    expects_compare_fun_via(
+      statics,
+      "function != outside a theorem is a type error",
+      {|(fun x -> x) != (fun x -> x)|},
+      true,
+    ),
+    /* --- function equality inside a theorem --------------------------- */
+    expects_no_errors(
+      "function == in a theorem statement is not an error",
+      {|theorem t = (fun x -> x + 1) == (fun x -> 1 + x) proof ? in 0|},
+    ),
+    /* --- nesting ------------------------------------------------------- */
+    /* The inner theorem's own statement is quiet; the program-level
+       `forall` in the outer let-binding still warns. Exactly one warning. */
+    test_case(
+      "nested theorem: only the outer forall warns",
+      `Quick,
+      () => {
+        let src = {|let p = forall x -> x == x in theorem t = forall y -> y == y proof ? in 0|};
+        let s = statics(parse_exp(src));
+        Alcotest.check(int, src, 1, count(is_forall_warning, s));
+      },
+    ),
+    /* --- stepper editors count as inside a theorem -------------------- */
+    expects_no_warning_via(
+      statics_stepper,
+      "stepper: bare forall is quiet",
+      {|forall x -> x == x|},
+      is_forall_warning,
+    ),
+    expects_compare_fun_via(
+      statics_stepper,
+      "stepper: function == is not an error",
+      {|(fun x -> x) == (fun x -> x)|},
+      false,
+    ),
+    expects_compare_fun_via(
+      statics_stepper,
+      "stepper: function != is not an error",
+      {|(fun x -> x) != (fun x -> x)|},
+      false,
+    ),
+    /* Same, through the editor-facing entry point the stepper actually
+       uses (`CachedStatics.init_from_term(~is_dynamic_term=true)`). */
+    expects_no_warning_via(
+      statics_cached_stepper,
+      "stepper (cached): bare forall is quiet",
+      {|forall x -> x == x|},
+      is_forall_warning,
+    ),
+    expects_compare_fun_via(
+      statics_cached_stepper,
+      "stepper (cached): function == is not an error",
+      {|(fun x -> x) == (fun x -> x)|},
+      false,
+    ),
+    /* The memo cache key includes `in_theorem`, so a stepper result must
+       not silence the cell editor for the same term (or vice versa). */
+    test_case(
+      "cell path still warns after the stepper path is cached",
+      `Quick,
+      () => {
+        let src = {|forall x -> x == x|};
+        let e = parse_exp(src);
+        let quiet = statics_stepper(e);
+        Alcotest.check(
+          int,
+          "stepper quiet",
+          0,
+          count(is_forall_warning, quiet),
+        );
+        let loud = statics(e);
+        Alcotest.check(
+          bool,
+          "cell warns",
+          true,
+          count(is_forall_warning, loud) > 0,
+        );
+      },
+    ),
+  ],
+);
```

</details>

`ProofHacks` existed for `proof_object` and the old stepper, and it is deleted with them (the deletion is in Miscellaneous). A few of its pieces are still used: subterm occurrence counting moves to `Occurrence`, which later focus steps also use; `strip_theorems` moves to `ProofSyntax`; and pattern binding moves into `SemanticCtx`. `ProofCtx` loses its type for each rule, which only `proof_of` used.

<details open>
<summary><code>src/language/proof/Occurrence.re</code> · Occurrence.re: the nth occurrence of a subterm, counted in source order.</summary>

<!-- changetour:hunk file="src/language/proof/Occurrence.re" summary="Occurrence.re: the nth occurrence of a subterm, counted in source order." baseBlob="2928ebd612dc9feac5a11a515bb611c36ded684c" -->

```diff
@@ -0,0 +1,128 @@
+open Util;
+
+/* Locating an occurrence of a subterm.
+ *
+ * The nth occurrence of `<exp>` in a term is its nth subterm that equals
+ * `<exp>`, counting left to right in the source and not descending into a
+ * counted match. `index` and `nth` count from 0. */
+
+/* Immediate expression children, in `map_term` order, including those
+ * inside patterns. */
+let children = (e: Exp.t): list(Exp.t) => {
+  let kids = ref([]);
+  let root_id = Exp.rep_id(e);
+  let _: Exp.t =
+    Exp.map_term(
+      ~f_exp=
+        (cont, inner) =>
+          if (Id.equal(Exp.rep_id(inner), root_id)) {
+            cont(inner);
+          } else {
+            kids := [inner, ...kids^];
+            inner;
+          },
+      e,
+    );
+  List.rev(kids^);
+};
+
+/* The subterms of `e` in source order, each before its own subterms, not
+ * descending into a subterm `stop` accepts. `map_term` can't give this
+ * order: OCaml evaluates constructor arguments right to left, so it
+ * visits `b` before `a` in `a + b`. */
+let rec in_source_order = (~stop: Exp.t => bool, e: Exp.t): list(Exp.t) => {
+  let in_pat = (p: Pat.t): list(Exp.t) => {
+    let found = ref([]);
+    let _: Pat.t =
+      Pat.map_term(
+        ~f_exp=
+          (_, e) => {
+            found := [e, ...found^];
+            e;
+          },
+        p,
+      );
+    List.rev(found^);
+  };
+  let kids =
+    switch (Exp.term_of(e)) {
+    | Invalid(_)
+    | EmptyHole
+    | Deferral(_)
+    | Undefined
+    | Atom(_)
+    | Constructor(_)
+    | Label(_)
+    | ExplicitNonlabel
+    | LivelitName(_)
+    | Var(_)
+    | BuiltinFun(_) => []
+    | DynamicErrorHole(a, _)
+    | TypFun(_, a, _)
+    | TyAlias(_, _, a)
+    | Use(_, a)
+    | TypAp(a, _)
+    | Test(a)
+    | Filter(_, a)
+    | Closure(_, a)
+    | Parens(a)
+    | Projector(_, a)
+    | UnOp(_, a)
+    | Asc(a, _) => [a]
+    | TupLabel(a, b)
+    | Dot(a, b)
+    | Ap(_, a, b)
+    | Seq(a, b)
+    | HintedTest(a, b)
+    | Cons(a, b)
+    | ListConcat(a, b)
+    | BinOp(_, a, b)
+    | TupleExtension(a, b) => [a, b]
+    | If(a, b, c) => [a, b, c]
+    | ListLit(es)
+    | Tuple(es) => es
+    | DeferredAp(f, args) => [f, ...args]
+    | Fun(p, body, _, _)
+    | Forall(p, body)
+    | FixF(p, body, _) => in_pat(p) @ [body]
+    | Let(p, def, body) => in_pat(p) @ [def, body]
+    | Match(scrut, rules) => [
+        scrut,
+        ...List.concat_map(
+             ~f=((p, branch)) => in_pat(p) @ [branch],
+             rules,
+           ),
+      ]
+    /* Rare in a goal; their children's order is `map_term`'s. */
+    | MultiHole(_)
+    | DrvQuote(_)
+    | Theorem(_)
+    | Module(_)
+    | ModuleExp(_) => children(e)
+    };
+  stop(e)
+    ? [e] : [e, ...List.concat_map(~f=in_source_order(~stop), kids)];
+};
+
+/* How many subterms equal to `e1` come before the node with `e1`'s id in
+ * `e2`, not counting inside an earlier one. `None` if that id is not in
+ * `e2`. */
+let index = (e1: Exp.t, e2: Exp.t): option(int) => {
+  let is_node = e => Id.equal(Exp.rep_id(e), Exp.rep_id(e1));
+  let is_equal = e => Equality.ignoring_ascriptions.exp(e, e1);
+  let rec count = (n, subterms) =>
+    switch (subterms) {
+    | [] => None
+    | [e, ..._] when is_node(e) => Some(n)
+    | [e, ...rest] => count(is_equal(e) ? n + 1 : n, rest)
+    };
+  count(0, in_source_order(~stop=e => !is_node(e) && is_equal(e), e2));
+};
+
+/* The (n+1)th subterm of `e` that `matches`. */
+let nth_matching = (matches: Exp.t => bool, n: int, e: Exp.t): option(Exp.t) =>
+  List.nth(in_source_order(~stop=matches, e) |> List.filter(~f=matches), n);
+
+/* The (n+1)th occurrence of `e1` in `e2`. */
+let nth = (e1: Exp.t, n: int, e2: Exp.t): option(Exp.t) =>
+  nth_matching(exp => Equality.ignoring_ascriptions.exp(exp, e1), n, e2);
```

</details>

<details open>
<summary><code>src/language/dynamics/stepper/EvaluatorStep.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/stepper/EvaluatorStep.re" baseBlob="9184eb2f0bd00e1a4fc31bb386516dd944d635bb" -->

```diff
@@ -31,7 +31,9 @@ module EvalObj = {
   let persist = (obj: t): persistent => {
     let full_exp = EvalCtx.compose(obj.ctx, obj.d_loc);
     {
-      exp_idx: ProofHacks.exp_idx(obj.d_loc, full_exp),
+      exp_idx:
+        Occurrence.index(obj.d_loc, full_exp)
+        |> OptUtil.get_or_fail("EvaluatorStep.persist: d_loc not found"),
       at_exp: obj.d_loc,
     };
   };
```

</details>

<details open>
<summary><code>src/language/dynamics/stepper/EvaluatorStep.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/stepper/EvaluatorStep.re" baseBlob="9184eb2f0bd00e1a4fc31bb386516dd944d635bb" -->

```diff
@@ -460,7 +462,7 @@ let refresh_step =
     decompose(exp, env)
     |> List.map(~f=should_hide_eval_obj(~settings=settings.evaluation)); // NOTE: should_hide_eval_obj actually changes the eval obj to do filter bookkeeping!!!
   let* desired_id =
-    ProofHacks.nth_exp(step.at_exp, step.exp_idx, exp)
+    Occurrence.nth(step.at_exp, step.exp_idx, exp)
     |> Option.map(~f=IdTagged.ids);
   let* (h, x) =
     List.find(
```

</details>

<details open>
<summary><code>src/language/proof/ProofSyntax.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofSyntax.re" baseBlob="bf6d94c947b69e47d05932fa660d18810db8dbca" -->

```diff
@@ -0,0 +1,16 @@
+/* Small readers and conversions of the syntax proofs are written in. */
+
+// Erasing theorems
+
+let strip_theorems = (exp: Exp.t): Exp.t => {
+  Exp.map_term(
+    ~f_exp=
+      (cont, exp) => {
+        switch (exp |> Exp.term_of) {
+        | Theorem(_, _, _, e2) => cont(e2)
+        | _ => cont(exp)
+        }
+      },
+    exp,
+  );
+};
```

</details>

<details open>
<summary><code>src/web/view/TheoremExerciseMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/TheoremExerciseMode.re" baseBlob="eaec1d768b0f8985350571d4b7070e6b59e5b65a" -->

```diff
@@ -323,7 +320,7 @@ module Update = {
       |> EditorUtil.append_exp(
            _,
            just_prelude_term
-           |> Language.ProofHacks.strip_theorems
+           |> Language.ProofSyntax.strip_theorems
            |> Language.Exp.replace_all_ids,
          )
       |> EditorUtil.append_exp(_, just_theorem_term);
```

</details>

<details open>
<summary><code>src/language/proof/SemanticCtx.re</code> · `SemanticCtx.bind_pattern`, moved from ProofHacks.</summary>

<!-- changetour:hunk file="src/language/proof/SemanticCtx.re" summary="`SemanticCtx.bind_pattern`, moved from ProofHacks." baseBlob="020d86f4141c6c6d6793b6d79b1f82701eca3e32" -->

```diff
@@ -58,10 +58,94 @@ let add_entry_free_name =
   );
 };
 
+/* `ctx` with the variables `dhpat` binds, at their types when `dhpat`
+   has type `ty`. `None` when `dhpat` can't have that type. */
+let bind_pattern = (dhpat: DHPat.t, ty: Typ.t, ctx: Ctx.t): option(Ctx.t) => {
+  open OptUtil.Syntax;
+  let rec dhpat_var_entry =
+          (dhpat: DHPat.t, ty: Typ.t): option(list(Ctx.entry)) => {
+    let ty' = ty;
+    let ty =
+      switch (ty.term) {
+      | TupLabel(_, ty) => ty
+      | _ => ty
+      };
+    switch (dhpat |> Pat.term_of) {
+    | Var(name) =>
+      let entry =
+        Ctx.VarEntry({
+          name,
+          id: Id.invalid,
+          typ: ty,
+          custom_statics: None,
+        });
+      Some([entry]);
+    | Label(name) =>
+      Typ.equal(ty, Label(name) |> Typ.temp) ? Some([]) : None
+    | ExplicitNonlabel =>
+      raise(
+        Failure(
+          "bind_pattern ExplicitNonlabel shouldn't show up since they should only show up in in tuplabels below",
+        ),
+      )
+    | TupLabel({term: ExplicitNonlabel, _}, dhpat) =>
+      dhpat_var_entry(dhpat, ty)
+    | TupLabel(_, dp1) =>
+      switch (ty'.term) {
+      | TupLabel(_, ty2)
+          when
+            LabeledTuple.has_same_labels(
+              DHPat.match_tup_label(dhpat),
+              Typ.match_tup_label(ty'),
+            ) =>
+        dhpat_var_entry(dp1, ty2)
+      | TupLabel(_, _) => None
+      | _ => dhpat_var_entry(dp1, ty)
+      }
+    | Tuple(l1) =>
+      let (l1, ts) =
+        MatchedTyp.prod(ctx, l1, Pat.match_tup_label, ty, (name, b) =>
+          TupLabel(Label(name) |> Pat.fresh, b) |> Pat.fresh
+        );
+      let* l =
+        List.map2_exn(l1, ts, ~f=(dhp, typ) => {dhpat_var_entry(dhp, typ)})
+        |> OptUtil.sequence;
+      Some(List.concat(l));
+    | Cons(dhp1, dhp2) =>
+      let* t = MatchedTyp.list_strict(ctx, ty);
+      let* l1 = dhpat_var_entry(dhp1, t);
+      let* l2 = dhpat_var_entry(dhp2, List(t) |> Typ.temp);
+      Some(l1 @ l2);
+    | ListLit(l) =>
+      let* t = MatchedTyp.list_strict(ctx, ty);
+      let* l =
+        List.map(~f=dhp => {dhpat_var_entry(dhp, t)}, l) |> OptUtil.sequence;
+      Some(List.concat(l));
+    | Ap(f, dhp) =>
+      let* name = Pat.ctr_name(f);
+      let* ctrs = Typ.get_sum_constructors(ctx, ty);
+      let* typ = ConstructorMap.get_entry(name, ctrs);
+      let* typ' = typ;
+      dhpat_var_entry(dhp, typ');
+    | EmptyHole
+    | Wild
+    | Invalid(_)
+    | MultiHole(_) => Some([])
+    | Parens(dhp)
+    | Projector(_, dhp) => dhpat_var_entry(dhp, ty)
+    | Atom(c) =>
+      Typ.equal(ty, Atom(Atom.cls_of_t(c)) |> Typ.temp) ? Some([]) : None
+    | Constructor(_) => Some([]) // TODO: make this stricter
+    | Asc(dhp, ty1) => dhpat_var_entry(dhp, ty1)
+    };
+  };
+  let+ l = dhpat_var_entry(dhpat, ty);
+  List.fold_left(~f=(ctx, entry) => Ctx.extend(ctx, entry), ~init=ctx, l);
+};
+
 let add_from_pattern = ({ctx, env}: t, pattern: Pat.t, pat_typ: Typ.t) => {
   let ctx =
-    ProofHacks.dhpat_extend_ctx(pattern, pat_typ, ctx)
-    |> Option.value(~default=ctx);
+    bind_pattern(pattern, pat_typ, ctx) |> Option.value(~default=ctx);
   let env =
     List.fold_left(
       ~f=Environment.extend,
```

</details>

<details open>
<summary><code>src/language/proof/SemanticCtx.re</code></summary>

<!-- changetour:hunk file="src/language/proof/SemanticCtx.re" baseBlob="020d86f4141c6c6d6793b6d79b1f82701eca3e32" -->

```diff
@@ -77,14 +161,5 @@ let add_from_pattern = ({ctx, env}: t, pattern: Pat.t, pat_typ: Typ.t) => {
   };
 };
 
-let add_hypothesis = (t: t, name: Var.t, hyp: Exp.t): (t, Binding.t) => {
-  add_entry_free_name(
-    t,
-    name,
-    Typ.fresh(ProofOf(hyp)),
-    Some(Exp.fresh(ProofObject(hyp))),
-  );
-};
-
 let get_ctx = (t: t): Ctx.t => t.ctx;
 let get_env = (t: t): Environment.t(Exp.t) => t.env;
```

</details>

<details open>
<summary><code>src/language/proof/ProofCtx.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCtx.re" baseBlob="3668115cccdb0a466e1d2f06ec23450ff3ea60dc" -->

```diff
@@ -4,7 +4,6 @@ open Util;
 type entry = {
   name: string,
   rule: ProofRule.t,
-  typ: Typ.t,
   exp: Exp.t,
   is_captured: bool,
 };
```

</details>

<details open>
<summary><code>src/language/proof/ProofCtx.re</code> · `ProofCtx` drops the rule types and `of_env`, which read `ProofObject`s.</summary>

<!-- changetour:hunk file="src/language/proof/ProofCtx.re" summary="`ProofCtx` drops the rule types and `of_env`, which read `ProofObject`s." baseBlob="3668115cccdb0a466e1d2f06ec23450ff3ea60dc" -->

```diff
@@ -14,48 +13,17 @@ type t = list(entry);
 
 let add_exp = (name: string, exp: Exp.t, ctx: t) => {
   let rule = ProofRule.exp_to_rule(exp);
-  let typ = ProofRule.rule_to_typ(rule);
   [
     {
       name,
       rule,
-      typ,
       exp,
       is_captured: false,
     },
     ...ctx,
   ];
 };
 
-let of_env = (~builtins, ~ctx: Ctx.t, env: Environment.t(Exp.t)) => {
-  let (_, rules) =
-    Environment.to_list(env)
-    |> List.rev
-    |> List.fold(
-         ~f=
-           ((seen_vars, rules), (name, exp)) =>
-             switch (Exp.term_of(exp)) {
-             | Grammar.ProofObject(e) =>
-               let rule = ProofRule.exp_to_rule(e);
-               let typ = ProofRule.rule_to_typ(rule);
-               let coctx =
-                 ProofRule.get_coctx(ctx, Typ.temp(Atom(Bool)), rule);
-               let is_captured = CoCtx.has_any(coctx, seen_vars);
-               let entry = {
-                 name,
-                 rule,
-                 typ,
-                 exp: e,
-                 is_captured,
-               };
-               ([name, ...seen_vars], [entry, ...rules]);
-             | _ => ([name, ...seen_vars], rules)
-             },
-         ~init=([], builtins),
-       );
-  rules;
-};
-
 let lookup_rule = (name: string, ctx: t): option(ProofRule.t) =>
   ctx
   |> List.find(~f=e => String.equal(e.name, name) && !e.is_captured)
```

</details>

<details open>
<summary><code>src/language/proof/ProofRule.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofRule.re" baseBlob="f0fd8e3820b2e375f7d16dae19aa292dfae73c41" -->

```diff
@@ -16,7 +16,7 @@ let rec exp_to_rule = (exp: Exp.t): t =>
   switch (exp |> Exp.strip_wrappers |> Exp.term_of) {
   | Forall(p, e) =>
     let bindings' =
-      ProofHacks.dhpat_extend_ctx(p, Typ.temp(Unknown(Internal)), Ctx.empty)
+      SemanticCtx.bind_pattern(p, Typ.temp(Unknown(Internal)), Ctx.empty)
       |> Option.map(~f=(x: Ctx.t) => x.entries)
       |> OptUtil.get(() => []);
     let {bindings, conclusion} = exp_to_rule(e);
```

</details>

<details open>
<summary><code>src/language/proof/ProofRule.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofRule.re" baseBlob="f0fd8e3820b2e375f7d16dae19aa292dfae73c41" -->

```diff
@@ -76,10 +76,6 @@ let rule_to_exp = (rule: t): Exp.t => {
   );
 };
 
-let rule_to_typ = (rule: t): Typ.t => {
-  rule |> rule_to_exp |> (x => Typ.fresh(ProofOf(x)));
-};
-
 let conclusion_exp = (rule: t): Exp.t =>
   switch (rule.conclusion) {
   | Equality(e1, e2) => Exp.fresh(BinOp(Poly(Equals), e1, e2))
```

</details>

<details open>
<summary><code>test/Test_ProblemCollection.re</code></summary>

<!-- changetour:hunk file="test/Test_ProblemCollection.re" baseBlob="c8045fef7595e19fbeae917df750a082d6095772" -->

```diff
@@ -200,7 +200,7 @@ let nearest_measured_id_invalid = () => {
 
 let nearest_measured_id_inside_fold = () => {
   /* Walk an Exp tree and return the id of the first Int literal matching
-     `n`. Mirrors ProofHacks.find_exp_id. */
+     `n`. Mirrors Exp.find_by_id. */
   module M = {
     exception Found(Language.Exp.t);
   };
```

</details>

<details open>
<summary><code>test/Test_ProblemCollection.re</code></summary>

<!-- changetour:hunk file="test/Test_ProblemCollection.re" baseBlob="c8045fef7595e19fbeae917df750a082d6095772" -->

```diff
@@ -270,7 +270,7 @@ let nearest_measured_id_inside_fold = () => {
   /* Look the resolved id up in the Exp tree and assert the node there
      is a Fold projector. */
   let resolved_exp =
-    switch (Language.ProofHacks.find_exp_id(resolved, exp)) {
+    switch (Language.Exp.find_by_id(resolved, exp)) {
     | Some(e) => e
     | None => fail("resolved id not found in Exp tree")
     };
```

</details>

## Evaluation results without the old stepper

With the old stepper gone, `EvalResult` has no stepper display and no theorem state to save. A saved cell keeps only its editor and is evaluated again when it loads. Saves that still carry a `result` (or, for theorem exercises, a `theorem`) field are accepted and the field is ignored. The theorem exercise loses its score until the next stop.

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -31,13 +30,10 @@ module Model = {
     streaming_state: Calc.saved(option(EvaluatorState.t)),
     pending_eval_ids: list(Id.t),
     display,
-    theorems: Theorems.Model.t,
-  };
-
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent = {
-    stepper: option(StepperView.Model.persistent),
-    theorems: Theorems.Model.persistent,
+    /* Bumped whenever an input of evaluation (elab, settings, targets)
+     * changes. Worker replies carry the generation of their request, and
+     * replies to an older request are refused. */
+    request_gen: int,
   };
 
   let init = {
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · The persist and unpersist functions for the stepper and theorems go.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="The persist and unpersist functions for the stepper and theorems go." baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -52,40 +48,7 @@ module Model = {
     streaming_state: Calc.Pending,
     pending_eval_ids: [],
     display: Evaluation(Calc.Pending),
-    theorems: Theorems.Model.init,
-  };
-
-  let persist = (model: t): persistent => {
-    stepper:
-      switch (model.display) {
-      | Stepper(stepper) => Some(StepperView.Model.persist(stepper))
-      | _ => None
-      },
-    theorems: Theorems.Model.persist(model.theorems),
-  };
-
-  let unpersist = (p: persistent): t => {
-    let theorems = Theorems.Model.unpersist(p.theorems);
-    switch (p.stepper) {
-    | Some(stepper) => {
-        cached_settings: Calc.Pending,
-        elab: Calc.Pending,
-        cached_targets: Calc.Pending,
-        result: Calc.NewValue(ProgramResult.awaiting_worker_ack),
-        dynamics: Calc.Pending,
-        incr_eval: Calc.Pending,
-        predicted_reuse: IncrEval.empty,
-        streaming_outbox: Calc.Pending,
-        streaming_state: Calc.Pending,
-        pending_eval_ids: [],
-        display: Stepper(StepperView.Model.unpersist(stepper)),
-        theorems,
-      }
-    | None => {
-        ...init,
-        theorems,
-      }
-    };
+    request_gen: 0,
   };
 
   let probe_results = (model: t): option(Sample.Map.t) =>
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -138,13 +103,11 @@ module Update = {
 
   [@deriving (show({with_path: false}), sexp, yojson)]
   type t =
-    | ToggleStepper
-    | StepperAction(StepperView.Update.t)
     | EvalEditorAction(CodeSelectable.Update.t)
-    | UpdateResult(ProgramResult.t(ProgramResult.inner))
-    | UpdateStreamingEval(IncrEval.outbox(EvaluatorState.t))
-    | MergeStreamingEval(IncrEval.outbox(EvaluatorState.t))
-    | TheoremsAction(Theorems.Update.t);
+    /* Worker replies carry the generation of the request they answer. */
+    | UpdateResult(int, ProgramResult.t(ProgramResult.inner))
+    | UpdateStreamingEval(int, IncrEval.outbox(EvaluatorState.t))
+    | MergeStreamingEval(int, IncrEval.outbox(EvaluatorState.t));
 
   /* Whether a cell the user can't edit still takes this action: evaluation
      results arrive as these whether or not the cell is editable. Exhaustive on
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · Update arms for the stepper and theorems go.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="Update arms for the stepper and theorems go." baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -154,34 +117,12 @@ module Update = {
     | UpdateResult(_)
     | UpdateStreamingEval(_)
     | MergeStreamingEval(_) => true
-    | ToggleStepper
-    | StepperAction(_)
-    | EvalEditorAction(_)
-    | TheoremsAction(_) => false
+    | EvalEditorAction(_) => false
     };
 
   // Update is meant to make minimal changes to the model, and calculate will do the rest.
   let update = (~settings, action, model: Model.t): Updated.t(Model.t) => {
     switch (action, model) {
-    | (ToggleStepper, {display: Stepper(_), _}) =>
-      {
-        ...model,
-        display: Evaluation(Calc.Pending),
-      }
-      |> Updated.return
-    | (ToggleStepper, {display: Evaluation(_), _}) =>
-      {
-        ...model,
-        display: Stepper(StepperView.Model.init),
-      }
-      |> Updated.return
-    | (StepperAction(a), {display: Stepper(stepper), _}) =>
-      let* stepper = StepperView.Update.update(~settings, a, stepper);
-      {
-        ...model,
-        display: Stepper(stepper),
-      };
-    | (StepperAction(_), _) => model |> Updated.raise_invalid_action
     | (
         EvalEditorAction(a),
         {display: Evaluation(Calculated(Some((exp, editor)))), _},
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -192,14 +133,11 @@ module Update = {
         display: Evaluation(Calculated(Some((exp, editor)))),
       };
     | (EvalEditorAction(_), _) => model |> Updated.raise_invalid_action
-    | (TheoremsAction(action), _) =>
-      let* theorems =
-        Theorems.Update.update(~settings, action, model.theorems);
-      {
-        ...model,
-        theorems,
-      };
-    | (UpdateResult(result), _) =>
+    | (UpdateResult(gen, _), _)
+    | (UpdateStreamingEval(gen, _), _)
+    | (MergeStreamingEval(gen, _), _) when gen != model.request_gen =>
+      model |> Updated.return_quiet
+    | (UpdateResult(_, result), _) =>
       {
         ...model,
         result: Calc.NewValue(result),
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -13,8 +13,7 @@ open Poly;
 module Model = {
   [@deriving (show({with_path: false}), sexp, yojson)]
   type display =
-    | Evaluation(Calc.saved(option((Exp.t, CodeSelectable.Model.t))))
-    | Stepper(StepperView.Model.t);
+    | Evaluation(Calc.saved(option((Exp.t, CodeSelectable.Model.t))));
 
   [@deriving (show({with_path: false}), sexp, yojson)]
   type t = {
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · The stepper display goes from `calculate`.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="The stepper display goes from `calculate`." baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -471,36 +420,8 @@ module Update = {
            )
         |> Calc.save
         |> (x => Model.Evaluation(x));
-      | Stepper(stepper) =>
-        Model.Stepper(
-          StepperView.Update.calculate(
-            ~settings,
-            ~ctx=
-              OldValue(
-                SemanticCtx.of_ctx_and_env(
-                  Builtins.ctx_init(None),
-                  Builtins.closure_env,
-                ),
-              ),
-            elab,
-            stepper,
-          ),
-        )
-      };
-
-    // HACK[Matt]: say that statics is updated iff dynamics is updated
-    let statics: Calc.t('a) =
-      switch (dynamics) {
-      | NewValue(_) => NewValue(statics)
-      | OldValue(_) => OldValue(statics)
       };
 
-    let theorems =
-      Calc.get_value(settings).dynamics
-        ? theorems
-          |> Theorems.Update.calculate(~settings, ~statics, ~dynamics)
-        : theorems;
-
     (
       {
         cached_settings: settings |> Calc.save,
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -524,9 +445,7 @@ module Selection = {
   open Cursor;
   [@deriving (show({with_path: false}), sexp, yojson)]
   type t =
-    | Evaluation(CodeSelectable.Selection.t)
-    | Stepper(StepperView.Focus.t)
-    | Theorems(Theorems.Focus.t);
+    | Evaluation(CodeSelectable.Selection.t);
 
   let get_cursor_info =
       (~inject, ~selection: t, mr: Model.t): cursor(Update.t) =>
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · The stepper's selection goes.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="The stepper's selection goes." baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -539,24 +458,7 @@ module Selection = {
           editor,
         );
       Update.EvalEditorAction(ci);
-    | (Stepper(focus), Stepper(s)) =>
-      let+ ci =
-        StepperView.Focus.get_cursor_info(
-          ~inject=x => inject(Update.StepperAction(x)),
-          ~focus,
-          s,
-        );
-      Update.StepperAction(ci);
     | (Evaluation(_), _) => Cursor.empty
-    | (Stepper(_), _) => Cursor.empty
-    | (Theorems(focus), _) =>
-      let+ ci =
-        Theorems.Focus.get_cursor_info(
-          ~inject=x => inject(Update.TheoremsAction(x)),
-          ~focus,
-          mr.theorems,
-        );
-      Update.TheoremsAction(ci);
     };
 };
 
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -594,7 +496,6 @@ module View = {
         ~signal: event => Ui_effect.t(unit),
         ~inject: Update.t => Ui_effect.t(unit),
         ~selected,
-        ~locked,
         result: ProgramResult.t(ProgramResult.inner),
         editor: option(('a, CodeSelectable.Model.t)),
       ) => {
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -646,16 +547,7 @@ module View = {
             ~attrs=[Attr.classes(["result", result_status_of(result)])],
             Option.to_list(code_view),
           ),
-        ]
-        @ (
-          locked
-            ? []
-            : [
-              Widgets.toggle(~tooltip="Show Stepper", "s", false, _ =>
-                inject(ToggleStepper)
-              ),
-            ]
-        ),
+        ],
       )
     );
   };
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -666,7 +558,6 @@ module View = {
         ~signal,
         ~inject,
         ~selected: option(Selection.t),
-        ~locked,
         model: Model.t,
       ) =>
     switch (model.display) {
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · The stepper's view goes.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="The stepper's view goes." baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -677,26 +568,10 @@ module View = {
           ~signal,
           ~inject,
           ~selected=selected == Some(Evaluation()),
-          ~locked,
           model.result |> Calc.get_value,
           editor |> Calc.get_saved_exc(~print="result editor missing"),
         ),
       ]
-    | Stepper(s) =>
-      StepperView.View.view(
-        ~globals,
-        ~selected=
-          switch (selected) {
-          | Some(Stepper(s)) => Some(s)
-          | _ => None
-          },
-        ~signal=
-          fun
-          | HideStepper => inject(ToggleStepper)
-          | MakeActive(s) => signal(MakeActive(Stepper(s))),
-        ~inject=x => inject(StepperAction(x)),
-        s,
-      )
     };
 
   let test_status_icon_view =
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -746,7 +621,7 @@ module View = {
            | `JustTheorems
            | `Custom(Node.t)
          ]=`EvalResults,
-        ~locked: bool,
+        ~locked as _: bool,
         model: Model.t,
       ) =>
     switch (result_kind) {
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -756,7 +631,7 @@ module View = {
     | `JustTheorems when globals.settings.core.dynamics =>
       let result =
         result_kind == `JustTheorems
-          ? [] : footer(~globals, ~signal, ~inject, ~selected, ~locked, model);
+          ? [] : footer(~globals, ~signal, ~inject, ~selected, model);
       let test_overlay = (editor: Haz3lcore.Editor.t) =>
         switch (Model.test_results(model)) {
         | Some(result) => [
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · The theorem list's view goes until the next stop.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="The theorem list's view goes until the next stop." baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -768,24 +643,7 @@ module View = {
           ]
         | None => []
         };
-      let theorems =
-        result_kind == `NoTheorems
-          ? []
-          : Theorems.View.view(
-              ~globals,
-              ~take_focus=f => signal(MakeActive(Theorems(f))),
-              ~inject=a => inject(TheoremsAction(a)),
-              ~selected=
-                switch (selected) {
-                | Some(Theorems(f)) => Some(f)
-                | _ => None
-                },
-              model.theorems,
-            );
-      let theorems =
-        List.is_empty(theorems)
-          ? [] : [WebUtil.div_c("theorems", theorems)];
-      (result @ theorems, test_overlay);
+      (result, test_overlay);
 
     // Just showing elaboration because evaluation is off:
     | `EvalResults
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -514,7 +435,7 @@ module Update = {
         streaming_state: streaming_state |> Calc.save,
         pending_eval_ids,
         display,
-        theorems,
+        request_gen,
       }: Model.t
     );
   };
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -259,7 +197,7 @@ module Update = {
           streaming_state,
           pending_eval_ids,
           display,
-          theorems,
+          request_gen,
         }: Model.t,
       ) => {
     // Check whether settings / elab / targets have changed
```

</details>

<details open>
<summary><code>src/web/app/editors/cell/CellEditor.re</code> · A saved cell holds only its editor and tolerates an old `result` field.</summary>

<!-- changetour:hunk file="src/web/app/editors/cell/CellEditor.re" summary="A saved cell holds only its editor and tolerates an old `result` field." baseBlob="be7b23ee670cd67129612c268b713e6ab6bec86a" -->

```diff
@@ -22,27 +22,26 @@ module Model = {
     },
     result: EvalResult.Model.init,
   };
+  /* Saved cells may also hold a `result` field (stepper and theorem state),
+     which is ignored: a cell is re-evaluated when it loads. */
   [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent = {
-    editor: CodeEditable.Model.persistent,
-    result: EvalResult.Model.persistent,
-  };
+  [@sexp.allow_extra_fields]
+  [@yojson.allow_extra_fields]
+  type persistent = {editor: CodeEditable.Model.persistent};
 
   let persist = (model: t): persistent => {
     editor: model.editor |> CodeEditable.Model.persist,
-    result: model.result |> EvalResult.Model.persist,
   };
 
-  let unpersist = (~settings as _=?, {editor, result}: persistent): t => {
+  let unpersist = (~settings as _=?, {editor}: persistent): t => {
     editor: CodeEditable.Model.unpersist(editor),
-    result: EvalResult.Model.unpersist(result),
+    result: EvalResult.Model.init,
   };
 
   /* A cell holding a slide's stored source, with an un-run result.
      Slide sources are text-backed zippers (see PersistentZipper). */
   let from_persistent_zipper = (~root, zipper: PersistentZipper.t): persistent => {
     editor: zipper |> Editor.Model.mk_persistent(~root),
-    result: EvalResult.Model.init |> EvalResult.Model.persist,
   };
 
   let to_string = (model: t) => model.editor |> CodeEditable.Model.to_string;
```

</details>

<details open>
<summary><code>src/web/init/Init.re</code></summary>

<!-- changetour:hunk file="src/web/init/Init.re" baseBlob="9bb2216f7873abacf4cc7c2761abc2b4f27efbbb" -->

```diff
@@ -6,7 +6,6 @@ let empty_cell_editor_persistent = (~root): CellEditor.Model.persistent => {
     Zipper.init()
     |> PersistentZipper.persist
     |> Editor.Model.mk_persistent(~root),
-  result: EvalResult.Model.init |> EvalResult.Model.persist,
 };
 
 let documentation_slides: list((string, PersistentZipper.t)) =
```

</details>

<details open>
<summary><code>src/web/init/Init.re</code></summary>

<!-- changetour:hunk file="src/web/init/Init.re" baseBlob="9bb2216f7873abacf4cc7c2761abc2b4f27efbbb" -->

```diff
@@ -27,10 +26,7 @@ let startup: Lazy.t(PersistentData.t) =
       |> List.map(~f=((name, content: PersistentZipper.t)) =>
            (
              name,
-             {
-               editor: content |> Editor.Model.mk_persistent(~root=Exp),
-               result: EvalResult.Model.init |> EvalResult.Model.persist,
-             }: CellEditor.Model.persistent,
+             {editor: content |> Editor.Model.mk_persistent(~root=Exp)}: CellEditor.Model.persistent,
            )
          ),
     ),
```

</details>

<details open>
<summary><code>src/web/view/ScratchMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/ScratchMode.re" baseBlob="8bcb78b598d5d6bbe8c73c8544855000a7881397" -->

```diff
@@ -558,7 +558,6 @@ let integrate_share =
         root: Exp,
         zipper: shared,
       },
-      result: EvalResult.Model.init |> EvalResult.Model.persist,
     };
     let new_sp =
       Scratchpad.mk_code(
```

</details>

<details open>
<summary><code>src/web/view/TheoremExerciseMode.re</code> · A saved theorem exercise holds only its lemmas.</summary>

<!-- changetour:hunk file="src/web/view/TheoremExerciseMode.re" summary="A saved theorem exercise holds only its lemmas." baseBlob="eaec1d768b0f8985350571d4b7070e6b59e5b65a" -->

```diff
@@ -37,15 +37,16 @@ module Model = {
     editing_flags,
   };
 
+  /* Saved exercises may also hold a `theorem` field (the theorem cell's
+     evaluation state), which is ignored: that cell is rebuilt from the
+     spec. */
   [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent = {
-    lemmas: CellEditor.Model.persistent,
-    theorem: EvalResult.Model.persistent,
-  };
+  [@sexp.allow_extra_fields]
+  [@yojson.allow_extra_fields]
+  type persistent = {lemmas: CellEditor.Model.persistent};
 
   let persist = (model: t): persistent => {
     lemmas: model.cells.lemmas |> CellEditor.Model.persist,
-    theorem: model.cells.theorem.result |> EvalResult.Model.persist,
   };
 
   let unpersist =
```

</details>

<details open>
<summary><code>src/web/view/TheoremExerciseMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/TheoremExerciseMode.re" baseBlob="eaec1d768b0f8985350571d4b7070e6b59e5b65a" -->

```diff
@@ -60,12 +61,8 @@ module Model = {
         prelude:
           CellEditor.Model.mk(Editor.Model.mk(spec.prelude, ~root=Exp)),
         lemmas: persistent.lemmas |> CellEditor.Model.unpersist(~settings),
-        theorem: {
-          editor:
-            CellEditor.Model.mk(Editor.Model.mk(spec.theorem, ~root=Exp)).
-              editor,
-          result: persistent.theorem |> EvalResult.Model.unpersist,
-        },
+        theorem:
+          CellEditor.Model.mk(Editor.Model.mk(spec.theorem, ~root=Exp)),
       },
       editing_flags: editing_flags_false,
     };
```

</details>

<details open>
<summary><code>src/web/view/TheoremExerciseMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/TheoremExerciseMode.re" baseBlob="eaec1d768b0f8985350571d4b7070e6b59e5b65a" -->

```diff
@@ -581,14 +578,7 @@ module View = {
         model.cells.theorem,
       );
 
-    let score_view =
-      Grading.score_view(
-        Theorems.Model.get_score(model.cells.theorem.result.theorems)
-        |> Option.value(~default=(Float.nan, Float.nan)),
-      );
-
     [
-      score_view,
       title_view,
       module_name_view,
       prompt_view,
```

</details>

<details>
<summary><code>test/Test_CellEditorPersistence.re</code> · Saved cells with an old `result` field load from both encodings.</summary>

<!-- changetour:hunk file="test/Test_CellEditorPersistence.re" summary="Saved cells with an old `result` field load from both encodings." baseBlob="4e55237f322f0cc8dcf1a6e6fd3a1d846daf5fc3" -->

```diff
@@ -0,0 +1,76 @@
+open Alcotest;
+open Web;
+
+/* A saved cell may carry a `result` field, the stepper and theorem state
+   of its evaluation, which a cell doesn't persist. It loads, with its
+   code, from either encoding. */
+
+/* What a `result` field holds for a cell whose stepper isn't open. */
+let result_sexp =
+  Sexplib.Sexp.of_string("((stepper ()) (theorems ((thm_map ()))))");
+
+let result_yojson =
+  Yojson.Safe.from_string({|{"stepper": null, "theorems": {"thm_map": []}}|});
+
+let with_sexp_field =
+    (name: string, value: Sexplib.Sexp.t, saved: Sexplib.Sexp.t)
+    : Sexplib.Sexp.t =>
+  switch (saved) {
+  | List(fields) => List(fields @ [List([Atom(name), value])])
+  | Atom(_) => fail("a record saves as a list of fields")
+  };
+
+let with_yojson_field =
+    (name: string, value: Yojson.Safe.t, saved: Yojson.Safe.t): Yojson.Safe.t =>
+  switch (saved) {
+  | `Assoc(fields) => `Assoc(fields @ [(name, value)])
+  | _ => fail("a record saves as an object")
+  };
+
+let cell =
+  CellEditor.Model.from_persistent_zipper(
+    ~root=Haz3lcore.Sort.Exp,
+    Haz3lcore.PersistentZipper.of_text("let x = 1 in x"),
+  );
+
+let loads_from_sexp = () => {
+  let saved = CellEditor.Model.sexp_of_persistent(cell);
+  check(
+    string,
+    "the code loads",
+    Sexplib.Sexp.to_string(saved),
+    with_sexp_field("result", result_sexp, saved)
+    |> CellEditor.Model.persistent_of_sexp
+    |> CellEditor.Model.sexp_of_persistent
+    |> Sexplib.Sexp.to_string,
+  );
+};
+
+let loads_from_yojson = () => {
+  let saved = CellEditor.Model.yojson_of_persistent(cell);
+  check(
+    string,
+    "the code loads",
+    Yojson.Safe.to_string(saved),
+    with_yojson_field("result", result_yojson, saved)
+    |> CellEditor.Model.persistent_of_yojson
+    |> CellEditor.Model.yojson_of_persistent
+    |> Yojson.Safe.to_string,
+  );
+};
+
+let tests = (
+  "CellEditorPersistence",
+  [
+    test_case(
+      "a cell saved with its result loads from sexp",
+      `Quick,
+      loads_from_sexp,
+    ),
+    test_case(
+      "a cell saved with its result loads from json",
+      `Quick,
+      loads_from_yojson,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/Test_TheoremExercisePersistence.re</code> · Saved theorem exercises with an old `theorem` field load from both encodings.</summary>

<!-- changetour:hunk file="test/Test_TheoremExercisePersistence.re" summary="Saved theorem exercises with an old `theorem` field load from both encodings." baseBlob="9497627cb940a455062db61e2d268707efb820ab" -->

```diff
@@ -0,0 +1,68 @@
+open Alcotest;
+open Web;
+open Test_CellEditorPersistence;
+
+/* A saved theorem exercise may carry a `theorem` field, the evaluation
+   state of its theorem cell, which is rebuilt from the exercise's spec
+   instead. Its lemmas cell may carry a `result` field too. It loads, with
+   the lemmas, from either encoding. */
+
+let saved: TheoremExerciseMode.Model.persistent = {lemmas: cell};
+
+let loads_from_sexp = () => {
+  let lemmas =
+    with_sexp_field(
+      "result",
+      result_sexp,
+      CellEditor.Model.sexp_of_persistent(cell),
+    );
+  check(
+    string,
+    "the lemmas load",
+    Sexplib.Sexp.to_string(
+      TheoremExerciseMode.Model.sexp_of_persistent(saved),
+    ),
+    List([List([Atom("lemmas"), lemmas])])
+    |> with_sexp_field("theorem", result_sexp)
+    |> TheoremExerciseMode.Model.persistent_of_sexp
+    |> TheoremExerciseMode.Model.sexp_of_persistent
+    |> Sexplib.Sexp.to_string,
+  );
+};
+
+let loads_from_yojson = () => {
+  let lemmas =
+    with_yojson_field(
+      "result",
+      result_yojson,
+      CellEditor.Model.yojson_of_persistent(cell),
+    );
+  check(
+    string,
+    "the lemmas load",
+    Yojson.Safe.to_string(
+      TheoremExerciseMode.Model.yojson_of_persistent(saved),
+    ),
+    `Assoc([("lemmas", lemmas)])
+    |> with_yojson_field("theorem", result_yojson)
+    |> TheoremExerciseMode.Model.persistent_of_yojson
+    |> TheoremExerciseMode.Model.yojson_of_persistent
+    |> Yojson.Safe.to_string,
+  );
+};
+
+let tests = (
+  "TheoremExercisePersistence",
+  [
+    test_case(
+      "a theorem exercise saved with its theorem's result loads from sexp",
+      `Quick,
+      loads_from_sexp,
+    ),
+    test_case(
+      "a theorem exercise saved with its theorem's result loads from json",
+      `Quick,
+      loads_from_yojson,
+    ),
+  ],
+);
```

</details>

Evaluation requests now have generations. `request_gen` goes up whenever the elaboration, settings or targets change. Each worker reply carries the generation of the request it answers, and a reply to an older request is dropped. Without this, a slow reply could overwrite a newer result. Timeouts in the exercise modes are tagged the same way. The `EvalInfo` projection is now built lazily, only when a request is sent.

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -117,6 +80,8 @@ module Model = {
   let pending_eval_ids = (model: t): list(Id.t) =>
     eval_is_pending(model) ? model.pending_eval_ids : [];
 
+  let request_gen = (model: t): int => model.request_gen;
+
   let get_elaboration = (model: t): option(Exp.t) =>
     model.elab |> Calc.get_saved_opt;
 
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · A new request bumps the generation, and the EvalInfo map is built lazily.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="A new request bumps the generation, and the EvalInfo map is built lazily." baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -275,18 +213,25 @@ module Update = {
         cached_targets,
       );
 
+    /* A new request whenever `result` below is recomputed. */
+    let new_request =
+      Calc.is_new(elab) || Calc.is_new(settings) || Calc.is_new(targets);
+    let request_gen = new_request ? request_gen + 1 : request_gen;
+
     /* Previous incremental map, if the last evaluation produced one. Pull
      * from the saved field so it survives intermediate pending states
      * (during which `result` itself is ResultPending). */
     let prev_incr = incr_eval |> Calc.get_saved(IncrEval.empty);
     /* Project statics to the serializable slice the incremental evaluator
      * needs. The raw info_map can't cross postMessage because LivelitCtx
-     * entries contain OCaml closures. */
+     * entries contain OCaml closures. Built only when it is used. */
     let eval_info_map =
-      EvalInfo.of_info_map(
-        ~probe_all=Calc.get_value(settings).probe_all,
-        ~targets=Calc.get_value(targets),
-        statics.info_map,
+      lazy(
+        EvalInfo.of_info_map(
+          ~probe_all=Calc.get_value(settings).probe_all,
+          ~targets=Calc.get_value(targets),
+          statics.info_map,
+        )
       );
     let result =
       result
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -295,6 +240,7 @@ module Update = {
         // TODO[Matt]: We could make this more fine-grained, we only care about one setting
         and.calc settings = settings
         and.calc _ = targets;
+        let eval_info_map = Lazy.force(eval_info_map);
         switch (queue_worker) {
         // Dynamics is off:
         | _ when !settings.dynamics => ProgramResult.awaiting_worker_ack
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -304,6 +250,7 @@ module Update = {
             expr: elab,
             eval_info_map,
             prev: prev_incr,
+            generation: request_gen,
           });
           ProgramResult.awaiting_worker_ack;
         // Using the main thread:
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -313,6 +260,7 @@ module Update = {
               expr: elab,
               eval_info_map,
               prev: prev_incr,
+              generation: request_gen,
             })
           ) {
           | Ok((exp, state)) =>
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -368,7 +316,7 @@ module Update = {
       | (NewValue(ProgramResult.ResultOk(_)), None) =>
         ReusePass.reuse_pass(
           ~prev=prev_incr,
-          ~eval_info=eval_info_map,
+          ~eval_info=Lazy.force(eval_info_map),
           ~env=Builtins.env_init,
           Calc.get_value(elab),
         )
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -403,7 +351,8 @@ module Update = {
         switch (result, streaming_state) {
         | (ProgramResult.ResultPending(_), Some(state)) =>
           Some(dynamics_of_state(state))
-        | (ProgramResult.ResultPending(_), None)
+        | (ProgramResult.ResultPending(_), None) =>
+          dynamics |> Calc.get_saved(None)
         | (ProgramResult.ResultFail(_), _) =>
           dynamics |> Calc.get_saved(None)
         | (ProgramResult.ResultOk({state, _}), _) =>
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -211,7 +149,7 @@ module Update = {
           },
       }
       |> Updated.return_quiet
-    | (UpdateStreamingEval(stream), _) =>
+    | (UpdateStreamingEval(_, stream), _) =>
       /* Worker ReusePlan arrives here (via on_ack). Snapshot it for the
        * frozen debug tint; also seed the streaming outbox / pending worklist. */
       {
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="60cea7dc82d1018983ec48de07710a257bbcb6ac" -->

```diff
@@ -224,7 +162,7 @@ module Update = {
           EvalWorklist.remove_streamed_ids(stream, model.pending_eval_ids),
       }
       |> Updated.return_quiet
-    | (MergeStreamingEval(stream), _) =>
+    | (MergeStreamingEval(_, stream), _) =>
       let current =
         model.streaming_outbox
         |> Calc.get_saved(None)
```

</details>

<details open>
<summary><code>src/web/util/WorkerServer.re</code></summary>

<!-- changetour:hunk file="src/web/util/WorkerServer.re" baseBlob="11f2cd4b32f73d9dbd7494d910bc7d11171ea073" -->

```diff
@@ -10,6 +10,9 @@ module Request = {
     expr: Language.Exp.t,
     eval_info_map: Language.EvalInfo.t,
     prev: Language.EvaluatorState.incr_eval,
+    /* The generation of the EvalResult request this is. The worker
+     * ignores it; EvalRequest tags the replies with it. */
+    generation: int,
   };
   [@deriving (show, sexp, yojson)]
   type batch = list((key, value));
```

</details>

<details open>
<summary><code>src/web/view/EvalRequest.re</code> · Replies are tagged with their request's generation.</summary>

<!-- changetour:hunk file="src/web/view/EvalRequest.re" summary="Replies are tagged with their request's generation." baseBlob="b72725e963b187dad08ced223f1aa2086c97eac2" -->

```diff
@@ -3,14 +3,22 @@
  * callbacks into EvalResult actions. `dispatch` delivers one action to one
  * position; `on_timeout` handles a timed-out batch (exercise modes mark
  * every stitched cell, not just the batch items). */
+
 let request =
     (
       batch: WorkerServer.Request.batch,
       ~pos_of_key: WorkerServer.key => 'pos,
       ~dispatch: ('pos, EvalResult.Update.t) => unit,
       ~on_timeout: WorkerServer.Request.batch => unit,
     )
-    : unit =>
+    : unit => {
+  /* Replies are tagged with the generation of the request they answer, so
+   * EvalResult can refuse replies to a request it has since replaced. */
+  let gen_of_key = key =>
+    switch (List.Assoc.find(batch, key, ~equal=String.equal)) {
+    | Some(v: WorkerServer.Request.value) => v.generation
+    | None => (-1)
+    };
   WorkerClient.request(
     batch,
     ~on_result=
```

</details>

<details open>
<summary><code>src/web/view/EvalRequest.re</code> · Each reply action carries the generation.</summary>

<!-- changetour:hunk file="src/web/view/EvalRequest.re" summary="Each reply action carries the generation." baseBlob="b72725e963b187dad08ced223f1aa2086c97eac2" -->

```diff
@@ -24,18 +32,26 @@ let request =
             })
           | Error(e) => ResultFail(e)
           };
-        dispatch(pos_of_key(key), EvalResult.Update.UpdateResult(result));
+        dispatch(
+          pos_of_key(key),
+          EvalResult.Update.UpdateResult(gen_of_key(key), result),
+        );
       }),
     ~on_timeout,
     ~on_ack=
       List.iter(~f=((key, stream)) =>
         dispatch(
           pos_of_key(key),
           EvalResult.Update.UpdateStreamingEval(
+            gen_of_key(key),
             Language.IncrEval.outbox_of_completed(stream),
           ),
         )
       ),
     ~on_stream=(key, stream) =>
-    dispatch(pos_of_key(key), EvalResult.Update.MergeStreamingEval(stream))
+    dispatch(
+      pos_of_key(key),
+      EvalResult.Update.MergeStreamingEval(gen_of_key(key), stream),
+    )
   );
+};
```

</details>

<details open>
<summary><code>src/web/view/CodeExerciseMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/CodeExerciseMode.re" baseBlob="c1e633406503c6a7cdbee6cf030703533cc86e3f" -->

```diff
@@ -476,6 +476,15 @@ module Update = {
         model.cells,
       );
 
+    /* A timeout fails every cell, tagged with the generation each had when
+     * this batch was enqueued, so a cell that has re-requested since
+     * ignores it. */
+    let timeout_gens =
+      CodeExercise.map_stitched(
+        (_, cell: CellEditor.Model.t) =>
+          EvalResult.Model.request_gen(cell.result),
+        cells,
+      );
     EvalRequest.request(
       worker_request^,
       ~pos_of_key=CodeExercise.pos_of_key,
```

</details>

<details open>
<summary><code>src/web/view/CodeExerciseMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/CodeExerciseMode.re" baseBlob="c1e633406503c6a7cdbee6cf030703533cc86e3f" -->

```diff
@@ -486,14 +495,14 @@ module Update = {
         _ =>
           ignore(
             CodeExercise.map_stitched(
-              (pos, _) =>
+              (pos, gen) =>
                 schedule_action(
                   Editor(
                     pos,
-                    ResultAction(UpdateResult(ResultFail(Timeout))),
+                    ResultAction(UpdateResult(gen, ResultFail(Timeout))),
                   ),
                 ),
-              model.cells,
+              timeout_gens,
             ),
           ),
     );
```

</details>

<details open>
<summary><code>src/web/view/DerivationExerciseMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/DerivationExerciseMode.re" baseBlob="322a9c1a39dbd869588c530c6eddfeb2a94f58bb" -->

```diff
@@ -418,6 +418,15 @@ module Update = {
         stitched_elabs,
       );
 
+    /* A timeout fails every cell, tagged with the generation each had when
+     * this batch was enqueued, so a cell that has re-requested since
+     * ignores it. */
+    let timeout_gens =
+      DerivationExercise.map_stitched(
+        (_, cell: CellEditor.Model.t) =>
+          EvalResult.Model.request_gen(cell.result),
+        cells,
+      );
     EvalRequest.request(
       worker_request^,
       ~pos_of_key=DerivationExercise.pos_of_key,
```

</details>

<details open>
<summary><code>src/web/view/DerivationExerciseMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/DerivationExerciseMode.re" baseBlob="322a9c1a39dbd869588c530c6eddfeb2a94f58bb" -->

```diff
@@ -428,14 +437,14 @@ module Update = {
         _ =>
           ignore(
             DerivationExercise.map_stitched(
-              (pos, _) =>
+              (pos, gen) =>
                 schedule_action(
                   Editor(
                     pos,
-                    ResultAction(UpdateResult(ResultFail(Timeout))),
+                    ResultAction(UpdateResult(gen, ResultFail(Timeout))),
                   ),
                 ),
-              model.cells,
+              timeout_gens,
             ),
           ),
     );
```

</details>

<details open>
<summary><code>src/web/view/TutorialMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/TutorialMode.re" baseBlob="7481d07b6775f3e052bc4cfba94b0a329de7c126" -->

```diff
@@ -257,6 +257,15 @@ module Update = {
         stitched_elabs,
         model.cells,
       );
+    /* A timeout fails every cell, tagged with the generation each had when
+     * this batch was enqueued, so a cell that has re-requested since
+     * ignores it. */
+    let timeout_gens =
+      Tutorial.map_stitched(
+        (_, cell: CellEditor.Model.t) =>
+          EvalResult.Model.request_gen(cell.result),
+        cells,
+      );
     EvalRequest.request(
       worker_request^,
       ~pos_of_key=Tutorial.pos_of_key,
```

</details>

<details open>
<summary><code>src/web/view/TutorialMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/TutorialMode.re" baseBlob="7481d07b6775f3e052bc4cfba94b0a329de7c126" -->

```diff
@@ -267,14 +276,14 @@ module Update = {
         _ =>
           ignore(
             Tutorial.map_stitched(
-              (pos, _) =>
+              (pos, gen) =>
                 schedule_action(
                   Editor(
                     pos,
-                    ResultAction(UpdateResult(ResultFail(Timeout))),
+                    ResultAction(UpdateResult(gen, ResultFail(Timeout))),
                   ),
                 ),
-              model.cells,
+              timeout_gens,
             ),
           ),
     );
```

</details>

<details open>
<summary><code>src/web/view/ConfigurationMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/ConfigurationMode.re" baseBlob="7de226a154902b2ead97cae8874c48ad60498429" -->

```diff
@@ -397,7 +397,9 @@ module Update = {
     switch (action) {
     | CellAction(a) =>
       switch (a) {
-      | CellEditor.Update.ResultAction(UpdateResult(ResultOk({result, _}))) =>
+      | CellEditor.Update.ResultAction(
+          UpdateResult(_, ResultOk({result, _})),
+        ) =>
         let (config_type, _) = Model.get_current_config(model);
         perform_side_effect(~schedule_global, model, config_type, result);
       // Continue with normal cell update
```

</details>

<details open>
<summary><code>src/web/view/ConfigurationMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/ConfigurationMode.re" baseBlob="7de226a154902b2ead97cae8874c48ad60498429" -->

```diff
@@ -498,8 +500,8 @@ module Update = {
       ~pos_of_key=key => key,
       ~dispatch,
       ~on_timeout=
-        List.iter(~f=((key, _)) =>
-          dispatch(key, UpdateResult(ResultFail(Timeout)))
+        List.iter(~f=((key, v: WorkerServer.Request.value)) =>
+          dispatch(key, UpdateResult(v.generation, ResultFail(Timeout)))
         ),
     );
     let model = {
```

</details>

<details open>
<summary><code>src/web/view/DerivationExerciseMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/DerivationExerciseMode.re" baseBlob="322a9c1a39dbd869588c530c6eddfeb2a94f58bb" -->

```diff
@@ -328,7 +328,7 @@ module Update = {
         };
       | None => Updated.return_quiet(model)
       }
-    | Editor(pos, ResultAction(UpdateResult(_)) as action) =>
+    | Editor(pos, ResultAction(UpdateResult(_, _)) as action) =>
       let cell = DerivationExercise.get_stitched(pos, model.cells);
       let* new_cell = CellEditor.Update.update(~settings, action, cell);
       {
```

</details>

<details open>
<summary><code>src/web/view/ScratchMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/ScratchMode.re" baseBlob="8bcb78b598d5d6bbe8c73c8544855000a7881397" -->

```diff
@@ -1040,8 +1039,8 @@ module Update = {
         ~pos_of_key=key => key,
         ~dispatch,
         ~on_timeout=
-          List.iter(~f=((key, _)) =>
-            dispatch(key, UpdateResult(ResultFail(Timeout)))
+          List.iter(~f=((key, v: WorkerServer.Request.value)) =>
+            dispatch(key, UpdateResult(v.generation, ResultFail(Timeout)))
           ),
       );
       let new_sp =
```

</details>

<details open>
<summary><code>src/web/view/TheoremExerciseMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/TheoremExerciseMode.re" baseBlob="eaec1d768b0f8985350571d4b7070e6b59e5b65a" -->

```diff
@@ -388,8 +385,8 @@ module Update = {
       ~pos_of_key=key => key,
       ~dispatch,
       ~on_timeout=
-        List.iter(~f=((key, _)) =>
-          dispatch(key, UpdateResult(ResultFail(Timeout)))
+        List.iter(~f=((key, v: WorkerServer.Request.value)) =>
+          dispatch(key, UpdateResult(v.generation, ResultFail(Timeout)))
         ),
     );
 
```

</details>

<details open>
<summary><code>test/Test_ConfigurationMode.re</code></summary>

<!-- changetour:hunk file="test/Test_ConfigurationMode.re" baseBlob="cfede300a90308f1efdbd6fe411ae98f36510f9f" -->

```diff
@@ -215,6 +215,7 @@ let evaluated = (result: Language.Exp.t): Web.EvalResult.Model.t => {
     Web.EvalResult.Update.update(
       ~settings=Web.Settings.Model.init,
       UpdateResult(
+        Web.EvalResult.Model.request_gen(Web.EvalResult.Model.init),
         ResultOk({
           result,
           state: Language.EvaluatorState.empty,
```

</details>

<details open>
<summary><code>test/Test_WorkerServer.re</code></summary>

<!-- changetour:hunk file="test/Test_WorkerServer.re" baseBlob="418f45deb0a1d93a160291b10a5aaef7edac2ede" -->

```diff
@@ -164,6 +164,7 @@ let request =
       eval_info_map:
         Test_Evaluator_Incremental.eval_info_of_statics(info_map),
       prev,
+      generation: 0,
     },
   );
 };
```

</details>

## Miscellaneous <!-- collapsed -->

Switch arms dropped for `ProofObject` and `ProofOf`, and arms added for `InfoProof` and the four-child `Theorem`. Also the `~f_proof` threading through TermBase's `map_term`s, `Calc.map`, test registrations, and the deleted files: the old stepper's views and CSS, `Theorems.re`, `StepperEditor.re`, `ProofHacks.re` and their tests.

<details>
<summary><code>src/haz3lcore/CompositionCore/HighLevelNodeMap.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/CompositionCore/HighLevelNodeMap.re" baseBlob="1195367fa2057fd07bf9ebf8d2c2d36f1aa0f0a3" -->

```diff
@@ -101,8 +101,7 @@ module Utils = {
     | LivelitName(_)
     | TyAlias(_)
     | ExplicitNonlabel
-    | Theorem(_, _, _)
-    | ProofObject(_)
+    | Theorem(_, _, _, _)
     | Forall(_, _)
     | Projector(_, _)
     | Var(_)
```

</details>

<details>
<summary><code>src/haz3lcore/CompositionCore/prompt_factory/HazelSyntaxNotes.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/CompositionCore/prompt_factory/HazelSyntaxNotes.re" baseBlob="d09c087b9e119d2bdcf42fdca7ed5f531042ed5a" -->

```diff
@@ -18,7 +18,7 @@ let self = [
   "10. **Comments**: `# text #`. MUST have BOTH opening AND closing `#`. Cannot span multiple lines.",
   "11. **No dot-accessor** on plain tuples — use destructuring: `let (a, b) = tuple in ...`. Labeled-tuple/module fields DO use `.` (see Modules).",
   "12. **FORBIDDEN keywords**: `rec`, `switch`, `match`, `with`, `of`. NEVER use them.",
-  "13. **Reserved words** — these lex as keyword forms and can NEVER be variable/function names (e.g. `eval` becomes the eval-filter keyword and misparses): `case`, `debug`, `eval`, `fix`, `forall`, `fun`, `hide`, `hint`, `if`, `in`, `let`, `module`, `pause`, `test`, `theorem`, `type`, `typfun`, `use` (also `proof_object` and the `of_*` prover forms). Common traps: `eval`, `test` — name things `evaluate`, `run_tests`, etc. `true`/`false`/`undefined`/`_` are literals/wildcard, equally unusable. `rec` and `poly` are reserved only in TYPE positions (recursive/polymorphic types — there is no let-rec). Proof-syntax delimiters (`val`, `valid`, `consistent`, `matched_*`) and trailing delimiters (`end`, `then`, `else`, `with`) DO parse as ordinary names, but avoid them for clarity.",
+  "13. **Reserved words** — these lex as keyword forms and can NEVER be variable/function names (e.g. `eval` becomes the eval-filter keyword and misparses): `case`, `debug`, `eval`, `fix`, `forall`, `fun`, `hide`, `hint`, `if`, `in`, `let`, `module`, `pause`, `test`, `theorem`, `type`, `typfun`, `use` (also the `of_*` prover forms). Common traps: `eval`, `test` — name things `evaluate`, `run_tests`, etc. `true`/`false`/`undefined`/`_` are literals/wildcard, equally unusable. `rec` and `poly` are reserved only in TYPE positions (recursive/polymorphic types — there is no let-rec). Proof-syntax delimiters (`val`, `valid`, `consistent`, `matched_*`) and trailing delimiters (`end`, `then`, `else`, `with`) DO parse as ordinary names, but avoid them for clarity.",
   "14. **No modulo operator** `%`. Use the `int_mod(a, b)` builtin instead.",
   "15. **Modules**: `{ let x = 1; let y = 2 }` — curly braces, semicolon-separated items. Use `module M = { ... }` for capitalized names.",
   "",
```

</details>

<details>
<summary><code>src/haz3lcore/TyDi/ErrorPrint.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/TyDi/ErrorPrint.re" baseBlob="3c71d961dba40aa74971f9af51e5dba86e765ad0" -->

```diff
@@ -267,6 +267,7 @@ let term_string_of: Info.t => string =
   | InfoMod({user_term, _}) => Print.term(Mod(user_term))
   | InfoSig({user_term, _}) => Print.term(Sig(user_term))
   | InfoMPat({user_term, _}) => Print.term(MPat(user_term))
+  | InfoProof({user_term, _}) => Print.term(Proof(user_term))
   | Secondary(_) => failwith("ChatLSP: term_string_of: Secondary");
 
 let all = (info_map: Statics.Map.t): list(string) => {
```

</details>

<details>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" baseBlob="8f709a913bd245871485ca1ffc381857f70c48ca" -->

```diff
@@ -872,8 +873,6 @@ and exp_term: unsorted => (Exp.term, list(Id.t)) = {
         | term => ret(ListLit([term]))
         }
       | (F(Compound(Test)), [Exp(test)]) => ret(Test(test))
-      | (F(Compound(ProofObject)), [Exp(proof)]) =>
-        ret(ProofObject(proof))
       | (F(Compound(HintedTest)), [Exp(hint), Exp(test)]) =>
         ret(HintedTest(test, hint))
       | (F(Compound(Case)), [Rul({term, annotation: {ids, _}})]) =>
```

</details>

<details>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" baseBlob="8f709a913bd245871485ca1ffc381857f70c48ca" -->

```diff
@@ -1417,7 +1416,6 @@ and typ_term: unsorted => (Typ.term, list(Id.t)) = {
         | (_, (F(Tok(t)), [])) when Token.is_empty_module(t) => Sig([])
         | (Some(term), _) => term
         | (_, (F(Tok("_")), [])) => ExplicitNonlabel
-        | (_, (F(Compound(ProofOf)), [Exp(exp)])) => ProofOf(exp)
         | (_, (F(Tok(t)), [])) when Token.is_typ_var(t) => Var(t)
         | (_, (F(Tok(t)), [])) when Token.is_quoted_label(t) =>
           set_lexeme(t);
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -267,7 +267,6 @@ let rec external_precedence = (exp: Exp.t): Precedence.t => {
   | ListLit(_)
   | Test(_)
   | HintedTest(_)
-  | ProofObject(_)
   | Match(_) => Precedence.max
 
   | Asc(_) => Precedence.asc
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -351,7 +350,6 @@ let external_precedence_typ = (tp: Typ.t) =>
   // Same goes for forms which are already surrounded
   | Parens(_)
   | Projector(_)
-  | ProofOf(_)
   | List(_) => Precedence.max
 
   // Other forms
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -947,12 +967,6 @@ and parenthesize_typ =
       parenthesize_typ(t) |> paren_typ_assoc_at(Precedence.type_binder),
     )
     |> rewrap
-  | ProofOf(e) =>
-    ProofOf(
-      parenthesize(~parenthesization, ~show_ascriptions, ~show_filters, e)
-      |> paren_at(Precedence.min),
-    )
-    |> rewrap
   | Arrow(t1, t2) =>
     Arrow(
       parenthesize_typ(t1) |> paren_typ_at(Precedence.type_arrow),
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="57c16d0fb92450c6d83b7e0ee9f8ba262f2d5f44" -->

```diff
@@ -3095,10 +3135,6 @@ and typ_to_pretty = (~settings: Settings.t, typ: Typ.t): pretty => {
     let+ tp = tpat_to_pretty(~settings: Settings.t, tp)
     and+ t = go(t);
     wrap(typ, [mk_form(Poly, id, [tp])] @ t);
-  | ProofOf(e) =>
-    let id = typ |> Typ.rep_id;
-    let+ e = exp_to_pretty(~settings, e);
-    wrap(typ, [mk_form(ProofOf, id, [e])]);
   | Arrow(t1, t2) =>
     let id = typ |> Typ.rep_id;
     let+ t1 = go(t1)
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/PadIds.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/PadIds.re" baseBlob="f0b4ae3b1337c3125f9e9138476e2b6901cfb234" -->

```diff
@@ -145,7 +145,6 @@ let rec pad_variant_anns = (ty: Typ.t): Typ.t => {
     | Label(_)
     | ExplicitNonlabel
     | Var(_)
-    | ProofOf(_)
     | Sig(_) => ty.term
     };
   {
```

</details>

<details>
<summary><code>src/language/dynamics/DHExp.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/DHExp.re" baseBlob="a5952d99eda3a964685793c507769c64f393b76a" -->

```diff
@@ -90,7 +90,6 @@ let ty_subst = (s: Typ.t, tpat: TPat.t, exp: t): t => {
           | Seq(_)
           | Let(_)
           | Theorem(_)
-          | ProofObject(_)
           | Forall(_)
           | Ap(_)
           | BuiltinFun(_)
```

</details>

<details>
<summary><code>src/language/dynamics/DHExp.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/DHExp.re" baseBlob="a5952d99eda3a964685793c507769c64f393b76a" -->

```diff
@@ -143,7 +142,6 @@ let rec ty_comparable = (d1, d2) => {
   | (Var(_), _)
   | (Let(_), _)
   | (Theorem(_), _)
-  | (ProofObject(_), _)
   | (Forall(_), _)
   | (FixF(_), _)
   | (TyAlias(_), _)
```

</details>

<details>
<summary><code>src/language/dynamics/DHExp.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/DHExp.re" baseBlob="a5952d99eda3a964685793c507769c64f393b76a" -->

```diff
@@ -248,7 +246,6 @@ let rec poly_equal = (d1, d2): option(bool) => {
   | (Var(_), _)
   | (Let(_), _)
   | (Theorem(_), _)
-  | (ProofObject(_), _)
   | (Forall(_), _)
   | (FixF(_), _)
   | (TyAlias(_), _)
```

</details>

<details>
<summary><code>src/language/dynamics/Substitution.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/Substitution.re" baseBlob="02bb82a0e4401e4e6495aae62a64a6fa392100e7" -->

```diff
@@ -112,7 +112,6 @@ let rec in_exp = (env: Environment.t(Exp.t), exp: Exp.t) =>
         | BuiltinFun(_)
         | Asc(_)
         | LivelitName(_)
-        | ProofObject(_)
         | Undefined
         | Module(_)
         | ModuleExp(_) => cont(e)
```

</details>

<details>
<summary><code>src/language/dynamics/Substitution.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/Substitution.re" baseBlob="02bb82a0e4401e4e6495aae62a64a6fa392100e7" -->

```diff
@@ -124,7 +123,7 @@ let rec in_exp = (env: Environment.t(Exp.t), exp: Exp.t) =>
 // Updates a pattern to avoid variable capture
 and in_pat =
     (
-      env_outer: Environment.t(Exp.t), // The environment outside the binding form, used in ProofOfs
+      env_outer: Environment.t(Exp.t), // The environment outside the binding form
       env_acc: Environment.t(Exp.t), // The environment being built up to avoid capture
       p: Pat.t,
     )
```

</details>

<details>
<summary><code>src/language/dynamics/Substitution.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/Substitution.re" baseBlob="02bb82a0e4401e4e6495aae62a64a6fa392100e7" -->

```diff
@@ -231,7 +230,6 @@ and in_typ = (env: Environment.t(Exp.t), typ: Typ.t) =>
         | Poly(_, _)
         | ProdProjection(_, _)
         | ProdExtension(_, _)
-        | ProofOf(_)
         | Sig(_)
         | DrvQuoteTy(_) => cont(t)
         };
```

</details>

<details>
<summary><code>src/language/dynamics/stepper/EvalCtx.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/stepper/EvalCtx.re" baseBlob="fd680318a27db66d54968334aeddc175643ea21d" -->

```diff
@@ -8,7 +8,7 @@ type term =
   | Seq2(DHExp.t, t)
   | Let1(Pat.t, t, DHExp.t)
   | Let2(Pat.t, DHExp.t, t)
-  | Theorem(Pat.t, DHExp.t, t)
+  | Theorem(Pat.t, DHExp.t, Proof.t, t)
   | Fun(Pat.t, t, option(Typ.t), option(Var.t))
   | FixF(Pat.t, t, option(Environment.t(Exp.t)))
   | TypAp(t, Typ.t)
```

</details>

<details>
<summary><code>src/language/dynamics/stepper/EvalCtx.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/stepper/EvalCtx.re" baseBlob="fd680318a27db66d54968334aeddc175643ea21d" -->

```diff
@@ -152,9 +152,9 @@ let rec compose = (ctx: t, d: DHExp.t): DHExp.t => {
     | Let2(dp, d1, ctx) =>
       let d = compose(ctx, d);
       Let(dp, d1, d) |> wrap;
-    | Theorem(dp, d1, ctx) =>
+    | Theorem(dp, d1, pf, ctx) =>
       let d = compose(ctx, d);
-      Theorem(dp, d1, d) |> wrap;
+      Theorem(dp, d1, pf, d) |> wrap;
     | Fun(dp, ctx, typ, v) =>
       let d = compose(ctx, d);
       Fun(dp, d, typ, v) |> wrap;
```

</details>

<details>
<summary><code>src/language/dynamics/stepper/EvaluatorStep.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/stepper/EvaluatorStep.re" baseBlob="9184eb2f0bd00e1a4fc31bb386516dd944d635bb" -->

```diff
@@ -95,9 +97,9 @@ let rec matches =
       | Let2(d1, d2, ctx) =>
         let+ ctx = matches(env, flt, ctx, exp, act, idx);
         Let2(d1, d2, ctx) |> rewrap;
-      | Theorem(dp, d1, ctx) =>
+      | Theorem(dp, d1, pf, ctx) =>
         let+ ctx = matches(env, flt, ctx, exp, act, idx);
-        Theorem(dp, d1, ctx) |> rewrap;
+        Theorem(dp, d1, pf, ctx) |> rewrap;
       | Fun(dp, ctx, ty, name) =>
         // TODO: Should this env include the bound variables?
         let+ ctx = matches(env, flt, ctx, exp, act, idx);
```

</details>

<details>
<summary><code>src/language/dynamics/transition/Ascriptions.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/transition/Ascriptions.re" baseBlob="1bce1c763d4f322227c6dd25a4951da36fcbc250" -->

```diff
@@ -203,10 +203,6 @@ let rec transition = (~recursive=false, d: DHExp.t): option(DHExp.t) => {
     | (Constructor(_, Some(Some(t))), t')
         when unrolled_consistent(t, t' |> Typ.temp) =>
       Some(e)
-    | (ProofObject(e1), ProofOf(e2)) when Exp.fast_equal(e1, e2) =>
-      Some(
-        IdTagged.fast_copy(DHExp.rep_id(e), ProofObject(e1) |> DHExp.fresh),
-      )
     | (Test(_), Prod([])) => Some(e)
     // These are non-value cases we're handling to process ascriptions as early as possible
     | (BinOp(bin_op, _, _), _) =>
```

</details>

<details>
<summary><code>src/language/dynamics/transition/Ascriptions.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/transition/Ascriptions.re" baseBlob="1bce1c763d4f322227c6dd25a4951da36fcbc250" -->

```diff
@@ -314,7 +310,6 @@ let rec transition = (~recursive=false, d: DHExp.t): option(DHExp.t) => {
     | (Test(_), _)
     | (HintedTest(_), _)
     | (Cons(_), _)
-    | (ProofObject(_), _)
     | (Constructor(_), _)
     | (Module(_), _)
     | (ModuleExp(_), _) => None
```

</details>

<details>
<summary><code>src/language/dynamics/transition/Transition.re</code> · Transition drops `ProofObject`.</summary>

<!-- changetour:hunk file="src/language/dynamics/transition/Transition.re" summary="Transition drops `ProofObject`." baseBlob="1d23c76e7afcc7f89e2d27463277277a4ff03550" -->

```diff
@@ -582,21 +583,6 @@ module Transition = (EV: EV_MODE) => {
     | Theorem(_) =>
       let. _ = otherwise(env, d);
       Indet;
-    | ProofObject(e) =>
-      let. _ = otherwise(env, d);
-      let e' = Substitution.in_exp(env, e);
-      switch (mode) {
-      | `Substitution => Value
-      | `Environment =>
-        Step({
-          expr: d,
-          side_effects: [
-            RecordTheorem(DHExp.rep_id(d), "<anon theorem>", env, e'),
-          ],
-          kind: RecordTheorem,
-          is_value: true,
-        })
-      };
     // Note[Matt]: we could make this spin, but for now it's indet
     | Forall(_) =>
       let. _ = otherwise(env, d);
```

</details>

<details>
<summary><code>src/language/dynamics/transition/Unboxing.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/transition/Unboxing.re" baseBlob="e0da1dba0d3b93a1c9cffbd62d1d7fd2a72e23a5" -->

```diff
@@ -75,9 +75,6 @@ let rec unbox: type a. (unbox_request(a), DHExp.t) => unboxed(a) =
     | (_, Constructor(c, _)) when String.is_prefix(c, ~prefix="$") =>
       IndetMatch
 
-    /* proofs can also have any type, but are indet */
-    | (_, ProofObject(_)) => IndetMatch
-
     /* TupLabels can be anything except for tuplabels with unmatching labels */
     | (TupLabel(tuplabel), TupLabel(_, e)) =>
       if (Option.equal(
```

</details>

<details>
<summary><code>src/language/grammar/FormId.re</code></summary>

<!-- changetour:hunk file="src/language/grammar/FormId.re" baseBlob="dc3a3c2e5d0a19d30d8cedd5630f58b13c2462bc" -->

```diff
@@ -94,8 +94,6 @@ type family =
   | ApExpTyp
   | Case
   | Test
-  | ProofOf
-  | ProofObject
   | HintedTest
   | Fun
   | Fix
```

</details>

<details>
<summary><code>src/language/grammar/FormId.re</code></summary>

<!-- changetour:hunk file="src/language/grammar/FormId.re" baseBlob="dc3a3c2e5d0a19d30d8cedd5630f58b13c2462bc" -->

```diff
@@ -211,8 +209,6 @@ let label_of_family: family => Label.t =
   | ApExpTyp => ["@<", ">"]
   | Case => ["case", "end"]
   | Test => ["test", "end"]
-  | ProofOf => ["proof_of", "end"]
-  | ProofObject => ["proof_object", "end"]
   | HintedTest => ["hint", "test", "end"]
   | Fun => ["fun", "->"]
   | Fix => ["fix", "->"]
```

</details>

<details>
<summary><code>src/language/proof/MatchExp.re</code></summary>

<!-- changetour:hunk file="src/language/proof/MatchExp.re" baseBlob="41849f98ed65234c19f7a1833c57f3839b7afd80" -->

```diff
@@ -158,13 +158,11 @@ let rec match_exp =
     let* ctx = match_exp(alphas, ctx, d1, d2);
     match_exp(alphas' @ alphas, ctx, e1, e2);
   | (Let(_, _, _), _) => None
-  | (Theorem(p1, e3, e1), Theorem(p2, e4, e2)) =>
+  | (Theorem(p1, e3, _pf1, e1), Theorem(p2, e4, _pf2, e2)) =>
     let* alphas' = match_pat(p1, p2);
     let* ctx = match_exp(alphas, ctx, e3, e4);
     match_exp(alphas' @ alphas, ctx, e1, e2);
   | (Theorem(_), _) => None
-  | (ProofObject(e1), ProofObject(e2)) => match_exp(alphas, ctx, e1, e2)
-  | (ProofObject(_), _) => None
   | (FixF(p1, e1, _), FixF(p2, e2, _)) =>
     let* alphas' = match_pat(p1, p2);
     match_exp(alphas' @ alphas, ctx, e1, e2);
```

</details>

<details>
<summary><code>src/language/proof/ProofHacks.re</code> · ProofHacks.re is deleted.</summary>

<!-- changetour:hunk file="src/language/proof/ProofHacks.re" summary="ProofHacks.re is deleted." baseBlob="a5cfe1abb59179c3d10967e1bffa8c3239a4f2ef" -->

```diff
@@ -1,590 +0,0 @@
-open Util;
-open OptUtil.Syntax;
-
-exception Found(Exp.t);
-
-// Find a subexpression by id (delegates to Exp.find_by_id)
-let find_exp_id = Exp.find_by_id;
-
-// Given an expression e1 that appears in e2, count how many
-// times e1 appears with a different id before e1 in e2.
-let exp_idx = (e1: Exp.t, e2: Exp.t) => {
-  let n = ref(0);
-  switch (
-    Exp.map_term(
-      ~f_exp=
-        (cont, exp) =>
-          if (Id.equal(Exp.rep_id(exp), Exp.rep_id(e1))) {
-            raise(Found(exp));
-          } else if (Equality.ignoring_ascriptions.exp(exp, e1)) {
-            n := n^ + 1;
-            exp;
-          } else {
-            cont(exp);
-          },
-      e2,
-    )
-  ) {
-  | exception (Found(_)) => n^
-  | _ =>
-    failwith(
-      "exp_idx: e1 not found in e2 (found "
-      ++ string_of_int(n^)
-      ++ " matches)",
-    )
-  };
-};
-
-// Find the (n+1)th occurence of e1 in e2
-let nth_exp = (e1: Exp.t, n: int, e2: Exp.t) => {
-  let count = ref(0);
-  switch (
-    Exp.map_term(
-      ~f_exp=
-        (cont, exp) =>
-          if (Equality.ignoring_ascriptions.exp(exp, e1)) {
-            if (count^ == n) {
-              raise(Found(exp));
-            } else {
-              count := count^ + 1;
-              exp;
-            };
-          } else {
-            cont(exp);
-          },
-      e2,
-    )
-  ) {
-  | exception (Found(x)) => Some(x)
-  | _ => None
-  };
-};
-
-let replace_exp_id = (id: Id.t, exp: Exp.t, new_exp: Exp.t) =>
-  Exp.map_term(
-    ~f_exp=
-      (cont, exp) =>
-        if (Id.equal(Exp.rep_id(exp), id)) {
-          new_exp |> Exp.replace_all_ids;
-        } else {
-          cont(exp);
-        },
-    exp,
-  );
-
-let rec exp_to_pat = (exp: Exp.t): Pat.t => {
-  let term = exp |> Exp.term_of;
-  let rewrap: Pat.term => Pat.t =
-    term => {
-      term,
-      annotation: exp.annotation,
-    };
-  switch (term) {
-  | Invalid(x) => rewrap(Invalid(x))
-  | EmptyHole => rewrap(EmptyHole)
-  | MultiHole(xs) => rewrap(MultiHole(xs))
-  /* `_` in expression position parses as a deferral */
-  | Deferral(_) => rewrap(Wild)
-  | Atom(a) => rewrap(Atom(a))
-  | ListLit(xs) => rewrap(ListLit(List.map(~f=exp_to_pat, xs)))
-  | Constructor(c, t) => rewrap(Constructor(c, t))
-  | Cons(e1, e2) => rewrap(Cons(exp_to_pat(e1), exp_to_pat(e2)))
-  | Var(x) => rewrap(Var(x))
-  | Tuple(xs) => rewrap(Tuple(List.map(~f=exp_to_pat, xs)))
-  | Label(l) => rewrap(Label(l))
-  | ExplicitNonlabel => rewrap(ExplicitNonlabel)
-  | TupLabel(l, e) => rewrap(TupLabel(exp_to_pat(l), exp_to_pat(e)))
-  | Parens(e) => rewrap(Parens(exp_to_pat(e)))
-  | Projector(data, e) => rewrap(Projector(data, exp_to_pat(e)))
-  | Ap(_, e1, e2) => rewrap(Ap(exp_to_pat(e1), exp_to_pat(e2)))
-  | Asc(e, t1) => rewrap(Asc(exp_to_pat(e), t1))
-  | DynamicErrorHole(_)
-  | Undefined
-  | DrvQuote(_)
-  | Fun(_)
-  | TypFun(_)
-  | Dot(_)
-  | LivelitName(_)
-  | Let(_)
-  | Theorem(_)
-  | ProofObject(_)
-  | Forall(_)
-  | FixF(_)
-  | TyAlias(_)
-  | Use(_)
-  | TypAp(_)
-  | DeferredAp(_)
-  | If(_)
-  | Seq(_)
-  | Test(_)
-  | HintedTest(_)
-  | Filter(_)
-  | Closure(_)
-  | ListConcat(_)
-  | UnOp(_)
-  | BinOp(_)
-  | BuiltinFun(_)
-  | Match(_)
-  | TupleExtension(_)
-  | Module(_)
-  | ModuleExp(_) => MultiHole([Exp(exp)]) |> Pat.fresh
-  };
-};
-
-let rec pat_to_exp = (pat: Pat.t): Exp.t => {
-  let term = pat |> Pat.term_of;
-  let rewrap: Exp.term => Exp.t =
-    term => {
-      term,
-      annotation: pat.annotation,
-    };
-  switch (term) {
-  | Invalid(x) => rewrap(Invalid(x))
-  | EmptyHole => rewrap(EmptyHole)
-  | MultiHole(xs) => rewrap(MultiHole(xs))
-  | Wild => rewrap(Atom(Bool(true)))
-  | Atom(a) => rewrap(Atom(a))
-  | ListLit(xs) => rewrap(ListLit(List.map(~f=pat_to_exp, xs)))
-  | Constructor(c, t) => rewrap(Constructor(c, t))
-  | Cons(e1, e2) => rewrap(Cons(pat_to_exp(e1), pat_to_exp(e2)))
-  | Var(x) => rewrap(Var(x))
-  | Tuple(xs) => rewrap(Tuple(List.map(~f=pat_to_exp, xs)))
-  | Parens(e) => rewrap(Parens(pat_to_exp(e)))
-  | Projector(data, e) => rewrap(Projector(data, pat_to_exp(e)))
-  | Ap(e1, e2) => rewrap(Ap(Forward, pat_to_exp(e1), pat_to_exp(e2)))
-  | Asc(e, t1) => rewrap(Asc(pat_to_exp(e), t1))
-  | Label(l) => rewrap(Label(l))
-  | ExplicitNonlabel => rewrap(ExplicitNonlabel)
-  | TupLabel(l, e) => rewrap(TupLabel(pat_to_exp(l), pat_to_exp(e)))
-  };
-};
-
-let add_wrapping_function = (~typ=?, pat: Pat.t): Exp.t => {
-  Fun(pat, EmptyHole |> Exp.fresh, typ, None) |> Exp.fresh;
-};
-
-let rec remove_wrapping_function = (exp: Exp.t): Pat.t => {
-  switch (exp |> Exp.term_of) {
-  | Fun(p, _, _, _) => p
-  | Asc(e, _) => remove_wrapping_function(e) // see https://github.com/hazelgrove/hazel/issues/1586
-  | _ => MultiHole([Exp(exp)]) |> Pat.fresh
-  };
-};
-
-let dhpat_extend_ctx = (dhpat: DHPat.t, ty: Typ.t, ctx: Ctx.t): option(Ctx.t) => {
-  let rec dhpat_var_entry =
-          (dhpat: DHPat.t, ty: Typ.t): option(list(Ctx.entry)) => {
-    let ty' = ty;
-    let ty =
-      switch (ty.term) {
-      | TupLabel(_, ty) => ty
-      | _ => ty
-      };
-    switch (dhpat |> Pat.term_of) {
-    | Var(name) =>
-      let entry =
-        Ctx.VarEntry({
-          name,
-          id: Id.invalid,
-          typ: ty,
-          custom_statics: None,
-        });
-      Some([entry]);
-    | Label(name) =>
-      Typ.equal(ty, Label(name) |> Typ.temp) ? Some([]) : None
-    | ExplicitNonlabel =>
-      raise(
-        Failure(
-          "dhpat_extend_ctx ExplicitNonlabel shouldn't show up since they should only show up in in tuplabels below",
-        ),
-      )
-    | TupLabel({term: ExplicitNonlabel, _}, dhpat) =>
-      dhpat_var_entry(dhpat, ty)
-    | TupLabel(_, dp1) =>
-      switch (ty'.term) {
-      | TupLabel(_, ty2)
-          when
-            LabeledTuple.has_same_labels(
-              DHPat.match_tup_label(dhpat),
-              Typ.match_tup_label(ty'),
-            ) =>
-        dhpat_var_entry(dp1, ty2)
-      | TupLabel(_, _) => None
-      | _ => dhpat_var_entry(dp1, ty)
-      }
-    | Tuple(l1) =>
-      let (l1, ts) =
-        MatchedTyp.prod(ctx, l1, Pat.match_tup_label, ty, (name, b) =>
-          TupLabel(Label(name) |> Pat.fresh, b) |> Pat.fresh
-        );
-      let* l =
-        List.map2_exn(l1, ts, ~f=(dhp, typ) => {dhpat_var_entry(dhp, typ)})
-        |> OptUtil.sequence;
-      Some(List.concat(l));
-    | Cons(dhp1, dhp2) =>
-      let* t = MatchedTyp.list_strict(ctx, ty);
-      let* l1 = dhpat_var_entry(dhp1, t);
-      let* l2 = dhpat_var_entry(dhp2, List(t) |> Typ.temp);
-      Some(l1 @ l2);
-    | ListLit(l) =>
-      let* t = MatchedTyp.list_strict(ctx, ty);
-      let* l =
-        List.map(~f=dhp => {dhpat_var_entry(dhp, t)}, l) |> OptUtil.sequence;
-      Some(List.concat(l));
-    | Ap(f, dhp) =>
-      let* name = Pat.ctr_name(f);
-      let* ctrs = Typ.get_sum_constructors(ctx, ty);
-      let* typ = ConstructorMap.get_entry(name, ctrs);
-      let* typ' = typ;
-      dhpat_var_entry(dhp, typ');
-    | EmptyHole
-    | Wild
-    | Invalid(_)
-    | MultiHole(_) => Some([])
-    | Parens(dhp)
-    | Projector(_, dhp) => dhpat_var_entry(dhp, ty)
-    | Atom(c) =>
-      Typ.equal(ty, Atom(Atom.cls_of_t(c)) |> Typ.temp) ? Some([]) : None
-    | Constructor(_) => Some([]) // TODO: make this stricter
-    | Asc(dhp, ty1) => dhpat_var_entry(dhp, ty1)
-    };
-  };
-  let+ l = dhpat_var_entry(dhpat, ty);
-  List.fold_left(~f=(ctx, entry) => Ctx.extend(ctx, entry), ~init=ctx, l);
-};
-
-/* Returns all sub-pattern of the original pattern that
-       1. Have the same type as the original pattern
-       2. Are not the original pattern itself.
-   */
-
-let rec get_inductive_hypotheses = (m, t, pat) => {
-  switch (pat |> Pat.term_of) {
-  | _ when Typ.fast_equal(t, Typ.temp(Unknown(Internal))) => []
-  | Invalid(_) => []
-  | EmptyHole => []
-  | MultiHole(_) => []
-  | Wild => []
-  | Atom(_) => []
-  | ListLit(xs) =>
-    List.concat_map(~f=get_inductive_hypotheses_inner(m, t, _), xs)
-  | Constructor(_) => []
-  | Cons(e1, e2) =>
-    get_inductive_hypotheses_inner(m, t, e1)
-    @ get_inductive_hypotheses_inner(m, t, e2)
-  | Var(_) => []
-  | Tuple(xs) =>
-    List.concat_map(~f=get_inductive_hypotheses_inner(m, t, _), xs)
-  | Parens(e)
-  | Projector(_, e) => get_inductive_hypotheses_inner(m, t, e)
-  | Ap(e1, e2) =>
-    get_inductive_hypotheses_inner(m, t, e1)
-    @ get_inductive_hypotheses_inner(m, t, e2)
-  | Asc(e, _) => get_inductive_hypotheses_inner(m, t, e)
-  | Label(_) => []
-  | TupLabel(l, e) =>
-    get_inductive_hypotheses_inner(m, t, l)
-    @ get_inductive_hypotheses_inner(m, t, e)
-  | ExplicitNonlabel => []
-  };
-}
-and get_inductive_hypotheses_inner' = (m, t, pat) => {
-  let is_correct_type =
-    Statics.Map.ty_of(Pat.rep_id(pat), m)
-    |> Option.map(~f=Typ.fast_equal(t))
-    |> Option.value(~default=false);
-  (is_correct_type ? [pat] : []) @ get_inductive_hypotheses(m, t, pat);
-}
-and get_inductive_hypotheses_inner = (m, t, pat) =>
-  /* Wrappers share their inner pattern's type, so only the innermost one
-     counts as a hypothesis. */
-  switch (pat |> Pat.term_of) {
-  | Parens(x)
-  | Projector(_, x)
-  | Asc(x, _) => get_inductive_hypotheses_inner(m, t, x)
-  | Invalid(_)
-  | EmptyHole
-  | MultiHole(_)
-  | Wild
-  | ExplicitNonlabel
-  | Atom(_)
-  | ListLit(_)
-  | Constructor(_)
-  | Cons(_)
-  | Var(_)
-  | Tuple(_)
-  | Label(_)
-  | TupLabel(_)
-  | Ap(_) => get_inductive_hypotheses_inner'(m, t, pat)
-  };
-
-exception BlacklistVarFound;
-
-/* Replace all occurrences of `replace` in `in_exp` with `with_exp`.
-   The coctx is used to prevent capture inside binders. */
-let rec replace_exp =
-        (
-          info_map: Statics.Map.t,
-          replace,
-          replace_coctx,
-          with_exp,
-          with_coctx,
-          blacklist_vars,
-          in_exp,
-        ) => {
-  let is_bound = (pat: Pat.t): bool => {
-    let bvn = pat |> Pat.bindings |> Binding.variable_names;
-    CoCtx.has_any(replace_coctx, bvn)
-      ? true : CoCtx.has_any(with_coctx, bvn);
-  };
-  let replace_exp = (in_exp, blacklist_vars): Exp.t =>
-    replace_exp(
-      info_map,
-      replace,
-      replace_coctx,
-      with_exp,
-      with_coctx,
-      blacklist_vars,
-      in_exp,
-    );
-  let uses_blacklist_var = (exp: Exp.t, blacklist_vars) => {
-    let coctx =
-      switch (Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)) {
-      | Some({co_ctx, _}) => co_ctx
-      | None => CoCtx.empty
-      };
-    CoCtx.has_any(coctx, blacklist_vars);
-  };
-  let restrict_blacklist = (pat: Pat.t, blacklist_vars) => {
-    let bvn = pat |> Pat.bindings |> Binding.variable_names;
-    List.filter(
-      ~f=v => !List.mem(bvn, v, ~equal=String.equal),
-      blacklist_vars,
-    );
-  };
-
-  Exp.map_term(
-    ~f_exp=
-      (continue, exp) => {
-        let (term, rewrap) = Exp.unwrap(exp);
-        switch (term) {
-        /* Note[Matt]: We are not currently checking alpha-equivalence here because it's unlikely
-           to come up, but we could. */
-        | _ when Equality.ignoring_ascriptions.exp(exp, replace) =>
-          with_exp |> Exp.replace_all_ids
-        /* Forms with binders: check if any bound variables are in the coctx,
-           if so, stop. */
-        | Fun(p, d1, x, y) =>
-          if (is_bound(p)) {
-            if (uses_blacklist_var(
-                  exp,
-                  restrict_blacklist(p, blacklist_vars),
-                )) {
-              raise(BlacklistVarFound);
-            };
-            exp;
-          } else {
-            Fun(
-              p,
-              replace_exp(d1, restrict_blacklist(p, blacklist_vars)),
-              x,
-              y,
-            )
-            |> rewrap;
-          }
-        | Let(p, e1, e2) =>
-          if (is_bound(p)) {
-            if (uses_blacklist_var(
-                  exp,
-                  restrict_blacklist(p, blacklist_vars),
-                )) {
-              raise(BlacklistVarFound);
-            };
-            Let(
-              p,
-              replace_exp(e1, restrict_blacklist(p, blacklist_vars)),
-              e2,
-            )
-            |> rewrap;
-          } else {
-            continue(exp);
-          }
-        | FixF(p, e, env) =>
-          if (is_bound(p)) {
-            if (uses_blacklist_var(exp, blacklist_vars)) {
-              raise(BlacklistVarFound);
-            };
-            exp;
-          } else {
-            FixF(
-              p,
-              replace_exp(e, restrict_blacklist(p, blacklist_vars)),
-              env,
-            )
-            |> rewrap;
-          }
-        | Match(e, cases) =>
-          Match(
-            replace_exp(e, blacklist_vars),
-            List.map(
-              ~f=
-                ((p, e)) =>
-                  if (is_bound(p)) {
-                    if (uses_blacklist_var(
-                          e,
-                          restrict_blacklist(p, blacklist_vars),
-                        )) {
-                      raise(BlacklistVarFound);
-                    };
-                    (p, e);
-                  } else {
-                    (
-                      p,
-                      replace_exp(e, restrict_blacklist(p, blacklist_vars)),
-                    );
-                  },
-              cases,
-            ),
-          )
-          |> rewrap
-        | Theorem(p, e1, e2) =>
-          if (is_bound(p)) {
-            if (uses_blacklist_var(
-                  exp,
-                  restrict_blacklist(p, blacklist_vars),
-                )) {
-              raise(BlacklistVarFound);
-            };
-            Theorem(p, replace_exp(e1, blacklist_vars), e2) |> rewrap;
-          } else {
-            continue(exp);
-          }
-        | Forall(p, e) =>
-          if (is_bound(p)) {
-            if (uses_blacklist_var(
-                  exp,
-                  restrict_blacklist(p, blacklist_vars),
-                )) {
-              raise(BlacklistVarFound);
-            };
-            exp;
-          } else {
-            Forall(p, replace_exp(e, restrict_blacklist(p, blacklist_vars)))
-            |> rewrap;
-          }
-        /* Variables: check if in blacklist */
-        | Var(x) when List.mem(blacklist_vars, x, ~equal=String.equal) =>
-          raise(BlacklistVarFound)
-        | Var(_) => continue(exp)
-        /* Forms without binders: continue */
-        | EmptyHole
-        | Undefined
-        | Invalid(_)
-        | MultiHole(_)
-        | DynamicErrorHole(_, _)
-        | Deferral(_)
-        | Atom(_)
-        | DrvQuote(_, _)
-        | ListLit(_)
-        | Constructor(_)
-        | TypFun(_)
-        | Tuple(_)
-        | TupleExtension(_)
-        | Label(_)
-        | TupLabel(_, _)
-        | Dot(_, _)
-        | LivelitName(_)
-        | TyAlias(_)
-        | Use(_, _)
-        | Ap(_, _, _)
-        | TypAp(_, _)
-        | DeferredAp(_, _)
-        | If(_, _, _)
-        | Seq(_, _)
-        | Test(_)
-        | HintedTest(_, _)
-        | Filter(_)
-        | Closure(_)
-        | Parens(_)
-        | Projector(_)
-        | Cons(_, _)
-        | ListConcat(_, _)
-        | UnOp(_, _)
-        | BinOp(_, _, _)
-        | BuiltinFun(_)
-        | ProofObject(_)
-        | Asc(_, _)
-        | ExplicitNonlabel
-        | Module(_)
-        | ModuleExp(_) => continue(exp)
-        };
-      },
-    in_exp,
-  );
-};
-
-let replace_exp =
-    (
-      info_map,
-      replace,
-      replace_coctx,
-      with_exp,
-      with_coctx,
-      blacklist_vars,
-      in_exp,
-    ) =>
-  try(
-    Some(
-      replace_exp(
-        info_map,
-        replace,
-        replace_coctx,
-        with_exp,
-        with_coctx,
-        blacklist_vars,
-        in_exp,
-      ),
-    )
-  ) {
-  | BlacklistVarFound => None
-  };
-
-let find_refls = (~info_map, ~env, e) => {
-  let refls = ref([]);
-  let _ =
-    Exp.map_term(
-      ~f_exp=
-        (cont, exp) => {
-          switch (exp |> Exp.term_of) {
-          | BinOp(Poly(Equals), e1, e2)
-              when
-                MatchExp.match_exp(
-                  ~info_map,
-                  ~exp_env=env,
-                  ~exp_r_ctx=[],
-                  e1,
-                  e2,
-                )
-                |> Option.is_some =>
-            refls := [exp, ...refls^];
-            cont(exp);
-          | _ => cont(exp)
-          }
-        },
-      e,
-    );
-  refls^;
-};
-
-let strip_theorems = (exp: Exp.t): Exp.t => {
-  Exp.map_term(
-    ~f_exp=
-      (cont, exp) => {
-        switch (exp |> Exp.term_of) {
-        | Theorem(_, _, e2) => cont(e2)
-        | _ => cont(exp)
-        }
-      },
-    exp,
-  );
-};
```

</details>

<details>
<summary><code>src/language/statics/ConstructorStaticsHelpers.re</code></summary>

<!-- changetour:hunk file="src/language/statics/ConstructorStaticsHelpers.re" baseBlob="72c634eaad9aea8ce7c743fe27a769236b5e13db" -->

```diff
@@ -48,7 +48,6 @@ let ctr_ana_typ =
     | Projector(_)
     | Rec(_)
     | Poly(_)
-    | ProofOf(_)
     | ProdProjection(_)
     | ProdExtension(_)
     | Sig(_) =>
```

</details>

<details>
<summary><code>src/language/statics/Coverage.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Coverage.re" baseBlob="a64f74cd8f963e9cbd9b5cdbbdc2046ea515aa65" -->

```diff
@@ -135,7 +135,6 @@ module Ctr = {
       }
     | Prod(elts) =>
       Finite(Map.singleton(tuple_ctr(List.length(elts)), elts))
-    | ProofOf(_) => Infinite
     | TupLabel(_, ty) => Finite(Map.singleton(tuple_ctr(1), [ty]))
     | List(elt_ty) =>
       Finite(
```

</details>

<details>
<summary><code>src/language/statics/Coverage.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Coverage.re" baseBlob="a64f74cd8f963e9cbd9b5cdbbdc2046ea515aa65" -->

```diff
@@ -429,7 +428,6 @@ module UnseenPatternList: UnseenPatternList = {
       )
     | Arrow(_)
     | Poly(_)
-    | ProofOf(_)
     | DrvQuoteTy(_)
     | Var(_) => unseen_pattern
     | Parens(_)
```

</details>

<details>
<summary><code>src/language/statics/Coverage.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Coverage.re" baseBlob="a64f74cd8f963e9cbd9b5cdbbdc2046ea515aa65" -->

```diff
@@ -568,7 +566,6 @@ module UnseenPatternList: UnseenPatternList = {
       cons_ctr(first_unused_str(""), col_type, unseen_pattern);
     | Arrow(_)
     | Poly(_)
-    | ProofOf(_)
     | DrvQuoteTy(_)
     | Var(_) => cons_wild(unseen_pattern)
     | Parens(_)
```

</details>

<details>
<summary><code>src/language/statics/Coverage.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Coverage.re" baseBlob="a64f74cd8f963e9cbd9b5cdbbdc2046ea515aa65" -->

```diff
@@ -633,7 +630,6 @@ module UnseenPatternList: UnseenPatternList = {
     | Atom(String) => cons_wild(unseen_pattern)
     | Arrow(_)
     | Poly(_)
-    | ProofOf(_)
     | DrvQuoteTy(_)
     | Var(_) => cons_wild(unseen_pattern)
     | Parens(_)
```

</details>

<details>
<summary><code>src/language/statics/Info.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Info.re" baseBlob="86ce68586787b1eed559e5cbbb23257e65d964a5" -->

```diff
@@ -160,6 +172,7 @@ let sort_of: t => Sort.t =
   | InfoMod(_) => Mod
   | InfoSig(_) => Sig
   | InfoMPat(_) => MPat
+  | InfoProof(_) => Proof
   | Secondary(s) => s.sort;
 
 /* The grammar's mold system uses a single `Drv(Exp)` outer sort for all of
```

</details>

<details>
<summary><code>src/language/statics/Info.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Info.re" baseBlob="86ce68586787b1eed559e5cbbb23257e65d964a5" -->

```diff
@@ -194,6 +207,7 @@ let cls_of: t => Cls.t =
   | InfoMod({cls, _})
   | InfoSig({cls, _})
   | InfoMPat({cls, _})
+  | InfoProof({cls, _})
   | Secondary({cls, _}) => cls;
 
 /* Display label for a term's cls. The parser always builds numeric
```

</details>

<details>
<summary><code>src/language/statics/Info.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Info.re" baseBlob="86ce68586787b1eed559e5cbbb23257e65d964a5" -->

```diff
@@ -219,6 +233,7 @@ let any_of: t => option(Any.t) =
   | InfoMod({user_term, _}) => Some(Mod(user_term))
   | InfoSig({user_term, _}) => Some(Sig(user_term))
   | InfoMPat({user_term, _}) => Some(MPat(user_term))
+  | InfoProof({user_term, _}) => Some(Proof(user_term))
   | Secondary(_) => None;
 
 let ctx_of: t => Ctx.t =
```

</details>

<details>
<summary><code>src/language/statics/Info.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Info.re" baseBlob="86ce68586787b1eed559e5cbbb23257e65d964a5" -->

```diff
@@ -231,6 +246,7 @@ let ctx_of: t => Ctx.t =
   | InfoMod({ctx, _})
   | InfoSig({ctx, _})
   | InfoMPat({ctx, _})
+  | InfoProof({ctx, _})
   | Secondary({ctx, _}) => ctx;
 
 let ancestors_of: t => ancestors =
```

</details>

<details>
<summary><code>src/language/statics/Info.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Info.re" baseBlob="86ce68586787b1eed559e5cbbb23257e65d964a5" -->

```diff
@@ -242,7 +258,8 @@ let ancestors_of: t => ancestors =
   | InfoTPat({ancestors, _})
   | InfoMod({ancestors, _})
   | InfoSig({ancestors, _})
-  | InfoMPat({ancestors, _}) => ancestors
+  | InfoMPat({ancestors, _})
+  | InfoProof({ancestors, _}) => ancestors
   | Secondary(_) => []; //TODO
 
 let parent_id_of: t => option(Id.t) =
```

</details>

<details>
<summary><code>src/language/statics/Info.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Info.re" baseBlob="86ce68586787b1eed559e5cbbb23257e65d964a5" -->

```diff
@@ -257,7 +274,8 @@ let id_of: t => Id.t =
   | InfoTPat(i) => TPat.rep_id(i.user_term)
   | InfoMod({id, _})
   | InfoSig({id, _})
-  | InfoMPat({id, _}) => id
+  | InfoMPat({id, _})
+  | InfoProof({id, _}) => id
   | Secondary(s) => s.id;
 
 let marks_of: t => list(Mark.t) =
```

</details>

<details>
<summary><code>src/language/statics/Info.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Info.re" baseBlob="86ce68586787b1eed559e5cbbb23257e65d964a5" -->

```diff
@@ -266,6 +284,7 @@ let marks_of: t => list(Mark.t) =
   | InfoPat({marks, _}) => marks
   | InfoTyp({marks, _})
   | InfoTPat({marks, _}) => marks
+  | InfoProof({marks, _}) => marks
   | InfoDrv(_) /* Drv errors are tracked separately via DrvInfo.error_of. */
   | InfoMod(_)
   | InfoSig(_)
```

</details>

<details>
<summary><code>src/language/statics/Info.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Info.re" baseBlob="86ce68586787b1eed559e5cbbb23257e65d964a5" -->

```diff
@@ -290,6 +309,7 @@ let warnings_of: t => list(Warning.list_item) =
   | InfoMod(_)
   | InfoSig(_)
   | InfoMPat(_)
+  | InfoProof(_)
   | Secondary(_) => [];
 
 let is_warning = (ci: t): bool => !List.is_empty(warnings_of(ci));
```

</details>

<details>
<summary><code>src/language/statics/Info.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Info.re" baseBlob="86ce68586787b1eed559e5cbbb23257e65d964a5" -->

```diff
@@ -310,6 +330,7 @@ let is_typable_term: option(t) => bool =
   | Some(
       InfoTyp(_) | InfoTPat(_) | InfoMod(_) | InfoSig(_) | InfoMPat(_) |
       InfoDrv(_) |
+      InfoProof(_) |
       Secondary(_),
     ) =>
     false
```

</details>

<details>
<summary><code>src/language/statics/MatchedTyp.re</code></summary>

<!-- changetour:hunk file="src/language/statics/MatchedTyp.re" baseBlob="44c20925cf2e96b2bd97d0a5904ef12daf5fe4ad" -->

```diff
@@ -30,7 +30,6 @@ let head = (ctx: Ctx.t, ty: Typ.t): Typ.t => {
   | Parens(_)
   | Projector(_)
   | Poly(_)
-  | ProofOf(_)
   | ProdProjection(_)
   | ProdExtension(_)
   | Sig(_) => ty
```

</details>

<details>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -2356,15 +2374,6 @@ and uexp_to_info_map =
           ]),
         m,
       );
-    | ProofObject(e) =>
-      let (_, e_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Typ.temp, e, m);
-      add(
-        ~elab_term=ProofObject(e_elab) |> rewrap,
-        ~elab_syn_ty=Typ.temp(ProofOf(e)),
-        ~marks=[],
-        ~co_ctx=CoCtx.empty,
-        m,
-      ); // TODO[Matt]: do types need coctxs now?
     | FixF(p, e, env) =>
       let (p', _, _) =
         go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana, p, m);
```

</details>

<details>
<summary><code>src/language/statics/Statics.re</code></summary>

<!-- changetour:hunk file="src/language/statics/Statics.re" baseBlob="a03458771ab7098bcc78aa6ef398e4d9f41c43a2" -->

```diff
@@ -4070,16 +4079,6 @@ and utyp_to_info_map =
     let m =
       utpat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utpat, m) |> snd;
     add(m); // TODO: check with andrew
-  | ProofOf(e) =>
-    let (_, _, m) =
-      uexp_to_info_map(
-        ~ctx,
-        ~ancestors=ancestors_inclusive,
-        ~ana=Atom(Bool) |> Typ.temp,
-        e,
-        m,
-      );
-    add(m);
   | Rec({term: Var(name), _} as utpat, tbody) =>
     let body_ctx =
       Ctx.extend_tvar(
```

</details>

<details>
<summary><code>src/language/term/Abbreviate.re</code></summary>

<!-- changetour:hunk file="src/language/term/Abbreviate.re" baseBlob="d3d7a2cac6025b3ab4d8e9a6a447b352f52db9b2" -->

```diff
@@ -858,7 +858,7 @@ let rec abbreviate_exp = (exp: Exp.t): Exp.t => {
           Let(p', e1', e2');
         }
 
-      | Theorem(p, e1, e2) =>
+      | Theorem(p, e1, pf, e2) =>
         if (available^ < 3) {
           available := available^ - ellipsis_cost;
           Invalid(flat_ellipses);
```

</details>

<details>
<summary><code>src/language/term/Abbreviate.re</code></summary>

<!-- changetour:hunk file="src/language/term/Abbreviate.re" baseBlob="d3d7a2cac6025b3ab4d8e9a6a447b352f52db9b2" -->

```diff
@@ -875,8 +875,8 @@ let rec abbreviate_exp = (exp: Exp.t): Exp.t => {
           available := available^ - 11;
           Invalid("theorem…in…");
         } else {
-          /* Full: "theorem " (8) + p + " = " (3) + e1 + " in " (4) + e2 */
-          available := available^ - 15;
+          /* Full: "theorem " (8) + p + " = " (3) + e1 + " proof " (7) + pf + " in " (4) + e2 */
+          available := available^ - 22;
           let pool = available^;
           let budgets = AbbrevBudget.split_evenly(~total=pool, ~parts=3);
           let (p', _) =
```

</details>

<details>
<summary><code>src/language/term/Abbreviate.re</code> · Abbreviation drops `ProofObject` and keeps the proof.</summary>

<!-- changetour:hunk file="src/language/term/Abbreviate.re" summary="Abbreviation drops `ProofObject` and keeps the proof." baseBlob="d3d7a2cac6025b3ab4d8e9a6a447b352f52db9b2" -->

```diff
@@ -894,23 +894,7 @@ let rec abbreviate_exp = (exp: Exp.t): Exp.t => {
               ~budget=List.nth_exn(budgets, 2), ~run=() =>
               abbreviate_exp(e2)
             );
-          Theorem(p', e1', e2');
-        }
-
-      | ProofObject(t) =>
-        if (available^ < 8) {
-          available := available^ - ellipsis_cost;
-          Invalid(flat_ellipses);
-        } else if (available^ <= 12) {
-          Invalid("proof_object");
-        } else if (available^ <= 13) {
-          Invalid("proof_object…");
-        } else if (available^ <= 18) {
-          Invalid("proof_object…end");
-        } else {
-          available := available^ - 16;
-          let t' = abbreviate_exp(t);
-          ProofObject(t');
+          Theorem(p', e1', pf, e2');
         }
 
       | Use(t1, e1) =>
```

</details>

<details>
<summary><code>src/language/term/Abbreviate.re</code></summary>

<!-- changetour:hunk file="src/language/term/Abbreviate.re" baseBlob="d3d7a2cac6025b3ab4d8e9a6a447b352f52db9b2" -->

```diff
@@ -1527,16 +1511,6 @@ and abbreviate_typ = (typ: Typ.t): Typ.t => {
       };
     };
 
-    let handle_unary =
-        (~cost: int, ~make_term: Exp.t => Typ.term, t: Exp.t): Typ.term =>
-      if (available^ <= cost) {
-        available := available^ - 1;
-        indet_term_typ;
-      } else {
-        available := available^ - cost;
-        make_term(abbreviate_exp(t));
-      };
-
     let term: Typ.term =
       switch (typ |> Typ.term_of) {
       | Unknown(prov) => Unknown(prov)
```

</details>

<details>
<summary><code>src/language/term/Abbreviate.re</code></summary>

<!-- changetour:hunk file="src/language/term/Abbreviate.re" baseBlob="d3d7a2cac6025b3ab4d8e9a6a447b352f52db9b2" -->

```diff
@@ -1727,12 +1701,6 @@ and abbreviate_typ = (typ: Typ.t): Typ.t => {
             );
           };
         }
-      | ProofOf(e) =>
-        handle_unary(
-          ~cost=13, // "proof_of " + " end"
-          ~make_term=e' => ProofOf(e'),
-          e,
-        )
       | Projector(data, t) => Projector(data, abbreviate_typ(t))
       | Sig(items) =>
         if (available^ <= 2) {
```

</details>

<details>
<summary><code>src/language/term/Abbreviate.re</code></summary>

<!-- changetour:hunk file="src/language/term/Abbreviate.re" baseBlob="d3d7a2cac6025b3ab4d8e9a6a447b352f52db9b2" -->

```diff
@@ -1807,6 +1775,7 @@ and abbreviate_any = (any: Any.t): Any.t =>
   | Mod(m) => Mod(abbreviate_mod_item(m))
   | Sig(s) => Sig(abbreviate_sig_item(s))
   | MPat(mp) => MPat(abbreviate_mpat(mp))
+  | Proof(_) => any
   | Any(_) => any
   };
 
```

</details>

<details>
<summary><code>src/language/term/Any.re</code></summary>

<!-- changetour:hunk file="src/language/term/Any.re" baseBlob="ecb55faea2e76c5acdd7dbf5eaee4e055a6a1126" -->

```diff
@@ -55,6 +55,7 @@ let rec ids: TermBase.any_t => list(Id.t) =
   | Mod(tm) => IdTagged.ids(tm)
   | Sig(tm) => IdTagged.ids(tm)
   | MPat(tm) => IdTagged.ids(tm)
+  | Proof(tm) => IdTagged.ids(tm)
   | Any () => [];
 
 // Terms may consist of multiple tiles, eg the commas in an n-tuple,
```

</details>

<details>
<summary><code>src/language/term/Any.re</code></summary>

<!-- changetour:hunk file="src/language/term/Any.re" baseBlob="ecb55faea2e76c5acdd7dbf5eaee4e055a6a1126" -->

```diff
@@ -79,4 +80,5 @@ let rep_id =
   | Mod(tm) => IdTagged.rep_id(tm)
   | Sig(tm) => IdTagged.rep_id(tm)
   | MPat(tm) => IdTagged.rep_id(tm)
+  | Proof(tm) => IdTagged.rep_id(tm)
   | Any () => raise(Invalid_argument("Term.rep_id"));
```

</details>

<details>
<summary><code>src/language/term/Cls.re</code></summary>

<!-- changetour:hunk file="src/language/term/Cls.re" baseBlob="36b72b6ef8600170570dc5286ae41fc70c399d17" -->

```diff
@@ -9,7 +9,8 @@ type t =
   | Secondary(Secondary.cls)
   | Mod(Mod.cls)
   | Sig(Sig.cls)
-  | MPat(MPat.cls);
+  | MPat(MPat.cls)
+  | Proof(Proof.cls);
 
 let show = (cls: t) =>
   switch (cls) {
```

</details>

<details>
<summary><code>src/language/term/Cls.re</code></summary>

<!-- changetour:hunk file="src/language/term/Cls.re" baseBlob="36b72b6ef8600170570dc5286ae41fc70c399d17" -->

```diff
@@ -23,4 +24,5 @@ let show = (cls: t) =>
   | Mod(cls) => Mod.show_cls(cls)
   | Sig(cls) => Sig.show_cls(cls)
   | MPat(cls) => MPat.show_cls(cls)
+  | Proof(cls) => Proof.show_cls(cls)
   };
```

</details>

<details>
<summary><code>src/language/term/Equality.re</code></summary>

<!-- changetour:hunk file="src/language/term/Equality.re" baseBlob="9a7002cfc9a6901fb2b446c6709d1adec611aef1" -->

```diff
@@ -296,14 +297,15 @@ let equality =
       | None => false
       }
     | (Let(_, _, _), _) => false
-    | (Theorem(p1, e1, e2), Theorem(p2, e3, e4)) =>
+    | (Theorem(p1, e1, pf1, e2), Theorem(p2, e3, pf2, e4)) =>
       switch (pat'(p1, p2)) {
       | Some(alphas_exp') =>
         exp(alphas_exp, alphas_typ, e1, e3)
+        && proof(alphas_exp, alphas_typ, pf1, pf2)
         && exp(Alphas.combine(alphas_exp', alphas_exp), alphas_typ, e2, e4)
       | None => false
       }
-    | (Theorem(_, _, _), _) => false
+    | (Theorem(_, _, _, _), _) => false
 
     // Forms with type binders
     | (TypFun(tp1, e1, _), TypFun(tp2, e2, _)) =>
```

</details>

<details>
<summary><code>src/language/term/Equality.re</code></summary>

<!-- changetour:hunk file="src/language/term/Equality.re" baseBlob="9a7002cfc9a6901fb2b446c6709d1adec611aef1" -->

```diff
@@ -438,8 +440,6 @@ let equality =
     | (ListConcat(e11, e12), ListConcat(e21, e22)) =>
       exp'(e11, e21) && exp'(e12, e22)
     | (ListConcat(_, _), _) => false
-    | (ProofObject(e1), ProofObject(e2)) => exp'(e1, e2)
-    | (ProofObject(_), _) => false
     | (Module(items1), Module(items2)) =>
       List.length(items1) == List.length(items2)
       && List.for_all2_exn(items1, items2, ~f=mod')
```

</details>

<details>
<summary><code>src/language/term/Equality.re</code></summary>

<!-- changetour:hunk file="src/language/term/Equality.re" baseBlob="9a7002cfc9a6901fb2b446c6709d1adec611aef1" -->

```diff
@@ -645,7 +645,6 @@ let equality =
       (alphas_exp: Alphas.t, alphas_typ: Alphas.t, t1: Typ.t, t2: Typ.t): bool => {
     // This function takes alphas_exp for the theorem keyword branches which have expressions in types.
     let any' = any(alphas_exp, alphas_typ);
-    let exp' = exp(alphas_exp, alphas_typ);
     let typ' = typ(alphas_exp, alphas_typ);
     let tpat' = tpat;
     switch (t1 |> Annotated.term_of, t2 |> Annotated.term_of) {
```

</details>

<details>
<summary><code>src/language/term/Equality.re</code></summary>

<!-- changetour:hunk file="src/language/term/Equality.re" baseBlob="9a7002cfc9a6901fb2b446c6709d1adec611aef1" -->

```diff
@@ -736,8 +735,6 @@ let equality =
     | (ProdExtension(t1, t2), ProdExtension(t1', t2')) =>
       typ'(t1, t1') && typ'(t2, t2')
     | (ProdExtension(_), _) => false
-    | (ProofOf(e1), ProofOf(e2)) => exp'(e1, e2)
-    | (ProofOf(_), _) => false
     | (Sig(items1), Sig(items2)) =>
       List.length(items1) == List.length(items2)
       && List.for_all2_exn(items1, items2, ~f=sig_(alphas_exp, alphas_typ))
```

</details>

<details>
<summary><code>src/language/term/Exp.re</code></summary>

<!-- changetour:hunk file="src/language/term/Exp.re" baseBlob="090cacad45290161fac6133a4d5312df933abeb2" -->

```diff
@@ -21,7 +21,6 @@ type cls =
   | Var
   | Let
   | Theorem
-  | ProofObject
   | Forall
   | FixF
   | TyAlias
```

</details>

<details>
<summary><code>src/language/term/Exp.re</code></summary>

<!-- changetour:hunk file="src/language/term/Exp.re" baseBlob="090cacad45290161fac6133a4d5312df933abeb2" -->

```diff
@@ -156,7 +155,6 @@ let rec strip_wrappers = (e: t): t =>
   | Var(_)
   | Let(_)
   | Theorem(_)
-  | ProofObject(_)
   | Forall(_)
   | FixF(_)
   | TyAlias(_)
```

</details>

<details>
<summary><code>src/language/term/Exp.re</code></summary>

<!-- changetour:hunk file="src/language/term/Exp.re" baseBlob="090cacad45290161fac6133a4d5312df933abeb2" -->

```diff
@@ -205,7 +203,6 @@ let rec cls_of_term: type a. Grammar.exp_term(a) => cls =
   | Var(_) => Var
   | Let(_) => Let
   | Theorem(_) => Theorem
-  | ProofObject(_) => ProofObject
   | Forall(_) => Forall
   | FixF(_) => FixF
   | TyAlias(_) => TyAlias
```

</details>

<details>
<summary><code>src/language/term/Exp.re</code></summary>

<!-- changetour:hunk file="src/language/term/Exp.re" baseBlob="090cacad45290161fac6133a4d5312df933abeb2" -->

```diff
@@ -266,7 +263,6 @@ let show_cls: cls => string =
   | Var => "Variable reference"
   | Let => "Let expression"
   | Theorem => "Theorem expression"
-  | ProofObject => "Proof placeholder"
   | Forall => "Forall expression"
   | FixF => "Fixpoint operator"
   | TyAlias => "Type Alias definition"
```

</details>

<details>
<summary><code>src/language/term/Exp.re</code></summary>

<!-- changetour:hunk file="src/language/term/Exp.re" baseBlob="090cacad45290161fac6133a4d5312df933abeb2" -->

```diff
@@ -325,7 +321,6 @@ let rec match_tup_label: t => option((LabeledTuple.label, t)) = {
     | Var(_)
     | Let(_)
     | Theorem(_)
-    | ProofObject(_)
     | Forall(_)
     | FixF(_)
     | TyAlias(_)
```

</details>

<details>
<summary><code>src/language/term/Exp.re</code></summary>

<!-- changetour:hunk file="src/language/term/Exp.re" baseBlob="090cacad45290161fac6133a4d5312df933abeb2" -->

```diff
@@ -396,7 +391,6 @@ let rec is_fun = (e: t) => {
   | Var(_)
   | Let(_)
   | Theorem(_)
-  | ProofObject(_)
   | Forall(_)
   | FixF(_)
   | TyAlias(_)
```

</details>

<details>
<summary><code>src/language/term/Exp.re</code></summary>

<!-- changetour:hunk file="src/language/term/Exp.re" baseBlob="090cacad45290161fac6133a4d5312df933abeb2" -->

```diff
@@ -455,7 +449,6 @@ let rec is_tuple_of_functions = (e: t) =>
     | Var(_)
     | Let(_)
     | Theorem(_)
-    | ProofObject(_)
     | Forall(_)
     | FixF(_)
     | TyAlias(_)
```

</details>

<details>
<summary><code>src/language/term/Exp.re</code></summary>

<!-- changetour:hunk file="src/language/term/Exp.re" baseBlob="090cacad45290161fac6133a4d5312df933abeb2" -->

```diff
@@ -505,7 +498,6 @@ let rec ctr_name = (e: t): option(Constructor.t) =>
   | Var(_)
   | Let(_)
   | Theorem(_)
-  | ProofObject(_)
   | Forall(_)
   | FixF(_)
   | TyAlias(_)
```

</details>

<details>
<summary><code>src/language/term/Exp.re</code></summary>

<!-- changetour:hunk file="src/language/term/Exp.re" baseBlob="090cacad45290161fac6133a4d5312df933abeb2" -->

```diff
@@ -568,7 +560,6 @@ let rec get_num_of_functions = (e: t) =>
     | Var(_)
     | Let(_)
     | Theorem(_)
-    | ProofObject(_)
     | Forall(_)
     | Filter(_)
     | TyAlias(_)
```

</details>

<details>
<summary><code>src/language/term/Exp.re</code></summary>

<!-- changetour:hunk file="src/language/term/Exp.re" baseBlob="090cacad45290161fac6133a4d5312df933abeb2" -->

```diff
@@ -656,7 +647,6 @@ let rec get_fn_name = (e: t) => {
   | Var(_)
   | Let(_)
   | Theorem(_)
-  | ProofObject(_)
   | Forall(_)
   | TyAlias(_)
   | Use(_)
```

</details>

<details>
<summary><code>src/language/term/Exp.re</code></summary>

<!-- changetour:hunk file="src/language/term/Exp.re" baseBlob="090cacad45290161fac6133a4d5312df933abeb2" -->

```diff
@@ -712,7 +702,6 @@ let rec map_fn_name = (f: option(Var.t) => option(Var.t), e: t): t => {
   | Var(_)
   | Let(_)
   | Theorem(_)
-  | ProofObject(_)
   | Forall(_)
   | TyAlias(_)
   | Use(_)
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="e654062d4e275787310d66e5ee79ffa215521b10" -->

```diff
@@ -112,7 +112,6 @@ and typ_term('a) =
   | Projector(projector_data, typ_t('a))
   | Rec(tpat_t('a), typ_t('a))
   | Poly(tpat_t('a), typ_t('a))
-  | ProofOf(exp_t('a))
   | ProdProjection(typ_t('a), typ_t('a))
   | ProdExtension(typ_t('a), typ_t('a))
   | Sig(list(sig_t('a)))
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="e654062d4e275787310d66e5ee79ffa215521b10" -->

```diff
@@ -216,13 +223,13 @@ let rec map_exp_annotation: type a b. (a => b, exp_t(a)) => exp_t(b) =
             map_exp_annotation(f, e1),
             map_exp_annotation(f, e2),
           )
-        | Theorem(p, e1, e2) =>
+        | Theorem(p, e1, pf, e2) =>
           Theorem(
             map_pat_annotation(f, p),
             map_exp_annotation(f, e1),
+            map_proof_annotation(f, pf),
             map_exp_annotation(f, e2),
           )
-        | ProofObject(t) => ProofObject(map_exp_annotation(f, t))
         | Forall(p, e) =>
           Forall(map_pat_annotation(f, p), map_exp_annotation(f, e))
         | FixF(p, e, _) =>
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="e654062d4e275787310d66e5ee79ffa215521b10" -->

```diff
@@ -382,7 +406,6 @@ and map_typ_annotation: 'a 'b. ('a => 'b, typ_t('a)) => typ_t('b) =
           Rec(map_tpat_annotation(f, tp), map_typ_annotation(f, t))
         | Poly(tp, t) =>
           Poly(map_tpat_annotation(f, tp), map_typ_annotation(f, t))
-        | ProofOf(e) => ProofOf(map_exp_annotation(f, e))
         | Prod(l) => Prod(List.map(~f=x => map_typ_annotation(f, x), l))
         | Label(l) => Label(l)
         | ExplicitNonlabel => ExplicitNonlabel
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="e654062d4e275787310d66e5ee79ffa215521b10" -->

```diff
@@ -680,12 +704,8 @@ module Factory = (DefaultAnnotation: DefaultAnnotation) => {
       term: Let(p, e1, e2),
       annotation: default_annotation(ann),
     };
-    let theorem = (~ann=?, p, e1, e2): exp_t(DefaultAnnotation.t) => {
-      term: Theorem(p, e1, e2),
-      annotation: default_annotation(ann),
-    };
-    let proof_object = (~ann=?, t): exp_t(DefaultAnnotation.t) => {
-      term: ProofObject(t),
+    let theorem = (~ann=?, p, e1, pf, e2): exp_t(DefaultAnnotation.t) => {
+      term: Theorem(p, e1, pf, e2),
       annotation: default_annotation(ann),
     };
     let forall = (~ann=?, p, e): exp_t(DefaultAnnotation.t) => {
```

</details>

<details>
<summary><code>src/language/term/Grammar.re</code></summary>

<!-- changetour:hunk file="src/language/term/Grammar.re" baseBlob="e654062d4e275787310d66e5ee79ffa215521b10" -->

```diff
@@ -972,10 +992,6 @@ module Factory = (DefaultAnnotation: DefaultAnnotation) => {
       term: Poly(tp, t),
       annotation: default_annotation(ann),
     };
-    let proof_of = (~ann=?, e): typ_t(DefaultAnnotation.t) => {
-      term: ProofOf(e),
-      annotation: default_annotation(ann),
-    };
     let empty_hole = (~ann=?, ()): typ_t(DefaultAnnotation.t) => {
       term: Unknown(Hole(EmptyHole)),
       annotation: default_annotation(ann),
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -101,6 +105,7 @@ module rec Any: {
       ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
       ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
       ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
+      ~f_proof: (Proof.t => Proof.t, Proof.t) => Proof.t=?,
       t
     ) =>
     t;
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -119,6 +124,7 @@ module rec Any: {
         ~f_sig=continue,
         ~f_mpat=continue,
         ~f_any=continue,
+        ~f_proof=continue,
         x: any_t,
       ) => {
     let rec_call = (y: any_t): any_t =>
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -135,6 +141,7 @@ module rec Any: {
             ~f_sig,
             ~f_mpat,
             ~f_any,
+            ~f_proof,
             x,
           ),
         )
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -150,6 +157,7 @@ module rec Any: {
             ~f_sig,
             ~f_mpat,
             ~f_any,
+            ~f_proof,
             x,
           ),
         )
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -165,6 +173,7 @@ module rec Any: {
             ~f_sig,
             ~f_mpat,
             ~f_any,
+            ~f_proof,
             x,
           ),
         )
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -180,6 +189,7 @@ module rec Any: {
             ~f_sig,
             ~f_mpat,
             ~f_any,
+            ~f_proof,
             x,
           ),
         )
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -195,6 +205,7 @@ module rec Any: {
             ~f_sig,
             ~f_mpat,
             ~f_any,
+            ~f_proof,
             x,
           ),
         )
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -213,6 +224,7 @@ module rec Any: {
             ~f_sig,
             ~f_mpat,
             ~f_any,
+            ~f_proof,
             x,
           ),
         )
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -228,6 +240,7 @@ module rec Any: {
             ~f_sig,
             ~f_mpat,
             ~f_any,
+            ~f_proof,
             x,
           ),
         )
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code> · `~f_proof` threaded through Exp.map_term.</summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" summary="`~f_proof` threaded through Exp.map_term." baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -243,6 +256,20 @@ module rec Any: {
             ~f_sig,
             ~f_mpat,
             ~f_any,
+            ~f_proof,
+            x,
+          ),
+        )
+      | Proof(x) =>
+        Proof(
+          Proof.map_term(
+            ~f_exp,
+            ~f_pat,
+            ~f_typ,
+            ~f_tpat,
+            ~f_rul,
+            ~f_any,
+            ~f_proof,
             x,
           ),
         )
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -269,6 +296,7 @@ and Exp: {
       ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
       ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
       ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
+      ~f_proof: (Proof.t => Proof.t, Proof.t) => Proof.t=?,
       t
     ) =>
     t;
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -291,6 +319,7 @@ and Exp: {
         ~f_sig=continue,
         ~f_mpat=continue,
         ~f_any=continue,
+        ~f_proof=continue,
         x,
       ) => {
     let exp_map_term =
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -304,6 +333,7 @@ and Exp: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let pat_map_term =
       Pat.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -316,6 +346,7 @@ and Exp: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let typ_map_term =
       Typ.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -328,6 +359,7 @@ and Exp: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let tpat_map_term =
       TPat.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -340,6 +372,7 @@ and Exp: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let any_map_term =
       Any.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -352,6 +385,7 @@ and Exp: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let mpat_map_term =
       MPat.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code> · `~f_proof` threaded through Pat.map_term.</summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" summary="`~f_proof` threaded through Pat.map_term." baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -364,6 +398,17 @@ and Exp: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
+      );
+    let proof_map_term =
+      Proof.map_term(
+        ~f_exp,
+        ~f_pat,
+        ~f_typ,
+        ~f_tpat,
+        ~f_rul,
+        ~f_any,
+        ~f_proof,
       );
     let flt_map_term =
       StepperFilterKind.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -372,7 +417,11 @@ and Exp: {
         ~f_typ,
         ~f_tpat,
         ~f_rul,
+        ~f_mod,
+        ~f_sig,
+        ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let rec_call = ({term, _} as exp: t) => {
       ...exp,
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -459,6 +512,7 @@ and Exp: {
                   ~f_sig,
                   ~f_mpat,
                   ~f_any,
+                  ~f_proof,
                 ),
               items,
             ),
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -491,6 +545,7 @@ and Pat: {
       ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
       ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
       ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
+      ~f_proof: (Proof.t => Proof.t, Proof.t) => Proof.t=?,
       t
     ) =>
     t;
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -511,6 +566,7 @@ and Pat: {
         ~f_sig=continue,
         ~f_mpat=continue,
         ~f_any=continue,
+        ~f_proof=continue,
         x,
       ) => {
     let pat_map_term =
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -524,6 +580,7 @@ and Pat: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let typ_map_term =
       Typ.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -536,6 +593,7 @@ and Pat: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let any_map_term =
       Any.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -548,6 +606,7 @@ and Pat: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let rec_call = ({term, _} as exp: t) => {
       ...exp,
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -595,6 +654,7 @@ and Typ: {
       ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
       ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
       ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
+      ~f_proof: (Proof.t => Proof.t, Proof.t) => Proof.t=?,
       t
     ) =>
     t;
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -617,6 +677,7 @@ and Typ: {
         ~f_sig=continue,
         ~f_mpat=continue,
         ~f_any=continue,
+        ~f_proof=continue,
         x,
       ) => {
     let typ_map_term =
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -630,6 +691,7 @@ and Typ: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let any_map_term =
       Any.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -642,6 +704,7 @@ and Typ: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let tpat_map_term =
       TPat.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -654,18 +717,7 @@ and Typ: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
-      );
-    let exp_map_term =
-      Exp.map_term(
-        ~f_exp,
-        ~f_pat,
-        ~f_typ,
-        ~f_tpat,
-        ~f_rul,
-        ~f_mod,
-        ~f_sig,
-        ~f_mpat,
-        ~f_any,
+        ~f_proof,
       );
     let rec_call = ({term, _} as exp: t) => {
       ...exp,
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -727,7 +779,6 @@ and Typ: {
           ProdExtension(typ_map_term(t1), typ_map_term(t2))
         | Rec(tp, t) => Rec(tpat_map_term(tp), typ_map_term(t))
         | Poly(tp, t) => Poly(tpat_map_term(tp), typ_map_term(t))
-        | ProofOf(e) => ProofOf(exp_map_term(e))
         | Sig(items) =>
           Sig(
             List.map(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -742,6 +793,7 @@ and Typ: {
                   ~f_sig,
                   ~f_mpat,
                   ~f_any,
+                  ~f_proof,
                 ),
               items,
             ),
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -768,6 +820,7 @@ and TPat: {
       ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
       ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
       ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
+      ~f_proof: (Proof.t => Proof.t, Proof.t) => Proof.t=?,
       t
     ) =>
     t;
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -790,6 +843,7 @@ and TPat: {
         ~f_sig=continue,
         ~f_mpat=continue,
         ~f_any=continue,
+        ~f_proof=continue,
         x,
       ) => {
     let any_map_term =
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -803,6 +857,7 @@ and TPat: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let rec_call = ({term, _} as exp: t) => {
       ...exp,
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -840,6 +895,7 @@ and Rul: {
       ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
       ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
       ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
+      ~f_proof: (Proof.t => Proof.t, Proof.t) => Proof.t=?,
       t
     ) =>
     t;
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -860,6 +916,7 @@ and Rul: {
         ~f_sig=continue,
         ~f_mpat=continue,
         ~f_any=continue,
+        ~f_proof=continue,
         x,
       ) => {
     let exp_map_term =
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -873,6 +930,7 @@ and Rul: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let pat_map_term =
       Pat.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -885,6 +943,7 @@ and Rul: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let any_map_term =
       Any.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -897,6 +956,7 @@ and Rul: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let rec_call = ({term, _} as exp: t) => {
       ...exp,
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -934,6 +994,7 @@ and Mod: {
       ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
       ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
       ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
+      ~f_proof: (Proof.t => Proof.t, Proof.t) => Proof.t=?,
       t
     ) =>
     t;
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -954,6 +1015,7 @@ and Mod: {
         ~f_sig=continue,
         ~f_mpat=continue,
         ~f_any=continue,
+        ~f_proof=continue,
         x,
       ) => {
     let exp_map_term =
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -967,6 +1029,7 @@ and Mod: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let pat_map_term =
       Pat.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -979,6 +1042,7 @@ and Mod: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let typ_map_term =
       Typ.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -991,6 +1055,7 @@ and Mod: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let tpat_map_term =
       TPat.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1003,6 +1068,7 @@ and Mod: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let any_map_term =
       Any.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1015,6 +1081,7 @@ and Mod: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let mpat_map_term =
       MPat.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1027,6 +1094,7 @@ and Mod: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let rec_call = ({term, _} as m: t) => {
       ...m,
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1061,6 +1129,7 @@ and Sig: {
       ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
       ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
       ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
+      ~f_proof: (Proof.t => Proof.t, Proof.t) => Proof.t=?,
       t
     ) =>
     t;
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1081,6 +1150,7 @@ and Sig: {
         ~f_sig=continue,
         ~f_mpat=continue,
         ~f_any=continue,
+        ~f_proof=continue,
         x,
       ) => {
     let pat_map_term =
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1094,6 +1164,7 @@ and Sig: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let typ_map_term =
       Typ.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1106,6 +1177,7 @@ and Sig: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let tpat_map_term =
       TPat.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1118,6 +1190,7 @@ and Sig: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let any_map_term =
       Any.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1130,6 +1203,7 @@ and Sig: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let rec_call = ({term, _} as s: t) => {
       ...s,
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1163,6 +1237,7 @@ and MPat: {
       ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
       ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
       ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
+      ~f_proof: (Proof.t => Proof.t, Proof.t) => Proof.t=?,
       t
     ) =>
     t;
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1183,6 +1258,7 @@ and MPat: {
         ~f_sig=continue,
         ~f_mpat=continue,
         ~f_any=continue,
+        ~f_proof=continue,
         x,
       ) => {
     let _ = (f_exp, f_pat, f_typ, f_tpat, f_rul);
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1197,6 +1273,7 @@ and MPat: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let typ_map_term =
       Typ.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1209,6 +1286,7 @@ and MPat: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     let rec rec_call = ({term, _} as mp: t) => {
       ...mp,
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1239,6 +1378,7 @@ and StepperFilterKind: {
       ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
       ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
       ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
+      ~f_proof: (Proof.t => Proof.t, Proof.t) => Proof.t=?,
       t
     ) =>
     t;
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1270,6 +1410,7 @@ and StepperFilterKind: {
         ~f_sig=continue,
         ~f_mpat=continue,
         ~f_any=continue,
+        ~f_proof=continue,
       ) => {
     let exp_map_term =
       Exp.map_term(
```

</details>

<details>
<summary><code>src/language/term/TermBase.re</code></summary>

<!-- changetour:hunk file="src/language/term/TermBase.re" baseBlob="cae98046f50cbef9856c71eeb25051ccb3420234" -->

```diff
@@ -1282,6 +1423,7 @@ and StepperFilterKind: {
         ~f_sig,
         ~f_mpat,
         ~f_any,
+        ~f_proof,
       );
     (
       fun
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -23,7 +23,6 @@ type cls =
   | Projector
   | Rec
   | Poly
-  | ProofOf
   | ProdProjection
   | ProdExtension
   | Sig;
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -98,7 +97,6 @@ let cls_of_term: Grammar.typ_term('a) => cls =
   | Sum(_) => Sum
   | Rec(_) => Rec
   | Poly(_) => Poly
-  | ProofOf(_) => ProofOf
   | ProdProjection(_) => ProdProjection
   | ProdExtension(_) => ProdExtension
   | Sig(_) => Sig;
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -125,7 +123,6 @@ let show_cls: cls => string =
   | Projector => "Projector type"
   | Rec => "Recursive type"
   | Poly => "Type quantifier"
-  | ProofOf => "Proof type"
   | ProdProjection => "Tuple projection"
   | ProdExtension => "Tuple extension"
   | Sig => "Signature type";
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -146,7 +143,6 @@ let rec is_arrow = (typ: t) => {
   | Var(_)
   | Sum(_)
   | Poly(_)
-  | ProofOf(_)
   | Rec(_)
   | ProdProjection(_)
   | ProdExtension(_)
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -161,8 +157,7 @@ let rec has_fun = (typ: t) =>
   | TupLabel(_, typ)
   | ProdProjection(typ, _) => has_fun(typ)
   | Arrow(_)
-  | Poly(_)
-  | ProofOf(_) => true
+  | Poly(_) => true
   | Unknown(_)
   | Atom(_)
   | DrvQuoteTy(_)
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -247,7 +242,6 @@ let rec strip_wrappers = (ty: t): t =>
   | TupLabel(_)
   | Rec(_)
   | Poly(_)
-  | ProofOf(_)
   | ProdProjection(_)
   | ProdExtension(_)
   | Sig(_) => ty
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -275,7 +269,6 @@ let rec match_tup_optional_label = (ty: t) =>
   | Label(_)
   | Rec(_)
   | Poly(_)
-  | ProofOf(_)
   | ProdProjection(_)
   | ProdExtension(_)
   | Sig(_) => None
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -307,7 +300,6 @@ let rec free_vars = (~bound=[], ty: t): list(Var.t) =>
   | Rec(x, ty)
   | Poly(x, ty) =>
     free_vars(~bound=(x |> TPat.tyvar_of_utpat |> Option.to_list) @ bound, ty)
-  | ProofOf(_) => []
   | Sig(_) => []
   };
 
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -346,7 +338,6 @@ let rec count_unknowns = (ty: t): int =>
   | Parens(ty)
   | Projector(_, ty) => count_unknowns(ty)
   | Poly(_, ty) => count_unknowns(ty)
-  | ProofOf(_) => 0
   | ExplicitNonlabel
   | Label(_) => 0
   | TupLabel(_, ty) => count_unknowns(ty)
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -419,7 +410,6 @@ let rec subst = (s: t, x: TPat.t, ty: t): t => {
       ProdProjection(subst(s, x, t1), subst(s, x, t2)) |> rewrap
     | ProdExtension(t1, t2) =>
       ProdExtension(subst(s, x, t1), subst(s, x, t2)) |> rewrap
-    | ProofOf(e) => ProofOf(e) |> rewrap
     | Sig(_) => ty
     | DrvQuoteTy(_) => ty
     };
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -457,7 +447,6 @@ let non_contractive = (ty: t): option(TPat.t) => {
     | Label(_)
     | TupLabel(_)
     | Poly(_)
-    | ProofOf(_)
     | ProdProjection(_)
     | ProdExtension(_)
     | Sig(_) => None
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -491,7 +480,6 @@ let rec unroll = (ty: t): option(t) =>
   | Parens(_)
   | Projector(_)
   | Poly(_)
-  | ProofOf(_)
   | ProdProjection(_)
   | ProdExtension(_)
   | Sig(_) => Some(ty)
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -723,7 +711,6 @@ let rec normalize = (~rec_counter=0, ~expand=_ => true, ctx: Ctx.t, ty: t): t =>
     Rec(tpat, normalize(Ctx.extend_dummy_tvar(ctx, tpat), ty)) |> rewrap
   | Poly(name, ty) =>
     Poly(name, normalize(Ctx.extend_dummy_tvar(ctx, name), ty)) |> rewrap
-  | ProofOf(_) => ty // Todo: should we normalize this?
   | Sig(items) =>
     /* Desugar signature to labeled tuple type:
        { let x : Int; let y : Bool } => (x=Int, y=Bool)
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -814,8 +801,7 @@ let rec desugar_sig = (ctx: Ctx.t, ty: t): t => {
   | DrvQuoteTy(_)
   | Var(_)
   | ExplicitNonlabel
-  | Label(_)
-  | ProofOf(_) => ty
+  | Label(_) => ty
   };
 };
 
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -837,8 +823,7 @@ let has_fun_up_to_aliases = (ctx: Ctx.t, ty: t): bool => {
         | TupLabel(_, t)
         | ProdProjection(t, _) => go(~depth=depth + 1, ctx, t)
         | Arrow(_)
-        | Poly(_)
-        | ProofOf(_) => true
+        | Poly(_) => true
         | Var(x) =>
           switch (Ctx.lookup_alias(ctx, x)) {
           | Some(t) => go(~depth=depth + 1, ctx, t)
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -1118,9 +1103,6 @@ let rec meet =
     let+ ty = meet'(ty1, ty2);
     List(ty) |> temp;
   | (List(_), _) => None
-  | (ProofOf(e1), ProofOf(e2)) =>
-    Equality.semantic.exp(e1, e2) ? Some(ty1) : None
-  | (ProofOf(_), _) => None
   // We would prefer for this to be a sort difference and never appear in a meet.
   // These get marked in statics but that does not remove them from the utyp's propagated on parents.
   | (ExplicitNonlabel, _) => None
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -1145,7 +1127,6 @@ let rec match_synswitch = (t1: t, t2: t) => {
   | (ExplicitNonlabel, _)
   | (Var(_), _)
   | (Rec(_), _)
-  | (ProofOf(_), _)
   | (ProdProjection(_), _)
   | (ProdExtension(_), _) => t1
   // These might
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -1224,7 +1205,6 @@ let rec get_sum_constructors = (ctx: Ctx.t, ty: t): option(sum_map) => {
       | Projector(_)
       | Rec(_)
       | Poly(_)
-      | ProofOf(_)
       | ProdProjection(_)
       | ProdExtension(_)
       | Sig(_) => None
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -1247,7 +1227,6 @@ let rec is_syn = (ty: t): bool =>
   | Var(_)
   | Rec(_)
   | Poly(_)
-  | ProofOf(_)
   | List(_)
   | Arrow(_)
   | Prod(_)
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -1271,7 +1250,6 @@ let rec is_ana_atom = (ty: t) =>
   | Var(_)
   | Rec(_)
   | Poly(_)
-  | ProofOf(_)
   | List(_)
   | Arrow(_)
   | Prod(_)
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -1289,7 +1267,6 @@ let rec is_syn_plus = (ty: t): bool =>
   | Unknown(SynSwitch) => true
   | Arrow(t1, t2) => is_syn(t1) && is_syn_plus(t2)
   | Poly(_, t) => is_syn(t)
-  | ProofOf(_)
   | Unknown(_)
   | Atom(_)
   | DrvQuoteTy(_)
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -1326,7 +1303,6 @@ let rec needs_parens = (ty: t): bool =>
   | Label(_)
   | DrvQuoteTy(_)
   | List(_) /* is already wrapped in [] */
-  | ProofOf(_)
   | Var(_) => false
   | ProdProjection(_, _)
   | ProdExtension(_, _)
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -1394,7 +1370,6 @@ let rec pretty_print = (ty: t): string =>
     "rec " ++ pretty_print_tvar(tv) ++ " -> " ++ pretty_print(t)
   | Poly(tv, t) =>
     "poly " ++ pretty_print_tvar(tv) ++ " -> " ++ pretty_print(t)
-  | ProofOf(_e) => "yes <e> indeed"
   | Sig(items) =>
     let sig_item_str = (item: Sig.t) =>
       switch (item.term) {
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -1488,7 +1463,6 @@ let all_ids = (ty: t): list(Id.t) => {
     | Label(_)
     | ExplicitNonlabel
     | Var(_)
-    | ProofOf(_)
     | Sig(_) => ()
     };
   };
```

</details>

<details>
<summary><code>src/language/term/Typ.re</code></summary>

<!-- changetour:hunk file="src/language/term/Typ.re" baseBlob="d58350ebe1926aaff8a442be10572b245be2d86a" -->

```diff
@@ -1590,9 +1564,6 @@ let rec diff =
   | (Poly(tp1, t1), Poly(tp2, t2)) when Equality.syntactic.tpat(tp1, tp2) =>
     diff(~ctx?, t1, t2)
   | (Poly(_), _) => get_ids()
-  | (ProofOf(e1), ProofOf(e2)) =>
-    Equality.syntactic.exp(e1, e2) ? [] : get_ids()
-  | (ProofOf(_), _) => get_ids()
   | (Arrow(t1a, t1b), Arrow(t2a, t2b)) =>
     diff(~ctx?, t1a, t2a) @ diff(~ctx?, t1b, t2b)
   | (Arrow(_), _) => get_ids()
```

</details>

<details>
<summary><code>src/menhirParser/AST.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/AST.re" baseBlob="3d6cfadccc7405c78dccbf1b632290b914f10df6" -->

```diff
@@ -99,7 +99,6 @@ type typ =
   | InvalidTyp(string)
   | PolyType(tpat, typ)
   | RecType(tpat, typ)
-  | ProofOfType(exp)
   | LabelType(string)
   | ExplicitNonlabel
   | TupLabelType(typ, typ)
```

</details>

<details>
<summary><code>src/menhirParser/AST.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/AST.re" baseBlob="3d6cfadccc7405c78dccbf1b632290b914f10df6" -->

```diff
@@ -855,7 +859,7 @@ let rec shrink_exp: QCheck.Shrink.t(exp) =
             let* shrunk = shrink_pat(p);
             return(Let(shrunk, e1, e2));
           }
-        | Theorem(p, e1, e2) =>
+        | Theorem(p, e1, pf, e2) =>
           of_list([e1, e2])
           <+> (
             switch (pat_typ_opt(p)) {
```

</details>

<details>
<summary><code>src/menhirParser/AST.re</code> · The menhir AST shrinker follows the four-child theorem.</summary>

<!-- changetour:hunk file="src/menhirParser/AST.re" summary="The menhir AST shrinker follows the four-child theorem." baseBlob="3d6cfadccc7405c78dccbf1b632290b914f10df6" -->

```diff
@@ -865,19 +869,16 @@ let rec shrink_exp: QCheck.Shrink.t(exp) =
           )
           <+> {
             let* shrunk = shrink_exp(e1);
-            return(Theorem(p, shrunk, e2));
+            return(Theorem(p, shrunk, pf, e2));
           }
           <+> {
             let* shrunk = shrink_exp(e2);
-            return(Theorem(p, e1, shrunk));
+            return(Theorem(p, e1, pf, shrunk));
           }
           <+> {
             let* shrunk = shrink_pat(p);
-            return(Theorem(shrunk, e1, e2));
+            return(Theorem(shrunk, e1, pf, e2));
           }
-        | ProofObject(t) =>
-          let* shrunk = shrink_exp(t);
-          return(ProofObject(shrunk));
         | ForallExp(pat, e) =>
           return(e)
           <+> (
```

</details>

<details>
<summary><code>src/menhirParser/AST.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/AST.re" baseBlob="3d6cfadccc7405c78dccbf1b632290b914f10df6" -->

```diff
@@ -1361,9 +1362,6 @@ and shrink_typ: QCheck.Shrink.t(typ) =
             return(RecType(tpat, shrunk));
           }
         | ExplicitNonlabel => return(ExplicitNonlabel: typ)
-        | ProofOfType(e) =>
-          let* shrunk = shrink_exp(e);
-          return(ProofOfType(shrunk));
         | LabelType(x) =>
           shrink_non_empty_string(x) >|= ((x: string) => LabelType(x))
         | TupLabelType(t1, t2) =>
```

</details>

<details>
<summary><code>src/menhirParser/Conversion.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" baseBlob="11f85dd58141cc0e31dba81a54b64b6685eaa42c" -->

```diff
@@ -523,7 +526,6 @@ and Typ: {
       sum(converted_terms);
     | PolyType(tp, t) => poly(TPat.of_menhir_ast(tp), of_menhir_ast(t))
     | RecType(tp, t) => rec_(TPat.of_menhir_ast(tp), of_menhir_ast(t))
-    | ProofOfType(e) => proof_of(Exp.of_menhir_ast(e))
     | Sig(items) => {
         annotation: false,
         term: Sig(List.map(~f=SigItem.of_menhir_ast, items)),
```

</details>

<details>
<summary><code>src/menhirParser/Conversion.re</code></summary>

<!-- changetour:hunk file="src/menhirParser/Conversion.re" baseBlob="11f85dd58141cc0e31dba81a54b64b6685eaa42c" -->

```diff
@@ -558,7 +560,6 @@ and Typ: {
     | Unknown(p) => UnknownType(of_core_type_provenance(p))
     | Poly(tp, t) => PolyType(TPat.of_core(tp), of_core(t))
     | Rec(tp, t) => RecType(TPat.of_core(tp), of_core(t))
-    | ProofOf(e) => ProofOfType(Exp.of_core(e))
     | Parens(t) => ParenTyp(of_core(t))
     | Label(s) => LabelType(s)
     | ExplicitNonlabel => (ExplicitNonlabel: AST.typ)
```

</details>

<details>
<summary><code>src/util/Calc.re</code></summary>

<!-- changetour:hunk file="src/util/Calc.re" baseBlob="ea2f527c2c30132d4747a256da2225c270d82609" -->

```diff
@@ -49,6 +49,12 @@ let get_value = (x: t('a)): 'a =>
   | NewValue(x) => x
   };
 
+let map = (f: 'a => 'b, x: t('a)): t('b) =>
+  switch (x) {
+  | OldValue(x) => OldValue(f(x))
+  | NewValue(x) => NewValue(f(x))
+  };
+
 let map_if_new = (f: 'a => 'a, x: t('a)): t('a) =>
   switch (x) {
   | OldValue(x) => OldValue(x)
```

</details>

<details>
<summary><code>src/web/app/editors/EditorUtil.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/EditorUtil.re" baseBlob="1d21224a1e1269a1b16516aa4e2e6f2b080795ae" -->

```diff
@@ -53,7 +53,6 @@ let rec append_exp = (e1: Language.Exp.t, e2: Language.Exp.t): Language.Exp.t =>
   | BinOp(_)
   | BuiltinFun(_)
   | Asc(_)
-  | ProofObject(_)
   | Module(_)
   | ModuleExp(_)
   | Match(_) => mk_fresh(Seq(e1, e2))
```

</details>

<details>
<summary><code>src/web/app/editors/EditorUtil.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/EditorUtil.re" baseBlob="1d21224a1e1269a1b16516aa4e2e6f2b080795ae" -->

```diff
@@ -66,9 +65,9 @@ let rec append_exp = (e1: Language.Exp.t, e2: Language.Exp.t): Language.Exp.t =>
   | Let(p, edef, ebody) =>
     let ebody' = append_exp(ebody, e2);
     mk(Let(p, edef, ebody'), e1);
-  | Theorem(p, thm, ebody) =>
+  | Theorem(p, thm, pf, ebody) =>
     let ebody' = append_exp(ebody, e2);
-    mk(Theorem(p, thm, ebody'), e1);
+    mk(Theorem(p, thm, pf, ebody'), e1);
   | TyAlias(tp, tdef, ebody) =>
     let ebody' = append_exp(ebody, e2);
     mk(TyAlias(tp, tdef, ebody'), e1);
```

</details>

<details>
<summary><code>src/web/app/editors/result/StepperEditor.re</code> · The old StepperEditor is deleted.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/StepperEditor.re" summary="The old StepperEditor is deleted." baseBlob="b9b965817dad8a84eeac8af0d00e6fabfbb5c407" -->

```diff
@@ -1,161 +0,0 @@
-open Util;
-open Haz3lcore;
-open Poly;
-
-/* This file follows conventions in [docs/ui-architecture.md] */
-
-module Model = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t = {
-    // Updated
-    editor: CodeSelectable.Model.t,
-    // Read-only
-    taken_steps: list(Id.t),
-    next_steps: list(Id.t),
-    refls: list(Id.t),
-  };
-};
-
-module Update = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t = CodeSelectable.Update.t;
-};
-
-module Selection = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t = CodeSelectable.Selection.t;
-
-  let get_cursor_info = CodeSelectable.Selection.get_cursor_info;
-};
-
-module View = {
-  type event =
-    | MakeActive
-    | TakeStep(int)
-    | Refl(int);
-
-  let deco =
-      (
-        ~syntax: CachedSyntax.t,
-        ~font_metrics: FontMetrics.t,
-        ~inject: Update.t => Ui_effect.t(unit),
-        ~selected_id: option(Id.t),
-        signal: event => Ui_effect.t(unit),
-        model: Model.t,
-      ) => {
-    open WebUtil;
-
-    let next_steps =
-        (next_steps: list(Id.t), ~inject: int => Ui_effect.t(unit)) =>
-      next_steps
-      |> List.filter_map(~f=TermData.root_tile(_, syntax.term_data))
-      |> List.mapi(~f=(i, t: Tile.t) =>
-           div_c(
-             "step-next",
-             Arms.term(
-               ~attr=[Attr.on_mousedown(_ => inject(i))],
-               ~font_metrics,
-               ~syntax,
-               t,
-             ),
-           )
-         );
-
-    let taken_steps = (taken_steps: list(Id.t)) =>
-      taken_steps
-      |> List.filter_map(~f=TermData.root_tile(_, syntax.term_data))
-      |> List.map(~f=t =>
-           div_c("step-taken", Arms.term(~font_metrics, ~syntax, t))
-         );
-
-    let refl_steps =
-        (refl_steps: list(Id.t), ~inject: int => Ui_effect.t(unit)) =>
-      refl_steps
-      |> List.filter_map(~f=TermData.root_tile(_, syntax.term_data))
-      |> List.mapi(~f=(i, t: Tile.t) =>
-           div_c(
-             "step-refl",
-             Arms.term(
-               ~attr=[Attr.on_mousedown(_ => inject(i))],
-               ~font_metrics,
-               ~syntax,
-               t,
-             ),
-           )
-         );
-
-    taken_steps(model.taken_steps)
-    @ next_steps(model.next_steps, ~inject=x =>
-        {
-          open OptUtil.Syntax;
-          let+ range =
-            TermData.extreme_measures(
-              List.nth_exn(model.next_steps, x),
-              model.editor.editor.syntax.term_data,
-              model.editor.editor.syntax.measured,
-            );
-          Some(List.nth_exn(model.next_steps, x)) == selected_id
-            ? signal(TakeStep(x)) : inject(Select(PointToPoint(range)));
-        }
-        |> Option.value(~default=Ui_effect.Ignore)
-      )
-    @ refl_steps(model.refls, ~inject=x =>
-        {
-          open OptUtil.Syntax;
-          let+ range =
-            TermData.extreme_measures(
-              List.nth_exn(model.refls, x),
-              model.editor.editor.syntax.term_data,
-              model.editor.editor.syntax.measured,
-            );
-          Some(List.nth_exn(model.refls, x)) == selected_id
-            ? signal(Refl(x))
-            : {
-              inject(Select(PointToPoint(range)));
-            };
-        }
-        |> Option.value(~default=Ui_effect.Ignore)
-      );
-  };
-
-  /* Steppers don't support probe dynamics - expressions shown are
-     intermediate evaluation steps, not the main program being probed. */
-  let view =
-      (
-        ~globals: Globals.t,
-        ~inject,
-        ~signal: event => 'a,
-        ~overlays=[],
-        ~selected,
-        ~selected_id,
-        ~_dynamics: Language.Dynamics.Map.t=Language.Dynamics.Map.empty,
-        model: Model.t,
-      ) => {
-    CodeSelectable.View.view(
-      ~expand_selection=true,
-      ~dynamics=Language.Dynamics.Map.empty,
-      ~signal=
-        fun
-        | MakeActive => signal(MakeActive),
-      ~edit_mode=
-        EditMode.Editable({
-          inject,
-          escape: _ => Ui_effect.Ignore,
-          take_focus: _ => Ui_effect.Ignore,
-          focus: selected ? Some() : None,
-        }),
-      ~globals,
-      ~overlays=
-        overlays
-        @ deco(
-            ~syntax=model.editor.editor.syntax,
-            ~font_metrics=globals.font_metrics,
-            ~inject,
-            ~selected_id,
-            signal,
-            model,
-          ),
-      model.editor,
-    );
-  };
-};
```

</details>

<details>
<summary><code>src/web/app/editors/result/Theorems.re</code> · The old Theorems view is deleted.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" summary="The old Theorems view is deleted." baseBlob="ac120ce96bed577813d27de1220f817b1184deea" -->

```diff
@@ -1,383 +0,0 @@
-open Util;
-open Calc.Syntax;
-open Language;
-open Poly;
-
-module Model = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type theorem = {
-    name: string,
-    ctx: Calc.saved(Ctx.t),
-    env: Calc.saved(Environment.t(Exp.t)),
-    sem_ctx: Calc.saved(SemanticCtx.t),
-    goal_exp: Calc.saved(Exp.t),
-    stepper_view: StepperView.Model.t,
-  };
-
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent_theorem = {stepper_view: StepperView.Model.persistent};
-
-  let theorem_init = name => {
-    name,
-    ctx: Calc.Pending,
-    env: Calc.Pending,
-    sem_ctx: Calc.Pending,
-    goal_exp: Calc.Pending,
-    stepper_view: StepperView.Model.init,
-  };
-
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t = {
-    thm_map: Id.Map.t(theorem),
-    thms: Calc.saved(list(Id.t)),
-  };
-
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent = {thm_map: Id.Map.t(persistent_theorem)};
-
-  let init = {
-    thm_map: Id.Map.empty,
-    thms: Calc.Pending,
-  };
-
-  let persist = (model: t): persistent => {
-    thm_map:
-      Id.Map.map(
-        (thm: theorem) =>
-          {stepper_view: StepperView.Model.persist(thm.stepper_view)},
-        model.thm_map,
-      ),
-  };
-
-  let unpersist = (p: persistent): t => {
-    thm_map:
-      Id.Map.map(
-        (p_thm: persistent_theorem): theorem =>
-          {
-            name: "?",
-            ctx: Calc.Pending,
-            env: Calc.Pending,
-            sem_ctx: Calc.Pending,
-            goal_exp: Calc.Pending,
-            stepper_view: StepperView.Model.unpersist(p_thm.stepper_view),
-          },
-        p.thm_map,
-      ),
-    thms: Calc.Pending,
-  };
-
-  let get_score = (model: t): option((float, float)) => {
-    open OptUtil.Syntax;
-    let* thms = model.thms |> Calc.get_saved_opt;
-    let total = float_of_int(List.length(thms));
-    let correct =
-      List.fold_left(
-        ~f=
-          (acc, id) =>
-            acc
-            +. (
-              switch (Id.Map.find_opt(id, model.thm_map)) {
-              | Some(thm) =>
-                StepperView.Model.get_validity(thm.stepper_view)
-                == Some(true)
-                  ? 1.0 : 0.0
-              | None => 0.0
-              }
-            ),
-        ~init=0.0,
-        thms,
-      );
-    Some((correct, total));
-  };
-};
-
-module Update = {
-  open Updated;
-
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t =
-    | TheoremUpdate(int, StepperView.Update.t);
-
-  let update = (~settings, action, model: Model.t): Updated.t(Model.t) => {
-    let settings =
-      Settings.Model.{
-        ...settings,
-        core: {
-          ...settings.core,
-          evaluation: {
-            ...settings.core.evaluation,
-            enable_proof: true,
-            stepper_history: true,
-          },
-        },
-      };
-    switch (action) {
-    | TheoremUpdate(n, action) =>
-      let id_and_thm = {
-        open OptUtil.Syntax;
-        let* id = List.nth(model.thms |> Calc.get_saved([]), n);
-        let* thm = Id.Map.find_opt(id, model.thm_map);
-        Some((id, thm));
-      };
-      switch (id_and_thm) {
-      | Some((id, thm)) =>
-        let* stepper_view =
-          StepperView.Update.update(~settings, action, thm.stepper_view);
-        let thm_map =
-          Id.Map.add(
-            id,
-            {
-              ...thm,
-              stepper_view,
-            },
-            model.thm_map,
-          );
-        Model.{
-          ...model,
-          thm_map,
-        };
-      | None => model |> Updated.raise_invalid_action
-      };
-    };
-  };
-
-  let calculate =
-      (
-        ~settings: Calc.t(CoreSettings.t),
-        ~statics: Calc.t(Haz3lcore.CachedStatics.t),
-        ~dynamics: Calc.t(option(Dynamics.t)),
-        {thm_map, thms}: Model.t,
-      ) => {
-    let settings' = {
-      ...Calc.get_value(settings),
-      evaluation: {
-        ...Calc.get_value(settings).evaluation,
-        enable_proof: true,
-        stepper_history: true,
-      },
-    };
-    let settings =
-      switch (settings) {
-      | OldValue(_) => Calc.OldValue(settings')
-      | NewValue(_) => Calc.NewValue(settings')
-      };
-    let thms =
-      thms
-      |> {
-        let.calc dynamics = dynamics;
-        let theorems =
-          switch (dynamics) {
-          | None => []
-          | Some(d) => d.theorems
-          };
-        let theorems =
-          List.map(
-            ~f=
-              ((a, b, c, d)) => {
-                let d' = ProofRule.exp_to_rule(d);
-                (a, b, c, d');
-              },
-            theorems,
-          );
-        List.rev_map(~f=((id, _, _, _)) => id, theorems);
-      }
-      |> Calc.old_if_same'(thms);
-
-    // Calculate visible steppers
-    let thm_map =
-      dynamics
-      |> Calc.get_value
-      |> (
-        fun
-        | None => []
-        | Some(x) => x.theorems
-      )
-      |> List.map(~f=((a, b, c, d)) => {
-           let d' =
-             ProofRule.exp_to_rule(
-               d |> Substitution.in_exp(Environment.empty),
-             );
-           (a, b, c, d');
-         })
-      |> List.fold_left(
-           ~f=
-             (acc, (id, name, env', rule: ProofRule.t)) =>
-               Id.Map.update(
-                 id,
-                 (opt: option(Model.theorem)) => {
-                   let Model.{
-                     name: _,
-                     ctx,
-                     env,
-                     sem_ctx,
-                     goal_exp,
-                     stepper_view,
-                   } =
-                     Option.value(~default=Model.theorem_init("?"), opt);
-
-                   let goal_exp =
-                     Calc.set(
-                       ~eq=Exp.fast_equal_with_lexemes,
-                       rule |> ProofRule.conclusion_exp,
-                       goal_exp,
-                     );
-
-                   let ctx =
-                     ctx
-                     |> {
-                       let.calc statics = statics;
-                       statics.info_map
-                       |> Statics.Map.ctx_of(id)
-                       |> Option.value(~default=Ctx.empty)
-                       |> List.fold_left(
-                            ~f=Ctx.extend,
-                            ~init=_,
-                            rule.bindings |> List.rev,
-                          );
-                     };
-
-                   let env = Calc.set(~eq=Environment.id_equal, env', env);
-
-                   let sem_ctx =
-                     sem_ctx
-                     |> {
-                       let.calc ctx = ctx
-                       and.calc env = env;
-                       SemanticCtx.of_ctx_and_env(ctx, env);
-                     };
-
-                   let stepper_view =
-                     StepperView.Update.calculate(
-                       ~settings,
-                       ~ctx=sem_ctx,
-                       ~ana=Calc.OldValue(Typ.fresh(Atom(Bool))),
-                       goal_exp,
-                       stepper_view,
-                     );
-
-                   Some({
-                     name,
-                     ctx: ctx |> Calc.save,
-                     env: env |> Calc.save,
-                     sem_ctx: sem_ctx |> Calc.save,
-                     goal_exp: goal_exp |> Calc.save,
-                     stepper_view,
-                   });
-                 },
-                 acc,
-               ),
-           ~init=thm_map,
-         );
-
-    Model.{
-      thm_map,
-      thms: thms |> Calc.save,
-    };
-  };
-};
-
-module Focus = {
-  open Cursor;
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t = (int, StepperView.Focus.t);
-
-  let get_cursor_info = (~inject, ~focus: t, model: Model.t) => {
-    let id_and_thm = {
-      open OptUtil.Syntax;
-      let* id = List.nth(model.thms |> Calc.get_saved([]), focus |> fst);
-      let* thm = Id.Map.find_opt(id, model.thm_map);
-      Some((id, thm));
-    };
-    switch (id_and_thm) {
-    | Some((_id, thm)) =>
-      let+ c =
-        StepperView.Focus.get_cursor_info(
-          ~inject=x => inject(Update.TheoremUpdate(focus |> fst, x)),
-          ~focus=snd(focus),
-          thm.stepper_view,
-        );
-      Update.TheoremUpdate(focus |> fst, c);
-    | None => Cursor.empty
-    };
-  };
-};
-
-module View = {
-  open WebUtil;
-
-  let view =
-      (
-        ~globals: Globals.t,
-        ~take_focus: Focus.t => Ui_effect.t(unit),
-        ~inject: Update.t => Ui_effect.t(unit),
-        ~selected: option(Focus.t),
-        model: Model.t,
-      ) => {
-    let globals = {
-      ...globals,
-      settings: {
-        ...globals.settings,
-        core: {
-          ...globals.settings.core,
-          evaluation: {
-            ...globals.settings.core.evaluation,
-            enable_proof: true,
-            stepper_history: true,
-          },
-        },
-      },
-    };
-    switch (model.thms |> Calc.get_saved([])) {
-    | [] => []
-    | xs =>
-      List.mapi(
-        ~f=
-          (idx, id) => {
-            let Model.{stepper_view, name, _} =
-              Id.Map.find(id, model.thm_map);
-            let status =
-              switch (StepperView.Model.get_validity(stepper_view)) {
-              | Some(true) =>
-                Node.div(
-                  ~attrs=[Attr.classes(["theorem-status", "true"])],
-                  [Node.text("proven true")],
-                )
-              | Some(false)
-              | None =>
-                Node.div(
-                  ~attrs=[Attr.classes(["theorem-status", "unknown"])],
-                  [Node.text("incomplete")],
-                )
-              };
-            let header =
-              WebUtil.div_c(
-                "theorem-header",
-                [
-                  Node.strong([Node.text("Proof of theorem ")]),
-                  Node.text(name),
-                  status,
-                ],
-              );
-            let stepper =
-              StepperView.View.view(
-                ~globals,
-                ~signal=
-                  fun
-                  | MakeActive(f) => take_focus((idx, f))
-                  | HideStepper => Ui_effect.Ignore,
-                ~inject=a => inject(Update.TheoremUpdate(idx, a)),
-                ~selected=
-                  switch (selected) {
-                  | Some((idx', s)) when idx == idx' => Some(s)
-                  | _ => None
-                  },
-                ~is_toplevel=false,
-                stepper_view,
-              );
-            div_c("theorem", [header, ...stepper]);
-          },
-        xs,
-      )
-    };
-  };
-};
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/AlgebriteStep.re</code> · Deleted with the old stepper.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/AlgebriteStep.re" summary="Deleted with the old stepper." baseBlob="8cca1d605c27499d238ec29ce1cd371d314cda1f" -->

```diff
@@ -1,143 +0,0 @@
-open Util;
-open Language;
-open StepInterface;
-open OptUtil.Syntax;
-open Calc.Syntax;
-
-/* Types are defined outside the functor to make it
-   easier to use them in other files. */
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type model'('stepper) = {
-  at_idx: int,
-  at_exp: Exp.t,
-  with_exp: Exp.t,
-  next_exp: Calc.saved(Exp.t),
-};
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type persistent'('stepper) = {
-  at_idx: int,
-  at_exp: Exp.t,
-  with_exp: Exp.t,
-};
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type action'('step) =
-  |;
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type focus'('step) =
-  |;
-
-/* The methods in this file, like the other step files, are
-   parameterized by a Stepper module that implements the
-   stepper interface. This allows us to use steppers inside
-   steps inside steppers. The lines below can be copied as
-   boilerplate to other steps.*/
-module F =
-       (Stepper: STEPPER)
-
-         : (
-           STEP with
-             type model = model'(Stepper.model) and
-             type persistent = persistent'(Stepper.persistent) and
-             type action = action'(Stepper.action) and
-             type focus = focus'(Stepper.focus)
-       ) => {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type model = model'(Stepper.model);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent = persistent'(Stepper.persistent);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type action = action'(Stepper.action);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type focus = focus'(Stepper.focus);
-
-  let persist = (model: model): persistent => {
-    {
-      at_idx: model.at_idx,
-      at_exp: model.at_exp,
-      with_exp: model.with_exp,
-    };
-  };
-
-  let unpersist = (p: persistent): model => {
-    {
-      at_idx: p.at_idx,
-      at_exp: p.at_exp,
-      with_exp: p.with_exp,
-      next_exp: Calc.Pending,
-    };
-  };
-
-  let update = (~settings as _: Settings.t, action: action, _model: model) =>
-    switch (action) {
-    | _ => .
-    };
-
-  let calculate =
-      (
-        ~settings as _: Calc.t(CoreSettings.t),
-        ~hidden: Calc.saved(bool),
-        ~exp: Calc.t(Exp.t),
-        ~ctx as _: Calc.t(SemanticCtx.t),
-        ~editor as _: Calc.t(CodeSelectable.Model.t),
-        ~info_map as _,
-        ~ana as _,
-        model: model,
-      ) => {
-    let {at_idx, at_exp, with_exp, next_exp} = model;
-    let+ next_exp =
-      next_exp
-      |> Calc.map_saved(Option.some)
-      |> {
-        let.calc exp = exp;
-        let* e = ProofHacks.nth_exp(at_exp, at_idx, exp);
-        Some(ProofHacks.replace_exp_id(e |> DHExp.rep_id, exp, with_exp));
-      }
-      |> Calc.to_option;
-    (
-      {
-        at_idx,
-        at_exp,
-        with_exp,
-        next_exp: next_exp |> Calc.save,
-      },
-      hidden |> Calc.set(false),
-      Some(next_exp),
-      Calc.OldValue(Some(true)),
-    );
-  };
-
-  let get_cursor_info = (~inject as _, ~focus: focus, _model: model) =>
-    switch (focus) {
-    | _ => .
-    };
-
-  let view_justification =
-      (
-        ~globals as _: Globals.t,
-        ~focus as _: option(focus),
-        ~inject as _: action => Ui_effect.t(unit),
-        ~take_focus as _: focus => Ui_effect.t(unit),
-        ~hide_stepper as _: Ui_effect.t(unit),
-        ~undo as _: option(Ui_effect.t(unit)),
-        ~is_toplevel as _: bool,
-        _m: model,
-      ) =>
-    WebUtil.Node.text("algebra");
-
-  let view_content =
-      (
-        ~globals as _: Globals.t,
-        ~focus as _: option(focus),
-        ~inject as _: action => Ui_effect.t(unit),
-        ~take_focus as _: focus => Ui_effect.t(unit),
-        ~hide_stepper as _: Ui_effect.t(unit),
-        ~undo as _: option(Ui_effect.t(unit)),
-        ~is_toplevel as _: bool,
-        _model: model,
-      ) =>
-    [];
-};
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/AssumptionBox.re</code> · Deleted with the old stepper.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/AssumptionBox.re" summary="Deleted with the old stepper." baseBlob="737a870c172b036f97028bb21791d1c0d8f5a3e8" -->

```diff
@@ -1,80 +0,0 @@
-open Util;
-open Language;
-open WebUtil;
-
-type proof_event =
-  | EqualityLeft(string)
-  | EqualityRight(string);
-
-module Model = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t = {ctx_entry: ProofCtx.entry};
-};
-
-module View = {
-  let view =
-      (
-        ~globals: Globals.t,
-        ~info_map,
-        ~env: Environment.t(Exp.t),
-        ~active_selection:
-           option((Exp.t, list(Var.t), proof_event => Ui_effect.t(unit))),
-        model: Model.t,
-      ) => {
-    let equality_buttons =
-      switch (model.ctx_entry.rule.conclusion) {
-      | Equality(_) =>
-        let (l, r) =
-          switch (active_selection) {
-          | _ when model.ctx_entry.is_captured => (None, None) // TODO[Matt]: tooltip explaining why disabled
-          | Some((exp, _vars, signal)) =>
-            let exp = exp |> DHExp.strip_ascriptions;
-            let (l, r) =
-              ProofRule.can_eq(~info_map, ~env, model.ctx_entry.rule, exp);
-            (
-              Option.map(
-                ~f=_ => signal(EqualityLeft(model.ctx_entry.name)),
-                l,
-              ),
-              Option.map(
-                ~f=_ => signal(EqualityRight(model.ctx_entry.name)),
-                r,
-              ),
-            );
-          | None => (None, None)
-          };
-        [
-          Widgets.button_d(
-            // TODO[Matt]: tooltip
-            Node.text("<=="),
-            l |> Option.value(~default=Ui_effect.Ignore),
-            ~disabled=model.ctx_entry.is_captured || Option.is_none(l),
-          ),
-          Widgets.button_d(
-            // TODO[Matt]: tooltip
-            Node.text("==>"),
-            r |> Option.value(~default=Ui_effect.Ignore),
-            ~disabled=model.ctx_entry.is_captured || Option.is_none(r),
-          ),
-        ];
-      | _ => []
-      };
-    div_c(
-      "assumption-box",
-      equality_buttons
-      @ [
-        Node.text(model.ctx_entry.name ++ ": "),
-        CodeViewable.view_any(
-          ~globals,
-          ~settings=
-            Haz3lcore.ExpToSegment.Settings.of_core(
-              ~inline=true,
-              ~fold_fn_bodies=`Text,
-              globals.settings.core,
-            ),
-          Exp(model.ctx_entry.exp),
-        ),
-      ],
-    );
-  };
-};
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/AxiomStep.re</code> · Deleted with the old stepper.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/AxiomStep.re" summary="Deleted with the old stepper." baseBlob="49552640994eb702061e3af45389d6fe7eda8e53" -->

```diff
@@ -1,174 +0,0 @@
-open Util;
-open Language;
-open StepInterface;
-open OptUtil.Syntax;
-open Calc.Syntax;
-
-/* Types are defined outside the functor to make it
-   easier to use them in other files. */
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type model'('stepper) = {
-  name: string,
-  at_idx: int,
-  at_exp: Exp.t,
-  direction: Direction.t,
-  equality: string,
-  next_exp: Calc.saved(Exp.t),
-};
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type persistent'('stepper) = {
-  name: string,
-  at_idx: int,
-  at_exp: Exp.t,
-  direction: Direction.t,
-  equality: string,
-};
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type action'('step) =
-  |;
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type focus'('step) =
-  |;
-
-/* The methods in this file, like the other step files, are
-   parameterized by a Stepper module that implements the
-   stepper interface. This allows us to use steppers inside
-   steps inside steppers. The lines below can be copied as
-   boilerplate to other steps.*/
-module F =
-       (Stepper: STEPPER)
-
-         : (
-           STEP with
-             type model = model'(Stepper.model) and
-             type persistent = persistent'(Stepper.persistent) and
-             type action = action'(Stepper.action) and
-             type focus = focus'(Stepper.focus)
-       ) => {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type model = model'(Stepper.model);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent = persistent'(Stepper.persistent);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type action = action'(Stepper.action);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type focus = focus'(Stepper.focus);
-
-  let persist = (model: model): persistent => {
-    {
-      name: model.name,
-      at_idx: model.at_idx,
-      at_exp: model.at_exp,
-      direction: model.direction,
-      equality: model.equality,
-    };
-  };
-
-  let unpersist = (p: persistent): model => {
-    {
-      name: p.name,
-      at_idx: p.at_idx,
-      at_exp: p.at_exp,
-      direction: p.direction,
-      equality: p.equality,
-      next_exp: Calc.Pending,
-    };
-  };
-
-  let update = (~settings as _: Settings.t, action: action, _model: model) =>
-    switch (action) {
-    | _ => .
-    };
-
-  let calculate =
-      (
-        ~settings as _: Calc.t(CoreSettings.t),
-        ~hidden: Calc.saved(bool),
-        ~exp: Calc.t(Exp.t),
-        ~ctx: Calc.t(SemanticCtx.t),
-        ~editor as _: Calc.t(CodeSelectable.Model.t),
-        ~info_map,
-        ~ana as _,
-        model: model,
-      ) => {
-    let {name, at_idx, at_exp, direction, equality, next_exp} = model;
-    let+ next_exp =
-      next_exp
-      |> Calc.map_saved(Option.some)
-      |> {
-        let.calc exp = exp
-        and.calc ctx = ctx
-        and.calc info_map = info_map;
-        let* e = ProofHacks.nth_exp(at_exp, at_idx, exp);
-        let proof_ctx =
-          ProofCtx.of_env(
-            ~builtins=Axioms.v,
-            ~ctx=SemanticCtx.get_ctx(ctx),
-            SemanticCtx.get_env(ctx),
-          );
-        let* proofrule = ProofCtx.lookup_rule(equality, proof_ctx);
-        let (l, r) =
-          ProofRule.can_eq(
-            ~info_map,
-            ~env=SemanticCtx.get_env(ctx),
-            proofrule,
-            e,
-          );
-        let* with_exp =
-          switch (direction) {
-          | Left => l
-          | Right => r
-          };
-        Some(ProofHacks.replace_exp_id(e |> DHExp.rep_id, exp, with_exp));
-      }
-      |> Calc.to_option;
-    (
-      {
-        name,
-        at_idx,
-        at_exp,
-        direction,
-        equality,
-        next_exp: next_exp |> Calc.save,
-      },
-      hidden |> Calc.set(false),
-      Some(next_exp),
-      Calc.OldValue(Some(true)),
-    );
-  };
-
-  let get_cursor_info = (~inject as _, ~focus: focus, _model: model) =>
-    switch (focus) {
-    | _ => .
-    };
-
-  let view_justification =
-      (
-        ~globals as _: Globals.t,
-        ~focus as _: option(focus),
-        ~inject as _: action => Ui_effect.t(unit),
-        ~take_focus as _: focus => Ui_effect.t(unit),
-        ~hide_stepper as _: Ui_effect.t(unit),
-        ~undo as _: option(Ui_effect.t(unit)),
-        ~is_toplevel as _: bool,
-        m: model,
-      ) =>
-    WebUtil.Node.text(m.name);
-
-  let view_content =
-      (
-        ~globals as _: Globals.t,
-        ~focus as _: option(focus),
-        ~inject as _: action => Ui_effect.t(unit),
-        ~take_focus as _: focus => Ui_effect.t(unit),
-        ~hide_stepper as _: Ui_effect.t(unit),
-        ~undo as _: option(Ui_effect.t(unit)),
-        ~is_toplevel as _: bool,
-        _model: model,
-      ) =>
-    [];
-};
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/AxiomsBox.re</code> · Deleted with the old stepper.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/AxiomsBox.re" summary="Deleted with the old stepper." baseBlob="0c15a41ef38e4b8d344ee2d2ff5e79b5a8fba500" -->

```diff
@@ -1,181 +0,0 @@
-open Util;
-open WebUtil;
-open Calc.Syntax;
-open Language;
-
-module Model = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t = {
-    filter: Calc.t(string),
-    all_rules: Calc.saved(ProofCtx.t),
-    filtered_rewrites: Calc.saved(list(AssumptionBox.Model.t)),
-  };
-
-  let init = {
-    filter: Calc.NewValue(""),
-    all_rules: Calc.Pending,
-    filtered_rewrites: Calc.Pending,
-  };
-};
-
-module Update = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t =
-    | SetFilter(string);
-
-  let update = (~settings as _, action, model): Updated.t(Model.t) => {
-    switch (action) {
-    | SetFilter(filter) =>
-      Model.{
-        ...model,
-        filter: Calc.NewValue(filter),
-      }
-      |> Updated.return_quiet
-    };
-  };
-
-  let calculate =
-      (
-        ~info_map: Calc.t(Statics.Map.t),
-        ~ctx: Calc.t(SemanticCtx.t),
-        ~selected_exp: Calc.t(option(Exp.t)),
-        model: Model.t,
-      )
-      : Model.t => {
-    let all_rules =
-      model.all_rules
-      |> {
-        let.calc ctx = ctx;
-        let env = SemanticCtx.get_env(ctx);
-        let ctx = SemanticCtx.get_ctx(ctx);
-        ProofCtx.of_env(~builtins=Axioms.v, ~ctx, env);
-      };
-
-    let filtered_rewrites =
-      model.filtered_rewrites
-      |> {
-        let.calc all_rules = all_rules
-        and.calc ctx = ctx
-        and.calc filter = model.filter
-        and.calc selected_exp = selected_exp
-        and.calc info_map = info_map;
-
-        let all_assumption_boxes =
-          all_rules
-          |> (
-            String.equal(filter, "")
-              ? x => x
-              : List.filter(~f=({name, _}: ProofCtx.entry) =>
-                  StringUtil.subseq_search(name, filter)
-                )
-          )
-          |> List.map(~f=ctx_entry =>
-               AssumptionBox.Model.{ctx_entry: ctx_entry}
-             )
-          |> (
-            String.equal(filter, "")
-              ? List.filter(~f=(ab: AssumptionBox.Model.t) =>
-                  switch (selected_exp) {
-                  | Some(selected_exp) =>
-                    ProofRule.is_active(
-                      ~info_map,
-                      ~env=SemanticCtx.get_env(ctx),
-                      ab.ctx_entry.rule,
-                      selected_exp |> DHExp.strip_ascriptions,
-                    )
-                  | None => false
-                  }
-                )
-              : (x => x)
-          );
-
-        all_assumption_boxes;
-      };
-    {
-      filter: model.filter |> Calc.make_old,
-      all_rules: all_rules |> Calc.save,
-      filtered_rewrites: filtered_rewrites |> Calc.save,
-    };
-  };
-};
-
-module Selection = {
-  open Cursor;
-
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t = unit;
-
-  let get_cursor_info =
-      (~selection as (): t, _model: Model.t): cursor(Update.t) => {
-    empty;
-  };
-};
-
-module View = {
-  let view =
-      (
-        ~globals,
-        ~info_map,
-        ~env,
-        ~full_exp,
-        ~selected_exp,
-        ~inject: Update.t => Ui_effect.t(unit),
-        ~take_focus: Selection.t => Ui_effect.t(unit),
-        ~add_axiom_step:
-           (string, int, Exp.t, Direction.t, string) => Ui_effect.t(unit),
-        model: Model.t,
-      ) => {
-    let unpacked_rewrites =
-      model.filtered_rewrites
-      |> Calc.get_saved_exc(~print="view_step_rewrites");
-    [
-      Node.input(
-        ~attrs=[
-          Attr.value(model.filter |> Calc.get_value),
-          Attr.placeholder("search assumptions..."),
-          Attr.on_focus(_ => take_focus()),
-          Attr.on_input((_, s) => inject(SetFilter(s))),
-        ],
-        (),
-      ),
-    ]
-    @ List.map(
-        ~f=
-          (am: AssumptionBox.Model.t) =>
-            AssumptionBox.View.view(
-              ~globals,
-              ~info_map,
-              ~env,
-              ~active_selection=
-                Some((
-                  selected_exp,
-                  [],
-                  fun
-                  | AssumptionBox.EqualityLeft(e) => {
-                      add_axiom_step(
-                        am.ctx_entry.name,
-                        try(ProofHacks.exp_idx(selected_exp, full_exp)) {
-                        | _ => 0
-                        },
-                        selected_exp,
-                        Left,
-                        e,
-                      );
-                    }
-                  | AssumptionBox.EqualityRight(e) =>
-                    add_axiom_step(
-                      am.ctx_entry.name,
-                      try(ProofHacks.exp_idx(selected_exp, full_exp)) {
-                      | _ => 0
-                      },
-                      selected_exp,
-                      Right,
-                      e,
-                    ),
-                )),
-              am,
-            ),
-        unpacked_rewrites,
-      );
-  };
-};
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/ForallStep.re</code> · Deleted with the old stepper.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/ForallStep.re" summary="Deleted with the old stepper." baseBlob="bfd7f8384ab6d06942efbc867cddfb3f69a60335" -->

```diff
@@ -1,209 +0,0 @@
-open Util;
-open Language;
-open StepInterface;
-open OptUtil.Syntax;
-open Calc.Syntax;
-
-/* Types are defined outside the functor to make it
-   easier to use them in other files. */
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type model'('stepper) = {
-  inner_exp: Calc.saved(Exp.t),
-  inner_ctx: Calc.saved(SemanticCtx.t),
-  inner_stepper: 'stepper,
-  result_function: Calc.saved(Exp.t),
-};
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type persistent'('stepper) = {inner_stepper: 'stepper};
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type action'('step) =
-  | InnerExp('step);
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type focus'('step) =
-  | InnerExp('step);
-
-let init = init_step => {
-  inner_exp: Calc.Pending,
-  inner_ctx: Calc.Pending,
-  inner_stepper: init_step,
-  result_function: Calc.Pending,
-};
-
-/* The methods in this file, like the other step files, are
-   parameterized by a Stepper module that implements the
-   stepper interface. This allows us to use steppers inside
-   steps inside steppers. The lines below can be copied as
-   boilerplate to other steps.*/
-module F =
-       (Stepper: STEPPER)
-
-         : (
-           STEP with
-             type model = model'(Stepper.model) and
-             type persistent = persistent'(Stepper.persistent) and
-             type action = action'(Stepper.action) and
-             type focus = focus'(Stepper.focus)
-       ) => {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type model = model'(Stepper.model);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent = persistent'(Stepper.persistent);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type action = action'(Stepper.action);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type focus = focus'(Stepper.focus);
-
-  let persist = (model: model) => {
-    {inner_stepper: Stepper.persist(model.inner_stepper)};
-  };
-
-  let unpersist = (p: persistent) => {
-    {
-      inner_exp: Calc.Pending,
-      inner_ctx: Calc.Pending,
-      inner_stepper: Stepper.unpersist(p.inner_stepper),
-      result_function: Calc.Pending,
-    };
-  };
-
-  let update = (~settings: Settings.t, action: action, model: model) => {
-    Updated.(
-      switch (action) {
-      | InnerExp(a) =>
-        let* new_inner_step =
-          Stepper.update(~settings, a, model.inner_stepper);
-        {
-          ...model,
-          inner_stepper: new_inner_step,
-        };
-      }
-    );
-  };
-
-  let calculate =
-      (
-        ~settings: Calc.t(CoreSettings.t),
-        ~hidden: Calc.saved(bool),
-        ~exp: Calc.t(Exp.t),
-        ~ctx: Calc.t(SemanticCtx.t),
-        ~editor as _: Calc.t(CodeSelectable.Model.t),
-        ~info_map as _,
-        ~ana: Calc.t(Typ.t),
-        model: model,
-      ) => {
-    let {inner_exp, inner_ctx, inner_stepper, result_function} = model;
-    let+ (inner_ctx, inner_exp) =
-      (inner_ctx, inner_exp)
-      |> Calc.saved_pair
-      |> Calc.map_saved(Option.some)
-      |> {
-        let.calc exp = exp
-        and.calc ctx = ctx;
-        switch (exp |> Exp.term_of) {
-        | Fun(p, d1, t, _) =>
-          let t = OptUtil.get(() => Typ.fresh(Unknown(Internal)), t);
-          Some((SemanticCtx.add_from_pattern(ctx, p, t), d1));
-        | _ => None
-        };
-      }
-      |> Calc.to_option
-      |> Option.map(~f=Calc.to_pair);
-    let (inner_stepper, last, validity) =
-      Stepper.calculate(
-        ~settings,
-        ~ctx=inner_ctx,
-        ~exp=inner_exp,
-        ~ana,
-        inner_stepper,
-      );
-    let result_function =
-      result_function
-      |> {
-        let.calc last = last
-        and.calc exp = exp;
-        switch (exp |> Exp.term_of) {
-        | Fun(p, _, t, n) => DHExp.fresh(Fun(p, last, t, n))
-        | _ =>
-          DHExp.fresh(
-            Fun(
-              Pat.fresh(EmptyHole),
-              last,
-              Some(Typ.fresh(Unknown(Internal))),
-              None,
-            ),
-          )
-        };
-      };
-    (
-      {
-        inner_exp: inner_exp |> Calc.save,
-        inner_ctx: inner_ctx |> Calc.save,
-        inner_stepper,
-        result_function: result_function |> Calc.save,
-      },
-      hidden |> Calc.set(false),
-      Some(result_function),
-      validity,
-    );
-  };
-
-  let get_cursor_info = (~inject, ~focus: focus, model: model) =>
-    Cursor.(
-      switch (focus) {
-      | InnerExp(a) =>
-        let+ ci =
-          Stepper.get_cursor_info(
-            ~inject=a => inject(InnerExp(a): action),
-            ~focus=a,
-            model.inner_stepper,
-          );
-        (InnerExp(ci): action);
-      }
-    );
-
-  let view_justification =
-      (
-        ~globals as _: Globals.t,
-        ~focus as _: option(focus),
-        ~inject as _: action => Ui_effect.t(unit),
-        ~take_focus as _: focus => Ui_effect.t(unit),
-        ~hide_stepper as _: Ui_effect.t(unit),
-        ~undo as _: option(Ui_effect.t(unit)),
-        ~is_toplevel as _: bool,
-        _: model,
-      ) =>
-    WebUtil.Node.text("Forall Step");
-
-  let view_content =
-      (
-        ~globals: Globals.t,
-        ~focus: option(focus),
-        ~inject: action => Ui_effect.t(unit),
-        ~take_focus: focus => Ui_effect.t(unit),
-        ~hide_stepper: Ui_effect.t(unit),
-        ~undo as _: option(Ui_effect.t(unit)),
-        ~is_toplevel: bool,
-        model: model,
-      ) => {
-    let inner_stepper =
-      Stepper.view(
-        ~globals,
-        ~focus=
-          switch (focus) {
-          | Some(InnerExp(f)) => Some(f)
-          | None => None
-          },
-        ~inject=x => inject(InnerExp(x)),
-        ~take_focus=x => take_focus(InnerExp(x)),
-        ~hide_stepper,
-        ~is_toplevel,
-        model.inner_stepper,
-      );
-
-    inner_stepper;
-  };
-};
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/InductionCase.re</code> · Deleted with the old stepper.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/InductionCase.re" summary="Deleted with the old stepper." baseBlob="c404b66a63293e302e3de72c47a2b5c272e0d713" -->

```diff
@@ -1,393 +0,0 @@
-open Util;
-open Language;
-open Haz3lcore;
-open StepInterface;
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type model'('stepper) = {
-  // Updated
-  pattern: CodeEditable.Model.t,
-  // Calculated
-  elab_pattern: Calc.saved(Pat.t),
-  inner_exp: Calc.saved(Exp.t),
-  step: 'stepper,
-  last_exp: Calc.saved(Exp.t),
-  inner_ctx: Calc.saved(SemanticCtx.t),
-  hypotheses: Calc.saved(list((Binding.t, Exp.t))),
-  constraint_: Calc.saved(option(Coverage.Constraint.t)),
-};
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type persistent'('stepper) = {
-  pattern: CodeEditable.Model.persistent,
-  stepper: 'stepper,
-};
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type action'('stepper) =
-  | PatternUpdate(CodeEditable.Update.t)
-  | StepUpdate('stepper);
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type focus'('stepper) =
-  | Pattern(CodeSelectable.Selection.t)
-  | Stepper('stepper);
-
-module F = (Stepper: STEPPER) => {
-  type model = model'(Stepper.model);
-  type persistent = persistent'(Stepper.persistent);
-  type action = action'(Stepper.action);
-  type focus = focus'(Stepper.focus);
-
-  let init = {
-    pattern:
-      CodeEditable.Model.mk(Editor.Model.mk(Zipper.init(), ~root=Exp)),
-    elab_pattern: Calc.Pending,
-    inner_exp: Calc.Pending,
-    step: Stepper.init,
-    last_exp: Calc.Pending,
-    inner_ctx: Calc.Pending,
-    hypotheses: Calc.Pending,
-    constraint_: Calc.Pending,
-  };
-
-  let persist = (model: model) => {
-    {
-      pattern: CodeEditable.Model.persist(model.pattern),
-      stepper: Stepper.persist(model.step),
-    };
-  };
-
-  let unpersist = (p: persistent) => {
-    {
-      pattern: CodeEditable.Model.unpersist(p.pattern),
-      elab_pattern: Calc.Pending,
-      inner_exp: Calc.Pending,
-      step: Stepper.unpersist(p.stepper),
-      last_exp: Calc.Pending,
-      inner_ctx: Calc.Pending,
-      hypotheses: Calc.Pending,
-      constraint_: Calc.Pending,
-    };
-  };
-
-  let update = (~settings: Settings.t, action: action, model: model) => {
-    Updated.(
-      switch (action) {
-      | PatternUpdate(a) =>
-        let* new_pattern =
-          CodeEditable.Update.update(~settings, a, model.pattern);
-        {
-          ...model,
-          pattern: new_pattern,
-        };
-      | StepUpdate(a) =>
-        let* new_step = Stepper.update(~settings, a, model.step);
-        {
-          ...model,
-          step: new_step,
-        };
-      }
-    );
-  };
-
-  let calculate =
-      (
-        ~settings: Calc.t(CoreSettings.t),
-        ~elab_scrut: Calc.t(Exp.t),
-        ~scrut_co_ctx: Calc.t(CoCtx.t),
-        ~scrut_ty: Calc.t(Typ.t),
-        ~exp: Calc.t(Exp.t),
-        ~ctx: Calc.t(SemanticCtx.t),
-        ~info_map: Calc.t(Statics.Map.t),
-        ~ana: Calc.t(Typ.t),
-        model: model,
-      ) => {
-    let pattern =
-      CodeEditable.Update.calculate(
-        ~settings=Calc.get_value(settings),
-        ~dynamics=Dynamics.Map.empty,
-        ~is_edited=true, // This editor technically edits Exps, but we want a Pat, so we put it in a function to emulate that.
-        ~stitch=
-          x =>
-            x
-            |> ProofHacks.exp_to_pat
-            |> ProofHacks.add_wrapping_function(
-                 ~typ=scrut_ty |> Calc.get_value,
-               ),
-        ~is_dynamic_term=true,
-        model.pattern,
-      );
-
-    let elab_pattern =
-      Calc.set(
-        ~eq=Pat.fast_equal,
-        CodeEditable.Model.get_statics(pattern).elaborated
-        |> ProofHacks.remove_wrapping_function,
-        model.elab_pattern,
-      );
-
-    let (inner_ctx, inner_exp, hypotheses) =
-      (model.inner_ctx, model.inner_exp, model.hypotheses)
-      |> Calc.saved_3
-      |> {
-        open Calc.Syntax;
-        let.calc elab_pattern = elab_pattern
-        and.calc elab_scrut = elab_scrut
-        and.calc scrut_co_ctx = scrut_co_ctx
-        and.calc scrut_ty = scrut_ty
-        and.calc sem_ctx = ctx
-        and.calc info_map = info_map
-        and.calc exp = exp;
-
-        // 1. Find what variables the pattern adds to the scope, and
-        // add them to the env and ctx.
-        let added_variables =
-          elab_pattern |> Pat.bindings |> Binding.variable_names;
-        let sem_ctx =
-          SemanticCtx.add_from_pattern(sem_ctx, elab_pattern, scrut_ty);
-
-        // 2. Work out what the inner exp would be
-        // Note: this is an option in case some capture nonsense happens.
-        let inner_exp =
-          ProofHacks.replace_exp(
-            info_map,
-            elab_scrut,
-            scrut_co_ctx,
-            elab_pattern |> ProofHacks.pat_to_exp,
-            elab_pattern |> Pat.bindings |> CoCtx.of_bindings,
-            added_variables,
-            exp,
-          );
-
-        // 3. Create the case_equality assertion, and add to env and ctx if appropriate
-        // Note: if the LHS of case_eq is in any way captured by the added variables, then we cannot use it.
-        let is_case_eq_captured =
-          CoCtx.has_any(scrut_co_ctx, added_variables);
-        let case_eq =
-          is_case_eq_captured
-            ? None
-            : Some(
-                BinOp(
-                  Poly(Equals),
-                  elab_scrut,
-                  elab_pattern |> ProofHacks.pat_to_exp,
-                )
-                |> Exp.fresh
-                |> Substitution.in_exp(SemanticCtx.get_env(sem_ctx)),
-              );
-        let (sem_ctx, case_eq_name) =
-          switch (case_eq) {
-          | Some(case_eq) =>
-            SemanticCtx.add_hypothesis(sem_ctx, "case_eq", case_eq)
-            |> PairUtil.map_snd(Option.some)
-          | None => (sem_ctx, None)
-          };
-
-        // 4. Find the inductive hypotheses, and add to env and ctx
-        // Note: we do not add any IHs that are captured by the added variables. (This should happen iff the inner exp is captured)
-        let inductive_hypotheses =
-          ProofHacks.get_inductive_hypotheses(
-            CodeEditable.Model.get_statics(pattern).info_map,
-            scrut_ty,
-            elab_pattern,
-          )
-          |> List.filter_map(~f=h =>
-               ProofHacks.replace_exp(
-                 info_map,
-                 elab_scrut,
-                 scrut_co_ctx,
-                 h |> ProofHacks.pat_to_exp,
-                 h |> Pat.bindings |> CoCtx.of_bindings,
-                 added_variables,
-                 exp,
-               )
-             );
-        let (sem_ctx, ihs) =
-          List.fold_left(
-            ~f=
-              ((acc, ihs), h) =>
-                SemanticCtx.add_hypothesis(acc, "ih", h)
-                |> PairUtil.map_snd(x => [(x, h), ...ihs]),
-            ~init=(sem_ctx, []),
-            inductive_hypotheses,
-          );
-
-        let inner_exp =
-          inner_exp |> Option.value(~default=Exp.fresh(EmptyHole));
-
-        let case_eq_h =
-          switch (case_eq, case_eq_name) {
-          | (Some(e), Some(n)) => [(n, e)]
-          | _ => []
-          };
-        let hypotheses = case_eq_h @ ihs;
-
-        (sem_ctx, inner_exp, hypotheses);
-      }
-      |> Calc.to_3;
-
-    let (stepper, last_exp, validity) =
-      Stepper.calculate(
-        ~settings, // TODO: this is a little ugly
-        ~ctx=inner_ctx,
-        ~exp=inner_exp,
-        ~ana,
-        model.step,
-      );
-
-    let constraint_ =
-      {
-        open OptUtil.Syntax;
-        let statics = CodeWithStatics.Model.get_statics(pattern);
-        let* info_pat =
-          Statics.Map.lookup_pat(
-            elab_pattern |> Calc.get_value |> Pat.rep_id,
-            statics.info_map,
-          );
-        Some(Info.pat_constraint(info_pat));
-      }
-      |> Calc.set(_, model.constraint_);
-
-    (
-      {
-        pattern,
-        elab_pattern: elab_pattern |> Calc.save,
-        inner_exp: inner_exp |> Calc.save,
-        step: stepper,
-        last_exp: last_exp |> Calc.save,
-        inner_ctx: inner_ctx |> Calc.save,
-        hypotheses: hypotheses |> Calc.save,
-        constraint_: constraint_ |> Calc.save,
-      },
-      constraint_,
-      validity,
-    );
-  };
-
-  let get_cursor_info = (~inject, ~focus: focus, model: model) => {
-    Cursor.(
-      switch (focus) {
-      | Pattern(a) =>
-        let+ ci =
-          CodeEditable.Selection.get_cursor_info(
-            ~inject=a => inject(PatternUpdate(a)),
-            ~selection=a,
-            model.pattern,
-          );
-        PatternUpdate(ci);
-      | Stepper(a) =>
-        let+ ci =
-          Stepper.get_cursor_info(
-            ~inject=a => inject(StepUpdate(a)),
-            ~focus=a,
-            model.step,
-          );
-        StepUpdate(ci);
-      }
-    );
-  };
-
-  let view =
-      (
-        ~globals: Globals.t,
-        ~focus: option(focus),
-        ~inject: action => Ui_effect.t(unit),
-        ~take_focus: focus => Ui_effect.t(unit),
-        ~hide_stepper: Ui_effect.t(unit),
-        ~remove_case: Ui_effect.t(unit),
-        model: model,
-      ) => {
-    let remove_case_button =
-      Widgets.button(
-        Icons.trash,
-        _ => remove_case,
-        ~tooltip="Remove case",
-        ~clss=["subtle-button"],
-      );
-    let pattern_editor =
-      CodeEditable.View.view(
-        ~globals,
-        ~signal=
-          fun
-          | MakeActive => take_focus(Pattern()),
-        ~edit_mode=
-          EditMode.Editable({
-            inject: x => inject(PatternUpdate(x)),
-            escape: _ => Ui_effect.Ignore,
-            take_focus: _ => Ui_effect.Ignore,
-            focus:
-              switch (focus) {
-              | Some(Pattern ()) => Some()
-              | _ => None
-              },
-          }),
-        ~dynamics=Dynamics.Map.empty,
-        model.pattern,
-      );
-    let pattern_editor =
-      WebUtil.div_c("inline-editor-wrapper", [pattern_editor]);
-    module StepperTargetBox = StepperTargetBox.F(Stepper);
-    let stepper_view =
-      StepperTargetBox.target_box(
-        ~globals,
-        ~take_focus=s => take_focus(Stepper(s)),
-        ~hide_stepper,
-        ~inject=x => inject(StepUpdate(x)),
-        ~focus=
-          switch (focus) {
-          | Some(Stepper(f)) => Some(f)
-          | _ => None
-          },
-        ~is_toplevel=false,
-        model.step,
-        Exp.fresh(Atom(Bool(true))),
-        model.last_exp |> Calc.get_saved_exc(~print="last_exp not calculated"),
-      );
-    WebUtil.div_c(
-      "induction-case",
-      [
-        WebUtil.div_c(
-          "induction-case-header",
-          [
-            remove_case_button,
-            WebUtil.Node.text("Case "),
-            pattern_editor,
-            WebUtil.Node.text(" : "),
-          ],
-        ),
-        WebUtil.div_c(
-          "induction-case-hypotheses",
-          List.filter_map(
-            ~f=
-              fun
-              | (Binding.{name: _, id: _}, exp) => {
-                  let rule = ProofRule.exp_to_rule(exp);
-                  let conclusion = ProofRule.conclusion_exp(rule);
-                  let code =
-                    CodeViewable.view_any(
-                      ~globals,
-                      ~settings=
-                        Haz3lcore.ExpToSegment.Settings.of_core(
-                          ~inline=true,
-                          ~fold_fn_bodies=`Text,
-                          globals.settings.core,
-                        ),
-                      Exp(conclusion),
-                    );
-                  Some(
-                    WebUtil.div_c(
-                      "induction-case-hypothesis",
-                      [WebUtil.Node.text("assume "), code],
-                    ),
-                  );
-                },
-            model.hypotheses
-            |> Calc.get_saved_exc(~print="hypotheses not calculated"),
-          ),
-        ),
-      ]
-      @ stepper_view,
-    );
-  };
-};
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/InductionStep.re</code> · Deleted with the old stepper.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/InductionStep.re" summary="Deleted with the old stepper." baseBlob="3c43d86d47d49274080ed96aab9fc36a92671848" -->

```diff
@@ -1,445 +0,0 @@
-open Util;
-open Language;
-open Haz3lcore;
-open StepInterface;
-open Calc.Syntax;
-
-/* Types are defined outside the functor to make it
-   easier to use them in other files. */
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type model'('stepper) = {
-  // Updated
-  scrut: CodeEditable.Model.t,
-  cases: list(InductionCase.model'('stepper)),
-  // Calculated
-  elab_scrut_raw: Calc.saved(Exp.t),
-  elab_scrut_sub: Calc.saved(Exp.t),
-  scrut_ty: Calc.saved(Typ.t),
-  scrut_co_ctx: Calc.saved(CoCtx.t),
-  result: Calc.saved(Exp.t),
-  join_exp: Calc.saved(Exp.t),
-  is_exhaustive: Calc.saved(bool),
-  validity: Calc.saved(option(bool)),
-};
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type persistent'('stepper) = {
-  scrut: CodeEditable.Model.persistent,
-  cases: list(InductionCase.persistent'('stepper)),
-};
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type action'('step) =
-  | ScrutUpdate(CodeEditable.Update.t)
-  | CaseUpdate(int, InductionCase.action'('step))
-  | AddCase
-  | RemoveCase(int);
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type focus'('step) =
-  | Scrut(CodeEditable.Selection.t)
-  | Case(int, InductionCase.focus'('step));
-
-let init = (~exp: option(Exp.t)=?, ()) => {
-  let scrut =
-    switch (exp) {
-    | Some(e) =>
-      CodeEditable.Model.mk(
-        Editor.Model.mk(
-          Zipper.unzip(
-            ExpToSegment.exp_to_segment(
-              ~settings=ExpToSegment.Settings.editable(~inline=true),
-              e,
-            ),
-          ),
-          ~root=Exp,
-        ),
-      )
-    | None =>
-      CodeEditable.Model.mk(Editor.Model.mk(Zipper.init(), ~root=Exp))
-    };
-  {
-    scrut,
-    cases: [],
-    elab_scrut_raw: Calc.Pending,
-    elab_scrut_sub: Calc.Pending,
-    scrut_ty: Calc.Pending,
-    scrut_co_ctx: Calc.Pending,
-    result: Calc.Pending,
-    join_exp: Calc.Pending,
-    is_exhaustive: Calc.Pending,
-    validity: Calc.Pending,
-  };
-};
-
-/* The methods in this file, like the other step files, are
-   parameterized by a Stepper module that implements the
-   stepper interface. This allows us to use steppers inside
-   steps inside steppers. The lines below can be copied as
-   boilerplate to other steps.*/
-module F =
-       (Stepper: STEPPER)
-
-         : (
-           STEP with
-             type model = model'(Stepper.model) and
-             type persistent = persistent'(Stepper.persistent) and
-             type action = action'(Stepper.action) and
-             type focus = focus'(Stepper.focus)
-       ) => {
-  module InductionCase = InductionCase.F(Stepper);
-
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type model = model'(Stepper.model);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent = persistent'(Stepper.persistent);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type action = action'(Stepper.action);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type focus = focus'(Stepper.focus);
-
-  let persist = (model: model) => {
-    {
-      scrut: CodeEditable.Model.persist(model.scrut),
-      cases: List.map(~f=InductionCase.persist, model.cases),
-    };
-  };
-
-  let unpersist = (p: persistent) => {
-    {
-      scrut: CodeEditable.Model.unpersist(p.scrut),
-      cases: List.map(~f=InductionCase.unpersist, p.cases),
-      elab_scrut_raw: Calc.Pending,
-      elab_scrut_sub: Calc.Pending,
-      scrut_ty: Calc.Pending,
-      scrut_co_ctx: Calc.Pending,
-      result: Calc.Pending,
-      join_exp: Calc.Pending,
-      is_exhaustive: Calc.Pending,
-      validity: Calc.Pending,
-    };
-  };
-
-  let update = (~settings: Settings.t, action: action, model: model) => {
-    Updated.(
-      switch (action) {
-      | ScrutUpdate(a) =>
-        let* new_scrut =
-          CodeEditable.Update.update(~settings, a, model.scrut);
-        {
-          ...model,
-          scrut: new_scrut,
-        };
-      | CaseUpdate(i, a) =>
-        switch (List.nth(model.cases, i)) {
-        | Some(case) =>
-          let* new_case = InductionCase.update(~settings, a, case);
-          {
-            ...model,
-            cases: ListUtil.put_nth(i, new_case, model.cases),
-          };
-        | None => model |> raise_invalid_action
-        }
-      | AddCase =>
-        let new_case = InductionCase.init;
-        {
-          ...model,
-          cases: model.cases @ [new_case],
-        }
-        |> return;
-      | RemoveCase(i) =>
-        switch (ListUtil.remove_nth(i, model.cases)) {
-        | Some(new_cases) =>
-          {
-            ...model,
-            cases: new_cases,
-          }
-          |> return
-        | None => model |> raise_invalid_action
-        }
-      }
-    );
-  };
-
-  let calculate =
-      (
-        ~settings: Calc.t(CoreSettings.t),
-        ~hidden: Calc.saved(bool),
-        ~exp: Calc.t(Exp.t),
-        ~ctx: Calc.t(SemanticCtx.t),
-        ~editor as _,
-        ~info_map,
-        ~ana: Calc.t(Typ.t),
-        model: model,
-      ) => {
-    let {
-      scrut,
-      cases,
-      elab_scrut_raw,
-      elab_scrut_sub,
-      scrut_ty,
-      scrut_co_ctx,
-      result: _,
-      join_exp,
-      is_exhaustive,
-      validity,
-    }: model = model;
-    let scrut =
-      CodeEditable.Update.calculate(
-        ~settings=Calc.get_value(settings),
-        ~ctx=Calc.get_value(ctx).ctx,
-        ~dynamics=Dynamics.Map.empty,
-        ~is_edited=true,
-        ~stitch=x => x,
-        ~is_dynamic_term=true,
-        scrut,
-      );
-    let elab_scrut_raw =
-      Calc.set(
-        ~eq=Exp.fast_equal_with_lexemes,
-        CodeEditable.Model.get_statics(scrut).elaborated,
-        elab_scrut_raw,
-      );
-    let elab_scrut_sub =
-      elab_scrut_sub
-      |> {
-        let.calc raw = elab_scrut_raw
-        and.calc sem_ctx = ctx;
-        let env = SemanticCtx.get_env(sem_ctx);
-        Substitution.in_exp(env, raw);
-      };
-    let scrut_statics = CodeEditable.Model.get_statics(scrut);
-    let scrut_rep_id = Exp.rep_id(scrut_statics.elaborated);
-    let scrut_ty = {
-      let self_ty =
-        switch (Statics.Map.ty_of(scrut_rep_id, scrut_statics.info_map)) {
-        | Some(ty) => ty
-        | None =>
-          raise(Failure("Missing type info for induction step scrutinee"))
-        };
-      Calc.set(~eq=Typ.fast_equal, self_ty, scrut_ty);
-    };
-    let scrut_co_ctx = {
-      let self_co_ctx =
-        switch (Statics.Map.lookup_exp(scrut_rep_id, scrut_statics.info_map)) {
-        | Some({co_ctx, _}) => co_ctx
-        | None => CoCtx.empty
-        };
-      Calc.set(self_co_ctx, scrut_co_ctx);
-    };
-    let (cases, constraints, validities) =
-      List.map(
-        ~f=
-          InductionCase.calculate(
-            ~settings,
-            ~scrut_ty,
-            ~scrut_co_ctx,
-            ~elab_scrut=elab_scrut_sub,
-            ~ctx,
-            ~info_map,
-            ~exp,
-            ~ana,
-          ),
-        cases,
-      )
-      |> ListUtil.unzip3;
-
-    let new_join_exp =
-      List.fold_left(
-        ~f=
-          (acc, case: InductionCase.model) =>
-            switch (acc, case.last_exp) {
-            | (None, Calc.Pending) => None
-            | (None, Calc.Calculated(last_exp)) => Some(last_exp)
-            | (Some(acc), Calc.Pending) => Some(acc)
-            | (Some(acc), Calc.Calculated(last_exp))
-                when Exp.fast_equal(acc, last_exp) =>
-              Some(acc)
-            | (Some(_), Calc.Calculated(_)) => Some(Exp.fresh(EmptyHole))
-            },
-        ~init=None,
-        cases,
-      );
-    let join_exp =
-      Calc.set(
-        ~eq=Exp.fast_equal_with_lexemes,
-        new_join_exp |> Option.value(~default=Exp.fresh(EmptyHole)),
-        join_exp,
-      );
-
-    let is_exhaustive =
-      is_exhaustive
-      |> {
-        let.calc constraints = Calc.combine_list(constraints)
-        and.calc ctx = ctx
-        and.calc scrut_ty = scrut_ty;
-        let constraints = List.filter_map(~f=Fn.id, constraints);
-        Poly.equal(
-          Coverage.check(
-            constraints,
-            Typ.normalize(SemanticCtx.get_ctx(ctx), scrut_ty),
-          ).
-            exhaustiveness,
-          Exhaustive,
-        );
-      };
-
-    let validity =
-      validity
-      |> {
-        let.calc validities = Calc.combine_list(validities)
-        and.calc is_exhaustive = is_exhaustive;
-        List.fold_left(
-          ~f=
-            (v1, v2) =>
-              switch (v1, v2) {
-              | (Some(true), Some(true)) => Some(true)
-              | (Some(false), Some(false)) => Some(false)
-              | (_, _) => None
-              },
-          ~init=is_exhaustive ? Some(true) : None,
-          validities,
-        );
-      };
-
-    let result = exp |> Calc.save;
-
-    Some((
-      {
-        scrut,
-        cases,
-        elab_scrut_raw: elab_scrut_raw |> Calc.save,
-        elab_scrut_sub: elab_scrut_sub |> Calc.save,
-        scrut_ty: scrut_ty |> Calc.save,
-        scrut_co_ctx: scrut_co_ctx |> Calc.save,
-        result,
-        join_exp: join_exp |> Calc.save,
-        is_exhaustive: is_exhaustive |> Calc.save,
-        validity: validity |> Calc.save,
-      },
-      hidden |> Calc.set(false),
-      Some(Calc.OldValue(Exp.fresh(Atom(Bool(true))))),
-      validity,
-    ));
-  };
-
-  let get_cursor_info = (~inject, ~focus: focus, model: model) =>
-    Cursor.(
-      switch (focus) {
-      | Scrut(a) =>
-        let+ ci =
-          CodeEditable.Selection.get_cursor_info(
-            ~inject=a => inject(ScrutUpdate(a)),
-            ~selection=a,
-            model.scrut,
-          );
-        ScrutUpdate(ci);
-      | Case(i, a) =>
-        switch (List.nth(model.cases, i)) {
-        | Some(case) =>
-          let+ ci =
-            InductionCase.get_cursor_info(
-              ~inject=x => inject(CaseUpdate(i, x)),
-              ~focus=a,
-              case,
-            );
-          CaseUpdate(i, ci);
-        | None => Cursor.empty
-        }
-      }
-    );
-
-  let view_justification =
-      (
-        ~globals as _: Globals.t,
-        ~focus as _: option(focus),
-        ~inject as _: action => Ui_effect.t(unit),
-        ~take_focus as _: focus => Ui_effect.t(unit),
-        ~hide_stepper as _: Ui_effect.t(unit),
-        ~undo as _: option(Ui_effect.t(unit)),
-        ~is_toplevel as _: bool,
-        _: model,
-      ) =>
-    WebUtil.Node.text("Induction");
-
-  let view_content =
-      (
-        ~globals: Globals.t,
-        ~focus: option(focus),
-        ~inject: action => Ui_effect.t(unit),
-        ~take_focus: focus => Ui_effect.t(unit),
-        ~hide_stepper: Ui_effect.t(unit),
-        ~undo as _: option(Ui_effect.t(unit)),
-        ~is_toplevel as _: bool,
-        model: model,
-      ) => {
-    let scrut_editor =
-      CodeEditable.View.view(
-        ~globals,
-        ~signal=
-          fun
-          | MakeActive => take_focus(Scrut()),
-        ~edit_mode=
-          EditMode.Editable({
-            inject: x => inject(ScrutUpdate(x)),
-            escape: _ => Ui_effect.Ignore,
-            take_focus: _ => Ui_effect.Ignore,
-            focus:
-              switch (focus) {
-              | Some(Scrut(_)) => Some()
-              | Some(_)
-              | None => None
-              },
-          }),
-        ~dynamics=Dynamics.Map.empty,
-        model.scrut,
-      );
-
-    let add_case_button =
-      Widgets.button(
-        WebUtil.Node.text("Case ..."),
-        ~tooltip="Add case",
-        ~clss=["subtle-button", "add-case-button"],
-        _ =>
-        inject(AddCase)
-      );
-
-    let cases =
-      List.mapi(
-        ~f=
-          (i, case) =>
-            InductionCase.view(
-              ~globals,
-              ~inject=x => inject(CaseUpdate(i, x)),
-              ~take_focus=x => take_focus(Case(i, x)),
-              ~remove_case=inject(RemoveCase(i)),
-              ~hide_stepper,
-              ~focus=
-                switch (focus) {
-                | Some(Case(j, s)) when i == j => Some(s)
-                | Some(_)
-                | None => None
-                },
-              case,
-            ),
-        model.cases,
-      );
-
-    [
-      WebUtil.div_c(
-        "induction-scrut",
-        [
-          WebUtil.Node.text("Induction on: "),
-          WebUtil.div_c("inline-editor-wrapper", [scrut_editor]),
-        ],
-      ),
-    ]
-    @ cases
-    @ [add_case_button]
-    @ [
-      model.is_exhaustive |> Calc.get_saved_exc(~print="exhaustive")
-        ? WebUtil.Node.text("exhaustive") : WebUtil.Node.text("inexhaustive"),
-    ];
-  };
-};
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/MissingStep.re</code> · Deleted with the old stepper.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/MissingStep.re" summary="Deleted with the old stepper." baseBlob="bd8bf1d5ce68a2fd7de31862eda35029e9f92ae8" -->

```diff
@@ -1,737 +0,0 @@
-open Language;
-open Util;
-open WebUtil;
-open Calc.Syntax;
-open Haz3lcore;
-open Poly;
-
-module Model = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type open_box =
-    | AxiomsOpen(AxiomsBox.Model.t)
-    | RewritesOpen({
-        editor: CodeEditable.Model.t,
-        cached_exp: Calc.saved(Exp.t),
-        cached_result: option(bool),
-      })
-    | NoneOpen;
-
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type assumptions = list(AssumptionBox.Model.t);
-
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t = {
-    next_steps: Calc.saved(EvaluatorStep.status),
-    refls: Calc.saved(list(Exp.t)),
-    selected_id: Calc.saved(option(Id.t)),
-    selected_exp: Calc.saved(option(Exp.t)),
-    full_exp: Calc.saved(Exp.t),
-    assumptions: Calc.saved(option(assumptions)),
-    open_box,
-    cached_env: Calc.saved(Environment.t(Exp.t)) // TODO[Matt]: remove this later, just to get env into view for now.
-  };
-
-  let init = {
-    next_steps: Calc.Pending,
-    refls: Calc.Pending,
-    selected_id: Calc.Pending,
-    selected_exp: Calc.Pending,
-    full_exp: Calc.Pending,
-    assumptions: Calc.Pending,
-    open_box: NoneOpen,
-    cached_env: Calc.Pending,
-  };
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent = unit;
-
-  let persist = (_: t): persistent => ();
-
-  let unpersist = (_: persistent): t => init;
-};
-
-module Update = {
-  open Updated;
-
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t =
-    | ToggleAxioms
-    | ProposeRewrite
-    | UpdateResult(bool)
-    | RewriteEditorAction(CodeEditable.Update.t)
-    | AxiomBoxAction(AxiomsBox.Update.t);
-
-  let update = (~settings, action, model: Model.t): Updated.t(Model.t) => {
-    switch (action, model.open_box) {
-    | (ToggleAxioms, _) =>
-      let open_box =
-        switch (model.open_box) {
-        | NoneOpen
-        | RewritesOpen(_) => Model.AxiomsOpen(AxiomsBox.Model.init)
-        | AxiomsOpen(_) => Model.NoneOpen
-        };
-      Model.{
-        ...model,
-        open_box,
-      }
-      |> Updated.return_quiet(~logged=true);
-    | (ProposeRewrite, _) =>
-      let open_box =
-        switch (model.open_box) {
-        | NoneOpen
-        | AxiomsOpen(_) =>
-          Model.RewritesOpen({
-            editor:
-              CodeEditable.Model.mk(
-                Editor.Model.mk(Zipper.init(), ~root=Exp),
-              ),
-            cached_exp: Calc.Pending,
-            cached_result: None,
-          })
-        | RewritesOpen(_) => Model.NoneOpen
-        };
-      Model.{
-        ...model,
-        open_box,
-      }
-      |> Updated.return_quiet(~recalculate=true, ~logged=true);
-    | (RewriteEditorAction(action), RewritesOpen({editor, _} as r)) =>
-      let* new_editor = CodeEditable.Update.update(~settings, action, editor);
-      Model.{
-        ...model,
-        open_box:
-          Model.RewritesOpen({
-            ...r,
-            editor: new_editor,
-          }),
-      };
-    | (RewriteEditorAction(_), _) => model |> Updated.raise_invalid_action
-    | (UpdateResult(result), RewritesOpen(r)) =>
-      Model.{
-        ...model,
-        open_box:
-          Model.RewritesOpen({
-            ...r,
-            cached_result: Some(result),
-          }),
-      }
-      |> Updated.return_quiet(~logged=true)
-    | (UpdateResult(_), _) => model |> Updated.raise_invalid_action
-    | (AxiomBoxAction(action), AxiomsOpen(m)) =>
-      let* updated = AxiomsBox.Update.update(~settings, action, m);
-      Model.{
-        ...model,
-        open_box: Model.AxiomsOpen(updated),
-      };
-    | (AxiomBoxAction(_), _) => model |> Updated.raise_invalid_action
-    };
-  };
-
-  let calculate =
-      (
-        ~settings,
-        exp,
-        info_map,
-        ctx: Calc.t(SemanticCtx.t),
-        new_next_steps,
-        {
-          next_steps: _,
-          refls,
-          assumptions,
-          selected_exp,
-          full_exp: _,
-          selected_id,
-          open_box,
-          cached_env,
-        }: Model.t,
-        editor,
-      )
-      : Model.t => {
-    let selected_id =
-      // hacky way to get a currently-selected id
-      {
-        let editor: CodeSelectable.Model.t = editor |> Calc.get_value;
-        try(
-          {
-            open OptUtil.Syntax;
-            let zipper = editor.editor.state.zipper;
-            let* id =
-              TermData.get_root_id_using_ranges(
-                zipper.selection.content,
-                editor.editor.syntax.term_data,
-                editor.editor.syntax.measured,
-              );
-            Some(id);
-          }
-        ) {
-        | _ => None
-        };
-      }
-      |> Calc.set(_, selected_id);
-    let selected_exp =
-      selected_exp
-      |> {
-        let.calc selected_id = selected_id
-        and.calc exp = exp;
-        open OptUtil.Syntax;
-        let* id = selected_id;
-        let* exp' = ProofHacks.find_exp_id(id, exp);
-        Some(exp');
-      };
-    let assumptions =
-      assumptions
-      |> {
-        let.calc _exp = selected_exp
-        and.calc ctx = ctx;
-        let proof_ctx =
-          ctx
-          |> SemanticCtx.get_env
-          |> Environment.to_list
-          |> List.filter_map(~f=((name, exp)) =>
-               switch (Exp.term_of(exp)) {
-               | Grammar.ProofObject(e) => Some((name, e))
-               | _ => None
-               }
-             )
-          |> List.fold_left(
-               ~f=(acc, (name, exp)) => ProofCtx.add_exp(name, exp, acc),
-               ~init=Axioms.v,
-             )
-          |> List.map(~f=ctx_entry =>
-               AssumptionBox.Model.{ctx_entry: ctx_entry}
-             );
-        Some(proof_ctx);
-      };
-    let refls =
-      refls
-      |> {
-        let.calc exp = exp
-        and.calc ctx = ctx
-        and.calc new_next_steps = new_next_steps
-        and.calc info_map = info_map;
-        let next_steps =
-          new_next_steps
-          |> (
-            fun
-            | EvaluatorStep.AutoStep(_) => []
-            | EvaluatorStep.AvailableSteps(steps) => steps
-          );
-        ProofHacks.find_refls(~info_map, ~env=SemanticCtx.get_env(ctx), exp)
-        |> List.filter(~f=e =>
-             !
-               List.exists(
-                 ~f=s => e |> Exp.rep_id == EvaluatorStep.get_step_id(s),
-                 next_steps,
-               )
-           );
-      };
-    let open_box =
-      switch (open_box) {
-      | RewritesOpen({editor, cached_exp, cached_result}) =>
-        // Calculate syntax, holes, types, etc for the editor
-        let editor =
-          CodeEditable.Update.calculate(
-            ~settings,
-            ~is_edited=true,
-            ~is_dynamic_term=true,
-            ~dynamics=Dynamics.Map.empty,
-            ~stitch=x => x,
-            ~ctx=Calc.get_value(ctx) |> SemanticCtx.get_ctx,
-            editor,
-          );
-        // Extract an exp from the editor
-        let cached_exp =
-          Calc.set(
-            ~eq=Exp.fast_equal_with_lexemes,
-            CodeEditable.Model.get_statics(editor).elaborated,
-            cached_exp,
-          );
-        // Reset result if editor changes
-        let cached_result =
-          Calc.Calculated(cached_result)
-          |> {
-            let.calc _ = cached_exp;
-            None;
-          };
-        Model.RewritesOpen({
-          editor,
-          cached_exp: cached_exp |> Calc.save,
-          cached_result: cached_result |> Calc.get_value,
-        });
-      | AxiomsOpen(m) =>
-        AxiomsOpen(
-          AxiomsBox.Update.calculate(~info_map, ~ctx, ~selected_exp, m),
-        )
-      | NoneOpen => NoneOpen
-      };
-    let cached_env =
-      cached_env
-      |> {
-        let.calc ctx = ctx;
-        SemanticCtx.get_env(ctx);
-      };
-    {
-      next_steps: new_next_steps |> Calc.save,
-      refls: refls |> Calc.save,
-      assumptions: assumptions |> Calc.save,
-      full_exp: exp |> Calc.save,
-      selected_exp: selected_exp |> Calc.save,
-      selected_id: selected_id |> Calc.save,
-      cached_env: cached_env |> Calc.save,
-      open_box,
-    };
-  };
-};
-
-module Selection = {
-  open Cursor;
-  // Selection handles focus
-
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t =
-    | RewriteEditor(CodeEditable.Selection.t)
-    | AxiomBoxSelection(AxiomsBox.Selection.t);
-
-  let get_cursor_info =
-      (~inject, ~selection: t, model: Model.t): cursor(Update.t) => {
-    switch (selection, model.open_box) {
-    | (RewriteEditor(selection), RewritesOpen({editor, _})) =>
-      let+ ci =
-        CodeEditable.Selection.get_cursor_info(
-          ~inject=a => inject(Update.RewriteEditorAction(a)),
-          ~selection,
-          editor,
-        );
-      Update.RewriteEditorAction(ci);
-    | (RewriteEditor(_), _) => empty
-    | (AxiomBoxSelection(selection), AxiomsOpen(m)) =>
-      let+ ci = AxiomsBox.Selection.get_cursor_info(~selection, m);
-      Update.AxiomBoxAction(ci);
-    | (AxiomBoxSelection(_), _) => empty
-    };
-  };
-};
-
-module View = {
-  open OptUtil.Syntax;
-  type event =
-    | AddInduction(option(Exp.t))
-    | AddForall
-    | HideStepper
-    | AddAxiomStep(string, int, Exp.t, Direction.t, string)
-    | AddAlgebriteStep(int, Exp.t, Exp.t)
-    | MakeActive(Selection.t)
-    | TakeStep(int)
-    | Refl(int);
-
-  let get_segment_bounds = (~measured: Measured.t, segment: Segment.t) => {
-    let* first_piece = ListUtil.hd_opt(segment);
-    let Point.{row: start_y, col: start_x} =
-      Measured.find_p(~msg="get_segment_bounds", first_piece, measured)
-      |> (m => m.origin);
-    let* last_piece = ListUtil.last_opt(segment);
-    let Point.{row: end_y, col: end_x} =
-      Measured.find_p(~msg="get_segment_bounds", last_piece, measured)
-      |> (m => m.last);
-    let rec get_left = (current_left: int, row: int, final_row: int) =>
-      if (row > final_row) {
-        current_left;
-      } else {
-        get_left(
-          Int.min(
-            current_left,
-            Measured.Rows.find(row, measured.rows).content_start,
-          ),
-          row + 1,
-          final_row,
-        );
-      };
-    let left = get_left(start_x, start_y, end_y);
-    let rec get_right = (current_right: int, row: int, final_row: int) =>
-      if (row == final_row) {
-        current_right;
-      } else {
-        get_right(
-          Int.max(
-            current_right,
-            Measured.Rows.find(row, measured.rows).max_col,
-          ),
-          row + 1,
-          final_row,
-        );
-      };
-    let right = get_right(end_x, start_y, end_y);
-    Some((left, right, start_y, end_y + 1));
-  };
-
-  let view_overlay =
-      (
-        ~globals: Globals.t,
-        ~signal: event => Ui_effect.t(unit),
-        ~inject: Update.t => Ui_effect.t(unit),
-        ~editor: CodeSelectable.Model.t,
-        ~selected: option(Selection.t),
-        ~info_map,
-        model: Model.t,
-      ) =>
-    {
-      let+ (left, right, top, bottom) =
-        get_segment_bounds(
-          ~measured=editor.editor.syntax.measured,
-          editor.editor.state.zipper.selection.content,
-        );
-
-      let proof_button = (~callback: Ui_effect.t(unit), label: string) => {
-        Node.div(
-          ~attrs=[
-            Attr.classes(["proof-button"]),
-            Attr.on_pointerdown(_ => Virtual_dom.Vdom.Effect.Stop_propagation),
-            Attr.on_click(_ =>
-              Ui_effect.Many([
-                callback,
-                Virtual_dom.Vdom.Effect.Stop_propagation,
-              ])
-            ),
-          ],
-          [Node.text(label)],
-        );
-      };
-
-      let show_step_button =
-        switch (
-          model.selected_exp |> Calc.get_saved_exc(~print="Selected Exp")
-        ) {
-        | Some(selected_exp) =>
-          List.findi(
-            model.next_steps
-            |> Calc.get_saved_exc(~print="next_steps")
-            |> (
-              fun
-              | AutoStep(_) => []
-              | AvailableSteps(steps) => steps
-            )
-            |> List.map(~f=step => step |> EvaluatorStep.get_step_id),
-            ~f=(_, x) =>
-            x == (selected_exp |> Exp.rep_id)
-          )
-          |> Option.map(~f=fst)
-        | None => None
-        };
-
-      let show_refl_button =
-        switch (
-          model.selected_exp |> Calc.get_saved_exc(~print="Selected Exp")
-        ) {
-        | Some(selected_exp) =>
-          List.findi(
-            model.refls
-            |> Calc.get_saved_exc(~print="refls")
-            |> List.map(~f=refl => refl |> Exp.rep_id),
-            ~f=(_, x) =>
-            x == (selected_exp |> Exp.rep_id)
-          )
-          |> Option.map(~f=fst)
-        | None => None
-        };
-
-      let show_function_body_button = {
-        Calc.get_saved_exc(model.selected_exp)
-        == Some(Calc.get_saved_exc(model.full_exp))
-        && Exp.is_fun(Calc.get_saved_exc(model.full_exp));
-      };
-
-      // I want to make a bunch of buttons here:
-      // Evaluate [TODO], Rewrite, Axioms, Cases,
-      let buttons =
-        Node.div(
-          ~attrs=[Attr.classes(["proof-selection-buttons"])],
-          (
-            switch (show_step_button) {
-            | None => []
-            | Some(idx) => [
-                proof_button(
-                  ~callback=Ui_effect.Many([signal(TakeStep(idx))]),
-                  "Step",
-                ),
-              ]
-            }
-          )
-          @ (
-            switch (show_refl_button) {
-            | None => []
-            | Some(idx) => [
-                proof_button(
-                  ~callback=
-                    Ui_effect.Many([
-                      globals.inject_global(
-                        Set(Evaluation(ForceShowRecord)),
-                      ),
-                      signal(Refl(idx)),
-                    ]),
-                  "Reflexivity",
-                ),
-              ]
-            }
-          )
-          @ (
-            show_function_body_button
-              ? [
-                proof_button(
-                  ~callback=
-                    Ui_effect.Many([
-                      globals.inject_global(
-                        Set(Evaluation(ForceShowRecord)),
-                      ),
-                      signal(AddForall),
-                    ]),
-                  "Function Body",
-                ),
-              ]
-              : []
-          )
-          @ [
-            proof_button(~callback=inject(ProposeRewrite), "Algebra ▼"),
-            proof_button(~callback=inject(ToggleAxioms), "Assumptions ▼"),
-            proof_button(
-              ~callback=
-                Ui_effect.Many([
-                  globals.inject_global(Set(Evaluation(ForceShowRecord))),
-                  signal(
-                    AddInduction(
-                      model.selected_exp
-                      |> Calc.get_saved_exc(~print="Selected Exp"),
-                    ),
-                  ),
-                ]),
-              "Cases/Induction",
-            ),
-          ],
-        );
-
-      [
-        Node.div(
-          ~attrs=[
-            Attr.classes(["missing-step-overlay-align"]),
-            DecUtil.position(
-              ~width=right - left,
-              ~height=bottom - top,
-              ~font_metrics=globals.font_metrics,
-              Point.{
-                col: left,
-                row: top,
-              },
-            ),
-          ],
-          [
-            Node.div(
-              ~attrs=[
-                Attr.class_("proof-context-box"),
-                Attr.on_pointerdown(_ =>
-                  Virtual_dom.Vdom.Effect.Stop_propagation
-                ),
-              ],
-              [buttons]
-              @ {
-                switch (model.open_box) {
-                | NoneOpen => []
-                | AxiomsOpen(m) => [
-                    div_c(
-                      "axiom-box",
-                      AxiomsBox.View.view(
-                        ~globals,
-                        ~info_map,
-                        ~env=
-                          model.cached_env
-                          |> Calc.get_saved_exc(~print="env not cached"),
-                        ~inject=
-                          (a: AxiomsBox.Update.t) =>
-                            inject(AxiomBoxAction(a)),
-                        ~take_focus=
-                          (s: AxiomsBox.Selection.t) =>
-                            signal(MakeActive(AxiomBoxSelection(s))),
-                        ~add_axiom_step=
-                          (a, b, c, d, e) =>
-                            signal(AddAxiomStep(a, b, c, d, e)),
-                        ~full_exp=
-                          model.full_exp
-                          |> Calc.get_saved_exc(~print="full_exp not cached"),
-                        ~selected_exp=
-                          model.selected_exp
-                          |> Calc.get_saved_exc(~print="Selected Exp")
-                          |> Option.value(~default=EmptyHole |> Exp.fresh, _),
-                        m,
-                      ),
-                    ),
-                  ]
-                | RewritesOpen({editor, cached_exp, cached_result}) =>
-                  let unboxed_cached_exp =
-                    Calc.get_saved_exc(
-                      ~print="cached exp not calculated",
-                      cached_exp,
-                    );
-                  let unboxed_selected_exp =
-                    Option.value(
-                      ~default=EmptyHole |> Exp.fresh,
-                      Calc.get_saved_exc(
-                        ~print="selected exp not calculated",
-                        model.selected_exp,
-                      ),
-                    );
-                  [
-                    // one element list with a div
-                    // with a list containing two elements
-                    // an Editor for user to propose their rewrite
-                    // a button to submit the rewrite
-                    div_c(
-                      "rewrite-box",
-                      [
-                        Node.text("Replace: "),
-                        CodeViewable.view_any(
-                          ~globals,
-                          ~settings=
-                            ExpToSegment.Settings.of_core(
-                              ~inline=false,
-                              ~fold_fn_bodies=`Text,
-                              globals.settings.core,
-                            ),
-                          Exp(unboxed_selected_exp),
-                        ),
-                        Node.text("With: "),
-                        div_c(
-                          "inline-editor-wrapper",
-                          [
-                            CodeEditable.View.view(
-                              ~globals,
-                              ~signal=
-                                fun
-                                | MakeActive =>
-                                  signal(MakeActive(RewriteEditor())),
-                              ~edit_mode=
-                                EditMode.Editable({
-                                  inject: x =>
-                                    inject(RewriteEditorAction(x)),
-                                  escape: _ => Ui_effect.Ignore,
-                                  take_focus: _ => Ui_effect.Ignore,
-                                  focus:
-                                    switch (selected) {
-                                    | Some(RewriteEditor ()) => Some()
-                                    | _ => None
-                                    },
-                                }),
-                              ~dynamics=Dynamics.Map.empty,
-                              editor,
-                            ),
-                          ],
-                        ),
-                      ]
-                      @ {
-                        switch (cached_result) {
-                        | Some(true) => [
-                            Node.text("Valid"),
-                            Widgets.button(
-                              ~clss=["proof-button"],
-                              Node.text("Replace"),
-                              ~tooltip="replace",
-                              _ =>
-                              signal(
-                                AddAlgebriteStep(
-                                  ProofHacks.exp_idx(
-                                    unboxed_selected_exp,
-                                    model.full_exp
-                                    |> Calc.get_saved_exc(~print="full_exp"),
-                                  ),
-                                  unboxed_selected_exp,
-                                  unboxed_cached_exp
-                                  |> Substitution.in_exp(
-                                       model.cached_env
-                                       |> Calc.get_saved_exc(
-                                            ~print="env not cached",
-                                          ),
-                                     ),
-                                ),
-                              )
-                            ),
-                          ]
-                        | Some(false) => [Node.text("Invalid")]
-                        | None => [
-                            Widgets.button(
-                              ~clss=["proof-button"],
-                              Node.text("Check"),
-                              _ =>
-                                inject(
-                                  UpdateResult(
-                                    RewriteChecker.check_rewrite(
-                                      unboxed_selected_exp
-                                      |> Substitution.in_exp(
-                                           model.cached_env
-                                           |> Calc.get_saved_exc(
-                                                ~print="env not cached",
-                                              ),
-                                         ),
-                                      unboxed_cached_exp
-                                      |> Substitution.in_exp(
-                                           model.cached_env
-                                           |> Calc.get_saved_exc(
-                                                ~print="env not cached",
-                                              ),
-                                         ),
-                                    ),
-                                  ),
-                                ),
-                              ~tooltip="check",
-                            ),
-                          ]
-                        };
-                      },
-                    ),
-                  ];
-                };
-              },
-            ),
-          ],
-        ),
-      ];
-    }
-    |> Option.value(~default=[]);
-
-  let view_justification =
-      (
-        ~globals: Globals.t,
-        ~hide_stepper: Ui_effect.t(unit),
-        ~undo: option(Ui_effect.t(unit)),
-        ~is_toplevel: bool,
-        _model: Model.t,
-      ) => {
-    let button_back =
-      Widgets.button_d(
-        Icons.undo,
-        switch (undo) {
-        | Some(u) => u
-        | None => Ui_effect.Ignore
-        },
-        ~disabled=Option.is_none(undo),
-        ~tooltip="Step Backwards",
-      );
-    let button_hide_stepper =
-      Widgets.toggle(~tooltip="Show Stepper", "s", true, _ => hide_stepper);
-    let toggle_show_history =
-      Widgets.toggle(
-        ~tooltip="Show History",
-        "h",
-        globals.settings.core.evaluation.stepper_history,
-        _ =>
-        globals.inject_global(Set(Evaluation(ShowRecord)))
-      );
-    let eval_settings =
-      Widgets.button(Icons.gear, _ =>
-        globals.inject_global(Set(Evaluation(ShowSettings)))
-      );
-    Node.div(
-      ~attrs=[Attr.classes(["stepper-controls"])],
-      [button_back]
-      @ (
-        is_toplevel
-          ? [eval_settings, toggle_show_history, button_hide_stepper] : []
-      ),
-    );
-  };
-};
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/SingleStep.re</code> · Deleted with the old stepper.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/SingleStep.re" summary="Deleted with the old stepper." baseBlob="227a7b7160ef79ab908d5ea10f7141fae90112d6" -->

```diff
@@ -1,166 +0,0 @@
-open Util;
-open Language;
-open StepInterface;
-open OptUtil.Syntax;
-open Calc.Syntax;
-
-/* Types are defined outside the module to make it
-   easier to use them in other files. */
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type model'('stepper) = {
-  // Constant
-  persistent_evalobj: EvaluatorStep.persistent,
-  // Calculated
-  evalobj: Calc.saved(EvaluatorStep.step),
-  next_exp: Calc.saved(Exp.t),
-};
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type persistent'('stepper) = EvaluatorStep.persistent;
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type action'('step) =
-  |;
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type focus'('step) =
-  |;
-
-/* The methods in this file, like the other step files, are
-   parameterized by a Stepper module that implements the
-   stepper interface. This allows us to use steppers inside
-   steps inside steppers. The lines below can be copied as
-   boilerplate to other steps.*/
-module F =
-       (Stepper: STEPPER)
-
-         : (
-           STEP with
-             type model = model'(Stepper.model) and
-             type persistent = persistent'(Stepper.persistent) and
-             type action = action'(Stepper.action) and
-             type focus = focus'(Stepper.focus)
-       ) => {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type model = model'(Stepper.model);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent = persistent'(Stepper.persistent);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type action = action'(Stepper.action);
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type focus = focus'(Stepper.focus);
-
-  let persist = (model: model) => {
-    model.persistent_evalobj;
-  };
-
-  let unpersist = (p: persistent) => {
-    {
-      persistent_evalobj: p,
-      evalobj: Calc.Pending,
-      next_exp: Calc.Pending,
-    };
-  };
-
-  let update = (~settings as _: Settings.t, action: action, _model: model) =>
-    switch (action) {
-    | _ => .
-    };
-
-  let calculate =
-      (
-        ~settings: Calc.t(CoreSettings.t),
-        ~hidden: Calc.saved(bool),
-        ~exp: Calc.t(Exp.t),
-        ~ctx: Calc.t(SemanticCtx.t),
-        ~editor as _: Calc.t(CodeSelectable.Model.t),
-        ~info_map as _,
-        ~ana as _,
-        model: model,
-      ) => {
-    let {persistent_evalobj, evalobj, next_exp} = model;
-    let* hidden_and_eo =
-      Calc.saved_pair((hidden, evalobj))
-      |> Calc.map_saved(Option.some)
-      |> {
-        let.calc settings = settings
-        and.calc exp = exp
-        and.calc ctx = ctx;
-        let+ (filter_action, eo) =
-          EvaluatorStep.refresh_step(
-            ~settings,
-            exp,
-            SemanticCtx.get_env(ctx),
-            persistent_evalobj,
-          );
-        let hidden =
-          switch (filter_action) {
-          | FilterAction.Step => false
-          | FilterAction.Eval => true
-          };
-        (hidden, eo);
-      }
-      |> Calc.to_option;
-    let (hidden, evalobj) = Calc.to_pair(hidden_and_eo);
-    let+ next_exp =
-      next_exp
-      |> Calc.map_saved(Option.some)
-      |> {
-        let.calc evalobj = evalobj;
-        EvaluatorStep.take_step(evalobj);
-      }
-      |> Calc.to_option;
-    (
-      {
-        persistent_evalobj,
-        evalobj: evalobj |> Calc.save,
-        next_exp: next_exp |> Calc.save,
-      },
-      hidden,
-      Some(next_exp),
-      Calc.OldValue(Some(true)),
-    );
-  };
-
-  let get_cursor_info =
-      (
-        ~inject as _: action => Ui_effect.t(unit),
-        ~focus: focus,
-        _model: model,
-      ) =>
-    switch (focus) {
-    | _ => .
-    };
-
-  let view_justification =
-      (
-        ~globals as _: Globals.t,
-        ~focus as _: option(focus),
-        ~inject as _: action => Ui_effect.t(unit),
-        ~take_focus as _: focus => Ui_effect.t(unit),
-        ~hide_stepper as _: Ui_effect.t(unit),
-        ~undo as _: option(Ui_effect.t(unit)),
-        ~is_toplevel as _: bool,
-        m: model,
-      ) =>
-    WebUtil.Node.text(
-      m.evalobj
-      |> Calc.get_saved_exc(~print="EvaluatorStep not calculated")
-      |> EvaluatorStep.get_step_kind
-      |> Transition.stepper_justification,
-    );
-
-  let view_content =
-      (
-        ~globals as _: Globals.t,
-        ~focus as _: option(focus),
-        ~inject as _: action => Ui_effect.t(unit),
-        ~take_focus as _: focus => Ui_effect.t(unit),
-        ~hide_stepper as _: Ui_effect.t(unit),
-        ~undo as _: option(Ui_effect.t(unit)),
-        ~is_toplevel as _: bool,
-        _model: model,
-      ) =>
-    [];
-};
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepInterface.re</code> · Deleted with the old stepper.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepInterface.re" summary="Deleted with the old stepper." baseBlob="27cdba75c6f113f9d157a76d8c9ebed3e61c70dd" -->

```diff
@@ -1,114 +0,0 @@
-open Util;
-open Language;
-
-module type STEP = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type model;
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent;
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type action;
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type focus;
-
-  let persist: model => persistent;
-
-  let unpersist: persistent => model;
-
-  let update: (~settings: Settings.t, action, model) => Updated.t(model);
-
-  let calculate:
-    (
-      ~settings: Calc.t(CoreSettings.t),
-      ~hidden: Calc.saved(bool),
-      ~exp: Calc.t(Exp.t),
-      ~ctx: Calc.t(SemanticCtx.t),
-      ~editor: Calc.t(CodeSelectable.Model.t),
-      ~info_map: Calc.t(Statics.Map.t),
-      ~ana: Calc.t(Typ.t),
-      model
-    ) =>
-    option(
-      (
-        model,
-        Calc.t(bool), // Hidden
-        option(Calc.t(Exp.t)), // Next
-        Calc.t(option(bool)) // Truth
-      ),
-    );
-
-  let get_cursor_info:
-    (~inject: action => Ui_effect.t(unit), ~focus: focus, model) =>
-    Cursor.cursor(action);
-
-  let view_justification:
-    (
-      ~globals: Globals.t,
-      ~focus: option(focus),
-      ~inject: action => Ui_effect.t(unit),
-      ~take_focus: focus => Ui_effect.t(unit),
-      ~hide_stepper: Ui_effect.t(unit),
-      ~undo: option(Ui_effect.t(unit)),
-      ~is_toplevel: bool,
-      model
-    ) =>
-    WebUtil.Node.t;
-
-  let view_content:
-    (
-      ~globals: Globals.t,
-      ~focus: option(focus),
-      ~inject: action => Ui_effect.t(unit),
-      ~take_focus: focus => Ui_effect.t(unit),
-      ~hide_stepper: Ui_effect.t(unit),
-      ~undo: option(Ui_effect.t(unit)),
-      ~is_toplevel: bool,
-      model
-    ) =>
-    list(WebUtil.Node.t);
-};
-
-module type STEPPER = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type model;
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent;
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type action;
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type focus;
-
-  let init: model;
-
-  let persist: model => persistent;
-
-  let unpersist: persistent => model;
-
-  let update: (~settings: Settings.t, action, model) => Updated.t(model);
-
-  let calculate:
-    (
-      ~settings: Calc.t(CoreSettings.t),
-      ~exp: Calc.t(Exp.t),
-      ~ctx: Calc.t(SemanticCtx.t),
-      ~ana: Calc.t(Typ.t),
-      model
-    ) =>
-    (model, Calc.t(Exp.t), Calc.t(option(bool)) /* Truth */);
-
-  let get_cursor_info:
-    (~inject: action => Ui_effect.t(unit), ~focus: focus, model) =>
-    Cursor.cursor(action);
-
-  let view:
-    (
-      ~globals: Globals.t,
-      ~take_focus: focus => Ui_effect.t(unit),
-      ~inject: action => Ui_effect.t(unit),
-      ~hide_stepper: Ui_effect.t(unit),
-      ~focus: option(focus),
-      ~is_toplevel: bool,
-      model
-    ) =>
-    list(WebUtil.Node.t);
-};
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperBase.re</code> · Deleted with the old stepper.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperBase.re" summary="Deleted with the old stepper." baseBlob="d32e1eecd6fe8a9fef00f4f1ba202b1e23575112" -->

```diff
@@ -1,1134 +0,0 @@
-open Util;
-open Language;
-open StepInterface;
-open Calc.Syntax;
-open OptUtil.Syntax;
-open Poly;
-
-/* Note[Matt]: I've defined the types outside the modules here,
-   this is in case we ever want to parameterize the types in
-   the future, it'll be easier to please the OCaml compiler. */
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type step_kind_model =
-  | SingleStep(SingleStep.model'(step_model))
-  | InductionStep(InductionStep.model'(step_model))
-  | ForallStep(ForallStep.model'(step_model))
-  | MissingStep(MissingStep.Model.t)
-  | AxiomStep(AxiomStep.model'(step_model))
-  | AlgebriteStep(AlgebriteStep.model'(step_model))
-
-and step_model = {
-  // Calculated
-  expr: Calc.saved(Exp.t),
-  editor: Calc.saved(CodeSelectable.Model.t), // Also Updated.
-  // Updated
-  step_kind: step_kind_model,
-  next_step: option(step_model),
-  // Calculated
-  hidden: Calc.saved(bool),
-  proof_validity: Calc.saved(option(bool)),
-  editor_info_map: Calc.saved(Statics.Map.t),
-};
-
-let init_step = {
-  expr: Calc.Pending,
-  editor: Calc.Pending,
-  step_kind: MissingStep(MissingStep.Model.init),
-  next_step: None,
-  hidden: Calc.Pending,
-  proof_validity: Calc.Pending,
-  editor_info_map: Calc.Pending,
-};
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type persistent_step_kind =
-  | SingleStep(SingleStep.persistent'(persistent_step))
-  | InductionStep(InductionStep.persistent'(persistent_step))
-  | ForallStep(ForallStep.persistent'(persistent_step))
-  | MissingStep(MissingStep.Model.persistent)
-  | AxiomStep(AxiomStep.persistent'(persistent_step))
-  | AlgebriteStep(AlgebriteStep.persistent'(persistent_step))
-
-and persistent_step = {
-  step_kind: persistent_step_kind,
-  next_step: option(persistent_step),
-};
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type step_kind_action =
-  | SingleStep(SingleStep.action'(step_action))
-  | InductionStep(InductionStep.action'(step_action))
-  | ForallStep(ForallStep.action'(step_action))
-  | MissingStep(MissingStep.Update.t)
-  | AxiomStep(AxiomStep.action'(step_action))
-  | AlgebriteStep(AlgebriteStep.action'(step_action))
-
-and step_action =
-  | StepKindAction(step_kind_action)
-  | EditorAction(CodeSelectable.Update.t)
-  | NextStep(step_action)
-  | RemoveStep
-  | StepForward(int)
-  | AddInduction(option(Exp.t))
-  | AddForall
-  | AddAxiomStep(string, int, Exp.t, Direction.t, string)
-  | AddAlgebriteStep(int, Exp.t, Exp.t);
-
-[@deriving (show({with_path: false}), sexp, yojson)]
-type step_kind_focus =
-  | SingleStep(SingleStep.focus'(step_focus))
-  | InductionStep(InductionStep.focus'(step_focus))
-  | ForallStep(ForallStep.focus'(step_focus))
-  | MissingStep(MissingStep.Selection.t)
-  | AxiomStep(AxiomStep.focus'(step_focus))
-  | AlgebriteStep(AlgebriteStep.focus'(step_focus))
-
-and step_focus =
-  | StepKindFocus(step_kind_focus)
-  | Here(CodeSelectable.Selection.t)
-  | Next(step_focus);
-
-module rec StepKind: {
-  include
-    STEP with
-      type model = step_kind_model and
-      type persistent = persistent_step_kind and
-      type action = step_kind_action and
-      type focus = step_kind_focus;
-
-  let is_missing_step: step_kind_model => bool;
-} = {
-  /* The StepKind code here is almost all dispatch to the
-     individual step modules. */
-
-  module SingleStep = SingleStep.F(Stepper);
-  module InductionStep = InductionStep.F(Stepper);
-  module ForallStep = ForallStep.F(Stepper);
-  module MissingStep = MissingStep; // This could be functorized too.
-  module AxiomStep = AxiomStep.F(Stepper);
-  module AlgebriteStep = AlgebriteStep.F(Stepper);
-
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type model = step_kind_model;
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent = persistent_step_kind;
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type action = step_kind_action;
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type focus = step_kind_focus;
-
-  let persist = (model: model): persistent => {
-    switch (model) {
-    | SingleStep(m) => SingleStep(SingleStep.persist(m))
-    | InductionStep(m) => InductionStep(InductionStep.persist(m))
-    | ForallStep(m) => ForallStep(ForallStep.persist(m))
-    | MissingStep(m) => MissingStep(MissingStep.Model.persist(m))
-    | AxiomStep(m) => AxiomStep(AxiomStep.persist(m))
-    | AlgebriteStep(m) => AlgebriteStep(AlgebriteStep.persist(m))
-    };
-  };
-
-  let unpersist = (p: persistent): model => {
-    switch (p) {
-    | SingleStep(m) => SingleStep(SingleStep.unpersist(m))
-    | InductionStep(m) => InductionStep(InductionStep.unpersist(m))
-    | ForallStep(m) => ForallStep(ForallStep.unpersist(m))
-    | MissingStep(m) => MissingStep(MissingStep.Model.unpersist(m))
-    | AxiomStep(m) => AxiomStep(AxiomStep.unpersist(m))
-    | AlgebriteStep(m) => AlgebriteStep(AlgebriteStep.unpersist(m))
-    };
-  };
-
-  let is_missing_step = (sk: step_kind_model): bool => {
-    switch (sk) {
-    | MissingStep(_) => true
-    | _ => false
-    };
-  };
-
-  let update = (~settings, action: action, model: model) => {
-    Updated.(
-      switch (action, model) {
-      | (SingleStep(a), SingleStep(m)) =>
-        let* s = SingleStep.update(~settings, a, m);
-        (SingleStep(s): model);
-      | (InductionStep(a), InductionStep(m)) =>
-        let* s = InductionStep.update(~settings, a, m);
-        (InductionStep(s): model);
-      | (ForallStep(a), ForallStep(m)) =>
-        let* s = ForallStep.update(~settings, a, m);
-        (ForallStep(s): model);
-      | (MissingStep(a), MissingStep(m)) =>
-        let* s = MissingStep.Update.update(~settings, a, m);
-        (MissingStep(s): model);
-      | (AxiomStep(a), AxiomStep(m)) =>
-        let* s = AxiomStep.update(~settings, a, m);
-        (AxiomStep(s): model);
-      | (AlgebriteStep(a), AlgebriteStep(m)) =>
-        let* s = AlgebriteStep.update(~settings, a, m);
-        (AlgebriteStep(s): model);
-      | (
-          SingleStep(_) | InductionStep(_) | ForallStep(_) | MissingStep(_) |
-          AxiomStep(_) |
-          AlgebriteStep(_),
-          _,
-        ) =>
-        model |> Updated.raise_invalid_action
-      }
-    );
-  };
-
-  let rec calculate =
-          (
-            ~settings: Calc.t(CoreSettings.t),
-            ~hidden: Calc.saved(bool),
-            ~exp: Calc.t(Exp.t),
-            ~ctx: Calc.t(SemanticCtx.t),
-            ~editor: Calc.t(CodeSelectable.Model.t),
-            ~info_map: Calc.t(Statics.Map.t),
-            ~ana,
-            model: model,
-          ) =>
-    switch (model) {
-    | SingleStep(m) =>
-      let+ (m, h, e, v) =
-        SingleStep.calculate(
-          ~settings,
-          ~hidden,
-          ~exp,
-          ~ctx,
-          ~editor,
-          ~info_map,
-          ~ana,
-          m,
-        );
-      (SingleStep(m): model, h, e, v);
-    | InductionStep(m) =>
-      let+ (m, h, e, v) =
-        InductionStep.calculate(
-          ~settings,
-          ~hidden,
-          ~exp,
-          ~ctx,
-          ~editor,
-          ~info_map,
-          ~ana,
-          m,
-        );
-      (InductionStep(m): model, h, e, v);
-    | ForallStep(m) =>
-      let+ (m, h, e, v) =
-        ForallStep.calculate(
-          ~settings,
-          ~hidden,
-          ~exp,
-          ~ctx,
-          ~editor,
-          ~info_map,
-          ~ana,
-          m,
-        );
-      (ForallStep(m): model, h, e, v);
-    | MissingStep(missing_step) =>
-      let next_steps =
-        missing_step.next_steps
-        |> {
-          let.calc settings = settings
-          and.calc exp = exp
-          and.calc ctx = ctx;
-          EvaluatorStep.get_status(~settings, exp, SemanticCtx.get_env(ctx));
-        };
-      let next_step_to_take =
-        Calc.Calculated(None)
-        |> {
-          let.calc next_steps: EvaluatorStep.status = next_steps;
-          switch (next_steps) {
-          | AutoStep(next) => Some(next)
-          | AvailableSteps(_) => None
-          };
-        }
-        |> Calc.get_value;
-      switch (next_step_to_take) {
-      | Some(evalobj) =>
-        calculate(
-          ~settings,
-          ~info_map,
-          ~exp=exp |> Calc.make_new,
-          ~ctx=ctx |> Calc.make_new,
-          SingleStep({
-            persistent_evalobj: evalobj |> EvaluatorStep.persist,
-            evalobj: Calc.Pending,
-            next_exp: Calc.Pending,
-          }): model,
-          ~hidden,
-          ~editor,
-          ~ana,
-        )
-      | None =>
-        Some((
-          MissingStep(
-            MissingStep.Update.calculate(
-              ~settings=settings |> Calc.get_value,
-              exp,
-              info_map,
-              ctx,
-              next_steps,
-              missing_step,
-              editor,
-            ),
-          ),
-          Calc.set(false, hidden),
-          None,
-          Calc.NewValue(
-            // TODO: Incremental validity check
-            DHExp.fast_equal(
-              exp |> Calc.get_value,
-              Exp.temp(Atom(Bool(true))),
-            )
-              ? Some(true)
-              : DHExp.fast_equal(
-                  exp |> Calc.get_value,
-                  Exp.temp(Atom(Bool(false))),
-                )
-                  ? Some(false) : None,
-          ),
-        ))
-      };
-    | AxiomStep(m) =>
-      let+ (m, h, e, v) =
-        AxiomStep.calculate(
-          ~settings,
-          ~hidden,
-          ~exp,
-          ~ctx,
-          ~editor,
-          ~info_map,
-          ~ana,
-          m,
-        );
-      (AxiomStep(m): model, h, e, v);
-    | AlgebriteStep(m) =>
-      let+ (m, h, e, v) =
-        AlgebriteStep.calculate(
-          ~settings,
-          ~hidden,
-          ~exp,
-          ~ctx,
-          ~editor,
-          ~info_map,
-          ~ana,
-          m,
-        );
-      (AlgebriteStep(m): model, h, e, v);
-    };
-
-  let get_cursor_info = (~inject, ~focus: focus, model: model) =>
-    Cursor.(
-      switch (focus, model) {
-      | (SingleStep(focus), SingleStep(model)) =>
-        let+ focus_info =
-          SingleStep.get_cursor_info(
-            ~inject=x => inject(SingleStep(x): action),
-            ~focus,
-            model,
-          );
-        (SingleStep(focus_info): action);
-      | (InductionStep(focus), InductionStep(model)) =>
-        let+ focus_info =
-          InductionStep.get_cursor_info(
-            ~inject=x => inject(InductionStep(x): action),
-            ~focus,
-            model,
-          );
-        (InductionStep(focus_info): action);
-      | (ForallStep(focus), ForallStep(model)) =>
-        let+ focus_info =
-          ForallStep.get_cursor_info(
-            ~inject=x => inject(ForallStep(x): action),
-            ~focus,
-            model,
-          );
-        (ForallStep(focus_info): action);
-      | (MissingStep(selection), MissingStep(model)) =>
-        let+ focus_info =
-          MissingStep.Selection.get_cursor_info(
-            ~inject=x => inject(MissingStep(x): action),
-            ~selection,
-            model,
-          );
-        (MissingStep(focus_info): action);
-      | (AxiomStep(focus), AxiomStep(model)) =>
-        let+ focus_info =
-          AxiomStep.get_cursor_info(
-            ~inject=x => inject(AxiomStep(x): action),
-            ~focus,
-            model,
-          );
-        (AxiomStep(focus_info): action);
-      | (AlgebriteStep(focus), AlgebriteStep(model)) =>
-        let+ focus_info =
-          AlgebriteStep.get_cursor_info(
-            ~inject=x => inject(AlgebriteStep(x): action),
-            ~focus,
-            model,
-          );
-        (AlgebriteStep(focus_info): action);
-      | (
-          SingleStep(_) | InductionStep(_) | ForallStep(_) | MissingStep(_) |
-          AxiomStep(_) |
-          AlgebriteStep(_),
-          _,
-        ) => Cursor.empty
-      }
-    );
-
-  let view_content =
-      (
-        ~globals: Globals.t,
-        ~focus: option(focus),
-        ~inject: action => Ui_effect.t(unit),
-        ~take_focus: focus => Ui_effect.t(unit),
-        ~hide_stepper: Ui_effect.t(unit),
-        ~undo: option(Ui_effect.t(unit)),
-        ~is_toplevel: bool,
-        model: model,
-      ) => {
-    let f =
-      switch (model) {
-      | SingleStep(m) =>
-        SingleStep.view_content(
-          ~focus=
-            switch (focus) {
-            | Some(SingleStep(f)) => Some(f)
-            | _ => None
-            },
-          ~inject=x => inject(SingleStep(x)),
-          ~take_focus=x => take_focus(SingleStep(x)),
-          m,
-        )
-      | InductionStep(m) =>
-        InductionStep.view_content(
-          ~focus=
-            switch (focus) {
-            | Some(InductionStep(f)) => Some(f)
-            | _ => None
-            },
-          ~inject=x => inject(InductionStep(x)),
-          ~take_focus=x => take_focus(InductionStep(x)),
-          m,
-        )
-      | ForallStep(m) =>
-        ForallStep.view_content(
-          ~focus=
-            switch (focus) {
-            | Some(ForallStep(f)) => Some(f)
-            | _ => None
-            },
-          ~inject=x => inject(ForallStep(x)),
-          ~take_focus=x => take_focus(ForallStep(x)),
-          m,
-        )
-      | MissingStep(_) => (
-          (~globals as _, ~hide_stepper as _, ~undo as _, ~is_toplevel as _) =>
-            []
-        )
-      | AxiomStep(m) =>
-        AxiomStep.view_content(
-          ~focus=
-            switch (focus) {
-            | Some(AxiomStep(f)) => Some(f)
-            | _ => None
-            },
-          ~inject=x => inject(AxiomStep(x)),
-          ~take_focus=x => take_focus(AxiomStep(x)),
-          m,
-        )
-      | AlgebriteStep(m) =>
-        AlgebriteStep.view_content(
-          ~focus=
-            switch (focus) {
-            | Some(AlgebriteStep(f)) => Some(f)
-            | _ => None
-            },
-          ~inject=x => inject(AlgebriteStep(x)),
-          ~take_focus=x => take_focus(AlgebriteStep(x)),
-          m,
-        )
-      };
-    f(~globals, ~hide_stepper, ~undo, ~is_toplevel);
-  };
-
-  let view_justification =
-      (
-        ~globals: Globals.t,
-        ~focus: option(focus),
-        ~inject: action => Ui_effect.t(unit),
-        ~take_focus: focus => Ui_effect.t(unit),
-        ~hide_stepper: Ui_effect.t(unit),
-        ~undo: option(Ui_effect.t(unit)),
-        ~is_toplevel: bool,
-        model: model,
-      ) =>
-    switch (model) {
-    | SingleStep(m) =>
-      SingleStep.view_justification(
-        ~globals,
-        ~focus=
-          switch (focus) {
-          | Some(SingleStep(f)) => Some(f)
-          | _ => None
-          },
-        ~inject=x => inject(SingleStep(x)),
-        ~take_focus=x => take_focus(SingleStep(x)),
-        ~hide_stepper,
-        ~undo,
-        ~is_toplevel,
-        m,
-      )
-    | InductionStep(m) =>
-      InductionStep.view_justification(
-        ~globals,
-        ~focus=
-          switch (focus) {
-          | Some(InductionStep(f)) => Some(f)
-          | Some(_)
-          | None => None
-          },
-        ~inject=x => inject(InductionStep(x)),
-        ~take_focus=x => take_focus(InductionStep(x)),
-        ~hide_stepper,
-        ~undo,
-        ~is_toplevel,
-        m,
-      )
-    | ForallStep(m) =>
-      ForallStep.view_justification(
-        ~globals,
-        ~focus=
-          switch (focus) {
-          | Some(ForallStep(f)) => Some(f)
-          | Some(_)
-          | None => None
-          },
-        ~inject=x => inject(ForallStep(x)),
-        ~take_focus=x => take_focus(ForallStep(x)),
-        ~hide_stepper,
-        ~undo,
-        ~is_toplevel,
-        m,
-      )
-    | MissingStep(m) =>
-      MissingStep.View.view_justification(
-        ~globals,
-        ~is_toplevel,
-        ~hide_stepper,
-        ~undo,
-        m,
-      )
-    | AxiomStep(m) =>
-      AxiomStep.view_justification(
-        ~globals,
-        ~focus=
-          switch (focus) {
-          | Some(AxiomStep(f)) => Some(f)
-          | Some(_)
-          | None => None
-          },
-        ~inject=x => inject(AxiomStep(x)),
-        ~take_focus=x => take_focus(AxiomStep(x)),
-        ~hide_stepper,
-        ~undo,
-        ~is_toplevel,
-        m,
-      )
-    | AlgebriteStep(m) =>
-      AlgebriteStep.view_justification(
-        ~globals,
-        ~focus=
-          switch (focus) {
-          | Some(AlgebriteStep(f)) => Some(f)
-          | Some(_)
-          | None => None
-          },
-        ~inject=x => inject(AlgebriteStep(x)),
-        ~take_focus=x => take_focus(AlgebriteStep(x)),
-        ~hide_stepper,
-        ~undo,
-        ~is_toplevel,
-        m,
-      )
-    };
-}
-
-and Stepper: {
-  include
-    STEPPER with
-      type model = step_model and
-      type persistent = persistent_step and
-      type action = step_action and
-      type focus = step_focus;
-  let get_validity: step_model => option(bool);
-} = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type model = step_model;
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent = persistent_step;
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type action = step_action;
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type focus = step_focus;
-
-  let init = {
-    expr: Calc.Pending,
-    editor: Calc.Pending,
-    step_kind: MissingStep(MissingStep.Model.init),
-    next_step: None,
-    hidden: Calc.Pending,
-    proof_validity: Calc.Pending,
-    editor_info_map: Calc.Pending,
-  };
-
-  let rec persist = (model: model): persistent => {
-    {
-      step_kind: StepKind.persist(model.step_kind),
-      next_step: model.next_step |> Option.map(~f=persist),
-    };
-  };
-
-  let rec unpersist = (p: persistent): model => {
-    {
-      expr: Calc.Pending,
-      editor: Calc.Pending,
-      step_kind: StepKind.unpersist(p.step_kind),
-      next_step: p.next_step |> Option.map(~f=unpersist),
-      hidden: Calc.Pending,
-      proof_validity: Calc.Pending,
-      editor_info_map: Calc.Pending,
-    };
-  };
-
-  let get_validity = (model: model) =>
-    model.proof_validity
-    |> Calc.get_saved_exc(
-         ~print="get_validity called before calculate on stepper",
-       );
-
-  let rec update =
-          (~settings, action: step_action, model: step_model)
-          : Updated.t(step_model) => {
-    Updated.(
-      switch (action, model.step_kind, model.next_step) {
-      | (EditorAction(ea), _, _) =>
-        switch (model.editor) {
-        | Calc.Pending => model |> raise_invalid_action
-        | Calc.Calculated(editor) =>
-          let* new_editor =
-            CodeSelectable.Update.update(~settings, ea, editor);
-          {
-            ...model,
-            editor: Calc.Calculated(new_editor),
-          };
-        }
-      | (NextStep(a), _, Some(ns)) =>
-        let* new_next_step = update(~settings, a, ns);
-        {
-          ...model,
-          next_step: Some(new_next_step),
-        };
-      | (NextStep(_), _, None) => model |> raise_invalid_action
-      | (RemoveStep, _, _) =>
-        {
-          ...model,
-          step_kind: MissingStep(MissingStep.Model.init),
-        }
-        |> return
-      | (StepForward(idx), MissingStep(ms), _) =>
-        let msns =
-          ms.next_steps
-          |> Calc.get_saved_exc(~print="StepForward")
-          |> (
-            fun
-            | AutoStep(_) => []
-            | AvailableSteps(msns) => msns
-          );
-        switch (List.nth(msns, idx)) {
-        | Some(evalobj) =>
-          {
-            ...model,
-            step_kind:
-              SingleStep({
-                persistent_evalobj: evalobj |> EvaluatorStep.persist,
-                evalobj: Calc.Calculated(evalobj),
-                next_exp: Calc.Pending,
-              }),
-          }
-          |> return
-        | None => model |> raise_invalid_action
-        };
-      | (StepForward(_), _, _) => model |> raise_invalid_action
-      | (AddInduction(exp), MissingStep(_), _) =>
-        {
-          ...model,
-          step_kind: InductionStep(InductionStep.init(~exp?, ())),
-        }
-        |> return
-      | (AddInduction(_), _, _) => model |> raise_invalid_action
-      | (AddForall, MissingStep(_), _) =>
-        {
-          ...model,
-          step_kind: ForallStep(ForallStep.init(init)),
-        }
-        |> return
-      | (AddForall, _, _) => model |> raise_invalid_action
-      | (
-          AddAxiomStep(name, at_idx, at_exp, direction, equality),
-          MissingStep(_),
-          _,
-        ) =>
-        {
-          ...model,
-          step_kind:
-            AxiomStep({
-              name,
-              at_idx,
-              at_exp,
-              direction,
-              equality,
-              next_exp: Calc.Pending,
-            }),
-        }
-        |> return
-      | (AddAxiomStep(_, _, _, _, _), _, _) => model |> raise_invalid_action
-      | (AddAlgebriteStep(at_idx, at_exp, with_exp), MissingStep(_), _) =>
-        {
-          ...model,
-          step_kind:
-            AlgebriteStep({
-              at_idx,
-              at_exp,
-              with_exp,
-              next_exp: Calc.Pending,
-            }),
-        }
-        |> return
-      | (AddAlgebriteStep(_, _, _), _, _) => model |> raise_invalid_action
-      | (StepKindAction(sk_action), _, _) =>
-        let* new_step_kind =
-          StepKind.update(~settings, sk_action, model.step_kind);
-        {
-          ...model,
-          step_kind: new_step_kind,
-        };
-      }
-    );
-  };
-
-  let rec calculate =
-          (
-            ~settings: Calc.t(CoreSettings.t),
-            ~exp as expr: Calc.t(Exp.t),
-            ~ctx: Calc.t(SemanticCtx.t),
-            ~ana: Calc.t(Typ.t),
-            {
-              expr: _,
-              editor,
-              step_kind,
-              next_step,
-              hidden,
-              proof_validity,
-              editor_info_map: info_map,
-            }: step_model,
-          )
-          : (step_model, Calc.t(Exp.t), Calc.t(option(bool))) => {
-    let editor =
-      editor
-      |> {
-        let.calc settings = settings
-        and.calc expr = expr
-        and.calc _ctx = ctx
-        and.calc _ana = ana;
-        expr |> CodeWithStatics.Model.mk_from_exp(~settings, ~root=Exp);
-      };
-    let info_map =
-      info_map
-      |> {
-        let.calc editor: CodeSelectable.Model.t = editor;
-        editor.statics.info_map;
-      };
-    let (step_kind, hidden, next_expr, inner_validity) =
-      StepKind.calculate(
-        ~settings,
-        ~ctx,
-        ~exp=expr,
-        ~hidden,
-        ~editor,
-        ~info_map,
-        ~ana,
-        step_kind,
-      )
-      |> OptUtil.get(() =>
-           MissingStep(MissingStep.Model.init)
-           |> StepKind.calculate(
-                ~settings,
-                ~ctx,
-                ~exp=expr,
-                ~hidden,
-                ~editor,
-                ~info_map,
-                ~ana,
-              )
-           |> Option.value_exn
-         );
-    let (next_step, last_expr, next_validity) =
-      switch (next_expr) {
-      | Some(next_expr) =>
-        let next_step = Option.value(~default=init, next_step);
-        let (next_step, last_expr, next_validity) =
-          calculate(~settings, ~exp=next_expr, ~ctx, ~ana, next_step);
-        (Some(next_step), last_expr, next_validity);
-      | None => (None, expr, inner_validity)
-      };
-
-    let proof_validity =
-      proof_validity
-      |> {
-        let.calc next_validity = next_validity
-        and.calc inner_validity = inner_validity;
-        switch (next_validity, inner_validity) {
-        | (Some(true), Some(true)) => Some(true)
-        | (Some(false), Some(false)) => Some(false)
-        | _ => None
-        };
-      };
-
-    /* re-analyze a step's editor only when it, or what it shows, changed:
-       every step re-analyzed on every pass made each click cost the whole
-       trace's statics, several times over */
-    let is_edited =
-      Calc.is_new(editor)
-      || Calc.is_new(expr)
-      || Calc.is_new(settings)
-      || Calc.is_new(ctx)
-      || Calc.is_new(ana);
-    let editor =
-      CodeSelectable.Update.calculate(
-        ~is_dynamic_term=true,
-        ~settings=Calc.get_value(settings),
-        ~is_edited,
-        ~ctx=Calc.get_value(ctx) |> SemanticCtx.get_ctx,
-        ~dynamics=Dynamics.Map.empty,
-        ~ana=Calc.get_value(ana),
-        ~stitch=_ => Calc.get_value(expr),
-        Calc.get_value(editor),
-      );
-
-    (
-      {
-        expr: expr |> Calc.save,
-
-        editor: Calc.Calculated(editor),
-        step_kind,
-        next_step,
-        hidden: hidden |> Calc.save,
-        proof_validity: proof_validity |> Calc.save,
-        editor_info_map: info_map |> Calc.save,
-      },
-      last_expr,
-      proof_validity,
-    );
-  };
-
-  let rec get_cursor_info =
-          (~inject, ~focus: step_focus, model: step_model)
-          : Cursor.cursor(step_action) => {
-    Cursor.(
-      switch (focus, model.step_kind, model.next_step) {
-      | (StepKindFocus(sk), skm, _) =>
-        let+ ci =
-          StepKind.get_cursor_info(
-            ~inject=x => inject(StepKindAction(x)),
-            ~focus=sk,
-            skm,
-          );
-        StepKindAction(ci);
-      | (Here(a), _, _) =>
-        let+ ci =
-          StepperEditor.Selection.get_cursor_info(
-            ~inject=x => inject(EditorAction(x)),
-            ~selection=a,
-            model.editor |> Calc.get_saved_exc(~print="Step editor selection"),
-          );
-        EditorAction(ci);
-      | (Next(a), _, Some(next_step)) =>
-        let+ ci =
-          get_cursor_info(
-            ~inject=x => inject(NextStep(x): action),
-            ~focus=a,
-            next_step,
-          );
-        NextStep(ci);
-      | (Next(_), _, None) => Cursor.empty
-      }
-    );
-  };
-
-  let rec view_step =
-          (
-            ~globals: Globals.t,
-            ~take_focus: step_focus => Ui_effect.t(unit),
-            ~inject: step_action => Ui_effect.t(unit),
-            ~hide_stepper: Ui_effect.t(unit),
-            ~focus: option(step_focus),
-            ~is_toplevel: bool=false,
-            ~undo: option(Ui_effect.t(unit)),
-            model: step_model,
-          ) => {
-    let is_last_step = StepKind.is_missing_step(model.step_kind);
-    let is_skipped_step = model.hidden == Calc.Calculated(true);
-    let showing_skiped_steps =
-      globals.settings.core.evaluation.show_hidden_steps;
-    let showing_history = globals.settings.core.evaluation.stepper_history;
-    let this_step_shown =
-      is_last_step
-      || showing_history
-      && (!is_skipped_step || showing_skiped_steps);
-    let current_step =
-      if (!this_step_shown) {
-        [];
-      } else {
-        let taken_steps =
-          switch (model.step_kind) {
-          | SingleStep(m) => [
-              m.evalobj
-              |> Calc.get_saved_exc(~print="SingleStep")
-              |> EvaluatorStep.get_step_id,
-            ]
-          | AxiomStep(m) => [m.at_exp |> Exp.rep_id]
-          | _ => []
-          };
-        let next_steps =
-          switch (model.step_kind) {
-          | MissingStep(m) =>
-            m.next_steps
-            |> Calc.get_saved_exc(~print="next_steps")
-            |> (
-              fun
-              | AutoStep(_) => []
-              | AvailableSteps(steps) => steps
-            )
-            |> List.map(~f=step => step |> EvaluatorStep.get_step_id)
-          | _ => []
-          };
-        let selected_exp =
-          switch (model.step_kind) {
-          | MissingStep(m) =>
-            m.selected_exp |> Calc.get_saved_opt |> Option.join
-          | _ => None
-          };
-        let refls =
-          switch (model.step_kind) {
-          | MissingStep(m) when globals.settings.core.evaluation.enable_proof =>
-            m.refls
-            |> Calc.get_saved_exc(~print="refls")
-            |> List.map(~f=Exp.rep_id)
-          | _ => []
-          };
-        let editor =
-          StepperEditor.View.view(
-            ~globals,
-            ~signal=
-              fun
-              | MakeActive => take_focus(Here())
-              | TakeStep(int) => inject(StepForward(int))
-              | Refl(int) => {
-                  let refl_exps =
-                    switch (model.step_kind) {
-                    | MissingStep(m) =>
-                      m.refls |> Calc.get_saved_exc(~print="refls")
-                    | _ => []
-                    };
-                  let from_exp = List.nth_exn(refl_exps, int);
-                  inject(
-                    AddAxiomStep(
-                      "reflexivity",
-                      ProofHacks.exp_idx(
-                        from_exp,
-                        model.expr |> Calc.get_saved_exc(~print="expr"),
-                      ),
-                      from_exp,
-                      Direction.Right,
-                      "Reflexive(==)",
-                    ),
-                  );
-                },
-            ~inject=x => inject(EditorAction(x)),
-            ~selected=
-              switch (focus) {
-              | Some(Here(_)) => true
-              | _ => false
-              },
-            ~selected_id=selected_exp |> Option.map(~f=Exp.rep_id),
-            ~overlays=
-              switch (model.step_kind) {
-              | MissingStep(m)
-                  when globals.settings.core.evaluation.enable_proof =>
-                MissingStep.View.view_overlay(
-                  ~globals,
-                  ~info_map=
-                    model.editor_info_map
-                    |> Calc.get_saved_exc(~print="info_map"),
-                  ~inject=x => inject(StepKindAction(MissingStep(x))),
-                  ~selected=
-                    switch (focus) {
-                    | Some(StepKindFocus(MissingStep(s))) => Some(s)
-                    | _ => None
-                    },
-                  ~signal=
-                    fun
-                    | HideStepper => hide_stepper
-                    | MakeActive(s) =>
-                      take_focus(StepKindFocus(MissingStep(s)))
-                    | AddForall => inject(AddForall)
-                    | AddInduction(exp) => inject(AddInduction(exp))
-                    | AddAxiomStep(name, idx, e1, dir, eq) =>
-                      inject(AddAxiomStep(name, idx, e1, dir, eq))
-                    | AddAlgebriteStep(idx, e1, e2) =>
-                      inject(AddAlgebriteStep(idx, e1, e2))
-                    | TakeStep(i) => inject(StepForward(i))
-                    | Refl(i) => {
-                        let refl_exps =
-                          switch (model.step_kind) {
-                          | MissingStep(m) =>
-                            m.refls |> Calc.get_saved_exc(~print="refls")
-                          | _ => []
-                          };
-                        let from_exp = List.nth_exn(refl_exps, i);
-                        inject(
-                          AddAxiomStep(
-                            "reflexivity",
-                            ProofHacks.exp_idx(
-                              from_exp,
-                              model.expr |> Calc.get_saved_exc(~print="expr"),
-                            ),
-                            from_exp,
-                            Direction.Right,
-                            "Reflexive(==)",
-                          ),
-                        );
-                      },
-                  ~editor=model.editor |> Calc.get_saved_exc(~print="Editor"),
-                  m,
-                )
-              | _ => []
-              },
-            StepperEditor.Model.{
-              editor: model.editor |> Calc.get_saved_exc(~print="Editor"),
-              taken_steps,
-              next_steps,
-              refls,
-            },
-          );
-        let justification =
-          StepKind.view_justification(
-            ~globals: Globals.t,
-            ~take_focus=f => take_focus(StepKindFocus(f)),
-            ~hide_stepper,
-            ~inject=a => inject(StepKindAction(a)),
-            ~is_toplevel,
-            ~focus=
-              switch (focus) {
-              | Some(StepKindFocus(sk)) => Some(sk)
-              | _ => None
-              },
-            ~undo,
-            model.step_kind,
-          );
-        let step_content =
-          StepKind.view_content(
-            ~globals,
-            ~take_focus=f => take_focus(StepKindFocus(f)),
-            ~hide_stepper,
-            ~inject=a => inject(StepKindAction(a)),
-            ~focus=
-              switch (focus) {
-              | Some(StepKindFocus(sk)) => Some(sk)
-              | _ => None
-              },
-            ~is_toplevel,
-            ~undo,
-            model.step_kind,
-          );
-        WebUtil.[
-          Node.div(
-            ~attrs=
-              [Attr.class_("step-border")]
-              @ (is_skipped_step ? [Attr.class_("hidden")] : []),
-            [
-              WebUtil.div_c(
-                "step-display",
-                [
-                  div_c("equiv", [Node.text("≡")]),
-                  div_c("step-output", [editor]),
-                  justification,
-                ],
-              ),
-            ]
-            @ step_content,
-          ),
-        ];
-      };
-    let next_step =
-      Option.map(
-        ~f=
-          view_step(
-            ~globals,
-            ~is_toplevel,
-            ~take_focus=f => take_focus(Next(f)),
-            ~hide_stepper,
-            ~inject=x => inject(NextStep(x)),
-            ~focus=
-              switch (focus) {
-              | Some(Next(s)) => Some(s)
-              | _ => None
-              },
-            ~undo=
-              if (model.hidden |> Calc.get_saved_exc(~print="hidden")) {
-                undo;
-              } else {
-                Some(inject(RemoveStep));
-              },
-          ),
-        model.next_step,
-      )
-      |> Option.value(~default=[]);
-    current_step @ next_step;
-  };
-
-  let view =
-      (
-        ~globals: Globals.t,
-        ~take_focus: step_focus => Ui_effect.t(unit),
-        ~inject: step_action => Ui_effect.t(unit),
-        ~hide_stepper: Ui_effect.t(unit),
-        ~focus: option(step_focus),
-        ~is_toplevel: bool,
-        root_step,
-      ) => {
-    WebUtil.[
-      Node.div(
-        ~attrs=[Attr.classes(["stepper", "cell-result"])],
-        view_step(
-          ~globals,
-          ~take_focus,
-          ~hide_stepper,
-          ~inject,
-          ~focus,
-          ~is_toplevel,
-          ~undo=None,
-          root_step,
-        ),
-      ),
-    ];
-  };
-};
```

</details>

<details>
<summary><code>src/web/app/editors/stepper/StepperTargetBox.re</code> · Deleted with the old stepper.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperTargetBox.re" summary="Deleted with the old stepper." baseBlob="7aa4bfa671b30d1b617e2d17ab09805af2a0776c" -->

```diff
@@ -1,70 +0,0 @@
-open Util;
-open WebUtil;
-
-module F = (Stepper: StepInterface.STEPPER) => {
-  let target_box =
-      (
-        ~globals: Globals.t,
-        ~inject,
-        ~take_focus,
-        ~hide_stepper,
-        ~focus,
-        ~is_toplevel,
-        stepper: Stepper.model,
-        target: Language.Exp.t,
-        reached: Language.Exp.t,
-      )
-      : list(Node.t) => {
-    let stepper_view =
-      Stepper.view(
-        ~globals,
-        ~inject,
-        ~take_focus,
-        ~hide_stepper,
-        ~focus,
-        ~is_toplevel,
-        stepper,
-      );
-    let step_placeholder = () =>
-      Node.div(
-        ~attrs=[
-          Attr.classes(["stepper", "cell-result", "step-placeholder"]),
-        ],
-        [div_c("step-border", [Node.text("...")])],
-      );
-    let target_editor =
-      CodeViewable.view_any(
-        ~globals,
-        ~settings=
-          Haz3lcore.ExpToSegment.Settings.of_core(
-            ~inline=false,
-            globals.settings.core,
-          ),
-        Exp(target),
-      );
-    let target_step = () =>
-      Node.div(
-        ~attrs=[Attr.classes(["stepper", "cell-result", "target-step"])],
-        [
-          div_c(
-            "step-border",
-            [
-              div_c(
-                "step-display",
-                [
-                  div_c("equiv", [Node.text("≡?")]),
-                  div_c("step-output", [target_editor]),
-                  Node.text("target"),
-                ],
-              ),
-            ],
-          ),
-        ],
-      );
-    if (Language.Exp.fast_equal(target, reached)) {
-      stepper_view;
-    } else {
-      stepper_view @ [step_placeholder(), target_step()];
-    };
-  };
-};
```

</details>

<details>
<summary><code>src/web/app/explainthis/ExplainThis.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThis.re" baseBlob="8dc344a54bfbc09e3cf1549a41e6e79ebe2b6316" -->

```diff
@@ -1557,9 +1557,6 @@ let decide =
       let tpat_id = IdTagged.rep_id(tpat);
       let tbody_id = IdTagged.rep_id(typ);
       get_message(RecTyp.rec_(~tpat_id, ~tbody_id));
-    | ProofOf(exp) =>
-      let body_id = IdTagged.rep_id(exp);
-      get_message(ProofOfTyp.proof_of(~body_id));
     | Arrow(arg, result) =>
       let arg_id = IdTagged.rep_id(arg);
       let result_id = IdTagged.rep_id(result);
```

</details>

<details>
<summary><code>src/web/app/explainthis/ExplainThisForm.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThisForm.re" baseBlob="a809621b800ee2fd7c7dab3ff253eb785616ca47" -->

```diff
@@ -101,7 +101,6 @@ type example_id =
   | TupleExtension3
   | Let(let_examples)
   | Theorem
-  | ProofOf
   | Forall
   | Yes
   | UseExp1
```

</details>

<details>
<summary><code>src/web/app/explainthis/ExplainThisForm.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThisForm.re" baseBlob="a809621b800ee2fd7c7dab3ff253eb785616ca47" -->

```diff
@@ -224,7 +225,6 @@ type form_id =
   | LetExp(pat_sub_form_id)
   | FixExp(pat_sub_form_id)
   | TheoremExp
-  | ProofObjectExp
   | TypFunApExp
   | FunApExp
   | ConApExp
```

</details>

<details>
<summary><code>src/web/app/explainthis/ExplainThisForm.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThisForm.re" baseBlob="a809621b800ee2fd7c7dab3ff253eb785616ca47" -->

```diff
@@ -285,7 +285,6 @@ type form_id =
   | DotTyp
   | Label
   | ForallExp
-  | ProofOfTyp
   | LabelledSumTyp
   | SumTypUnaryConstructorDef
   | SumTypNullaryConstructorDef
```

</details>

<details>
<summary><code>src/web/app/explainthis/data/ProofObjectExp.re</code> · The `proof_object` docs entry is deleted.</summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofObjectExp.re" summary="The `proof_object` docs entry is deleted." baseBlob="b158ae344b21c48790d0639e5f89b9818758db49" -->

```diff
@@ -1,24 +0,0 @@
-open Haz3lcore;
-open Example;
-open ExplainThisForm;
-
-let typ = typ("t");
-let proof_of_exp_coloring_ids = (~typ_id: Id.t): list((Id.t, Id.t)) => [
-  (Piece.id(typ), typ_id),
-];
-let proof_of_exp_form = [mk_proof_of([[space(), typ, space()]])];
-let proof_of_exp = (~typ_id: Id.t): form => {
-  id: ProofObjectExp,
-  syntactic_form: proof_of_exp_form,
-  colorings: proof_of_exp_coloring_ids(~typ_id),
-  expandable_id: None,
-  explanation:
-    sprintf(
-      "A placeholder for a proof of [*goal*](%s).",
-      Id.to_string(typ_id),
-    ),
-  examples: [],
-};
-
-let proof_of_exps = (~typ_id: Id.t): group =>
-  singleton(proof_of_exp(~typ_id));
```

</details>

<details>
<summary><code>src/web/app/explainthis/data/ProofOfTyp.re</code> · The `proof_of` docs entry is deleted.</summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofOfTyp.re" summary="The `proof_of` docs entry is deleted." baseBlob="fb7a6994ce18f90e49744b0e3f48565d19ce084f" -->

```diff
@@ -1,23 +0,0 @@
-open Haz3lcore;
-open Example;
-open ExplainThisForm;
-
-let e = exp("e");
-let proof_of_typ_coloring_ids = (~body_id: Id.t): list((Id.t, Id.t)) => [
-  (Piece.id(e), body_id),
-];
-let proof_of_typ_form = [mk_proof_of([[space(), e, space()]])];
-let proof_of_typ = (~body_id: Id.t): form => {
-  id: ProofOfTyp,
-  syntactic_form: proof_of_typ_form,
-  colorings: proof_of_typ_coloring_ids(~body_id),
-  expandable_id: None,
-  explanation:
-    sprintf(
-      "This type asserts that the [*enclosed boolean*](%s) is in fact true.",
-      Id.to_string(body_id),
-    ),
-  examples: [],
-};
-
-let proof_of = (~body_id: Id.t): group => singleton(proof_of_typ(~body_id));
```

</details>

<details>
<summary><code>src/web/app/sidebar/DebugSidebar.re</code></summary>

<!-- changetour:hunk file="src/web/app/sidebar/DebugSidebar.re" baseBlob="72272e30e3ead7bdfe1eaf82e656601002013bbd" -->

```diff
@@ -562,6 +562,8 @@ let info_view = (~globals, ~raw, ci: Info.t): list(Node.t) =>
   | InfoMPat(m) => mpat_view(~globals, ~raw, m)
   | Secondary(s) => secondary_view(~globals, s)
   | InfoDrv(d) => drv_view(~globals, d)
+  | InfoProof(_) =>
+    section(~globals, "InfoProof", () => [field_str("(proof)", "—")])
   };
 
 /* ---- Syntax sections: the syntactic/zipper layer under the cursor, ----
```

</details>

<details>
<summary><code>src/web/app/sidebar/ProblemSidebar.re</code></summary>

<!-- changetour:hunk file="src/web/app/sidebar/ProblemSidebar.re" baseBlob="e73f680162a46c0558d1618f649b910c17f1aa00" -->

```diff
@@ -73,7 +73,8 @@ let problem_status_view = (~globals, ci: Language.Info.t): Node.t =>
       ~attrs=[clss(["problem-description"])],
       [text(Language.Cls.show(cls))],
     )
-  | Secondary(_) => div([])
+  | Secondary(_)
+  | InfoProof(_) => div([])
   };
 
 let line_num_view =
```

</details>

<details>
<summary><code>src/web/exercises/SyntaxTest.re</code></summary>

<!-- changetour:hunk file="src/web/exercises/SyntaxTest.re" baseBlob="708d77c77795610aac6590f0a15e9c9d90ff0e77" -->

```diff
@@ -66,7 +66,7 @@ let rec find_fn = (name: string, uexp: Exp.t, l: list(Exp.t)): list(Exp.t) => {
   switch (uexp.term) {
   | Let(up, def, body) =>
     l |> find_in_let(name, up, def) |> find_fn(name, body)
-  | Theorem(up, def, body) =>
+  | Theorem(up, def, _, body) =>
     l |> find_in_let(name, up, def) |> find_fn(name, body)
   | ListLit(ul)
   | Tuple(ul) =>
```

</details>

<details>
<summary><code>src/web/exercises/SyntaxTest.re</code></summary>

<!-- changetour:hunk file="src/web/exercises/SyntaxTest.re" baseBlob="708d77c77795610aac6590f0a15e9c9d90ff0e77" -->

```diff
@@ -84,7 +84,6 @@ let rec find_fn = (name: string, uexp: Exp.t, l: list(Exp.t)): list(Exp.t) => {
   | TyAlias(_, _, u1)
   | Use(_, u1)
   | Test(u1)
-  | ProofObject(u1)
   | HintedTest(u1, _)
   | Closure(_, u1)
   | Filter(_, u1) => l |> find_fn(name, u1)
```

</details>

<details>
<summary><code>src/web/exercises/SyntaxTest.re</code></summary>

<!-- changetour:hunk file="src/web/exercises/SyntaxTest.re" baseBlob="708d77c77795610aac6590f0a15e9c9d90ff0e77" -->

```diff
@@ -231,10 +230,9 @@ let rec var_mention = (name: string, uexp: Exp.t): bool => {
   | Let(p, def, body) =>
     (var_mention_upat(name, p) ? false : var_mention(name, body))
     || var_mention(name, def)
-  | Theorem(p, thm, body) =>
+  | Theorem(p, thm, _, body) =>
     (var_mention_upat(name, p) ? false : var_mention(name, body))
     || var_mention(name, thm)
-  | ProofObject(e) => var_mention(name, e)
   | TypFun(_, u, _)
   | TypAp(u, _)
   | Test(u)
```

</details>

<details>
<summary><code>src/web/exercises/SyntaxTest.re</code></summary>

<!-- changetour:hunk file="src/web/exercises/SyntaxTest.re" baseBlob="708d77c77795610aac6590f0a15e9c9d90ff0e77" -->

```diff
@@ -330,10 +328,9 @@ let rec var_applied = (name: string, uexp: Exp.t): bool => {
   | Let(p, def, body) =>
     (var_mention_upat(name, p) ? false : var_applied(name, body))
     || var_applied(name, def)
-  | Theorem(p, thm, body) =>
+  | Theorem(p, thm, _, body) =>
     (var_mention_upat(name, p) ? false : var_applied(name, body))
     || var_applied(name, thm)
-  | ProofObject(e) => var_applied(name, e)
   | TypFun(_, u, _)
   | Test(u)
   | HintedTest(u, _)
```

</details>

<details>
<summary><code>src/web/exercises/SyntaxTest.re</code></summary>

<!-- changetour:hunk file="src/web/exercises/SyntaxTest.re" baseBlob="708d77c77795610aac6590f0a15e9c9d90ff0e77" -->

```diff
@@ -452,10 +449,9 @@ let rec tail_check = (name: string, uexp: Exp.t): bool => {
   | Let(p, def, body) =>
     var_mention_upat(name, p) || var_mention(name, def)
       ? false : tail_check(name, body)
-  | Theorem(p, thm, body) =>
+  | Theorem(p, thm, _, body) =>
     var_mention_upat(name, p) || var_mention(name, thm)
       ? false : tail_check(name, body)
-  | ProofObject(_) => false
   | ListLit(l)
   | Tuple(l) =>
     //If l has no recursive calls then true
```

</details>

<details>
<summary><code>src/web/util/WorkerServer.re</code></summary>

<!-- changetour:hunk file="src/web/util/WorkerServer.re" baseBlob="11f2cd4b32f73d9dbd7494d910bc7d11171ea073" -->

```diff
@@ -230,7 +233,7 @@ let error_response = exn =>
   };
 
 let evaluate_sync = (req_value: Request.value): Response.value => {
-  let Request.{expr, eval_info_map, prev} = req_value;
+  let Request.{expr, eval_info_map, prev, _} = req_value;
   switch (
     Language.Evaluator.evaluate(
       ~prev,
```

</details>

<details>
<summary><code>src/web/util/WorkerServer.re</code></summary>

<!-- changetour:hunk file="src/web/util/WorkerServer.re" baseBlob="11f2cd4b32f73d9dbd7494d910bc7d11171ea073" -->

```diff
@@ -319,7 +322,7 @@ let planned_reuse:
   ref([]);
 
 let predict_reuse_for_request = ((key, req_value): (key, Request.value)) => {
-  let Request.{expr, eval_info_map, prev} = req_value;
+  let Request.{expr, eval_info_map, prev, _} = req_value;
   let stream =
     if (!wants_incremental(req_value)) {
       Language.IncrEval.empty;
```

</details>

<details>
<summary><code>src/web/util/WorkerServer.re</code></summary>

<!-- changetour:hunk file="src/web/util/WorkerServer.re" baseBlob="11f2cd4b32f73d9dbd7494d910bc7d11171ea073" -->

```diff
@@ -366,7 +369,7 @@ let timed_eval: 'a. (unit => 'a) => 'a =
   };
 
 let start_evaluation = (req_value: Request.value): evaluation_start => {
-  let Request.{expr, eval_info_map, prev} = req_value;
+  let Request.{expr, eval_info_map, prev, _} = req_value;
   let planned = take_planned_reuse(expr);
   switch (
     Language.Evaluator.start_yielding_evaluation(
```

</details>

<details>
<summary><code>src/web/view/StepperView.re</code> · The old StepperView is deleted.</summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" summary="The old StepperView is deleted." baseBlob="3fe80a2cd8af9d4d31f937dbd5d78a794fa6dc38" -->

```diff
@@ -1,126 +0,0 @@
-open Util;
-open Language;
-
-/* This file follows conventions in [docs/ui-architecture.md] */
-
-module Model = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t = {
-    cached_elab_subst: Calc.saved(Exp.t),
-    root: StepperBase.step_model,
-  };
-
-  let init = {
-    cached_elab_subst: Calc.Pending,
-    root: StepperBase.init_step,
-  };
-
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type persistent = {root: StepperBase.persistent_step};
-
-  let persist = (model: t): persistent => {
-    root: StepperBase.Stepper.persist(model.root),
-  };
-
-  let unpersist = (p: persistent): t => {
-    {
-      cached_elab_subst: Calc.Pending,
-      root: StepperBase.Stepper.unpersist(p.root),
-    };
-  };
-
-  let get_validity = (m: t) => StepperBase.Stepper.get_validity(m.root);
-};
-
-module Update = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t = StepperBase.step_action;
-
-  let update = (~settings, action, model: Model.t) => {
-    open Updated;
-    let* root = StepperBase.Stepper.update(~settings, action, model.root);
-    {
-      ...model,
-      root,
-    };
-  };
-
-  let calculate =
-      (
-        ~settings: Calc.t(CoreSettings.t),
-        ~ctx: Calc.t(SemanticCtx.t),
-        elab: Calc.t(Exp.t),
-        ~ana=Calc.OldValue(Typ.fresh(Unknown(SynSwitch))),
-        {cached_elab_subst, root}: Model.t,
-      )
-      : Model.t => {
-    let elab_subst =
-      cached_elab_subst
-      |> {
-        open Calc.Syntax;
-        let.calc elab = elab;
-        elab |> Substitution.in_exp(Builtins.env_init) |> Exp.replace_all_ids;
-      };
-    let (root, _, _) =
-      StepperBase.Stepper.calculate(
-        ~settings,
-        ~ctx,
-        ~exp=elab_subst,
-        ~ana,
-        root,
-      );
-    {
-      cached_elab_subst: elab_subst |> Calc.save,
-      root,
-    };
-  };
-};
-
-module Focus = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type t = StepperBase.step_focus;
-
-  open Cursor;
-
-  let get_cursor_info =
-      (~inject, ~focus: t, model: Model.t): cursor(Update.t) => {
-    let+ ci =
-      StepperBase.Stepper.get_cursor_info(~inject, ~focus, model.root);
-    ci;
-  };
-};
-
-module View = {
-  [@deriving (show({with_path: false}), sexp, yojson)]
-  type event =
-    | MakeActive(Focus.t)
-    | HideStepper;
-
-  let view =
-      (
-        ~globals: Globals.t,
-        ~signal: event => Ui_effect.t(unit),
-        ~inject: Update.t => Ui_effect.t(unit),
-        ~selected: option(Focus.t),
-        ~is_toplevel=true,
-        model: Model.t,
-      ) => {
-    let settings_modal =
-      is_toplevel && globals.settings.core.evaluation.show_settings
-        ? SettingsModal.view(
-            ~inject=u => globals.inject_global(Set(u)),
-            globals.settings.core.evaluation,
-          )
-        : [];
-    settings_modal
-    @ StepperBase.Stepper.view(
-        ~globals,
-        ~take_focus=f => signal(MakeActive(f)),
-        ~hide_stepper=signal(HideStepper),
-        ~inject=u => inject(u),
-        ~is_toplevel,
-        ~focus=selected,
-        model.root,
-      );
-  };
-};
```

</details>

<details>
<summary><code>src/web/www/style.css</code></summary>

<!-- changetour:hunk file="src/web/www/style.css" baseBlob="5d018a9a6a904aed75c1f37df331aa13803f1365" -->

```diff
@@ -21,7 +21,6 @@
 @import "style/test-panel.css";
 @import "style/cell.css";
 @import "style/dynamics.css";
-@import "style/stepper.css";
 @import "style/toggle.css";
 @import "style/theorems.css";
 @import "style/hsod.css";
```

</details>

<details>
<summary><code>src/web/www/style/stepper.css</code> · The old stepper's CSS is deleted.</summary>

<!-- changetour:hunk file="src/web/www/style/stepper.css" summary="The old stepper's CSS is deleted." baseBlob="e0318552442c18866ceee49aab7c554748f22902" -->

```diff
@@ -1,373 +0,0 @@
-/* STEPPER */
-
-.stepper {
-  display: flex;
-  flex-direction: column;
-  gap: 0;
-  padding: 0;
-}
-
-.step-border {
-  padding: 0.5em;
-  padding-left: 1.2em;
-  border-top: 1px dotted var(--cell-result-border);
-  display: flex;
-  flex-direction: column;
-  gap: 0.5em;
-}
-
-.step-border.hidden {
-  background-color: var(--cell-result-hidden);
-}
-
-.step-display {
-  display: flex;
-  flex-direction: row;
-  gap: 0.5em;
-}
-
-.step-output {
-  flex-grow: 1;
-}
-
-.stepper-controls {
-  display: flex;
-  flex-direction: row;
-  gap: 0.5em;
-}
-
-.induction-scrut {
-  display: flex;
-  flex-direction: row;
-  gap: 0.5em;
-  align-items: center;
-}
-
-.induction-case {
-  display: flex;
-  flex-direction: column;
-  gap: 0.5em;
-  margin-left: 2em;
-}
-
-.induction-case .stepper {
-  margin-left: 2em;
-}
-.induction-case-header {
-  display: flex;
-  flex-direction: row;
-  gap: 0.5em;
-  align-items: center;
-  border-top: 1px dotted var(--cell-result-border);
-  padding-top: 0.5em;
-  margin-left: -1em;
-}
-
-.induction-case-hypothesis {
-  display: flex;
-  flex-direction: row;
-  gap: 0.5em;
-  margin-left: 3em;
-  align-items: center;
-}
-
-.induction-case-patten {
-  display: flex;
-  flex-direction: row;
-  gap: 0.5em;
-  align-items: center;
-}
-
-.stepper .subtle-button {
-  opacity: 0;
-  cursor: pointer;
-  border-radius: 2rem;
-  -webkit-transition: all 0.3s;
-  -moz-transition: all 0.3s;
-  -o-transition: all 0.3s;
-  -ms-transition: all 0.3s;
-  transition: all 0.3s;
-}
-
-.add-case-button {
-  margin-left: 2.5em;
-  color: --frame-4;
-}
-
-.stepper .subtle-button:hover {
-  opacity: 1;
-}
-
-.stepper .induction-case:hover .subtle-button {
-  opacity: 1;
-}
-
-*:hover > .subtle-button {
-  opacity: 1;
-}
-
-/* The hexagon is drawn by ::before rather than by clipping the wrapper:
- * clip-path would also clip the editor's context menu and its backdrop. The
- * transparent border keeps the wrapper the size it was with the real one. */
-.inline-editor-wrapper {
-  position: relative;
-  padding: 0.2em 0.5em 0.2em 0.5em;
-  border: 1px solid transparent;
-}
-
-/* Positioned with z-index auto, so it paints under the editor's (positioned)
- * code-container, which comes later in the tree. */
-.inline-editor-wrapper::before {
-  content: "";
-  position: absolute;
-  inset: -1px;
-  pointer-events: none;
-  background-color: var(--light-page-color);
-  border: 1px dotted var(--cell-result-border);
-  clip-path: polygon(
-    0.5em 0%,
-    calc(100% - 0.5em) 0%,
-    100% 50%,
-    calc(100% - 0.5em) 100%,
-    0.5em 100%,
-    0% 50%
-  );
-}
-
-/* PROVER */
-
-.missing-step-overlay-align {
-  position: absolute;
-}
-
-/* Every result row is an isolated stacking context, so a later sibling row
- * (or editor layers up to --projector-overlay-z, e.g. .code-text) would paint
- * over the active proof row's controls and an open assumptions/rewrite panel.
- * Raise the nested row above them; only nested rows, so the outermost proof
- * stays an ordinary isolated cell and the page's context menu stays on top. */
-.cell-result .cell-result:has(.missing-step-overlay-align) {
-  position: relative;
-  z-index: var(--proof-step-raised-z);
-}
-
-.cell-result .cell-result:has(.axiom-box, .rewrite-box) {
-  z-index: var(--proof-step-panel-z);
-}
-
-/* A context menu opened inside a proof (in a case pattern, the induction
- * scrutinee or a rewrite box) shares the proof's stacking context with the
- * raised rows above, so it and its backdrop have to clear them too. */
-.cell-result .context-menu-backdrop {
-  z-index: calc(var(--proof-step-panel-z) + 1);
-}
-
-.cell-result .context-menu {
-  z-index: calc(var(--proof-step-panel-z) + 2);
-}
-
-.proof-context-box {
-  position: absolute;
-  top: calc(100% + 0.5em);
-  left: 2em;
-  z-index: var(--context-inspector-z);
-  display: flex;
-  flex-direction: column;
-  gap: 0.5em;
-}
-
-.proof-selection-buttons {
-  display: flex;
-  flex-direction: row;
-  gap: 0.5em;
-}
-
-.proof-button {
-  cursor: pointer;
-  pointer-events: all;
-  background-color: var(--surface-accent-strong);
-  color: var(--text-sunken) !important;
-  padding: 0.2em 0.5em;
-  border-radius: 0.2em;
-  white-space: nowrap;
-}
-
-.axiom-box {
-  background-color: var(--menu-bkg);
-  border-radius: 0 0 0.5em 0;
-  outline: 0.6px solid var(--menu-outline);
-  box-shadow: 0px 10px 20px var(--menu-shadow);
-  padding: 10px;
-  display: flex;
-  flex-direction: column;
-  gap: 5px;
-}
-
-.rewrite-box {
-  background-color: var(--menu-bkg);
-  border-radius: 0 0 0.5em 0;
-  outline: 0.6px solid var(--menu-outline);
-  box-shadow: 0px 10px 20px var(--menu-shadow);
-  padding: 10px;
-  display: flex;
-  flex-direction: column;
-  gap: 5px;
-}
-
-/* STEPPER (OLD) */
-
-.stepper-justification {
-  width: 260px;
-}
-
-.substituted {
-  text-decoration: line-through;
-  color: var(--text-default);
-}
-
-/* TILES */
-
-.overlays .child-line {
-  /* To make it align to shard shadows */
-  translate: 0 0.02px;
-}
-
-.step-next > svg.shard > path,
-.step-next > svg.shard > path *:not(.EmptyHole *, .EmptyHole) {
-  fill: var(--step-next-fill) !important;
-  cursor: pointer;
-}
-.step-refl > svg.shard > path,
-.step-refl > svg.shard > path *:not(.EmptyHole *, .EmptyHole) {
-  fill: var(--exp-ap) !important;
-  cursor: pointer;
-}
-.step-taken > svg.shard > path,
-.step-taken > svg.shard > path *:not(.EmptyHole *, .EmptyHole) {
-  border: 1px var(--border-soft);
-  fill: var(--text-faint);
-}
-
-.step-next > svg > path.child-line {
-  stroke: var(--border-success-muted);
-}
-.step-taken > svg > path.child-line {
-  stroke: var(--border-soft);
-}
-.step-refl > svg > path.child-line {
-  stroke: var(--border-typ);
-}
-
-.step-next > svg.shard {
-  pointer-events: all;
-  cursor: pointer;
-  z-index: var(--stepper-interactive-z) !important;
-  filter: drop-shadow(1px 1px var(--shadow-success-muted)) !important;
-}
-.step-refl > svg.shard {
-  pointer-events: all;
-  cursor: pointer;
-  z-index: var(--stepper-interactive-z) !important;
-  filter: drop-shadow(1px 1px var(--shadow-typ)) !important;
-}
-.step-taken > svg.shard {
-  filter: drop-shadow(1px 1px var(--shadow-soft)) !important;
-}
-
-/* In high contrast the plate cannot carry the highlight on its own. The ink
-   sits at an extreme, so a fill far enough from the page to read as a
-   highlight is also close enough to the text to bury it; and a green fill on
-   a neutral page is no highlight at all to a reader who cannot see the hue.
-   So the plate stays beside the page (the Colors slide pins it per scheme)
-   and the highlight moves to a stroke, which costs the text on it nothing.
-
-   `--hazel-contrast` is published by the Colors slide for exactly this (see
-   ../README.md). Gating on it is what keeps the regular schemes pixel-identical. */
-@container style(--hazel-contrast: high) {
-  .step-next > svg.shard > path {
-    stroke: var(--border-success);
-    stroke-width: 1.5px;
-  }
-}
-
-.cell-result .code {
-  pointer-events: none;
-}
-
-/* STEPPER SETTINGS */
-
-.settings-modal {
-  position: fixed;
-  top: 50%;
-  left: 50%;
-  transform: translate(-50%, -50%);
-  width: 300px;
-  max-width: 100%;
-  max-height: 100%;
-  background-color: var(--light-page-color);
-  border-radius: 0.4em;
-  z-index: var(--modal-z);
-  box-sizing: border-box;
-  padding: 1em;
-}
-
-.settings-modal-top {
-  justify-content: right;
-  display: flex;
-}
-
-.modal-back {
-  z-index: var(--modal-back-z);
-  position: fixed;
-  top: 0;
-  left: 0;
-  width: 100%;
-  height: 100%;
-  background-color: var(--SHADOW);
-}
-
-.settings-toggle .toggle-switch {
-  margin-right: 1em;
-}
-
-.settings-toggle {
-  margin-bottom: 0.3em;
-}
-
-.settings-modal .icon:hover svg {
-  animation: wobble 0.6s ease 0s 1 normal forwards;
-  transform: scale(130%);
-  filter: brightness(1.1);
-}
-
-.settings-modal .icon {
-  cursor: pointer;
-  color: var(--text-muted);
-  height: 20px;
-  left: 7px;
-  bottom: 7px;
-}
-
-.settings-modal .icon svg {
-  fill: var(--text-muted);
-}
-
-.settings-modal .icon.disabled {
-  opacity: 0.35;
-}
-
-.settings-modal .icon.disabled:hover svg {
-  transform: scale(100%);
-  cursor: not-allowed;
-}
-
-.assumption-box {
-  display: flex;
-  flex-direction: row;
-  gap : 1em;
-  align-items: center;
-  margin-left: 2em;
-}
-
-.step-placeholder {
-  background-color: var(--test-panel-bkg)
-}
```

</details>

<details>
<summary><code>test/Test_Editing.re</code></summary>

<!-- changetour:hunk file="test/Test_Editing.re" baseBlob="1dbf9c07b9a4b869939fddfca16a1087cb0e06ab" -->

```diff
@@ -6060,6 +6060,7 @@ let fold_tests = [
     },
   ),
 ];
+
 let tests = [
   ("Editing.Fold", fold_tests),
   ("Editing.PendingDelim", pending_delim_tests),
```

</details>

<details>
<summary><code>test/Test_Elaboration.re</code></summary>

<!-- changetour:hunk file="test/Test_Elaboration.re" baseBlob="910327997d821b6b00d09d279568c1a6cb156e78" -->

```diff
@@ -69,7 +69,7 @@ let adt_node_ids = exp => {
       go(body);
     | Let(_, def, body)
     | Seq(def, body)
-    | Theorem(_, def, body) =>
+    | Theorem(_, def, _, body) =>
       go(def);
       go(body);
     | If(c, t, f) =>
```

</details>

<details>
<summary><code>test/Test_Elaboration.re</code></summary>

<!-- changetour:hunk file="test/Test_Elaboration.re" baseBlob="910327997d821b6b00d09d279568c1a6cb156e78" -->

```diff
@@ -87,7 +87,6 @@ let adt_node_ids = exp => {
     | Projector(_, e)
     | Asc(e, _)
     | Use(_, e)
-    | ProofObject(e)
     | Closure(_, e) => go(e)
     | Deferral(_) => ()
     | Fun(_, body, _, _)
```

</details>

<details>
<summary><code>test/Test_Grammar.re</code></summary>

<!-- changetour:hunk file="test/Test_Grammar.re" baseBlob="4f46b54bb0693fade2309dd680158ccb8967929f" -->

```diff
@@ -58,8 +58,13 @@ let sample_expression = (cls_exp: Exp.cls): Grammar.UnitGrammar.exp => {
       | LivelitAp => livelit_ap(Forward, livelit_name("^slider"), int(1))
       | Var => var("x")
       | Let => let_(Pat.empty_hole(), empty_hole(), empty_hole())
-      | Theorem => theorem(Pat.empty_hole(), empty_hole(), empty_hole())
-      | ProofObject => proof_object(Exp.empty_hole())
+      | Theorem =>
+        theorem(
+          Pat.empty_hole(),
+          empty_hole(),
+          Proof.empty_hole(),
+          empty_hole(),
+        )
       | Forall => forall(Pat.empty_hole(), empty_hole())
       | FixF => fix_f(Pat.empty_hole(), empty_hole(), None)
       | TyAlias =>
```

</details>

<details>
<summary><code>test/Test_Grammar.re</code></summary>

<!-- changetour:hunk file="test/Test_Grammar.re" baseBlob="4f46b54bb0693fade2309dd680158ccb8967929f" -->

```diff
@@ -162,7 +167,6 @@ let sample_type = (cls_typ: Typ.cls): Grammar.UnitGrammar.typ => {
       | Parens => parens(unknown(Hole(EmptyHole)))
       | Rec => rec_(TPat.var("x"), unknown(Hole(EmptyHole)))
       | Poly => poly(TPat.var("x"), unknown(Hole(EmptyHole)))
-      | ProofOf => proof_of(Exp.var("x"))
       | EmptyHole => unknown(Hole(EmptyHole))
       | SynSwitch => unknown(SynSwitch)
       | Internal => unknown(Internal)
```

</details>

<details>
<summary><code>test/Test_PromptFactory.re</code></summary>

<!-- changetour:hunk file="test/Test_PromptFactory.re" baseBlob="c310652ce932450c21dd018b76f38480eadc48d5" -->

```diff
@@ -85,7 +85,6 @@ let reserved = [
   "type",
   "typfun",
   "use",
-  "proof_object",
   "of_jdmt",
   "of_ctx",
   "of_prop",
```

</details>

<details>
<summary><code>test/Test_PromptFactory.re</code></summary>

<!-- changetour:hunk file="test/Test_PromptFactory.re" baseBlob="c310652ce932450c21dd018b76f38480eadc48d5" -->

```diff
@@ -109,7 +108,6 @@ let soft_reserved = [
   "matched_prod",
   "matched_sum",
   "poly",
-  "proof_of",
   "rec",
   "then",
   "val",
```

</details>

<details>
<summary><code>test/Test_ProofHacks.re</code> · Tests of ProofHacks are deleted with it.</summary>

<!-- changetour:hunk file="test/Test_ProofHacks.re" summary="Tests of ProofHacks are deleted with it." baseBlob="72e913ad079dae7dd71c707a932dcdd25aa06f0a" -->

```diff
@@ -1,102 +0,0 @@
-/* Tests for the proof helpers in ProofRule and ProofHacks that look through
-   Parens and Projector wrappers. */
-
-open Alcotest;
-
-let parse_exp = (s: string) => {
-  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
-  | Some(e) => e
-  | None => Alcotest.fail("Failed to parse expression: " ++ s)
-  };
-};
-
-let tests = (
-  "ProofHacks",
-  [
-    test_case("Parenthesized forall body is an equality rule", `Quick, () =>
-      List.iter(
-        ~f=
-          src =>
-            check(
-              Alcotest.bool,
-              src,
-              true,
-              switch (Language.ProofRule.exp_to_rule(parse_exp(src))) {
-              | {conclusion: Equality(_), _} => true
-              | {conclusion: Other(_), _} => false
-              },
-            ),
-        [
-          "forall n -> n + 0 == n",
-          "forall n -> (n + 0 == n)",
-          "(forall n -> (n + 0 == n))",
-          "^^fold(forall n -> ^^fold(n + 0 == n))",
-        ],
-      )
-    ),
-    test_case("exp_to_pat keeps every pattern-like form", `Quick, () =>
-      List.iter(
-        ~f=
-          src => {
-            /* The same text read as a pattern: the parameter of a lambda */
-            let pat =
-              switch (parse_exp("fun " ++ src ++ " -> ?").term) {
-              | Fun(p, _, _, _) => p
-              | _ => fail("expected a lambda for: " ++ src)
-              };
-            let converted = Language.ProofHacks.exp_to_pat(parse_exp(src));
-            check(
-              Alcotest.bool,
-              src
-              ++ " gives "
-              ++ Language.Pat.show(converted)
-              ++ " not "
-              ++ Language.Pat.show(pat),
-              true,
-              Language.Pat.fast_equal(converted, pat),
-            );
-          },
-        ["_", "(a=x, _)", "^^fold(x)", "Some((x, _))"],
-      )
-    ),
-    test_case("Folded sub-pattern yields one inductive hypothesis", `Quick, () =>
-      List.iter(
-        ~f=
-          pat_src => {
-            let src =
-              "case (? : (rec t -> +Z+S(t))) | "
-              ++ pat_src
-              ++ " => 0 | _ => 1 end";
-            let exp = parse_exp(src);
-            let (m, _) =
-              Language.Statics.mk(
-                Language.CoreSettings.on,
-                Language.Builtins.ctx_init(Some(Int)),
-                exp,
-              );
-            let pat =
-              switch (exp.term) {
-              | Match(_, [(p, _), ..._]) => p
-              | _ => fail("expected a case expression: " ++ src)
-              };
-            let t =
-              switch (
-                Language.Statics.Map.ty_of(Language.Pat.rep_id(pat), m)
-              ) {
-              | Some(t) => t
-              | None => fail("no type for pattern: " ++ src)
-              };
-            check(
-              Alcotest.int,
-              pat_src,
-              1,
-              List.length(
-                Language.ProofHacks.get_inductive_hypotheses(m, t, pat),
-              ),
-            );
-          },
-        ["S(n)", "S((n))", "S(^^fold(n))"],
-      )
-    ),
-  ],
-);
```

</details>

<details>
<summary><code>test/Test_StepperPasses.re</code> · Tests of the old stepper's passes are deleted.</summary>

<!-- changetour:hunk file="test/Test_StepperPasses.re" summary="Tests of the old stepper's passes are deleted." baseBlob="04741cb1b25a5e90d4464b323adedd82bb9bdf09" -->

```diff
@@ -1,72 +0,0 @@
-open Alcotest;
-open Haz3lcore;
-
-/* A pass over a stepper (every click makes one) re-analyzes only the steps
-   that changed: the first step's analysis survives a second step and a
-   selection */
-
-let elab = (s: string): Language.Exp.t =>
-  switch (Parser.to_term(s, ~root=Language.Sort.Exp)) {
-  | Some(u) =>
-    let (_, elab) =
-      Language.Statics.mk(
-        Language.CoreSettings.on,
-        Language.Builtins.ctx_init(Some(Int)),
-        u,
-      );
-    elab;
-  | None => Alcotest.fail("could not parse: " ++ s)
-  };
-
-let ctx =
-  Language.SemanticCtx.of_ctx_and_env(
-    Language.Builtins.ctx_init(None),
-    Language.Builtins.closure_env,
-  );
-
-/* the analysis itself: a pass rebuilds the record around it (targets) */
-let first_info_map = (m: Web.StepperView.Model.t) =>
-  Util.Calc.get_saved_exc(~print="first step", m.root.editor).statics.
-    info_map;
-
-let passes = () => {
-  let e = elab("(1 + 2) + (3 + 4)");
-  let calc = (exp, m) =>
-    Web.StepperView.Update.calculate(
-      ~settings=Util.Calc.OldValue(Language.CoreSettings.on),
-      ~ctx=Util.Calc.OldValue(ctx),
-      exp,
-      m,
-    );
-  let step = (a, m) =>
-    calc(
-      Util.Calc.OldValue(e),
-      Web.StepperView.Update.update(~settings=Web.Settings.Model.init, a, m).
-        model,
-    );
-  /* the first steps are taken automatically (hidden), so a click lands at
-     the end of the trace */
-  let take = (m: Web.StepperView.Model.t) => {
-    let rec at_end =
-            (s: Web.StepperBase.step_model): Web.StepperBase.step_action =>
-      switch (s.next_step) {
-      | Some(n) => NextStep(at_end(n))
-      | None => StepForward(0)
-      };
-    step(at_end(m.root), m);
-  };
-  let one = take(calc(Util.Calc.NewValue(e), Web.StepperView.Model.init));
-  let before = first_info_map(one);
-  let again = step(EditorAction(Select(All)), take(one));
-  check(
-    bool,
-    "the first step's analysis kept",
-    true,
-    phys_equal(before, first_info_map(again)),
-  );
-};
-
-let tests = (
-  "StepperPasses",
-  [test_case("passes are incremental", `Quick, passes)],
-);
```

</details>

<details>
<summary><code>test/Test_UnusedWarnings.re</code> · A test of the old `ProofOf` binder type goes.</summary>

<!-- changetour:hunk file="test/Test_UnusedWarnings.re" summary="A test of the old `ProofOf` binder type goes." baseBlob="0cc6a430a45ce02e1e6bfed7767b7457899e4815" -->

```diff
@@ -104,22 +104,6 @@ let tests = (
         );
       },
     ),
-    test_case(
-      "theorem: binder's info has the proof type",
-      `Quick,
-      () => {
-        let t = theorem_binder("theorem t = true in t", "t");
-        check(
-          bool,
-          "t : ProofOf(...)",
-          true,
-          switch (Typ.term_of(t.ty)) {
-          | ProofOf(_) => true
-          | _ => false
-          },
-        );
-      },
-    ),
     check_unused("forall: used binder", "forall (x : Int) -> x == x", []),
     check_unused("forall: unused binder", "forall (x : Int) -> true", ["x"]),
     check_unused(
```

</details>

<details>
<summary><code>test/evaluator/Test_Evaluator.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Evaluator.re" baseBlob="566a80aff109e786f7e5828d8b919a4640ef9e31" -->

```diff
@@ -24,7 +24,6 @@ let tests =
     Test_Evaluator_BuiltinsTupleOperations.tests,
     Test_Evaluator_TypAp.tests,
     Test_Stepper.tests,
-    Test_StepperBase.tests,
     Test_Evaluator_Properties.tests,
     Test_Evaluator_Performance.tests,
     Test_Evaluator_Modules.tests,
```

</details>

<details>
<summary><code>test/evaluator/Test_StepperBase.re</code> · Tests of the old StepperBase are deleted.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepperBase.re" summary="Tests of the old StepperBase are deleted." baseBlob="693db4f6da9c97c4fb0be97c0c8ebdfb582e3c0c" -->

```diff
@@ -1,664 +0,0 @@
-open Alcotest;
-open Language;
-open Test_Evaluator_Prelude;
-open Util;
-open Haz3lcore;
-
-// Import StepperBase types from web module
-module StepperBase = Web.StepperBase;
-
-// Helper constructors for step_kind_model
-module StepKindHelpers = {
-  // Create a SingleStep that will automatically take the next available step
-  let mk_auto_single_step = (exp: Exp.t): StepperBase.step_kind_model => {
-    let status =
-      EvaluatorStep.get_status(
-        ~settings=CoreSettings.on,
-        exp,
-        Environment.empty,
-      );
-    switch (status) {
-    | AutoStep(step)
-    | AvailableSteps([step, ..._]) =>
-      StepperBase.SingleStep({
-        persistent_evalobj: EvaluatorStep.persist(step),
-        evalobj: Calc.Pending,
-        next_exp: Calc.Pending,
-      })
-    | AvailableSteps([]) => failwith("No step available for expression")
-    };
-  };
-
-  // Create an AxiomStep at a specific subexpression
-  let mk_axiom_step =
-      (
-        ~name="reflexivity",
-        ~at_idx=0,
-        ~direction=Direction.Right,
-        ~equality="Reflexive(==)",
-        at_exp,
-      ) // Required parameter at the end
-      : StepperBase.step_kind_model => {
-    StepperBase.AxiomStep({
-      name,
-      at_idx,
-      at_exp,
-      direction,
-      equality,
-      next_exp: Calc.Pending,
-    });
-  };
-
-  // Create a MissingStep (for testing validation)
-  let mk_missing_step = (): StepperBase.step_kind_model =>
-    StepperBase.MissingStep(Web.MissingStep.Model.init);
-
-  // Create an InductionStep with a scrutinee expression
-  let mk_induction_step =
-      (~exp: option(Exp.t)=?, ()): StepperBase.step_kind_model =>
-    StepperBase.InductionStep(Web.InductionStep.init(~exp?, ()));
-};
-
-// Helper to create a minimal step model for testing
-let mk_test_step =
-    (~step_kind: StepperBase.step_kind_model, ~next_step=None, ())
-    : StepperBase.step_model => {
-  expr: Calc.Pending,
-  editor: Calc.Pending,
-  step_kind,
-  next_step,
-  hidden: Calc.Pending,
-  proof_validity: Calc.Pending,
-  editor_info_map: Calc.Pending,
-};
-
-// Helper constructors for InductionCase
-module InductionCaseHelpers = {
-  let mk_pattern_editor = (pattern_str: string): Web.CodeWithStatics.Model.t => {
-    let pattern_exp = parse_exp(pattern_str);
-    let editor =
-      Editor.Model.mk(
-        ~root=Exp,
-        Zipper.unzip(
-          ExpToSegment.exp_to_segment(
-            ~settings=ExpToSegment.Settings.editable(~inline=true),
-            pattern_exp,
-          ),
-        ),
-      );
-    Web.CodeWithStatics.Model.mk(editor);
-  };
-
-  // Create an InductionCase from a pattern string
-  let mk_case =
-      (
-        ~pattern_str: string,
-        ~inner_exp: option(Exp.t)=?,
-        ~last_exp: option(Exp.t)=?,
-        ~step: option(StepperBase.step_model)=?,
-        (),
-      )
-      : Web.InductionCase.model'(StepperBase.step_model) => {
-    {
-      pattern: mk_pattern_editor(pattern_str),
-      elab_pattern: Calc.Pending,
-      inner_exp:
-        inner_exp
-        |> Option.map(~f=exp => Calc.Calculated(exp))
-        |> Option.value(~default=Calc.Pending),
-      step: step |> Option.value(~default=StepperBase.init_step),
-      last_exp:
-        last_exp
-        |> Option.map(~f=exp => Calc.Calculated(exp))
-        |> Option.value(~default=Calc.Pending),
-      inner_ctx: Calc.Pending,
-      hypotheses: Calc.Pending,
-      constraint_: Calc.Pending,
-    };
-  };
-
-  // Build a step chain by linking step_kinds into next_step fields
-  let rec build_step_chain =
-          (step_kinds: list(StepperBase.step_kind_model))
-          : option(StepperBase.step_model) =>
-    switch (step_kinds) {
-    | [] => None
-    | [kind] => Some(mk_test_step(~step_kind=kind, ()))
-    | [kind, ...rest] =>
-      Some(
-        mk_test_step(~step_kind=kind, ~next_step=build_step_chain(rest), ()),
-      )
-    };
-
-  // Create an induction case from a pattern, goal, and list of step_kinds
-  let mk_case_with_steps =
-      (
-        ~pattern_str: string,
-        ~goal_str: string,
-        step_kinds: list(StepperBase.step_kind_model),
-      )
-      : Web.InductionCase.model'(StepperBase.step_model) => {
-    let goal_exp = parse_exp(goal_str);
-    let step =
-      switch (build_step_chain(step_kinds)) {
-      | Some(s) => s
-      | None => StepperBase.init_step
-      };
-    mk_case(~pattern_str, ~inner_exp=goal_exp, ~step, ());
-  };
-
-  // Create an InductionStep with scrutinee and cases
-  let mk_induction_with_cases =
-      (
-        ~scrut_str: string,
-        ~cases: list(Web.InductionCase.model'(StepperBase.step_model)),
-      )
-      : StepperBase.step_kind_model => {
-    // Create a complete InductionStep model directly by matching the structure
-    // Since we can't easily access the base fields, we create everything from scratch
-    let scrut_editor = mk_pattern_editor(scrut_str);
-
-    let ind_model: Web.InductionStep.model'(StepperBase.step_model) = {
-      scrut: scrut_editor,
-      cases,
-      elab_scrut_raw: Calc.Pending,
-      elab_scrut_sub: Calc.Pending,
-      scrut_ty: Calc.Pending,
-      scrut_co_ctx: Calc.Pending,
-      result: Calc.Pending,
-      join_exp: Calc.Pending,
-      is_exhaustive: Calc.Pending,
-      validity: Calc.Pending,
-    };
-
-    (StepperBase.InductionStep(ind_model): StepperBase.step_kind_model);
-  };
-};
-
-// Helper to run calculate with minimal dependencies
-let test_calculate =
-    (
-      ~exp: Exp.t,
-      ~ctx=Builtins.ctx_init(Some(Int)),
-      ~ana=IdTagged.FreshGrammar.Typ.int(), // Use a fresh type for ana
-      step: StepperBase.step_model,
-    )
-    : (StepperBase.step_model, Calc.t(Exp.t), Calc.t(option(bool))) => {
-  let settings = Calc.NewValue(CoreSettings.on);
-  let exp_calc = Calc.NewValue(exp);
-  let ctx_calc =
-    Calc.NewValue(SemanticCtx.of_ctx_and_env(ctx, Builtins.env_init));
-  let ana_calc = Calc.NewValue(ana);
-
-  StepperBase.Stepper.calculate(
-    ~settings,
-    ~exp=exp_calc,
-    ~ctx=ctx_calc,
-    ~ana=ana_calc,
-    step,
-  );
-};
-
-// Run a single step and return the result expression
-let run_single_step = (~exp, ~step_kind) => {
-  let step = mk_test_step(~step_kind, ());
-  let (_, final_exp, _) = test_calculate(~exp, step);
-  Calc.get_value(final_exp);
-};
-
-// Run a step chain and return the final result
-let run_step_chain =
-    (
-      ~initial_exp,
-      ~step_kinds: list(StepperBase.step_kind_model),
-      ~ctx=?,
-      (),
-    ) => {
-  switch (InductionCaseHelpers.build_step_chain(step_kinds)) {
-  | Some(root_step) =>
-    let (model, final_exp, validity) =
-      test_calculate(~exp=initial_exp, ~ctx?, root_step);
-    (model, Calc.get_value(final_exp), Calc.get_value(validity));
-  | None => failwith("Empty step chain")
-  };
-};
-
-let tests = (
-  "StepperBase",
-  [
-    // ============================================================
-    // Basic calculation tests
-    // ============================================================
-    test_case(
-      "calculate empty missing step",
-      `Quick,
-      () => {
-        let exp = parse_exp("1 + 2");
-        let step =
-          mk_test_step(~step_kind=StepKindHelpers.mk_missing_step(), ());
-        let (_, final_exp, _) = test_calculate(~exp, step);
-        check(
-          dhexp_typ,
-          "expression unchanged",
-          exp,
-          Calc.get_value(final_exp),
-        );
-      },
-    ),
-    // ============================================================
-    // SingleStep tests
-    // ============================================================
-    test_case(
-      "single step: simple arithmetic",
-      `Quick,
-      () => {
-        let exp = parse_exp("1 + 2");
-        let result =
-          run_single_step(
-            ~exp,
-            ~step_kind=StepKindHelpers.mk_auto_single_step(exp),
-          );
-        check(dhexp_typ, "1 + 2 -> 3", parse_exp("3"), result);
-      },
-    ),
-    test_case(
-      "single step: beta reduction",
-      `Quick,
-      () => {
-        let exp =
-          Exp.fresh(
-            Ap(
-              Forward,
-              Exp.fresh(
-                Fun(
-                  Pat.fresh(Var("x")),
-                  Exp.fresh(
-                    BinOp(
-                      Int(Plus),
-                      Exp.fresh(Var("x")),
-                      Exp.fresh(Atom(Int(Bigint.of_int(1)))),
-                    ),
-                  ),
-                  None,
-                  None,
-                ),
-              ),
-              Exp.fresh(Atom(Int(Bigint.of_int(5)))),
-            ),
-          );
-        let elab = elaborate(exp);
-        let result =
-          run_single_step(
-            ~exp=elab,
-            ~step_kind=StepKindHelpers.mk_auto_single_step(elab),
-          );
-        // After beta reduction, should have 5 + 1
-        let expected_pattern = parse_exp("5 + 1");
-        check(
-          dhexp_typ,
-          "(fun x -> x + 1)(5) reduces",
-          expected_pattern,
-          result,
-        );
-      },
-    ),
-    test_case(
-      "single step: let binding",
-      `Quick,
-      () => {
-        let exp = parse_exp("let x = 5 in x + 1");
-        let elab = elaborate(exp);
-        let result =
-          run_single_step(
-            ~exp=elab,
-            ~step_kind=StepKindHelpers.mk_auto_single_step(elab),
-          );
-        // After one step, should substitute x
-        let expected = parse_exp("5 + 1");
-        check(dhexp_typ, "let x = 5 in x + 1 -> 5 + 1", expected, result);
-      },
-    ),
-    // ============================================================
-    // Validity tests
-    // ============================================================
-    test_case(
-      "validity: true expression",
-      `Quick,
-      () => {
-        let exp = parse_exp("true");
-        let step =
-          mk_test_step(~step_kind=StepKindHelpers.mk_missing_step(), ());
-        let (_, _, validity) = test_calculate(~exp, step);
-        check(
-          option(bool),
-          "true is valid",
-          Some(true),
-          Calc.get_value(validity),
-        );
-      },
-    ),
-    test_case(
-      "validity: false expression",
-      `Quick,
-      () => {
-        let exp = parse_exp("false");
-        let step =
-          mk_test_step(~step_kind=StepKindHelpers.mk_missing_step(), ());
-        let (_, _, validity) = test_calculate(~exp, step);
-        check(
-          option(bool),
-          "false is refutable",
-          Some(false),
-          Calc.get_value(validity),
-        );
-      },
-    ),
-    test_case(
-      "validity: unknown expression",
-      `Quick,
-      () => {
-        let exp = parse_exp("42");
-        let step =
-          mk_test_step(~step_kind=StepKindHelpers.mk_missing_step(), ());
-        let (_, _, validity) = test_calculate(~exp, step);
-        check(
-          option(bool),
-          "42 is not a boolean",
-          None,
-          Calc.get_value(validity),
-        );
-      },
-    ),
-    test_case(
-      "validity: single step to true",
-      `Quick,
-      () => {
-        let exp = parse_exp("1 == 1");
-        let elab = elaborate(exp);
-        let step_kind = StepKindHelpers.mk_auto_single_step(elab);
-        let step = mk_test_step(~step_kind, ());
-        let (_, final_exp, validity) = test_calculate(~exp=elab, step);
-        // After evaluation, 1 == 1 should become true
-        check(
-          dhexp_typ,
-          "1 == 1 evaluates to true",
-          parse_exp("true"),
-          Calc.get_value(final_exp),
-        );
-        // But validity on a SingleStep checks the *next* expression
-        // So we need to check the model's proof_validity field
-        check(
-          option(bool),
-          "validity is Some(true)",
-          Some(true),
-          Calc.get_value(validity),
-        );
-      },
-    ),
-    // ============================================================
-    // Step Chain tests
-    // ============================================================
-    test_case(
-      "step chain: two arithmetic steps",
-      `Quick,
-      () => {
-        let exp = parse_exp("1 + 2 + 3");
-        let elab = elaborate(exp);
-        // First step: 1 + 2 -> 3
-        // Second step: 3 + 3 -> 6
-        let step1 = StepKindHelpers.mk_auto_single_step(elab);
-        let after_first = run_single_step(~exp=elab, ~step_kind=step1);
-        let step2 = StepKindHelpers.mk_auto_single_step(after_first);
-
-        let (_, final_exp, _) =
-          run_step_chain(~initial_exp=elab, ~step_kinds=[step1, step2], ());
-        check(dhexp_typ, "1 + 2 + 3 -> 6", parse_exp("6"), final_exp);
-      },
-    ),
-    test_case(
-      "step chain: validity propagation true",
-      `Quick,
-      () => {
-        // Chain that ends in true should have validity Some(true)
-        // Use a simpler expression that requires fewer steps
-        let exp = parse_exp("1 == 1");
-        let elab = elaborate(exp);
-
-        // Take one step: 1 == 1 -> true
-        let step1 = StepKindHelpers.mk_auto_single_step(elab);
-
-        let (_, final_exp, validity) =
-          run_step_chain(~initial_exp=elab, ~step_kinds=[step1], ());
-
-        check(dhexp_typ, "reduces to true", parse_exp("true"), final_exp);
-        check(option(bool), "chain validity is true", Some(true), validity);
-      },
-    ),
-    // ============================================================
-    // Equality tests
-    // ============================================================
-    test_case(
-      "equality: expression with same structure",
-      `Quick,
-      () => {
-        // Test that two expressions with same structure but different IDs
-        // are considered equal for validity purposes
-        let exp1 = parse_exp("true");
-        let exp2 = parse_exp("true");
-        // They should be equal according to DHExp.fast_equal
-        check(
-          bool,
-          "structurally equal",
-          true,
-          DHExp.fast_equal(exp1, exp2),
-        );
-      },
-    ),
-    // ============================================================
-    // InductionStep tests
-    // ============================================================
-    test_case(
-      "induction step: create with scrutinee",
-      `Quick,
-      () => {
-        // Test that we can create an InductionStep with a scrutinee
-        let scrut_exp = parse_exp("n");
-        let step_kind = StepKindHelpers.mk_induction_step(~exp=scrut_exp, ());
-        let step = mk_test_step(~step_kind, ());
-
-        // Just verify it calculates without crashing
-        let (_, _, _) = test_calculate(~exp=parse_exp("true"), step);
-        // If we get here, the test passed
-        check(bool, "induction step created", true, true);
-      },
-    ),
-    test_case(
-      "induction step: exhaustiveness check empty",
-      `Quick,
-      () => {
-        // An InductionStep with no cases should not be exhaustive
-        let scrut_exp = parse_exp("true");
-        let elab = elaborate(scrut_exp);
-        let step_kind = StepKindHelpers.mk_induction_step(~exp=elab, ());
-        let step = mk_test_step(~step_kind, ());
-
-        let (model, _, _) = test_calculate(~exp=parse_exp("true"), step);
-
-        // Extract the InductionStep from the model to check exhaustiveness
-        switch (model.step_kind) {
-        | StepperBase.InductionStep(ind_model) =>
-          let is_exhaustive =
-            ind_model.is_exhaustive
-            |> Calc.get_saved_exc(~print="is_exhaustive not calculated");
-          check(bool, "empty induction not exhaustive", false, is_exhaustive);
-        | _ => failwith("Expected InductionStep")
-        };
-      },
-    ),
-    test_case(
-      "induction step: validity with no cases on concrete type",
-      `Quick,
-      () => {
-        // An InductionStep with no cases on a concrete type (like Int) should be None (not valid)
-        // because it's not exhaustive
-        let scrut_exp = parse_exp("42"); // Int type - concrete
-        let elab = elaborate(scrut_exp);
-        let step_kind = StepKindHelpers.mk_induction_step(~exp=elab, ());
-        let step = mk_test_step(~step_kind, ());
-
-        let (model, _, _) = test_calculate(~exp=parse_exp("true"), step);
-
-        // Check that validity is None - concrete type with no cases is not valid
-        switch (model.step_kind) {
-        | StepperBase.InductionStep(ind_model) =>
-          let ind_validity =
-            ind_model.validity
-            |> Calc.get_saved_exc(~print="validity not calculated");
-          check(
-            option(bool),
-            "no cases on concrete type is not valid",
-            None,
-            ind_validity,
-          );
-        | _ => failwith("Expected InductionStep")
-        };
-      },
-    ),
-    test_case(
-      "induction step: calculate result expression",
-      `Quick,
-      () => {
-        // An InductionStep should calculate a result expression (join_exp)
-        let scrut_exp = parse_exp("n");
-        let step_kind = StepKindHelpers.mk_induction_step(~exp=scrut_exp, ());
-        let step = mk_test_step(~step_kind, ());
-
-        let (model, _, _) = test_calculate(~exp=parse_exp("true"), step);
-
-        // Check that result and join_exp are calculated
-        switch (model.step_kind) {
-        | StepperBase.InductionStep(ind_model) =>
-          let result = ind_model.result |> Calc.get_saved_opt;
-          let join_exp = ind_model.join_exp |> Calc.get_saved_opt;
-          // Both should be calculated (even if the result might be an error)
-          check(bool, "result is calculated", true, Option.is_some(result));
-          check(
-            bool,
-            "join_exp is calculated",
-            true,
-            Option.is_some(join_exp),
-          );
-        | _ => failwith("Expected InductionStep")
-        };
-      },
-    ),
-    // Complete proof of xs == xs by induction with proof steps
-    test_case(
-      "induction step: complete proof xs == xs",
-      `Quick,
-      () => {
-        // Build induction proof: for all xs, xs == xs
-        // The inductive case generates an inductive hypothesis "ih: tl == tl"
-        // by substituting xs->tl in the goal "xs == xs".
-        // Base case: [] == [] (by reflexivity)
-        // Inductive case: hd::tl == hd::tl (using reflexivity, with IH available)
-        // Note: The IH exists and could be used in a more complex proof
-        let step =
-          mk_test_step(
-            ~step_kind=
-              InductionCaseHelpers.mk_induction_with_cases(
-                ~scrut_str="xs",
-                ~cases=[
-                  InductionCaseHelpers.mk_case_with_steps(
-                    ~pattern_str="[]",
-                    ~goal_str="[] == []",
-                    [
-                      StepKindHelpers.mk_axiom_step(
-                        ~name="Reflexive(==)",
-                        ~equality="Reflexive(==)",
-                        parse_exp("[] == []"),
-                      ),
-                    ],
-                  ),
-                  InductionCaseHelpers.mk_case_with_steps(
-                    ~pattern_str="hd::tl",
-                    ~goal_str="hd::tl == hd::tl",
-                    [
-                      StepKindHelpers.mk_axiom_step(
-                        ~name="ih",
-                        ~equality="ih",
-                        parse_exp("tl"),
-                      ),
-                      StepKindHelpers.mk_axiom_step(
-                        ~name="Reflexive(==)",
-                        ~equality="Reflexive(==)",
-                        parse_exp("hd::tl == hd::tl"),
-                      ),
-                    ],
-                  ),
-                ],
-              ),
-            (),
-          );
-
-        // Run calculate on the entire proof structure
-        // Need to add xs to context with List type for IH generation to work
-        let xs_entry: Ctx.entry =
-          VarEntry({
-            name: "xs",
-            id: Id.invalid,
-            typ: List(Atom(Int) |> Typ.temp) |> Typ.temp,
-            custom_statics: None,
-          });
-        let ctx_with_xs =
-          Ctx.extend(Builtins.ctx_init(Some(Int)), xs_entry);
-        let (model, _, _) =
-          test_calculate(~exp=parse_exp("xs == xs"), ~ctx=ctx_with_xs, step);
-
-        // Verify the proof
-        switch (model.step_kind) {
-        | InductionStep({cases, is_exhaustive, validity, _}) =>
-          check(int, "should have 2 cases", 2, List.length(cases));
-          check(
-            bool,
-            "should be exhaustive",
-            true,
-            is_exhaustive
-            |> Calc.get_saved_opt
-            |> Option.value(~default=false),
-          );
-
-          // Verify inductive hypothesis IS generated
-          let inductive_case = List.nth_exn(cases, 1);
-          let hypotheses =
-            inductive_case.Web.InductionCase.hypotheses
-            |> Calc.get_saved_opt
-            |> Option.value(~default=[]);
-
-          check(
-            int,
-            "inductive case should have 2 hypotheses (case_eq and ih)",
-            2,
-            List.length(hypotheses),
-          );
-
-          let has_ih =
-            List.exists(
-              ~f=((binding, _)) => String.equal(binding.Binding.name, "ih"),
-              hypotheses,
-            );
-          check(bool, "should have 'ih' hypothesis", true, has_ih);
-
-          // Proof should be valid with reflexivity steps
-          check(
-            option(option(bool)),
-            "proof should be valid",
-            Some(Some(true)),
-            validity |> Calc.get_saved_opt,
-          );
-        | _ => Alcotest.fail("Expected InductionStep")
-        };
-      },
-    ),
-  ],
-);
```

</details>

<details>
<summary><code>test/haz3ltest.re</code></summary>

<!-- changetour:hunk file="test/haz3ltest.re" baseBlob="8b3e3b279459bad85efa5040d3d9926ee0bcf32c" -->

```diff
@@ -80,15 +80,14 @@ let (suite, exit_with_test_status) =
     @ Test_RoundtripFuzz.tests
     @ Test_LocalReformat.tests
     @ Test_MatchExp.tests
-    @ [Test_ProofHacks.tests]
     @ Test_RefractorSerialization.tests
     @ [
       Test_TableCore.tests,
-      Test_StepperPasses.tests,
       Test_TableTransforms.tests,
       Test_RichProbeRegistry.tests,
     ]
     @ Test_PrettyPrint.tests
+    @ Test_ProofLayout.tests
     @ Test_TyDi.tests
     @ [Test_Move.tests]
     @ [Test_UnusedWarnings.tests]
```

</details>

<details>
<summary><code>test/haz3ltest.re</code></summary>

<!-- changetour:hunk file="test/haz3ltest.re" baseBlob="8b3e3b279459bad85efa5040d3d9926ee0bcf32c" -->

```diff
@@ -118,6 +117,8 @@ let (suite, exit_with_test_status) =
     @ Test_ColorConfiguration.tests
     @ Test_ConfigurationMode.tests
     @ [Test_SettingsPanel.tests]
+    @ [Test_CellEditorPersistence.tests]
+    @ [Test_TheoremExercisePersistence.tests]
     @ Test_ShortcutAction.tests
     @ Test_Color.tests
     @ [Test_ExplainThis.tests],
```

</details>

<details>
<summary><code>test/statics/Test_Statics.re</code></summary>

<!-- changetour:hunk file="test/statics/Test_Statics.re" baseBlob="a20637673004c020e41b155728a2cd207a0cde35" -->

```diff
@@ -16,5 +16,7 @@ let tests =
     Test_Statics_Fixpoint.tests,
     Test_Statics_Properties.tests,
     Test_Statics_Parens.tests,
+    Test_Statics_Proof.tests,
     Test_Statics_DynamicError.tests,
+    Test_Statics_Noncomputable.tests,
   ];
```

</details>

<details>
<summary><code>test/statics/Test_Statics_Prelude.re</code></summary>

<!-- changetour:hunk file="test/statics/Test_Statics_Prelude.re" baseBlob="8cb2052498c17735ea9250adf5e9621d1b43fead" -->

```diff
@@ -46,7 +46,6 @@ let rec equal_mark: (Mark.t, Mark.t) => bool =
       j1 == j2 && List.equal(source_equal, s1, s2)
     | (DuplicateLabel(l1, t1), DuplicateLabel(l2, t2)) =>
       String.equal(l1, l2) && Typ.fast_equal(t1, t2)
-    | (CompareFun(t1), CompareFun(t2)) => Typ.fast_equal(t1, t2)
     | (DuplicateVar(n1, t1), DuplicateVar(n2, t2)) =>
       String.equal(n1, n2) && Typ.fast_equal(t1, t2)
     | (BadToken(s1), BadToken(s2)) => String.equal(s1, s2)
```

</details>

<details>
<summary><code>test/statics/Test_Statics_Prelude.re</code></summary>

<!-- changetour:hunk file="test/statics/Test_Statics_Prelude.re" baseBlob="8cb2052498c17735ea9250adf5e9621d1b43fead" -->

```diff
@@ -74,6 +73,7 @@ let rec equal_mark: (Mark.t, Mark.t) => bool =
       && i1 == i2
       && Typ.fast_equal(t1, t2)
     | (IsMulti, IsMulti) => true
+    | (CompareFun(t1), CompareFun(t2)) => Typ.fast_equal(t1, t2)
     | (FreeConstructor(c1), FreeConstructor(c2)) => Constructor.equal(c1, c2)
     | (ExplicitNonlabel, ExplicitNonlabel) => true
     | (
```

</details>

## Malformed proof text makes a hole

A rule tile left at sort Any by malformed proof text (a `have` with two `proof` clauses inside an `induction` case, then another `induction`) gets the Any-fallback mold, which lists no child sorts though the tile has two shards. MakeTerm read the child sort with `List.nth_exn` and raised. It now reads a missing sort as Any, so the text makes a hole term. The regression test is in Test_MakeTerm.

<details open>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code> · A missing child sort reads as Any.</summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" summary="A missing child sort reads as Any." baseBlob="8f709a913bd245871485ca1ffc381857f70c48ca" -->

```diff
@@ -1820,7 +1851,14 @@ and unsorted = (sort: Sort.t, skel: Skel.t, seg: Segment.t): unsorted => {
     | Tile({shards, children, _} as t) =>
       Aba.aba_triples(Aba.mk(shards, children))
       |> List.map(~f=((l, kid, r)) => {
-           let s = l + 1 == r ? List.nth_exn(Tile.mold(t).in_, l) : Sort.Any;
+           /* A tile stranded at a sort where its form has no row keeps
+              its shards but gets the Any-fallback mold, with no child
+              sorts, so a missing child sort is Any too. */
+           let s =
+             l + 1 == r
+               ? List.nth(Tile.mold(t).in_, l)
+                 |> Option.value(~default=Sort.Any)
+               : Sort.Any;
            go_s(s, Segment.skel(~sort=s, kid), kid);
          })
     };
```

</details>
