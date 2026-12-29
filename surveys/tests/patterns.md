# Pattern Matching, Coverage, and Pattern Statics: Test Reading and Survey

Status: initial reading, function inventory, real faults probed, and input counts complete; planted-mistake experiment and hole-closing commits follow.

## Page for the Maintainer

Worst first. Every program below was tried on `origin/dev` (`862454e091`) via `./hazel analyze` and `./hazel run` (or `haz3ltest`).

### Real Faults Found on `dev`

1. **`Cons` pattern short-circuits on an indeterminate head before seeing a mismatching tail (`PatternMatch.re:39-43`).**
   - Program:
     ```hazel
     case [?, 2] | 1 :: [] => "a" | _ => "b" end
     ```
     and
     ```hazel
     case [?, 2] | 1 :: 3 :: [] => "a" | _ => "b" end
     ```
   - On `dev`: both evaluate to stuck `case` expressions (`IndetMatch`), even though `[1]` and `[1, 3]` on `[?, 2]` both evaluate to `"b"` (`DoesNotMatch`), and `(1, 3)` on `(?, 2)` evaluates to `"b"`.
   - Cause: `PatternMatch.match_pattern` uses monadic `let*` for `Cons(x, xs)` instead of `combine_result(recur(x, x'), recur(xs, xs'))`. `ListLit` and `Tuple` use `combine_result` (where `IndetMatch ∧ DoesNotMatch = DoesNotMatch`); `Cons` does not.
   - Design rule questioned: `[p1, ..., pn]` and `p1 :: ... :: pn :: []` must have the same matching semantics, and conjunction of pattern matching over sub-patterns must be symmetric in `IndetMatch` vs `DoesNotMatch` (Kleene 3-valued logic).

2. **`ListLit` pattern against an indeterminate `Cons` short-circuits on tail length before checking known prefix elements (`PatternMatch.re:35-38`, `Unboxing.re:132-135`).**
   - Program:
     ```hazel
     case (1 :: ?) | [2] => "a" | _ => "b" end
     ```
     and
     ```hazel
     case (1 :: 2 :: ?) | [1, 3] => "a" | _ => "b" end
     ```
   - On `dev`: both evaluate to stuck `case` expressions (`IndetMatch`), whereas `2 :: []` on `1 :: ?` and `1 :: 3 :: []` on `1 :: 2 :: ?` both evaluate to `"b"` (`DoesNotMatch`).
   - Cause: `PatternMatch` calls `Unboxing.unbox(ListLitn(n), d)` first; `unbox(ListLitn(n), Cons(x, xs, _))` recurses to the `?` tail via `let*` and returns `IndetMatch` before any prefix element is compared against the pattern.
   - Design rule questioned: same `[p1, ..., pn] ≡ p1 :: ... :: pn :: []` equivalence and definite-mismatch-wins semantics.

3. **Sum types with a hole (`BadEntry`) are treated as closed `Finite` sums in coverage, falsely marking reachable arms `Redundant` (`Coverage.re:162-174`).**
   - Programs:
     ```hazel
     type T = + ? in fun (x : T) -> case x | y => 1 end
     ```
     and
     ```hazel
     type T = + A + ? in fun (x : T) -> case x | A => 1 | _ => 2 end
     ```
   - On `dev`: `y` in the first program and `_` in the second are marked `Redundant`. Filling `?` with `B` makes both reachable, violating hole-filling soundness.
   - Cause: `Ctr.all_ctrs_of_typ` filters out `BadEntry(_)` and wraps the remaining variants in `Finite(...)`. `+ ?` becomes `Finite(empty)` (indistinguishable from `Void`, so every arm is marked `Redundant`), and `+ A + ?` becomes `Finite({A})` (so `A` sets `seen_all_ctrs = true` and marks `_` `Redundant`).
   - Design rule questioned: gradual/Peanut coverage — an incomplete sum type with a hole (`+ ?`, `+ A + ?`) is open and can be filled with further constructors, so no finite set of constructors can make a subsequent wildcard or variable arm necessarily redundant.

4. **Asymmetric list-element type refinement between `Cons` and `ListLit` patterns (`Statics.re:4490-4555`).**
   - Programs:
     ```hazel
     fun (x :: [1]) -> x && true
     let f = fun (x :: [1]) -> x in f([true, 1])
     ```
   - On `dev`: `x` gets type `?` (no type error on `x && true`; `f` synthesizes `[?] -> ?` and `f([true, 1])` evaluates to `true`), whereas `fun ([x, 1]) -> x && true` refines `x` to `Int` and reports `Expecting type Bool but got inconsistent type Int`.
   - Cause: `Cons(hd, tl)` refines the element type from `hd` into `tl`, never from `tl` into `hd`, and sets `~rule_ty=List(hd.ty)` ignoring `tl.ty`.
   - Verdict: design question / asymmetry worth recording (a 2-pass refinement for `Cons` would match `ListLit`, with a small cost if nested deeply without care).

5. **Latent `failwith` trap for unreduced `ProdProjection`/`ProdExtension` in `Coverage.re` (`Coverage.re:204-216` vs `:380, :489, :536`).**
   - Read in code, probed with 8 recursive/parametric projection & extension programs on `dev` (none crashed because `Kinding` erases variable-headed projections/extensions and `Typ.unfold_recursive` maps cycles to `Unknown`). However, `Ctr.all_ctrs_of_typ` classifies `ProdProjection(_)` and `ProdExtension(_)` as `Infinite`, while `UnseenPatternList.value_of_ctr`, `cons_from_type`, and `cons_type_default` call `failwith("... called with a non-normalized type")` on them. Any future type-level relaxation allowing a blocked `ProdProjection`/`ProdExtension` to survive `Typ.normalize` and `Typ.unfold_recursive` will crash `Coverage.check`.

6. **Latent ordering invariant in `CheckMatrix.check_matrix` (`Coverage.re:1118-1126`).**
   - Read in code: when `col_tys_of(ctr)` is `[]`, `check_matrix` unconditionally overwrites `unseen_pattern` with `extend_empty_unseen_pat(...)` without checking `is_exhaustive`. Today this avoids corrupting a witness only because `Ctr.mk` keys constructors as `string_of_int(num_args) ++ "~" ++ ctr`, so all 0-arg constructors sort before all `>= 1`-arg constructors.

### Major Testing Holes Identified (Before Planting)

1. **No property test checks pattern bindings ("a match binds what it should").**
   - `Test_PatternMatch.re` has 4 unit tests (all labeled tuples). `Test_Evaluator_Match.re` has 12 unit tests. `Test_CoverageLaws.re` uses only `_` wildcards in whole-program arms (zero `Var` bindings).
2. **No property test evaluates inexhaustive matches or missing-case witnesses.**
   - `an_accepted_match_takes_an_arm` skips all 29/60 (48.3%) inexhaustive cases without running the evaluator. Neither witnesses nor redundant arms on inexhaustive matches are checked against Hazel's evaluator.
3. **Whole-program coverage laws (`Test_CoverageLaws.re`) never draw:**
   - Variables (`Var`), holes (`?`), foreign constructors, `SInt`/`Nat`/`Float`/`String`, `Void`, general finite sums, `ListLit` (`[a, b]`), `Parens`/`Projector`/`Asc`, labeled or reordered tuple patterns, empty `case` (0 arms), or `let`/`fun` refutable patterns.
4. **No property test checks `PatternMatch` on indeterminate scrutinees or `[p1, ..., pn] ≡ p1 :: ... :: pn :: []`.**
   - That is why both real `PatternMatch` faults (#1 and #2 above) went unnoticed.
5. **No property test checks `Fun` or `Let` coverage checking or `PatternMatch` in `Fun`/`Let` calls.**
   - Only 2 unit tests (`rank_let_inexhaustive`, `rank_fun_inexhaustive` in `Test_Coverage.re`) check `let`/`fun` exhaustiveness, and neither tests a refutable tuple pattern (`Constraint.is_irrefutable`).
6. **`Test_CoverageLaws.re` exceptions (`has_void(ty)`)**:
   - Verdict: **too wide** on `example_can_miss_all_arms` (29/3000) and `redundant_arms_are_surely_covered` (361/3000 = 12.0%). `has_void` excuses any type containing `Void` anywhere (including inhabited types like `List(Void)` or `+ A + B(Void)`). Even for uninhabited products like `(Bool, Void)`, the exception hides the known column-by-column Maranget gap where `(Bool, Void)` with arm `(true, _)` reports missing `(false, _)` and fails to mark `(true, _)` redundant.

---

## 1. The Approach

### What the Area Promises
- **Coverage (`Coverage.re` + `Statics.re`):** Given the patterns of a `case`, `fun`, or `let` and the normalized scrutinee/parameter type, a match is marked inexhaustive iff some value of that type can miss every arm (with a witness pattern of the right shape and labels that misses every arm), and an arm is marked `Redundant` iff every value matching that arm is already surely matched by earlier hole-free arms; spelling a type differently (aliases, parameters, recursive entries, extensions) does not change the verdict.
- **Pattern matching (`PatternMatch.re` + `Unboxing.re` + `Transition.re`):** Matching a value against a pattern returns `Matches(env)` binding each pattern variable to its corresponding sub-value (with casts applied), `DoesNotMatch` when no hole-filling can make it match, and `IndetMatch` when matching depends on holes or unknown labels/types; matching is consistent with coverage and with `ListLit`/`Cons`, `Parens`/`Projector`, and labeled-tuple rules.
- **Pattern statics (`Statics.re:upat_to_info_map`, `StaticsBase.re`, `ConstructorStaticsHelpers.re`, `LabeledTupleStaticsHelpers.re`, `Pat.re`):** Assigns types and bindings (`ctx`, `co_ctx`) to pattern variables, inserts runtime casts where needed (`ascribe_pat`, `cast_param`), checks constructor arities/labels/duplicate variables, and computes a `Coverage.Constraint.t` that accurately reflects when a pattern or sub-pattern is ill-fitting or may miss (wrapping it in `Hole`).

### Properties That Would Justify Trust vs. What Exists

| Property Needed | Status Today | Independent Judge? |
|---|---|---|
| Exhaustive match always takes an arm on evaluated values | `Test_CoverageLaws.an_accepted_match_takes_an_arm` (31/60 slow, 3 quick; clean `Bool`/`Int`/`Chain`/`List`/`Tuple` only, no `Var`, no `Float`/`String`/`SInt`/`Nat`, no labeled pat, no `ListLit`, no holes) | Yes (Hazel evaluator) |
| Missing-case witness fails to match all arms when evaluated | **Missing** (only checked against local OCaml `Test_CoverageLaws.matches`, never evaluated in Hazel) | Local model only |
| Redundant arm is never taken when evaluated (including on inexhaustive matches & with holes) | Partial: only exhaustive clean cases in `Test_CoverageLaws`; labeled-tuple subset in `Test_LabelSoundness.coverage` | Yes (Hazel evaluator) |
| Non-redundant arm has an evaluated value that reaches it | Partial: only exhaustive clean cases in `Test_CoverageLaws` | Yes (Hazel evaluator) |
| A match binds every variable to the exact sub-value it should (in `case`, `let`, `fun`) | **Missing** (only 4 unit tests in `Test_PatternMatch` and 12 in `Test_Evaluator_Match`) | None |
| `[p1, ..., pn]` and `p1 :: ... :: pn :: []` agree in `PatternMatch` (including with holes) | **Missing** (would have caught faults #1 and #2) | Self-consistency / model |
| `PatternMatch` monotonicity under hole filling (if `Matches` or `DoesNotMatch` with holes, every fill gives the same) | **Missing** (except `Test_LabelSoundness.filling` for label holes only) | Evaluator |
| Coverage agrees across `case`, `let`, and `fun` (including refutable tuples and `is_irrefutable`) | **Missing** (only 2 unit tests) | None |
| Pattern statics: ill-typed / duplicate-var / missing-arg / unknown-label patterns produce `Hole` constraints and never make later arms redundant | **Missing** (unit tests only in `Test_Coverage.re`) | None |
| Coverage invariance under type spelling | `Test_CoverageLaws.coverage_depends_on_what_the_type_is` (300 slow, 9 quick; clean arms only) | Differential (plain vs written) + local model |
| Direct `Coverage.check` laws (exhaustiveness, witness, labels, redundancy, repeated arms, fresh literals) | 7 laws in `Test_CoverageLaws.re` (3000/500 slow, 60/50 quick) | Local OCaml matcher (`Test_CoverageLaws.matches`) — independent of `Coverage.re`, though shares `Constraint.t` |

---

## 2. The Inputs (Measured at `QCHECK_SEED=42`)

Measured by running the full `Pattern Coverage Laws` suite at `QCHECK_SEED=42` with `QuickAndSlow.aim` counters on every branch (tried and observed; instrumentation patch reverted cleanly afterwards).

| Law (`Test_CoverageLaws.re`) | Quick / Full | Really Compared | Passed Early / Vacuous | Excused | Share Really Compared |
|---|---:|---:|---:|---:|---:|
| `coverage_depends_on_what_the_type_is` | 9 / 300 | 300 | 0 | 0 | 100.0% |
| `an_accepted_match_takes_an_arm` | 3 / 60 | 31 accepted (22 w/ red.) | 29 inexhaustive (not evaluated) | 0 | 51.7% |
| `literal_arms_leave_a_fresh_literal` | 50 / 500 | 500 | 0 | 0 | 100.0% |
| `every_value_has_a_possible_arm` | 60 / 3000 | 2408 exhaustive | 592 inexhaustive | 0 | 80.3% |
| `example_can_miss_all_arms` | 60 / 3000 | 563 | 2408 exhaustive | 29 `has_void` | 18.8% |
| `example_has_the_right_shape_and_labels` | 60 / 3000 | 592 | 2408 exhaustive | 0 | 19.7% |
| `redundant_arms_are_surely_covered` | 60 / 3000 | 1338 (has red. arm) | 1301 (no red. arm) | 361 `has_void` | 44.6% |
| `surely_covered_arms_are_redundant` | 60 / 3000 | 1338 (has cov. arm) | 1301 (no cov. arm) | 32 `ty==void` + 329 void-part | 44.6% |
| `repeated_hole_free_arms_are_redundant` | 60 / 3000 | 741 (has dup. arm) | 2259 (no dup. arm) | 0 | 24.7% |

### What Existing Generators Never or Hardly Draw
1. **In `Test_CoverageLaws.re` whole-program generators (`gen_programs`, `source`):**
   - Never drawn: `Var` patterns (bindings), `Hole` (`?`), `ListLit` (`[a, b]`), `SInt`, `Nat`, `Float` (incl. `-0.0`), `String`, `Void`, general `Sum` types (only 2-variant `Chain`), `Unknown` (`?`) scrutinee, `Sum` with `BadEntry`, `Parens`, `Projector`, `Asc`, labeled tuple patterns (`(b=p, a=q)`, `(_=p)`, `(?=p)`), 0-arm `case`, 1-element tuples `(a=p)`, `let` and `fun` patterns, and ill-typed/foreign arms.
   - In quick mode (`arb_programs(true)`): `an_accepted_match_takes_an_arm` NEVER draws `List` or `Tuple` types at all (`small = true` draws only `Bool`, `Int`, `Chain`).
2. **In `Test_CoverageLaws.re` direct generator (`gen_type`, `gen_arm`):**
   - Never drawn: `Unknown` scrutinee type, `Prod([])` (unit), 1-element `Prod([(Named("a"), _)])`, `Sum` with `BadEntry`, non-sum recursive types (e.g. `type R = (Bool, [R])` or `type R = [R]`), empty arm list `[]` (`int_range(1, 6)`), `Arrow`/`Poly`/`Label` types, or `Hole(Some(p))` with non-`true_` payload.
   - 80.3% of generated matches are exhaustive, leaving only 18.8% of `example_can_miss_all_arms` cases actually testing a witness.
3. **In `Test_PatternMatch.re` / `Test_Evaluator_Match.re` / `Test_Unboxing.re`:**
   - Zero property-based generators. `Test_PatternMatch.re` covers only labeled tuples; `Test_Unboxing.re` has zero `SumNoArg`/`SumWithArg`/`Label`/`Float`/`SInt`/`Nat`/`Bool`/`String` tests.

---

## 3. Function-by-Function Inventory

### A. `PatternMatch` (`src/language/dynamics/transition/PatternMatch.re`) and `Unboxing` (`src/language/dynamics/transition/Unboxing.re`)

| Function (`file:line`) | Promise | Callers | What Would Notice If Wrong |
|---|---|---|---|
| `combine_result` (`PatternMatch.re:9`) | Kleene 3-valued conjunction: `DoesNotMatch` dominates `IndetMatch`; two `Matches` concatenate bindings. | `match_pattern` (`ListLit`, `Tuple`; missing from `Cons` — **Fault #1**). | **HOLE**: no test checks `IndetMatch` + `DoesNotMatch` order. |
| `match_pattern` (`PatternMatch.re:23`) | Matches all 16 `Pat.term` constructors against unboxed values, collecting variable bindings and applying pattern casts (`Asc`). | `matches_inner`. | `Tuple` labels tested by `Test_PatternMatch` & `Test_LabelSoundness`; `Cons`/`ListLit`/`Atom`/`Var`/`Ap`/`Parens`/`Projector`/`Asc` have **no systematic property tests**. |
| `record_sample` (`PatternMatch.re:134`) | Appends a probe `Sample.t` closure iff pattern id is in `targets` and `result` is `Matches(env)`. Note: sub-pattern matches still append closures even if an enclosing pattern returns `DoesNotMatch` (callers discard `samples` on non-match). | `matches_inner`. | Probe tests (`Test_Autoprobe`, `Test_MultiProbe`), not tested in `Test_PatternMatch`. |
| `matches_inner` (`PatternMatch.re:155`) | Runs `Ascriptions.transition_multiple(d)` before matching, recurses, records sample. | `matches`. | `Test_PatternMatch` ("Labeled Tuple with casts"), `Test_Evaluator_Match`. |
| `matches` (`PatternMatch.re:171`) | Entry point returning `{ matches, samples }`. | `Transition.re`: `Let` (`:678`), `Ap`/`FunEnv` (`:1071`), `Ap`/`FunNoEnv` (`:1094`), `Match` (`:1493`); `Test_LabelSoundness`. | Callers in `Transition.re` tested indirectly by evaluator suites; no binding property law. |
| `Unboxing.unbox` (`Unboxing.re:80`) | Unboxes final forms for `Atom`, `Label`, `ListLitn`, `Cons`, `TupleEntriesN`, `SumNoArg`, `SumWithArg` (and non-pattern requests `Tuple`, `ListLit`, `Fun`, `TypFun`, `TupleElementPivot`, `LabeledTupleProjection`, `TupleEntries`). | `PatternMatch.re`, `Transition.re`. | `Test_Unboxing` covers `ListLit`/`ListLitn`/`Cons`/`Tuple`/`Pivot`/`Projection` only; `SumNoArg`/`SumWithArg`/`Atom`/`Label`/`TupleEntriesN` untested directly. `ListLitn` on `Cons` causes **Fault #2**. |
| `Transition.Match` / `Let` / `Ap` (`Transition.re:673, 1070, 1485`) | `Match` steps to first matching arm, skipping `DoesNotMatch` and stopping on `IndetMatch`; `Let`/`Ap` step on `Matches` and return `Indet` otherwise. | Evaluator & Stepper. | `Test_CoverageLaws.evaluator_law` (exhaustive `case` only), `Test_Evaluator_Match`, `Test_Evaluator_Properties`. |

### B. `Coverage` (`src/language/statics/Coverage.re`)

| Function (`file:line`) | Promise | Callers | What Would Notice If Wrong |
|---|---|---|---|
| `Constraint.is_irrefutable` (`Coverage.re:26`) | True iff constraint matches every value of its type (`Truth` or `Tuple` of irrefutable), allowing `Fun`/`Let` to skip `Coverage.check`. | `Statics.re:2776` (`Fun`), `:3227` (`Let`). | **HOLE**: no test checks a refutable tuple pattern in `let` or `fun`. |
| `Constraint.may_miss` (`Coverage.re:37`) | True iff constraint contains `Hole` anywhere (row counts for exhaustiveness but makes no later row redundant). | `CheckMatrix.check` (`:1185`). | `Test_Coverage` (`Graded(?)`, `peanut_3a`), `Test_CoverageLaws` direct laws. |
| `Ctr.mk` / `compare` / `num_args_of` (`Coverage.re:54-83`) | Encodes `(ctr, num_args)` as `num_args ~ ctr` for map/set keys. Sorting 0-arg before `>= 1`-arg is a hidden invariant relied on by `CheckMatrix` (`:1118`). | Throughout `Coverage.re`. | `Test_Coverage`, `Test_CoverageLaws` (testing whether `COV3` is caught in next step). |
| `Ctr.of_int`, `of_sint`, `of_float_bits`, `of_float`, `of_string` & `*_of_ctr` (`Coverage.re:88-117`) | Disjoint canonical encodings of primitive literals (`FloatUtil.bits` for floats) and exact partial inverses (`invert`, `after`). | `Submatrices`, `UnseenPatternList`, `Test_Coverage` (`float_ctr_decoding_tests`). | `Test_Coverage` (`floats_signed_zeros*`, `float_ctr_decoding_tests`, `literal_named_ctr_with_arg_tests`), `Test_CoverageLaws` (`literal_arms_leave_a_fresh_literal`). |
| `Ctr.arity_of` (`Coverage.re:146`) | Returns argument types for `ctr` under `all_ctrs`, falling back to `num_args` copies of `Unknown(Internal)`. | `CheckMatrix.check_matrix` (`:1100`). | `Test_Coverage`, `Test_CoverageLaws`. |
| `Ctr.all_ctrs_of_typ` (`Coverage.re:159`) | Classifies a normalized unfolded type as `Unknown`, `Infinite`, or `Finite(map)`. **Fault #3**: strips `BadEntry` in `Sum` and still returns `Finite`. | `CheckMatrix.check_matrix` (`:1086`). | `Test_Coverage`, `Test_CoverageLaws` (neither tests `Sum` with `BadEntry`). |
| `Ctr.seen_all_ctrs` (`Coverage.re:221`) | True iff `all_ctrs` is `Finite(map)` and every key is in `seen_ctrs`. | `Submatrices.seen` (`:731, 748`). | `Test_Coverage`, `Test_CoverageLaws`. |
| `Matrix.of_constraints` / `contains_row` (`Coverage.re:245-256`) | Builds 1-column matrix with row indices; checks row membership. | `CheckMatrix`. | Any coverage test. |
| `UnseenPatternList.value_of_ctr` / `ctr_belongs` / `cons_ctr` (`Coverage.re:306-409`) | Renders a constructor + argument witnesses as a `Pat.t` with known tuple labels, or `None` for foreign constructors. Fails on `ProdProjection`/`ProdExtension` despite `all_ctrs_of_typ` accepting them. | `Submatrices.of_matrix`, `UnseenPatternList`, `CheckMatrix`. | `Test_Coverage` (`labels_in_example_tests`, `foreign_ctr_tests`), `Test_CoverageLaws`. |
| `UnseenPatternList.first_unused` / `find_first_unseen_ctr` / `cons_from_type` / `cons_type_default` / `to_pat` (`Coverage.re:418-626`) | Picks an unseen constructor or fresh literal (`0`, `1`, `""`, `"*"`, `0.0`, ...), or default constructor, and converts 1-column list to `Grammar.Pat`. | `CheckMatrix`. | `Test_Coverage`, `Test_CoverageLaws` (`literal_arms_leave_a_fresh_literal`, `example_can_miss_all_arms`). |
| `Submatrices.seen` (`Coverage.re:677`) | Single-column pass tracking `seen` (for exhaustiveness) and `surely_seen` (excluding `may_miss` rows, for redundancy). | `Submatrices.of_matrix`. | `Test_Coverage`, `Test_CoverageLaws`. |
| `Submatrices.of_matrix` (`Coverage.re:817`) | Specializes matrix by first column into `ctrs` (native) and `foreign_ctrs`, duplicating `Truth`/`Hole` rows into all seen constructors plus `default_ctr` (when `!seen_all_ctrs`). | `CheckMatrix.check_matrix`. | `Test_Coverage`, `Test_CoverageLaws`. |
| `CheckMatrix.extend_empty_unseen_pat` / `extend_unseen_pat` / `check_matrix` / `check` (`Coverage.re:1005-1199`) | Unfolds recursive head, handles empty `Finite` (`Void`), folds over `ctrs` and `foreign_ctrs`, combines exhaustiveness, witness, and redundancy. | `Statics.re` (`Fun`, `Let`, `Match`), `InductionStep.re` (proofs, out of scope). | `Test_Coverage`, `Test_CoverageLaws`. |

### C. Statics of Patterns (`Statics.re`, `StaticsBase.re`, `ConstructorStaticsHelpers.re`, `LabeledTupleStaticsHelpers.re`, `Pat.re`)

| Function (`file:line`) | Promise | Callers | What Would Notice If Wrong |
|---|---|---|---|
| `Statics.upat_to_info_map` (`Statics.re:3962-5020`) | Type-checks and elaborates all 16 `Pat.term` forms, computes `Info.pat` (`ty`, `syn_ty`, `marks`, `warnings`, `ctx`, `constraint_`, `elab_term`), handles singleton labeled tuple lifting (`lift_into_singleton`, `refused_pattern`). | `Statics.re`: `Fun`, `Let`, `Match`, `FixF`, `Forall`, `Theorem`, `mpat_to_info_map`, `binder_info`. | Partial unit tests in `Test_Statics_*` and `Test_Coverage`; **no property test for pattern constraints on ill-fitting/hole/duplicate/labeled patterns, nor for `Var` bindings & casts**. |
| `upat_to_info_map` -> `add` (`Statics.re:4007`) | Computes `ExpectationMismatch`, `settled_typ`, unused-var warning, and wraps `constraint_` in `Hole(Some(_))` when `ill_fitting`. | Every branch of `upat_to_info_map`. | **Hole candidate (`PAT1`)**: `Test_CoverageLaws` whole-program laws only draw well-typed arms. |
| `upat_to_info_map` -> `constraint_of_elab` (`Statics.re:4153`) | Re-computes list element/tail constraint at unrefined `known` type when sibling refinement added labels. | `ListLit`, `Cons` in `upat_to_info_map`. | Unit tests in `Test_Statics_Lists` / `Test_LabelSoundness`? Likely weak coverage. |
| `upat_to_info_map` -> `ListLit` / `Cons` (`Statics.re:4387-4556`) | Two-pass sibling refinement for `ListLit`; head-to-tail refinement for `Cons` (**Fault #4**: tail does not refine head). | `upat_to_info_map`. | `Test_Statics_Lists` (5 unit tests). |
| `upat_to_info_map` -> `Var` (`Statics.re:4570-4595`) | Binds `name` at `ctx_typ`, inserts `ascribe_pat` when `cast_variables && !is_unknown`, marks `DuplicateVar`. | `upat_to_info_map`. | `Test_Statics_Sums` (dup vars), `Test_TypeSafety`; **Hole candidate (`PAT2`)**. |
| `upat_to_info_map` -> `Tuple` (`Statics.re:4597-4758`) | Strips repeated labels, aligns via `match_entries`, infers labels, wraps entry constraint in `Hole` when `TupleEntry.line_up` is not `Agree`. | `upat_to_info_map`. | `Test_Coverage` (`unknown_label_*`), `Test_LabelSoundness`. |
| `upat_to_info_map` -> `Constructor` / `Ap` (`Statics.re:4794-4888`) | Resolves constructor via `ConstructorStaticsHelpers.pat_typ`, marks `ExpectedConstructor` for non-ctr head, propagates head `Hole` into `Ap` constraint, sets `cast_variables` when `ana` doesn't supply payload type. | `upat_to_info_map`. | `Test_Statics_Sums` (`ctr_pat_missing_arg`), `Test_Coverage`; **Hole candidate (`PAT4`)**. |
| `upat_to_info_map` -> `Asc` (`Statics.re:4889-4932`) | Checks inner pattern against `ann_ty` (`under_ascription=true`, `cast_variables=false`), marks misfit via `MisfitAscription.mark`, embeds `ann_ty` in `Asc(p_elab, _)`. | `upat_to_info_map`. | `Test_Statics_Binders`, `Test_Evaluator_Match`. |
| `Statics.Fun` / `Let` / `Match` coverage sites (`Statics.re:2774, 3225, 3523`) | Runs `Coverage.check` (skipping via `is_irrefutable` in `Fun`/`Let`), attaches `InexhaustiveMatch` and `Redundant` marks (`add_pattern_redundancy`). Note: `FixF` (`:3422`) does not run coverage checking. | `uexp_to_info_map`. | `Test_Coverage`, `Test_CoverageLaws` (`Match` only; `Fun`/`Let` have only 2 unit tests). |
| `StaticsBase.prepend_pat_mark` (`StaticsBase.re:1126`) | Prepends a mark (e.g. `Redundant`, `ExpectedConstructor`) and wraps `constraint_` in `Hole(Some(_))`. | `Statics.re:3542, 4267, 4850`. | `Test_CoverageLaws.is_redundant`, `Test_Coverage`. |
| `StaticsBase.casts_to` / `cast_param` / `ascribe_pat` (`StaticsBase.re:1316-1348`) | Wraps a function's parameter pattern in `Asc(p, ty)` unless every bound variable is already cast to `ty`. | `Statics.re:2789` (`Fun`), `:4586` (`Var`). | `Test_TypeSafety`, `Test_Statics_ElabTypes`; **Hole candidate (`PAT6`)**. |
| `ConstructorStaticsHelpers.pat_typ` (`ConstructorStaticsHelpers.re:272`) | Resolves constructor with `~allow_poly=false` and marks `CtrPatMissingArg` when `!is_ap_head` and head is `Arrow`. | `Statics.re:4796`. | `Test_Statics_Sums` (`ctr_pat_missing_arg`, 6 unit tests). |
| `LabeledTupleStaticsHelpers.labeled_pattern`, `is_constructed_pat`, `match_entries`, `apply_inferred_label_pat` (`LabeledTupleStaticsHelpers.re`) | Supports singleton lifting and label alignment/inference for tuple patterns. | `Statics.re:4610, 4944`. | `Test_LabelSoundness`, `Test_Statics_Tuples`, `Test_Statics_Sums`. |
| `Pat.strip_wrappers`, `ctr_name`, `unannotated`, `bindings`, `bound_vars`, `get_duplicate_bindings`, `info_ids` (`Pat.re`) | Structural queries on `Pat.t` looking through `Parens`/`Projector`. | `Statics.re`, `PatternMatch.re`, `StaticsBase.re`. | Unit tests across `Test_Statics_*`. |

---

## 4. The Exceptions in Existing Tests

1. **`Test_CoverageLaws.re:457` (`example_can_miss_all_arms`) — `has_void(ty) || ...`**
   - **Text:** `has_void(ty) || has_shape_of(ty, example) && List.exists(instances(Some(ty), of_example(example)), ~f=v => !covered(~holes=true, arms, v))`
   - **Cases excused (seed 42, full run):** 29 of 3000 (4.9% of the 592 inexhaustive cases).
   - **What else it excuses:** Any bug in witness generation, label placement, or freshness on *any* type containing `Void` anywhere — including inhabited types like `List(Void)` (which has value `[]`) or `+ A + B(Void)` (which has value `A`), and even `has_shape_of(ty, example)` is bypassed when `has_void(ty)` is true!
   - **User judgement:** For uninhabited products like `(Bool, Void)`, reporting a missing case `(false, _)` is tolerable (standard Maranget column-by-column behavior) or a known weakness, though `has_shape_of` should still hold. For inhabited types containing `Void` (e.g. `List(Void)`), skipping the witness check is unjustified.
   - **Verdict:** **Too wide.** Narrow to `!is_inhabited(ty)` (only types with no values at all — `Void`, `Chain(Void)`, or `Tuple` with an uninhabited field — not `List(Void)` or a `Sum` with an inhabited variant), and never bypass `has_shape_of(ty, example)`.

2. **`Test_CoverageLaws.re:477` (`redundant_arms_are_surely_covered`) — `has_void(ty) || ...`**
   - **Text:** `has_void(ty) || List.for_all(check((ty, arms)).redundant_rows, ~f=idx => ...)`
   - **Cases excused (seed 42, full run):** 361 of 3000 (12.0% of the full run!).
   - **What else it excuses:** Any false `Redundant` mark on any type containing `Void`, including `List(Void)` (`case xs | [] => 1 | _ => 2 end` — wait: `[]` covers `List(Void)`? No, `List(Void)` only has `[]`, so `_` IS unreachable, whereas on `Sum([("A", None), ("B", Some(Void))])`, `A` is reachable and must not be marked redundant!). Even on `(Bool, Void)`, `instances` is empty so `List.for_all([], ...)` is ALREADY `true` without needing `has_void(ty)` at all!!
   - **Wait — check that!** In `redundant_arms_are_surely_covered`, `surely_covered(arms, idx, instances(Some(ty), arm))` calls `List.for_all(vs, ...)`. When `ty` is uninhabited, `instances(Some(ty), arm)` is `[]`, so `List.for_all([], ...)` is vacuously `true` (unless `arm` is a foreign constructor whose `instances` returns `[arm]`, where `has_void(ty)` really was hiding the foreign-arm case!).
   - **Verdict:** **Too wide.** Replace `has_void(ty)` with `!is_inhabited(ty)` (or handle foreign arms on `Void` explicitly).

3. **`Test_CoverageLaws.re:491` (`surely_covered_arms_are_redundant`) — `ty != void && (List.is_empty(vs) || ...)`**
   - **Text:** `List.mem(redundant_rows, idx, ~equal=Int.equal) || ty != void && { let vs = instances(Some(ty), arm); List.is_empty(vs) || !surely_covered(arms, idx, vs); }`
   - **Cases excused (seed 42, full run):** 32 `ty == void` + 329 `has_void(ty)` (empty instances) = 361 of 3000 (12.0%).
   - **What else it excuses:** On `(Bool, Void)` with `| (true, _) => 1 | (true, _) => 2`, `instances` is `[]`, so `List.is_empty(vs)` excuses even a literal repeated arm if `Coverage` failed to mark arm 1 redundant (covered separately by `repeated_hole_free_arms_are_redundant`, though not for non-identical covered arms like `(true, _)` after `(_, _)`).
   - **Verdict:** **Justified** for uninhabited types (Maranget does not check inhabitation across columns), **except** `List(Void)` has `vs = [nil]` (non-empty) and `Sum([("A", None), ("B", Some(Void))])` has `vs = [A]` (non-empty), which are already handled cleanly by `List.is_empty(vs)`.

4. **`Test_CoverageLaws.re:920` (`an_accepted_match_takes_an_arm`) — `| Some(_) => true`**
   - **Text:** `switch (v.missing) { | Some(_) => true | None => ... }`
   - **Cases skipped (seed 42, full run):** 29 of 60 (48.3% of the slow run!).
   - **What else it skips:** Never evaluates inexhaustive matches at all — neither checking that the missing-case witness actually misses all arms when evaluated, nor checking that arms marked `Redundant` in an inexhaustive match are never taken!
   - **Verdict:** **Not justified.** On `Some(example)`, evaluate both the witness (must get stuck / match no arm) and the sample values (any arm marked `Redundant` must never be taken; any value that takes an arm must take the first matching arm).

5. **`Test_Statics_Binders.re:121, 133` (`idle_recursion_is_a_let`, `unrolls`) — `QCheck.assume(binds_its_names(recursive))`**
   - Read in code (not measured yet): skips non-recursive `let` cases where tuple size disagrees with binder type. Justified by the law's precondition ("A recursive `let` ..."), though the generator could avoid drawing non-recursive sizes.

6. **`Test_LabelSoundness.re` exceptions (lines 38-75)**
   - Read in code: 9 documented exceptions for gradual label soundness/precision/filling (mostly outside pure pattern matching, except the `let t : (a=Int, ?) = (a=1, c=2) in let (a=_, b=x : Int) = t in x` open-entry cast exception and `coverage` skipping `has_errors(map)`).

---

## 5. Planned Planted-Mistake Experiment (20 Mistakes)

Next step: build once with an environment-variable switch `HAZEL_MUTANT` selecting each of 20 realistic mistakes across the three sub-areas, run against the pattern/coverage test suites in parallel (1 seed first; survivors at 2 more seeds + full relevant suites):

- **PatternMatch & Unboxing (7):**
  - `PM1`: `combine_result` checks `IndetMatch` before `DoesNotMatch` (`PatternMatch.re:11`)
  - `PM2`: `Atom` float match uses `Float.equal` (`-0.0 == 0.0`) instead of `Atom.equal` (`PatternMatch.re:33`)
  - `PM3`: `Cons` drops tail bindings `m_xs` (`PatternMatch.re:42`)
  - `PM4`: `Ap` matches `c.term` directly instead of `Pat.ctr_name(c)` (`PatternMatch.re:48`)
  - `PM5`: `Tuple` returns `IndetMatch` on `(Misfit, Some(_))`, skipping `in_order_of_names` (`PatternMatch.re:76`)
  - `PM6`: `Asc(p, t1)` skips `Ascriptions.cast(d, t1)` (`PatternMatch.re:130`)
  - `PM7`: `Unboxing.unbox(SumWithArg(_), Constructor(_))` returns `IndetMatch` instead of `DoesNotMatch` (`Unboxing.re:158`)
- **Coverage (7):**
  - `COV1`: `Constraint.is_irrefutable` returns `true` for any `Tuple(_)` (`Coverage.re:28`)
  - `COV2`: `Constraint.may_miss` returns `false` for `Ap(_, _)` (`Coverage.re:41`)
  - `COV3`: `Ctr.mk` keys as `ctr ++ "~" ++ string_of_int(num_args)` (`Coverage.re:73`)
  - `COV4`: `Ctr.of_float` uses `string_of_float` instead of `FloatUtil.bits` (`Coverage.re:99`)
  - `COV5`: `CheckMatrix.check_matrix` skips `Typ.unfold_recursive` (`Coverage.re:1083`)
  - `COV6`: `Submatrices.seen` updates `surely_seen` even for `may_miss` rows (`Coverage.re:776`)
  - `COV7`: `CheckMatrix.check_matrix` omits `foreign_ctrs` redundancy fold (`Coverage.re:1158`)
- **Statics of Patterns (6):**
  - `PAT1`: `upat_to_info_map` `add` skips `Hole` wrapping when `ill_fitting` (`Statics.re:4076`)
  - `PAT2`: `Var` skips `ascribe_pat` when `cast_variables` (`Statics.re:4585`)
  - `PAT3`: `Tuple` entry skips `may_miss` hole wrapping (`Statics.re:4706`)
  - `PAT4`: `Ap` ignores `fn'.constraint_` being `Hole(_)` (`Statics.re:4870`)
  - `PAT5`: `Let` skips `Coverage.check` (`Statics.re:3227`)
  - `PAT6`: `StaticsBase.cast_param` skips `ascribe_pat` (`StaticsBase.re:1347`)
