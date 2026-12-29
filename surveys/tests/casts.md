# Casts, Ascriptions, and Type Normal Forms / Equality — Test Reading and Function Audit

Baseline: `origin/dev` at `862454e091`.
Scope: `Ascriptions`, `Transition`'s cast rules, `Unboxing` / `PatternMatch` / `ValueChecker` cast interactions, `MisfitAscription`, `StaticsBase` cast insertion (`embedded_typ`, `ascribe*`, `ascribe_constructor`, `ascribe_pat`, `casts_to`), `Typ`'s normal forms and equality (`weak_head_normalize`, `normalize`, `normal_form`, `unroll`, `unfold_recursive`, `non_contractive`, `equal`, `fast_equal`, `equal_up_to_aliases`, `meet`, `is_consistent`, `is_more_precise`, `match_synswitch`, `diff`), `TypHash`, `MatchedTyp`.
Left alone: `Reassociate`, `Settle`, unfinished-program printing (#2888), modules and signatures (#3705), long-program layout/worker, proofs and derivations.

---

## Page for the Maintainer

### Real faults found on `origin/dev` (tried — all 4 repaired in separate commits)

1. **`Ascriptions.cast_function` strips failed arrow casts off non-function values and blames the argument/call instead of the callee** (regression from `8a8f15c8e7`, which deleted `is_no_function` and kept only `is_nullary`).
   - Programs:
     - `let f : ? = 1 in (f : String -> Bool)(99)`
     - `type S(a) = + N + C(a) in let n : poly a -> S(a) = N in (n : Int -> S(Int))(1)`
     - `let f : ? = (? : String) in (f : Int -> Bool)(99)`
   - What `dev` does: evaluates the first to `1(99:String):Bool` (losing the failed `1 : String -> Bool` cast and shifting blame onto the argument/call) instead of `(1:String -> Bool)(99)`. Evaluates the second to `N(1):(N + C(Int))` instead of `(N:Int -> (N + C(Int)))(1)`, and `Ascriptions.is_nullary` treats unspecialized `Poly` constructors as value-taking functions in `Transition.Ap` and `Unboxing`. Evaluates the third to `?(99:Int):Bool` instead of `(?:String:Int -> Bool)(99)`.
   - Design rule questioned: *failures name the right place* — once a value (or a non-arrow-cast term) has failed a cast to an arrow type, calling it must keep that failed cast on the callee rather than firing `AscriptionAp`.
   - Repair: commit `2828b8df7c` (`Ascriptions.rei`, `Ascriptions.re`, `Transition.re`, `Unboxing.re`).
   - Regression laws: commit `24fce7d14f` (`Test_Ascriptions.non_function_arrow_cast_stays_on_callee`, `Test_Unboxing.unbox_constructor_agrees_with_arity` with `` `Poly_applied ``) — both fail at seed `42` with `2828b8df7c` reverted and pass with it.

2. **Repeated casts to a non-contractive recursive type (self-loop) pile up without bound** (`Ascriptions.transition` ran `let* t_unrolled = unroll(t)` before the `(Asc(e', t'), _)` deduplication / bounded-row arm).
   - Programs:
     - `type R = R in let f = fun (x : ?) -> (x : R) in f(f(f(f(1 : R))))`
     - `type R = R in (((1 : R) : ? : Int) : ? : R)`
   - What `dev` does: evaluates the first to `1:(rec R -> R):(rec R -> R):(rec R -> R):(rec R -> R):(rec R -> R)` (and `?:R` to five stacked casts; `n` calls produce `n+1` stacked casts). Evaluates the second to `1:(rec R -> R):Int:(rec R -> R)` instead of `1:(rec R -> R)`. Meanwhile `add_cast` on functions already deduplicates via `Typ.fast_equal(first, last)`.
   - Design rule questioned: *bounded cast rows* (`Test_Evaluator_ListTypes.short_rows`: a row on a value holds each type at most once, on a hole at most twice).
   - Repair: commit `7745154989` (`Ascriptions.re`).
   - Regression laws: commit `363d3f9cd5` (widened `Test_Evaluator_ListTypes.cast_often` to include `type R = R` + `Test_Ascriptions` cases) — `Evaluator.List` (`random casts in a row`) fails at seed `42` with `7745154989` reverted (`holds the casts: rec R -> R, rec R -> R, ...`) and passes with it.

3. **`MisfitAscription.in_application` blames unused (phantom) type arguments when another argument mismatches.**
   - Programs:
     - `type Ign(a, b) = b in let p : Ign((Int, Int), String) = (? : Ign((a=Int, Int), Int)) in p`
     - `type Ign(a, b) = b in let p : Ign(Int, String) = (? : Ign(Bool, Int)) in p`
   - What `dev` does: reports *two* static errors on the first (`Expecting type String but got inconsistent type Int` on `Int`, AND bogus `Unexpected label a; no labels were expected` on `a`, even though `Ign((a=Int, Int), String)` has zero errors). On the second, marks the whole `Ign(Bool, Int)` instead of `Int` because slot 1 (`Bool` vs `Int`) counts as a second misfit.
   - Design rule questioned: *failures name the right place* — static error localization must not blame a sub-type that does not affect consistency.
   - Repair: commit `d1889f722a` (`MisfitAscription.re`).
   - Regression law: commit `37553da567` (widened `Test_Statics_Marks.misfit_case` with `Ign` phantom args and asserted zero `InfoLabel` marks) — `Statics.Marks` (`a_misfit_ascription_marks_the_offending_leaf`) fails at seed `42` with `d1889f722a` reverted (`unexpected label mark in: ... Ign((x=Int, Int), ...)`) and passes with it.

4. **Pushing a cast into a stuck `If` / `Let` / `Match` / `Seq` leaves duplicate casts on branches.**
   - Programs:
     - `((if ? then 1 + 2 else 3) : String)`
     - `(let (a, b) = ? in 3) : String`
     - `(case ? | 1 => 3 end) : String`
   - What `dev` does: evaluates to `if ? then (1 + 2):String:String else 3:String:String`, `let (a, b) = ? in 3:String:String`, and `case ? | 1 => 3:String:String end`. Commit `538eccd186` introduced this regression when branch settling started adding `:String` inside branches while `Ascriptions.transition` pushed the outer `:String` with raw `Asc(..., t)` instead of `add_cast_exp`; `Test_Evaluator_Match.re:153` was updated at that time to assert `(true : String) : String`.
   - Design rule questioned: *a cast to a type already ascribed should not duplicate the cast*.
   - Repair: commit `97bec14c09` (`Ascriptions.re`, restoring `Test_Evaluator_Match.re:153` to its original expectation).
   - Regression law: commit `6cb2c087f8` (`Test_Ascriptions.stuck_branch_cast_does_not_duplicate`) — fails at seed `42` with `97bec14c09`'s `Ascriptions.re` change reverted and passes with it.

### Testing holes found and closed

Of **20 planted mistakes** (`M01`–`M20`), on `origin/dev`:
- **10** were caught at seed `42` by their relevant quick suites.
- **3** (`M10`, `M12`, `M14`) survived their own area suites and were caught only incidentally by unrelated unit tests in the full quick suite (`Evaluator.TypAp 49`, `Statics.Settling 47`, `Statics.Settling 54`).
- **7** (`M02`, `M03`, `M04`, `M05`, `M06`, `M07`, `M08`) survived **all 3 seeds (`42`, `101`, `202`) AND the entire quick suite**.
- **2** of those 7 (`M03`, `M08`) proved to be equivalent mutants upon closer analysis (detailed in Section 5; their non-equivalent siblings `M03b` and `M08b` are caught by our tests).
- **After closing the holes**: **18 / 18 non-equivalent planted mistakes** are caught directly at seed `42` by the area's own quick suites (all 5 non-equivalent total survivors `M02`, `M04`, `M05`, `M06`, `M07` plus all 3 indirect-only survivors `M10`, `M12`, `M14`).

Generator widenings (before -> after at seed `42`):
- `Test_Evaluator_Casts`: top-level `Fun` **0 / 1000 (0.0%) -> 190 / 1000 (19.0%)**; two-step `typfun ?, ?` clash (`Applied_unnamed_clash`) **0 / 1000 -> 169 / 1000 (16.9%)**.
- `Test_Statics_TypeEquality`: `two_with_holes` `Differ` rate **4 / 500 (0.8%) -> 17 / 500 (3.4%)**; `two_with_closed_holes` `Differ` rate **0 / 500 (0.0%) -> 16 / 250 (6.4%)**.
- `Test_TypHash`: `remembered_is_direct` unhashed pairs **0 / 500 (0.0%) -> 18 / 300 (6.0%)**, now drawing `arb_typ_full` (`Rec`, `TypParamAp`, `TypAbs`, `ProdProjection`, `ProdExtension`, `Sig`, `Projector`, `ProofOf`) and asserting unhashable forms return `None`.
- `Test_Evaluator_ListTypes`: `in_a_row` now draws asymmetric result-only casts (`? -> T`) and first-order contravariant arrow casts (`? -> ([?] -> ?)` / `? -> ([Int] -> ?)`); `cast_often` now draws non-contractive `type R = R`.

New laws added (every quick test <= 0.5 s; total quick-suite addition ~1.3 s across all 7 touched suites):
- `Test_Ascriptions`: physical identity on plain typed data (`same_object_when_already_typed`), label-hole cast preserving later conflicts (`label_hole_cast_keeps_later_conflict`), inconsistent operator casts (`operator_cast_preserves_failure`), failed arrow casts staying on non-function callees (`non_function_arrow_cast_stays_on_callee`), no duplicate casts on stuck branches (`stuck_branch_cast_does_not_duplicate`), plus unit cases for `DeferredAp` arg cast, `typfun ?, ?` capture-avoidance, and `type R = R`.
- `Test_Unboxing`: `unbox_constructor_agrees_with_arity` covering nullary, applied nullary, arrow, applied arrow, ascribed `poly`, and applied `poly` constructors.
- `Test_Statics_Marks`: `a_misfit_ascription_marks_the_offending_leaf` covering lists, arrows, tuples, sums, alpha-renamed `poly`/`rec` (including bound-variable scope checking on reported `ana`), applications (`Box` and phantom `Ign`), parens, and both expression and pattern ascriptions.

### Exception verdicts (summary)

- `Test_Evaluator_Properties.qcheck_evaluator_does_not_crash_test` (`["type application in dynamics", "Type meet of ap"]` + blanket `exception e` catch on statics/elab): **too wide / stale** — catching every statics exception hides real crashes in `Typ` / `MisfitAscription` / elaboration.
- `Test_Evaluator_Properties.qcheck_pattern_equivalence_test` (`testable_ignoring_ascriptions` + `is_quantified_by_let` skip): **`testable_ignoring_ascriptions` is too wide** — excuses 82/805 differing cast results, letting dropped/duplicated casts pass; `is_quantified_by_let` skip is **justified**.
- `Test_Evaluator_Casts` (`Some(Failed) when not fits_all => true`): **too wide** — excuses any cast failure (221/871) without checking that the failure stayed at a valid cast boundary.
- `Test_TypeSafety.has_known_fault`: **justified** while those 3 module bugs (#3705, out of scope) remain (`0/80` triggered on `dev`).
- `Test_LabelSoundness` filling exceptions: **justified** (narrow, documented, pinned by unit tests), though the 90% `SaysNothing` rate in general `filling` leaves few compared cases.
- `Test_Evaluator_ListTypes` (`Cons`/`ListConcat` skip in `keeps_type`) and `Test_Statics_TypeEquality.still_meets` (`!meets(case)` early pass): **justified**.

---

## 1. The Approach

### What the area promises (in one sentence)

Type normal forms and equality (`Typ`) decide equivalence, precision, and meets independently of spelling (aliases, projections, extensions, recursion, binders); static ascription checking (`Statics` + `MisfitAscription`) marks the exact offending sub-type or label when an annotation misfits and inserts casts where elaboration needs them; and dynamic casts (`Ascriptions` + `Transition` + `Unboxing` + `PatternMatch`) leave any value that already has the type unchanged, bound cast chains on stuck values, and leave a failed cast at the value that failed.

### Properties that would make a reader trust it without reading the code

1. **Identity / no-op cast**: Casting any value that already has type `T` to `T` (or any less-precise type that preserves list element types) returns the same value (and preserves object identity for plain data).
2. **Idempotence & composition of casts**: Casting a value through a chain of types gives the same result as applying each cast one by one, and repeated casts never pile up unboundedly (including for recursive types and self-loops).
3. **Blame preservation on failure**: When a cast fails on a value (including casting a non-function to an arrow, or a constructor to an incompatible sum/poly), the failed cast stays on that value rather than silently disappearing or migrating onto arguments/calls.
4. **Static misfit localization**: Whenever an ascription `e : ann` fails `Typ.is_consistent(ctx, ana, ann)`, `MisfitAscription.mark` places marks only on sub-types/labels that actually disagree with `ana`, keeps every free type variable of reported `ana` in scope, marks every unexpected label on the label itself, and never blames an unused argument.
5. **Agreement with an independent oracle for `Typ` normal forms & equality**: `Typ.normalize`, `weak_head_normalize`, `unfold_recursive`, `non_contractive`, `equal_up_to_aliases`, `meet`, and `is_more_precise` agree with an independent coinductive/tree-unrolling oracle, are invariant under normalization, symmetric (`meet`/`is_consistent`/`equal_up_to_aliases`), reflexive, idempotent, and monotone under replacing parts with `?`.
6. **Cache soundness**: `TypHash` + `Ascriptions.consistent_by_hash` / `refinement` / `overrides` / `leaves_as_is` always agree with their uncached definitions.
7. **Evaluation/stepper/pattern-match agreement**: Stepping a cast matches big-step evaluation, and `PatternMatch`/`Unboxing` agree with statics on cast values and constructors.

### Comparison against what exists (before vs after our changes)

| Property | Existing tests on `dev` | Independent judge? | Gaps found & status |
|---|---|---|---|
| Identity / no-op cast | `Test_Evaluator_Casts`, `Test_Evaluator_Properties.cast_to_alias_law`, `Test_Ascriptions` (3 unit tests) | Yes (`Test_Statics_TypeEquality` reference + `value_of`/`fits`) | Closed: `Test_Evaluator_Casts` now draws top-level `Fun` (19%) and `Applied_unnamed_clash` (16.9%); `Test_Ascriptions` now has a QCheck law for physical identity on plain typed data. |
| Cast composition & bounded rows | `Test_Evaluator_ListTypes` (`in_a_row`, `short_rows`, `growing`, `instantiated`, `casts_as_each_part`, `lifted_in_constructor`, `beside_lifted`) | Yes (one-by-one `let` chain; `cast_each_part` without shortcuts) | Closed: `in_a_row` now tests contravariant arrow overrides and asymmetric result casts; `cast_often` (`short_rows`) now draws non-contractive `type R = R`; `Test_Ascriptions` tests stuck-branch deduplication. |
| Blame preservation on cast failure | None as a property on `dev` | Partial (`LabelSoundness.cast_fails_as_checked` checks failure existence for labels) | Closed for arrow casts on non-functions, label-hole conflicts, and inconsistent operator casts in `Test_Ascriptions`. |
| Static misfit localization (`MisfitAscription`) | 15 unit tests in `Test_LabelMarks.re` (labels only) | None on `dev` | Closed: `Test_Statics_Marks.a_misfit_ascription_marks_the_offending_leaf` tests all structural forms, binder alpha-renaming & scope, phantom application args, and exp/pat ascriptions. |
| `Typ` normal forms & equality | `Test_Statics_TypeEquality` (11 laws), `Test_Statics_TypeLoops` (5 laws), `Test_TypForms`, `Test_Typ` | Yes (`Test_Statics_TypeEquality.reference` and `is_meet` BFS unroller) | Closed `Differ` starvation in `two_with_holes` and `two_with_closed_holes`. Remaining open: randomized PBT for `Typ.match_synswitch` and `Typ.diff` on non-equal types. |
| `TypHash` & memoization | `Test_TypHash` (`remembered_is_direct`, corpus census, unit tests) | Yes (`consistent_directly`) | Closed: `remembered_is_direct` now mixes `arb_typ_full` (6% unhashed pairs) and checks `has_unhashable_form => hash = None`. |
| Complete-program progress & preservation | `Test_TypeSafety` | Yes (`Test_Statics_ElabTypes.type_of`) | Unchanged (`Programs` incomplete-rate waste noted in Section 2). |

---

## 2. The Inputs (Measured on `origin/dev` and After Widening)

All measurements at `QCHECK_SEED=42`.

| Suite / Law | Drawn / Tried | Really compared | Discarded / Passed early | Before -> After widening |
|---|---|---|---|---|
| `Evaluator.Casts`: `a value cast from type to type` | 1134 drawn (134 `None` + 1000 `Some`) | 871 evaluated (650 `Value`, 221 `Failed`; 398 `fits_all`) | 134 (11.8%) `None`, 129 (11.4%) static errors, 0 `implicit_typfun`; 221 `Failed` had no blame check | Top-level `Fun`: **0/1000 -> 190/1000 (19.0%)**; `Applied_unnamed_clash`: **0/1000 -> 169/1000 (16.9%)**. |
| `Evaluator.List`: `a random list` (full 16 parts) | 2400+ tried (2531 total) | 1742 fully checked (72.6%) | 504 (21.0%) static errors, 154 (6.4%) `Cons`/`ListConcat` skipped precision check | `cast_often` now draws `type R = R` (~25% of draws); `in_a_row` now draws asymmetric & contravariant arrow arms (40% of draws). |
| `Evaluator.Properties`: `Pattern equivalence` (1000) | 1000 drawn | 805 compared (80.5%) | 193 (19.3%) `is_quantified_by_let`, 2 (0.2%) step limit | **82/805 (10.2%) differed in casts** and were excused by `ignore_ascriptions=true`. |
| `Evaluator.Properties`: `A branch cast to a type alias` (300) | 300 tried | 300 compared (100%) | 0 | 227 alias, 66 module alias. |
| `TypeSafety`: `Progress and preservation` (80) | 80 tried (1600 edits) | 35 programs (43.8%), 378 edits (23.6%) | 45/80 (56.3%) unknown/hole, 0 known_fault; 8/80 stepped to end | Unchanged. |
| `Statics.TypeEquality`: `a part that is not known` (`0/4`) | 400+ tried | 364 checked (91.0%) | 36 (9.0%) `!meets(case)` early pass, 0 `Not_found` | Unchanged. |
| `Statics.TypeEquality`: `agrees` (`0/4`) | 500 / 250 per law | All checked | `two_with_entries`: 33/500 `Differ` (6.6%) | `two_with_holes` `Differ`: **4/500 (0.8%) -> 17/500 (3.4%)**; `two_with_closed_holes` `Differ`: **0/500 (0.0%) -> 16/250 (6.4%)**. |
| `Statics.TypeLoops`: `exposed` (500) | 500 tried | 500 checked (100%) | 0 (76 loops = 15.2%, 424 contractive) | Unchanged. |
| `TypHash`: `remembered_is_direct` | 500 -> 300 tried | 100% checked | 0 | Unhashed pairs: **0/500 (0.0%) -> 18/300 (6.0%)** (`108/300` consistent). |
| `LabelSoundness` cast/filling (`0/2`) | 120–304 tried each | `filling` general: 12/120 (10.0%); `ascription`: 39/160 (24.4%); `filling` sums: 97/200 (48.5%); `cast_chain`: 144/211 (68.2%); `cast_of_unknown`: 214/304 (70.4%); `match_of_unknown`: 262/304 (86.2%) | 90% of `filling` general and 75.6% of `ascription` return `SaysNothing` | Unchanged. |

---

## 3. Function-by-Function Audit

### 3.1 `src/language/dynamics/transition/Ascriptions.re`

| Function | Promise | Callers | Tests / Laws | Findings |
|---|---|---|---|---|
| `with_variables` | Binds free `TyVar`s apart in `Ctx.empty` so unbound variables do not act like `?`. | `meet_for_good`, `says_all`, `unroll` | `Test_Ascriptions`, `Test_Evaluator_ListTypes.instantiated` | Clean (`M01` killed on baseline). |
| `meet_for_good` | `Typ.meet(~labels_known=true, with_variables(...))`. | `unrolled_consistent`, `says_nothing_new`, `refinement`, `as_one_cast`, `leaves_as_is`, `transition` | `Test_Ascriptions`, `Test_LabelSoundness` | Clean. |
| `says_all` | `Typ.is_more_precise(with_variables(...), ty1, ty2)`. | `says_nothing_new`, `overrides`, `refinement`, `leaves_as_is` | `Test_Ascriptions`, `Test_Evaluator_Casts`, `Test_Evaluator_ListTypes` | Clean. |
| `unchanged` | Physical equality of all elements of two equal-length lists; avoids allocating new `Tuple`. | `transition` (`Tuple`/`Prod`) | `Test_Ascriptions.same_object_when_already_typed` (added; kills `M04`) | Previously tested by only 1 hardcoded unit test. |
| `unroll` | `Typ.unfold_recursive(with_variables([ty]), ty)`; `None` for self-loops. | `Ascriptions.re`, `Test_Evaluator_ListTypes`, `Test_TypHash` | `Test_TypHash`, `Test_Evaluator_Casts`, `Test_Ascriptions` | `transition` previously exited before deduplicating stacked self-loop casts (**Real Fault #2**, repaired in `7745154989`). |
| `unrolled_consistent` | `unroll(ty_rec)` exists and meets `ty` for good. | `Test_TypHash` only | `Test_TypHash` | Exported in `.rei` only for `Test_TypHash.consistent_directly`. |
| `by_hashes` | Memoizes `(Typ.t, Typ.t) => 'a` by `TypHash.hash` pairs (clears at 4096). | `overrides`, `refinement`, `leaves_as_is` | `Test_TypHash`, `Test_Ascriptions.memo_tests` | Clean. |
| `is_nullary` / `takes_value_arg` | `is_nullary`: constructor whose own type is neither `Arrow` nor `Poly`. `takes_value_arg` (added in `2828b8df7c`): constructor whose own type is `Arrow`/`Unknown` or free. | `cast_function`, `has_failed`, `Transition.re:1069`, `Unboxing.re:160,170`, `Test_LabelSoundness:219` | `Test_Ascriptions`, `Test_Unboxing`, `Test_Stepper`, `Test_LabelSoundness` | **Real Fault #1**: `is_nullary` treated `Poly` constructors as value-taking functions in `cast_function`, `Transition.Ap`, and `Unboxing` (repaired in `2828b8df7c`). |
| `cast_function` | Returns `Some((inner, t1, t2))` for a callable/unevaluated term under an arrow cast; `None` for non-function values or non-arrow inner casts. | `is_cast_callable`, `is_function`, `Transition.re:1040`, `Test_TypeSafety.re:139` | `Test_Ascriptions.non_function_arrow_cast_stays_on_callee` (added), `Test_TypeSafety`, `Test_Stepper` | **Real Fault #1**: `is_no_function` was deleted in `8a8f15c8e7`; restored exhaustively over `DHExp.term` in `2828b8df7c`. |
| `binders_for_cast` | Combines `typfun` and `poly` binders with fresh capture-avoiding renaming. | `cast_constructor`, `transition` (`TypFun`/`Poly`) | `Test_Ascriptions` + `Test_Evaluator_Casts.Applied_unnamed_clash` (added; kills `M05`) | Capture-avoidance branch was previously untested (`M05` survived all 3 seeds + quick suite). |
| `cast_constructor` | Returns `Some((inner, tp, body))` for a `Poly` constructor under `Poly` casts. | `is_cast_callable`, `Transition.re:860`, `Test_TypeSafety.re:169` | `Test_Evaluator_Casts`, `Test_Stepper` (kills `M09`), `Test_LabelSoundness` | Clean. |
| `is_cast_callable` / `parts_of_value` / `is_function` | Value and callable classification for lifting and finished checks. | `Ascriptions.re` | `Test_LabelSoundness`, `Test_Ascriptions` | Fixed `Asc(N_poly, Int -> S(Int))` via `cast_function` (`2828b8df7c`). |
| `says_nothing_new` / `is_value_of_field` / `is_finished` / `is_lifted_at` / `may_lift` | Lifting and constructor-cast predicates. | `add_cast`, `transition`, `cast_to_labels` | `Test_Ascriptions`, `Test_Evaluator_ListTypes`, `Test_LabelSoundness` | Clean. |
| `has_label_hole` / `holds_list` | Predicates via `Typ.somewhere`. | `overrides`, `has_failed` | `Test_Ascriptions.label_hole_cast_keeps_later_conflict` (added; kills `M06`) | `!has_label_hole(ty)` in `has_failed` was previously untested (`M06` survived). |
| `overrides` | True if casting to `first` then `last` changes any list's carried element type vs their meet. | `as_one_cast`, `leaves_as_is` | `Test_Evaluator_ListTypes.in_a_row` (widened; kills `M02`), `Test_Evaluator_ListTypes.growing` | Contravariant arrow parameter override was previously untested (`M02` survived). |
| `refinement` / `consistent_by_hash` / `as_one_cast` / `leaves_as_is` | Memoized cast composition and list-element bypass predicates. | `add_cast`, `transition`, `cast_elements`, `Test_TypHash` | `Test_Evaluator_ListTypes`, `Test_TypHash`, `Test_Ascriptions` | Clean. |
| `add_cast` / `add_cast_exp` / `add_cast_pat` | Appends a cast on an unevaluated body/pattern, merging and bounding rows. | `transition` (`Fun`, `TypFun`, and now `If`, `Match`, `Let`, `Seq`), `cast_on` | `Test_Ascriptions`, `Test_Evaluator_ListTypes` | Now also used by `If`/`Match`/`Let`/`Seq` (**Real Fault #4**, repaired in `97bec14c09`). |
| `has_failed` / `back_to` / `cast_on` | Bounds stacked failed/stuck casts on values and holes. | `transition` | `Test_Ascriptions`, `Test_Evaluator_ListTypes.short_rows` | Now also reachable on self-loops (**Real Fault #2**, `7745154989`). |
| `has_type` / `transition` / `transition_multiple` / `cast` / `cast_elements` / `cast_to_labels` | Core cast step, fixpoint, list element casting, and stuck-call label casting. | `Transition.re`, `PatternMatch.re` | `Test_Ascriptions`, `Test_Evaluator_Casts`, `Test_Evaluator_ListTypes`, `Test_LabelSoundness` | `BinOp` equality consistency check was previously untested (`M07` survived; now killed by `operator_cast_preserves_failure`). Minor remaining notes: `BinOp`/`UnOp` pass `Ctx.empty` instead of `with_variables([t])`; `HintedTest` lacks `Test`'s `Prod([])` fast-path. |

### 3.2 `Transition.re` cast rules, `Unboxing.re`, `PatternMatch.re`, `ValueChecker.re`

| Function / Rule | Promise | Callers | Tests / Laws | Findings |
|---|---|---|---|---|
| `Transition`: `Asc`, `Ap` (`cast_function`), `TypAp` (`cast_constructor`), `Cons`/`ListConcat`, `let.show_labels` | Evaluates casts, applies arrow/poly casts on calls, re-casts list elements, shows labels on stuck calls. | `Evaluator`, `EvaluatorStep`, `ValueChecker` | `Test_Ascriptions`, `Test_Evaluator_Casts`, `Test_Evaluator_ListTypes`, `Test_Stepper`, `Test_TypeSafety`, `Test_LabelSoundness` | `Ap` `Constructor` arm fixed to use `Ascriptions.takes_value_arg` (`2828b8df7c`). `DeferredAp` arg cast (`Transition.re:1046`) now covered by `Test_Ascriptions`. |
| `Unboxing.unbox` | Unboxes values for operators/patterns/calls; rejects non-nullary `Asc(Constructor, _)` and applied non-value-taking constructors. | `Transition`, `PatternMatch`, `Test_TypeSafety` | `Test_Unboxing.unbox_constructor_agrees_with_arity` (added; kills `M10` directly) | Fixed `Ap(Constructor, _)` arm to use `!Ascriptions.takes_value_arg` (`2828b8df7c`). |
| `PatternMatch.matches` / `match_pattern` | Runs `transition_multiple` at every step; `Asc(p, t1)` casts `d` via `Ascriptions.cast`. | `Transition` (`Let`, `Ap`, `Match`) | `Test_PatternMatch`, `Test_Evaluator_ListTypes` (kills `M11`), `Test_LabelSoundness` | Clean. |
| `ValueChecker.check_value` / `is_value` | Treats stuck `Asc` on a value as `Value`. | `Evaluator`, `Test_TypeSafety`, `Test_Evaluator_ListTypes` | `Test_TypeSafety` | Clean (callers wanting "no stuck cast" check `Asc` themselves). |

### 3.3 `MisfitAscription.re` & `StaticsBase.re` cast insertion

| Function | Promise | Callers | Tests / Laws | Findings |
|---|---|---|---|---|
| `MisfitAscription.misfits` / `mark` | Locates unexpected labels and smallest offending sub-type when `Typ.meet(ctx, ann_ty, ana) = None`. | `Statics.re:1158,4935` | `Test_Statics_Marks.a_misfit_ascription_marks_the_offending_leaf` (added; kills `M12`, `M13`, `M14`), `Test_LabelMarks` | **Real Fault #3**: `in_application` blamed phantom type args (repaired in `d1889f722a`). |
| `StaticsBase.embedded_typ` / `cast_unless_equal` / `ascribe*` / `ascribe_constructor` / `ascribe_pat` / `casts_to` | Expands aliases and inserts casts where elaboration needs them. | `Statics.re` | `Test_Elaboration` (kills `M15`), `Test_Evaluator_ListTypes`, `Test_TypeSafety` | Clean. |

### 3.4 `Typ.re` (Normal forms & equality), `TypHash.re`, `MatchedTyp.re`

| Function | Promise | Callers | Tests / Laws | Findings |
|---|---|---|---|---|
| `Typ.weak_head_normalize` / `normalize` / `normal_form` | Reduces aliases, parens, projectors, beta, signatures, projections, extensions, duplicate tuple labels. | `Typ`, `MatchedTyp`, `MisfitAscription`, `Statics` | `Test_Typ`, `Test_TypForms`, `Test_Statics_TypeLoops`, `Test_Statics_TypeEquality` | Clean. |
| `Typ.non_contractive` / `unroll` / `unfold_once` / `unfold_recursive` | Detects self-loops and unfolds recursive families up to 64 steps. | `Ascriptions.unroll`, `MatchedTyp.head`, `Statics`, `Kinding` | `Test_Statics_TypeLoops` (kills `M18`), `Test_Typ`, `Test_TypForms` | Clean. |
| `Typ.equal` / `fast_equal` / `equal_up_to_aliases` / `meet` / `is_consistent` / `is_more_precise` | Coinductive equivalence, precision, and meet (`~labels_known` for dynamics). | Everywhere in `Ascriptions`, `Statics`, `MisfitAscription` | `Test_Statics_TypeEquality` (kills `M17`, `M19`), `Test_LabelSoundness` (kills `M16`), `Test_Statics_FamilyMeet` | Widened `two_with_holes` & `two_with_closed_holes` to draw `Differ` cases. |
| `Typ.match_synswitch` / `synswitch_to_internal` / `diff` | SynSwitch filling and error/probe diffing. | `Statics`, `ErrorPrint`, `Test_Typ` | `Test_TypForms`, `Test_Typ` | `match_synswitch` and `diff` on non-equal types still lack randomized PBT. |
| `TypHash.hash` | 90-bit 3-lane Merkle hash (`None` on `Projector`/`ProofOf`/`Sig`/`MultiHole`). | `Ascriptions.by_hashes`, `Typ.meet`, `LabeledTupleStaticsHelpers` | `Test_TypHash` (kills `M20`; widened with `arb_typ_full` & `has_unhashable_form`) | Clean. |
| `MatchedTyp.*` | Matched-type judgments (`head`, `arrow`, `poly_pair`, `prod_strict`, `list_strict`, `args`, `constructor`). | `Statics`, `StaticsBase`, `MisfitAscription` | `Test_TypForms`, `Test_Statics_TypeLoops.exposed` | Clean. |

---

## 4. The Exceptions

| Location | Exception text / mechanism | Measured share excused | What else it excuses | User judgment | Verdict |
|---|---|---|---|---|---|
| `Test_Evaluator_Properties.re:26-44` (`qcheck_evaluator_does_not_crash_test`) | Catches `Failure("type application in dynamics" \| "Type meet of ap")` AND catches **every** `exception e` in `Statics.mk`. | Slow 10k (not counted here) | Any crash/assertion failure in `Statics`, `Typ`, `MisfitAscription`, or elaboration on random ASTs. | Wrong if statics crashes | **Too wide** — narrow or remove blanket statics catch. |
| `Test_Evaluator_Properties.re:473,505` (`Pattern equivalence`) | `testable_ignoring_ascriptions`; skips `is_quantified_by_let` (193/1000) and `StepLimitExceeded` (2/1000). | `19.3%` `is_quantified_by_let`; **`10.2%` (82/805) differed in ascriptions**. | Dropped or duplicated casts between `e : T` and `let x : T = e in x`. | Wrong if casts differ silently | **`ignore_ascriptions` is too wide**; `is_quantified_by_let` skip is **justified**. |
| `Test_Evaluator_Casts.re:575-577,637` | `None` (11.8%), static errors (11.4%), `implicit_typfun` (0%); `Some(Failed) when not fits_all => true` (221/871 = 25.4%). | `25.4%` `Failed` passed unconditionally. | Cast failures on label-hole or `Not_found` cases that drop/migrate blame. | Wrong if blame migrates | **`Some(Failed)` pass-through is too wide**. |
| `Test_Evaluator_ListTypes.re:364` (`keeps_type`) | `Cons(_) \| ListConcat(_) => true` skips root `is_more_precise` check; static errors `assume_fail` (21.0%). | `6.4%` (`154/2400`) skipped precision check. | Wrong carried `ty` on stuck `Cons`/`ListConcat` (still checked by `bad_parts` for values). | Tolerable | **Justified**. |
| `Test_TypeSafety.re:340-445` (`has_known_fault`) | 3 documented module bugs (#3705, out of scope); skips `With_hole`/`With_unknown_type` (45/80 = 56.3%). | `0/80` `known_fault`, `56.3%` incomplete. | Only those 3 module shapes. | Tolerable while #3705 lands | **Justified** (generator incomplete-rate waste noted). |
| `Test_LabelSoundness.re:48-76` | Documented label/filling exceptions (`O((?=Int))`, 2 pinned filling faults, etc.). | `90%` `SaysNothing` in general `filling`; `75.6%` in `ascription`. | Narrow, documented, pinned by unit tests. | Mostly justified | **Justified**. |
| `Test_Statics_TypeEquality.re:1270` (`still_meets`) | `!meets(case) \|\| meets(less) \|\| reference(less) == Not_found`. | `9.0%` (`36/400`) `!meets`, `0%` `Not_found`. | None. | Right | **Justified**. |

---

## 5. Planted Mistakes & Holes (20 Realistic Mistakes, Tried)

All 20 mistakes were planted behind a single `HAZEL_MUTANT` environment switch in one build (`scratch/mutants.patch`), run at seed `42` on the relevant quick suites, with baseline survivors checked at seeds `101`, `202` and against the whole quick suite.

| ID | File:line | Planted mistake | Baseline (`origin/dev`) | After our tests (seed 42) | Status / Notes |
|---|---|---|---|---|---|
| `M01` | `Ascriptions.re:38` | `meet_for_good` uses `Ctx.empty` instead of `with_variables` | **KILLED** (`TypHash`, seed 42) | **KILLED** (`TypHash`) | Covered on dev. |
| `M02` | `Ascriptions.re:444` | `overrides` checks arrow parameter covariantly (`go(~first=a1, ~last=a2)`) | **SURVIVED** (seeds 42, 101, 202 + full quick) | **KILLED** (`Evaluator.List` 84: `in_a_row`) | **Hole closed** (1st-order arrow arm in `in_a_row`). |
| `M03` | `Ascriptions.re:548` | Drop `may_lift` guard in `add_cast.without_middle` (keeping `!may_lift(t')` in `has`) | **SURVIVED** (seeds 42, 101, 202 + full quick) | Equivalent mutant | **Equivalent**: `has` already stops at any `may_lift` cast, so `without_middle` never crosses a lifting cast. (Dropping `!may_lift(t')` in `has` — `M03b` — is killed by `Ascriptions` & `Evaluator.List`.) |
| `M04` | `Ascriptions.re:813` | `Tuple`/`Prod` arm always allocates a fresh `Tuple` (drops `unchanged` physical-identity fast path) | **SURVIVED** (seeds 42, 101, 202 + full quick) | **KILLED** (`Ascriptions` 71: `same_object_when_already_typed`) | **Hole closed**. |
| `M05` | `Ascriptions.re:155` | `binders_for_cast` skips capture-avoiding rename when `(None, Some(x))` clashes with `names` | **SURVIVED** (seeds 42, 101, 202 + full quick) | **KILLED** (`Ascriptions` 82 + `Evaluator.Casts` `Applied_unnamed_clash`) | **Hole closed**. |
| `M06` | `Ascriptions.re:634` | `has_failed` ignores `!has_label_hole(ty)` (treats label-hole casts as failed) | **SURVIVED** (seeds 42, 101, 202 + full quick) | **KILLED** (`Ascriptions` 75: `label_hole_cast_keeps_later_conflict`) | **Hole closed**. |
| `M07` | `Ascriptions.re:958` | `transition` drops `Typ.is_consistent(..., Bool)` check on `BinOp` `Equals`/`NotEquals` | **SURVIVED** (seeds 42, 101, 202 + full quick) | **KILLED** (`Ascriptions` 78: `operator_cast_preserves_failure`) | **Hole closed**. |
| `M08` | `Transition.re:1587` | `Asc` step returns `d''` instead of `Ascriptions.transition_multiple(d'')` | **SURVIVED** (seeds 42, 101, 202 + full quick) | Equivalent mutant | **Equivalent**: line 1576 already runs `Ascriptions.transition(~recursive=true, d')`, which recurses on nested `Asc`s it builds. (Dropping the `DeferredAp` arg cast at `Transition.re:1046` — `M08b` — is killed by `Ascriptions`.) |
| `M09` | `Transition.re:860` | `TypAp` skips `Ascriptions.cast_constructor` | **KILLED** (`Stepper`, seed 42) | **KILLED** (`Stepper`) | Covered on dev. |
| `M10` | `Unboxing.re:170` | Drop `!Ascriptions.is_nullary(d)` guard on `Asc(Constructor, _)` | **SURVIVED** `Unboxing`; killed only by `Evaluator.TypAp 49` in full quick | **KILLED** (`Unboxing` 0: `unbox_constructor_agrees_with_arity`) | **Hole closed** in `Unboxing`. |
| `M11` | `PatternMatch.re:116` | `Asc(p, t1)` ignores `t1` (`recur(p, d)`) | **KILLED** (`Evaluator.List`, seed 42) | **KILLED** (`Evaluator.List`) | Covered on dev. |
| `M12` | `MisfitAscription.re:264` | Disable `Sum` arm (always mark whole sum) | **SURVIVED** `Statics.Marks`/`LabelMarks`; killed only by `Statics.Settling 47` | **KILLED** (`Statics.Marks` 21: `a_misfit_ascription_marks_the_offending_leaf`) | **Hole closed** in `MisfitAscription` PBT. |
| `M13` | `MisfitAscription.re:255` | Disable `Arrow` arm (always mark whole arrow) | **KILLED** (`Label Marks`, seed 42) | **KILLED** (`Label Marks`, `Statics.Marks` 21) | Covered on dev + PBT. |
| `M14` | `MisfitAscription.re:165` | `under_binders` skips `Typ.subst_many(names, renamed, ana_body)` | **SURVIVED** `Statics.Marks`/`LabelMarks`; killed only by `Statics.Settling 54` | **KILLED** (`Statics.Marks` 21: `a_misfit_ascription_marks_the_offending_leaf`) | **Hole closed** in `MisfitAscription` PBT (bound-var leaf + scope check). |
| `M15` | `StaticsBase.re:1287` | `ascribe_element` uses `Typ.is_more_precise` instead of `Typ.equal_up_to_aliases` | **KILLED** (`Elaboration`, seed 42) | **KILLED** (`Elaboration`) | Covered on dev. |
| `M16` | `Typ.re:7173` | `meet_terms` ignores `known.labels_known` on `MayFit` | **KILLED** (`LabelSoundness`, seed 42) | **KILLED** (`LabelSoundness`) | Covered on dev. |
| `M17` | `Typ.re:7278` | `equal_up_to_aliases` ignores `is_both` (accepts any consistent meet) | **KILLED** (`Typ.closed_entries` / `TypeEquality`, seed 42) | **KILLED** (`TypeEquality`) | Covered on dev. |
| `M18` | `Typ.re:5074` | `non_contractive` returns `None` on `TypAbs` | **KILLED** (`Typ.type_functions` / `TypeLoops`, seed 42) | **KILLED** (`TypeLoops`) | Covered on dev. |
| `M19` | `Typ.re:7405` | `match_within` drops `is_closed(e1) \|\| is_closed(e2)` | **KILLED** (`Typ.closed_entries`, seed 42) | **KILLED** (`Typ.closed_entries`) | Covered on dev. |
| `M20` | `TypHash.re:183` | `TypHash.hash` hashes `Sig` instead of returning `None` | **KILLED** (`TypHash`, seed 42) | **KILLED** (`TypHash`) | Covered on dev + widened `has_unhashable_form`. |

**Totals**: 20 planted (18 non-equivalent + 2 equivalent). Before: **10 / 18** caught by relevant quick suites (plus 3 only by unrelated full-quick unit tests, 5 totally unnoticed across 3 seeds and the full quick suite). After: **18 / 18** non-equivalent mistakes caught directly at seed `42` by the area's own quick suites.

---

## 6. New Helpers (>30 lines) and Nearest Existing Code

| New helper (`file:line`) | Nearest existing code (`file:line`) | Why extended vs new |
|---|---|---|
| `Ascriptions.is_no_function` (`src/language/dynamics/transition/Ascriptions.re:150`) | `Ascriptions.is_function` (`src/language/dynamics/transition/Ascriptions.re:360`) | Complementary predicate: `is_function` asks whether a term *is* a function value (for `parts_of_value`); `is_no_function` asks whether a term is *definitely not* a function so stuck non-values (holes, variables, calls) can still step under `AscriptionAp` while values (atoms, tuples, lists, `typfun`, nullary/`poly` ctors, non-arrow casts) retain their failed arrow cast. Exhaustive over `DHExp.term` so future variants cannot silently regress. |
| `Test_TypHash.has_unhashable_form` (`test/Test_TypHash.re:172`) | `TypHash.hash` (`src/language/term/TypHash.re:140`) | Independent structural specification of which `Typ.t` forms must return `None` from `TypHash.hash`, so `remembered_is_direct` does not ask `TypHash` about itself. |
| `Test_Unboxing.unbox_constructor_agrees_with_arity` (`test/Test_Unboxing.re:67`) | `Test_Unboxing.test_matches` (`test/Test_Unboxing.re:28`) | Existing file had only hardcoded unit tests; added a QCheck law over constructor arity/cast shapes using the file's `IdTagged.FreshGrammar` builders. |
| `Test_Ascriptions`: 5 laws (`test/evaluator/Test_Ascriptions.re:717-995`) | `Test_Ascriptions.cast_case` & `push` (`test/evaluator/Test_Ascriptions.re:15-50`) | Extended `Test_Ascriptions.re` directly reusing its `parse_and_evaluate`, `typ`, and `push` helpers; each law is a short named property targeting a distinct invariant (physical identity, label-hole conflicts, operator casts, non-function arrow casts, stuck-branch deduplication). |
| `Test_Statics_Marks.misfit_case` & `misfit_marks_the_changed_leaf` (`test/statics/Test_Statics_Marks.re:580-795`) | `Test_Statics_Kinds.Gen.typ` (`test/statics/Test_Statics_Kinds.re`) & `Test_Statics_Marks.place` (`test/statics/Test_Statics_Marks.re:18`) | `Test_Statics_Kinds.Gen.typ` generates single types without paired `(ana, ann)` differing at exactly one leaf (nor alpha-renamed `poly`/`rec` or phantom `Ign` pairs); `misfit_case` builds paired `(ana, ann)` directly while reusing `Test_Statics_Marks.coverage`, `statics_unchecked`, and `Test_Statics_ParameterizedTypes.parse_menhir_exp`. |

---

## 7. Quick-Suite Time Budget & What Was Not Looked At

### Quick-suite timing of touched suites (`QCHECK_SEED=42`, single shard)

- `^Unboxing$`: 0.328 s (23 tests, incl. 1 new quick law)
- `^TypHash$`: 0.348 s (35 tests, widened `remembered_is_direct` reduced from 500 to 300 mixed draws so it stays well under 0.5 s)
- `^Statics\.Marks$`: 0.542 s (4 tests, incl. 1 new quick law with `quick=40`)
- `^Ascriptions$`: 1.185 s (83 tests, incl. 5 new quick laws with `quick=10..20`, ~0.1–0.2 s each)
- `^Evaluator\.Casts$`: 0.678 s (1 quick law, unchanged count)
- `^Statics\.TypeEquality$`: 1.576 s (83 tests, unchanged quick counts)
- `^Evaluator\.List`: 2.548 s (187 tests, unchanged quick counts)

Estimated net addition to the quick suite: **~1.1–1.4 s** total across all added laws, with every individual new quick test well under 0.5 s.

### What was NOT looked at

- **Explicitly out of scope**: `Reassociate`, `Settle`, unfinished-program printing (#2888), modules and signatures (#3705), long-program layout / worker (`Measured`, cells, outline), proofs and derivations.
- **Not changed in this pass**:
  - `Test_Evaluator_Properties.qcheck_evaluator_does_not_crash_test` blanket statics exception catch and `qcheck_pattern_equivalence_test`'s `testable_ignoring_ascriptions` (documented in Section 4; left untouched because narrowing them affects unrelated elaboration/settle paths).
  - `Typ.match_synswitch` and `Typ.diff` on non-equal types (no randomized PBT added yet; unit tests only).
  - `Ascriptions.transition` `BinOp`/`UnOp` passing `Ctx.empty` instead of `with_variables([t])`, `HintedTest` lacking `Prod([])` fast-path, and `has_failed` omitting `BuiltinFun`/`DeferredAp`/`DrvQuote`/`ProofObject` (minor edge cases noted in Section 3.1).
  - Browser / UI rendering of casts, probes, and error highlights.
