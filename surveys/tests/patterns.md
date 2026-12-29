# Pattern Matching, Coverage, and Pattern Statics: Test Reading and Survey

Base commit: `origin/dev` at `862454e091`. Branch: `finish/tests-patterns`.
Every claim below marks whether it was **tried** (run with `haz3ltest`, `./hazel`, or `bench/perf-compare.sh`) or **read** (from source code).

## Page for the Maintainer

Worst first. Every fault below was tried on `862454e091`.

### Real Faults Found on `dev`

1. **`Cons` pattern short-circuits on an indeterminate head before seeing a mismatching tail (`src/language/dynamics/transition/PatternMatch.re:39-43`) — repaired in `7e3084fdf8`, tests in `1843b5acce`.**
   - Programs:
     ```hazel
     case [?, 2] | 1 :: [] => "a" | _ => "b" end
     case [?, 2] | 1 :: 3 :: [] => "a" | _ => "b" end
     ```
   - On `dev` (`862454e091`): both evaluate to stuck `case` expressions (`IndetMatch`), whereas `[1]` and `[1, 3]` on `[?, 2]` evaluate to `"b"` (`DoesNotMatch`), and `(1, 3)` on `(?, 2)` evaluates to `"b"`.
   - Cause: `PatternMatch.match_pattern` used monadic `let*` for `Cons(x, xs)` instead of `combine_result(recur(x, x'), recur(xs, xs'))`.
   - Design rule questioned: `[p1, ..., pn]` and `p1 :: ... :: pn :: []` must have identical matching semantics, and conjunction across sub-patterns must be symmetric in `IndetMatch` vs `DoesNotMatch` (Kleene 3-valued logic).
   - Proof of failure before repair: `Test_PatternMatch` (`mismatch_beats_indet` test 8 and `list_lit_matches_like_cons` test 13) both fail at `QCHECK_SEED=42` on `862454e091` (e.g., `Cons: (-0., 1)` against `(true, 2)` and `[(B)(true), A]` vs `(B)(true) :: A :: []` against `[-0., 2, 1]`).

2. **`ListLit` pattern against an indeterminate `Cons` short-circuits on tail length before comparing known prefix elements (`PatternMatch.re:35-38`, `Unboxing.re:132-135`) — repaired in `7e3084fdf8`, tests in `1843b5acce`.**
   - Programs:
     ```hazel
     case (1 :: ?) | [2] => "a" | _ => "b" end
     case (1 :: 2 :: ?) | [1, 3] => "a" | _ => "b" end
     ```
   - On `dev` (`862454e091`): both evaluate to stuck `case` expressions (`IndetMatch`), whereas `2 :: []` on `1 :: ?` and `1 :: 3 :: []` on `1 :: 2 :: ?` both evaluate to `"b"` (`DoesNotMatch`).
   - Cause: `PatternMatch` delegated `ListLit(xs)` directly to `Unboxing.unbox(ListLitn(n), d)`, which recurses to the `?` tail via `let*` and returns `IndetMatch` before comparing any prefix element.
   - Repair (`7e3084fdf8`): `match_list_lit` peels `Cons(x', xs', _)` element-by-element via `combine_result`, returning `DoesNotMatch` on `([], Cons(_))` and keeping the `Unboxing.unbox(ListLitn _)` path for `ListLit` and other scrutinees.

3. **Sum types with a hole (`BadEntry`) are treated as closed `Finite` sums in coverage, collapsing `+ ?` to `Void` and falsely marking reachable arms `Redundant` (`src/language/statics/Coverage.re:162-174`) — repaired in `6304cd15e8`, tests in `cd13c929d6`.**
   - Programs:
     ```hazel
     type T = + ? in fun (x : T) -> case x | y => 1 end
     type T = + A + ? in fun (x : T) -> case x | A => 1 | _ => 2 end
     type T = + ? in fun (x : (T, Bool)) -> case x | (_, true) => 1 end
     ```
   - On `dev` (`862454e091`): `y` in the first program and `_` in the second are marked `Redundant`; the third is falsely marked exhaustive (missing `(_, false)` unreported). Filling `?` with `B` makes all three verdicts wrong.
   - Cause: `Ctr.all_ctrs_of_typ` stripped `BadEntry(_)` and wrapped the remaining variants in `Finite(...)`, turning `+ ?` into `Finite(empty)` (same as `Void`) and `+ A + ?` into closed `Finite({A})`.
   - Design rule questioned: gradual (Peanut) coverage — a sum type containing a hole is open and can be filled with more constructors, so no finite set of constructors makes a later wildcard/variable arm necessarily redundant, while missing known variants are still reported.
   - Proof of failure before repair: `open_sum_never_makes_wildcard_redundant` (`Pattern Coverage Laws` test 16 at `QCHECK_SEED=42`) and 3 of 5 new unit tests in `Pattern Coverage Checker` fail on `862454e091`.

4. **Asymmetric list-element type refinement between `Cons` and `ListLit` patterns (`src/language/statics/Statics.re:4490-4555`) — not repaired (design question).**
   - Programs:
     ```hazel
     fun (x :: [1]) -> x && true
     let f = fun (x :: [1]) -> x in f([true, 1])
     ```
   - On `dev` (`862454e091`, tried): `x` gets type `?` (no error on `x && true`; `f` synthesizes `[?] -> ?` and `f([true, 1])` evaluates to `true`), whereas `fun ([x, 1]) -> x && true` refines `x` to `Int` and reports `Expecting type Bool but got inconsistent type Int`.
   - Cause: `Cons(hd, tl)` refines from `hd` into `tl`, never from `tl` into `hd`, and sets `~rule_ty=List(hd.ty)`. Fixing it cleanly requires two-pass refinement over right-nested `Cons` chains without quadratic re-traversal.

5. **Latent `failwith` trap (`ProdProjection`/`ProdExtension` in `UnseenPatternList`) and latent constructor-ordering dependency (`extend_empty_unseen_pat` in `CheckMatrix.check_matrix`) — hardened in `6304cd15e8`.**
   - Read in code (`Coverage.re:204-216` vs `:435, :555, :605` and `:1118-1126`). `all_ctrs_of_typ` accepted `ProdProjection`/`ProdExtension` as `Infinite` while `UnseenPatternList` threw `failwith` on them; `check_matrix` unconditionally overwrote `unseen_pattern` on 0-arg submatrices, relying on `Ctr.mk`'s `num_args ~ ctr` key order. Both are now hardened in `6304cd15e8`.

6. **Maranget column-by-column incompleteness on inhabited `Void`-containing sums (`+ A + B(Void)`).**
   - Tried while narrowing `Test_CoverageLaws`: on `( (?=(a=Bool)), l1=(+ A + B(Void)), l2=Nat )` with arms `((a=true), A, 1)` and `((a=true), ?, 0)`, `Coverage.check` reports witness `((a=true), _, 1)` whose only inhabited instance `((a=true), A, 1)` is already covered by arm 0; on `(Bool, + A + B(Void))` with `(false, A)` and `(true, A)`, a trailing `_` is not marked redundant because `B(Void)` is treated as inhabited until column 1 is entered. Documented in `Test_CoverageLaws.re`; not repaired (inherent to standard column-by-column Maranget without global type inhabitation).

### Holes Found and Closed (20 Planted Mistakes, 3 Seeds)

- **Before (`862454e091`, tried):** Out of 20 planted mistakes across `PatternMatch`, `Unboxing`, `Coverage`, `Statics`, and `StaticsBase`:
  - **2 of 20 (`PM1`, `PM4`) survived ALL 10,486 tests of the entire quick suite at all 3 seeds (42, 101, 202).**
  - **4 more (`PM2`, `PM7`, `PAT2`, `PAT4` — 6 of 20 total) survived ALL 13 pattern/coverage/match/statics/label/type-safety suites at all 3 seeds** (and `PM3` hung `LabelSoundness` rather than failing a pattern test; `COV1` was caught only by `Statics.Tuples`).
- **After (`finish/tests-patterns`, tried):** **20 of 20 killed at all 3 seeds (42, 101, 202)** in the area quick suites (0 survivors). 16 of 20 are killed at all 3 seeds by `PatternMatch` + `Pattern Coverage Laws` alone (17 of 20 at seed 42), and the remaining 3–4 (`COV2`, `COV3`, `COV7`, `PAT6`) are killed deterministically by `Pattern Coverage Checker` and `Statics.Binders`.

### Exception Verdicts

| Exception | File:Line (Before) | Excused (Seed 42) | Verdict | Action Taken |
|---|---|---:|---|---|
| `an_accepted_match_takes_an_arm`: `\| Some(_) => true` | `Test_CoverageLaws.re:920` | 29 / 60 (48.3%) | **Not justified** | **Removed** (`ad70e2e69a`): all 60/60 cases are now evaluated (42 accepted + 18 inexhaustive, checking witness miss & redundant arms). |
| `example_can_miss_all_arms`: `has_void(ty) \|\| ...` | `Test_CoverageLaws.re:457` | 29 / 3000 | **Too wide** | **Narrowed** (`ad70e2e69a`): `has_shape_of(ty, example)` now ALWAYS runs; only the witness-miss check is skipped on `has_void(ty)` due to finding #6 above. |
| `redundant_arms_are_surely_covered`: `has_void(ty) \|\| ...` | `Test_CoverageLaws.re:477` | 361 / 3000 (12.0%) | **Not justified** (symptom of `instances` returning foreign values at uninhabited types) | **Removed completely**: `instances` now returns `[]` for uninhabited types (`!is_inhabited(t)`), so `redundant_arms_are_surely_covered` has **no exception at all**. |
| `surely_covered_arms_are_redundant`: `ty != void && (List.is_empty(vs) \|\| ...)` | `Test_CoverageLaws.re:491` | 361 / 3000 (12.0%) | **Justified** (Maranget does not check inhabitation across columns or inside `B(Void)`) | Kept as `has_void(ty)` for finding #6 (`+ A + B(Void)`). |
| `Test_Statics_Binders.re:121, 133`: `QCheck.assume(binds_its_names(recursive))` | `Test_Statics_Binders.re:121` | Read only | **Justified** (law's precondition for recursive `let`) | Left alone. |
| `Test_LabelSoundness.re:38-75` (9 gradual-label exceptions) | `Test_LabelSoundness.re:38` | Read only | Out of pure pattern-matching scope | Left alone. |

---

## 1. The Approach

### What the Area Promises
- **Coverage (`Coverage.re` + `Statics.re`):** Given the patterns of a `case`, `fun`, or `let` and the normalized scrutinee/parameter type, a match is marked inexhaustive iff some value of that type can miss every arm (with a witness pattern of the right shape and labels), an arm is marked `Redundant` iff every value matching it is already surely matched by earlier hole-free arms, open sums (`+ ?`) stay open, and spelling a type differently does not change the verdict.
- **Pattern matching (`PatternMatch.re` + `Unboxing.re` + `Transition.re`):** Matching a value against a pattern returns `Matches(env)` binding each variable to its sub-value (with casts applied), `DoesNotMatch` when no hole filling can make it match, and `IndetMatch` when matching depends on holes or unknown labels/types; `[p1, ..., pn]` and `p1 :: ... :: pn :: []` agree everywhere.
- **Pattern statics (`Statics.re:upat_to_info_map`, `StaticsBase.re`, `ConstructorStaticsHelpers.re`, `LabeledTupleStaticsHelpers.re`, `Pat.re`):** Computes pattern types, variable bindings (`ctx`, `co_ctx`), runtime casts (`ascribe_pat`, `cast_param`), and `Coverage.Constraint.t` (wrapping ill-fitting or potentially missing sub-patterns in `Hole`).

### Properties Needed vs. Before vs. After

| Property | Before (`862454e091`) | After (`finish/tests-patterns`) | Independent Judge? |
|---|---|---|---|
| Exhaustive match always takes an arm on evaluated values | `an_accepted_match_takes_an_arm` (31/60 slow, 3 quick; clean `Bool`/`Int`/`Chain`/`List`/`Tuple` only) | Same law widened (`Float` incl. `-0.0`, `String`, finite `Sum`, `ListLit`, `(C)(p)`, labeled/reordered tuples), 60/60 evaluated | Yes (Hazel evaluator) |
| Missing-case witness fails to match all arms when evaluated | **Missing** | `a_missing_case_takes_no_arm` inside `an_accepted_match_takes_an_arm` (18/60 slow, quick too) | Yes (Hazel evaluator) |
| Redundant arms never taken (incl. inexhaustive matches) | Exhaustive clean cases only | `redundant_arms_are_exactly_the_untaken_ones` on all 60/60 cases | Yes (Hazel evaluator) |
| A match binds every variable to the sub-value it should (`case`, `let`, `fun`) | **Missing** | `Test_PatternMatch`: `match_binds_what_it_should` (`~quick=25`, `~count=300`) | Yes (independent OCaml `ref_match` + Hazel evaluator) |
| Definite mismatch overrides `IndetMatch`; definite results survive hole filling | **Missing** | `Test_PatternMatch`: `mismatch_beats_indet` (`~quick=100`, `~count=2000`) | Yes (`ref_atom` + hole-filling law) |
| `[p1, ..., pn]` and `p1 :: ... :: pn :: []` agree (incl. indeterminate `Cons`) | **Missing** | `Test_PatternMatch`: `list_lit_matches_like_cons` (`~quick=100`, `~count=2000`) | Differential (`ListLit` vs `Cons`) + tail-binding oracle |
| `let` and `fun` coverage matches 1-arm `case` (incl. refutable tuples) | 2 unit tests only | `Test_CoverageLaws`: `let_and_fun_match_single_arm_case` (`~quick=20`, `~count=200`) | Differential (`let`/`fun` vs `case`) |
| Ill-fitting / hole / unbound-ctr-ap / unknown-label arms never silence later arms | Unit tests only | `Test_CoverageLaws`: `ill_fitting_arm_never_silences_a_later_arm` (`~quick=30`, `~count=100`) | Statics invariant |
| Open sum (`+ ?`) never marks trailing wildcard redundant while reporting missing known variants | **Missing** | `Test_CoverageLaws`: `open_sum_never_makes_wildcard_redundant` (`~quick=25`, `~count=100`) + 5 unit tests in `Test_Coverage` | Statics invariant |
| Bound variables under `?` keep runtime casts | **Missing** | `Test_CoverageLaws`: `bound_variables_keep_their_cast_under_unknown` (`~quick=25`, `~count=50`) | Yes (Hazel evaluator) |

---

## 2. The Inputs (Measured Before vs. After at `QCHECK_SEED=42`)

All counts below were **tried** in full runs at `QCHECK_SEED=42`.

| Law | Quick / Full | Before (`862454e091`) Really Compared | After (`cd13c929d6`) Really Compared | Change |
|---|---:|---|---|---|
| `coverage_depends_on_what_the_type_is` | 9 / 300 | 300 / 300 (100%) | 300 / 300 (100%) — now also draws `Float`, `String`, `Sum`, `ListLit`, `(C)(p)`, labeled/reordered tuples | Generator widened |
| `an_accepted_match_takes_an_arm` | 3->6 / 60 | 31 / 60 (51.7%; 29 skipped) | **60 / 60 (100%)**: 42 accepted + 18 inexhaustive, 41 w/ redundancy | Skip eliminated (+48.3 pp) |
| `literal_arms_leave_a_fresh_literal` | 50 / 500 | 500 / 500 (100%) | 500 / 500 (100%) | Preserved |
| `every_value_has_a_possible_arm` | 60 / 3000 | 2408 / 3000 (80.3% exh.) | 1635 / 3000 (54.5% exh., 45.5% inexh.) | Better balance (more inexh. witnesses!) |
| `example_can_miss_all_arms` | 60 / 3000 | 563 / 3000 (18.8%) | **1098 / 3000 (36.6%)** (+ `has_shape_of` on all 1365) | Nearly doubled (1.95x) |
| `example_has_the_right_shape_and_labels` | 60 / 3000 | 592 / 3000 (19.7%) | **1365 / 3000 (45.5%)** | 2.31x more witnesses checked |
| `redundant_arms_are_surely_covered` | 60 / 3000 | 1338 / 3000 (44.6%, 361 excused) | 100% unexcused (0 excused; `instances` returns `[]` for uninhabited types) | Exception eliminated completely |
| `surely_covered_arms_are_redundant` | 60 / 3000 | 1338 / 3000 | 795 / 3000 w/ covered arm | Includes 0-arm, unit, singleton tuple |
| `repeated_hole_free_arms_are_redundant` | 60 / 3000 | 741 / 3000 | 628 / 3000 w/ repeated arm | Includes 0-arm, unit, singleton tuple |
| `let_and_fun_match_single_arm_case` *(new)* | 20 / 200 | — | 200 / 200 (100%) | New |
| `ill_fitting_arm_never_silences_a_later_arm` *(new)* | 30 / 100 | — | 100 / 100 (100%) | New |
| `open_sum_never_makes_wildcard_redundant` *(new)* | 25 / 100 | — | 100 / 100 (100%) | New |
| `bound_variables_keep_their_cast_under_unknown` *(new)* | 25 / 50 | — | 50 / 50 (100%) | New |
| `match_binds_what_it_should` *(new)* | 25 / 300 | — | 300 / 300 (100%) | New |
| `mismatch_beats_indet` *(new)* | 100 / 2000 | — | 2000 / 2000 (100%) | New |
| `list_lit_matches_like_cons` *(new)* | 100 / 2000 | — | 2000 / 2000 (100%) | New |

### Quick-Suite Time Added (Measured)
- `PatternMatch` quick: `0.999s` (4 tests) -> `1.533s` (7 tests) = **+0.53s** across 3 new laws (each ≤ 0.45s).
- `Pattern Coverage Checker` + `Pattern Coverage Laws` quick: baseline `Pattern Coverage Checker` `2.480s` (150 tests) + `Pattern Coverage Laws` `1.752s` (9 tests) vs combined after `3.808s` (168 tests; including ~1.0s Node/Alcotest startup once) = **~+0.6s** across 4 new laws + 5 new unit tests (each ≤ 0.25s).
- Total added to quick suite: **~1.15s** across 7 new quick laws and 5 unit tests; every individual quick test stays under the 0.5s budget.

---

## 3. The Holes: 20 Planted Mistakes (Before vs. After at Seeds 42, 101, 202)

All 20 mistakes were **tried** in one build via `HAZEL_MUTANT` switches (reverted cleanly after each round). `NONE` passed all suites at all seeds.

| ID | Planted Mistake (`file:line`) | Before (`862454e091`) — 13 Area Suites (s42 / s101 / s202) & Whole Quick | After (`cd13c929d6`) — Quick Area Suites (s42 / s101 / s202) |
|---|---|---|---|
| `PM1` | `combine_result` checks `IndetMatch` before `DoesNotMatch` (`PatternMatch.re:11`) | **SURVIVED ALL 10,486 tests + all 3 seeds** | **KILLED s42/s101/s202** by `PatternMatch 8` (`mismatch_beats_indet`) |
| `PM2` | Float `Atom` uses `Float.equal` (`-0.0 == 0.0`) (`PatternMatch.re:33`) | **SURVIVED 13 area suites (all 3 seeds)**; whole quick: `Evaluator.Poly_Equal 5` | **KILLED s42/s101/s202** by `PatternMatch 4, 8` (`match_binds_what_it_should` / `mismatch_beats_indet`) |
| `PM3` | `Cons` drops tail bindings `m_xs` (`PatternMatch.re:42`) | Hung `LabelSoundness 420` (timeout); **missed by PatternMatch/Coverage** | **KILLED s42/s101/s202** by `PatternMatch 4, 13` (`list_lit_matches_like_cons` / `match_binds_what_it_should`) |
| `PM4` | `Ap` matches `c.term` directly instead of `Pat.ctr_name(c)` (`PatternMatch.re:48`) | **SURVIVED ALL 10,486 tests + all 3 seeds** | **KILLED s42/s101/s202** by `PatternMatch 4` (`match_binds_what_it_should`) |
| `PM5` | `Tuple` skips `in_order_of_names` (`PatternMatch.re:76`) | Killed s42: `PatternMatch 2` | **KILLED s42/s101/s202** by `PatternMatch 2` |
| `PM6` | `Asc` skips `Ascriptions.cast` (`PatternMatch.re:130`) | Killed s42: `Evaluator.Case 0` | **KILLED s42/s101/s202** by `Pattern Coverage Laws 18` (`bound_variables_keep_their_cast_under_unknown`) |
| `PM7` | `unbox(SumWithArg(_), Constructor(_)) => IndetMatch` (`Unboxing.re:158`) | **SURVIVED 13 area suites (all 3 seeds)**; whole quick: `Evaluator.ListBuiltins 57` | **KILLED s42/s101/s202** by `PatternMatch 4, 8` (`mismatch_beats_indet` / `match_binds_what_it_should`) |
| `COV1` | `is_irrefutable` returns `true` for any `Tuple` (`Coverage.re:28`) | Killed ONLY by `Statics.Tuples 63` (missed by Coverage suites) | **KILLED s42/s101/s202** by `Pattern Coverage Laws 11` (`let_and_fun_match_single_arm_case`) |
| `COV2` | `may_miss` returns `false` for `Ap` (`Coverage.re:41`) | Killed s42: `Pattern Coverage Checker 55` | **KILLED s42/s101/s202** by `Pattern Coverage Checker 55` (+ `Pattern Coverage Laws 56` at s42) |
| `COV3` | `Ctr.mk` keys as `ctr ~ num_args` (`Coverage.re:73`) | Killed s42: `Pattern Coverage Checker 11` | **KILLED s42/s101/s202** by `Pattern Coverage Checker 20` |
| `COV4` | `Ctr.of_float` uses `string_of_float` (`Coverage.re:99`) | Killed s42: `Pattern Coverage Checker 31`, `Coverage Laws 13` | **KILLED s42/s101/s202** by `Pattern Coverage Laws 0, 20` |
| `COV5` | `check_matrix` skips `Typ.unfold_recursive` (`Coverage.re:1083`) | Killed s42: `Pattern Coverage Checker 8`, `Coverage Laws 0` | **KILLED s42/s101/s202** by `Pattern Coverage Laws 0, 8` |
| `COV6` | `Submatrices.seen` updates `surely_seen` for `may_miss` (`Coverage.re:776`) | Killed s42: `Pattern Coverage Checker 55` | **KILLED s42/s101/s202** by `Pattern Coverage Laws 56` |
| `COV7` | `check_matrix` skips `foreign_ctrs` fold (`Coverage.re:1158`) | Killed s42: `Pattern Coverage Checker 56` | **KILLED s42/s101/s202** by `Pattern Coverage Checker 56` |
| `PAT1` | `upat_to_info_map` `add` skips `Hole` on `ill_fitting` (`Statics.re:4076`) | Killed s42: `Statics.Tuples 65` | **KILLED s42/s101/s202** by `Pattern Coverage Laws 14` (`ill_fitting_arm_never_silences_a_later_arm`) |
| `PAT2` | `Var` skips `ascribe_pat` when `cast_variables` (`Statics.re:4585`) | **SURVIVED 13 area suites (all 3 seeds)**; whole quick: `Evaluator.List` | **KILLED s42/s101/s202** by `Pattern Coverage Laws 18` (`bound_variables_keep_their_cast_under_unknown`) |
| `PAT3` | `Tuple` entry skips `may_miss` hole wrap (`Statics.re:4706`) | Killed s42: `Pattern Coverage Checker 72` | **KILLED s42/s101/s202** by `Pattern Coverage Laws 14` (`ill_fitting_arm_never_silences_a_later_arm`) |
| `PAT4` | `Ap` ignores `fn'.constraint_` being `Hole(_)` (`Statics.re:4870`) | **SURVIVED 13 area suites (all 3 seeds)**; whole quick: `Statics.Settling 14` | **KILLED s42/s101/s202** by `Pattern Coverage Laws 14` (`ill_fitting_arm_never_silences_a_later_arm`) |
| `PAT5` | `Let` skips `Coverage.check` (`Statics.re:3227`) | Killed s42: `Statics.Tuples 143` | **KILLED s42/s101/s202** by `Pattern Coverage Laws 11` (`let_and_fun_match_single_arm_case`) |
| `PAT6` | `StaticsBase.cast_param` skips `ascribe_pat` (`StaticsBase.re:1347`) | Killed s42: `Statics.Binders 0` | **KILLED s42/s101/s202** by `Statics.Binders 0` |

---

## 4. Function-by-Function Inventory

### A. `PatternMatch` (`src/language/dynamics/transition/PatternMatch.re`) and `Unboxing` (`src/language/dynamics/transition/Unboxing.re`)

| Function (`file:line`) | Promise | Callers | Tested By |
|---|---|---|---|
| `combine_result` (`PatternMatch.re:9`) | Kleene 3-valued conjunction: `DoesNotMatch` dominates `IndetMatch`; `Matches` concatenates bindings. | `match_list_lit`, `match_pattern` (`Cons`, `Tuple`). | `Test_PatternMatch.mismatch_beats_indet` (kills `PM1`). |
| `match_list_lit` (`PatternMatch.re:26`, added in `7e3084fdf8`) | Peels `Cons` scrutinees element-by-element via `combine_result`, falling back to `Unboxing.unbox(ListLitn _)` for `ListLit` and other forms. | `match_pattern` (`ListLit`). | `Test_PatternMatch.list_lit_matches_like_cons` (caught Fault #2 on `dev`). |
| `match_pattern` (`PatternMatch.re:48`) | Matches all 16 `Pat.term` forms, collecting bindings and applying `Asc` casts. | `matches_inner`. | `Test_PatternMatch` (`match_binds_what_it_should`, `mismatch_beats_indet`, `list_lit_matches_like_cons`, labeled-tuple unit tests), `Test_CoverageLaws` (`an_accepted_match_takes_an_arm`, `bound_variables_keep_their_cast_under_unknown`). |
| `record_sample` (`PatternMatch.re:154`) | Appends a probe `Sample.t` closure iff pattern id is targeted and `Matches(env)`. | `matches_inner`. | `Test_Autoprobe`, `Test_MultiProbe` (read; not mutated). |
| `matches_inner` / `matches` (`PatternMatch.re:175, 191`) | Runs `Ascriptions.transition_multiple(d)` before matching and returns `{ matches, samples }`. | `Transition.re` (`Let`, `Ap`, `Match`), `Test_PatternMatch`, `Test_LabelSoundness`. | All `PatternMatch` and `Evaluator.Case` tests. |
| `Unboxing.unbox` (`Unboxing.re:80`) | Unboxes final forms for `Atom`, `Label`, `ListLitn`, `Cons`, `TupleEntriesN`, `SumNoArg`, `SumWithArg`, plus non-pattern requests. | `PatternMatch.re`, `Transition.re`. | `Test_Unboxing`, `Test_PatternMatch` (now kills `PM7`). |

### B. `Coverage` (`src/language/statics/Coverage.re`)

| Function (`file:line`) | Promise | Callers | Tested By |
|---|---|---|---|
| `Constraint.is_irrefutable` (`Coverage.re:26`) | True iff constraint matches every value of its type (`Truth` or irrefutable `Tuple`). | `Statics.re` (`Fun`, `Let`). | `Test_CoverageLaws.let_and_fun_match_single_arm_case` (kills `COV1`), `Statics.Tuples`. |
| `Constraint.may_miss` (`Coverage.re:37`) | True iff constraint contains `Hole` anywhere. | `CheckMatrix.check`. | `Test_Coverage`, `Test_CoverageLaws` (kills `COV2`, `COV6`). |
| `Ctr.mk` / `compare` / `num_args_of` (`Coverage.re:54-83`) | Encodes `(ctr, num_args)` as `num_args ~ ctr`. | Throughout `Coverage.re`. | `Test_Coverage` (kills `COV3`). |
| `Ctr.of_int`/`of_sint`/`of_float*`/`of_string` & inverses (`Coverage.re:88-117`) | Disjoint canonical primitive keys (`FloatUtil.bits` for floats) and exact partial inverses. | `Submatrices`, `UnseenPatternList`. | `Test_Coverage`, `Test_CoverageLaws` (kills `COV4`). |
| `Ctr.arity_of` / `all_ctrs_of_typ` / `seen_all_in_map` / `seen_all_ctrs` (`Coverage.re:140-243`) | Classifies normalized unfolded type into `Unknown`, `Infinite`, `Partial(map)` (open sums with `BadEntry`, added in `6304cd15e8`), or `Finite(map)`. | `Submatrices`, `CheckMatrix`. | `Test_Coverage` (`open_sum_tests`), `Test_CoverageLaws` (`open_sum_never_makes_wildcard_redundant`, direct laws). |
| `Matrix.of_constraints` / `contains_row` (`Coverage.re:257-268`) | Builds 1-column matrix with original row indices. | `CheckMatrix`. | All coverage tests. |
| `UnseenPatternList.*` (`Coverage.re:338-648`) | Renders constructor + argument witnesses with known labels, rejects foreign constructors, picks fresh literals/unseen constructors (`Partial` falls back safely to `_`; `ProdProjection`/`ProdExtension` handled like `Var`). | `Submatrices`, `CheckMatrix`. | `Test_Coverage`, `Test_CoverageLaws`. |
| `Submatrices.seen` / `of_matrix` (`Coverage.re:677-965`) | Tracks `seen` (exhaustiveness) and `surely_seen` (redundancy), specializes into `ctrs` + `foreign_ctrs`, checks `first_col_exhaustive` (`Partial` requires all known variants). | `CheckMatrix`. | `Test_Coverage`, `Test_CoverageLaws` (kills `COV6`). |
| `CheckMatrix.check_matrix` / `check` (`Coverage.re:1010-1235`) | Unfolds recursive head, handles `Void`, folds `ctrs` (now guarding `extend_empty_unseen_pat` with `is_exhaustive`) and `foreign_ctrs`. | `Statics.re` (`Fun`, `Let`, `Match`), `InductionStep.re` (proofs, out of scope). | `Test_Coverage`, `Test_CoverageLaws` (kills `COV5`, `COV7`). |

### C. Statics of Patterns (`Statics.re`, `StaticsBase.re`, `ConstructorStaticsHelpers.re`, `LabeledTupleStaticsHelpers.re`, `Pat.re`)

| Function (`file:line`) | Promise | Callers | Tested By |
|---|---|---|---|
| `Statics.upat_to_info_map` (`Statics.re:3962-5020`) | Type-checks/elaborates all 16 `Pat.term` forms, wraps `ill_fitting` constraints in `Hole` (`add`), refines lists (`ListLit` 2-pass, `Cons` 1-pass — Fault #4), casts variables under unknown (`Var`), aligns labeled tuples and marks `may_miss`, propagates head `Hole` in `Ap`. | `Statics.re` (`Fun`, `Let`, `Match`, `FixF`, `Forall`, `Theorem`, `mpat_to_info_map`, `binder_info`). | `Test_CoverageLaws` (`ill_fitting_arm_never_silences_a_later_arm`, `bound_variables_keep_their_cast_under_unknown`, `let_and_fun_match_single_arm_case` — kills `PAT1..PAT5`), `Test_PatternMatch`, `Test_Statics_*`. |
| `Statics.Fun` / `Let` / `Match` coverage sites (`Statics.re:2774, 3225, 3523`) | Calls `Coverage.check` (skipping via `is_irrefutable` in `Fun`/`Let`) and marks `InexhaustiveMatch` / `Redundant`. (`FixF` does not run coverage.) | `uexp_to_info_map`. | `Test_CoverageLaws` (kills `COV1`, `PAT5`), `Test_Coverage`. |
| `StaticsBase.prepend_pat_mark` / `casts_to` / `cast_param` / `ascribe_pat` (`StaticsBase.re:1126, 1316-1348`) | Marks patterns (wrapping constraint in `Hole`) and inserts runtime casts on `Fun`/`Var` patterns. | `Statics.re`. | `Test_Statics_Binders` (kills `PAT6`), `Test_CoverageLaws`. |
| `ConstructorStaticsHelpers.pat_typ` (`ConstructorStaticsHelpers.re:272`) | Resolves constructor patterns (`~allow_poly=false`) and marks `CtrPatMissingArg`. | `Statics.re:4796`. | `Test_Statics_Sums`, `Test_CoverageLaws`. |
| `LabeledTupleStaticsHelpers.*` (`LabeledTupleStaticsHelpers.re`) | Singleton lifting, label alignment, and label inference for tuple patterns. | `Statics.re:4610, 4944`. | `Test_LabelSoundness`, `Test_Statics_Tuples`, `Test_PatternMatch`. |
| `Pat.strip_wrappers`, `ctr_name`, `unannotated`, `bindings`, `bound_vars`, `get_duplicate_bindings`, `info_ids` (`Pat.re`) | Structural pattern queries looking through `Parens`/`Projector`. | `Statics.re`, `PatternMatch.re`, `StaticsBase.re`. | `Test_PatternMatch` (kills `PM4`), `Test_Statics_*`. |

---

## 5. Reuse, Maintenance, and Verification

### Reuse Justification for New Helpers > 30 Lines
1. **`BindingLaw` in `test/Test_PatternMatch.re` (~380 lines):** Nearest existing generator is `Test_CoverageLaws.re:690-900` (`source`/`pattern_source`/`gen_programs`). It could not be reused directly because `Test_CoverageLaws` generates `Coverage.Constraint.t` (which carries no variable names, no `Parens`/`Projector`/`Asc` nodes, and no `ListLit`-vs-`Cons` surface distinction in the AST) and tests only wildcard arms in `case`. `BindingLaw` requires bound variable names, constructor head wrappers (`(B)`, `^^fold(B)`), an independent binding-returning reference matcher (`ref_match`), and evaluation across `case`, `let`, `fun`, and unknown-scrutinee reordered tuples.
2. **`HoleMatchLaw` in `test/Test_PatternMatch.re` (~300 lines):** Nearest existing tests are the 4 labeled-tuple unit tests in `test/Test_PatternMatch.re:730-980` and `Test_LabelSoundness.re` (`filling`, for label holes only). No existing generator builds arbitrary atomic/compound patterns and scrutinees containing `EmptyHole` and indeterminate `Cons` tails (`v1 :: ?`) to test `PatternMatch.matches` directly against hole filling and `ListLit`/`Cons` equivalence.
3. **`Test_CoverageLaws.re` additions:** Extended `Test_CoverageLaws.re` in place, reusing `gen_pat`, `values`, `instances`, `of_example`, `has_shape_of`, `StandaloneProgram.statics_and_elab`, and `Test_Evaluator_Prelude.evaluate`.
4. **`match_list_lit` (`PatternMatch.re:26`, 20 lines):** Kept local in `PatternMatch.re` beside `match_pattern` rather than altering `Unboxing.unbox(ListLitn _)` so non-pattern callers of `Unboxing` retain their existing length-unboxing contract.

### Performance Comparison (`bench/perf-compare.sh` vs `862454e091`)
Tried via `bench/perf-compare.sh 862454e091` (comparing `cd13c929d6` against merge-base `862454e091`). Reading **counts only**:
- `perf_work` calls & evaluation steps across all programs (`hazel-programs`, `bench/eval-bench.hz`): **0 changes** (byte-for-byte identical JSON).
- Stage work (V8 block counts): **No significant change** (`+0.0%` on every stage).
  - `let100/*`, `let500/*`, `paste/*`: identical block counts.
  - `rich/cold/statics`: `172,995` -> `173,010` (+15 blocks, `+0.009%`).
  - `eval-bench/plain`: `59,410,208` -> `59,429,468` (+19,260 blocks, `+0.032%`).
  - `eval-bench/incr`: `59,978,058` -> `59,997,318` (+19,260 blocks, `+0.032%`).

### Final Verification Runs
All tried and passed:
- **20 fresh seeds (`QCHECK_SEED=1001..1020`)** on `^(PatternMatch|Pattern Coverage Laws)$` (full mode, 107 tests each): **20/20 passed, 0 failed**.
- **20 planted mistakes (`PM1..PM7`, `COV1..COV7`, `PAT1..PAT6`)** across 3 seeds (`42`, `101`, `202`): **20/20 killed at all 3 seeds** (before: 2/20 survived all 10,486 quick tests at all 3 seeds, 6/20 survived all 13 pattern/coverage/statics suites at all 3 seeds).
- **Formatting & strict release check**: `dune build @src/fmt @test/fmt` and `make ci-check` (`scripts/check_ppx_fuse_fun.sh` + `dune build @check --profile release`) — **pass**.
- **Performance budgets & scaling**: `make ci-test-perf` — **pass**.
- **Whole quick suite (`HAZEL_TEST_SHARDS=16`)**: **10,514 tests, 0 failed, 16 skipped**.

### What Was Not Looked At
- Out of scope per brief: Reassociate, Settle and printing of unfinished programs (#2888), modules and signatures (#3705), long-program measuring/cells/outline/worker, proofs and derivations (`InductionStep.re`, `Forall`/`Theorem` pattern calls).
- Probe recording (`PatternMatch.record_sample`) and `Test_LabelSoundness`'s 9 gradual-label exceptions were read but not mutated or altered.
