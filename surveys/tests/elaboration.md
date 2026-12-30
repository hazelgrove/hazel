# Elaboration, Labeled Tuples, Inserted Labels, and Casts: Test Survey

Base commit: `862454e091` (`origin/dev`). Scope: `Statics` elaboration rules, `StaticsBase`, `LabeledTuple`, `Label`, `TupleEntry`, `LabeledTupleHelpers`, `LabeledTupleStaticsHelpers`, `MisfitAscription`, `CustomStatics`, `LabelOperations`, `BuiltinsTupleOperations`, `Ascriptions`, `Unboxing`, `PatternMatch`, and `Transition`/`DHExp` tuple, projection, partial application, and cast rules.

Status: **Initial reading and measurements (before planting mistakes).** Counts in section 2 were measured on seed 42 (`HAZEL_LAW_PART=0/5`); doubtful programs were tried with `./hazel`.

---

## Page for the Maintainer

### Real faults and design questions (worst first)

1. **`from_lvs` builds tuples with duplicate labels (tried).**
   Program: `from_lvs([(label="a", value=1), (label="a", value=2)])`
   Dev: no static error; evaluates to `(a=1, a=2)`. Projecting `.a` gets stuck at `(a=1, a=2).a`; extending `(from_lvs([(label="a", value=1)]) ... from_lvs([(label="c", value=10), (label="c", value=20)]))` gives `(a=1, c=10, c=20)`.
   Rule questioned: repeated labels count as no label everywhere else in Hazel (`TupleEntry.without_repeated_labels`, used by `LabelOperations.value` for `select_labels` and by `Statics` for tuple literals and types). `BuiltinsTupleOperations.re:196` calls `Exp.to_tuple(tuple_entries)` directly without stripping repeated labels.

2. **`LabeledTuple.extension` duplicates repeated labels in `e2` when absent from `e1` (read; observed via `from_lvs` above).**
   Input: `LabeledTuple.extension([(Some("a"), 1)], [(Some("c"), 10), (Some("c"), 20)])`
   Dev: returns `[(Some("a"), 1), (Some("c"), 10), (Some("c"), 20)]`. The existing unit test (`Test_LabeledTuple.re:575`) only repeats `"a"`, which is already in `e1`.

3. **`StaticsBase.refined_by_binder` drops `?=` and `_=` in `fix` tuple binders (tried; pins `Test_LabelSoundness.re:4246`).**
   Program: `let x : (b=?, ?) = fix (p0, ?=p1) -> ((b=true, true) : ?) in ((a=1) ... x).b`
   Dev: evaluates to `true`, while filling `?=` with `a=` stops at `((a=1) ... ((b=true, true):(b=?, a=?))).b`.
   Cause: `StaticsBase.re:879-885` checks `TupleEntry.known_label_name(p)`, which returns `None` for `?=` and `_=` and turns both into `Open`, dropping the label hole or explicit nonlabel from the fixpoint's elaborated type.

4. **Stepping drops `_=` on a hole entry, loosening its static type (tried; pins `Test_Evaluator_Properties.re:368`).**
   Program: `(_=?, ())`
   Dev: evaluates to `(?, ())`. Before the step, `(_=?)` has a closed type taking no label; after the step, `TupleEntry.drop_explicit_nonlabel` removes `_=` from `EmptyHole`, whose unlabeled type is open `?`.

5. **Runtime casts lift nested values that statics rejects on variables (tried — design question).**
   Programs:
   - `let v = (a=1) in let x : (a=(a=Int)) = v in x` -> static error (`Expecting type (a=(a=Int)) but got inconsistent type (a=Int)`), yet evaluates to `(a=(a=1))` and `let v : ? = (a=1) in let x : (a=(a=Int)) = v in x` has no error and gives `(a=(a=1))`.
   - `let v = (1, 2) in (v : ((a=Int), Int))` -> static error, yet `((1, 2) : ?) : ((a=Int), Int)` succeeds and gives `((a=1), 2)`.
   - `let v = [1] in (v : [(a=Int)])` -> static error, yet `([1] : ?) : [(a=Int)]` succeeds and gives `[(a=1)]`.
   Rule questioned: `Test_LabelSoundness`'s Casts law says a value of unknown type fits a type exactly where a variable of its own type does. Statics only lifts at the top level of an expression (`Statics.re:3900`), while `Ascriptions.transition` distributes casts into tuples/lists and lifts each inner element. `Test_LabeledLiteral.re:210` explicitly exempts the `[(label=, _)]` case in `accepted_by_name`.

6. **Pinned known faults still open in this area (read & tried):**
   - `let v : (poly p -> (x=Int)) = 1 in v` (`Test_Statics_ElabTypes.re:1725`): statics records `poly p -> (x=Int)` for `1` and elaborates to `(x=1):(x=Int)`.
   - `type O(t) = + N + S(t) in let x : O((?=Int, ?, ?)) = S((1, 2, true)) in let u : ? = x in let y : O((?=Int, Int, ?)) = u in (y == S((1, 2, true)))` (`Test_LabelSoundness.re:4250`): `DHExp.comparable` and `DHExp.poly_equal` strip stuck `Asc` wrappers (`DHExp.re:338, 436`), returning `true` while filling `?=` with `a=` gets stuck on `S(a=1, 2, true) == S(1, 2, true)`.
   - `[(), []].x` (`Test_Evaluator_Properties.re:371`): column projection on a list with inconsistent elements steps to `[().x, []]`.

### Worst testing holes and exception verdicts

- **Never drawn by any property generator:** `from_lvs`, `to_lvs`, `MisfitAscription`, `Typ.ProdExtension`, `Typ.ProdProjection` (beyond one `(? : T.y)` template), list-of-tuples dot projection (`xs.a` is absent from all `LabelSoundness` laws), labeled constructor partial applications (`C(b=2, _)`), partial applications of `select_labels`/`project_labels`/`to_lvs`/`from_lvs`/`group_by_label`, nested multi-field labeled tuples, recursive labeled tuples with >1 field, and singleton lifting of patterns.
- **Massive silent discard rates in `Test_LabelSoundness` and `Evaluator.Casts` (measured):**
  - `LabelSoundness` `raw_poly` precision: **1 of 32 (3.1%)** reached (`96.9%` `SaysNothing`; 0 cases checked in a 4-draw quick run).
  - `LabelSoundness` `ascription`: **9 of 64 (14.1%)** reached (`85.9%` `SaysNothing`).
  - `LabelSoundness` `raw_function_lift` soundness: **4 of 24 (16.7%)** reached (`83.3%` `SaysNothing`).
  - `LabelSoundness` `raw_program` precision: **11 of 64 (17.2%)** reached (`82.8%` `SaysNothing`).
  - `Evaluator.Casts`: **3321 draws for 600 accepted (~82% discarded by `QCheck.assume`)**, with zero `QuickAndSlow.aim` tracking.
  - `TypeSafety`: **5 of 16 (31.2%)** programs complete (11 of 16 discarded as having `?`/holes); only **1 of 16 (6.3%)** has labels; **0%** of programs with builtins or edits are stepped.
- **Too-wide or unjustified exceptions:**
  - `Test_LabelSoundness.re:488-489` (`gives_the_same`): `| None => Holds` silently treats an unfinished inner value in `v'` as passing. **Verdict: too wide.**
  - `Test_LabelSoundness.re:1680-1697` (`cast_keeps_type` / `is_of_another_type`): ignores tuple labels completely and returns `false` on any non-Atom/non-Tuple/stuck term. **Verdict: too wide.**
  - `Test_LabelSoundness.re:2789` (`matches_as_checked`): `| (_, None) => Holds` accepts any unfinished result without checking `shows_why`. **Verdict: too wide.**
  - `Test_LabelSoundness.re:639-644` (`known_filling_fault`): substring checks on `"fix ("` and `"type O(t)"` + `"y == "` excuse any other failure on those programs; the `fix` fault has a 5-line repair. **Verdict: not justified (`fix` bug) / too wide (substring filter).**
  - `Test_Statics_Properties.re:234-242` & `:311-319`: two elaboration laws (`qcheck_subexp_synthesis_agrees` and `qcheck_elab_term_ids_in_user_term`) are permanently disabled with `Alcotest.skip()`. **Verdict: stale/too wide** (`Test_Statics_ElabTypes` supersedes the first for expression types, but neither checks `elab_term` id invariants).
  - `Test_Evaluator_Properties.re:30-45`: `Evaluator does not crash` catches and ignores *every* exception from `Statics.mk`. **Verdict: too wide.**

---

## 1. The Approach

### What the area promises (in one sentence)
Statics elaborates every expression and pattern into a well-typed dynamic term whose embedded types need no context, inserting casts and inferring/reordering/lifting tuple labels so that labels survive reordering, partial application, extension, projection, and matching, and runtime casts agree with static typing.

### Properties needed to believe it without reading the code
1. **Elaboration preserves type (local and global):** Every elaborated sub-expression has the type statics recorded for it (`elab_syn_ty`), read independently of statics; no type embedded in an elaborated term names an unresolved alias.
2. **Type safety (progress and preservation):** Complete programs do not get stuck and every step preserves type; programs with `?`/casts end in a value of their type or show why not (failed cast, label hole, or waiting match).
3. **Label preservation across operations:** Reordering, singleton lifting, partial application, tuple extension, dot projection (single tuple and column projection on lists), pattern matching, and label builtins (`project_labels`, `select_labels`, `omit_labels`, `omit_all_labels`, `to_lvs`, `from_lvs`, `group_by_label`) agree between statics and dynamics and preserve labels.
4. **Gradual guarantees for labels:** Making types less precise (`?`) neither introduces static errors nor silently changes a finished value; filling a label hole (`?=`) never changes a finished value.
5. **Cast–statics agreement & idempotence:** A runtime cast from `?` fails if and only if statics rejects a variable of that value's type; consecutive casts equal taking casts one by one and do not grow without bound; `TupleEntry.arrange` is idempotent and maximizes fitting entries.
6. **Error localization:** Label-only errors mark only the offending label(s) (`Test_LabelMarks`, `MisfitAscription`); repeated labels behave as unlabeled entries everywhere.

### Comparison with existing properties
- **Strong independent judges:**
  - `Test_Statics_ElabTypes.type_of` independently re-infers types from elaborated terms without consulting statics expectations (also reused by `Test_TypeSafety`).
  - `Test_Evaluator_Casts` uses `Test_Statics_TypeEquality.reference` and its own `fits` predicate, independent of `Statics` and `Ascriptions`.
  - `Test_LabeledTuple` compares `TupleEntry.arrange` against brute-force enumeration of all permutations, and `line_up_all` against all valid fills of `?`.
  - `Test_LabelSoundness` uses differential judges (`in_part` vs `at_once`, `with_unknowns` vs `without_unknowns`, `with_repeated` vs `without_repeated`, `known` vs `unknown`, `group_by_label` vs `omit_labels`).
- **Asking the code about itself:**
  - `Test_Statics_Properties.check_elaboration_preserves_type` re-runs `Statics.mk` on `elab` and checks `Typ.is_consistent` (weak: `?` is consistent with everything, and a bug shared by user and elab statics passes).
  - `Test_LabelSoundness.soundness` reads `synthesized_type` from `Statics` itself, though it checks the evaluated value against `has_type`.
  - `Test_Elaboration` (`does_not_crash`) only checks non-raising.
- **Missing properties:**
  - No property test for **`from_lvs` / `to_lvs` round-trip or duplicate-label/type soundness**.
  - No property test for **column projection on lists of labeled tuples** (`xs.a` preservation/soundness/precision).
  - No property test for **`MisfitAscription`** (unexpected labels in ascribed types marked on the label, not duplicated on the ascription, and consistent with `Typ.meet`).
  - No property test for **labeled constructor partial applications** (`C(b=2, _)(a=1)` vs `C(a=1, b=2)`).
  - No property test for **`LabeledTuple.extension` / `TupleEntry.extension` invariants** (idempotence, right-wins, no duplicate labels, order preservation, `extension_may_collide` vs all fills).
  - No property test for **singleton lifting of patterns** (only expressions and a single pattern template in `Test_LabeledLiteral`).
  - No property test for **`LabeledTupleHelpers.derive_label_inference_info`** (that `reordered` and `introduced_labels` match actual elaboration).
- **Overlapping / redundant properties:**
  - `Test_Statics_Properties.elaboration_laws` (`Typ.is_consistent` via re-running `Statics.mk`) is strictly weaker than `Test_Statics_ElabTypes` on the forms `ElabTypes` covers, though `Statics_Properties` runs on `Programs.arb` and `QCheck_Util.arb_exp` (wider syntax).

---

## 2. The Inputs (Measured)

Measured at seed 42 with `HAZEL_LAW_PART=0/5` (exact 1/5 sample of the slow runs).

### `Test_LabelSoundness` (38 laws)

| Law | Tried (1/5) | Reached | Discard (`SaysNothing`) | Quick draws | Expected quick hits |
|---|---:|---:|---:|---:|---:|
| Polymorphic fn on tuples: precision (`raw_poly`) | 32 | 1 | **96.9%** | 4 | **~0.1** |
| Tuple with type unknown (`ascription`) | 64 | 9 | **85.9%** | 8 | **~1.1** |
| Function lifted into label: soundness | 24 | 4 | **83.3%** | 4 | **~0.7** |
| Program with some types unknown (`raw_program`) | 64 | 11 | **82.8%** | 8 | **~1.4** |
| Filling label holes (`program_with_hole`) | 48 | 12 | **75.0%** | 6 | **~1.5** |
| Branches with different labels: precision | 32 | 8 | **75.0%** | 4 | **~1.0** |
| `group_by_label` row vs `omit_labels` | 40 | 11 | **72.5%** | 5 | **~1.4** |
| Tuple taken apart: precision (`raw_binding`) | 64 | 20 | **68.8%** | 8 | **~2.5** |
| Polymorphic fn on tuples: soundness | 32 | 11 | **65.6%** | 4 | **~1.4** |
| Program without marks: soundness | 80 | 31 | **61.2%** | 10 | **~3.9** |
| Plainness on `QCheck_Util.arb_exp` | 24 | 9 | **62.5%** | 4 | **~1.5** |
| Tuple taken apart: soundness | 80 | 33 | **58.8%** | 10 | **~4.1** |
| Partial app without labels (`same_without_labels`) | 120 | 52 | **56.7%** | 15 | **~6.5** |
| Repeated labels say no more than none | 160 | 71 | **55.6%** | 20 | **~8.9** |
| Label builtin type leaves no label open | 40 | 18 | **55.0%** | 5 | **~2.3** |
| Label builtin: precision (`used`) | 64 | 29 | **54.7%** | 8 | **~3.6** |
| Value lifted into label: precision | 80 | 38 | **52.5%** | 10 | **~4.8** |
| Coverage for list of tuples | 63 | 31 | **50.8%** | 7 | **~3.4** |
| Label builtin: soundness (`used`) | 80 | 41 | **48.8%** | 10 | **~5.1** |
| Value lifted into label: soundness | 80 | 46 | **42.5%** | 10 | **~5.8** |
| Filling label holes in sums (`sums_with_hole`) | 80 | 46 | **42.5%** | 4 | **~2.3** |
| Parameterized families (`with_families`) | 64 | 39 | **39.1%** | 8 | **~4.9** |
| Coverage (`arms`) | 40 | 26 | **35.0%** | 5 | **~3.3** |
| Cast chain (`cast_keeps_type`) | 81 | 53 | **34.6%** | 3 | **~2.0** |
| Named by type: precision (`raw_named_by_type`) | 32 | 22 | **31.2%** | 4 | **~2.8** |
| Cast of unknown vs checked | 120 | 89 | **25.8%** | 15 | **~11.1** |
| Branches with different labels: soundness | 32 | 26 | **18.8%** | 4 | **~3.3** |
| Partial app: precision (`raw_partial_application`) | 24 | 20 | **16.7%** | 4 | **~3.3** |
| Builtin partial app: soundness | 12 | 10 | **16.7%** | 4 | **~3.3** |
| Match of unknown vs checked | 120 | 109 | **9.2%** | 15 | **~13.6** |
| Partial app through unknown | 120 | 111 | **7.5%** | 15 | **~13.9** |
| Repeated label marks order-invariant | 160 | 160 | 0.0% | 20 | 20.0 |
| Constructor under label (`under_label`) | 160 | 160 | 0.0% | 8 | 8.0 |
| Function lifted: precision | 40 | 40 | 0.0% | 5 | 5.0 |
| Partial app: in part vs at once | 120 | 120 | 0.0% | 15 | 15.0 |
| Partial app: directly vs by name | 120 | 120 | 0.0% | 15 | 15.0 |
| Case takes first rule with labels | 40 | 40 | 0.0% | 5 | 5.0 |
| Plainness (`plain_program`) | 32 | 32 | 0.0% | 4 | 4.0 |

### Other area laws (measured at `HAZEL_LAW_PART=0/5`, seed 42)
- **`Evaluator.Casts`** (`a value cast from type to type`): 600 accepted out of **3,321 drawn (~81.9% discarded by `QCheck.assume`)**, no aims.
- **`TypeSafety`** (`Progress and preservation for complete programs`): 16 programs drawn; **5 (31.2%) compared**, **11 (68.8%) skipped** (`with an unknown type or a hole`), only **2 (12.5%) stepped to the end**, **1 (6.3%) with labels**, **0** with empty case; of 320 edited programs, **60 (18.8%) compared**, 184 had static errors, 76 had `?`/holes.
- **`LabeledLiteral`** (3 laws): 60/60 (100%) run; however `accepted_by_name` (`:210`) silently returns `true` whenever `entries = [(label=, _)]` (~8% of draws).
- **`Statics.ElabTypes`** (2 laws): no `QCheck.assume` (100% run), **but** `type_of` silently returns `None` (skipping comparison) on `DeferredAp` with a labeled deferral (`takes_two_ways`), custom-statics builtins, free names/constructors, `Module`/`ModuleExp`, `LabelLit`, `Deferral`, `ProofObject`.

### Forms never or barely drawn across generators
1. `from_lvs` and `to_lvs` — 0 draws in any property generator.
2. List-of-tuples dot projection (`xs.a`) — 0 draws in `LabelSoundness`, `ElabTypes`, `Evaluator.Casts`; 1 fixed template in `Programs.re`.
3. Labeled constructor partial applications (`C(b=2, _)(a=1)`) — 0 draws in any generator.
4. Partial applications of `select_labels`, `project_labels`, `to_lvs`, `from_lvs`, `group_by_label` — 0 draws (`builtin_partial_application` only draws `omit_all_labels` and `omit_labels`).
5. `MisfitAscription` (mismatched ascribed types containing tuple labels) — 0 draws in any property test.
6. `Typ.ProdExtension` and `Typ.ProdProjection` — 0 draws except `(? : T.y)` in `program_with_repeated`.
7. Deeply nested labeled tuples (`(a=(b=1, c=2), d=3)`) — `LabelSoundness` `entries` is flat over `1`/`true`.
8. Recursive labeled tuples with >1 field — 0 draws in `LabelSoundness` and `TypeSafety`.
9. Singleton pattern lifting — avoided by `pattern_near` (`[""]` becomes `(_=p0)`).
10. Higher-order labeled arrow casts (`(a=Int) -> (b=Int)` cast through `?` to `(c=Int) -> (d=Int)`) — 0 draws in `LabelSoundness`.

---

## 3. The Holes (Planned Planted Mistakes — To Be Run Next)

24 realistic mistakes selected across the area before planting (to be tested in one env-switched build via `HAZEL_MUTANT=1..24`, at 1 seed first on targeted suites with `-e`, then survivors at 2 more seeds + full quick suite):

1. `M1` (`LabeledTuple.re:extension`): drop `None` entries from `e2_entries`.
2. `M2` (`TupleEntry.re:line_up_all`): omit `may_share_label` check (treat label-hole collision as `Fit`).
3. `M3` (`TupleEntry.re:arrange`): omit `without_repeated` on `place_claims`.
4. `M4` (`TupleEntry.re:close_type_if`): return `entry` unchanged (never close `?` to `(?)`).
5. `M5` (`TupleEntry.re:drop_explicit_nonlabel`): drop `_=` on singleton tuples too.
6. `M6` (`LabeledTupleHelpers.re:derive_label_inference_info`): always return `reordered = false`.
7. `M7` (`LabeledTupleStaticsHelpers.re:sole_labeled_field`): use `weak_head_normalize` instead of `MatchedTyp.head` (do not unroll recursive types).
8. `M8` (`LabeledTupleStaticsHelpers.re:asks_for_labels`): return `false` on `List(ty)` (forget to recurse under `List`).
9. `M9` (`LabeledTupleStaticsHelpers.re:partial_application`): omit sorting `left` by deferral number.
10. `M10` (`LabeledTupleStaticsHelpers.re:ascribe_partial_application`): omit the `own` cast (`let own = []`).
11. `M11` (`LabeledTupleStaticsHelpers.re:match_entries`): skip the `List.filter(!unexpected)` recovery pass.
12. `M12` (`MisfitAscription.re:misfits`): remove `| (Prod(anns), _) => labels_misfit(anns)`.
13. `M13` (`StaticsBase.re:ascribe_parts`): drop `&& fits(Prod(...), ty)` check on `Tuple(es)` (push casts element-wise ignoring labels).
14. `M14` (`StaticsBase.re:cast_param`): return `p` unchanged (skip parameter cast).
15. `M15` (`Statics.re:Tuple`): set `labels_known = true` unconditionally (insert inferred labels beside `?=` holes).
16. `M16` (`Statics.re:Dot`): omit inner `MatchedTyp.head` in `whnf_dot` for `List(inner)`.
17. `M17` (`Ascriptions.re:transition`, `Tuple`/`Prod`): drop `in_order_of_names` fallback on `Misfit`.
18. `M18` (`Ascriptions.re:transition`, singleton lift): drop `is_value_of_field` check on `Tuple([entry])`.
19. `M19` (`Ascriptions.re:cast_to_labels`): return `None` always.
20. `M20` (`Ascriptions.re:add_cast`): ignore `may_lift` in `without_middle`.
21. `M21` (`PatternMatch.re:match_pattern`, `Tuple`): drop `by_name` (`in_order_of_names`) case on `Misfit`.
22. `M22` (`BuiltinsTupleOperations.re:omit_labels`): skip the unknown-label wait guard.
23. `M23` (`CustomStatics.re:to_lvs_statics`): omit `~casts` on `to_lvs`.
24. `M24` (`Statics.re:uexp_to_info_map`): drop `when has_branch_of_unknown_type` guard before `lift_into_singleton`.

*(Results table will be filled in after running the mutation sweep.)*

---

## 4. The Exceptions

| Location | Text / Condition | Excuses (measured / scope) | What else it excuses | User judgment | Repair needed | Verdict |
|---|---|---|---|---|---|---|
| `Test_LabelSoundness.re:366` | `stops && stops_at_a_pattern(result)` (`let t : (a=Int, ?) = (a=1, c=2) in let (a=_, b=x : Int) = t in x`) | Enabled on 4 soundness + 4 precision laws | Any stuck `let`/`match`/`fun` application on a finished value in those laws, even if a cast *should* have been inserted | Tolerable (documented design: open `?` does not insert a cast) | None unless pattern casts are added | **Justified** (narrow: check that scrutinee's type had an open entry) |
| `Test_LabelSoundness.re:488-489` | `gives_the_same`: `\| None \| Some(true) => Holds` | All callers of `gives_the_same` | If `v'` is stuck inside a matching tuple/ctor constructor, `same_value` returns `None` and is counted as `Holds`! | Wrong | Treat `None` as `Fails` (only `Some(true)` holds) | **Too wide** |
| `Test_LabelSoundness.re:546-547` | `parse_failed` (`Mark.TypParseFailure`) => `SaysNothing` | `precision`, `same_in_families` | Parser bug on long generated types; hides nothing about types | Tolerable | Fix parser or shorten generated types | **Justified** |
| `Test_LabelSoundness.re:639-644` | `known_filling_fault`: substring `"fix ("` with `shows_why`, or `"type O(t)"` + `"y == "` with `BinOp(Equals)` | `filling` and `sums_with_hole` | Any other filling failure on any `fix` program or `type O(t)` equality program | Wrong (breaks hole-filling monotonicity) | Fix `StaticsBase.refined_by_binder` (5 lines) for `fix`; fix `DHExp.comparable`/`poly_equal` on stuck `Asc` for `O(t)` | **Not justified** (`fix`), **Too wide** (substring match) |
| `Test_LabelSoundness.re:1680-1697` | `is_of_another_type` in `cast_keeps_type` | `cast_chain` (400 slow / 3 quick) | Ignores tuple labels completely; ignores non-Atom/non-Tuple/stuck values | Wrong if a cast returns wrong label | Check tuple labels via `TupleEntry.line_up` | **Too wide** |
| `Test_LabelSoundness.re:2709-2715` | `cast_of_unknown` pre-reorders `known` to `tys` order | Fully-named reordered tuples in `cast_of_unknown` | Excuses only the documented Casts exception (`((a=1,b=2):?):(b=Int,a=Int)` reorders by names) | Right / Tolerable | None (design rule) | **Justified** |
| `Test_LabelSoundness.re:2789` | `matches_as_checked`: `\| (_, None) => Holds` | `match_of_unknown` (600 slow) | Silently passes if matching on unknown gets stuck without showing why | Wrong if match silently sticks where it should match or fail | Check `shows_why` or that pattern waits on unknown/ambiguous order | **Too wide** |
| `Test_LabeledLiteral.re:210` | `\| [(l, _)] when String.equal(l, label ++ "=") => true` | ~8% of `accepted_by_name` draws | Hides the mismatch where `let x = (a=1) in let y : (a=(a=Int)) = x in y` is a static error while `(a=1) : (a=(a=Int))` and `(x : ?) : (a=(a=Int))` succeed | Questionable (design question) | Decide whether statics lifts `x : (a=Int)` at `(a=(a=Int))` or runtime rejects it | **Design question** |
| `Test_Statics_ElabTypes.re:453-456` | `takes_two_ways ? None : Some(...)` in `type_of` | Every `DeferredAp` with a labeled deferral | Skips checking `elab_syn_ty` of labeled partial applications! | Wrong (hides bugs in `partial_application`) | Compute `Arrow(ty_in, out)` for labeled deferrals too (or check `ascribe_partial_application` cast) | **Too wide** |
| `Test_Statics_ElabTypes.re:580-588` | `is_lifted_under_poly` (`known_fault`) | `let v : (poly p -> (x=Int)) = 1 in v` | Any poly-of-singleton-tuple where `type_of` gives inner value type | Wrong | Fix `Statics.uexp_to_info_map` `wrap_exp` interaction with `lift_into_singleton` | **Not justified** (known fault) |
| `Test_Statics_Properties.re:234-242` & `:311-319` | `Alcotest.skip()` on `qcheck_subexp_synthesis_agrees` and `qcheck_elab_term_ids_in_user_term` | 100% skipped | Dead tests in quick suite | Wrong to keep dead skips | Remove or narrow/fix | **Not justified** |
| `Test_TypeSafety.re:378-467` | `has_known_fault` (3 module bugs) | 0/16 in our sample (`own_label=false`) | Module bugs (out of scope — left alone per brief) | Tolerable (out of scope) | Handled by #3705 | **Justified** (out of scope) |
| `Test_TypeSafety.re:538` | Skips stepping if `free_vars(elab) != []` | Every program using any builtin | Any stepper preservation/progress bug involving builtins (`fst`, `snd`, `map`, tuple ops) | Tolerable for unelaborated Hazel library bodies, too wide for OCaml builtins | Only skip Hazel-defined library functions, not OCaml builtins | **Too wide** |
| `Test_Evaluator_Properties.re:40-44` | `Evaluator does not crash` catches all exceptions from `Statics.mk` | Every `Statics.mk` crash in 10,000 draws | Silently hides crashes in `Statics` / elaboration! | Wrong | Fail on `Statics.mk` exceptions (except `Stack_overflow` if tracked) | **Too wide** |
| `Test_Evaluator_Casts.re:574-575, 700` | `QCheck.assume` on errors, `has_implicit_typfun`, `None` | ~82% of all draws | Wastes 82% of draws; no `aim` checks that non-trivial casts (`Rebuilt`, `Applied`, `Tuple`) are actually reached | Tolerable logic, unmeasured inputs | Add `QuickAndSlow.aim`s and reduce invalid draws | **Too wide** (unmeasured) |

---

## 5. Function-by-Function Inventory

### `src/language/term/LabeledTuple.re`
- `equal_label` (`:6`): string equality on labels. Callers: `TupleEntry`, `PatternMatch`, `Statics`. Covered by all tuple tests.
- `get_duplicate_labels_base` (`:10-24`): returns duplicate labels in order of second occurrence (fast-path for 0, 1, 2; `Hashtbl` for 3+). Callers: `TupleEntry.is_repeated_name`. Covered by unit tests (`Test_LabeledTuple.re:596-625`) and `LabelSoundness` repeated-label laws.
- `find_label` (`:26-31`): finds first entry whose extractor matches `label`. Callers: `TupleEntry.find`, `Typ.lookup_entry`. Covered by projection/unboxing tests.
- `extension` (`:46-101`): merges `e1_entries` and `e2_entries`, keeping `e1` order, right-winning on matching labels, appending new labels and `None` entries from `e2`. Callers: `TupleEntry.extension`. **Fault found:** fails to deduplicate repeated labels in `e2_entries` not present in `e1_entries`; only 1 unit test (`Test_LabeledTuple.re:575`).

### `src/language/term/Label.re`
- `name` (`:22-28`): `Some(s)` for `Label(s)`, `None` otherwise. Callers: `TupleEntry`, `Statics`. Covered by tuple/label tests.
- `status` (`:38-44`): `Named` / `NoLabel` (`ExplicitNonlabel`) / `UnknownLabel` (`EmptyHole | Invalid | MultiHole`). Callers: `TupleEntry`, `Test_Elaboration`. Covered by `Test_TupleEntry`, `Test_LabelSoundness`.
- `for_type` (`:48-53`): turns malformed labels (`Invalid`, `MultiHole`) into `EmptyHole` for types. Callers: `Statics` (`Tuple` exp & pat). Covered by `Test_Statics_Tuples`, `Test_LabelMarks`.
- `equal` (`:57-66`): structural equality ignoring `MultiHole` payloads. Callers: `TupleEntry.line_up_all` (`is_shared_hole`). Covered by `Test_LabelSoundness` (`sums_with_hole`).
- `hole`, `cls_of_term`, `show_cls` (`:68-93`): constructors/display. Covered by `Test_LabelMarks`.

### `src/language/term/TupleEntry.re`
- `value`, `map`, `with_values`, `with_slot`, `known_label_name`, `get_label`, `label_status`, `label_unknown`, `is_explicit_nonlabel`, `unlabeled_value`, `inferred_label`, `labeled`, `with_inferred_label`, `find`, `eq_ids`, `value_at_eq`, `value_at_label`: basic entry accessors/constructors. Callers: `Statics`, `Typ`, `Transition`, `Unboxing`, `PatternMatch`, `Ascriptions`, `BuiltinsTupleOperations`, `LabelOperations`. Covered across unit/PBT tests.
- `drop_explicit_nonlabel` (`:51-64`): strips `_=` on tuples of length >= 2, keeps on singletons. Callers: `Transition.re:1375`, `Typ.drop_explicit_nonlabel`. **Fault (caller interaction):** `Transition` strips `_=` from `EmptyHole` entries (`(_=?, ())` -> `(?, ())`), changing static type from closed to open.
- `claim`, `term_claim`, `value_claim`, `type_unknown`, `type_claim`, `both_or_neither_open`, `close_type_if`, `type_is_closed`, `close_types_as`, `map_types` (`:70-260`): open vs closed label claim tracking (`?` open, `(?)` closed). Callers: `Typ`, `Statics`, `Ascriptions`, `PatternMatch`. Covered by `Test_LabelSoundness` (plainness, soundness, precision) and `Test_LabeledTuple`.
- `is_one_of`, `is_repeated_name`, `has_repeated_label`, `take_repeated_labels`, `without_repeated_labels`, `without_repeated` (`:209-272`): repeated-label detection and stripping. Callers: `Statics`, `MisfitAscription`, `LabelOperations`, `Typ`, `TupleEntry.arrange`. Covered by `LabelSoundness` repeated-label laws.
- `line_up`, `may_line_up`, `may_share_label`, `line_up_all` (`:166-195, 278-375`): single-entry and whole-tuple label compatibility (`Fit`, `MayFit`, `Misfit`) with `~shared_holes` and duplicate-label collision detection. Callers: `Typ`, `Ascriptions`, `PatternMatch`, `Statics`, `StaticsBase`. Exhaustively tested up to size 3 in `Test_LabeledTuple.re:418-485`.
- `arrange` (`:393-520`): reorders entries to match places, staying put if `Fit`/`MayFit`, naming matches first, then Hall's-theorem greedy fill minimizing misfits. Callers: `MatchedTyp.prod_strict`, `Typ.align_entries`, `PatternMatch`, `StaticsBase.refine_entries`. Exhaustively tested up to size 3 + 20,000 random QCheck tests (size 2-9) in `Test_LabeledTuple.re`.
- `in_order_of_names` (`:522-544`): strict permutation only when all places and entries have unique matching names. Callers: `Ascriptions`, `PatternMatch`. Covered by `Test_LabeledTuple` (`arranged_again`), `Test_PatternMatch`, `Test_LabelSoundness`.
- `labels_agree` (`:546-551`): `line_up` on `value_claim`s. Callers: `DHExp.comparable`, `DHExp.poly_equal`, `Test_LabelSoundness`. Covered by `Test_TupleEntry`, `Test_LabelSoundness`.
- `extension`, `extension_may_collide` (`:622-643`): tuple entry extension and hole-collision guard. Callers: `Transition.re:1395`, `Typ.product_extension`. Covered by `Test_TupleEntry`, `Test_Evaluator_Labeled_Tuple`, `Test_LabelSoundness`. **Gap:** no PBT for `extension_may_collide` vs all fills.

### `src/language/statics/LabeledTupleHelpers.re`
- `derive_label_inference_info` (`:3-25`): computes `Info.MultiLabelInference({ reordered, introduced_labels })` from `original_labels` and `new_labels`. Callers: `Statics.re:1933, 4751`. **Gap:** no PBT checks `reordered` (only `Test_Statics_Tuples` unit tests and `LabelSoundness` repeated-label diff check).

### `src/language/statics/LabeledTupleStaticsHelpers.re`
- `count_distinct` (`:6-11`): count of entries collapsing duplicate label names. Callers: `Statics`, `MisfitAscription`. Covered by `LabelSoundness` repeated-label tests.
- `check_label` (`:28-46`): returns `[InvalidLabel]` or `[DuplicateLabel]` (at most one). Callers: `Statics.entry_label_to_info_map`, `MisfitAscription`, `match_entries`, `refused_pattern`. Covered by `Test_LabelMarks`, `LabelSoundness`.
- `product_labels`, `labels_of_ana`, `expected_labels_of_ana` (`:50-85, 480-496`): extracts expected labels from `ana`, returning `None` when open entries can absorb unexpected labels. Callers: `Statics`, `MisfitAscription`. Covered by `Test_LabelMarks`, `Test_Statics_Tuples`.
- `asks_for_labels` (`:90-152`): memoized walk checking whether `ana` constrains any tuple entry's label (under `Prod`, `List`, `Arrow`, `Rec`, `Poly`, `TypAbs`, `Sum`, `TypParamAp`, `ProdProjection`, `TypTuple`). Callers: `Statics.re:3947` (`cast_unknown`), `ascribe_partial_application`, `Ascriptions.cast_to_labels`. Covered by `Test_LabelSoundness` unit tests (`:3933-3950, 4294-4311`).
- `is_no_tuple`, `sole_value_type` (`:156-217`): classifies non-tuple types and extracts inner expected type for single-entry error recovery. Callers: `expected_labels_of_ana`, `mislabels_sole_field`, `match_entries`, `Ascriptions.is_value_of_field`.
- `sole_labeled_field` (`:227-263`): detects single-labeled-field product type (unrolling recursive types, rejecting infinite-label-only cycles after `max_unrollings=16`). Callers: `Statics.re:3900, 4952`, `labels_missing_around`, `Ascriptions.is_lifted_at`. Covered by `Test_Statics_RecursiveLabels`, `Test_Evaluator_Labeled_Tuple`, `Test_LabelSoundness`.
- `mislabels_sole_field` (`:269-271`): detects `(a=1)` against `(b=Int)` (wrong label vs missing outer label). Callers: `Statics.re:3924, 4970`. Covered by `Test_LabeledLiteral`, `Test_LabelMarks`.
- `value_positions`, `literal_entries`, `with_own_labels`, `labeled_literal`, `labeled_pattern`, `is_module_literal`, `gives_labeled_literal`, `labels_missing_around` (`:275-472`): determines which literals/patterns are refused rather than silently lifted, and computes missing outer labels. Callers: `Statics.re`, `CustomStatics.re`. Covered by `Test_LabeledLiteral` (3 laws + unit tests).
- `is_constructed_exp`, `is_constructed_pat` (`:387-452`): detects constructors/constructor applications so they lift into singleton labels even when synthesizing `?`. Callers: `Statics.re:3916, 4962`. Covered by `Test_LabelSoundness` (`under_label` law).
- `type_of_unlabeled` (`:454-460`): closes unlabeled entry type unless value is `EmptyHole`. Callers: `Statics.re:1807`, `CustomStatics.re:263, 799`. Covered by `Test_LabelSoundness`.
- `shape_mismatch_message`, `hidden_label_message`, `repeats_explain_misfit` (`:508-837`): error message helpers and mismatch suppression for repeated labels. Callers: `ErrorPrint`, `Statics`, `MisfitAscription`. Covered by `Test_Statics_Tuples` (`ShapeMessages`), `Test_LabelSoundness`.
- `partial_application`, `ascribe_partial_application` (`:859-951`): aligns partial-app arguments/deferrals with function fields, computes `left` and `takes` types, and inserts casts for partial applications. Callers: `Statics.re:2594, 2706`, `CustomStatics.re:809, 868`. Covered by `Test_LabelSoundness` (`two_ways`, 4 laws). **Gap:** `Test_Statics_ElabTypes` skips labeled deferrals.
- `match_entries` (`:967-1089`): matches tuple entries against `ana` with recovery for unexpected labels and single-entry mislabeling. Callers: `Statics.re:1770, 4607`, `MisfitAscription.re:246`. Covered by `Test_LabelMarks`, `Test_Statics_Tuples`, `Test_LabelSoundness`.
- `apply_inferred_label_exp`, `apply_inferred_label_pat` (`:1092-1122`): stores `inferred_label` in info map. Callers: `Statics.re:1792, 4632`. Covered by `Test_Statics_Tuples` (`InferredLabels`), `Test_LabelSoundness` (`repeated_say_nothing`).

### `src/language/statics/MisfitAscription.re`
- `misfits` (`:35-311`), `mark` (`:313-350`): localizes ascription mismatches into written type subparts and unexpected tuple labels. Callers: `Statics.re:1158` (`Exp.Asc`), `Statics.re:4935` (`Pat.Asc`). **Gap:** unit tests only (`Test_LabelMarks` "Label Marks: Types"), zero property tests!

### `src/language/statics/StaticsBase.re` (elaboration & cast functions)
- `embedded_typ` (`:1159`): normalizes types to alias-free form for elaborated terms. Covered by `Test_Elaboration` (`no_alias_in_any_elaboration`, `EmbeddedTypes`).
- `cast_unless_equal`, `ascribe`, `ascribe_parts`, `ascribe_argument`, `ascribe_element`, `ascribe_argument_of`, `ascribe_constructor`, `ascribe_pat`, `casts_to`, `cast_param`, `without_idle_types`, `ascribe_branch`, `with_casts`, `add_cast`, `fixpoint`, `is_inserted`, `inserted_ascription`, `without_inserted_casts`, `without_inserted_ascription` (`:1169-1455`): cast insertion and stripping during elaboration. Callers: `Statics.re`, `CustomStatics.re`, `LabeledTupleStaticsHelpers.re`. Covered by `Test_Statics_ElabTypes`, `Test_Elaboration`, `Test_Evaluator_ListTypes`, `Test_Evaluator_Casts`.
- `binder_typ`, `refined_by_binder`, `refined_where_consistent` (`:651-1010`): binder typing for recursive `let` and `fix`. Callers: `Statics.re:3284, 3428`. **Fault found:** `refined_by_binder` (`:879-885`) drops `?=` and `_=` labels on tuple patterns in `fix` binders.

### `src/language/statics/Statics.re` (elaboration & labeled tuple rules)
- `uexp_to_info_map` (`:620-711`): `ImplicitQuantification.wrap_exp` wrapper. **Known fault:** `let v : (poly p -> (x=Int)) = 1 in v` (`Test_Statics_ElabTypes.re:1725`).
- `add` (`:729-858`): settles `elab_syn_ty`, inserts casts on mismatch or `refined_by_ana`, records `program`. Covered by `Test_Statics_ElabTypes`, `Test_Evaluator_ProgramEntries`.
- `lift_into_singleton`, `refused_literal` (`:920-1044`) and end-of-`uexp_to_info_map_core` (`:3897-3950`), plus `upat` `lift_into_singleton`, `refused_pattern` (`:4170-4278`) and `:4947-4996`: singleton lifting and literal/pattern refusal. Covered by `Test_LabeledLiteral`, `Test_LabelSoundness`.
- `Asc` (`:1135-1168`, pat `:4900-4945`), `ListLit` (`:1264-1356`), `Cons` (`:1357-1402`), `ListConcat` (`:1403-1482`), `TupleExtension` (`:1709-1756`), `Tuple` (`:1758-1940`, pat `:4596-4760`), `Dot` (`:1977-2104`), `Ap` (`:2277-2435`), `TypAp` (`:2436-2498`), `DeferredAp` (`:2499-2750`), `Fun` (`:2751-2800`), `Let` (`:2890-3355`), `FixF` (`:3422-3447`), `If` (`:3448-3475`), `Match` (`:3476-3580`), `cast_unknown` (`:3873-3895`), `entry_label_to_info_map` / `label_to_info_map` (`:6544-6640`).

### `src/language/statics/CustomStatics.re`, `src/language/builtins/LabelOperations.re`, `src/language/builtins/BuiltinsTupleOperations.re`
- `CustomStatics`: `project_labels_statics`, `select_labels_statics`, `omit_labels_statics`, `group_by_label_statics`, `to_lvs_statics`, `omit_all_labels_statics`, `custom_statics_deferred_ap`, `custom_statics_ap`. Covered by `Test_Statics_BuiltinsTupleOperations` (unit tests) and `Test_LabelSoundness` (all except `to_lvs` and partial apps of `select`/`project`/`group_by_label`/`to_lvs`).
- `LabelOperations`: `project`, `select`, `omit`, `omit_all`, `rest`, `value`, `type_`. Shared single source of truth between statics and dynamics for label ops.
- `BuiltinsTupleOperations`: `tuple_and_labels`, `without_field`, runtime `imp` for `group_by_label`, `to_lvs`, `from_lvs`, `project_labels`, `select_labels`, `omit_labels`, `omit_all_labels`. **Fault found:** `from_lvs` (`:196`) does not strip repeated labels (`TupleEntry.without_repeated_labels`).

### `src/language/dynamics/transition/Ascriptions.re`, `Unboxing.re`, `PatternMatch.re`, `Transition.re`, `DHExp.re`
- `Ascriptions`: `with_variables`, `meet_for_good`, `says_all`, `unroll`, `unrolled_consistent`, `by_hashes`, `is_nullary`, `cast_function`, `binders_for_cast`, `cast_constructor`, `is_cast_callable`, `parts_of_value`, `is_function`, `says_nothing_new`, `is_value_of_field`, `is_finished`, `is_lifted_at`, `may_lift`, `has_label_hole`, `holds_list`, `overrides`, `refinement`, `consistent_by_hash`, `as_one_cast`, `leaves_as_is`, `add_cast`, `add_cast_exp`, `add_cast_pat`, `has_failed`, `back_to`, `cast_on`, `has_type`, `transition`, `transition_multiple`, `cast`, `cast_elements`, `cast_to_labels`. Covered by `Test_Ascriptions`, `Test_Evaluator_Casts`, `Test_Evaluator_ListTypes`, `Test_LabelSoundness`. **Doubtful:** `BinOp`/`UnOp` arms (`:1002, 1008, 1020`) use `Ctx.empty` instead of `with_variables([t])`.
- `Unboxing.unbox` (`:75-254`): GADT unboxing for `Label`, `Tuple(n)`, `TupleEntriesN(n)`, `TupleEntries`, `TupleElementPivot(l)`, `LabeledTupleProjection(l)`, `ListLit`, `ListLitn`, `Cons`, `Sum*`, `Fun`, `TypFun`. Covered by `Test_Unboxing`, `Test_TupleEntry`, `Test_LabelSoundness`.
- `PatternMatch.match_pattern` (`:24-127`): tuple matching with `line_up_all`, `in_order_of_names`, `arrange` wait-check, singleton unlabeled wait-check, `Asc` pattern cast. Covered by `Test_PatternMatch`, `Test_LabelSoundness`.
- `Transition` tuple/label/cast rules: `DeferredAp` (`:946-961`), `Ap` (`apply_deferred`, `let.show_labels`, `cast_function`, `:962-1155`), `Dot` (`Entries` & `Elements` column projection, `:1300-1357`), `Tuple` (`drop_explicit_nonlabel`, `:1358-1388`), `TupleExtension` (`extension_may_collide`, `:1389-1416`), `Asc` (`:1491-1522`). **Fault:** `Tuple` drops `_=` on `EmptyHole` (`(_=?, ())`).
- `DHExp.comparable` / `poly_equal` (`:300-502`): tuple label agreement check before values; constructor sum meet with `~labels_known=true`. **Known fault:** unconditionally strips `Asc` (`:338, 436`), bypassing stuck casts on label holes.
