# Elaboration, Labeled Tuples, Inserted Labels, and Casts: Test Survey

Base commit: `862454e091` (`origin/dev`). Branch: `finish/tests-elaboration`. Scope: `Statics` elaboration rules, `StaticsBase`, `LabeledTuple`, `Label`, `TupleEntry`, `LabeledTupleHelpers`, `LabeledTupleStaticsHelpers`, `MisfitAscription`, `CustomStatics`, `LabelOperations`, `BuiltinsTupleOperations`, `Ascriptions`, `Unboxing`, `PatternMatch`, and `Transition`/`DHExp` tuple, projection, partial application, and cast rules.

Status: **Final report.** Every measurement, mutant run, repair check, and doubtful program below is marked **(tried)** or **(read)**.

---

## Page for the Maintainer

### Real faults and design questions (worst first)

1. **`from_lvs` built tuples with duplicate labels — REPAIRED in `338d779034` (tried).**
   - Program: `from_lvs([(label="a", value=1), (label="a", value=2)])`
   - On `862454e091`: no static error; evaluates to `(a=1, a=2)`. Projecting `.a` gets stuck at `(a=1, a=2).a`; extending `(from_lvs([(label="a", value=1)]) ... from_lvs([(label="c", value=10), (label="c", value=20)]))` gives `(a=1, c=10, c=20)`.
   - Rule questioned: a well-formed tuple value never has duplicate labels (`TupleEntry.without_repeated_labels` is enforced in `Statics` and `LabelOperations.value`, while `from_lvs` rejects malformed entries by returning `None`). `BuiltinsTupleOperations.re:196` called `Exp.to_tuple(tuple_entries)` directly.
   - Repair (`338d779034`): `from_lvs` checks `List.exists(tuple_entries, ~f=TupleEntry.has_repeated_label(tuple_entries))` and returns `None` (leaving the call indeterminate), matching its handling of non-string labels. Regression test + property law in `b0e91cf221` (failed on `862454e091`, passes after repair).

2. **`LabeledTuple.extension` duplicated repeated labels in `e2` when absent from `e1` — REPAIRED in `dde3ea5427` (tried).**
   - Input: `LabeledTuple.extension([(Some("a"), 1)], [(Some("c"), 10), (Some("c"), 20)])`
   - On `862454e091`: returns `[(Some("a"), 1), (Some("c"), 10), (Some("c"), 20)]`. The only existing test (`Test_LabeledTuple.re:575`) repeated `"a"`, which was already in `e1`.
   - Rule questioned: tuple extension is last-binding-wins per label and must not introduce duplicate labels.
   - Repair (`dde3ea5427`): track `seen` labels initialized from `e1_labels` and emit each new label from `e2` once with its last value from `e2_map` (`O((|e1|+|e2|) log(|e1|+|e2|))`). Regression law in `b0e91cf221` (failed on `862454e091`, passes after repair).

3. **`StaticsBase.refined_by_binder` drops `?=` in `fix` tuple binders — NOT REPAIRED, intentional design conflict (tried).**
   - Program: `let x : (b=?, ?) = fix (p0, ?=p1) -> ((b=true, true) : ?) in ((a=1) ... x).b`
   - On `862454e091`: evaluates to `true`, while filling `?=` with `a=` stops at `((a=1) ... ((b=true, true):(b=?, a=?))).b` (breaking hole-filling monotonicity, pinned as `filling_fault` at `Test_LabelSoundness.re:4246` and excused via `"fix ("` in `known_filling_fault`).
   - Why not repaired: keeping `Written(_, EmptyHole)` in `StaticsBase.refined_by_binder` (`9c785e4648`, reverted in `8df279cebe`) fixes `Test_LabelSoundness.re:4246` and removes `"fix ("`, **but immediately fails 11 tests in `Evaluator.Fixpoints` (`Test_Evaluator_Fixpoint.re:258-300, 397`)**, whose explicit spec states `/* Labels that are marked or empty are left out wherever ? is expected of the tuple they are in, so the fix has the value of its body as it is written. */` (e.g. `fix (?=x, y) -> (1, 2)` must evaluate to `(1, 2)` and `let p : (?, Int) = fix (?=x, y) -> (1, 2) in let (u, v) = p in u + v` must evaluate to `3`). Resolving this requires a language decision between hole-filling monotonicity on `fix` binders and running `fix` bodies with empty labels under `?`.

4. **Stepping drops `_=` on a hole entry, loosening its static type — NOT REPAIRED, intentional design conflict (tried).**
   - Program: `(_=?, ())`
   - On `862454e091`: evaluates to `(?, ())`. Before the step, `(_=?)` has a closed type taking no label; after the step, `TupleEntry.drop_explicit_nonlabel` removes `_=` from `EmptyHole`, whose unlabeled type is open `?` (pinned as `known_fault` in `Test_Evaluator_Properties.re:368`).
   - Why not repaired: keeping `_=` on `EmptyHole` in `Transition.re` immediately fails `Test_DHExp.re:1207` (`DHExp 42, 43`), whose explicit spec states `/* A tuple with a hole drops _=, stays Indet, and does not step again. */` and asserts `(1, _=?)` prints as `(1, ?)` in the evaluator and `ProbeText`. Resolving this requires a language decision between preservation of closedness on `_=?` and the printed-hole rule in `Test_DHExp`.

5. **Runtime casts lift nested values that statics rejects on variables — NOT REPAIRED, design question (tried).**
   - Programs:
     - `let v = (a=1) in let x : (a=(a=Int)) = v in x` — static error (`Expecting type (a=(a=Int)) but got inconsistent type (a=Int)`), yet evaluates to `(a=(a=1))` and `let v : ? = (a=1) in let x : (a=(a=Int)) = v in x` has no error and gives `(a=(a=1))`.
     - `let v = (1, 2) in (v : ((a=Int), Int))` — static error, yet `((1, 2) : ?) : ((a=Int), Int)` succeeds and gives `((a=1), 2)`.
     - `let v = [1] in (v : [(a=Int)])` — static error, yet `([1] : ?) : [(a=Int)]` succeeds and gives `[(a=1)]`.
   - Rule questioned: `Test_LabelSoundness`'s Casts law states a value of unknown type fits a type iff a variable of its own type does. Statics only lifts at the top level of an expression (`Statics.re:3900`), while `Ascriptions.transition` distributes casts into tuples/lists and lifts each inner element. `Test_LabeledLiteral.re:210` explicitly exempts `[(label=, _)]` in `accepted_by_name`.

6. **`Ascriptions.add_cast` accumulates unbounded lifting casts on `?` — NOT REPAIRED, design question (tried).**
   - Program: `((((((? : (a=?)) : Int) : (a=?)) : Int) : (a=?)) : Int)`
   - On `862454e091`: retains all alternating `(a=?)` casts instead of bounding each type to two casts, contradicting `Ascriptions.re:526` ("no more than two casts to each type"). Discovered when investigating mutant `M20`: `has(t, d)` (`Ascriptions.re:544`) guards `!may_lift(t')` so lifting casts on `?` are never deduplicated.

7. **Other pinned known faults still open in this area (read & tried):**
   - `let v : (poly p -> (x=Int)) = 1 in v` (`Test_Statics_ElabTypes.re:1725`): statics records `poly p -> (x=Int)` for `1` and elaborates to `(x=1):(x=Int)`.
   - `type O(t) = + N + S(t) in let x : O((?=Int, ?, ?)) = S((1, 2, true)) in let u : ? = x in let y : O((?=Int, Int, ?)) = u in (y == S((1, 2, true)))` (`Test_LabelSoundness.re:4250`): `DHExp.comparable` and `DHExp.poly_equal` strip stuck `Asc` wrappers (`DHExp.re:338, 436`), returning `true` while filling `?=` with `a=` gets stuck on `S(a=1, 2, true) == S(1, 2, true)`.
   - `[(), []].x` (`Test_Evaluator_Properties.re:371`): column projection on a list with inconsistent elements steps to `[().x, []]`.
   - `Ascriptions.re:1002, 1008, 1020` (`BinOp`/`UnOp` arms): pass `Ctx.empty` instead of `with_variables([t])` (read).

### Worst testing holes (before -> after) and exception verdicts

- **Planted mistakes (24 total: 23 non-equivalent, 1 equivalent on finished values):**
  - Before: **5** went unnoticed by all 20 area suites across all 3 seeds (`M5`, `M6`, `M8`, `M11`, `M20`), **2** survived the entire quick suite (`M8`, `M20`), and **7** survived all property tests (`M5`, `M6`, `M8`, `M11`, `M12`, `M16`, `M20`).
  - After: **0** non-equivalent mistakes go unnoticed — all **23/23** non-equivalent mistakes are caught by area property tests at all 3 seeds (`42`, `101`, `202`). `M20` is proven equivalent on all finished values (only changes cast count on `?`).
- **Generators widened & new laws added (commits `cb30b34160`, `1f9f535793`, `9754a88420`, `b0e91cf221`, `807b129395`, `199e991da3`):**
  - Closed missing coverage for `from_lvs`/`to_lvs` round-trip & duplicate labels, list column projection (`xs.a`), `MisfitAscription`, `LabeledTuple.extension` / `extension_may_collide`, `TupleEntry.drop_explicit_nonlabel`, `LabeledTupleHelpers.derive_label_inference_info`, `LabeledTupleStaticsHelpers.match_entries` recovery, `asks_for_labels` under `List`, labeled constructor partial apps (`(type S = + C... in C)` and `Box(_, 1)`), and `in_a_row` with `?`.
  - `LabelSoundness` `raw_poly` precision hit rate raised from **1/32 (3.1%) -> 6/32 (18.8%)** and soundness from **11/32 (34.4%) -> 17/32 (53.1%)** (measured, `HAZEL_LAW_PART=0/5`, seed 42).
  - **Still never or barely drawn (open):** `Typ.ProdExtension` / `Typ.ProdProjection`, partial apps of `select_labels`/`project_labels`/`group_by_label`/`to_lvs`/`from_lvs`, nested multi-field labeled tuples, recursive labeled tuples with >1 field, singleton pattern lifting, higher-order labeled arrow casts; `Evaluator.Casts` still discards ~82% of draws without `aim`s; `TypeSafety` still steps 0% of programs with builtins.
- **Exception verdicts fixed in commit `1f9f535793`:**
  - `gives_the_same` (`Test_LabelSoundness.re:505`): narrowed `| None => Fails` (was `Holds`).
  - `is_of_another_type` (`Test_LabelSoundness.re:1728`): now checks tuple labels via `TupleEntry.may_line_up` and recurses on `ListLit`.
  - `matches_as_checked` (`Test_LabelSoundness.re:2820`): narrowed `| (_, None) => shows_why || stops_at_a_pattern` (was `Holds`).
- **Exceptions still too wide / unjustified (open):**
  - `Test_Statics_ElabTypes.re:453-456` (`takes_two_ways`): skips checking `elab_syn_ty` on every labeled `DeferredAp`. **Too wide.**
  - `Test_Statics_Properties.re:234-242, 311-319`: permanently `Alcotest.skip()`ped elaboration laws. **Not justified.**
  - `Test_Evaluator_Properties.re:40-44`: catches and ignores all exceptions from `Statics.mk`. **Too wide.**
  - `Test_TypeSafety.re:538`: skips stepping any program referencing an OCaml builtin (`free_vars(elab) != []`). **Too wide.**
  - `Test_LabelSoundness.re:664` (`known_filling_fault`): substring excuses for `"fix ("` (design conflict with `Test_Evaluator_Fixpoint.re:258`) and `"type O(t)"` + `"y == "` (`DHExp.comparable`/`poly_equal` bug). **Too wide** (substring match).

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
6. **Error localization:** Label-only errors mark only the offending label(s) (`Test_LabelMarks`, `MisfitAscription`) and do not hide sibling type mismatches; repeated labels behave as unlabeled entries everywhere.

### Comparison with existing properties
- **Strong independent judges:**
  - `Test_Statics_ElabTypes.type_of` independently re-infers types from elaborated terms without consulting statics expectations (also reused by `Test_TypeSafety`).
  - `Test_Evaluator_Casts` uses `Test_Statics_TypeEquality.reference` and its own `fits` predicate, independent of `Statics` and `Ascriptions`.
  - `Test_LabeledTuple` compares `TupleEntry.arrange` against brute-force enumeration of all permutations, and `line_up_all` and `extension_may_collide` (added) against all valid fills of `?`.
  - `Test_LabelSoundness` uses differential judges (`in_part` vs `at_once`, `with_unknowns` vs `without_unknowns`, `with_repeated` vs `without_repeated`, `known` vs `unknown`, `group_by_label` vs `omit_labels`, `col` vs `elem` projection [added], `from_lvs(to_lvs(t))` vs `t` [added]).
- **Asking the code about itself:**
  - `Test_Statics_Properties.check_elaboration_preserves_type` re-runs `Statics.mk` on `elab` and checks `Typ.is_consistent` (weak: `?` is consistent with everything, and a bug shared by user and elab statics passes).
  - `Test_LabelSoundness.soundness` reads `synthesized_type` from `Statics` itself, though it checks the evaluated value against `has_type`.
  - `Test_Elaboration` (`does_not_crash`) only checks non-raising.
- **Overlapping / redundant properties:**
  - `Test_Statics_Properties.elaboration_laws` (`Typ.is_consistent` via re-running `Statics.mk`) is strictly weaker than `Test_Statics_ElabTypes` on the forms `ElabTypes` covers, though `Statics_Properties` runs on `Programs.arb` and `QCheck_Util.arb_exp` (wider syntax).

---

## 2. The Inputs (Measured)

Baseline measured on `862454e091` at seed 42 with `HAZEL_LAW_PART=0/5` (exact 1/5 sample of slow runs); post-change measurements on `finish/tests-elaboration` at seed 42 **(tried)**.

### `Test_LabelSoundness` (38 baseline laws + 4 new laws)

| Law | Tried (1/5) | Reached | Discard (`SaysNothing`) | Quick draws | Expected quick hits |
|---|---:|---:|---:|---:|---:|
| Polymorphic fn on tuples: precision (`raw_poly`) **BEFORE** | 32 | 1 | **96.9%** | 4 | **~0.1** |
| Polymorphic fn on tuples: precision (`raw_poly`) **AFTER (`1f9f535793`)** | 32 | **6** | **81.2%** | 4 | **~0.8** |
| Tuple with type unknown (`ascription`) | 64 | 9 | **85.9%** | 8 | **~1.1** |
| Function lifted into label: soundness | 24 | 4 | **83.3%** | 4 | **~0.7** |
| Program with some types unknown (`raw_program`) | 64 | 11 | **82.8%** | 8 | **~1.4** |
| Filling label holes (`program_with_hole`) | 48 | 12 | **75.0%** | 6 | **~1.5** |
| Branches with different labels: precision | 32 | 8 | **75.0%** | 4 | **~1.0** |
| `group_by_label` row vs `omit_labels` | 40 | 11 | **72.5%** | 5 | **~1.4** |
| Tuple taken apart: precision (`raw_binding`) | 64 | 20 | **68.8%** | 8 | **~2.5** |
| Polymorphic fn on tuples: soundness **BEFORE** | 32 | 11 | **65.6%** | 4 | **~1.4** |
| Polymorphic fn on tuples: soundness **AFTER (`1f9f535793`)** | 32 | **17** | **46.9%** | 4 | **~2.1** |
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
| Cast of unknown vs checked | 120 | 89 | **25.8%** | 15 -> 24 | **~17.8** |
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
| **NEW** Column projection on list of labeled tuples | 32 | **32** | **0.0%** | 10 | **10.0** |
| **NEW** `from_lvs(to_lvs(t))` round-trip | 32 | **32** | **0.0%** | 10 | **10.0** |
| **NEW** Stuck call/binding asking for labels (`stuck_label_call`) | 24 | **24** | **0.0%** | 12 | **12.0** |
| **NEW** `from_lvs` never builds duplicate labels (`from_lvs_entries`) | 24 | **24** | **0.0%** | 12 | **12.0** |

### Other area laws (measured at `HAZEL_LAW_PART=0/5`, seed 42, tried)
- **`Evaluator.Casts`** (`a value cast from type to type`): 600 accepted out of **3,321 drawn (~81.9% discarded by `QCheck.assume`)**, no `aim`s.
- **`TypeSafety`** (`Progress and preservation for complete programs`): 16 programs drawn; **5 (31.2%) compared**, **11 (68.8%) skipped** (`with an unknown type or a hole`), only **2 (12.5%) stepped to the end**, **1 (6.3%) with labels**, **0** with empty case; of 320 edited programs, **60 (18.8%) compared**, 184 had static errors, 76 had `?`/holes.
- **`LabeledLiteral`** (3 laws): 60/60 (100%) run; `accepted_by_name` (`:210`) silently returns `true` whenever `entries = [(label=, _)]` (~8% of draws).
- **`Statics.ElabTypes`** (2 laws): no `QCheck.assume` (100% run), **but** `type_of` silently returns `None` (skipping comparison) on `DeferredAp` with a labeled deferral (`takes_two_ways`), custom-statics builtins, free names/constructors, `Module`/`ModuleExp`, `LabelLit`, `Deferral`, `ProofObject`.

### Time added to the quick suite (measured at seed 42, tried)
Subtracting the single-process `haz3ltest.bc.js` startup time (`0.95s` for 1 trivial test):
- `LabeledTuple` (4 new quick laws: `29, 42, 44, 46`): `~0.07s` total (`0.005s`–`0.030s` each).
- `Label Marks: Properties` (2 new quick laws): `~0.14s` total (`~0.07s` each).
- `LabelSoundness` (4 new quick laws: `388, 397, 406, 409`): `0.28s` combined (`0.11s`–`0.19s` each).
- **Total added to the quick suite: `~0.5 s`** (every individual quick test `<= 0.19 s`, well below the `0.5 s` budget).

---

## 3. The Holes (24 Planted Mistakes — Tried)

All 24 realistic mistakes were built once with `HAZEL_MUTANT=1..24` switches (patch archived during testing and reverted cleanly with `git apply -R`). Each was run first at seed `42` on the 20 area suites (`-q -e`) and on the 7 area PBT suites (`-q -e`). Every survivor was then tested at seeds `101` and `202` on the 20 area suites AND once against the **entire quick suite**. After closing holes, every former survivor / unit-only catch (`M5`, `M6`, `M8`, `M11`, `M12`, `M16`, `M20`) was re-tested at all 3 seeds (`42`, `101`, `202`).

| ID | File:Function | Mistake planted | Area before (s42 / s101 / s202) | PBT before (s42) | Full quick before | After (s42 / s101 / s202) | Catching law / verdict |
|---|---|---|---|---|---|---|---|
| `M1` | `LabeledTuple.re:extension` | Drop `None` entries from `e2_entries` | CAUGHT (`LabeledTuple 25`) | CAUGHT | — | CAUGHT | Also caught by new `LabeledTuple 46` |
| `M2` | `TupleEntry.re:line_up_all` | Omit `may_share_label` check | CAUGHT (`LabeledTuple 37`) | CAUGHT | — | CAUGHT | Existing `fills_keep_the_answer` |
| `M3` | `TupleEntry.re:arrange` | Omit `without_repeated` on `place_claims` | CAUGHT (`LabeledTuple 33`) | CAUGHT | — | CAUGHT | Existing `repeated_names_say_nothing` |
| `M4` | `TupleEntry.re:close_type_if` | Return `entry` unchanged (never close `?`) | CAUGHT (`Statics.Tuples 82`) | CAUGHT (`LabelSoundness 397`) | — | CAUGHT | Existing |
| **`M5`** | `TupleEntry.re:drop_explicit_nonlabel` | Drop `_=` on singletons too | **SURVIVED x3** | **SURVIVED** | CAUGHT (`DHExp 41`, unit) | **CAUGHT x3** | **Closed** by `LabeledTuple 29` (`drop_explicit_nonlabel_law`) |
| **`M6`** | `LabeledTupleHelpers.re:derive_label_inference_info` | Force `reordered = false` | **SURVIVED x3** | **SURVIVED** | CAUGHT (`CursorInspector 63`, unit) | **CAUGHT x3** | **Closed** by `LabeledTuple 42` (`derive_label_inference_info_law`) |
| `M7` | `LabeledTupleStaticsHelpers.re:sole_labeled_field` | Use `weak_head_normalize` (no rec unroll) | CAUGHT (`Statics.RecursiveLabels 7`) | CAUGHT (`Evaluator.LabeledTuples 72`) | — | CAUGHT | Existing |
| **`M8`** | `LabeledTupleStaticsHelpers.re:asks_for_labels` | Return `false` on `List(ty)` | **SURVIVED x3** | **SURVIVED** | **SURVIVED (0 catches!)** | **CAUGHT x3** | **Closed** by `LabelSoundness 406` (`stuck_label_call`) |
| `M9` | `LabeledTupleStaticsHelpers.re:partial_application` | Omit sorting `left` by deferral number | CAUGHT (`Evaluator.LabeledTuples 18`) | CAUGHT | — | CAUGHT | Existing |
| `M10` | `LabeledTupleStaticsHelpers.re:ascribe_partial_application` | Omit `own` cast (`let own = []`) | CAUGHT (`Elaboration tests 13`) | CAUGHT (`LabelSoundness 254`) | — | CAUGHT | Existing |
| **`M11`** | `LabeledTupleStaticsHelpers.re:match_entries` | Skip `List.filter(!unexpected)` recovery | **SURVIVED x3** | **SURVIVED** | CAUGHT (`Statics.ImplicitQuantification 77`, incidental) | **CAUGHT x3** | **Closed** by `Label Marks: Properties 0` (`unexpected_label_keeps_sibling_error`) |
| **`M12`** | `MisfitAscription.re:misfits` | Remove `(Prod(anns), _) => labels_misfit(anns)` | CAUGHT (`Label Marks: Types 0`, unit) | **SURVIVED** | — | **CAUGHT x3** | **Closed** by `Label Marks: Properties 1` (`misfit_ascription_marks_only_unexpected_labels`) |
| `M13` | `StaticsBase.re:ascribe_parts` | Drop `&& fits(Prod(...), ty)` on `Tuple(es)` | CAUGHT (`Evaluator.LabeledTuples 6`) | CAUGHT | — | CAUGHT | Existing |
| `M14` | `StaticsBase.re:cast_param` | Return `p` unchanged | CAUGHT (`Statics.ElabTypes 0`) | CAUGHT | — | CAUGHT | Existing |
| `M15` | `Statics.re:Tuple` | Force `labels_known = true` beside `?=` | CAUGHT (`LabelSoundness 459`) | CAUGHT | — | CAUGHT | Existing |
| **`M16`** | `Statics.re:Dot` | Omit inner `MatchedTyp.head` on `List(inner)` | CAUGHT (`Statics.Tuples 36`, unit) | **SURVIVED** | — | **CAUGHT x3** | **Closed** by `LabelSoundness 388` (`list_column_projection`) |
| `M17` | `Ascriptions.re:transition` (`Tuple`/`Prod`) | Drop `in_order_of_names` on `Misfit` | CAUGHT (`Evaluator.LabeledTuples 85`) | CAUGHT | — | CAUGHT | Existing |
| `M18` | `Ascriptions.re:transition` (singleton lift) | Drop `is_value_of_field` check | CAUGHT (`Statics.RecursiveLabels 6`) | CAUGHT (`Evaluator.LabeledTuples 20`) | — | CAUGHT | Existing |
| `M19` | `Ascriptions.re:cast_to_labels` | Always return `None` | CAUGHT (`LabelSoundness 423`) | CAUGHT | — | CAUGHT | Also covered by `LabelSoundness 406` |
| **`M20`** | `Ascriptions.re:add_cast` | Ignore `may_lift` in `without_middle` | **SURVIVED x3** | **SURVIVED** | **SURVIVED** | Equivalent on values | **Proven equivalent on all finished values** (see below) |
| `M21` | `PatternMatch.re:match_pattern` (`Tuple`) | Drop `in_order_of_names` on `Misfit` | CAUGHT (`PatternMatch 2`) | CAUGHT (`Evaluator.LabeledTuples 85`) | — | CAUGHT | Existing |
| `M22` | `BuiltinsTupleOperations.re:omit_labels` | Skip unknown-label wait guard | CAUGHT (`Evaluator.LabeledTuples 14`) | CAUGHT | — | CAUGHT | Existing |
| `M23` | `CustomStatics.re:to_lvs_statics` | Omit `~casts` on `to_lvs` | CAUGHT (`Evaluator.List 9`) | CAUGHT | — | CAUGHT | Also covered by `LabelSoundness 397` |
| `M24` | `Statics.re:uexp_to_info_map` | Drop `has_branch_of_unknown_type` guard | CAUGHT (`Evaluator.LabeledTuples 39`) | CAUGHT | — | CAUGHT | Existing |

**Summary:** 24 mistakes planted (23 non-equivalent, 1 equivalent on finished values).
- **Before:** 5/24 missed by all 20 area suites across 3 seeds (`M5`, `M6`, `M8`, `M11`, `M20`), 2/24 missed by the entire quick suite (`M8`, `M20`), 7/24 missed by all PBT suites (`M5`, `M6`, `M8`, `M11`, `M12`, `M16`, `M20`).
- **After:** **0/23** non-equivalent mistakes missed by area suites or PBT (**23/23 caught at all 3 seeds**).

**Analysis of `M20` (`Ascriptions.add_cast`):** Removing `!may_lift(t')` from `without_middle` while `has(t, d)` (`Ascriptions.re:544`) still checks `!may_lift(t')` is behaviorally equivalent on every finished value: `add_cast` only calls `without_middle` when `has(t, d)` already returned `true` (so `t` itself is NOT `may_lift`), and between two casts to non-lifting `t`, any lifting cast `t'` either fails on a finished value (preventing further lifting) or wraps and unwraps equivalently. It only changes the number of retained casts on `EmptyHole` (`?:(a=?):Int:(a=?):Int:(a=?)` keeps 5 casts on dev vs 3 under `M20`), exposing design question #6 above.

---

## 4. The Exceptions

| Location | Text / Condition | Excuses (measured / scope) | What else it excuses | User judgment | Repair needed | Verdict |
|---|---|---|---|---|---|---|
| `Test_LabelSoundness.re:366` | `stops && stops_at_a_pattern(result)` | 4 soundness + 4 precision laws | Any stuck `let`/`match`/`fun` on a finished value in those laws | Tolerable (open `?` inserts no cast) | Narrow to check scrutinee had an open entry | **Justified** (narrowable) |
| `Test_LabelSoundness.re:505` | `gives_the_same`: was `\| None => Holds` | All callers of `gives_the_same` | Stuck inner values in `v'` silently passed | Wrong | **FIXED in `1f9f535793`** (`\| None => Fails`) | **Closed** |
| `Test_LabelSoundness.re:562` | `parse_failed` (`Mark.TypParseFailure`) => `SaysNothing` | `precision`, `same_in_families` | Parser bug on long generated types | Tolerable | Fix parser or shorten generated types | **Justified** |
| `Test_LabelSoundness.re:664` | `known_filling_fault`: `"type O(t)"` + `"y == "` and `"fix ("` | `filling`, `sums_with_hole` | Any other filling failure on matching `type O(t)` equality or `fix (` programs | Wrong (breaks monotonicity) | `"fix ("` conflicts with `Test_Evaluator_Fixpoint.re:258` (needs language decision); `O(t)` needs `DHExp.comparable`/`poly_equal` fix | **Too wide** (substring match) |
| `Test_LabelSoundness.re:1728` | `is_of_another_type` in `cast_keeps_type` | `cast_chain` | Previously ignored tuple labels and lists | Wrong if cast returned wrong label | **FIXED in `1f9f535793`** (checks `TupleEntry.may_line_up` & `ListLit`) | **Closed** |
| `Test_LabelSoundness.re:2732` | `cast_of_unknown` pre-reorders `known` to `tys` order | Fully-named reordered tuples | Only the documented Casts reordering rule | Right / Tolerable | None (design rule) | **Justified** |
| `Test_LabelSoundness.re:2820` | `matches_as_checked`: was `\| (_, None) => Holds` | `match_of_unknown` | Silently passed stuck match without showing why | Wrong | **FIXED in `1f9f535793`** (requires `shows_why \|\| stops_at_a_pattern`) | **Closed** |
| `Test_LabeledLiteral.re:210` | `\| [(l, _)] when String.equal(l, label ++ "=") => true` | ~8% of `accepted_by_name` draws | Hides statics vs runtime nested-lift mismatch | Questionable | Language decision (design question #5) | **Design question** |
| `Test_Statics_ElabTypes.re:453-456` | `takes_two_ways ? None : Some(...)` in `type_of` | Every `DeferredAp` with a labeled deferral | Skips checking `elab_syn_ty` of labeled partial applications | Wrong | Compute `Arrow(ty_in, out)` for labeled deferrals | **Too wide** |
| `Test_Statics_ElabTypes.re:580-588` | `is_lifted_under_poly` (`known_fault`) | `let v : (poly p -> (x=Int)) = 1 in v` | Any poly-of-singleton-tuple where `type_of` gives inner type | Wrong | Fix `ImplicitQuantification.wrap_exp` + `lift_into_singleton` | **Not justified** (known fault) |
| `Test_Statics_Properties.re:234-242, 311-319` | `Alcotest.skip()` on two elaboration laws | 100% skipped | Dead tests in quick suite | Wrong to keep dead skips | Remove or narrow/fix | **Not justified** |
| `Test_TypeSafety.re:378-467` | `has_known_fault` (3 module bugs) | 0/16 in our sample | Module bugs (out of scope) | Tolerable (out of scope) | Handled by #3705 | **Justified** (out of scope) |
| `Test_TypeSafety.re:538` | Skips stepping if `free_vars(elab) != []` | Every program using any builtin | Any stepper bug involving OCaml builtins | Too wide for OCaml builtins | Only skip Hazel-defined library functions | **Too wide** |
| `Test_Evaluator_Properties.re:40-44` | `Evaluator does not crash` catches all `Statics.mk` exceptions | All `Statics.mk` crashes in 10,000 draws | Silently hides crashes in `Statics`/elaboration | Wrong | Fail on `Statics.mk` exceptions | **Too wide** |
| `Test_Evaluator_Casts.re:574-575, 700` | `QCheck.assume` on errors, `has_implicit_typfun`, `None` | ~82% of draws | Unmeasured coverage of non-trivial casts | Tolerable logic, unmeasured | Add `QuickAndSlow.aim`s & cut invalid draws | **Too wide** (unmeasured) |

---

## 5. Function-by-Function Inventory

### `src/language/term/LabeledTuple.re`
- `equal_label` (`:6`): string equality on labels. Callers: `TupleEntry`, `PatternMatch`, `Statics`. Covered by all tuple tests.
- `get_duplicate_labels_base` (`:10-24`): returns duplicate labels in order of second occurrence (fast-path for 0, 1, 2; `Hashtbl` for 3+). Callers: `TupleEntry.is_repeated_name`. Covered by unit tests (`Test_LabeledTuple.re:596-625`) and `LabelSoundness` repeated-label laws.
- `find_label` (`:26-31`): finds first entry whose extractor matches `label`. Callers: `TupleEntry.find`, `Typ.lookup_entry`. Covered by projection/unboxing tests.
- `extension` (`:46-116`): merges `e1_entries` and `e2_entries`, keeping `e1` order, right-winning on matching labels, appending deduplicated new labels (last binding wins) and `None` entries from `e2`. Callers: `TupleEntry.extension`. **Repaired in `dde3ea5427`**; property law added in `cb30b34160`/`b0e91cf221`.

### `src/language/term/Label.re`
- `name` (`:22-28`), `status` (`:38-44`), `for_type` (`:48-53`), `equal` (`:57-66`), `hole`, `cls_of_term`, `show_cls` (`:68-93`): covered by `Test_TupleEntry`, `Test_LabelMarks`, `Test_Statics_Tuples`, `Test_LabelSoundness`.

### `src/language/term/TupleEntry.re`
- Basic accessors/constructors (`value`, `map`, `with_values`, `with_slot`, `known_label_name`, `get_label`, `label_status`, `label_unknown`, `is_explicit_nonlabel`, `unlabeled_value`, `inferred_label`, `labeled`, `with_inferred_label`, `find`, `eq_ids`, `value_at_eq`, `value_at_label`): covered across unit/PBT suites.
- `drop_explicit_nonlabel` (`:51-64`): strips `_=` on tuples of length >= 2, keeps on singletons. Callers: `Transition.re:1375`, `Typ.drop_explicit_nonlabel`. Exhaustive law added in `cb30b34160` (catches `M5`). Design conflict on `(_=?, ())` documented above.
- Claim & repeated-label functions (`claim`, `term_claim`, `value_claim`, `type_unknown`, `type_claim`, `both_or_neither_open`, `close_type_if`, `type_is_closed`, `close_types_as`, `map_types`, `is_one_of`, `is_repeated_name`, `has_repeated_label`, `take_repeated_labels`, `without_repeated_labels`, `without_repeated`): covered by `Test_LabeledTuple` and `Test_LabelSoundness`.
- `line_up`, `may_line_up`, `may_share_label`, `line_up_all`, `arrange`, `in_order_of_names`, `labels_agree`: exhaustively tested up to size 3 + 20,000 random QCheck tests in `Test_LabeledTuple`.
- `extension`, `extension_may_collide` (`:622-643`): exhaustive fill-agreement law added in `cb30b34160`.

### `src/language/statics/LabeledTupleHelpers.re`
- `derive_label_inference_info` (`:3-25`): computes `Info.MultiLabelInference({ reordered, introduced_labels })`. Callers: `Statics.re:1933, 4751`. Property law comparing against `TupleEntry.arrange` added in `cb30b34160` (catches `M6`).

### `src/language/statics/LabeledTupleStaticsHelpers.re`
- `count_distinct`, `check_label`, `product_labels`, `labels_of_ana`, `expected_labels_of_ana`, `is_no_tuple`, `sole_value_type`, `sole_labeled_field`, `mislabels_sole_field`, `value_positions`, `literal_entries`, `with_own_labels`, `labeled_literal`, `labeled_pattern`, `is_module_literal`, `gives_labeled_literal`, `labels_missing_around`, `is_constructed_exp`, `is_constructed_pat`, `type_of_unlabeled`, `shape_mismatch_message`, `hidden_label_message`, `repeats_explain_misfit`, `partial_application`, `ascribe_partial_application`, `apply_inferred_label_exp`, `apply_inferred_label_pat`: covered across unit/PBT suites (labeled constructor partial apps added in `1f9f535793` & `9754a88420`).
- `asks_for_labels` (`:90-152`): Callers: `Statics.re:3957`, `ascribe_partial_application`, `Ascriptions.cast_to_labels`. List recursion gap (`M8`) closed by `stuck_label_call` (`9754a88420`, `199e991da3`).
- `match_entries` (`:967-1089`): recovery pass gap (`M11`) closed by `unexpected_label_keeps_sibling_error` (`cb30b34160`).

### `src/language/statics/MisfitAscription.re`
- `misfits` (`:35-311`), `mark` (`:313-350`): Callers: `Statics.re:1158`, `:4935`. PBT gap (`M12`) closed by `misfit_ascription_marks_only_unexpected_labels` (`cb30b34160`).

### `src/language/statics/StaticsBase.re` (elaboration & cast functions)
- `embedded_typ`, `cast_unless_equal`, `ascribe`, `ascribe_parts`, `ascribe_argument`, `ascribe_element`, `ascribe_argument_of`, `ascribe_constructor`, `ascribe_pat`, `casts_to`, `cast_param`, `without_idle_types`, `ascribe_branch`, `with_casts`, `add_cast`, `fixpoint`, `is_inserted`, `inserted_ascription`, `without_inserted_casts`, `without_inserted_ascription`: covered by `Test_Statics_ElabTypes`, `Test_Elaboration`, `Test_Evaluator_ListTypes`, `Test_Evaluator_Casts`.
- `binder_typ`, `refined_by_binder`, `refined_where_consistent` (`:651-1010`): `refined_by_binder` intentionally drops `?=` per `Test_Evaluator_Fixpoint.re:258`, conflicting with `Test_LabelSoundness.re:4246` (documented above).

### `src/language/statics/Statics.re` (elaboration & labeled tuple rules)
- `uexp_to_info_map`, `add`, `lift_into_singleton`, `refused_literal`, `upat` lifting/refusal, `Asc`, `ListLit`, `Cons`, `ListConcat`, `TupleExtension`, `Tuple`, `Dot` (`whnf_dot` inner `MatchedTyp.head` PBT gap `M16` closed by `list_column_projection` in `1f9f535793`/`9754a88420`), `Ap`, `TypAp`, `DeferredAp`, `Fun`, `Let`, `FixF`, `If`, `Match`, `cast_unknown`, `entry_label_to_info_map` / `label_to_info_map`.

### `src/language/statics/CustomStatics.re`, `src/language/builtins/LabelOperations.re`, `src/language/builtins/BuiltinsTupleOperations.re`
- `CustomStatics` (`project_labels_statics`, `select_labels_statics`, `omit_labels_statics`, `group_by_label_statics`, `to_lvs_statics`, `omit_all_labels_statics`, `custom_statics_deferred_ap`, `custom_statics_ap`), `LabelOperations` (`project`, `select`, `omit`, `omit_all`, `rest`, `value`, `type_`), `BuiltinsTupleOperations` (`tuple_and_labels`, `without_field`, `group_by_label`, `to_lvs`, `from_lvs`, `project_labels`, `select_labels`, `omit_labels`, `omit_all_labels`).
- **`from_lvs` repaired in `338d779034`**; `lvs_round_trip` and `from_lvs_entries` laws added in `1f9f535793`/`b0e91cf221`/`807b129395`.

### `src/language/dynamics/transition/Ascriptions.re`, `Unboxing.re`, `PatternMatch.re`, `Transition.re`, `DHExp.re`
- `Ascriptions`: all cast/lift/refinement helpers. Note unbounded lifting casts on `?` in `add_cast` (`:526-560`, discovered via `M20`) and `Ctx.empty` in `BinOp`/`UnOp` arms (`:1002, 1008, 1020`, read).
- `Unboxing.unbox`, `PatternMatch.match_pattern`, `Transition` (`DeferredAp`, `Ap`, `Dot`, `Tuple`, `TupleExtension`, `Asc`), `DHExp.comparable` / `poly_equal` (pinned `Asc`-stripping fault on label holes at `:338, 436`).

---

## 6. New Test Helpers Over 30 Lines: Nearest Existing Helper

Per the maintainability rule (avoid duplicating subtle invariants), for every new helper/generator >30 lines:

1. `test/Test_LabelMarks.re:573-642` (`unexpected_label_keeps_sibling_error`, 70 lines) — nearest existing: `marked` (`test/Test_LabelMarks.re:99-170`). `marked` asserts every error has one identical message and checks full editor/DOM rendering on a fixed string; this QCheck law generates random reordered tuples with *two distinct errors* (an `InfoLabel` error plus a sibling `inconsistent type String` error) and checks statics directly without editor overhead.
2. `test/Test_LabelMarks.re:646-729` (`misfit_ascription_marks_only_unexpected_labels`, 84 lines) — nearest existing: `marked` (`test/Test_LabelMarks.re:99-170`) and `eq_ids` (`test/Test_LabelMarks.re:55-75`, reused directly). Could not use `marked` because `marked` requires hand-annotated `⟦...⟧` column spans on fixed strings and full editor layout; this law reuses `eq_ids` and `message` over random wrapped ascribed tuple types.
3. `test/Test_LabeledTuple.re:406-449` (`drop_explicit_nonlabel_law`, 44 lines) — nearest existing: `tuples` (`test/Test_LabeledTuple.re:56-63`). `tuples` uses abstract claim strings including `any` (for type claims) rather than concrete `TupleEntry.t` labels; this law exhaustively enumerates concrete `TupleEntry.t` entries of lengths 0..3.
4. `test/Test_LabeledTuple.re:453-519` (`derive_label_inference_info_law`, 67 lines) — nearest existing: `arrange_once_is_enough` (`test/Test_LabeledTuple.re:289-302`) and `each_pair` (`:65-78`, reused directly). Could not extend `arrange_once_is_enough` because `derive_label_inference_info` takes `option(string)` label lists plus `TupleEntry.inferred_label` rather than bare claim permutations; reuses `tuples`, `each_pair`, `place`, `entry`, and `written`.
5. `test/Test_LabeledTuple.re:523-566` (`extension_may_collide_law`, 44 lines) — nearest existing: `fills_keep_the_answer` (`test/Test_LabeledTuple.re:347-394`), from which we hoisted and reused `fills` (`:330-345`) plus `tuples` and `each_pair` directly. Could not fold into `fills_keep_the_answer` because `extension_may_collide` checks cross-side overlap creation on `TupleEntry.t` rather than `line_up_all` `Fit`/`MayFit`/`Misfit`.
6. `test/Test_LabeledTuple.re:571-648` (`extension_preserves_unlabeled_and_right_wins`, 78 lines) — nearest existing: the single unit test `extension: repeated label in e2, last binding wins` (`test/Test_LabeledTuple.re:852-875`). Replaced its single-case coverage with an exhaustive law over unique-left x arbitrary-right tuples of lengths 1..3.
7. `test/evaluator/Test_LabelSoundness.re:3178-3210` (`list_column_projection`, 33 lines) — nearest existing: `entries` (`test/evaluator/Test_LabelSoundness.re:750`). That generator produces single tuples with fixed `1`/`true` values and no list wrappers or `type` aliases; `list_column_projection` pairs `xs.l` with a list of individual `t.l` projections over optional `type` aliases and `?` type annotations.

---

## 7. Verification and What Was Not Tried

### Verification (tried)
- **20 fresh seeds (`1001..1020`) on all touched laws** (`^LabeledTuple$|^Label Marks: Properties$|^LabelSoundness$|^Evaluator\.List:`, `QCHECK_SEED=$s bash test/run_node.sh ... -q -e`): **20/20 PASS** (13.5–15.4 s per seed); `LabelSoundness 406` (`stuck_label_call`) re-verified **21/21 PASS** (seeds `42` and `1001..1020`) after `199e991da3` and caught `M8` at all 3 seeds (`42, 101, 202`).
- **Performance comparison (`bench/perf-compare.sh 862454e091`) — counts only (calls, steps):**
  - Stage work (V8 block counts): **+0.0% across all 41 stages** (`significant: false`).
  - Evaluator work (steps across 74 programs): **3,530,903 -> 3,530,882 (-21 steps, -0.0%)**. Only 1 program changed: `hazel-programs/docs/reference/tuples.hz` dropped **7,510 -> 7,489 (-21 steps, -0.3%)** because its duplicate-label `from_lvs([("x", 1), ("x", 2)])` edge case (`:105`) now stays indeterminate instead of constructing `(x=1, x=2)`.
  - Incremental re-evaluation (109 programs): **median steps ratio 0.34x -> 0.34x (+0.0%)**; **no program's step or reuse counts changed**.
- **CI checks:** `make fmt` (clean, no diff), `make ci-check` (`check_ppx_fuse_fun.sh` + `dune build @check --profile release`, exit 0), `make ci-test-perf` (`Scaling check: 39 families within limits`, `perf_budgets.bc.js`, incremental stale check: exit 0).
- **Full quick suite (`HAZEL_TEST_SHARDS=3 make ci-test-quick`):** **10,513 tests: 0 failed, 16 skipped** (all 3 shards green; `test_run_node.js`, `test-linkage`, `test_slow_parse`, `test_gen_bisect_exclude` all green).

### What was not looked at or not tried
- Out of scope per brief (left alone): `Reassociate`, `Settle`, printing of unfinished programs (#2888), modules and signatures (#3705), Andrew's line on long programs (measuring, cells, outline, worker), proofs and derivations.
- Did not rewrite `Test_Evaluator_Casts` or `Test_TypeSafety` generators (noted their ~82% discard / builtin-skip gaps in sections 2 and 4).
- Did not modify `Test_Statics_ElabTypes` (`takes_two_ways` labeled deferral skip or `lifted_value_under_poly` fault), `Test_Statics_Properties` skipped tests, or `Test_Evaluator_Properties` `Statics.mk` exception catch (documented as open exceptions).
- Did not run `QCHECK_LONG=1` nightly extended suite or full slow suite across the entire repository; ran 1/5 slow sample (`HAZEL_LAW_PART=0/5`) for discard measurements and 20 fresh seeds on all touched quick laws.
- Did not test `BinOp`/`UnOp` `Ctx.empty` in `Ascriptions.re:1002, 1008, 1020` with a failing program (read only).
