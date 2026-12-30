# Type Checking, Errors, and Warnings: Test Reading and Survey

Base commit: `origin/dev` at `862454e091`. Branch: `finish/tests-statics`.
Every claim below marks whether it was **tried** (run with `haz3ltest`, `hazel analyze`, or `bench/perf-compare.sh`) or **read** (from source code).

Scope: `Statics`, `StaticsBase`, `Info`, `Message`, `Mode` (`MatchedTyp`, `TypExpectation`, `SynTy`), errors (`Mark`, `ErrorPrint`, `ErrorSites`, `MisfitAscription`, `TypeReadings`, `ProblemCollection`, `CursorInspector`), warnings (`Warning`, `CoCtx`, `FunctionSugar`), and supporting statics helpers (`Kinding`, `TypKind`, `TypeDecl`, `ConstructorStaticsHelpers`, `LabeledTupleStaticsHelpers`, `CustomStatics`, `Ctx`, `ImplicitQuantification`, `FloatLitBits`, `ConstructorMap`, `CachedStatics`).

Left alone (excluded by brief): `Reassociate`, `Settle`, and printing of unfinished programs (#2888); modules and signatures (#3705, `ModuleHelpers`, `mod_to_info_map`, `sig_to_info_map`, `mpat_to_info_map`); long-program incremental layout/cells/outline/worker; proofs and derivations (`Drv*`, `ProofObject`, `Theorem` proofs); and pattern matching/coverage internals (already surveyed on `finish/tests-patterns`).

---

## Page for the Maintainer

Worst first. No praise, no summary of what is good.

### Real Faults Found on `origin/dev` (`862454e091`)

1. **Crash: `ErrorPrint.Print.term` raises `Failure("printing these not implemented yet")` on any term containing `DynamicErrorHole` or `Filter(Residue(_), _)` (`src/haz3lcore/TyDi/ErrorPrint.re:41`).**
   - **Tried** on `dev`: found immediately by our new `Every error has a place and a message (all AST forms)` law at `QCHECK_SEED=42` (`Statics.Properties.094` on `dev`) on a generated `typfun ... -> _` containing `Filter(Residue(_), _)`.
   - Cause: `ErrorPrint.Print.term` called `ExpToSegment.any_to_pretty` directly (which raises on evaluator-only nodes) instead of `ExpToSegment.any_to_segment`.
   - Design rule questioned: printing any error message over any AST must never raise an exception.
   - **Repaired** in `e7282a8af1` (`ErrorPrint.Print.term` prints via `ExpToSegment.any_to_segment(~settings={ ...settings, parenthesization: Structural, show_ascriptions: true })`).

2. **Placeholder error messages: `NoMeet` under any non-`SynSwitch` unknown expected type (`?` or `Unknown(Internal)`) prints `error: (static error)` in `ErrorPrint`/CLI and `"Type error"` in `CursorInspector`; `Redundant`/`ExpectedConstructor` pattern marks only recognized at list head (`src/haz3lcore/TyDi/ErrorPrint.re`, `src/web/app/inspector/CursorInspector.re`, `src/haz3lcore/pretty/TypeReadings.re`).**
   - Smallest programs (**tried** with `hazel analyze` and `Statics.Properties.106` at `QCHECK_SEED=42` on `dev`):
     ```hazel
     (if true then 1 else "a") : ?
     (case true | true => 1 | false => "a" end) : ?
     (?)(if true then 1 else "a")
     ```
   - On `dev`: `ErrorPrint` and `hazel analyze` report `error: (static error)` on the `if`/`case`; `CursorInspector` renders `"Type error"`.
   - Cause: `If` and `Match` call `ConstructorStaticsHelpers.syn_marks_match`, emitting `Mark.NoMeet(Id, tys)` whenever branches have no meet even when `ana` is `Unknown(Hole(EmptyHole))` or `Unknown(Internal)`. Both `ErrorPrint.core_mark_string` and `CursorInspector.core_mark_err_view` only formatted `NoMeet` when `Typ.is_syn_switch(ana)`; for any other `ana` consistent with `Unknown(Internal)`, `Typ.meet(ctx, ana, syn)` returned `Some(_)` and fell through to `"(static error)"` / `"Type error"`. Similarly, `pat_marks_to_string`, `pat_marks_err_view`, and `TypeReadings.pat` only matched `Redundant`/`ExpectedConstructor` at the head of `marks`.
   - Design rule questioned: every static error must carry a specific, user-readable message — never an internal placeholder — and placing an erroneous expression under `: ?` must not erase its error explanation.
   - **Repaired** in `468c9558e0`.

3. **4× duplicated warnings & cloned marks in function sugar: `FunctionSugar.add_binder_infos` copies `f`'s `warnings` and `marks` onto every `Ap` spine node and the outer `Asc` (`src/language/statics/FunctionSugar.re:26-41`).**
   - Smallest program (**tried** with `hazel analyze --warnings` and `Statics.FunctionSugar.033` at `QCHECK_SEED=42` on `dev`):
     ```hazel
     let f(x)(y) : Int = x in 1
     ```
   - On `dev`: reports **4** separate `warning: unused variable: f` warnings (on `f`, `(x)`, `(y)`, and `:`), plus `unused variable: y`. Any error mark on `f` is similarly cloned onto every `Ap`/`Asc` spine wrapper.
   - Design rule questioned: one syntactic binder has one warning and one error, not one copy per curried parameter group plus return annotation.
   - **Repaired** in `8faca89415` (clears `marks: [], warnings: []` on `binder_info`).

4. **Duplicated `UnusedVar` and bypassed `~warn_unused=false` in `prepend_pat_mark` + `Pat.Ap` head (`src/language/statics/StaticsBase.re:1072-1097`, `src/language/statics/Statics.re:4802`).**
   - Smallest programs (**tried** with `hazel analyze --warnings` and `Unused Variable Warnings.067` at `QCHECK_SEED=42` on `dev`):
     ```hazel
     case 1 | f(x) => 0 | _ => 1 end
     theorem f(x) = true in 0
     ```
   - On `dev`: `case 1 | f(x) => 0 | _ => 1 end` emits `warning: unused variable: f; unused variable: f` (twice on the same node, even though a `Pat.Ap` head never binds a variable), and `theorem f(x) = true in 0` emits `warning: unused variable: f` despite `Theorem` passing `~warn_unused=false`.
   - Design rule questioned: unused-variable warnings must fire at most once, only on variables actually bound by the pattern, and must respect `~warn_unused=false`.
   - **Repaired** in `31b2464d5c`.

5. **Phantom-ID warning on singleton-lifted pattern (`src/language/statics/Statics.re:4227-4252`).**
   - Smallest program (**tried** on `dev` with `Unused Variable Warnings.067` at `QCHECK_SEED=42`):
     ```hazel
     let a : (a=Int) = (a=1) in 2
     ```
   - On `dev`: `lift_into_singleton` in `upat_to_info_map` cleared `marks: []` on the synthetic `original = Pat.fresh(term)` copy, forgot to clear `warnings: []`, and forgot to pass `~warnings=entry.warnings` to `lifted`. `Statics.Map.warning_ids` therefore contained a phantom ID absent from the user term, while `Info.warnings_of` at `a`'s real ID was `[]`.
   - Design rule questioned: every error and warning must live on an ID belonging to the user term.
   - **Repaired** in `c036250b69`.

6. **False `@<...>` type-argument suggestion for non-linear `poly` types (`src/language/statics/ImplicitQuantification.re:847-958`).**
   - Smallest program (**tried** with `hazel analyze` and `ErrorPrint unknown types.011` at `QCHECK_SEED=42` on `dev`):
     ```hazel
     let id : a -> a = fun x -> x in let g : Int -> Bool = id in g
     ```
   - On `dev`: reports `error: id has type a -> a; it needs a type argument, e.g. id@<Int>` — false, because `id@<Int>` has type `Int -> Int`, inconsistent with `Int -> Bool`; no instantiation fits.
   - Cause: `example_instantiation` substituted independent `Unknown(Internal)`s for each occurrence of a repeated binder without checking that all positions of a binder have a common meet.
   - Design rule questioned: a suggested fix in a type error message must actually satisfy the expected type.
   - **Repaired** in `5692d16944` (`binders_have_meet` accumulates binder constraints across nested `Poly`s).

7. **Crash risk: `Ctx.add_ctrs_with_params` called `List.hd_exn(ann.ids)` (`src/language/statics/Ctx.re:475`, **read**).**
   - Raises `Failure("hd")` on any `ConstructorMap.Variant` carrying `ConstructorMap.empty_variant_ann` (`ids = []`).
   - **Repaired** in `d753bd58eb` (`Option.value(List.hd(ann.ids), ~default=Id.invalid)`).

8. **Doubtful items left open (read, not repaired here):**
   - `Typ.Parens` and `TPat.Parens` copy inner error marks onto the parens node (`let x : (Unbound) = 1 in x` reports 2 errors, **tried**; pinned by `Test_Statics_Kinds.re:1687, 1719-1720`).
   - `ImplicitQuantification.is_implicit_tpat` (`:20-23`) uses `List.for_all(TPat.binders_of(tp), ...)`, vacuously `true` on `TPat.Tuple([])`.
   - `Ctx.filter_shadowed` (`Ctx.re:535-558`) conflates `LivelitEntry`, `VarEntry`, and `ConstructorEntry` into one `term_set`.
   - `CoCtx.of_bindings` (`CoCtx.re:101-114`) allows duplicate keys on duplicate pattern bindings.
   - `TypKind.apply_slots_kind` (`TypKind.re:55-60`) hardcodes `Type` for deferred slots; `TypKind.of_param_count` throws on negative count.
   - `CustomStatics.retype_argument` (`CustomStatics.re:306-318`) resets `marks: []` on the argument tuple; `custom_statics_deferred_ap` skips tuple/table/expected-label/duplicate-label checks on already-supplied arguments.
   - `label_to_info_map` on `MultiHole(tms)` containing a `TPat` falls through to `"(static error)"` in `ErrorPrint.tpat_mark_string`.

### Holes Found & Closed (Summary)

- **Planted mistakes:** 21 planted across `Statics`, `StaticsBase`, `Info`, `Mark`, `Warning`, `MatchedTyp`, `MisfitAscription`, `ErrorPrint`, `ErrorSites`, `CustomStatics`.
  - **2 / 21 proved equivalent on `dev`:** `M1` (`MatchedTyp.atom` `Parens` arm is dead after `MatchedTyp.head`'s `weak_head_normalize`) and `I2` (`Info.get_binding_site`'s `typ_is_constructor_expected` guard is unreachable on parsed programs because `variant_to_info_map` puts untagged `TyVar.of_written` on `Variant` while `Ctx.lookup_tvar_id` matches binding-site-tagged `TyVar`s, and `MakeTerm` parses non-constructor sum entries as `BadEntry(Invalid(_))`).
  - **Before our tests (19 non-equivalent mutants):**
    - **2 / 19 (`S4` `InvalidUseMode`, `E1` `ErrorPrint` placeholder on `InvalidUseMode`/`TupleExtensionRequiresTuples`) SURVIVED the entire 10,486-test quick suite** and all 3 seeds (`42`, `101`, `202`).
    - **18 / 19 survived all QCheck property tests** (only `Q1` was caught by a QCheck property; `S1`, `S3`, `I1` hit unit tests in property suites; 14 were unit-test-only).
  - **After our tests (19 non-equivalent mutants):**
    - **19 / 19 (100%) KILLED at all 3 seeds (`42`, `101`, `202`)** in the property suites (`0` non-equivalent survivors).
- **Generator yield (`TypeSafety` full run, `QCHECK_SEED=42`, **tried**):**
  - Before (`862454e091`): **35 / 80 (43.8%)** compared, **45 / 80 (56.2%)** discarded as `With_unknown_type`/`With_hole`, 8 stepped to end, 378/1600 edits compared without error.
  - After (`3af31fe775`, fixing `Programs.re` under `unknowns: false`): **78 / 80 (97.5%)** compared, **2 / 80 (2.5%)** discarded, 18 stepped to end, 739/1600 edits compared without error.

### Exception Verdicts (Summary — details in Section 4)

| Exception | Location | Verdict & Action Taken |
|---|---|---|
| `Stack_overflow => true` / `` `Skip `` | `Test_Statics_Properties.re` | **Not justified** — **removed** in `21a638ba29` (0 overflows across 20 seeds and full quick suite, **tried**) |
| `TypeSafety` discarding `With_unknown_type`/`With_hole` | `Test_TypeSafety.re:704-745` + `Programs.re` | **Too wide in generator** — narrowed discards from **56.2% -> 2.5%** in `3af31fe775` (**tried**) |
| `qcheck_subexp_synthesis_agrees_disabled` & `qcheck_elab_term_ids_in_user_term_disabled` | `Test_Statics_Properties.re` | **Too wide** — left disabled tests documented; closed the error/warning user-ID gap with live laws in `21a638ba29` and `9c11240cfa` |
| `TypeSafety` `has_known_fault` | `Test_TypeSafety.re:378-464` | **Justified** (tracks #3705 module faults outside scope; 0/80 excused at seed 42, **tried**) |
| `ElabTypes` `is_lifted_under_poly` | `Test_Statics_ElabTypes.re:575-586` | **Justified** (narrow, pinned by `lifted_value_under_poly`, **read**) |
| `Statics.Binders` / `Statics.Kinds` `QCheck.assume` | `Test_Statics_Binders.re`, `Test_Statics_Kinds.re` | **Justified** (law preconditions, **read**) |

---

## 1. The Approach

### What the Area Promises (in one sentence)

Given any Hazel term (finished or unfinished, well-typed or ill-typed), `Statics` terminates without raising an exception, assigns every term an `Info.t` whose elaborated type agrees with runtime evaluation on complete programs, marks every static/syntax error on a located user term with a specific human-readable message, and attaches accurate warnings without duplication.

### Core Properties Needed vs. What Exists (Before and After)

| Promise / Property | Existing Before | Independent Judge? | Closed By (Commit) |
|---|---|---|---|
| **Type soundness (progress + preservation)** | `Test_TypeSafety` (56.2% discarded as incomplete) | **Yes**: `ElabTypes.type_of` + `Evaluator` + `Stepper` | `3af31fe775` (`Programs.re` `unknowns=false`: 43.8% -> 97.5% compared) |
| **Elaborated term has the recorded type** | `Test_Statics_ElabTypes`, `Test_Statics_Properties` | **Yes** (`ElabTypes.type_of`) | `eed90d374b` (`If`, `BinOp`, `UnOp`, `Test`, `HintedTest` operand checks) + `21a638ba29` (`arb_exp_full`) |
| **No term raises an exception in `Statics.mk`** | `qcheck_statics_does_not_crash` (caught `Stack_overflow`, `arb_exp` only) | **Yes** (crash oracle) | `21a638ba29`, `8f88737590` (removed `Stack_overflow` catch; added `arb_exp_full(~loose_rules=true)` & `~items=true`) |
| **Every error has a place (user term & `Measured`)** | **Missing** (unit tests only) | **Yes** (user-AST ID walk + `ErrorSites.located`) | `21a638ba29` (`errors_belong_to_user_term`, `every_error_is_located`) |
| **Every error has a real message (no placeholders, no crash)** | **Missing** (1 narrow QCheck on `poly` collision) | **Yes** (`ErrorPrint` + `TypeReadings` + `CursorInspector`) | `21a638ba29` (`every_error_has_a_message`, `every_info_has_valid_reading`, `every_error_is_located`) + `Test_ErrorPrint` (`type_argument_suggestion_law`) |
| **Core static checks mark invalid forms** | `Test_Statics_Marks` (types & invalid names only) | **Yes** (form-specific `Mark` predicate + message check) | `21a638ba29` (`use_mode_law`, `invalid_forms_marked_law`) |
| **Warnings are accurate, located, non-duplicated** | **Missing** (unit tests only) | **Yes** (independent binding/hole spec, `FunctionSugar` parity, `Typ.non_contractive`) | `9c11240cfa` (`Test_UnusedWarnings`, `Test_Statics_FunctionSugar`, `Test_Statics_TypeLoops`) |
| **`Mark.highest` priority law** | Unit tests only | **Yes** (minimum under `Mark.compare`) | `21a638ba29` (`Test_Mark.highest_law`) |
| **`Info.get_binding_site` validity law** | Unit tests only | **Yes** (target exists & matching sort; skips constructor decls) | `21a638ba29` (`Test_Info.binding_site_law`) |

---

## 2. The Inputs (Measured Counts & Gaps)

### Measured Full-Run Counts on `TypeSafety` (`QCHECK_SEED=42`, **tried**)

| Metric (`TypeSafety`, 80 programs / 1,600 edits) | Before (`862454e091`) | After (`3af31fe775`) |
|---|---:|---:|
| Programs compared | **35 / 80 (43.8%)** | **78 / 80 (97.5%)** |
| Discarded (`With_unknown_type` or `With_hole`) | **45 / 80 (56.2%)** | **2 / 80 (2.5%)** |
| Marked / Known fault / Too long | 0 / 0 / 0 | 0 / 0 / 0 |
| Stepped to the end | 8 | 18 |
| Edits compared without error | 378 / 1,600 (23.6%) | 739 / 1,600 (46.2%) |

### Other Measured Baseline Counts (`862454e091`, `QCHECK_SEED=42`, **tried**)

- `Statics.Properties`: `Elaboration preserves type: programs that run` (1,000 tried, 613 with quantifier left out); `any expressions` (1,000 tried, 2 with quantifier left out); `qcheck_statics_does_not_crash` (10,000 tried on `arb_exp`).
- `Statics.Marks`: `a_wrong_type_stays_wrong` (1,500 tried across 10 error kinds & 15 contexts); `every_invalid_name_has_an_error` (1,500 tried across 6 tokens & 8 sorts); `a_signature_name_error_ignores_the_type` (1,500 tried).
- `Statics.Binders`: 5 laws, 1,000 tried each. `Statics.Let`: 2 laws, 100 tried each.

### What Existing Generators Never Drew (**read** from `src/menhirParser/AST.re` and `test/Programs.re`)

1. **`QCheck_Util.arb_exp`** (`AST.gen_exp_sized`): 0% `Asc`, `Use`, `HintedTest`, `Invalid`, `MultiHole`, `Parens`, `Projector`, `Undefined`, `BuiltinFun`, `ModuleExp`, `Theorem`, `Forall`, `ProofObject`, `Nat`/`SInt`, multi-arg `DeferredAp`, `TypAbs`, `Rec`, `ProdProjection`, `ProdExtension`, `Rul`. Fixed in `Test_Statics_Properties` by using existing `QCheck_Util.arb_exp_full(~fuel=3, ~loose_rules=true, ())` and `~items=true`.
2. **`Programs.arb`** (`test/Programs.re`): with `unknowns: false`, previously drew `option_bind`/`map` (polymorphic/unknown-bearing builtins) and unannotated `fun`/untold terms, discarding 56.2% of programs. Fixed in `3af31fe775`. Still left out of `Programs.arb` (not added here): `Use Float/Nat/SInt`, `Nat`/`SInt` literals, direct `FixF`, `Cons`/`ListConcat`, `PolyEq` on functions, label builtins, direct `Rec`, `ProdProjection`/`ProdExtension`.

---

## 3. Function-by-Function Inventory of the Area

Every module below was **read** with its `.rei` and callers. Excluded areas (`ModuleHelpers`, `Drv*`, `Proof*`, `Coverage` internals) are omitted.

- **`src/language/statics/Statics.re` (6,795 lines):** `Written.{start,put,lookup_typ,publish}`, `product`, `custom_statics_of_head`, `has_branch_of_unknown_type`, `cast_in_program`, `ascribes_all_variables`, `parts_type_ignores`, `any_to_info_map`, `multi`, `uexp_to_info_map` / `uexp_to_info_map_core` (with `add`, `lift_into_singleton`, `refused_literal`), `upat_to_info_map` (repaired **Fault #3** `Pat.Ap` head `UnusedVar` and **Fault #4** `lift_into_singleton` phantom-ID warning), `utyp_to_info_map` / `resolved_utyp_to_info_map`, `utpat_to_info_map`, `variant_to_info_map`, `rul_to_info_map`, `entry_label_to_info_map`, `label_to_info_map`, `mk_uncached`, `mk`.
- **`src/language/statics/StaticsBase.re` (1,578 lines):** `Map.*`, program/mark updaters (`put_exp`, `record_program`, `set_marks_*`, `append_mark_*`), type settling/refinement (`syn`, `settled_typ`, `fixed_typ`, `refined_where_consistent`, `meet_syn_types`, `should_emit_nomeet_mark`, `expectation_mismatch_mark`), `prepend_pat_mark` (repaired **Fault #3**: removed duplicate `Warning.var_is_unused` append), elaboration casts/fixpoint (`cast_unless_equal`, `ascribe*`, `fixpoint`, `fold_patterns_with_modes`).
- **`src/language/statics/Info.re` (731 lines):** all getters (`sort_of`, `cls_of`, `ctx_of`, `ancestors_of`, `id_of`, `marks_of`, `is_error`, `warnings_of`, `is_warning`, `is_typable_term`, `exp_co_ctx`, `pat_ctx`, `pat_constraint`, `is_syntax_error`, `typ_is_constructor_expected`, `get_binding_site`, `pre_labeled_info`). Covered by `Test_Info.re` + new `binding_site_law`.
- **`src/language/statics/Message.re` (93 lines) & `src/haz3lcore/pretty/TypeReadings.re` (256 lines):** `Message.t` payloads and inspector reading projection (repaired **Fault #1** head-only `Redundant` in `TypeReadings.pat`; fuzzed by `every_info_has_valid_reading`).
- **`src/language/statics/Mark.re` (258 lines):** `compare`, `highest`, `is_syntax_error`. Covered by `Test_Mark.re` + new `highest_law`.
- **`src/language/statics/Warning.re` (48 lines):** `type_binding`, `rec_type`, `var_is_unused`. Covered by new laws in `Test_UnusedWarnings.re` and `Test_Statics_TypeLoops.re`.
- **Mode modules:** `MatchedTyp.re` (160 lines: `head`, `atom`, `arrow*`, `poly_pair*`, `prod*`, `list*`, `args`, `constructor`, `ana_ctr_decl`), `TypExpectation.re` (20 lines), `SynTy.re` (8 lines).
- **`src/language/statics/MisfitAscription.re` (350 lines):** `misfits`, `mark`. Covered by `Test_Statics_Tuples`, `Test_LabelSoundness`, `invalid_forms_marked_law`.
- **Error presentation & placement:** `ErrorPrint.re` (637 lines — repaired **Crash #0** and **Fault #1**), `ErrorSites.re` (76 lines — covered by `every_error_is_located`), `ProblemCollection.re` (413 lines), `Diagnostic.re` (181 lines), `CursorInspector.re` (1,555 lines — repaired **Fault #1**, fuzzed by `every_error_is_located`).
- **Supporting helpers:** `Kinding.re` (488 lines), `TypKind.re` (111 lines), `TypeDecl.re` (232 lines), `ConstructorStaticsHelpers.re` (283 lines), `LabeledTupleStaticsHelpers.re` (1,148 lines), `CustomStatics.re` (937 lines), `Ctx.re` (624 lines — repaired **Fault #6**), `CoCtx.re` (115 lines), `ImplicitQuantification.re` (1,410 lines — repaired **Fault #5**), `FunctionSugar.re` (57 lines — repaired **Fault #2**), `FloatLitBits.re` (337 lines), `ConstructorMap.re` (341 lines), `CachedStatics.re` (303 lines).

---

## 4. The Exceptions

1. **`Test_Statics_Properties.re` — `| exception Stack_overflow => true` / `` `Skip ``:**
   - Verdict: **Not justified** (hid genuine infinite loops/stack overflows).
   - **Action taken:** removed in `21a638ba29`; 0 stack overflows occurred across 20 fresh seeds (`1001..1020`) and the full quick suite (**tried**).
2. **`Test_TypeSafety.re:704-745` — discarding `With_unknown_type` / `With_hole`:**
   - Verdict: **Too wide in generator** (discarded 56.2% of draws at seed 42).
   - **Action taken:** tightened `Programs.re` under `unknowns: false` (`3af31fe775`), cutting discards from **56.2% (45/80)** to **2.5% (2/80)** (**tried**).
3. **`Test_Statics_Properties.re` — `qcheck_subexp_synthesis_agrees_disabled` & `qcheck_elab_term_ids_in_user_term_disabled`:**
   - Verdict: **Too wide** (100% disabled because `{}` mints synthetic IDs in elaboration).
   - **Action taken:** left those two documented skips intact and added live laws verifying `errors_belong_to_user_term`, `warnings_belong_to_user_term`, and `every_error_has_a_message` across `arb_exp_full`.
4. **`Test_TypeSafety.re:378-464` — `has_known_fault` (0/80 excused at seed 42, **tried**):**
   - Verdict: **Justified** (tracks #3705 module faults outside our scope).
5. **`Test_Statics_ElabTypes.re:575-586` — `is_lifted_under_poly`:**
   - Verdict: **Justified** (narrow, pinned by `lifted_value_under_poly`).
6. **`Test_Statics_Binders.re` & `Test_Statics_Kinds.re` — `QCheck.assume` preconditions:**
   - Verdict: **Justified** (preconditions of those laws).

---

## 5. The Holes — 21 Planted Mistakes (Before vs. After, Tried)

All 21 mistakes were planted together behind `HAZEL_MUTANT=<id>` in one build, run at seed `42` on the area suites, with all survivors re-run at seeds `101`, `202`, and the entire 10,486-test quick suite (before), and then all non-equivalent mutants re-run at all 3 seeds (`42`, `101`, `202`) on our property suites (after).

| ID | File & Realistic Mistake | Before (Area Suites, Seed 42) | Before (QCheck Properties) | Before (Full 10,486 Quick / 3 Seeds) | After (All 3 Seeds: `42`, `101`, `202`) |
|---|---|---|---|---|---|
| `S1` | `Statics.re` (`ListLit`): omit `NoMeet(List, ...)` mark | Killed (`Statics.TypeBinders:4`, unit) | Survived QCheck | Killed (unit) | **Killed** (all 3 seeds, `Statics.TypeBinders:4`) |
| `S2` | `Statics.re` (`BinOp` `DefinedPoly`): omit `CompareFun` mark | Killed (`Statics.Polymorphism:10`, unit) | **SURVIVED** | Killed (unit) | **Killed** (all 3 seeds, `invalid_forms_marked_law`) |
| `S3` | `Statics.re` (`If`): check `else` branch at `~ana=syn` | Killed (`ImplicitQuantification:19`, unit) | Survived QCheck (`LabelSoundness:420` unit) | Killed (unit) | **Killed** (all 3 seeds, `LabelSoundness:420`) |
| `S4` | `Statics.re` (`Use`): omit `InvalidUseMode` mark | **SURVIVED** | **SURVIVED** | **SURVIVED ALL 10,486 + 3 SEEDS** | **Killed** (all 3 seeds, `use_mode_law`) |
| `S5` | `Statics.re` (`Dot`): omit `DotOperatorRequiresTuple` | Killed (`Statics.Tuples:122`, unit) | **SURVIVED** | Killed (unit) | **Killed** (all 3 seeds, `invalid_forms_marked_law`) |
| `S6` | `Statics.re` (`HintedTest`): omit `ExpectedStringLiteral` | Killed (`ErrorPrint.HintedTest:0`, unit) | **SURVIVED** | Killed (unit) | **Killed** (all 3 seeds, `invalid_forms_marked_law`) |
| `S7` | `Statics.re` (`Ap`): omit `BadTrivAp` mark | Killed (`ErrorPrint shadowed types:0`, unit) | **SURVIVED** | Killed (unit) | **Killed** (all 3 seeds, `invalid_forms_marked_law`) |
| `S8` | `Statics.re` (`TypAp`): omit `TypFunApplyArityMismatch` | Killed (`Statics.ParameterizedTypes:55`, unit) | **SURVIVED** | Killed (unit) | **Killed** (all 3 seeds, `invalid_forms_marked_law`) |
| `S9` | `Statics.re` (`UnOp`): check operand at `~ana=syn` | Killed (`Statics.Types:9`, unit) | **SURVIVED** | Killed (unit) | **Killed** (all 3 seeds, `invalid_forms_marked_law`) |
| `S10` | `Statics.re` (`TupleExtension`): omit `TupleExtensionRequiresTuples` on `e2` | Killed (`Statics.Tuples:191`, unit) | **SURVIVED** | Killed (unit) | **Killed** (all 3 seeds, `invalid_forms_marked_law`) |
| `M1` | `MatchedTyp.re` (`atom`): drop `Parens(ty)` arm | **Equivalent mutant** (dead after `weak_head_normalize`) | — | — | Equivalent (dead code, **read & tried**) |
| `M2` | `MisfitAscription.re` (`mark`): skip `set_marks_label` | Killed (`Statics.Settling:31`, unit) | **SURVIVED** | Killed (unit) | **Killed** (all 3 seeds, `invalid_forms_marked_law`) |
| `I1` | `Info.re` (`marks_of`): return `[]` for `InfoLabel` | Killed (`Statics.Tuples:0`, `Statics.Kinds:126`, unit) | Survived QCheck | Killed (unit) | **Killed** (all 3 seeds, `invalid_forms_marked_law`) |
| `I2` | `Info.re` (`get_binding_site`): drop `typ_is_constructor_expected` guard | **Equivalent mutant** (unreachable on parsed programs) | — | — | Equivalent (**read & tried**) |
| `K1` | `Mark.re` (`highest`): flip `compare` sign | Killed (`Statics.Mark:4`, unit) | **SURVIVED** | Killed (unit) | **Killed** (all 3 seeds, `Test_Mark.highest_law`) |
| `W1` | `Warning.re` (`var_is_unused`): drop `contains_hole` suppression | Killed (`Unused Variable Warnings:20`, unit) | **SURVIVED** | Killed (unit) | **Killed** (all 3 seeds, `Unused Variable Warnings`) |
| `W2` | `Warning.re` (`type_binding`): drop `NonContractive` warning | Killed (`Statics.TypeFunctions:34`, unit) | **SURVIVED** | Killed (unit) | **Killed** (all 3 seeds, `Statics.TypeLoops:32` law) |
| `E1` | `ErrorPrint.re`: return `"(static error)"` on `InvalidUseMode`/`TupleExtensionRequiresTuples` | **SURVIVED** | **SURVIVED** | **SURVIVED ALL 10,486 + 3 SEEDS** | **Killed** (all 3 seeds, `Every error has a place and a message`) |
| `E2` | `ErrorSites.re` (`located`): skip climbing `ancestors_of` | Killed (`ProblemCollection.Collect:11`, unit) | **SURVIVED** | Killed (unit) | **Killed** (all 3 seeds, `every_error_is_located`) |
| `C1` | `CustomStatics.re` (`analyze_argument`): omit `append_mark_exp` on `Failure` | Killed (`Builtins.project_labels:5`, unit) | **SURVIVED** | Killed (unit) | **Killed** (all 3 seeds, `invalid_forms_marked_law`) |
| `Q1` | `StaticsBase.re` (`ascribe_branch`): `ascribe` instead of `cast_unless_equal` | Killed (`Statics.ElabTypes:60`, QCheck) | Killed (`ElabTypes`) | Killed (QCheck) | **Killed** (all 3 seeds, `Statics.ElabTypes`) |

---

## 6. Reuse Audit (New Functions & Generators > 30 Lines)

Per maintainability requirements, every new function or generator over ~30 lines is checked against the nearest existing implementation:

1. **`ImplicitQuantification.binders_have_meet` (`src/language/statics/ImplicitQuantification.re`, repair `5692d16944`, ~80 lines):**
   - Nearest existing: `example_instantiation` right below it (`ImplicitQuantification.re:874`).
   - Why not extended in place: `example_instantiation` picks a single example type per binder by matching one occurrence; checking whether all occurrences of repeated binders across nested `Poly`s admit a common meet requires accumulating a `Typ.t` meet per binder in `~outer_binders` before deciding whether any instantiation exists. Keeping it as a focused helper inside `ImplicitQuantification.re` avoids duplicating `Typ.meet` logic elsewhere.
2. **`Test_ErrorPrint` type-argument suggestion helpers (`gen_simple` + `exists_consistent_instantiation`, `test/Test_ErrorPrint.re`, ~65 lines):**
   - Nearest existing: `gen_reading_the_same` (`test/Test_ErrorPrint.re:76`), which only builds `poly a, b -> ...` types that print alike.
   - Why not extended: testing `type_arguments_message` needs an independent ground-truth solver (`exists_consistent_instantiation` over a tiny algebraic type subset with `Int`/`Bool`/`?`/`Var`/`Arrow`/`Prod`) to decide whether ANY instantiation of `poly` fits `ana`, without calling `ImplicitQuantification` itself.
3. **`Test_UnusedWarnings.gen_binding_case` (`test/Test_UnusedWarnings.re`, ~55 lines):**
   - Nearest existing: `Programs.arb` (`test/Programs.re`) and `AST.gen_exp_full` (`src/menhirParser/AST.re`).
   - Why not extended: `Programs.arb` never generates `theorem`, singleton-lifted labeled patterns, curried function sugar with return annotations, or invalid `Pat.Ap` heads, and cannot pair each generated term with its independent expected-unused set. For general user-ID / no-duplicate checks, `warning_laws` directly reuses `QCheck_Util.arb_exp_full(~fuel=3, ~loose_rules=true, ())`.
4. **`Test_Info.gen_binding_program` & `binding_sites_resolve_to_valid_binders` (`test/statics/Test_Info.re`, ~85 lines total):**
   - Nearest existing: `QCheck_Util.arb_exp` / `arb_exp_full`.
   - Why not used directly: needed focused shadowing between outer `type A = Int` aliases and `type S = + A(...)` sum constructors to exercise `get_binding_site` on constructor declarations vs. type references vs. value/pattern bindings.
5. **`Test_Statics_Properties.every_error_is_located` (~50 lines) and `gen_invalid_form_check` (~75 lines) (`test/statics/Test_Statics_Properties.re`):**
   - Nearest existing: `Test_ProblemCollection.editor_of_src` / `statics_of_editor` (reused directly!) and `QCheck_Util.arb_exp_full` (reused directly for `statics_does_not_crash_full`, `elaboration_laws`, and `error_place_and_message_laws`).
   - Why `gen_error_program` & `gen_invalid_form_check` list forms by hand: `arb_exp_full` produces arbitrary ASTs without knowing which specific `Mark.t` constructor a rule must emit, and does not generate `^^fold(...)` projector syntax in source text.

---

## 7. Verification Results (All Tried)

- **Quick-test budget (all ≤ 0.5 s net, subtracting ~0.98 s Node startup, `QCHECK_SEED=42`):**
  - `Statics.Properties`: `statics_does_not_crash_full` (`~fuel=3, ~quick=30` ≈ 0.10 s; `~items=true, ~quick=25` = 0.07 s); `Elaboration preserves type: all AST forms` (`~quick=25` = 0.09 s); `Every error has a place and a message` (`~fuel=3, ~quick=25` = 0.20 s; `~items=true, ~quick=25` = 0.09 s); `Every error is located and rendered` (`~quick=30` = 0.32 s); `use_mode_law` (`~quick=30` = 0.06 s); `invalid_forms_marked_law` (`~quick=35` = 0.15 s).
  - `Statics.TypeLoops` (`NonContractive` law): 0.16 s. `Statics.Mark` (`highest_law`): 0.02 s. `Statics.Info` (`binding_site_law`): 0.03 s. `Unused Variable Warnings` (2 laws): 0.24 s + 0.19 s. `ErrorPrint unknown types` (`type_argument_suggestion_law`): 0.07 s. `Statics.FunctionSugar` (`sugar_binds_as_fun`, extended): 0.43 s total (~0.10 s added).
  - **Total quick-suite time added:** ~**1.7 s** across 14 quick properties (max single test: 0.32 s net).
- **20 fresh seeds (`1001..1020`, all 8 touched suites, 210 tests/seed):** **20 / 20 passed, 0 failures.**
- **Full quick suite (`HAZEL_TEST_SHARDS=4 bash test/run_node.sh -q`):** **10,516 tests: 0 failed, 16 skipped.**
- **Formatting, strict release checks, and perf budgets:** `make fmt`, `make ci-check`, and `make ci-test-perf` all exited **0**.
- **Performance counts (`bench/perf-compare.sh 862454e091`, counts only):** `significant = false`. Evaluator trampoline steps: `3,530,903 -> 3,530,903` (`+0`, 0 of 74 programs changed). V8 block counts: `let100/cold/statics` `343,984 -> 343,684` (`-0.1%`), `let500/cold/statics` `1,904,794 -> 1,903,294` (`-0.1%`), `let500/edit/statics` `13,979,648 -> 13,978,148` (`-0.0%`), `rich/cold/statics` `172,995 -> 173,074` (`+0.0%`), `eval-bench/incr` and `eval-bench/plain` `+0.0%`.
