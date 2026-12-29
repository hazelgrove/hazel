# Type Checking, Errors, and Warnings: Test Reading and Survey

Base commit: `origin/dev` at `862454e091`. Branch: `finish/tests-statics`.
Every claim below marks whether it was **tried** (run with `haz3ltest`, `hazel analyze`, or `bench/perf-compare.sh`) or **read** (from source code).

Scope: `Statics`, `StaticsBase`, `Info`, `Message`, `Mode` (`MatchedTyp`, `TypExpectation`, `SynTy`), errors (`Mark`, `ErrorPrint`, `ErrorSites`, `MisfitAscription`, `TypeReadings`, `ProblemCollection`, `CursorInspector`), warnings (`Warning`, `CoCtx`, `FunctionSugar`), and supporting statics helpers (`Kinding`, `TypKind`, `TypeDecl`, `ConstructorStaticsHelpers`, `LabeledTupleStaticsHelpers`, `CustomStatics`, `Ctx`, `ImplicitQuantification`, `FloatLitBits`, `ConstructorMap`, `CachedStatics`).

Left alone (excluded by brief): `Reassociate`, `Settle`, and printing of unfinished programs (#2888); modules and signatures (#3705, `ModuleHelpers`, `mod_to_info_map`, `sig_to_info_map`, `mpat_to_info_map`); long-program incremental layout/cells/outline/worker; proofs and derivations (`Drv*`, `ProofObject`, `Theorem` proofs); and pattern matching/coverage internals (already surveyed on `finish/tests-patterns`).

---

## Page for the Maintainer

Worst first. All faults below were **tried** on `origin/dev` (`862454e091`).

### Real Faults Found on `dev`

1. **`NoMeet` under any non-`SynSwitch` unknown expected type (`?` or `Unknown(Internal)`) prints `error: (static error)` in `ErrorPrint`/CLI and `"Type error"` in `CursorInspector` (`src/haz3lcore/TyDi/ErrorPrint.re:284-305`, `src/web/app/inspector/CursorInspector.re:397-417`).**
   - Smallest programs (**tried** with `hazel analyze`):
     ```hazel
     (if true then 1 else "a") : ?
     (case true | true => 1 | false => "a" end) : ?
     (?)(if true then 1 else "a")
     ```
   - On `dev`: `ErrorPrint` and `hazel analyze` report `error: (static error)` on the `if`/`case` expression; `CursorInspector` renders `Type error`.
   - Cause: `If` and `Match` call `ConstructorStaticsHelpers.syn_marks_match`, which emits `Mark.NoMeet(Id, tys)` whenever branches have no meet — even when `ana` is `Unknown(Hole(EmptyHole))` or `Unknown(Internal)` rather than `Unknown(SynSwitch)`. Both `ErrorPrint.core_mark_string` and `CursorInspector.core_mark_err_view` only format the inconsistent-branch message when `Typ.is_syn_switch(ana)`; for any other `ana` consistent with `Unknown(Internal)`, `Typ.meet(ctx, ana, syn)` returns `Some(_)` and both fall through to the generic `"(static error)"` / `"Type error"` stub.
   - Design rule questioned: every error must carry a specific, user-readable message explaining the inconsistency — never an internal placeholder — and the error message should not degrade when a term is placed under `: ?` or inside an unknown-type call.

2. **`FunctionSugar.add_binder_infos` duplicates `warnings` and `marks` from the function name `f` onto every `Ap` spine node and the outer `Asc` (`src/language/statics/FunctionSugar.re:26-41`).**
   - Smallest program (**tried** with `hazel analyze --warnings`):
     ```hazel
     let f(x)(y) : Int = x in 1
     ```
   - On `dev`: reports **4** separate `warning: unused variable: f` warnings (on `f` at 1:5, `(x)` at 1:6, `(y)` at 1:9, and `:` at 1:13), plus `unused variable: y`. Any error mark on `f` is similarly cloned onto every `Ap` and `Asc` wrapper on the binder spine.
   - Cause: `binder_info` spreads `{ ...f_info, cls: Cls.Pat(ApFunc), ty: f_info.ana, syn_ty: f_info.ana }` without clearing `marks: []` and `warnings: []`.
   - Design rule questioned: one syntactic binder has one warning and one error, not one copy per curried parameter group plus return annotation.

3. **`StaticsBase.prepend_pat_mark` duplicates `UnusedVar` on `Pat.Ap` heads (which do not even bind variables) and overrides `~warn_unused=false` (`src/language/statics/StaticsBase.re:1072-1097`, called from `src/language/statics/Statics.re:4802`).**
   - Smallest programs (**tried** with `hazel analyze --warnings`):
     ```hazel
     case 1 | f(x) => 0 | _ => 1 end
     theorem f(x) = true in 0
     ```
   - On `dev`: `case 1 | f(x) => 0 | _ => 1 end` emits `warning: unused variable: f; unused variable: f` (twice on the same node, even though `Pat.Ap`'s head binds nothing in `ctx` or `Pat.bindings`), and `theorem f(x) = true in 0` emits `warning: unused variable: f` despite `Theorem` explicitly passing `~warn_unused=false`.
   - Cause: `prepend_pat_mark` defaults `~warnings=info.warnings` (which already includes `UnusedVar` from `add`), then unconditionally appends `Warning.var_is_unused(info.co_ctx, name)` a second time without checking `warn_unused`. Additionally, `Pat.Ap` checks `fn` with `~is_ap_head=true` while leaving `~warn_unused` unchanged, even though a pattern-application head never binds a variable.
   - Design rule questioned: unused-variable warnings must only fire once, only on variables actually bound by the pattern, and must respect `~warn_unused=false`.

4. **Singleton-lifted pattern drops its `UnusedVar` warning from its own `InfoPat` and leaves it on a phantom fresh `Id` not present in the user term (`src/language/statics/Statics.re:4227-4252`).**
   - Smallest program (**read** and **tried**):
     ```hazel
     let a : (a=Int) = (a=1) in 2
     ```
   - On `dev`: `lift_into_singleton` in `upat_to_info_map` creates a synthetic `original = Pat.fresh(term)` copy, clears `marks: []` on `original`, forgets to clear `warnings: []` on `original`, and forgets to pass `~warnings=entry.warnings` to `lifted`. Thus `Statics.Map.warning_ids` contains a phantom ID absent from the user AST (CLI only locates it by climbing `ancestors`), while `Info.warnings_of` at `a`'s real ID is `[]` (invisible to `CursorInspector`).
   - Design rule questioned: every error and warning must live on an ID belonging to the user term, not on a synthetic copy.

5. **`ImplicitQuantification.type_arguments_message` emits a false `@<...>` suggestion for non-linear polymorphic types that cannot fit `ana` at any type argument (`src/language/statics/ImplicitQuantification.re:847-958`).**
   - Smallest program (**tried** with `hazel analyze`):
     ```hazel
     let id : a -> a = fun x -> x in let g : Int -> Bool = id in g
     ```
   - On `dev`: reports `error: id has type a -> a; it needs a type argument, e.g. id@<Int>`. That suggestion is false: `id@<Int>` has type `Int -> Int`, which does not fit `Int -> Bool`; no type argument makes `a -> a` consistent with `Int -> Bool`.
   - Cause: `type_arguments_message` instantiates every `poly` binder to `Unknown(Internal)` (`? -> ?`) and checks `Typ.is_consistent(ctx, ? -> ?, Int -> Bool)` (`true`), without verifying that instantiating with the inferred concrete arguments actually fits `ana`.
   - Design rule questioned: a suggested fix in a type error message must actually satisfy the expected type.

6. **Crash risk in `Ctx.add_ctrs_with_params` (`src/language/statics/Ctx.re:475`):** calls `List.hd_exn(ann.ids)` on every `ConstructorMap.Variant`, raising `Failure("hd")` on any `Variant` carrying `ConstructorMap.empty_variant_ann` (`ids = []`) (**read**).

7. **Other doubtful items / design questions (read, noted in Section 3):**
   - `Typ.Parens` and `TPat.Parens` copy inner error marks onto the parens node (`let x : (Unbound) = 1 in x` reports **2** errors, **tried**; pinned by `Test_Statics_Kinds.re:1687, 1719-1720`).
   - `ErrorPrint.pat_marks_to_string` (`ErrorPrint.re:494-508`) and `CursorInspector.pat_marks_err_view` (`CursorInspector.re:1152-1193`) only recognize `Redundant` and `ExpectedConstructor` when they sit at the head of `marks`; if another mark is prepended or they are appended after `DuplicateVar`/`DuplicateLabel`/`IsMulti`, `Mark.highest` selects `Redundant`/`ExpectedConstructor` and falls through to `"(static error)"` / `"Type error"`.
   - `ImplicitQuantification.is_implicit_tpat` (`:20-23`) uses `List.for_all(TPat.binders_of(tp), ...)`, which is vacuously `true` on `TPat.Tuple([])`.
   - `Ctx.filter_shadowed` (`Ctx.re:535-558`) conflates `LivelitEntry`, `VarEntry`, and `ConstructorEntry` into one `term_set`.
   - `CoCtx.of_bindings` (`CoCtx.re:101-114`) allows duplicate keys on duplicate pattern bindings.
   - `TypKind.apply_slots_kind` (`TypKind.re:55-60`) hardcodes `Type` for deferred slots instead of reading the expected parameter kind; `TypKind.of_param_count` throws on negative count.
   - `CustomStatics.retype_argument` (`CustomStatics.re:306-318`) resets `marks: []` on the argument tuple; `custom_statics_deferred_ap` skips tuple/table/expected-label/duplicate-label checks on already-supplied arguments.

### Biggest Testing Holes (Before Planting)

1. **No property test checks "every error has a place and a message":** `Test_ErrorPrint.re` has only one narrow QCheck test (on two synthetic `poly` types reading differently). Zero property tests check `ErrorPrint.all`, `ErrorPrint.string_of_marks`, `ErrorPrint.term_string_of`, `ErrorSites.located`/`drawn`, `TypeReadings`, `ProblemCollection`, or `CursorInspector` across random programs — which is why Fault #1 (`error: (static error)`) went completely unnoticed.
2. **No property test checks warnings (`UnusedVar`, `NonContractive`):** `Test_UnusedWarnings.re` is 100% hand-written unit tests, which is why Faults #2, #3, and #4 (4× duplicate `unused variable: f`, 2× `unused variable: f` on `Pat.Ap`, phantom ID warnings on lifted singleton patterns) all went unnoticed.
3. **"No term raises an exception" (`qcheck_statics_does_not_crash`) catches `Stack_overflow => true` AND uses `QCheck_Util.arb_exp`, which never draws `Asc`, `Use`, `HintedTest`, `Invalid`, `MultiHole`, `Parens`, `Projector`, `Nat`, `SInt`, `DeferredAp` (multi-arg), `ModuleExp`, `TypAbs`, `Rec`, `ProdProjection`, `ProdExtension`, or `Rul`.** `QCheck_Util.arb_exp_full` already exists and covers every AST constructor, yet `Test_Statics_Properties` never uses it.
4. **Over half (56.25%, 45/80) of `TypeSafety`'s "complete" programs are discarded as `With_unknown_type` or `With_hole` (**tried** at seed 42).** Only 35/80 are actually compared, and only 8/80 are stepped to the end.
5. **Two core properties in `Test_Statics_Properties.re` are permanently disabled (`Alcotest.skip()`):** `qcheck_subexp_synthesis_agrees_disabled` and `qcheck_elab_term_ids_in_user_term_disabled`.

### Exception Verdicts (Summary — details in Section 4)

| Exception | Location | Excused (Seed 42) | Verdict |
|---|---|---|---|
| `Stack_overflow => true` / `` `Skip `` | `Test_Statics_Properties.re:12, 19` | Measuring next | **Not justified** (hides real loops/overflows) |
| `qcheck_subexp_synthesis_agrees_disabled` | `Test_Statics_Properties.re:233` | 100% (disabled) | **Too wide** (superseded in part by `Test_Statics_ElabTypes`, but disabled test gives false impression) |
| `qcheck_elab_term_ids_in_user_term_disabled` | `Test_Statics_Properties.re:310` | 100% (disabled) | **Too wide** (disabled due to empty module `{}`; check user-term error/warning IDs directly) |
| `TypeSafety` discarding `With_unknown_type` / `With_hole` | `Test_TypeSafety.re:704-745` | 45 / 80 (56.25%) | **Too wide** (generator with `unknowns: false` should produce far more complete programs) |
| `TypeSafety` `has_known_fault` | `Test_TypeSafety.re:378-464` | 0 / 80 (0%) | **Justified** (tracks #3705 module faults outside our scope; 0 excused on current `Programs`) |
| `ElabTypes` `is_lifted_under_poly` | `Test_Statics_ElabTypes.re:575-586` | Read (pinned by `known_fault`) | **Justified** (narrow, pinned by `lifted_value_under_poly`) |
| `Statics.Binders` `QCheck.assume(binds_its_names)` | `Test_Statics_Binders.re:121, 133` | Read (law precondition) | **Justified** |
| `Statics.Kinds` `QCheck.assume(List.is_empty(errors(m)))` etc. | `Test_Statics_Kinds.re:938, 951, 1059, 1333` | Read | **Too wide** if high discard rate (check counts) |

---

## 1. The Approach

### What the Area Promises (in one sentence)

Given any Hazel term (finished or unfinished, well-typed or ill-typed), `Statics` terminates without raising an exception, assigns every term an `Info.t` whose elaborated type agrees with runtime evaluation on complete programs, marks every static/syntax error on a located user term with a specific human-readable message, and attaches accurate warnings without duplication.

### Core Properties Needed vs. What Exists

| Promise / Property | Existing Test(s) | Independent Judge? | Gap / Weakness |
|---|---|---|---|
| **Type soundness (progress + preservation)** | `Test_TypeSafety` (`Progress and preservation for complete programs`) | **Yes**: independent `ElabTypes.type_of` + `Evaluator` + `Stepper` | 56% of draws discarded as incomplete; `Programs.re` omits `Use Float/Nat/SInt`, `Cons`/`ListConcat`, `FixF`, `PolyEq`, label builtins, `Rec`, `ProdProjection`/`ProdExtension` |
| **Elaborated term has the recorded type** | `Test_Statics_ElabTypes`, `Test_Statics_Properties` (`Elaboration preserves type`) | **Yes** (`ElabTypes.type_of` is independent; `Properties` re-runs `Statics.mk`) | `Properties` uses `arb_exp` (missing many forms); `ElabTypes.type_of` returns `None` for `custom_statics`, `Use`, `LivelitName`, `LabelLit`, `Invalid`, `MultiHole` |
| **No term raises an exception in `Statics.mk`** | `Test_Statics_Properties.qcheck_statics_does_not_crash` | **Yes** (crash oracle) | Catches `Stack_overflow => true`; uses `arb_exp` instead of `arb_exp_full(~loose_rules=true)` |
| **Every error has a place (in user term & `Measured`)** | **Missing** (only `Test_Statics_FunctionSugar` checks surface IDs on sugar unit tests; `Test_ProblemCollection` unit tests) | — | **HOLE**: nothing checks `error_ids` / `warning_ids` are user-term IDs or located by `ErrorSites.located` on random programs |
| **Every error has a real message (no `"(static error)"`, `"(internal)"`, crash)** | **Missing** (`Test_ErrorPrint` only has 1 narrow QCheck on `poly` text collision + unit tests) | **Yes** (`ErrorPrint` / `TypeReadings` / `CursorInspector` check `Statics` output) | **HOLE**: allowed Fault #1 (`(if true then 1 else "a") : ?` -> `"(static error)"`) |
| **Every `Info` has a valid `Message` payload matching its sort** | **Missing** | **Yes** (`TypeReadings.exp`/`pat` raises `failwith` on mismatch; `CursorInspector` emits `"(internal)..."`) | **HOLE**: nothing fuzzes `TypeReadings` / `ErrorPrint` / `CursorInspector` on random `Info` maps |
| **Every invalid token / wrong type keeps its mark** | `Test_Statics_Marks` (`a_wrong_type_stays_wrong`, `every_invalid_name_has_an_error`, `a_signature_name_error_ignores_the_type`) | Partial (compares alone vs inside, and `MakeTerm` vs `Statics`) | Strong for types & invalid tokens; does not test expression-level marks (`Use`, `Dot`, `HintedTest`, `BinOp`, `UnOp`, `ListLit`, `TupleExtension`, `BadTrivAp`, `TypAp`, `CustomStatics`) |
| **Warnings are accurate, located, and non-duplicated** | **Missing** (`Test_UnusedWarnings` has unit tests only; `NonContractive` only unit tests in `Test_Statics_TypeLoops`) | **Yes** (independent free-var / binding walk vs `Warning.UnusedVar`) | **HOLE**: allowed Faults #2, #3, #4 |
| **`Mark.highest` / `Mark.is_syntax_error` laws** | `Test_Mark` (unit tests only) | Unit tests | Pin priority order & serialization; no property over real `Statics` multi-mark nodes |
| **`Info` getters & `StaticsBase.Map` queries** | `Test_Info`, `Test_StaticsBase` (unit tests only) | Unit tests | Good unit coverage of getters; no property checking `error_ids`/`warning_ids`/`ancestors_of`/`ctx_of` consistency on random terms |
| **Type-only pass agrees with full pass** | `Test_Statics_Let.type_only_law` | Compares `only_type=true` vs `only_type=false` | Good; custom `gen_labeled` generator (100 cases) |
| **Recursive binder / fixpoint semantics** | `Test_Statics_Binders` (5 laws) | **Yes** (evaluator + `ElabTypes`) | Good (1000 cases each) |
| **Kinding, normalization, loops, alpha-renaming, alias constructors, implicit quantification, labels** | `Test_Statics_Kinds`, `EntrySpellings`, `TypeLoops`, `TypeBinders`, `TypeEquality`, `AlphaRenaming`, `AliasConstructors`, `ImplicitQuantificationLaws`, `LabelSoundness` | Mostly independent (`TypReference`, `Evaluator`, explicit vs implicit) | Thorough in their specialized domains |

---

## 2. The Inputs (Measured Counts & Gaps)

### Measured Full-Run Counts on `dev` (`862454e091`, `QCHECK_SEED=42`, **tried**)

- **`TypeSafety`** (`Progress and preservation for complete programs`, 80 tried):
  - **35 / 80 (43.8%) compared**, **45 / 80 (56.2%) discarded as `With_unknown_type` or `With_hole`**, 0 `Marked`, 0 `Known_fault`, 0 `Too_long`.
  - Of the 35 compared: 8 stepped to the end, 21 with quantifier left out, 17 with type function at two types, 4 at a type with labels, 3 with a case without rules, 9 with a test.
  - Edits (1,600 total = 80 × 20): **378 (23.6%) compared without error**, 838 (52.4%) marked with error, 384 (24.0%) discarded with unknown type or hole, 0 known fault, 0 too long.
- **`Statics.Properties`** (68 tests run):
  - `Elaboration preserves type: programs that run`: **1,000 tried**, 613 with a quantifier left out.
  - `Elaboration preserves type: any expressions`: **1,000 tried**, only **2** with a quantifier left out.
  - `Statics does not crash`: 10,000 tried on `QCheck_Util.arb_exp(~minimal_idents=true, 50)` (silently catches `Stack_overflow`).
  - `Statics resolves every type to the bindings it names`: 15 quick + 3,000 slow on `arb_exp`.
  - `Every constructor that nothing declares is marked`: 1,000 slow on `arb_exp`.
  - 2 properties skipped (`qcheck_subexp_synthesis_agrees_disabled`, `qcheck_elab_term_ids_in_user_term_disabled`).
- **`Statics.Marks`** (21 tests run):
  - `a_wrong_type_stays_wrong`: **1,500 tried** — well balanced across 10 error kinds (107–271 each) and 15 contexts (18–283 each; `sig let` lowest at 18).
  - `every_invalid_name_has_an_error`: **1,500 tried** — all 6 tokens (202–353 each) and all 8 sorts (53 `label` to 469 `tpat`).
  - `a_signature_name_error_ignores_the_type`: **1,500 tried**.
- **`Statics.Binders`**: 5 laws, **1,000 tried** each (note: `idle_recursion_is_a_let` and `unrolls` use `QCheck.assume(binds_its_names)`).
- **`Statics.Let`**: `type_only_law`: **100 tried**; `uses_see_binder_types`: **100 tried**.

### What Existing Generators Never or Hardly Draw (**read** from `src/menhirParser/AST.re` and `test/Programs.re`)

1. **`QCheck_Util.arb_exp`** (`AST.gen_exp_sized`, used by ALL of `Test_Statics_Properties`):
   - **Never draws (0%):** `Asc(e, t)`, `Use(typ, body)`, `HintedTest(e, hint)`, `Invalid(token)`, `MultiHole(tms)`, `Parens(e)`, `Projector`, `Undefined`, `BuiltinFun`, `ModuleExp`, `Theorem`, `Forall`, `ProofObject`, `Nat` / `SInt` atoms, multi-argument `DeferredAp` (only draws `ApExp(e, Deferral)`), `TypAbs`, `Rec`, `ProdProjection`, `ProdExtension`, `Rul`.
   - Meanwhile **`QCheck_Util.arb_exp_full`** (`AST.gen_exp_full`) already exists and covers ALL Menhir AST constructors (and `~loose_rules=true` covers `Rul`, `~items=true` covers `Mod`/`Sig` items).
2. **`Programs.arb`** (`test/Programs.re`, used by `TypeSafety` and `Statics.Properties`):
   - **Never draws (0%):** `Use` with `Float`/`Nat`/`SInt` (only `use Int`), `Nat` and `SInt` literals/types, `FixF` directly, `Cons` (`::`) and `ListConcat` (`@`) in expressions, `PolyEq` (`==`/`!=`) on functions or arbitrary types, `UnOp` negation on Float/SInt/Bool (`!`), custom-statics label builtins (`project_labels`, `select_labels`, `omit_labels`, `omit_all_labels`, `group_by_label`, `to_lvs`), multi-binder `typfun a, b -> ...`, direct `rec R -> ...`, `ProdProjection` (`T.a`), `ProdExtension` (`T ... U`), `Invalid`/`MultiHole` tokens, non-contractive `type T = T`.
   - With `unknowns: false` (`TypeSafety`), **56.25%** of draws still contain `?` or holes (mostly via `option_bind`, 8% unannotated `[]`/`None`/`Some`, `Param` fallback `?`, `Void` `(? : Void)`).
3. **`Test_ErrorPrint.re`**:
   - Its only QCheck generator (`gen_reading_the_same`) draws synthetic `poly` arrow types over `a, b, c, Int, ?` only — **0%** of real `Statics.mk` error maps, **0%** of `Mark.t` variants other than `reads_alike`.

---

## 3. Function-by-Function Inventory of the Area

Every module below was **read** with its `.rei` and callers. Excluded areas (`ModuleHelpers`, `Drv*`, `Proof*`, `Coverage` internals) are omitted.

### `src/language/statics/Statics.re` (6,795 lines)
- **`Written.{start, put, lookup_typ, publish}` (:15-45):** Batches `InfoTyp` insertions in a `Hashtbl` during large-type traversals. Must `publish` before switching sorts or marking earlier infos. Covered indirectly by `Test_Statics_Kinds`, `Test_TypWalk`.
- **`product` (:80-121):** Caches head/labels/`to_apply` per type scope for dot projections. Covered by `Test_Statics_Kinds`, `Test_Statics_EntrySpellings`.
- **`custom_statics_of_head` (:126-181):** Identifies `Var` or `BuiltinFun` heads with custom tuple-operation statics. Covered by `Test_Statics_BuiltinsTupleOperations`.
- **`has_branch_of_unknown_type` (:185-199):** Checks if any value-position branch has `MayBeTuple` head (prevents premature singleton lifting). Covered by `Test_LabelSoundness`.
- **`cast_in_program` (:204-222):** Applies `ascribe_parts` and updates `Info.program` for every changed node. Covered by `Test_Evaluator_Incremental`, `Test_Statics_ElabTypes`.
- **`ascribes_all_variables` (:228-249) & `parts_type_ignores` (:265-322):** Decides which subexpressions can be skipped under `~only_type=true`. Checked by `Test_Statics_Let.type_only_law`.
- **`any_to_info_map` (:364-415) & `multi` (:416-438):** Dispatches across all `Any.t` sorts (returns empty under `only_type`). Covered by `Test_Statics_Marks`, `Test_Statics_MultiHole`.
- **`uexp_to_info_map` (:616-705) & `uexp_to_info_map_core` (:706-3961):** Core bidirectional expression checker + elaborator + implicit quantification wrapper + singleton label lifter.
  - `add` (:725-824): computes `Typ.meet(ctx, ana, elab_syn_ty)`, emits `ExpectationMismatch` unless `~mark_mismatch=false`, constructs `Message.Exp`, settles `elab_syn_ty` and inserts cast to `ana` on mismatch (or `~refined_by_ana`).
  - `lift_into_singleton` (:897-955) & `refused_literal` (:960-1007): lifts values into `(l=ty)` singleton tuples; copies marks onto user term ID and clears `marks: []` & `warnings: []` on synthetic `original`.
  - **Doubts / findings:**
    - `If` (:3367-3397) and `Match` (:3398-3580) emit `NoMeet(Id, ...)` even when `ana` is `Unknown(Hole(EmptyHole))` or `Unknown(Internal)` -> **Real Fault #1** (`ErrorPrint` outputs `"(static error)"`).
    - `DynamicErrorHole` (:1538-1549) copies `e.marks` onto itself (double-reporting on dynamic error holes).
    - `LivelitName` (:1280-1290) emits `Free(name)` (never `IsLivelitName`); `Ap(_, LivelitName, arg)` (:2297-2355) drops unexpanded `arg` marks? No, `go` marks `arg`, but `expand` output is not re-checked.
    - `Let` with `FunctionSugar` (:2835-2857): calls `FunctionSugar.add_binder_infos`, which clones `f`'s `warnings` and `marks` -> **Real Fault #2**.
    - `Match` `add_pattern_redundancy` (:3534-3548): uses `List.nth_exn` and `Id.Map.find_exn`; passes `~warnings=[]` to `prepend_pat_mark`, which still re-adds `UnusedVar` on `Var` patterns.
    - `Use` (:3647-3701): emits `InvalidUseMode` only if `typ.user_term` is not `Unknown(Internal)` — note: `use ? in 1` has `Unknown(Hole(EmptyHole))`, so `use ? in 1` emits `InvalidUseMode`! (Check if intended.)
- **`upat_to_info_map` (:3962-5003):** Core bidirectional pattern checker + elaborator + constraint builder + singleton lifter.
  - **Doubts / findings:**
    - `lift_into_singleton` (:4227-4274): clears `marks: []` on `original`, forgets to clear `warnings: []` and forgets `~warnings=entry.warnings` on `lifted` -> **Real Fault #4**.
    - `Ap` (:4768-4847): checks `fn` with `~is_ap_head=true` (still generates `UnusedVar` on `Var` heads even though `Pat.Ap` head binds nothing!) and calls `prepend_pat_mark(fn', ExpectedConstructor, ())` without `~warnings=[]` -> **Real Fault #3** (double `UnusedVar` + ignores `~warn_unused=false`).
    - `ListLit` (:4400-4486) & `Cons` (:4487-4555): two-pass sibling refinement; `Cons` only refines `hd -> tl` (known asymmetry noted in `patterns.md`).
- **`utyp_to_info_map` (:5004-5027), `utyp_to_ty_and_info_map` (:5028-5040), `type_decl_to_info_map` (:5041-5067), `mark_own_entries` (:5068-5098), `resolved_utyp_to_info_map` (:5099-5920):** Type checking, kinding, cycle detection, and `InfoTyp` creation.
  - **Doubts:** `Typ.Parens` / `Projector` (:5652-5662) copies `inner_info.marks` onto the wrapper (2 errors for `(Unbound)` — pinned in `Test_Statics_Kinds.re:1687`).
- **`utpat_to_info_map` (:5921-6205):** Type pattern checking (base-type shadowing, duplicate binders, `Param` only at alias head).
  - **Doubts:** `Parens` recurses in `status_for_node` (duplicates error on `(1)` and `1`).
- **`variant_to_info_map` (:6206-6244), `rul_to_info_map` (:6245-6282), `entry_label_to_info_map` (:6544-6573), `label_to_info_map` (:6574-6651):** Sum variants, stranded rules, tuple/projection labels.
  - **Doubts:** `label_to_info_map` on `MultiHole(tms)` appends `BadLabel(tm)` to every `tm` via `append_mark_any`; if `tm` is a `TPat`, `ErrorPrint.tpat_mark_string` returns `"(static error)"`.
- **`mk_uncached` (:6681-6702) & `mk` (:6760-6795):** Top-level entry point with `Core.Memo.general` (`cache_size_bound=1000`) and `FloatLitBits` signed-zero guard. Covered by `Test_Statics_MemoKey`.

### `src/language/statics/StaticsBase.re` (1,578 lines)
- **`Map.*` (:4-265):** `empty`, `lookup`, `add_info`, `add_missing_info`, `error_ids`, `warning_ids`, `refs_in`, `bound_in`, `parent_ci_of`, `parent_term_of`, `binding_site_of`, `ids_referencing_binding`, `var_highlight_ids`, `enclosing_let_of_binding`, `lookup_{exp,pat,typ}`, `kind_found`, `kind_of`, `ty_of`, `update_exp`, `replace_exp`, `ctx_of`, `ancestors_of`. Covered by `Test_StaticsBase`, `Test_VarHighlight`, `Test_Info`, `Test_Statics_Kinds`.
- **Program/mark updaters (:267-538):** `put_exp`, `record_program`, `in_program`, `set_marks_{exp,pat,label}`, `append_mark_{exp,typ,any}`, `map_m`, `map_m2`. Note: `append_mark_any` ignores `Sig(_)`.
- **Type settling & refinement (:540-1071):** `syn`, `settled_typ`, `fixed_typ`, `same_type_function`, `refined_where_consistent`, `binder_typ`, `refined_by_binder`, `refined_by_ana`, `meet_syn_types`, `patch_syn_tys_exp`, `should_emit_nomeet_mark`, `syn_ana_ok_common`, `expectation_mismatch_mark`. Covered by `Test_Statics_Binders`, `Test_Statics_ElabTypes`, `Test_Statics_Settling`.
- **`prepend_pat_mark` (:1072-1097):** Prepends mark to `Info.pat`, resets message to `Default`, wraps constraint in `Hole`. **Fault #3:** duplicates `UnusedVar` and ignores `warn_unused`.
- **Elaboration casts & fixpoint (:1099-1540):** `embedded_typ`, `cast_unless_equal`, `ascribe`, `ascribe_parts`, `ascribe_argument`, `ascribe_element`, `ascribe_argument_of`, `ascribe_constructor`, `ascribe_pat`, `casts_to`, `cast_param`, `without_idle_types`, `settled_elem_typ`, `carried_elem_typ`, `ascribe_branch`, `with_casts`, `add_cast`, `fixpoint`, `without_inserted_casts`, `without_inserted_ascription`, `fold_patterns_with_modes`. Covered by `Test_Statics_ElabTypes`, `Test_Statics_EmbeddedTypes`, `Test_Statics_Binders`, `Test_Evaluator_Casts`.

### `src/language/statics/Info.re` (731 lines)
- `singleton_label_inferences`, `sort_of`, `refine_sort_from_mold`, `class_of`, `cls_of`, `is_type_variable`, `is_type_parameter`, `cls_label`, `any_of`, `ctx_of`, `ctx_of_mark`, `typ_ctx_of`, `map_exp_ctx`, `map_pat_ctx`, `map_ctx`, `all_ancestors_of`, `ancestors_of`, `parent_id_of`, `id_of`, `marks_of`, `is_error`, `warnings_of`, `is_warning`, `is_typable_term`, `exp_co_ctx`, `exp_probe_targets`, `pat_probe_targets`, `pat_ctx`, `pat_constraint`, `is_syntax_error`, `is_label`, `projector_kind_of`, `typ_is_constructor_expected`, `get_binding_site`, `pre_labeled_info`.
- Covered by `Test_Info.re` (unit tests only, 1,009 lines). No property tests.

### `src/language/statics/Message.re` (93 lines) & `src/haz3lcore/pretty/TypeReadings.re` (256 lines)
- `Message.re`: pure data types (`part`, `ok_ana`, `ok_common`, `exp`, `pat`, `underdetermined_typ`, `ok_typ`, `ok_tpat`, `t`).
- `TypeReadings.re`: translates `Info.exp` / `Info.pat` + `Message.t` into inspector readings (`types`, `mark`, `suggestion`, `lifted_ty`, `introduced_labels`, `reordered`).
  - **Doubt:** `TypeReadings.exp` (:202) and `TypeReadings.pat` (:242) call `failwith("expected Message.Exp")` / `failwith("expected Message.Pat")` if `message` has wrong variant; `TypeReadings.pat` (:225) only strips `Redundant` if it is at the head of `info.marks`. Covered only indirectly by `Test_CursorInspector.re`.

### `src/language/statics/Mark.re` (258 lines)
- `compare` (:157), `highest` (:161), `is_syntax_error` (:226).
- Declaration order of `Mark.t` defines priority via `Variants.to_rank`.
- Covered by `Test_Mark.re` (unit tests). Note: `is_syntax_error(Sort.TPat, ...)` returns `false` (#3336).

### `src/language/statics/Warning.re` (48 lines)
- `type_binding` (:21): warns `TPat(NonContractive)` when `Typ.non_contractive` finds a loop.
- `rec_type` (:34): warns `Typ(NonContractive)` on the specific `rec` binder that loops.
- `var_is_unused` (:43): warns `Pat(UnusedVar)` unless `_`-prefixed, `CoCtx.contains_hole`, or referenced in `co_ctx`.
- Covered by `Test_UnusedWarnings.re` (unit tests only) and `Test_Statics_TypeLoops.re` (unit tests). **Zero property tests.**

### Mode Modules: `MatchedTyp.re` (160 lines), `TypExpectation.re` (20 lines), `SynTy.re` (8 lines)
- `MatchedTyp`: `head`, `atom`, `arrow`, `arrow_tolerant`, `poly_pair`, `poly_pair_tolerant`, `prod_strict`, `prod`, `list_strict`, `list_tolerant`, `args`, `constructor`, `ana_ctr_decl`.
  - Covered indirectly by `Statics` suites and `Test_TypForms`. No dedicated unit tests for `MatchedTyp.atom`/`arrow`/`args`/`constructor`.
- `TypExpectation`: `TypeExpected`, `AnyKindExpected`, `ProductExpected`, `ConstructorExpected`, `VariantExpected`.
- `SynTy`: `meet_of`, `unknown_internal`.

### `src/language/statics/MisfitAscription.re` (350 lines)
- `misfits` (:34-289) & `mark` (:291-350): localizes type mismatches on ascribed expressions/patterns to the smallest disagreeing sub-type and marks unexpected labels on ascribed tuple types.
- Covered indirectly by `Test_Statics_Tuples`, `Test_LabelSoundness`, `Test_ErrorPrint`. No direct property test ensuring `MisfitAscription.mark` always leaves a mark when returning `(true, _)`.

### Error Presentation & Placement: `ErrorPrint.re` (637 lines), `ErrorSites.re` (76 lines), `ProblemCollection.re` (413 lines), `Diagnostic.re` (181 lines), `CursorInspector.re` (1,555 lines)
- `ErrorPrint`: `Print.{seg, term, reads_alike, typ_among, typ}`, `string_of_parts`, `string_of_marks`, `term_string_of`, `all`.
  - **Fault #1** (`core_mark_string` returns `"(static error)"` on `NoMeet` under non-`SynSwitch` unknown `ana`).
  - **Doubts:** `pat_marks_to_string` (:494-508) only checks head for `Redundant`/`ExpectedConstructor`; `InfoSig`/`InfoMPat` delegate to `exp_mark_to_string` which returns `"(internal)"` for `ExpectedSignatureName`; `term_string_of(Secondary)` calls `failwith`.
- `ErrorSites`: `located`, `enclosing_parens`, `drawn`. Covered by `Test_ProblemCollection` unit tests. No property tests.
- `ProblemCollection`: `make_problem_context`, `collect_category`, `collect_all_problems`, `make`. Covered by `Test_ProblemCollection` (unit tests).
- `CursorInspector`: mirrors `ErrorPrint` for VDOM rendering; shares **Fault #1** (`"Type error"` on `NoMeet` under `?`) and `pat_marks_err_view` head-only `Redundant`/`ExpectedConstructor` pattern.

### Supporting Statics Helpers (summarized from full read)
- **`Kinding.re` (488 lines):** `kind_of_typ`, `projection`, `recursive_body`, `erase_kind_errors`. Well tested in `Test_Statics_Kinds`, `Test_TypWalk`. Note: `Projector` drops wrapper (:144); `recursion.first` `ObjectTable` keyed by `body` physical identity (:336).
- **`TypKind.re` (111 lines):** `consistent`, `arrows`, `apply_slots_kind`, `apply_slots`, `of_param_count`, `to_string`, `example_application`. Doubts: `apply_slots_kind` hardcodes `Type` for deferred slots; `of_param_count` throws on negative int.
- **`TypeDecl.re` (232 lines):** `resolve`, `needs_entries_of_itself`, `bind`, `bind_in_def`, `bind_constructors`, `bind_sig_item`. Covered indirectly by `Test_Statics_AliasConstructors`, `Test_Statics_TypeLoops`, `Test_Statics_Kinds`.
- **`ConstructorStaticsHelpers.re` (283 lines):** `syn_marks_match`, `ctr_ana_typ`, `resolve`, `wrap_typ_param_aps`, `is_poly`, `typ_if_unsaid`, `exp_typ`, `pat_typ`. Doubt: `syn_marks_match` assumes `List.length(ids) == List.length(tys)` (`Typ.add_source` calls `List.map2_exn`).
- **`LabeledTupleStaticsHelpers.re` (1,148 lines):** 22 helpers for labeled tuples, singleton lifting, partial applications, shape/hidden-label messages. Heavily tested in `Test_LabelSoundness`, `Test_LabeledLiteral`, `Test_ErrorPrint`. Doubts: `asks_for_labels` returns `false` for unreduced `ProdExtension`; `is_constructed_exp` ignores `TypAp(Constructor(...), _)`; `hidden_label_message` fallback emits `"missing "` even when `missing=[]`.
- **`CustomStatics.re` (937 lines):** `custom_statics_ap`, `custom_statics_deferred_ap`. Tested in `Test_Statics_BuiltinsTupleOperations`. Doubts: `retype_argument` wipes `marks: []`; `custom_statics_deferred_ap` skips argument checks on supplied args.
- **`Ctx.re` (624 lines):** Indexed context with weak `PhysMemo` tables. Heavily tested in `Test_CtxIndex.re`. Doubts: `add_ctrs_with_params` `List.hd_exn(ann.ids)` crash risk; `filter_shadowed` conflates livelits/vars/constructors; `lookup_alias` allocates fresh `Invalid` on `None`/`Called`.
- **`CoCtx.re` (115 lines):** `empty`, `mk`, `union`, `singleton`, `meet`, `contains_hole`, `has_any`, `of_bindings`. Minimal direct tests; `of_bindings` allows duplicate keys.
- **`ImplicitQuantification.re` (1,410 lines):** Heavily tested in `Test_ImplicitQuantificationLaws.re`. **Fault #5** (`type_arguments_message` false suggestion for non-linear `poly`). Doubts: `is_implicit_tpat` vacuous `true` on `TPat.Tuple([])`; `under_implicit_polys` lacks cycle guard.
- **`FunctionSugar.re` (57 lines):** `add_binder_infos` (**Fault #2**: clones `warnings` and `marks`).
- **`FloatLitBits.re` (337 lines):** Thoroughly tested in `Test_Statics_MemoKey.re`; no crash/loop risks found.
- **`ConstructorMap.re` (341 lines):** `venn_regions`, `meet`, `equal`, `refine`, `match_synswitch`, `get_entry`. Minor inconsistency on duplicate constructors across `meet`/`equal` vs `refine`.
- **`CachedStatics.re` (303 lines):** `init`, `init_from_term`, `with_targets`, `compute_targets`, global handoff cache. Note: `init_from_term` still runs `Statics.mk` even when `settings.statics = false`.

---

## 4. The Exceptions

1. **`Test_Statics_Properties.re:12, 19` — `| exception Stack_overflow => true` / `` `Skip ``:**
   - Excuses any stack overflow in `qcheck_statics_does_not_crash`, `qcheck_types_resolved`, `qcheck_undeclared_constructors_are_marked`.
   - What else it excuses: genuine infinite loops in `Statics`/`Typ`/`Kinding` that exhaust the JS stack.
   - User judgment: **wrong** (a crash/stack overflow in statics breaks the editor).
   - Verdict: **Not justified** — measure whether `Stack_overflow` still occurs on `dev` (`#1622`), and remove the catch if 0 occur (or pinpoint and fix any remaining reproducer).

2. **`Test_Statics_Properties.re:233-242` & `:310-319` — `Alcotest.skip()` on `qcheck_subexp_synthesis_agrees_disabled` and `qcheck_elab_term_ids_in_user_term_disabled`:**
   - Excuses 100% of cases (permanently skipped).
   - User judgment: tolerable for `elab_term` IDs on `{}` (covered by `Test_Statics_ElabTypes` and `Test_Evaluator_ProgramEntries`), but leaves no general check that error/warning IDs belong to the user term.
   - Verdict: **Too wide** — keep or replace with live laws checking error/warning placement and message validity across `arb_exp_full`.

3. **`Test_TypeSafety.re:704-745` — discarding `With_unknown_type` and `With_hole` (45 / 80 = 56.25% at seed 42, **tried**):**
   - Text: `if (is_complete(info_map, exp, elab)) run(...) else With_unknown_type | With_hole`.
   - What else it excuses: none of the safety law on complete programs, *except* it cuts effective sample size in more than half and hides bugs in forms that accidentally emit `?` even when `unknowns: false`.
   - User judgment: property itself is right (partial programs can get stuck on `?`), but the generator throwing away 56% of draws is wasteful.
   - Verdict: **Too wide in the generator** — tighten `Programs.re` under `unknowns: false` so complete-program yield rises substantially.

4. **`Test_TypeSafety.re:378-464` — `has_known_fault` (0 / 80 excused at seed 42, **tried**):**
   - Excuses 3 module bugs (`leaves_scope`, `member` own-label, `loses_annotation`) tracked by #3705 (excluded from our task).
   - Verdict: **Justified** (leave alone per #3705 exclusion).

5. **`Test_Statics_ElabTypes.re:575-586` — `is_lifted_under_poly`:**
   - Excuses `let v : (poly p -> (x=Int)) = 1 in v` where `elab_syn_ty` records the `poly` while the lifted expression has the inner type; pinned by `known_fault` `lifted_value_under_poly`.
   - Verdict: **Justified** (narrow and pinned).

6. **`Test_Statics_Binders.re:121, 133` — `QCheck.assume(binds_its_names(recursive))`:**
   - Precondition restricting `idle_recursion_is_a_let` and `unrolls` to recursive `let`s.
   - Verdict: **Justified**.

7. **`Test_Statics_Kinds.re:938, 951, 1059, 1333` — `QCheck.assume` clauses:**
   - Restricts reduction/normalization laws to error-free programs with non-empty types/projections, and `broken_program` to `Some`.
   - Verdict: **Justified** (preconditions of those laws; verify discard count is modest).

---

## 5. The Holes — Planned Planted Mistakes (21 Mistakes, Chosen Before First Run)

All 21 mistakes will be planted via a single environment variable switch (`HAZEL_MUTANT=<id>`) in one build, run in parallel at seed 42 on the area suites first, and every survivor re-run at seeds 101 and 202 plus the full quick suite.

| ID | File | Realistic Mistake | Expected Detection? |
|---|---|---|---|
| `S1` | `Statics.re` (`ListLit`) | Omit `NoMeet(List, ...)` mark (`~marks=[]`) | Unit tests / Properties? |
| `S2` | `Statics.re` (`BinOp` `DefinedPoly`) | Omit `CompareFun` mark (`Typ.has_fun_up_to_aliases` check) | Unit tests / TypeSafety? |
| `S3` | `Statics.re` (`If`) | Check `else` branch at `~ana=syn` instead of `~ana` | TypeSafety / ElabTypes / unit tests? |
| `S4` | `Statics.re` (`Use`) | Omit `InvalidUseMode` mark on invalid `use` type | Unit tests only? |
| `S5` | `Statics.re` (`Dot`) | Omit `DotOperatorRequiresTuple` mark on non-tuple `.a` | Unit tests / LabelSoundness? |
| `S6` | `Statics.re` (`HintedTest`) | Omit `ExpectedStringLiteral` mark on non-literal hint | `ErrorPrint.HintedTest`? |
| `S7` | `Statics.re` (`Ap`) | Omit `BadTrivAp` mark on `f()` when `ty_in` inconsistent with `()` | Unit tests only? |
| `S8` | `Statics.re` (`TypAp`) | Omit `TypFunApplyArityMismatch` mark on wrong type-arg count | Unit tests / Polymorphism? |
| `S9` | `Statics.re` (`UnOp`) | Check `UnOp` operand at `~ana=syn` instead of `~ana=ty_in` | Unit tests / TypeSafety? |
| `S10` | `Statics.re` (`TupleExtension`) | Omit `TupleExtensionRequiresTuples` mark on 2nd operand `e2` | Unit tests / Tuples? |
| `M1` | `MatchedTyp.re` (`atom`) | Forget `Parens(ty)` unwrap in `MatchedTyp.atom` | Likely hole! |
| `M2` | `MisfitAscription.re` (`mark`) | Skip `set_marks_label` for unexpected labels in ascribed tuple type | LabelSoundness / Tuples? |
| `I1` | `Info.re` (`marks_of`) | Return `[]` for `InfoLabel(_)` in `Info.marks_of` | `Test_Info` / `Statics.Marks`? |
| `I2` | `Info.re` (`get_binding_site`) | Omit `typ_is_constructor_expected` guard on `InfoTyp(Var)` | `Test_Info` / `VarHighlight`? |
| `K1` | `Mark.re` (`highest`) | Flip comparison `compare(cur, best) > 0` (picks lowest-priority mark) | `Test_Mark` |
| `W1` | `Warning.re` (`var_is_unused`) | Drop `CoCtx.contains_hole(co_ctx)` suppression | `Test_UnusedWarnings` |
| `W2` | `Warning.re` (`type_binding`) | Return `[]` (drop `NonContractive` alias warning) | `Test_Statics_TypeLoops`? |
| `E1` | `ErrorPrint.re` (`exp_mark_to_string`) | Let `InvalidUseMode` and `TupleExtensionRequiresTuples` return `"(static error)"` | Likely hole! |
| `E2` | `ErrorSites.re` (`located`) | Return `None` instead of climbing `ancestors_of` when not in `measured` | `Test_ProblemCollection`? |
| `C1` | `CustomStatics.re` (`analyze_argument`) | Omit `append_mark_exp` on `Failure` (`ArgumentMustBeTuple`/`ListOfTuples`) | `BuiltinsTupleOperations`? |
| `Q1` | `StaticsBase.re` (`ascribe_branch`) | Use `ascribe` instead of `cast_unless_equal` when branches have marks | `ElabTypes`? |

*(Mutation results, closed holes, repairs, perf counts, and 20-seed verification will be appended in subsequent commits.)*
