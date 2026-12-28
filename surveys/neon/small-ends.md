# Small Open Ends Report (`finish/neon-small-ends`)

Base commit: `f417feb6b3` (`origin/finish/line-in-steps`).  
Reference `origin/dev`: `862454e091`.

## Commits on `finish/neon-small-ends`

1. `39a8e8c636` — Repair typing benchmark wait for folded dynamics bar and release build target (Task 1)
2. `d69cfaca20` — `#3589` Keep written binding site through inferred singleton tuple labels (Task 2)
3. `d5a1c82db6` — `#3628` Share multi-shard details and identical elab/program terms in `PageReply.pack` (Task 3)
4. `1057af9e56` — Keep `UndoDuringRun` session law and `IncrementalSyntax` quick tests under 0.5s (Task 5)
5. `c48bd1bc2f` — Extract named rename properties and reuse `budget` helper in `Test_WorkerAnswers` (diff-review cleanup)

`src/` diff from `f417feb6b3`: 6 files changed, `+120 / -47` lines (47 lines of `src` taken away).

---

## 1. `bench/scaling/typing.js` and `docs/performance.md` (`39a8e8c636`)

### Faults found
- `bench/scaling/typing.js` waited for `document.querySelector(".result")?.innerText.includes("0")`. On `HEAD`, the live result folds into `#dynamics` (which keeps the text `Ran` while `.running` is active during re-evaluation after paste), so the wait timed out.
- `docs/performance.md` documented `dune build --profile release src/web/www`, which omits `index.html` (produced by building `src`).

### Repair and verification
- Updated `bench/scaling/typing.js` to wait for `.result` containing `"0"` when present (`origin/dev`), and otherwise for `#dynamics` without class `.running` containing `"Ran"` (`HEAD`).
- Updated `docs/performance.md` to `dune build --profile release src` and serving each `_build/default/src/web/www`.
- Built both `origin/dev` (`862454e091`) and `HEAD` (`f417feb6b3`) with `dune build --profile release src`, installed `playwright-core` into `$TMPDIR/pw`, and ran `bench/scaling/typing.js` at 100 lines (`table`, 5 alternating rounds) in Chromium 158.0.8127.88:
  - `origin/dev`: `chunks=0`, load median `174.5 ms`, per-round key `total` medians `[84.6, 78.8, 87.5, 85.2, 78.8] ms` (overall `84.6 ms`), `next` medians `[96.7, 89.9, 101.2, 98.9, 93.2] ms` (overall `96.7 ms`).
  - `HEAD`: `chunks=102`, load median `169.2 ms`, per-round key `total` medians `[35.9, 38.5, 32.8, 34.9, 35.0] ms` (overall `35.0 ms`), `next` medians `[56.0, 59.7, 51.9, 51.6, 53.0] ms` (overall `53.0 ms`).

---

## 2. `#3589` — Renaming a parameter lifted into an inferred singleton tuple (`d69cfaca20`, `c48bd1bc2f`)

### Fault found
In `let f : (x=Int) -> Int = fun x -> x in f(1)`, renaming `x` to `y` should be refused with `Not renaming "x" to "y": a parameter would match a different label.` Instead:
- At the binder (`fun ¦x -> x`), F2 refused with `Choose a name defined in this editor.`
- At the use (`fun x -> ¦x`), F2 refused with `This definition is outside the editor.`

### Root cause
`Statics.upat_to_info_map`'s `lift_into_singleton` built `original = IdTagged.derived(~salt="lifted-entry", Pat.rep_id(upat), term)` and checked `original`. `Var(name)` called `Typ.bind_var(..., ~id=Pat.rep_id(upat))`, which recorded the derived entry ID in `Ctx` rather than the written tile's `Pat.rep_id(upat)`. Meanwhile:
- `StaticsBase.Map.symbol_of_name` checked `ci` without unwrapping `Info.pre_labeled_info`, so the lifted binder did not look like `Var(_)`.
- `StaticsBase.Map.bound_in` and `GeneralTreeUtils.binders_of` called `Pat.bindings(user_term)`, which saw the derived ID inside the inferred tuple entry instead of the written tile's ID.

### Design choice (where it belongs)
Rather than adding a rename-specific fallback or a second binding-site map, we repaired the single source of truth in statics:
- `src/language/statics/Statics.re`: added `~binding_id: option(Id.t)=?` to `upat_to_info_map`. `go` does not forward `~binding_id` into child subpatterns (so inner `Var` inside `Parens`/`Asc`/tuples keeps its own written ID); only `lift_into_singleton` passes `~binding_id=Option.value(binding_id, ~default=Pat.rep_id(upat))`, preserving the written site across arbitrarily nested singleton lifts into `Var(name)`'s `Typ.bind_var`.
- `src/language/statics/Info.re` / `Info.rei`: added `pre_labeled_pat` (reused by `pre_labeled_info`) and `pat_bindings`, which maps a one-hop `SingletonLabelInference({ pre_labeled_info, _ })` binding ID back to the outer written `Pat.rep_id(info.user_term)`.
- `src/language/statics/StaticsBase.re` and `src/haz3lcore/CompositionCore/GeneralTreeUtils.re`: `bound_in` and `binders_of` both call `Info.pat_bindings`; `symbol_of_name` matches `Info.pre_labeled_info(ci)` and returns `Some(Info.id_of(ci))`.

### Property, generator, and counterexample verification
- Widened `QCheck_Util.gen_shadowing` (`test/QCheck_Util.re`) to generate `let f : (label=Int) -> Int = fun y -> body` with `label` either matching the parameter or a distinct name, so all callers of `gen_shadowing` exercise singleton label lifting.
- Added two named properties right beside `reversible` in `test/Test_AgentTools.re`:
  - `binding_sites_written`: every written reference resolves to a binding site written in the editor (never a derived entry ID).
  - `same_from_uses`: invoking `Rename` from any written use gives the exact same edited program or refusal reason as invoking it from the binder.
  - Extended `justified` with `a parameter would match a different label.` backed by an independent check (`label_changed`) that `SingletonLabelInference` status changed on some written pattern.
- Added 10 targeted quick tests in `test/Test_Rename.re` (lifted param from binder/use, nested `(x=(x=Int))` from binder/use, same-name from binder/use, gain-of-label/unrelated-name/explicit-label controls, plus `var_highlight_ids` and `bound_in`).
- **Counterexample with repair switched off** (`git apply -R` of the `src/` patch, seed `42`): 7 of the 10 new `Test_Rename` tests failed (the 3 controls passed) AND `AgentTools.RenameLaw` (`Rename definition preserves value, type and errors`) failed after 8 draws on `binding site outside editor` (`let y : (x=Int) -> Int = fun x -> ...`).
- **With repair**: full `Rename` + `AgentTools.RenameLaw` passed across seeds `42, 43, 44, 45` (101/101 tests on every seed: 400 `update_pattern`, 400 `Rename definition`, 640 `scoped_rename` draws).

---

## 3. `#3628` — Comma after `1` in `let xs = [1] in length(xs)` (`d5a1c82db6`, `c48bd1bc2f`)

### Exact byte breakdown before repair
Typing `,` after `1` in `let xs = [\n1\n] in\nlength(xs)` (`n=1, at=1`) sent **1,525 B** total (`Ack 23 B + Checking 23 B + Checked 898 B + Result 581 B`).

What was measured as duplicated:
1. **Within `Checked.details` (multi-shard list term) — simple to send once (`-94 B` on `n=1 at=1` and `n=2 at=2`, `-106 B` on `n=512 at=512`)**: both the list's `[ ]` representative ID and its new `,` separator ID point to the exact same `Info.t` (`InfoExp(ListLit)`). `PageReply.pack` ran `Info.map_ctx` and `map_members` twice, constructing two physically distinct copies that `Marshal` serialized separately.
2. **Within `InfoExp`/`InfoTyp` packed by `map_members` — simple to send once (`-12 B`)**: `map_members` allocated separate shells for `i.elab_term` and `i.program.program_term` (and `InfoTyp`'s `user_term`/`ty`/`message`) even when they were physically identical.
3. **Across `Checked` and `Result` (not simple to send once)**: `Atom(Int 1)` (~100 B, whose trailing `\n` moved onto the new hole) and `EmptyHole` (~54 B) travel in both `Checked` (in `links`) and `Result` (in `probes`) because `Checked` is sent before evaluation finishes so statics can render immediately.
4. **Unchanged fields of `Checked.relations` (not simple without a relations delta format)**: `relations` is `188 B` total (~140 B unchanged from the previous reply: `definition_bodies` 55 B, `sites` 39 B, unchanged entries in `absent` 106/126 B and `targets_of` 66/102 B).
5. **Within `Result` (`581 B` on `n=1`, `518–538 B` on `n=2..512`)**: `env.xs` and `args` already share list elements through `Marshal` (+44 B fresh argument wrapper on `n=1`; on `n=512 at=1`, the evaluator mints distinct fresh IDs for `MultiHole([1, 2])` in `env` vs `args`).

### Repair and measurements after repair
Extended `PageReply.pack` with a `PhysMemo` table keyed on `info` (alongside the existing `contexts`/`paths`/`elems`/`defs`/`decls` memo tables) and added `~share=true` to `PageReply.map_members` (still calling `exp`/`typ` so `refs` order stays identical for `unpack`, which keeps `~share=false`). No wire format change and no general compressor.

| Case (`let xs = [1..n] in length(xs)`, insert `,` after `at`) | Before total (`Checked` / `Result`) | After total (`Checked` / `Result`) | Saved |
|---|---|---|---|
| `n=1, at=1` | 1,525 B (`898` / `581`) | **1,419 B** (`792` / `581`) | **-106 B** |
| `n=2, at=2` | 1,511 B (`947` / `518`) | **1,405 B** (`841` / `518`) | **-106 B** |
| `n=512, at=512` | 1,577 B (`996` / `535`) | **1,459 B** (`878` / `535`) | **-118 B** |
| `n=2, at=1` | 1,526 B (`886` / `594`) | **1,514 B** (`874` / `594`) | **-12 B** |
| `n=512, at=1` | 1,296 B (`712` / `538`) | **1,296 B** (`712` / `538`) | 0 B |

### Regression test
Extended existing `Test_WorkerAnswers.budget` (`test/Test_WorkerAnswers.re:232`) with optional `~limit=1200` and `~checked_limit=?` and added quick test `Worker reply: comma shares multi-shard list detail` (`~limit=1500, ~checked_limit=840`). With the `PageReply.re` change reversed, `Checked` rises to `898 B` and fails; with the repair it passes at `792 B` (`0.1258 s`). Existing `PageStatics`/`WorkerProgram` laws already check `pack`/`unpack` and `difference`/`expand` semantics; no separate random property fits a specific single-edit wire-size regression.

---

## 4. Window shrink hides caret (`layout-elsewhere.md`) — observation only

Built both `origin/dev` (`862454e091`) and `HEAD` (`f417feb6b3`) with `dune build --profile release src` and tested both examples in Chromium 158.0.8127.88:

- `1+\n2+\n3+\n4+\n5`, caret after `5`, resize `900×700` → `900×170`:
  - `origin/dev`: caret stays at `149–175` px while `#main` ends at `138` px (`scrollTop = 0`, hidden); `ArrowLeft` scrolls `scrollTop` to `47`, bringing caret to `102–128` px.
  - `HEAD`: identical (`149–175` px, `#main` ends at `138` px, `scrollTop = 0`; `ArrowLeft` → `scrollTop = 47`, caret `102–128` px).
- `x+\ny`, caret after `y`, resize `900×700` → `900×102`:
  - `origin/dev`: caret stays at `73–99` px while `#main` ends at `70` px (`scrollTop = 0`, hidden); `ArrowLeft` scrolls `scrollTop` to `33`, bringing caret to `40–66` px.
  - `HEAD`: identical (`73–99` px, `#main` ends at `70` px, `scrollTop = 0`; `ArrowLeft` → `scrollTop = 33`, caret `40–66` px).

**Answer:** Yes — `origin/dev` behaves identically to `HEAD`. No code change made (as instructed).

---

## 5. Quick test CPU budgets (`1057af9e56`)

1. `Undo during a run`: `However runs are overtaken and undone, a cell gets its own result` (`test/Test_UndoDuringRun.re`):
   - Cause: ran `~quick=2` draws of full `sessions()`, whereas the sibling slide law already used `sessions(~short=true, ())`.
   - Fix: `~quick=1`, `~slow_cases=sessions()`, `sessions(~short=true, ())`. Full run (`~count=500` on full `sessions()`) is unchanged.
   - CPU time across seeds `42, 43, 44, 45`:
     - Before: `1.9958 s`, `0.3488 s`, `0.2256 s`, `1.0446 s`.
     - After: **`0.0702 s`, `0.0545 s`, `0.0891 s`, `0.0811 s`**.
2. `IncrementalSyntax`: `complete and unfinished programs` (`test/Test_IncrementalSyntax.re`):
   - Cause: ran all 41 programs (23 `edge_programs` + 18 `incomplete_programs`) in a single test case (`0.6894 s` cold).
   - Fix: split into 3 quick cases covering the exact same 41 programs unchanged:
     - `complete programs` (23 `edge_programs`): `0.2944 s` cold / `0.1535 s` warm.
     - `unfinished forms` (first 9 `incomplete_programs`): `0.1830 s` cold / `0.1491 s` warm.
     - `unfinished nested programs` (last 9 `incomplete_programs`): `0.2656 s` cold / `0.0859 s` warm.

---

## Line-by-line diff review

1. **Arguments/callbacks forwarded (parens, projectors, etc.)**: In `Statics.upat_to_info_map`, `~binding_id` is intentionally NOT forwarded by `go` into subpatterns — `lift_into_singleton` only replaces the outermost `Pat.rep_id(upat)` with a derived ID, so child `Var` nodes inside `Parens`/`Asc`/`Projector` keep their own written IDs, while `lift_into_singleton` passes `Option.value(binding_id, ~default=Pat.rep_id(upat))` across nested lifts. In `PageReply.map_members`, `~share=true` still calls `ignore(exp(...))` / `ignore(typ(...))` so `refs` stays aligned with `unpack` (`~share=false`).
2. **Shortcuts / early returns**: `PhysMemo.find(packed, info)` in `PageReply.pack` only hits when two IDs map to the exact same `Info.t` object (`phys_equal`), returning the exact same `(refs, short)` that recomputation would produce, and preserving sharing through `PageReply.difference` / `expand`.
3. **Assertion blind spots**: In `Test_AgentTools.re`, `binding_sites_written` and `same_from_uses` call `fail` (which raises `QCheck.Test.fail_reportf`) and were verified to fail on `binding site outside editor` with the `#3589` repair switched off. In `Test_WorkerAnswers.re`, extending `budget` retains value, line-text, `fresh_samples`, and both total (`<= 1500`) and `Checked` (`<= 840`) checks.
4. **Invalid/empty/hole cases**: `Info.pat_bindings` returns `Pat.bindings(info.user_term)` unchanged for non-singleton patterns, holes, and multi-label inferences; `symbol_of_name` returns `None` for non-variable lifted patterns (e.g., lifted `Parens` or holes).
5. **State reset**: `packed = PhysMemo.create()` in `PageReply.pack` is local to each `pack` call (no cross-call retained state); `~binding_id` is purely functional per `upat_to_info_map` call.

---

## Verification & Gates

- `scripts/check_ppx_fuse_fun.sh`, `dune build @fmt`, `dune build @check --profile release`, `dune build @test-perf --profile dev --force`: **all passed** (`Scaling check: 42 families within limits`).
- Deterministic work-count comparison (`HEAD` `c48bd1bc2f` vs base `f417feb6b3`, `perf_work` + `perf_incr`, reading counts only):
  - Evaluator work (`perf_work`, 76 programs): `3,644,474` vs `3,644,474` steps (**+0**, 0 programs changed).
  - Incremental evaluation (`perf_incr`, 135 programs, `statics`/`prev_steps`/`scratch_steps`/`incr_steps`/`reused_entries`/`reused_nodes`): **0 count diffs**.
  - Editor work (`perf_work --editor-calls`, V8 function calls): `let100/move` `20,546 → 20,496` (−0.2%), `let500/move` `94,130 → 93,890` (−0.3%), `let100/edit` `1,041,374 → 1,041,731` (+0.0%, +357 calls), `let500/edit` `5,431,124 → 5,431,857` (+0.0%, +733 calls).
- Quick suite (`HAZEL_TEST_SHARDS=4 bash test/run_node.sh -q`, seed 42): **12,809 tests: 0 failed, 7 skipped** (4 shards, 82–89 s wall).
- Quick-suite CPU time delta (seed 42): **−1.54 s net** (`UndoDuringRun` local session law −1.93 s from `1.9958 s` to `0.0702 s`; `IncrementalSyntax` split ~0.00 s net with each of the 3 cases `< 0.30 s` cold / `< 0.16 s` warm; 10 new `Rename` tests `+0.26 s`; `Worker reply: comma shares multi-shard list detail` `+0.13 s`).

## What was not looked at

- Full multi-seed sweep (`20261201..20261220`, `101..120`, `12301..12320`) and the fellow workers' planted mutation patches (left to coordinator as noted in their handoffs).
- Fixing the window-resize caret visibility behavior (Task 4 explicitly asked to only build `origin/dev`, try, and report).
- Adding a delta encoding for `Checked.relations` or merging `Checked` and `Result` to bring `#3628` comma replies below 1,200 B (not simple; would delay statics rendering or change wire protocol).
