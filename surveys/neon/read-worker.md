# Line-by-line code read: PageReply, PageStatics, WorkerServer, WorkerProgram, WorkerClient, Main

Base commit: `f417feb6b3c953338841dfc2981355d03f44de63` (`finish/line-in-steps`).
Branch: `finish/neon-read-worker`.
Files read line by line (with callers and `.rei` files):
- `src/haz3lcore/derived/PageReply.re` (and `.rei`)
- `src/haz3lcore/derived/PageStatics.re` (and `.rei`)
- `src/web/util/WorkerServer.re` (and `.rei`)
- `src/web/util/WorkerProgram.re` (and `.rei`)
- `src/web/util/WorkerClient.re` (and `.rei`)
- `src/web/Main.re`

---

## 1. Faults found by running (worst first)

### Fault 1 (crash): Worker restart after `Checked` on whitespace inside a list desynchronizes the reply diff base
- **Program:** `let a = 1 in [\n1,\n2¦\n]`; insert `" "` (putting the caret between `" "` and `"\n"` inside the list); deliver `Checked`; crash/restart the worker during evaluation (`Loop.restart()`); move caret to column 0.
- **What one saw:** `PageReply.unpack` crashed with `Invalid_argument("index out of bounds")`.
- **What should be:** Moving the caret after a worker restart unpacks cleanly and agrees with a local check.
- **Cause:** `PageReply.answer` only kept the enclosing `ListLit` detail for `q.ancestor` when `~base` was `Some(old)` and `old.details` already contained that list (`PageReply.re` lines 594–605). After `Checked` arrived, `WorkerClient` set `outstanding := ResultOnly`; when the worker crashed during evaluation, `WorkerClient.retry` spawned a fresh worker (`model.answers = []`), resent the request, and discarded the fresh worker's `Checked`. Worker #1's full answer on the page kept the `ListLit` detail and its links, whereas Worker #2 stored an answer without `ListLit` under the same `request_id`. The next `difference` truncated `links` without removing `ListLit` from `details`, crashing `unpack`.
- **Repaired in:** `c07fda11af` — removed the `~base` dependence for `q.ancestor` `ListLit(_)` in `PageReply.answer` so `details` and `links` depend only on `(q, cache)`.
- **Quick test:** `Test_WorkerProgram.restart_after_checked_in_list` (`"worker restart after Checked in a list keeps the diff base in sync"`, ~0.02 s).
- **Why existing properties missed it:** `Test_PageStatics`'s `exact_difference` compared `PageReply.answer(~base=previous, ...)` against itself on one worker; no test restarted the worker between `Checked` and `Result` on a list edit followed by a move out of the list.

### Fault 2 (spurious worker kill): Overtaken multi-cell batch drops `Checking` for cell 2 and hits the 5 s Ack timeout
- **Program:** Two-cell batch `[("a", "1"), ("b", "2")]` as Request 1; Request 2 (`[("a", "3")]`) arrives while cell `"a"` is checking; cell `"a"` finishes checking and evaluating while cell `"b"` starts checking (`Checking(1)` for `"b"`) and takes 10 s (well within the 60 s `check_timeout_ms`).
- **What one saw:** `Checked("a", 1, None)` saw `!current` and called `past(1)` (`checked_through := 1`), causing `Checking(1)` for cell `"b"` to fail `request_id > checked_through^` and be dropped. The 5 s `ack_timeout_ms` for Request 2 then fired and terminated/respawned the healthy worker.
- **What should be:** Cell `"b"`'s `Checking(1)` arms the 60 s check timeout and keeps the healthy worker alive until cell `"b"` finishes checking.
- **Cause:** `WorkerClient.unchecked` only tracked remaining keys for `latest_request`; once Request 2 overwrote `unchecked`, `Checked("a", 1)` assumed Request 1 had no remaining cells.
- **Repaired in:** `15a551e152` — track `unchecked: ref(list((int, list(string))))` per posted `request_id`, pruned in `past` and cleared in `retire_worker`.
- **Quick test:** `Test_WorkerProgram.overtaken_batch_second_cell_check` (`"overtaken multi-cell batch waits for second cell's check"`, ~0.01 s).
- **Why existing properties missed it:** `Test_WorkerProgram.checking` only tested single-cell batches (`[("x", ...)]`).

### Fault 3 (missing feature / menu mismatch): `Table` projector omitted from context menu and `SetIndicated(Table)` fails without a selection
- **Program:** `let r : [(a=Int, b=Int)] = ¦[(1, 2)] in r` (and `let r : [(a=Int, b=Int)] = ¦^^fold([(1, 2)]) in r`), caret on the list/projector with no selection.
- **What one saw:** Locally, `ContextMenu.get_all_items` offers `Add Table` / `Switch to Table` and `ProjectorPerform.go(..., SetIndicated(Specific(Table)), ...)` succeeds. With `PageReply`, `Table` is absent from the context menu and `SetIndicated(Specific(Table))` returns `Error(Cant_project)`.
- **What should be:** Both the context menu and `SetIndicated(Specific(Table))` match local statics on bare lists and when switching from another projector.
- **Cause:** `PageReply.question` only included `selection` and `ProjectorInfo.projection_id` (which is `None` for projectors with `elaborate_syntax = false` such as `Fold`) in `q.projections`. When the selection was empty, `ProjectorPerform.init_model` looked up `PageStatics.projection(elaborated, Exp.rep_id(exp))` and received `Not_asked`.
- **Repaired in:** `b14997f423` — in `PageReply.answer`, check `q.indicated` (unwrapping `Projector(_, inner)`) against `elaborated_projectors` (`P.elaborate_syntax == true`) and include its elaborated expression in `relations.projections` only when an `elaborate_syntax` projector accepts it (keeping `Worker reply` sizes unchanged on non-table terms).
- **Quick test:** `Test_PageStatics.indicated_table_projector` (`"table projector at the caret without a selection"`, ~0.02 s).
- **Why existing properties missed it:** `Test_RoundtripFuzz` never draws a list of unlabeled tuples ascribed to a list of labeled tuple types `[(a=Int, b=Int)]`, and `Test_PageStatics.projection_answers` only queried `Q.projection` directly on `selection` and existing `elaborate_syntax` projectors.

### Fault 4 (command failure): Probing a non-convex selection does nothing on a slide
- **Program:** `let x = 1 in let y = 2 in y`, select `let x = 1 in let y = 2 in` left-to-right (two `Select(Resize(Local(Right, ByToken)))` actions from the start), then run `ProbePerform.go(..., ToggleStatics, z)` (or `ToggleManual`).
- **What one saw:** Locally, `ProbePerform.toggle_target` resolves the outer `let` via `TermData.get_root_id_using_ranges` and places 1 type probe. With `PageReply`, 0 probes are placed.
- **What should be:** `ToggleStatics` / `ToggleManual` places the same probe on a slide as locally.
- **Cause:** `PageReply.question` gated `TermData.get_root_id_using_ranges` behind `Option.bind(selection, ~f=_ => ...)` where `selection = Segment.root_id_opt(z.selection.content)`. Any non-convex selection makes `Segment.root_id_opt` catch `Skel.Nonconvex_segment` and return `None`, skipping `get_root_id_using_ranges`.
- **Repaired in:** `3f5022fddc` — gate `TermData.get_root_id_using_ranges` on `has_selection` (`!(Selection.is_empty || Selection.is_buffer)`) instead of `Option.is_some(selection)`.
- **Quick test:** `Test_PageStatics.probe_nonconvex_selection` (`"type probe on a non-convex selection"`, ~0.01 s).
- **Why existing properties missed it:** `Test_PageStatics` checked `Indicated` and `ContextMenu` on random edits, not `ProbePerform.go(..., ToggleStatics | ToggleManual, z)` on non-convex selections.

---

## 2. Duplications and fragile invariants

1. **Two separate wire list-diffing implementations (`PageReply.re` vs `WorkerProgram.re`):**
   - `PageReply.map_members` + `pack`/`unpack` + `shifted`/`overlay` (~210 lines) splits `ListLit((items, t))` elements and `annotation.ids` into `IntMap` links (`Element`, `Parent`) and run-length `Copy(from, count)` patches.
   - `WorkerProgram.splice`/`apply_splice` + `list_header` + `capture_change`/`restore_capture` (~110 lines) independently diffs `ListLit((items, t))` elements and `annotation.ids` using `EditIdentity.split_change`.
   - Both solve the same problem (editing one element of a large list must not resend the list or its separator ids).
2. **`PageReply.answer` manually mirrors downstream reader walks:**
   - `PageReply.re` hardcodes the child/parent lookups of `Indicated.presented_ci` (`Dot`, `ProdProjection`, `Parens`), `ProbePerform.step_into_call` / `SampleFocusBar.get_fn_info` (`Ap`), `Select` (`definition_body`), `ProbePerform.can_statics` (`InfoMod`), and `ProjectorPerform.init_model` (`elaborated_projectors`). Any new reader walk on `PageStatics` silently returns `Not_asked` on slides unless `PageReply.answer` is updated in step.
   - Note also `PageStatics.definition_body` matches `Let | TyAlias` (mirroring `Select.re`), omitting `ModuleExp` / `Theorem` — if `Select` ever treats `ModuleExp` or `Theorem` bodies as definition bodies, both must move together.
3. **`WorkerProgram.shorten` depends silently on `select` trimming `copies.caches`:**
   - `WorkerProgram.shorten` matches only `Some([(revision, old)])` (a 1-element list) and silently disables all capture reuse if `caches[key]` has 2 entries; this holds only because `WorkerProgram.receive` calls `select` on every key in the batch before evaluation.
4. **Cross-ref state machine in `WorkerClient.re`:**
   - `WorkerClient.re` coordinates 17 module-level mutable refs (`latest_request`, `outstanding`, `ack_timeout_id`, `eval_timeout_id`, `eval_remaining`, `eval_started`, `check_timeout_id`, `checking`, `unchecked`, `checked_through`, `copies`, etc.). `eval_timeout_id` is reused for the 500 ms `CheckOnly` grace timer, and `retry` infers the failure cause by inspecting `Option.is_some(ack_timeout_id^)`, `Poly.equal(outstanding^, CheckOnly)`, and `Option.is_none(eval_timeout_id^)`.
5. **Minor contract edge in `PageReply.answer` for `q.proxy`:**
   - When `q.proxy = Some((id, _))` and `Q.lookup(id, source)` is `None`, `id` is not recorded in `relations.absent`, so `PageStatics.for_context(id, remote)` would return `Not_asked` rather than `Current(_, None)` (callers currently unwrap via `PageStatics.optional`, so no user-visible fault was reproduced).
6. **`PageReply.answer` `~base` for `pending_eval` on `check_only`:**
   - If a worker crashed between `Checked` and `Result` on a `check_only` request and the next request had `pending_eval = empty`, `reuse_pending` could keep stale `pending_eval` from before the restart (currently harmless on `check_only` because `receive` clears `pending_eval` when `!waiting_for_value`).

---

## 3. Catch-alls, swallowed exceptions, dead code, and constant options

- **Catch-alls cleaned up in `7d0cfb60dc`:**
  - `PageStatics.re`: `detail` now lists all 9 non-`Secondary` `Info.t` constructors; `definition_body` documents why only `Let | TyAlias` return a body.
  - `PageReply.re`: `map_members` lists all `Info.t` constructors and documents `exp`/`typ`/`message`; `pack` and `unpack` list all `Info.t` constructors; `targets_of` fold lists all `Info.t` constructors; `overlay` lists all 6 non-`Copy` `link` constructors (so a new wire-only link cannot slip past expansion); `(q.probe_sites, cache.completion)`, `q.proxy`, `shifted`, `difference`, `expand`, and `waiting` are now exhaustive.
  - `WorkerServer.re`: `visible`, `value_answer`, `on_walk`, and the retarget switch are exhaustive or explicitly commented.
  - `WorkerProgram.re`: `select`, `restore_capture`, `with_previous`, and `shorten` are exhaustive.
  - `WorkerClient.re`: `continuing` and `outstanding` are exhaustive.
  - `Main.re`: `tutorial_slide` and the tutorial slide switch are exhaustive; `boot`'s `try { ignore(WorkerClient.get_worker()); Slides; } { | _ => Unavailable }` now documents why it catches JS errors.
- **Swallowed exceptions:** None found outside `Main.re`'s `boot` guard (which intentionally falls back to `Unavailable` when `new Worker` fails) and `Main.re`'s top-level view error boundary (pre-existing).
- **Dead code / constant options:**
  - Every exported function in `PageReply.rei`, `PageStatics.rei`, `WorkerProgram.rei`, `WorkerServer.rei`, and `WorkerClient.rei` has at least one caller in `src/` or `test/`.
  - `WorkerProgram.value.previous` is passed as `None` by every external caller (`SlideCheck.re`, `EvalResult.re`, tests) and populated only inside `WorkerProgram.receive` as a worker-side parse hint (see simplification proposal 2 below).
  - `PageReply.answer`'s `~include_forms` is passed only by `WorkerServer.re` (`~include_forms=Option.is_none(question.previous)`).

---

## 4. Local simplifications applied and larger proposals

### Applied locally (`7d0cfb60dc`)
- **`PageStatics.re`:** Factored the 5 repeated `ask(~covers=..., related(...))` relation queries (`definition_body`, `binding`, `enclosing_let_of_binding`, `sort`/`sort_of`, `projection`/`projected`) into one 10-line `relation` helper (removed duplicate lookup logic and guaranteed `covered`/`related` stay in step).
- **`WorkerServer.re`:** Simplified `evaluate_next_batch_item`'s preparation/start dispatch from `try` + tuple extraction + `if (Option.is_some(reply) && checks_only)` + re-`raise(exn)` + `assert(false)` into a direct 3-arm `switch (prepared)`.
- **`PageReply.re`:** Extracted `intern` in `pack` so `trivia` interns `(0, Trivia(runs))` directly instead of allocating an unused `PhysMemo.t` and single-element `[runs]` list on every call.
- Total lines of `src/` removed across all commits: **179 deletions** (with 311 insertions from the 4 fixes + exhaustive constructor lists).

### Proposals (>50 lines removable, left as design choices)
1. **Unify `WorkerClient.re` phase/timer state into an explicit variant (~80–120 lines removable, eliminates cross-ref bugs):**
   Replace the 7 interacting refs (`latest_request`, `outstanding`, `checking`, `ack_timeout_id`, `eval_timeout_id`, `check_timeout_id`, `eval_remaining`/`eval_started`) and `retry`'s implicit inspection of timer refs with a single `phase` variant (`Idle | Checking_only | Waiting_ack | Checking | Evaluating | Grace_for_check`) carrying its active timer handle and explicit retry reason. This makes states like "reusing `eval_timeout_id` for `CheckOnly` grace" or "dropping `Checking` on an overtaken batch" unrepresentable.
2. **Keep `previous: option(Segment.t)` internal to `WorkerProgram.receive` / `WorkerServer` (~25 lines + cleaner API):**
   External callers always construct `WorkerProgram.value` with `previous: None`. Moving the parse hint out of the public `WorkerProgram.value` record (e.g., passing `~previous` directly from `WorkerProgram.receive` or keeping a worker-side `received` record) removes boilerplate from `SlideCheck.re`, `EvalResult.re`, and all tests.
3. **Share `ListLit` splice representation between `PageReply` and `WorkerProgram` (~70–90 lines removable):**
   Both `PageReply` (`map_members` + `shifted`/`overlay`) and `WorkerProgram` (`splice`/`apply_splice` + `list_header` + `capture_change`/`restore_capture`) separately diff `ListLit((items, ty))` and `annotation.ids`. One shared `ListSplice` helper over `Exp.t` (using `EditIdentity.split_change` for elements and separator ids) could replace `PageReply`'s `Element`/`Definition`/`Declaration` link arrays and `shifted`/`overlay` run-length copying, or unify the list-diff logic in one module.

---

## 5. What was verified and what was not looked at

- **Verified:**
  - All 4 new quick tests were seen failing before their fixes and passing after; together they add <0.1 s to the quick suite.
  - `make fmt` and `make ci-check` (`check_ppx_fuse_fun.sh` + `dune build @check --profile release`): passed.
  - `make ci-test-perf` (`dune build @test-perf --profile dev`): 78/78 tests passed (including all `Worker answers` 1,200-byte gates).
  - Full quick suite (`HAZEL_TEST_SHARDS=2 bash test/run_node.sh -q`): 12,800 tests, 0 failed, 7 skipped.
  - Extra QCheck seeds 101, 102, 103 on `PageStatics` (22 quick tests) and `WorkerProgram` (17 quick tests): all passed in parallel.
- **Not looked at / not tried:**
  - Browser rendering, DOM layout (`EditorLayout`, `AfterLayout`, `RefractorShift`), and real Web Worker timings (no browser run performed).
  - Full internals of `SlideCheck.re`, `SlideCommands.re`, `WorkerMetrics.re`, `EvalMetrics.re`, `EvalResult.re`, and `CachedStatics.re` (read only at their call boundaries with the 6 assigned files).
  - `Reassociate`, `Settle`, and printing row modules (left alone per instructions).
