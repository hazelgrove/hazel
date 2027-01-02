# PR #3553 Simplification Report: Per-Slide Version Stamps & Close Recovery

## The Rule as Built

We replaced the per-key reconcile/taken/claimed-journal protocol in `src/web/HazelDB.re` with the five-rule slide-granularity protocol across `HazelDB.re`, `SlideStore.re`, and `ItemPersist.re`:

1. **One transaction per slide (`SlideStore.commit_tx`, `HazelDB.kv_tx`).** Saving a slide writes its head record (`scratch:<id>`), changed `item:*` definitions, conversation (`scratch:<id>:agent`), and (when needed) slide index (`scratch:_meta`) in one IndexedDB transaction stamped `(writer, seq)`. Freshness is decided solely by the slide anchor key's stamp `(writer, seq)`; nothing smaller than a slide decides freshness.
2. **Last live save wins with the whole slide (`SlideStore.plan_tx ~live:true`).** Each tab tracks the last stamp it read or wrote per key in `t.committed`. On a live commit:
   - If the store holds a newer stamp from this same tab (`is_own_newer`), the older transaction writes nothing (preventing F19/F21).
   - If the store stamp matches `base_slide`, only the incremental `ops` are written (preserving ~20 ms / ~149 KB incremental saves).
   - If the store holds another tab's stamp (or an earlier stamp of our own), the transaction writes `full_slide` (the complete slide head, all referenced `item:*` bodies, and conversation) so disk always holds one tab's complete state, never a mixture.
   - When a newer `kv_tx` arrives for an `id` already queued in `t.unsaved`, `HazelDB.enqueue` merges `ops` (`merge_ops(prev.ops, ops)`) so incremental deltas remain complete relative to `t.committed`.
3. **Close-time journal recovery without merging (`HazelDB.kv_journal`, `SlideStore.plan_tx ~live:false`, `SlideStore.recover_conflict`, `ItemPersist.clone`).** On `pagehide`/`beforeunload`, uncommitted transactions and any unsaved edits are written synchronously to `localStorage` with their base stamp and full-slide payload (falling back to delta-only or empty warning sentinel if quota is tight). At startup (`HazelDB.kv_load_all`):
   - Same stamp on disk (or own earlier stamp) -> saved in place as if the save had finished.
   - Own newer stamp on disk -> skipped (already superseded).
   - Another tab's stamp on disk -> **not merged**: `SlideStore.recover_conflict` saves the journaled slide as a slide of its own with the next free name (`free_name`), cloning every `item:*` definition to fresh UUID keys via `ItemPersist.clone` so the two slides never share deletable items. A deterministic storage id (`rec-<writer>-<seq>`) lets a second tab reading the same `localStorage` entry see that it was already recovered and do nothing.
   - A `localStorage` entry is removed in the transaction's `oncomplete` callback only when the transaction succeeds.
   - `t.journaled` maps each journaled read key to `b.seq` (for an already-queued transaction) or `jseq` (for a new edit captured during `kv_journal`), clearing on commit when `!(b.seq < j)` so an older queued save cannot clear a newer hide's dirty mark (F12) while committing the journaled save itself clears it cleanly (F18).
4. **Slide list union by id (`SlideStore.merge_index`).** `_meta` is merged by one union-by-id function keeping slides added by another tab, restoring a deleted slide only if this transaction writes it (or protecting it from a conflicting close-time deletion), and preserving `disk_active` selection when the transaction itself did not switch slides (`before_active == active`).
5. **Unstamped `dev` records (`HazelDB.decode_rec`).** Any stored record without the leading-NUL stamp header decodes with sentinel stamp `unstamped = ("", 0)` so existing saved programs open intact and are protected once stamped.

## Lines and Bytes Before vs. After

| File | Before (`d490249df4`) | After (`HEAD`) | Delta |
|---|---:|---:|---:|
| `src/web/HazelDB.re` | 1,052 lines (32,422 B) | 576 lines (17,094 B) | -476 lines (-45.2%) / -47.3% B |
| `src/web/HazelDB.rei` | 395 lines (10,651 B) | 68 lines (2,148 B) | -327 lines (-82.8%) / -79.8% B |
| `HazelDB.re` + `.rei` combined | 1,447 lines (43,073 B) | 644 lines (19,242 B) | -803 lines (-55.5%) / -55.3% B |
| `src/web/app/editors/slides/SlideStore.re` | 932 lines (29,780 B) | 1,337 lines (41,539 B) | +405 lines (owns `plan_tx` & `recover_conflict`) |
| `src/haz3lcore/zipper/ItemPersist.re` | 282 lines | 301 lines | +19 lines (`ItemPersist.clone`) |
| `src/haz3lcore/zipper/ItemPersist.rei` | 18 lines | 22 lines | +4 lines |

*Note on `HazelDB.re` size:* `HazelDB.re` sits at 576 formatted lines (50 lines above half of 1,052, while `HazelDB.re + .rei` is 44.5% of its prior size) because it retains the plain `kv_batch`/`kv_save`/`kv_remove` + `plain_patch` replay path (~83 lines) used by `Store.re`, `Editors.re`, `SlideStore.import_all`, and the 27 tests in `Test_HazelDB.re`. Attempting to collapse named helpers into inline lambdas expanded `refmt` output to 607 lines, so we kept the cleaner 576-line form.

## What Was Removed from `HazelDB.re`

- Per-key `reconcile` callbacks and `overlay` chaining across batches.
- `taken`, `sync_taken`, `is_taken`, `was_taken_deleted`, `clear_taken`, and `concrete_keys`.
- Per-key `dependencies`, `guard`, and `kv_journaled` plumbing on `kv_save`/`kv_remove`.
- `classify_store` (`Matches_base | Own_earlier | Own_newer | Other_newer`) and `superseded` flags.
- `touches`/`related` splitting concrete keys from reconcile keys (which allowed an older refused `_meta` switch to survive after a newer switch committed — F19).
- In-flight replay tracking and claimed journal state (F12).

## Where the Rule Changes Promises in the PR Description

- **Conflicting edits when closing a page:** instead of dropping or merging a closing tab's edit when another tab saved the same slide in the meantime, Hazel now recovers the closing tab's version as a separate slide with the next free name.
- **Two tabs editing program vs. chat on the same slide:** because freshness is per slide rather than per key, one tab's program edit and another tab's assistant message on the same slide no longer combine into one mixed slide; the last live save wins as a complete slide, or a conflicting close recovers as its own slide.
- **Unstamped `dev` records (Rule 5):** KV records stored without stamp headers decode with sentinel stamp `("", 0)` and open intact. (The PR description's note that slides from before the #3542 → #3553 split format open empty still applies to pre-#3553 schemas.)

## Nearest Existing Helpers for New Helpers >30 Lines

- **`SlideStore.recover_conflict` (`src/web/app/editors/slides/SlideStore.re:439-495`):** nearest existing helpers are `SlideStore.save_selected` (`SlideStore.re:947-979`) and `ItemPersist.save` (`src/haz3lcore/zipper/ItemPersist.re:119-165`). Neither could be reused directly because startup conflict recovery runs inside a single replay transaction over a read snapshot (`~get`) without mutating live editor state and must clone all `item:*` entries to fresh UUID keys under a deterministic `rec-<writer>-<seq>` storage id.
- **`SlideStore.plan_tx` (`src/web/app/editors/slides/SlideStore.re:517-600`):** replaces both `HazelDB.queue_requests` and `HazelDB.restore_patch` (`d490249df4:src/web/HazelDB.re:393-530, 839-900`) with one shared function handling both live commits (`~live:true`) and close-journal replay (`~live:false`).
- **`TwoTabLifecycle` (`test/Test_SlideTabs.re:2065-2735`):** replaces the prior `TwoTabLifecycle` (`d490249df4:test/Test_SlideTabs.re:1838-2190`); nearest sibling is `DeckHistory` (`test/Test_SlideTabs.re:435-895`), which tests slide-list membership (add/rename/delete) with disjoint slide ownership across 2 tabs rather than 2–3 tabs concurrently editing, undoing, switching, hiding, refusing, and closing mid-save on shared slides.

## Property `TwoTabLifecycle`: Model and Findings

`TwoTabLifecycle` runs random burst sequences over 2 or 3 tabs and 3 slides (`"a"`, `"b"`, `"shared"`) drawing from 10 actions (`Edit_prog`, `Edit_chat`, `Undo`, `Switch`, `Save`, `Commit_one`, `Refuse_save`, `Hide`, `Close_mid_save`, `Open` including in-flight startup replay interleaving) and checks three named properties after every state-changing step and on a settled fresh start:

- **`every_stored_slide_is_unmixed` (a):** every slide on raw disk and after journal recovery equals some tab's complete `(program, chat)` state at some moment.
- **`no_last_edit_is_lost` + `no_selection_regression` (b):** once settled, the last edit made on any slide appears in that slide or a recovered copy; and committing a queued save never regresses disk's selection away from a tab's already-committed slide.
- **`idle_save_writes_nothing` (c):** autosaving or hiding an unmodified, settled tab writes 0 IndexedDB mutations and adds 0 `localStorage` entries.

### Findings on `d490249df4`

Running the new `TwoTabLifecycle` against unmodified `d490249df4` production code immediately caught all four fault classes:

- **Mixed slides (a):** fails on every tested seed (`42, 1..11`). Seed `42` shrinks to 2 steps: `(3 tabs, [(2, Edit_chat); (1, Edit_prog)])` → `every_stored_slide_is_unmixed: slide a does not match any tab's state`.
- **F19 (`no_selection_regression`, b):** fails on every tested seed (`42, 1, 2, 3, 4, 5`). Seed `42` shrinks to 3 steps: `(3 tabs, [(0, Switch); (0, Switch); (0, Refuse_save)])` → `no_last_edit_is_lost (selection): regressed from shared to b`.
- **F18 (`idle_save_writes_nothing`, c):** fails on every tested seed (`42, 1, 2, 3, 4, 5`). Seed `42` shrinks to 4 steps: `(3 tabs, [(0, Edit_prog); (0, Hide); (0, Undo); (0, Open)])` and seed `5` to 3 steps: `(2 tabs, [(1, Edit_prog); (1, Hide); (2, Open)])` → `idle_save_writes_nothing (settled-hide): expected 0 writes/entries, got 1`.
- **F12 (`no_last_edit_is_lost`, b):** fails on every tested seed (`42, 1, 2, 3, 4, 5`, e.g. seed `42`: `(2 tabs, [(1, Edit_prog); (1, Switch); (1, Commit_one); (0, Commit_one); (0, Undo); (0, Edit_chat)])`), and the minimal 6-step in-flight-replay F12 trace `(2 tabs, [(0, Edit_prog); (0, Hide); (1, Open); (0, Undo); (0, Save); (1, Open)])` directly fails `TwoTabLifecycle.run` on `d490249df4` with `no_last_edit_is_lost (a): last edit missing from slide and recovered copies`.

### Bugs Caught on Our Own Branch During Development

1. **Seed 3 (`TwoTabLifecycle` slow):** committing the exact queued transaction (`seq = 1`) that `Hide` had just journaled (`jseq = 2`) left `t.journaled` dirty because `1 <= 2`, causing a subsequent idle `Hide` to write 1 entry. Fixed in `HazelDB.kv_journal` / `HazelDB.flush` by marking already-queued transactions with `b.seq` (and only new edits with `jseq`) and clearing on commit unless `b.seq < j`.
2. **Seed 2 (`TwoTabLifecycle` slow):** a slide-only save (`before_active == active`) committing after a switch rewrote `_meta` with the old selection. Fixed in `SlideStore.merge_index` by preserving `disk_active` whenever `before_active == active`.

### Quick-Test Runtime Budget

Measured solo with `bash test/run_node.sh test "SlideTabs"`:

- `SlideTabs 0` (runner startup baseline): `0.943 s`
- `SlideTabs 48` (`TwoTabLifecycle` quick, `~quick=4`): `1.309 s`
- **Incremental time added to quick tests:** **`+0.366 s`** (within the `0.5 s` budget).

## Price: 4,000-Line Slide Save Cost (Before vs. After)

Measured with `SlideRoundTrip` test 12 (`bash test/run_node.sh test "SlideRoundTrip" "12" -v`, Node dev JS):

| Row | `bytes` (before → after) | `head` (before → after) | `body+keys` (before → after) | `store` (before → after) | `save` ms (Node dev) | `open` ms (Node dev) |
|---:|---:|---:|---:|---:|---:|---:|
| 1 | 149,178 → 149,178 | 148,491 → 148,491 | 687 → 687 | 4,265,255 → 4,265,255 | 129.03 → 116.05 | 1,837.50 → 1,952.82 |
| 2,001 | 149,567 → 149,567 | 148,494 → 148,494 | 1,073 → 1,073 | 4,265,258 → 4,265,258 | 119.75 → 113.33 | 1,862.59 → 1,960.22 |
| 4,000 | 149,059 → 149,059 | 148,489 → 148,489 | 570 → 570 | 4,265,253 → 4,265,253 | 122.47 → 117.30 | 2,094.84 → 2,179.81 |

Bytes written, head size, changed body+keys size, and total store size are byte-for-byte identical before and after; Node dev save time shows no regression.

## Checks Run

- `dune build @fmt`: passed (clean diff).
- `make ci-check` (`scripts/check_ppx_fuse_fun.sh` + `dune build @check --profile release`): passed.
- `make ci-test-perf` (`dune build @test-perf --profile dev`): passed.
- `scripts/check-interfaces.sh`: passed (`every src/**/*.re has a .rei or is allowlisted (15 allowlisted)`).
- `scripts/check_test_clocks.py`: **not present in this repository** (`scripts/` has no such file).
- Slide, save, and database test groups (`^(HazelDB|Slide|SaveLeft|ItemPersist|ExportAll|LazyHydration|AgentPersist)`) with `QCHECK_SEED=42, 1, 2, 3`: **187/187 tests passed on all 4 seeds** (748 test runs, 0 failures, including slow `DeckHistory` and slow `TwoTabLifecycle` 300-case runs = 1,220 `TwoTabLifecycle` traces).
- Quick test suite (`dune build @test-quick --profile dev`): passed once.

## What Was Not Tried

- Interactive Chromium wall-clock timing (the environment has no browser harness or outbound access); incremental write cost and Node dev save/open timings were verified via `SlideRoundTrip` test 12.
- The full slow suite across unrelated compiler/evaluator groups (per project guidance, only `@test-quick`, `ci-check`, `ci-test-perf`, and the touched slide/save/database groups with slow tests and 4 seeds were run).
