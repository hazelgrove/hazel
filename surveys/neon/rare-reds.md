# Rare Red Laws on `finish/line-in-steps`

Base commit: `f417feb6b3` (`origin/finish/line-in-steps`).
Branch pushed: `origin/finish/neon-rare-reds`.

This report covers the five laws that failed on a few of twenty seeds (`810101`–`810120` in `seeds.log`, plus `Outline 5` at seed `71020` and `Typing Order: Edits 89` at seed `131691`), plus two further `IncrementalLaw` parity bugs exposed during our twenty-seed verification sweeps (`820105` and `820114`).

## Summary of Findings (worst first)

1. **`IncrementalLaw 0` — five bugs across seeds `810102`, `810106`, `810111`, `810116`, and fresh seeds `820105`, `820114` (commits `ca6a7bdf37`, `e86e9cfddc`, `26a5bbdeea`)**
   - **1a. Local remolding dropped owed keywords across a restart after an open member head (`Segment.remold_after`, seed `810102`, `IncrementalLaw 8` at `Mod`)**
     - *Smallest program:* `let if ;let x = 1 in x\n ` at `Mod` root, typing `t` at `(1, 1)`.
     - *What one sees:* `require_settled` fails with `molds`: local `remold_after` molds `t` on line 1 as a variable, whereas whole `remold` molds `t` as a `then`-prefix (`TokInfix "t"`).
     - *Cause:* When `last_ended_name` keeps an open member head (`let`) in `pre`, `restart` jumps to the `Mod` `;` and puts `[let, if, ?]` into `before`. `remold_after` assumed every tile in `before` was closed and never passed `owed_after(~owed, before)` to `remold_level`, losing `if`'s owed `"then"`/`"else"`.
     - *Repair:* Pass `let owed = owed_after(~owed, before);` in `src/haz3lcore/tiles/Segment.re` (reusing `owed_after`, already defined in `remold_after`).
     - *Quick test:* `Test_IncrementalLaw.settled_cases` (`"a fresh-line keyword prefix after an open if before a semicolon"`).
   - **1b. Completion stopped before settling when remolding exposed a new incomplete tile (`CanonicalCompletion.complete_segment`, seeds `810102` Exp and `810111` Exp)**
     - *Smallest programs:*
       - `module M : { let x : Int } = { let x = 1 } in M.x` (delete `}`, insert `\n`, paste `let y = 2 in\ny`).
       - `module M : { type T = Int; let x : T } = { type T = Bool; let x = true; let y = x } in M.x` (after moving 15 tokens left, deleting `=`/`let` and putting down so an orphan `=` remolds an earlier `let`).
     - *What one sees:* `completion left a second pass work to do`.
     - *Cause:* Closing a tile (e.g. `{ ... }`) and running `Segment.settle` can remold a 1-shard complete token (such as a signature `let` or variable `let`) into a multi-shard incomplete tile (`ModLet`/`Let`), keeping `List.length(remaining) >= List.length(was_incomplete)` even though the pass completed a tile. `complete_segment` stopped recursing early.
     - *Repair:* Track `completed_ids` through `complete_segment` / `complete_segment_deep_with` in `src/haz3lcore/derived/CanonicalCompletion.re` and also continue when a chosen tile not in `completed_ids` has left `remaining`. Since each tile ID can enter `completed_ids` at most once, termination is guaranteed.
     - *Quick test:* `Test_CompletionLaw.remold_exposes_incomplete`.
   - **1c. Per-item completion split a cut unit's trailing blank-line break (`MemberLines.partition_segment` / `CanonicalCompletion.complete_segment`, seeds `810106` Mod and `810116` Mod)**
     - *Smallest programs:* `case x\n| 1 => 2 \n\nennd | y => ?` and `module M = {\n  type T = Int \n\nlet x : M.T = 1;\nx + x` at `Mod` root.
     - *What one sees:* `different completed pieces or source IDs`: whole completion puts `end;` / `};` on its own line (`| 1 => 2\nend;\nennd`), while per-item puts it before the blank line (`| 1 => 2end;\n\nennd`).
     - *Cause:* `units_of` cuts a blank-line partition after its first linebreak (`LB1`), leaving `LB2` at the start of the next unit. When `complete_item` re-ran `partition_segment` on that cut unit, `rest` after `LB1` was `[]`, so Heuristic 2 (`spaces_after = 0 <= inc_ind`) split `LB1` off as an emptied final line, unlike whole completion (where `LB2` followed `LB1`). Note: keeping Heuristic 2's EOF behavior when `follows = None` preserves `CanonicalCompletion: continuation 1` and `ModuleCompletion 100`.
     - *Repair:* Add optional `~keep_trailing_linebreak=false` to `MemberLines.partition_segment` (re-exported in `CanonicalCompletion.rei`) and pass `~keep_trailing_linebreak=Option.is_some(follows)` from `CanonicalCompletion.complete_segment`.
     - *Quick test:* `Test_CompletionLaw.multiline_blank_line_mod`.
   - **1d. Per-item completion failed to glue the line after an unsealed trailing `in` (`CanonicalCompletion.units_of`, fresh seed `820105` Mod)**
     - *Smallest program:* `type T(a) = Either(a, _)(T(a)); let h : a -> T = fun y -> 1; let x : T(Int) = R(L(true)); x` (12 tokens left, backspace, select left char, paste `"let y = 2 in\ny"`).
     - *What one sees:* `different completed pieces or source IDs`: whole and per-item print the same text and parse to the same term, but line 2's `y` (before `=`) is molded as `Exp` in whole completion (after `TokInfix "in"`) and as `Label` in per-item completion (at the start of its own unit).
     - *Cause:* `CanonicalCompletion.seal` skips inserting `;` when a partition already ends with a `Segment.is_in_tile` piece (which includes `TokInfix "in"`) and the next line is not a member head. `units_of` only glued `j` and `j + 1` when completion would *add* an `in`, not when one was already at the partition's end.
     - *Repair:* Mirror `seal`'s trailing-`in` check in `CanonicalCompletion.units_of` (`src/haz3lcore/derived/CanonicalCompletion.re`, commit `e86e9cfddc`).
     - *Quick test:* added to `Test_CompletionLaw.remold_exposes_incomplete`.
   - **1e. Concave grout at the start of a line zeroed leading-space indentation (`MemberLines`, fresh seed `820114` Mod)**
     - *Smallest program:* `module M = {\n  let x = 1;\n  let y = (2` (position 16, delete right token `=`, select right char, insert `"2"`, insert `"\n"` -> `module M = {\n  let x2\n[Grout(Concave)] 1;\n  let y = (2`).
     - *What one sees:* `read otherwise, whole:` — pass 1 of `whole` reads line 2 (`[Grout(Concave)] 1;`) as indent 0 (splitting `let x2` from ` 1;`), while pass 2 (after regrout drops or moves the concave grout) reads indent 1 and keeps `{` open through `let y = (2)}`.
     - *Cause:* Concave grout at the start of a line is boundary debris from a missing separator or operator (as `MemberLines.member_line_sort` already handled via `indent_from`), but `spaces_from`, `line_step`, `count_leading_spaces`, `partition_segment`, `continuation_line`, and `lead` all stopped counting leading spaces (or flipped `past_indent`) at `Grout({ shape: Concave, _ })`.
     - *Repair:* Add `is_concave_grout` and skip concave grout (never convex holes) across all line-start readers in `src/haz3lcore/tiles/MemberLines.re` (commit `26a5bbdeea`).
     - *Quick test:* added to `Test_CompletionLaw.remold_exposes_incomplete`.

2. **`Outline 0` (seed `810118`) and `Outline 5` (seed `71020`) — `TPat.Param` clobbered non-comma `MultiHole` IDs in `MakeTerm` (commit `baa9018e68`)**
   - *Smallest programs:*
     - `Outline 0`: `{ type\n(let x = 1 in 2) }` then insert `" T"` after `type` -> `{ type T\n(let x = 1 in 2) }`.
     - `Outline 5`: `y type T (let x = 1)` (at seed `71020`, `let x = 5 in theorem a = true in let y = 6 in y\n⧖type T (¿=¿)`).
   - *What one sees:* On `Outline 0`, warm outline kept `result [statement, type T [let false], statement]` while cold outline dropped `let false` (`result [statement, type T, statement]`). On `Outline 5`, `check_locations` reported 5 parsed items but only 4 outline rows.
   - *Cause:* In `MakeTerm.tpat_` (`src/haz3lcore/lang/MakeTerm.re`), `extra_ids` copied `IdTagged.ids(params)` onto `TPat.Param` whenever `params.term` was any `MultiHole(_)`, without checking `is_comma_tpat_list(params)` (even though `params_of_tpat` ten lines below only flattens comma lists). A non-comma `MultiHole` (such as a hosted expression `let x = 1 in 2` inside `type T (...)`) stays inside `Param`'s list, so copying its IDs onto `Param` overwrote `let`'s entry in `TermMap` with `TPat(Param(...))`. Cold `Outline.title` then returned `None` for the hosted binding, while a warm `Outline` cache hit on `let`'s unchanged pieces.
   - *Repair:* Gate `extra_ids` on `Param(_)` and `is_comma_tpat_list(params)` (listing all `TPat.term` and `unsorted` constructors explicitly, no catch-alls).
   - *Quick test:* `Test_OutlinePaths.nested_type_param`.

3. **`EntryPath 1` (seed `810119`, both `Exp` and `Mod`) — unowned `Seq` separators in `Outline` and desugared `SugaredLet` IDs in `Test_EntryPath.extent` (commit `eff9170a11`)**
   - *Smallest programs:*
     - Real `src/` fault: `(1; 2) @< Int >` (`Exp`) and `{ (1; 2) @< Int > }` (`Mod`).
     - Test oracle fault: `let f(1) = 2 in f` (`Exp`) and `{ let f(1) = 2 }` (`Mod`).
   - *What one sees:*
     - On `(1; 2) @< Int >` (seed `810119` case 108, ``(`é`; 2) @< SInt >``): `parsed 1, folded 0, open 0` — the outline dropped the static error on `Seq` completely.
     - On `let f(1) = 2 in f` (seed `810119` case 100): `parsed 0, folded 1, open 1` — `OutlineTree` counted the inexhaustive-pattern error on `fn f`, while the test's `extent` missed it.
   - *Cause:*
     - `Outline.build` only owned each span's `core`, excluding `sp.sep` (`;` of a `Seq` or a missing `;`'s concave grout). When statics attaches an error to `Seq` (whose rep ID is `;`), `EntryPath.of_piece` returned `[]` and `OutlineTree` dropped the count.
     - For `let f(1) = 2 in f`, `Statics` checks `SugaredLet.desugar`, attaching `Mark.InexhaustiveMatch` to the synthetic `Fun` ID. `ErrorSites.located` walks up to the `let` tile so `OutlineTree`, `ProblemCollection`, and `CodeWithStatics` all attribute it to `fn f`, but `Test_EntryPath.extent` walked only the undesugared `checked.term`.
   - *Repair:* Own `sp.sep` in `Outline.build`'s enclosing `level` (`src/haz3lcore/tiles/Outline.re`), ignore `;` in `EntryPath.at_caret`'s `indicated` lookup (`src/haz3lcore/tiles/EntryPath.re`) so the caret right after `;` still stays on the just-finished item, and extend `OutlineHarness.parsed_items` with `~at_binding` so `Test_EntryPath.extent` also includes the synthetic wrapper IDs of `SugaredLet.desugar(p, Exp.temp(EmptyHole))`.
   - *Quick test:* `Test_EntryPath.sugared_inexhaustive`.

4. **`Editing.Selections 0` (seed `810106`) — `Zipper.insert_segment` hijacked an `Inner` caret before an ancestor delimiter (commit `5de8009753`)**
   - *Smallest program:* `let x = ^^fold(3)i¦n x` with `Destruct(Local(Left, ByToken))` (Word Backspace).
   - *What one sees:* `caret after character 1 of '3'` (invalid `Inner(0)` on 1-char token `3`); for `^^fold(34)i¦n`, caret lands at `3¦4in` instead of `34i¦n`.
   - *Cause:* `Triggers.replace_left` calls `Zipper.insert_segment` with `z.caret = Inner(0)` on the right neighbor `in`. Because `in` is an ancestor delimiter rather than a right sibling, `Siblings.neighbor(Right, ...)` is `None`. `Zipper.insert_segment` passed `Inner(0)` straight into `directional_unselect(Right)`, which treated `Inner(0)` as indexing into the inserted segment and moved `3` onto the right side. `Zipper.put_down_core` right below it already worked around this exact bug by unselecting with `Outer` and restoring `z.caret`.
   - *Repair:* Unselect with `Outer` inside `Zipper.insert_segment` via `replace_selected(Right, seg, z)` and restore `z.caret` only when `Selection.is_empty(z.selection)`, then replace `Zipper.put_down_core` with `insert_segment` (net `-8` lines in `src/haz3lcore/zipper/Zipper.re`).
   - *Quick test:* added `let x = ^^fold(3)i¦n x` and `let x = ^^fold(34)i¦n x` (with `caret_fault` check) to `Test_SelectionEdits.word_backspace`.

5. **`Typing Order: Edits 89` at seed `131691` — belongs to `origin/finish/row-top`, left untouched**
   - *Smallest program on base `f417feb6b3`:* `"of_alfa_exp matched_arrow ? with ? end"`, copy `" ? with "` (25..33) and paste at 26.
   - *Verification on `origin/finish/row-top` (`7c9467f56c`):*
     - Ran `Typing Order: Edits` test 259 (`one edit leaves the expected text and settled code that reads whole`, 5,000 cases) at `QCHECK_SEED=131691`: **passed** (5,000 tried, 0 failures, 284.4s).
     - Also added `no_fault_case("of_alfa_exp matched_arrow ? with ? end", Copied(25, 33, 26))` in a temporary clone of `origin/finish/row-top` (trashed afterward): **passed** (1.08s).
   - Left untouched on this branch per instructions.

## Reuse and Design Choices

- `Zipper.insert_segment`: `Zipper.put_down_core` (`src/haz3lcore/zipper/Zipper.re`) already implemented the exact `Outer`-unselect-then-restore-caret workaround. Moving it into `insert_segment` let us delete `put_down_core` so all callers share one rule.
- `MakeTerm.tpat_`: `params_of_tpat` already gated flattening on `is_comma_tpat_list`. Gating `extra_ids` on `Param(_)` and `is_comma_tpat_list` keeps both in agreement.
- `Outline.re` / `EntryPath.re` / `OutlineHarness.re`: `Outline.build` already collected non-item piece IDs via `collect((add, own) => ...)` and `OutlineHarness.parsed_items` already visited every `Let`/`ModLet` exhaustively; we extended `parsed_items` with `~at_binding` rather than adding a second term walk.
- `MemberLines.partition_segment` / `MemberLines.is_concave_grout` / `CanonicalCompletion.units_of` / `Segment.remold_after`: extended existing parameters/helpers (`partition_segment`, `spaces_from`/`line_step`/`count_leading_spaces`/`continuation_line`/`lead` mirroring `member_line_sort`, `owed_after`, and `seal`'s trailing-`in` predicate) without introducing any new function or helper over 30 lines.

## Why Existing Properties Caught These (and Why They Were Rare)

All bugs were found by existing QCheck laws (`Editing.Selections`, `Outline`, `EntryPath`, `IncrementalLaw`, `Typing Order: Edits`), including `820105` and `820114` found during our own fresh-seed sweeps. Each required a narrow combination of editor state and syntax (e.g., fold immediately preceding an ancestor delimiter with an inner caret; unfinished `type T` followed by a parenthesized binding; `Seq` under `TypAp`; blank line after a multiline form at `Mod` root; remolding turning a 1-shard token incomplete; open `if` inside an open member head before `;` followed by a fresh-line `t`; partition ending in `TokInfix "in"` before a non-member `y =`; concave grout sitting between `\n` and a line's leading spaces). Every repair is pinned with a deterministic quick unit test so CI catches regressions at seed 42.

## Line-by-Line Diff Audit

Checked every changed hunk against all five review questions:
1. Optional arguments/keys/callbacks: `~completed_ids` is threaded through both `complete_children` and `complete_segment` in `complete_segment_deep_with`; `~keep_trailing_linebreak` defaults to `false` for all callers except `complete_segment` when `Option.is_some(follows)`; `~at_binding` defaults to `None`.
2. Early returns/branches: `Zipper.insert_segment` resets `caret` to `Outer` whenever replacing a non-empty selection and only restores `z.caret` on empty selection; `EntryPath.at_caret` still respects `~jumped` before skipping `;` in `Indicated.at_caret`.
3. Assertions: `word_backspace` now asserts `caret_fault == None` in addition to `deletion_fault`; `nested_type_param` checks `kept == cold`, rendered outline, and `check_locations`; `sugared_inexhaustive` checks `check_errors` at both `Exp` and `Mod`; `CompletionLaw` and `IncrementalLaw` tests assert full `completion == []` parity and `require_settled` after every key.
4. Invalid/empty/hole cases: `MakeTerm.tpat_` leaves every non-comma `MultiHole` (invalid/empty/hosted) with its own `TermMap` entry; `Outline` owns both `;` and missing-`;` concave grouts in `sp.sep`.
5. Stored values/caches: `completed_ids` is purely local to one `complete_segment_deep` call (no cross-call mutable state); `Outline` / `EntryPath` caches update naturally through `owned`.

## Verification

- **Lines of `src/` changed (`f417feb6b3..HEAD`):** `+206 / -59` (net `+147`; `59` lines of `src/` taken away, including `Zipper.put_down_core`).
- **Original failing seeds:** all verified green (`Editing.Selections 7` at `810106`; `Outline 5` at `810118` and `71020`; `EntryPath 13, 15` at `810119`; `IncrementalLaw 2, 8` at `810102`, `4` at `810106`, `2` at `810111`, `4` at `810116`; `IncrementalLaw 4` at `820105` and `820114`).
- **Twenty fresh seeds (`820101`–`820120`) on all four groups (`IncrementalLaw`, `EntryPath`, `Outline`, `Editing.Selections`):** **20/20 passed** (167 tests per seed, 0 failures, 3,340 test runs total, ~340–380 s per seed in parallel on `26a5bbdeea`).
- **Pre-push gates:**
  - `make fmt`: exit 0, clean `git diff`.
  - `make ci-check` (`scripts/check_ppx_fuse_fun.sh && dune build @check --profile release`): exit 0.
  - `make ci-test-perf` (`dune build @test-perf --profile dev`): exit 0.
  - Quick suite (`HAZEL_TEST_SHARDS=16 bash test/run_node.sh -q`): exit 0 (**12,801 tests: 0 failed, 7 skipped**).
- **Quick-test time added (above ~1.20 s runner baseline):**
  - `Editing.Selections #18` (`word_backspace`, +2 cases): ~0.07 s (1.274 s vs 1.208 s baseline)
  - `Outline #11` (`nested_type_param`): ~0.23 s (1.439 s)
  - `EntryPath #30` (`sugared_inexhaustive`): <0.02 s (1.192 s)
  - `CompletionLaw #72` (`multiline_blank_line_mod`): ~0.05 s (1.261 s)
  - `CompletionLaw #73` (`remold_exposes_incomplete`, 4 cases): ~0.44 s (1.645 s; #72+#73 together 1.694 s)
  - `IncrementalLaw #17` (fresh-line `t` case): <0.02 s (1.199 s)
  - **Total added to the quick suite:** ~0.8 s across all 6 tests (every individual test < 0.5 s).

## What Was Not Looked At

- Other failing laws in `seeds.log` outside the five assigned laws (`CompletionLaw 4/5`, `ReadBack: elaborated 0`, `Statics.Properties 1`).
- Browser / Chromium visual checks (not needed for these zipper/parser/completion/outline invariants).
- Full `@runtest` outside the four assigned groups across the twenty fresh seeds.
