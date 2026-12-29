# CompletionLaw 4 (`one_edit_law` and `kept_law`) — Cause Survey and Repairs

Baseline: `f417feb6b3` (`finish/line-in-steps`).
Final branch commit: `finish/neon-completion-law` (see commits below).
Nothing in `Reassociate` or `Settle` was modified.

## Baseline (20 seeds `810101..810120` on `f417feb6b3`)

- Test 56 (`completion by items is completion, after each key of an edit, more`, `one_edit_law`, 3,000 cases/seed): **9 / 20 fail** (`810101, 04, 06, 09, 10, 11, 17, 18, 19`).
- Test 58 (`warm completion agrees with cold and whole completion after each key, more`, `kept_law`, 1,500 cases × 5 steps/seed): **20 / 20 fail** (`810101..810120`).
- Zero failures were warm-vs-cold cache disagreements (`cold_difference`); all 29 baseline failures (and all subsequent failures surfaced in later rounds) were genuine bugs in per-item completion, whole completion, or both. No failure was an unobservable law requirement.

Note: In `seeds.log` (sharded runs), tests 56 and 58 failed on 8 and 18 seeds respectively; running tests 56 and 58 directly hit 9 and 20 seeds.

## Cause Table — Round 1 (8 distinct causes, 29 / 29 baseline failures)

| # | Cause | Baseline count | Seeds (test 56 / test 58) | Smallest program | Which answer was wrong | Repair & commit |
|---|-------|---------------:|---------------------------|------------------|------------------------|-----------------|
| 1 | **Trailing `\n` of a cut unit split off by indent heuristic (`rest = []`)** | 14 | **56:** 810101, 04, 06, 09, 10, 11, 17, 18, 19 (all 9)<br>**58:** 810103, 06, 10, 11, 17 (5) | `case 1\n  \| _ => 1\n\nx` (`Mod`) | **Kept (per-item) wrong.** `units_of` cuts after the blank line's first `\n`, leaving `[..., \n]` with `rest = []`; Heuristic 2 in `MemberLines.partition_segment` sees `spaces_after([]) = 0 <= inc_ind` and splits that lone `\n` off, moving the closer before `\n`. | `~keep_trailing_lb=Option.is_some(follows)` in `MemberLines.partition_segment` skips Heuristic 2 on `rest = []` for cut units (`5a61fba10a`). |
| 2 | **Parallel multi-partition completion in `whole` closes later partitions under an earlier open form's spilled sort** | 7 | **58:** 810105, 07, 08, 09, 15, 19, 20 | `let a = type T = (1;\nlet b = [1, (2` (`Mod`) | **Fresh (whole) wrong.** Completing later partitions simultaneously with an earlier open form closes them under spilled `Typ`/`Pat`/`Exp` sort (clipping `[1, (2)` to `[?]~1, (2)`). | Isolate ending member partitions in `complete_segment`, block later trailing-only partitions after open right-missing forms, remold later parallel leading/wrap partitions to `sort`, skip `complete_children` after an open right-missing tile, remold before `complete_item` in `complete_opened`, and remove the `947b5e56df` glue workaround in `units_of` (`5a61fba10a`, `715e3d95fc`, `69369ae4c4`). |
| 3 | **Sealed member boundary lost on pass 2 when a continuing opener has smaller indent than its member** | 2 | **58:** 810101, 16 | `module M = {\n  let b = if true then 1 ~ 2\n(\n  let c = if true then 1 ~ 2\n  let d = 1\n}` (`Mod`) | **Both wrong.** Pass 1 seals the member with `;`, but pass 2 uses `(` (indent 0) as `incomplete_indent` and swallows `let c`/`let d` (indent 2) past the synthesized `;`. | Complete an ending member partition alone within its member boundary (`complete_segment_deep(~follows=active_ending, ~cut=true, ...)`) in `complete_segment` (`5a61fba10a`). |
| 4 | **Trailing spaces or inline comments after `in`/`;` at a multiline partition end** | 2 | **58:** 810112, 13 | `case 1\n\| _ => let x = 1 in \nx` (`Exp`); `if true then\n  1; # c #\n2` (`Exp`) | **Kept (per-item) wrong.** `ItemSpans.completion_slices` cuts immediately after `in`/`;`, putting trailing spaces or `# c #` into the next slice where `reached` only checked `is_content \|\| is_linebreak`, whereas multiline completion intentionally preserves trailing spaces on the closer line (`CanonicalCompletion: closer-severance`, `CompletionVisualization: multiline`). | Widen `reached` in `units_of` to include `Piece.is_secondary(p)` before `hi` (`d37ea4b36f`; replaces the Round-1 `back_over` change that broke `closer-severance` and `CompletionVisualization: multiline`). |
| 5 | **Member cut after an already-complete trailing `in` when an earlier incomplete member shares the line** | 1 | **58:** 810102 | `let 2; let y = 1 in\ntype T = x (` (`Mod`) | **Kept (per-item) wrong.** `units_of` only checked incomplete `ends_with_in` tiles, not an already-complete trailing `in` (`ends_open`), so `per item` cut before `type T =` and remolded `TypeAlias` to `ModType`. | Share `takes_in_body` checking `ends_open(seg)` alongside open `ends_with_in` tiles (`5a61fba10a`). |
| 6 | **Bare rule exposed on pass 2 when an open `case` closes early at a prefix witness** | 1 | **58:** 810104 | `let a = 1 in\ncase 1\n e\n\| _ => 2` (`Exp`) | **Kept (per-item) wrong.** Pass 1 closes `case 1` at witness `e`, leaving `\| _ => 2` orphaned on pass 2; `units_of`'s `bare_rule` stopped unconditionally at the open `case`. | In `units_of`'s `bare_rule`, check `find_trailing_site` for a `TrailWitness` before a rule (`5a61fba10a`). |
| 7 | **`Segment.take_back` leaves stale child molds after reassembling a reclaimed shard** | 1 | **58:** 810118 (and 810120 in Round 2) | `module M = {\n  let b = case 1 \| 1 = y = 1 in 1 end;\n  let c = x -> 1\n} in 0` (`Exp`) | **Kept (per-item) wrong.** `take_back` called `reassemble` without settling newly captured children (and `remold` alone skipped children where `Tile.same_shape` matched), leaving stale `Pat` molds inside `Exp` children. | Call `settle(~was=seg, reassemble(seg'), sort)` in `Segment.take_back` (`5a61fba10a`, `715e3d95fc`). |
| 8 | **Bare 1-shard `TokInfix "in"` cut as an `in`-tile** | 1 | **58:** 810114 | `mo in dul= { let a = (1 };t z = 1` (`Mod`) | **Kept (per-item) wrong.** `Segment.is_in_tile` accepted 1-shard `TokInfix "in"`, splitting `"mo in"` from `" dul= { ... };"`. | Require `Tile.arity(t) > 1` in `Segment.is_in_tile` (`5a61fba10a`). |

## Additional Causes Uncovered After Round 1 (Seeds `810101..810130`)

| # | Cause | Seeds surfaced | Smallest program | Which answer was wrong | Repair & commit |
|---|-------|----------------|------------------|------------------------|-----------------|
| 9 | **`units_of` `reach` stops at inner `Some(_)` after blank-line absorption and misses `goes_on` with an outer open form** | **56:** 810118<br>**58:** 810101, 02, 05, 07, 08, 10, 12, 13 | `case 1\n  \| _ => (1\n\n  let a = 1;\n  let b = 2` (`Mod`) | **Kept (per-item) wrong.** After blank-line absorption with two open forms, `reach` stopped when an inner partition had `Some(_)` as its `member_end`, and did not extend across `goes_on` when an outer open tile remained (`has_outer`). | Extend `reach` via `after_blank` across deeper/continuing/`goes_on` partitions regardless of inner `member_end`, and across `has_outer && goes_on(seg)` (`715e3d95fc`). |
| 10 | **Non-deterministic fresh `debris` grout IDs in `witness_for`** | **58:** 810103, 11, 14, 19 | `let a = 1;\ncas x end` (`Mod`) | **Fresh (whole) wrong.** `witness_for` stored the raw concave grout ID (fresh `Id.mk()` in `whole` vs `deriving_grout` in `per item`) in `shard_records`. | Derive `debris` deterministically as `Some(Id.derive(~salt="debris", id))` from the witness token ID (`715e3d95fc`). |
| 11 | **Crash (`Tile.re:272`) when `Segment.skel` runs on an unregrouted slice with adjacent convexes** | **58:** 810119 | `let b = etest t y = x;\nmodule N = {  2 in\n\n  fun x -> 1);\nle1)t a = x;` (`Mod`) | **Both crashed.** On unregrouted `le1)t a`, `Skel.mk` shunted `t` on top of `)` and built `Post(Op(3), 2)`, making `opener_schedule` splice `(` at index 3 *after* `)` at index 2. | Add `skel_of` inserting virtual grout between adjacent shape mismatches while keeping original segment indices (`69369ae4c4`). |
| 12 | **Left mold shape, left grout bound, and stripped-edge insertions lost across completed slices** | **58:** 810104, 810122 | `[module M = {\n  let b = 1\n} in\nx = x` (`Exp`); `module M = {\n  let d = (1; 2\n ~en}` (`Mod`) | **Kept (per-item) wrong.** `remolded` hard-coded `Concave` for both `Segment.remold` (molding `x` as `Label` instead of `Exp` after `]`) and `Segment.regrout` (dropping original `~` before `en` after `)`), `strip_edge_grout` dropped trailing `~` without re-deriving `insertions`, and skipped partitions in `whole` dropped original `~` after a convex closer. | Thread `~shape` (mold shape skipping grout) and `~left` (`Segment.shape_affix` grout bound) into `remolded`/`remold_cache`, treat tuple labels and headless members as `goes_on`, re-derive `insertions` when `strip_edge_grout` strips grout, and sanitize skipped partitions in `whole` only when the preceding partition ends concave (`69369ae4c4`, `9c03c07555`, `2441a28ad2`). |
| 13 | **Crash (`Skel.Nonconvex_segment`) when `complete_item_uncached` skips regrouting a shape-invalid complete item** | **58:** 810130 | `mod~endule~ type M = {\n  let a = [1, (2\n};\nlet z = +  M.a` (`Mod`) | **Kept (per-item) crashed.** `complete_segment` calls `Segment.regrout_top` even with no incomplete tiles, whereas `complete_item_uncached` short-circuited on complete items without checking for adjacent shape mismatches. | Check `needs_completion` (single-pass check combining incomplete tiles, open ends, and shape mismatches with zero `Tok`/`TokInfix` mold lookups) in `complete_item_uncached` and `complete_members` (`9c03c07555`, `d37ea4b36f`). |

## Baseline Per-Seed Breakdown (`f417feb6b3`)

| Seed | Test 56 (`one_edit_law`) | Test 58 (`kept_law`) |
|------|--------------------------|----------------------|
| 810101 | Cause 1 (`(true, 203422)`) | Cause 3 (`(true, 236328)`) |
| 810102 | pass | Cause 5 (`(true, 12065098)`) |
| 810103 | pass | Cause 1 (`(true, 2555375)`) |
| 810104 | Cause 1 (`(true, 14140440)`) | Cause 6 (`(false, 3139434)`) |
| 810105 | pass | Cause 2 (`(false, 8308779)`) |
| 810106 | Cause 1 (`(true, 11608551)`) | Cause 1 (`(true, 1051344)`) |
| 810107 | pass | Cause 2 (`(true, 9694646)`) |
| 810108 | pass | Cause 2 (`(false, 4176848)`) |
| 810109 | Cause 1 (`(true, 10593859)`) | Cause 2 (`(true, 1688815)`) |
| 810110 | Cause 1 (`(true, 11342576)`) | Cause 1 (`(true, 14373915)`) |
| 810111 | Cause 1 (`(true, 6939258)`) | Cause 1 (`(true, 12686371)`) |
| 810112 | pass | Cause 4 (`(false, 2032573)`) |
| 810113 | pass | Cause 4 (`(false, 12958904)`) |
| 810114 | pass | Cause 8 (`(true, 5832819)`) |
| 810115 | pass | Cause 2 (`(true, 6999587)`) |
| 810116 | pass | Cause 3 (`(false, 2215627)`) |
| 810117 | Cause 1 (`(true, 11600056)`) | Cause 1 (`(true, 5332213)`) |
| 810118 | Cause 1 (`(true, 103927)`) | Cause 7 (`(false, 1749384)`) |
| 810119 | Cause 1 (`(false, 2414844)`) | Cause 2 (`(true, 10820463)`) |
| 810120 | pass | Cause 2 (`(false, 1942305)`) |

## Verification

- **20 original seeds (`810101..810120`) + 10 new seeds (`810121..810130`)**:
  - Test 56 (`one_edit_law`, more, 3,000 cases/seed): **30 / 30 PASS** (`d37ea4b36f`).
  - Test 58 (`kept_law`, more, 1,500 cases × 5 steps/seed): **29 / 30 PASS** on `d37ea4b36f` (20/20 original + 9/10 new) and seed `810122` **PASS** on `2441a28ad2` (**30 / 30 PASS**).
- **Full quick test suite** (`HAZEL_TEST_SHARDS=16 bash test/run_node.sh -q` on `2441a28ad2`): **12,797 tests: 0 failed, 7 skipped**.
- **`make ci-check`** (`scripts/check_ppx_fuse_fun.sh` + `dune build @check --profile release`): **PASS**.
- **`dune build @fmt`**: **PASS**.
- **`make ci-test-perf`**: **PASS** (78 / 78 tests; `Cold MakeTerm`: `979,857` calls, within `980,000` budget).
- **Quick-suite time added**: `test/Test_CompletionLaw.re` adds 1 quick test (`unfinished_parity`, 11 minimal reproducers) plus 1 assertion in `molded_below`. Running tests 74..75 took 1.343s total including ~1.15s node/bundle startup (~0.19s of test time, well under the 0.5s quick-test limit).

## Design, Helper Audit, and Diff Review

- **`src/` line changes (`f417feb6b3..2441a28ad2`)**: 5 files changed, **+753 / -335 lines** (`CanonicalCompletion.re`: +728/-326, `CanonicalCompletion.rei`: +8/-1, `MemberLines.re`: +8/-2, `MemberLines.rei`: +1/-0, `Segment.re`: +8/-6).
- **New/extended functions >30 lines and nearest existing code**:
  - `needs_completion` (`src/haz3lcore/derived/CanonicalCompletion.re:1366`, ~85 lines): nearest existing functions are `has_open_end` (`CanonicalCompletion.re:1469`) and `Segment.incomplete_tiles_deep` (`Segment.re:177`). Could not reuse them sequentially because adding a third tree walk (`needs_regrout`) pushed `PerfBudgets 44 Cold MakeTerm` to 1,045,834 calls (budget 980,000); combining all three checks into one zero-allocation pass kept `Cold MakeTerm` at 979,857 calls. Kept in step by `CompletionLaw` tests 56 & 58 comparing per-item and whole completion.
  - `reach` (`src/haz3lcore/derived/CanonicalCompletion.re:3675`, ~52 lines): extended the existing `reach` in `units_of` rather than adding a parallel traversal.
  - `skel_of` (`src/haz3lcore/derived/CanonicalCompletion.re:563`, ~26 lines): under 30 lines; mirrors `Segment.skel` (`Segment.re:1450`) with virtual grout at internal shape mismatches so `Skel.mk` preserves original segment indices.
- **Line-by-line diff review**:
  - Checked all optional arguments (`~keep_trailing_lb`, `~shape`, `~left`, `~line`, `~follows`) and cache keys (`remold_cache` keys on `item`, `shape`, `left`, `follows`; cleared by `clear_items` / `Swept.next_pass`).
  - Verified zero lazy catch-alls on controlled variant types (`Piece.t`, `Sort.t`, `Nib.Shape.t`, `Grout.shape`, `option`).
  - Verified `complete_segment_deep`'s `open_seen` child skip always re-enters on pass 2 via `remaining` (`incomplete_tiles_deep`), `closed_any`, and `exposed` (`has_open_end`, deep).
  - Verified `Reassociate` and `Settle` were untouched.
- **What was not looked at**: `Reassociate.re`, `Settle` (explicitly out of scope), `CompletionLaw` tests outside 56 & 58 on additional random seeds beyond quick/default runs, and UI/browser rendering.
