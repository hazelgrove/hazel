# CompletionLaw 4 (`one_edit_law` and `kept_law`) — Cause Survey

Baseline: `f417feb6b3` (`finish/line-in-steps`).
Tests run standalone across all 20 seeds `810101..810120`:
- Test 56 (`completion by items is completion, after each key of an edit, more`, `one_edit_law`): **9 / 20 fail** (`810101, 810104, 810106, 810109, 810110, 810111, 810117, 810118, 810119`).
- Test 58 (`warm completion agrees with cold and whole completion after each key, more`, `kept_law`): **20 / 20 fail** (`810101..810120`).
- Zero failures were warm-vs-cold cache disagreements (`cold_difference`); all 29 failures are disagreements between per-item completion (`complete_items`) and whole-segment completion (`complete_segment_deep`).

Note: In `seeds.log` (sharded runs), tests 56 and 58 failed on 8 and 18 seeds respectively; running tests 56 and 58 directly hits 9 and 20 seeds (all 29 failures fall into the 8 causes below).

## Cause Table (8 distinct causes, 29 / 29 failures accounted for)

| # | Cause | Count | Seeds (test 56 / test 58) | Smallest program | Which answer is wrong | Planned repair |
|---|-------|------:|---------------------------|------------------|-----------------------|----------------|
| 1 | **Trailing `\n` of a cut unit split off by indent heuristic (`rest = []`)** | 14 | **56:** 810101, 04, 06, 09, 10, 11, 17, 18, 19 (all 9)<br>**58:** 810103, 06, 10, 11, 17 (5) | `case 1\n  \| _ => 1\n\nx` (`Mod`) | **Kept (per-item) wrong.** `units_of` cuts after the blank line's first `\n`, leaving `[..., \n]` with `rest = []`; Heuristic 2 in `MemberLines.partition_segment` sees `spaces_after([]) = 0 <= inc_ind` and splits that lone `\n` off into an empty partition, moving the multiline closer before `\n`. | Do not fire Heuristic 2 in `MemberLines.partition_segment` when `rest` is `[]` (no following line exists). |
| 2 | **Parallel multi-partition completion in `whole` closes later partitions under an earlier open form's spilled sort** | 7 | **58:** 810105, 07, 08, 09, 15, 19, 20 | `let a = type T = (1;\nlet b = [1, (2` (`Mod`) | **Fresh (whole) wrong.** `complete_segment` completes one tile in *every* partition simultaneously per pass, so later partitions close under an earlier open form's spilled sort (`Typ` clips `[1, (2)` to `[?]~1, (2)`, `Pat` clips `(let d = [1])` to `(?)~ let d = [1]`, `Exp` adds bogus `in?` to `module N = {` and `let?;`). | Complete only the first partition with work per pass in `complete_segment`, letting earlier partitions finish and settle the level's sort before touching later ones; remove the `947b5e56df` glue workaround in `units_of`. |
| 3 | **Sealed member boundary lost on pass 2 when a continuing opener has smaller indent than its member** | 2 | **58:** 810101, 16 | `module M = {\n  let b = if true then 1 ~ 2\n(\n  let c = if true then 1 ~ 2\n  let d = 1\n}` (`Mod`) | **Both wrong.** Pass 1 seals the member boundary after `(` with `;`, but on pass 2 `if` is closed so `(` (indent 0) becomes `incomplete_indent`, and `partition_segment` merges `let c` and `let d` (indent 2 > 0) past the synthesized `;`; `whole` swallows both `let c` and `let d`, `per item` swallows `let c`. | Finish an ending member partition within its own member boundary (before rejoining later members) in `complete_segment`, matching `units_of`'s member cut, so open forms cannot cross an already-decided member boundary on later passes. |
| 4 | **Trailing spaces or inline comments after `in`/`;` at a multiline partition end** | 2 | **58:** 810112, 13 | `case 1\n\| _ => let x = 1 in \nx` (`Exp`); `if true then\n  1; # c #\n2` (`Exp`) | **Fresh (whole) wrong.** `ItemSpans.completion_slices` cuts immediately after `in`/`;`, putting trailing spaces or `# c #` into the next slice (`reached` skips them), while `whole` leaves them at partition end and `place_trailing_shards` skips `back_over_boundary` for multiline forms, landing synthesized delimiters *after* `# c #` or trailing spaces. | In `place_trailing_shards`, back over trailing same-line spaces, comments, and concave grout for multiline forms too (stopping at linebreaks so multiline closers still stay on their own line). |
| 5 | **Member cut after an already-complete trailing `in` when an earlier incomplete member shares the line** | 1 | **58:** 810102 | `let 2; let y = 1 in\ntype T = x (` (`Mod`) | **Kept (per-item) wrong.** `let 2;` (incomplete) and `let y = 1 in` (complete) share line 1, so `member_ends` cuts before `type T =` (`TypeAlias`) even though `let y = 1 in` takes `type T =` as its `Exp` body and `seal` emits no `;`. `units_of` only checked incomplete `ends_with_in` tiles, not an already-complete trailing `in` (`ends_open`), so `per item` remolded `TypeAlias` into `ModType`. | Treat `ends_open(seg)` alongside open `ends_with_in` tiles when deciding whether a non-member-head next line continues a `…in` chain rather than starting a new member. |
| 6 | **Bare rule exposed on pass 2 when an open `case` closes early at a prefix witness** | 1 | **58:** 810104 | `let a = 1 in\ncase 1\n e\n\| _ => 2` (`Exp`) | **Kept (per-item) wrong.** Pass 1 closes `case 1` at prefix witness `e` (`case 1\n end`), leaving `\| _ => 2` orphaned on pass 2 so `whole` wraps from `let a = 1 in`. `units_of`'s `bare_rule` stopped at the open `case`, assuming it would absorb all following rules, so `per item` did not glue `let a = 1 in`. | In `units_of`'s `bare_rule`, do not stop at an open `case` if a prefix witness for `end` appears before the following rule. |
| 7 | **`Segment.take_back` omits `remold` after reassembling a reclaimed shard** | 1 | **58:** 810118 | `module M = {\n  let b = case 1 \| 1 = y = 1 in 1 end;\n  let c = x -> 1\n} in 0` (`Exp`) | **Kept (per-item) wrong.** `Segment.take_back` reclaims `=` for `Let` and calls `reassemble` without `remold`, leaving `1` molded as `Pat` inside `Let`'s `Exp` child. `complete_segment` passes `~was=seg` (post-`take_back`) to `Segment.settle`, which trusts child molds from `was`; in `per item`, `complete_members` leaves Member 1 untouched (`1` stays `Pat`), while in `whole`, Member 2 triggers `settle(~was=[], ..., Mod)` and fixes `1` to `Exp`. | Call `remold(_, sort)` in `Segment.take_back` whenever `taken` is true (matching the `contains_dup` branch right above it). |
| 8 | **Bare `TokInfix "in"` cut as an `in`-tile + `opener_reach` gluing across a same-line member `;`** | 1 | **58:** 810114 | `mo in dul= { let a = (1 };t z = 1` (`Mod`) | **Kept (per-item) wrong.** `Segment.is_in_tile` accepts 1-shard `TokInfix "in"`, cutting `"mo in"` from `" dul= { ... };"`; `opener_reach` on `"t z = 1"` hits `ended` (`;` at `Mod`) at the end of the previous unit with `cut = false` (same line) and returns `n = 1` instead of `0`, gluing `" dul= ...;"` without `"mo in"` so `settle` remolds `dul` from `Exp` to `Label`. | Require `Tile.arity(t) > 1` in `Segment.is_in_tile` (compound `…in` forms only), and return `n - 1` in `opener_reach` when `ended` is hit at the very end of the unit above regardless of `cut`. |

## Per-Seed Breakdown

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

Note: No cause is an unobservable law requirement — every one of the 8 causes reflects a genuine bug in either per-item completion, whole completion, or both.
