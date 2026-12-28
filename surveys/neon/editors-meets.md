# Carrying Over the Outline and Modular Editors Stack

Stack under review: `#3575`, `#3589`, `#3579`, `#3580`, `#3581`, `#3595`, `#3596`, and join `bc89887742` (plus follow-ups through `finish/neon-editors`), standing on `f3b6806d21` (`origin/finish/modules-five`).

Branches landing before this stack:
- **#2888 (printing row):** `origin/finish/row-top` (`7c9467f56c`; merge-base with `f3b6806d21` is `055f818112`)
- **#3705 (modules):** `origin/visible-modules/all` (`398092f31c`; `f3b6806d21` and `7c9467f56c` are both ancestors of `origin/visible-modules/all`)

Because `origin/visible-modules/all` already contains `origin/finish/row-top`, the 33 intersecting files below cover both branches (only `docs/modules.md` differs in `055f818112..origin/finish/row-top` without differing in `f3b6806d21..origin/visible-modules/all`, though `Skel.re` and `MakeTerm.re` in `visible-modules/all` contradict our prose there).

Per brief, **nothing is repaired in `Reassociate` or `Settle`** (`#2888` owns both; neither is touched by our editor stack, and `Rename.re:265`'s call `Settle.go(~was=z, ~root)` stays signature-compatible and ID-preserving under `#2888`).

---

## Summary of Non-Independent Meetings

| Classification | Files | Decision / Smallest Program |
|---|---|---|
| **Contradiction (1)** | `Insert.re`, `Insert.rei`, `Perform.re` (`settle`), `Test_Editing.re` | `Insert.go` `(Outer, (Some(t), _))`: ours gates on `closing` (`closes_selection`) while `#2888` gates on `!apart`; `Perform.settle` grout side lacks `!Insert.closes_selection` on `#2888`. Smallest programs: (a) `"a"\|` + `"` (typing `"a""b"`), (b) `x=¦` → `#` → select right across `#?` → `#` (`x=##¦?` vs `x=?##¦`). |
| **Contradiction (2) + Same idea twice** | `ItemSpans.re` ↔ `Segment.re`, `MakeTerm.re`, `Skel.re`, `docs/modules.md` | (a) `ItemSpans.inline_gap` vs `Segment.is_item_gap` → **ours (`ItemSpans.inline_gap`) goes**, use `!Segment.is_item_gap`. (b) `ItemSpans.grouped_body` vs `MakeTerm.item_body` → **ours (`ItemSpans.grouped_body`) goes** for parsing (`MakeTerm.item_body` stays and reparses at body sort); smallest program: `{ let x = 1, 2 3 }`. (c) `docs/modules.md` says `Sig` gaps have `mod_seq` (47) and points to `ItemSpans.grouped_body`, contradicting `Skel.re:90-91` (`mod_gap` 46 for both `Mod` and `Sig`) and `MakeTerm.item_body` → **update `docs/modules.md`**; smallest program: `type S = { let x : Int 1; let y : Int } in 1`. |
| **Same idea twice (obsolete patch)** | `ScratchMode.re`, `ScratchMode.rei` (`Scratchpad.persist`) | `#2888`/`#3705` deletes dead `Scratchpad.persist`; **ours (pattern-match update inside `Scratchpad.persist`) goes**, keep deletion. |

---

## File-by-File Analysis

### `src/haz3lcore/zipper/action/Insert.re` and `Insert.rei`
- **Other side (`row-top`, `visible-modules/all`, `#2888`):** Adds `~apart=false` to `Insert.go`, rewrites `insert_shard_core`/`replace_shard`/`wrap_balanced`, and adds at the `(Outer, (Some(t), _))` arm (`Insert.re:823`):
  `| (Outer, (Some(t), _)) when !apart && Token.closing_stringlit_or_comment(char, t) => Some(z)`
  (`Parser.ended` passes `~apart=true` when reading text; interactive typing uses `~apart=false`).
- **Ours (`#3575`):** Adds `closes_selection(char, z)` (`Insert.re:803`, `Insert.rei:34`) and guards the same arm with `when closing && Token.closing_stringlit_or_comment(char, t)` (where `closing = replacing && Token.is_string_or_comment_delim(char) && closes_selection(char, z)`), so typing `"` beside an intact string still starts a new string.
- **Verdict:** **Contradiction** at `(Outer, (Some(t), _))` (all other `#2888` hunks in `Insert.re` are independent).
- **Smallest programs:**
  1. `"a"|` (no selection) followed by `Insert("\"")`: ours gives `"a""|"` (allowing `"a""b"`), theirs swallows the quote and stays at `"a"|`.
  2. `x=¦` → `Insert("#")` → select right across `#?` → `Insert("#")`: pairs with `Perform.re` below (`x=##¦?` vs `x=?##¦`).

### `src/haz3lcore/zipper/action/Perform.re`
- **Other side (`row-top`, `visible-modules/all`, `#2888` + `#3705`):** Removes catch-alls in `resolve`/`settle`, adds `~deleted` and drops `~reassociate` on `Settle.go`, replaces `Zipper.put_down` with `Settle.type_text`, threads `~root` through `resolve`/`try_segment_paste`/`normalize_char_selection`, leaves `| (Insert(c), _, [_, ..._]) when Token.is_string_or_comment_delim(c) => Left` unguarded in `settle`.
- **Ours (`#3575`, `#3589`, `#3595`):** Adds `&& !Insert.closes_selection(c, was)` on that `settle` arm; adds `Rename`/`EditEntries` arms to `act`/`reformat`/`settle`; threads `~check_rename=?`; recovers tile pointer identity on `Move(Point | Start | End | Goal(Hole))`.
- **Verdict:** **Contradiction** on `settle`'s `Insert(c)` grout-side arm (paired with `Insert.re`; smallest program: `x=¦` → `#` → select right across `#?` → `#`, producing `x=##¦?` vs `x=?##¦`). All other changes (`Rename`/`EditEntries` in exhaustive `resolve`/`settle`, `~check_rename`, pointer sharing on `Move`) are **independent** (mechanically add `Rename`/`EditEntries` arms to `#2888`'s exhaustive matches and drop `~reassociate`).

### `src/haz3lcore/lang/MakeTerm.re` and `MakeTerm.rei`
- **Other side (`row-top`, `visible-modules/all`, `#3705`):** Replaces `module_body` with `item_body(sort, skel, level)` (`MakeTerm.re:1114-1179`), using `Segment.is_item_gap`, handling both `Mod` and `Sig`, splitting multi-line runs first (`between_lines`), and reparsing grouped bodies at `Skel.mk(~sort)`; removes unused `hosts_expression` from `.rei`.
- **Ours (`#3575`, `#3579`, plus shared line):** `Incr.read_item` uses `Segment.end_hole`; `from_segment_for_sem` wrapper; `MakeTerm.module_body` delegates to `ItemSpans.grouped_body`.
- **Verdict:**
  - `Incr.read_item` (`Segment.end_hole`), `List.rev(d.come)`, `from_segment_for_sem`: **independent**.
  - `module_body` (`ItemSpans.grouped_body`) vs `item_body`: **same idea twice + contradiction**. **`ItemSpans.grouped_body` goes; `MakeTerm.item_body` stays.**
- **Smallest program:** `{ let x = 1, 2 3 }` (or `{ let x = fun y -> y 1 }`). Ours (`ItemSpans.grouped_body`) joins at `Mod` precedence (`mod_gap` 46 > `comma` 44), parsing `(1, 2) ? 3`; theirs (`MakeTerm.item_body`) reparses at `Exp` precedence (`concave_grout` 34 < `comma` 44), parsing `1, (2 ? 3)`.

### `src/haz3lcore/tiles/ItemSpans.re` and `ItemSpans.rei` *(cross-file semantic conflict)*
- **Other side (`visible-modules/all`):** Did not edit `ItemSpans.re`, but introduced `Segment.is_item_gap` (`Segment.re:1260`), `MakeTerm.item_body` (`MakeTerm.re:1114`), and `Skel.re:90-91` (`mod_gap` for both `Mod` and `Sig`).
- **Ours (`#3575`, `#3595`):** Defines `ItemSpans.inline_gap` (`ItemSpans.re:569`) and `ItemSpans.group_gaps`/`grouped_body` (`ItemSpans.re:584,629`).
- **Verdict:** **Same idea twice + contradiction** (cross-file).
  - `ItemSpans.inline_gap` vs `Segment.is_item_gap`: **same idea twice — `ItemSpans.inline_gap` goes**, use `!Segment.is_item_gap`.
  - `ItemSpans.grouped_body` vs `MakeTerm.item_body`: **contradiction — `ItemSpans.grouped_body` goes** for parsing (smallest program `{ let x = 1, 2 3 }` above). Keep only the absorbed-gap index pass in `ItemSpans.read_part` for row boundaries.

### `src/haz3lcore/tiles/Segment.re` and `Segment.rei`
- **Other side (`row-top`, `visible-modules/all`):** Adds `is_item_gap`, `take_in`, `member_in`, `settle_reading`, etc.; adds optional `~make=?` to `IDs.replace` (compatible with `EntryEdit.re`).
- **Ours (`#3579`, `#3595`):** Extends `piece_equiv_mod_grout(~mold_sorts=false)` for incomplete definitions vs `Mod` members; adds `end_hole`.
- **Verdict:** **Independent** at file level (`piece_equiv_mod_grout` and `end_hole` are disjoint). Cross-file duplication with `ItemSpans.inline_gap` noted above (`Segment.is_item_gap` stays).

### `src/haz3lcore/derived/Indentation.re`
- **Other side (`row-top`, `visible-modules/all`):** Updates `is_incrementor` and threads `~boundary`/`~first` through `go`/`go_part`.
- **Ours (`#3595`):** Appends `resize_run` and `shift(~keep_blank=false, ...)`.
- **Verdict:** **Independent**.

### `src/haz3lcore/lang/Form.re` and `Form.rei`
- **Other side (`row-top`, `visible-modules/all`):** Moves `is_potential_token` from `Token` to `Form`, updates `Expansion`, removes `compound_remold_candidates`.
- **Ours (`#3589`):** Adds `atomic_classes` (`Form.re:787`, `Form.rei:35`), reading only `atomic_defs`.
- **Verdict:** **Independent**.

### `src/haz3lcore/zipper/action/Indicated.re` and `Indicated.rei`
- **Other side (`row-top`, `visible-modules/all`):** Factors `presented` out of `presented_ci` and handles `ExpectedSignatureName`.
- **Ours (`#3575`):** Extracts `at_caret`.
- **Verdict:** **Independent**.

### `src/haz3lcore/CompositionCore/CompositionGo.re` and `CompositionGo.rei`
- **Other side (`row-top`, `visible-modules/all`):** `Token.is_potential_token` → `Form.is_potential_token`, lexing-based `find_reserved_binder`, `Parser.recover`, removes `identifier_words`.
- **Ours (`#3589`, `#3595`):** Refactors `Utils`, replaces inline rename helpers with `Rename.go`, removes old member-separator cleanup.
- **Verdict:** **Independent** (disjoint line ranges; keep `Form.is_potential_token` and `Parser.recover`).

### `src/language/derivation/DrvInfo.re` and `DrvInfo.rei`
- **Other side (`row-top`, `visible-modules/all`):** Adds `ctx: Ctx.t` field and `~ctx` parameter to `derived`.
- **Ours (`#3589`):** Adds `quotes: option(Id.t)` field initialized to `None` in `derived`.
- **Verdict:** **Independent** (keep both fields and `~ctx`).

### `src/language/statics/Info.re`
- **Other side (`row-top`, `visible-modules/all`):** Adds `ctx_of_mark`, maps `i.ctx` in `map_ctx`, changes `ProductExpected` → `ProjectionExpected` in `get_binding_site`.
- **Ours (`#3589` + follow-ups):** Switches on `pre_labeled_info(info)` in `get_binding_site`; adds `$e`/`$v` guard, `Constructor(_, Some(None)) => None`, and `InfoDrv({ quotes, _ }) => quotes`.
- **Verdict:** **Independent** (disjoint arms inside `get_binding_site`; keep `pre_labeled_info`, `ProjectionExpected`, and our three arms).

### `src/language/statics/StaticsBase.re` and `StaticsBase.rei`
- **Other side (`row-top`, `visible-modules/all`):** `ProductExpected` → `ProjectionExpected` in `projection_carrier`, renames `fix_body_ana` → `refined_by_binder`, adds `set_marks_pat`/`fixpoint`.
- **Ours (`#3589`):** Extends `binding_site_of` for `Dot`, adds `member_sites`/`member_links`/`symbol_id`, updates `ids_referencing_binding`/`var_highlight_ids`.
- **Verdict:** **Independent**.

### `src/language/statics/Statics.re` and `Statics.rei`
- **Other side (`row-top`, `visible-modules/all`):** Passes `~ctx` to `DrvInfo.derived`; updates `~own_tvars`, `ProjectionExpected`, `ExpectedSignatureName`.
- **Ours (`#3589` + follow-ups):** Exports `custom_statics_of_head`; sets `quotes` in `drv_to_info_map`; preserves nested `pre_labeled_info` via `Map.update_exp` and `~cls=Exp(Var)` on lifted variable-constructors.
- **Verdict:** **Independent** (in `drv_to_info_map`, keep both `~ctx` and `quotes`).

### `src/web/view/ScratchMode.re` and `ScratchMode.rei`
- **Other side (`row-top`, `visible-modules/all`):** Deletes dead `Scratchpad.persist` (and `Init.find_documentation_slide`); simplifies `save_slide` for `Drv`; updates `add_shared`/`integrate_share`.
- **Ours (`#3575`, `#3580`, `#3581`, `#3596`):** Adds `outline`/`stack` fields, persistence keys, `FoldOutline`/`Stack`, updates `Scratchpad.persist` pattern match `| Code({ editor, agent, _ }) =>`.
- **Verdict:**
  - `Scratchpad.persist`: **same idea twice / obsolete patch — ours goes**, keep their deletion of `Scratchpad.persist`.
  - All other hunks (`stack`, `outline`, `Code` persistence, `add_shared`): **independent**.

### `src/web/www/style/editor.css`
- **Other side (`row-top`, `visible-modules/all`):** 1-line comment edit at line 660.
- **Ours (`#3589`):** Appends `.rename-field` CSS at EOF.
- **Verdict:** **Independent**.

### `docs/modules.md`
- **Other side (`row-top`, `visible-modules/all`):** `Skel.re:90-91` gives both `Mod` and `Sig` gaps `mod_gap` (46); `MakeTerm.item_body` regroups gaps and reparses at body sort.
- **Ours (`#3595`):** Prose at lines 215-227 states signature gaps have `mod_seq` (47) and cites `ItemSpans.grouped_body`.
- **Verdict:** **Contradiction** — update `docs/modules.md` to match `Skel.re` and `MakeTerm.item_body`. Smallest program: `type S = { let x : Int 1; let y : Int } in 1`.

### `bench/scaling/scaling.re`
- **Other side (`row-top`, `visible-modules/all`):** Changes `count` return type from `int` to `float` (`EditorWork.take_work`).
- **Ours (`#3579..bc`):** Appends `paths_budget()` using integer `count` comparisons.
- **Verdict:** **Independent** in concern (mechanical fix: use float comparisons `2. *. update >. rebuild`, `4. *. warm >. cold`, `%.0f` in `paths_budget`).

### `test/Test_Editing.re`
- **Other side (`row-top`, `visible-modules/all`):** 26 hunks across `perform_one (~root)`, `basic_tests`, `insertion_tests`, `segment_cache_tests`, `label_sort_tests`, operator runs.
- **Ours (`#3575`):** Adds 2 `char_selection_tests` expecting `x=##¦?` after closing `#` across `#?`.
- **Verdict:** Textually **independent**, semantically coupled to the `Insert.re`/`Perform.re` **contradiction** (both tests fail unless `!Insert.closes_selection` is preserved in `Perform.settle`).

### Remaining Test Files (`test/haz3ltest.re`, `test/QCheck_Util.re`, `test/Test_Reassociate.re`, `test/Test_AgentTools.re`, `test/Test_RoundtripFuzz.re`, `test/statics/Test_Statics_Modules.re`)
- **Verdict:** All **independent** (disjoint suite registrations, helpers, and test cases; none call removed/renamed symbols from `row-top` or `visible-modules/all`; re-verify `Test_Reassociate`'s `"paste into a broken module keyword"` under `#2888`'s rewritten `Reassociate.go` when carrying over).
