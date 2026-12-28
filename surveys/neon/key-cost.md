# Per-Key Cost in Long Programs (`chain` and `module`)

Measured on `finish/line-in-steps` (`f417feb6b3`) through `2f054b4e10` with `scaling.bc.js --definition SHAPE SIZE` (`--profile release`, V8 block counts via `bench/scaling/count_work.js`) for one digit (`"1"`) typed at the middle literal (`index = n / 2`). Top-down inclusive shares are from V8 Inspector CPU profiles (50 µs sampling interval, `--no-opt --no-maglev --no-flush-bytecode`) captured directly around the middle `act` (`Editor.Update.update`) and `calc` (`Editor.Update.calculate`) calls at `n = 1000`.

## Summary: Before vs. After (`--profile release`, thousands of V8 blocks, middle edit)

| Stage | Shape | 100 | 300 | 1,000 | 3,000 | 1,000 change |
|---|---|---:|---:|---:|---:|---:|
| Action (`Editor.Update.update`) | `chain` before | 112 | 318 | 1,030 | 3,088 | |
| Action (`Editor.Update.update`) | `chain` after | **39** | **104** | **332** | **983** | **-67.8%** |
| Action (`Editor.Update.update`) | `module` before | 611 | 1,829 | 6,027 | 18,127 | |
| Action (`Editor.Update.update`) | `module` after | **304** | **911** | **2,964** | **9,006** | **-50.8%** |
| Syntax (`Editor.Update.calculate`) | `chain` before | 735 | 1,805 | 5,826 | 18,200 | |
| Syntax (`Editor.Update.calculate`) | `chain` after | **212** | **629** | **2,230** | **7,286** | **-61.7%** |
| Syntax (`Editor.Update.calculate`) | `module` before | 1,173 | 3,217 | 10,942 | 34,727 | |
| Syntax (`Editor.Update.calculate`) | `module` after | **445** | **1,435** | **5,390** | **18,033** | **-50.7%** |

### Commit-by-Commit Progression (`n = 1000`, middle edit, release blocks)

| Commit | Change | `chain` act | `chain` syn | `module` act | `module` syn |
|---|---|---:|---:|---:|---:|
| `f417feb6b3` | Baseline (`finish/line-in-steps`) | 1,029,553 | 5,825,907 | 6,026,516 | 10,941,711 |
| `444f81afec` | Skip redundant `LocalReformat` walks on complete programs | 851,012 (-17.3%) | 5,825,907 | 5,576,773 (-7.5%) | 10,941,711 |
| `d830f89bda` | Reuse `(Mod, Written)` `ItemSpans` level on same-mold edits | 851,012 | 5,826,219 | 5,576,773 | 10,099,775 (-7.7%) |
| `3cae54b2ae` | Gate `TyDi.suggest_witnesses` + share/skip `TyDiCtx.candidates` | 851,012 | 4,542,973 (-22.0%) | 5,576,773 | 8,197,926 (-18.8%) |
| `766273ab63` | Precompute `Form.mold_of` & `arity_of_family` in static arrays | 446,975 (-47.5%) | 3,872,383 (-14.8%) | 3,975,289 (-28.7%) | 7,048,201 (-14.0%) |
| `9315d95b06` | `MakeTerm.Incr`: skip overwritten drops, zero-slice `map_items`, lockstep `changes`, fast `record_top_frame` | 446,975 | 2,664,058 (-31.2%) | 3,975,289 | 5,918,878 (-16.0%) |
| `ff1ec58143` | Lockstep `restore_identity_dirty`, skip empty copies in `Siblings.rescan`/`set_free`/`destroy_selection`, fast `Tile.nibs`/`ends_with_in` | 331,899 (-25.7%) | 2,528,049 (-5.1%) | 2,963,550 (-25.5%) | 5,814,677 (-1.8%) |
| `86ecf99b64` | Deep `ProgramMemo` summary hash + recursive `incomplete_tiles_memo` | 331,899 | 2,341,591 (-7.4%) | 2,963,550 | 5,435,164 (-6.5%) |
| `985bcbdfcf` | Avoid O(d²) `subtree(e)` walk on fresh nested levels + `large_item_budget` | 331,899 | 2,341,591 | 2,963,550 | 5,435,164 |
| `2f054b4e10` | Memoize `ProgramMemo` compound-tile summaries on `Piece.t` (`PhysMemo`) | **331,899** | **2,230,307** (-4.8%) | **2,963,550** | **5,390,193** (-0.8%) |

*(Note on `3cae54b2ae`: moving `CanonicalCompletion.for_editor` off the synchronous `TyDi` path shifted that work onto deferred `semantics`, while combined `syntax + semantics` still dropped; subsequent `Form.mold_of` and `ProgramMemo` changes cut `semantics` back down to 617k on `chain` and 1,092k on `module`.)*

---

## 1. Action + Settling (`Editor.Update.update` → `Perform.go`)

Baseline at `n = 1000`: `chain` = 1,030k blocks (now **332k**); `module` = 6,027k blocks (now **2,964k**).

| Function | Baseline `chain` | Baseline `module` | Why it walks | What would let it stop | Status |
|---|---:|---:|---|---|---|
| `Zipper.regrout_changed` → `ancestors_stale` & `Segment.stale_affix_ids` (`Zipper.re`, `Segment.re`) | ~60% (now ~53% of 332k) | ~14% (now ~20% of 2,964k) | In `chain`, the caret sits inside `let x500 = [10500] in`, so `let x500` is an ancestor whose parent siblings are all 1,000 `let` tiles; `ancestors_stale` runs `stale_affix_ids` → `tile_deep_stale` → `stale_in_seg` over every sibling and child. In `module`, `stale_affix_ids` walks all 1,000 sibling pieces in `{ ... }` and their children. | Track or bound staleness to the edited run/ancestor rather than re-verifying every untouched sibling and descendant on every key. | **Finding** (cross-cut `Form.mold_of` / `Tile.nibs` cut cost ~2x; structural fix needs staleness invariant across moves & edits) |
| `Relatives.settle` → `Segment.settle` → `remold_after` (`Relatives.re`, `Segment.re`) | ~10% (now ~28% of 332k) | ~45% (now ~52% of 2,964k) | In `module`, all 1,000 members are siblings in `{ ... }`. `settle_from` reaches the edited literal (`10500` → `105001`), sees `!molds_alike` because `t.form` (`Tok("10500")`) changed, and runs `remold_after` (`remold_level` / `remold_mod`) plus `inside` over all ~500 trailing members. In `chain`, `settle_from` walks all 1,000 `let`s comparing `molds_alike`. | In `Segment.settle`: treat same-mold `Tok` edits as not altering downstream molding (or stop `remold_after` once `(sort, shape, owed, line_start)` matches `before`); skip `phys_equal` spines. | **Finding only** (`Settle` owned by printing row) |
| `LocalReformat.snapshot` + `LocalReformat.go` → `Segment.incomplete_tiles_incr` (`LocalReformat.re`, `Perform.re`, `CachedSyntax.re`) | ~23% | ~7.4% | Ran **twice** per key (before `act` and after `settle`), each zipping the whole zipper and walking all 1,000 lines even when `before` was empty. | Short-circuit `LocalReformat.go` when `Id.Map.is_empty(before)` and reuse `CachedSyntax.missing_shards_for(z, syntax)` in `LocalReformat.snapshot`. | **Repaired in `444f81afec`** |
| `Segment.restore_identity_dirty` + `Zipper.split_window` (`Segment.re`, `Zipper.re`) | ~1% | ~13.6% | Built a 2,000-entry `Id` `Hashtbl` on `old` and looked up every piece of `neu` even though `settle`/`remold` keep every piece ID in exact order. | Lockstep scan over `(old, neu)` restoring identical pieces and marking same-ID changed pieces dirty without a hash table (falling back only on divergence); skip `split_window` scan when `dirty` is empty. | **Repaired in `ff1ec58143`** |
| `Insert.replace_shard` → `Zipper.destroy_selection` / `put_down_seg` → `Relatives.reassemble` (`Zipper.re`, `Relatives.re`) | ~1.3% | ~5.5% | `Zipper.destroy_selection` called `unselect` → `Relatives.reassemble` even when `Selection.is_empty(z.selection)`. Remaining ~8% of `module` act is `Zipper.delete` + `put_down_seg` copying 500-piece `pre` and running `Segment.reassemble`. | Skip `Relatives.reassemble` in `destroy_selection` when `Selection.is_empty`. Long-term: avoid O(N) `pre` copies in `Siblings.pop`/`push` (e.g. reversed `pre` or chunked sequence). | **Partially repaired in `ff1ec58143`** + finding |
| `Reassociate.go` (`request_of_relatives` + `siblings_have_orphaned_trailing_shard`) (`Reassociate.re`) | <1% | ~5.1% (now ~10% of 2,964k) | Fast-path guard requires `List.is_empty(ancestors)`. Inside `module M = { ... }`, `ancestors` is non-empty (`{...}` and `module M`), so it skips the fast path and walks all 1,000 siblings and their children twice. | Guard with `List.is_empty(Ancestors.local_missing_shards(ancestors))` instead of requiring `ancestors == []`. | **Finding only** (`Reassociate` owned by printing row) |
| `Zipper.rescan` → `Siblings.rescan` (`Segment.presplit_orphans`) (`Siblings.re`, `Segment.re`) | <1% | ~4.0% | Unconditionally copied `pre`, `suf`, and `pre @ suf` before checking whether any incomplete tile existed. | Check for incomplete tiles / multi-shard orphans before copying or concatenating. | **Repaired in `ff1ec58143`** |
| `Relatives.set_free` → `Segment.set_free` (`Relatives.re`, `Segment.re`) | ~2.4% | ~2.0% | Allocated `Segment.tiles(seg)` copy and computed `Segment.incomplete_tiles(pre)` + `Relatives.sort` (reversing all 500–1,000 pieces of `pre`) even when `suf` had no headless tile. | Check `has_headless` directly on `pre`/`suf` without allocating `tiles(seg)` or reversing `pre`; removed dead `Segment.tiles`. | **Repaired in `ff1ec58143`** |

---

## 2. Syntax + Layout (`Editor.Update.calculate` → `Buffer.set_tydi_buffer` + `CachedSyntax.calculate`)

Baseline at `n = 1000`: `chain` = 5,826k blocks (now **2,230k**); `module` = 10,942k blocks (now **5,390k**).

| Function | Baseline `chain` | Baseline `module` | Why it walks | What would let it stop | Status |
|---|---:|---:|---|---|---|
| `Form.mold_of` + `Tile.arity` / `Tile.nibs` / `Tile.ends_with_in` (cross-cutting leaf across all 4 profiles) | 14% calc, 27% act | 16% calc, 22% act | Every `Compound` mold query allocated `(fam, sort)` and ran polymorphic `Hashtbl.Poly.find`; every `Tok` ran `Hashtbl.find` + `List.find`; `Tile.nibs` called `mold` twice; `Tile.ends_with_in` reversed `label`. | Static array tables indexed by exhaustive `family_index` / `sort_index`, O(1) `Tok` fast path for plain operands (verified at startup), precomputed `arity_of_family`/`ends_with_in_family`, single-lookup `Tile.nibs` on complete tiles. | **Repaired in `766273ab63` & `ff1ec58143`** |
| `MakeTerm.Incr.join_level` → `record_top_frame` (`MakeTerm.re`) | ~14.6% (now ~8% of 2,230k) | ~23.4% (now ~17% of 5,390k) | Rebuilds `TermData` for all 1,000–3,000 pieces of the enclosing level on every edit inside `let f` / `module M`, previously also allocating `Aba.map_a`/`aba_triples` and unused `sides` on every unary/leaf node. | Fast-pathed single-piece `Op`/`Pre`/`Post` and direct `Bin` middle walk. Long-term: avoid storing the mutable outer `lv.seg` pointer on every untouched piece's `TermData`, so `record_top_frame` can update only changed items. | **Partially repaired in `9315d95b06`** + finding |
| `MakeTerm.Incr.read_items` → `drop` & `add` (`MakeTerm.re`) | ~17.6% (now ~17% in `add` alone of 2,230k) | ~9.2% (now ~15% of 5,390k) | Dropped all 1,000–3,000 enclosing-frame keys from `m_map`/`m_td` and immediately re-inserted the exact same keys from `d.come`. | Combine `d.come` first and skip dropping keys overwritten by `come`. Long-term: once `record_top_frame` and `compose_exp`/`compose_members` only emit changed bindings, `add` becomes O(log n) too. | **Partially repaired in `9315d95b06`** + finding |
| `TyDi.suggest_witnesses` → `CanonicalCompletion.for_editor` (`TyDi.re`, `Form.re`) | ~11–14% | ~12–14% | Ran whole-program completion on every keystroke even when the left token (`105001`) cannot prefix any compound delimiter. | Gate `suggest_witnesses` with `Form.is_compound_delimiter_prefix` (precomputed set of strict prefixes of multi-delimiter form tokens). | **Repaired in `3cae54b2ae`** |
| `MakeTerm.Incr.nested` → `ItemSpans.members` → `ItemSpans.build` (`ItemSpans.re`) | ~1.0% | ~12.0% | `ItemSpans.memo` disabled `can_reuse` for `(Mod, Written)`, rebuilding all 1,000 member spans on every key. | Enable `can_reuse` for `(Mod, Written)` (plus `literal(~empty=true)` check in `same_for_spans`). | **Repaired in `d830f89bda`** |
| `MakeTerm.Incr.parse_level` → `map_items` + `changes` (`MakeTerm.re`) | ~13.0% | ~5.2% | Sliced all 1,000 unchanged items via `ItemSpans.keyed` (`Array.sub` + `Array.to_list`) and built a 1,000-entry `Hashtbl` on every key. | Pass `(lo, hi)` ranges from `map_items`, compare directly against `lv.pieces` in `reuse` (slice only on miss), and walk `prev` in lockstep in `changes` (hash lazily on mismatch). | **Repaired in `9315d95b06`** |
| `MakeTerm.Incr.join_level` → `compose_exp` / `compose_members` (`MakeTerm.re`) | ~5.2% (now ~14% of 2,230k) | ~10.0% (now ~8% of 5,390k) | Rebuilds all 1,000 outer `Let` nodes and re-inserts all 1,000 into `TermMap` (`chain`), or walks all 999 `;` separators and rebuilds `Mod` (`module`). | Keep unchanged suffix `Let` terms/bindings in `compose_exp` and incrementalize `Mod` separator spine in `compose_members`. | **Finding** |
| `Measured.Incr.of_segment` (`Partition.go` + chunk matching + `mk_chunked`) (`Measured.re`) | ~21.4% (now ~28% of 2,230k) | ~10.1% (now ~19% of 5,390k) | `Partition.go` rebuilds all 1,002 chunk token lists on every key, then `of_segment` hashes/matches `tokens_eq` on all 1,002 chunks and rebuilds prefix sums. | Incremental chunk partition (splice only the changed chunk(s) into a balanced tree/rope instead of rebuilding all 1,002 chunks). (`Tile.ends_with_in`/`Segment.is_in_tile` sped up `Partition.written_lines`.) | **Finding** (+ `is_in_tile` speedup in `ff1ec58143`) |
| `TyDiCtx.suggest_variable` & `suggest_lookahead_variable` → `Ctx.filter_shadowed` (`TyDiCtx.re`) | ~7.0% | ~3.6% | Walked and filtered the entire 500–1,000-entry `Ctx.t` **twice** per key, even for numeric/quoted prefixes that cannot match any identifier. | Share one lazy `candidates` across both via `TyDiCtx.suggest` and short-circuit digits/quotes in O(1). | **Repaired in `3cae54b2ae`** |
| `MakeTerm.consolidate_adopted` (`MakeTerm.re`) | <1% | ~4.0% | Repeated `Id.Map.find(term_data, rep)` for all 999 semicolon IDs sharing the same module `rep`. | Cache the last `rep` lookup locally across the single `List.iter`. | **Repaired in `9315d95b06`** |
| `ProgramMemo.incremental` (`ProgramMemo.re`) | ~4.5% | ~3.5% | Top-level-only `stamp` caused every edit inside `let f` / `module M` to collide in the same bucket, triggering repeated deep structural `(=)` against all cached versions on lookup and `enqueue_back`, plus repeated `has_more_pieces` scans. | Compute deep structural `(hash, count > 1000)` once per `Segment.t` (memoizing compound-tile summaries on immutable `Piece.t` via `Util.PhysMemo` so caret moves stay O(1)) and store it in `shared`. | **Repaired in `86ecf99b64` & `2f054b4e10`** |
| `Segment.global_missing_shards_incr` (`Segment.re`) | ~2.4% | ~1.4% | `incomplete_tiles_memo` only memoized top-level pieces, so edits inside `let f` / `module M` walked all 1,000 nested definitions. | Apply existing `Swept` `incomplete_tiles_memo` recursively to compound tiles (skipping leaf tiles). | **Repaired in `86ecf99b64`** |
| `MakeTerm.Incr.parse_item_full` (`subtree(e)`) on deeply nested lets (`MakeTerm.re`, `ItemSpans.re`) | — | — | On a fresh nested level (`old = None`), re-walked `subtree(e)` at every depth (`O(d²)`), surfacing on `nested lets, make term` (`n^1.51`) once O(n) work shrank. | Reuse `[e.bindings, ...kd.come]` when `old = None && joined`, plus short-list fast path in `ItemSpans.last_line` (`n^1.51` → `n^1.35`). | **Repaired in `985bcbdfcf`** |

---

## 3. Remaining Path to Sub-100ms at 1,000 Lines (Structural Proposals)

After the small, local removals above, per-key work at 1,000 lines is down **51–68%** across all four metrics, and every remaining large walk is structural:

1. **`Segment.settle` (`module` action ~52%, `chain` action ~28%)** *(printing row)*: stop remolding trailing siblings when a `Tok` edit preserves its mold (or when remold state converges with `before`), and skip `phys_equal` spines.
2. **`Zipper.ancestors_stale` / `Segment.stale_affix_ids` (`chain` action ~53%, `module` action ~20%)**: avoid rescanning every untouched sibling and descendant on every key by tracking or bounding staleness to the edited run/ancestor.
3. **`Reassociate.go` (`module` action ~10%)** *(printing row)*: replace the `ancestors == []` fast-path guard with `Ancestors.local_missing_shards(ancestors) == []`.
4. **`MakeTerm.Incr.record_top_frame` + `compose_exp` / `compose_members` + `read_items` `add` (`chain` syntax ~55%, `module` syntax ~60%)**: decouple untouched items' `TermData` from the outer `lv.seg` pointer and keep unchanged suffix/sibling terms instead of rebuilding and re-merging all 1,000–3,000 enclosing-level bindings on every key.
5. **`Measured.Incr.of_segment` (`chain` syntax ~28%, `module` syntax ~19%)**: incrementalize `Partition.go` and chunk indexing so editing one line updates only the affected chunk(s) instead of re-emitting and matching all 1,002 chunks.

## 4. What Was Not Looked At

- `Settle.re` and `Reassociate.re` implementations (left untouched per scope; findings only).
- Statics (`Statics.re` / `CachedStatics`), evaluator, casts, and DOM/Vdom rendering (`src/web`).
- Other scaling shapes (`table`, `case`, `list`) beyond `make ci-test-perf`'s 42-family scaling suite.
