# Editor Join Step (`bc89887742`) on `modules-solid`

Base examined: `origin/finish/modules-solid` at `f01c731450df9fb0c4e6b289a7393d5d614ee909`.
Source commits examined:
- Step commit: `bc89887742` (`Join cells, rename and outline editing on the five module steps`, 30 `src/` files, `+715/-432`)
- Later cross-editor cleanup commit in `198fbce968..origin/finish/neon-editors`:
  - `240c259571` (`Remove duplicate handoff/block/gap/slices code, catch-alls and stale EditTools doc` — 6 `src/` files, `+79/-69`; its 2 comment lines in `Rename.re` and `Info.re` are counted under `#3589`)

---

## 1. Its Own Idea

**What one can do:** Use the outline sidebar (`#3575`, `#3596`), cell stack / module zoom (`#3580`, `#3581`), entry editing (`#3595`), and inline rename (`#3589`) **together as one coherent editor** — without stale key-handoff decisions, lost zoom context, broken multi-row outline selection across undo/redo, or wrong clipboard contents when keys arrive faster than React/Bonsai re-renders.

**By which rule:**
1. **Live-state handoffs and clipboard (`CodeEditable`, `ProjectorView`, `CellStack`):**
   - `ProjectorView.key_handoff` takes a decoded `Direction.t` instead of raw `Key.t` (removing `move_dir`), and `CodeEditable.View.move_handoff` decides cell escape / projector handoff from a decoded `Action.move` against the **live** caret model (in the listener for a single editor, in `CellStack.dispatch` for a multi-cell stack, preventing stale-render double-escapes when typing fast).
   - `CodeEditable.Update.CopySelection(bool)` (forwarded through `CodeSelectable` and `CellEditor`) copies from the **live** zipper selection inside `Update`, rather than reading the stale rendered model in `View`, keeping clipboard side-effects out of the action log / replay.
2. **Zoom-preserving cross-pane edits (`CellStack`, `ScratchMode`, `Page`):**
   - `CellStack.keep_zoom` re-applies the active zoomed module path after edits that bypass the zoomed cell (agent edits, `EditEntries`, slide load); `ScratchMode` resets the stack (`CellStack.restore([])`) on full slide reset/replace.
   - `Page.re` routes outline `~zoom`, `~open_cell`, and `~edit` through one `on_program` helper that always activates `Scratch(Cell(MainEditor))` first, so outline actions never misfire into a previously focused result pane or another mode.
3. **Outline ↔ Rename ↔ Focus-History integration (`OutlineCommand`, `OutlineEdit`, `OutlineFollow`, `OutlineSidebar`, `OutlineControl`, `FocusEffect`, `JsUtil`):**
   - `OutlineCommand` adds `RenameAt(Id.t)` (bound to `F2` / configured `RenameSymbol` shortcut) and `OutlineEdit` dispatches it as `CodeEditable.Update.RenameField(Open(Some(id)))` without losing row focus.
   - `EntryEdit.preview` checks structural edit legality without mutating the zipper, letting `OutlineEdit` show accurate drop targets and enable/disable menu items across zoomed/unzoomed programs.
   - `FocusEffect.PageFocus(string, list(string))` + `page_selection` / `select_page` (via `JsUtil.query_all`) preserve multi-row `.history-focus[aria-selected]` outline selections across undo/redo remounts.

**The law that judges it:**
- **Stale-render / multi-key equivalence:** Fast bursts of moves/edits/copies in a cell stack produce the exact same final caret, active cell, clipboard, and zoomed program as slow frame-by-frame input (`Test_CellStack.re`).
- **Outline-to-rename & zoom coherence:** Triggering `F2` (or custom `RenameSymbol` binding) from a focused outline row opens `RenameField` on that declaration; agent edits, outline `EditEntries`, and slide restores never drop or corrupt the active zoom (`Test_EntryPath.re`, `Test_EntryEdit.re`, `Test_CellStack.re`).
- **Module-keyword paste recovery:** Pasting `module M = {}` into a broken module keyword and inserting `>` reassociates cleanly (`Test_Reassociate.re`).

---

## 2. Every Hunk of `src/`

Totals across `bc89887742` (140 hunks, `+715/-432`) + `240c259571` (18 hunks, `+79/-69`) (**158 hunks, `+794/-501` = 1295 lines**):

| Class | Hunks | Lines (`+add/-del`) | Total lines |
|---|---:|---:|---:|
| **OWN** | 158 | `+794/-501` | **1295** |
| **OLD MODULES** | 0 | `+0/-0` | **0** |
| **DONE THERE** | 0 | `+0/-0` | **0** |
| **DOUBTFUL** | 0 | `+0/-0` | **0** |
| **Total** | **158** | **`+794/-501`** | **1295** |

### Empirical & codebase verification on `f01c731450`
Checked directly against `f01c731450`:
- `JsUtil.query_all`: absent from `src/util/JsUtil.re`.
- `ProjectorView.key_handoff`: still takes `Key.t` and calls `move_dir(key)` at `ProjectorView.re:680,713,731`.
- `CodeEditable.Update.CopySelection` & `CodeEditable.View.move_handoff`: absent from `src/web/app/editors/code/CodeEditable.re`; `selection_has_refractors` and `copy_selection` are still in `CodeEditable.View` (`CodeEditable.re:821,837`).
- `FocusEffect.PageFocus`: absent from `src/haz3lcore/projectors/FocusEffect.re` (arrives with `#3560`/`#3596`, then extended here to carry `list(string)` selected peer ids).
- None of the 158 hunks reference old labeled-tuple modules (`OLD MODULES = 0`, `DONE THERE = 0`).

### Step commit `bc89887742` (140 hunks, `+715/-432`, all **OWN**)

| File | Hunks | Lines | Class | Notes |
|---|---:|---:|---|---|
| `src/haz3lcore/projectors/FocusEffect.re` | H1–H4 | `+25/-4` | **OWN** | Extend `PageFocus(id, selected)` with `page_selection` / `select_page`. (Depends on `#3596`/`#3560` `PageFocus`.) |
| `src/haz3lcore/projectors/FocusEffect.rei` | H1–H2 | `+5/-1` | **OWN** | Export updated `PageFocus` and `page_selection`/`select_page`. |
| `src/haz3lcore/tiles/EntryEdit.re` | H1–H3 | `+39/-2` | **OWN** | Preview/check caching for outline drag & menu legality. (File added by `#3595`.) |
| `src/haz3lcore/tiles/EntryEdit.rei` | H1 | `+3/-0` | **OWN** | Export `preview` helper. |
| `src/haz3lcore/zipper/action/Action.re` | H1–H2 | `+1/-1` | **OWN** | Reorder `CantRename` after `Entry_edit_failure` (trivial when ported in order). |
| `src/haz3lcore/zipper/action/Action.rei` | H1–H2 | `+1/-1` | **OWN** | Matching interface order. |
| `src/util/JsUtil.re` | H1 | `+6/-0` | **OWN** | `query_all(selector)` helper (independent!). |
| `src/util/JsUtil.rei` | H1 | `+3/-0` | **OWN** | Export `query_all`. |
| `src/web/app/Page.re` | H1–H3 | `+11/-15` | **OWN** | Unify outline `~zoom`/`~open_cell`/`~edit` via `on_program` activating `Scratch(Cell(MainEditor))`. (Depends on `#3575`/`#3580`/`#3596`.) |
| `src/web/app/common/ProjectorView.re` | H1–H4 | `+4/-30` | **OWN** | Remove `move_dir`; change `key_handoff` to accept `Direction.t`. |
| `src/web/app/common/ProjectorView.rei` | H1 | `+1/-1` | **OWN** | Update `key_handoff` signature. |
| `src/web/app/editors/cell/CellEditor.re` | H1 | `+1/-0` | **OWN** | Allow `CopySelection(_)` in `ReadOnly` mode. |
| `src/web/app/editors/code/CodeEditable.re` | H1–H14 | `+130/-158` | **OWN** | Move clipboard copy to `Update.CopySelection(bool)`; extract `View.move_handoff`; gate `dispatch_key ~handoff=(selected && !keys_on_focus)`. |
| `src/web/app/editors/code/CodeEditable.rei` | H1–H2 | `+9/-0` | **OWN** | Export `CopySelection` and `move_handoff`. |
| `src/web/app/editors/code/CodeSelectable.re` | H1–H4 | `+4/-0` | **OWN** | Forward `CopySelection(bool)` in `CodeSelectable.Update`. |
| `src/web/app/editors/code/CodeSelectable.rei` | H1 | `+1/-0` | **OWN** | Export `CopySelection(bool)`. |
| `src/web/app/sidebar/OutlineCommand.re` | H1–H10 | `+43/-10` | **OWN** | Add `RenameAt` command, shortcut-override lookup (`RenameSymbol`), zoom-aware `resolve`/`check`. (File added by `#3596`.) |
| `src/web/app/sidebar/OutlineCommand.rei` | H1–H4 | `+11/-3` | **OWN** | Updated `OutlineCommand` interface. |
| `src/web/app/sidebar/OutlineEdit.re` | H1–H32 | `+52/-67` | **OWN** | Unified `context` record (`root`, `program`, `zoom`, `shortcuts`), rename dispatch, cached drop previews. (File added by `#3596`.) |
| `src/web/app/sidebar/OutlineEdit.rei` | H1–H2 | `+9/-6` | **OWN** | Export `context` and updated `create`. |
| `src/web/app/sidebar/OutlineFollow.re` | H1 | `+16/-9` | **OWN** | Keep reveal scroll smooth across zoom/rename remounts. (File added by `#3575`.) |
| `src/web/app/sidebar/OutlineFollow.rei` | H1 | `+1/-1` | **OWN** | Matching interface. |
| `src/web/app/sidebar/OutlineSidebar.re` | H1–H11 | `+22/-9` | **OWN** | Highlight active zoomed row, wire `OutlineEdit.context`, preserve aria-selected peers. (File added by `#3575`.) |
| `src/web/app/sidebar/OutlineSidebar.rei` | H1 | `+2/-0` | **OWN** | Add `~active` parameter to `view`. |
| `src/web/view/CellStack.re` | H1–H15 | `+275/-99` | **OWN** | `keep_zoom`, `active`, live `move_handoff` inside `dispatch`, `RenameField` routing in zoomed cells, `CopySelection` in stack. (File added by `#3580`.) |
| `src/web/view/CellStack.rei` | H1–H2 | `+6/-1` | **OWN** | Export `active`, `keep_zoom`, updated `action`. |
| `src/web/view/OutlineControl.re` | H1–H4 | `+5/-1` | **OWN** | Pass `CodeEditable.Update.t` (for `RenameField`) and active zoom to `OutlineSidebar`. (File added by `#3575`.) |
| `src/web/view/OutlineControl.rei` | H1 | `+1/-1` | **OWN** | Matching `~edit` type. |
| `src/web/view/ScratchMode.re` | H1–H6 | `+24/-9` | **OWN** | Call `CellStack.keep_zoom` on persist load, agent edits, `EditEntries`; `CellStack.restore([])` on reset. |
| `src/web/www/style/outline.css` | H1–H4 | `+4/-3` | **OWN** | Active-zoom / selected-row outline styles. (File added by `#3575`.) |

### Later cross-editor cleanup commit `240c259571` (18 hunks, `+79/-69`, all **OWN**)

| File | Hunks | Lines | Class | Notes |
|---|---:|---:|---|---|
| `src/web/view/CellStack.re` | H1–H7 | `+67/-58` | **OWN** | Remove duplicate `move_handoff` branch by handling `Perform(Move(move))` directly in `dispatch`. |
| `src/web/app/sidebar/OutlineEdit.re` | H1–H3 | `+7/-3` | **OWN** | Reuse `block(ctx, i)` in `prepare` instead of recomputing. |
| `src/haz3lcore/tiles/EntryEdit.re` | H1–H3 | `+2/-3` | **OWN** | Simplify duplicate `gap` calculation in `into`. |
| `src/haz3lcore/tiles/ItemSpans.re` | H1–H3 | `+2/-4` | **OWN** | Remove redundant `slices` alias and tighten `def_head` exhaustive match. |
| `src/web/view/ScratchMode.re` | H1 | `+1/-0` | **OWN** | Catch-all explanation comment in `ScratchMode.Update`. |
| `src/haz3lcore/CompositionCore/ToolJsonDefinitions/EditTools.re` | H1 | `+0/-1` | **OWN** | Remove stale bullet about annotated modules whose types are used (`M.T`). |

---

## 3. The Same Places on `modules-solid` (`f01c731450`)

1. **`src/util/JsUtil.re` & `.rei` (completely independent!):**
   `query_all` does not exist on `f01c731450`; add right after `get_elem_by_id` (line 8):
   ```reason
   let query_all = selector => {
     let els = Dom_html.document##querySelectorAll(Js.string(selector));
     List.filter_map(List.init(els##.length, ~f=Fn.id), ~f=i =>
       Js.Opt.to_option(els##item(i))
     );
   };
   ```

2. **`src/web/app/common/ProjectorView.re` & `.rei`:**
   On `f01c731450`, `move_dir` is at lines 680–703 and `key_handoff` is at lines 713–747. Delete `move_dir`, change `key_handoff`'s second parameter from `key: Key.t` to `dir: Direction.t`, and switch directly on `dir` (`| Left => ... | Right => ...`). Update the sole caller in `CodeEditable.re:694`.

3. **`src/web/app/editors/code/CodeEditable.re/.rei`, `CodeSelectable.re/.rei`, `CellEditor.re`:**
   - On `f01c731450`, `selection_has_refractors` (`CodeEditable.re:821`) and `copy_selection` (`CodeEditable.re:837`) still live in `View` and read the rendered model. Moving them to `Update.CopySelection(bool)` and forwarding through `CodeSelectable.re` + `CellEditor.re` applies cleanly on `f01c731450` (note: on `f01c731450`, `CellEditor.Update.update` does not yet have `~mode` / `ReadOnly` gating — add the `CopySelection(_)` arm when read-only mode lands).
   - Extracting `View.move_handoff(~takes, model, move)` from `dispatch_key` (`CodeEditable.re:708`) works cleanly once `~takes` (from `#3580`) and `ProjectorView.key_handoff(~dir)` are present.

4. **`src/haz3lcore/projectors/FocusEffect.re` & `.rei`:**
   `PageFocus` and `schedule_found` arrive with `#3560`/`#3596` (absent on `f01c731450`); once `#3596` lands, extend `PageFocus(string)` to `PageFocus(string, list(string))` using `JsUtil.query_all`.

5. **Stack-created files (`CellStack.re`, `EntryEdit.re`, `OutlineCommand.re`, `OutlineEdit.re`, `OutlineFollow.re`, `OutlineSidebar.re`, `OutlineControl.re`, `outline.css`) & `Page.re` / `ScratchMode.re`:**
   None of these 8 modules exist on `f01c731450` yet — they are introduced by `#3575`, `#3580`, `#3595`, and `#3596`. When moving the stack onto `modules-solid`, fold the `join` + `240c259571` refinements into each part directly (or apply them as the final join step after all 7 parts are on `modules-solid`). Notice in `CellStack.re`: fold `240c259571`'s simplification from the start so the duplicate `handoff` computation is never introduced.

---

## 4. Tests

All tests in `bc89887742` use new module syntax; **none** speak of old labeled-tuple modules.

| Test file | Changes in `bc89887742` | Status on `f01c731450` | Comes along? |
|---|---|---|---|
| `test/Test_Reassociate.re` | `+23/-0` (`"paste into a broken module keyword"`) | Exists | **Yes — independent!** Can run directly on `f01c731450` right now. |
| `test/Test_RoundtripFuzz.re` | `+15/-0` (`two_modules` fixture) | Exists | **Yes — independent!** Can run directly on `f01c731450` right now. |
| `test/Test_ReadOnlyCells.re` | `+6/-0` (`CopySelection` check) | Exists | Comes along once `CopySelection` lands. |
| `test/Test_CellStack.re` | `+906` lines (fast bursts, live handoffs, zoom + rename + copy) | Absent | Waits on `#3580` + `#3589` + `join`. |
| `test/Test_EntryEdit.re` | `+41` lines (`preview` tests) | Absent | Waits on `#3595` + `join`. |
| `test/Test_EntryPath.re` | `+119` lines (`F2` / reassigned `RenameSymbol` shortcut on outline rows) | Absent | Waits on `#3575` + `#3596` + `#3589` + `join`. |

---

## 5. Faults Repaired in This Part — Still Broken on `modules-solid` (`f01c731450`)?

| Fault | Still goes wrong on `f01c731450`? | Evidence |
|---|---|---|
| **Clipboard Copy/Cut reads stale rendered selection in `CodeEditable.View`** (`bc89887742`) | **YES** | `CodeEditable.re:821–874` on `f01c731450` still runs `copy_selection()` in `View` against the rendered `model` before `Update` processes queued keys. |
| **Duplicate `move_handoff` / `block` / `gap` / `slices` & stale `EditTools` doc** (`240c259571`) | **N/A until parts land** (except `EditTools.re` already lacks that stale bullet on `f01c731450`) | Fold into `#3580`/`#3595`/`#3596`/`join` from the start. |
| **Multi-row outline selection lost on undo/redo** (`FocusEffect.PageFocus` in `bc89887742`) | **N/A until `#3575`/`#3596` land** | `PageFocus` does not exist on `f01c731450` yet. |
| **Zoom dropped on agent edits / `EditEntries` / slide load** (`ScratchMode.re` + `CellStack.keep_zoom` in `bc89887742`) | **N/A until `#3580` lands** | `CellStack` does not exist on `f01c731450` yet. |
