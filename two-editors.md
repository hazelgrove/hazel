# Two editors on a piece of the program: one mechanism?

**Cells** (#2469): opening a definition cuts its text into editors of its own; closing writes it back.
**Splices** (`livelits-mvp-core2`): client code inside a projector, marked by a `Splice` piece. Its editor is a window on the program's one zipper. Livelits and Table cells both use it.

**Answer: do not share who owns the text. Share the border: finding the piece that holds an id, its frame, entering and leaving.** Undo is already the same design. The two already nest: `integration/livelits-modular-editors` (#2635) has splices inside cells.

Dev has no shared form. Exercise cells are separate programs, joined only as terms (`CodeExercise.stitch_term`). Projectors hold syntax in place, without an editor.

| | Cells | Splices | Could be one? |
|---|---|---|---|
| **1. Cut, put back** | `ScratchFocus.mk_cell` copies header and body; the old text stays in `Divided.base` until `splice_entry` overwrites it. The cell owns the text. Ids survive. Edge whitespace stays outside, comments come in, indentation is cut and restored. Unfinished definitions don't open. | Nothing is cut: `Piece.mk_splice` wraps the code in place, and `SubEditor.mk` shows it. The zipper owns the text. Ids survive; `set_splice` makes new ones. Table leaves edge comments outside (`wrap_cell_value`). Unfinished code stays inside. | **No** |
| **2. Statics** | `Workspace.calculate_program` analyzes the assembled program, changed items only; `project_cell_statics` filters the result per cell. Until then the cell shows its old statics. | The program's own statics, whole program again (`CachedStatics.init`). The type comes from the surrounding code, e.g. `(code : Int)`. The inspector works as usual. | **Already one idea**: analyze the whole, look up by id. Cells are nearer (incremental). |
| **3. Undo** | One page history (`History.re`), a step per edit. Opening a cell is no step; after undo `RealizeView` reopens cells and drops vanished ones. | Same history, a step per edit or widget commit; drags can be quiet (`SetModelQuiet`). Splice and caret are in the snapshot. | **Yes**, nearly the same code. Cells are nearer: they also carry live caches over. |
| **4. Focus** | `Divided.active` names the pane. Arrows cross by `escape` and `escape_vertical`. Go to definition opens the other cell (`cross_cell_target`). | The caret's place decides (`Zipper.splice_context`); keys go to the main editor. Arrows cross in `Move.structural_move`. Go to definition stops at the border: the search never leaves the splice. | **Yes**; cells are nearer. In both, a selection stops at the border and copy/paste is the editor's own. Neither has its own find. |
| **5. Caret** | One per pane, measured in the pane's own layout. Untouched cells keep it over outside edits (`Divided.resplit`); recut ones usually start at the top. | One in all, measured from the splice's own (0,0) (`CachedSyntax.splices`). A widget commit throws it out. | **Frame and drawing: yes**; splices are nearer. **Number of carets: no.** |

## Why ownership must differ
A cell needs its own caret, its own left edge, and redrawing apart from the others. A splice's widget may rewrite the model around it at any moment; a copy would need merging.

## Smallest interface (a proposal, not built)

```reason
type step = Pane(Id.t, ScratchCell.side) | Splice(Id.t);
type path = list(step); /* outermost first; [] = whole editor */
type landing = Edge(Direction.t) | At(Point.t) | On(Id.t);

let find: (Id.t, Program.t) => option(path);
let frame: (path, Program.t) => option(CachedSyntax.splice);
let enter: (path, landing, Program.t) => option(Program.t);
let leave: (Direction.t, ~col: int=?, Program.t) => option(Program.t);
```

`CachedSyntax.splice` is the livelits' record: text, layout, projectors. Go to definition becomes `find`, then `enter(On(id))`; a closed cell is opened first. Start there: it closes the splices' gap.

## Leftovers
- On `livelits-mvp-core2` nothing calls `FocusEffect.keep_splice_focus`, which restores focus after typing in a splice; #2635 does, in `Main.re`.
- `SubEditor.Target.child/until/descend` and `CodeEditable.Channel` have no callers outside tests. `Grammar.re.orig` is a stray file.

## Open
- Nothing was run. Try first: go to definition out of a splice, and focus while typing in one.
- #2635 lacks recent work from both branches. Cost of catching up: unknown.
- Could windows be fast enough for cells? Needs measuring.
- #2662 only cancels the running evaluation on undo; that fits both.
