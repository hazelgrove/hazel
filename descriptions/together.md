This brings modular cells and zoom (#3581), outline edits (#3596) and F2 renaming (#3589) together.

Open definitions remain visible as the program changes. Moving, duplicating or deleting rows in the outline preserves the other open definitions and the current module wherever they still exist. Undo restores the program and its surviving views. Finishing an incomplete definition or pasting a new definition into an open cell keeps the resulting code visible.

**Try** this program.

```hazel
let a = 1 in
module M = { let x = a; let y = a } in
M.x + M.y
```

Zoom into `M`, open `x` as a cell and press F2 on its use of `a`. Rename it to `base`. The field opens in the active editor. The outer definition and the closed use in `y` change together, while `x` stays open and `M` stays zoomed. The result remains `2`.

The outline offers Rename alongside its editing, cell and zoom commands. Keyboard input follows the live caret even when several keys arrive before the next redraw. Open and Zoom activate the slide, also on coming back from Configuration. Select All and Copy or Cut see the same selection even in one frame. Reset and import clear the open cells and zoom.

**How it works.** `CellStack.follow` finds the surviving and new pieces of an edited cell by their ids. Paste uses the editor’s own `Ancestor.missing_middle_shards` to take missing delimiters in order.

**What must hold.** Editing through these views gives the same program as editing the whole slide. `Test_CellStack` also checks which pieces stay visible, which editor has the caret and what undo brings back. `Test_Reassociate` checks a paste into a broken `module` keyword.

**Stands on** #3596.
