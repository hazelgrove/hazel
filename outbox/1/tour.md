# Looking inside a module value

```hazel live
module Units = {
  module Length = { type T = Int; let km(n : Int) : T = n * 1000 };
  let marathon = Length.km(42) + 195
} in
Units
```

Fold and reopen Length. Its rows should return in the same order. Switching folds must leave the program, diagnostics and undo history alone. The tests cover the text drawer, with separate checks for the rendered rows and the editor action.

Probe the final Units and open its drawer. Click the heading of Length or Tab to it and press Space. Its members appear under it. The next row at the outer indentation is still marathon.

## Where the work goes

The model of a probe stays as it was. Its existing display settings invalidate the view, and CodeEditable.model_step recognises that the model stayed the same. The view stores choices by the sample object. They last while that sample is live. Shift+Escape resets them.

## The changed files <!-- changetour:files -->

### Rows

- `src/haz3lcore/pretty/ValueOutline.re`, `src/haz3lcore/pretty/ValueOutline.rei`: Adapt Andrew Blinn’s path choices, row count and breadth-first fit to a source that supplies children a page at a time.
- `src/haz3lcore/pretty/ValueOutlineView.re`, `src/haz3lcore/pretty/ValueOutlineView.rei`: Draw those rows with focusable disclosure and count buttons.
- `src/haz3lcore/pretty/OutlineValue.re`, `src/haz3lcore/pretty/OutlineValue.rei`: Supply children from evaluated modules, tuple entries, lists and applications.
- `src/haz3lcore/pretty/Abbreviate.re`, `src/haz3lcore/pretty/Abbreviate.rei`: Bound the syntax of a whole drawer value before stripping casts, retaining functions and visible type parameters.
- `test/Test_ValueOutline.re`, `test/haz3ltest.re`: Register the module row and reopening checks.
- `test/Test_Abbreviate.re`: Include nested modules in the shared runtime value generator.

### Drawers

- `src/haz3lcore/projectors/ProjectorBase.re`, `src/haz3lcore/projectors/ProjectorBase.rei`, `src/haz3lcore/projectors/ProjectorInfo.re`: Pass the same in-scope term printer to the drawer for module items and labels.
- `src/haz3lcore/projectors/implementations/ProbeProj.re`, `src/haz3lcore/projectors/implementations/ProbeProj.rei`: Measure and draw text samples with the outline and refresh the view on a fold.
- `test/Test_ProbeDrawer.re`: Open a nested module with real disclosure clicks and compare measured and drawn rows.
- `test/Test_Undo.re`: Check the refresh against a marked program and its history.
- `src/web/www/style/projectors/proj-probe.css`: Indent children and show disclosure controls and their focus rings.

### Design and handoff

- `outbox/inspectors/page.md`, `outbox/inspectors/light.png`, `outbox/inspectors/dark.png`: Show four proposed inspector views in both themes.
- `outbox/1/title.txt`, `outbox/1/description.md`, `outbox/1/tour.md`, `outbox/1/faults.md`: Describe this change and its limits.
