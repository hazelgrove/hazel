# When the inspector needs more space

The bar stays one line. If everything fits, it reads as it does today. A chevron opens Matthew Hammer’s panel above it. The editor gives up space so the caret stays visible. Long messages wrap in full. Γ opens the context. Both use Andrew Blinn’s folding rows.

![Twelve members and Units.Length.km at left. On the modules slide the two locals precede Units, Shape, Geometry and the closed prelude. Below, IO.read differs in its result.](light.png)

[The same four views in dark mode](dark.png) · Chromium mockups with Hazel’s CSS, Source Code Pro and IBM Plex Sans. The light palette comes from theme-generated.css and the dark values from the same Colors slide’s colors.tsv.

**One outline.** Give it a value, a type or the scope at the cursor, its naming context, available columns and rows, explicit folds and any path named by the diagnostic. It draws Hazel tokens with disclosure buttons. A module opens to members, a function to argument and result, a tuple or sum to entries. Only hidden content gets a triangle. Activate a name to open one definition at a time. A private type ends at its public name. Each row knows its path and binding when available.

**Open what fits.** Try one line first. Spend remaining lines across siblings before going deeper. Open and mark the path to a difference in both types. One shared row, “11 members agree”, opens the matching parts. Stack the two on narrow screens. “9 more members” opens another screenful. Only visible rows need layout. Explicit choices win over fitting, even when they cause scrolling.

**Remember choices** in the view by inspected occurrence or binding, side and member path. Retain them across resizing and unrelated edits. Forget a replaced binding or changed branch, including reordered positional children. Clear on changing document. No source folds, marks or undo steps.

**Operate** by click or Tab to a named button and Enter or Space. Announce expanded state, hidden count and the mismatch in words. Keep focus on the same control after it changes. Use the link beside a definition to jump to its binding. Type in Search to filter names with ancestors. Escape closes and returns focus. Drag the top edge or use arrows on its focusable separator.

**Retire** the flat context list, hover-only overflow and separate sample layout. Keep Hazel’s printer, Naming and the existing message and jump targets. Start with finish/2865-last for the outline. #3781 has the newer module-aware drawers but lacks the outline.

## Decisions for the maintainer

- Should overflow open the panel while typing? I recommend an explicit toggle that stays open as the cursor moves. Start at up to 40% of the window.
- Should Γ and the details compete for space? I recommend one panel at a time, retaining each view’s folds.
- Should search include the prelude? I recommend searching its names too, opening matching paths only while filtering.
