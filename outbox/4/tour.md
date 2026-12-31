# Search for a member of Units

```hazel live
module Geometry = {
  type Point = (Int, Int);
  let origin : Point = (0, 0)
} in
let p : Geometry.Point = Geometry.origin in
module Units = {
  module Length = {
    type T = Int;
    let km(n : Int) : T = n * 1000
  };
  let marathon = Length.km(42) + 195
} in
let distance : Units.Length.T = Units.marathon in
distance
```

The search must find the same binding the checker resolves. The law uses shadowed variables, with separate examples for the other kinds of entry. The count test measures a screen of bindings, including naming and rendering their types. Listing names to resolve shadowing or search is separate from laying them out.

Put the caret on the final distance. Open Γ. The local declarations precede the modules. Open Units and its Length member. Search for km, then JSON. Clear the field to return to your open modules. Activate distance to return to the declaration.

Change the final expression to Geometry.absent. The message lists the available members. The browser test uses a module with twelve entries so truncation would be visible. It checks the full list, opens the next page of the signature, resizes and closes the panel by keyboard, checks the program text, opens a recursive alias one level and searches the context including the prelude.

## In the running editor

These are Chromium captures of the built Scratch editor at 1,140 and 500 pixels wide, from `d1e28478a83986cb6a0691035b27f25b13b9860f`. The dark pictures use the dark palette from Hazel’s Colors slide.

| Cursor | Light | Dark | Narrow | What to look for |
| --- | --- | --- | --- | --- |
| The definition of Distance | [Light](../pictures/small-light.png) | [Dark](../pictures/small-dark.png) | [Narrow](../pictures/small-narrow.png) | Enter opens the result type one level. |
| Twelve members of Numbers | [Light](../pictures/huge-light.png) | [Dark](../pictures/huge-dark.png) | [Narrow](../pictures/huge-narrow.png) | The two inner modules fold on a narrow screen. |
| Units.Length.Metric.Distance | [Light](../pictures/nested-light.png) | [Dark](../pictures/nested-dark.png) | [Narrow](../pictures/nested-narrow.png) | Only split is too wide on the narrow screen. |

[The modules slide’s first section](../pictures/scope.png) shows local names, modules and the prelude. [A mismatch](../pictures/mismatch.png) marks just the two result types. [A long message](../pictures/message.png) wraps all twelve suggestions.

## The changed files <!-- changetour:files -->

### Context

- `src/haz3lcore/pretty/ScopeOutline.re`, `src/haz3lcore/pretty/ScopeOutline.rei`, `test/Test_ScopeOutline.re`, `test/haz3ltest.re`: Partition the visible context at the built-ins, search for members with ancestors and test shadowing, display and layout costs.
- `src/web/view/ContextInspector.re`, `src/web/view/ContextInspector.rei`, `test/Test_ContextInspector.re`: Render the section pages, jump buttons, search field and visible declarations and check the tags in the new tree.
- `src/web/app/Page.re`: Reset scope choices on changing the editor.
- `src/web/app/inspector/InspectorPanel.re`, `src/web/app/inspector/InspectorPanel.rei`, `src/web/app/inspector/CursorInspector.re`: Share the panel dimensions with the context, use full message lists and choose the same error as the bar.
- `src/web/www/style/cursor-inspector.css`: Replace the floating list and hover expansion with scope headings and search in the panel and improve the contrast of Γ on expressions.

### Layout

- `src/haz3lcore/pretty/ValueOutline.re`, `src/haz3lcore/pretty/ValueOutline.rei`, `src/haz3lcore/pretty/ValueOutlineView.re`: Allow a smaller automatic budget than a requested page and count a closing row only when it contains text.
- `src/haz3lcore/pretty/OutlineType.re`, `src/haz3lcore/pretty/OutlineType.rei`, `src/web/app/editors/code/TypeOutlineView.re`, `src/web/app/editors/code/TypeOutlineView.rei`: Display module members on separate rows, reveal paths during search and use the same row budget for a one-line projector and a closed scope entry.

### Messages

- `src/haz3lcore/TyDi/ErrorPrint.re`, `src/haz3lcore/TyDi/ErrorPrint.rei`: Let an open panel request every name in a suggestion list.
- `src/web/app/inspector/TypeComparisonView.re`, `src/web/app/inspector/TypeComparisonView.rei`: Prefix a difference within a type member with its name.
- `test/layout_browser.js`, `test/inspector_browser.js`: Share the scratch editor driver and check the two panels in Chromium.

### Handoff

- `outbox/4/title.txt`, `outbox/4/description.md`, `outbox/4/faults.md`, `outbox/4/tour.md`: Give a program to explore, the checks and their scope.

### Browser captures

- `outbox/pictures/**`: Show the small, twelve-member and deeply nested examples in light, dark and narrow windows, with the context, mismatch and long message alongside.
