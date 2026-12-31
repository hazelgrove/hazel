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

## The changed files <!-- changetour:files -->

### Context

- `src/haz3lcore/pretty/ScopeOutline.re`, `src/haz3lcore/pretty/ScopeOutline.rei`, `test/Test_ScopeOutline.re`, `test/haz3ltest.re`: Partition the visible context at the built-ins, search for members with ancestors and test shadowing, display and layout costs.
- `src/web/view/ContextInspector.re`, `src/web/view/ContextInspector.rei`, `test/Test_ContextInspector.re`: Render the section pages, jump buttons, search field and visible declarations and check the tags in the new tree.
- `src/web/app/Page.re`: Reset scope choices on changing the editor.
- `src/web/app/inspector/InspectorPanel.re`, `src/web/app/inspector/InspectorPanel.rei`, `src/web/app/inspector/CursorInspector.re`: Share the panel dimensions with the context.
- `src/web/www/style/cursor-inspector.css`: Replace the floating list and hover expansion with scope headings and search in the panel.

### Layout

- `src/haz3lcore/pretty/ValueOutline.re`, `src/haz3lcore/pretty/ValueOutline.rei`, `src/haz3lcore/pretty/ValueOutlineView.re`: Allow a smaller automatic budget than a requested page and count a closing row only when it contains text.
- `src/haz3lcore/pretty/OutlineType.re`, `src/haz3lcore/pretty/OutlineType.rei`, `src/web/app/editors/code/TypeOutlineView.re`, `src/web/app/editors/code/TypeOutlineView.rei`: Display module members on separate rows and reveal paths during search.
