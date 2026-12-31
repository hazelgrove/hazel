# Open the two types at IO.read

```hazel live
type Storage = {
  let a : Int; let b : Bool; let c : String;
  module IO : { let read : Int -> Int; let write : Int -> Int };
  let d : Int; let e : Bool
} in
module Cache = {
  let a = 1; let b = true; let c = "cache";
  module IO = { let read(n : Int) = n == 0; let write(n : Int) = n };
  let d = 0; let e = false
} in
module Store : Storage = Cache in
Store
```

The message and both marks must identify the edited part. Put the caret on Cache after Storage and open the arrow on the bar. IO.read returns Bool where Int was expected. Activate “6 members agree” to show the other five outer members and IO.write. Move to Store to follow the cursor.

The test substitutes one token, including in a shared type. It changes the depth, the side of the arrow and the number and order of surrounding declarations. This checks an unambiguous difference. In general the panel takes the first marked location and can mark more than one token.

## The changed files <!-- changetour:files -->

### Opening the panel

- `src/web/app/Page.re`, `src/web/www/style.css`: Reserve a row above the bar for one inspector at a time.
- `src/web/app/inspector/InspectorPanel.re`, `src/web/app/inspector/InspectorPanel.rei`: Handle the buttons, resize grip, keyboard, focus return and cleanup of drag listeners.
- `src/web/app/inspector/CursorInspector.re`, `src/web/app/inspector/CursorInspector.rei`: Pass the available space through the existing status views and use the expanded comparison at a type mismatch.
- `test/Test_TypeProj.re`: Locate the inspector beside the new button and compare its first reading, titles and link destinations with the projector.

### Following a difference

- `src/language/term/Typ.rei`: Expose the existing enumeration of token ids used by the type comparison.
- `src/haz3lcore/pretty/OutlineDifference.re`, `src/haz3lcore/pretty/OutlineDifference.rei`: Project the marks of Typ.diff onto the displayed parts, recording the first location and counting agreeing entries.
- `src/haz3lcore/pretty/ValueOutline.re`, `src/haz3lcore/pretty/ValueOutline.rei`, `src/haz3lcore/pretty/OutlineType.re`, `src/haz3lcore/pretty/OutlineType.rei`: Open the path to the selected difference even when it needs scrolling.
- `src/web/app/editors/code/TypeOutlineView.re`, `src/web/app/editors/code/TypeOutlineView.rei`, `src/web/app/editors/code/CodeViewable.re`: Separate each side’s choices and mark the actual tiles of the differing types.
- `src/web/app/inspector/TypeComparisonView.re`, `src/web/app/inspector/TypeComparisonView.rei`, `test/Test_OutlineDifference.re`, `test/haz3ltest.re`: Show expected and actual together and check the rendered tokens, location and shared count.
- `src/web/www/style/cursor-inspector.css`, `src/web/www/style/projectors/proj-probe.css`: Style the panel, comparison columns, focus rings and member headings.

### Handoff

- `outbox/3/title.txt`, `outbox/3/description.md`, `outbox/3/faults.md`, `outbox/3/tour.md`: Give the mismatch example, its property and the limit on displaying shared types.
