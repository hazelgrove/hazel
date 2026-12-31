# Open a name from a function type

```hazel live
type Tree(a) = + Leaf(a) + Node(Tree(a), Tree(a)) in
let left(t : Tree(Int)) : Tree(Int) =
  case t
  | Leaf(n) => Leaf(n)
  | Node(l, r) => l
  end
in left
```

The full outline reads as the printed type. Open Tree to see the definition with Int in place of a. A recursive mention stays a name. When the checker records two different names for the same type, the inspector shows the type and reports both names. The random law checks the printed text through the parser, and separate tests check the one-step boundary with actual bindings and unreadable definitions.

The outline tries the normal printer for one line up to a bounded number of occurrences. A product shared at both children on each level would otherwise print exponentially many entries. A wide signature can put its first few entries on screen before building a row for the rest. Naming is measured separately because it sees the enclosing scope.

## The changed files <!-- changetour:files -->

### Names and printing

- `src/language/builtins/Builtins.re`, `test/Test_ContextInspector.re`: Resolve the recursive names of built-ins at their own declarations and check JSON, ColorValue and Html as displayed.
- `src/language/term/Naming.re`, `src/language/term/Naming.rei`: Recover a recursive alias by its binder and expose a lazy definition at the supplied arguments. Read each visible member with preceding declarations in scope.
- `src/haz3lcore/pretty/TypToSegment.re`, `src/haz3lcore/pretty/TypToSegment.rei`: Print a part already named in its enclosing scope.
- `src/haz3lcore/pretty/ExpToSegment.re`, `src/haz3lcore/pretty/ExpToSegment.rei`: Share the printer’s grouping decisions for arrow operands and tuple entries.
- `src/haz3lcore/pretty/Abbreviate.re`, `src/haz3lcore/pretty/Abbreviate.rei`: Expose the bounded syntax walk for a one-line type.

- `src/haz3lcore/TyDi/ErrorPrint.re`, `src/haz3lcore/TyDi/ErrorPrint.rei`: Choose a definition context for recursive member mismatches so each message can show the body.

### Rows and controls

- `src/haz3lcore/pretty/OutlineType.re`, `src/haz3lcore/pretty/OutlineType.rei`, `test/Test_OutlineType.re`, `test/haz3ltest.re`: Supply the parts of types to the outline and check readback, alias expansion, projector pages, view choices and work per screen.
- `src/haz3lcore/pretty/ValueOutline.re`, `src/haz3lcore/pretty/ValueOutline.rei`, `test/Test_ValueOutline.re`: Give a complete row its original term for drawing and make references open by explicit choice.
- `src/haz3lcore/pretty/ValueOutlineView.re`, `src/haz3lcore/pretty/ValueOutlineView.rei`, `test/Test_ProbeDrawer.re`: Draw the linked term, a definition control or a fold where content is hidden. Exercise the same disclosure in value drawers and type projectors.
- `src/haz3lcore/pretty/OutlineValue.re`, `src/haz3lcore/pretty/OutlineValue.rei`: Label the remaining members of a module in words.
- `src/web/app/editors/code/TypeOutlineView.re`, `src/web/app/editors/code/TypeOutlineView.rei`, `src/web/app/Page.re`: Store choices by displayed type and use, and clear them on changing editor. The projector opens from the same line as the cursor bar.
- `src/web/app/editors/code/Code.re`, `src/web/app/editors/code/Code.rei`: Draw a jump link beside the definition button as a separate accessible control.
- `src/web/app/editors/code/CodeViewable.re`, `src/web/app/editors/code/CodeViewable.rei`: Connect printed names to definitions and retain binding links.
- `src/web/app/common/ProjectorView.re`, `src/web/app/inspector/CursorInspector.re`, `src/web/view/ContextInspector.re`, `src/web/view/ContextInspector.rei`: Use the outline for projector types, the bar and context entries.
- `src/web/www/style/cursor-inspector.css`: Style the name controls and their focus and jump targets.

### Design and handoff

- `outbox/inspectors/page.md`, `outbox/inspectors/light.png`, `outbox/inspectors/dark.png`: Show the agreed controls, counts and comparison.
- `outbox/2/title.txt`, `outbox/2/description.md`, `outbox/2/faults.md`, `outbox/2/tour.md`: Explain the laws, costs and scope.
