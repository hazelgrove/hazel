# Moving a JavaScript livelit into Hazel

Use the [Tree slide](../src/web/www/tree.hz) as a worked example.
Start with a behavior a learner might change, such as which branch an
arrow key selects. Write a Hazel test for it, move the decision, then
delete the JavaScript rule so an edit has only one place to take effect.

## Make the choices visible

Use a sum type for alternatives and a named, labeled tuple for the facts
each alternative needs. A reader can predict what this test does without
knowing which integer used to mean “right”.

```hazel
type Bias = + Leftmost + Middle + Rightmost in
module Keys = {
  type Choice = (bias = Bias, count = Int);
  let choose = fun c : Choice -> case c.bias
    | Leftmost => 0
    | Middle => (c.count - 1) / 2
    | Rightmost => c.count - 1
  end
} in
test Keys.choose(bias = Rightmost, count = 12) == 11 end;
Keys.choose(bias = Middle, count = 12)
```

Keep related types next to their operations. Use a type parameter where
the algorithm works for several payloads, as in `Fan(a)`. Give objects
stable IDs so selection survives a change of parent or drawing order.

## Decide what a click changes

- Use a livelit action and a pure state transition for a control. Keep
  limits in Hazel and apply them consistently to the view and result.
- For transient state, update a stable `ForeignRef` with `foreign_modify`.
  Read it in the view with `foreign_get`. Use `foreign_query` for a live
  result outside the view. The literal inside the ref is its initial value.
- Keep the mounted camera and GPU resources alive across control changes.
  Reinstall the callback when the program changes. Dispose resources and
  listeners when their owner disconnects.

## Keep the host small

In Part 9-B, `Graphics.install` uses the JS monad to register a compiled
callback with a one-use ticket. Pass typed events in and return typed
drawing descriptions. For example, Hazel chooses a leaf surface and the
[renderer](../src/web/three/tree.js) reuses its triangles. Keep browser
objects inside the host. A missing host operation is a boundary to document,
not a reason to embed JavaScript source in a Hazel string.

## Verify both paths

Run the [browser test](../scripts/tree-smoke.cjs) using the
[preview instructions](part9b.md). Change a control and check that the
result updates without rebuilding geometry. Edit a drawing constant and
check that the same canvas shows the change. Exercise fullscreen and check
the JIT counters for interpreter fallback.

Time the control label and the final value separately over repeated clicks.
A DOM mutation records when the text changed. The next paint can be later.
Compare the same slide, build, browser, viewport and workload.
