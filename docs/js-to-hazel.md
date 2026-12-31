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

## Before and after conversion

Look for the decision inside a browser operation. For example, when an
arrow key moves the cursor, the browser knows which key was pressed.
The graph knows which objects are reachable.

These paired excerpts compare the [Part 9-B JavaScript](https://github.com/hazelgrove/hazel/tree/33e5f954f6910befaed48981ac1d6885ecd75472/src/web/three)
with the [experimental Hazel slide](https://github.com/hazelgrove/hazel/blob/45b48202a02b871b6054af0313fcb99dcc472fb4/src/web/www/tree.hz).
They show the relevant expressions inside longer functions. The standalone
`Keys` example above can be pasted directly into Scratch.

| If you find this in JavaScript | Look for this decision | Hazel example |
| --- | --- | --- |
| `querySelectorAll`, `dataset` | Which object is next? | [Navigation](#navigation) |
| `Map.get`, `??` | What happens when an item appears or disappears? | [Animation](#animation) |
| `pointerId`, `Math.hypot` | Is this a click or a drag? | [Gestures](#gestures) |
| `ResizeObserver`, `.fov` | What fits in the viewport? | [Camera](#camera) |
| Repeated property assignments | Which layers actually changed? | [Updates](#updates) |
| `indices.push`, `% width` | Which vertices share a face? | [Geometry](#geometry) |
| A recursive walk through object references | Where does a path end? | [Paths](#paths) |

### Navigation

**Before** — `diagram.mjs` reads the order of rendered elements.

```js
const neighbors = [...area.querySelectorAll("[data-neighbor]")]
  .filter(n => n.dataset.neighbor === motion.side.c);
const i = ask("Navigate", {bias: motion.bias, count: neighbors.length});
if (neighbors[i]) select(neighbors[i].dataset.id);
```

**After** — `Network.jump` uses the graph's ordered IDs. An empty direction
keeps the current ID, even if the DOM still contains fading elements.

```hazel
let ids = neighbors(s.lookup(s.id))(s.motion.side) in
let at : Int -> [String] -> String = fun i -> fun xs -> case xs
  | [] => s.id
  | id :: rest => if i == 0 then id else at(i - 1)(rest)
end in at(Keys.choose(bias = s.motion.bias, count = size(ids)))(ids)
```

### Animation

**Before** — `diagram.mjs` decides whether an item existed in the other
layout while preparing data for the renderer.

```js
const id = item.object.id, previous = other.get(id);
const pin = {id, shared: !!previous, pose: pose(previous ?? item)};
```

**After** — `Animation.align` turns a `Fan(String)` into a `Fan(Pin)`.
The lookup returns zero or one pose. Only shared pins anchor a transition.
An unshared pin moves from the nearest shared position, or from the center
if no position survives. The browser schedules frames.

```hazel
let pin : Pin = case a.lookup(f.id)
  | [] => (id = f.id, shared = false, pose = center)
  | p :: _ => (id = f.id, shared = true, pose = p)
end in
Fan(id = pin, edge = f.edge, children = pins(f.children)) :: pins(rest)
```

In the current slide, follow the nested `align` function inside
`Animation.transition`. The browser passes the last visible poses and
the new layout once. Hazel returns a timeline. Each child owns the wire
to its parent. When the cursor moves, a shared child can still need a
departing wire if its previous parent disappears.

Previously the frame loop crossed the JIT boundary once per wire.

```js
for (const {a,b,stroke,hit} of lines) {
  const p = positions.get(a), q = positions.get(b);
  const {start,first,second,finish,width,opacity} = ask("Connect", {upper:p, lower:q});
  // Paint the path.
}
```

Now `Animation.frame` uses one interpolation function for the symbol
and both endpoints, all at the same time. The browser receives a single
batch of drawings for each frame.

```hazel
let pose = at(item.tween) in
let wire = case item.parent | [] => [] | p :: _ => [link(at(p), pose)] end in
(id = item.id, pose = pose, symbol = item.symbol, wire = wire) :: draw(rest)
```

### Gestures

**Before** — `pick.mjs` remembers a press in a variable shared by several
event handlers.

```js
const moved = e => !press || e.pointerId !== press.pointerId ||
  Math.hypot(e.clientX - press.clientX, e.clientY - press.clientY) > 4;
```

**After** — `Pointer.update` distinguishes `Free` and `Armed(Contact)`.
In the armed case, compare squared distances. Four pixels still count as
a click. Five cancel it.

```hazel
let dx = p.x -. a.x in let dy = p.y -. a.y in
if p.pointer != a.pointer || dx *. dx +. dy *. dy >. 16. then answer(Free, Clear)
else if e.phase == Release then answer(Free, Confirm) else answer(e.previous, Ignore)
```

The host raycasts on press. Confirming that same target on release matters
when the tree turns beneath a stationary pointer.

### Camera

**Before** — `tree.js` mixes viewport measurements with camera settings.

```js
camera.aspect = w / h;
camera.fov = 2 * Math.atan(Math.max(studio.vertical, studio.horizontal / camera.aspect))
  * 180 / Math.PI;
```

**After** — `Viewer.lens` takes a labeled `Size` and returns a `Lens`.
The host measures pixels and applies the result. You can try a tall or
wide viewport by calling the function with different dimensions in Hazel.

```hazel
let aspect = s.width /. s.height in
let half = atan(float_max(studio.vertical, studio.horizontal /. aspect)) in
((aspect = aspect, degrees = 360. *. half /. pi) : Lens)
```

### Updates

**Before** — `tree.js` writes orbit settings on every update.

```js
controls.autoRotate = rpm > 0;
controls.autoRotateSpeed = rpm;
```

**After** — `Viewer.update` compares the previous and current snapshots.
When only RPM changes, the browser receives one `Spin` command. The
camera, selection and geometry stay mounted.

```hazel
let orbit : Command = Spin(enabled = m.rpm > 0, speed = m.rpm) in
let spin = if old.rpm != m.rpm then [orbit] else [] in
selection @ path @ home @ spin
```

### Geometry

**Before** — `plant.mjs` writes six indices for each pair of triangles.

```js
const a = first + i, b = first + (i + 1) % width;
indices.push(a - width, b - width, b, a - width, b, a);
```

**After** — `Triangles.band` names the three corners of each face.
The offset starts at the previous row. Set `wrap` for a bark ring and
leave it off for a leaf. The host validates indices, adds the batch
offset and uploads the buffers.

```hazel
let left = b.offset + i in
let right = b.offset + int_mod(i + 1, b.width) in
(a = left, b = right, c_index = right + b.width)
  :: (a = left, b = right + b.width, c_index = left + b.width)
  :: pair(i + 1)
```

### Paths

**Before** — `tree.js` follows references between renderer objects and
constructs a list in the JIT's internal representation.

```js
const path = item => {
  if (!item) return null;
  const geometry = {c: item.surface ? "LeafMesh" : item.points ? "BranchLine" : "NodePoint"};
  return {h: {id: item.id, geometry}, t: path(item.towardBase)};
};
```

**After** — `Network.path` asks for one record per ID. Each `toward`
list contains the next ID or ends at the base. Test this with a tiny
lookup containing one leaf, one branch and the base. The test needs no
WebGL context.

```hazel
let climb : [String] -> [Highlight.Target] = fun xs -> case xs
  | [] => []
  | id :: _ =>
    let v = r.lookup(id) in
    (id = v.id, geometry = v.geometry) :: climb(v.toward)
end in Highlight.trace(preview = r.preview, path = climb([r.id]))
```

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
objects inside the host. Keep raw JavaScript out of Hazel strings.

### Follow a pick from the canvas to the slide

A ray can hit a surface, hit a branch, or miss both. In the last case,
look for a nearby node. A JavaScript loop used to remember the best hit
as it walked the scene.

```js
if (d < distance) {
  distance = d;
  nearest = node.id;
}
```

In the slide, find `Pointer.Ray`, then `Pointer.snap`. The renderer
provides a read-only function that projects one sample. Hazel converts
the result to CSS pixels and decides whether that sample qualifies.
`Pointer.update` stores the chosen ID with the press coordinates in
`Armed`. Releasing the button after an orbit step selects the original
object. Dragging cancels the pick.

```hazel
if abs_float(p.clip_z) <=. 1. && p.distance <. cloud.tolerance then Found(p) else Miss
```

`nearer` combines two candidates. Splitting the range in half keeps the
call stack shallow even when the cursor passes over empty space and
thousands of nodes need checking. Try changing the tolerance in
`Lighting.studio`. The test beside `Pointer.snap` checks that a closer
node outside the clip volume loses to a visible node.

Follow the chosen ID into `Viewer.update`. A focus change produces a
diagram, a selection ID and a painting. A speed change runs only
`spin` through the JS monad. The same distinction applies to geometry. Each draw carries its
owner ID and layer, so changing the draw order preserves picking.

### Which operations can the JS monad run?

Originally, the [JIT runtime](../src/language/dynamics/HazelJit.re) accepted
only `install`. Its callback could return data, but calling a host operation
failed. Camera changes therefore needed a second command language in the
renderer. Now `Viewer` describes the effect directly.

```hazel
let spin = fun orbit : Orbit -> bind(host("Graphics"), fun surface ->
  call(surface, "setOrbit", (orbit.enabled, orbit.speed)));
```

The current surface supplies the destination. The program supplies only
values. The three operations are `setCamera(eye, target)` with two labeled
points, `resetCamera()` with no arguments, and `setOrbit(enabled, speed)`
with a Boolean and a finite number. Each returns unit. Only the outer
update can install a callback, and only an installed callback can issue
camera operations.

The runtime checks and copies each argument, then delivers the batch in
order when the callback succeeds. If a later bind fails, the whole batch
is discarded. The browser checks the installation ticket again at delivery.
A callback saved before a live edit or disconnect loses camera access.
See the [runtime tests](../src/web/three/graphics.test.mjs) and the stale
callback check in the [browser test](../scripts/tree-smoke.cjs).

The adapter still owns the Three.js objects, buffers, SVG elements, event
listeners and animation frames. Moving more orchestration into Hazel will
require similarly scoped operations for allocating and releasing resources
and cancelling subscriptions. Keep fullscreen tied to a trusted click.

## Verify both paths

Run the [browser test](../scripts/tree-smoke.cjs) using the
[preview instructions](part9b.md). Change a control and check that the
result updates without rebuilding geometry. Edit a drawing constant and
check that the same canvas shows the change. Exercise fullscreen and check
the JIT counters for interpreter fallback.

Time the control label and the final value separately over repeated clicks.
A DOM mutation records when the text changed. The next paint can be later.
Compare the same slide, build, browser, viewport and workload.
