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

The JavaScript examples come from [early Part 9-B](https://github.com/hazelgrove/hazel/tree/33e5f954f6910befaed48981ac1d6885ecd75472/src/web/three)
and the [later animation](https://github.com/hazelgrove/hazel/blob/ce32b5a4e7/src/web/three/diagram.mjs)
and [SVG](https://github.com/hazelgrove/hazel/blob/dd0097e90a/src/web/three/diagram.mjs) adapters.
The Hazel excerpts below follow the [current Tree slide](../src/web/www/tree.hz).
Search for the named function in Scratch to see its surrounding types and
tests. The `Keys` example above stands alone.

| If you find this in JavaScript | Look for this decision | Hazel example |
| --- | --- | --- |
| `querySelectorAll`, `dataset` | Which object is next? | [Navigation](#navigation) |
| `Map.get`, `??` | What happens when an item appears or disappears? | [Animation](#animation) |
| `createElementNS`, `setAttribute` | Who chooses the shapes, styles and click targets? | [SVG drawings](#svg-drawings) |
| `keydown`, `preventDefault` | Which keys activate a diagram item? | [Activation](#activation) |
| `MeshBasicMaterial` | Can a branch hide the cursor? | [Highlights](#highlights) |
| `colors.push` | What color reaches each vertex? | [Shading](#shading) |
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
let jump = fun s : Step ->
  let motion = Keys.press(s.key) in
  let ids = if motion.side == Neither then [] else neighbors(s.lookup(s.id))(motion.side) in
  let at : Int -> [String] -> String = fun i -> fun xs -> case xs
    | [] => s.id
    | id :: rest => if i == 0 then id else at(i - 1)(rest)
  end in
  let choice = at(Keys.choose(bias = motion.bias, count = size(ids)))(ids) in
  ((handled = motion.handled, chord = motion.chord, choice = choice) : Outcome);
```

### Animation

**Before** — `diagram.mjs` decides whether an item existed in the other
layout while preparing data for the renderer.

```js
const id = item.object.id, previous = other.get(id);
const pin = {id, shared: !!previous, pose: pose(previous ?? item)};
```

**After** — The `align` function in `Animation.transition` turns a `Fan(String)` into a `Fan(Pin)`.
The lookup returns zero or one pose. Only shared pins anchor a transition.
An unshared pin moves from the nearest shared position, or from the center
if no position survives. The browser schedules frames.

```hazel
let pin : Pin = case other.find(f.id)
  | [] => (id = f.id, shared = false, pose = center)
  | p :: _ => (id = f.id, shared = true, pose = p)
end in
Fan(id = pin, edge = f.edge, children = pins(f.children)) :: pins(rest)
```

The browser passes the last visible poses and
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
(id = item.id, pose = pose, symbol = item.symbol, wire = wire,
  updates = updates(item)(pose)(wire)) :: draw(rest)
```

### Updating an SVG frame

**Before** — Every frame, the renderer decides how to resize a glyph.

```js
item.g.setAttribute("transform", `translate(${pose.x},${pose.y}) scale(${pose.size/item.size})`);
```

**After** — `Animation.updates` uses the original mark radius as its unit.
A move interrupted halfway through a zoom still has that same reference
size. The slide emits a list of typed changes per item. The adapter
applies them to existing SVG elements. It formats the curve once for
both the visible wire and the wider hit target.

```hazel
let place : Svg.Update = (target = IconGroup,
  change = Place(x = pose.x, y = pose.y, scale = pose.size /. item.radius)) in
let fade : Svg.Update = (target = IconGroup, change = Fade(pose.opacity)) in
place :: fade :: changes
```

### SVG drawings

**Before** — the browser assembled a visible path and a second, wider
path for selecting the same branch.

```js
const stroke = svg("path", {fill:"none",stroke:color}, canvas);
const hit = svg("path", { fill:"none", stroke:paint(hit_color), "stroke-width":hit_width, cursor:"pointer" }, canvas);
lines.set(child, {stroke,hit});
hit.dataset.pick = target;
```

**After** — `Svg.connector` keeps both paths in a labeled tuple. The
`child` identifies the end of the animated curve. `Pick(e.target)` names
the branch a click selects. Those IDs can differ.

```hazel
let connector = fun e : Edge ->
  ((child = e.child, stroke = shape(Path, [Fill("none"), Stroke(e.color)]),
    hit = shape(Path, [Fill("none"), Stroke("transparent"), StrokeWidth(float_of_int(e.hit_width)),
      Pick(e.target)])) : Connector)
```

Try increasing `hit_width` in `Network.viewport`. The target gets easier
to click while the visible path stays thin. To change how text or shapes
are layered, edit `Svg.button` or the list of marks in `Symbols.style`.
The browser translates a fixed vocabulary of tags and attributes into
DOM calls. It appends `Words` as literal text. This keeps markup, event
handlers and browser objects out of the slide's data.

### Activation

**Before** — The SVG listener checks the key and calls the action directly.

```js
if (e.key === "Enter" || e.key === " ") activate(e);
```

**After** — `Pointer.diagram` classifies the event. Try the two tests just
below the module. Space activates a focused item. ArrowUp stays available
for navigation. The host cancels the browser default and moves focus
only for an activation.

```hazel
type DiagramInput = + Click(String) + KeyDown((id = String, key = String))
  + PointerOver((id = String, touch = Bool)) + PointerLeave;
type DiagramAction = + Activate(String) + Peek(String) + IgnoreDiagram;
let activates = fun key : String -> key == "Enter" || key == " ";
let activate = fun id : String -> if id == "" then IgnoreDiagram else Activate(id);
let diagram = fun event : DiagramInput -> case event
  | Click(id) => activate(id)
  | KeyDown(e) => if activates(e.key) then activate(e.id) else IgnoreDiagram
  | PointerOver(e) => if e.touch then IgnoreDiagram else Peek(e.id)
  | PointerLeave => Peek("")
end
```

### Gestures

**Before** — `pick.mjs` remembers a press in a variable shared by several
event handlers.

```js
const moved = e => !press || e.pointerId !== press.pointerId ||
  Math.hypot(e.clientX - press.clientX, e.clientY - press.clientY) > 4;
```

**After** — `Pointer.update` distinguishes `Free` and `Armed`.
An armed pointer remembers its contact and the ID under it on press.
In the armed case, compare squared distances. Four pixels still count as
a click. Five cancel it.

```hazel
let dx = p.x -. a.contact.x in let dy = p.y -. a.contact.y in
if p.pointer != a.contact.pointer || dx *. dx +. dy *. dy >. drag_threshold *. drag_threshold then clear
else if released then answer(Free, a.target, Preserve) else answer(e.previous, "", Preserve)
```

Collect expensive browser measurements before entering the callback.
Originally the slide asked for a ray with `e.sample(())`. That charged
the Three.js intersection scan to the callback's 50 ms budget. During
concurrent builds a press timed out and the click disappeared. Now
the host sends the ray with `Press`. Only that constructor carries it.

```hazel
type Phase = + Press(Ray) + MovePointer + Release + Cancel + Leave;
```

Hazel still decides which hit counts and whether to accept the press.
Confirming the same target on release matters when the tree turns
beneath a stationary pointer.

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
When only RPM changes, `spin` calls `setOrbit` through the JS monad.
The camera, selection and geometry stay mounted. An unchanged field
contributes `pure(())`, so the same bind chain works for every update.

```hazel
let home = if old.home != m.home then reset else pure(()) in
let speed = if old.rpm != m.rpm then orbit else pure(()) in
bind(home, fun _ -> bind(speed, fun _ -> pure(selection @ path)))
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
  :: (a = left, b = right + b.width, c_index = left + b.width) :: pair(i + 1)
```

### Shading

**Before** — The buffer upload loop also applies lighting to each vertex.

```js
colors.push(color.r*shade, color.g*shade, color.b*shade);
```

**After** — `Pigment.brush` converts the surface color to linear light
once. The returned function colors each vertex as the slide builds the
mesh. Keep values above one so the bright veins of a leaf survive.
The browser checks the channels and copies them to a GPU buffer.

```hazel
let brush = fun paint : Paint ->
  let tint : Linear = linear(paint) in
  fun (point : Point, shade : Float) ->
    ((point = point, red = tint.red *. shade, green = tint.green *. shade,
      blue = tint.blue *. shade) : Vertex)
```

### Highlights

**Before** — Material settings hide a choice about visibility in a constructor.

```js
new MeshBasicMaterial({depthTest:false, depthWrite:false, side:DoubleSide})
```

**After** — `Lighting.overlay` specifies whether other geometry can hide
a marker and whether the marker writes to the depth buffer. Try setting
`depth_test` to `true` and orbiting until a branch crosses the cursor.
The host applies the settings to existing materials and disposes of them
when the viewer closes.

Check editable geometry parameters at the allocation site. A short
Hazel expression can request a sphere with millions of vertices.
Three.js builds it after the callback returns, outside the JIT's budget.
`validMarker` bounds each subdivision count before allocation. The
buffer upload also checks each face index before adding its batch offset.

```hazel
let overlay = fun color : String ->
  ((color = color, depth_test = false, depth_write = false) : Brush);
```

### Graph neighbors

**Before** — The browser fills in a pair of links while uploading geometry.

```js
low.up.push(high);
high.down.push(low);
```

**After** — `Tree.fork` records its children's IDs when it creates the
joint. `Geometry.mesh` uses the sign of the depth to tell which way
the children grow. At a root tip, the parent edge leads upward.

```hazel
let joint : Tree.Entry = (id = s.node.id, kind = s.node.kind, glyph = s.node.glyph,
  depth = s.node.depth, height = bark.last.y, position = Tree.at_point(bark.last),
  up = if below then [s.edge] else s.node.children,
  down = if below then s.node.children else [s.edge],
  geometry = case s.ending | Blade(_) => LeafMesh | Bare => NodePoint end, toward = [s.edge]) in
let tube = Triangles.build(wrap = true, rows = bark.rows) in
```

Read `Network.jump` to see how the order of these lists affects navigation.
The host validates links once and returns the original Hazel record on
each lookup.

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
values. The basic operations are `setCamera(eye, target)` with two labeled
points, `resetCamera()` with no arguments, and `setOrbit(enabled, speed)`
with a Boolean and a finite number.

`Viewer.resize` sends the aspect ratio, field of view and clipping planes
to `setPerspective`. `Viewer.configure` sends three interaction speeds,
the focus policy and the zoom range to `setControls`. To slow rotation
without changing the orbit, halve `rotate` in `Pointer.controls`.

```hazel
let resize = fun size : Size ->
  let view = lens(size) in let studio = Lighting.studio in
  bind(host("Graphics"), fun surface ->
    call(surface, "setPerspective", (view.aspect, view.degrees, studio.near, studio.far)));
let configure = fun studio : Lighting.Studio ->
  let c = Pointer.controls in
  bind(host("Graphics"), fun surface ->
    call(surface, "setControls", (c.rotate, c.zoom, c.pan, c.focus_on_press, studio.closest, studio.farthest)));
```

Each operation returns unit. Only the outer
update can install a callback, and only an installed callback can issue
camera operations.

The runtime checks and copies each argument, then delivers the batch in
order when the callback succeeds. If a later bind fails, the whole batch
is discarded. The browser checks the installation ticket again at delivery.
A callback saved before a live edit or disconnect loses camera access.
See the [runtime tests](../src/web/three/graphics.test.mjs) and the stale
callback check in the [browser test](../scripts/tree-smoke.cjs).

The `panels` definition in the livelit view builds the canvas, captions,
section, header, SVG viewport and footer with Hazel HTML constructors.
Keep the SVG viewport empty in this description. The renderer manages
its moving children between view updates.

The adapter still owns the Three.js objects, buffers, animated SVG elements, event
listeners and animation frames. Moving more orchestration into Hazel will
require similarly scoped operations for allocating and releasing resources
and cancelling subscriptions. Keep fullscreen tied to a trusted click.

## Verify both paths

Run the [browser test](../scripts/tree-smoke.cjs) using the
[preview instructions](part9b.md). Change a control and check that the
result updates without rebuilding geometry. Edit a drawing constant and
check that the same canvas shows the change. Exercise fullscreen and check
the JIT counters for interpreter fallback.

Group related checks in a local `let _ = ( … ) in` block. In Tree, search
for `let example_symbol`. Its fixture is visible only to that group.
Every check still has its own line in the CLI test report. This also
keeps the outer sequence shallow. After adding SVG, the ungrouped
slide exhausted the default Node stack during CLI analysis.

Run `node --test src/web/three/guide.test.mjs` after changing slide functions.
It checks that the Hazel excerpts under “Before and after conversion”
and the host examples still occur in `tree.hz`. Also read the prose
around each updated excerpt. A rename can change what a reader should
search for or try editing.

Time the control label and the final value separately over repeated clicks.
A DOM mutation records when the text changed. The next paint can be later.
Compare the same slide, build, browser, viewport and workload.


## Check what a faster boundary actually buys

A callback count is useful for spotting repeated work. Check visible
motion separately. In the [batched animation change](https://github.com/hazelgrove/hazel/commit/dd0097e90a4bd933be07198b56a28c7963837190),
a four-level view went from 423 callbacks per frame to one. In headless
Chromium the median stayed at four frames per move. Measure the SVG and
editor work too before attributing a delay to compiled Hazel.

For a warm control update, check the JIT counters first. Then time
definition lookup, the compiled call, and the surrounding editor update
separately. A cache hit can still compare a large definition. See the
[Part 6 performance note](https://github.com/hazelgrove/hazel/pull/3444#issuecomment-8261225227)
for the workload and the limits of that comparison.
