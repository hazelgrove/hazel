# Moving a JavaScript livelit into Hazel

Use the [Tree slide](../src/web/www/tree.hz) as a worked example.
[Open it in local Scratch](http://127.0.0.1:8920/?sample=tree&name=Tree&scene=tree)
with the [preview server](part9b.md#switching-experiments) running.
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

The JavaScript examples illustrate patterns from [early Part 9-B](https://github.com/hazelgrove/hazel/tree/33e5f954f6910befaed48981ac1d6885ecd75472/src/web/three)
and the [later animation](https://github.com/hazelgrove/hazel/blob/ce32b5a4e7/src/web/three/diagram.mjs)
and [SVG](https://github.com/hazelgrove/hazel/blob/dd0097e90a/src/web/three/diagram.mjs) adapters. Some are shortened to show one decision.
The Hazel excerpts below follow the [current Tree slide](../src/web/www/tree.hz).
Search for the named function in Scratch to see its surrounding types and
tests. The `Keys` example above stands alone.

| If you find this in JavaScript | Look for this decision | Hazel example |
| --- | --- | --- |
| `querySelectorAll`, `dataset` | Which object is next? | [Navigation](#navigation) |
| `Map.get`, `??` | What happens when an item appears or disappears? | [Animation](#animation) |
| `createElementNS`, `setAttribute` | Who chooses the shapes, styles and click targets? | [SVG drawings](#svg-drawings) |
| A mutable flag in key handlers | How do two arrows form one step? | [Arrow chords](#arrow-chords) |
| A loop calling a compiled function | What work should happen next? | [Build continuations](#build-continuations) |
| `Float32Array`, `Uint32Array` | Which fields become buffer columns? | [Typed uploads](#uploading-typed-columns) |
| `requestAnimationFrame` | Which operations belong in one frame? | [Frame order](#frame-order) |
| `addEventListener` | What message should an event send? | [Subscriptions](#subscriptions) |
| `keydown`, `preventDefault` | Which keys activate a diagram item? | [Activation](#activation) |
| `MeshBasicMaterial` | Can a branch hide the cursor? | [Highlights](#highlights) |
| `colors.push` | What color reaches each vertex? | [Shading](#shading) |
| `pointerId`, `Math.hypot` | Is this a click or a drag? | [Gestures](#gestures) |
| `point.project(camera)` | Where is a point on the screen? | [Projection](#projection) |
| `let chord` | Which state should survive a callback? | [Remembering a gesture](#remembering-a-gesture) |
| `camera.fov = …` | Which fields can the slide change? | [Device bindings](#which-operations-can-the-js-monad-run) |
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

### Arrow chords

**Before** — Acting immediately on a vertical key makes the order of
presses matter. Pressing ↑ first already moves the cursor to the middle.

```js
if (key === "ArrowUp") move(up, leftHeld ? first : rightHeld ? last : middle);
```

**After** — `Keys.press` holds a lone vertical press until release.
The second key can turn that press into a single diagonal step. The
`moved` field prevents a second move on release. A repeating vertical
arrow can move again. `Interaction.arrow` keeps the chord in a local slot.

```hazel
let held = Keys.press(chord = Keys.clear, key = "ArrowDown", released = false, repeated = false, modified = false) in
test held.side == Neither end;
let diagonal = Keys.press(chord = held.chord, key = "ArrowRight", released = false, repeated = false, modified = false) in
test diagonal.side == Downward && diagonal.bias == Rightmost end;
test Keys.press(chord = diagonal.chord, key = "ArrowDown", released = true, repeated = false, modified = false).side == Neither end;
```

Try changing the second key to `ArrowLeft` and the expected bias to
`Leftmost`. Then reverse the two presses, including which key you release.
The same direction and bias should reach `Network.jump`. A modifier
leaves the key available to the editor. Moving focus out of the panel
clears the stored chord.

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

### Interrupting a zoom

**Before** — A browser closure remembers the last frame and passes it
back when another click arrives.

```js
const sample = ask("Animate", {number:String, elapsed:now-start, timeline:scene.timeline});
latest = sample.enter;
```

**After** — `Sketch.animate` takes the browser timestamp and saves the
poses in a typed slot. On the next click, `Sketch.align` indexes those
poses and the incoming icons by ID. The new motion starts at the visible
positions, even halfway through a zoom. A frame may advance at most
half a transition, so a busy browser still shows an intermediate pose.
The JIT supplies the existing `js_string` builtin for SVG coordinates. A
plain timestamp and motion preference now suffice for each frame.

```hazel
let animate = fun clock : Clock ->
  bind(read(()), fun current ->
    # A slow layout can occupy an entire transition. Give the next frame
      a visible intermediate pose, even on a busy machine. #
    let delta = case current.previous
      | [] => 0.
      | last :: _ => float_max(0., float_min(Animation.duration_ms /. 2., clock.now -. last))
    end in
    let elapsed = if clock.reduced then Animation.duration_ms else current.elapsed +. delta in
    let sample = Animation.frame(elapsed = elapsed,
      timeline = current.timeline, number = js_string) in
    bind(save(tree = current.tree, latest = sample.enter, timeline = current.timeline,
      marks = current.marks, retiring = if sample.again then current.retiring else [],
      previous = [clock.now], elapsed = elapsed), fun _ ->
      bind(paint(current)(sample), fun _ ->
        let more = if sample.again then Interaction.request_frame(()) else pure(()) in
        bind(more, fun _ -> pure(sample)))))
```

`Animation.frame` samples each child and both ends of its wire at the
same instant. One batch updates the whole diagram. A shared child can
still need a departing wire when its previous parent disappears.

### Updating an SVG frame

**Before** — Every frame, the renderer decides how to resize a glyph.

```js
item.g.setAttribute("transform", `translate(${pose.x},${pose.y}) scale(${pose.size/item.size})`);
```

**After** — `Animation.updates` uses the original mark radius as its unit.
A move interrupted halfway through a zoom still has that same reference
size. The slide formats the curve once for the visible wire and its
wider hit target. The browser applies attributes to existing elements.

```hazel
if item.symbol then
  let move : Svg.Update = (id = item.handles.icon,
    value = [Svg.attr(number)(Place(x = pose.x, y = pose.y, scale = pose.size /. item.radius)),
      Svg.attr(number)(Fade(pose.opacity))]) in
  move :: changes
else changes;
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

**After** — `Svg.connector` keeps both paths in a labeled tuple.
`Svg.names(g.id)(false)` supplies the animation keys for the two paths.
`Pick(e.target)` names the branch a click selects. Both halves of a
branch can move independently and still select the same branch.

```hazel
type Connector = (stroke = Element, hit = Element);
type Edge = (target = String, color = String, hit_width = Int);
let connector = fun e : Edge ->
  ((stroke = shape(Path, [Fill("none"), Stroke(e.color)]),
    hit = shape(Path, [Fill("none"), Stroke("transparent"), StrokeWidth(float_of_int(e.hit_width)),
      Pick(e.target), ValueTag(e.target)])) : Connector)
```

Try increasing `hit_width` in `Network.viewport`. The target gets easier
to click while the visible path stays thin. To change how text or shapes
are layered, edit `Svg.button` or the list of marks in `Symbols.style`.
The browser translates a fixed vocabulary of tags and attributes into
DOM calls. `Svg.mark` converts `Words` into `Text` nodes. Only inert SVG is accepted.

### Subscriptions

**Before** — The adapter chooses both the browser event and the message.

```js
listen(svg, {click:"Click", keydown:"KeyDown", pointerover:"PointerOver", pointerleave:"PointerLeave"});
```

**After** — `Interaction` pairs each event name with a typed action.
A listener can navigate in the diagram or track a pointer on the canvas.

```hazel
type Route = + Navigate(Trigger) + Gesture(Phase) + Isolate + FullScreen;
let on = fun (name : String, action : Route) -> (OnSurface(name, action) : Attr);
let panel : [Attr] = [SurfaceScope(true),
  on("window-keydown", Navigate(PressKey)), on("window-keyup", Navigate(ReleaseKey)),
  on("window-blur", Navigate(WindowBlur)), on("focusout", Navigate(PanelExit))];
```

```hazel
let diagram : [Attr] = [on("click", Navigate(Click)), on("keydown", Navigate(KeyDown)),
  on("pointerover", Navigate(PointerOver)), on("pointerleave", Navigate(PointerLeave))];
```

Try removing the `pointerover` listener from `Interaction.diagram`.
The diagram stops previewing a path. Click selection and 3D hover
still work. `SurfaceScope(true)` associates the listener with one mounted
surface. `OnSurface` delivers a typed action and a snapshot of the event.
Only the current handler can use the temporary `Event` capability to
move focus, stop propagation or prevent the default behavior.
`Interaction.handle` chooses an action when an event arrives.

### Activation

**Before** — The SVG listener checks the key and calls the action directly.

```js
if (e.key === "Enter" || e.key === " ") activate(e);
```

**After** — `Interaction.navigate` decides which event to consume. The
`Interaction.handle` function translates the resulting `Dispatch` into
operations on the current `Event` handle. Focus a
symbol and try Space, then ArrowUp. Space selects the focused symbol.
The arrow moves to a neighbor.

```hazel
type Dispatch = (cancel = Bool, immediate = Bool, focus = Bool);
let pass : Dispatch = (cancel = false, immediate = false, focus = false);
```

```hazel
| ReleaseKey => key(true)
| Click => activate(())
| KeyDown => if Pointer.activates(e.key) then activate(()) else pure(pass)
| PointerOver => if e.device == "touch" then pure(pass) else run(preview(e.id))
| PointerLeave => run(clear_preview(()))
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
else if released then answer(Free, a.target, Preserve) else answer(previous, "", Preserve)
```

Let the browser measure the viewport. `Pointer.aim` uses the contact
and dimensions to compute normalized device coordinates. `ThreeRay.re`
intersects the mesh and supplies the ray result to the gesture callback. `Interaction.canvas` maps a press to `Gesture(Press)`. `Pointer.update`
requires one ray before arming a press. On release the saved target
still wins if the orbit has moved the tree.

```hazel
type Session = + Free + Armed((contact = Contact, target = String));
```

### Projection

**Before** — A JavaScript callback projects a point from the renderer's graph.

```js
const {x,y,z} = point.clone().project(camera);
```

**After** — The browser supplies the camera matrix once per ray. In
`Pointer.project`, dividing by `w` gives perspective. Flipping the y axis
makes the top of the canvas zero. Points behind the eye receive a depth
outside the visible range.

```hazel
let project = fun ray : Ray -> fun p : Point ->
  let m = ray.matrix in
  let component = fun r : Row -> r.x *. p.x +. r.y *. p.y +. r.z *. p.z +. r.w in
  let w = component(m.w) in
  if w <=. 0. then ((pixel = ray.cursor, clip_z = 2.) : Projection) else
  let x = (1. +. component(m.x) /. w) *. ray.width /. 2. in
  let y = (1. -. component(m.y) /. w) *. ray.height /. 2. in
  ((pixel = (x = x, y = y), clip_z = component(m.z) /. w) : Projection);
```

A branch hit needs at most two endpoint projections. Only a miss calls
`indexValues` to look for nearby nodes. See [the picking walkthrough](#follow-a-pick-from-the-canvas-to-the-slide).

### Frame order

**Before** — The frame callback knows when to resize the canvas and
which pointer to sample.

```js
if (tick.resize) renderer.setSize(clock.width, clock.height, false);
controls.update(tick.seconds);
if (tick.pointer) ask("Sample", targetAt(tick.pointer.h));
renderer.render(scene, camera);
```

**After** — `Viewer.frame` decides which operations the tick needs.
`Viewer.present` sequences the effects. Sampling after advancing the
camera keeps the hover target under the pointer as the tree turns.

```hazel
let present = fun t : Tick ->
  bind(host("Viewport"), fun screen ->
    let resize = if t.resize then call(screen, "fit", ()) else pure(()) in
    let sample = case t.pointer
      | [] => pure(())
      | contact :: _ => call(screen, "sample", (contact.pointer, contact.x, contact.y))
    end in
    sequence([resize, call(screen, "advance", t.seconds), sample, call(screen, "render", ())]));
```

`HazelFrames.re` coalesces redraws for one visible viewport. Both panels
share a clock. The slide requests another frame while the camera is
orbiting or a diagram transition is still moving. A paused tree still
responds to dragging. No animation tick needs to edit the slide.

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
When only RPM changes, `spin` sets two fields on the orbit controls.
The camera, selection and geometry stay mounted. An unchanged home pose or orbit speed
contributes `pure(())`, so the same bind chain works for every update.

```hazel
let home = case old | [] => false | last :: _ => last.home != m.home end in
let speed = changed(fun last -> last.rpm != m.rpm) in
let reset_view = if home then reset else pure(()) in
let orbit = if speed then spin(enabled = m.rpm > 0, speed = m.rpm) else pure(()) in
```

`bind` gives `spin` a handle to this viewer’s controls. Each `set`
describes one write. `sequence` runs the two writes in order.

```hazel
let spin = fun speed : Orbit -> bind(controls, fun orbit -> sequence([
  set(field(orbit, "autoRotate"), speed.enabled),
  set(field(orbit, "autoRotateSpeed"), float_of_int(speed.speed))
]));
```

### Geometry

**Before** — `plant.mjs` writes six indices for each pair of triangles.

```js
const a = first + i, b = first + (i + 1) % width;
indices.push(a - width, b - width, b, a - width, b, a);
```

**After** — `Triangles.band` records the owner and absolute indices of
each triangle. Bark wraps the last column back to the first. A blade
leaves both outside edges open. The host checks that every index falls
inside this piece's range before uploading.

```hazel
let pair : Int -> [Face] = fun i ->
  if i >= columns then [] else
  let left = b.offset + i in
  let right = b.offset + int_mod(i + 1, b.width) in
  (owner = b.owner, a = left, b = right, c_index = right + b.width)
    :: (owner = b.owner, a = left, b = right + b.width, c_index = left + b.width) :: pair(i + 1)
in pair(0);
```

Try the `Triangles.attach` test below the module. The leaf keeps its own
zero-based mesh for highlighting. Attaching it to the shared body shifts
only the face indices and assigns the picking ID.

### Build continuations

**Before** — A browser loop knows how to advance the generator and when
to assemble a scene. Every new stopping rule needs a change to the loop.

```js
while (work) {
  const {next} = ask("Tessellate", work);
  work = next?.h;
}
ask("Appearance");
```

**After** — The program declares the work it carries into the next
phase. `Build` chooses the display settings and starts the first stroke.
`Tessellate` chooses what comes next. Follow these cases in
`Graphics.respond`.

```hazel
| Build(before) => bind(Geometry.start(()), fun scene ->
  let d = scene.display in
  let camera : Viewer.CameraChange = (before = before, after = scene.camera) in
  bind(host("Display"), fun display ->
    bind(call(display, "configure", (d.alpha, d.antialias, d.density)), fun _ ->
      reply(Continue(Tessellate(work = scene.work, camera = camera))))))
| Tessellate(job) => bind(Geometry.advance(job.work), fun mesh -> case mesh.next
  | [] => reply(Continue(Appearance(job.camera)))
  | [work] => reply(Continue(Tessellate(work = work, camera = job.camera)))
  | _ => bind(host("Graphics"), fun h ->
    bind(call(h, "check", false), fun _ -> reply(Done)))
end)
| Appearance(camera) => bind(Viewer.configure(Lighting.studio), fun _ ->
  reply(Continue(Camera(camera))))
| Camera(change) => bind(Viewer.camera(change), fun _ -> reply(Loaded([change.after])))
```

`Geometry.advance` supplies zero or one remaining work item. Zero means
the tree is complete. A longer list violates this generator’s contract.
`Appearance` creates the scene and `Camera` applies a changed home pose.
The driver retains the returned configuration for the next live edit.

Use `bind` for operations in one callback. Use `Continue` for a new
phase with its own transaction. Pass plain values across that boundary
and acquire any required handles again. A failing phase rolls back its
own staged changes. Earlier phases have already committed. For this
reason, assemble the new geometry in its own upload and show the scene
only when it is complete.

The host grants a bounded number of follow-ups for each starting event.
The JIT runs them iteratively under per-phase and total time limits. A
continuation does not yield to the browser. Reserve long chains for work
like initial geometry generation. A control change should touch only
the affected layers.

Test a cold start as well as a warm click. In Firefox under load, a
single short stroke could hit the wall clock limit early in a build.
Log the starting event, phase number and time since the previous phase.
That separates one slow stroke from exhaustion of the whole build budget.
A retry is safe only before publication and only if every tentative write
can be undone. The Three driver opts in for `Build`, `Sync` and `Tick`.
When a tick stalls in `Paint`, retrying that phase leaves the committed
camera movement alone. Input events get no retry. The JIT can retry a
small timed-out phase once, at most three times across the chain,
within the original chain deadline. A fuel failure or a failure delivering
effects propagates immediately.

Check grants in the compiled browser app. In js_of_ocaml,
`Js.Unsafe.inject(true)` passes the number `1`, which fails a strict
JavaScript boolean check. Use `Js.Unsafe.inject(Js._true)` for a
JavaScript flag. A test with a hand-written JS device can miss this.

If the same phase times out twice, split its work. Tree lays out the
visible nodes, then `Network.decorate` converts 32 symbols per phase.
It reacquires the graph lookup each time and carries plain data between
phases. The diagram appears only after the final batch, with the original
paint order intact.

### Uploading typed columns

**Before** the adapter unpacked a record per vertex into mutable arrays.

```js
positions.push(vertex.x, vertex.y, vertex.z);
colors.push(vertex.red, vertex.green, vertex.blue);
```

**After** Hazel declares the field order and appends a part at a time.
A single triangle index must belong to the part being uploaded. Try
swapping the red and blue field names to see where color channels enter
the buffer.

```hazel
let layout : Layout = (positions = (x = "x", y = "y", z = "z"),
  colors = (red = "red", green = "green", blue = "blue"),
  indices = (first = "a", second = "b", third = "c_index"), targets = "owner");
```

`Geometry.upload` sends the layout together with the records whose
labels it names. Positions and colors each have three components.
The `targets` column identifies the owner of each triangle.

```hazel
let upload = fun draws : [SurfaceMesh] ->
  bind(host("Upload"), fun sink ->
    let send : [SurfaceMesh] -> JS(()) = fun xs -> case xs
      | [] => pure(())
      | part :: rest => bind(call(sink, "append", (layout, part.vertices, part.faces)), fun _ -> send(rest))
    end in send(draws));
```

`append` extends the current upload. `Three.body` calls `finish` once and receives
an opaque handle to the columns. A small, independent highlight uses
`pack` for a single batch. The runtime checks sizes, numeric bounds and
index ranges before committing. A failed append leaves prior parts intact.

For the ground ring, `Three.path` uses the same layout with a device
that reads only positions. The constructor receives a column handle and
the number of components per point.

```hazel
let path = fun geometry : Handle ->
  bind(host("Outline"), fun sink ->
    bind(call(sink, "pack", (Geometry.layout, Tree.boundary(0))), fun columns : Handle ->
      bind(get(field(columns, "positions")), fun values ->
        bind(host("Three.PathAttribute"), fun ctor ->
          bind(construct(ctor, (values, 3)), fun data : Handle ->
            call(geometry, "setAttribute", ("position", data)))))));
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
    ((x = point.x, y = point.y, z = point.z, red = tint.red *. shade, green = tint.green *. shade,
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
Each layer gets a material when the scene is configured. Repainting a
layer replaces its geometry and keeps that material.

```hazel
let overlay = fun color : String ->
  ((color = color, depth_test = false, depth_write = false) : Brush);
```

To choose **what gets painted**, separate the first item of a path from
its ancestors. `Cursor` stays bright blue when **Hide path** hides
`Trail`. `Hover` has a separate purple brush. Change these colors in
`Lighting.studio`. Returning to the base paints an empty trail, clearing
the previous path.

```hazel
let separate = fun path : [Marker] -> case path
  | [] => (cursor = [], trail = [])
  | first :: rest => (cursor = [first], trail = rest)
end;
let name = fun role : HighlightRole -> case role
  | Cursor => "cursor"
  | Trail => "trail"
  | Hover => "hover"
end;
```

`Three.layer` assigns a name and material to each group. `Highlight.group`
uses the same name to borrow that group during a repaint. It can hide
the whole trail by changing one field.

```hazel
type Material = Obj(());
type Group = (visible = Bool, material = Material);
type Overlay = (renderOrder = Int);
let group = fun role : HighlightRole -> (host("Group." ++ name(role)) : JS(Obj(Group)));
```

```hazel
let visible = fun role : HighlightRole -> fun enabled : Bool ->
  bind(group(role), fun layer -> set(field(layer, "visible"), enabled));
```

To repaint a layer, clear its old geometry, then pack each marker and
add a mesh. `Highlight.place` borrows the group’s material, so each new
mesh uses the original brush. `renderOrder` lets a cursor sit above the
trail even when both point to the same joint.

```hazel
let paint = fun role : HighlightRole -> fun markers : [Marker] ->
  bind(group(role), fun layer ->
    bind(host("Markers"), fun batches ->
      let draw : [Marker] -> JS(()) = fun xs -> case xs
        | [] => pure(())
        | m :: rest =>
          let mesh = m.form.buffer in
          bind(call(batches, "pack", (Geometry.layout, mesh.vertices, mesh.faces)), fun columns : Obj(()) ->
            bind(place(layer)(columns)(m.order), fun _ -> draw(rest)))
      end in bind(call(layer, "clear", ()), fun _ -> draw(markers))));
```

A second choice hides in `new SphereGeometry(...)`. What should the
cursor look like on a leaf? `Highlight.form` uses the original blade
surface and builds tubes along the same points as the bark. Try changing
the first tube radius and watch the selected branch.

```hazel
let form = fun ball : SurfaceMesh -> fun target : Tree.Entry -> fun first : Bool -> case target.geometry
  | LeafMesh(buffer) => (shape = LeafSurface, buffer = buffer)
  | BranchLine =>
    let points = case target.position | Along(ps) => ps | At(_) => [] end in
    (shape = Tube, buffer = tube(points)(if first then 0.066 else 0.038))
  | NodePoint =>
    let center = case target.position | At(p) => p | Along(_) => zero end in
    (shape = Ball, buffer = place_ball(ball)(center, if first then 0.135 else 0.078))
end;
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
  geometry = case cap | leaf :: _ => LeafMesh(leaf) | [] => NodePoint end,
  toward = [s.edge]) in
```

`Geometry.advance` checks the parent link before adding both records.
Read `Network.jump` to see how the order of the links affects navigation.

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
let path = fun r : Route ->
  let climb : [String] -> [Tree.Entry] = fun xs -> case xs
    | [] => []
    | id :: _ =>
      let v = r.lookup(id) in
      v :: climb(v.toward)
  end in Highlight.trace(preview = r.preview, path = climb([r.id]));
```

### Remembering a gesture

**Before** — Event handlers share a mutable variable. Its lifetime depends
on which JavaScript closure holds it.

```js
let chord;
const reset = () => { chord = undefined; };
```

**After** — In `Interaction`, a typed slot names a value that survives
from one callback to the next on a single mounted surface. Reset the chord
when focus leaves. Editing the program installs a new callback with fresh
slots. A failed phase restores its own slot writes.

```hazel
let chord : Slot(Keys.Chord) = (name = "chord", initial = Keys.clear);
```

```hazel
let reset = fun _ : () -> run(write@<Keys.Chord>(chord)(Keys.clear));
```

```hazel
| WindowBlur => reset(())
| PanelExit => if e.inside then pure(pass) else reset(())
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

### Trace one click all the way to the result

**Before** a handler writes a new speed into the model in the editor.
The whole program can then run again, including the scene builder. A
second trap is to update only the speed label. That leaves a reader of
the original model looking at the starting speed forever.

**After** the action updates the state behind the same reference.

```hazel
let update = fun ref : Model -> fun a : Action ->
  foreign_modify(ref, fun m : State -> (step(m, a) : State));
```

The view uses `foreign_get` to draw the label. The program below the
livelit reads the same state through a typed projection.

```hazel
let read : poly a -> poly b -> Projection(a, b) -> b =
  typfun a -> typfun b -> fun q : Projection(a, b) ->
    (foreign_query(q.ref, q.project, q.seconds) : b)
```

```hazel
let current : State = Live.read@<State>@<State>(
  ref = specimen, project = normalize, seconds = 0.) in
current
```

Click **Faster** once from the initial state. The label should say
**3 rpm**, the result should contain `rpm = 3`, and the literal in
`specimen` should still contain `rpm = 2`. Both readers use `normalize`
so an edit to the speed limits affects them consistently. A zero period
requests a fresh result. Rendering that result still takes time. Record
the label and result separately, and check that the same canvas and
camera survive the click.

### Full screen and Escape

**Before** the click handler chose whether to enter or exit. **After**
the slide requests a toggle. The event capability checks which element
actually owns full screen, so using Escape outside the livelit still
leaves the next click working.

```hazel
| FullScreen => effect("toggleFullscreen")
```

The browser still requires a trusted click in this panel. Restoring the
model or editing the slide cannot enter full screen. Keep the stored
selection separate from the visible fallback for the same reason. After
an edit removes a branch, the diagram can show the base while the old
ID is still stored. Clicking the base must commit the new ID.

### Render a keyed SVG frame

**Before** — JavaScript owned a second tree of DOM references and
applied changes to individual nodes.

```js
for (let p = sample.updates; p; p = p.t) apply(nodes.get(p.h.key), p.h.attrs);
```

**After** — Keep the geometry of each mark, then describe its current
transform and opacity in the same HTML vocabulary as the rest of the panel.

```hazel
let draw = fun (m : Svg.Mark, attrs : [Attr], motion : [Attr]) ->
  (Node(m.tag, Data("key", m.id) :: (motion @ attrs), m.children) : HTML) in
```

Keys are stable among siblings. `Sketch.picture` gives departing marks a
separate parent with pointer events disabled. Once the motion ends,
the next frame simply omits that group. The surface lends the slide an
empty SVG viewport. Its `render` method accepts inert SVG and patches
the previous frame using Hazel's virtual DOM. Keep the viewport's
static attributes, such as its view box, on the owning HTML node.

## Keep the host small

### Pass a typed snapshot to a mounted surface

**Before** — To connect a rendered panel to its definition, JavaScript
wrote a ticket into a hidden input and listened for HTML attribute
changes. Even booleans needed a spelling shared by both languages.

```js
field.value = ticket;
field.dispatchEvent(new Event("input", {bubbles:true}));
const {rpm, home, focus, up, down, trace} = element.dataset;
```

**After** — Export the JS monad handler from the livelit module.

```hazel
let surface = Graphics.respond;
```

Build the snapshot in the view. Put a `Surface` attribute on the element
that owns the drawing. Its last argument turns a string from the driver
into an ordinary action.

```hazel
let snapshot : Viewer.Snapshot =
  (rpm = if m.moving then m.rpm else 0, home = m.home, focus = m.focus,
   up = m.up, down = m.down, trace = m.trace) in
```

```hazel
Surface("Three", Tree.protocol, snapshot, fun id : String -> Focus(id)),
```

The `Three` driver uses protocol 1. `ThreeLoader.re` loads the library,
`ThreeSurface.re` manages its resources, and `ThreeBindings.re` grants
specific operations. These modules are shared across programs. The sample
uses the same surface API as other slides and needs no per-demo JavaScript.
The virtual DOM hook replaces the handler on edits, revokes the old
handler and sends the latest snapshot. A speed change reuses the mounted
camera. Only the compiled view can attach a surface. Provide an accessible
fallback for an absent driver or unavailable renderer.

Use named outlets for content owned by the mounted surface. The slide
provides empty header elements and an SVG viewport. `Sketch.captions`
sets only the text of the two labels. `Sketch.paint` submits a frame to
`Outlet.Diagram`. Name an outlet in the view with `Data("outlet", name)`
and acquire it with `host("Outlet." ++ name)`. Names are alphanumeric
and unique within a surface. The slide never receives a DOM node or a selector API.

```hazel
Header([], [Node("b", [Data("outlet", "Heading")], []), Span([Data("outlet", "Caption")], [])]),
Node("svg", [Data("outlet", "Diagram")] @ Interaction.diagram @
  [Create("viewBox", FocusMap.view_box), Create("aria-label", "Tree navigation")], []),
```

Keep browser objects inside the host and raw JavaScript out of Hazel
strings. Use a typed `SurfaceEvent` to describe a request and a
`SurfaceReply` to describe its result.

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

Start at `Interaction.resolve`. For a surface hit, `Pointer.hit` can
choose an endpoint or keep the branch. A miss uses the node index.
`Pointer.nearby` projects the points and `Pointer.snap` rejects points
outside the clipping planes or the pixel tolerance.

```hazel
let resolve = fun ray : Pointer.Ray ->
  if ray.hit != "" then bind(graph(()), fun lookup -> pure(Pointer.hit(lookup)(ray)))
  else bind(host("Graphics"), fun h ->
    bind(call(h, "indexValues", "nodes"), fun nodes : Pointer.Nodes ->
      pure(Pointer.nearby(nodes)(ray))));
```

```hazel
if abs_float(p.clip_z) <=. 1. && p.distance <. cloud.tolerance then Found(p) else Miss
```

`nearer` combines two candidates. Splitting the range in half keeps the
call stack shallow even when the cursor passes over empty space and
thousands of nodes need checking. Try changing the tolerance in
`Lighting.studio`. The test beside `Pointer.snap` checks that a closer
node outside the clip volume loses to a visible node.

Follow the chosen ID into `Viewer.update`. A focus change records the selected ID, paints the selection and produces a new diagram. A speed change runs only
`spin` through the JS monad. The same distinction applies to geometry. Each triangle carries its
owner ID, so changing the draw order preserves picking.

### Which operations can the JS monad run?

Look for assignments and method calls on a browser object. A renderer
can lend the slide a handle to that object for the duration of a callback.
The slide describes its intended fields with `Obj`. The actual permissions
come from the trusted library bindings in `ThreeBindings.re`.

**Before** — A resize handler writes the camera settings and refreshes
the projection.

```js
camera.aspect = view.aspect;
camera.fov = view.degrees;
camera.near = studio.near;
camera.far = studio.far;
camera.updateProjectionMatrix();
```

**After** — In `Viewer`, `host("Camera")` describes how to obtain this
surface's camera. The value of `projection` is a JS computation, so it
can be reused on every resize. Each run obtains a fresh handle.

```hazel
type Projection = (aspect = Float, fov = Float, near = Float, far = Float);
type OrbitSettings = (rotateSpeed = Float, zoomSpeed = Float, panSpeed = Float,
  minDistance = Float, maxDistance = Float, autoRotateSpeed = Float, autoRotate = Bool);
let projection : JS(Obj(Projection)) = host("Camera");
let controls : JS(Obj(OrbitSettings)) = host("Orbit");
```

`field(camera, "fov")` identifies a writable cell. `set` supplies its
value. `call` invokes an allowed method, with `()` for no arguments.
The order matters here. The projection matrix must reflect all four
new values.

```hazel
let resize = fun size : Size ->
  let view = lens(size) in let studio = Lighting.studio in
  bind(projection, fun camera -> sequence([
    set(field(camera, "aspect"), view.aspect),
    set(field(camera, "fov"), view.degrees),
    set(field(camera, "near"), studio.near),
    set(field(camera, "far"), studio.far),
    call(camera, "updateProjectionMatrix", ())
  ]));
```

The viewer exposes four device names.

| Device | What the slide can do |
| --- | --- |
| `Camera` | Set aspect, field of view and clipping planes, then call `updateProjectionMatrix`. |
| `Orbit` | Set rotation, zoom, pan, distance limits and automatic orbit. Call `update`, `saveState` or `reset`. |
| `Eye`, `Target` | Call the vector method `set` with three coordinates. |

For example, moving a vector uses the method named `"set"`, which takes
three coordinates together. This differs from writing an individual
field with the Hazel operation `set`.

```hazel
let move = fun vector : JS(Obj(Point)) -> fun p : Point ->
  bind(vector, fun v -> call(v, "set", (p.x, p.y, p.z)));
```

The [JIT runtime](../src/language/dynamics/HazelJit.re) checks the
receiver, field or method name, argument count and values. It also
checks related settings together, such as `far > near`, before a device
method runs and at the end of the callback. If validation fails, the
browser receives none of the queued effects. Keep the plain values you
need for later frames. Handles and cells expire with the callback.

The separate `Graphics` host handles surface operations. `requestDraw` schedules
a frame and `select` sends the chosen ID to the livelit. An old callback
cannot change the current viewer after a live edit or disconnect. See the
[runtime tests](../src/web/three/graphics.test.mjs) and the stale callback
check in the [browser test](../scripts/tree-smoke.cjs).

The `panels` definition in the livelit view builds the canvas, captions,
section, header, SVG viewport and footer with Hazel HTML constructors.
Keep the SVG viewport empty in this description. The renderer manages
its moving children between view updates.

### Construct only the objects a driver grants

**Before** — The renderer decides which geometry and material represent
the ground ring, then creates the line.

```js
scene.add(new LineLoop(new BufferGeometry().setFromPoints(ring),
  new LineBasicMaterial({color:outline.color, transparent:outline.transparent, opacity:outline.opacity})));
```

**After** — The slide names each constructor. `Three.fresh` uses a type
parameter for the fields the program expects to write. An empty tuple
indicates that this use only needs methods.

```hazel
let fresh : poly a -> String -> JS(Obj(a)) =
    typfun a -> fun kind : String ->
      bind(host(kind), fun ctor -> construct(ctor, ()));
```

```hazel
let boundary = fun scene : Handle -> fun style : Lighting.Outline ->
  bind(fresh@<()>("Three.PathGeometry"), fun geometry ->
    bind(fresh@<LineStyle>("Three.LineBasicMaterial"), fun material ->
      sequence([
        path(geometry),
        tint(field(material, "color"))(style.color),
        set(field(material, "transparent"), style.transparent),
        set(field(material, "opacity"), style.opacity),
        bind(host("Three.LineLoop"), fun ctor ->
          bind(construct(ctor, (geometry, material)), add(scene)))
      ])));
```

The driver grants `Three.PathGeometry` access to `setAttribute` for positions.
It grants the triangle mesh a different set of methods on the same
Three.js class. The bound handle never exposes the class prototype.
`get(field(...))` obtains a named subobject such as the material's
color. Only approved methods on that subobject are available, and
construction waits for the whole command sequence to validate.

### Local state and graph lookup

`readSlot` takes a name and an initial value. `writeSlot` takes that same
name and a replacement. Use `Interaction.Slot(a)` in Hazel so the reader
and writer agree on the type. The underlying store uses string keys.
Use distinct names for independent values.

For many records use `newIndex` and `indexAdd`. Each entry has an `id`
and a `value`. Duplicate IDs abort the action. The lookup returned by
`indexFind` is valid for the current callback only. A hit yields one
value, a miss yields an empty list. `Geometry.advance` uses this
lookup to find a parent, checks the new edge and endpoint, then adds the
two records. If `check` fails, writes and pending effects are abandoned.
Use plain work records to resume the next phase.
`indexValues` returns a count and a function for accessing entries by
position. Keep both kinds of lookup inside the callback. Save plain
records in slots when later frames need them.

The mounted surface owns the Three.js objects, buffers, SVG elements, event
listeners and animation frames. Keep allocation and cleanup together
so a source edit cannot leave old resources attached to a new view.

## Audit the last host code

Look for decisions in the launcher, input handlers, renderer and asset
loader as well as in the main program. For each one, ask what would
change if another slide used the same device. Tree chooses the ID to
select, the shape of a leaf highlight and the next build phase. The
driver grants a ray intersection, a mesh constructor and a bounded
callback. Moving a Tree decision to a native binding would still leave
that decision outside the editor.

Follow two edits across this boundary. Change `leaf_count` from 137 to
138 and check for 828 root tips. Then change the radius of `Symbols.halo`
from 18 to 19 and inspect the selected SVG circle. The first edit
exercises the generator and upload. The second catches stale drawing
callbacks even when the counts are right. A screenshot alone misses
both kinds of stale behavior.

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

### Measure the editor as well as the renderer

Use the [Tree benchmark](../scripts/tree-perf.cjs) with Playwright and
a running preview. For example, run the following against a local build.

```sh
node scripts/tree-perf.cjs http://127.0.0.1:8945/part9b.html firefox 3 5
```

Each fresh browser context reports milliseconds from navigation to the
panel, diagram and first RPM result. Check `startup.inView` separately.
It records the time of a successful hit test at the center of **both**
the canvas and the SVG, after the first result, font readiness and two
animation frames. A `null` means one of those centers was unreachable.
The benchmark then scrolls to compare interactions on older builds.
The smoke test fails if either panel needs that help.

The benchmark pauses the orbit and alternates Faster and Slower.
Each click reports elapsed milliseconds
until the handler returns, the control label changes, the result changes
and a frame after the label update. The last measurement bounds a paint
opportunity. It cannot tell when pixels reached the screen. The benchmark
fails on surface errors or a replaced canvas. Both modes wait for each
previous move to finish before navigating.
Append `--wide` to raise both extents to four before timing clicks and
navigation. This also checks that each resize animation finishes.
Use `tree-smoke.cjs` for visible geometry, picking and live edits.

For each action, `send` measures time to the first evaluator request.
`lastMessage` measures time from the same click or key to the last worker
message observed before the result changes. Check `requests` and
`messages` first. One request can yield several progress updates.
`replyBytes` lists marshaled payload sizes in arrival order, excluding
the envelope. An unrecognized format gives `null` for that message. The
interval from `send` to `lastMessage` includes queueing, transfer and
main-thread delays. It does not measure evaluator CPU time.

When a move stalls, compare the time before `send` with the rest of
that move. In a 130-move Firefox trace on Linux, the slowest move took
1,299 ms, including 338 ms before the first request. Sampling the change
in the CPU pressure counter (`some total` in `/proc/pressure/cpu`) over
each move showed that slower moves tended to coincide with more tasks
waiting for CPU time. This counter covers the whole machine. Repeat under
lighter load before attributing the delay to a particular function.

Separate parsing from startup by measuring the same source in both
parsers, checking that both accept it on the fast path. Compare the
first parse separately from repeated parses in a warm browser. Preserve
the editor's contract when combining passes. For example, the lexer can
record the gaps between tokens as the parser requests them. Check that
comments after the final token and spellings like `400.000` survive.
Compare the editor's tile shapes and molds too. Two programs can print
identically and behave differently when edited.

For startup, time fresh contexts on alternating builds after compilation
finishes. Check the work before the panel mounts. On Tree the JIT spent
time checking the same shared type annotations for holes. A successful
check can be reused by immutable object identity after checking every
child. Keep a nested hole as a regression case. The browser profile also
showed exceptions on common paths such as formatting a float without an
exponent. Look for these costs in the editor even when the scene draws
quickly.

Profile a module-heavy slide before flattening it. Tree referenced the
same closed signatures many times during startup. Hazel can resolve
sibling references once per immutable signature when it reads that
signature on its own. Reading it through a module path requires the
path too. Test the same signature on its own, through `M.T` and `N.T`,
then on its own again.

A type path such as `M.T` can name an ordinary record. Hazel expands
the name to check whether a module value crosses a type hole. Reuse
the expansion that elaboration already computed for the same type
object in the same type scope. A cache keyed by the text `M.T` could
silently change the cast when another module shadows `M`. A useful
test gives the same name to a function taking a module in one scope
and a function returning a module in another. Only the second result
needs the module cast. Keep the module boundaries in the slide.

Check the landing position before clicking anything. Playwright can
scroll a button into view and hide a broken link. In Tree, replacing a
provisional ten-pixel row height after centering moved the panel over
30,000 pixels. Measure a code specimen before laying out the editor
and keep observing it for later font changes. Even with stable metrics,
initial evaluation could bring the caret back into view, and Firefox
could follow a different row as the result appeared. Record the panel
rectangle and the editor scroll position together to tell these apart.

Preload the code font separately from mounting the specimen. In Firefox,
using the font too early can delay the document event that Bonsai awaits.
The [delayed font test](part9b.md#switching-experiments) holds the
download until the first result appears, then checks the landing position.

Check which editor redraws actually change the picture. In Firefox,
two measurements before fonts settled gave the same row height and
column width in different records. Comparing those dimensions by value
lets the editor reuse the text until the font metrics really change.

A livelit near the end of a slide can make the editor measure thousands
of lines twice. Tree changes size when type information arrives. For
the same source segment, the editor now keeps the measurements up to
the first top-level piece containing a projector or splice. It keeps
the unfinished row too. Measure the rest again, since a tab can add
lines at the next line break. If a drawer reserves rows, measure from
the start. Compare the positions with a fresh layout after resizing
a nested projector and opening a drawer above it.

When the handler is fast but the next frame is late, profile the main
thread between those events. For Tree, even clearing a nonexistent
completion could invalidate syntax. Matching probe selectors against the
whole editor also cost time on frames without probes. Reuse a layout only
while source identities, whitespace, measured shapes and probe rows agree.
A changed binding must still invalidate the closed term used by the JIT.

For long slides, inspect the ranges highlighted during evaluation.
A declaration like `type Point = ... in body` spans its entire body.
In Tree, ten such ranges ended on the final line. Each progress update
redrew thousands of overlapping rows before the browser could show the
tree. Follow the declaration to the executable expressions in its body
when choosing what to highlight. Keep the named types in the lesson.

A pending expression can survive several progress updates. In a Firefox
trace the same 122 terms appeared in three consecutive frames. Their row
positions stayed fixed even as font metrics changed. Keep the rows only
while the segment, measurements, shapes and term mapping are unchanged.
Draw with current font metrics and active status on every update. Test
this by opening a drawer above a pending term, resizing the text and
letting the term become active.

A module name in a type does not guarantee a module value at runtime.
For example, `M.Point` may expand to an ordinary tuple. When profiling
casts through `?`, count how often normalization leaves a module in
the source type before paying to normalize the expected type too.

Measure worker traffic in both directions. A small `foreign_query` result
can ride alongside megabytes of incremental evaluation state. A store
write invalidates the previous query answer. For a cheap store refresh,
omitting its new replay cache saves transfer time at the cost of starting
the next source edit cold. Preserve observations and test that edit too.

Inspect the test reports too. In Tree, 56 unchanged tests accounted for
98,773 bytes of a 99,511-byte RPM reply. Reusing the last full set of
reports brought that reply down to 773 bytes. Compare the recorded
instances in order. Matching IDs and statuses alone can hide a new hint
or expression. Decode each reply before filtering superseded results so
the next update can use its reports. Start fresh when the worker restarts.

Run the same experiment on keyboard navigation. The benchmark alternates
ArrowUp and ArrowDown between the trunk base and B1, letting each movement
settle. For these rows, `label` means the new object has become selected in
the diagram. Compare that with `result`, when the new focus ID appears in
the live query. A different selection changes many SVG elements even if
the editor text and the WebGL canvas stay the same.

During a cursor animation, keep each symbol’s static SVG children in
one immutable list. The renderer can then reuse the converted children
while changing the group’s transform. Charge reused children against
the frame limit on every use, even if they are only converted once.

Keep instrumentation cheap by default. On a large closed definition,
walking every syntax node just to report the size can cost more than
writing the generated JavaScript. Set `globalThis.hazelJitMeasureNodes = true`
before recompiling to inspect node counts in `hazelJit.compiles`. Otherwise
`nodes` is null and the timing and character counts are still available.

A decoded program cache still lets a full program cross the worker boundary
on every click. Inspect the requests after the first one. For an unchanged
single cell, the client and worker can agree on the previous request ID and
send only the new store and request metadata. Require identical elaboration
and probe information. Send a full request after an edit, a new worker,
or a change of batch. Test all of these with a query whose answer changes
on every write.

A store refresh can reuse pure work in the worker. Keep the last completed
cache for one cell that queried the store. A read marks the enclosing
computations as dependent even through a function call or when the key
is missing and the reference supplies its initial value. Rerun those
computations and their dependent bindings. A useful regression test starts
with a missing key, writes two different values, then removes the key.
Check the live result and a test whose pass status depends on the value.

Measure the cost of reuse too. On Tree, copying every nested cache entry
walked the bodies of large functions on each click. For cheap store
refreshes the worker keeps the reused roots and skips that walk. An edit
still takes the normal source path. Keep tests and probes in the stream
even for expressions that cannot be reused.
