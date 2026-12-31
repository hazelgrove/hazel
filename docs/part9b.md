# Part 9-B · 2D/3D livelits

See [Moving a JavaScript livelit into Hazel](js-to-hazel.md) for the porting guide.

Open [the conversion branch locally](http://127.0.0.1:8920/part9b.html)
in a WebGL 2 browser. Click **FS** to enter or exit full screen. Escape also exits. Drag to orbit, right-drag to pan and scroll to zoom.
The 3D backdrop, diagram and controls follow the dark mode and high contrast
settings on Hazel’s Colors slide. The two settings can be used together.
Pause orbit keeps manual controls active. Slower and Faster select 1–8 rpm,
including while paused. Reset camera restores the starting view.

Bookmark the launcher above. Reloading a Scratch tab reuses the Hazel
source embedded in its URL. After a renderer update an older slide may
show **Incompatible Tree slide**. Use the link in the panel to load the
current source in a new tab and keep the previous tab for your edits.

## Navigating the tree

Click a leaf, branch, joint or root tip in 3D to jump straight to it in
the diagram. A drag moves the camera and keeps the selection. A click on
empty space keeps the cursor where it is. The picker uses the nearest
surface and a small tolerance around thin tips.

The right panel is a local diagram. Click a circle (node), diamond or line
(branch) to center it and highlight the same object in bright blue in 3D.
Hover over either view to preview the route in purple in 3D. Move away
to clear the preview. The muted teal trace follows the path back to the trunk base. Use
**Hide path** or **Show path** to toggle it independently. Each node
shows its ID and distance in branches from the base. Signs indicate
the crown (+) and roots (−), with 0 at the base.
Green ovals are leaves, solid brown dots are root tips. The dashed line
marks ground level at the trunk base. Click **Trunk base** to return.
The diagram animates position and scale as the cursor moves. It respects
the reduced motion preference. Navigation leaves the structure unchanged.

The result below the slide reads the current state with `foreign_query`.
The record inside the source `ForeignRef` supplies only the initial values.
Changing RPM, cursor or path visibility updates the result without editing that record.

Click in the tree panel to use the arrow keys. Up and Down each move
one step, alternating nodes and branches. Add Left or Right to take
the outermost neighbor on that side. Either key can go down first.
Use the mouse to choose any intermediate branch in a wide fan.
Click back in the editor to resume normal cursor movement.

The Up and Down controls independently show one to four branch levels, initially two.
With a branch selected, count from its two endpoints. Moving toward the
edge compresses distances and glyph sizes. The layout divides available
width among visible subtrees independently above and below the cursor.

Hazel emits explicit branch and node IDs, such as `B32` and `N32`, with
each tube. Stem joints have keys 1–12. The initial generator uses disjoint
seed ranges and splits each seed into two child seeds. The renderer never
infers identity from the parent, coordinates, or traversal order. Within
a specimen the cursor follows an ID. If a source edit removes that ID the
diagram displays the base. These IDs are local to the generated specimen.

## Switching experiments

Part 9-B and the games are sibling branches based on Part 8
(`cells-and-actions`). Give each its own worktree and port. From a Hazel
checkout with the remote branches fetched, create any missing worktrees:

```sh
git worktree add ../hazel-part9b livelits-part9-b-2d-3d
git worktree add ../hazel-games livelits-mvp-games
git worktree add ../hazel-tree-hazel livelits-part9-b-hazel
```

Run the following in the conversion worktree (`hazel-tree-hazel`).
The original Part 9-B preview uses port 8919.
For games, run the same commands there with a different port and open its
usual entry page. Switch tabs to switch experiments.

```sh
npm ci
dune build src
npx vite --host 127.0.0.1 --port 8920 --strictPort
```

Open http://127.0.0.1:8920/part9b.html. Reload that launcher to pick up
edits to `src/web/www/tree.hz`. Rebuild `dune build src` after changing
the renderer. Run `node --test src/web/three/*.test.mjs` to check geometry and callback installation.

The launcher passes the source to Scratch in the URL fragment so a large slide stays out of the HTTP request. The Hazel
model is a single `ForeignRef`. Its store entry holds the orbit switch,
speed, reset and fullscreen counters, cursor ID, path visibility and two depth limits. A control changes
the entry and returns the same ref. The projector refreshes locally,
leaving the source and its undo history alone. The view emits a `hazel-tree` element.
Only mounting this element imports the bundled Three.js renderer. Camera
position belongs to the mounted view and is local to that browser session.
The dimensions on the outer Div use the same block sizing as the games.

With Playwright and Chromium installed, run `node scripts/tree-smoke.cjs http://127.0.0.1:8920/`
against the local server, or pass a deployed branch URL with a trailing slash.
Append `--recovery` to check the missing-selection and WebGL failure cases.

## Editing the specimen

Scroll up in Scratch. Change `leaf_count` from 137 to 138. The label should
become 138 leaves and 828 root tips. The initial seed, spread, trunk radius
and blade length are also editable. Use positive counts and spread. The
sample targets a few hundred leaves at most. Larger scenes can exceed the
editor's JIT time limit or the renderer's geometry budget.

Try changing the selected branch radius in `Highlight.form` from
`0.066` to `0.09`. Select a branch, then a leaf. The branch gets a thicker
tube. The leaf keeps the exact outline of its blade. For the small round
markers on the joints, edit `Highlight.sphere`. Keep each overlay mesh
within the host limit of 512 vertices.

## Following the code in Scratch

Start at `Graphics.respond`. Its `Build` case runs `Geometry.start`,
which calls `Tree.build` and seeds two indexes with the trunk base.
Follow `whorl` and `fork` to see how the tip budget becomes a list of
strokes. Each stroke names its parent, branch and final node. Only the
first of twelve groups is created at startup. When a group runs out,
`Geometry.advance` builds the next, keeping each callback short.

Each `Tessellate` event asks `Geometry.advance` for one stroke. It
looks up the parent and calls `Geometry.mesh`. `Paths` computes the
centerline, `Bark` sweeps rings along it and `Leaves` builds the blade.
`Pigment.brush` colors each vertex. `Triangles.place` gives each face a
picking ID and a position in the shared buffer. The graph index gains a
branch and a joint. The nodes index gains just the joint. The browser
uploads the mesh to Three.js. A change to the initial pose moves the
camera. Other geometry edits preserve the camera.

To change the control ranges, edit `Limits.rpm` or `Limits.levels`.
The browser reads the values the slide supplies. If an edit narrows a
range, `normalize` brings the stored values into range for display and
for the next action. The final `foreign_query` uses that same projection.
Try changing the upper limit for levels from 4 to 5 and clicking **+**
beside **Up**. More levels increase both the number of visible objects
and the work done per animation frame.

For the diagram, follow `Network.plan`, `FocusMap.layout` and `Symbols.style` to see which
neighbors appear, where they go and how to fit their labels. Try changing
`FocusMap.distance` or the oval dimensions in `Symbols.style`.
The `marks` list gives the painting order. In `Symbols.halo`, change
`radius = 18.` to `radius = 19.` and watch the selected ring grow.
`Svg.button` adds the accessible label. `Svg.connector` pairs a visible
path with a wider transparent path for picking. The transparent circle underneath the symbol makes small targets easier
to click. `Animation.link` supplies the two control points that bend each
connector. `Animation.transition` chooses the arriving and departing
symbols and wires, including moves that interrupt a previous animation.
`Animation.frame` samples them together. Try changing `duration_ms` from
`360.` to `900.` and moving twice in quick succession. `Sketch.animate`
saves each frame's poses. `Sketch.align` uses those positions as the start
of the next move.

To change what each input does, find `Interaction.subscriptions`. Set
`pointerover` in the diagram to `IgnoreEvent` and try hovering in each
panel. Only 3D hover should preview the path. Restore
`Listen(PointerOver)` to bring diagram hover back. `Pointer.listeners`
maps the separate 3D gestures.

Follow a keyboard move from `Interaction.navigate` to `Keys.press` and
`Network.jump`. The first decides when to consume a key. The second
combines arrows into chords. The third chooses the neighboring ID.

For a 3D click, `Pointer.update` distinguishes a click from a drag.
`Interaction.resolve` routes a surface hit to `Pointer.hit`. For a
branch, `Pointer.project` converts its endpoints to pixels so the click
can select a nearby joint. A miss takes the slower path through
`Pointer.nearby`, which searches the nodes index. `Network.path`
traces the selected ID back to the trunk base. `Highlight.trace`
builds the markers. `Highlight.separate` puts the first marker into the
`Cursor` layer and the remainder into `Trail`. The `Hover` layer paints
the preview independently. Try changing the three brushes in
`Lighting.studio`. `Lighting.overlay` controls whether other geometry
can hide a marker. The examples marked `test` exercise these choices in Hazel.

The `Surface` attribute in `^tree.view` connects the named browser driver to
`^tree.surface`, the compiled `Graphics.respond` function. Hazel sends a
`Viewer.Snapshot` directly to the driver. A pick returns a string through
the attribute's `Focus` handler. An edit replaces the compiled function.
A speed
change updates the existing element without regenerating the tree.
Temporary state such as a held arrow, pointer contact or active zoom
lives in a typed slot on that surface. `Viewer.update` compares control
snapshots to decide which layers need work.

### Editing the camera

`Viewer.resize` uses `host("Camera")` to obtain an `Obj(Projection)`
handle. It writes the aspect ratio, field of view and clipping planes
with `set(field(...), ...)`, then calls `updateProjectionMatrix`.
`Viewer.camera` moves the `Eye` and `Target` vectors and saves the
home pose. `Viewer.spin` sets the automatic orbit speed. Try changing
`rotate = 1.` in `Pointer.controls` to `0.5` to slow manual dragging
while keeping the same RPM.

## What still lives in JavaScript

The browser supplies the objects behind the
[device bindings](js-to-hazel.md#which-operations-can-the-js-monad-run).
A handle lasts for one callback. The JIT checks each requested write
and method call against the mounted viewer’s permissions. The browser
receives the ordered batch after the callback succeeds.

- `part9b.js` loads the Tree driver on demand. The editor's `HazelSurface`
  hook checks that the requesting element still owns the surface when
  the import completes. The driver requires a trusted click for fullscreen.
- `plant.mjs` validates indexed buffers and uploads them to Three.js.
- `tree.js` owns the renderer, device bindings, materials and shared
  frame loop for both panels.
- `pick.mjs` attaches the listeners requested by Hazel to supported
  targets. It scopes keyboard events to this panel, applies focus and
  cancellation decisions, and supplies ray intersections and the camera matrix.
- `Sketch.picture` constructs an HTML value for each frame. The editor’s
  `HazelSvg` module applies the virtual DOM patch to an empty viewport.
  Only inert SVG tags and attributes are accepted.

New instances allocate with `foreign_new`. The sample explicitly names
its ref `part9b-tree`. Copies using that same ID share the controls in
the same store. `foreign_modify` applies the pure `step` function. The
view binds `foreign_get` before drawing. These are the foreign-data
commands of the livelit API. The installed callback also runs JS monad operations
within the scope of its mounted surface. To check which code compiled, inspect `globalThis.hazelJit` in
the browser console. The smoke test checks both compiled views and updates.

## Refreshing the PR screenshots

With the local preview running, use `node scripts/tree-screenshots.cjs`.
It captures fullscreen at the trunk base and at N32 in dark mode. Inspect
both PNGs in `docs/images/` and commit them alongside visible changes.
The PR embeds the two paths on the Part 9-B branch and links to the demo.
