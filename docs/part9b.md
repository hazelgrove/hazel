# Part 9-B · 2D/3D livelits

[Open the current Tree preview](https://build.hazel.org/livelits-part9-b-hazel/part9b.html)
or [open Tree in local Scratch](http://127.0.0.1:8920/?sample=tree&name=Tree&scene=tree)
with the [preview server](#switching-experiments) running in a WebGL 2
browser. The specimen starts with 137 leaves and 822 root tips. The ring
marks the ground plane. Rotate the tree to inspect the roots from below.

Click **FS** to enter or exit full screen. Escape also exits. Drag to orbit,
right-drag to pan and scroll to zoom. **Pause orbit** keeps manual controls
active. **Slower** and **Faster** select 1–8 rpm, including while paused.
**Reset camera** restores the starting view. Try dark mode and high contrast
on Hazel’s Colors slide. Both panels and the controls follow those settings.

Bookmark the sample link to reopen the branch’s current source.
`part9b.html` redirects to the same sample. Keep your edited Scratch tab
open when you load the sample in a new tab.

See [Moving a JavaScript livelit into Hazel](js-to-hazel.md) for the
conversion guide and examples of the same behavior before and after the port.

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

Click inside the tree to give it keyboard focus. A step alternates
between node and branch. Press either key first for a diagonal move.

| Direction | Middle neighbor | Leftmost | Rightmost |
| --- | --- | --- | --- |
| Up | ↑ | ↑ + ← | ↑ + → |
| Down | ↓ | ↓ + ← | ↓ + → |

A single vertical arrow moves on release, giving you time to add the
horizontal arrow. A held vertical key can repeat. A missing neighbor
leaves the cursor in place. Click to choose an intermediate branch in
a wide fan. Space or Enter activates a focused symbol. Click back in
the editor to resume normal cursor movement.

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

[Open the Tree sample](http://127.0.0.1:8920/?sample=tree&name=Tree&scene=tree).
The sample loader fetches [tree.hz](../src/web/www/tree.hz). Reopen the
sample URL after editing that file on disk. For a live experiment, edit
the Hazel text in Scratch. Changes to the compiled editor or its trusted
bindings require another `dune build src`.

The model is a single `ForeignRef`. Its store entry holds the orbit
switch, speed, reset and fullscreen counters, cursor ID, path visibility
and two depth limits. A control changes the entry and returns the same
ref, keeping the source and undo history intact. The live camera belongs
to the mounted view.

With Playwright and Chromium installed, run `node scripts/tree-smoke.cjs http://127.0.0.1:8920/`
against the local server, or pass a deployed branch URL with a trailing slash.
Append `--recovery` to check the missing-selection and WebGL failure cases.
With Playwright Firefox installed, append `--delayed-font` instead to verify
that the editor produces a result while the code font is still downloading
and both panels stay in view when it arrives.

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

Start at the `Build` case in `Graphics.respond`. Follow one branch from
the generator to the screen.

1. `Geometry.start` calls `Tree.build` and seeds two indexes with the
   trunk base. `Tree.whorl` and `Tree.fork` divide a tip budget into
   strokes. Each stroke names its parent, branch and final node.
2. `Build` configures the display through the JS monad and returns
   `Continue(Tessellate(…))`. Each `Tessellate` event asks
   `Geometry.advance` for one stroke. When a group runs out, it grows the
   next of twelve groups. The callback carries the remaining work forward.
3. `Geometry.mesh` draws the stroke. `Paths` computes its centerline,
   `Bark` sweeps rings along it and `Leaves` builds the blade.
   `Pigment.brush` colors each vertex. `Triangles.place` assigns each face
   its picking ID. The graph index gains a branch and a joint. The nodes
   index gains just the joint.
4. `Geometry.layout` names the position, color, triangle index and owner
   fields in buffer order. `Geometry.upload` appends each part. A face
   may refer only to vertices of its own part. The trusted binding checks
   the column types, lengths and indices.
5. The last stroke continues to `Appearance`. Follow `Viewer.configure`
   to `Three.build`. `Three.body` finishes the upload and attaches the
   columns to a buffer geometry. `Three.boundary` adds the ring and
   `Three.light` places the lights. `Camera` compares the new home pose
   with the previous one. Changing that pose moves the camera. Other
   geometry edits preserve the current viewpoint.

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

Try removing the `pointerover` listener in `Interaction.diagram`. Hover
over each panel. The 3D view still previews a path. Restore the listener
to bring diagram hover back. `Interaction.canvas` maps the 3D gestures.

For a keyboard move, follow `Interaction.navigate` through
`Interaction.arrow` to `Network.jump`. It asks `Keys.press` for direction
and bias, then `Keys.choose` for the index among the ordered neighbors.
Try the [arrow exercise](js-to-hazel.md#arrow-chords).

For a 3D click, `Pointer.aim` converts the press to canvas pixels and
normalized device coordinates. The Three.js raycaster finds the surface
under the pointer. `Pointer.update` distinguishes a click from a drag.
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

### Following a live update

The `Surface` attribute in `^tree.view` connects the Three driver
(protocol 1) to `^tree.surface`, the compiled `Graphics.respond` function.
Hazel sends a `Viewer.Snapshot` when controls change. A pick sends an ID
back through `Focus`. Editing the definition installs a fresh callback.

Try **Faster**, then select a different branch. Both changes enter
`Sync`. `Viewer.update` compares the old and new snapshots. A speed
change calls `Viewer.spin` and skips diagram planning. A new selection
updates the highlighted layers and continues to `Align` and `Animate`.
Both panels share one clock. During motion, `Tick` continues to `Paint`
for the diagram. Held arrows, pointer contacts and intermediate poses
stay local to the installed callback.

At the bottom, compare `specimen` and `current`. The example names its
reference `part9b-tree`. Copies with that name share state in the same
store. A newly inserted instance uses `foreign_new`. Its update runs
`step` through `foreign_modify`, the view reads with `foreign_get`, and
`Live.read` uses `foreign_query` to keep the final value current.

### Editing the camera

`Viewer.resize` uses `host("Camera")` to obtain an `Obj(Projection)`
handle. It writes the aspect ratio, field of view and clipping planes
with `set(field(...), ...)`, then calls `updateProjectionMatrix`.
`Viewer.camera` moves the `Eye` and `Target` vectors and saves the
home pose. `Viewer.spin` sets the automatic orbit speed. Try changing
`rotate = 1.` in `Pointer.controls` to `0.5` to slow manual dragging
while keeping the same RPM.

## Where Hazel meets the browser

The editable Tree program lives in [tree.hz](../src/web/www/tree.hz).
It uses the JS monad to request operations on objects supplied by the
mounted surface. The same trusted bindings are available to other Hazel
slides using this driver. There is no separate Tree JavaScript program.

| Module | Responsibility |
| --- | --- |
| `ThreeLoader.re` | Load Three.js for a mounted surface. |
| `ThreeSurface.re` | Own the renderer, camera, orbit controls and scene lifetime. |
| `ThreeBindings.re` | Grant specific constructors, fields and methods and validate their inputs. |
| `ThreeRay.re` | Intersect the scene and supply projection data. |
| `HazelSurface.re`, `HazelFrames.re`, `HazelEvents.re` | Manage callback ownership, visible animation frames and scoped input. |
| `HazelSvg.re` | Apply a keyed virtual DOM patch for the inert SVG produced by `Sketch.picture`. |

Each [device handle](js-to-hazel.md#which-operations-can-the-js-monad-run)
lasts one callback. The JIT validates a phase before delivering its queued
effects. A continuation reacquires its handles in the next phase.

### What counts as editable

Run `node scripts/tree-source.mjs` at the repository root. It compares
nonblank, noncomment lines in `tree.hz` with demo JavaScript in the
launcher and browser and renderer adapters. A 100% result means there
is no JavaScript left in that demo count. Read the separate totals for
the native Three bindings and static JS re-exports too. The editor,
JIT, shared browser drivers, CSS and Three.js itself still run outside
the slide. Inspect any new driver for Tree decisions before relying on
the number.

### Checking a shared link

Open `part9b.html` in a fresh Firefox window with default settings.
The short link selects the bundled sample with `?sample=tree`. A long
`#source=` link with `share=` carries a snapshot and can reopen code
written for an earlier driver. Keep that tab for any edits and open
the short link separately to test the current deployment.

Check the first load with a cold cache. Wait for both the 3D canvas
and the labeled SVG diagram, then click **Faster** and verify the live
result. Reload once. Also test with WebGL 2 unavailable. The page
should explain the missing capability and offer a recovery link.
An HTTP success or a visible editor alone cannot verify either panel.

## Refreshing the PR screenshots

With the local preview running, use `node scripts/tree-screenshots.cjs`.
It captures fullscreen at the trunk base and at N32 in dark mode. Inspect
both PNGs in `docs/images/` and commit them alongside visible changes.
The PR embeds the two paths on the Part 9-B branch and links to the demo.
