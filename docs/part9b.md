# Part 9-B · 2D/3D livelits

Open [Tree in Scratch](https://build.hazel.org/livelits-part9-b-2d-3d/part9b.html)
in a WebGL 2 browser. Click **FS** to enter or exit full screen. Escape also exits. Drag to orbit, right-drag to pan and scroll to zoom.
The 3D backdrop, diagram and controls follow the dark mode and high contrast
settings on Hazel’s Colors slide. The two settings can be used together.
Pause orbit keeps manual controls active. Slower and Faster select 1–8 rpm,
including while paused. Reset camera restores the starting view.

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
```

With the Hazel toolchain active, run the following in the tree worktree.
For games, run the same commands there with a different port and open its
usual entry page. Switch tabs to switch experiments.

```sh
npm ci
dune build src
npx vite --host 127.0.0.1 --port 8919 --strictPort
```

Open http://127.0.0.1:8919/part9b.html. Reload that launcher to pick up
edits to `src/web/www/tree.hz`. Rebuild `dune build src` after changing
the renderer. Run `node --test src/web/three/plant.test.mjs` to check geometry.

The launcher passes the source to Scratch via its share URL. The Hazel
model is a single `ForeignRef`. Its store entry holds the orbit switch,
speed, reset and fullscreen counters, cursor ID, path visibility and two depth limits. A control changes
the entry and returns the same ref. The projector refreshes locally,
leaving the source and its undo history alone. The view emits a `hazel-tree` element.
Only mounting this element imports the bundled Three.js renderer. Camera
position belongs to the mounted view and is local to that browser session.
The dimensions on the outer Div use the same block sizing as the games.

With Playwright and Chromium installed, run `node scripts/tree-smoke.cjs`
against the local server, or pass a deployed branch URL with a trailing slash.

## Editing the specimen

Scroll up in Scratch. Change `leaf_count` from 137 to 138. The label should
become 138 leaves and 828 root tips. The initial seed, spread, trunk radius
and blade length are also editable. Use positive counts and spread. The
sample targets a few hundred leaves at most. Larger scenes can exceed the
editor's JIT time limit or the renderer's geometry budget.

The Hazel tests above the definition check the allocation across twelve
branches, minimum split, speed limits and the camera state transitions.
The recursive `fork` in the view emits a stream of drawing commands. Push
and pop save and restore a point for branching. The browser binding batches
the resulting tubes and blades into indexed meshes. The labels count
rendered terminals. Editing a command stream replaces the meshes but keeps
the camera unless the initial camera parameters themselves change.

New instances allocate with `foreign_new`. The sample explicitly names
its ref `part9b-tree`. Copies using that same ID share the controls in
the same store. `foreign_modify` applies the pure `step` function. The
view binds `foreign_get` before drawing. These are the foreign-data
commands of the livelit API. JS computations remain confined to init
and update. To check which code compiled, inspect `globalThis.hazelJit` in
the browser console. The smoke test checks both compiled views and updates.
