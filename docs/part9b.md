# Part 9-B · 2D/3D livelits

Open [Tree in Scratch](https://build.hazel.org/livelits-part9-b-2d-3d/part9b.html)
in a WebGL 2 browser. Drag to orbit, right-drag to pan and scroll to zoom.
Pause orbit keeps manual controls active. Slower and Faster select 1–8 rpm,
including while paused. Reset camera restores the starting view.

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
model stores the orbit switch, speed and reset counter. Its update uses
the JS monad to change the model. The view emits a `hazel-tree` element.
Only mounting this element imports the bundled Three.js renderer. Camera
position belongs to the mounted view and is local to that browser session.
The dimensions on the outer Div use the same block sizing as the games.

With Playwright and Chromium installed, run `node scripts/tree-smoke.cjs`
against the local server, or pass a deployed branch URL with a trailing slash.
