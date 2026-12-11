# A livelit's state, aside

A livelit's model is normally an expression in the program. Each action
rewrites that expression, and Hazel checks and runs the program again. This
branch tries a second place for the model: a store beside the AST, keyed by a
string written in the use. We call it keeping the state **aside**. It is a
prototype for games and other livelits whose state changes every frame or is
large, and for indexes kept beside a livelit's model.

Measured on this branch (^report(86),
https://matthewhammer.org/hazel/reports/086/):

| game | committed to the text, each tick | aside |
|---|---|---|
| pinball (a few dozen numbers and a log) | 42.1 fps | 58.9 fps |
| Gnome Dig (224 cells, boulders, ghosts) | 1.8 fps | 55.7 fps |
| Gnome Dig with its roots (~106,000 numbers of drawing) | one frame in 17 s | 57.1 fps |

The slides are *Livelits / Pinball, Foreign State* and *Livelits / Gnome Dig,
Foreign State*, with *Pinball* and *Gnome Dig* as the same games with their
state in the AST.

## The form

```
let aside = fun (key : String, snapshot) -> snapshot in
let dig = ^^livelit(^dig(aside("8d3f2c71-…", (play = Waiting, …)))) in
```

- **`aside` is the slide's own function, not a builtin.** To the program,
  `aside(key, snapshot)` is just `snapshot`. The evaluator, the worker and
  statics see an ordinary expression.
- **The editor gives the form its meaning.** `LivelitProj.aside_key` matches a
  use whose model is `aside("<key>", …)` (or `aside("<key>")`). The live
  state is then kept in `aside_store` under that key, not in the text.
- **The key is a UUID written by hand** in the slide. Two uses with the same
  key share one state (see *Open questions*).

## The store

`LivelitProj.aside_store: Hashtbl.t(string, aside_state)`, where a state is
either `AsJs(value)` or `AsHazel(DHExp.t)`.

- **First get.** The state starts from the definition's `init`, or, for a
  model holding splices, from the latest run's model (see *Splices*).
- **Each action** runs the definition's `update` on the stored state, compiled
  by hazel-jit when `?jit_update` allows it, else interpreted. The result
  stays in the form that update left it in. It is carried across
  (`as_js` / `as_hazel`) only when the other side needs it, for example an
  interpreted view of a compiled update's state.
- **After an action, only this use is drawn again.** The text is untouched,
  so no edit is committed, and statics, elaboration and the worker don't run.
  The use's view is cached by a version, which each step bumps (`touch`).
- **Ticks** come from a `subs` member (`Model -> Sub.T`), as in MVU apps.
  `Sub.animation_frame_clock` gives the wall-clock time each frame, and
  `Sub.on_resize` a resize. `LivelitProj` subscribes each use once, through
  `SubManager`, and drops the subscription when the use has been off the page
  for 3 s.

## Queries and checkpoints

The program sees a state aside only when it asks, and only as often as it
asks.

- **Asking.** Pinball's expansion is `Float -> (current = …, history = …)`.
  Its argument is how stale an answer may be, in seconds. `let q = score(2.)`
  asks for a state no more than 2 s old.
- **How the editor finds the asks** (`requested_period`):
  1. Find the variables bound by a `let` whose definition contains the use's
     key.
  2. Collect every application of those variables to a number literal.
  3. Take the shortest of those periods.

  This is read once per program.
- **No ask, no checkpoint.** Gnome Dig's slide never applies `dig` to a
  period, so its state never leaves the store. The program sees the snapshot
  written in the text, the game's first state.
- **A checkpoint is a step of the compiled run.** When the period has passed,
  `HazelJitRun.step_js(~projector, ~model)` runs the slide's compiled program
  again, with the stored state given as this use's model. hazel-jit makes the
  model of `aside(key, literal)` a parameter of the compiled run
  (`HazelJit.model_literal`), so the run needs no recompilation. Every
  livelit's view is answered from that run, including the history table's.
  This costs 2 to 7 ms. Before this, writing the snapshot into the text cost
  210 to 290 ms every period.
- **Fallback: writing the text.** Only when the compiled run cannot be used
  (compiled views off, or a run that failed) is the snapshot written into the
  use's text as `aside(key, snapshot)`. A JS state whose Model type is not
  known is never written. Carried back without its type, each whole Float
  became an Int, and the program then had type errors.
- **A new program checkpoints at once** (`checkpoint_program`). After any
  edit, including a zone chosen in the history table, the program is run with
  the text's snapshot. So the next tick makes a checkpoint without waiting for
  the period.

## Splices in an aside model

A second livelit can read the first one's answer:

```
let q = score(2.) in
let zone = ^^livelit(^history(aside("3b8e1f60-…", (zone = Boulder, rows = (q.history))))) in
```

- **The table keeps two kinds of state.** The zone is the table's own state,
  kept aside. The rows are a splice of client code, `(q.history)`, so they
  belong to the program and must come from each run.
- **The compiled run samples the model.** For such a use, the run records the
  model under `"<projector id>/model"`
  (`HazelJit.last_model_spliced`, `HazelJitRun.answers`).
- **`aside_get` merges the two.** It takes each splice from the latest run and
  everything else from the store (`js_with_run_splices`, or
  `with_run_splices` before any compiled run).
- **Models without splices skip all this,** so a game's state costs nothing
  more.

## Shape

A use's block size can come from its model, through the definition's `shape`
member.

- **A literal shape** is read once per definition.
- **A function** is applied to the stored state at most twice a second.
- **Why once per definition:** the definition used to be evaluated for its
  `shape` at every look. For pinball (about 150,000 nodes) that took 130 to
  420 ms, twice a second.

## Measuring

- `globalThis.hazelLivelitAside` holds:
  - updates and views, with their time;
  - conversion time between JS and Hazel;
  - checkpoints by compiled step (`checkpoint_steps`), and by text write
    (`checkpoint_commits`);
  - writes refused for lack of types (`checkpoint_untyped`);
  - whether the update and the view are compiled.
- `?jit_view=off` and `?jit_update=off` interpret one half.
- `?ticks=commit` and `?ticks=transient` choose, for a use whose state is in
  the AST, whether each tick is committed to the text.
- `?frames=timer` drives frames by a timer (a hidden tab still ticks).
  `hazelFrames.report()` gives the frame times.

## Open questions

- **The text is the source of truth only at checkpoints.**
  - **Reload:** the store lives in memory, so a reload starts again from the
    text's snapshot.
  - **Undo** does not reach the state aside.
  - **Collaboration:** a collaborator sees the snapshot only.

  A hash of the model, kept with the state, would tell the two apart.
  ^report(86) section 3 sketches that, for indexes.
- **Keys.** A key is written by hand. Copying a use copies its key, so the
  two uses share one state. A key whose use is deleted stays in the store.
- **Only the compiled step updates the program.** The interpreter's samples
  (`model_value`) are not updated by a compiled checkpoint. Anything that
  reads them sees the state from the last interpreted run.
- **A builtin, later.** `aside` as the slide's own function keeps the
  prototype out of the language. A builtin form would let statics check the
  key and the snapshot's type.

## Where the code is

| file | what is there |
|---|---|
| `src/haz3lcore/projectors/implementations/LivelitProj.re` | `aside_store`, `aside_get`, `requested_period`, checkpoints, the shape hook, the splice merge |
| `src/language/dynamics/HazelJit.re` | `model_literal` (which models become run parameters), `last_model_spliced` |
| `src/language/dynamics/HazelJitRun.re` | `step_js`, `answers` |
| `src/haz3lcore/projectors/SubManager.re` | the subscriptions themselves (animation frames, resizes) |
| `src/language/statics/UserLivelit.re` | `expose`, which keeps splices bare inside `aside(k, m)` |
| `scripts/livelit-slides/make_pinball.py`, `make_dig.py` | the slides, in both forms |
