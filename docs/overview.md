# Hazel Architecture Overview

This is the map of the codebase: what each directory under `src/` is for, how
the libraries depend on each other, and what happens between a keystroke and
the result on screen. The topic docs listed at the end go deeper on each part.

## Libraries

Each top-level directory in `src/` holds one or more dune libraries or
executables. An arrow points from a library to a user or implementation of it.
The diagram may omit a direct arrow when another path connects the two.

```mermaid
flowchart LR
  util --> language
  language --> menhirParser
  language --> haz3lcore
  menhirParser --> haz3lcore
  haz3lcore --> slides["docslides / tutorialslides / b2t2"]
  language --> workerServer
  haz3lcore --> web
  slides --> web
  haz3lcore --> hzt
  hzt --> web
  workerServer --> web
  buildInfo --> web
  buildInfo --> buildInfoStamped
  buildInfo --> buildInfoFixed
  buildInfoFixed --> CLI
  web --> CLI
```

| Directory | Library | What it is |
|---|---|---|
| `src/util` | `util` | Shared utilities with no Hazel-specific meaning: list, option, map and string helpers (`ListUtil`, `OptUtil`, `MapUtil`, `StringUtil`), monads, `Id`, `Unicode`, and small JS/DOM helpers (`JsUtil`, `WebUtil`). |
| `src/language` | `language` | The Hazel language itself, independent of any editor: terms, static semantics, elaboration, evaluation, builtins, derivations. No knowledge of tiles, cursors or views. |
| `src/menhirParser` | `menhirParser` | A conventional Menhir/ocamllex parser from Hazel text straight to `Exp.t`. Used by tests (elaborator tests, corpus and fuzz tests) and by `FastParse` for bulk text inserts; the editor does not otherwise parse this way. See its [README](../src/menhirParser/README.md). |
| `src/haz3lcore` | `haz3lcore` | The structure editor: tiles and segments, the zipper and its edit actions, turning segments into terms (`MakeTerm`), derived caches, projectors and probes, and type-directed completion (TyDi). |
| `src/docslides`, `src/tutorialslides`, `src/b2t2` | same names | The Documentation, Tutorial and B2T2 slides, compiled in from the plain-text sources in [`hazel-programs/`](../hazel-programs/README.md). |
| `src/buildInfo` | `buildInfo`, `buildInfoStamped`, `buildInfoFixed` | The web app gets the commit, branch and pull request from the default implementation, `buildInfoStamped`. The CLI and tests link fixed values so a commit alone does not invalidate their builds. |
| `src/hzt` | `hzt` | Reads the sections of `.hzt` exercises and lessons, for `web` and for the benchmark in `bench/`. |
| `src/web` | `web`, `workerServer`, plus the `main`, `worker` and `migrate_exercises` executables | The browser app: a Bonsai model–view–update application, the evaluation web worker, editor modes (Scratch, Documentation, Exercises, Tutorial, Configuration), exercise grading, and all views. `migrate_exercises` is a dev tool that regenerates the example exercise modules. |
| `src/ppx_fuse_fun` | `ppx_fuse_fun` | A preprocessor every stanza in `src/` and `test/` lists. It fuses the nested one-argument closures Reason generates back into multi-argument functions; the comment in its `dune` file says why. |
| `src/CLI` | `cli` executable | The `hazel` command-line tool (run, format, analyze, grade, slide tooling). See its [README](../src/CLI/README.md). |

Tests live in `test/` (Alcotest; see the [test README](../test/README.md)).

## `language`: the semantics

Everything here is plain OCaml data and functions with no I/O, DOM or UI
effects, so it runs the same in the browser, the worker, the CLI and the
tests. It is not pure in the strict sense: `Id.mk` makes fresh ids by bumping
a global counter (with a session-random tail), the evaluator threads a
mutable `EvaluatorState`, and some modules keep memoization caches. It also
links `util`, which in turn links `bonsai_web` for its JS helpers, so it is
not free of JS dependencies.

- **`term/`**: the abstract syntax. `term/Grammar.re` defines the mutually
  recursive term types, parameterized over the annotation each node carries;
  `TermBase.re` instantiates them at `IdTagged.IdTag.t`, and `Exp`, `Pat`,
  `Typ`, `TPat`, `Rul`, `Mod` and `Sig` wrap them with helpers. Every node
  carries an `Id.t` (`IdTagged`), and those ids tie the term back to the tiles
  the user edited.
- **Types and modules.** Start with `Typ` for written types and `Sig` for
  signature members and lookup. `Part` records binding sites as it reads a
  type. `Definition` pairs a part with an environment so it can follow a
  definition without copying the type. `Compare` checks equality, consistency
  and precision. Two modules can have the same signature yet own different
  abstract types. `Known` records which value an expression denotes alongside
  its type. In `statics/`, `Path` computes this information for selections,
  calls and other expressions. See [modules.md](modules.md).
- **`grammar/`** (not to be confused with `term/Grammar.re`): tokens, labels
  and form ids shared by the term and editor layers.
- **`statics/`**: the type checker. `Statics.mk` takes a term and an initial
  context and returns an `Info` for every term id (the `Statics.Map.t`, with
  its type, context and any error `Mark`) **together with the elaborated
  expression**: elaboration (inserting casts and filling in types) happens
  during the same traversal. Contexts are in `Ctx`/`CoCtx`, constructor
  handling in `Constructor*`, match coverage in `Coverage`.
- **`dynamics/`**: evaluation of elaborated terms. `Evaluator.evaluate` is
  the entry point (with yielding and step-limited variants); `transition/`
  holds the shared step relation (`Transition`, `PatternMatch`, `Unboxing`);
  `stepper/` is the small-step stepper and evaluation filters; `evaluation/`
  and `IncrEval` handle yielding, streaming and reuse of previous results.
  `Sample` and `Dynamics.Map` collect the values seen at probed ids, which is
  what probes display. `DHExp` is the elaborated form of `Exp` (same data
  type, post-elaboration).
- **`builtins/`**: the built-in functions and types available to every program
  (`Builtins.ctx_init`).
- **`derivation/`, `proof/`**: rule specs, judgements and checking for the
  deriver (natural-deduction exercises) and theorem exercises. See
  [deriver.md](deriver.md).

## `haz3lcore`: the structure editor

- **`tiles/`**: the editor's syntax. Code is a `Segment.t`, a list of `Piece`s:
  `Tile`s (possibly incomplete groups of delimiters), `Grout` (holes the editor inserts
  to keep things well-formed), `Secondary` (whitespace and comments) and projectors.
  Segments match delimiters but leave operators flat. See
  [segments.md](segments.md).
- **`zipper/`**: the cursor. A `Zipper.t` is a segment split around the caret:
  the selection, the relatives (siblings and ancestors) around it, the caret
  position, and per-editor probe state (`Refractors`). `zipper/action/`
  holds the edit actions: `Action.t` is the vocabulary and `Perform.go`
  applies one to a zipper (`Insert`, `Destruct`, `Move`, `Select`, ...).
  `zipper/Parser.re` turns text into a segment by simulating typing;
  `FastParse` is a linear-time path for large inserts that goes through
  `menhirParser`.
- **`lang/`**: from segments to terms. `Form` lists every syntactic form,
  `Precedence` the operator precedences, and `MakeTerm` builds `Exp.t` (and the
  other sorts) from a segment, assigning tile ids to term ids.
- **`derived/`**: values computed from the zipper and cached between frames.
  `CachedStatics` runs `MakeTerm` and `Statics.mk` and stores the term,
  elaboration and info map; `Measured` lays out rows and columns;
  `Indentation`, `TermMap`/`TermData`, `ErrorSites` and the completion modules
  serve the view and editing.
- **`CachedSyntax.re`, `Editor.re`**: an `Editor.Model.t` is a zipper plus its
  cached syntax. `Editor.Update.update` applies an action;
  `Editor.Update.calculate` refreshes everything derived after it.
- **`projectors/`**: projectors replace a piece of syntax with a GUI (sliders,
  checkboxes, tables, folds, livelits, probes). `ProjectorBase` defines the
  interface; `implementations/` holds the projectors. Probes (`ProbeProj`) and
  rich probe renderers are described in [rich-probes.md](rich-probes.md);
  livelits in [livelits.md](livelits.md).
- **`pretty/`**: printing terms back to segments (`ExpToSegment`,
  `TypToSegment`), so that values, types and generated code can be shown
  with the same editor views as user code (results, the stepper, the cursor
  inspector, the CLI formatter).
- **`TyDi/`**: type-directed completion suggestions.
- **`CompositionCore/`**: the editor-side API the AI assistant uses to read
  and edit code (tool definitions, semantic queries, prompt construction).
- **Probe orchestration** (`ProbePerform`, `AutoProbe`, `ProbeTargets`,
  `ProbeFocus`): which ids are probed and how probe actions change the zipper.

## `web`: the browser app

The app follows the component pattern in
[ui-architecture.md](ui-architecture.md): each component has a `Model`, an
`Update` (with `update` and `calculate`) and a `View`.

- **`Main.re`**: starts Bonsai and runs the app's top-level component.
- **`Keyboard.re`**: `Keyboard.handle_key_event` maps a key press to the
  editing `Action.t` it performs. Start here to add or change a shortcut.
- **`app/`**: the components. `Page.re` is the top level (global keys, menus,
  sidebars); `editors/Editors.re` picks the current mode; `editors/code/` holds
  the code editor components (`CodeEditable` for editing, `CodeSelectable`
  for selection only, `CodeWithStatics` and `CodeViewable` for read-only views
  with and without statics), `editors/cell/` an editor plus its result,
  `editors/result/` the evaluation result and stepper views,
  `editors/decoration/` the overlays (caret, holes, error highlights).
  `inspector/` is the cursor inspector, `explainthis/` the ExplainThis panel,
  `probesystem/` and `sidebar/` the probe and side panels.
  `editors/mode/` pages through exercises and tutorial slides
  (`ExercisesMode`, `TutorialsMode`).
- **`view/`**: the per-mode screens (`ScratchMode`, which also serves
  Documentation; `CodeExerciseMode`, `DerivationExerciseMode`,
  `TheoremExerciseMode`; `TutorialMode`; `ConfigurationMode`), the stepper
  view, and `agentCore/`/`agentView/` for the AI assistant.
- **`exercises/`, `derivation/`**: exercise and derivation-exercise models and
  grading.
- **Evaluation worker**: `Worker.re` is the worker's entry point;
  `util/WorkerServer.re` runs `Evaluator` on request batches and streams back
  results; `util/WorkerClient.re` is the UI side (timeouts, restarts,
  superseding stale requests); `view/EvalRequest.re` connects modes to it.
- **Persistence**: `HazelDB.re` is the IndexedDB database (an action log and
  a key-value store). There is one database per git branch
  (`HazelDB.db_name_for_branch`), so preview builds don't clobber each other's
  state; `Store.re` is the key-value layer on top of it,
  and `PersistentData.re` the saved Scratch and Documentation editors.
  `init/Init.re` has the default contents.
- **`www/`**: `index.html`, CSS (`style/`) and other static assets served with
  the compiled `hazel.js` and `worker.js`.

## Data flow: from a keystroke to the screen

```mermaid
flowchart TD
  key["Key event"] --> action["Action.t<br/>(CodeEditable.Update)"]
  action --> perform["Perform.go<br/>(new Zipper.t)"]
  perform --> syntax
  perform --> maketerm["MakeTerm on refresh<br/>(completed Segment.t → Exp.t)"]
  maketerm --> statics["Statics.mk<br/>(info map + elaborated Exp.t)"]
  statics --> syntax["Editor.Update.calculate<br/>(CachedSyntax, Measured, probes)"]
  statics --> request["EvalRequest / WorkerClient"]
  request --> worker["Worker: WorkerServer → Evaluator"]
  worker --> result["EvalResult<br/>(value, test results, probe samples)"]
  result --> syntax
  syntax --> view["View<br/>(code, decorations, probes, results)"]
```

1. **Key event.** A key is first offered to the focused editor's handler; keys
   it doesn't handle bubble to `Page.re` (global shortcuts).
   `CodeEditable` turns an editing key into an `Action.t` with
   `Keyboard.handle_key_event`.
2. **Edit.** `Editor.Update.update` calls `Perform.go`, which applies the
   action to the zipper (inserting or deleting tokens, remolding, regrouting)
   and returns the new zipper. The view can update before types refresh.
3. **Calculate.** After `update`, the app runs `calculate` down the component
   tree. In `CodeWithStatics`, `CachedStatics.init` rebuilds the term from the
   completed copy of the segment with `MakeTerm` and runs `Statics.mk`, giving the
   info map (types, errors) and the elaborated expression. This is debounced
   while typing (`CodeWithStatics.StaticsDebounce`): an edit returns
   `StaticsMode.Defer` and keeps the previous statics (minus completion) until
   a 225 ms timer forces a refresh, so types can lag the text briefly.
   Projector commits and changes to the set of probed ids refresh at once.
   When the AI assistant's tool path has already computed statics for the
   same program, they are reused (`CachedStatics.offered_for`). Then
   `Editor.Update.calculate` refreshes the cached syntax (`CachedSyntax`,
   `Measured`, projector shapes) and the probe state.
4. **Evaluate.** The mode (`ScratchMode` and friends) sends the elaborated
   expression to the web worker via `EvalRequest`/`WorkerClient`. The worker
   (`WorkerServer`) runs `Language.Evaluator`, reusing previous results where
   it can, and streams partial results and then the final value, test results
   and probe samples back.
5. **Results.** `EvalResult` stores what comes back. Probe samples
   (`Dynamics.Map`) feed back into the next `Editor.Update.calculate`, so probe
   projectors can display them inline.
6. **View.** Bonsai renders the new model: the code (from the segment and
   `Measured`), decorations from the info map, projectors and probes, and the
   result panel.

The CLI reuses the same pipeline without a browser or worker: it parses text
into a zipper (`PersistentZipper.parse_text`), builds the term with `MakeTerm`,
elaborates it with `Statics`, and calls `Evaluator.evaluate` directly.

## Topic docs

- [tylr.md](tylr.md) follows a keystroke from the zipper to the term.
- [segments.md](segments.md): the segment data structure.
- [ui-architecture.md](ui-architecture.md): the `Model`/`Update`/`View`
  component pattern in `src/web`.
- [stepper-and-filter.md](stepper-and-filter.md): the small-step stepper and
  evaluation filters.
- [rich-probes.md](rich-probes.md): probes and their custom renderers.
- [livelits.md](livelits.md): live literals.
- [modules.md](modules.md): the module system.
- [parameterized-types.md](parameterized-types.md) explains type parameters and
  multi-binder polymorphism.
- [deriver.md](deriver.md): derivation exercises.
- [performance.md](performance.md): performance budgets and reports.
- [scroll-behavior.md](scroll-behavior.md): viewport scrolling.
- [deployment.md](deployment.md): how builds are hosted.
- [filter-semantics.tex](filter-semantics.tex): the formal semantics of
  evaluation filters, the companion to stepper-and-filter.md.
- [bigint-webworker-fix.md](bigint-webworker-fix.md): background on why
  big integers once needed a vendored zarith runtime to cross the web-worker
  boundary (no longer needed).
- [hazel-syntax-data-types.png](hazel-syntax-data-types.png): a diagram of the
  syntax data types.
- [hazel-palette-august-2024.png](hazel-palette-august-2024.png): the UI colour
  palette.

### How-to

- [Add-Documentation-Slide.md](Add-Documentation-Slide.md): adding a
  Documentation slide.
- [Change-JS-Dependencies.md](Change-JS-Dependencies.md): adding or changing
  JavaScript dependencies.
- [Change-OCaml-Dependencies.md](Change-OCaml-Dependencies.md): adding or
  changing opam dependencies.
- [Updating-OCaml-Version.md](Updating-OCaml-Version.md): moving to a new OCaml
  compiler version.
- [browser-coverage.md](browser-coverage.md): measuring coverage from browser
  sessions.
- [changed-lines.md](changed-lines.md): finding edits of changed lines that the
  quick tests let pass.

An earlier architecture diagram, from July 2024, is in
[hazel-architecture-july-2024.png](hazel-architecture-july-2024.png) (source:
[hazel-architecture-july-2024.tldr](hazel-architecture-july-2024.tldr)).
