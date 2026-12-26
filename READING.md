# Reading of the two module steps

An independent reading of `1648ce52d3..12aeb174ca`: step 1, `theorem`, `use`,
`hide`, `eval`, `pause` and `debug` as items of a module; step 2, a scratch
slide is a module body. Nothing was repaired.

"Before" means 1648ce52d3, where a slide was an expression with `let … in`.
"Reproduced" means that I ran the program or the keys through the editor's own
code (parser, zipper, statics, evaluator, `Perform`) from a driver under Node.
I did not use a browser. Times come from single runs on a shared machine. Read
them as proportions.

## How to cut the branch

The history already contains the cut.

| Pull request | Commits | Size without slides |
|---|---|---|
| 1, module items | `1648ce52d3..9c8ecc8f70` (d3b65dcf9e, 9c8ecc8f70) | 44 files, +898 −239 |
| 2, slides | `9c8ecc8f70..12aeb174ca`, based on 1 | 82 files, +1074 −224, and 14 slides, 323 lines each way |

- d3b65dcf9e is the step. 9c8ecc8f70 completes its tests. Do not cut at
  d3b65dcf9e.
- On the main line dbd1199774, c98c919614, b764fbe456, 4aaacd7e77, f14ad388db,
  961a8169ff, c041ce8097 and 27d29596be follow d3b65dcf9e. The merge
  12aeb174ca joins them to 9c8ecc8f70 and changes no file relative to
  27d29596be. So a branch at 9c8ecc8f70 and a branch at 12aeb174ca on top of it
  give two clean diffs without a rebase.
- f14ad388db and 961a8169ff repeat the test changes of 9c8ecc8f70 beside
  changes for step 2 (`Test_Undo`, `test/dune`, `Test_ScratchProgram`). The
  diff of PR 2 does not show the repeated part. Its list of commits does.

Files of step 1: `docs/module-item-design.md`, `docs/modules.md`, the grammar
and term files (`Form`, `FormId`, `Grammar`, `Mod`, `Exp`, `TermBase`, `Typ`,
`Equality`, `Abbreviate`), the menhir parser, `Statics` and its helpers,
`Transition`, `Substitution`, `Ascriptions`, `ExpToSegment`, `PrettySegment`,
`MultiProbe`, `ProbeTargets`, `ExplainThis`, `CursorInspector`, `SyntaxTest`,
and the tests ModuleLaws, Incremental, Form, Grammar, ParserPieces,
CanonicalCompletion.
Files of step 2: `docs/scratch-programs.md`, `ScratchProgram`, everything that
gains a `~root` (`CachedSyntax`, `CachedStatics`, `TyDi`, `Buffer`,
`CanonicalCompletion`, `CompletionQuery`, `Arms`, `QuiverDec`, the agent files),
`Insert`, `Perform`, `ProbePerform`, `EvalResult`, `CellEditor`, `Init`,
`ScratchMode`, `bench/`, the slides, their goldens and `convert_slides`.
Files in both: `MakeTerm`, `GeneralTreeUtils`, `HighLevelNodeMap`,
`Test_Statics_ElabTypes`.

Step 1 alone builds and passes. At 9c8ecc8f70 in a worktree of its own, `@check`
is clean, `@test-quick` runs 11,338 tests with 0 failures (18 skipped), and
`@test-perf` passes.

## Faults

In order of weight. Faults 1–8 and 11 belong to step 2; 9 and 10 to step 1.

### 1. A slide that begins with `type … in` or `use … in` shows no value

- Program: `type T = Int in let x : T = 1 in x`, and `use Float in 1 + 2`.
- Now: nothing is shown, neither a probe nor a result bar. Loaded and typed
  alike. Before: `1` and `3.`.
- Should: show the value. scratch-programs.md: "Expressions can still use `in`,
  including at the start of a slide", and proposal 1, "Show both 2 and 3 with
  probes".
- Place: `ScratchProgram.re:20` puts the probe on the id of the item's
  expression. Elaboration drops `TyAlias` and `Use`, so nothing is ever sampled
  at that id. `EvalResult.re:604` hides the bar for every `ResultOk`.
- Sure: yes, reproduced.
- Repair: probe the term that remains, as `ProbeTargets` does for manual
  probes. Add a law: every expression item that evaluation reaches has a
  sample. Today's test "One expression is a slide" does not draw this shape.

### 2. A share link forgets whether the slide is an expression

- Program: a B2T2 slide, shared and reopened. Smallest shape:
  `let x = 1 in test x == 1 end; x + 1`.
- Now: "Variable x is not bound" at the last `x`. 27 of the 62 B2T2 slides get
  new errors when reopened from their own link (table-api-constructors-leftjoin
  0 → 8, getcolumn 0 → 7, brownjellybeans 1 → 5).
- Should: reopen as it was. scratch-programs.md: "B2T2 and configuration files
  remain expressions."
- Place: `ScratchMode.re:606` (`share_params` carries name and text only) and
  `ScratchMode.re:546` (always opens with `ScratchProgram.root`).
- Sure: yes, reproduced on the functions, not in a browser.
- Repair: put the root in the link, or convert B2T2 too. Add the round trip of
  every shipped slide as a law.

### 3. Text that ends in `;` loads very slowly

- Program: `let x0 = 0; let x1 = 1; … ;`, the last `;` with nothing after it.
  The same with a comment after it, or with an unfinished `let z = ;` in the
  middle.
- Now, for 25 / 50 / 100 lines: 1.1 / 3.3 / 14.7 s. Without the last `;`: about
  0.2 s for 100 lines. Pasting 100 items that end in `;` takes 0.88 s and 200
  take 1.5 s, against 0.11 s for 100 `let … in` before. Empty slides and
  slides of comments only log SLOW PARSE too.
- Should: load like the other. No sentence of the design; the brief asks for no
  work that grows faster than the slide.
- Who meets it: hand-written files, text from outside, agent text. Text saved
  by the editor holds the mark `¿` and is fast.
- Place: `FastParse.re:555-577`. The expression branch tries again with ` ?`
  added; the module branch gives up, and the keystroke parser takes over. The
  comment there, "they are small", is no longer true of a whole slide.
- Sure: yes, reproduced.
- Repair: the same second try in the module branch; a law that the fast parser
  accepts a module body with `;` added.

### 4. Every item after the first is indented

- Keys: `let x = 1;`, Enter, `let y = 2;`, Enter, `x + y`.
- Now: the second and third lines start with two spaces. The formatting actions
  Indent and Pretty do the same to a flat slide, and code inserted by the agent
  arrives indented.
- Should: stay flush, like the example in scratch-programs.md and all converted
  reference slides. (The layout itself is an open question. The fault is that
  the editor disagrees with its own slides.)
- Place: `Indentation.re:266`, `is_module_semi(prev) => base + 2`. At the root
  `base` is 0 and there is no brace to be indented from.
- Sure: yes, reproduced.
- Repair: no step at the root. Law: Format(Indent) leaves each reference slide
  as it is.

### 5. The command line still reads slides as expressions

- Program: `./hazel run hazel-programs/docs/reference/modules.hz`.
- Now: `?`. `analyze` finds no errors in modules.hz, where it found 5 before the
  conversion. For adts.hz and tuples.hz it gave no answer within 60 s; before
  it found 5 and 13 errors.
- Should: accept the reference slides. `hazel-programs/README.md` tells the
  reader to run just these two commands on them.
- Place: `Cli.re:19, 23, 86, 279, 337`, `~root=Exp`.
- Sure: yes, reproduced. I did not find out why the two were so slow; fault 3
  or the keystroke parser on a failed parse is likely.
- Repair: a root option, by default from `ScratchProgram.root_for_file`.

### 6. The agent cannot replace an item in a slide

- Program: `let x = 1; let y = 2; x + y`, action `update_binding_clause` on `x`.
- Now: "No lowest enclosing node found for cursor". It fails for every item but
  the last. It works in a module with braces and in an `in` slide.
  `delete_binding_clause` leaves `?;` behind, while in braces the item goes
  cleanly.
- Should: work as in braces. scratch-programs.md: "A scratch slide is a module
  body. The braces are implicit."
- Place: `CompositionGo.re:1416`, `node_of_cursor`. b764fbe456 changed
  `Update(Definition)` to `path_to_node` for this very reason (line 1171).
  Line 1276, `Update(Pattern)`, has the old form too, but renaming the items of
  a slide worked.
- Sure: yes, reproduced.
- Repair: `path_to_node` here as well, and run the agent's edit tests with
  each item of a slide as target.

### 7. A stuck definition blanks the rest of the slide without a word

- Programs: `let ; let y = 2; y`, `theorem _ = true; let y = 2; y`,
  `let Some(x) = None; 3`, `let (a, 1) = (1, 2); let y = 2; y; 3`.
- Now: no value anywhere and no result bar. Before, the bar showed the stuck
  program, so one saw where it stopped. `let y = ;`, `type ;`, `use ;` and
  `hide ;` are fine.
- Should: say that evaluation stopped. No sentence of the design covers it. That
  modules evaluate their items in order, and so stop, is as before.
- Place: `EvalResult.re:604` hides the bar for every `ResultOk`, also when the
  module is not a value.
- Sure: of the behaviour, yes, reproduced. That it is a fault rather than a
  question is my judgement: a slide passes through `let ;` whenever one types a
  new definition at the top.
- Repair: hide the bar only when the module is a value.

### 8. Keys and movements in long slides cost more

The number of root pieces now grows with the slide, and each step reassembles
them. `in` slides were linear already, with a smaller factor.

| 400 definitions | slide | `in`, before |
|---|---|---|
| click at the middle | 1465 ms | 450 ms |
| click at three quarters | 656 ms | 189 ms |
| to the start | 2339 ms | 634 ms |
| to the end | 521 ms | 165 ms |
| select all | 11.1 s | 7.0 s |
| Enter | 46 ms | 34 ms |
| backspace | 79 ms | 33 ms |

- 1,000 definitions, one character at the start: edit 128 against 56 ms, statics
  17 against 30, syntax and probes 40 against 65. With every tenth item an
  expression and typing at the end: edit 137 against 73, syntax and probes 223
  against 47 ms.
- 900 definitions, to the end: about 25 s against 7 s.
- Should: no sentence of the design; the brief asks that a key costs no more.
- Sure: that it costs more, yes, reproduced. The exact factors are single runs.
  The cause is from reading and from the stages I timed, not from a profile.
- Place: reassembly of the root's siblings on each zipper step. In addition
  `ProbePerform` looks ids up in lists (`List.mem`) of result, manual and
  suppressed probes.
- No test sees it: `bench/editorWork.re` and `bench/scaling/scaling.re` measure
  the expression root only.
- Repair: first a module-root case in both benches; then make a step touch only
  the neighbours; sets instead of lists in `ProbePerform`.

### 9. `private` before the new items is dropped in silence

- Program: `module M = { private theorem p = true } in M.p`.
- Now: accepted, and `p` is exported. `private type` gives "private can only
  precede let".
- Should: refuse. docs/modules.md, line 89: "Only `let` can be private."
- Place: `MakeTerm.re:1912`, the last case `_ => mod_term(unsorted)`.
- Sure: yes, reproduced. `private 1` and `private test …` did this before; step
  1 adds `theorem`, `use` and the four filters.
- Repair: refuse in that last case, with one case per kind of item instead of
  `_`.

### 10. The type of a theorem carries local names out of its module

- Program A: `let x = 2 in module M = { let x = 1; theorem p = x == 1 } in M.p`.
  Now: type `proof_of x == 1 end`, in which `x` outside is 2.
- Program B: `{ let x = 1; theorem p = x == 1; let x = 2; let q : proof_of x == 1 end = p }`.
  Now: accepted, though `p` proves it of the first `x`.
- The type can also name a `private` x, or an argument: `mk(2).p : proof_of n == 1 end`.
- Should: not be accepted, or be shown so that the two differ. The design table
  has only closed statements, so no row settles it.
- Place: `Statics.re`, `theorem_binding` and the leaving of scope for `ModTheorem`.
- Sure: yes, reproduced. The same holds before for `theorem … in` and for
  `proof_object`, so it is not new. Step 1 makes it reach through a module's
  exports.
- Repair: on leaving the scope of a name, treat a statement that mentions it as
  a type that mentions a local type is treated; or state in the design that
  proof types are not checked for this yet.

### 11. The performance comparison cannot compare PR 2

- Command: `perf-compare.sh` with 1648ce52d3 as base.
- Now: head's `bench/perf_work.re` and `perf_incr.re` do not build on the base
  (`Unbound module ScratchProgram`). The fallback, the base's own harness, reads
  the converted slides as expressions. `perf_incr` ran more than 6 minutes at
  that point and I stopped it.
- Should: give the comparison that docs/performance.md describes.
- Sure: yes, reproduced here; I have not seen the CI job.
- My own count, each slide in its own form: evaluation steps are 1.00–1.06 of
  before (adts 4792 → 4879, projectors 685 → 724, livelits 0.81). The other 64
  programs are identical.
- Repair: let the harness on each side read the slides of its own side.

### 12. Three slow or generated tests fail, but not because of this branch

All three fail in the same way at 1648ce52d3, at 9c8ecc8f70 and at the head. The
quick run with its fixed seed does not show them.

- Slow test `Statics.ElabTypes` 7, "the elaborations of the documentation have
  their types", with any seed, on the slide Hidden Types: `B.read(one)` "is of
  type ? and T and statics says Int", and `chosen.read(n)` the same.
- `Evaluator.ModuleLaws` 8 (5 at 1648ce52d3), "A module that gets stuck evaluates
  as it steps", with `QCHECK_SEED=1`:
  `let x = 5 in let y = 6 in ({ let x = 2 + 1; module M = { type U = proof_of y == 1 end; x } } : ?)`.
  The law expects `let x = 3` and receives `let x = 3:?`.
- Slow test `Statics.ElabTypes` 9, "an elaboration has its type, more" (3,000
  draws), with `QCHECK_SEED=1`: node ends with a segmentation fault after 2–3
  minutes, so no draw is reported. It repeats. A recursion deeper than the
  system's stack is my guess. With the seed 42 it had not finished after 6.5
  minutes, at 1648ce52d3 and at the head, on a busy machine; I stopped it.
- Sure: yes, reproduced. I did not look for the causes.
- Repair: outside these two pull requests, but the first will be red in any full
  run of either.

## Questions the design leaves open

1. An old program `let x = 1 in test x == 1 end; x + 1` changes its meaning: the
   scope of `x` now ends at the first `;`. It follows from `;` being the loosest
   form. scratch-programs.md should say so, since it is what a user with old text
   will meet.
2. Should `private theorem` exist after all? A theorem now has a name that a
   module exports, like a `let`. (Fault 9.)
3. May the type of a theorem mention names that are gone? (Fault 10.)
4. What does a slide show after a definition that is stuck? (Fault 7.)
5. Entering a `hide`, `eval`, `pause` or `debug` item is a step in the stepper,
   called "discard module expression". Nothing is discarded, and the `in` form
   has no such step. Should it be visible?

## Small things

- `theorem ? = …` gives "Theorem pattern is not of the form p : t, got ?"
  (`ErrorPrint.re:572`, `CursorInspector.re:1219`), and "A theorem needs a
  variable name." elsewhere (`CursorInspector.re:1572`). The first is
  misleading: `theorem p : Int = …` has that form and is refused.
- `use T` with `T` unbound gives two errors. It did before.
- Cases `_` in `ScratchProgram.re:21, 24` and `Substitution.re:228` will take a
  new kind of item in silence. The guidance asks for full matches.
- "Is this a slide of ours?" is answered in two places: by directory name in
  `ScratchProgram.root_for_file`, and by the lists in `Init.re`.
- Optional `~root=Sort.Exp` in `CanonicalCompletion.for_editor`,
  `TyDi.suggest`, `CachedStatics.for_zipper`, `Buffer`, `CachedSyntax.mk`,
  `CompositionGo`, `AgentToolResult` and `CompletionQuery`: a caller that
  forgets it compiles and is wrong on slides. Make it a required argument.
- `Test_ScratchProgram` compares errors sorted and without their place, and
  leaves out the types of the values.
- The design table is not run as a test; only some rows are in ModuleLaws.
- Laws that are missing: typed text and loaded text give the same term; a link
  round trip for each shipped slide.
- `HazelSyntaxNotes.re` teaches the agent only `let … in`.

## Tried and right

- Step 1, 51 programs: all 31 rows of the design table behave as it says. Types
  I checked mostly by the absence of errors. Also second definitions of a name,
  modules as arguments and results, nested modules, the scope of `use` in both
  directions, a theorem shadowing and being shadowed, labelled tuples, recursive
  types, `case`, and theorems as members of a signature.
- Filters as items: they hide by value, and cost the same as the `in` form
  (18 ms for 200 items, 44 ms for 400). I got `hide $e` and `hide f($v)` to hide
  nothing, for items and expressions alike; I suspect my driver.
- Step 2, 57 slide programs and about 80 editing scripts: an empty slide,
  comments first and last, `;` first; `let … in` nested in definitions, `fun`,
  `case`, `if` and modules; names that begin with `in`; typing `in` after an
  item, undoing it and deleting it; cutting, copying and pasting whole items;
  completion of `let`, `theorem`, `hide` and of variables; a manual probe beside
  a result.
- 37 slide programs typed key by key and loaded: same text, same term.
- 116 edits on 8 slides, evaluated incrementally and from scratch: no
  difference.
- Reload and share link for module slides.
- Agent: rename, update of a definition, insertion before and after.
- Conversion of basic-reference, modules and probes, read as a diff: only the
  outer ` in` became `;`.
- The head: `@check` clean, `@test-quick` 11,343 tests with 0 failures (18
  skipped), `@test-perf` passes (from dune's cache), and all seven
  ScratchProgram tests pass, the slow one that compares the reference slides
  included. ScratchProgram also passes with the seeds 1 and 2.

## Not tried

- A browser: how things look, dragging, the real clipboard, undo through the
  history of the page. Undo and paste above are the editor's actions in the
  driver.
- Exercises, tutorials and derivations.
- Other seeds for the generated tests, except 1 and 2 for a few groups.
- The whole slow suite. I ran only the groups named above.
- The conversion of the other eleven slides, except the beginning of tuples.
