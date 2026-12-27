# Changes on the joined program

I checked the descriptions against `199ffbc93d`. Each names its neighbour below it. Counts are for the indicated program. I did not repeat the old timing comparisons or the runs with repairs switched off.

**#3585** — Added the nested binding and the three pieces of `!!`. Parser pieces and ModuleCompletion passed.
I counted blocks for 8, 16 and 32 definitions or members. I did not repeat the old twelve-seed run. The typed module passed without an exception.

**#3547** — Explained the finer cuts and the written `in`. CompletionItems, CompletionLaw and the fast parser cases passed.
I dropped the old 500-definition comparison. The development build counted 11,459,985 calls for that edit, with later changes included.

**#3548** — Distinguished a missing operator from a missing separator and left the indented line open.
ModuleCompletion, Editing.ModuleObligation and ReadBack checked the gap, deleted keywords and fresh-line delimiter. I did not count rejected random inputs.

**#3559** — Added local settling, spaces on holes, unwritten separators and the work left on a cold load or a long chain.
IncrementalLaw passed at seed 73 and the edited printing law at 42. Doubled closers cost one or two item reads. I could not establish a delay per key.

**#3560** — Kept the frame order that drawers use and dropped the timing comparison.
AfterLayout tested the order on a stand-in page. I also noted the reader fallback and empty case before #3563. I did not count browser layouts.

**#3563** — Separated evaluation and paste from the page’s type check. Included the whole-reader fallback and the empty case from the intervening merge.
The 500 KB stack suite and the edit from 1 to 2 passed. I could not confirm a browser overflow threshold for this earlier step.

**#3565** — Added the common delimiter and caret rule. Selection and caret tests passed.
I counted Select All on chains of 16, 32 and 64 bindings. I did not repeat the 175,000 random edits.

**#3567** — Added the order of measurement and the short-page rule, keeping the limits on values and proofs.
I ran AfterLayout, the drawer and step tests and RefractorShift. I did not try every proof in the browser.

**#3575** — Added the last recovered member and replaced timing with the number of rows rebuilt.
Outline and EntryPath passed at seed 73, including the 4,000-line edit. I did not measure the hidden outline.

**#3607** — Explained which rows the outline and parser share and how missing separators survive.
The local table diagnostic read two items and rebuilt one of 2,005 chunks at all three positions. The count excludes drawing and cannot establish browser latency.

**#3609** — Added the signature trial, scope reuse, id comparison and cold check.
All 32 TypesByDefinition cases passed at seed 3589. I counted binding analyses and blocks on the module chain. I did not repeat the 22 dependency omissions.

**#3589** — Added projected names across gaps, the capture explanation and one active field.
All 61 Rename cases passed, including the signed module. Cell stack checked the closed uses. I did not time opening the field.

**#3579** — Added the caret inside a comment at a cut, which joining the program alone can hide.
All ten Program cells cases passed at 3589, including the earlier failing edit law.

**#3580** — Explained whole-program commands and how undo rebuilds open editors. Removed the outdated whole-program recheck claim.
Cell stack checked deferred menus, selection and undo. I did not measure drawing a long inactive editor.

**#3581** — Added the implementation brace and how undo finds the zoom again.
Cell stack checked signed and empty modules, missing braces, reload and undo. I did not reproduce the intermittent missing button.

**#3595** — Qualified the round trip and explained comments, gaps and destination indentation.
EntryEdit 15 and 30 failed at seed 3589, draw 10552055. I reduced it to two members. Moving the first out and back changes the untouched second line from six spaces to two.

**#3596** — Replaced the old cost of a full check with the folded-row rule.
EntryPath passed at 73, including K around a signed module, menu dispatch and drop targets. I did not try touch.

**Together** — Added activation, visibility, live clipboard and arrow behaviour, reset and paste to the supplied draft.
In Chromium I zoomed into `M`, opened `x` and renamed `a` to `base`. Both uses changed and the value stayed 2. Cell stack and the broken-keyword paste passed.

**#3591** — Added deletion ids, spaces on holes and the fold after an unfinished member.
Edit replay and WorkerProgram passed. Extending the 40-line rename fixture to 4,000 lines gave 96 bytes. I could not confirm exactly 97.

**#3592** — Added inferred labels in partial calls, the stepping target and recovery after cancellation or lost state.
WorkerProgram, ProbeSteps and Undo during a run passed. I counted 111 bytes for the 4,000-line edit. I did not compare Firefox.

**#3611** — Distinguished current answers from what can stay on screen. Added highlights, pending edits, the id index, sorts and progress.
PageStatics, VarHighlight and IncrementalSyntax passed. I kept the [three choices](https://github.com/hazelgrove/hazel/pull/3611) open, including when to show suggestions and whether to dim old marks.

**#3627** — Distinguished an unasked question from a negative answer and explained why F2 needs all uses. F4 stays open.
PageStatics and the worker suites passed. In a temporary copy of the test bundle I counted 476 bytes for 400 errors and 297 for 2,000 warnings.

**#3628** — Added one question per slide, command order, persistent problems, stepping and the two stack cases. Chromium gave `m.length+`, then `m.length` on undo, and `4232` in both long programs.
I counted 738,152 bytes twice for 2,000 chained definitions. The old list figures are from the supplied table. I could not identify its exact source or repeat the eight runs. For a list of 3,996 numbers, binding its length to `n` and editing `n + 423` gave 18,100 bytes. Editing `length(xs) +` followed by `423` on the next line gave 10,308,886.

**Checks** — `@check`, formatting, CI checks, CI performance budgets and both stack tests passed. The quick suite passed 12,427 cases and skipped nine. The patch contains only descriptions and these notes.
The release scaling diagnostic stopped before measuring families. Hiding one definition took 176,058 blocks, over a third of 492,937. The development diagnostic passed.
