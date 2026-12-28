# Where the tests let the page go wrong

* **#3565. A deletion can pass by doing the same wrong thing on every key.** In `1 + 23`, select the 2. The law compares eight ways to delete it with one another. None asks for `1 + 3`. It also erases the spaces held in holes. The exclusions for deleting part of `then`, `else` or `end` and word Backspace inside the token after `^^fold(t)` are unjustified. They exclude precisely the boundary where the caret or the fold can be lost.
* **#3567. The test for the tallest drawer can pass without the value or the steps.** In `let x = 2 in x + 1` the evaluated sample can be 3 and the page can omit it. Of 99 random view inspections, zero saw a program value. Of 30 views after a key, zero had steps open. Reopening with the same drawer list cannot detect a height delivered to the wrong sample of `let f = fun x -> x in (f(1), f(2))`.
* **#3560 and #3567. No test counts actual layouts or observes paint.** Open a proof above the caret, then change editors before layout. The stand-in only tests one change per delivery. Even a synchronous read in the middle of a render can get the expected coordinates. A browser has to check the order, number of layouts and first painted position.
* **#3559 and #3565. Two deletion keys are unreachable in random histories.** Word Backspace and smart Delete were drawn zero times in 2,258 actions. More seeds cannot fix this. In 1,000 Select All comparisons even losing a whole hole in `let a =` can be invisible. 363 selections contained top-level holes. Keeping only projector identity and kind could even lose the contents of `^^fold(t)`.
* **#3563 and #3565. Long and correct are separate questions here.** Returning an empty segment instead of remolding 12,500 pieces would meet a no-overflow assertion. The long reuse case evaluates the identical chain twice. It never changes its last 0 to 1. The growth test for Select All uses only let chains and allows an exponent up to 1.45.

## What would establish the promise

After each edit Hazel should show the same program, positions, values, steps and proofs as a fresh page, keep the intended point still through one ordered layout pass, reuse unaffected work and handle long selections and results in linear work within the browser stack.

Require independent checks in sequence. Check the actual edit against the requested range. Read and draw the resulting pieces whole and compare every lookup and displayed node. Check the drawer contents and their target lines against the evaluation and source. Check the first painted frame against the previous one. Count work on the same transitions as size doubles and require the same answers with a small stack. Equality at the end of one stage says nothing about whether it got the right input.

I read the descriptions and tests on 198fbce968. I ran the groups below at QCheck seed 42 with temporary counters, then removed them. Counts are the full law alone, excluding its quick prefix. All listed full draws ran with zero QCheck discards. A rejected action, an empty comparison and an ignored field are counted separately. The given 14,242-test result is the coordinator's. I did not run that suite. I pushed the first reading before planting any mistakes.

## #3559. Measure and draw the changed definition

I ran all 22 IncrementalSyntax and 88 IncrementalLaw tests. IncrementalCheck compares against MakeTerm's whole entry points on the same pieces, Measured.of_segment and Code.view. The whole path avoids partition and reuse. Both paths share the underlying token drawing and measurement, shapes, rows, completion and often the same bad edit. This catches a stale cache, but would accept the same wrong indentation twice. Compare actual caret and hit-test positions on the page too. The synthetic rows and the live-drawer law repeat the same whole-layout comparison. Only the latter checks changing the drawer state. The global settling fixed point is different from normalizing both copies of an already wrong zipper.

|Full law|Tried and compared|What reached the test|
|---|---:|---|
|After edits, expression root|250/250|1,379 states including starts. 70 different starts by index, 128 draws containing module text, 244 states selected, 103 with manual probes, 422 missing shards, 586 one chunk. At most 11 rows.|
|After edits, module root|250/250|1,379 states. 55 start indices, 130 containing module text, 244 selected, 92 with manuals, 382 missing shards, 547 one chunk. At most 12 rows.|
|Whole settling, expression and module|600/600 each|6,056 actions per root plus starts. 120 and 126 rejected, 65 and 73 other equal zippers. Six histories each never changed. Only the fixed point is checked.|
|Operators|90/90|Five replacements were still plus with zero extra spaces.|
|Presentation|80/80|One slider and fold template, two roots, ten draws of the view per case including a wider font.|
|Splices|25/25|125 normalizations, five operand texts and two directions.|
|Stray closer|30/30 each root|Three closers times four effective keys each, 360 checks per root. Counts items read and fallback, not chunks drawn.|
|Late statics and history|36/36|468 states, 108 selected, zero manual probes. Three undo/redo pairs in one fixed order per draw.|
|Long definitions and nested edits|12/12 and 5/5|One draw per shape with 160 lines or locals. A single random position per family cannot establish both edges.|

I counted 1,129 actions per root in the first two laws. Both had 62 successful character Backspaces, 35 character Deletes, 27 token Deletes, 56 pastes and 79 probe actions. The history generator picks 1–8 actions and starts 0–24 tokens back. In Test_RoundtripFuzz.wide_action_of, the bulk branch takes k modulo 4 equal to 3 before the deletion list sees k modulo 8 equal to 3 or 7. Those are exactly Left ByToken and Right BySmart. Draw the list index independently. The separate selection test does exercise both as final alternatives.

**Exceptions, read and counted.**

* `Error(_) => z` in apply_at keeps testing an unchanged zipper. 104/1,129 and 108/1,129 actions rejected, 81 and 80 of those projector actions. A further 47 and 55 successful actions returned equal zippers. Five and six histories never changed. Too wide. Boundary no-ops are tolerable. Unexpected refusals of applicable edits are wrong. Check availability separately and require an effective edit in each counted history.
* `Option.iter(CorpusUtil.typed_seg(...))` skipped 0/18 unfinished inputs alongside 23 edge examples. Unjustified. Fail naming the fixture if it stops loading.
* `Option.iter(CachedSyntax.semantic_source(...))` skipped 0/2,758 random edit states and 72/468 history states. Tolerable for an unparsed buffer or unmatched snapshot. The actual semantic source and completed parse are still checked. Too wide for reuse. Check why a hit is unavailable. History restores semantic pieces and ids, allowing a provisional suffix to disappear. Justified for pending suggestions, subject to checking the visible state separately.
* `without_fresh_ids` replaces only new grout and space ids with one invalid id. Raw results differed in 137/1,379 and 152/1,379 edit states and 50/125 splices. Fresh names are arbitrary, so this is justified for names. It also hides duplicated fresh ids. Require a bijection or uniqueness check. The editor comparison masks none.
* `check_html` strips every span.code-chunk after checking its class and count. Justified for grouping only. Extra styles hiding a whole chunk would pass. Check wrapper attributes and actual text bounds. The two fixed single edits check physical reuse of drawn nodes. Most random checks would accept complete redraw.

## #3560. One frame

I ran AfterLayout (9 tests), CaretReveal (6), CodeScroll (15) and RefractorShift (14, including #3567). The ordering example records reads and writes. Its error example expects all ten reports. Catching client failures is justified isolation there. An unexpected caught error outside that example could still disappear. Fail the stand-in on unanticipated console errors.

* Display separation compared 300/300 histories, 1,540 frames, 7,165 boxes. In 520 frames the chosen change index was outside the list. Line ends and a previous change can still differ. Two solves share the placement algorithm. The extra rectangle test checks clearance independently. The generator deliberately stays away from the border tolerance in every draw and uses integer cells. Too wide for a no-overlap claim. Exercise both sides of the threshold, fractional zoom and disappearing boxes.
* Caret reveal compared 400/400 histories, 2,740 frames. Two requests per frame, last destination and height, checked against projection into the margin band. No actual clipping, native scroll clamping or user interruption.
* Correction compared 200/200 draws, one fixed six-line expression. 33 had the first row and hence no possible drawer above it. The expected height is a sum of maxima using bare Measured positions. No editing of those positions. Page.scrolled_by separately tries four loci times four anchoring cases, a detached probe and two short-page cases.

FakePage.layout supplies the observer entries. RefractorShift.before_render itself reads a baseline. A single observer callback cannot establish one browser layout. Instrument geometry reads, style writes and layout events through paint in a real browser with a narrow window, change a string sample to cards, resize while typing, then switch cells between request and delivery. Check scroll and menu bounds at each paint. I did not run a browser.

## #3563. Stack and reuse

I ran all 24 small-stack tests at Node stack size 500, the Exp group and the relevant evaluator laws. The 1,000-let test checks root reuse and 2,001 entries and frozen ids, with a marshaled copy. It builds the term and statics by hand. The 4,000-number list must parse fast and print twice as written. Neither does a UI paste. LongSegments covers 21 cases including ten sorts, unfinished lines and a rescan count. Most use `ignore` on every result. This is justified only for stack depth. Check conservation of tokens and order too. The long printing test checks length at depths 0 and 30.

* iter_ids compared 1,000/1,000 small expressions, 36 with module-item callbacks. Both use map_term. With patterns the test sorts ids in both arms on all 1,000. Justified if order is immaterial, too wide for an order promise. Duplicates remain visible. No random skip predicate.
* Remembered equality compared 2,000/2,000, 12,335 versions including copies. 71 inputs had a module variant, 108 a changed leading plus. Different representative ids skip pair checks by design for cache use. `Hole | Typ => true` waives the demand for inequality on 4,000 variants. 64 hole and 26 type variants actually compared equal. All still face agreement with the listing comparison. Too wide. Restrict the waiver to replacing an existing hole or an annotation outside the comparison, and check changed leaves independently. The equality modes share recursion.

## #3565. Selection and work

I ran all ten Editing.Selections tests, 12 EvalResult cases, the batching law and 48 PerfBudgets tests.

* Select All compared 1,000/1,000 to unselect, move to start and extend. Nine starting texts, 211 module draws, 193 already selected and 98 inner carets. 610/4,397 preparatory actions rejected, 219 other equal states, 44 histories never changed. `equiv_mod_grout` drops all holes and keeps only id and kind for projectors. 363 and 217 cases respectively had these at top level. Raw selected contents differed in zero cases. Too wide. Compare all pieces including spaces owed, projector data and source ids. Relax only proven fresh ids.
* Caret and deletion ran 1,000/1,000. Of 4,484 history actions 648 failed and 220 others changed nothing. Of 2,000 final states, only 1,055 compared selection deletions, 181 had inner carets, 65 had a projector immediately left. All eight deletion choices are compared when selected. None was rejected there. The `print_g` quotient removes holes and owed spaces on all 1,055. Too wide. Delete a marked range and check the remaining user text and caret directly.
* The nine starts deliberately omit if and case. No targeted deletion of the middle of a closing keyword. The projector check omits Left ByToken and also Left BySmart on all four unselected inner states with a projector to the left. Neither exclusion is justified. Deleting a character must leave an addressable caret. A word action inside the following token should respect the boundary. Repair token escape and preserve the caret through delimiter repair. Separately, Shift+Home and Shift+End at the first and last word need an endpoint law.
* Batched ids compared 500/500 after an edit, 459 with modules and 11,935 entries. The union of singleton calls uses the same visible_ids with empty finished map. Consistently omitting an id or duplicating work could pass. Check pending marks against a direct term walk across multiple deliveries.
* PerfBudgets gave 58 printed budget comparisons and 13 one-line remeasurement checks. Caret and deferred key built zero counted nodes at 100 and 400 bindings with and without all probes. Searching after 20, 80 and 320 unfinished definitions examined exactly those counts. Drawer layout built 100 nodes in 200 runs of one closure value against budget 123. These counts cannot bound arbitrary traversal cost. I read the separate scaling check. SelectAll and Stream are in the let-chain branch. The fitted exponent gets 0.45 slack and too few sizes can escape a fit. Tolerable as regression alarms, too wide for linearity. Count visits at doubling sizes on long flat lists, many lines and shared results too.

## #3567. Values, proofs and steps

I found the live drawer tests in IncrementalLaw, with TailProbe, ProbeSteps, ProofDrawers, ResultLine and ProbeDrawer. I ran those groups.

|Full law|Tried and compared|Limit|
|---|---:|---|
|Resize and reopen|35/35|308 checks including 47 selected and 87 missing-shard states. 15/168 actions rejected, 14 other no-ops. The same computed list goes into both sides. One original theorem id.|
|Tallest drawer|25/25|All had samples. Seven resized, ten open, eight closed with a late resize. Only the first sample per chosen id is eligible.|
|Shared tile or term|8/8|32 views, 24 with steps. One template, probes also injected before conflict resolution.|
|Moving auto probe|6/6|12 views, six with steps. Same move each time.|
|Edit with samples|30/30|One space or zero near the end. No open steps in the edited views.|
|Tail sample|80/80|Requires exactly one sample equal to the result of the same evaluation. No independent read of the mounted value.|
|Step to sample|60/60|107 samples, 47 double sites and 13 single. All replayed. Fuel 80 fails closed.|
|Drag owner|90/100|217 moves. Ten histories only switched modes, pinned or widened. No width assertion. Force at least one move after changes.|

**Exceptions.** Drawn.inspect uses `.below-wrapper:not(.program-value)` in all 99 views. The value consumes no interline gap, so this is justified for gap height only. All 99 lacked the value class. Its own position needs a separate check. A missing drawer and missing reservation can agree. Check existence and the expected source end before reading heights. The proof group checks six examples including one module member. A theorem invoked twice is expected to have one drawer. This is too wide when the goals differ. Show which invocation owns the proof and test different bindings. Two proofs on a line stack into one combined drawer. The maximum is across drawers.

ProbeSteps compares modulo ascriptions after substituting the closure environment on all 107 samples. Justified for the displayed value. It would miss an incorrect displayed type or an error on a site never sampled. Test the displayed type and require the expected call sites separately. The generator starts with closed terminating programs. No timeouts, outstanding runs, deletions or undo in this law. The eight ResultLine examples address status separately. They cannot show dimming, clipping or an old reply arriving at a newly selected page.

## Removing a repair or planting a mistake

I chose ten before testing, built the switches together after pushing the counts and ran each alone. The table names the first failure at 42. I used the requested `-e` and suite or case filters. Here `-e` prints errors, so some groups continued past the first failure. I added `--bail` for subsequent filtered runs. Where a switch removes the substance of a repair I count that as its removal. These are targeted reversals, not five merge reverts.

|PR|What I switched off or changed|What noticed|
|---|---|---|
|#3559|Reuse a measured chunk across a drawer height change|IncrementalLaw 20, editor rows, even with the edits shrunk away.|
|#3559|Reuse the drawing across a font change|IncrementalLaw 31, presentation HTML.|
|#3560|Compensate after scrolling|AfterLayout 0, order in one pass.|
|#3560|Queue a second request for an already queued client|AfterLayout 0, duplicate event.|
|#3563|Restore recursive concatenation along ordinary paste pieces|Small stack 1, fast parse gave up.|
|#3563|Omit module item callbacks in iter_ids|Exp 5, order against map_term.|
|#3565|Use the old move-to-start then extend|Editing.Selections 2. Selecting back to the start of `fun x -> x` then Select All gave empty text.|
|#3565|Strip top-level grout from the selection|Editing.Selections 7, Nonconvex_segment on a later operation. The final comparison can still accept lost holes.|
|#3567|Drop the short-page exception to compensation|RefractorShift 2. Scrolled 25 pixels instead of zero. Keeping the first line visible is justified.|
|#3567|Let a resize overwrite the current step height regardless of sample identity|Survived 61 filtered cases at each of 42, 1 and 7, then the quick haz3ltest run at 42 (12,596 ran, seven skipped by the suite). A late measurement after closing finds no step drawer to corrupt. Switch calls first.|

The ten-switch limit leaves repairs untested in isolation, including the broader parsing and settling changes in #3559, individual geometry clients in #3560, the equality and spacing loops in #3563, result reuse, selection extension and token joining in #3565, and the status, proof and stepping implementations in #3567. I did not use failures already reported for other seeds as evidence against a switch.
