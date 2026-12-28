# Where the tests let the page go wrong

* **#3560 loses part of the scroll correction.** Put the caret at `y` in the two lines below. A drawer under `x` grows one row twice before the browser delivers layout. The test page scrolls one row. It owes two. I got 25 pixels here and 50 on dev. This is a regression on the stand-in. Keep the last painted position until the browser delivers layout. I have not established which browser updates can produce this order.

  ```hazel
  x+
  y
  ```

* **#3565 word Backspace can remove a fold.** In `^^fold(t)&¦&` with the caret between the ampersands, word Backspace gives `t&&`. I saw it here and on dev. The fold is outside the token. Excluding this action and smart Backspace from the law is unjustified. In `case x end`, excluding deletion of the middle letter of `end` hides a repair. The same applies to `then` and `else`.
* **#3565 never measures the work of removing streamed results.** The scaling check counts one block for 4, 8, 16, 32 and 64 bindings. It leaves out a required argument, then throws away the function it got back. With the call completed the last doubling costs 40,195 then 92,535 blocks. The limit accepts that growth.
* **#3567 has no test for a late measurement from another call.** For `let f = fun x -> x in (f(1), f(2))`, open steps for the first call, switch to the second, then deliver the first measurement. I planted a fault that accepts it. Three seeds and the whole quick run let it through. A test that switches calls caught it immediately. Of 99 original random view inspections, zero saw a program value. Of 30 after a key, zero had steps open.
* **#3559 and #3565 never draw two deletion keys in edit histories.** Word Backspace and smart Delete were drawn zero times in 2,258 actions. More seeds cannot reach them. The Select All comparison erases holes even in `let a =` and ignores the contents of `^^fold(t)`. In `1 + 23`, select the 2. The deletion law compares eight keys. All eight could agree on the wrong text.
* **#3560 and #3567 have no test counting layouts or observing paint.** A synchronous read in the middle of a render can get the expected coordinates. A browser must check the first painted position, especially on resize or a change of editor.
* **#3563 and #3565 do not establish the bounds in the promise.** Returning an empty segment instead of remolding 12,500 pieces meets a no-overflow assertion. The long reuse case evaluates the identical chain twice. It never changes the last 0 to 1. The growth check for Select All uses only let chains and allows an exponent up to 1.45. It never tries the advertised list with a number per line.

## What would establish the promise

After each edit Hazel should show the same program, positions, values, steps and proofs as a fresh page, keep the intended point still through one ordered layout pass, reuse unaffected work and handle long selections and results in linear work within the browser stack.

Require independent checks in sequence. Check the actual edit against the requested range. Read and draw the resulting pieces whole and compare every lookup and displayed node. Check the drawer contents and their target lines against the evaluation and source. Check the first painted frame against the previous one. Count work on the same transitions as size doubles and require the same answers with a small stack. Equality at the end of one stage says nothing about whether it got the right input.

I read the descriptions and tests on 198fbce968. I ran the groups below at QCheck seed 42 with temporary counters, then removed them. Counts refer to the original full law, excluding its quick prefix. All listed full draws ran with zero QCheck discards. A rejected action, an empty comparison and an ignored field are counted separately. The given 14,242-test result is the coordinator's. I did not run that suite. I pushed the first reading before planting any mistakes.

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
|Stray closer|30/30 each root|Three closers times four effective keys each, 360 checks per root. Counts items read and fallback. Redrawing all chunks could pass.|
|Late statics and history|36/36|468 states, 108 selected, zero manual probes. Three undo/redo pairs in one fixed order per draw.|
|Long definitions and nested edits|12/12 and 5/5|One draw per shape with 160 lines or locals. Three edits in each long definition. A single random position per family cannot establish both edges. The nested replacement selects twice and checks only one local number for disappearance and return.|

I counted 1,129 actions per root in the first two laws. Both had 62 successful character Backspaces, 35 character Deletes, 27 token Deletes, 56 pastes and 79 probe actions. The history generator picks 1–8 actions and starts 0–24 tokens back. In Test_RoundtripFuzz.wide_action_of, the bulk branch takes k modulo 4 equal to 3 before the deletion list sees k modulo 8 equal to 3 or 7. Those are exactly Left ByToken and Right BySmart. Draw the list index independently. The separate selection test does exercise both as final alternatives.

**Exceptions, read and counted.** I would first remove the exceptions by comparing exactly where the operation can preserve identity, setting up required actions explicitly, and separating a check on cost from one on output. The remaining comparisons need to say precisely which differences a user cannot observe.

* `Error(_) => z` in apply_at keeps testing an unchanged zipper. 104/1,129 and 108/1,129 actions rejected, 81 and 80 of those projector actions. A further 47 and 55 successful actions returned equal zippers. Five and six histories never changed. Too wide. Boundary no-ops are tolerable. Unexpected refusals of applicable edits are wrong. Check availability separately and require an effective edit in each counted history.
* `Option.iter(CorpusUtil.typed_seg(...))` skipped 0/18 unfinished inputs alongside 23 edge examples. Unjustified. Fail naming the fixture if it stops loading.
* `Option.iter(CachedSyntax.semantic_source(...))` skipped 0/2,758 random edit states and 72/468 history states. Tolerable for an unparsed buffer or unmatched snapshot. The actual semantic source and completed parse are still checked. Too wide for reuse. Check why a hit is unavailable. History restores semantic pieces and ids, allowing a provisional suffix to disappear. Justified for pending suggestions, subject to checking the visible state separately.
* `without_fresh_ids` replaces only new grout and space ids with one invalid id. Raw results differed in 137/1,379 and 152/1,379 edit states and 50/125 splices. Fresh names are arbitrary, so this is justified for names. It also hides duplicated fresh ids. Require a bijection or uniqueness check. The editor comparison masks none.
* `check_html` strips every span.code-chunk after checking its class and count. Justified for grouping only. Extra styles hiding a whole chunk would pass. Check wrapper attributes and actual text bounds. In layout_agrees, `(_, _) => true` compares the key sets alone for chunk_of_id. Justified because partition boundaries may differ and it checks both position lookups for every key, plus the shape of every row. A wrong chunk association with equal public lookups can still hurt reuse. The two fixed single edits check physical reuse of drawn nodes. Most random checks would accept complete redraw.

In draw_edits, `Select(_) => ()` skips the changed-program check for the two selections of the nested replacement. Justified because selecting should preserve the program. Require the intended range to be selected as well. The first snapshot in after_edits is checked under `Option.iter(first^, ...)`. I counted an initial observation for all 500 histories. A future failure to observe the start would make the check vacuous. Require a saved snapshot. The warm layout comparison always supplies the same shape and row maps to both sides. In the 2,758 edit states there is no independent check that the maps themselves are the right ones.

I enumerated the 150,000 encodings that reach the ordinary edit list out of 1,000,001 possible integers. Six slots occurred 25,000 times each and two never occurred. Taking the index from the remaining bits gives 18,750 each. Commit 91e45d5bbb changes the existing generator in Test_RoundtripFuzz.re:116 so its other users receive those actions too. With the new mapping I ran 250 histories per root and 35 live drawer histories at each of 42, 7 and 1. All agreed. Both 600-case settling laws also passed at 42. d9b8bb28f1 requires the 18 unfinished fixtures to load, with the program name on failure. I ran that case with all 18 and the 23 edge examples.

## #3560. One frame

I ran AfterLayout (9 tests), CaretReveal (6), CodeScroll (15) and RefractorShift (14, including #3567). The ordering example records reads and writes. Its error example expects all ten reports. Catching client failures is justified isolation there. An unexpected caught error outside that example could still disappear. Fail the stand-in on unanticipated console errors.

* Display separation compared 300/300 histories, 1,540 frames, 7,165 boxes. In 520 frames the chosen change index was outside the list. Line ends and a previous change can still differ. Two solves share the placement algorithm. The extra rectangle test checks clearance independently. The generator deliberately stays away from the border tolerance in every draw and uses integer cells. Too wide for a no-overlap claim. Exercise both sides of the threshold, fractional zoom and disappearing boxes.
* Caret reveal compared 400/400 histories, 2,740 frames. Two requests per frame, last destination and height, checked against projection into the margin band. No actual clipping, native scroll clamping or user interruption.
* Correction compared 200/200 draws, one fixed six-line expression. 33 had the first row and hence no possible drawer above it. The expected height is a sum of maxima using bare Measured positions. No editing of those positions. Page.scrolled_by separately tries four loci times four anchoring cases, a detached probe and two short-page cases.

FakePage.layout supplies the observer entries. RefractorShift.before_render itself reads a baseline. A single observer callback cannot establish one browser layout. Instrument geometry reads, style writes and layout events through paint in a real browser with a narrow window, change a string sample to cards, resize while typing, then switch cells between request and delivery. Check scroll and menu bounds at each paint. I did not run a browser. AfterLayout.rei explicitly allows a second layout after Place. One ordered pass and one layout are different claims.

**Two renders, tried.** I extended Page.scrolled_by (Test_RefractorShift.re:162) with an intermediate render, keeping its measured rows, scroll model and fake page. On the stand-in page, scroll down 300 pixels and put the caret on the second line. With browser anchoring off, change the drawer on the first line from 10 to 11 to 12 rows before layout. I first used the six-line fixture and then `x+\ny`. Both gave 25 pixels for 50 expected. On origin/dev 1914ec3d7c I ran the two-line example using its Page helper without resetting scroll between renders. It compensated each render synchronously and got 50. In src/web/RefractorShift.re:151–210 each update replaces the queued correction and advances prev. The second update sees 11 as its baseline although only 10 has been painted. Keep the first anchor and row map until delivery, use the latest geometry, and cancel on editor change or detach. The test in f35397fc25 fails on this line. This tests the public render and layout order. Real browser reachability is open.

## #3563. Stack and reuse

I ran all 24 small-stack tests at Node stack size 500, the Exp group and the relevant evaluator laws. The 1,000-let test checks root reuse and 2,001 entries and frozen ids, with a marshaled copy. It builds the term and statics by hand. The 4,000-number list must parse fast and print twice as written. Neither does a UI paste. LongSegments covers 21 cases including ten sorts, unfinished lines and a rescan count. Most use `ignore` on every result. This is justified only for stack depth. Check conservation of tokens and order too. The long printing test checks length at depths 0 and 30.

* iter_ids compared 1,000/1,000 small expressions, 36 with module-item callbacks. Both use map_term. With patterns the test sorts ids in both arms on all 1,000. Justified if order is immaterial, too wide for an order promise. Duplicates remain visible. No random skip predicate.
* Remembered equality compared 2,000/2,000, 12,335 versions including copies. 71 inputs had a module variant, 108 a changed leading plus. Different representative ids skip pair checks by design for cache use. `Hole | Typ => true` waives the demand for inequality on 4,000 variants. 64 hole and 26 type variants actually compared equal. All still face agreement with the listing comparison. Too wide. Restrict the waiver to replacing an existing hole or an annotation outside the comparison, and check changed leaves independently. The equality modes share recursion.

**Comparing to the very end, tried.** In 3ec51c5af2 I used the same Fn.apply_n_times construction as Test_SmallStack.chain (Test_SmallStack.re:14). Compare two fresh copies of `1; 1; …; 0` with 1,000 semicolons by Equality.syntactic.exp. Require equality and then inequality when only the final 0 becomes 1. This tests the loop for sequences separately from the loop for let bodies. I ran this comparison alone on dev 1914ec3d7c. It overflowed at Node stack size 500 and passed at 8192. On the joined branch all 25 small-stack cases passed at 500. I did not locate the shortest overflowing chain. Long mixed chains of type, use, theorem and filter bodies still need the same check.

## #3565. Selection and work

I ran all ten Editing.Selections tests, 12 EvalResult cases, the batching law and 48 PerfBudgets tests.

* Select All compared 1,000/1,000 to unselect, move to start and extend. Nine starting texts, 211 module draws, 193 already selected and 98 inner carets. 610/4,397 preparatory actions rejected, 219 other equal states, 44 histories never changed. `equiv_mod_grout` drops all holes and keeps only id and kind for projectors. 363 and 217 cases respectively had these at top level. Raw selected contents differed in zero cases. Too wide. Compare all pieces including spaces owed, projector data and source ids. Relax only proven fresh ids.
* Caret and deletion ran 1,000/1,000. Of 4,484 history actions 648 failed and 220 others changed nothing. I counted 2,837 refusals in 39,248 action attempts including the extra selection and repeated probes of the final states. Returning the old state hides these refusals. Of 2,000 final states, only 1,055 compared selection deletions, 181 had inner carets, 65 had a projector immediately left. All eight deletion choices are compared when selected. None was rejected there. The `print_g` quotient removes holes and owed spaces on all 1,055. Too wide. Delete a marked range and check the remaining user text and caret directly.
* The nine starts deliberately omit if and case. No targeted deletion of the middle of a closing keyword. The projector check omits Left ByToken and also Left BySmart on all four unselected inner states with a projector to the left. Neither exclusion is justified. Deleting a character must leave an addressable caret. A word action inside the following token should respect the boundary. Repair token escape and preserve the caret through delimiter repair. Separately, Shift+Home and Shift+End at the first and last word need an endpoint law.
* Batched ids compared 500/500 after an edit, 459 with modules and 11,935 entries. The union of singleton calls uses the same visible_ids with empty finished map. Consistently omitting an id or duplicating work could pass. Test_PendingCode.re:62–111 already walks the terms of finished entries across multiple deliveries. I read that independent check. It covers marks with a place on the page and does not measure the work of clearing them.
* PerfBudgets gave 58 printed budget comparisons and 13 one-line remeasurement checks. Caret and deferred key built zero counted nodes at 100 and 400 bindings with and without all probes. Searching after 20, 80 and 320 unfinished definitions examined exactly those counts. Drawer layout built 100 nodes in 200 runs of one closure value against budget 123. These counts cannot bound arbitrary traversal cost. I read and ran the separate scaling check. SelectAll and Stream are in the let-chain branch. The fitted exponent gets 0.45 slack and too few sizes can escape a fit. Tolerable as regression alarms, too wide for linearity. Count visits at doubling sizes on long flat lists, many lines and shared results too.

**A benchmark that did no work, tried.** The #3565 merge already calls EvalWorklist.remove_streamed_ids without `~finished` and ignores its result. The generated JavaScript calls the block counter twice in succession with no work between. This is a fault in the test. Dev has the required argument on the function and no such measurement. When I required the result to be an empty map, `@check` on the joined branch said it was a function from `finished` to a map. In 4b4ee5b5fe I supplied IncrEval.empty_outbox for the earlier deliveries and checked that one complete delivery clears a nonempty worklist, as in Test_PendingCode.all_finish_law (Test_PendingCode.re:113). The check runs outside the count. A missing call cannot type-check now.

|Let bindings|4|8|16|32|64|
|---|---:|---:|---:|---:|---:|
|Select All in the original survey|1,650|2,921|5,627|11,193|22,004|
|Mark pending|4,577|9,751|20,434|42,899|92,731|
|Local moves|2,303|4,603|9,203|18,403|36,803|
|Remove a batch as submitted|1|1|1|1|1|
|Remove a batch with the call completed|4,079|8,592|18,449|40,195|92,535|

These are V8 block counts from the let chain in bench/scaling/families.re:561. Stream fits 1.27 over the last three sizes. This does not settle the asymptotic cost. I would count how many times each entry is visited across deliveries too. The local move loop repeats one step from the same state. It cannot reveal a costly move at the far boundary. The fitting rule treats growth of at most one percent as zero and needs three points. No fit was missing for these stages. It allows 1.45 even for the edit and unfinished edit stages in every family before any family-specific allowance. Tolerable for the combined pipeline, too wide for #3559's promise of local layout. Check measured and drawn chunks separately from rebuilding the enclosing term. I left the statics and other subjects' allowances to their readers.

**Stricter selection tests, tried.** 794ad3db38 uses Piece.identical (Piece.re:8) instead of a print quotient. It caught stripped holes directly in the existing crossing-delimiter example `{let }y = 1 in y`. The original comparison missed that example. Select All then passed 1,000/1,000 each at 42, 1 and 7 with the wider inputs. 4be6c3fbd4 adds the two missing program shapes and checks deleting the selected n of `case x end`, h of `if x then y else z`, and l of its else. On the joined branch both keys leave the caret after the first surviving letter. The surviving tokens are `ed`, `ten` and `ese` respectively. The same selected Backspaces on dev left the caret inside a missing token in all three. I used Test_Editing.parse_with_caret (Test_Editing.re:242) and perform for setup. The closest check, delete_inside_joined_token in Test_SelectionEdits.re:250, reconstructs a delimiter. This test breaks one, so a successful join cannot stand in for it.

**Fold, tried.** Both branches turn `^^fold(t)&¦&` into `t&&` on Left ByToken. Right ByChar keeps the fold. Destruct.go_local (src/haz3lcore/zipper/action/Destruct.re:258) treats ByToken as immediately after the preceding piece even for an inner caret. Triggers.destruct can then remove the projector. Resolve the inner range before handling projector deletion. The rule is that a word operation within a token must leave the previous display intact.

With the new programs and keys the two 1,000-case laws still passed at 42 until I removed the exception. In f7303930ef I check all six local deletions inside the following token. The full deletion law failed at 42 after 331 tries. After 17 shrink steps the example was `^^fold(t)&&uv`, two token moves left, one character right, then word Backspace. I also made the smaller example above a quick test so that success does not depend on the seed. This checks that the same fold id exists. It would miss corruption inside a surviving fold.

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

**The surviving mistake, tried.** 8d3742c936 uses the existing drawer_calls generator and drawer_sites with Test_TailProbe.evaluate, as in Test_ProbeSteps.calls (Test_ProbeSteps.re:529). That law chooses one id and replays the samples separately. Here the same editor must open both calls in turn. Drawn.show and update already dispatch the real actions. I require distinct calls, verify which one is open and verify that a timely measurement changes the height. A late report must leave the second height alone. With the content guard removed from CachedSyntax.resize the first quick draw at 42 failed on `let f = fun x -> let x = x + 1 in x + 1 in f(8) + f(9)`. The unchanged code passed 20/20 each at 42, 1 and 7. This is a hole in the tests. The implementation rejected the stale report.

**Reading the value back, tried.** In b47672f424 I enabled the tail probe through the existing Drawn.calc, leaving it off by default for the other tests. I used Test_RoundtripFuzz.drawer_calls and Test_TailProbe.evaluate again. Read the text of the one `.below-wrapper.program-value .value` in the virtual view and compare it with a separate evaluation of the same program without probes. All 25/25 passed at each of 42, 7 and 1. Missing, extra and wrong integer values fail. This shares the evaluator and covers neither other result forms nor the row on a real page.

**Dragging, tried.** In 34abf5341b I kept the existing drag generator, drawing zero to seven steps and one final move. All 100/100 at 42 now checked a width. Accepting a history with no move was too wide because the other actions return true without checking the owner. The browser still has to deliver the move to the right element after a redraw.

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


## What remains on the branch

I pushed the first counts in 973a6c260b and the switch results in 1f190f4f89. The later commits keep the stricter tests separate so that a repair can take its own failing example. I removed the counters and the switches. No change to the checker, evaluator or editor remains.

I ran the final quick haz3ltest suite once at seed 42 with two shards. Of 12,608 cases, 12,599 passed, seven were skipped and two failed. The failures are intentional on this survey branch. RefractorShift 3 expects 50 pixels and gets 25. Editing.Selections 10 expects the fold id to remain and loses it. The full deletion law also finds the latter with the exclusion removed. I left the known seed 1 and 7 failures listed in the brief to the other reading.

The five new quick cases used 0.0835 processor seconds in that run, from SuiteRunner's per-case counts. These were 0.0388 for delayed measurement, 0.0180 for the value, 0.0163 for the keyword deletions, 0.0054 for the fold and 0.0050 for two renders. The separate small-stack comparison used 0.0172 processor seconds, measured around that case with Node's cpuUsage. I did not estimate a time difference for changed cases. The scaling tests run separately.
