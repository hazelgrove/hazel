# What can pass while editing the wrong program?

## A page for the maintainer

* **#3589, real fault.** In `fun ab -> 0`, select just b from left to right, then rename ab to x. The new text is `fun x -> 0` but the anchor is still *inside* x. A one-letter token has no such position. The tests checked the moving end alone. Both ends must remain valid. I reproduced this without a switch.
* **#3596.** In `let x0 = 0 in module M = {let inside = 0} in let x2 = 0 in 0`, fold M, choose x0 and M, then press J. The order should be x2, x0, M. A change that tries to put them after the second chosen row, then says “A row cannot move inside itself”, passed three seeds and the whole quick suite. The original group law tried K alone.
* **#3595, #3596 and the join.** A row command that always says no can pass the original mixed law. In the mixed histories, moving into a module changed the text twice in 40 attempts. Across all five row commands 143 of 229 attempts (62%) were refused. Both slides run the very same command. Two refusals agree, including two wrong refusals. Try moving `a` into `M` in `let a = 1 in module M = {} in 0`. Require the member under M by its old id, then try to move M into itself and require the particular reason. Draw legal destinations on purpose.
* **#3589.** In `let a = 1 in let b = 2 in a`, change b to a. “Not a name” would pass the random law, as would a refusal to change b to a in the safe variant ending in b. The test knows that a occurs somewhere. It does not know which use will change hands. Replacing the capture message with “Renaming this definition would cause an error” survived all three seeds. Even on success the same values, errors and a trip back cannot tell two equal-valued bindings apart. Require the precise set of edited sites, and the precise reason on refusal.
* **#3580, #3581 and the join.** In `let x = 1 in let y = 2 in y`, select x's cell, replace it and press Delete before redraw. The original one-frame generator never tried Delete. It compared the final position with a series of fresh frames, so two lost selections can agree. The separate whole-editor key law stopped before comparing even one key in 14 of 80 histories. Of 33 keys it skipped at the edge, 22 were edits. The mixed law checked visible pieces on 401 of 1,058 steps, excluding all random row edits. Check surviving pieces after those edits too, and read what the panes actually display.
* **#3595.** In a module with `let a = (1` followed by `let b = 2 # keep #`, writing the missing closer can be reasonable. Losing the comment is wrong. On every even draw the original return trip compared parse and row descriptions alone. Check the original comments and untouched lines even then. Letting a moved line adopt its neighbour's indentation is a defensible design choice. Letting it adopt *any* indentation without checking which column it landed in is too wide.
* **#3575.** Treating every nested sequence as an expression lost the second row in `0;0` recovered inside a module head. It survived even the suggested seed 73. I constructed this state from pieces. I did not find keystrokes to reach it. Rebuilding the same outline cannot detect a row both builds omit. Require a row for each written member, including the last.
* **#3579.** Rejoining a selection cannot detect two cuts that both swallow the wrong items. The parser and a caret placed by absolute coordinates supply useful independent answers only for parts of these promises. Measure the rows, destinations and selection span against the original source.

## What I counted in the original tests

I read the seven drafts and the editor join `bc89887742`. At `198fbce968` over `f3b6806d21`, editing through cells, outline or F2 should give the same program as the corresponding whole edit, preserve live views, keep moves reversible except for the moved indentation and either rename exactly one binding and its uses or explain why it cannot.

For that promise I would require five observations.

1. Read all the written text. Check row order, nesting, owner and jump both ways, including negative checks outside a module. Assign each real diagnostic and test result once, also while results are stale.
2. Deliver the same keys to an independently positioned whole editor. At every prefix compare program, active location, both selection ends, column goal, probes and untouched ids. Compare rejection before accepting an unchanged state.
3. Check the contents of the panes actually drawn against the original surviving pieces. Repeat across a frame boundary, recut, zoom, undo, redo and reload.
4. Derive the expected row permutation, comments and indentation from the written lines. Check it after the forward move before checking inverse, copy and undo. Compare parser results after reload.
5. Generate lexical scope with known declarations and references. Check the exact spelling changes, binding edges, type and evaluation, or require the specific conflict with no edit. Neither a round trip alone nor agreement between two users of one command implies these observations.

I read the drafts, the laws and their generators. I added temporary counters at the decisions in the tests, ran the named groups on Node with QCheck seed 42 and counted the **slow** half of each law separately from its quick prefix. A draw means one generated case, often a history. A step is one action after expansion. A comparison includes equal unchanged states. The figures below distinguish those where possible. No extrapolation from the supplied result of 14,242 tests or from seeds 1 and 7. I left the reported failures on those seeds to their readers. No browser run. Suggested examples are reasoning examples unless marked tried.

For the measurements at seed 42 the named groups ran 196 tests, quick and slow together. No QCheck assumption discarded any draw. I ran Cell stack alone and the other six groups together. The short run is a small prefix, often just one draw. In particular it misses the lost inner caret, invisible pasted member and whitespace damage shown below. Where the roots run separately they use correlated inputs. Doubling a count across roots does not double the variety of programs.

`Test_RoundtripFuzz.apply_at` returns the original zipper on **every** action error. That is justified for checking invariants of the remaining state, too wide as evidence an edit worked. Count accepted edits separately and require the appropriate rejection on impossible actions. Where an action was accepted, it could still leave the state unchanged.

## #3575 — outline, jumps and marks

Counts are expression then module root when paired. I read `OutlineHarness.check_locations`. It takes the parser's definitions, removes ordering guesses by walking completed source ids, and checks each jump reaches an actual neighbour and marks the row. The retained-outline law invokes this very check at its end. Its separate contribution is the comparison at each edit with fresh rows, paths (including vanished ids) and rebuilt spans. The caches and fresh path still share the parser and row builder. A consistently wrong parent or label can satisfy both flat lists. Compare ancestry and name against the declaration in the parsed tree. A click is checked with the jumped id already supplied. Track the unassisted caret too.

* Outline retained 200/200 at each root, 105 generated and 95 from eight starts. All 1,522 steps per root compared, including 89 rejected each (65/64 projector refusals). 769/642 resulting states had missing shards. Three final states per root had no rows to jump to. The final rows included only two use directives each.
* EntryPath locations ran 500/500 at each root. Four per root had no jump. 262/186 draws showed a module, 16/16 a function, 17/17 a use directive, 267/267 a test. `arb_program` uses size 10, fuel 2 and six shapes including module wrappers of depth 1–3. `Statement | Result => List.find(r.owned,...)` omitted 518/32 unmatched rows from the parsed-id lists, still checked their jumps. A final result need not be a declaration. Exempting arbitrary extra statements too is too wide. Account for every statement with a source range and demand the right kind.
* Error counts ran 240/240 per root, 8/13 with no original error. Each also tried a foreign id and an unfinished head. `~default=folded` made the per-row expected number the actual one on 1,935/10,892 and 1,195/9,483 visits, including repeated visits per injected error. Folded versus open and total still checked. Too wide for attribution among neighbours. Use a parsed extent for statements, or check actual marked pieces against their containing ranges.
* Signs ran 100/100 at each root, 786 editions each with 1,417/1,424 pending observations. 25/27 of 686 attempted edits failed. Quick checks only two actions after the initial edition. Retention is judged by physical row identity, so a stale row shared by mistake can bring along its stale mark. The separate cold-row comparison belongs on the same history.

## #3579 — cells

I read `Test_Program`. Piece coverage and full zipper equality are separate checks. The same join check is repeated by partition, selecting and every editing prefix. Editing checks the whole input exactly, runs the callback once and checks its result after recutting. This avoids unrelated fresh ids. It cannot detect an error in that callback or a local key that never reaches it. Elsewhere independently places the whole caret at column 10 but compares only text after one digit. Vary the site and compare selection, caret and surviving ids too.

* Partition ran 120/120 on two ways of deleting delimiters. Of 240 joins, 147 had missing shards and 157 had multiple cells. Selection ran 300/300 (155/145), only growing left. Eight empty selections. `[_] => true` skipped the reach test 213 times (71%). 77 joined two, nine joined three and one joined four. Even a singleton should contain all selected pieces. Check both directions of containment using preselection ranges.
* Editing ran 300/300 (147/153), 2,615 checks including initial states, 2,243 with multiple cells, 1,254 with missing shards across 187 draws. 117/2,315 attempted actions failed (83 project, 11 select, eight put down, six destruct, five accept, four move). 228 selection actions, 196 inputs with a selection, 63 character Backspaces, 33 Deletes, 39 Cuts, 58 pastes, 1,275 inserts. The outside-text test ran 1,463 times in 267 draws. Of 852 exclusions, 847 were other operations including selection and five were direct edits without a local range. Justified for crossing a cell edge, whole-term operations and moves. Still require the actual changed range to match the whole editor. The printer suppresses holes by design, so this assertion cannot detect losing one. A fixed boundary test places a manual probe and checks all copies. In a separate replay at 42 I counted 88 probe actions in 77 histories. Those are attempted toggles, not evidence that the target survived later edits.
* Elsewhere ran 100/100 (56/44), all 300 primitive actions succeeded. Every case uses the same one-digit value with one to nine earlier definitions.

## #3580 — open editors

* Reversal reached all 30 draws, each the same two lets ending in y with two random digits. One Backspace and one n followed by Right. No reverse-direction repair, module or selection. It checks text, ids and the handoff.
* Current-copy keys reached 353 comparisons in 66/80 histories. Of 479 expanded keys, 33 hit the edge condition (changed active id or no active cell) on the whole side and 93 more were never sent, leaving 26% unchecked. Six caught `Cant_destruct` across both sides in three histories. The sent keys included 21 Backspaces and 17 Deletes. In a second count of this law at 42, the 33 edge keys broke down as ten Down, one Right, one Backspace, four Delete and 17 insertions (five x, four 1, three n, two +, two spaces and one opening parenthesis). Only the first row is opened. Half the generator's integer choices use the same multiline function. A quarter force Down, 1, Down. No modifiers.
* `if (!edge)` is justified for navigation to another open cell, which can skip closed cells. Too wide for typing, deletion or replacing a head. A changed id can mean an edit succeeded. Compare text first for those keys and check the new owner separately. `Action.Failure.Exception(_) => m` is too wide. A key impossible on **both** sides can leave the editor in place. Compare failures as results, then require that only a genuinely empty range can excuse deletion.

## #3581 — zoom and the join

* Within ran on 150 carets up to 24 tokens from the end. Only 38 reached any module (40 put-backs). 112/150 (75%) passed the empty loop. No negative assertion outside. Draw a brace and an inside point first, then draw a point outside and require no cut.
* Zoom entered 99/100. A second count at 42 found 52 expression roots and 48 module roots, 55 nested and 56 with a signature. The six residues drew 25 empty bodies, 17 forced left deletions, 13 forced right deletions, 14 Select All scripts and 31 other corpus cases. One missing body passed on `n mod 6 >= 3`. Tolerable if an unfinished member took the brace, too wide without measuring that fact. A missing zoom button on a complete module would pass here. Check the implementation's written brace independently, including with signatures.
* Zoom compared 309 actions in 98 histories. Of these, 39 were checked for no change at the hidden edge, 270 against the whole editor in 64 histories. 261 changed text. Across 322 actions inside there were 40 Backspaces, 20 Deletes, eight Cuts, 13 pastes, 222 inserts, six other actions and 13 Select All. Select All skipped the direct comparison but still checked scope. Five actions after escape in two histories did nothing in the fold. The second count found 165 actions filtered before the fold in 53 histories, leaving one empty list. The 39 blocks were 20 left and 18 right character deletions and one right token deletion. Restricting the comparison to text edits is justified for this question, but leaves selection followed by typing almost entirely to a script. No caught action failure. Blocking a deletion through a hidden brace is justified. Check the exact selected body when selecting all, then continue the comparison in the whole editor after escape. Use the existing measured-brace test for scope. The separate closer law compared all 60 histories at the initial caret and final text, including subsequent typing. It does not compare the intermediate ownership after the closer.
* Keys in one frame ran 200 histories against a new rendering for each key. All compared final text, point, column target and active index. 149 changed text. Eight caught deletion failures across both runs in three draws. One fixed program, three rows, two to five keys plus forced pairs. 75 Backspaces, zero Deletes and 74 Ctrl+A keys. The initial selection depends on the column. Include selection direction and extent in the observation, plus a key that consumes the selection. Program equality alone cannot tell if a later key will go to the wrong place.

### Mixed histories on the joined editors

All 120 compared text, 112 changed it. 436/1,058 steps changed text. 761 began with open panes, 198 in zoom. The pane check actually saw a pane after 839 steps in 103 histories. The visible-id check ran on 401 steps in 91 histories, skipping 62% of steps. The zoom retention loop visited a prior zoom 150 times in 32 histories. 871 prior open ids were still at the relevant level in 96 histories. The source corpus is expression-root only. Three of four residue classes prepend fixed scripts. Redo only occurs in a script. The random part draws one to eight operations. Character edits take their point from the cell side, with no independent selection. No random Delete or Backspace character action. Delete row is a different command. No random probes.

|Row operation|Attempts|Multi-row|Text changed|Same text|
|---|---:|---:|---:|---:|
|Delete|48|19|25|23|
|Duplicate|31|11|15|16|
|Into|40|13|2|38|
|After|81|20|40|41|
|Before|29|10|3|26|

Counted both dispatches and divided the paired totals by two. 286 caught failures in 76 histories, all row failures. Per pair, Result 76, NotSiblings 39, InsideSelection 13, NotModule 8, AlreadyThere 6, Incomplete 1. These sum to all 143 unchanged row pairs. Protecting the result, requiring siblings, avoiding cycles and rejecting a non-module are justified rules. An unchanged placement can be a harmless no-op. Incomplete needs evidence the head cannot be separated. Treating **any** exception of the action failure type as a pass is unjustified in every category. Use the source rows to choose the precondition, require the exact refusal and compare history, focus and selection with before. Also 96 F2 pairs, 64 closed the field on submission, 32 cancelled after refusal. Cancellation hides a wrong reason and even a partial edit common to both sides.

`op < 0 || tag in [0,3,4,5]` limits the visible-piece assertion after open edits. `tag in [1,6,7,8]` skips zoom and open checks, 250 steps. Close (36 draws of tag 2, also used to insert when closed) skips open checks. Explicit navigation can change scope and closing can remove that pane. Too wide for unrelated panes. `visible` re-divides with Program and the stale check compares a slice only as long as the pane. A shortened pane can agree with both. Require the actual displayed union plus just its hidden border pieces, respecting the documented padding. Check moves at the new parent and track surviving pieces separately from new ids on undo.

## #3595 — what comes back

Each entry below is **per root**. The two roots ran identical drawing seeds. There were no discarded cases. The helper fails on any refused edit.

|Law|Reached|What that bought|
|---|---:|---|
|Unfinished binding|25/25|75 operations, three fixed shapes varying a number|
|Conservation|90/90|246 operations, 12 empty modules and 78 nonempty with three edits each|
|Reorder|120/120|69 exact returns, 51 parse and row only, 38 of those changed spelling|
|Out and back|90/90|139 trips, 49 exact uniform, 49 allowing indentation, 41 parse and row only|
|Copy|150/150|A fresh copy of one binder with drawn body, delete and check physical restoration|
|Suffix|60/60|A fixed two-row swap, then pointer equality on the entire edited tail|
|Undo|20/20|60 edits and undos, always the first two of three lets|

* `seed mod 2 == 1 && Option.is_none(adopt_indent)` requires exact spelling and a round trip. `uniform` adds another trip for **every** odd crossing. It excuses zero draws. It suppresses the deeper layout choice and can change which separators are optional. There are only 49 distinct odd seeds, not 98 independent programs. The fixed signature variant overrides the generator on residues 3 and 4. In 139 trips the selected index was 0/1/2/3/4 on 32/39/33/27/8 trips. Only four draws chose the fifth member.
* `adopt_indent = !uniform && seed mod 2 == 1` strips ASCII spaces from the original head line at both ends. All 49 still compare every other line literally, parse, rows and reloadability. Only ten actually changed spelling. The removed slot is gone. Adopting a neighbour is reasonable, stripping arbitrary spaces is too wide. Compute the expected prefix from the destination line before reinsertion. A multiline body needs a corresponding relative shift.
* All 41 even crossings dropped spelling, 33 actually differed. All even samples in both laws had missing shards here. The criterion is parity, so a complete drawing could still get through. A changed written delimiter, moved comment, extra blank or change in an unrelated line may leave the same term and row labels. Too wide. Track original comments by id and exact text on both legs and compare untouched lines. Allow only insertions at gaps identified by completion, or define a move that preserves the written gap. The separate conservation test compares a different population, treats a projector as a single token, skips semicolons, grout and whitespace, and checks the head label only. It cannot supply this comparison.
* Reorder allowed `!Piece.identical(old,moved) && Piece.identical(completed,moved)` 88 times among 562 checked pieces in 36 draws. Justified for the described completion rule. Rebuilding an identical written piece still fails. The semantic comparison uses the editor's completion on both sides. It cannot by itself judge that completion. Undo uses `equiv_mod_grout` all 60 times, justified for regenerated filler, insufficient for focus or open state. The suffix setup ignored 19/487 failed actions at Exp and 20/487 at Mod, still checked every suffix.
* Fresh ids and deletion do not prove a copy contains the original value. Compare the body independently before deleting, including projector contents and comments.

## #3596 — editing the outline

K reached all 150 draws. 27 singletons, 123 groups of two to nine, with 3–12 definitions and a folded module. This compares real mounted row order against the operation resolved for a supplied selection. It bypasses choosing the group with clicks. J, H, L, drop and menu have **zero** random dispatches here. `commands` checks one J with one row. The mixed test sends raw edits. A J that uses the wrong edge of a disjoint selection can pass. Draw the reverse orientation of the K problem and compare the entire row order. Invalid commands should give the same reason by key, menu and drop. A silent key, although documented, fails the explanation promise.

## #3589 — F2

**Tried on the joined code, no switch.** `Test_Editing.parse_zipper("fun a§b¦ -> 0")` places the anchor after a and the focus after b. `Rename(None,"x")` succeeds. The text check passes and `Test_SelectionEdits.caret_fault` accepts the focus. After `Zipper.toggle_focus` the same judge reports “caret after character 1 of `x`”. I used the core action, without opening a browser. At `origin/dev` (`1914ec3d7c`, read with git) the Rename action does not exist. There is no corresponding F2 edit to run there.

`Rename.fix_caret` at `src/haz3lcore/zipper/action/Rename.re:131` checks the focus-side token. It never updates `selection.anchor_caret`. `Settle.around_selection` restores that field. I also read the field route. Opening keeps the zipper, and submission supplies the resolved site to the same command (`CodeEditable.re:347–376`). I did not simulate that route for this selection. The repair belongs in #3589. Apply the same valid-offset rule to the anchor's own piece if it changed, and preserve selection direction. The pre-existing single-caret tests at `test/Test_Rename.re:98` cannot supply an anchor. I reused `Test_Editing.parse_zipper` (line 253), `Zipper.toggle_focus` and `Test_SelectionEdits.caret_fault` (line 33) for the existing definition of a valid token position.

64 fixed Rename cases ran. Ten calls to `refuses` accept any `CantRename(_)`, including both directions of capture. Invalid-name examples separately compare exact errors. Here are the slow RenameLaw counts.

|100 draws each|Refused name present|Refused absent|Success|Same name success|Fresh-name inverse checked|
|---|---:|---:|---:|---:|---:|
|F2 command|11|2|87|25|16|
|Assistant pattern update|12|3|85|19|16|

* Both drew 82 texts containing module, 34 with a projector and 63 containing a question mark, but zero with missing shards at the input. Missing an expression and missing its closing delimiter exercise different recovery rules. `gen_shadowing` draws one to four top-level bindings with shallow terms. Both reuse the same texts. `[] => assume_fail()` discarded zero. It could hide a regression returning no sites for a whole class. Check generated declarations are found before picking one.
* `!is_unused` excuses any error in those 11 and 12 cases. Unjustified. For all 13 command refusals I counted five unknown-receiver warnings, three duplicate members, three capture warnings and two generic new errors. The assistant's 15 comprised four unknown, four duplicates of members, six capture and one duplicate variable.

For unused names I separately counted which strings let a refusal pass in the two slow tests alone at 42. The assistant gave four refusals for absent names here and three in the group run. I did not isolate the cause. I kept the runs separate. The assistant chooses by index into a list built from an id map (`test/Test_AgentTools.re:6086`). Record the chosen site and path as well as the seed and the index.

|Allowed substring|F2|Assistant|Verdict and required evidence|
|---|---:|---:|---|
|a label on a value of unknown type|2|4|Too wide. Require an unresolved receiver and this label. A possible change to dispatch justifies refusal.|
|the module has another member|0|0|Too wide. Identify both declarations and the conflicting name, including duplicate declarations already in the input.|
|a parameter would match a different label|0|0|Too wide. Show which parameter would change its match.|
|types of this module are used|0|0|A brace in the pattern is insufficient. Specify the unsupported annotation and show where the type is used.|
|Cant_derive_local_AST_information|0|0|Unjustified. An internal failure gives no explanation of an impossible rename.|

* No pair of evaluations hit the shared 20,000-step limit. `(None,None) => true` waives the value check only. Too wide in general, count it as unobserved. The evaluator is a distinct judge of value. Statics and the tile walk also help implement Rename itself. The law normalizes both old and new names together for non-fresh successes (71 command, 69 assistant), compares error count alone there and does no inverse. Even absent but noncanonical names (15 and 21 successes) get this weaker treatment. Unjustified where the spelling is unused. Check error sites and exact occurrences before normalization.
* Only the command runs `same_tiles`. It verifies stable ids and sharing of equal records, but any unequal record passes that part. An accidentally changed unrelated token can escape. The generator already tracks a scope in `test/QCheck_Util.re:451`. Carry declaration and use positions alongside the names it emits, then compare text before substituting back. This avoids asking the production symbol lookup which occurrences should have changed.

## Which mistakes the tests actually stopped

Tried ten mutually exclusive changes selected by environment in one compiled bundle. The priorities were the edges the drafts or join repaired and the two asymmetric commands. Each first run used only the named affected groups at seed 42. The table gives the first failure. The local Alcotest uses `-e` for show-errors. The first Cell stack jobs continued after failure. I enabled its actual stop flag, `ALCOTEST_BAIL`, for the rest. Only the three survivors went on to the same groups at 73 and 113. All three survived both follow-ups and separate whole quick runs of 12,596 tests each at seed 42.

|PR|Single change|What noticed it at 42|
|---|---|---|
|#3575|Undo the nested Mod root choice of c3e3ed9b8a|Survived Outline and EntryPath, even the draft's seed 73 later|
|#3575|Treat a failed run like an incomplete one, retaining stale signs|EntryPath 16, signs at Exp, quick. After a failed run on `test true end; test false end; let x = missing in ¿`|
|#3579|Assign an inner caret to the left at a cut|Program cells 7, editing slow. Draw `(false,(0,0,[179699]))`, after starting a comment at `a + b;##`|
|#3580 and join|Follow survivors only, losing the added-id part of 9e67ac8138|Cell stack 11, mixed slow. Paste `let q = 7 in` on the new line after b. Text agreed but q was hidden|
|#3581|Guard only the left hidden brace|Cell stack 5, fixed Delete at the end of `module M = {let x = 1} in M.x`|
|#3581 and join|Send keys to the pane drawn before the handoff|Cell stack 7, fixed Down then Backspace. The random quick and slow frame tests failed too|
|#3595|Keep a slot's indentation on an attached blank|EntryEdit 13, reorder slow, draw 585621. Two spaces on an empty line|
|#3595|Omit the sequence parentheses from b2fc5c8933|EntryEdit 6, fixed open middle. `print("a"); 2` became separate members|
|#3596|Look below the first chosen row instead of the last on J|Survived EntryPath|
|#3589|Return the generic new-error text when an outer use would be captured|Survived Rename and AgentTools.RenameLaw|

I selected reversals within the ten-switch cap. I did not undo the comment-close, paste, scrolling, persistence, clipboard, cross-exercise or assistant changes individually. I reversed the saved patches, including the measurement code. I checked the diff against the starting commit. Only this report and tests remain.

## Which stronger checks I tried

These results are for the tests on this branch. The counts above describe the starting tests. All the examples below were runs on Node. The changes use existing observations so there is no second implementation of a cut, a parse, a binding search or a caret.

### #3575 · Every recovered statement has its own row · `da4e4398a4`

I compared the ordered ids of the written statements with the child rows, checked their kind and called `OutlineHarness.check_locations` (`test/OutlineHarness.re:150`). The root change failed the quick law at 42, shrinking to `(0, [], 0)`. The original editor passed all 24 slow draws. I kept a first and a last number compulsory because my first generator shrank below two statements.

This is the one new law over 30 lines. `test/QCheck_Util.re:357,415` already generates a module with statements. Neither it nor the edit histories in `test/Test_OutlinePaths.re:274` directly put raw members in the **name slot** of a module binding. I used `test/CorpusUtil.re:60` to read two to six numbers separated by semicolons at module root, and `src/haz3lcore/tiles/Piece.re:175` to put them there, with a following 0. This isolates a recovery rule. I also tried the earlier six starts at 73, 120 candidate texts and six actions at 25 positions in each of four short programs with and without the change. Only the constructed pieces distinguished the two settings. The diagnostic search ignored exceptions and could treat a rejected edit as no change. This is evidence about the representation, with no proof the current editor can produce it.

### #3580, #3581 and the join · Compare each key before redraw · `089440a286`

I extended `one_frame` in `test/Test_CellStack.re` with Delete and checked both histories after each key. I used the existing `site` (line 48), active pane and `Zipper.selection_anchor_point` (`src/haz3lcore/zipper/Zipper.re:1448`) with the editor's own measured source. Using the test printer first raised a lookup error at `(0,0,[10,1])`. It unselects and clears buffers before measuring (`Printer.re:121`). I dropped that observation because a selection id can then be absent. This was a test setup problem.

All 200 histories passed at each of 42, 73 and 113. A separate count at 42 saw 73 Deletes in 62 histories, 69 Backspaces in 57, and 60 Ctrl+A in 54. With the stale pane change at 42, End, Right, Ctrl+A left identical text and selected different rows, with anchors at (0,0) and (1,0). The new check reports key 3. The old tests also detected that change. Only the `Cant_destruct` exception is now caught here. This still allows a wrong failure that has the same resulting position and text.

### #3595 · Returning members keep content and adopt a specific column · `7b361cfbc2`

I reused the existing `content` walk in `test/Test_EntryEdit.re:321` on **all** returns, comparing ids and token or comment text in order. The new `back` checks term and rows every time. It uses actual missing shards to decide whether to require exact spelling and reloadability. For complete single-line members it measures the original column of the next sibling, or the previous sibling at the end. It substitutes only that many spaces on the moved line. Uniform crossings still require the original spelling. This removes the arbitrary-column allowance.

At 42 and 73 all 120 reorders and 90 crossing draws passed at each root. I retried the blank-line change at 42. It still failed on 585621, already caught before. I did not plant an eleventh change to isolate the new check. With missing shards, untouched whitespace and semicolons can still change undetected. The content walk sees a projector's id alone and only the first label of a tile. A completely exception-free spelling law needs a decision on whether a move may commit completion. If yes, specify the allowed inserted shards by position before the move and preserve every other byte, including empty lines.

### #3596 · J and K move the selected siblings as a block · `2711ff7cfe`

I extended `move_up` (`test/Test_EntryPath.re:1243` before the change). Keep its mounted rows and folded module. Read them backwards for J, leaving the final result fixed. Remove the selected ids from that list and insert them one place earlier as a block. Compare the full resulting order and the result id. With the wrong edge of the selection the quick check at 42 shrank to `(0,102)`, refusing the move as a cycle. The unchanged command passed both directions on all 150 draws, 300 moves. Clicks and drag selection still need their own check.

### #3595, #3596 and the join · Compare refusals as well as text · `3c2b713996`

Row dispatch now catches only `Entry_edit_failure(why)`. It requires two successes or two equal reasons, using `EntryEdit.equal_refusal`. I reused `QuickAndSlow.aim` (`test/QuickAndSlow.re:28`) to require at least one acceptance in the slow run and count both outcomes. At 42 all 120 histories passed with 86 accepted and 143 refused. The lost pasted q still failed. This rules out rejecting every row edit. Rejecting every Into could still pass. The generic catch for other actions, the visible-piece exclusions and the shared choice of destination remain.

### #3589 · Explain capture and keep the anchor valid · `883f67c211`, `1220d43d86`

I extended the existing `refuses` helper in `test/Test_Rename.re:26` with an optional exact reason for the two directions of capture. My paired check at 42 caught the generic-error change on the outer use. The final separate checks 37 and 38 pass without it. Eight other calls still allow any rename error. These two examples do not supply the missing independently generated sets of uses.

The separate endpoint regression, Rename 64, fails on the joined editor as described above. Keep it with the anchor repair. It checks a forward partial selection and catches an invalid position. A selection silently collapsed to a valid caret could still pass. I did not change the editor or mark the failure as expected.

## Verification and limits

I picked the ten changes before the first run and pushed the counts in `9ff793e851` before planting them. Each run used a single switch. I limited execution to two concurrent tests and compiled on four cores under this worker's 6 GB limit. The survivor runs used the original tests. On each of 42, 73 and 113 this meant 40 tests for the missing statement, 30 for J and 68 for the wrong rename explanation. A quick failure in a new check at the same seed shows the difference that the stronger check made.

With the editor restored, `@check`, `make fmt`, `make ci-check` and all 64 `make ci-test-perf` cases passed. In the final two quick shards, 6,291 passed in one and 6,306 of 6,307 in the other. The sole failure was the new Rename 64. To repeat it without sharding, use `QCHECK_SEED=42 HAZEL_TEST_SHARDS=1 bash test/run_node.sh test '^Rename$' 64` after building `test/haz3ltest.bc.js`. I did not run the whole slow suite. After the last diagnostic counts I reversed that patch and rebuilt the checked-in tests.

For the quick budget, the two new quick cases used about 0.011 CPU seconds together. The eleven added or changed quick cases used 1.244 CPU seconds in total, with at most 0.383 for any one. The nine they extend used 1.155 to 1.173 across the earlier survivor runs. Allow roughly 0.08 seconds extra in total. These are `SuiteRunner.re:15` processor counts from different runs and shard layouts, only a budget estimate.
