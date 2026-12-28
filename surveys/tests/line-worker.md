# Where the worker tests can give the wrong answer

## For the maintainer

1. **#3628, #3627. A lost type answer leaves Scratch checking forever.** Type `1` in blank Scratch. Lose only the check, deliver the result and let every deadline pass. I tried it. The page still lacks this program's types. The silent-worker test withholds the whole request. Another sends an explicit failure. Neither loses just one answer. Give the unanswered question its own recovery even after the value arrives.
2. **#3628, #3627. Changing a single captured digit breaks the reply budget.** In `let xs = [1,2] in length(xs)`, put the elements on separate lines. Change the first 1 to 11. I counted 1,420 bytes. With 512 elements the same key cost 138,342 bytes, about half in the type answer and half in the result. The original ceiling measures an unchanged capture. Either patch changed values too or say precisely when the ceiling holds.
3. **#3628. Final text can hide a command on the wrong program.** In `let m = (length=1,x=2) in m.l`, type e, Tab, +, undo. Ask which program and selection Tab used, and what each key did in order. Only 11 of 60 original random command histories queued any input behind a waiting command. One hit the interval when the queue was draining. The other 600 random histories never held a command. Equal counts of probes in different places still pass. Skipping a command after two seconds is a user-visible exception to “as if immediate”, even if all the later keys survive.
4. **#3627. The random law misses omitted answers to selections.** Select an expression for a table. Removing every projection answer passed 100 random cases with 43 projection questions. The quick example caught a missing negative reply. Also, every random check asks for extra probe candidates and F2 can pass by checking locally again. Ask only what this editor needs and read what its menus actually use.
5. **#3611. Removing every highlight passes the random laws.** In `let x = 1 in x`, returning no peers satisfies “every highlight is renamed” and leaves nobody to check symmetry from. I tried it. All five random laws passed. The test for keeping marks compares the union of touched places with two applications of the same rule. A rule hiding nothing also distributes over union.
6. **#3591, #3592. Two copies can agree on the same bad edit.** After `x y`, Backspace, undo and +, there must be two different ids for the restored y and the new hole. Only the separate history law asks about uniqueness. Neither direction of replay performs a real undo. The original shared generator can never draw left deletion by token or smart deletion to the right. Random wire replay never evaluates.

The promise is that each edit leaves the worker with the page's program and ids, gives every reader and command the same evidence and result as an immediate local check in input order through delays, repeats and losses, and costs about a kilobyte back per key.

## How I counted

I ran the named groups at 198fbce968, seed 42, with temporary counters and the real Node test runner. I selected the long version of each law for the counts below, excluding the extra quick prefix. The groups ran 65 and 47 tests, plus both versions of Undo's uniqueness law. I ran the 16 Worker answers cases separately in perf_budgets. They are absent from the 14,242. No QCheck draw was assumed away. All 16 original Worker answers cases passed alongside the separate new lost-check failure. The standalone encodings skip deep direct and S-expression clones by design (Test_WorkerServer.re:1). Zero deep trials of either. Justified for the active Marshal promise, insufficient if either became the default. Below, a comparison of unchanged input still counts as a comparison. I counted skipped subchecks separately where instrumented. Source change means structural inequality including ids of MakeTerm.semantic_source. Module and signature counts use the literal strings `module ` and ` : {` in starting text. Open tiles use Segment.deep_tile_complete, which misses holes in otherwise closed forms. Readings of branches and proposed repairs below are distinct from measured counts.

| Full law | Draws compared | Draws changing source | Keys changing source / attempted | Rejected | Keys starting selected | Selection / probe actions | Backspace / Delete by char |
|---|---:|---:|---:|---:|---:|---:|---:|
| #3591 Edit replay |250/250|240|2299/3484|194|344|364 / 149|92 / 51|
| #3592 WorkerProgram |150/150|141|929/1388|76|139|148 / 47|38 / 26|
| #3611 direct, accumulated, delayed and #3627 delivered, **each** |100/100|78|575/864|47|48|90 / 42|26 / 16|

The last four laws replayed the same 100 draws at both roots. Those 200 starts used 61 indices, 23–175 bytes, 104 with modules, 44 with signatures, 33 with open tiles. WorkerProgram drew 76 expression and 74 module roots from 57 indices, 23–175 bytes, 67 modules, 29 signatures, 25 open. Edit replay uses Broken via text and a parsed segment, 132 expression and 118 module roots, 1–293 bytes, 64 modules, 25 signatures, zero open tiles by that measure. It never asks that printing and loading kept the original broken form.

### #3591 — what survives an edit

An edit, its inverse and its composition with earlier edits should reproduce every piece with its id on a separate receiver.

Try to do without an exception by drawing legal moves from the current selection and treating unexpected rejection as failure. Test_RoundtripFuzz.apply_at says `Error(_) => z`. The next observation still checks the unchanged zipper. It excuses a formerly valid key being refused. Tolerable for replay alone, too wide for a claim about keys. Here is every rejection I counted, in table order, last column per law.

| Error | Edit | Wire | Page |
|---|---:|---:|---:|
|Cant_project|140|59|33|
|Cant_select|18|5|6|
|Cant_destruct|12|3|0|
|Cant_move|9|0|0|
|CantAccept|8|4|2|
|Cant_put_down|6|5|4|
|CantFormat|1|0|2|

These cost 5.6%, 5.5% and 5.4% of keys. Entire draws of refusals numbered 1, 2 and 3. There was at least one rejection in 128, 54 and 20 draws. Just 119, 55 and 12 draws changed source with a selection in place. Left smart / right token counts were 57/54, 26/18 and 18/12. In wide_action_of the bulk branch takes `k mod 4 == 3` before indexing the eight ordinary actions. That removes slots 3 and 7. Separate the choices.

The oracle is Perform's resulting pieces, checked four ways at each of 3,484 steps including inverse and accumulated edits on a marshalled copy. This checks transmission. Both copies inherit an editing mistake. Paste, rename, sharing and a short base are separate examples. Test_Undo.unique_after_history ran 400/400 histories, 6,428 actions, 384 explicit deletion forks in 226 histories. Its `InvalidAction | Cant_move | Cant_destruct | Cant_insert => m` rechecks the old state 540 times (8.4%). Too wide for the deliberate fork. Require the fork to run from a known operand, leave only impossible moves optional. Sharing one tile id across disjoint shards of the same form is justified by the tile representation. Also require those shards to reconstruct one tile. The history generator only deletes left and starts with x. No assistant action.

### #3592 — what the worker actually does

Checking and running the worker’s evolving copy should match doing both locally, including after repair, cancellation and undo.

The 150 starts plus three visits per key made 4,314 comparisons through the codec. Source equality overlaps Edit replay. Completion is cold, parsing and elaboration use the same implementations and process, with an extra nonexistent probe to disturb memoization. There is no independent text or parse oracle. `~f_typ=(_, t) => t` in sites excludes ids inside types on every visit. I did not count how many of those ids changed. Fresh schema ids are tolerable for invisible nodes, too broad for any addressable type site. Compare every source-backed id and normalize fresh internal ones consistently. Syntax with annotations is checked separately.

There were **zero** differential evaluations in these draws. same_evaluation does two on one fib/test/probe example against evaluate_sync, sharing the previous worker cache. Use a fresh evaluation for meaning as well as a warmed one for reuse. Compare values, tests, sample bindings and locations on changed and restored programs. delivery exercises three scripts including a missing base and a retired copy. repair drops request two, doubles three and restarts after four. Test_WorkerServer has 19 fixed checks (5 client, 2 cost gate, 6 loop, 6 encoding), no generated message permutation. Filtering for Result is justified for final value equality only. It cannot rule out a wrong stream or a second result.

### #3611 — evidence now and while waiting

The current check should answer every command and only the specified display information may outlive that check.

* agreement checked 1,064 states and 22,832 ids including one absent id per state. The map is an oracle for lookup, types, bindings, projections and problems. Only 5,418 ids had peers and 5,411 reached `List.find(peers, ~f=Id.Map.mem(map))`. Skipping 17,421 symmetry checks is justified for singletons and external sites only after establishing exact membership independently. An alias such as M.x needs the indicated name before removing that name from the group.
* accumulated checked all 864 transitions. 441 had previous touched ids, 574 touched something alone, 584 had a nonempty union. For an independent boundary, label a known erroneous sibling before editing the other member and check its actual rendered mark.
* delayed compared arrival on 864/864 transitions. 837 genuinely deferred, 27 bypassed `if outdated`, all tried an artificial old revision. The bypass is justified for immediate checks. `Option.is_some(st.touched) || List.is_empty(panel(...))` waives the panel contents in all 837 real waits, zero synthetic ones. Too wide. A user's old list may stay, but compare the exact retained rows. No indicated site skipped 107 type/projection pairs, justified for no site, require an explicit gap answer instead. This law never executes a command.
* interleaved used 36/36 edits with a fixed drawer, table, livelit and one changed digit. 28 tail indices, 13/11/12 with zero/one/two moves, 20 results first. Old layout is tolerable during debounce. Stale suggestions need fresh validation on acceptance. Stale decoration may briefly misdescribe a dependent definition. Neither is justified as command evidence.

### #3627 — what gets read

Every real reader should get the same answer from a full or expanded worker reply as from a fresh local check.

delivered checks 200 first replies and 864 patches, refused missing and wrong bases on patches and simulated displacement and duplication at receive. Loop.with_worker posts from empty each time, so these are full source requests, even on a reply patch. `check_only: true, probe_sites: Some([])` on all 1,064 means zero evaluations and zero ordinary questions without that extra coverage. Too wide. Use the editor's question unchanged too and require Current at each actual read. A correct negative answer differs from Not_asked, which optional collapses with Pending. The negative example establishes the distinction at the API, but a reader using optional can still display either as absence. Wrong for a required read. Prefer current at the point where the reader expects evidence.

There were 946 indicated sites, 898 gap questions, 118 proxies, 1,010 with cursor info, 137 with highlights (182 sort checks), 43 with projection questions, 81 with probes. No panes on 2, no eligible first row on 37, 974 actual row targets and only 189 caret rename targets. Equal missing answers cannot prove a reader ran. RenameField.start explicitly recomputes full local statics for a sparse answer. Justified for complete signature links, no evidence of worker completeness. Only 1,038 replies had any details for the ancestor loop, which iterates received keys only. A missing key disappears from that comparison. The borrowed Secondary exception compares scope ids, class, sort and use mode instead of a neighbor's type. Right for a space, too weak for changed binding types at stable ids. Compare the inspector's presented context. The sibling budget test already compares presented_ci at delimiters.

Worker answers tried 39/39 keys after setup, 802–1,006 encoded bytes total per key across 13 programs (chains to 2,000, lists to 3,996, signatures to 200). Each checks value and unchanged captures. Separators tried 12 positions each at 32 and 200, maxima 445 and 451 bytes for Checked alone. Excluding setup is justified for an incremental claim. Excluding changed captures and counting only Checked at delimiters is too wide for an answer per key. Semantic value equality in same_capture tolerates fresh ids but can miss a different displayed spelling. Compare displayed captures as well.

### #3628 — whose turn it is

Every key should be accounted for in order on the right slide, and moving the caret should preserve an ongoing evaluation.

* ordered ran 60/60, 221 following choices including 60 mandatory plus signs, four undo, eight redo and three further Tabs. 27 rows selected moving Checked behind the rest and doubling it. 28 rows actually held a command (46 holds), only 11 enqueued behind a wait (25 inputs), one enqueued while draining. Only nine mandatory pluses waited. No random waiting row with queued input began in an open module cell. The sole draining row was automatic probe, +, receive and queue 2, queue 3, slide round trip, Tab. Neither the 300 ms notice nor the two-second exception runs randomly. A timeout is tolerable only with an explicit notice, exactly one skipped command and all remaining actions applied once. State this exception in the law.
* The other two sessions laws start with one of four prefixes and type digits. Slide mode compared 100/100 histories, 1,295 steps, 165/179 digits and 186/207 undos with a worker slice queued. Local mode compared 500/500, 6,290 steps, 804/960 digits and 733/911 undos with work queued. **Zero holds in both**. A slice can be queued while input is free to run. Of 575 / 2,881 receives including drains, 473 / 1,911 delivered multiple messages together. Mode changes appeared in only 15 / 54 histories. No random Documentation transition, Step Into, Delete or Backspace in either history generator. 114/120 and 460/592 Apply steps had no scheduled action. 22/107 and 170/577 Receive steps got empty batches. Avoid empty actions by drawing from enabled events.
* check_cells made 344 fresh value comparisons in 97 slide histories and 1,945 in 489 local histories. Of 2,128 / 9,961 cell observations, 159 / 915 reused identical expression and value pointers (justified for immutable values), 21 / 323 passed `Some(_) when outdated` (too wide, assert stale values cannot be presented as current), 1,314 / 5,299 had no value yet with evaluation on, 290 / 1,479 had none with it off. Waiting is justified before settling if progress belongs to this request. An empty result is right when evaluation is off. The stale branch even precedes the off check. ordered itself checks targets only for a finished enabled remote run, and compares counts, printed text and endpoints. Require the result when enabled and compare probe locations and sample contents.
* history_posts compared 80/80 histories with 245 forks, 116 sliced, 118 redone, 44 requests dropped, 42 restarts. Requiring a fresh load after loss is justified. Compare to a separately recorded edit sequence too, since a dropped digit can leave text equal to its value. no_extra_slices compared 6/6 pairs, 27 moves on one range expression, with gaps of 3–19 slices. Equal work alone would accept ignoring the movement.
* Read the stand-in at Test_WorkerServer.Loop and with_page. Requests enter the handler synchronously. receive delivers the entire posted batch. Browser tasks can run input, a frame, a deadline or replacement between two already-posted replies, or delay a request while the worker runs. One live channel normally preserves sending order. Reversing and duplicating checks injects faults but never models these intervening tasks. The special examples control timers and frames separately. A clean law needs an input log and independent queues for requests, replies, frames and timers. Compare every released command's revision and effect with a local run. Require eventual delivery of a retry or an explicit failure. Permanent total loss cannot promise convergence.

**Tried separately on unmodified production code.** I filtered out just the first Checked on `1`, verified a Result, advanced the fake clock past the check limit and drained. CachedStatics.outdated remained true. WorkerClient's Result clears all deadlines and retires latest_request while pending_check can still be waiting. The independent check callback allows a late reply, but there is no remaining deadline for a lost one. On origin/dev at 1914ec3d7c (read), CodeWithStatics runs do_init locally after debounce. No separate slide check can be lost. I injected the loss. I did not observe packet loss in a browser.

## Turning off repairs and planting mistakes

I chose ten before the first run and compiled them together after pushing the counts. PLANT selected one change in each fresh process. These are the first detectors. Numbers after test names are Alcotest indices. Seed 42 throughout unless stated.

| PR | Change tried | What noticed |
|---|---|---|
|#3591|1 Leave deletion's id in Grout after the action|Undo 53, repeated id after the y fork. This safeguard also exists in the incoming merge base.|
|#3591, described again in #3611|2 Ignore a projector-only item when remolding after an unfinished member|WorkerProgram 11, fold x after `let b = (1` on the preceding line, Nonconvex_segment.|
|#3592|3 Accept a patch on the wrong revision|WorkerProgram 15, ack 3 instead of resync after 1 then 3.|
|#3592|4 Give completion grout fresh ids|WorkerProgram 1, completed ids differ at revision 7 after starting a type after `let a = 1 in let b = 2 in a + b`.|
|#3592|5 Use fresh labels and equals signs for inferred entries|WorkerProgram 9, different sites in `let x : (a=b=Int) = 1 in x`.|
|#3611|6 Return no local highlight sites|All five random PageStatics laws passed. Case 15 failed “module originally highlighted”.|
|#3627|7 Reuse marks whenever errors match, ignoring changed warnings|PageStatics 1, worker display differed on (7, 4, [470992]).|
|#3627|8 Omit projection answers|PageStatics 0 and 1 passed. Seeds 7 and 1 stopped at the known Nonconvex_segment, so neither is a detection. A whole quick run with bail caught this at PageStatics 10, on an explicitly negative query.|
|#3628|9 Bypass the hold for Tab|Undo during a run 1, (0, [14,1,20], 4) produced m.le+12 instead of m.length+12.|
|#3628|10 Clear the following queue on timeout|Undo during a run 17, missing keys. The generated order law has no clock advance.|

I used group and case filters with `-e`. Here that flag shows errors, so the selected cases after the first failure also ran for 1, 4, 6 and 9. I used `--bail` thereafter. Only 8 survived its initial filter. I did not repeat seeds for the other nine. I did not revert five entire merges. The switches exercise the stated deletion, folding, derived-id, implicit-label, resync, mark, answer and command safeguards. They do not separately reverse every internal change, such as the assistant bracket, quoted label, type-id derivations, parser stack, pinned stepper, cache and drawing optimizations.

## Testing the holes directly

* #3591, #3592. I changed wide_action_of to count only the slots left after bulk actions, with a reachability check on the first 160 integers. Enumerating the old formula gives zero left-token and right-smart slots. The new one reaches all six. I re-encoded the last smart Backspace in the explicit module-hole example so it still does the same thing. I tried the seed-42 Edit replay and wire draws and that example with the wider generator. All compared successfully. This changes how to read old numeric counterexamples. Decode them using the version that found them.
* #3611. I kept agreement's subset and binder checks and required a duplicate-free set of peers of size one less than F2's group. Looking up the indicated projection can lead to a label, so I did not remove the raw id of the dot. With mistake 6 the quick random check now failed at seed 42. All 100 full draws passed without the switch. This still cannot see the same omitted use on both sides or a missing symbol resolution in both. Test_VarHighlight's literal locations remain necessary.
* #3627. I added the selected root alongside the projected roots. The old loop only checked existing projectors for which ProjectorInfo.projection_id returned a site. Only TableProj opts into elaboration. Selection is another reason PageReply.question asks. Removing all projection answers now fails the full law at 42 on (0, 2, [630121, 14510]). I also ran ContextMenu.get_all_items with each answer. The menu, unlike a test that only checks the ids in the question, can reveal a missing question. Both checks passed the seed-42 full law on the revised generator. I used the existing item and selection generators. No new generator of programs.
* #3628. I turned the lost-check example into a full test in Test_UndoDuringRun. It checks that the delivered result matched the omitted successful Checked by request id and the typed text is 1. With the unchanged implementation it fails “a slide never received its check”. The nearest tests are no_answer (original Test_UndoDuringRun.re:1080) and bad_answer (:1633). Both exercise command failure and neither leaves the matching value alone. I reused Loop.with_timers, with_page, finish_all and check_cells. I moved Test_WorkerAnswers.re:83's slide-mode fixture to the shared harness. No second timer or protocol model.
* #3628. In ordered I let the stand-in defer the first Result and everything after it to the next receive, preserving the original order across receives. Step 22 schedules a key in this gap. The existing bit that can move and repeat Checked still applies within the delivered part. The held suffix is local to one trace, consumed on the next receive and checked empty before comparing. I reused check_cells at the end so no value with evaluation enabled fails too. I also gave whole bursts without a drain extra weight. All 60 rows passed at each of 42, 1 and 7. I recounted at 42. There were 49 holds in 31 rows, 46 inputs queued behind a waiting command in 22 rows and 10 during release in 8 rows. Of 20 split attempts in 19 rows, 15 delivered a nonempty prefix and kept a nonempty suffix, one kept everything and four had nothing to split. These are test-side scheduling choices. They still do not trace the program revision at the instant of command execution.
* #3628, with #3627's Checked. I extended the existing Worker answers budget. To place the key I shared the member test's text search and used the page's printed text after paste. In an exploratory run I used column 1, then found an indentation assumption in the setup. I discarded those figures. In the corrected run I checked the actual edited line, value and samples after each key. I factored out the already duplicated local initialization in Test_UndoDuringRun.re:348 and :944, used WorkerProgram.of_statics and evaluate_sync with an empty previous run as in Test_WorkerProgram.re:451, then Test_Evaluator_Prelude.check_same_samples. The latter tolerates fresh unprinted binding and call ids, ignoring even different frames when neither id was written. Tolerable for this first-order list. Too wide for the general sample promise. Normalize generated locations to their owners and still compare each frame.

### Why the 1 KB claim needs a qualification or a repair

Type a 1 just after the first 1 here. The value stays 2. The environment captured at the tail must change.

```text
let xs = [
  1,
  2
] in
length(xs)
```

I measured each encoded response before applying the budget, so oversized replies could not stop the sweep. Each of 18 edits reached the fresh-sample comparison. Byte counts in this run include 46 bytes of other messages per key. The second and third keys repeat the insertion. ID encoding and setup can change exact byte counts.

| List length | Checked, key one | Result, key one | Total for each of three keys |
|---:|---:|---:|---|
|1|575|538|1159, 1164, 1169|
|2|712|662|1420, 1425, 1430|
|3|837|789|1672, 1677, 1682|
|4|962|913|1921, 1926, 1931|
|32|4615|4558|9219, 9226, 9231|
|512|69596|68700|138342, 138347, 138354|

Two elements are the smallest failure I measured in this family. Both messages grow. Read WorkerProgram.shorten, which substitutes references for unchanged environment entries as a whole, and PageReply.difference, which retains whole changed details. Neither is a patch within a changed list. I did not isolate every serialized field. Test the two messages separately while repairing, then keep the combined ceiling. Share unchanged subvalues or request visible rows on demand. A different contract would put a bound on editing an unchanged capture's surroundings only. A small key does not bound the information in an arbitrary changed result. dev (read WorkerServer.Response and Result) returns the evaluator state and checks locally. It has no corresponding pair of answers. I did not measure dev's bytes.

### Limits of the exceptions audit

The counts measure branch visits. They cannot say how many bugs those branches hide. I did not count each unwritten type, active call bar, sample-frame exception, disabled target check, unavailable slide index or Not_asked collapsed by a production reader. For example `| _ => ()` after the Finished guard in ordered lets a missing evaluation through. Wrong if enabled. The revised law checks the settled result as well. The bar check `remote && !List.is_empty(shown.bar)` cannot establish that a requested bar ever appeared. None of the 60 generated rows can take `which == 8 && List.is_empty(keys)` because + is mandatory. The fixed click example checks this separately. Restrict the exception to actions which never requested a bar. history_posts drops the prior-cache comparison while `full` is true. This is justified when the worker lost its base, but by itself cannot require that recovery returned the right source. Its text/value check covers the typed number only.

### What I would require before treating the laws as the promise

A source and id law with actual history and fresh id ownership, a separate fresh semantic oracle on the worker's evolving copy, complete reader agreement on real questions, preservation of the precise allowed display during a wait, an ordered input log compared after every release, progress under finite loss, and a budget on the sum of messages must all hold. None implies the next. For the two known seed failures of PageStatics 1 I did no diagnosis, as requested. One more seed is not enough where the generator assigns probability zero.

## Verification and pickup

No production edits remain. I reviewed the final test diff against 198fbce968. I used the four available cores for builds and split the quick run between two processes under the 6 GB ceiling. `make fmt` (after promotion) and `make ci-check` passed. The single whole quick run passed 6,299 + 6,298 cases at seed 42. No whole full run. For unrelated groups using wide_action_of, the long draws remain unverified.

There are three deliberately failing checks on this tests-only survey branch. The missing check is in the full suite, Undo during a run 36. The other two are in `make ci-test-perf`, which passed 64/66. Worker answers 3 and 4 failed only on bytes (1,422 and 138,344 in that run). They assert the new first element, unchanged length and agreement with fresh samples before the size test. The active response encoder counts the whole reply. With the budget in force a case stops on its first oversize key.

The new quick reachability example used 0.003 CPU seconds. The other new examples are Slow. Menu, projection and membership checks extend existing laws so there is no isolated total for the added assertions. The whole quick run exposed an existing input-size problem in the direct and delayed laws. I counted 1, 1 and 9 actual actions for their three seed-42 draws despite `steps=1`. The third action list alone reran the observer twenty times including setup at both roots. I used wide_action_of for one action per draw in quick PageStatics only, following Test_IncrementalLaw.re:195. This keeps the number of starts and both roots. All multi-key edits remain in the full generator.

After that quick-only change I ran formatting, ci-check and just the four affected PageStatics cases in quick mode at seeds 42, 1 and 7. All twelve passed. At 42 the complete cases used 0.28, 0.09, 0.49 and 0.40 CPU seconds for delivered, accumulated, direct and delayed respectively. The isolated delivered case at 7 still took 0.67 CPU seconds on one action (start 12, the nested unfinished module). I left that shape in quick. I did not repeat the entire quick suite. I also reran Undo during a run 10–12, 17 and 36. Only 36 failed.

The tests are separate commits. Apply in order for the shared helpers.

| PR | Commit | What it exercises |
|---|---|---|
| #3611 | f2ad9cf1e8 | Highlight and rename membership |
| #3627 | b3072c3c1e, 8ead241458 | Selected elaboration and the editable context menu |
| #3591, #3592 | 9a592bea3c | All deletion actions and the corrected example encoding |
| Shared | 89147169d4 | Format the preceding assertions |
| #3628 | 60d294b283 | Lost check after result, including the shared slide fixture |
| #3628 | 0ae661fd20 | Shared fresh local check |
| #3628 | a3ab34b77b | Split replies, input bursts and settled results |
| #3628, #3627 | 3d28364072 | Changed captures and their byte budget |
| #3611, #3627 | 6bfb738fb0 | Single actions in quick PageStatics draws |
