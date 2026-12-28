# Where the worker tests can give the wrong answer

## For the maintainer

1. **#3628, #3627. The result can end the wait for the wrong thing.** Type `1` in blank Scratch. Lose only the check, deliver the result and let every deadline pass. I tried it. The page still lacks this program's types. The test called “no answer” withholds the whole request. Another sends an explicit failure. Neither loses just one answer. Give the unanswered question its own recovery even after the value arrives.
2. **#3628. Final text can hide a command on the wrong program.** In `let m = (length=1,x=2) in m.l`, type e, Tab, +, undo. Ask which program and selection Tab used, and what each key did in order. Only 11 of 60 random command histories queued any input behind a waiting command. One hit the interval when the queue was draining. The other 600 random histories never held a command. The test can accept missing results and equal counts of probes in different places. Skipping a command after two seconds is a user-visible exception to “as if immediate”, even if all the later keys survive.
3. **#3627. Asking a bigger question can hide a missing answer.** The random test always asks for probe candidates, including when the editor would not. In 1,064 checks only 81 had probe ids. F2 can pass by checking locally again. A count of errors cannot say whether the inspector explains the right error. The 1,200 byte ceiling covers typing three ones at a number with unchanged captures. It says nothing about editing the captured list itself.
4. **#3611. No highlights can be a symmetric group.** In `let x = 1 in x`, returning no peers satisfies “every highlight is renamed” and leaves nobody to check symmetry from. The test for keeping marks compares the union of touched places with two applications of the same rule. A rule hiding nothing also distributes over union.
5. **#3591, #3592. Two copies can agree on the same bad edit.** After `x y`, Backspace, undo and +, there must be two different ids for the restored y and the new hole. Only the separate history law asks about uniqueness. Neither direction of replay performs a real undo. No number of seeds draws left deletion by token or smart deletion to the right in the shared edit generator. Random wire replay never evaluates.

The promise is that any edit leaves the worker with the page's program and ids, gives every reader and command the same evidence and result as an immediate local check in input order through delays, repeats and losses, and costs about a kilobyte back per key.

## How I counted

I ran the named groups at 198fbce968, seed 42, with temporary counters and the real Node test runner. I selected the long version of each law for the counts below, excluding the extra quick prefix. The groups ran 65 and 47 tests, plus both versions of Undo's uniqueness law. I ran the 16 Worker answers cases separately in perf_budgets. They are absent from the 14,242. No QCheck draw was assumed away. Below, a comparison of unchanged input still counts as a comparison. A skipped subcheck is counted separately. Source change means structural inequality including ids of MakeTerm.semantic_source. Module and signature counts use the literal strings `module ` and ` : {` in starting text. Open tiles use Segment.deep_tile_complete, which misses holes in otherwise closed forms. Readings of branches and proposed repairs below are distinct from measured counts.

| Full law | Draws compared | Draws changing source | Keys changing source / attempted | Rejected | Keys starting selected | Selection / probe actions | Backspace / Delete by char |
|---|---:|---:|---:|---:|---:|---:|---:|
| #3591 Edit replay |250/250|240|2299/3484|194|344|364 / 149|92 / 51|
| #3592 WorkerProgram |150/150|141|929/1388|76|139|148 / 47|38 / 26|
| #3611 direct, accumulated, delayed and #3627 delivered, **each** |100/100|78|575/864|47|48|90 / 42|26 / 16|

The four last laws replayed the same 100 draws at both roots. Those 200 starts used 61 indices, 23–175 bytes, 104 with modules, 44 with signatures, 33 with open tiles. WorkerProgram drew 76 expression and 74 module roots from 57 indices, 23–175 bytes, 67 modules, 29 signatures, 25 open. Edit replay uses Broken via text and a parsed segment, 132 expression and 118 module roots, 1–293 bytes, 64 modules, 25 signatures, zero open tiles by that measure. It never asks that printing and loading kept the original broken form.

### #3591 — what survives an edit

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

These cost 5.6%, 5.5% and 5.4% of keys. Entire draws of refusals numbered 1, 2 and 3. Left smart / right token counts were 57/54, 26/18 and 18/12. In wide_action_of the bulk branch takes `k mod 4 == 3` before indexing the eight ordinary actions. That removes slots 3 and 7. Separate the choices.

The oracle is Perform's resulting pieces, checked four ways at each of 3,484 steps including inverse and accumulated edits on a marshalled copy. This checks transmission, not editing correctness. Paste, rename, sharing and a short base are separate examples. Test_Undo.unique_after_history ran 400/400 histories, 6,428 actions, 384 explicit deletion forks in 226 histories. Its `InvalidAction | Cant_move | Cant_destruct | Cant_insert => m` rechecks the old state 540 times (8.4%). Too wide for the deliberate fork. Require the fork to run from a known operand, leave only impossible moves optional. Sharing one tile id across disjoint shards of the same form is justified by the tile representation. Also require those shards to reconstruct one tile. The history generator only deletes left and starts with x. No assistant action.

### #3592 — what the worker actually does

The 150 starts plus three visits per key made 4,314 comparisons through the codec. Source equality overlaps Edit replay. Completion is cold, parsing and elaboration use the same implementations and process, with an extra nonexistent probe to disturb memoization. There is no independent text or parse oracle. `~f_typ=(_, t) => t` in sites excludes ids inside types on every visit. Fresh schema ids are tolerable for invisible nodes, too broad for any addressable type site. Compare every source-backed id and normalize fresh internal ones consistently. Syntax with annotations is checked separately.

There were **zero** differential evaluations in these draws. same_evaluation does two on one fib/test/probe example against evaluate_sync, sharing the previous worker cache. Use a fresh evaluation for meaning as well as a warmed one for reuse. Compare values, tests, sample bindings and locations on changed and restored programs. delivery exercises three scripts including a missing base and a retired copy. repair drops request two, doubles three and restarts after four. Test_WorkerServer has 19 fixed checks (5 client, 2 cost gate, 6 loop, 6 encoding), no generated message permutation. Filtering for Result is justified for final value equality only. It cannot rule out a wrong stream or a second result.

### #3611 — evidence now and while waiting

* agreement checked 1,064 states and 22,832 ids including one absent id per state. The map is an oracle for lookup, types, bindings, projections and problems. Only 5,418 ids had peers and 5,411 reached `List.find(peers, ~f=Id.Map.mem(map))`. Skipping 17,421 symmetry checks is justified for singletons and external sites only **after** establishing exact membership independently. An alias such as M.x needs the indicated name, not subtraction of the dot id.
* accumulated checked all 864 transitions. 441 had previous touched ids, 574 touched something alone, 584 had a nonempty union. For an independent boundary, label a known erroneous sibling before editing the other member and check its actual rendered mark.
* delayed compared arrival on 864/864 transitions. 837 genuinely deferred, 27 bypassed `if outdated`, all tried an artificial old revision. The bypass is justified for immediate checks. `Option.is_some(st.touched) || List.is_empty(panel(...))` waives the panel contents in all 837 real waits, zero synthetic ones. Too wide. A user's old list may stay, but compare the exact retained rows. No indicated site skipped 107 type/projection pairs, justified for no site, require an explicit gap answer instead. This law never executes a command.
* interleaved used 36/36 edits with a fixed drawer, table, livelit and one changed digit. 28 tail indices, 13/11/12 with zero/one/two moves, 20 results first. Old layout is tolerable during debounce. Stale suggestions need fresh validation on acceptance. Stale decoration may briefly misdescribe a dependent definition. Neither is justified as command evidence.

### #3627 — what gets read

delivered checks 200 first replies and 864 patches, refused missing and wrong bases on patches and simulated displacement and duplication at receive. Loop.with_worker posts from empty each time, so these are full source requests, even on a reply patch. `check_only: true, probe_sites: Some([])` on all 1,064 means zero evaluations and zero ordinary questions without that extra coverage. Too wide. Use the editor's question unchanged too and require Current at each actual read. A correct negative answer differs from Not_asked, which optional collapses with Pending.

There were 946 indicated sites, 898 gap questions, 118 proxies, 1,010 with cursor info, 137 with highlights (182 sort checks), 43 with projection questions, 81 with probes. No panes on 2, no eligible first row on 37, 974 actual row targets and only 189 caret rename targets. Equal missing answers cannot prove a reader ran. RenameField.start explicitly recomputes full local statics for a sparse answer. Justified for complete signature links, no evidence of worker completeness. Only 1,038 replies had any details for the ancestor loop, which iterates received keys only. A missing key disappears from that comparison. The borrowed Secondary exception compares scope ids, class, sort and use mode instead of a neighbor's type. Right for a space, too weak for changed binding types at stable ids. Compare the inspector's presented context. The sibling budget test already compares presented_ci at delimiters.

Worker answers tried 39/39 keys after setup, 802–1,006 encoded bytes total per key across 13 programs (chains to 2,000, lists to 3,996, signatures to 200). Each checks value and unchanged captures. Separators tried 12 positions each at 32 and 200, maxima 445 and 451 bytes for Checked alone. Excluding setup is justified for an incremental claim. Excluding changed captures and counting only Checked at delimiters is too wide for an answer per key. Semantic value equality in same_capture tolerates fresh ids but can miss a different displayed spelling. Compare displayed captures as well.

### #3628 — whose turn it is

* ordered ran 60/60, 221 following choices including 60 mandatory plus signs, four undo, eight redo and three further Tabs. 27 rows selected moving Checked behind the rest and doubling it. 28 rows actually held a command (46 holds), only 11 enqueued behind a wait (25 inputs), one enqueued while draining. Only nine mandatory pluses waited. No random waiting row with queued input began in an open module cell. Neither the 300 ms notice nor the two-second exception runs randomly. A timeout is tolerable only with an explicit notice, exactly one skipped command and all remaining actions applied once. State this exception in the law.
* The other two sessions laws start with one of four prefixes and type digits. Slide mode compared 100/100 histories, 1,295 steps, 165/179 digits and 186/207 undos with a worker slice queued. Local mode compared 500/500, 6,290 steps, 804/960 digits and 733/911 undos with work queued. **Zero holds in both**. A queued slice is not a blocked command. 114/120 and 460/592 Apply steps had no scheduled action. 22/107 and 170/577 Receive steps got empty batches. Avoid empty actions by drawing from enabled events.
* check_cells made 344 fresh value comparisons in 97 slide histories and 1,945 in 489 local histories. Of 2,128 / 9,961 cell observations, 159 / 915 reused identical expression and value pointers (justified for immutable values), 21 / 323 passed `Some(_) when outdated` (too wide, assert stale values cannot be presented as current), 1,314 / 5,299 had no value yet with evaluation on, 290 / 1,479 had none with it off. Waiting is justified before settling if progress belongs to this request. No value is right when off. The stale branch even precedes the off check. ordered itself checks targets only for a finished enabled remote run, and compares counts, printed text and endpoints. Require the result when enabled and compare probe locations and sample contents.
* history_posts compared 80/80 histories with 245 forks, 116 sliced, 118 redone, 44 requests dropped, 42 restarts. Requiring a fresh load after loss is justified. Compare to a separately recorded edit sequence too, since a dropped digit can leave text equal to its value. no_extra_slices compared 6/6 pairs, 27 moves on one range expression, with gaps of 3–19 slices. Equal work alone would accept ignoring the movement.
* Read the stand-in at Test_WorkerServer.Loop and with_page. Requests enter the handler synchronously. receive delivers the entire posted batch. Browser tasks can run input, a frame, a deadline or replacement between two already-posted replies, or delay a request while the worker runs. One live channel normally preserves sending order. Reversing and duplicating checks is fault injection, not a model of these intervening tasks. The special examples control timers and frames separately. A clean law needs an input log and independent queues for requests, replies, frames and timers. Compare every released command's revision and effect with a local run. Require eventual delivery of a retry or an explicit failure. Permanent total loss cannot promise convergence.

**Tried separately on unmodified production code.** I filtered out just the first Checked on `1`, verified a Result, advanced the fake clock past the check limit and drained. CachedStatics.outdated remained true. WorkerClient's Result clears all deadlines and retires latest_request while pending_check can still be waiting. The independent check callback allows a late reply, but there is no remaining deadline for a lost one. On origin/dev at 1914ec3d7c (read), CodeWithStatics runs do_init locally after debounce. No separate slide check can be lost. This is an injected transport fault, not a claim of observed browser packet loss.

## Turning off repairs and planting mistakes

I chose ten before the first run and compiled them together after pushing the counts. PLANT selected one change in each fresh process. These are the first detectors. The numbers are Alcotest indices, not counts of independent laws. Seed 42 throughout unless stated.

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

I used group and case filters with `-e`. Here that flag shows errors, so the selected cases after the first failure also ran for 1, 4, 6 and 9. I used `--bail` thereafter. Only 8 survived its initial filter. No repeat seeds for the other nine. I did not revert five entire merges. The switches exercise the stated deletion, folding, derived-id, implicit-label, resync, mark, answer and command safeguards. They do not separately reverse every internal change, such as the assistant bracket, quoted label, type-id derivations, parser stack, pinned stepper, cache and drawing optimizations.
