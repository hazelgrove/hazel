# Pull request law runs on the final printing row

The release build ran 16 shards per seed with `HAZEL_TEST_LAWS=all`. I checked that all 20 reports contain the same 214 distinct laws, each once. The first column of failures includes the recovered shard at 858412. The next column accounts for targeted replays after repairs. I did not rerun the entire sweep.

Examples follow the letters in order. F and G share a program. The number in S and I selects the steps. Where I reduced an example further by hand, the table gives that reproducer.

| Seed | Found | Still failing | Reduced programs |
|---|---|---|---|
| 988949 | E, S | E, S | `` let x = () in theorem _ = x in undefined ``<br>`` (let y = undefined in theorem _ = y in [], 781581) `` |
| 699308 | E, S, A | E, S | `` let x = () in theorem _ = () in x ``<br>`` (module y = () in theorem() = () in y, 949812) ``<br>`` "of_alfa_exp [a() ==>" ~ " case a \| L(x) => 1 \| R(y) => (" ~ ") end] end", pasted as 3,2,1 `` |
| 984736 | E, S | E, S | `` module B = () in forall _ -> B ``<br>`` (let x = () in theorem() = x in (), 133952) `` |
| 858412 | E, S, B | E, S, B | `` let x = undefined in theorem _ = x in () ``<br>`` (module A = [] in theorem _ = () in A, 209577) ``<br>`` fix (x, ?=y) -> (a=1, ?=2) `` |
| 395179 | E, S | E, S | `` module y = () in forall _ -> y ``<br>`` (module B = () in theorem _ = undefined in B, 213420) `` |
| 514475 | E, S | E, S | `` let x = () in forall ? -> x ``<br>`` (module x = () in forall _ -> x, 522062) `` |
| 824707 | E, S, C, D | E, S | `` module x = () in theorem() = () in x ``<br>`` (module x = [] in theorem _ = () in x, 535309) ``<br>`` let u : poly p -> (x=Int) = 1 in u ``<br>`` "of_jdmt matched_arrow a * a with ?  1 end", copy "with" (28) and paste it at 24 `` |
| 478248 | E, S, B | E, S, B | `` let x = () in theorem _ = () in x ``<br>`` (let x = () in forall _ -> x, 435424) ``<br>`` fix (x, ?=y) -> (a=1, ?=2) `` |
| 174511 | E, S, B, D, F, G | E, S, B | `` let x = [] in theorem ? = () in x ``<br>`` (module B = undefined in theorem _ = B in (), 697648) ``<br>`` let x : (a=?) = fix (?=p0) -> (a=1) in x ``<br>`` "of_jdmt matched_prod ? with ? end", copy "d ? with ? end" (19) and paste it at 21 ``<br>`` let (x=_) = case _ \| _ => (module ? = _ in _) end in () `` |
| 834874 | E, S | E, S | `` module x = () in theorem [] = ? in x ``<br>`` (module y = () in theorem _ = y in (), 558584) `` |
| 843529 | E, S | E, S | `` module B = () in theorem() = () in B ``<br>`` (theorem y = () in theorem _ = y in (), 462499) `` |
| 414947 | E, S, B, H | E, S, B, H | `` let y = ? in theorem() = y in () ``<br>`` (let x = () in theorem _ = x in (), 750605) ``<br>`` let x : (a=?) = fix (?=p0) -> (a=true) in x : ? ``<br>`` case option_bind(Some(0), Some@<Int>) \| None => "s" \| Some(x) => x end `` |
| 656558 | E, S, F, G, I | E, S, I | `` module B = () in forall _ -> B ``<br>`` (let y = ? in theorem _ = y in undefined, 540786) ``<br>`` hint ?=(), ^x test _ end ``<br>`` let y : (a=Int, ?=Bool) = (a=1, ?=false) in let f : Int -> [Int] = fun n -> if n < 1 then [y.a] else f(n-1) in f(1) (steps 221007) `` |
| 695900 | E, S, F, G | E, S | `` let x = undefined in theorem _ = () in x ``<br>`` (let x = undefined in theorem _ = () in x, 473533) ``<br>`` hint `x`, ?= ^x test _ end `` |
| 534341 | E, S | E, S | `` let y = () in theorem _ = y in undefined ``<br>`` (let y = () in theorem _ = () in y, 706582) `` |
| 358334 | E, S, B, J | E, S, B | `` let x = undefined in forall _ -> x ``<br>`` (module A = [] in theorem ? = A in (), 342912) ``<br>`` let x : ? = fix (p0, ?=p1) -> (?=1, 1) in case x \| (p0, _=p1) => p0 \| _ => 0 end ``<br>`` x.a !!! (fun x -> x) ? `` |
| 399471 | E, S, H | E, S, H | `` let x = ? in theorem ? = x in () ``<br>`` (let x = () in theorem [] = () in x, 896689) ``<br>`` case option_bind(Some(false):Option(Bool), Some @< (b=Int, a=String) >) \| None => true \| Some(x) => x end `` |
| 793659 | E, S | E, S | `` module x = [] in forall _ -> x ``<br>`` (let x = () in theorem ? = () in x, 343732) `` |
| 905335 | E, S, B | E, S, B | `` let y = () in theorem [] = ? in y ``<br>`` (fix y -> (theorem _ = () in y), 254551) ``<br>`` let x : (a=?, ?) = fix (a=p0, ?=p1) -> (a=1, 1) in x `` |
| 937106 | E, S, K | E, S, K | `` let y = () in forall _ -> y ``<br>`` (fix y -> forall ? -> y, 385143) ``<br>`` let x : (a=Bool, b=Bool) = fix (p0, a=p1) -> (b=true, a=true) in x `` |

## Laws

- **E** — Evaluator.Properties :: Evaluator and stepper are consistent: any expressions, more
- **S** — Evaluator.Properties :: Whichever offered step is taken, the result is the evaluator's: any expressions, more
- **A** — Typing Order: Any Order :: reads as the text read whole, more
- **B** — LabelSoundness :: A program gives the same whatever its label holes are filled with, more
- **C** — Statics.ElabTypes :: an elaboration has its type, more
- **D** — Typing Order: Edits :: leave no stale molds or holes, more
- **F** — Evaluator.Properties :: Checking a term again changes no literal and no operator, in deeper programs
- **G** — Evaluator.Properties :: Checking a term again after each step changes no literal and no operator
- **H** — TypeSafety :: A program without errors and unknown types never gets stuck, more
- **I** — Evaluator.Properties :: Whichever offered step is taken, the result is the evaluator's: programs that run, more
- **J** — Round-Trip: Printed Programs :: a program reads back as itself, more
- **K** — LabelSoundness :: A program gives the same with some of its types unknown, more

## What still blocks the check

The sweep started at `a4cf3cc70f` on top of the final printing row `055f818112`. After the focused repairs, 50 failures remain across all 20 seeds. I ran the comparison script's report reader and same-seed comparison for every seed against the merge base with dev, `cf00c94ecb`. All 50 names were missing there. The script calls them new failing laws. That is different from asking whether dev exhibits the underlying behavior. I ran the reduced programs directly on dev as well.

| Hazel behavior | Seeds | On dev | Repair size |
|---|---|---|---|
| E and S, both evaluator comparisons | All 20 | Yes | Likely one line each for theorem and forall. Deferred to the prover work. |
| B, filling labels changes the result of a fixpoint | 858412, 478248, 174511, 414947, 358334, 905335 | Yes | More than two lines. The pattern can change order, nesting, labels and matching. |
| K, forgetting the type changes the order at a fixpoint | 937106 | Yes | More than two lines. The body is ordered by the binder as well as by the annotation. |
| H, an edit leaves an unchecked cast through option_bind | 414947, 399471 | Yes | More than two lines. The builtin needs to relate its parameter and result types. |
| I, a recursive call leaves a different cast after a projection | 656558 | Yes | No safe one-line repair identified. Both results stop at the same projection, and only the stepper retains the outer cast. |

**E and S.** In `let x = () in theorem _ = x in ()` the evaluator leaves `x:Bool`. The stepper produces `():Bool`. The same holds in `let x = () in forall _ -> x`. The indeterminate cases for nonvariable theorem patterns and for forall in `src/language/dynamics/transition/Transition.re` each omit the existing `let.wrap_closure _ = (env, d);` before `Indet`. This is where unevaluated children keep their environment. I left the prover untouched.

**B and K.** In `fix (x, ?=y) -> (a=1, ?=2)`, filling the holes with `a` and `b` switches the entries to `(b=2, a=1)`. At 174511 and 414947, filling with `_` nests a tuple. At 358334, filling with `a` and `b` changes 1 to 0. The same program also fails the filling check on dev, which stops on an earlier fill. At 905335, filling with `b` adds a label to the result. At 937106 the less precise program writes the tuple in the annotation's order, yet the pattern puts `a` second. Both `StaticsBase.fix_body_ana` and the elaborated binder matter. The existing exception for a stuck cast does not justify accepting a changed value.

**H.** The programs have no static errors. The results contain `0:String` and `false:(b=Int, a=String):Bool`. The builtin's uses of `Option(?)` lose the link between input, callback and result. The existing known-fault check requires a particular cast. I did not broaden it to all uses of the builtin.

**I.** A smaller program with Int in place of ALFAExp gives the same difference on both branches. Removing recursion in the trial made both results agree. The comparison should still detect a lost cast.

## Repairs and evidence

| Kind | Change | Verification |
|---|---|---|
| Law A, #2888 | Count the quotation opener among the tokens that decide how a derivation rule reads. The bar was pasted before the quotation. | 699308 passed. The different reading occurs on dev too. |
| Law D, #2888 | The existing exception for a copied delimiter also applies to an infix `with`. The two readings pair different copies. | 824707 and 174511 passed. Dev also reads the paste differently. |
| Law C, #3551 | Use `Info.pre_labeled_info` to compare the lifted entry with its own type. The implicit type function around the tuple has a separate entry. | The reduced example failed on dev and before the repair. All 3,000 cases passed at 824707. |
| Law budget, #3538 | When the evaluator has exhausted its budget, bound the fallback at 1,000 expression nodes instead of 10,000. Ordinary comparisons are unchanged. | 858412 stalled for over 23 minutes and timed out on retry. The repaired E ran in 14 seconds and reached the theorem failure. |
| Hazel F and G, #3369 | The same program-entry check failed in two numeric laws. Use the hint's own ID for its replacement hole. Record the expanded module binding inside its cast via `record_program` and `Exp.value_path`. | Both problems reproduced on dev. Both laws passed at 174511, 656558 and 695900. The old module example now passes and the entry generator draws module types again. |
| Hazel J, #2896 | Ask the existing precedence pass what the right edge of a malformed projection label leaves open. Keep the following hole outside the projection. | The reduced program lost grouping on the printing row and kept it on dev. The regression and seed 358334 passed after repair. |

The existing generators drew all these cases. The new quick printing example took 0.0035 seconds of CPU. The expanded entry and elaboration tests took 0.0859 and 0.0055 seconds in total, including their old examples. The typing-order examples run in the full suite.

## Running the check

The 16-shard release sweep used three workers within 6 GB. For 19 seeds the median sum of shard wall times divided by three was 17.8 minutes, excluding builds and replay. I excluded 858412 because its last shard was recovered after the budget repair. Shard 0 at 399471 needed a larger heap and peaked at 2.4 GiB on retry. I counted only complete, unique reports.

All 12 Python checks and 11 JavaScript report tests passed. Formatting, CI checks, the quick tests (10,303 passed and 7 skipped) and the performance budgets passed. The workflow patch in `bench/pr_laws_workflows.patch` applies cleanly and leaves the job disabled. No workflow files changed relative to the final printing row.

## Performance against dev

The comparison covers the entire printing row and this branch together. I used the existing dev checkout and adapted only the comparison script’s cleanup commands for Steve. Cold syntax slowed by 74% and 73%, syntax after a 500-binding edit by 24.7%, and pasting a 256-entry tuple by 22.2%. The evaluator used exactly 3,526,828 steps on both sides. The table contains all significant changes from the performance comparison at `5b29e173c9` against `cf00c94ecb`. The first two rows count V8 calls. The others give milliseconds.

| Measurement | Dev | Joined branch | Change |
|---|---:|---:|---:|
| `let100/edit` | 1,653,903 | 1,348,538 | -18.5% |
| `let500/edit` | 8,807,734 | 7,265,280 | -17.5% |
| `let100/cold/syntax` | 3.17 (2.84–3.34) | 5.51 (5.24–5.97) | +74.0% |
| `let100/edit/statics` | 19.4 (18.1–20.8) | 15.4 (15.0–17.4) | -20.5% |
| `let500/cold/statics` | 94.6 (89.7–97.9) | 71.5 (71.0–80.2) | -24.5% |
| `let500/cold/syntax` | 14.7 (14.5–15.5) | 25.4 (24.3–28.6) | +73.0% |
| `let500/edit/statics` | 98.6 (98.0–103.9) | 83.0 (79.5–85.8) | -15.9% |
| `let500/edit/syntax` | 21.8 (20.6–24.5) | 27.2 (25.5–28.3) | +24.7% |
| `paste/tuple64/makeTerm` | 2.93 (2.04–3.31) | 1.63 (1.52–1.78) | -44.4% |
| `paste/tuple256/paste` | 9.63 (9.41–9.98) | 11.8 (11.5–11.9) | +22.2% |
| `paste/tuple256/makeTerm` | 7.87 (7.19–8.23) | 5.49 (5.16–5.65) | -30.3% |

## Workflow trial

I also ran `bench/pr_laws.py` end to end at 824707 with the workflow's dev build. I used two workers capped at 2,540 MiB of old space each to fit this 6 GB machine. At 30.9 minutes the script reported an incomplete run. One worker had passed 107 laws. The other had exhausted its heap in Statics.ElabTypes, before any replay. The affected law passed all 3,000 cases alone in a fresh dev process with a 4,100 MiB old-space cap. It took 4.6 minutes and peaked at 2.75 GiB resident. A completed GitHub run remains untimed. Earlier trials at 583120 with a temporary fault in float printing correctly blamed the branch when only the branch failed, and reported an old fault when both sides failed.

## Proposed pull request

**Run Hazel's laws at a fresh seed on each pull request**

Run each law once. If it fails, replay that law at the same seed on the base branch and, for stacked changes, on dev. Report the smallest example and how to reproduce it. Leave the job disabled until the outstanding failures are resolved.

## Proposed issue

**Clear the failures that would block unrelated pull requests**

The same evaluator disagreement appeared at all 20 seeds. Track the prover, fixpoint labels, option_bind and recursive projection examples above. Verify that a full run fits the runner and that the base has the same law names before enabling the check.
