# Does an unchanged token keep its ID?

Yes. Each character that survives a paste has a known position. A tile with one delimiter and one with several both keep their ID if the same characters still make their first present delimiter. All its other delimiters use that ID too. A closing bracket absorbed by a different form has no ID independent of its new opener. The test checks loose closers that still stand on their own. The character origin matters for repeated words and for symbols such as `>>>`.

## Cause and choice

Pasting before an operand can temporarily extend it. When the reader splits `ax` to insert `(`, it can leave the original ID on `a`. The right half gets a fresh ID. In `[x]` the first two letters of `fix ` and the old `x` can even make a keyword. A temporary form with several delimiters no longer qualifies for the adjacent single-token ID. A splice can skip those intermediate states, which explains why the surrounding text matters.

The reader still sees both sides. Hiding the right half would change what can close a bracket or supply a waiting delimiter and would leave the left half unprotected. The final ID assignment follows the old prefix from the start and the old suffix from the end. It needs no keyword list, intermediate record of a right token or replay. Actual joins use the rule in `rule.md`. The ID table is local to one operation. Nothing new is saved or imported.

No text or tree change is intended. The same reader decides the pieces and the same settling and trigger code decides the tree. The match changes IDs only. Indentation still runs afterwards. The tests check text, token readings and shapes through the existing editing suites. I did not run a browser or compare every possible tree.

## What came from #3753

I started at the modules head `75f68092eb` and used the supplied patch. I checked remote branches and public GitHub issue and PR records. The local `gh` client lacked authentication. I found no broader replacement already built.

* The single-key check is in `forms_keep_their_ids`. Word IDs and offsets within a word distinguish repeated symbols. The same check covers Paste, Copy, Over and both observed actions of Move. The generated probe checks exercise Paste, Copy and Over. The Move history checks the IDs at the cut and at the paste. Undo restores an earlier snapshot. A wrap can separate the delimiters of a form. Only the split form is excused. Several separately typed keys may change a token and change it back. Stages stop if the actual text no longer has the recorded character positions.
* The bracket generator, the name just before an opening bracket and the bare and probed operand checks from the patch are in `probe_edits`. This also requires the operand to exist after the paste. The example for a paste before a complete form still finds that form and compares its ID.
* The written cases for `fix ` cover the table in #4009 and the incomplete `x]`. They check that the pinned name actually survives. The quick generator can draw a keyword and a suffix inside brackets but cannot be relied on for those exact contexts. The join examples cover `le` before `x`, a prefix with another word, and extending the name to the left of the caret.
* There is no need to thread the old right token through the parser, insertion and settling functions. In the paste law the first delimiter is checked even when later ones have changed. A key checks the original positions and roles of all the delimiters. Both comparisons use the same character rule for single tokens and forms.

## Where the work belongs

* `Reassociate.re:733` already takes forms apart. `original_at` at line 822 already finds a tile at a byte boundary including spaces owed by holes. `preserve_ids` adds the two directions and a reservation table. It uses `Relatives.tokens_before` and `Segment.count_tokens` to locate the affected pieces. `EditIdentity.re:91` restores structural replacements by piece identity and content. It cannot locate a surviving token after a temporary join or distinguish copies by translated position.
* `Segment.re:3152` factors the traversal of `IDs.replace` (line 3152 on the base) into `map_ids`. It still visits released shards in the order needed by replacement. `Segment.map_deep` at line 2995 stops at projectors. ID replacement must reach the syntax of a projector too. `ZipperBase.re:127` already maps segments and ancestor IDs while retaining shared structure.
* `Settle.re:150` already retypes a run when its token boundaries change. After cutting the space in `1 ./x`, the number can take the dot and even the final unchanged word is retyped. This is the zero-displacement use of the same assignment. It also fixes the cut half of a Move.
* `Test_TypingOrder.re:1446` generalizes the character tracking in the former `forms_lost_their_ids` at line 1442 on the base. `Test_TypingJudge.re:474` supplies the history's character origins. Its existing `first_lost_id` at line 535 uses the steps recorded by `stages` at line 374. The old judge tracked words touched by a form and missed single tokens and multiple positions in the same word.
* `Test_TypingOrder.re:4636` combines `gen_case` (667), `pieces` (412), `gen_run` (771), and the delimiters in `Reading`. The local edit generator (1714) does not pair a suffix of a word delimiter with a paste that temporarily completes it. The new generator draws those pairs from the grammar and also selects parts of unrelated programs. It shares the opening brackets with the existing edit and history generators.
* `check_paste` at line 4723 uses `steps_from` at line 1091 for selection and the clipboard cache, and the same offset map as `forms_lost_their_ids`. It pins the destination after copying so that a probe does not itself become part of the copied text. `compare_probe_edit` at line 4953 follows one operand through a sequence. Here the check must find every surviving tile anywhere in the program. It checks the actual probe entry, text and uniqueness of tile IDs. It fails on a refused paste.

## Evidence

The new quick property failed on the unchanged modules editor at seed 42. Pasting `hint ` before the `int` in `(int)` changed its ID. The bracket check lost `abc` in `let x = a[abc`. The table lost `x` in `[x]`. The earlier tests checked forms with several delimiters and did not trace single tokens through these edits.

I planted two mistakes separately. One left the right side with the key-by-key reader's IDs. The other gave the old ID to the last tile to the left of the caret. I compiled each version and reversed its saved patch with `git apply -R`. The final quick property `pasted_ids` caught both mistakes on every seed below. The bracket and table checks failed too.

| QCHECK_SEED | First failure for both mistakes | Surviving probes checked in 1,500 pastes | Edits leaving at least two tiles in 400 histories |
| --- | --- | ---: | ---: |
| 42 | `hint ` before `int` in `(int)` | 1,023 | 1,438 |
| 102 | `end ` before `nd` in `[nd]` | 1,073 | 1,358 |
| 104 | `in ` before `n` in `{n}` | 1,047 | 1,485 |

All three seeds passed after repair. The history check also caught two faults during development. At seed 42 the first version missed the loose closer after deleting `()` from `())` and pasting it back. At seed 104 the cut before the paste changed the ID of `theorems` in `1)./theorems/`. Cutting the space in `1 ./x` shows the same fault. I extended the existing Move example to check both states.

The affected groups ran with slow tests at seed 42 on 16 shards. All 1,113 tests passed, including 5,000 local edits, 1,000 action sequences and 100 cached and plain paste comparisons. Replay the central properties with `QCHECK_SEED=42 bash test/run_node.sh test '^Typing Order: Probe Edits$' 0-33` and `QCHECK_SEED=104 bash test/run_node.sh test '^Typing Judge$' 70-97` inside the test allocation. I left the repository-wide slow run to the coordinator.

## Work counts

I ran the paste families of `bench/hazel_bench.re:228` with `bench/scaling/count_work.js` on the modules base and on the repair. These are V8 block counts for a paste into an empty editor. The term construction counts were identical in both runs.

| Input | Base paste | Repaired paste | MakeTerm on either |
| --- | ---: | ---: | ---: |
| list 64 | 735,836 | 727,016 | 325,506 |
| list 256 | 2,934,359 | 2,892,275 | 1,471,791 |
| tuple 64 | 735,555 | 726,735 | 280,925 |
| tuple 256 | 2,939,539 | 2,897,455 | 1,215,047 |

`Parser.re:34` already checks both boundaries for every splice path. It can return immediately when there are no neighbors and can use the existing grapheme array elsewhere. No text or parser decision changes. With old tiles present, matching scans the two token streams linearly and only maps IDs if some assignment changed. The table does not measure that nonempty case.

The seven paste families in `test/evaluator/Test_PerfBudgets.re:1112` also passed. At 80 lines they remolded 411 tiles for a sum in a module, 31 for an escaped quote, 2,132 for a derivation in a module, 1,475 for a derivation of definitions, 566 for an abstract type in a signature and 326 for each multiline string case. The module sum used 1,611 tiles at 320 lines against a budget of 1,920.

## Quick tests and checks

The 16-shard quick run reported 15,066 tests, no failures and four existing skips (two Statics.Sums examples, an indentation example with an incomplete `if` and a disabled statics property). The three new tests took 0.2612 CPU seconds combined. The paste property used 0.1874 for 12 draws, the written keyword cases 0.0657 and the join cases 0.0081. The widened history law took 0.2000 seconds, the extended probe law 0.1240 and the expanded cut example 0.0743. These last three were already part of the suite. I used three quick histories since ten took 0.79 CPU seconds in a focused run. The slow history law still checks 400.

`make fmt`, `make ci-check`, `make test-quick` and `make ci-test-perf` all passed. All 39 work budgets and 76 scaling families were within their limits. The incremental check passed on the programs and generated edits. The deliberate stale-cache run matched `bench/stale.expected` exactly.
