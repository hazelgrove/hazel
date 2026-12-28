# Reading the joined steps

I compared each round with its common ancestor with the first join, then checked the result against the round, first join and the lower revision actually used. Line numbers refer to the joined step unless a different revision is given. The test results are from the listed revisions. A loss of test coverage alone does not establish a fault in Hazel.

These are three separate series. The row-join tip is #2897 at 8c0407db88. The middle starts from the earlier #2897 at e1de6921ec, and the upper starts from the earlier #2903 at da833bc99d. So a passing upper test does not show that the later lower repairs have landed together. Sections identify the revisions tested.

## #2884 on #2888 · e143d57579

**Two losses from the step below.** In `test/Test_TypingOrder.re:3615–3627` every generated agent edit now separates the operators. Updating `a` in `let a = 1 in a` to `[1,-2]`, `!!true` or `1+-1` is gone from both the update and preview laws (3630–3669). The lower generator drew exactly these junctions. The value table at 3321 and the fast-load table in `test/Test_ParserAgreement.re:833–836` still exercise touching symbols, but neither edits through the agent. The stated reason for spacing does not apply to these examples after #2695.

For `1 : + A`, even in `^^fold(1 : + A)`, the lower law required fast parsing. Now the annotation alone lifts that requirement (`test/Test_TypingOrder.re:3214–3257,5379–5408`). The example explicitly expects fallback. Agreement with typing still counts. The grammar ends an expression annotation before the plus. The compact generator also inserts a gap wherever the first character would join the preceding token (3174), reducing internal collisions, while keeping tight outer junctions.

**Round 35cefaba9f is present.** File loading and agent previews share `Segment.keeps_holes` (1983, callers in PersistentZipper and AgentToolResult at 133). The reader keeps tabs as spaces, line ends, adjacent quotes and the boundary after a probe. The lexer handles non-ASCII names. The grammar keeps the ascription guard and drops the redundant invalid-token guards. The lower multiline rule supersedes the round's one-line restriction. Five multiline examples now require fast loading. Both lexer and editor use Form.is_potential_token. I found no revived separator path or duplicate hole check.

All five ParserAgreement checks and the expanded draws remain (10/20,000, at least 7,000 fast). Only an unclosed quote keeps the quote excuse. The single printed-program law retains 1,000 draws. Both compact laws require 480 comparisons in 800 cases without the annotation excuse. The agent preview and edited-grout examples remain, including fallback for `1 : Int y`.

At 42 all 148 quick tests selected in ParserAgreement, AgentPersist and the two EditedGrout suites passed. At 12884 MenhirFuzz passed both runs including 1,000 full draws.

## #2894 on #2884 · 335f87553e

**Unresolved survey conflict.** `COUNTS.md:1,104,215` contains both tours inside Git conflict markers. For example the counts for `module ?:Int` share a file with the preceding parser counts. This is outside the program and tests. #2895 removes the file.

**All repairs and tests in 8c9ab30f02 are in.** The lower step did not handle the missing name in `1 : { module ?:Int }`. Segment.re:967–988 continues a concave module pattern only for a written or agent hole. ExpToSegment drops the three redundant wrappers and the single-piece type-binder special case. A labeled sequence stays one member, as in `{ a=(1; 2); x }`. The nested-type scaling allowance stays out.

The new ModulePrinting file and registration match the round. The two laws cover printing and typing, including the sequence inside `use Int in (let z = 1 in (1; 2))`. The negative case `1 : { x y }` remains. AST.re:1059–1066,1243–1270 adds expression and module members and nonempty signatures with alias binders. MakeTerm checks actual tile ids, including projectors, and excuses a judgment only for a shared id. The lower split of `!!!` explains the use of `===` for the unknown operator in Test_MakeTerm.re:517–524. I found no competing rule, restored deletion, smaller count or wider exception.

At 42 all five ModulePrinting tests passed, including both extended tables. At 12894 all 109 MakeTerm tests passed, including 800 full editor-action cases.

## #2895 on #2894 · e8f86e32ca through a1a8aff4c9

**All of 331d832240 is accounted for.** The printer no longer adds parentheses to parentheses. The type on a signature's final pattern can stand bare, with protection for a leading plus and a hole. The lower rule for a definition on the right of a module item still permits `{ module M = let x = 1 in x; 3 }`. The three wrappers and lone binder case removed in #2894 stay out. I found no duplicate rule.

The new Parentheses suite replaces the removed tables as in the round. It keeps the examples, the witness for each of five exceptions, module chains and items, and 20/1,000 nested draws. Test_Printed reads the actual print without collapsing doubled parentheses and still checks the pair with its own print. The inspector, explanation, error, type, evaluator and settling expectations follow the new grouping, including `fun x:? -> x`.

The follow-up matters. Test_Parentheses.re:571–581 still compares 6,838 prints with 283 grammar refusals. Four pairs move from necessary to existing exceptions (three to looser forms and one to sums). No exception predicate grew. The lexer now uses the lower symbol split via FastParse. The follow-up also fixes the labeled type expected by CursorInspector.

At 42 all 782 selected quick tests passed across the suites above. At 12895 all five Parentheses tests passed including the exhaustive table and 1,000 nested draws, 892 read by Menhir.

## #2896 on #2895 · 45879a230a

**Lost checks.** Try `1 : Int === - 2` and its own print `1:Int === ? - 2`. At a1a8aff4c9, test/Test_Printed.re:618 checked the equality biconditional for the generated pair and again for the first program paired with its print. Lines 944–960 now check only the generated pair, as in the round. The new first-print check (646,915–939) can excuse this missing operand and asks a different question. Quick sizes lose 3 (formerly line 630), though draws rise from 3/500 to 10/1,000 and full sizes stay. The first-print law adds 20/1,500.

The exact seed 116 walk for `:\n2():i` (a1a8aff4c9, test/Test_RoundtripFuzz.re:552–570) disappears. The shorter `:1()l` and `:2():i` at 469–479 exercise the call, without that newline. Seed 108 does get a replay at 623. The general walk now rejects any lost bracket. The remaining `if)t` check at 423–439 verifies the class of difference, no longer the exact returned string.

**Round 6ce6763c57 is present with adaptations.** MakeTerm keeps the unknown operator. ExpToSegment takes its sort from the left piece, protects open type operands and preserves calls, adjacent prefixes and binder brackets. It composes with #2895's last-type rule. The lower hint check at ExpToSegment.re:3702–3718 already protects an exposed test in `hint (test false end) test true end`. The broad hint wrapper stays out.

The marked holes, bare function at the end of a member, malformed abs binder, typed regressions, type-color restriction and first-print tables survive. The lower lexer splits `!!!`, so `===` takes its place as a single unknown operator in the generator and examples (Test_Printed.re:265,994–1000,1079). The exact bang run loses that draw. `1 : 2().a(1)` becomes a positive case and projection alone no longer excuses a call. I found no restored deletion or competing rule.

At 42 all 200 selected quick examples and laws passed in ExpToSegment, operator operands, Printed and edit regressions. I also passed the exact seed 116 actions to replay_case in memory in place of seed 108. All 15 replays passed, so the missing test hides no failure here. At 12896 all 75 Printed and TypToSegment.Ids tests passed. The first-print law tried 1,500 cases with 12 excuses, and equality tried 1,000.

## #2897 on #2896 · 8c0407db88

**Failed law.** `:u t(A+a)` prints as `:u t A + a` and the text types back as a different program (test/Test_RoundtripFuzz.re:1179–1180, 1237–1303). Seed 12897, Round-Trip: Printed Programs 16, shrank to `: u t ( + A( a =  ) + a )`. I tried shorter inputs through the same broken_promise in memory. Neither the label nor its missing value is needed. `:u t(()+)` fails too. I have not established which revision introduced the fault.

**The exclusion outlives its example.** `let ( x = ( x.a , b` is gone from the negative tests (2fb48580e7, test/Test_RoundtripFuzz.re:1398). The joined file still discards unfinished patterns as well as unfinished type binders at 1325–1336 and 1426–1435. Neither the step below nor another assertion supplies the missing pattern example. Two more original inputs, `x x.a -> x.a` and `f @< rec (t -> poly t -> a >` (1394,1399), give way to `? ? : ? f @< Int` and `test typfun ( t -> module M = ? in 2.5 end` at 1488–1496.

**A wider excuse.** Test_Printed.re:733–741 now searches type-pattern holes too. In memory I compared known_open with and without that callback. For `typfun a + -> 1` it changes from false to true. The missing operand can now excuse a first-print mismatch anywhere in the program (747–756, 856–861). The earlier traversal did not visit those holes. Test_LongSegments.re:8–24 still uses 12,500 pieces but reserves fewer stack slots (26 × 32,500 instead of 14 × 65,000) to leave room for Node to enter the test.

**Source and laws.** MakeTerm preserves stranded forms and their spacing. Completion remolds without re-reading `rec` as a name in `1 : (a > (rec` (CanonicalCompletion.re:2221–2241). The lower holds_other_sort and paren_typ_beside absorb the round's holds_terms rule, including bad sum entries. The printer adds the binder token test, last pieces before an absent delimiter and item protection, including signature annotations at ExpToSegment.re:1853–1863. I found no second rule or restored PrintedHoles pass.

Both six-part laws, the 150/400 full draws, the 200 unfinished minimum, and the needed-parentheses examples survive. The earlier walk still checks 200 cases. The generator and stray-operator table use `===` for one unknown operator in place of the now split `!!!`, as does `fun x : Int + "s" === 1 -> 1` in Test_ExpToSegment.re:3838. The missing-in example at 3843 no longer expects trailing blanks after the final item.

At 42 all 74 quick HoleOperators and Printed Programs tests passed. I separately fed the three displaced negatives above to the existing test in memory at 42. All three now keep every promise without excuses, so their old negative assertions fail. At 12897 the unfinished law passed 400 cases after 30 exclusions. Only the finished law failed.

## #3605 on #3587 · row-upper b6923e91c4

No loss or regression found against 172e73cf25. Indentation, caret restoration, spacing and comments survive. Indent and Spacing use the same completion and second-pass check as Pretty, now on the final result. The lower dot guard still keeps `-1 .x` separate. The complete corpus fixture matches byte for byte. The examples and three laws keep their cases and thresholds. The generator adds a padded opener and a deeper continuation. The old list-closer failure now checks every caret for success.

At 42 all 163 Format reading and PrettyPrint tests passed, including the corpus. At 13605 the 34 Format reading tests passed, with 394 of 400 layouts accepted, 400 caret and 200 spacing cases.

## #3587 on #3585 · row-upper 11d94a8390

**Less in quick runs, as in the round.** Try `(if true then 1 else 2).abc` at width 3. Test_TypForms.re:940–961,1331–1345,1547–1585 samples every sixteenth width instead of every third for types, omits the four operand contexts in quick runs and takes five shapes for projections and module items in place of the whole sweep. Test_Abbreviate.re:170–176,394–408 moves sweeps over sources longer than 40 characters to Slow, including the 20-number list. Lines 1680–1691 sample eight color widths instead of 44. The full runs retain the cases and enforce exact width limits.

I found no dropped repair, duplicated rule or further weakening against aeebfd224a. The new search tries the first item without a count before omitting it. At nine columns 10,000 integers now show `[0, …]`. The all-omitted check still runs on 10,000 records. The string law adds 100 draws. The lower TypingWork interface already matches.

At 42 all 308 Abbreviate, AbbreviateCuts and TypForms tests passed, as did PerfBudgets 0 separately. At 13587 the value-width law passed 4,000 full draws, including 2,312 partial cuts.

## #3585 on #3577 · row-upper dea12d4352

**Fewer actual joins are required.** For a short input such as `x`, reading one piece cannot expose a broken join. The lower Test_ParserPieces.re:134–197 redrew up to 200 times to get a cut on every case. Lines 308–337 count uncut texts too. Quick runs need no cut (QuickAndSlow.re:77–90). Full expression programs now require 10 cuts among 30 instead of 20 cut examples. Quick module bodies also drop from fuel 2 to 1 for both expressions and types (287–301,1316–1322). These changes are in the round. The comparison itself is stronger, including selections and owed spaces.

I found no lost repair or duplicate rule against f24726579e. The pending-stack shortcut stays out. The lower splice transfers a probed hole to the first operand. The `a¦b ; c ` insertion used holes_first in the first join too, through same_pieces. The operators test includes the duplicate space example. The `^x::^x ` edit stays unexcused. The corpus compares file typing with Menhir before accepting a probe's typed weave.

All 152 pieces, known exceptions and MenhirCorpus tests passed at 42. Actual cuts were 163/220 token streams, 90/300 derivations, 122/180 module streams and 20/30 printed expressions. At 13585 cases 46–51 passed, including 400 paste positions and 120 multiline cases.

## #2899 on #2898 · row-middle 9e40291c5c

No loss from e1949bccf4 in the unfinished-print repairs, examples or three laws. The missing-delimiter pass and crossed-parenthesis check use one set of written ids (ExpToSegment.re:5650–5662). `f @< a\nx.a | x => x.a` moves from known changes to a positive check beside `let z = type T e 1` (Test_ExpToSegment.re:4503–4512). Signature exclusion moved out of is_exception with the same recursive scope.

The separate 40-walk law is narrower than the round's copy. Test_RoundtripFuzz.re:306–342 skips any colon, even `x : Int`, and multiline inputs with open brackets. Both 497ffdaf95 and 436622e369 already do this. The round never changed that law. No new exclusion or restored deletion appeared here.

At 42 all 103 quick IncompleteLayout, Printed Programs and edit replay tests passed. At 12899 all three new laws passed. They compared 394/400, 24/24 and 399/400 accepted inputs.

## #2901 on #2900 · row-middle 49af364e8f

No lost draw established. The shared whitespace generator protects quoted labels, but the previous minimal label generator drew only x and y (AST.re:145–154,835). It adds comments to MenhirFuzz, which now fails on editor refusal.

All changes of 3adb6eda02 are present. No competing rule or restored deletion found. Both closing-angle laws include every binary operator. The allowance for `x ... (m @< Int >)` is unchanged from the round. Both 50-case checks still compare text, tile ids, pieces and annotated terms. Type laws retain 300/300/300/500 full draws and add quick runs.

At 42 the 57 Property and operator-hole tests passed, including both full operator tables. At 12901 MenhirFuzz passed 300 draws.

## #3577 on #2903 · row-upper 815e44b915

**Failed display law.** `let f = fun x -> x in 1:x` displays as `let f = fun x : (?) -> x in` then `1 : x`. The editor reads another program (test/ReadBack.re:402–426). Seed 13577, Shown programs read back 8, failed on draw 131 with a recursive pair and `(theorem d = 2 in _):x`. I passed the smaller input to the same check in memory with the failing switches. Casts, fixpoints, bodies, clauses, filters and tables were on, implicit quantifiers and inline off. This establishes a disagreement, not its first revision.

**A missing reader can count as success.** With `^^fold(())`, ReadBack.re:435–444 removes the editor, then counts success by the remaining readers as “read by all three”. Even a string containing those characters triggers the filter. For elaborations Test_ShownReadsBack.re:167–177,260–283,310–316 drops programs over 1,500 annotations and asks for 75% read by all. The lower test required 85% each from Menhir and FastParse, and always checked the editor (b65c2859f3, Test_ReadBack.re:1241–1267). Quick elaborations fall from 16 to 8 and the 200 full cases now include type errors. Step and result laws add 100 each. Quotation grouping and ill-typed types can compare as text.

The lost-keyword excuse is wider than items. For example `let x = "let"` losing the string contents to `let x = ""` would pass the token fallback on an incomplete term. ReadBack.re:138–142,193–201 removes every substring spelling let or module. The previous incomplete-term test was weaker still.

These limits are in 7893a9dcb4. I found no dropped round change. The existing fixpoint check uses printed pattern equality after removing inserted casts. The stranded type binder survives and the lower dot spacing and example already match.

All 46 quick ReadBack, display and flat-print tests passed at 42. At 13577 only the elaboration law failed. The step, result and hiding laws passed.

## #2903 on #2902 · row-middle 7bf236ec12

**One round rule left out.** For `case x ( | a => 1 end`, 02bea7cb69 keeps a lone implied operand after a written opener when the next operand is empty (src/haz3lcore/pretty/ExpToSegment.re:5491–5503). Test_ReadBack.re:1004 expected `case x(? | a => 1 end`. The join expects `case x( | a => 1 end` at 1000. The lower step already omits that hole at a missing boundary (5f1aeb7563, ExpToSegment.re:5565–5566). The joined rule at 5241–5255,5562–5578 retains that behavior and the round's treatment before an operator. The result avoids inventing a question mark. I found no competing rule.

**Reduced coverage.** The random gap after the last real token of `x # c # ` is no longer drawn directly. Test_ParserAgreement.re:115–120,217–236 and Mistyped.re:149–150 attach gaps before tokens. A trailing empty token can still carry a gap. The found table moves to Slow (621), as do the exception examples in Test_TypingOrder.re:876, unfinished stack tests in Test_LongSegments.re:127–138, two edit replays in Test_RoundtripFuzz.re:476,521, unclosed cases in Test_MakeTerm.re:2174–2192 and printer cases in Test_ExpToSegment.re:539,4990,5054–5074. Printed equality and changed-word quick draws fall from three to two (Test_Printed.re:687 and Test_TypingOrder.re:2415), with full counts 500 and 3,000 unchanged.

The guest forms, quoted pieces, laws and remaining examples are present. Five negative examples become positive checks, including `typfun t (let A = 1 in 2)`. The blanket type-name exclusion is gone.

At 42 all 125 ReadBack and IncompleteLayout tests passed. At 12903 all 53 invalid-input tests passed. The invalid-input law tried 200 inputs at each seed.

## #2902 on #2901 · row-middle 5f1aeb7563

The round itself relaxes the parser laws. For example, in ``x. <<1 ? `DivideByZero`>>`` the field loses its error mark before comparison (test/Test_Menhir.re:302–325). At 225–300 and 335–368 a Menhir Failure can pass if the print reads after replacing invalid tokens and tests inside hints with holes. That checks the simplified program, without isolating the cause of refusal. The two independent 1,000-case laws at #2901 test/Test_Menhir.re:197,245 become four checks on the same 25 quick or 1,000 full programs at 444–487. Printed core equality replaces the separate normalized AST comparison. The editor must read every print back.

I found no lost repair, example or law from 9a722532e3. The general generator keeps #2901’s depth bounds. A separate rare draw supplies eight tenths of quick cases and one tenth of full cases with full-run coverage targets. #2898 already encloses literal fields. The combined prefix rule keeps #2900’s negatives, including `(x.a !!! -1)(y)` (test/Test_ExpToSegment.re:4591–4623). Menhir already declines the comma after `in`. The conversion checks for `f(_)` and `a ... b` now compare the terms, and indicated tuples retain their indication. No competing rule or reversal found.

At 42 all 453 selected tests passed. At 12902 the printed-term suite passed, with 18 of 1,000 prints left to the editor.

## #3649 on #3634 · row-upper 55e3b22075

Quick coverage falls in several places. The cut law keeps #3585’s 3 quick, 30 full and 35% floor in test/Test_ParserPieces.re:1291–1293 against 5, 20 and 40% in 51a3584f64:928–930. For example a cut inside `{module M : T}` need occur in neither sample. Against #3634, test/Test_Printed.re:80–163 drops expression normal forms from 300 to 200 and type shadowing from 300 to 140 quick, with new pattern and type checks. test/evaluator/Test_Evaluator_Incremental.re:2573–2589 drops comparison checks from 200 at size 8 to 50 at size 2 plus 50 member cases. Test_Evaluator_ProgramEntries.re:36–56 drops expression size from 12 to 8 and replaces three quick statics programs with 100 grammar draws. Full counts stay up and module types return. The fixed sample checks constructor coverage across generators together.

Every round repair and example is accounted for. ExpToSegment.re:5243–5264 keeps the juxtaposition check for `(x zz@<Int>\n==. x`. It drops crossing parentheses before inserting line breaks. Test_ReadBack.re:105–121 rejects non-layout regrouping even though the lower counter alone allowed 2%. At 1308–1363 the line after unfinished `type`, adjacent units after `rec` and application before equality must now succeed. Missing semicolons remain exposed. Test_Menhir.re:2753,3437–3444 tests member conversion alongside singleton conversion. The earlier display exceptions survive in Test_ShownReadsBack.re. No duplicate repair or revived rule found.

All 263 selected tests passed at 42. The conversion suite passed at 13649 including 200 signature cases.

## #3634 on #3605 · row-upper 3c08fda6f5

The editor fuzz drops from 40 to 5 quick edit sequences (test/Test_MakeTerm.re:188–190), still 800 full. It checks completion as well as repeated parsing. Explicit keystrokes such as `[f ^^probe(1 + 2), ` at 549–592 cover nested holes. Against the round branch, the separate caret call comparison on lists of 50 and 500 items (feb41a8202 test/evaluator/Test_PerfBudgets.re:1205) is absent. This predates the round diff. The lower scaling test at bench/scaling/scaling.re:564,755–764 enforces the same doubling limit on allocated blocks. Extra calls without allocation could escape it.

All changes of the round are in. CompositionGo.re:606–636,760–776 shares the pending-binder rule between text and tile scans. It names `eval` in `let (eval, x) = (1, 2) in`, and lets `let π = test true end in` through by using operand and bracket predicates. Test_AgentTools.re:4639–4689 keeps the three original completed patterns alongside Unicode and spaced brackets. Test_ExpToSegment.re:58–82 compares all four lone pieces and Test_MakeTerm.re:593 checks nested tiles. The cold MakeTerm cap is 800,000 calls on 100 lets, now measured first to avoid unrelated evictions (Test_PerfBudgets.re:1081–1089,1154–1160). No restored scan or competing rule found.

At 42 all 209 selected quick tests and the three cold editor budgets passed. At 13634 all 113 MakeTerm tests passed including 800 edit sequences.

## #2900 on #2899 · row-middle bddcde12c8

One generated skeleton changes. Test_RoundtripFuzz.re:768–778 inserts a nested module into every draw of the former `{ let (x) = (1) ; type T = (Int) ; x }` template. That exact shorter draw is gone from this choice. Other operands and prefixes expand.

All of 4b416d3f5b is present. PrettySegment.re:350–368,1213–1249,1439–1476 shares the dot and sign decisions before measuring and during layout. It keeps `1 .x` apart and `- -0` distinct. ExpToSegment.re:2374–2390 adds the negative field case alongside #2898’s closed fields. Test_ExpToSegment.re:374–378 keeps the special floats with `t. (1.5)`. No bare literal exemption returns. The skipped negative integer now runs.

The new laws retain 12/600 and 10/1,000. Test_PrettyPrint.re:190–228 only excuses a second format for whitespace changes with an internal line break and requires 700 comparisons. The two earlier formatting faults are pinned, including `[      1 ] + 2` at width 20.

At 42 all 91 selected tests passed including 600 negative placements. At 42 and 12900 all 1,000 sign cases compared the second format without an exception.

## #2898 on #2897 · row-middle b6082201f2 through 497ffdaf95

**Capture in the first join, fixed in the follow-up.** Try `let t = ((x)=1, 3) in let x = 2 in t.(x)`. The receiver’s free x can acquire the later value 2. The round closes the whole dot (b6082201f2 src/language/dynamics/transition/Transition.re:1366–1372). Conversely `let x = 2 in ((x)=1, 3)` still displays x at b6082201f2 (test/Test_ExpToSegment.re:409–420). At 497ffdaf95 Transition.re:635–646,1318,1390–1408 substitutes only inside computed labels where they occur. The whole-dot closure is gone. Test_ExpToSegment.re:410–439 compares Run with stepping, including an outer x, checks the printed 2 and still gets 3 for `let x = 2 in ((x)=1, b=3).b`.

The other repairs and tests from dc8770f379 survive. ExpToSegment.re:2373–2391 protects a closed field, including unit and literals, without doubling parentheses. Lines 3454–3456 consult the binder mark retained by Exp.re:700 and MPat.re:90–98. Test_ExpToSegment.re:371–407,441–450,1106 retains the special floats, the stuck projection, the known unfinished module failure and the direct lowercase check. The laws at 5391–5407 still take 1/40 and 8/500, with both bare and parenthesized projections. No competing rule, wider exception or lost draw found.

At 42 all 84 selected tests passed on each revision. The two laws passed 40 and 500 full draws at 12898 on b6082201f2 and 13898 on 497ffdaf95. The original tests passed even with the capture because they did not compare the printed receiver across shadowing.

### Checks across the series

I ran the quick suite once on the upper tip 55e3b22075 at 42. Both shards passed, 10,844 tests in total. The read-only format check and ci-check passed. To fit 6 GB I built first and ran the performance checks separately. All 32 budgets and 37 scaling families passed. Incremental evaluation agreed on 131 programs and the deliberately stale run gave the expected differences. I did not build a new merge of the three tips.
