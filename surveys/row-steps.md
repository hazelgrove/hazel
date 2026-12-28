# Reading the joined steps

I compared each round with its common ancestor with the first join, then checked the result against the round, first join and finished step below. Line numbers refer to the joined step unless a different revision is given. The test results are from the listed revisions. A loss of test coverage alone does not establish a fault in Hazel.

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
