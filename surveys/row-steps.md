# Reading the joined steps

I compared each round with its common ancestor with the first join, then checked the result against the round, first join and finished step below. Line numbers refer to the joined step unless a different revision is given. The test results are from the listed revisions. A loss of test coverage alone does not establish a fault in Hazel.

## #2884 on #2888 · e143d57579

**Two losses from the step below.** In `test/Test_TypingOrder.re:3615–3627` every generated agent edit now separates the operators. Updating `a` in `let a = 1 in a` to `[1,-2]`, `!!true` or `1+-1` is gone from both the update and preview laws (3630–3669). The lower generator drew exactly these junctions. The value table at 3321 and the fast-load table in `test/Test_ParserAgreement.re:833–836` still exercise touching symbols, but neither edits through the agent. The stated reason for spacing does not apply to these examples after #2695.

For `1 : + A`, even in `^^fold(1 : + A)`, the lower law required fast parsing. Now the annotation alone lifts that requirement (`test/Test_TypingOrder.re:3214–3257,5379–5408`). The example explicitly expects fallback. Agreement with typing still counts. The grammar ends an expression annotation before the plus. The compact generator also inserts a gap wherever the first character would join the preceding token (3174), reducing internal collisions, while keeping tight outer junctions.

**Round 35cefaba9f is present.** File loading and agent previews share `Segment.keeps_holes` (1983, callers in PersistentZipper and AgentToolResult at 133). The reader keeps tabs as spaces, line ends, adjacent quotes and the boundary after a probe. The lexer handles non-ASCII names. The grammar keeps the ascription guard and drops the redundant invalid-token guards. The lower multiline rule supersedes the round's one-line restriction. Five multiline examples now require fast loading. Both lexer and editor use Form.is_potential_token. I found no revived separator path or duplicate hole check.

All five ParserAgreement checks and the expanded draws remain (10/20,000, at least 7,000 fast). Only an unclosed quote keeps the quote excuse. The single printed-program law retains 1,000 draws. Both compact laws require 480 comparisons in 800 cases without the annotation excuse. The agent preview and edited-grout examples remain, including fallback for `1 : Int y`.

At 42 all 148 quick tests selected in ParserAgreement, AgentPersist and the two EditedGrout suites passed. At 12884 MenhirFuzz passed both runs including 1,000 full draws.
