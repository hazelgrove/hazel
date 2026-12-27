# #2901: counts for the tour

Not part of the pull request's change: take this file away before landing.
Full run at seed 42 (printing and reading suites, slow tests included, 1975
tests). The same suites also pass at seeds 7 and 99.

## Properties

"Cases" is quick run + full-run extra. "Excused" and "thrown away" are cases
where the statement was not asked.

| the statement | cases | really compared | excused | thrown away |
|---|---|---|---|---|
| The print reads back as the program, with or without the space after a closing angle | 855 (every one of them, not drawn; 105 of them in the quick run) | 855 | 0 | 0 |
| No parentheses that close right after a closing angle can be left out | 855 (105 quick) | 599 with such a pair (256 have none) | 52 (the known failing example) | 0 |
| Printing what was read from a print gives the same text, tiles and term | 5 + 50 | 55 | 0 | 0 |
| The same, with other spaces, line breaks and comments | 5 + 50 | 55 | 0 | 0 |
| The canonical text of a print is a fixed point | 2 + 50 | 52 | 0 | 0 |
| Spaced anyhow, the editor reads a printed program, and Menhir reads the same | 300 | 300 | 0 | 0 |
| Menhir and the editor read one print alike | 1000 | 1000 | 0 | 0 |
| A generated program, printed, is read by Menhir as itself | 1000 | 1000 | 0 | 0 |
| What is read at once is the text, each written hole too | 60 + 2000 | 2060 | 0 | 0 |
| Every dynamic id appears in the printed type | 20 + 300 | 320 | 6 cases, one id each | 0 |
| A wholly runtime-derived type has every tile green | 20 + 300 | 320 | 0 | 123 of 423 drawn (full part) |
| A type identical to the static one colours nothing | 20 + 300 | 320 | 0 | 0 |
| A prepared type carries every id that printing it consumes | 30 + 500 | 530 | 0 | 0 |

## Exceptions left

| text | count | verdict | reason |
|---|---|---|---|
| `x ... (m @< Int >)`: the parentheses are not needed | 52 of 855 | to be repaired, not here | dev prints it so too (same lines, read, not run); the print reads right. Repair: parenthesize the operands of `...` at `Precedence.plus`, as its form is read, not at `Precedence.dot`. It changes text that dev prints. |
| `-.` is not among the left operands | 1 operator | justified | it prints as `-0.0 -. m`, an elaborated form that reads as another term |
| a type that is unknown at run time is not compared | 123 of 423 | justified | nothing was learned, so nothing should be green; costs a third of the draws |
| ids of a one-piece malformed label | 6 of 320 | justified | such a label prints as its piece alone |
| `print_reads_back` on an incomplete term checks only that it reads | 2 of 2 | justified | layout decides where a missing closer goes |
| `let _ = (1 in 2) in 3` pinned as unfinished | 1 program | tolerable | TODO(#2856); nobody writes it on purpose |

Gone: three excuses of `print_reads_back` that excused nothing here (#3577
brings their cases and has to revert that commit), and the silent skip of the
whitespace fuzz when the editor could not read a print.

## Planted mistakes

"Before" is the pull request's own tests; "now" the quick tests of this branch.

| mistake | noticed by (now) | not noticed by |
|---|---|---|
| no parentheses before `==` after a closing angle | space-is-free law; one unit test | every drawn law (before: the unit test only) |
| only for `==`, not `==.` | space-is-free law; one unit test | every drawn law |
| none for a label ending in a type application | space-is-free law; one pinned example | every drawn law |
| the right operand is not looked into | space-is-free law; one unit test | every drawn law |
| unary minus is not looked into | space-is-free law | all else (before: nothing) |
| a malformed expression is not looked into | space-is-free law | all else (before: nothing) |
| parentheses before every operator | parentheses-needed law | all else (before: nothing) |
| parentheses in juxtaposition after a closing angle | parentheses-needed law | all else (before: nothing) |
| malformed labels molded without what is around them | three pinned round trips | both new laws, every drawn law |
| variant ids not collected | type id tests | both new laws |
| the test fuzzer respaces inside backticks | nothing | everything |

## What the properties found here

No wrong reading. One thing, unneeded parentheses (the first exception):
`x ... (m @< Int >) + x` and `(x ... (m @< Int >)).a`.

## Not tested

- Terms after elaboration or evaluation.
- A type argument other than `Int`, in the two new laws.
- Menhir's reading of the print without the space (one unit test does, for six terms).
- "A prepared type carries every id" asks the printer's own table how many ids
  are needed; comparing with the ids in the printed segment would be independent.
- Mistakes planted in the generator, in `PadIds` and in `ids_sufficient`.
- Dev was not built or run.

## Two sentences of the description

- "The change also covers type identifiers and spacing around quoted text." The
  product does not change spacing around quoted text; only the test fuzzer now
  leaves backticked labels alone. Right: "It also gives every sum variant the
  ids its printing needs, and keeps the form of a malformed label."
- "Start with `ExpToSegment.sides` and the tests that print, parse and print
  again." Those tests cannot see this fault. Right: "Start with
  `ExpToSegment.sides` and `AfterAngle` in `Test_ExpToSegment.re`."
