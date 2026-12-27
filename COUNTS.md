# #3577: what its tests say, and what they compared

Counts are from a full run at seed 42. The same tests pass at 7 and 99 too.

## The properties

| statement | cases | really compared | excused | thrown away |
|---|---|---|---|---|
| What a display shows of a program **after elaboration** is read, by every reader, as the program without what the display hides, and that prints the same again. | 200 | 200, of them 56 with a type error; 196 read by all three readers | 3 (ill-typed type) | 0 |
| The same **after 1 to 30 steps**. | 100 | 100, 35 with a type error; 100 read by all three | 3 (ill-typed type) | 0 |
| The same for the **result**. | 101 | 100, 23 with a type error; 99 read by all three | 0 | 1 (too large, or no end in 20,000 steps) |
| A display hides of a program only what its switches say: casts, fixpoints, filters, left-out quantifiers. | 401 | 400, 128 with a type error | 0 | 1 (same reason) |
| The print of whatever is typed has all its tokens, reads back as the same program (what is in its holes compared as text), and prints the same again. | 200 | 200 for the tokens, 194 for the rest | 6 (missing delimiter) | 0 |
| The same text printed over several lines, where a delimiter is missing. | 85 of those 200 | 85 for the tokens, 84 for the grouping | 1 (layout) | 0 |
| Where an operator is missing between two operands of an item of a module or a signature, both stay in that item. | 30 | 30 | 0 | 0 |
| Deleting a semicolon keeps every definition of a module. | 150 | 150 | 0 | 0 |

The readers are the editor (typed key by key; pasted above 1,500 characters), FastParse and Menhir. FastParse and Menhir may
decline only a program with a quotation or with a type error.

Quick runs draw 8, 4, 4 and 16 cases for the first four. The whole new suite takes 1.6 s in one process, start included; alone in
a process each law takes about 1 s, nearly all of it start. By that difference the four add about 0.8 s.

## The exceptions that are left

"Wider run" is eight other seeds of the four display laws (3,200 programs compared), and twenty seeds of the typed text (4,003 texts). Both
ran before the last change of a generator (`-true` in front of a program).

| exception, bounded to | at 42 | wider run | verdict | reason |
|---|---|---|---|---|
| a quotation put in another by evaluation: the quotation alone is compared as text | 0 | 1 | to be repaired | parentheses are lost, `(6 + 4) * 2` shows `6 + 4 * 2` |
| an ill-typed program: its types alone are compared as text | 6 | 13 | tolerable | statics puts holes of its own into types |
| a text with `^^fold(())`: the editor alone is not asked | 0 | 2 | to be repaired | typed, it is no fold; pasted, it is |
| a missing delimiter: grouping and second print, not tokens | 6 | 116 | tolerable (#2856) | line breaks decide where the form ends |
| the same over several lines, by layout | 1 | 82 | tolerable (#2856) | the same |
| grouped otherwise, not by layout: at most 2 % of the cases | 0 | 11 | to be repaired (#2856) | parentheses around a hole's piece read as a call |
| a hole's later piece that opens with `(`: grouping, not tokens | 0 | 10 | tolerable (#2856) | no text reads as that hole |
| `let` and `module` as items after a type without `=`: only these two words may go | 0 | 1 | to be repaired | no form for a `let` alone among expressions |
| spellings: a float's minus, a capital name, a negative literal | not counted | not counted | justified | only statics tells them apart |
| a module's definition is read as a `let` | not counted | not counted | justified | elaboration made it one |

Gone: programs with a type error thrown away; FastParse may decline up to 15 %; the crash-only cases; a stray keyword in a hole;
an item without an expression; everything lost where layout counts.

## Known failing, each a named example with its text

All are older than this round.

- "a quotation put in another loses its grouping": `let $a = of_alfa_exp 6 + 4 end in of_alfa_exp $a * 2 end` shows
  `of_alfa_exp 6 + 4 * 2 end`. `dev` too. It takes a case in `ExpToSegment.parenthesize` for each form of a derivation term.
- "a folded () is no fold when it is typed": `^^fold(())`. It takes a change in how `()` is molded while the call is unfinished.
- "items after a type without its =": `type T { let x; let y } in 1` prints `type T { x; ?; y; ? } in 1`.
  It takes a form for a `let` alone among expressions in MakeTerm.
- "grouped otherwise without a delimiter" (#2856): `type y = (rec a () () in 1`; `(() zz@<()>⏎==. ()`;
  `theorem x ) = 1 in 2`, printed `theoremx) = 1 in 2`. It takes a print of holes that no reader takes for a call.

Outside these suites: `MenhirCorpus` fails in full runs on `cards.hz`, `probes.hz` and `tables.hz` (Menhir and the editor read them
differently). It fails the same at the merge base `1e9c50bc8b`, and passes on `dev` and on the pull request's present head `077db78c8e`. So the
row has it repaired already; which change did it was not looked for.

## The planted mistakes

22 of the reader's mistakes, each in its own copy, at seed 42. All are noticed.
Run: the laws above, and the quick tests of ReadBack, ExpToSegment, MakeTerm, Printed and MenhirParser.

| mistake | noticed by | not noticed by |
|---|---|---|
| m01 a pattern's type always hidden | elaboration, steps, result, hides, typed text, examples | item, semicolon |
| m02 a function's type always hidden | hides, examples | the other laws |
| m03 every fixpoint in a `let` hidden | hides, 1 example | the other laws |
| m04 `0.0 -. x` for a negation | hides, 2 examples | the other laws |
| m05 filters never shown | hides, examples | the other laws |
| m06 `pause` printed as `hide` | elaboration, steps, examples | result, hides |
| m07 no parentheses after a minus | elaboration (since `-true` is drawn), 2 examples | the other laws |
| m08 every cast on a constructor hidden | elaboration, 1 example | hides, steps, result |
| m15 quantifiers always hidden | hides | all else |
| f1 this round's repair of `fix` taken out | steps, result, 1 example | elaboration, hides |
| f2 this round's repair of `rec` taken out | 1 example | every law |
| r04 `use` after a dot | 1 example | every law |
| r05 the cast on a recursive binder | 1 example | every law |
| r07 a missing operator stays in the definition | 1 example | every law |
| r09 an expression where a name should be | typed text, 2 examples | the other laws |
| r11 a gap in a signature is one item | item | all else |
| r14 the element type of a list | elaboration, steps, result, 1 example | hides |
| r15 a labeled entry beside a gap | item, 1 example | the other laws |
| r18 only a hole's first piece gets parentheses | 2 examples | every law |
| r19 a gap looser than a semicolon | semicolon | all else |
| r20 parentheses of a binder | 1 example | every law |
| r21 two casts | 1 example | every law |

The reader's other mistakes (m09 to m13, r01 to r03, r06, r08, r10, r12, r13, r16, r17, r22) were not planted again.

## What the properties found here

- `let (f, g) = (fun n -> if n < 1 then 0 else g(n - 1), fun n -> f(n)) in f`: the result showed
  `let (f, g) = fix (f, g) -> (…) in g` with fixpoints hidden. Now `let (f, g) = (…) in g`.
- `f @<⏎[Void],⏎y (Nat,⏎(rec ?⏎-> `y`), String, SInt >`, typed, printed the type as `` ?(?  `y`) ``. Now `` ?(rec ? -> `y`) ``.
- Also `(1).b` was shown as `1.b`, which reads as an invalid token; repaired by the row's own change, taken over.

## Sentences of the description that are not true

- "A new law checks that what they show is the program." It checked only the elaboration. Now: *Laws check this for the program
  after elaboration, after any number of steps, and for its result.*
- "It elaborates random programs without errors." Now: *It runs random programs, about three in ten with a type error.*
- "The full test draws 200 programs, and each display setting (casts, fixpoints, left-out quantifiers) by itself. It passes at ten seeds. The
  quick test draws 16." Now: *The full tests draw 200 elaborations, 100 steps, 100 results, and 400 programs for what is hidden, with
  every switch of the display. The quick ones draw 8, 4, 4 and 16.*
- "The Menhir parser must accept everything that is shown without a quoted derivation." Now: *FastParse and Menhir must accept every
  program that is shown without a type error and without a quoted derivation.*
- "What a display leaves out is decided by one function that the printer and the law both call." True of the printer. Now: *A second law,
  written apart from that function, checks that it leaves out only what the switches say.*

## What is not tested

- Programs over 1,500 nodes, or over 20,000 steps; types cut with `…`, whether only the cut is missing.
- What a folded body or a folded clause stands for, beyond that it unfolds to the same program.
- Whether the shown text runs to the same value: elaboration has dropped its `type` declarations, so it is no program of its own.
- The order in which the user picks steps: the law takes the first one offered each time.
- Livelits in shown programs, and the page itself in a browser.
