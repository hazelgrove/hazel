# Counts for the tour: #2902

Not part of the pull request's change. Full run at seed 42 unless said otherwise.
"The fast parser" is Menhir; "the editor" is the editor's own parser.

## The properties

One law, "Printed programs read back, alike in both parsers" (`test/Test_Menhir.re`), draws a
program, prints it, and asks these four things. A failure names the property and the text.

1. The editor reads the print of a program as that program.
2. If the fast parser reads the print of a program, it reads that program.
3. If the fast parser reads the print of a program, it reads what the editor reads.
4. If the fast parser gives up on the print of a program, it reads that of the same program
   without the reasons to give up (a token of no sort; a `test` inside a hint).

It takes the place of the two generated laws of the pull request and the third one of the reader.

| Property | cases | really compared | excused | thrown away |
|---|---|---|---|---|
| 1 | 1000 | 1000 | 0 | 0 |
| 2 | 1000 | 978 | 22 (given up) | 0 |
| 3 | 1000 | 978 | 22 (given up) | 0 |
| 4 | 1000 | 22 (the others were read) | 0 | 0 |

Given up at other seeds: 18 at 7, 18 at 99. The quick run has 25 cases, 8 in 10 of rare forms.

How many of the 1000 have a form that the pull request is about (the law fails below the minimum):

| Form | seed 42 | 7 | 99 | minimum |
|---|---|---|---|---|
| an ascribed member, `{ x : A }` | 27 | 22 | 18 | 5 |
| a constructor's name as a label, `(A=1)` | 54 | 62 | 53 | 30 |
| `+ Void` | 9 | 17 | 12 | 3 |
| a field that is no name, `x.(fun y -> y)` | 67 | 56 | 58 | 30 |

## The exceptions that are left

| Exception | text | count | verdict | reason |
|---|---|---|---|---|
| the fast parser gives up for a reason | `? : ^w^ -> ()`, `? : ^w^ ... Int`; a `test` inside a hint | 22 of 1000 | justified | only slower; the token or the inner `test` has to be the reason, else the law fails |
| `gives_up_on_each_test` | `(1,)`, `x : + A + B` and the like | the listed texts | justified | only slower; bounded to the texts |
| `unmark_fields` | a field that is an error mark | 1 of 3000 (the reader's count) | justified | the mark does not print; not a user's text |
| `same_reading` ignores parentheses and projectors | `(1)` and `1` | all of property 3 | tolerable | grouping only; hole tokens are compared by 1 and 2 |

Gone: the excuse for any failure in a program that has an invalid token anywhere (38 of 100 full
draws had it), and `dots_take_names`, with the repair of the printer.

## The planted mistakes

"Law" is the law above. In the quick run each was tried at seeds 1, 2 and 42, in the full run at 42.
The full runs had 2 rare programs in 15; the law now has 1 in 10 of them.

| Mistake | noticed by | not noticed by |
|---|---|---|
| M01 no constructor names as labels | law, quick and full; 1 example in full | the quick examples |
| M02 gives up on an ascribed member | law, quick and full; 1 table, quick | |
| M03 gives up on `+ Void` | law, quick and full; 1 table | random texts |
| M04 the editor splices `+ Void` | law, quick and full; 1 table, quick | |
| M05 module item not unmarked | 3 examples, quick | law |
| M06 one-entry label only for names | 1 example, quick | law |
| M07 deferral not unmarked | 1 example, quick | law |
| M08 argument slot loses its mark | 2 examples, quick | law |
| M09 argument list not unmarked | 1 example, quick | law |
| M10 the outer mark is dropped | 1 example, quick | law |
| M11 `x : A` as a member loses the type | law, quick and full; 1 table, quick; random texts | |
| M12 a constructor label in lower case | law, quick and full; random texts in full | the quick examples |
| M13 an invalid member loses its token | 2 examples, quick; random texts in full | law |
| M14 a labeled `_` does not defer | 2 examples, quick; random texts in full | law |
| M15 `f(_)` is an ordinary application | 5 examples, quick; random texts in full | law |
| M16 gives up on every type with a leading `+` | law (property 4), 10 examples, quick | |
| P1 a field that is a prefix form is printed bare | law, quick and full; 2 examples, quick | |
| P2 what a field leaves open is not looked at | 1 example, quick | law: no generated program has such an operator |

M05 to M10 are about error marks that a printed program does not have, so no law over prints can see them.

## What the properties found here

- `x.(fun y -> y); z` was printed `x.fun y -> y; z`, which reads `z` into the function. Dev has it too.
  Now `x. (fun y -> y); z`.
- `(_.(type t = Void in x), _)` was printed `(_ .type t = Void in x, _)`. Right on dev.
  Now `(_ . (type t = Void in x), _)`.

Found by hand beside them: `(x.a !!! -1)(y)` was printed `x.a !!! -1(y)`. Now as written.

## Known failing, not from this pull request

- `^^probe(10 + 10)`: the editor keeps the argument's parentheses as a group when it is typed, the fast
  parser does not, so "MenhirCorpus" fails on cards.hz, probes.hz and tables.hz (right on dev; from #2888).
  #2888's own round repairs the test (`finish/round-2888-b`); with its file all 73 programs pass here.
- `let y = 1 in theorem _ = y in ()`: the stepper and the evaluator end in different results, on dev too.
  It would take one decision for the evaluator: whether a theorem's statement gets the values of its variables.
  Met when the rare forms were drawn in every suite for a trial.

## What is not tested

- Programs over several lines, with comments, other spacing or projectors: the law prints on one line.
  Random texts have some of these (`Test_ParserAgreement`), from a step below.
- Holes with operators in them (`x.a !!! -1`), the concave hole and unfinished text in the law.
- That a printed program does the same when it runs: the law compares terms, and evaluates nothing.
- The error marks of a term, but by the examples.

## Sentences of the description

- "One compares the parsers and the other checks that a printed term keeps its meaning" is no longer
  true. Right: "One generated law in `Test_Menhir` prints a program and asks that both parsers read
  it back as the same term. Nothing is evaluated."
- "Both parsers now recognize the type annotation. Constructors can also be used as labels." Right:
  "The fast parser now reads it as the editor's parser did already, and constructors' names as labels.
  Both now read `+ Void` as one bad entry."
- "`x : poly a -> a + 1` still needs the editor's parser": true, tried.
