# Counts of the tests of #3605 (for the tour; not part of the change)

Full run of `Format reading` at seed 42. Seeds 7 and 99 pass as well.

## The properties

Each is asked of Cmd-S, of the same formatter at a width of 6 to 32, and of the settings `Indent` and `Spacing`.

| statement | cases | really compared | excused | thrown away |
|---|---|---|---|---|
| The program is read the same. | 400 | 392 | 8 refused | 0 |
| Nothing but whitespace is added, lost or moved. | 400 | 392 | 8 refused; in 37 the rows of a comment moved | 0 |
| The blank lines stay where they are. | 400, 129 with a blank line | 392 | 8 refused; in 27 several blank rows became one or a blank first row went | 0 |
| A comment stays on the line of its code, or on a line of its own. | 400, 107 with a comment | 392 | 8 refused | 0 |
| Formatting twice is the same as once. | 400 | 392 | 8 refused | 0 |
| A finished program is never refused. | 176 finished | 176 | 0 | 0 |
| The caret stays at its character. | 400, 86 inside a word | 400 | in 18 a projector was taken out first | 0 |
| No two spaces stand side by side after the indentation. | 200 | 200 | 0 | 0 |
| A program of `hazel-programs` is laid out as stored, and keeps all of the first five. | 73 | 73 | 0 | 0 |

"Really compared" counts programs that no format refused. A refused one is compared under the formats that accept it.
Of the 400, 224 are unfinished and 362 are changed by Cmd-S. The law demands 385 not refused, 150 unfinished, 300 changed.

## The exceptions left

| exception | text | count | verdict | reason |
|---|---|---|---|---|
| a refused program stays as it is | `use ? in )⏎^x` | Cmd-S 4 of 224 unfinished, narrow width 8 | justified | keeps an unclear program; limited by a minimum |
| the rows of a comment move with its `#` | `#a⏎  b#` | 37 of 400 | justified | the second format compares them in full |
| several blank lines become one, a blank first row goes | `a⏎⏎⏎b` | 27 of 400 | justified | the place stays |
| no projectors in the caret law | `^^fold(a)` | 18 of 400 | tolerable | the test cannot print a caret there |
| the pattern of a rule keeps its extra spaces | `\| (a,   b) =>` | 1 named example | to be repaired | on dev too; needs a layout of its own, not tried |
| a kept part keeps its extra spaces | `(x          = 1).x` | 1 named example | tolerable | on dev too |

## The layout of the real programs

Against the pull request's base, 70 of 73 programs come out as they do there after two formats. (The base changes six of them
at the second one: it counted the spaces of the source.) Three differ, each by one comment:

- `probes.hz`: a comment on its own line stays on its own line. The base pulls it up behind `true`.
- `polymorphism.hz`, `tuples.hz`: a comment behind its code stays there. The base puts it on the next line.

## The planted mistakes

23, one at a time, seed 42. "Examples" are single written-out programs.

| mistake | noticed by | not noticed by |
|---|---|---|
| caret thrown to the start | caret law, example | main law |
| a caret in a closing word leaves it | caret law | quick tests |
| a comment on its own line loses the line | comment property, stored layout, example | quick laws |
| a comment leaves the line of its code | comment property, stored layout, example | |
| refuses every unfinished program | minimum (176), examples | the properties |
| an unfinished module stops the formatting | example | main law (387 not refused) |
| no line break kept where a part ends | minimum (333), examples | |
| does nothing to finished programs | minimum (219), stored layout, examples | the properties |
| all blank lines lost | blank-line property, stored layout, examples | |
| blank lines inside parentheses lost | blank-line property, examples | stored layout |
| the page width is ignored | stored layout, examples | main law |
| a second space after each comma | stored layout, examples | main law |
| the width of a chain ignores spaces | stored layout, examples | main law |
| indentation counts toward the width | example | main law at 42 |
| the width counts a whole comment | example | all laws |
| the width ignores spaces inside kept parts | stored layout, example | main law |
| the rows of a comment do not follow a space | example | main law at 42 |
| a comment's own line loses its indentation | examples | main law |
| the check of the reading is off | main law, example | quick laws |
| the check of the second format is off | main law | quick tests |
| `Indent` compares with the column on the screen | main law, example | quick laws |
| comments behind an operator are not kept | stored layout, examples | main law |
| a caret in a comment does not follow (`Spacing`) | caret law, example | |

## What the properties found here

1. The caret law, once it looked inside words: after `Spacing`, the caret in the second row of a comment moved by one,
   `[ true #a⏎  |b#⏎ fst` to `[true #a⏎ b|#⏎ fst`. (Made by this round's own repair, and repaired.)
2. The main law, at seed 6 of the reader: `case⏎y | )⏎ _ =>⏎1⏎end` moved its third row at a second `Indent`. New in the
   pull request, repaired.

## Sentences of the description that are not true

- "of 83 unfinished programs tried, 9 stay as they were, all with a `case` or a module on one line": now 17 of 2,247 drawn
  unfinished programs. The 14 short ones that were read are fragments with stray delimiters, such as `use ? in )⏎^x`.
- "Formatting a finished program twice gives the same as once": was not true for a `case` with a pattern of several
  lines. It holds now in every case tried.
- "adds no blank line": the law now asks that blank lines stay, neither added nor lost.
- Missing: a comment stays on the line of its code, and a caret inside a closing word (`th|en`) stays in it.

## Not tested

The browser. Selections. A caret at a projector. Other roots than expressions. The CLI's `format`, which strips
indentation before it reads. Pasting a formatted unfinished program elsewhere as plain text, where a missing operator
prints as a space.
