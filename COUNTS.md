# #3587 in counts

For the tour. Not part of the pull request's change. Full run at seed 42; seeds 7 and 99 pass too.

## The properties

They are in `test/Test_AbbreviateCuts.re`, each a definition with its statement. No law throws cases away. "Compared" are the cases that are cut with something left. The others are shown whole or as a mark alone; the property is asked of them too, but says little there.

| Property | Cases | Really compared | Excused |
|---|---:|---:|---:|
| What is shown is no wider than allowed, and as wide as it says (values) | 4,000 | 2,294 (324 a mark alone) | 0 |
| The same for values, patterns and types | 500 | 389 (98 a mark alone) | 0 |
| At its own width a term is shown whole | 500 | 500 | 0 |
| Put the right text for each mark and you have the text of the whole value | 2,000 | 1,127 (175 a mark alone) | 0 |
| The same for values, patterns and types | 500 | 389 (98 a mark alone) | 0 |
| With a hole for each mark, the shown text reads as the shown term | 500 | 395 (98 a mark alone) | 0 |
| `…+3` stands for three items, at every depth | 2,000 | 1,127 | 0 |
| No single part that is left out would fit in the place of its mark | 1,000 | 541 (101 a mark alone) | 9 |
| If the first n items of a list fit with the count of the others, they are shown whole | 500 | 500 | 0 |
| Room for one cut field shows the first record of a list by a field | 100 | 100, each with two kinds of mark | 0 |
| A string shows as many of its characters as fit | 2,000 | not counted | 0 |
| Two fields that ask for the same room get the same, an odd column goes left | 64 | 64 | 0 |
| More columns show less at no more than 2 of 40 widths | 200 | 200, 40 widths each | 0 |
| A step wider shows more, until all is shown | 300 | not counted | 0 |
| A drag ends at the last budget that fits | 500 | not counted | 0 |
| To cut a short list takes at most 100 pieces more than three times what the same items take four times over | 500 | 500 | 0 |
| A hidden wrapper changes nothing in the text, at widths 1 to 24 | 300 | 300 | 0 |
| The type of a list's items is left out | 80 | 80 | 0 |
| The printer's short way for plain data gives what the full printer gives | 300 | not counted; other forms compare the full way with itself | 0 |
| No shard of a tile is printed twice, and only a repeated piece gets a new id | 1,000 | not counted | 0 |

## The exceptions left

Counts marked * are from a separate draw of 2,000 cases at seed 42.

| Text | Count | Verdict | Reason |
|---|---:|---|---|
| `[(a="…", …), …]` for `[(a="Alexandria", b=2000), A]` in 15 columns; `["Ale…", …+1]` for `["Alexandria", ?]` in 13 | 9 of 1,000 | to be repaired | The second of two items is not tried after a cut first one. Only lists of two are excused, only for that item. Named test: "still open: the second of two items is not tried after a cut one". It would have to become a part to fill in, like a field. |
| `1.2…e19`: the exponent is not compared | 107 of 2,000* | justified | The number laws check sign, size and digits. The digits are compared here too. |
| `+ …`, a sum type cut to nothing | 10 of 2,000* | tolerable | The printer writes a sum of one item so. Excused only where no operand stands before the `+`. |
| Blanks and backticks are not compared | all | justified | A cut changes them. Reading back and the string law look at them. |
| One more column shows less | 37 of 156,000 steps (4 seeds) | justified | A field that finds room can take that of a later one. Now bounded: 2 of 40 widths for each value. |
| Width 0 counts as 1 | | justified | The mark must be there. |
| `<function>` for a folded function, in `Test_TypForms` | not counted | justified | The printer folds it. |

Gone: lists of up to eight, `?` for a type parameter, "any `?` is a mark", projections and modules that had only to show something, negative numbers when reading back.

## Planted mistakes

One at a time, seed 42. "Quick" is the quick run of the abbreviation, type, table, quantifier and printer tests.

| Mistake | Noticed by | Not noticed by |
|---|---|---|
| Items from the end shown first | quick: value with marks, whole items first, examples; budget | |
| A count one too high | quick: count law, examples | budget |
| A cut `true` begins with `f` | full: value with marks | quick |
| Strings cut between bytes | quick: string law | budget |
| A string's length taken in bytes | quick: string law | budget |
| Error text lost | quick: names | the laws |
| Function name lost | quick: names | the laws |
| Quantifiers always hidden | quick: `ImplicitQuantification.Display` | the laws here |
| Pieces of a split tile printed twice | quick: shard law | budget |
| Walk limit 100 times looser | the new budget of nodes | all tests |
| No walk limit | quick: type guard; budget | the laws |
| A string one column short | quick: string law, examples | budget |
| The room of the mark forgotten | quick: string law, examples; budget | |
| No part tried whole after 20 columns | quick: equal fields, examples | budget |
| The short way ignores missing pieces | quick: `ExpToSegment.IncompleteLayout` | the laws here |
| Table columns one too narrow | quick: `TableCore`, `TableTransforms` | the laws here |
| Wrapper around the first item kept | quick: hidden wrapper | budget |
| Wrapper around a part kept | full: hidden wrapper | quick, at the last run |
| Types of a signature cleaned | quick: example | the laws |
| *Undone:* short lists get small places | quick: cost law, example; full: whole items first; budget | |
| *Undone:* a type parameter cut to `?` | quick: example; full: marks for parts | budget |
| *Undone:* no second pass | quick: examples; full: no part left out | budget |
| *Undone:* cut negative number without parentheses | quick: example; full: marks for parts | budget |
| A cut part credited with one column | quick: examples; full: more columns seldom show less | budget |

## What the properties found here

* `Some((-100000000000000001).a)` was shown as `Some(-1.0…e17 .a)`, which reads as minus a selection. Found by "marks for parts". The cut number now keeps its parentheses.
* `(population=(id=(""), f1=typfun a -> "blue"), f1=(f()))` in 38 columns still showed `id=(…)` after the first version of the second pass. Found by "no part is left out". A part opened late now gets what is left as well.

## Work

Pieces printed. The second pass costs 1.6 % more pieces and 1 % more printings, over 4,000 values at 40 widths each. Parts left out that would have fitted: 419 of 105,751 marks before it, 0 of 105,139 with it (lists of two excused). One more column showed less at 86 steps before, 37 now.

| Value | Columns | Before | Now |
|---|---:|---:|---:|
| four options | 12 | 82 | 49 |
| two lists of 20,000 | 20 | 83 (budget) | 27 |

## Not tested

The editor itself and dragging with a mouse. Times: only work is counted. Parts of forms other than lists, tuples, applications and parentheses are not looked at by "no part is left out" and "a count is right". Which parts are best to show is a choice, not a property.
