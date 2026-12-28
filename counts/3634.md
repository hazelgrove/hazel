# #3634: what its tests say

## The properties

Full run at seed 42.

| property | cases | really compared | excused | thrown away |
|---|---|---|---|---|
| Menhir, given the tokens already lexed, gives the tree or the error position that it gives for the text. Fixed texts. | 9 | 9 | 0 | 0 |
| The same, over random texts. | 20,000 | 17,391 (8,150 trees, 9,241 errors) | 0 | 2,609 cannot be lexed |
| Completion leaves every hole in place, at every depth: regrouting all that it gives changes nothing. Random editor actions. | 800 | 800 (551 with something unfinished) | 0 | 0 |
| The same, at every key of two texts and after one edit of a signature. | 3 texts | 3 | 0 | 0 |
| A search of all levels misses no tile. | 26 programs | 26 | 0 | 0 |
| A piece alone in a hole is printed with the sort that typing the print gives it. | 4 | 4 | 0 | 0 |
| A reserved word where a binder is due is refused by name, whatever brackets, punctuation or comments come before it. | 6 | 6 | 0 | 0 |
| A test after a `()`, `_` or `?` binder is accepted. | 3 | 3 | 0 | 0 |
| Making the term of 100 `let`s, the syntax pass after statics, and a paste of 64 items stay within their counts of calls. | 3 | 3 | 0 | 0 |

The counts of the two random rows are the reader's; the generators have not changed since.

## Exceptions left

| exception | count | verdict | why |
|---|---|---|---|
| Scaling: "nested functions, recursive, shadowed, labeled result, labeled parameter, annotated functions, signatures, derivations" may be quadratic on an edit | 8 | justified | each level goes through the whole definition again; making the term is held linear |
| Cold MakeTerm: 800,000 calls allowed, 769,939 measured | 4 % | justified | each repair taken out gave more than 800,000 |
| Cold syntax after statics: 350,000 allowed, 327,209 measured | 7 % | tolerable | hash tables vary with fresh ids |
| Paste: 305,000 allowed, 299,153 measured | 2 % | justified | |
| Random texts that cannot be lexed are not compared | 13 % | justified | the fast parser gives up on them before Menhir |

Gone: the editor-action law no longer assumes away an `Assert_failure` in completion. It excused 0 of 800 cases, and the law passes without it at seeds 7, 42 and 99.

## Planted mistakes

| mistake | noticed by | not noticed by |
|---|---|---|
| the search looks only into a tile's first child | "A search of all levels misses no tile" | the quick tests before this round |
| a term with one hole of pieces is not reshaped | "A piece alone in a hole is molded as typed" | the quick tests before this round |
| only the top level is regrouted after inserting delimiters | "Completion leaves every hole in place", one typing test | the editor-action law in its 5 quick cases |
| a binder is forgotten at any punctuation | "keyword where a binder is due is named" | |
| no second completion pass | 83 tests, mostly CanonicalCompletion | |
| later-pass anchors taken from the wrong list | one insertion-ordering test | |
| the rule-chain guard asks all pieces to be rules | two fixed "wraps" tests | the random laws (rule chains are drawn 0 to 6 times in 800) |
| replayed tokens lose their positions | "Tokens parse as their text does", random texts | |
| one-shard shortcut used for several shards | crash at load | |
| completion regrouts deeply again, or rule chains are sought everywhere | Cold MakeTerm budget (from the reader's counts, not run) | the old limit of 980,000 |
| spaces split and joined again | paste budget | Cold MakeTerm budget |

Only the four first rows were planted in this round; the rest are the reader's.

## What the properties found here

Two agent edits, both against the pull request's base:

```
let {eval = 1 in
```
It was accepted; before the pull request it was refused.

```
let (eval, x) = (1, 2) in
```
It was still refused, but the message no longer said that `eval` is reserved.

## Not tested

- The completion's records and insertions have no law. A one-time comparison with the base over 10,000 edited programs (seeds 1 to 4) found no difference in the completed segment, records, insertions, term, print or paste.
- No budget counts an edit, and none has holes, modules or projectors.
- Rule chains are hardly drawn at random.
- Taking out the single lex, the grout shortcut, the one-shard shortcut or the single walk of the printer: not tried against the budgets.
- The scaling check was not run with any repair taken out.
