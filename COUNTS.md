# #3585 · What its tests say, in counts

A full run of `Parser: pieces read as the whole` at seed 42. It also passes at 7 and 99.

## The properties

The judge types the text key by key and settles the whole program after each key.

| Property | Cases | Really compared | Excused | Thrown away |
|---|---:|---:|---:|---:|
| **Reading a text at any place of a program gives the editor state that typing its keys there gives**: code, holes and the spaces they owe, caret, probes. | 400 | 400: 110 inside a form, 123 inside a token, 123 over a selection, 324 with code to the right, 70 with a hole that owes a space | 0 | 0 |
| The same for **many lines in 21 surroundings**, finished or not, also mistyped. | 120 | 120 | 0 | 0 |
| The same for **any tokens**, and **the pieces of a paste, joined, are the program typed** (expression / derivation / module body). | 220 / 300 / 180 | all; 163 / 90 / 122 were cut at the top, so the joining says something | 0 | 0 |
| The same two for **printed programs** / module bodies / long texts. | 30 / 20 / 5 | all; 20 / 20 / 5 were cut | 0 | 0 |
| **Each further line costs about the same to read**, in the same 21 surroundings: lines 17 to 32 take less than 3 times the visits of lines 9 to 16. | 120 | 120 | 0 | 0 |
| **The assistant's reader gives what typing the text as a file gives.** | 200 | 200 | 0 | 0 |
| **It stops at the first step past its limit.** | 200 | 200 | 0 | 0 |
| **It looks at its limit after each key.** | 200 | 124 | 76 | 0 |
| **An operator and blanks take at most quadratic work.** | 12 | 12 | 0 | 0 |

The quick run has 2 to 8 cases of each and 51 tests: 4.8 and 5.9 s in two runs, against 3.9 and 4.3 s for the 48 tests before. No test took more than 0.5 s.

## The exceptions left

| Exception | Count | Verdict | Reason |
|---|---:|---|---|
| A text with a quote or `#` says nothing about looking at the limit after each key | 76 of 200 | justified | the inside of a string is read in one step |
| The joined pieces are compared after a last regrouting of the whole | every case | justified | it only moves a hole at the end: `^^probe() fun ` is an example of its own. `Parser.rei` now says so |
| Known: `1+1+1+…` costs more with each term | 1 example | tolerable | no blank, no place to cut |
| Known: `fun x -> (fun x -> (…` costs more with each one | 1 example | tolerable | the reader keeps all open forms in view |
| Known: `let x = 1;` lines, outside a module and without their `in` | 1 example | tolerable | the same: each `let` stays open |
| Scaling check: "typed module" may take the square in statics, evaluation and re-evaluation | 3 stages | justified | older than this pull request; its reading is not excused |

Gone: the texts drawn again because they had no cut, the check of their share that never ran, and the comparison that left out owed spaces.

## The planted mistakes

Full run at seed 42, one mistake at a time. "Quick" means that a quick test noticed it too. The random quick laws had one to three more cases then. After this table, the three searches for a cut were made to stop at the first find, and the plants were not run again.

| Mistake | Noticed by | Quick |
|---|---|---|
| Loading is forgotten | any place | yes |
| The code before the selection went is forgotten | any place | no |
| Spaces owed by holes are lost in a piece | any place | no |
| Cut right after a hole's blanks | any place, any tokens | no |
| `rescan` waits for the old tile | any place | no |
| No cut in an existing form | each further line | no |
| Every piece taken back | each further line, 1,000 lines | no |
| A child read as an expression | many lines, tokens, each further line | yes |
| Limit looked at only before blanks | the limit | yes |
| **No cut among expressions in a rule, a member, a type** (the new repair taken out) | each further line | yes |
| The label that may follow the start of such a cut is ignored | tokens, assistant's reader | no |
| Such a cut also after a tile that goes on with another sort | tokens, any place | no |
| Inner cuts lost when their piece is settled at the top | tokens (derivation, module body) | no |
| Open form checked without its delimiters | 6 tests | yes |
| No cut at the top | 5 tests | yes |
| A projector cuts at any sort | tokens, any place | no |
| Any operator of the sort cuts | 2 examples, tokens | yes |
| Labels after a cut not looked at | 4 examples | yes |
| A cut inside an open form; key not typed again; oldest put back first | 6 tests each | yes |
| No last regrouting | **nothing at 42**; now the example `^^probe() fun ` | yes |

**Not noticed by any test:** a part of the visits that is not counted (reported by the reader, not tried again).

## What the properties found

1. `case x | 1 => let x = 1 in let x = 1 in …`, a rule with many lines. Visits at 16 / 32 / 64 lines: 81,958 / 254,662 / 876,550 before, 44,418 / 87,778 / 174,498 now. The surrounding is in the law now, and the law fails without the repair.
2. `^x::^x !`, typed from the right: `^x` becomes `^` and `x`. Found by `Typing Order` at seed 99. The base has it, and `dev` splits it too. It is a named known example.

Work against `dev`, in blocks of code run:

| Text | `dev` | now |
|---|---:|---:|
| 100 nested functions, `fun x -> (` | 1,186 million | 224 million |
| 100 lines in a rule | 477 million | 22 million |
| 100 lines in a member's definition | 562 million | 26 million |

## What is not tested

- Roots other than expression, derivation and module.
- A mistake that the judge shares: it uses the same `Settle` and `Segment.rescan`.
- That the visits stand for time: one shape of text can take some ten times longer than another for the same visits.
- That a refused edit leaves the program as it was.
