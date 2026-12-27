<<<<<<< HEAD
# Counts of #2884 (the fast parser reads as the editor, or gives up)

For the tour. Not part of the pull request's change.
Numbers of the full run at seed 42, unless another is named.

## The properties

Five properties, in `test/Test_ParserAgreement.re`. The law only puts them together, and a failure names the one that broke.

| Property | Statement |
|---|---|
| `loads_the_program` | What loads is the program that the editor makes of the text. |
| `loads_the_text` | What loads prints as what the editor makes of the text prints: every token as spelled, every blank, comment, probe and projector. |
| `weaves_the_program` | What the fast parser builds is that program already, before loading touches it. |
| `parses_the_program` | The grammar's own term is the program that the editor makes of the text. |
| `editor_keeps_the_text` | The editor's reader keeps every character of the text (a tab as a space, any line end as a new line) and adds only holes. |

The last one is new: it judges the judge. Until now nothing did.

Two other laws were touched:

- *Menhir reads a printed program as the editor does* (`Test_MenhirFuzz`): the grammar reads a printed program, with any blanks between its tokens, as the editor does, and may not give up. It takes in "Menhir and maketerm are equivalent", which was the same with the printer's own blanks, and is gone.
- *Paste reads complete compact code as a file* (`Test_TypingOrder`): complete compact code, pasted, is the program that it is in a file.

## The cases

| Law | cases | really compared | excused | thrown away |
|---|---|---|---|---|
| random texts, whole | 20,000 | 20,000 by at least one property | 490, from one or two properties each | 0 |
| - loads fast: the first three properties say something | | 8,480 (42 %; the law asks for 35 %) | | |
| - the grammar reads it, loading leaves it to the editor: the last two say something | | 235 (1 %) | | |
| - left to the editor by the grammar: only `editor_keeps_the_text` says something | | 11,285 (56 %) | | |
| Menhir reads a printed program | 1,000 | 1,000 | 0 | 0 |
| paste reads as a file | 1,196 | 800 | 0 | 396, refused by the fast parser |

Before the reading of the tests, no property looked at a text that was given up.

What the 20,000 texts hold (drawn / of these load fast): probes 1,645 / 592, folds 899 / 371, tabs 4,116 / 1,414, `\r` line ends 4,141 / 1,489, `⧖` 1,823 / 599, `¿` 119 / 12, `Ćtr` or `^Ć` 137 / 17, U+00A0 49 / not counted, `proof_object` 46 / 0.

## The exceptions left

Each excuses only the property named, at the place named; the other properties still count for that text. "Place" is how many texts have such a place, "used" how many needed the excuse.

| Text | Property | place | used | Verdict | Reason |
|---|---|---|---|---|---|
| `fun x : A ⧖ B -> 1`, `{ let x = 1 ⧖ A }`: a `⧖` after a `:` or among members, in the same brackets | `parses_the_program` | 805 | 201 | justified | The grammar has the hole inside, the editor around. The tokens are the same, so what loads is right. |
| `^^fold(A)` as an entry of a sum, after a `.` or beside a `⧖` | `parses_the_program` | 259 | 38 | justified | The grammar drops the trigger; it is put back before loading. |
| `^^probe(x + 1) * 2` | `parses_the_program`, `editor_keeps_the_text` | 806 | 67 and 217 | to be repaired (it belongs to #2888) | KNOWN FAILURE, dev too: loads as `x + 1 * 2`. A saved probe is taken for a mark, not for parentheses. The editor writes `^^probe((x + 1)) * 2`. |
| `poly ^^probe(t) -> t` where an expression stands | `editor_keeps_the_text` | 45 | 8 | tolerable | KNOWN FAILURE, dev too: the probe comes back around all of it. Such a program means nothing. |
| `"a`, line end, `b"` (also in a quoted label) | `editor_keeps_the_text` | 51 | 51 | tolerable, a decision | KNOWN FAILURE: the editor has no string over two lines and adds quotes. It writes `\n` itself. dev loaded one string; #2888 changed that. |

Gone: "gives up" as an excuse for everything; `⧖` with a `:` anywhere; "ambiguous annotation" in the paste law; "known divergences" in the lexer; "Menhir disagrees before fallback".

## The planted mistakes

Each was planted alone. "Tables" are the quick examples, "law" 6,000 random texts (the full law has 20,000); n is how many of the 6,000 noticed.

| Mistake | noticed by | not noticed by |
|---|---|---|
| comments lost | law, 491 | tables |
| line breaks become spaces | tables, law 678 | |
| trailing blanks lost | tables, law 2,232 | |
| probes lost | tables, law 167 | |
| a fold replaced by its content | tables, law 114 | |
| `¿` lands as `?` | tables, law 4 | |
| `1.50` lands as `1.5` | tables, law 30 | |
| the hole added for the second attempt stays | tables, law 139 | |
| a written hole lost on loading | tables, law 6 | |
| a tab is no blank to the editor | tables, law 456 | |
| the next word joins a closed probe | tables, law 1 | |
| `"a""b"` loses a quote | tables, law 1 | |
| U+00A0 taken into a name | tables, law 4 | |
| a value read after an ascription and a hole | tables, law 3 | |
| joined operators read apart | tables, law 60 | |
| the comma after a body with `in` | tables, law 12 | |
| an unknown error name is accepted | tables | law (never draws `<<`) |
| `;` in parentheses separates members | tables | law (only slower) |
| `case` always given up | tables | law (only slower; the 35 % still hold) |
| the editor drops an old Mac line end | tables, law 630 | |

The plants of the first reader that no test noticed: two of the repairs that could be taken out were no longer needed and are gone (an invalid token in a signature's `let`; one before `-` or an argument). The third, `⧖` after an ascription inside a program, is needed (120 of 13,196 listed texts go wrong without it) and has rows now.

## What the properties found here

| Program | dev | before | now |
|---|---|---|---|
| `let x = 3 in let y = 1+-1 in`, new line, `x`, tab, `+ 2` | `5` | stuck: the tab was an operator hole | `5` |
| `let y = 1+-1 in let x = ^^probe(1)in x` | `1` | `1in` | `1` |

`let x=-1 in`, new line, tab, `x + 2` is `1` on dev and still stuck here, as `x + 2`. The tab is a space now, but `=-` is one operator, as when it is typed, so the `let` binds nothing. That is the change the pull request announces; #2695 splits such signs.

Also: `5 ⧖ ¿` loaded as `5`; `"a""b"` lost a quote; an old Mac line end joined the words around it when the editor read; `x`U+00A0`y` was one name.

A law of `Typing Order` ("reads as the text read whole") fails at seed 99, before this round too: `^x::^x >=. ! A`, typed in two pieces and then character 12 again. It is a fault of editing and stays open.

## What is not tested

- Error marks `<<…>>` are not drawn, only one example.
- Whether the program that the editor reads is the one that a person means: `x+-1` is one operator to both readers.
- Editing after a load.
- `of_core` losing the text of an invalid token: used on both sides of "through ExpToSegment and back", so it cancels out. It would only spoil shrunk examples.
- `proof_object` programs are nearly never complete when drawn.
=======
# Counts for the tour of #2894

For the tour only; not part of the pull request's change.

## The properties (full run, seed 42)

| Property | cases | really compared | excused | thrown away |
|---|---|---|---|---|
| A module or signature prints as text that reads back as the same program (`Test_ModulePrinting`) | 266 (79 in the quick tests) | 266 | 0 | 0 |
| A module or signature typed one character at a time is the program that reading it at once gives (`Test_ModulePrinting`) | 275 (14 quick) | 275 | 0 | 0 |
| A parse repeats itself, reuses the right skeletons, and knows each tile's term at its sort (`Test_MakeTerm`) | 800 random edit runs (40 quick) | 800 | per id, see below | 0 |
| Menhir and MakeTerm read a program alike (random; its generator now draws module members of every kind, and signatures) | 1000 | 1000 | 0 | 0 |
| A printed program read by Menhir is the same program (random, same generator) | 1000 | 1000 | 0 | 0 |

The first two run on a fixed list: every member and signature item alone and
beside a few neighbours, both sides. The expressions' parentheses are taken out
of the term first, so the printer has to supply them.

The generator draws a signature in about 19 of 2000 programs (`arb_exp(7)`,
seed 42) and a module in 241. (Counted just before signature `type` items
changed to the alias binder.)

The random laws above pass at seeds 42, 7 and 99.

## Exceptions

| Text | count | verdict | why |
|---|---|---|---|
| a term the parse built itself, which has no tile (now: only an id that no tile has) | 563 of 12540 ids | justified | derived ids; nothing can point at them |
| a term may be registered at any one of the sorts its id has | 500 of 12540 ids | justified | a module item shares its expression's id |
| registered as a judgment, two tile pieces share the id (was: any judgment) | 0 at seeds 42, 7, 99 | tolerable | found by a fuzz run on an earlier row; kept, narrowed |
| `KNOWN OPEN`: completing raises on a wrapped first delimiter | 0 of 800 thrown away | tolerable | not from this pull request |
| Text only: `{ module (M) = 1 }` | 1 program | justified | the term keeps only the expression |
| `n^2` allowed for "nested type holes" | removed | | n^1.43 passes the 1.45 limit |
| "keeps its braces" asked only for `{` and `}` | removed | | the first property compares the terms |

### Known to fail

| Program | prints as | asserted? |
|---|---|---|
| `1 : { x y }` | `1:({ x; y })` | yes |
| `1 : { module M = 1 }` | `1:({ module M  1 })` | no: a later row (seen at A6.8) makes it read back, and an assertion would turn that row red |

Both are syntax errors, and `dev` loses more of them (`1 : { module M = 1 }`
prints there as `1:({ module ? })`).

A second print adds parentheses to an annotated name (`let y:(Int)` to
`let y:((Int))`). `dev` does it too, the next row (A6.2) repairs it, and neither
property looks at a second print.

## Planted mistakes

One at a time, seed 42, over the print and parse suites. "Properties" are the
two module properties (P) and the random laws (R).

| Mistake | noticed by | not noticed by |
|---|---|---|
| `{ ? }` signature loses its hole | examples (Secondary, MakeTerm, ExpToSegment), Round-Trip: Incomplete | P, R parse fuzz |
| split-off items not put in the id table | R parse fuzz, examples | P |
| split-off `?` stays an expression | example | P, R |
| no signature braces where an expression goes | P | R |
| `x !!! y` member becomes a hole | example | P, R |
| no parentheses around any member | P, example | R |
| none around a signature pattern | example | P, R |
| lone piece of a module name bare | example (Secondary) | P, R |
| pieces of a hole not spaced | R round-trip fuzz | P |
| `?` item molded at the wrong sort | examples (Secondary) | P, R |
| parentheses decided as if mid-item | P, example | R |
| `let` body not looked into | P (member added in this round) | R, examples |
| `if` forgotten | P | R, examples |
| `use` forgotten | P | R, examples |
| split-off `?` lost | example | P, R |
| stray token in a signature dropped | examples | P, R |
| stray token member becomes a hole | examples, Menhir examples | P, R |
| a `?` member forgets how it was written | examples (Secondary) | P, R |
| expression member never parenthesized | P, example | R |
| `module` member never parenthesized | P, example | R |
| all separators of a hole share one id | nothing | all |
| signature items reversed | P, many examples | R |
| typed `?` ends a signature's binder (the repair switched off) | P | R, examples |

The shared id: the separators are grout, whose ids the tests treat as throwaway.

## What the properties found here

```
1 : { module ?:Int }
```
Typed in, this was two items, `module ?` and `Int`. Repaired (on `dev` too).

```
1 : { module M = 1 }
```
A syntax error whose `=` the print leaves out. Open here, see above.

## Failing in the suites run, not from this round

| Test | seeds | also fails on |
|---|---|---|
| `MenhirCorpus` 65, 69, 71 | 42, 7, 99 | the step below, at seed 1 (the reader's run) |
| `Round-Trip: Fuzz` 0, for example `?]:^^text(">\n")t?,>n n` | 7 | the reader's base; passes on the current `pbt-split/A1` |

## Not tested

- Printing random programs with module items the generators do not draw: holes,
  stray tokens and `module … in` in the print-and-read-back properties.
- Signature items with holes or stray tokens in any random generator.
- Signatures inside signatures, and nesting past one level in the fixed list.
- A second print (parentheses accumulate, above).
- Edits inside a module by the editor fuzz: it types no `{`.
>>>>>>> origin/finish/tests-round-2894
