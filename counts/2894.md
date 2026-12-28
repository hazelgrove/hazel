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
