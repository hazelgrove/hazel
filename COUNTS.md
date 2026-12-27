# #2895: what the tests say, and how much they see

For the tour. Not part of the pull request's change.

## The properties

A full run at seed 42. "Table" is each form of the editor as each operand of
each other form: 7,121 programs. "Nested" is 1,000 random programs with forms in
forms, four deep.

| Property | cases | really compared | excused | thrown away |
|---|---|---|---|---|
| **Reads back.** The editor reads the print as the program, and so does Menhir, unless it gives up. | table 7,121; nested 1,000 | editor: all; Menhir: 6,838 and 874 | none | for Menhir: 283 and the rest of the 1,000, where it gives up |
| **The second print is the same.** The print, read and printed again, is the same text. | the same | all | none | none |
| **Each pair is needed.** Without any one pair of its parentheses, the editor or Menhir no longer reads the print as the program. | the same | the prints that both read: in the table 2,902 pairs, of which 2,248 are needed | 654 pairs in the table, by the five exceptions below | the 283 prints of the table that Menhir gives up on, and their like among the nested |
| **Two programs are equal exactly when their prints read back are.** (older; a doubled pair of parentheses is no longer made one) | 500 | 500 | parentheses and projectors, which `Printed.equal` does not compare | none |

The table's counts are in the test itself: another print with more or fewer
needless parentheses makes it fail. The quick tests run 35 examples, the five
exceptions' own examples and 20 nested programs: about 0.6 s together.

## The exceptions that are left

Each is for one pair of parentheses at one place, both named by the editor's own
forms. dev prints the same in all of them.

| Text | count | Verdict | Reason |
|---|---|---|---|
| `let (x, y) = p in x`: a tuple or a labeled entry | 50 | justified | everybody writes them so |
| `1 + (fun x -> x)`: a looser form in a tighter one | 555 | tolerable | the printer does not look at what follows; `1 + (fun x -> x) + 2` needs them |
| `let f:(Int -> Int) = g in f`: the type of a pattern, but not at the end of a signature's item | 3 | tolerable | a `fun` needs them, and the printer does not know which binder the pattern is in |
| `type t = (A + B) -> C in 1`: a sum type in another type | 17 | justified | bare it reads the same, but few people would guess it |
| `(x * y) ... z`: an operand of `...` | 29 | tolerable | `x:A ... y` does need them |

Gone: the precedence test with its exceptions (legacy "or", signatures and sums,
type binders, negative patterns, labeled entries, and all sorts but three). The
table does its work by reading and has none of them.

## The planted mistakes

26, each in the printer, and the quick tests alone notice every one. "Older tests" are the quick tests of the printer and of
both parsers.

| Mistake | noticed by | not noticed by |
|---|---|---|
| a module's type always in parentheses (this pull request's fault) | examples, table, nested, one older test | |
| a signature item's type always in parentheses | examples, table, nested | older tests |
| `module M:+ A + B` bare | examples, table, nested | older tests |
| `module M:rec a -> a:B` bare | examples, nested | table, older tests |
| `module M:A ⧖B` bare | examples | table, nested (they draw no holes), older tests |
| a hint always in parentheses (this pull request's fault) | examples, table, nested | older tests |
| a hint never in parentheses | examples, table, nested | older tests |
| a sum also in parentheses between delimiters | examples, table | nested |
| a sum as tight as its `+` | examples, table, nested | older tests |
| a signature `{ … }` in parentheses | examples, table, nested | older tests |
| type binders looser than a comma | examples, table, nested, one older test | |
| a parameter's type always in parentheses | examples, table, nested | older tests |
| a parameter's type never in parentheses | examples, table, nested, one older test | |
| `A -> (B -> C)` | examples, table, nested | older tests |
| `(A -> B) -> C` bare | examples, table, nested, two older tests | |
| `x :: (y :: z)` | examples, table | nested, older tests |
| `x - (y - z)` bare | examples, table, nested | older tests |
| `@` as tight as `::` | examples, table | nested, older tests |
| parentheses in parentheses again (the fault this pull request is about) | table, nested, 12 older tests | examples |
| `{ (let y = 1 in y) }` bare | examples, table, nested, one older test | |
| `{ let x = (let y = 1 in y) }` | examples, table | nested, older tests |
| `(A ... B) ... C` bare | examples, table, nested, one older test | |
| `! (x * y)` bare | examples, table | nested, older tests |
| `case x \| y => (let …) end` | examples, table, nested | older tests |
| `(x.a).b` | examples, table | nested, older tests |
| `fun x -> (fun y -> x)` | examples, table | nested, older tests |

## What the properties found here

- `{ let id : a -> a }` printed as `{ let id:(a -> a) }`, which dev does not do.
  The programs in `hazel-programs` showed it: the exception for a pattern's type
  was hiding it.
- `module M : (rec a -> a) : B = N in M` prints bare on dev, and is then read as
  another program. So does `module M : (+ A + B) = N in M`.

## What is not tested

- Programs with holes between two terms, but for one example.
- Prints that Menhir gives up on: whether each pair is needed is not asked.
- Derivation syntax, projectors, comments, and types with several binders.
- Prints for evaluation results and error messages, which hide ascriptions or
  add no parentheses: nobody reads those back.
- Prints over several lines.

## Not of this pull request, and still open

- `MenhirCorpus` (full tests only) fails on `cards.hz`, `probes.hz` and
  `tables.hz`, also on the base. All three use probes, and
  `let x = ^^probe(10 + 10) in x` is now read with parentheses around `10 + 10`,
  which dev drops. That may be the cause; I did not confirm it.
- `Round-Trip: Fuzz` (random typed text) fails at seed 7, also on the base:
  a comma is lost in `?]:^^text(">\n")t?,+n n`.
