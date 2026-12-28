# #2899 · Leave unfinished forms unfinished: counts

⏎ is a line break, and ⏐ in a table is Hazel's `|`. Counts are from the full run at seed 42.

## The properties

An unfinished program prints with nothing in it that nobody typed, and reads back as the same program, on one line and on several. `test/UnfinishedPrints.re` says this as three properties:

- **`reads_back`**: The print is read as the program it was printed from: its pieces, and its text, whether a missing operand is left blank or written `?`.
- **`adds_nothing`**: The print has the tokens that were typed, in their order, and no others.
- **`stays`**: Printing what the print is read as gives the same text.

| Law or list | Programs | Cases | Really compared | Excused | Thrown away |
|---|---|---:|---:|---:|---:|
| an unfinished program prints as itself | forms cut off at any delimiter or without one in the middle, in and below each other | 518 | 394 | 6 | 118 (the cut took nothing: complete programs) |
| so does one with an operator below it | `[1`, a blank line, `+ 2` | 24 | 24 | 0 | 0 |
| so does one with a closing bracket that lacks its opening one | `1 ]`, alone or below another unfinished form; without `stays` | 408 | 394 | 6 | 8 (complete) |
| `IncompleteLayout` | examples, with the exact text on one line | 51 | 51 | 0 | 0 |
| "known to change" | examples that still break a property, with their print | 21 | 21 | – | – |
| An operand that lacks a delimiter inside reads back (there before) | arithmetic around forms closed on the outside | 400 | 400 | 0 | 0 |
| unfinished delimiters preserve grouping (there before) | the same around a form cut at its end | 36 | 36 | 0 | 0 |

Three older laws are gone: each drew one shape (24 cases each). The operator one is now the second law above. The one of lists is covered by the third, and the one of the alias is an example, as only its number changed.

## The exceptions that are left

| Exception | Text | Count at 42 | Verdict | Reason |
|---|---|---:|---|---|
| Braces where a type belongs | `f @< a⏎{ let (x) = 1` prints `f @< a⏎{ (let (x)=1)` | 12 of 926 | to be repaired, own pull request | From #2897; dev also loses the `=`. Taken over from `is_exception`; its other kinds are not excused here any more. |
| Code where a type's name belongs | `typfun t (let A = 1 in 2)` prints `typfun t(A 1 2)` | 0 of 926 (up to 3 at other seeds) | to be repaired, own pull request | Older than this one; also in finished programs. |
| Added parentheses | those of `ExpToSegment.HoleOperators` | not counted, overlooked everywhere | justified | They only group. A wrong group fails `reads_back`. |
| Added `;` in a text with `{` | `{ let x = (1⏎x }` prints `{ let x = (1⏎⏎; x }` | not counted | justified | Two items of a module need it; finished modules get it too. |
| `stays` not asked of the closing bracket law | `( x )⏎⏎let t = 1 in⏎x )` | 394 | tolerable | The program is the same, only the layout moves once more. |
| Not drawn: projections, a missing middle in a module or a `case`, `}` below a module | `case ⏐ A [ x.a end` | – | tolerable | Known faults, each with an example under "known to change". |

## The faults that stay

Each is a test "known to change" with its text and its print, and fails once it is repaired. dev changes all of them too; none is new.

| Program | What it would take |
|---|---|
| `typfun t (let A = 1 in 2)`; `type ( } )`; `typfun x.a, ) let` | Print an expression where a type's name belongs with its delimiters. |
| `f @< a⏎{ let (x) = 1` | A signature that keeps the items of a module. |
| `let (w =⏎1 in 2`; `let (⏎= 1` | A blank line inside a pattern, where the reader may still take the `=`. |
| `{ let ( _⏎( x.a , x`; `f @< a⏎x.a ⏐ x => x.a`; `case ⏐ A [ x.a end` | A projection where only a pattern can stand. |
| `case x ⏐ A => f ( 1⏎-⏎( 1 * A )`; `module M = [ 2⏎- x⏎⏎x )`; `{ type t = (⏎- 1, 2`; `{ type u = ( a⏎x }`; `{ let x = ( fun ? ->⏎( 1⏎⏎2` | Line breaks chosen by the whole form around, not by the piece before. |
| `test [⏎⏎)`; `type ! ) (`; `type = ] [ 1`; `)⏎⏎= )`; `+ type ) in`; `@< 1 ) module`; `( x )⏎⏎let t = 1 in⏎x )` | One stray closer each; no common rule found. |

## Planted mistakes

One at a time, seed 42, quick tests and laws of the printer, the round trips and the completion.

| Mistake | Noticed by | Not noticed by |
|---|---|---|
| Added parentheses stay around an open form | 16 of `HoleOperators`, 4 examples, laws 1 and 3 | |
| Added parentheses stay after a missing delimiter | 2 examples, law 1 | law 3 |
| A typed `?` taken out | 3 examples, 3 edit-derived, all three laws | |
| A hole stays after a delimiter whose partner is missing | 3 examples, law 1 | law 3 |
| One line break before a stray closer instead of two | 5 examples, law 3 | law 1 |
| No line break after an empty bracket on one line | 1 example, law 1 | law 3 |
| The reader's `continuation_line` not asked | 3 examples | the laws |
| A line break after a form that lacks an earlier delimiter | 1 example | the laws |
| Definitions keep parentheses everywhere | 2 examples | the laws |
| A closer not kept from a cut form before it | 1 example | the laws |
| An alias does not keep its type | 1 example | the laws |
| The `;` after an unclosed bracket not kept apart | 1 example, 1 known to change | the laws |
| Operands before a missing delimiter in reverse order | nothing | everything: it changes no program, as the reader puts all that stands before a supplied delimiter into one operand |

Six of the thirteen are noticed by examples only, so the examples are needed beside the laws.

## What the properties found here

- `let x 1, 2 in x` printed as `let x(1, 2) in x`, a call. Now it prints as typed.
- `let y = 1`, a blank line, `}` printed with the `}` directly below, which then belonged to the `let`. Now the blank line stays.

A broad draw (468 unfinished programs, neither excused nor made for these laws) had 27 that changed before this round and 14 after it. Reading also the text with `?` for the holes, which the first count did not, 18 change.

## What is not tested

- Comments, projectors and half-typed delimiters in the laws. Examples and the random edits have some.
- Unfinished forms inside a pattern or a type, except for a few examples.
- Pieces before they settle in an editor, as the induction step hands them on: `let y ?` is right as a text and wrong there.
- The page itself.
- `type end⏎⏎x.a )` reads back, but prints with an ugly break after the `.`.

## The quick suite

The new laws and examples add about 1.5 s in all; each law's quick test stays under 0.5 s.

## What is new, and the nearest thing there was

- `Unfinished.form` and what draws from it (`test/Test_RoundtripFuzz.re:1155`): `Written.gen` (`:810`) writes every delimiter, so it never makes an unfinished program. The new one takes forms and names from `Written`.
- `UnfinishedPrints` (`test/UnfinishedPrints.re`): `Test_Printed.Law` (`test/Test_Printed.re:143`) compares finished programs. Its comparison is used here.
