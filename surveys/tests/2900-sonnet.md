# #2900 (a negative value used as a function): a reading of its tests

Read at f86c732f1b (origin/finish/lines-2900) against origin/pbt-split/A6.6.
First version: approach, inputs, exceptions. The planted mistakes follow.

## For the maintainer

(Holes from planting are added when done.)

* **The expression half of the promise rests on one law with three places.**
  No generator in the repo draws a negative number in an expression: 0 of 3,000
  draws from each of `arb_exp(2/5/7)`, `AST.arb_exp(7)` and `arb_exp_full`
  (tried). Only `negative_numbers` builds one, in three places (called, right of
  `-`, `-v` called), for `Int` and `Float`.
* **Nothing generated tests the Format half.** `1 - -5` and `- 1 .x` are two
  examples. A change of `PrettySegment` that alters a program would only show in
  a program that somebody wrote down.
* On the PR itself the wider laws found **no program that reads wrongly**.
  Two older faults of Format showed up (below), neither from this PR.

## The promise and the properties

Promise: wherever Hazel writes a negative number, the minus stays with the
number, so the text reads back as the same program, also after Format.

What would convince somebody who knows nothing of the code:

1. A negative number put anywhere in any program, printed and read back, is the
   negation of the number (expression) or the number (pattern) at that place.
   **There, but for three places only** (`negative_numbers`). Added on this
   branch: `negative_anywhere`.
2. Format gives a program that reads the same, with each minus against its
   digits, and a second Format changes nothing. **Missing.** Added: a small
   generator of programs with minuses (`formatting_signs`).
3. Menhir reads what the editor reads, or gives up. **There** (ParserAgreement's
   random texts and the named negative patterns).

Judges: `negative_numbers` compares with a term built by hand, through the
editor's parser and `Printed.equal`, which compares terms and does not call the
printer. So the judge is independent. `precedence_tests` compares the printer's
level with the editor's mold: it asks the two tables, which is fine as a guard.
No two of this PR's tests say the same, except that the example
`Negative values group like unary minus` repeats cases of the law.

## Inputs (counted)

| property | compared | thrown away | never drawn |
|---|---|---|---|
| `negative_numbers`, quick 4 / full 150 | all | none | `SInt`, int zero (`n+1`), patterns, 3 of the 6 forms are floats; `-0.0` needs `n=0`: about 7% of full runs draw it |
| Menhir ⇄ MakeTerm, 1000 | all | none | negative pattern in 265 of 3,000 draws; applied negative pattern `(-5)(x)`: 0 of 3,000; negative expression: 0 |
| Printed laws over `arb_exp_full` | all | none | no negative number at all (0 of 3,000 and of 500) |
| `a program reads back as itself`, quick (`Written.small`) | 2000/2000 | 0 | 581 texts have a minus before a number, 210 a negative pattern |
| same, full (`Written.arb`) | 1932/2000 | 68: 7 incomplete, 23 implied operand, 38 `is_exception` | all 286 minus-number texts are compared |
| ParserAgreement chains | 786 of 1758 minus texts | 972 given up by Menhir, 936 of which are given up without the minus too | |
| ParserAgreement changed terms, 4000 | 0 | 5 minus texts, all given up | minus before a number is nearly never drawn here |

(Measured on 2,000 to 20,000 fresh draws from the generators, not on the seeded
run itself.)

Also not drawn by any property of this PR: selections, typing order, Delete
against Backspace, probes, projectors. The PR changes printing and layout, not
editing, so the gap that matters is Format over generated programs.

## Exceptions

1. **Menhir gives up on a minus before an applied pattern** (`fun -5(x) -> 1`,
   six named texts). The AST cannot say the hole the editor makes. A user sees
   no difference: the editor's parser takes over. **Justified.**
2. **"Menhir still misses negative numbers written like `-1.0e3`"** (the PR
   description). The sentence is narrower than the fact: Menhir gives up on
   every float with an exponent, positive too (`1.0e3`, `fun 1.0e3 -> 1`), on
   `1_000` and on `-infinity` in a pattern (tried). It only costs speed.
   **Justified**; the wording could say "exponents".
3. **A minus keeps its space unless the operand is a literal** (`- x`,
   `- 1 .x` in the printer's one-line text, `- - 2`). This is the rule, not a
   test exception; `- -` must stay apart, else it is another operator.
   **Justified.**
4. **The excuses of `a program reads back as itself`** belong to the PRs below;
   this one only adds atoms and forms to its generator. No minus-number text is
   excused (table). Not judged further here.
5. `negative_numbers` has no exception.

## Older faults that the wider laws met (not this PR's)

Both stay with this PR's `PrettySegment.re` reverted (tried), so both are older.

* **Format never lays out the inside of a `| … =>`.** `case x | ( - 5 , - 6 ) => 7 end`
  keeps its spaces, while the same minus elsewhere is pulled to its number.
  Cosmetic. `formatting_signs` leaves rule patterns out.
* **A second Format can differ from the first** when a multi-line `case` or
  `let` in parentheses is in an operator chain:
  `case x | - 1 => - 2.5 end ** case x | - 1 => - 2.5 end - 1.5 - [ - 1 , 2 ]`
  at width 80 first ends `end - 1.5 - [-1, 2]`, then breaks before each `-`.
  Same program both times. `formatting_signs` draws no `case` or `let`.

## Laws added on this branch (tests only)

* `Test_ExpToSegment.negative_anywhere`: draws a number (`Int`, `SInt`, `Float`,
  with `0.0`, `1e-7`, `1e22`) and puts it at any expression or pattern place of
  a generated program; on one line and formatted. Uses `QCheck_Util.arb_exp`;
  only the place and the number are new. Nearest existing: `negative_numbers`
  (three hand-listed places), which it could replace. About 3 of 600 cases are
  thrown away (the program does not print back even with a name there).
* `Test_PrettyPrint.formatting_signs`: nearest existing are
  `Written.gen` (Test_RoundtripFuzz) and `gen_chain` (Test_ParserAgreement).
  They could not be used as they are: Format already changes 28 of 1,200
  `Written` and 118 of 1,200 chain formattings (as compared by
  `Printed.equal`; mostly unfinished or unusual programs, the same without this
  PR's layout change).

Both pass at seeds 42 and 1 to 7.

## Not tried yet

The ten planted mistakes and the taking out of each repair.
