# #2900 (a negative value used as a function): a reading of its tests

Read at f86c732f1b (origin/finish/lines-2900) against origin/pbt-split/A6.6.
**Cut short: no mistake was planted and no repair was taken out.** So nothing
below says which property notices which mistake.

## For the maintainer, worst first

1. **The computed-negative half of the promise rests on one law with three
   places.** No generator in the repo draws a negative number in an expression
   (0 of 3,000 draws from `arb_exp(2/5/7)` and `AST.arb_exp(7)`, 0 from
   `arb_exp_full`; tried). Only `negative_numbers` builds one: called, right of
   `-`, and `-v` called; `Int` and `Float` only. A wider law is on this branch.
2. **Nothing generated tests the Format half.** The PR changes
   `PrettySegment.re`, and its tests there are examples (`1 - -5`, `- 1 .x`,
   and the like). A law is on this branch.
3. **Applied negative patterns are never generated** (`fun (-5)(x) -> 1`: 0 of
   3,000; tried). Examples only.
4. No exception of this PR is unjustified. One sentence of its description is
   narrower than the fact (below).
5. **No program was found that the PR prints wrongly** (what was tried is
   below). Two older faults of Format showed up.

## The promise and the properties

Promise: wherever Hazel writes a negative number, the minus stays with the
number, so the text reads back as the same program, also after Format.

| needed to believe it | there? |
|---|---|
| a negative number anywhere in any program reads back as the negation (expression) or the number (pattern) at that place | three places only; added `negative_anywhere` |
| Format keeps the reading, pulls each minus to its digits, and a second Format changes nothing | missing; added `formatting_signs` |
| Menhir reads what the editor reads, or gives up | yes (ParserAgreement random texts, named negative patterns) |

Judge (read): `negative_numbers` compares a hand-built term with the editor
parser's reading, through `Printed.equal`, which compares terms and does not
call the printer. It is independent. The example `Negative values group like
unary minus` repeats cases of that law.

## Inputs (counted on fresh draws from the generators, not on the seeded runs)

| property | compared | thrown away | never or hardly drawn |
|---|---|---|---|
| `negative_numbers`, quick 4 / full 150 | all | none | `SInt`, int zero (it draws `n+1`), patterns (read); `-0.0` needs `n=0`, so about 7% of full runs draw it (computed) |
| Menhir and MakeTerm on `arb_exp(7)` | all | none | negative pattern in 265 of 3,000; applied one 0; negative expression 0 |
| laws over `arb_exp_full` | all | none | no negative number at all (0 of 3,000 at fuel 2, 0 of 500 full) |
| `a program reads back as itself`, quick (`Written.small`) | 2000 of 2000 | 0 | 581 texts have a minus before a number, 210 a negative pattern |
| same, full (`Written.arb`) | 1932 of 2000 | 68: 7 incomplete, 23 implied operand, 38 `is_exception` | all 286 minus-number texts compared |
| ParserAgreement chains, 20,000 | 786 of 1758 minus texts | 972 given up by Menhir; 936 of them also without the minus | |
| ParserAgreement changed terms, 4,000 | 0 | all 5 minus texts given up | minus before a number is nearly never drawn |

By reading: no property of this PR draws selections, typing order, Delete or
Backspace, probes or projectors. The PR changes printing and layout, not edits.

## Exceptions

| text | how much it excuses | what a user sees | verdict |
|---|---|---|---|
| "A minus before an applied pattern is no literal": Menhir gives up on `fun -5(x) -> 1` | six named texts | nothing: the editor's parser takes over | justified: the AST cannot say the hole the editor makes |
| "Menhir still misses negative numbers written like `-1.0e3`" (description) | wider than it says: every exponent float, also `1.0e3`; also `1_000` and `-infinity` in a pattern (tried) | nothing but speed | justified; say "numbers with exponents" |
| the minus hugs only a literal (`- x`, `- - 2` keep the space) | a printer rule, not a test exception (read) | right: `--` is another operator | justified |
| `is_exception` and the assumes of `a program reads back as itself` | no minus-number text (table) | | from the PRs below; not judged here |

`negative_numbers` has no exception.

## What was tried on the PR's behaviour, with no fault found

A throwaway probe put `-5` (Int, SInt, Float), `-0.0`, `neg_infinity`, `-1e-7`,
`-1e22`, an int zero spelled `-0`, and `- (-5)`, `- 5` into 40 expression places
and six negative values into 10 pattern places. It printed them four ways
(editable on one line, editable formatted at width 12, result view formatted,
result view on one line; the result view with ascriptions shown and bodies
unfolded) and read them with both parsers. No mismatch. A variable in the same
place was the control.

Format on random texts (1,500 token soups, 600 `Written`, 600 chains, widths 80
and 12), with and without the PR's `PrettySegment.re`: no input reads changed
only with the PR; some do only without it (`-1.5 .x`, `{ 1 . ( x ) . A }`).

## Older faults of Format (not this PR's)

Both also happen with this PR's `PrettySegment.re` reverted (tried). **Neither
was run on dev.**

1. Format does not lay out inside `| … =>`:
   `case x | ( - 5 , - 6 ) => 7 end` keeps its spaces, while the same minus
   elsewhere is pulled to its number. Cosmetic. It is the `Compound(Rule)` tile
   being placed as one piece (read).
2. A second Format can differ from the first, at width 80:
   `case x | - 1 => - 2.5 end ** case x | - 1 => - 2.5 end - 1.5 - [ - 1 , 2 ]`
   first ends `end - 1.5 - [-1, 2]`, then breaks before each `-`. Same program
   both times. The same shape with `11`, `33.5` and no minus was stable. A
   chain with `(let a11, b2222 = x in 1)` as operands was unstable too, with `y`
   in place of the minus term, so the minus is not needed. Cause not looked for.

## Laws on this branch (tests only)

* `Test_ExpToSegment.negative_anywhere`: a number (`Int`, `SInt`, `Float` with
  `0.0`, `1e-7`, `1e22`, max) at any expression or pattern place of a generated
  program, on one line and formatted. Nearest existing: `negative_numbers`
  (hand-listed places), which it could replace. It uses `arb_exp`; only the
  place and the number are new. 600 to 603 cases are tried for 600, so few are
  thrown away.
* `Test_PrettyPrint.formatting_signs`: nearest existing are `Written.gen`
  (Test_RoundtripFuzz) and `gen_chain` (Test_ParserAgreement). Not usable as
  they are: Format already changes the reading of 28 of 1,200 `Written` and 118
  of 1,200 chain formattings, the same or more without the PR. The new generator
  leaves out `case` and `let` (older fault 2) and the sign check skips rule
  patterns (older fault 1).

Seen: `formatting_signs` passed at seeds 42 and 1 to 7. `negative_anywhere`
passed at seeds 42 and 1 to 7. The quick suite with both passed at seed 42, and
the generated-property groups showed no failure at seeds 42, 1 and 2.

**Not shown: that either law fails on dev or with a repair taken out.** Do that
before taking them over.

## Not done

* Planting the ten mistakes and taking out each repair.
* Anything on dev.
* Time the new quick cases add; `make ci-check`, `make ci-test-perf`.

Likely holes, **by reading only**, to plant first: the zero-spelled-`-0` arm of
`sides`, the pattern arm of `Atom.is_negative` in `sides`, `SInt` in
`is_negative`, `joins_dot` in only one of layout and tightening, and the
`begins_with_potential_operator` guard in `PrettySegment`. Each seems to be
held by one example or none.
