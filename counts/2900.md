# #2900: counts for the tour

Not part of the pull request's change. Full run at seed 42 unless said.

## Properties

| property, in words | cases | really compared | excused | thrown away |
|---|---|---|---|---|
| A negative number anywhere in a program, alone, called or negated, reads back with the minus on it: the negation of its digits in an expression, the number itself in a pattern. Printed on one line and formatted. (`negative_number_keeps_its_minus`) | 600 | 600 | 0 | 0 |
| Formatting a program keeps the program. (`format_keeps_the_program`) | 1000 | 1000 | 0 | 0 |
| After Format, every minus of a number stands against its digits. (`format_puts_each_minus_on_its_digits`) | 1000 | 1000 | 0 | 0 |
| Formatting a formatted program changes nothing. (`format_twice_changes_nothing`) | 1000 | 1000 | 0 (2 at seeds 4 and 5) | 0 |
| A written program reads back as itself. (from the PRs below; its generator gains negative patterns and more forms here) | 152 | 150 | 0 | 2 |
| Menhir reads what the editor reads, or gives up. (random texts) | 20000 | 8134 | 0 | 11866 given up by Menhir |

Quick tests: the first four run on 12 and 10 cases, about 0.1 s and 0.4 s.
The first law's 12 quick cases miss two of the planted mistakes below, which
the full run and the quick examples notice.

## Exceptions

| text | count | verdict | reason |
|---|---|---|---|
| A second Format may differ in whitespace only, if the first broke a line inside a tile | 0 at seed 42, 2 at seeds 4 and 5, of 1000 | tolerable | older than this PR: widths count the whitespace inside a tile |
| Known fault: `[      1 ] + 2` at width 20 gives `[1]` / `+ 2`, then `[1] + 2` | 1 named example | to be repaired | dev has it; measuring widths without typed spaces changed 3 expected layouts (tried) |
| Known fault: Format does not lay out a case rule's pattern: `\| ( 1 , 2 ) => 7` keeps its spaces | 1 named example | tolerable | dev has it; laying it out breaks `hd::tl` over two lines (tried). Signs are pulled in now |
| Menhir gives up on a minus before an applied pattern (`fun -5(x) -> 1`) | 6 named texts | justified | the AST cannot say the hole the editor makes; the editor's parser reads it |
| The minus hugs only a number: `- x`, `- - 2` keep the space | printer rule | justified | `--` is another operator |

Gone in this round: the law on negative numbers no longer excuses any program
(the ones it did had lost the `_` of a partial application), and the formatting
law now draws `case` and `let` and checks signs in rule patterns.

## Planted mistakes

| mistake | noticed by | not noticed by |
|---|---|---|
| `-0` no longer groups as a negation | negative law (quick and full); example `Negative values group like unary minus` | formatting properties |
| `SInt` is never negative | negative law (full); the same example | negative law's quick cases; formatting properties |
| A negative pattern no longer groups as a negation | negative law (full); `ExpToSegment.Precedence` `Pat UnaryMinus` | negative law's quick cases; formatting properties |
| Tightening forgets that a dot would join the digits | formatting law (quick and full); example `A projection dot stays separate` | negative law |
| The guard against a token that starts with an operator is gone | the line `nor does Format join them` (added now) | both laws; nothing noticed it before |
| The repair is off (sign spaces count in widths) | formatting law (quick and full); example `A sign's space does not move the breaks` | negative law |

With the repair off and the sign property muted, `format_twice_changes_nothing`
still fails: seeds 42, 1, 2.

## What the properties found here

The stricter laws of the reader passed on the pull request. A comparison with
dev over 20000 generated programs found one new fault, now repaired:

```
[- 1] + 22      width 17: [-1] / + 22, and a second Format: [-1] + 22
```

With the repair off, the second-Format property reports for example:

```
f(- 1) ** -2.5 - 1.5
```

An older one, on dev too, stays as a known fault:

```
[      1 ] + 2
```

## Not tested

Selections, typing order, Delete and Backspace, probes and projectors (the
change is in printing and layout). `neg_infinity`, `Nat` literals. Comments
between a minus and its number. The formatting programs are short chains; they
have no `type`, `if` or modules.
