# Counts for the tour of #2898

For the tour only; not part of the pull request's change.

## The properties

| property | cases | really compared | excused | thrown away |
|---|---|---|---|---|
| Printed and read back, no state of a running program binds with `let` a name that its text binds with `module`. | 40 | 40 (320 shown states, 318 of them still showing a `module`) | 0 | 0 |
| `t.(e)`, printed with its parentheses or after a step has taken them away, reads back as `t.(e)`, not as a field name, and prints the same again. | 500 | 500 (76 names, 134 literals, 290 compound) | 0 | 0 |

Full run, seed 42. Also passed at seeds 7 and 99. The quick suite runs 1 case
of the first (0.1 s) and 8 of the second (0.3 to 0.4 s).

Left out by the first: a wrong definition, body or signature passes, and so does
a binding that is dropped altogether; six steps only; the programs are
`gen_program(~stuck=false)` inside a lowercase module. "Reads back as" in the
second is up to parentheses; the second clause is what counts them.

## Exceptions that are left

| text | count | verdict | reason |
|---|---|---|---|
| `fun y -> { type T = Int; let x : T = y }` shows `fun y:(?) -> (let x = y in (x=x))` | 1 named test | to be repaired (dev too) | elaboration would have to keep the module's shape |
| `let x = 2 in ((x)=1, 3)` shows `((x)=1, 3)` | 1 named test | to be repaired (dev too) | a tuple is a value; its label keeps no environment |
| after a dot, what is in parentheses gets no second pair | every such label | justified | it is enclosed already |
| a signature item's own types show with ascriptions off | every item | justified | an item without its type says nothing |
| a sum as an item's type has no parentheses | every such item | justified | the item ends at `;` or `}` |

Gone: literals bare after a dot (and the float spelled as a name, now the same
rule); `module` for a capital name without the mark; the module branch for an
ascribed name (elaboration strips the signature); the reader's
`is_bare_literal`; the projection law's `assume`.

## Planted mistakes

One build each. The projection rows were repeated on the final law in the quick
suite; the others ran on the law as it was after the first commit.

| mistake | noticed by | not noticed by |
|---|---|---|
| mark lost on new ids (the fault) | module law (seeds 42, 7, 99, 1, 2) | |
| module never printed as `module` | module law | |
| every `let` variable printed as `module` | "forms where a label should be" and others | both laws |
| a name bare after a dot | projection law (quick: 5 seeds of 5) | |
| a literal bare after a dot | projection law (quick: 4 of 5) | |
| facing side swapped | projection law (quick: 3 of 5) | |
| operator never enclosed | projection law (quick: 5 of 5) | |
| parentheses enclosed twice | projection law (quick: 5 of 5) | |
| item's ascriptions hidden | "An expression in a type prints as it does alone" | |
| item types not cleaned | the same | |
| `Sum` case out | "Module items, and binders in odd places" | |
| `f_sig` out | "type t = { let x : Int } in 1" (hole operators) | |
| item type not parenthesized | nothing | the ExpToSegment groups, the quick suite |
| named item pattern bare | nothing | the same |
| stuck projection drops its environment | "A stuck computed projection shows values, not names" | the evaluator/stepper comparison (its equality does not look there) |

The two unnoticed ones probably need hand-built or malformed items (not tried).

## What was found, as programs

* `fun y -> module m = 1 in m` showed `let m` after running (module law).
* `t. ()`, a literal after a dot, printed without parentheses reads back as a
  broken label (projection law, once its exception was gone). No program of a
  user is known to reach it.
* Seen by the reader, not by a property: `let x = 2 in (a=1).(x)` showed
  `(a=1). (x)` as its result; repaired in the evaluator.

## Not tested, not run

No generator draws signatures of several items, so the item rules rest on
examples. No property compares the evaluator's result with the stepper's on
drawn programs. Not run: `bench/perf-compare.sh` (the evaluator changed, in the
stuck case of a computed projection only); the slow Evaluator suites to the end
(stopped after 30 minutes in IncrTypes); dev itself; the editor in a browser.
