# Reading of the tests of #2895 (stop adding parentheses on every print)

Base: `origin/pbt-split/A6.1`. Head: `origin/finish/lines-2895`. "Tried" means I ran it; "read" means I read it.

## Page for the maintainer (first version: holes come after planting)

Worst first. All tried, on head and on the base.

1. **The pull request adds parentheses to module types that dev prints without them.**
   `module M : { let x : Int } = M2 in M` prints as `module M:({ let x:Int }) = M2 in M`.
   dev prints `module M:{ let x:Int } = M2 in M`. The same for `N.T`, `A -> B`, `T(Int)`, `rec`,
   `poly`, `A ... B`, sums, `^^fold(Int)`; also for `module` items inside `{ }`, and in evaluation
   display settings. Editor parser and Menhir read the bare form the same. No test notices:
   the only two tests of a module binder use `Int` and `(a=Int)`. Cause: `parenthesize_mpat`
   wraps with `paren_typ_assoc_at(Precedence.max)`, though the one case that needs parentheses
   (the labeled field) is already wrapped by `parenthesize_typ` itself.
2. **Hints gain parentheses dev did not print.** `hint x test true end` prints as
   `hint (x) test true end`; so do `hint f(x) …` and `hint "a" ++ "b" …`. Both parsers read them
   bare. The reason given (a `test` inside the hint) applies to none of these.
3. **No property says "no parentheses that the reading does not need"**, which is the promise. The
   new law asks only that two prints are equal, so item 1 passes it (`module M:(N.T)` is stable).

## 1. The approach

Promise: printing adds only the parentheses that the editor's parser and Menhir need, and printing
again adds none.

| Property somebody would need | There? | Judge |
|---|---|---|
| A print reads back as the term (editor) | `Printed` law (quick), Menhir laws (full only) | parser |
| Menhir reads a print as the term | "through ExpToSegment" (full only) | second parser |
| A second print changes nothing | new annotated-binder law: 18 strings only | text |
| Each added parenthesis is needed | **missing** | |
| Printer precedence = the editor's | `ExpToSegment.Precedence`, 93 forms | editor's molds: independent |
| Associativity (which side is wrapped) | only hand examples; missing as a law | |

"Menhir and maketerm are equivalent" compares the two parsers with each other on one print, never
with the printed term, so parentheses missing for both would pass (read).

## 2. The inputs

Counts from 1,000 draws of each generator (seed 17, tried, temporary probe).

`arb_exp(7)`, which feeds both Menhir round-trip laws (1,000 cases, **full tests only**: Alcotest
skips `QCheck_alcotest.to_alcotest` laws under `-q`, their default being `Slow`):

| form | draws of 1,000 |
|---|---|
| pattern annotation | 29 |
| … of an arrow type | 0 |
| expression ascription `e : T` | 0 |
| module binder with a type | 0 |
| hint | 0 |
| explicit parentheses | 0 |
| theorem, signature | 0 |

`arb_exp(5)` (segment fixpoint, text round trip, 50 cases each): 13 pattern annotations in 1,000.
None of the draws of `arb_exp(7)` or `(5)` was unreadable to the editor reader, so these laws
throw little away.

`arb_exp_full` draws the missing forms but also many runtime-only and malformed ones: 451 of 1,000
read back as another term (editor), so it cannot be used unfiltered.

New annotated-binder law: 3 binders × 6 types = 18 cases, drawn at random with replacement; the
quick run tries 5. It has no sum, type projection, type application, signature or `rec`, that
is, hardly any of the types that the new pattern branch wraps.

Precedence test: 93 cases, all compared, 1.5 s for these and the new law together. It skips every
sort but expression, pattern and type.

## 4. The exceptions

| Exception | What it excuses, and what else | A user would call it | Verdict |
|---|---|---|---|
| `LogicalOrLegacy` → min (precedence test) | 1 form, an expression hole | right | justified |
| `Plus`, `SumSingle`, `ModBody` types → min | 3 forms. Any precedence for them is accepted if it is the lowest; so signatures and sums are wrapped everywhere an operand stands | extra parentheses | too wide for `ModBody` (see item 1); for sums, "Menhir needs it" is false in the cases I tried (`type R = + L + N in 1`, `[+ L + N]`, `rec S -> + L + N(S)` read alike bare). dev prints the same: a follow-up |
| `Rec`, `Poly`, `TypAbs` → `let_` | 3 forms | right | justified |
| unary minus pattern → max; labeled entry → comma | literals and tuples | right | justified |
| sorts other than Exp, Pat, Typ are left out | `MPat`, `Sig`, `TPat`, rules, derivations: exactly where item 1 is | wrong for `MPat` | narrow |
| Pattern annotation: only `Parens`, atoms, names, lists, `()`, `?` stay bare | every other type is wrapped, also `M.T`, `T(Int)`, `proof_of … end`, `^^fold(…)`, which both parsers read bare | extra parentheses | too wide; dev prints the same, so a follow-up |
| Hint: only atoms, `?` and parentheses stay bare | every other expression | wrong for `x`, `f(x)`, `"a" ++ "b"` | **not justified**: wrap only a hint that holds a test |
| `Printed` law made doubled parentheses one (older than this PR) | any doubling in expressions, patterns, types: exactly this PR's fault | wrong | **not needed**: removed on this branch, the law passes on head and base at seeds 1, 2, 3 |
| ErrorPrint quotes with `Structural` (only the user's parentheses) | read; three error texts I compared are the same as dev's | right | justified |

On the base `fun x:(Int) -> x` prints as `fun x:((Int)) -> x`; on head both prints are
`fun x:Int -> x`. I compared 41 source programs on both.

## Stricter laws tried
- `Printed` law without the collapse of doubled parentheses (commit on this branch).

## 3. The holes (to come)
