# The tests of #2894, read for the maintainer

Base a8c3fd198402 (A6.1) against origin/pbt-split/A1. **First version: the approach, the inputs and the exceptions. Planting is still to come.**

## For the maintainer (worst first)

1. **No random test prints a module member that is an expression or a `module`, a hole or stray token in a body, a `module … in`, or a signature.** These are what this pull request changes. Over 2,000 draws of the generator behind the print-and-read-back properties each of these was drawn 0 times (measured). Only hand-written examples hold the printing.
2. **`1 : { module ?:Int }` does not read back.** It prints as `1:({ module ?  Int })`, which reads as two members, `module ?` and `Int`. `dev` prints `1:({ module ? })` (the type is lost). The fault is older than this pull request (tried on `dev`, the step below and this head).
3. **The new size for "nested type holes" comes with an allowance of n^2 that it does not need today** (measured n^1.43; the check passes without the entry, against a limit of 1.45). With the entry, anything up to n^2.45 passes.

## 1. The approach

**The promise, in one sentence:** printing a module, a signature or a module name, unfinished ones too, gives text that reads back as the same program, with no member lost, split or merged.

What would make somebody believe it who knows nothing of the code:

| Property | Is it there? |
|---|---|
| print, read: the same term | **no**, only examples (`roundtrip_test`) |
| print, read: the same number of members | **no** (follows from the one above) |
| every state reached by editing prints as text that reads back | **no**: the editor fuzz has no `{` among its keys (0 of 400 runs have a module) |
| parsing a text twice gives the same, and the id table agrees with the term | yes: `editor-action fuzz: a parse repeats itself`, with the new "terms at their sorts". It never prints, and it asks the parser about itself |
| a second reader agrees (Menhir) | yes, but its generator draws only `let` and `type` members |

The one independent judge for printing (Menhir) does not see the new cases.

## 2. The inputs (measured, seed 42)

Programs of 2,000 (or the case count given) that have at least one:

| | `arb_exp(5)`: both exact-print fixpoints and the text round trip | `arb_exp(7)`: both Menhir laws | editor round trip (400 runs) | parse fuzz (800), never prints | `arb_exp_full` |
|---|---|---|---|---|---|
| module | 178 | 218 | 0 | 449 | 207 |
| member `let` / `type` | 64 / 63 | 92 / 85 | 0 / 0 | 209 / 61 | 87 / 101 |
| member expression | 0 | 0 | 0 | 378 | 81 |
| member `module` | 0 | 0 | 0 | 30 | 87 |
| member hole / stray token | 0 / 0 | 0 / 0 | 0 / 0 | 137 / 50 | 27 / 31 |
| member that needs parentheses | 0 | 0 | 0 | 74 | 18 |
| `module … in` | 0 | 0 | 0 | 17 | 225 |
| signature | 0 | 0 | 0 | 147 | 55 |
| signature item hole / stray | 0 / 0 | 0 / 0 | 0 / 0 | 30 / 53 | 0 / 0 |

- The curated branch of `gen_exp_sized` (`src/menhirParser/AST.re`, "Module literal bound by a let") makes only `let` and `type` members; the curated types make no `Sig`.
- `arb_exp_full` draws most forms, but no law that compares a print with the program uses it for expressions. It never draws a hole or stray token as a signature item (there is no constructor for one), so the headline `1 : { ? }` is in no generator that is used for printing.
- Nothing thrown away in these samples.

**An exhaustive pairing, tried** (every member and signature item kind alone and beside a probe, 955 programs; print, read, compare with `Printed.equal`): this head fails 5, the step below fails 154, and none fails on this head that passes below. All 5 are item 2 above.

A second print of an annotated name or ascription adds a pair of parentheses each time (`let y:(Int)` → `let y:((Int))`), on both heads. #2895, the next step, is said to repair this (read in the earlier survey, not tried).

## 4. The exceptions

### `Test_MakeTerm.terms_have_right_sorts`
> "The walk does not enter judgments. An edit can leave one half of a tile in a judgment and the other outside it" (`Some(Drv(_)) => true`), "a term the parse built itself, which has no tile" (`None => true`)

- Measured over 800 fuzz cases: 11,108 ids; **490 (4 %) pass because the table has no entry**, 540 (5 %) are shared by terms of several sorts and pass if the entry has any of them, **0 pass by the judgment arm**.
- What else it excuses: a parse that forgets to register a term, and a registration with the wrong term of the right sort.
- A user would not see it directly; it shows as a cursor inspector or a selection that knows nothing of a member.
- **Justified**, but the judgment arm is unused by this fuzz. Narrower: require an entry for every `Mod` and `Sig` term (to try when planting).

### `bench/scaling`: `hold(2., Statics, ["nested type holes"])`, and `largest` 4 → 16
> "A let looks for its names in all its definition holds, and so does resolving the names in a type (Typ.resolve_vars)."

- Measured at this head: n^1.43 over sizes 1 to 16, the last doubling ×2.5. Without the entry the check passes (limit 1.45).
- What else it excuses: any new cost in statics for this family up to n^2.45.
- The family is typed in one character at a time (`statics_only` still says so), and `largest` went from 4 to 16 with the comment about that removed.
- **Too wide for what it is.** Either drop the entry (0.02 under the limit, counts are deterministic) or keep it and say in the comment that 1.43 is what is measured. No user-visible behavior.

### `roundtrip_text_test("Module: parenthesized binder", "{ module (M) = 1 }")`
> "Text only: the editor molds the `M` inside the parentheses at MPat, and the term records only the expression."

- One program; only its text is compared, so a changed term passes.
- `(M)` as a module name is a mistake by the user; keeping its text is right. `dev` prints `module ? = 1` and loses it (tried).
- **Justified.**

### `A signature before an operator keeps its braces`
- Not written as an exception, but it asks only that the print has a `{` and a `}` somewhere. A print that lost a member, `y` of `{ x; y }`, would pass.
- The print does read back at this head (tried). **Too weak:** compare the terms.

### The parse fuzz's `KNOWN OPEN` (`Assert_failure` assumed away)
- Not from this pull request. 0 of 800 cases at seed 42. Justified as it stands.

## Not done yet
Planting mistakes and taking out the repairs; other seeds; a stricter law.
