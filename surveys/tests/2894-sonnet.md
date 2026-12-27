# The tests of #2894, read for the maintainer

Base a8c3fd198402 (A6.1) against origin/pbt-split/A1. "Tried" means run; "read" means read only.

## For the maintainer (worst first)

**Holes**

1. **Random tests almost never look at what this pull request changes.** Of 26 mistakes planted one at a time (14 repairs taken out, 12 likely slips), the random laws noticed **2** at seeds 2 and 3. The reason: the generator behind the print-and-read-back laws draws no expression or `module` member, no hole or stray token in a body, no `module … in` and no signature (0 of 2,000 draws). A generator change that adds the first two is on this branch.
2. **Nine planted mistakes made no test fail** (most seed-1 runs were cut off before the end, see "Not tried"). The ones a person would meet:
   - `if` forgotten when deciding on parentheses: the member `if x then 1 else (1; 2)`, then `; x`, would print without them.
   - the same for `use`: `use Int in (1; 2)`.
   - a stray token among signature items is dropped: `1 : { 1abc }`.
3. **Four of the repairs can be taken out and nothing fails:** parentheses in `type T = …` members, in signature `type` items and around `module … in` definitions, and parentheses around a lone piece in a type binder. The last was checked by a complete run. I found no program that needs any of the four, so they may be dead code (read, not proved).

**Faults**

4. **`1 : { module ?:Int }` does not read back.** This head prints `1:({ module ?  Int })`, which reads as two members, `module ?` and `Int`. `dev` and the step below print `1:({ module ? })`, losing the type. The fault is older than this pull request; its form here is new.

**Exceptions**

5. **The n^2 allowance for "nested type holes" is not needed today:** n^1.43, and the check passes without the entry (limit 1.45). With it, anything up to n^2.45 passes. Too wide.
6. **"A signature before an operator keeps its braces" asks only for a `{` and a `}`.** A print that lost a member would pass. Too weak.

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

## 3. The holes: what noticed each planted mistake (tried)

Each was planted alone and run through the print and parse suites (`MakeTerm`, `ExpToSegment*`, `Round-Trip*`, `TextRoundtrip*`, `Menhir*`, `FastParse*`, `Printed`, `PrettyPrint*`) at seed 1, and through the suites with random laws at seeds 2 and 3. Both seeds agreed everywhere. The unchanged head passes seeds 2 and 3.

"Pairs" is the temporary exhaustive check of section 2 (955 programs): how many fail; 5 is the unchanged head. It is not on this branch.

| Planted | Random law that failed | Example that failed | Pairs |
|---|---|---|---|
| repair out: `{ ? }` signature loses its hole | none | Secondary round trip "Signature: only an explicit hole" | 6 |
| repair out: split-off members not put in the id table | **parse fuzz** | A parse repeats itself | 5 |
| repair out: split-off `?` stays an expression | none | MakeTerm "A hole split off…", "Broken and cross-sort…" | 5 |
| repair out: signature braces where an expression goes | none | "A signature before an operator…" | 5 |
| repair out: `x !!! y` member becomes a hole | none | "An unknown operator stays…" | 5 |
| repair out: no parentheses around any member | none | "Insert parentheses at module item boundaries" | 131 |
| repair out: none in a `type` member | none | **none** | 5 |
| repair out: none around a signature pattern | none | "One pattern in a signature stays one item" | 10 |
| repair out: none in a signature `type` item | none | **none** | 5 |
| repair out: none around `module … in` | none | **none** | 5 |
| repair out: lone piece of a module name bare | none | "Module: parenthesized binder" | 5 |
| repair out: lone piece of a type binder bare | none | **none** (complete run) | 5 |
| repair out: pieces of a hole not spaced | **editor round trip** | | 5 |
| repair out: `?` item molded at the wrong sort | none | Secondary round trip, several | 5 |
| parentheses decided as if mid-item | none | "Insert parentheses…" | 26 |
| `let` body not looked into | none | **none** | 5 |
| `if` forgotten | none | **none** | 26 |
| `use` forgotten | none | **none** | 26 |
| split-off `?` lost | none | "A hole split off…" | 5 |
| stray token in a signature dropped | none | **none** | 6 |
| stray token member becomes a hole | none | MakeTerm "Invalid token", Menhir | 19 |
| a `?` member forgets how it was written | none | Secondary round trip | 5 |
| expression member never parenthesized | none | "Insert parentheses…" | 61 |
| `module` member never parenthesized | none | "Insert parentheses…" | 40 |
| all separators of a hole share one id | none | **none** | 5 |
| signature items reversed | none | many | 101 |

Which property should have seen them, and the smallest change:
- The parentheses and the lost or changed items: **print, read, same term**. The generator change and the law below are the two ways.
- The shared id: no law asks that printed tokens have distinct ids. The exact-print laws would, if their generator drew holes with several pieces (read, not tried).

### On this branch (tests and test generator only)

1. `ExpToSegment.Modules` (in `test/Test_ExpToSegment.re`, `Slow`, adds nothing to the quick tests, about 2 s in the full ones): *a module or signature prints as text that reads back as the same program.* The expressions' parentheses are taken out of the term first, so the printer has to supply them. 236 programs: each member and signature item alone and beside a few neighbours. `module ?:Int` in a signature is left out (fault 4). **Passes on this head. Not run against the planted mistakes or the step below**; the similar "pairs" column is the evidence that it should catch `if`, `use` and the stray signature token, not proof.
   - Nearest existing: `roundtrip_test` (same file) compares text written with its parentheses, so it cannot ask the printer to add them. The texts are hand-listed because `gen_exp_full` has no hole or stray signature item.
2. `src/menhirParser/AST.re`, `gen_exp_sized`: a generated module also has expression members and `module` members. **The random laws pass with it at seeds 2 and 3.** Not tried against the planted mistakes. Signatures are still not drawn.

## Faults found, besides fault 4

- A second print adds parentheses to an annotated name or ascription every time (`let y:(Int)` → `let y:((Int))`; `1:({ ? })` → `1:(({ ? }))`). Also on the step below, and on `dev` for signatures.
- At seed 1 four full tests fail on this head **and** on the step below, so they are not this change's: `MenhirCorpus` 65, 69, 71 (Menhir and MakeTerm read a `hazel-programs` file differently; 65 is `docs/reference/cards.hz`) and `Round-Trip: Fuzz` 0. Not checked on `dev`.

## Not tried
- 23 of the 27 seed-1 runs were killed before the end (exit 143, cause not looked into). Mostly `PrettyPrint*`, `RoundTrip.*`, `Round-Trip: Fuzz` and `TutorialLessons` were not reached. So "none" in the table means no test **that ran**, except where "complete run" is said; `RoundTrip.Modules` might catch some of them. The random laws ran completely at seeds 2 and 3.
- The new law and the generator change against the planted mistakes.
- The quick suite, `make ci-check`, `make ci-test-perf`.
- Delete against Backspace and selections inside modules: the editor fuzz has no `{` at all (read and measured), so no action order in a module is tested by it.
