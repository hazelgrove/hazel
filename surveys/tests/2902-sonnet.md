# Reading of the tests: #2902

Base read: origin/finish/lines-2902 (94ce4913e3) against origin/pbt-split/A6.8.

## For the maintainer (worst first)

1. **The PR's own full-run law is red.** "Menhir through ExpToSegment and back, more" failed
   at seeds 1, 3, 4, 5, 6 and 42 and passed at seed 2 (tried). 42 is the default of
   `test/run_node.sh`. PR CI runs only the quick tests; the nightly `make ci-extended` and the
   pre-land full run will meet it. The printer drops the parentheses around the right side of
   a `.` (section 5). Fix the printer in its own PR. Not this PR's code.
2. **Three of the PR's repairs can be undone and every quick test still passes** (tried):
   - `(A=1)`: constructor names as labels removed from the fast parser.
   - `{ x : Int }`: the fast parser gives up on it again.
   - `1 : (+ Void)`: likewise.

   In the full run each is noticed by one hand-written table, and for the last two by no
   generated law. A new quick law on this branch catches all three at three seeds.
3. **The quick run's generated laws noticed none of 15 planted mistakes.** They run 5 and 20
   cases. What the quick run does notice, it notices through hand-written examples.
4. **The excuse for giving up is too wide.** A parse failure is forgiven if the program holds
   any invalid token anywhere (23 % of quick draws, 38 % of full ones). In 3000 full draws
   it forgave 5 failures that the token did not cause; all 5 were the printer fault of point 1.
5. **The two forms the PR is about are hardly drawn.** `{ x : A }`: 0 of 3000 quick-size
   draws, 7 of 3000 full-size. A constructor's name as a label: 17 and 57 of 3000.
6. **Less is checked than before.** The parser-against-parser law went from 1000 cases to 100
   (5 quick), and the agreement tables (`agrees_on_each_test`) moved from Quick to Slow (read
   in the diff).

## 1. The approach

Promise: the fast parser reads a text as the editor's parser does or gives up, what the
printer writes reads back, and `{ x : A }` and constructor labels are now read.

Properties that would make a stranger believe it:

| Property | There? |
|---|---|
| P1 printed term: editor's reading = fast reading | yes ("Menhir and maketerm are equivalent") |
| P2 printed term: reading = the term | yes ("through ExpToSegment and back") |
| P3 hand-written and malformed text: the two agree or the fast one gives up | from the step below (Test_ParserAgreement, 10 quick / 20000 slow); unchanged here |
| P4 gives up only for a named reason | partly: P1/P2 allow it through `may_give_up`, which names too much (below) |
| P5 the PR's two new forms are read, on many programs | no law or aim asks for them |

P1 and P2 are drawn separately, so "editor = fast = term" is never asked of one case.
P2 asks the editor only when the fast parser gives up. One law comparing all three would
say both and need one draw.

Judges: P1's judge is the editor's parser (independent). P2's judge is the term itself
under `Printed.equal` (src, with its own law in Test_Printed). "Keeps its meaning" in the
description means equality of terms; nothing is evaluated.

## 2. The inputs

Measured by sampling the laws' own generators, 3000 draws each, seed 1, with a temporary
test (not committed). "compared" means a reading was checked against something.

| Law, size | compared | gave up and excused | excuse armed |
|---|---|---|---|
| P1 quick (fuel 2, size 5; 5 cases run) | 99.6 % | 0.4 % (passes with nothing compared) | 23 % |
| P1 full (100 cases run) | 98 % | 2 % (nothing compared) | 38 % |
| P2 quick (20 cases run) | 100 % (the 0.4 % against the editor) | 0.4 % | 23 % |
| P2 full (1000 cases run) | 100 % (the 2 % against the editor) | 2 % | 38 % |

- Size: 23 % of quick draws and 22 % of full draws print as 3 characters or fewer
  (a leaf or nearly).
- Text is only what `ExpToSegment` writes, on one line: no newlines, comments, extra
  parentheses, other spacing or projectors (0 of 3000 each).
- Never drawn: the concave hole `⧖` (all sorts), multiholes, `proof_of`, `proof_object`
  (weight 0), unfinished text of any kind (an unclosed bracket, a missing operand other
  than a `?`). Orders of edits, selections, Delete and Backspace do not apply to these laws.
- The PR's edits to the curated generator `gen_exp_sized` (partial application, several
  labels for a builtin) do not reach P1 or P2: both draw from the derived generator
  `gen_exp_full`. Read in AST.re; other suites do use the curated one.

## 3. The holes (planted one at a time, then taken out)

Quick = the `MenhirParser` suites with `-q`, seeds 1, 2, 5. Full = the same suites without
it, seeds 2, 5, 6. "A" = parser against parser, "B" = round trip, "R" = the random texts of
Test_ParserAgreement (from the step below). B is red at seeds 5 and 6 without any plant, so
only seed 2 counts for B.

| Mistake (R = a repair of this PR taken out) | Quick | Full: generated laws | Full: examples |
|---|---|---|---|
| M01 R: no constructor names as labels (Parser.mly `label`) | **nothing** | A at seed 5 only | 1 table |
| M02 R: give up on an ascribed module member | **nothing** | **none** | 4 |
| M03 R: give up on `+ Void` | **nothing** | **none** | 1 |
| M04 R: MakeTerm splices `+ Void` again | 1 example (step below) | none | 2 |
| M05 R: module item not unmarked | 3 examples | none | 3 |
| M06 R: one-entry tuple label only for `Var`/`Label` | 1 example | none | 1 |
| M07 R: deferral not unmarked | 1 example | none | 1 |
| M08 R: `param_slot` without `IndicationTyp` | 2 examples | none | 2 |
| M09 R: argument list not unmarked | 1 example | none | 1 |
| M10 `unmarked` drops the outer indication | 1 example | none | 1 |
| M11 `x : A` as a member loses the type | 1 example | R, B (all 3 seeds) | 5 |
| M12 a constructor label is lowercased | **nothing** | R, A, B (all 3 seeds) | 1 |
| M13 an invalid module item loses its token | 2 examples | R | 3 |
| M14 a labeled `_` does not defer | 2 examples | R | 4 |
| M15 `f(_)` is an ordinary application | 5 examples | R | 5 |

**Smallest change that closes the quick holes (tried, commit "a law over the forms…"):**
"Menhir reads the new forms as the editor does": small programs of exactly these forms;
printed; the fast parser reads them as the editor does and as the program printed. 40 cases
quick, 500 full.
- Without a plant it passes at quick seeds 1, 2, 5 and full seeds 2, 5, 6.
- It fails under M01, M02, M03 and M12 at all six. It was not run against the other plants.
- It assumes away programs with the printer's dot fault (`dots_take_names`); about 500 of
  512–514 draws are kept. Remove that assumption when the printer is fixed.
- Cost in the quick run: not isolated. The quick `MenhirParser` suites took 3.5–4.5 s with it
  and 2.8–3.9 s without (noisy). If that is over 0.5 s, lower `~quick`.
- Nearest existing things: the two laws in Test_Menhir.re and `gen_curated_entries` in AST.re.
  Both draw the whole grammar, where these forms are rare.

The better long-term change is to make the derived generator in AST.re draw an ascribed
module member and constructor labels often, so every user of it gains. Not tried.

## 4. The exceptions

| Exception | Excuses | Also lets through | For a user | Verdict |
|---|---|---|---|---|
| `may_give_up`: any invalid token, or a `hint` holding a `test` (Test_Menhir.re) | P1: pass with nothing compared; P2: the editor read instead. 0.4 % / 2 % of draws | any parser failure in 23 % / 38 % of draws, lexer errors included; an invalid type *pattern* is not even in the list | the give-up itself is only slower: right | **too wide**: excuse only if the same term with its invalid tokens made holes is read |
| `gives_up_on_each_test` texts (let-in, module-in, type-in as a member; nested test hint; invalid applicand in a case) | those texts | nothing | slower only | justified |
| `unmark_fields` before P2 | 1 of 3000 draws is rewritten | only that field's error mark | not user text | justified |
| `same_reading` ignores parentheses and projectors | all of P1 | a fast parser that adds or drops grouping parentheses is fine; the `(…)` kept by a hole also goes uncompared, and so do hole tokens | right for grouping | **narrow**: compare hole tokens too (to be tried by planting) |
| quick law at 5 cases | — | almost everything | — | **not justified** as a check of the PR (see planting) |

Notes on the table:
- `may_give_up`: the repair is the second test commit (`without_excuse`): excused only if the
  same program, its invalid tokens made holes and its hint emptied, is read. Measured on 3000
  full draws: 61 excused before, 56 after; the other 5 all have the dot fault. It was not run
  as a law. Expect law A's full run to turn red at some seeds until the printer is fixed, so
  take it after that fix.
- `same_reading` and hole tokens: read in the code only; no plant was made for it, and the
  generated prints write every hole `?`. Treat the "narrow" verdict as a suggestion.
- `dots_take_names` (mine, in the new law): excuses the dot fault only. Justified until fixed.

## 5. The fault the laws meet: parentheses lost right of a `.`

Tried by reading each program with the editor's parser, removing all parentheses from the
term, printing it and reading that. "dev" is origin/dev at 6298662c70.

| Program | This PR prints | dev |
|---|---|---|
| `x.(use Int in ?); b` | `x.use Int in ?; b` (differs) | same fault |
| `M.(if true then 1 else 2) + 3` | `M.if true then 1 else 2 + 3` | same fault |
| `x.(fun y -> y); z` | `x.fun y -> y; z` | same fault |
| `x.(fun y -> y)(2)` | `x.fun y -> y(2)` | same fault |
| `x.(use Int in ?) + 1` | `x.use Int in ? + 1` | same fault |
| `(x.(let y = 1 in y), z)` | `(x.let y = 1 in y, z)` | same fault |
| `[(().(type x = _ in _)), _]` | `[().type x = _ in _, _]` | same fault |
| `^x.(forall ``x`` -> o) \|> c` | `^x .forall ``x`` -> o \|> c` | same fault |
| `use Void.(rec y -> ()) in ()` | `use Void.rec y -> () in ()` | same fault |
| `(_.(type t = Void in x), _)` | `(_ .type t = Void in x, _)` | **right on dev** |

The last one is a difference from dev. This PR does not change ExpToSegment.re, so it comes
from a step below; which one was not looked for. A user who types the parentheses keeps them;
the fault shows for terms without them (generated, and possibly evaluated or agent-written
ones; not tried in the editor).

## Not tried

- Fixing the printer.
- The whole quick suite, `make ci-check`, `make ci-test-perf` (no source change here).
- Plants at more seeds, and the new law against M04–M11 and M13–M15.
- The `without_excuse` commit as a law in either run.
- Anything in the editor or a browser.

The measurements and plants used temporary code that is not committed.
