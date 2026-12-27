# Reading of the tests: #2902 (first version; planting still to come)

Base read: origin/finish/lines-2902 (94ce4913e3) against origin/pbt-split/A6.8.

## For the maintainer (worst first)

1. **The PR's own full-run law is red.** "Menhir through ExpToSegment and back, more"
   failed at seeds 1, 3, 4 and 42 (42 is the default of `test/run_node.sh`); it passed
   at seed 2. Tried. PR CI runs only the quick tests, so nothing shows before landing;
   `make ci-extended` (nightly) and the pre-land full run will. Cause: the printer drops
   the parentheses around the right side of a `.`:
   - `x.(use Int in ?); b` (as a term) prints `x.use Int in ?; b`, another program.
   - `M.(if true then 1 else 2) + 3` prints `M.if true then 1 else 2 + 3`.
   - `use Void.(rec y -> ()) in ()` prints without the parentheses.
   This PR does not touch the printer; dev does the same for 9 of 10 such programs
   (the tenth, `(_.(type t = Void in x), _)`, is right on dev and wrong here; it comes
   from a step below, not tried which). A user who typed the parentheses keeps them;
   the fault shows for terms without them (generated, evaluated). Tolerable for users,
   not for a test.
2. **The excuse for giving up is far too wide.** Any parse failure is forgiven if the
   program holds any invalid token anywhere: 23 % of quick draws and 38 % of full draws
   are excused in advance; 0.4 % and 2 % actually give up.
3. **The two forms the PR is about are hardly ever drawn.** `{ x : A }`: 0 of 3000
   quick-size draws, 7 of 3000 full-size (so about one run in five of the 100-case law
   sees one). A constructor's name as a label: 17 and 57 of 3000.
4. **The parser-against-parser law shrank from 1000 cases to 100** (5 in the quick run),
   and the hand-written agreement tables (`agrees_on_each_test`) moved from Quick to
   Slow, so PR CI no longer runs them.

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

## 4. The exceptions

| Exception | Excuses | Also lets through | For a user | Verdict |
|---|---|---|---|---|
| `may_give_up`: any invalid token, or a `hint` holding a `test` (Test_Menhir.re) | P1: pass with nothing compared; P2: the editor read instead. 0.4 % / 2 % of draws | any parser failure in 23 % / 38 % of draws, lexer errors included; an invalid type *pattern* is not even in the list | the give-up itself is only slower: right | **too wide**: excuse only if the same term with its invalid tokens made holes is read |
| `gives_up_on_each_test` texts (let-in, module-in, type-in as a member; nested test hint; invalid applicand in a case) | those texts | nothing | slower only | justified |
| `unmark_fields` before P2 | 1 of 3000 draws is rewritten | only that field's error mark | not user text | justified |
| `same_reading` ignores parentheses and projectors | all of P1 | a fast parser that adds or drops grouping parentheses is fine; the `(…)` kept by a hole also goes uncompared, and so do hole tokens | right for grouping | **narrow**: compare hole tokens too (to be tried by planting) |
| quick law at 5 cases | — | almost everything | — | **not justified** as a check of the PR (see planting) |

## Not done yet

Planting (section 3), stricter laws on this branch.
