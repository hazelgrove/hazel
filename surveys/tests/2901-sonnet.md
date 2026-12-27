# Reading of the tests of #2901 (keep a closing angle separate from the next operator)

Base `origin/pbt-split/A6.7`, head `origin/finish/lines-2901` (59d9cc927a).
First version: approach, inputs, exceptions. The planting results and the page for the
maintainer follow.

## 1. The approach

**Promise, in one sentence:** what Hazel prints for a type application reads back as the same
program also where the closing `>` meets an operator: `>` and a following `=` or `.` are
one token to the reader, so the printer must put parentheses there.

(Tried, with `./hazel format`: `m@<Int>=x`, `m@<Int>==x`, `m@<Int>.a` read as `>=`, `>=`,
`>.`; before `+ - > < ; |> :: && || != >= >. <= ** *. +. -. / ++` and `->` the space may go.)

**Properties that would make a stranger believe it:**

1. *Printing then reading gives the same program.*
2. *Removing the space after a closing `>` changes nothing.* This is the promise itself.
3. *The new parentheses appear only where they are needed.*

What is there:

| law | compares | judge | in the quick run |
|---|---|---|---|
| "Operators after a closing angle" (unit, 5 terms) | exact text, then `MakeTerm` and Menhir against the term | the two readers | yes |
| "PreserveExact segment fixpoint", plain and perturbed | a read text with its own exact print | **the code itself**: the term first printed is never compared | 5 cases each |
| "TextRoundtrip: parser-canonical exp text" | one read text with its own print | **the code itself** | 2 cases |
| "Menhir through ExpToSegment and back" | the generated program with Menhir's reading of its print | Menhir | **no** (Slow) |
| "Menhir and maketerm are equivalent" | two readings of one print | the other reader | **no** (Slow) |

- **Missing: law 2.** Every law reads the text as printed, spaces included. `m @< Int > == x`
  *with* its space reads correctly, so law 1 cannot see the fault this PR is about. Only the
  five hand-written terms can, by comparing the exact string. (Read; planting confirms or
  refutes below.)
- **Missing: law 3.** Nothing says that no other parentheses were added.
- **Asks for less than the promise:** the two segment fixpoint laws and the text round trip.
  A print that reads as another program passes them if that other program holds still.
- **Two that see the same programs:** "Menhir through ExpToSegment and back" and "Menhir and
  maketerm are equivalent" draw from `arb_exp(7)` with one seed: at seeds 42, 1 and 2 the
  two logs of 1,000 printed texts have identical counts in every column below.

**Helpers without a user here.** `ReadBack.re` (262 lines) is mostly unused in this PR:
`print_reads_back` has one caller, with two programs that the test first asserts to be
incomplete, so its strict half (same term, `typed_text_survives`, reprint holds still)
**never runs**. `~typed` is passed by nobody. `FastParse.lex_with_gaps` is exported and
used by nothing here. All get their users later in the row (`Test_ReadBack.re`,
`Mistyped.re`); in #2901 by itself they test nothing. (Read, with `git grep` on
`origin/finish/lines-3634`.)

## 2. The inputs

Counted by logging every text a property looked at, seeds 42, 1, 2 (quick and full cases
together). `>) ==` marks a print that needs the repair; `>) .` includes `...`, where
precedence already gave the parentheses before this PR.

| law | cases | with `@<` | `>) ==` or `==.` | `>) .` | left operand is a sum |
|---|---|---|---|---|---|
| segment fixpoint | 55 | 11 / 11 / 8 | 4 / 1 / 1 | 2 / 4 / 2 | 2 / 0 / 0 |
| segment fixpoint, perturbed | 55 | 3 / 15 / 5 | 0 / 1 / 2 | 2 / 4 / 0 | 0 / 0 / 2 |
| text round trip | 52 | 11 / 10 / 8 | 4 / 1 / 1 | 2 / 4 / 2 | 2 / 0 / 0 |
| Menhir (both) | 1000 | 171 / 165 / 163 | 40 / 33 / 38 | 54 / 45 / 59 | 12 / 14 / 13 |
| Menhir fuzz | 300 | 55 / 50 / 43 | 10 / 11 / 12 | 17 / 16 / 8 | 2 / 6 / 6 |

- **In the quick run** the segment laws see 5 cases each and the text round trip 2; the two
  Menhir laws do not run.
- **Comments** are drawn only by the perturbed law (`int_bound(5)`; 23 to 27 of 55 cases).
  `MenhirFuzz` and FastParse's "what is read at once" draw `int_bound(4)`, so the new
  comment case of `fuzz_whitespace` never reaches them.
- **Spaces are never removed**, only repeated, broken or filled with a comment.
- **Quoted text with a space in it** (what `fuzz_whitespace` now protects): 7 / 6 / 12 of 55.
- **Labels that cannot be a label** (`invalid_to_pretty ~around`, the mold repair): drawn by
  no generator that I found; three unit examples (`{}` in a type, `3` and `"s"` in a
  pattern). None for an expression `e.…`. (Read.)
- **Selections, probes, editing actions, Delete against Backspace:** not part of this PR's
  subject; its laws draw none.
- **Type laws** (`TypToSegment.Ids`): 320 compared cases each (20 quick + 300); 68 to 86
  contain a `+`, 67 to 99 are a single token.

## 4. The exceptions

| exception | excuses | also lets through | a Hazel user would call it | verdict |
|---|---|---|---|---|
| `QCheck.assume(not Unknown)` in "a wholly runtime-derived type has every tile green" | 134 / 129 / 116 of 454 / 449 / 436 drawn types (29 %, 29 %, 27 %) | nothing: unknown types are not compared at all | right: nothing was learned | **justified**; it costs a third of the draws |
| `unprinted_ids` in "every dynamic id appears" | 7 / 6 / 5 of 320 cases, one id each | ids of *every* one-piece malformed label, printed or not | invisible | **justified** |
| `(None, _) => assume_fail` in the Menhir fuzz | **0** of 300 at all three seeds | a printed text that the editor's reader cannot read | wrong | **not justified**: make it a failure |
| `print_reads_back`: no comparison when `is_incomplete`, `has_stray_keyword`, `paren_after_hole_piece`, `has_split_piece` | in this PR: 2 of 2 cases, both by `is_incomplete`; the other three excuse nothing here | everything but a crash and "the reprint reads" | a stray `in` or a `(` after a hole that reads back differently is wrong but rare | the three with no case here: **not justified in this PR** (they belong where their cases arrive); `is_incomplete`: justified |
| "A keyword joining a hole pairs with an enclosing form": asserts the wrong reading (`let _ = (1 in 2) in 3` reads as unfinished) | 1 program | a change of *how* it is incomplete | tolerable: a program nobody writes on purpose | **justified** as a pin, TODO(#2856) |
| "(f @< a > =x)" now expects `((f @< a >)=x)` | 1 pin | nothing | right | **justified** |
| "many holes nested on the right print in linear time": `Quick` → `Slow` | the whole test leaves the quick run | a quadratic printer passes the quick run | invisible | see timing below |
| "Checking every program after the type checker has expanded it remains open" (description) | all elaborated terms | | | the only `==`-like operators are `Poly` and `Float` (read `Operators.re`, `FormId.re`), and both are handled, so elaboration adds no third operator. Closures and dynamic error holes are looked through. **Not tried** on evaluator output |

## 3. The holes

(planting in progress)
