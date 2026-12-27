# Reading of the tests: #2903

Base `origin/pbt-split/A7` at `1e9c50bc8bda`, against `origin/pbt-split/A6b`.
"Tried" means I ran it, "read" means I only read the code. Planting is still to
come (first version).

## For the maintainer, worst first

1. **The main property is green only at CI's seed** (tried). "typed invalid
   input prints stably and reads back" fails at 21 of the seeds 1..24 (13, 18
   and 20 pass) on `1e9c50bc8b`, and at 21 of the same 24 on the landing commit
   `18c81ee709`. At seed 3 its quick form (3 cases) fails too. Extended Tests
   draws new seeds every night at 25 to 100 times the count, so it will be red.
2. **"Printing mistyped code a third time leaves it unchanged" is false, and no
   property checks it for unfinished code** (tried). For any term with a missing
   delimiter the law only asks that the second print can be read. 44 % of cases
   are of this kind.

       use Void Int)_          prints alternate between two forms
       ("a⏎b"                  every print adds another ""
       case⏎let| =>            every print adds another ?
       type{let module⏎let}    every print changes again, and loses `module`

   (⏎ is a line break.) dev is unstable on these too, mostly by adding
   parentheses; they are old faults that the sentence says are gone.
3. **A string over two lines is corrupted when its text is loaded** (tried).
   `PersistentZipper.parse_text` (how saved text is loaded) gives
   `"a⏎b "" ""` for `"a⏎b"`, and `let x = "a⏎b" in x` becomes an unfinished
   program. dev reads both correctly. The base without this PR's `Insert.re`
   change does it too, so it comes from earlier in the row (the lexer there
   refuses a real line break in a string, on purpose). This PR's change makes
   the later prints of `"a⏎b"` collect more `""`. I did not check whether any
   slide or exercise holds such a string.
4. **Taking out the PR's repair is caught by one example only** (tried). At
   seed 42 the quick suite (10,353 tests) has one failure, "Two strings side by
   side are both read". The random law passes without the repair. It draws two
   adjacent strings in 0.1 to 0.5 % of cases and never draws a comment.
5. **Half of the law's own failures are the law's fault** (tried). Every failure
   of a complete program (23 of 23 in 3,538 compared cases) is
   `typed_text_survives` counting `¿` and `⧖`, the text of holes, as lost. For
   example `?:: `x` @ ¿ ^_^`.
6. **Verdicts on the exceptions**: not justified or too wide: unfinished forms
   (E1), unclosed paren before a line break (E5), `?`/`¿`/`⧖` and additions in
   `typed_text_survives` (E6), the second-reprint excuse (E4, never used).

## The approach

**Promise, one sentence:** whatever you type, Hazel can print the term it read
so that reading the print gives the same term, without losing what you typed,
and printing again changes nothing.

Somebody who knows nothing of the code would need:

| Law | There? |
|---|---|
| No crash, the print can be read | yes, all cases |
| Same term, same print, typed characters kept | only for complete terms |
| The third print equals the second | **claimed; checked only for complete terms** |
| Unfinished code: a print with line breaks reads as the same term | yes, with the paren exception |
| A quote typed after a closed string, comment or label opens a new one | examples only, one test |
| Two parsers agree (`Test_ParserAgreement`) | yes, about reading only, not printing |

**Independent judge:** little. The read-back laws ask the editor's reader about
the editor's printer. `typed_text_survives` is the one judge on the text itself.
The term comparison (`holes_as_text`) takes a hole's text from the printer.
ParserAgreement has an independent judge (Menhir), but says nothing of prints.

**Overlap:** the `defensive_print_stable_test` examples ask a weaker form of the
law's "same print". The unfinished-print law and the read-back law do not
overlap.

**What runs where** (read): of the 46 `` `Quick ``/`` `Slow `` marks in
`Test_ReadBack`, 33 are `Slow`, and `Slow` runs only in the Full tests job. The
law tries 3 cases in quick runs and 200 in full ones.

## The inputs (tried)

A temporary probe in the law, seeds 42, 1, 2, 3, 800 cases each (not 200, so
that rare shapes show). "quick" is the generator of the quick run (size 3),
"full" that of the full run (size 20). 3,200 cases each.

| | quick | full |
|---|---|---|
| read by the fast parser (the rest are typed key by key) | 7.0 % | 5.9 % |
| excused from "same term, same print, text kept" | 44.7 % | 44.8 % |
| ... unfinished form | 43.8 % | 43.5 % |
| ... keyword left in a hole | 1.8 % | 2.6 % |
| ... paren after a hole's piece | 0.2 % | 0.5 % |
| ... split module piece | 0.1 % | 0.3 % |
| compared in full | 55.3 % | 55.2 % |
| unfinished-print law runs | 43.8 % | 43.5 % |
| ... of which the paren exception applies | 10.0 % | 12.9 % |
| two strings side by side | 0.1 % | 0.5 % |
| a comment (`#`) | 0 | 0 |
| two backquoted labels side by side | 0.2 % | 1.0 % |
| a livelit (`^^`) | 0 | 0.2 % |
| modules or braces | 9.8 % | 17.2 % |
| text length, median / 90th percentile | 21 / 56 | 30 / 213 |

So a full run of 200 cases compares about 110 in full.

Never or hardly drawn (read in `Mistyped.re`): every edit is a whole token in a
printed program, so there are no half-typed words, no Backspace or Delete, no
selections, no typing in the middle of an existing program, no comments, and
almost no projectors. All text is typed from left to right.

## The exceptions

**E1. Unfinished forms** (`print_reads_back`, `is_incomplete`). "A form missing a
delimiter is completed by where its line breaks and indentation put the closer,
and Defensive printing doesn't keep layout... only the no-crash half is checked."
- Excuses 43.5 % of cases. With the term comparison (which the layout reason
  covers) it also drops "third print equals second" and "text kept".
- Of 1,434 excused full-generator cases, 1,293 (all excuses together) would have
  passed the strict check. 6 (full) and 3 (quick) change on the third print, and
  17 and 7 lose text even when `?`, `¿`, `⧖` and parens are ignored.
- A person would call growth on every print wrong.
- **Too wide.** The layout reason covers the first print only. Require
  `reprint(second) == second` and the text kept, and fix or name what then fails.

**E2. Keyword left in a hole, E3. paren after a hole's piece, E4-split.** These
drop the same checks as E1. Without E1 they excuse 30 (quick) and 41 (full)
cases more. The reasons given cover the term comparison, not stability.
**Too wide**, narrow in the same way. A person would call the reading
tolerable and a print that keeps changing wrong.

**E4. Second reprint excused** ("unless the second read is itself of a kind
whose reprints don't yet"). Used in 0 of 3,538 compared cases. **Not justified:**
delete it.

**E5. Unclosed paren before a line break** (`open_paren_before_newline`). "can
lose the break separating its implied end from the next operator, as in
`x (\n+ 1`."
- It asks only whether some unclosed `(` has a line break anywhere after it, and
  then excuses any difference of term, whatever its cause.
- Applies to 412 of 1,393 unfinished full-generator cases; 370 of them would
  pass anyway. Of the 42 that need it, only about half have a later line starting
  with an operator (a rough test of mine), so the others are probably other
  faults.
- **Too wide.** Narrow it to an operator at the start of a line after the paren,
  or repair the print (the printer should keep that break).

**E6. `typed_text_survives`**: ignores spaces, parens and `?`, and asks only for
a subsequence.
- Too narrow: `¿` and `⧖` are holes too (every false alarm above).
- Too wide: anything may be **added**, so `"a⏎b"` printed as `"a b "" ""` passes.
- **Repair:** ignore `¿`, `⧖` too. The additions are bounded by the stability
  law, which E1 drops for half of the cases.

**E7. `holes_as_text`**: inside a hole, grouping, parens and `?` are not
compared. Read, not measured. A person would not notice. **Justified.**

**E8. Pinned wrong behaviour**: "A type split out of a module item reads back as
an expression" and "A hole's piece opening with a paren reads as an argument"
assert the fault. `{ let x = 9 : w SInt }` reprints so that `SInt` is a
constructor. Both are stated as limits (the first also in the description).
Tolerable for mistyped code. **Justified** as notes; the repair belongs in
MakeTerm/printer in a PR of its own.

## Commands

The probe and the drivers were temporary edits, taken out again. Seeds:
`QCHECK_SEED=n bash test/run_node.sh test 'ReadBack'`.
