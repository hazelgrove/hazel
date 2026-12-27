# #2888 · What a passing run can miss

## For the maintainer

* **Replacing part of a let can change the meaning without failing the one-edit law.** In `let x = 1 in x`, select `1` and paste `2`. Just having `=` or `in` in the result switches off comparison with a fresh reading. Check every complete replacement first. Excuse only the actual difference at a competing delimiter.
* **One disputed token can hide a second error anywhere.** Put `case ` before `a | b => c end`. A displaced rule suffices for the entire entry. No retyping follows. Changing a bracket uses a different escape hatch on the first disagreement. Neither test checks the rest of the expression once excused.
* **An entire class of random walks is out of scope.** Even a single colon removes the walk. A newline anywhere and an open round or square bracket anywhere also suffice. A fixed seed alone no longer explains the result.

These are readings of acfe89069864 against origin/dev 74c6167871. Measurements and experiments follow in subsequent commits. There is no test/Test_ReadBack.re on either ref. I will count the corresponding unfinished paths where they run.

## The claim

For the same finished text every route should produce the same tokens with the same forms, sorts, holes and meaning, and at every unfinished step the pieces should fit their context.

That needs a check of the text of the edit itself, a structural comparison with a fresh reading, an independent check on meaning and a further edit that uses the saved caret, probe and spaces. A fresh left-to-right entry can expose dependence on history. Making the term twice with the same machinery cannot expose a shared reading error. In the compact paste law Menhir's result is used for admission only.

## What actually ran

Tried the full random laws at seed 42 in the acfe89069864 test executable. I counted at the decision points in a disposable copy of the compiled program, without redrawing. Counts below exclude the quick duplicates. In particular a case may pass the settlement check while never reaching the comparison in the next column. A word like “whole” here means only no incomplete tile, even if a name is missing or the program has type errors. I separately ran the omitted comparisons on the same inputs.

| Law and place in test/ | Comparisons / draws | What those numbers hide |
|---|---:|---|
| Test_TypingOrder.re (TO) 865, pieces | 1,949 / 2,000 (2.55% excused) | 51 stopped at entry. Another 59 retype offsets fell off the end after the quote adjustment. 1,890 actually reached a character, 913 Backspace and 977 Delete. |
| TO 2415, changed word | 2,287 / 3,000 while changed, 3,000 / 3,000 restored | 531 (17.7%) only checked for orphan delimiters. 182 (6.1%) excused. Of 4,782 candidate trees 1,780 lacked a suitable token and two had a definition with in as an item. |
| TO 2045, one edit | 5,000 text and settlement, 1,547 / 5,000 fresh readings at the last key | 2,482 (49.64%) unfinished on at least one side, 971 more (19.42%) excused. Of the 1,547, 497 had unchanged text. Only 1,050 (21%) compared a changed text. Intermediate keys and three moves are checked too. |
| TO 2065, action sequences | 1,000 / 1,000 settlement, zero whole readings | 24,737 successful setup keys. Of 9,464 later actions including scripted prefixes, 455 returned an error (4.8%) and the same zipper was checked again. |
| TO 2018, histories | 200 / 200 | Scripted shapes, every prefix. No fresh choice of the next operation based on the state reached. |
| TO 3093, compact paste | 800 / 1,330 (39.85% rejected) | Both readers rejected the same 530. No additional annotation pardon here. Two accepted cases differ from the discarded Menhir term. |
| TO 5050, annotation in child or projector | 200 / 200 | Both load and paste checked against typed structure. Four atoms, five annotations and two layers of surroundings. |
| TO 3441, 3466 twice, 3496, paste | 100 / 100 open quotes, 60 / 60 each before a word in a term and fragment, 100 / 100 cached copies | Two different beginnings for the same probe boundary test. Four copied fragments, both cold and warm. |
| TO 3832, 3839, 4487, probe edits | 250 / 250, 150 / 150, 60 / 60 | The second repeats the first and saves the result. Both can lose the original probe before comparison. Reparse checks saved spelling. |
| TO 4123, 4140, operand and trigger | 100 / 100, 150 / 150 | One checks grouping, removal and saving. The other checks invocation completion, including folds, without checking the surrounding term. |
| TO 4187, ranges | 60 / 60 | One definition shape. Tests layout and commenting, no arbitrary replacements. |
| TO 3304, 3360, 3401, agent | 12 / 12, 100 / 100, 100 / 100 | Eight large-member combinations sampled with replacement. Six operator choices. The preview uses three contexts. |
| Test_ParserPieces.re 162 | 150 / 362 expressions, 100 / 328 derivations, 100 / 377 module token strings, 20 / 28 printed expressions, 20 / 20 bodies, 5 / 5 long texts | 58.6%, 69.5%, 73.5%, 28.6%, 0%, 0% uncut. No run reached 500 draws to enforce the respective minimum shares. |
| Test_RoundtripFuzz.re 326, 272 | 40 / 88 completion (54.5% rejected), 529 / 800 label checks (33.9% passed early) | 25 colons then 23 open brackets with a newline. 271 with unmatched closers returned success without inspecting labels. Even among 529, no candidate label is required. |
| Test_MakeTerm.re 82 | 800 / 800 | Zero completion assertions assumed away. Checks repetition and cache agreement on completed segments. |
| Test_SelectionEdits.re 151 | 1,000 / 1,000 carets, 884 / 1,000 ever selected | Of two states per case, 162 had both selected, 48 only the first, 674 only the last, 116 neither. No selection means no check on deletion text. Includes case and if now. |
| Test_Printed.re 647 | 500 / 500 pairs and 500 self checks | Reads already stabilized prints. Loses information about what was originally unfinished. |
| Test_Derivation.re 890 | 300 / 300 | Compares the accepted text, completion, disjoint ids and live probes. Positions are available here. |
| Test_Editing.re 3604, unfinished | 40 / 40 | 300 successful steps made a term, six refused, including positioning moves. No expected reading. |
| Test_Menhir.re 147 | 999 / 1,000 reached comparison | One outside the grammar. This starts from printed terms. |

The 45% figure and the higher-level 1 in 10 cannot be assigned to these laws. Neither ref has Test_ReadBack.re. Read a different version at 9d4af0760a on the printing line, where invalid input already takes another path. No measurements from that branch are included.

### What was drawn

* Pieces gave 1,599 distinct texts, longest 77 characters. Requested sizes 0 through 5 occurred 348, 311, 338, 316, 365, 322 times. Of 995 typed and 1,005 pasted, none mix the two. Discard empty slices and 282 are one piece, 547 two in order, 511 reversed. The three-piece ranks 123, 132, 213, 231, 312, 321 occurred 114, 109, 106, 101, 118, 112 times. So only 1,057 entered anything out of order.
* Counted trees containing a generated child kind, including the root. Expression 2,000, pattern 292, type 186, type pattern 82, module 121, signature **5**, derivation expression/type/pattern 163/89/62. Literal template text can add more syntax. Read TO 100–258. Subst, Glb and Rule have no direct template. Cases supply rules. Atomic coverage checks whether a leaf **exists**, never whether a run drew it. No saved holes, projector invocations, partial delimiters or quote interiors in this draw.
* Changed words used 1,491 bracket/arrow/equals edits. No in, then, else or end. 1,492 Backspace and 1,508 Delete directions, but 379 and 385 respectively only extended the original word on the outward leg.
* One edit drew 759 insertions, 553 wraps, 568 cuts, 315 Backspaces, 377 Deletes, 303 typed and 421 pasted nonempty-range replacements, 63 empty-range pastes, 550 copies, 526 fold attempts, 193 next and 175 all completions, 197 suggestions. The respective fresh comparison counts were 126, 129, 176, 131, 159, 81, 108, 39, 145, 206, 95, 83, 69. Unchanged text includes 506 fold attempts, 184 next and 123 all completions and 42 suggestions. Of 136 unchanged deletions, 122 were at the edge and 14 were forward inside the text.
* Of 724 nonempty-range replacements 26 kept a standalone word let on both sides, 23 lost it, seven gained it. Eleven whole pairs ended with let. **Zero** were compared. These counts use word boundaries on text, including module or signature items. The three compared replacements that started with let all lost it.
* Sequences started at 683 expression and 317 module roots. Of 9,009 successful subsequent actions, 986 started with a selection, 383 with a manual probe, just 14 with both. Successful character deletions ran 410 left to 169 right. Probe-edit and save drew 32 and 21 empty operands, 112 and 64 deletion-first histories, all Backspace. All 400 ended with a probe on this seed.

## What the 971 exclusions hide

Tried the fresh comparison anyway, at the last key of each excluded case. **724 agreed and 247 disagreed.** The 247 divide exactly into 195 where the edited pieces still have an incomplete form despite both fresh readings being whole, and 52 where even the edited pieces have no incomplete form. For example deleting the first digit of `1.2 = ? in a` leaves `.2 = ? in a` read differently at the dot. A later equals sign has nothing to do with that disagreement.

The gates below are exclusive in evaluation order. “Order” includes the cases that also touch a delimiter. “Difference” means failure of the exact TO 481 comparison, including differences in holes or projectors. It does not prove a change of value.

| Gate at TO 1383–1479 | Excused | Difference | Judgment by reading the predicate and inspecting the cases |
|---|---:|---:|---|
| Any @<, rec, poly | 45 | 6 | Too wide. Check the affected type argument or binder. A rec anywhere cannot excuse another broken operand. |
| Any = or in, or repeated ->, then, else or end on a non-Type edit | 783 | 98 | Unjustified for ordinary edits. Includes 685 agreements. Check the actual changed delimiters. |
| Other incomplete edited form and removal touching a delimiter or forming a keyword | 83 | 83 | Tolerable while incomplete. Check the remaining siblings and restoration. Even deleting the first eleven characters of `of_ctx [_] end` leaves a disputed end. |
| Insert touching nonblank with an incomplete edited form | 23 | 23 | Tolerable as a local spelling under construction. Inserting `if ` at 4 in `of_prop a end` can affect end. No reason to waive the rest. |
| Other unequal token lists | 35 | 35 | Too wide. Includes `12 + 1.2` with the first six characters replaced by `=`, giving `=.2`. Distinguish a necessary separator from different tokenization. TO 1317 also drops projectors. |
| Other FastParse.as_typed failures | 2 | 2 | Unjustified as an oracle. Fast-path eligibility says nothing about correctness. Compare with ordinary typing and isolate the actual competing rule. |
| Special first pair, hint/test or copied ~ or with | 0 | 0 | No support for a blanket pass. Compare subsequent tokens even when that exact competition occurs. |

### Delete and Backspace in a definition

Tried both keys on each digit in `let x = 12 in x`. All four leave exactly the right numeral, caret and reading. Replacing the 1 of `let x = 1 in x` by pasting 2 works too. All five were outside the law.

I replayed the last keys using **tokens**, so an arrow or equality comparison containing an equals character does not count. There were **112** whole-before-and-after Key edits whose new reading contains the token `=`. None were compared. 93 agree (six unchanged), 18 leave an incomplete editor form, one leaves complete but different tokens. The last is the dot in `1.2 = ? in a`. Reduced to Delete at the start of `1.2`, then tried inside `let x = 1.2 in x`. Delete the 1 and the editor keeps one token `.2`. Type the identical text and Hazel gives a missing left operand, dot and 2. Also 49 range cuts retaining an equals token, 41 agree, six leave incomplete pieces, two differ even when complete. One is `use {let x = 1} in {}` after cutting from offset 4 to 33 in `use (a = c, c = ?) in module M = {let x = 1} in {}`.

Compare ordinary digit edits without any guard. For arbitrary single-key deletions the small interim change is to require an actual unfinished editor form or a token disagreement before invoking the old delimiter excuse. That would recover 93 comparisons here. Keep the token disagreement visible as its own failing test. A character being deleted from a number is no reason to waive changes to other tokens.
