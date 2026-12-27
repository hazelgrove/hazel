# #2888 · What a passing run can miss

## For the maintainer

1. **A cut can erase a definition from the term while the text still shows it.** In `use module M={let x=1} in x`, select `module M=` and press Backspace. The screen says `use {let x=1} in x`. The term printer says `use ({ x; 1 }) in x`. Typing the result afresh keeps the binding. Dev keeps it on this cut too. The equals exception hides this. Fix how the contents of braces change between module and signature and compare all complete cuts.
2. **An empty pair gains a hole. A whole decimal becomes a field selection.** Type `]`, go to the start and type `[()`. The text is `[()]` but the term is `[(?)]`. Dev keeps unit. Type `l`, type `1.2`, put `et x = 1 in ` between them. The screen says `let x = 1 in 1.2`. The term ends in `1 . 2`. The exception says the literal arrived in separate tokens. It arrived intact. Even the three random “split” cases had the whole disputed spelling in a single piece. Repair the join. Another such case, `f({}) != ! A`, gains a hole in the braces here and did not on dev.
3. **The law can pass when Delete does nothing.** I made forward Delete ignore a multi-digit integer. All three 5,000-case runs passed, although the mutation fired in all three. The new law caught it on the first quick case each time. The old law accepts unchanged text and excuses all 112 whole single-key deletions with an equals token. Of these 93 already agree, 18 leave unfinished pieces and one keeps `.2` as one token. Compare ordinary deletions and replacements directly.
4. **A probe can change grouping, disappear or join two words.** Loading `-^^probe(1 + 2)` gives `-1 + 2`. Editing gives `-(1 + 2)`. Two laws passed when I dropped the probe on a typed digit. A save check starting after the loss compares zero with zero. Test the live target before saving and require files to respect the same grouping.
5. **A disputed delimiter gives the rest of the program a free pass.** In `(A <= A, (?? = {let x = 1}))` a module keyword excused a disagreement starting at the outer opening parenthesis. The changed-word law has a separate first-difference escape hatch. Check unaffected pieces even on a known failure.
6. **Pasting and loading can agree for the same wrong reason.** For `(let x=1 in 2,x)` both put the last x in scope. Menhir puts it outside. Decide which grammar owns the comma. The compact law throws away Menhir's term. In seed 73 pasting `a::-` first also inserts a space. The test then navigates by stale offsets and puts the final piece before the minus.
7. **Unfinished code loses punctuation.** Remove the annotation exclusion and the random walk at 116 loses `()` from `?:\n2():i`. Excluding every colon and some multiline inputs costs 48 of 88 draws. Seed 7 loses the comma and colon on this branch and keeps them on dev. A fixed seed hides failures even inside the stated domain. Keep small replays and run a rotating, recorded seed alongside the fixed one.

**For the repair round** take test commit `00d5254a5c` for the failing trials. Its inverse follows on the survey branch so the default run is usable. The narrower one-edit check `fc1d37d465` is active and fails at 17 and 73. See the last section for the reproductions and other test commits.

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

## Independent checks and reduced programs

Tried in the base test executable, with the same actions and term printer on a disposable checkout of dev 74c6167871 where specified. These are terms, not evaluation results. The description's diagnostic and evaluation counts are claims, not my measurements. Read TO 437, 480–511, EditingPrelude 11–71 and Parser 379–428. The reference enters keys through the editor and sometimes partitions at blanks. It is useful against different histories but shares the editor's tokenization, molding and term construction. The structural comparator checks labels, molds and shards, recursively including projectors. It expands owed spaces and moves holes ahead of ordinary spaces. Then MakeTerm on both sides uses canonical ids. A common bug in either pass can survive. The independent judge I would add for closed, unambiguous examples is the evaluated result and errors before and after save, including a further caret edit. Keep the structural test for holes, grouping and sorts that evaluation cannot see.

* Tried the three admitted literal discrepancies on both refs. `the`, then `1.2`, then insert `orem () = a in ` between them. Both produce `theorem() = a in 1 . 2`. Paste `t`, then `1.2 in 1.2`, then insert `heorem 1.2 = ` after t. Both split the middle decimal. Reduced to `a1.2`, insert ` + ` after a. Both give `a + 1 . 2`. Read Insert.split 328–418. The numeral's first digit joined the name, the dot and last digit are separate, and splitting off the name does not replay those tokens. The special join at 464 only works when a digit is put before a dot. Retokenize the exposed run on both sides when a word splits.
* Type `! A`, go to the start, type `f({}` then `) != `. Dev prints `f({}) != ! A` as a term. This branch prints `f({ ? }) != ! A`. The empty pair was entered before another token. Inspect the pair versus bracket-with-hole choice in Insert.insert_or_append. An empty module and a module with a missing member are different. Do not mark this as an unavoidable cut inside a literal.
* The `.2` remainder is deliberate in Destruct.replace_token 70–99. Only broken operators are re-lexed. A leading dot can wait for a digit. Tolerable as a temporary state if tested on leaving and on retyping. Dev retained it on both Delete and Backspace. Fresh entry on both refs gives a missing operand and field selection. This is separate from the finished decimal above.
* At seed 73 the unmodified any-order law fails after shrinking to `"(^x) . " ~ "a::-" ~ " A"`, pasted 2,1,3. Got `(^x) . a::  A-`. Paste of `a::-` alone gives `a:: -`, unlike dev, which leaves the text alone. TO 392 sums requested lengths, so the first extra blank puts the next edit inside the prior piece. With four character moves from the end of the inserted prefix on dev the final text is `(^x) . a::- A`. Track the actual boundaries of inserted pieces and check the inserted separator independently. Do not diagnose this as a delimiter race.
* Tried checking the returned Menhir term in TO 3100 with the existing equality (ignores parentheses and projectors). It fails at all three seeds. Seed 42 disagreements include ``(fun x->!{}:()...debug a in`a-b`)(2)`` and a labeled tuple with `use?in?`. At 17 the comma after `eval "b" in ()` becomes part of its body, at 73 the comma after `debug 1 in ?` does too. Tried the simpler `(let x=1 in x,2)` on both refs. Both editors, loads and pastes put the pair in the body, Menhir on both puts the let in the first component. This is a disagreement about scope, not evidence by itself that the editor is wrong. Test the chosen reading with an explicit grouped example. In the first seed-42 program dev load and paste follow Menhir and this branch changes grouping at the annotation. Read FastParse.weave_child 297–315 and the TypeAsc handling at 419. Menhir alone cannot decide the intended semantics of ambiguous annotations.

**Tried a narrower guard.** Compare Key and Over whenever the actual editor has no incomplete form and its token spellings match the fresh reading. Leave other edits as before. At 42 this passes all 5,000 and brings 223 cases back (1,770 compared, 748 excused). At 17 it fails at draw 2,661. Delete at 32 in `{module M : {type ?? = c} = {module M : _ = {let x = 1}}}`. At 73 it fails at 3,207. Replace offsets 10–24 of `{ M = modulemodule M : a = {let x = 1}} in let undefined = true in {}` with a pasted a, CRLF and b. The old predicate hides both even though the tokens agree. These are findings from the stricter test.

### The binding that disappeared

I ran the edit again and printed the terms and the token readings on both sides. Of the 52 disagreements with complete editor forms, 47 had different token lists and **five had identical token lists**. Two of those five are the copied and cut module cases above, two are the rejected fast readings of case rules, one is a wrapped rec in a derivation.

* Seed 42, select the text between `use ` and `{let` in `use a in module M={let x=1} in x` and press Backspace. Also works from the shorter starting text on the first page. On this branch the brace contents lose their binding in the resulting term. On dev the shortened case keeps it. Dev **also** loses it in the original longer seed-42 range cut and when cutting a in module M=. So the general fault predates the branch and there is a newly failing path. A second pass of the settlement check sees no fault.
* Seed 17 reduces to `{module M:a={let x=1}}`. Delete the u. The fresh term contains `{ let x=1 }` and the edited one `{ x; 1 }`. Dev mishandles the outer damaged module but keeps the inner let, both on this reduction and the original draw.
* Seed 73 reduces to `{modulemodule M : a={let x=1}}`. Select `modulemodule M : a` and paste `x`. The same text `{x={let x=1}}` now has an ordinary word let before `(x=1)` where fresh typing has a definition. No newline required. On dev the first selection stopped one letter early. I repeated both the short and the original case with one more selection step to span the same text. Dev also has a plain let in both. The printed terms differ in the enclosing braces too.
* Read Form.re 311–320 and Segment.re 310–330, 1286–1417. The first difference is a concrete change of form. In the cut and Delete cases the braces enclose a ModLet with both let and equals after the edit, versus SigLet with only let in the fresh reading. In the paste case the edited let is a plain token instead of ModLet. A pass that only reassigns molds on the existing shards cannot equate those structures. Re-expand the children whose surrounding sort changed and test both directions, including an edit outside the braces. That is a diagnosis of the representation difference. I did not implement a production fix.

## Which exceptions I would keep

Here and below counts mean seed 42, in order of the first successful excuse. Zero means it bought nothing on this run. It does not mean the case is impossible. The quoted names below are from TO 700–782. The exceptions test pins a **first symptom**. A repair that makes the example work fails that test until the entry is removed.

### Pieces entered out of order

* **“a literal entered as separate tokens” — 3.** Wrong. Even the example puts `!()` intact before `*`. Tried that order. Dev has unit, the branch has a parenthesized hole. The code asks only if the first different spelling is a prefix of a float or empty pair, except in two particular whole programs. It never checks a cut position. It excuses intact atoms and any later change. Require intact atoms to survive, join the exposed pieces even if no new digit was typed, test cuts within and next to a literal separately.
* **“chosen when typed (2888/F18)” — 48.** Wrong on a complete program, too wide even as a debt list. The first difference was `|` 22 times, module and let five each, hint and rec four each, matched_prod twice, and poly, m_arrow, val, consistent, => and ( once each. Tried prepending `case ` to `a | b => c end`. The edited term has `case (a | (b => c)) end`, without the rule of the whole reading. Likewise prefixing hint leaves test separate. The six pins cover consistent in a judgment, case, hint, rec in a derivation, let in a signature and proof_of in a type. A Rule or HintedTest changing **anything** suffices. For module and signature keywords it need not prove that the same word stands opposite it. For a type or derivation keyword it asks about possible expansions, not about typing order. Reconsider the enclosed keywords when context becomes known. Until then, allow only the named local change and check the rest. The outer-parenthesis example on the first page even gains a hole after the 1.
* **“a delimiter taken by another form” — 0.** Tried prefixing `of_ctx valid a * 1 ` to `end end`. The last end is loose in the edited term. Tolerable while two closers compete. Wrong as a permanent reading. It is enough for a later word of either label to repeat anywhere and for shards or form to differ. Locate the competing occurrences and re-pair in text order when both forms close.
* **“the start of a keyword before a whole form” — 0.** Tried `typ` before `fun t -> 1`. It remains two words on both refs. Wrong. Any prefix plus fun or use qualifies without checking the next word. Rescan the adjacent letters as one lexical run. Allow separation only if the user supplied a separator.
* **“a definition with an `in` as a module's item” — 0 here, two candidates redrawn in Changed Words.** Too wide. The mere presence of such a subtree anywhere excuses any structural disagreement, even on retyping. Tried `{` before `type t = a in 1}`. The two printed terms look alike but the type token differs. Also tried `{let x = 1 in x}`. Even where the surface terms look alike, the brace context can change the binding. A file and editor disagreeing on a finished definition is wrong. Decide the item grammar once and make a test compare the binding and diagnostics. Keep the rest of the module in the comparison.

The three displaced predicates use a positional zip and ignore the tail of the longer list. One split can misalign everything to its right. An excused entry **never even tries** the requested deletion and restoration. Use the common source spans of tokens, require the same spellings outside the disputed interval, and independently verify the remaining structure. Check restoration against the actual entry too. A fixed point under remolding alone cannot recover a lost definition.

### Changes to a word

* **“lost_keyword_frees_its_delimiters” — 531.** A weaker law, not a comparison. Tried the suppressed comparison and 496 differ. The disappearance of a binder in `let` changed to `letter` is a reasonable reason to check loose closers. It does not excuse a change to a second declaration. Keep orphan checking and exact restoration, also check text, holes, sorts and untouched declarations while changed.
* **“delimiter_taken_for_change” — 182.** 162 shard changes and 20 sort changes. The replaced words were ( 67, ) 49, { 40, [ and ] six each, -> six, } five, = three. `let x : [a} = 1 in x` can temporarily keep its equals while a fresh read leaves it loose. Tolerable during repair. The opening brace test searches the whole text and the shard test does not ask if this delimiter belongs to the edited form. Once the first mismatch qualifies, later tokens, holes and the term go unchecked. Keep the restoration law, bound this relaxation to the affected form and require settlement even there.

### Other named deviations

These are pins or behavior described in the PR, **not additional subtractions** from the counts. Read unless marked tried.

| Example | Verdict and what a test must still say |
|---|---|
| `let x=-1 in x` | Tried. Typed x has an operator =- and a missing piece. File has negative one. Paste writes a separating space. Wrong to give two meanings to one spelling. Adopt a single lexical rule for adjacent operators. The extra blank on paste is tolerable if the caret follows the inserted text. Check adjacent tokens and offsets, including inside a second paste. |
| Insert space and ( after then in `(test (if 1 then) else a) end)` | Two written cases for typing and paste. Unmatched brackets make the competition tolerable. A pin on the first differing test could miss any subsequent loss. Verify the exact end that moved and restoration on removing the opening pair. |
| Remove the first end of `test test a end end` | Tolerable while one is missing. A fresh reading has no history. Compare the remaining token sequence and require the original grouping when the second closer returns. No blanket pardon for all repeated words. |
| `-^^probe(1 + 2)` | Tried. Wrong. The file syntax pins a different meaning from interactive entry. Keep the operand grouped on load. If old saved syntax is ambiguous, version the reader. A test for reloading the editor's own double parentheses misses this input. |
| `let x = ^^probe(a)in x` | Tried. Typed input joins ain on both refs. Paste and file on this branch have the a and in in the term despite the plain rendering. Wrong. Retain the boundary when expanding the invocation, and save a separator. The two before-word laws exercise paste only. |
| `f ^^probe(1 + 2)` | Tried. Entry and paste keep the group separate, file loses the grouping. A space and a group can stand beside a missing operator. Tolerable only if the rule for a call is explicit. Compare to the agreed call or non-call with the probe removed. Group preservation can otherwise bless either reading. |
| Comment a probed line and uncomment | Wrong to lose the probe silently. The comment law compares a selection and text with probe syntax suppressed. Preserve a target across the round trip or warn before dropping it. Add a saved-text and live-target check. |
| A backslash before a quote | Making the backslash ordinary everywhere is consistent. Silently reinterpreting an old file containing an escaped quote is wrong. Test migration of a previously saved example and give an explicit diagnostic or translate to string_unescaped. Comparing only new saves cannot detect lost old data. |

### Random walks and independent readers

Tried Round-Trip: Fuzz with the actual filter at 7, 108, 110, 116, 123 and 25. All passed. With the filter removed the first four fail. The shrunk prints respectively drop punctuation containing a comma and colon, an opening parenthesis, a bar, and the pair in `?:\n2():i`. 123, 25, 42, 17 and 73 passed that trial. A colleague reports a failure **with** the filter at 204, `if?)t?`, and Editing.Selections failures at 18, 67 and 81. Those are reported, not my reproductions. I cannot substantiate seven failing seeds of the present law. A fixed seed makes CI repeatable, but a pass is evidence about one sample. Keep a small deterministic regression for each reduced failure and run recorded additional seeds in the full job.

* Any colon excludes 25 walks, including good annotations and unrelated subsequent edits. Open ( or [ plus any newline excludes another 23. Both are too wide. A missing right bracket makes the **position** of its insertion negotiable. Loss of typed punctuation elsewhere is wrong. Compare the original non-hole tokens as an ordered subsequence after completion even when the exact round trip is ambiguous. Ignoring synthesized holes is justified for that check only. A thrown action recorded as no edit can hide a crash. Fail on exceptions, distinguish refusal from success.
* The label check passes 271 early for unmatched closers. A local sort can be ambiguous after such a closer, but labels before it still count. Compare the intact prefix. The MakeTerm assertion waiver (zero here) can hide the exact inability to finish that the walk is meant to detect. Turn that into a separate failure. Stabilizing a print up to five times is appropriate for equality of settled prints only. Save and compare the first reading too.
* The compact law discards 530 double rejections. Justified for comparing two accepted parses, too wide as evidence about paste. Check text and continuation for rejected fragments separately. The earlier annotation pardon is gone. Test_MenhirCorpus.re 26–47, 100–124 also drops whole files by basename. Read the list and counted 73 .hz paths. tuples.hz has a deliberate error in a labeled tuple, table-api-properties-header.hz and table-api-properties-ncols.hz have [()] read as []. Tolerable to localize the error exhibit, wrong to lose unit. None justifies ignoring a new discrepancy elsewhere in the file. Pin only the affected terms. This is a file count, not a new corpus run.

## Tried with one mistake at a time

I used isolated copies of the built test program. Each run enabled one changed return value, condition or operation. For the lexer I substituted dev's generated lexer. For the two tests of the judge I damaged the returned state before comparison. The switches are outside git. I ran the affected suites, not a whole CI suite per switch. “Missed” therefore names the law or examples actually tried. Cases below are Alcotest numbers at acfe89069864, not line numbers. Results are for **42, 17, 73**, in that order. Unless a row gives different outcomes its named witness failed all three times. Three runs of one written example count as **one** example. I did not count the unmodified Any Order failure on draw 451 at 73 as a detection.

### Ten likely mistakes

| Single change tried | What noticed, or what to add |
|---|---|
| 1. Make Delete do nothing before an unselected multi-digit integer | Edits 120 missed all three, despite 1, 2, 3 hits in 5,000 draws each. Requiring exactly one digit gone catches all three on the first quick draw and in the full law. |
| 2. Leave an inner caret at the old offset when the last character goes | Changed Words 61 missed it, as did the two clean Any Order runs. Editing.Selections 1 caught it. The term alone cannot show where the next key will go. |
| 3. Leave selected text in place instead of deleting it | Editing.Selections 1 caught it. The current text oracle rules out the common no-op that the old survey describes. |
| 4. Leave a later operand with the wrong sort when a delimiter moves | Changed Words 61 and Any Order 1 both let it through. Settlement on disputed states caught both in all three runs. Details below. |
| 5. Keep the old child forms when a parent changes sort | Edits 24, 52, 54, 57, 100 caught it. Histories 1 and the annotated-child law missed it. These are separate from the actual module fault, which survives remolding. |
| 6. Drop a manually placed probe on insertion of 3 | Probe Edits 1 and 3 missed all three. Triggers 3 caught a suffix edit. Requiring one live target before the save catches all three in both probe-edit laws. |
| 7. Forget all new pins in an assistant splice | Probe Files 13 missed all three. All examples reuse the probed code. Changing a to ^^probe(b) instead of ^^probe(a) catches all three. |
| 8. Lose spaces owed by holes at a successful parser split | All six random laws passed, as did written case 27. Case 26 inserts a blank inside ab before splitting and caught it. Stripping only after joining ordinary parsed pieces passed too. The present comparator expands owed spaces. Generate that editing history, since a literal blank in the input need never be owed. |
| 9. Paste a cached fragment in its old sort | Paste 7 caught it. This needs a warm copy and a different destination. |
| 10. Return a cached paste with the source ids | Paste 7 missed it. Histories 1 caught it. Reusing the ids in two live subtrees is observable even when their printouts match. |

For 4, I changed the last still-agreeing expression atom among a, b, c, x, 1, 1.2 to signature sort, strictly after an earlier disagreement. I altered the editor result used by the judge, leaving the fresh reading and the rest of the edit history alone. At seed 42 there were 65 injections in the changed-word comparison and 15 on entry. At 17 there were 74 and 18, at 73 there were 58 and seven before the unrelated stop. For example `- a <. module M = [let x = 1} in 1.2` had the first mismatch on module. The final 1.2 could be nonsense too. Likewise the a in `hint a test a end`. The new check reports stale molds. Without the plant it passed the 3,000 changes at each seed and both complete runs of Any Order. At 73 the original offset failure remains. It will still miss a different **settled** reading. That is why the stronger comparison for complete edits is separate.

### Taking repairs away

I switched off the surviving operations separately where possible. These are behavioral reversals, not a checkout of each historical commit. Several commits replace the same operation. A missing example in this table should not be interpreted as a tested reversal. A = Any Order 1, W = Changed Words 61, H = Histories 1, S = one edit 120, M = action sequences 122. P means the separate suite Pieces In Any Order. P1 is the generated annotation test, P55 compact paste. Other numbers on P below are examples.

| Operation removed or reverted | Witness on all three unless specified |
|---|---|
| Perform, keep the edge caret on deletion (c625314644) | W, A and Changed Words 0. A stopped at 6, 60, 36. |
| Settle, rescan around the caret | H and W. S and M passed. |
| Settle, merge the exposed tokens | H. S and M passed. |
| Settle, discard a gap before merging | H. S and M passed. |
| Settle, preserve and repair a selection | H and M. |
| Zipper, free stranded delimiters | H and W. |
| Zipper, normalize partial character selections | H, Editing.Selections 1 and Ranges 5. |
| Zipper, keep the inner position in bounds | Editing.Selections 1. H passed. |
| Segment, remold a stray token | H, Edits 47 and P43. |
| Segment, try the derivation sorts for strays | Changed Words 65–67. H, W and Edits 0–119 passed. |
| Segment, follow the child sort at an unfinished tile | H and Edits 22. |
| Segment, restart the suffix without its preceding context | All three failed before the tests, parsing + Yes(Number) + No. This is an initialization check, no property credit. |
| Segment, split displaced shards before repair | P12, P13 and P30. |
| Segment, recover a label at the changed boundary | Edits 34–38 and Changed Words 12. |
| Segment, read the right-hand label after a dot | Editing.LabelSort 22. H, Edits 0–119 and Changed Words 0–60 missed it. |
| Completion, reclaim released shards in le x = 1 in x | CanonicalCompletion head-restoration 0 and 1. H, W, Edits 0–119 missed it. |
| Wrapping, freshen ancestor shards | H and Edits 29. |
| Insert, join fractional digits on a reversed entry (b8a83ac39d) | A and P12, P13, P35. |
| Insert, look beyond the next sibling for a spare closer (same commit) | P14. A did not distinguish the switch. |
| Insert, join the prefix before a dot (097859331a) | P15. A did not distinguish it. |
| Insert, stop at a hole instead of stepping over it | P40. A caught it at 42, passed at 17, stopped at the baseline draw at 73. |
| Insert, return the spaces carried by a filled hole | A. Even at 73 it failed on a different case, 1.2 before a function with a modules label. |
| Insert, special treatment at a comment or line break (acfe89069864) | Edits 8–10. H and M passed. |
| Insert, move into an auto-closed quote | Editing.Insertion 1–3. Paste 1 passed. |
| Layout, restore the range | Ranges 6, 8, 15, 16. |
| Follow a pasted comment | Ranges 5. |
| Buffer, keep a suggestion out of a selection or inner caret | Edits 118. |
| Buffer, retain the suggested invocation for acceptance | Suggestions 1. |
| FastParse, remold an ambiguous annotated child (800829db31) | P1. P55 failed only at 42. |
| FastParse, regrout inside a projector (67689dabdb) | P9. P1 missed all three. The normal reader falls back. P9 separately requires fast acceptance. |
| Paste, check the fast segment as typed | P1, P3, P5. P55 only at 42. |
| Paste, separate touching symbols | P55. |
| Paste, respect a merging boundary | H, P13, P16, P41. |
| Paste, migrate a probed hole (9e80d0005c) | Probe Edits 1, 3, 4. |
| Paste, apply collected pins | Paste 3 and Triggers 1, 3. |
| Settle, expand the completed trigger | Probe Edits 3 and Triggers 1, 3. |
| Zipper, keep the probe group | Triggers 3. |
| Zipper, protect a probed hole | Triggers 1. |
| Apply refractors on entry | Probe Edits 3, Probe Files 11, Triggers 1 and 3. |
| Group a non-atomic invocation argument on entry | Probe Files 12 and Triggers 1, 3. |
| Read loaded groups as on dev, forcing entry grouping instead | Probe Files 0–8 fail, including the negation. A green file test currently requires retaining the old spelling even at the cost of grouping. |
| Use the old string lexer | P71. |
| Assistant, permit a long insertion on the fast path | Agent 1 and 3. |
| Assistant, restart in the parent's sort beyond the separator | Agent 1. |
| Assistant, settle the splice | AgentTools.Insert 8. All three TO Agent laws missed it. |
| Assistant, check fast tokenization at the destination | P86, the proof_of example. All three TO Agent laws missed it. |
| Reparse, load saved probe syntax | Probe Edits 5 and 6. |
| Cached fragment, take the surrounding sort at a label | Paste 7. |
| Reassociate, respond to the repair request | H and Edits 29. |
| Reassociate, reject crossing repairs | Edits 3 and 4. Removing the shard ordering check separately broke H and Edits 29. Skipping fresh-id repair broke H and Edits 1–4. |
| SpaceNormalize, recognize two tokens that join | Agent 3 and P56, P61. |
| FastParse, allow a complete let expression in a module (2a9ac84e0f) | Old P55 and Paste passed. Adding one surrounding to compact_source caught it at each seed, including P54 quick at 42. |

### Other switches that did not give me a witness

Tried at all three seeds. Skipping the fallback flattening in Reassociate passed H, Edits and Changed Words 0–60. Clearing the saved selection in Settle's no-code-selected branch passed Suggestions, H and Edits 110–119. Disabling the parens edge special case or the multishard sibling guard separately passed H, Typed Last and P0–54. The in-place prepend shortcut passed S, M, W and the two clean A runs. I then tried typing fg before words in generated texts. All 1,768 recorded outcomes matched without it. Preview settlement passed Agent 4 and 5 even when removed. I compared before and after settlement on the 1,599 distinct generated texts plus short probes and found no structural difference. These may be redundant paths or missing inputs. I did not produce a killing test for them. I would target a rightward merge in an ancestor with another closer, buffered selections on settlement and a preview that actually needs regrouping.

## Reproductions and test commits

All test edits are in Test_TypingOrder.re except for the walk trial in Test_RoundtripFuzz.re. Use `QCHECK_SEED=42 bash test/run_node.sh test '^Typing Order: Edits$' 120` with the built executable, substituting the suite, number and seed below. The trial is one test-only commit on top of baa0a0b27c. It applies to the final tree too by patch check. I applied its saved inverse in ac4c59a474. No production change is on this branch.

| Tried stricter check | What it exposes and how dev compares |
|---|---|
| 00d5254a5c, Edits 120 and Histories 1 | The complete cut failed on draw 924 at 42. The shorter cut in the first item of this report is newly bad. The longer cut also failed on dev. Histories found Delete in `{module M:a={let x=3}}` at 42, the analogous 2 at 73 and replacing `modulemodule M : a` with a at 17. See the reduced dev runs above. These use the same steps and whole-reading checks as the other histories. |
| 00d5254a5c, Any Order 1 | At 42, theorem ending in 1.2, also split on dev. At 17, enter ) then prepend `f([]`. Both refs yield `f([?])` instead of `f([])`. At 73, enter ] then prepend `[()`. Dev keeps unit and here it has a hole, as with `!()` before * and the empty braces in `f({}) != ! A`. The representation changes from an atomic pair to two shards around grout. I did not isolate a unique responsible branch for the empty pairs. |
| 00d5254a5c, Pieces In Any Order 55 | Requires the returned Menhir term as well. With the enlarged generator the first 42 example embeds `!{}:()...debug a` in a module. Dev file groups before ... like Menhir. At 17 and 73 the enclosing expressions contain `eval "b" in ()` and `debug 1 in ?` before a comma. Dev file also takes the comma into the body. The reduced scope example is on page one. This is a grammar decision. |
| 00d5254a5c, Round-Trip: Fuzz 0 | Run 7, 108, 110 or 116. I replayed the same shrunk action lists on dev. Dev preserves the comma and colon in 7, fails the other three the same way. The visible fragment in 7 is `]:^^text(">\\n")t,:nn` in escaped notation. In all four the punctuation is present in the completed segment and gone after MakeTerm and printing. Seed 116 has literal text `:\n2():i` with a newline, the leading ? in the failure is a displayed hole. I did not further separate term construction from printing. |
| fc1d37d465 | Key and Over with complete forms and equal token lists. Real faults at 17 and 73 above. It still excludes the mismatched tokens in .2 and the cut at 42. |
| 27f5ec36f6 | Edits 123/124. A let with a generated body, two or three digits, each direction and both replacement modes. 100 draws times four edits at each seed. Reuses gen_tree, steps and difference. Exact text is independently spliced. Catches the planted no-op. |
| 04a782166c | Settlement on disagreement. Reuses settlement_fault (base TO 1306). It checks the disputed state itself, including changed keywords, before any exception can pass. Catches the second wrong sort but cannot detect a self-consistent wrong binding. |
| c16020bd4f and 069a2880d5 | First checks Segment.ids against the manual target before saving. It cannot prove that a different live target is the intended one. Second extends Probe Files 13 with new code beside reused code. Both catch the respective losses above. |
| 55b1441015 | Extends the existing annotation law with the same fast acceptance check as its written examples. Drawing extra folds alone did not help. Fast rejection falls back successfully. All 200 still compare actual paste and load. The extra check is for the three atomic choices. The f() call inside a fold can require fallback. All three seeds killed the switch. |
| baa0a0b27c | Adds the nested let context to compact_source. With 2a9ac84e0f disabled, `let m={let x=![]++[] in x}in m` pastes with =! and a hole. All three unmutated runs passed 800 comparisons, from 1,331, 1,265 and 1,293 draws respectively. |

The extra cases reuse existing generators and comparators. No new helper exceeds 30 lines. The digit generator adds the fixed binding site because the original generator compared zero retained-let replacements. The edited text, live ids and settlement checks address different questions. I did not introduce another way to determine a token's owner.

Two further exceptions in test/README.md deserve explicit limits. Reusing the original probe on unchanged code is reasonable for preserving existing annotations, but silently ignoring an expressly requested new one on a is wrong. Probe Files 13 expects that behavior. Distinguish preservation from an explicit probe request. Losing an invocation on disk after removing its closing parenthesis is wrong even while typing is incomplete. Store the probe separately until the text is complete. I read that deletion case. I tried the related incomplete file `let x = ^^probe(1 + 2)in (x, )`. The file reader still joins 2in on both refs. Here entry and paste keep the two tokens apart.

**Limits and checks.** I did not reverse every historical commit or every internal change. The table identifies the individual operations actually disabled. I did not isolate all reassociation, completion, display, serialization, binder, cache and formatting changes, run a browser, measure evaluation or diagnostics, or rerun the whole slow suite. No production counters changed. I reviewed the test diff and its callers. The formatter, @check and make ci-check passed. The quick suite ran once, 10,081 reported, 16 skipped, zero failures. In a separate filtered seed-42 run the timed test bodies and extra checks used about 0.027 CPU seconds together, including repeated fast checks already present in examples. This excludes startup and generator overhead.
All 27 make ci-test-perf checks passed.
