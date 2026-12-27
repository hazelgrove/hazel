# Editor and other laws at dev 4c98986b4b

**34 laws in 21 files, 24 readable in a minute.** Two pairs share predicates, giving 32 statements. I would keep both input families in each pair.

The three largest gaps are partial deletion (SelectionEdits:111, all keys may remove the same extra text), Tab (TabDispatch:429, the wrong gap may close) and saved chats (SaveLeft:1209, only marker counts matter).

I counted each registration once, including calls through helpers, with quick/slow sample counts where applicable (QuickAndSlow.re:43–88). Locations start in `test/` unless qualified.
I included the four float conversion, equality and related literal laws together so their overlap is visible. The other printing, parsing and type suites, including abbreviation, round trips and implicit quantification, and the statics/ and evaluator/ suites are outside this catalogue.
I followed the checks and their inputs on merged dev. I stopped at library operations, generated equality and the production operations being tested, without auditing their full implementations. Examples are inferred unless marked. No Hazel tests or builds ran.

## Editing and selection

### Every short edit of an unfinished form has a term (Test_Editing.re:3575)

**Statement.** Typing the unfinished form and moving to the start must succeed. After every successful action, including each move into position, the editor must be able to build an expression.

**Inputs.** 40 cases from 19 forms at 3459, zero to string length character moves right, then 1–4 inserts (`x`, `1`, `+`, space), character moves or deletes (3536–74).

**Exceptions.** Setup fails on action errors (58–87), subsequent errors keep the old state (3581–90). Exceptions propagate.

**For us.** Readable yes | Claims more no, rejected actions produce no edited state | Weak against losing the right operand when inserting a plus in an unfinished binding, provided the editor can still build a term. The fixed cases at 3598–3628 compare concrete text.

### edits keep the caret in a token, and delete what is selected or next (Test_SelectionEdits.re:111)

**Statement.** Before and after one more selection, any inner caret must be inside an existing token, including after the trial actions. With a selection all tested deletions must print alike, and specified deletions must retain the preceding sibling projector ID if present.

**Inputs.** 100/1000 cases, seven starts at 17, up to 24 token moves left and 1–8 mixed edits including folds and probes (Test_RoundtripFuzz.re:82–144). Trial actions at 47–68 include unselect, fold, manual probe, cut and local deletions, plus line-left deletion when selected.

**Exceptions.** Test_RoundtripFuzz.re:23–28 silently keeps the state on errors or exceptions, even in trials. Text omits holes and manual refractors. Without selection only forward deletions and, inside a token, character backspace must preserve the projector (81–103). Lines 8–14 flag keyword, word-backspace and formatting gaps.

**For us.** Readable no, three different action sets govern three checks | Claims more at 3–7, 51 and 114, since 69–78 compare deletions with one another and never check the next character | Weak against every key deleting the whole identifier for a partial selection beside a fold. Test_Editing.re:4925–4948 checks specific partial deletions.

### with a selection, an arrow or end of line only collapses it (Test_ArrowEscape.re:91)

**Statement.** For each surviving selection, each plain PC arrow, PC End and Mac Command-Right must dispatch a move whose update empties the selection and preserves printed text.

**Inputs.** 40/300 cases on four starts (82–88), same mixed edits as above, adding a selection only if empty.

**Exceptions.** Failed edits including exceptions are ignored as above, empty selections discarded at 109. The six key trials themselves propagate exceptions. EditingPrelude.re:6 prints holes as question marks without manual refractors.

**For us.** Readable yes | Claims more no, collapse is defined at 46–47 | Weak against collapsing a backward partial selection to the wrong end. The separate checks in Test_Editing.re:5501–5529 exercise specific destinations.

### editor-action fuzz: Tab is faithful and drawn, at every caret (Test_TabDispatch.re:429)

**Statement.** At each reachable caret tested, an offered Tab action must succeed and reduce the number of missing delimiters by one for paste or next completion, by at least one otherwise. If the caret owns suggestions, exactly one bubble must be marked as its own, start there, lead with their texts and delimiter references and pass the row overlap check with all bubbles, otherwise none may be marked.

**Inputs.** 30 slow cases, 10–40 inserts, moves and backspaces from empty (Test_RoundtripFuzz.re:66–80), indentation skipping off, walk left then sweep right by character (262–287).

**Exceptions.** Action errors and exceptions skip setup edits or end a walk (46–51, 265–67), but fail an offered Tab. An absent Tab action counts as success at 133–136. Strict comparison is off even for the known replanning examples `?) x\na) ?` and `[ (\n i` (102–133). No overlap check with no owned chips (217–256).

**For us.** Readable no, the sweep combines an optional strict test with a separate layout algorithm | Claims more at 25–27 and 430 about overlap and reaching every caret, and at 103–108 about which gap closes | Weak against closing the wrong gap when two delimiters are missing. The local count at 147–166 cannot tell them apart. Fixed examples at 330–357 check actual paste text.

## Piece identity and copies

### the walks give what the old ones gave, and keep the rest (Test_MapPieceIdentity.re:644)

**Statement.** Replacing pieces, transforming segments, updating neighbors or projectors and restoring sharing must give the same structure and IDs as the old operations, keep untouched objects where checked, and visit the same pieces with the same multiplicities, in order for a segment. Nesting, selection, a projector and an unfinished form must each occur in at least 5% of targeted cases.

**Inputs.** 30 cases before long-run scaling. Printed expressions (Test_ParserPieces.re:68–86) or unfinished forms, up to 40 moves left, four edits, five selects and two fold attempts, one mostly tile target, eight transformations including copy, deletion, expansion and kind-wide changes (269–476).

**Exceptions.** Empty target sets pass uncounted, so zero targets also meets every minimum (660–704). The reference piece walk descends only into tiles. Restore skips identity checks on repeated IDs and may rebuild sublists (609–622). Reversed segment transforms check content only. Local callbacks narrow to a matching neighbor (533–577).

**For us.** Readable no, `Old` (71–162), `keeps` (198–265) and `wrong_in` (506–626) use different notions of sameness | Claims more at 68–70 and 645 about keeping everything else | Weak against losing sharing of an unrelated sibling during restore when a selection splits a tile into shards with a common ID.

### a copy: same text, fresh ids, same probes, no completion (Test_Derivation.re:727)

**Statement.** A copy must print like the source without its completion and share no piece ID with it. Manual probes must have the same printed settings at the same first matching piece positions, with no extra stored probes.

**Inputs.** 300 expression or derivation roots, 2–14 token and gap pairs (Test_ParserPieces.re:173–234), random manual probes plus one orphan, plain, attempted left selection or a comment or `+ 2` buffer (758–802).

**Exceptions.** Missing selection falls back to plain. Orphans drop out of the expected probes. Printer.re:105–115 under `src/haz3lcore/zipper` erases buffers. Segment.re:1677–85 includes projector syntax.

**For us.** Readable no, the observations at 804–835 depend on hidden printing and ID rules | Claims more at 728 about freshness and clearing completion | Weak against assigning separate new IDs to two unprobed shards of the same tile, or leaving a stale buffer flag. The intended renaming is documented in src/haz3lcore/tiles/Segment.re:1632–35.

## History and persistence

### what is off screen is stored as last seen (Test_SaveLeft.re:1079)

**Statement.** After every step the tracked cell text on screen and stored text for each other tracked place must match the last observations for that point in history. An ordinary action records the resulting screen and saves the prior expectations when the undo stack becomes a different object.

**Inputs.** 10/200 histories of 1–25 steps from Documentation, pasting `zq`, navigating, saving, adding scratch code or derivation slides, switching modes and undoing or redoing (14–34, 796–827, 952–1043).

**Exceptions.** Inapplicable steps can do nothing. Initial inventory covers one scratchpad, three docs, three lessons and one exercise per kind. Reads cache by key plus raw data, defaulting missing data to empty (868–905). Only one cell per place is compared (851–865, 909–942).

**For us.** Readable no, storage, history and expectations are interleaved | Claims more no, line 925 identifies the chosen cell | Weak against losing probe settings while keeping the saved code text, or displaying a stale cell on return and recording that as expected at 970–981.

### every conversation is stored (Test_SaveLeft.re:1209)

**Statement.** After each step and save, each loaded code slide must have the same number of occurrences of `zq` in the saved and in-memory conversations after serialization.

**Inputs.** 20/300 histories starting with one saved notice, then 1–10 notices, renames to one of two names, additions, switches between the first two slides, undo or redo (212–222, 1101–1156, 1191–1206).

**Exceptions.** The second prompt cancels, absent history does nothing, dormant and derivation slides are skipped, missing storage counts as zero (1158–1183). The initial save has no separate comparison.

**For us.** Readable yes | Claims more at 1088–89 and 1212 | Weak against restoring a notice to the wrong chat on the same slide or losing the selected chat during rename. The reload check at 639–680 also looks for the marker.

### the live page's state is what the page last reported, whatever replaces the rest (Test_LivePage.re:374)

**Statement.** After each action the page must retain its latest reported font, modifier, filter and row range, except that imports, stopped tracking and changed editor keys clear rows, crashes release Meta and rollback restores the last drawn rows. On the tested two-slide transitions any range after layout must cover the visible top of the slide.

**Inputs.** 20/100 histories from a loaded page with all probes or a waiting-code scratch page, 1–20 report/action pairs including edits, navigation, history, settings, draws, imports and simulated crashes (54–133, 189–250).

**Exceptions.** Log imports only in slow cases. Scroll requires tracking. Follow runs only on two-slide scratch results of slide, enlargement or history steps, accepts absent ranges and uses top zero after layout (312–365, 399–414). Scheduling is stubbed.

**For us.** Readable no, `run`, `expected` (253–309), `follow` and the fold at 387–440 each decide part | Claims more no | Weak against an editor key collision after switching pages, because 263–307 use the same key function as the page. Test_PendingCode.re:328–405 separately checks tracking on a waiting page.

## Layout and documentation

### the correction is the change of the layout's height above the caret (Test_RefractorShift.re:95)

**Statement.** Group tiles by the line where they end in the layout without drawers and take the tallest drawer on each line above the requested caret row. The correction must equal the change in the sum of those heights.

**Inputs.** 200 random rows and pairs of heights 0–6 per tile on the same six-line expression at 5, including shared lines and a multiline pair of parentheses.

**Exceptions.** Zero heights are omitted. A failed move to column zero keeps the old zipper while the expected sum still uses the requested row (11–20, 77–115).

**For us.** Readable yes | Claims more no | Weak against counting a folded multiline tile at its hidden last line. The sample has no fold and `tiles` (39–50) skips projectors.

### ExplainThis.decide does not crash (Test_ExplainThis.re:25)

**Statement.** Whenever static analysis returns, choosing the default explanation for each entry and reading its color map must finish without raising an exception.

**Inputs.** 1000 small-name expressions of size parameter 12 (QCheck_Util.re:47–67, src/menhirParser/AST.re:860 onward).

**Exceptions.** Any exception from statics passes at 34–35. An empty map requires nothing. Only the default choice is visited (12–22, 36–48), unlike the separate golden sweep at 135–166.

**For us.** Readable yes | Claims more no, 30–33 makes the exclusion explicit | Weak against a placeholder mismatch only in a manually chosen fallback. The separate golden sweep at 135–166 visits fallback decisions for its fixed examples.

### every toggle changes the arrow shown (Test_TypeProjToggle.re:115)

**Statement.** For every recorded expression or pattern, switching once from each of the three stored display modes must change the text of the displayed arrow.

**Inputs.** 50/100 small-name expressions of size parameter 15, static info only, dummy segment rendering (12–19, 38–72, 120–163). statics/Test_Statics_Prelude.re:385 also checks unresolved types and, outside quick runs, ProgramEntries.re:20–174 checks existing evaluation entries, free names and probe coverage.

**Exceptions.** Other info kinds pass. No dynamics, real click or requirement that either kind occur.

**For us.** Readable yes for the toggle | Claims more no, 111–113 specifies the two kinds | Weak against skipping a distinct reading for a pattern while still changing arrows. The cycle checks at 192–224 pin the exact sequence for an integer expression.

## Waiting for evaluation

All four use Test_PendingCode.re:14–59 and QCheck_Util.re:286–365. Programs have fuel 4–12, integer leaves, branching, bindings, functions and modules, optionally holes, free names, division by zero or a bad annotation. A seed drives batching or drawing. EditorWork (bench/editorWork.re:49–82) fast-parses and builds statics and syntax. A place is the pair of extreme measured points. The first two laws share a fold but neither implies the other.

### each batch leaves what is not finished (Test_PendingCode.re:78)

**Statement.** After every batch, the waiting IDs with a position in the text must be exactly the initial ones minus all expression IDs in the finished entries’ stored programs so far. The same must hold when reusing the previous evaluation after changing every integer expression 2 to 7.

**Inputs.** 3/1500 programs allowing stuck parts, 20–419 steps per slice, draining through completion (evaluator/Test_Evaluator_Incremental.re:51–97).

**Exceptions.** Both runs use the original layout. No 2 means an unchanged rerun. No requirement of multiple batches, reuse or even a pending key (`held` 62–73, fold 82–109).

**For us.** Readable no, initial filtering, prior batches and the independent walk are scattered | Claims more no, 74–76 defines completion by entries | Weak against failing to stream a reused entry when no other entry covers it. Both sides then leave it waiting. The final-empty check at 114 runs only from scratch.

### nothing waits when all is finished (Test_PendingCode.re:114)

**Statement.** Some code with a known position must wait at first, and none may still wait after processing the last batch of results.

**Inputs.** 13/1500 programs with stuck alternatives disabled, same slice budgets (115–133).

**Exceptions.** Unlocatable IDs are filtered at 28–30. No intermediate observation.

**For us.** Readable yes | Claims more no within visible code (27) | Weak alone against removing a later binding before it finishes. The batch law at 78 checks that timing.

### what is in a function does not wait by itself (Test_PendingCode.re:138)

**Statement.** Replacing function bodies by holes with the same root IDs and checking the program again must leave the set of waiting IDs with locations in the original text unchanged.

**Inputs.** 20/1500 programs allowing stuck parts, expression walk stopping at each replaced function (139–158).

**Exceptions.** Both sides use the old layout. No requirement that a function occur or that its body have children.

**For us.** Readable yes | Claims more at 138, equality does not exclude the body root | Weak because a walk stopping one level too late could mark both the body of `let f = fun x -> x in 1` and the replacement hole.

### what is drawn is the waiting code on the rows shown (Test_PendingCode.re:162)

**Statement.** Across the whole page, the active highlight followed by the inactive ones must give all distinct waiting spans in text order after merging adjacent repeats. Restricting to a row interval must keep exactly the same active and inactive IDs whose spans touch it, in order.

**Inputs.** 20/1500 programs allowing stuck parts, random subset of pending IDs, active display on, first row 0–19 and last up to five rows later (163–215).

**Exceptions.** An empty subset or off-page interval is allowed. Placement uses the same TermData function as Highlight.re:990–1031.

**For us.** Readable yes | Claims more no for visible ranges | Weak against sorting the spans correctly but forgetting to mark the first one active, since both views would treat it as inactive.

## Occurrences and labeled entries

### nth_exp finds the term exp_idx counted to (Test_ProofHacks.re:39)

**Statement.** For each subexpression visited, looking up the occurrence number computed for it in that same expression tree must recover its representative ID.

**Inputs.** 1000 small-name expressions, size parameter 30 (13–44, QCheck_Util.re:47–67).

**Exceptions.** None beyond the walk's domain.

**For us.** Readable yes | Claims more no | Weak because both sides use `occurrences` (src/language/proof/ProofHacks.re:13–47). Reversing its order swaps the two index meanings in `x + x` and still passes.

### Entries arranged stay as they are (Test_LabeledTuple.re:273)

**Statement.** Arranging numbered entries must agree with name order whenever that returns a result, and arranging again must leave both the first result and its label-filled version unchanged.

**Inputs.** 20,000 cases, 2–9 places, usually as many entries, otherwise 0–9, using a, b, c, omitted, open, explicit nonlabel and hole (6–24, 48, 256–286).

**Exceptions.** At 184–250 filling only replaces empty or open labels opposite a name at equal lengths. Name order requires distinct matching name sets (src/language/term/TupleEntry.re:512–537).

**For us.** Readable yes | Claims more no | Weak against dropping one of two entries with the same label if the shortened result then stays put. The fixed case at 462–467 checks both positions. Lines 358–392 also run this predicate on small tuples without QCheck, complementing the larger random cases.

## Contexts and generated programs

### lookups in a ctx made in any way are scans of its entries (Test_CtxIndex.re:423)

**Statement.** After each operation, the binding list must contain the expected objects, and looking up names, constructors and type variables must agree with scanning that list, including object identity where checked, constructor order and the tail where type scope begins. Retyping must visit bindings in order and change only the requested types in the entries returned.

**Inputs.** 100/1000 empty or integer-builtins contexts followed by 1–8 extensions, mode changes, reconstructions, added-binding extractions, tail replacements, retypings or filters, with a small shadowing vocabulary (200–420).

**Exceptions.** Scans at 9–85 and 117–188 use current entry names, six fixed strings and derived and recorded type variables. Filter and retype results supply their own expected entry lists (396–416).

**For us.** Readable no, tests are hidden inside generated operations as well as `disagreements` | Claims more no for the lookup comparison | Weak against a stale index entry for a filtered-out `$y` when that name disappears from the list. The extra queries at 156–170 omit `$y`.

### Random programs are well typed and end (Test_Programs.re:10)

**Statement.** Each program must have no reported static errors at representative IDs and evaluation must finish within 100,000 steps. In the slow sample at least half must exceed 20 counted steps and at least 2% must contain a type binder inserted by the checker.

**Inputs.** 2/500 Programs.arb programs, size 5, shadowing, quotations and quantifiers enabled, stuck alternatives, own labels and module types disabled (Programs.re:13–21, 1355–81, 1525 onward, 1656).

**Exceptions.** Lines 3–6 document exclusions. The result is discarded at 38. The step limit tests one slice (src/language/dynamics/Evaluator.re:635–657), and Test_ImplicitQuantificationLaws.re:1328 detects any implicit binder.

**For us.** Readable yes | Claims more no, lines 3–6 state the exclusions | Weak against a generated division by zero if evaluation returns an error term, since 38 ignores the result. The diagnostic at 43 also calls a budget overrun nontermination.

## Elaboration

### Elaboration does not crash (Test_Elaboration.re:1221) and Elaboration does not crash on any form (Test_Elaboration.re:1226)

**Statement.** Static checking and translation to the internal language must finish without an exception for every sampled expression.

**Inputs.** 10,000 curated small-name expressions with size parameter 50, then a separate law on 1000 derived Menhir expressions (QCheck_Util.re:47–67, 105–109).

**Exceptions.** Neither catches exceptions. The derived generator uses default fuel 5, three levels (src/menhirParser/AST.re:645–658), without the loose-rule extension.

**For us.** Readable yes for both | Claims more only for the second law at 1219 and 1227 about every form. Test_Grammar.re:85–91 and 225–230 explicitly exclude proof objects, proof types and several hole forms, and QCheck_Util.re:105–109 leaves loose rules off | Weak against silently losing a label during translation. The example at 506–516 checks label preservation. One predicate at 487–499 serves both, and dropping either input family loses depth or forms.

### No type in an elaborated term names an alias (Test_Elaboration.re:1795) and No type in an elaborated term names an alias, of every form (Test_Elaboration.re:1801)

**Statement.** After introducing aliases for integers and a two-constructor choice and rewriting the input to use them, every type name found in the translated expression must be bound, including names in stored constructor types.

**Inputs.** 50 quick curated small-name expressions with size parameter 20 and 500 slow derived expressions, same generator distinction as above, rewritten at 1744–1785.

**Exceptions.** The check at 1679–1715 uses TypWalk.re:129–181 and TermBase.re:97–131 under `src/language/term`. Proof propositions, signatures and most unknown payloads are leaves, but a single type in a multi-hole is traversed. Neither case rechecks the elaboration.

**For us.** Readable no for both, scope handling crosses two traversals | Claims more at 1742 about checking the same things as 1721–1740, since neither random law checks for errors or stability on a second translation. The second also repeats the “every form” claim at 1804 | Weak against expanding an alias to the wrong closed type under shadowing. Keep both generators under the shared `names_none` predicate for depth and form coverage.

## Match coverage

All five use 500/3000 cases from `arb_match` (Test_CoverageLaws.re:194–303), with 1–6 arms over small scalar types, sums including void, boolean lists and tuples, with wildcards and possible foreign patterns. The independent matcher at 112–128 treats Truth and holes as wildcards. The representatives at 87–110 include integers and signed integers −1 through 3, naturals 0 through 3, three strings, lists through length three and products of the choices. Generated own list patterns expose at most two cons cells. These bounds matter when judging “every”, since a longer list has the same matching behavior as a representative for these list patterns.

### A match called complete has an arm for every value (Test_CoverageLaws.re:308)

**Statement.** Whenever the checker calls a match complete, every value in the test’s list for that type must match at least one arm.

**Inputs.** Shared match generator and `covered` at 299.

**Exceptions.** Every other verdict passes, as does an empty value domain.

**For us.** Readable yes | Claims more no within the generated pattern distinctions | Weak in the other direction, for example a false missing-case report for `true` and `false` together. The next law would reject that report.

### A missing-case example stands for a value without an arm (Test_CoverageLaws.re:318)

**Statement.** Whenever the checker reports a missing case it must supply a pattern the test can interpret. Unless the type contains an empty sum, that pattern must match at least one listed value that no arm handles.

**Inputs.** Shared matches, `of_example` at 131–158 strips tuple labels and converts lists to cons chains.

**Exceptions.** Exhaustive passes. Translation precedes the void exemption (62–74, 322–329). Unsupported forms fail.

**For us.** Readable yes | Claims more no, 314–317 explicitly excludes empty parts | Potentially wrong if the checker chooses a different valid example. With only the arm `0` on integers, `4` is a valid witness but fails because it is absent from the list.

### A missing-case example has the labels known of its type (Test_CoverageLaws.re:332)

**Statement.** For a reported missing case, each tuple reached by following the type through tuple fields, list heads and tails and constructor arguments must have the right length and exactly the known labels in order.

**Inputs.** Shared matches, `has_labels_of` at 162–192.

**Exceptions.** Exhaustive passes. Wrong sum applications in the matched branch fail, but unrecognized shape pairs default to true.

**For us.** Readable yes | Claims more at 189–190 and 333, since the form check cited in the comment runs only in the previous law | Weak against losing labels inside a list literal. The helper descends into cons patterns only. Test_Coverage.re:789 pins a particular nested list example.

### Every value of an arm marked redundant has an earlier arm (Test_CoverageLaws.re:340)

**Statement.** For every arm reported as redundant, every listed value matching that arm must also match some earlier arm.

**Inputs.** Shared matches with zero-based prefixes at 343–351.

**Exceptions.** No reported index or no matching value makes the corresponding universal check empty.

**For us.** Readable yes | Claims more no within these pattern distinctions | Weak against missing a redundant arm covered by two earlier ones together, for example a wildcard following true and false. Only reported indices are inspected.

### An arm that repeats an earlier one is marked redundant (Test_CoverageLaws.re:354)

**Statement.** Any arm with the same pattern structure as an earlier arm must be reported as redundant.

**Inputs.** Shared matches, structural membership via `open Poly` at 2 and 356–360.

**Exceptions.** No repetition requires nothing.

**For us.** Readable yes | Claims more no | Weak against missing a more specific arm after a wildcard because those patterns differ. Test_Coverage.re:392–404 separately requires a redundant mark for a list pattern.

## Annotations

### Map annotation to something and back (Test_Grammar.re:4)

**Statement.** Converting a generated expression, giving it fresh tags and displaying it must succeed. Copying that tagged tree with every tag unchanged must then give an equal tree, including its tags.

**Inputs.** 100 derived Menhir expressions with the default three levels (src/menhirParser/AST.re:645–658, 2188).

**Exceptions.** None. The output of show is ignored at 15.

**For us.** Readable yes | Claims more at 5, since 16–20 compare with the already transformed tree and never map back | Weak against dropping an optional function type on the first walk, because the second walk sees it missing already. A similar loss is explicit for the environment of a recursive function at src/language/term/Grammar.re:296–297, though this generator supplies no runtime environment.

## Float conversion and equality

### string_of_float is a finite float's text in a result, and float_of_string reads it back (Test_Builtins_Float.re:463)

**Statement.** Converting a float to text and back with the builtins must preserve its bits, counting all NaNs alike. Except for infinities, that text must also equal what the result printer shows.

**Inputs.** 1000 QCheck floats, builtin lookup and unboxing at 435–447, core result printing at 450–459.

**Exceptions.** Only the string comparison skips infinities. NaNs still undergo that comparison, but all NaN payloads count alike on return (src/util/FloatUtil.re:1–7).

**For us.** Readable yes | Claims more no | Weak against both paths adding a redundant fractional zero, since conversion and finite literals both use Atom.string_of_float (src/language/term/Atom.re:123, 209, 257).

### Floats are equal exactly when they print alike (Test_Atom.re:130)

**Statement.** For each tested pair containing no infinity, equality of float atoms must agree with string equality of their literals.

**Inputs.** 1000 draws from arbitrary floats or short scaled decimals, paired with self, neighbors or negation, plus fixed pairs including signed zeros and sums compared with a parsed literal or a decimal sum (5–31, 133–160).

**Exceptions.** Either infinity skips the pair at 150. Atom equality uses FloatUtil.same, distinguishing signed zeros and merging NaNs (src/language/term/Atom.re:29–31).

**For us.** Readable yes | Claims more at 131 about infinities | Weak against losing the minus sign when naming negative infinity (src/language/term/Atom.re:255–256). The builtin law above skips that text comparison too.

### Any finite float prints as a decimal that reads back as it (Test_Atom.re:93)

**Statement.** A finite float's literal must contain a dot, contain no lowercase e and parse with the host float reader to the same bits.

**Inputs.** 1000 accepted draws from the same mixed float generator.

**Exceptions.** Nonfinite draws discarded at 100.

**For us.** Readable yes | Claims more at 94 about decimal syntax | Weak because `1.0E+0` for one passes those tests. This overlaps builtin conversion, but only this law checks punctuation and only the other exercises both builtins. Keep both.

### No finite float prints more digits than it needs (Test_Atom.re:109)

**Statement.** Count digits after deleting nondigits and stripping zeros at both ends. If there are at least two, rounding the input to one fewer significant digit in scientific notation must fail to read back as the same float.

**Inputs.** 1000 accepted mixed float draws, `needs_every_digit` at 35–47.

**Exceptions.** Nonfinite draws discarded at 114. Zero or one remaining digit passes without parsing anything.

**For us.** Readable yes | Claims more at 110 about shortest text | Weak against appending fractional zeros or missing a shorter non-nearest decimal. For 2⁻⁴⁴, Python binary64 rounding to 16 digits gives `5.684341886080801e-14`, which misses, yet `5.684341886080802e-14` reads back exactly. I checked those conversions independently, following src/language/term/Atom.re:127–136. I did not run Hazel.

## Suggested definitions for the ten harder readings

- Test_SelectionEdits.re:111 — `before_and_after_select` → `inner_carets_valid`, `selected_deletions_agree`, `preceding_projector_survives`.
- Test_TabDispatch.re:429 — `reached_carets` → `missing_count_decreases`, `owned_prefix_at_caret`, `no_overlap_when_owned`.
- Test_MapPieceIdentity.re:644 — `each_update` → `same_results`, `same_visits`, `shares_untouched_parts`, `restore_with_unique_ids`, then `check_case_mix`.
- Test_Derivation.re:727 — `copy_with_optional_buffer` → `same_unbuffered_text`, `disjoint_piece_ids`, `same_attached_probes`.
- Test_SaveLeft.re:1079 — `observe_cell` → `advance_history` → `compare_current_and_stored_cells`.
- Test_LivePage.re:374 — `apply_report` → `expected_rows_after_transition` → `check_live_record` → `check_viewport_after_layout`.
- Test_PendingCode.re:78 — `initial_locatable_ids` → `subtract_completed_ids` → `compare_each_batch`, then `repeat_after_literal_edit`.
- Test_CtxIndex.re:423 — `apply_operation` → `check_entry_changes`, `compare_scope_tail`, `compare_name_lookups`, `compare_type_lookups`.
- Test_Elaboration.re:1795 — `curated_expression` → `introduce_aliases` → `elaborate` → `free_names_under_type_binders`.
- Test_Elaboration.re:1801 — `derived_expression` → the same `introduce_aliases` → `elaborate` → `free_names_under_type_binders`.
