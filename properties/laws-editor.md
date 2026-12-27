# Editor and other laws at dev 4c98986b4b

The largest gaps concern deletion (all keys can do nothing), Tab (the wrong delimiter can disappear) and saved conversations (only marker counts matter).
Locations are relative to `test/`. A pair of counts gives the quick and additional slow samples of one law (QuickAndSlow.re:43–88).
“Readable” means a reader can recover the condition and its exceptions in a minute. Missed faults below are source-level examples, untested.

## Editing and selection

### Every short edit of an unfinished form has a term (Test_Editing.re:3575)

**Statement.** Typing the form and moving to the start must succeed, and after each successful action including positioning, building an expression for semantics must return normally.  
**Inputs.** 40 cases from 19 forms at 3459, zero to string length character moves right, then 1–4 inserts (`x`, `1`, `+`, space), character moves or deletes (3536–74).  
**Exceptions.** Setup fails on action errors (58–87), subsequent errors keep the old state (3581–90). Exceptions propagate.  
**For us.** Readable yes | Claims more at 3576 if a rejected edit counts, since all random actions can fail | Weak against a builder returning a hole for every malformed result.

### edits keep the caret in a token, and delete what is selected or next (Test_SelectionEdits.re:111)

**Statement.** Before and after one more selection, any inner caret must be inside an existing token, including after the trial actions. With a selection all tested deletions must print alike, and specified deletions must retain the preceding sibling projector ID if present.  
**Inputs.** 100/1000 cases, seven starts at 16, up to 24 token moves left and 1–8 mixed edits including folds and probes (Test_RoundtripFuzz.re:82–144). Trial actions at 47–68 include unselect, fold, manual probe, cut and local deletions, plus line-left deletion when selected.  
**Exceptions.** Test_RoundtripFuzz.re:23–28 silently keeps the state on errors or exceptions, even in trials. Text omits holes and manual refractors. Without selection only forward deletions and, inside a token, character backspace must preserve the projector (81–103). Lines 8–14 flag keyword, word-backspace and formatting gaps.  
**For us.** Readable no, three different action sets govern three checks | Claims more at 3–7, 51 and 114, since 69–78 use the first deletion as expected text and never check the next character | Weak even if all deletion keys leave selected `23` in `1 + 23 + 4` untouched.

### with a selection, an arrow or end of line only collapses it (Test_ArrowEscape.re:91)

**Statement.** For each surviving selection, each plain PC arrow, PC End and Mac Command-Right must dispatch a move whose update empties the selection and preserves printed text.  
**Inputs.** 40/300 cases on four starts (82–88), same mixed edits as above, adding a selection only if empty.  
**Exceptions.** Failed edits including exceptions are ignored as above, empty selections discarded at 109. The six key trials themselves propagate exceptions. EditingPrelude.re:6 prints holes as question marks without manual refractors.  
**For us.** Readable yes | Claims more at 5–7 and 94 if “only” means stopping at the boundary | Weak because `not_collapsing` (48–71) allows every key to jump to the buffer start after selecting `2` in `1 + 2`.

### editor-action fuzz: Tab is faithful and drawn, at every caret (Test_TabDispatch.re:429)

**Statement.** At each reached caret, any offered Tab action must succeed and reduce the total missing shard count by exactly one for paste or Next, by at least one otherwise. There must be no owned bubble without owned chips, otherwise exactly one at the caret starting with their delimiter texts and shard references, with no estimated same-row overlaps.  
**Inputs.** 30 slow cases, 10–40 inserts, moves and backspaces from empty (Test_RoundtripFuzz.re:66–80), indentation skipping off, walk left then sweep right by character (262–287).  
**Exceptions.** Action errors and exceptions skip setup edits or end a walk (46–51, 265–67), but fail an offered Tab. No action passes 133–36. Strict comparison is off even for the known replanning examples `?) x\na) ?` and `[ (\n i` (102–133). No overlap check with no owned chips (217–256).  
**For us.** Readable no, the sweep combines an optional strict test with a separate layout algorithm | Claims more at 20–27, 103–108 and 430 | Weak because closing the wrong one of two gaps passes 147–166, and suppressing Tab can pass even with a bubble (183–202).

## Piece identity and copies

### the walks give what the old ones gave, and keep the rest (Test_MapPieceIdentity.re:644)

**Statement.** For each update the piece, segment, local and restore results must structurally match the old walks, including IDs, with the same segment visit sequence and zipper visit multiset. Designated untouched parts must retain physical identity, projector model changes must match the old local update, and each of nesting, selection, projector and unfinished form must occur in at least 5% of targeted cases.  
**Inputs.** 30 cases before long-run scaling. Printed expressions (Test_ParserPieces.re:68–86) or unfinished forms, up to 40 moves left, four edits, five selects and two fold attempts, one mostly tile target, eight transformations including copy, deletion, expansion and kind-wide changes (269–476).  
**Exceptions.** Empty target sets pass uncounted, so zero targets also meets every minimum (660–704). Only tile children are traversed. Restore skips identity checks on repeated IDs and may rebuild sublists (609–622). Reversed segment transforms check content only. Local callbacks narrow to a matching neighbor (533–577).  
**For us.** Readable no, `Old` (70–162), `keeps` (198–265) and `wrong_in` (506–626) use different notions of sameness | Claims more at 68–70 and 645 for restore | Weak against rebuilding all objects during restore whenever two shards share an ID.

### a copy: same text, fresh ids, same probes, no completion (Test_Derivation.re:727)

**Statement.** The refreshed zipper must print like the unbuffered source, share no enumerated piece ID with it, and retain the sorted pairs of first piece index and displayed manual entry with no extra manuals.  
**Inputs.** 300 expression or derivation roots, 2–14 token and gap pairs (Test_ParserPieces.re:173–234), random manual probes plus one orphan, plain, attempted left selection or a comment or `+ 2` buffer (758–802).  
**Exceptions.** Missing selection falls back to plain. Orphans drop out of the expected probes. Printer.re:105–115 under `src/haz3lcore/zipper` erases buffers. Segment.re:1677–85 includes projector syntax.  
**For us.** Readable no, the observations at 804–835 depend on hidden printer and ID traversal rules | Claims more at 728, disjointness does not establish consistent renaming and no assertion inspects buffer state | Weak against a stale completion flag or merging two unprobed IDs in a plain `a + a` copy.

## History and persistence

### what is off screen is stored as last seen (Test_SaveLeft.re:1079)

**Statement.** After each step, each tracked place's chosen text must match its history snapshot, read from the screen for the current place and by stored key and data for the others. Normal actions record the resulting screen and push prior expectations when the actual undo stack changes identity, while undo and redo restore snapshots.  
**Inputs.** 10/200 histories of 1–25 steps from Documentation, pasting `zq`, navigating, saving, adding scratch code or derivation slides, switching modes and undoing or redoing (14–34, 796–827, 952–1043).  
**Exceptions.** Inapplicable steps can do nothing. Initial inventory covers one scratchpad, three docs, three lessons and one exercise per kind. Reads cache by key plus raw data, defaulting missing data to empty (868–905). Only one cell per place is compared (851–865, 909–942).  
**For us.** Readable no, storage, history and expectations are interleaved | Claims more at 1082 if applied to the whole place | Weak because losing another cell passes, and a bad navigation result can become the new expectation at 970–981 before `check` at 1045.

### every conversation is stored (Test_SaveLeft.re:1209)

**Statement.** After each step and save, each awake code slide must have as many nonoverlapping `zq` substrings in its loaded agent's serialized data as in its current persisted agent.  
**Inputs.** 20/300 histories starting with one saved notice, then 1–10 notices, renames to one of two names, additions, switches between the first two slides, undo or redo (212–222, 1101–1156, 1191–1206).  
**Exceptions.** The second prompt cancels, absent history does nothing, dormant and derivation slides are skipped, missing storage counts as zero (1158–1183). The initial save has no separate comparison.  
**For us.** Readable yes | Claims more at 1089–90 and 1212 | Weak against swapping equally marked conversations, losing metadata or dropping both copies during rename.

### the live page's state is what the page last reported, whatever replaces the rest (Test_LivePage.re:374)

**Statement.** Each step must produce the previous live record updated for font, modifier, filter or scroll reports, with rows cleared on import, lost tracking or editor-key change, and crash recovery releasing Meta and restoring drawn rows on rollback. After certain two-slide transitions, any range returned after following must cover the simulated top viewport.  
**Inputs.** 20/100 histories from a loaded page with all probes or a waiting-code scratch page, 1–20 report/action pairs including edits, navigation, history, settings, draws, imports and simulated crashes (54–133, 189–250).  
**Exceptions.** Log imports only in slow cases. Scroll requires tracking. Follow runs only on two-slide scratch results of slide, enlargement or history steps, accepts absent ranges and uses top zero after layout (312–365, 399–414). Scheduling is stubbed.  
**For us.** Readable no, `run`, `expected` (253–309), `follow` and the fold at 387–440 each decide part | Claims more no, the comparison covers the live record | Weak because the expectation uses production tracking and keys, so disabling tracking everywhere can suppress the scroll checks.

## Layout and documentation

### the correction is the change of the layout's height above the caret (Test_RefractorShift.re:95)

**Statement.** The correction in rows must equal the new sum minus the old sum of maximum drawer heights per line strictly above the requested caret row, assigning each tile to its last bare line.  
**Inputs.** 200 random rows and pairs of heights 0–6 per tile on the same six-line expression at 5, including shared lines and a multiline pair of parentheses.  
**Exceptions.** Zero heights are omitted. A failed move to column zero keeps the old zipper while the expected sum still uses the requested row (11–20, 77–115).  
**For us.** Readable yes | Claims more no | Weak against a bug only inside a token or under a projector, absent from `tiles` (39–50).

### ExplainThis.decide does not crash (Test_ExplainThis.re:25)

**Statement.** Whenever statics returns, deciding with initial docs and no indication and obtaining the color map must return normally for every info entry.  
**Inputs.** 1000 small-name expressions of size parameter 12 (QCheck_Util.re:47–67, src/menhirParser/AST.re:860 onward).  
**Exceptions.** Any exception from statics passes at 34–35. An empty map requires nothing. Only the default choice is visited (12–22, 36–48), unlike the separate golden sweep at 135–166.  
**For us.** Readable yes | Claims more at 6–10 about any subterm, qualified at 30–33 | Weak against a crash confined to a fallback form, or always returning `NoDoc`.
