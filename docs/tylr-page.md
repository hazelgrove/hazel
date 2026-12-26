# How tylr reads a keystroke

## 1. Type `let x = (1 + 2) in x`

Start in an empty expression. These are the states after individual keys on both layout (`a0210c16fc`) and the printing row (`98e73c6581`). Where they differ, I describe the row and name the layout behavior separately.

A **token** is a spelling such as `le`. Its **form** is `Tok("le")`. Adding `t` gives the first delimiter of `Compound(Let)`. Its full label is `let = in`.

A **mold** gives the result sort, the sorts between delimiters and the two outside edges (nibs). A convex edge supplies an operand. A concave edge expects one and carries precedence. Write V for convex and C for concave. Here `Let` is VC, produces an expression and encloses a pattern and an expression. Its body follows on the right.

A **tile** stores an id, form, sort and the indices of present delimiters (shards). Indices start at zero. Each successive pair present encloses a child list. L01 means a Let tile with shards 0 and 1. It holds `let`, the pattern and `=`. It lacks shard 2. The definition is still alongside it. G0 holds only `(` of `Parens` (VV, expression inside). An exposed inside edge is C.

A **segment** is a list of pieces, such as the list inside parentheses. A piece is a tile, a secondary (space, newline or comment), a projector or grout. Grout is an implicit hole. Here `?` marks convex grout. The **zipper** splits the pieces around the caret `¦` and selection and keeps the enclosing tiles and their siblings. It can also point inside a token. Missing shards are computed from the indices and label by `Tile.missing_shards`.

The last column shows the **term** read after completing a copy. It uses ordinary notation for `Let`, `Parens` and `BinOp`. Each `?` there is an `EmptyHole`. Ignore spacing in that column. Single names are variables and numbers are atoms. In the change column E and P mean expression and pattern sorts. Spaces are `·`.

|Key|Zipper printed with holes|Change|Completed reading|
|---|---|---|---|
|l|`l¦`|l VV E|`l`|
|e|`le¦`|le VV E|`le`|
|t|`let¦?`|L0, lacks = in|`let ? = ? in ?`|
|·|`let ¦?`|space|`let ? = ? in ?`|
|x|`let x¦`|x VV P|`let x = ? in ?`|
|·|`let x ¦`|space|`let x = ? in ?`|
|=|`let x =¦?`|L01|`let x = ? in ?`|
|·|`let x = ¦?`|space|`let x = ? in ?`|
|(|`let x = (¦?`|G0|`let x = (?) in ?`|
|1|`let x = (1¦`|1 VV E|`let x = (1) in ?`|
|·|`let x = (1 ¦`|space|`let x = (1) in ?`|
|+|`let x = (1 +¦?`|Plus CC E|`let x = (1 + ?) in ?`|
|·|`let x = (1 + ¦?`|space|`let x = (1 + ?) in ?`|
|2|`let x = (1 + 2¦`|2 VV E|`let x = (1 + 2) in ?`|
|)|`let x = (1 + 2)¦`|G01 holds sum|`let x = (1 + 2) in ?`|
|·|`let x = (1 + 2) ¦`|space|`let x = (1 + 2) in ?`|
|i|`let x = (1 + 2) i¦?`|TokInfix i CC E|`let x = (1 + 2) in ?`|
|n|`let x = (1 + 2) in¦?`|L012 holds definition|`let x = (1 + 2) in ?`|
|·|`let x = (1 + 2) in ¦?`|space|`let x = (1 + 2) in ?`|
|x|`let x = (1 + 2) in x¦`|x VV E|`let x = (1 + 2) in x`|

At `+` the zipper has one hole. The copy adds `)`, `in` and the body hole. At `i` it already reads `in`. Only at `n` does the definition become the second child. The final `x` stays a sibling. In Chromium the completion chip at `+` showed `) in`.

## 2. Four decisions

Start at `Perform.go` in `src/haz3lcore/zipper/action`. For an ordinary character it runs `Insert.go`, settles the edit, checks triggers such as a written-out probe and settles their changes. Deletion starts at `Destruct.go`. Local reformatting can follow settling. Completion runs when a reader asks for the result.

**1. Which form?** At a boundary `Insert.sibling_appendability` tries the left token first, then the right, with `Token.is_potential_token` and delimiter exceptions. Inside a token insertion can split it. For a new shard `Zipper.find_missing_shard` searches incomplete siblings to the left, then to the right, then ancestors. A matching shard already has its tile id. An ambiguous later delimiter may have to match the first request. Otherwise `Insert.insert_shard_core` uses `Form.Expansion.typed` and `Form.classify_label`. `Insert.place` supplies the local and parent sorts and checks for an enclosing or preceding open case. Layout puts these choices in `Insert.effective_sort` and `expansion`. Type `case a | b => c end`. The bar starts a `Rule` tile with `=>`. Type just `a | b => c end` and the bar stays a single token.

**2. Which mold?** Classification gives a first sort. `Relatives.sort` looks back for a right nib that sets the sort here. `Tile.mold` looks up `Form.mold_of(form, sort)`. The tables are `Form.rows_of` and `get_atomic_form`. Even the family can change. In `a(` the left operand makes the parentheses `Ap`, with a C left edge. In `(a` they are `Parens`.

On the row `Settle.go` tries a token merge. `Zipper.rescan` looks for separated shards around the caret. Inside a token this runs only at a potential form delimiter. `Segment.rescan` tests the innermost waiting form and preserves delimiter order. `Relatives.settle` gives `Segment.settle` the old and new programs. A level is one list of siblings. At each changed level it remolds the affected suffix from left to right. It checks children against their former place and sort. `Segment.remold_tile` uses sort and, for competing candidates, fit against the preceding edge. If none fits, the row takes the first candidate and leaves the mismatch to grout. One decision looks ahead. Type `(a = 1)`. At `=`, `remold_operand` changes the earlier `a` from Exp to Label. `Relatives.set_free` can release stranded delimiters and cause another pass.

**3. Which holes?** `Zipper.regrout` works through relatives, including ancestors. At each junction `Segment.Trim.regrout` considers two facing shapes across secondary pieces and existing grout. V against C needs none. Two C edges need a VV operand, as after `1+` at the segment boundary. Two V edges need a CC operator, written `~` here. `a b` holds `a ~b` and reads as a `MultiHole`. Trim merges holes or changes their shape. `Relatives.regrout` handles the split at the caret. A new hole normally goes to its right, but goes left on splitting a token. `Reassociate.go` then checks whether separated delimiters can be joined.

Type `11`, Left, Space. The result is `1~¦1`. Type `+` and get `1 +¦1`. The row stores `spaces = 1` on that hole. Filling or removing redundant grout returns its `Grout.owed_spaces`. Deleting it discards them.

On layout, Insert and Destruct call `Zipper.remold_regrout` and `rescan_reassemble` themselves. Regrouting can stay within a window around changed pieces. `Grout.suppressed_space` tracks one id globally.

**4. What does it mean?** `MakeTerm.semantic_source` rejoins the selection and drops suggestion buffers. The row's `CanonicalCompletion.for_make_term` completes this whole segment at Exp with space debts cleared on the copy. Layout's `semantic_segment` uses `for_editor` at the root sort with cached `complete_items`. It starts at possible item boundaries from `Segment.top_items` and joins slices when a completion reaches farther.

`complete_segment_deep` descends into children and partitions levels by lines. Within a partition it completes one tile and reconsiders the result. A typed prefix takes priority over a unique compatible operator hole. Weak ties go to the innermost tile. In `let x = 1 i 2` it uses `i` to place `in`. In `let x 1 in x` the tile has shards 0 and 2 with one child containing `x ~1`. The copy splits it at `~` into pattern and definition. For a missing arrow or equals sign, the definition table can show where a pattern stops fitting. A missing opener can take the extent of a closer's left operand.

`Segment.skel` skips secondaries. `Skel.mk` groups by shape, precedence and chaining. Thus `1 + 2 * 3` has multiplication on the right of addition. On the row `MakeTerm.go_impl` reads the completed structure with masks from `shard_records`. These preserve the actual shards and absorbed prefixes for printing. Layout passes the masks to `MakeTerm.program` and can reuse unchanged items. The display uses `derive_insertions` to locate suggestions. Accepting a suggestion can call `CanonicalCompletion.materialize_one` to change the zipper.

## 3. What the tests promise

These are comparisons on generated or enumerated inputs. Each has its own meaning of “same”.

* `Test_FormId.check_family_grouping` groups compound rows by label and outer shapes. `check_family_uniqueness` requires one mold per family and result sort. This is why `Ap` and `Parens` have separate families.
* `Test_RoundtripFuzz.fuzz_roundtrip` checks reachable edits. Completion must leave every tile complete. Printing the term back through `ExpToSegment` must recover the text with grout hidden and pass `Segment.equiv_mod_grout(~mold_sorts=false)`. That checks tile ids, labels, shards, children and secondary ids and content. It allows mold differences and ignores grout. For `1)` the added opener must disappear again. `fuzz_labels` checks that labels such as `a` in `(a = 1)` agree with a fresh remold and are read as labels. Layout skips unmatched closers there.
* I found a limit on both versions by calling `Test_RoundtripFuzz.roundtrips` directly. Type `{let=1 2`. The zipper holds `{let?=1 ~2¦`. Completion adds the closing brace. The term has a module definition and a second member. Printing the term replaces `~` with a literal semicolon. Both the text and structure checks fail. The same happens in `{let x=1 2}`. The random action alphabet omits braces.
* Layout's `Test_CompletionLaw.law` and `one_edit_law` compare completion by items with whole completion after damage. They compare terms and original shard records, with exceptions including bare rules and synthesized member separators. `kept_law` compares reuse with starting fresh. `Test_IncrementalLaw.check` also compares cached syntax and layout with fresh reads of the same pieces, including ids. Moving Right over the hole in `1+` changes the caret alone.
* Layout's `loaded_law` compares terms from keywise parsing and successful fast parsing on its generator. Type `!!`. Both editors hold one unknown token between operand holes. Load those two characters as slide text through `PersistentZipper`. Layout reads two unary operators on one hole. The row rejects that token split and falls back to the typing parser.
* The row's `Test_TypingOrder.any_order` (“reads as the text read whole”) enters parts in different orders and deletes and retypes a character. It compares text, segment and term after normalizing hole position among spaces, space debts and ids. `known_exceptions` excuses specific segment differences. Type `a|b`, Left three times, then `case `. Both versions keep a plain bar and read a multi-hole inside the case. Typing `case a|b` straight gives a Rule awaiting its arrow.
* An opposite edit can fail even with the same characters. Type `f@<a> >a`, Left three times, Backspace, then `>`. The second `>` now closes the application. The first is inside it. The comparison has become a multi-hole. Here layout also fails the structural round-trip check despite identical printed text. The row passes that check on the changed state.
* Undo restores saved state. `Test_Undo`’s “edit then undo restores the original state” checks object identity for the scratch editor, agent and settings after `1`, Undo. Redo restores the edit. Movement adds no undo step. A new edit clears redo. A fresh deletion has its own caret rule. From `1`, Backspace gives `¦?`, while Left then Delete gives `?¦`.

## 4. Who needs the hole?

Type `1+`, toggle a manual probe, type `2`, then Backspace. On both versions the same id went from grout to the numeral and back. The probe kept that id. The marked text before filling and after deletion was `1+^^probe(¿)`.

|Reader|What it has today|What it would need without stored grout|
|---|---|---|
|Identity|`Insert.preserve_grout_id` tries to reuse a neighboring id. `Destruct.capture` can reserve one for `Grout.mk_fits_shape`.|A way to identify a gap across edits and transfer references on fill and reopening.|
|Terms and types|`MakeTerm` gives the operand hole an id. `Indicated.ci_of` finds that id in the statics map. At `1+`, `InfoExp.ana` was Int.|The same id in derived syntax, statics and the caret lookup.|
|Probes|`ProbePerform.go` uses `Indicated.index` at an empty selection. Manual probes live in `Refractors`.|A target even where neither neighboring token is the operand.|
|Movement|`Move` can cross one piece from `1+¦?` to `1+?¦` with Right.|A rule for how many stops occupy one text position.|
|Selection|`Select` can put just the hole in `Selection.content`. From `1+`, Shift-Right then `2` gives `1+2`.|A range or a separate selection target for replacement and copying.|
|Geometry|`add_grout` in `Measured` counts one column. `EmptyHoleDec` draws by shape. Typing `(  )`, Left twice gives `(? ¦ )`. The hole stays before both spaces.|Placement among spaces and a mapping both ways between text and drawn columns.|
|Spaces|`Segment.Trim` and Insert distinguish a space represented by grout in `11`, Left, Space from a surviving space in `1 2`.|Which real space, if any, typing or deleting consumes.|
|Text|`Printer.of_segment` defaults to spaces. `MarkerParse` writes `1+¿` and `1 ⧖2` for `1+` and `1 2`. A typed question mark is a tile.|A way to recover both shapes, including on the slow parse path, without turning implicit holes into explicit ones.|
|Assistant|`CompositionView` prints `?` and `⧖`. `CompositionGo` edits pieces, including empty member slots.|Agreement between prompt positions and edit targets.|
|Saved slides|`PersistentZipper.persist` saves a zipper S-expression and marked backup text. `of_slide_text` uses text alone. `parse_text` tries FastParse then MarkerParse.|Readers for old pieces and marked slides. Text alone does not encode the caret, original ids or the row's space counts.|

## 5. Six drafts

I read each diff from its merge base with dev (`703df124a2`), or with quiver-assist for #2406. Counts are conflicted files and conflict regions from separate `git merge-tree --write-tree` trials against layout. File counts include modify/delete conflicts. Regions count text markers only. The examples give observed behavior on layout and the row. Draft behavior comes from the diffs.

**#2406 Virtual grout II** (`5c26ea4b8c`, 55 files, 188 regions). Type `1 +` and two spaces. Today the hole follows both. The draft keeps both spaces in the zipper and derives holes for readers. `GroutPlace.hole_id` uses the parent slot, nearest content ids and shape. `HolePlacement.decide` puts this hole after one space. `GroutCells` gives it the next space's cell. At a tight junction it can have zero width. `PosMap` translates positions. This replaces stored grout throughout §4. Placement is independent of the moving caret. Neither following the caret nor a diamond cursor is implemented by that rule. The draft writes both shapes as `¿`. Layout distinguishes them and measures by item.

**#2398 Semantic Scaffolding** (`5ec95467e2`, 37 files, 118 regions). Type `let f : (Int, String) -> Int = fun x -> 1 in f(1`. Today's copy closes the call with one argument. `TypeObligations.derive` uses first-pass statics to find the missing String argument. With reification enabled, `CachedStatics` checks a second copy with a comma and hole. `DisplayFork` shares suggestions across inline display, chips and Tab. This extends §2 beyond delimiter completion. It addresses tuple shape, leaves genuine element errors and still needs integration with layout's per-item completion and measurement.

**#2137 Internal delimiter glomming** (`7031d54243`, 5 files, 9 regions). Type `a|b=>c end`, Left ten times, then `case `. The bar still stands alone. `Segment.reforge` rescans with the new sort and promotes a bar to a Rule opener in Rul. It reassembles and remolds children. Layout's rescan can already join separated shards. Promoting plain tokens is a further decision. Reverse demotion and several cut/paste cases are skipped in the draft.

**#2888 Typing order** (`37a08fc1fc`, 36 files, 87 regions). In `11`, Left, Space, `+`, the returned space now comes from the edit state. The draft supplies the row's `Settle` pass, per-hole counts, checks on fast parsing and §3's order law. Layout already tests loading and reuse. Neither resolves the competing closers in §3. This draft is included in the row.

**#2695 Operator splitting** (`b3c054aba6`, clean merge). Today `1+-2` has one `+-` token. `FormId.is_potential_token` keeps known operator prefixes but allows a new unary minus here. It also separates commas and semicolons. Unknown runs can stay whole. Entry order can still matter around type application. The row already rejects incompatible fast parses. The merged draft fails `@check` at `Destruct.re:82` on the removed `Token.is_potential_token`.

**#3208 Pending delimiters** (`0c32e46da3`, 7 files, 23 regions). Type `(`, Enter, `1`, Enter. Both editors return to column zero before you type `)`. The draft keeps the line inside until the delimiter is typed. `LeadingDelimiter` moves the line when the leading delimiter appears or disappears. A rule bar waits for its arrow. This changes indentation during editing. Layout already adjusts member lines. Neither makes indentation a general substitute for delimiters.

## 6. Where layout matters

Here ↵ means Enter. Each · means an extra Space. These traces use `Test_Editing.perform_one` at Exp with its default settings. Enter inserts real space pieces via `Indentation.level_of`. The following keys see them.

**Completion.** Type `(1↵2`. The copy reads `(1) ~ 2`. Type `(1↵··2`. It reads `(1 ~ 2)`. The same operator hole is outside the parentheses in the first and inside in the second. A blank line can end a partition. A line no deeper than the first unfinished tile can also end it. Continuations include a rule, an expected delimiter prefix and a token needing a left operand. In `let x = 1↵+ 2` the sum stays in the definition. The row uses `CanonicalCompletion.partition_segment`. Layout shares this decision through `MemberLines.partition_segment`.

**Members.** Type `{let x = 1↵let y = 2}`. On layout, Enter inserts two spaces. `MemberLines.member_line_sort` lets `Insert.member_head_sort` recognize the second head at the member level. There is concave grout between two ModLet members. With two more spaces the second let becomes an expression awaiting `in`. On the row Enter inserts no spaces here and the second let already reads as an expression. With a written semicolon before Enter both versions give two ModLet members.

An unfinished member adds another decision. Type `{let x = (1↵let y = 2}`. Layout's `member_ends` recognizes the next member line. `CanonicalCompletion.seal` can supply a semicolon. Here the copy adds `);` after 1. On the row the copy adds `)` and leaves the operator hole.

**Format and reuse.** Type `let x =↵1↵··in x`. `Format(Indent)` returns `in` to column zero. `Indentation.level_map` keys indentation by linebreak id. It counts convex grout as content and skips concave grout. `reindent_segment` rewrites spaces. In `let x =↵1↵in x`, `Format(Pretty)` gave `let x = 1 in↵x`. Layout's `format_law` compares member indentation with and without separators. `MakeTerm.Incr` takes `ItemSpans` with Written ends. `Measured.Partition` uses Read ends and joins items sharing a line. `Measured.Incr` reuses measurements by anchor. `Code.re` draws the chunks. `IncrementalCheck.check_drawn` compares against a whole draw.

For a layout notation, four decisions remain open.

1. **Form.** Which line starts would count as delimiters without a token?
2. **Mold.** How far would changing indentation revise member, expression and rule sorts?
3. **Grout.** Does a boundary fill an operator hole or leave it editable?
4. **Completion.** Which inferred ends are part of the program, and which can Format or another key move?

## 7. Decisions for the editor

1. **What moves in a gap?** Type `(  )`, Left twice. A hole following the caret needs a resting position on exit and a way to avoid moving the closing parenthesis. A diamond on the caret leaves text fixed but needs a separate indication of the hole away from the caret.
2. **What can be selected?** In `1+`, two stops around a virtual operand preserve Shift-Right replacement but give one text offset two positions. A single stop loses that range and needs another way to target just the operand.
3. **What owns a probe?** In `1+`, probe, `2`, Backspace, a slot identity must survive changes of neighbors. A token identity follows the numeral but requires a rule for the probe when the numeral disappears.
4. **Who owns a delimiter?** In `f@<a> >a` after deleting and retyping the first `>`, preserving the newly closed application changes the reading of the restored text. Reassigning by text can break an existing tile and move the target of a probe.
5. **When is a word committed?** In `let x = 1 i 2`, reading `i` as the start of `in` hides a possible variable. Keeping the variable leaves a broken definition until more keys arrive.
6. **What can types supply?** In §5's `f(1`, accepting a missing String argument requires another semantic check and a distinction between typed and inferred arguments. Supplying only `)` leaves a one-argument call to diagnose during entry.
7. **Is a line break syntax?** In `(1↵2`, treating the dedent as a close makes two spaces change grouping and constrains Format. A provisional close leaves the extent of the parentheses open to revision until an explicit delimiter arrives.
