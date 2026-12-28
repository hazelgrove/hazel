# When the text determines the program

Read against `origin/try/2888-with-2695` at `8f0af62508`. The reference here is the same characters entered one at a time from an empty expression editor unless another root is specified. A hole added by the editor is shown as □. Syntax errors and type errors need not mean a delimiter is missing. Core file references are relative to `src/haz3lcore`.

## A name vetoes a repair anywhere

Type `let (x = y) = 1 in with`. Delete the closing parenthesis first, then the opening one. The text is now `let x = y = 1 in with`.

* **Held** — `let (x = y) = 1 in with`. The second equals sign belongs to Let.
* **Fresh keys** — `let x = (y = 1) in with`. The first belongs to Let.
* **Inside finish** — read_finished takes the first one, and the settled candidate has the same molds as fresh typing. has_misplaced is false. **is_finished rejects the candidate**. Changing the last word to `2` in the initial program and doing the same deletions gets the fresh reading.

Even `with` alone is Tok at Exp, with no outstanding shards, and fails is_finished. I checked that MakeTerm gives `Var("with")`. It occurs later in `matched_arrow`, `matched_prod` and `matched_sum` (src/language/grammar/FormId.re:248–250), and opens no form. So is_alone rejects a standalone Tok of that spelling regardless of sort. The exemption for words that open somewhere covers `val` and `poly`, but misses words that only *continue* somewhere else. The test of whether a token is a stray must account for its legal uses at this place. A global spelling set cannot decide it.

## Reproduced failures

Each row starts from an empty editor. Type the first column, then make the edit. I compared token owners even when the text looked identical with holes hidden. Several examples come from `HITS.md` on `finish/2888-judge` (a4ec38afea). The tests here additionally inspect the decision inside the reader.

| Start | Edit and resulting text | Held | Fresh keys or intended edit |
|---|---|---|---|
| `{x let y=1}` | Delete or Backspace the `x`, giving `{ let y=1}` | Expression Let still waiting for `in` | ModLet, complete at `=`. A direct `finish` on the held zipper repairs it. |
| `let x = 1 i)n x` | Backspace the `)` to get `let x = 1 in x` | Separate `i` and `n`, Let still waiting | One `in` belonging to Let |
| `use 1 in 2` | Paste `pa` at the start, giving `pause 1 in 2` | `pa`, a missing operator, then Use | Pause owns `in` |
| `()` | Select only `)`, type `(`, giving `(())` | Two groups, inner one around □ | One group around the unit token `()` |
| Empty | Paste `{let a = 1 in 2}` | Let with `in` in braces | ModLet and an orphan `in`. The pasted expression is the useful reading here. Keys themselves disagree with it. |

The first failure distinguishes two questions. The spelling list did not change, but the sort at the start of the member did. `changes_delimiters` was false in both directions of deletion. The incremental `only_an_operand` shortcut in Segment.re:1770ff can finish remolding without reopening the following form. In the second case the window returned true. `read_finished` returned None because the newly adjacent letters were still separate tiles. For `pa` both held and fresh passed `is_finished`. In the brace paste the raw and settled candidate have ModLet and a singleton `in`, so the candidate fails `is_finished` and the complete pasted expression survives.

For the empty pair `go_request` put both pairs together and `finish` left them alone. The selection branch in Settle.go returns directly from around_selection, bypassing close_empty_pairs. Unselecting and calling finish again kept □. Calling close_empty_pairs then gave unit. A finished and stable structure can therefore still be wrong. Explicit hole syntax and a hole carrying a probe must not be erased by such a repair.

### Undo can restore the page and leave a deleted id behind

I repeated the first undo case from `HITS.md` §6 using `test/Test_Undo.re:8–55`. Type `[a`, move to Start, Delete forward one character, Undo. The page is physically identical to the one before Delete. Type `f` then `(`. On the second key the unmodified editor raises `Invalid_argument "List.init -1"`. In a separate process I changed only one thing, calling `Grout.cache_id(None)` immediately after Undo. The result was `f([a`.

Destruct.capture (zipper/action/Destruct.re:9–29) saves the deleted id for the next replacement hole. A deletion that needs no hole can leave that id in a module-level ref (tiles/Grout.re:33–57). History.Update.restore (src/web/app/History.re:41) replaces the page without touching the ref. The original tile is live again when mk_fits_shape reuses its id. A transfer scoped to the edit that deleted the tile would also avoid carrying an id across a page change. This failure precedes any guarantee about retaining ids in finish.

### Completion and identity

* Type `((a))`, put a manual probe on the outer group, select just `(a` at offsets [1,3), paste `(`. Both readings give `(())` and both outer delimiters survive. The original manual id was in Segment.ids through selection and absent after paste. The probe had no live target. No accepted repair or whole substitution was needed for this loss. A guarantee about ids in taken_apart alone cannot prevent it.
* Type `(abc`, put the caret between `a` and `b`, ApplyCompletion(All). The text is `(abc)`, but the caret is after `)` instead of between the same letters. Materialize.rezip uses a representative neighbor and a side, resets to Outer and jumps by id. It discards the inner offset. This is earlier than finish.
* Select all of `if a`, type `(` and press Tab via CompletionQuery.tab_action. The selection survives the wrap. The insertion replaces `if a`, leaving `(then )` instead of extending `(if a)` with `then`. The missing characters are already gone when the reader gets control.
* Type `case x |` and apply All. One `|=>` token at Any replaces the intended rule `| □ => □`. It passes both predicates because that combined token is not an owned delimiter. Applying All to `(` gives `()` instead of the virtual group around a hole. In both cases typing the resulting characters agrees with the editor. Comparing final text with fresh keys alone misses a change from the offered program.

## Where an edit escapes the whole reading

**Backspace can be a paste.** At the end of `"let x = 1 in x"`, Backspace removes both quotes and puts the code `let x = 1 in x` in their place. The old window sees one string. The new one sees just the last `x`. Neither sees a delimiter. I measured false from changes_delimiters here and for `"() a"`. Both locally assembled results agreed with fresh typing. This is a missed *trigger*.

* `Destruct.outer → unwrap_quote` calls `Settle.type_text`. This repeatedly inserts, settles and runs triggers. Its calls of `Settle.go` default to identity for reassociation. There is local remolding, sometimes including a rescan, but no `Reassociate.finish`.
* `Perform.settle` supplies `Some(was)` for Insert or local ByChar/BySmart deletion with no real selection. The action constructor gives no bound on how much code changed. `go_with` first tries the old repairs. It decides whether to call `finish` from the input **before** those repairs.
* `changes_delimiters` takes at most one word and eight tokens per side from each version and asks for membership of each (id, shard index, spelling) in three words and 24 tokens per side of the other. Secondary pieces end a word, grout is skipped, projectors cost a token but contribute no delimiter. It checks both directions. This is neither an ordered comparison nor a test of the region replaced. Increasing either constant cannot cover an arbitrary string. Backspace after a fold can expose arbitrarily much syntax too (`Triggers.destruct`).

### Which paths run the check

| Edit | Last opportunity to read the whole |
|---|---|
| Single key as above | The window sees the result of merging, `Insert.read_on`, local rescan, molding and `Settle.recut`. An adjacent split or join can be visible on either side. A run of touching symbols has no eight-token limit. |
| Selection replaced, wrapped, cut or deleted, token or line deletion, Put_down, Introduce, Reparse | No window. Cut uses Destruct. Dragging to select is Select/Resize in CodeEditable, with no text edit until a subsequent action. With an active selection `around_selection` puts the content back, settles, reassociates and retakes a range by counting non-grout pieces. Put_down disables merging. |
| Paste, including multiple lines and accepted parsed buffer resolved to Paste | Cached segment, fast parse, splice and character fallback converge on `go_thorough`, with no window. `settled` tells Segment which children can be reused. Thorough changes the old fallback guard. It is not a different whole reader. |
| Completion | Next parses chip text with protected holes. One and All splice CanonicalCompletion output through SpaceNormalize and Materialize.rezip. All also closes empty pairs. All three reach the no-window branch. CompletionQuery.tab_action chooses One for an opener, Next for an ordinary non-fusing insertion and Paste for the remaining chip text. |
| Projector action | Action.is_edit includes SetSyntax, SetIndicated and RemoveIndicated. They have no window. Model changes and focus do not enter. Automatic projection or probe expansion happens **after** reassociation. `Settle.trigger` settles the expansion without a callback. |
| Comment toggle | Single-line comment supplies the callback. Uncomment and multi-line retyping use `type_text` without it. Perform skips a second settle. |
| Assistant | A parsed suggestion released to the right gets an explicit callback. Structural actions skip the outer settle. CompositionGo.splice, destruct and projector revalidation use bare Settle.go, as do CompositionView.fold_terms and AgentToolCallHandler's direct projector changes. An inserted fragment may itself have been parsed, which says nothing about its new neighbors. |
| Undo and redo | History.Update.restore restores the page and focus. It neither replays the edit nor performs a new reading. Layout, pointer movement and ordinary selection also skip it. |

All callback paths are subject to the physical no-change guard in Settle.go. A displayed suggestion is excluded by `clear_buffer`.

**Simplest safe trigger.** At each committed code change, after token boundaries and any trigger expansion are known, unconditionally try the whole reading. Include internal callers which inspect statics before returning to Perform. Reuse the common settle path with a distinction between an intermediate operation and a commit. Avoid recursively finishing the reader's own internal steps. An optimization needs a proof that the whole affected token stream and its entry context are unchanged. Even an exact diff restricted to multi-form delimiter spellings misses changes of sort. Rebuilding from stale token boundaries is a separate problem.

I tried forcing finish on every go_with in 43 selected histories. Backspacing the `x` in `{ x let a=1}` now gave ModLet. The two tiles left by deleting `)` in `i)n` stayed separate. This experiment leaves the callers with no callback untouched.

An unconditional read conflicts with the zero-search letter/digit budgets in `test/evaluator/Test_PerfBudgets.re:965–1019`. One cheap exemption worth proving is replacement *inside* one ordinary operand by another of the same lexical and molding class, with both boundaries, neighbors, ownership, projector state and effective sort unchanged. In particular, adding or removing an entire operand is different. Measuring only the presence of a delimiter in the changed characters will miss that.

## What is being read

There are three separate comparisons. `Settle.merging` can change the tokens. `Reassociate.read_finished` groups the tokens it receives. `Segment.settle_reading` chooses molds and may take forms apart again. A parser for a file, a fast paste and physical keys can also start with different tokens. For this question I use physical keys as the reference even when a file parser accepts the text.

1. `taken_apart` walks the effective shards with their intervening children. It keeps shard zero on its old id. Each later shard becomes a separately classified token with a fresh id. It copies singleton tiles, secondary pieces (including comments), grout and projectors. It never looks inside projector syntax, splits a token, joins two letters or collapses an empty pair.
2. `read_finished` pushes a form's remaining shards and the place outside it. The top form's **next** delimiter wins. If a later one is found out of turn and cannot start something else, the attempt fails. Otherwise it opens what `Form.Expansion.typed` says, or makes a singleton. It returns None if anything still waits at EOF. It does not synthesize partners. Compare Insert.insert_shard and Zipper.find_missing_shard, which can reach past a missing delimiter to attach an unambiguous later one during editing. Segment.rescan can match any missing shard on top. Those differences are intentional for unfinished text.
3. The shared table is important. `test` can start a test or continue `hint`. `poly`, `abs`, `rec` depend on type position, and `typfun` opens at expression sort. `typ` itself is not the spelling of a multi-token opener. `val` and `matched_sum` can be derivation words or names. `|` opens a rule under a case even after a type ascription. Case state is inherited through nested children. The local sort, parent sort and Exp fallback, and the special rule for a derivation type variable, are in Form.re:762–818. Braces have the same label in expression and type positions, but different children (Mod and Sig). ModLet ends at `=`, Let at `in`, SigLet at `let`. Subst and Glb have expansion Non. The typing generator explicitly excludes them as keyboard forms (Test_TypingOrder.re:99–118).
4. Matching labels reuse the old tile **including its sort**. `place_inside` and `next_sort` use that mold before anything is remolded. A projector is passed without advancing the place. `same_forms` compares recursively only tile ids, labels, shard indices and children. It ignores sort, family for equal labels, gaps, comments and projectors. Equality skips the candidate entirely. It is an optimization assuming the preceding local pass was enough. It does not establish equality of terms.
5. A different candidate passes through `Segment.settle(~was=[])`. Here empty history means loaded code. `opens_as_typed` can retain a complete expression as a module member. `read_tokens` knows about enclosing cases, item boundaries and what the earlier pieces are waiting for. On a change it splits orphan shards, rescans, reassembles and continues past the first token reconsidered. During incremental settling there are additional shortcuts for known children, unchanged prefixes, an operand alone and previously settled pasted children.
6. `is_finished` requires every tile to have as many shards as its label, recursively, and rejects Tok/TokInfix words owned by a multi-token form unless leading somewhere. It ignores holes and projectors. `has_misplaced` looks for an owned singleton of sort Any, even a compound operator. That veto applies **only if the old code fails is_finished**. The gate is asymmetric. It does not reject every Any operator and does not ask whether a program runs.

### Checks on the gate and the form table

* Cut the `x` from `{ x let a=1} -> y`. Fresh keys and the settled candidate give ModLet. The editor keeps the incomplete expression Let. The candidate passes is_finished but has a misplaced `->` at Any and the old code fails is_finished. Cutting the same character without ` -> y` gives ModLet. In `let (x=y)=1 in fun x : Int -> Int -> x`, removing `)` then `(` switches which `=` belongs to Let despite a misplaced second arrow, since both pass is_finished. These are gate tests with an ill-placed operator. I did not establish a well-formed use of an Any operator rejected by this guard.
* Pasting `typ` before `fun x -> 1` left separate `typ` and `fun` with a missing operator. Fresh `typfun x -> 1` has one opener and a type-pattern binder. Backspacing the space in `let x = 1 i n x` did join the letters. Pasting a line containing `let a = 1 in` between newlines after the `in` of `let x = 1 in x` made two complete Lets.
* I checked `hint (test a end) test b end` after deleting the two parentheses. The first test moved to the hint and the second stood alone as in fresh typing, though the automatic hole was on the other side of a space. The controls `poly`, `1 : poly t -> t`, `let typ = 0 in typ`, `typfun t -> 1`, `of_alfa_exp val a end end`, `case a | b => c end`, `1 : {let x : Int}` and `{let x=1}` kept the expected owners. `#let x = 1 in x#` exposed no tiles until uncomment. `(?)`, `1 + ??` and `(¿)` retained their written tokens.
* As a check across forms I took Test_TypingOrder.forms for each of its nine roots, deduplicated templates per root and filled each slot with the first existing leaf of its kind. All 290 entries preserved their spelling and passed is_finished. Reading their tiles back returned Some with same_forms true and finish did not replace them. This exercises simple forms in place. It does not cover every nesting, change of context, or keyboard-inaccessible form.

## What survives settling

**The output of finish is not necessarily what is held.** Type `let (x=y)=1 in ()`. Select the final `)`, type `(`, unselect, then delete `)` and `(` around `x=y` in that order. The wrap leaves the two pairs and a hole. On the last deletion the old repairs did nothing. Finish changed the owner of `=` and returned `let x=y=1 in ((□))`. The editor held `let x=y=1 in (())`, with one unit token inside the group, as fresh keys give. The caret stayed before `x`.

* Inside finish, `Relatives.tokens_before` counts shards, secondary pieces, projectors and gaps. `Segment.split_tokens` splits at the same count before regrouting. `Relatives.reassemble` reconstructs ancestors across the cut. `Zipper.settle` runs incremental settling, can free stranded shards and settle again, protects probe groups, regrouts with probed holes protected and keeps an inner caret inside its token. A count of pieces can change when the same characters are tokenized differently.
* Outside finish, with no selection, Settle.go calls close_empty_pairs and Zipper.settle again **only when reassociation returned a physically different zipper**. This changed the group in the example. Then there can still be a trigger and local formatting. An active selection takes the other branch. Merely rerunning Settle.go with the same zipper as `was` would exercise its no-change guard.
* I called finish directly a second time on each of 16 replacing calls in the final 73 history replays, including repetitions. It returned the identical zipper each time. I saw no change in character offset across these calls. This tests idempotence of finish on that sample. It proves neither general idempotence nor correctness of a fixed point. In the skipped brace example an unconditional second attempt *does* change what the editor holds.

**Ids and folds.** In the two-deletion Let example with body `2`, a manual on Let and one on the literal `1` each stayed live in separate runs. A manual on the label's first `=` did not, since that operator ceased to exist. In `let (x=y)=1 in b`, fold just `b`, unselect, then do the two deletions. Both the projector id and the id of `b` survived. Backspace after it exposed the same `b`. A fold always acts as an operand outside, so treating its hidden syntax as ordinary text can itself change the program. ProjectorPerform.migrate_refractor and Triggers.destruct move manual targets on projection changes.

Backspace on a fold of all of `let x=1 in x` gave the original program but changes_delimiters was false despite all three delimiters reappearing. In the dead-probe paste above FastParse refused because of missing shards. The outer id was already different **on entry** to go_with after character fallback and local settling. Tracking only the id on return from finish would miss this.

## The proposed bound fails, even with nothing waiting

1. Type `let (x=y)=1 in (b)`. Insert `[` immediately before `b`.
2. Delete the `)` after `y`, then the `(` before `x`. At `let x=y=1 in ([b)` the unfinished bracket prevents a whole reading. The second `=` still belongs to Let.
3. Backspace over `[`. The smallest enclosing pair is now `(b)`. Read it alone at Exp. It is complete and ends at the same `)`. There is no pending delimiter of Let after `in`.

Replacing only the pair leaves **`let (x=y)=1 in (b)`**. The actual whole pass and fresh typing give **`let x=(y=1) in (b)`**. I observed the second `=` still on Let at entry to finish on this last key, the first on return, and the caret at offset 14 in both. The same happens on completing an `else` inside `(if a then b)` after the two earlier deletions.

A local stopping rule would additionally need to know that no unresolved earlier edit is being held elsewhere. Even for the local read, a waiting stack matters. Paste `test c end ` just before the `test` in `hint a test b end`. Alone it is Test. In the whole, the same `test` and `end` complete HintedTest, and the original `test b end` becomes a separate Test. Matching the last delimiter alone does not certify ownership.

## Which older repairs still change an unfinished program

I replayed the same keys with individual branches disabled in a temporary build. The unmatched `[` below is deliberate. It makes the whole candidate fail even when the interesting part has all its delimiters.

The two searches have different limits. go_request can retry with all remaining ancestors after an incomplete first candidate (Reassociate.re:603–623). flatten_and_repair tries the siblings, then one more generation each time up to 32, stopping at the first accepted depth (:666–708). Thorough changes when the latter starts. It does not remove its limit.

* **Acceptance matters.** Type `(a)`, insert `(` before `a`. Normally the first opener keeps the only closer and the second waits. Accepting every constructed candidate gives the closer to the second opener and leaves the first waiting. Both have one complete group. Counting complete forms alone misses this. This is the intent of the nested-parens case at Test_Reassociate.re:315. Also, `should_accept_repair` (Reassociate.re:472) checks preserved ids only on a tie, and ids do not identify the old partners.
* **Request matters even with fallback enabled.** Type `[let a = 1 in a`, insert `let b = ` before `1`, then append ` in c`. With go_request the first `in` closes the inner Let and the second closes the outer. Without it the first closes the outer, the inner waits and the last `in` is a singleton. The normal fallback looks for a multi-token tile missing a left shard. A bare `in` fails that test. Removing just the initial `[` lets the whole pass do this job.
* **The paste fallback has an independent effect.** Type the two lines below. Insert `let b = ` before `1`, go to the end, toggle the comment off, then paste `x ` at the very start.

      [let a = 1 in a
      # in c#

  Immediately after uncomment, the first `in` still closes the outer Let and the second is loose. After paste the caret is before both. No left-facing request is visible on the right. I observed go_request return its input, flatten_and_repair accept, and finish do nothing. The two Lets now own their respective delimiters as in the previous example. With the ordinary guard substituted for thorough they stay wrong. Removing both repairs produced that same wrong result. This distinguishes the extra guard from the unconditional whole attempt.
* **A literal reading of hysteresis fails.** Type `[(a)`, insert `(` before `a`, then type `)` at the end. The old outer id survives but changes partner to the **last** closer, and the new inner opener gets the old closer. The program is still unfinished. With only finish the first opener keeps the first closer and the second opener and closer are loose. The request repair accepted the gain from one to two complete groups. Decide whether hysteresis means retaining the exact partners until the *document* finishes or allowing such locally completed nests. The current score implements the latter in this example.

These are reasons to preserve the effects if preserving current behavior on unfinished input. They do not justify a second interpretation of a finished program. A direct successful whole reading can bypass the older search if it starts on the correct tokens, with its ids and caret retained. A failed or skipped reading cannot justify that shortcut.

### What I could remove

I tried three small deletions together. Remove the body of `shard_pieces` and use `Tile.shard_of` followed by `Tile.to_piece` for each index (Tile.re:168 already does exactly this). Drop the shard list from each value of `fresh_map`. Its sole lookup in repair_fresh_ids discards that field and instead checks actual shard order in the candidate. Remove the two structural list comparisons in `request_changed`. Today consume_tokens_in_order returns the very same list or a strictly shorter suffix, so physical equality on each of the two fields suffices. If that contract is undesirable, return an explicit consumption flag.

On the original and trimmed versions I ran the 29 existing `Editing.*Reassociate` tests, including the displaced closer and nested Let cases, plus the same 73 history replays. The existing tests passed on both and I saw no final token-owner difference. This does not license deleting the repair paths. Turning off `explode_incomplete` alone also made no difference on 43 targeted replays, but Siblings.rescan only calls Segment.presplit_orphans at the top level. Recursive splitting inside incomplete children and the no-conversion fallback differ. I would keep it pending a stronger test.

## The revised bound — every locally finished form kept current

This would fix the distant bracket example. Let ends at `in`. On deleting the parentheses around `x=y` the Let prefix can be reread immediately, even with an unmatched `[` in the body. **It still fails to justify treating every finished child as one piece.** The entry conditions can change, and even a successful read can change the end of the enclosing form.

### (a) Finished alone and finished in place

Paste `test c end ` just before `test` in `hint a test b end`. I recorded these owners on the two sides of finish. The vertical bars here separate tiles.

    before paste     HintedTest(hint a test b end)
    entering finish  HintedTest(hint a [Test(test c end)] test b end)
    fresh and held   HintedTest(hint a test c end) | Test(test b end)

The old Hint had all its delimiters before and after paste, with the very same id and partners. There was no loose delimiter inside it. Neither older repair changed it. No previously unfinished ancestor became finished. If the new Test is the chosen unit, rereading it alone misses the change. If “around” strictly excludes the insertion itself, choosing the old Hint works **provided** the reader can break into the new Test and emit a sibling beyond the new end of Hint. Reading the old span as a single form ending at its old last delimiter fails. Defining “finished” to include already having the right partners would require answering the question before picking the region.

The change also occurs with an explicit separator and no missing operator. Paste `test c end; ` in the same spot. Both the editor and fresh keys give `hint a test c end; test b end`, two tiles separated by a semicolon.

Local and parent sort alone cannot distinguish the two uses of `test`. Both are at Exp. Reassociate.read_finished:830 first checks the next awaited delimiter. Segment.read_tokens:1591 already has the same concern in is_waited_for. A reusable result needs unchanged token boundaries and an equivalent entry state, including pending delimiters. It also needs to leave the surrounding reader at the right place.

Three other entry conditions changed the result in the tests.

* Paste `1 : ` before `poly t -> t`. At Exp the name and arrow are separate. Now `poly` owns the arrow and `t` is a type pattern. Similarly `{let x : Int}` alone has a ModLet waiting for `=`. In `1 : {let x : Int}` the same braces contain a complete signature member.
* Delete the `e` of `case` in `case a | b => c end`. The editor keeps the `|` and `=>` together as Rule at Any. Fresh `cas a | b => c end` and isolated `| b => c` have separate tokens and `b` at Exp. Reinsert the `e` in freshly typed `cas a | b => c end` and Rule returns with `b` at Pat. Even in `case a | b => c : Int | d => e end` the second bar opens Rule. Form.Expansion.typed uses in_case across the ascription. Retaining a Rule while the case is unfinished is reasonable hysteresis, but counting its shards cannot establish that it reads the same in place.
* Paste `typ` against the left edge of `fun x -> 1`. The whole new token in fresh text is `typfun`. The editor keeps the old Fun and a separate `typ`. A complete form can lose even its first token to the preceding word.

### (b) Even a previously finished child can come apart

Type `hint (test a end) test b end`, delete `)` then `(`. The child Test has the **same id, opener and closer** initially, after the first deletion, and on entry to finish after the second. In this case the outer form really did become finished under the revised definition. Choosing it is right. Skipping its complete child would still leave the first `test a end` intact. Fresh keys and finish give `hint □ test a end` followed by `test b end`. The first `test` is the middle of Hint and its `end` closes Hint. No edit touched the child. Only what was waiting outside it changed.

An even shorter check starts with `test b end`. Paste `hint a ` at the very start. The old Test both opens and closes in the unchanged suffix, yet now both tokens belong to Hint. I also got this with one key by inserting `t` after `hin` in `hin a test b end`. For an ordinary closer, paste `b)(` just after the opener of `(a)`. Both held and fresh give `(b)(a)`. The first opener keeps its id but takes the inserted closer, and the pasted opener takes the old closer outside the paste.

### (c) Where a form ends

At the top there is a segment. There need be no enclosing tile. A Let tile has children between `let`, `=` and `in`. The body after `in` is outside it. A ModLet ends even earlier at `=`. A semicolon is itself a tile. The nearest existing boundary rule is Segment.ends_item (:1526), with Tile.is_definition_form (:77), and the use of sort_after, waiting_after and stops at Segment.re:1941–1977. It uses a complete definition prefix or semicolon and looks for a matching old boundary with no form still open across it. It does not make every separator a safe stopping point.

In `let a=1 in a; let b=2 in b` type `x` after the first body `a`. Both readings have `ax` between the first Let tile and the semicolon, inside neither. Both Lets keep their ids. I found the separator at Exp in `1;2`, Mod in `{1;2}`, Sig in `1 : {let x : Int;let y : Int}`.

**A change can cross the semicolon.** Type `{x let y=1;let z=2}` and Backspace over the `x`. The held `{ let y=1;let z=2}` has **two** expression Lets waiting for `in`, with `;` at Exp. Fresh keys give two ModLets, both complete at `=`, with `;` at Mod. Even the second member needs reconsideration here. No delimiter spelling changed. A restriction to edits of those spellings alone loses this case before it can ask which form became complete.

Use the root segment as the fallback for edits between forms and the child segment at its actual sort inside braces. To shorten a read one would need to establish that the remaining suffix starts with the same lexical boundary, sort, case context and obligations. Until that is established the suffix can include more members. Treating the program as an enclosing form expresses the desired result at the root. It does not prove that the proposed choice of smaller reads maintains it.

### (d) Can the old searches go under this rule?

* In `(a)` insert `(` before `a`. The old pair now has an unfinished opener inside. Holding its partner agrees with the tie decision. But the substring `(a)` starting at the **second** opener reads complete in isolation. Taking *any* complete substring would steal the closer. The distinction between held forms and substrings matters.
* In `[let a = let b = 1 in a` obtained above, append ` in c`. With the request search disabled the old outer Let still ends at the first `in`, the inner still waits, and the new `in` is loose **outside** the old span. No held Let became complete. The surrounding bracket remains unfinished. The text from the first Let through the new `in` does read complete and gives the desired two Lets. Finding that new extent across an old partner is exactly the work still required. The second `)` appended to `[((a)` is the same issue.
* Uncommenting the line with ` in c` needs that same discovery at uncomment time. The later paste of `x ` before `[` neither changes a delimiter nor completes a form there. The revised rule could avoid the later thorough rescue only if every route, including uncomment, had already established the invariant.

So the desired local readings can explain these results once the right extent is known. The rule over already held forms does not find that extent. Searching for freshly complete spans instead must also settle the competing claims on the one closer in `((a)`. I would keep the older behavior until a replacement passes both sides of this test.

## Repeating these checks

I used temporary tests in `test/Test_Reassociate.re`. The relevant path is Perform.re:845 → Settle.re:257–388 → Reassociate.re:971 and :886 → Segment.re:1711 and Zipper.re:194. I recorded the input to go_with, the results of request and fallback, the decision to read, the return from finish and the final zipper. I also called read_finished on taken_apart, then Segment.settle with empty history, so a failed gate could be distinguished from a failed read. For the window I inspected the two inputs to changes_delimiters before repair.

* I used `test/Test_Editing.re:46–105` for Insert actions and fresh typing at Exp. Its perform requires a successful edit and reconstructs the semantic term after each action. `test/Reading.re:35` already records the tiles, words, shards and sorts at each position. Two tokens with the same tile id within one reading have the same owner. Across histories compare the owner positions. Across an edit also check actual surviving ids.
* I reused the forms, movement, offset, selection and projector-enabled actions from `test/Test_TypingOrder.re:154,276–357,849`. Its perform_at can return the input on error, so I checked the sample spelling and verified that a fold really appeared and what was in it. The ordinary Test_Editing settings disable projectors. The temporary command interpreter extended what steps_from at :1029 can express with calls to finish, close_empty_pairs and the two older searches on an intermediate zipper. There is no new generator.
* I would extend edit_reads_whole (:1302) with these short histories. Its reference is Parser.to_segment (:457). against_whole normalizes hole placement and ids, and some disputes can pass under Misreadings.all after the owner check. The four exceptions explicitly cover empty pairs, meeting words, module items and loose delimiters. Reading.is_loose (:191) also counts standalone delimiter spellings such as `with`. A loose token elsewhere does not excuse every dispute. Test the name in a distant body and change the binder twice. A one-step edit of a complete example misses the history in the proposed bound, too.

### Properties I would test

* **Fresh reading.** When direct fresh keys give a finished program, the committed result agrees on text, token boundaries, owners, holes, sorts and term. Establish the expected completeness independently of is_finished, especially for legal names. Check the decision to read separately even when the two answers agree.
* **Stability.** Call finish again directly on its output and check identity. The existing unsettled check (:1119) tests molding and grout.
* **Survival.** Track both ends of each unchanged form, its id and attached probes through the entire edit. must_preserve_probes (:1669) excludes paste. For a surviving word check the caret against the letters on either side. For unfinished code check the actual partner positions.
* **Completion.** Compare the offered program with its materialization before comparing to fresh keys.
* **Undo.** Compare the next edits on a restored page with the same edits on the original page in a clean process.

### Checks and limits

The last check of the revised bound used 15 edit histories and 11 standalone readings on unmodified editor code. I removed all temporary tests, instrumentation and trial deletions. This survey adds zero seconds to the quick suite. I read the dispatch paths for the assistant and drag actions without running their browser interfaces. I did no random search or exhaustive enumeration of histories.

On the base sources `dune build @check`, `make fmt`, `make ci-check` and `make ci-test-quick` passed. The four quick shards ran 10,311 tests and skipped 20. `make ci-test-perf` failed two of 29 tests, also recorded in `finish/2888-judge` at `f86977d6b4`. Deleting a delimiter in 900 lines searched 6,325 pieces against 929. A string broken by a linebreak in 20 lines remolded 86 tiles against 56.
