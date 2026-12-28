# Reading, completing and settling by definition

## What the maintainer would otherwise miss

* **#3547** Both cache mistakes survived 1,500 five-edit sessions at seed 42. At Mod, read `(1`, then add a new line with `1`. Forgetting the next member loses the missing semicolon. Indenting just the first line of `1; (1\n  1` can leave the closer on the wrong line when the cache ignores indentation. Give the same pieces different surroundings.
* **#3607** Drop the information connecting a comma back to the list in `let f = let x = 1 in [x,2]; f`. All tested random walks and large shapes missed it at 42, 1 and 7. The new case catches the wrong term data immediately.

* **#3547 affected by #3559** The assertion that unchanged top-level pieces are kept ran **zero times in 96 comparisons**. Even both definitions of `let a = 1 in let b = 2 in a+b` are excused. The revived test fails. In `(1\n1; 1` the last space and digit are rebuilt despite unchanged values and IDs.
* **#3547** A green comparison after a key can leave Tab pointing at the wrong tile. In `let a = (1; let b = (2` both missing characters are `)`. Comparing their text and side cannot tell which one goes where. Check the actual chip records against the whole pass. The exemption for supplied semicolon records hid no mismatches in 1,451 affected comparisons. Remove it. The test accepted 23 differences in completed text.
* **#3548** “Loaded” bypasses the slide loader and “typed” already cuts the text into pieces. **All 3 quick cases and 541 of 1,500 full cases passed without comparing anything.** Make a real load compete with settling all the text at every key, also for `let a =\nlet b = 2`. A separate test counts names but would accept `let a = 2; let b = 1` instead of `let a = 1; let b = 2`.
* **#3607** A long table gets one random row per shape. An edit in a local definition that also contains a list, missing separator or projector needs its own coverage. A second normalization of both results cannot show that the edit itself was settled. Even the direct check forgets the identity of old holes.
* **#3585** “Cut” means at least two outer pieces. A cut inside an open form can be restored before anybody counts it. A broken cutter that stops cutting can remove its own hardest inputs from the test. Count actual cuts and check the rejected texts too.
* **#3548, #3585** Enter `a | b => c end`, then put `case ` in front. A history-dependent owner for a delimiter can excuse a different error anywhere in this program. Check the rest even when a token has a legitimate choice of owner. Do the same for unfinished text in the printing tests.

## What would convince me

After any edit Hazel should already be settled, complete at the same places and read with the same terms, identities and records as a fresh whole pass, and loading or pasting the text should give the program obtained by typing it.

I would ask for five comparisons. First compare the edited pieces directly with a whole mold and hole pass. Then compare incremental and uncached whole parses on those same pieces, including all maps and ordered projectors. Independently compare completion on the uncompleted input, including what was supplied, where the user sees it and what applying it does. Compare actual loading, paste and uncut typing on text, including rejected fast parses. Finally give both algorithms an outside judge for boundaries, for instance known named members with their bodies, or a projection evaluated before and after removing a separator. Two readers can agree that the next definition is part of the previous one.

### How I counted

I read the joined tree at `198fbce968` against `f3b6806d21`. The first-parent merges for #3547, #3548 and #3607 are `3c87cffda6`, `b24565fa58` and `2043f58562`. #3585 occurs within the history (`3e5179aa19`). I assign shared and older laws to the promise that needs them. This is a survey of reading, including the fixed point in Typing Order. I leave drawing and the other subjects to their readers.

I ran the named groups with seed 42 and temporary counters in the tests. The counts below are for the full-sized property alone, excluding its small quick counterpart. I count a refused action separately from a lost comparison. The same state can be checked twice. QCheck may replace a rejected draw, up to ten attempts per requested case in QuickAndSlow. I did not run the whole full suite or chase the other jobs' failures at 1 and 7. The all-green 14,242 at 42 is from the brief.

## #3547 — completion and division

**Read.** The main comparison goes through two completion paths and then the same un-memoized term builder and syntactic equality. It does not compare the completed segments directly. It sorts provenance by tile, excluding added semicolons. The alternate warm/cold comparison changes every ID by a new salt at every key. It compares printed holes, original shard indices, prefix counts, side and delimiter text. It loses token ownership, the prefix itself, chip anchors, typed lengths, leading and trailing holes and shard references. It also cannot see a mistake shared by two cold runs. `under_fresh_ids` fails on projectors. No projector can occur in this generator.

`Broken` grows expressions to depth four, or one to three members with expressions of depth two or three. A nested module body there is fixed at `{ let c = 1 }`. Delimiters for deletion come only from marked tokens. A draw can ask twice for the same one or have none to remove. Actual deletion proceeds from the end backwards. Random editing chooses a row and a column then types a word or backspaces one to four times. There is no forward Delete, range replacement, probe, paste or undo in these sessions. One edit checks the whole pass. Five edits check only the cold item path. In particular, open two forms at different sites and the second key need never face the whole pass.

**Tried.** ItemSpans reports 44 shape programs / 60 levels / 136 spans, 19 unfinished / 20 / 39, 79 corpus / 135 / 1,285. Read versus Written compares 123 finished programs at 195 levels, skips 0. The finished restriction is right here since the two divisions can differ on unfinished text. Random division checks both partitions, independent indentation and compatibility with cuts. It uses ItemSpans itself to discover levels and separators. A missing level or no spans on nonempty input can escape the loop. Require coverage of every piece and a level for each generated body. A missing semicolon has no written tile, so excluding gaps from the list of written separators is right if a separate check accounts for every missing one.

CompletionItems checks more fields than the random law on a fixed sample. It compares segment equivalence, top grout counts, all sorted records and sorted insertions derived from the whole result. I counted 96 parity checks and 125 insertion assertions, including recursive comparisons. The 45 nested “complete member keeps its pieces” assertions are distinct from the zero top-level “physically kept” assertions. The top-level filter asks that the item be complete, unreached by an open tile above it, and `remolded` return None. In #3547 that last condition tested for no mold change. #3548 still checked equality. #3559 removed that comparison. On this line any content gives Some, including content that would stay exactly the same. The filter is unjustified. Test retention on wholly complete programs without consulting the operation under test, and on unaffected slices of broken ones. Sorting is defensible for keyed masks, too weak for any order observed by Tab. Its mega parity sample is one intact file and five fixed insertions. An insertion error in `type_after_item` silently leaves the old zipper. Require setup success.

**Tried.** All 2,000 deletion cases compared both typed and deleted states (4,000 checks). They removed zero, one, two or three tokens in 83, 621, 1,127 and 169 cases. The same generator in ItemSpans compared all 1,500 cases, with 62, 468, 840 and 130 respectively. No removal in just over 4% is fine as a control, not evidence about deletion.

All 3,000 one-edit cases compared 9,727 keys (7,230 insertions, 2,497 backspaces, 111 physically unchanged zippers). All 1,500 five-edit cases compared 24,140 keys (18,005 insertions, 6,135 backspaces, 175 physically unchanged). Zero forward Delete. Neither `Assert_failure` nor `Invalid_argument` ended a session at this seed. Both exceptions are unjustified. A thrown key skips all later keys, even when a newly introduced editor crash is the cause. Remove both catches and report the history. A refused action returning the old state is a different outcome.

The comment allows “on which side of a space or line break a restored word goes”. I counted 11 different prints in 4,000 deletion checks, 12 in 9,727 one-edit checks and zero in the 3,000 member checks. I have not classified all 23. The law permits any textual difference that keeps its term and selected records. A harmless fresh grout ID is justified. A chip on another line is not. Compare actual anchor, side, delimiter and hole data independently. The `is_added_semi` filter affected 10, 127 and 1,314 comparisons respectively. Removing it would have rejected **zero** at this seed. It could hide a lost, doubled or wrongly attributed mark, which lets an unwritten semicolon print as written. Remove it. If IDs really must differ, match supplied tiles by position and check each record.

## #3548 — members and loading

**Read.** The generated members have two to five names, a closed outer module or a module root, and six choices of value, all let bindings. The unfinished choice removes marked closers, not the head or equals. The oracle looks into the first nested module and returns just binder names, with one common value for all non-variable bindings. Compare the expected declaration kind, name **and value** for every unaffected sibling, also after pasting. ReadBack's missing-semicolon test checks whole definitions but types neither side by individual edits. Both are reads through persistence. It covers two to five items, including aliases, nested modules and missing operators, one missing separator and two gaps.

The format comparison removes every semicolon and strips trailing space on both sides. This is reasonable for measuring indentation only. A dropped written separator or a new one elsewhere would also disappear. Assert preservation of written tokens separately. A single random choice at each level marks all its separators or none. Require at least one removal and mix choices within a level.

**Tried.** The member law checks names and completion on both entries in all 1,500 cases. 27 (1.8%) remove nothing. The loading law compares only 959/1,500. Fast rejection skips 541 (36.1%) and **3/3 quick**. Not justified. The fallback is precisely where the piece reader matters. Compare the real loader with the independent typer. The separate `ModuleCompletion.entered_alike` does exercise paste on fixed examples. Format compares 1,500 pairs, but 504 (33.6%) remove nothing, leaving 996 useful contrasts. One of four quick cases also removes nothing.

### Exceptions in Typing Order used as evidence for #3548 and #3585

**Tried at 42.** Any Order uses Exp trees of size 0–5, two or three pieces entered by typing or paste, then a Backspace and retype. Of 2,000 entries 1,933 (96.65%) agree. Of those, 69 have no character there to retype, leaving 1,864 retypes checked. The first mismatch decides the case. The four `in_segment` predicates ignore even the token named by the mismatch and ask about the original tree and history. The following counts are first matching excuses. The fixed examples illustrate the rules, not necessarily the random cases.

| Exception as written | Excused | User verdict and test verdict |
|---|---:|---|
| a literal entered as separate tokens | 14 | In `1.2` entered right half first, two tokens instead of one is wrong for a reload. Too wide. Admit only a specific split at the actual edit and check the rest, then repair joining at the seam. Applies also to empty brackets, braces and parentheses. |
| chosen when typed (2888/F18) | 43 | `case a \| b => c end` entered body first. Preserving a deliberate pairing while editing is tolerable. A settled program silently changing on reload is wrong. Too wide. Reconsider dependent tokens on inserting a parent and require equality outside those tokens. |
| a delimiter taken by another form | 9 | A nested `test test a end end` can keep a previously closed pair. Tolerable while incomplete. Too wide. Identify the two actual owners and compare every other shard, sort and token. |
| a delimiter taken when one is deleted | 0 | `f @< Int > > a` can give the second sign to the application. Tolerable between keys. Not justified after retyping. Restore the pairing or show the ambiguity to the user. Keep the fixed example. |
| the start of a keyword before a whole form | 1 | `typ` before `fun t -> 1` keeps the function. Wrong when the result displays `typfun` yet reloads differently. Repair by retokenizing the joined word or keeping a visible separator. |

Changed Words checks the return trip on all 3,000. On the outward trip 508 leading words get only the narrower leftover-delimiter check. Another 248 differences pass because `delimiter_taken_for_change` sees a same-spelled token with different shards, or one of a few sort changes in a qualifying context. That leaves 2,244 ordinary outward agreements. A wrong bracket can legitimately change ownership in `((1])`, but ignoring the remaining tokens is too wide. Check precisely the affected chain in both directions. The later `delimiter_taken_for_word` excuse (a surrounding form and another like delimiter further on, as in `f @< rec t -> a -> a >`) excused 0. Too wide for the same reason. A tree without a candidate is redrawn internally. I did not count those proposals.

All 6,000 “leave no stale molds or holes” cases face the fixed point. 992 are action walks and 5,008 are individual edits including three moves away. The latter make 23,289 observations, of which just 7,906 (34.0%) reach the additional comparison with the text read whole. These are observations, including repeated states. First reasons for exclusion follow.

| Gate | Lost | Judgment |
|---|---:|---|
| new reading unfinished | 10,187 | Too wide. Completion should give a comparison for unaffected items. |
| original reading unfinished | 841 | Too wide even if the edit finished it. Compare newly closed forms. |
| different token lists | 290 | Not justified as a blanket pass. A lost token is precisely a fault. Model permitted joins and splits at the caret. |
| FastParse.as_typed declines | 56 | Not justified. The whole typer exists. |
| `may` | 4,009 | Too wide. A single rule marker, type application, `rec` or `poly` anywhere is sufficient. Depending on edit, so are `=`, `in`, repeated keywords or an adjacent open form. Compare unrelated pieces and require a specific owner change. |
| special incomplete `hint`, copied `~`, copied `with` | 0 each | Tolerable local choices. Too wide as a first-difference exemption. Compare through the next delimiter and the tail. |

The helper returned its input on 6,188 action errors in this law, including moves. Those are not 6,188 discarded tests. A refused key is tolerable at a boundary. Assert that targeted setup, especially selecting, folding or accepting a suggestion, happened. An unavailable fold and an inner-token suggestion can also return an unchanged state. These subpaths were not counted separately. No edit exception removes the mold and hole checks above.

### Reading the print again — #3548 and #3607

**Tried.** ReadBack checks 150/150 missing separators. Of 200 mistyped inputs all were read and checked by statics. Only 110 got the full inline stability, term and typed-text checks. First reasons follow. The text safeguard itself looks for a subsequence after removing whitespace, parentheses, hole markers and `?`. Extra text can pass. Looking through printed holes on both sides also cannot tell if both lost the same token.

| Exception | Count | Verdict and repair |
|---|---:|---|
| `is_incomplete` | 89 | Tolerable for a first inline print to move a layout-dependent closer. Too wide to drop stability and text survival. The multiline fallback checks term agreement for 88, and excuses one layout difference. Require preservation of finished neighbors on both prints. |
| `has_stray_keyword` | 1 | A keyword like a spare `in` may reattach. Too wide to accept any readable reprint. Check the prefix, suffix and the literal spare token. |
| `paren_after_hole_piece` | 0 | A hole followed by parentheses can turn into application. Wrong if meaning changes. Repair grouping in the printer, then remove. |
| `has_split_piece` | 0 | A piece split between holes may regroup. Losing a piece is wrong. Compare the ordered pieces through the split and repair separation. |
| `depends_on_layout` on either reading | 1 of 89 | Too wide. Flattening newlines changing either meaning, including ending a string, does not explain the observed difference. Preserve layout where it matters or check the change is confined to the exact boundary. |
| second reprint incomplete, stray or paren | 0 each | No instability needed an excuse. Compare directly and keep specific failing examples under #2856. |

Elaboration rejects 49/249 before comparison for static errors (19.7%). Justified for an elaboration law if invalid input has its own reader law. All 200 accepted prints face editor, whole and incremental comparisons. Menhir and FastParse each decline 5/200. Menhir only gets to decline quotations. This is defensible for a syntax outside its language. A rate ceiling of 15% for FastParse still permits losing an entire form. Pin the expected language per form. The fixed seed does not establish agreement at other seeds.

Round-Trip checks 100/100 edited definitions (Exp only, first or last replacement, optionally keeping ID), 40/40 final states from 10–60 simple actions (43 refused actions), and 36/36 unfinished grouping cases. The separate One Form walks check structure after edits on 300/300 per root (252/253 refused actions). A readable single piece need not mean the same thing. Round-trip equality deliberately forgets grout and mold sorts. This is right only as a print law alongside a direct settlement check.

* In label fuzz 273/800 (34.1%) return success simply because **some** tile lacks shard zero. 527 get the label check, which can itself have no label to inspect. 755 sessions changed the segment. A call and label can genuinely disagree after `1 : ?)(e.b)`. Excusing a second label elsewhere is too wide. Locate the conflicting parent and continue comparing the rest.
* Printed Programs compared 150/152. First rejected for unfinished tiles 0, implied operands 2, type-level module body 0, expression ascription with a labeled type tuple 0. The last two tests search recursively. An explicit hole replacing an implicit one is tolerable for display. Normalize just that operand and retain the other comparisons. Neither type exception justifies dropping a whole program. Repair grouping or compare the remaining items separately. The direct stray-piece fallback with more parentheses and holes viewed as text was not needed. It is too wide if another hole can change unnoticed.

## #3607 — incremental reading and settling

**Read.** `IncrementalCheck.whole` uses the un-memoized implementations. `records_agree` checks term, terms, term data, projector map and ordered projector list structurally, IDs included. In the syntax comparison the top term comes from `parsed` again. That repeats the first assertion. The editor supplies the maps. A missing optional cached semantic source passes without comparing it. This is tolerable as a cache miss, but gives no evidence of reuse. Both semantic reads use the same completion. A missing shard mask in both needs the independent completion law.

`check_normalization` compares local and global passes on an already edited zipper. Both can clean up the same stale place. Only genuinely new grout and space IDs are erased there, reasonable for independent allocations if their sharing is also checked. `require_settled` and Typing Order use exactly the same `unsettled` predicate on different histories. It compares the whole remold, then erases **all** grout IDs before comparing regrout. Too wide for a promise about identities. Check existing holes that should survive, canonicalize fresh ones bijectively and test selection and buffer state separately. Erasing a preview is right for checking committed source, but says nothing about accepting it.

The general walk starts at most 24 tokens from the end, then chooses one to eight action codes. A bulk branch intercepts every fourth deletion-family code. In particular index 3 of the eight-entry list is never reached by that branch's alternative. It is Backspace by token. The limited character generator itself has only Backspace. A suggestion and its acceptance have to be drawn separately. Neither a probe request nor a selection request guarantees a live probe or selected text at the next edit. The long-definition tests instead go straight to a numbered literal. There are twelve shapes and five additional local scenarios inside two modules. Each gets just one draw at three lines and one at 160. The long edit appends a digit, backspaces it and opens a parenthesis. A head, middle and last row are not all tested by that draw.

**Tried.** Each pair of roots draws exactly the same action totals. These are cases in the full law, then counts of actions within them. “Changed” means that unselecting and zipping gave a structurally different segment at least once, including IDs. “Open” counts incomplete tiles at the start, a lower bound on unfinished input. “Module” is a literal `module ` in the starting text. A successful request in the last columns means that the zipper changed, which need not mean the requested target was found.

| Law / root | Compared | Changed | Module | Open | Refused / actions | Backspace / Delete by char | Select changed / drawn | Probe changed / drawn | Project changed / drawn |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| Whole read Exp | 250 | 226 | 128 | 30 | 104/1129 | 62/35 | 201/215 | 69/79 | 33/114 |
| Whole read Mod | 250 | 226 | 130 | 28 | 108/1129 | 62/35 | 196/215 | 65/79 | 34/114 |
| Settled Exp | 600 | 582 | 234 | 85 | 120/6056 | 61/21 | 205/219 | 64/79 | 35/128 |
| Settled Mod | 600 | 582 | 268 | 56 | 126/6056 | 61/21 | 206/219 | 56/79 | 34/128 |

All four include the initial state and observe every action, even refusals. No segment edit in 9.6% of the first pair or 3% of the second. Each drew 56 pastes. Character deletions that changed the segment were 61/33, 59/29, 58/17 and 57/15 respectively. Counts of probes are not counts of edits through a probe. Backspace by token and forward Delete by smart chunk are both unreachable through the eight-way branch. They occupy indices 3 and 7, precisely the indices intercepted above it. Generate the choice independently.

Other IncrementalLaw checks reached their body on all 90 operator draws, 25 splice draws (only ten index/direction choices), 30 stray-closer draws per root times three closers, and 36 history draws. The twelve 160-line cases compared completion after 36 actions total, and the five local scenarios after nine. The other display laws ran 35, 25, 8, 6, 30 and 80 cases. I have not classified their display coverage.

## #3585 — reading in pieces

**Read.** The independent typer is `Test_TypingOrder.typed_zipper` using `Settle.type_text`. ParserPieces compares the serialized zipper, caret included, numbering UUIDs by first occurrence. This preserves sharing and is right for separate reads of text without UUID literals. `reads_as_whole` also checks the joined, regrouted segment. Its separate zipper comparison uses the same minimum of one whatever the segment threshold. The definitions tests start at Exp, sometimes inside an existing child, use four to twenty lines of depth-one expressions and ten contexts. A successful comparison need never take the optimized path. The six cut tests select with the implementation itself, up to 200 attempts. A parse failure looks just like an uncut program. Fail on a lost parse, compare all draws and require a minimum of actual inner and outer cuts separately, including open modules and a missing parent `=`.

**Tried.** Both 50/50 definition runs have identical context counts in generator order. Chains 6, modules 10, function 2, case 4, list 5, unclosed module 3, unclosed list 7, inside parens 5, inside a module 6, in a waiting let 2. A mistake in the last context has just two opportunities per version. In the following table the excluded draws were uncut by the outer-piece measure. I observed no `None` on this gate. The cut-rate floor only applies from 500 proposals. None reached it.

| Cut property | Compared / drawn | Lost |
|---|---:|---:|
| tokens Exp | 150/248 | 39.5% |
| derivation | 100/271 | 63.1% |
| module tokens, extra semicolons | 100/234 | 57.3% |
| generated expressions | 20/30 | 33.3% |
| generated module bodies | 20/20 | 0 |
| long default-size pieces | 5/5 | 0 |

Conditioning on cuts is justified for a separate exercise of the optimization. It is too wide as the only comparison for these texts. Five generated long cases cannot cover the threshold on both sides for each form. Count the internal restore path as well as cuts surviving to the end. A movement of the caret after paste and application of refractors by the slide loader need separate checks.

## Ten temporary faults

**Tried.** I chose these before the first test run, pushed the counts first and switched one change on per process in one compiled program. The filters below are Alcotest groups and zero-based indices. I report the first failure. I used `-e` as suggested for the first batch. This version shows errors and continues within the filter, so it ran additional tests after the first failure. I added `--bail` for follow-ups. A dash means the first failure ended the experiment with that change. I did not revert every historical fix in these stacks. Removing the individual guards and repairs below used the ten-change allowance.

| PR | Change | Seed 42, original tests | Further runs |
|---|---|---|---|
| #3547 | Ignore starting indentation on both item cache hit paths | Survived CompletionLaw 57–58 | Pending |
| #3547 | Ignore what follows on both hit paths | Survived CompletionLaw 57–58 | Pending |
| #3547 | Drop chip lists when concatenating the slices | CompletionItems 0, same insertions after adding an unfinished let to two definitions | — |
| #3547 | Leave the semicolon in the completed segment, lose its record in `seal_slots` | Survived 155 quick cases in CompletionItems, ModuleCompletion and ReadBack module definitions | Targeted passes at 1 and 7 |
| #3548 | Do not retype a member head when `in` arrives | ModuleCompletion 72. The only member `let b = 2 in b` changes when typed | — |
| #3548 | Reindent Mod as Exp | CompletionLaw 64, full Format, shrank to Mod 46. A function between a module and a type declaration gets different indentation with semicolons | — |
| #3607 | Reuse a row or rule by ID alone | IncrementalLaw 2, Exp whole read, terms map. Cut the comma in the row `(3, (4, 5))` | — |
| #3607 | Lose projector order from an inline body | IncrementalLaw 2, projector list. The initial read already fails on a local `let a = ^^slider(4) in` inside two modules | — |
| #3607 | Omit adopted IDs from that same join | Survived IncrementalLaw 1–4 and 41–74, including both 250-case walks | Targeted passes at 1 and 7 |
| #3585 | Reverse the settled pieces on restoring the zipper | Parser pieces 4, an unfinished quoted string above `; let y = 2` at Mod | — |

I also compared chips with a whole projection of the same landed pieces and with the whole completion, and compared actual loading with uncut typing. In a separate probe on both roots I used 16 short examples and seeds 0 through 59 of Broken and unfinished members. I also projected the deleted states of Broken. No differences there. This does not settle the 23 print differences above.

### Why the surviving mistakes matter

**#3547, cache, tried.** The five-edit generator seldom preserves exactly the item while changing its context. I held the actual pieces fixed, read once, changed their surroundings and compared the warm reading to `kept`'s cold one. Removing the line guard misplaces the closing parenthesis here when three spaces are added before the first digit.

```hazel
1; (1
  1
```

Warm left the closer at the end. Cold put it after the first line. Removing the look-ahead guard and adding a second line to `(1` at Mod lost the semicolon.

```hazel
(1
1
```

Warm produced `(1)` then `1`, cold `(1);` then `1`. CompletionLaw 65 and 66 now catch each independently at 42. In an exploratory grid of 1,008 texts, two roots, six prefixes, twelve heads and seven tails, three comparisons each (indent, add and drop the next line), the two separate switches changed 92 and 298 results including records or insertions. Some first-line-only states were made by slicing the segment directly. These are probes of the cache contract, not claims that each state was reached by a key. The committed tests use the two small cases above.

**#3547, provenance, tried.** When both completion paths forget a supplied semicolon, even equality of all their records is insufficient. `supplied_semis_marked` checks the result against the IDs of the input. It catches the missing record at CompletionLaw 27, a member's let deleted into an in slot. I used `EditingPrelude.find_tiles` (test/EditingPrelude.re:32) and `Segment.ids`, already used to distinguish new pieces in IncrementalLaw. `chips_agree` asks for the same projection of the final material as CompletionItems (test/Test_CompletionItems.re:63). It caught the missing chips at CompletionLaw 0 on `1;\n2)`. It checks a multiset including anchors and holes. It still does not verify the projection algorithm itself, order or that following a chip performs the intended edit.

**#3607, adopted IDs, tried.** Inline a local let into a module member whose result is a list, a case or another module. A comma, a rule or a separator still needs to refer to its enclosing term. The old long shapes exercise lists inside functions, yet missed this join. With the mistake, `let f = let x = 1 in [x,2]; f` fails `term_data`. Five of eleven hand probes distinguished this mistake. All eleven passed with the switch off. The new IncrementalLaw 87 calls the existing `check_program` (test/IncrementalCheck.re:221) on three such programs and the same three now enter the shared Mod starts. The shorter test failed at the first list with the switch on and passed with it off. The general action law also draws every deletion mode now. Enumerating the 32 consecutive indices before the bulk filter gave four or zero occurrences per choice before, three for every choice after.

### What went on the branch

I changed tests only. I used the existing `kept` comparison, `CorpusUtil.load_at_end` (test/CorpusUtil.re:72) and `Test_TypingOrder.typed_zipper` (test/Test_TypingOrder.re:458), and extended the existing starts rather than introducing another program generator or term walk. No new helper is over 30 lines. The new quick cases for context and adopted IDs took about 0.09 CPU seconds together from the test runner's per-case counts. That excludes the extra assertions in existing cases.

**#3547, actual failure, tried.** On the joined tree the first complete-program check passes on `seq semis`, then after typing `let z = 0` below the first definition the revived partial-program check fails at item 3. The smallest input I reproduced separately was

```hazel
(1
1; 1
```

The two pieces of the last ` 1` remain equal including their IDs, yet neither is the original object. The first opener closes above this item. This is a sharing defect, with no change of meaning seen. It matters because the next incremental layer can reuse an unchanged object. In `CanonicalCompletion.complete_slices`, once a preceding item is open, `opened` stays true. `complete_opened` then asks `remolded_item` for the later complete item. On a first miss it takes newly remolded objects even if equal. It only restores identity against an old cache result. Try keeping the input when equal, using the existing identity restoration for partial changes. The general partial-program test is deliberately separate and red in `d6c4cc2daf`. Its check of remolding in isolation is conservative for slices with a following operand.
