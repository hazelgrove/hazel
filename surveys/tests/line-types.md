# Where the original tests can give the wrong answer

1. **#3609 can recheck every type declaration and pass.** I made it do that. All three seeds and the whole quick suite passed. In `type T = Int in let x : T = 1 in x`, changing 1 to true must keep the analysis of Int. The digit benchmarks count only value bindings. The new test caught the mistake. In the original random quick draw at 42, no changed term got a single reuse hit. In the slow law 114 of 500 histories never combined a forward term change with a hit.
2. **#3609 actually gives different ids inside copied types.** In `type T(a) = T(a) in let x : T = ? in x`, insert `let h : a -> T = ? in` before x. The incremental elaboration keeps the source id on the copied right-hand a. A whole check and dev give it a temporary id. It still refers to the same binder. The draft promises more than the implementation notes do. Allow a fresh name and a temporary id on this substituted copy if that is the intended rule. Erasing ids on every bound variable also hides wrong links. I found no changed editor location here.
3. **#3609 can check the wrong input twice.** Select across the delimiters of `let x = 1 in x` or turn off the probe on 1. The judge takes the term and probe choices from the result it is judging. A stale parse or dropped request could pass. Check them against the zipper. Comparing generated entries as an unordered bag can also hide a broken link between an error and its location.
4. **#3609 does not exercise the editor's undo rule in the random test.** It rechecks old zippers with a live cache. The editor drops it. Type 1, then 2, undo, then type 3. Check the answer on that new path too. The separate history example checks only that a new walk exists at that point. The collection test cannot see old results retained separately from their wrapper.
5. **#3609 never draws token Backspace or smart Delete.** A preceding branch takes their two positions. The 500 draws at seed 42 also give only three starts with an abstract type, hidden member and second name together, and three with a quoted judgment. Only one judgment history combines a changed term with any hit.
6. **#3609 silently skips a module benchmark.** Both jobs called “typed module” select the first program. Even after separating them, `let change=-5` sent every load back through simulated typing. Separate the names and the two operators. Only actual warmup calls should be exempt.

## #3609 — types checked definition by definition

I read the draft and the first-parent change at f6e7f1d5a6 on the joined 198fbce968, with the five module steps already in place. The promise in one sentence is that after every edit, move, history step or probe change the editor rechecks only affected definitions, gives the same types, contexts, marks, warnings, elaboration and identities as a whole check, and releases old checks.

### What would establish it

* Read the current pieces independently, including selections, omissions and probes. Compare the whole answer on that input, retaining every source identity and all links between generated ones. Exercise both editor history and adjacent versions passed directly to the checker.
* Count analyses as well as answers. Check the changed definition, a chain of possibly affected users and an unrelated bystander. Include a use that changes a warning above the edit. Distinguish a reused definition from finishing it again with new uses. Check both a warm and an empty cache. For example, the draft's `let x = 1 in let f = fun n -> n + x in let y = 3 in f(y)` needs two edits. Going to 2 should keep f and y. Going to true should recheck f, mark the addition and keep y. The existing example drops y and tries only the first edit.
* Keep only the latest check alive across many changes, deletion and branching history, including changes where almost everything can be kept. Check the same on long programs and across a switch of document.

Read in test/Test_TypesByDefinition.re at the joined commit. Lines 55–188 compare with Statics.mk on current.term and current.probe_ids. That is a separate whole-program path without DefinitionWalk, with the same typing rules and a 1,000-key memo (Statics.re:7947–8059). It can return a previous whole result on replay. An error in a rule shared by both paths can pass. Test_IncrementalLaw.re:35–62 reads syntax independently but uses the same completion for its semantic comparison. The comparison here never checks targets, the editor's sample requests. The dedicated probe test supplies known IDs but compares using the returned ones too.

Read the overlap. “A type behind two aliases” repeats “type behind a shadowed alias” and adds the reverse and redo. “A value of the same type” and “a kept function” differ only in names and the argument. The quick random case is the first slow draw at seed 42. A false keeps_second flag at lines 365–386 skips the identity assertion entirely.

Read the other boundaries. Test_Undo.re:1045 checks a real undo and redo after typing 1 then 2, physical map identity, no saved walk and a new walk after typing 3. Test_UndoDuringRun.re:1154 also marks worker walks across undo and restart. Neither makes this replay a test of branching history. The 100-step survivor test marks the cache object on alternating 1/true in `let a = 1 in let b = a in b`. It can detect a chain of whole walks held by closures. It cannot see a detached submap retained without its wrapper. No live unchanged suffix is required. Autoprobe.Module has eight caret examples including nested definitions, module names and a second name. They ask where the probe goes. They cannot show what changing it invalidates.

### How much was judged

Tried with seed 42, in the named groups only. I temporarily counted each outcome at DefinitionWalk.analyze (fresh, unchanged or moved to another path or context) and each saved finish selected at prepare. I reset at the start of each step to exclude editor setup, then logged before/after term comparison including tags, probe-set equality, selections and actions, and the comparison branches. No change to decisions. I removed the counters. Counts concern analyses offered to this cache, not every nested call to statics or every enclosing module. A hit on a statement is not a hit on a let.

| Original property | Draws compared | What actually ran |
|---|---:|---|
| After edits, undo and redo, quick | 1/1 | 31 checks at Mod, all with errors. 12 term changes. 6 hits, **none on a changed term**. No renaming or generated infos |
| Same, slow | 500/500 | 9,740 comparisons. 500 cold, 3,080 forward, 3,080 back, 3,080 replay. No assumptions or early passes. 26 draws without any hit |
| Five examples, two reorderings, statement, probes, quantified | 10/10 | 10 + 6 + 2 + 4 + 2 whole comparisons |
| 16 token replacements | 16/16 | 64 comparisons, each initial, changed, restored, changed. Only two programs require physical retention in all three transitions |
| Independent inputs | 4/4 | Boolean invalidation on constructed contexts. No whole comparison |
| Walk retention | 1/1 | 100 changes/checks, one live marker required. No whole comparison |
| 4,000 lets and 4,000 members | 2/2 | Cold only. Each compares map size, checks a lower bound, no errors and a Bool root. No entry-by-entry equality |

Of 88 states compared outside the random law, 38 had a hit. There were 62 hits on 321 analyses. Four replacement examples (constructor becomes bound, constructor behind a module, constructor rename, constructor named only by pattern) used fresh-ID normalization in all four states each. Quantified needed the bound-ID exception on the second state only, for six values. Its four synthetic entries there were the only ones among these 88 checks. There were 136 fresh-ID disagreements in the four constructor examples.

Here is each example's reuse on the transitions after setup. I counted hits divided by analyses offered, using the original test numbers. Each fraction recurs on every listed transition unless noted.

| Cases | Transitions per case | Hits / analyses per transition |
|---|---:|---|
| 0–2, 4, 8 |1|2/3|
| 3 |1|1/6|
| 5, 7 |2|2/4|
| 9 |3|3/3 then 2/3 then 2/3|
| 10 |1|3/4|
| 14 |3|1/2|
| 15, 20, 21 |3|2/3|
| 16, 19, 25, 26, 28, 29 |3|0/3|
| 17, 23 |3|0/5|
| 18, 27 |3|1/5|
| 22 |3|1/6|
| 24 |3|1/4|

Eight of the 16 replacement cases never reused anything. They can still detect an unsound hit, as case 19 did below. The two cases that require sharing are 20 and 21. Only 6/48 transitions check retention, so restoring the right answer by recomputing is invisible in 42. The last two columns of the next table distinguish a hit in place from keeping work while updating parents or context.

| Slow, 500 draws | Fresh | Same | Reattached |
|---|---:|---:|---:|
| Binding | 4,360 | 8,046 | 783 |
| Statement | 5,067 | 6,057 | 675 |
| Type declaration | 499 | 1,839 | 189 |

That is 17,589 hits in 27,515 analyses, in 7,308 states. 7,238 binding finishes reused. Replay triples the transitions. Looking only forward, 1,626 steps changed both term and probes, 59 just term, 1,342 just probes and 53 neither. **Only 1,224 of 3,080 steps (40%) changed a term and got a hit**, in 386 draws. On those 1,685 changed terms there were 2,770 hits in 4,811 analyses, including 1,353 binding, 1,040 statement and 377 declaration hits, in 298, 279 and 92 draws respectively. 942 finishes reused. Of the 59 changes with probes held fixed only 34 had a hit. 16 draws changed no term. Changes include changed ids, so even these are upper bounds on source edits. I did not count changes to individual dependencies.

I split those 1,685 forward changes by the presence of error ids. This says nothing about clearing warnings. For the removal of a stale mark while keeping some analysis there are only 26 clearings of the last error. Of the 167 swaps, only five go between programs free of errors, all with a hit. None clears the last error. Moving independent definitions in an otherwise well-typed program needs a draw of its own.

| Error ids before and after | Changed terms | With a hit |
|---|---:|---:|
| Neither |236|162|
| Only after |273|186|
| Both |1,120|850|
| Only before |56|26|

### What reaches those checks

Tried. 252 Exp, 248 Mod. 198 starts contained the text `module `. Starting segment ID counts ranged from 1 to 273. Cold cache candidates numbered 1–10, with 371/500 at most three. 126 starts used Broken.source, including six with no chosen omission, 38 with one, 71 with two and 11 with three (chosen positions may repeat). 193 starts and 6,885/9,740 states had errors. 340 states had no probe id, 8,802 one, 598 two, none more. An ID drawn uniformly from Segment.ids need not have any probe witness. The law changes ephemerals after the action history is made, so actions cannot respond to those choices.

I counted the following **starting templates**, by zero-based index in Test_RoundtripFuzz.item_programs, across both roots. A hit anywhere after a changed term does not show that the feature itself was exercised.

| Shape and indices | Draws | Any forward term change | Such a change with a hit |
|---|---:|---:|---:|
| Module signatures 23,26,27,33,36–38,45–47,49–51 |72|70|63|
| Second module name 45–49 |25|25|24|
| Abstract T, hidden extra and second name 47 |3|3|2|
| Function taking a module 44 |6|6|5|
| Recursive type function 29 |9|9|9|
| Implicit polymorphism 29,30 |10|10|10|
| Theorems 7,9 |12|11|8|
| Quoted judgment 39 |3|3|1|
| Label examples 25,34,42 |17|15|10|
| Broken start |126|125|79|

No start at 50 (two x specifications), only one at 30 (pair type function and identity). No generated progression of proof steps, explicit type abstractions or arbitrary signature depth. Read the bias at Test_RoundtripFuzz.re:200–255,379–562. Each start gets 1–8 edit codes within 24 token moves from the end. This puts the head of long signatures out of reach of the initial caret. One adjacent top-level swap at the end in 167/500, 159 with a hit. Fewer than three items skips the swap, never the comparisons. No entering or leaving a module by moving a member, no edit halfway through undo. Especially test changing what a hidden type exposes while an unedited second name still refers to it.

Tried. 2,913 actual actions included 905 selections, 690 inserts, 525 pastes, 229 destructions, 213 moves, 126 projector actions, 109 probe actions and one reparse. 428 adjacent selection-present then paste pairs. 402 draws included a selection, just 19 a character selection. A term change followed a character selection immediately in only four actions across four draws. 150 failed actions (5.1%) became the previous zipper in apply_at. All still observed, 184 actions returned the very same object including those failures. Tolerable for trying partial actions, too wide as evidence that an edit worked. Count successful changes per direction, keep checking failed-action states too.

I counted a hit on the same step as the term change below. A probe difference can come from with_probe even on a selection. Of the 905 selections, 868 also changed probe ids. They do not isolate changing selection with probe choices fixed.

| Forward action | Tried | Term changed | Changed with a hit |
|---|---:|---:|---:|
| Select |905|0|0|
| Unselect |28|0|0|
| Move caret |213|0|0|
| Insert |690|688|489|
| Paste |525|523|358|
| Destruct |229|213|147|
| Cut |41|39|33|
| Project |126|36|24|
| Probe |109|1|0|
| Apply completion |13|3|2|
| Adjust indent |11|5|5|
| Format |6|6|5|
| Toggle line comment |3|3|2|
| Reparse |1|1|0|
| Buffer or put down |13|0|0|
| Backspace with selection |24|23|14|
| Delete with selection |14|13|9|

The first 15 rows account for all 2,913 actions. The last two rows are subsets of Destruct. Backspace 137 (97 character, 40 smart), 131 changed terms. Delete 92 (54 character, 38 token), 82 changed terms. Seven consecutive Backspace then Delete pairs. **Token Backspace and smart Delete are impossible** here. In wide_action_of the bulk branch takes k mod 4 = 3 before slots 3 and 7 of the eight-way list. The question is whether erasing from opposite sides invalidates the same dependent uses. Fix the shared generator, avoiding the residue collision.

### Which differences may pass

Read the clauses at Test_TypesByDefinition.re:55–174. Tried counters on the slow draws below. No wholesale waiver after a mismatch. Of 241,740 infos, 1,214 went through the synthetic branch. For the 269,746 comparisons of source infos, elaborations and diagnostic lists, 13,932 values in 1,970 states failed ordinary comparison. 13,922 still differed as S-expressions in 1,960 states. I also compared each such pair with raw UUIDs, then separately keeping the bound IDs. These diagnostics are per value, not global bijections.

* **“if (Poly.compare(a, b) != 0)”**. Signed zeros compare equal. Wrong for an observable literal, including in proof types. No generated targeted sign flip. The separate Statics.MemoKey proof-bit assertion covers one export. Compare literal bits at signed zeros using FloatLitBits. Ordinary comparison also skips registration of fresh ids in otherwise equal values. Too wide if another record refers back to one.
* **“Some(id) when !Id.Set.mem(source^, id)”** on any 36-character UUID atom. Keeping raw UUIDs makes 12,984 comparisons differ in 1,885 states (106 draws). Freshening is justified. Matching by string shape also admits a UUID-shaped user string, and a stale id from a removed source is now eligible. Too wide. Pair only generated identities at typed id positions and reserve original and removed source names. No targeted UUID literal drawn.
* **“Some((i, _))” becomes “bound”, index, tags without ids** under Rec, Poly, TypAbs or TypFun. Preserving the id list under fresh renaming made 488 comparisons differ in 75 states (8 draws). All eight draws started at template 29. Alpha equivalence is justified. Wholesale id erasure is too wide. Preserve written binder and occurrence tags, distinguish those from the normal form's invented binder. A user can tolerate a different fresh name but not a jump to the wrong occurrence. The 75 states alone do not establish wrong source links.
* **“normalize((), sexp(data))” then sort**. 1,214 synthetic entries in 560 states (37 draws) go through separate renamings, ignoring keys. The count is exposure, not failures prevented. Reordering is justified, losing key-to-info correspondence and shared references is not. Associate keys by their creating nodes and use one pairing across all results. A wrong cross-link breaks the identity rule even with the same multiset.
* **“(None, None) => ()”**. 10,012 lookups absent on both sides, including the sentinel slot in the search set. 235 states (26 draws) had more than one absent. Justified for equality with a whole check, insufficient to require a mark for every erroneous piece. Check coverage separately by syntactic class. A shared omission is invisible.
* **“Info.map_ctx(trim, i)”** replaces the exact shared builtins tail by empty when possible, otherwise serializes the original. Only ten ordinary disagreements in ten states became equal already at serialization including trim. I did not separate representation differences from trim. Justified for identical fixed roots, not a test of changing builtins. Custom context, explicit expectation, dynamic terms and disabled statics bypass this cache in CachedStatics.init_from_term. Those modes are outside the measured domain.

To have no comparison exceptions, mint deterministic synthetic ids from source owner and role and put binders in a canonical representation at creation, with the written annotation kept separately. Until then test equivalence of the whole linked result, not separately printed records. Do not require byte equality of independently allocated binders.

Also tried both Unused Variable Warnings laws, 109 tests passing in the two groups together. Each compares 500/500 slow plus 4/4 quick for module mentions and 8/8 quick for ordered uses. No assumptions. The former counts references against generated expectations. The latter compares the order with list concatenation after removal, even on empty groups. All demands there are Int, so it cannot catch attaching a different expected type to the same use.

### When a recheck is allowed

Read the scope of two escape clauses in #3609. Neither excuses any disagreement with the whole result.

* “Trying(_) | Settled(_) => None” at Statics.re:1575. When a signature and module disagree about a type, a member can change whether the signature fits even when the unknown type it was checked against stays the same. Case 14 changes Bool to Int in `module M : { type T = Bool; let x : T } = { type T = Float; let x = true } in M.x`. Only two analyses reached the cache per transition. A hit there does not imply a member was reused. Group checking is justified until reuse records all the nested decisions it must replay. I did not count internal trials separately.
* “opaque^ ? None” at DefinitionInputs.re:182. A livelit name or derivation can prevent reuse on any change to context entries. Case 6 requires this for one livelit. No separate count of opaque misses. Tolerable for an unknown dependency. Too wide as evidence of minimal work. Give each such form a list of its actual reads or explicitly weaken the work promise. The random draws do not establish that cost.

### Work checks and choice of mistakes

Read scaling.re:409–435,842–860. Only the digit insertion has a precise binding count, for let chain and probed let chain (one), typed module and module members (two). The opening parenthesis is a different measurement. Warmup n=2 is exempt because of other typing, also the first measured point for largest=32. The duplicate module name shadows the loader path. Live names and module type chain measure growth without an exact dependency count. These checks measure work only.

Before running tests I chose removal of old probes, changed uses, retirement, moved parents, second names, pattern constructors, operator mode, signed zero in scope sharing, history retention and declaration reuse as ten places to try a mistake. The first report push preceded planting.

### Which mistakes the original tests noticed

Tried ten, chosen before the first test. One local build selected a single change per process by environment, two processes together. Seed 42, TypesByDefinition 0–10 and 14–31 (omitting GC and cold stack cases), except 8 and 9 as named. First failing case below. I used -e as suggested. This Alcotest uses --bail to stop, so 1 and 2 also reached later cases before I enabled bail. No repeats for detected mistakes.

| #3609 change switched off or mistake inserted | First detection |
|---|---|
| 1 Ignore probe removals in the set difference | 9, move from binder to definition then remove. Wrong expression witness |
| 2 Reuse a finish regardless of changed uses | 15, replace 2 with a in `let a = 1 in let b = 2 in b`. Extra warning |
| 3 Leave vanished bindings in the merged map | 31 only, slow edits, shrunk to inner seed 22966 on `module M : { let x : Int } = { let x = 1 } in M.x`. Two extra error ids |
| 4 Keep the old parents after moving an item | 5, exchange a module and a type named A. Wrong type ancestors |
| 5 Stop following stands_for | 6, constructed “path behind a module alias”. This checks the invalidation decision alone |
| 6 Ignore constructors named by patterns | 19, rename A behind module A. Wrong elaboration |
| 7 Ignore use_mode both at entry and in dependency comparison | 26, change Float to Int. Old operator elaboration |
| 8 Use ordinary equality when sharing exported entries | Statics.MemoKey 9, proof type changed from +0 to −0. Old bits |
| 9 Leave walks in history snapshots | Undo 0, restored walk still present |
| 10 Always recompute type declarations | All 29 selected cases pass, including all 500 slow draws at 42 |

Read the history to map those switches to repairs. Number 1 reverses the removal half of b703b74112. Numbers 2 and 3 concern finishing and retirement from f83e3b0058. Numbers 4–7 concern paths and inputs introduced in 0ef19877f3. Number 8 reverses the export check from f0a77e5ddb, 9 the history drop from ac7e70ae60, 10 the declaration reuse from 1f27791b9f. Each reverses one decision on the joined tree. I did not revert entire refactors or independently undo every repair. In particular no forced lazy chain leak, signature trial reuse, stack recursion, auto-probe target change, or co-context merge reversal. The separated-delimiter fix e3d993ea7e is in the side history, not in #3609's first-parent diff. I did not test the neighbouring subjects.

### The survivor and the cases I tried next

Tried #10 again with the same 29 tests at 7 and 1. All 500 slow draws passed each time. The whole quick suite with #10 at 42 reported 12,596 passed and 7 skipped. An unchanged type stayed untested for reuse even in the presence of 2,028 type hits at baseline. The two long programs have no type declarations. The new “a kept type declaration” test changes 1 to true in `type T = Int in let x : T = 1 in x`. It compares both answers and requires the info at Int to be the same object, a witness that would also fail if we gratuitously copied that record. It failed with #10 and passed without at seed 42. I extended example (Test_TypesByDefinition.re:190) following shared (:214). The map lookup fails if absent, so two missing entries cannot agree.

Tried keeping bound variable annotations at case 10, still comparing the variable by binder position. It failed in the elaboration. Here is the smallest of 60 variants I tried.

```hazel
type T(a) = T(a) in let x : T = ? in x
```

Insert `let h : a -> T = ? in` before the let. In two copies of T's recursive type the use of a in the right-hand T(a) was Written a with its source id on the incremental side. A whole check gave Renamed(a,1) with the temporary id. The pattern itself kept its id. I also ran Statics.mk in a separate origin/dev 1914ec3d7c build. It gave the original id before the insertion and the temporary id after, with one then two errors. Dev has no DefinitionWalk. Of 60 combinations of five bodies, three h types, two h definitions and two x types, 16 showed a difference in elaboration tags. All 16 combined recursion with h of type a -> T. Even `+ A(a) + B(T(a))` does it. This is a difference from the draft's identity promise. I have not seen a wrong source lookup, mark or type from this example.

Read the cause. The implicit a around h can make the normal form rename the inner a on first use. Typ.normalize_term calls under_binder (Typ.re:4592,1574–1611). When a name would be captured it substitutes a temporary Var, while TPat.rename retains the binder annotation. Checking x first can supply the unrenamed copy. docs/types-by-definition.md expressly allows bound ids to differ. The draft's “up to the names” goes less far. Tolerable for copies with the same binding structure. Wrong for a written occurrence or a different binder. To close the gap, preserve occurrence provenance when doing capture-avoiding renaming and check that separately from synthesized types. The comparison must not erase the tag of every bound variable.

### Scaling exceptions in the affected families

Tried a duplicate-name check before renaming. The original list failed with “duplicate family name”. With separate typed and loaded names, all seven named families passed, five sizes each. Both let chains cost one binding per digit at 4, 8, 16, 32, 64. Both module paths cost two at 2, 4, 8, 16, 32. Module members cost two at 4 through 64. Module type chain took 1,181,954 and 2,160,220 counted blocks per edit at 16 and 32. I then checked how the newly reachable program loaded. `PersistentZipper.parse_text` (PersistentZipper.re:70–109) reports a fallback. I got six in six calls, including warmup. The lexer refuses the adjacent = and - in `let change=-5`. With `let change = -5` in just the loaded fixture I got zero fallbacks in six calls. At 32 members I counted 8,247,202 parse blocks before spacing and 383,431 after. Binding counts remained two at every size. fbd8c683da changes this test input. The guard on family names cannot detect a future fallback. I verified it from the parser diagnostics.

The following limits concern fits to work counts. They do not excuse wrong types.

* #3609 `n > 2` skips the first measurement of each small module family as well as the extra warmups. Two measured points skipped after disambiguation, both actually two calls. Too wide. I made warmup explicit and tried both module paths again. All ten measured points were checked and gave two calls.
* #3609 `statics_only` includes “live names”. Five cold checks, no edit or evaluation. Justified for isolating the co-context merge from evaluation. Too little to show how many finishes a single new use invalidates. Add an edit stage without evaluation.
* Read existing holds used by #3609 (scaling.re:166–180). With the usual 0.45 margin, `hold(2., Statics, ["module members"])` admits one fitted row (1.84) above 1.45. So does Statics for “module type chain” (1.69). Tolerable as explicit cold-check debt. Index member checks and share resolution of paths to try to remove them. They cover any other quadratic pass on the same row too. Edit on “module members” (1.35) and Eval there (1.25) used zero exceptions in this build. Try lowering these two after checking instrumented builds. No new claim about other families.
* The shared edit generator now numbers the non-bulk choices consecutively. Tried its first 320 inputs. Left character/token/smart appeared 15/6/6 times and right 7/6/6. This changes seeded histories for other users too. It adds no draws.

### Tests handed over

I tried the revised edit law on 500 slow draws each at 42, 7 and 1. All 1,500 reached comparison. The seed-42 run also passed all 29 quick cases in this group. The three untouched slow examples ran in the original count. The input distributions and hit counts above describe the original law.

* 5382be048a asks for retained analysis of a type declaration. 7c818772f9 gives the scaling families distinct names and rejects duplicates at enumeration. 86b2de7388 exempts only the throwaway warmup. 3de56402de fixes the missing deletion choices in the shared generator at Test_RoundtripFuzz.re:116. Both choices are existing actions.
* 9e4aef21fc rereads using IncrementalCheck.whole (:11) with MakeTerm.semantic_source and semantic_segment, including omission masks. It extends the comparison in Test_IncrementalLaw.re:35–62 to the term actually checked after a previous revision. This bypasses incremental parsing but still shares canonical completion. It checks the requested probe set and the capture specs from the whole map with Sample.equal_capture_spec as in Test_Autoprobe.re:572–579. It uses the existing probe choice and capture functions. An error shared by those functions is still invisible. The direct probe test uses the set it requested independently. I did not plant a stale parser or bad capture implementation.
* 145b2d2f86 removes the entire synthetic bag exception. Equal sizes and lookup of every expected key rule out missing and extra entries. It fixes references to those keys too. ImplicitQuantification.re:163–184 derives binder ids from the originating syntax. I found no need for a new pairing algorithm for these infos. A genuinely newly minted key in another input would fail the revised test.
* edac8f223b extends compare_walk's existing scope comparison. TPat.to_written (TPat.re:32) restores binder spelling without replacing its annotation. Each side remembers normalized use ids per compared value. The tables pairing fresh ids last for one pair of walks. The exception now permits Written versus Renamed of the same spelling with a single temporary id on the renamed side. Both sides must already agree on binder index and remaining tags. Two different written ids fail. To repeat the stricter failing experiment, require only `ids == other` in same_bound_use and run TypesByDefinition 10. This still does not prove that the written side of a temporary substitution came from the right occurrence. A provenance-preserving substitution would remove that last allowance.

I used the existing helpers throughout. No new shipped function or generator exceeds 30 lines. No production change. I reviewed the added calls and their callers, including both roots, selection handling, masks, missing infos, probe-only transitions, lifetimes of the pairing tables and both warmup sites. The final diff touches tests, scaling fixtures and this report. I did not run perf-compare.sh. No whole full suite run here.

### Checks on the handover

For the quick budget I used SuiteRunner's process CPU count at seed 42 in the focused run. The one added case took 0.0142 seconds. The revised quick random case took 0.3225 seconds. All 29 quick cases in this group together took 1.9607 seconds. Existing tests also do more checking. I did not measure their net change against an uninstrumented baseline. No draws were added to the shared generator.

Tried the final quick suite once after removing all switches, in two shards. 12,597 passed, 7 skipped, 0 failed. The earlier quick run was the survival test above. `dune build @check`, `make fmt`, `make ci-check` and `make ci-test-perf` passed. The performance run covered 64 budget tests and 42 scaling families. The final rerun after spacing the loaded fixture repeated the scaling check with the other results cached. I verified that the joined tree differs only in this report, two tests and two scaling files.
