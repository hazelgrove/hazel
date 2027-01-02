# Type application sites in #4205

After an edit, the elaborated types must have the same source sites as a fresh check. Two written applications of the same type function must also return their own argument sites. The first law alone would accept two equally wrong answers.

## Rule

A shared normal form must be determined by its input and scope, including where the input came from. The inner call `Id(x)` gets its site from the body of `Apply`. Substitution changes the site of `x` while leaving both the site of the call and its type hash alone. In the failing trace one definition had already asked for `f` alone. A hit in the long-lived object table skipped the work that would have populated the temporary application table in a cold check of `(f, g)`.

I moved the boundary of the temporary tables from an entire call of `normalize` to one input application, path or projection. Each expansion has its own intermediate object tables too, so a warm scope cannot skip just part of that expansion. The scope can reuse the completed result for the identical input object. Within an expansion the hash and site only select candidates. Corresponding leaves and sites from the input must agree, and attached names must be the same objects or both empty. This permits sharing intermediate constructors introduced on different substitution paths inside one expansion. It does not promise a distinct copy of every such intermediate constructor in the fully unfolded tree.

I found a separate first-use dependency in `named`. An abstract variable can reduce to the use itself. The cache by name now admits only a plain alias with no display names attached to the occurrence. The other cases use the ordinary object path. I found no further first-use dependency in the tables below.

## Evidence

I kept the four review commits through `7a71fd2c69`. GitHub CLI search lacked authentication. I checked remote branches and the existing fixes in `eaf26ad349` and `e4a1763eab`. I committed the failing examples and generator before changing the checker.

* I tried 28 changes of the first binding, including its body, annotation and binder, on the original checker. Those alone passed. The small failing continuation was `let first = [f] in [(f, g)]`. The final tests change the body of `f` from the identity to a constant, undo that edit and replace the first use in `[f]` by `1`. The last transition failed `programs_agree: elaboration` on the uncorrected checker for `Id(x) -> Int`, `Next(x) -> Int` with `Next(b) = Id(b)`, and `{let h : Id(x) -> Int}`. The original single-edit tests also failed there.
* The original random programs did not reliably put two copies of an application through a shared inner call and change which use forced it first. Seed 1 failed the first quick draw on the old checker. It deleted definition 6, `let first = [(g, f)]`, leaving `[f]` with `type Apply(x) = {let h : P2([x]) -> Int}`. The existing comparison reported the same elaboration failure. No equality test or freshness check was relaxed.
* The direct reduction tests failed on the second abstract use and on the second nested argument. They also check the applications inside another type function and distinct list sites around a shared element. Isolating just the outer call, with no check on the arguments inside it, failed the wrapper test.
* I tried comparing every annotated subtree. The two-parameter growth test stalled as each branch put a new list around an idle parameter. Comparing only live parameter slots and rebuilding display names still took 4,377 then 59,925 visits for projections at sizes 4 and 8. Both growth laws pass with the chosen rule.

## Existing computations

* `src/language/term/Typ.re:3686` compares paths for type equality. It intentionally ignores source sites. `FloatLitBits.same_type` compares the entire annotated tree and rejected the substitution copies above. `same_inputs` instead uses the existing `TypWalk.parts`, `visit_pair` and `somewhere` walks. Only a matching hash and site trigger that comparison. No second store of application answers was added.
* `test/Test_TypesByDefinition.re:458` generates a member edit. Its fixed programs cannot vary the calls or which use comes first. `alias_edits` uses the chain builder in `test/Test_TypWalk.re:772`, existing probe draws and `ProgramEdits.Delete`. It supplies the missing repeated application and its consumers. It varies zero to three intermediate aliases, argument shape, arrow or signature, order and first use. It does not generate arbitrary higher-order type functions. The law is still `terms_agree` at line 432, including undo, redo and probes.
* The fixed examples extend `replace` in `test/Test_TypesByDefinition.re:932` with an optional alternative after undo. Other callers still redo the same edit. The direct tests extend the existing equal-argument case in `test/Test_Typ.re`.

## Tables reviewed

These are the answer tables and supporting indexes on the changed paths. A weak key means the entry can disappear when its object dies. An eviction just causes recomputation.

### Types

* `Ctx.names_of_list` uses a weak key for each immutable entries suffix. Its name index includes type bindings, path roots and shadowing for that suffix.
* `Ctx.retail` uses prefix identity for one fixed pair of old and new contexts. It replays only actual extensions of the old context.
* `Typ.normal_forms_in` uses weak `Ctx.normal_scope` identity. The empty scope has its own root. `TypHash.start_over` replaces both roots together.
* `made` uses weak type object identity in that scope or the current private expansion. It stores completed answers, with a separate table under a binder for types mentioning its names.
* `recursive` uses the same object and binder boundaries for recursive calls. The branch for a closed type checks names, hidden things, owners and held types before sharing the empty scope.
* `named` uses the resolved type variable for the life of its scope or expansion. Only unadorned aliases have a site-independent answer at that key.
* `applied` uses hash, application site and the input comparison above for one expansion. A missing hash takes the ordinary path.
* `applied_to_own` uses the same test for calls mentioning recursive names, including names in display arguments. Entering a new recursive binder replaces this table.
* `in_names` is a lazy copy of these tables at the same lifetime for display arguments. It stops after one level. A held ill-kinded type gets private tables and the existing recursion stop.
* `Typ.erase_hidden` uses weak normal-form scope and type object keys. The selection predicate is a property of the object alone.
* `TypHash.hashes` uses weak type objects until the hash-name reset. It ignores sites and serves only as a candidate selector here.
* `TypWalk.visit_pair` uses object pairs for one comparison of input sites.
* `TypWalk.somewhere` visits objects for one fixed site predicate. Neither traversal stores a normal form.
* `Definition.known` uses weak normal-scope and part identities, separately for statics and casts.
* `Definition.nameless` is weak by part and judgment. It shares facts across scopes only for a part with no free names.
* `Definition.of_part` uses weak part identity under the entries suffix at the newest referenced binding. Its closed facts can be shared below unrelated bindings.
* `Definition.at_args` follows argument closure identities and unknown kinds for the life of the part facts. Self frames and freshly made heads bypass it.
* `Definition.closure.typ` is one spelling per closure guarded by normal-scope identity. A different scope may spell the same definition differently.
* `Definition.first_names` uses weak path identity under the bindings of its free variables. It records which paths already use the first name.
* `Definition.first_in_parts` uses weak known-parts identity under all mentioned variables, including those in name arguments. It shares rewriting only under those bindings.
* `Definition.of_ended` uses weak hidden-object identity in the relevant binding suffix, separately for casts and statics.
* `Definition.module_` stores the path of the module bound by that suffix for its lifetime and judgment.
* `Known.made` uses weak parts identity within a fixed mapping, so a shared subtree gets one answer for that transformation.
* `ImplicitQuantification.names_in_parts` uses weak expression identity for names collected from that expression. Scope-dependent choices are made separately.
* `FloatLitBits.seen` indexes by environment id and checks object identity for one float trace. Distinct nodes with the same id stay distinct.
* `seen_typs` records type object identities during that trace so repeated references contribute their original visit number.
* `seen_parts` does the same for known parts using the shared numbering for that trace.
* `FloatLitBits.same_data` tracks block pairs only during one structural comparison and distinguishes signed zero.

### Checking

* `Statics.by_key` uses structural analysis type, context, expression and probe ids, checking the float trace where zero occurs. It holds 64 small and 16 large completed answers, splitting at more than 500 info entries. A hit replaces the whole map.
* `CachedStatics.Walks.live` uses weak info-map identity and checks the root. It rotates on each calculation. An absent entry only avoids repeated lookups, and forgetting invalidates both generations.
* `Walks.incoming` is the preceding generation for the same editor key, available only during calculation. Restore from `Statics.recalled` requires the identical displayed map. A deferred check starts from a completed walk.

The following `DefinitionWalk` tables come from the previous completed walk, which can also be retained with a whole result. A candidate must share its incoming context, implicit scope, analysis and filter modes, and have no relevant probe change. Ancestors must match or all affected paths must relocate successfully.

* `bindings` indexes by pattern site, then checks the written pattern, definition, expectation, guide and binder types. The desugared pattern comes from that source.
* The finish in each saved binding also requires identical final binder type, equal uses and unchanged local probes. Otherwise the finish runs again.
* `declarations` indexes by type pattern site and compares both annotated pattern and definition.
* `statements` indexes by expression site and checks the term, result position, analysis, guide, application context, quantification chain and own variables.
* `containers` indexes by binder site and reuses only an equal annotated extension of the same incoming context. A changed extension can stop reuse of the suffix.
* `parents` uses a pair of ancestor list identities for one pass and compares ids on a miss.
* `visited` uses saved binding identity for one pass so each old fragment is accounted for once.
* `probes` records probe ids on the completed walk as the baseline for the next edit.
* `probe_changes` records added and removed ids for one pass, tested against the affected info ids.
* `other` stores the remaining definition maps by site. Changes compare map identity and include deletions.
* `surrounding` holds enclosing info by site for the completed walk, after the statement and declaration sites have been removed.
* `merged` holds the combined binding fragments by site for the completed walk. Patching removes old owners before inserting new ones. Invalid or overlapping ownership rejects assembly.

### Editor caches in the branch

* `CanonicalCompletion.memoize` uses weak first-piece identity, the same pieces, incoming line, sort and last flag. Items that requested a fresh id are excluded.
* `CanonicalCompletion.of_source` holds 64 structural source segments for preview, including their ids.
* `EditIdentity.originals` indexes the input by id only during one restoration of those pieces.
* `Segment` secondary levels use the first piece id to find a candidate in the preceding read. Reusing a skeleton requires equal grouping inputs at every position, and whitespace is read anew.
* `MakeTerm.memo` uses weak tile identity, sort, argument context, secondary runs and masks. Reuse replays the recorded writes.
* `MakeTerm.previous` indexes the last successful incremental read by tile id. New objects must match the full tile including descendants and ids.
* `MakeTerm.compared` verifies both tile identities in an id slot for one read.
* `MakeTerm.index_masks` uses weak tile identity under one read's fixed mask map, including projector syntax.
* `MakeTerm.go` uses a structural segment with no masks, bounded at 64 small and 8 large segments.
* `of_semantic_source` has the same bounds and uses the caret-free segment, retaining the exact completion that supplied its ids.
* `from_zip_for_sem_with_completion` has the same bounds and uses the full zipper at the fixed expression root.
* `Measured.of_segment_memo` uses segment, shapes and refractor rows for up to 256 fully specified measurements.
* `of_program_memo` uses the same three inputs for up to 16 program layouts. The previous layout is a hint. Each reused line checks its pieces and relevant shape and drawer inputs.
* `Code.drawn` uses weak measured-line identity, rendering context and recorded colour queries. Custom decorations bypass it.
* `Arms.still_shard` holds 4,096 combinations of measurement, font, tips and classes. Callback-bearing shards bypass it.

## Work

I built both sides in the release profile and ran the same measurements in parallel against `e4a1763eab` and `0017abeccc`. This comparison includes the four review commits. No measured per-key, type-name or evaluator count rose. The normalizer now allocates the temporary application tables only when it has an application, path or projection to expand. I compared work counts only.

The two evaluator harnesses count evaluation steps. For checker work I used `bench/scaling/run.js --keys` and `hazel_bench --filter type-name` with `bench/scaling/count_work.js`. The key harness labels the position of the edit. Cold means the initial incremental check. I compared the whole-check columns too.

| Harness and quantity | Base | Repair |
| --- | ---: | ---: |
| `perf_work` steps on 75 programs | 2,441,321 | 2,441,321 |
| `perf_incr` previous steps | 492,111 | 492,111 |
| Scratch steps after the edit | 2,476,781 | 2,476,781 |
| Incremental steps after the edit | 1,886,763 | 1,886,763 |
| Reused entries | 1,116 | 1,116 |
| Reused nodes | 14,076 | 14,076 |

Every individual count agreed. Of 134 incremental cases, both builds measured the same 110 and classified 21 as indeterminate, two as zero steps and one as having no literal. I used `hazel-programs` and `bench/eval-bench.hz` with one repetition.

### Checking after one key

Each cell gives base → repair in counted JavaScript blocks. A single number means both were equal. Binders gives the number checked on each edit, identical on both builds. The module fixture has 400 definitions in this harness.

| Program and position | Cold | Insert 2 | Insert 3 | Delete 3 | Binders |
| --- | --- | --- | --- | --- | --- |
| let 500 first | 2751823 | 2215836 | 2208942 | 1508 | 500, 500, 0 |
| let 500 last | 2751823 | 809815 | 994771 | 332508 | 1, 1, 0 |
| module 400 first | 2984943 | 2419914 | 2414482 | 1839 | 401, 401, 0 |
| module 400 last | 2984943 | 1715064 | 1869198 | 257199 | 2, 2, 0 |
| function 500 first | 20232523 → 20130523 | 1213721 → 1213517 | 1214983 → 1214779 | 2798 | 1, 1, 0 |
| inferred 500 first | 7666114 → 7649114 | 878666 → 878638 | 879119 → 879091 | 1823 | 1, 1, 0 |
| inferred 500 last | 7666114 → 7649114 | 1079434 → 1079406 | 1478755 → 1478727 | 690559 | 1, 1, 0 |
| written 500 first | 17479795 → 17377795 | 1151018 → 1150814 | 1152023 → 1151819 | 2798 | 1, 1, 0 |
| written 500 last | 17479795 → 17377795 | 1491853 → 1491649 | 2169170 → 2168966 | 1170574 | 1, 1, 0 |
| members 500 first | 12363343 → 12346343 | 5378932 → 5378904 | 5379639 → 5379611 | 2152 | 2, 2, 0 |
| members 500 last | 12363343 → 12346343 | 5667629 → 5667601 | 6243256 → 6243228 | 928412 | 2, 2, 0 |
| signed 500 first | 44403744 → 44349636 | 32785980 → 32767800 | 32776959 → 32758779 | 2647 | 2, 2, 0 |
| signed 500 last | 44403744 → 44349636 | 33074757 → 33056577 | 33640656 → 33622476 | 928907 | 2, 2, 0 |
| name 500 first | 7666114 → 7649114 | 880837 → 880809 | 881302 → 881274 | 1779 | 1, 1, 0 |

### Type-name completion

| Family | Key | Insert | Statics | Completion |
| --- | --- | --- | --- | --- |
| alone | O | 3295 | 12675 | 306 |
| alone | n | 3752 | 45108 → 45054 | 305255 |
| int | O | 6761 | 19055 | 549 |
| int | n | 6295 | 61440 → 61359 | 190099 |
| bool | O | 6658 | 19089 | 549 |
| bool | n | 6174 | 61627 → 61546 | 202881 |

The scaling harness also measures programs that use names. Here are the largest sizes.

| Family | Size | Statics | Edit |
| --- | --- | --- | --- |
| type chain | 32 | 1160764 → 1158173 | 1996690 → 1993523 |
| module type chain | 32 | 3180743 → 3166442 | 4271005 → 4256215 |
| names that meet | 32 | 1337334 → 1326293 | 2365500 → 2354459 |
| module of many names | 256 | 20248142 → 19863465 | 34514019 → 34125479 |
| hidden module of many names | 256 | 21958494 → 21555189 | 35390690 → 34987912 |

### Whole branch against dev

I also ran `bench/perf-compare.sh` once against `f1ca050570`, the merge base with `origin/dev`. Evaluation steps and reuse counts agreed for every common program. There were no stale results. Of 111 block counts, 93 fell and the following 18 rose. Only the three statics counts on the first letter exceeded one percent. They were already at these values on the initial PR head. I did not isolate the earlier commit responsible for each difference.

To separate these changes from the repair, I ran all 111 block counts against the PR head as well. Of those, 99 were equal and 12 fell. The two independent measurements of the repaired head agreed.

| Benchmark | Dev | PR head | Repair |
| --- | ---: | ---: | ---: |
| `eval-bench/incr` | 47842224 | 48125783 | 48125783 |
| `eval-bench/plain` | 47494485 | 47941138 | 47941138 |
| `labeled-records/edit/eval` | 348096 | 348259 | 348259 |
| `labeled-records/move/syntax` | 12820 | 12821 | 12821 |
| `let100/edit/eval` | 411760 | 412553 | 412553 |
| `let100/move/syntax` | 25075 | 25076 | 25076 |
| `let500/edit/eval` | 2386137 | 2390831 | 2390831 |
| `let500/move/syntax` | 119795 | 119796 | 119796 |
| `module/move/syntax` | 13517 | 13518 | 13518 |
| `nested-functions/move/syntax` | 16871 | 16872 | 16872 |
| `paste/list256/paste` | 2373124 | 2375742 | 2375742 |
| `paste/list64/paste` | 582279 | 582476 | 582476 |
| `paste/tuple256/paste` | 2375907 | 2377005 | 2377005 |
| `paste/tuple64/paste` | 581457 | 582034 | 582034 |
| `sum-type/move/syntax` | 9284 | 9285 | 9285 |
| `type-name/alone/O/statics` | 12252 | 12675 | 12675 |
| `type-name/bool/O/statics` | 18492 | 19089 | 19089 |
| `type-name/int/O/statics` | 18475 | 19055 | 19055 |

## Final checks

* `make fmt`, `dune build @fmt`, `make ci-check`, `scripts/check-interfaces.sh` and `python3 scripts/check_test_clocks.py` passed.
* `make ci-test-perf` passed all 54 budget tests and all 94 scaling checks. The deliberate stale-result fixtures produced the expected failures.
* I ran `make ci-test-quick` once with four shards. The main test runner reported 16,020 tests, zero failures and four skips.
* With `QCHECK_SEED=1` I ran the entire `Types by definition` group through `bash test/run_node.sh`. All 119 passed. Seeds 2 and 3 each passed cases 46–66, covering the properties using the shared edit helper. The new property checked 12 changed programs per seed. Another 607 tests passed in the type traversal, normalization and hashing groups.
* The recorded CPU times in the seed 1 runs were 0.187, 0.187 and 0.204 seconds for the three edit examples, 0.149 for the quick property, and 0.003 for the direct tests including the existing case. That is about 0.73 seconds of quick coverage. The property runs one draw in quick tests and the rest in the full group.
* I did not run the whole slow suite, open a pull request, post comments or use timing differences as performance evidence. The temporary base checkout and diagnostic bundles went to Steve’s trash.
