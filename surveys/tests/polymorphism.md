# Polymorphism and recursive types

## For the maintainer

* Hazel inserts the wrong argument without a mark. In `type T(a) = + N in type S(x) = T(Int) in (N : S(Bool))` it supplies Bool. Writing `N@<Int>` supplies Int. Looking at N cannot tell these apart. I inspected the elaborations at 571fd233fa and origin/dev 7b96b20cb7. The rule in Typ.rei asks for the arguments of the call to the declaring family. Even if T ignores them, its call here says Int. Fixed in 06c887ce1c.
* The skipped invalid-constructor example still matters. Both dev and this branch accept `type T = + c in 1`. In `type T = + c in c` they mark the use as an unbound variable. There is no mark on the declaration. I left this existing naming question (#1609 in the test) open.
* Two of ten mistakes got through three selected runs and the quick suite. Substitution could bind a free variable under a recursive type. Hazel could silently supply `?` for every constructor argument after the second. Testing a deliberate collision of names and reading the arguments themselves caught both at all three seeds. The other eight already had detectors.
* A hole can turn a comparison into a search that reaches its limit. Of 1,821 originally agreeing pairs, only 1,650 actually changed. Five of these changes stopped both searches. The old law would also excuse a definite rejection if the reference ran out of room. The stricter law distinguishes the two.
* The bounded check of the meet skipped the root in 6 cases. In 2,068 of 11,683 pairs with an answer it missed at least one part or stopped early. A calculation that gets only the first layer right can pass. The separate precision test left 9,048 negative answers unchecked even where the reference found agreement.
* The omission law read back only 4,279 of 8,512 candidate types. The inverse on expressions ran only 402 times in 5,104 visits. The absence of a wrapper can itself be the mistake. No repair here for those two gaps.
* The random comparison writes every pair of named binders as p,q. It misses joins like `poly a,b -> b -> ?` with `poly b,? -> ? -> Int`. I tried both branch orders. Both gave the closed `poly a,b -> b -> Int`. Applying the first at Int,Bool gave `Bool -> Int`. Checking consistency alone would leave the resulting binding untested.

## What would settle the question

Renaming a bound type, writing out an insertion and unfolding a recursive type one step should all preserve what the program means, including which occurrences are bound and where the checker reports errors.

I read the following paths at origin/finish/modules-end 571fd233fa. Names below group functions by the decision they share. The examples in this index describe how to tell, not a claim to have run every example. Counts and experiments are separate. I kept out of the module, signature, proof, long program and unfinished program printing work.

### Names and applications

* TermBase.TPat.tyvar_of_utpat, binders_of and tyvars_of look through parentheses, count slots including holes and collect just the names. TPat.rename preserves the binder id and parentheses. binds_any_number accepts a single missing name. duplicate_binders reports a repeated name in a group. Statics.TypeFunctions checks that `poly ?,?` takes two, `poly ?` any number, and that duplicate a's have marks on both.
* TyVar.named_at, equal, compare and fresh distinguish a spelling, a binding site and a fresh name. TypWalk.parts, map_parts, types_in, free_vars_by, first_uses, free_vars and mentioned_vars determine what can be captured. A binder removes its own names. A use as an operator is different from a type argument when quantifying. A constructor's name is never its payload. TypWalk.visit, under and once_in_term must reuse a result only under the same bindings. TypWalk tests count visits. AlphaRenaming generates two names per binder and prints uses by the same choice of side.
* Typ.avoid_capture must avoid names in the argument, body and sibling slots as each changes. subst stops at a shadow. subst_many takes all arguments in the old scope. Typ.type_functions tests a substitution of b,Int for a,b against a literal expected pair. TypForms checks the parallel DHExp.ty_subst_many against a written result with the first fresh candidate already bound. DHExp.ty_subst, embedded_ty_vars and the constructor expression and pattern maps must include stored types. Transition's TypAp leaves closed environments alone. The stepper name test checks marks after each first available step, failing at 1000. Stopping with no offered step does not prove it got a value.
* Typ.shadows, bind_apart and under_binder extend the context without capturing an outside alias. shared_binder and shared_binders put both bodies under common names for meet_of, StaticsBase and MisfitAscription. A permutation must preserve positions even beside a hole. Checking equality of renamed inputs alone never examines that result.
* TypDeferral.is_deferral sees through a projector but parentheses around an underscore end the slot. group, slots and map_slots distinguish `T((a,b))` from `T(a,b)`. mentioned, expand and expand_ap turn deferred slots into fresh parameters in order. Typ.beta checks arity and substitutes, including through wrappers. headed_by_abs and apply_written_abs expose applications for names on display. DeferredTypAp compares partially applied families with the written abstraction and checks argument errors. Equality.semantic itself expands deferrals so it is not an independent expansion oracle.
* TypeDecl.bind_in_def, resolve_in, close_recursive, close_in, annotation and read establish alias and parameter scope. Kinding.judge_form, recursive_body_in, as_proper, at_unknown_args, kind_of_typ and erase_kind_errors decide where a function kind is allowed and which misuse turns into an unknown. TypeFunctions checks a rejected function as a type and no cascade from a bad argument. Statics' TypAp and DHExp.type_args must agree on slot count. On a mismatch the checker marks it and hides the result and evaluation substitutes unknowns. ElabTypes reads the elaborated application but calls the very same type_args and subst_many.

### Implicit quantification and display

* ImplicitQuantification.quantifiable, is_free and free_tvars choose unbound lower-case names in first-use order. pat_annotations, annotated, fun_of, fun_signature, returned and bound_here choose the annotation or the function header. mk_tpat, quantify_annotation and quantify_pat give inserted binders reproducible ids. The paired generator computes its own variable order. Compare both marks and the types of names at `let f : z -> a -> z = fun x -> fun y -> x in f@<Int,Bool>`.
* annotate, enter, is_here, means_here, name_here and call_otherwise limit what a definition sees of its annotation. variables_in_term gives names to the other positions apart from the context. names_under, names_from_type, names_from_def, names_from_let and names_in feed place and wrap_exp. A branch-local annotation using a parameter can force wrapping outside the branch. expected_typfun and under_typfuns stop on a repeated recursive site. example_instantiation and type_arguments_message must also stop at `type R = poly a -> R`. ImplicitQuantification has explicit growth examples. The paired generator excludes recursive calls.
* is_implicit_tpat and is_implicit_typap recognize inserted ids. split_implicit_poly, under_implicit_polys, strip_typ, leave_out_poly, shown_type, reads_the_same_without_poly and to_read_back control omission. split_implicit_typfun, strip_layer, strip_exp_head, strip_exp and as_written hide the inserted layers. The hide law checks ids too. Copied text and inspector text have different readers. The latter reconstructs the order left after an alias drops arguments. Both use Hazel normalization, so a mistake common to the two normalizations can pass.
* resolve_written gives each line quantify_pat. outermost, written_type and annotated_parts follow the names of nested annotations and align tuple pieces. A shifted annotation on a tuple with an extra field should change the name law. is_bound_var and ctr_has_type tell place when a bare constructor already has the requested schema. Compare `None` at `poly a -> Option(a)` and at `poly a -> Option([a])`. mk_typfun must give each inserted layer a separate identity. Strip followed by rechecking alone could not tell two reused ids apart.

### Families and sums

* Ctx.result_type_for_params preserves groups in the result. quantify_params flattens them in constructor_schema for one application. add_ctrs_with_params binds declarations. ConstructorStaticsHelpers.constructors collects groups under fresh binders. schema_arity counts slots, schema_arrows bounds owner_args, instantiation_args_for uses the owning family or unknowns and wrap_typ_param_aps builds one bundle. constructor_schema, explicit_type and resolve choose the declaration before exp_typ and pat_typ. declaration_if_unsaid and typ_if_unsaid recover the schema for display. ParameterizedTypes checks nested constructors at changing arguments and one exact pair. Programs.gen_intro generates a unary recursive P and Option.
* Typ.head_and_args, calls, last_call, called_by_family and find_family recover arguments along the unfolding. unfold_sum and get_sum_constructors expose one layer, including a sum held by a kind error. ConstructorMap.get_entry and map_preserving must keep nullary distinct from absent. Compare.constructors matches by name. ConstructorMap.venn_regions, meet_entry and meet must check presence of a payload even if another entry is a hole. RecursiveFamilyEquality and the TypeEquality reference unroll payloads, including non-uniform recursion.
* Part.read, under_params, form and slots turn a type into scoped parts with positions. Definition.reduce and apply use environments for actual arguments. look, head_of, at_new, circle and is_contractive must separate `T(a) = T(a)` from `T(a) = [T(a)]`. Typ.look, head, recursive_site, folded and normalize use that view. TypeLoops generates chains including bad calls. A bad cycle cannot excuse an exception.
* Question.opened, key, key_of_argument and key_of_parts distinguish the variables still needed. calls_in, needed_by, comes_back, first_staying and recursive_call follow returning calls. written, settle_one, settle and grows decide whether needed arguments can keep growing. Compare.parts opens both sides with the same fresh variables. one, form and run remember a pair before descending again. types distinguishes a disagreement from stopping. Typ.compare_and_meet, meet_of, meet, is_consistent and is_more_precise must preserve that distinction or report the limit. The independent check is Test_Statics_TypeEquality.reference with its own substitution, not two calls to meet in opposite orders.
* TypeDecl.bind and bind_params distinguish the alias from its parameters. bind_in_def retains an abstract self after erasing a bad call so the error can still name it. needs_entries_of_itself asks for an actual projection of self, even under an abstraction. A field mentioning its owner can be guarded where taking the field is not. bind_constructors must carry every group and exclude disputed entries. A declaration with the same name in both successive groups tests which use is free.
* MatchedTyp.poly_pair distinguishes an actual quantifier, a synthesis switch and no quantifier. poly_pair_tolerant supplies unknown for recovery. MatchedTyp.constructor and ana_ctr_decl look under at most one arrow, preserving the declaration id where known. A search through `type T(a) = Int -> T((a,a))` until a sum appears would never finish. pat_typ must mark a missing payload even for a scrutinee of function type. A pattern already typed from the scrutinee should need no extra application.
* Typ.shared_names_with, written_shorter, together and with_shared choose a spelling of a meet. meet_all for branches and called_as for list elements use this result. The preferred name must still denote the meet. Swapping branches can reveal a left bias. Comparing normalized types cannot detect a change of spelling. In an unused argument that names the family again, sharing must stop at the written arguments.

### Runtime type applications

* DHExp.constructor_type goes back through wrappers and type applications to the stored schema. Ascriptions.binders_for_cast aligns slots, taking a name from the other side for an anonymous slot and freshening a clash. cast_constructor carries the cast through application. A cast of a typfun puts the renamed annotation in its body until actual arguments arrive. Evaluator.Casts draws calls through a hole, a two-place function through a single unnamed binder and a wrong arity. A successful value alone cannot tell which cast remained.
* Transition's TypAp has separate paths for a constructor under a cast, a failed cast under another cast, a plain constructor and a type function. A plain constructor must keep the enclosing application id. Evaluator.Probes.PolymorphicConstructors observes implicit and explicit None and Some. A function call must record a frame for this instantiation. Two calls of the same definition at different arguments test stale probe results. This was a reading of the paths. I did not stage interactive edits.

## What was actually compared

I ran the named groups including slow cases at seed 42. I added temporary counters at the branches below, then reversed the patch. These are the full random counts, excluding quick repeats, fixed examples and other groups. They are not coverage of all Hazel programs.

In Statics.TypeEquality, each row is an `agrees` law. Same and different are the independent reference answers about consistency. Unknown means the reference ran out of room. Sum and poly count inputs containing one, including inside definitions. Stops count individual checker answers out of four per pair. Large counts calls of the small-type guard returning false, and cut counts searches truncated by the triple limit. The last three are events, not disjoint sets of programs.

| Draw | Pairs | Same | Different | Unknown | Sum | Poly | Stops | Large | Cut |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| a type written through others | 1000 | 812 | 0 | 188 | 802 | 578 | 0 | 3950 | 52 |
| one type function, two arguments | 1000 | 576 | 311 | 113 | 773 | 586 | 0 | 1514 | 30 |
| one type written twice, and changed | 1000 | 652 | 206 | 142 | 797 | 570 | 48 | 2386 | 34 |
| one type written twice | 1000 | 838 | 0 | 162 | 810 | 578 | 68 | 1850 | 28 |
| two definitions with entries | 2000 | 1689 | 116 | 195 | 1607 | 1023 | 26 | 5815 | 95 |
| two definitions with holes in closed parts | 1000 | 848 | 0 | 152 | 778 | 488 | 32 | 2926 | 47 |
| two definitions with holes | 2000 | 1851 | 0 | 149 | 1580 | 1084 | 28 | 2666 | 69 |
| two definitions with holes, written through others | 1000 | 928 | 0 | 72 | 800 | 505 | 10 | 2281 | 32 |
| two tuples that say more or less of labels | 5000 | 2395 | 2605 | 0 | 4424 | 897 | 0 | 2471 | 9 |

The generated family definitions in these rows had zero arities above two. The generator never writes a partly named group. It can replace the entire group by a single question mark and erase all bound uses. This is a different rule from leaving one of two slots unnamed.

* `Not_found` means a pair exceeded 300 nodes or the reference passed 2,000 remembered pairs. Finite inspection is justified for growing families. This can miss a late difference. It is too wide to count an undecided result as evidence. Both orders still run, a returned meet is inspected, and the one-family and written-through cases require a meet. A checker `Stopped` is allowed only on potentially growing inputs outside the always-decided cases. This is tolerable with a visible limit, never evidence of inequality.
* `is_meet` does not enqueue triples with a type over 100 nodes and returns true after 300 triples in the full run. Justified as a prefix check only. The guard can even skip the root. Checking symmetry does not fix that. A complete finite test needs smaller, non-growing families or a reference that represents sharing.
* The precision check is guarded by a positive answer or a pair known to be one type, and a Same verdict. It can miss a false negative for types equal only at particular arguments. Too wide for a precision theorem. A counterexample needs a separate exact reference for precision. The checker and this check both call substitution under a poly.

I counted the affected pairs separately in a second run of Statics.TypeEquality at 42 with the repair. **Returned** means Hazel returned a meet. **Root** means a size check skipped a root. **Partial** counts each returned pair once if either direction omitted any triple by size or passed the triple limit. **Limit** is the subset that hit that limit. **Stopped** counts pairs with any stopped judgment. **Beyond** counts returned pairs for which the reference could not decide. The final two columns count directions on the Same pairs only. **Checked** compares precision with the bounded meet predicate. **Skipped** counts negative answers for which the law imposes no precision check.

| Draw | Returned | Root | Partial | Limit | Stopped | Beyond | Checked | Skipped |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| a type written through others | 1000 | 0 | 223 | 25 | 0 | 188 | 1624 | 0 |
| one type function, two arguments | 689 | 0 | 113 | 15 | 0 | 113 | 1152 | 0 |
| one type written twice, and changed | 780 | 0 | 142 | 16 | 14 | 128 | 1189 | 115 |
| one type written twice | 983 | 0 | 159 | 14 | 17 | 145 | 1676 | 0 |
| two definitions with entries | 1871 | 3 | 428 | 39 | 13 | 182 | 1471 | 1907 |
| two definitions with holes in closed parts | 984 | 3 | 174 | 23 | 16 | 136 | 1000 | 696 |
| two definitions with holes | 1986 | 0 | 248 | 31 | 14 | 135 | 1658 | 2044 |
| two definitions with holes, written through others | 995 | 0 | 146 | 13 | 5 | 67 | 859 | 997 |
| two tuples that say more or less of labels | 2395 | 0 | 435 | 4 | 0 | 0 | 1501 | 3289 |

Of 1,173 undecided pairs, 1,094 got a meet. A first improvement would always inspect the three outer forms and apply the size bound to descendants. That needs a separate check of what exposing the head costs with growing arguments. I did not change that bound.

The order law compared 1,000 cases, with no discards. It attempts 72 ordered comparisons per case, including self comparisons. I did not count how often the two implications had true premises. The hole-use law compared 2,000, with 1,199 needing a hole and 801 independent of one. In the law about knowing less, 179 of 2,000 pairs already lacked a meet. I separated those in a repeat at 42. There were 155 disagreements and 24 stopped comparisons. The premise is justified. Of the remaining 1,821, 171 were unchanged. A chosen part may already be a hole, or a definition may have no payload to change. Five changed pairs lost their meet and passed because the reference returned Not_found. That exception is too wide. It excuses even a definite No, and failure of the reference does not explain what happened in the checker. The revised law asks for the actual limit verdict.

Statics.AlphaRenaming compared all 8,000 error lists and all 4,000 closed pairs for equality in both directions. Errors are sorted node classes and mark names. Moving a mark between two uses of one class can pass. Neither comparison asserts the resulting type. Evaluator.StepperTypeNames ran its 4 compact, 4 unrestricted and 200 deeper programs without assuming away any.

ImplicitQuantification.Laws tried 1,000 programs **per row**, none assumed away.

| Claim | What reached the comparison and what got through |
|---|---|
| Same meaning | All 1,000 pairs had no marks and compared sorted name and type lines and results. Two equal lists can hide exchanged uses. Evaluation forgets function and list types. |
| Same errors | All compared marks and results. Only 747 implicit sides actually had a mark. The other 253 test agreement on success, justified but not evidence about errors. |
| Inserted only if omitted | All compared two booleans. One inserted binder anywhere is sufficient. Too wide to establish that each needed one is present. |
| Copied type | 4,279 of 8,512 candidates read back. Equal shown strings skipped 4,186. This is justified for testing omission only. A tag skipped 47. |
| Inspector or message | 8,501 of 8,512 read back, 4,131 with primes. A tag on a name other than the omitted variables skipped 11. |
| Name leads to binder | Both programs, 1,962,986 use visits including repeats, 5,889 tagged. This checks information plain text loses. |
| Hide after inserting | 5,104 let visits tested pattern recovery and idempotence. Only 402 actually wrapped an expression and compared it after stripping. The 4,702 None answers pass this part even if wrapping was wrongly omitted. Justified for an inverse only. |

Tags identify an outside binder and are absent in plain text. Skipping tagged types is justified for parsing that text but hides unrelated changes in the same type. The inspector can still be checked by following each tagged use, as the name law does. Copying a type without enough information to recover the binding remains a design question.

Statics.TypeLoops compared 500 pairs each for symmetry and agreement with normalization and 500 for a reduced head. The test for at most one base type tried 1,828 to get 500. It discards 1,328 (73%) with any error. An unguarded cycle can mean unknown and so agree with several base types. Excluding that is justified. Excluding every error is too broad as a way of selecting cycles. It could discard a new error on a valid projection too. A generator with a known guard in every cycle would let the test require no errors on those cases.

### Casts of polymorphic values

I ran Evaluator.Casts including its slow cases with counters at 42 on the repaired version. The generator made 3,949 attempts to compare 3,000 programs. Its three exclusions in order were as follows.

* `None` from value_of, 476. The reference could not construct a value. Justified for a claim about casting values. It says nothing about the uninhabited or difficult types.
* `List.is_empty(Test_Statics_Prelude.errors(info_map))` required, 473 excluded. An ill-typed program need not evaluate as intended. Too wide as a test of the checker since introducing a spurious mark would pass. A generator that tracks which steps must check could require success on those steps.
* `!has_implicit_typfun(elab)` required, zero further exclusions. The reference value language has no type abstractions. Justified for comparing that value. The test could still lose a case to an unexpected insertion anywhere in the program. Count such losses or construct the intended abstraction explicitly.

I counted 522 Applied, 459 Applied_to_two, 514 Applied_unnamed and 1,049 Rebuilt_from_unknown steps in accepted programs. A step that requests reconstruction can still fall back when its value has no suitable payload.

Only 1,419 of the 3,000 demanded the same value back. The first reason that `fits_all` did not demand it was a wrong arity in 178, a label hole in 825, a value that did not fit all types in 336, two types that differed in 44 and the 300-pair reference limit in 198. Of these 1,581 cases, 781 ended in a failed cast and 800 returned values. Values must still fit the last type and retain the types of constructors where the judge recognizes them. The absence of any recognized outcome fails the test.

A wrong arity or incompatible value can justify a failed cast. Accepting any failed cast is too wide. The wrong step could fail or the right step could silently disappear. A label hole anywhere in the definitions also excuses a failure far from the label, even if no step uses it. A limit tells us only that the reference stopped. A stricter law would identify the first operation demanding an incompatible type and compare the failing operation with that site. These counts are for the existing cast generator. I did not change casts or that law.

## Mistakes tried

I selected ten mistakes before the first run, following the specific limit in the reading instructions. I built one copy with ten switches. One environment value at a time selected a mistake. Seed 42 first. I list the first detector I saw for each change. I used Alcotest `-e` as requested. It printed errors and carried on, so some groups ran beyond the first failure. I interrupted the remaining run after seeing the failures and replayed the suspected loop alone under a limit. I undid the switches with the saved reverse patch.

| Change | What happened before adding tests |
|---|---|
| 1. Substitute under rec without freshening | Passed the selected groups |
| 2. Do the same under abs | DeferredTypAp, expanding a deferral avoids capture |
| 3. Substitute type arguments one by one in the evaluator | TypForms, simultaneous type substitution captures nothing |
| 4. Ignore shadowing by a tuple in a typfun | Passed the selection, then DHExp caught the second slot in the quick suite. Evaluator.Stepper also caught an unrolled function. |
| 5. Build deferred binders in reverse order | DeferredTypAp, several deferred slots |
| 6. Sort implicit parameters alphabetically | ImplicitQuantification, variables quantified in each form, also the paired program law |
| 7. Supply unknown for the third and subsequent constructor arguments | Passed the selected groups |
| 8. Accept a common tag with a payload on just one side | TypForms, a form with one part changed |
| 9. Recognize only a direct return of a growing parameter | Statics.Settling 219, refinement of two growing recursive applications, timed out in isolation. Its control finished. This is a missing termination guard in the mutant, not proof of divergence. |
| 10. Substitute into the operator only | Typ.type_functions, a written type function is applied for display |

For 1, 2 and 10 I selected Typ.Subst, TypForms, Typ.type_functions, Typ.normalize, DeferredTypAp, TypeFunctions and ParameterizedTypes. For 3 and 4 I used TypForms, Evaluator.ImplicitQuantification, StepSubstitution and ParameterizedTypes. For 5 I used DeferredTypAp, Typ.type_functions and TypeFunctions. For 6 I used the implicit quantification statics, evaluator and law groups. For 7 I used ParameterizedTypes, TypeFunctions, DeferredTypAp, AliasConstructors and TypForms. For 8 I used quick Typ.meet, TypForms and TypeEquality. For 9 I used quick FamilyMeet, TypeLoops and Statics.Settling. I repeated the selections for 1, 4 and 7 at 1729 and 104729. All six passed. I also ran the quick suite once per survivor, in two shards each.

## Changes tried

### A constructor gets the arguments of the call to its declaring family

I tried the one-parameter example above with and without the explicit argument. The calls recorded while finding the head are S(Bool) and then T(Int). The original Typ.called_by_family accepts the first function equal to T. Since T ignores its parameter, S and T are equal functions. It takes Bool before it gets to T. With two parameters I tried `type T(a,b) = + N in type S(x,y) = T(y,x) in (N : S(Int,Bool))`. Both branches supplied Int,Bool instead of Bool,Int. With `+ C(T(b,a))` and `C(N)` the outer C also got the wrong order.

I reused Typ.calls (src/language/term/Typ.re:4130) and head_and_args (:3547). Look for the name with its binding site first. Only if absent, search the same list for an equal definition as before. No new unfolding or cache. ConstructorStaticsHelpers.owner_args (:84) still limits how many result arrows it follows and instantiation_args_for checks arity. MisfitAscription.in_application (:176) still declines deferrals and unequal slot counts. The repaired elaborations give Int, Bool,Int and, in the recursive case, Bool,Int at C and Int,Bool at N. I also tried a deferred argument `T(Int,_)` applied to Bool and two successive binders both named a. Both supplied Int,Bool without marks before the change.

A wider general program draw by itself would leave the arguments invisible to the result comparison. Programs.re:637 and :1817 use a unary recursive family. Test_TypForms.re:606 has an alias with both parameters used. I extended the paired programs of test/Test_ImplicitQuantificationLaws.re. Its gen_program (:1271) writes quantifiers on values. For family_instance I kept gen_typ_args (:293), expand (:108), instantiate (:120) and print_typ_args (:298). Only the family, alias and constructor calls are new. The alias can discard, repeat and permute its inputs. The test computes the explicit arguments with the test language's substitution before either program reaches Hazel. Reversing the slots at a recursive payload demands a second, application that differs whenever the sequence changes on reversal.

The nearest walk_elaboration (test/statics/Test_Statics_ParameterizedTypes.re:16) throws away the info map, and count_fallback_constructors (:56) counts missing wrappers. The new arguments check uses checked (:1323) with AtOnce.exp and iter_exp (test/statics/Test_Statics_Prelude.re:460) to retain errors and the actual types. Each name occurs once in the expression. The exact list of names, source of each application, absence of marks, known written types and equality of the arguments all matter. Sorting by name here would be insufficient for repeated uses of one constructor. Both sides still use the same reader and equality. Neither inference with no expected family nor constructor patterns are covered by this law.

With the repair absent the quick law failed at 42, 1729 and 104729. At 42 it reported `N got (Bool, Int) instead of Int`. With the repair, all 150 full draws at 42 compared. Of these, 75 had at least three slots, 124 changed the arguments through the alias and 76 had recursive payloads. With mistake 7 switched on the quick law failed at all three seeds.

### Substituting a type keeps its free variables free

Substitute b for a in `rec b -> F(a,b) -> ...`. Compare with `rec c -> F(b,c) -> ...`, including the generated tail under the same correspondence. I extended the paired syntax generator in test/statics/Test_Statics_AlphaRenaming.re:591, with its printer at :140 and conversion as for expressions at :262. The existing pairs rename bound uses together. They never demand that an argument stay free while crossing its namesake. The new draw forces those two uses, grows the rest with typ, and includes abs and poly. This is substitution on syntax, even ill-kinded syntax. It excludes open signatures at generation because substitution requires them closed. Other draws retain their old choices. The expected side never calls substitution. The judge, Typ.fast_equal, still depends on Hazel's treatment of alpha equality.

All 500 full draws at 42 compared, with 170 rec, 164 abs and 166 poly. The quick law caught mistake 1 at 42, 1729 and 104729. I kept the existing tuple shadowing example in test/evaluator/Test_DHExp.re:578 as the detector for 4. I did not repeat the eight already detected switches after the change.

### A hole cannot turn agreement into disagreement

I kept the draws of two_and_one_hole, now called two_with_less, and the independent bounded reference in Test_Statics_TypeEquality. Typ.is_consistent at Typ.re:6628 turns No and Stopped into the same boolean. Asking its underlying Typ.compare retains the reason. Only two stopped searches together can now excuse a missing agreement. At 42 all five exceptions really were stops. This is a narrower claim about the same draws. None of the ten mistakes demonstrates a new failure of this clause. The original premise still depends on Hazel. The comparison laws above test the premise separately. I put minima on pairs meeting the premise (1,200 of 2,000) and on those also changing structurally (1,000). These are floors well below the observed 1,821 and 1,650. The test still runs on the unchanged pairs. It does not claim that all changed syntax affects an observable part of a recursive type. within_body can change several payloads at once. I kept these cases.

## Checks on the changes

I ran the three changed laws at seeds 67151 through 67170, including their slow parts. These counts exclude quick repeats. All 10,000 substitutions compared, with 3,296 rec, 3,330 abs and 3,374 poly. All 3,000 constructor pairs compared. Of those, 1,541 had three or four slots, 2,426 changed the arguments and 1,481 used recursive payloads. The family law took up to 0.60 seconds of processor time in isolation at five quick draws. I cut that to three and kept the 150 full draws in the same six parts. I reran the family law at all twenty seeds and the quick counterexamples for the repair and mistake 7. The largest isolated quick sample was then 0.47 seconds.

I reran the hole law with the changed-pair counters. Of 40,000 pairs across the twenty fresh seeds, 3,260 disagreed initially and 343 initially stopped. The law examined 36,397, including 32,703 whose generated syntax actually changed. Both searches stopped after the change in 135. No definite rejection passed via the exception.

### Overlapping work

The request to check open work arrived after the repair. The GitHub CLI needed a login, so I searched public issues and pull requests and read the corresponding local commits. [#3654](https://github.com/hazelgrove/hazel/issues/3654) asks about finding arguments from payloads. [#3653](https://github.com/hazelgrove/hazel/pull/3653) at c760059247 and [#3804](https://github.com/hazelgrove/hazel/pull/3804) at d92d6d5a5c also look for the declaring name in args_of_owner. The latter's shared_arguments explicitly considers a parameter ignored by the family. It has a different reduction path through unfold_to_family that also compares definitions. I did not run these heads and cannot say that either fixes this exact case. Where that work replaces the lookup, run the written-argument law against it before carrying over the repair.

### Counts against origin/dev

I ran bench/perf-compare.sh once against 7b96b20cb7. The head was 33c630ca74. This includes the modules changes. Of 59 stages, 31 executed more V8 blocks. The increases were in let100 (6), let500 (7), paste/list (2), paste/tuple (2), rich (3) and type-name (11). The largest increase was type-name/alone/n/statics, 148,965 to 1,230,606. Others included rich/cold/statics, 164,807 to 357,619, and let500/edit/statics, 10,475,339 to 10,984,301.

No comparable program took more evaluator steps. Totals were 3,511,568 to 3,066,016 across 71 cold comparisons and 2,748,598 to 2,396,153 across 109 incremental comparisons. Six more cold and two more incremental programs had static errors only on dev. The incremental comparison used dev's own harness because the new one expects a different ExpToSegment interface. The stage and cold comparisons used the same harness on both sides.

To isolate the repair I temporarily reversed only 06c887ce1c, rebuilt the release benchmark, restored the patch and compared the six affected families with the repaired build. All 57 stage counts matched exactly, including the 31 increases against dev. I did not repeat the two eval-bench stages or compare evaluator step counts separately against the modules base. I reran @check after restoring the patch.

### Final checks and skips

make fmt, make ci-check, make ci-test-perf (39 budget tests and 75 scaling families) and make ci-test-quick passed. The quick report had 15,051 tests, zero failures and four skips. The new tests added 0.0406 seconds for three constructor programs and 0.0152 for 24 substitutions, about 0.056 CPU seconds combined. The existing twelve-draw hole test used 0.2931 seconds in that suite. It costs more when run alone with a cold checker. I also ran the two one-parameter programs on the repaired CLI. Each returned N.

Two skips are outside this reading (the root-id property and selective reindent). The other two are in test/statics/Test_Statics_Sums.re:666. Without fixed_errors, skip_known_bug in Test_Statics_Prelude.re:689 parses and skips unconditionally. It would never notice a repair. I ran both with CLI analyze at 7b96b20cb7 and on this branch.

* `type badTypeName = ? in ?` got no error. Lowercase letters alone do not establish that a type alias is invalid. The test needs an explicit naming rule or a positive example. I would remove the blanket skip.
* `type BadCons = + notvalid in ?` got no error. Nor did the smaller example at the top. Token.re:422 distinguishes constructors from variables by capitalization. Allowing a declaration that cannot be used that way is misleading. A repair needs a decision about rejecting the declaration or changing how occurrences are read. The test should check both sites, including the absence of a second spurious error. I did not change that rule.

### What I did not try

I did not run the whole slow suite, the open inference branches, live editor actions, module or signature changes, proofs or the other reserved work. I followed the calls in the index and sampled their tests. I did not audit every consumer of every type traversal. I found no exception or hang on the unmodified branches in the selected runs. Only the deliberately broken growth check timed out. I did not prove termination.

In reviewing the diff I checked both callers of the changed lookup, the order of grouped arguments, both ways of producing a constructor application and the fallbacks for missing owners or wrong arity. The lookup keeps no new state. The paired type generator passes its choice of forms into nested sums. Its existing newest check excludes references shadowed on either side. The new coverage counters run when the law checks a draw, so generation for a different shard cannot count. QuickAndSlow resets these counters at the start of each slow part. Missing applications, marks and a wrong origin fail the constructor test even if both programs give the same value.
