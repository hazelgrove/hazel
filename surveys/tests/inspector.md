# Inspector and ExplainThis

## For the maintainer

* **Freeze.** In `fun(x=)`, insert `)` just after x, then move back onto x. The caret never gets an answer. Two wrappers share an id. Each parent lookup returns the same parenthesized pattern forever. Consume the finite list of ancestors saved on x (c6530a6820). This walk first appears on the modules branch. I read origin/dev, which has no such loop. Use the edit to reproduce it. A fresh parse of the same text need not share ids.
* Problems lost an entire category. In `^^table([(a=1)]) : [(b=Int)]` elaboration gives one table error. Neither layout showed it or counted it. “Projector errors surface as problems” stopped at the raw list. Three later lists left out Projector. Use the existing enumeration throughout (8db2cb18d0). A problem on the screen must count once and have a row.
* In `f(1,_)` the “supplied arguments” link had a fresh id. Click had nowhere to go. Hover cleared every highlight. Even `f(_)` offered that link. All 82 partial call decisions in the first probe had a nonexistent link. The old test read a separate hand-built color map. Make a link per argument, including every underscore, and derive the colors from those same links (f2add160b2).
* Type a newline between x and y in the open call `f(x y`. At the gap before y both views said “Whitespace or Comment”. It is a missing operator. Static analysis can lack an entry for a real piece. Show what the editor knows about the syntax (c34e147d85). This does not synthesize a missing type or context.
* “Does not crash” accepted “No docs available” for <code>fun `x` -> 0</code> and <code>let `x` = 0 in 0</code>. In 1,000 draws there were 14 such function entries and four lets. Use the general pattern forms (e1a6d5d74f). In `0 : ^^fold(Int)` the type lost its explanation too. The dispatch stripped parentheses only. A direct fold now explains that it hides a type (35214385a1). The remaining wrapper handling uses Typ.strip_wrappers (1e348971ec).
* Eight of ten planted changes passed the original groups. A wrong field, a stale binding, a reversed list and even `true` explained as `false` got through. The stronger checks catch all ten. Counting links would still accept a swap between the two ones in `f(1,_,1)`. Check each numbered click by id.
* The exception I traced in the folded-hole experiment came from printing a zipper for a diagnostic. It was outside both views. The freeze was in choosing what to present, before building the view. A successful render does not certify the words of every explanation or the choice between adjacent pieces.

I started at origin/finish/modules-end, 571fd233fa. I tried the failures there. Apart from the freeze, I read the same faulty branches on origin/dev, 7b96b20cb7. I did not run that branch. The programs above are small witnesses. I did not prove minimality.

One promise connects these. At a caret the user can see the local term, its type or problem and scope, and follow the explanation back to the very pieces it describes. A useful check starts at the editor, reads the expected pieces from its syntax and bindings, and follows the rendered links. The warning law instead compares the inspector with itself after removing warnings. That is a good judge of interference, but the same wrong type on both sides passes. A second such comparison in Problems would share most of the same code.

## What ran before changes

Local probes in the two properties, removed after counting. Full named groups on 571fd233fa with QCHECK_SEED=42, including their quick cases.

* ExplainThis, 73 tests. All 1,000 draws from arb_exp with small names and size 12 made it through statics. 12,559 map entries, counting aliases again. 619 had a menu, zero selected a different level, zero supplied a piece id, zero ran the whole view. No edit, selection, probe placement, Delete or Backspace. The golden examples sweep the menu but sort their targets, discard placeholder identity and coalesce equal printed rows.
* ContextInspector, 8 examples. ProblemCollection, 48 examples including navigation. Neither has random cases. The cursor examples do move the caret, but the warning law supplies Info directly.
* CursorInspector, 106 tests. The warning law tried 518 programs for 500 full comparisons. 18 (3.5%) had no eligible warning. 5,036 warned representative infos compared, zero simultaneous warning and error. The quick case checked another 35 infos over 3 draws with no rejection. The law tests type preservation, class, tags, links, tooltip and nonempty text. A wrong but nonempty warning repeated in its tooltip could pass.

### Exceptions and blind spots

* `exception _ => true` around statics excused 0/1,000. Too wide. This allows the entire generator to stop working. Remove it. A failure before the inspector needs reporting too.
* `QCheck.assume(!List.is_empty(warned))` asks for 500 programs with warnings. Justified for interference alone. It buys no evidence about clean programs. `Info.is_warning(info) && !Info.is_error(info)` deliberately leaves priority to the duplicate x example in `let (x,x)=(1,2) in 3`. That example checks static rows and bar separately.
* `doc_of` drops every decision except Doc. A non-group explanation is legitimate, but losing one is invisible to that fingerprint. `print_any`'s `exception _ => "<unprintable>"` and `canonical_id`'s `"<unmapped>"` would equate unrelated terms. Neither sentinel occurs in the expected fingerprints. Compare ids before printing. The coverage blacklist contains two numeric operator groups and SIntPat. Read the dispatch carefully. SInt and Nat binary operators actually use the Int forms. The comment saying they fall through is stale.
* Context test `types_at` takes off the builtin suffix then finds the first row whose text starts with the requested name or substitutes “no row …”. Appropriate for comparing tags in that example, too weak for scope or order. A prefix can name a different variable. Test the complete sequence of row targets.
* Empty space can have no proxy. The bar then says “Whitespace or Comment”. Statics off, a hidden sidebar, hidden context and warnings off are intentional display settings. A hidden panel is no evidence about an enabled one. Read these branches. No browser timing, scrolling or layout measurements here.

## Reading by function

Names below are grouped where they have one witness. “Try” marks a proposed check. This inventory follows the production calls. The test counts above cover the four named groups only.

### From caret to bar

* CodeWithStatics.Model.get_cursor_info supplies three answers. Indicated.inner, indicated and label_to_dot choose the inner neighbour and attach a field name to its dot. for_decoration skips space, for_index keeps a fallback, direction and index project it. ci_of borrows context at secondary syntax. presented_here, presented and presented_ci redirect to errors and tuples. entry_value asks Any.value_at_label for the value. ProblemCollection.ActiveRow tries `p.z` on either side of the dot. Try a space surrounded by comments with no proxy. The declaration search under presented_here must consume a strict suffix of the saved path at every wrapper. The closing-label example would hang if the parent walk returned.
* Cursor.empty, map, map_opt, with_actions and indicated_id keep the same pieces while adapting actions. CodeEditable supplies the lazy implied hole. Page uses info for context and colors. Sidebar now passes info and the indicated piece to ExplainThis. Cursor.syntax_label names it even without Info. CursorInspector.info_for_view uses inspected unless editable quiver supplies a hole. Test_ImpliedHole distinguishes read-only. view puts static errors before projector errors, projector_error_inspector forces red. Try a projector with both.
* CursorInspector.inspector_view, view_of_info and term_view set severity and append a warning once. cls_view names projectors and label holes, ctx_toggle opens context. warning_view gives a tooltip and ends sidebar sentences. See a_warning_hides_no_type and warnings switched off. Try the header's class independently of the status.
* div_err, div_ok, div_ok_or_neutral, code_box_container, code, colon_prefix, code_view_settings, view_any, view_type and view_typ_name keep punctuation, marks, tags and binder links. Test_CursorInspector.inspect follows links and checks propagation. A sidebar type should have no leading colon. token_view, label_view, member_view, name_list_view, label_list_view and parts_view keep names in order, types separate and note titles whole. Try an invalid label with two suggestions.
* invalid_label_view, duplicate_label_view, introduced_labels_parts, hidden_label_view, lifted_view and for_label_view explain missing, repeated or inferred labels. common_ok_view distinguishes expected, equal, consistent and inconsistent types. core_mark_err_view with shape_mismatch and expectation_view chooses a shape error, stopped comparison or type pair. See tuple pattern and label examples. label_not_found_view, label_info_view and entry_view distinguish a bad field from a good field with its value's type. Try `(a=1,b=true)` at both names.
* TypeReadings.together, own, is_label, common, available and marked choose which types share names and which are visible. introduced, reordered and lifted_ty_exp follow recorded label inference. exp and pat prefer the mark and require matching message sorts. Test_TypeProj is a second consumer, so agreement alone cannot catch a wrong reading. exp_view, exp_mark_err_view and inexhaustive_view show the primary error and missing case. pat_view and pat_marks_err_view keep redundancy beside another error. Try a redundant ill-typed pattern. No empty or internal diagnostic should pass as an answer.
* typ_view chooses typ_ok_view or typ_mark_err_view. entry_depends_on_itself and underdetermined_typ_view distinguish circular and unresolved entries. tpat_view names the binder and kind. See type parameter delimiter and shadowed alias examples. mod_view, sig_view and mpat_view have separate broken-item examples. I left these and the derivation branch alone.

### Context

ContextInspector.view gates on settings and info. ctx_view and ctx_sorts_view display visible entries in binding order, filtering shadowed and stepper names before computing shared disambiguation. typ_of distinguishes constructor types. context_entry_view with view_tvar_entry, own_type, alias_view and jump_to shows one binding and goes to its site. Tree(a,b) tests stripping exactly the alias's own recursive binder, Other tests keeping a foreign one. visible_bindings clicks every row after shadowing. The panel currently treats all dollar names as stepper variables. This is too wide for user bindings. See #2928 below.

### Problems

* ProblemCollection.nearest_measured_id and make_problem_context locate the editor, fold ancestor and line, classify marks and holes and apply the warning setting. collect_category makes structural messages including missing shards, static messages and projector messages. collect_all_problems concatenates. make with collect_source deduplicates by id and category, first source wins, sorts within source, aggregates counts. See Collect, Make and NearestMeasuredId including two errors under one fold.
* ProblemSidebar.problem_status_view shares the inspector renderers, warning-only first. problem_row and row_view choose content, active and expanded classes. line_num_view and jump_to use the visible ancestor. ScrollIntoViewHook mounts on the active row. ActiveRow counts marked rows, Stops exercises navigation. Try clicking a hidden error and checking the ancestor. nav_btn chooses direction. section_view, legend_view and view with group_has_problems and render_group hide empty categories, collapse by label and switch between grouped and position order. Try three errors across categories in reverse source order. SidebarModel.Settings.category_cls, category_label, category_short_label, category_badge_severity, category_badge_cls, category_badge_label, category_row_cls and category_section_cls must agree with the count. Try a single projector error.

### ExplainThis

* ExplainThisModel.get_form_in_group, get_selected_option, get_options and get_form_and_options choose the first form by default, tolerate stale choices and offer only anchored alternatives in reverse order. get_explanation_feedback and get_example_feedback read the first matching saved vote. ExplainThisUpdate.set_update toggles one vote, open state or group choice. feedback_view, explanation_feedback_view and example_feedback_view send those actions. Try voting twice, voting on another example, and reloading a renamed form. No persistence round trip tried.
* entry_at_eq and indicated_labeled_entry resolve an actual equals tile or a singleton. decide dispatches the user term. get_message_exp unwraps expression parentheses and projectors. curried_spine, nth_rep_id, binder_names and Typ.strip_wrappers (formerly bypass_parens_typ) identify the referenced children. Tuple indexes follow length checks. get_specificity_level, at_specific_level, get_message, message_single and leveled select a form and substitute fallback links. See folded binder, implicit poly, labeled entries and swept_docs. Try the actual second target and a saved fallback.
* ExplainThisForm.singleton, Simple.to_group and Simple.mk_2 build groups and pair placeholders. Example.mk_tile, mk_monotile, operand, operator and the individual sort and glyph builders make the pieces. operand rejects a non-operand. space, linebreak, abbreviate and mk_example format and lazily read examples. comma_list, tpat_list, typ_list, zip_colorings, named_links and links pair repeated pieces. Try mismatched lengths. The pairing example checks only membership on the template side.
* The data modules supply form, coloring, explanation and example builders. TerminalExp, TerminalPat, TerminalTyp, VarTPat and LabelTerm should retain spelling and kind (float and type-name examples). HoleTemplate and Hole variants should distinguish empty and broken. FunctionExp, LetExp, AppExp, AppPat, Tuple and List families should attach each child at every menu level (goldens). TupLabel, Dot, AscExp, TypAnnPat, ArrowTyp, PolyTyp, RecTyp, ParamTPat, TupleTPat, TypAbsTyp, TypFunctionExp, TypAppExp, TypParamApTyp, SumTyp and TyAliasExp should name the written children (parameterized types and labels). OpExp, PipelineExp, CaseExp, SeqExp, IfExp, FilterExp, TestExp, HintedTestExp, FixFExp, UndefinedExp and UseExp should preserve operand roles. Try two operands with the same spelling and distinct ids. I read the dispatch and sampled builders, not every example's prose.
* memo_parse caches fenced code. mk_translation_doc with translate_inline and translate_block, mk_translation, code_node, highlight and mk_explanation turn links into hover and jump targets. ColorSteps.empty, get_color and to_list reuse a color per id. color_map_of, narrow_color_map and get_color_map project those targets into Page. See One, All, absent id and hidden sidebar cases. view, section, view_doc, expander_deco and example_view render a title, template, options and live examples. The menu takes the head of each option segment. Try forcing every reachable view. Deduction-specific paths are outside this reading.

## Ten changes chosen before running

One temporary build per round. Each Node process enabled just one change. Each row names the group I ran. Seed 42 first with `-e` and the quick filter, then 43 and 44 for survivors. I also ran the slow ExplainThis property on all three seeds. The old slow CursorInspector cases read only status nodes and cannot see the header. I reserved the single whole quick run for the final clean build, so survival here means in the named groups. Removed the saved patch with git apply -R.

| Change | Group | Before | After at 42 |
| --- | --- | --- | --- |
| 1 Give a warning the OK header | CursorInspector | missed | enabled header |
| 2 Omit the type colon | CursorInspector | warnings switched off | colon in status |
| 3 Show shadowed entries | ContextInspector | missed | visible_bindings |
| 4 Reverse binding order | ContextInspector | missed | visible_bindings |
| 5 Use the first field at any equals | ExplainThis | missed | right_entry at Tuple type |
| 6 Negate the displayed Boolean | ExplainThis | missed | same_boolean |
| 7 Start at the least specific form | ExplainThis | missed | default_form |
| 8 Reverse each category's order | ProblemCollection | missed | grouped clicks |
| 9 Reverse the flat list | ProblemCollection | missed | flat clicks |
| 10 Omit warnings even when enabled | ProblemCollection | the warning message | the warning message |

I used the later limit of ten changes and one seed for a failure. Before the changes, 1 and 3 through 9 also survived at 43 and 44. After the changes I rebuilt all ten switches together and ran each with a single group or case filter. The second run used the same group as the first for each change. I checked that each failure was an assertion on the intended result. For 5 the quick slice alone missed it, the first slow part caught it. Some runs reported several failing parts despite `-e`. These are ten changes, not a count of failed assertions.

## What the laws ask now

* **ExplainThis.** For every map key in a generated expression, ask about that particular tile. A decision must exist, with nonempty content. At a Boolean literal read its value back from the template. At an equals sign find the value with Any.value_at_eq. The two links must point to that value and a label that selects the same value via Any.value_at_label. For partial calls, follow the actual clicks and check argument numbers against the input list. An id present somewhere else in the program does not suffice.
* **Forms.** The default is the head of the declared list. Each menu offers the forms in reverse order with nonempty anchors. Select each with the real model update and require its own id, nonempty answer and local targets. Every colored placeholder must occur in its form and point to a link in the explanation. A form without a menu still gets the default checks. I tried a stricter judge that required every target in the static map. It rejected <code>case select_labels([], `x`) | false => () end</code> at 44. The originally generated syntax also missed links in desugared `let f@<x>(_) = () in ()`. I used the user term recorded on that particular Info instead. This tests membership, not the role of every operand. Two real operands swapped in prose can still pass outside the position checks.
* **Scope.** Draw zero to nine declarations with repeated names, stepper names and Int or Bool types. Read every rendered name and type and click it. Compare the complete sequence with the input declarations whose ids win ordinary lookup. Empty contexts must give no rows. Constructors, aliases, livelits and disambiguation are outside this law.
* **After edits.** Start at an existing label program and move left zero to 24 tokens. Draw one to eight actions. Check the final selection when there is one, then every character stop from the beginning, using the read-only cursor without quiver. Check the raw static id for each indicated piece, visible errors and headers, and the syntax class in the rendered explanation. A piece without Info must still have its own description. A caret without a piece still renders both views. No caught exceptions. Counts of actions are attempts. Test_RoundtripFuzz.apply retains the old state on a refused action, so this does not test whether a deletion or a probe request took effect. Inspect the resulting state even then.
* **Problems.** For each edited program, the distinct raw (piece, category) pairs should give the counts by category and the multiset of row clicks in both layouts. Two errors under one fold may legitimately jump to the same visible piece. Compare with multiplicity. This checks grouping, using the existing locator for hidden terms. It cannot see a problem absent from the raw collector. The separate table example starts with the actual projector error. The order example starts with named tiles in `let x = missing in absent`, independent of the collection's ordering and position functions.

## Reuse and limits

* For `deferred_funapp_exp` I followed the existing type example at `src/web/app/explainthis/data/TypParamApTyp.re:55`. A value application uses expression placeholders and different prose. Both use `Example.re:142` zip_colorings and `Example.re:154` named_links. The earlier extra map was a second source of truth. ColorSteps already cycles seven colors. I did not try distinguishing two coincident colors visually. zip_colorings stops at the shorter list. This is tolerable only if the caller supplies equal lengths. The numbering law checks the actual links, the template law checks each pair that exists, and the deferred-ap golden checks the two-slot count.
* For label patterns I used FunctionExp.function_exp and LetExp.let_base_exp, the same general forms used in the specificity menus. For folded types I deleted a local walk in favor of Typ.strip_wrappers. ProblemCollection already derived all_of_problem_category. The missing-info case uses Cursor.indicated_piece for both displays. It follows the structural labels already used by `ProblemCollection.re:166` and `:210`. Sidebar sends the piece and ExplainThis extracts its id at decision time. The other caller in Test_LineNumbers passes None. No new cached state.
* `test/QCheck_Util.re:68` arb_exp and `:148` arb_typ already generate the expression and type. Neither Menhir tree has a type projector. with_folded_type adds only that wrapper and an ascription around the two existing draws, with a reverse map for shrinking. The deeper mixed-sort generator in the same file can make a fold but also internal terms outside this source law. The label, partial call and Boolean cases were already drawn. They needed a stronger question.
* at_tile uses `test/Test_Exp.re:7` generalized to ids_of_any. The earlier walk was specialized to expressions and types. The generic annotation traversal already knows every child. `test/Test_ExplainThis.re:332` swept_docs previously built a model literal for each example. It now shares choose_form with the random law, using the same update as Page. The old sweep cannot test equals signs as it always dispatches without an id.
* For scope I extended `test/Test_CtxIndex.re:228` and `:538` with the same atom choice used by gen_entry. `Test_ContextInspector.re:91` types_at deals with the builtin suffix of a parsed program and selects rows by prefix. The separate rows helper needs the complete list and each click. It reuses the existing text reader.
* For inspect, inspect_all and after_edits the closest existing tests are `Test_HighlightProjector.re:36` (one chosen location and the color map), `Test_Move.re:75` (jump versus walk), and `Test_RoundtripFuzz.re:180` (draw actions). None forces both inspectors across the whole result. I used edits_of on label_programs and wide_action_of unchanged, and shrank action lists by dropping steps. Character stops come from Move.by_char. The syntax and static data are shared across a walk. The edit test does not model incremental updates, and a caret skipped by Move itself would escape it.
* For problem_rows, jumps, row_order and table_error I extended `test/Test_ProblemCollection.re` beside test_active_row at 1221 and check_row_statuses at 1280. Those read the active class and status text only. I reused statics_of_editor, factored out single_source and the elaborated syntax setup, and used the existing tile finder in `Test_HighlightProjector.re:23`. The two layouts share the same click recorder. The test does not check the browser's scroll hook.

## Taking the repairs out

I put all eleven production files back to 571fd233fa together, verified an empty source diff against that tree, and passed the id expected by its old view API. Seed 42 failed partial_call, has_answer on a function and on a projected type, and the table row assertion. The syntax contained “Elaborated syntax is not a table: list of labeled tuples with consistent labels.” The panel had no such row. An earlier run without the optional folded annotations also failed has_answer on a let.

A first draft required a zero in the counts for every unused category. The old collector omitted the entire projector category. Even empty input then failed before the caret was checked. I changed the judge to accept an absent zero, with no allowance for a missing positive count. Still on the original source, quick seed 42 then failed bar_answers at the fifth stop of `f(x` newline `y`, both label-pattern examples, the repeated arguments example, the folded type example, the partial call golden and the random law. I put all repairs back before the final runs.

The separate exception experiments were local diagnostics. At 43 the action sequence shrank to starting after `(a=1, b=2)`, inserting `{` and `?`, selecting one character left and folding it. Asking Test_Editing.printer for the position beside that fold raised “find_p: base_pointid”. Both views completed with the same actions when I removed the diagnostic print. The checked-in example starts empty. AtOnce.zipper on empty text also led to Skel.Nonconvex_segment in setup, and on `1 + ` to “Skel.push_output: split_kids: index out of bounds”. Zipper.init and the editor parser respectively passed. I left those printer, measurement and parsing paths alone. I did not establish whether those setup failures occur outside the harness or on origin/dev. Diagnostic text about missing measurements appeared in some passing runs. No exception is caught to make the edit law pass.

## Checks after the changes

At seed 42, all 1,000 expressions reached 14,184 map entries, 263 equals signs, 58 partial calls, 192 folded types, 605 menus, 1,213 saved choices and 304 Boolean literals. All 100 contexts reached the row comparison, 70 had repeated names. All 40 edit sequences reached 865 caret checks and 111 distinct problems counted per program. Eight caret checks had a piece without static info. Seven final states retained selections, 16 had incomplete tiles. There were eight Backspace, 12 Delete and 12 probe actions. Zero generated cases discarded in each of the three laws. These are one full run of each property. The quick draws are separate.

### The stalled run

Nineteen seeds in 301–320 passed. I interrupted 315 in the first slow part of InspectorEdits. A timed repeat with a Node interrupt trace stopped inside `Indicated.presented_here.declaration`, via presented_ci and get_cursor_info. This was before the bar or ExplainThis could render. A local diagnostic printed the fourth input, starting program 11, 13 token moves left, actions 269381 and 684304. The probe toggle proved unnecessary. In a disposable copy of the compiled test I reported repeated lookups and tried the closing parenthesis at successive token positions of smaller examples. The loop also occurs in `fun (x=y) -> x` with an extra close immediately before the equals. The shorter `fun(x=)` needs three token moves left from its end. Pure parentheses without a labeled pattern did not show it in my trials.

The variable's ancestor list starts with two equal ids. The first lookup returns a parenthesized pattern whose own first ancestor has its own id. `StaticsBase.re:63` parent_ci_of starts a fresh lookup each time. `ProbePerform.re:532` already walks Info.ancestors_of for a different purpose. I used that existing finite path and kept the inspector's stop conditions, including the distinction between a parameter and a declaration head. No arbitrary depth limit. No changes to how modules or signatures are checked. The original warning law never makes this edit or computes a cursor. Seed 315 passed after the repair, including 1,004 caret checks. The new quick example requires the exact id of x.

### Related work and unsettled cases

The coordinator's instruction to check for overlapping work arrived after the first repairs. GitHub CLI had no authenticated session. I used read-only public issue searches including pull requests, before changing the ancestor walk and revisiting the fold. Results were limited by search pagination and the API rate limit. I saw no exact loop, partial-link, table-row or label-pattern match in those results. This was not an exhaustive search.

* [#3497](https://github.com/hazelgrove/hazel/issues/3497) and [#3622](https://github.com/hazelgrove/hazel/pull/3622) specify that the fold itself should be explained. I first followed the pattern wrapper code and showed the underlying type. That gives an answer about hidden code. I changed the direct type-fold answer and its example. The broader projector work also handles patterns and livelits and should supersede this local wording when integrated.
* [#3614](https://github.com/hazelgrove/hazel/issues/3614) concerns a page without a caret. My case has a caret and a piece. [#3188](https://github.com/hazelgrove/hazel/pull/3188) concerns missing delimiters. This change does not compute completions.
* [#2928](https://github.com/hazelgrove/hazel/issues/2928) asks whether dollar names should be bindable at all. The context law records the current hidden-name policy, including for `$y`. A user binding in `let $foo = 1 in $foo` should be visible if the language accepts it as ordinary. A separate decision is needed on the syntax or on marking the origin of these entries. I read the filter and issue, and tested the generated contexts. I did not try that source program in a browser.

### Twenty fresh seeds after the hang repair

I ran the three changed laws and their groups at 401 through 420, one Node process per seed, up to eight at once. All 20 passed. These are the full property counts, excluding their extra quick slices.

| Judge | Draws compared | What they reached |
| --- | ---: | --- |
| ExplainThis | 20,000 / 20,000 | 292,340 map entries, 5,860 equals signs, 1,069 partial calls, 4,028 folded types, 5,901 Boolean literals, 12,034 menus, 24,165 saved choices |
| visible_bindings | 2,000 / 2,000 | 1,263 contexts with a repeated name |
| InspectorEdits | 800 / 800 | 20,152 caret checks, 95 pieces without Info, 2,061 distinct problems counted per program, 180 selections, 294 unfinished programs, 262 Backspace, 120 Delete and 240 probe actions attempted |

I ran `make fmt`, `make test-quick` with 16 shards, `make ci-test-perf` and `make ci-check`. All passed. The quick suite reported 15,059 cases with zero failures and four existing skips. All ten new or rewritten quick cases ran. Their combined CPU time in the shard reports was 0.277 seconds, before subtracting the old ExplainThis quick case. I did not isolate the extra header assertion in the existing warning example. The largest individual time for the eight quick cases in the twenty-seed groups was 0.196 seconds. The generated edit walk runs only in the full tests. I did not run the whole full suite.

The 39 performance-budget cases passed and 75 scaling families were within limits. The stale-cache controls matched bench/stale.expected byte for byte. I checked the final diff and the call sites after removing the temporary switches. The seed 315 investigation and the final checks took the reading past the suggested 45 minutes.

I read the final changes with their callers. The saved selection test uses a fresh model per choice. The click recorders start empty for each render. Both ProblemSidebar layouts see the same collection. The latest walk reuses static information and syntax only within one edited state. After the walk, neither cursor nor selection is saved. The tests still do not decide if the editor chose the right neighbour at an ambiguous boundary when both views and statics agree on the same wrong choice. The edit generator can land in module syntax. I did not change that syntax, statics, the evaluator, printing, measurement, the worker, or proof or derivation handling.

## Builder index

<details>
<summary>Example and the functions in the form data files</summary>


I extracted these names from the data files and checked the families against
the dispatch. This is a lookup list. I read the individual partial call,
binder, label, type and menu paths and sampled the repeated definitions. I did
not verify every static example or try every builder separately.

The tests named here apply to each listed function of that kind.

* A coloring function must pair a piece of this very template with the
  id in the explanation. Check template_links and the corpus pairing case.
  A missing pair can still pass. The golden for a reached form compares the
  number of pairs and the spelled targets.
* A form builder must fill in the term's children and spell the promised
  construct. Check actual_targets and has_answer. For AppExp check
  partial_call, for TupLabel check right_entry, for Boolean terminals
  check same_boolean. For a two-input operator try `x - x` with distinct
  ids. That swap is still outside the law.
* A group builder must make its specialized form the default and keep
  each generalization selectable. Check default_form, menu_order and
  saved_form. An entirely wrong family can pass all three. Compare the
  corpus goldens and group coverage. Hole and invalid forms need a
  nonempty answer even when there is no target.
* Example's glyph and container functions should make the indicated sort
  with the right children. For each one try rendering the corresponding
  form, including all lazy examples. The edit law forces this for the
  decisions it reaches. It does not compare operator spelling.

* **Example** `mk_tile`, `mk_monotile`, `cons_exp`, `list_concat_exp`, `tuple_extension_exp`,
  `cons_pat`, `seq`, `operand`, `operator`, `exp`, `pat`, `hyp`, `typ`, `tpat`, `mk_list_exp`,
  `mk_list_pat`, `mk_list_typ`, `mk_poly`, `mk_rec`, `arrow`, `unary_minus`, `unary_not`, `plus`,
  `minus`, `times`, `power`, `divide`, `equals`, `not_equals`, `lt`, `lte`, `gt`, `gte`, `fplus`,
  `fminus`, `ftimes`, `fpower`, `fdivide`, `fequals`, `fnot_equals`, `flt`, `flte`, `fgt`, `fgte`,
  `sconcat`, `logical_and`, `logical_or`, `comma_exp`, `comma_pat`, `comma_typ`, `pipeline`,
  `labeled_exp`, `labeled_pat`, `labeled_typ`, `dot_typ`, `ascription_exp`, `deferral`, `typeann`,
  `mk_typfun`, `mk_typabs`, `mk_ap_typ`, `mk_ap_tpat`, `comma_tpat`, `mk_fun`, `mk_ap_exp_typ`,
  `mk_fix`, `mk_ap_exp`, `mk_ap_pat`, `mk_let`, `mk_use`, `mk_tyalias`, `mk_if`, `mk_test`,
  `mk_hinted_test`, `mk_case`, `mk_rule`, `mk_hide`, `mk_eval`, `mk_pause`, `mk_debug`,
  `mk_theorem`, `mk_forall`, `linebreak`, `space`, `mk_example`, `abbreviate`, `comma_list`,
  `tpat_list`, `typ_list`, `zip_colorings`, `named_links`, `links`.
* **AppExp** `funapp_exp_coloring_ids`, `funapp_exp`, `conapp_exp_coloring_ids`, `conapp_exp`,
  `deferred_funapp_exp`, `funaps`, `conaps`, `deferredaps`, `livelitapp_exp_coloring_ids`,
  `livelitapp_exp`, `livelitaps`.
* **AppPat** `conapp_pat_coloring_ids`, `conapp_pat`, `funapp_pat_coloring_ids`, `funapp_pat`,
  `curried_args_phrase`, `curried_funapp_pat`, `curried_funaps`, `conaps`, `funaps`.
* **ArrowTyp** `arrow_typ_coloring_ids`, `arrow_typ_explanation`, `arrow_typ`,
  `arrow3_typ_coloring_ids`, `arrow3_typ`, `arrow`, `arrow3`.
* **AscExp** `ascription_coloring_ids`, `ascription`, `ascriptions`.
* **CaseExp** `case_exp_coloring_ids`, `case_exp`, `case`.
* **DotExp** `dot_coloring_ids`, `dot_exp_form`, `dot_exp`, `module_dot_exp`.
* **FilterExp** `filter_pause`, `filter_eval`, `filter_hide`, `filter_debug`.
* **FixFExp** `single`.
* **FunctionExp** `pat_body_function_exp_coloring_ids`, `function_exp_coloring_ids`,
  `function_exp_explanation`, `function_exp`, `function_empty_hole_exp_coloring_ids`,
  `function_empty_hole_exp`, `function_multi_hole_exp_coloring_ids`, `function_multi_hole_exp`,
  `function_wild_exp_coloring_ids`, `function_wild_exp`, `function_intlit_exp_coloring_ids`,
  `function_intlit_exp`, `function_sintlit_exp_coloring_ids`, `function_sintlit_exp`,
  `function_floatlit_exp_coloring_ids`, `function_floatlit_exp`,
  `function_boollit_exp_coloring_ids`, `function_boollit_exp`, `function_strlit_exp_coloring_ids`,
  `function_strlit_exp`, `function_triv_exp_coloring_ids`, `function_triv_exp`,
  `function_listnil_exp_coloring_ids`, `function_listnil_exp`, `function_listlit_exp_coloring_ids`,
  `function_listlit_exp`, `function_cons_exp_coloring_ids`, `function_cons_exp`,
  `function_var_exp_coloring_ids`, `function_var_exp`, `function_labeled_exp_coloring_ids`,
  `function_labeled_exp`, `function_tuple_exp_coloring_ids`, `function_tuple_exp`,
  `function_tuple2_exp_coloring_ids`, `function_tuple2_exp`, `function_tuple3_exp_coloring_ids`,
  `function_tuple3_exp`, `function_ctr_exp_coloring_ids`, `function_ctr_exp`,
  `function_ap_exp_coloring_ids`, `function_ap_exp`, `functions_empty_hole`, `functions_multi_hole`,
  `functions_wild`, `functions_int`, `functions_sint`, `functions_float`, `functions_bool`,
  `functions_str`, `functions_triv`, `functions_listnil`, `functions_listlit`, `functions_cons`,
  `functions_var`, `functions_tuplabel`, `functions_tuple`, `functions_tuple2`, `functions_tuple3`,
  `functions_ctr`, `functions_ap`.
* **HintedTestExp** `hinted_test_exp_coloring_ids`, `hinted_test_exp`, `tests`.
* **HoleTemplate** `empty_hole_template`, `multi_hole_template`.
* **IfExp** `if_exp_coloring_ids`, `if_exp`, `ifs`.
* **LabelTerm** `label`, `labels`, `module_member`.
* **LetExp** `pat_def_body_let_exp_coloring_ids`, `pat_def_let_exp_coloring_ids`,
  `let_base_exp_coloring_ids`, `let_base_exp_explanation`, `let_base_exp`,
  `let_empty_hole_exp_coloring_ids`, `let_empty_hole_exp`, `let_multi_hole_exp_coloring_ids`,
  `let_multi_hole_exp`, `let_wild_exp_coloring_ids`, `let_wild_exp`, `let_int_exp_coloring_ids`,
  `let_int_exp`, `let_sint_exp_coloring_ids`, `let_sint_exp`, `let_float_exp_coloring_ids`,
  `let_float_exp`, `let_bool_exp_coloring_ids`, `let_bool_exp`, `let_str_exp_coloring_ids`,
  `let_str_exp`, `let_triv_exp_coloring_ids`, `let_triv_exp`, `let_listlit_exp_coloring_ids`,
  `let_listlit_exp`, `let_listnil_exp_coloring_ids`, `let_listnil_exp`, `let_cons_exp_coloring_ids`,
  `let_cons_exp`, `let_var_exp_coloring_ids`, `let_var_exp`, `let_tuple_exp_coloring_ids`,
  `let_tuple_exp_explanation`, `let_tuple_exp`, `let_tuple2_exp_coloring_ids`, `let_tuple2_exp`,
  `let_tuple3_exp_coloring_ids`, `let_tuple3_exp`, `let_ctr_exp_coloring_ids`, `let_ctr_exp`,
  `let_conap_exp_coloring_ids`, `let_conap_exp`, `let_funap_exp_coloring_ids`, `let_funap_exp`,
  `let_curried_funap_exp`, `lets_curried_funap`, `lets_emptyhole`, `lets_multihole`, `lets_wild`,
  `lets_int`, `lets_sint`, `lets_float`, `lets_bool`, `lets_str`, `lets_triv`, `lets_listlit`,
  `lets_listnil`, `lets_cons`, `lets_var`, `lets_tuple`, `lets_tuple2`, `lets_tuple3`, `lets_ctr`,
  `lets_conap`, `lets_funap`.
* **ListExp** `list_exp`, `cons_exp_coloring_ids`, `cons_exp`, `concat_exp_coloring_ids`,
  `list_concat_exp`, `listlits`, `listcons`, `listconcats`.
* **ListPat** `listlit_pat`, `cons_base_pat_coloring_ids`, `cons_base_pat_explanation`,
  `cons_base_pat`, `cons2_pat_coloring_ids`, `cons2_pat`, `listlit`, `cons`, `cons2`.
* **ListTyp** `list_typ_coloring_ids`, `list_typ`, `list`.
* **OpExp** `unop_exp_coloring_ids`, `unop_explanation`, `bool_unary_not_exp_coloring_ids`,
  `bool_unary_not_exp`, `int_unary_minus_exp_coloring_ids`, `int_unary_minus_exp`,
  `binop_exp_coloring_ids`, `binop_explanation`, `int_plus_exp_coloring_ids`, `int_plus_exp`,
  `int_minus_exp_coloring_ids`, `int_minus_exp`, `int_times_exp_coloring_ids`, `int_times_exp`,
  `int_power_exp_coloring_ids`, `int_power_exp`, `int_divide_exp_coloring_ids`, `int_divide_exp`,
  `int_lt_exp_coloring_ids`, `int_lt_exp`, `int_lte_exp_coloring_ids`, `int_lte_exp`,
  `int_gt_exp_coloring_ids`, `int_gt_exp`, `int_gte_exp_coloring_ids`, `int_gte_exp`,
  `poly_eq_exp_coloring_ids`, `poly_eq_exp`, `poly_neq_exp_coloring_ids`, `poly_neq_exp`,
  `float_plus_exp_coloring_ids`, `float_plus_exp`, `float_minus_exp_coloring_ids`,
  `float_minus_exp`, `float_times_exp_coloring_ids`, `float_times_exp`,
  `float_power_exp_coloring_ids`, `float_power_exp`, `float_divide_exp_coloring_ids`,
  `float_divide_exp`, `float_lt_exp_coloring_ids`, `float_lt_exp`, `float_lte_exp_coloring_ids`,
  `float_lte_exp`, `float_gt_exp_coloring_ids`, `float_gt_exp`, `float_gte_exp_coloring_ids`,
  `float_gte_exp`, `float_eq_exp_coloring_ids`, `float_eq_exp`, `float_neq_exp_coloring_ids`,
  `float_neq_exp`, `bool_and_exp_coloring_ids`, `bool_and_exp`, `bool_or_exp_coloring_ids`,
  `bool_or_exp`, `str_concat_exp_coloring_ids`, `str_concat_exp`, `bool_un_not`, `int_un_minus`,
  `int_plus`, `int_minus`, `int_times`, `int_power`, `int_divide`, `int_less_than`,
  `int_less_than_equal`, `int_greater_than`, `int_greater_than_equal`, `float_plus`, `float_minus`,
  `float_times`, `float_power`, `float_divide`, `float_less_than`, `float_less_than_equal`,
  `float_greater_than`, `float_greater_than_equal`, `float_equal`, `float_not_equal`, `bool_and`,
  `bool_or`, `string_concat`, `poly_equal`, `poly_not_equal`.
* **ParamTPat** `param_tpat`, `param_tpats`.
* **PipelineExp** `single`.
* **PolyTyp** `poly_typ`, `poly`.
* **RecTyp** `rec_typ_coloring_ids`, `rec_typ`, `rec_`.
* **SeqExp** `seq_exp_coloring_ids`, `seq_exp`, `seqs`.
* **SumTyp** `sum_typ_nullary_constructor_def`, `sum_typ_nullary_constructor_defs`.
* **TerminalExp** `bool_exp`, `bool_exps`, `int_exp`, `int_exps`, `sint_exp`, `sint_exps`,
  `nat_exp`, `nat_exps`, `float_exp`, `float_exps`, `string_exp`, `string_exps`, `var_exp`,
  `var_exps`, `livelit_name_exp`, `livelit_name_exps`, `ctr_exp`, `ctr`.
* **TerminalPat** `sintlit_pat`, `intlit_pat`, `floatlit_pat`, `boollit_pat`, `strlit_pat`,
  `var_pat`, `ctr_pat`, `intlit`, `sintlit`, `floatlit`, `boollit`, `strlit`, `var`, `ctr`.
* **TerminalTyp** `var_typ`, `var`.
* **TestExp** `test_exp_coloring_ids`, `test_exp`, `tests`.
* **TupLabelExp** `labeled_exps_coloring_ids`, `labeled_exp`, `labeled_exps`.
* **TupLabelPat** `labeled_pats_coloring_ids`, `labeled_pat`, `labeled_pats`.
* **TupLabelTyp** `labeled_typs_coloring_ids`, `labeled_typ`, `labeled_typs`.
* **TupleExp** `tuple_exp_explanation`, `tuple_exp`, `tuple_exp_size2_coloring_ids`,
  `tuple_exp_size2`, `tuple_exp_size3_coloring_ids`, `tuple_exp_size3`,
  `tuple_extension_exp_coloring_ids`, `tuple_extension_exp`, `tuple_extensions`, `tuples`,
  `tuples2`, `tuples3`.
* **TuplePat** `tuple_pat_explanation`, `tuple_pat`, `tuple_pat_size2_coloring_ids`,
  `tuple_pat_size2`, `tuple_pat_size3_coloring_ids`, `tuple_pat_size3`, `tuple`, `tuple2`, `tuple3`.
* **TupleTPat** `tuple_tpat`, `tuple_tpats`.
* **TupleTyp** `tuple_typ_explanation`, `tuple_typ`, `tuple2_typ_coloring_ids`, `tuple2_typ`,
  `tuple3_typ_coloring_ids`, `tuple3_typ`, `tuple`, `tuple2`, `tuple3`.
* **TyAliasExp** `tyalias_base_exp_coloring_ids`, `tyalias_exp`, `tyalias_exps`,
  `param_tyalias_exp`, `param_tyalias_exps`.
* **TypAbsTyp** `typabs_typ`, `typabs`.
* **TypAnnPat** `typann_pat_coloring_ids`, `typann_pat`, `typann`.
* **TypAppExp** `typfunap_exp`, `typfunaps`.
* **TypFunctionExp** `typ_fun`, `typ_funs`.
* **TypParamApTyp** `typ_param_ap`, `typ_param_aps`, `deferred_typ_param_ap`,
  `deferred_typ_param_aps`, `typ_args`, `typ_argss`.
* **UseExp** `single`.
* **VarTPat** `var_typ_pat`, `var_typ_pats`.

</details>
