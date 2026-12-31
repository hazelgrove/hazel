# Inspector and ExplainThis

## For the maintainer

* In `f(1, _)`, ExplainThis makes a link for the supplied arguments with a fresh id. No tile has that id. Hover asks the editor to keep just that key, which removes every highlight. Click asks it to jump nowhere. Even `f(_)` gets this link. Read on 571fd233fa and origin/dev. The golden records only the function and the underscore. The random test reads a separate hand-built map for this case, skipping the actual links.
* A table projector can report an error. The raw list includes it, but the grouped collection used by **both** sidebar layouts drops the entire category, including its count. Read on both branches. The test called “Projector errors surface as problems” injects one into the raw context and stops there. A failed table must survive an edit to exercise this in an editor. A fresh table needs valid input to open.
* In `(a=1,b=2)` the example for the second equals sign would accept a link to the first field. It asks only whether the group is LabeledExp. The random test never supplies an indicated tile. In `let x=1 in let x=true in x`, finding one row by prefix does not rule out a second, stale x.
* “Does not crash” accepts silence. The default seed gave 18 NoDoc decisions. Also, a successful decision can still fail when the actual view forces examples and lays out the menu.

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

* CodeWithStatics.Model.get_cursor_info supplies three answers. Indicated.inner, indicated and label_to_dot choose the inner neighbour and attach a field name to its dot. for_decoration skips space, for_index keeps a fallback, direction and index project it. ci_of borrows context at secondary syntax. presented_here, presented and presented_ci redirect to errors and tuples. entry_value asks Any.value_at_label for the value. ProblemCollection.ActiveRow tries `p.z` on either side of the dot. Try a space surrounded by comments with no proxy. Parent searches need a strict ancestor, including through wrappers.
* Cursor.empty, map, map_opt, with_actions and indicated_id keep the same pieces while adapting actions. CodeEditable supplies the lazy implied hole. Page uses info for context and colors. Sidebar passes info and indicated_id to ExplainThis. CursorInspector.info_for_view uses inspected unless editable quiver supplies a hole. Test_ImpliedHole distinguishes read-only. view puts static errors before projector errors, projector_error_inspector forces red. Try a projector with both.
* CursorInspector.inspector_view, view_of_info and term_view set severity and append a warning once. cls_view names projectors and label holes, ctx_toggle opens context. warning_view gives a tooltip and ends sidebar sentences. See a_warning_hides_no_type and warnings switched off. Try the header's class independently of the status.
* div_err, div_ok, div_ok_or_neutral, code_box_container, code, colon_prefix, code_view_settings, view_any, view_type and view_typ_name keep punctuation, marks, tags and binder links. Test_CursorInspector.inspect follows links and checks propagation. A sidebar type should have no leading colon. token_view, label_view, member_view, name_list_view, label_list_view and parts_view keep names in order, types separate and note titles whole. Try an invalid label with two suggestions.
* invalid_label_view, duplicate_label_view, introduced_labels_parts, hidden_label_view, lifted_view and for_label_view explain missing, repeated or inferred labels. common_ok_view distinguishes expected, equal, consistent and inconsistent types. core_mark_err_view with shape_mismatch and expectation_view chooses a shape error, stopped comparison or type pair. See tuple pattern and label examples. label_not_found_view, label_info_view and entry_view distinguish a bad field from a good field with its value's type. Try `(a=1,b=true)` at both names.
* TypeReadings.together, own, is_label, common, available and marked choose which types share names and which are visible. introduced, reordered and lifted_ty_exp follow recorded label inference. exp and pat prefer the mark and require matching message sorts. Test_TypeProj is a second consumer, so agreement alone cannot catch a wrong reading. exp_view, exp_mark_err_view and inexhaustive_view show the primary error and missing case. pat_view and pat_marks_err_view keep redundancy beside another error. Try a redundant ill-typed pattern. No empty or internal diagnostic should pass as an answer.
* typ_view chooses typ_ok_view or typ_mark_err_view. entry_depends_on_itself and underdetermined_typ_view distinguish circular and unresolved entries. tpat_view names the binder and kind. See type parameter delimiter and shadowed alias examples. mod_view, sig_view and mpat_view have separate broken-item examples. I left these and the derivation branch alone.

### Context

ContextInspector.view gates on settings and info. ctx_view and ctx_sorts_view display visible entries in binding order, filtering shadowed and stepper names before computing shared disambiguation. typ_of distinguishes constructor types. context_entry_view with view_tvar_entry, own_type, alias_view and jump_to shows one binding and goes to its site. Tree(a,b) tests stripping exactly the alias's own recursive binder, Other tests keeping a foreign one. Try clicking every row after shadowing.

### Problems

* ProblemCollection.nearest_measured_id and make_problem_context locate the editor, fold ancestor and line, classify marks and holes and apply the warning setting. collect_category makes structural messages including missing shards, static messages and projector messages. collect_all_problems concatenates. make with collect_source deduplicates by id and category, first source wins, sorts within source, aggregates counts. See Collect, Make and NearestMeasuredId including two errors under one fold.
* ProblemSidebar.problem_status_view shares the inspector renderers, warning-only first. problem_row and row_view choose content, active and expanded classes. line_num_view and jump_to use the visible ancestor. ScrollIntoViewHook mounts on the active row. ActiveRow counts marked rows, Stops exercises navigation. Try clicking a hidden error and checking the ancestor. nav_btn chooses direction. section_view, legend_view and view with group_has_problems and render_group hide empty categories, collapse by label and switch between grouped and position order. Try three errors across categories in reverse source order. SidebarModel.Settings.category_cls, category_label, category_short_label, category_badge_severity, category_badge_cls, category_badge_label, category_row_cls and category_section_cls must agree with the count. Try a single projector error.

### ExplainThis

* ExplainThisModel.get_form_in_group, get_selected_option, get_options and get_form_and_options choose the first form by default, tolerate stale choices and offer only anchored alternatives in reverse order. get_explanation_feedback and get_example_feedback read the first matching saved vote. ExplainThisUpdate.set_update toggles one vote, open state or group choice. feedback_view, explanation_feedback_view and example_feedback_view send those actions. Try voting twice, voting on another example, and reloading a renamed form. No persistence round trip tried.
* entry_at_eq and indicated_labeled_entry resolve an actual equals tile or a singleton. decide dispatches the user term. get_message_exp unwraps expression parentheses and projectors. curried_spine, nth_rep_id, binder_names and bypass_parens_typ identify the referenced children. Tuple indexes follow length checks. get_specificity_level, at_specific_level, get_message, message_single and leveled select a form and substitute fallback links. See folded binder, implicit poly, labeled entries and swept_docs. Try the actual second target and a saved fallback.
* ExplainThisForm.singleton, Simple.to_group and Simple.mk_2 build groups and pair placeholders. Example.mk_tile, mk_monotile, operand, operator and the individual sort and glyph builders make the pieces. operand rejects a non-operand. space, linebreak, abbreviate and mk_example format and lazily read examples. comma_list, tpat_list, typ_list, zip_colorings, named_links and links pair repeated pieces. Try mismatched lengths. The pairing example checks only membership on the template side.
* The data modules supply form, coloring, explanation and example builders. TerminalExp, TerminalPat, TerminalTyp, VarTPat and LabelTerm should retain spelling and kind (float and type-name examples). HoleTemplate and Hole variants should distinguish empty and broken. FunctionExp, LetExp, AppExp, AppPat, Tuple and List families should attach each child at every menu level (goldens). TupLabel, Dot, AscExp, TypAnnPat, ArrowTyp, PolyTyp, RecTyp, ParamTPat, TupleTPat, TypAbsTyp, TypFunctionExp, TypAppExp, TypParamApTyp, SumTyp and TyAliasExp should name the written children (parameterized types and labels). OpExp, PipelineExp, CaseExp, SeqExp, IfExp, FilterExp, TestExp, HintedTestExp, FixFExp, UndefinedExp and UseExp should preserve operand roles. Try two operands with the same spelling and distinct ids. I read the dispatch and sampled builders, not every example's prose.
* memo_parse caches fenced code. mk_translation_doc with translate_inline and translate_block, mk_translation, code_node, highlight and mk_explanation turn links into hover and jump targets. ColorSteps.empty, get_color and to_list reuse a color per id. color_map_of, narrow_color_map and get_color_map project those targets into Page. See One, All, absent id and hidden sidebar cases. view, section, view_doc, expander_deco and example_view render a title, template, options and live examples. The menu takes the head of each option segment. Try forcing every reachable view. Deduction-specific paths are outside this reading.

## Ten changes chosen before running

One temporary build. Each Node process enabled just one change. Each row names the group I ran. Seed 42 first with `-e` and the quick filter, then 43 and 44 for survivors. I also ran the slow ExplainThis property on all three seeds. The old slow CursorInspector cases read only status nodes and cannot see the header. I reserved the single whole quick run for the final clean build, so survival here means in the named groups. Removed the saved patch with git apply -R.

| Change | Group | Before |
| --- | --- | --- |
| 1 Give a warning the OK header | CursorInspector | missed |
| 2 Omit the type colon | CursorInspector | warnings switched off |
| 3 Show shadowed entries | ContextInspector | missed |
| 4 Reverse binding order | ContextInspector | missed |
| 5 Use the first field at any equals | ExplainThis | missed |
| 6 Negate the displayed Boolean | ExplainThis | missed |
| 7 Start at the least specific form | ExplainThis | missed |
| 8 Reverse each category's order | ProblemCollection | missed |
| 9 Reverse the flat list | ProblemCollection | missed |
| 10 Omit warnings even when enabled | ProblemCollection | the warning message |
