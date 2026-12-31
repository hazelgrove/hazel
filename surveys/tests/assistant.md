# The reading of the tests

## A page for the maintainer

The promise is that a tool makes the edit a person asked for, preserves everything else and explains a refusal without changing the editor.

I tried these against the corresponding original code from origin/finish/modules-end at 571fd233fa through AgentToolExec with seed 42. Later trials include earlier repairs. Each fault is also in origin/dev by inspection of the corresponding code. I did not run a second build of dev.

1. **A successful call can leave the board unreadable.** Run `set_active_task("x")` on an empty board. The next active-task read raises `Active task not found: x`. WorkbenchView makes this read. The decoder tests stop at the action. Selection now checks membership before writing either a task or a step in 58de7969ef. This prevents new bad selections. It does not migrate old saved boards.
2. **An edit still ran in Plan mode.** On `let x = 1 in x`, a received update_definition of x to 2 succeeded. AgentSend filtered what was sent to the model, while AgentToolExec did not recheck the reply. Also, four board mutations including delete_task were offered in Converse despite ChatBottomBar.re:664. The old registry golden recorded the omission. 474b1d6a2d applies one predicate at both ends, including individual toggles. I kept the settings category Other for those four tools.
3. **A new plan can erase an old one.** Create x with description “first”, then create x with “second”. The board shows “second”. A title is the declared unique key. Creation now refuses reuse in 4e5ed0dd6f. Updating is a separate tool.
4. **A numbered edit changes the wrong definition.** In `let x = let z = 0 in let y = 1 in y in let x = let y = 2 in y in x`, set `x/y#1` to 3. The 2 changes. Hazel sorted by y's index under its own parent. The two indices do not share a parent. b166e6f77f compares the indices from the root down to the first difference. The existing examples only compared siblings.
5. **A bad address turns into permission to edit the boundary.** On `1`, insert_before with code `let a = 2 in` and path `[]` produced `let a = 2 in` followed by 1. de7c0f8802 rejects an optional string of the wrong type. This also covers optional workbench updates. Omission and the previously accepted empty string still select the boundary.
6. **Adding a pin edits the source.** Select all of `let a = 20+-47 in` followed on the next line by `let b = 2 in b`, then place a probe on b. The selection is cleared and the unrelated definition becomes `20+ -47`. The handler was materializing the entire program. 479e5ac8d9 keeps the editor for probe and statics actions, updating the zipper and its pin-dependent syntax. Syntax projectors still materialize when applied. On a selection of `let x = 20+-47 in x`, even `remove_syntax_projector(paths=[])` produced `let x = 20+ -47 in x`. b4a2a5f362 applies the existing “no path produced a change” refusal to empty target lists too.
7. **The preview can say nothing changed, or show a deletion for a rename.** In `let x = 1 in x`, change the body to 2 or delete the body. Both sides showed `let x = 1 in`. Rename x to y and the new side is absent. Delete the clause and the entire preview is absent. 8c32eb8cea shows whole programs for edits that can change the body or name. This can make previews larger. A deleted clause needs only its old side, even when a later binding inherits its path. On `1`, insert_before of `let a = 2 in` without a path had no preview and left the active step's tool history empty. 4101b09eab includes that insertion in both places.
8. **A completed or failed step remains active.** With steps s1 then s4 the next call can mark s1 again. At seed 42 both actions left s1 active instead of s4 in a five-step plan. They chose the next pending step before recording the result. b521a49b85 uses the updated plan for both.
9. **An unrelated space is still inserted.** In `let x = 0 in (a="")`, set x to 2. The tool also changes the body to `(a= "")`. Hand paste leaves it alone. The shared spacing pass is discussed below. I did not change it.
10. **A refusal names the opposite action.** On an empty board, mark_active_task_incomplete said “No active task to mark complete”. 526cf9ecf6 corrects the verb.

The independent checks needed are the whole expected source read afresh, the binding actually changed and its neighbours, the old and new text the user sees, and what remains reachable after each command. Rendering alone cannot distinguish a lost probe or a stale task pointer.

## What ran before planting

I used origin/finish/modules-end at 571fd233fa. I ran the matching groups including slow cases with QCHECK_SEED=42. Alcotest ran 514 tests. Test_AgentTools has 292 fixed examples and no generated laws. Test_TypingOrder's Typing Order: Agent contains the following three laws. Counts are the runner's full draws, with additional quick draws shown separately.

| Property | Compared / drawn | Quick | Excused | Blind spot |
|---|---:|---:|---:|---|
| large member on either side | 12/12 | 3 | 0 | substring order after removing whitespace, extra copies and unrelated edits can pass |
| edited tokens survive typing | 100/100 | 5 | 0 | Menhir and typing judge one definition in `let a = 1 in a` |
| preview shows submitted fragment | 100/100 | 8 | 0 | compares text and remolding, never calls the diff producer |

I read the generators. In those 212 draws there were zero user selections, existing probes, renames, deletes, Backspaces, batches, rejected paths or board changes. The member law draws a fixed two-member module every time. The preview can draw an incomplete clause, a member or a type hole. The generator of expressions draws eight operator or keyword choices. The partial lookups in the judges fail the case on None. No assumption drops a draw. The examples for inserting around a binding and the law of member order ask overlapping questions. A whole expected program is stronger than relative order.

### Exceptions read in Test_AgentTools

Counts here are source call sites, not dynamic counts. None discard a random case.

* 136 check_rendered calls normalize horizontal edges and whitespace. Tolerable for layout, too wide for changed spaces in strings or comments. 17 check_rendered_exact calls still strip the ends. Check the complete text where spaces matter.
* Nine expect_any_failure calls accept `Error(_)`, including seven bad paths and two bad types. Six expect_composition_failure calls allow any composition reason. Too wide. A selection failure or the wrong explanation could replace the intended refusal. The 13 calls to expect_failure_mentioning require a particular clue.
* Five sequential cases at lines 2675–2775 only require Ok at the indicated step. The reserved-binder checks at 4757 and recovery at 5987 also allow any Ok. Justified for the narrow question of acceptance, insufficient for the edit promise.
* At 3492 and 3541 the required-field loops ignore tools outside the six path and six probe/statics names respectively. Justified for the optional path of inserts, too narrow a sample for paths on context and syntax tools. At 4559 the fallback for missing numbered ids excuses zero because both have just been asserted present.
* run_insert_at_program_boundary at line 45 repeats the handler's Move, introduction, error count and formatting. No cases skipped, but a different choice in the handler is invisible. The static checks themselves count errors. Trading an old error for another can pass. That is an edit policy question even with a perfect test of the count.

## Function tour before the changes

These are reads of the named functions and their consumers. The test names identify a witness or, where missing, the comparison needed. Local recursive steps are grouped with their entry point. Data declarations in CompositionActions and HighLevelNodeMapModel carry the action variants and node links.

### From the call to the result

* ToolJsonDefinitions exports each tool and its description. CompositionUtils.tools combines ViewTools expand/collapse, ProbeTools, StaticsTools and SyntaxProjectorTools place/remove/toggle, EditTools update of definition/body/pattern/binding clause, delete of body/clause and insert before/after, and WorkbenchTools create, set/unset, complete/incomplete/fail, add, reorder, update and delete. docs_tools adds DocsTools.read_docs only for a nonempty DocPacks.all. ToolJsonDefinitions tests object shape, uniqueness, registry coverage and some required keys.
* AgentToolUtils.function_string_field, get_name and get_description read the offered functions. registry, category_of_tool and names_with_gating give settings and AgentUpdate their edit, overlay and workbench lists. Four update/delete board tools are deliberately registered as ungated under Other. A registry coverage check cannot decide whether Converse should allow those edits.
* CompositionUtils.action_of and action_of_editor choose docs, a typed action or Failure. get_optional_string selects an optional argument. syntax_projector_kind_of_string rejects refractors. CompositionUtils.action_of has 33 examples. Missing comparison is malformed optional input versus explicit omission.
* AgentToolCallHandler.update routes structural edits to Editor.Update, boundary pastes directly, board and context changes through ChatSystem, and overlay changes to apply_overlay_action. elaborated_of_syntax supplies shape data for projectors. A list can partially succeed. Probe and statics callbacks return Some even for idempotent operations. Empty lists can succeed. WithProjectors and StaticsRefractor exercise primitives. A tool round trip is needed.
* AgentSend.tool_allowed_in_mode filters enabled_tools at send time. AgentUpdate changes disabled_tool_names for a name or a settings category. AgentResponse.handle_llm_response folds calls over the updated cell and model, then appends the results in order. AgentControlFlow tests the filter and AgentMultiTool tests the fold. Neither exercises a tool arriving after its switch is turned off.
* AgentToolExec.execute_one_tool_call decodes, dispatches, and returns the new cell and message. report_tool_exn logs exceptions. add_tool_result_to_active_subtask records editor and context calls. mk_diff selects the edit or prints both overlay states. mk_segment_snapshots saves whole text. AgentMultiTool checks order, stopping and skipped replies. A comparison against the actual editor is missing.
* AgentToolResult.snapshot_text, migrate_snapshots, diff_of_sexp and tool_result_of_sexp read legacy fields. mk_skipped labels later skipped calls. segment_of_text restores timeline text and segment_of_diff_text tries fragment sorts before backup loading. AgentPersist, AgentHardening, AgentMultiTool and the preview law exercise these paths.

* ToolCallSummary.of_tool_call uses get_field, get_string_field and get_string_list_field to choose a category, jump paths, persistence and short caption. category_class styles the result. join_paths and paths_signifier show two names plus the remaining count. paths_signifier_with_kind adds the widget name. truncate_free_text limits titles to 40 bytes. display_name_for labels an insertion with no path simply “insert”. Test_AgentUX checks these cases. By reading, the summary treats an empty string as a supplied path, unlike the decoder. It also skips nonstrings inside lists which the decoder rejects. I did not test the displayed summary of a refused call.
* ToolResultView.re:220 shows a missing diff as “no diff to display”. Message.re:471 writes a one-sided deletion as a null diff in exported JSON even though the view can render the old side. The exported before and after snapshots remain. I read this difference and left the export format unchanged.

### Resolving a name

* HighLevelNodeMap.build uses nearest_form, top_level_term_of and get_oldest_ancestor to find a root from the caret. exp_to_info, typ_to_info and child_expressions_of_exp feed build_children. init_node and add_child give definitions children and continuations siblings. mk_name delegates to mk_name_from_pat, mk_name_from_tpat and mk_name_from_mpat. HighLevelNodeMap and AscribedBindings check named trees. Missing comparison is the same tree from different selections.
* id_of, find, id_to_name, parent_id_from_path, parent_id_of, parent_of, children_of, siblings_of and gather_top_level expose the tree. sibling_idx_of and build_siblings_and_trim number siblings and remove the dummy prefix. lowest_enclosing_node_of and node_of_cursor locate the edited scope. NestedDefinitions and FnSugar exercise scope, but a wrong cursor can also change which static errors count.
* split_path, split_disambiguator, id_path_to_name_path, matches_for_path and sort_ids_in_program_order feed path_to_id_opt, path_to_id and path_to_node. RenameAndPathSafety checks shadowing on one level. ambiguous_path_message, closest_valid_path_to_ill_path, unique_suffix_match and all_path_strings supply retry hints checked by InvalidPaths. binding_id_to_syntax_projector_target_id and path_to_syntax_projector_target_id_opt must point at the definition for overlay placement.

### Editing

* CompositionGo.go and go_with_editor_statics feed Local.go and composition_dispatch. mk_statics_with and mk_statics provide fallback information. edit_dispatch chooses get_inner_term_id, is_module_member and member_body_error, then overwrite_term, destruct, insert_term or insert_member with split_members. See UpdateDefinition, UpdateBody, UpdatePattern, UpdateBindingClause, Insert, Delete and ModuleMembers. segment_of_term and get_diff must show the same target on both sides.
* edit_action_to_static_error_scrutiny and static_error_check compare errors in GeneralTreeUtils.subtree_of using recorded ancestors. StaticErrorRejection tests increased counts. GeneralTreeUtils.pattern_bindings, name_occurs_within and update_use_sites_of_pat must match binders in order, reject capture and rewrite old lexical uses only. See GeneralTreeRefs and RenameAndPathSafety. Failure to select or retype a use silently keeps the old text.
* introduce tries fast parsing and introduce_slow recovers with a size limit. split_separators, edge_ws and ws_secondaries preserve separators. splice reuses ids, filters pins, calls pad_fusing_edges and settles. PasteFunnel and the token law check the resulting syntax. binder_follows, reserved, tokens_of_code, find_reserved_binder, keyword_note, reserved_word_note, parse_hint and reserved_binder_garbage distinguish keyword mistakes from legal mentions. See PasteFunnel and AgentHardening.
* is_linebreak, is_binding_tile, linebreak and normalize_runs implement normalize_top_level_whitespace. is_semi, is_space, is_mod_body and clean_member_separators support normalize_member_whitespace and normalize_module_bodies. normalize_top_level compares old boundaries. WhitespaceNormalization and AgentHardening ask that unrelated gaps survive.

### Context and workbench

* AgentContext.init, add_paths, remove_paths, freshen_paths and update track expansions by name. CompositionView.zipper_for_agent_context keeps ancestors visible. def_id_of_binding, collapse_definitions, collapse_terms, is_term_folded and fold_terms fold the rest. projector_to_segment, print_segment, print_zipper, print and segment_for_agent_context serve previews and AgentUtils. AgentContext and CompositionView.print_zipper cover examples. Repeated expands append duplicates.
* AgentWorkbench SubtaskUtils and TaskUtils mk, json_to_subtask, json_to_task, find_subtask, find_task, is_active, is_completed, is_failed, subtask_to_pretty_string and task_to_pretty_string connect JSON and the visible board. ordered_subtasks_of, get_incompleted_subtasks, get_next_incomplete_subtask_title, set_first_subtask_as_active, active_subtask and write_subtask maintain progress. sorted_task_dict, init, active_task, displayed_task and active_task_to_pretty_string serve the view and prompt. Agent UX checks completion and next steps.
* Both write_task layers rely on assert_no_duplicates_in_ordering, assert_all_subtasks_from_ordering_exist_in_map and assert_all_subtasks_from_map_referenced_in_ordering. They check a permutation, not the active pointer. set_active_subtask_dispatch and update handle UI expansion, tool history and backend transitions. Missing law is that creation, selection, rename and deletion leave exactly the intended reachable tasks.
* Prompt data is peripheral. DocPacks.lookup, topic_lines and topic_names serve read_docs. ProjectorCatalog.livelit_line and uniq_livelit_lines feed both blurbs. CompositionPrompt.self assembles the syntax notes, examples and session guidance. CompactionPrompt.agent_prompt_excerpt and mk_system_prompt include guidance in compaction. I did not test model compliance or network calls.

### Where I looked for exceptions and loops

I read nearest_form and its callers in HighLevelNodeMap. The search moves by character, changes from left to right only once, and stops on a missing right move. This depends on Move.by_char making progress on success. I did not prove that for every zipper. In closest_valid_path_to_ill_path the two partial list operations are guarded by the nonempty case. split_disambiguator checks positivity before the one-based index is converted. The long repeated path example now has to return the path and “not found”, so an exception from the list operations is no longer an acceptable failure.

In CompositionView.fold_terms both a failed selection and a failed fold consume an id. The function can leave a requested term visible, but it cannot retry the same list indefinitely. In CompositionGo.introduce the fallback enters introduce_slow once. The 30,000 byte limit applies to recovery, not the fast path. I ran the oversized chunk and compact sum recovery examples. I saw no hang. I did not stress deeply nested programs or corrupt syntax caches. The exception I reproduced was the reachable workbench lookup on the first page.

## Planned switches

Chosen before the baseline run. Reverse numbered matches, omit reference rewriting, omit fusion padding, reuse old diff text, prepend at the end, skip probe removal, skip collapse, ignore an insert_before path, leave the old name in subtask ordering and leave the deleted task active. I use the detailed ten-switch limit and rerun survivors at two further seeds.

## What the planted mistakes showed

I built all ten switches together, enabled one per process and reversed the patch. I used group filters and -e. In this runner -e still printed multiple failures. These are the first failing examples at seed 42. Only survivors ran again, at 137 and 941. The surviving switches ran against fixed examples. The extra seeds provided no new draws. For the padding omission 181 quick tests ran at each seed, covering paste, definition and body updates, inserts, sequential edits, hardening and whitespace. For each of the diff, boundary and probe omissions 133 tests ran at each seed, covering hardening, multi-tool replies, UX, control flow, persistence, projectors and boundary insertion. For stale deletion 139 ran at each seed, covering UX, multi-tool replies, control flow and decoding. These counts describe the selected groups only. In particular I did not inject faults into the three Typing Order laws.

| Change | Witness before |
|---|---|
| reverse the sorted matches | ModuleMembers 27, also HighLevelNodeMap 3 |
| leave references unchanged | UpdatePattern 1 |
| skip pad_fusing_edges in splice | survived, including Insert 9 on the bare hole |
| use old segment on both sides of AgentToolExec diff | survived |
| move to end for boundary Before | survived |
| return original zipper for remove_probe | survived |
| ignore Collapse | AgentContext 4 |
| discard a supplied insert_before path | CompositionUtils.action_of 5 |
| keep stale ordering on subtask rename | Agent UX 22 |
| keep active pointer when deleting task | survived |

At seed 42 I switched each mistake back on separately in a second combined build and ran the relevant quick examples or laws. **Five missed before, zero missed now.** These were the witnesses, in switch order.

1. AgentContract 6 compares the actual occurrence with a program read whole.
2. UpdatePattern 1 still sees the stale use.
3. AgentContract 0 got `let x = 1 inx` immediately after the splice. Materialize.all calls SpaceNormalize.go later, so the old bare-hole example sees a space anyway. This is a check of an intermediate contract. I did not establish a final editor difference for this mutation.
4. AgentContract 2 expected the changed body.
5. InsertAtProgramBoundary 0 now runs the actual handler. I removed the copy from the test helper.
6. AgentContract 10 compared the pins left after removal.
7. AgentContext 4 still sees the uncollapsed path.
8. CompositionUtils.action_of 5 still sees a boundary action instead of an addressed insertion.
9. The generated rename and deletion sequence fails at rename.
10. The same sequence fails on the active pointer after deletion.

I removed all switches with the reverse of their saved patches. I reserved the single whole quick run for the clean branch. I did not run the entire quick suite on each mutant.

## The stricter checks

The generated laws in Test_AgentContract go through AgentToolExec, including decoding and result production. They fail on a missing setup, refusal of an expected success, a missing preview or an exception. They do not use assumptions. The reported full draws exclude the smaller quick check.

* A numbered edit changes just its designated occurrence. I paired the existing agent expression generator (Test_TypingOrder.re:4345) with a choice of occurrence and zero to three preceding siblings. No existing generator promises two parents of the same name with children of the same name at controlled indices. Menhir reads both the intended program and the clause in the preview with a body supplied. The term comparison from Test_MenhirFuzz.re:17 ignores parentheses and projectors. There are no projector choices here. It does not check comment spelling. At seed 42, 36/36 compared, 30 with different sibling indices. Before b166e6f77f, `x/y#2` with two preceding siblings and replacement `64*-20` changed the first y.
* Pin tools must give the same pins as a hand gesture and preserve the program and selection. At seed 42, 30/30 compared. Each draw exercises both probe and statics placement in a chosen order on two lines, then removes the second pin group. My first attempt expected one pin per definition. A function produced two, for parameter and body. I replaced that assumption with ProbePerform on ids taken directly from the expression. I also require the first gesture to place pins and the second to add pins. This detects dispatch, targeting and collateral changes. It cannot catch a shared bug in ProbePerform. I compare syntax directly because Printer.of_zipper intentionally includes the pins.
* Missing selections and duplicate creation must refuse with the name and leave the cell and board intact. A successful rename must keep the other steps in order and deletion must clear both pointers. Each compared 30/30 at seed 42. The two refusal laws failed before the corresponding repairs. Test_AgentUX.re:391 exercises a fixed rename via the board backend. Test_AgentMultiTool.re:56 only returns scheduled work and the agent. I reused its tool_call and added a call helper to observe the actual returned cell and tool result. No Hazel program generator draws plans. I used QCheck to permute one to six distinct step names and vary the plan title. The rename_then_delete check adds deletion and both pointers to the rename example.
* The diagnostics in Test_AgentTools now require a reason for all 15 formerly broad rejection sites and an actual available-path list instead of looking for the letters a and b anywhere. The malformed-address example exercises both directions with null, boolean, integer, list and object values. The preview examples also compare before and after snapshots to the corresponding editor states. They share the serializer, so a serializer defect belongs to AgentPersist.
* No new tree traversal was needed. HighLevelNodeMap already records each ancestor and each sibling index. Both path readers use the same sort. CompositionGo already has a whole-program preview for insertion. The workbench uses its existing dictionaries and write_task checks, with one write instead of a speculative write followed by another. CachedSyntax records manual pins and needs refreshing even when the source does not change. Tests restore the previous offered statics and refresh flag on return or exception.

* Completing or failing a step records the right status and summary and advances in the supplied order until nothing remains. Each compared 30/30 at seed 42. The advance check uses the input list. Test_AgentMultiTool.re:135 checks result names in order and Test_AgentUX.re:354 completes a whole task. Neither checks each step as it becomes active. The new finish_subtask replaces the two branches at AgentWorkbench.re:789 and 853 on the base. Both need the same timestamp and ordering rule. It reuses write_subtask and get_next_incomplete_subtask_title at line 187. A failed step has a result and counts as finished under SubtaskUtils.is_completed.
* The disabled_tools example sends a Plan edit, a Converse deletion and an individually disabled edit. Test_AgentControlFlow.re:539 only calls the predicate. I kept the predicates together in AgentSend.re:70–96 and reused the same membership test when receiving a call. The test requires refusal and identical cell and workbench objects. It cannot detect a mutation of a shared object in place.
* The generated plans deliberately start nonempty so there is always a first step to rename and finish. They do not draw arbitrary interleavings, successful multiple-task plans or pre-existing bad pointers. For pin calls I selected the whole program. The hand paste selects the literal by id. I did not draw a partial range at tool entry. No draw uses Backspace, a mouse gesture, a syntax projector menu, or the network. Existing examples cover specific deletes. I did not change the generators or code for the concurrent work on modules, unfinished printing, long programs, proofs or derivations.

* For boundary_result the closest helper is Test_AgentTools.re:59. It returns only the zipper or error. I extended the shared preview check in Test_AgentContract.re:198 to accept arguments without a path. The test checks code, both snapshots, preview text and tool history in the same call. It normalizes whitespace in the expected insertion, so cannot judge boundary indentation. At 42 it failed first on the absent preview, then with just the preview fixed on the empty history. The executor already compares whole segments for overlays. A no-path insert now uses that comparison. The extra history entry follows the editor-action rule for both successes and failures.
* Test_AgentUX.re:955 checks unresolved paths and explicitly requires partial success on a mixture of a valid and an unknown path. I kept that policy. The mixed case checks only Ok, so losing the valid pin still passes that example. The new empty-list check for the three overlay families extends the rule for no resolved targets. I observed the unwanted space in the projector case at seed 42 and checked all three refusals after the change. Nonempty calls with only unsupported widgets still lack an explanation for each rejected target. The mark_active_task_incomplete example uses the same refusal check.

### Hand paste and the remaining exception

I drew Programs.gen with one result, size 3, shadowing, a choice of stuck forms and no quotations. I put the program after `let patch = 0 in` and paired it with Test_TypingOrder.agent_expression. A designated binding gives a known, independent target. ProgramEdits.gen (ProgramEdits.re:828) changes terms and cannot exercise the clipboard or the request decoder. Test_Editing.perform_one (Test_Editing.re:46) pastes over the original literal selected by id. I used its result directly because Test_TypingOrder.perform_at (Test_TypingOrder.re:287) returns the original program on error. Every comparison requires the same syntactic term, including parentheses and projectors, as hand paste.

I first required strict equality including ids on the entire untouched continuation. Seed 42 failed in all five slow parts. Even in `let x = 0 in (a="")`, change 0 to 2. Both with the initial program typed and with AtOnce, the hand paste kept `(a="")` but the tool wrote `(a= "")`. The whole-program materialization in CompositionGo.Local.go calls SpaceNormalize.go. Its needs_space rule separates two symbolic tokens including the equals sign and a string. I read that rule and call on origin/dev too. A local edit should leave unrelated spacing alone. **Wrong, unresolved.** The shared completion pass needs a way to distinguish new junctions from pre-existing junctions, including the edges of children beside a shard. Simply bypassing it risks gluing new delimiters together. I left the shared printing and completion work alone.

The exact exception in same_continuation allows only new spaces. After stripping just spaces with new ids the old pieces must compare exactly, including ids, existing whitespace and comments. The result must also equal the spacing pass applied to the old continuation, modulo ids. The second check shares the spacing policy with the tool and cannot judge that policy. Even in these cases the full hand paste comparison runs. In the initial seed 42 trial this allowed extra spacing in 11 of 24 draws. With the final quick and slow split at seed 42, 10/24 full draws gained spaces, 8/24 enabled stuck forms and 15/24 contained modules. Enabling stuck forms does not guarantee a stuck term. The quick cases use the short example above with random replacements, since Programs can generate large types even at size one. Every quick case exercises the known spacing discrepancy.

## What ran after the changes

I ran all 551 matching examples and law parts, including the slow ones, at seed 42 before the last three examples. I then ran 150 tests at 42 including those examples and the affected groups. Both runs passed. The last 20 fresh seeds were 21371 through 21390, invoked directly through test/run_node.sh. I counted the full draws separately from the quick prefix. No case was dropped, assumed away or passed on setup failure.

| AgentContract property | Full comparisons / draws | Additional quick draws | What varied or was allowed |
|---|---:|---:|---|
| Numbered target | 720/720 | 60 | 529 had unequal sibling indices |
| Probe and statics | 600/600 | 20 | both orders possible, both pin kinds checked every time |
| Hand paste | 480/480 | 40 | 276 with modules, 227 with stuck forms enabled, 185 allowed extra spaces |
| Missing names | 600/600 | 80 | task and step both refused in each draw |
| Distinct plans | 600/600 | 80 | overwrite attempted with an empty plan |
| Rename then delete | 600/600 | 80 | shuffled steps, check order and both task pointers |
| Complete through exhaustion | 600/600 | 80 | verify each result, then no active step |
| Fail through exhaustion | 600/600 | 80 | verify each reason, then no active step |

That is 4,800 full comparisons, another 520 quick draws and 200 runs of fixed examples. An earlier 20 seeds, 12331 through 12350, also passed before the final three examples, with 170 of 480 paste cases admitting new spaces. The added group has 18 quick tests. Their recorded times totalled 0.324 seconds at seed 42. Across the last 20 seeds the largest individual quick test was 0.225 seconds. The larger paste programs run only in the slow parts.

I inspected the final diff with the call sites, including the editor result and statics refresh, placement versus removal, both task pointers, the two sides of the preview and both mode checks. The repairs were tested by first running each failing check against the original branch of the code it exercises. I did not remove unrelated repairs from the modules branch. I did not run a browser session, real model round trip or the whole slow suite. No benchmarked evaluator, type checker or syntax cache implementation was changed.

The final `dune build @check`, test build, `make fmt` and `make ci-check` passed. `make ci-test-perf` passed, including 39 budget tests and 75 scaling families. I ran the whole quick suite once with `make ci-test-quick` and 16 shards. Of 15,067 tests, zero failed and four were skipped. The four existing skips concern incomplete-if reindentation, elaborated term ids, a bad type name and an invalid constructor. All 18 AgentContract quick tests ran.
