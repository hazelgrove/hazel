# The reading of the tests

## A page for the maintainer

The promise is that a tool makes the edit a person asked for, preserves everything else and explains a refusal without changing the editor.

* Read on 571fd233fa and in the same code on origin/dev. On an empty board, `set_active_task("x")` writes a name that MainUtils.active_task will raise on. WorkbenchView calls it. There is an example for decoding the request but none requires the resulting board to be readable. Setting a missing subtask also succeeds. Creating a second task with the same title writes over the first.
* Read on both. `insert_before` with `path: ["x"]` takes the same branch as an omitted path. In `let a = 1 in let x = 2 in x` that can put the new binding before a. Only an absent path or the documented empty string should mean a boundary.
* Read. In `let x = 1 in x`, changing the body to 2 can show the same binding clause on both sides of the diff. Deleting x can lose the diff entirely when there is no new map. The preview law tests a fragment someone has already picked.
* Read. Numbering by the last sibling index can put the second x/y before the first when two x definitions each contain y. A path has to mean the same occurrence in the editor and in the explanation of the edit.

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

## Function tour

These are reads of the named functions and their consumers. The test names identify a witness or, where missing, the comparison needed. Local recursive steps are grouped with their entry point. Data declarations in CompositionActions and HighLevelNodeMapModel carry the action variants and node links.

### From the call to the result

* ToolJsonDefinitions exports each tool and its description. CompositionUtils.tools combines ViewTools expand/collapse, ProbeTools, StaticsTools and SyntaxProjectorTools place/remove/toggle, EditTools update of definition/body/pattern/binding clause, delete of body/clause and insert before/after, and WorkbenchTools create, set/unset, complete/incomplete/fail, add, reorder, update and delete. docs_tools adds DocsTools.read_docs only for a nonempty DocPacks.all. ToolJsonDefinitions tests object shape, uniqueness, registry coverage and some required keys.
* AgentToolUtils.function_string_field, get_name and get_description read the offered functions. registry, category_of_tool and names_with_gating give settings and AgentUpdate their edit, overlay and workbench lists. Four update/delete board tools are deliberately registered as ungated under Other. A registry coverage check cannot decide whether Converse should allow those edits.
* CompositionUtils.action_of and action_of_editor choose docs, a typed action or Failure. get_optional_string selects an optional argument. syntax_projector_kind_of_string rejects refractors. CompositionUtils.action_of has 33 examples. Missing comparison is malformed optional input versus explicit omission.
* AgentToolCallHandler.update routes structural edits to Editor.Update, boundary pastes directly, board and context changes through ChatSystem, and overlay changes to apply_overlay_action. elaborated_of_syntax supplies shape data for projectors. A list can partially succeed. Probe and statics callbacks return Some even for idempotent operations. Empty lists can succeed. WithProjectors and StaticsRefractor exercise primitives. A tool round trip is needed.
* AgentToolExec.execute_one_tool_call decodes, dispatches, and returns the new cell and message. report_tool_exn logs exceptions. add_tool_result_to_active_subtask records editor and context calls. mk_diff selects the edit or prints both overlay states. mk_segment_snapshots saves whole text. AgentMultiTool checks order, stopping and skipped replies. A comparison against the actual editor is missing.
* AgentToolResult.snapshot_text, migrate_snapshots, diff_of_sexp and tool_result_of_sexp read legacy fields. mk_skipped labels later skipped calls. segment_of_text restores timeline text and segment_of_diff_text tries fragment sorts before backup loading. AgentPersist, AgentHardening, AgentMultiTool and the preview law exercise these paths.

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

## Planned switches

Chosen before the baseline run. Reverse numbered matches, omit reference rewriting, omit fusion padding, reuse old diff text, prepend at the end, skip probe removal, skip collapse, ignore an insert_before path, leave the old name in subtask ordering and leave the deleted task active. I use the detailed ten-switch limit and rerun survivors at two further seeds.

## What the planted mistakes showed

I built all ten switches together, enabled one per process and reversed the patch. I used group filters and -e. In this runner -e still printed multiple failures. These are the first failing examples at seed 42. Only survivors ran again, at 137 and 941. These groups are fixed examples, so the extra seeds give no new draws.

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
