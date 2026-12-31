# Projectors

## For the maintainer

* A late edit can have a valid index and the wrong target. For example a file read
  begun on `^^csv([])` can finish when its slot holds `^^text("")`. By reading,
  both the CSV model and the rows can then be written into the text projector.
  The next view expects unit and a string. Try this first.
* Picking the second card in `^^card([(Hearts, Two), (Clubs, Ace)])` could
  change the first instead. The test computes the expected hand with the picker’s
  own update. The checkbox test counts a click without reading the edit.
  The table tests can count two rows in the wrong order.
* Only 30 of 1,000 selection histories checked a preceding projector. Keeping
  its ID while changing everything behind it would pass. No random law here
  requires a float slider to appear, open a fold or return the original syntax.
* Reload skips anything that prints differently. That excused zero draws here.
  Remove the assumption. A printer bug could otherwise hide a persistence bug.

## What should convince us

Projection puts a view on a term, leaves its source available for removal,
and confines edits to their intended target. Compare with the selected pieces
before wrapping, again after an adjacent edit and with the whole original after
removal. Also read edits back as ordinary source, ask each accepted view to
render, and check save and load separately. An arbitrary selection can change
binding just as parentheses do (`1+2` in `1+2*3`). Equivalence while wrapped
would be the wrong promise there.

## What ran before changes

I read 571fd233fa (origin/finish/modules-end). I ran the following groups
including slow cases at QCHECK_SEED=42, adding temporary counters. Counts for
laws are their slow draws, separate from the quick samples.

* Projector edits had 12 examples and the reload law (2 quick and 200 full,
  20 parts). All 200 compared. Each tries 3 probes and 3 folds, manual list
  reversal, cursor, selection, ephemeral changes and a multi. The nested fold
  test edits its model directly. It cannot vouch for SetModel reaching through
  an outer projector. The fuzz comes from MenhirFuzz.arb_fuzzed, size 7, in a
  fixed probe, not from varying projector kinds or their positions.
* Editing.Selections had 6 examples and one law (18 quick, 1,000 full).
  All checked carets twice, before and after growing the selection. 208
  predecessor checks in 30 draws, zero in 970. Three of nine starts have a
  fold. Cuts and both deletion directions are tried. Unselect, folding and
  toggling a probe only check caret validity. A refused action in the random
  prefix leaves the old state, so success says nothing about applicability.
* Examples only in CheckboxProj (4), CardSyntax (2), TableCore.parse_table
  (15), TableTransforms (41), LivelitProj (19), StringEnterProjector (32)
  and HighlightProjector (9). All ran. I read related editing, undo,
  typing order and round trip checks for overlap. Their total draws are
  not counts of projector edits and I did not run their whole slow groups.

### Exceptions and independent checks

* `QCheck.assume(String.equal(PersistentZipper.to_string(original), source))`
  discards all comparisons for that input. Too wide even at 0/200. Check
  persistence against a second parse of the same input independently.
* `indents_the_completed_case` permits a change in leading spaces on any line
  when deletion completes a case. Zero uses. Too wide for checking indentation
  elsewhere. Test the stored projector separately, before this allowance.
* `preceding_projector` omits Backspace at its edge. Justified, that action
  intentionally opens the projector. With a selection or inside another token
  this exemption goes away. A right neighbor is outside this particular check.
* TableTransforms ignores parentheses, projectors and function names for
  transform expression equality. The stand-in input is a variable named
  table, so 0 examples there can check an embedded projector surviving a
  rewrite. Parentheses are reasonable for generated syntax, ignoring
  projectors would be too wide for preservation. TableCore filters missing
  headings before comparing names, potentially hiding an extra blank column.
* Segment.equiv_mod_grout checks only kind and ID for a projector. That
  round trip regenerates syntax and also compares printed text. Neither
  check promises to preserve a model through a neighboring deletion.

## Function and caller index

These are reading notes. A test name means where to look for a witness,
“gap” means the examples do not establish the listed promise. Related
functions with the same caller and witness share a line.

### Dispatch and storage

* ProjectorKind.name, by_name, of_name_opt, of_name and is_name must agree
  with Token.is_projector_invoke and Triggers.invoked_projector. The latter
  partial lookup follows a whole-name check. Refractor options are split
  separately. is_refractor chooses the index space, shows_samples_per_call
  the focus policy. Reload checks both spaces. ChooseLivelit takes the first
  match, CSV before Card on [], Card listed twice. No priority check here.
* ProjectorCore.mk stores ID, kind, syntax and model. shapes makes one convex
  operand for Segment.regrout. ProjectorShape.inline and Map.lookup reserve
  columns (zero for an absent shape). Typing Order’s “projected, and not
  any more” observes a sort change and removal.
* ProjectorInit.to_module dispatches, init serializes an accepting model.
  init_or_noop and init_or_noop_from_str in ExpToSegment keep rejected
  syntax and restore accepted IDs and models when supplied. Gap for sliderf.
  ProjectorBase.Cook serializes and deserializes models and actions, relays
  view callbacks and forwards update, error and placeholder. parse_model_memo
  clears past 512 entries, keys by exact string per cooked module.
  CheckboxProj checks the view through the web wrapper, reload checks model
  strings but never deserializes the changed models.
* ProjectorInfo.seg_settings, make_utility and utility_in select the context,
  quantifier visibility and inline layout. seg_to_term uses MakeTerm.for_projection,
  term_to_syntax keeps types, lift_syntax adds a newline in block mode.
  TableCore’s shadowed T checks scope, Projector edits checks trimming.
  pinned_interval resolves sample references. mk_info strips one storage
  wrapper, joins statics and samples and optionally looks up elaboration.
  ShapeMapSemantics.from_semantics and mk ask the same view for size and
  errors. LivelitProj checks lookup, TableCore checks size.
* Web ProjectorView.Model.mk_status, indication, offside_base and mk
  prepare view data. draw turns local updates into indexed SetModel and
  handle turns parent edits into editor actions. mk_view reuses ViewCache
  entries across frames except checkboxes. split_views, view_wrapper,
  backing_deco, projector_clss, offside_wrapper, below_wrapper, by_measurement
  and all position views. simple_code, text_code and flex_code draw nested
  syntax. move_dir and key_handoff route arrows (ArrowEscape). Gap for late
  callbacks. Layout and browser event delivery were not measured.

### ProjectorPerform

* Perform.go supplies syntax, statics and both ID lists. setup_selection
  keeps explicit direction or selects the indicated term. seg_root_id
  rejects fragments, init tries source then elaboration for tables.
  set_indicated adds, switches or removes. remove_indicated only removes.
  replace_with and remove replace the selection and retain a multi-piece
  selection for another toggle. migrate_refractor moves a manual and its
  model. Editing fold examples reject headers and labels. Editing.Selections
  checks a single probe through text, fold and removal.
* update_piece and update change one visible ID. refractor_list lists manuals
  then ephemerals. model_at supplies undo. go resolves indices, SetModel
  updates one store, SetSyntax trims padding and wraps, or replaces a
  refractor operand and reattaches its manual. Projector edits checks a
  second card, a CSV refill, a probe card and a repeated probe rewrite.
  Focus, Escape, EscapeToLineEnd and SampleFocus delegate to focus and
  movement operations. Indices outside the list should fail harmlessly.
* string_range, can_newline_in_string, insert_text_in_string and
  newline_in_string check a literal and range, snap escape boundaries, refuse
  lossy text and convert grapheme to native offsets. join_text_lines reverses
  the change by ID. StringEnterProjector checks both directions, selections,
  Unicode, paste and undo. FocusEffect snapshots before/after input, schedules
  a target and executes after mounting. Missing DOM and edge focus have
  examples, browser blur and press tracking were not exercised.
* AgentToolCallHandler calls with_selection_after_term via try_place_syntax_projector,
  try_toggle_syntax_projector and try_remove_syntax_projector. Placement
  should be idempotent. Toggle and remove duplicate the editor migration.
  CompositionGo calls revalidate_projectors_in_segment. Its go_seg and
  go_piece descend first, strip invalid views and migrate probes. Read risk
  when inner syntax changes, reinitializing a valid outer view makes a new ID
  and model. AgentTools.WithProjectors is adjacent coverage, no oracle here
  for preserving that outer state.

### Implementations

For each M, init sets the admission rule, placeholder reserves space, view
draws from info. Unless specified, update leaves unit alone, error returns
None and focusable is non-interactive. The following lists specific promises.

* FoldProj.t_of_sexp falls back to default, init excludes labels and
  hypotheses, placeholder counts display columns, update flips expanded.
  view calls hover_view when open or always rendered. Gap for the flip.
* SliderCore.Make.value_of and get read an expression atom. SliderProj
  and SliderFProj supply of_atom, to_atom and to_string for integer and
  float respectively. view uses WebUtil.range, put lifts an edited atom.
  CheckboxProj.bool_of and get similarly read a boolean, view cancels the
  click and sends toggle. CheckboxProj tests the hook and edit count.
  Both getters raise on a mismatch. Test admission and rendering together.
* TextAreaProj.string_of and get decode line breaks, put encodes them,
  placeholder counts display columns. textarea and key_handler coordinate
  input, deletion, undo and focus_parent_editor. joined_string permits
  leaving the widget on the last newline deletion and snaps a combined
  grapheme forward. StringEnterProjector checks this path. Native paste
  into an existing area is distinct from paste into code.
* CardSyntax.strip_wraps_exp/pat, string_to_suit/rank, exp_to_card,
  pat_to_card and any_to_state recognize pairs or hands, including pattern
  wildcards. card_to_exp/pat, collection_to_exp/pat and state_to_any rebuild
  that sort. CardSyntax checks labeled rejection. CardProj.update replaces
  a card, SyntaxTerm.get_opt/get and put bridge syntax, width_of_any sizes
  a fan. Chooser.on_pick and view, Singleton.view, CardInHand.view,
  Hand.card_wrapper and view send the selected index and change mode.
  CardTypes sort conversions and suit/rank indices drive CardView offsets,
  side, front/back, empty hand, chooser grid, positions and wrappers.
  CardRenderer.parse and auto_applies distinguish an explicit empty hand
  from automatic selection. mode_click, mode_class, projector_attrs, render
  and badge show the probe. on_pick and put replace a singleton. Gap for
  index choice and sprite placement.
* TableCore.normalize_row peels parentheses and steps ascriptions after
  close_open_sigs. Repetition stops at physical identity. extract_entry
  and parse_table require equal heading lists before column_widths uses
  map2_exn. TableProj.table_of requires real labels. get prefers elaboration,
  error and view report a later mismatch. table, heading_seg/width/view,
  value_view, row_cells, is_number, numeric_columns/attrs and table_view
  must agree with placeholder and ProbeUtil abbreviation. TableCore checks
  ragged rejection, hole rows, scope, numeric styling and headings.
  table_preview reserves two rows. Gap for row order.
* TableRenderer.parse, init, drawer_rows and render cache parsed data and
  cells, forget_cells clears caches. table_key and column_menu separate
  owners. items_for_column and build_column_menu use TableTransforms
  get_column_type_from_ty, get_columns, is_option_type, get_type_from_info,
  get_dynamic_type, can_move_column and atom_cls_of_typ. apply_transforms
  strips parens and pipes in order, mapping rowwise operations. to_segment
  refuses non-expressions. TableTransforms examples compare generated
  drop, convert, rename, add, clear, noop, group, filter, custom filter,
  string match, drop nones, default, move and sort expressions against parsed
  programs. move_column bounds both indices before nth_exn.
* CSVProjector admits [], put builds labeled or plain rows,
  reset_syntax restores [], update handles file, header switch and reset.
  file_select_button and view read asynchronously. Projector edits only
  tries resubmitting []. No browser file picker tried.
* LivelitProj.Shape.split_livelit_app uses Exp.split_wrappers to retain
  direction and wrappers. livelit_app, replace_in_exp and replace_model_term
  share it. exp_info and get_model read user syntax. placeholder looks up
  the declared size or uses 32. view calls the definition and lifts a
  replacement in action_callback, using HazelDOM.render for HTML.
  LivelitProj checks nested wrappers, reverse application, missing
  statics and the result of a click. It does not check arbitrary user
  definitions for termination.

## Experiment chosen before running

One switch at a time, seed 42, then 73 and 109 for survivors. Leave a
wrapper on removal, lose the manual on placement, dispatch float to integer,
send the old boolean, always edit card zero, reverse table rows, ignore a
livelit replacement, treat Delete as Backspace, leave expanded unchanged,
strip the card tuple on SetSyntax. I used the detailed ten-mistake limit.
No separate pull request or list of repairs was supplied.

### What the switches did

I saved the patch and ran ten separate processes on one test build, with
only one switch enabled per process. All the first runs used seed 42 and
`-e`. In the table, “through” means the targeted groups passed at all
three seeds (42, 73, 109). Examples have no random choices. Repeating those
at a different seed cannot by itself give them different inputs.

| Switch | First witness or hole |
| --- | --- |
| 1 Leave parentheses around the restored term | Typing Order Edits 265 compares the text |
| 2 Skip manual migration on specific placement | Editing.Selections 0 checks probe ID |
| 3 Dispatch SliderF to Slider | Through Projector edits, LivelitProj and CheckboxProj. Also through Round-Trip Projectors at 73 and 109. Unexpanded invocation text can round trip too |
| 4 Send the old boolean | Through CheckboxProj. One message is still sent |
| 5 Replace card zero for any pick | Through Projector edits and CardSyntax. The expected hand changes too |
| 6 Reverse rows after parsing | Through TableCore and TableTransforms. Lengths, headings and column alignment are unchanged |
| 7 Keep the old livelit argument | LivelitProj 8 checks the new argument |
| 8 Use Backspace offsets for Delete | StringEnterProjector 7 joins both ways |
| 9 Leave expansion unchanged | Through Projector edits and HighlightProjector. Editing a serialized model does not exercise Toggle |
| 10 Strip tuple parens before adding storage wrapper | Projector edits 21 cannot read the picked card |

### Other comparisons read

Round-Trip Projectors in Test_ExpToSegment includes float and integer,
literal booleans, nested folds, spacing, types and patterns. Printing a
trigger unchanged need not mean it expanded. Typing Order's fold_and
already edits on either side and compares against plain source. It can
return None when a selection cannot fold. It cannot require an operand to
admit a particular view. History Law's probe cursor example requires a
changed state and an automatic probe, then tests undo. Neither checks the
actual messages sent on a click. The six AgentTools.WithProjectors
examples replace definitions, update a body and place probes. None
invalidates just the child of a projected term.
Each survivor also passed all 15,045 quick cases in an isolated process. The runner printed more than one failing example for switch 10 even with -e. I give the first here.
