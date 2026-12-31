# Projectors

## For the maintainer

* Paste one double quote into `^^text("")`. Drawing the result raises
  `TextArea: get: Not string literal`. Keydown stops a typed quote but
  input also comes from paste. Paste the two characters backslash and n
  and the next draw silently turns them into a newline. Both break the
  rule that a widget must be able to read back its own edit. Until both
  are representable, a0c15552dd refuses the whole edit, restores the
  native value and selection, and sends no undo step.
* A CSV callback at slot 0 from `^^csv([])` can arrive after that slot
  becomes `^^text("")`. Sending the list raises the same exception on
  redraw. Sending the CSV model raises `unit_of_sexp: empty list needed`.
  The editor checked the index but let the wrong widget consume the edit.
  e7cb444f95 rejects syntax and model writes to another kind. **A second
  CSV at the same index is still indistinguishable.** Distinguishing those
  would need an identity in the action and a decision about replay.
* In `^^probe(^^fold(^^slider(1)))`, open the fold and change the slider's
  stored 1 to true. Revalidating quite properly removes the slider, then
  closes the fold and leaves the probe on its old ID. ca96ee8c74 keeps
  the enclosing view's identity and model. A repair inside an operand
  should preserve every still valid enclosing view.

I reproduced the first two at the input handler and editor action boundaries,
respectively, including redraw. I used a fake document, sent each delayed
write separately and did not race a real file picker. For the third I supplied
the changed segment directly to the revalidator, as an internal edit can
leave it. I did not establish a sequence of ordinary keystrokes that produces
that intermediate segment. All three paths are present on origin/dev
(7b96b20cb7) by source comparison. I ran the reproductions on
origin/finish/modules-end (571fd233fa).

The old tests missed five of ten planted mistakes even across the quick suite.
A click could send the old boolean. Picking the second card in
`^^card([(Hearts, Two), (Clubs, Ace)])` could change the first. A table
could reverse its rows. A fold could refuse to open. `^^sliderf(0.5)`
could fail to project while its text round-tripped. Each is now observed
by a test at seed 42. The first three needed a better expected result.
The other two needed an actual placement and update.

Only 30 of 1,000 selection histories originally checked a preceding
projector. They could miss changes behind an unchanged ID. The new checks
compare the whole projector on either side. The reload assumption excused
zero draws at seed 42 but could hide all checks on a failing print. It is
gone. The remaining limits include same-kind stale callbacks, nested model
edits and actual browser delivery.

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
  fixed probe. The kinds and positions stay fixed.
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
  discards all comparisons for that input. Too wide even at 0/200. The new law
  parses the saved text and compares persistence even if printing changed it.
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

These are reading notes on the starting revision. A test name means where to look for a witness,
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
  for preserving that outer state. The Update(Definition) caller also
  catches Failure and keeps new_z, so checking a successful action alone
  could conceal a failed revalidation. The direct test requires a change.
* Two revalidation questions remain by inspection. The initial admissibility
  test for CSV requires [], but loading a file intentionally writes rows.
  A table may need the elaboration fallback in init. Revalidation asks
  only whether raw syntax passes the original admission test in both
  cases. Try revalidating a populated CSV or a table with inferred headings.
  I did not drive either state through Update(Definition). A rule for
  remaining valid after an edit has to account for the view's own writes.

### Implementations

For each M, init sets the admission rule, placeholder reserves space, view
draws from info. Unless specified, update leaves unit alone, error returns
None and focusable has no editor hook. TextArea schedules pointer and
keyboard focus. Livelit schedules pointer focus only.

* FoldProj.t_of_sexp falls back to default, init excludes labels and
  hypotheses, placeholder counts display columns, update flips expanded.
  view calls hover_view when open or always rendered. Gap for the flip.
* SliderCore.Make.value_of and get read an expression atom. SliderProj
  and SliderFProj supply of_atom, to_atom and to_string for integer and
  float respectively. view uses WebUtil.range, put lifts an edited atom.
  CheckboxProj.bool_of and get similarly read a boolean, view cancels the
  click and sends toggle. CheckboxProj tests the hook and edit count.
  Both getters raise on a mismatch. Test admission and rendering together.
  WebUtil.range supplies 0 and 100 with no step. SliderF prints two
  decimal places. A float like 0.125 can therefore pass the storage law
  even when the control displays less precision. I read the conversion
  and did not measure the browser value.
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

### Related paths read only

* ProjectorCatalog.livelit_line, uniq_livelit_lines and the blurbs for
  CompositionPrompt and CompactionPrompt should describe the same inputs
  as init. There are discrepancies. The text promises a string for a
  keybinding and says only Oklch is accepted for color. Compare a Shortcut
  such as Unbound, and `Rgb(1,2,3)`, with the readers below. I left the
  prompt alone.
* ShortcutConfiguration uses KeybindingProj.model_string. binding_of,
  init and get use Shortcut.binding_of_exp, with Unbound for unreadable
  syntax at display time. ordered_mods, mod_symbol, mod_tooltip, key_symbol,
  cap_specs, cap, caps_of_binding and display_len serve placeholder and
  view. focus_element, blur and key_handler manage recording. key_name_of
  excludes bare modifiers, mods_of makes Meta portable. update keeps the
  pending chord over another focus event. shown_binding, finish and
  set_binding should send one syntax edit on Escape. Try capturing two
  chords before Escape and check for the last one.
* ColorProj.unparen, byte_of, literal_of, literal_of_any and init admit
  Rgb integers or Oklch floats. literal_of_info can raise on a mismatch.
  form_of_literal and form_of_info tell put whether to keep the constructor.
  components_of_literal, css_of_components, literal_of_components and
  showing choose syntax or preview. round_to, text_of and parse_text
  are the text interface. Check exact RGB bytes after a same-form edit.
  model_of_sexp handles an older model. primary, fractions and apply
  take a pointer gesture to a preview in update. view should commit
  only on release, then clear that preview. A useful test would interrupt
  a drag on one swatch and start another. The gesture ref is shared.
* FocusEffect.capture consumes input_focus before falling back to
  capture_dom. restore, schedule, schedule_editor, schedule_cell,
  schedule_textarea, schedule_textarea_edge, schedule_editor_if_missing,
  schedule_stay and execute defer the DOM operation across a render.
  is_on and focus_no_scroll support retaining focus. expect_blur,
  pressed_outside, release_for_heading_copy and install_press_tracking
  distinguish a deliberate blur from a redraw. remember_textarea,
  keep_textarea_focus and keep_focus remember a live target and clear
  a missing one. A table heading selection followed by Copy would
  distinguish the two cases. The native input law below checks the
  snapshot handed to history, leaving later focus changes untested.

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

## What changed and what caught it

With the switches put back, all ten were caught at 42. I ran the first
five witnesses again and used these new witnesses for the survivors.
The switches were removed with the saved patch. They are absent from the
commits.

| Switch | New witness |
| --- | --- |
| 3 | Projector laws required a real float slider, shrank to `0.5` |
| 4 | CheckboxProj click compared the sent syntax to the opposite literal, both directions |
| 5 | Projector edits 22 called the chooser and checked the second card changed and its neighbors stayed |
| 6 | TableTransforms 0 compared the complete cell matrix to `[[1,2],[3,4]]` |
| 9 | fold_opens_and_closes checked expanded and exact restoration, shrank to `(undefined)` |

I tried the three repairs off together at 42 and 73, after testing the
minimal cases separately at 42 and 43. The final properties failed on
the lost fold ID, a spurious edit for backslash-n, and the acceptance of
the stale CSV model. In the separate runs I also saw the independent
syntax write crash, the quote crash, and the fold reset from expanded to
collapsed. Failures in the same draw can mask one another, which is why
I tried the writes separately.

### Reading the new laws

* In Test_SelectionEdits, the same edits_of generator now has 17 starts.
  Eight put a particular kind beside other code. Every draw still checks
  carets and selection deletion. keeps_neighbors compares every adjacent
  projector outside the deletion using Base.equal_projector, including
  kind, ID, model and the entire nested syntax. Both sides are checked.
  A refusal can still count as an unchanged neighbor. This checks
  preservation. It cannot establish that the edit made progress. The
  additional count of histories has a floor of ten in a thousand.
* In Test_ProjectorLaws each draw requires placement, keeps_the_operand,
  draws_the_operand, fold_opens_and_closes for folds, rejects_csv_writes
  and gives_the_program_back. There is no refusal allowance or filter.
  A complete-level selection avoids changing surrounding precedence.
  Base.equal_segment includes IDs and original grouping. The view has
  statics and elaboration, stubbed embedded syntax and no runtime samples.
  A fallback of the right width with wrong pixels could still pass.
* Each draw does nine placements. One fold contains a size-four arbitrary
  expression in parentheses. The other eight use the same templates as
  the selection starts with the number varied from 0 to 100. These are
  a fold with a hole, integer and float sliders, a boolean, multiline
  wide text, a two-row table with a hole, a hand with a card from the
  chooser and a slider livelit. This checks admission and removal.
  Browser range clamping and evaluation of the contents remain untested. It asks for
  both kinds of CSV write to be refused on all those views.
* native_input_preserves_text replaces a backward selection of `ab`.
  A real newline with a wide character and digits must be written to
  source exactly once. A quote or the literal escape must leave the editor
  and selection alone. All three variants run for every number. A separate
  example supplies one invalid descendant to revalidation. The whole
  point is a state that a parser would not admit as a new projector.
* Reload now reparses what was saved. It requires all the old comparisons
  even when the input is normalized. Changing a stored model uses a
  trailing space as before so its printed source stays identical.

### Where the computations belong

* Test_RoundtripFuzz.re:180 supplies edits_of and edited. I extended
  Test_SelectionEdits.programs, also read by Test_MakeTerm.re:278.
  Test_EditSequence.re:389 has slide starts, but they are whole programs
  and have no expected kind or unwrapped operand. QCheck_Util.re:68
  supplies arbitrary expressions without a guarantee of admission.
  projector_inputs only supplies that relationship. CardView.Chooser.grid
  supplies the deck. Test_TypingOrder.re:988 can skip a failed fold, so
  I used Test_Editing.perform_one for mandatory placement instead.
* Test_ProjectorEdits.re:36 extends edit_card itself. The production
  chooser sends the edit. An indexed comparison with the previous hand
  supplies the expectation independently of CardProj.update. The click
  check extends Test_CheckboxProj.re:159. Comparing every cell replaces
  the lengths in TableTransforms. All five header comparisons in
  Test_TableCore now include missing labels instead of filtering them.
* Test_LivelitProj.re:9 and :113 start from text, pick livelit models
  and drive HazelDOM events. view_info and draw use the actual editor
  zipper, the cooked model and the correct kind. They reuse ProjectorStubs
  and the existing active view status. For input and native_edit the nearest
  helpers are Test_StringEnterProjector.re:97 (code paste) and :576
  (mounted keyboard focus), FakePage.re:6 and :89. I reused with_props.
  A native input needs the active element, value and backward selection
  before and after the event. control_hazel runs a different listener.
* For revalidate the nearest setup is Test_ProjectorEdits.re:181.
  That helper walks the zipper to set an inner model. Here a single
  known child changes syntax. Constructing the invalid intermediate
  segment avoids a second walker or depending on a malformed source
  string being accepted by the parser.
* For the repair I reused MakeTerm's TermData.root_piece and the projector
  map already passed to model_at. No new index or UI state. An edit of
  the right kind still uses the same existing code. Revalidation now asks
  the registered module to validate and uses the old projector with its
  revised syntax. This removes duplicate migration branches and avoids
  allocating a replacement identity. TextAreaProj.represents shares the
  literal checks of ProjectorPerform.insert_text_in_string and joined_string
  with native input. FocusEffect already takes the beforeinput snapshot.
  A rejected edit consumes that snapshot immediately. The existing
  deferred and blur restoration paths share the same selection setter.

## Final counts

I ran the touched laws with QCHECK_SEED 8271 through 8290 directly
through test/run_node.sh. All twenty runs passed. These are full counts,
excluding the separate quick samples.

| Property | Draws | Comparisons and exceptions |
| --- | ---: | --- |
| Projection | 800 | All 7,200 operands placed, sized, drawn and restored. All 1,600 folds opened and closed. Both stale writes refused on every placement |
| Native input | 600 | 600 accepted and redrawn, 1,200 refused with selection restored |
| Reload | 4,000 | 4,000 compared with no assumption |
| Selection histories | 20,000 | All checked carets before and after selection. 4,510 histories compared 27,540 neighbors. 15,490 reached no eligible neighbor. Zero uses of the case indentation allowance |
| MakeTerm zipper hash | 10,000 | All compared equal copies. This is a second consumer of the same starts |

At seed 42 the neighbor count went from 208 in 30 histories to 1,490 in
235. The new number includes checks to the right. Empty selections have
no selected text to compare and are still checked for carets and eligible
neighbors. Counts are of comparisons, including unchanged results. I did
not separately count refusals in random prefixes, nonempty selections,
or hash subchecks. The hash law skips requiring different hashes for
empty programs, unchanged carets, or edits with unchanged text or
neighbors, and retries a collision with fresh IDs. It cannot tell us a
neighbor kept its contents.

The focused run at 42 passed 254 tests. I also reran the 56 TableCore
and TableTransforms tests after tightening the header comparison.
For the quick budget, the runner recorded 0.0025 s for revalidation,
0.0158 s for native input and 0.1023 s for the placement law at 42,
about 0.12 s in new cases. The other changes replace existing assertions
or change the sample. Across the twenty seeds the largest quick samples
in seconds were 0.036 for native input, 0.147 for placement, 0.308 for
reload, 0.312 for selections and 0.253 for hashing. Eight hash draws
reached 0.596, so I used four and reran all twenty seeds with 500 full
draws each. Reload uses one quick draw and selection uses six.

I found no loop in these runs. I did not test an actual browser,
rendered pixels, interrupted gestures, same-kind callback races, arbitrary
livelit evaluation, or every accepted operand. I followed the probe
callers where they touch projector placement and editing. I did not
survey the internals of refractors, the HTML bridge or the other areas
reserved in the request. I left the whole slow suite to the coordinator.

The final quick suite reported 15,052 tests, zero failures and four
skips. The skips are in Statics.Properties, Statics.Sums and
Editing.SelectiveReindent. All three Projector laws cases ran. The
39 performance budgets passed. The four deliberate stale-cache
mismatches match bench/stale.expected. The regular incremental run
reported 112 successful comparisons.
