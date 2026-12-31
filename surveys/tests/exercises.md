# The reading of the tests

## For the maintainer

* In the CLI a saved exercise supplies its own points, hidden tests and syntax
  rules to `unpersist`. The same work saved against yesterday's exercise can
  receive yesterday's grade under today's title. Student export discards
  instructor edits but batch grading never does that projection. Read.
* With no hidden tests and no hints, implementation credit is 0 divided by 0.
  Even a zero point weight multiplies that into the total. With one passing
  test and two hints the code computes half credit. Both reports use the
  length after pairing with hints. Read.
* What counts as a test? The implementation and hidden tests run together.
  Try `test true end` in the implementation against `test false end`. There
  is no check of which cell supplied a result. Try also `(f)(0)` where the
  exercise requires using f. The callee walk loses that context. Read.
* Delete a mutant or switch exercises while its editor is selected. The
  selection can point past the last editor. The reader backs up just one
  place, the writer indexes directly. Read, UI reachability unconfirmed.
* A whole lesson or slide can disappear. Both the input and the expected list
  of several tests come from the registry. A swapped test and solution can
  preserve every line and the text fixed point. A deliberate error can move
  to a correct example on the same slide without changing the error count.

## Approach and counts before the probes

At fixed exercise and work the grade must be reproducible, instructor code
must stay out of student views and every registered example must say what
actually happens when loaded, checked and run.

Read and ran the following groups including slow cases at seed 42 on
571fd233fa (modules-end). Counts below refer to the directly relevant
examples, independent of other suites selected by the filter.

* GradingReport has three arithmetic examples, three point editor checks and
  eight on other exercise kinds. Zero grades computed for code exercises.
  SyntaxTest has 22 example programs. No random rubric, paired implementation
  or student tests. ResetExercise has six cases across kinds. SaveLeft
  checks a marker across mode changes and exports. Its check on untouched
  cells asks is_editable itself which positions are allowed.
* Tutorial lesson paths compares 57 paths, all 3249 ordered pairs for strict
  prefixes (equal titles escape), contiguous folders and unique ids.
  The solution checks see 50/57, the 50 with @test, including 12 wrappers.
  No solution for intro, tasks-ahead, adding-and-removing-probes, auto-probe,
  stepping-into-calls, print-statements or bonus-sample-colors. Acceptable for
  the solution law, too wide for loading and running starter programs.
  A missing @test silently supplies `test true end`. Solution selection and
  parsing both use parse_sections. TutorialText has 3 lazy load, 5 save/reset,
  5 solution marker, 7 filename and 3 indentation examples. Four panel and
  four probe settings examples. SlidePath has 33 examples including scattered
  folders. No random section order or combined flags.
* TextRoundtrip compares all 164 registered lesson editors and 76 doc entries
  (13 reference, 62 B2T2 and the generated Datasheet), each with a second
  parse of its own print. ReparseBackuptext loads all 76, strips both ends
  despite saying byte for byte and excuses a missing fast parse for the term
  comparison. FastParseCorpus has no named gaps in its file scan. Its lesson
  indentation check looks for each nonblank line anywhere in the source,
  ignoring order, section and losses. SlideErrors reads 75 files, compares
  all, allows 64 errors on 15 named slides. Only tuples and module signatures
  fence off the bad section. Holes, warnings and projector diagnostics are
  out of scope by definition. Justified for the sidebar count alone. No
  comparison of the executed assertions here.

## Function map and what would notice

Functions grouped where they have one caller contract. These are reading
notes and proposed checks unless a run is named.

* Exercise.id_of/title_of and Specs.specs give the store, migration and CLI
  stable keys and labels. ExerciseSettings_base lists Oddly Recursive and
  Recursive Fibonacci as code. Compare stored ids and names after switching.
  CodeExercise.blank_spec should start distinct empty editors with the
  requested rubric and mutant count. map, of_persistent and eds_of_spec
  must keep metadata and distinguish the student's two sources from all
  instructor sources. Give every field a different value.
* CodeExercise and Tutorial main_editor_of_state/put_main_editor, editors,
  editor_positions and positioned_editors enumerate exactly the cells read
  and changed. Both student test panes alias one editor. Compare after each
  write, including indexed mutants. clamp_idx must leave a usable selection.
  add_buggy_impl/delete_buggy_impl change exactly one slot. update_exercise_title,
  update_exercise_prompt, update_module_name and update_{test_val,mut_test,
  impl_grd,syntax}_rep should change only named fields, floor negative
  points and keep predicates paired to hints. Try distinct points and short
  hint lists. is_editable gates input, shown_in adds the prelude for reading.
  Check the actual Problems labels and jump targets in both roles.
* For each kind map_stitched, get_stitched, put_stitched and map2_stitched
  must agree position by position, including order. key_for_statics and
  pos_of_key invert each other on emitted keys only. term_of, wrap, wrap_filter,
  stitch3 and stitch_term determine what each editor runs. Validate student
  tests against the correct answer, then each mutant. Run hidden tests on
  student work. Compare with hand-computed answers, using different values
  in all slots. Implementation probes intentionally see student tests.
  Tutorial.stitch_term must bind the whole answer with wrapper, otherwise
  append inside lets. A local name and an outer answer distinguish these.
* CodeExercise.persist saves changed instructor editors, all mutants and
  work. students_part must restore the rubric from the spec. unpersist
  prefers saved work. Tutorial.unpersist takes tests from saved work if
  present. Mode Model.of_spec/unpersist/persist retain the reset source.
  Update.update/instructor_update gate edits, calculate rebuilds stitched
  cells, Selection.get_cursor_info/jump_to_tile and View.view consume them.
  Try reset after switching tabs and removing a mutant. get_problem_editors
  must prefer Test Validation for a shared id. ExercisesMode and TutorialsMode
  get_current/put_current, load_exercise/init_exercise, save_exercise/save,
  save_left, load, export/import and reset must follow the id even when
  models are lazy. ExportAll tests both roles on edited tutorial tests.
  The instructor module exports use editor_pp or transitionary_editor_pp,
  export_module or export_transitionary_module. Compare reloaded text and
  pins. Tutorial.transition uses zipper_of_code. These exports were read only.
* SyntaxTest.find_in_let and find_fn collect bound functions, including
  reordered labels. binds and scoped set scope for occurs, var_mention,
  var_applied and tail_check. Use shadowing and transparent callee wrappers.
  is_recursive and is_tail_recursive require at least one function and all
  definitions to qualify. predicate_fn chooses the test, check must preserve
  order and give empty requirements full credit. Try a recursive call in one
  branch and a test containing no such call in the other.
* Grading.score_of_percent scales credit. score_view, percentage_view and
  pending_score_view distinguish complete, partial and pending. CodeGrading
  int_input/int_of_box/read_int_input delegate to browser validity. The mock
  checks bounds and rounding, not a browser click. TestValidationReport.mk
  and percentage scale validity by how much of the required work was added.
  MutationTestingReport.hidden_bug_status/mk/percentage require a matching
  passing id to fail on a mutant. SyntaxReport.mk checks implementation only.
  ImplGradingReport.mk/total/num_passed/percentage pair hints and scale by
  syntax in code exercises. TutorialGrading omits that multiplier.
  Compare GradingReport.mk/overall_score with the rubric. Test summaries,
  individual_report(s), bar, summary_message, summary, view and
  view_overall_score should agree with those results and hide pending
  grades. TutorialMode.all_tests_passed/return_title and its checkmark should
  agree. Its else-if for more than one test follows a positive-count branch
  and is unreachable.
* CLI Grade.name_to_exercise_export, find_spec, grade_one, grade_submission
  select sections. grade_code_exercise and gen_code_grading_report restore
  editors and evaluate each stitch with a million-step bound. An exhausted
  run gives None. Unknown id raises Invalid spec, kind mismatch emits 0/0
  points despite the skip comment. item_to_summary, render_report, utf8_length,
  to_json_string, write_to_output, grade_report and grade_json should give
  matching totals for Unicode titles. Read only.
* TutorialText.marker_of_line, tag_lines, body and parse_sections must keep
  sections in order including markerless code. parse_flags ignores unknown
  words and malformed version numbers, lesson_of raises on malformed UUID.
  chop_lesson_ext, cap_join, cap_words, starts_with_digit, is_category,
  title_of, module_name_of and id_string supply defaults. Test title examples,
  id uniqueness, probe lookup and combined flags. lessons/lesson_of delay
  spec_of/zipper_of until forced by all or selection. Parse failure substitutes
  an empty zipper, too wide unless source fidelity is tested. has_solution
  should detect every actual answer. CLI TutorialDecode.kv/decode_spec,
  title_of, kebab, ensure_dir, write_all, print_matching and decode emit
  sections, roundtrip/show_diff/verify compare only impl and tests.
* Tutorial.id_of/path_of/is_probes_lesson feed paths/titles and probe setup.
  TutorialProbeConfig.lesson/of_slide stage features. TutorialSlideInit.apply
  and maybe_apply_on_change save settings once and restore on exit. Reference
  panel of_lesson/strip_view/console_header/view combine prose and controls.
  Console mode is a shared ref. Try moving across two console lessons.
  SlidePath.of_string/mk, leaf/folders/segments/folder/to_string normalize
  slashes. same_folder/folder_indices, folder_position, step_in_folder and
  breadcrumb should visit every sibling and no stranger. Init.documentation_slides,
  startup, find_documentation_slide and default_documentation_slide_name
  combine the two registries with an empty fallback. Compare file contents
  as a multiset against startup.

## Probes chosen before running

Ignore provided tests, accept any mutant failure, drop syntax weight, test
the reference instead of student work, show hidden tests, ignore match
shadowing, drop the wrapper, confuse hint and hints, omit Cards, return
a local index as global. Results pending.
