# The reading of the tests

## For the maintainer

1. Select the last mutant in Oddly Recursive. Delete it. Asking for the
   cursor raises `List.nth_exn 2 called on list of length 2`. The selection
   outlives the cell. Turn off instructor mode with Hidden Tests selected
   and the student cursor still supplies the hidden editor to callers, in
   both exercises and tutorials. Tried through the page and cursor APIs.
   d75454ad26 moves off a lost cell in the existing page selection check,
   to the last remaining mutant or to Your Implementation. It checks the
   new role even when the editor itself survived. No browser clicks tried.
2. A blank Recursive Fibonacci submission graded with `grade-json` gave
   0/1 and 0/7 with two saved point distributions. Both should be 0/4.
   This also let a saved implementation of the instructor's tests replace
   the assigned one. 9a9a83d3ae applies the existing student export rule
   at grading too. Ran both files before and after.
3. Submit `test true end` as implementation. Against `test false end`
   it earns half credit. Both test sites are in the same evaluation.
   The reverse loses half. 4b7c925cc3 counts only the intended editor's
   tests. This is a rule for code exercises. Ten tutorial tasks put their
   tests directly in the editable program, with `0` in @test.
4. An empty code exercise with no hints gets NaN. One `test true end` with
   two hints earns half and loses its row. The instructor's Confirm handler
   could then look for inputs that were never drawn. Tried the scores and
   row counts. Read the handler. 6980a587cf gives no results zero credit,
   including timeout, and attaches hints only to real results. The same
   hint bug affected the tutorial report. With that repair, sending just
   the visible hints to the editor could discard the others. Tried an
   empty list and a one-row change with two hints. f2a7d8b38c preserves
   the remaining hints.
5. `(f)(0)`, `^^fold(f)(0)` and `(f : Int -> Int)(0)` all miss VarApplied.
   0923ab2946 looks through these wrappers. With
   `let f(x) = if x then f(false) else test true end in f`, IsTailRecursive
   rejects the test even though it contains no use of f. 06bfac0f80 checks
   the operand. Tried all four, plus negative and shadowing cases.
6. A dropped slide, switched hint sections and a wrongly graded panel
   could survive every example about that feature. The old counts of
   static errors still allow one error to replace a different one.
   Neither running assertions nor reprinting a program checks every claim
   in the prose.

These faults were reproduced on 571fd233fa. They also affect origin/dev
7b96b20cb7 by source comparison. The grading, page and cursor paths are
identical. The older SyntaxTest.var_applied also loses the callee context
and its tail_check also rejects every test. I did not run a second checkout
of dev.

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

## Ten mistakes chosen before running

Eight survived the original tests at 42, 157 and 319. None survived the
new tests at 42. Each row changes one behavior. The numbers are the
expected and observed points for the first failing case at 42.

| Change | Baseline | First witness on the branch |
| --- | --- | --- |
| Count a provided test as new | missed | Boolean validation 0 vs 1 |
| Accept a failure even when it also fails on the right answer | missed | Boolean mutation 0 vs 3 |
| Give implementation points without syntax | missed | Boolean implementation 2.5 vs 5 |
| Use the correct answer for hidden tests | missed | Boolean implementation 0 vs 2.5 |
| Make Hidden Tests visible to a student | missed | An extra Problems source in ExerciseGrades |
| Ignore the match binder | missed | SyntaxTest sees an outer call in `case (fun x -> x) \| f => f(0) end` |
| Omit the tutorial answer wrapper | caught | Holes solution, one static error |
| Read @hints for @hint | missed | TutorialText.sections loses “next” |
| Omit Cards | missed | DocSlides.Registry disagrees with the source files |
| Use a folder index as a global one | caught | SlidePath.step_in_folder picks B/y for A/x then B/y then A/z |

Used the later limit of ten. One build of each version with switches,
one active at a time per process, parallel runs. The filters covered
GradingReport, ResetExercise for the cell changes, SyntaxTest, tutorial
loading and solutions, both DocSlides roundtrips and SlidePath as relevant.
The second round adds ExerciseGrades and uses Registry for Cards. The
first filter for the stitching and visibility changes also selected unrelated
TypeProj cases. Stopped that batch and repeated those and Cards narrowly.
The first runs with `-e` printed further failures. Used `--bail` thereafter.
Only survivors got the other two seeds. Reserved the single whole quick
run for the clean branch. Reversed both patches. These numbers say what
the relevant groups caught, not what a whole suite would catch.

The first four had no end-to-end grade judge. The extra source needed an
independent list of student labels. Scope needed a case binder, hint
selection needed distinct values in the same file and startup needed a
list independent of startup itself. The two old witnesses did not need a
new property. There was no separate repair PR to revert. For the fixes
above I ran the counterexamples before and after each affected path changed.

## The inputs and the judges now

* A Boolean exercise pays two points for validation, three for exposing the
  one mutant and five for implementation. The reference defines x as true,
  the mutant as false. Each of zero to five student tests checks x, true,
  false or a hole. One test is provided and two more fill the quota.
  Counting valid conditions gives validation. Only x exposes the mutant.
  The implementation chooses x and passes one of two syntax requirements.
  Thus its answer earns either zero or 2.5. Adding a test to any other
  cell must leave each grade alone. This checks both mismatches between
  panels and mistakes that would cancel in their sum.
* Each case grades twice. Change the instructor test to `test false end`
  and the implementation weight to 99 before exporting. Require that only
  student editors travel, compare both saved texts against the originals
  and repeat all the arithmetic against the assignment. This tests editor
  changes in the export, not confidentiality of the local bundle. Built-in
  mutants and hints are still in the specification and its saved metadata.
  The CLI case independently crosses the JSON and S-expression boundary.
  Both shipped code exercises also gave their reference implementation
  full credit, with as many passing tests as written in Hidden Tests.
* Section order permutes nine distinct markers. The judge knows the two
  different hint fields, flags, title, reference, prompt and three texts
  before any parsing. One source with duplicate markers or a literal marker
  in a multi-line string is outside that generator. The file check compares
  the whole passage between markers, ignoring whitespace at the two edges
  as the lesson format does. It assumes markers alone on their own lines.
* The baseline SaveLeft law tried 200 histories at 42. Its tracked exercise
  cell is the answer in the first exercise of each kind. It only visits
  three lessons. There is no comparison of hidden cursors or of grades in
  those 200. I reused its page actions to remove the selected mutant down
  to zero and to switch roles. I checked the resulting cursor's editor
  against the actual Problems sources and tested the labels separately.
  I did not sample arbitrary histories of instructor edits.

## Which exceptions are acceptable

Counts below are observations from the bounded evaluation of the shipped
files, including a temporary print of each test status. One test is one
source id. A repeated execution contributes its joint status. Every run
compares the source test ids with the reported ids, even on a program with
static errors. The limit of a million steps failed no slide. A timeout,
missing id, extra id or exception fails the check. This asks every written
test to run in these examples. It is too strong for arbitrary Hazel programs
with untaken branches. Eighteen of 75 documentation programs have zero
assertions. They still load, check and run. Their resulting values have
no oracle here. The 76th entry is markdown, B2T2 Datasheet. It must occur
once and survive both parses. There is no program to grade there.

### Documentation

* 143 of 144 sites pass. The one failure must be the Basic Reference
  equation `test 2 + 2 == 5 end`. No other failure or indeterminate site is
  allowed. This exception is justified by the worked example.
* For syntax and static errors the old per-file totals were too wide.
  Malformed Tables has 13. Missing cells and rows are holes and the first
  actual errors belong at or after swappedColumns. Enforced that boundary.
  BlackAndWhite 1, BrownGetAcne 1, BrownJellybeans 1, EmployeeToDepartment
  2, FavoriteColor 1, MidFinal 1 and PieCount 2 must each fall between the
  last `let incorrect =` and `let correct =`. BrownJellybeans first shows
  why the string version escapes static checking. GetOnlyRow gets zero
  static errors. Its comment about a dynamic error is outside this law.
  The boundaries protect the good examples but permit substitutions
  inside the bad ones.
* Basic Reference has two errors on non_empty_hole and bad_num. Probes
  has one on `^^statics(1)` at Bool. Projectors has two on the swapped
  Int and Bool line and one on the text box at Int. Checked those lines
  individually. The expected mistakes are justified. A different diagnostic
  on the same line is still possible.
* Tuples allows 14 after “Static Errors” and Module Signatures 12 after
  “D. SIGNATURE ERRORS”. ADTs allows 5 and Modules 5 anywhere in each file.
  These are still too wide for the claims in the text. The ADT slide
  explicitly calls out successful equivalences. An error on one can replace
  a lost error elsewhere. Narrow by naming the marked expression and error
  kind. Left module and signature examples and the checker alone. The other
  60 programs allow zero syntax or static errors. No rule excuses an entire
  slide because of one expected error.

### Lessons

* Checked 57 starters with 160 sites, 60 passing, 12 failing and 88
  indeterminate. Checked 50 solutions with 153 sites, all passing and
  no static errors. The seven reading lessons named above have neither
  test nor solution. Their default true test proves nothing about the
  reader. Basics / Probes also starts green because it explicitly tests
  true. It asks for probes. This is tolerable for reading, too weak for
  grading that task. A real completion check would need to observe probe
  placement. Checked these eight by name so losing a different test
  section cannot turn a task into a reading lesson.
* Read the tasks and starter code. Environment Explorer and Aligning
  Samples ask for a corrected number. Pinning Calls, Dew Ledger, Watering
  Timer, Planting Bug, Harvest Streak and Growth Plotter each advertise
  a bug. Require one failure each and all remaining tests passing. The
  identity clamp passes the middle case and fails the two bounds. Each
  gradebook transformation starts with the input unchanged, so one column
  check fails and the rest are unfinished. Crop Plotter passes the old
  example before the four PlantCol tests can work. The remaining exercises
  start indeterminate throughout. These counts are per file. Swapping which
  test fails in a file can still escape. The next refinement would identify
  the failing call from the instructions where they name one.
* The 15 allowed static errors in starters are three on float arithmetic
  with integer multiplication, two in Let Bindings with tip missing, one
  for a string at Int, one for the empty case, one and two respectively
  for the incomplete Gradebook results, one for the absent name in Tuples
  and Records and four for the missing PlantCol constructor. Expected in
  unfinished exercises. Totals alone are too wide for error localization.
  No other starter has a static allowance. Indeterminate results count
  against both a debugging task and a solution.
