open Alcotest;
open Language;
open Web;

/* Rules that must hold for whatever lessons are authored in
   hazel-programs/tutorial/, not facts about the current set: their titles are
   SlidePaths, and the folder navigation in TutorialsMode plus the breadcrumb
   in EditorModeView both depend on how those are shaped. */

let lessons = TutorialSettings.lessons;
let paths =
  List.map(
    ~f=(l: TutorialText.lesson) => SlidePath.of_string(l.title),
    lessons,
  );
let strings = list(string);

let folder_of = (p: SlidePath.t): string =>
  SlidePath.folder(p) |> Option.value(~default="<no folder>");

/* Folders in first-appearance order. */
let folders =
  paths |> List.map(~f=folder_of) |> Util.ListUtil.dedup_f(String.equal);

/* The hidden-test results of a lesson with `solution` in place of its @code,
   stitched to the tests the way TutorialMode.of_spec does. */
let test_results_with =
    (~errors, spec: Tutorial.spec, solution): TestResults.t => {
  let editors =
    Tutorial.map(
      {
        ...spec,
        your_impl: solution,
      },
      Haz3lcore.Editor.Model.mk(~root=Exp),
      Haz3lcore.Editor.Model.mk(~root=Exp),
    );
  let term = Tutorial.stitch_term(editors).hidden_tests.term;
  let (info, elab) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Operators.default_mode)),
      term,
    );
  check(
    int,
    spec.title ++ " static errors",
    errors,
    List.length(Statics.Map.error_ids(info)),
  );
  SlideChecks.run(~name=spec.title, term, elab);
};

/* Named from the source text, so that listing the tests parses no lesson. */
let solution_cases =
  List.zip_exn(lessons, Tutorialslides.Slides.all)
  |> List.filter(~f=((_, (_, source))) =>
       TutorialText.has_solution(source)
     )
  |> List.map(~f=((lesson: TutorialText.lesson, (file, _))) =>
       test_case(
         lesson.title ++ " @solution passes its tests",
         String.equal(file, "task-growth-plotter.hzt") ? `Slow : `Quick,
         () => {
           let spec = Lazy.force(lesson.spec);
           let results =
             test_results_with(
               ~errors=0,
               spec,
               Option.value_exn(spec.solution),
             );
           check(bool, "has tests", true, results.total > 0);
           check(
             int,
             TestResults.test_summary_str(results),
             results.total,
             results.passing,
           );
         },
       )
     );

/* Some lessons start with type mistakes for the reader to correct. */
let starter_errors =
  fun
  | "04-floating-point-arithmetic.hzt" => 3
  | "05-let-bindings.hzt"
  | "28-gradebook-tidy-term.hzt" => 2
  | "07-type-annotations.hzt"
  | "13-case-expressions.hzt"
  | "27-gradebook-overall-grade.hzt"
  | "tuples-and-records.hzt" => 1
  | "task-crop-plotter.hzt" => 4
  | _ => 0;

/* Only the reading lessons omit both an answer and the test section. */
let reading =
  fun
  | "intro.hzt"
  | "tasks-ahead.hzt"
  | "adding-and-removing-probes.hzt"
  | "auto-probe.hzt"
  | "stepping-into-calls.hzt"
  | "print-statements.hzt"
  | "bonus-sample-colors.hzt" => true
  | _ => false;

/* Count passes and failures separately. The rest must be indeterminate. */
let at_entry = (file, total) =>
  switch (file) {
  | "06-probes.hzt" => (1, 0)
  | "12-if-expressions.hzt" => (1, 2) /* identity only clamps the middle value */
  | "27-gradebook-overall-grade.hzt"
  | "28-gradebook-tidy-term.hzt" => (0, 1) /* unchanged column names */
  | "task-crop-plotter.hzt" => (1, 0) /* the old row operation */
  | "environment-explorer.hzt"
  | "aligning-samples.hzt"
  | "pinning-calls.hzt"
  | "task-dew-ledger.hzt"
  | "task-watering-timer.hzt"
  | "task-planting-bug.hzt"
  | "task-harvest-streak.hzt"
  | "task-growth-plotter.hzt" => (total - 1, 1)
  | _ => reading(file) ? (1, 0) : (0, 0)
  };

/* Every lesson must open in the state its task describes. */
let starter_case = ((lesson: TutorialText.lesson, (file, source))) =>
  test_case(
    lesson.title,
    `Slow,
    () => {
      let spec = Lazy.force(lesson.spec);
      let results =
        test_results_with(
          ~errors=starter_errors(file),
          spec,
          spec.your_impl,
        );
      check(
        bool,
        "selected for solution checks",
        !reading(file),
        TutorialText.has_solution(source),
      );
      check(
        bool,
        "solution",
        !reading(file),
        Option.is_some(spec.solution),
      );
      check(
        bool,
        "test section",
        !reading(file),
        List.mem(String.split_lines(source), "@test", ~equal=String.equal),
      );
      check(bool, "has tests", true, results.total > 0);
      let (passed, failed) = at_entry(file, results.total);
      check(
        pair(int, int),
        "passing and failing examples",
        (passed, failed),
        (results.passing, results.failing),
      );
      check(
        bool,
        "starts solved",
        reading(file) || String.equal(file, "06-probes.hzt"),
        results.passing == results.total,
      );
    },
  );

let tests = [
  (
    "Tutorial starters",
    List.map(
      List.zip_exn(lessons, Tutorialslides.Slides.all),
      ~f=starter_case,
    ),
  ),
  ("Tutorial lesson solutions", solution_cases),
  (
    "Tutorial lesson paths",
    [
      test_case("every lesson names exactly one folder", `Quick, () =>
        List.iter(
          ~f=
            (p: SlidePath.t) =>
              check(
                bool,
                "one non-empty folder segment: " ++ SlidePath.to_string(p),
                true,
                switch (SlidePath.folders(p)) {
                | [f] => !String.equal(f, "")
                | _ => false
                },
              ),
          paths,
        )
      ),
      test_case("each folder's lessons are contiguous", `Quick, ()
        /* Grouping tolerates gaps, but the dropdown's option order and the
           reading order of Slides.re both assume contiguity. */
        =>
          check(
            strings,
            "no folder is revisited",
            folders,
            paths
            |> List.map(~f=folder_of)
            |> List.remove_consecutive_duplicates(~equal=String.equal),
          )
        ),
      test_case(
        "lesson ids are unique",
        `Quick,
        () => {
          /* A lesson's identity is its id, not its title -- that is what makes
             retitling and recategorizing safe, and it is why the per-lesson
             store key is the id (TutorialsMode.Store.save_exercise). Two
             lessons sharing an id would share saved work. */
          let ids =
            List.map(
              ~f=(l: TutorialText.lesson) => Haz3lcore.Id.to_string(l.id),
              lessons,
            );
          check(
            int,
            "distinct ids",
            List.length(lessons),
            ids |> List.dedup_and_sort(~compare=String.compare) |> List.length,
          );
        },
      ),
      test_case(
        "no title is a proper prefix of another",
        `Quick,
        () => {
          /* Such a pair makes the shorter lesson unreachable from the deeper
             breadcrumb dropdown. */
          let segs = List.map(~f=SlidePath.segments, paths);
          List.iter(
            ~f=
              a =>
                List.iter(
                  ~f=
                    b =>
                      check(
                        bool,
                        "not a proper prefix: "
                        ++ String.concat(~sep=" / ", a)
                        ++ " vs "
                        ++ String.concat(~sep=" / ", b),
                        false,
                        List.length(a) < List.length(b)
                        && List.equal(
                             String.equal,
                             List.take(b, List.length(a)),
                             a,
                           ),
                      ),
                  segs,
                ),
            segs,
          );
        },
      ),
    ],
  ),
];
