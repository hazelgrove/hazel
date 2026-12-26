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
let test_results_with = (spec: Tutorial.spec, solution): TestResults.t => {
  let editors =
    Tutorial.map(
      {
        ...spec,
        your_impl: solution,
      },
      Haz3lcore.Editor.Model.mk(~root=Exp),
      Haz3lcore.Editor.Model.mk(~root=Exp),
    );
  let (_, elab) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Operators.default_mode)),
      Tutorial.stitch_term(editors).hidden_tests.term,
    );
  let (_, state) =
    Evaluator.evaluate(~env=Builtins.env_for_evaluator(), elab);
  TestResults.mk_results(EvaluatorState.get_tests(state));
};

/* Named from the source text, so that listing the tests parses no lesson. */
let solution_cases =
  List.zip_exn(lessons, Tutorialslides.Slides.all)
  |> List.filter(~f=((_, (_, source))) =>
       TutorialText.has_solution(source)
     )
  |> List.map(~f=((lesson: TutorialText.lesson, _)) =>
       test_case(
         lesson.title ++ " @solution passes its tests",
         `Quick,
         () => {
           let spec = Lazy.force(lesson.spec);
           let results =
             test_results_with(spec, Option.value_exn(spec.solution));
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

/* The starter @code of a task must fail at least one hidden test, or the
   lesson is already "solved" when it opens. Checked for the Probes lessons
   whose tests were tightened by hand; other lessons (e.g. Basics / Probes)
   legitimately open with passing code. */
let starter_lessons = [
  "Probes / Aligning Samples",
  "Probes / Tuples and Records",
  "Probes / Task - Growth Plotter",
  "Probes / Task - Planting Bug",
  "Probes / Task - Dew Ledger",
  "Probes / Task - Crop Plotter",
];

let starter_cases =
  lessons
  |> List.filter(~f=(lesson: TutorialText.lesson) =>
       List.mem(starter_lessons, lesson.title, ~equal=String.equal)
     )
  |> List.map(~f=(lesson: TutorialText.lesson) =>
       test_case(
         lesson.title ++ " starter fails a hidden test",
         `Quick,
         () => {
           let spec = Lazy.force(lesson.spec);
           /* A pattern hole blocks the body, including its hidden tests.
              Fill just that pattern and check the remaining work. */
           let starter =
             if (String.equal(lesson.title, "Probes / Tuples and Records")) {
               let blocked = test_results_with(spec, spec.your_impl);
               check(
                 int,
                 "the pattern hole blocks the tests",
                 0,
                 blocked.total,
               );
               Haz3lcore.PersistentZipper.to_string(spec.your_impl)
               |> String.substr_replace_first(
                    ~pattern="¿",
                    ~with_="(name, water)",
                  )
               |> Haz3lcore.PersistentZipper.from_backup_text(~root=Exp);
             } else {
               spec.your_impl;
             };
           let results = test_results_with(spec, starter);
           check(bool, "has tests", true, results.total > 0);
           check(
             bool,
             "starter must not pass every test: "
             ++ TestResults.test_summary_str(results),
             true,
             results.passing < results.total,
           );
         },
       )
     );

let tests = [
  ("Tutorial lesson solutions", solution_cases),
  ("Tutorial lesson starters", starter_cases),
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
