open Alcotest;
open Web;

/* TutorialText.title_of derives a lesson's title from its filename when the
   .hzt has no @title. Every lesson currently sets one, so this is the path
   that only runs for a new lesson that omits it -- notably one filed in a
   subdirectory, which is how a lesson picks up a folder without an explicit
   title. */

let title_of_tests =
  [
    ("a numbered lesson", "01-holes.hzt", "01 - Holes"),
    (
      "several words",
      "02-the-tylr-parser-and-backpack.hzt",
      "02 - The Tylr Parser And Backpack",
    ),
    /* A "task"/"extra" token right after the number is called out. */
    ("a category token", "26-task-grove-name.hzt", "26 - Task - Grove Name"),
    ("no leading number", "holes.hzt", "Holes"),
    /* Directory segments become the folders of the resulting SlidePath. */
    ("a subdirectory", "basics/01-holes.hzt", "Basics / 01 - Holes"),
    (
      "nested subdirectories",
      "table-study/tasks/03-tidy-term.hzt",
      "Table Study / Tasks / 03 - Tidy Term",
    ),
    /* An empty segment must not become an empty folder. */
    ("a doubled separator", "basics//01-holes.hzt", "Basics / 01 - Holes"),
  ]
  |> List.map(~f=((name, rel, expected)) =>
       test_case(name, `Quick, () =>
         check(string, rel, expected, TutorialText.title_of(rel))
       )
     );

/* Exercise the compiled .hzt -> lesson path: source indentation must survive
   importing both the student's implementation and its hidden tests. */
let indentation_tests = [
  test_case(
    "Markdown code fences preserve nested indentation",
    `Quick,
    () => {
      let code = {|let f = fun x ->
  let y = x + 1 in
  y * 2
in
f(3)|};
      switch (ExplainThis.memo_parse(code)) {
      | None => fail("Markdown code fence did not parse")
      | Some(zipper) =>
        check(
          string,
          "authored whitespace",
          code,
          Haz3lcore.MarkerParse.to_text(zipper),
        )
      };
    },
  ),
  test_case(
    "implementation keeps nested function-body indentation",
    `Quick,
    () => {
      let lesson =
        List.find_exn(TutorialText.all, ~f=(spec: Tutorial.spec) =>
          String.equal(spec.title, "Basics / Mean of String Integers")
        );
      check(
        string,
        "nested let bindings and the hole stay inside the function",
        {|let string_mean : [String] -> Float = fun strings ->
  let floats : [Float] = ¿ in
  let sum : Float = ¿ in
  ¿
in
string_mean(["1", "2", "3"])|},
        Haz3lcore.MarkerParse.to_text(lesson.your_impl),
      );
    },
  ),
  test_case(
    "hidden tests keep continuation indentation",
    `Quick,
    () => {
      let lesson =
        List.find_exn(TutorialText.all, ~f=(spec: Tutorial.spec) =>
          String.equal(
            spec.title,
            "Tuple Structural Operations / Labeled Tuple Extension",
          )
        );
      let lines =
        Haz3lcore.MarkerParse.to_text(lesson.hidden_tests.tests)
        |> String.split(~on='\n');
      check(
        string,
        "test equality continuation",
        "  ==",
        List.nth_exn(lines, 1),
      );
      check(
        string,
        "expected tuple continuation",
        "  (first=\"Thor\", age=31, last=\"Odinson\", name=\"Thor Odinson\")",
        List.nth_exn(lines, 2),
      );
    },
  ),
];

let fails_to_load = (src: string): bool =>
  try(
    {
      ignore(TutorialText.of_text(~rel="t.hzt", src));
      false;
    }
  ) {
  | Failure(_) => true
  };

let marker_tests = [
  test_case(
    "unknown or repeated markers fail to load",
    `Quick,
    () => {
      check(
        bool,
        "unknown @hnt marker",
        true,
        fails_to_load("@title\nBasics / T\n@hnt\nwatch out\n@code\n1\n"),
      );
      check(
        bool,
        "marker with unexpected argument",
        true,
        fails_to_load("@title foo\n@code\n1\n"),
      );
      check(
        bool,
        "repeated @title marker",
        true,
        fails_to_load("@title\nBasics / A\n@title\nBasics / B\n@code\n1\n"),
      );
    },
  ),
  test_case(
    "@@ at column 0 unescapes to @ body text",
    `Quick,
    () => {
      let spec =
        TutorialText.of_text(
          ~rel="escape.hzt",
          "@title\nBasics / Escape\n@prompt\n@@title\n@@@code\n@code\n1\n",
        );
      check(string, "prompt unescapes @@", "@title\n@@code", spec.prompt);
    },
  ),
];

let describe_lesson = (spec: Tutorial.spec): string =>
  Printf.sprintf(
    "{id=%s; title=%S; version=%d; wrapper=%b; show_report=%b; prompt=%S; hint=%S; reference=%s; hints=[%s]; code=%S; test=%S; solution=%s}",
    Haz3lcore.Id.to_string(spec.id),
    spec.title,
    spec.version,
    spec.wrapper,
    spec.show_report,
    spec.prompt,
    spec.display_hint,
    switch (spec.task_reference) {
    | None => "None"
    | Some(r) => Printf.sprintf("Some(%S)", r)
    },
    String.concat(
      ~sep="; ",
      List.map(spec.hidden_tests.hints, ~f=h => Printf.sprintf("%S", h)),
    ),
    Haz3lcore.MarkerParse.to_text(spec.your_impl),
    Haz3lcore.MarkerParse.to_text(spec.hidden_tests.tests),
    switch (spec.solution) {
    | None => "None"
    | Some(z) => Printf.sprintf("Some(%S)", Haz3lcore.MarkerParse.to_text(z))
    },
  );

let roundtrip_tests =
  [
    test_case(
      "TutorialsMode.Model.export_exercise_file exports .hzt",
      `Quick,
      () => {
        let spec = List.hd_exn(TutorialText.all);
        let model =
          TutorialMode.Model.of_spec(
            ~settings=Settings.Model.init,
            ~instructor_mode=true,
            spec,
          );
        let (filename, contents) =
          TutorialsMode.Model.export_exercise_file(model);
        check(string, "filename", TutorialText.filename_of(spec), filename);
        check(
          string,
          "roundtrip",
          describe_lesson(spec),
          describe_lesson(TutorialText.of_text(~rel=filename, contents)),
        );
      },
    ),
  ]
  @ (
    TutorialText.all
    |> List.map(~f=(spec: Tutorial.spec) =>
         test_case(
           spec.title ++ ": to_text/of_text round-trip",
           `Quick,
           () => {
             let rel = TutorialText.filename_of(spec);
             let reloaded =
               TutorialText.of_text(~rel, TutorialText.to_text(spec));
             check(
               string,
               spec.title,
               describe_lesson(spec),
               describe_lesson(reloaded),
             );
           },
         )
       )
  );

let tests = [
  ("TutorialText.title_of", title_of_tests),
  ("TutorialText.indentation", indentation_tests),
  ("TutorialText.markers", marker_tests),
  ("TutorialText.roundtrip", roundtrip_tests),
];
