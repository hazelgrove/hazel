open Alcotest;
open Haz3lcore;
open Language;
open Web;

/* The bundled code and theorem exercises are .hzt text
   (hazel-programs/exercises/), parsed lazily by ExerciseText on first use. */

let text = (z: Zipper.t): string => MarkerParse.to_text(z);

/* An exercise, editors as their text: two exercises with the same
   description load the same cells with the same programs. */
let describe = (e: Exercise.t): string =>
  switch (e) {
  | Code(s) =>
    CodeExercise.show_p((fmt, z) => Format.fprintf(fmt, "%S", text(z)), s)
  | Theorem(s) =>
    Printf.sprintf(
      "{id=%s; title=%S; module_name=%S; prompt=%S; max_points=%d; prelude=%S; lemmas=%S; theorem=%S}",
      Id.to_string(s.id),
      s.title,
      s.module_name,
      s.prompt,
      s.max_points,
      text(s.prelude),
      text(s.lemmas),
      text(s.theorem),
    )
  | Derivation(s) => "derivation " ++ s.title
  };

let to_text = (e: Exercise.t): string =>
  switch (ExerciseText.to_file(e)) {
  | Some((_, t)) => t
  | None => fail("no text form")
  };

let bundled =
  ExerciseSettings_base.sources
  |> List.map(~f=((rel, src)) =>
       (rel, src, ExerciseText.of_text(~rel, src))
     );

let code_specs =
  List.filter_map(bundled, ~f=((rel, _, e: Exercise.t)) =>
    switch (e) {
    | Code(s) => Some((rel, s))
    | Theorem(_)
    | Derivation(_) => None
    }
  );

/* ---------- grading ---------- */

let evaluate = (term: Exp.t): option(TestResults.t) =>
  switch (
    term
    |> CachedStatics.init_from_term(
         ~settings=CoreSettings.on,
         ~is_dynamic_term=false,
       )
    |> ((x: CachedStatics.t) => x.elaborated)
    |> Evaluator.evaluate_and_limit(
         ~step_limit=1000000,
         ~env=Builtins.env_init,
       )
  ) {
  | StepLimitExceeded => None
  | LimitedCompleted((_, state)) =>
    Some(state |> EvaluatorState.get_tests |> TestResults.mk_results)
  };

/* The grading report of a spec as the student-facing grading panel (and
   the CLI's grade-report) computes it. */
let grade = (s: CodeExercise.spec): CodeGrading.GradingReport.t => {
  let eds = CodeExercise.eds_of_spec(s, ~settings=CoreSettings.on);
  let stitched_tests =
    CodeExercise.stitch_term(eds)
    |> CodeExercise.map_stitched((_, item: CodeExercise.TermItem.t) =>
         evaluate(item.term)
       );
  CodeGrading.GradingReport.mk(eds, ~stitched_tests);
};

let show_status = TestStatus.show;

/* Everything the grading panel reports, as text. */
let describe_grade = (s: CodeExercise.spec): string => {
  let r = grade(s);
  let results = (t: option(TestResults.t)) =>
    switch (t) {
    | None => "none"
    | Some(t) =>
      Printf.sprintf(
        "%d/%d passing, %d failing",
        t.passing,
        t.total,
        t.failing,
      )
    };
  let (earned, max) = CodeGrading.GradingReport.overall_score(r);
  Printf.sprintf(
    "validation: %s (%.3f)\nmutation: [%s] (%.3f)\nsyntax: [%s] (%.3f)\nimpl: [%s] (%.3f)\noverall: %.2f / %.2f",
    results(r.test_validation_report.test_results),
    CodeGrading.TestValidationReport.percentage(r.test_validation_report),
    r.mutation_testing_report.results
    |> List.map(~f=((st, h)) => show_status(st) ++ " " ++ h)
    |> String.concat(~sep="; "),
    CodeGrading.MutationTestingReport.percentage(r.mutation_testing_report),
    r.syntax_report.hinted_results
    |> List.map(~f=((ok, h)) => Bool.to_string(ok) ++ " " ++ h)
    |> String.concat(~sep="; "),
    r.syntax_report.percentage,
    r.impl_grading_report.hinted_results
    |> List.map(~f=((st, h)) => show_status(st) ++ " " ++ h)
    |> String.concat(~sep="; "),
    CodeGrading.ImplGradingReport.percentage(
      r.impl_grading_report,
      r.syntax_report,
    ),
    earned,
    max,
  );
};

/* A student who submits the solution, with the hidden tests as their own. */
let model_submission = (s: CodeExercise.spec): CodeExercise.spec => {
  ...s,
  your_impl: s.correct_impl,
  your_tests: {
    ...s.your_tests,
    tests: s.hidden_tests.tests,
  },
};

/* The same student, submitting hidden bug `i` instead. */
let buggy_submission = (s: CodeExercise.spec, i: int): CodeExercise.spec => {
  ...model_submission(s),
  your_impl: List.nth_exn(s.hidden_bugs, i).impl,
};

let grading_tests =
  code_specs
  |> List.concat_map(~f=((rel, s: CodeExercise.spec)) =>
       [
         test_case(
           rel ++ ": the solution earns every point",
           `Quick,
           () => {
             let r = grade(model_submission(s));
             let (earned, max) = CodeGrading.GradingReport.overall_score(r);
             check(
               bool,
               describe_grade(model_submission(s)),
               true,
               Float.is_positive(max) && Float.equal(earned, max),
             );
           },
         ),
         test_case(
           rel ++ ": the hidden tests catch every hidden bug", `Quick, () =>
           List.iteri(
             s.hidden_bugs, ~f=(i, b: CodeExercise.wrong_impl(Zipper.t)) =>
             switch (
               grade(buggy_submission(s, i)).impl_grading_report.test_results
             ) {
             | None => fail(b.hint ++ ": no test results")
             | Some(t) =>
               check(
                 bool,
                 b.hint ++ " fails a hidden test",
                 true,
                 t.failing > 0,
               )
             }
           )
         ),
       ]
     );

/* ---------- loading and round trips ---------- */

let exercises_dir = () =>
  switch (
    List.find(
      [
        "hazel-programs/exercises",
        "../hazel-programs/exercises",
        "../../../hazel-programs/exercises",
      ],
      ~f=Stdlib.Sys.file_exists,
    )
  ) {
  | Some(dir) => dir
  | None => fail("could not locate hazel-programs/exercises/")
  };

let loading_tests =
  [
    test_case(
      "every hazel-programs/exercises/*.hzt is listed in ExerciseSettings_base.sources",
      `Quick,
      () => {
        let on_disk =
          Stdlib.Sys.readdir(exercises_dir())
          |> Array.to_list
          |> List.filter(~f=f => Filename.check_suffix(f, ".hzt"))
          |> List.sort(~compare=String.compare);
        let listed =
          ExerciseSettings_base.sources
          |> List.map(~f=fst)
          |> List.sort(~compare=String.compare);
        check(list(string), "bundled .hzt files", on_disk, listed);
      },
    ),
    test_case(
      "derivation exercises keep the transitionary export",
      `Quick,
      () => {
        let derivations =
          ExerciseSettings_base.exercises()
          |> List.filter(~f=(e: Exercise.t) =>
               switch (e) {
               | Derivation(_) => true
               | Code(_)
               | Theorem(_) => false
               }
             );
        check(bool, "some derivation", false, List.is_empty(derivations));
        List.iter(
          derivations,
          ~f=e => {
            let ex =
              ExercisesMode.Model.exercise_of_spec(
                ~settings=Settings.Model.init,
                ~instructor_mode=true,
                e,
              );
            check(
              bool,
              "offered",
              true,
              ExercisesMode.Model.has_transitionary_export(ex),
            );
            check(
              bool,
              "exported",
              true,
              Option.is_some(
                ExercisesMode.Model.export_transitionary_file(ex),
              ),
            );
          },
        );
      },
    ),
  ]
  @ (
    bundled
    |> List.concat_map(~f=((rel, src, e)) =>
         [
           /* The file is what printing its exercise gives: every editor
              loads as the program written in it, indentation included, and a
              file exported from the app reads like a committed one. */
           test_case(rel ++ ": prints back to its source", `Quick, () =>
             check(string, rel, src, to_text(e))
           ),
           /* Text survives a Zipper.t change, so the instructor menus
              offer "Export Transitionary Exercise Module" only for
              derivations. */
           test_case(
             rel ++ ": no transitionary export",
             `Quick,
             () => {
               let ex =
                 ExercisesMode.Model.exercise_of_spec(
                   ~settings=Settings.Model.init,
                   ~instructor_mode=true,
                   e,
                 );
               check(
                 bool,
                 "offered",
                 false,
                 ExercisesMode.Model.has_transitionary_export(ex),
               );
               check(
                 bool,
                 "exported",
                 false,
                 Option.is_some(
                   ExercisesMode.Model.export_transitionary_file(ex),
                 ),
               );
             },
           ),
           test_case(rel ++ ": the id is the file's id= flag", `Quick, () =>
             check(
               bool,
               rel,
               true,
               Util.StringUtil.match(
                 Util.StringUtil.regexp(
                   "id=" ++ Id.to_string(Exercise.id_of(e)),
                 ),
                 src,
               ),
             )
           ),
         ]
       )
  );

let fails_to_load = (src: string): bool =>
  switch (ExerciseText.of_text(~rel="t.hzt", src)) {
  | Code(_)
  | Theorem(_)
  | Derivation(_) => false
  | exception (Failure(_)) => true
  };

let blank =
  CodeExercise.blank_spec(
    ~title="Blank",
    ~module_name="Ex_Blank",
    ~point_distribution={
      test_validation: 1,
      mutation_testing: 2,
      impl_grading: 3,
    },
    ~required_tests=4,
    ~provided_tests=1,
    ~num_wrong_impls=2,
  );

let format_tests = [
  test_case(
    "a spec round-trips through text",
    `Quick,
    () => {
      let spec: CodeExercise.spec = {
        ...blank,
        module_name: "My_Odd_Name",
        prompt: "# Heading\n\nSome *markdown*.",
        syntax_tests: [
          ("f is recursive", IsRecursive("f")),
          ("g is not", IsNotRecursive("g")),
          ("h is tail recursive", IsTailRecursive("h")),
          ("map is used", VarApplied("map")),
        ],
        hidden_tests: {
          ...blank.hidden_tests,
          hints: ["first", "second"],
        },
      };
      let e = Exercise.Code(spec);
      let (rel, src) =
        switch (ExerciseText.to_file(e)) {
        | Some(file) => file
        | None => fail("expected file")
        };
      check(string, "to_file filename", "my_odd_name.hzt", rel);
      check(
        string,
        "describe",
        describe(e),
        describe(ExerciseText.of_text(~rel, src)),
      );
    },
  ),
  test_case(
    "column-0 @ body lines escape and round-trip cleanly",
    `Quick,
    () => {
      let solution =
        HztText.zipper_of(
          ~source="escape test",
          "let xs = [1]\n@ [2]\nin xs",
        );
      let spec: CodeExercise.spec = {
        ...blank,
        prompt: "Before\n@test\n@syntax x\n@@y\nAfter",
        correct_impl: solution,
        hidden_tests: {
          ...blank.hidden_tests,
          hints: ["@hints"],
        },
      };
      let e = Exercise.Code(spec);
      let (rel, src) =
        switch (ExerciseText.to_file(e)) {
        | Some(file) => file
        | None => fail("expected file")
        };
      check(
        string,
        "describe",
        describe(e),
        describe(ExerciseText.of_text(~rel, src)),
      );
    },
  ),
  test_case(
    "a theorem exercise round-trips through text",
    `Quick,
    () => {
      let e =
        Exercise.Theorem(
          TheoremExercise.blank_spec(~title="T", ~module_name="Ex_T"),
        );
      check(
        string,
        "describe",
        describe(e),
        describe(ExerciseText.of_text(~rel="t.hzt", to_text(e))),
      );
    },
  ),
  test_case(
    "the filename gives the module name, and back",
    `Quick,
    () => {
      check(
        string,
        "module_name_of",
        "Ex_OddlyRecursive",
        ExerciseText.module_name_of("oddly-recursive.hzt"),
      );
      check(
        string,
        "sanitize_module_name collapses whitespace",
        "My_Exercise_Name",
        ExerciseText.sanitize_module_name("  My\tExercise\r\nName "),
      );
      check(
        string,
        "sanitize_module_name whitespace-only",
        "",
        ExerciseText.sanitize_module_name(" \t\r\n "),
      );
      check(
        string,
        "filename_of",
        "oddly-recursive.hzt",
        ExerciseText.filename_of("Ex_OddlyRecursive"),
      );
      check(
        string,
        "filename_of bare Ex_",
        "exercise.hzt",
        ExerciseText.filename_of("Ex_"),
      );
      check(
        string,
        "filename_of empty",
        "exercise.hzt",
        ExerciseText.filename_of(""),
      );
      check(
        string,
        "filename_of underscores",
        "my_odd_name.hzt",
        ExerciseText.filename_of("My_Odd_Name"),
      );
      check(
        string,
        "filename_of hyphens",
        "my-odd-name.hzt",
        ExerciseText.filename_of("My-Odd-Name"),
      );
      check(
        bool,
        "to_file returns None for Derivation",
        true,
        Option.is_none(
          ExerciseText.to_file(Ex_EvaluationDerivation.exercise),
        ),
      );
    },
  ),
  test_case("sections parse in any order; bugs keep theirs", `Quick, () =>
    switch (
      ExerciseText.of_text(
        ~rel="t.hzt",
        "@bug second\n1\n@test\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@points\n@prompt\n@prelude\n@code\n@your-tests\n@solution\n@title\nT\n@bug first\n2\n",
      )
    ) {
    | Code(s) =>
      check(
        list(string),
        "hints",
        ["second", "first"],
        List.map(s.hidden_bugs, ~f=(b: CodeExercise.wrong_impl(Zipper.t)) =>
          b.hint
        ),
      )
    | Theorem(_)
    | Derivation(_) => fail("expected a code exercise")
    }
  ),
  test_case(
    "CRLF endings, preamble, and column-0 @ Hazel lines parse cleanly",
    `Quick,
    () => {
      let src =
        "ignored preamble line\r\n"
        ++ "another preamble line\r\n"
        ++ "@title\r\nCRLF Title\r\n"
        ++ "@flags\r\nid=3335e34d-d211-4332-91e2-815e9e183885\r\n"
        ++ "@points\r\n@prompt\r\n@prelude\r\n@code\r\n@your-tests\r\n"
        ++ "@solution\r\nlet xs = [1]\r\n@ [2]\r\nin xs\r\n"
        ++ "@test\r\n";
      switch (ExerciseText.of_text(~rel="t.hzt", src)) {
      | Code(s) =>
        check(string, "title", "CRLF Title", s.title);
        check(
          bool,
          "solution keeps column-0 @ list concat",
          true,
          String.is_substring(text(s.correct_impl), ~substring="@ [2]"),
        );
      | Theorem(_)
      | Derivation(_) => fail("expected a code exercise")
      };
    },
  ),
  test_case(
    "exported blank specs reload cleanly",
    `Quick,
    () => {
      let code_e = Exercise.Code(blank);
      check(
        string,
        "blank code spec",
        describe(code_e),
        describe(ExerciseText.of_text(~rel="blank.hzt", to_text(code_e))),
      );
      let thm_e =
        Exercise.Theorem(
          TheoremExercise.blank_spec(
            ~title="BlankT",
            ~module_name="Ex_BlankT",
          ),
        );
      check(
        string,
        "blank theorem spec",
        describe(thm_e),
        describe(ExerciseText.of_text(~rel="blank-t.hzt", to_text(thm_e))),
      );
    },
  ),
  test_case(
    "malformed sources fail to load",
    `Quick,
    () => {
      let code_rest = "@points\n@prompt\n@prelude\n@code\n@your-tests\n@solution\n@test\n";
      let thm_rest = "@prompt\n@prelude\n@lemmas\n@theorem\n¿\n";
      check(
        bool,
        "no id",
        true,
        fails_to_load("@title\nT\n@flags\n" ++ code_rest),
      );
      check(
        bool,
        "empty @title",
        true,
        fails_to_load(
          "@title\n   \n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n"
          ++ code_rest,
        ),
      );
      check(
        bool,
        "invalid UUID",
        true,
        fails_to_load("@title\nT\n@flags\nid=not-a-uuid\n" ++ code_rest),
      );
      check(
        bool,
        "non-integer @flags setting",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885 required_tests=abc\n"
          ++ code_rest,
        ),
      );
      check(
        bool,
        "non-integer @points setting",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@points\nimpl_grading=two\n@prompt\n@prelude\n@code\n@your-tests\n@solution\n@test\n",
        ),
      );
      check(
        bool,
        "non-integer theorem @points max",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@points\nmax=nope\n"
          ++ thm_rest,
        ),
      );
      check(
        bool,
        "unknown flag",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885 requried_tests=3\n"
          ++ code_rest,
        ),
      );
      check(
        bool,
        "a code section in a theorem exercise",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@points\n"
          ++ thm_rest
          ++ "@bug b\n¿\n",
        ),
      );
      check(
        bool,
        "bad predicate",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n"
          ++ code_rest
          ++ "@syntax h\nIsRecursive f\n",
        ),
      );
      check(
        bool,
        "unparseable predicate",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n"
          ++ code_rest
          ++ "@syntax h\n)\n",
        ),
      );
      check(
        bool,
        "incomplete predicate",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n"
          ++ code_rest
          ++ "@syntax h\n(IsRecursive f\n",
        ),
      );
      check(
        bool,
        "unknown predicate",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n"
          ++ code_rest
          ++ "@syntax h\n(IsFast f)\n",
        ),
      );
      check(
        bool,
        "non key=value @flags token",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885 required_tests\n"
          ++ code_rest,
        ),
      );
      check(
        bool,
        "empty module= flag",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885 module=\n"
          ++ code_rest,
        ),
      );
      check(
        bool,
        "two @title sections",
        true,
        fails_to_load(
          "@title\nFirst\n@title\nSecond\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n"
          ++ code_rest,
        ),
      );
      check(
        bool,
        "two @code sections",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n"
          ++ code_rest
          ++ "@code\n2\n",
        ),
      );
      check(
        bool,
        "duplicate @points key",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@points\nimpl_grading=1 impl_grading=2\n@prompt\n@prelude\n@code\n@your-tests\n@solution\n@test\n",
        ),
      );
      check(
        bool,
        "negative required_tests",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885 required_tests=-1\n"
          ++ code_rest,
        ),
      );
      check(
        bool,
        "negative theorem max",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@points\nmax=-5\n"
          ++ thm_rest,
        ),
      );
      check(
        bool,
        "misspelled @sytnax marker",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n"
          ++ code_rest
          ++ "@sytnax x\n(IsRecursive f)\n",
        ),
      );
      check(
        bool,
        "unknown @starter marker",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n"
          ++ code_rest
          ++ "@starter\n1\n",
        ),
      );
      check(
        bool,
        "code exercise missing @solution",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@points\n@prompt\n@prelude\n@code\n@your-tests\n@test\n",
        ),
      );
      check(
        bool,
        "code exercise missing @test",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@points\n@prompt\n@prelude\n@code\n@your-tests\n@solution\n",
        ),
      );
      check(
        bool,
        "theorem exercise with @lemmas but missing @theorem",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@points\n@prompt\n@prelude\n@lemmas\n¿\n",
        ),
      );
      check(
        bool,
        "two @bug sections still load",
        false,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n"
          ++ code_rest
          ++ "@bug a\n1\n@bug b\n2\n",
        ),
      );
    },
  ),
  test_case(
    "empty positional @hints preserve test indices",
    `Quick,
    () => {
      let spec: CodeExercise.spec = {
        ...blank,
        hidden_tests: {
          ...blank.hidden_tests,
          hints: ["", "handles negative input"],
        },
      };
      let txt = ExerciseText.code_to_text(spec);
      switch (ExerciseText.of_text(~rel="blank.hzt", txt)) {
      | Code(loaded) =>
        check(
          list(string),
          "leading empty hint kept",
          ["", "handles negative input"],
          loaded.hidden_tests.hints,
        )
      | Theorem(_)
      | Derivation(_) => fail("expected a code exercise")
      };
      let spec2: CodeExercise.spec = {
        ...blank,
        hidden_tests: {
          ...blank.hidden_tests,
          hints: ["first", "", "third"],
        },
      };
      switch (
        ExerciseText.of_text(
          ~rel="blank.hzt",
          ExerciseText.code_to_text(spec2),
        )
      ) {
      | Code(loaded) =>
        check(
          list(string),
          "internal empty hint kept",
          ["first", "", "third"],
          loaded.hidden_tests.hints,
        )
      | Theorem(_)
      | Derivation(_) => fail("expected a code exercise")
      };
      let spec3: CodeExercise.spec = {
        ...blank,
        hidden_tests: {
          ...blank.hidden_tests,
          hints: ["", "   "],
        },
      };
      switch (
        ExerciseText.of_text(
          ~rel="blank.hzt",
          ExerciseText.code_to_text(spec3),
        )
      ) {
      | Code(loaded) =>
        check(
          list(string),
          "all-empty hints omitted",
          [],
          loaded.hidden_tests.hints,
        )
      | Theorem(_)
      | Derivation(_) => fail("expected a code exercise")
      };
    },
  ),
  test_case(
    "whitespace in module_name and cleared title export parseable .hzt",
    `Quick,
    () => {
      let spec: CodeExercise.spec = {
        ...blank,
        title: "   ",
        module_name: "My Exercise",
        hidden_bugs: [
          {
            impl: blank.your_impl,
            hint: "  \n  ",
          },
        ],
      };
      let (rel, txt) =
        switch (ExerciseText.to_file(Code(spec))) {
        | Some(f) => f
        | None => fail("expected file")
        };
      check(string, "sanitized filename", "my_exercise.hzt", rel);
      check(
        bool,
        "whitespace-only bug hint emits no trailing space",
        false,
        String.is_substring(txt, ~substring="@bug "),
      );
      switch (ExerciseText.of_text(~rel, txt)) {
      | Code(loaded) =>
        check(string, "fallback title", "Untitled Exercise", loaded.title);
        check(
          string,
          "sanitized module_name",
          "My_Exercise",
          loaded.module_name,
        );
      | Theorem(_)
      | Derivation(_) => fail("expected a code exercise")
      };
      let trailing: CodeExercise.spec = {
        ...blank,
        module_name: "Ex_OddlyRecursive ",
      };
      let (rel2, txt2) =
        switch (ExerciseText.to_file(Code(trailing))) {
        | Some(f) => f
        | None => fail("expected file")
        };
      check(string, "trimmed filename", "oddly-recursive.hzt", rel2);
      switch (ExerciseText.of_text(~rel=rel2, txt2)) {
      | Code(loaded) =>
        check(
          string,
          "trimmed module_name",
          "Ex_OddlyRecursive",
          loaded.module_name,
        )
      | Theorem(_)
      | Derivation(_) => fail("expected a code exercise")
      };
      let thm: TheoremExercise.spec =
        TheoremExercise.blank_spec(~title="", ~module_name="My Theorem");
      let (trel, ttxt) =
        switch (ExerciseText.to_file(Theorem(thm))) {
        | Some(f) => f
        | None => fail("expected file")
        };
      check(string, "theorem filename", "my_theorem.hzt", trel);
      switch (ExerciseText.of_text(~rel=trel, ttxt)) {
      | Theorem(loaded) =>
        check(
          string,
          "theorem fallback title",
          "Untitled Exercise",
          loaded.title,
        );
        check(
          string,
          "theorem module_name",
          "My_Theorem",
          loaded.module_name,
        );
      | Code(_)
      | Derivation(_) => fail("expected a theorem exercise")
      };
    },
  ),
  test_case(
    "indented @ lines do not hijack sections and tabs split markers/tokens",
    `Quick,
    () => {
      let src =
        "@title\nT\n"
        ++ "@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\trequired_tests=3\n"
        ++ "@points\ntest_validation=1\timpl_grading=2\n"
        ++ "@prompt\nSee:\n  @code\n  @bug example\n"
        ++ "@prelude\n@code\n@your-tests\n"
        ++ "@solution\nlet xs = [1]\n  @bug @ [2]\nin xs\n"
        ++ "@test\n"
        ++ "@bug\ttab hint\n1\n";
      switch (ExerciseText.of_text(~rel="t.hzt", src)) {
      | Code(s) =>
        check(int, "required_tests via tab", 3, s.your_tests.required);
        check(
          int,
          "impl_grading via tab",
          2,
          s.point_distribution.impl_grading,
        );
        check(
          string,
          "prompt preserves indented @ lines",
          "See:\n  @code\n  @bug example",
          s.prompt,
        );
        check(
          list(string),
          "only real column-0 @bug parsed",
          ["tab hint"],
          List.map(s.hidden_bugs, ~f=(b: CodeExercise.wrong_impl(Zipper.t)) =>
            b.hint
          ),
        );
        check(
          bool,
          "solution kept @bug line",
          true,
          String.is_substring(text(s.correct_impl), ~substring="in xs"),
        );
      | Theorem(_)
      | Derivation(_) => fail("expected a code exercise")
      };
    },
  ),
];

let tests = [
  ("ExerciseText.format", format_tests),
  ("ExerciseText.bundled", loading_tests),
  ("ExerciseText.grading", grading_tests),
];
