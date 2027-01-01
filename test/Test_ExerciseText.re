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

let unexpected_warning = message => fail(message);
let to_file = ExerciseText.to_file(~confirm=unexpected_warning);

let to_text = (e: Exercise.t): string =>
  switch (to_file(e)) {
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

/* A student who submits the solution, with the hidden tests as their own. */
let model_submission = (s: CodeExercise.spec): CodeExercise.spec => {
  ...s,
  your_impl: s.correct_impl,
  your_tests: {
    ...s.your_tests,
    tests: s.hidden_tests.tests,
  },
};

/* Each hint still has a row, and its link points to that test. */
let check_hint_rows = (report, ids) => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let jumps = ref([]);
  let rows =
    CodeGrading.ImplGradingReport.individual_reports(
      ~signal_jump=
        id => {
          jumps := [id, ...jumps^];
          Ui_effect.Ignore;
        },
      ~report,
      ~editing_impl_grd_rep=false,
      ~globals=Globals.Model.init(),
      ~select_textbox=Ui_effect.Ignore,
    )
    |> H.unsafe_convert_exn
    |> H.select(~selector=".test-report");
  check(
    list(string),
    "visible hints",
    ["inner", "outer", "later"],
    List.concat_map(rows, ~f=H.select(~selector=".test-hint"))
    |> List.map(~f=H.inner_text),
  );
  List.iter(rows, ~f=row => H.User_actions.click_on(row));
  check(
    bool,
    "each hint links to its own site",
    true,
    List.equal(Id.equal, ids, List.rev(jumps^)),
  );
};

/* A timeout can happen before or after a nested test. */
let partial_exercise = (~early, ~hints) => {
  let body =
    early
      ? "let _ = f(1) in let _ = test false end in true"
      : "let _ = test true end in f(1) == 1";
  let source =
    {|@title
Partial
@flags
id=3335e34d-d211-4332-91e2-815e9e183885
@points
test_validation=0 mutation_testing=0 impl_grading=3
@prelude
¿
@code
let f = fun x -> if x == 1 then f(x) else x in ¿
@your-tests
test f(0) == 0 end
@solution
let f = fun x -> x in ¿
@bug loops
let f = fun x -> f(x) in ¿
@bug wrong
let f = fun x -> 1 in ¿
@test
test |}
    ++ body
    ++ " end; test true end\n"
    ++ (hints ? "@hints\ninner\nouter\nlater\n" : "");
  let spec =
    switch (ExerciseText.of_text(~rel="partial.hzt", source)) {
    | Code(s) => s
    | Theorem(_)
    | Derivation(_) => fail("expected a code exercise")
    };
  CodeExercise.eds_of_spec(~settings=CoreSettings.on, spec);
};

/* The three hidden sites are worth one point each, even without hints. */
let unhinted_credit = () => {
  let report =
    partial_exercise(~early=true, ~hints=false) |> GradeExercise.grade_code;
  check(
    pair(float(0.), float(0.)),
    "only the later test passed",
    (1., 3.),
    CodeGrading.GradingReport.overall_score(report),
  );
};

let partial_credit = (~early, ()) => {
  let eds = partial_exercise(~early, ~hints=true);
  let report = GradeExercise.grade_code(eds);
  let (points, max) = CodeGrading.GradingReport.overall_score(report);
  check(float(0.), "available points", 3., max);
  check(
    list(pair(string, string)),
    "completed tests keep their hints",
    [
      (early ? "Indet" : "Pass", "inner"),
      ("Timeout", "outer"),
      ("Pass", "later"),
    ],
    List.map(report.impl_grading_report.hinted_results, ~f=((status, hint)) =>
      (TestStatus.to_string(status), hint)
    ),
  );
  check(float(0.), "earned points", early ? 1. : 2., points);
  let reference =
    GradeExercise.grade_code({
      ...eds,
      your_impl: eds.correct_impl,
    });
  let expected = Option.value_exn(reference.impl_grading_report.test_results);
  check_hint_rows(
    report.impl_grading_report,
    List.map(expected.test_map, ~f=fst),
  );
  check(
    list(string),
    "only the completed failure exposes a mutant",
    ["Fail", "Pass"],
    List.map(report.mutation_testing_report.results, ~f=((status, _)) =>
      TestStatus.to_string(status)
    ),
  );
  let results = Option.value_exn(report.impl_grading_report.test_results);
  check(int, "timeouts", 1, results.timed_out);
  check(
    bool,
    "student sees the timeout",
    true,
    String.is_substring(
      CodeGrading.ImplGradingReport.test_summary_str(results),
      ~substring="timed out",
    ),
  );
};

/* The mutation report already compares the submitted tests against each
   bug. Check it independently of how many points mutation testing earns. */
let grading_tests =
  code_specs
  |> List.map(~f=((rel, s)) =>
       test_case(
         rel
         ++ ": the solution earns full credit and the tests catch every bug",
         `Slow,
         () => {
           let r =
             model_submission(s)
             |> CodeExercise.eds_of_spec(~settings=CoreSettings.on)
             |> GradeExercise.grade_code;
           let (earned, max) = CodeGrading.GradingReport.overall_score(r);
           check(
             int,
             "one result per bug",
             List.length(s.hidden_bugs),
             List.length(r.mutation_testing_report.results),
           );
           check(bool, "has points", true, Float.is_positive(max));
           check(float(0.), "full credit", max, earned);
           List.iter(r.mutation_testing_report.results, ~f=((status, hint)) =>
             check(
               string,
               hint,
               TestStatus.show(Pass),
               TestStatus.show(status),
             )
           );
         },
       )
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
      "two files cannot share a saved exercise",
      `Quick,
      () => {
        let (rel, src) = List.hd_exn(ExerciseSettings_base.sources);
        switch (ExerciseSettings_base.load([(rel, src), ("copy.hzt", src)])) {
        | exception (Failure(msg)) =>
          check(
            bool,
            msg,
            true,
            String.is_prefix(msg, ~prefix="Duplicate exercise ID"),
          )
        | _ => fail("accepted duplicate ID")
        };
      },
    ),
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
    |> List.map(~f=((rel, src, e))
         /* Text survives a Zipper.t change, so the instructor menus
            offer "Export Transitionary Exercise Module" only for
            derivations. */
         =>
           test_case(
             rel
             ++ ": instructor export is the source, with no transitionary export",
             `Quick,
             () => {
               let ex =
                 ExercisesMode.Model.exercise_of_spec(
                   ~settings=Settings.Model.init,
                   ~instructor_mode=true,
                   e,
                 );
               check(
                 pair(string, string),
                 "current editors",
                 (rel, src),
                 Option.value_exn(
                   ExercisesMode.Model.export_exercise_file(
                     ~confirm=unexpected_warning,
                     ex,
                   ),
                 ),
               );
               let edited: ExercisesMode.Model.exercise =
                 switch (Test_ResetExercise.edit_exercise(ex)) {
                 | Code(c) =>
                   Code({
                     ...c,
                     editors:
                       CodeExercise.map(c.editors, Fn.id, _ =>
                         Test_ResetExercise.edited_editor()
                       ),
                   })
                 | (Theorem(_) | Derivation(_)) as other => other
                 };
               let (filename, contents) =
                 Option.value_exn(
                   ExercisesMode.Model.export_exercise_file(
                     ~confirm=unexpected_warning,
                     edited,
                   ),
                 );
               let loaded = ExerciseText.of_text(~rel=filename, contents);
               let current =
                 ExercisesMode.Model.exercise_of_spec(
                   ~settings=Settings.Model.init,
                   ~instructor_mode=true,
                   loaded,
                 );
               check(
                 string,
                 "edited export",
                 Test_ResetExercise.exercise_text(edited),
                 Test_ResetExercise.exercise_text(current),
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
           )
         )
  );

let fails_to_load = (src: string): bool => {
  let src =
    String.is_substring(src, ~substring="@theorem")
      ? src : src ++ "@code\n@solution\n@test\n";
  switch (ExerciseText.of_text(~rel="t.hzt", src)) {
  | Code(_)
  | Theorem(_)
  | Derivation(_) => false
  | exception (Failure(_)) => true
  };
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

/* Type the programs, including unfinished ones. The editor supplies the
   holes: inserting marker pairs by hand can describe impossible states
   (see TextRoundtrip.ConcaveMarker). Reload goes through
   the same fast-first parser as the app. Neither piece IDs nor the caret
   belong to an exercise. */
let draw_exercise = rs => {
  let pick = xs => QCheck.Gen.oneof_list(xs, rs);
  let many = f => List.init(QCheck.Gen.int_range(0, 5, rs), ~f=_ => f());
  let line = () =>
    pick([
      "",
      "@",
      "@@x",
      "@test",
      "@bug x",
      "@syntax h",
      " @code",
      "Try this.",
    ]);
  let title = pick(["@test", "Title", "Title\n\n@notes", "Two words  "]);
  let prompt = String.concat(~sep="\n", many(line));
  let program = () => {
    let atom = () =>
      pick(["x", "", string_of_int(QCheck.Gen.int_range(0, 1000, rs))]);
    let body =
      pick([
        atom(),
        atom() ++ " +",
        "fun x ->",
        "let x = " ++ atom() ++ " in",
        "[" ++ atom() ++ "]\n@ [" ++ atom() ++ "]",
        atom() ++ " " ++ atom(),
        "test " ++ atom() ++ " ==  end",
        "f(" ++ atom() ++ ")",
      ]);
    let src = pick(["", "\n", "  "]) ++ body ++ pick(["", "\n", "\n\n"]);
    Option.value_exn(Parser.to_zipper(~root=Exp, src));
  };
  let points = () => QCheck.Gen.int_range(0, 10, rs);
  if (QCheck.Gen.bool(rs)) {
    Exercise.Theorem({
      ...TheoremExercise.blank_spec(~title, ~module_name="Ex_Proof"),
      prompt,
      max_points: points(),
      prelude: program(),
      theorem: program(),
      lemmas: program(),
    });
  } else {
    Exercise.Code({
      ...blank,
      title,
      prompt,
      point_distribution: {
        test_validation: points(),
        mutation_testing: points(),
        impl_grading: points(),
      },
      prelude: program(),
      your_impl: program(),
      correct_impl: program(),
      your_tests: {
        tests: program(),
        required: points(),
        provided: points(),
      },
      hidden_tests: {
        tests: program(),
        hints: many(line),
      },
      hidden_bugs:
        many(() =>
          {
            CodeExercise.impl: program(),
            hint: pick(["", "bad", "@bad"]),
          }
        ),
      syntax_tests:
        many(() =>
          (
            pick(["", "@test", "check f"]),
            pick([
              SyntaxTest.IsRecursive("f"),
              IsNotRecursive("g"),
              IsTailRecursive("f"),
              VarApplied("foo"),
            ]),
          )
        ),
    });
  };
};

let editors = (e: Exercise.t) =>
  switch (e) {
  | Code(s) => CodeExercise.editors(s)
  | Theorem(s) => [s.prelude, s.lemmas, s.theorem]
  | Derivation(_) => fail("no text form")
  };

/* Compare manual settings in program order, independent of creation order. */
let same_editor = (a: Zipper.t, b: Zipper.t) => {
  let segment = z => Zipper.unselect_and_zip(z);
  let manuals = (z: Zipper.t, seg) =>
    Segment.IDs.all(seg)
    |> List.filter_map(~f=id =>
         List.Assoc.find(z.refractors.manuals, id, ~equal=Id.equal)
       );
  let left = segment(a);
  let right = segment(b);
  EditingPrelude.equal_segment_with(~spaces=true, left, right)
  && List.equal(Refractors.equal_entry, manuals(a, left), manuals(b, right));
};

/* Export followed by reload preserves every field and each program segment. */
let preserves = (e, rel, src) => {
  let loaded = ExerciseText.of_text(~rel, src);
  String.equal(describe(e), describe(loaded))
  && List.equal(same_editor, editors(e), editors(loaded))
  || QCheck.Test.fail_reportf(
       "source:\n%s\nloaded:\n%s",
       src,
       describe(loaded),
     );
};

/* Generated specs with typed programs should need no warning. */
let roundtrips = e => {
  let (rel, src) = Option.value_exn(to_file(e));
  preserves(e, rel, src);
};

let laws =
  QuickAndSlow.law(
    ~quick=4,
    ~count=100,
    "exercise text preserves fields and program structure",
    QCheck.make(~print=describe, draw_exercise),
    roundtrips,
  );

let starters = [|"[1]", "test 1 end", "f(x)", "let x = 1 in x"|];

/* After in-place edits every export that needs no warning must round-trip. */
let edited_export = (programs, action, edits) => {
  let (_, your_impl) =
    Test_RoundtripFuzz.edited(programs, ~edit=n => [action(n)], edits);
  let e =
    Exercise.Code({
      ...blank,
      your_impl,
    });
  let warned = ref(false);
  let cancel = _ => {
    warned := true;
    false;
  };
  switch (ExerciseText.to_file(~confirm=cancel, e)) {
  | None => warned^
  | Some((rel, src)) => ! warned^ && preserves(e, rel, src)
  };
};

let edited_law =
  QuickAndSlow.law(
    ~quick=8,
    ~count=100,
    "unwarned export preserves the edited program",
    Test_RoundtripFuzz.edits_of(starters),
    edited_export(starters, Test_RoundtripFuzz.action_of),
  );

let projector_law = {
  let programs = [|"^^probe(1)", "^^fold(1)"|];
  QuickAndSlow.law(
    ~quick=3,
    ~count=100,
    "unwarned export preserves edits around probes and folds",
    Test_RoundtripFuzz.edits_of(programs),
    edited_export(programs, n => Test_RoundtripFuzz.wide_action_of(n)),
  );
};

let rejection_tests = {
  let header = "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n";
  let core = "@code\n@solution\n@test\n";
  [
    (core ++ "@title\nT\n", 8, "@title"),
    (core ++ "@code\n", 8, "@code"),
    ("id=a\n" ++ core, 5, "id"),
    ("required_tests=2\nrequired_tests=3\n" ++ core, 6, "required_tests"),
    ("provided_tests=-2\n" ++ core, 5, "provided_tests"),
    ("required_tests=-1\n" ++ core, 5, "required_tests"),
    (core ++ "@points\nimpl_grading=1 impl_grading=0", 9, "impl_grading"),
    (core ++ "@points\nmutation_testing=-1", 9, "mutation_testing"),
    ("@theorem\n@points\nmax=-1", 7, "max"),
    (core ++ "@syntax h\n(IsFast f)", 9, "predicate"),
    (core ++ "@sytnax hint", 8, "@sytnax"),
    (core ++ "@test extra", 8, "@test"),
    ("@code\n@test\n", 7, "@solution"),
    ("@solution\n@test\n", 7, "@code"),
    ("@code\n@solution\n", 7, "@test"),
    ("@lemmas\n", 6, "@theorem"),
  ]
  |> List.mapi(~f=(i, (body, line, expected)) =>
       test_case(
         Printf.sprintf("diagnose %s at line %d (%d)", expected, line, i),
         `Quick,
         () =>
         switch (ExerciseText.of_text(~rel="bad.hzt", header ++ body)) {
         | exception (Failure(msg)) =>
           check(
             bool,
             msg,
             true,
             String.is_substring(
               msg,
               ~substring=Printf.sprintf("bad.hzt:%d:", line),
             )
             && String.is_substring(msg, ~substring=expected),
           )
         | Code(_)
         | Theorem(_)
         | Derivation(_) => fail("accepted " ++ body)
         }
       )
     );
};

/* Export the edited cell, including edits that text alone cannot recover. */
let edit_tests = {
  let check_edit = (name, expected, make) =>
    test_case(
      name,
      `Quick,
      () => {
        let z = make();
        let e =
          Exercise.Theorem({
            ...TheoremExercise.blank_spec(~title="T", ~module_name="Ex_T"),
            lemmas: z,
          });
        check(string, "edited text", expected, text(z));
        let offered = ref(false);
        let cancel = _ => {
          offered := true;
          false;
        };
        check(
          bool,
          "cancel stops export",
          true,
          Option.is_none(ExerciseText.to_file(~confirm=cancel, e)),
        );
        check(bool, "asked before download", true, offered^);
        check(
          bool,
          "can still download",
          true,
          Option.is_some(ExerciseText.to_file(~confirm=_ => true, e)),
        );
      },
    );
  let edit = (src, left, action, ()) =>
    snd(Test_RoundtripFuzz.edit_program(src, ~left, [action]));
  let expanded = () => {
    let fold = HztText.zipper_of(~source="fold", "^^fold(1)");
    switch (Zipper.unselect_and_zip(fold)) {
    | [Projector(p)] =>
      let m = FoldProj.t_of_sexp(Sexplib.Sexp.of_string(p.model));
      check(bool, "collapsed", false, m.expanded);
      let model =
        FoldProj.sexp_of_t({
          ...m,
          expanded: true,
        })
        |> Sexplib.Sexp.to_string;
      Zipper.unzip([
        Projector({
          ...p,
          model,
        }),
      ]);
    | _ => fail("expected fold")
    };
  };
  [
    check_edit("insert a bracket", "[[1]", edit("[1]", 2, Insert("["))),
    check_edit(
      "delete a space",
      "test1 end",
      edit("test 1 end", 3, Destruct(Local(Left, ByChar))),
    ),
    check_edit("expand a fold", "^^fold(1)", expanded),
    check_edit("change manual probe display", "^^probe(1)", () => {
      let before = Test_Undo.with_probe();
      let after =
        Test_Undo.apply(
          before,
          Test_Undo.probe_local(before, ToggleAutoRich),
        );
      check(
        bool,
        "probe changed",
        false,
        String.equal(
          Test_Undo.probe_model(before),
          Test_Undo.probe_model(after),
        ),
      );
      Page.Update.get_editor(after.current).editor.state.zipper;
    }),
    test_case(
      "a hidden test with an incomplete bracket needs confirmation",
      `Quick,
      () => {
        let tests = edit("[1]", 2, Insert("["), ());
        let spec =
          Exercise.Code({
            ...blank,
            hidden_tests: {
              ...blank.hidden_tests,
              tests,
            },
          });
        check(
          bool,
          "hidden tests",
          true,
          Option.is_none(ExerciseText.to_file(~confirm=_ => false, spec)),
        );
      },
    ),
    test_case(
      "a hole keeps the space it owes or export warns",
      `Quick,
      () => {
        let (_, z) =
          Test_RoundtripFuzz.edit_program(
            "ab",
            ~left=0,
            [Move(Local(Left, ByChar)), Insert(" ")],
          );
        check(
          string,
          "fill hole",
          "a +b",
          text(Test_RoundtripFuzz.apply(z, Insert("+"))),
        );
        let spec =
          Exercise.Code({
            ...blank,
            your_impl: z,
          });
        check(
          bool,
          "space",
          true,
          Option.is_none(ExerciseText.to_file(~confirm=_ => false, spec)),
        );
      },
    ),
  ];
};

let format_tests = [
  test_case("UUID consumes the entire flag", `Quick, () =>
    check(
      bool,
      "suffix",
      true,
      fails_to_load(
        "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885junk\n",
      ),
    )
  ),
  test_case(
    "prompt line resembling a test marker",
    `Quick,
    () => {
      let e =
        Exercise.Code({
          ...blank,
          prompt: "Intro\n@test\nmore",
        });
      check(
        string,
        "prompt and hidden tests",
        describe(e),
        describe(ExerciseText.of_text(~rel="blank.hzt", to_text(e))),
      );
    },
  ),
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
        switch (to_file(e)) {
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
    "a theorem exercise round-trips through text",
    `Quick,
    () => {
      let e =
        Exercise.Theorem({
          ...TheoremExercise.blank_spec(~title="T", ~module_name="Ex_T"),
          max_points: 7,
        });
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
        Option.is_none(to_file(Ex_EvaluationDerivation.exercise)),
      );
    },
  ),
  test_case("sections parse in any order; bugs keep theirs", `Quick, () =>
    switch (
      ExerciseText.of_text(
        ~rel="t.hzt",
        "@bug second\n1\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@title\nT\n@bug first\n2\n@solution\n@code\n@test\n",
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
    "CRLF endings and escaped column-0 @ Hazel lines parse cleanly",
    `Quick,
    () => {
      let src =
        "@code\r\n"
        ++ "@test\r\n"
        ++ "@title\r\nCRLF Title\r\n"
        ++ "@flags\r\nid=3335e34d-d211-4332-91e2-815e9e183885\r\n"
        ++ "@solution\r\nlet xs = [1]\r\n@@ [2]\r\nin xs\r\n";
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
    "malformed sources fail to load",
    `Quick,
    () => {
      check(bool, "no id", true, fails_to_load("@title\nT\n"));
      check(
        bool,
        "empty @title",
        true,
        fails_to_load(
          "@title\n   \n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n",
        ),
      );
      check(
        bool,
        "invalid UUID",
        true,
        fails_to_load("@title\nT\n@flags\nid=not-a-uuid\n"),
      );
      check(
        bool,
        "non-integer @flags setting",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885 required_tests=abc\n",
        ),
      );
      check(
        bool,
        "non-integer @points setting",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@points\nimpl_grading=two\n",
        ),
      );
      check(
        bool,
        "non-integer theorem @points max",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@points\nmax=nope\n@theorem\n¿\n",
        ),
      );
      check(
        bool,
        "unknown flag",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885 requried_tests=3\n",
        ),
      );
      check(
        bool,
        "a code section in a theorem exercise",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@theorem\n¿\n@bug b\n¿\n",
        ),
      );
      check(
        bool,
        "bad predicate",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@syntax h\nIsRecursive f\n",
        ),
      );
      check(
        bool,
        "unparseable predicate",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@syntax h\n)\n",
        ),
      );
      check(
        bool,
        "incomplete predicate",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@syntax h\n(IsRecursive f\n",
        ),
      );
      check(
        bool,
        "unknown predicate",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885\n@syntax h\n(IsFast f)\n",
        ),
      );
      check(
        bool,
        "non key=value @flags token",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885 required_tests\n",
        ),
      );
      check(
        bool,
        "empty module= flag",
        true,
        fails_to_load(
          "@title\nT\n@flags\nid=3335e34d-d211-4332-91e2-815e9e183885 module=\n",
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
      let txt = to_text(Code(spec));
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
      switch (ExerciseText.of_text(~rel="blank.hzt", to_text(Code(spec2)))) {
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
      switch (ExerciseText.of_text(~rel="blank.hzt", to_text(Code(spec3)))) {
      | Code(loaded) =>
        check(
          list(string),
          "trailing empty hints keep their positions",
          ["", "   "],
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
        switch (to_file(Code(spec))) {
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
        switch (to_file(Code(trailing))) {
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
        switch (to_file(Theorem(thm))) {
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
        ++ "@solution\nlet xs = [1]\n  @bug @ [2]\nin xs\n"
        ++ "@bug\ttab hint\n1\n@code\n@test\n";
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
  ("ExerciseText.format", format_tests @ edit_tests),
  ("ExerciseText.law", laws @ edited_law @ projector_law),
  ("ExerciseText.reject", rejection_tests),
  ("ExerciseText.bundled", loading_tests),
  (
    "ExerciseText.grading",
    [
      test_case(
        "points around a timeout",
        `Slow,
        partial_credit(~early=false),
      ),
      test_case(
        "timeout before an inner test",
        `Slow,
        partial_credit(~early=true),
      ),
      test_case("timeout without exercise hints", `Slow, unhinted_credit),
      ...grading_tests,
    ],
  ),
];
