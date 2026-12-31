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

let segments = (e: Exercise.t) =>
  (
    switch (e) {
    | Code(s) => CodeExercise.editors(s)
    | Theorem(s) => [s.prelude, s.lemmas, s.theorem]
    | Derivation(_) => fail("no text form")
    }
  )
  |> List.map(~f=z => Zipper.unselect_and_zip(z));

let roundtrips = e => {
  let (rel, src) = Option.value_exn(ExerciseText.to_file(e));
  let loaded = ExerciseText.of_text(~rel, src);
  String.equal(describe(e), describe(loaded))
  && List.equal(
       EditingPrelude.equal_segment,
       segments(e),
       segments(loaded),
     )
  || QCheck.Test.fail_reportf(
       "source:\n%s\nloaded:\n%s",
       src,
       describe(loaded),
     );
};

let laws =
  QuickAndSlow.law(
    ~quick=4,
    ~count=100,
    "exercise text preserves fields and program structure",
    QCheck.make(~print=describe, draw_exercise),
    roundtrips,
  );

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
         | _ => fail("accepted " ++ body)
         }
       )
     );
};

let format_tests = [
test_case("prompt line resembling a test marker", `Quick, () => {
  let e = Exercise.Code({...blank, prompt: "Intro\n@test\nmore"});
  check(string, "prompt and hidden tests", describe(e),
    describe(ExerciseText.of_text(~rel="blank.hzt", to_text(e))));
}),
];
let migration =
  List.map2_exn(List.take(ExerciseSettings_base.exercises, 3), bundled,
    ~f=(old, (rel, _, loaded)) =>
      test_case(rel, `Quick, () => {
        check(string, "every field and editor", describe(old), describe(loaded));
        check(bool, "programs", true, List.equal(EditingPrelude.equal_segment, segments(old), segments(loaded)));
      }));
let tests = [
  ("ExerciseText.migration", migration),
  ("ExerciseText.format", format_tests),
  ("ExerciseText.law", laws),
  ("ExerciseText.reject", rejection_tests),
];
