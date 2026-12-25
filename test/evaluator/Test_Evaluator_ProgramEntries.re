open Haz3lcore;

/* What ProgramEntries.check says, on programs of all kinds. The programs of the
   statics and evaluator tests are checked where those elaborate them
   (Test_Statics_Prelude, Test_Evaluator_Prelude). */

let qcheck_random_programs =
  QCheck.Test.make(
    ~name="An entry is of the program's expression: random programs",
    ~count=150,
    QCheck.make(~print=Fn.id, Test_Evaluator_IncrTypes.gen_program),
    src => {
      ProgramEntries.check(Test_Evaluator_IncrTypes.parse(src));
      true;
    },
  );

/* Mostly ill typed */
let qcheck_random_expressions =
  QCheck.Test.make(
    ~name="An entry is of the program's expression: random expressions",
    ~count=1000,
    QCheck_Util.arb_exp(~minimal_idents=true, 30),
    exp => {
      ProgramEntries.check(exp);
      true;
    },
  );

let corpus = () => {
  let files =
    List.concat_map(
      ["hazel-programs", "../hazel-programs"],
      ~f=ParsedCorpus.find_hz,
    );
  Alcotest.(check(bool, "there are programs", false, List.is_empty(files)));
  List.iter(
    files,
    ~f=path => {
      let text =
        ParsedCorpus.normalize(
          Stdlib.In_channel.(with_open_bin(path, input_all)),
        );
      /* FastParse does not know every form, and the other parser is slow. */
      let segment =
        switch (
          FastParse.of_text(
            ~materialize=Triggers.invoked_projector,
            ~root=Exp,
            text,
          )
        ) {
        | Some(_) as segment => segment
        | None => ParsedCorpus.to_segment(~root=Exp, text)
        };
      switch (segment) {
      | None => Alcotest.failf("%s does not parse", path)
      | Some(segment) =>
        ProgramEntries.check(~what=path, MakeTerm.go(segment).term)
      };
    },
  );
};

let tests = (
  "Evaluator.ProgramEntries",
  [
    QCheck_alcotest.to_alcotest(~speed_level=`Quick, qcheck_random_programs),
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Quick,
      qcheck_random_expressions,
    ),
    Alcotest.test_case("Programs in hazel-programs", `Quick, corpus),
  ],
);
