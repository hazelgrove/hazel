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

/* Forms that the others seldom or never have */
let forms = () =>
  List.iter(
    [
      "1 2 3",
      "hint \"a\" ++ \"b\" test true end",
      "let y = 1 in proof_object y == 3 end",
      "let f = ((fun x -> x) : Int -> Int) in f",
      "let f : ? = (fun n -> f(n)) in f",
      "((1 : ?)) : Int",
      "let y : ? = 1 in module M = { let a = (let x : Int = y in x) } in M.a",
      /* Labels that are inferred, or lifted around a value */
      "let p : (a=(y=Int), b=Int) = ({ let y = 1 }, 2) in p",
      "let p : (a=(y=Int)) = { let y = 1 } in p",
      "let p : (a=(b=Int), c=Int) = (1, 2) in p",
      /* Arguments that are cast inside a tuple or parentheses */
      "let v : ? = 1 in let f = fun (x : Int, y : Int) -> x in f(v, 2)",
      "let v : ? = 1 in let f = fun (x : Int, y : Int) -> x in f((v), _)(2)",
    ],
    ~f=src =>
    ProgramEntries.check(~what=src, Test_Evaluator_Prelude.parse_exp(src))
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
    Alcotest.test_case("Forms of all kinds", `Quick, forms),
    Alcotest.test_case("Programs in hazel-programs", `Quick, corpus),
  ],
);
