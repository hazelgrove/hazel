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
      /* A typfun that is put in around a value or a function */
      "let p : (l=a -> a) = fun x -> x in p.l",
      "let y = 1 in let f : a -> Int = fun x -> y in f(2)",
      "let f : a -> a = fun x -> f(x) in f(1)",
      "let g : (a -> a) -> Int = fun h -> 1 in g(fun x -> x)",
      "let f : a -> a = ((fun x -> x) : ?) in f(1)",
      "let f = fun (x : a) -> x in f(1)",
      /* A module binding that a cast is put around */
      "module B = { type T = Bool } in let y : B.T = (module B = { type T = Int } in true) in y",
      "type T = Int in module B = { type T = Bool; let x = true } in B.x",
      "module B = { type T = Int; let x : T = 1 } in let y : B.T = (module B = { type T = Bool; let x = true } in B.x) in y",
      "let y : ? = (module M : { let f : a -> a } = { let f = fun x -> x } in M.f(1)) in y",
    ],
    ~f=src =>
    ProgramEntries.check(~what=src, Test_Evaluator_Prelude.parse_exp(src))
  );

let check_file = (path: string) => {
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
};

let all_programs = () =>
  List.concat_map(
    ["hazel-programs", "../hazel-programs"],
    ~f=ParsedCorpus.find_hz,
  );

/* The reference slides, which have modules, labels and type functions, and some
   larger programs with these. A case each: together they take too long for one
   quick case. */
let quick_programs =
  List.map(
    ~f=
      name =>
        Alcotest.test_case(
          name,
          `Quick,
          () => {
            let is_it = String.is_suffix(~suffix="hazel-programs/" ++ name);
            switch (List.filter(all_programs(), ~f=is_it)) {
            | [] => Alcotest.failf("there is no %s", name)
            | paths => List.iter(paths, ~f=check_file)
            };
          },
        ),
    [
      "docs/reference/adts.hz",
      "docs/reference/basic-reference.hz",
      "docs/reference/cards.hz",
      "docs/reference/livelits-builtins.hz",
      "docs/reference/modules.hz",
      "docs/reference/polymorphism.hz",
      "docs/reference/probes.hz",
      "docs/reference/projectors.hz",
      "docs/reference/tables.hz",
      "docs/reference/tuples.hz",
      "config/colors.hz",
      "docs/b2t2/example-programs-groupbysubtractive.hz",
      "docs/b2t2/table-api-constructors-leftjoin.hz",
    ],
  );

let corpus = () => {
  let files = all_programs();
  Alcotest.(check(bool, "there are programs", false, List.is_empty(files)));
  List.iter(files, ~f=check_file);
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
    Alcotest.test_case("All programs in hazel-programs", `Slow, corpus),
  ]
  @ quick_programs,
);
