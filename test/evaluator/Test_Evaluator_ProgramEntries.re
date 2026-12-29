/* What ProgramEntries.check says, on programs of all kinds. The programs of the
   statics and evaluator tests are checked where those elaborate them, in a full
   run (Test_Statics_Prelude, Test_Evaluator_Prelude). If one of them fails there,
   its form belongs in `forms`. */

let random_law = (~quick, ~count, ~slow_cases=?, name, programs) => {
  let changed =
    QuickAndSlow.aim(~minimum=5, "elaborated to another expression");
  let left_out = QuickAndSlow.aim("with a quantifier left out");
  let no_rules = QuickAndSlow.aim("with a case without rules");
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~slow_cases?,
    ~aims=[changed, left_out, no_rules],
    "An entry is of the program's expression: " ++ name,
    programs,
    exp => {
      ProgramEntries.check(exp);
      let (_, elab) = Language.StandaloneProgram.statics_and_elab(exp);
      if (!Language.Exp.fast_equal(elab, exp)) {
        QuickAndSlow.reach(changed);
      };
      if (Test_ImplicitQuantificationLaws.inserts(elab)) {
        QuickAndSlow.reach(left_out);
      };
      if (Programs.has_empty_case(exp)) {
        QuickAndSlow.reach(no_rules);
      };
      true;
    },
  );
};

let random_laws =
  /* A program with a type that the statics tests draw can take seconds to
     elaborate: those are for the full run, and the quick one has many small
     programs of the grammar, which have modules and signatures. */
  random_law(
    ~quick=100,
    ~slow_cases=
      Programs.arb({
        ...Programs.running,
        shadows: true,
      }),
    ~count=500,
    "random programs",
    QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
  )
  /* Mostly ill typed */
  @ random_law(
      ~quick=60,
      ~slow_cases=QCheck_Util.arb_exp(~minimal_idents=true, 30),
      ~count=1000,
      "random expressions",
      QCheck_Util.arb_exp(~minimal_idents=true, 8),
    );

/* Forms that the others seldom or never have */
let forms = () =>
  List.iter(
    [
      /* The tuple type crosses the module boundary inside an ascription. */
      "((module M = { type T = (Int, Int) } in ((1, 2) : M.T)), 7) : ((Int, Int), Int)",
      "(x=()):: (module x = () in _)",
      "1 2 3",
      "hint \"a\" ++ \"b\" test true end",
      "let y = 1 in proof_object y == 3 end",
      "let f = ((fun x -> x) : Int -> Int) in f",
      "let f : ? = (fun n -> f(n)) in f",
      "((1 : ?)) : Int",
      /* A cast that the ascription makes needless */
      "(\"s\", ?=1) : (a=String, ?=Int)",
      "let y : ? = 1 in module M = { let a = (let x : Int = y in x) } in M.a",
      /* The second a must be a dependency again at c. */
      "module M = { let a = 1; let _ = a; let a = 2; let c = 3 } in M.a",
      /* Labels that are inferred, or lifted around a value */
      "let p : (a=(y=Int), b=Int) = ({ let y = 1 }, 2) in p",
      "let p : (a=(y=Int)) = { let y = 1 } in p",
      "let p : (a=(b=Int), c=Int) = (1, 2) in p",
      /* A cast inside an inserted tuple, and a fixpoint around one */
      "type T = + C((a=?)) in C(1)",
      "type T = + C((a=(b=?)), Int) in C(1, 2)",
      "let f : (a=?) = fun n -> f in f",
      "let f : (a=(b=?)) = typfun t -> f in f",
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
  let text = Stdlib.In_channel.(with_open_bin(path, input_all));
  ProgramEntries.check(
    ~what=path,
    AtOnce.exp(ParsedCorpus.normalize(text)),
  );
};

let all_programs = () =>
  List.concat_map(
    ["hazel-programs", "../hazel-programs"],
    ~f=ParsedCorpus.find_hz,
  );

/* Short reference slides, which have modules, labels and type functions, and some
   larger programs with these. A case each: together they take too long for one
   quick case. The longer slides run in the full corpus below. */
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
      "docs/reference/cards.hz",
      "docs/reference/livelits-builtins.hz",
      "docs/reference/modules.hz",
      "docs/reference/probes.hz",
      "docs/reference/projectors.hz",
      "docs/reference/tables.hz",
      "docs/b2t2/example-programs-groupbysubtractive.hz",
      "docs/b2t2/table-api-constructors-leftjoin.hz",
    ],
  );

let corpus = () => {
  let files = all_programs();
  Alcotest.(check(bool, "there are programs", false, List.is_empty(files)));
  List.iter(files, ~f=check_file);
};

let check_hint = () => {
  open Language.IdTagged.FreshGrammar;
  let hint =
    Exp.tuple_entries([
      Unlabeled(Exp.label_lit("x")),
      Exp.labeled'(Label.empty_hole(), Exp.label_lit("x")),
    ]);
  ProgramEntries.check(Exp.hinted_test(Exp.empty_hole(), hint));
};

let tests = (
  "Evaluator.ProgramEntries",
  [
    Alcotest.test_case(
      "A rejected hint with an inserted cast",
      `Quick,
      check_hint,
    ),
    Alcotest.test_case("Forms of all kinds", `Quick, forms),
    Alcotest.test_case("All programs in hazel-programs", `Slow, corpus),
  ]
  @ random_laws
  @ quick_programs,
);
