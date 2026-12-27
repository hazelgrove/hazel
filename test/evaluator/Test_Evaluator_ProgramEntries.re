/* What ProgramEntries.check says, on programs of all kinds. The programs of the
   statics and evaluator tests are checked where those elaborate them, in a full
   run (Test_Statics_Prelude, Test_Evaluator_Prelude). If one of them fails there,
   its form belongs in `forms`. */

/* At each source site the evaluator should see the same program id
   on both runs. Bypass Statics.mk's memo table to elaborate twice. */
let stable_ids = {
  open Language;
  let prepare = exp => {
    let (_, _, map) =
      Statics.uexp_to_info_map(
        ~ctx=Builtins.ctx_init(Some(Int)),
        ~ana=Typ.temp(Unknown(SynSwitch)),
        ~ancestors=[],
        exp,
        Id.Map.empty,
      );
    StandaloneProgram.eval_info(map);
  };
  QuickAndSlow.law(
    ~quick=4,
    ~count=150,
    "Preparing a program twice gives each source site the same program id",
    QCheck.make(~print=Fn.id, Test_Evaluator_IncrTypes.gen_program),
    src => {
      let exp = Test_Evaluator_IncrTypes.parse(src);
      let first = prepare(exp);
      let second = prepare(exp);
      let f_exp = (continue, e) => {
        let id = info =>
          EvalInfo.find_opt(Exp.rep_id(e), info)
          |> Option.map(~f=(entry: EvalInfo.entry) =>
               Exp.rep_id(entry.program_term)
             );
        if (!Option.equal(Id.equal, id(first), id(second))) {
          QCheck.Test.fail_reportf(
            "Unstable id for %s",
            QCheck_Util.show_core_exp(e),
          );
        };
        continue(e);
      };
      ignore(Exp.map_term(~f_exp, exp));
      true;
    },
  );
};

/* A name too many costs reuse, keeps an unused variable from being reported,
   and has a rename rewrite what is not a use. ProgramEntries.check has the
   other direction, that no name is missing. */
let tight_co_ctx = {
  open Language;
  /* `$hole` stands for a hole. free_vars leaves out the modules that types
     name, and what derivation terms quote: names that gen_program starts
     with dx. */
  let is_checked = x =>
    !String.equal(x, "$hole")
    && !Char.is_uppercase(x.[0])
    && !String.is_prefix(x, ~prefix="dx");
  QuickAndSlow.law(
    ~quick=20,
    ~count=300,
    "A co-context has only names that the expression reads",
    QCheck.make(~print=Fn.id, Test_Evaluator_IncrTypes.gen_program),
    src => {
      let exp = Test_Evaluator_IncrTypes.parse(src);
      let (map, _) = StandaloneProgram.statics_and_elab(exp);
      let f_exp = (continue, e) => {
        let read = Exp.free_vars(e);
        let names =
          Statics.Map.lookup_exp(Exp.rep_id(e), map)
          |> Option.value_map(~default=[], ~f=Info.exp_co_ctx)
          |> List.map(~f=fst);
        List.iter(names, ~f=x =>
          if (is_checked(x) && !List.mem(read, x, ~equal=String.equal)) {
            QCheck.Test.fail_reportf(
              "%s is not read in %s",
              x,
              QCheck_Util.show_core_exp(e),
            );
          }
        );
        continue(e);
      };
      ignore(Exp.map_term(~f_exp, exp));
      true;
    },
  );
};

let random_programs =
  QuickAndSlow.law(
    ~quick=4,
    ~count=150,
    "An entry is of the program's expression: random programs",
    QCheck.make(~print=Fn.id, Test_Evaluator_IncrTypes.gen_program),
    src => {
      ProgramEntries.check(Test_Evaluator_IncrTypes.parse(src));
      true;
    },
  );

/* Mostly ill typed */
let random_expressions =
  QuickAndSlow.law(
    ~quick=100,
    ~count=1000,
    "An entry is of the program's expression: random expressions",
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
      /* A cast that the ascription makes needless */
      "(\"s\", ?=1) : (a=String, ?=Int)",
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
  random_programs
  @ stable_ids
  @ tight_co_ctx
  @ random_expressions
  @ [
    Alcotest.test_case("Forms of all kinds", `Quick, forms),
    Alcotest.test_case("All programs in hazel-programs", `Slow, corpus),
  ]
  @ quick_programs,
);
