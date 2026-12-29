open Alcotest;
open Language;

/* Livelits defined in the program, `let ^name = { ... }` (UserLivelit): a
   definition is checked against the Livelit signature at its own types, a
   use `^name(model)` has the type the definition declares for Expansion, and
   it evaluates to the definition's expand applied to the model. */

/* A livelit with the members a definition can change spliced in. */
let def =
    (
      ~types="type Model = Int; type Action = Int; type Expansion = Int;",
      ~init="let init = Pure(1);",
      ~update="let update = fun m -> fun a -> Pure(m + a);",
      ~view="let view = fun m -> Pure(Text(\"n\"));",
      ~expand="let expand = fun m -> m * 2",
      body,
    ) =>
  "let ^dbl = { "
  ++ types
  ++ " "
  ++ init
  ++ " "
  ++ update
  ++ " "
  ++ view
  ++ " "
  ++ expand
  ++ " } in "
  ++ body;

/* An inner definition of ^dbl, of other types, under the outer one. */
let shadowing =
  def(
    def(
      ~types=
        "type Model = String; type Action = Int; type Expansion = String;",
      ~init="let init = Pure(\"\");",
      ~update="let update = fun m -> fun a -> Pure(m);",
      ~view="let view = fun m -> Pure(Text(m));",
      ~expand="let expand = fun m -> m ++ \"!\"",
      "^dbl(\"a\")",
    ),
  );

/* A livelit with two splices, made by init, whose use is the sum of their
   code's values in the client's scope. */
let two = (body: string): string =>
  "let ^two = { type Model = (lo=SpliceRef, hi=SpliceRef); type Action = Int; type Expansion = Int; "
  ++ "let init = NewSplice(((IntT, Some(\"0\")), fun lo -> NewSplice(((IntT, Some(\"9\")), fun hi -> Pure((lo=lo, hi=hi)))))); "
  ++ "let update = fun m -> fun a -> Pure(m); "
  ++ "let view = fun m -> Pure(Text(\"n\")); "
  ++ "let expand = fun m -> case (m.lo, m.hi) | (SpliceRef((_, lo)), SpliceRef((_, hi))) => lo + hi end "
  ++ "} in "
  ++ body;

/* ^two, with its commands written by the helpers new_splice and
   eval_splice and joined by Bind. */
let two_by_calls = (body: string): string =>
  "let ^two = { type Model = (lo=SpliceRef, hi=SpliceRef); type Action = Int; type Expansion = Int; "
  ++ "let init = Bind((new_splice((IntT, Some(\"0\"))), fun lo -> Bind((new_splice((IntT, Some(\"9\"))), fun hi -> Pure((lo=lo, hi=hi)))))); "
  ++ "let update = fun m -> fun a -> Pure(m); "
  ++ "let view = fun m -> Bind((eval_splice(m.lo), fun r -> Pure(Text(\"n\")))); "
  ++ "let expand = fun m -> case (m.lo, m.hi) | (SpliceRef((_, lo)), SpliceRef((_, hi))) => lo + hi end "
  ++ "} in "
  ++ body;

let on_one_line = (text: string): string =>
  String.split_on_chars(text, ~on=[' ', '\n'])
  |> List.filter(~f=word => !String.is_empty(word))
  |> String.concat(~sep=" ");

/* Each error once, as `term: what is said of it`. */
let errors = (program: string): list(string) =>
  Haz3lcore.ErrorPrint.all(
    Test_Statics_Prelude.statics(Test_Statics_Prelude.parse_exp(program)),
  )
  |> List.map(~f=error =>
       error
       |> String.chop_prefix_if_exists(~prefix="Error in term:")
       |> String.substr_replace_first(
            ~pattern="\nNature of error: ",
            ~with_=": ",
          )
       |> on_one_line
     )
  |> List.dedup_and_sort(~compare=String.compare);

let statics_cases = [
  (
    "a closed value a builtin cannot decode",
    "^slider((3))",
    ["^slider((3)): This built-in livelit cannot read the model as written"],
  ),
  ("a well-formed definition and a use", def("^dbl(3)"), []),
  (
    "a helper member, allowed as the definition is a module expression",
    def(
      ~expand="let twice = fun x -> x * 2; let expand = fun m -> twice(m)",
      "^dbl(3)",
    ),
    [],
  ),
  (
    "a definition without update",
    def(~update="", "^dbl(3)"),
    [
      "{ type Model = Int; type Action = Int; type Expansion = Int; let init = Pure(1); let view = (fun m -> Pure(Text(\"n\"))); let expand = (fun m -> m * 2) }: Module is missing members required by its signature: update",
    ],
  ),
  (
    "a definition without type Expansion",
    def(~types="type Model = Int; type Action = Int;", "^dbl(3)"),
    [
      "{ type Model = Int; type Action = Int; let init = Pure(1); let update = (fun m -> (fun a -> Pure(m + a))); let view = (fun m -> Pure(Text(\"n\"))); let expand = (fun m -> m * 2) }: Module is missing members required by its signature: Expansion",
    ],
  ),
  (
    "a view that answers a string, not HTML",
    def(~view="let view = fun m -> Pure(\"x\");", "^dbl(3)"),
    ["\"x\": Expecting type HTML but got inconsistent type String"],
  ),
  (
    "an init whose model is not a Model",
    def(~init="let init = Pure(true);", "^dbl(3)"),
    ["true: Expecting type Int but got inconsistent type Bool"],
  ),
  (
    "an expand that does not give an Expansion",
    def(~expand="let expand = fun m -> true", "^dbl(3)"),
    ["true: Expecting type Int but got inconsistent type Bool"],
  ),
  (
    "a use's model is checked against Model",
    def("^dbl(\"x\")"),
    ["\"x\": Expecting type Int but got inconsistent type String"],
  ),
  (
    "a use has the type the definition declares for Expansion",
    def(
      ~types="type Model = Int; type Action = Int; type Expansion = String;",
      ~expand="let expand = fun m -> if m > 0 then \"up\" else \"down\"",
      "^dbl(3) + 1",
    ),
    ["^dbl(3): Expecting type Int but got inconsistent type String"],
  ),
  (
    "a type member written in terms of another",
    def(
      ~types=
        "type Count = Int; type Model = Count; type Action = Int; type Expansion = Count;",
      "^dbl(true)",
    ),
    ["true: Expecting type Int but got inconsistent type Bool"],
  ),
  ("an inner definition shadows an outer one", shadowing, []),
  (
    "a helper type named HTML, which does not change what view is checked against",
    def(
      ~types=
        "type HTML = String; type Model = Int; type Action = Int; type Expansion = Int;",
      "^dbl(3)",
    ),
    [],
  ),
  (
    "a splice's code is typed in the client's scope",
    two("let x = 1 in ^two((lo=(x), hi=(2)))"),
    [],
  ),
  (
    "commands written by the helpers new_splice and eval_splice",
    two_by_calls("let x = 1 in ^two((lo=(x), hi=(2)))"),
    [],
  ),
  (
    "a splice's code that is ill-typed is marked where it is written",
    two("^two((lo=(1 + \"a\"), hi=(2)))"),
    ["\"a\": Expecting type Int but got inconsistent type String"],
  ),
];

/* Only a module expression defines a livelit, so any other definition is
   marked where it is written. Its uses then have unknown types, and are not
   marked again. */
let not_module = [
  (
    "a definition that is a variable, not a module expression",
    "let m = { type Model = Int; type Action = Int; type Expansion = Int; let init = Pure(1); let update = fun m -> fun a -> Pure(m + a); let view = fun m -> Pure(Text(\"n\")); let expand = fun m -> m * 2 } in let ^x = m in ^x(3)",
    ["m: Expected a module expression: a livelit is defined by { ... }"],
  ),
  (
    "a definition that is a module under an ascription",
    "let ^x = ({ let expand = fun m -> m * 2 } : { let expand : Int -> Int }) in ^x(3)",
    [
      "({ let expand = (fun m -> m * 2) }:{ let expand:Int -> Int }): Expected a module expression: a livelit is defined by { ... }",
    ],
  ),
  ("a definition not yet written, a hole", "let ^x = ? in ^x(3)", []),
];

/* `^x` binds a livelit only as an expression's let's whole pattern. Anywhere
   else it is marked, and shadows the livelit, so a use under it is not checked
   against the livelit outside: else ^dbl("x") would be marked for its model.
   A module's item has a mark of its own. */
let misplaced_binder = "^dbl: A livelit name binds only as a let's whole pattern: let ^x = { ... }";
let misplaced_binders = [
  (
    "a function's parameter",
    def("let f = fun ^dbl -> ^dbl(\"x\") in f(5)"),
    [misplaced_binder],
  ),
  (
    "a case's pattern",
    def("case 5 | ^dbl => ^dbl(\"x\") end"),
    [misplaced_binder],
  ),
  (
    "a part of a let's pattern",
    def("let (^dbl, y) = (1, 2) in ^dbl(\"x\")"),
    [misplaced_binder],
  ),
  (
    "a module's item, as a livelit is not yet defined in a module",
    "module M = { let ^d = { type Model = Int; type Action = Int; type Expansion = Int; let init = Pure(1); let update = fun m -> fun a -> Pure(m); let view = fun m -> Pure(Text(\"n\")); let expand = fun m -> m } } in 1",
    [
      "^d: A livelit can't be defined inside a module yet; define it outside, with let ^x = { ... } in ...",
    ],
  ),
];

let evaluation_cases = [
  ("a use is its expansion", "6", def("^dbl(3)")),
  (
    "an expansion reaches a helper",
    "9",
    def(
      ~expand="let twice = fun x -> x * 2; let expand = fun m -> twice(m)",
      "^dbl(4) + 1",
    ),
  ),
  ("a negative model is a signed literal", "0", def("^dbl(-5) + 10")),
  ("a use of an inner definition is its expansion", "\"a!\"", shadowing),
  (
    "a splice's code runs in the client's scope",
    "7",
    two("let x = 5 in ^two((lo=(x), hi=(2)))"),
  ),
  (
    "a splice's code runs in the client's scope, with commands by the helpers",
    "7",
    two_by_calls("let x = 5 in ^two((lo=(x), hi=(2)))"),
  ),
  (
    "a use of a definition not yet written is indeterminate, and the program goes on",
    "7",
    "let ^x = ? in let _ = ^x(3) in 7",
  ),
  (
    "a use of a definition that is not a module expression runs what it names",
    "6",
    "let m = { type Model = Int; type Action = Int; type Expansion = Int; let init = Pure(1); let update = fun m -> fun a -> Pure(m + a); let view = fun m -> Pure(Text(\"n\")); let expand = fun m -> m * 2 } in let ^x = m in ^x(3)",
  ),
];

/* (Matthew and Cyrus, 12-24) The JS monad. A JS(T) runs only in a
   livelit's init and update, which the livelit runner performs
   (UserLivelitEval.walk_js): it walks a JS computation as it walks
   UpdateCmd's commands, and a JS bind's first part may be one of those
   commands. JS(T) and UpdateCmd(T) are consistent. */
let js_statics_cases = [
  (
    "init and update answering JS(Model)",
    def(
      ~init="let init = pure(1);",
      ~update=
        "let update = fun m -> fun a -> let r : JS(Model) = bind(foreign_new(a), fun _ -> pure(m + a)) in r;",
      "^dbl(3)",
    ),
    [],
  ),
  (
    "an UpdateCmd command as JS bind's first part",
    "let m : JS(ForeignRef) = bind(foreign_new(1), fun r -> pure(r)) in m",
    [],
  ),
];

/* init, given as a labeled tuple's member, run by the livelit runner */
let runs_to = (init: string): (Exp.t, list(UserLivelitEval.splice_effect)) =>
  switch (
    UserLivelitEval.init_effects(
      Test_Evaluator_Prelude.parse_and_evaluate("(init=" ++ init ++ ")"),
    )
  ) {
  | Error(e) => fail(init ++ " did not run: " ++ e)
  | Ok(r) => r
  };

let ref_of = (model: Exp.t): string =>
  switch (UserLivelitEval.of_foreign_ref(model)) {
  | Some((id, _)) => id
  | None => fail("the model is not a ForeignRef")
  };

let runner_runs_js = () => {
  let (v, effects) =
    runs_to(
      "let a = floats32(1) in bind(set(cell(a, 0), 2.), fun _ -> bind(get(cell(a, 0)), fun x -> pure(x +. 1.)))",
    );
  check(
    Test_Evaluator_Prelude.dhexp_typ,
    "the computation's answer",
    Test_Evaluator_Prelude.parse_and_evaluate("3."),
    v,
  );
  check(int, "no splice effects", 0, List.length(effects));
  let (v, _) =
    runs_to(
      "let a = floats32(3) in bind(each(0, 3, fun i -> set(cell(a, i), 2.)), fun _ -> get(cell(a, 2)))",
    );
  check(
    Test_Evaluator_Prelude.dhexp_typ,
    "each, walked by the runner",
    Test_Evaluator_Prelude.parse_and_evaluate("2."),
    v,
  );
};

let js_bind_over_commands = () => {
  let (model, _) =
    runs_to(
      "bind(foreign_new(1), fun r -> bind(foreign_set(r, 5), fun _ -> pure(r)))",
    );
  check(
    option(Test_Evaluator_Prelude.dhexp_typ),
    "foreign_set in a JS bind wrote the store",
    Some(Test_Evaluator_Prelude.parse_and_evaluate("5")),
    ForeignStore.find(ref_of(model)),
  );
  let (_, effects) =
    runs_to("bind(new_splice((IntT, Some(\"3\"))), fun r -> pure(r))");
  check(
    int,
    "new_splice in a JS bind made one splice",
    1,
    List.length(
      List.filter(
        effects,
        ~f=
          fun
          | UserLivelitEval.NewSplice(_) => true
          | SetSplice(_) => false,
      ),
    ),
  );
  let (model, _) =
    runs_to(
      "Bind((foreign_new(1), fun r -> bind(foreign_set(r, 7), fun _ -> pure(r))))",
    );
  check(
    option(Test_Evaluator_Prelude.dhexp_typ),
    "a command's continuation answering a JS computation",
    Some(Test_Evaluator_Prelude.parse_and_evaluate("7")),
    ForeignStore.find(ref_of(model)),
  );
};

/* a failed run leaves the store's arrays and the foreign data as they were */
let failed_run_writes_nothing = () => {
  let (model, _) = runs_to("bind(foreign_new(1), fun r -> pure(r))");
  let id = ref_of(model);
  let value =
    Test_Evaluator_Prelude.parse_and_evaluate(
      "(init=bind(foreign_set(ForeignRef((\""
      ++ id
      ++ "\", 1)), 9), fun _ -> bind(get(cell(floats32(1), 5)), fun x -> pure(x))))",
    );
  check(
    bool,
    "the run fails",
    true,
    Result.is_error(UserLivelitEval.init_effects(value)),
  );
  check(
    option(Test_Evaluator_Prelude.dhexp_typ),
    "the foreign write was not applied",
    Some(Test_Evaluator_Prelude.parse_and_evaluate("1")),
    ForeignStore.find(id),
  );
};

let js_run_cases = [
  ("the livelit runner runs a JS computation", runner_runs_js),
  ("a JS bind runs UpdateCmd's commands", js_bind_over_commands),
  ("a failed JS run writes nothing", failed_run_writes_nothing),
];

let all_statics_cases =
  statics_cases @ not_module @ misplaced_binders @ js_statics_cases;

/* The fixture is a single let with a use as its entire body. */
let fixture = () => {
  let term = AtOnce.exp(def("^dbl(3)"));
  switch (term.term) {
  | Let(_, definition, body) => (
      term,
      definition,
      Language.Exp.rep_id(body),
    )
  | _ => fail("expected the fixture to bind a livelit")
  };
};

let tests = (
  "UserLivelits",
  List.map(["x", "2 + 3", "f(3)", "?"], ~f=model =>
    test_case(
      "a model cannot be " ++ model,
      `Quick,
      () => {
        let program =
          "let x = 5 in let f = fun n -> n in "
          ++ def("^dbl(" ++ model ++ ")");
        check(
          bool,
          "closed model required",
          true,
          List.exists(
            errors(program),
            ~f=
              String.is_suffix(
                ~suffix="Expected a closed model value for this livelit",
              ),
          ),
        );
      },
    )
  )
  @ [
    test_case("nested model data is closed all the way down", `Quick, () => {
      List.iter(
        [
          ("fun n -> n + 1", true),
          ("fun n -> n + x", false),
          ("Some((1, [2, 3]))", true),
          ("Some((1, [2, x]))", false),
          ("Some((1, [2, ?]))", false),
          ("Some((1, [2, f(3)]))", false),
        ],
        ~f=((src, expected)) =>
        check(
          bool,
          src,
          expected,
          Language.UserLivelit.model_value(AtOnce.exp(src)),
        )
      )
    }),
    test_case(
      "an invalid model does not run expand",
      `Quick,
      () => {
        open Language;
        let program = AtOnce.exp("let x = 5 in " ++ def("^dbl(x)"));
        let result =
          Test_Evaluator_Prelude.evaluate(
            Test_Evaluator_Prelude.elaborate(program),
          );
        check(
          bool,
          "no expansion value",
          false,
          ValueChecker.is_value(result),
        );
      },
    ),
    test_case(
      "a probe follows a use when only expand changes",
      `Quick,
      () => {
        open Language;
        open Test_Evaluator_Prelude;
        let (term, _, id) = fixture();
        let probes: probes = {
          all: false,
          own: [id],
        };
        let run = (~prev=IncrEval.empty, e) => {
          let (map, elab) = statics_with_probes(probes, e);
          let (result, state) =
            Evaluator.evaluate(
              ~prev,
              ~eval_info=eval_info_with_probes(probes, e, map),
              ~env=Builtins.env_init,
              elab,
            );
          let samples =
            Sample.Map.lookup(id, state.probes) |> Option.value(~default=[]);
          check(
            list(dhexp_typ),
            "sample at use",
            [result],
            List.map(samples, ~f=(s: Sample.t) => s.value),
          );
          (result, state.incr_eval);
        };
        let (first, prev) = run(term);
        check(dhexp_typ, "before", parse_exp("6"), first);
        let edited =
          Test_Evaluator_Incremental.replace_int_lit(~from=2, ~to_=4, term);
        let (fresh, _) = run(edited);
        check(dhexp_typ, "after", parse_exp("12"), fresh);
        check(
          dhexp_typ,
          "reused evaluation",
          fresh,
          fst(run(~prev, edited)),
        );
      },
    ),
    test_case(
      "an expansion keeps the use id and reads its definition",
      `Quick,
      () => {
        open Language;
        let (term, _, id) = fixture();
        let (m, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
        let use = Statics.Map.lookup_exp(id, m) |> Option.value_exn;
        check(
          bool,
          "id of use",
          true,
          Util.Id.equal(id, Exp.rep_id(use.elab_term)),
        );
        check(
          bool,
          "definition dependency",
          true,
          CoCtx.has_any(use.co_ctx, ["^dbl"]),
        );
      },
    ),
    test_case(
      "a definition compares across statics runs",
      `Quick,
      () => {
        open Language;
        let id = Util.Id.mk();
        let ctx = Builtins.ctx_init(Some(Int));
        let (_, definition, _) = fixture();
        let signature =
          Option.map(UserLivelit.signature(ctx, definition), ~f=s =>
            (s, definition)
          );
        let entry = () => UserLivelit.entry(ctx, ~name="dbl", ~id, signature);
        check(int, "same binding", 0, Poly.compare(entry(), entry()));
      },
    ),
  ]
  @ List.map(all_statics_cases, ~f=((name, program, expected)) =>
      test_case(name, `Quick, () =>
        check(list(string), program, expected, errors(program))
      )
    )
  @ List.map(evaluation_cases, ~f=((name, expected, program)) =>
      test_case(name, `Quick, () =>
        Test_Evaluator_Prelude.parse_and_evaluate_test(expected, program)
      )
    )
  @ List.map(js_run_cases, ~f=((name, run)) => test_case(name, `Quick, run)),
);
