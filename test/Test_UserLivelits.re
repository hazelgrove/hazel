open Alcotest;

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

let all_statics_cases = statics_cases @ not_module @ misplaced_binders;

/* The fixture is a single let with a use as its entire body. */
let fixture = (~source=def("^dbl(3)"), ()) => {
  let term = AtOnce.exp(source);
  switch (term.term) {
  | Let(_, definition, body) => (
      term,
      definition,
      Language.Exp.rep_id(body),
    )
  | _ => fail("expected the fixture to bind a livelit")
  };
};

let check_dependency = (id, map) => {
  open Language;
  let use = Statics.Map.lookup_exp(id, map) |> Option.value_exn;
  check(
    bool,
    "stable use id",
    true,
    Util.Id.equal(id, Exp.rep_id(use.elab_term)),
  );
  check(
    bool,
    "reads the definition",
    true,
    CoCtx.has_any(use.co_ctx, ["^dbl"]),
  );
};

let run_probe = (~prev=Language.IncrEval.empty, id, term) => {
  open Language;
  open Test_Evaluator_Prelude;
  let probes: probes = {
    all: false,
    own: [id],
  };

  let (map, elab) = statics_with_probes(probes, term);
  check_dependency(id, map);
  let (answer, state) =
    Evaluator.evaluate(
      ~prev,
      ~eval_info=eval_info_with_probes(probes, term, map),
      ~env=Builtins.env_init,
      elab,
    );
  let samples =
    Sample.Map.lookup(id, state.probes) |> Option.value(~default=[]);
  check(
    list(dhexp_typ),
    "sample at use",
    [answer],
    List.map(samples, ~f=(s: Sample.t) => s.value),
  );
  (answer, state.incr_eval);
};

/* Change only the definition. Disjoint ranges let replace_int_lit
   preserve every id and leave the use and init untouched. */
let edit_laws = {
  Language.(
    Test_Evaluator_Prelude.(
      QuickAndSlow.law(
        ~quick=12,
        ~count=80,
        "a defined use keeps its id, dependency and probe through edits to expand",
        QCheck.(quad(int_bound(20), int_bound(30), int_bound(30), bool)),
        ((offset, before, after, multiply)) => {
          let model = offset + 2;
          let op = multiply ? "*" : "+";
          let source =
            def(
              ~expand=
                Printf.sprintf(
                  "let expand = fun m -> m %s %d",
                  op,
                  100 + before,
                ),
              Printf.sprintf("^dbl(%d)", model),
            );
          let (term, _, id) = fixture(~source, ());
          let run = (~prev=IncrEval.empty, term, factor) => {
            let (answer, cache) = run_probe(~prev, id, term);
            let expected = multiply ? model * factor : model + factor;
            check(
              dhexp_typ,
              source,
              parse_exp(Int.to_string(expected)),
              answer,
            );
            (answer, cache);
          };
          let (_, initial) = run(term, 100 + before);
          check(bool, "nonempty cache", false, IncrEval.is_empty(initial));
          let edited =
            Test_Evaluator_Incremental.replace_int_lit(
              ~from=100 + before,
              ~to_=200 + after,
              term,
            );
          let (changed, cache) = run(~prev=initial, edited, 200 + after);
          check(
            dhexp_typ,
            "fresh and repaired",
            fst(run(edited, 200 + after)),
            changed,
          );
          let _ = run(~prev=cache, term, 100 + before);
          true;
        },
      )
    )
  );
};

let model_laws = {
  Language.(
    Test_Evaluator_Prelude.(
      QuickAndSlow.law(
        ~quick=12,
        ~count=60,
        "closed models ignore surrounding bindings and open models never expand",
        QCheck.(triple(int_bound(100), int_bound(100), int_bound(3))),
        ((value, binding, kind)) => {
          let literal = Int.to_string(value);
          let program = model =>
            def(
              Printf.sprintf(
                "let x = %d in let f = fun n -> n in ^dbl(%s)",
                binding,
                model,
              ),
            );
          let closed = program(literal);
          check(list(string), closed, [], errors(closed));
          let evaluate_source = src => evaluate(elaborate(AtOnce.exp(src)));
          check(
            dhexp_typ,
            "same result under a binding",
            evaluate_source(def("^dbl(" ++ literal ++ ")")),
            evaluate_source(closed),
          );
          let bad =
            switch (kind) {
            | 0 => "x"
            | 1 => "f(" ++ literal ++ ")"
            | 2 => literal ++ " + 1"
            | _ => "?"
            };
          let source = program(bad);
          check(
            bool,
            source,
            true,
            List.exists(
              errors(source),
              ~f=
                String.is_suffix(
                  ~suffix="Expected a closed model value for this livelit",
                ),
            ),
          );
          check(
            bool,
            "no invalid expansion",
            false,
            ValueChecker.is_value(evaluate_source(source)),
          );
          true;
        },
      )
    )
  );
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
        let run = (~prev=IncrEval.empty, term) => run_probe(~prev, id, term);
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
        check_dependency(id, m);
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
  @ [
    test_case(
      "Model refers to the definition's own module",
      `Quick,
      () => {
        let types = "module N = { type T = Int }; type Model = N.T; type Action = Int; type Expansion = Int;";
        let local = def(~types);
        let bad =
          def(~types, ~expand="let expand = fun m -> m ++ m", "^dbl(3)");
        check(bool, bad, false, List.is_empty(errors(bad)));
        List.iter(
          ["", "module N = { type T = String } in "],
          ~f=prefix => {
            let valid = prefix ++ local("^dbl(3)");
            check(list(string), valid, [], errors(valid));
            let invalid = prefix ++ local({|^dbl("x")|});
            check(bool, invalid, false, List.is_empty(errors(invalid)));
          },
        );
      },
    ),
  ]
  @ [
    test_case(
      "navigation and highlights use the nearest livelit definition",
      `Quick,
      () => {
        open Language;
        open Haz3lcore;
        let z =
          PersistentZipper.parse_text(
            ~source="livelit test",
            ~root=Exp,
            shadowing,
          )
          |> Option.value_exn;
        let syntax = CachedSyntax.init(z);
        let term = MakeTerm.go(syntax.segment).term;
        let (outer, inner, name) =
          switch (term.term) {
          | Let(p, _, { term: Let(q, _, { term: Ap(_, fn, _), _ }), _ }) => (
              Pat.rep_id(p),
              Pat.rep_id(q),
              Exp.rep_id(fn),
            )
          /* Only two nested lets and a call give this fixture both
             competing binder ids and the callee id to navigate from. */
          | _ => fail("expected two definitions and a use")
          };
        let map = Test_Statics_Prelude.statics(term);
        let info = Statics.Map.lookup(name, map) |> Option.value_exn;
        let entry =
          Ctx.lookup_livelit(Info.ctx_of(info), "dbl") |> Option.value_exn;
        check(
          bool,
          "inspector row",
          true,
          Id.equal(inner, Ctx.get_id(LivelitEntry(entry))),
        );
        check(
          bool,
          "go to definition",
          true,
          Option.equal(Id.equal, Some(inner), Info.get_binding_site(info)),
        );
        let at_use = Move.jump_to_tile(z, name) |> Option.value_exn;
        let landed =
          Move.go(
            ~statics=map,
            ~problem_ids=Sequence.empty,
            ~col_target=0,
            ~measured=syntax.measured,
            ~refractor_rows=Id.Map.empty,
            Goal(BindingSiteOfIndicatedVar),
            at_use,
          )
          |> Option.bind(~f=z => Indicated.ci_of(z, map))
          |> Option.map(~f=Info.id_of);
        check(
          option(testable(Id.pp, Id.equal)),
          "caret lands on inner binder",
          Some(inner),
          landed,
        );
        let ids = Statics.Map.var_highlight_ids(map, info);
        let highlighted = id => List.mem(ids, id, ~equal=Id.equal);
        check(bool, "binder highlighted", true, highlighted(inner));
        check(bool, "use highlighted", true, highlighted(name));
        check(bool, "outer binder hidden", false, highlighted(outer));
      },
    ),
    test_case(
      "built-in and unknown livelits have no source binder", `Quick, () => {
      Language.(
        List.iter(
          ["^slider(50)", "^absent(1)"],
          ~f=src => {
            let term = AtOnce.exp(src);
            let map = Test_Statics_Prelude.statics(term);
            let name =
              switch (term.term) {
              | Ap(_, fn, _) => Exp.rep_id(fn)
              /* Both examples must be calls. Navigation starts at the
                 callee tile, whose id differs from the application id. */
              | _ => fail(src)
              };
            let info = Statics.Map.lookup(name, map) |> Option.value_exn;
            check(
              bool,
              src,
              true,
              Option.is_none(Info.get_binding_site(info)),
            );
          },
        )
      )
    }),
  ]
  @ edit_laws
  @ model_laws
  @ List.map(all_statics_cases, ~f=((name, program, expected)) =>
      test_case(name, `Quick, () =>
        check(list(string), program, expected, errors(program))
      )
    )
  @ List.map(evaluation_cases, ~f=((name, expected, program)) =>
      test_case(name, `Quick, () =>
        Test_Evaluator_Prelude.parse_and_evaluate_test(expected, program)
      )
    ),
);
