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
  (
    "a model is code in the client's scope",
    "10",
    "let x = 5 in " ++ def("^dbl(x)"),
  ),
  ("a use of an inner definition is its expansion", "\"a!\"", shadowing),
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

/* Statics remembers its answers by the ctx too, comparing it: one that holds a
   defined livelit must be comparable with the one an edit elsewhere in the
   program makes, as when a type projector types a sample (DynamicTypInfer). */
let statics_after_an_edit = () => {
  open Language;
  let program = Test_Statics_Prelude.parse_exp(def("^dbl(3)"));
  let edited =
    IdTagged.FreshGrammar.Exp.(tuple([string("an edit"), program]));
  let use =
    switch (program.term) {
    | Let(_, _, use) => use
    /* def makes a let: any other form fails the test. */
    | _ => fail("not a let")
    };
  let value = IdTagged.FreshGrammar.Exp.int(7);
  let errors_in_ctx_of_use = whole =>
    Statics.Map.ctx_of(
      Exp.rep_id(use),
      Test_Statics_Prelude.statics_unchecked(whole),
    )
    |> Option.value_exn
    |> Statics.mk(CoreSettings.on, _, value)
    |> fst
    |> Test_Statics_Prelude.errors
    |> List.length;
  check(int, "errors before", 0, errors_in_ctx_of_use(program));
  check(int, "errors after", 0, errors_in_ctx_of_use(edited));
};

/* Typing a space after a built-in livelit's name draws its use, but in a
   pattern the name is a binder, which may shadow the builtin. */
let typed_space = [
  ("a use", "let x = ^slider¦ in x", "let x = ^^livelit(^slider(50)) in x"),
  ("a binder", "let ^slider¦ = 1 in 2", "let ^slider  = 1 in 2"),
];

/* The definition a use, and the livelit in the ctx, lead to. */
let definition_of_a_use = () => {
  open Language;
  let program = Test_Statics_Prelude.parse_exp(def("^dbl(3)"));
  let m = Test_Statics_Prelude.statics(program);
  switch (program.term) {
  | Let(binder, _, { term: Ap(_, name, _), _ }) =>
    let info = Option.value_exn(Statics.Map.lookup(Exp.rep_id(name), m));
    let binder_id = Some(Id.to_string(Pat.rep_id(binder)));
    check(
      option(string),
      "from the use",
      binder_id,
      Option.map(Info.get_binding_site(info), ~f=Id.to_string),
    );
    check(
      option(string),
      "from the ctx",
      binder_id,
      Ctx.lookup_livelit(Info.ctx_of(info), "dbl")
      |> Option.map(~f=livelit =>
           Id.to_string(Ctx.get_id(LivelitEntry(livelit)))
         ),
    );
  /* def makes a let of a use: any other form fails the test. */
  | _ => fail("not a let of a use")
  };
};

let all_statics_cases = statics_cases @ not_module @ misplaced_binders;

let tests = (
  "UserLivelits",
  List.map(all_statics_cases, ~f=((name, program, expected)) =>
    test_case(name, `Quick, () =>
      check(list(string), program, expected, errors(program))
    )
  )
  @ List.map(evaluation_cases, ~f=((name, expected, program)) =>
      test_case(name, `Quick, () =>
        Test_Evaluator_Prelude.parse_and_evaluate_test(expected, program)
      )
    )
  @ [
    test_case(
      "a use's ctx, compared with the one an edit elsewhere makes",
      `Quick,
      statics_after_an_edit,
    ),
    test_case(
      "a use and its ctx lead to the definition",
      `Quick,
      definition_of_a_use,
    ),
  ]
  @ List.map(typed_space, ~f=((name, init, goal)) =>
      test_case("a space typed after " ++ name, `Quick, () =>
        check(
          string,
          init,
          goal,
          Test_Editing.perform(
            Test_Editing.parse_with_caret(init),
            [Haz3lcore.Action.Insert(" ")],
          )
          |> Haz3lcore.Printer.of_zipper,
        )
      )
    ),
);
