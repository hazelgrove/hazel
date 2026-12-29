open Alcotest;
open Test_Evaluator_Prelude;

/* Module dynamics: a module evaluates item by item to a module value, whose
   items are its exported bindings. Expected values are written as module
   literals; an evaluated binding compares equal to `let x = v`. */

/* Test empty module evaluates to the empty module */
let test_empty_module =
  test_case("Empty module evaluates to the empty module", `Quick, () => {
    parse_and_evaluate_test("{}", {|{}|})
  });

/* Test single binding module */
let test_single_binding =
  test_case("Single binding module", `Quick, () => {
    parse_and_evaluate_test("{ let x = 1 }", {|{ let x = 1 }|})
  });

/* Test multiple bindings module */
let test_multiple_bindings =
  test_case("Multiple bindings module", `Quick, () => {
    parse_and_evaluate_test(
      {|{ let x = 1; let y = "hello" }|},
      {|{ let x = 1; let y = "hello" }|},
    )
  });

/* Test shadowing - only last value exported */
let test_shadowing =
  test_case("Shadowed binding exports last value", `Quick, () => {
    parse_and_evaluate_test(
      {|{ let x = "hello" }|},
      {|{ let x = 1; let x = "hello" }|},
    )
  });

let test_shadowing_keeps_last_position =
  test_case(
    "Shadowed binding is exported at the position of its last definition",
    `Quick,
    () => {
    parse_and_evaluate_test(
      {|{ let y = 2; let x = 3 }|},
      {|{ let x = 1; let y = 2; let x = 3 }|},
    )
  });

/* Test accessing module binding via dot */
let test_module_access =
  test_case("Access module binding", `Quick, () => {
    parse_and_evaluate_test("1", {|{ let x = 1 }.x|})
  });

let test_bound_module_member_access =
  test_case("Member access on a bound module", `Quick, () => {
    parse_and_evaluate_test(
      "3",
      {|let point = { let x = 1; let y = 2 } in point.x + point.y|},
    )
  });

/* Test bare expression side effect */
let test_bare_expression =
  test_case("Bare expression evaluated and dropped", `Quick, () => {
    parse_and_evaluate_test("{ let x = 2 }", {|{ 1 + 1; let x = 2 }|})
  });

/* A value binder may still bind any value, and what it is to match
   stays undecided, as at a `let`. An unnamed type is inert. */
let test_hole_binder =
  test_case(
    "A module waits at a hole binder",
    `Quick,
    () => {
      List.iter(
        ~f=
          ((expected, program)) =>
            parse_and_evaluate_test(expected, program),
        [
          ("{ let x = 1; let ? = 2 }", "{ let x = 1; let ? = 1 + 1 }"),
          ("{ let (x, ?) = (1, 2) }", "{ let (x, ?) = (1, 1 + 1) }"),
          (
            "{ let x = 1; let ? = { let z = 2 }; let y = 1 + 1 }",
            "{ let x = 1; module ? = { let z = 1 + 1 }; let y = 1 + 1 }",
          ),
          ("1", "({ let x = 1; type (?) = Int } : ?).x"),
          ("1", "({ let x = 1; type ?(a) = Int } : ?).x"),
          ("1", "{ let x = 1; let ? = 2 }.x"),
        ],
      );
      /* An unfinished function shorthand `let ?(x) = 1` may still bind any
         name, so projecting an earlier member through `?` must wait; a named
         shorthand `let f(?) = 1` already binds `f` and must not wait. */
      check(
        bool,
        "({ let y = 2; let ?(x) = 1 } : ?).y waits",
        false,
        Language.DHExp.fast_equal(
          parse_exp("2"),
          parse_and_evaluate("({ let y = 2; let ?(x) = 1 } : ?).y"),
        ),
      );
      parse_and_evaluate_test("2", "({ let y = 2; let f(?) = 1 } : ?).y");
    },
  );

/* Test module with function binding */
let test_module_with_function =
  test_case("Module with function binding", `Quick, () => {
    parse_and_evaluate_test(
      "11",
      {|{ let f = fun x -> x + 1; let result = f(10) }.result|},
    )
  });

let test_module_with_shorthand_function =
  test_case("Module with a function shorthand member", `Quick, () => {
    parse_and_evaluate_test(
      "11",
      {|{ let f(x) = x + 1; let result = f(10) }.result|},
    )
  });

let test_module_shorthand_under_signature =
  test_case("Function shorthand member under a signature", `Quick, () => {
    parse_and_evaluate_test(
      "11",
      {|module M : { let f : Int -> Int } = { let f(x) = x + 1 } in M.f(10)|},
    )
  });

/* Test module bindings can refer to earlier bindings */
let test_sequential_bindings =
  test_case("Sequential bindings can refer to earlier ones", `Quick, () => {
    parse_and_evaluate_test(
      "{ let x = 1; let y = 2 }",
      {|{ let x = 1; let y = x + 1 }|},
    )
  });

/* Manifest types remain visible while their value members evaluate. */
let test_type_alias =
  test_case("Type alias in module is retained at runtime", `Quick, () => {
    parse_and_evaluate_test(
      "{ type T = Int; let x = 42 }",
      {|{ type T = Int; let x = 42 : T }|},
    )
  });

let test_type_member_proof_of_substituted =
  test_case(
    "A proof_of inside a module's type member is substituted when stepping",
    `Quick,
    () => {
    List.iter(
      [
        (
          "{ type P = proof_of ({ let f = fun x' -> x' + 1; let y = 99 }.y) == 99 end }",
          "let x = 99 in { type P = proof_of ({ let f(x) = x + 1; let y = x }.y) == 99 end }",
        ),
        (
          "{ type P = proof_of (module a = { let x = 1 } in a.x) == 1 end }",
          "let a = 99 in { type P = proof_of (module a = { let x = 1 } in a.x) == 1 end }",
        ),
        (
          "{ type P = proof_of (module a : { let x : Int } = { let x = 1 } in a.x) == 1 end }",
          "let a = 1 in { type P = proof_of (module a : { let x : Int } = { let x = a } in a.x) == 1 end }",
        ),
        (
          "{ type P = proof_of 1 == 1 end; let x = 1 }",
          {|let mk = fun n -> { type P = proof_of n == 1 end; let x = n } in mk(1)|},
        ),
        (
          "{ let x = 1; type P = proof_of 1 == 1 end }",
          {|{ let x = 1; type P = proof_of x == 1 end }|},
        ),
      ],
      ~f=((expected, src)) => {
        check(dhexp_typ, src, parse_exp(expected), parse_and_evaluate(src));
        switch (full_small_step_reduction(elaborate(parse_exp(src)))) {
        | LimitedCompleted((result, _)) =>
          check(dhexp_typ, src, parse_exp(expected), result)
        | StepLimitExceeded => Alcotest.fail("step limit exceeded")
        };
      },
    )
  });

let test_pattern_binding =
  test_case("Pattern binding exports each variable", `Quick, () => {
    parse_and_evaluate_test(
      "{ let a = 1; let b = 2 }",
      {|{ let (a, b) = (1, 2) }|},
    )
  });

let test_function_member_applied =
  test_case("Function member applied", `Quick, () => {
    parse_and_evaluate_test("2", {|{ let f = fun x -> x + 1 }.f(1)|})
  });

/* ===== MODULE KEYWORD TESTS ===== */

/* Test module keyword with lowercase name in exp context */
let test_module_keyword_lowercase =
  test_case("Module keyword with lowercase name", `Quick, () => {
    parse_and_evaluate_test("1", {|module m = { let x = 1 } in m.x|})
  });

/* Test module keyword with capitalized name in exp context */
let test_module_keyword_capitalized =
  test_case("Module keyword with capitalized name", `Quick, () => {
    parse_and_evaluate_test(
      "3",
      {|module M = { let x = 1; let y = 2 } in M.x + M.y|},
    )
  });

/* Test module keyword inside module body */
let test_module_keyword_in_mod =
  test_case("Module keyword inside module body", `Quick, () => {
    parse_and_evaluate_test(
      "42",
      {|{ module Inner = { let z = 42 }; let r = Inner.z }.r|},
    )
  });

/* Test nested module keyword with capitalized inner name */
let test_nested_module_keyword =
  test_case("Nested module keyword", `Quick, () => {
    parse_and_evaluate_test(
      "10",
      {|module Outer = { module Inner = { let x = 10 } } in Outer.Inner.x|},
    )
  });

let test_module_keyword_annotated =
  test_case("Module keyword with multi-member sig annotation", `Quick, () => {
    parse_and_evaluate_test(
      "3",
      {|module M : { let x : Int; let y : Int } = { let x = 1; let y = 2 } in M.x + M.y|},
    )
  });

/* Test module keyword with sig annotation */
let test_module_keyword_sig_annotated =
  test_case("Module keyword with sig annotation", `Quick, () => {
    parse_and_evaluate_test(
      "42",
      {|module M : { let x : Int } = { let x = 42 } in M.x|},
    )
  });

let test_module_in_sig =
  test_case("Module in a signature", `Quick, () => {
    parse_and_evaluate_test(
      "42",
      {|module M : { module N : { let x : Int } } = { module N = { let x = 42 } } in M.N.x|},
    )
  });

/* Its one value is `x`, not a tuple to be labeled `x`. */
let test_module_of_one_value =
  test_case(
    "Module of one value, bound with its signature",
    `Quick,
    () => {
      parse_and_evaluate_test(
        "42",
        {|let m : { let x : Int } = { let x = 42 } in m.x|},
      );
      parse_and_evaluate_test(
        "42",
        {|let m : { let n : { let x : Int }; let y : Int } = { let n = { let x = 42 }; let y = 1 } in m.n.x|},
      );
      parse_and_evaluate_test(
        "42",
        {|let m = { let x = 42 } in let n : { let x : Int } = m in n.x|},
      );
      parse_and_evaluate_test(
        "42",
        {|let n : { let x : Int } = if true then { let x = 42 } else { let x = 0 } in n.x|},
      );
      parse_and_evaluate_test(
        "1",
        {|let x : (a={ let y : Int }) = (a={ let y = 1 }) in x.a.y|},
      );
      parse_and_evaluate_test(
        "1",
        {|let x : (a={ let y : Int }, b=Int) = ({ let y = 1 }, 2) in x.a.y|},
      );
      parse_and_evaluate_test(
        "(m={ let x = 1 })",
        {|(({ let x = 1 } : ?) : (m = { let x : Int }))|},
      );
      parse_and_evaluate_test(
        "1",
        {|let f = fun (m = x : { let a : Int }) -> x.a in let g : ? = f in g({ let a = 1 })|},
      );
    },
  );

let test_sig_type_member_retained =
  test_case("Signature type members do not block value projection", `Quick, () => {
    parse_and_evaluate_test(
      "1",
      {|let m : { type T = Int; let x : T } = { type T = Int; let x = 1 } in m.x|},
    )
  });

/* Sealing at runtime keeps only the signature's members */
let test_sealing_drops_extras =
  test_case("Sealing drops members absent from the signature", `Quick, () => {
    parse_and_evaluate_test(
      "{ let x = 1 }",
      {|module M : { let x : Int } = { let x = 1; let y = 2 } in M|},
    )
  });

let test_sealing_keeps_extras_under_a_signature_hole =
  test_case(
    "Sealing keeps the members a hole item in the signature could declare",
    `Quick,
    () =>
    parse_and_evaluate_test(
      "{ let x = 1; let y = 2 }",
      {|module M : { let x : Int; ? } = { let x = 1; let y = 2 } in M|},
    )
  );

let test_signature_hole_member_projected =
  test_case(
    "A member a hole item in the signature could declare is projected",
    `Quick,
    () =>
    parse_and_evaluate_test(
      "2",
      {|let m : { let x : Int; ? } = { let x = 1; let y = 2 } in m.y|},
    )
  );

/* Sealing applies to sub-modules declared in the signature */
let test_sealing_nested =
  test_case("Sealing applies to a sub-module member", `Quick, () => {
    parse_and_evaluate_test(
      "{ let x = 1 }",
      {|module M : { module Inner : { let x : Int } } = { module Inner = { let x = 1; let y = 2 } } in M.Inner|},
    )
  });

let test_pattern_binding_sealed =
  test_case(
    "A destructured definition checked against a signature evaluates",
    `Quick,
    () => {
    parse_and_evaluate_test(
      "{ let a = 1; let b = 2 }",
      {|module M : { let a : Int; let b : Int } = { let (a, b) = (1, 2) } in M|},
    )
  });

let test_sealing_hole_item =
  test_case(
    "Sealing a module with a hole item makes its missing members holes of their types",
    `Quick,
    () => {
    parse_and_evaluate_test(
      "(1, (? : Int))",
      {|module M : { let x : Int; let y : Int } = { let x = 1; ? } in (M.x, M.y)|},
    )
  });

/* The number of nodes statics marks in the value [program] evaluates to. */
let value_errors = (program: string): int =>
  Language.Statics.mk(
    Language.CoreSettings.on,
    Language.Builtins.ctx_init(Some(Int)),
    parse_and_evaluate(program),
  )
  |> fst
  |> Language.Statics.Map.error_ids
  |> List.length;

let sealing_shadowed_type_program = {|({ type B = Int; let f = fun (y : B) -> y; type B = Bool } : { type B = Bool; let f : Int -> Int })|};

/* `f`'s annotation names the first `B`, Int. Sealing drops that item and
   puts the member `B = Bool` ahead of `f`, so the mention must not stay a
   `B` the member would capture. */
let test_sealing_keeps_shadowed_type_mention =
  test_case(
    "Sealing keeps a value's mention of a type the module redefines",
    `Quick,
    () =>
    check(
      int,
      "errors in the sealed value",
      0,
      value_errors(sealing_shadowed_type_program),
    )
  );

/* Sealing puts a dropped type item's definition into the mentions that
   named it, and no others (2493/F22): not a sub-module's own type of the
   same name, nor a value bound outside the module. */
let sealing_leaves_type_mentions_it_did_not_drop = (name, program) =>
  test_case(name, `Quick, () =>
    check(int, "errors in the sealed value", 0, value_errors(program))
  );

let test_sealing_leaves_sub_module_types =
  sealing_leaves_type_mentions_it_did_not_drop(
    "Sealing leaves a sub-module's own type of a dropped type's name",
    {|let n = { type B = Bool; let g = fun (y : B) -> y } in ({ type B = Int; module N = n; type B = String } : { module N : { type B = Bool; let g : Bool -> Bool }; type B = String })|},
  );

let test_sealing_leaves_sub_module_types_under_a_hole =
  sealing_leaves_type_mentions_it_did_not_drop(
    "Sealing with a hole signature leaves a sub-module's own type",
    {|let n = { type B = Bool; let g = fun (y : B) -> y } in ({ type B = Int; module N = n; type B = String } : { type B = String; ? })|},
  );

let test_sealing_leaves_outside_values =
  sealing_leaves_type_mentions_it_did_not_drop(
    "Sealing leaves a value bound outside the module",
    {|type B = Bool in let fn = fun (y : B) -> y in ({ type B = Int; let f = fn; type B = String } : { type B = String; let f : Bool -> Bool })|},
  );

/* The annotation `f` prints with in [printed], the sealed result of
   [sealing_shadowed_type_program]: what follows the last `:` before the
   arrow. */
let printed_annotation_of_f = (printed: string): string =>
  String.prefix(printed, String.substr_index_exn(printed, ~pattern=" -> "))
  |> String.rsplit2_exn(~on=':')
  |> snd;

/* `f`'s annotation is the module's first `B`, a local alias for Int that
   the signature does not expose. With ascriptions shown, the evaluator's
   and the stepper's results print it as `Int`, or at least as a `B` apart
   from the member `B = Bool` printed before it. */
let test_sealed_value_prints_shadowed_type_apart_from_member =
  test_case(
    "A sealed value prints a mention of a type the module redefines apart from the member",
    `Quick,
    () => {
      let stepped =
        switch (
          full_small_step_reduction(
            elaborate(parse_exp(sealing_shadowed_type_program)),
          )
        ) {
        | LimitedCompleted((result, _)) => result
        | StepLimitExceeded => Alcotest.fail("step limit exceeded")
        };
      List.iter(
        ~f=
          ((by, value)) => {
            let printed = printed_with_ascriptions(value);
            check(
              bool,
              by
              ++ " prints f's annotation apart from the member B: "
              ++ printed,
              false,
              String.equal(printed_annotation_of_f(printed), "B"),
            );
          },
        [
          ("evaluator", parse_and_evaluate(sealing_shadowed_type_program)),
          ("stepper", stepped),
        ],
      );
    },
  );

/* A dropped alias defined by another dropped alias is replaced by what
   that one means. */
let test_sealing_inlines_chained_local_aliases =
  test_case(
    "Sealing replaces a chain of local aliases by what they mean", `Quick, () =>
    check(
      string,
      "f's annotation",
      "Int",
      printed_annotation_of_f(
        printed_with_ascriptions(
          parse_and_evaluate(
            {|({ type A = Int; type B = A; let f = fun (y : B) -> y } : { let f : Int -> Int })|},
          ),
        ),
      ),
    )
  );

/* Types are written out before the program runs, so a value names none of its
   module's, whether the signature exposes it or not. */
let test_sealing_writes_out_exposed_type =
  test_case(
    "A sealed value's types are written out, exposed or not", `Quick, () =>
    check(
      string,
      "f's annotation",
      "Int",
      printed_annotation_of_f(
        printed_with_ascriptions(
          parse_and_evaluate(
            {|({ type T = Int; let f = fun (y : T) -> y } : { type T = Int; let f : T -> T })|},
          ),
        ),
      ),
    )
  );

/* With a hole item, sealing keeps the module's undeclared type members,
   but only members: the last item of each name. The shadowed `C` is
   dropped like any other, so `f`'s mention of it becomes Int rather than
   the kept `C = Bool` placed ahead of it. */
let test_sealing_with_hole_item_keeps_only_last_type_of_a_name =
  test_case(
    "Sealing with a hole item keeps only the last type item of a name",
    `Quick,
    () =>
    check(
      string,
      "sealed module",
      "{ type C = Bool; let f = fun (y:Int):Int:Int -> y:Int }",
      printed_with_ascriptions(
        parse_and_evaluate(
          {|({ type C = Int; let f = fun (y : C) -> y; type C = Bool } : { let f : Int -> Int; ? })|},
        ),
      ),
    )
  );

/* Errors in a sealed value as it prints: the printout names a type by its
   written name alone, so a mention the printed member would capture shows
   up as a type error when the printout is read back. */
let printed_value_errors = (program: string): int =>
  Language.Statics.mk(
    Language.CoreSettings.on,
    Language.Builtins.ctx_init(Some(Int)),
    parse_exp(printed_with_ascriptions(parse_and_evaluate(program))),
  )
  |> fst
  |> Language.Statics.Map.error_ids
  |> List.length;

/* Values mentioning a type named like a member the sealed module keeps:
   the mention must not read as that member once it prints. */
let test_sealed_value_reads_back_without_capture =
  test_case(
    "A sealed value's type mentions read back as the types they meant",
    `Quick,
    () =>
    List.iter(
      ~f=
        ((what, program)) =>
          check(int, what, 0, printed_value_errors(program)),
      [
        (
          "a module beside a type with the same name",
          {|fun (q:{ type M = Int; module M:{ type T = Bool }; let y:M.T }) -> q.y|},
        ),
        (
          "the path goes through the module even in an inner signature",
          {|fun (q:{ type M = Int; module M:{ type T = Bool }; module N:{let y:M.T} }) -> q.N.y|},
        ),
        (
          "two dropped items of the member's name",
          {|({ type B = String; type B = Int; let f = fun (y : B) -> y; type B = Bool } : { type B = Bool; let f : Int -> Int })|},
        ),
        (
          "a dropped item shadowing an outer alias",
          {|type B = String in ({ type B = Int; let f = fun (y : B) -> y; type B = Bool } : { type B = Bool; let f : Int -> Int })|},
        ),
        (
          "a value aliasing an earlier one",
          {|({ type B = Int; let g = fun (z : B) -> z; type B = Bool; let f = g } : { type B = Bool; let g : Int -> Int; let f : Int -> Int })|},
        ),
        (
          "an earlier item's value under a later dropped item",
          {|({ type B = Int; let g = fun (z : B) -> z; type B = Bool; let f = g; type B = String } : { type B = String; let g : Int -> Int; let f : Int -> Int })|},
        ),
        (
          "an outer alias in a value defined outside the module",
          {|type B = String in let g = fun (z : B) -> z in ({ type B = Int; let f = g; type B = Bool } : { type B = Bool; let f : String -> String })|},
        ),
        (
          "a dropped type in a closure's environment",
          {|({ type B = Int; let g = fun (y : B) -> y; let f = fun (x : Int) -> (let h = g in h)(x); type B = Bool } : { type B = Bool; let g : Int -> Int; let f : Int -> Int })|},
        ),
        (
          "an outer alias named like a kept member",
          {|type B = Bool in ({ let f = fun (y : B) -> y; type B = Int } : { type B = Int; let f : Bool -> Bool })|},
        ),
      ],
    )
  );

let test_member_rebound_after_stuck_item =
  test_case("A member rebound after a stuck item stays stuck", `Quick, () => {
    parse_and_evaluate_test(
      {|{ let x = 1; let (a, b) = ?; let x = 2 }.x|},
      {|{ let x = 1; let (a, b) = ?; let x = 2 }.x|},
    )
  });

let test_member_before_stuck_item =
  test_case(
    "A member no item from the stuck one on rebinds is read from a stuck module",
    `Quick,
    () => {
    parse_and_evaluate_test(
      "1",
      {|{ let x = 1; let (a, b) = ?; let y = 3 }.x|},
    )
  });

let test_hole_item_stays =
  test_case(
    "A hole item stays in the module, as a member still to be written",
    `Quick,
    () =>
    List.iter(
      [
        ("{ ?; let x = 2 }", {|{ let x = 1; ?; let x = 2 }|}),
        ("2", {|{ let x = 1; ?; let x = 2 }.x|}),
        ("({ let x = 1; ? }, 1)", {|let m = { let x = 1; ? } in (m, m.x)|}),
      ],
      ~f=((value, program)) =>
      parse_and_evaluate_test(value, program)
    )
  );

/* What the program evaluates to, and what it steps to, each as printed. */
let check_results = (~expected: string, program: string) => {
  let exp = elaborate(parse_exp(program));
  check(
    string,
    program ++ ", evaluated",
    expected,
    printed_with_ascriptions(evaluate(exp)),
  );
  switch (full_small_step_reduction(exp)) {
  | LimitedCompleted((result, _)) =>
    check(
      string,
      program ++ ", stepped",
      expected,
      printed_with_ascriptions(result),
    )
  | StepLimitExceeded => fail("step limit exceeded")
  };
};

let test_quoted_alias =
  test_case(
    "Expanding a type keeps the binding of the value it quotes",
    `Quick,
    () => {
      List.iter(
        [
          "fun (x:Bool) -> ",
          "fun (z:Bool) -> let x=z in ",
          "fun (x:Bool) -> let x'=false in ",
        ],
        ~f=body => {
          let before =
            "let f=fun (x:Bool) -> type S={type P=proof_of x end} in "
            ++ body
            ++ "({type T=S}:?) in f(true)(true)==";
          check_results(~expected="true", before ++ "f(true)(false)");
          check_results(
            ~expected=
              "{ type T = { type P = proof_of true end } } == { type T = { type P = proof_of false end } }",
            before ++ "f(false)(true)",
          );
        },
      );
      check_results(
        ~expected="(false, true, { type P = proof_of true end })",
        "let x=true in type S=proof_of x end in let z=x in let x=false in let p=({type P=S}:?) in (x,z,p)",
      );
      check_results(
        ~expected="(true, { type P = proof_of true end })",
        "let f={let x=true;let y=type S=proof_of x end in fun (x:Bool) -> ({type P=S}:?)} in (f.x,f.y(false))",
      );
      check_results(
        ~expected=
          "module A = { let x = true } in { type P = proof_of A.x end }",
        "module A={let x=true} in module B=A in type S=proof_of B.x end in module B={let x=false} in ({type P=S}:?)",
      );
    },
  );

let test_manifest_holes =
  test_case(
    "A cast can rely on one signature hole shared by both types",
    `Quick,
    () => {
      /* A filling can quote the parameter of f. The two copies of
         its signature agree only under the same substitution. */
      let f = "let f=fun (x:Bool) -> type S={?} in (({type T=S;let y=1}:?),";
      let k = "fun (v:?) -> (v:{type T=S;let y:Int}).y) in ";
      check_results(
        ~expected=
          "({ type T = { ? }; let y = 1 }:{ type T = { ? }; let y:Int }).y",
        f ++ k ++ "let (v,_)=f(true) in let (_,k)=f(false) in k(v)",
      );
      check_results(
        ~expected="1",
        f ++ k ++ "let (v,_)=f(true) in let (_,k)=f(true) in k(v)",
      );
      check_results(
        ~expected="1",
        f ++ "fun x -> " ++ k ++ "let (v,k)=f(true) in k(false)(v)",
      );
      let project = (a, b) =>
        "(({ type T="
        ++ a
        ++ "; let x=1 }:?):{ type T="
        ++ b
        ++ "; let x:Int }).x";
      List.iter(
        [
          "{ ? }",
          "{ let a:Int; ? }",
          "[{ ? }]",
          "{ let ?:Int }",
          "{ type ? = Int }",
          "{ module ?:{ let n:Int } }",
        ],
        ~f=ty => {
          let a = "type A=" ++ ty ++ " in ";
          let b = "type B=" ++ ty ++ " in ";
          let waits =
            "({ type T = "
            ++ ty
            ++ "; let x = 1 }:{ type T = "
            ++ ty
            ++ "; let x:Int }).x";
          check_results(~expected=waits, project(ty, ty));
          check_results(~expected="1", a ++ project("A", "A"));
          check_results(~expected=waits, a ++ b ++ project("A", "B"));
          check_results(
            ~expected="1",
            a ++ "type B=A in " ++ project("A", "B"),
          );
        },
      );
      List.iter(
        ["?", "let ?:a", "type ? = a", "module ?:{ let x:a }"],
        ~f=item => {
          let sig_ = ty =>
            "{ "
            ++ String.substr_replace_all(item, ~pattern="a", ~with_=ty)
            ++ " }";
          let bind = "type S(a)=" ++ sig_("a") ++ " in ";
          check_results(~expected="1", bind ++ project("S(Int)", "S(Int)"));
          check_results(
            ~expected=
              "({ type T = "
              ++ sig_("Int")
              ++ "; let x = 1 }:{ type T = "
              ++ sig_("Bool")
              ++ "; let x:Int }).x",
            bind ++ project("S(Int)", "S(Bool)"),
          );
        },
      );
      /* A filling sees the arguments in scope at the hole itself.
         Neither a later application nor a hidden parameter adds one. */
      List.iter(
        [
          "type A={?} in type S(a)=A in ",
          "type S(a)={type a=Bool; ?} in ",
          "type S(a)={let ?:Int} in ",
          "type F(a)={?} in type S(b)=F(Int) in ",
        ],
        ~f=scope =>
        check_results(~expected="1", scope ++ project("S(Int)", "S(Bool)"))
      );
      let waits = "({ type T = { ? }; let x = 1 }:{ type T = { ? }; let x:Int }).x";
      List.iter(
        [
          "type S=abs a -> {?} in ",
          "type F(a)={?} in type S(b)=F([b]) in ",
          "type F(a,b)={?} in type S(c)=F(Int,c) in ",
          "module M={type F(a)={?}} in type S(b)=M.F(b) in ",
        ],
        ~f=scope => {
          check_results(
            ~expected=waits,
            scope ++ project("S(Int)", "S(Bool)"),
          );
          /* A whole item can be filled by a proposition. Its two
             annotations must agree even where the arguments meet. */
          check_results(
            ~expected=waits,
            scope ++ project("S([Int])", "S([?])"),
          );
          check_results(
            ~expected="1",
            scope ++ "type I=Int in " ++ project("S(Int)", "S(I)"),
          );
        },
      );
      check_results(
        ~expected="1",
        project("{ let a:Int }", "{ let a:Int }"),
      );
      check_results(
        ~expected=
          "({ type T = { let a:Int }; let x = 1 }:{ type T = { let b:Int }; let x:Int }).x",
        project("{ let a:Int }", "{ let b:Int }"),
      );
    },
  );

/* A module cast through `?` to a signature that it does not have is stuck, as a
   labeled tuple is at a type of other labels. */
let test_casts_through_unknown =
  test_case(
    "A module cast through ? waits where it does not fit its signature",
    `Quick,
    () =>
    List.iter(
      [
        /* As this does. */
        ("(x=1):(x=Int, y=Int)", {|(((x = 1) : ?) : (x = Int, y = Int))|}),
        (
          "{ let x = 1 }:{ let x:Int; let y:Int }",
          {|(({ let x = 1 } : ?) : { let x : Int; let y : Int })|},
        ),
        (
          "({ let x = 1 }:{ let x:Int; let y:Int }).y",
          {|(({ let x = 1 } : ?) : { let x : Int; let y : Int }).y|},
        ),
        (
          "{ type T = Int; let x = 1 }:{ type T = Bool; let x:Int }",
          {|(({ type T = Int; let x = 1 } : ?) : { type T = Bool; let x : Int })|},
        ),
        (
          "{ let x = 1 }:{ type T = Int; let x:Int }",
          {|(({ let x = 1 } : ?) : { type T = Int; let x : Int })|},
        ),
        /* What fits goes through. */
        (
          "{ type T = Int; let x = 1 }",
          {|(({ type T = Int; let x = 1 } : ?) : { type T = Int; let x : Int })|},
        ),
        (
          "{ let y = true; let x = 1 }",
          {|(({ let x = 1; let z = 3; let y = true } : ?) : { let y : Bool; let x : Int })|},
        ),
        /* Its own definition and the signature's together: a cast says less of a
           value and makes it forget nothing. */
        (
          "{ type T = Int; let x = 1 }",
          {|({ type T = Int; let x = 1 } : { type T = ?; let x : Int })|},
        ),
        (
          "{ type T = Int }:{ type T = Bool }",
          {|let m : { type T = ? } = { type T = Int } in ((m : ?) : { type T = Bool })|},
        ),
        (
          "{ type T = (Int, Bool) }",
          {|let m : { type T = (Int, ?) } = { type T = (?, Bool) } in m|},
        ),
        /* Another label, or another member, could be what the hole is. */
        (
          "{ type T = (?=Int, a=Bool) }:{ type T = (b=Int, a=Bool) }",
          {|let m : ? = { type T = (? = Int, a = Bool) } in (m : { type T = (b = Int, a = Bool) })|},
        ),
        (
          "{ type T = { let x:Int; ? } }:{ type T = { let x:Int; let y:Bool } }",
          {|let m : ? = { type T = { let x : Int; ? } } in (m : { type T = { let x : Int; let y : Bool } })|},
        ),
        /* A sibling blocks applications and extensions until the signature is read. */
        (
          "true:(abs a -> (x=a))(Int)..x",
          {|(({type F(a) = (x=a); let y = true} : ?) : {type F(a) = (x=a); let y : F(Int)..x}).y|},
        ),
        (
          "true:(abs a -> { type T = a })(Int)..T",
          {|(({type F(a) = {type T = a}; let y = true} : ?) : {type F(a) = {type T = a}; let y : F(Int)..T}).y|},
        ),
        (
          "true:((x=Int) ... ())..x",
          {|(({type T = (x=Int); let y = true} : ?) : {type T = (x=Int); let y : (T ... ())..x}).y|},
        ),
        (
          "true:(() ... (x=Int))..x",
          {|(({type T = (x=Int); let y = true} : ?) : {type T = (x=Int); let y : (() ... T)..x}).y|},
        ),
        (
          "1",
          {|(({type F(a) = (x=a); let y = 1} : ?) : {type F(a) = (x=a); let y : F(Int)..x}).y|},
        ),
        (
          "({ type F = abs a -> { type T = a }; type A = Bool; let y = 1 }:{ type F = abs a -> { type T = a }; type A = F(Int)..T; let y:Int }).y",
          {|(({type F(a) = {type T = a}; type A = Bool;let y=1} : ?) : {type F(a) = {type T = a}; type A = F(Int)..T;let y:Int}).y|},
        ),
        (
          "(true:(abs a -> (x=a))(Int)..x, 1)",
          {|(({type F(a) = (x=a); let y = (true, 1)} : ?) : {type F(a) = (x=a); let y : (F(Int)..x, Int)}).y|},
        ),
        /* A proof in a cast closes over the same values as its module. */
        (
          "1",
          {|module A={let x=1} in module B=A in let m:{type P=proof_of B.x==1 end;let y:Int}={type P=proof_of A.x==1 end;let y=1} in m.y|},
        ),
        (
          "2",
          {|module A={module I={let x=true}} in let b=A.I in let m:{type P=proof_of A.I.x end;let y:Int}={type P=proof_of b.x end;let y=2} in m.y|},
        ),
        (
          "3",
          {|module A={let x=true} in module P={module I=A} in (({type T=proof_of P.I.x end;let y=3}:?):{type T=proof_of A.x end;let y:Int}).y|},
        ),
        (
          "1",
          {|let x = true in ({ type T = proof_of x end; let a = 1 } : { type T = proof_of x end; let a : Int }).a|},
        ),
        (
          "2",
          {|let a = 1 in module M : { type P = proof_of a == 1 end; let x : Int } = { type P = proof_of a == 1 end; let x = 2 } in M.x|},
        ),
        (
          "3",
          {|let x = true in let m : { type T = proof_of x end; let a:Int } = { type T = proof_of x end; let a=3 } in m.a|},
        ),
        (
          "5",
          {|let x = true in let n = {type P=proof_of x end;let a=5} in let f = fun (m : {type P = proof_of x end; let a:Int}) -> m.a in let x = false in f(n)|},
        ),
        (
          "6",
          {|let x = true in case {type T=proof_of x end;let a=6} | (m:{ type T=proof_of x end; let a:Int }) => m.a end|},
        ),
        (
          "7",
          {|let x = true in (({type T=proof_of x end;let a=7} : ?) : {type T=proof_of x end;let a:Int}).a|},
        ),
        (
          "8",
          {|let x = true in (({type T=proof_of x end;let a=8} : {type T=proof_of x end;let a:Int}) : {type T=proof_of x end;let a:Int}).a|},
        ),
        (
          "9",
          {|let x = true in {let m : {type T=proof_of x end;let a:Int} = {type T=proof_of x end;let a=9}}.m.a|},
        ),
        /* Each member already has the declared type where it is bound. */
        (
          "\"hi\":Int + 1",
          {|let xs : [{ let a : Int }] = [{ let a = ("hi" : ?) }] in case xs | [m] => m.a + 1 | _ => 0 end|},
        ),
        (
          "\"hi\":Int ++ \"!\"",
          {|let m : { let a : Int; let b : String } = { let a = ("hi" : ?); let b = (a : ?) ++ "!" } in m.b|},
        ),
        (
          "\"hi\":Int + 1",
          {|type U = + K({let a:Int}) in case K({let a=("hi":?)}) | K(m)=>m.a + 1 end|},
        ),
        (
          "\"hi\":Int ++ \"!\"",
          {|module M:{let a:Int; let b:String}={let (a,c)=(("hi", 1):?); let b=(a:?)++"!"} in M.b|},
        ),
        (
          "\"hi\":Int ++ \"!\"",
          {|module M:{let f:Int -> Int; let b:String}={let f(x)=("hi":?); let b=(f(0):?)++"!"} in M.b|},
        ),
        (
          "\"hi!\"",
          {|module M:{let a:Int; let b:String}={let a:?=("hi":?); let b=(a:?)++"!"} in M.b|},
        ),
        /* The signature also casts a value taken from a constructor. */
        (
          "\"hi\":Int + 1",
          {|type T = + A(?) in module M:{let x:Int; let y:Int}={let A(x) = A(("hi":?)); let y=x+1} in M.y|},
        ),
        (
          "\"hi\":Int + 1",
          {|type T = + A(?) in let xs:[{let x:Int}] = [{let A(x)=A(("hi":?))}] in case xs | [m]=>m.x+1 | _=>0 end|},
        ),
        /* A recursive member has the same unfolding through a deferred slot. */
        (
          "[(1, true, [])]",
          {|type R={type F(a,b)=[(a,b,R..F(_,b)(a))]} in let x:R..F(Int,Bool)=[(1,true,[])] in ((x:?):[(Int,Bool,R..F(Int,Bool))])|},
        ),
        /* A proof mentioning a signature member cannot escape. A
           surrounding value with the same name cannot fill its place.
           An ordinary type alias can still name that surrounding value. */
        (
          "({ let x = 1; type T = proof_of 1 == 1 end }:{ let x:Int; type T = proof_of x == 1 end }).x",
          {|let x = true in module M : { let x : Int; type T = proof_of x == 1 end } = { let x = 1; type T = proof_of x == 1 end } in M.x|},
        ),
        (
          "1",
          {|let x=true in type P=proof_of x end in module M:{let x:Int;type T=P}={let x=1;type T=P} in M.x|},
        ),
        /* Selection can reach a value before a pending pattern. The cast still checks the signature, including shadowing and type members. */
        ("1", {|let m : { let x : Int } = { let x = 1; let ? = 0 } in m.x|}),
        (
          "1",
          {|let m:{let x:Int;let y:Int}={let x=1;let ?=0} in (m:{let x:Int}).x|},
        ),
        (
          "1",
          {|let m:{let x:Int;let y:Int}={let x=1;module ?={}} in let n:{let x:Int}=m in n.x|},
        ),
        (
          "(a=1)",
          {|let m:{let x:?;let y:Int}={let x=1;let ?=0} in (m:{let x:(a=Int)}).x|},
        ),
        (
          "({ let x = 1; let ? = 0 }:{ let x:Int; let y:Int }:{ ? }:{ let x:Int }).x",
          {|let m:{let x:Int;let y:Int}={let x=1;let ?=0} in ((m:?):{let x:Int}).x|},
        ),
        (
          "({ type T = Bool; let x = 1; let ? = 0 }:{ let x:Int; type T = Int }:{ let x:Int }).x",
          {|let m:{let x:Int;type T=Int}={type T=Bool;let x=1;let ?=0} in (m:{let x:Int}).x|},
        ),
        (
          "1",
          {|let m : { let x : Int } = { let x = 1; module ? = {} } in m.x|},
        ),
        (
          "({ let ? = 0; let x = 1 }:{ let x:Int }).x",
          {|let m : { let x : Int } = { let ? = 0; let x = 1 } in m.x|},
        ),
        (
          "1",
          {|let m : { let x : Int;let z:Int } = { let x = 1; let ? = 0; let z = 3 } in m.x|},
        ),
        (
          "({ let x = 1; let ? = 0; let x = 2 }:{ let x:Int }).x",
          {|let m : { let x : Int } = { let x = 1; let ? = 0; let x = 2 } in m.x|},
        ),
        (
          "{ let x = 1; let ? = 0 }:{ let x:Int }",
          {|let m : { let x : Int } = { let x = 1; let ? = 0 } in m|},
        ),
        ("1", {|let m:{let x:Int}={let x=1; let (y,?)=(3,2)} in m.x|}),
        (
          "({ let x = 1; let ? = 0 }:{ ? }:{ let x:Int }).x",
          {|let m:{let x:Int}=({let x=1;let ?=0}:?) in m.x|},
        ),
        ("(a=1)", {|let m:{let x:(a=Int)}={let x=(1:?); let ?=0} in m.x|}),
        (
          "6",
          {|let z=4 in let m:{let x:Int -> Int}={let x=fun w -> w+z; let ?=0} in m.x(2)|},
        ),
        (
          "({ type T = Bool; let x = 1; let ? = 0 }:{ type T = Int; let x:Int }).x",
          {|let m:{type T=Int;let x:Int}={type T=Bool;let x=1; let ?=0} in m.x|},
        ),
        (
          "1",
          {|module M:{module I:{let x:Int}}={module I={let x=1;let ?=0};let ?=0} in M.I.x|},
        ),
        /* Ascribing the pattern crosses the same unknown as ascribing the input. */
        (
          "({ let x = 1; ? }:{ ? }).x",
          {|case ({let x=1;?},0) | ((m,_): ?) => m.x end|},
        ),
        (
          "({ let x = 1; ? }:{ ? }).x",
          {|case ({let x=1;?},0) | ((m,_): (?,Int)) => m.x end|},
        ),
        (
          "({ let x = 1; ? }:{ ? }).x",
          {|case { let a={let x=1;?} } | (m:{let a:?}) => m.a.x end|},
        ),
        (
          "({ let x = 1; ? }:{ ? }).x:Int",
          {|case [{let x=1;?}] | ((m :: _) : ?) => m.x | _ => 0 end|},
        ),
        (
          "({ let x = 1; ? }:{ ? }).x:Int",
          {|case (fun (m:?) -> m.x) | (h:{let x:Int;?} -> Int) => h({let x=1;?}) end|},
        ),
        ("2", {|case ({let x=1;let x=2},0) | ((m,_) : ?) => m.x end|}),
        ("1", {|case ({?;let x=1},0) | ((m,_) : ?) => m.x end|}),
        /* The outer parameter already has the argument's cast. Its parts can cross another unknown. */
        (
          "({ let x = 1; ? }:{ ? }).x",
          {|(fun ((m:?) : {let x:Int;?}) -> m.x)({let x=1;?})|},
        ),
        (
          "({ let x = 1; ? }:{ ? }).x",
          {|type A=+K({let x:Int;?}) in (fun K(m:?) -> m.x)(K({let x=1;?}))|},
        ),
        /* A member keeps its cast, as an entry does. */
        ("true:Int", {|module M = { let x : Int = (true : ?) } in M.x|}),
      ],
      ~f=((expected, program)) =>
      check_results(~expected, program)
    )
  );

let test_signature_name_holes =
  test_case(
    "A hole for a signature name keeps just its kind of member", `Quick, () =>
    List.iter(
      [
        (
          "1",
          {|type T = Int in let m : { let ? : T } = { let x = 1 } in m.x|},
        ),
        (
          "1",
          {|let m : { module ? : { let a : Int } } = { module X = { let a = 1 } } in m.X.a|},
        ),
        (
          "{ let x = 1 }",
          {|let m : { let ? : Int } = { let x = 1; type T = Int } in m|},
        ),
        (
          "{ type T = Int }",
          {|let m : { type ? = Int } = { let x = 1; type T = Int } in m|},
        ),
        (
          "1",
          {|let m : { let ? : Int } = { let x = 1; type ? = Int } in m.x|},
        ),
        (
          "({ let x = 1; ? }:{ let ?:Int }).x",
          {|let m : { let ? : Int } = { let x = 1; ? } in m.x|},
        ),
        /* Dropping a type in an intermediate cast must still let a
           value hole stand for a later x. */
        (
          "({ let x = 1; ? }:{ let ?:Int }).x",
          {|let m : { let ? : Int } = { type T = Int; let x = 1; ? } in m.x|},
        ),
        (
          "2",
          {|let m : { let ? : Int } = { type T = Int; let x = 1; let x = 2 } in m.x|},
        ),
        (
          "1",
          {|let m : { let ? : Int } = { type T = Int; ?; let x = 1 } in m.x|},
        ),
        (
          "{ type T = Int; type ? = Int }:{ type ? = Int }:{ type T = Int }",
          {|let m : { type ? = Int } = { let x = 1; type T = Int; type ? = Int } in (m : { type T = Int })|},
        ),
        (
          "{ type T = Int }",
          {|let m : { type ? = Int } = { let x = 1; ?; type T = Int } in (m : { type T = Int })|},
        ),
        (
          "({ let x = 1; ? }:{ ? }:{ let x:Int }).x",
          {|let m : { let ? : Int } = { let p = { let x = 1; ? } } in (m.p : { let x:Int }).x|},
        ),
        (
          "2",
          {|let m : { let ? : Int } = { let p = { let x = 1; let x = 2 } } in (m.p : { let x:Int }).x|},
        ),
      ],
      ~f=((expected, program)) =>
      check_results(~expected, program)
    )
  );

/* A hole item can be an item of any name and type. A module that goes through `?`
   takes that with it: a cast to a signature, and a selection, wait as long as an
   item in a hole's place would give another result. */
let test_hole_items_through_unknown =
  test_case(
    "What a hole item could bind again waits, where the module went through ?",
    `Quick,
    () =>
    List.iter(
      [
        (
          "{ let x = 1; ? }:{ ? }:{ let x:Int }",
          {|(({ let x = 1; ? } : ?) : { let x : Int })|},
        ),
        (
          "({ let x = 1; ? }:{ ? }:{ let x:Int }).x",
          {|(({ let x = 1; ? } : ?) : { let x : Int }).x|},
        ),
        (
          "{ type T = Int; ? }:{ ? }:{ type T = Int }",
          {|(({ type T = Int; ? } : ?) : { type T = Int })|},
        ),
        (
          "{ let x = 1; ? }:{ ? }:{ let x:Int; let y:Int }",
          {|(({ let x = 1; ? } : ?) : { let x : Int; let y : Int })|},
        ),
        (
          "({ let x = 1; ? }:{ ? }).x",
          {|let m : ? = { let x = 1; ? } in m.x|},
        ),
        /* An unnamed type can replace a type, never a value. */
        (
          "({ type ? = Int }:{ let x:Int }).x",
          {|let m : { let x : Int } = { type ? = Int } in m.x|},
        ),
        (
          "{ let ? = 1 }:{ type T = Int }",
          {|let m : { type T = Int } = { let ? = 1 } in m|},
        ),
        ("1", {|(({ let x = 1; type ? = Int } : ?) : { let x : Int }).x|}),
        (
          "{ type T = Int }",
          {|let m : { type T = Int } = { type ? = Int } in m|},
        ),
        (
          "{ type T = Bool; type ? = Int }:{ ? }:{ type T = Bool }",
          {|(({ type T = Bool; type ? = Int } : ?) : { type T = Bool })|},
        ),
        (
          "({ type T = Bool; type (?) = Int; let x = 1 }:{ ? }:{ type T = Bool; let x:Int }).x",
          {|(({ type T = Bool; type (?) = Int; let x = 1 } : ?) : { type T = Bool; let x : Int }).x|},
        ),
        (
          "({ type T = Bool; type ?(a) = Int; let x = 1 }:{ ? }:{ type T = Bool; let x:Int }).x",
          {|(({ type T = Bool; type ?(a) = Int; let x = 1 } : ?) : { type T = Bool; let x : Int }).x|},
        ),
        /* An item after all the holes is the one of its name. */
        ("{ let x = 1 }", {|(({ ?; let x = 1 } : ?) : { let x : Int })|}),
        ("1", {|let m : ? = { ?; let x = 1 } in m.x|}),
        (
          "{ let y = 2; ?; let x = 1 }:{ ? }:{ let x:Int; let y:Int }",
          {|(({ let y = 2; ?; let x = 1 } : ?) : { let x : Int; let y : Int })|},
        ),
        /* Where nothing goes through `?`, statics has said what the members are. */
        (
          "{ let x = 1; let y = ?:Int }",
          {|({ let x = 1; ? } : { let x : Int; let y : Int })|},
        ),
        ("1", {|let m : { let x : Int } = { let x = 1; ? } in m.x|}),
        (
          "1",
          {|let n = { let x = 1; ? } in let m : { let x : Int } = n in m.x|},
        ),
        /* A signature with a hole item says it of the members it declares, and
           the others wait. */
        (
          "1",
          {|let m : { let x : Int; ? } = { let x = 1; let y = 2; ? } in m.x|},
        ),
        (
          "({ let x = 1; let y = 2; ? }:{ let x:Int; ? }).y",
          {|let m : { let x : Int; ? } = { let x = 1; let y = 2; ? } in m.y|},
        ),
        (
          "{ let x = 1 }",
          {|let m : { let x : Int; ? } = { let x = 1; let y = 2; ? } in (m : { let x : Int })|},
        ),
        /* An unlisted member can still be missing, even with nothing
           before the hole for it to shadow. */
        (
          "({ ?; let x = 1 }:{ let x:Int; ? }:{ let y:Int; let x:Int }).x",
          {|let m : { let x : Int; ? } = { ?; let x = 1 } in (m : { let y : Int; let x : Int }).x|},
        ),
        (
          "({ let x = 1; let z = 0 }:{ let y:Int; let x:Int }).x",
          {|let m : { let x : Int; ? } = { let z = 0; let x = 1 } in (m : { let y : Int; let x : Int }).x|},
        ),
        (
          "({ ?; let x = 1 }:{ let x:Int; ? }:{ type T = Int; let x:Int }).x",
          {|let m : { let x : Int; ? } = { ?; let x = 1 } in (m : { type T = Int; let x : Int }).x|},
        ),
        /* The first signature knows x, but a later ? does not. */
        (
          "1",
          {|let m : { let x : Int; ? } = { let x = 1; ?; let y = 2 } in (m : { let y : Int; let x : Int }).x|},
        ),
        (
          "({ let x = 1; ? }:{ ? }:{ let x:Int }).x",
          {|let m : { let x : Int; ? } = { let x = 1; ? } in ((m : ?) : { let x : Int }).x|},
        ),
        /* What is after the last hole is known, whatever is before it. */
        (
          "(2, 3)",
          {|let m : { let a : Int; ? } = { let y = 1; ?; let z = 2; let a = 3 } in (m.z, m.a)|},
        ),
        (
          "{ let z = 2 }",
          {|let m : { let a : Int; ? } = { let y = 1; ?; let z = 2; let a = 3 } in (m : { let z : Int })|},
        ),
        (
          "{ type U = Int }",
          {|let m : { let a : Int; ? } = { let y = 1; ?; type U = Int; let a = 3 } in (m : { type U = Int })|},
        ),
        (
          "({ let y = 1; ?; let z = 2; let a = 3; ?; let w = 4 }:{ let a:Int; ? }, 4)",
          {|let m : { let a : Int; ? } = { let y = 1; ?; let z = 2; let a = 3; ?; let w = 4 } in (m, m.w)|},
        ),
        /* However the module comes to the `?`: by its name, as an argument, as a
           result, in a list, in a tuple. */
        (
          "({ let x = 1; ? }:{ ? }:{ let x:Int }).x",
          {|let n = { let x = 1; ? } in let m : { let x : Int } = (n : ?) in m.x|},
        ),
        (
          "({ let x = 1; ? }:{ ? }).x",
          {|let f = fun m -> m.x in f({ let x = 1; ? })|},
        ),
        (
          "({ let x = 1; ? }:{ ? }).x",
          {|let f = fun (a, m) -> m.x in f(1, { let x = 1; ? })|},
        ),
        (
          "{ let x = 1; ? }:{ ? }:{ let x:Int }",
          {|let f : ? = fun u -> { let x = 1; ? } in (f(1) : { let x : Int })|},
        ),
        (
          "{ let x = 1; ? }:{ ? }:{ let x:Int }",
          {|let g = fun u -> { let x = 1; ? } in let f : ? = g in (f(1) : { let x : Int })|},
        ),
        (
          "[{ let x = 1; ? }:{ ? }:{ let x:Int }]",
          {|let l : [?] = [{ let x = 1; ? }] in (l : [{ let x : Int }])|},
        ),
        (
          "({ let x = 1 }, { let x = 1; ? }:{ ? }:{ let x:Int })",
          {|let p : ({ let x : Int }, ?) = ({ let x = 1; ? }, { let x = 1; ? }) in (p : ({ let x : Int }, { let x : Int }))|},
        ),
        (
          "({ let x = 1; ? }:{ ? }:{ let x:Int }).x",
          {|let r = ((a={ let x = 1; ? }) ... ((b=2) : ?)) in (r.a : { let x : Int }).x|},
        ),
      ],
      ~f=((expected, program)) =>
      check_results(~expected, program)
    )
  );

/* An unknown part can be introduced by checking a program or by the
   cast that follows it. The module in that part must wait either way. */
let test_nested_modules_through_unknown =
  test_case(
    "A module in the unknown part of a type keeps its guard",
    `Quick,
    () => {
      let waits = (~x, ~casts="", program) => {
        check_results(
          ~expected=
            "({ let x = " ++ x ++ "; ? }:{ ? }" ++ casts ++ ":{ let x:Int }).x",
          program,
        );
        let next = Int.to_string(Int.of_string(x) + 1);
        check_results(
          ~expected=next,
          String.substr_replace_all(
            program,
            ~pattern="let x = " ++ x ++ "; ?",
            ~with_="let x = " ++ x ++ "; let x = " ++ next,
          ),
        );
      };
      waits(
        ~x="2",
        ~casts=":{ let x:Int; ? }",
        {|type Box = + B({ let x : Int; ? }) in let b : { let x : Int; ? } -> ? = B in case (b({ let x = 2; ? }) : Box) | B(p) => (p : { let x : Int }).x end|},
      );
      waits(
        ~x="2",
        ~casts=":{ let x:Int; ? }",
        {|type Box = + B({ let x : Int; ? }) in let b : { let x : Int; ? } -> ? = fun m -> B(m) in case (b({ let x = 2; ? }) : Box) | B(p) => (p : { let x : Int }).x end|},
      );
      waits(
        ~x="2",
        {|let m : { let a : Int; ? } = { let a = 1; module P = { let x = 2; ? } } in (m.P : { let x : Int }).x|},
      );
      waits(
        ~x="1",
        {|let xs = [{ module Inner = { let x = 1; ? } }] in let ys = [1] in case xs @ ys | m :: _ => (m.Inner : { let x : Int }).x | [] => 0 end|},
      );
      waits(
        ~x="1",
        {|let t = (1, { module Inner = { let x = 1; ? } }) in let (_, m) : (String, ?) = t in (m.Inner : { let x : Int }).x|},
      );
      waits(
        ~x="1",
        {|let t : (a = Int, b = { module Inner : { let x : Int; ? } }) = (a = 1, b = { module Inner = { let x = 1; ? } }) in let u : (b = ?, a = Int) = t in (u.b.Inner : { let x : Int }).x|},
      );
      waits(
        ~x="1",
        {|type R = { module A : { module Inner : { let x : Int; ? } }; let self : () -> R } in let mk : () -> R = fun () -> { module A = { module Inner = { let x = 1; ? } }; let self = mk } in let f = fun (n : { module A : ?; let self : ? }) -> (n.A.Inner : { let x : Int }).x in f(mk())|},
      );
      /* A missing T is assumed from the signature. Test the assumption
         and both of its fillings, including a later cast through ?. */
      List.iter(
        [
          (
            "({ type T = ?; let x = 1 }:{ ? }:{ type T = Int; let x:Int }).x",
            {|let m : { type T = ?; let x : Int } = { ?; let x = 1 } in ((m : ?) : { type T = Int; let x : Int }).x|},
          ),
          (
            "({ ?; let x = 1; type T = ? }:{ ? }:{ type T = Int; let x:Int }).x",
            {|let m : { type T = ?; let x : Int; ? } = { ?; let x = 1 } in ((m : ?) : { type T = Int; let x : Int }).x|},
          ),
          (
            "1",
            {|let m : { type T = ?; let x : Int } = { ?; let x = 1 } in m.x|},
          ),
          (
            "1",
            {|let m : { type T = ?; let x : Int } = { ?; let x = 1 } in ((m : ?) : { type T = ?; let x : Int }).x|},
          ),
          (
            "1",
            {|let m : { type T = ?; let x : Int } = { ?; let x = 1 } in ((m : ?) : { let x : Int }).x|},
          ),
          (
            "1",
            {|let m : { type T = Int; let x : Int } = { ?; let x = 1 } in ((m : ?) : { type T = Int; let x : Int }).x|},
          ),
          (
            "({ type T = Bool; let x = 1 }:{ type T = Int; let x:Int }).x",
            {|let m : { type T = ?; let x : Int } = { type T=Bool; let x = 1 } in ((m : ?) : { type T = Int; let x : Int }).x|},
          ),
          (
            "({ type T = (Int, ?); let x = 1 }:{ ? }:{ type T = (Int, Bool); let x:Int }).x",
            {|let m : { type T = (Int, ?); let x : Int } = { type ? = Bool; let x = 1 } in ((m : ?) : { type T = (Int, Bool); let x : Int }).x|},
          ),
          (
            "1",
            {|let m : { type T = (Int, ?); let x : Int } = { ?; let x = 1 } in ((m : ?) : { type T = (?, ?); let x : Int }).x|},
          ),
          (
            "({ type T = ?; let x = 1 }:{ ? }:{ type T = Bool; let x:Int }).x",
            {|let m : { type T = ?; let x : Int } = { ?; let x=1 } in let n : {type T=?;let x:Int} = m in ((n:?) : {type T=Bool;let x:Int}).x|},
          ),
          (
            "1",
            {|let m : { type T = ?; let x : Int } = { type T=Int; let x = 1 } in ((m : ?) : { type T = Int; let x : Int }).x|},
          ),
        ],
        ~f=((expected, program)) =>
        check_results(~expected, program)
      );
      /* A function's argument travels through the written types in the
         opposite direction. Only an actual ? on the way forgets x. */
      List.iter(
        [
          {|let g : { let x : Int; ? } -> Int = ((fun (m : { let x : Int }) -> m.x) : ? -> Int) in g({ let x = 1; ? })|},
          {|let g : { let x : Int; ? } -> Int = ((fun (m : { let x : Int }) -> m.x) : ?) in g({ let x = 1; ? })|},
          {|(((fun (m : { let x : Int }) -> m.x) : ?) : { let x : Int; ? } -> Int)({ let x = 1; ? })|},
          {|let g = fun (m : { let x : Int }) -> m.x in let f : ? = g in let h : { let x : Int; ? } -> Int = f in h({ let x = 1; ? })|},
          {|let f = fun (g : { let x : Int; ? } -> Int) -> g({ let x = 1; ? }) in f((fun (m : { let x : Int }) -> m.x) : ? -> Int)|},
          {|let g : ({ let x : Int; ? }, Int) -> Int = ((fun (m : { let x : Int }, n : Int) -> m.x) : ? -> Int) in g({ let x = 1; ? }, 2)|},
          {|let g : { module M : { let x : Int; ? } } -> Int = ((fun (m : { module M : { let x : Int } }) -> m.M.x) : ?) in g({ module M = { let x = 1; ? } })|},
          {|let g : { module M : { let x : Int; ? } } -> Int = ((fun (m : { module M : { let x : Int } }) -> m.M.x) : { module M : ? } -> Int) in g({ module M = { let x = 1; ? } })|},
          {|let g : [{ let x : Int; ? }] -> Int = ((fun (l : [{ let x : Int }]) -> case l | m :: _ => m.x | [] => 0 end) : ? -> Int) in g([{ let x = 1; ? }])|},
        ],
        ~f=program => {
          check_results(
            ~expected="({ let x = 1; ? }:{ ? }:{ let x:Int }).x:Int",
            program,
          );
          let filled =
            String.substr_replace_all(
              program,
              ~pattern="let x = 1; ?",
              ~with_="let x = 1; let x = 99",
            );
          check_results(~expected="99", filled);
        },
      );
      List.iter(
        [
          {|let g : { let x : Int; ? } -> Int = ((fun (m : { let x : Int }) -> m.x) : ? -> Int) in g({ ?; let x = 1 })|},
          {|let g : { let x : Int; ? } -> Int = fun (m : { let x : Int }) -> m.x in g({ let x = 1; ? })|},
          {|let g = fun (m : { let x : Int }) -> m.x in let h : { let x : Int; ? } -> Int = (g : { let x : Int } -> ?) in h({ let x = 1; ? })|},
          {|let f = fun (g : { let x : Int; ? } -> Int) -> g({ let x = 1; ? }) in f(fun (m : { let x : Int }) -> m.x)|},
          {|let f = fun (g : Int -> { let x : Int; ? }) -> g(1).x in f(fun n -> { let x = 1; ? })|},
        ],
        ~f=check_results(~expected="1"),
      );
      check_results(
        ~expected="({ let x = 1; ? }:{ ? }).x:Int",
        {|let f : ? = fun m -> m.x in let h : { let x : Int; ? } -> Int = f in h({ let x = 1; ? })|},
      );
      /* In an argument of an argument the order reverses twice. */
      check_results(
        ~expected=
          "({ let x = 1; ? }:{ ? }:{ let x:Int; ? }:{ let x:Int }).x:Int",
        {|let f : ({ let x : Int; ? } -> Int) -> Int = ((fun (g : { let x : Int; ? } -> Int) -> g({ let x = 1; ? })) : ?) in f(fun (m : { let x : Int }) -> m.x)|},
      );
      /* A guard on p leaves the surrounding hole in place. */
      check_results(
        ~expected=
          "(({ let a = 1; let p = { let x = 2 }; ? }:{ let a:Int; ? }).p:{ let x:Int }).x",
        {|let m : { let a : Int; ? } = { let a = 1; let p = { let x = 2 }; ? } in (m.p : { let x : Int }).x|},
      );
      check_results(
        ~expected="2",
        {|let m : { let a : Int; ? } = { let a = 1; let p = { ?; let x = 2 } } in (m.p : { let x : Int }).x|},
      );
    },
  );

/* As the argument of a constructor a module goes through what it goes through
   elsewhere, whether the sum's type has a hole or not. */
let module_in_sum_case = (name, programs) =>
  test_case(
    name,
    `Quick,
    () => {
      let types = {|type S = + A({ let x : Int }) + B(?) in type H = + A({ let x : Int; ? }) + B(Int) in type U = + A(?) + B(Int) in type Y = + A({ let y : Int }) + B(Int) in |};
      List.iter(programs, ~f=((expected, program)) =>
        check_results(~expected, types ++ program)
      );
    },
  );

let in_a_case = {| | A(m) => m.x | B(_) => 0 end|};

let test_modules_in_sums =
  module_in_sum_case(
    "A module in a sum goes through ? and hole items as one outside does",
    [
      /* Statics knows the module, whatever else in the sum is `?`. */
      (
        "1",
        {|let m : S = A({ let x = 1; ? }) in let n : S = m in case n|}
        ++ in_a_case,
      ),
      (
        "1",
        {|let m : S = A({ let x = 1 }) in let n : ? = m in let k : S = n in case k|}
        ++ in_a_case,
      ),
      /* A signature with a hole item. */
      ("A({ let x = 1 })", {|(A({ let x = 1 }) : H)|}),
      ("A({ let x = 1 })", {|((A({ let x = 1; let y = 2 }) : H) : S)|}),
      /* A hole item that went through `?`. */
      (
        "({ let x = 1; ? }:{ ? }:{ let x:Int }).x",
        {|let n : ? = (A({ let x = 1; ? }) : U) in case (n : S)|} ++ in_a_case,
      ),
      (
        "1",
        {|let n : ? = (A({ ?; let x = 1 }) : U) in case (n : S)|} ++ in_a_case,
      ),
    ],
  );

let test_unknown_beside_modules_in_sums =
  module_in_sum_case(
    "A ? beside a module does not mark the module",
    [
      /* A `?` in another variant does not mark an unaffected module. */
      (
        "1",
        {|type H2 = + A({ let x : Int; ? }) + B(?) in let s : H = A({ let x = 1; ? }) in let s2 : H2 = s in case s2|}
        ++ in_a_case,
      ),
      /* A `?` in another tuple component under `poly` does not mark the module. */
      (
        "1",
        {|let f = (typfun a -> ({ let x = 1; ? }, 0)) in let g : poly a -> ({ let x : Int; ? }, ?) = f in case (g@<Int>) | (m, _) => m.x end|},
      ),
      (
        "1",
        {|type L = + N + C({ let x : Int; ? }, L) + D(Int) in type L2 = + N + C({ let x : Int; ? }, L2) + D(?) in let l : L = C({ let x = 1; ? }, N) in let l2 : L2 = l in case l2 | C(m, _) => m.x | _ => 0 end|},
      ),
      /* No module of the other type. */
      (
        "A({ let x = 1 }):(A({ let y:Int }) + B(Int))",
        {|((A({ let x = 1 }) : S) : ?) : Y|},
      ),
    ],
  );

/* Statics casts what goes through `?` in every program, and a constructor and a
   function keep a cast that says something. One of these says nothing. */
let test_functions_of_modules_through_unknown =
  test_case(
    "A constructor or function of modules is itself after it went through ?",
    `Quick,
    () => {
      let start = {|type S = + A({ let x : Int }) + B(Int) in type P(a) = + C(a, { let x : Int }) + D in let f = fun (m : { let x : Int }, n : Int) -> m in let id = fun x -> x in |};
      List.iter(
        [
          ("A", {|id(A)|}),
          ("A", {|(id(A) : { let x : Int } -> S)|}),
          ("A({ let x = 1 })", {|id(A)({ let x = 1 })|}),
          (
            "A({ let x = 1 })",
            {|(id(A) : { let x : Int } -> S)({ let x = 1 })|},
          ),
          ("[A, A]", {|id([A, A])|}),
          ("{ let c = A }", {|id({ let c = A })|}),
          ("C", {|id(C)|}),
          ("C", {|id(C@<Int>)|}),
          ("1", {|id(f(_, 1))({ let x = 1 }).x|}),
        ],
        ~f=((expected, program)) =>
        check_results(~expected, start ++ program)
      );
    },
  );

/* The items that ran before the one a module is stuck on, and those after the last
   one that runs, mention the names that are in scope where they are. */
let test_names_in_items_that_do_not_run =
  test_case(
    "Items that do not run have the values of the names in their scope",
    `Quick,
    () =>
    List.iter(
      [
        (
          "{ type P = proof_of(1:Int) == 1 end; let y = 1 }",
          {|module A={type T=Int} in {type P=proof_of (1:A.T)==1 end;let y=1}|},
        ),
        (
          "{ type P = proof_of(true:Bool) end }",
          {|type U=Bool in {type P=proof_of (true:U) end}|},
        ),
        (
          "{ type P = proof_of(1:Int) == 1 end }",
          {|module A={module I={type T=Int}} in module B=A in {type P=proof_of (1:B.I.T)==1 end}|},
        ),
        (
          "{ type T = proof_of y == 1 end; let y = 2; let (a, b) = ?; let c = 2 }",
          {|{ type T = proof_of y == 1 end; let y = 2; let (a, b) = ?; let c = y }|},
        ),
        (
          "{ type T = proof_of 1 == 1 end; let y = 2; let (a, b) = ?; let c = 2 }",
          {|let y = 1 in { type T = proof_of y == 1 end; let y = 2; let (a, b) = ?; let c = y }|},
        ),
        (
          "{ type T = proof_of 1 == 1 end }",
          {|let x = 1 in { 0; type T = proof_of x == 1 end }|},
        ),
        (
          "{ let x = 2; type T = proof_of 2 == 1 end }",
          {|let x = 1 in { let x = 2; 0; type T = proof_of x == 1 end }|},
        ),
      ],
      ~f=((expected, program)) =>
      check_results(~expected, program)
    )
  );

/* The program at each step, as printed. */
let rec printed_steps = (exp: Language.Exp.t): list(string) => [
  printed_with_ascriptions(exp),
  ...switch (single_step(exp)) {
     | Some(next) => printed_steps(next)
     | None => []
     },
];

let test_module_item_prints_as_one =
  test_case(
    "A module among a module's items is one before and after it runs",
    `Quick,
    () =>
    check(
      list(string),
      "steps",
      [
        "{ module M = { let a = 1 + 1 }; let y = M.a }",
        "{ module M = { let a = 2 }; let y = M.a }",
        "{ module M = { let a = 2 }; let y = { let a = 2 }.a }",
        "{ module M = { let a = 2 }; let y = 2 }",
      ],
      printed_steps(
        elaborate(
          parse_exp("{ module M = { let a = 1 + 1 }; let y = M.a }"),
        ),
      )
      |> List.remove_consecutive_duplicates(~equal=String.equal),
    )
  );

let test_module_definition_prints_as_one =
  test_case(
    "A module defined in an expression is one in the steps, not a let",
    `Quick,
    () =>
    check(
      list(string),
      "steps",
      [
        "module M = { let a = 1 + 1 } in M.a",
        "module M = { let a = 2 } in M.a",
        "{ let a = 2 }.a",
        "2",
      ],
      printed_steps(
        elaborate(parse_exp("module M = { let a = 1 + 1 } in M.a")),
      )
      |> List.remove_consecutive_duplicates(~equal=String.equal),
    )
  );

/* Built by hand: the parser does not put a pattern inside a hole item. */
let test_hole_item_annotation_closed =
  test_case(
    "A hole item's written annotation does not reach a type application",
    `Quick,
    () => {
      open Language.IdTagged.FreshGrammar;
      let annotated =
        Pat.asc(
          Pat.var("x"),
          Typ.sig_([Sig.sig_let(Pat.asc(Pat.var("y"), Typ.var("T")))]),
        );
      let body =
        Exp.module_([
          Mod.mod_let(Pat.var("z"), Exp.int(1)),
          Mod.multi_hole([Language.Grammar.Pat(annotated)]),
        ]);
      evaluation_test(
        "the hole item has no annotation left",
        parse_exp("{ let z = 1; ? }"),
        elaborate(
          Exp.typ_ap(Exp.typ_fun(TPat.var("T"), body, None), Typ.int()),
        ),
      );
    },
  );

/* Polymorphic equality on module values compares members by name. */
let check_incomparable = program => {
  open Language;
  let operand = elaborate(parse_exp(program));
  let waits = (how, d) =>
    check(
      Alcotest.bool,
      how ++ " " ++ program,
      true,
      switch (DHExp.term_of(d)) {
      | BinOp(Poly(Equals | NotEquals), _, _) => true
      | _ => false
      },
    );
  waits("evaluated", evaluate(operand));
  switch (full_small_step_reduction(operand)) {
  | LimitedCompleted((result, _)) => waits("stepped", result)
  | StepLimitExceeded => fail("step limit exceeded")
  };
};

/* At the last hole a filling can refer to every preceding module,
   each in turn with access to its predecessors. None of those values
   is new syntax in the result. */
let test_hole_inputs =
  test_case(
    "An item hole shares its inputs, including earlier item holes",
    `Quick,
    () => {
      let size = e => {
        let n = ref(0);
        ignore(
          Language.Grammar.map_exp_annotation(
            x => {
              incr(n);
              x;
            },
            e,
          ),
        );
        n^;
      };
      let name = i => "u" ++ Int.to_string(i);
      List.iter(
        [2, 5, 10],
        ~f=n => {
          let bindings =
            List.init(n, ~f=i => "let " ++ name(i) ++ "={type T={?}} in ");
          let source = String.concat(bindings) ++ name(n - 1);
          let exp = elaborate(parse_exp(source));
          check(bool, source, true, size(evaluate(exp)) <= size(exp));
        },
      );
      /* Only u can still mention the argument x at the last hole. */
      let prefix = "let f=fun (x:Int) -> let u={type T={?}} in let x=0 in ({type A={?}}:?) in f(1)==";
      check_results(~expected="true", prefix ++ "f(1)");
      check_incomparable(prefix ++ "f(2)");
      /* A filling can name the first m. Expanding S beneath the
         second must keep that binding, also when m is a module. */
      let prefix = "let f = fun (m:{let x:Bool}) -> type S={?} in fun (m:{let x:Bool}) -> ({type V=S}:?) in f({let x=true})({let x=true}) == ";
      check_incomparable(prefix ++ "f({let x=false})({let x=true})");
      check_results(
        ~expected="true",
        prefix ++ "f({let x=true})({let x=false})",
      );
    },
  );

let proof_casts =
  test_case(
    "A proof value and its type agree on the owner of a projected value",
    `Quick,
    () =>
    List.iter(
      [
        {|module M = { let x = 1 } in theorem t = M.x == 1 in (((t : ?) : proof_of M.x == 1 end) : ?)|},
        {|let m = (x=1) in theorem t = m.x == 1 in (((t : ?) : proof_of m.x == 1 end) : ?)|},
        {|module M = { let x = 1 } in module N=M in let t=proof_object M.x == 1 end in (((t : ?) : proof_of N.x == 1 end) : ?)|},
        {|module M = { let x = 1 } in theorem t = M.x == 1 in let a : { let p : proof_of M.x == 1 end } = ({ let p = t } : ?) in (a.p : ?)|},
        {|(fun (m : { let x : Int }) -> theorem t=m.x == 1 in (((t:?) : proof_of m.x == 1 end):?))({let x=1})|},
        {|let x=true in let t=proof_object x end in (((t:?) : proof_of x end):?)|},
        {|module A={let x=1} in module N=A in let t=proof_object N.x==1 end in module N={let x=2} in (((t:?) : proof_of A.x==1 end):?)|},
      ],
      ~f=source => {
        let result = parse_and_evaluate(source);
        check(
          bool,
          source ++ " gave " ++ printed_with_ascriptions(result),
          true,
          switch (result.term) {
          | ProofObject(_) => true
          | _ => false
          },
        );
      },
    )
  );

let printed_captures =
  test_case(
    "A printed closure distinguishes aliases from identical modules",
    `Quick,
    () => {
      let run = s => evaluate(elaborate(parse_exp(s)));
      let opens = s =>
        switch (run("(" ++ s ++ ")(1)").term) {
        | Dot(_) => false
        | _ => true
        };
      List.iter(
        [true, false],
        ~f=same => {
          let source =
            "module A={module I={let x=1}} in module B="
            ++ (same ? "A.I" : "{let x=1}")
            ++ " in fun (n:Int) -> (({type P=proof_of B.x==1 end;let y=n}:?):{type P=proof_of A.I.x==1 end;let y:Int}).y";
          check(bool, source, same, opens(source));
          let printed = printed_with_ascriptions(run(source));
          check(bool, printed, same, opens(printed));
        },
      );
    },
  );

let test_type_member_equality =
  test_case(
    "Module equality needs matching type members, also through ?",
    `Quick,
    () => {
      List.iter(
        [
          {|let f=fun (m:{let x:Int}) -> ({type P=proof_of m.x==1 end}:?) in f({let x=1})==f({let x=2})|},
          {|let f=fun (m:{module I:{let x:Bool}}) -> ({type P=proof_of m.I.x end}:?) in f({module I={let x=true}})!=f({module I={let x=false}})|},
          {|let f=fun (x:Int) -> ({type T={?}}:?) in f(1)==f(2)|},
          {|let f=fun (x:Bool) -> type S={?} in ({type T={module I:S}}:?) in f(true)!=f(false)|},
          {|({type T={?}}:?)==({type T={?}}:?)|},
          {|({type T=Int}:?) == ({}:?)|},
          {|({type T=Int}:?) == ({type T=Bool}:?)|},
          {|({type T=Int}:?) != ({type T=Bool}:?)|},
          {|({type U=Int;type T=U}:?) == ({type T=Int}:?)|},
          {|(({type T=Int}:?):{type T=Bool}) == {type T=Bool}|},
          {|(({} : ?) : {let x:Int}) == ({}:?)|},
          {|[{type T=Int}:?] == [{type T=Bool}:?]|},
          "{type T = Int; let x = 1} == {type T = Bool; let x = 1}",
          "let a : { type T = ? } = { type T = Int } in let b : { type T = Bool } = a in b == { type T = Bool }",
          "({module I = {type T = Int}} : ?) == ({module I = {type T = Bool}} : ?)",
          "[({type T = ?} : ?), ({type T = Int} : ?)] == [({type T = ?} : ?), ({type T = Bool} : ?)]",
          "({type F(a) = a} : ?) == ({type F(a) = Int} : ?)",
          "({type F = Int} : ?) == ({type F(a) = Int} : ?)",
          "({type T = Int} : ?) == ({type U = Int} : ?)",
          "({} : ?) == (({} : ?) : { let x : Int })",
        ],
        ~f=check_incomparable,
      );
      List.iter(
        [
          {|let m = {type U=Int;type T=U} in (m:?) == ({type U=Int;type T=Int}:?)|},
          {|({type T=Int;type T=Bool}:?) == ({type T=Bool}:?)|},
          {|({type T(a)=a}:?) == ({type T(b)=b}:?)|},
          {|let f=fun (m:{let x:Int}) -> ({type P=proof_of m.x==1 end}:?) in let v=f({let x=1}) in v==v|},
          {|let f=fun (x:Int) -> ({type T={?}}:?) in let v=f(1) in v==v|},
          {|let f=fun (x:Int) -> ({type T={let x:Int;?}}:?) in f(1)==f(2)|},
          {|let f=fun (x:Int) -> ({type T={let x:Int;type U={?}}}:?) in f(1)==f(2)|},
          {|type S={?} in let f=fun (x:Int) -> ({type T=S}:?) in f(1)==f(2)|},
          {|type S={?} in ({type T=S}:?)==({type T=S}:?)|},
          {|({type T=Int}:?) == ({type T=?}:?)|},
          {|let x = {type T=Int} in ((x : ?) : {type T=Int}) == x|},
          {|({type T=Int;let x=1}:?) == ({type T=Int;let x=1}:?)|},
          {|({type T=Int->Int;let x=1}:?) == ({type T=Int->Int;let x=1}:?)|},
          "({type T = Int; type U = Bool} : ?) == ({type U = Bool; type T = Int} : ?)",
        ],
        ~f=check_results(~expected="true"),
      );
      check_results(
        ~expected="false",
        "({type T=Int;let x=1}:?) == ({type T=Int;let x=2}:?)",
      );
    },
  );

let test_payload_equality =
  test_case(
    "Equality checks the arguments of each constructor, even under ?",
    `Quick,
    () => {
      List.iter(
        [
          {|type S=+A(?) in A({type T=Int}) == A({type T=Bool})|},
          {|type S=+A(?) in A(({}:?):{let x:Int}) == A({})|},
          {|type S=+A(?) in [A({type T=Int})] == [A({type T=Bool})]|},
          {|type S=+A(?) in { let v = A({type T=Int}) } == { let v = A({type T=Bool}) }|},
          {|type S=+A(?) in A([{type T=Int}]) == A([{type T=Bool}])|},
          {|type S=+A(?) + B in [A({type T=Int}),B] == [B,A({type T=Bool})]|},
          {|type S=+A(?) + B in [(A({type T=Int}),3),(B,2)] == [(B,3),(A({type T=Bool}),2)]|},
          {|type S=+A(?) in A((1,{type T=Int})) == A((1,{}))|},
        ],
        ~f=check_incomparable,
      );
      /* Differing lengths and tags can still settle a comparison
         without inspecting ordinary arguments at an unknown type. */
      check_results(
        ~expected="false",
        "type S=+A(?) in [A(1), A(true)] == []",
      );
      check_results(
        ~expected="false",
        "type S=+A(?) + B in [A(1),B] == [B,A(true)]",
      );
      check_results(
        ~expected="true",
        "type S=+A(?) in A({type T=Int}) == A({type T=Int})",
      );
      check_results(
        ~expected="false",
        "type S=+A(?) + B(?) in A({type T=Int}) == B({type T=Bool})",
      );
    },
  );

let test_equal_module_values =
  test_case("Equal module values are equal", `Quick, () =>
    parse_and_evaluate_test(
      "true",
      {|let m = { let name = ""; let age = 3 } in m == m|},
    )
  );

let test_module_equality_matches_members_by_name =
  test_case("Module equality matches members by name", `Quick, () =>
    parse_and_evaluate_test(
      "true",
      {|{ let x = 1; let y = 2 } == { let y = 2; let x = 1 }|},
    )
  );

let test_differing_module_values =
  test_case("Module values with a differing member are not equal", `Quick, () =>
    parse_and_evaluate_test(
      "false",
      {|{ let x = 1; let y = 2 } == { let x = 1; let y = 3 }|},
    )
  );

/* Check the full interface after every displayed step, not just runtime
   value equality (which deliberately ignores manifest type members). */
let check_module_steps = code => {
  open Language;
  let synth = e => {
    let (map, _) =
      Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e);
    check(
      list(string),
      "no static errors in " ++ QCheck_Util.show_core_exp(e),
      [],
      Haz3lcore.ErrorPrint.all(map),
    );
    switch (Statics.Map.lookup_exp(Exp.rep_id(e), map)) {
    | Some({ ana, elab_syn_ty: ty, ctx, _ }) =>
      Typ.match_synswitch(ana, ty) |> Typ.normalize(ctx) |> Typ.all_ids_temp
    | None => fail("missing root type")
    };
  };
  let source = parse_exp(code);
  let expected = synth(source);
  let elaborated = elaborate(source);
  let check_type = e =>
    check(
      Alcotest.testable(
        (fmt, t) =>
          Format.pp_print_string(fmt, QCheck_Util.show_core_typ(t)),
        Typ.equal_up_to_aliases(Ctx.empty),
      ),
      "full interface of " ++ QCheck_Util.show_core_exp(e),
      expected,
      synth(e),
    );
  let rec steps = (fuel, e) => {
    check_type(e);
    switch (single_step(e)) {
    | None => e
    | Some(next) =>
      if (fuel == 0) {
        fail("module stepping did not finish");
      };
      steps(fuel - 1, next);
    };
  };
  let stepped = steps(100, elaborated);
  let evaluated = evaluate(elaborated);
  check_type(evaluated);
  check(dhexp_typ, "evaluator agrees with stepper", stepped, evaluated);
};

let retained_module_interfaces =
  List.map(
    [
      "let m=1 in {type P=proof_of let m={type T=Bool} in (true:m.T) end}",
      "let m=1 in {type P=proof_of (fun (m:{type T=Bool}) -> (true:m.T))({type T=Bool}) end}",
      "let x=1 in {type P=proof_of let n:{type T=Bool;let y:T}=? in n.y end}",
      "let m=1 in {type P=proof_of let m={type T=Bool} in let n:{let y:m.T;module m:{type T=Int};let z:m.T}=? in n.y end}",
      "({type P=proof_of let m={module A={type T=Bool}} in (true:(m).A.T) end;let y=1}:{type P=proof_of let k={module A={type T=Bool}} in (true:(k).A.T) end;let y:Int}).y",
      "({type P=proof_of let m={type T=Bool} in (true:m.T) end;let y=1}:?:{type P=proof_of let n={type T=Bool} in (true:n.T) end;let y:Int}).y",
      "({?;type T(a)=(slot=(key=a,extra=Bool),tail=[T(a)]);let x:T(Int)..slot..key=1}:{type T(a)=(slot=(key=a,extra=Bool),tail=[T(a)]);let x:T(Int)..slot..key;?})",
      "({ type T(a)=(x=a);let x=1 }:{type T(a)=(x=a);let x:T(Int)..x})",
      "({module I={type T(a)=(x=a)};let x=1 }:{module I:{type T(a)=(x=a)};let x:I.T(Int)..x})",
      "({type T(a)=(x=a); type U=T(Bool)..x;let y=true}:{type T(a)=(x=a); type U=T(Bool)..x;let y:U})",
      "({type T(a)=(x=a); module N={let y=true}}:{type T(a)=(x=a);module N:{let y:T(Bool)..x}})",
      "let v : {type T(a)=(x=a);let x:T(Int)..x} = {type T(a)=(x=a); let x=1} in v.x",
      "fun (v : {type T(a)=(x=a);let x:T(Int)..x}) -> v.x",
      "{ ?; let x = 1 } : { let x : Int; ? }",
      "{ let x = 1; ? } : { let x : Int; ? }",
      "{ ?; type T = Int } : { type T = Int; ? }",
      "{ type T = Int; ? } : { type T = Int; ? }",
      "let m : { let x : Int; ? } = { ?; let x = 1 } in m.x",
      "{type T = Int; let x : T = 1 + 1}",
      "type A = Int in {type T = A; let x : T = 1 + 1}",
      "{type T = Int; type U = T; type T = Bool; let x : U = 1 + 1}",
      "{module N = {type T = Int; let x : T = 1 + 1}}",
      "({type T = Int; let x = 1 + 1} : {type T = Int; let x : T})",
      "{type T = Int; let x = 1 + 1; type U = T}",
    ],
    ~f=code =>
    test_case("Each step keeps the interface of " ++ code, `Quick, () =>
      check_module_steps(code)
    )
  );

let retained_type_visibility =
  test_case(
    "type members survive evaluation and sealing",
    `Quick,
    () => {
      List.iter(
        [
          ("{type T = Int}", "type T = Int"),
          ("(typfun A -> {type T = A})@<Int>", "type T = Int"),
          ("module M = {type T = Int} in {type U = M.T}", "type U = Int"),
          ("type A = Int in {type T = A}", "type T = Int"),
          (
            "({type T = Int; let x = 1} : {type T = Int; let x : T})",
            "type T = Int",
          ),
          (
            "({type T = Int; type Hidden = Bool; let x = 1} : {type T = Int; let x : T; ?})",
            "type Hidden = Bool",
          ),
        ],
        ~f=((code, member)) => {
          let actual =
            evaluate(elaborate(parse_exp(code)))
            |> QCheck_Util.show_core_exp;
          check(
            bool,
            "visible member in " ++ actual,
            true,
            String.is_substring(actual, ~substring=member),
          );
        },
      );
      let sealed =
        evaluate(
          elaborate(
            parse_exp(
              "({type T = Int; type Hidden = Bool; let x = 1} : {type T = Int; let x : T})",
            ),
          ),
        )
        |> QCheck_Util.show_core_exp;
      check(
        bool,
        "sealing hides unexported type",
        false,
        String.is_substring(sealed, ~substring="Hidden"),
      );
    },
  );

/* https://github.com/hazelgrove/hazel/pull/2493#issuecomment-7533270296 */
let retained_type_stepper_regression =
  test_case(
    "module type survives substitution into a signature annotation",
    `Quick,
    () => {
      let code = {|let x = {type T = Int} in
let y : {type T = Int} = x in
x;
let f = fun (m : {type T = Int}) ->
  let z : m.T = 3 in z
in f(y)|};
      check_module_steps(code);
      parse_and_evaluate_test("3", code);
    },
  );

/* A member's written type is checked when the program runs, as any annotation
   is: a value of unknown type that is not of it stops where it is given, by both
   the evaluator and the stepper. */
let test_member_annotation_is_checked =
  test_case("A member's annotation is checked at run time", `Quick, () =>
    List.iter(
      ~f=
        code => {
          check(
            string,
            code,
            "true:Int + 1",
            printed_with_ascriptions(parse_and_evaluate(code)),
          );
          switch (full_small_step_reduction(elaborate(parse_exp(code)))) {
          | LimitedCompleted((result, _)) =>
            check(
              string,
              "step by step, " ++ code,
              "true:Int + 1",
              printed_with_ascriptions(result),
            )
          | StepLimitExceeded => Alcotest.fail("step limit exceeded")
          };
        },
      [
        {|module M = { let x : Int = (true : ?) } in M.x + 1|},
        {|let m = { let x : Int = (true : ?) } in m.x + 1|},
        {|module M : { let x : Int } = { let x : Int = (true : ?) } in M.x + 1|},
        {|module M : { let x : Int } = { let x = (true : ?) } in M.x + 1|},
        {|module M = { module N = { let x : Int = (true : ?) } } in M.N.x + 1|},
        {|module M : { module N : { let x : Int } } = { module N = { let x : Int = (true : ?) } } in M.N.x + 1|},
        {|module M = { module N : { let x : Int } = ({ let x = true } : ?) } in M.N.x + 1|},
        {|module M : { type T = Int; let x : T; let f : T -> Int } = { type T = Int; let x : T = (true : ?); let f = fun (x : T) -> x + 1 } in M.f(M.x)|},
        {|module M = { let (x : Int, y) = ((true : ?), 1) } in M.x + 1|},
        {|module M = { let f (x : Int) : Int = (true : ?) } in M.f(1) + 1|},
        {|module M = { let x : Int = (true : ?); let y = x + 1 } in M.y|},
        /* Written types on module bindings stay under wider signatures,
           parentheses, shadowing, and recursion (#2912). */
        {|module M : { let x : ? } = { let x : Int = (true : ?) } in M.x + 1|},
        {|{ let x : Int = (true : ?); let y = x + 1; let x = 2 }.y|},
        {|module M = { let (x : Int) = (true : ?) } in M.x + 1|},
        {|module M : { let x : Int } = { let (x : Int) = (true : ?) } in M.x + 1|},
        {|module M : { let f : ? } = { let f : Int -> Int = fun x -> if x == 0 then (true : ?) else f(x - 1) } in M.f(0) + 1|},
        {|module M : { let f : ? } = { let f(x : Int) : Int = (true : ?) } in M.f(1) + 1|},
        {|module M : { let f : ? -> ? } = { let f(x : Int) : Int = (true : ?) } in M.f(1) + 1|},
        {|module M : { let f : ? } = { let f(x : Int) = x + 1 } in M.f(true : ?)|},
        {|module M : { module N : ? } = { module N : { let x : Int } = ({ let x = true } : ?) } in M.N.x + 1|},
        {|module M : { module N : { let x : ? } } = { module N : { let x : Int } = ({ let x = true } : ?) } in M.N.x + 1|},
        {|module M = { let [x : Int] = [(true : ?)] } in M.x + 1|},
        {|module M = { let (x : Int) :: _ = [(true : ?)] } in M.x + 1|},
        {|module M = { let Some(x : Int) = Some(true : ?) } in M.x + 1|},
        {|module M : { let e : ?; let o : ? } = { let (e : Int -> Int, o : Int -> Int) = (fun n -> if n == 0 then (true : ?) else o(n - 1), fun n -> if n == 0 then 0 else e(n - 1)) } in M.e(0) + 1|},
      ],
    )
  );

/* Matt's #2912 cases: nested signature-ascribed module, junk in modules,
   inner ascriptions, and module-binder signature casts. */
let test_module_bindings_keep_written_types =
  test_case(
    "Module bindings keep their written types (#2912)",
    `Quick,
    () => {
      parse_and_evaluate_test(
        "{ let y = 2 }",
        {|module M = { module N : { let y : Int } = { let y = 2 } } in M.N|},
      );
      check(
        string,
        "an ascription inside an item's definition stays",
        "?:Int",
        printed_with_ascriptions(
          parse_and_evaluate(
            {|let m = { let y = (let z : Int = ? in z) } in m.y|},
          ),
        ),
      );
      List.iter(
        ~f=
          ((label, src)) =>
            check(
              string,
              label,
              {|"s":Int|},
              printed_with_ascriptions(parse_and_evaluate(src)),
            ),
        [
          (
            "module item signature casts the module",
            {|let m : ? = { let f = fun x -> "s" } in module N = { module M : { let f : Int -> Int } = m } in N.M.f(1)|},
          ),
          (
            "module ... in signature casts the module",
            {|let m : ? = { let f = fun x -> "s" } in module M : { let f : Int -> Int } = m in M.f(1)|},
          ),
        ],
      );
      /* Junk items in a module do not discard valid bindings around them. */
      parse_and_evaluate_test("2", {|{ let a = 1 x let b = 2 }.b|});
      parse_and_evaluate_test("1", {|{ let a = 1; x; let b = 2 }.a|});
      parse_and_evaluate_test("2", {|{ let a = 1; x; let b = 2 }.b|});
      check(
        bool,
        "{ module x = ? x + x } evaluates without crashing",
        true,
        {
          let _ = parse_and_evaluate({|{ module x = ? x + x }|});
          true;
        },
      );
    },
  );

/* #2912 property: every user-written pattern ascription on a module binding
   survives elaboration across full syntax. */
module ModuleBindingWrittenTypes = {
  open Language;

  /* Collect ids of every user-written `Pat.Asc` inside `ModLet`, `ModuleMod`,
     or `ModuleExp` binders in elaborated positions (excluding non-elaborated
     positions: `Typ`/`ProofOf`, `HintedTest`'s non-string hint, `MultiHole`'s
     non-`Exp` pieces, and `SugaredLet` function shorthands whose annotations
     desugar onto the synthesized `Fun` and body cast). */
  let user_module_pat_asc_ids = (e: Exp.t): list(Id.t) => {
    let found = ref([]);
    let collect_pat = (p: Pat.t) => {
      let _ =
        Pat.map_term(
          ~f_pat=
            (cont, p) => {
              switch (p.term) {
              | Asc(_, _) => found := [Pat.rep_id(p), ...found^]
              /* Any other pattern form is not an ascription. */
              | _ => ()
              };
              cont(p);
            },
          p,
        );
      ();
    };
    let rec collect_mpat = (mp: MPat.t) =>
      switch (mp.term) {
      | Asc(inner, _) =>
        found := [MPat.rep_id(mp), ...found^];
        collect_mpat(inner);
      | Var(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => ()
      };
    let rec walk = (e: Exp.t) => {
      let _ =
        Exp.map_term(
          ~f_typ=(_, t) => t,
          ~f_rul=(_, r) => r,
          ~f_mod=
            (cont, m) =>
              switch (m.term) {
              | MultiHole(tms) =>
                List.iter(tms, ~f=tm =>
                  switch (tm) {
                  | Grammar.Exp(sub) => walk(sub)
                  /* Only expression pieces of a MultiHole are elaborated. */
                  | _ => ()
                  }
                );
                m;
              /* Every other module item is traversed normally. */
              | _ => cont(m)
              },
          ~f_exp=
            (cont, e) =>
              switch (e.term) {
              | HintedTest(body, _hint) =>
                walk(body);
                e;
              | MultiHole(tms) =>
                List.iter(tms, ~f=tm =>
                  switch (tm) {
                  | Grammar.Exp(sub) => walk(sub)
                  /* Only expression pieces of a MultiHole are elaborated. */
                  | _ => ()
                  }
                );
                e;
              | ModuleExp(mp, _, _) =>
                collect_mpat(mp);
                cont(e);
              | Module(items) =>
                List.iter(items, ~f=(item: Mod.t) =>
                  switch (item.term) {
                  | ModLet(p, def) =>
                    let (p', _) = SugaredLet.desugar(p, def);
                    if (phys_equal(p, p')) {
                      collect_pat(p);
                    };
                  | ModRenamed(_, p, _) => collect_pat(p)
                  | ModuleMod(mp, _) => collect_mpat(mp)
                  | ModVal(_)
                  | ModType(_)
                  | ModExp(_)
                  | Invalid(_)
                  | EmptyHole
                  | MultiHole(_) => ()
                  }
                );
                cont(e);
              /* Every other expression form is traversed normally. */
              | _ => cont(e)
              },
          e,
        );
      ();
    };
    walk(e);
    found^;
  };

  /* All `Pat.Asc` ids present anywhere in an elaborated expression. */
  let elaborated_pat_asc_ids = (elab: Exp.t): list(Id.t) => {
    let found = ref([]);
    let _ =
      Exp.map_term(
        ~f_pat=
          (cont, p) => {
            switch (p.term) {
            | Asc(_, _) => found := [Pat.rep_id(p), ...found^]
            /* Any other pattern form is not an ascription. */
            | _ => ()
            };
            cont(p);
          },
        elab,
      );
    found^;
  };

  /* Property: every user-written pattern ascription on a module binding
     survives elaboration (none is stripped). */
  let written_ascription_ids_survive = (e: Exp.t, elab: Exp.t): unit => {
    let expected = user_module_pat_asc_ids(e);
    if (!List.is_empty(expected)) {
      let actual = elaborated_pat_asc_ids(elab);
      let missing =
        List.filter(expected, ~f=id =>
          !List.mem(actual, id, ~equal=Id.equal)
        );
      if (!List.is_empty(missing)) {
        QCheck.Test.fail_reportf(
          "[written_ascription_ids_survive] stripped %d of %d user-written module pattern ascription(s) in:\n%s\nelab:\n%s",
          List.length(missing),
          List.length(expected),
          QCheck_Util.show_core_exp(e),
          QCheck_Util.show_core_exp(elab),
        );
      };
    };
  };

  /* Property: re-checking the elaborated module yields a type consistent with
     the original program's type. */
  let elaboration_keeps_consistent_type =
      (m_user: Statics.Map.t, e: Exp.t, elab: Exp.t): unit => {
    let ty_of = (m, exp) =>
      switch (Statics.Map.lookup(Exp.rep_id(exp), m)) {
      | Some(Info.InfoExp({ ctx, ana, elab_syn_ty, _ })) =>
        Some(
          Typ.match_synswitch(ana, elab_syn_ty)
          |> Typ.normalize(ctx)
          |> Typ.all_ids_temp,
        )
      /* Non-expression or missing root info has no expression type to compare. */
      | _ => None
      };
    switch (ty_of(m_user, e)) {
    | None => ()
    | Some(user_ty) =>
      let (m_elab, _) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(None), elab);
      switch (ty_of(m_elab, elab)) {
      | None => ()
      | Some(elab_ty) =>
        if (!Typ.is_consistent(Ctx.empty, user_ty, elab_ty)) {
          QCheck.Test.fail_reportf(
            "[elaboration_keeps_consistent_type] program type %s disagrees with elaboration type %s in:\n%s",
            QCheck_Util.show_core_typ(user_ty),
            QCheck_Util.show_core_typ(elab_ty),
            QCheck_Util.show_core_exp(e),
          );
        }
      };
    };
  };

  /* Inject a module binding with a written type annotation around an arbitrary
     full-syntax expression so direct, signature-ascribed, shadowed, and
     punned modules are all exercised. */
  let wrap_with_annotated_module = (e: Exp.t, variant: int): Exp.t => {
    open IdTagged.FreshGrammar;
    let ty_int = Typ.int();
    let ty_unknown = Typ.unknown(Internal);
    let sig_open =
      Language.Typ.fresh(
        Sig(Open([Sig.sig_let(Pat.asc(Pat.var("x"), ty_unknown))])),
      );
    let sig_int =
      Language.Typ.fresh(
        Sig(Open([Sig.sig_let(Pat.asc(Pat.var("x"), ty_int))])),
      );
    switch (variant mod 6) {
    | 0 =>
      /* Bare module with user-written ascription on binding */
      Exp.module_([
        Mod.mod_let(Pat.asc(Pat.var("x"), ty_int), e),
        Mod.mod_let(Pat.var("y"), Exp.var("x")),
      ])
    | 1 =>
      /* Signature-ascribed module whose outer sig is wider (`?`) than inner */
      Exp.module_exp(
        MPat.asc(MPat.var("M"), sig_open),
        Exp.module_([Mod.mod_let(Pat.asc(Pat.var("x"), ty_int), e)]),
        Exp.dot(Exp.var("M"), Label.label("x")),
      )
    | 2 =>
      /* Nested signature-ascribed module with matching outer sig */
      Exp.module_exp(
        MPat.var("Outer"),
        Exp.module_([
          Mod.module_mod(
            MPat.asc(MPat.var("Inner"), sig_int),
            Exp.module_([
              Mod.mod_let(Pat.parens(Pat.asc(Pat.var("x"), ty_int)), e),
            ]),
          ),
        ]),
        Exp.dot(
          Exp.dot(Exp.var("Outer"), Label.label("Inner")),
          Label.label("x"),
        ),
      )
    | 3 =>
      /* Tuple pattern ascription inside a module */
      Exp.module_([
        Mod.mod_let(
          Pat.tuple([Pat.asc(Pat.var("x"), ty_int), Pat.var("rest")]),
          Exp.tuple([e, Exp.int(1)]),
        ),
      ])
    | 4 =>
      /* Shadowed binding with written ascription */
      Exp.module_([
        Mod.mod_let(Pat.asc(Pat.var("x"), ty_int), e),
        Mod.mod_let(Pat.var("y"), Exp.var("x")),
        Mod.mod_let(Pat.var("x"), Exp.int(2)),
      ])
    | _ =>
      /* Punned member inside a module (`{ module y = (y = e) }`) */
      Exp.module_([
        Mod.module_mod(
          MPat.asc(
            MPat.var("y"),
            Typ.prod_entries([TupleEntry.labeled("y", ty_int)]),
          ),
          Exp.tuple_entries([TupleEntry.labeled("y", e)]),
        ),
      ])
    };
  };

  let slow_exp_arb = () => {
    let full = QCheck_Util.arb_exp_full(~loose_rules=true, ());
    let sized = QCheck_Util.arb_exp(~minimal_idents=true, 30);
    let progs =
      Programs.arb({
        ...Programs.running,
        shadows: true,
        size: 2,
      });
    QCheck.make(
      ~print=QCheck_Util.show_core_exp,
      QCheck.Gen.oneof_weighted([
        (2, full.gen),
        (2, sized.gen),
        (1, progs.gen),
      ]),
    );
  };

  let case_arb = (exp_arb: QCheck.arbitrary(Exp.t)) =>
    QCheck.make(
      ~print=QCheck_Util.show_core_exp,
      QCheck.Gen.(
        pair(exp_arb.gen, int_bound(6))
        |> map(((e, v)) =>
             v == 6 && !List.is_empty(user_module_pat_asc_ids(e))
               ? e : wrap_with_annotated_module(e, v)
           )
      ),
    );

  let laws = {
    let checked_asc =
      QuickAndSlow.aim(~minimum=400, "checked a written module ascription");
    let nested_sig =
      QuickAndSlow.aim(~minimum=100, "checked under an enclosing signature");
    let quick_cases =
      case_arb(QCheck_Util.arb_exp(~minimal_idents=true, 20));
    let slow_cases =
      QuickAndSlow.is_quick_run ? quick_cases : case_arb(slow_exp_arb());
    QuickAndSlow.law(
      ~quick=25,
      ~count=500,
      ~slow_cases,
      ~aims=[checked_asc, nested_sig],
      "Module bindings keep their written pattern ascriptions across full syntax",
      quick_cases,
      e => {
        let asc_ids = user_module_pat_asc_ids(e);
        if (!List.is_empty(asc_ids)) {
          QuickAndSlow.reach(checked_asc);
        };
        if (List.length(asc_ids) >= 2) {
          QuickAndSlow.reach(nested_sig);
        };
        let (m_user, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e);
        written_ascription_ids_survive(e, elab);
        elaboration_keeps_consistent_type(m_user, e, elab);
        true;
      },
    );
  };
};

/* #3695. A repeated declaration gets a mark, but it does not take an
   extra slot in the module or displace the name that follows it. */
let repeated_signature_member =
  test_case("A repeated name leaves the other members in place", `Quick, () =>
    List.iter(
      [
        {|module M : { let x : Int; let x : Int; let y : Int } = { let x = 1; let x = 2; let y = 3 } in M.y|},
        {|module M : { let x : Int; let x : Int; let y : Int } = { let y = 3; let x = 1 } in (fun m -> m.y)(M)|},
        {|module M : { module N : {}; module N : {}; let y : Int } = { module N = {}; let y = 3 } in module A = M in A.y|},
        {|module M : { type T = Int; type T = Int; let y : T } = { type T = Int; let y = 3 } in M.y|},
      ],
      ~f=source => {
        parse_and_evaluate_test("3", source);
        stepper_agrees(source);
      },
    )
  );

let test_hole_signature_sealed_at_branch_meet =
  test_case(
    "A module typed with a hole signature is sealed when merged with a closed signature",
    `Quick,
    () =>
    parse_and_evaluate_test(
      "true",
      "let w : { let x : Int; ? } = { let x = 1; let y = fun a -> a } in (if true then w else { let x = 1 }) == { let x = 1 }",
    )
  );

let tests = (
  "Evaluator.Modules",
  [
    repeated_signature_member,
    test_hole_signature_sealed_at_branch_meet,
    test_member_annotation_is_checked,
    test_module_bindings_keep_written_types,
    retained_type_stepper_regression,
    retained_type_visibility,
    test_empty_module,
    test_type_member_equality,
    test_payload_equality,
    test_equal_module_values,
    printed_captures,
    proof_casts,
    test_hole_inputs,
    test_module_equality_matches_members_by_name,
    test_differing_module_values,
    test_single_binding,
    test_multiple_bindings,
    test_shadowing,
    test_shadowing_keeps_last_position,
    test_module_access,
    test_bound_module_member_access,
    test_bare_expression,
    test_hole_binder,
    test_module_with_function,
    test_module_with_shorthand_function,
    test_module_shorthand_under_signature,
    test_sequential_bindings,
    test_type_alias,
    test_type_member_proof_of_substituted,
    /* Elaborated at the later `B`'s type, the value would be cast to it. */
    test_case(
      "Constructors of a sum named again after they are reused", `Quick, () =>
      parse_and_evaluate_test(
        "3",
        {|module M = { type T = + A + B(Int) } in type V = + B(Bool) in type U = M.T in case B(3) | A => 0 | B(n) => n end|},
      )
    ),
    test_case(
      "The definition of an item keeps the casts of its annotations",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "(true : Int)",
        {|module M = { let y = let x : Int = (true : ?) in x } in M.y|},
      )
    ),
    test_pattern_binding,
    test_function_member_applied,
    test_member_rebound_after_stuck_item,
    test_member_before_stuck_item,
    test_hole_item_stays,
    test_quoted_alias,
    test_manifest_holes,
    test_casts_through_unknown,
    test_signature_name_holes,
    test_hole_items_through_unknown,
    test_nested_modules_through_unknown,
    test_case(
      "The result type supplies the family at an explicit type application",
      `Quick,
      () => {
        check_results(
          ~expected="Box(5)",
          {|module M = { type Box(a) = + Box(a) } in let x : M.Box(Int) = Box@<Int>(5) in x|},
        );
        check_results(
          ~expected="Empty",
          {|module M = { type Opt(a) = + Empty + Full(a) } in let x : M.Opt(Int) = Empty@<Int> in x|},
        );
        check_results(
          ~expected="Node(Leaf(1), Leaf(2))",
          {|module M = { type Tree(a) = + Leaf(a) + Node(Tree(a), Tree(a)) } in let x : M.Tree(Int) = Node@<Int>(Leaf(1), Leaf@<Int>(2)) in x|},
        );
      },
    ),
    test_modules_in_sums,
    test_unknown_beside_modules_in_sums,
    test_functions_of_modules_through_unknown,
    test_names_in_items_that_do_not_run,
    test_module_item_prints_as_one,
    test_module_definition_prints_as_one,
    test_hole_item_annotation_closed,
    test_case("Nested modules", `Quick, () => {
      parse_and_evaluate_test(
        "{ let m = { let y = 1 } }",
        {|{ let m = { let y = 1 } }|},
      )
    }),
    /* Module keyword tests */
    test_module_keyword_lowercase,
    test_module_keyword_capitalized,
    test_module_keyword_in_mod,
    test_nested_module_keyword,
    test_module_keyword_annotated,
    test_module_keyword_sig_annotated,
    test_module_in_sig,
    test_module_of_one_value,
    test_sig_type_member_retained,
    test_sealing_drops_extras,
    test_sealing_keeps_extras_under_a_signature_hole,
    test_signature_hole_member_projected,
    test_sealing_nested,
    test_pattern_binding_sealed,
    test_sealing_hole_item,
    test_sealing_keeps_shadowed_type_mention,
    test_sealing_leaves_sub_module_types,
    test_sealing_leaves_sub_module_types_under_a_hole,
    test_sealing_leaves_outside_values,
    test_sealed_value_prints_shadowed_type_apart_from_member,
    test_sealing_inlines_chained_local_aliases,
    test_sealing_writes_out_exposed_type,
    test_sealing_with_hole_item_keeps_only_last_type_of_a_name,
    test_sealed_value_reads_back_without_capture,
  ]
  @ ModuleBindingWrittenTypes.laws
  @ retained_module_interfaces,
);
