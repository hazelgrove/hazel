open Language;
open Test_Statics_Prelude;
open FTemp;
open Typ;

/* fun x : Int -> let f1 = fun x : Int -> ... in f1(x):
   n let-bound functions, each holding the next. Every let used to analyze
   its definition up to four times, so this took 4^n passes. NAME names
   the i-th function: helpers that all shadow one another (`go`) or a
   builtin (`length`) are as fast. */
let nested_function_lets = (~name=Printf.sprintf("f%d"), n) => {
  let rec go = i =>
    i > n
      ? "x"
      : Printf.sprintf(
          "let %s = fun x : Int -> %s in %s(x)",
          name(i),
          go(i + 1),
          name(i),
        );
  Printf.sprintf(
    "let %s = fun x : Int -> %s in %s(1)",
    name(0),
    go(1),
    name(0),
  );
};

let nested_lets_are_fast = (~name=?, what) =>
  Alcotest.test_case(
    Printf.sprintf("twelve nested %s check in a few seconds", what),
    `Quick,
    () => {
      let code = nested_function_lets(~name?, 12);
      let exp = parse_exp(code);
      let t0 = Stdlib.Sys.time();
      let s = statics(exp);
      let dt = Stdlib.Sys.time() -. t0;
      Alcotest.check(
        Alcotest.int,
        "no static errors",
        0,
        List.length(errors(s)),
      );
      Alcotest.check(
        Alcotest.option(testable_typ),
        "type",
        Some(int()),
        synthesized_type(s, exp),
      );
      /* It took over 300 s when each let analyzed its definition up to
         four times. */
      Alcotest.check(
        Alcotest.bool,
        Printf.sprintf("took %.1f s", dt),
        true,
        Float.(dt < 10.),
      );
    },
  );

/* The entry for NAME in the ctx at the one empty hole in CODE. */
let entry_at_hole = (code, name): option(Ctx.var_entry) => {
  let s = statics(parse_exp(code));
  let ctxs =
    Id.Map.fold(s, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
      switch (info) {
      | InfoExp({ user_term: { term: EmptyHole, _ }, ctx, _ }) => [
          ctx,
          ...acc,
        ]
      | _ => acc
      }
    );
  switch (ctxs) {
  | [ctx, ..._] => Ctx.lookup_var(ctx, name)
  | [] => Alcotest.fail("no hole in " ++ code)
  };
};

/* Inside its own definition, a let-bound function's name has the
   definition's synthesized type when the let is recursive (any function
   is, structurally), and is not in scope when it is not, whether or not
   the definition mentions it and whatever the name shadows. */
let binder_inside = (~var="foo", name, code, expected: option(string)) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.check(
      Alcotest.option(Alcotest.string),
      code,
      expected,
      entry_at_hole(code, var)
      |> Option.map(~f=(v: Ctx.var_entry) =>
           Language.Typ.pretty_print(v.typ)
         ),
    )
  );

let builtin_length_inside = (name, code) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let builtin =
        Ctx.lookup_var(Builtins.ctx_init(Some(Int)), "length")
        |> Option.map(~f=(v: Ctx.var_entry) => v.id);
      Alcotest.check(
        Alcotest.bool,
        code,
        true,
        Option.is_some(builtin)
        && Option.equal(
             Id.equal,
             builtin,
             entry_at_hole(code, "length")
             |> Option.map(~f=(v: Ctx.var_entry) => v.id),
           ),
      );
    },
  );

/* Every info inside a reused definition, and every pre-labeled info a
   label inference keeps, has its ctx repaired: the binder has its
   synthesized type at each of them, whatever kind of info it is. The
   definition binds x, so an info is inside it exactly when x is in its
   ctx. KINDS pins which kinds of info the program reaches. An expression
   cannot reach the others: statics records InfoMod only for misplaced
   module parts, a `module M = ...` overwrites its InfoMPat with the
   pattern of the let it expands to, and Secondary infos are never in
   the map. */
let binder_repaired_everywhere_inside = (name, code, kinds) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let rec infos = (info: Info.t) =>
        switch (info) {
        | InfoExp({
            label_inference:
              Some(SingletonLabelInference({ pre_labeled_info, _ })),
            _,
          }) => [
            (info, "exp"),
            ...infos(InfoExp(pre_labeled_info))
               |> List.map(~f=((i, _)) => (i, "pre_labeled_info")),
          ]
        | InfoPat({
            label_inference:
              Some(SingletonLabelInference({ pre_labeled_info, _ })),
            _,
          }) => [
            (info, "pat"),
            ...infos(InfoPat(pre_labeled_info))
               |> List.map(~f=((i, _)) => (i, "pre_labeled_info")),
          ]
        | InfoExp({
            label_inference: Some(MultiLabelInference(_)) | None,
            _,
          }) => [
            (info, "exp"),
          ]
        | InfoPat({
            label_inference: Some(MultiLabelInference(_)) | None,
            _,
          }) => [
            (info, "pat"),
          ]
        | InfoTyp(_) => [(info, "typ")]
        | InfoTPat(_) => [(info, "tpat")]
        | InfoMod(_) => [(info, "mod")]
        | InfoSig(_) => [(info, "sig")]
        | InfoMPat(_) => [(info, "mpat")]
        | Secondary(_) => [(info, "secondary")]
        | InfoDrv(_) => []
        };
      let inside =
        statics(parse_exp(code))
        |> Id.Map.data
        |> List.concat_map(~f=infos)
        |> List.filter(~f=((info, _)) =>
             Option.is_some(Ctx.lookup_var(Info.ctx_of(info), "x"))
           );
      let foo_types =
        List.map(inside, ~f=((info, _)) =>
          Ctx.lookup_var(Info.ctx_of(info), "foo")
          |> Option.map(~f=(v: Ctx.var_entry) =>
               Language.Typ.pretty_print(v.typ)
             )
        )
        |> List.dedup_and_sort(~compare=Option.compare(String.compare));
      Alcotest.check(
        Alcotest.list(Alcotest.option(Alcotest.string)),
        "foo's type at every info inside",
        [Some("Int -> Int")],
        foo_types,
      );
      Alcotest.check(
        Alcotest.list(Alcotest.string),
        "kinds of info inside",
        kinds,
        List.map(inside, ~f=snd)
        |> List.dedup_and_sort(~compare=String.compare),
      );
    },
  );

let fact = {|let fact = fun n -> if n == 0 then 1 else n * fact(n - 1) in fact(5)|};

let tests = (
  "Statics.Let",
  [
    synthesizes(
      "inexhaustive let synthesizes its body type (#1671)",
      {|let [x] = [1] in 1|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "exhaustive let synthesizes its body type",
      {|let x = [1] in 1|},
      Some(int()),
    ),
    synthesizes(
      "a recursive binding is bound at the type its definition has with the pattern at its own type",
      {|let f = fun x -> f in f|},
      Some(arrow(unknown(Internal), unknown(Internal))),
    ),
    fully_consistent_typecheck(
      "a recursive binding checks against an annotation its unrolling would not",
      {|let f = fun x -> f in let y : Int -> Int = f in y|},
      Some(arrow(int(), int())),
    ),
    fully_consistent_typecheck(
      "a let-bound function",
      {|let f = fun x -> x + 1 in f(2)|},
      Some(int()),
    ),
    Alcotest.test_case(
      "a let-bound function that calls itself is still recursive",
      `Quick,
      () => {
        let exp = parse_exp(fact);
        let (s, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        Alcotest.check(
          Alcotest.int,
          "no static errors",
          0,
          List.length(errors(s)),
        );
        Alcotest.check(
          Alcotest.option(testable_typ),
          "type",
          Some(int()),
          synthesized_type(s, exp),
        );
        Alcotest.check(
          Alcotest.bool,
          "elaborates to a fixpoint",
          true,
          String.is_substring(Language.Exp.show(elab), ~substring="FixF"),
        );
        Test_Evaluator_Prelude.evaluation_test(
          "fact(5)",
          parse_exp("120"),
          elab,
        );
      },
    ),
    fully_consistent_typecheck(
      "a let-bound function shadowing an earlier one",
      {|let f = fun x -> x in let f = fun y -> y + 1 in f(2)|},
      Some(int()),
    ),
    nested_lets_are_fast("let-bound functions"),
    nested_lets_are_fast(~name=_ => "go", "helpers all named go"),
    nested_lets_are_fast(
      ~name=_ => "length",
      "helpers all named length, a builtin",
    ),
    binder_inside(
      "inside its definition, a function has its synthesized type",
      "let foo = fun (x : Int) -> x + ? in foo(1)",
      Some("Int -> Int"),
    ),
    binder_inside(
      "inside its definition, an unannotated function has its synthesized type",
      "let foo = fun x -> 1 + ? in foo(1)",
      Some("? -> Int"),
    ),
    binder_inside(
      "inside its definition, a function shadowing another has its own type",
      "let foo = fun (b : Bool) -> b in let foo = fun (x : Int) -> x + ? in foo(1)",
      Some("Int -> Int"),
    ),
    binder_inside(
      ~var="length",
      "inside its definition, a function shadowing a builtin has its own type",
      "let length = fun (xs : [Int]) -> 1 + ? in length([1])",
      Some("[Int] -> Int"),
    ),
    binder_inside(
      "inside its definition, a non-recursive let's name is not in scope",
      "let foo : Int = fun x -> ? in 1",
      None,
    ),
    binder_inside(
      "inside its definition, a non-recursive let's name is the outer one",
      "let foo = fun (b : Bool) -> b in let foo : Int = fun x -> ? in 1",
      Some("Bool -> Bool"),
    ),
    builtin_length_inside(
      "a non-recursive let shadowing a builtin sees the builtin inside",
      "let length : Int = fun x -> ? in 1",
    ),
    binder_repaired_everywhere_inside(
      "inside its definition, every kind of info sees the function's type",
      {|let foo = fun (x : Int) ->
          let id = typfun A -> fun (y : A) -> y in
          module M = { type T = Int; let z : T = x } in
          let s : { let z : Int } = { let z = x } in
          let a = (a = x) in
          case (a = x) | 0 => id@<Int>(M.z) | _ => s.z + a end
        in foo(1)|},
      /* module items record their own infos (InfoMod) here */
      ["exp", "mod", "pat", "pre_labeled_info", "sig", "tpat", "typ"],
    ),
  ],
);
