open Language;
open Alcotest;

let exp = testable(Fmt.using(DHExp.show, Fmt.string), DHExp.fast_equal);

let find_hole_id = (e: Exp.t): option(Id.t) => {
  exception Found(Id.t);
  switch (
    Exp.map_term(
      ~f_pat=
        (continue, p) =>
          switch (p.term) {
          | EmptyHole => raise(Found(IdTagged.rep_id(p)))
          | _ => continue(p)
          },
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | EmptyHole => raise(Found(IdTagged.rep_id(e)))
          | _ => continue(e)
          },
      e,
    )
  ) {
  | exception (Found(id)) => Some(id)
  | _ => None
  };
};

/* The program with the form introduced at its first hole, and whether the
   context menu offers that there. */
let introduced = (before: string): (option(string), option(bool)) => {
  open Util.OptUtil.Syntax;
  open Haz3lcore;
  let at_hole = {
    let* zip = Parser.to_zipper(before, ~root=Exp);
    let MakeTerm.{ term: exp, term_data, _ } =
      MakeTerm.from_zip_for_sem(zip, ~root=Exp);
    let* hole_id = find_hole_id(exp);
    let* zip = Move.jump_to_side_of_id(Left, zip, hole_id);
    let* zip = Move.local(ByToken, Right, zip); // To get on the hole itself
    let* zip =
      Select.current_term(
        term_data,
        ~defs_exclude_bodies=false,
        ~case_rules=false,
        zip,
      );
    let (statics, elaborated) =
      Statics.mk(
        CoreSettings.on,
        Builtins.ctx_init(Some(Operators.default_mode)),
        exp,
      );
    Some((zip, statics, elaborated));
  };
  (
    {
      let* (zip, statics, _) = at_hole;
      let+ introduced =
        Introduce.introduce(
          Indicated.ci_of(zip, PageStatics.local(statics)),
          zip,
        );
      let zip =
        Settle.go(~was=zip, ~merge_tokens=false, introduced, ~root=Exp);
      Printer.of_zipper(~holes="?", zip);
    },
    {
      let+ (zip, info_map, elaborated) = at_hole;
      Web.ContextMenu.view(
        ~inject=_ => Ui_effect.Ignore,
        ~inject_menu=_ => Ui_effect.Ignore,
        ~syntax=CachedSyntax.init(zip),
        ~info_map=PageStatics.local(~elaborated, info_map),
        ~font_metrics=Web.FontMetrics.init,
        ~model=Web.ContextMenu.Model.opened,
        zip,
      )
      |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
      |> Virtual_dom_test_helpers.Node_helpers.inner_text
      |> Core.String.is_substring(~substring="Introduce");
    },
  );
};

let introduction_test = (before: string, expected: string) => {
  let (after, offered) = introduced(before);
  check(option(string), "Introduce", Some(expected), after);
  check(option(bool), "offered in the menu", Some(true), offered);
};
let no_introduction_test = (before: string) => {
  let (after, offered) = introduced(before);
  check(option(string), "Introduce at " ++ before, None, after);
  check(option(bool), "offered at " ++ before, Some(false), offered);
};

/* The type pattern with the caret right after what Introduce asks to put it
   after: a binder left to name, or else the body. */
let introduced_caret = (ty: Typ.t): option(string) =>
  Haz3lcore.Introduce.IntroduceExp.introduce(ty)
  |> Option.map(~f=((e: Exp.t, id, _)) =>
       switch (e.term) {
       | TypFun(tp, body, _) =>
         Id.equal(IdTagged.rep_id(body), id)
           ? "body"
           : (
             switch (
               List.findi(TPat.binders_of(tp), ~f=(_, b) =>
                 Id.equal(IdTagged.rep_id(b), id)
               )
             ) {
             | Some((i, _)) => "binder " ++ Int.to_string(i)
             | None => "elsewhere"
             }
           )
       /* The types asked about are all `poly` types. */
       | _ => fail("Introduce on a poly type writes a typfun")
       }
     );

let introduce_expression = (x: Typ.t): option(Exp.t) =>
  Haz3lcore.Introduce.IntroduceExp.introduce(
    Typ.head(Builtins.ctx_init(Some(Operators.default_mode)), x),
  )
  |> Option.map(~f=((a, _b, _c)) => a);

let tests =
  IdTagged.FreshGrammar.[
    (
      "Introduce.introduce_expression",
      [
        test_case("Arrow type", `Quick, () => {
          check(
            option(exp),
            "Function",
            Some(Exp.(fn(Pat.empty_hole(), empty_hole(), None, None))),
            introduce_expression(Typ.(arrow(int(), int()))),
          )
        }),
        test_case(
          "Product types",
          `Quick,
          () => {
            check(
              option(exp),
              "Cardinality 0",
              Some(Exp.(tuple([]))),
              introduce_expression(Typ.(prod([]))),
            );
            check(
              option(exp),
              "Cardinality 2",
              Some(Exp.(tuple([empty_hole(), empty_hole()]))),
              introduce_expression(Typ.(prod([int(), int()]))),
            );
            check(
              option(exp),
              "Cardinality 3",
              Some(Exp.(tuple([empty_hole(), empty_hole(), empty_hole()]))),
              introduce_expression(Typ.(prod([int(), int(), int()]))),
            );
            check(
              option(exp),
              "Cardinality 4",
              Some(
                Exp.(
                  tuple([
                    empty_hole(),
                    empty_hole(),
                    empty_hole(),
                    empty_hole(),
                  ])
                ),
              ),
              introduce_expression(Typ.(prod([int(), int(), int(), int()]))),
            );
            check(
              option(exp),
              "Cardinality 5",
              Some(
                Exp.(
                  tuple([
                    empty_hole(),
                    empty_hole(),
                    empty_hole(),
                    empty_hole(),
                    empty_hole(),
                  ])
                ),
              ),
              introduce_expression(
                Typ.(prod([int(), int(), int(), int(), int()])),
              ),
            );
          },
        ),
        test_case(
          "Labeled tuples",
          `Quick,
          () => {
            check(
              option(exp),
              "Singleton",
              Some(Exp.(tuple_entries([labeled("l", empty_hole())]))),
              introduce_expression(
                Typ.(prod_entries([labeled("l", int())])),
              ),
            );
            check(
              option(exp),
              "Multiple",
              Some(
                Exp.(
                  tuple_entries([
                    labeled("l", empty_hole()),
                    labeled("l2", empty_hole()),
                  ])
                ),
              ),
              introduce_expression(
                Typ.(
                  prod_entries([
                    labeled("l", int()),
                    labeled("l2", string()),
                  ])
                ),
              ),
            );
          },
        ),
        test_case("Singleton Variant", `Quick, () => {
          check(
            option(exp),
            "Function",
            Some(Exp.(constructor("A", None))),
            introduce_expression(
              Typ.(
                sum([Variant("A", ConstructorMap.empty_variant_ann, None)])
              ),
            ),
          )
        }),
        test_case("Type fun", `Quick, () => {
          check(
            option(exp),
            "Function",
            Some(Exp.(typ_fun(TPat.var("a"), empty_hole(), None))),
            introduce_expression(Typ.(poly(TPat.var("a"), var("a")))),
          )
        }),
        test_case(
          "The caret after a type function's first hole",
          `Quick,
          () => {
            check(
              option(string),
              "all binders named",
              Some("body"),
              introduced_caret(
                Typ.(poly(TPat.(tuple([var("a"), var("b")])), var("a"))),
              ),
            );
            check(
              option(string),
              "the second binder unnamed",
              Some("binder 1"),
              introduced_caret(
                Typ.(
                  poly(TPat.(tuple([var("a"), empty_hole()])), var("a"))
                ),
              ),
            );
          },
        ),
        test_case("String", `Quick, () => {
          check(
            option(exp),
            "String",
            Some(Exp.(string(""))),
            introduce_expression(Typ.string()),
          )
        }),
        test_case("List", `Quick, () => {
          check(
            option(exp),
            "List",
            Some(Exp.(list_lit(~ty=Language.Typ.unsettled, []))),
            introduce_expression(Typ.(list(int()))),
          )
        }),
        test_case(
          "Duplicate labels in product",
          `Quick,
          () => {
            let duplicate_prod =
              Typ.(
                prod_entries([labeled("a", int()), labeled("a", string())])
              );
            check(
              option(exp),
              "An entry each, without the label",
              Some(Exp.(tuple([empty_hole(), empty_hole()]))),
              introduce_expression(duplicate_prod),
            );
          },
        ),
      ],
    ),
    (
      "Introduce.introduce.expression",
      [
        test_case(
          "Keep the space represented by a hole",
          `Quick,
          () => {
            let z =
              Test_Editing.mk_zipper("let f : Int -> Int = if true then¦else")
              |> Test_Editing.perform(_, [Insert(" "), Introduce]);
            let code = Haz3lcore.Printer.of_zipper(~holes="?", z);
            check(
              bool,
              "space after then",
              true,
              String.is_substring(code, ~substring="then fun"),
            );
          },
        ),
        test_case(
          "Function after a keyword",
          `Quick,
          () => {
            let before = "let f : Int -> Int = let y = 1 in";
            let z =
              Test_Editing.perform(
                Haz3lcore.Zipper.init(),
                Test_Editing.string_to_ltr_actions(before) @ [Introduce],
              );
            check(
              string,
              "separate words",
              before ++ " fun ? -> ?",
              Haz3lcore.Printer.of_zipper(~holes="?", z),
            );
          },
        ),
        test_case("Tuple", `Quick, () => {
          introduction_test(
            "let x : (Int, Int) =in x",
            "let x : (Int, Int) =(?, ?)in x",
          )
        }),
        test_case("Function", `Quick, () => {
          introduction_test(
            "let x : Int -> Int =in x",
            "let x : Int -> Int =fun ? -> ?in x",
          )
        }),
        test_case("Already parenthesized tuple", `Quick, () => {
          introduction_test(
            "let x : (Int, Int) = ( ) in x",
            "let x : (Int, Int) = (?, ? ) in x",
          )
        }),
        test_case("Nested tuple", `Quick, () => {
          introduction_test(
            "let x : (Int, (Int, Int)) = (1,  ) in x",
            "let x : (Int, (Int, Int)) = (1,(?, ?)  ) in x",
          )
        }),
        test_case("Explicit hole", `Quick, () => {
          introduction_test(
            "let x : (Int, Int) = ? in x",
            "let x : (Int, Int) = (?, ?) in x",
          )
        }),
        test_case(
          "Singleton variant",
          `Quick,
          () => {
            introduction_test("let x : +A = ? in x", "let x : +A = A in x");
            introduction_test(
              "let x : +B(Int) = ? in x",
              "let x : +B(Int) = B(?) in x",
            );
          },
        ),
        test_case(
          "Type function",
          `Quick,
          () => {
            introduction_test(
              "let f : poly a -> a -> a = ? in f",
              "let f : poly a -> a -> a = typfun a -> ? in f",
            );
            introduction_test(
              "let f : poly a, b -> (a, b) -> a = ? in f",
              "let f : poly a, b -> (a, b) -> a = typfun a, b -> ? in f",
            );
            introduction_test(
              "let f : poly (a, b) -> (a, b) -> a = ? in f",
              "let f : poly (a, b) -> (a, b) -> a = typfun a, b -> ? in f",
            );
            /* A binder named like a type variable in scope */
            introduction_test(
              "type a = Int in let f : poly a, b -> a = ? in f",
              "type a = Int in let f : poly a, b -> a = typfun a, b -> ? in f",
            );
          },
        ),
        test_case(
          "Recursive type",
          `Quick,
          () => {
            introduction_test(
              "type S = (Int, S) in let x : S = ? in x",
              "type S = (Int, S) in let x : S = (?, ?) in x",
            );
            introduction_test(
              "type F = Int -> F in let x : F = ? in x",
              "type F = Int -> F in let x : F = fun ? -> ? in x",
            );
            introduction_test(
              "let x : rec t -> (Int, t) = ? in x",
              "let x : rec t -> (Int, t) = (?, ?) in x",
            );
            introduction_test(
              "type W = +Wrap(W) in let x : W = ? in x",
              "type W = +Wrap(W) in let x : W = Wrap(?) in x",
            );
          },
        ),
      ],
    ),
    (
      "Introduce.introduce.pattern",
      [
        test_case(
          "Tuple Pattern",
          `Quick,
          () => {
            introduction_test(
              "let ? : () = () in 1",
              "let () : () = () in 1",
            );
            introduction_test(
              "let x : (Int, Int) -> Int = fun ? -> 1 in x",
              "let x : (Int, Int) -> Int = fun (?, ?) -> 1 in x",
            );
            introduction_test(
              "let x : (Int, (Int, Int)) -> Int = fun (a, ?) -> 1 in x",
              "let x : (Int, (Int, Int)) -> Int = fun (a, (?, ?)) -> 1 in x",
            );
          },
        ),
        test_case("Labeled tuple pattern", `Quick, () => {
          introduction_test(
            "let x : (a=Int, Int) -> Int = fun ? -> 1 in x",
            "let x : (a=Int, Int) -> Int = fun (a=?, ?) -> 1 in x",
          )
        }),
        test_case("Tuple Pattern already parenthesized", `Quick, () => {
          introduction_test(
            "let x : (Int, Int) -> Int = fun (?) -> 1 in x",
            "let x : (Int, Int) -> Int = fun (?, ?) -> 1 in x",
          )
        }),
        test_case(
          "Singleton Variant",
          `Quick,
          () => {
            introduction_test("let ? : +A = A in 1", "let A : +A = A in 1");
            introduction_test(
              "let ? : +A(Int) = A(1) in 1",
              "let A(?) : +A(Int) = A(1) in 1",
            );
          },
        ),
        test_case(
          "A pattern does not take apart what an implicit quantifier is around",
          `Quick,
          () =>
          no_introduction_test(
            "let p : (a -> a, Int) = (fun x -> x, 1) in case p | ? => 1 end",
          )
        ),
        test_case(
          "The type under implicit quantifiers (2955/F28)",
          `Quick,
          () => {
            introduction_test(
              "let id : a -> a = ? in id",
              "let id : a -> a = fun ? -> ? in id",
            );
            introduction_test(
              "let p : (a, b) = ? in p",
              "let p : (a, b) = (?, ?) in p",
            );
            introduction_test(
              "module M : { let id : a -> a } = { let id = ? } in M",
              "module M : { let id : a -> a } = { let id = fun ? -> ? } in M",
            );
            /* One that is written, if only in an alias, is still offered. */
            introduction_test(
              "type P = poly a -> a -> a in let f : P = ? in f",
              "type P = poly a -> a -> a in let f : P = typfun a -> ? in f",
            );
          },
        ),
        test_case(
          "Nothing is offered where the type under them has no form (2955/F34)",
          `Quick,
          () => {
            no_introduction_test("let x : a = ? in x");
            no_introduction_test("let x : Option(a) = ? in x");
          },
        ),
        test_case(
          "Recursive type",
          `Quick,
          () => {
            introduction_test(
              "type S = (Int, S) in let x : S -> Int = fun ? -> 1 in x",
              "type S = (Int, S) in let x : S -> Int = fun (?, ?) -> 1 in x",
            );
            introduction_test(
              "type W = +Wrap(W) in let x : W -> Int = fun ? -> 1 in x",
              "type W = +Wrap(W) in let x : W -> Int = fun Wrap(?) -> 1 in x",
            );
          },
        ),
      ],
    ),
  ];
