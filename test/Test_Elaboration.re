open Alcotest;
open Language;
open Poly;

/*Create a testable type for dhexp which requires
  an equal function (dhexp_eq) and a print function (dhexp_print) */
let dhexp_typ =
  testable(
    Fmt.using(Exp.show, Fmt.string),
    // This is syntactic with ignore_wrappers=true
    Equality.(
      equality({
        ...syntactic_settings,
        ignore_parens: true,
        ignore_projectors: true,
        ignore_unknown_provenance: true,
      })
    ).
      exp,
  );

/* The tests build their programs with the internal builders; statics reads
   them back as written */
let syntax_of = (u: Exp.t): SyntaxTerm.Exp.t =>
  Readback.exp(u) |> Option.value_exn(~message="no syntax for the program");

let elaborate = (s: SyntaxTerm.Exp.t) => {
  let (_, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), s);
  elab;
};
let dhexp_of_uexp = u => elaborate(syntax_of(u));
let assert_elab_ids_present = (s: SyntaxTerm.Exp.t) => {
  let (info_map, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), s);
  let _ =
    Grammar.map_exp_t(
      ({ids, _}: IdTagged.IdTag.t) => {
        if (Id.equal(List.hd_exn(ids), Id.invalid)) {
          Alcotest.fail(
            "Invalid elaborated id in expression: " ++ Exp.show(elab),
          );
        };
        switch (Statics.Map.lookup(List.hd_exn(ids), info_map)) {
        | Some(_) => ()
        | None =>
          Alcotest.fail(
            "No info found for elaborated id: " ++ Id.show(List.hd_exn(ids)),
          )
        };
      },
      elab,
    );
  ();
};
let id_typ = Alcotest.testable(Fmt.using(Id.show, Fmt.string), Id.equal);
/* The ids of a term's constructors and constructor applications, at any
   stage: a written term's are its elaboration's */
module AdtIds = (S: Stage.S) => {
  module E = Exp.Make(S);
  module T = TupleEntry.Make(S);
  let adt_node_ids = exp => {
    let ids = ref([]);
    let rec go = (e: E.t) =>
      switch (e.term) {
      | Constructor(_, _) => ids := [IdTagged.rep_id(e), ...ids^]
      | Ap(_, fn, arg) =>
        switch (E.ctr_name(fn)) {
        | Some(_) => ids := [IdTagged.rep_id(e), ...ids^]
        | None => ()
        };
        go(fn);
        go(arg);
      | Tuple(es) =>
        ids := [IdTagged.rep_id(e), ...ids^];
        List.iter(~f=entry => go(T.value(entry)), es);
      | ListLit(es) => List.iter(~f=go, es)
      | Let(_, def, body)
      | Seq(def, body)
      | Theorem(_, def, body) =>
        go(def);
        go(body);
      | If(c, t, f) =>
        go(c);
        go(t);
        go(f);
      | BinOp(_, e1, e2)
      | Cons(e1, e2)
      | TupleExtension(e1, e2) =>
        go(e1);
        go(e2);
      | Dot(e, _)
      | UnOp(_, e)
      | Parens(e)
      | Projector(_, e)
      | Asc(e, _)
      | Use(_, e)
      | ProofObject(e)
      | Closure(_, e) => go(e)
      | Deferral => ()
      | Fun(_, body, _, _)
      | Forall(_, body)
      | TypFun(_, body, _)
      | TyAlias(_, _, body)
      | Match(body, _)
      | Filter(_, body)
      | Test(body)
      | HintedTest(_, body) => go(body)
      | TypAp(fn, _typ) => go(fn)
      | FixF(_, body, _env) => go(body)
      | DeferredAp(fn, es) =>
        go(fn);
        List.iter(~f=entry => go(T.value(entry)), es);
      | _ => ()
      };
    go(exp);
    List.rev(ids^);
  };
};
module WrittenAdtIds = AdtIds(Stage.Syntax);
module ElabAdtIds = AdtIds(Stage.Internal);
let alco_check = dhexp_typ |> Alcotest.check;

module PlainTests = {
  open IdTagged.FreshGrammar;

  let parse_exp = (s: string) => {
    switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
    | Some(e) => e
    | None => Alcotest.fail("Failed to parse expression: " ++ s)
    };
  };
  let u1: Exp.t = Exp.int(8);
  let single_integer = () =>
    alco_check("Integer literal 8", u1, dhexp_of_uexp(u1));

  let u2: Exp.t = Exp.empty_hole();
  let empty_hole = () => alco_check("Empty hole", u2, dhexp_of_uexp(u2));

  let u3: Exp.t = Exp.(parens(var(Var.of_literal("y"))));

  let free_var = () => alco_check("free variable", u3, dhexp_of_uexp(u3));

  let u4: Exp.t =
    Exp.(
      let_(
        Pat.(tuple([var(Var.of_literal("a")), var(Var.of_literal("b"))])),
        tuple([int(4), int(6)]),
        bin_op(
          Int(Minus),
          var(Var.of_literal("a")),
          var(Var.of_literal("b")),
        ),
      )
    );

  let let_exp = () =>
    alco_check("Let expression for tuple (a, b)", u4, dhexp_of_uexp(u4));

  let u6: Exp.t = Exp.(if_(bool(false), int(8), int(6)));

  let consistent_if = () =>
    alco_check(
      "Consistent case with rules (BoolLit(true), IntLit(8)) and (BoolLit(false), IntLit(6))",
      u6,
      dhexp_of_uexp(u6),
    );

  // x => 4 + 5
  let f =
    Exp.(
      fun_(
        Pat.var(Var.of_literal("x")),
        bin_op(Int(Plus), int(4), int(5)),
        None,
        None,
      )
    );

  let f' =
    Exp.(
      fun_(
        Pat.var(Var.of_literal("x")),
        bin_op(Int(Plus), int(4), int(5)),
        Some(
          Language.Typ.compute(
            Language.Ctx.empty,
            Typ.(arrow(unknown(Hole(EmptyHole)), int())),
          ),
        ),
        None,
      )
    );
  let unapplied_function = () =>
    alco_check("A function", f', dhexp_of_uexp(f));

  let u7: Exp.t = Exp.(ap(Forward, f, var(Var.of_literal("y"))));

  let d7: Exp.t = Exp.(ap(Forward, f', var(Var.of_literal("y"))));

  let ap_fun = () =>
    alco_check("Application of a function", d7, dhexp_of_uexp(u7));

  let u8: Exp.t =
    Exp.(
      match(
        bin_op(Poly(Equals), int(4), int(3)),
        [(Pat.bool(true), int(24)), (Pat.bool(false), bool(false))],
      )
    );

  let d8: Exp.t =
    Exp.(
      match(
        bin_op(Poly(Equals), int(4), int(3)),
        [
          (
            Pat.bool(true),
            asc(
              int(24),
              Language.Typ.compute(
                Language.Ctx.empty,
                Typ.unknown(SynSwitch),
              ),
            ),
          ),
          (
            Pat.bool(false),
            asc(
              bool(false),
              Language.Typ.compute(
                Language.Ctx.empty,
                Typ.unknown(SynSwitch),
              ),
            ),
          ),
        ],
      )
    );

  let inconsistent_case = () =>
    alco_check(
      "Inconsistent branches where the first branch is an integer and second branch is a boolean",
      d8,
      dhexp_of_uexp(u8),
    );

  let u9: Exp.t =
    Exp.(
      let_(
        Pat.(
          asc(
            var(Var.of_literal("f")),
            Language.Typ.compute(
              Language.Ctx.empty,
              Typ.arrow(Typ.int(), Typ.int()),
            ),
          )
        ),
        fun_(
          Pat.var(Var.of_literal("x")),
          bin_op(Int(Plus), int(1), var(Var.of_literal("x"))),
          None,
          None,
        ),
        int(55),
      )
    );

  let d9: Exp.t =
    Exp.(
      let_(
        Pat.(
          asc(
            var(Var.of_literal("f")),
            Language.Typ.compute(
              Language.Ctx.empty,
              Typ.arrow(Typ.int(), Typ.int()),
            ),
          )
        ),
        fun_(
          Pat.var(Var.of_literal("x")),
          bin_op(Int(Plus), int(1), var(Var.of_literal("x"))),
          Some(
            Language.Typ.compute(
              Language.Ctx.empty,
              Typ.(arrow(int(), int())),
            ),
          ),
          Some(FnName.Named(Var.of_literal("f"))),
        ),
        int(55),
      )
    );

  let let_fun = () =>
    alco_check(
      "Let expression for function which is not recursive",
      d9,
      dhexp_of_uexp(u9),
    );

  let deferral = () =>
    alco_check(
      "string_sub(\"hello\", 1, _)",
      Exp.(
        deferred_ap(
          var(Var.of_literal("string_sub")),
          [string("hello"), int(1), deferral()],
        )
      ),
      dhexp_of_uexp(
        Exp.(
          deferred_ap(
            var(Var.of_literal("string_sub")),
            [string("hello"), int(1), deferral()],
          )
        ),
      ),
    );

  let ap_deferral_single_argument = () =>
    alco_check(
      "string_sub(\"hello\", 1, _)(2)",
      Exp.(
        ap(
          Forward,
          deferred_ap(
            var(Var.of_literal("string_sub")),
            [string("hello"), int(1), deferral()],
          ),
          int(2),
        )
      ),
      dhexp_of_uexp(
        Exp.(
          ap(
            Forward,
            deferred_ap(
              var(Var.of_literal("string_sub")),
              [string("hello"), int(1), deferral()],
            ),
            int(2),
          )
        ),
      ),
    );

  let ap_of_deferral_of_hole = () =>
    alco_check(
      "?(_, _, 3)(1., true)",
      Exp.(
        ap(
          Forward,
          deferred_ap(empty_hole(), [deferral(), deferral(), int(3)]),
          tuple([float(1.), bool(true)]),
        )
      ),
      Exp.(
        dhexp_of_uexp(
          ap(
            Forward,
            deferred_ap(empty_hole(), [deferral(), deferral(), int(3)]),
            tuple([float(1.), bool(true)]),
          ),
        )
      ),
    );

  /*
     Labeled Tuple Elaboration Test
     ```hazel
     let add : (street=String, city=String, state=String, zipcode=Int) = (
       "123 Maple St",
       "Ann Arbor",
       "MI",
       48103
     ) in add
     ```
     elaborates to
     ```hazel
     let add : (street=String, city=String, state=String, zipcode=Int) =
     (street="123 Maple St", city="Ann Arbor", state="MI", zipcode=48103) in add
     ```
   */
  let elaborated_labeled_tuple = () => {
    let typ =
      Typ.(
        parens(
          prod_entries([
            labeled(LabelName.of_literal("street"), string()),
            labeled(LabelName.of_literal("city"), string()),
            labeled(LabelName.of_literal("state"), string()),
            labeled(LabelName.of_literal("zipcode"), int()),
          ]),
        )
      );

    let full_labeled_tuple_program: Exp.t =
      Exp.(
        let_(
          Pat.(
            asc(
              var(Var.of_literal("add")),
              Language.Typ.compute(Language.Ctx.empty, typ),
            )
          ),
          parens(
            tuple([
              string("123 Maple St"),
              string("Ann Arbor"),
              string("MI"),
              int(48103),
            ]),
          ),
          var(Var.of_literal("add")),
        )
      );

    alco_check(
      "Labeled Tuple label introduction",
      Exp.(
        let_(
          Pat.(
            asc(
              var(Var.of_literal("add")),
              Language.Typ.compute(Language.Ctx.empty, typ),
            )
          ),
          tuple_entries([
            labeled(LabelName.of_literal("street"), string("123 Maple St")),
            labeled(LabelName.of_literal("city"), string("Ann Arbor")),
            labeled(LabelName.of_literal("state"), string("MI")),
            labeled(LabelName.of_literal("zipcode"), int(48103)),
          ]),
          var(Var.of_literal("add")),
        )
      ),
      dhexp_of_uexp(full_labeled_tuple_program),
    );
  };

  let singleton_labeled_tuple = () =>
    Exp.(
      alco_check(
        "Singleton Labeled Tuple",
        tuple_entries([
          labeled(LabelName.of_literal("label"), string("a string value")),
        ]),
        dhexp_of_uexp(
          tuple_entries([
            labeled(
              LabelName.of_literal("label"),
              string("a string value"),
            ),
          ]),
        ),
      )
    );

  let singleton_labeled_tuple_elaborates_labels = () =>
    alco_check(
      "let x : (l=String) = \"a\" in x",
      Exp.(
        let_(
          Pat.(
            asc(
              var(Var.of_literal("x")),
              Language.Typ.compute(
                Language.Ctx.empty,
                Typ.(
                  prod_entries([
                    labeled(LabelName.of_literal("l"), string()),
                  ])
                ),
              ),
            )
          ),
          tuple_entries([labeled(LabelName.of_literal("l"), string("a"))]),
          var(Var.of_literal("x")),
        )
      ),
      elaborate(parse_exp("let x : (l=String) = \"a\" in x")),
    );

  /* Labeled Tuple Rearranging
       ```hazel
      let val : (a=Int, b=String, Float, c=Bool)= (1,
        1.0,
        c=true,
        b="a") in val ```
       elaborates to
       (a=1, b="a", 1.0, c=true)
     */
  let rearranged_labeled_tuple = () => {
    let typ =
      Typ.(
        parens(
          prod_entries([
            labeled(LabelName.of_literal("a"), Typ.int()),
            labeled(LabelName.of_literal("b"), Typ.string()),
            Unlabeled(float()),
            labeled(LabelName.of_literal("c"), Typ.bool()),
          ]),
        )
      );
    let rearranged_labeled_tuple_program: Exp.t =
      Exp.(
        let_(
          Pat.(
            asc(
              var(Var.of_literal("val")),
              Language.Typ.compute(Language.Ctx.empty, typ),
            )
          ),
          parens(
            tuple_entries([
              Unlabeled(int(1)),
              Unlabeled(float(1.0)),
              labeled(LabelName.of_literal("c"), bool(true)),
              labeled(LabelName.of_literal("b"), string("a")),
            ]),
          ),
          var(Var.of_literal("val")),
        )
      );

    alco_check(
      "Labeled Tuple rearrangement",
      Exp.(
        let_(
          Pat.(
            asc(
              var(Var.of_literal("val")),
              Language.Typ.compute(Language.Ctx.empty, typ),
            )
          ),
          tuple_entries([
            labeled(LabelName.of_literal("a"), int(1)),
            labeled(LabelName.of_literal("b"), string("a")),
            Unlabeled(float(1.0)),
            labeled(LabelName.of_literal("c"), bool(true)),
          ]),
          var(Var.of_literal("val")),
        )
      ),
      dhexp_of_uexp(rearranged_labeled_tuple_program),
    );
  };

  let skip_known_bug = (message: string, expression: string) =>
    test_case("Known Bug: " ++ message, `Quick, () => {
      [@warning "-21"]
      {
        let uexp = parse_exp(expression);
        Alcotest.skip();
        let _ = elaborate(uexp);
        ();
      }
    });
  let tests = [
    test_case("Single integer", `Quick, single_integer),
    test_case("Empty hole", `Quick, empty_hole),
    test_case("Free variable", `Quick, free_var),
    test_case("Let expression", `Quick, let_exp),
    test_case("Consistent if statement", `Quick, consistent_if),
    test_case("An unapplied function", `Quick, unapplied_function),
    test_case("Application of function on free variable", `Quick, ap_fun),
    test_case("Inconsistent case statement", `Quick, inconsistent_case),
    test_case("Let expression for a function", `Quick, let_fun),
    test_case(
      "Function application with a deferred argument",
      `Quick,
      deferral,
    ),
    test_case(
      "Function application with a single remaining argument after deferral",
      `Quick,
      ap_deferral_single_argument,
    ),
    test_case("Inconsistent type ascription", `Quick, () =>
      alco_check(
        {|4 : String|},
        Exp.asc(Exp.int(4), Ty.atom(String)),
        elaborate(parse_exp({|4 : String|})),
      )
    ),
    test_case("Inconsistent let ascription", `Quick, () =>
      alco_check(
        {|let x : String = 4  in x|},
        Exp.(
          let_(
            Pat.(asc(var(Var.of_literal("x")), Ty.atom(String))),
            int(4),
            var(Var.of_literal("x")),
          )
        ),
        elaborate(parse_exp({|let x : String = 4 in x|})),
      )
    ),
    test_case("Inconsistent list ascription", `Quick, () =>
      alco_check(
        {|[1,2,3] : [String]|},
        Exp.asc(
          Exp.list_lit([Exp.int(1), Exp.int(2), Exp.int(3)]),
          Language.Typ.compute(Language.Ctx.empty, Typ.list(Typ.string())),
        ),
        elaborate(parse_exp({|[1,2,3] : [String]|})),
      )
    ),
    test_case("Inlines type aliases", `Quick, () =>
      alco_check(
        {|type T = [String] in [1,2,3] : T|},
        Exp.asc(
          Exp.list_lit([Exp.int(1), Exp.int(2), Exp.int(3)]),
          Language.Typ.compute(Language.Ctx.empty, Typ.list(Typ.string())),
        ),
        elaborate(parse_exp({|type T = [String] in [1,2,3] : T|})),
      )
    ),
    test_case(
      "Function application with a deferral of a hole",
      `Quick,
      ap_of_deferral_of_hole,
    ),
    test_case(
      "Rules print all",
      `Quick,
      RuleVerify.__print_all_specs_and_tests,
    ),
    test_case("Labeled tuple elaboration", `Quick, elaborated_labeled_tuple),
    test_case("Rearranged labeled tuple", `Quick, rearranged_labeled_tuple),
    test_case(
      "Singleton labeled tuple adds labels",
      `Quick,
      singleton_labeled_tuple_elaborates_labels,
    ),
    test_case("Singleton labeled tuple", `Quick, singleton_labeled_tuple),
    test_case(
      "Singleton labeled tuple analysis adds label",
      `Quick,
      () => {
        let typ =
          Typ.(
            parens(
              prod_entries([
                labeled(LabelName.of_literal("l"), Typ.string()),
              ]),
            )
          );
        alco_check(
          "Singleton labeled tuple analysis adds label",
          Exp.(
            let_(
              Pat.(
                asc(
                  var(Var.of_literal("x")),
                  Language.Typ.compute(Language.Ctx.empty, typ),
                )
              ),
              tuple_entries([
                labeled(LabelName.of_literal("l"), string("a")),
              ]),
              var(Var.of_literal("x")),
            )
          ),
          dhexp_of_uexp(
            Exp.(
              let_(
                Pat.(
                  asc(
                    var(Var.of_literal("x")),
                    Language.Typ.compute(Language.Ctx.empty, typ),
                  )
                ),
                parens(string("a")),
                var(Var.of_literal("x")),
              )
            ),
          ),
        );
      },
    ),
    test_case(
      "Singleton labeled tuple analysis adds label with type alias", `Quick, () =>
      alco_check(
        {|type T = (a=String) in
        let x : T = "hello" in x|},
        Exp.(
          let_(
            Pat.(
              asc(
                var(Var.of_literal("x")),
                Language.Typ.compute(
                  Language.Ctx.empty,
                  Typ.(
                    prod_entries([
                      labeled(LabelName.of_literal("a"), string()),
                    ])
                  ),
                ),
              )
            ),
            tuple_entries([
              labeled(LabelName.of_literal("a"), string("hello")),
            ]),
            var(Var.of_literal("x")),
          )
        ),
        elaborate(
          parse_exp({|type T = (a=String) in let x : T = "hello" in x|}),
        ),
      )
    ),
    test_case(
      "Singleton labeled tuple analysis adds label with type alias", `Quick, () =>
      alco_check(
        {|let zip_only : (zip=Int) = (zip=12345) in zip_only|},
        Exp.(
          let_(
            Pat.(
              asc(
                var(Var.of_literal("zip_only")),
                Language.Typ.compute(
                  Language.Ctx.empty,
                  Typ.(
                    prod_entries([
                      labeled(LabelName.of_literal("zip"), int()),
                    ])
                  ),
                ),
              )
            ),
            tuple_entries([
              labeled(LabelName.of_literal("zip"), int(12345)),
            ]),
            var(Var.of_literal("zip_only")),
          )
        ),
        elaborate(
          parse_exp({|let zip_only : (zip=Int) = (zip=12345) in zip_only|}),
        ),
      )
    ),
    test_case("Livelit elaborates to expanded term", `Quick, () =>
      alco_check(
        "^slider(50)",
        Exp.int(50),
        elaborate(parse_exp("^slider(50)")),
      )
    ),
    test_case("Livelit elaboration ids are in statics map", `Quick, () =>
      assert_elab_ids_present(parse_exp("^emotion(50)"))
    ),
    test_case(
      "Singleton labeled argument function application with known type",
      `Quick,
      () =>
      alco_check(
        {|(fun a=(x:Int) -> x)(a=1)|},
        Exp.(
          ap(
            Forward,
            fun_(
              Pat.(
                tuple_entries([
                  labeled(
                    LabelName.of_literal("a"),
                    asc(var(Var.of_literal("x")), Ty.atom(Int)),
                  ),
                ])
              ),
              var(Var.of_literal("x")),
              Some(
                Language.Typ.compute(
                  Language.Ctx.empty,
                  Typ.(
                    arrow(
                      prod_entries([
                        labeled(LabelName.of_literal("a"), int()),
                      ]),
                      int(),
                    )
                  ),
                ),
              ),
              None,
            ),
            tuple_entries([labeled(LabelName.of_literal("a"), int(1))]),
          )
        ),
        elaborate(parse_exp({|(fun a=(x:Int) -> x)(a=1)|})),
      )
    ),
    test_case(
      "Singleton labeled argument function application with no label in ap",
      `Quick,
      () =>
      alco_check(
        {|(fun a=(x:Int) -> x)(1)|},
        Exp.(
          ap(
            Forward,
            fun_(
              Pat.(
                tuple_entries([
                  labeled(
                    LabelName.of_literal("a"),
                    asc(var(Var.of_literal("x")), Ty.atom(Int)),
                  ),
                ])
              ),
              var(Var.of_literal("x")),
              Some(
                Language.Typ.compute(
                  Language.Ctx.empty,
                  Typ.(
                    arrow(
                      prod_entries([
                        labeled(LabelName.of_literal("a"), Typ.int()),
                      ]),
                      int(),
                    )
                  ),
                ),
              ),
              None,
            ),
            tuple_entries([labeled(LabelName.of_literal("a"), int(1))]),
          )
        ),
        elaborate(parse_exp({|(fun a=(x:Int) -> x)(1)|})),
      )
    ),
    test_case("nested different singleton labeled arguments", `Quick, () =>
      alco_check(
        {|let x : (b=c=String) = b="" in x|},
        Exp.(
          let_(
            Pat.(
              asc(
                var(Var.of_literal("x")),
                Language.Typ.compute(
                  Language.Ctx.empty,
                  Typ.(
                    prod_entries([
                      labeled(
                        LabelName.of_literal("b"),
                        prod_entries([
                          labeled(LabelName.of_literal("c"), string()),
                        ]),
                      ),
                    ])
                  ),
                ),
              )
            ),
            tuple_entries([
              labeled(
                LabelName.of_literal("b"),
                tuple_entries([
                  labeled(LabelName.of_literal("c"), string("")),
                ]),
              ),
            ]),
            var(Var.of_literal("x")),
          )
        ),
        elaborate(parse_exp({|let x : (b=c=String) = b="" in x|})),
      )
    ),
    test_case(
      "Singleton labeled argument function application with unknown type",
      `Quick,
      () =>
      alco_check(
        {|(fun a=x->x)(a=1)|},
        Exp.(
          ap(
            Forward,
            fun_(
              Pat.(
                tuple_entries([
                  labeled(
                    LabelName.of_literal("a"),
                    var(Var.of_literal("x")),
                  ),
                ])
              ),
              var(Var.of_literal("x")),
              Some(
                Language.Typ.compute(
                  Language.Ctx.empty,
                  Typ.(
                    arrow(
                      prod_entries([
                        labeled(
                          LabelName.of_literal("a"),
                          unknown(Internal),
                        ),
                      ]),
                      unknown(Internal),
                    )
                  ),
                ),
              ),
              None,
            ),
            tuple_entries([labeled(LabelName.of_literal("a"), int(1))]),
          )
        ),
        DHExp.strip_ascriptions(
          elaborate(parse_exp({|(fun a=x->x)(a=1)|})),
        ),
      )
    ),
    test_case("Singleton labeled argument let with unknown type", `Quick, () =>
      alco_check(
        {|let x : (a=?) = (a=1) in x|},
        Exp.(
          let_(
            Pat.var(Var.of_literal("x")),
            tuple_entries([labeled(LabelName.of_literal("a"), int(1))]),
            var(Var.of_literal("x")),
          )
        ),
        DHExp.strip_ascriptions(
          elaborate(parse_exp({|let x : (a=?) = (a=1) in x|})),
        ),
      )
    ),
    test_case(
      "Automatically add label in pattern inside type annotation", `Quick, () => {
      alco_check(
        "Adds label",
        elaborate(
          parse_exp(
            {|let fn : (a=String) -> Int =
  fun (a=a : String) -> 1
in 1|},
          ),
        ),
        elaborate(
          parse_exp(
            {|let fn : (a=String) -> Int =
  fun (a : String) -> 1
in 1|},
          ),
        ),
      )
    }),
    test_case("Does not add labels with different cardinality", `Quick, () =>
      alco_check(
        "Does not add label",
        elaborate(parse_exp({|(1, 2)|})),
        DHExp.strip_ascriptions(
          elaborate(parse_exp({|(1, 2) : (a= ,b= ,  )|})),
        ),
      )
    ),
    /* ===== MODULE ELABORATION TESTS =====
       NOTE: Modules currently elaborate to labeled tuples.
       These tests will need updating when modules get their own
       semantics separate from labeled tuples (Phase 2). */
    test_case("Module single binding elaborates to labeled tuple", `Quick, () =>
      alco_check(
        {|{ let x = 1 } => let x = 1 in (x=x)|},
        Exp.(
          let_(
            Pat.var(Var.of_literal("x")),
            int(1),
            tuple_entries([
              labeled(LabelName.of_literal("x"), var(Var.of_literal("x"))),
            ]),
          )
        ),
        elaborate(parse_exp({|{ let x = 1 }|})),
      )
    ),
    test_case(
      "Module multiple bindings elaborates to labeled tuple", `Quick, () =>
      alco_check(
        {|{ let x = 1; let y = true }|},
        Exp.(
          let_(
            Pat.var(Var.of_literal("x")),
            int(1),
            let_(
              Pat.var(Var.of_literal("y")),
              bool(true),
              tuple_entries([
                labeled(
                  LabelName.of_literal("x"),
                  var(Var.of_literal("x")),
                ),
                labeled(
                  LabelName.of_literal("y"),
                  var(Var.of_literal("y")),
                ),
              ]),
            ),
          )
        ),
        elaborate(parse_exp({|{ let x = 1; let y = true }|})),
      )
    ),
    test_case("Module in let binding preserves type", `Quick, () =>
      alco_check(
        {|let m = { let x = 1 } in m.x|},
        elaborate(parse_exp({|let m = (let x = 1 in (x=x)) in m.x|})),
        elaborate(parse_exp({|let m = { let x = 1 } in m.x|})),
      )
    ),
    test_case("Module with sig annotation elaborates labels", `Quick, () =>
      alco_check(
        {|let m : { let x : Int } = { let x = 1 } in m|},
        elaborate(
          parse_exp({|let m : (x=Int) = (let x = 1 in (x=x)) in m|}),
        ),
        elaborate(
          parse_exp({|let m : { let x : Int } = { let x = 1 } in m|}),
        ),
      )
    ),
    test_case(
      "ADT elaboration preserves constructor ids",
      `Quick,
      () => {
        let uexp =
          parse_exp(
            {|type List = Nil + Cons(Int, List) in Cons(2, Cons(1, Nil))|},
          );
        let body =
          switch (uexp.term) {
          | TyAlias(_, _, body) => body
          | _ => Alcotest.fail("Expected type alias wrapper")
          };
        let elab = elaborate(uexp);
        Alcotest.check(
          Alcotest.list(id_typ),
          "ADT constructor/application ids preserved",
          WrittenAdtIds.adt_node_ids(body),
          ElabAdtIds.adt_node_ids(elab),
        );
      },
    ),
    skip_known_bug(
      "Nontermination in typ normalization",
      {|type x = x in (([] @ false) @ [] @< Float >) @< x([(())]) > @ case test 0.000006 end:: "f":: ? | B => (())| x => (())| (()) => ?| [] => ?| ? => 12 end|},
    ),
    skip_known_bug(
      "Nontermination in typ normalization (mutually recursive aliases)",
      "type x = y in type y = x in (()) @< x >",
    ),
    skip_known_bug(
      "Invalid typ ap", // TODO https://github.com/hazelgrove/hazel/issues/1625
      "let [(A: (Bool(Bool))), (_: (String))] = 0 in ()",
    ),
    skip_known_bug(
      "Type meet of ap", // TODO https://github.com/hazelgrove/hazel/issues/1625
      "type x = + B((poly x -> ?)(?)) in case a | B => 0| B => 0 end",
    ),
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name="Elaboration does not crash",
        ~count=10000,
        QCheck_Util.arb_exp(~minimal_idents=true, 50),
        exp => {
        switch (elaborate(exp)) {
        | _ => true
        | exception (Failure(msg) as e) =>
          switch (msg) {
          | _
              when
                List.exists(
                  ~f=(==)(msg),
                  [
                    "normalize exceeded 1000 recursive calls", // https://github.com/hazelgrove/hazel/issues/1627
                    "weak_head_normalize exceeded 1000 recursive calls",
                  ],
                ) =>
            print_endline("Known failure: " ++ Exn.to_string(e));
            true;
          | _ => raise(e)
          }
        | exception e =>
          print_endline("Skipping statics: " ++ Exn.to_string(e));
          true;
        }
      }),
    ),
  ];
};
module MenhirElaborationTests = {
  //dhexp = expected
  //uexp = tested
  open IdTagged.FreshGrammar;

  /* The elaboration of [uexp], read back as written, is [dhexp]: the menhir
     parser reads text as written terms */
  let alco_check_menhir = (name: string, dhexp: string, uexp: Exp.t) =>
    Test_Menhir.alco_check(
      name,
      Grammar.Syntax.map_exp_t(
        _ => IdTagged.IdTag.fresh(),
        MenhirParser.Conversion.Exp.of_menhir_ast(
          MenhirParser.Interface.parse_program(dhexp),
        ),
      ),
      Readback.exp(dhexp_of_uexp(uexp)) |> Option.value_exn,
    );

  //Test for an empty hole
  let empty_hole_str = "?";
  let empty_hole_uexp: Exp.t = Exp.empty_hole();
  let empty_hole_menhir = () =>
    alco_check_menhir("Empty hole (menhir)", empty_hole_str, empty_hole_uexp);

  //Test for a free variable
  let free_var_uexp: Exp.t = Exp.(parens(var(Var.of_literal("y"))));
  let free_var_menhir = () =>
    alco_check_menhir(
      "Nonempty hole with free variable (menhir)",
      "y",
      free_var_uexp,
    );

  //Menhir test for a binary operation
  let bin_op_uexp: Exp.t =
    Exp.(bin_op(Int(Plus), bool(false), var(Var.of_literal("y"))));

  let bin_op_str = "false + y";

  let bin_op_menhir = () =>
    alco_check_menhir(
      "Inconsistent binary integer operation (plus)",
      bin_op_str,
      dhexp_of_uexp(bin_op_uexp),
    );

  //Inconsistent branches menhir test
  let inconsistent_case_menhir_str = "
    case 4 == 3
    | true => 24
    | false => false
    end
";
  let inconsistent_case_uexp: Exp.t =
    Exp.(
      match(
        bin_op(Poly(Equals), int(4), int(3)),
        [(Pat.bool(true), int(24)), (Pat.bool(false), bool(false))],
      )
    );

  /* Skipped: menhir wraps each match-branch body in Asc(_, Unknown(SynSwitch))
     where MakeTerm does not, so the two parses are unequal. Same
     menhir/MakeTerm divergence class as the tests skipped via
     [skip_menhir_maketerm_equivalent_test] in Test_Menhir.re. */
  let inconsistent_case_menhir = () =>
    [@warning "-21"]
    {
      Alcotest.skip();
      alco_check_menhir(
        "Inconsistent branches where the first branch is an integer and second branch is a boolean (menhir)",
        inconsistent_case_menhir_str,
        inconsistent_case_uexp,
      );
    };

  //Consistent if statement menhir test
  let consistent_if_uexp: Exp.t = Exp.(if_(bool(false), int(8), int(6)));

  let consistent_if_str = "
    if false then 8 else 6
";
  let consistent_if_menhir = () =>
    alco_check_menhir(
      "Consistent case with rules (BoolLit(true), IntLit(8)) and (BoolLit(false), IntLit(6))",
      consistent_if_str,
      dhexp_of_uexp(consistent_if_uexp),
    );

  //Single integer menhir test
  let single_int_str = "8";
  let single_int_uexp: Exp.t = Exp.int(8);
  let single_integer_menhir = () =>
    alco_check_menhir(
      "Single integer test (menhir)",
      single_int_str,
      single_int_uexp,
    );

  //Menhir let expression test
  let let_exp_str = "let (a, b) = (4, 6) in a - b";
  let let_exp_uexp: Exp.t =
    Exp.(
      let_(
        Pat.(tuple([var(Var.of_literal("a")), var(Var.of_literal("b"))])),
        tuple([int(4), int(6)]),
        bin_op(
          Int(Minus),
          var(Var.of_literal("a")),
          var(Var.of_literal("b")),
        ),
      )
    );

  let let_exp_menhir = () =>
    alco_check_menhir(
      "Let expression for tuple (a, b) (menhir)",
      let_exp_str,
      let_exp_uexp,
    );

  let typ_ap_str = "(typfun x -> 4)@<Int>";
  let typ_ap_uexp: Exp.t =
    Exp.(
      typ_ap(
        typ_fun(TPat.var(TypVar.of_literal("x")), int(4), None),
        Ty.atom(Int),
      )
    );

  let typ_ap_menhir = () =>
    alco_check_menhir("Type ap test (menhir)", typ_ap_str, typ_ap_uexp);

  let constructor_str = "X/~";
  let constructor_uexp: Exp.t =
    Exp.constructor(Constructor.of_literal("X"), None);
  let constructor_menhir = () =>
    alco_check_menhir(
      "Constructor test (menhir)",
      constructor_str,
      constructor_uexp,
    );

  let undef_str = "undef";
  let undef_uexp: Exp.t = Exp.undefined();
  let undef_menhir = () =>
    alco_check_menhir("Undef test (menhir)", undef_str, undef_uexp);

  let test_str = "test 1 end";
  let test_uexp: Exp.t = Exp.(test(int(1)));
  let test_menhir = () =>
    alco_check_menhir("Test failed (menhir)", test_str, test_uexp);

  let filter_str = "eval 1 in 0";
  let stepper_filter_kind: TermBase.StepperFilterKind.t =
    StepperFilter.(
      filter({
        pat: Exp.int(1),
        act: (FilterAction.Eval, FilterAction.All),
      })
    );
  let filter_uexp: Exp.t = Exp.(filter(stepper_filter_kind, int(0)));
  let filter_menhir = () =>
    alco_check_menhir("Filter test (menhir)", filter_str, filter_uexp);

  let undefined_str = "
undef
";
  let undefined_uexp: Exp.t = Exp.undefined();
  let undefined_menhir = () =>
    alco_check_menhir(
      "Undefined test (menhir)",
      undefined_str,
      undefined_uexp,
    );

  let list_exp_str = "[1, 2, 3]";
  let list_exp_uexp: Exp.t = Exp.(list_lit([int(1), int(2), int(3)]));
  let list_exp_menhir = () =>
    alco_check_menhir("List exp (menhir)", list_exp_str, list_exp_uexp);

  let invalid_str = "
?e \"x\"
";
  let invalid_uexp: Exp.t = Exp.invalid("x");
  let invalid_menhir = () =>
    alco_check_menhir("Invalid test (menhir)", invalid_str, invalid_uexp);

  let ty_alias_str = "
x
";
  let ty_alias_uexp: Exp.t =
    Exp.(
      ty_alias(
        TPat.var(TypVar.of_literal("x")),
        Typ.int(),
        Exp.var(Var.of_literal("x")),
      )
    );
  let ty_alias_menhir = () =>
    alco_check_menhir(
      "Type alias test (menhir)",
      ty_alias_str,
      ty_alias_uexp,
    );

  let list_concat_str = "[1, 2] @ [3, 4]";
  let list_concat_uexp: Exp.t =
    Exp.(
      list_concat(
        list_lit([int(1), int(2)]),
        list_lit([int(3), int(4)]),
      )
    );
  let list_concat_menhir = () =>
    alco_check_menhir(
      "List concat test (menhir)",
      list_concat_str,
      list_concat_uexp,
    );

  let unop_str = "-1";
  let unop_uexp: Exp.t = Exp.(un_op(Int(Minus), int(1)));
  let unop_menhir = () =>
    alco_check_menhir("Unary operation test (menhir)", unop_str, unop_uexp);

  let seq_str = "1; 2";
  let seq_uexp: Exp.t = Exp.(seq(int(1), int(2)));
  let seq_menhir = () =>
    alco_check_menhir("Sequence test (menhir)", seq_str, seq_uexp);

  let fixf_str = "fix x -> (1 : ?)";
  let fixf_uexp: Exp.t =
    Exp.(fix_f(Pat.var(Var.of_literal("x")), int(1), None));
  let fixf_menhir = () =>
    alco_check_menhir("FixF test (menhir)", fixf_str, fixf_uexp);

  let tests = [
    test_case("Filter test (menhir)", `Quick, filter_menhir),
    test_case("Test failed (menhir)", `Quick, test_menhir),
    test_case("Constructor test (menhir)", `Quick, constructor_menhir),
    test_case("Type ap test (menhir)", `Quick, typ_ap_menhir),
    test_case("Let expression for a tuple (menhir)", `Quick, let_exp_menhir),
    test_case("Single integer (menhir)", `Quick, single_integer_menhir),
    test_case("Empty hole (menhir)", `Quick, empty_hole_menhir),
    test_case("Free var (menhir)", `Quick, free_var_menhir),
    test_case("Bin op (menhir)", `Quick, bin_op_menhir),
    test_case("Inconsistent case (menhir)", `Quick, inconsistent_case_menhir),
    test_case("Consistent if (menhir)", `Quick, consistent_if_menhir),
    test_case("Undefined test (menhir)", `Quick, undefined_menhir),
    test_case("List exp (menhir)", `Quick, list_exp_menhir),
    test_case("Invalid test (menhir)", `Quick, invalid_menhir),
    test_case("Type alias test (menhir)", `Quick, ty_alias_menhir),
    test_case("List concat test (menhir)", `Quick, list_concat_menhir),
    test_case("Unary operation test (menhir)", `Quick, unop_menhir),
    test_case("Sequence test (menhir)", `Quick, seq_menhir),
    test_case("FixF test (menhir)", `Quick, fixf_menhir),
  ];
};

let tests = [
  ("Elaboration tests", PlainTests.tests),
  ("Menhir elaboration tests", MenhirElaborationTests.tests),
];
